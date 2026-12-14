# What control_plots needs of a system of ControlSystems.jl: see describe in src/ControlPlots.jl.
module ControlPlotsControlSystemsBaseExt

using ControlPlots
using ControlSystemsBase
using LinearAlgebra

const DECADE = 400     # samples to a decade of frequency, of a system that is sent as samples
const MOST = 20000     # ... and at most so many
const STEP = (0.03, 0.3)  # ... and more where the gain (its logarithm) or the phase (rad) changes by more between two

response(G, w) = vec(freqresp(G, w)[1, 1, :])

# Frequencies that tell two responses apart: across where the system's own are, `own` (rad/s).
function test_frequencies(own)
    own = filter(x -> isfinite(x) && x > 0, own)
    lo, hi = isempty(own) ? (0.1, 10.0) : (minimum(own) / 10, maximum(own) * 10)
    # (Not round numbers: a pole or zero is seldom at one of these.)
    exp10.(range(log10(lo), log10(hi), length = 24)) .* 1.0372
end

zpk_at(s, z, p, k) = k * prod(s .- z; init = complex(1.0)) / prod(s .- p; init = complex(1.0))

# G as zeros, poles, gain and a delay, if that is what it is: checked against its response.
function rational(G)
    R, tau = G, 0.0
    if G isa DelayLtiSystem
        if isempty(G.Tau)
            R = ss(G.P.A, G.P.B1, G.P.C1, G.P.D11)
        elseif length(G.Tau) == 1
            # y = P11 u + P12 w, z = P21 u + P22 w, w = z delayed: a rational function times
            # the delay if P11 and P22 are nothing.
            P = G.P
            w = test_frequencies(abs.(eigvals(Matrix(P.A))))
            for part in (ss(P.A, P.B1, P.C1, P.D11), ss(P.A, P.B2, P.C2, P.D22))
                maximum(abs, response(part, w)) < 1e-12 || return nothing
            end
            R = minreal(ss(P.A, P.B2, P.C1, P.D12) * ss(P.A, P.B1, P.C2, P.D21))
            tau = Float64(G.Tau[1])
        else
            return nothing
        end
    end
    if R isa TransferFunction
        zs, ps, ks = zpkdata(zpk(R))
        z, p, k = ComplexF64.(zs[1]), ComplexF64.(ps[1]), Float64(real(ks[1]))
    else
        z, p = ComplexF64.(tzeros(R)), ComplexF64.(poles(R))
        k = NaN
    end
    # A root at 0 comes out of a state-space model as a number next to nothing (1e-14, say, for
    # the zero that an integrator in the loop gives its sensitivity): it is 0. (Next to nothing
    # by the size of the others; the check below is of the response with it at 0.)
    most = maximum(abs, vcat(z, p); init = 0.0)
    z = [abs(r) <= 1e-9 * most ? complex(0.0) : r for r in z]
    p = [abs(r) <= 1e-9 * most ? complex(0.0) : r for r in p]
    w = test_frequencies(vcat(abs.(z), abs.(p), tau > 0 ? [1 / tau] : Float64[]))
    want = response(G, w)
    if isnan(k)  # the gain that fits the response
        ks = [real(want[i] * cis(w[i] * tau) / zpk_at(im * w[i], z, p, 1.0)) for i in eachindex(w)]
        ks = sort(filter(isfinite, ks))
        isempty(ks) && return nothing
        k = ks[(length(ks) + 1) ÷ 2]
    end
    (isfinite(k) && all(isfinite, z) && all(isfinite, p)) || return nothing
    for i in eachindex(w)
        got = zpk_at(im * w[i], z, p, k) * cis(-w[i] * tau)
        abs(got - want[i]) <= 1e-6 * max(abs(want[i]), 1e-300) || return nothing
    end
    Dict{String,Any}("kind" => "zpk", "zeros" => z, "poles" => p, "gain" => k, "delay" => tau)
end

# G as samples of its response, dense enough to read between: closer where it changes fast, else evenly in the logarithm of the
# frequency, from a thousandth of the system's lowest own frequency to a thousand times its
# highest. Delays turn the phase ever faster, so from where they turn it by a quarter of a radian
# between two samples on, the samples are that far apart instead, as far up as MOST allows.
function samples(G)
    own = Float64[]
    try
        A = G isa DelayLtiSystem ? G.P.A : ss(G).A
        append!(own, abs.(eigvals(Matrix(A))))
    catch
    end
    tau = G isa DelayLtiSystem ? sum(G.Tau; init = 0.0) : 0.0
    tau > 0 && push!(own, 1 / tau)
    own = filter(x -> isfinite(x) && x > 0, own)
    isempty(own) && (own = [1.0])
    span = (minimum(own), maximum(own))
    lo, hi = span[1] / 1e3, span[2] * 1e3
    step = log(10) / DECADE
    turn = tau > 0 ? min(hi, max(lo * 10, 0.25 / (tau * step))) : hi  # (below it, the samples are closer than 0.25/tau)
    n = clamp(ceil(Int, log(turn / lo) / step) + 1, 2, MOST)
    w = exp.(range(log(lo), log(turn), length = n))
    if turn < hi
        rest = min(MOST ÷ 2 - n, ceil(Int, (hi - turn) * 4 * tau))
        rest > 0 && append!(w, turn .+ (1:rest) .* (0.25 / tau))
    end
    r = response(G, w)
    # More of them where the response changes fast (a sharp resonance), until it does not.
    for _ in 1:12
        at = [i for i in 1:length(w)-1 if !(abs(log(abs(r[i + 1] / r[i]))) <= STEP[1] && abs(angle(r[i + 1] / r[i])) <= STEP[2])]
        (isempty(at) || length(w) + length(at) > MOST) && break
        more = [sqrt(w[i] * w[i + 1]) for i in at]
        order = sortperm(vcat(w, more))
        w, r = vcat(w, more)[order], vcat(r, response(G, more))[order]
    end
    phase = angle.(r)
    for i in 2:length(w)  # not wrapped: each the nearest to the one before
        phase[i] -= 2pi * round((phase[i] - phase[i - 1]) / 2pi)
    end
    Dict{String,Any}("kind" => "samples", "w" => w, "mag" => abs.(r), "phase" => phase, "span" => span)
end

# A number as TeX, to four digits that count: what a person reads, not all that Julia has.
function tex_number(x::Real)
    x == 0 && return "0"
    r = round(Float64(x); sigdigits = 4)
    plain(v) = (t = string(v); endswith(t, ".0") ? t[1:end-2] : t)
    e = floor(Int, log10(abs(r)))
    -4 <= e < 5 && return plain(r)
    m = plain(round(r / exp10(e); sigdigits = 4))
    m == "1" ? "10^{$e}" : m == "-1" ? "-10^{$e}" : "$m \\times 10^{$e}"
end

# A polynomial in s as TeX, from its coefficients, the highest power first.
function tex_polynomial(c)
    n, most = length(c) - 1, maximum(abs, c; init = 0.0)
    out = ""
    for (i, a) in enumerate(c)
        d = n - i + 1
        (a == 0 || abs(a) <= 1e-12 * most) && continue
        size, power = tex_number(abs(a)), d == 0 ? "" : d == 1 ? "s" : "s^{$d}"
        size == "0" && continue
        term = size == "1" && d > 0 ? power : size * (occursin("10^", size) && d > 0 ? "\\," : "") * power
        out *= isempty(out) ? (a < 0 ? "-" : "") * term : (a < 0 ? " - " : " + ") * term
    end
    isempty(out) ? "0" : out
end

# The coefficients of the polynomial with these roots (real, or in conjugate pairs).
function coefficients(roots)
    c = ComplexF64[1]
    for r in roots
        c = vcat(c, 0) .- vcat(0, c .* r)
    end
    real.(c)
end

# The factors of a polynomial with these roots as TeX: s, (s + 2), (s^2 + 0.4s + 1), each to
# the power of how often it is there.
function tex_factors(roots)
    factors = String[]
    left = collect(ComplexF64, roots)
    while !isempty(left)
        r = popfirst!(left)
        if abs(imag(r)) <= 1e-9 * max(abs(r), 1e-300)
            push!(factors, real(r) == 0 ? "s" : "(" * tex_polynomial([1.0, -real(r)]) * ")")
        else
            # (With the root across the real axis, which is there too.)
            j = findfirst(x -> abs(x - conj(r)) <= 1e-6 * abs(r), left)
            j === nothing || deleteat!(left, j)
            push!(factors, "(" * tex_polynomial([1.0, -2 * real(r), abs2(r)]) * ")")
        end
    end
    out = ""
    for f in unique(factors)
        n = count(==(f), factors)
        out *= n == 1 ? f : "$f^{$n}"
    end
    out
end

# The transfer function as TeX, as it was made: in factors if of zeros, poles and a gain,
# else as a polynomial over a polynomial; with its delay, if it has one. `entry` is what
# `rational` found.
function tex(G, entry)
    z, p, k, tau = entry["zeros"], entry["poles"], entry["gain"], entry["delay"]
    if G isa TransferFunction{<:Any,<:ControlSystemsBase.SisoZpk}
        gain = tex_number(k)
        top = isempty(z) ? gain : (gain == "1" ? "" : gain == "-1" ? "-" : gain * "\\,") * tex_factors(z)
        bottom = tex_factors(p)
    elseif G isa TransferFunction{<:Any,<:ControlSystemsBase.SisoRational}
        top = tex_polynomial(Float64.(ControlSystemsBase.numvec(G)[1, 1]))
        bottom = tex_polynomial(Float64.(ControlSystemsBase.denvec(G)[1, 1]))
    else
        top, bottom = tex_polynomial(k .* coefficients(z)), tex_polynomial(coefficients(p))
    end
    out = isempty(bottom) || bottom == "1" ? top : "\\frac{$top}{$bottom}"
    # (The delay stands in front of the fraction.)
    tau > 0 ? "e^{-" * (tex_number(tau) == "1" ? "" : tex_number(tau)) * "s}\\, " * out : out
end

function ControlPlots.describe(G::LTISystem)
    iscontinuous(G) || throw(ArgumentError(
        "control_plots: only continuous-time systems are plotted, and this one is sampled (Ts = $(G.Ts))"))
    size(G) == (1, 1) || throw(ArgumentError(
        "control_plots: only SISO systems are plotted, and this one has $(size(G, 1)) outputs and " *
        "$(size(G, 2)) inputs. Pass one of its transfer functions, as G[1, 2]."))
    entry = try
        rational(G)
    catch
        nothing
    end
    if entry !== nothing
        # (For people: the page shows it as typeset mathematics, in the place of `text`.)
        try
            entry["tex"] = tex(G, entry)
        catch
        end
    end
    entry === nothing && (entry = samples(G))
    text = sprint(show, MIME("text/plain"), G)
    entry["text"] = length(text) > 2000 ? first(text, 2000) * "…" : text
    entry
end

end
