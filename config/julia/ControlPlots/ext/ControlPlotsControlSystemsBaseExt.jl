# What control_plots needs of a system of ControlSystems.jl: see describe in src/ControlPlots.jl.
module ControlPlotsControlSystemsBaseExt

using ControlPlots
using ControlSystemsBase
using LinearAlgebra
using ControlPlots: tex_number, Sym, TF, Scalar, Poly, Delay, Leaf, Op, Pow, Minreal, nominal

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

# G as samples of its response, dense enough to read between (see `ControlPlots.sampled`).
function samples(G)
    own = Float64[]
    try
        A = G isa DelayLtiSystem ? G.P.A : ss(G).A
        append!(own, abs.(eigvals(Matrix(A))))
    catch
    end
    tau = G isa DelayLtiSystem ? sum(G.Tau; init = 0.0) : 0.0
    tau > 0 && push!(own, 1 / tau)
    ControlPlots.sampled(w -> response(G, w), own, tau; decade = DECADE, most = MOST, step = STEP)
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

# ---- With what is written with control_plots_s() and parameters (src/symbolic.jl) ----

ControlPlots.respond(G::LTISystem, w) = response(G, w)

# A system as a part of such an expression: one that is a polynomial in s (as `s`, `s^2`,
# `0.02s` of `s = tf("s")`), and a delay, is what it would be written with control_plots_s()
# (so `s^2 + 2ζ*ω*s + ω^2` is one polynomial); any other is a part as it is.
function part(G::LTISystem)
    iscontinuous(G) || throw(ArgumentError(
        "control_plots: only continuous-time systems are plotted, and this one is sampled " *
        "(Ts = $(G.Ts))"))
    size(G) == (1, 1) || throw(ArgumentError(
        "control_plots: a transfer function is SISO, and this system has $(size(G, 1)) " *
        "outputs and $(size(G, 2)) inputs. Take one of its transfer functions, as G[1, 2]."))
    if G isa TransferFunction{<:Any,<:ControlSystemsBase.SisoRational}
        num, den = numvec(G)[1, 1], denvec(G)[1, 1]
        if length(den) == 1 && all(isfinite, num) && isfinite(den[1]) && den[1] != 0
            return ControlPlots.poly(Any[Float64(c / den[1]) for c in reverse(num)])
        end
    end
    leaf = Leaf(G)
    e = ControlPlots.leaf_entry(leaf)
    if e["kind"] == "zpk" && isempty(e["poles"])
        c = real.(e["gain"] .* ControlPlots.expanded(e["zeros"]))
        P = ControlPlots.poly(Any[Float64(x) for x in c])
        return e["delay"] > 0 ? P * ControlPlots.Delay(Float64(e["delay"])) : P
    end
    leaf
end
for op in (:+, :-, :*, :/)
    @eval Base.$op(a::LTISystem, b::Sym) = $op(part(a), b)
    @eval Base.$op(a::Sym, b::LTISystem) = $op(a, part(b))
end
# (ControlSystems.jl has a method for anything over a system with a delay.)
Base.:/(a::Sym, b::DelayLtiSystem) = a / part(b)

# A delay of a parameter, as `delay(0.1)` is one of a number.
ControlSystemsBase.delay(tau::Scalar) = ControlPlots.control_plots_delay(tau)

# What is written stays written: `minreal` (whose cancelling the page does, at the
# parameters' values), and the connections of ControlSystems.jl.
"""
    minreal(G::ControlPlots.TF)

Of a transfer function written with parameters ([`control_plots_param`](@ref)): `G` with its
poles and zeros that are one cancelled, at whatever values the parameters have (the page
cancels them as a slider is moved). It stays a formula, `minreal(G1 / G2)`; `tol` and the
like are not taken.
"""
ControlSystemsBase.minreal(G::TF, args...; kwargs...) = ControlPlots.t_minreal(G)
const Part = Union{LTISystem,Number}
side(x::TF) = x
side(x::Scalar) = ControlPlots.lift(x)
side(x::Number) = ControlPlots.lift(x)
side(x::LTISystem) = part(x)
loop_of(a, b, pos_feedback) = (a = side(a); a / (1 + a * (pos_feedback ? -side(b) : side(b))))
ControlSystemsBase.feedback(a::Sym; pos_feedback::Bool = false) = loop_of(a, 1, pos_feedback)
for (A, B) in ((Sym, Sym), (Sym, Part), (Part, Sym))
    @eval ControlSystemsBase.feedback(a::$A, b::$B; pos_feedback::Bool = false) =
        loop_of(a, b, pos_feedback)
    @eval ControlSystemsBase.series(a::$A, b::$B) = side(b) * side(a)
    @eval ControlSystemsBase.parallel(a::$A, b::$B) = side(a) + side(b)
end

# What ControlSystems.jl works out of a system, of a transfer function with parameters: of
# the system that it is at the parameters' defaults (`nominal`).
for f in (:poles, :tzeros, :dcgain, :evalfr, :freqresp, :freqrespv, :bode, :bodev, :nyquist,
          :nyquistv, :sigma, :sigmav, :step, :impulse, :lsim, :margin, :allmargin, :delaymargin,
          :isstable, :zpkdata, :c2d, :numvec, :denvec, :dampreport, :damp,
          :stepinfo, :isproper, :hinfnorm, :linfnorm)
    isdefined(ControlSystemsBase, f) || continue
    fn = getfield(ControlSystemsBase, f)
    fn isa Function || continue
    @eval (::typeof($fn))(G::TF, args...; kwargs...) = $fn(nominal(G), args...; kwargs...)
end
# (Of the system alone: `zpk(z, p, k, Ts)` and the like take anything for their first.)
for f in (:ss, :tf, :zpk)
    @eval ControlSystemsBase.$f(G::TF) = $f(nominal(G))
end
# (`G(s)`, as of a system: what it is at that s.)
(G::TF)(args...; kwargs...) = nominal(G)(args...; kwargs...)

# `tf` of coefficients that depend on parameters is none of ControlSystems.jl's: said so.
# (Only where the first argument says it: `[1, 2ζ * ω, ω^2]` is a list of anything, to Julia.)
not_tf() = throw(ArgumentError(
    "control_plots: tf of ControlSystems.jl takes numbers. With parameters, it is " *
    "control_plots_tf(num, den), or the formula written with control_plots_s()"))
ControlSystemsBase.tf(::Scalar, args...) = not_tf()
ControlSystemsBase.tf(::AbstractVector{<:Scalar}, args...) = not_tf()
ControlSystemsBase.tf(::AbstractVector{<:Scalar}, ::Number) = not_tf()

# Zeros, poles, gain and delay as a system.
function ControlPlots.fixed_system(f::ControlPlots.Fixed)
    G = zpk(f.z, f.p, f.k)
    f.tau > 0 ? G * delay(f.tau) : G
end

# The system that a transfer function is at the parameters' defaults.
function ControlPlots.system(n::TF)
    n isa Minreal && return minreal(ControlPlots.system(n.arg))
    if n isa Poly
        num = ControlPlots.values_of(n.num, "a coefficient")
        den = ControlPlots.denominator_of(n)
        return tf(reverse(num[1:something(findlast(!iszero, num), 1)]),
                  reverse(den[1:findlast(!iszero, den)]))
    elseif n isa Delay
        tau = ControlPlots.delay_of(n)
        return tau > 0 ? delay(tau) : tf(1.0)
    elseif n isa Leaf
        return n.sys
    elseif n isa Pow
        G = ControlPlots.system(n.arg)
        n.n < 0 && (G = 1 / G)
        return prod(G for _ in 1:abs(n.n))
    end
    a = ControlPlots.system(n.args[1])
    n.op === :neg && return -a
    b = ControlPlots.system(n.args[2])
    n.op === :mul ? a * b : n.op === :div ? a / b : n.op === :add ? a + b : a - b
end

end
