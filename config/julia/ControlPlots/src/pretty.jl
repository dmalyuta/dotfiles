# A transfer function in the REPL as ControlSystems.jl shows one: its numerator over its
# denominator, each a polynomial in s, highest power first, whose coefficients are numbers or,
# where the parameters are in them, polynomials in the parameters (what is no polynomial of
# them, as sqrt(k) or 1/k, stands as one of its own, an "atom"). Parts that are the same
# polynomial in a numerator and a denominator, or in two denominators of a sum, are one
# (so minreal(G1 / G2) has what G2 cancels taken out, as at any values of the parameters).
# What is no such quotient (a sum of different delays) is shown as written (`tf_text`).

# A polynomial in the atoms: the exponent of each atom (in the order met) => its coefficient.
const MP = Dict{Vector{Int},Float64}

mutable struct Atoms
    texts::Vector{String}
    index::Dict{String,Int}
end
Atoms() = Atoms(String[], Dict{String,Int}())

function mp_trim(e::Vector{Int})
    e = copy(e)
    while !isempty(e) && e[end] == 0
        pop!(e)
    end
    e
end
mp_const(x::Real) = x == 0 ? MP() : MP(Int[] => Float64(x))
function mp_atom(A::Atoms, text::String)
    i = get!(A.index, text) do
        push!(A.texts, text)
        length(A.texts)
    end
    e = zeros(Int, i)
    e[i] = 1
    MP(e => 1.0)
end
function mp_add(a::MP, b::MP, f = 1.0)
    c = copy(a)
    for (e, v) in b
        w = get(c, e, 0.0) + f * v
        w == 0 ? delete!(c, e) : (c[e] = w)
    end
    c
end
function mp_mul(a::MP, b::MP)
    c = MP()
    for (ea, va) in a, (eb, vb) in b
        n = max(length(ea), length(eb))
        e = mp_trim([get(ea, i, 0) + get(eb, i, 0) for i in 1:n])
        w = get(c, e, 0.0) + va * vb
        w == 0 ? delete!(c, e) : (c[e] = w)
    end
    c
end
mp_scale(a::MP, f::Real) = f == 0 ? MP() : MP(e => f * v for (e, v) in a)
mp_number(a::MP) = isempty(a) ? 0.0 : length(a) == 1 && haskey(a, Int[]) ? a[Int[]] : nothing
function mp_same(a::MP, b::MP)
    length(a) == length(b) || return false
    for (e, v) in a
        w = get(b, e, nothing)
        (w === nothing || !isapprox(v, w; rtol = 1e-9)) && return false
    end
    true
end

# An expression of parameters as such a polynomial.
function mp_of(A::Atoms, x)
    x isa Real && return mp_const(x)
    x isa Param && return mp_atom(A, x.name)
    x isa Call || return mp_atom(A, expr_text(x, 4))
    op, a = x.op, x.args
    if op === :add || op === :sub
        return mp_add(mp_of(A, a[1]), mp_of(A, a[2]), op === :sub ? -1.0 : 1.0)
    elseif op === :mul
        return mp_mul(mp_of(A, a[1]), mp_of(A, a[2]))
    elseif op === :neg
        return mp_scale(mp_of(A, a[1]), -1.0)
    elseif op === :div && a[2] isa Real && a[2] != 0
        return mp_scale(mp_of(A, a[1]), 1 / a[2])
    elseif op === :pow && a[2] isa Real && isinteger(a[2]) && 0 <= a[2] <= 16
        p = mp_const(1.0)
        b = mp_of(A, a[1])
        for _ in 1:Int(a[2])
            p = mp_mul(p, b)
        end
        return p
    end
    mp_atom(A, expr_text(x, 4))
end

# A polynomial in s: its coefficients, the lowest power first.
const SP = Vector{MP}
function sp_trim(p::SP)
    p = copy(p)
    while length(p) > 1 && isempty(p[end])
        pop!(p)
    end
    p
end
function sp_mul(a::SP, b::SP)
    c = [MP() for _ in 1:(length(a) + length(b) - 1)]
    for i in eachindex(a), j in eachindex(b)
        c[i + j - 1] = mp_add(c[i + j - 1], mp_mul(a[i], b[j]))
    end
    sp_trim(c)
end
function sp_add(a::SP, b::SP)
    n = max(length(a), length(b))
    sp_trim([mp_add(get(a, i, MP()), get(b, i, MP())) for i in 1:n])
end
sp_same(a::SP, b::SP) = length(a) == length(b) && all(mp_same(x, y) for (x, y) in zip(a, b))
sp_product(fs) = foldl(sp_mul, fs; init = SP([mp_const(1.0)]))

# A quotient: gain times the product of the numerator's factors over the product of the
# denominator's, and a delay (a polynomial in the atoms too). Each factor of degree one or
# more in s, and with a number for its highest coefficient, has 1 there (its number is in
# the gain); one of degree 0 is a polynomial in the atoms.
struct Quot
    k::Float64
    num::Vector{SP}
    den::Vector{SP}
    tau::MP
end

# A factor with 1 for its highest coefficient where that is a number: (the factor, the
# number), or the number alone (as a factor of nothing) where the factor is one.
function monic(p::SP)
    p = sp_trim(p)
    c = mp_number(p[end])
    c === nothing && return (p, 1.0)
    length(p) == 1 && return (nothing, c)
    (SP([mp_scale(x, 1 / c) for x in p]), c)
end
function quot(k, num, den, tau)
    k = Float64(k)
    ns, ds = SP[], SP[]
    for p in num
        f, c = monic(p)
        k *= c
        f === nothing || push!(ns, f)
    end
    for p in den
        f, c = monic(p)
        c == 0 && throw(DivideError())
        k /= c
        f === nothing || push!(ds, f)
    end
    # (Those that are in both are one.)
    for i in length(ns):-1:1
        j = findfirst(d -> sp_same(d, ns[i]), ds)
        j === nothing && continue
        deleteat!(ns, i)
        deleteat!(ds, j)
    end
    Quot(k, ns, ds, tau)
end

function quot_of(A::Atoms, n, done::IdDict{Any,Any})
    get!(done, n) do
        quot_made(A, n, done)
    end
end
function quot_made(A::Atoms, n, done)
    n isa TF || return quot(1.0, [SP([mp_of(A, n)])], SP[], MP())
    if n isa Poly
        return quot(1.0, [SP([mp_of(A, c) for c in n.num])],
            [SP([mp_of(A, c) for c in n.den])], MP())
    elseif n isa Delay
        return Quot(1.0, SP[], SP[], mp_of(A, n.tau))
    elseif n isa Leaf
        e = leaf_entry(n)
        e["kind"] == "zpk" || return nothing
        real_of(r) = SP([mp_const(real(c)) for c in expanded(ComplexF64.(r))])
        return quot(e["gain"], [real_of(e["zeros"])], [real_of(e["poles"])],
            mp_const(e["delay"]))
    elseif n isa Minreal
        return quot_of(A, n.arg, done)
    elseif n isa Pow
        q = quot_of(A, n.arg, done)
        q === nothing && return nothing
        m = abs(n.n)
        num, den = repeat(q.num, m), repeat(q.den, m)
        tau = mp_scale(q.tau, n.n)
        return n.n >= 0 ? quot(q.k^m, num, den, tau) : quot(q.k^-m, den, num, tau)
    end
    qs = [quot_of(A, a, done) for a in n.args]
    any(isnothing, qs) && return nothing
    a = qs[1]
    n.op === :neg && return Quot(-a.k, a.num, a.den, a.tau)
    b = qs[2]
    n.op === :mul && return quot(a.k * b.k, vcat(a.num, b.num), vcat(a.den, b.den),
        mp_add(a.tau, b.tau))
    n.op === :div && return quot(a.k / b.k, vcat(a.num, b.den), vcat(a.den, b.num),
        mp_add(a.tau, b.tau, -1.0))
    # A sum: over the factors that the two denominators have, each as often as the one that
    # has it most.
    mp_same(a.tau, b.tau) || return nothing
    common = copy(a.den)
    rest_b = SP[]
    left = copy(a.den)
    for d in b.den
        j = findfirst(x -> sp_same(x, d), left)
        j === nothing ? (push!(common, d); push!(rest_b, d)) : deleteat!(left, j)
    end
    # (a's numerator times what b alone has, and b's times what a alone has.)
    na = sp_mul(sp_product(a.num), sp_product(rest_b))
    nb = sp_mul(sp_product(b.num), sp_product(left))
    sign = n.op === :sub ? -1.0 : 1.0
    top = sp_add(SP([mp_scale(c, a.k) for c in na]), SP([mp_scale(c, sign * b.k) for c in nb]))
    all(isempty, top) && return Quot(0.0, SP[], SP[], MP())
    quot(1.0, [top], common, a.tau)
end

# A number as ControlSystems.jl shows it (1.0, 784.0), without the noise of the last digits.
shown_number(x::Float64) = string(round(x; sigdigits = 12))

function mp_text(A::Atoms, a::MP)
    terms = sort!(collect(a); by = t -> (-sum(t[1]; init = 0), t[1]))
    parts = String[]
    for (e, v) in terms
        names = String[]
        for (i, k) in enumerate(e)
            k == 0 && continue
            t = A.texts[i]
            push!(names, k == 1 ? t : t * "^" * string(k))
        end
        word = join(names, "*")
        push!(parts, isempty(names) ? shown_number(v) : v == 1 ? word : v == -1 ? "-" * word :
                     shown_number(v) * "*" * word)
    end
    parts
end
function sp_text(A::Atoms, p::SP)
    out = ""
    for i in length(p):-1:1
        isempty(p[i]) && continue
        parts = mp_text(A, p[i])
        k = i - 1
        power = k == 0 ? "" : k == 1 ? "s" : "s^" * string(k)
        if length(parts) == 1
            t = parts[1]
            minus = startswith(t, '-')
            t = minus ? t[2:end] : t
            # (1.0s^2 as ControlSystems.jl writes it; a parameter's name before s with a *.)
            t = k == 0 ? t : t * (isdigit(last(t)) ? "" : "*") * power
        else
            minus = false
            t = "(" * join(parts, " + ") * ")" * power
            t = replace(t, "+ -" => "- ")
        end
        out = isempty(out) ? (minus ? "-" * t : t) : out * (minus ? " - " : " + ") * t
    end
    isempty(out) ? "0.0" : out
end

# The lines of the quotient: numerator, stroke (with the delay after it), denominator.
function quot_lines(A::Atoms, q::Quot)
    num = sp_mul(SP([mp_const(q.k)]), sp_product(q.num))
    top = sp_text(A, num)
    bottom = sp_text(A, sp_product(q.den))
    width = max(length(top), length(bottom))
    centred(t) = " "^((width - length(t)) ÷ 2) * t
    stroke = "-"^width
    if !isempty(q.tau)
        parts = mp_text(A, q.tau)
        tau = length(parts) == 1 ? parts[1] : "(" * join(parts, " + ") * ")"
        stroke *= " * exp(-" * tau * (isdigit(last(tau)) ? "" : "*") * "s)"
    end
    [centred(top), stroke, centred(bottom)]
end

# What `show` prints in the REPL, or nothing where it is no such quotient.
function tf_pretty(x::TF)
    A = Atoms()
    q = try
        quot_of(A, x, IdDict{Any,Any}())
    catch e
        e isa DivideError || e isa ArgumentError || rethrow()
        nothing
    end
    q === nothing && return nothing
    # (Too large to read, as written then.)
    length(q.num) + length(q.den) > 64 && return nothing
    join(quot_lines(A, q), "\n")
end
