# Parameters, and the transfer functions that are written with them: what the page's sliders
# are of. A part of the module ControlPlots (included at its end).
#
# In the file, a number that depends on parameters (EXPR) is a number, {"p": name} or
# {"op": name, "args": [...]}; a transfer function (TFX) is a tree of {"t": "poly", "num",
# "den"} (coefficients from the lowest power of s), {"t": "delay", "tau"}, {"t": "ref",
# "label"}, {"t": "zpk", ...}, {"t": "mul" | "div" | "add" | "sub", "args"}, {"t": "neg",
# "arg"}, {"t": "pow", "arg", "n"} and {"t": "minreal", "arg"}. What is written as factors
# stays factors: only sums of polynomials in s, and their multiples by a number, are one "poly"
# (also with a system of ControlSystems.jl that is a polynomial, as `s` of `tf("s")`).

# ---- Numbers that depend on parameters ----

"A number that depends on parameters: a parameter, or what is worked out of some."
abstract type Scalar end
# (A parameter or an expression of them is one thing in a broadcast: `w .* [0.8, 1, 1.2]`.)
Base.broadcastable(x::Scalar) = Ref(x)

"""
A parameter that [`control_plots_param`](@ref) declared: a number with a name, which the page
has a slider for. Arithmetic with it gives an expression of it, not a number.
"""
struct Param <: Scalar
    name::String
    default::Float64
    min::Float64
    max::Float64
    scale::String  # "linear" or "log"
    description::String
    tex::String  # how the page writes it, in TeX ("": from its name)
    visible::Bool  # whether it has an eye in the page, to show it as a line in the Bode plots
    show::Bool  # whether that line shows (the page's eye, set once for what is said)
end

# What is worked out of parameters: `op` of `args` (each a Float64 or a Scalar).
struct Call <: Scalar
    op::Symbol
    args::Vector{Any}
end

const Num = Union{Real,Scalar}
const FUNCTIONS = (:sqrt, :exp, :log, :sin, :cos, :tan, :abs)

# The parameters that were declared, in the order the page lists them, and the script that
# declared each. A script that declares a name again may be run again (as SENT), or only say
# the parameter anew: its parameters are then `STALE`, each until it is declared again, and
# when the script then sends a label again (so it is run again: `send`), those that are still
# stale are `GONE`, in the file only while a transfer function of the list names them.
# `PARAM_LAST`: by the script, the parameter it declared last in this run of it, which its
# next one stands after.
const PARAMS = Param[]
const STALE = Set{String}()
const GONE = Set{String}()
const PARAM_SENT = Dict{String,Set{String}}()
const PARAM_SCRIPT = Dict{String,String}()
const PARAM_LAST = Dict{String,String}()

function number(x::Real)
    isfinite(x) || throw(ArgumentError("control_plots: $(repr(x)) is not a finite number"))
    Float64(x)
end
number(x::Scalar) = x
number(x) = throw(ArgumentError(
    "control_plots: a number or an expression of parameters, not $(repr(x))"))
is0(x) = x isa Float64 && x == 0
is1(x) = x isa Float64 && x == 1

# What numbers alone give, which has to be a number (not too large for one, as 1e308 * 10).
function worked(f, what, a...)
    v = try
        Float64(f(a...))
    catch
        NaN
    end
    isfinite(v) || throw(ArgumentError(
        "control_plots: $what of " * join(number_text.(a), " and ") * " is not a finite number"))
    v
end

# The operations, with what is plain worked out at once (numbers among themselves, a
# product with 1, a sum with 0): the trees have nothing in them that says nothing.
function e_neg(a)
    a isa Float64 && return a == 0 ? 0.0 : -a
    a isa Call && a.op === :neg && return a.args[1]
    # (−(−2 a) is 2 a.)
    a isa Call && a.op === :mul && a.args[1] isa Float64 && a.args[1] < 0 &&
        return e_mul(-a.args[1], a.args[2])
    Call(:neg, Any[a])
end
function e_add(a, b)
    a isa Float64 && b isa Float64 && return worked(+, "the sum", a, b)
    is0(a) ? b : is0(b) ? a : Call(:add, Any[a, b])
end
function e_sub(a, b)
    a isa Float64 && b isa Float64 && return worked(-, "the difference", a, b)
    is0(b) ? a : is0(a) ? e_neg(b) : Call(:sub, Any[a, b])
end
function e_mul(a, b)
    a isa Float64 && b isa Float64 && return worked(*, "the product", a, b)
    (is0(a) || is0(b)) && return 0.0
    is1(a) && return b
    is1(b) && return a
    a isa Float64 && a == -1 && return e_neg(b)
    b isa Float64 && b == -1 && return e_neg(a)
    Call(:mul, Any[a, b])
end
function e_div(a, b)
    is0(b) && throw(ArgumentError("control_plots: $(expr_text(a)) is divided by 0"))
    a isa Float64 && b isa Float64 && return worked(/, "the quotient", a, b)
    is1(b) ? a : is0(a) ? 0.0 : Call(:div, Any[a, b])
end
function e_pow(a, b)
    a isa Float64 && b isa Float64 && return worked(^, "the power", a, b)
    is1(b) ? a : is0(b) ? 1.0 : Call(:pow, Any[a, b])
end
e_fn(op::Symbol, a) = a isa Float64 ? worked(getfield(Base, op), string(op), a) : Call(op, Any[a])

Base.:+(a::Scalar) = a
Base.:-(a::Scalar) = e_neg(a)
Base.inv(a::Scalar) = e_div(1.0, a)
for (f, e) in ((:+, :e_add), (:-, :e_sub), (:*, :e_mul), (:/, :e_div), (:^, :e_pow))
    @eval Base.$f(a::Scalar, b::Scalar) = $e(a, b)
    @eval Base.$f(a::Scalar, b::Real) = $e(a, number(b))
    @eval Base.$f(a::Real, b::Scalar) = $e(number(a), b)
end
Base.:^(a::Scalar, b::Integer) = e_pow(a, number(b))
Base.literal_pow(::typeof(^), a::Scalar, ::Val{n}) where {n} = e_pow(a, Float64(n))
Base.:^(::Irrational{:ℯ}, b::Scalar) = e_fn(:exp, b)
for f in FUNCTIONS
    @eval Base.$f(a::Scalar) = e_fn($(QuoteNode(f)), a)
end
# (What the page's own operations say too. Not `atan` and the like: the page has no such.)
Base.log10(a::Scalar) = e_div(e_fn(:log, a), log(10.0))
Base.log2(a::Scalar) = e_div(e_fn(:log, a), log(2.0))
Base.abs2(a::Scalar) = e_pow(a, 2.0)
Base.zero(::Scalar) = 0.0
Base.zero(::Type{<:Scalar}) = 0.0
Base.one(::Scalar) = 1.0
Base.one(::Type{<:Scalar}) = 1.0

# Where a number is needed, an expression of parameters is none: said so.
not_a_number(x) = throw(ArgumentError(
    "control_plots: $(expr_text(x)) is an expression of parameters, not a number: it can be " *
    "used in arithmetic, in control_plots_delay and with control_plots_s(). " *
    "nominal(x) gives the number that it is at the parameters' defaults"))
Base.float(x::Scalar) = not_a_number(x)
Base.isless(x::Scalar, ::Real) = not_a_number(x)
Base.isless(::Real, x::Scalar) = not_a_number(x)
Base.isless(x::Scalar, ::Scalar) = not_a_number(x)
Base.:<(x::Scalar, ::Real) = not_a_number(x)
Base.:<(::Real, x::Scalar) = not_a_number(x)
Base.:<=(x::Scalar, ::Real) = not_a_number(x)
Base.:<=(::Real, x::Scalar) = not_a_number(x)
# (Whether it is a number, asked with `==`, is as `<`: it is none. `isequal`, which a Dict
# asks with, says no.)
Base.:(==)(x::Scalar, ::Real) = not_a_number(x)
Base.:(==)(::Real, x::Scalar) = not_a_number(x)
Base.isequal(::Scalar, ::Real) = false
Base.isequal(::Real, ::Scalar) = false

# The parameters that an expression names, in the order they are met.
params_in!(out::Vector{Param}, x) = out
params_in!(out::Vector{Param}, x::Param) = (any(p -> p.name == x.name, out) || push!(out, x); out)
params_in!(out::Vector{Param}, x::Call) = (foreach(a -> params_in!(out, a), x.args); out)

# What a parameter is now: as it was declared last under its name.
function settings(p::Param)
    at = findfirst(q -> q.name == p.name, PARAMS)
    at === nothing ? p : PARAMS[at]
end

# The number that an expression is at the parameters' defaults (NaN where it is none).
at_defaults(x::Float64) = x
at_defaults(x::Param) = settings(x).default
function at_defaults(x::Call)
    a = Float64[at_defaults(arg) for arg in x.args]
    try
        x.op === :add ? a[1] + a[2] : x.op === :sub ? a[1] - a[2] : x.op === :mul ? a[1] * a[2] :
        x.op === :div ? a[1] / a[2] : x.op === :pow ? a[1]^a[2] : x.op === :neg ? -a[1] :
        Float64(getfield(Base, x.op)(a[1]))
    catch
        NaN
    end
end

# "ζ = 0.7, ω = 20": the defaults of the parameters that an expression names.
defaults_said(x) = defaults_said(params_in!(Param[], x))
function defaults_said(named::Vector{Param})
    isempty(named) && return "no parameter"
    "the default" * (length(named) > 1 ? "s " : " ") *
        join(("$(p.name) = $(number_text(settings(p).default))" for p in named), ", ")
end

# The number that an expression is at the defaults, which has to be one: `what` it is of.
function finite(x, what)
    v = at_defaults(x)
    isfinite(v) || throw(ArgumentError(
        "control_plots: $what, $(expr_text(x)), is not a finite number ($v) at " *
        defaults_said(x)))
    v
end

"""
    control_plots_param(name, default; min, max, scale = :linear, description = "",
                        tex = "", visible = false, show = false) -> parameter

Declare a parameter of the page http://control_plots.localhost: a number that the page has a
slider for, from `min` to `max`, at `default` until it is moved. What comes back stands for it
in arithmetic (`+ - * / ^`, `sqrt exp log sin cos tan abs`; not where a number has to be
known, as in `ζ < 1` or `ζ == 0.7`), and a transfer function that is
written with it and [`control_plots_s`](@ref) follows the slider in the page:

    s = control_plots_s()
    ζ = control_plots_param("ζ", 0.7; min = 0.1, max = 1.5, description = "Damping")
    ω = control_plots_param("ω", 20; scale = :log)
    τ = control_plots_param("τ", 0.02; description = "Delay of the loop")
    G = 4 / (s^2 - 2.25) * ω^2 / (s^2 + 2ζ * ω * s + ω^2) * exp(-τ * s)
    control_plots_add(G)

- `min`, `max`: the ends of the slider. Without them, on a linear scale from 0 to twice the
  default (from −1 to 1 for a default of 0), on a logarithmic one from a tenth of the default
  to ten times it. `min < max`, and the default is within them.
- `scale`: `:linear` or `:log` (the slider's steps are then factors: for a frequency or a
  gain). A logarithmic scale is of positive numbers.
- `description`: a longer text, which the page shows when the name is pointed at. It can
  have maths, `\$…\$` (in a `raw"…"` string, where `\$` is no interpolation).
- `tex`: how the page writes the parameter, in TeX (`raw"\\omega_{\\text{slosh}}"`), in the
  formulas and on its slider; the name stays what Julia prints and "Code" writes. Without
  it, TeX made of the name (`w_slosh` as ``w_{slosh}``).
- `visible`: `true` to have an eye after its name in the page, which shows it as a line
  across the Bode and sensitivity plots, at its value as a frequency, to drag. Default:
  `false`, no eye.
- `show`: `true` to have that line show (the eye open; `visible` too, then). The page does
  so when it is said, and its eye is the user's after that. Default: `false`.

The page lists the parameters in the order they are declared. A name that is declared again
is that parameter with what is said now, in its place (expressions that were written with it
before follow: a parameter is its name). Of a script that is run again in the same session,
the page has the parameters that it declares now, in that order, and those of before that a
transfer function of the list still names. [`nominal`](@ref) gives the number
that an expression is at the defaults.
"""
function control_plots_param(name, default; min = nothing, max = nothing, scale = :linear,
                             description = "", tex = "", visible::Bool = false,
                             show::Bool = false)
    what = "control_plots_param"
    text = name isa Union{AbstractString,Symbol,AbstractChar} ? String(strip(string(name))) : ""
    isempty(text) && throw(ArgumentError("$what: the name is a text, as \"ζ\", and not empty"))
    by = lowercase(string(scale))
    by in ("linear", "log") || throw(ArgumentError(
        "$what: scale is :linear or :log, not $(repr(scale))"))
    for (x, of) in ((default, "the default"), (min, "min"), (max, "max"))
        x === nothing && of != "the default" && continue
        x isa Real && isfinite(x) || throw(ArgumentError(
            "$what: $of of $(repr(text)) is a finite number, not $(repr(x))"))
    end
    d = Float64(default)
    by == "log" && d <= 0 && throw(ArgumentError(
        "$what: a logarithmic scale is of positive numbers, and the default of $(repr(text)) " *
        "is $(number_text(d))"))
    lo = min !== nothing ? Float64(min) : by == "log" ? d / 10 : d > 0 ? 0.0 : d < 0 ? 2d : -1.0
    hi = max !== nothing ? Float64(max) : by == "log" ? d * 10 : d > 0 ? 2d : d < 0 ? 0.0 : 1.0
    isfinite(lo) && isfinite(hi) || throw(ArgumentError(
        "$what: the default of $(repr(text)), $(number_text(d)), is too large for the ends " *
        "of its slider to be found from it: say `min` and `max`"))
    lo < hi || throw(ArgumentError(
        "$what: min is less than max, and of $(repr(text)) they are $(number_text(lo)) and " *
        number_text(hi)))
    lo <= d <= hi || throw(ArgumentError(
        "$what: the default of $(repr(text)), $(number_text(d)), is not within " *
        "$(number_text(lo)) and $(number_text(hi))"))
    by == "log" && lo <= 0 && throw(ArgumentError(
        "$what: a logarithmic scale is of positive numbers, and min of $(repr(text)) is " *
        number_text(lo)))
    said = description === nothing ? "" : String(strip(string(description)))
    p = Param(text, d, lo, hi, by, said, tex === nothing ? "" : String(strip(string(tex))),
              visible || show, show)
    start_run()
    script = script_of()
    first = false
    if !isempty(script)
        sent = get!(Set{String}, PARAM_SENT, script)
        if text in sent
            # (Run again: its parameters are of before, until it declares them again.)
            empty!(sent)
            union!(STALE, (q.name for q in PARAMS if get(PARAM_SCRIPT, q.name, "") == script))
            delete!(PARAM_LAST, script)
            first = true
        end
        push!(sent, text)
    end
    register(p, script, first)
    write_state()
    p
end

# A parameter into the list: in the place of the one of its name, and, of a script, after
# the one that the script declared before it (so the list is in the order of the script as
# it is now); `stay`: where it was whatever is before it.
function register(p::Param, script = "", stay = false)
    delete!(STALE, p.name)
    delete!(GONE, p.name)
    PARAM_SCRIPT[p.name] = script
    at = findfirst(q -> q.name == p.name, PARAMS)
    before = isempty(script) || stay ? nothing : get(PARAM_LAST, script, nothing)
    after = before === nothing ? nothing : findfirst(q -> q.name == before, PARAMS)
    if after === nothing
        at === nothing ? push!(PARAMS, p) : (PARAMS[at] = p)
    elseif at !== nothing && at == after + 1
        PARAMS[at] = p
    else
        at === nothing || deleteat!(PARAMS, at)
        after = findfirst(q -> q.name == before, PARAMS)
        insert!(PARAMS, after + 1, p)
    end
    isempty(script) || (PARAM_LAST[script] = p.name)
    nothing
end

# The file's `params`: those that are declared, and of those of a run before or of a script
# that has nothing in the list any more, the ones that a transfer function of the list still
# names.
function params_said()
    used = Set{String}()
    for e in SYSTEMS
        par = get(e, "parametric", nothing)
        par === nothing || union!(used, par["params"])
    end
    said(p) = Dict{String,Any}("name" => p.name, "value" => p.default, "min" => p.min,
        "max" => p.max, "scale" => p.scale, "description" => p.description,
        # (Only where it is said: else the file is as before there was `tex`.)
        (isempty(p.tex) ? () : ("tex" => p.tex,))...,
        (p.visible ? ("visible" => true,) : ())..., (p.show ? ("show" => true,) : ())...)
    # (Nor those of another script than the one that called last, once nothing of that
    # script is in the list any more, as when the next script's G took the place of its G:
    # they are back when it is run again.)
    scripts = Set{String}(get(e, "script", "") for e in SYSTEMS)
    # (A script that has sent nothing yet has its parameters: it may only declare them.)
    left(p) = (s = get(PARAM_SCRIPT, p.name, "");
               !isempty(s) && s != CALLER[] && haskey(SENT, s) && !(s in scripts))
    [said(p) for p in PARAMS if p.name in used || !(p.name in GONE || left(p))]
end

# A script is run again (it sends a label that it sent already): of its parameters, those
# that it has not declared in this run are of before.
function params_of_before(script)
    union!(GONE, (n for n in STALE if get(PARAM_SCRIPT, n, "") == script))
    nothing
end

# ---- Transfer functions that are written with s ----

"""
A transfer function as it is written, with [`control_plots_s`](@ref), parameters
([`control_plots_param`](@ref)), numbers and systems of ControlSystems.jl: its factors as they
were written, not multiplied out. It is written with `s = tf("s")` of ControlSystems.jl as well.

To Julia it is a system as others: `+ - * / ^`, `feedback`, `series`, `parallel` and `minreal`
keep it a formula, and what ControlSystems.jl works out of a system (`poles`, `bode`, `step`,
`margin`, `ss`, ...) it works out of [`nominal`](@ref)`(G)`, the system at the parameters'
defaults. In the REPL it shows as its formula, with the parameters that it names under it.
"""
abstract type TF end

# A polynomial in s over another: the coefficients (each a Float64 or a Scalar) from the
# lowest power. "Pure": over 1.
mutable struct Poly <: TF
    num::Vector{Any}
    den::Vector{Any}
    # What it was written as, where it is another polynomial times or over a factor without
    # s (`g * K_lead`, which is one polynomial with g in its coefficients): the product or
    # the quotient, or that polynomial itself (times 1). See `written`.
    from::Any
end
Poly(num, den) = Poly(num, den, nothing)
# e^(−s tau).
mutable struct Delay <: TF
    tau::Any
end
# A system of ControlSystems.jl, and what `describe` says of it (once it is asked).
mutable struct Leaf <: TF
    sys::Any
    entry::Any
end
Leaf(sys) = Leaf(sys, nothing)
# :mul, :div, :add, :sub of two, :neg of one.
mutable struct Op <: TF
    op::Symbol
    args::Vector{Any}
end
mutable struct Pow <: TF
    arg::Any
    n::Int
end
# `minreal` of what is written: the page cancels its poles and zeros that are one, at the
# parameters' values (nothing is simplified here).
mutable struct Minreal <: TF
    arg::Any
end

const Sym = Union{Scalar,TF}

trim(c) = (c = collect(Any, c); while length(c) > 1 && is0(c[end]); pop!(c); end; c)
poly(num, den = Any[1.0]) = Poly(trim(num), trim(den))
lift(x::Num) = Poly(Any[number(x)], Any[1.0])
lift(x::TF) = x
pure(x) = x isa Poly && length(x.den) == 1 && is1(x.den[1])
constant(x) = pure(x) && length(x.num) == 1
# (A pure polynomial of one term, c s^k.)
monomial(x) = pure(x) && all(is0, @view x.num[1:end-1])
scaled(c, f, k) = Any[f(a, k) for a in c]
# (The polynomial `p` is `of`, a polynomial with s in it, times or over a factor: `from`.)
function from!(p::Poly, of, k, op::Symbol, args)
    constant(of) || (p.from = is1(k) ? of : Op(op, args))
    p
end
# A polynomial as it was written, where that names a part that `named` says has a label of
# its own (`g * K_lead` with K_lead in the page's list: g times K_lead, not the polynomial
# with g in its coefficients); else itself.
function written(n, named)
    n isa Poly && n.from !== nothing || return n
    f = n.from
    of = f isa Poly ? f : f.args[findfirst(!constant, f.args)]
    named(of) || written(of, named) !== of ? f : n
end
coefficient(c, i) = i <= length(c) ? c[i] : 0.0
merged(f, a, b) = Any[f(coefficient(a, i), coefficient(b, i)) for i in 1:max(length(a), length(b))]

t_add(a, b) = pure(a) && pure(b) ? poly(merged(e_add, a.num, b.num)) : Op(:add, Any[a, b])
t_sub(a, b) = pure(a) && pure(b) ? poly(merged(e_sub, a.num, b.num)) : Op(:sub, Any[a, b])
t_neg(a) = a isa Poly ? poly(Any[e_neg(c) for c in a.num], a.den) : Op(:neg, Any[a])
function t_mul(a, b)
    if constant(a)
        k = a.num[1]
        b isa Poly &&
            return from!(poly(Any[e_mul(k, c) for c in b.num], b.den), b, k, :mul, Any[a, b])
        return is1(k) ? b : Op(:mul, Any[a, b])
    elseif constant(b)
        k = b.num[1]
        a isa Poly && return from!(poly(scaled(a.num, e_mul, k), a.den), a, k, :mul, Any[a, b])
        return is1(k) ? a : Op(:mul, Any[a, b])
    elseif monomial(a) && monomial(b)
        return poly(vcat(Any[0.0 for _ in 3:length(a.num)+length(b.num)],
                         Any[e_mul(a.num[end], b.num[end])]))
    end
    Op(:mul, Any[a, b])
end
function t_div(a, b)
    if constant(b)
        k = b.num[1]
        is0(k) && throw(ArgumentError("control_plots: $(tf_text(a)) is divided by 0"))
        a isa Poly && return from!(poly(scaled(a.num, e_div, k), a.den), a, k, :div, Any[a, b])
        return is1(k) ? a : Op(:div, Any[a, b])
    elseif constant(a) && b isa Poly
        k = a.num[1]
        pure(b) && return poly(Any[k], b.num)
        length(b.num) == 1 && return poly(Any[e_div(e_mul(k, c), b.num[1]) for c in b.den])
        return poly(Any[e_mul(k, c) for c in b.den], b.num)
    end
    Op(:div, Any[a, b])
end
function t_pow(a, n::Integer)
    n == 1 && return a
    n == 0 && return lift(1.0)
    constant(a) && return lift(e_pow(a.num[1], Float64(n)))
    if monomial(a)
        n < 0 && return t_div(lift(1.0), t_pow(a, -n))
        return poly(vcat(Any[0.0 for _ in 1:(length(a.num)-1)*n],
                         Any[e_pow(a.num[end], Float64(n))]))
    end
    Pow(a, Int(n))
end
# `minreal` (of ControlSystems.jl, in ext/): the poles and zeros that are one cancelled, at
# whatever values the parameters have. (A polynomial has nothing to cancel, and what was made
# minimal is so.)
t_minreal(a::TF) = (a isa Minreal || pure(a)) ? a : Minreal(a)

Base.:+(a::TF) = a
Base.:-(a::TF) = t_neg(a)
Base.inv(a::TF) = t_div(lift(1.0), a)
Base.zero(::TF) = lift(0.0)
Base.zero(::Type{<:TF}) = lift(0.0)
Base.one(::TF) = lift(1.0)
Base.one(::Type{<:TF}) = lift(1.0)
for (f, t) in ((:+, :t_add), (:-, :t_sub), (:*, :t_mul), (:/, :t_div))
    @eval Base.$f(a::TF, b::TF) = $t(a, b)
    @eval Base.$f(a::TF, b::Num) = $t(a, lift(b))
    @eval Base.$f(a::Num, b::TF) = $t(lift(a), b)
end
Base.:^(a::TF, n::Integer) = t_pow(a, n)
Base.literal_pow(::typeof(^), a::TF, ::Val{n}) where {n} = a^n
function Base.:^(a::TF, n::Real)
    isinteger(n) || throw(ArgumentError(
        "control_plots: a transfer function is taken to a whole power, not to $(repr(n))"))
    t_pow(a, Int(n))
end
Base.:^(a::TF, n::Scalar) = throw(ArgumentError(
    "control_plots: a transfer function is taken to a whole power, not to one that depends " *
    "on a parameter ($(expr_text(n)))"))
Base.:^(a::Real, b::TF) = a === ℯ ? exp(b) : exp(log(a) * b)
Base.:^(a::Scalar, b::TF) = exp(log(a) * b)
function Base.exp(a::TF)
    constant(a) && return lift(e_fn(:exp, a.num[1]))
    pure(a) && length(a.num) == 2 && is0(a.num[1]) || throw(ArgumentError(
        "control_plots: exp of what depends on s is a delay, exp(-τ*s) with τ a number or " *
        "an expression of parameters (the response comes later, never sooner); this is " *
        "exp($(tf_text(a)))"))
    tau = e_neg(a.num[2])
    tau isa Float64 && tau < 0 && throw(ArgumentError(
        "control_plots: a delay is not negative, and exp($(tf_text(a))) is one of " *
        "$(number_text(tau)) s (a delay is exp(-τ*s))"))
    control_plots_delay(tau)
end
for f in FUNCTIONS
    f === :exp && continue
    @eval function Base.$f(a::TF)
        constant(a) && return lift(e_fn($(QuoteNode(f)), a.num[1]))
        throw(ArgumentError(string("control_plots: ", $(string(f)), " of what depends on s (",
                                   tf_text(a), ") is no transfer function that the page knows")))
    end
end
not_a_number(x::TF) = throw(ArgumentError(
    "control_plots: $(tf_text(x)) is a transfer function written with control_plots_s(), " *
    "not a number"))
Base.float(x::TF) = not_a_number(x)
for T in (:Float64, :Float32, :Int, :ComplexF64)
    @eval Base.convert(::Type{$T}, x::Sym) = not_a_number(x)
    @eval Base.$T(x::Sym) = not_a_number(x)
end

"""
    control_plots_s() -> s

The `s` of a transfer function that is written as a formula, with numbers, parameters
([`control_plots_param`](@ref)) and systems of ControlSystems.jl:

    s = control_plots_s()
    k = control_plots_param("k", 2; scale = :log)
    C = k * (s + 1) / s
    G = 1 / (s^2 + 0.4s + 1) * exp(-0.1s)
    control_plots_add(C)
    control_plots_add(G)
    control_plots_derive("L", C * G)

It stays as it is written: a sum of powers of s with their coefficients is one polynomial, and
a product or a quotient of such keeps its factors (nothing is multiplied out, so each
polynomial is of a low order). `+ - * /` and whole powers are there, `exp(-τ * s)` for a delay
(as [`control_plots_delay`](@ref)), and a system of ControlSystems.jl in it (`tf`, `zpk`, `ss`,
also with a delay) is a part as any other. (`tf` itself takes numbers only: with parameters
for coefficients, it is [`control_plots_tf`](@ref).) The delays of a quotient may not add up
to less than none: `1 / exp(-τ * s)` is no system. [`control_plots_add`](@ref) and
[`control_plots_derive`](@ref) send it to the page, which works it out again whenever a
parameter's slider is moved; [`nominal`](@ref) gives the system of
ControlSystems.jl that it is at the parameters' defaults.
"""
control_plots_s() = Poly(Any[0.0, 1.0], Any[1.0])

"""
    control_plots_delay(τ) -> transfer function

A delay of `τ` seconds, e^(−τ s), with `τ` a number or an expression of parameters
([`control_plots_param`](@ref)): what `exp(-τ * control_plots_s())` is too (and, with
ControlSystems.jl, `delay(τ)` of a parameter).

    τ = control_plots_param("τ", 0.02; max = 0.2)
    G = 1 / (s + 1) * control_plots_delay(τ)
"""
function control_plots_delay(tau)
    t = number(tau)
    t isa Float64 && t < 0 && throw(ArgumentError(
        "control_plots: a delay is not negative, and this one is $(number_text(t)) s"))
    Delay(t)
end

"""
    control_plots_tf(num, den) -> transfer function

The transfer function with the coefficients `num` over `den`, each from the highest power of
s, as `tf(num, den)` of ControlSystems.jl takes them, but of numbers and of expressions of
parameters ([`control_plots_param`](@ref)); a number alone is a list of one. It is what the
same written out with [`control_plots_s`](@ref) is, as one polynomial over another:

    G = control_plots_tf([ω^2], [1, 2ζ * ω, ω^2])        # ω^2 / (s^2 + 2ζ * ω * s + ω^2)
"""
function control_plots_tf(num, den)
    what = "control_plots_tf"
    top, bottom = (Any[number(x) for x in (c isa Num ? (c,) : c)] for c in (num, den))
    (isempty(top) || isempty(bottom)) && throw(ArgumentError(
        "$what: the coefficients of a numerator and of a denominator, neither empty"))
    all(is0, bottom) && throw(ArgumentError("$what: the denominator is 0"))
    poly(reverse(top), reverse(bottom))
end

# ---- What a transfer function is at the defaults ----

# Each part of a transfer function once, however often it is used in it.
function each_part(f, n::TF, seen = IdDict{Any,Nothing}())
    haskey(seen, n) && return
    seen[n] = nothing
    f(n)
    n isa Union{Pow,Minreal} ? each_part(f, n.arg, seen) :
    n isa Op ? foreach(a -> each_part(f, a, seen), n.args) : nothing
    nothing
end

# The frequency response at the frequencies `w` (rad/s). (Of a system of ControlSystems.jl:
# in ext/.)
respond(G, w) = throw(ArgumentError("control_plots: no frequency response of a $(typeof(G))"))
values_of(c, what) = Float64[finite(x, what) for x in c]
function delay_of(n::Delay)
    tau = finite(n.tau, "the delay")
    tau < 0 && throw(ArgumentError(
        "control_plots: a delay is not negative, and $(expr_text(n.tau)) is " *
        "$(number_text(tau)) s at $(defaults_said(n.tau))"))
    tau
end
function denominator_of(n::Poly)
    den = values_of(n.den, "a coefficient")
    all(iszero, den) && throw(ArgumentError(
        "control_plots: the denominator $(poly_show(n.den, false)[1]) is 0 at " *
        defaults_said(foldl(params_in!, n.den; init = Param[]))))
    den
end
respond(n::TF, w) = respond!(IdDict{Any,Vector{ComplexF64}}(), n, Float64.(w))
# (`done`: what its parts are, each worked out once.)
function respond!(done, n::TF, w)
    get!(done, n) do
        s = complex.(0.0, w)
        if n isa Poly
            num, den = values_of(n.num, "a coefficient"), denominator_of(n)
            ComplexF64[evalpoly(x, num) / evalpoly(x, den) for x in s]
        elseif n isa Delay
            tau = delay_of(n)
            ComplexF64[exp(-x * tau) for x in s]
        elseif n isa Leaf
            ComplexF64.(respond(n.sys, w))
        elseif n isa Pow
            respond!(done, n.arg, w) .^ n.n
        elseif n isa Minreal
            respond!(done, n.arg, w)
        elseif n.op === :neg
            -respond!(done, n.args[1], w)
        else
            a, b = respond!(done, n.args[1], w), respond!(done, n.args[2], w)
            n.op === :mul ? a .* b : n.op === :div ? a ./ b : n.op === :add ? a .+ b : a .- b
        end
    end
end

function leaf_entry(n::Leaf)
    n.entry === nothing && (n.entry = describe(n.sys)::Dict{String,Any})
    n.entry
end

# How long a transfer function delays what goes in, at the least (`least`) or at the most:
# the delays of a product add up, those of a quotient are taken off, and a sum has the least
# of its two (the most, for how long its response goes on turning).
function delay_in(n::TF, least::Bool, done = IdDict{Any,Float64}())
    get!(done, n) do
        if n isa Poly
            0.0
        elseif n isa Delay
            delay_of(n)
        elseif n isa Leaf
            e = leaf_entry(n)
            # (Of one kept as samples, as a system with several delays is, it is not known.)
            e["kind"] == "zpk" ? Float64(e["delay"]) : NaN
        elseif n isa Pow
            (least ? n.n : abs(n.n)) * delay_in(n.arg, least, done)
        elseif n isa Minreal
            delay_in(n.arg, least, done)
        elseif n.op === :neg
            delay_in(n.args[1], least, done)
        else
            a, b = delay_in(n.args[1], least, done), delay_in(n.args[2], least, done)
            n.op === :mul ? a + b : n.op === :div ? (least ? a - b : a + b) :
            least ? min(a, b) : max(a, b)
        end
    end
end

# Whether what comes out is never ahead of what goes in: the delays of a quotient, as
# 1 / exp(-τ*s), may not add up to less than none.
function causal(G::TF)
    tau = delay_in(G, true)
    most = delay_in(G, false)
    # (Not known where a part is kept as samples: the page then says what it is.)
    (isnan(tau) || tau >= -1e-12 * most) && return
    named = Param[]
    each_part(n -> n isa Delay && params_in!(named, n.tau), G)
    text = tf_text(G)
    throw(ArgumentError(
        "control_plots: a delay is not negative, and the delays of " *
        (length(text) > 200 ? first(text, 200) * "…" : text) *
        " add up to $(number_text(round(tau; sigdigits = 6))) s at $(defaults_said(named)): " *
        "what comes out would be ahead of what goes in"))
end

# Zeros, poles, gain and delay, of what is a rational function with one delay. (The delay
# of a part can be less than 0: of the whole it is not, see `causal`.)
struct Fixed
    z::Vector{ComplexF64}
    p::Vector{ComplexF64}
    k::Float64
    tau::Float64
end
const NOTHING_FIXED = Fixed(ComplexF64[], ComplexF64[], 0.0, 0.0)
# (Above this order, the numbers of a sum say nothing any more: it is sent as samples.)
const FIXED_MOST = 400

# A polynomial's coefficients (the lowest power first) without those at its top that are
# nothing: 0, or so small that the root they give would lie 2^52 times further out than
# every other root can be (by Fujiwara's bound). As the page has it (`trimmed`): this does
# not change with the unit of time, as "small beside the other coefficients" would.
function trimmed(c::Vector{Float64})
    n = length(c)
    while n >= 1 && c[n] == 0
        n -= 1
    end
    while n >= 3 && c[n - 1] != 0
        most = 0.0
        for k in 1:n-2
            most = max(most, abs(c[n - 1 - k] / c[n - 1])^(1 / k))
        end
        (abs(c[n - 1] / c[n]) > 2.0^52 * 2 * most && most != 0) || break
        n -= 1
        while n >= 1 && c[n] == 0
            n -= 1
        end
    end
    c[1:n]
end

# The roots of a polynomial, from its coefficients (the lowest power first).
function poly_roots(c::Vector{Float64})
    hi = findlast(!iszero, c)
    hi === nothing && return ComplexF64[]
    lo = findfirst(!iszero, c)
    c = c[lo:hi]
    n = length(c) - 1
    found = zeros(ComplexF64, lo - 1)
    n == 0 && return found
    M = zeros(Float64, n, n)
    for i in 1:n
        M[1, i] = -c[n + 1 - i] / c[end]
        i < n && (M[i + 1, i] = 1.0)
    end
    vcat(found, ComplexF64.(LinearAlgebra.eigvals(M)))
end
# The coefficients of the polynomial with these roots (the lowest power first).
function expanded(roots)
    c = ComplexF64[1]
    for r in roots
        c = vcat(0, c) .- vcat(c .* r, 0)
    end
    c
end
function times(a, b)
    c = zeros(ComplexF64, length(a) + length(b) - 1)
    for i in eachindex(a), j in eachindex(b)
        c[i + j - 1] += a[i] * b[j]
    end
    c
end

# Two lists of roots without those that both have: (in both, only in a, only in b).
function shared(a, b)
    both, only_a, only_b = ComplexF64[], ComplexF64[], collect(ComplexF64, b)
    for r in a
        j = findfirst(x -> abs(x - r) <= 1e-9 * max(abs(r), 1e-300), only_b)
        j === nothing ? push!(only_a, r) : (push!(both, r); deleteat!(only_b, j))
    end
    both, only_a, only_b
end
# (A product or a quotient: a zero of the one that is a pole of the other is neither.)
function fixed_product(z, p, k, tau)
    _, z, p = shared(z, p)
    Fixed(z, p, k, tau)
end

# A sum (sign 1) or a difference (−1) of two, over what both have for poles.
function fixed_sum(a::Fixed, b::Fixed, sign)
    b = Fixed(b.z, b.p, sign * b.k, b.tau)
    a.k == 0 && return b
    b.k == 0 && return a
    abs(a.tau - b.tau) <= 1e-12 * max(abs(a.tau), abs(b.tau)) || return nothing
    both, only_a, only_b = shared(a.p, b.p)
    max(length(a.z) + length(only_b), length(b.z) + length(only_a)) > FIXED_MOST && return nothing
    x = a.k .* times(expanded(a.z), expanded(only_b))
    y = b.k .* times(expanded(b.z), expanded(only_a))
    c = ComplexF64[coefficient(x, i) + coefficient(y, i) for i in 1:max(length(x), length(y))]
    all(isfinite, c) || return nothing
    maximum(abs ∘ imag, c) <= 1e-9 * maximum(abs, c) || return nothing
    c = trimmed(real.(c))
    isempty(c) && return NOTHING_FIXED
    fixed_product(poly_roots(c), vcat(both, only_a, only_b), c[end], a.tau)
end

# (`minreal`: a zero and a pole that are one to `sqrt(eps())` of their size are neither.)
function cancelled(f::Fixed)
    z, p = collect(f.z), ComplexF64[]
    most = maximum(abs, vcat(f.z, f.p); init = 0.0)
    for r in f.p
        near = sqrt(eps()) * max(abs(r), most * 1e-8, floatmin())
        j = findfirst(x -> abs(x - r) <= near, z)
        j === nothing ? push!(p, r) : deleteat!(z, j)
    end
    Fixed(z, p, f.k, f.tau)
end

fixed(n::TF) = fixed!(IdDict{Any,Any}(), n)
function fixed!(done, n::TF)
    get!(done, n) do
        if n isa Poly
            num = trimmed(values_of(n.num, "a coefficient"))
            den = trimmed(denominator_of(n))
            return isempty(num) ? NOTHING_FIXED :
                   fixed_product(poly_roots(num), poly_roots(den), num[end] / den[end], 0.0)
        elseif n isa Delay
            return Fixed(ComplexF64[], ComplexF64[], 1.0, delay_of(n))
        elseif n isa Leaf
            e = leaf_entry(n)
            return e["kind"] == "zpk" ? Fixed(e["zeros"], e["poles"], e["gain"], e["delay"]) :
                   nothing
        end
        a = fixed!(done, n isa Union{Pow,Minreal} ? n.arg : n.args[1])
        a === nothing && return nothing
        n isa Minreal && return cancelled(a)
        if n isa Pow
            a.k == 0 && n.n < 0 && throw(ArgumentError(
                "control_plots: $(tf_text(n.arg)) is 0 at the parameters' defaults, and " *
                "something is divided by it"))
            a.k == 0 && return NOTHING_FIXED
            z, p = n.n > 0 ? (a.z, a.p) : (a.p, a.z)
            m = abs(n.n)
            m * (length(z) + length(p)) > 20 * FIXED_MOST && return nothing
            return Fixed(repeat(z, m), repeat(p, m), a.k^n.n, a.tau * n.n)
        end
        n.op === :neg && return Fixed(a.z, a.p, -a.k, a.tau)
        b = fixed!(done, n.args[2])
        b === nothing && return nothing
        if n.op === :mul
            (a.k == 0 || b.k == 0) && return NOTHING_FIXED
            return fixed_product(vcat(a.z, b.z), vcat(a.p, b.p), a.k * b.k, a.tau + b.tau)
        elseif n.op === :div
            b.k == 0 && throw(ArgumentError(
                "control_plots: $(tf_text(n.args[2])) is 0 at the parameters' defaults, and " *
                "something is divided by it"))
            a.k == 0 && return NOTHING_FIXED
            return fixed_product(vcat(a.z, b.p), vcat(a.p, b.z), a.k / b.k, a.tau - b.tau)
        end
        fixed_sum(a, b, n.op === :add ? 1.0 : -1.0)
    end
end

# The frequencies of the parts themselves (rad/s).
function own_frequencies(G::TF)
    own = Float64[]
    each_part(G) do n
        if n isa Poly
            append!(own, abs.(poly_roots(values_of(n.num, "a coefficient"))))
            append!(own, abs.(poly_roots(values_of(n.den, "a coefficient"))))
        elseif n isa Delay
            tau = delay_of(n)
            tau > 0 && push!(own, 1 / tau)
        elseif n isa Leaf
            e = leaf_entry(n)
            if e["kind"] == "zpk"
                append!(own, abs.(e["zeros"]), abs.(e["poles"]))
                e["delay"] > 0 && push!(own, 1 / e["delay"])
            else
                append!(own, e["span"])
            end
        end
    end
    own
end

# Frequencies that tell two responses apart: across where the system's own are.
function test_frequencies(own)
    own = filter(x -> isfinite(x) && x > 0, own)
    lo, hi = isempty(own) ? (0.1, 10.0) : (minimum(own) / 10, maximum(own) * 10)
    exp10.(range(log10(lo), log10(hi), length = 24)) .* 1.0372
end

# A response as samples, dense enough to read between: closer where it changes fast, else
# evenly in the logarithm of the frequency, from a thousandth of the system's lowest own
# frequency to a thousand times its highest. Delays turn the phase ever faster, so from where
# they turn it by a quarter of a radian between two samples on, the samples are that far apart
# instead, as far up as `most` allows. `respond(w)`: the response at these frequencies;
# `decade`: samples to a decade; `step`: more where the gain (its logarithm) or the phase
# (rad) changes by more between two.
function sampled(respond, own, tau; decade = 400, most = 20000, step = (0.03, 0.3))
    own = filter(x -> isfinite(x) && x > 0, own)
    isempty(own) && (own = [1.0])
    span = (minimum(own), maximum(own))
    lo, hi = span[1] / 1e3, span[2] * 1e3
    by = log(10) / decade
    # (Below `turn`, the samples are closer than 0.25/tau.)
    turn = tau > 0 ? min(hi, max(lo * 10, 0.25 / (tau * by))) : hi
    n = clamp(ceil(Int, log(turn / lo) / by) + 1, 2, most)
    w = exp.(range(log(lo), log(turn), length = n))
    if turn < hi
        rest = min(most ÷ 2 - n, ceil(Int, (hi - turn) * 4 * tau))
        rest > 0 && append!(w, turn .+ (1:rest) .* (0.25 / tau))
    end
    r = respond(w)
    # More of them where the response changes fast (a sharp resonance), until it does not.
    for _ in 1:12
        at = [i for i in 1:length(w)-1 if !(abs(log(abs(r[i + 1] / r[i]))) <= step[1] &&
                                           abs(angle(r[i + 1] / r[i])) <= step[2])]
        (isempty(at) || length(w) + length(at) > most) && break
        more = [sqrt(w[i] * w[i + 1]) for i in at]
        order = sortperm(vcat(w, more))
        w, r = vcat(w, more)[order], vcat(r, respond(more))[order]
    end
    phase = angle.(r)
    for i in 2:length(w)  # not wrapped: each the nearest to the one before
        phase[i] -= 2pi * round((phase[i] - phase[i - 1]) / 2pi)
    end
    Dict{String,Any}("kind" => "samples", "w" => w, "mag" => abs.(r), "phase" => phase,
                     "span" => span)
end

zpk_at(s, f::Fixed) = f.k * prod(s .- f.z; init = complex(1.0)) /
                      prod(s .- f.p; init = complex(1.0)) * exp(-s * f.tau)

# What the file says of a transfer function that is written with s, as it is at the
# defaults: zeros, poles, gain and delay where it is that (checked against its response),
# else samples.
function numbers(G::TF)
    causal(G)
    own = own_frequencies(G)
    f = fixed(G)
    if f !== nothing && isfinite(f.k) && all(isfinite, f.z) && all(isfinite, f.p)
        f = Fixed(f.z, f.p, f.k, max(f.tau, 0.0))
        w = test_frequencies(vcat(abs.(f.z), abs.(f.p), f.tau > 0 ? [1 / f.tau] : Float64[]))
        want = respond(G, w)
        if all(i -> abs(zpk_at(im * w[i], f) - want[i]) <= 1e-6 * max(abs(want[i]), 1e-300),
               eachindex(w))
            return Dict{String,Any}("kind" => "zpk", "zeros" => f.z, "poles" => f.p,
                                    "gain" => f.k, "delay" => f.tau)
        end
    end
    lag = delay_in(G, false)
    entry = sampled(w -> respond(G, w), own, isnan(lag) ? 0.0 : lag)
    # (The file has numbers only.)
    all(isfinite, entry["mag"]) && all(isfinite, entry["phase"]) || throw(ArgumentError(
        "control_plots: the response of this transfer function is not a finite number at " *
        "every frequency, at the parameters' defaults"))
    entry
end

"""
    nominal(x)
    control_plots_value(x)

What `x` is at the parameters' nominal values, their defaults ([`control_plots_param`](@ref)):
of a parameter or an expression of parameters, the number; of a transfer function written with
them, the system of ControlSystems.jl (which has to be loaded), to go on with there:

    ω = control_plots_param("ω", 20)
    G = ω^2 / (s^2 + 1.4ω * s + ω^2)
    nominal(2ω)                           # 40.0
    step(nominal(G))

(A number is itself, and so is a system of ControlSystems.jl. What ControlSystems.jl works
out of a system, as `poles`, `bode` or `step`, it works out of such a transfer function as
it is at the defaults by itself: `step(G)`.)
"""
nominal(x::Real) = x
nominal(x::Scalar) = finite(x, "the expression")
function nominal(x::TF)
    causal(x)
    try
        system(x)
    catch e
        e isa ArgumentError && rethrow()
        # (As a quotient by something with a delay, which ControlSystems.jl cannot divide by:
        # of its zeros, poles, gain and delay, where it is that.)
        f = fixed(x)
        f === nothing || return fixed_system(Fixed(f.z, f.p, f.k, max(f.tau, 0.0)))
        throw(ArgumentError(
            "nominal: ControlSystems.jl cannot make the system that " *
            first(tf_text(x), 200) * " is (" * first(sprint(showerror, e), 200) * ")"))
    end
end
nominal(x) = x
control_plots_value(x) = nominal(x)
@doc (@doc nominal) control_plots_value
# (As it was called before.)
const value = nominal
# (The system of ControlSystems.jl that a transfer function is: in ext/.)
system(x) = throw(ArgumentError(
    "nominal: the system that a transfer function is at the defaults is one of " *
    "ControlSystems.jl, which is not loaded: `using ControlSystems`"))
fixed_system(f) = system(f)
# ---- As the file has them ----

expr_json(x::Float64) = x
expr_json(x::Param) = Dict{String,Any}("p" => x.name)
expr_json(x::Call) = Dict{String,Any}("op" => string(x.op),
                                      "args" => Any[expr_json(a) for a in x.args])

# An expression of labels as the page reads it (`parseDerived` of its numerics.js): at each
# place the longest label that stands there, before a number or a sign; `nothing` where it
# reads none. A label is ("name", label), a number itself, a sign its character.
const PAGE_SPACE = Set("\t\n\v\f\r       　﻿" *
                       join(Char.(0x2000:0x200a)))
function page_tokens(text::AbstractString, labels)
    names = sort!(unique(String[l for l in labels if !isempty(l)]);
                  by = l -> -length(transcode(UInt16, l)))
    tokens, i = Any[], firstindex(text)
    while i <= lastindex(text)
        c, rest = text[i], SubString(text, i)
        if c in PAGE_SPACE
            i = nextind(text, i)
            continue
        end
        at = findfirst(l -> startswith(rest, l), names)
        if at !== nothing
            push!(tokens, ("name", names[at]))
            i += ncodeunits(names[at])
            continue
        end
        if c in "+-*/()−·×"
            push!(tokens, c == '−' ? '-' : c in "·×" ? '*' : c)
            i = nextind(text, i)
            continue
        end
        m = match(r"^([0-9]+\.?[0-9]*|\.[0-9]+)([eE][+-]?[0-9]+)?", rest)
        m === nothing && return nothing
        push!(tokens, parse(Float64, m.match))
        i += ncodeunits(m.match)
    end
    tokens
end

# The labels that an entry of the list is made of.
function made_of(e, labels)
    par = get(e, "parametric", nothing)
    par === nothing || return par["refs"]
    kind = get(e, "kind", "")
    kind == "var" && return get(e, "options", String[])
    kind == "derived" || return String[]
    found = String[]
    for key in ("expr", "direct", "loop")
        tokens = haskey(e, key) ? page_tokens(e[key], labels) : nothing
        tokens === nothing && continue
        append!(found, (t[2] for t in tokens if t isa Tuple))
    end
    found
end

# What is said of one transfer function: the label it is sent under, the parts that are
# named by a label (each the entry of the list that it is), the tree of each part (made
# once), the labels and parameters that its tree names, and whether each label of the list
# leads back to this one (it is then not named: a transfer function is not made of itself).
struct Said
    label::String
    named::IdDict{Any,String}
    trees::IdDict{Any,Any}
    refs::Vector{String}
    params::Vector{Param}
    back::Dict{String,Bool}
end
Said(label) = Said(label, IdDict{Any,String}(), IdDict{Any,Any}(), String[], Param[],
                   Dict{String,Bool}())

function leads_back(label::String, said::Said)
    label == said.label && return true
    haskey(said.back, label) && return said.back[label]
    said.back[label] = false  # (while it is looked into: a circle of others is none of this one)
    at = findfirst(s -> s["label"] == label, SYSTEMS)
    at === nothing && return false
    labels = String[s["label"] for s in SYSTEMS]
    said.back[label] = any(l -> leads_back(l, said), made_of(SYSTEMS[at], labels))
end

# The label that a part of an expression is in the page's list under, if it is there (and
# does not lead back to the one that is being sent).
function label_of(n::TF, said::Said)
    label = get(ADDED, n isa Leaf ? n.sys : n, nothing)
    label === nothing && return nothing
    any(s -> s["label"] == label, SYSTEMS) || return nothing
    leads_back(label, said) ? nothing : label
end

# The tree of the file. `whole`: whether the transfer function itself may be named by its
# label (in an expression of others), or is said as it is (the one that is added).
function tree_json(n::TF, said::Said, whole::Bool = true)
    haskey(said.trees, n) && return said.trees[n]
    label = whole ? label_of(n, said) : nothing
    said.trees[n] = if label !== nothing
        said.named[n] = label
        label in said.refs || push!(said.refs, label)
        Dict{String,Any}("t" => "ref", "label" => label)
    elseif written(n, x -> label_of(x, said) !== nothing) !== n
        # (A factor times one of the list: said as that, so the page names it.)
        tree_json(written(n, x -> label_of(x, said) !== nothing), said)
    elseif n isa Poly
        foreach(c -> params_in!(said.params, c), n.num)
        foreach(c -> params_in!(said.params, c), n.den)
        Dict{String,Any}("t" => "poly", "num" => Any[expr_json(c) for c in n.num],
                         "den" => Any[expr_json(c) for c in n.den])
    elseif n isa Delay
        params_in!(said.params, n.tau)
        Dict{String,Any}("t" => "delay", "tau" => expr_json(n.tau))
    elseif n isa Leaf
        e = leaf_entry(n)
        e["kind"] == "zpk" || throw(ArgumentError(
            "control_plots: a system in this expression is not a rational function with one " *
            "delay, so it cannot be a part of it by its numbers. Add it to the page first " *
            "(control_plots_add), and the expression names it by its label"))
        Dict{String,Any}("t" => "zpk", "zeros" => e["zeros"], "poles" => e["poles"],
                         "gain" => e["gain"], "delay" => e["delay"])
    elseif n isa Pow
        Dict{String,Any}("t" => "pow", "arg" => tree_json(n.arg, said), "n" => n.n)
    elseif n isa Minreal
        Dict{String,Any}("t" => "minreal", "arg" => tree_json(n.arg, said))
    elseif n.op === :neg
        Dict{String,Any}("t" => "neg", "arg" => tree_json(n.args[1], said))
    else
        Dict{String,Any}("t" => string(n.op), "args" => Any[tree_json(a, said) for a in n.args])
    end
end

# (A formula longer than this is not typeset: the page then has it as text.)
const TEX_MOST = 20000

# The entry of the file of a transfer function that is written with s, under `label`.
function symbolic_entry(G::TF, label, whole::Bool = false)
    said = Said(label === nothing ? "" : String(strip(string(label))))
    tree = tree_json(G, said, whole)
    entry_of(G, said, tree)
end
function entry_of(G::TF, said::Said, tree)
    entry = numbers(G)
    # (A parameter that is not declared any more, after `control_plots_clear`, is again.)
    for p in said.params
        any(q -> q.name == p.name, PARAMS) || register(p, script_of())
    end
    entry["parametric"] = Dict{String,Any}("tree" => tree, "refs" => said.refs,
                                           "params" => String[p.name for p in said.params])
    shown = IdDict{Any,Any}()
    tex = tf_show(G, true, said.named, shown)[1]
    length(tex) <= TEX_MOST && (entry["tex"] = tex)
    text = tf_text(G, said.named)
    entry["text"] = length(text) > 2000 ? first(text, 2000) * "…" : text
    entry
end

# What `control_plots` and `control_plots_add` send of `G`: its entry of the file, or what
# makes that once the label it goes under is known (and what that label had is gone).
describe_as(G) = describe(G)::Dict{String,Any}
describe_as(G::Sym) = (T = lift(G); label -> symbolic_entry(T, label))

# A tree of labels, numbers and + − * / as the page's own expression of a derived transfer
# function, in the page's signs (see `page_tokens`), or `nothing` for a tree that is more
# than that. `level`: 1 in a sum, 2 in a product, 3 after a sign or as the right side of a
# product or quotient.
function derived_tokens(t, level = 0)
    kind = t["t"]
    if kind == "ref"
        return Any[("name", t["label"])]
    elseif kind == "poly"
        length(t["num"]) == 1 && t["num"][1] isa Float64 && length(t["den"]) == 1 &&
            is1(t["den"][1]) || return nothing
        x = t["num"][1]
        return x < 0 ? Any['(', '-', -x, ')'] : Any[x]
    elseif kind == "neg"
        a = derived_tokens(t["arg"], 3)
        return a === nothing ? nothing : level > 1 ? Any['(', '-', a..., ')'] : Any['-', a...]
    elseif kind in ("add", "sub", "mul", "div")
        sum = kind in ("add", "sub")
        a = derived_tokens(t["args"][1], sum ? 1 : 2)
        b = derived_tokens(t["args"][2], kind == "add" ? 1 : kind == "sub" ? 2 : 3)
        (a === nothing || b === nothing) && return nothing
        sign = kind == "add" ? '+' : kind == "sub" ? '-' : kind == "mul" ? '*' : '/'
        both = Any[a..., sign, b...]
        return level > (sum ? 1 : 2) || (sum && level == 2) ? Any['(', both..., ')'] : both
    end
    nothing
end
# (The signs as text: "(-P) * (C - P)".)
function derived_text(tokens)
    out, before = "", nothing
    for t in tokens
        text = t isa Tuple ? t[2] : t isa Float64 ? number_text(t) : string(t)
        # (A sign of two things has a space on either side; a sign before one thing has none.)
        two = t isa Char && t in "+-*/" && (before isa Tuple || before isa Float64 || before == ')')
        out *= two ? " " * text * " " : text
        before = t
    end
    out
end

# The transfer functions that were derived by their labels from an expression of Julia's:
# by the label, the expression, the signs it was sent as and its entry of the list. A label
# that is added later can have the page read the same text otherwise ("C * G", a system of
# that very name): it is then sent as its tree (see `settle_derived`).
const DERIVED = Dict{String,Any}()

# The entry of an expression of Julia's that is derived under `name`: as the page's own
# expression of labels where it is one, and the page reads it as it is meant; else its tree.
function derived_entry(T::TF, name::String)
    said = Said(name)
    tree = tree_json(T, said)
    delete!(DERIVED, name)
    tokens = isempty(said.refs) ? nothing : derived_tokens(tree)
    if tokens !== nothing
        text = derived_text(tokens)
        labels = push!(String[s["label"] for s in SYSTEMS], name)
        if page_tokens(text, labels) == tokens
            causal(T)
            # (And it is something: numbers that are too large for the page are said here.)
            any(isfinite, respond(T, [0.10372, 1.0372, 10.372])) || throw(ArgumentError(
                "control_plots: $text is not a finite number at any frequency"))
            entry = Dict{String,Any}("kind" => "derived", "closed" => false, "expr" => text)
            DERIVED[name] = (T, tokens, entry)
            return entry, said
        end
    end
    entry_of(T, said, tree), said
end

# Before the file is written: a derived one whose text the page would now read otherwise
# than it was meant is sent as its tree.
function settle_derived()
    isempty(DERIVED) && return
    labels = String[s["label"] for s in SYSTEMS]
    for (name, (T, tokens, entry)) in collect(DERIVED)
        at = findfirst(s -> s === entry, SYSTEMS)
        if at === nothing || get(entry, "kind", "") != "derived"
            delete!(DERIVED, name)
            continue
        end
        page_tokens(entry["expr"], labels) == tokens && continue
        delete!(DERIVED, name)
        made = try
            said = Said(name)
            entry_of(T, said, tree_json(T, said))
        catch
            continue
        end
        foreach(k -> delete!(entry, k), ("closed", "expr"))
        merge!(entry, made)
    end
end

function control_plots_derive(label::Union{AbstractString,Symbol}, G::Sym; description = "",
                              color = nothing, linestyle = :solid, linewidth = nothing,
                              visible::Bool = true, margins::Bool = false)
    name = String(strip(string(label)))
    isempty(name) && throw(ArgumentError("control_plots_derive: the label is empty"))
    T = lift(G)
    whole = Ref(false)
    make = name -> begin
        entry, said = derived_entry(T, name)
        whole[] = haskey(said.named, T)
        entry
    end
    send(make, name; description, color, linestyle, linewidth, hidden = false, visible,
         plots = nothing, margins, root_locus = false, time_response = nothing,
         responses = nothing, controller = nothing, sensitivity = false,
         what = "control_plots_derive")
    # (One that is another under a second label stays the one it was added as.)
    whole[] || (ADDED[T] = name)
    nothing
end

# ---- For people: as text, and as TeX ----

function number_text(x::Real)
    t = replace(string(Float64(x)), ".0e" => "e")
    endswith(t, ".0") ? t[1:end-2] : t
end

# A number as TeX, to four digits that count: what a person reads, not all that Julia has.
# (`TEX_DIGITS`: how many, for a test that reads the formula again.)
const TEX_DIGITS = Ref(4)
function tex_number(x::Real)
    x == 0 && return "0"
    r = round(Float64(x); sigdigits = TEX_DIGITS[])
    plain(v) = (t = string(v); endswith(t, ".0") ? t[1:end-2] : t)
    e = floor(Int, log10(abs(r)))
    -4 <= e < 5 && return plain(r)
    m = plain(round(r / exp10(e); sigdigits = TEX_DIGITS[]))
    m == "1" ? "10^{$e}" : m == "-1" ? "-10^{$e}" : "$m \\times 10^{$e}"
end

const GREEK = Dict(
    'α' => "alpha", 'β' => "beta", 'γ' => "gamma", 'δ' => "delta", 'ε' => "varepsilon",
    'ϵ' => "epsilon", 'ζ' => "zeta", 'η' => "eta", 'θ' => "theta", 'ϑ' => "vartheta",
    'ι' => "iota", 'κ' => "kappa", 'λ' => "lambda", 'μ' => "mu", 'ν' => "nu", 'ξ' => "xi",
    'π' => "pi", 'ρ' => "rho", 'ϱ' => "varrho", 'σ' => "sigma", 'ς' => "varsigma",
    'τ' => "tau", 'υ' => "upsilon", 'φ' => "varphi", 'ϕ' => "phi", 'χ' => "chi", 'ψ' => "psi",
    'ω' => "omega", 'Γ' => "Gamma", 'Δ' => "Delta", 'Θ' => "Theta", 'Λ' => "Lambda",
    'Ξ' => "Xi", 'Π' => "Pi", 'Σ' => "Sigma", 'Υ' => "Upsilon", 'Φ' => "Phi", 'Ψ' => "Psi",
    'Ω' => "Omega", 'µ' => "mu")
const GREEK_NAMES = Set(values(GREEK))
const SUBSCRIPTS = Dict(zip("₀₁₂₃₄₅₆₇₈₉ₐₑₒₓₕₖₗₘₙₚₛₜᵢⱼᵣᵤᵥ", "0123456789aeoxhklmnpstijruv"))

# A word of a name as TeX: a letter as it is, a Greek one by its command, more letters upright.
function tex_word(w::AbstractString)
    plain = all(c -> isascii(c) && (isletter(c) || isdigit(c)), w)
    length(w) == 1 && plain && return String(w)
    length(w) == 1 && haskey(GREEK, first(w)) && return "\\" * GREEK[first(w)]
    plain && w in GREEK_NAMES && return "\\" * w
    plain && return "\\mathrm{" * w * "}"
    # (Anything else as text, without what TeX would read as its own.)
    safe = map(c -> c == '{' ? '(' : c == '}' ? ')' : c in "\\\$%#&^~" ? ' ' : c, w)
    "\\text{" * replace(safe, "_" => "\\_") * "}"
end

# A name (of a parameter, a label) as TeX: `omega_n` and `ωₙ` with a subscript, as `K1` too.
function tex_name(name::AbstractString)
    base, sub = String(name), ""
    at = findfirst('_', base)
    if at !== nothing && at > firstindex(base) && at < lastindex(base)
        base, sub = base[1:prevind(base, at)], replace(base[nextind(base, at):end], "_" => ",")
    else
        chars = collect(base)
        n = something(findlast(c -> !haskey(SUBSCRIPTS, c), chars), 0)
        if 0 < n < length(chars)
            base, sub = String(chars[1:n]), String([SUBSCRIPTS[c] for c in chars[n+1:end]])
        else
            m = match(r"^(\p{L}+?)(\d+)$", base)
            m === nothing || ((base, sub) = (String(m[1]), String(m[2])))
        end
    end
    isempty(sub) ? tex_word(base) : tex_word(base) * "_{" * tex_word(sub) * "}"
end

# What is written, and what it is there: 1 a sum, 1.5 what starts with a sign (−a, −a b),
# 2 a product or quotient, 3 a power, 4 one thing. It stands in brackets where more is
# needed: 1.5 at the left of a product, 2 at its right and after a sign, 3 under a quotient's
# stroke, 4 as the base of a power. `tex`: as TeX, else as Julia writes it.
const Shown = Tuple{String,Float64}
fits(t::Shown, need, tex::Bool) =
    t[2] >= need ? t[1] : tex ? "\\left(" * t[1] * "\\right)" : "(" * t[1] * ")"
signed(text, level) = (text, startswith(text, '-') ? min(level, 1.5) : Float64(level))
# a + b or a − b, where b can start with a sign of its own (a + −b is a − b).
function summed(a::String, b::String, minus::Bool)
    startswith(b, '-') && ((b, minus) = (String(lstrip(b[2:end])), !minus))
    a * (minus ? " - " : " + ") * b
end
times_sign(right::String, tex::Bool) = !tex ? "*" : isdigit(first(right)) ? " \\cdot " : " \\, "

# An expression of parameters.
function expr_show(x::Float64, tex::Bool)::Shown
    text = tex ? tex_number(x) : number_text(x)
    x < 0 && return (text, 1.5)
    (text, !tex ? 4.0 : occursin("\\times", text) ? 2.0 : occursin("10^", text) ? 3.0 : 4.0)
end
expr_show(x::Param, tex::Bool)::Shown = (tex ? param_tex(x) : x.name, 4.0)
# (As the page writes a parameter: its `tex`, as it was declared last, else of its name.)
function param_tex(x::Param)
    q = settings(x)
    isempty(q.tex) ? tex_name(q.name) : "{" * q.tex * "}"
end
function expr_show(x::Call, tex::Bool)::Shown
    a = Shown[expr_show(arg, tex) for arg in x.args]
    op = x.op
    if op === :add
        (summed(fits(a[1], 1, tex), fits(a[2], 1, tex), false), 1.0)
    elseif op === :sub
        (summed(fits(a[1], 1, tex), fits(a[2], 1.5, tex), true), 1.0)
    elseif op === :mul
        right = fits(a[2], 2, tex)
        signed(fits(a[1], 1.5, tex) * times_sign(right, tex) * right, 2)
    elseif op === :div
        tex ? ("\\frac{" * a[1][1] * "}{" * a[2][1] * "}", 3.0) :
              signed(fits(a[1], 1.5, tex) * "/" * fits(a[2], 3, tex), 2)
    elseif op === :pow
        (fits(a[1], 4, tex) * (tex ? "^{" * a[2][1] * "}" : "^" * fits(a[2], 4, tex)), 3.0)
    elseif op === :neg
        ("-" * fits(a[1], 2, tex), 1.5)
    elseif !tex
        (string(op) * "(" * a[1][1] * ")", 4.0)
    elseif op === :sqrt
        ("\\sqrt{" * a[1][1] * "}", 3.0)
    elseif op === :exp
        ("e^{" * a[1][1] * "}", 3.0)
    elseif op === :abs
        ("\\left|" * a[1][1] * "\\right|", 4.0)
    else
        ("\\" * (op === :log ? "ln" : string(op)) * "\\left(" * a[1][1] * "\\right)", 4.0)
    end
end
expr_text(x, need = 0) = fits(expr_show(x, false), need, false)
Base.show(io::IO, x::Scalar) = print(io, expr_text(x))

# "w ∈ [3, 14], nominally 7 (Slosh mode natural frequency)": a parameter as it is now.
function param_line(p::Param)
    q = settings(p)
    line = "$(q.name) ∈ [$(number_text(q.min)), $(number_text(q.max))]" *
           (q.scale == "log" ? " (log scale)" : "") * ", nominally $(number_text(q.default))"
    isempty(q.description) ? line : line * " ($(q.description))"
end
# The parameters that an expression or a transfer function names, in the order they are met.
function params_of(x)
    out = Param[]
    x isa TF || return params_in!(out, x)
    each_part(x) do n
        n isa Poly && foreach(c -> params_in!(out, c), vcat(n.num, n.den))
        n isa Delay && params_in!(out, n.tau)
    end
    out
end
# In the REPL: the formula, and under it what each parameter that it names is.
Base.show(io::IO, ::MIME"text/plain", x::Param) = print(io, param_line(x))
# (A transfer function as ControlSystems.jl shows one, `tf_pretty` in pretty.jl, with the
# parameters' names in its coefficients.)
function Base.show(io::IO, ::MIME"text/plain", x::Union{Call,TF})
    named = params_of(x)
    pretty = x isa TF ? tf_pretty(x) : nothing
    if pretty === nothing
        print(io, x isa TF ? tf_text(x) : expr_text(x))
        foreach(p -> print(io, "\n  ", param_line(p)), named)
        return
    end
    kind = try
        string(typeof(nominal(x)))
    catch
        "TransferFunction"
    end
    print(io, kind, "\n", pretty, "\n\nContinuous-time transfer function model")
    isempty(named) && return
    print(io, " with variable parameters")
    foreach(p -> print(io, "\n  ", param_line(p)), named)
end

# A polynomial in s, from its coefficients (the lowest power first), the highest power
# first.
function poly_show(c, tex::Bool)::Shown
    terms = Shown[]
    for k in length(c)-1:-1:0
        a = c[k + 1]
        is0(a) && continue
        power = k == 1 ? "s" : tex ? "s^{$k}" : "s^$k"
        push!(terms, k == 0 ? expr_show(a, tex) : is1(a) ? (power, k == 1 ? 4.0 : 3.0) :
                     a isa Float64 && a == -1 ? ("-" * power, 1.5) :
                     signed(fits(expr_show(a, tex), 1.5, tex) * (tex ? " \\, " : "*") * power, 2))
    end
    isempty(terms) && return ("0", 4.0)
    length(terms) == 1 && return terms[1]
    (foldl((text, t) -> summed(text, t[1], false), terms[2:end]; init = terms[1][1]), 1.0)
end

# The factors of a product or quotient, over and under the stroke of one fraction, and its
# delays, which stand after it (TeX).
function factors!(top, bottom, delays, n::TF, named, shown)
    n = written(n, x -> haskey(named, x))
    if haskey(named, n) || !(n isa Poly || (n isa Op && n.op in (:mul, :div)))
        push!(n isa Delay && delays !== nothing ? delays : top, tf_show(n, true, named, shown))
    elseif n isa Poly
        length(n.num) == 1 && is1(n.num[1]) || push!(top, poly_show(n.num, true))
        length(n.den) == 1 && is1(n.den[1]) || push!(bottom, poly_show(n.den, true))
    elseif n.op === :mul
        foreach(a -> factors!(top, bottom, delays, a, named, shown), n.args)
    else
        factors!(top, bottom, delays, n.args[1], named, shown)
        factors!(bottom, top, nothing, n.args[2], named, shown)
    end
    nothing
end
function product_tex(parts)::Shown
    isempty(parts) && return ("1", 4.0)
    length(parts) == 1 && return parts[1]
    text = fits(parts[1], 1.5, true)
    for t in parts[2:end]
        right = fits(t, 2, true)
        text *= times_sign(right, true) * right
    end
    signed(text, 2)
end

# Whether TeX is one fraction, \\frac{…}{…}, and nothing besides.
function one_fraction(t::String)
    startswith(t, "\\frac{") || return false
    depth, groups = 0, 0
    for (i, c) in pairs(t)
        i <= 5 && continue
        c == '{' && (depth += 1)
        c == '}' && (depth -= 1; depth == 0 && (groups += 1))
        depth == 0 && c != '}' && return false
    end
    groups == 2
end

# A transfer function. `named`: its parts that a label stands for; `shown`: what each part
# is written as, found once.
function tf_show(n::TF, tex::Bool, named, shown)::Shown
    n = written(n, x -> haskey(named, x))
    get!(shown, n) do
        if haskey(named, n)
            (tex ? tex_name(named[n]) : named[n], 4.0)
        elseif n isa Poly && pure(n)
            poly_show(n.num, tex)
        elseif tex && (n isa Poly || (n isa Op && n.op in (:mul, :div)))
            top, bottom, delays = Shown[], Shown[], Shown[]
            factors!(top, bottom, delays, n, named, shown)
            isempty(bottom) ? product_tex(vcat(top, delays)) :
                product_tex(vcat(Shown[("\\frac{" * product_tex(top)[1] * "}{" *
                                        product_tex(bottom)[1] * "}", 3.0)], delays))
        elseif n isa Poly
            signed(fits(poly_show(n.num, false), 1.5, false) * " / " *
                   fits(poly_show(n.den, false), 3, false), 2)
        elseif n isa Delay
            tau = is1(n.tau) ? "" : fits(expr_show(n.tau, tex), 2, tex) * (tex ? " \\, " : "*")
            tex ? ("e^{-" * tau * "s}", 3.0) : ("exp(-" * tau * "s)", 4.0)
        elseif n isa Leaf
            if tex
                t = get(leaf_entry(n), "tex", "\\text{(a system)}")
                (t, one_fraction(t) ? 3.0 : 1.0)
            else
                label = get(ADDED, n.sys, nothing)
                label === nothing && (label = variable_name(n.sys))
                (label === nothing ? "(a system)" : label, 4.0)
            end
        elseif n isa Pow
            base = fits(tf_show(n.arg, tex, named, shown), 4, tex)
            (base * (tex ? "^{$(n.n)}" : n.n < 0 ? "^($(n.n))" : "^$(n.n)"), 3.0)
        elseif n isa Minreal
            inner = tf_show(n.arg, tex, named, shown)[1]
            (tex ? "\\mathrm{minreal}\\left(" * inner * "\\right)" :
                   "minreal(" * inner * ")", 4.0)
        elseif n.op === :neg
            ("-" * fits(tf_show(n.args[1], tex, named, shown), 2, tex), 1.5)
        else
            a, b = (tf_show(x, tex, named, shown) for x in n.args)
            n.op === :add ? (summed(fits(a, 1, tex), fits(b, 1, tex), false), 1.0) :
            n.op === :sub ? (summed(fits(a, 1, tex), fits(b, 1.5, tex), true), 1.0) :
            n.op === :mul ? signed(fits(a, 1.5, tex) * " * " * fits(b, 2, tex), 2) :
                            signed(fits(a, 1.5, tex) * " / " * fits(b, 3, tex), 2)
        end
    end
end
tf_text(n::TF, named = IdDict{Any,String}()) = tf_show(n, false, named, IdDict{Any,Any}())[1]
tf_tex(n::TF, named = IdDict{Any,String}()) = tf_show(n, true, named, IdDict{Any,Any}())[1]
# (And where it stands in something that needs `need`: the text, and what it is.)
function tf_tex(n::TF, named, need::Real)
    shown = tf_show(n, true, named, IdDict{Any,Any}())
    fits(shown, need, true), shown[2]
end
Base.show(io::IO, x::TF) = print(io, tf_text(x))
