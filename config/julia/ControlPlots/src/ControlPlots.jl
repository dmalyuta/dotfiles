"""
The Julia side of the dotfiles' `gui control_plots` (bin/ui/control_plots): the page at
http://control_plots.localhost, which shows the Bode plot, the Nyquist plot, the Nichols
chart, the root locus and the time responses of transfer functions.

    using ControlSystems, ControlPlots
    G = tf(1, [1, 0.4, 1])
    control_plots_add(G; description = "The plant")       # into the page's list
    plot_bode = control_plots_declare_bode("Bode Plot")   # a plot of the page
    control_plots_show(G, plot_bode)                      # the one in the other

([`control_plots_add`](@ref) and [`control_plots_derive`](@ref) say the transfer functions,
[`control_plots_show`](@ref) which plots each is in; [`control_plots`](@ref) says both of one
in a single call.) They only write the transfer functions of this Julia process
to a file, `~/.local/state/control_plots/plots.json`; the page reads that when it is looked
at, so nothing runs for it otherwise. The first call of a process drops what was shown before
it: a run shows its own transfer functions.

The file (kept compatible: the page ignores what it does not know):

    {"format": 1, "run": "...", "source": "/path/of/the/script.jl", "systems": [...], "time_plots": [{"name": "...", "input": "step"}]}

with a system as `kind` "derived" (one that the page makes of the others: `closed` false with
`expr`, an expression of their labels, or true with `direct` and `loop`), "var" (one of
several of the others: `options`, their labels, and `choice`, the one it is), "zpk" (`zeros` and `poles` as [re, im] pairs, `gain`, `delay` in
seconds: the page works its response out at any frequency) or "samples" (`w` in rad/s, `mag`,
`phase` in rad, not wrapped, and `span`, the lowest and the highest of the system's own
frequencies: for what is not a rational function with a delay; the page reads between them),
with `label`, `description`, `color`, `style`, `width`, `hidden`, `visible` (`false`: not
for the list and the plots, only there for the others, as a controller), `root_locus`,
`in_plots` (the names of the declared plots that it is in), `time_response`, `responses` (which: "open", or "input:output" of the closed loop, with
the inputs "yc", "w", "v" and the outputs "y", "e", "u") and `controller` (the label of the
K of that loop), `sensitivity` (whether it is in the sensitivity plot), `margins` (whether its stability margins are said), `text` and `tex`, and `plots` (which of the page's own "bode", "nyquist" and "nichols" it
shows in: none, unless that was said).

The layout that a script declares is in the file too: `tabs` (each a `name`), `plots_declared`
(each a `name`, which is its title, a `type` of "bode", "sensitivity", "nyquist", "nichols" and
"root_locus", and the `tab` it was declared in, or null) and `time_plots` (those over time:
`name`, `input`, `sync`, `show_input`, `duration`, `tab`); each plot with its `order` among all of them.
And `layout` (`name`, and an `id` that is another with each call), the layout saved in the page
that [`control_plots_layout`](@ref) asks for, which the page loads once for each `id`. The
saved layouts are the page's file, `layouts.json` in the same directory (each a `name`, a
`split` or `tabs` of them, and `titles`, the title of each of its plots by the plot's name).

A transfer function can be written as a formula too, with parameters that the page has
sliders for ([`control_plots_param`](@ref), [`control_plots_s`](@ref),
[`control_plots_delay`](@ref), [`control_plots_tf`](@ref); [`nominal`](@ref) for
what one is at the defaults):

    s = control_plots_s()
    ζ = control_plots_param("ζ", 0.7; min = 0.1, max = 1.5)
    ω = control_plots_param("ω", 20; scale = :log)
    G = ω^2 / (s^2 + 2ζ * ω * s + ω^2)
    control_plots_add(G)
    control_plots_derive("L", C * G)                      # C of ControlSystems.jl, or as G

The file then has `params` (each a `name`, its `value`, which is the default, `min`, `max`,
`scale` "linear" or "log", and a `description`), and such a system, with its numbers as they
are at the defaults (`kind` "zpk", or "samples"), has `parametric`: its `tree`, the `params`
that the tree names and the `refs`, the labels of the others that it names. A number of a
tree is a number, `{"p": name}` or `{"op": ..., "args": [...]}` ("add", "sub", "mul", "div",
"pow" of two; "neg", "sqrt", "exp", "log", "sin", "cos", "tan", "abs" of one). A tree is
`{"t": "poly", "num", "den"}` (the coefficients from the lowest power of s), `{"t": "delay",
"tau"}`, `{"t": "ref", "label"}`, `{"t": "zpk", "zeros", "poles", "gain", "delay"}` (a system
with no label), `{"t": "mul" | "div" | "add" | "sub", "args"}` of two, `{"t": "neg", "arg"}`,
`{"t": "pow", "arg", "n"}` or `{"t": "minreal", "arg"}` (its poles and zeros that are one
cancelled). Its factors are as they were written: nothing is multiplied out.
"""
module ControlPlots

import LinearAlgebra

export control_plots, control_plots_derived, control_plots_var, control_plots_clear
export control_plots_add, control_plots_derive, control_plots_show
export control_plots_param, control_plots_s, control_plots_delay, control_plots_tf,
       control_plots_value, nominal
export control_plots_tab, control_plots_declare_bode, control_plots_declare_sensitivity, control_plots_declare_nyquist,
       control_plots_declare_nichols, control_plots_declare_root_locus, control_plots_declare_timeseries,
       control_plots_timeseries_sync, control_plots_layout,
       control_plots_hsplit, control_plots_vsplit, control_plots_endsplit,
       @control_plots_hsplit, @control_plots_vsplit

const FORMAT = 1
const PLOTS = ("bode", "nyquist", "nichols")
const STYLES = Dict(
    "solid" => "solid", "-" => "solid",
    "dash" => "dash", "dashed" => "dash", "--" => "dash",
    "dot" => "dot", "dotted" => "dot", ":" => "dot",
    "dashdot" => "dashdot", "-." => "dashdot",
)

# The transfer functions of this process, as they are written, and the name of the run.
const SYSTEMS = Dict{String,Any}[]
const RUN = Ref("")
# The labels each script has sent since it was last run from its start (see `script_of`).
const SENT = Dict{String,Set{String}}()
const LAST_SCRIPT = Ref("")
# The plots over time that `control_plots_declare_timeseries` named: (name, what goes in).
const TIME_PLOTS = Dict{String,Any}[]  # each: name, input, said (whether what goes in was said), sync, script
# (By the script, the names that it has declared since it started over: as SENT.)
const TIME_SENT = Dict{String,Set{String}}()
# The layout that the scripts declare: the tabs, in the order of their calls, the tab that
# the plots declared next are in, and the plots that are not over time (name, type, tab).
const TABS = Dict{String,Any}[]
const TAB = Ref{Union{Nothing,String}}(nothing)
const DECLARED = Dict{String,Any}[]
const ORDER = Ref(0)
# The label that each transfer function was added under, by the object itself: what
# `control_plots_show(G, ...)` finds G by.
const ADDED = IdDict{Any,String}()
# The splits that are open (`control_plots_vsplit`, `control_plots_hsplit`), the outer one
# first: each an id, "row" (side by side) or "col" (one over the other), and whether a plot
# was declared in it yet.
const SPLITS = Dict{String,Any}[]
const SPLITS_MOST = 6
split_path() = begin
    for s in SPLITS; s["used"] = true; end
    [Dict{String,Any}("id" => s["id"], "dir" => s["dir"]) for s in SPLITS]
end
# The saved layout that `control_plots_layout` loaded: its entry of the file, and its plots
# as (title, type), or `nothing` for one that was saved without its titles.
const LAYOUT = Ref{Any}(nothing)
const LAYOUT_PLOTS = Ref{Union{Nothing,Vector{Tuple{String,String}}}}(nothing)

"""
A plot of the page that a script has declared ([`control_plots_declare_bode`](@ref) and the
others): what `control_plots(G; plots = [...])` and its `responses` take to say where a
transfer function shows.
"""
struct Plot
    name::String
    type::String  # "bode", "sensitivity", "nyquist", "nichols", "root_locus" or "time"
end
Base.show(io::IO, p::Plot) = print(io, "ControlPlots.Plot(", repr(p.name), ", :", p.type, ")")

"""
    describe(G) -> Dict

What the page needs of the transfer function `G`: see the module's help. The method for the
systems of ControlSystems.jl is in ext/, loaded with that package.
"""
describe(G) = throw(ArgumentError(
    "control_plots: don't know how to plot a $(typeof(G)). It takes a SISO continuous-time " *
    "system of ControlSystems.jl (tf, zpk, ss, with or without delays)."))

state_dir() = joinpath(get(ENV, "XDG_STATE_HOME", joinpath(homedir(), ".local", "state")), "control_plots")

# ---- JSON, as much of it as this needs ----

json(io::IO, ::Nothing) = print(io, "null")
json(io::IO, x::Bool) = print(io, x)
json(io::IO, x::Integer) = print(io, x)
json(io::IO, x::Real) = isfinite(x) ? print(io, Float64(x)) : print(io, "null")
json(io::IO, x::Complex) = json(io, (real(x), imag(x)))
function json(io::IO, s::AbstractString)
    print(io, '"')
    for c in s
        if c == '"'
            print(io, "\\\"")
        elseif c == '\\'
            print(io, "\\\\")
        elseif c == '\n'
            print(io, "\\n")
        elseif c == '\t'
            print(io, "\\t")
        elseif c < ' ' || c == Char(0x2028) || c == Char(0x2029) || !isvalid(c)  # (the two line separators too, which are not JSON's)
            cp = isvalid(c) ? UInt32(c) : UInt32(0xfffd)
            print(io, "\\u", string(cp, base = 16, pad = 4))
        else
            print(io, c)
        end
    end
    print(io, '"')
end
function json(io::IO, v::Union{AbstractVector,Tuple})
    print(io, '[')
    for (i, x) in enumerate(v)
        i > 1 && print(io, ',')
        json(io, x)
    end
    print(io, ']')
end
function json(io::IO, d::AbstractDict)
    print(io, '{')
    for (i, k) in enumerate(sort!(collect(keys(d))))
        i > 1 && print(io, ',')
        json(io, string(k))
        print(io, ':')
        json(io, d[k])
    end
    print(io, '}')
end

# The file as a whole, in the place of the one before (never half of one).
function write_state()
    settle_derived()
    dir = state_dir()
    mkpath(dir)
    doc = Dict{String,Any}(
        "format" => FORMAT,
        "run" => RUN[],
        # (The script that was run; in a session, as the REPL of VS Code, there is none to name.)
        "source" => !isempty(LAST_SCRIPT[]) ? LAST_SCRIPT[] : isempty(PROGRAM_FILE) || isinteractive() ? nothing : abspath(PROGRAM_FILE),
        "systems" => SYSTEMS,
        "time_plots" => TIME_PLOTS,
        "tabs" => TABS,
        "plots_declared" => DECLARED,
        "layout" => LAYOUT[],
    )
    # (The parameters, where some are declared: `control_plots_param`.)
    params = params_said()
    isempty(params) || (doc["params"] = params)
    tmp = joinpath(dir, "plots.json.$(getpid()).tmp")
    open(io -> json(io, doc), tmp, "w")
    mv(tmp, joinpath(dir, "plots.json"); force = true)
    nothing
end

color_string(::Nothing) = nothing
color_string(c::Integer) = c  # the theme's categorical colour of that number, from 1
color_string(c::Union{AbstractString,Symbol}) = String(strip(string(c)))
# (A colour of Colors.jl: as CSS takes it.)
function color_string(c)
    r, g, b = (try
        (getproperty(c, :r), getproperty(c, :g), getproperty(c, :b))
    catch
        throw(ArgumentError("control_plots: color must be a CSS colour (\"#d95926\", \"tomato\", :red), " *
                            "a number of the theme's colours (1 to 6) or a colour of Colors.jl"))
    end)
    level(x) = string(round(Int, 255 * clamp(Float64(x), 0, 1)), base = 16, pad = 2)
    "#" * level(r) * level(g) * level(b)
end

# The script file that called control_plots (also one run with include or VS Code's "Run
# file" in a session), or "" for a call typed at the REPL: the first frame of the call's stack
# that is a file and not of this package.
function script_of()
    own = dirname(dirname(@__FILE__))
    for f in stacktrace()
        file = string(f.file)
        (isempty(file) || startswith(file, own) || !isabspath(file) || !isfile(file)) && continue
        endswith(file, ".jl") || continue
        occursin(joinpath("share", "julia"), file) && continue
        note_call(file, f.line)
        return file
    end
    ""
end

# ---- Whether a script was run as a whole ----
# What a script sent before and no longer sends (a line commented out) goes away when it is
# run again: but only when all of it is, not when some of its lines are evaluated by
# themselves in an editor, which must leave the rest as it is. A label that is sent again
# does not tell the two apart. The file does: its top-level statements that call this
# package (`statements`), each of which a run of the whole file comes by, in their order.
# `RUNS`, by the script: `at` the statement that called last, `hit` those that have since a
# call came from one before the last (lines evaluated again, or the file from its start),
# `seen` the labels sent since then. Once all are hit, what the script has in the list and
# did not send in this run is of before (`sweep`). A statement that calls only where a
# condition holds, and does not, leaves the run not whole: nothing goes away then
# (`control_plots_clear()` takes everything off).
const CALLS = Regex(
    raw"\bcontrol_plots(_add|_show|_param|_derive|_derived|_var|_tab|_declare_\w+|" *
    raw"_timeseries_sync|_layout|_clear|_vsplit|_hsplit|_endsplit)?\s*\(|" *
    raw"@control_plots_[vh]split\b")
const STATEMENTS = Dict{String,Any}()  # by the file: when it was written, starts, calling
const RUNS = Dict{String,Any}()
# (The script that called last.)
const CALLER = Ref("")

# The lines that the top-level statements of a script start at, and which of them (their
# numbers) call this package. Read again when the file is another.
function statements(file)
    written = mtime(file)
    had = get(STATEMENTS, file, nothing)
    had !== nothing && had[1] == written && return had[2], had[3]
    starts, calling = Int[], Int[]
    try
        text = read(file, String)
        for a in Meta.parseall(text; filename = file).args
            a isa LineNumberNode && push!(starts, a.line)
        end
        lines = split(text, '\n')
        for (k, a) in enumerate(starts)
            b = min(k < length(starts) ? starts[k + 1] - 1 : length(lines), length(lines))
            # (Not what a comment says.)
            any(i -> occursin(CALLS, replace(lines[i], r"#.*" => "")), a:b) && push!(calling, k)
        end
    catch
        empty!(starts); empty!(calling)
    end
    STATEMENTS[file] = (written, starts, calling)
    starts, calling
end

function note_call(file, line)
    CALLER[] = file
    starts, calling = statements(file)
    k = searchsortedlast(starts, line)
    fresh() = Dict{String,Any}("at" => 0, "hit" => Set{Int}(), "seen" => Set{String}())
    r = get!(fresh, RUNS, file)
    if k < r["at"]
        empty!(r["hit"])
        empty!(r["seen"])
        delete!(r, "last")
    end
    r["at"] = k
    push!(r["hit"], k)
    !isempty(calling) && all(in(r["hit"]), calling) && sweep(file, r["seen"])
    nothing
end

# A script has been run as a whole: of what it has in the list, only what it sent in this
# run stays, and of its parameters those that it declared again.
function sweep(script, seen)
    n = length(SYSTEMS)
    filter!(s -> get(s, "script", "") != script || s["label"] in seen, SYSTEMS)
    haskey(SENT, script) && intersect!(SENT[script], seen)
    params_of_before(script)
    n == length(SYSTEMS) || isempty(RUN[]) || write_state()
    nothing
end

# The name of the variable of the script (a global of Main) that is `G` itself, if there is
# one: what a transfer function is called where no label says so. A function can't see what
# its caller calls its argument, but it can look for that object among the globals.
function variable_name(G)
    for name in names(Main; all = true)
        text = string(name)
        (startswith(text, '#') || name === :ans || !isdefined(Main, name)) && continue
        value = try
            getglobal(Main, name)
        catch
            continue
        end
        value === G && return text
    end
    nothing
end

"""
    control_plots_clear()

Take every transfer function off the page http://control_plots.localhost (those of this Julia
process and of any before it). A script run again starts over by itself (see `control_plots`);
this is for the rest.
"""
function control_plots_clear()
    script_of()
    isempty(RUN[]) && (RUN[] = string(getpid(), "-", time_ns()))
    empty!(SYSTEMS)
    empty!(SENT)
    empty!(ADDED)
    empty!(PARAMS); empty!(PARAM_SENT); empty!(PARAM_SCRIPT); empty!(STALE); empty!(GONE)
    empty!(PARAM_LAST); empty!(DERIVED)
    empty!(TIME_PLOTS)
    empty!(TIME_SENT)
    empty!(TABS)
    empty!(DECLARED)
    empty!(SPLITS)
    TAB[] = nothing
    LAYOUT[] = nothing
    LAYOUT_PLOTS[] = nothing
    write_state()
end

# ---- Reading JSON, as much of it as the page's file of layouts needs ----

function parse_json(s::AbstractString)
    i = Ref(firstindex(s))
    peek() = i[] > lastindex(s) ? '\0' : s[i[]]
    next() = (c = peek(); i[] = nextind(s, i[]); c)
    space() = while peek() in (' ', '\n', '\t', '\r'); next(); end
    fail() = throw(ArgumentError("not JSON"))
    function text()
        next() == '"' || fail()
        io = IOBuffer()
        while true
            c = next()
            c == '\0' && fail()
            c == '"' && break
            if c == '\\'
                e = next()
                if e == 'u'
                    code = parse(UInt32, s[i[]:nextind(s, i[], 3)]; base = 16)
                    i[] = nextind(s, i[], 4)
                    # (A pair of surrogates is one character.)
                    if 0xd800 <= code <= 0xdbff && peek() == '\\'
                        low = parse(UInt32, s[nextind(s, i[], 2):nextind(s, i[], 5)]; base = 16)
                        i[] = nextind(s, i[], 6)
                        code = 0x10000 + ((code - 0xd800) << 10) + (low - 0xdc00)
                    end
                    print(io, Char(code))
                else
                    print(io, e == 'n' ? '\n' : e == 't' ? '\t' : e == 'r' ? '\r' : e == 'b' ? '\b' : e == 'f' ? '\f' : e)
                end
            else
                print(io, c)
            end
        end
        String(take!(io))
    end
    function value()
        space()
        c = peek()
        if c == '{'
            next(); d = Dict{String,Any}(); space()
            peek() == '}' && (next(); return d)
            while true
                space(); k = text(); space(); next() == ':' || fail()
                d[k] = value(); space()
                e = next(); e == '}' && return d; e == ',' || fail()
            end
        elseif c == '['
            next(); v = Any[]; space()
            peek() == ']' && (next(); return v)
            while true
                push!(v, value()); space()
                e = next(); e == ']' && return v; e == ',' || fail()
            end
        elseif c == '"'
            return text()
        elseif c == 't'
            i[] = nextind(s, i[], 4); return true
        elseif c == 'f'
            i[] = nextind(s, i[], 5); return false
        elseif c == 'n'
            i[] = nextind(s, i[], 4); return nothing
        else
            from = i[]
            while peek() in "+-0123456789.eE"; next(); end
            from == i[] && fail()
            return parse(Float64, s[from:prevind(s, i[])])
        end
    end
    value()
end

# The page's own titles of its plots, by the type that a plot's name starts with.
const TITLES = Dict("bode" => ("Bode Plot", "bode"), "sens" => ("Sensitivity", "sensitivity"), "nyq" => ("Nyquist Plot", "nyquist"),
                    "nic" => ("Nichols Chart", "nichols"), "rl" => ("Root Locus", "root_locus"),
                    "imp" => ("Response", "time"), "step" => ("Response", "time"), "ramp" => ("Response", "time"))
function layout_plots!(found::Vector{String}, split)
    split isa AbstractDict || return found
    plot = get(split, "plot", nothing)
    plot isa AbstractString && !(plot in found) && push!(found, plot)
    kids = get(split, "kids", nothing)
    kids isa AbstractVector && foreach(k -> layout_plots!(found, k), kids)
    found
end

"""
    control_plots_layout(name)

Load the layout that was saved in the page under `name` (its Custom button's "Save Layout"):
the page shows it, with its tabs if it was saved with them, in the place of what it showed.
It is an error if no layout is saved under that name.

    control_plots_layout("Frequency | Time")
    control_plots(L; plots = ["Bode Plot", "Nichols Chart"])
    control_plots(G; controller = "C", responses = ["Output Response" => (:reference => :output)])

A transfer function then says which of the layout's plots it is in by their titles, in `plots`
and in `responses` (also for a plot that was declared, in the place of what
`control_plots_declare_bode` and the others give back). It is an error if no plot of the
layout has that title, or several have. (A layout that was saved before the page kept the
titles with it is not checked: the page then takes the first plot with that title. Saving it
again in the page keeps them.) Plots that are declared after it are added to it.
"""
function control_plots_layout(name)
    text = plot_name(name, "control_plots_layout")
    file = joinpath(state_dir(), "layouts.json")
    saved = try
        doc = parse_json(read(file, String))
        Any[l for l in get(doc, "layouts", Any[]) if l isa AbstractDict && get(l, "name", nothing) isa AbstractString]
    catch
        Any[]
    end
    at = findfirst(l -> strip(l["name"]) == text, saved)
    if at === nothing
        names = isempty(saved) ? "none is saved" : "saved are " * join((repr(String(strip(l["name"]))) for l in saved), ", ")
        throw(ArgumentError("control_plots_layout: no layout is saved as $(repr(text)) ($names; $file)"))
    end
    entry = saved[at]
    start_run()
    plots = String[]
    tabs = get(entry, "tabs", nothing)
    tabs isa AbstractVector ? foreach(t -> t isa AbstractDict && layout_plots!(plots, get(t, "split", nothing)), tabs) :
                              layout_plots!(plots, get(entry, "split", nothing))
    titles = get(entry, "titles", nothing)
    LAYOUT_PLOTS[] = titles isa AbstractDict ? Tuple{String,String}[
        (String(get(titles, q, get(TITLES, first(split(q, ':')), ("", ""))[1])), get(TITLES, first(split(q, ':')), ("", ""))[2]) for q in plots] : nothing
    LAYOUT[] = Dict{String,Any}("name" => text, "id" => string(getpid(), "-", time_ns()), "script" => script_of())
    write_state()
end

# The plot that a title names, in `plots` (`time` false) or in `responses` (true): one that
# was declared, or one of the layout that was loaded. An error for a title that the layout
# does not have, or has several times, or that is of the other sort of plot. Whether it is
# known at all (false: for the page to find, as a layout saved without its titles).
function titled_plot(name::String, time::Bool)
    sorts = String[q["type"] for q in DECLARED if q["name"] == name]
    append!(sorts, ("time" for q in TIME_PLOTS if q["name"] == name))
    LAYOUT_PLOTS[] === nothing || append!(sorts, (type for (title, type) in LAYOUT_PLOTS[] if title == name))
    if isempty(sorts)
        LAYOUT_PLOTS[] === nothing && return false
        throw(ArgumentError("control_plots: the layout $(repr(LAYOUT[]["name"])) has no plot titled $(repr(name)). " *
                            "It has " * join((repr(title) for (title, _) in LAYOUT_PLOTS[]), ", ")))
    end
    length(sorts) > 1 && throw(ArgumentError("control_plots: several plots are titled $(repr(name)): which one is not said"))
    (sorts[1] == "time") == time || throw(ArgumentError(time ?
        "control_plots: a response is in a plot over time, and $(repr(name)) is none (it goes into `plots`)" :
        "control_plots: $(repr(name)) is a plot over time: say which response is in it, `responses = [$(repr(name)) => (:reference => :output)]`"))
    true
end

# The first thing that a process says: a new run, which starts with nothing.
function start_run()
    isempty(RUN[]) || return
    RUN[] = string(getpid(), "-", time_ns())
    empty!(SYSTEMS); empty!(TIME_PLOTS); empty!(TIME_SENT); empty!(TABS); empty!(DECLARED)
    empty!(PARAMS); empty!(PARAM_SENT); empty!(PARAM_SCRIPT); empty!(STALE); empty!(GONE)
    empty!(PARAM_LAST); empty!(DERIVED)
    LAYOUT[] = nothing; LAYOUT_PLOTS[] = nothing
    TAB[] = nothing
    empty!(SPLITS)
end

# A script run again in the same session, as with the transfer functions: one that declares
# a tab or a plot that it has declared already starts its layout from the beginning. `keys`:
# what this call declares (a plot by its name, a tab as "tab:" and its name).
function declared_by(script, keys)
    sent = get!(Set{String}, TIME_SENT, script)
    if any(in(sent), keys)
        empty!(sent)
        for list in (TIME_PLOTS, DECLARED, TABS)
            filter!(q -> get(q, "script", "") != script, list)
        end
        # (Unless it is the tab itself that is declared again: its plots are in no tab of before.)
        TAB[] = nothing
        # (Nor in a split of before: only in those opened since, with no plot yet.)
        filter!(s -> !s["used"], SPLITS)
    end
    union!(sent, keys)
    nothing
end

plot_name(name, what) = begin
    text = String(strip(string(name)))
    isempty(text) && throw(ArgumentError("$what: the name is empty"))
    text
end

"""
    control_plots_tab(name)

Start a tab of the page, `name`: the plots that are declared after it
([`control_plots_declare_bode`](@ref) and the others, [`control_plots_declare_timeseries`](@ref))
are in that tab, until the next `control_plots_tab`.

    control_plots_tab("Loop")
    plot_bode = control_plots_declare_bode("Loop Gain")
    plot_nichols = control_plots_declare_nichols("Nichols")
    control_plots_tab("Responses")
    plot_output = control_plots_declare_timeseries("Output Response")

The page makes a tab that is named for the first time (the first one in the place of its own
tab, if that is still as it was at first); after that the tabs are the page's: one that is
closed there stays closed.
"""
function control_plots_tab(name)
    text = plot_name(name, "control_plots_tab")
    start_run()
    script = script_of()
    declared_by(script, ("tab:" * text,))
    any(t -> t["name"] == text, TABS) || push!(TABS, Dict{String,Any}("name" => text, "script" => script))
    TAB[] = text
    empty!(SPLITS)
    write_state()
end

function open_split(dir, what)
    script_of()
    start_run()
    length(SPLITS) >= SPLITS_MOST && throw(ArgumentError("$what: $SPLITS_MOST splits are open already, one in the other"))
    push!(SPLITS, Dict{String,Any}("id" => string(ORDER[] += 1), "dir" => dir, "used" => false))
    nothing
end

"""
    control_plots_vsplit()
    control_plots_hsplit()
    control_plots_endsplit()

Say where the plots of a tab are. The plots that are declared after `control_plots_vsplit()`
are side by side, with a line `|` between them; after `control_plots_hsplit()` one over the
other, with a line `----` between them. All of a split have the same room. A split that is
opened in another is one part of it, as a plot is; `control_plots_endsplit()` closes the one
that was opened last, and [`control_plots_tab`](@ref) closes them all.

    control_plots_vsplit()                    # Bode | (Nyquist over Nichols)
    plot_bode = control_plots_declare_bode("Loop Gain")
    control_plots_hsplit()
    plot_nyquist = control_plots_declare_nyquist("Nyquist")
    plot_nichols = control_plots_declare_nichols("Nichols")
    control_plots_endsplit()
    control_plots_endsplit()

The page lays a tab out as its splits say when they are said for the first time, and again
when they are said otherwise; between that, the layout is the page's to change.
"""
control_plots_vsplit() = open_split("row", "control_plots_vsplit")
@doc (@doc control_plots_vsplit) control_plots_hsplit() = open_split("col", "control_plots_hsplit")
@doc (@doc control_plots_vsplit) function control_plots_endsplit()
    script_of()
    isempty(SPLITS) && throw(ArgumentError("control_plots_endsplit: no split is open"))
    pop!(SPLITS)
    nothing
end

# A plot that is not over time, declared: its entry of the file, and what stands for it.
function declare_plot(name, type, what)
    text = plot_name(name, what)
    start_run()
    script = script_of()
    declared_by(script, (text,))
    any(q -> q["name"] == text, TIME_PLOTS) && throw(ArgumentError("$what: $(repr(text)) is a plot over time already"))
    entry = Dict{String,Any}("name" => text, "type" => type, "tab" => TAB[], "script" => script, "order" => (ORDER[] += 1), "path" => split_path())
    at = findfirst(q -> q["name"] == text, DECLARED)
    at === nothing ? push!(DECLARED, entry) : (DECLARED[at] = entry)
    write_state()
    Plot(text, type)
end

"""
    control_plots_declare_bode(name) -> plot
    control_plots_declare_sensitivity(name) -> plot
    control_plots_declare_nyquist(name) -> plot
    control_plots_declare_nichols(name) -> plot
    control_plots_declare_root_locus(name) -> plot

Declare a plot of the page, with `name` as its title, in the tab that [`control_plots_tab`](@ref)
started last (without one: in the tab that shows). What comes back stands for the plot, to say
which transfer functions are in it:

    plot_bode = control_plots_declare_bode("My Bode")
    plot_locus = control_plots_declare_root_locus("Locus of C")
    control_plots(L; plots = [plot_bode])
    control_plots(C; plots = [plot_bode, plot_locus])

A plot is empty until a transfer function says that it is in it (or is dragged onto it in the
page); a root locus is of one, the last that says so. A plot of that type that the page has
already, with that title, is that plot. One that is named for the first time is put into its
tab; after that the layout is the page's (a plot that is closed there stays closed).
"""
control_plots_declare_bode(name) = declare_plot(name, "bode", "control_plots_declare_bode")
control_plots_declare_sensitivity(name) = declare_plot(name, "sensitivity", "control_plots_declare_sensitivity")
@doc (@doc control_plots_declare_bode) control_plots_declare_sensitivity
control_plots_declare_nyquist(name) = declare_plot(name, "nyquist", "control_plots_declare_nyquist")
@doc (@doc control_plots_declare_bode) control_plots_declare_nyquist
control_plots_declare_nichols(name) = declare_plot(name, "nichols", "control_plots_declare_nichols")
@doc (@doc control_plots_declare_bode) control_plots_declare_nichols
control_plots_declare_root_locus(name) = declare_plot(name, "root_locus", "control_plots_declare_root_locus")
@doc (@doc control_plots_declare_bode) control_plots_declare_root_locus

# The names of the time responses, as the page has them: "open", or "input:output".
const INPUTS = Dict("reference" => "yc", "yc" => "yc", "input_error" => "w", "w" => "w", "noise" => "v", "v" => "v")
const OUTPUTS = Dict("output" => "y", "y" => "y", "error" => "e", "e" => "e", "control" => "u", "u" => "u")
const TIME_INPUTS = Dict("impulse" => "impulse", "imp" => "impulse", "step" => "step", "ramp" => "ramp")
function time_input(input)
    kind = get(TIME_INPUTS, lowercase(string(input)), nothing)
    kind === nothing && throw(ArgumentError("control_plots_declare_timeseries: what goes in is :impulse, :step or :ramp, not $(repr(input))"))
    kind
end

"""
    control_plots_declare_timeseries(name; input = :step, show_input, duration) -> plot
    control_plots_declare_timeseries(names; input = :step, sync = false, show_input, duration) -> plots

Name the plots over time that the page shows: a name or a list of them, each a plot of the
responses to `input` (`:impulse`, `:step` or `:ramp`), or `name => input` for one that is
another's; in the tab that [`control_plots_tab`](@ref) started last. What comes back stands
for the plot (a list of them, for a list of names): a response of a transfer function then
says which of them it is in, by that or by the name:

    plot_output = control_plots_declare_timeseries("Output Response")
    plot_input = control_plots_declare_timeseries("Input Response"; show_input = false)
    control_plots(G; controller = "C", responses = [plot_output => (:reference => :output),
                                                    plot_input => (:reference => :control)])

A plot over time that the page's layout has already, with that name as its title, is that
plot (made one of `input`'s responses if that is said here, else left as it is). The page puts
another that is named for the first time into its layout, with the name as its title; after that the layout is the page's (a plot that is closed there stays closed, and what
goes in can be chosen at its title). Called again, it names more of them. (A script that
names a plot it has named already is taken to be run again, and starts over with its plots.) With `sync = true`, the time axes of the plots of one call go
together: the same time shows in all of them, however one is panned or zoomed.

    control_plots_declare_timeseries(["Output Response", "Input Response"]; sync = true)
    control_plots_declare_timeseries("Mode Responses"; input = :impulse, show_input = false)

`show_input` says whether a plot shows what goes in too, faint: `true` or `false` for all of
the call, or `["Output Response" => false]` for some of them. Without it, as the page has it.

`duration` says how long a time the plot is of, in seconds: its time axis is from 0 to that.
Without it, the page finds that from the responses. Plots whose time axes go together have
one duration: the one that was said last, among their declarations.
"""
function control_plots_declare_timeseries(plots; input = nothing, sync::Bool = false, show_input = nothing, duration = nothing)
    duration === nothing || (duration isa Real && isfinite(duration) && duration > 0) || throw(ArgumentError(
        "control_plots_declare_timeseries: duration is a time in seconds, more than 0, not $(repr(duration))"))
    usual = time_input(something(input, :step))
    named = Dict{String,Any}[]
    for p in (plots isa Union{AbstractString,Symbol,Pair} ? (plots,) : plots)
        name, kind, said = p isa Pair ? (p.first, time_input(p.second), true) : (p, usual, input !== nothing)
        name = String(strip(string(name)))
        isempty(name) && throw(ArgumentError("control_plots_declare_timeseries: a plot's name is empty"))
        any(q -> q["name"] == name, named) && throw(ArgumentError("control_plots_declare_timeseries: $(repr(name)) is named twice"))
        push!(named, Dict{String,Any}("name" => name, "input" => kind, "said" => said))
    end
    duration === nothing || foreach(q -> q["duration"] = Float64(duration), named)
    # (Whether what goes in shows: of all of them, or of some by name; else as the page has it.)
    if show_input isa Bool
        foreach(q -> q["show_input"] = show_input, named)
    elseif show_input !== nothing
        for pair in (show_input isa Pair ? (show_input,) : show_input)
            pair isa Pair && pair.second isa Bool || throw(ArgumentError(
                "control_plots_declare_timeseries: show_input is true, false or a list of name => true or false, not $(repr(show_input))"))
            at = findfirst(q -> q["name"] == String(strip(string(pair.first))), named)
            at === nothing && throw(ArgumentError("control_plots_declare_timeseries: show_input names $(repr(pair.first)), which is not a plot of this call"))
            named[at]["show_input"] = pair.second
        end
    end
    start_run()
    script = script_of()
    declared_by(script, [q["name"] for q in named])
    for q in named
        any(o -> o["name"] == q["name"], DECLARED) && throw(ArgumentError(
            "control_plots_declare_timeseries: $(repr(q["name"])) is declared as another plot already"))
    end
    # (Those of one call whose time axes go together: a name of their own, the first plot's.)
    group = sync && length(named) > 1 ? named[1]["name"] : nothing
    for q in named
        q["script"] = script
        q["sync"] = group
        q["tab"] = TAB[]
        q["order"] = (ORDER[] += 1)
        q["path"] = split_path()
        at = findfirst(o -> o["name"] == q["name"], TIME_PLOTS)
        at === nothing ? push!(TIME_PLOTS, q) : (TIME_PLOTS[at] = q)
    end
    write_state()
    made = Plot[Plot(q["name"], "time") for q in named]
    plots isa Union{AbstractString,Symbol,Pair} ? only(made) : made
end

"""
    control_plots_timeseries_sync(plots...)

Have the time axes of plots over time go together: the same time shows in all of them, however
one is panned or zoomed. `plots`: what [`control_plots_declare_timeseries`](@ref) gave back
(or their names), two or more, or a list of them.

    control_plots_timeseries_sync(plot_output, plot_input, plot_modes)

`duration` says how long a time they are of, all of them, in seconds (as `duration` of
[`control_plots_declare_timeseries`](@ref), in the place of what those said):

    control_plots_timeseries_sync(plot_output, plot_input; duration = 20)
"""
function control_plots_timeseries_sync(plots...; duration = nothing)
    script_of()
    duration === nothing || (duration isa Real && isfinite(duration) && duration > 0) || throw(ArgumentError(
        "control_plots_timeseries_sync: duration is a time in seconds, more than 0, not $(repr(duration))"))
    those = length(plots) == 1 && plots[1] isa Union{AbstractVector,Tuple} ? plots[1] : plots
    names = String[]
    for p in those
        p isa Plot && p.type != "time" && throw(ArgumentError(
            "control_plots_timeseries_sync: $(repr(p.name)) is not a plot over time"))
        name = p isa Plot ? p.name : String(strip(string(p)))
        any(q -> q["name"] == name, TIME_PLOTS) || throw(ArgumentError(
            "control_plots_timeseries_sync: no plot over time is declared as $(repr(name))"))
        name in names || push!(names, name)
    end
    length(names) > 1 || throw(ArgumentError("control_plots_timeseries_sync: two plots over time or more"))
    for q in TIME_PLOTS
        q["name"] in names || continue
        q["sync"] = names[1]
        duration === nothing || (q["duration"] = Float64(duration))
    end
    write_state()
end

# A response, and the plot over time that it is in, if it says one: `"Plot" => response`.
function response_place(r)
    if r isa Pair && r.first isa Plot
        r.first.type == "time" || throw(ArgumentError(
            "control_plots: a response is in a plot over time, and $(repr(r.first.name)) is none (it goes into `plots`)"))
        return response_key(r.second), r.first.name
    end
    if r isa Pair && r.first isa AbstractString &&
       (r.second isa Pair || lowercase(string(r.second)) == "open") && !haskey(INPUTS, lowercase(r.first))
        return response_key(r.second), String(strip(r.first))
    end
    response_key(r), nothing
end
function response_key(r)
    r isa Union{Symbol,AbstractString} && lowercase(string(r)) == "open" && return "open"
    if r isa Pair
        i = get(INPUTS, lowercase(string(r.first)), nothing)
        o = get(OUTPUTS, lowercase(string(r.second)), nothing)
        i === nothing || o === nothing || return "$i:$o"
    end
    throw(ArgumentError("control_plots: a response is :open or input => output, with the inputs " *
                        ":reference, :input_error and :noise and the outputs :output, :error and :control, not $(repr(r))"))
end

"""
    control_plots(G; label, description, color, linestyle, linewidth, show, visible, plots, margins, root_locus, time_response, responses, controller, sensitivity)

Show the continuous-time SISO transfer function `G` (of ControlSystems.jl: `tf`, `zpk`, `ss`,
also with delays) on the page http://control_plots.localhost: in its list, and in the plots
that `plots` and the other arguments say (in none without them: in the page, it is dragged
from the list onto a plot). Call it again to add another one. The first call of a Julia process takes
the place of what was shown before; a later call with a `label` that is already shown takes
the place of that one. A script run again in the same session as a whole (`include`, or VS
Code's "Run file") starts over: what it sent before and no longer sends goes away, once all
its statements that call this package have been evaluated. Some of its lines evaluated by
themselves, in an editor, leave the rest as it is.

- `label`: a short name, for the page's list. Default: the name of the script's variable that
  holds `G` (`control_plots(P)` shows "P"); G1, G2, ... for one that is in no variable of
  the script's top level (`control_plots(C * P)`, or a call from inside a function).
- `description`: a longer text, which shows when the name is pointed at.
- `color`: a CSS colour (`"#d95926"`, `"tomato"`, `:red`), a colour of Colors.jl, or a number
  from 1 for one of the page's own colours (default: the next of those).
- `linestyle`: `:solid` (default), `:dash`, `:dot` or `:dashdot` (or `"-"`, `"--"`, `":"`, `"-."`).
- `linewidth`: in pixels (default: the page's).
- `show`: `false` to have it in its plots but hidden for now, in all of them: its eye in
  the page's list is dashed, and a click on that shows it. Default: `true`. (`hidden =
  true`, as it was said before, is `show = false`.)
- `visible`: `false` for one that is only there for the others, as the `controller` of a
  loop: it shows in no plot, and the page's list has it under the others, by name only,
  with nothing to show it. Default: `true`.
- `plots`: the plots that it shows in, one or a list: plots that were declared
  ([`control_plots_declare_bode`](@ref) and the others: `plots = [plot_bode, plot_nichols]`; a
  root locus is then of this one), plots by their titles (`plots = ["My Bode"]`: declared
  ones, and those of the layout that [`control_plots_layout`](@ref) loaded), and of the page's
  own `:bode`, `:nyquist` and `:nichols`.
  Default: none. In the page, it is dragged from the list onto a plot to show there, and a
  plot's right-click menu takes it out.
- `margins`: `true` to have it in the page's tables of stability margins and bandwidth (and
  its margins in the Bode plot): for one that is a loop gain. Default: `false`. The page's
  list can switch it on and off.
- `root_locus`: `true` for the page's own root locus to be of this one (of the last one that
  says so; without any, of the first that has one). One dragged onto the plot takes its place.
- `time_response`: `true` to draw it in the impulse, step and ramp responses, which show the
  ones that say so.
- `responses`: which of its time responses those are (and with them, `time_response` is
  `true` unless it is said to be `false`): `:open` for the open loop's, or a pair
  `input => output` for the closed loop's (unity negative feedback around `G` with the
  controller K), with the inputs `:reference` (Yc), `:input_error` (W, added where the
  control goes into `G`) and `:noise` (V, added to what is measured), and the outputs
  `:output` (Y, as measured), `:error` (E = Yc − Y) and `:control` (U, as it goes into `G`).
  One or a list: `responses = [:open, :reference => :output]`. Default: the open loop's.
  One can say which plot over time it is in, by what [`control_plots_declare_timeseries`](@ref)
  gave back, or by its name: `responses = [plot_output => (:reference => :output)]`.
- `controller`: the label of another one that is the controller K in that loop, or that
  transfer function itself, once it was added (default: none, K = 1).
- `sensitivity`: `true` to draw the sensitivity S = 1/(1 + G) and the complementary
  sensitivity T = G/(1 + G) of it, as the loop gain of a unity negative feedback loop, in
  the page's sensitivity plot, which shows the ones that say so (a declared one: by `plots`).
  A name in the page's list can be dragged onto the plot.

The page need not be open: it shows what was sent when it is next looked at.
"""
function control_plots(G; label = nothing, description = "", color = nothing,
                       linestyle = :solid, linewidth = nothing, show::Bool = true,
                       hidden::Union{Bool,Nothing} = nothing,
                       visible::Bool = true, plots = nothing, margins::Bool = false, root_locus::Bool = false,
                       time_response::Union{Bool,Nothing} = nothing, responses = nothing,
                       controller = nothing, sensitivity::Bool = false)
    label === nothing && (label = variable_name(G))
    hidden = hidden === nothing ? !show : hidden  # (as it was said before `show`)
    send(describe_as(G), label;
         description, color, linestyle, linewidth, hidden, visible, plots, margins, root_locus,
         time_response, responses, controller, sensitivity, of = G)
end

"""
    control_plots_add(G; label, description, color, linestyle, linewidth, visible, margins)

Add the transfer function `G` to the list of the page http://control_plots.localhost, with
its name and its line; it is in no plot until [`control_plots_show`](@ref) says so (or it is
dragged onto one in the page). The arguments are those of [`control_plots`](@ref).

    control_plots_add(G; color = "#3fae8c")
    control_plots_add(C; linestyle = :dash, visible = false)

`G` can be one that is written with [`control_plots_s`](@ref) and parameters
([`control_plots_param`](@ref)) too: the page then works it out again whenever a parameter's
slider is moved (and an older page shows it as it is at the defaults). A part of it that was
added before it, under a label of its own, is named by that label in it, and follows that one.
"""
function control_plots_add(G; label = nothing, description = "", color = nothing, linestyle = :solid,
                           linewidth = nothing, visible::Bool = true, margins::Bool = false)
    label === nothing && (label = variable_name(G))
    send(describe_as(G), label;
         description, color, linestyle, linewidth, hidden = false, visible, plots = nothing, margins,
         root_locus = false, time_response = nothing, responses = nothing, controller = nothing,
         sensitivity = false, of = G, what = "control_plots_add")
end

"""
    control_plots_derive(label, expression; description, color, linestyle, linewidth, visible, margins)
    control_plots_derive(label; direct, loop, ...)
    control_plots_derive(label, G; ...)

Add a transfer function that is made of the others to the page's list, as
[`control_plots_add`](@ref) adds one: of an open loop, an `expression` of their labels
(`control_plots_derive("L", "C * G")`), which the page works out and keeps up with what C and
G are there; of a closed loop, `direct` and `loop` (see [`control_plots_derived`](@ref)).
With a transfer function in the place of the expression (`control_plots_derive("L", C * G)`,
C and G variables of Julia), it is that one, worked out by Julia, under the label.

Not so where C or G is written with [`control_plots_s`](@ref) (with or without parameters):
`C * G` is then an expression of Julia's, whose parts that were added
([`control_plots_add`](@ref)) are named by their labels. One that is made of such parts
alone, with `+`, `-`, `*` and `/`, is sent as the quoted form is (`"C * G"`), and the page
keeps it up with them. With a part that has no label (a system of ControlSystems.jl that was
not added, a formula in the expression itself: `C * G / (s + 1)`), it is sent as the formula
that it is, the others named in it, and the page works it out with every move of a
parameter's slider. So it is too where the page would read the text otherwise than it is
meant (with a transfer function labelled "2", or "C * G"), and a part is not named where its
label leads back to the one that is derived: it is then in the formula as it is.
"""
function control_plots_derive(label::Union{AbstractString,Symbol}, expression::Union{AbstractString,Nothing} = nothing;
                              direct::Union{AbstractString,Nothing} = nothing, loop::Union{AbstractString,Nothing} = nothing,
                              description = "", color = nothing, linestyle = :solid, linewidth = nothing,
                              visible::Bool = true, margins::Bool = false)
    control_plots_derived(label, expression; direct, loop, description, color, linestyle, linewidth, visible, margins)
end
function control_plots_derive(label::Union{AbstractString,Symbol}, G; description = "", color = nothing,
                              linestyle = :solid, linewidth = nothing, visible::Bool = true, margins::Bool = false)
    isempty(strip(string(label))) && throw(ArgumentError("control_plots_derive: the label is empty"))
    control_plots_add(G; label, description, color, linestyle, linewidth, visible, margins)
end

# The label that is said: as a text, or by a transfer function that was added.
label_said(x, what) = x isa Union{AbstractString,Symbol,Real} ? String(strip(string(x))) :
                      added(x, what)["label"]

# The entry of the list that `G` says: a label, or a transfer function that was added (the
# object itself, or the script's variable of its label).
function added(G, what)
    label = G isa Union{AbstractString,Symbol} ? String(strip(string(G))) : get(ADDED, G, nothing)
    label === nothing && (label = variable_name(G))
    at = label === nothing ? nothing : findfirst(s -> s["label"] == label, SYSTEMS)
    at === nothing && throw(ArgumentError(label === nothing || !(G isa Union{AbstractString,Symbol}) ?
        "$what: this transfer function is not in the page's list. Add it first: control_plots_add(G)" :
        "$what: no transfer function is added as $(repr(label)). Added are " * join((repr(s["label"]) for s in SYSTEMS), ", ")))
    SYSTEMS[at]
end

"""
    control_plots_show(G, plot; io, controller, show)

Show the transfer function `G` in a plot of the page. `G`: one that was added
([`control_plots_add`](@ref): the transfer function itself, also one written with
[`control_plots_s`](@ref), or its label; a derived one or a variable by its
label). `plot`: a plot that was declared ([`control_plots_declare_bode`](@ref)
and the others), a plot by its title, one of the page's own `:bode`, `:nyquist` and
`:nichols`, or a list of such. Call it once for each plot that it is in.

    control_plots_show(G, plot_bode)
    control_plots_show("L", [plot_bode, plot_nichols])
    control_plots_show(G, plot_output; io = (:reference => :output), controller = "C")

- `io`: in a plot over time, which response: `:open` for the open loop's, or
  `input => output` for the closed loop's (see `responses` of [`control_plots`](@ref)).
  Default: `:reference => :output` with a controller, else `:open`.
- `controller`: the label of the one that is the controller K of that loop. A transfer
  function has one controller in the page: the same in all its calls.
- `show`: `false` to have it in the plot but hidden for now, in that plot alone (the
  dashed eye of the plot's card shows it again there, the one of the list in all its
  plots). Default: `true`. (`hidden = true`, as it was said before, is `show = false`.)
"""
function control_plots_show(G, plot; io = nothing, controller = nothing, show::Bool = true,
                            hidden::Union{Bool,Nothing} = nothing)
    # (`hidden`, as it was said before `show`: the other way around.)
    hidden = hidden === nothing ? !show : hidden
    script_of()
    what = "control_plots_show"
    entry = added(G, what)
    label = entry["label"]
    get(entry, "visible", true) || throw(ArgumentError("$what: $(repr(label)) was added with `visible = false`: it shows in no plot"))
    K = controller === nothing ? nothing : label_said(controller, what)
    if K !== nothing
        had = get(entry, "controller", nothing)
        had === nothing || had == K || throw(ArgumentError(
            "$what: $(repr(label)) has the controller $(repr(had)) already. The page has one controller for a transfer function"))
    end
    plots = plot isa Union{AbstractVector,Tuple} ? plot : (plot,)
    isempty(plots) && throw(ArgumentError("$what: no plot is said"))
    # (All of it is looked at before any of it is set: a call that fails changes nothing.)
    shows, inside, times = String[], String[], String[]
    for p in plots
        if p isa Plot
            push!(p.type == "time" ? times : inside, p.name)
        elseif p isa Symbol || (p isa AbstractString && lowercase(p) in PLOTS && !any(q -> q["name"] == p, DECLARED))
            lowercase(string(p)) in PLOTS || throw(ArgumentError("$what: the page's own plots are :bode, :nyquist and :nichols, not $(repr(p))"))
            push!(shows, lowercase(string(p)))
        elseif p isa AbstractString
            title = String(strip(p))
            # (Which sort of plot the title is of: one that is not known is for the page to find.)
            time = any(q -> q["name"] == title, TIME_PLOTS) ||
                   (LAYOUT_PLOTS[] !== nothing && any(q -> q[1] == title && q[2] == "time", LAYOUT_PLOTS[])) ||
                   (io !== nothing && !any(q -> q["name"] == title, DECLARED) && LAYOUT_PLOTS[] === nothing)
            known = titled_plot(title, time)
            time && !known && LAYOUT[] === nothing && throw(ArgumentError("$what: no plot over time is declared as $(repr(title))"))
            push!(time ? times : inside, title)
        else
            throw(ArgumentError("$what: a plot is one that was declared, the title of one, or :bode, :nyquist or :nichols, not $(repr(p))"))
        end
    end
    isempty(times) && (io !== nothing || K !== nothing) && throw(ArgumentError(
        "$what: `io` and `controller` are of a response in a plot over time, and $(join((repr(n) for n in vcat(inside, shows)), ", ")) is none"))
    key = isempty(times) ? nothing : response_key(io === nothing ? (K === nothing && get(entry, "controller", nothing) === nothing ? :open : (:reference => :output)) : io)
    # (The plots of this call, by the names they are said by.)
    said = vcat(shows, inside, times)
    append!(shows, get(entry, "plots", String[]))
    entry["plots"] = String[p for p in PLOTS if p in shows]
    if !isempty(inside)
        entry["in_plots"] = union(get(entry, "in_plots", String[]), inside)
    end
    if key !== nothing
        entry["responses"] = union(get(entry, "responses", String[]), [key])
        places = get!(Dict{String,Vector{String}}, entry, "response_plots")
        places[key] = union(get(places, key, String[]), times)
        entry["time_response"] = true
        K === nothing || (entry["controller"] = K)
    end
    # (Hidden in these plots only, by the names they are said by: `hidden_in`. The `hidden`
    # of `control_plots` is of all its plots.)
    hidden && (entry["hidden_in"] = union(get(entry, "hidden_in", String[]), said))
    write_state()
end

"""
    control_plots_derived(label, expression; description, ...)
    control_plots_derived(label; direct, loop, description, ...)

A transfer function that the page makes of the others, by their labels (those of
`control_plots`, and of other derived ones, sent before it or after):

- of an open loop, an `expression` of labels with `+`, `-`, `*` and `/` (numbers and brackets
  too): `control_plots_derived("L", "G * K")`;
- of a closed loop, `direct / (1 + direct * loop)`, with the direct path and the loop
  function (what goes back from the output, against the input) each such an expression:
  `control_plots_derived("T", direct = "G * K", loop = "1")`.

The page works it out (as zeros, poles and gain where it is a rational function; with
different delays in a sum, or a delay in a closed loop, as samples, which have no time
response and no root locus), and its list has it under "Derived transfer functions", where
it can be changed. The other arguments are those of [`control_plots`](@ref), but for
`label`.
"""
function control_plots_derived(label::Union{AbstractString,Symbol}, expression::Union{AbstractString,Nothing} = nothing;
                               direct::Union{AbstractString,Nothing} = nothing,
                               loop::Union{AbstractString,Nothing} = nothing, description = "", color = nothing,
                               linestyle = :solid, linewidth = nothing, show::Bool = true,
                       hidden::Union{Bool,Nothing} = nothing,
                               visible::Bool = true, plots = nothing, margins::Bool = false, root_locus::Bool = false,
                               time_response::Union{Bool,Nothing} = nothing, responses = nothing,
                               controller = nothing, sensitivity::Bool = false)
    isempty(strip(string(label))) && throw(ArgumentError("control_plots_derived: the label is empty"))
    entry = Dict{String,Any}("kind" => "derived")
    if expression !== nothing
        direct === nothing && loop === nothing || throw(ArgumentError(
            "control_plots_derived: either an expression (an open loop) or `direct` and `loop` (a closed loop), not both"))
        entry["closed"] = false
        entry["expr"] = String(strip(expression))
    else
        direct !== nothing && loop !== nothing || throw(ArgumentError(
            "control_plots_derived: an expression (an open loop), or both `direct` and `loop` (a closed loop)"))
        entry["closed"] = true
        entry["direct"] = String(strip(direct))
        entry["loop"] = String(strip(loop))
    end
    hidden = hidden === nothing ? !show : hidden  # (as it was said before `show`)
    send(entry, label; description, color, linestyle, linewidth, hidden, visible, plots, margins,
         root_locus, time_response, responses, controller, sensitivity)
end

"""
    control_plots_var(label, options; choice, description, ...)

A transfer function that is one of several of the others: `options`, their labels (those of
`control_plots`, `control_plots_derived` or other variables), of which it is `choice`
(default: the first). The page's list has it under "Variable transfer functions", with a
dropdown that chooses another of them; what is made of it (a derived one, a loop that has
it as its controller) follows.

    control_plots_var("C", ["C_lead", "C_pid"]; choice = "C_pid")
    control_plots_derived("L", "C * G")

(An option, and the choice, can be the transfer function itself too, once it was added.)

The other arguments are those of [`control_plots`](@ref), but for `label`.
"""
function control_plots_var(label::Union{AbstractString,Symbol}, options; choice = nothing, description = "",
                           color = nothing, linestyle = :solid, linewidth = nothing, show::Bool = true,
                       hidden::Union{Bool,Nothing} = nothing,
                           visible::Bool = true, plots = nothing, margins::Bool = false, root_locus::Bool = false,
                           time_response::Union{Bool,Nothing} = nothing, responses = nothing,
                           controller = nothing, sensitivity::Bool = false)
    isempty(strip(string(label))) && throw(ArgumentError("control_plots_var: the label is empty"))
    those = options isa Union{AbstractString,Symbol,Sym} ? (options,) : options
    names = String[label_said(o, "control_plots_var") for o in those]
    isempty(names) && throw(ArgumentError("control_plots_var: no transfer functions to choose from"))
    chosen = choice === nothing ? first(names) : label_said(choice, "control_plots_var")
    chosen in names || throw(ArgumentError("control_plots_var: choice must be one of $(repr(names)), not $(repr(choice))"))
    entry = Dict{String,Any}("kind" => "var", "options" => names, "choice" => chosen)
    hidden = hidden === nothing ? !show : hidden  # (as it was said before `show`)
    send(entry, label; description, color, linestyle, linewidth, hidden, visible, plots, margins,
         root_locus, time_response, responses, controller, sensitivity)
end

# (No `try` around the block: that is a scope, and the plots declared in the block would be
# variables of it alone. A block that fails leaves its split open, and the script has failed.)
split_block(dir, what, body) = quote
    $open_split($dir, $what)
    $(esc(body))
    $control_plots_endsplit()
    nothing
end

"""
    @control_plots_vsplit begin ... end
    @control_plots_hsplit begin ... end

A split of a tab as a block: the plots that are declared in it are side by side
(`@control_plots_vsplit`, a line `|` between them) or one over the other
(`@control_plots_hsplit`, a line `----`), all with the same room, and a split in the block is
one part of it. The block is no scope: a plot declared in it is a variable of the script.

    @control_plots_vsplit begin                # Bode | (Nyquist over Nichols)
        plot_bode = control_plots_declare_bode("Loop Gain")
        @control_plots_hsplit begin
            plot_nyquist = control_plots_declare_nyquist("Nyquist")
            plot_nichols = control_plots_declare_nichols("Nichols")
        end
    end

(As [`control_plots_vsplit`](@ref) and [`control_plots_endsplit`](@ref) around the block.)
"""
macro control_plots_vsplit(body)
    split_block("row", "@control_plots_vsplit", body)
end
@doc (@doc var"@control_plots_vsplit") macro control_plots_hsplit(body)
    split_block("col", "@control_plots_hsplit", body)
end

# What both do with an entry of the file: say the rest of it, and write the file.
function send(entry::Union{Dict{String,Any},Function}, label; description, color, linestyle,
              linewidth, hidden, visible, plots, margins, root_locus, time_response, responses,
              controller, sensitivity, of = nothing, what = "control_plots")
    style = get(STYLES, lowercase(string(linestyle)), nothing)
    style === nothing && throw(ArgumentError(
        "control_plots: linestyle must be :solid, :dash, :dot or :dashdot, not $(repr(linestyle))"))
    if linewidth !== nothing && !(linewidth isa Real && isfinite(linewidth) && linewidth > 0)
        throw(ArgumentError("control_plots: linewidth must be a positive number, not $(repr(linewidth))"))
    end
    # (The plots that it is in: the page's own, by their type, and those that were declared.)
    shows, inside = String[], String[]
    for p in (plots === nothing ? () : plots isa Union{Symbol,AbstractString,Plot} ? (plots,) : plots)
        if p isa Plot
            p.type == "time" && throw(ArgumentError(
                "control_plots: $(repr(p.name)) is a plot over time: say which response is in it, " *
                "`responses = [plot => (:reference => :output)]`"))
            p.name in inside || push!(inside, p.name)
        elseif lowercase(string(p)) in PLOTS && (p isa Symbol || !any(q -> q["name"] == p, DECLARED))
            push!(shows, lowercase(string(p)))
        elseif p isa AbstractString
            # (A plot by its title: one that was declared, or one of the layout that was loaded.)
            title = String(strip(p))
            titled_plot(title, false)
            title in inside || push!(inside, title)
        else
            throw(ArgumentError(
                "control_plots: plots must be declared plots, titles of plots, or of :bode, :nyquist and :nichols, not $(repr(p))"))
        end
    end
    shows = String[p for p in PLOTS if p in shows]
    wires, wire_plots = String[], Dict{String,Vector{String}}()
    for r in (responses === nothing ? () : responses isa Union{Symbol,Pair,AbstractString} ? (responses,) : responses)
        key, plot = response_place(r)
        key in wires || push!(wires, key)
        plot === nothing && continue
        # (A plot that was not named yet is one of the step's responses, unless a layout was
        # loaded: the title is then of one of its plots.)
        known = titled_plot(plot, true)
        known || LAYOUT[] !== nothing || any(q -> q["name"] == plot, TIME_PLOTS) ||
            push!(TIME_PLOTS, Dict{String,Any}("name" => plot, "input" => "step", "said" => false, "sync" => nothing, "script" => script_of(), "tab" => TAB[], "order" => (ORDER[] += 1)))
        places = get!(Vector{String}, wire_plots, key)
        plot in places || push!(places, plot)
    end
    K = controller === nothing ? nothing : label_said(controller, what)
    start_run()
    script = script_of()
    name = label === nothing ? "" : String(strip(string(label)))
    # (As they are, for an entry that cannot be made: the call then changes nothing.)
    before = entry isa Function ? (copy(SYSTEMS), deepcopy(SENT), LAST_SCRIPT[]) : nothing
    if isempty(name)
        n = length(SYSTEMS) + 1
        while any(s -> s["label"] == "G$n", SYSTEMS)
            n += 1
        end
        name = "G$n"
    end
    # A script run again in the same session, as a whole: what it no longer sends (a line
    # commented out) goes away, `sweep`. Lines of it evaluated by themselves leave the rest.
    # (What other scripts or the REPL sent stays.)
    if !isempty(script)
        push!(get!(Set{String}, SENT, script), name)
        haskey(RUNS, script) && push!(RUNS[script]["seen"], name)
        LAST_SCRIPT[] = script
    end
    # (An entry that names others of the list by their labels is made now, of the list as
    # it is without what a script that is run again had in it.)
    if entry isa Function
        entry = try
            entry(name)::Dict{String,Any}
        catch
            copy!(SYSTEMS, before[1])
            empty!(SENT)
            merge!(SENT, before[2])
            LAST_SCRIPT[] = before[3]
            rethrow()
        end
    end
    entry["script"] = script
    entry["label"] = name
    entry["description"] = description === nothing ? "" : String(strip(string(description)))
    entry["color"] = color_string(color)
    entry["style"] = style
    entry["width"] = linewidth
    entry["hidden"] = hidden
    entry["visible"] = visible
    entry["plots"] = shows
    isempty(inside) || (entry["in_plots"] = inside)
    entry["margins"] = margins
    entry["time_response"] = something(time_response, !isempty(wires))
    isempty(wires) || (entry["responses"] = wires)
    isempty(wire_plots) || (entry["response_plots"] = wire_plots)
    K === nothing || (entry["controller"] = K)
    entry["sensitivity"] = sensitivity
    entry["root_locus"] = root_locus
    # (The root locus is of one: the one asked for last.)
    root_locus && foreach(s -> s["root_locus"] = false, SYSTEMS)
    # (After the one that this run of the script sent before it, so the page lists them in the
    # order of the calls, also of a script that is run again; the first of a run, or a line
    # evaluated by itself, where it was.)
    run = isempty(script) ? nothing : get(RUNS, script, nothing)
    before = run === nothing ? nothing : get(run, "last", nothing)
    at = findfirst(s -> s["label"] == name, SYSTEMS)
    at === nothing || deleteat!(SYSTEMS, at)
    after = before === nothing || before == name ? nothing :
            findfirst(s -> s["label"] == before, SYSTEMS)
    if after !== nothing
        insert!(SYSTEMS, after + 1, entry)
    elseif at !== nothing
        insert!(SYSTEMS, at, entry)
    else
        push!(SYSTEMS, entry)
    end
    run === nothing || (run["last"] = name)
    # (The object that it is: `control_plots_show(G, ...)` finds it by that.)
    filter!(o -> o.second != name, ADDED)
    of === nothing || (ADDED[of] = name)
    write_state()
end

include("symbolic.jl")
include("pretty.jl")

end
