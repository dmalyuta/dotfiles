"""
The Julia side of the dotfiles' `gui control_plots` (bin/ui/control_plots): the page at
http://control_plots.localhost, which shows the Bode plot, the Nyquist plot, the Nichols
chart, the root locus and the time responses of transfer functions.

    using ControlSystems, ControlPlots
    G = tf(1, [1, 0.4, 1])
    control_plots(G; label = "G", description = "The plant")

`control_plots` is all there is. It only writes the transfer functions of this Julia process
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
`time_response`, `responses` (which: "open", or "input:output" of the closed loop, with
the inputs "yc", "w", "v" and the outputs "y", "e", "u") and `controller` (the label of the
K of that loop), `sensitivity` (whether it is in the sensitivity plot), `margins` (whether its stability margins are said), `text` and `tex`, and `plots` (which of "bode", "nyquist" and "nichols" it
shows in: only if that was said, all of them without).
"""
module ControlPlots

export control_plots, control_plots_derived, control_plots_var, control_plots_declare_timeseries, control_plots_clear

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
    dir = state_dir()
    mkpath(dir)
    doc = Dict{String,Any}(
        "format" => FORMAT,
        "run" => RUN[],
        # (The script that was run; in a session, as the REPL of VS Code, there is none to name.)
        "source" => !isempty(LAST_SCRIPT[]) ? LAST_SCRIPT[] : isempty(PROGRAM_FILE) || isinteractive() ? nothing : abspath(PROGRAM_FILE),
        "systems" => SYSTEMS,
        "time_plots" => TIME_PLOTS,
    )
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
        return file
    end
    ""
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
    isempty(RUN[]) && (RUN[] = string(getpid(), "-", time_ns()))
    empty!(SYSTEMS)
    empty!(SENT)
    empty!(TIME_PLOTS)
    empty!(TIME_SENT)
    write_state()
end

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
    control_plots_declare_timeseries(plots; input = :step, sync = false, show_input)

Name the plots over time that the page shows: `plots`, a name or a list of them, each a plot
of the responses to `input` (`:impulse`, `:step` or `:ramp`), or `name => input` for one
that is another's. A response of a transfer function then says which of them it is in:

    control_plots_declare_timeseries(["Output Response", "Input Response", "Mode Responses" => :impulse])
    control_plots(G; controller = "C", responses = ["Output Response" => (:reference => :output),
                                                    "Input Response" => (:reference => :control)])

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
"""
function control_plots_declare_timeseries(plots; input = nothing, sync::Bool = false, show_input = nothing)
    usual = time_input(something(input, :step))
    named = Dict{String,Any}[]
    for p in (plots isa Union{AbstractString,Symbol,Pair} ? (plots,) : plots)
        name, kind, said = p isa Pair ? (p.first, time_input(p.second), true) : (p, usual, input !== nothing)
        name = String(strip(string(name)))
        isempty(name) && throw(ArgumentError("control_plots_declare_timeseries: a plot's name is empty"))
        any(q -> q["name"] == name, named) && throw(ArgumentError("control_plots_declare_timeseries: $(repr(name)) is named twice"))
        push!(named, Dict{String,Any}("name" => name, "input" => kind, "said" => said))
    end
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
    isempty(RUN[]) && (RUN[] = string(getpid(), "-", time_ns()); empty!(SYSTEMS); empty!(TIME_PLOTS); empty!(TIME_SENT))
    # (A script run again in the same session, as with the transfer functions: one that names
    # a plot it has named already starts from the beginning.)
    script = script_of()
    sent = get!(Set{String}, TIME_SENT, script)
    if any(q -> q["name"] in sent, named)
        empty!(sent)
        filter!(q -> get(q, "script", "") != script, TIME_PLOTS)
    end
    # (Those of one call whose time axes go together: a name of their own, the first plot's.)
    group = sync && length(named) > 1 ? named[1]["name"] : nothing
    for q in named
        q["script"] = script
        q["sync"] = group
        push!(sent, q["name"])
        at = findfirst(o -> o["name"] == q["name"], TIME_PLOTS)
        at === nothing ? push!(TIME_PLOTS, q) : (TIME_PLOTS[at] = q)
    end
    write_state()
end

# A response, and the plot over time that it is in, if it says one: `"Plot" => response`.
function response_place(r)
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
    control_plots(G; label, description, color, linestyle, linewidth, hidden, visible, plots, margins, root_locus, time_response, responses, controller, sensitivity)

Show the continuous-time SISO transfer function `G` (of ControlSystems.jl: `tf`, `zpk`, `ss`,
also with delays) on the page http://control_plots.localhost, in its Bode plot, Nyquist plot
and Nichols chart (and, if asked for, its root locus and time responses). Call it again to add another one. The first call of a Julia process takes
the place of what was shown before; a later call with a `label` that is already shown takes
the place of that one. A script run again in the same session (`include`, or VS Code's "Run
file") starts over when it sends a label it sent already: what it sent before and no longer
sends goes away.

- `label`: a short name, for the page's list. Default: the name of the script's variable that
  holds `G` (`control_plots(P)` shows "P"); G1, G2, ... for one that is in no variable of
  the script's top level (`control_plots(C * P)`, or a call from inside a function).
- `description`: a longer text, which shows when the name is pointed at.
- `color`: a CSS colour (`"#d95926"`, `"tomato"`, `:red`), a colour of Colors.jl, or a number
  from 1 for one of the page's own colours (default: the next of those).
- `linestyle`: `:solid` (default), `:dash`, `:dot` or `:dashdot` (or `"-"`, `"--"`, `":"`, `"-."`).
- `linewidth`: in pixels (default: the page's).
- `hidden`: `true` to list it without drawing it, until it is switched on in the page.
- `visible`: `false` for one that is only there for the others, as the `controller` of a
  loop: it shows in no plot, and the page's list has it under the others, by name only,
  with nothing to show it. Default: `true`.
- `plots`: which of the plots it shows in, of `:bode`, `:nyquist` and `:nichols`: one of them
  or a list (`plots = [:bode, :nichols]`). Default: all three. The page's list can change it
  (hold the eye of its entry).
- `margins`: `true` to have it in the page's tables of stability margins and bandwidth (and
  its margins in the Bode plot): for one that is a loop gain. Default: `false`. The page's
  list can switch it on and off.
- `root_locus`: `true` for the root locus to be of this one (of the last one that says so;
  without any, of the first that has one). The page's list can choose another.
- `time_response`: `true` to draw it in the impulse, step and ramp responses, which show the
  ones that say so. The page's list can switch each on and off (hold the eye of its entry).
- `responses`: which of its time responses those are (and with them, `time_response` is
  `true` unless it is said to be `false`): `:open` for the open loop's, or a pair
  `input => output` for the closed loop's (unity negative feedback around `G` with the
  controller K), with the inputs `:reference` (Yc), `:input_error` (W, added where the
  control goes into `G`) and `:noise` (V, added to what is measured), and the outputs
  `:output` (Y, as measured), `:error` (E = Yc − Y) and `:control` (U, as it goes into `G`).
  One or a list: `responses = [:open, :reference => :output]`. Default: the open loop's.
  One can say which plot over time it is in, by the name that [`control_plots_declare_timeseries`](@ref)
  gave it: `responses = ["Output Response" => (:reference => :output)]`.
- `controller`: the label of another one that is the controller K in that loop (default:
  none, K = 1).
- `sensitivity`: `true` to draw the sensitivity S = 1/(1 + G) and the complementary
  sensitivity T = G/(1 + G) of it, as the loop gain of a unity negative feedback loop, in
  the page's sensitivity plot, which shows the ones that say so. The page's list can switch
  each on and off (hold the eye of its entry), and a name in the list can be dragged onto
  the plot.

The page need not be open: it shows what was sent when it is next looked at.
"""
function control_plots(G; label = nothing, description = "", color = nothing,
                       linestyle = :solid, linewidth = nothing, hidden::Bool = false,
                       visible::Bool = true, plots = nothing, margins::Bool = false, root_locus::Bool = false,
                       time_response::Union{Bool,Nothing} = nothing, responses = nothing,
                       controller = nothing, sensitivity::Bool = false)
    send(describe(G)::Dict{String,Any}, label === nothing ? variable_name(G) : label;
         description, color, linestyle, linewidth, hidden, visible, plots, margins, root_locus,
         time_response, responses, controller, sensitivity)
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
`label`; `hidden` is `true` unless it is said to be `false`: a derived one is in no plot
until it is shown.
"""
function control_plots_derived(label::Union{AbstractString,Symbol}, expression::Union{AbstractString,Nothing} = nothing;
                               direct::Union{AbstractString,Nothing} = nothing,
                               loop::Union{AbstractString,Nothing} = nothing, description = "", color = nothing,
                               linestyle = :solid, linewidth = nothing, hidden::Bool = true,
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

The other arguments are those of [`control_plots`](@ref), but for `label`.
"""
function control_plots_var(label::Union{AbstractString,Symbol}, options; choice = nothing, description = "",
                           color = nothing, linestyle = :solid, linewidth = nothing, hidden::Bool = false,
                           visible::Bool = true, plots = nothing, margins::Bool = false, root_locus::Bool = false,
                           time_response::Union{Bool,Nothing} = nothing, responses = nothing,
                           controller = nothing, sensitivity::Bool = false)
    isempty(strip(string(label))) && throw(ArgumentError("control_plots_var: the label is empty"))
    names = String[String(strip(string(o))) for o in (options isa Union{AbstractString,Symbol} ? (options,) : options)]
    isempty(names) && throw(ArgumentError("control_plots_var: no transfer functions to choose from"))
    chosen = choice === nothing ? first(names) : String(strip(string(choice)))
    chosen in names || throw(ArgumentError("control_plots_var: choice must be one of $(repr(names)), not $(repr(choice))"))
    entry = Dict{String,Any}("kind" => "var", "options" => names, "choice" => chosen)
    send(entry, label; description, color, linestyle, linewidth, hidden, visible, plots, margins,
         root_locus, time_response, responses, controller, sensitivity)
end

# What both do with an entry of the file: say the rest of it, and write the file.
function send(entry::Dict{String,Any}, label; description, color, linestyle, linewidth, hidden, visible,
              plots, margins, root_locus, time_response, responses, controller, sensitivity)
    style = get(STYLES, lowercase(string(linestyle)), nothing)
    style === nothing && throw(ArgumentError(
        "control_plots: linestyle must be :solid, :dash, :dot or :dashdot, not $(repr(linestyle))"))
    if linewidth !== nothing && !(linewidth isa Real && isfinite(linewidth) && linewidth > 0)
        throw(ArgumentError("control_plots: linewidth must be a positive number, not $(repr(linewidth))"))
    end
    shows = nothing
    if plots !== nothing
        shows = String[lowercase(string(p)) for p in (plots isa Union{Symbol,AbstractString} ? (plots,) : plots)]
        all(in(PLOTS), shows) || throw(ArgumentError(
            "control_plots: plots must be of :bode, :nyquist and :nichols, not $(repr(plots))"))
        shows = String[p for p in PLOTS if p in shows]
    end
    wires, wire_plots = String[], Dict{String,Vector{String}}()
    for r in (responses === nothing ? () : responses isa Union{Symbol,Pair,AbstractString} ? (responses,) : responses)
        key, plot = response_place(r)
        key in wires || push!(wires, key)
        plot === nothing && continue
        # (A plot that was not named yet is one of the step's responses.)
        any(q -> q["name"] == plot, TIME_PLOTS) ||
            push!(TIME_PLOTS, Dict{String,Any}("name" => plot, "input" => "step", "said" => false, "sync" => nothing, "script" => script_of()))
        places = get!(Vector{String}, wire_plots, key)
        plot in places || push!(places, plot)
    end
    if isempty(RUN[])  # the first of this process: a new run, which starts with nothing
        RUN[] = string(getpid(), "-", time_ns())
        empty!(SYSTEMS)
    end
    script = script_of()
    name = label === nothing ? "" : String(strip(string(label)))
    if isempty(name)
        n = length(SYSTEMS) + 1
        while any(s -> s["label"] == "G$n", SYSTEMS)
            n += 1
        end
        name = "G$n"
    end
    # A script run again in the same session: one that sends a label it has sent already starts
    # from the beginning, so what it no longer sends (a line commented out) goes away. (What
    # other scripts or the REPL sent stays.)
    if !isempty(script)
        sent = get!(Set{String}, SENT, script)
        if name in sent
            empty!(sent)
            filter!(s -> get(s, "script", "") != script, SYSTEMS)
        end
        push!(sent, name)
        LAST_SCRIPT[] = script
    end
    entry["script"] = script
    entry["label"] = name
    entry["description"] = String(strip(string(description)))
    entry["color"] = color_string(color)
    entry["style"] = style
    entry["width"] = linewidth
    entry["hidden"] = hidden
    entry["visible"] = visible
    shows === nothing || (entry["plots"] = shows)
    entry["margins"] = margins
    entry["time_response"] = something(time_response, !isempty(wires))
    isempty(wires) || (entry["responses"] = wires)
    isempty(wire_plots) || (entry["response_plots"] = wire_plots)
    controller === nothing || (entry["controller"] = String(strip(string(controller))))
    entry["sensitivity"] = sensitivity
    entry["root_locus"] = root_locus
    # (The root locus is of one: the one asked for last.)
    root_locus && foreach(s -> s["root_locus"] = false, SYSTEMS)
    # (One that is shown already goes to the end with the others of this run of the script: the
    # page lists them in the order of the calls, also of a script that is run again.)
    at = findfirst(s -> s["label"] == name, SYSTEMS)
    at === nothing || deleteat!(SYSTEMS, at)
    push!(SYSTEMS, entry)
    write_state()
end

end
