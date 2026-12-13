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

    {"format": 1, "run": "...", "source": "/path/of/the/script.jl", "systems": [...]}

with a system as `kind` "zpk" (`zeros` and `poles` as [re, im] pairs, `gain`, `delay` in
seconds: the page works its response out at any frequency) or "samples" (`w` in rad/s, `mag`,
`phase` in rad, not wrapped, and `span`, the lowest and the highest of the system's own
frequencies: for what is not a rational function with a delay; the page reads between them),
with `label`, `description`, `color`, `style`, `width`, `hidden`, `root_locus`,
`time_response`, `margins` (whether its stability margins are said), `text` and `tex`, and `plots` (which of "bode", "nyquist" and "nichols" it
shows in: only if that was said, all of them without).
"""
module ControlPlots

export control_plots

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
        "source" => isempty(PROGRAM_FILE) || isinteractive() ? nothing : abspath(PROGRAM_FILE),
        "systems" => SYSTEMS,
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
    control_plots(G; label, description, color, linestyle, linewidth, hidden, plots, margins, root_locus, time_response)

Show the continuous-time SISO transfer function `G` (of ControlSystems.jl: `tf`, `zpk`, `ss`,
also with delays) on the page http://control_plots.localhost, in its Bode plot, Nyquist plot
and Nichols chart (and, if asked for, its root locus and time responses). Call it again to add another one. The first call of a Julia process takes
the place of what was shown before; a later call with a `label` that is already shown takes
the place of that one (so a script can be run again in the same session).

- `label`: a short name, for the page's list. Default: the name of the script's variable that
  holds `G` (`control_plots(P)` shows "P"); G1, G2, ... for one that is in no variable of
  the script's top level (`control_plots(C * P)`, or a call from inside a function).
- `description`: a longer text, which shows when the name is pointed at.
- `color`: a CSS colour (`"#d95926"`, `"tomato"`, `:red`), a colour of Colors.jl, or a number
  from 1 for one of the page's own colours (default: the next of those).
- `linestyle`: `:solid` (default), `:dash`, `:dot` or `:dashdot` (or `"-"`, `"--"`, `":"`, `"-."`).
- `linewidth`: in pixels (default: the page's).
- `hidden`: `true` to list it without drawing it, until it is switched on in the page.
- `plots`: which of the plots it shows in, of `:bode`, `:nyquist` and `:nichols`: one of them
  or a list (`plots = [:bode, :nichols]`). Default: all three. The page's list can change it
  (hold the eye of its entry).
- `margins`: `false` to leave it out of the page's table of stability margins (and its
  margins out of the Bode plot): for one that is not a loop gain, as a controller or a plant
  alone. Default: `true`. The page's list can switch it on and off.
- `root_locus`: `true` for the root locus to be of this one (of the last one that says so;
  without any, of the first that has one). The page's list can choose another.
- `time_response`: `true` to draw it in the impulse, step and ramp responses, which show the
  ones that say so. The page's list can switch each on and off.

The page need not be open: it shows what was sent when it is next looked at.
"""
function control_plots(G; label = nothing, description = "", color = nothing,
                       linestyle = :solid, linewidth = nothing, hidden::Bool = false,
                       plots = nothing, margins::Bool = true, root_locus::Bool = false, time_response::Bool = false)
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
    entry = describe(G)::Dict{String,Any}
    if isempty(RUN[])  # the first of this process: a new run, which starts with nothing
        RUN[] = string(getpid(), "-", time_ns())
        empty!(SYSTEMS)
    end
    name = label === nothing ? something(variable_name(G), "") : String(strip(string(label)))
    if isempty(name)
        n = length(SYSTEMS) + 1
        while any(s -> s["label"] == "G$n", SYSTEMS)
            n += 1
        end
        name = "G$n"
    end
    entry["label"] = name
    entry["description"] = String(strip(string(description)))
    entry["color"] = color_string(color)
    entry["style"] = style
    entry["width"] = linewidth
    entry["hidden"] = hidden
    shows === nothing || (entry["plots"] = shows)
    entry["margins"] = margins
    entry["time_response"] = time_response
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
