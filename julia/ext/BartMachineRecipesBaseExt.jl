"""
Draws a `BartMachine.Figure` with Plots.jl (or anything else that understands the recipes of RecipesBase): `plot(figure)`. The figure is drawn from its
description, with the marks, colors, titles and limits that the R package bartMachine gives its plots with ggplot2.
"""
module BartMachineRecipesBaseExt

using BartMachine: BartMachine, Figure, description
using RecipesBase

const SHAPES = Dict("circle" => :circle, "open_circle" => :circle, "cross" => :xcross, "star" => :star8)
# ggplot2 gives sizes in mm; a mark of Plots has its size in points, as a radius of sorts, and a line its width in pixels
marker_size(mm) = 1.6 * mm
line_width(mm) = 2.2 * mm

# the numbers of an axis without their sign
function absolute(v)
    v = abs(v)
    return isinteger(v) ? string(Int(v)) : string(round(v; sigdigits = 6))
end

numbers(x) = Float64[v === nothing ? NaN : v for v in x]
field(layer, name, otherwise) = (v = get(layer, name, nothing); v === nothing ? otherwise : v)

# ggplot2 adds 5% of the range on either side of the limits, whether they are given or come from the data
function limits(given, values)
    low, high = given[1], given[2]
    finite = filter(isfinite, values)
    low === nothing && (low = isempty(finite) ? 0.0 : minimum(finite))
    high === nothing && (high = isempty(finite) ? 1.0 : maximum(finite))
    margin = high > low ? 0.05 * (high - low) : 0.5
    return (low - margin, high + margin)
end

@recipe function f(figure::Figure)
    panels = description(figure)["panels"]
    layout := (length(panels), 1)
    # panels above each other are too low for a label of two lines, unless the figure is higher and its letters are smaller
    long_labels = length(panels) > 1 && any(panel -> occursin('\n', panel["y_label"]), panels)
    (figure.height > 600 || long_labels) && (size --> (600, figure.height))
    for (p, panel) in enumerate(panels)
        layers = panel["layers"]
        xs = reduce(vcat, [vcat(numbers(field(l, "x", [])), numbers(field(l, "x_end", []))) for l in layers]; init = Float64[])
        ys = reduce(vcat, [vcat(numbers(field(l, "y", [])), filter(isfinite, numbers(field(l, "y_end", [])))) for l in layers if l["type"] != "vlines"];
            init = Float64[])
        any(l -> l["type"] == "bars", layers) && push!(ys, 0.0)
        categories = panel["categories"]
        x_limits = isempty(categories) ? limits(panel["x_limits"], xs) : (0.4, length(categories) + 0.6)
        y_categories = get(panel, "y_categories", [])
        y_limits = isempty(y_categories) ? limits(panel["y_limits"], ys) : (0.4, length(y_categories) + 0.6)
        minimal = panel["theme"] == "minimal"
        legend = panel["legend"]
        shown = legend === nothing ? Set{String}() : Set(String[])
        for (number, layer) in enumerate(layers)
            kind = layer["type"]
            x, y = numbers(field(layer, "x", [])), numbers(field(layer, "y", []))
            x_end, y_end = numbers(field(layer, "x_end", [])), numbers(field(layer, "y_end", []))
            color, size, alpha = field(layer, "color", "#000000"), field(layer, "size", 0.5), field(layer, "alpha", 1.0)
            dashed = field(layer, "dashed", false) ? :dash : :solid
            @series begin
                subplot := p
                # what all series of a panel share
                title := panel["title"] * (isempty(panel["subtitle"]) ? "" : "\n" * panel["subtitle"])
                titlelocation := :left
                titlefontsize := 11
                xguide := panel["x_label"]
                yguide := panel["y_label"]
                long_labels && (yguidefontsize := 8)
                xlims := x_limits
                ylims := y_limits
                background_color_inside := minimal ? "#FFFFFF" : "#EBEBEB"
                foreground_color_grid := minimal ? "#EBEBEB" : "#FFFFFF"
                gridalpha := 1
                gridlinewidth := 1
                framestyle := :grid
                tick_direction := minimal ? :none : :out
                if !isempty(categories)
                    xticks := (1:length(categories), categories)
                    xrotation := 90
                end
                isempty(y_categories) || (yticks := (1:length(y_categories), y_categories))
                get(panel, "y_absolute", false) && (yformatter := absolute)
                legend := legend === nothing ? false : :outerright
                legendtitle := legend === nothing || isempty(legend["title"]) ? nothing : legend["title"]
                label := ""
                if kind == "points"
                    seriestype := :scatter
                    colors, shapes = field(layer, "colors", []), field(layer, "shapes", [])
                    shape = field(layer, "shape", "circle")
                    background = minimal ? "#FFFFFF" : "#EBEBEB"
                    # which marks are open: all, none or, where the points have shapes of their own (variables that were not selected), some
                    open = isempty(shapes) ? shape == "open_circle" : any(==("open_circle"), shapes)
                    markershape := isempty(shapes) ? SHAPES[shape] : [SHAPES[s] for s in shapes]
                    markersize := marker_size(size)
                    markercolor := if isempty(shapes)
                        open ? background : isempty(colors) ? color : colors
                    else
                        [s == "open_circle" ? background : isempty(colors) ? color : colors[i] for (i, s) in enumerate(shapes)]
                    end
                    markeralpha := alpha  # of an open one too: GR draws the outline with it
                    markerstrokecolor := isempty(colors) ? color : colors
                    markerstrokewidth := open || shape in ("cross", "star") ? 1 : 0
                    markerstrokealpha := alpha
                    if legend !== nothing && isempty(colors)
                        # the entry of the legend that this layer is
                        entries = legend["entries"]
                        found = findfirst(e -> e["color"] == color && e["shape"] == shape && !get(e, "dashed", false) && !(e["label"] in shown), entries)
                        if found !== nothing
                            push!(shown, entries[found]["label"])
                            label := entries[found]["label"]
                        end
                    end
                    x, y
                elseif kind == "line"
                    seriestype := :path
                    linecolor := color
                    linewidth := line_width(size)
                    linealpha := alpha
                    linestyle := dashed
                    if legend !== nothing
                        entries = legend["entries"]
                        found = findfirst(e -> e["color"] == color && get(e, "dashed", false) == (dashed === :dash) && !(e["label"] in shown), entries)
                        if found !== nothing && legend["lines"]
                            push!(shown, entries[found]["label"])
                            label := entries[found]["label"]
                        end
                    end
                    x, y
                elseif kind == "hlines"
                    seriestype := :hline
                    linecolor := color
                    linewidth := line_width(size)
                    linestyle := dashed
                    y
                elseif kind == "vlines"
                    seriestype := :vline
                    linecolor := color
                    linewidth := line_width(size)
                    linestyle := dashed
                    x
                elseif kind == "abline"
                    seriestype := :path
                    linecolor := color
                    linewidth := line_width(size)
                    linestyle := dashed
                    ends = [x_limits[1], x_limits[2]]
                    ends, layer["intercept"] .+ layer["slope"] .* ends
                elseif kind == "segments"
                    seriestype := :path
                    linecolor := color
                    linewidth := line_width(size)
                    # an infinite end goes to the edge of the panel
                    to = [isfinite(v) ? v : v > 0 ? y_limits[2] : y_limits[1] for v in y_end]
                    reduce(vcat, [[x[i], x_end[i], NaN] for i in eachindex(x)]; init = Float64[]),
                    reduce(vcat, [[y[i], to[i], NaN] for i in eachindex(y)]; init = Float64[])
                elseif kind == "bars"
                    seriestype := :bar
                    bar_width := field(layer, "bar_width", 0.9)
                    fillcolor := field(layer, "fill", "#595959")
                    linecolor := field(layer, "outline", false) ? color : field(layer, "fill", "#595959")
                    linewidth := field(layer, "outline", false) ? line_width(size) : 0
                    if legend !== nothing
                        entries = legend["entries"]
                        found = findfirst(e -> e["color"] == field(layer, "fill", "#595959") && !(e["label"] in shown), entries)
                        if found !== nothing
                            push!(shown, entries[found]["label"])
                            label := entries[found]["label"]
                        end
                    end
                    x, y
                elseif kind == "errorbars"
                    seriestype := :path
                    linecolor := color
                    linewidth := line_width(size)
                    half = field(layer, "bar_width", 0.9) / 2
                    reduce(vcat, [[x[i], x[i], NaN, x[i] - half, x[i] + half, NaN, x[i] - half, x[i] + half, NaN] for i in eachindex(x)]; init = Float64[]),
                    reduce(vcat, [[y[i], y_end[i], NaN, y[i], y[i], NaN, y_end[i], y_end[i], NaN] for i in eachindex(y)]; init = Float64[])
                elseif kind == "ribbon"
                    seriestype := :path
                    linealpha := 0
                    fillrange := y_end
                    fillcolor := field(layer, "fill", "#595959")
                    fillalpha := alpha
                    x, y
                elseif kind == "texts"
                    seriestype := :scatter
                    markeralpha := 0
                    markerstrokewidth := 0
                    markersize := 0
                    series_annotations := [(String(text), 8, :bottom, Symbol(color)) for text in layer["labels"]]
                    x, y
                else
                    error("BartMachine: the figure has a layer of the unknown type $kind")
                end
            end
        end
    end
end

end
