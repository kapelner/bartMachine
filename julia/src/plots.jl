# The plots of the R package. The engine makes each figure; here it becomes a PNG picture, pixels, or a description that Plots.jl draws.

"""
    Figure

One of the plots of the R package bartMachine, made by a `plot_...` function. It has no size until it is drawn.

- In a notebook, VS Code or Pluto it shows itself, as a PNG picture.
- `png_bytes(figure; width = 800, height = 600, scale = 1)` gives the bytes of a PNG file: `write("fit.png", png_bytes(figure))`.
- `pixels(figure; ...)` gives the picture as a `height x width x 4` array of `UInt8` (red, green, blue, alpha).
- With Plots.jl loaded, `plot(figure)` draws it with the backend of Plots, from [`description`](@ref), and it can be changed like any other plot.
"""
mutable struct Figure
    pointer::Ptr{Cvoid}
    height::Int  # of its picture unless another is asked for
    function Figure(build)
        out = Ref{Ptr{Cvoid}}(C_NULL)
        engine() do _, _
            build(out)
        end
        return finalizer(f -> ccall(sym(:bart_figure_free), Cvoid, (Ptr{Cvoid},), f.pointer), new(out[], 600))
    end
end

"""
    png_bytes(figure; width = 800, height = 600, scale = 1)

The bytes of a PNG file of the figure. The default `height` is larger for the figures of a [`BartCheck`](@ref) with more than two panels: 230 per panel. `scale` enlarges text, marks and lines: 2 for screens of high density. The file is not compressed.
"""
function png_bytes(figure::Figure; width::Integer = 800, height::Integer = figure.height, scale::Real = 1)
    GC.@preserve figure begin
        size = Ref{Csize_t}(0)
        engine() do _, _
            ccall(sym(:bart_figure_png), Int32, (Ptr{Cvoid}, Int32, Int32, Float64, Ptr{UInt8}, Ref{Csize_t}), figure.pointer, width, height, scale, C_NULL, size)
        end
        out = Vector{UInt8}(undef, size[])
        engine() do _, _
            ccall(sym(:bart_figure_png), Int32, (Ptr{Cvoid}, Int32, Int32, Float64, Ptr{UInt8}, Ref{Csize_t}), figure.pointer, width, height, scale, out, size)
        end
        return resize!(out, size[])
    end
end

"""
    pixels(figure; width = 800, height = 600, scale = 1)

The picture as an array of `UInt8` with `height` rows, `width` columns and the four channels red, green, blue and alpha.
"""
function pixels(figure::Figure; width::Integer = 800, height::Integer = figure.height, scale::Real = 1)
    width > 0 && height > 0 || throw(ArgumentError("a figure needs a positive width and height"))
    by_row = Array{UInt8}(undef, 4, width, height)  # as the engine writes them: row by row from the top
    GC.@preserve figure engine() do _, _
        ccall(sym(:bart_figure_render), Int32, (Ptr{Cvoid}, Int32, Int32, Float64, Ptr{UInt8}), figure.pointer, width, height, scale, by_row)
    end
    return permutedims(by_row, (3, 2, 1))
end

Base.show(io::IO, ::MIME"image/png", figure::Figure) = write(io, png_bytes(figure))
Base.show(io::IO, figure::Figure) = print(io, "Figure \"", replace(get(first(description(figure)["panels"]), "title", ""), '\n' => ' '), "\"")

"""
    description(figure)

What the figure shows, as dictionaries and vectors: `"panels"`, each with `"title"`, `"x_label"`, `"y_label"`, `"layers"` of points, lines and bars, and
more. The format is in `bindings/plot/README.md` of the repository. Numbers that are not finite are `nothing`.
"""
function description(figure::Figure)
    GC.@preserve figure begin
        size = Ref{Csize_t}(0)
        engine() do _, _
            ccall(sym(:bart_figure_json), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), figure.pointer, C_NULL, size)
        end
        text = Vector{UInt8}(undef, size[])
        engine() do _, _
            ccall(sym(:bart_figure_json), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), figure.pointer, text, size)
        end
        return parse_json(String(text[1:findlast(!=(0x00), text)]))
    end
end

# ---- JSON, as much of it as the engine writes: so that the package needs no other for it

function parse_json(text::String)
    value, at = json_value(text, 1)
    at = json_space(text, at)
    at > ncodeunits(text) || error("bartMachine: the description of the figure has text after its end")
    return value
end

function json_space(s, i)
    while i <= ncodeunits(s) && codeunit(s, i) in (0x20, 0x0a, 0x0d, 0x09)
        i += 1
    end
    return i
end

function json_value(s::String, i::Int)
    i = json_space(s, i)
    i <= ncodeunits(s) || error("bartMachine: the description of the figure ends early")
    c = codeunit(s, i)
    if c == UInt8('{')
        out = Dict{String, Any}()
        i = json_space(s, i + 1)
        codeunit(s, i) == UInt8('}') && return out, i + 1
        while true
            key, i = json_string(s, json_space(s, i))
            i = json_space(s, i)
            codeunit(s, i) == UInt8(':') || error("bartMachine: the description of the figure lacks a colon")
            out[key], i = json_value(s, i + 1)
            i = json_space(s, i)
            codeunit(s, i) == UInt8('}') && return out, i + 1
            codeunit(s, i) == UInt8(',') || error("bartMachine: the description of the figure lacks a comma")
            i += 1
        end
    elseif c == UInt8('[')
        out = Any[]
        i = json_space(s, i + 1)
        codeunit(s, i) == UInt8(']') && return out, i + 1
        while true
            value, i = json_value(s, i)
            push!(out, value)
            i = json_space(s, i)
            codeunit(s, i) == UInt8(']') && return out, i + 1
            codeunit(s, i) == UInt8(',') || error("bartMachine: the description of the figure lacks a comma")
            i += 1
        end
    elseif c == UInt8('"')
        return json_string(s, i)
    elseif startswith(SubString(s, i), "true")
        return true, i + 4
    elseif startswith(SubString(s, i), "false")
        return false, i + 5
    elseif startswith(SubString(s, i), "null")
        return nothing, i + 4
    end
    j = i
    while j <= ncodeunits(s) && (codeunit(s, j) in UInt8('0'):UInt8('9') || codeunit(s, j) in (UInt8('-'), UInt8('+'), UInt8('.'), UInt8('e'), UInt8('E')))
        j += 1
    end
    j > i || error("bartMachine: the description of the figure has an unknown value")
    return parse(Float64, SubString(s, i, j - 1)), j
end

function json_string(s::String, i::Int)
    codeunit(s, i) == UInt8('"') || error("bartMachine: the description of the figure lacks a text")
    out = IOBuffer()
    i += 1
    while (c = codeunit(s, i)) != UInt8('"')
        if c == UInt8('\\')
            e = codeunit(s, i + 1)
            if e == UInt8('u')
                print(out, Char(parse(UInt16, SubString(s, i + 2, i + 5); base = 16)))
                i += 6
            else
                write(out, e == UInt8('n') ? '\n' : e == UInt8('t') ? '\t' : e == UInt8('r') ? '\r' : e == UInt8('b') ? '\b' : e == UInt8('f') ? '\f' : Char(e))
                i += 2
            end
        else
            write(out, c)
            i += 1
        end
    end
    return String(take!(out)), i + 1
end

# ---- the figures

"""
    shapiro_wilk(x)

The Shapiro-Wilk test of normality of 3 to 5000 numbers, as R's `shapiro.test()`: `(; w, p_value)`.
"""
function shapiro_wilk(x::AbstractVector{<:Real})
    x = convert(Vector{Float64}, x)
    w, p = Ref(NaN), Ref(NaN)
    engine() do _, _
        ccall(sym(:bart_shapiro_wilk), Int32, (Ptr{Float64}, Int32, Ref{Float64}, Ref{Float64}), x, length(x), w, p)
    end
    return (; w = w[], p_value = p[])
end

doubles(x) = convert(Vector{Float64}, vec(collect(x)))
same_length(a, b) = length(a) == length(b) || throw(ArgumentError("the arguments have $(length(a)) and $(length(b)) rows"))

"""
    plot_check_assumption_error_normality(residuals)

The QQ plot of the residuals, with the p-value of the Shapiro-Wilk test of their normality. As R's `check_assumption_error_normality()`.
"""
function plot_check_assumption_error_normality(residuals)
    r = doubles(residuals)
    return Figure(out -> ccall(sym(:bart_plot_residuals_qq), Int32, (Ptr{Float64}, Int32, Ref{Ptr{Cvoid}}), r, length(r), out))
end

"""
    plot_check_assumption_homoskedasticity(x, residuals; against = :fitted)

The residuals against the fitted values, or with `against = :response` against the response. As R's `check_assumption_homoskedasticity()`.
"""
function plot_check_assumption_homoskedasticity(x, residuals; against::Symbol = :fitted)
    against in (:fitted, :response) || throw(ArgumentError("against must be :fitted or :response"))
    x, r = doubles(x), doubles(residuals)
    same_length(x, r)
    return Figure(out -> ccall(sym(:bart_plot_residuals_vs), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Int32, Ref{Ptr{Cvoid}}), x, r, length(x), against === :fitted, out))
end

"""
    plot_y_vs_yhat(y, y_hat; intervals = nothing, kind = :credible, conf_level = 0.95, in_sample = true)

Fitted against actual values, as R's `plot_y_vs_yhat()`. `intervals` is what [`calc_credible_intervals`](@ref) or [`calc_prediction_intervals`](@ref) returned
(then `kind = :prediction`) with this `conf_level`. `in_sample` says in the title whether the rows are those of the training data.
"""
function plot_y_vs_yhat(y, y_hat; intervals = nothing, kind::Symbol = :credible, conf_level::Real = 0.95, in_sample::Bool = true)
    kind in (:credible, :prediction) || throw(ArgumentError("kind must be :credible or :prediction"))
    y, y_hat = doubles(y), doubles(y_hat)
    same_length(y, y_hat)
    lower, upper = intervals === nothing ? (Float64[], Float64[]) : (doubles(intervals[:, 1]), doubles(intervals[:, 2]))
    intervals === nothing || same_length(y, lower)
    code = intervals === nothing ? 0 : kind === :credible ? 1 : 2
    return Figure() do out
        ccall(sym(:bart_plot_y_vs_yhat), Int32, (Ptr{Float64}, Ptr{Float64}, Ptr{Float64}, Ptr{Float64}, Int32, Int32, Float64, Int32, Ref{Ptr{Cvoid}}),
            y, y_hat, isempty(lower) ? C_NULL : lower, isempty(upper) ? C_NULL : upper, length(y), code, conf_level, in_sample, out)
    end
end

of_model(name::Symbol, model::BartModel) =
    GC.@preserve model Figure(out -> ccall(sym(name), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(model), out))

const CONVERGENCE_PLOTS = (sigsqs = :bart_plot_sigsqs, mh_acceptance = :bart_plot_acceptance, num_nodes = :bart_plot_tree_num_nodes, tree_depths = :bart_plot_tree_depths)

"""
    plot_convergence_diagnostics(model; plots = [:sigsqs, :mh_acceptance, :num_nodes, :tree_depths])

R's `plot_convergence_diagnostics()`, as `(; sigsqs, mh_acceptance, num_nodes, tree_depths)`, a [`Figure`](@ref) each: sigma^2 by iteration, with the burn-in
(`nothing` for a classification, which has none), the share of the trees whose proposal was accepted, by iteration and chain, and the numbers of nodes and
the depths of the trees by draw. `plots`: which to make; the others are `nothing`. A model from a file has no record of its sampler, which the first two
need: an `ArgumentError` unless `plots` leaves them out.
"""
function plot_convergence_diagnostics(model::BartModel; plots = keys(CONVERGENCE_PLOTS))
    wanted = plots isa Union{Symbol, AbstractString} ? [Symbol(plots)] : Symbol.(collect(plots))
    for name in wanted
        haskey(CONVERGENCE_PLOTS, name) || throw(ArgumentError("there is no plot $name: they are $(join(keys(CONVERGENCE_PLOTS), ", "))"))
    end
    make(name) = name in wanted && !(name === :sigsqs && is_classification(model)) ? of_model(CONVERGENCE_PLOTS[name], model) : nothing
    return map(make, NamedTuple{keys(CONVERGENCE_PLOTS)}(keys(CONVERGENCE_PLOTS)))
end

"""
    plot_sigsqs_histogram(model; conf_level = 0.95, sigma = false)

The histogram of the draws of sigma^2, or with `sigma = true` of sigma, with a credible interval (regression), as R's `get_sigsqs(plot_hist = TRUE)`.
"""
plot_sigsqs_histogram(model::BartModel; conf_level::Real = 0.95, sigma::Bool = false) = GC.@preserve model Figure() do out
    ccall(sym(:bart_plot_sigsq_histogram), Int32, (Ptr{Cvoid}, Float64, Int32, Ref{Ptr{Cvoid}}), handle(model), conf_level, sigma, out)
end

"""
    plot_investigate_var_importance(inclusion; num_var_plot = length(inclusion.features))

The mean shares of the splits of the `num_var_plot` most used features, with error bars if there are several models. `inclusion` is the result of
[`investigate_var_importance`](@ref) of data or of a model of three or more classes. As R's `investigate_var_importance()`.
"""
function plot_investigate_var_importance(inclusion; num_var_plot::Integer = length(inclusion.features))
    if haskey(inclusion, :by_forest)  # of a multiclass model
        names, means = String.(inclusion.features), doubles(inclusion.mean)
        return Figure() do out
            ccall(sym(:bart_plot_multiclass_var_importance), Int32, (Ptr{Cstring}, Ptr{Float64}, Int32, Int32, Ref{Ptr{Cvoid}}),
                names, means, length(names), num_var_plot, out)
        end
    end
    features, mean, sd = String.(inclusion.features), doubles(inclusion.mean), doubles(inclusion.sd)
    return Figure() do out
        ccall(sym(:bart_plot_var_importance), Int32, (Ptr{Cstring}, Ptr{Float64}, Ptr{Float64}, Int32, Int32, Int32, Ref{Ptr{Cvoid}}),
            features, mean, sd, length(features), size(inclusion.shares, 1), num_var_plot, out)
    end
end

"""
    plot_interaction_investigator(interactions; num_var_plot = 20)

The `num_var_plot` pairs of features that interact most. `interactions` is the result of [`interaction_investigator`](@ref). As R's `interaction_investigator()`.
"""
function plot_interaction_investigator(interactions; num_var_plot::Integer = 20)
    features, mean, sd = String.(interactions.features), doubles(interactions.mean), doubles(interactions.sd)
    return Figure() do out
        ccall(sym(:bart_plot_interactions), Int32, (Ptr{Cstring}, Ptr{Float64}, Ptr{Float64}, Int32, Int32, Int32, Ref{Ptr{Cvoid}}),
            features, mean, sd, length(features), interactions.num_replicates, num_var_plot, out)
    end
end

# The figure of pd_plot(), of its averages
function partial_dependence_figure(values, averages::AbstractMatrix, feature; conf_level::Real = 0.95, classification::Bool = false)
    values, draws = doubles(values), convert(Matrix{Float64}, averages)
    length(values) == size(draws, 1) || throw(ArgumentError("there must be a row of averages per value"))
    return Figure() do out
        ccall(sym(:bart_plot_partial_dependence), Int32, (Ptr{Float64}, Int32, Ptr{Float64}, Int32, Float64, Cstring, Int32, Ref{Ptr{Cvoid}}),
            values, length(values), draws, size(draws, 2), conf_level, String(feature), classification, out)
    end
end

# The same for three or more classes, a panel per class
function partial_dependence_figure(values, averages::AbstractArray{<:Real, 3}, feature; classes, conf_level::Real = 0.95)
    values, draws, labels = doubles(values), convert(Array{Float64, 3}, averages), String.(classes)
    size(draws, 1) == length(values) && size(draws, 3) == length(labels) || throw(ArgumentError("averages must be values × draws × classes"))
    return Figure() do out
        ccall(sym(:bart_plot_multiclass_partial_dependence), Int32,
            (Ptr{Float64}, Int32, Ptr{Float64}, Int32, Ptr{Cstring}, Int32, Float64, Cstring, Ref{Ptr{Cvoid}}),
            values, length(values), draws, size(draws, 2), labels, length(labels), conf_level, String(feature), out)
    end
end

"""
    plot_rmse_by_num_trees(result)

The errors of models by their number of trees: `result` is what [`rmse_by_num_trees`](@ref) returned.
"""
function plot_rmse_by_num_trees(result)
    sizes, rmse = Int32.(result.tree_counts), convert(Matrix{Float64}, result.rmse)
    length(sizes) == size(rmse, 2) || throw(ArgumentError("there must be a column of errors per number of trees"))
    return Figure() do out
        ccall(sym(:bart_plot_rmse_by_num_trees), Int32, (Ptr{Int32}, Int32, Ptr{Float64}, Int32, Int32, Ref{Ptr{Cvoid}}),
            sizes, length(sizes), rmse, size(rmse, 1), result.in_sample, out)
    end
end

"""
    plot_cov_importance_test(test; num_rows, classification = false, title = "bartMachine omnibus test for covariate importance")

The fits of the permuted models and that of the model itself: `test` is what [`cov_importance_test`](@ref) returned for data with `num_rows` rows. As
the plot of R's `cov_importance_test()`. The results for three or more classes and for an ordinal response need no `num_rows`, and their title names the columns by default.
"""
function plot_cov_importance_test(test; num_rows::Union{Integer, Nothing} = nothing, classification::Bool = false, title = nothing)
    fits = doubles(test.permuted_fits)
    if haskey(test, :multiclass)
        about = isempty(test.columns) ? "bartMachine omnibus test for covariate importance" :
            "bartMachine test for importance of covariate(s): " * join(test.columns, ", ")
        of_classes = String(something(title, about * " (multiclass)"))
        return Figure() do out
            ccall(sym(:bart_plot_multiclass_permutation_test), Int32, (Float64, Ptr{Float64}, Int32, Float64, Cstring, Ref{Ptr{Cvoid}}),
                test.fit, fits, length(fits), test.p_value, of_classes, out)
        end
    end
    if haskey(test, :ordinal)
        of_levels = String(something(title, isempty(test.columns) ? "bartMachine omnibus test for covariate importance" :
            "bartMachine test for importance of covariate(s): " * join(test.columns, ", ")))
        return Figure() do out
            ccall(sym(:bart_plot_ordinal_permutation_test), Int32, (Float64, Ptr{Float64}, Int32, Float64, Cstring, Ref{Ptr{Cvoid}}),
                test.fit, fits, length(fits), test.p_value, of_levels, out)
        end
    end
    num_rows === nothing && throw(ArgumentError("num_rows, the number of rows of the data, is needed"))
    title = something(title, "bartMachine omnibus test for covariate importance")
    return Figure() do out
        ccall(sym(:bart_plot_permutation_test), Int32, (Float64, Ptr{Float64}, Int32, Float64, Int32, Int32, Cstring, Ref{Ptr{Cvoid}}),
            test.fit, fits, length(fits), test.p_value, classification, num_rows, String(title), out)
    end
end

"""
    plot_var_selection_by_permute(selected; num_var_plot = length(selected.features))

The local and the global procedures of a variable selection, in two panels, for the `num_var_plot` most used features: `selected` is what
[`var_selection_by_permute`](@ref) returned. As the plot of R's `var_selection_by_permute()`.
"""
function plot_var_selection_by_permute(selected; num_var_plot::Integer = length(selected.features))
    features, inclusion, chosen = String.(selected.features), doubles(selected.inclusion), convert(Matrix{Int32}, selected.chosen)
    local_cutoffs, global_se_cutoffs = doubles(selected.local_cutoffs), doubles(selected.global_se_cutoffs)
    size(chosen) == (length(features), 3) && length(inclusion) == length(local_cutoffs) == length(global_se_cutoffs) == length(features) ||
        throw(ArgumentError("the parts of the selection have different lengths"))
    return Figure() do out
        ccall(sym(:bart_plot_variable_selection), Int32,
            (Ptr{Cstring}, Int32, Ptr{Float64}, Ptr{Int32}, Ptr{Float64}, Float64, Ptr{Float64}, Int32, Ref{Ptr{Cvoid}}),
            features, length(features), inclusion, chosen, local_cutoffs, selected.global_max_cutoff, global_se_cutoffs, num_var_plot, out)
    end
end

# print_tree_illustrations = true: the trees of a model that was just built, to files in the working directory
function illustrate(model::BartModel, stop, verbose::Bool)
    GC.@preserve model begin
        verbose && show_message(engine_text((buffer, size) -> ccall(sym(:bart_tree_illustrations_message), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}),
            handle(model), buffer, size)))
        engine((_, _) -> ccall(sym(:bart_print_tree_illustrations), Int32, (Ptr{Cvoid}, Cstring, Ptr{Cvoid}, Ptr{Cvoid}), handle(model), ".", C_NULL, C_NULL); stop)
    end
end
no_illustrations() = throw(ArgumentError("print_tree_illustrations is not available for models of more than two classes"))
