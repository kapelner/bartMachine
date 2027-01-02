# R's convergence diagnostics, linearity test, early stop of permutation tests, node functions and model matrix (bartMachine 2.3.0)

"""
    ConvergenceDiagnostics

What [`bart_machine_convergence_diagnostics`](@ref) returns: `results`, the numbers by R's names as a `NamedTuple`, and `text`, R's `print()` of them, which the
REPL shows (`show` with `MIME"text/plain"`).
"""
struct ConvergenceDiagnostics
    results::NamedTuple
    text::String
end

Base.show(io::IO, ::MIME"text/plain", d::ConvergenceDiagnostics) = print(io, rstrip(d.text, '\n'))
function Base.show(io::IO, d::ConvergenceDiagnostics)
    converged = d.results.converged[1]
    print(io, "ConvergenceDiagnostics(", length(d.results.rhat), " quantities, ", isnan(converged) ? "no R-hat" : converged == 1 ? "converged" : "not converged", ")")
end

"""
    bart_machine_convergence_diagnostics(model, X = nothing; num_rows = 50, rows = nothing, rhat_threshold = 1.01, geweke_frac1 = 0.1, geweke_frac2 = 0.5,
                            geweke_z_threshold = 1.96, max_rows_shown = 10)

R's `bart_machine_convergence_diagnostics()`: the rank-normalised split R-hat, the bulk and tail effective sample sizes and the Geweke z-score of each
chain (Vehtari et al. 2021; Geweke 1992) of sigma^2 (regression), k (if sampled), the number of leaves of the sum of trees and f(x) at rows of the
training data (for classification on the probit scale), numbers equal to R's. A model read from a file, as in R, has the kept draws only.

`X`: the training data, as a model does not keep them; needed only to check f(x), at `num_rows` evenly spaced rows or at `rows` (from 1; `num_rows = 0`
checks none). R-hat above `rhat_threshold` and |z| above `geweke_z_threshold` flag a quantity; the z-score compares the mean of the first
`geweke_frac1` of each chain with that of its last `geweke_frac2`.

Returns a [`ConvergenceDiagnostics`](@ref): its `text` is R's `print()` of the diagnostics, listing at most `max_rows_shown` flagged rows, and its
`results` have one entry per quantity (sigma^2, k, the number of leaves, then the rows): `quantity` (0 sigma^2, 1 k, 2 number of leaves, 3 f(x), 5 tau^2 of random intercepts),
`row` (from 1, as `rows`; `NaN` but for f(x)), `rhat`, `ess_bulk`, `ess_tail`, `flag`, `geweke_z_max`, `geweke_flag`, `geweke_z` (quantities × chains); and `max_rhat`, `converged`,
`num_chains`, `draws_per_chain`, `thin`, `draws_per_chain_f`, `chains_f` (the chains used for f(x), from 1), `rows` (from 1), `rhat_threshold`, `geweke_frac`, `geweke_z_threshold`,
`dispersed_starts`, `classification`. `NaN` is R's `NA`.

R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8 in regressions
on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if the predictions, or their
error out of sample, change from seed to seed; then use more chains or draws.
"""
function bart_machine_convergence_diagnostics end

bart_machine_convergence_diagnostics(model::BartModel, X = nothing; o...) =
    diagnostics_of(model, X === nothing ? nothing : Data(X, model), sym(:bart_convergence_diagnostics); o...)

"""
    bart_machine_convergence_diagnostics(model::BartExtendedModel, X = nothing; num_rows = 50, rows = nothing, rhat_threshold = 1.01, geweke_frac1 = 0.1,
                            geweke_frac2 = 0.5, geweke_z_threshold = 1.96, max_rows_shown = 10)

The diagnostics of a model whose sampler does more than the trees: f(x) is that of the whole model, with the linear part and the random intercepts (`X`
needs their columns), unlike that of its [`tree_model`](@ref); the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y). The
results have also `log_response`: 1 for a model of log(y).

The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
the printed line says; look at that of f(x).
"""
bart_machine_convergence_diagnostics(model::BartExtendedModel, X = nothing; o...) =
    diagnostics_of(model, X === nothing ? nothing : Data(X), sym(:bart_extended_convergence_diagnostics); o...)

function diagnostics_of(model, data, diagnose::Ptr{Cvoid}; num_rows::Integer = 50, rows = nothing, rhat_threshold::Real = 1.01,
        geweke_frac1::Real = 0.1, geweke_frac2::Real = 0.5, geweke_z_threshold::Real = 1.96, max_rows_shown::Integer = 10)
    given = rows === nothing ? Int32[] : Int32[int32(:rows, r) for r in rows]
    count = rows === nothing ? int32(:num_rows, num_rows) : int32(:rows, length(given))
    out = Ref{Ptr{Cvoid}}(C_NULL)
    with_optional_table(data) do table
        GC.@preserve model given engine() do _, _
            ccall(diagnose, Int32,
                (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Int32}, Float64, Float64, Float64, Float64, Int32, Ref{Ptr{Cvoid}}),
                handle(model), table, count, rows === nothing ? C_NULL : pointer(given), rhat_threshold, geweke_frac1, geweke_frac2,
                geweke_z_threshold, int32(:num_threads, model.num_threads), out)
        end
    end
    results, text = results_after(out[]) do r
        shown = int32(:max_rows_shown, max_rows_shown)
        engine_text((buffer, size) -> ccall(sym(:bart_convergence_text), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), r, shown, buffer, size))
    end
    return ConvergenceDiagnostics(results, text)
end

"""
    bart_machine_convergence_diagnostics(model::BartMulticlassModel, X; num_rows = 50, rows = nothing, rhat_threshold = 1.01, geweke_frac1 = 0.1,
                            geweke_frac2 = 0.5, geweke_z_threshold = 1.96, max_rows_shown = 10)

The diagnostics of a multiclass model: of the number of leaves of every forest (`quantity` 2) and of the probability of every class at the rows of the
training data `X` (`quantity` 4, all rows of the first class first). The results have also `class`: the class of each quantity as its position in
[`class_names`](@ref), from 1 (for the leaves, the class of the forest). A model from a file has no record of its chains: an `ArgumentError`.
"""
function bart_machine_convergence_diagnostics(model::BartMulticlassModel, X; num_rows::Integer = 50, rows = nothing, rhat_threshold::Real = 1.01,
        geweke_frac1::Real = 0.1, geweke_frac2::Real = 0.5, geweke_z_threshold::Real = 1.96, max_rows_shown::Integer = 10)
    given = rows === nothing ? Int32[] : Int32[int32(:rows, r) for r in rows]
    count = rows === nothing ? int32(:num_rows, num_rows) : int32(:rows, length(given))
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model given begin
        with_table(Data(X)) do table
            engine() do _, _
                ccall(sym(:bart_multiclass_convergence_diagnostics), Int32,
                    (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Int32}, Float64, Float64, Float64, Float64, Int32, Ref{Ptr{Cvoid}}),
                    handle(model), table, count, rows === nothing ? C_NULL : pointer(given), rhat_threshold, geweke_frac1, geweke_frac2,
                    geweke_z_threshold, int32(:num_threads, model.num_threads), out)
            end
        end
        results, text = results_after(out[]) do r
            shown = int32(:max_rows_shown, max_rows_shown)
            engine_text((buffer, size) -> ccall(sym(:bart_multiclass_convergence_text), Int32,
                (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), handle(model), r, shown, buffer, size))
        end
        # the engine's codes of the classes are from 0
        return ConvergenceDiagnostics(merge(results, (; class = results.class .+ 1)), text)
    end
end

# Calls f(table) with the table of C, or C_NULL for none
with_optional_table(f, data) = data === nothing ? f(C_NULL) : with_table(f, data)

"""
    leaves(model, X)

The leaf that each row of `X` reaches in every tree of every posterior sample, by its position in the tree (the `node` of [`extract_raw_node_data`](@ref), 1
for the root, as Julia indexes): an array rows × samples × trees. Two rows share a leaf where their numbers are equal, as R's
`node_prediction_training_data_indices()` tells.
"""
function leaves(model::BartModel, X)
    data = Data(X, model)
    out = Array{Int32}(undef, data.num_rows, num_samples(model), num_trees(model))
    with_table(data) do table
        GC.@preserve model out engine() do _, _
            ccall(sym(:bart_leaves), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Int32}), handle(model), table, out)
        end
    end
    out .+= Int32(1)  # the engine numbers the nodes from 0
    return out
end

"""
    node_prediction_training_data_indices(model, X, new_data = nothing)

R's `node_prediction_training_data_indices()`: whether row s of `new_data` (`nothing`: the training data) and training row i reach the same leaf of
tree t of sample g, an array `new rows × samples × trees × training rows` of `Bool`. [`leaves`](@ref) tells the same in far less memory. `X`: the
training data, which a model does not keep.
"""
function node_prediction_training_data_indices(model::BartModel, X, new_data = nothing)
    training = Data(X, model)
    new = new_data === nothing ? nothing : Data(new_data, model)
    n_star = new === nothing ? training.num_rows : new.num_rows
    out = Array{UInt8}(undef, n_star, num_samples(model), num_trees(model), training.num_rows)
    with_table(training) do t
        with_optional_table(new) do n
            GC.@preserve model out engine() do _, _
                ccall(sym(:bart_same_leaf), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{UInt8}), handle(model), t, n, out)
            end
        end
    end
    return out .!= 0
end

"""
    get_projection_weights(model, X, new_data = nothing; regression_kludge = false, y = nothing)

R's `get_projection_weights()`: a row per row of `new_data` (`nothing`: the training data) and a column per training
row, the average over the samples of the sum over the trees of 1 / (number of trees × the training rows in the leaf) for the training rows in the
leaf of the row. `X`: the training data, which a model does not keep.

With `regression_kludge` (regression only) the weights are multiplied by the slope of the least-squares line of the predictions at `new_data` on
the averages of `y`, the response of the training data, with these weights.
"""
function get_projection_weights(model::BartModel, X, new_data = nothing; regression_kludge::Bool = false, y::Union{Nothing, AbstractVector{<:Real}} = nothing)
    training = Data(X, model)
    regression_kludge && y === nothing && throw(ArgumentError("regression_kludge needs y, the response of the training data"))
    response = regression_kludge ? Vector{Float64}(y) : Float64[]
    !regression_kludge || length(response) == training.num_rows ||
        throw(ArgumentError("y has $(length(response)) rows and the training data have $(training.num_rows)"))
    new = new_data === nothing ? nothing : Data(new_data, model)
    out = Matrix{Float64}(undef, new === nothing ? training.num_rows : new.num_rows, training.num_rows)
    with_table(training) do t
        with_optional_table(new) do n
            threads = int32(:num_threads, model.num_threads)
            GC.@preserve model out engine() do _, _
                if regression_kludge
                    ccall(sym(:bart_scaled_projection_weights), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Ptr{Cvoid}, Int32, Ptr{Float64}),
                        handle(model), t, response, n, threads, out)
                else
                    ccall(sym(:bart_projection_weights), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}), handle(model), t, n, threads, out)
                end
            end
        end
    end
    return out
end

"""
    extract_raw_node_data(model, X = nothing; g = 1)

R's `extract_raw_node_data()` as a table: a row per node of every tree of posterior sample `g` (from 1, as in R), the trees in their
order, each root first and the two daughters of a node next to each other. A `NamedTuple` of columns of one number per row (`NaN`: none): `tree`
(from 1), `node` (the position in the tree, 1 for the root), `depth` (a count: 0 for the root), `is_leaf`, `left` (the position of the left daughter;
the right one is next; `NaN` for a leaf), `split_feature` (from 1, the position in [`feature_names`](@ref); `NaN` for a leaf), `split_value`,
`missing_right`, `leaf_value` (on the scale of the trees), `num_records` (the training rows in the node), `y_avg` (with the option
`keep_leaf_y_avg`), `posterior_mean` and `posterior_variance` of a leaf value. Every index is from 1, as Julia indexes (R's `string_id` is
`"tree<tree>_node<node - 1>"`).

`X`: the training data, for the numbers of records and the posterior moments; without it they are `NaN`.
"""
function extract_raw_node_data(model::BartModel, X = nothing; g::Integer = 1)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    with_optional_table(X === nothing ? nothing : Data(X, model)) do table
        GC.@preserve model engine() do _, _
            ccall(sym(:bart_node_table), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ref{Ptr{Cvoid}}), handle(model), table, int32(:g, g - 1), out)
        end
    end
    t = take_results(out[])
    # the engine numbers trees, nodes and features from 0; NaN (none, for a leaf) stays NaN
    return merge(t, (tree = t.tree .+ 1, node = t.node .+ 1, left = t.left .+ 1, split_feature = t.split_feature .+ 1))
end

"""
    dummify_data(X; options...)

The model matrix that the trees of a model of `X` would split on, as R's `dummify_data()` without options: `(; names, matrix)`, the names of its
columns and a column for each, the numeric columns, an indicator per level of each factor and, with `use_missing_data` and `missing_indicators`,
those of missing values. `NaN` where a value is missing.
"""
function dummify_data(X; options...)
    data = Data(X)
    o = merged(options)
    names, matrix = String[], zeros(0, 0)
    with_table(data) do table
        with_options(o, data, false) do c, _
            count, size = Ref{Int32}(0), Ref{Csize_t}(0)
            engine((_, _) -> ccall(sym(:bart_count_features), Int32, (Ptr{Cvoid}, Ref{COptions}, Ref{Int32}), table, c, count))
            engine((_, _) -> ccall(sym(:bart_feature_names_of), Int32, (Ptr{Cvoid}, Ref{COptions}, Ptr{UInt8}, Ref{Csize_t}), table, c, C_NULL, size))
            text = Vector{UInt8}(undef, size[])
            GC.@preserve text engine((_, _) -> ccall(sym(:bart_feature_names_of), Int32, (Ptr{Cvoid}, Ref{COptions}, Ptr{UInt8}, Ref{Csize_t}),
                table, c, text, size))
            names = [String(n) for n in split(String(text[1:size[]]), '\0'; keepempty = false)]
            matrix = Matrix{Float64}(undef, data.num_rows, count[])
            GC.@preserve matrix engine() do _, _
                if isempty(options)
                    ccall(sym(:bart_model_matrix), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}), table, C_NULL, matrix)
                else
                    ccall(sym(:bart_model_matrix), Int32, (Ptr{Cvoid}, Ref{COptions}, Ptr{Float64}), table, c, matrix)
                end
            end
        end
    end
    return (; names, matrix)
end

"""
    ols_residuals(X, y)

The residuals of the least-squares regression of `y` on [`dummify_data`](@ref) of `X`, which R's `linearity_test(X = X, y = y)` models; `NaN` for
the rows with missing values, which the regression leaves out.
"""
function ols_residuals(X, y::AbstractVector{<:Real})
    data = Data(X)
    length(y) == data.num_rows || throw(ArgumentError("y has $(length(y)) rows and the data have $(data.num_rows)"))
    y = Vector{Float64}(y)
    out = Vector{Float64}(undef, length(y))
    with_table(data) do table
        GC.@preserve y out engine() do _, _
            ccall(sym(:bart_ols_residuals), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ptr{Float64}), table, y, out)
        end
    end
    return out
end

"""
    permutation_stop_after(stop_alpha, num_permutations)

The number of permuted models at least as good as the model after which a permutation test with R's `stop_alpha` stops, as its p-value is above
`stop_alpha` whatever the others do: max(1, floor(stop_alpha (num_permutations + 1))); 0 (never) for `stop_alpha = nothing` or `NaN`.
"""
function permutation_stop_after(stop_alpha, num_permutations::Integer)
    out = Ref{Int32}(0)
    alpha = stop_alpha === nothing ? NaN : Float64(stop_alpha)
    engine((_, _) -> ccall(sym(:bart_permutation_stop_after), Int32, (Float64, Int32, Ref{Int32}), alpha, int32(:num_permutations, num_permutations), out))
    return Int(out[])
end

"""
    linearity_test(X, y; num_permutations = 100, stop_alpha = nothing, progress, stop, options...)

R's `linearity_test(X = X, y = y)`: a model of the residuals of the least-squares regression of `y` on `X` ([`ols_residuals`](@ref)), whose fit is
compared with that of `num_permutations` models of null draws; it is better than theirs if `y` is not linear in the data. `y` is the response, not
the residuals. `stop_alpha`: as for [`cov_importance_test`](@ref). No value of `X` may be missing. Returns what `cov_importance_test` returns.

The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and gets
a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign does not
change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the wild bootstrap:
Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008; re-projection: Freedman
& Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages; strongly skewed noise can
still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5% (n = 100) and 3% (n = 500) of data
sets, heteroskedastic linear data in 7% and 8%.
"""
function linearity_test(X, y::AbstractVector{<:Real}; num_permutations::Integer = 100, stop_alpha = nothing, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data = Data(X)
    length(y) == data.num_rows || throw(ArgumentError("y has $(length(y)) rows and the data have $(data.num_rows)"))
    num_permutations >= 1 || throw(ArgumentError("there must be at least one permutation"))
    response = Response(Vector{Float64}(y), nothing)
    fit, p_value, permuted = Ref(NaN), Ref(NaN), Vector{Float64}(undef, num_permutations)
    stop_after, done = permutation_stop_after(stop_alpha, num_permutations), Ref{Int32}(0)
    with_problem(data, response, o) do table, y, c, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_linearity_test), Int32,
                (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Float64}, Ptr{Float64}, Ref{Int32}, Ref{Float64}),
                table, y, c, int32(:num_permutations, num_permutations), stop_after, threads, progress, user, fit, permuted, done, p_value)
        end
    end
    return (; fit = fit[], permuted_fits = permuted[1:done[]], p_value = p_value[])
end
