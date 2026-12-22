# Functions that build many models

"""
    cross_validate(X, y; grid = (;), folds = 5, target, progress, stop, options...)

Out-of-fold predictions of the models of a grid. `grid` has values to try for some of `k`, `q`, `nu`, `alpha` and `num_trees`, for example
`(k = [2, 3, 5], num_trees = [50, 200])`; every combination is a model. A vector of named tuples is a list of the points themselves, such as
`[(nu = 3, q = 0.9), (nu = 10, q = 0.75)]`, for settings that go together. `folds` is a number of folds of random rows (the same for the same `seed`), or
the fold of every row, 1, 2, ....

Returns `(; predictions, points)`: a row per row of `X` and a column per point of the grid, and the points as named tuples.
"""
function cross_validate(X, y; grid = (;), folds = 5, target = nothing, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    if grid isa AbstractVector  # the points themselves
        isempty(grid) && throw(ArgumentError("the grid has no points"))
        points = collect(grid)
        names = keys(first(points))
        all(p -> keys(p) == names, points) || throw(ArgumentError("every point of a grid must name the same settings"))
    else
        names = keys(grid)
        # the last name changes fastest
        points = vec([NamedTuple{keys(grid)}(reverse(values)) for values in Iterators.product(reverse(Tuple(grid))...)])
    end
    for name in names
        name in (:k, :q, :nu, :alpha, :num_trees) || throw(ArgumentError("a grid can have k, q, nu, alpha and num_trees, not $name"))
    end
    doubles(name) = name in names ? Float64[p[name] for p in points] : Float64[]
    k, q, nu, alpha = doubles(:k), doubles(:q), doubles(:nu), doubles(:alpha)
    trees = :num_trees in names ? Int32[int32(:num_trees, p.num_trees) for p in points] : Int32[]
    address(x) = isempty(x) ? C_NULL : pointer(x)
    fold = folds isa Integer ? Int32[] : Int32[int32(:folds, f) for f in folds]
    folds isa Integer || length(fold) == data.num_rows || throw(ArgumentError("there must be one fold per row"))
    num_folds = folds isa Integer ? folds : maximum(fold; init = 0)
    out = Matrix{Float64}(undef, data.num_rows, length(points))
    GC.@preserve k q nu alpha trees fold begin
        # bart_grid
        c_grid = Ref((Int32(length(points)), address(k), address(q), address(nu), address(alpha), address(trees)))
        with_problem(data, response, o) do table, y, c, threads
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_cross_validate), Int32,
                    (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{Cvoid}, Ptr{Int32}, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}),
                    table, y, c, c_grid, address(fold), int32(:folds, num_folds), threads, progress, user, out)
            end
        end
    end
    return (; predictions = out, points)
end

"""
    permutation_test(X, y; columns = [], num_permutations = 100, stop_alpha = nothing, target, progress, stop, options...)

Tests whether `columns` of `X` help to explain the response: their rows are permuted together, and the model fitted again, `num_permutations` times.
With no columns, the test is of all of them, by permuting the response.

With `stop_alpha` (R's of `cov_importance_test()`), the test stops as soon as its p-value must be above `stop_alpha` whatever the other permutations
give (the sequential p-value of Besag and Clifford 1991; [`permutation_stop_after`](@ref) tells after how many permuted models that fit at least as
well), with the numbers that R gives.

Returns `(; fit, permuted_fits, p_value)`: the fit of the model to its training data (the pseudo R^2, or the share of rows misclassified at the
probability 1/2), that of the permuted models (those done), and (b + 1) / (permutations done + 1), where b of them fit at least as well.
"""
function permutation_test(X, y; columns = String[], num_permutations::Integer = 100, stop_alpha = nothing, target = nothing, progress = nothing,
        stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    num_permutations >= 1 || throw(ArgumentError("there must be at least one permutation"))
    columns = columns isa Union{AbstractString, Symbol} ? [columns] : columns
    positions = Int32[position(data, name) - 1 for name in columns]
    fit, p_value, permuted = Ref(NaN), Ref(NaN), Vector{Float64}(undef, num_permutations)
    stop_after, done = permutation_stop_after(stop_alpha, num_permutations), Ref{Int32}(0)
    with_problem(data, response, o) do table, y, c, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_permutation_test_ex), Int32,
                (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{Int32}, Int32, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Float64}, Ptr{Float64},
                 Ref{Int32}, Ref{Float64}),
                table, y, c, positions, length(positions), int32(:num_permutations, num_permutations), stop_after, threads, progress, user, fit,
                permuted, done, p_value)
        end
    end
    return (; fit = fit[], permuted_fits = permuted[1:done[]], p_value = p_value[])
end

"""
    select_variables(X, y; num_replicates = 10, num_permutations = 100, selection_num_trees = 20, selection_alpha = 0.05,
                     target, progress, stop, options...)

Finds the features that the trees use more often than in models of permuted responses (Bleich et al. 2014). The shares of the splits are averaged over
`num_replicates` models of the data and compared with those of `num_permutations` models of permuted responses, all with `selection_num_trees` trees:
few trees make the features compete. Nothing can be chosen if `1 / (num_permutations + 1) > selection_alpha`.

The models always have uniform split probabilities, so a `sparse` among the options is ignored: the sparse prior piles the splits of every model, null
ones included, onto a few features, which raises the cutoffs until hardly anything is selected.

How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
(calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with 250
and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature fell
below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification 40-65%, where
the local rule found 60-90%. The error rates kept to `selection_alpha` in every setting. This is a property of the procedures, not of their
implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which costs
power for weak effects, so the local rule is the one to use when weak effects matter.

Returns `(; features, inclusion, local_names, global_max, global_se, chosen, local_cutoffs, global_max_cutoff, global_se_cutoffs)`: the names of the
features, their average shares, and the names of those chosen by the local rule (the least strict), the global max rule (the strictest) and the
global SE rule; then, for plots, the choices as a matrix with a column per rule, and what a share must exceed to be chosen by each rule.
"""
function select_variables(X, y; num_replicates::Integer = 10, num_permutations::Integer = 100, selection_num_trees::Integer = 20,
        selection_alpha::Real = 0.05, target = nothing, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    features, inclusion, chosen = String[], Float64[], zeros(Int32, 0, 3)
    local_cutoffs, global_se_cutoffs, global_max_cutoff = Float64[], Float64[], Ref(Inf)
    with_problem(data, response, o) do table, y, c, threads
        count = Ref{Int32}(0)
        engine() do _, _
            ccall(sym(:bart_count_features), Int32, (Ptr{Cvoid}, Ref{COptions}, Ref{Int32}), table, c, count)
        end
        features = names_of_features(table, c)
        length(features) == count[] || error("bartMachine: the engine counts the features of the data differently")
        inclusion, chosen = Vector{Float64}(undef, count[]), Matrix{Int32}(undef, count[], 3)
        local_cutoffs, global_se_cutoffs = Vector{Float64}(undef, count[]), Vector{Float64}(undef, count[])
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_select_variables_with_cutoffs), Int32,
                (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Int32, Float64, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Ptr{Int32},
                    Ptr{Float64}, Ref{Float64}, Ptr{Float64}),
                table, y, c, int32(:num_replicates, num_replicates), int32(:num_permutations, num_permutations),
                int32(:selection_num_trees, selection_num_trees), selection_alpha, threads, progress, user, inclusion, chosen,
                local_cutoffs, global_max_cutoff, global_se_cutoffs)
        end
    end
    rule(j) = features[chosen[:, j] .!= 0]
    return (; features, inclusion, local_names = rule(1), global_max = rule(2), global_se = rule(3), chosen,
        local_cutoffs, global_max_cutoff = global_max_cutoff[], global_se_cutoffs)
end

# The names of the features that a model of the data would have
function names_of_features(table, c::Ref{COptions})
    size = Ref{Csize_t}(0)
    engine() do _, _
        ccall(sym(:bart_feature_names_of), Int32, (Ptr{Cvoid}, Ref{COptions}, Ptr{UInt8}, Ref{Csize_t}), table, c, C_NULL, size)
    end
    names = Vector{UInt8}(undef, size[])
    engine() do _, _
        ccall(sym(:bart_feature_names_of), Int32, (Ptr{Cvoid}, Ref{COptions}, Ptr{UInt8}, Ref{Csize_t}), table, c, names, size)
    end
    # each name is followed by a zero byte
    return String.(split(String(names[1:size[]]), '\0'; keepempty = false))
end

"""
    replicate_inclusion(X, y; num_replicates = 5, count_trees = false, target, progress, stop, options...)

The share of every feature among the splits (`count_trees`: among the trees that use it) in `num_replicates` models of the data, as R's
`investigate_var_importance()`. Returns `(; features, shares, mean, sd)`; `shares` has a row per model and a column per feature.
"""
function replicate_inclusion(X, y; num_replicates::Integer = 5, count_trees::Bool = false, target = nothing, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    num_replicates >= 1 || throw(ArgumentError("there must be at least one replicate"))
    features, shares = String[], zeros(0, 0)
    with_problem(data, response, o) do table, y, c, threads
        features = names_of_features(table, c)
        shares = Matrix{Float64}(undef, num_replicates, length(features))
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_replicate_inclusion), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}),
                table, y, c, int32(:num_replicates, num_replicates), count_trees, threads, progress, user, shares)
        end
    end
    mean = engine_mean(shares; dims = 1)   # as R's investigate_var_importance(): the engine's column means
    sd = [sqrt(sum(abs2, shares[:, j] .- mean[j]) / (num_replicates - 1)) for j in eachindex(mean)]
    return (; features, shares, mean, sd)
end

"""
    replicate_interactions(X, y; num_replicates = 5, target, progress, stop, options...)

How often pairs of features interact, over `num_replicates` models of the data, as R's `interaction_investigator()`. Returns
`(; features, num_replicates, mean, sd)`: matrices of which only elements (i, j) with i <= j are counted; the others are NaN.
"""
function replicate_interactions(X, y; num_replicates::Integer = 5, target = nothing, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    num_replicates >= 1 || throw(ArgumentError("there must be at least one replicate"))
    features, mean, sd = String[], zeros(0, 0), zeros(0, 0)
    with_problem(data, response, o) do table, y, c, threads
        features = names_of_features(table, c)
        mean, sd = (Matrix{Float64}(undef, length(features), length(features)) for _ in 1:2)
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_replicate_interactions), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Ptr{Float64}),
                table, y, c, int32(:num_replicates, num_replicates), threads, progress, user, mean, sd)
        end
    end
    return (; features, num_replicates = Int(num_replicates), mean, sd)
end

"""
    rmse_by_num_trees(X, y; tree_counts = [5, 10, 20, 50, 100], num_replicates = 5, holdout_share = nothing, progress, stop, options...)

The RMSE of models with each of `tree_counts` trees (regression; the option `num_trees` is not used), as R's `rmse_by_num_trees()`: on the training data, or with `holdout_share` (such as 0.2) on
that share of the rows, held out at random. Returns `(; num_trees, in_sample, rmse)`; `rmse` has a row per replicate and a column per number of trees.
"""
function rmse_by_num_trees(X, y; tree_counts = [5, 10, 20, 50, 100], num_replicates::Integer = 5, holdout_share::Union{Nothing, Real} = nothing,
        progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, nothing)
    sizes = Int32[int32(:tree_counts, t) for t in tree_counts]
    num_replicates >= 1 && !isempty(sizes) || throw(ArgumentError("there must be a number of trees and a replicate"))
    rmse = Matrix{Float64}(undef, num_replicates, length(sizes))
    with_problem(data, response, o) do table, y, c, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_rmse_by_num_trees), Int32,
                (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{Int32}, Int32, Int32, Int32, Float64, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}),
                table, y, c, sizes, length(sizes), int32(:num_replicates, num_replicates), holdout_share === nothing, something(holdout_share, 0.2), threads, progress, user, rmse)
        end
    end
    return (; tree_counts = Int.(sizes), in_sample = holdout_share === nothing, rmse)
end
