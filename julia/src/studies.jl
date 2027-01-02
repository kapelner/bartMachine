# Functions that build many models

"""
    k_fold_cv(X, y; grid = (;), k_folds = 5, folds_vec = nothing, loss_function, prob_rule_class = 0.5, heteroskedastic = false, num_variance_trees,
              variance_prior_sd, summarize_posterior_via = :mean, target, progress, stop, verbose = false, options...)

Cross-validation as R's `k_fold_cv()`, at every point of a grid. `grid` has values to try for some of `k`, `q`, `nu`, `alpha` and `num_trees`, for example
`(k = [2, 3, 5], num_trees = [50, 200])`; every combination is a model. A vector of named tuples is a list of the points themselves, such as
`[(nu = 3, q = 0.9), (nu = 10, q = 0.75)]`, for settings that go together. `k_folds` is a number of folds of random rows (the same for the same `seed`);
`folds_vec`, if given, is the fold of every row, 1, 2, .... As in R, a fold's model of a regression has one chain unless `num_chains` is given.

Returns `(; predictions, points, folds, ..., oos_error, best)`: the out-of-fold predictions (a row per row of `X` and a column per point of the grid;
for classification, probabilities of the target), the points as named tuples, the fold of every row, and the errors, one per point:

- regression: `L1`, `L2`, `rmse` and `pseudo_rsq`; with `quantile` instead `check_loss`, the mean check loss, `pseudo_r1`, 1 minus its ratio to that of the sample quantile, and
  `share_below`, the share of the responses at most their predictions; with `loss_function = :log_density` also `log_density`, the mean log predictive density of the
  responses on the scale of y (larger is better), and `pointwise_log_density`, that of every response (rows × points);
- classification: `confusion_matrix` (3 × 3 × points: the actual classes in rows, the predicted ones in columns, in the order of `classes`, the target
  first, and the shares of errors in the margins), `misclassification_error` (rounded to 3 decimals as in R), `brier_score` and `log_loss`; a row is
  predicted to be of the target class when its probability is above `prob_rule_class`;
- `oos_error`, the one to compare: the check loss with `quantile` or what `loss_function` names: for regression `:rmse` (the default) or `:log_density`, minus `log_density`, which judges the
  whole predictive distribution (the models of the folds then have other seeds, as in R); for classification `:brier` (the default), `:log` or `:misclassification`; and `best`, the
  position of the point with the smallest (`nothing` if no error is defined).

`heteroskedastic = true` is for regressions with a noise whose standard deviation depends on the predictors, by a forest of `num_variance_trees` (50) trees with the prior `variance_prior_sd` (1.5), as in
[`bart_machine_extended`](@ref); `nu` and `q` have no effect on them.

`summarize_posterior_via`, for a regression, says what the prediction of a row is of its posterior draws, as for [`predict`](@ref): `:mean`, `:median` or `:mode`. The errors are those of these
predictions. With `verbose = true`, R's warning if a few extreme draws rule some of the means of models of log(y).

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too, and the grid has no `nu` and `q`. The `predictions` are then the probabilities of the levels (rows × levels × points),
`predicted` the most probable level (rows × points), `classes` the levels and `confusion_matrix` (levels + 1) × (levels + 1) × points; the errors are also
`ranked_probability_score`, the sum over the cutpoints of the Brier scores of P(y ≤ level), which is the default `loss_function` (`:rps`).

[`bart_machine_cv`](@ref) also builds the model with the best setting.
"""
function k_fold_cv(X, y; grid = (;), k_folds::Integer = 5, folds_vec = nothing, loss_function::Union{Symbol, Nothing} = nothing, prob_rule_class::Real = 0.5,
        heteroskedastic::Bool = false, num_variance_trees = nothing, variance_prior_sd = nothing, summarize_posterior_via::Symbol = :mean, target = nothing,
        progress = nothing, stop = nothing, verbose::Bool = false, options...)
    ordinal, options = ordinal_part(options)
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
    via = code_of(:summarize_posterior_via, POSTERIOR_SUMMARIES, summarize_posterior_via)
    of_noise = heteroskedastic || variance_prior_sd !== nothing  # the engine refuses the prior without heteroskedastic models
    if ordinal !== nothing
        no_target(target)
        of_noise && throw(ArgumentError("heteroskedastic needs a numeric response"))
        via == 0 || throw(ArgumentError("summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities"))
        return ordinal_k_fold_cv(X, y, ordinal, options; points, k, q, nu, alpha, trees, k_folds, folds_vec, loss_function, progress, stop)
    end
    o = merged(options)
    data, response = problem(X, y, target)
    of_noise && response.classes !== nothing && throw(ArgumentError("heteroskedastic needs a numeric response"))
    fold, num_folds = folds_of(folds_vec, k_folds, data.num_rows)
    chosen_loss = code_of(:loss_function, LOSSES, something(loss_function, :brier))
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve k q nu alpha trees fold begin
        # bart_grid
        c_grid = Ref((Int32(length(points)), address(k), address(q), address(nu), address(alpha), address(trees)))
        with_problem(data, response, o) do table, y, c, threads
            cross_validate(e) = engine(; progress, stop) do progress, user
                ccall(sym(:bart_k_fold_cv_via), Int32,
                    (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{CExtendedOptions}, Ptr{Cvoid}, Ptr{Int32}, Int32, Int32, Float64, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid},
                     Ref{Ptr{Cvoid}}),
                    table, y, c, e, c_grid, address(fold), num_folds, chosen_loss, prob_rule_class, via, threads, progress, user, out)
            end
            if of_noise
                with_extended_options(cross_validate; linear_covariates = String[], random_intercepts = nothing, heteroskedastic, num_variance_trees, variance_prior_sd)
            else
                cross_validate(C_NULL)
            end
        end
    end
    r = take_results(out[])
    verbose && haskey(r, :unreliable_means) && warn_unreliable_means(r.unreliable_means, data.num_rows)
    found = (; predictions = reshape(r.y_hat, data.num_rows, length(points)), points, folds = Int.(r.folds))
    errors = haskey(r, :check_loss) ? (; r.check_loss, pseudo_r1 = r.PseudoR1, r.share_below) :
        response.classes === nothing ? (; L1 = r.L1_err, L2 = r.L2_err, r.rmse, pseudo_rsq = r.PseudoRsq) :
        (; classes = reverse(response.classes), confusion_matrix = reshape(r.confusion_matrix, 3, 3, :), r.misclassification_error, r.brier_score, r.log_loss)
    densities = haskey(r, :log_density) ? (; r.log_density, pointwise_log_density = reshape(r.pointwise_log_density, data.num_rows, length(points))) : (;)
    # the engine numbers the points from 0
    return merge(found, errors, densities, (; r.oos_error, best = isnan(r.best[1]) ? nothing : Int(r.best[1]) + 1))
end

const LOSSES = (brier = 0, log = 1, misclassification = 2, rmse = 4, log_density = 5)  # BART_LOSS_...; which of them the response allows is checked by the engine

code_of(what, codes::NamedTuple, name::Symbol) =
    haskey(codes, name) ? Int32(codes[name]) : throw(ArgumentError("$what must be one of $(join(repr.(keys(codes)), ", "))"))

# An array for C, NULL for an empty one. The caller must keep it alive.
address(x) = isempty(x) ? C_NULL : pointer(x)

# The folds in C's form: the fold of every row (empty: at random) and their number
function folds_of(folds, num_folds, num_rows::Integer)
    if folds === nothing
        2 <= num_folds <= num_rows || throw(ArgumentError("k_folds must be at least 2 and at most the number of rows"))
        return Int32[], int32(:k_folds, num_folds)
    end
    length(folds) == num_rows || throw(ArgumentError("there must be one fold per row"))
    fold = Int32[int32(:folds_vec, f) for f in folds]
    return fold, maximum(fold; init = Int32(0))
end

"""
    cov_importance_test(X, y; covariates = [], num_permutations = 100, stop_alpha = nothing, target, progress, stop, options...)

Tests whether `covariates`, columns of `X`, help to explain the response: their rows are permuted together, and the model fitted again, `num_permutations` times.
Without any, the test is of all of them, by permuting the response.

With `stop_alpha` (R's of `cov_importance_test()`), the test stops as soon as its p-value must be above `stop_alpha` whatever the other permutations
give (the sequential p-value of Besag and Clifford 1991; [`permutation_stop_after`](@ref) tells after how many permuted models that fit at least as
well), with the numbers that R gives.

Returns `(; fit, permuted_fits, p_value)`: the fit of the model to its training data (the pseudo R^2, or the share of rows misclassified at the
probability 1/2), that of the permuted models (those done), and (b + 1) / (permutations done + 1), where b of them fit at least as well.

With three or more classes in `y` (and no `target`) the fits are the in-sample multiclass Brier scores, as in R, and the options may also be those of
[`default_multiclass_options`](@ref); there is no `stop_alpha` then. The result also has `multiclass = true` and the `columns`, for the plot.

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too. The fits are then the in-sample ranked probability scores, small for a good fit, `covariates` can also be linear ones and the column
of the random intercepts, and the result has `ordinal = true` and the `columns`.

This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does not say how much
it matters: for that, compare the error out of sample (`k_fold_cv`) with and without the column.
"""
function cov_importance_test(X, y; covariates = String[], num_permutations::Integer = 100, stop_alpha = nothing, target = nothing, progress = nothing,
        stop = nothing, options...)
    ordinal, options = ordinal_part(options)
    num_permutations >= 1 || throw(ArgumentError("there must be at least one permutation"))
    columns = covariates isa Union{AbstractString, Symbol} ? [covariates] : covariates
    if ordinal !== nothing
        no_target(target)
        return ordinal_permutation_test(X, y, ordinal, columns, num_permutations, stop_alpha, progress, stop, options)
    end
    if is_multiclass(y, target)
        stop_alpha === nothing || throw(ArgumentError("stop_alpha is not for three or more classes: every permutation is done"))
        return multiclass_permutation_test(X, y, columns, num_permutations, progress, stop, options)
    end
    o = merged(options)
    data, response = problem(X, y, target)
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
    var_selection_by_permute(X, y; num_replicates = 10, num_permutations = 100, num_trees = 20, alpha = 0.05,
                     target, progress, stop, verbose = false, options = (;), more...)

Finds the features that the trees use more often than in models of permuted responses (Bleich et al. 2014). The shares of the splits are averaged over
`num_replicates` models of the data and compared with those of `num_permutations` models of permuted responses, all with `num_trees` trees:
few trees make the features compete. The other options of the models are keywords too; those that share their name with an argument here, as the `alpha`
of the prior of the trees, go into the named tuple `options`. Nothing can be chosen if `1 / (num_permutations + 1) > alpha`;
with `verbose` a warning says so, as in R.

As in R, the models have one chain for a regression and one per thread for a classification, whatever `num_chains` says, at most 250
iterations of burn-in and at least 100 samples; so the result for a classification depends on `num_threads`, also with a seed.
The models always have uniform split probabilities, so a `sparse` among the options is ignored: the sparse prior piles the splits of every model, null
ones included, onto a few features, which raises the cutoffs until hardly anything is selected.

How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
(calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with 250
and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature fell
below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification 40-65%, where
the local rule found 60-90%. The error rates kept to `alpha` in every setting. This is a property of the procedures, not of their
implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which costs
power for weak effects, so the local rule is the one to use when weak effects matter.

Returns `(; features, inclusion, local_names, global_max, global_se, chosen, local_cutoffs, global_max_cutoff, global_se_cutoffs)`: the names of the
features, their average shares, and the names of those chosen by the local rule (the least strict), the global max rule (the strictest) and the
global SE rule; then, for plots, the choices as a matrix with a column per rule, and what a share must exceed to be chosen by each rule.

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too. The selection is among the features of the trees; the linear part and the random intercepts are in every model. As in R the
models then have a chain per thread, so the result depends on `num_threads`.

Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of the splits, push
the others below their own proportions under permuted responses, however much they matter; and every level of a factor is judged
by itself. To ask whether a column matters, use `cov_importance_test`.
"""
function var_selection_by_permute(X, y; num_replicates::Integer = 10, num_permutations::Integer = 100, num_trees::Integer = 20,
        alpha::Real = 0.05, target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, options::NamedTuple = (;), more...)
    ordinal, more = ordinal_part((; options..., more...))
    o = merged(more)
    verbose && warn_permutations(num_permutations, alpha)
    if ordinal !== nothing
        no_target(target)
        features, r = ordinal_select_variables(X, y, ordinal, o, num_replicates, num_permutations, num_trees, alpha, progress, stop)
        of_rule(j) = features[r.chosen[:, j] .!= 0]
        return (; features, r.inclusion, local_names = of_rule(1), global_max = of_rule(2), global_se = of_rule(3), chosen = Int32.(r.chosen), r.local_cutoffs,
            global_max_cutoff = r.global_max_cutoff[1], r.global_se_cutoffs)
    end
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
                int32(:num_trees, num_trees), alpha, threads, progress, user, inclusion, chosen,
                local_cutoffs, global_max_cutoff, global_se_cutoffs)
        end
    end
    rule(j) = features[chosen[:, j] .!= 0]
    return (; features, inclusion, local_names = rule(1), global_max = rule(2), global_se = rule(3), chosen,
        local_cutoffs, global_max_cutoff = global_max_cutoff[], global_se_cutoffs)
end

# R's warning when no variable can be selected with so few permutations
warn_permutations(num_permutations, alpha) = show_warning(engine_text((buffer, size) -> ccall(sym(:bart_permutations_warning), Int32,
    (Int32, Float64, Ptr{UInt8}, Ref{Csize_t}), int32(:num_permutations, num_permutations), alpha, buffer, size)))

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
    investigate_var_importance(X, y; num_replicates = 5, num_trees = 20, type = :splits, target, progress, stop, options...)

The share of every feature among the splits (`type = :trees`: among the trees that use it) in `num_replicates` models of the data, as R's
`investigate_var_importance()`: of 20 trees unless `num_trees` is given, as few trees make the features compete for the splits. Returns `(; features, shares, mean, sd)`; `shares` has a row per model and a column per feature.

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too. Linear covariates and the column of the random intercepts are no features.

The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion per level (add them
up for the column), and strong features take splits from the others. To ask whether a column matters, use `cov_importance_test`.
"""
function investigate_var_importance(X, y; num_replicates::Integer = 5, num_trees::Integer = 20, type::Symbol = :splits, target = nothing, progress = nothing,
        stop = nothing, options...)
    ordinal, options = ordinal_part(options)
    count_trees = count_trees_of(type)
    o = merged((; options..., num_trees))
    num_replicates >= 1 || throw(ArgumentError("there must be at least one replicate"))
    features, shares = String[], zeros(0, 0)
    if ordinal !== nothing
        no_target(target)
        features, r = ordinal_replicate_inclusion(X, y, ordinal, o, num_replicates, count_trees, progress, stop)
        shares = r.inclusion
    else
        data, response = problem(X, y, target)
        with_problem(data, response, o) do table, y, c, threads
            features = names_of_features(table, c)
            shares = Matrix{Float64}(undef, num_replicates, length(features))
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_replicate_inclusion), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}),
                    table, y, c, int32(:num_replicates, num_replicates), count_trees, threads, progress, user, shares)
            end
        end
    end
    mean = engine_mean(shares; dims = 1)   # as R's investigate_var_importance(): the engine's column means
    sd = [sqrt(sum(abs2, shares[:, j] .- mean[j]) / (num_replicates - 1)) for j in eachindex(mean)]
    return (; features, shares, mean, sd)
end

"""
    interaction_investigator(X, y; num_replicates = 5, num_trees = 20, target, progress, stop, options...)

How often pairs of features interact, over `num_replicates` models of the data, of 20 trees unless `num_trees` is given, as R's `interaction_investigator()`. Returns
`(; features, num_replicates, mean, sd)`: matrices of which only elements (i, j) with i <= j are counted; the others are NaN.

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too.
"""
function interaction_investigator(X, y; num_replicates::Integer = 5, num_trees::Integer = 20, target = nothing, progress = nothing, stop = nothing, options...)
    ordinal, options = ordinal_part(options)
    o = merged((; options..., num_trees))
    num_replicates >= 1 || throw(ArgumentError("there must be at least one replicate"))
    if ordinal !== nothing
        no_target(target)
        features, r = ordinal_replicate_interactions(X, y, ordinal, o, num_replicates, progress, stop)
        return (; features, num_replicates = Int(num_replicates), r.mean, r.sd)
    end
    data, response = problem(X, y, target)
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
    rmse_by_num_trees(X, y; num_trees = [5, 10, 20, 30, 40, 50, 100, 150, 200], num_replicates = 4, in_sample = false, holdout_share = 0.3, progress, stop, options...)

The RMSE of models with each of `num_trees` trees (regression), as R's `rmse_by_num_trees()`, with its defaults: on the share
`holdout_share` of the rows, held out at random, or with `in_sample = true` on the training data. Returns `(; tree_counts, in_sample, rmse)`; `rmse` has a row per replicate and a column per number of trees.
"""
function rmse_by_num_trees(X, y; num_trees = [5, 10, 20, 30, 40, 50, 100, 150, 200], num_replicates::Integer = 4, in_sample::Bool = false,
        holdout_share::Real = 0.3, progress = nothing, stop = nothing, options...)
    o = merged(options)
    data, response = problem(X, y, nothing)
    sizes = Int32[int32(:num_trees, t) for t in num_trees]
    num_replicates >= 1 && !isempty(sizes) || throw(ArgumentError("there must be a number of trees and a replicate"))
    rmse = Matrix{Float64}(undef, num_replicates, length(sizes))
    with_problem(data, response, o) do table, y, c, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_rmse_by_num_trees), Int32,
                (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{Int32}, Int32, Int32, Int32, Float64, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}),
                table, y, c, sizes, length(sizes), int32(:num_replicates, num_replicates), in_sample, holdout_share, threads, progress, user, rmse)
        end
    end
    return (; tree_counts = Int.(sizes), in_sample, rmse)
end
