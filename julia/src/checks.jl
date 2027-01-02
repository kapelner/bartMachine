# The assumptions about the noise (R's check_assumption_homoskedasticity(), check_assumption_independence() and check_assumption_error_normality()), and what R's
# summary(), tidy(), glance(), augment() and bart_machine_build_info() return

const HOMOSKEDASTICITY_TESTS = (breusch_pagan = 0, white = 1, bart = 2)
const INDEPENDENCE_TESTS = (ljung_box = 3, durbin_watson = 4, bart_order = 5, groups = 6, bart_groups = 7, morans_i = 8, bart_coordinates = 9)

# The numbers of the tests; none: all of them
function test_codes(known, tests)
    tests === nothing && return Int32[]
    tests isa Union{Symbol, AbstractString} && (tests = [tests])
    isempty(tests) && throw(ArgumentError("tests is empty"))
    return Int32[code_of(:tests, known, Symbol(test)) for test in tests]
end

# The table of a check, a row per test, with the residuals that were tested
function check_of(r::NamedTuple; structures::Bool = false)
    codes = Int32.(r.test)
    of(name) = String[unsafe_string(ccall(sym(name), Cstring, (Int32,), code)) for code in codes]
    table = (; test = of(:bart_assumption_test_name))
    structures && (table = merge(table, (; structure = of(:bart_assumption_test_structure))))
    table = merge(table, (; r.statistic))
    haskey(r, :df) && (table = merge(table, (; r.df)))
    table = merge(table, (; r.p_value, n = Int.(r.n)))
    return haskey(r, :fitted) ? (; table, r.residuals, r.fitted) : (; table, r.residuals)
end

# The check with its figure, shown where pictures can be (notebooks, VS Code, Pluto); nothing: no plot
function with_figure(check::NamedTuple, figure)
    figure !== nothing && displayable("image/png") && display(figure)
    return merge(check, (; figure))
end

"""
    check_assumption_homoskedasticity(model, X; tests = nothing, residuals = :in_sample, k_folds = 5, num_permutations = 50, num_trees = 20, seed = nothing,
                                      hetero_plot = :yhats, plot = true, progress = nothing, stop = nothing)

R's `check_assumption_homoskedasticity()`: tests of whether the noise of a regression has the same variance everywhere, as the model assumes. Small p-values say
that it has not; [`bart_machine_extended`](@ref) with `heteroskedastic = true` then models the variance. `X` is the training data, and the model one that was fitted, not
read from a file.

- `tests`: of `:breusch_pagan` (the squared residuals on the predictors, by least squares), `:white` (on the fitted values and their squares) and `:bart` (a BART
  model of them, compared with those of `num_permutations` permutations, of `num_trees` trees); `nothing`: all.
- `residuals`: `:in_sample`, or `:out_of_fold` for those of models of `k_folds` folds, which reject too often.
- `seed`: of the folds and of the test `:bart`.
- `hetero_plot`: the plot is of the residuals that were tested against the fitted values (`:yhats`; out of fold if the residuals are) or against the response (`:ys`).
- `plot`: whether to make that plot. It is shown in a notebook, VS Code or Pluto, and the result has it as `figure`, a [`Figure`](@ref) (`nothing` without).

Returns `(; table, residuals, fitted, figure)`: `table` is a table of Tables.jl with a row per test and the columns `test`, `statistic`, `df` (`NaN`: none), `p_value` and
`n` (the rows used).
"""
function check_assumption_homoskedasticity(model::BartModel, X; tests = nothing, residuals::Symbol = :in_sample, k_folds::Integer = 5, num_permutations::Integer = 50,
        num_trees::Integer = 20, seed = nothing, hetero_plot::Symbol = :yhats, plot::Bool = true, progress = nothing, stop = nothing)
    hetero_plot in (:yhats, :ys) || throw(ArgumentError("hetero_plot must be :yhats or :ys"))
    codes = test_codes(HOMOSKEDASTICITY_TESTS, tests)
    residuals in (:in_sample, :out_of_fold) || throw(ArgumentError("residuals must be :in_sample or :out_of_fold"))
    residuals === :in_sample || k_folds >= 2 || throw(ArgumentError("k_folds must be at least 2"))
    given = seed === nothing ? Int32[] : [int32(:seed, seed)]
    out = Ref{Ptr{Cvoid}}(C_NULL)
    with_table(Data(X, model)) do table
        GC.@preserve model codes given engine(; progress, stop) do progress, user
            ccall(sym(:bart_check_homoskedasticity), Int32,
                (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Int32}, Int32, Int32, Int32, Int32, Ptr{Int32}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                handle(model), table, address(codes), length(codes), residuals === :in_sample ? 0 : int32(:k_folds, k_folds),
                int32(:num_permutations, num_permutations), int32(:num_trees, num_trees), address(given), int32(:num_threads, model.num_threads), progress, user, out)
        end
    end
    check = check_of(take_results(out[]))
    plot || return with_figure(check, nothing)
    # the residuals that were tested, as in R: out of fold, also the fitted values are
    x = hetero_plot === :ys ? check.fitted .+ check.residuals : check.fitted
    return with_figure(check, plot_check_assumption_homoskedasticity(x, check.residuals; against = hetero_plot === :ys ? :response : :fitted))
end

"""
    check_assumption_independence(model; order = nothing, groups = nothing, coordinates = nothing, tests = nothing, max_lag = nothing, k_neighbors = 8,
                       num_permutations = 199, bart_permutations = 39, num_trees = 20, seed = nothing, progress = nothing, stop = nothing)

R's `check_assumption_independence()`: tests of whether the noise of the rows of a regression is independent, along the structures that are given (at least one).
Small p-values say that it is not. The model must have been fitted, not read from a file.

- `order`: a number per row of the training data, by which they are sorted, such as the time: `:ljung_box` (up to `max_lag`; `nothing`: the smaller of 10 and a
  fifth of the number of rows), `:durbin_watson`, `:bart_order`.
- `groups`: the group of each row, such as the person or the site: `:groups` (the intraclass correlation), `:bart_groups`.
- `coordinates`: a matrix rows × dimensions, such as the place: `:morans_i` (of the `k_neighbors` nearest rows), `:bart_coordinates`.
- `tests`: some of these; `nothing`: every one that the structures allow.
- `num_permutations`: of the Durbin-Watson, the group and Moran's I tests; `bart_permutations`: the permuted fits of each of the others with `bart`, whose models
  have `num_trees` trees.

Returns `(; table, residuals)`: the columns of the table are `test`, `structure`, `statistic`, `df` (`NaN`: none), `p_value` and `n`.
"""
function check_assumption_independence(model::BartModel; order = nothing, groups = nothing, coordinates = nothing, tests = nothing, max_lag = nothing,
        k_neighbors::Integer = 8, num_permutations::Integer = 199, bart_permutations::Integer = 39, num_trees::Integer = 20, seed = nothing,
        progress = nothing, stop = nothing)
    codes = test_codes(INDEPENDENCE_TESTS, tests)
    max_lag === nothing || max_lag >= 1 || throw(ArgumentError("max_lag must be at least 1"))
    n = num_rows(model)
    for (name, given) in (("order", order), ("groups", groups), ("coordinates", coordinates))
        given === nothing && continue
        any(ismissing, given) && throw(ArgumentError("$name must not have missing values"))
        n == 0 || size(given, 1) == n || throw(ArgumentError("$name must have a value for each of the $n training rows; it has $(size(given, 1))"))
    end
    by = order === nothing ? nothing : Vector{Float64}(order)
    group = groups === nothing ? nothing : group_codes(groups)
    at = coordinates === nothing ? nothing : Matrix{Float64}(reshape(collect(coordinates), size(coordinates, 1), :))
    given = seed === nothing ? Int32[] : [int32(:seed, seed)]
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model by group at codes given engine(; progress, stop) do progress, user
        ccall(sym(:bart_check_independence), Int32,
            (Ptr{Cvoid}, Ptr{Float64}, Ptr{Int32}, Ptr{Float64}, Int32, Ptr{Int32}, Int32, Int32, Int32, Int32, Int32, Int32, Ptr{Int32}, Int32, Ptr{Cvoid},
                Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            handle(model), by === nothing ? C_NULL : pointer(by), group === nothing ? C_NULL : pointer(group), at === nothing ? C_NULL : pointer(at),
            at === nothing ? 0 : size(at, 2), address(codes), length(codes), max_lag === nothing ? 0 : int32(:max_lag, max_lag), int32(:k_neighbors, k_neighbors),
            int32(:num_permutations, num_permutations), int32(:bart_permutations, bart_permutations), int32(:num_trees, num_trees), address(given),
            int32(:num_threads, model.num_threads), progress, user, out)
    end
    return check_of(take_results(out[]); structures = true)
end

# A number from 0 per row, in the order of the sorted labels: numbers by value, others as texts by their bytes
function group_codes(groups)
    labels = eltype(groups) <: Real ? collect(groups) : string.(groups)
    code = Dict(label => Int32(i - 1) for (i, label) in enumerate(eltype(labels) <: Real ? sort(unique(labels)) : by_bytes(unique(labels))))
    return Int32[code[label] for label in labels]
end

"""
    check_assumption_error_normality(model; plot = true)

The tests of R's `check_assumption_error_normality()`, of the in-sample residuals of a regression that was fitted, not read from a file: Shapiro and Wilk's of normal
noise (`shapiro_wilk`) and the t-test of a mean of zero (`t_test_mean_zero`). Returns `(; table, residuals, figure)`, as
[`check_assumption_homoskedasticity`](@ref), without `df`; the `figure` is their normal QQ plot ([`plot_check_assumption_error_normality`](@ref)), or `nothing` with `plot = false`.
"""
function check_assumption_error_normality(model::BartModel; plot::Bool = true)
    check = normality_results(model)
    return with_figure(check, plot ? plot_check_assumption_error_normality(check.residuals) : nothing)
end
normality_results(model::BartModel) =
    check_of(results((m, _, out) -> ccall(sym(:bart_check_error_normality), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model))

check_assumption_error_normality(model::BartExtendedModel; plot::Bool = true) = check_assumption_error_normality(tree_model(model); plot)

# ---- the list of R's summary(), and the generics of broom

const SUMMARY_COUNTS = (:n, :p, :num_trees, :num_burn_in, :num_samples, :num_chains, :num_cores, :thin, :held_out_n, :unreliable_means)

# The results of the engine as single values: counts as integers, NaN (R's NA) stays
function summary_of(r::NamedTuple, first::NamedTuple)
    single(name, v) = length(v) != 1 ? v : name === :use_missing_data ? v[1] != 0 : name in SUMMARY_COUNTS && !isnan(v[1]) ? Int(v[1]) : v[1]
    return merge((; version = engine_version()), first, NamedTuple{keys(r)}(map(single, keys(r), values(r))))
end

# The held-out errors of R's summary() with new_data and new_y, as the engine's results (a pointer), or nothing without test data.
# `f(m, table, codes, num_threads, out)` makes them; `codes_of(new_y)` are the responses as the engine takes them
function held_out(f, codes_of, model, new_data, new_y)
    new_data === nothing && new_y === nothing && return nothing
    (new_data === nothing || new_y === nothing) && throw(ArgumentError("The held-out error needs both new_data and new_y."))
    any(ismissing, new_y) && throw(ArgumentError("new_y has missing values: drop those rows of new_data and new_y."))
    data, codes, out = Data(new_data), codes_of(new_y), Ref{Ptr{Cvoid}}(C_NULL)
    length(codes) == data.num_rows || throw(ArgumentError("new_y needs one value for every row of new_data."))
    GC.@preserve model codes with_table(data) do table
        m = handle(model)
        engine((_, _) -> f(m, table, codes, int32(:num_threads, model.num_threads), out))
    end
    return out[]
end
# 1 for the target, the second of (other, target)
function target_codes(new_y, classes)
    classes === nothing && throw(ArgumentError("the classes of a model from a file have no names: give them with set_classes!()"))
    known_classes(new_y, classes)
    return Float64[string(v) == string(classes[2]) for v in new_y]
end
function known_classes(new_y, classes)
    unknown = setdiff(string.(unique(new_y)), string.(classes))
    isempty(unknown) || throw(ArgumentError("new_y has levels the model was not trained on: $(join(unknown, ", "))"))
end
class_numbers(new_y, classes, T) = (known_classes(new_y, classes); T[findfirst(==(string(v)), string.(classes)) - 1 for v in new_y])

held_out(model::BartModel, new_data, new_y, prob_rule_class) =
    held_out(y -> is_classification(model) ? target_codes(y, class_names(model)) : Float64.(y), model, new_data, new_y) do m, table, y, threads, out
        ccall(sym(:bart_held_out_errors), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Cdouble, Int32, Ref{Ptr{Cvoid}}), m, table, y, prob_rule_class, threads, out)
    end
function held_out(model::BartExtendedModel, new_data, new_y)
    errors = held_out(y -> kind(model) === :ordinal ? class_numbers(y, class_names(model), Float64) : is_classification(model) ? target_codes(y, class_names(model)) : Float64.(y),
        model, new_data, new_y) do m, table, y, threads, out
        ccall(sym(:bart_extended_held_out_errors), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Int32, Ref{Ptr{Cvoid}}), m, table, y, threads, out)
    end
    errors === nothing && return nothing
    i = ccall(sym(:bart_results_index), Int32, (Ptr{Cvoid}, Cstring), errors, "unreliable_means")
    i < 0 || warn_unreliable_means(one_result(errors, i), length(new_y))   # the RMSE is that of these means
    return errors
end
held_out(model::BartMulticlassModel, new_data, new_y) =
    held_out(y -> class_numbers(y, class_names(model), Int32), model, new_data, new_y) do m, table, y, threads, out
        ccall(sym(:bart_multiclass_held_out_errors), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Int32}, Int32, Ref{Ptr{Cvoid}}), m, table, y, threads, out)
    end

# The text of a summary with these errors, and the list of it with them; both free them
function with_held_out(text::String, errors)
    errors === nothing && return text
    try
        size = Ref{Csize_t}(0)
        call(buffer) = engine((_, _) -> ccall(sym(:bart_summary_with_held_out), Int32, (Cstring, Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), text, errors, buffer, size))
        call(C_NULL)
        out = Vector{UInt8}(undef, size[])
        call(out)
        return String(out[1:end-1])
    finally
        ccall(sym(:bart_results_free), Cvoid, (Ptr{Cvoid},), errors)
    end
end
with_held_out(list::NamedTuple, errors) = errors === nothing ? list : merge(list, take_results(errors))

"""
    summary_values(model; prob_rule_class = 0.5, new_data = nothing, new_y = nothing)

The numbers of [`summary`](@ref), unrounded, as a `NamedTuple`, for every kind of model. For the plain one they have the names of the list that R's `summary()` returns: `version`, `pred_type`, `rhat_of` (what
`rhat` is of: `Symbol("f(x)")`, the largest split R-hat of f(x) at 50 training rows; `NaN` for a model read from a file), `n`, `p` (the features), `num_trees`, `num_burn_in`, `num_samples`, `num_chains`, `num_cores`, `thin`, `time_to_build`
(seconds), `use_missing_data`, `rhat`, `sampling_error` (that of the mean prediction, as a share of the variance of the response; `NaN` with one chain, a censored response or a model read from a file) and, if it was sampled, `k` (mean and 95% interval); for a regression `sig_sq_est`, `sigsq_mean`
(of a heteroskedastic model `NaN`, and then `noise_sd_min`, `noise_sd_median`, `noise_sd_max`: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), `L1_err`, `L2_err`, `rmse`,
`PseudoRsq`, `normality_p_val`, `zero_mean_p_val` (of a quantile model instead of these from `L1_err` on `quantile`, `prior_k`, `check_loss`, `PseudoR1` and `share_below`); for a classification `confusion_matrix` (3 × 3: the actual classes in rows, the target first, the shares of
errors in the margins; `prob_rule_class` is its cut-off) and `misclassification_error`. What a model read from a file does not know is `NaN` or not there, as in R.

A [`BartExtendedModel`](@ref) has the same; an ordinal one has neither `rhat` nor `sampling_error`. A `BartMulticlassModel` has `multiclass_method`, `classes`, `n`, `num_trees`, `num_burn_in`,
`num_samples`, `time_to_build` and `confusion_matrix`.

With `new_data`, rows that the model was not fitted to (this is not checked), and `new_y`, their responses, there are also `held_out_n` and, for a regression, `held_out_rmse` and
`held_out_coverage` (of the 95% prediction intervals; both on the scale of y also for a model of log(y)), else `held_out_misclassification_error` and `held_out_brier_score`.
A model of log(y) has `unreliable_means` too: at how many rows a few extreme draws rule the mean, and with it the RMSE. If there are any, a warning says so, always, as in R.
"""
function summary_values(model::BartModel; prob_rule_class::Real = 0.5, new_data = nothing, new_y = nothing)
    errors = held_out(model, new_data, new_y, prob_rule_class)
    r = results((m, _, out) -> ccall(sym(:bart_summary_values), Int32, (Ptr{Cvoid}, Cdouble, Ref{Ptr{Cvoid}}), m, prob_rule_class, out), model)
    return summary_of(with_held_out(r, errors), (pred_type = is_classification(model) ? :classification : :regression, rhat_of = Symbol("f(x)")))
end
function summary_values(model::BartExtendedModel; new_data = nothing, new_y = nothing)
    errors = held_out(model, new_data, new_y)
    r = results((m, _, out) -> ccall(sym(:bart_extended_summary_values), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model)
    return summary_of(with_held_out(r, errors), kind(model) === :ordinal ? (; pred_type = :ordinal) :
        (pred_type = is_classification(model) ? :classification : :regression, rhat_of = Symbol("f(x)")))
end
function summary_values(model::BartMulticlassModel; new_data = nothing, new_y = nothing)
    errors = held_out(model, new_data, new_y)
    r = results((m, _, out) -> ccall(sym(:bart_multiclass_summary_values), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model)
    return summary_of(with_held_out(r, errors), (pred_type = :multiclass, multiclass_method = multiclass_method(model), classes = class_names(model)))
end

"""
    tidy(model; type = :splits)
    tidy(model::BartWrapperModel; conf_level)
    tidy(model::BartBcfModel; conf_level)

R's `tidy()`, as a table of Tables.jl. Of a [`BartModel`](@ref) or a [`BartExtendedModel`](@ref), a row per feature, the most used first: `term`,
`inclusion_proportion` and `count`, of the splits or, with `type = :trees`, of the trees that use it. Of a model of [`bart_machine_causal`](@ref) or [`bart_machine_bcf`](@ref), a row per average effect
(ATE, ATT, ATC): `term`, `estimate`, `std_error`, `conf_low`, `conf_high` and `n`, at any `conf_level` (by default that of the model).
"""
function tidy(model::BartModel; type::Symbol = :splits)
    names, shares = feature_names(model), Float64.(last.(get_var_props_over_chain(model; type)))
    counts = vec(sum(get_var_counts_over_chain(model; type); dims = 1))
    order = sortperm(shares; rev = true, alg = MergeSort)  # stable: ties in the order of the features
    return (; term = names[order], inclusion_proportion = shares[order], count = Int.(counts[order]))
end
tidy(model::BartExtendedModel; type::Symbol = :splits) = tidy(tree_model(model); type)
function tidy(model::BartWrapperModel; conf_level = nothing)
    kind(model) === :causal || throw(ArgumentError("tidy is for the models of bart_machine and bart_machine_causal; this is a $(kind(model)) model"))
    s = summary_values(model)
    return tidy_effects(s, something(conf_level, s.conf_level[1]))
end
function tidy(model::BartBcfModel; conf_level = nothing)
    s = summary_values(model)
    haskey(s, :estimates) || throw(ArgumentError("a model read from a file has only the draws of the average effect: summary_values(model).ate_draws"))
    conf_level === nothing || return tidy_effects(s, conf_level)
    e = s.estimates  # with the conf_level of the fit
    return (; term = ["ATE", "ATT", "ATC"], estimate = e[:, 1], std_error = e[:, 2], conf_low = e[:, 3], conf_high = e[:, 4], n = Int.(vec(s.num_averaged)))
end
function tidy_effects(s::NamedTuple, conf_level::Real)
    ate = haskey(s, :averaged_ate_draws) ? s.averaged_ate_draws : s.ate_draws  # of a causal forest ate_draws has the units left out as flagged too
    draws = permutedims(hcat(vec(ate), vec(s.att_draws), vec(s.atc_draws)))
    out = Matrix{Float64}(undef, 3, 4)
    engine((_, _) -> ccall(sym(:bart_summarize_draws), Int32, (Ptr{Float64}, Int32, Int32, Cdouble, Ptr{Float64}),
        draws, 3, size(draws, 2), conf_level, out))
    return (; term = ["ATE", "ATT", "ATC"], estimate = out[:, 1], std_error = out[:, 2], conf_low = out[:, 3], conf_high = out[:, 4], n = Int.(vec(s.num_averaged)))
end

"""
    glance(model)

R's `glance()` of a [`BartModel`](@ref) or a [`BartExtendedModel`](@ref), one row as a `NamedTuple`: `pred_type`, `nobs`, `num_predictors`, `num_trees`, `num_samples`,
`num_chains`, `rhat` and, for a regression, `sigma`, `rmse` and `r_squared`, else `misclassification_error`; of a quantile model these three are `NaN`, and `quantile`, `check_loss` and `pseudo_r1` follow; of a heteroskedastic model `sigma` is `NaN`, and
`noise_sd_min`, `noise_sd_median` and `noise_sd_max` (the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows) follow. `NaN`: not known, such as of a model read from a file.
"""
function glance(model::Union{BartModel, BartExtendedModel})
    s = summary_values(model)
    out = (; s.pred_type, nobs = s.n, num_predictors = s.p, s.num_trees, s.num_samples, s.num_chains, rhat = get(s, :rhat, NaN))
    s.pred_type === :regression || return merge(out, (; misclassification_error = get(s, :misclassification_error, NaN)))
    haskey(s, :quantile) && return merge(out, (; sigma = NaN, rmse = NaN, r_squared = NaN, s.quantile, check_loss = get(s, :check_loss, NaN), pseudo_r1 = get(s, :PseudoR1, NaN)))
    out = merge(out, (; sigma = sqrt(get(s, :sigsq_mean, NaN)), rmse = get(s, :rmse, NaN), r_squared = get(s, :PseudoRsq, NaN)))
    return haskey(s, :noise_sd_min) ? merge(out, (; s.noise_sd_min, s.noise_sd_median, s.noise_sd_max)) : out
end

"""
    augment(model, X, treatment)

R's `augment()` of a model of [`bart_machine_causal`](@ref) or [`bart_machine_bcf`](@ref): the covariates and the treatment that it was fitted to, which it does not keep, with its results at each row, as a
table of Tables.jl: the columns of `X`, then `treatment`, `fitted` (the mean of the unit's own arm), `mu_0`, `mu_1`, `cate`, `cate_sd`, `cate_lower`, `cate_upper` and
`flagged` (no overlap). R writes these names with a dot before them; a column of `X` must not have one of them. A model read from a file has no results at its
training data: use [`predict`](@ref) or [`bcf_effects`](@ref).
"""
function augment(model::Union{BartWrapperModel, BartBcfModel}, X, treatment::AbstractVector)
    kind(model) in (:causal, :bcf) || throw(ArgumentError("augment is for the models of bart_machine_causal and bart_machine_bcf; this is a $(kind(model)) model"))
    r = fit_results(model)
    haskey(r, :cate_mean) || throw(ArgumentError("a model read from a file has no results at the training data: use predict or bcf_effects"))
    n = length(r.cate_mean)
    z = Float64.(treatment)
    length(z) == n || throw(ArgumentError("treatment has $(length(z)) rows and the model was fitted to $n"))
    columns = X isa AbstractMatrix ? NamedTuple{Tuple(Symbol.("x", axes(X, 2)))}(Tuple(eachcol(X))) : Tables.columntable(X)
    all(c -> length(c) == n, values(columns)) || throw(ArgumentError("the model was fitted to $n rows, and X has others"))
    added = (; treatment = z, fitted = ifelse.(z .== 1, vec(r.mu_1), vec(r.mu_0)), mu_0 = vec(r.mu_0), mu_1 = vec(r.mu_1), cate = vec(r.cate_mean), cate_sd = vec(r.cate_sd),
        cate_lower = vec(r.cate_lower), cate_upper = vec(r.cate_upper), flagged = vec(r.flagged) .!= 0)
    for name in keys(added)
        haskey(columns, name) && throw(ArgumentError("the data have a column $name, which augment adds"))
    end
    return merge(columns, added)
end

"""
    bart_machine_build_info()

How the engine was compiled (R's `bart_machine_build_info()`), as a `NamedTuple`: `version`, `compiler`, `openmp`, `kernels` (the vectorized version of the inner loops
in use on this processor) and `fast_math`. Results do not depend on any of them.
"""
function bart_machine_build_info()
    pairs = split.(split(rstrip(engine_text((buffer, size) -> ccall(sym(:bart_build_info), Int32, (Ptr{UInt8}, Ref{Csize_t}), buffer, size)), '\n'), '\n'), '='; limit = 2)
    value(v) = v == "true" ? true : v == "false" ? false : String(v)
    return NamedTuple{Tuple(Symbol(name) for (name, _) in pairs)}(Tuple(value(v) for (_, v) in pairs))
end

"""
    set_bart_machine_gpu(gpu = "auto")

Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's `set_bart_machine_gpu()`): `"auto"` for the
best one there is, `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, or `"off"`, with which a process starts. It needs the GPU library, whose path is the environment variable
`BARTMACHINE_GPU_LIBRARY`. The CPU does the work whenever a GPU cannot: [`bart_machine_gpu_status`](@ref) says why.
"""
function set_bart_machine_gpu(gpu::AbstractString = "auto")
    engine((_, _) -> ccall(sym(:bart_set_gpu), Int32, (Cstring,), gpu))
    return nothing
end

"""
    bart_machine_gpu_status()

The GPU that predicted last, or `CPU` and why; before the first prediction, what would be used (R's `bart_machine_gpu_status()`).
"""
bart_machine_gpu_status() = engine_text((buffer, size) -> ccall(sym(:bart_gpu_status), Int32, (Ptr{UInt8}, Ref{Csize_t}), buffer, size))

"""
    bart_machine_gpu_devices()

The GPUs that are found, best first (R's `bart_machine_gpu_devices()`), a `NamedTuple` each: `name`, `vendor`, `backend`, `precision` (`"double"` or `"single"`), `integrated`
(part of the processor, which `"auto"` leaves out) and `memory` in bytes. Empty without the GPU library.
"""
function bart_machine_gpu_devices()
    text = engine_text((buffer, size) -> ccall(sym(:bart_gpu_devices), Int32, (Ptr{UInt8}, Ref{Csize_t}), buffer, size))
    return map(split(text, '\n'; keepempty = false)) do line
        name, vendor, backend, precision, integrated, memory = String.(split(line, '\t'))
        (; name, vendor, backend, precision, integrated = integrated == "true", memory = parse(Int, memory))
    end
end
