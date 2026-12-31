# The search for hyperparameters and the selection of variables by cross-validation: R's bartMachineCV() and var_selection_by_permute_cv()

# bart_cv_options of bart.h. The test compares its size with the library's.
struct CCvOptions
    size::Csize_t
    num_trees_cvs::Ptr{Int32}
    num_num_trees_cvs::Int32
    k_cvs::Ptr{Cdouble}
    num_k_cvs::Int32
    nu_cvs::Ptr{Cdouble}
    q_cvs::Ptr{Cdouble}
    num_nu_q_cvs::Int32
    alpha_cvs::Ptr{Cdouble}
    num_alpha_cvs::Int32
    num_cuts_cvs::Ptr{Int32}
    num_num_cuts_cvs::Int32
    folds::Ptr{Int32}
    num_folds::Int32
    search::Int32
    search_budget::Int32
    loss::Int32
    prob_rule::Cdouble
    cv_chain_share::Cdouble
    share_models::Int32
    sample_k_cvs::Ptr{Int32}
    num_sample_k_cvs::Int32
    sparse_cvs::Ptr{Int32}
    num_sparse_cvs::Int32
    heteroskedastic_cvs::Ptr{Int32}
    num_heteroskedastic_cvs::Int32
end

function c_cv_defaults()
    o = Ref{CCvOptions}()
    ccall(sym(:bart_cv_options_default), Cvoid, (Ref{CCvOptions}, Csize_t), o, sizeof(CCvOptions))
    return o[]
end

const SEARCHES = (grid = 0, random = 1, halving = 2, bayesopt = 3)  # BART_SEARCH_...

"Calls `f(cv_options)` with the options of C. What is `nothing` has the engine's default."
function with_cv_options(f, num_rows; num_trees_cvs, k_cvs, nu_q_cvs, alpha_cvs, num_cuts_cvs, sample_k_cvs, sparse_cvs, heteroskedastic_cvs, k_folds, folds_vec, loss_function, prob_rule_class,
        search, search_budget, cv_chain_share, share_models, losses = LOSSES)
    d = c_cv_defaults()
    list(name, values) = values === nothing ? () : isempty(values) ? throw(ArgumentError("$name is empty")) : values
    trees = Int32[int32(:num_trees_cvs, t) for t in list(:num_trees_cvs, num_trees_cvs)]
    k, alpha = Float64[v for v in list(:k_cvs, k_cvs)], Float64[v for v in list(:alpha_cvs, alpha_cvs)]
    pairs = list(:nu_q_cvs, nu_q_cvs)
    all(p -> length(p) == 2, pairs) || throw(ArgumentError("nu_q_cvs must be pairs of nu and q, such as [(3, 0.9), (10, 0.75)]"))
    nu, q = Float64[first(p) for p in pairs], Float64[last(p) for p in pairs]
    cuts = Int32[c === nothing ? Int32(0) : int32(:num_cuts_cvs, c) for c in list(:num_cuts_cvs, num_cuts_cvs)]
    drawn, sparse = Int32[Bool(v) for v in list(:sample_k_cvs, sample_k_cvs)], Int32[Bool(v) for v in list(:sparse_cvs, sparse_cvs)]
    heteroskedastic = Int32[Bool(v) for v in list(:heteroskedastic_cvs, heteroskedastic_cvs)]
    fold, count = folds_of(folds_vec, something(k_folds, d.num_folds), num_rows)
    GC.@preserve trees k alpha nu q cuts drawn sparse heteroskedastic fold begin
        f(Ref(CCvOptions(
            d.size, address(trees), length(trees), address(k), length(k), address(nu), address(q), length(nu), address(alpha), length(alpha),
            address(cuts), length(cuts), address(fold), count, code_of(:search, SEARCHES, search),
            search_budget === nothing ? d.search_budget : int32(:search_budget, search_budget), code_of(:loss_function, losses, something(loss_function, :brier)),
            something(prob_rule_class, d.prob_rule), something(cv_chain_share, d.cv_chain_share), something(share_models, d.share_models != 0),
            address(drawn), length(drawn), address(sparse), length(sparse), address(heteroskedastic), length(heteroskedastic),
        )))
    end
end

"""
    bart_machine_cv(X, y; num_trees_cvs, k_cvs, nu_q_cvs, alpha_cvs, num_cuts_cvs, sample_k_cvs, sparse_cvs, heteroskedastic_cvs, k_folds, folds_vec, loss_function, prob_rule_class, search = :grid,
           search_budget, cv_chain_share, share_models, heteroskedastic, num_variance_trees, variance_prior_sd, target, progress, stop, verbose = false, print_tree_illustrations = false, wait = true, options...)

R's `bartMachineCV()`: tries settings by cross-validation and builds the model of all rows with the best one. What is not given has R's default.

| | |
|---|---|
| `num_trees_cvs` | the numbers of trees to try: `[50, 200]` |
| `k_cvs` | the values of `k`: `[2, 3, 5]` for regression, `[0.5, 1, 2]` for classification and ordinal responses, `[1, 2, 3.5]` for `:logit`, or only 2 if `k` is sampled or the link is `:cloglog`, which has no `k` |
| `nu_q_cvs` | pairs of `nu` and `q` (regression): `[(3, 0.9), (3, 0.99), (10, 0.75)]` |
| `alpha_cvs`, `num_cuts_cvs` | the values of `alpha` and `num_cuts` (0 or `nothing`: splits at the values of the data): those of the options |
| `sample_k_cvs` | `[false, true]` compares a `k` that is drawn with the trees with the fixed values of `k`, one more setting for each combination of the others (`sample_k` is that of the options). Not for multiclass models; nor is the next |
| `sparse_cvs` | `[true, false]` compares models with and without the sparse prior, twice the grid (`sparse` is that of the options) |
| `heteroskedastic_cvs` | `[false, true]` compares regressions with a constant variance of the noise with heteroskedastic ones, by `:log_density` unless `loss_function` says otherwise. `nu` and `q` have no effect on the latter, so only the first pair of `nu_q_cvs` is tried with them |
| `heteroskedastic`, `num_variance_trees`, `variance_prior_sd` | `true` for a regression whose models are all heteroskedastic (then without `heteroskedastic_cvs`), the trees of the forest of the noise (50) and its prior (1.5), as in [`bart_machine_extended`](@ref) |
| `k_folds`, `folds_vec` | the number of random folds (5), or the fold of every row, 1, 2, ... |
| `loss_function`, `prob_rule_class` | what is minimized for classification: `:brier` (the default), `:log` or `:misclassification` (with the cut-off `prob_rule_class`); for an ordinal response also `:rps`, the ranked probability score, its default. For regression `:rmse` (the default) or `:log_density`, minus the mean log predictive density of the held-out responses on the scale of y, which judges the whole predictive distribution and not only the mean |
| `search`, `search_budget` | `:grid` tries every combination; `:random`, `:halving` and `:bayesopt` search between the smallest and the largest of the values, with the work of `search_budget` settings (the size of the grid) |
| `cv_chain_share` | the share of the burn-in and the samples that the models of the folds have (1) |
| `share_models` | whether settings that differ in `nu` and `q` only share their models where that is accurate (`true`) |

The other keywords are those of [`bart_machine`](@ref); `verbose` prints R's lines about the settings tried, the one chosen and the model
built with it, whose trees `print_tree_illustrations` draws. With `wait = false` a [`BartMachineBuild`](@ref) is returned at once, as by [`bart_machine`](@ref), whose
[`bart_machine_wait`](@ref) gives what is described below, and `verbose` prints only that it began: a stop during the cross-validation leaves nothing, and after it only the
last model has fewer draws. A response of more than two
classes gives a [`BartMulticlassModel`](@ref), from a grid of `num_trees_cvs`, `k_cvs` and `alpha_cvs` only, and `options` may then name those of
[`default_multiclass_options`](@ref).

An ordinal response is one given with its `levels`, from the lowest to the highest; the keywords `ordinal_link`, `linear_covariates` and `random_intercepts` of
[`bart_machine_ordinal`](@ref) can then be given too. The model is then a [`BartExtendedModel`](@ref), chosen by every `search` and without `nu_q_cvs`.

Returns `(; model, cv_stats, folds, cv_trials)`: the model, like any other; the settings tried as a table (a named tuple of columns), in the order of
their errors, the chosen one first: `k`, `nu`, `q`, `num_trees`, `oos_error`, `percent_diff` (from the lowest; for `:log_density`, whose errors can have any sign, that of the exponentials), `alpha`, `num_cuts` (`NaN`: the values of the
data) and `share` (of the length of the chains that the error is from), and with two values of `sample_k_cvs`, `sparse_cvs` or `heteroskedastic_cvs` also `sample_k`, `sparse` or `heteroskedastic` (1 or 0); the fold of every row; and the trials of a search in their order, a table
too (`nothing` for a grid). The `cv_stats` of a multiclass model are `k`, `num_trees`, `alpha`, `brier_score`, `log_loss`, `misclassification_error`,
`oos_error` and `percent_diff`. With `response_transform = :log` the model is a [`BartExtendedModel`](@ref), and the errors are those of log(y), as in R,
but `:log_density` is of the density of y. A chosen model that is heteroskedastic is a `BartExtendedModel` too ([`is_heteroskedastic`](@ref)).
"""
function bart_machine_cv(X, y; num_trees_cvs = nothing, k_cvs = nothing, nu_q_cvs = nothing, alpha_cvs = nothing, num_cuts_cvs = nothing, sample_k_cvs = nothing, sparse_cvs = nothing,
        heteroskedastic_cvs = nothing, k_folds = nothing, folds_vec = nothing, loss_function::Union{Symbol, Nothing} = nothing, prob_rule_class = nothing, search::Symbol = :grid, search_budget = nothing, cv_chain_share = nothing,
        share_models = nothing, heteroskedastic::Union{Bool, Nothing} = nothing, num_variance_trees = nothing, variance_prior_sd = nothing, target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, print_tree_illustrations::Bool = false,
        wait::Bool = true, options...)
    check_background(wait, progress, stop)
    heteroskedastic === nothing || heteroskedastic_cvs === nothing || throw(ArgumentError("give heteroskedastic_cvs or heteroskedastic, not both"))
    heteroskedastic === true && (heteroskedastic_cvs = [true])
    cv = (; num_trees_cvs, k_cvs, nu_q_cvs, alpha_cvs, num_cuts_cvs, sample_k_cvs, sparse_cvs, heteroskedastic_cvs, k_folds, folds_vec, loss_function, prob_rule_class, search, search_budget,
        cv_chain_share, share_models)
    ordinal, options = ordinal_part(options)
    if ordinal !== nothing
        no_target(target)
        return fit_ordinal_cv(X, y, ordinal, cv, progress, stop, verbose, print_tree_illustrations, wait, options)
    end
    is_multiclass(y, target) && print_tree_illustrations && no_illustrations()
    is_multiclass(y, target) && return fit_multiclass_cv(X, y, cv, progress, stop, verbose, wait, options)
    o = merged(options)
    of_log = o.response_transform === :log
    whole_numbers = !of_log && nonmissingtype(eltype(y)) <: Integer
    data, response = problem(X, y, target)
    # the chosen model is then of one of two kinds; for classes the engine refuses heteroskedastic_cvs
    variance_prior_sd === nothing || response.classes === nothing || throw(ArgumentError("variance_prior_sd needs a numeric response"))
    # the engine refuses the prior without heteroskedastic models
    either_kind = response.classes === nothing && (variance_prior_sd !== nothing || (heteroskedastic_cvs !== nothing && any(Bool, heteroskedastic_cvs)))
    plain, extended, stats = Ref{Ptr{Cvoid}}(C_NULL), Ref{Ptr{Cvoid}}(C_NULL), Ref{Ptr{Cvoid}}(C_NULL)
    illustrate_it(model) = print_tree_illustrations && illustrate(model isa BartExtendedModel ? tree_model(model) : model, stop, verbose)
    with_problem(data, response, o) do table, y, c, threads
        with_cv_options(data.num_rows; cv...) do c_cv
            if !wait
                model_of(pointer, is_extended) = is_extended ? BartExtendedModel(pointer, threads) : BartModel(pointer, response.classes, threads)
                either_kind || return start_cv(model_of, illustrate_it, verbose) do out
                    ccall(sym(of_log ? :bart_fit_extended_cv_start : :bart_fit_cv_start), Int32,
                        (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CCvOptions}, Int32, Ref{Ptr{Cvoid}}), table, y, c, c_cv, threads, out)
                end
                return with_extended_options(; linear_covariates = String[], random_intercepts = nothing, num_variance_trees, variance_prior_sd) do e
                    start_cv(model_of, illustrate_it, verbose) do out
                        ccall(sym(:bart_fit_regression_cv_start), Int32,
                            (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CExtendedOptions}, Ref{CCvOptions}, Int32, Ref{Ptr{Cvoid}}), table, y, c, e, c_cv, threads, out)
                    end
                end
            end
            messages(r) = verbose && show_message(engine_text((buffer, size) -> ccall(sym(:bart_cv_messages), Int32,
                (Ref{COptions}, Ref{CCvOptions}, Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), c, c_cv, r, buffer, size)))
            messages(C_NULL)
            if either_kind
                with_extended_options(; linear_covariates = String[], random_intercepts = nothing, num_variance_trees, variance_prior_sd) do e
                    engine(; progress, stop) do progress, user
                        ccall(sym(:bart_fit_regression_cv), Int32,
                            (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CExtendedOptions}, Ref{CCvOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}},
                             Ref{Ptr{Cvoid}}, Ref{Ptr{Cvoid}}),
                            table, y, c, e, c_cv, threads, progress, user, plain, extended, stats)
                    end
                end
            else
                engine(; progress, stop) do progress, user
                    ccall(sym(of_log ? :bart_fit_extended_cv : :bart_fit_cv), Int32,
                        (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CCvOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}, Ref{Ptr{Cvoid}}),
                        table, y, c, c_cv, threads, progress, user, of_log ? extended : plain, stats)
                end
            end
            model = extended[] == C_NULL ? BartModel(plain[], response.classes, threads) : BartExtendedModel(extended[], threads)
            result = cv_result(model, first(results_after(messages, stats[])))
            if verbose  # then what R prints of the model that is built with the chosen setting
                cuts = result.cv_stats.num_cuts[1]
                best = merge(o, (; num_trees = Int(result.cv_stats.num_trees[1]), num_cuts = isnan(cuts) ? 0 : Int(cuts)))
                with_options(best, data, response.classes !== nothing) do chosen, _
                    show_message(fit_messages(table, chosen, response.classes, whole_numbers))
                end
            end
            illustrate_it(result.model)
            result
        end
    end
end

function fit_multiclass_cv(X, y, cv, progress, stop, verbose, wait, options)
    out, stats = Ref{Ptr{Cvoid}}(C_NULL), Ref{Ptr{Cvoid}}(C_NULL)
    with_multiclass_problem(X, y, options) do table, codes, names, c, cm, threads
        with_cv_options(length(codes); cv...) do c_cv
            wait || return start_cv((pointer, _) -> BartMulticlassModel(pointer, threads), _ -> nothing, verbose) do out
                ccall(sym(:bart_fit_multiclass_cv_start), Int32,
                    (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CMulticlassOptions}, Ref{CCvOptions}, Int32, Ref{Ptr{Cvoid}}),
                    table, codes, names, length(names), c, cm, c_cv, threads, out)
            end
            messages(r) = verbose && show_message(engine_text((buffer, size) -> ccall(sym(:bart_multiclass_cv_messages), Int32,
                (Ref{COptions}, Ref{CMulticlassOptions}, Ref{CCvOptions}, Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), c, cm, c_cv, r, buffer, size)))
            messages(C_NULL)
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_fit_multiclass_cv), Int32,
                    (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CMulticlassOptions}, Ref{CCvOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid},
                     Ref{Ptr{Cvoid}}, Ref{Ptr{Cvoid}}),
                    table, codes, names, length(names), c, cm, c_cv, threads, progress, user, out, stats)
            end
            result = cv_result(BartMulticlassModel(out[], threads), first(results_after(messages, stats[])))
            verbose && show_message(multiclass_fit_messages(length(names), cm))
            result
        end
    end
end

# What bart_machine_cv() returns, of the engine's results: the trials of a search have names that start with trial_
function cv_result(model, r::NamedTuple)
    trial = filter(name -> startswith(String(name), "trial_"), keys(r))
    cv_stats = NamedTuple{filter(name -> name !== :folds && !(name in trial), keys(r))}(r)
    cv_trials = isempty(trial) ? nothing : NamedTuple{map(name -> Symbol(chopprefix(String(name), "trial_")), trial)}(map(name -> r[name], trial))
    return (; model, cv_stats, folds = Int.(r.folds), cv_trials)
end

"""
    var_selection_by_permute_cv(X, y; k_folds = 5, folds_vec = nothing, num_replicates = 5, num_permutations = 100, num_trees = 20,
                        alpha = 0.05, num_trees_final = 50, prob_rule_class = 0.5, target, progress, stop, verbose = false, options = (;), more...)

R's `var_selection_by_permute_cv()`: which of the three rules of [`var_selection_by_permute`](@ref) chooses the features that predict best out of fold, and
what that rule chooses from all rows. In every fold the features that each rule selects make a model of `num_trees_final` trees, whose predictions of the
rows left out are compared. As in R, for classification the models that select have a chain per thread, so the result depends on `num_threads`, also with
`seed` and `num_chains`; so do those of an ordinal response, one given with its `levels` (and, if wanted, `ordinal_link`, `linear_covariates` and
`random_intercepts`), whose rules are compared by the ranked probability score. The other arguments are those of [`var_selection_by_permute`](@ref) and, for the folds, of [`bart_machine_cv`](@ref).

Returns `(; best_method, important_vars_cv, error_by_method, folds, features, inclusion, chosen)`: the rule (`:local`, `:global_max` or `:global_se`),
the names of the features that it selects (possibly none), the squared errors or numbers of rows misclassified (a row per fold and a column per rule, in
that order), the fold of every row; and from all rows the names of the features, their average shares and the choices as a matrix with a column per rule.
"""
function var_selection_by_permute_cv(X, y; k_folds::Integer = 5, folds_vec = nothing, num_replicates::Integer = 5, num_permutations::Integer = 100,
        num_trees::Integer = 20, alpha::Real = 0.05, num_trees_final::Integer = 50, prob_rule_class::Real = 0.5, target = nothing,
        progress = nothing, stop = nothing, verbose::Bool = false, options::NamedTuple = (;), more...)
    ordinal, more = ordinal_part((; options..., more...))
    o = merged(more)
    verbose && warn_permutations(num_permutations, alpha)
    if ordinal !== nothing
        no_target(target)
        fold, count = folds_of(folds_vec, k_folds, length(y))
        features, r = ordinal_select_variables_cv(X, y, ordinal, o, fold, count, num_replicates, num_permutations, num_trees, alpha, num_trees_final, progress, stop)
    else
        data, response = problem(X, y, target)
        fold, count = folds_of(folds_vec, k_folds, data.num_rows)
        features, out = String[], Ref{Ptr{Cvoid}}(C_NULL)
        GC.@preserve fold with_problem(data, response, o) do table, y, c, threads
            features = names_of_features(table, c)
            engine(; progress, stop) do progress, user
                ccall(sym(:bart_select_variables_cv), Int32,
                    (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ptr{Int32}, Int32, Int32, Int32, Int32, Float64, Int32, Float64, Int32, Ptr{Cvoid}, Ptr{Cvoid},
                     Ref{Ptr{Cvoid}}),
                    table, y, c, address(fold), count, int32(:num_replicates, num_replicates), int32(:num_permutations, num_permutations),
                    int32(:num_trees, num_trees), alpha, int32(:num_trees_final, num_trees_final), prob_rule_class, threads,
                    progress, user, out)
            end
        end
        r = take_results(out[])
    end
    # the engine numbers the rules and the features from 0
    return (; best_method = (:local, :global_max, :global_se)[Int(r.best_method[1]) + 1], important_vars_cv = features[Int.(r.important_vars_cv) .+ 1],
        r.error_by_method, folds = Int.(r.folds), features, r.inclusion, r.chosen)
end
