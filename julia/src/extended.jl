# The models whose sampler does more than the trees (bartMachine 2.3.0): a linear part, random intercepts, censored and ordinal responses,
# heteroskedastic noise, as R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic or an ordered factor; and
# Bayesian causal forests, R's bart_machine_bcf()

KINDS[30], KINDS[31], KINDS[32] = :linear_part, :random_intercepts, :ordinal
KINDS[33], KINDS[34], KINDS[35] = :heteroskedastic, :bcf, :censored
KINDS[36], KINDS[37], KINDS[38] = :log_response, :quantile, :nonparametric_errors

function c_extended_defaults()
    e = Ref{CExtendedOptions}()
    ccall(sym(:bart_extended_options_default), Cvoid, (Ref{CExtendedOptions}, Csize_t), e, sizeof(CExtendedOptions))
    return e[]
end

const LINKS = (probit = 0, cloglog = 1)

"Calls `f(extended_options)` with the options of C"
function with_extended_options(f; linear_covariates, random_intercepts, y_upper = nothing, heteroskedastic = false, num_variance_trees = nothing,
        variance_prior_sd = nothing, ordinal_link::Symbol = :probit, prob_rule_class = nothing)
    linear_covariates isa Union{AbstractString, Symbol} && (linear_covariates = [linear_covariates])
    linear = String[String(name) for name in linear_covariates]
    group = random_intercepts === nothing ? "" : String(random_intercepts)
    d = c_extended_defaults()
    names = [pointer(name) for name in linear]
    GC.@preserve linear names group y_upper begin
        f(Ref(CExtendedOptions(
            d.size, address(names), length(names), random_intercepts === nothing ? C_NULL : pointer(group), y_upper === nothing ? C_NULL : pointer(y_upper),
            heteroskedastic, num_variance_trees === nothing ? d.num_variance_trees : int32(:num_variance_trees, num_variance_trees),
            code_of(:ordinal_link, LINKS, ordinal_link), something(prob_rule_class, d.prob_rule),
            something(variance_prior_sd, d.variance_prior_sd),
        )))
    end
end

"""
    BartExtendedModel

A model whose sampler does more than the trees: with a linear part, random intercepts, a censored or an ordinal response, or heteroskedastic noise;
[`kind`](@ref) says which (`:quantile`, `:log_response`, `:ordinal`, `:nonparametric_errors`, `:heteroskedastic`, `:random_intercepts`, `:linear_part` or `:censored`, the first that applies). A model of
log(y) (`response_transform = :log`, [`is_log_response`](@ref)) is one too, and so is one of a quantile of y (`quantile`, [`model_quantile`](@ref)) or with
`nonparametric_errors = true` ([`has_nonparametric_errors`](@ref)). Make one with
[`bart_machine_extended`](@ref) or [`bart_machine_ordinal`](@ref), or read one with [`bart_machine_load`](@ref), `read(path, BartExtendedModel)` or `BartExtendedModel(bytes)`.
The garbage collector frees it; `close(model)` does so at once.
"""
mutable struct BartExtendedModel
    pointer::Ptr{Cvoid}
    num_threads::Int
    function BartExtendedModel(pointer::Ptr{Cvoid}, num_threads)
        pointer == C_NULL && error("bartMachine: the engine gave no model")
        return finalizer(close, new(pointer, num_threads))
    end
end

"""
    BartBcfModel

A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R's `bart_machine_bcf()`): y = mu(x, propensity) + b(x) treatment + noise, with a forest for mu
and one for the effect b. Make one with [`bart_machine_bcf`](@ref), or read one with [`bart_machine_load`](@ref), `read(path, BartBcfModel)` or `BartBcfModel(bytes)`.
The garbage collector frees it; `close(model)` does so at once.
"""
mutable struct BartBcfModel
    pointer::Ptr{Cvoid}
    num_threads::Int
    function BartBcfModel(pointer::Ptr{Cvoid}, num_threads)
        pointer == C_NULL && error("bartMachine: the engine gave no model")
        return finalizer(close, new(pointer, num_threads))
    end
end

const AugmentedModel = Union{BartExtendedModel, BartBcfModel}
c_name(::BartExtendedModel, what) = Symbol("bart_extended_", what)
c_name(::BartBcfModel, what) = Symbol("bart_bcf_", what)
warning_name(model::AugmentedModel) = c_name(model, "new_data_warning")
fit_warning_name(::BartBcfModel) = :bart_bcf_fit_warning
Data(X, model::BartBcfModel) = as_in_training(Data(X), model)

function Base.close(model::AugmentedModel)
    pointer, model.pointer = model.pointer, C_NULL
    ccall(sym(c_name(model, "free")), Cvoid, (Ptr{Cvoid},), pointer)
    return nothing
end
Base.isopen(model::AugmentedModel) = model.pointer != C_NULL
function handle(model::AugmentedModel)
    isopen(model) || throw(ArgumentError("the model is closed"))
    return model.pointer
end
count_of(model::AugmentedModel, what) = GC.@preserve model Int(ccall(sym(c_name(model, what)), Int32, (Ptr{Cvoid},), handle(model)))
text_at(model::AugmentedModel, what, i) =
    GC.@preserve model unsafe_string(ccall(sym(c_name(model, what)), Cstring, (Ptr{Cvoid}, Int32), handle(model), i))
num_samples(model::AugmentedModel) = count_of(model, "num_samples")

"""
    bart_machine_extended(X, y; linear_covariates = [], random_intercepts = nothing, censored = nothing, y_upper = nothing, heteroskedastic = false,
                 num_variance_trees, variance_prior_sd, prob_rule_class, target = nothing, progress = nothing, stop = nothing, verbose = false,
                 print_tree_illustrations = false, wait = true, options...)

A regression or, for `y` of two classes, a classification whose sampler does more than the trees, as R's `bartMachine()` with these arguments. At least one
of the parts must be used, or `response_transform = :log` or `quantile`, and they can be combined; a quantile only with linear covariates and random intercepts; censoring and heteroskedastic noise need a regression, and a model of log(y)
takes no censoring. `nonparametric_errors = true` needs none of the parts either, and combines with `linear_covariates` only.

- `linear_covariates`: names of columns of numbers that enter linearly; the trees do not split on them.
- `random_intercepts`: the name of a factor whose levels are groups, each with an intercept of its own; the trees do not split on it either.
- `censored`: a flag per row, `true` where the response is known only to be more than `y` (right censored); or
- `y_upper`: the response of a row lies between `y` and `y_upper` (equal: observed exactly; `Inf`: right censored).
- `heteroskedastic`: the standard deviation of the noise depends on the predictors, by a forest of `num_variance_trees` (50) trees.
- `variance_prior_sd`: how much that standard deviation, s(x), may vary a priori: the prior standard deviation of log s²(x), from 0.01 to 10 (1.5). With a probability of
  about 95% s(x) is a priori within a factor of `exp(variance_prior_sd)` of the prior estimate of σ: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only.
- `prob_rule_class`: of a classification, the cut-off of the confusion matrix of the summary (0.5).

`target` and `options` are those of [`bart_machine`](@ref); an ordinal response has [`bart_machine_ordinal`](@ref). `verbose = true` prints what R's
`bartMachine(verbose = TRUE)` prints before the sampler starts, and `print_tree_illustrations` draws the trees of f(x), without the
other parts of the model, as there. Returns a [`BartExtendedModel`](@ref) or, with `wait = false`, a [`BartMachineBuild`](@ref) at once, as [`bart_machine`](@ref).
"""
function bart_machine_extended(X, y; linear_covariates = String[], random_intercepts = nothing, censored = nothing, y_upper = nothing, heteroskedastic::Bool = false,
        num_variance_trees = nothing, variance_prior_sd = nothing, prob_rule_class = nothing, target = nothing, progress = nothing, stop = nothing, verbose::Bool = false,
        print_tree_illustrations::Bool = false, wait::Bool = true, options...)
    check_background(wait, progress, stop)
    o = merged(options)
    data, response = problem(X, y, target)
    y_given = y
    censored === nothing || y_upper === nothing || throw(ArgumentError("give censored or y_upper, not both"))
    upper = y_upper === nothing ? nothing : Vector{Float64}(y_upper)
    if censored !== nothing
        length(censored) == length(response.y) || throw(ArgumentError("censored has $(length(censored)) rows and the data have $(data.num_rows)"))
        all(c -> c == 0 || c == 1, censored) || throw(ArgumentError("censored must be true or false per row"))
        upper = Float64[c == 1 ? Inf : v for (c, v) in zip(censored, response.y)]
    end
    upper === nothing || length(upper) == data.num_rows || throw(ArgumentError("y_upper has $(length(upper)) rows and the data have $(data.num_rows)"))
    labels = response.classes === nothing ? String[] : [string(response.classes[2]), string(response.classes[1])]  # that of the class coded 1 first
    names = [pointer(label) for label in labels]
    made = nothing
    GC.@preserve labels names with_problem(data, response, o) do table, y, c, threads
        with_extended_options(; linear_covariates, random_intercepts, y_upper = upper, heteroskedastic, num_variance_trees, variance_prior_sd, prob_rule_class) do e
            whole_numbers = response.classes === nothing && o.response_transform !== :log && nonmissingtype(eltype(y_given)) <: Integer
            verbose && show_message(extended_fit_messages(table, c, e, false, isempty(labels) ? "1" : labels[1], whole_numbers))
            made = fit_or_start(
                out -> ccall(sym(:bart_fit_extended_start), Int32,
                    (Ptr{Cvoid}, Ptr{Float64}, Ptr{Ptr{UInt8}}, Ref{COptions}, Ref{CExtendedOptions}, Int32, Ref{Ptr{Cvoid}}), table, y, address(names), c, e, threads, out),
                (progress, user, out) -> ccall(sym(:bart_fit_extended), Int32,
                    (Ptr{Cvoid}, Ptr{Float64}, Ptr{Ptr{UInt8}}, Ref{COptions}, Ref{CExtendedOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                    table, y, address(names), c, e, threads, progress, user, out),
                extended_completion(o, print_tree_illustrations, stop, verbose), wait, progress, stop)
        end
    end
    return made
end

# What makes the model of the engine's
extended_completion(o, illustrations, stop, verbose) = function (pointer)
    model = BartExtendedModel(pointer, o.num_threads)
    illustrations && illustrate(tree_model(model), stop, verbose)
    return model
end

"""
    bart_machine_ordinal(X, y, levels; ordinal_link = :probit, linear_covariates = [], random_intercepts = nothing, progress = nothing, stop = nothing,
                verbose = false, print_tree_illustrations = false, wait = true, options...)

A model of an ordinal response, as R's `bartMachine()` of an ordered factor: `levels` are the values of `y` from the lowest to the highest, at least three, each of
which occurs. A latent variable is cut at points that are drawn with the trees. `ordinal_link`: `:probit`, or `:cloglog` (cumulative complementary log-log),
which takes neither a linear part nor random intercepts. The other arguments are those of [`bart_machine_extended`](@ref). Returns a [`BartExtendedModel`](@ref), with
[`class_probabilities`](@ref), [`predict_class`](@ref) and [`get_cutpoints`](@ref).
"""
function bart_machine_ordinal(X, y::AbstractVector, levels; ordinal_link::Symbol = :probit, linear_covariates = String[], random_intercepts = nothing,
        progress = nothing, stop = nothing, verbose::Bool = false, print_tree_illustrations::Bool = false, wait::Bool = true, options...)
    check_background(wait, progress, stop)
    o = merged(options)
    made = nothing
    with_ordinal_problem(X, y, o; levels, ordinal_link, linear_covariates, random_intercepts) do table, codes, names, num_names, c, e, threads
        verbose && show_message(extended_fit_messages(table, c, e, true, "1", false))
        made = fit_or_start(
            out -> ccall(sym(:bart_fit_ordinal_start), Int32,
                (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Int32, Ref{Ptr{Cvoid}}), table, codes, names, num_names, c, e, threads, out),
            (progress, user, out) -> ccall(sym(:bart_fit_ordinal), Int32,
                (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CExtendedOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                table, codes, names, num_names, c, e, threads, progress, user, out),
            extended_completion(o, print_tree_illustrations, stop, verbose), wait, progress, stop)
    end
    return made
end

# What R prints before the sampler of these models starts
extended_fit_messages(table, c, e, ordinal::Bool, target::String, whole_numbers::Bool) = engine_text((buffer, size) ->
    ccall(sym(:bart_extended_fit_messages), Int32, (Ptr{Cvoid}, Ref{COptions}, Ref{CExtendedOptions}, Int32, Cstring, Int32, Ptr{UInt8}, Ref{Csize_t}),
        table, c, e, ordinal, target, whole_numbers, buffer, size))

# ---- what it is

kind(model::BartExtendedModel) = KINDS[count_of(model, "kind")]
is_classification(model::BartExtendedModel) = count_of(model, "is_classification") != 0
"Whether the response of a [`BartExtendedModel`](@ref) was censored."
is_censored(model::BartExtendedModel) = count_of(model, "is_censored") != 0
"Whether the standard deviation of the noise of a [`BartExtendedModel`](@ref) depends on the predictors."
is_heteroskedastic(model::BartExtendedModel) = count_of(model, "is_heteroskedastic") != 0
"""
    is_log_response(model::BartExtendedModel)

Whether it is a model of log(y) (`response_transform = :log`). Its predictions, their draws and the intervals are on the scale of y; the standard deviation of the noise,
[`get_linear_part`](@ref), [`tree_model`](@ref) with its sigma^2, `in_sample_mean` of [`fit_results`](@ref) and the summary are on that of log(y).
"""
is_log_response(model::BartExtendedModel) = count_of(model, "is_log_response") != 0
"""
    has_nonparametric_errors(model::BartExtendedModel)

Whether the errors are a Dirichlet-process mixture of normals (`nonparametric_errors = true`). The predictions are then E(y | x), in every draw f(x) plus the mean of the
errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors ([`get_sigsqs`](@ref) of [`tree_model`](@ref)).
"""
has_nonparametric_errors(model::BartExtendedModel) = count_of(model, "has_nonparametric_errors") != 0

"""
    model_quantile(model::BartExtendedModel)

The probability of the quantile that the model is of (`quantile`), or `nothing`. Its predictions, their draws and the credible intervals are of that quantile of y. The
sigma^2 of its trees ([`tree_model`](@ref)) is the variance of the working (asymmetric Laplace) errors, not that of the noise. It has no prediction intervals: for an
interval that contains a new response with probability 0.9, fit two models, with `quantile = 0.05` and `quantile = 0.95`, and take the predictions of both.
"""
function model_quantile(model::BartExtendedModel)
    v = GC.@preserve model ccall(sym(:bart_extended_quantile), Cdouble, (Ptr{Cvoid},), handle(model))
    return isnan(v) ? nothing : v
end

"""
    bart_predict_for_test_data(model::BartExtendedModel, new_data, new_y; summarize_posterior_via = :mean, verbose = false)

Of a quantile model ([`model_quantile`](@ref)): `y_hat`, the predicted quantiles, `e` (the errors `new_y - y_hat`), `check_loss`, the mean check loss, `pseudo_r1`, 1 minus
its ratio to that of the sample quantile of `new_y`, and `share_below`, the share of the responses at most their predictions. The errors of the other models are those
of [`summary_values`](@ref) with `new_data` and `new_y`.
"""
function bart_predict_for_test_data(model::BartExtendedModel, new_data, new_y::AbstractVector; summarize_posterior_via::Symbol = :mean, verbose::Bool = false)
    p = model_quantile(model)
    p === nothing && throw(ArgumentError("bart_predict_for_test_data is for quantile models here: summary_values(model; new_data, new_y) has the errors of the others"))
    y_hat = predict(model, new_data; summarize_posterior_via, verbose)
    return merge((; y_hat, e = new_y .- y_hat), quantile_errors(new_y, y_hat, p))
end

# The levels of an ordinal model from the lowest; of a classification (other, target), as for a BartModel; the file holds them, as texts
function class_names(model::BartExtendedModel)
    labels = [text_at(model, "label", i) for i in 0:(count_of(model, "num_labels") - 1)]
    return isempty(labels) ? nothing : is_classification(model) ? (labels[2], labels[1]) : labels
end

"The names of the columns that enter a [`BartExtendedModel`](@ref) linearly."
linear_covariates(model::BartExtendedModel) = [text_at(model, "linear_covariate", i) for i in 0:(count_of(model, "num_linear_covariates") - 1)]

"The column whose levels are the groups of the random intercepts of a [`BartExtendedModel`](@ref) and these groups, as a pair, or `nothing`."
function random_intercepts(model::BartExtendedModel)
    GC.@preserve model begin
        name = ccall(sym(:bart_extended_random_intercepts), Cstring, (Ptr{Cvoid},), handle(model))
        name == C_NULL && return nothing
        return unsafe_string(name) => [text_at(model, "group", i) for i in 0:(count_of(model, "num_groups") - 1)]
    end
end

"""
    tree_model(model::BartExtendedModel)

The trees of the model as a [`BartModel`](@ref), for what is asked about trees: features, [`get_var_counts_over_chain`](@ref), [`tree_shapes`](@ref), [`get_sigsqs`](@ref), the
record of the sampler. Its predictions leave the other parts of the model out.
"""
function tree_model(model::BartExtendedModel)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model engine((_, _) -> ccall(sym(:bart_extended_trees), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(model), out))
    return BartModel(out[], nothing, model.num_threads)
end

function Base.show(io::IO, model::BartExtendedModel)
    isopen(model) || return print(io, "BartExtendedModel (closed)")
    print(io, "BartExtendedModel ($(kind(model))): $(num_samples(model)) posterior draws")
end

# ---- predictions

# The classes come from 0 of the engine, and are numbered from 1 in Julia
classes_from_one(r::NamedTuple) = haskey(r, :class) ? merge(r, (; class = Int.(r.class) .+ 1)) : r

"""
    extended_predictions(model::BartExtendedModel, X; conf_level = 0.95, keep_draws = false, summarize_posterior_via = :mean, verbose = false)

Everything that the model predicts at the rows of `X`, which needs every column of the training data, as a `NamedTuple`: `mean` (the response, the probability
of the target class, or the latent mean of an ordinal model) and `lower`, `upper`, its central credible interval; for a regression `y_hat`, the prediction, which is the mean, or by `summarize_posterior_via` the `:median` or the `:mode` of
the same draws; for a regression, but not of a quantile, `prediction_lower`,
`prediction_upper`, the interval of a new response, and `sd_mean`, the posterior mean of the standard deviation of the noise; for an ordinal model `class_probs`
(rows × levels) and `class`, the number of the most probable level, from 1. With `keep_draws` also `draws` (rows × draws), `sd_draws` (regression) and
`class_draws` (ordinal: rows × draws × levels).

For a model of log(y) whose noise depends on the predictors (`response_transform = :log` and `heteroskedastic = true`) use `:median`: a few extreme draws can make the mean far too large.
`unreliable_means`, of a model of log(y) with `:mean`, is the number of rows where they do, and a warning says so, always, as in R.

A group that the training data did not have has the intercept 0, and the variance of the intercepts as further noise. [`predict`](@ref),
[`bart_machine_get_posterior`](@ref), [`calc_credible_intervals`](@ref), [`calc_prediction_intervals`](@ref), [`class_probabilities`](@ref) and [`predict_class`](@ref) give single parts.
"""
function extended_predictions(model::BartExtendedModel, X; options...)
    r = all_predictions(model, X; options...)
    haskey(r, :unreliable_means) && warn_unreliable_means(r.unreliable_means, length(r.mean))
    return r
end

# The same without the warning about the means, for the functions that give something else
function all_predictions(model::BartExtendedModel, X; conf_level::Real = 0.95, keep_draws::Bool = false, summarize_posterior_via::Symbol = :mean, verbose::Bool = false)
    via = code_of(:summarize_posterior_via, POSTERIOR_SUMMARIES, summarize_posterior_via)
    r = with_table(Data(X)) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_extended_predict_via), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Cdouble, Int32, Int32, Int32, Ref{Ptr{Cvoid}}),
                m, table, conf_level, keep_draws, via, threads, out)
        end
    end
    haskey(r, :class_draws) && (r = merge(r, (; class_draws = reshape(r.class_draws, size(r.class_probs, 1), num_samples(model), size(r.class_probs, 2)))))
    return classes_from_one(r)
end

function StatsAPI.predict(model::BartExtendedModel, X; summarize_posterior_via::Symbol = :mean, verbose::Bool = false)
    r = extended_predictions(model, X; summarize_posterior_via, verbose)
    return haskey(r, :y_hat) ? r.y_hat : r.mean
end
bart_machine_get_posterior(model::BartExtendedModel, X; verbose::Bool = false) = all_predictions(model, X; keep_draws = true, verbose).draws
function calc_credible_intervals(model::BartExtendedModel, X; conf_level::Real = 0.95, verbose::Bool = false)
    r = all_predictions(model, X; conf_level, verbose)
    return [r.lower r.upper]
end
function calc_prediction_intervals(model::BartExtendedModel, X; conf_level::Real = 0.95, verbose::Bool = false)
    class_names(model) === nothing || throw(ArgumentError("prediction intervals are for regression"))
    p = model_quantile(model)
    p === nothing || throw(ArgumentError("calc_prediction_intervals() does not support quantile models (this one was built with quantile = $p): for an interval that " *
        "contains a new y with probability 0.9, fit two models, with quantile = 0.05 and quantile = 0.95, and take their predictions."))
    r = all_predictions(model, X; conf_level, verbose)
    return [r.prediction_lower r.prediction_upper]
end

"""
    class_probabilities(model::BartExtendedModel, X; draws = false, verbose = false)

The posterior mean of the probability of every level of an ordinal model: a matrix with a row per row of `X` and a column per level (in the order of
[`class_names`](@ref)). With `draws = true`, every draw instead: an array rows × draws × levels.
"""
function class_probabilities(model::BartExtendedModel, X; draws::Bool = false, verbose::Bool = false)
    kind(model) === :ordinal || throw(ArgumentError("class probabilities by level are for ordinal models; predict() gives that of the target class of two"))
    r = all_predictions(model, X; keep_draws = draws, verbose)
    return draws ? r.class_draws : r.class_probs
end
function predict_class(model::BartExtendedModel, X; prob_rule_class::Real = 0.5, verbose::Bool = false)
    names = class_names(model)
    names === nothing && throw(ArgumentError("a regression model has no classes"))
    r = all_predictions(model, X; verbose)
    return kind(model) === :ordinal ? names[r.class] : [p > prob_rule_class ? names[2] : names[1] for p in r.mean]
end

"""
    bart_machine_get_sd_posterior(model::BartExtendedModel, X; verbose = false)

R's `bart_machine_get_sd_posterior()` of a heteroskedastic model: the posterior draws of the standard deviation of the noise at the rows of `X`, rows × draws.
R's `sd_hat` is the mean over the draws, which [`extended_predictions`](@ref) gives as `sd_mean`.

This is the noise of such a model. The sigsq of its summary is not: it is a constant, the squared range of the responses, so it
can be far above their variance.
"""
function bart_machine_get_sd_posterior(model::BartExtendedModel, X; verbose::Bool = false)
    is_heteroskedastic(model) || throw(ArgumentError("This model was not built with heteroskedastic = true."))
    return all_predictions(model, X; keep_draws = true, verbose).sd_draws
end

"""
    get_linear_part(model::BartExtendedModel)

R's `get_linear_part()`: the posterior draws of what the model has besides its trees, as a `NamedTuple` of `beta` (draws × linear covariates, per unit of each),
`random_intercepts` (draws × groups) and `tau_sq` (the variance of the intercepts), on the scale of the response (of the probit for classification and ordinal
models). An `ArgumentError` if the model has neither.
"""
get_linear_part(model::BartExtendedModel) =
    results((m, _, out) -> ccall(sym(:bart_extended_linear_part), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model)

"R's `get_cutpoints()`: the draws of the cut points of the latent variable of an ordinal model, draws × (levels - 1)."
get_cutpoints(model::BartExtendedModel) =
    results((m, _, out) -> ccall(sym(:bart_extended_cutpoints), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model).cutpoints

"""
    get_error_density(model::BartExtendedModel; grid = nothing, conf_level = 0.95)

R's `get_error_density()` of a model with `nonparametric_errors = true`: the density of the errors y - E(y | x), on the scale of the response, as a `NamedTuple`: `grid`, the
errors at which it is (by default 201 equally spaced points between the 0.001 and the 0.999 quantile of an error); `density`, its posterior mean, which is the
predictive density of an error; `intervals` (points × 2), its credible intervals; `density_posterior_samples` (points × draws); and by draw `num_clusters`, the number of
clusters of the training rows, and `concentration`.
"""
function get_error_density(model::BartExtendedModel; grid = nothing, conf_level::Real = 0.95)
    at = grid === nothing ? Float64[] : Vector{Float64}(grid)
    grid !== nothing && isempty(at) && throw(ArgumentError("the grid must have a point"))
    GC.@preserve at begin
        results(model) do m, threads, out
            ccall(sym(:bart_extended_error_density), Int32, (Ptr{Cvoid}, Ptr{Cdouble}, Int32, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                m, grid === nothing ? C_NULL : pointer(at), length(at), conf_level, threads, out)
        end
    end
end

"""
    bart_machine_aft_survival(model::BartExtendedModel, X, times; log_scale = true, rmst_horizon = nothing, conf_level = 0.95, keep_draws = false, verbose = false)

R's `bart_machine_aft_survival()`: the survival curves of an accelerated failure time model, that is of a censored model of the logarithm of the time (or of the
time itself, with `log_scale = false`), at increasing `times`, with the names of [`predict`](@ref): `survival_mean`, `survival_lower`, `survival_upper` (times ×
rows), `median_estimate`, `rmst_mean`, ... and the averages over the rows. `rmst_horizon`: of the restricted mean survival time (`nothing`: the last time). With
`keep_draws` also `median` and `rmst` (rows × draws).
"""
function bart_machine_aft_survival(model::BartExtendedModel, X, times::AbstractVector{<:Real}; log_scale::Bool = true, rmst_horizon = nothing, conf_level::Real = 0.95,
        keep_draws::Bool = false, verbose::Bool = false)
    at = Vector{Float64}(times)
    with_table(Data(X)) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_extended_aft_survival), Int32,
                (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Int32, Int32, Cdouble, Cdouble, Int32, Int32, Ref{Ptr{Cvoid}}),
                m, table, at, length(at), log_scale, rmst_horizon === nothing ? NaN : rmst_horizon, conf_level, keep_draws, threads, out)
        end
    end
end

fit_results(model::BartExtendedModel) =
    classes_from_one(results((m, _, out) -> ccall(sym(:bart_extended_fit_results), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model))

"""
    summary(model::BartExtendedModel; new_data = nothing, new_y = nothing)
    summary(model::BartBcfModel)

R's `summary()` of the model, or `print()` of a causal forest, line for line. The REPL shows it. With test data of a model of log(y) a warning says if a few extreme draws rule some of
the means, and so the RMSE.
"""
Base.summary(model::BartExtendedModel; new_data = nothing, new_y = nothing) =
    with_held_out(kind_text(:bart_extended_summary, model), held_out(model, new_data, new_y))

function Base.show(io::IO, ::MIME"text/plain", model::AugmentedModel)
    isopen(model) || return show(io, model)
    print(io, rstrip(summary(model), '\n'))
end

# ---- Bayesian causal forests

# bart_bcf_options of bart.h. The test compares its size with the library's.
struct CBcfOptions
    size::Csize_t
    num_effect_trees::Int32
    effect_alpha::Cdouble
    effect_beta::Cdouble
    effect_k::Cdouble
    propensity_scores::Ptr{Cdouble}
    overlap_chisq::Int32
    overlap_cut::Cdouble
    exclude_flagged::Int32
    conf_level::Cdouble
    impute::Int32
end

function c_bcf_defaults()
    o, b = Ref{COptions}(), Ref{CBcfOptions}()
    ccall(sym(:bart_bcf_options_default), Cvoid, (Ref{COptions}, Csize_t, Ref{CBcfOptions}, Csize_t), o, sizeof(COptions), b, sizeof(CBcfOptions))
    return o[], b[]
end

"""
    default_bcf_options()

The options of [`bart_machine_bcf`](@ref) with their defaults, which are the engine's: those of [`default_options`](@ref) for the forest of mu, of which `num_trees`,
`num_burn_in` and `num_samples` are others here, and

| | |
|---|---|
| `num_effect_trees` | the trees of the effect b(x) |
| `effect_alpha`, `effect_beta`, `effect_k` | their prior, as `alpha`, `beta` and `k` of the others: shallower trees, shrunk more |
| `propensity` | the propensity scores, one per row; `nothing`: estimated by a probit model of the treatment |
| `overlap_rule`, `overlap_cut`, `exclude_flagged`, `conf_level` | of the average effects, as in [`default_wrapper_options`](@ref) |
| `impute` | `true`: missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a [`bart_machine`](@ref) model of the rows that have it, a number by its posterior mean and a factor by its most probable level. Never from the treatment or the response, which would bias the effects. These models also impute new data. The uncertainty of the imputed values is not part of that of the effects. `false`: missing values are an error |
"""
function default_bcf_options()
    o, b = c_bcf_defaults()
    return merge(options_of(o), (;
        num_effect_trees = Int(b.num_effect_trees), b.effect_alpha, b.effect_beta, b.effect_k, propensity = nothing,
        overlap_rule = b.overlap_chisq != 0 ? :chisq : :sd, overlap_cut = isnan(b.overlap_cut) ? nothing : b.overlap_cut,
        exclude_flagged = b.exclude_flagged != 0, b.conf_level, impute = b.impute != 0,
    ))
end

"""
    bart_machine_bcf(X, treatment, y; propensity = nothing, progress = nothing, stop = nothing, verbose = false, wait = true, options...)

A Bayesian causal forest (R's `bart_machine_bcf()`): `treatment` is 0 or 1 (or `false`, `true`) per row, both present, and `y` a numeric response. Missing
values of `X` are imputed unless `impute = false`; the models that do it are not in the file of [`bart_machine_save`](@ref), so a model read from it needs new data without missing values
([`bart_machine_causal`](@ref) can also let the trees use them: `use_missing_data = true`). A covariate of numbers named `propensity`, as the column that the model adds, is called
`x_propensity` in the trees, with a warning; new data keep the name. The propensity scores are estimated unless they are given. `options`: see [`default_bcf_options`](@ref).
With `verbose = true` it says, as R, that the propensity scores are estimated, if they are. Returns a [`BartBcfModel`](@ref), with [`summary_values`](@ref)
(the average effects), [`fit_results`](@ref) (the effects at the training rows) and [`bcf_effects`](@ref) (at new rows); or, with `wait = false`, a [`BartMachineBuild`](@ref) at once,
as [`bart_machine`](@ref).
"""
function bart_machine_bcf(X, treatment::AbstractVector, y::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    check_background(wait, progress, stop)
    defaults = default_bcf_options()
    for name in keys(options)
        haskey(defaults, name) || throw(ArgumentError("there is no option $name; see default_bcf_options()"))
    end
    o = merge(defaults, options)
    data = Data(X)
    t, y = Float64.(treatment), Float64.(y)
    rows("treatment", t, data)
    rows("y", y, data)
    scores = o.propensity === nothing ? nothing : Vector{Float64}(o.propensity)
    scores === nothing || rows("propensity", scores, data)
    o.overlap_rule in (:sd, :chisq) || throw(ArgumentError("overlap_rule must be :sd or :chisq"))
    made = nothing
    with_table(data) do table
        with_options(o, data, false) do c, threads
            GC.@preserve scores begin
                b = Ref(CBcfOptions(c_bcf_defaults()[2].size, int32(:num_effect_trees, o.num_effect_trees), o.effect_alpha, o.effect_beta, o.effect_k,
                    scores === nothing ? C_NULL : pointer(scores), o.overlap_rule === :chisq, o.overlap_cut === nothing ? NaN : o.overlap_cut,
                    o.exclude_flagged, o.conf_level, o.impute))
                verbose && show_message(engine_text((buffer, size) ->
                    ccall(sym(:bart_bcf_fit_messages), Int32, (Ref{CBcfOptions}, Ptr{UInt8}, Ref{Csize_t}), b, buffer, size)))
                made = fit_or_start(@both(:bart_fit_bcf, (Ptr{Cvoid}, Ptr{Float64}, Ptr{Float64}, Ref{COptions}, Ref{CBcfOptions}, Int32), table, t, y, c, b, threads)...,
                    pointer -> with_fit_warning(BartBcfModel(pointer, o.num_threads)), wait, progress, stop)
            end
        end
    end
    return made
end

kind(::BartBcfModel) = :bcf
num_trees(model::BartBcfModel) = count_of(model, "num_trees")
"The number of trees of the effect of a [`BartBcfModel`](@ref)."
num_effect_trees(model::BartBcfModel) = count_of(model, "num_effect_trees")
"Whether a [`BartBcfModel`](@ref) estimated its propensity scores; if not, it was given them, and [`bcf_effects`](@ref) needs those of the new rows."
estimated_propensity(model::BartBcfModel) = count_of(model, "estimated_propensity") != 0
training_columns(model::BartBcfModel) = map(0:(count_of(model, "num_columns") - 1)) do j
    num_levels = GC.@preserve model ccall(sym(:bart_bcf_column_num_levels), Int32, (Ptr{Cvoid}, Int32), handle(model), j)
    levels = GC.@preserve model [unsafe_string(ccall(sym(:bart_bcf_column_level), Cstring, (Ptr{Cvoid}, Int32, Int32), handle(model), j, l)) for l in 0:(num_levels - 1)]
    text_at(model, "column_name", j) => String[levels...]
end

function Base.show(io::IO, model::BartBcfModel)
    isopen(model) || return print(io, "BartBcfModel (closed)")
    print(io, "BartBcfModel: $(num_trees(model)) trees and $(num_effect_trees(model)) of the effect, $(num_samples(model)) posterior draws")
end

"""
    summary_values(model::BartBcfModel)

The average effects as a `NamedTuple`: `num_units`, `num_treated`, `ate_draws` (the draws of the mean effect over the training rows) and, unless the model was read
from a file, `averaged_ate_draws` (without the units that `exclude_flagged` leaves out), `att_draws`, `atc_draws`, `estimates` (3 × 4: ATE, ATT, ATC by mean, sd, lower, upper), `num_averaged` and `num_flagged`.
"""
summary_values(model::BartBcfModel) =
    results((m, _, out) -> ccall(sym(:bart_bcf_results), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model)

fit_results(model::BartBcfModel) =
    results((m, _, out) -> ccall(sym(:bart_bcf_fit_results), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out), model)

"""
    bcf_effects(model::BartBcfModel, X; propensity = nothing, conf_level = 0.95, verbose = false)

R's `bcf_effects()`: the effects at the rows of `X` (`propensity`: their propensity scores, if the model was given scores), with the names of a model of [`bart_machine_causal`](@ref), and `ate_draws`, the draws of their mean over the rows. Missing values
are imputed by the models of the fit (`impute` of [`bart_machine_bcf`](@ref)); an error for a covariate that had none there, and for a model read from a file.
"""
function bcf_effects(model::BartBcfModel, X; propensity = nothing, conf_level::Real = 0.95, verbose::Bool = false)
    data = Data(X, model)
    scores = propensity === nothing ? nothing : Vector{Float64}(propensity)
    scores === nothing || rows("propensity", scores, data)
    with_table(data) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_bcf_effects), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                m, table, scores === nothing ? C_NULL : scores, conf_level, threads, out)
        end
    end
end

Base.summary(model::BartBcfModel) = kind_text(:bart_bcf_summary_text, model)

# ---- files

function bytes(model::AugmentedModel)
    GC.@preserve model begin
        size = Ref{Csize_t}(0)
        call(buffer) = engine((_, _) -> ccall(sym(c_name(model, "serialize")), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), buffer, size))
        call(C_NULL)
        out = Vector{UInt8}(undef, size[])
        call(out)
        return resize!(out, size[])
    end
end

function deserialized(name::Symbol, data::AbstractVector{UInt8})
    data = convert(Vector{UInt8}, data)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> ccall(sym(name), Int32, (Ptr{UInt8}, Csize_t, Ref{Ptr{Cvoid}}), data, length(data), out))
    return out[]
end
BartExtendedModel(data::AbstractVector{UInt8}; num_threads::Integer = Sys.CPU_THREADS) = BartExtendedModel(deserialized(:bart_extended_deserialize, data), num_threads)
BartBcfModel(data::AbstractVector{UInt8}; num_threads::Integer = Sys.CPU_THREADS) = BartBcfModel(deserialized(:bart_bcf_deserialize, data), num_threads)

Base.write(io::IO, model::AugmentedModel) = write(io, bytes(model))
Base.read(io::IO, ::Type{T}) where {T <: AugmentedModel} = T(read(io))
