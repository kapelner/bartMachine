# The models of MLJ (Machine Learning in Julia): BartRegressor and BartClassifier. They are here and not in an extension, as MLJ loads a model type by its path,
# "BartMachine.BartRegressor". What they need of MLJ is MLJModelInterface alone; the rest (MLJBase) is there whenever a machine is.

# The hyperparameters: name, type, default (as in the document strings) and what it is. They are the options of default_options(), from which the constructors take the
# defaults; the tests compare the names and the defaults written here with the engine's.
const MLJ_SHARED = (
    (:num_trees, Int, "50", "the number of trees whose sum is the model"),
    (:num_burn_in, Int, "250", "the first iterations of every chain, which are thrown away"),
    (:num_samples, Int, "0", "the posterior draws that are kept, over all chains; 0: 1500 for two classes with a sampled `k`, else 1000"),
    (:alpha, Float64, "0.95", "a node at depth d is split with prior probability `alpha * (1 + d)^-beta`"),
    (:beta, Float64, "2.0", "see `alpha`"),
    (:k, Float64, "2.0", "how strongly the leaves are shrunk towards the middle: more for a larger `k`; the start of the sampler where `sample_k` holds"),
    (:mh_prob_steps, NTuple{3, Float64}, "(2.5, 2.5, 4.0)", "the relative probabilities with which the sampler tries to grow, prune and change a tree"),
    (:num_chains, Int, "0", "independent chains; 0: one per thread, so that the model depends on `num_threads`: set it for results that a `seed` repeats everywhere"),
    (:thin, Int, "1", "keep every `thin`-th iteration"),
    (:num_cuts, Int, "0", "0: splits are at the values of the data; otherwise at so many evenly spaced values"),
    (:dispersed_starts, Bool, "false", "start the chains at trees drawn from the prior"),
    (:change_any_node, Bool, "false", "let the CHANGE step choose any split, not only those right above leaves"),
    (:sample_k, Union{Nothing, Bool}, "nothing", "give `k` a prior and sample it; `nothing`: for two classes only"),
    (:sparse, Union{Nothing, Bool}, "nothing", "Linero's prior for many predictors of which few matter; `nothing`: the engine's default, which is on"),
    (:num_warm_start, Int, "0", "so many of the first iterations grow whole trees at once"),
    (:factor_orders, Int, "0", "0: an indicator per level of a factor; otherwise a factor becomes so many random orders of its levels"),
    (:use_missing_data, Bool, "false", "let the trees send missing values left or right; without it missing values are an error"),
    (:missing_indicators, Bool, "false", "also let the trees split on whether a value is missing"),
    (:cov_prior_vec, Union{Nothing, Vector{Float64}}, "nothing", "how often each column of `X` is tried for splits, relative to the others; `nothing`: equally"),
    (:interaction_constraints, Vector, "[]", "groups of names of columns that may interact, such as `[[:x1], [:x2, :x3]]`; empty: all may"),
    (:keep_leaf_y_avg, Bool, "false", "the trees also hold the average response of the training rows in every leaf; it changes no prediction, and a saved machine does not hold them"),
    (:seed, Union{Nothing, Int}, "nothing", "the seed of the random numbers; `nothing`: a different model every time"),
    (:num_threads, Int, "Sys.CPU_THREADS", "the engine's threads, which are not Julia's; the model does not depend on them unless `num_chains = 0`. Use 1 if MLJ itself runs in parallel (`acceleration`)"),
)
const MLJ_REGRESSION = (
    (:q, Float64, "0.9", "the prior of the variance of the errors: the quantile at which its estimate lies"),
    (:nu, Float64, "3.0", "the prior of the variance of the errors: its degrees of freedom"),
    (:s_sq_y, Symbol, ":ols", "`:ols` or `:variance`: what the variance of the errors is estimated with"),
    (:sig_sq_est, Union{Nothing, Float64}, "nothing", "an estimate of the variance of the errors to use instead"),
)
const MLJ_MULTICLASS = (
    (:multiclass_method, Symbol, ":probit_independent", "`:probit_independent`, `:probit` (correlated utilities), `:logit` (multinomial logistic) or `:sequential` (K - 1 binary models)"),
    (:class_order, Union{Nothing, Vector}, "nothing", "sequential: the classes in the order of the binary models; `nothing`: sorted by their texts"),
    (:reference_class, Any, "nothing", "probit: the class whose utility is 0; `nothing`: the last when they are sorted by their texts"),
    (:gamma_variance, Float64, "0.25", "`:probit`: the prior of the covariance of the utilities"),
    (:phi_df, Union{Nothing, Float64}, "nothing", "`:probit`: the prior of the covariance; `nothing`: the engine's default"),
    (:phi_scale, Union{Nothing, Float64}, "nothing", "`:probit`: the prior of the covariance; `nothing`: the engine's default"),
    (:num_mc, Int, "500", "probit: the normal vectors of the simulated probabilities of predictions"),
)
# The options that the types do not have: regression of log(y), of a quantile, with nonparametric errors or with a variance forest is a model of another kind (BartExtendedModel), and a classification has no variance of the errors
const MLJ_LEFT_OUT = (BartRegressor = (:response_transform, :quantile, :nonparametric_errors, :error_prior, :constant_variance_share),
                      BartClassifier = (:response_transform, :quantile, :nonparametric_errors, :error_prior, :constant_variance_share, first.(MLJ_REGRESSION)...))

for (name, hyperparameters) in ((:BartRegressor, (MLJ_SHARED..., MLJ_REGRESSION...)), (:BartClassifier, (MLJ_SHARED..., MLJ_MULTICLASS...)))
    @eval begin
        mutable struct $name <: MMI.Probabilistic
            $((:($field::$type) for (field, type) in hyperparameters)...)
        end
        $name(; options...) = mlj_model($name; options...)
    end
end
const MljModel = Union{BartRegressor, BartClassifier}

# k is a number here, so that it can be tuned: the engine's default without a quantile
mlj_defaults(::Type{BartRegressor}) = merge(default_options(), (; k = 2.0))
mlj_defaults(::Type{BartClassifier}) = merge(default_options(), (; k = 2.0), default_multiclass_options())

function mlj_model(T; options...)
    for name in keys(options)
        hasfield(T, name) || throw(ArgumentError("$(nameof(T)) has no hyperparameter $name; it has $(join(fieldnames(T), ", "))"))
    end
    values = merge(mlj_defaults(T), options)
    model = T((name === :mh_prob_steps ? Tuple(values[name]) : values[name] for name in fieldnames(T))...)
    message = MMI.clean!(model)
    isempty(message) || @warn message
    return model
end

# What the engine takes (check() of bart_options.cpp), for single numbers. The engine itself refuses the rest, such as more warm starts than burn-in.
const MLJ_RULES = (
    num_trees = (v -> v >= 1, "at least 1"), num_burn_in = (v -> v >= 0, "at least 0"), num_samples = (v -> v >= 0, "at least 0"),
    alpha = (v -> 0 <= v <= 1, "between 0 and 1"), beta = (v -> 0 <= v < Inf, "at least 0"), k = (v -> 0 < v < Inf, "positive"),
    q = (v -> 0 < v < 1, "between 0 and 1"), nu = (v -> 0 < v < Inf, "positive"), num_chains = (v -> v >= 0, "at least 0"), thin = (v -> v >= 1, "at least 1"),
    num_cuts = (v -> 0 <= v <= 1_000_000, "between 0 and 1000000"), num_warm_start = (v -> v >= 0, "at least 0"), factor_orders = (v -> v >= 0, "at least 0"),
    s_sq_y = (in((:ols, :variance)), ":ols or :variance"), multiclass_method = (in((:sequential, :probit_independent, :probit, :logit)), ":probit_independent, :probit, :logit or :sequential"),
    num_mc = (v -> v >= 1, "at least 1"),
)
function MMI.clean!(model::MljModel)
    message = ""
    for (name, (allowed, text)) in pairs(MLJ_RULES)
        hasfield(typeof(model), name) && !allowed(getfield(model, name)) || continue
        default = mlj_defaults(typeof(model))[name]
        message *= "$name must be $text, not $(getfield(model, name)): it is reset to $(repr(default)). "
        setproperty!(model, name, default)
    end
    return message
end

mlj_options(model, names) = (; (name => getfield(model, name) for name in names)...)

# ---- fitting. The fitresult is the BartModel, or for classes (; model, classes): the BartModel or BartMulticlassModel, and the classes that the training rows had, as
# values with the pool of the target, in its order. verbosity: at 2 and above, what R prints; MLJ itself logs at 1.

function MMI.fit(model::BartRegressor, verbosity::Int, X, y)
    # bart_machine() would make classes of anything else
    nonmissingtype(eltype(y)) <: Real && nonmissingtype(eltype(y)) ∉ (Bool, Union{}) ||
        throw(ArgumentError("the target of a BartRegressor must be real numbers (scitype Continuous), not $(eltype(y)); for classes there is BartClassifier"))
    fitted = bart_machine(X, y; verbose = verbosity >= 2, mlj_options(model, fieldnames(BartRegressor))...)
    summary = summary_values(fitted)
    return fitted, nothing, (; sigma = sqrt(summary.sigsq_mean), summary, var_props = get_var_props_over_chain(fitted))
end

function MMI.fit(model::BartClassifier, verbosity::Int, X, y)
    any(ismissing, y) && throw(ArgumentError("the target has missing values"))
    MMI.scitype(y) <: AbstractVector{<:MMI.Finite} ||
        throw(ArgumentError("the target of a BartClassifier must be categorical (scitype Multiclass or OrderedFactor): coerce(y, Multiclass) makes it so"))
    pool = MMI.classes(first(y))
    classes = pool[sort!(unique(MMI.int(y)))]
    length(classes) >= 2 || throw(ArgumentError("the training rows have one class only, $(first(classes)); two or more are needed"))
    labels = string.(classes)  # the engine knows classes by their texts
    allunique(labels) || throw(ArgumentError("two classes have the same text"))
    names = fieldnames(BartClassifier)
    fitted = if length(classes) == 2  # the class whose probability the model predicts is the last, MLJ's positive class
        shared = filter(!in(first.(MLJ_MULTICLASS)), names)
        bart_machine(X, string.(y); target = last(labels), verbose = verbosity >= 2, mlj_options(model, shared)...)
    else
        bart_machine_multiclass(X, string.(y); verbose = verbosity >= 2, mlj_options(model, names)...)
    end
    return (; model = fitted, classes), nothing, (; summary = summary_values(fitted), var_props = mlj_shares(fitted))
end

MMI.fitted_params(::BartRegressor, fitresult) = (; model = fitresult)
MMI.fitted_params(::BartClassifier, fitresult) = fitresult

# ---- predictions

"""
The posterior predictive distribution of a new response in every row: the mixture, with equal weights, of the normal distributions of the draws, whose means are the rows
of `means` and whose standard deviations are `sds`. The method is in the extension for Distributions, which MLJBase loads.
"""
predictive_distributions(means, sds) = error("the distributions that a BartRegressor predicts are those of Distributions.jl: load MLJ, MLJBase or Distributions first")

MMI.predict(::BartRegressor, fitresult, X) = predictive_distributions(bart_machine_get_posterior(fitresult, X), sqrt.(get_sigsqs(fitresult)))
MMI.predict_mean(::BartRegressor, fitresult, X) = predict(fitresult, X)

function MMI.predict(::BartClassifier, fitresult, X)
    fitted, classes = fitresult
    probabilities = predict(fitted, X)
    probabilities isa AbstractVector && return MMI.UnivariateFinite(classes, probabilities; augment = true)  # of the last class
    order = indexin(string.(classes), class_names(fitted))  # the engine sorts the classes by their texts
    return MMI.UnivariateFinite(classes, probabilities[:, order])
end

# ---- the importance of the columns: the shares of the splits, those of the features that come from a factor added up

mlj_shares(fitted::BartModel) = get_var_props_over_chain(fitted)
function mlj_shares(fitted::BartMulticlassModel)
    r = investigate_var_importance(fitted)
    return r.features .=> r.mean
end

"""
The column of `columns` (pairs of a name and levels, as of `training_columns`) that every feature comes from. The engine puts the columns of numbers first, then for every
factor its levels or its random orders, and then the indicators of missing values, in the same order. So the places tell, also if a column `a_b` is beside a factor `a` with a level `b`.
"""
function columns_of_features(columns, features)
    origin = Int[]
    next(name) = length(origin) < length(features) && features[length(origin) + 1] == name
    for (j, (name, levels)) in enumerate(columns)
        isempty(levels) && next(name) && push!(origin, j)
    end
    for (j, (name, levels)) in enumerate(columns)
        isempty(levels) && continue
        if next("$(name)_$(first(levels))")
            append!(origin, fill(j, length(levels)))
        else
            order = 1
            while next("$(name)_order_$order")
                push!(origin, j)
                order += 1
            end
        end
    end
    num, at = length(origin), 0
    for i in (num + 1):length(features)
        at = findnext(k -> features[i] == "M_" * features[k], 1:num, at + 1)
        push!(origin, origin[at])
    end
    return origin
end

function MMI.feature_importances(model::MljModel, fitresult, report)
    fitted = MMI.fitted_params(model, fitresult).model
    columns, shares = training_columns(fitted), mlj_shares(fitted)
    out = zeros(length(columns))
    for (j, share) in zip(columns_of_features(columns, first.(shares)), last.(shares))
        out[j] += isnan(share) ? 0.0 : share  # NaN: no tree has a split
    end
    return Symbol.(first.(columns)) .=> out
end

# ---- saving a machine: the bytes of the package's model file, and the classes, which keep their pool

MMI.save(::BartRegressor, fitresult; options...) = bytes(fitresult)
MMI.restore(model::BartRegressor, data) = BartModel(data; num_threads = model.num_threads)

MMI.save(::BartClassifier, fitresult; options...) = (; model = bytes(fitresult.model), fitresult.classes)
function MMI.restore(model::BartClassifier, data)
    classes = data.classes
    length(classes) == 2 || return (; model = BartMulticlassModel(data.model; num_threads = model.num_threads), classes)
    return (; model = set_classes!(BartModel(data.model; num_threads = model.num_threads), string.(classes)...), classes)
end

# ---- the traits, by which MLJ finds models for data. The package takes columns of real numbers and factors, each with missing values. Texts are factors for it too, but
# the scitype Textual means text to be analyzed: MLJ warns, and coerce(X, Textual => Multiclass) says what is meant.

MMI.metadata_pkg.((BartRegressor, BartClassifier); package_name = "BartMachine", package_uuid = "05a4ff2c-a511-4810-841e-f8c40fa58250",
    package_url = "https://github.com/kapelner/bartMachine", is_pure_julia = false, package_license = "MIT", is_wrapper = false)

const MLJ_INPUT = MMI.Table(Union{Missing, MMI.Continuous}, Union{Missing, MMI.Count}, Union{Missing, MMI.Finite})
MMI.metadata_model(BartRegressor; input_scitype = MLJ_INPUT, target_scitype = AbstractVector{<:MMI.Continuous}, supports_weights = false,
    supports_class_weights = false, load_path = "BartMachine.BartRegressor", human_name = "BART regressor", reports_feature_importances = true)
MMI.metadata_model(BartClassifier; input_scitype = MLJ_INPUT, target_scitype = AbstractVector{<:MMI.Finite}, supports_weights = false,
    supports_class_weights = false, load_path = "BartMachine.BartClassifier", human_name = "BART classifier", reports_feature_importances = true)

# ---- the document strings, by MLJ's standard

mlj_list(hyperparameters) = join(("- `$name = $default`: $text" for (name, _, default, text) in hyperparameters), "\n\n")
const MLJ_ALGORITHM = """
Bayesian additive regression trees (BART): the sum of many small regression trees, each kept small by a prior, whose posterior distribution is sampled by Markov chain Monte
Carlo. Chipman, H. A., George, E. I. and McCulloch, R. E. (2010), "BART: Bayesian additive regression trees", *The Annals of Applied Statistics* 4(1), 266-298. The
implementation is the C++ engine of the R package bartMachine: Kapelner, A. and Bleich, J. (2016), "bartMachine: Machine Learning with Bayesian Additive Regression Trees",
*Journal of Statistical Software* 70(4). For the same data, options and seed the model is that of [`bart_machine`](@ref), and of R."""
const MLJ_X = """
- `X`: any table of input features (eg, a `DataFrame`) whose columns have element scitype `Continuous`, `Count` or `<:Finite` (`Multiclass` or `OrderedFactor`), each
  possibly with `Missing`; check column scitypes with `schema(X)`. Numbers are taken as numbers. The order of the levels of an `OrderedFactor` is not used; to use it, coerce the
  column to `Count`. Missing values need `use_missing_data = true`."""
const MLJ_IMPORTANCES = """
- `feature_importances(mach)`: the share of the splits of the trees that is on each column of `X`; the shares of the levels of a factor are added up."""

"""
$(MMI.doc_header(BartRegressor))

$MLJ_ALGORITHM

# Training data

In MLJ or MLJBase, bind an instance `model` to data with

    mach = machine(model, X, y)

where

$MLJ_X

- `y`: the target, any `AbstractVector` whose element scitype is `Continuous`; check the scitype with `scitype(y)`.

Train the machine using `fit!(mach, rows=...)`. With `verbosity = 2` or more the engine's messages are printed. A changed hyperparameter always means a new
fit: a chain cannot be continued.

# Hyperparameters

They are the options of [`default_options`](@ref), without `response_transform`, `quantile`, `nonparametric_errors` and `error_prior`.

$(mlj_list((MLJ_SHARED..., MLJ_REGRESSION...)))

# Operations

- `predict(mach, Xnew)`: the posterior predictive distribution of a new response at every row of `Xnew`: a `MixtureModel` of Distributions.jl, with equal weights, of the
  normal distributions of all posterior draws. So it holds the uncertainty of the trees and of the noise, and need not be symmetric. It has `mean`, `quantile`, `pdf`, `rand`, ....
  Each has as many components as there are draws, about 16 kB for 1000. MLJ's measures of continuous distributions, such as `log_loss`, do not take mixtures: give `evaluate`
  and `TunedModel` a measure of the means, such as `rms`, or a function of your own.

- `predict_mean(mach, Xnew)`: the posterior means, exactly those of the package's `predict`, without making the distributions.

- `predict_median(mach, Xnew)`: the medians of the distributions.

$MLJ_IMPORTANCES

# Fitted parameters

The fields of `fitted_params(mach)` are:

- `model`: the [`BartModel`](@ref), for all functions of the package, such as `calc_credible_intervals(fitted_params(mach).model, Xnew)` and `calc_prediction_intervals`.
  `summary_values(fitted_params(mach).model; new_data = Xtest, new_y = ytest)` has the errors at rows that were not used for training.

# Report

The fields of `report(mach)` are:

- `sigma`: the square root of the posterior mean of the variance of the errors

- `summary`: the numbers of [`summary_values`](@ref): in-sample errors (`rmse`, `L1_err`, `L2_err`, `PseudoRsq`), `rhat` (the largest split R-hat of f(x) at 50 training rows), ...

- `var_props`: the share of the splits on every feature of the trees (one per level of a factor), as pairs of a name and a share

# Examples

```
using MLJ
BartRegressor = @load BartRegressor pkg=BartMachine
X, y = make_regression(200, 4; rng=1)
model = BartRegressor(num_trees=20, num_chains=2, seed=1)
mach = machine(model, X, y) |> fit!

Xnew, _ = make_regression(3, 4; rng=2)
predict_mean(mach, Xnew)

using Distributions: quantile
quantile.(predict(mach, Xnew), 0.9)
feature_importances(mach)

import BartMachine
BartMachine.calc_prediction_intervals(fitted_params(mach).model, Xnew; conf_level=0.9)
```

See also [`BartClassifier`](@ref), [`bart_machine`](@ref) and [`BartModel`](@ref).
"""
BartRegressor

"""
$(MMI.doc_header(BartClassifier))

$MLJ_ALGORITHM

Two classes are modelled through a probit link, three or more by the method `multiclass_method` ([`bart_machine_multiclass`](@ref)). What counts is the number of classes
in the training rows, not in the pool; a class that they do not have gets the probability 0.

# Training data

In MLJ or MLJBase, bind an instance `model` to data with

    mach = machine(model, X, y)

where

$MLJ_X

- `y`: the target, any `AbstractVector` whose element scitype is `<:Finite` (`Multiclass` or `OrderedFactor`); check the scitype with `scitype(y)`. The order of an
  `OrderedFactor` with three or more levels is not used by the model.

Train the machine using `fit!(mach, rows=...)`. With `verbosity = 2` or more the engine's messages are printed. A changed hyperparameter always means a new
fit: a chain cannot be continued.

# Hyperparameters

They are the options of [`default_options`](@ref), without `response_transform`, `quantile`, `nonparametric_errors`, `error_prior` and those of the variance of the errors.

$(mlj_list(MLJ_SHARED))

For three or more classes, the options of [`default_multiclass_options`](@ref), which two classes ignore:

$(mlj_list(MLJ_MULTICLASS))

# Operations

- `predict(mach, Xnew)`: the posterior means of the class probabilities at every row of `Xnew`, as `UnivariateFinite` distributions with the pool of `y`.

- `predict_mode(mach, Xnew)`: the most probable classes.

$MLJ_IMPORTANCES

# Fitted parameters

The fields of `fitted_params(mach)` are:

- `model`: the [`BartModel`](@ref) or, for three or more classes, the [`BartMulticlassModel`](@ref), for all functions of the package, such as
  `calc_credible_intervals(fitted_params(mach).model, Xnew)`. It knows the classes by their texts. `summary_values(fitted_params(mach).model; new_data = Xtest, new_y = ytest)` has the errors at
  rows that were not used for training. Of two classes it predicts the probability of the last in the order of the pool.

- `classes`: the classes of the training rows, in the order of the pool

# Report

The fields of `report(mach)` are:

- `summary`: the numbers of [`summary_values`](@ref), such as the in-sample `confusion_matrix` and, for two classes, `rhat` (the largest split R-hat of f(x) at 50 training rows)

- `var_props`: the share of the splits on every feature of the trees (one per level of a factor), as pairs of a name and a share

# Examples

```
using MLJ
BartClassifier = @load BartClassifier pkg=BartMachine
X, y = @load_iris
model = BartClassifier(num_trees=20, num_chains=2, seed=1)
mach = machine(model, X, y) |> fit!

Xnew = (sepal_length = [6.4, 5.0], sepal_width = [2.8, 3.4], petal_length = [5.6, 1.5], petal_width = [2.1, 0.2])
probs = predict(mach, Xnew)
pdf.(probs, "virginica")
predict_mode(mach, Xnew)
feature_importances(mach)
```

See also [`BartRegressor`](@ref), [`bart_machine`](@ref), [`BartModel`](@ref) and [`BartMulticlassModel`](@ref).
"""
BartClassifier
