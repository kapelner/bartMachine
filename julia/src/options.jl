# bart_options of bart.h. The test compares its size with the library's.
struct COptions
    size::Csize_t
    classification::Int32
    num_trees::Int32
    num_burn_in::Int32
    num_samples::Int32
    alpha::Cdouble
    beta::Cdouble
    k::Cdouble
    q::Cdouble
    nu::Cdouble
    mh_prob_steps::NTuple{3, Cdouble}
    num_chains::Int32
    thin::Int32
    num_cuts::Int32
    dispersed_starts::Int32
    change_any_node::Int32
    sample_k::Int32
    sparse::Int32
    num_warm_start::Int32
    factor_orders::Int32
    use_missing_data::Int32
    missing_indicators::Int32
    s_sq_y::Int32
    sig_sq_est::Cdouble
    has_seed::Int32
    seed::Int32
    cov_prior_vec::Ptr{Cdouble}
    num_interaction_groups::Int32
    interaction_group_starts::Ptr{Int32}
    interaction_columns::Ptr{Int32}
    keep_leaf_y_avg::Int32   # added in 2.3.0
    response_transform::Int32
    quantile::Cdouble        # added in 2.4.0; NaN: none
    nonparametric_errors::Int32
    error_prior_nu::Cdouble  # NaN: not given
    error_prior_q::Cdouble
    error_prior_mean_scale::Cdouble
    error_prior_max_clusters::Cdouble
    error_prior_power::Cdouble
    error_prior_concentration::Cdouble
end

function c_defaults()
    o = Ref{COptions}()
    ccall(sym(:bart_options_default), Cvoid, (Ref{COptions}, Csize_t), o, sizeof(COptions))
    return o[]
end

const FLAGS = (:dispersed_starts, :change_any_node, :keep_leaf_y_avg, :use_missing_data, :missing_indicators)
const ERROR_PRIOR = (:nu, :q, :mean_scale, :max_clusters, :power, :concentration)
const NUMBERS = (:num_trees, :num_burn_in, :num_samples, :alpha, :beta, :q, :nu, :num_chains, :thin, :num_cuts, :num_warm_start, :factor_orders)

"""
    default_options()

The options of a model with their defaults, which are the engine's. Every function that builds models takes them as keywords.

| | |
|---|---|
| `num_trees` | the number of trees whose sum is the model |
| `num_burn_in` | the first iterations of every chain, which are thrown away; large data may need more |
| `num_samples` | the posterior draws that are kept, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000 |
| `alpha`, `beta` | the prior of the trees: a node at depth d is split with probability `alpha (1 + d)^-beta` |
| `k` | how strongly the leaves are shrunk towards the middle: more for a larger `k`; `nothing`, the engine's default: 2, and 5 with a `quantile` |
| `q`, `nu` | the prior of the variance of the errors (regression): the quantile at which its estimate lies, and its degrees of freedom |
| `mh_prob_steps` | the probabilities with which the sampler tries to grow, prune and change a tree |
| `num_chains` | independent chains; 0: one per thread |
| `thin` | keep every `thin`-th iteration |
| `num_cuts` | 0: splits are at the values of the data; otherwise at so many evenly spaced values |
| `dispersed_starts` | start the chains at trees drawn from the prior |
| `change_any_node` | let the CHANGE step choose any split, not only those right above leaves |
| `sample_k` | give `k` a prior and sample it: `true`, `false` (keep `k` fixed), or `nothing`, the engine's default, which samples it for classification only |
| `sparse` | Linero's prior for many predictors of which few matter: `true`, `false`, or `nothing`, the default of the model: on, but off for [`bart_machine_causal`](@ref), whose small average effects it shrinks |
| `num_warm_start` | so many of the first iterations grow whole trees at once |
| `factor_orders` | 0: an indicator per level of a factor; otherwise a factor becomes so many random orders of its levels |
| `use_missing_data` | let the trees send missing values left or right; without it missing values are an error |
| `missing_indicators` | also let the trees split on whether a value is missing |
| `s_sq_y` | what sigma^2 is estimated with (regression). `:ols`: the mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response; `:ols_df`: the squared residuals of a linear regression divided by its degrees of freedom; `:variance`: the variance of the response |
| `sig_sq_est` | an estimate of sigma^2 to use instead; `nothing`: compute it |
| `seed` | the seed of the random numbers; `nothing`: a different model every time |
| `cov_prior_vec` | how often each column of the data is tried for splits, relative to the others; `nothing`: equally |
| `interaction_constraints` | groups of names of columns (or numbers, from 1) that may interact, such as `[["x1"], ["x2", "x3"]]`; empty: all may |
| `keep_leaf_y_avg` | the kept trees also hold the average response of the training rows in every leaf; it changes no draw, and the model file never holds them |
| `response_transform` | `:none`, or `:log`: a regression of log(y), y > 0, whose predictions, intervals and errors of [`k_fold_cv`](@ref) are on the scale of y; for [`bart_machine`](@ref), [`bart_machine_extended`](@ref), [`bart_machine_cv`](@ref) and [`k_fold_cv`](@ref), and an error elsewhere |
| `quantile` | a probability strictly between 0 and 1: a regression of that quantile of y instead of its mean, such as 0.5 for the median (quantile BART); `nothing`: the mean. For [`bart_machine`](@ref), [`bart_machine_extended`](@ref) and [`k_fold_cv`](@ref), whose errors are then the check loss, and an error elsewhere. Not to be confused with `q` |
| `nonparametric_errors` | the errors of a regression are a Dirichlet-process mixture of normals, estimated with the trees, instead of normal; for [`bart_machine`](@ref) and [`bart_machine_extended`](@ref), with `linear_covariates` or without, and an error elsewhere; see [`get_error_density`](@ref) |
| `error_prior` | with `nonparametric_errors`, any of the parts of its prior, such as `(nu = 3, q = 0.9)`: `nu` (10, above 2), `q` (0.95), `mean_scale` (10), `max_clusters` (a tenth of the number of rows, rounded down, at least 2), `power` (0.5) and `concentration` (sampled unless it is given); `nothing`: those defaults |
| `num_threads` | the threads to use; by default all of the machine (`Sys.CPU_THREADS`). They are the engine's own, not Julia's. |

The names are those of the R package bartMachine, whose help says more.

With a `seed` *and* `num_chains` a model is the same on every machine and for every number of threads. Without `num_chains` there is a chain per
thread, so the model depends on their number.
"""
default_options() = options_of(c_defaults())

# The options of C as those of the package
function options_of(c::COptions)
    return (;
        (name => getfield(c, name) for name in NUMBERS)...,
        mh_prob_steps = c.mh_prob_steps,
        (name => getfield(c, name) != 0 for name in FLAGS)...,
        sample_k = c.sample_k < 0 ? nothing : c.sample_k != 0,
        sparse = c.sparse < 0 ? nothing : c.sparse != 0,
        s_sq_y = (:ols, :variance, :ols_df)[c.s_sq_y + 1],
        response_transform = c.response_transform == 1 ? :log : :none,
        k = isnan(c.k) ? nothing : c.k,
        quantile = isnan(c.quantile) ? nothing : c.quantile,
        nonparametric_errors = c.nonparametric_errors != 0,
        error_prior = nothing,
        sig_sq_est = isnan(c.sig_sq_est) ? nothing : c.sig_sq_est,
        seed = c.has_seed != 0 ? c.seed : nothing,
        cov_prior_vec = nothing,
        interaction_constraints = Vector{String}[],
        num_threads = Sys.CPU_THREADS,
    )
end

"The options with what the user changed, checked for names that do not exist"
function merged(changes)
    defaults = default_options()
    for name in keys(changes)
        haskey(defaults, name) || throw(ArgumentError("there is no option $name; see default_options()"))
    end
    return merge(defaults, changes)
end

# NaN is C's "none", so it is no quantile here
quantile_option(v) = v === nothing ? NaN : isnan(v) ? throw(ArgumentError("quantile must be strictly between 0 and 1.")) : v
int32(name, v) = v isa Integer && typemin(Int32) <= v <= typemax(Int32) ? Int32(v) : throw(ArgumentError("$name must be an integer that fits into 32 bits"))

# The parts of error_prior in the order of C; NaN: not given
function error_prior_parts(given)
    given === nothing && return ntuple(_ -> NaN, length(ERROR_PRIOR))
    given isa Union{NamedTuple, AbstractDict} || throw(ArgumentError("error_prior must be the parts of the prior by name, such as (nu = 3, q = 0.9)"))
    parts = Dict(Symbol(name) => value for (name, value) in pairs(given))
    for (name, value) in parts
        name in ERROR_PRIOR || throw(ArgumentError("error_prior has some of the parts $(join(ERROR_PRIOR, ", ")); it has $name"))
        value isa Real && isfinite(value) || throw(ArgumentError("error_prior: $name must be a finite number"))
    end
    return map(name -> Float64(get(parts, name, NaN)), ERROR_PRIOR)
end

# The position of a column that an interaction group has: its name, which is the covariate if the model adds a column of that name too, or its number, those of the added columns after the data's
member(data::Data, name, added) = position(data, name, added)
function member(data::Data, j::Integer, added)
    1 <= j <= length(data.columns) + length(added) || throw(ArgumentError("interaction_constraints: there is no column $j"))
    return Int(j)
end

"""
Calls `f(options, num_threads)` with the options of C for a model of `data`. `added`: the columns that a model built on the fits adds after those
of the data, which interaction groups may name.
"""
function with_options(f, o::NamedTuple, data::Data, classification::Bool; added = String[])
    weights = o.cov_prior_vec === nothing ? Float64[] : convert(Vector{Float64}, o.cov_prior_vec)
    o.cov_prior_vec === nothing || length(weights) == length(data.columns) ||
        throw(ArgumentError("cov_prior_vec has $(length(weights)) weights for $(length(data.columns)) columns"))
    starts, members = Int32[0], Int32[]
    for group in o.interaction_constraints
        group isa Union{AbstractString, Symbol} && throw(ArgumentError("interaction_constraints must be groups of names, such as [[\"x1\"], [\"x2\", \"x3\"]]"))
        append!(members, (member(data, column, added) - 1 for column in group))
        push!(starts, length(members))
    end
    o.s_sq_y in (:ols, :ols_df, :variance) || throw(ArgumentError("s_sq_y must be :ols, :ols_df or :variance"))
    o.response_transform in (:none, :log) || throw(ArgumentError("response_transform must be :none or :log"))
    length(o.mh_prob_steps) == 3 || throw(ArgumentError("mh_prob_steps must have three probabilities"))
    isempty(members) && push!(members, 0)  # never NULL, which C would refuse
    d = c_defaults()
    GC.@preserve weights starts members begin
        c = COptions(
            d.size, classification, int32(:num_trees, o.num_trees), int32(:num_burn_in, o.num_burn_in), int32(:num_samples, o.num_samples),
            o.alpha, o.beta, o.k === nothing ? NaN : o.k, o.q, o.nu, Tuple(Float64.(collect(o.mh_prob_steps))), int32(:num_chains, o.num_chains), int32(:thin, o.thin),
            int32(:num_cuts, o.num_cuts), o.dispersed_starts, o.change_any_node, o.sample_k === nothing ? d.sample_k : Int32(o.sample_k), o.sparse === nothing ? d.sparse : Int32(o.sparse), int32(:num_warm_start, o.num_warm_start),
            int32(:factor_orders, o.factor_orders), o.use_missing_data, o.missing_indicators, o.s_sq_y === :variance ? 1 : o.s_sq_y === :ols_df ? 2 : 0,
            o.sig_sq_est === nothing ? NaN : o.sig_sq_est, o.seed !== nothing, o.seed === nothing ? 0 : int32(:seed, o.seed),
            o.cov_prior_vec === nothing ? C_NULL : pointer(weights), length(starts) - 1,
            length(starts) == 1 ? C_NULL : pointer(starts), length(starts) == 1 ? C_NULL : pointer(members), o.keep_leaf_y_avg, o.response_transform === :log,
            quantile_option(o.quantile), o.nonparametric_errors, error_prior_parts(o.error_prior)...,
        )
        f(Ref(c), int32(:num_threads, o.num_threads))
    end
end

# bart_extended_options of bart.h (extended.jl), here because the types of a ccall must be known where it is written. The test compares its size with the library's.
struct CExtendedOptions
    size::Csize_t
    linear_covariates::Ptr{Ptr{UInt8}}
    num_linear_covariates::Int32
    random_intercepts::Ptr{UInt8}
    y_upper::Ptr{Cdouble}
    heteroskedastic::Int32
    num_variance_trees::Int32
    ordinal_link::Int32
    prob_rule::Cdouble
    variance_prior_sd::Cdouble
end
