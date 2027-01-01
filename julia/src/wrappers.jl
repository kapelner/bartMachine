# The models built on the existing fits (bartMachine 2.3.0): causal effects, survival, competing risks, recurrent events, hurdle models and counts, as R's
# bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(), bart_machine_hurdle() and bart_machine_count().

# bart_wrapper_options of bart.h. The test compares its size with the library's.
struct CWrapperOptions
    size::Csize_t
    conf_level::Cdouble
    added_weights::Ptr{Cdouble}
    num_added_weights::Int32
    binary::Int32
    propensity::Int32
    propensity_scores::Ptr{Cdouble}
    overlap_chisq::Int32
    overlap_cut::Cdouble
    exclude_flagged::Int32
    event_level::Ptr{UInt8}
    num_time_points::Int32
    log_transform::Int32
    negative_binomial::Int32
    exposure::Ptr{Cdouble}
    prior_sd::Cdouble
    dispersion_prior::NTuple{2, Cdouble}
    sparse_covariates_only::Int32
end

function c_wrapper_defaults()
    w = Ref{CWrapperOptions}()
    ccall(sym(:bart_wrapper_options_default), Cvoid, (Ref{CWrapperOptions}, Csize_t), w, sizeof(CWrapperOptions))
    return w[]
end

const KINDS = Dict(1 => :regression, 2 => :classification, 10 => :causal, 11 => :survival, 12 => :competing_risks, 13 => :recurrent, 14 => :hurdle, 15 => :count)
const COUNT_FAMILIES = (:poisson, :negative_binomial)

"""
    default_wrapper_options()

The options of the models built on the fits, besides those of [`default_options`](@ref), with the engine's defaults. The functions that build these
models take both as keywords.

| | |
|---|---|
| `conf_level` | the level of the intervals computed at fitting time (as R's) |
| `added_weights` | `nothing`, or a prior weight per column the model adds (needs `cov_prior_vec`): causal `treatment` and, with a propensity score, `propensity_score`; survival and competing risks `time`; recurrent `time`, `num_previous`, `time_since`; hurdle none. `interaction_constraints` may name these columns too, or number them after those of the data. |
| `binary` | causal: the response is 0/1 and the effects are differences of probabilities |
| `propensity` | causal: `true` (a model of the treatment estimates the propensity scores), `false` (none), or the scores, one per row |
| `overlap_rule`, `overlap_cut` | causal: `:sd` or `:chisq`, and its cut (`nothing`: 1 for `:sd`, 0.05 for `:chisq`) |
| `exclude_flagged` | causal: leave the rows without overlap out of the average effects |
| `sparse_covariates_only` | causal: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each. For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with `sparse = false` or `added_weights` |
| `event_level` | causal: for display, the level of a binary response coded 1 (`nothing`: none) |
| `num_time_points` | survival, competing risks, recurrent events: the times of the grid; 0: every distinct time |
| `log_transform` | hurdle: the positive part on the log scale |
| `family` | counts: `:poisson` or `:negative_binomial`, for counts that vary more (the variance is mean + mean^2 / kappa) |
| `exposure` | counts: `nothing` (1 each), or a positive number per row, the time or the population that the counts are of |
| `prior_sd` | counts: the prior standard deviation of the logarithm of the rate (`nothing`: from the counts and `k`) |
| `dispersion_prior` | negative binomial counts: two positive numbers `a` and `b`, kappa / (1 + kappa) ~ Beta(a, b) |
"""
function default_wrapper_options()
    w = c_wrapper_defaults()
    return (;
        conf_level = w.conf_level, added_weights = nothing, binary = w.binary != 0, propensity = w.propensity != 0,
        overlap_rule = w.overlap_chisq != 0 ? :chisq : :sd, overlap_cut = isnan(w.overlap_cut) ? nothing : w.overlap_cut,
        exclude_flagged = w.exclude_flagged != 0, event_level = nothing, num_time_points = Int(w.num_time_points), log_transform = w.log_transform != 0,
        family = COUNT_FAMILIES[w.negative_binomial + 1], exposure = nothing, prior_sd = isnan(w.prior_sd) ? nothing : w.prior_sd, dispersion_prior = w.dispersion_prior,
        sparse_covariates_only = w.sparse_covariates_only != 0,
    )
end

# The keywords split into the options of the forests and those of the model
function split_options(changes)
    defaults, wrapper = default_options(), default_wrapper_options()
    for name in keys(changes)
        haskey(defaults, name) || haskey(wrapper, name) ||
            throw(ArgumentError("there is no option $name; see default_options() and default_wrapper_options()"))
    end
    pick(d) = merge(d, (; (k => v for (k, v) in pairs(changes) if haskey(d, k))...))
    return pick(defaults), pick(wrapper)
end

"Calls `f(wrapper_options)` with the options of C."
function with_wrapper_options(f, w::NamedTuple)
    weights = w.added_weights === nothing ? Float64[] : convert(Vector{Float64}, w.added_weights)
    w.propensity isa Union{Bool, AbstractVector{<:Real}} || throw(ArgumentError("propensity must be true, false or the propensity scores of the rows"))
    scores = w.propensity isa Bool ? Float64[] : convert(Vector{Float64}, w.propensity)
    mode = w.propensity isa Bool ? Int32(w.propensity) : Int32(2)  # none, estimated or given
    w.overlap_rule in (:sd, :chisq) || throw(ArgumentError("overlap_rule must be :sd or :chisq"))
    level = w.event_level === nothing ? "" : String(w.event_level)
    w.family in COUNT_FAMILIES || throw(ArgumentError("family must be :poisson or :negative_binomial"))
    length(w.dispersion_prior) == 2 || throw(ArgumentError("dispersion_prior must be two positive numbers"))
    w.prior_sd === nothing || w.prior_sd > 0 || throw(ArgumentError("prior_sd must be a positive number"))
    exposure = w.exposure === nothing ? Float64[] : convert(Vector{Float64}, w.exposure)
    held = isempty(weights) ? Float64[0] : weights  # an empty list is a list of the wrong length, not none
    d = c_wrapper_defaults()
    GC.@preserve held scores level exposure begin
        c = CWrapperOptions(
            d.size, w.conf_level, w.added_weights === nothing ? C_NULL : pointer(held), length(weights),
            w.binary, mode, mode == 2 ? pointer(scores) : C_NULL,
            w.overlap_rule === :chisq, w.overlap_cut === nothing ? NaN : w.overlap_cut, w.exclude_flagged,
            w.event_level === nothing ? C_NULL : pointer(level), int32(:num_time_points, w.num_time_points), w.log_transform,
            w.family === :negative_binomial, w.exposure === nothing ? C_NULL : pointer(exposure), w.prior_sd === nothing ? NaN : w.prior_sd,
            (Float64(w.dispersion_prior[1]), Float64(w.dispersion_prior[2])), w.sparse_covariates_only,
        )
        f(Ref(c))
    end
end

"""
    BartWrapperModel

A model built on the fits: causal effects, survival, competing risks, recurrent events, a hurdle model or counts; [`kind`](@ref) says which. Make one with
[`bart_machine_causal`](@ref), [`bart_machine_survival`](@ref), [`bart_machine_competing_risks`](@ref), [`bart_machine_recurrent`](@ref), [`bart_machine_hurdle`](@ref) or [`bart_machine_count`](@ref), or read one with
[`bart_machine_load`](@ref), `read(path, BartWrapperModel)` or `BartWrapperModel(bytes)`. A function of another kind throws an `ArgumentError`. The garbage
collector frees it; `close(model)` does so at once.
"""
mutable struct BartWrapperModel
    pointer::Ptr{Cvoid}
    num_threads::Int
    function BartWrapperModel(pointer::Ptr{Cvoid}, num_threads)
        pointer == C_NULL && error("bartMachine: the engine gave no model")
        return finalizer(close, new(pointer, num_threads))
    end
end

function Base.close(model::BartWrapperModel)
    pointer, model.pointer = model.pointer, C_NULL
    ccall(sym(:bart_wrapper_free), Cvoid, (Ptr{Cvoid},), pointer)
    return nothing
end
Base.isopen(model::BartWrapperModel) = model.pointer != C_NULL
function handle(model::BartWrapperModel)
    isopen(model) || throw(ArgumentError("the model is closed"))
    return model.pointer
end

# A model that was just built, of bart_machine_bcf() too, with the engine's warning if one of its covariates has another name in the trees: that of a column that the model adds
function with_fit_warning(model)
    GC.@preserve model show_warning(engine_text((buffer, size) -> ccall(sym(fit_warning_name(model)), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), buffer, size)))
    return model
end
fit_warning_name(::BartWrapperModel) = :bart_wrapper_fit_warning

Data(X, model::BartWrapperModel) = as_in_training(Data(X), model)

# f(table, options, wrapper_options, threads) gives the two functions of @both
function fit_wrapper(f, X, kind::Symbol, progress, stop, wait::Bool, options)
    check_background(wait, progress, stop)
    o, w = split_options(options)
    data = Data(X)
    added = kind === :causal ? (w.propensity === false ? ["treatment"] : ["treatment", "propensity_score"]) :
            kind in (:survival, :competing_risks) ? ["time"] : kind === :recurrent ? ["time", "num_previous", "time_since"] : String[]
    made = nothing
    with_table(data) do table
        with_options(o, data, false; added) do c, threads
            with_wrapper_options(w) do cw
                made = fit_or_start(f(table, c, cw, threads)..., pointer -> with_fit_warning(BartWrapperModel(pointer, o.num_threads)), wait, progress, stop)
            end
        end
    end
    return made
end

function rows(name, values, X)
    n = Data(X).num_rows
    length(values) == n || throw(ArgumentError("$name has $(length(values)) rows and the data have $n"))
end

"""
    bart_machine_causal(X, treatment, y; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

Individual and average treatment effects (R's `bart_machine_causal()`): `treatment` is 0 or 1 (or `false`, `true`) per row, `y` the response (0 or 1
with `binary = true`). `options`: those of [`default_options`](@ref) (`sparse` is off here unless it is given) and [`default_wrapper_options`](@ref). `progress` and `stop` as for
[`bart_machine`](@ref). A covariate of numbers with the name of a column that the model adds (`treatment`, `propensity_score`) is called `x_<name>` in the trees, with a warning; new data keep the
name, and `interaction_constraints` name the covariate by it, the added column by its number. The same of `time`, `num_previous` and `time_since` in the models below. `verbose` is accepted here and by the other models built on the fits, as by `bart_machine`, but R prints nothing when it builds them.
So is `wait`: `false` returns a [`BartMachineBuild`](@ref) at once, without `progress` and `stop`.
"""
function bart_machine_causal(X, treatment::AbstractVector, y::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    t, y = Float64.(treatment), Float64.(y)
    rows("treatment", t, X)
    rows("y", y, X)
    return fit_wrapper(X, :causal, progress, stop, wait, options) do table, c, cw, threads
        @both(:bart_fit_causal, (Ptr{Cvoid}, Ptr{Float64}, Ptr{Float64}, Ref{COptions}, Ref{CWrapperOptions}, Int32), table, t, y, c, cw, threads)
    end
end

"""
    bart_machine_survival(X, time, event; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

Survival (R's `bart_machine_survival()`): `time` positive, `event` 1 (or `true`) for an event and 0 for censoring. See [`bart_machine_causal`](@ref) for the
other arguments; `num_time_points` sets the grid.
"""
function bart_machine_survival(X, time::AbstractVector, event::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    all(e -> e == 0 || e == 1, event) || throw(ArgumentError("the events of survival are 0 (censored) or 1; use bart_machine_competing_risks for several causes"))
    return fit_events(X, time, event, :survival, progress, stop, wait, options)
end

"""
    bart_machine_competing_risks(X, time, cause; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

Competing risks (R's `bart_machine_competing_risks()`): `time` positive, `cause` 0 for censoring and 1, ..., C for the cause, each of which must
occur (C at least 2).
"""
function bart_machine_competing_risks(X, time::AbstractVector, cause::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    any(>(1), cause) || throw(ArgumentError("competing risks need at least two causes (1 and 2); use bart_machine_survival for one"))
    return fit_events(X, time, cause, :competing_risks, progress, stop, wait, options)
end

function fit_events(X, time, event, kind, progress, stop, wait, options)
    time, event = Float64.(time), Int32.(event)
    rows("time", time, X)
    rows("the events", event, X)
    return fit_wrapper(X, kind, progress, stop, wait, options) do table, c, cw, threads
        @both(:bart_fit_events, (Ptr{Cvoid}, Ptr{Float64}, Ptr{Int32}, Ref{COptions}, Ref{CWrapperOptions}, Int32), table, time, event, c, cw, threads)
    end
end

# Event histories in C's form: subject i's times are times[offsets[i] + 1 : offsets[i + 1]]
function histories(event_times, end_time, X)
    n = Data(X).num_rows
    length(event_times) == n && length(end_time) == n ||
        throw(ArgumentError("there are $(length(event_times)) histories and $(length(end_time)) end times for $n rows"))
    offsets = Int32[0; cumsum(Int32[length(h) for h in event_times])]
    return offsets, Float64[t for h in event_times for t in h], Float64.(end_time)
end

"""
    bart_machine_recurrent(X, event_times, end_time; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

Recurrent events (R's `bart_machine_recurrent()`): `event_times[i]` are the event times of subject `i` (a vector, possibly empty), increasing and not
after `end_time[i]`, the end of its follow-up.
"""
function bart_machine_recurrent(X, event_times::AbstractVector, end_time::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    offsets, times, ends = histories(event_times, end_time, X)
    return fit_wrapper(X, :recurrent, progress, stop, wait, options) do table, c, cw, threads
        @both(:bart_fit_recurrent, (Ptr{Cvoid}, Ptr{Int32}, Ptr{Float64}, Ptr{Float64}, Ref{COptions}, Ref{CWrapperOptions}, Int32), table, offsets, times, ends, c, cw, threads)
    end
end

"""
    bart_machine_hurdle(X, y; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

A hurdle model (R's `bart_machine_hurdle()`) of `y`, which is not negative, with zeros and at least 5 positive values.
"""
function bart_machine_hurdle(X, y::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    y = Float64.(y)
    rows("y", y, X)
    return fit_wrapper(X, :hurdle, progress, stop, wait, options) do table, c, cw, threads
        @both(:bart_fit_hurdle, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CWrapperOptions}, Int32), table, y, c, cw, threads)
    end
end

"""
    bart_machine_count(X, y; family = :poisson, exposure = nothing, prior_sd = nothing, dispersion_prior = (5, 3), progress = nothing, stop = nothing, verbose = false, wait = true, options...)

Regression of counts with log-linear BART (Murray 2021; R's `bart_machine_count()`): `y` has whole numbers, not negative and not all 0. The logarithm of the rate is a
sum of trees; the mean of a row is its `exposure` times its rate. Of the other options ([`default_wrapper_options`](@ref) has those of counts), `sample_k = true`,
`num_warm_start`, `dispersed_starts` and those of the error variance (`q`, `nu`, `s_sq_y`, `sig_sq_est`) are errors: a count model does not have them.
"""
function bart_machine_count(X, y::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    y = Float64.(y)
    rows("y", y, X)
    exposure = get(options, :exposure, nothing)
    exposure === nothing || rows("exposure", exposure, X)
    return fit_wrapper(X, :count, progress, stop, wait, options) do table, c, cw, threads
        @both(:bart_fit_count, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Ref{CWrapperOptions}, Int32), table, y, c, cw, threads)
    end
end

# ---- results

# One result: texts, or numbers as a vector or a matrix
function one_result(r::Ptr{Cvoid}, i::Integer)
    count = Int(ccall(sym(:bart_results_num_texts), Int64, (Ptr{Cvoid}, Int32), r, i))
    count > 0 && return String[unsafe_string(ccall(sym(:bart_results_text), Cstring, (Ptr{Cvoid}, Int32, Int64), r, i, j)) for j in 0:(count - 1)]
    n = Int(ccall(sym(:bart_results_length), Int64, (Ptr{Cvoid}, Int32), r, i))
    v = n == 0 ? Float64[] : copy(unsafe_wrap(Array, ccall(sym(:bart_results_values), Ptr{Float64}, (Ptr{Cvoid}, Int32), r, i), n))
    ccall(sym(:bart_results_num_dims), Int32, (Ptr{Cvoid}, Int32), r, i) == 2 || return v
    return reshape(v, (Int(ccall(sym(:bart_results_dim), Int64, (Ptr{Cvoid}, Int32, Int32), r, i, d)) for d in 0:1)...)
end

# Copies and frees results of the engine: a NamedTuple of vectors and matrices, by R's names
function take_results(r::Ptr{Cvoid})
    try
        names, values = Symbol[], Any[]
        for i in 0:(ccall(sym(:bart_results_count), Int32, (Ptr{Cvoid},), r) - 1)
            push!(names, Symbol(unsafe_string(ccall(sym(:bart_results_name), Cstring, (Ptr{Cvoid}, Int32), r, i))))
            push!(values, one_result(r, i))
        end
        return NamedTuple{Tuple(names)}(Tuple(values))
    finally
        ccall(sym(:bart_results_free), Cvoid, (Ptr{Cvoid},), r)
    end
end

# The results of the engine and what f(r) makes of them first; frees them, also when f fails
function results_after(f, r::Ptr{Cvoid})
    made = try
        f(r)
    catch
        ccall(sym(:bart_results_free), Cvoid, (Ptr{Cvoid},), r)
        rethrow()
    end
    return take_results(r), made
end

# The C function of the warning about new data for a kind of model
warning_name(::BartWrapperModel) = :bart_wrapper_new_data_warning

# The results that f(model, num_threads, out) puts into out. new_data: with verbose = true, the tables of new covariates, about whose unknown features R warns
function results(f, model; new_data = ())
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model begin
        m = handle(model)
        foreach(table -> warn_new_data(warning_name(model), m, table), new_data)
        engine() do _, _
            f(m, int32(:num_threads, model.num_threads), out)
        end
    end
    return take_results(out[])
end

"""
    summary_values(model::BartWrapperModel)

What R's `print()` and `\$estimates` show, which the file holds besides the forests, as a `NamedTuple` by R's names: for causal effects `estimates`
(3 × 4: ATE, ATT, ATC by mean, sd, lower, upper), `ate_draws`, ...; for the others the grid `times` and counts. For counts `base_rate` (the overall
rate), `prior_sd` (as used), `dispersion` (the draws of kappa, none for Poisson) and, negative binomial, `dispersion_mean`, `dispersion_lower`, `dispersion_upper`.
"""
summary_values(model::BartWrapperModel) = results(model) do m, _, out
    ccall(sym(:bart_wrapper_summary), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out)
end

"""
    summary(model::BartWrapperModel)

R's `print()` of the model (and `summary()` of a causal one), line for line. The REPL shows it for a model, as R prints one (`show` with
`MIME"text/plain"`); `print(model)` and `show(io, model)` give one line. [`summary_values`](@ref) gives the numbers.
"""
Base.summary(model::BartWrapperModel) = kind_text(:bart_wrapper_summary_text, model)

# The text that the C function `name`(model, buffer, size) writes
function kind_text(name::Symbol, model)
    size = Ref{Csize_t}(0)
    function call(buffer)
        GC.@preserve model buffer begin
            engine((_, _) -> ccall(sym(name), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), buffer, size))
        end
    end
    call(C_NULL)
    text = Vector{UInt8}(undef, size[])
    call(text)
    return String(text[1:end-1])  # without the null at the end
end

"""
    fit_results(model::BartWrapperModel)

What only fitting gives, at the training rows (causal: `cate_draws`, `cate_mean`, ...; survival and recurrent events: the person-time records, whose
`record_subject` is the row of the subject from 1 and `record_time` the position in the grid of times from 1; negative binomial counts: `dispersion_trace`,
kappa in every iteration of every chain); empty for a model read from a file.
"""
fit_results(model::BartWrapperModel) = subjects_from_one(results(model) do m, _, out
    ccall(sym(:bart_wrapper_fit_results), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), m, out)
end)

# The engine numbers the subjects of the person-time records from 0, Julia from 1 (record_time is already a position from 1 in the grid)
subjects_from_one(r::NamedTuple) = haskey(r, :record_subject) ? merge(r, (record_subject = r.record_subject .+ 1,)) : r

"""
    predict(model::BartWrapperModel, X; conf_level = 0.95, verbose = false, ...)
    predict(model::BartWrapperModel, X, event_times, end_time; conf_level = 0.95, verbose = false)

What R's `predict()` gives for a model of this [`kind`](@ref) at the rows of `X`, as a `NamedTuple`. A keyword that is not of the kind is an error.

- Causal effects: `cate_draws` (rows × draws), `cate_mean`, `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`. The keyword
  `new_propensity`: the propensity scores of the rows, if the model was given scores (and only then).
- Survival and competing risks: the curves on the grid of times (`survival_mean` is times × rows, ...), the restricted mean survival time up to the keyword
  `rmst_horizon` (`nothing`: the last time of the grid), median survival times (`Inf` where the curve never reaches 1/2) and their summaries.
- Recurrent events, for new subjects with their histories `event_times` and `end_time` (as for [`bart_machine_recurrent`](@ref)): the person-time records
  (`record_subject`, the row of `X` from 1, `record_time`, the position in the grid from 1, ...), the intensity and its cumulative sum per record, and
  the expected number of events per subject (`expected_mean`, ...).
- Hurdle models: `mean`, `sd`, `lower`, `upper` of E(y | x), the predictive interval `pi_lower`, `pi_upper`, `prob_zero`, `positive_mean` and, with the
  keyword `keep_draws = true`, `mean_draws` and `predictive_draws` (rows × draws). The keyword `seed` of the predictive draws: `nothing` for the model's (a
  fresh one if it has none).
- Counts: `mean`, `sd`, `lower`, `upper` of the expected count, `pi_lower`, `pi_upper`, the prediction interval of a new count (of its exact predictive
  distribution; whole numbers, so it covers at least `conf_level`), `prob_zero`, the probability that it is 0, and, with `keep_draws = true`, `mean_draws` (rows × draws).
  The keyword `exposure`: a positive number per row or one for all (`nothing`: 1, so that the expected count is the rate). `conf_level` is by default that of the fit.
"""
function StatsAPI.predict(model::BartWrapperModel, X; conf_level::Union{Real, Nothing} = nothing, verbose::Bool = false, options...)
    k = kind(model)
    k === :recurrent && throw(ArgumentError("a model of recurrent events needs the histories: predict(model, X, event_times, end_time)"))
    known = k === :causal ? (:new_propensity,) : k === :hurdle ? (:seed, :keep_draws) : k === :count ? (:exposure, :keep_draws) : (:rmst_horizon,)
    for name in keys(options)
        name in known || throw(ArgumentError("predict of a $k model has no keyword $name; it has conf_level, verbose, $(join(known, ", "))"))
    end
    f = k === :causal ? predict_causal : k === :hurdle ? predict_hurdle : k === :count ? predict_count : predict_survival
    level = conf_level !== nothing ? conf_level : k === :count ? only(summary_values(model).conf_level) : 0.95
    return f(model, X; conf_level = level, verbose, options...)
end

function predict_causal(model::BartWrapperModel, X; new_propensity = nothing, conf_level::Real = 0.95, verbose::Bool = false)
    data = Data(X, model)
    scores = new_propensity === nothing ? nothing : Float64.(new_propensity)
    scores === nothing || rows("the propensity scores", scores, data)
    with_table(data) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_wrapper_causal_effects), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                m, table, scores === nothing ? C_NULL : scores, conf_level, threads, out)
        end
    end
end

function predict_survival(model::BartWrapperModel, X; rmst_horizon = nothing, conf_level::Real = 0.95, verbose::Bool = false)
    with_table(Data(X, model)) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_wrapper_event_curves), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Cdouble, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                m, table, rmst_horizon === nothing ? NaN : rmst_horizon, conf_level, threads, out)
        end
    end
end

function predict_hurdle(model::BartWrapperModel, X; conf_level::Real = 0.95, seed = nothing, keep_draws::Bool = false, verbose::Bool = false)
    s = seed === nothing ? C_NULL : Ref{Int32}(int32(:seed, seed))
    with_table(Data(X, model)) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_wrapper_hurdle), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Cdouble, Ptr{Int32}, Int32, Int32, Ref{Ptr{Cvoid}}),
                m, table, conf_level, s, keep_draws, threads, out)
        end
    end
end

function predict_count(model::BartWrapperModel, X; conf_level::Real, exposure = nothing, keep_draws::Bool = false, verbose::Bool = false)
    data = Data(X, model)
    e = exposure === nothing ? nothing : exposure isa Real ? fill(Float64(exposure), data.num_rows) : Float64.(exposure)
    e === nothing || rows("exposure", e, data)
    with_table(data) do table
        results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_wrapper_count), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Float64}, Cdouble, Int32, Int32, Ref{Ptr{Cvoid}}),
                m, table, e === nothing ? C_NULL : e, conf_level, keep_draws, threads, out)
        end
    end
end

function StatsAPI.predict(model::BartWrapperModel, X, event_times::AbstractVector, end_time::AbstractVector; conf_level::Real = 0.95, verbose::Bool = false)
    data = Data(X, model)
    offsets, times, ends = histories(event_times, end_time, data)
    with_table(data) do table
        subjects_from_one(results(model; new_data = verbose ? (table,) : ()) do m, threads, out
            ccall(sym(:bart_wrapper_recurrent), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Int32}, Ptr{Float64}, Ptr{Float64}, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                m, table, offsets, times, ends, conf_level, threads, out)
        end)
    end
end

"""
    bart_machine_hazard_ratio(model, new_data_1, new_data_0; event = 1, conf_level = 0.95, verbose = false)

Survival and competing risks: the ratio of the average hazards of `event` over the rows of `new_data_1` and over those of `new_data_0` at each time of the grid and
of their sums (last): `mean`, `median`, `lower`, `upper`.
"""
function bart_machine_hazard_ratio(model::BartWrapperModel, new_data_1, new_data_0; event::Integer = 1, conf_level::Real = 0.95, verbose::Bool = false)
    with_table(Data(new_data_1, model)) do t1
        with_table(Data(new_data_0, model)) do t0
            results(model; new_data = verbose ? (t1, t0) : ()) do m, threads, out
                ccall(sym(:bart_wrapper_hazard_ratio), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Cvoid}, Int32, Cdouble, Int32, Ref{Ptr{Cvoid}}),
                    m, t1, t0, int32(:event, event), conf_level, threads, out)
            end
        end
    end
end

# ---- what it is

wnumber(model::BartWrapperModel, name::Symbol) = GC.@preserve model Int(ccall(sym(name), Int32, (Ptr{Cvoid},), handle(model)))
wnumber(model::BartWrapperModel, name::Symbol, i) = GC.@preserve model Int(ccall(sym(name), Int32, (Ptr{Cvoid}, Int32), handle(model), i))
wtext(model::BartWrapperModel, name::Symbol, i) =
    GC.@preserve model unsafe_string(ccall(sym(name), Cstring, (Ptr{Cvoid}, Int32), handle(model), i))
wtext(model::BartWrapperModel, name::Symbol, i, j) =
    GC.@preserve model unsafe_string(ccall(sym(name), Cstring, (Ptr{Cvoid}, Int32, Int32), handle(model), i, j))

"The kind of a model: `:regression`, `:classification`, `:causal`, `:survival`, `:competing_risks`, `:recurrent`, `:hurdle`, `:count`, `:multiclass_sequential`, `:multiclass_probit_independent`, `:multiclass_probit`, `:multiclass_logit`, `:linear_part`, `:random_intercepts`, `:ordinal`, `:heteroskedastic`, `:censored`, `:log_response`, `:quantile`, `:nonparametric_errors` or `:bcf`."
kind(model::BartWrapperModel) = KINDS[wnumber(model, :bart_wrapper_kind)]
kind(model::BartModel) = is_classification(model) ? :classification : :regression
num_samples(model::BartWrapperModel) = wnumber(model, :bart_wrapper_num_samples)
num_features(model::BartWrapperModel) = wnumber(model, :bart_wrapper_num_features)
"Whether the model was built with `use_missing_data`."
use_missing_data(model::BartWrapperModel) = wnumber(model, :bart_wrapper_use_missing_data) != 0
"The forests of a [`BartWrapperModel`](@ref) by role (`\"outcome\"`, `\"propensity\"`; `\"event_1\"`, ...; `\"intensity\"`; `\"zero\"`, `\"positive\"`) with their numbers of trees."
roles(model::BartWrapperModel) = [wtext(model, :bart_wrapper_role, r) => wnumber(model, :bart_wrapper_num_trees, r) for r in 0:(wnumber(model, :bart_wrapper_num_roles) - 1)]
feature_names(model::BartWrapperModel) = [wtext(model, :bart_wrapper_feature_name, j) for j in 0:(num_features(model) - 1)]
training_columns(model::BartWrapperModel) = map(0:(wnumber(model, :bart_wrapper_num_columns) - 1)) do j
    wtext(model, :bart_wrapper_column_name, j) => String[wtext(model, :bart_wrapper_column_level, j, l) for l in 0:(wnumber(model, :bart_wrapper_column_num_levels, j) - 1)]
end
"For display, the level of a binary response of a causal model coded 1, or `nothing`."
function event_level(model::BartWrapperModel)
    GC.@preserve model begin
        p = ccall(sym(:bart_wrapper_event_level), Cstring, (Ptr{Cvoid},), handle(model))
        return p == C_NULL ? nothing : unsafe_string(p)
    end
end

function Base.show(io::IO, model::BartWrapperModel)
    isopen(model) || return print(io, "BartWrapperModel (closed)")
    forests = join(("$name ($trees trees)" for (name, trees) in roles(model)), ", ")
    print(io, "BartWrapperModel for $(kind(model)): $forests, $(num_samples(model)) posterior draws")
end

function Base.show(io::IO, ::MIME"text/plain", model::BartWrapperModel)
    isopen(model) || return show(io, model)
    print(io, rstrip(summary(model), '\n'))
end

# ---- files: version 3 of the model file, which R's bart_machine_save() also writes and bart_machine_load() reads

function bytes(model::BartWrapperModel)
    GC.@preserve model begin
        size = Ref{Csize_t}(0)
        engine((_, _) -> ccall(sym(:bart_wrapper_serialize), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), C_NULL, size))
        out = Vector{UInt8}(undef, size[])
        engine((_, _) -> ccall(sym(:bart_wrapper_serialize), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), out, size))
        return resize!(out, size[])
    end
end

function BartWrapperModel(data::AbstractVector{UInt8}; num_threads::Integer = Sys.CPU_THREADS)
    data = convert(Vector{UInt8}, data)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> ccall(sym(:bart_wrapper_deserialize), Int32, (Ptr{UInt8}, Csize_t, Ref{Ptr{Cvoid}}), data, length(data), out))
    return BartWrapperModel(out[], num_threads)
end

Base.write(io::IO, model::BartWrapperModel) = write(io, bytes(model))
Base.read(io::IO, ::Type{BartWrapperModel}) = BartWrapperModel(read(io))

"""
    kind_of(bytes) -> Symbol
    kind_of(path::AbstractString) -> Symbol

The kind of model in a model file, or in its bytes, as [`kind`](@ref) names it.
"""
function kind_of(data::AbstractVector{UInt8})
    data = convert(Vector{UInt8}, data)
    k = Ref{Int32}(0)
    engine((_, _) -> ccall(sym(:bart_kind_of), Int32, (Ptr{UInt8}, Csize_t, Ref{Int32}), data, length(data), k))
    return KINDS[Int(k[])]
end
kind_of(path::AbstractString) = kind_of(read(path))

"""
    bart_machine_load(path) -> BartModel, BartMulticlassModel, BartWrapperModel, BartExtendedModel or BartBcfModel
    bart_machine_load(bytes::AbstractVector{UInt8})

R's `bart_machine_load()`: reads a model file of any kind, as [`kind_of`](@ref) tells it.
"""
bart_machine_load(path::AbstractString) = bart_machine_load(read(path))
function bart_machine_load(data::AbstractVector{UInt8})
    k = kind_of(data)
    k in (:regression, :classification) && return BartModel(data)
    startswith(String(k), "multiclass") && return BartMulticlassModel(data)
    k === :bcf && return BartBcfModel(data)
    k in (:linear_part, :random_intercepts, :ordinal, :heteroskedastic, :censored, :log_response, :quantile, :nonparametric_errors) && return BartExtendedModel(data)
    return BartWrapperModel(data)
end

"""
    bart_machine_save(model, path)

R's `bart_machine_save()`: writes the model file of a model of any kind, the [`bytes`](@ref) of the model, which [`bart_machine_load`](@ref) and
bartMachine's packages for all languages read. `write(path, model)` does the same. A [`BartModel`](@ref) also takes the keyword `version` of `bytes`.
"""
function bart_machine_save(model, path::AbstractString; options...)
    write(path, bytes(model; options...))
    return nothing
end

# ---- multiclass classification (bartMachine 2.3.0): three or more classes

# bart_multiclass_options of bart.h
struct CMulticlassOptions
    size::Csize_t
    method::Int32
    class_order::Ptr{Int32}
    num_class_order::Int32
    reference_class::Int32
    gamma_variance::Cdouble
    phi_df::Cdouble
    phi_scale::Cdouble
    num_mc::Int32
end

function c_multiclass_defaults()
    m = Ref{CMulticlassOptions}()
    ccall(sym(:bart_multiclass_options_default), Cvoid, (Ref{CMulticlassOptions}, Csize_t), m, sizeof(CMulticlassOptions))
    return m[]
end

const METHODS = Dict(0 => :sequential, 1 => :probit_independent, 2 => :probit, 3 => :logit)
KINDS[20], KINDS[21], KINDS[22], KINDS[23] = :multiclass_sequential, :multiclass_probit_independent, :multiclass_probit, :multiclass_logit

"""
    default_multiclass_options()

The options of multiclass classification, besides those of [`default_options`](@ref), with the engine's defaults:

| | |
|---|---|
| `multiclass_method` | `:probit_independent` (the multinomial probit with independent utilities, R's default), `:probit` (correlated utilities, with their covariance), `:logit` (multinomial logistic regression, Murray 2021; no `sample_k = true`, `num_warm_start` or `dispersed_starts`) or `:sequential` (K - 1 binary models) |
| `class_order` | sequential: the classes in the order of the binary models (all, or all but the last); `nothing`: their sorted order |
| `reference_class` | probit: the class whose utility is 0; `nothing`: the last |
| `gamma_variance`, `phi_df`, `phi_scale` | probit: the prior of the covariance (`nothing`: the engine's defaults of the last two) |
| `num_mc` | probit: the normal vectors of the simulated probabilities of predictions |
"""
function default_multiclass_options()
    m = c_multiclass_defaults()
    return (; multiclass_method = METHODS[Int(m.method)], class_order = nothing, reference_class = nothing, gamma_variance = m.gamma_variance,
        phi_df = isnan(m.phi_df) ? nothing : m.phi_df, phi_scale = isnan(m.phi_scale) ? nothing : m.phi_scale, num_mc = Int(m.num_mc))
end

"""
    BartMulticlassModel

A model of three or more classes. [`bart_machine`](@ref) makes one when `y` has more than two classes, as R's `bartMachine()` does;
[`bart_machine_multiclass`](@ref) always does. The file holds the class labels (as texts), so a model read from a file has them.
The garbage collector frees it; `close(model)` does so at once.
"""
mutable struct BartMulticlassModel
    pointer::Ptr{Cvoid}
    num_threads::Int
    function BartMulticlassModel(pointer::Ptr{Cvoid}, num_threads)
        pointer == C_NULL && error("bartMachine: the engine gave no model")
        return finalizer(close, new(pointer, num_threads))
    end
end

Data(X, model::BartMulticlassModel) = as_in_training(Data(X), model)

function Base.close(model::BartMulticlassModel)
    pointer, model.pointer = model.pointer, C_NULL
    ccall(sym(:bart_multiclass_free), Cvoid, (Ptr{Cvoid},), pointer)
    return nothing
end
Base.isopen(model::BartMulticlassModel) = model.pointer != C_NULL
function handle(model::BartMulticlassModel)
    isopen(model) || throw(ArgumentError("the model is closed"))
    return model.pointer
end

"""
    bart_machine_multiclass(X, y; progress = nothing, stop = nothing, verbose = false, wait = true, options...)

A model of the classes `y` (any values; three or more different ones, sorted by their texts' bytes) at the rows of `X`. `options`: those of
[`default_options`](@ref) and [`default_multiclass_options`](@ref). `verbose` prints what R prints when it starts to build such a model.
With `wait = false` it returns a [`BartMachineBuild`](@ref) at once, as [`bart_machine`](@ref).
`fit(BartMulticlassModel, X, y; ...)` is the same, as a method of `StatsAPI.fit`.
"""
bart_machine_multiclass(X, y; options...) = fit(BartMulticlassModel, X, y; options...)

"The method of `StatsAPI.fit` that [`bart_machine_multiclass`](@ref) calls."
function StatsAPI.fit(::Type{BartMulticlassModel}, X, y::AbstractVector; progress = nothing, stop = nothing, verbose::Bool = false, wait::Bool = true, options...)
    check_background(wait, progress, stop)
    return with_multiclass_problem(X, y, options) do table, codes, names, c, cm, threads
        verbose && show_message(multiclass_fit_messages(length(names), cm))
        fit_or_start(@both(:bart_fit_multiclass, (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CMulticlassOptions}, Int32),
                table, codes, names, length(names), c, cm, threads)...,
            pointer -> BartMulticlassModel(pointer, threads), wait, progress, stop)
    end
end

multiclass_fit_messages(num_classes, cm) = engine_text((buffer, size) -> ccall(sym(:bart_multiclass_fit_messages), Int32,
    (Int32, Ref{CMulticlassOptions}, Ptr{UInt8}, Ref{Csize_t}), num_classes, cm, buffer, size))

"Calls `f(table, codes, class_labels, options, multiclass_options, num_threads)` with the arguments of C that all functions for several classes share"
function with_multiclass_problem(f, X, y, options)
    defaults, mdefaults = default_options(), default_multiclass_options()
    for name in keys(options)
        haskey(defaults, name) || haskey(mdefaults, name) || throw(ArgumentError("there is no option $name; see default_options() and default_multiclass_options()"))
    end
    o = merge(defaults, (; (k => v for (k, v) in pairs(options) if haskey(defaults, k))...))
    m = merge(mdefaults, (; (k => v for (k, v) in pairs(options) if haskey(mdefaults, k))...))
    any(ismissing, y) && throw(ArgumentError("the response has missing values"))
    labels = string.(y)
    classes = by_bytes(unique(labels))
    code_of = Dict(c => Int32(k - 1) for (k, c) in enumerate(classes))
    find(c) = haskey(code_of, string(c)) ? code_of[string(c)] : throw(ArgumentError("there is no class $(repr(c))"))
    codes = Int32[code_of[l] for l in labels]
    data = Data(X)
    length(codes) == data.num_rows || throw(ArgumentError("the response has $(length(codes)) rows and the data have $(data.num_rows)"))
    method = Dict(v => k for (k, v) in METHODS)
    haskey(method, m.multiclass_method) || throw(ArgumentError("multiclass_method must be :probit_independent, :probit, :logit or :sequential"))
    order = m.class_order === nothing ? Int32[] : Int32[find(c) for c in m.class_order]
    held = isempty(order) ? Int32[0] : order
    d = c_multiclass_defaults()
    GC.@preserve held classes begin
        c = CMulticlassOptions(d.size, method[m.multiclass_method], m.class_order === nothing ? C_NULL : pointer(held), length(order),
            m.reference_class === nothing ? d.reference_class : find(m.reference_class), m.gamma_variance,
            m.phi_df === nothing ? NaN : m.phi_df, m.phi_scale === nothing ? NaN : m.phi_scale, int32(:num_mc, m.num_mc))
        names = [pointer(s) for s in classes]
        with_table(data) do table
            with_options(o, data, false) do co, threads
                f(table, codes, names, co, Ref(c), threads)
            end
        end
    end
end

mnumber(model::BartMulticlassModel, name::Symbol) = GC.@preserve model Int(ccall(sym(name), Int32, (Ptr{Cvoid},), handle(model)))
mnumber(model::BartMulticlassModel, name::Symbol, i) = GC.@preserve model Int(ccall(sym(name), Int32, (Ptr{Cvoid}, Int32), handle(model), i))
mtext(model::BartMulticlassModel, name::Symbol, i) = GC.@preserve model unsafe_string(ccall(sym(name), Cstring, (Ptr{Cvoid}, Int32), handle(model), i))
mtext(model::BartMulticlassModel, name::Symbol, i, j) =
    GC.@preserve model unsafe_string(ccall(sym(name), Cstring, (Ptr{Cvoid}, Int32, Int32), handle(model), i, j))

kind(model::BartMulticlassModel) = KINDS[mnumber(model, :bart_multiclass_kind)]
"How a [`BartMulticlassModel`](@ref) was built: `:sequential`, `:probit_independent`, `:probit` or `:logit`."
multiclass_method(model::BartMulticlassModel) = METHODS[mnumber(model, :bart_multiclass_method)]
class_names(model::BartMulticlassModel) = [mtext(model, :bart_multiclass_class_label, k) for k in 0:(mnumber(model, :bart_multiclass_num_classes) - 1)]
num_samples(model::BartMulticlassModel) = mnumber(model, :bart_multiclass_num_samples)
num_trees(model::BartMulticlassModel) = mnumber(model, :bart_multiclass_num_trees)
num_features(model::BartMulticlassModel) = mnumber(model, :bart_multiclass_num_features)
feature_names(model::BartMulticlassModel) = [mtext(model, :bart_multiclass_feature_name, j) for j in 0:(num_features(model) - 1)]
training_columns(model::BartMulticlassModel) = map(0:(mnumber(model, :bart_multiclass_num_columns) - 1)) do j
    mtext(model, :bart_multiclass_column_name, j) => String[mtext(model, :bart_multiclass_column_level, j, l) for l in 0:(mnumber(model, :bart_multiclass_column_num_levels, j) - 1)]
end
"""
    class_order(model::BartMulticlassModel)

The class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the utilities and then the
reference class.
"""
function class_order(model::BartMulticlassModel)
    labels = class_names(model)
    out = zeros(Int32, length(labels))
    n = GC.@preserve model ccall(sym(:bart_multiclass_class_order), Int32, (Ptr{Cvoid}, Ptr{Int32}), handle(model), out)
    return labels[out[1:n] .+ 1]
end
"The class whose utility is 0 (probit), or `nothing`."
function reference_class(model::BartMulticlassModel)
    k = mnumber(model, :bart_multiclass_reference_class)
    return k < 0 ? nothing : class_names(model)[k + 1]
end

function Base.show(io::IO, model::BartMulticlassModel)
    isopen(model) || return print(io, "BartMulticlassModel (closed)")
    print(io, "BartMulticlassModel ($(multiclass_method(model))): classes $(join(class_names(model), ", ")), $(num_trees(model)) trees per forest, $(num_samples(model)) posterior draws")
end

"""
    summary(model::BartMulticlassModel; new_data = nothing, new_y = nothing)

R's `summary()` (and `print()`) of the model, line for line: the method, the order of the classes or the reference class and the mean covariance of
the utilities, the size of the training data, the build and the in-sample confusion matrix. The REPL shows it for a model. A model that was read, as in
R, has no in-sample information.
"""
Base.summary(model::BartMulticlassModel; new_data = nothing, new_y = nothing) =
    with_held_out(kind_text(:bart_multiclass_summary, model), held_out(model, new_data, new_y))

function Base.show(io::IO, ::MIME"text/plain", model::BartMulticlassModel)
    isopen(model) || return show(io, model)
    print(io, rstrip(summary(model), '\n'))
end

function mcall(f, model::BartMulticlassModel, X; stop = nothing, verbose::Bool = false)
    GC.@preserve model begin
        m = handle(model)
        with_table(Data(X, model)) do table
            verbose && warn_new_data(:bart_multiclass_new_data_warning, m, table)
            engine((_, _) -> f(m, table, int32(:num_threads, model.num_threads)); stop)
        end
    end
end

"""
    predict(model::BartMulticlassModel, X; verbose = false)

The posterior mean of every class probability: a matrix with a row per row of `X` and a column per class (in the order of `class_names`).
"""
StatsAPI.predict(model::BartMulticlassModel, X; verbose::Bool = false) = probabilities(model, X, false, verbose)

"""
    bart_machine_get_posterior(model::BartMulticlassModel, X; verbose = false)

Every posterior draw of the class probabilities, an array rows × draws × classes; [`predict`](@ref) gives their means.
"""
bart_machine_get_posterior(model::BartMulticlassModel, X; verbose::Bool = false) = probabilities(model, X, true, verbose)

function probabilities(model::BartMulticlassModel, X, draws::Bool, verbose::Bool)
    n, s, k = Data(X).num_rows, num_samples(model), length(class_names(model))
    out = draws ? zeros(n, s, k) : zeros(n, k)
    mcall(model, X; verbose) do m, table, threads
        ccall(sym(:bart_multiclass_probabilities), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}, Ptr{Float64}),
            m, table, threads, draws ? C_NULL : out, draws ? out : C_NULL)
    end
    return out
end

"""
    calc_credible_intervals(model::BartMulticlassModel, X; conf_level = 0.95, stop = nothing, verbose = false)

The central intervals of every class probability: an array rows × 2 (lower, upper) × classes.
"""
function calc_credible_intervals(model::BartMulticlassModel, X; conf_level::Real = 0.95, stop = nothing, verbose::Bool = false)
    out = zeros(Data(X).num_rows, 2, length(class_names(model)))
    mcall(model, X; stop, verbose) do m, table, threads
        ccall(sym(:bart_multiclass_credible_intervals), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Cdouble, Int32, Ptr{Float64}), m, table, conf_level, threads, out)
    end
    return out
end

"""
    pd_plot(model::BartMulticlassModel, X, j, values; conf_level = 0.95, plot = true, stop = nothing)

As for a [`BartModel`](@ref), of the probability of every class: `averages` is an array values × draws × classes, and the `figure` has a panel per class.
"""
function pd_plot(model::BartMulticlassModel, X, j, values::AbstractVector{<:Real}; conf_level::Real = 0.95, plot::Bool = true, stop = nothing)
    at = feature_at(model, j)
    values = convert(Vector{Float64}, values)
    out = zeros(length(values), num_samples(model), length(class_names(model)))
    mcall(model, X; stop) do m, table, threads
        ccall(sym(:bart_multiclass_partial_dependence), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}, Int32, Int32, Ptr{Float64}),
            m, table, at - 1, values, length(values), threads, out)
    end
    figure = plot ? partial_dependence_figure(values, out, feature_names(model)[at]; classes = class_names(model), conf_level) : nothing
    return (; values, averages = out, figure)
end

"""
    investigate_var_importance(model::BartMulticlassModel; type = :splits)

The share of every feature among the splits (`type = :trees`: among the trees that use it) of every forest of the model, and the average over the forests, as
R's `investigate_var_importance()` of a multiclass model. R fits no other models here, unlike for a response of two classes or a regression, so there is no standard
deviation. Returns `(; features, forests, by_forest, mean)`: `by_forest` has a row per forest and a column per feature, and `forests` the class of each
(for the sequential method "<class> vs later"). [`plot_investigate_var_importance`](@ref) draws it.
"""
function investigate_var_importance(model::BartMulticlassModel; type::Symbol = :splits)
    count_trees = count_trees_of(type)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model engine((_, _) -> ccall(sym(:bart_multiclass_inclusion), Int32, (Ptr{Cvoid}, Int32, Ref{Ptr{Cvoid}}), handle(model), count_trees, out))
    r, labels = take_results(out[]), class_names(model)
    later = multiclass_method(model) === :sequential ? " vs later" : ""
    forests = [labels[Int(k) + 1] * later for k in vec(r.forest_class)]
    return (; features = feature_names(model), forests, by_forest = reshape(collect(r.by_forest), length(forests), :), mean = vec(r.mean))
end

# cov_importance_test() for three or more classes
function multiclass_permutation_test(X, y, columns, num_permutations, progress, stop, options)
    data = Data(X)
    positions = Int32[position(data, name) - 1 for name in columns]
    fit, p_value, permuted = Ref(NaN), Ref(NaN), Vector{Float64}(undef, num_permutations)
    with_multiclass_problem(X, y, options) do table, codes, names, c, cm, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_multiclass_permutation_test), Int32,
                (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{COptions}, Ref{CMulticlassOptions}, Ptr{Int32}, Int32, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid},
                 Ref{Float64}, Ptr{Float64}, Ref{Float64}),
                table, codes, names, length(names), c, cm, positions, length(positions), int32(:num_permutations, num_permutations), threads, progress, user,
                fit, permuted, p_value)
        end
    end
    return (; fit = fit[], permuted_fits = permuted, p_value = p_value[], multiclass = true, columns = String[string(name) for name in columns])
end

"The class of every row of `X` with the largest probability."
function predict_class(model::BartMulticlassModel, X; verbose::Bool = false)
    p, labels = predict(model, X; verbose), class_names(model)
    return [labels[argmax(view(p, i, :))] for i in axes(p, 1)]
end

function bart_predict_for_test_data(model::BartMulticlassModel, new_data, new_y::AbstractVector; verbose::Bool = false)
    p_hat, labels = predict(model, new_data; verbose), class_names(model)
    return merge((; y_hat = [labels[argmax(view(p_hat, i, :))] for i in axes(p_hat, 1)], p_hat), classification_errors(model, new_y, p_hat))
end

fit_results(model::BartMulticlassModel) = take_results(begin
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model engine((_, _) -> ccall(sym(:bart_multiclass_fit_results), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(model), out))
    out[]
end)

"""
    classification_errors(model::BartMulticlassModel, y, probabilities)

The errors of class probabilities (a row per row, a column per class) for the classes `y`: `counts`, `misclassified`, `brier`, `log_loss`.
"""
function classification_errors(model::BartMulticlassModel, y::AbstractVector, probabilities::AbstractMatrix)
    labels = class_names(model)
    size(probabilities) == (length(y), length(labels)) || throw(ArgumentError("the probabilities must have a row per class label and a column per class"))
    codes = map(y) do v
        k = findfirst(==(string(v)), labels)
        k === nothing ? throw(ArgumentError("there is no class $(repr(v))")) : Int32(k - 1)
    end
    p = convert(Matrix{Float64}, probabilities)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> ccall(sym(:bart_multiclass_errors), Int32, (Ptr{Int32}, Ptr{Float64}, Int32, Int32, Ref{Ptr{Cvoid}}), codes, p, length(codes), length(labels), out))
    return take_results(out[])
end

"""
    covariances(model::BartMulticlassModel)

Probit: the covariance of the utilities of every kept sample, an array D × D × draws (D = classes - 1), in the order of [`class_order`](@ref).
"""
function covariances(model::BartMulticlassModel)
    d = length(class_names(model)) - 1
    out = zeros(d, d, num_samples(model))
    GC.@preserve model engine((_, _) -> ccall(sym(:bart_multiclass_covariances), Int32, (Ptr{Cvoid}, Ptr{Float64}), handle(model), out))
    return out
end

function bytes(model::BartMulticlassModel)
    GC.@preserve model begin
        size = Ref{Csize_t}(0)
        engine((_, _) -> ccall(sym(:bart_multiclass_serialize), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), C_NULL, size))
        out = Vector{UInt8}(undef, size[])
        engine((_, _) -> ccall(sym(:bart_multiclass_serialize), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), handle(model), out, size))
        return resize!(out, size[])
    end
end

function BartMulticlassModel(data::AbstractVector{UInt8}; num_threads::Integer = Sys.CPU_THREADS)
    data = convert(Vector{UInt8}, data)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> ccall(sym(:bart_multiclass_deserialize), Int32, (Ptr{UInt8}, Csize_t, Ref{Ptr{Cvoid}}), data, length(data), out))
    return BartMulticlassModel(out[], num_threads)
end

Base.write(io::IO, model::BartMulticlassModel) = write(io, bytes(model))
Base.read(io::IO, ::Type{BartMulticlassModel}) = BartMulticlassModel(read(io))
