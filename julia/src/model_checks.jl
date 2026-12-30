# R's checks of a fitted model: check_calibration(), log_predictive_density(), check_posterior_predictive(), check_survival_predictions(), check_causal_assumptions(),
# check_systematic_error_regions() and check_extrapolation(). The engine computes every number, text, refusal and figure; here the arguments are passed and the results shaped.

# bart_check_options of bart.h. The test compares its size with the library's.
struct CCheckOptions
    size::Csize_t
    new_data::Ptr{Cvoid}
    new_y::Ptr{Cdouble}
    num_new_y::Int32
    new_exposure::Ptr{Cdouble}
    num_new_exposure::Int32
    new_y_upper::Ptr{Cdouble}
    num_new_y_upper::Int32
    new_time::Ptr{Cdouble}
    num_new_time::Int32
    new_event::Ptr{Int32}
    num_new_event::Int32
    k_folds::Cdouble
    folds_vec::Ptr{Int32}
    num_folds_vec::Int32
    conf_level::Cdouble
    has_seed::Int32
    seed::Int32
    num_bins::Int32
    statistics::Ptr{Ptr{UInt8}}
    statistic_names::Ptr{Ptr{UInt8}}
    num_statistics::Int32
    out_of_fold::Int32
    num_draws::Int32
    times::Ptr{Cdouble}
    num_times::Int32
    num_groups::Int32
    log_scale::Int32
    estimand::Int32
    model_propensity::Int32
    propensity::Ptr{Cdouble}
    num_propensity::Int32
    search_in::Ptr{Cvoid}
    max_depth::Int32
    min_size::Int32
    num_sign_flips::Int32
end

function c_check_defaults()
    o = Ref{CCheckOptions}()
    ccall(sym(:bart_check_options_default), Cvoid, (Ref{CCheckOptions}, Csize_t), o, sizeof(CCheckOptions))
    return o[]
end

"""
    BartCheck

What the checks of a fitted model return: [`check_calibration`](@ref), [`log_predictive_density`](@ref), [`check_posterior_predictive`](@ref), [`check_survival_predictions`](@ref),
[`check_causal_assumptions`](@ref), [`check_systematic_error_regions`](@ref) and [`check_extrapolation`](@ref).

- Its tables, vectors and matrices are properties with R's names, such as `check.table` and `check.folds`; `propertynames(check)` lists them. A table is a `NamedTuple` of columns, a
  table of Tables.jl: `DataFrame(check.table)`. `NaN` is R's `NA`.
- `check.figure` is the plot ([`Figure`](@ref)), or `check.figures` the plots by name where a check has several; `nothing` with `plot = false`. The functions `plot_check_...` draw them later.
- The REPL shows it as R prints it, and `print(io, check)` gives one line. [`summary(check; digits)`](@ref summary(::BartCheck)) is the text that R prints.
"""
mutable struct BartCheck
    pointer::Ptr{Cvoid}
    parts::NamedTuple
    function BartCheck(pointer::Ptr{Cvoid})
        pointer == C_NULL && error("bartMachine: the engine gave no results")
        check = finalizer(new(pointer, (;))) do c
            ccall(sym(:bart_results_free), Cvoid, (Ptr{Cvoid},), getfield(c, :pointer))
        end
        setfield!(check, :parts, check_parts(pointer))
        return check
    end
end

Base.getproperty(check::BartCheck, name::Symbol) = getproperty(getfield(check, :parts), name)
Base.setproperty!(::BartCheck, name::Symbol, _) = throw(ArgumentError("the results of a check cannot be changed: $name"))
Base.propertynames(check::BartCheck) = keys(getfield(check, :parts))

# One result: texts, or numbers as a vector or a matrix
function check_part(r::Ptr{Cvoid}, i::Integer)
    count = Int(ccall(sym(:bart_results_num_texts), Int64, (Ptr{Cvoid}, Int32), r, i))
    count > 0 && return String[unsafe_string(ccall(sym(:bart_results_text), Cstring, (Ptr{Cvoid}, Int32, Int64), r, i, j)) for j in 0:(count - 1)]
    n = Int(ccall(sym(:bart_results_length), Int64, (Ptr{Cvoid}, Int32), r, i))
    v = n == 0 ? Float64[] : copy(unsafe_wrap(Array, ccall(sym(:bart_results_values), Ptr{Float64}, (Ptr{Cvoid}, Int32), r, i), n))
    ccall(sym(:bart_results_num_dims), Int32, (Ptr{Cvoid}, Int32), r, i) == 2 || return v
    return reshape(v, (Int(ccall(sym(:bart_results_dim), Int64, (Ptr{Cvoid}, Int32, Int32), r, i, d)) for d in 0:1)...)
end

const CHECK_COUNTS = (:n, :num_draws, :nearest, :folds, :region_of_record, :at_risk)
const CHECK_SINGLE = (:check, :title, :conf_level, :threshold, :sd_y, :propensity_source, :estimand)

# The numbers and texts of a check by R's names; "<table>.<column>" are the columns of a table
function check_parts(r::Ptr{Cvoid})
    whole(v) = eltype(v) === Float64 && all(isinteger, v) ? Int.(v) : v
    names, tables = Symbol[], Dict{Symbol, Any}()
    for i in 0:(ccall(sym(:bart_results_count), Int32, (Ptr{Cvoid},), r) - 1)
        parts = Symbol.(split(unsafe_string(ccall(sym(:bart_results_name), Cstring, (Ptr{Cvoid}, Int32), r, i)), '.'; limit = 2))
        value = check_part(r, i)
        last(parts) in CHECK_COUNTS && (value = whole(value))
        first(parts) in names || push!(names, first(parts))
        if length(parts) == 2
            push!(get!(tables, first(parts), Pair{Symbol, Any}[]), last(parts) => value)
        else
            tables[first(parts)] = first(parts) in CHECK_SINGLE && length(value) == 1 ? only(value) : value
        end
    end
    made = map(names) do name
        value = tables[name]
        value isa Vector{Pair{Symbol, Any}} ? NamedTuple(value) : value
    end
    all_parts = NamedTuple{Tuple(names)}(Tuple(made))
    get(all_parts, :check, "") == "check_extrapolation" || return all_parts
    flagged = Union{Missing, Bool}[isnan(v) ? missing : v != 0 for v in all_parts.table.flagged]
    return merge(all_parts, (; table = merge(all_parts.table, (; flagged))))
end

"""
    summary(check::BartCheck; digits = nothing)

The text that R prints of a check (`print(check, digits = )`), with R's number of digits unless `digits` is given.
"""
Base.summary(check::BartCheck; digits::Union{Integer, Nothing} = nothing) = GC.@preserve check engine_text((buffer, size) ->
    ccall(sym(:bart_check_text), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), getfield(check, :pointer), digits === nothing ? 0 : int32(:digits, digits), buffer, size))
Base.show(io::IO, ::MIME"text/plain", check::BartCheck) = print(io, rstrip(summary(check), '\n'))
Base.show(io::IO, check::BartCheck) = print(io, "BartCheck of ", check.check, "()")

# ---- figures

# The names of the figures of the checks that have several, in the order of the engine
const CHECK_FIGURES = Dict("check_survival_predictions" => (:brier, :risk_groups), "check_causal_assumptions" => (:overlap, :balance, :sensitivity))

function check_figure(check::BartCheck, which::Integer)
    figure = GC.@preserve check Figure() do out
        ccall(sym(:bart_plot_check), Int32, (Ptr{Cvoid}, Int32, Ref{Ptr{Cvoid}}), getfield(check, :pointer), which, out)
    end
    figure.height = max(figure.height, 230 * length(description(figure)["panels"]))
    return figure
end
function drawn(check::BartCheck, name::String)
    check.check == name || throw(ArgumentError("this is the result of $(check.check)(), not of $name()"))
    names = get(CHECK_FIGURES, name, nothing)
    names === nothing && return check_figure(check, 0)
    return NamedTuple{names}(ntuple(i -> check_figure(check, i - 1), length(names)))
end

"""
    plot_check_calibration(check)

The plot of the result of [`check_calibration`](@ref), a [`Figure`](@ref): of classes the observed shares against the predicted probabilities, a panel per level; else the
histogram of the predictive probabilities of the responses, and the coverage of the prediction intervals.
"""
plot_check_calibration(check::BartCheck) = drawn(check, "check_calibration")
"""
    plot_check_posterior_predictive(check)

The plot of the result of [`check_posterior_predictive`](@ref), a [`Figure`](@ref): the statistics of the simulated responses and the observed ones, a panel per statistic.
"""
plot_check_posterior_predictive(check::BartCheck) = drawn(check, "check_posterior_predictive")
"""
    plot_check_survival_predictions(check)

The plots of the result of [`check_survival_predictions`](@ref): `(; brier, risk_groups)`, the Brier score over time, and the predicted against the Kaplan-Meier survival of the groups.
"""
plot_check_survival_predictions(check::BartCheck) = drawn(check, "check_survival_predictions")
"""
    plot_check_causal_assumptions(check)

The plots of the result of [`check_causal_assumptions`](@ref): `(; overlap, balance, sensitivity)`, the propensity scores of both arms, the balance of the covariates, and what an
unmeasured confounder would have to be like.
"""
plot_check_causal_assumptions(check::BartCheck) = drawn(check, "check_causal_assumptions")
"""
    plot_check_systematic_error_regions(check)

The plot of the result of [`check_systematic_error_regions`](@ref), a [`Figure`](@ref): the mean error of every region, with its interval.
"""
plot_check_systematic_error_regions(check::BartCheck) = drawn(check, "check_systematic_error_regions")
"""
    plot_check_extrapolation(check)

The plot of the result of [`check_extrapolation`](@ref), a [`Figure`](@ref): the dissimilarity of the new rows and of the training rows, with the threshold.
"""
plot_check_extrapolation(check::BartCheck) = drawn(check, "check_extrapolation")

# The check with its figures, shown where pictures can be
function with_figures(check::BartCheck, plot::Bool)
    several = haskey(CHECK_FIGURES, check.check)
    made = plot ? drawn(check, check.check) : nothing
    made !== nothing && displayable("image/png") && foreach(display, several ? values(made) : (made,))
    setfield!(check, :parts, merge(getfield(check, :parts), several ? (; figures = made) : (; figure = made)))
    return check
end

# ---- the call

const CheckedModel = Union{BartModel, BartExtendedModel, BartMulticlassModel, BartWrapperModel, BartBcfModel}
model_type(::BartModel) = 0
model_type(::BartExtendedModel) = 1
model_type(::BartMulticlassModel) = 2
model_type(::BartWrapperModel) = 3
model_type(::BartBcfModel) = 4

new_rows(X, model::BartModel) = Data(X, model)
new_rows(X, _) = Data(X)
maybe_table(f, ::Nothing) = f(C_NULL)
maybe_table(f, data::Data) = with_table(f, data)

numbers_or_nan(x::Real) = [Float64(x)]
numbers_or_nan(x) = Float64[v === missing ? NaN : Float64(v) for v in x]

# The responses in new data as the engine takes them: numbers; 1 for the class whose probability is predicted; the levels from 0
function check_responses(model, new_y)
    classes = model isa BartMulticlassModel || (model isa BartExtendedModel && kind(model) === :ordinal) ? class_names(model) :
              model isa Union{BartModel, BartExtendedModel} && is_classification(model) ? reverse(collect(something(class_names(model), ()))) : nothing
    classes === nothing && return numbers_or_nan(new_y)
    isempty(classes) && throw(ArgumentError("the classes of a model from a file have no names: give them with set_classes!()"))
    labels = string.(classes)
    given = [v === missing ? missing : string(v) for v in new_y]
    unknown = setdiff(unique(skipmissing(given)), labels)
    isempty(unknown) || throw(ArgumentError("new_y has levels the model was not trained on: $(join(unknown, ", "))."))
    codes = Float64[v === missing ? NaN : findfirst(==(v), labels) - 1 for v in given]
    return model isa BartMulticlassModel || kind(model) === :ordinal ? codes : 1 .- codes  # of two classes the target is first, and coded 1
end

"""
Calls the C function `name` of a check with the options that are given (`nothing`: the engine's default) and returns its results, a pointer. The keywords are the members of
`CCheckOptions`, vectors instead of pointers.
"""
function call_check(name::Symbol, model::CheckedModel, X; progress = nothing, stop = nothing, new_data = nothing, search_in = nothing, statistics = nothing, statistic_names = nothing,
        seed = nothing, options...)
    given = Dict{Symbol, Any}(k => v for (k, v) in pairs(options) if v !== nothing)
    if seed !== nothing
        given[:has_seed], given[:seed] = Int32(1), int32(:seed, seed)
    end
    vectors = Any[v for v in values(given) if v isa Vector]
    for (k, v) in collect(given)
        v isa Vector || continue
        given[k], given[Symbol(:num_, k)] = address(v), Int32(length(v))
    end
    for (k, names) in (:statistics => statistics, :statistic_names => statistic_names)
        names === nothing && continue
        pointers = Ptr{UInt8}[name === nothing ? C_NULL : pointer(name) for name in names]
        push!(vectors, names, pointers)
        given[k], given[:num_statistics] = address(pointers), Int32(length(names))
    end
    training = X === nothing ? nothing : Data(X)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve model vectors maybe_table(training) do table
        maybe_table(new_data === nothing ? nothing : new_rows(new_data, model)) do new_table
            maybe_table(search_in === nothing ? nothing : Data(search_in)) do search_table
                given[:new_data], given[:search_in] = new_table, search_table
                o, threads, m = with_members(c_check_defaults(), given), int32(:num_threads, model.num_threads), handle(model)
                engine(; progress, stop) do progress, user
                    if name === :bart_check_extrapolation
                        ccall(sym(name), Int32, (Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{CCheckOptions}, Int32, Ref{Ptr{Cvoid}}), model_type(model), m, table, o, threads, out)
                    else
                        ccall(sym(name), Int32, (Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{CCheckOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                            model_type(model), m, table, o, threads, progress, user, out)
                    end
                end
            end
        end
    end
    return out[]
end
with_members(o::CCheckOptions, given) = CCheckOptions((get(given, name, getfield(o, name)) for name in fieldnames(CCheckOptions))...)

whole_vector(_, ::Nothing) = nothing
whole_vector(name, v) = Int32[int32(name, x isa AbstractFloat && isinteger(x) ? Int(x) : x) for x in v]
real_vector(::Nothing) = nothing
real_vector(v) = numbers_or_nan(v)
folds_of_check(k_folds::Real, folds_vec) = (; k_folds = Float64(k_folds), folds_vec = whole_vector(:folds_vec, folds_vec))
new_responses(model, new_y, new_exposure, new_y_upper = nothing) =
    (; new_y = new_y === nothing ? nothing : check_responses(model, new_y), new_exposure = real_vector(new_exposure), new_y_upper = real_vector(new_y_upper))

const CHECK_ARGUMENTS = """
`X` is the training data, as they were given to the fit: a model does not keep them. They are not needed with `new_data`, `new_y` and the like, rows that the model was not fitted to;
without these, models of the other folds predict each fold of the training data. A model read from a file can only be checked with new data.
"""
const CHECK_KEYWORDS = """
- `k_folds`: the number of folds (`Inf`: leave-one-out), or `folds_vec`: the fold of every training row, any integers.
- `seed`: of the folds and of the models fitted to them, and of random numbers.
- `progress` and `stop`: as for [`bart_machine`](@ref). `verbose` is accepted, as in R, and ignored: give a `progress` function.
"""

"""
    check_calibration(model, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, new_y_upper = nothing, k_folds = 5, folds_vec = nothing, num_bins = 10,
                      conf_level = 0.95, seed = nothing, plot = true, verbose = false, progress = nothing, stop = nothing)

R's `check_calibration()`: whether the predictions mean what they say. Of classes (two, ordinal or more), whether events with a predicted probability of 30% happen 30% of the time;
of a regression, counts or a hurdle model, whether the responses are spread as the predictive distributions say. Small p-values say that they are not. Not for quantile, survival and causal models.

$CHECK_ARGUMENTS
- `new_y`: the responses in `new_data` (labels, for classes); `new_exposure`: the exposures of a count model; `new_y_upper`: the upper ends of a model with censored responses (`Inf`: right censored).
$CHECK_KEYWORDS- `num_bins`: the bins of the probabilities or of the histogram. `plot`: whether to make the plot ([`plot_check_calibration`](@ref)).

Returns a [`BartCheck`](@ref). Of classes: `table` (`level`, `test`, `statistic`, `df`, `p_value`, `n`), `bins`, `calibration_error` and `p_hat` (rows × `levels`). Of the others: `table`
(without `level`), `histogram`, `coverage` (of the intervals of 99 levels) and `pit`, the predictive probability of a response at most the observed one. `folds`, if folds were used, and `figure`.
"""
function check_calibration(model::CheckedModel, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, new_y_upper = nothing, k_folds::Real = 5, folds_vec = nothing,
        num_bins::Integer = 10, conf_level::Real = 0.95, seed = nothing, plot::Bool = true, verbose::Bool = false, progress = nothing, stop = nothing)
    r = call_check(:bart_check_calibration, model, X; new_data, seed, progress, stop, num_bins = int32(:num_bins, num_bins), conf_level = Float64(conf_level),
        new_responses(model, new_y, new_exposure, new_y_upper)..., folds_of_check(k_folds, folds_vec)...)
    return with_figures(BartCheck(r), plot)
end

"""
    log_predictive_density(model, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, new_y_upper = nothing, k_folds = 5, folds_vec = nothing, seed = nothing,
                           verbose = false, progress = nothing, stop = nothing)

R's `log_predictive_density()`: the logarithm of the predictive density (or probability) of responses that the model has not seen, by which models of the same responses can be compared:
more is better. For the models of [`check_calibration`](@ref), with its arguments.

Returns a [`BartCheck`](@ref) with `table` (one row: `log_density`, the sum, `se`, `mean` and `n`), `pointwise`, the value of every row, and `folds`, if folds were used. It has no plot.
"""
function log_predictive_density(model::CheckedModel, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, new_y_upper = nothing, k_folds::Real = 5, folds_vec = nothing,
        seed = nothing, verbose::Bool = false, progress = nothing, stop = nothing)
    return BartCheck(call_check(:bart_log_predictive_density, model, X; new_data, seed, progress, stop, new_responses(model, new_y, new_exposure, new_y_upper)...,
        folds_of_check(k_folds, folds_vec)...))
end

# The statistics as the engine takes them: the names of the built-in ones (nothing: a function), the user's names, and the functions
function statistics_of(given)
    given isa Union{Symbol, AbstractString, Function, Pair} && (given = (given,))
    given isa Union{NamedTuple, AbstractDict} && (given = collect(pairs(given)))
    of, names, functions = Union{Nothing, String}[], Union{Nothing, String}[], Any[]
    for entry in given
        name, statistic = entry isa Pair ? (String(entry.first), entry.second) : (nothing, entry)
        built_in = statistic isa Union{Symbol, AbstractString}
        push!(of, built_in ? String(statistic) : nothing)
        push!(names, name)
        built_in || push!(functions, statistic)
    end
    isempty(of) && throw(ArgumentError("statistics is empty"))
    return of, names, functions
end

function statistic_value(f, name, y)::Float64
    value = f(y)
    value === missing && return NaN
    value isa Real || throw(ArgumentError("The statistic \"$name\" must return one number for a vector of responses."))
    return value
end

"""
    check_posterior_predictive(model, X; statistics = nothing, predictions = :in_sample, k_folds = 5, folds_vec = nothing, num_draws = 1000, conf_level = 0.95, seed = nothing,
                               plot = true, verbose = false, progress = nothing, stop = nothing)

R's `check_posterior_predictive()`: whether responses simulated from the model look like the observed ones, by statistics of both. For regressions, counts and hurdle models. `X` is the training
data; the model must have been fitted, not read from a file.

- `statistics`: of `:mean`, `:variance`, `:skewness`, `:min`, `:max` and `:share_zeros`, and functions of your own, which take a vector of responses and return one number. One, several, or by
  names of your own: `[:max, "above 2" => y -> count(>(2), y)]` or `(range = y -> maximum(y) - minimum(y), top = :max)`. `nothing`: those that R chooses for the kind of model.
- `predictions`: `:in_sample`, or `:out_of_fold`: every row is simulated from a model of the other folds.
- `num_draws`: the number of simulated sets of responses.
$CHECK_KEYWORDS- `plot`: whether to make the plot ([`plot_check_posterior_predictive`](@ref)).

Returns a [`BartCheck`](@ref) with `table` (`statistic`, `observed`, `mean`, `lower`, `upper`, `p_value`, `num_draws`), `replicated` (the statistics of the simulated sets, sets × statistics), `folds`, if
folds were used, and `figure`.
"""
function check_posterior_predictive(model::CheckedModel, X = nothing; statistics = nothing, predictions::Union{Symbol, AbstractString} = :in_sample, k_folds::Real = 5, folds_vec = nothing,
        num_draws::Integer = 1000, conf_level::Real = 0.95, seed = nothing, plot::Bool = true, verbose::Bool = false, progress = nothing, stop = nothing)
    out_of_fold = Int32(code_of(:predictions, (in_sample = 0, out_of_fold = 1), Symbol(predictions)))
    of, names, functions = statistics === nothing ? (nothing, nothing, Any[]) : statistics_of(statistics)
    r = call_check(:bart_check_posterior_predictive, model, X; seed, progress, stop, statistics = of, statistic_names = names, out_of_fold, num_draws = int32(:num_draws, num_draws),
        conf_level = Float64(conf_level), folds_of_check(k_folds, folds_vec)...)
    isempty(functions) || (r = finish_posterior_predictive(r, functions, stop))
    return with_figures(BartCheck(r), plot)
end

# The user's functions, applied to the responses and to every simulated set; frees the unfinished results
function finish_posterior_predictive(unfinished::Ptr{Cvoid}, functions, stop)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    try
        parts = check_parts(unfinished)
        labels = parts.statistics[parts.is_function .!= 0]
        observed = Float64[statistic_value(f, name, copy(parts.y)) for (f, name) in zip(functions, labels)]
        values = Matrix{Float64}(undef, size(parts.replicates, 2), length(functions))
        for (j, f) in enumerate(functions), s in axes(values, 1)
            stop !== nothing && stop.raised[] && throw(InterruptException())
            values[s, j] = statistic_value(f, labels[j], parts.replicates[:, s])
        end
        engine((_, _) -> ccall(sym(:bart_finish_posterior_predictive), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ptr{Float64}, Int32, Ref{Ptr{Cvoid}}),
            unfinished, observed, values, length(functions), out))
    finally
        ccall(sym(:bart_results_free), Cvoid, (Ptr{Cvoid},), unfinished)
    end
    return out[]
end

"""
    check_survival_predictions(model, X = nothing; new_data = nothing, new_time = nothing, new_event = nothing, times = nothing, num_groups = 3, log_scale = true, k_folds = 5,
                               folds_vec = nothing, conf_level = 0.95, seed = nothing, plot = true, verbose = false, progress = nothing, stop = nothing)

R's `check_survival_predictions()`: how well a model of [`bart_machine_survival`](@ref), or a regression of times with right-censored ones ([`bart_machine_extended`](@ref)), predicts survival:
whether it ranks the subjects (concordance), the Brier score over time, and the predicted against the Kaplan-Meier survival of groups of like risk.

$CHECK_ARGUMENTS
- `new_time` and `new_event`: the times of the subjects of `new_data`, and 1 (or `true`) for an event, 0 for a censored time.
- `times`: the times at which to look, increasing (`nothing`: chosen from the data). `num_groups`: the number of risk groups.
- `log_scale`: whether a regression with censored responses is one of the logarithm of the time.
$CHECK_KEYWORDS- `plot`: whether to make the plots ([`plot_check_survival_predictions`](@ref)).

Returns a [`BartCheck`](@ref) with the tables `summary` (`measure`, `estimate`, `lower`, `upper`), `risk_groups`, `brier` and `curves`, `survival` (subjects × times), `folds`, if folds were
used, and `figures`: `brier` and `risk_groups`.
"""
function check_survival_predictions(model::CheckedModel, X = nothing; new_data = nothing, new_time = nothing, new_event = nothing, times = nothing, num_groups::Integer = 3,
        log_scale::Bool = true, k_folds::Real = 5, folds_vec = nothing, conf_level::Real = 0.95, seed = nothing, plot::Bool = true, verbose::Bool = false, progress = nothing, stop = nothing)
    # what is neither 0 nor 1 is for the engine to refuse
    event = new_event === nothing ? nothing : Int32[v === missing || !(v == 0 || v == 1) ? -1 : v for v in new_event]
    r = call_check(:bart_check_survival_predictions, model, X; new_data, new_time = real_vector(new_time), new_event = event, times = real_vector(times),
        num_groups = int32(:num_groups, num_groups), log_scale = Int32(log_scale), conf_level = Float64(conf_level), seed, progress, stop, folds_of_check(k_folds, folds_vec)...)
    return with_figures(BartCheck(r), plot)
end

"""
    check_causal_assumptions(model, X; estimand = :ATE, propensity = nothing, k_folds = 5, folds_vec = nothing, conf_level = nothing, seed = nothing, plot = true,
                             progress = nothing, stop = nothing)

R's `check_causal_assumptions()`: what an effect of [`bart_machine_causal`](@ref) or [`bart_machine_bcf`](@ref) rests on: whether the arms overlap, whether weights by the propensity scores
balance the covariates, and how strong an unmeasured confounder would have to be to change the conclusion. `X` is the covariates; the model must have been fitted, not read from a file.

- `estimand`: `:ATE`, `:ATT` or `:ATC`.
- `propensity`: a score per row, or `:model` for those of the model; `nothing`: those given to the model, else estimated out of fold.
- `conf_level`: by default that of the model.
$CHECK_KEYWORDS- `plot`: whether to make the plots ([`plot_check_causal_assumptions`](@ref)).

Returns a [`BartCheck`](@ref) with the tables `overlap`, `balance`, `sensitivity` and `benchmarks`, `propensity` and `weights` (per row), `folds`, if folds were used, and `figures`: `overlap`,
`balance` and `sensitivity`.
"""
function check_causal_assumptions(model::CheckedModel, X = nothing; estimand::Union{Symbol, AbstractString} = :ATE, propensity = nothing, k_folds::Real = 5, folds_vec = nothing, conf_level = nothing,
        seed = nothing, plot::Bool = true, verbose::Bool = false, progress = nothing, stop = nothing)
    from_model = propensity isa Union{Symbol, AbstractString}
    from_model && Symbol(propensity) !== :model && throw(ArgumentError("propensity must be :model, or a score for each training row; it is $(repr(propensity))"))
    r = call_check(:bart_check_causal_assumptions, model, X; estimand = Int32(code_of(:estimand, (ATE = 0, ATT = 1, ATC = 2), Symbol(estimand))), model_propensity = Int32(from_model),
        propensity = from_model ? nothing : real_vector(propensity), conf_level = conf_level === nothing ? nothing : Float64(conf_level), seed, progress, stop,
        folds_of_check(k_folds, folds_vec)...)
    return with_figures(BartCheck(r), plot)
end

"""
    check_systematic_error_regions(model, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, search_in = nothing, max_depth = 2, min_size = nothing,
                                   num_sign_flips = 199, k_folds = 5, folds_vec = nothing, conf_level = 0.95, seed = nothing, plot = true, verbose = false, progress = nothing, stop = nothing)

R's `check_systematic_error_regions()`: regions of the predictors in which the model errs in one direction, found by a tree of the errors and tested by flipping their signs. For regressions,
classifications of two classes, counts and hurdle models.

$CHECK_ARGUMENTS
- `new_y`, `new_exposure`: as for [`check_calibration`](@ref).
- `search_in`: a table with a row per row that is checked, in whose columns to search instead of the predictors; they need not be the model's.
- `max_depth`, `min_size`: the splits on the way to a region, and its least number of rows (`nothing`: the larger of 10 and 5% of them). `num_sign_flips`: of the test.
$CHECK_KEYWORDS- `plot`: whether to make the plot ([`plot_check_systematic_error_regions`](@ref)).

Returns a [`BartCheck`](@ref) with `table`, a row per region (`region`, `n`, `mean_error`, `lower`, `upper`, `statistic`, `p_value`, `share_of_mse`), `errors` and `region_of_record` (per row; the
row of `table`), `folds`, if folds were used, and `figure`.
"""
function check_systematic_error_regions(model::CheckedModel, X = nothing; new_data = nothing, new_y = nothing, new_exposure = nothing, search_in = nothing, max_depth::Integer = 2,
        min_size::Union{Integer, Nothing} = nothing, num_sign_flips::Integer = 199, k_folds::Real = 5, folds_vec = nothing, conf_level::Real = 0.95, seed = nothing, plot::Bool = true,
        verbose::Bool = false, progress = nothing, stop = nothing)
    r = call_check(:bart_check_systematic_error_regions, model, X; new_data, search_in, max_depth = int32(:max_depth, max_depth),
        min_size = min_size === nothing ? nothing : int32(:min_size, min_size), num_sign_flips = int32(:num_sign_flips, num_sign_flips), conf_level = Float64(conf_level), seed, progress, stop,
        new_responses(model, new_y, new_exposure)..., folds_of_check(k_folds, folds_vec)...)
    return with_figures(BartCheck(r), plot)
end

"""
    check_extrapolation(model, X, new_data; plot = true)

R's `check_extrapolation()`: which rows of `new_data` are unlike the training data `X`, so that a prediction there is a guess. The distances weigh every predictor by its use in the trees. For
the models of [`bart_machine`](@ref), [`bart_machine_extended`](@ref), [`bart_machine_ordinal`](@ref) and [`bart_machine_multiclass`](@ref) that were fitted, not read from a file.

Returns a [`BartCheck`](@ref) with `table`, a row per new row: `dissimilarity`, `flagged` (whether it is above the threshold; `missing` if it is not known), `nearest`, the index of the most similar
training row (from 1), and `outside`, the predictors outside the range of the training data. Also `threshold`, `training` (the dissimilarity of every training row), `weights` (per name in
`features`) and `figure` ([`plot_check_extrapolation`](@ref); `nothing` with `plot = false`).
"""
check_extrapolation(model::CheckedModel, X, new_data; plot::Bool = true) = with_figures(BartCheck(call_check(:bart_check_extrapolation, model, X; new_data)), plot)
