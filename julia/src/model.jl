"""
    BartModel

A fitted model: posterior draws of sums of trees. Make one with [`bart_machine`](@ref), or read one from a file with `read(path, BartModel)` or from its
bytes with `BartModel(bytes)`. Several tasks can use a model at once.

Its memory belongs to the engine. The garbage collector frees it; `close(model)` does so at once, and using the model afterwards is an error.
Do not close a model while another task uses it.
"""
mutable struct BartModel <: StatsAPI.RegressionModel
    pointer::Ptr{Cvoid}
    classes::Union{Nothing, Tuple{Any, Any}}
    num_threads::Int
    function BartModel(pointer::Ptr{Cvoid}, classes, num_threads)
        pointer == C_NULL && error("bartMachine: the engine gave no model")
        model = finalizer(close, new(pointer, classes, num_threads))
        # the classes of the response go to the engine, which writes them into the file; those of a file come from it
        classes === nothing ? (model.classes = labels_of(pointer)) : set_labels(pointer, classes)
        return model
    end
end

# The engine lists the class whose probability is predicted first, and the package last
function labels_of(pointer::Ptr{Cvoid})
    ccall(sym(:bart_num_labels), Int32, (Ptr{Cvoid},), pointer) == 2 || return nothing
    label(i) = unsafe_string(ccall(sym(:bart_label), Cstring, (Ptr{Cvoid}, Int32), pointer, i))
    return (label(1), label(0))
end

# An error if the model has other labels, or these in the other order
function set_labels(pointer::Ptr{Cvoid}, (other, target))
    labels = [string(target), string(other)]
    GC.@preserve labels begin
        names = Cstring[Base.unsafe_convert(Cstring, label) for label in labels]
        engine((_, _) -> ccall(sym(:bart_set_labels), Int32, (Ptr{Cvoid}, Ptr{Cstring}), pointer, names))
    end
    return nothing
end

function Base.close(model::BartModel)
    pointer, model.pointer = model.pointer, C_NULL
    ccall(sym(:bart_free), Cvoid, (Ptr{Cvoid},), pointer)  # nothing happens for NULL
    return nothing
end
Base.isopen(model::BartModel) = model.pointer != C_NULL

# The pointer for a call. The caller must keep the model alive with GC.@preserve.
function handle(model::BartModel)
    isopen(model) || throw(ArgumentError("the model is closed"))
    return model.pointer
end

"""
    bart_machine(X, y; target = nothing, progress = nothing, stop = nothing, verbose = false, print_tree_illustrations = false, wait = true, options...)

Builds a model of `y` at the rows of `X`.

- `X`: a table (a `DataFrame`, a `NamedTuple` of vectors, anything of Tables.jl) or a matrix, whose columns are then called `x1`, `x2`, .... Columns of real
  numbers are numbers, all others factors. `missing` and `NaN` are missing values, which need `use_missing_data = true`.
- `y`: real numbers for regression. Anything else, such as strings or `Bool`, for classification: with two classes the model predicts the
  probability of `target`, by default the second when their texts are sorted (`"yes"`, `true`); more than two classes (and no `target`) give a
  [`BartMulticlassModel`](@ref), as R's `bartMachine()` does. With `response_transform = :log` a regression is a [`BartExtendedModel`](@ref) of log(y), with `quantile` one of that quantile of y,
  and with `nonparametric_errors = true` it is one too.
- `progress`: a function that is called now and then with the share of the work that is done. If it returns `false`, the call stops with an
  `InterruptException`.
- `stop`: a [`StopFlag`](@ref), with which another task stops the call. Ctrl+C stops it too.
- `verbose`: print what R's `bartMachine(verbose = TRUE)` prints before the sampler starts.
- `print_tree_illustrations`: also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by side:
  `BART_sample_00001.png`, `BART_sample_00002.png`, .... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and there
  are as many files as samples: use it with few trees and samples. Not for more than two classes, as in R.
- `wait`: with `false` the call returns a [`BartMachineBuild`](@ref) at once and the model is built in the background: [`bart_machine_progress`](@ref) tells how far it is,
  [`bart_machine_stop`](@ref) ends it early and [`bart_machine_wait`](@ref) returns the model. Without `progress` and `stop`.
- `options`: see [`default_options`](@ref), for example `num_trees = 100, seed = 1`.

```jldoctest
julia> using BartMachine

julia> x = collect(0.01:0.01:1); X = (; x, group = [isodd(i) ? "a" : "b" for i in 1:100]);

julia> y = 5 .* x .+ 2 .* (X.group .== "a");

julia> model = bart_machine(X, y; seed = 1, num_chains = 2);

julia> print(model)
BartModel for regression: 50 trees, 1000 posterior draws, 3 features (x, group_a, group_b)

julia> round.(predict(model, (x = [0.5], group = ["a"])), digits = 1)
1-element Vector{Float64}:
 4.5
```

`fit(BartModel, X, y; ...)` is the same, as a method of `StatsAPI.fit`.
"""
bart_machine(X, y; options...) = fit(BartModel, X, y; options...)

"The method of `StatsAPI.fit` that [`bart_machine`](@ref) calls."
function StatsAPI.fit(::Type{BartModel}, X, y; target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, print_tree_illustrations::Bool = false,
        wait::Bool = true, options...)
    check_background(wait, progress, stop)
    is_multiclass(y, target) && print_tree_illustrations && no_illustrations()
    is_multiclass(y, target) && return fit(BartMulticlassModel, X, y; progress, stop, verbose, wait, options...)
    o = merged(options)
    (o.response_transform === :log || o.quantile !== nothing || o.nonparametric_errors) && return bart_machine_extended(X, y; target, progress, stop, verbose, print_tree_illustrations, wait, options...)
    data, response = problem(X, y, target)
    whole_numbers = nonmissingtype(eltype(y)) <: Integer
    function complete(pointer)
        model = BartModel(pointer, response.classes, o.num_threads)
        print_tree_illustrations && illustrate(model, stop, verbose)
        return model
    end
    made = nothing
    with_problem(data, response, o) do table, y, c, threads
        verbose && show_message(fit_messages(table, c, response.classes, whole_numbers))
        made = fit_or_start(
            out -> ccall(sym(:bart_fit_start), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Ref{Ptr{Cvoid}}), table, y, c, threads, out),
            (progress, user, out) -> ccall(sym(:bart_fit), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                table, y, c, threads, progress, user, out),
            complete, wait, progress, stop)
    end
    return made
end

# Whether a model of y is a multiclass model: more than two classes, as for R's bartMachine()
is_multiclass(y, target) =
    target === nothing && !(nonmissingtype(eltype(y)) <: Real && nonmissingtype(eltype(y)) !== Bool) && length(unique(skipmissing(y))) > 2

# What R prints before it builds a model. The target level is the class whose probability is predicted.
function fit_messages(table, c, classes, whole_numbers::Bool)
    target = classes === nothing ? "1" : string(classes[2])
    return engine_text((buffer, size) -> ccall(sym(:bart_fit_messages), Int32, (Ptr{Cvoid}, Ref{COptions}, Cstring, Int32, Ptr{UInt8}, Ref{Csize_t}),
        table, c, target, classes === nothing && whole_numbers, buffer, size))
end

"""
    replicates(X, y, num_models; target = nothing, progress = nothing, stop = nothing, options...)

`num_models` more models of `y` at the rows of `X` with the same options, with other trees: with the model of [`bart_machine`](@ref) first, they are R's
`bartMachineArr(model, R = num_models + 1)`, bit for bit, as their seeds follow from `seed`. [`predict_bart_machine_arr`](@ref) averages their
predictions. For regression and two classes.
"""
function replicates(X, y, num_models::Integer; target = nothing, progress = nothing, stop = nothing, options...)
    num_models >= 1 || throw(ArgumentError("there must be at least one replicate"))
    o = merged(options)
    data, response = problem(X, y, target)
    out = fill(C_NULL, num_models)
    with_problem(data, response, o) do table, y, c, threads
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_replicates), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ptr{Ptr{Cvoid}}),
                table, y, c, int32(:num_models, num_models), threads, progress, user, out)
        end
    end
    # the engine gives all the models or none
    return [BartModel(p, response.classes, o.num_threads) for p in out]
end

"""
    bart_machine_arr(X, y, num_models = 10; options...)

R's `bartMachineArr(model, R = num_models)`: the model of [`bart_machine`](@ref) and `num_models - 1` [`replicates`](@ref), whose predictions
[`predict_bart_machine_arr`](@ref) averages as R's `predict()` does. The keywords are those of [`replicates`](@ref), and `verbose` as for [`bart_machine`](@ref).
"""
function bart_machine_arr(X, y, num_models::Integer = 10; target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, options...)
    num_models >= 1 || throw(ArgumentError("there must be at least one model"))
    merged(options)  # refuses what is not an option of all of them, before anything is built
    first_model = fit(BartModel, X, y; target, progress, stop, verbose, options...)
    first_model isa BartModel || throw(ArgumentError("an array is of models for regression or two classes"))
    num_models == 1 && return [first_model]
    return [first_model; replicates(X, y, num_models - 1; target, progress, stop, options...)]
end

function problem(X, y, target)
    data, response = Data(X), Response(y, target)
    length(response.y) == data.num_rows || throw(ArgumentError("the response has $(length(response.y)) rows and the data have $(data.num_rows)"))
    return data, response
end

"Calls `f(table, y, options, num_threads)` with the arguments of C that all functions which build models share."
function with_problem(f, data::Data, response::Response, o::NamedTuple)
    y = response.y
    with_table(data) do table
        with_options(o, data, response.classes !== nothing) do c, threads
            GC.@preserve y f(table, pointer(y), c, threads)
        end
    end
end

# ---- files

"""
    bytes(model; version = nothing)

The model as the bytes of a file that bartMachine's packages for all languages read. `BartModel(bytes)` makes a model of them again; `write(path, model)`
and `read(path, BartModel)` do the same with a file.

`version` of the model file: by default that which holds all of the model, 3 for a classification, with the names of its classes, else 2. 2 (the compact
trees) and 1 (the layout of bartMachine 2.2, for programs that read only that: `write(path, bytes(model; version = 1))`) hold no names of
classes. All of them are read.

The names of the classes are texts in it: `true` comes back as `"true"`. The training data are not in it.
"""
function bytes(model::BartModel; version::Union{Nothing, Integer} = nothing)
    v = int32(:version, something(version, 0))
    GC.@preserve model begin
        size = Ref{Csize_t}(0)
        engine() do _, _
            ccall(sym(:bart_serialize_version), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), handle(model), v, C_NULL, size)
        end
        out = Vector{UInt8}(undef, size[])
        engine() do _, _
            ccall(sym(:bart_serialize_version), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), handle(model), v, out, size)
        end
        return resize!(out, size[])
    end
end

function BartModel(data::AbstractVector{UInt8}; num_threads::Integer = Sys.CPU_THREADS)
    data = convert(Vector{UInt8}, data)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine() do _, _
        ccall(sym(:bart_deserialize), Int32, (Ptr{UInt8}, Csize_t, Ref{Ptr{Cvoid}}), data, length(data), out)
    end
    return BartModel(out[], nothing, num_threads)
end

Base.write(io::IO, model::BartModel) = write(io, bytes(model))
Base.read(io::IO, ::Type{BartModel}) = BartModel(read(io))

# ---- what it is

number(model::BartModel, name::Symbol) = GC.@preserve model Int(ccall(sym(name), Int32, (Ptr{Cvoid},), handle(model)))

"Whether the model predicts the probability of a class."
is_classification(model::BartModel) = number(model, :bart_is_classification) != 0
"The number of trees."
num_trees(model::BartModel) = number(model, :bart_num_trees)
"The number of posterior draws."
num_samples(model::BartModel) = number(model, :bart_num_samples)
"The number of features; see [`feature_names`](@ref)."
num_features(model::BartModel) = number(model, :bart_num_features)

"""
    feature_names(model)

The features, which the trees split on: the columns of numbers, an indicator per level of each factor (`color_red`) and, with `missing_indicators`, those
of missing values (`M_x`).
"""
function feature_names(model::BartModel)
    GC.@preserve model begin
        m = handle(model)
        return [unsafe_string(ccall(sym(:bart_feature_name), Cstring, (Ptr{Cvoid}, Int32), m, j)) for j in 0:(num_features(model) - 1)]
    end
end

"""
    training_columns(model)

The columns that new data must have: pairs of a name and the levels of a factor, which are empty for a column of numbers.
"""
function training_columns(model::BartModel)
    GC.@preserve model begin
        m = handle(model)
        return map(0:(number(model, :bart_num_columns) - 1)) do j
            levels = ccall(sym(:bart_column_num_levels), Int32, (Ptr{Cvoid}, Int32), m, j)
            name = unsafe_string(ccall(sym(:bart_column_name), Cstring, (Ptr{Cvoid}, Int32), m, j))
            name => String[unsafe_string(ccall(sym(:bart_column_level), Cstring, (Ptr{Cvoid}, Int32, Int32), m, j, l)) for l in 0:(levels - 1)]
        end
    end
end

"""
    class_names(model)

The two classes of a classification model: the other one and the one whose probability is predicted. Those of a model from a file are
the texts that it holds. `nothing` for regression, and for a model from a file without names until [`set_classes!`](@ref).
"""
class_names(model::BartModel) = model.classes

"""
    set_classes!(model, other, target)

Names the two classes of a classification model that came from a file without their names (of bartMachine 2.2, or of version 1 or 2). `target` is the one whose
probability is predicted. The names of a model that has some must be the same in the same order, else it is an error; the model then has them as they are
given, `true` and not `"true"`.
"""
function set_classes!(model::BartModel, other, target)
    is_classification(model) || throw(ArgumentError("a regression model has no classes"))
    GC.@preserve model set_labels(handle(model), (other, target))
    model.classes = (other, target)
    return model
end

function Base.show(io::IO, model::BartModel)
    isopen(model) || return print(io, "BartModel (closed)")
    names = feature_names(model)
    shown = length(names) <= 6 ? join(names, ", ") : join(names[1:5], ", ") * ", ..."
    kind = is_classification(model) ? "classification" : "regression"
    print(io, "BartModel for $kind: $(num_trees(model)) trees, $(num_samples(model)) posterior draws, $(length(names)) features ($shown)")
end

"""
    summary(model; classes = class_names(model), prob_rule_class = 0.5, new_data = nothing, new_y = nothing)

R's `summary()` (and `print()`) of the model, for every kind of model: the text of R's `summary.bartMachine`, line for line. The REPL shows it for a model (`show` with
`MIME"text/plain"`), as R prints a model; `print(model)` and `show(io, model)` give one line. A classification model names its classes in the
confusion matrix: `classes` are `(other, target)` as [`class_names`](@ref) gives them (the target is R's level coded 1), or `nothing` for "1" and
"0". `prob_rule_class` is the cut-off of the confusion matrix. A model that was read, as in R, has no in-sample statistics. (`classes` and `prob_rule_class` are only for a
`BartModel`.) With `new_data`, rows that the model was not fitted to, and `new_y`, their responses, it also has the held-out errors, as [`summary_values`](@ref).
"""
function Base.summary(model::BartModel; classes = class_names(model), prob_rule_class::Real = 0.5, new_data = nothing, new_y = nothing)
    errors = held_out(model, new_data, new_y, prob_rule_class)
    label_1, label_0 = classes === nothing ? (nothing, nothing) : (string(classes[2]), string(classes[1]))
    size = Ref{Csize_t}(0)
    function call(buffer)
        GC.@preserve model buffer begin
            engine() do _, _
                ccall(sym(:bart_summary), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ptr{UInt8}, Float64, Ptr{UInt8}, Ref{Csize_t}),
                    handle(model), something(label_1, C_NULL), something(label_0, C_NULL), prob_rule_class, buffer, size)
            end
        end
    end
    call(C_NULL)
    text = Vector{UInt8}(undef, size[])
    call(text)
    last = findlast(!=(0x00), text)
    return with_held_out(last === nothing ? "" : String(text[1:last]), errors)
end

"""
    num_rows(model)

The number of rows of the training data; 0 for a model that was read, whose file does not keep it.
"""
num_rows(model::BartModel) = Int(ccall(sym(:bart_num_rows), Int32, (Ptr{Cvoid},), handle(model)))

function Base.show(io::IO, ::MIME"text/plain", model::BartModel)
    isopen(model) || return print(io, "BartModel (closed)")
    print(io, rstrip(summary(model), '\n'))
end

# ---- predictions

# New data in the form of the training data: a column in which everything is missing is of the type that it had there. The other kinds of model that have training_columns() have this method too.
Data(X, model::BartModel) = as_in_training(Data(X), model)
function as_in_training(data::Data, model)
    was_factor = Dict(name => !isempty(levels) for (name, levels) in training_columns(model))
    columns = map(data.columns) do c
        nothing_there = c.is_factor ? isempty(c.levels) : all(isnan, c.numbers)
        nothing_there && get(was_factor, c.name, c.is_factor) != c.is_factor || return c
        return c.is_factor ? Column(c.name, fill(NaN, data.num_rows), Int32[], String[], false) : Column(c.name, Float64[], fill(Int32(-1), data.num_rows), String[], true)
    end
    return Data(data.num_rows, columns)
end

# R's warning about features of new data that the training data did not have (verbose = true); name: the C function for this kind of model
warn_new_data(name::Symbol, model::Ptr{Cvoid}, table) = show_warning(engine_text((buffer, size) ->
    ccall(sym(name), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Ptr{UInt8}, Ref{Csize_t}), model, table, buffer, size)))

# Calls f(model, table, num_threads, out) for new data, with room for per_row numbers per row
function at_rows(f, model::BartModel, X, per_row::Integer, stop, verbose::Bool)
    data = Data(X, model)
    out = Matrix{Float64}(undef, data.num_rows, per_row)
    GC.@preserve model with_table(data) do table
        verbose && warn_new_data(:bart_new_data_warning, handle(model), table)
        engine(; stop) do _, _
            f(handle(model), table, int32(:num_threads, model.num_threads), out)
        end
    end
    return out
end

# How the posterior draws of a row become its prediction (R's summarize_posterior_via): BART_SUMMARIZE_VIA_...
const POSTERIOR_SUMMARIES = (mean = 0, median = 1, mode = 2)

# R's warning about posterior means of a model of log(y) that a few extreme draws rule, always, as in R: such a mean can be wrong by many orders of magnitude; num_unreliable: unreliable_means of the results
warn_unreliable_means(num_unreliable, num_rows::Integer) = show_warning(engine_text((buffer, size) -> ccall(sym(:bart_unreliable_means_warning), Int32,
    (Int32, Int32, Ptr{UInt8}, Ref{Csize_t}), Int32(maximum(num_unreliable)), num_rows, buffer, size)))

"""
    predict(model, X; summarize_posterior_via = :mean, stop = nothing, verbose = false)

The posterior mean at every row of `X`: of the response or, for classification, of the probability of the target class. `X` needs the columns of the
training data, by name and in any order; others are ignored. For a model of a matrix, a matrix.

For a regression, `summarize_posterior_via` can also be `:median` or `:mode`, the peak of a kernel density of the posterior draws of a row, as in R. For most models the three are close. For a
model of log(y) whose noise depends on the predictors (`response_transform = :log` and `heteroskedastic = true`, see [`extended_predictions`](@ref)) use the median: a few extreme draws can make
the mean far too large, which a warning says, always, as in R.

With `verbose = true`, here and in every other function that predicts at new data, a warning names the columns and the levels of factors that the
training data did not have, which predictions ignore, as R's `predict()` does.
"""
function StatsAPI.predict(model::BartModel, X; summarize_posterior_via::Symbol = :mean, stop = nothing, verbose::Bool = false)
    via = code_of(:summarize_posterior_via, POSTERIOR_SUMMARIES, summarize_posterior_via)
    out = at_rows(model, X, 1, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_predict_via), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Int32, Ptr{Float64}), m, table, via, threads, out)
    end
    return vec(out)
end

"""
    predict_bart_machine_arr(models, X; stop = nothing, verbose = false)

The average of the predictions of several models at every row of `X`, as R's `predict()` of a `bartMachineArr` (bit for bit): models of the same
data with different seeds, which must have the same columns and be all for regression or all for classification. It uses the threads of the first
model.
"""
function predict_bart_machine_arr(models::AbstractVector{BartModel}, X; stop = nothing, verbose::Bool = false)
    isempty(models) && throw(ArgumentError("there are no models to average"))
    first_model = first(models)
    data = Data(X, first_model)
    out = Vector{Float64}(undef, data.num_rows)
    GC.@preserve models with_table(data) do table
        handles = Ptr{Cvoid}[handle(m) for m in models]
        verbose && warn_new_data(:bart_new_data_warning, handles[1], table)
        engine(; stop) do _, _
            ccall(sym(:bart_average_prediction), Int32, (Ptr{Ptr{Cvoid}}, Int32, Ptr{Cvoid}, Int32, Ptr{Float64}),
                handles, int32(:num_models, length(models)), table, int32(:num_threads, first_model.num_threads), out)
        end
    end
    return out
end

"""
    predict_class(model, X; prob_rule_class = 0.5)

The class at every row of `X`: the target class where its probability is more than `prob_rule_class`.
"""
function predict_class(model::BartModel, X; prob_rule_class::Real = 0.5, stop = nothing, verbose::Bool = false)
    is_classification(model) || throw(ArgumentError("a regression model has no classes"))
    model.classes === nothing && throw(ArgumentError("the classes of a model from a file have no names: give them with set_classes!()"))
    other, target = model.classes
    return [p > prob_rule_class ? target : other for p in predict(model, X; stop, verbose)]
end

"""
    bart_machine_get_posterior(model, X)

All posterior draws of the mean response or the probability: a row per row of `X` and a column per draw.
"""
function bart_machine_get_posterior(model::BartModel, X; stop = nothing, verbose::Bool = false)
    return at_rows(model, X, num_samples(model), stop, verbose) do m, table, threads, out
        ccall(sym(:bart_posterior), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}), m, table, threads, out)
    end
end

"""
    calc_credible_intervals(model, X; conf_level = 0.95)

Intervals that hold the mean response, or the probability, with the posterior probability `conf_level`: a row per row of `X`, with the lower and the upper end.
"""
function calc_credible_intervals(model::BartModel, X; conf_level::Real = 0.95, stop = nothing, verbose::Bool = false)
    return at_rows(model, X, 2, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_credible_intervals), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Float64, Int32, Ptr{Float64}), m, table, conf_level, threads, out)
    end
end

"""
    calc_prediction_intervals(model, X; conf_level = 0.95, num_draws_per_row = 0)

Intervals that hold a new response with probability `conf_level` (regression): a row per row of `X`, with the lower and the upper end. They are the exact
quantiles of the posterior predictive distribution or, with `num_draws_per_row`, those of so many simulated responses per row.
"""
function calc_prediction_intervals(model::BartModel, X; conf_level::Real = 0.95, num_draws_per_row::Integer = 0, stop = nothing,
        verbose::Bool = false)
    return at_rows(model, X, 2, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_prediction_intervals), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Float64, Int32, Int32, Ptr{Float64}),
            m, table, conf_level, int32(:num_draws_per_row, num_draws_per_row), threads, out)
    end
end

# The position of a feature, given by its name or by the position itself
function feature_at(model, j)
    names = feature_names(model)
    j isa Integer && (j in eachindex(names) || throw(ArgumentError("the model has $(length(names)) features, and no feature $j")))
    at = j isa Integer ? Int(j) : findfirst(==(String(j)), names)
    at === nothing && throw(ArgumentError("the model has no feature \"$j\""))
    return at
end

"""
    pd_plot(model, X, j, values; conf_level = 0.95, plot = true, stop = nothing)

Partial dependence, as R's `pd_plot()`: the average over the rows of `X` of the prediction when the feature `j` (one of [`feature_names`](@ref), or its
position there, from 1) has each of `values`. For classification it is on the probit scale.

Returns `(; values, averages, figure)`: `averages` has a row per value and a column per posterior draw, and `figure`, a [`Figure`](@ref), shows their means
with central intervals of the level `conf_level` (`nothing` with `plot = false`).
"""
function pd_plot(model::BartModel, X, j, values::AbstractVector{<:Real}; conf_level::Real = 0.95, plot::Bool = true, stop = nothing)
    at = feature_at(model, j)
    data = Data(X, model)
    values = convert(Vector{Float64}, values)
    out = Matrix{Float64}(undef, length(values), num_samples(model))
    GC.@preserve model with_table(data) do table
        engine(; stop) do _, _
            ccall(sym(:bart_partial_dependence), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}, Int32, Int32, Ptr{Float64}),
                handle(model), table, at - 1, values, length(values), int32(:num_threads, model.num_threads), out)
        end
    end
    figure = plot ? partial_dependence_figure(values, out, feature_names(model)[at]; conf_level, classification = is_classification(model)) : nothing
    return (; values, averages = out, figure)
end

"""
    bart_predict_for_test_data(model::BartModel, new_data, new_y; prob_rule_class = 0.5, summarize_posterior_via = :mean, verbose = false)
    bart_predict_for_test_data(model::BartMulticlassModel, new_data, new_y; verbose = false)

R's `bart_predict_for_test_data()`: the predictions at the rows of `new_data` and their errors for the responses `new_y`, as one `NamedTuple`. Of a
regression `y_hat`, `e` (the errors `new_y - y_hat`) and what [`regression_errors`](@ref) gives (`L1`, `L2`, `rmse`, `pseudo_rsq`); of a classification `y_hat`, the predicted classes, `p_hat`,
the probabilities of the target class, and what [`classification_errors`](@ref) gives with the cut-off `prob_rule_class` (`counts`, with the target class
first, `misclassified`, `brier`, `log_loss`); of three or more classes `p_hat` is the matrix of the probabilities, and `y_hat` the most probable classes.
`summarize_posterior_via` is that of [`predict`](@ref), for a regression; the errors are those of these predictions.
"""
function bart_predict_for_test_data(model::BartModel, new_data, new_y::AbstractVector; prob_rule_class::Real = 0.5, summarize_posterior_via::Symbol = :mean,
        verbose::Bool = false)
    if !is_classification(model)
        y_hat = predict(model, new_data; summarize_posterior_via, verbose)
        return merge((; y_hat, e = new_y .- y_hat), regression_errors(new_y, y_hat))
    end
    model.classes === nothing && throw(ArgumentError("the classes of a model from a file have no names: give them with set_classes!()"))
    other, target = model.classes
    any(ismissing, new_y) && throw(ArgumentError("new_y has missing values"))
    unknown = setdiff(unique(new_y), model.classes)
    isempty(unknown) || throw(ArgumentError("new_y has levels the model was not trained on: $(join(unknown, ", "))"))
    p_hat = predict(model, new_data; summarize_posterior_via, verbose)
    errors = classification_errors(Float64.(new_y .== target), p_hat; prob_rule_class)
    return merge((; y_hat = [p > prob_rule_class ? target : other for p in p_hat], p_hat), errors)
end

# ---- what is in it

function filled(model::BartModel, name::Symbol, out::Array)
    GC.@preserve model engine() do _, _
        ccall(sym(name), Int32, (Ptr{Cvoid}, Ptr{Cvoid}), handle(model), out)
    end
    return out
end

"The posterior draws of sigma^2, the variance of the errors (regression)."
get_sigsqs(model::BartModel) = filled(model, :bart_sigsqs, Vector{Float64}(undef, num_samples(model)))

"""
    tree_shapes(model)

`(; depths, num_nodes)`: the depth of the deepest leaf and the number of nodes of every tree, as matrices with a row per draw and a column per tree.
"""
function tree_shapes(model::BartModel)
    depths, num_nodes = (Matrix{Int32}(undef, num_samples(model), num_trees(model)) for _ in 1:2)
    GC.@preserve model engine() do _, _
        ccall(sym(:bart_tree_shapes), Int32, (Ptr{Cvoid}, Ptr{Int32}, Ptr{Int32}), handle(model), depths, num_nodes)
    end
    return (; depths, num_nodes)
end

"""
    num_iterations(model)

The iterations of each chain, the burn-in included: the length of the record of the sampler. A model has the record only in the session that built it:
for a model from a file this is 0, and [`sigsq_record`](@ref), [`acceptance_record`](@ref) and the plots of them fail.
"""
num_iterations(model::BartModel) = number(model, :bart_num_iterations)
"The number of chains."
num_chains(model::BartModel) = number(model, :bart_num_chains)
"The iterations of each chain that were thrown away."
num_burn_in(model::BartModel) = number(model, :bart_num_burn_in)

"sigma^2 after every iteration, the burn-in included (regression): a column per chain; row 1 is the start."
sigsq_record(model::BartModel) = filled(model, :bart_sigsq_record, Matrix{Float64}(undef, num_iterations(model) + 1, num_chains(model)))
"The share of the trees whose proposal was accepted in every iteration: a column per chain; row 1 is 0."
acceptance_record(model::BartModel) = filled(model, :bart_acceptance_record, Matrix{Float64}(undef, num_iterations(model) + 1, num_chains(model)))

# Whether R's argument type asks for the trees that use a feature, and not for its splits
function count_trees_of(type::Symbol)
    type in (:splits, :trees) || throw(ArgumentError("type must be :splits or :trees"))
    return type === :trees
end

# The same for the functions with the argument type
function counted(model::BartModel, name::Symbol, type::Symbol, out::Array)
    count_trees = count_trees_of(type)
    GC.@preserve model engine((_, _) -> ccall(sym(name), Int32, (Ptr{Cvoid}, Int32, Ptr{Cvoid}), handle(model), count_trees, out))
    return out
end

"""
    get_var_counts_over_chain(model; type = :splits)

How often the trees split on each feature, or with `type = :trees` how many trees do (R's `get_var_counts_over_chain()`): a row per draw
and a column per feature.
"""
get_var_counts_over_chain(model::BartModel; type::Symbol = :splits) =
    counted(model, :bart_inclusion_counts, type, Matrix{Int32}(undef, num_samples(model), num_features(model)))

"""
    get_var_props_over_chain(model; type = :splits)

The share of every feature among the splits of all draws, or with `type = :trees` among the uses by trees (R's `get_var_props_over_chain()`), as pairs
of a name and a share. The shares are `NaN`, as in R, if no tree has a split.
"""
get_var_props_over_chain(model::BartModel; type::Symbol = :splits) =
    feature_names(model) .=> counted(model, :bart_inclusion_shares, type, Vector{Float64}(undef, num_features(model)))

"""
    split_probabilities(model)

The posterior means of the probabilities with which the sparse prior (the option `sparse`) proposes each feature for a split (R's
`fit\$split_probs`), as pairs of a name and a probability. An `ArgumentError` for a model without that prior and for one from a file, which does not
hold them.
"""
split_probabilities(model::BartModel) = feature_names(model) .=> filled(model, :bart_split_probabilities, Vector{Float64}(undef, num_features(model)))

"""
    split_concentrations(model)

The draws of the concentration of the Dirichlet distribution of the [`split_probabilities`](@ref) (R's `fit\$split_concentrations`) after every
iteration, the burn-in included: a column per chain; row 1 is the start. It fails for the same models.
"""
split_concentrations(model::BartModel) =
    filled(model, :bart_split_concentrations, Matrix{Float64}(undef, num_iterations(model) + 1, num_chains(model)))

"How many trees split on one feature below a split on another. Only elements (i, j) with i <= j are counted; the others are 0."
interaction_counts(model::BartModel) = filled(model, :bart_interaction_counts, Matrix{Int32}(undef, num_features(model), num_features(model)))

"""
    convergence(model)

`(; rhat, ess_bulk, ess_tail)` of the draws of sigma^2 or, for classification, of the number of leaves: the split R-hat, which is near 1 when the
chains agree (that of sigma^2 is often large and is no reason by itself for a longer burn-in, which can predict better or worse; [`summary`](@ref) has that of f(x)), and the numbers of independent draws that would tell as much about the center and the
tails of the distribution.
"""
function convergence(model::BartModel)
    out = filled(model, :bart_convergence, Vector{Float64}(undef, 3))
    return (; rhat = out[1], ess_bulk = out[2], ess_tail = out[3])
end
