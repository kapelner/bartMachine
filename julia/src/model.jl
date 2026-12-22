"""
    BartModel

A fitted model: posterior draws of sums of trees. Make one with [`fit`](@ref), or read one from a file with `read(path, BartModel)` or from its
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
        return finalizer(close, new(pointer, classes, num_threads))
    end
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
    fit(BartModel, X, y; target = nothing, progress = nothing, stop = nothing, verbose = false, options...)

Builds a model of `y` at the rows of `X`.

- `X`: a table (a `DataFrame`, a `NamedTuple` of vectors, anything of Tables.jl) or a matrix, whose columns are then called `x1`, `x2`, .... Columns of real
  numbers are numbers, all others factors. `missing` and `NaN` are missing values, which need `use_missing_data = true`.
- `y`: real numbers for regression. Anything else, such as strings or `Bool`, for classification: with two classes the model predicts the
  probability of `target`, by default the second when their texts are sorted (`"yes"`, `true`); more than two classes (and no `target`) give a
  [`BartMulticlassModel`](@ref), as R's `bartMachine()` does.
- `progress`: a function that is called now and then with the share of the work that is done. If it returns `false`, the call stops with an
  `InterruptException`.
- `stop`: a [`StopFlag`](@ref), with which another task stops the call. Ctrl+C stops it too.
- `verbose`: print what R's `bartMachine(verbose = TRUE)` prints before the sampler starts.
- `options`: see [`default_options`](@ref), for example `num_trees = 100, seed = 1`.

```jldoctest
julia> using BartMachine

julia> x = collect(0.01:0.01:1); X = (; x, group = [isodd(i) ? "a" : "b" for i in 1:100]);

julia> y = 5 .* x .+ 2 .* (X.group .== "a");

julia> model = fit(BartModel, X, y; seed = 1, num_chains = 2);

julia> print(model)
BartModel for regression: 50 trees, 1000 posterior draws, 3 features (x, group_a, group_b)

julia> round.(predict(model, (x = [0.5], group = ["a"])), digits = 1)
1-element Vector{Float64}:
 4.5
```
"""
function StatsAPI.fit(::Type{BartModel}, X, y; target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, options...)
    is_multiclass(y, target) && return fit(BartMulticlassModel, X, y; progress, stop, verbose, options...)
    o = merged(options)
    data, response = problem(X, y, target)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    whole_numbers = nonmissingtype(eltype(y)) <: Integer
    with_problem(data, response, o) do table, y, c, threads
        verbose && show_message(fit_messages(table, c, response.classes, whole_numbers))
        engine(; progress, stop) do progress, user
            ccall(sym(:bart_fit), Int32, (Ptr{Cvoid}, Ptr{Float64}, Ref{COptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
                table, y, c, threads, progress, user, out)
        end
    end
    return BartModel(out[], response.classes, o.num_threads)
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

`num_models` more models of `y` at the rows of `X` with the same options, with other trees: with the model of [`fit`](@ref) first, they are R's
`bartMachineArr(model, R = num_models + 1)`, bit for bit, as their seeds follow from `seed`. [`average_prediction`](@ref) averages their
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
    fit_array(X, y, num_models = 10; options...)

R's `bartMachineArr(model, R = num_models)`: the model of [`fit`](@ref) and `num_models - 1` [`replicates`](@ref), whose predictions
[`average_prediction`](@ref) averages as R's `predict()` does. The keywords are those of [`replicates`](@ref), and `verbose` as for [`fit`](@ref).
"""
function fit_array(X, y, num_models::Integer = 10; target = nothing, progress = nothing, stop = nothing, verbose::Bool = false, options...)
    num_models >= 1 || throw(ArgumentError("there must be at least one model"))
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
    bytes(model; version = 2)

The model as the bytes of a file that bartMachine's packages for all languages read. `BartModel(bytes)` makes a model of them again; `write(path, model)`
and `read(path, BartModel)` do the same with a file.

`version` of the model file: 2 (the compact trees), or 1 (the layout of bartMachine 2.2, for programs that read only that:
`write(path, bytes(model; version = 1))`). Both are read.

The training data are not in it, **nor are the names of the two classes** of a classification model: keep them, and give them to
[`set_classes!`](@ref) after reading.
"""
function bytes(model::BartModel; version::Integer = 2)
    v = int32(:version, version)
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

The two classes of a classification model: the other one and the one whose probability is predicted. `nothing` for regression, and for a model from a
file until [`set_classes!`](@ref).
"""
class_names(model::BartModel) = model.classes

"""
    set_classes!(model, other, target)

Names the two classes of a classification model that came from a file, which does not hold them. `target` is the one whose probability is predicted.
"""
function set_classes!(model::BartModel, other, target)
    is_classification(model) || throw(ArgumentError("a regression model has no classes"))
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
    summary_text(model; classes = class_names(model), prob_rule = 0.5)

R's `summary()` (and `print()`) of the model: the text of R's `summary.bartMachine`, line for line. The REPL shows it for a model (`show` with
`MIME"text/plain"`), as R prints a model; `print(model)` and `show(io, model)` give one line. A classification model names its classes in the
confusion matrix: `classes` are `(other, target)` as [`class_names`](@ref) gives them (the target is R's level coded 1), or `nothing` for "1" and
"0". `prob_rule` is the cut-off of the confusion matrix (R's `prob_rule_class`). A model that was read, as in R, has no in-sample statistics.
"""
function summary_text(model::BartModel; classes = class_names(model), prob_rule::Real = 0.5)
    label_1, label_0 = classes === nothing ? (nothing, nothing) : (string(classes[2]), string(classes[1]))
    size = Ref{Csize_t}(0)
    function call(buffer)
        GC.@preserve model buffer begin
            engine() do _, _
                ccall(sym(:bart_summary), Int32, (Ptr{Cvoid}, Ptr{UInt8}, Ptr{UInt8}, Float64, Ptr{UInt8}, Ref{Csize_t}),
                    handle(model), something(label_1, C_NULL), something(label_0, C_NULL), prob_rule, buffer, size)
            end
        end
    end
    call(C_NULL)
    text = Vector{UInt8}(undef, size[])
    call(text)
    last = findlast(!=(0x00), text)
    return last === nothing ? "" : String(text[1:last])
end

"""
    num_rows(model)

The number of rows of the training data; 0 for a model that was read, whose file does not keep it.
"""
num_rows(model::BartModel) = Int(ccall(sym(:bart_num_rows), Int32, (Ptr{Cvoid},), handle(model)))

function Base.show(io::IO, ::MIME"text/plain", model::BartModel)
    isopen(model) || return print(io, "BartModel (closed)")
    print(io, rstrip(summary_text(model), '\n'))
end

# ---- predictions

# New data in the form of the training data: a column in which everything is missing is a column of numbers if it was one.
function Data(X, model::BartModel)
    data = Data(X)
    was_factor = Dict(name => !isempty(levels) for (name, levels) in training_columns(model))
    columns = map(data.columns) do c
        c.is_factor && isempty(c.levels) && !get(was_factor, c.name, true) ? Column(c.name, fill(NaN, data.num_rows), Int32[], String[], false) : c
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

"""
    predict(model, X; stop = nothing, verbose = false)

The posterior mean at every row of `X`: of the response or, for classification, of the probability of the target class. `X` needs the columns of the
training data, by name and in any order; others are ignored. For a model of a matrix, a matrix.

With `verbose = true`, here and in every other function that predicts at new data, a warning names the columns and the levels of factors that the
training data did not have, which predictions ignore, as R's `predict()` does.
"""
function StatsAPI.predict(model::BartModel, X; stop = nothing, verbose::Bool = false)
    out = at_rows(model, X, 1, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_predict), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}), m, table, threads, out)
    end
    return vec(out)
end

"""
    average_prediction(models, X; stop = nothing, verbose = false)

The average of the predictions of several models at every row of `X`, as R's `predict()` of a `bartMachineArr` (bit for bit): models of the same
data with different seeds, which must have the same columns and be all for regression or all for classification. It uses the threads of the first
model.
"""
function average_prediction(models::AbstractVector{BartModel}, X; stop = nothing, verbose::Bool = false)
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
    predict_classes(model, X; prob_rule = 0.5)

The class at every row of `X`: the target class where its probability is more than `prob_rule` (R's `prob_rule_class`).
"""
function predict_classes(model::BartModel, X; prob_rule::Real = 0.5, stop = nothing, verbose::Bool = false)
    is_classification(model) || throw(ArgumentError("a regression model has no classes"))
    model.classes === nothing && throw(ArgumentError("the classes of a model from a file have no names: give them with set_classes!()"))
    other, target = model.classes
    return [p > prob_rule ? target : other for p in predict(model, X; stop, verbose)]
end

"""
    posterior(model, X)

All posterior draws of the mean response or the probability: a row per row of `X` and a column per draw.
"""
function posterior(model::BartModel, X; stop = nothing, verbose::Bool = false)
    return at_rows(model, X, num_samples(model), stop, verbose) do m, table, threads, out
        ccall(sym(:bart_posterior), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}), m, table, threads, out)
    end
end

"""
    credible_intervals(model, X; conf_level = 0.95)

Intervals that hold the mean response, or the probability, with the posterior probability `conf_level`: a row per row of `X`, with the lower and the upper end.
"""
function credible_intervals(model::BartModel, X; conf_level::Real = 0.95, stop = nothing, verbose::Bool = false)
    return at_rows(model, X, 2, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_credible_intervals), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Float64, Int32, Ptr{Float64}), m, table, conf_level, threads, out)
    end
end

"""
    prediction_intervals(model, X; conf_level = 0.95, num_draws_per_row = 0)

Intervals that hold a new response with probability `conf_level` (regression): a row per row of `X`, with the lower and the upper end. They are the exact
quantiles of the posterior predictive distribution or, with `num_draws_per_row`, those of so many simulated responses per row.
"""
function prediction_intervals(model::BartModel, X; conf_level::Real = 0.95, num_draws_per_row::Integer = 0, stop = nothing,
        verbose::Bool = false)
    return at_rows(model, X, 2, stop, verbose) do m, table, threads, out
        ccall(sym(:bart_prediction_intervals), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Float64, Int32, Int32, Ptr{Float64}),
            m, table, conf_level, int32(:num_draws_per_row, num_draws_per_row), threads, out)
    end
end

"""
    partial_dependence(model, X, feature, values)

The average over the rows of `X` of the prediction when `feature` (one of [`feature_names`](@ref)) has each of `values`: a row per value and a column
per posterior draw. For classification it is on the probit scale.
"""
function partial_dependence(model::BartModel, X, feature, values::AbstractVector{<:Real}; stop = nothing)
    j = findfirst(==(String(feature)), feature_names(model))
    j === nothing && throw(ArgumentError("the model has no feature \"$feature\""))
    data = Data(X, model)
    values = convert(Vector{Float64}, values)
    out = Matrix{Float64}(undef, length(values), num_samples(model))
    GC.@preserve model with_table(data) do table
        engine(; stop) do _, _
            ccall(sym(:bart_partial_dependence), Int32, (Ptr{Cvoid}, Ptr{Cvoid}, Int32, Ptr{Float64}, Int32, Int32, Ptr{Float64}),
                handle(model), table, j - 1, values, length(values), int32(:num_threads, model.num_threads), out)
        end
    end
    return out
end

# ---- what is in it

function filled(model::BartModel, name::Symbol, out::Array)
    GC.@preserve model engine() do _, _
        ccall(sym(name), Int32, (Ptr{Cvoid}, Ptr{Cvoid}), handle(model), out)
    end
    return out
end

"The posterior draws of sigma^2, the variance of the errors (regression)."
sigsqs(model::BartModel) = filled(model, :bart_sigsqs, Vector{Float64}(undef, num_samples(model)))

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

# The same for the functions with count_trees
function counted(model::BartModel, name::Symbol, count_trees::Bool, out::Array)
    GC.@preserve model engine((_, _) -> ccall(sym(name), Int32, (Ptr{Cvoid}, Int32, Ptr{Cvoid}), handle(model), count_trees, out))
    return out
end

"""
    split_counts(model; count_trees = false)

How often the trees split on each feature, or with `count_trees` how many trees do (R's `get_var_counts_over_chain(type = "trees")`): a row per draw
and a column per feature.
"""
split_counts(model::BartModel; count_trees::Bool = false) =
    counted(model, :bart_inclusion_counts, count_trees, Matrix{Int32}(undef, num_samples(model), num_features(model)))

"""
    inclusion_proportions(model; count_trees = false)

The share of every feature among the splits of all draws, or with `count_trees` among the uses by trees (R's `get_var_props_over_chain()`), as pairs
of a name and a share. The shares are `NaN`, as in R, if no tree has a split.
"""
inclusion_proportions(model::BartModel; count_trees::Bool = false) =
    feature_names(model) .=> counted(model, :bart_inclusion_shares, count_trees, Vector{Float64}(undef, num_features(model)))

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
chains agree (more than about 1.05 asks for a longer burn-in), and the numbers of independent draws that would tell as much about the center and the
tails of the distribution.
"""
function convergence(model::BartModel)
    out = filled(model, :bart_convergence, Vector{Float64}(undef, 3))
    return (; rhat = out[1], ess_bulk = out[2], ess_tail = out[3])
end
