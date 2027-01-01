# Models that are built in the background: R's bartMachine(wait = FALSE), bart_machine_progress(), bart_machine_watch(), bart_machine_stop() and bart_machine_wait(). The thread is the
# engine's own, never uses Julia, and has a copy of all data

"""
    BartMachineBuild

A model that is being built in the background, made by [`bart_machine`](@ref), [`bart_machine_cv`](@ref) or any other function that builds a model with `wait = false`. It is no model
yet: [`bart_machine_wait`](@ref) returns that. `print(build)` shows how far it is. The build ends with the program, when nothing refers to this object any more, or
with `close(build)`.
"""
mutable struct BartMachineBuild
    pointer::Ptr{Cvoid}
    complete::Any  # complete(model, build) makes what bart_machine_wait() returns, of the engine's model; nothing afterwards
    model::Any
    taking::ReentrantLock  # so that all who wait get the same model
    # bart_build_free() does not wait for the thread, so that the garbage collector may call it
    BartMachineBuild(pointer::Ptr{Cvoid}, complete) = finalizer(close, new(pointer, complete, nothing, ReentrantLock()))
end

function Base.close(build::BartMachineBuild)
    pointer, build.pointer = build.pointer, C_NULL
    ccall(sym(:bart_build_free), Cvoid, (Ptr{Cvoid},), pointer)
    return nothing
end
Base.isopen(build::BartMachineBuild) = build.pointer != C_NULL
function handle(build::BartMachineBuild)
    isopen(build) || throw(ArgumentError("the build is closed"))
    return build.pointer
end

# What wait = false cannot be used with
function check_background(wait::Bool, progress, stop)
    wait || (progress === nothing && stop === nothing) ||
        throw(ArgumentError("progress and stop are for wait = true: use bart_machine_progress() and bart_machine_stop() of the build instead"))
    return nothing
end

"Waits for the fit `complete(out[])` or, with `wait = false`, returns the build. `start` and `fit` get where the engine puts what it makes."
function fit_or_start(start, fit, complete, wait::Bool, progress, stop)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    if wait
        engine((progress, user) -> fit(progress, user, out); progress, stop)
        return complete(out[])
    end
    engine((_, _) -> start(out))
    return BartMachineBuild(out[], (pointer, _) -> complete(pointer))
end

# Starts a cross-validation; model_of(pointer, extended) makes the model of the engine's, illustrate_it(model) draws its trees if that was asked for
function start_cv(start, model_of, illustrate_it, verbose::Bool)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> start(out))
    build = BartMachineBuild(out[], function (pointer, build)
        model = model_of(pointer, build_kind(build) == 1)
        illustrate_it(model)
        return cv_result(model, take_results(from_build(:bart_build_stats, build)))
    end)
    verbose && show_message("bartMachine cross-validates in the background...\n")
    return build
end

# What the C function `name`(build, out) puts into out
function from_build(name::Symbol, build::BartMachineBuild)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve build engine((_, _) -> ccall(sym(name), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(build), out))
    return out[]
end
results_of(build::BartMachineBuild, convergence::Bool) = from_build(convergence ? :bart_build_progress_convergence : :bart_build_progress, build)

# BART_OF_...; -1 as long as a cross-validation has not chosen between a plain and a heteroskedastic model
build_kind(build::BartMachineBuild) = GC.@preserve build Int(ccall(sym(:bart_build_kind), Int32, (Ptr{Cvoid},), handle(build)))
const TAKE_MODEL = Dict(0 => :bart_build_model, 1 => :bart_build_extended, 2 => :bart_build_multiclass, 3 => :bart_build_wrapper, 4 => :bart_build_bcf)
build_text(r::Ptr{Cvoid}, whole::Bool) =
    engine_text((buffer, size) -> ccall(sym(:bart_build_text), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), r, whole, buffer, size))

"""
    bart_machine_progress(build; verbose = false, convergence = true)

How far a model is that is built in the background, and how well its chains agree so far (R's `bart_machine_progress()`): `iterations` (what each chain has done, burn-in included), `num_iterations` (what each will do),
`num_samples_completed` (the draws after the burn-in so far, of all chains), `num_samples` (asked for), `progress` (the share of the iterations that is done), `done` (whether
nothing runs any more), `stopped` (whether [`bart_machine_stop`](@ref) ended it), `failed` (whether an error did, which [`bart_machine_wait`](@ref) throws),
`time_elapsed_in_min` and `time_remaining_estimate` (minutes; `nothing` before the first iteration, after a stop and when done). `verbose = true` also prints it, as R does.

The others are `nothing` where they do not apply:

- `models`: the names of the models, if several belong together (propensity scores and outcome, the types of event, the parts of a hurdle model, the binary models of the sequential
  multiclass method). `iterations` is then a matrix with a row per chain and a column per model, `num_iterations` has a number per model, `num_samples_completed` counts the draws that
  all of them have (for causal effects those of the outcome), and `progress` is about the share of all the work.
- `cross_validated`: of [`bart_machine_cv`](@ref), about the share of the cross-validation that is done. `iterations` and `num_samples_completed` are those of the model after it.
- `convergence`: of the draws after the burn-in so far, the same number from every chain: `diagnostics`, a table with the columns `quantity`, `rhat`, `ess_bulk` and `ess_tail` (of `"f(x)"`,
  the largest R-hat and the smallest effective sizes of `num_rows` training rows, and, if the model has a single one, of `"sigma^2"`), `num_rows`, `num_chains`, `num_draws_per_chain`,
  `every` (if more than 1, only 1 of every so many draws was used) and `reason` (why there are no numbers, or `nothing`).
- `sampling_error`: that of the mean prediction, as a share of the variance of y. It falls as chains or draws are added and is no sign of convergence.

The last two are for the models of [`bart_machine`](@ref) for up to two classes, [`bart_machine_extended`](@ref) and [`bart_machine_ordinal`](@ref) (which has no sampling error). They can take
a second or two when there are many draws; `convergence = false` leaves them out. They only inform: a small R-hat does not prove convergence, and stopping when it looks good makes it
too optimistic.
"""
function bart_machine_progress(build::BartMachineBuild; verbose::Bool = false, convergence::Bool = true)
    r, text = results_after(r -> verbose ? build_text(r, false) : "", results_of(build, convergence))
    show_message(text)
    return progress_of(r)
end

# The results of the engine, by name, as bart_machine_progress() returns them
function progress_of(r)
    several = haskey(r, :models)
    seen = nothing
    if haskey(r, :convergence_quantity)
        reason = only(r.convergence_reason)
        seen = (; diagnostics = (; quantity = r.convergence_quantity, rhat = r.convergence_rhat, ess_bulk = r.convergence_ess_bulk, ess_tail = r.convergence_ess_tail),
            num_rows = Int(r.convergence_num_rows[1]), num_chains = Int(r.convergence_num_chains[1]), num_draws_per_chain = Int(r.convergence_num_draws_per_chain[1]),
            every = Int(r.convergence_every[1]), reason = isempty(reason) ? nothing : reason)
    end
    sampling_error = haskey(r, :sampling_error) ? r.sampling_error[1] : NaN
    remaining = r.time_remaining_estimate[1]
    return (; iterations = Int.(r.iterations), num_iterations = several ? Int.(r.num_iterations) : Int(r.num_iterations[1]), num_samples_completed = Int(r.num_samples_completed[1]),
        num_samples = Int(r.num_samples[1]), progress = r.progress[1], done = r.done[1] != 0, stopped = r.stopped[1] != 0, failed = r.failed[1] != 0,
        time_elapsed_in_min = r.time_elapsed_in_min[1], time_remaining_estimate = isnan(remaining) ? nothing : remaining,
        models = several ? r.models : nothing, cross_validated = haskey(r, :cross_validated) ? r.cross_validated[1] : nothing, convergence = seen,
        sampling_error = isnan(sampling_error) ? nothing : sampling_error)
end

# The figure of a progress with its draws; nothing before the first iteration
function draws_figure(r::Ptr{Cvoid})
    out = Ref{Ptr{Cvoid}}(C_NULL)
    engine((_, _) -> ccall(sym(:bart_plot_build), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), r, out))
    return out[] == C_NULL ? nothing : Figure(to -> (to[] = out[]; Int32(0)))
end

"""
    bart_machine_watch([on_plot,] build; time_delay_in_seconds = 5, verbose = false)

Plots the draws so far until the build has ended (R's `bart_machine_watch()`): sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a gray
line at the end of the burn-in and the convergence so far as subtitle. `on_plot` gets every plot: a function of what [`bart_machine_progress`](@ref) returns with two more fields,
`figure`, the plot as a [`Figure`](@ref), and `draws`, a table with the columns `chain`, `iteration` (0 is the start), `sigsq` (if the model has a single sigma^2) and `num_leaves` (of all
trees). It may show the figure or write it to a file, and ends the watching when it returns `false`:

```julia
bart_machine_watch(build; time_delay_in_seconds = 1) do now
    display(now.figure)       # with Plots.jl: display(plot(now.figure))
end
```

Returns the last of them; its `figure` is `nothing` if no chain had begun, when `on_plot` is not called either. `time_delay_in_seconds` is at least 0.1, and with `nothing` there is one
plot. `verbose = true` also prints the progress every time, as R does. Other tasks run meanwhile. Ctrl+C ends the watching, not the build, and watching does not change the model. An error for the kinds of
model that do not show their draws while they are built, those whose progress has no `convergence`.
"""
function bart_machine_watch(on_plot, build::BartMachineBuild; time_delay_in_seconds::Union{Real, Nothing} = 5, verbose::Bool = false)
    time_delay_in_seconds === nothing || 0.1 <= time_delay_in_seconds < Inf ||
        throw(ArgumentError("time_delay_in_seconds must be at least 0.1, or nothing to plot once"))
    while true
        r, figure = results_after(from_build(:bart_build_progress_draws, build)) do r
            verbose && show_message(build_text(r, false))
            draws_figure(r)
        end
        draws = (; chain = Int.(r.draws_chain), iteration = Int.(r.draws_iteration))
        haskey(r, :draws_sigsq) && (draws = (; draws..., sigsq = r.draws_sigsq))
        now = (; progress_of(r)..., draws = (; draws..., num_leaves = Int.(r.draws_num_leaves)), figure)
        go_on = on_plot === nothing || figure === nothing || on_plot(now) !== false
        (now.done || time_delay_in_seconds === nothing || !go_on) && return now
        until = time() + time_delay_in_seconds
        while time() < until && !has_ended(build)
            sleep(0.01)  # and not in the engine, where this thread's other tasks would wait too
        end
    end
end
bart_machine_watch(build::BartMachineBuild; options...) = bart_machine_watch(nothing, build; options...)

function has_ended(build::BartMachineBuild)
    done = Ref{Int32}(0)
    GC.@preserve build engine((_, _) -> ccall(sym(:bart_build_wait), Int32, (Ptr{Cvoid}, Cdouble, Ref{Int32}), handle(build), 0, done))
    return done[] != 0
end

"""
    bart_machine_stop(build; verbose = false)

Ends a build early and returns it at once (R's `bart_machine_stop()`). [`bart_machine_wait`](@ref) then gives the model with the draws that were made after the burn-in, the same
number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its
`seed`, `num_chains` and `num_samples` gives. A build that has ended stays as it is. A [`StopFlag`](@ref), in contrast, gives a fit up.

The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model of a
cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
"""
function bart_machine_stop(build::BartMachineBuild; verbose::Bool = false)
    was_running = Ref{Int32}(0)
    GC.@preserve build engine((_, _) -> ccall(sym(:bart_build_stop), Int32, (Ptr{Cvoid}, Ref{Int32}), handle(build), was_running))
    verbose && show_message(unsafe_string(ccall(sym(:bart_build_stop_text), Cstring, (Int32,), was_running[])))
    return build
end

"""
    bart_machine_wait(build)

Waits until a model is built and returns it (R's `bart_machine_wait()`), the same one every time: what the function that started it returns with `wait = true`, for [`bart_machine_cv`](@ref)
its named tuple. With a `seed` it is the model that `wait = true` gives. Other tasks run meanwhile. Ctrl+C ends the waiting, not the build. An error if the build failed, or was stopped
before there was a model: before the burn-in was over, while propensity scores were estimated or during a cross-validation.
"""
function bart_machine_wait(build::BartMachineBuild)
    build.complete === nothing && return build.model
    while !has_ended(build)
        sleep(0.01)  # and not in the engine, where this thread's other tasks would wait too
    end
    return lock(build.taking) do
        if build.complete !== nothing  # else another task was first
            # without a kind there is no model, and this function has the error
            build.model = build.complete(from_build(get(TAKE_MODEL, build_kind(build), :bart_build_model), build), build)
            build.complete = nothing
        end
        build.model
    end
end

for f in (:bart_machine_progress, :bart_machine_watch, :bart_machine_stop, :bart_machine_wait)
    @eval $f(::Union{BartModel, BartMulticlassModel, BartWrapperModel, BartExtendedModel, BartBcfModel}; _...) =
        throw(ArgumentError("build must be what a function that builds a model returns with wait = false; this model is complete already."))
end

function Base.show(io::IO, build::BartMachineBuild)
    isopen(build) || return print(io, "BartMachineBuild (closed)")
    _, text = results_after(r -> build_text(r, true), results_of(build, true))
    return print(io, rstrip(text))
end
