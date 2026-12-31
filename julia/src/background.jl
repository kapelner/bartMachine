# Models that are built in the background: R's bartMachine(wait = FALSE), bart_machine_progress(), bart_machine_stop() and bart_machine_wait(). The thread is the
# engine's own, never uses Julia, and has a copy of all data

"""
    BartMachineBuild

A model that is being built in the background, made by [`bart_machine`](@ref), [`bart_machine_extended`](@ref) or [`bart_machine_ordinal`](@ref) with `wait = false`. It is no model
yet: [`bart_machine_wait`](@ref) returns that. `print(build)` shows how far it is. The build ends with the program, when nothing refers to this object any more, or
with `close(build)`.
"""
mutable struct BartMachineBuild
    pointer::Ptr{Cvoid}
    complete::Any  # makes the model of the engine's; nothing afterwards
    model::Any
    # bart_build_free() does not wait for the thread, so that the garbage collector may call it
    BartMachineBuild(pointer::Ptr{Cvoid}, complete) = finalizer(close, new(pointer, complete, nothing))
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
    return BartMachineBuild(out[], complete)
end

function results_of(build::BartMachineBuild)
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve build engine((_, _) -> ccall(sym(:bart_build_progress), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(build), out))
    return out[]
end
build_text(r::Ptr{Cvoid}, whole::Bool) =
    engine_text((buffer, size) -> ccall(sym(:bart_build_text), Int32, (Ptr{Cvoid}, Int32, Ptr{UInt8}, Ref{Csize_t}), r, whole, buffer, size))

"""
    bart_machine_progress(build; verbose = false)

How far a model is that is built in the background (R's `bart_machine_progress()`): `iterations` (what each chain has done, burn-in included), `num_iterations` (what each will do),
`num_samples_completed` (the draws after the burn-in so far, of all chains), `num_samples` (asked for), `progress` (the share of the iterations that is done), `done` (whether
nothing runs any more), `stopped` (whether [`bart_machine_stop`](@ref) ended it), `failed` (whether an error did, which [`bart_machine_wait`](@ref) throws),
`time_elapsed_in_min` and `time_remaining_estimate` (minutes; `nothing` before the first iteration, after a stop and when done). `verbose = true` also prints it, as R does.
"""
function bart_machine_progress(build::BartMachineBuild; verbose::Bool = false)
    r, text = results_after(r -> verbose ? build_text(r, false) : "", results_of(build))
    show_message(text)
    remaining = r.time_remaining_estimate[1]
    return (; iterations = Int.(r.iterations), num_iterations = Int(r.num_iterations[1]), num_samples_completed = Int(r.num_samples_completed[1]),
        num_samples = Int(r.num_samples[1]), progress = r.progress[1], done = r.done[1] != 0, stopped = r.stopped[1] != 0, failed = r.failed[1] != 0,
        time_elapsed_in_min = r.time_elapsed_in_min[1], time_remaining_estimate = isnan(remaining) ? nothing : remaining)
end

"""
    bart_machine_stop(build; verbose = false)

Ends a build early and returns it at once (R's `bart_machine_stop()`). [`bart_machine_wait`](@ref) then gives the model with the draws that were made after the burn-in, the same
number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its
`seed`, `num_chains` and `num_samples` gives. A build that has ended stays as it is. A [`StopFlag`](@ref), in contrast, gives a fit up.
"""
function bart_machine_stop(build::BartMachineBuild; verbose::Bool = false)
    was_running = Ref{Int32}(0)
    GC.@preserve build engine((_, _) -> ccall(sym(:bart_build_stop), Int32, (Ptr{Cvoid}, Ref{Int32}), handle(build), was_running))
    verbose && show_message(unsafe_string(ccall(sym(:bart_build_stop_text), Cstring, (Int32,), was_running[])))
    return build
end

"""
    bart_machine_wait(build)

Waits until a model is built and returns it (R's `bart_machine_wait()`), the same one every time. With a `seed` it is the model that `wait = true` gives. Other tasks run meanwhile.
Ctrl+C ends the waiting, not the build. An error if the build failed, or was stopped before the burn-in was over, as there are no draws then.
"""
function bart_machine_wait(build::BartMachineBuild)
    build.complete === nothing && return build.model
    done = Ref{Int32}(0)
    while true
        GC.@preserve build engine((_, _) -> ccall(sym(:bart_build_wait), Int32, (Ptr{Cvoid}, Cdouble, Ref{Int32}), handle(build), 0, done))
        done[] != 0 && break
        sleep(0.01)  # and not in the engine, where this thread's other tasks would wait too
    end
    build.complete === nothing && return build.model  # another task was first
    out = Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve build begin
        if ccall(sym(:bart_build_is_extended), Int32, (Ptr{Cvoid},), handle(build)) != 0
            engine((_, _) -> ccall(sym(:bart_build_extended), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(build), out))
        else
            engine((_, _) -> ccall(sym(:bart_build_model), Int32, (Ptr{Cvoid}, Ref{Ptr{Cvoid}}), handle(build), out))
        end
    end
    build.model = build.complete(out[])
    build.complete = nothing
    return build.model
end

for f in (:bart_machine_progress, :bart_machine_stop, :bart_machine_wait)
    @eval $f(::Union{BartModel, BartExtendedModel}; _...) =
        throw(ArgumentError("build must be what bart_machine(...; wait = false) returns; this model is complete already."))
end

function Base.show(io::IO, build::BartMachineBuild)
    isopen(build) || return print(io, "BartMachineBuild (closed)")
    _, text = results_after(r -> build_text(r, true), results_of(build))
    return print(io, rstrip(text))
end
