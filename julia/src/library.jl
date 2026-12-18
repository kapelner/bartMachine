# The library, and what every call into it needs: errors, Ctrl+C, a flag to stop, the progress function

const LIBRARY = Ref{Ptr{Cvoid}}(C_NULL)

function __init__()
    # in this order: the variable, the binaries of the package
    path = get(ENV, "BARTMACHINE_LIBRARY", "")
    LIBRARY[] = Libdl.dlopen(isempty(path) ? bartmachine_jll.libbart_path : path)
    return nothing
end

# The address of a function. Looking it up takes a fraction of a microsecond.
sym(name::Symbol) = Libdl.dlsym(LIBRARY[], name)

"The version of the engine, which is that of the R package bartMachine, not of this package."
engine_version() = unsafe_string(ccall(sym(:bart_version), Cstring, ()))

"""
    StopFlag()

A flag that ends a long call from another task: give it as `stop = flag` and call `request!(flag)`. The call then throws an `InterruptException`
within about 0.1 seconds. `reset!(flag)` lowers it. Ctrl+C does the same without a flag, for calls from the main task.
"""
struct StopFlag
    raised::Threads.Atomic{Bool}
    StopFlag() = new(Threads.Atomic{Bool}(false))
end
"Raises a [`StopFlag`](@ref)."
request!(flag::StopFlag) = (flag.raised[] = true; flag)
"Lowers a [`StopFlag`](@ref)."
reset!(flag::StopFlag) = (flag.raised[] = false; flag)

# What the functions that C calls back need. C gets its address, so it must be kept alive during the call.
mutable struct Call
    progress::Any
    stop::Union{Nothing, StopFlag}
    exception::Any
    backtrace::Any
end

# The engine asks this every 0.1 seconds, on the thread that called it, whether to stop. Ctrl+C is held back while C runs (disable_sigint), since
# an exception must not jump over C++; here, in Julia, it may be thrown, and is kept for after the call. The safepoint lets the garbage collector
# of another thread go on.
function on_interrupt(user::Ptr{Cvoid})::Cint
    call = unsafe_pointer_to_objref(user)::Call
    try
        reenable_sigint(GC.safepoint)
    catch e
        call.exception, call.backtrace = e, catch_backtrace()
        return 1
    end
    return call.stop !== nothing && call.stop.raised[] ? 1 : 0
end

function on_progress(share::Cdouble, user::Ptr{Cvoid})::Cint
    call = unsafe_pointer_to_objref(user)::Call
    try
        go_on = reenable_sigint(() -> call.progress(share))
        # the function may have used the engine, which leaves this thread without a function to ask
        set_interrupt(user)
        return go_on === false ? 1 : 0
    catch e
        call.exception, call.backtrace = e, catch_backtrace()
        return 1
    end
end

set_interrupt(user::Ptr{Cvoid}) =
    ccall(sym(:bart_set_interrupt), Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}), user == C_NULL ? C_NULL : @cfunction(on_interrupt, Cint, (Ptr{Cvoid},)), user)

# Only one call with a progress function runs at a time: such a function may wait (printing does), another task would then run on this thread,
# and two calls that both wait inside the engine's parallel code would not come back in the order in which they went in.
const PROGRESS_LOCK = ReentrantLock()

"""
Runs `f(progress, user)`, which calls the engine once and returns its status, and throws what went wrong. `progress` and `user` are what a C function
with a progress function gets.
"""
function engine(f; progress = nothing, stop::Union{Nothing, StopFlag} = nothing)
    progress === nothing || lock(PROGRESS_LOCK)
    call = Call(progress, stop, nothing, nothing)
    task = current_task()
    # the error and the function to ask belong to the thread, so the task must stay on it
    was_sticky = task.sticky
    task.sticky = true
    status, message = Cint(0), ""
    try
        disable_sigint() do
            GC.@preserve call begin
                user = pointer_from_objref(call)
                set_interrupt(user)
                try
                    status = f(progress === nothing ? C_NULL : @cfunction(on_progress, Cint, (Cdouble, Ptr{Cvoid})), user)
                    status == 0 || (message = unsafe_string(ccall(sym(:bart_last_error), Cstring, ())))
                finally
                    set_interrupt(C_NULL)
                end
            end
        end
    finally
        task.sticky = was_sticky
        progress === nothing || unlock(PROGRESS_LOCK)
    end
    if call.exception !== nothing
        throw(call.exception)  # an InterruptException of Ctrl+C, or what the progress function threw
    elseif status == 1
        throw(ArgumentError(message))
    elseif status == 3
        throw(InterruptException())
    elseif status != 0
        error("bartMachine: ", message)
    end
    return nothing
end
