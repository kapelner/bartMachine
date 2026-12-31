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

"""
    @both name (types...) arguments...

The functions `start` and `fit` of `fit_or_start()` for the function `name` of C, which has these arguments before the progress function, and for `name`_start, which has the same.
"""
macro both(name, types, arguments...)
    start = QuoteNode(Symbol(name.value, :_start))
    return esc(quote
        (out -> ccall(sym($start), Int32, ($(types.args...), Ref{Ptr{Cvoid}}), $(arguments...), out)),
        ((progress, user, out) -> ccall(sym($name), Int32, ($(types.args...), Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}), $(arguments...), progress, user, out))
    end)
end

"The text that the call `f(buffer, size)` of a C function writes: first its size (`buffer` is then NULL), then the text"
function engine_text(f)
    size = Ref{Csize_t}(0)
    engine((_, _) -> f(C_NULL, size))
    text = Vector{UInt8}(undef, size[])
    engine((_, _) -> f(text, size))
    return String(text[1:end-1])  # without the null at the end
end

# With verbose = true: R's messages go to the standard output, R's warnings are Julia's
show_message(text) = isempty(text) ? nothing : print(text)
show_warning(text) = isempty(text) ? nothing : @warn rstrip(text, '\n')

"""
    engine_sum(x; dims = 1, skipnan = false)
    engine_mean(x; dims = 1, skipnan = false)

Sums or means as R's bartMachine computes them (the engine's reduction): plain sums in index order, a mean divided once by its count, so that they
equal R's bit for bit (Julia's `sum` and `mean` add pairwise, which can differ in the last bits). Of a vector, a number; of a matrix, the columns
(`dims = 1`) or the rows (`dims = 2`). With `skipnan`, `NaN` values are left out of the sum and the count; a column or row without any number then
gives `NaN`.
"""
engine_sum(x; dims::Integer = 1, skipnan::Bool = false) = engine_reduce(x, dims, false, skipnan)
"The means as R's bartMachine computes them; see [`engine_sum`](@ref)."
engine_mean(x; dims::Integer = 1, skipnan::Bool = false) = engine_reduce(x, dims, true, skipnan)

function engine_reduce(x::AbstractVector, dims, mean, skipnan)
    return engine_reduce(reshape(collect(Float64, x), :, 1), 1, mean, skipnan)[1]
end
function engine_reduce(x::AbstractMatrix, dims, mean, skipnan)
    dims in (1, 2) || throw(ArgumentError("dims must be 1 (the columns) or 2 (the rows)"))
    m = convert(Matrix{Float64}, x)
    n, k = size(m)
    out = Vector{Float64}(undef, dims == 1 ? k : n)
    engine() do _, _
        ccall(sym(:bart_reduce), Int32, (Ptr{Float64}, Int32, Int32, Int32, Int32, Int32, Ptr{Float64}),
            m, int32(:rows, n), int32(:columns, k), dims == 2, mean, skipnan, out)
    end
    return out
end

"""
    regression_errors(y, prediction)

The errors of predictions of `y` as R's bartMachine computes them (its summary, `k_fold_cv` and `bart_predict_for_test_data`), bit for bit:
`(; L1, L2, rmse, pseudo_rsq)`, the sums of the absolute and of the squared errors, the RMSE and 1 - L2 / the sum of squared deviations from the mean.
"""
function regression_errors(y::AbstractVector{<:Real}, prediction::AbstractVector{<:Real})
    length(y) == length(prediction) || throw(ArgumentError("there are $(length(y)) responses and $(length(prediction)) predictions"))
    a, b, out = Float64.(y), Float64.(prediction), zeros(4)
    engine((_, _) -> ccall(sym(:bart_regression_errors), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Ptr{Float64}), a, b, int32(:rows, length(a)), out))
    return (; L1 = out[1], L2 = out[2], rmse = out[3], pseudo_rsq = out[4])
end

# The errors of a model of a quantile, as R's
function quantile_errors(y::AbstractVector{<:Real}, prediction::AbstractVector{<:Real}, quantile::Real)
    length(y) == length(prediction) || throw(ArgumentError("there are $(length(y)) responses and $(length(prediction)) predictions"))
    a, b, out = Float64.(y), Float64.(prediction), zeros(3)
    engine((_, _) -> ccall(sym(:bart_quantile_errors), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Cdouble, Ptr{Float64}), a, b, int32(:rows, length(a)), quantile, out))
    return (; check_loss = out[1], pseudo_r1 = out[2], share_below = out[3])
end

"""
    classification_errors(y, prob; prob_rule_class = 0.5)

The errors of `prob`, the probabilities of the first class, for `y`, 1 for a row of the first class and 0 for the second, as R's bartMachine computes
them, bit for bit: `(; counts, misclassified, brier, log_loss)`, `counts[actual, predicted]` with 1 for the first class; a row is predicted to be of
the first class when its probability is above `prob_rule_class`.
"""
function classification_errors(y::AbstractVector{<:Real}, prob::AbstractVector{<:Real}; prob_rule_class::Real = 0.5)
    length(y) == length(prob) || throw(ArgumentError("there are $(length(y)) responses and $(length(prob)) probabilities"))
    a, b, counts, out = Float64.(y), Float64.(prob), zeros(Int32, 4), zeros(3)
    engine((_, _) -> ccall(sym(:bart_classification_errors), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Cdouble, Ptr{Int32}, Ptr{Float64}),
        a, b, int32(:rows, length(a)), prob_rule_class, counts, out))
    return (; counts = Int[counts[1] counts[2]; counts[3] counts[4]], misclassified = out[1], brier = out[2], log_loss = out[3])
end
