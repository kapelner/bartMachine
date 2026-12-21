# Reproduces the test set "tasks share a model" of test/runtests.jl, which crashed on Windows (exit code 0xC0000005) with the engine that MSVC
# built, in three stages, so that the stage that crashes names the cause:
#   1 predict   4 tasks predict with one model at once
#   2 errors    4 tasks call fit with invalid options at once and read the error message of their own thread
#   3 both      as the test set: predictions and errors in the same tasks, with garbage collections between them
# Run with threads, the engine given by BARTMACHINE_LIBRARY: julia -t2 --project=julia julia/dev/threads_check.jl
# Used by the job julia-threads of .github/workflows/languages.yml, once with the engine of MSVC and once with that of MinGW's GCC.
using BartMachine

const N = 80
const X = (x1 = [sin(i) for i in 1:N], x2 = [cos(3i) for i in 1:N])
const Y = [2 * X.x1[i] + X.x2[i]^2 + 0.1 * sin(7i) for i in 1:N]
const SMALL = (num_trees = 10, num_burn_in = 50, num_samples = 60, num_chains = 2, seed = 3, num_threads = 1)
message(f) = try
    f()
    "no error"
catch e
    e isa ArgumentError ? e.msg : rethrow()
end

println("Julia ", VERSION, " with ", Threads.nthreads(), " threads; engine ", get(ENV, "BARTMACHINE_LIBRARY", "(the package's)"))
model = fit(BartModel, X, Y; SMALL...)
expected = predict(model, X)

function stage(name, work)
    print("stage ", name, ": ")
    flush(stdout)
    for round in 1:5
        tasks = map(t -> Threads.@spawn(work(t)), 1:4)
        ok = all(fetch, tasks)
        ok || (println("wrong results in round ", round); flush(stdout); return false)
    end
    println("ok")
    flush(stdout)
    return true
end

predicts(t) = all(_ -> predict(model, X) == expected, 1:20)
errors(t) = all(_ -> occursin(t % 2 == 0 ? "num_trees" : "alpha",
                               message(() -> fit(BartModel, X, Y; SMALL..., (t % 2 == 0 ? (; num_trees = 0) : (; alpha = 2))...))), 1:20)
function both(t)
    ok = true
    for _ in 1:20
        ok &= predict(model, X) == expected
        ok &= occursin(t % 2 == 0 ? "num_trees" : "alpha", message(() -> fit(BartModel, X, Y; SMALL..., (t % 2 == 0 ? (; num_trees = 0) : (; alpha = 2))...)))
        GC.gc(false)
    end
    return ok
end

results = [stage("1 predict", predicts), stage("2 errors", errors), stage("3 both", both)]
exit(all(results) ? 0 : 1)
