# Reproduces the test set "tasks share a model" of test/runtests.jl, which crashes on Windows (a segmentation fault, with the engines of MSVC and
# of MinGW's GCC alike; Linux and macOS pass) in parts, so that the part that crashes names the cause. 4 tasks at once, 5 rounds:
#   predict      predict with one model
#   errors       call fit with invalid options and read the error message of their own thread
#   mixed        both of these in the same tasks, without garbage collections
#   predict_gc   predictions and a garbage collection after each
#   errors_gc    errors and a garbage collection after each
#   both         as the test set: predictions, errors and garbage collections
# (the first run found predict and errors ok and both crashing). One part per process, as a crash ends it:
#   julia -t2 --project=julia julia/dev/threads_check.jl <part>   (all parts in turn without an argument), the engine given by BARTMACHINE_LIBRARY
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

predict_ok() = predict(model, X) == expected
error_ok(t) = occursin(t % 2 == 0 ? "num_trees" : "alpha",
                       message(() -> fit(BartModel, X, Y; SMALL..., (t % 2 == 0 ? (; num_trees = 0) : (; alpha = 2))...)))
gc_ok() = (GC.gc(false); true)
PARTS = Dict(
    "predict" => t -> all(_ -> predict_ok(), 1:20),
    "errors" => t -> all(_ -> error_ok(t), 1:20),
    "mixed" => t -> all(_ -> predict_ok() & error_ok(t), 1:20),
    "predict_gc" => t -> all(_ -> predict_ok() & gc_ok(), 1:20),
    "errors_gc" => t -> all(_ -> error_ok(t) & gc_ok(), 1:20),
    "both" => t -> all(_ -> predict_ok() & error_ok(t) & gc_ok(), 1:20))
ORDER = ["predict", "errors", "mixed", "predict_gc", "errors_gc", "both"]
parts = isempty(ARGS) ? ORDER : ARGS
exit(all(stage(p, PARTS[p]) for p in parts) ? 0 : 1)
