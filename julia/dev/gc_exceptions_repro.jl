# A reproduction without bartMachine, for a report to Julia: on Windows, Julia (seen with 1.13.5) crashes with a segmentation fault when tasks on
# several threads throw and catch exceptions while garbage collections run. Linux and macOS run it to the end.
# Run: julia -t2 julia/dev/gc_exceptions_repro.jl     (exit code 0 and "done" when it works; 139 or 0xC0000005 when it crashes)
# Found through julia/dev/threads_check.jl, whose part julia_errors_gc (errors raised in Julia only, never reaching the package's library, and
# garbage collections) crashed, while the same work without collections, or collections without exceptions, did not.
function throws_and_catches(t)
    caught = 0
    for i in 1:2000
        try
            # an exception with a message built at run time, as a package's argument check raises it
            throw(ArgumentError("there is no option option_$(t)_$(i)"))
        catch e
            e isa ArgumentError && occursin("no option", e.msg) && (caught += 1)
        end
        i % 100 == 0 && GC.gc(false)
    end
    return caught
end

println("Julia ", VERSION, " on ", Sys.KERNEL, " with ", Threads.nthreads(), " threads")
flush(stdout)
for round in 1:5
    tasks = [Threads.@spawn throws_and_catches(t) for t in 1:4]
    caught = sum(fetch, tasks)
    println("round ", round, ": ", caught, " of 8000 exceptions caught")
    flush(stdout)
end
println("done")
