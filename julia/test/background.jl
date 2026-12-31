# Models that are built in the background: wait = false, bart_machine_progress, bart_machine_stop, bart_machine_wait

const BG = let u = [mod(i * j * 0.6180339887498949, 1) for i in 1:120, j in 1:3]
    y = 1 .+ 5 .* u[:, 1] .+ u[:, 3]
    (; X = (a = u[:, 1], b = u[:, 2]), y, binary = ifelse.(y .> 4, "high", "low"), levels = [v < 3 ? "low" : v < 5 ? "mid" : "high" for v in y])
end
const BG_OPTIONS = (; num_trees = 10, num_burn_in = 20, num_samples = 40, num_chains = 2, seed = 3, num_threads = 2)
const BG_LONG = 2_000_000  # far more samples than any test waits for
bg_fit(; y = BG.y, o...) = bart_machine(BG.X, y; BG_OPTIONS..., o...)
bg_extended(; o...) = bart_machine_extended(BG.X, BG.y; BG_OPTIONS..., o...)
function until_samples(build, num = 5)
    give_up = time() + 60
    while bart_machine_progress(build; convergence = false).num_samples_completed < num && time() < give_up
        sleep(0.01)
    end
end
bg_printed(f) = mktemp() do _, io
    redirect_stdout(f, io)
    seekstart(io)
    read(io, String)
end

@testset "background: the same model" begin
    for f in (bg_fit, (; o...) -> bg_fit(; thin = 2, o...), (; o...) -> bg_fit(; y = BG.binary, o...), (; o...) -> bg_fit(; quantile = 0.8, o...),
            (; o...) -> bg_fit(; response_transform = :log, o...), (; o...) -> bg_fit(; nonparametric_errors = true, o...), (; o...) -> bg_extended(; heteroskedastic = true, o...),
            (; o...) -> bg_extended(; linear_covariates = ["b"], censored = BG.y .> 5, o...),
            (; o...) -> bart_machine_ordinal(BG.X, BG.levels, ["low", "mid", "high"]; BG_OPTIONS..., o...))
        build = f(; wait = false)
        @test build isa BartMachineBuild
        model, waited = bart_machine_wait(build), f()
        @test typeof(model) == typeof(waited)
        @test bytes(model) == bytes(waited)
        @test class_names(model) == class_names(waited)
        @test bart_machine_wait(build) === model
    end
end

@testset "background: a stopped model" begin
    for f in (bg_fit, (; o...) -> bg_fit(; thin = 3, o...), (; o...) -> bg_extended(; heteroskedastic = true, o...))
        build = f(; num_samples = BG_LONG, num_chains = 1, wait = false)
        until_samples(build)
        @test bart_machine_stop(build) === build
        model = bart_machine_wait(build)
        @test 5 <= num_samples(model) < BG_LONG
        @test bytes(model) == bytes(f(; num_samples = num_samples(model), num_chains = 1))
    end
    build = bg_fit(; num_burn_in = BG_LONG, wait = false)
    bart_machine_stop(build)
    @test_throws "burn-in" bart_machine_wait(build)
end

@testset "background: progress" begin
    build = bg_fit(; num_samples = BG_LONG, wait = false)
    until_samples(build)
    now = bart_machine_progress(build)
    @test !now.done && !now.stopped && !now.failed && 0 < now.progress < 1 && now.time_remaining_estimate > 0
    @test length(now.iterations) == 2 && now.num_samples == BG_LONG && now.num_iterations > BG_LONG / 2
    @test occursin("draws after the burn-in", bg_printed(() -> bart_machine_progress(build; verbose = true)))
    @test occursin("bart_machine_wait() returns the model", string(build))
    waiting = @async bart_machine_wait(build)  # on this thread, which goes on
    sleep(0.1)
    @test !istaskdone(waiting)
    @test startswith(bg_printed(() -> bart_machine_stop(build; verbose = true)), "Stopping")
    @test fetch(waiting) isa BartModel
    now = bart_machine_progress(build)
    @test now.done && now.stopped && now.time_remaining_estimate === nothing
    @test startswith(bg_printed(() -> bart_machine_stop(build; verbose = true)), "Nothing to stop")
    build = bg_fit(; num_samples = 41, wait = false)
    bart_machine_wait(build)
    now = bart_machine_progress(build)
    @test now.progress == 1 && now.num_samples_completed == 41 && now.done && !now.stopped
end

@testset "background: builds that nobody waits for, and refusals" begin
    seconds = @elapsed begin
        for _ in 1:5
            bg_fit(; num_samples = BG_LONG, wait = false)
        end
        GC.gc()
        build = bg_fit(; num_samples = BG_LONG, wait = false)
        close(build)
        @test_throws "closed" bart_machine_progress(build)
        @test string(build) == "BartMachineBuild (closed)"
    end
    @test seconds < 60
    @test_throws "progress and stop" bg_fit(; wait = false, progress = _ -> true)
    @test_throws "progress and stop" bg_fit(; wait = false, stop = StopFlag())
    @test_throws "wait" k_fold_cv(BG.X, BG.y; wait = false)
    @test_throws ArgumentError bg_fit(; num_trees = 0, wait = false)  # at the start
    @test_throws "complete already" bart_machine_wait(bg_fit())
end

@testset "background: watching" begin
    for (f, quantity) in ((bg_fit, :sigsq), ((; o...) -> bg_fit(; y = BG.binary, o...), :num_leaves), ((; o...) -> bg_extended(; heteroskedastic = true, o...), :num_leaves),
            ((; o...) -> bart_machine_ordinal(BG.X, BG.levels, ["low", "mid", "high"]; BG_OPTIONS..., o...), :num_leaves))
        build = f(; num_samples = 300, wait = false)
        seen = []
        last = bart_machine_watch(now -> push!(seen, now), build; time_delay_in_seconds = 0.1)  # the build may have ended before the first look
        @test last.done && !last.failed && last.num_samples_completed == 300
        @test !isempty(seen) && seen[end] === last && all(now -> now.figure isa BartMachine.Figure, seen)
        @test keys(last.draws) == (quantity == :sigsq ? (:chain, :iteration, :sigsq, :num_leaves) : (:chain, :iteration, :num_leaves))
        @test length(last.draws.chain) == 2 * (last.num_iterations + 1) && sort(unique(last.draws.chain)) == [1, 2]
        panel = only(description(last.figure)["panels"])
        @test panel["title"] == (quantity == :sigsq ? "Sigsq by MCMC Iteration" : "Number of Leaves by MCMC Iteration")
        @test panel["layers"][1]["y"] == last.draws[quantity][last.draws.chain .== 1]
        @test png_bytes(last.figure)[2:4] == b"PNG"
        @test bytes(bart_machine_wait(build)) == bytes(f(; num_samples = 300))
        @test bart_machine_watch(build).done  # after the end: one look, whatever the delay
    end

    build = bg_fit(; num_samples = BG_LONG, wait = false)
    until_samples(build)
    calls = Ref(0)
    now = bart_machine_watch(_ -> (calls[] += 1), build; time_delay_in_seconds = nothing)
    @test calls[] == 1 && !now.done && maximum(now.draws.iteration) >= 20 && now.convergence !== nothing
    @test !haskey(bart_machine_progress(build), :draws)
    @test occursin("draws after the burn-in", bg_printed(() -> bart_machine_watch(build; time_delay_in_seconds = nothing, verbose = true)))
    bart_machine_watch(_ -> (calls[] += 1; calls[] < 4), build; time_delay_in_seconds = 0.1)  # false ends the watching
    @test calls[] == 4
    @test_throws "enough" bart_machine_watch(_ -> error("enough"), build)
    @test !bart_machine_progress(build).done && !bart_machine_progress(build).stopped  # and not the build
    close(build)
    build = bg_fit(; wait = false)  # not the long one: after a stop the convergence is that of all its draws, which takes long
    model = bart_machine_wait(build)
    @test bart_machine_watch(build; time_delay_in_seconds = nothing).draws.sigsq == vec(sigsq_record(model))
    for wrong in (0, 0.05, -1, Inf, NaN)
        @test_throws "time_delay_in_seconds" bart_machine_watch(build; time_delay_in_seconds = wrong)
    end
    several = bg_fit(; y = BG.levels, wait = false)  # of several forests
    @test_throws "There is nothing to plot: this kind of model does not show its draws while it is built." bart_machine_watch(several; time_delay_in_seconds = nothing)
    @test_throws "complete already" bart_machine_watch(model)
end
