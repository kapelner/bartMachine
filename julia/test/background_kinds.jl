# wait = false of the models that have several forests or fits, and of cross-validations, as R's test-background-models.R and test-background-cv.R; background.jl has the others

const KIND_OPTIONS = (; num_trees = 8, num_burn_in = 20, seed = 3, num_threads = 2)
const KIND_DATA = let u = [mod(i * j * 0.6180339887498949 + i^2 * 0.4142135623730951, 1) for i in 1:120, j in 1:6]
    y = 5 .* u[:, 1] .+ 0.5 .* u[:, 4]
    times = floor.(4 .* u[:, 5]) .+ 1
    (; X = (a = u[:, 1], b = u[:, 2], c = u[:, 3]), y, binary = ifelse.(y .> 2.5, "high", "low"), classes = [v < 1.7 ? "a" : v < 3.5 ? "b" : "c" for v in y .+ u[:, 6]],
        varying = 5 .* u[:, 1] .+ 4 .* (u[:, 4] .- 0.5) .* ifelse.(u[:, 2] .> 0.5, 3, 0.1), treatment = Float64.(u[:, 6] .< 0.3 .+ 0.4 .* u[:, 2]), times,
        event = Int.(u[:, 4] .< 0.7), cause = floor.(Int, 3 .* u[:, 4]), histories = [t > 2 ? [1.0, 2.0] : Float64[] for t in times], counts = floor.(4 .* u[:, 1] .* u[:, 4]))
end
kind_fit(f, data...; own...) = (; more...) -> f(KIND_DATA.X, data...; KIND_OPTIONS..., own..., more...)
const KIND_FITS = [
    [String(m) => kind_fit(bart_machine, KIND_DATA.classes; multiclass_method = m) for m in (:sequential, :probit_independent, :probit, :logit)];
    "survival" => kind_fit(bart_machine_survival, KIND_DATA.times, KIND_DATA.event)
    "competing_risks" => kind_fit(bart_machine_competing_risks, KIND_DATA.times, KIND_DATA.cause)
    "recurrent" => kind_fit(bart_machine_recurrent, KIND_DATA.histories, KIND_DATA.times)
    "hurdle" => kind_fit(bart_machine_hurdle, ifelse.(KIND_DATA.classes .== "a", 0, KIND_DATA.y .+ 0.1))
    "count" => kind_fit(bart_machine_count, KIND_DATA.counts; family = :negative_binomial)
    "causal_without_scores" => kind_fit(bart_machine_causal, KIND_DATA.treatment, KIND_DATA.y; propensity = false)
]
const CAUSAL_FITS = [
    "causal" => kind_fit(bart_machine_causal, KIND_DATA.treatment, KIND_DATA.y)
    "bcf" => kind_fit(bart_machine_bcf, KIND_DATA.treatment, KIND_DATA.y; num_effect_trees = 5)
]
const KIND_OF_FIT = Dict([KIND_FITS; CAUSAL_FITS])

function wait_until(reached, build)
    give_up = time() + 60
    while !reached(bart_machine_progress(build; convergence = false)) && time() < give_up
        sleep(0.01)
    end
end
function stopped_after_samples(build, num = 5)
    wait_until(now -> now.num_samples_completed >= num, build)
    return bart_machine_wait(bart_machine_stop(build))
end
same_kind(a, b) = typeof(a) == typeof(b) && bytes(a) == bytes(b) && isequal(fit_results(a), fit_results(b))

@testset "background: the same model of $name" for (name, fit) in [KIND_FITS; CAUSAL_FITS]
    for num_chains in (1, 2)
        build = fit(; num_samples = 31, num_chains, wait = false)
        @test build isa BartMachineBuild
        model = bart_machine_wait(build)
        @test bart_machine_wait(build) === model
        @test same_kind(model, fit(; num_samples = 31, num_chains))
        now = bart_machine_progress(build)
        @test now.progress == 1 && now.num_samples_completed == 31 && now.done && !now.stopped
        @test now.convergence === nothing && now.sampling_error === nothing && now.cross_validated === nothing
    end
end

@testset "background: a stopped model of $name" for (name, fit) in KIND_FITS
    for chains in (1, 2)
        build = fit(; num_samples = BG_LONG, num_chains = chains, wait = false)
        model = stopped_after_samples(build)
        @test 2 <= num_samples(model) < BG_LONG
        # a chain that had not begun is left out where the forests are updated in turn
        @test any(same_kind(model, fit(; num_samples = num_samples(model), num_chains = c)) for c in 1:chains)
        @test bart_machine_progress(build).stopped
    end
end

@testset "background: a stopped causal model has all of its propensity scores ($name)" for (name, fit) in CAUSAL_FITS
    # the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
    model = stopped_after_samples(fit(; num_samples = name == "causal" ? 20_000 : BG_LONG, num_chains = 1, wait = false))
    @test num_samples(model) >= 5
    fitted = fit_results(model)
    shorter = fit(; num_samples = num_samples(model), num_chains = 1, propensity = vec(fitted.propensity))
    @test isequal(fitted, fit_results(shorter))
end

@testset "background: stopped before there is a model" begin
    for (_, fit) in KIND_FITS
        build = bart_machine_stop(fit(; num_samples = 10, num_burn_in = BG_LONG, wait = false))
        @test_throws "burn-in" bart_machine_wait(build)
        @test !bart_machine_progress(build).failed
    end
    for (name, fit) in CAUSAL_FITS  # the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        build = fit(; num_samples = BG_LONG, num_burn_in = BG_LONG, num_chains = 1, wait = false)
        @test_throws (name == "causal" ? "propensity scores" : r"propensity scores|burn-in") bart_machine_wait(bart_machine_stop(build))
    end
    build = KIND_OF_FIT["bcf"](; num_samples = 10, num_burn_in = BG_LONG, num_chains = 1, wait = false)  # the scores are there, but the outcome model is in its burn-in
    wait_until(now -> now.iterations[1, 2] > 0, build)
    @test_throws "burn-in" bart_machine_wait(bart_machine_stop(build))
end

@testset "background: the progress of several forests" begin
    build = KIND_OF_FIT["competing_risks"](; num_samples = BG_LONG, num_chains = 2, wait = false)
    wait_until(now -> now.num_samples_completed > 0, build)
    now = bart_machine_progress(build)
    @test now.models == ["event_1", "event_2"] && size(now.iterations) == (2, 2) && length(now.num_iterations) == 2
    @test 0 < now.progress < 1 && now.time_remaining_estimate > 0
    @test occursin("% of the work", bg_printed(() -> bart_machine_progress(build; verbose = true)))
    @test occursin("background", string(build))
    build = KIND_OF_FIT["causal"](; num_samples = BG_LONG, num_chains = 1, wait = false)
    wait_until(now -> now.iterations[1, 1] > 100, build)
    now = bart_machine_progress(build)
    @test now.models == ["propensity", "outcome"] && now.num_samples_completed == 0 && 0 < now.progress < 0.5
    @test bart_machine_progress(KIND_OF_FIT["sequential"](; num_samples = 10, wait = false)).models == ["a vs later", "b vs later"]
    @test bart_machine_progress(KIND_OF_FIT["hurdle"](; num_samples = 10, wait = false)).models == ["zero", "positive"]
    one = bart_machine_progress(KIND_OF_FIT["probit"](; num_samples = 10, num_chains = 2, wait = false))
    @test one.models === nothing && size(one.iterations) == (2,) && one.num_iterations isa Int
end

@testset "background: dropped builds and mistakes of every kind" begin
    seconds = @elapsed begin
        for (_, fit) in [KIND_FITS; CAUSAL_FITS]
            fit(; num_samples = BG_LONG, wait = false)
        end
        GC.gc()
    end
    @test seconds < 60
    @test_throws "at least 5 positive" bart_machine_hurdle(KIND_DATA.X, [zeros(118); 1; 2]; wait = false)  # which the engine finds
    for (_, fit) in [KIND_FITS; CAUSAL_FITS]
        @test_throws "progress and stop" fit(; wait = false, progress = _ -> true)
        @test_throws "progress and stop" fit(; wait = false, stop = StopFlag())
        @test_throws "num_trees" fit(; num_trees = 0, wait = false)
    end
    @test_throws "complete already" bart_machine_wait(KIND_OF_FIT["count"](; num_samples = 5))
end

@testset "background: the convergence so far" begin
    options = (; num_trees = 10, num_burn_in = 20, num_samples = 60, num_chains = 2, seed = 3, num_threads = 2)
    build = bart_machine(KIND_DATA.X, KIND_DATA.varying; wait = false, options...)
    model = bart_machine_wait(build)
    now = bart_machine_progress(build)
    seen = now.convergence
    @test seen.diagnostics.quantity == ["f(x)", "sigma^2"] && seen.reason === nothing && seen.every == 1
    @test (seen.num_rows, seen.num_chains, seen.num_draws_per_chain) == (50, 2, 30)
    @test seen.diagnostics.rhat[1] == only(summary_values(model).rhat)
    @test now.sampling_error > 0
    out = bg_printed(() -> bart_machine_progress(build; verbose = true))
    @test occursin("Split R-hat (ESS): f(x) ", out) && occursin("; 2 chains of 30 draws.\n", out)
    @test occursin("Sampling error of the mean prediction: 0.", out) && occursin(" of the variance of y (2 chains).\n", out)
    quiet = bart_machine_progress(build; convergence = false)
    @test quiet.convergence === nothing && quiet.sampling_error === nothing
    build = bart_machine(KIND_DATA.X, KIND_DATA.y; wait = false, options..., num_burn_in = BG_LONG)
    now = bart_machine_progress(build)
    @test now.convergence.reason == "too few draws after the burn-in" && now.sampling_error === nothing
    @test occursin("Split R-hat: not known (too few draws after the burn-in).", string(build))
    build = bart_machine_ordinal(KIND_DATA.X, KIND_DATA.classes, ["a", "b", "c"]; wait = false, options...)
    bart_machine_wait(build)
    now = bart_machine_progress(build)
    @test now.convergence.diagnostics.quantity == ["f(x)"] && now.sampling_error === nothing && !occursin("Sampling error", string(build))
end

kind_cv(y; own...) = bart_machine_cv(KIND_DATA.X, y; num_trees_cvs = [4, 8], k_cvs = [1, 2], k_folds = 2, num_burn_in = 20, num_samples = 30, seed = 3, num_chains = 1, num_threads = 2, own...)
same_cv(a, b) = keys(a) == keys(b) && isequal(a.cv_stats, b.cv_stats) && isequal(a.cv_trials, b.cv_trials) && a.folds == b.folds && typeof(a.model) == typeof(b.model) &&
    bytes(a.model) == bytes(b.model) && class_names(a.model) == class_names(b.model)

@testset "background: the same cross-validation" begin
    d, levels = KIND_DATA, ["a", "b", "c"]
    for (y, o) in ((d.y, (;)), (d.y, (; share_models = false, num_cuts_cvs = [nothing, 5], sparse_cvs = [true, false])), (d.y, (; sample_k_cvs = [false, true], num_chains = 2)),
            (d.y, (; search = :random, search_budget = 3, alpha_cvs = [0.5, 0.95])), (d.y, (; search = :halving, search_budget = 3)), (d.y, (; search = :bayesopt, search_budget = 4)),
            (d.y, (; cv_chain_share = 0.5)), (d.y, (; loss_function = :log_density)), (d.binary, (;)), (d.binary, (; loss_function = :misclassification)),
            (d.varying, (; heteroskedastic_cvs = [false, true])), (d.y, (; heteroskedastic_cvs = [false, true])), (d.varying, (; heteroskedastic = true, variance_prior_sd = 0.4)),
            (exp.(d.y ./ 5), (; response_transform = :log)), (exp.(d.varying ./ 5), (; response_transform = :log, heteroskedastic_cvs = [false, true])),
            (d.classes, (; levels)), (d.classes, (; levels, search = :random, search_budget = 3)), (d.classes, (;)), (d.classes, (; multiclass_method = :sequential, loss_function = :log)))
        build = kind_cv(y; wait = false, o...)
        fit = bart_machine_wait(build)
        @test same_cv(fit, kind_cv(y; o...))
        now = bart_machine_progress(build)
        @test now.progress == 1 && now.cross_validated == 1 && now.num_samples_completed == 30 && now.convergence === nothing
    end
    # the default number of draws is 1500 if k is drawn, else 1000
    options = (; num_trees_cvs = [4], k_cvs = [2], sample_k_cvs = [true, false], num_samples = 0)
    build = kind_cv(d.binary; wait = false, options...)
    fit = bart_machine_wait(build)
    @test same_cv(fit, kind_cv(d.binary; options...))
    now = bart_machine_progress(build)
    @test now.num_samples == now.num_samples_completed == num_samples(fit.model) && now.progress == 1
end

@testset "background: a stopped cross-validation" begin
    local build
    @test bg_printed(() -> (build = kind_cv(KIND_DATA.y; num_samples = BG_LONG, wait = false, verbose = true))) == "bartMachine cross-validates in the background...\n"
    now = bart_machine_progress(build)
    @test now.cross_validated < 1 && now.num_samples_completed == 0
    @test_throws "during the cross-validation" bart_machine_wait(bart_machine_stop(build))
    # few and short chains in the folds, so that the last model is the long one
    for (y, own, f, settings) in ((KIND_DATA.y, (;), bart_machine, 12), (KIND_DATA.varying, (; heteroskedastic = true, num_variance_trees = 5), bart_machine_extended, 4))
        fit = stopped_after_samples(kind_cv(y; num_samples = 400_000, cv_chain_share = 0.0001, wait = false, own...))
        s = fit.cv_stats
        @test 5 <= num_samples(fit.model) < 400_000 && length(s.k) == settings
        shorter = f(KIND_DATA.X, y; num_trees = Int(s.num_trees[1]), k = s.k[1], nu = s.nu[1], q = s.q[1], alpha = s.alpha[1], num_burn_in = 20, num_samples = num_samples(fit.model),
            seed = 3, num_chains = 1, num_threads = 2, own...)
        @test bytes(fit.model) == bytes(shorter)
    end
end

@testset "background: mistakes in a cross-validation" begin
    @test_throws ArgumentError kind_cv(KIND_DATA.y; k_cvs = [-1], wait = false)
    @test_throws "grid only" kind_cv(KIND_DATA.classes; search = :random, wait = false)
    @test_throws ArgumentError kind_cv(KIND_DATA.binary; loss_function = :log_density, wait = false)
    @test_throws "progress and stop" kind_cv(KIND_DATA.y; wait = false, progress = _ -> true)
end
