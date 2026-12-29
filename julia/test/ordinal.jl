# What is done with many ordinal models, and their partial dependence, against bindings/reference/ordinal (what R gives: make_ordinal_reference.R), number for number with ==.
# The arguments are those of cpp_tests/test_ordinal.py.

const ORDINAL = joinpath(REFERENCE, "ordinal")
const ORDINAL_TEXTS = let texts = Dict{String, Vector{String}}(), name = ""
    for line in eachline(joinpath(ORDINAL, "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = String[]) : push!(texts[name], line)
    end
    texts
end
ordinal_values(name) = Dict(let parts = split(line, ' '); String(parts[1]) => [v == "nan" ? NaN : parse(Float64, v) for v in parts[2:end]] end
    for line in eachline(joinpath(ORDINAL, "$name.txt")))
const LMH = ["low", "mid", "high"]
const ORDINAL_CASES = (plain = (;), mixed = (; linear_covariates = "x2", random_intercepts = :g), cloglog = (; ordinal_link = :cloglog))

@testset "ordinal models: $name" for name in keys(ORDINAL_CASES)
    want, X, y = ordinal_values(name), EX.X, EX_LEVELS
    small = Base.structdiff(EX_OPTIONS, (; num_trees = 10))
    given = (; small..., ORDINAL_CASES[name]..., levels = LMH, num_threads = 2)
    same(what, values) = @test same_values(values, want[what])

    for num_threads in (1, 2)
        r = k_fold_cv(X, y; k_folds = 3, num_trees = 10, given..., num_threads)
        same("k_fold.phat", r.predictions)
        same("k_fold.y_hat", [findfirst(==(v), LMH) - 1 for v in r.predicted])
        for what in (:folds, :confusion_matrix, :misclassification_error, :ranked_probability_score, :brier_score, :log_loss)
            same("k_fold.$what", r[what])
        end
        @test r.best == 1 && r.oos_error == r.ranked_probability_score && r.classes == LMH && size(r.predictions) == (length(y), 3, 1)
    end
    grid = k_fold_cv(X, y; grid = (; num_trees = [5, 10]), k_folds = 3, loss_function = :log, given...)
    same("k_fold.phat", grid.predictions[:, :, 2])
    @test grid.oos_error == grid.log_loss

    cv = (; num_trees_cvs = [5, 10], k_folds = 3, (name === :cloglog ? (;) : (; k_cvs = [1, 2]))...)
    flags = (; sparse_cvs = [true, false], (name === :cloglog ? (;) : (; sample_k_cvs = [false, true]))...)
    more = (; alpha_cvs = [0.95, 0.5], num_cuts_cvs = [nothing, 20])
    for (what, extra) in ("cv" => (;), "cv_more" => (; more..., cv_chain_share = 0.5, loss_function = :log), "random" => (; search = :random, search_budget = 4),
            "halving" => (; search = :halving, search_budget = 4), "bayesopt" => (; search = :bayesopt, search_budget = 4), "cv_flags" => flags)
        r = bart_machine_cv(X, y; cv..., extra..., given...)
        @test kind(r.model) === :ordinal
        same("$what.prediction", class_probabilities(r.model, map(c -> c[1:9], X)))
        same("$what.folds", r.folds)
        found = merge(Dict("$what.$k" => v for (k, v) in pairs(r.cv_stats)), r.cv_trials === nothing ? Dict{String, Any}() : Dict("$what.trial_$k" => v for (k, v) in pairs(r.cv_trials)))
        compared = [k for k in keys(want) if haskey(found, k)]
        @test length(compared) >= 7
        foreach(k -> same(k, found[k]), compared)
    end
    for (what, extra) in ("cv" => (;), "cv_random" => (; more..., search = :random, search_budget = 3), "cv_flags" => flags)
        text, _ = printed(() -> bart_machine_cv(X, y; cv..., extra..., given..., verbose = true))
        @test filter(startswith("  bartMachine CV"), split(text, '\n')) == ORDINAL_TEXTS["$name.$what"]
    end

    tests = ["x1" => (:x1, 5, nothing), "all" => (String[], 5, nothing), "stop" => (name === :mixed ? "x1" : ["x1", "x2"], 19, 0.15)]
    name === :mixed && append!(tests, ["linear" => ("x2", 5, nothing), "groups" => ("g", 5, nothing)])
    for (what, (covariates, num_permutations, stop_alpha)) in tests, num_threads in (1, 2)
        t = cov_importance_test(X, y; covariates, num_permutations, stop_alpha, num_trees = 10, given..., num_threads)
        same("test_$what.fit", [t.fit])
        same("test_$what.permuted_fits", t.permuted_fits)
        same("test_$what.p_value", [t.p_value])
        num_threads == 2 && @test plot_cov_importance_test(t) isa Figure
    end

    model = bart_machine_ordinal(X, y, LMH; num_trees = 10, Base.structdiff(given, (; levels = nothing))...)
    for (what, j) in (name === :mixed ? ("pd" => "x1", "pd_linear" => :x2) : ("pd" => "x1",))
        pd = pd_plot(model, X, j, want["$what.values"])
        same("$what.averages", pd.averages)
        same("$what.latent", pd.latent)
        @test size(pd.averages) == (3, 100, 3) && pd.figure isa Figure
    end
    @test_throws ArgumentError pd_plot(model, X, "g", [0.5])

    r = investigate_var_importance(X, y; num_replicates = 3, num_trees = 5, given...)
    @test r.features == (name === :mixed ? ["x1"] : ["x1", "x2", "g_a", "g_b", "g_c"])
    same("inclusion", r.shares)
    same("inclusion_trees", investigate_var_importance(X, y; num_replicates = 3, num_trees = 5, type = :trees, given...).shares)
    r = interaction_investigator(X, y; num_replicates = 3, num_trees = 5, given...)
    same("interactions.mean", r.mean)
    same("interactions.sd", r.sd)
    r = var_selection_by_permute(X, y; num_replicates = 2, num_permutations = 19, num_trees = 5, options = (; num_trees = 10), given...)
    same("select.inclusion", r.inclusion)
    same("select.chosen", r.chosen)
    @test plot_var_selection_by_permute(r) isa Figure
    r = var_selection_by_permute_cv(X, y; k_folds = 3, num_replicates = 2, num_permutations = 19, num_trees = 5, num_trees_final = 10, options = (; num_trees = 10), given...)
    same("selection.error_by_method", r.error_by_method)
    @test r.best_method === (:local, :global_max, :global_se)[Int(want["selection.best_method"][1]) + 1]
    @test r.important_vars_cv == r.features[Int.(want["selection.important_vars_cv"]) .+ 1]
end

@testset "ordinal models: errors" begin
    X, y = EX.X, EX_LEVELS
    options = (; num_trees = 5, num_burn_in = 5, num_samples = 10, num_chains = 1, seed = 7)
    @test occursin("levels", message(() -> k_fold_cv(X, EX.y; ordinal_link = :cloglog, options...)))
    @test occursin("target", message(() -> k_fold_cv(X, y; levels = LMH, target = "low", options...)))
    @test occursin("nu and q", message(() -> k_fold_cv(X, y; levels = LMH, grid = (; nu = [3]), options...)))
    @test occursin("loss_function", message(() -> k_fold_cv(X, y .== "low"; loss_function = :rps, options...)))
    @test occursin("k has no effect", message(() -> bart_machine_cv(X, y; levels = LMH, ordinal_link = :cloglog, k_cvs = [1, 2], options...)))
    @test occursin("ordinal", message(() -> pd_plot(bart_machine_extended(X, EX.y; linear_covariates = "x2", options...), X, "x1", [0.5])))
    @test_throws InterruptException cov_importance_test(X, y; levels = LMH, progress = _ -> false, options...)
end
