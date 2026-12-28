# Models with nonparametric errors against bindings/reference/dpm (what R gives: make_dpm_reference.R): the same model files, numbers and texts, fitted and loaded

const DPM = joinpath(REFERENCE, "dpm")
const DPM_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(DPM, "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
const DPM_MODELS = let X = EX.X
    with_missing = (; X..., x2 = [i % 7 == 3 ? missing : v for (i, v) in enumerate(X.x2)])
    ("plain" => (X, (;)), "linear" => (X, (; linear_covariates = "x2", error_prior = (nu = 5, q = 0.9, mean_scale = 5, concentration = 0.7))),
        "missing" => (with_missing, (; use_missing_data = true, error_prior = Dict("max_clusters" => 20, "power" => 0))), "mean" => (X, (; s_sq_y = :variance)))
end

@testset "nonparametric errors: $name" for (name, (X, options)) in DPM_MODELS
    want = Dict(reference_lines("dpm", "$name.txt"))
    file = joinpath(DPM, "$name.bart")
    given = (; nonparametric_errors = true, EX_OPTIONS..., options...)
    @test bytes(bart_machine_extended(X, EX.y; num_threads = 1, given...)) == read(file)
    fitted = haskey(options, :linear_covariates) ? bart_machine_extended(X, EX.y; num_threads = 2, given...) : bart_machine(X, EX.y; num_threads = 2, given...)
    @test fitted isa BartExtendedModel && bytes(fitted) == read(file) && kind_of(file) === :nonparametric_errors
    loaded = bart_machine_load(file)
    @test loaded isa BartExtendedModel && bytes(loaded) == read(file)
    rows = map(c -> c[1:9], X)
    for (model, state) in ((fitted, "fit"), (loaded, "loaded"))
        @test kind(model) === :nonparametric_errors && has_nonparametric_errors(model) && !is_heteroskedastic(model)
        r = extended_predictions(model, rows; keep_draws = true)
        @test all(key -> same_values(r[key], want[String(key)]), (:mean, :lower, :upper, :draws, :prediction_lower, :prediction_upper))
        @test same_values(calc_prediction_intervals(model, rows; conf_level = 0.8), [want["prediction_80_lower"]; want["prediction_80_upper"]])
        e = get_error_density(model)
        @test keys(e) == (:grid, :density, :intervals, :density_posterior_samples, :num_clusters, :concentration)
        @test size(e.intervals) == (201, 2) && size(e.density_posterior_samples) == (201, 100)
        @test all(key -> same_values(e[key], want["density.$key"]), (:grid, :density, :intervals, :num_clusters, :concentration))
        e = get_error_density(model; grid = [-1, -0.5, 0, 0.5, 1], conf_level = 0.8)
        @test all(key -> same_values(e[key], want["density_at.$key"]), (:density, :intervals, :density_posterior_samples))
        @test same_values(get_sigsqs(tree_model(model)), want["sigsqs"])
        haskey(want, "beta") && @test same_values(get_linear_part(model).beta, want["beta"])
        @test mask_build(summary(model)) == DPM_TEXTS["$name.$state"]
        s = summary_values(model; new_data = X, new_y = reverse(EX.y))
        @test all(key -> same_values([s[key]], want["errors.$key"]), (:held_out_n, :held_out_rmse, :held_out_coverage))
    end
    name == "plain" && @test mask_build(summary(fitted; new_data = X, new_y = reverse(EX.y))) == DPM_TEXTS["plain.held_out"]
    s = summary_values(fitted)
    @test !haskey(s, :normality_p_val)
    @test all(key -> same_values([s[key]], want["summary.$key"]), (:sigsq_mean, :num_clusters_mean, :rmse, :rhat))
    @test isapprox(s[:zero_mean_p_val], only(want["summary.zero_mean_p_val"]); rtol = 1e-9)  # R's own t-test
    @test bart_machine_convergence_diagnostics(fitted, X).text == DPM_TEXTS["$name.convergence"]
    @test occursin("does not assume normal errors", message(() -> check_assumption_error_normality(fitted; plot = false)))
end

@testset "nonparametric errors: what is refused" begin
    (; X, y) = EX
    refused(words, fit = bart_machine_extended; y = y, o...) = occursin(words, message(() -> fit(X, y; nonparametric_errors = true, EX_OPTIONS..., o...)))
    @test refused("heteroskedastic"; heteroskedastic = true)
    @test refused("random_intercepts"; random_intercepts = "g")
    @test refused("censored"; censored = y .> 1)
    @test refused("response_transform"; y = exp.(y), response_transform = :log)
    @test refused("num_warm_start", bart_machine; num_warm_start = 2)
    @test refused("numeric response", bart_machine; y = [v > 1 ? "a" : "b" for v in y])
    @test refused("above 2"; error_prior = (; nu = 2))
    @test refused("it has df"; error_prior = (; df = 2))
    @test refused("finite"; error_prior = (; nu = NaN))
    @test refused("by name"; error_prior = 3)
    @test occursin("only used with", message(() -> bart_machine(X, y; error_prior = (; nu = 5), EX_OPTIONS...)))
    for fit in (k_fold_cv, bart_machine_cv, cov_importance_test, investigate_var_importance, var_selection_by_permute, interaction_investigator)
        @test refused("nonparametric_errors", fit)
    end
    other = bart_machine_load(joinpath(EXTENDED, "heteroskedastic.bart"))
    @test !has_nonparametric_errors(other) && occursin("not built with nonparametric_errors", message(() -> get_error_density(other)))
    model = bart_machine_load(joinpath(DPM, "plain.bart"))
    @test_throws ArgumentError get_error_density(model; grid = Float64[])
    @test_throws ArgumentError get_error_density(model; conf_level = 1)
end
