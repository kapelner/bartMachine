# Quantile models against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and loaded

# also the number of cores, which is 1 without OpenMP: R's texts of the quantile and nonparametric errors models have 2
mask_build(text) = replace(text, r"built in [0-9.e-]+ secs on [0-9]+ cores?," => "built in <time> secs on 2 cores,")

const QUANTILE_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(REFERENCE, "quantile", "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end

@testset "quantile: $name" for (name, given) in ("upper" => (; quantile = 0.8), "upper_k2" => (; quantile = 0.8, k = 2),
        "mixed" => (; quantile = 0.3, linear_covariates = ["x2"], random_intercepts = "g"))
    want = Dict(reference_lines("quantile", "$name.txt"))
    file = joinpath(REFERENCE, "quantile", "$name.bart")
    fitted = bart_machine_extended(EX.X, EX.y; EX_OPTIONS..., given..., num_threads = 2)
    @test bytes(fitted) == read(file) == bytes(bart_machine_extended(EX.X, EX.y; EX_OPTIONS..., given..., num_threads = 1))
    name == "mixed" || @test bytes(bart_machine(EX.X, EX.y; EX_OPTIONS..., given...)) == read(file)
    loaded = bart_machine_load(file)
    @test loaded isa BartExtendedModel && bytes(loaded) == read(file)
    X = name == "mixed" ? (; EX_NEW..., g = [EX_NEW.g[1:9]; "d"]) : EX_NEW
    for (model, state) in ((fitted, "fit"), (loaded, "loaded"))
        @test kind(model) === :quantile && model_quantile(model) == given.quantile
        r = extended_predictions(model, X; keep_draws = true)
        @test r.y_hat == r.mean
        r = Base.structdiff(r, (; y_hat = nothing))
        @test Set(keys(r)) == Set([:mean, :lower, :upper, :draws]) && all(key -> same_values(r[key], want[String(key)]), keys(r))
        name == "mixed" && (part = get_linear_part(model); @test all(key -> same_values(part[key], want[String(key)]), keys(part)))
        @test same_values(get_sigsqs(tree_model(model)), want["sigsqs"]) && mask_build(summary(model)) == QUANTILE_TEXTS["$name.$state"]
        test = bart_predict_for_test_data(model, EX.X, reverse(EX.y))
        for (key, r_name) in (:y_hat => "y_hat", :e => "e", :check_loss => "check_loss", :pseudo_r1 => "PseudoR1", :share_below => "share_below")
            @test same_values([test[key];], want["test.$r_name"])
        end
        s, g = summary_values(model), glance(model)
        @test !haskey(s, :rmse) && keys(g)[(end - 5):end] == (:sigma, :rmse, :r_squared, :quantile, :check_loss, :pseudo_r1)
        for key in (:quantile, :prior_k, :sigsq_mean, (state == "fit" ? (:check_loss, :PseudoR1, :share_below, :rhat, :sig_sq_est) : ())...)
            @test same_values([s[key];], want["summary.$key"])
        end
        @test isnan(g.sigma) && isnan(g.rmse) && isnan(g.r_squared) && (state == "loaded" || same_values([g.check_loss], want["glance.check_loss"]))
        for refused in (() -> calc_prediction_intervals(model, X), () -> calc_prediction_intervals(tree_model(model), EX.X),
                () -> check_assumption_error_normality(model; plot = false), () -> summary(model; new_data = EX.X, new_y = EX.y))
            @test occursin("does not support quantile models (this one was built with quantile = $(given.quantile))", message(refused))
        end
    end
    @test same_values(fit_results(fitted).check_loss, want["summary.check_loss"])
    @test sprint(show, MIME("text/plain"), bart_machine_convergence_diagnostics(fitted, EX.X)) == rstrip(QUANTILE_TEXTS["$name.convergence"], '\n')
end

@testset "quantile: cross-validation, the default of k and refusals" begin
    (; X, y, time, event, treatment) = EX
    want, folds = Dict(reference_lines("quantile", "cv.txt")), [mod1(i, 3) for i in eachindex(y)]
    for (name, given) in ("upper" => (;), "upper_k2" => (; k = 2))
        cv = k_fold_cv(X, y; k_folds = 3, folds_vec = folds, quantile = 0.8, given..., EX_OPTIONS...)
        @test same_values(cv.predictions, want["$name.y_hat"]) && same_values(cv.check_loss, want["$name.check_loss"]) && cv.oos_error == cv.check_loss
        @test same_values(cv.pseudo_r1, want["$name.PseudoR1"]) && same_values(cv.share_below, want["$name.share_below"]) && !haskey(cv, :rmse)
    end
    file(; o...) = bytes(bart_machine(X, y; EX_OPTIONS..., o...))
    @test file(quantile = 0.8) == file(quantile = 0.8, k = 5) != file(quantile = 0.8, k = 2)
    @test file() == file(k = 2) == file(quantile = nothing)
    refused(; f = bart_machine, y = y, o...) = message(() -> f(X, y; quantile = 0.5, EX_OPTIONS..., o...))
    for bad in (0, 1, -0.1, 1.1, NaN)
        @test occursin("strictly between 0 and 1", refused(quantile = bad)) && occursin("strictly between 0 and 1", refused(f = k_fold_cv, quantile = bad))
    end
    @test occursin("censored", refused(f = bart_machine_extended, censored = event .== 0)) && occursin("censored", refused(f = bart_machine_extended, y_upper = y .+ 1))
    @test occursin("heteroskedastic", refused(f = bart_machine_extended, heteroskedastic = true)) && occursin("num_warm_start", refused(num_warm_start = 2))
    @test occursin("exp() of the predictions", refused(response_transform = :log)) && occursin("must be numeric", refused(y = [v > 1 ? "a" : "b" for v in y]))
    @test occursin("check loss", refused(f = bart_machine_cv, k_folds = 2)) && occursin("quantile models", refused(f = cov_importance_test, num_permutations = 2))
    @test occursin("this kind of model", message(() -> bart_machine_causal(X, treatment, y; quantile = 0.5, EX_OPTIONS...)))
    plain = bart_machine_extended(X, y; linear_covariates = ["x2"], EX_OPTIONS...)
    @test model_quantile(plain) === nothing && occursin("for quantile models", message(() -> bart_predict_for_test_data(plain, X, y)))
end
