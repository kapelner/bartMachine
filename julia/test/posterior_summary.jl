# summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R)

@testset "summarize_posterior_via" begin
    want = Dict(reference_lines("posterior_summary", "numbers.txt"))
    warnings = readlines(joinpath(REFERENCE, "posterior_summary", "warnings.txt"))
    vias = (:mean, :median, :mode)
    # the result of f(), and whether it gives this warning (nothing: none)
    told(f, warning) = warning === nothing ? (@test_logs f()) : (@test_logs (:warn, warning) f())
    (; X, y, time) = EX
    X1, y1 = reference_data("regression")
    plain = bart_machine_load(joinpath(REFERENCE, "regression", "model.bart"))
    for via in vias
        @test same_values(predict(plain, X1; summarize_posterior_via = via), want["regression.$via"])
        test = bart_predict_for_test_data(plain, X1, reverse(y1); summarize_posterior_via = via)
        @test same_values([test.L1, test.L2, test.rmse], [want["test.$via.$what"][1] for what in ("L1_err", "L2_err", "rmse")])
    end
    for (name, file) in ("upper" => ("quantile", "upper.bart"), "heteroskedastic" => ("extended", "heteroskedastic.bart"), "of_log" => ("extended", "of_log.bart"),
            "unreliable" => ("posterior_summary", "unreliable.bart"))
        model = bart_machine_load(joinpath(REFERENCE, file...))
        for via in vias
            bad = name == "unreliable" && via === :mean
            r = told(() -> extended_predictions(model, X; summarize_posterior_via = via), bad ? warnings[1] : nothing)   # without verbose
            @test same_values(r.y_hat, want["$name.$via"]) && same_values(r.mean, want["$name.mean"]) 
            @test told(() -> predict(model, X; summarize_posterior_via = via), bad ? warnings[1] : nothing) == r.y_hat   # a vector: the warning is the only sign
            bad && told(() -> (calc_credible_intervals(model, X), bart_machine_get_sd_posterior(model, X)), nothing)   # give no means
            @test haskey(r, :unreliable_means) == (via === :mean && is_log_response(model))
            bad && @test same_values([r.unreliable_means;], want["unreliable_means"])
            if name == "upper"
                test = bart_predict_for_test_data(model, X, reverse(y); summarize_posterior_via = via)
                @test same_values([test.check_loss, test.pseudo_r1, test.share_below], [want["test_upper.$via.$what"][1] for what in ("check_loss", "PseudoR1", "share_below")])
            end
        end
        if is_log_response(model)   # the held-out RMSE is that of the means
            warning = name == "unreliable" ? warnings[1] : nothing
            s = told(() -> summary_values(model; new_data = X, new_y = time), warning)
            @test s.unreliable_means === (name == "unreliable" ? Int(want["unreliable_means"][1]) : 0)
            @test occursin("held-out statistics", told(() -> summary(model; new_data = X, new_y = time), warning))
        end
    end
    folds, noise = [mod1(i, 3) for i in eachindex(y)], (; heteroskedastic = true, num_variance_trees = 5)
    for (name, response, given) in (("cv", y, (;)), ("cv_hetero", y, noise), ("cv_log", time, (; response_transform = :log)),
            ("cv_unreliable", time, (; response_transform = :log, variance_prior_sd = 10, noise...))), via in vias
        cv = told(() -> k_fold_cv(X, response; k_folds = 3, folds_vec = folds, summarize_posterior_via = via, given..., EX_OPTIONS...),
            name == "cv_unreliable" && via === :mean ? warnings[2] : nothing)
        @test same_values(cv.predictions, want["$name.$via.y_hat"])
        @test same_values([cv.L1; cv.L2; cv.rmse; cv.pseudo_rsq], [want["$name.$via.$what"][1] for what in ("L1_err", "L2_err", "rmse", "PseudoRsq")])
    end
    no = "is for regression: the predictions of this model are the posterior means of class probabilities"
    ordinal = bart_machine_load(joinpath(REFERENCE, "extended", "ordinal.bart"))
    classes = bart_machine_load(joinpath(REFERENCE, "classification", "model.bart"))
    @test occursin(no, message(() -> predict(ordinal, X; summarize_posterior_via = :mode)))
    @test occursin(no, message(() -> predict(classes, reference_data("classification")[1]; summarize_posterior_via = :median)))
    @test occursin("must be one of", message(() -> predict(plain, X1; summarize_posterior_via = :average)))
end
