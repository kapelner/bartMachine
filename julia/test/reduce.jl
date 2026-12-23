# The engine's reduction, which gives R's sums and means bit for bit, and the averages of the package that use it
@testset "reduce as R" begin
    x = [1.0 0.1 NaN; NaN 0.2 NaN; 2.5 0.3 NaN]
    means = engine_mean(x; dims = 1, skipnan = true)
    @test means[1] == (1.0 + 2.5) / 2 && means[2] == (0.1 + 0.2 + 0.3) / 3 && isnan(means[3])
    @test engine_sum(x; dims = 2, skipnan = true) == [1.0 + 0.1, 0.2, 2.5 + 0.3]
    @test all(isnan, engine_sum(x; dims = 2))
    @test engine_mean([0.1, 0.2, 0.3]) == (0.1 + 0.2 + 0.3) / 3
    @test_throws ArgumentError engine_sum(x; dims = 3)
    v = collect(0:59) ./ 60
    X = (x = v, z = [((i * 7) % 11) / 11 for i in 0:59])
    inclusion = investigate_var_importance(X, 3 .* X.x .+ X.z; num_replicates = 3, num_trees = 10, num_burn_in = 20, num_samples = 50, num_chains = 1, seed = 1,
        num_threads = 1)
    @test inclusion.mean == engine_mean(inclusion.shares; dims = 1)
end

# The engine's errors: what the package gives is what the engine gives, with ==
@testset "errors as R" begin
    y, p = [1.0, 2.0, 4.0, 3.5], [1.5, 2.0, 3.0, 3.0]
    e = regression_errors(y, p)
    out = zeros(4)
    @test ccall(BartMachine.sym(:bart_regression_errors), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Ptr{Float64}), y, p, 4, out) == 0
    @test [e.L1, e.L2, e.rmse, e.pseudo_rsq] == out && (e.L1, e.L2) == (2.0, 1.5)
    y, prob = [1.0, 0.0, 1.0, 0.0, 1.0], [0.9, 0.2, 0.4, 0.7, 0.6]
    c = classification_errors(y, prob)
    counts, out = zeros(Int32, 4), zeros(3)
    @test ccall(BartMachine.sym(:bart_classification_errors), Int32, (Ptr{Float64}, Ptr{Float64}, Int32, Cdouble, Ptr{Int32}, Ptr{Float64}),
        y, prob, 5, 0.5, counts, out) == 0
    @test c.counts == [2 1; 1 1] && vec(permutedims(c.counts)) == counts && [c.misclassified, c.brier, c.log_loss] == out
    @test_throws ArgumentError regression_errors(y, prob[1:2])
end

# R's average of the predictions of a bartMachineArr: what the package gives is what the engine gives, with ==
@testset "average_prediction as R" begin
    v = collect(0:59) ./ 60
    X = (x = v, z = [((i * 7) % 11) / 11 for i in 0:59])
    y = 3 .* X.x .+ X.z
    small = (num_trees = 10, num_burn_in = 20, num_samples = 50, num_chains = 1, num_threads = 1)
    a, b = bart_machine(X, y; small..., seed = 1), bart_machine(X, y; small..., seed = 2)
    @test predict_bart_machine_arr([a, a], X) == predict(a, X)
    average = predict_bart_machine_arr([a, b], X)
    out = zeros(60)
    status = GC.@preserve a b BartMachine.with_table(BartMachine.Data(X, a)) do table
        ccall(BartMachine.sym(:bart_average_prediction), Int32, (Ptr{Ptr{Cvoid}}, Int32, Ptr{Cvoid}, Int32, Ptr{Float64}),
            Ptr{Cvoid}[BartMachine.handle(a), BartMachine.handle(b)], 2, table, 1, out)
    end
    @test status == 0 && average == out
    # mismatched models: other columns, or a classification beside a regression; and no models
    other = bart_machine((x = v,), y; small..., seed = 1)
    @test_throws ArgumentError predict_bart_machine_arr([a, other], X)
    classifier = bart_machine(X, ifelse.(y .> 2, "high", "low"); small..., seed = 1)
    @test_throws ArgumentError predict_bart_machine_arr([a, classifier], X)
    @test_throws ArgumentError predict_bart_machine_arr(BartModel[], X)
end
