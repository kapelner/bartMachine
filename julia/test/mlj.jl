# The model types of MLJ: MLJ's own generic tests, and that everything they give is what the package's functions give
using MLJBase: MLJBase, machine, fit!, report, fitted_params, categorical, levels, pdf, predict_mean, predict_mode, feature_importances, serializable, restore!, scitype
using MLJTestInterface: MLJTestInterface
using Distributions: Distributions, quantile, logpdf
const MMI = MLJBase.MLJModelInterface

const SMALL = (num_trees = 10, num_burn_in = 50, num_samples = 60, num_chains = 2, seed = 3, num_threads = 1)
fitted_machine(model, data...; options...) = fit!(machine(model, data...); verbosity = 0, options...)
# saved to a file by Serialization, as MLJ's users do, and read again
function saved_and_read(mach)
    io = IOBuffer()
    MLJBase.Serialization.serialize(io, serializable(mach))
    return restore!(MLJBase.Serialization.deserialize(seekstart(io)))
end

@testset "MLJ: hyperparameters" begin
    all_of(names...) = Set(Iterators.flatten(names))
    options = merge(default_options(), (; k = 2.0))  # without a quantile, which the types do not have, k is 2
    for (T, defaults) in ((BartRegressor, options), (BartClassifier, merge(options, default_multiclass_options())))
        left_out = BartMachine.MLJ_LEFT_OUT[nameof(T)]
        # every option of the package is a hyperparameter, or left out on purpose
        @test all_of(fieldnames(T), left_out) == Set(keys(defaults)) && isdisjoint(fieldnames(T), left_out)
        model = T()
        @test all(isequal(getfield(model, name), defaults[name]) for name in fieldnames(T))
        # and the document string gives its default
        text = MMI.docstring(T)
        for name in fieldnames(T)
            written = match(Regex("^\\s*\\S `$name = (.*?)`", "m"), text)  # an item of the list
            @test written !== nothing && isequal(name => Core.eval(Main, Meta.parse(written[1])), name => defaults[name])
        end
        @test all(occursin(section, text) for section in ("Training data", "Hyperparameters", "Operations", "Fitted parameters", "Report", "Examples", "@load $(nameof(T)) pkg=BartMachine"))
        @test_throws ArgumentError T(trees = 3)
        @test_throws ArgumentError T(response_transform = :log)
        model.num_trees = 7; model.k = 3
        @test (model.num_trees, model.k) == (7, 3.0)
    end
    @test BartRegressor(mh_prob_steps = [0.3, 0.3, 0.4]).mh_prob_steps == (0.3, 0.3, 0.4)
end

@testset "MLJ: clean!" begin
    outside = (num_trees = 0, num_burn_in = -1, num_samples = -1, alpha = 1.5, beta = -1.0, k = 0.0, q = 1.0, nu = 0.0, num_chains = -1, thin = 0, num_cuts = 1_000_001,
        num_warm_start = -1, factor_orders = -1, s_sq_y = :mean, multiclass_method = :softmax, num_mc = 0)
    at_the_edge = (num_trees = 1, num_burn_in = 0, alpha = 1.0, beta = 0.0, thin = 1, num_mc = 1)
    @test keys(outside) == keys(BartMachine.MLJ_RULES)
    labels = [y > 4 ? "high" : y > 2 ? "mid" : "low" for y in Y]
    for (name, value) in pairs(outside)
        T = hasfield(BartRegressor, name) ? BartRegressor : BartClassifier
        model = @test_logs (:warn, Regex("^$name must be")) T(; name => value)
        @test isequal(getfield(model, name), BartMachine.mlj_defaults(T)[name]) && MMI.clean!(model) == ""
        # the rules are the engine's: it refuses the same values
        @test_throws ArgumentError bart_machine(X, T === BartRegressor ? Y : labels; SMALL..., name => value)
    end
    for (name, value) in pairs(at_the_edge)
        T = hasfield(BartRegressor, name) ? BartRegressor : BartClassifier
        @test getfield(@test_logs(T(; name => value)), name) == value
        @test bart_machine(X, T === BartRegressor ? Y : labels; SMALL..., name => value) !== nothing
    end
end

@testset "MLJ: the generic tests of MLJTestInterface" begin
    data = ((BartRegressor, MLJTestInterface.make_regression), (BartClassifier, MLJTestInterface.make_binary), (BartClassifier, MLJTestInterface.make_multiclass))
    for (T, make) in data, row_table in (false, true)
        failures, _ = MLJTestInterface.test([T], make(; row_table)...; mod = @__MODULE__, verbosity = 0, throw = false)
        @test isempty(failures)
    end
end

# numbers, whole numbers and factors, with missing values
const X_MLJ = (; X.x1, x2 = [i % 11 == 0 ? missing : v for (i, v) in enumerate(X.x2)], count = [i % 5 for i in 1:N], group = categorical(X.group),
    size = categorical([i % 13 == 0 ? missing : ["small", "medium", "large"][i % 3 + 1] for i in 1:N]; levels = ["small", "medium", "large"], ordered = true))
const HOLES = (use_missing_data = true, missing_indicators = true)
rows_of(X, rows) = map(column -> column[rows], X)

@testset "MLJ: BartRegressor" begin
    @test scitype(X_MLJ) <: MMI.input_scitype(BartRegressor) && scitype(Y) <: MMI.target_scitype(BartRegressor)
    @test !(scitype((; X.group)) <: MMI.input_scitype(BartRegressor))  # texts: to be coerced
    train, test = 1:90, 91:N
    mach = fitted_machine(BartRegressor(; SMALL..., HOLES...), X_MLJ, Y; rows = train)
    direct = bart_machine(rows_of(X_MLJ, train), Y[train]; SMALL..., HOLES...)
    X_test = rows_of(X_MLJ, test)
    model = fitted_params(mach).model
    @test model isa BartModel && bytes(model) == bytes(direct)
    expected = predict(direct, X_test)
    @test predict_mean(mach, X_test) == expected && predict_mean(mach; rows = test) == expected
    d = MLJBase.predict(mach, X_test)
    @test d isa AbstractVector{<:Distributions.Distribution} && MLJBase.mean.(d) ≈ expected
    # the distributions have the quantiles that the engine calls the prediction intervals
    intervals = calc_prediction_intervals(model, X_test; conf_level = 0.9)
    @test quantile.(d, 0.05) ≈ intervals[:, 1] rtol = 1e-6
    @test quantile.(d, 0.95) ≈ intervals[:, 2] rtol = 1e-6
    @test all(isfinite, logpdf.(d, Y[test])) && rand(first(d)) isa Float64
    @test calc_credible_intervals(model, X_test) == calc_credible_intervals(direct, X_test)
    r = report(mach)
    @test r.sigma == glance(direct).sigma && r.summary.rmse == summary_values(direct).rmse && r.var_props == get_var_props_over_chain(direct)
    @test r.summary.rhat_of === Symbol("f(x)") && isequal(r.summary.rhat, summary_values(direct).rhat) && r.summary.rhat isa Float64
    # the errors at other rows, from the model of the machine
    held_out = summary_values(model; new_data = X_test, new_y = Y[test])
    @test held_out.held_out_n == length(test) && held_out.held_out_rmse ≈ regression_errors(Y[test], expected).rmse && 0 <= held_out.held_out_coverage <= 1

    importances = feature_importances(mach)
    @test first.(importances) == collect(keys(X_MLJ)) && sum(last.(importances)) ≈ 1
    share = Dict(get_var_props_over_chain(direct))
    of(name) = sum(v for (k, v) in share if startswith(k, name) || startswith(k, "M_" * name))
    @test all(last(p) ≈ of(string(first(p))) for p in importances)

    again = saved_and_read(mach)
    @test fitted_params(again).model !== model && predict_mean(again, X_test) == expected
    @test calc_prediction_intervals(fitted_params(again).model, X_test) == calc_prediction_intervals(model, X_test)
    @test feature_importances(again) == importances && report(again).sigma == r.sigma

    # R's lines at verbosity 2, nothing at 1
    printed(verbosity) = mktemp() do path, io
        redirect_stdout(() -> MMI.fit(BartRegressor(; SMALL...), verbosity, X, Y), io)
        flush(io)
        read(path, String)
    end
    @test isempty(printed(1)) && occursin("bartMachine", printed(2))

    @test_throws ArgumentError MMI.fit(BartRegressor(; SMALL...), 0, X, string.(Y))
    @test_throws ArgumentError MMI.fit(BartRegressor(; SMALL...), 0, X, Y .> 2)
    @test_throws ArgumentError MMI.fit(BartRegressor(; SMALL...), 0, X_MLJ, Y)  # missing values without use_missing_data
    @test_throws ArgumentError MMI.fit(BartRegressor(; SMALL...), 0, X, [missing; Y[2:end]])
end

@testset "MLJ: the columns of the features" begin
    columns = ["a_b" => String[], "a" => ["b", "c"], "z" => String[], "many" => ["p", "q", "r"], "empty" => String[]]
    features = ["a_b", "z", "a_b", "a_c", "many_order_1", "many_order_2", "M_z", "M_a_b", "M_a_c", "M_many_order_1"]
    @test BartMachine.columns_of_features(columns, features) == [1, 3, 2, 2, 4, 4, 3, 2, 2, 4]
    model = bart_machine(X_MLJ, Y; SMALL..., HOLES..., factor_orders = 2)
    names = first.(training_columns(model))
    origin = BartMachine.columns_of_features(training_columns(model), feature_names(model))
    @test length(origin) == num_features(model) && any(contains("_order_2"), feature_names(model))
    @test all(startswith(replace(f, r"^M_" => ""), names[j]) for (f, j) in zip(feature_names(model), origin))
end

multiclass_columns(model, X, labels) = predict(model, X)[:, indexin(labels, class_names(model))]

@testset "MLJ: BartClassifier, two classes" begin
    # the order of the pool is not that of the texts, and a level is never seen
    y = categorical([v > 3 ? "good" : "poor" for v in Y]; levels = ["unseen", "poor", "good"], ordered = true)
    swapped = categorical(string.(y); levels = ["good", "poor"])
    @test scitype(swapped) <: MMI.target_scitype(BartClassifier)
    for (target, last_level) in ((y, "good"), (swapped, "poor"))
        mach = fitted_machine(BartClassifier(; SMALL..., HOLES...), X_MLJ, target)
        direct = bart_machine(X_MLJ, string.(target); target = last_level, SMALL..., HOLES...)
        model = fitted_params(mach).model
        @test bytes(model) == bytes(direct) && class_names(model)[2] == last_level
        d = MLJBase.predict(mach, X_MLJ)
        @test pdf.(d, last_level) == predict(direct, X_MLJ)
        @test levels(first(d)) == levels(target) && levels(predict_mode(mach, X_MLJ)) == levels(target)
        @test string.(predict_mode(mach, X_MLJ)) == predict_class(direct, X_MLJ)
        @test target === swapped || all(iszero, pdf.(d, "unseen"))
        @test report(mach).summary.confusion_matrix == summary_values(direct).confusion_matrix && sum(last.(feature_importances(mach))) ≈ 1
        @test summary_values(model; new_data = X_MLJ, new_y = target).held_out_brier_score ≈ MLJBase.mean(abs2, (target .== last_level) .- predict(direct, X_MLJ))
        again = saved_and_read(mach)
        @test pdf.(MLJBase.predict(again, X_MLJ), last_level) == pdf.(d, last_level)
        @test levels(first(MLJBase.predict(again, X_MLJ))) == levels(target) && class_names(fitted_params(again).model) == class_names(model)
    end
    classifier = BartClassifier(; SMALL...)
    @test_throws ArgumentError MMI.fit(classifier, 0, X, string.(y))  # not categorical
    @test_throws ArgumentError MMI.fit(classifier, 0, X, Y)
    @test_throws ArgumentError MMI.fit(classifier, 0, X, categorical(fill("one", N)))
    @test_throws ArgumentError MMI.fit(classifier, 0, X, categorical([missing; string.(y[2:end])]))
end

@testset "MLJ: BartClassifier, three classes" begin
    names = ["low", "mid", "high"]  # sorted by their texts: high, low, mid
    y = categorical([v > 4 ? "high" : v > 2 ? "mid" : "low" for v in Y]; levels = [names; "unseen"], ordered = true)
    for method in (:probit_independent, :sequential)
        mach = fitted_machine(BartClassifier(; SMALL..., HOLES..., multiclass_method = method), X_MLJ, y)
        direct = bart_machine(X_MLJ, string.(y); SMALL..., HOLES..., multiclass_method = method)
        model = fitted_params(mach).model
        @test model isa BartMulticlassModel && multiclass_method(model) === method
        d = MLJBase.predict(mach, X_MLJ)
        @test pdf(d, names) == multiclass_columns(direct, X_MLJ, names) && all(iszero, pdf.(d, "unseen"))
        @test levels(first(d)) == [names; "unseen"] && string.(predict_mode(mach, X_MLJ)) == predict_class(direct, X_MLJ)
        @test summary_values(model; new_data = X_MLJ, new_y = y).held_out_misclassification_error ≈ MLJBase.mean(string.(predict_mode(mach, X_MLJ)) .!= string.(y))
        @test string.(fitted_params(mach).classes) == names && sum(last.(feature_importances(mach))) ≈ 1
        again = saved_and_read(mach)
        @test pdf(MLJBase.predict(again, X_MLJ), names) == pdf(d, names) && levels(first(MLJBase.predict(again, X_MLJ))) == levels(y)
    end
    # rows that have two of the classes only: a model of two classes, whose options for three are ignored
    X_factors = merge(X, (; group = categorical(X.group)))
    two = findall(!=("high"), y)
    mach = fitted_machine(BartClassifier(; SMALL..., multiclass_method = :sequential), X_factors, y; rows = two)
    @test fitted_params(mach).model isa BartModel && all(iszero, pdf.(MLJBase.predict(mach, X_factors), "high"))
    # classes that are not texts
    whole = categorical([v > 4 ? 10 : v > 2 ? 9 : 1 for v in Y])  # by their texts: 1, 10, 9
    mach = fitted_machine(BartClassifier(; SMALL...), X_factors, whole)
    direct = bart_machine_multiclass(X, string.(whole); SMALL...)
    @test pdf(MLJBase.predict(mach, X_factors), [1, 9, 10]) == multiclass_columns(direct, X, ["1", "9", "10"])
end

@testset "BartMachine without MLJ" begin
    code = """
        using BartMachine
        loaded = Set(p.name for p in keys(Base.loaded_modules))
        isdisjoint(loaded, ["MLJBase", "Distributions", "MLJ"]) || error("loaded too much")
        X = (; x = collect(1.0:30))
        model = bart_machine(X, 2 .* X.x; num_trees = 5, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 1, num_threads = 1)
        length(predict(model, X)) == 30 || error("no predictions")
        try
            BartMachine.MMI.predict(BartRegressor(), model, X)
        catch e
            occursin("load MLJ", e.msg) || rethrow()
            print("fine")
        end
        """
    @test read(`$(Base.julia_cmd()) --startup-file=no --project=$(Base.active_project()) -e $code`, String) == "fine"
end
