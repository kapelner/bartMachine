# The models built on the fits against bindings/reference/wrappers: fitted, the bytes of <kind>.bart; loaded, every number of
# <kind>_predictions.txt, exactly

const WRAPPERS = joinpath(REFERENCE, "wrappers")
const WRAPPER_KINDS = ("causal", "survival", "competing_risks", "recurrent", "hurdle")

function wrapper_data()
    _, d = read_columns("wrappers", "data.csv")
    n = length(d["x1"])
    histories = [Float64[] for _ in 1:n]
    _, e = read_columns("wrappers", "event_times.csv")
    for (s, t) in zip(e["subject"], e["time"])
        push!(histories[parse(Int, s)], parse(Float64, t))
    end
    return d, histories
end
covariates(d, rows) = (x1 = numbers(d["x1"][rows]), x2 = numbers(d["x2"][rows]), g = d["g"][rows])

# options.txt: the settings of bart_options, and num_time_points for survival and competing risks
function wrapper_settings()
    options, time_points = Dict{Symbol, Any}(), 0
    for line in readlines(joinpath(WRAPPERS, "options.txt"))
        key, value = split(line, '=')
        v = parse(Int, split(value)[1])
        key == "num_time_points" ? (time_points = v) : key == "sparse" ? (options[:sparse] = v != 0) :
            key == "sample_k" ? (options[:sample_k] = v < 0 ? nothing : v != 0) : (options[Symbol(key)] = v)
    end
    return options, time_points
end

function fit_wrapper_reference(d, histories, kind; num_threads = 1)
    options, time_points = wrapper_settings()
    X = covariates(d, 1:length(d["x1"]))
    time = numbers(d["time"])
    kind == "causal" && return bart_machine_causal(X, numbers(d["treatment"]), numbers(d["y"]); num_threads, options...)
    kind == "survival" && return bart_machine_survival(X, time, parse.(Int, d["event"]); num_threads, num_time_points = time_points, options...)
    kind == "competing_risks" && return bart_machine_competing_risks(X, time, parse.(Int, d["cause"]); num_threads, num_time_points = time_points, options...)
    kind == "recurrent" && return bart_machine_recurrent(X, histories, numbers(d["end_time"]); num_threads, options...)
    return bart_machine_hurdle(X, numbers(d["y_hurdle"]); num_threads, options...)
end

# what <kind>_predictions.txt holds, computed with the model
function wrapper_predictions(d, histories, kind, model)
    first = covariates(d, 1:10)
    parts = if kind == "causal"
        ["effects" => predict(model, first)]
    elseif kind in ("survival", "competing_risks")
        ["curves" => predict(model, first), "hazard_ratio" => bart_machine_hazard_ratio(model, first, covariates(d, 11:20))]
    elseif kind == "recurrent"
        ["recurrent" => predict(model, first, histories[1:10], numbers(d["end_time"][1:10]))]
    else
        ["hurdle" => predict(model, first)]
    end
    return [("$what.$name", vec(collect(values))) for (what, r) in parts for (name, values) in pairs(r)]
end

expected_predictions(kind) = map(readlines(joinpath(WRAPPERS, "$(kind)_predictions.txt"))) do line
    fields = split(line)
    values = Float64[parse(Float64, f) for f in fields[2:end]]  # exact, and reads "inf"
    # the file numbers the subjects from 0 (the engine's), Julia from 1
    (String(fields[1]), fields[1] == "recurrent.record_subject" ? values .+ 1 : values)
end

@testset "models built on the fits" begin
    d, histories = wrapper_data()
    roles_of = Dict("causal" => ["outcome", "propensity"], "survival" => ["event_1"], "competing_risks" => ["event_1", "event_2"],
        "recurrent" => ["intensity"], "hurdle" => ["zero", "positive"])
    @testset "fitted $kind gives the bytes of the reference" for kind in WRAPPER_KINDS
        want = read(joinpath(WRAPPERS, "$kind.bart"))
        model = fit_wrapper_reference(d, histories, kind)
        @test BartMachine.kind(model) === Symbol(kind)
        @test bytes(model) == want
        text = read(joinpath(WRAPPERS, "summary_$(kind)_fit.txt"), String)  # R's print(), line for line
        @test summary(model) == text
        @test sprint(show, MIME("text/plain"), model) == rstrip(text, '\n')
        @test isempty(fit_results(model)) == (kind == "hurdle")
        kind == "causal" && @test size(fit_results(model).cate_draws) == (80, 100)
        if kind in ("survival", "competing_risks", "recurrent")  # subjects from 1, the first training row first
            @test fit_results(model).record_subject[1] == 1 && maximum(fit_results(model).record_subject) == 80
        end
        path = joinpath(mktempdir(), "w.bart")
        write(path, model)
        @test read(path) == want
        if kind in ("causal", "competing_risks", "recurrent")
            four = fit_wrapper_reference(d, histories, kind; num_threads = 4)
            @test bytes(four) == want
            @test wrapper_predictions(d, histories, kind, four) == expected_predictions(kind)
        end
    end
    @testset "sparse is off by default for causal effects only" begin
        options, _ = wrapper_settings()
        delete!(options, :sparse)
        X = covariates(d, 1:80)
        causal(; more...) = bytes(bart_machine_causal(X, numbers(d["treatment"]), numbers(d["y"]); num_threads = 1, options..., more...))
        hurdle(; more...) = bytes(bart_machine_hurdle(X, numbers(d["y_hurdle"]); num_threads = 1, options..., more...))
        @test default_options().sparse === nothing
        @test causal() == causal(sparse = false) == causal(sparse = nothing)
        @test causal(sparse = true) == read(joinpath(WRAPPERS, "causal.bart")) != causal()
        @test hurdle() == hurdle(sparse = true) == read(joinpath(WRAPPERS, "hurdle.bart")) != hurdle(sparse = false)
    end
    @testset "the sparse prior for the covariates only" begin
        options, _ = wrapper_settings()
        X = covariates(d, 1:80)
        fit(; more...) = bart_machine_causal(X, numbers(d["treatment"]), numbers(d["y"]); options..., more...)
        want = read(joinpath(WRAPPERS, "causal_sparse_x.bart"))
        @test bytes(fit(; num_threads = 1, sparse_covariates_only = true)) == want
        @test bytes(fit(; num_threads = 4, sparse_covariates_only = true)) == want
        @test wrapper_predictions(d, histories, "causal", bart_machine_load(joinpath(WRAPPERS, "causal_sparse_x.bart"))) == expected_predictions("causal_sparse_x")
        @test bytes(fit(; num_threads = 1, sparse = nothing, sparse_covariates_only = true)) == want  # sparse need not be given
        @test bytes(fit(; num_threads = 1, sparse_covariates_only = false)) == read(joinpath(WRAPPERS, "causal.bart"))
        @test_throws ArgumentError fit(; sparse = false, sparse_covariates_only = true)
        @test_throws ArgumentError fit(; cov_prior_vec = [1, 1, 1], added_weights = [1.0, 1.0], sparse_covariates_only = true)
    end
    @testset "loaded $kind predicts every number of the reference" for kind in WRAPPER_KINDS
        path = joinpath(WRAPPERS, "$kind.bart")
        @test kind_of(path) === Symbol(kind)
        model = bart_machine_load(path)
        @test model isa BartWrapperModel
        got, want = wrapper_predictions(d, histories, kind, model), expected_predictions(kind)
        @test first.(got) == first.(want)
        for ((name, g), (_, w)) in zip(got, want)
            @test g == w  # no NaN occurs in the files
        end
        @test bytes(model) == read(path)
        @test isempty(fit_results(model))
        @test first.(roles(model)) == roles_of[kind] && all(==(10), last.(roles(model)))
        @test training_columns(model) == ["x1" => String[], "x2" => String[], "g" => ["a", "b", "c"]]
        @test feature_names(model) == ["x1", "x2", "g_a", "g_b", "g_c"]
        @test num_samples(model) == 100 && !use_missing_data(model) && event_level(model) === nothing
        s = summary_values(model)
        @test haskey(s, :conf_level)
        @test summary(model) == read(joinpath(WRAPPERS, "summary_$(kind)_loaded.txt"), String)
        kind == "causal" && @test size(s.estimates) == (3, 4)
        @test occursin(kind, sprint(show, model))
        close(model)
        @test_throws ArgumentError summary_values(model)
        @test_throws ArgumentError summary(model)
        @test sprint(show, model) == "BartWrapperModel (closed)"
        close(model)
    end
    @testset "version 1 and 2 of the model file, and bart_machine_load of every kind" begin
        for name in ("regression", "classification")
            v1, v2 = read(joinpath(REFERENCE, name, "model_v1.bart")), read(joinpath(REFERENCE, name, "model.bart"))
            old = read(joinpath(REFERENCE, name, "model_v1.bart"), BartModel)
            X, _ = reference_data(name)
            _, p = read_columns(name, "predictions.csv")
            @test predict(old, X) == numbers(p["mean"])
            name == "classification" && set_classes!(old, "0", "1")  # which version 1 does not hold
            without = name == "classification" ? read(joinpath(REFERENCE, name, "model_v2.bart")) : v2
            @test bytes(old) == v2 && bytes(old; version = 2) == without && bytes(old; version = 1) == v1
            @test bytes(fit_reference(name, 1); version = 1) == v1
            @test_throws ArgumentError bytes(old; version = 7)
            m = bart_machine_load(v1)
            @test m isa BartModel && kind(m) === Symbol(name) && kind_of(v2) === Symbol(name)
        end
        @test_throws ArgumentError read(joinpath(REFERENCE, "regression", "model.bart"), BartWrapperModel)
        @test_throws ArgumentError read(joinpath(WRAPPERS, "hurdle.bart"), BartModel)
        @test_throws ArgumentError kind_of(Vector{UInt8}("something else"))
    end
    @testset "refusals" begin
        options, _ = wrapper_settings()
        X, first = covariates(d, 1:80), covariates(d, 1:10)
        time, yh = numbers(d["time"]), numbers(d["y_hurdle"])
        hurdle = bart_machine_load(joinpath(WRAPPERS, "hurdle.bart"))
        survival = bart_machine_load(joinpath(WRAPPERS, "survival.bart"))
        # a keyword or a history that is not of the kind
        @test occursin("rmst_horizon", message(() -> predict(hurdle, first; rmst_horizon = 1)))
        @test occursin("keep_draws", message(() -> predict(survival, first; keep_draws = true)))
        @test occursin("new_propensity", message(() -> predict(survival, first; new_propensity = fill(0.5, 10))))
        @test_throws ArgumentError predict(survival, first, histories[1:10], numbers(d["end_time"][1:10]))
        recurrent = bart_machine_load(joinpath(WRAPPERS, "recurrent.bart"))
        @test occursin("event_times", message(() -> predict(recurrent, first)))
        x1 = copy(X.x1)
        x1[4] = NaN
        @test_throws ArgumentError bart_machine_hurdle((; X..., x1), yh; options...)
        @test_throws ArgumentError bart_machine_hurdle(X, yh; conf_level = 1.5, options...)
        @test_throws ArgumentError bart_machine_hurdle(X, yh; options..., num_trees = 0)
        @test_throws ArgumentError bart_machine_hurdle(X, yh; no_such_option = 1, options...)
        @test_throws ArgumentError bart_machine_survival(X, time, parse.(Int, d["cause"]); options...)
        @test_throws ArgumentError bart_machine_competing_risks(X, time, parse.(Int, d["event"]); options...)
        @test_throws ArgumentError bart_machine_hurdle(X, yh[1:10]; options...)
        @test_throws ArgumentError bart_machine_causal(X, numbers(d["y"]), numbers(d["y"]); options...)
        @test_throws ArgumentError bart_machine_hurdle(X, yh; added_weights = [1.0], options...)
        @test_throws ArgumentError bart_machine_causal(X, numbers(d["treatment"]), numbers(d["y"]); propensity = :maybe, options...)
        @test_throws ArgumentError predict(hurdle, (x1 = [0.5],))
        @test_throws ArgumentError bart_machine_hazard_ratio(survival, first, first; event = 2)
        @test_throws InterruptException bart_machine_hurdle(X, yh; progress = _ -> false, options...)
    end
    @testset "options reach the engine" begin
        options, _ = wrapper_settings()
        X = covariates(d, 1:80)
        yh = numbers(d["y_hurdle"])
        usual = bart_machine_hurdle(X, yh; options...)
        @test bytes(usual) != bytes(bart_machine_hurdle(X, yh; log_transform = false, options...))
        survival = bart_machine_survival(X, numbers(d["time"]), parse.(Int, d["event"]); cov_prior_vec = [1, 1, 2], added_weights = [3.0],
            interaction_constraints = [["x1", "time"], ["x2", "g"]], num_time_points = 5, options...)
        @test length(summary_values(survival).times) == 5
        causal = bart_machine_causal(X, numbers(d["treatment"]) .== 1, numbers(d["y"]); propensity = false, overlap_rule = :chisq, exclude_flagged = true,
            options...)
        @test length(roles(causal)) == 1
        scores = 0.3 .+ 0.4 .* X.x1
        given = bart_machine_causal(X, numbers(d["treatment"]), numbers(d["y"]); propensity = scores, options...)
        @test vec(fit_results(given).propensity) == scores && length(roles(given)) == 1
        @test size(predict(given, covariates(d, 1:5); new_propensity = scores[1:5]).cate_draws) == (5, 100)
        @test_throws ArgumentError predict(given, covariates(d, 1:5))
        calls = Ref(0)
        bart_machine_hurdle(X, yh; progress = _ -> (calls[] += 1; true), options...)
        @test calls[] > 0
        @test size(predict(usual, covariates(d, 1:5); conf_level = 0.9, seed = 3, keep_draws = true).predictive_draws) == (5, 100)
        @test keys(default_wrapper_options()) == (:conf_level, :added_weights, :binary, :propensity, :overlap_rule, :overlap_cut,
            :exclude_flagged, :event_level, :num_time_points, :log_transform, :family, :exposure, :prior_sd, :dispersion_prior, :sparse_covariates_only)
        # a library that is asked for more bytes than it has tells its own size
        buffer = zeros(UInt8, 1024)
        ccall(BartMachine.sym(:bart_wrapper_options_default), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
        @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.CWrapperOptions)
    end
end

@testset "a covariate with the name of a column that the model adds" begin
    d, histories = wrapper_data()
    few = (; num_trees = 5, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 2)
    time, event, treatment, y = numbers(d["time"]), parse.(Int, d["event"]), numbers(d["treatment"]), numbers(d["y"])
    first_rows = 1:5
    effects(model, X) = predict(model, X).cate_draws
    curves(model, X) = predict(model, X).survival_mean
    expected(model, X) = predict(model, X, histories[first_rows], numbers(d["end_time"])[first_rows]).expected_mean
    for (name, build, draws) in ((:treatment, (X; o...) -> bart_machine_causal(X, treatment, y; few..., o...), effects),
            (:time, (X; o...) -> bart_machine_survival(X, time, event; few..., o...), curves),
            (:time_since, (X; o...) -> bart_machine_recurrent(X, histories, numbers(d["end_time"]); few..., o...), expected),
            (:propensity, (X; o...) -> bart_machine_bcf(X, treatment, y; num_effect_trees = 3, few..., o...), (model, X) -> bcf_effects(model, X).cate_draws))
        named(rows, as = name) = NamedTuple{(as, :x2)}((numbers(d["x1"])[rows], numbers(d["x2"])[rows]))
        said = Regex("\"$name\" is called \"x_$name\"")
        model = @test_logs (:warn, said) build(named(:))
        new = draws(model, named(first_rows))
        @test new == draws(@test_logs(build(named(:, :x1))), named(first_rows, :x1))  # the name changes nothing but the name
        in_background = build(named(:); wait = false)
        @test bytes(@test_logs (:warn, said) bart_machine_wait(in_background)) == bytes(model)
        loaded = @test_logs bart_machine_load(bytes(model))
        @test draws(loaded, named(first_rows)) == new
    end
    X = (time = numbers(d["x1"]), x2 = numbers(d["x2"]))
    fit_groups(groups) = @test_logs (:warn, r"x_time") bytes(bart_machine_survival(X, time, event; few..., num_trees = 20, interaction_constraints = groups))
    @test fit_groups([["time"], ["x2", 3]]) == fit_groups([[1], [2, 3]]) != fit_groups([[3], [2, 1]])  # the name is the covariate, and 3 the time that the model adds
    @test occursin("no column 4", message(() -> bart_machine_survival(X, time, event; few..., interaction_constraints = [[4]])))
end
