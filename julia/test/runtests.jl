using BartMachine
using Test
using RecipesBase: RecipesBase

const REFERENCE = joinpath(@__DIR__, "..", "..", "bindings", "reference")

# The columns of a CSV file by name, as texts
function read_columns(name, file)
    lines = readlines(joinpath(REFERENCE, name, file))
    header = split(lines[1], ',')
    rows = [split(line, ','; keepempty = true) for line in lines[2:end]]
    return header, Dict(h => [String(row[j]) for row in rows] for (j, h) in enumerate(header))
end
numbers(texts) = [isempty(t) ? NaN : parse(Float64, t) for t in texts]

function reference_data(name)
    _, d = read_columns(name, "data.csv")
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), group = [isempty(g) ? missing : g for g in d["group"]])
    return X, name == "regression" ? numbers(d["y"]) : d["y"]
end

function reference_options(name)
    options = Dict{Symbol, Any}()
    for line in readlines(joinpath(REFERENCE, name, "options.txt"))
        key, value = split(line, '=')
        key == "classification" && continue
        options[Symbol(key)] = key in ("use_missing_data", "missing_indicators", "sparse") ? value == "1" :
                               key == "sample_k" ? (value == "-1" ? nothing : value == "1") : parse(Int, value)
    end
    return options
end

function fit_reference(name, num_threads)
    X, y = reference_data(name)
    return fit(BartModel, X, y; num_threads, reference_options(name)...)
end

function check_reference(name, model)
    X, _ = reference_data(name)
    header, expected = read_columns(name, "predictions.csv")
    found = Dict("mean" => predict(model, X))
    credible = credible_intervals(model, X)
    found["credible_lower"], found["credible_upper"] = credible[:, 1], credible[:, 2]
    if !is_classification(model)
        future = prediction_intervals(model, X)
        found["prediction_lower"], found["prediction_upper"] = future[:, 1], future[:, 2]
    end
    @test sort(collect(keys(found))) == sort(header)
    for h in header
        @test found[h] == numbers(expected[h])
    end
    @test posterior(model, X)[1, :] == numbers(read_columns(name, "posterior_row1.csv")[2]["draw"])
    header, expected = read_columns(name, "split_counts.csv")
    @test feature_names(model) == header
    counts = split_counts(model)
    for (j, h) in enumerate(header)
        @test counts[:, j] == parse.(Int, expected[h])
    end
    if is_classification(model)
        @test_throws ArgumentError sigsqs(model)
    else
        @test sigsqs(model) == numbers(read_columns(name, "sigsqs.csv")[2]["sigsq"])
    end
end

@testset "reference model: $name" for name in ("regression", "classification")
    file = joinpath(REFERENCE, name, "model.bart")
    for num_threads in (1, 4)
        model = fit_reference(name, num_threads)
        check_reference(name, model)
        @test bytes(model) == read(file)
    end
    loaded = read(file, BartModel)
    check_reference(name, loaded)
    @test bytes(loaded) == read(file)
    @test training_columns(loaded) == ["x1" => String[], "x2" => String[], "group" => ["blue", "green", "red"]]
    name == "classification" && @test class_names(fit_reference(name, 1)) == ("0", "1")
end

# R's print() of the reference fit (1 thread) and of the file, with the build time masked
@testset "reference summary: $name" for name in ("regression", "classification")
    mask(text) = replace(text, r"built in [0-9.]+ (secs|mins)" => "built in TIME")
    expected(file) = mask(read(joinpath(REFERENCE, name, file), String))
    model = fit_reference(name, 1)
    @test mask(summary_text(model)) == expected("summary_fit.txt")
    @test num_rows(model) == 60
    @test mask(sprint(show, MIME("text/plain"), model)) == rstrip(expected("summary_fit.txt"), '\n')
    @test startswith(sprint(show, model), "BartModel for ")
    if name == "classification"
        @test mask(summary_text(model; classes = ("0", "1"), prob_rule = 0.7)) == expected("summary_fit_prob_rule_0.7.txt")
    end
    loaded = read(joinpath(REFERENCE, name, "model.bart"), BartModel)
    @test num_rows(loaded) == 0
    @test mask(summary_text(loaded)) == expected("summary_loaded.txt")
end

# R's bartMachineArr(fit, R = 3), averaged as R's predict() of it does
@testset "reference array: $name" for name in ("regression", "classification")
    X, y = reference_data(name)
    expected = numbers(read_columns(name, "array_predictions.csv")[2]["mean"])
    for num_threads in (1, 4)
        arr = fit_array(X, y, 3; num_threads, reference_options(name)...)
        @test length(arr) == 3 && bytes(arr[1]) == read(joinpath(REFERENCE, name, "model.bart"))
        @test average_prediction(arr, X) == expected
        @test bytes.(replicates(X, y, 2; num_threads, reference_options(name)...)) == bytes.(arr[2:3])
    end
    @test_throws ArgumentError replicates(X, y, 0; reference_options(name)...)
end

const N = 120
# a simple generator: only the engine's random numbers matter here
function test_data()
    state = UInt64(1)
    uniform() = (state = state * 6364136223846793005 + 1442695040888963407; (state >> 11) / 2.0^53)
    x1, x2 = [uniform() for _ in 1:N], [uniform() for _ in 1:N]
    group = [["a", "b", "c"][1 + floor(Int, 3 * uniform())] for _ in 1:N]
    y = [5 * x1[i] + 3 * (group[i] == "b") + 0.2 * (uniform() - 0.5) for i in 1:N]
    return (; x1, x2, group), y
end
const X, Y = test_data()
const LABELS = [y > 4 ? "high" : "low" for y in Y]
const SMALL = (num_trees = 10, num_burn_in = 50, num_samples = 60, num_chains = 2, seed = 3, num_threads = 1)
message(f) = try
    f()
    "no error"
catch e
    e isa ArgumentError ? e.msg : rethrow()
end

@testset "the options are those of the library" begin
    o = default_options()
    @test (o.num_trees, o.k, o.alpha, o.seed, o.sig_sq_est, o.s_sq_y) == (50, 2.0, 0.95, nothing, nothing, :ols)
    @test count(==('.'), engine_version()) >= 2
    # a library that is asked for more bytes than it has tells its own size
    buffer = zeros(UInt8, 1024)
    ccall(BartMachine.sym(:bart_options_default), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
    @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.COptions)
    @test fieldoffset(BartMachine.COptions, fieldcount(BartMachine.COptions)) + sizeof(Ptr{Cvoid}) == sizeof(BartMachine.COptions)
end

@testset "a model and what is in it" begin
    model = fit(BartModel, X, Y; SMALL...)
    @test (num_trees(model), num_samples(model), num_features(model), is_classification(model)) == (10, 60, 5, false)
    @test feature_names(model) == ["x1", "x2", "group_a", "group_b", "group_c"]
    @test occursin("regression: 10 trees", sprint(show, model))
    mean = predict(model, X)
    @test sqrt(sum(abs2, mean .- Y) / N) < 0.5
    draws = posterior(model, X)
    @test size(draws) == (N, 60) && isapprox(vec(sum(draws; dims = 2)) ./ 60, mean; atol = 1e-9)
    credible = credible_intervals(model, X; conf_level = 0.9)
    @test all(credible[:, 1] .<= mean .<= credible[:, 2])
    exact, simulated = prediction_intervals(model, X; conf_level = 0.9), prediction_intervals(model, X; conf_level = 0.9, num_draws_per_row = 5000)
    @test exact != simulated && maximum(abs, exact .- simulated) < 0.3
    @test occursin("conf_level", message(() -> credible_intervals(model, X; conf_level = 1.5)))
    shares = inclusion_proportions(model)
    @test first.(shares) == feature_names(model) && sum(last.(shares)) ≈ 1 && shares[1][2] > shares[2][2]
    pairs = interaction_counts(model)
    @test size(pairs) == (5, 5) && pairs[2, 1] == 0 && sum(pairs) > 0
    c = convergence(model)
    @test c.rhat > 0.9 && c.ess_bulk > 0 && c.ess_tail > 0
    dependence = partial_dependence(model, X, "x1", [0.1, 0.9])
    @test size(dependence) == (2, 60) && 3 < sum(dependence[2, :] .- dependence[1, :]) / 60 < 5
    @test partial_dependence(model, X, :x1, [0.1, 0.9]) == dependence
    @test occursin("x3", message(() -> partial_dependence(model, X, "x3", [0.1])))
    @test occursin("values", message(() -> partial_dependence(model, X, "x1", Float64[])))
end

@testset "every option reaches the engine" begin
    usual = bytes(fit(BartModel, X, Y; SMALL...))
    @test bytes(fit(BartModel, X, Y; SMALL...)) == usual
    groups = [["x1"], [:x2, "group"]]
    for change in (
            (; num_trees = 11), (; num_burn_in = 51), (; num_samples = 62), (; alpha = 0.5), (; beta = 1), (; k = 3), (; q = 0.99), (; nu = 10),
            (; mh_prob_steps = [0.2, 0.2, 0.6]), (; num_chains = 3), (; thin = 2), (; num_cuts = 10), (; dispersed_starts = true),
            (; change_any_node = true), (; sample_k = true), (; sparse = !default_options().sparse), (; num_warm_start = 3), (; factor_orders = 4), (; s_sq_y = :variance),
            (; sig_sq_est = 2), (; seed = 4), (; use_missing_data = true), (; cov_prior_vec = [5, 1, 1]), (; interaction_constraints = groups),
        )
        @test bytes(fit(BartModel, X, Y; SMALL..., change...)) != usual
    end
    @test Set(keys(default_options())) == Set([keys(SMALL)..., :alpha, :beta, :k, :q, :nu, :mh_prob_steps, :thin, :num_cuts, :dispersed_starts, :change_any_node,
        :sample_k, :sparse, :num_warm_start, :factor_orders, :s_sq_y, :sig_sq_est, :use_missing_data, :missing_indicators, :cov_prior_vec, :interaction_constraints,
        :keep_leaf_y_avg])
    # keep_leaf_y_avg changes no draw, and the file never holds the averages
    @test default_options().keep_leaf_y_avg === false && bytes(fit(BartModel, X, Y; SMALL..., keep_leaf_y_avg = true)) == usual
    pairs = interaction_counts(fit(BartModel, X, Y; SMALL..., interaction_constraints = groups))
    @test all(==(0), pairs[1, 2:end])
    holes = (; x1 = [missing; X.x1[2:end]])
    @test feature_names(fit(BartModel, holes, Y; SMALL..., use_missing_data = true)) == ["x1"]
    @test feature_names(fit(BartModel, holes, Y; SMALL..., use_missing_data = true, missing_indicators = true)) == ["x1", "M_x1"]
end

@testset "classes" begin
    model = fit(BartModel, X, LABELS; SMALL...)
    @test is_classification(model) && class_names(model) == ("high", "low")
    p = predict(model, X)
    @test all(0 .<= p .<= 1)
    @test count(predict_classes(model, X) .== LABELS) > 100
    high = fit(BartModel, X, LABELS; target = "high", SMALL...)
    @test class_names(high) == ("low", "high") && count((p .> 0.5) .!= (predict(high, X) .> 0.5)) > 100
    # other kinds of labels: Bool, symbols
    flags = fit(BartModel, X, LABELS .== "low"; SMALL...)
    @test class_names(flags) == (false, true) && predict(flags, X) == p
    @test predict_classes(fit(BartModel, X, Symbol.(LABELS); SMALL...), X) == Symbol.(predict_classes(model, X))
    @test occursin("sigma", message(() -> sigsqs(model)))
    @test occursin("classification", message(() -> prediction_intervals(model, X)))
    @test convergence(model).rhat > 0.9
    loaded = BartModel(bytes(model))
    @test class_names(loaded) === nothing
    @test occursin("set_classes!", message(() -> predict_classes(loaded, X)))
    @test predict_classes(set_classes!(loaded, "high", "low"), X) == predict_classes(model, X)
    @test fit(BartModel, X, X.group; SMALL...) isa BartMulticlassModel  # three classes: a multiclass model, as in R
    @test occursin("has 3", message(() -> fit(BartModel, X, X.group; target = "a", SMALL...)))
    @test occursin("\"z\"", message(() -> fit(BartModel, X, LABELS; target = "z", SMALL...)))
    @test occursin("target", message(() -> fit(BartModel, X, Y; target = "z", SMALL...)))
    regression = fit(BartModel, X, Y; SMALL...)
    @test occursin("no classes", message(() -> predict_classes(regression, X)))
    @test occursin("no classes", message(() -> set_classes!(regression, 1, 2)))
end

@testset "files and bytes" begin
    model = fit(BartModel, X, Y; SMALL...)
    mktempdir() do dir
        path = joinpath(dir, "a model with a é.bart")
        write(path, model)
        @test read(path) == bytes(model)
        loaded = read(path, BartModel)
        @test posterior(loaded, X) == posterior(model, X)
        write(path, model)
        @test open(io -> read(io, BartModel), path) |> num_trees == 10
        @test_throws SystemError read(path * "x", BartModel)
    end
    data = bytes(model)
    @test occursin("cut short", message(() -> BartModel(data[1:(end - 1)])))
    @test occursin("not a file", message(() -> BartModel(Vector{UInt8}("something else"))))
    @test occursin("not a file", message(() -> BartModel(UInt8[])))
end

@testset "new data" begin
    model = fit(BartModel, X, Y; SMALL...)
    mean = predict(model, X)
    @test predict(model, (group = X.group, z = Y, x2 = X.x2, x1 = X.x1)) == mean
    @test predict(model, [(x1 = X.x1[i], x2 = X.x2[i], group = X.group[i]) for i in 1:N]) == mean  # a table of rows
    @test predict(model, (x1 = Float32.(X.x1[1:3]), x2 = [1, 2, 3], group = [:a, :b, :c])) isa Vector{Float64}
    @test occursin("no column", message(() -> predict(model, (; x1 = X.x1))))
    @test occursin("factor", message(() -> predict(model, (x1 = X.x1, x2 = X.x2, group = X.x2))))
    @test occursin("use_missing_data", message(() -> predict(model, (x1 = [missing], x2 = [0.5], group = ["a"]))))
    @test occursin("use_missing_data", message(() -> predict(model, (x1 = [NaN], x2 = [0.5], group = ["a"]))))
    @test occursin("table", message(() -> predict(model, 3)))
    @test occursin("no columns", message(() -> predict(model, (;))))
    # matrices: the columns are x1, x2, ...
    matrix = [X.x1 X.x2]
    of_matrix = fit(BartModel, matrix, Y; SMALL...)
    @test feature_names(of_matrix) == ["x1", "x2"] && predict(of_matrix, matrix) == predict(of_matrix, (x1 = X.x1, x2 = X.x2))
    @test predict(of_matrix, view(matrix, 1:5, :)) == predict(of_matrix, matrix)[1:5]
end

@testset "missing and unseen levels" begin
    group = [i % 7 == 1 ? missing : X.group[i] for i in 1:N]
    data = (x1 = X.x1, group = group)
    @test occursin("use_missing_data", message(() -> fit(BartModel, data, Y; SMALL...)))
    x1 = [0.1, 0.3, 0.5, 0.7]
    for missing_indicators in (false, true)
        model = fit(BartModel, data, Y; SMALL..., use_missing_data = true, missing_indicators)
        at(group) = posterior(model, (; x1, group))
        absent = at(fill(missing, 4))
        # a missing level predicts the same whatever levels the new data list
        with_levels(levels) = posterior(model, BartMachine.Data(4, [BartMachine.Data((; x1)).columns[1],
            BartMachine.Column("group", Float64[], fill(Int32(-1), 4), levels, true)]))
        @test with_levels(String[]) == absent
        @test with_levels(["a", "b", "c"]) == absent
        @test with_levels(["c"]) == absent
        @test with_levels(["z", "b"]) == absent
        @test at(["a", missing, "c", missing])[[2, 4], :] == absent[[2, 4], :]
        @test at(["z", missing, "b", missing])[[2, 4], :] == absent[[2, 4], :]
        # an unseen level is not a missing value, and all unseen levels are alike
        unseen = at(fill("z", 4))
        @test unseen != absent && at(["v", "w", "v", "w"]) == unseen && at(fill("b", 4)) != unseen
        # a column of numbers in which everything is missing
        @test size(posterior(model, (x1 = fill(missing, 4), group = fill("a", 4)))) == (4, 60)
    end
end

@testset "many models" begin
    folds = [(i - 1) % 4 + 1 for i in 1:N]
    cv = cross_validate(X, Y; grid = (k = [2, 5], num_trees = [5, 10]), folds, SMALL...)
    @test size(cv.predictions) == (N, 4)
    @test cv.points == [(k = 2, num_trees = 5), (k = 2, num_trees = 10), (k = 5, num_trees = 5), (k = 5, num_trees = 10)]
    @test cv.predictions[:, 2] == cross_validate(X, Y; folds, SMALL...).predictions[:, 1]
    @test cv.predictions[:, 3] == cross_validate(X, Y; folds, SMALL..., k = 5, num_trees = 5).predictions[:, 1]
    # a grid of its points: the same predictions as those points of a product
    listed = cross_validate(X, Y; grid = [(k = 5, num_trees = 10), (k = 2, num_trees = 10)], folds, SMALL...)
    @test listed.predictions == cv.predictions[:, [4, 2]]
    @test occursin("same settings", message(() -> cross_validate(X, Y; grid = [(k = 5,), (num_trees = 10,)], SMALL...)))
    others = cross_validate(X, Y; grid = (q = [0.9, 0.99], nu = [3.0], alpha = [0.95]), folds = 3, SMALL...)
    @test size(others.predictions) == (N, 2) && others.predictions[:, 1] != others.predictions[:, 2]
    @test all(0 .<= cross_validate(X, LABELS; folds = 3, SMALL...).predictions .<= 1)
    @test occursin("num_folds", message(() -> cross_validate(X, Y; folds = 1, SMALL...)))
    @test occursin("fold", message(() -> cross_validate(X, Y; folds = [1, 2], SMALL...)))
    @test_throws ArgumentError cross_validate(X, Y; folds = folds .- 1, SMALL...)  # fold labels are from 1, as Julia indexes
    @test occursin("grid", message(() -> cross_validate(X, Y; grid = (beta = [1],), SMALL...)))

    test = permutation_test(X, Y; columns = ["x1"], num_permutations = 19, SMALL...)
    @test test.p_value ≈ 0.05 && test.fit > 0.9 && length(test.permuted_fits) == 19
    all_columns = permutation_test(X, LABELS; num_permutations = 19, SMALL...)
    @test all_columns.p_value ≈ 0.05 && all_columns.fit < 0.2
    @test permutation_test(X, Y; columns = :x1, num_permutations = 19, SMALL...) == test
    @test occursin("x9", message(() -> permutation_test(X, Y; columns = ["x9"], SMALL...)))
    @test occursin("permutation", message(() -> permutation_test(X, Y; num_permutations = 0, SMALL...)))

    selected = select_variables(X, Y; num_replicates = 2, num_permutations = 19, selection_num_trees = 10, SMALL...)
    @test selected.features == ["x1", "x2", "group_a", "group_b", "group_c"] && sum(selected.inclusion) ≈ 1
    @test "x1" in selected.local_names && !("x2" in selected.global_max)
    orders = select_variables(X, Y; num_replicates = 2, num_permutations = 19, selection_num_trees = 10, SMALL..., factor_orders = 3)
    @test orders.features == feature_names(fit(BartModel, X, Y; SMALL..., factor_orders = 3))
end

@testset "wrong arguments" begin
    for (part, change) in ("num_trees" => (; num_trees = 0), "alpha" => (; alpha = 2), "num_samples" => (; num_samples = -1),
            "cov_prior_vec" => (; cov_prior_vec = [1.0]), "x7" => (; interaction_constraints = [["x7"]]), "groups" => (; interaction_constraints = ["x1"]),
            "32 bits" => (; num_burn_in = 2^40), "32 bits" => (; num_trees = 1.5), "s_sq_y" => (; s_sq_y = :mse), "no option trees" => (; trees = 3),
            "three" => (; mh_prob_steps = [1, 2]))
        @test occursin(part, message(() -> fit(BartModel, X, Y; SMALL..., change...)))
    end
    @test occursin("119 rows", message(() -> fit(BartModel, X, Y[2:end]; SMALL...)))
    @test occursin("missing", message(() -> fit(BartModel, X, [missing; Y[2:end]]; SMALL...)))
    @test occursin("missing", message(() -> fit(BartModel, X, [NaN; Y[2:end]]; SMALL...)))
    @test occursin("lengths", message(() -> fit(BartModel, (a = [1, 2], b = [1]), [1.0, 2.0]; SMALL...)))
    @test occursin("rows", message(() -> fit(BartModel, (; a = Float64[]), Float64[]; SMALL...)))
end

@testset "progress" begin
    model = fit(BartModel, X, Y; SMALL...)
    shares = Float64[]
    # the function may print, wait and use the engine
    with = fit(BartModel, X, Y; SMALL..., progress = share -> (push!(shares, share); yield(); predict(model, X); print(devnull, share)))
    @test !isempty(shares) && all(0 .<= shares .<= 1) && bytes(with) == bytes(model)
    stopped = share -> false
    @test_throws InterruptException fit(BartModel, X, Y; SMALL..., progress = stopped)
    @test_throws InterruptException cross_validate(X, Y; folds = 3, SMALL..., progress = stopped)
    @test_throws InterruptException permutation_test(X, Y; num_permutations = 5, SMALL..., progress = stopped)
    @test_throws InterruptException select_variables(X, Y; SMALL..., progress = stopped)
    @test_throws DomainError fit(BartModel, X, Y; SMALL..., progress = share -> sqrt(-share - 1))
    @test fit(BartModel, X, Y; SMALL...) isa BartModel
    @test current_task().sticky == false || Threads.threadid() == 1
end

@testset "stopping" begin
    model = fit(BartModel, X, Y; SMALL...)
    flag = StopFlag()
    task = @async begin
        sleep(0.2)
        request!(flag)
    end
    # the engine's check lets other tasks of this thread run only through a progress function, so the flag is raised from one here
    seconds = @elapsed @test_throws InterruptException fit(BartModel, X, Y; SMALL..., num_samples = 1_000_000, stop = flag, progress = _ -> yield())
    @test seconds < 5
    wait(task)
    @test_throws InterruptException predict(model, X; stop = flag)
    @test predict(model, X) isa Vector
    reset!(flag)
    @test predict(model, X; stop = flag) isa Vector
    if Threads.nthreads() > 1
        reset!(flag)
        fitting = Threads.@spawn try
            fit(BartModel, X, Y; SMALL..., num_samples = 1_000_000, stop = flag)
        catch e
            e
        end
        sleep(0.3)
        request!(flag)
        @test fetch(fitting) isa InterruptException
    end
end

@testset "tasks share a model" begin
    model = fit(BartModel, X, Y; SMALL...)
    expected = predict(model, X)
    tasks = map(1:4) do t
        Threads.@spawn begin
            ok = true
            for _ in 1:20
                ok &= predict(model, X) == expected
                # each call reads the error of its own thread
                ok &= occursin(t % 2 == 0 ? "num_trees" : "alpha", message(() -> fit(BartModel, X, Y; SMALL..., (t % 2 == 0 ? (; num_trees = 0) : (; alpha = 2))...)))
                # Not on Windows: there Julia itself (1.13.5) crashes with a segmentation fault when tasks on several threads throw and catch
                # exceptions while another thread collects garbage, without any call into the engine (julia/dev/threads_check.jl, part
                # julia_errors_gc, crashed with the engines of MSVC and of MinGW's GCC alike, while engine_status_gc, the engine's error
                # path with collections, passed; the job julia-threads of languages.yml runs it). Shared models are still tested here.
                Sys.iswindows() || GC.gc(false)
            end
            ok
        end
    end
    @test all(fetch, tasks)
end

@testset "closed models" begin
    model = fit(BartModel, X, LABELS; SMALL...)
    @test isopen(model)
    close(model)
    close(model)
    @test !isopen(model) && sprint(show, model) == "BartModel (closed)"
    for use in (() -> predict(model, X), () -> predict_classes(model, X), () -> posterior(model, X), () -> credible_intervals(model, X),
            () -> prediction_intervals(model, X), () -> partial_dependence(model, X, "x1", [1.0]), () -> sigsqs(model), () -> split_counts(model),
            () -> inclusion_proportions(model), () -> interaction_counts(model), () -> convergence(model), () -> bytes(model), () -> num_trees(model),
            () -> feature_names(model), () -> training_columns(model), () -> is_classification(model), () -> write(tempname(), model))
        @test occursin("closed", message(use))
    end
    # models that nobody closes are freed by the garbage collector
    for _ in 1:50
        fit(BartModel, X, Y; SMALL..., num_trees = 2, num_burn_in = 1, num_samples = 2)
    end
    GC.gc()
    @test predict(fit(BartModel, X, Y; SMALL...), X) isa Vector
end

@testset "plots" begin
    data = (x1 = X.x1, x2 = X.x2)
    options = (; SMALL..., num_burn_in = 40)
    model = fit(BartModel, data, Y; options...)
    figures = Pair{String, Figure}[]
    add(name, figure) = push!(figures, name => figure)

    fitted = predict(model, data)
    residuals = Y .- fitted
    add("qq", plot_residuals_qq(residuals))
    add("residuals", plot_residuals(fitted, residuals))
    add("residuals by response", plot_residuals(Y, residuals; against = :response))
    test = shapiro_wilk(residuals)
    @test 0.5 < test.w <= 1 && 0 <= test.p_value <= 1
    @test_throws ArgumentError shapiro_wilk([1.0, 2.0])
    @test_throws ArgumentError plot_residuals(fitted, residuals[2:end])

    add("sigsqs", plot_sigsqs(model))
    add("acceptance", plot_acceptance(model))
    add("nodes", plot_tree_num_nodes(model))
    add("depths", plot_tree_depths(model))
    add("histogram", plot_sigsq_histogram(model))
    add("histogram of sigma", plot_sigsq_histogram(model; sigma = true, conf_level = 0.9))
    # the record of the sampler: 40 + 60 / 2 iterations of 2 chains
    @test (num_iterations(model), num_chains(model), num_burn_in(model)) == (70, 2, 40)
    record, kept = sigsq_record(model), sigsqs(model)
    # draw j of a chain is kept in iteration num_burn_in + j - 1 (without thinning), which is row num_burn_in + j: the last iteration is never kept
    @test size(record) == (71, 2) && kept == vcat(record[41:70, 1], record[41:70, 2])
    @test all(0 .<= acceptance_record(model) .<= 1)
    shapes = tree_shapes(model)
    @test size(shapes.depths) == (60, 10) && all(isodd, shapes.num_nodes) && all(shapes.num_nodes .>= 2 .* shapes.depths .+ 1)
    loaded = BartModel(bytes(model))
    @test num_iterations(loaded) == 0
    @test_throws ArgumentError plot_sigsqs(loaded)
    add("depths of a model from a file", plot_tree_depths(loaded))

    add("y", plot_y_vs_yhat(Y, fitted))
    add("y with credible intervals", plot_y_vs_yhat(Y, fitted; intervals = credible_intervals(model, data; conf_level = 0.9), conf_level = 0.9))
    add("y with prediction intervals", plot_y_vs_yhat(Y, fitted; intervals = prediction_intervals(model, data), kind = :prediction, in_sample = false))

    inclusion = replicate_inclusion(data, Y; num_replicates = 3, options...)
    @test inclusion.features == ["x1", "x2"] && size(inclusion.shares) == (3, 2) && sum(inclusion.shares[2, :]) ≈ 1 && inclusion.mean[1] > inclusion.mean[2]
    @test replicate_inclusion(data, Y; num_replicates = 3, count_trees = true, options...).shares != inclusion.shares
    add("importance", plot_var_importance(inclusion))
    pairs = replicate_interactions(data, Y; num_replicates = 3, options...)
    @test pairs.mean[1, 2] >= 0 && isnan(pairs.mean[2, 1])
    add("interactions", plot_interactions(pairs))

    values = [0.1, 0.5, 0.9]
    add("partial dependence", plot_partial_dependence(values, partial_dependence(model, data, "x1", values), "x1"))

    rmse = rmse_by_num_trees(data, Y; tree_counts = [2, 10], num_replicates = 3, options...)
    held_out = rmse_by_num_trees(data, Y; tree_counts = [2, 10], num_replicates = 3, holdout_share = 0.25, options...)
    @test size(rmse.rmse) == (3, 2) && rmse.in_sample && !held_out.in_sample && all(rmse.rmse .> 0) && rmse.rmse != held_out.rmse
    add("rmse", plot_rmse_by_num_trees(rmse))
    add("rmse of rows held out", plot_rmse_by_num_trees(held_out))
    @test_throws ArgumentError rmse_by_num_trees(data, Y; tree_counts = Int[], options...)

    add("test", plot_permutation_test(permutation_test(data, Y; columns = ["x1"], num_permutations = 19, options...); num_rows = N))
    selected = select_variables(data, Y; num_replicates = 2, num_permutations = 19, selection_num_trees = 10, options...)
    @test selected.features[selected.inclusion .> selected.local_cutoffs] == selected.local_names
    @test selected.features[selected.inclusion .> selected.global_max_cutoff] == selected.global_max
    @test selected.features[selected.inclusion .> selected.global_se_cutoffs] == selected.global_se
    add("selection", plot_variable_selection(selected))

    @test length(figures) == 20
    for (name, figure) in figures
        @testset "$name" begin
            d = description(figure)
            @test !isempty(d["panels"]) && all(panel -> !isempty(panel["layers"]) && panel["title"] isa String, d["panels"])
            picture = pixels(figure; width = 400, height = 300)
            @test size(picture) == (300, 400, 4) && all(==(0xff), picture[:, :, 4]) && length(unique(picture[:, :, 1])) > 1
            @test pixels(figure; width = 400, height = 300, scale = 2) != picture
            file = png_bytes(figure; width = 400, height = 300)
            @test file[1:8] == UInt8[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]
            @test sprint(show, MIME("image/png"), figure) |> ncodeunits > 1000
            @test startswith(sprint(show, figure), "Figure \"")
            @test_throws ArgumentError pixels(figure; width = 0)
            # what Plots.jl would draw: a series per layer, in the panel of each
            series = RecipesBase.apply_recipe(Dict{Symbol, Any}(), figure)
            @test length(series) == sum(panel -> length(panel["layers"]), d["panels"])
            @test all(s -> haskey(s.plotattributes, :seriestype) && s.plotattributes[:subplot] in 1:length(d["panels"]), series)
            @test all(s -> all(a -> a isa AbstractVector, s.args), series)
        end
    end
    @test length(description(last(figures)[2])["panels"]) == 2
    # the reader of the descriptions
    @test BartMachine.parse_json("{\"a\": [1, -2.5e3, null, true, false, \"x\\n\\u00e9\\\"\"], \"b\": {}, \"c\": []}") ==
        Dict("a" => Any[1.0, -2500.0, nothing, true, false, "x\né\""], "b" => Dict{String, Any}(), "c" => Any[])
end

# Ctrl+C (the last test set): a separate process, to which this one sends the signal while the engine runs
include("wrappers.jl")
include("multiclass.jl")
include("reduce.jl")
include("nodes.jl")

@testset "Ctrl+C" begin
    script = """
        using BartMachine
        Base.exit_on_sigint(false)
        x = collect(range(0, 1; length = 200))
        running = Ref(false)
        try
            fit(BartModel, (; x), x; num_samples = 1_000_000, num_threads = 1, progress = _ -> running[] || (running[] = true; println("running"); flush(stdout)))
            println("not interrupted")
        catch e
            println(e isa InterruptException ? "interrupted" : e)
        end
        # the engine works afterwards
        println(length(predict(fit(BartModel, (; x), x; num_trees = 2, num_samples = 10, num_burn_in = 5, num_threads = 1), (; x))))
        """
    # The signal comes from outside: a task of the process itself that sends it may be the one that gets the exception, while it ends, which is
    # fatal to Julia (seen on macOS).
    # Not on Windows: there is no SIGINT to send there (Ctrl+C is a console event, not a signal), so the fit would run to its end. Stopping a
    # long call there is tested by the test set "stopping" (a StopFlag); Ruby's and PHP's tests also skip this on Windows.
    if Sys.iswindows()
        @test_skip false
    else
        process = open(`$(Base.julia_cmd()) --startup-file=no --project=$(Base.active_project()) -e $script`)
        @test readline(process) == "running"
        sleep(0.5)  # past the printing, so that the signal finds the engine at work
        kill(process, Base.SIGINT)
        @test readlines(process) == ["interrupted", "200"]
        @test success(process)
    end
end
