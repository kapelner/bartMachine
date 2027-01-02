# The checks of the assumptions about the noise, the numbers of R's summary(), tidy(), glance() and augment(), and the messages of the extended models, against what R
# gives (bindings/reference/checks: make_checks_reference.R), with == but for R's own shapiro.test() and t.test() (1e-9)

const CHECKS = Dict(kind => Dict(reference_lines("checks", "$kind.txt")) for kind in ("regression", "classification", "multiclass", "extended", "causal"))
const CHECK_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(REFERENCE, "checks", "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
const ALL_TESTS = ["breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates", "shapiro_wilk",
    "t_test_mean_zero"]
near(a, b) = length(a) == length(b) && all(isapprox.(a, b; rtol = 1e-9))

function same_check(name, r)
    want = CHECKS["regression"]
    @test [findfirst(==(t), ALL_TESTS) - 1 for t in r.table.test] == want["$name.test"]
    for column in (:statistic, :df, :p_value, :n)
        @test haskey(r.table, column) == haskey(want, "$name.$column")
        haskey(r.table, column) && @test (name == "normality" ? near : same_values)(r.table[column], want["$name.$column"])
    end
    @test same_values(r.residuals, want["$name.residuals"])
end

# Every number of the reference is there, and nothing else but what is no number of R's list
function same_list(kind, name, r)
    want = Dict(replace(k[(length(name) + 2):end], "." => "_") => v for (k, v) in CHECKS[kind] if startswith(k, name * "."))  # r.squared is r_squared
    @test !isempty(want) && issubset(setdiff(String.(keys(r)), keys(want)), ["version", "pred_type", "rhat_of", "time_to_build", "num_cores", "multiclass_method", "classes"])
    for (key, values) in want
        found = r[Symbol(key)]
        @test (key in ("normality_p_val", "zero_mean_p_val") ? near : same_values)(found isa Number ? [found] : found, values)
    end
end

@testset "checks of the noise" begin
    X, y = reference_data("regression")
    want = CHECKS["regression"]
    model = fit_reference("regression", 2)
    small = (num_permutations = 19, num_trees = 5, seed = 3)
    r = check_assumption_homoskedasticity(model, X; small...)
    same_check("homoskedasticity", r)
    @test y .- r.fitted ≈ r.residuals
    same_check("homoskedasticity_folds", check_assumption_homoskedasticity(model, X; residuals = :out_of_fold, k_folds = 4, small...))
    @test check_assumption_homoskedasticity(model, X; tests = :white, small...).table.p_value == want["homoskedasticity.p_value"][2:2]
    structures = (order = want["order"], groups = X.group, coordinates = [X.x1 X.x2])
    small = (num_permutations = 99, bart_permutations = 19, num_trees = 5, seed = 4)
    r = check_assumption_independence(model; structures..., small...)
    same_check("independence", r)
    @test r.table.structure == ["order", "order", "order", "groups", "groups", "coordinates", "coordinates"]
    same_check("independence_some", check_assumption_independence(model; structures..., tests = [:morans_i, :ljung_box], max_lag = 3, k_neighbors = 4, small...))
    same_check("normality", check_assumption_error_normality(model))

    # the plots of R's functions
    variance(; o...) = check_assumption_homoskedasticity(model, X; tests = :white, seed = 1, o...)
    for (label, call) in ((nothing, (; o...) -> check_assumption_error_normality(model; o...)), ("Fitted Values", variance),
            ("Actual Values", (; o...) -> variance(; hetero_plot = :ys, o...)))
        drawn, without = call(), call(; plot = false)
        panel = only(description(drawn.figure)["panels"])
        @test occursin("Assessment of Heteroskedasticity", panel["title"]) == (label !== nothing) && (label === nothing || panel["x_label"] == label)
        @test without.figure === nothing && isequal(without.table, drawn.table) && without.residuals == drawn.residuals
    end
    # as in R, they are of the residuals that were tested
    points(r) = argmax(layer -> length(layer["y"]), filter(layer -> haskey(layer, "y"), description(r.figure)["panels"][1]["layers"]))
    inside, folds = variance(), variance(; residuals = :out_of_fold, k_folds = 3)
    against_y = variance(; residuals = :out_of_fold, k_folds = 3, hetero_plot = :ys)
    @test points(inside)["y"] == inside.residuals && points(inside)["x"] == inside.fitted
    @test points(folds)["y"] == folds.residuals != inside.residuals && points(folds)["x"] == folds.fitted
    @test points(against_y)["y"] == folds.residuals && near(points(against_y)["x"], y)
    @test !haskey(check_assumption_independence(model; order = y, tests = :ljung_box), :figure)
    @test occursin("hetero_plot", message(() -> variance(; hetero_plot = :x)))
    @test !any(isdefined.(Ref(BartMachine), (:check_homoskedasticity, :check_independence, :check_error_normality)))

    @test occursin("tests", message(() -> check_assumption_homoskedasticity(model, X; tests = :nothing_like_this)))
    @test occursin("k_folds", message(() -> check_assumption_homoskedasticity(model, X; residuals = :out_of_fold, k_folds = 1)))
    @test occursin("structure", message(() -> check_assumption_independence(model)))
    @test occursin("order", message(() -> check_assumption_independence(model; order = [1, 2])))
    @test occursin("missing", message(() -> check_assumption_independence(model; groups = [missing; X.group[2:end]])))
    @test_throws InterruptException check_assumption_homoskedasticity(model, X; progress = _ -> false)
    loaded = BartModel(bytes(model))
    @test occursin("loaded model", message(() -> check_assumption_homoskedasticity(loaded, X)))
    @test occursin("loaded model", message(() -> check_assumption_error_normality(loaded)))

    gaps = reference_data("classification")[1]
    missing_model = bart_machine(gaps, want["y_missing"]; num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 12,
        use_missing_data = true, missing_indicators = true, num_threads = 2)
    same_check("homoskedasticity_missing", check_assumption_homoskedasticity(missing_model, gaps; num_permutations = 19, num_trees = 5, seed = 3))
end

@testset "summary, tidy and glance: $name" for name in ("regression", "classification")
    model = fit_reference(name, 2)
    r, loaded = summary_values(model), BartModel(bytes(model))
    same_list(name, "summary", r)
    same_list(name, "summary_loaded", summary_values(loaded))
    @test r.pred_type === Symbol(name) && r.version == engine_version() && r.time_to_build >= 0 && isnan(summary_values(loaded).time_to_build)
    for (what, type) in (("tidy", :splits), ("tidy_trees", :trees))
        t = tidy(model; type)
        @test [findfirst(==(f), feature_names(model)) - 1 for f in t.term] == CHECKS[name]["$what.term"]
        @test t.inclusion_proportion == CHECKS[name]["$what.inclusion_proportion"] && t.count == CHECKS[name]["$what.count"]
    end
    same_list(name, "glance", glance(model))
    @test isnan(glance(loaded).nobs)
    @test_throws ArgumentError tidy(model; type = :nodes)
    name == "classification" && @test occursin("regression", message(() -> check_assumption_error_normality(model)))
end

@testset "summary and messages of the extended models: $name" for name in ("mixed", "mixed_class", "censored", "ordinal", "heteroskedastic")
    said, model = printed(() -> fit_extended_reference(name; verbose = true))
    @test rstrip(said, '\n') == rstrip(CHECK_TEXTS[name], '\n')
    @test printed(() -> fit_extended_reference(name))[1] == ""  # nothing without verbose
    same_list("extended", "summary_$name", summary_values(model))
    if name in ("mixed", "censored", "heteroskedastic")  # as in R, of the residuals of the whole model
        r, want = check_assumption_error_normality(model), CHECKS["extended"]
        @test all(near(r.table[c], want["normality_$name.$c"]) for c in (:statistic, :p_value, :n))
        @test near(r.residuals, want["normality_$name.residuals"])
        @test occursin("linear part", message(() -> check_assumption_independence(tree_model(model); order = EX.X.x1)))
    else
        @test occursin("regression", message(() -> check_assumption_error_normality(model)))
    end
    @test glance(model).nobs == length(EX.y) && isnan(glance(model).rhat) == (name == "ordinal") && tidy(model) == tidy(tree_model(model))
end

# The held-out errors of data given as test data, in the list and in the text
function same_errors(kind, name, model, X, y)
    given = (new_data = X, new_y = reverse(y))
    r = summary_values(model; given...)
    errors = NamedTuple(k => r[k] for k in keys(r) if startswith(String(k), "held_out"))
    same_list(kind, name, errors)
    @test setdiff(keys(r), keys(errors)) == [keys(summary_values(model))...; (name == "errors_of_log" ? [:unreliable_means] : Symbol[])]
    text = summary(model; given...)
    @test occursin("held-out statistics (n = $(length(y))", text) && !occursin("held-out error:", text) && occursin("held-out error:", summary(model))
    return text
end

@testset "held-out errors: $name" for name in ("regression", "classification")
    X, y = reference_data(name)
    model = fit_reference(name, 2)
    without_time(text) = [line for line in split(rstrip(text, '\n'), '\n') if !startswith(line, "built in")]
    @test without_time(same_errors(name, "errors", model, X, y)) == without_time(read(joinpath(REFERENCE, name, "summary_held_out.txt"), String))
    @test summary_values(model).rhat_of === Symbol("f(x)")
    @test occursin("both new_data and new_y", message(() -> summary(model; new_data = X)))
    @test occursin("one value for every row", message(() -> summary(model; new_data = X, new_y = y[2:end])))
end

@testset "held-out errors of the extended models: $name" for name in ("mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log")
    y = name == "mixed_class" ? [e == 1 ? "1" : "0" for e in EX.event] : name == "ordinal" ? EX_LEVELS : name == "of_log" ? EX.time : EX.y
    @test occursin("on the scale of y", same_errors("extended", "errors_$name", fit_extended_reference(name), EX.X, y)) == (name == "of_log")
end

@testset "a censored model has no held-out error" begin
    model = fit_extended_reference("censored")
    @test !occursin("held-out error:", summary(model)) && occursin("censored", message(() -> summary(model; new_data = EX.X, new_y = EX.y)))
end

@testset "messages of the extended models with more options" begin
    for name in ("interval", "ordinal_cloglog")
        @test rstrip(printed(() -> fit_extended_reference(name; verbose = true))[1], '\n') == rstrip(CHECK_TEXTS[name], '\n')
    end
    said, _ = printed(() -> bart_machine_extended(EX.X, Int.(EX.event); EX_OPTIONS..., num_trees = 7, random_intercepts = "g", dispersed_starts = true, thin = 2, num_cuts = 20,
        sig_sq_est = 2.0, use_missing_data = true, missing_indicators = true, verbose = true))
    @test rstrip(said, '\n') == rstrip(CHECK_TEXTS["mixed_options"], '\n')
end

@testset "tidy and augment of a causal forest" begin
    want = Dict(reference_lines("extended", "bcf.txt"))
    model = bart_machine_bcf(EX.X, EX.treatment, EX.y; num_effect_trees = 5, EX_OPTIONS..., num_threads = 2)
    for t in (tidy(model), tidy(model; conf_level = 0.95))
        @test [t.estimate; t.std_error; t.conf_low; t.conf_high] == want["causal.estimates"] && t.n == want["causal.num_averaged"]
    end
    @test all(tidy(model; conf_level = 0.5).conf_low .> tidy(model).conf_low)
    a, r = augment(model, EX.X, EX.treatment), fit_results(model)
    @test a.cate == vec(r.cate_mean) && a.fitted == ifelse.(EX.treatment .== 1, vec(r.mu_1), vec(r.mu_0)) && a.flagged == (vec(r.flagged) .!= 0)
    loaded = BartBcfModel(bytes(model))
    @test_throws ArgumentError tidy(loaded)
    @test_throws ArgumentError augment(loaded, EX.X, EX.treatment)
    # with units flagged and left out of the averages, where the ATE is not the mean effect over all units
    some = bart_machine_bcf(EX.X, EX.treatment, EX.y; propensity = 0.3 .+ 0.4 .* EX.X.x1, num_effect_trees = 5, exclude_flagged = true, overlap_cut = 0.1,
        EX_OPTIONS..., num_threads = 2)
    @test vec(summary_values(some).num_flagged) == CHECKS["causal"]["forest.num_flagged"]
    for (name, t) in (("forest", tidy(some)), ("forest", tidy(some; conf_level = 0.95)), ("forest_80", tidy(some; conf_level = 0.8)))
        for (column, r_name) in (:estimate => "estimate", :std_error => "std.error", :conf_low => "conf.low", :conf_high => "conf.high", :n => "n")
            @test t[column] == CHECKS["causal"]["$name.$r_name"]
        end
    end
end

@testset "the defaults of the replicated models are R's" begin
    X, y, o = EX.X, EX.y, (; num_burn_in = 5, num_samples = 10, num_chains = 1, seed = 1)
    @test investigate_var_importance(X, y; o...).shares == investigate_var_importance(X, y; num_trees = 20, num_replicates = 5, o...).shares
    @test isequal(interaction_investigator(X, y; o...).mean, interaction_investigator(X, y; num_trees = 20, num_replicates = 5, o...).mean)
    r = rmse_by_num_trees(X, y; o...)
    @test r.rmse == rmse_by_num_trees(X, y; num_trees = [5, 10, 20, 30, 40, 50, 100, 150, 200], num_replicates = 4, holdout_share = 0.3, o...).rmse
    @test size(r.rmse) == (4, 9) && !r.in_sample
end

@testset "summary of the multiclass models" begin
    d = read_columns("multiclass", "data.csv")[2]
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"])
    for (method, extra) in (:sequential => (; class_order = ["lo", "mid", "hi"]), :probit_independent => (;), :probit => (; reference_class = "lo"))
        r = summary_values(bart_machine_multiclass(X, d["y"]; multiclass_method = method, EX_OPTIONS..., num_threads = 2, extra...))
        same_list("multiclass", "summary_$method", r)
        @test r.multiclass_method === method && r.classes == ["hi", "lo", "mid"]
        same_errors("multiclass", "errors_$method", bart_machine_multiclass(X, d["y"]; multiclass_method = method, EX_OPTIONS..., num_threads = 2, extra...), X, d["y"])
    end
end

@testset "importance, partial dependence and the permutation test of the multiclass models" begin
    d, want = read_columns("multiclass", "data.csv")[2], CHECKS["multiclass"]
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"])
    for (method, extra, forests) in ((:sequential, (; class_order = ["lo", "mid", "hi"]), ["lo vs later", "mid vs later"]),
            (:probit_independent, (;), ["hi", "lo", "mid"]), (:probit, (; reference_class = "lo"), ["hi", "mid"]))
        options = (; multiclass_method = method, EX_OPTIONS..., num_threads = 2, extra...)
        model = bart_machine_multiclass(X, d["y"]; options...)
        for m in (model, BartMulticlassModel(bytes(model))), (name, type) in ("importance" => :splits, "importance_trees" => :trees)
            r = investigate_var_importance(m; type)
            order = sortperm(r.mean; rev = true, alg = MergeSort)
            @test order .- 1 == want["$(name)_$method.term"] && r.forests == forests && r.features == feature_names(model)
            @test r.mean[order] == want["$(name)_$method.mean"] && vec(r.by_forest[:, order]) == want["$(name)_$method.by_forest"]
        end
        @test occursin("average over the forests", description(plot_investigate_var_importance(investigate_var_importance(model); num_var_plot = 2))["panels"][1]["y_label"])
        values = want["pd_$method.values"]
        shown = pd_plot(model, X, :x1, values; conf_level = 0.9)
        draws = shown.averages
        @test pd_plot(model, X, :x1, values; plot = false).figure === nothing
        @test size(draws) == (3, num_samples(model), 3) && vec(draws) == want["pd_$method.draws"]
        @test [p["title"] for p in description(shown.figure)["panels"]] == class_names(model)
        @test occursin("feature", message(() -> pd_plot(model, X, "nope", values)))
        for (name, covariates, title) in (("test_g", "g", "covariate(s): g (multiclass)"), ("test_all", String[], "omnibus test for covariate importance (multiclass)"))
            for num_threads in (1, 2)
                t = cov_importance_test(X, d["y"]; covariates, num_permutations = 7, options..., num_threads)
                @test t.fit == only(want["$(name)_$method.fit"]) && t.p_value == only(want["$(name)_$method.p_value"])
                @test t.permuted_fits == want["$(name)_$method.permuted_fits"] && occursin(title, description(plot_cov_importance_test(t))["panels"][1]["title"])
            end
        end
        @test occursin("stop_alpha", message(() -> cov_importance_test(X, d["y"]; covariates = "g", stop_alpha = 0.1, options...)))
    end
end

@testset "tidy and augment of a causal model, messages of a causal forest, bart_machine_build_info" begin
    model = bart_machine_load(joinpath(REFERENCE, "wrappers", "causal.bart"))
    for (name, t) in ("tidy" => tidy(model), "tidy_80" => tidy(model; conf_level = 0.8))
        @test t.term == ["ATE", "ATT", "ATC"] && t.n == CHECKS["causal"]["$name.n"]
        for (column, r_name) in (:estimate => "estimate", :std_error => "std.error", :conf_low => "conf.low", :conf_high => "conf.high")
            @test t[column] == CHECKS["causal"]["$name.$r_name"]
        end
    end
    @test_throws ArgumentError augment(model, EX.X, EX.treatment)
    small = (num_trees = 5, num_burn_in = 5, num_samples = 10, num_chains = 1, seed = 7)
    fitted = bart_machine_causal(EX.X, EX.treatment, EX.y; small...)
    a, r = augment(fitted, EX.X, EX.treatment), fit_results(fitted)
    @test keys(a)[1:5] == (:x1, :x2, :g, :treatment, :fitted) && a.cate == vec(r.cate_mean)
    @test all(a.fitted[i] == (EX.treatment[i] == 1 ? r.mu_1[i] : r.mu_0[i]) for i in eachindex(a.fitted))
    said, _ = printed(() -> bart_machine_bcf(EX.X, EX.treatment, EX.y; num_effect_trees = 2, verbose = true, small...))
    @test rstrip(said, '\n') == rstrip(CHECK_TEXTS["bcf"], '\n')
    said, _ = printed(() -> bart_machine_bcf(EX.X, EX.treatment, EX.y; num_effect_trees = 2, propensity = fill(0.5, length(EX.y)), verbose = true, small...))
    @test said == ""
    @test printed(() -> bart_machine_bcf(EX.X, EX.treatment, EX.y; num_effect_trees = 2, small...))[1] == ""
    info = bart_machine_build_info()
    @test keys(info) == (:version, :compiler, :openmp, :kernels, :fast_math) && info.version == engine_version() && info.fast_math === false
end

@testset "the choice of a GPU" begin
    withenv("BARTMACHINE_GPU_LIBRARY" => "/no/such/library") do
        try
            set_bart_machine_gpu("off")
            @test bart_machine_gpu_status() == "CPU (no GPU was asked for)"
            set_bart_machine_gpu()
            @test startswith(bart_machine_gpu_status(), "CPU (") && occursin("library", bart_machine_gpu_status())
            @test isempty(bart_machine_gpu_devices())
            @test_throws "gpu must be auto, off" set_bart_machine_gpu("cuda")
        finally
            set_bart_machine_gpu("off")
        end
    end
end

@testset "print_tree_illustrations" begin
    X, y = reference_data("regression")
    small = (num_trees = 3, num_burn_in = 50, num_samples = 4, num_chains = 1, seed = 5)
    names = ["BART_sample_0000$g.png" for g in 1:4]
    # the size of a PNG file, from its header
    function png_size(file)
        head = read(file, 24)
        @test head[1:8] == UInt8[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]
        return Tuple(Int(ntoh(v)) for v in reinterpret(UInt32, head[17:24]))
    end
    rows = split.(readlines(joinpath(REFERENCE, "illustrations", "layouts.txt")), '\t')
    sizes = [(parse(Int, r[4]), parse(Int, r[5])) for r in rows if r[1] == "size" && r[2] == "small"]
    mktempdir() do dir
        cd(dir) do
            plain = bart_machine(X, y; small...)
            @test isempty(readdir())
            said, drawn = printed(() -> bart_machine(X, y; print_tree_illustrations = true, verbose = true, small...))
            @test endswith(said, "printing the illustrations of the trees of 4 posterior samples, which is slow...\n")
            @test bytes(drawn) == bytes(plain)
            @test readdir() == names && png_size.(names) == sizes
            foreach(rm, names)
            tiny = (num_burn_in = 5, num_samples = 2, num_chains = 1, seed = 1)
            thirds = [v < 5 ? "a" : v < 9 ? "b" : "c" for v in y]
            for fit in (() -> bart_machine_extended(X, y; heteroskedastic = true, num_trees = 2, print_tree_illustrations = true, tiny...),
                        () -> bart_machine_ordinal(X, thirds, unique(sort(thirds)); num_trees = 2, print_tree_illustrations = true, tiny...),
                        () -> bart_machine_cv(X, y; num_trees_cvs = [2], k_cvs = [2], k_folds = 2, print_tree_illustrations = true, tiny...),
                        () -> bart_machine_cv(X, thirds; levels = unique(sort(thirds)), num_trees_cvs = [2], k_cvs = [2], k_folds = 2, print_tree_illustrations = true, tiny...))
                fit()
                @test readdir() == names[1:2]
                foreach(rm, readdir())
            end
            # with response_transform = :log, by bart_machine() and by the cross-validation: once
            positive = y .- minimum(y) .+ 1
            of_log = bart_machine(X, positive; response_transform = :log, print_tree_illustrations = true, small...)
            @test of_log isa BartExtendedModel && readdir() == names
            @test png_size.(names) == [(parse(Int, r[4]), parse(Int, r[5])) for r in rows if r[1] == "size" && r[2] == "small_log"]
            foreach(rm, names)
            said, tuned = printed(() -> bart_machine_cv(X, positive; num_trees_cvs = [2], k_cvs = [2], k_folds = 2, response_transform = :log,
                print_tree_illustrations = true, verbose = true, tiny...))
            @test tuned.model isa BartExtendedModel && count("printing the illustrations of the trees of 2 posterior samples", said) == 1
            @test readdir() == names[1:2]
            foreach(rm, readdir())
            @test_throws "not available" bart_machine(X, thirds; print_tree_illustrations = true, tiny...)
            @test_throws "not available" bart_machine_cv(X, thirds; print_tree_illustrations = true, tiny...)
            @test_throws ArgumentError bart_machine_hurdle(X, abs.(y); print_tree_illustrations = true, tiny...)
            @test isempty(readdir())
        end
    end
end
