# R's checks of fitted models against bindings/reference/diagnostics (what R gives: make_diagnostics_reference.R): every number, text and refusal, with ==. The arguments
# are those of cpp_tests/test_model_checks.py.

const DIAGNOSTICS = let want = Dict{String, Vector{Float64}}()
    for part in ("calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival"), prefix in ("", "more_"),
            (name, values) in reference_lines("diagnostics", "$prefix$part.txt")
        want["$part/$name"] = values
    end
    want
end
const DIAGNOSTIC_TEXTS = let texts = Dict{String, String}(), name = ""
    for (file, prefix) in ("texts.txt" => "", "more_texts.txt" => "", "printed.txt" => "print/"), line in eachline(joinpath(REFERENCE, "diagnostics", file))
        startswith(line, "== ") ? (name = prefix * line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
const USED = Set{String}()  # what was compared: all of it, at the end

function same_number(name, found)
    push!(USED, name)
    numbers_found = found isa Number ? [found] : [v === missing ? NaN : Float64(v) for v in vec(found)]
    @test same_values(numbers_found, DIAGNOSTICS[name])
end
same_lines(name, lines) = (push!(USED, name); @test join(lines, "\n") * "\n" == DIAGNOSTIC_TEXTS[name])
function same_print(name, check; digits = nothing)
    haskey(DIAGNOSTIC_TEXTS, "print/$name") || return
    push!(USED, "print/$name")
    @test summary(check; digits) == DIAGNOSTIC_TEXTS["print/$name"]
    digits === nothing && @test sprint(show, MIME("text/plain"), check) * "\n" == DIAGNOSTIC_TEXTS["print/$name"]
end
# columns: names, or names in the reference => names in the table
function same_columns(name, table, columns)
    for column in columns
        to, of = column isa Pair ? column : (column, column)
        same_number("$name.$to", table[of])
    end
end

const MC = let d = read_columns("wrappers", "data.csv")[2], x1 = copy(EX.X.x1), g = Vector{Union{Missing, String}}(EX.X.g)
    x1[3:10:73] .= NaN
    g[5:20:65] .= missing
    (; EX..., n = length(EX.y), y_hurdle = numbers(d["y_hurdle"]), end_time = numbers(d["end_time"]), counts = round.(3 .* numbers(d["y_hurdle"])),
        class = [e == 1 ? "1" : "0" for e in EX.event], upper = [e == 1 ? t : Inf for (t, e) in zip(EX.time, EX.event)], incomplete = (; x1, EX.X.x2, g))
end
const MC_OPTIONS = (; num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 11, num_threads = 2)
const MC_LEVELS = ["low", "mid", "high"]
# The classes in the order of R's factor, low, mid, high: the package sorts them by their texts
multiclass_in_order(X; options...) = BartMachine.with_multiclass_problem(X, EX_LEVELS, options) do table, _, _, c, cm, threads
    codes, out = Int32[findfirst(==(l), MC_LEVELS) - 1 for l in EX_LEVELS], Ref{Ptr{Cvoid}}(C_NULL)
    GC.@preserve codes BartMachine.engine() do progress, user
        ccall(BartMachine.sym(:bart_fit_multiclass), Int32,
            (Ptr{Cvoid}, Ptr{Int32}, Ptr{Ptr{UInt8}}, Int32, Ref{BartMachine.COptions}, Ref{BartMachine.CMulticlassOptions}, Int32, Ptr{Cvoid}, Ptr{Cvoid}, Ref{Ptr{Cvoid}}),
            table, codes, pointer.(MC_LEVELS), 3, c, cm, threads, progress, user, out)
    end
    BartMulticlassModel(out[], threads)
end
const MC_FOLDS = repeat([7, 2, 9, 2], 20)
const MC_MODELS = let X = MC.X, o = MC_OPTIONS, linear = (; linear_covariates = ["x2"]), spread = (; heteroskedastic = true, num_variance_trees = 5)
    Dict{String, Any}(
        "regression" => bart_machine(X, MC.y; o...),
        "heteroskedastic" => bart_machine_extended(X, MC.y; spread..., o...),
        "nonparametric" => bart_machine_extended(X, MC.y; nonparametric_errors = true, o...),
        "log" => bart_machine(X, MC.time; response_transform = :log, o...),
        "mixed" => bart_machine_extended(X, MC.y; linear..., random_intercepts = "g", o...),
        "censored" => bart_machine_extended(X, MC.time; censored = MC.event .== 0, o...),
        "poisson" => bart_machine_count(X, MC.counts; o...),
        "negative_binomial" => bart_machine_count(X, MC.counts; family = :negative_binomial, exposure = 1 .+ X.x1, o...),
        "hurdle" => bart_machine_hurdle(X, MC.y_hurdle; o...),
        "class" => bart_machine(X, MC.class; o...),
        "ordinal" => bart_machine_ordinal(X, EX_LEVELS, MC_LEVELS; o...),
        "multiclass" => multiclass_in_order(X; multiclass_method = :probit_independent, o...),
        "class_parts" => bart_machine_extended(X, MC.class; linear..., random_intercepts = "g", o...),
        "ordinal_parts" => bart_machine_ordinal(X, EX_LEVELS, MC_LEVELS; linear..., o...),
        "log_parts" => bart_machine_extended(X, MC.time; response_transform = :log, spread..., linear..., o...),
        "incomplete" => bart_machine(MC.incomplete, MC.y; use_missing_data = true, missing_indicators = true, o...),
        "sequential" => multiclass_in_order(X; multiclass_method = :sequential, o...),
        "probit" => multiclass_in_order(X; multiclass_method = :probit, num_mc = 50, o...),
        "logit" => multiclass_in_order(X; multiclass_method = :logit, o...),
        "quantile" => bart_machine_extended(X, MC.y; quantile = 0.3, o...),
        "settings" => bart_machine(X, MC.y; o..., s_sq_y = :variance, num_trees = 5, num_chains = 2),
        "survival" => bart_machine_survival(X, MC.time, MC.event; o...),
        "causal" => bart_machine_causal(X, MC.treatment, MC.y; o...),
    )
end
training_of(name) = name == "incomplete" ? MC.incomplete : MC.X
const MC_RESPONSES = Dict("log" => MC.time, "log_parts" => MC.time, "censored" => MC.time, "poisson" => MC.counts, "negative_binomial" => MC.counts, "hurdle" => MC.y_hurdle,
    "class" => MC.class, "class_parts" => MC.class, "ordinal" => EX_LEVELS, "multiclass" => EX_LEVELS)
new_of(name) = (; new_data = training_of(name), new_y = reverse(get(MC_RESPONSES, name, MC.y)),
    (name in ("poisson", "negative_binomial") ? (; new_exposure = 1 .+ MC.X.x2) : name == "censored" ? (; new_y_upper = reverse(MC.upper)) : (;))...)
quiet = (; plot = false, seed = 3)
refused_with(f) = try f(); "" catch e; e isa ArgumentError ? e.msg : rethrow() end

function same_calibration(name, check)
    same_columns("calibration/$name", check.table, (:statistic, :df, :p_value))
    @test all(==(MC.n), check.table.n) && check.table.n isa Vector{Int} && check.figure === nothing
    haskey(DIAGNOSTICS, "calibration/$name.folds") ? same_number("calibration/$name.folds", check.folds) : @test !hasproperty(check, :folds)
    if hasproperty(check, :pit)
        @test check.table.test == ["location", "spread", "skewness", "omnibus", "coverage"]
        same_number("calibration/$name.pit", check.pit)
        same_number("calibration/$name.density", check.histogram.density)
        for bound in (:lower, :upper)
            same_number("calibration/$name.density_$bound", unique(check.histogram[bound]))
            same_number("calibration/$name.coverage_$bound", check.coverage[bound][[10, 25, 50, 75, 90, 95, 99]])
        end
        for column in (:from, :to, :n, :coverage, :lower, :upper)
            same_number("calibration/$name.group_$column", check.coverage_by_prediction[column])
        end
        same_number("calibration/$name.coverage", check.coverage.coverage[[10, 25, 50, 75, 90, 95, 99]])
    else
        same_number("calibration/$name.bin_level", [findfirst(==(l), check.levels) - 1 for l in check.bins.level])
        same_columns("calibration/$name", check.bins, (:predicted => :predicted, :observed => :observed, :lower => :lower, :upper => :upper, :bin_n => :n))
        same_number("calibration/$name.calibration_error", check.calibration_error)
        same_number("calibration/$name.p_hat", check.p_hat)
        @test size(check.p_hat) == (MC.n, length(check.levels))
    end
    same_print("calibration.$name", check)
end
function same_density(name, check)
    same_columns("density/$name", check.table, (:log_density, :se, :mean))
    same_number("density/$name.pointwise", check.pointwise)
    same_print("density.$name", check)
end

@testset "check_calibration, log_predictive_density: $name" for name in [k[9:(end - 10)] for k in keys(DIAGNOSTICS) if startswith(k, "density/") && endswith(k, ".pointwise")]
    if name == "soft"  # no language has soft splits
        union!(USED, filter(k -> occursin("/soft.", k), keys(DIAGNOSTICS)))
        continue
    elseif name == "settings"
        same_density(name, log_predictive_density(MC_MODELS[name], MC.X; k_folds = Inf, seed = 3))
        continue
    end
    base = String(chopsuffix(name, "_new"))
    model = MC_MODELS[base]
    X, given = base == name ? (training_of(base), (; k_folds = 3)) : (nothing, new_of(base))  # new data need no training data
    same_calibration(name, check_calibration(model, X; num_bins = 5, given..., quiet...))
    same_density(name, log_predictive_density(model, X; given..., seed = 3))
end

@testset "check_calibration: given folds, one thread" begin
    model = MC_MODELS["regression"]
    check = check_calibration(model, MC.X; num_bins = 5, folds_vec = MC_FOLDS, quiet...)
    same_calibration("given_folds", check)
    same_calibration("given_groups", check_calibration(model, MC.X; num_bins = 5, num_groups = 3, coverage_level = 0.8, k_folds = 3, quiet...))
    one = bart_machine(MC.X, MC.y; MC_OPTIONS..., num_threads = 1)
    @test check_calibration(one, MC.X; num_bins = 5, folds_vec = MC_FOLDS, quiet...).pit == check.pit
end

const PREDICTIVE = (:observed, :mean, :lower, :upper, :p_value)
same_predictive(name, check) = (same_columns("predictive/$name", check.table, PREDICTIVE); same_number("predictive/$name.replicated", check.replicated))
@testset "check_posterior_predictive: $name" for name in ("regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle")
    statistics = (:mean, :variance, "skewness", :min, :max, :share_zeros)
    for (suffix, predictions) in ("" => :in_sample, "_folds" => :out_of_fold)
        check = check_posterior_predictive(MC_MODELS[name], MC.X; statistics, predictions, k_folds = 3, num_draws = 40, quiet...)
        same_predictive(name * suffix, check)
        @test check.table.statistic == collect(String.(statistics)) && all(==(40), check.table.num_draws) && size(check.replicated) == (40, 6)
    end
end
@testset "check_posterior_predictive: defaults and functions" begin
    for (name, model) in ("log_parts" => "log_parts", "poisson_default" => "poisson")
        check = check_posterior_predictive(MC_MODELS[model], MC.X; quiet...)
        same_predictive(name, check)
        same_lines("predictive.$name", check.table.statistic)
        same_print("predictive.$name", check)
    end
    poisson = MC_MODELS["poisson"]
    statistics = ["above" => y -> count(>(2), y) / length(y), :max, y -> BartMachine.engine_sum(y .^ 2), "max" => :min, "max"]
    check = check_posterior_predictive(poisson, MC.X; statistics, num_draws = 40, conf_level = 0.8, quiet...)
    same_predictive("functions", check)
    same_lines("predictive.functions", check.table.statistic)
    same_print("predictive.functions", check)
    small = (; num_draws = 5, quiet...)
    check = check_posterior_predictive(poisson, MC.X; statistics = (top = maximum, low = :min), small...)
    @test check.table.statistic == ["top", "low"] && check.table.observed == [maximum(MC.counts), minimum(MC.counts)]
    @test check_posterior_predictive(poisson, MC.X; statistics = maximum, small...).replicated[:, 1] == check.replicated[:, 1]
    @test refused_with(() -> check_posterior_predictive(poisson, MC.X; statistics = ["above" => y -> y], small...)) ==
        "The statistic \"above\" must return one number for a vector of responses."
    @test occursin("not defined for the data or for a simulated set: above.", refused_with(() -> check_posterior_predictive(poisson, MC.X; statistics = ["above" => y -> NaN], small...)))
    @test_throws DivideError check_posterior_predictive(poisson, MC.X; statistics = y -> div(1, 0), small...)
    @test_throws ArgumentError check_posterior_predictive(poisson, MC.X; predictions = :both, small...)
    @test_throws ArgumentError check_posterior_predictive(poisson, MC.X; statistics = [], small...)
end

@testset "check_survival_predictions" begin
    X, discrete, of_time = MC.X, MC_MODELS["survival"], MC_MODELS["censored"]
    log_time = DIAGNOSTICS["survival/aft.response"]  # log() of another platform can differ from that of the reference by a last bit
    push!(USED, "survival/aft.response")
    aft = bart_machine_extended(X, log_time; censored = MC.event .== 0, MC_OPTIONS...)
    grid = bart_machine_survival(X, MC.time, MC.event; num_time_points = 8, MC_OPTIONS...)
    new = (; new_data = X, new_time = reverse(MC.time), new_event = reverse(MC.event .== 1))
    for (name, model, given) in (("discrete", discrete, (; k_folds = 3)), ("grid", grid, (; k_folds = 3, times = [0.5, 1, 2])), ("aft", aft, (; k_folds = 3)),
            ("new", discrete, (; num_groups = 2, new...)), ("aft_new", aft, new), ("time", of_time, (; k_folds = 3, log_scale = false)),
            ("time_new", of_time, (; log_scale = false, times = [0.5, 1], num_groups = 1, new...)),
            ("settings", discrete, (; conf_level = 0.8, num_groups = 5, folds_vec = MC_FOLDS)))
        check = check_survival_predictions(model, haskey(given, :new_data) ? nothing : X; given..., quiet...)
        same_columns("survival/$name", check.summary, (:estimate, :lower, :upper))
        same_columns("survival/$name", check.risk_groups, (:n, :observed, :expected, :statistic, :p_value))
        same_columns("survival/$name", check.brier, (:time, :brier, :brier_km, :scaled_brier))
        same_columns("survival/$name", check.curves, (:predicted => :predicted, :km => :observed, :km_lower => :lower, :km_upper => :upper, :at_risk => :at_risk))
        name == "grid" && same_number("survival/grid.survival", check.survival)
        same_print("survival.$name", check)
        same_print("survival.$name.digits5", check; digits = 5)
    end
    refused(model; given...) = refused_with(() -> check_survival_predictions(model, X; given..., quiet...))
    @test startswith(refused(discrete; new_time = ones(MC.n)), "Give new_data, new_time and new_event together.")
    @test startswith(refused(discrete; new..., new_event = zeros(MC.n)), "There are no events, so there is nothing to compare")
    @test startswith(refused(discrete; new..., new_event = fill(2, MC.n)), "new_event must be 1 (or TRUE) for an event")
    @test occursin("needs a model of bart_machine_survival()", refused(MC_MODELS["regression"]))
    @test startswith(refused_with(() -> check_calibration(discrete, X)), "check_calibration() does not support survival models: see check_survival_predictions().")
end

@testset "check_causal_assumptions" begin
    X, scores, effect = MC.X, 0.3 .+ 0.4 .* MC.X.x1, MC_MODELS["causal"]
    causal(y; given...) = bart_machine_causal(X, MC.treatment, y; given..., MC_OPTIONS...)
    bcf = bart_machine_bcf(X, MC.treatment, MC.y; num_effect_trees = 5, MC_OPTIONS...)
    without = causal(MC.y; propensity = false, conf_level = 0.9)
    for (name, model, given) in (("folds", effect, (; k_folds = 3)), ("model", effect, (; propensity = :model, estimand = :ATT)), ("given", effect, (; propensity = scores, estimand = "ATC")),
            ("binary", causal(MC.event; binary = true), (; k_folds = 3)), ("bcf", bcf, (; k_folds = 3)), ("scores", causal(MC.y; propensity = scores), (; k_folds = 3)),
            ("none", without, (; k_folds = 3)))
        check = check_causal_assumptions(model, X; given..., quiet...)
        for key in collect(keys(DIAGNOSTICS))
            startswith(key, "causal/$name.") || continue
            parts = Symbol.(split(key[(length("causal/$name.") + 1):end], '.'))
            same_number(key, foldl(getproperty, parts; init = check))
        end
        same_print("causal.$name", check)
        same_print("causal.$name.digits5", check; digits = 5)
    end
    refused(model; given...) = refused_with(() -> check_causal_assumptions(model, X; given..., quiet...))
    @test occursin("propensity = FALSE", refused(without; propensity = :model))
    @test occursin("above 0 and below 1", refused(effect; propensity = zeros(MC.n)))
    @test occursin("a score, not missing, for each of the 80 training rows", refused(effect; propensity = [0.5]))
    @test occursin("this object has the class \"bartMachineCount\"", refused(MC_MODELS["poisson"]))
    @test occursin("this object has the class \"bartMachineBCF\"", refused_with(() -> check_calibration(bcf, X)))
    @test occursin("estimand must be one of", refused(effect; estimand = :ATX)) && occursin("propensity must be :model", refused(effect; propensity = :mode))
end

@testset "check_systematic_error_regions" begin
    given = Dict{String, Any}(name => (;) for name in ("regression", "class", "poisson", "hurdle", "mixed", "incomplete"))
    given["deep"] = (; new_data = MC.X, new_y = reverse(MC.y), max_depth = 3, min_size = 5)
    given["elsewhere"] = (; search_in = (; MC.time, MC.end_time))
    for name in ("negative_binomial", "hurdle", "class", "censored")
        given[name * "_new"] = Base.structdiff(new_of(name), (; new_y_upper = 0))
    end
    for (name, arguments) in given
        base = name in ("deep", "elsewhere") ? "regression" : String(chopsuffix(name, "_new"))
        check = check_systematic_error_regions(MC_MODELS[base], haskey(arguments, :new_data) ? nothing : training_of(base); num_sign_flips = 39, k_folds = 3, arguments..., quiet...)
        same_columns("regions/$name", check.table, (:n, :mean_error, :lower, :upper, :statistic, :p_value, :share_of_mse))
        same_number("regions/$name.errors", check.errors)
        same_number("regions/$name.region_of_record", check.region_of_record)
        same_lines("regions.$name", check.table.region)
        same_print("regions.$name", check)
    end
end

@testset "check_extrapolation" begin
    far = (x1 = [-1, 0.2, 0.5, 3, 0.7], x2 = [0.5, 0.5, 9, -9, 0.1], g = MC.X.g[1:5])
    for name in ("regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete")
        check = check_extrapolation(MC_MODELS[name], training_of(name), name == "incomplete" ? map(c -> c[1:5], MC.incomplete) : far; plot = false)
        same_columns("extrapolation/$name", check.table, (:dissimilarity, :flagged, :nearest))
        same_columns("extrapolation/$name", (; check.training, check.threshold, check.weights), (:training, :threshold, :weights))
        same_lines("extrapolation.$name", check.table.outside)
        @test check.table.flagged isa Vector{Union{Missing, Bool}} && check.table.nearest isa Vector && length(check.weights) == length(check.features)
        same_print("extrapolation.$name", check)
    end
end

@testset "checks of models: nothing of the reference is left out" begin
    @test isempty(setdiff(union(keys(DIAGNOSTICS), keys(DIAGNOSTIC_TEXTS)), USED))
end

@testset "checks of models: refusals and models from files" begin
    X, regression = MC.X, MC_MODELS["regression"]
    again(model) = mktempdir(dir -> (path = joinpath(dir, "model.bart"); bart_machine_save(model, path); bart_machine_load(path)))
    for name in ("regression", "mixed", "log", "class", "ordinal", "multiclass", "poisson", "hurdle")
        loaded = again(MC_MODELS[name])
        loaded isa BartModel && name == "class" && class_names(loaded) === nothing && set_classes!(loaded, "0", "1")
        @test occursin("check_calibration() needs the training data", refused_with(() -> check_calibration(loaded, X; quiet...)))
        key = "calibration/$(name)_new.statistic"
        haskey(DIAGNOSTICS, key) && @test same_values(check_calibration(loaded; num_bins = 5, new_of(name)..., quiet...).table.statistic, DIAGNOSTICS[key])
    end
    for f in (() -> check_survival_predictions(again(MC_MODELS["survival"]), X), () -> check_causal_assumptions(again(MC_MODELS["causal"]), X),
            () -> check_posterior_predictive(again(MC_MODELS["poisson"]), X), () -> check_extrapolation(again(regression), X, X))
        @test occursin("needs the training data", refused_with(f))
    end
    y, n = reverse(MC.y), MC.n
    for (words, given) in (("Give new_data and new_y together.", (; new_y = y)), ("new_y must have a value, not missing, for each row of new_data.", (; new_data = X, new_y = y[1:5])),
            ("new_y must have a value, not missing", (; new_data = X, new_y = [missing; y[2:end]])), ("new_exposure is for count models.", (; new_data = X, new_y = y, new_exposure = 1)),
            ("new_y_upper is for models built with censored or y_upper", (; new_data = X, new_y = y, new_y_upper = y)), ("new_data has rows with missing values", (; new_data = MC.incomplete, new_y = y)),
            ("k_folds must be at least 2 and at most the number of rows", (; k_folds = 81)), ("k_folds must be at least 2", (; k_folds = NaN)),
            ("folds_vec must have at least two folds.", (; folds_vec = fill(4, n))), ("folds_vec must have the fold of each of the 80 training rows", (; folds_vec = [1, 2])),
            ("conf_level", (; conf_level = 1)), ("num_bins", (; num_bins = 1)))
        @test occursin(words, refused_with(() -> check_calibration(regression, X; given..., quiet...)))
    end
    @test occursin("give the table the model was fitted to", refused_with(() -> check_calibration(regression)))
    new_y(name, y) = refused_with(() -> check_calibration(MC_MODELS[name], X; new_data = X, new_y = y, quiet...))
    @test occursin("new_y must be positive: the model is one of log(y).", new_y("log", zeros(n)))
    @test occursin("new_y must have whole numbers: the model is of counts.", new_y("poisson", fill(0.5, n)))
    @test new_y("multiclass", fill("top", n)) == new_y("class", fill("top", n)) == new_y("ordinal", fill("top", n)) == "new_y has levels the model was not trained on: top."
    @test occursin("does not support quantile models", new_y("quantile", y))
    @test occursin("for the probabilities of a classification model see check_calibration().", refused_with(() -> check_posterior_predictive(MC_MODELS["class"], X)))
    @test occursin("does not support censored responses", refused_with(() -> check_posterior_predictive(MC_MODELS["censored"], X)))
    @test occursin("statistics must have names of statistics (mean, variance", refused_with(() -> check_posterior_predictive(regression, X; statistics = :median)))
    regions(name; given...) = refused_with(() -> check_systematic_error_regions(MC_MODELS[name], X; given...))
    @test occursin("binary classification models, not for ordinal ones", regions("ordinal")) && occursin("does not support censored responses", regions("censored"))
    @test occursin("search_in must have a row for each of the 80 records; it has 5.", regions("regression"; search_in = (; a = ones(5))))
    @test occursin("for models of bartMachine()", refused_with(() -> check_extrapolation(MC_MODELS["poisson"], X, X)))
end

@testset "checks of models: stopping, the struct, the object" begin
    for name in ("regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle")
        @test_throws InterruptException check_calibration(MC_MODELS[name], MC.X; progress = _ -> false)
    end
    @test_throws InterruptException check_causal_assumptions(MC_MODELS["causal"], MC.X; progress = _ -> false)
    flag = request!(StopFlag())
    @test_throws InterruptException check_posterior_predictive(MC_MODELS["poisson"], MC.X; statistics = maximum, stop = flag)
    shares = Float64[]
    check = log_predictive_density(MC_MODELS["regression"], MC.X; k_folds = 3, seed = 3, progress = share -> (push!(shares, share); true))
    @test !isempty(shares) && issorted(shares) && !hasproperty(check, :figure)
    @test sprint(show, check) == sprint(print, check) == "BartCheck of log_predictive_density()"
    @test_throws ArgumentError check.table = 1
    @test_throws ArgumentError plot_check_calibration(check)
    buffer = zeros(UInt8, 4096)
    ccall(BartMachine.sym(:bart_check_options_default), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
    @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.CCheckOptions)
end

@testset "checks of models: figures" begin
    X, given = MC.X, (; k_folds = 3, seed = 3)
    several(check) = collect(pairs(check.figures))
    one(name, check) = [name => check.figure]
    figures = [
        one(:classes, check_calibration(MC_MODELS["ordinal"], X; given...)); one(:regression, check_calibration(MC_MODELS["regression"], X; given...))
        one(:predictive, check_posterior_predictive(MC_MODELS["poisson"], X; seed = 3)); several(check_survival_predictions(MC_MODELS["survival"], X; given...))
        several(check_causal_assumptions(MC_MODELS["causal"], X; propensity = :model, seed = 3)); one(:regions, check_systematic_error_regions(MC_MODELS["mixed"], X; given...))
        one(:extrapolation, check_extrapolation(MC_MODELS["mixed"], X, X))
    ]
    @test first.(figures) == [:classes, :regression, :predictive, :brier, :risk_groups, :overlap, :balance, :sensitivity, :regions, :extrapolation]
    keys_seen = Set{String}()
    for (name, figure) in figures
        panels = description(figure)["panels"]
        @test size(pixels(figure)) == (max(600, 230 * length(panels)), 800, 4)
        series = RecipesBase.apply_recipe(Dict{Symbol, Any}(), figure)
        @test length(series) == sum(panel -> length(panel["layers"]), panels)
        for (p, panel) in enumerate(panels)
            drawn = [s for s in series if s.plotattributes[:subplot] == p]
            absolute = get(panel, "y_absolute", false)
            absolute && (push!(keys_seen, "y_absolute"); @test drawn[1].plotattributes[:yformatter](-2.5) == "2.5")
            if haskey(panel, "y_categories")
                push!(keys_seen, "y_categories")
                labels = panel["y_categories"]
                @test drawn[1].plotattributes[:yticks] == (1:length(labels), labels) && drawn[1].plotattributes[:ylims] == (0.4, length(labels) + 0.6)
            end
            for (layer, s) in zip(panel["layers"], drawn)
                layer["type"] == "texts" && (push!(keys_seen, "texts"); @test first.(s.plotattributes[:series_annotations]) == layer["labels"])
            end
            legend = panel["legend"]
            legend === nothing && continue
            # every entry of the legend is that of one series, a dashed one of a dashed line
            for entry in legend["entries"]
                found = [s for s in drawn if s.plotattributes[:label] == entry["label"]]
                @test length(found) == 1
                entry["shape"] == "none" || @test get(found[1].plotattributes, :markeralpha, 1) > 0  # GR draws an open mark's outline with it
                get(entry, "dashed", false) && (push!(keys_seen, "dashed"); @test found[1].plotattributes[:linestyle] === :dash)
            end
        end
    end
    @test keys_seen == Set(["y_categories", "y_absolute", "texts", "dashed"])
end
