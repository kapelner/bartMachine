# The models with additions to the sampler and Bayesian causal forests against bindings/reference/extended (what R gives: make_extended_reference.R):
# the same model files (of bcf the MD5 sum), numbers and texts, fitted and loaded. The arguments are those of cpp_tests/test_extended.py.

const EXTENDED = joinpath(REFERENCE, "extended")
const EXTENDED_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(EXTENDED, "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
mask_time(text) = replace(text, r"built in [0-9.e-]+ secs on [0-9]+ cores?," => "built in <time> secs on 2 cores,")
same_values(a, b) = same_numbers(vec(Float64.(a)), b)

# MD5, which Julia's standard library does not have
function md5(data::Vector{UInt8})
    s = repeat([[7, 12, 17, 22], [5, 9, 14, 20], [4, 11, 16, 23], [6, 10, 15, 21]]; inner = 4) |> l -> reduce(vcat, l)
    k = [floor(UInt32, 2.0^32 * abs(sin(i))) for i in 1:64]
    state = UInt32[0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476]
    padded = [data; 0x80; zeros(UInt8, mod(55 - length(data), 64)); reinterpret(UInt8, [UInt64(8 * length(data))])]
    for block in Iterators.partition(collect(reinterpret(UInt32, padded)), 16)
        a, b, c, d = state
        for i in 0:63
            f, g = i < 16 ? ((b & c) | (~b & d), i) : i < 32 ? ((d & b) | (~d & c), mod(5i + 1, 16)) : i < 48 ? (b ⊻ c ⊻ d, mod(3i + 5, 16)) : (c ⊻ (b | ~d), mod(7i, 16))
            a, d, c, b = d, c, b, b + bitrotate(a + f + k[i + 1] + block[g + 1], s[i + 1])
        end
        state .+= [a, b, c, d]
    end
    return bytes2hex(reinterpret(UInt8, state))
end

const EX = let d = read_columns("wrappers", "data.csv")[2]
    (; X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"]), y = numbers(d["y"]), time = numbers(d["time"]), event = numbers(d["event"]),
        treatment = numbers(d["treatment"]))
end
const EX_OPTIONS = (; num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
const EX_NEW = map(c -> [c[1:9]; c[1]], EX.X)
const EX_LEVELS = [v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high" for v in EX.y]
fit_extended_reference(name; num_threads = 2, o...) = let (; X, y, time, event) = EX
    all_options = (; EX_OPTIONS..., num_threads, o...)
    name == "mixed" ? bart_machine_extended(X, y; linear_covariates = ["x2"], random_intercepts = "g", all_options...) :
    name == "mixed_class" ? bart_machine_extended(X, [e == 1 ? "1" : "0" for e in event]; random_intercepts = :g, all_options...) :
    name == "censored" ? bart_machine_extended(X, Dict(reference_lines("extended", "censored_response.txt"))["log_time"]; censored = event .== 0, all_options...) :
    name == "interval" ? bart_machine_extended(X, y; y_upper = [v + (i % 3 == 1 ? 0.5 : 0) for (i, v) in enumerate(y)], linear_covariates = :x2, all_options...) :
    name == "ordinal" ? bart_machine_ordinal(X, EX_LEVELS, ["low", "mid", "high"]; linear_covariates = ["x2"], all_options...) :
    name == "ordinal_cloglog" ? bart_machine_ordinal(X, Symbol.(EX_LEVELS), [:low, :mid, :high]; ordinal_link = :cloglog, all_options...) :
    name == "of_log" ? bart_machine(X, time; response_transform = :log, all_options...) :
    name == "of_log_mixed" ? bart_machine_extended(X, time; response_transform = :log, linear_covariates = ["x2"], random_intercepts = "g", heteroskedastic = true,
        num_variance_trees = 5, all_options...) :
    name == "heteroskedastic_prior" ? bart_machine_extended(X, y; heteroskedastic = true, num_variance_trees = 5, variance_prior_sd = 0.5, all_options...) :
    bart_machine_extended(X, y; heteroskedastic = true, num_variance_trees = 5, all_options...)
end

@testset "the prior of the variance forest" begin
    (; X, y) = EX
    fit(sd) = bart_machine_extended(X, y; heteroskedastic = true, num_variance_trees = 5, variance_prior_sd = sd, EX_OPTIONS...)
    @test bytes(fit(1.5)) == read(joinpath(EXTENDED, "heteroskedastic.bart"))
    @test !haskey(summary_values(fit(1.5)), :variance_prior_sd) && summary_values(fit(0.5)).variance_prior_sd == 0.5
    model = fit(1.5)
    (s, g) = (summary_values(model), glance(model))  # the numbers are checked against R's with the summaries
    @test isnan(s.sigsq_mean) && isnan(g.sigma) && s.noise_sd_min < s.noise_sd_median < s.noise_sd_max
    @test (g.noise_sd_min, g.noise_sd_median, g.noise_sd_max) == (s.noise_sd_min, s.noise_sd_median, s.noise_sd_max)
    @test all(isapprox.(extrema(sum(bart_machine_get_sd_posterior(model, X); dims = 2) ./ 100), (s.noise_sd_min, s.noise_sd_max); rtol = 1e-12))
    @test isnan(glance(bart_machine_load(joinpath(EXTENDED, "heteroskedastic.bart"))).noise_sd_max)
    for wrong in (0, 0.001, 11, NaN)
        @test occursin("between 0.01 and 10", message(() -> fit(wrong)))
    end
    few = (; num_burn_in = 5, num_samples = 10, num_chains = 1, seed = 1, variance_prior_sd = 0.5)
    @test occursin("needs heteroskedastic", message(() -> bart_machine_extended(X, y; random_intercepts = "g", few...)))
    @test occursin("needs heteroskedastic", message(() -> k_fold_cv(X, y; few...)))
    @test occursin("needs heteroskedastic", message(() -> bart_machine_cv(X, y; num_trees_cvs = [5], k_cvs = [2], few...)))
end

@test md5(Vector{UInt8}("abc")) == "900150983cd24fb0d6963f7d28e17f72"

@testset "extended: $name" for (name, a_kind) in ("mixed" => :random_intercepts, "mixed_class" => :random_intercepts, "censored" => :censored,
        "interval" => :linear_part, "ordinal" => :ordinal, "ordinal_cloglog" => :ordinal, "heteroskedastic" => :heteroskedastic, "heteroskedastic_prior" => :heteroskedastic, "of_log" => :log_response,
        "of_log_mixed" => :log_response)
    want = Dict(reference_lines("extended", "$name.txt"))
    file = joinpath(EXTENDED, "$name.bart")
    @test bytes(fit_extended_reference(name; num_threads = 1)) == read(file)
    fitted = fit_extended_reference(name)
    @test bytes(fitted) == read(file) && kind_of(file) === a_kind
    loaded = bart_machine_load(file)
    @test loaded isa BartExtendedModel && bytes(loaded) == read(file)
    X = random_intercepts(fitted) === nothing ? EX_NEW : (; EX_NEW..., g = [EX_NEW.g[1:9]; "d"])  # a group that the training data did not have
    for (model, state) in ((fitted, "fit"), (loaded, "loaded"))
        @test kind(model) === a_kind && num_samples(model) == 100
        r = extended_predictions(model, X; keep_draws = true)
        for key in (:mean, :lower, :upper, :draws, :prediction_lower, :prediction_upper, :sd_mean, :sd_draws, :class_probs, :class)
            @test haskey(want, String(key)) == haskey(r, key)
            haskey(r, key) && @test same_values(key === :class ? r.class .- 1 : r[key], want[String(key)])  # classes from 1 in Julia
        end
        @test !haskey(extended_predictions(model, X), :draws)
        @test predict(model, X) == r.mean && bart_machine_get_posterior(model, X) == r.draws && calc_credible_intervals(model, X) == [r.lower r.upper]
        if haskey(want, "beta") || haskey(want, "tau_sq")
            part = get_linear_part(model)
            @test Set(String.(keys(part))) == intersect(Set(["beta", "random_intercepts", "tau_sq"]), keys(want))
            @test all(key -> same_values(part[key], want[String(key)]), keys(part))
        else
            @test occursin("neither", message(() -> get_linear_part(model)))
        end
        if a_kind === :ordinal
            @test same_values(get_cutpoints(model), want["cutpoints"]) && size(get_cutpoints(model)) == (100, 2)
            @test class_names(model) == ["low", "mid", "high"] && predict_class(model, X) == class_names(model)[r.class]
            draws = class_probabilities(model, X; draws = true)
            @test size(draws) == (10, 100, 3) && all(isapprox.(sum(draws; dims = 3), 1)) && class_probabilities(model, X) == r.class_probs
        else
            @test occursin("ordinal", message(() -> get_cutpoints(model)))
            @test_throws ArgumentError class_probabilities(model, X)
        end
        if a_kind === :ordinal || name == "mixed_class"
            @test_throws ArgumentError calc_prediction_intervals(model, X)
        else
            @test calc_prediction_intervals(model, X) == [r.prediction_lower r.prediction_upper] && class_names(model) === nothing
            @test_throws ArgumentError predict_class(model, X)
        end
        if name == "censored"
            curves = bart_machine_aft_survival(model, EX_NEW, [0.5, 1, 2]; keep_draws = true)
            for (key, values) in want
                startswith(key, "aft.") && @test same_values(curves[Symbol(key[5:end])], values)
            end
            @test !haskey(bart_machine_aft_survival(model, EX_NEW, [0.5, 1]; rmst_horizon = 0.8), :rmst)
        elseif name == "interval"  # censored too, so it has survival curves
            @test size(bart_machine_aft_survival(model, EX_NEW, [0.5, 1, 2]).survival_mean) == (3, 10)
        else
            @test_throws ArgumentError bart_machine_aft_survival(model, EX_NEW, [0.5, 1, 2])
        end
        if name in ("heteroskedastic", "heteroskedastic_prior", "of_log_mixed")
            @test same_values(bart_machine_get_sd_posterior(model, X), want["sd_draws"]) && size(bart_machine_get_sd_posterior(model, X)) == (10, 100)
        else
            @test message(() -> bart_machine_get_sd_posterior(model, X)) == "This model was not built with heteroskedastic = true."
        end
        @test is_censored(model) == (name in ("censored", "interval")) && is_heteroskedastic(model) == (name in ("heteroskedastic", "heteroskedastic_prior", "of_log_mixed"))
        @test is_log_response(model) == startswith(name, "of_log")
        @test mask_time(summary(model)) == EXTENDED_TEXTS["$name.$state"]
        @test sprint(show, MIME("text/plain"), model) == rstrip(summary(model), '\n') && occursin(String(a_kind), sprint(show, model))
        trees = tree_model(model)
        @test trees isa BartModel && sum(get_var_counts_over_chain(trees)) > 0
        @test length(training_columns(trees)) == 3 - length(linear_covariates(model)) - (random_intercepts(model) !== nothing)
        extra = (; X..., extra = collect(1:10))
        @test_logs (:warn, r"\n    extra\n") predict(model, extra; verbose = true)
        @test_logs predict(model, extra)
        @test_logs predict(model, EX_NEW; verbose = true)
    end
    # the engine standardizes the linear covariates and turns them back for the in-sample means, which rounds: then not to the last bit
    in_sample = fit_results(fitted)
    is_log_response(fitted) || @test all(abs.(in_sample.in_sample_mean .- predict(fitted, EX.X)) .<= (haskey(want, "beta") ? 1e-12 : 0) .* abs.(in_sample.in_sample_mean))
    @test isempty(fit_results(loaded))
    a_kind === :ordinal && @test in_sample.class == extended_predictions(fitted, EX.X).class
    path = joinpath(mktempdir(), "model.bart")
    write(path, fitted)
    @test bytes(read(path, BartExtendedModel)) == read(file)
    @test_throws ArgumentError read(path, BartWrapperModel)
    close(loaded)
    @test !isopen(loaded) && occursin("closed", message(() -> predict(loaded, X))) && sprint(show, loaded) == "BartExtendedModel (closed)"
end

@testset "extended: convergence diagnostics" begin  # f(x) of the whole model, as R's (extended/convergence.txt)
    want, printed = Dict(reference_lines("extended", "convergence.txt")), Dict{String, String}()
    name = ""
    for line in eachline(joinpath(EXTENDED, "convergence_messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; printed[name] = "") : (printed[name] *= line * "\n")
    end
    function same_diagnostics(name, d)
        keys_of_r = [k[length(name) + 2:end] for k in keys(want) if startswith(k, name * ".")]
        @test Set(String.(keys(d.results))) == Set(keys_of_r)
        @test all(key -> same_values(vec(d.results[Symbol(key)]), want["$name.$key"]), keys_of_r)
        @test d.text == printed[name]
    end
    for name in ("mixed", "mixed_class", "censored", "interval", "ordinal", "ordinal_cloglog", "heteroskedastic", "heteroskedastic_prior", "of_log", "of_log_mixed")
        model = fit_extended_reference(name)
        same_diagnostics(name, bart_machine_convergence_diagnostics(model, EX.X))
        if name == "mixed"
            same_diagnostics("mixed_rows", bart_machine_convergence_diagnostics(model, EX.X; rows = [5, 1, 60, 22, 37], rhat_threshold = 1.05, geweke_frac1 = 0.2,
                geweke_frac2 = 0.4, geweke_z_threshold = 1, max_rows_shown = 1))
            @test_throws ArgumentError bart_machine_convergence_diagnostics(model)
            @test_throws ArgumentError bart_machine_convergence_diagnostics(model, (; EX.X.x1, EX.X.g))
        end
        name in ("mixed", "ordinal", "of_log") &&
            same_diagnostics(name * "_loaded", bart_machine_convergence_diagnostics(bart_machine_load(joinpath(EXTENDED, "$name.bart")); num_rows = 0))
    end
end

@testset "extended: models of log(y)" begin
    (; X, y, time, event) = EX
    want = Dict(reference_lines("extended", "of_log_cv.txt"))
    folds = [(i - 1) % 3 + 1 for i in eachindex(time)]
    cv = k_fold_cv(X, time; k_folds = 3, folds_vec = folds, response_transform = :log, EX_OPTIONS...)
    @test same_values(cv.predictions, want["cv.y_hat"]) && same_values(cv.L1, want["cv.L1_err"]) && same_values(cv.L2, want["cv.L2_err"])
    @test same_values(cv.rmse, want["cv.rmse"]) && same_values(cv.pseudo_rsq, want["cv.PseudoRsq"])
    others = Base.structdiff(EX_OPTIONS, (; num_trees = 1))
    tuned = bart_machine_cv(X, time; num_trees_cvs = [5, 10], k_cvs = [2, 3], nu_q_cvs = [(3, 0.9)], k_folds = 3, folds_vec = folds, response_transform = :log, others...)
    s = tuned.cv_stats
    @test same_values([s.k; s.nu; s.q; s.num_trees; s.oos_error; s.alpha], want["tuned.stats"])
    @test tuned.model isa BartExtendedModel && is_log_response(tuned.model) && kind(tuned.model) === :log_response
    @test same_values(predict(tuned.model, map(c -> c[1:9], X)), want["tuned.mean"])
    forest = (; num_variance_trees = 5, k_folds = 3, folds_vec = folds, response_transform = :log)
    cv = k_fold_cv(X, time; heteroskedastic = true, loss_function = :log_density, forest..., EX_OPTIONS...)
    for (name, values) in ("y_hat" => cv.predictions, "L1_err" => cv.L1, "L2_err" => cv.L2, "rmse" => cv.rmse, "PseudoRsq" => cv.pseudo_rsq, "log_density" => cv.log_density,
            "pointwise_log_density" => cv.pointwise_log_density)
        @test same_values(values, want["cv_hetero.$name"])
    end
    tuned = bart_machine_cv(X, time; num_trees_cvs = [5, 10], k_cvs = [2, 3], nu_q_cvs = [(3, 0.9)], heteroskedastic_cvs = [false, true], forest..., others...)
    s = tuned.cv_stats
    @test same_values([s.k; s.nu; s.q; s.num_trees; s.oos_error; s.alpha; s.heteroskedastic], want["tuned_hetero.stats"])
    @test is_log_response(tuned.model) && is_heteroskedastic(tuned.model) == (s.heteroskedastic[1] == 1)
    @test same_values(predict(tuned.model, map(c -> c[1:9], X)), want["tuned_hetero.mean"])
    of_log = bart_machine(X, log.(time); EX_OPTIONS...)
    by_hand = exp.(bart_machine_get_posterior(of_log, X) .+ get_sigsqs(of_log)' ./ 2)
    @test isapprox(predict(fit_extended_reference("of_log"), X), vec(sum(by_hand; dims = 2)) ./ size(by_hand, 2); rtol = 1e-10)
    @test bart_machine(X, time; response_transform = :none, EX_OPTIONS...) isa BartModel
    logged(X, y; o...) = message(() -> bart_machine(X, y; response_transform = :log, EX_OPTIONS..., o...))
    @test occursin("needs y > 0", logged(X, time .- minimum(time)))
    @test occursin("for regression", logged(X, [e == 1 ? "1" : "0" for e in event]))
    @test occursin("censored", message(() -> bart_machine_extended(X, time; censored = event .== 0, response_transform = :log, EX_OPTIONS...)))
    @test occursin("response_transform must be", message(() -> bart_machine(X, time; response_transform = :sqrt, EX_OPTIONS...)))
    @test occursin("response_transform", message(() -> cov_importance_test(X, time; num_permutations = 2, response_transform = :log, EX_OPTIONS...)))
end

@testset "extended: what a model has, and refusals" begin
    (; X, y) = EX
    mixed = bart_machine_load(joinpath(EXTENDED, "mixed.bart"))
    @test linear_covariates(mixed) == ["x2"] && random_intercepts(mixed) == ("g" => ["a", "b", "c"])
    @test class_names(bart_machine_load(joinpath(EXTENDED, "mixed_class.bart"))) == ("0", "1")
    try_fit(; o...) = message(() -> bart_machine_extended(X, y; EX_OPTIONS..., o...))
    @test occursin("none of the parts", try_fit())
    @test occursin("x9", try_fit(; linear_covariates = ["x9"]))
    @test occursin("numbers", try_fit(; linear_covariates = ["g"]))
    @test occursin("twice", try_fit(; linear_covariates = ["x1", "x1"]))
    @test occursin("factor", try_fit(; random_intercepts = "x1"))
    @test occursin("below y", try_fit(; y_upper = y .- 1))
    @test occursin("at least one predictor", try_fit(; linear_covariates = ["x1", "x2"], random_intercepts = "g"))
    @test occursin("not both", try_fit(; y_upper = y, censored = falses(length(y))))
    @test occursin("rows", try_fit(; censored = [true])) && occursin("rows", try_fit(; y_upper = [1.0]))
    @test occursin("no option", try_fit(; heteroskedastic = true, nothing_like_this = 1))
    @test occursin("every level", message(() -> bart_machine_ordinal(X, [v > 1 ? "a" : "b" for v in y], ["a", "b", "c"]; EX_OPTIONS...)))
    @test occursin("not one of the levels", message(() -> bart_machine_ordinal(X, EX_LEVELS, ["low", "mid", "top"]; EX_OPTIONS...)))
    @test occursin("ordinal_link", message(() -> bart_machine_ordinal(X, EX_LEVELS, ["low", "mid", "high"]; ordinal_link = :logit, EX_OPTIONS...)))
    @test_throws InterruptException bart_machine_extended(X, y; heteroskedastic = true, EX_OPTIONS..., progress = _ -> false)
    @test_throws InterruptException bart_machine_ordinal(X, EX_LEVELS, ["low", "mid", "high"]; EX_OPTIONS..., progress = _ -> false)
    for (f, T) in ((:bart_extended_options_default, BartMachine.CExtendedOptions),)
        buffer = zeros(UInt8, 1024)
        ccall(BartMachine.sym(f), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
        @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(T)
    end
end

@testset "causal forest: $name" for (name, scores) in ("bcf" => nothing, "bcf_given" => 0.3 .+ 0.4 .* EX.X.x1)
    want = Dict(reference_lines("extended", "$name.txt"))
    (; X, y, treatment) = EX
    forest(num_threads) = bart_machine_bcf(X, treatment, y; EX_OPTIONS..., num_effect_trees = 5, propensity = scores, num_threads)
    fitted = forest(2)
    file = bytes(fitted)
    @test bytes(forest(1)) == file
    if name == "bcf"  # R's is too large to keep: its MD5 sum
        @test md5(file) == strip(EXTENDED_TEXTS["bcf.md5"])
    else
        @test file == read(joinpath(EXTENDED, "$name.bart"))
    end
    loaded = bart_machine_load(file)
    @test loaded isa BartBcfModel && bytes(loaded) == file && kind_of(file) === :bcf
    nine = map(c -> c[1:9], X)
    nine_scores = scores === nothing ? nothing : scores[1:9]
    for (model, state) in ((fitted, "fit"), (loaded, "loaded"))
        effects = bcf_effects(model, nine; propensity = nine_scores)
        for key in (:ate_draws, :cate_mean, :cate_draws, :cate_lower, :cate_upper, :mu_0, :mu_1)
            @test same_values(effects[key], want[String(key)])
        end
        r = summary_values(model)
        @test same_values(r.ate_draws, want["ate_draws_training"]) && r.num_units == [80] && r.num_treated == [sum(treatment)]
        @test mask_time(summary(model)) == EXTENDED_TEXTS["$name.$state"]
        @test sprint(show, MIME("text/plain"), model) == rstrip(summary(model), '\n')
        @test kind(model) === :bcf && (num_trees(model), num_effect_trees(model), num_samples(model)) == (10, 5, 100)
        @test training_columns(model) == ["x1" => String[], "x2" => String[], "g" => ["a", "b", "c"]]
        @test estimated_propensity(model) == (scores === nothing)
        extra = (; nine..., extra = collect(1:9))
        @test_logs (:warn, r"\n    extra\n") bcf_effects(model, extra; propensity = nine_scores, verbose = true)
        @test_logs bcf_effects(model, nine; propensity = nine_scores, verbose = true)
    end
    of_fit = merge(summary_values(fitted), fit_results(fitted))
    for key in ("estimates", "num_averaged", "num_flagged", "att_draws", "sd_factual", "sd_counterfactual", "flagged")
        @test same_values(of_fit[Symbol(key)], want["causal." * key])
    end
    @test same_values(of_fit.propensity, want["propensity"]) && isempty(fit_results(loaded))
    scores === nothing || @test occursin("propensity scores", message(() -> bcf_effects(fitted, nine)))
    @test occursin("another kind", message(() -> BartExtendedModel(file)))
    close(loaded)
    @test occursin("closed", message(() -> summary_values(loaded)))
end

@testset "causal forest: options and refusals" begin
    (; X, y, treatment) = EX
    o = default_bcf_options()
    @test (o.num_trees, o.num_burn_in, o.num_samples, o.num_effect_trees) == (200, 500, 1000, 50)
    @test (o.effect_alpha, o.effect_beta, o.effect_k, o.overlap_rule, o.conf_level) == (0.25, 3, 2, :sd, 0.95)
    @test occursin("both values", message(() -> bart_machine_bcf(X, ones(80), y; EX_OPTIONS...)))
    @test occursin("rows", message(() -> bart_machine_bcf(X, treatment, y; propensity = [0.5], EX_OPTIONS...)))
    @test occursin("no option", message(() -> bart_machine_bcf(X, treatment, y; num_variance_trees = 5)))
    @test occursin("overlap_rule", message(() -> bart_machine_bcf(X, treatment, y; overlap_rule = :other, EX_OPTIONS...)))
    @test_throws InterruptException bart_machine_bcf(X, treatment, y; EX_OPTIONS..., progress = _ -> false)
    c, b = BartMachine.c_bcf_defaults()
    @test c.size == sizeof(BartMachine.COptions) && b.size == sizeof(BartMachine.CBcfOptions)
    buffer = zeros(UInt8, 1024)
    ccall(BartMachine.sym(:bart_bcf_options_default), Cvoid, (Ptr{Cvoid}, Csize_t, Ptr{UInt8}, Csize_t), C_NULL, 0, buffer, length(buffer))
    @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.CBcfOptions)
end

@testset "causal forest: missing covariates" begin
    (; X, y, treatment) = EX
    few = (; EX_OPTIONS..., num_trees = 5, num_effect_trees = 3, num_burn_in = 10, num_samples = 20)
    x2 = Vector{Union{Missing, Float64}}(X.x2)
    g = Vector{Union{Missing, String}}(X.g)
    x2[1:9], g[5:12] = fill(missing, 9), fill(missing, 8)
    holes = (; X.x1, x2, g)
    @test default_bcf_options().impute
    model = bart_machine_bcf(holes, treatment, y; few...)
    @test occursin("missing values imputed: 9 of x2, 8 of g", summary(model))
    @test bytes(model) == bytes(bart_machine_bcf(holes, treatment, y; few..., num_threads = 1))
    @test bcf_effects(model, holes).cate_mean ≈ fit_results(model).cate_mean
    nothing_there = (; x1 = X.x1[1:3], x2 = fill(missing, 3), g = fill(missing, 3))  # the columns keep the types of the training data
    effects = bcf_effects(model, nothing_there).cate_mean
    @test all(isfinite, effects) && effects == bcf_effects(model, (; x1 = X.x1[1:3], x2 = fill(NaN, 3), g = fill(NaN, 3))).cate_mean
    @test occursin("had none", message(() -> bcf_effects(model, (; x1 = [NaN], x2 = [0.5], g = ["a"]))))
    @test check_causal_assumptions(model, holes; k_folds = 2, seed = 1, plot = false) isa BartCheck
    @test occursin("missing values", message(() -> bart_machine_bcf(holes, treatment, y; few..., impute = false)))
    loaded = bart_machine_load(bytes(model))
    complete = (; x1 = X.x1[20:25], x2 = X.x2[20:25], g = X.g[20:25])
    @test bcf_effects(loaded, complete).cate_draws == bcf_effects(model, complete).cate_draws
    @test occursin("no models to impute", message(() -> bcf_effects(loaded, holes)))
end
