# The log-linear models (Murray 2021): counts (bart_machine_count) and the multiclass method :logit, against what R gives (bindings/reference/log_linear,
# make_log_linear_reference.R): the bytes of the files, every number with == and R's texts.

const LOG_LINEAR = joinpath(REFERENCE, "log_linear")
const LOG_LINEAR_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(LOG_LINEAR, "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
log_linear_numbers(name) = Dict(map(readlines(joinpath(LOG_LINEAR, "$name.txt"))) do line
    fields = split(line, ' ')
    String(fields[1]) => Float64[f == "nan" ? NaN : parse(Float64, f) for f in fields[2:end]]
end)
is_rs_text(name, text) = rstrip(replace(text, r"built in [0-9.]+ secs" => "built in <time> secs"), '\n') == rstrip(LOG_LINEAR_TEXTS[name], '\n')
# every "<prefix><what>" of the reference is found.<what>
function same_as_r(want, prefix, found)
    names = filter(startswith(prefix), collect(keys(want)))
    @test !isempty(names)
    for name in names
        value = found[Symbol(name[length(prefix)+1:end])]
        @test isequal(value isa Number ? [Float64(value)] : Float64.(vec(collect(value))), want[name])
    end
end
said_by(f) = try
    f()
    ""
catch e
    e isa InterruptException && rethrow()
    sprint(showerror, e)
end
const LOG_LINEAR_SETTINGS = (; num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)

@testset "counts" begin
    _, d = read_columns("log_linear", "data.csv")
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"])
    missing_X = (; X..., x2 = [i % 3 == 1 ? NaN : v for (i, v) in enumerate(X.x2)])
    exposure, poisson, nb = numbers(d["exposure"]), numbers(d["y_poisson"]), numbers(d["y_nb"])
    cases = (
        "poisson" => (X, poisson, (; exposure)),
        "negative_binomial" => (X, nb, (; family = :negative_binomial, exposure, prior_sd = 0.7, dispersion_prior = (4, 2), conf_level = 0.9)),
        "poisson_missing" => (missing_X, poisson, (; use_missing_data = true, missing_indicators = true, k = 3, cov_prior_vec = [1, 2, 1, 1, 1, 1],
            interaction_constraints = [["x1"], ["x2", "g"]])))
    @testset "$name" for (name, (data, y, given)) in cases
        want, path = log_linear_numbers(name), joinpath(LOG_LINEAR, "$name.bart")
        first = map(c -> c[1:10], data)
        fits = [bart_machine_count(data, y; given..., LOG_LINEAR_SETTINGS..., num_threads) for num_threads in (1, 4)]
        loaded = bart_machine_load(path)
        @test kind_of(path) === :count && is_rs_text("$name.loaded", summary(loaded)) && isempty(fit_results(loaded))
        for model in fits
            @test is_rs_text("$name.fit", summary(model))
            r = fit_results(model)
            @test name == "negative_binomial" ? size(r.dispersion_trace) == (101, 2) && vec(r.dispersion_trace) == want["dispersion_trace"] : isempty(r)
        end
        for model in (fits..., loaded)
            @test model isa BartWrapperModel && kind(model) === :count && roles(model) == ["intensity" => 10] && bytes(model) == read(path)
            its = haskey(given, :exposure) ? exposure[1:10] : nothing
            same_as_r(want, "expected.", predict(model, first; exposure = its, keep_draws = true))
            rates = predict(model, first; conf_level = 0.8)
            @test !haskey(rates, :mean_draws)
            same_as_r(want, "rates.", rates)
            s = summary_values(model)
            same_as_r(want, "summary.", merge(s, (; n = s.num_rows)))
            @test s.dispersion == get(want, "dispersion", Float64[])
        end
    end
    model = bart_machine_load(joinpath(LOG_LINEAR, "poisson.bart"))
    first = map(c -> c[1:10], X)
    @test predict(model, first; exposure = 10) == predict(model, first; exposure = fill(10, 10))
    @test_logs (:warn, r"\n    extra\n") predict(model, (; first..., extra = first.x1); verbose = true)
    @test default_wrapper_options().family === :poisson && default_wrapper_options().dispersion_prior == (5, 3)
    refused(text; y = poisson, data = X, given...) = @test occursin(text, said_by(() -> bart_machine_count(data, y; LOG_LINEAR_SETTINGS..., given...)))
    refused("whole numbers"; y = poisson .+ 0.5)
    refused("not negative"; y = -poisson)
    refused("All counts are 0"; y = 0 .* poisson)
    refused("rows"; y = poisson[2:end])
    refused("exposure must be positive"; exposure = -exposure)
    refused("exposure has 79 rows"; exposure = exposure[2:end])
    refused("family"; family = :binomial)
    refused("prior_sd"; prior_sd = 0)
    refused("dispersion_prior"; dispersion_prior = (0, 3))
    refused("does not support sample_k"; sample_k = true)
    refused("does not support num_warm_start"; num_warm_start = 5)
    refused("does not support dispersed_starts"; dispersed_starts = true)
    refused("error variance"; q = 0.99)
    refused("missing"; data = missing_X)
    @test_throws InterruptException bart_machine_count(X, poisson; progress = _ -> false, LOG_LINEAR_SETTINGS...)
    @test occursin("positive", said_by(() -> predict(model, first; exposure = 0)))
    @test occursin("no keyword seed", said_by(() -> predict(model, first; seed = 1)))
    @test_throws ArgumentError predict(model, (x1 = [0.5],))
end

@testset "multinomial logistic classification" begin
    _, d = read_columns("multiclass", "data.csv")
    X, y, want, path = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"]), d["y"], log_linear_numbers("logit"), joinpath(LOG_LINEAR, "logit.bart")
    first = map(c -> c[1:10], X)
    said, fitted = printed(() -> bart_machine(X, y; multiclass_method = :logit, verbose = true, LOG_LINEAR_SETTINGS..., num_threads = 1))
    @test is_rs_text("logit.messages", said)
    fits = [fitted, bart_machine_multiclass(X, y; multiclass_method = :logit, LOG_LINEAR_SETTINGS..., num_threads = 4)]
    loaded = bart_machine_load(path)
    @test kind_of(path) === :multiclass_logit && is_rs_text("logit.loaded", summary(loaded))
    for model in fits
        @test is_rs_text("logit.fit", summary(model))
        same_as_r(want, "fit.", fit_results(model))
        diagnostics = bart_machine_convergence_diagnostics(model, X; num_rows = 5)
        @test is_rs_text("logit.convergence", diagnostics.text)
        same_as_r(want, "convergence.", diagnostics.results)
    end
    for model in (fits..., loaded)
        @test multiclass_method(model) === :logit && kind(model) === :multiclass_logit && bytes(model) == read(path) && reference_class(model) === nothing
        @test vec(predict(model, first)) == want["probabilities.mean"] && vec(bart_machine_get_posterior(model, first)) == want["probabilities.draws"]
        @test vec(calc_credible_intervals(model, first)) == want["credible_intervals"]
        for (prefix, type) in ("importance." => :splits, "importance_trees." => :trees)
            r = investigate_var_importance(model; type)
            same_as_r(want, prefix, (; r.by_forest, r.mean))
            @test r.forests == class_names(model)
        end
        @test vec(pd_plot(model, X, :x1, want["pd.values"]).averages) == want["pd.draws"]
        same_as_r(want, "errors.", summary_values(model; new_data = X, new_y = reverse(y)))
    end
    t = cov_importance_test(X, y; covariates = "g", num_permutations = 7, multiclass_method = :logit, LOG_LINEAR_SETTINGS..., num_threads = 2)
    @test t.fit == only(want["test_g.fit"]) && t.permuted_fits == want["test_g.permuted_fits"] && t.p_value == only(want["test_g.p_value"])

    options = (; num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, multiclass_method = :logit)
    said, cv = printed(() -> bart_machine_cv(X, y; num_trees_cvs = [5, 10], folds_vec = Int.(want["cv.folds"]), k_folds = 3, verbose = true, num_threads = 2, options...))
    @test startswith(replace(said, r"\s+" => " "), rstrip(replace(LOG_LINEAR_TEXTS["logit.cv"], r"\s+" => " ")))
    @test multiclass_method(cv.model) === :logit && Set(cv.cv_stats.k) == Set((1, 2, 3.5))
    same_as_r(want, "cv.", merge(NamedTuple(pairs(cv.cv_stats)), (; folds = cv.folds, mean = predict(cv.model, first))))
    for bad in ((; sample_k = true), (; num_warm_start = 5), (; dispersed_starts = true))
        @test occursin("does not support $(only(keys(bad)))", said_by(() -> bart_machine(X, y; options..., bad...)))
        @test occursin("does not support $(only(keys(bad)))", said_by(() -> bart_machine_cv(X, y; num_trees_cvs = [5], options..., bad...)))
    end
    @test occursin("only", said_by(() -> bart_machine(X, y; reference_class = "lo", options...)))
    @test occursin("only", said_by(() -> bart_machine(X, y; class_order = ["lo", "hi"], options...)))
end
