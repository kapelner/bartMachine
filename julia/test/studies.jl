# R's messages and warnings, cross-validation, the search for hyperparameters, the selection of variables by cross-validation, counts and shares by
# trees, the split probabilities, the scaled projection weights and the diagnostics of multiclass models, against bindings/reference/studies (what R
# gives: make_studies_reference.R), number for number with ==. The arguments are those of cpp_tests/test_studies.py.

const STUDY_TEXTS = let texts = Dict{String, String}(), name = ""
    for line in eachline(joinpath(REFERENCE, "studies", "messages.txt"))
        startswith(line, "== ") ? (name = line[4:end]; texts[name] = "") : (texts[name] *= line * "\n")
    end
    texts
end
const COMPARED = Set{Any}()

function same_text(name, text)
    push!(COMPARED, name)
    @test rstrip(text, '\n') == rstrip(STUDY_TEXTS[name], '\n')
end

# What f() prints, and its value
function printed(f)
    value = Ref{Any}()
    text = mktemp() do path, io
        redirect_stdout(() -> (value[] = f(); flush(stdout)), io)
        read(path, String)
    end
    return text, value[]
end

# All results <prefix>.<what> of the reference; from_zero: those that the engine numbers from 0
function same_study(kind, expected, prefix, found::Dict)
    names = [k for (k, _) in expected if startswith(k, prefix * ".")]
    @test !isempty(names)
    for name in names
        push!(COMPARED, (kind, name))
        what = split(name, '.'; limit = 2)[2]
        @test haskey(found, what) && same_numbers(vec(Float64.(found[what])), expected[name])
    end
end
same_study(kind, expected, name, values::AbstractArray) = (push!(COMPARED, (kind, name)); @test same_numbers(vec(Float64.(values)), expected[name]))

function found_by_cv(cv, prediction)
    found = Dict{String, Any}(String(k) => v for (k, v) in pairs(cv.cv_stats))
    cv.cv_trials === nothing || for (k, v) in pairs(cv.cv_trials)
        found["trial_$k"] = v
    end
    found["folds"], found["prediction"] = cv.folds, prediction
    return found
end

@testset "studies: $kind" for kind in ("regression", "classification")
    regression = kind == "regression"
    X, y = reference_data(kind)
    first_9 = map(c -> c[1:9], X)
    expected = Dict(reference_lines("studies", "$kind.txt"))
    options = node_options(kind)

    @testset "k-fold cross-validation" begin
        for (name, chains, threads) in (("k_fold", 2, 1), ("k_fold", 2, 3), ("k_fold_one_chain", 0, 2))
            cv = k_fold_cv(X, y; k_folds = 5, options..., num_chains = chains, num_threads = threads)
            found = Dict{String, Any}("y_hat" => cv.predictions, "folds" => cv.folds)
            if regression
                merge!(found, Dict("L1_err" => cv.L1, "L2_err" => cv.L2, "rmse" => cv.rmse, "PseudoRsq" => cv.pseudo_rsq))
                @test cv.oos_error == cv.rmse
            else
                merge!(found, Dict(k => getproperty(cv, Symbol(k)) for k in ("confusion_matrix", "misclassification_error", "brier_score", "log_loss")))
                @test cv.classes == ("1", "0") && size(cv.confusion_matrix) == (3, 3, 1) && cv.oos_error == cv.brier_score
            end
            same_study(kind, expected, name, found)
            @test cv.best == 1
        end
        cv = k_fold_cv(X, y; grid = (k = [2, 3], num_trees = [5, 10]), k_folds = 3, options...)
        @test length(cv.oos_error) == 4 && cv.best == argmin(cv.oos_error) && size(cv.predictions) == (60, 4)
        if !regression
            for (loss_function, error) in (:log => :log_loss, :misclassification => :misclassification_error)
                cv = k_fold_cv(X, y; k_folds = 3, loss_function, options...)
                @test round(cv.oos_error[1]; digits = 3) == round(cv[error][1]; digits = 3)
            end
            @test_throws ArgumentError k_fold_cv(X, y; loss_function = :other, options...)
            for loss_function in (:rmse, :log_density)
                @test occursin("for regression", message(() -> k_fold_cv(X, y; loss_function, options...)))
            end
            @test occursin("numeric response", message(() -> k_fold_cv(X, y; heteroskedastic = true, options...)))
        else
            for (name, given) in ("k_fold_density" => (;), "k_fold_hetero" => (; heteroskedastic = true, num_variance_trees = 5),
                    "k_fold_hetero_prior" => (; heteroskedastic = true, num_variance_trees = 5, variance_prior_sd = 0.5))
                cv = k_fold_cv(X, y; k_folds = 5, loss_function = :log_density, options..., given...)
                same_study(kind, expected, name, Dict("y_hat" => cv.predictions, "folds" => cv.folds, "L1_err" => cv.L1, "L2_err" => cv.L2, "rmse" => cv.rmse, "PseudoRsq" => cv.pseudo_rsq,
                                                      "log_density" => cv.log_density, "pointwise_log_density" => cv.pointwise_log_density))
                @test cv.oos_error == -cv.log_density && size(cv.pointwise_log_density) == (60, 1)
            end
            @test !haskey(k_fold_cv(X, y; k_folds = 3, loss_function = :rmse, options...), :log_density)
        end
    end

    grid = (; num_trees_cvs = [5, 10], k_cvs = [2, 3], k_folds = 3, (regression ? (; nu_q_cvs = [(3, 0.9), (10, 0.75)]) : (;))...)
    flags = (; sample_k_cvs = [false, true], sparse_cvs = [true, false])
    more = (; alpha_cvs = [0.95, 0.5], num_cuts_cvs = [nothing, 20])
    @testset "fit_cv: $name" for (name, given) in ("cv" => (;), "cv_more" => (; more..., cv_chain_share = 0.5, loss_function = regression ? :brier : :log),
            "random" => (; search = :random, search_budget = 6), "halving" => (; search = :halving, search_budget = 6),
            "bayesopt" => (; search = :bayesopt, search_budget = 6), "cv_flags" => flags,
            "flags_random" => (; flags..., search = :random, search_budget = 2))
        shares = Float64[]
        text, cv = printed(() -> bart_machine_cv(X, y; grid..., given..., progress = share -> push!(shares, share), options...))
        @test text == "" && issorted(shares) && 0 <= first(shares) && last(shares) <= 1
        @test cv.model isa BartModel && class_names(cv.model) == (regression ? nothing : ("0", "1"))
        same_study(kind, expected, name, found_by_cv(cv, predict(cv.model, first_9)))
        @test (cv.cv_trials === nothing) == startswith(name, "cv") && num_trees(cv.model) == cv.cv_stats.num_trees[1]
    end
    noise = (; heteroskedastic_cvs = [false, true], num_variance_trees = 5)
    regression && @testset "the noise in bart_machine_cv: $name" for (name, given) in ("cv_density" => (; loss_function = :log_density),
            "density_bayesopt" => (; loss_function = :log_density, search = :bayesopt, search_budget = 6), "cv_hetero" => noise,
            "hetero_random" => (; noise..., search = :random, search_budget = 2, loss_function = :rmse), "cv_all_hetero" => (; heteroskedastic = true, num_variance_trees = 5),
            "cv_hetero_prior" => (; noise..., variance_prior_sd = 0.5))
        cv = bart_machine_cv(X, y; grid..., given..., options...)
        heteroskedastic = name == "cv_all_hetero" || (haskey(cv.cv_stats, :heteroskedastic) && cv.cv_stats.heteroskedastic[1] == 1)
        @test cv.model isa (heteroskedastic ? BartExtendedModel : BartModel) && (!heteroskedastic || is_heteroskedastic(cv.model))
        same_study(kind, expected, name, found_by_cv(cv, predict(cv.model, first_9)))
    end
    @testset "what bart_machine_cv prints" begin
        for (name, given) in ("cv" => (;), "cv_random" => (; more..., search = :random, search_budget = 3), "cv_flags" => flags,
                "flags_random" => (; flags..., num_cuts_cvs = [nothing, 20], search = :random),
                (regression ? ("cv_hetero" => noise, "hetero_random" => (; noise..., num_cuts_cvs = [nothing, 20], search = :random, loss_function = :rmse)) : ())...)
            text, cv = printed(() -> bart_machine_cv(X, y; grid..., given..., verbose = true, options...))
            # R's lines about the settings, and then what R prints of the model with the chosen one
            cuts = cv.cv_stats.num_cuts[1]
            best = (; num_trees = Int(cv.cv_stats.num_trees[1]), num_cuts = isnan(cuts) ? 0 : Int(cuts))
            fitted = printed(() -> bart_machine(X, y; options..., best..., verbose = true))[1]
            @test startswith(fitted, "bartMachine initializing with $(best.num_trees) trees...") && endswith(text, "\n" * fitted)
            same_text("$kind.$name", chopsuffix(text, fitted))
        end
    end
    @testset "refusals of bart_machine_cv" begin
        @test occursin("search_budget", message(() -> bart_machine_cv(X, y; search_budget = 3, options...)))
        @test occursin("k_folds", message(() -> bart_machine_cv(X, y; k_folds = 1, options...)))
        @test occursin("one fold per row", message(() -> bart_machine_cv(X, y; folds_vec = [1, 2], options...)))
        @test occursin("search", message(() -> bart_machine_cv(X, y; search = :other, options...)))
        @test occursin("k_cvs is empty", message(() -> bart_machine_cv(X, y; k_cvs = [], options...)))
        @test occursin("pairs", message(() -> bart_machine_cv(X, y; nu_q_cvs = [3, 10], options...)))
        @test occursin("not both", message(() -> bart_machine_cv(X, y; heteroskedastic = true, heteroskedastic_cvs = [false, true], options...)))
        if !regression
            @test occursin("regression only", message(() -> bart_machine_cv(X, y; nu_q_cvs = [(3, 0.9)], options...)))
            for given in ((; loss_function = :rmse), (; loss_function = :log_density), (; heteroskedastic = true), (; heteroskedastic_cvs = [false, true]))
                @test occursin("for regression", message(() -> bart_machine_cv(X, y; given..., options...)))
            end
        end
        @test_throws InterruptException bart_machine_cv(X, y; grid..., progress = _ -> false, options...)
        @test_throws DomainError bart_machine_cv(X, y; grid..., progress = share -> sqrt(-share - 1), options...)
        # the folds given are the folds used
        folds = bart_machine_cv(X, y; grid..., options...).folds
        given = bart_machine_cv(X, y; grid..., k_folds = nothing, folds_vec = folds, options...)
        same_study(kind, expected, "cv", found_by_cv(given, predict(given.model, first_9)))
    end

    @testset "selection" begin
        s = var_selection_by_permute(X, y; options..., num_chains = 5, num_replicates = 2, num_permutations = 39, num_trees = 10)  # with R's chains all the same
        same_study(kind, expected, "select", Dict("inclusion" => s.inclusion, "chosen" => s.chosen, "local_cutoffs" => s.local_cutoffs,
                                                  "global_max_cutoff" => [s.global_max_cutoff], "global_se_cutoffs" => s.global_se_cutoffs))
    end

    @testset "selection by cross-validation" begin
        s = var_selection_by_permute_cv(X, y; options..., k_folds = 3, num_replicates = 2, num_permutations = 39, num_trees = 10, num_trees_final = 10)
        rules = Dict(:local => 0, :global_max => 1, :global_se => 2)
        numbers_of(names) = Float64[findfirst(==(v), s.features) - 1 for v in names]
        same_study(kind, expected, "selection",
            Dict("error_by_method" => s.error_by_method, "best_method" => [rules[s.best_method]], "important_vars_cv" => numbers_of(s.important_vars_cv)))
        @test size(s.error_by_method) == (3, 3) && size(s.chosen) == (length(s.features), 3) && sort(unique(s.folds)) == 1:3
        @test Set(s.important_vars_cv) == Set(s.features[s.chosen[:, rules[s.best_method] + 1] .== 1])
        @test_throws InterruptException var_selection_by_permute_cv(X, y; k_folds = 3, progress = _ -> false, options...)
        @test_throws ArgumentError var_selection_by_permute_cv(X, y; k_folds = 1, options...)
    end

    @testset "counts, shares and weights" begin
        model = bart_machine(X, y; options...)
        same_study(kind, expected, "tree_counts", get_var_counts_over_chain(model; type = :trees))
        same_study(kind, expected, "tree_shares", last.(get_var_props_over_chain(model; type = :trees)))
        same_study(kind, expected, "split_shares", last.(get_var_props_over_chain(model)))
        same_study(kind, expected, "split_probs", last.(split_probabilities(model)))
        @test first.(split_probabilities(model)) == feature_names(model)
        same_study(kind, expected, "split_concentrations", split_concentrations(model))
        @test size(split_concentrations(model)) == (num_iterations(model) + 1, 2)
        @test_throws ArgumentError split_probabilities(bart_machine(X, y; options..., sparse = false))
        loaded = BartModel(bytes(model))
        @test occursin("loaded", message(() -> split_probabilities(loaded)))
        @test_throws ArgumentError split_concentrations(loaded)
        if regression
            weights = get_projection_weights(model, X, first_9; regression_kludge = true, y)
            want = expected["scaled_weights"]
            push!(COMPARED, (kind, "scaled_weights"))
            @test length(weights) == length(want) && all(abs.(vec(weights) .- want) .<= 1e-10 .* abs.(want))
            @test occursin("needs y", message(() -> get_projection_weights(model, X, first_9; regression_kludge = true)))
            @test occursin("59 rows", message(() -> get_projection_weights(model, X, first_9; regression_kludge = true, y = y[2:end])))
        else
            @test occursin("regression", message(() -> get_projection_weights(model, X, first_9; regression_kludge = true, y = parse.(Float64, y))))
        end

        # the warning about new data, in every function that predicts, and none without verbose or without unknown features
        new = (; map(c -> c[1:3], X)..., extra = [1, 2, 3], group = ["violet", "blue", "red"])
        warning = rstrip(STUDY_TEXTS["$kind.new_data"], '\n')
        push!(COMPARED, "$kind.new_data")
        uses = [predict, bart_machine_get_posterior, calc_credible_intervals, (m, x; o...) -> predict_bart_machine_arr([m, m], x; o...)]
        append!(uses, regression ? [calc_prediction_intervals] : [predict_class])
        for use in uses
            @test (@test_logs (:warn, warning) use(model, new; verbose = true)) == (@test_logs use(model, new))
            @test_logs use(model, first_9; verbose = true)
        end
    end

    @testset "what fit prints" begin
        text, model = printed(() -> bart_machine(X, y; verbose = true, options...))
        same_text("$kind.fit", text)
        text, quiet = printed(() -> bart_machine(X, y; options...))
        @test text == "" && bytes(quiet) == bytes(model)
        all_of_them = (; options..., num_trees = 7, dispersed_starts = true, thin = 2, num_cuts = 20, sig_sq_est = regression ? 2 : nothing)
        same_text("$kind.fit_all", printed(() -> bart_machine(X, y; verbose = true, all_of_them...))[1])
        if regression
            four = map(c -> c[1:4], X)
            same_text("few_rows.fit", printed(() -> bart_machine(four, y[1:4]; verbose = true, options..., num_trees = 5))[1])
            @test occursin("The response y is integer", printed(() -> bart_machine(X, round.(Int, y); verbose = true, options...))[1])
        else
            labels = [v == "1" ? "yes" : "no" for v in y]
            @test occursin("where \"no\" is considered the target level", printed(() -> bart_machine(X, labels; target = "no", verbose = true, options...))[1])
        end
    end
end

@testset "studies: too few permutations" begin
    for name in filter(startswith("permutations."), collect(keys(STUDY_TEXTS)))
        num_permutations, alpha = split(chopprefix(name, "permutations."), '_')
        push!(COMPARED, name)
        @test_logs (:warn, rstrip(STUDY_TEXTS[name], '\n')) BartMachine.warn_permutations(parse(Int, num_permutations), parse(Float64, alpha))
    end
    @test_logs BartMachine.warn_permutations(19, 0.05)
    few = (; SMALL..., num_replicates = 1, num_permutations = 2, num_trees = 5)
    @test_logs (:warn, r"use at least 19 permutations") var_selection_by_permute(X, Y; few..., verbose = true)
    @test_logs var_selection_by_permute(X, Y; few...)
    @test_logs (:warn, r"use at least 19 permutations") var_selection_by_permute_cv(X, Y; few..., k_folds = 2, num_trees_final = 5, verbose = true)
end

@testset "studies: multiclass" begin
    expected = Dict(reference_lines("studies", "multiclass.txt"))
    _, d = read_columns("multiclass", "data.csv")
    X, y = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"]), d["y"]
    options = (; num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, num_threads = 2)
    @testset "diagnostics: $method" for (method, given) in (:sequential => (; class_order = ["lo", "mid", "hi"]), :probit_independent => (;),
            :probit => (; reference_class = "lo"))
        model = bart_machine_multiclass(X, y; multiclass_method = method, given..., options...)
        diagnostics = bart_machine_convergence_diagnostics(model, X; num_rows = 4)
        same_study("multiclass", expected, "convergence_$method", Dict(String(k) => v for (k, v) in pairs(diagnostics.results)))
        same_text("multiclass.convergence_$method", diagnostics.text)
        @test length(diagnostics.results.class) == length(diagnostics.results.rhat) && Set(diagnostics.results.class) == Set(1:3)
        @test startswith(sprint(show, diagnostics), "ConvergenceDiagnostics(")
        @test bart_machine_convergence_diagnostics(model, X; rows = [1, 90]).results.rows == [1, 90]
        @test_throws ArgumentError bart_machine_convergence_diagnostics(model, X; rows = [0])
        @test occursin("no record", message(() -> bart_machine_convergence_diagnostics(BartMulticlassModel(bytes(model)), X; num_rows = 4)))
        new = (; X..., extra = X.x1)
        for use in (predict, bart_machine_get_posterior, predict_class, calc_credible_intervals)
            @test_logs (:warn, r"\n    extra\n") use(model, new; verbose = true)
            @test_logs use(model, new)
            @test_logs use(model, X; verbose = true)
        end
    end
    same_text("multiclass.fit", printed(() -> bart_machine(X, y; verbose = true, options...))[1])
    @test printed(() -> bart_machine(X, y; options...))[1] == ""
    grid = (; num_trees_cvs = [5, 10], k_cvs = [1, 2], k_folds = 3)
    for num_threads in (1, 3)
        text, cv = printed(() -> bart_machine_cv(X, y; grid..., verbose = true, options..., num_threads))
        fitted = STUDY_TEXTS["multiclass.fit"]
        @test endswith(text, "\n" * fitted)
        same_text("multiclass.cv", chopsuffix(text, fitted))
        @test cv.model isa BartMulticlassModel && cv.cv_trials === nothing
        same_study("multiclass", expected, "cv", found_by_cv(cv, predict(cv.model, map(c -> c[1:9], X))))
    end
    @test occursin("grid", message(() -> bart_machine_cv(X, y; search = :random, options...)))
    @test bart_machine_cv(X, y; grid..., multiclass_method = :sequential, options...).model |> multiclass_method === :sequential
    @test_throws InterruptException bart_machine_cv(X, y; grid..., progress = _ -> false, options...)
end

@testset "studies: models built on the fits" begin
    treatment = Int.(X.x2 .> 0.5)
    text, causal = printed(() -> bart_machine_causal(X, treatment, Y; verbose = true, SMALL...))
    @test text == ""  # as R
    hurdle = bart_machine_hurdle(X, max.(Y .- 2, 0); SMALL...)
    survival = bart_machine_survival(X, 1 .+ Y, treatment; num_time_points = 4, SMALL...)
    recurrent = bart_machine_recurrent(X, [[1.0, 2.0] for _ in 1:N], fill(5.0, N); num_time_points = 4, SMALL...)
    new = (; X..., extra = X.x1)
    for use in ((x; o...) -> predict(causal, x; o...), (x; o...) -> predict(hurdle, x; seed = 1, o...), (x; o...) -> predict(survival, x; o...),
            (x; o...) -> bart_machine_hazard_ratio(survival, x, X; o...), (x; o...) -> predict(recurrent, x, [[1.0] for _ in 1:N], fill(5.0, N); o...))
        @test_logs (:warn, r"\n    extra\n") use(new; verbose = true)
        @test_logs use(new)
        @test_logs use(X; verbose = true)
    end
end

@testset "studies: everything of the reference was compared" begin
    names = [(kind, name) for kind in ("regression", "classification", "multiclass") for (name, _) in reference_lines("studies", "$kind.txt")]
    @test setdiff(union(Set{Any}(names), keys(STUDY_TEXTS)), COMPARED) == Set()
    buffer = zeros(UInt8, 1024)
    ccall(BartMachine.sym(:bart_cv_options_default), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
    @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.CCvOptions)
end
