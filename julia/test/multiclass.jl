# Multiclass classification against bindings/reference/multiclass: fitted, the bytes of <method>.bart and the fit results of
# <method>_predictions.txt; loaded, the probabilities, their draws and intervals, exactly

const MULTICLASS = joinpath(REFERENCE, "multiclass")

function multiclass_settings(method)
    options = Dict{Symbol, Any}()
    for line in readlines(joinpath(MULTICLASS, "options.txt"))
        if occursin('=', line)
            key, value = split(line, '=')
            v = parse(Int, value)
            options[Symbol(key)] = key == "sparse" ? v != 0 : key == "sample_k" ? (v < 0 ? nothing : v != 0) : v
        elseif method == "sequential" && startswith(line, "sequential: class_order ")
            options[:multiclass_method], options[:class_order] = :sequential, split(line[length("sequential: class_order ")+1:end], ", ")
        elseif method == "probit" && startswith(line, "probit: reference_class ")
            options[:multiclass_method], options[:reference_class] = :probit, line[length("probit: reference_class ")+1:end]
        end
    end
    return options
end

expected_multiclass(method) = Dict(map(readlines(joinpath(MULTICLASS, "$(method)_predictions.txt"))) do line
    fields = split(line)
    String(fields[1]) => Float64[parse(Float64, f) for f in fields[2:end]]
end)

@testset "multiclass classification" begin
    mask(text) = replace(text, r"built in [0-9.]+ (secs|mins)" => "built in TIME")  # R's print(), but for the build time
    summary_file(name) = mask(read(joinpath(MULTICLASS, name), String))
    _, d = read_columns("multiclass", "data.csv")
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"])
    first = map(c -> c[1:10], X)
    @testset "fitted $method" for method in ("sequential", "probit_independent", "probit")
        want = expected_multiclass(method)
        for num_threads in (1, 4)
            model = bart_machine_multiclass(X, d["y"]; num_threads, multiclass_settings(method)...)
            @test bytes(model) == read(joinpath(MULTICLASS, "$method.bart"))
            @test mask(summary(model)) == summary_file("summary_$(method)_fit.txt")
            fit_r = fit_results(model)
            for key in ("p_hat_train", "counts", "misclassified", "brier", "log_loss")
                @test vec(collect(getfield(fit_r, Symbol(key)))) == want["fit.$key"]
            end
            @test classification_errors(model, d["y"], fit_r.p_hat_train).brier == want["fit.brier"]
        end
    end
    @testset "a plain fit of three classes" begin
        model = bart_machine(X, d["y"]; num_threads = 1, multiclass_settings("probit_independent")...)
        @test model isa BartMulticlassModel && multiclass_method(model) === :probit_independent
        @test bytes(model) == read(joinpath(MULTICLASS, "probit_independent.bart"))
    end
    @testset "loaded $method" for method in ("sequential", "probit_independent", "probit")
        path = joinpath(MULTICLASS, "$method.bart")
        @test kind_of(path) === Symbol("multiclass_$method")
        model = bart_machine_load(path)
        @test model isa BartMulticlassModel && kind(model) === Symbol("multiclass_$method")
        want = expected_multiclass(method)
        @test vec(predict(model, first)) == want["probabilities.mean"]
        draws = bart_machine_get_posterior(model, first)
        @test size(draws) == (10, 100, 3) && vec(draws) == want["probabilities.draws"]
        @test vec(calc_credible_intervals(model, first)) == want["credible_intervals"]
        r = bart_predict_for_test_data(model, first, d["y"][1:10])
        @test r.p_hat == predict(model, first) && r.y_hat == predict_class(model, first)
        @test (; r.counts, r.misclassified, r.brier, r.log_loss) == classification_errors(model, d["y"][1:10], r.p_hat)
        @test class_names(model) == ["hi", "lo", "mid"] && num_samples(model) == 100 && num_trees(model) == 10
        @test feature_names(model) == ["x1", "x2", "g_a", "g_b", "g_c"] && training_columns(model)[3] == ("g" => ["a", "b", "c"])
        @test isempty(fit_results(model)) && length(predict_class(model, first)) == 10
        @test bytes(model) == read(path)
        if method == "sequential"
            @test class_order(model) == ["lo", "mid", "hi"]
        elseif method == "probit"
            @test reference_class(model) == "lo" && size(covariances(model)) == (2, 2, 100)
        else
            @test reference_class(model) === nothing
        end
        @test occursin(method, sprint(show, model))
        @test summary(model) == read(joinpath(MULTICLASS, "summary_$(method)_loaded.txt"), String)
        @test sprint(show, MIME("text/plain"), model) == rstrip(summary(model), '\n')
        close(model)
        @test_throws ArgumentError summary(model)
        @test sprint(show, MIME("text/plain"), model) == "BartMulticlassModel (closed)"
        @test_throws ArgumentError predict(model, first)
    end
    @testset "refusals" begin
        options = multiclass_settings("")
        @test_throws ArgumentError bart_machine_multiclass(X, d["y"][1:10]; options...)
        @test_throws ArgumentError bart_machine_multiclass(X, d["y"]; reference_class = "nope", options...)
        @test_throws ArgumentError bart_machine_multiclass(X, d["y"]; multiclass_method = :other, options...)
        @test_throws ArgumentError bart_machine_multiclass(X, d["y"]; options..., num_trees = 0)
        @test_throws ArgumentError bart_machine_multiclass((; X..., x1 = [NaN; X.x1[2:end]]), d["y"]; options...)
        @test bart_machine(X, [y == "hi" ? "hi" : "other" for y in d["y"]]; options...) isa BartModel
        loaded = bart_machine_load(joinpath(MULTICLASS, "sequential.bart"))
        @test_throws ArgumentError predict(loaded, (x1 = [0.5],))
        @test_throws ArgumentError covariances(loaded)
        @test_throws ArgumentError read(joinpath(REFERENCE, "regression", "model.bart"), BartMulticlassModel)
        @test_throws InterruptException bart_machine_multiclass(X, d["y"]; progress = _ -> false, options...)
        @test keys(default_multiclass_options()) == (:multiclass_method, :class_order, :reference_class, :gamma_variance, :phi_df, :phi_scale, :num_mc)
        @test default_multiclass_options().multiclass_method === :probit_independent
        buffer = zeros(UInt8, 1024)
        ccall(BartMachine.sym(:bart_multiclass_options_default), Cvoid, (Ptr{UInt8}, Csize_t), buffer, length(buffer))
        @test reinterpret(Csize_t, buffer[1:sizeof(Csize_t)])[1] == sizeof(BartMachine.CMulticlassOptions)
    end
end
