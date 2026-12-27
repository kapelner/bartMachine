# The functions of 2.3.0 for convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix,
# against bindings/reference (what R gives: make_convergence_reference.R, make_nodes_reference.R), number for number with ==

# A file of lines "<name> <numbers>", in its order
function reference_lines(folder, file)
    lines = readlines(joinpath(REFERENCE, folder, file))
    return [(String(first(split(l, ' '))), [parse(Float64, v) for v in split(l, ' ')[2:end]]) for l in lines]
end
same_numbers(a, b) = length(a) == length(b) && all(x == y || (isnan(x) && isnan(y)) for (x, y) in zip(a, b))

# the options of the C tests
node_options(name) = (num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = name == "classification" ? 12 : 11,
    use_missing_data = name == "classification", missing_indicators = name == "classification", num_threads = 2)

function same_diagnostics(name, file, d)
    expected = reference_lines(name, file * "_values.txt")
    @test length(d.results) == length(expected)
    for (key, values) in expected
        @test same_numbers(vec(d.results[Symbol(key)]), values)
    end
    @test d.text == read(joinpath(REFERENCE, name, file * ".txt"), String)
end

@testset "convergence diagnostics: $name" for name in ("regression", "classification")
    X, y = reference_data(name)
    model = bart_machine(X, y; node_options(name)...)
    d = bart_machine_convergence_diagnostics(model, X)
    same_diagnostics(name, "convergence_fit", d)
    @test d.results.converged == [0]
    @test sprint(show, MIME("text/plain"), d) == rstrip(d.text, '\n')
    @test startswith(sprint(show, d), "ConvergenceDiagnostics(")
    if name == "regression"
        d = bart_machine_convergence_diagnostics(model, X; rows = [5, 1, 60, 22, 37], rhat_threshold = 1.05, geweke_frac1 = 0.2, geweke_frac2 = 0.4,
            geweke_z_threshold = 1, max_rows_shown = 1)
        same_diagnostics(name, "convergence_rows", d)
        # rows from 1 in and out, as the reference (R) has them: 60 is the last row
        @test Set(filter(!isnan, d.results.row)) == Set([5, 1, 60, 22, 37]) && Set(d.results.rows) == Set([5, 1, 60, 22, 37])
        @test minimum(d.results.chains_f) == 1
        uneven = bart_machine(X, y; node_options(name)..., num_chains = 3, thin = 2, dispersed_starts = true)
        same_diagnostics(name, "convergence_uneven", bart_machine_convergence_diagnostics(uneven, X; num_rows = 7))
    end
    # refusals: a row beyond the data, f(x) without the training data, thresholds out of range
    @test_throws ArgumentError bart_machine_convergence_diagnostics(model, X; rows = [61])
    @test_throws ArgumentError bart_machine_convergence_diagnostics(model)
    @test_throws ArgumentError bart_machine_convergence_diagnostics(model; num_rows = 0, geweke_frac1 = 0.6)
    @test_throws ArgumentError bart_machine_convergence_diagnostics(model; num_rows = 0, rhat_threshold = 0.99)
    loaded = read(joinpath(REFERENCE, name, "model.bart"), BartModel)
    same_diagnostics(name, "convergence_loaded", bart_machine_convergence_diagnostics(loaded; num_rows = 0))
end

@testset "nodes and model matrix: $name" for name in ("regression", "classification")
    K = 9  # the rows of new data
    expected = Dict(reference_lines("nodes", "$name.txt"))
    X, y = reference_data(name)
    first_k = map(c -> c[1:K], X)
    numeric_y = name == "regression" ? y : parse.(Float64, y)
    @test same_numbers(ols_residuals(X, numeric_y), expected["ols_residuals"])
    m = dummify_data(X)
    @test m.names == ["x1", "x2", "group_blue", "group_green", "group_red"]
    @test same_numbers(vec(m.matrix), expected["model_matrix"])
    with_options = dummify_data(X; use_missing_data = name == "classification", missing_indicators = name == "classification")
    @test size(with_options.matrix, 2) == length(with_options.names) && same_numbers(with_options.matrix[:, 1], X.x1)

    model = bart_machine(X, y; node_options(name)..., keep_leaf_y_avg = true)
    G, M, n = num_samples(model), num_trees(model), 60
    weights = get_projection_weights(model, X, first_k)
    @test size(weights) == (K, n) && same_numbers(vec(weights), expected["projection_weights"])
    @test same_numbers(get_projection_weights(model, X)[1:K, :], weights)

    same = node_prediction_training_data_indices(model, X, first_k)
    @test size(same) == (K, G, M, n)
    @test same_numbers(vec(Float64.(dropdims(sum(same; dims = 4); dims = 4))), expected["same_leaf_counts"])
    @test same_numbers(vec(Float64.(same[:, 1:2, :, :])), expected["same_leaf_samples_1_2"])
    L, L_k = leaves(model, X), leaves(model, first_k)
    @test size(L) == (n, G, M)
    @test all((L_k[s, g, t] == L[i, g, t]) == same[s, g, t, i] for s in 1:K, g in 1:G, t in 1:M, i in 1:n)

    # Julia numbers trees, nodes and features from 1; the reference files (the engine's) from 0
    from_zero = (:tree, :node, :left, :split_feature)
    for sample in (1, 40)
        nodes = extract_raw_node_data(model, X; g = sample)
        @test length(nodes) == 13
        @test all(same_numbers(nodes[c], expected["nodes_$sample.$c"] .+ (c in from_zero)) for c in keys(nodes))
        @test nodes.tree[1] == 1 && nodes.node[1] == 1 && nodes.depth[1] == 0 && maximum(nodes.tree) == M
        @test all(isnan(f) || 1 <= f <= length(feature_names(model)) for f in nodes.split_feature)
        # the leaves of leaves() are the leaf nodes of extract_raw_node_data()
        @test all(t -> issubset(L[:, sample, t], nodes.node[(nodes.tree .== t) .& (nodes.is_leaf .== 1)]), 1:M)
        without = extract_raw_node_data(model; g = sample)
        @test all(isnan, without.num_records) && all(isnan, without.posterior_variance)
        @test same_numbers(without.leaf_value, nodes.leaf_value)
    end
    @test_throws ArgumentError extract_raw_node_data(model, first_k)
    @test_throws ArgumentError extract_raw_node_data(model, X; g = G + 1)

    # a model read from bytes has the trees, without y_avg and the record of sigma^2 and k
    loaded = BartModel(bytes(model); num_threads = 2)
    nodes = extract_raw_node_data(loaded, X; g = 40)
    @test same_numbers(nodes.num_records, expected["nodes_40.num_records"]) && same_numbers(nodes.leaf_value, expected["nodes_40.leaf_value"])
    @test same_numbers(nodes.node, expected["nodes_40.node"] .+ 1)
    @test all(isnan, nodes.y_avg) && all(isnan, nodes.posterior_variance)
    @test same_numbers(vec(get_projection_weights(loaded, X, first_k)), expected["projection_weights"])

    # cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)
    if haskey(expected, "permutation.fit")
        @test permutation_stop_after(0.2, 19) == expected["permutation.stop_after"][1]
        for num_threads in (1, 3)
            test = cov_importance_test(X, y; covariates = ["x2"], num_permutations = 19, stop_alpha = 0.2, node_options(name)..., num_threads)
            @test test.fit == expected["permutation.fit"][1] && test.p_value == expected["permutation.p_value"][1]
            @test test.permuted_fits == expected["permutation.permuted_fits"]
        end
    end
end

@testset "stop after" begin
    @test permutation_stop_after(NaN, 19) == 0
    @test permutation_stop_after(nothing, 19) == 0
    @test permutation_stop_after(0, 19) == 1
    @test permutation_stop_after(0.05, 99) == 5
    @test_throws ArgumentError permutation_stop_after(1.5, 19)
end

# linearity_test(X = x1, x2, g of wrappers/data.csv, y = end_time, stop_alpha = 0.2), which stops early
@testset "linearity test" begin
    _, d = read_columns("wrappers", "data.csv")
    X = (x1 = numbers(d["x1"]), x2 = numbers(d["x2"]), g = d["g"])
    end_time = numbers(d["end_time"])
    expected = Dict(reference_lines("nodes", "linearity.txt"))
    @test same_numbers(ols_residuals(X, end_time), expected["ols_residuals"])
    for num_threads in (1, 4)
        test = linearity_test(X, end_time; num_permutations = 19, stop_alpha = 0.2, num_trees = 10, num_burn_in = 50, num_samples = 100,
            num_chains = 2, seed = 11, num_threads)
        @test length(test.permuted_fits) < 19
        @test test.fit == expected["permutation.fit"][1] && test.p_value == expected["permutation.p_value"][1]
        @test test.permuted_fits == expected["permutation.permuted_fits"]
    end
end
