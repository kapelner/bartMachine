require_relative "helper"

# Convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix, against the references R wrote
# in bindings/reference (make_convergence_reference.R, make_nodes_reference.R): numbers with ==, text line for line
class TestDiagnostics < Minitest::Test
  NODES = File.join(Reference::FOLDER, "nodes")

  # name, then its numbers (nan: NA), a line per result
  def self.values_file(path)
    File.readlines(path, chomp: true).to_h do |line|
      name, *numbers = line.split(" ")
      [name, numbers.map { |v| v == "nan" ? Float::NAN : Float(v) }]
    end
  end

  # nested Arrays ([i][j]...) flattened with the first index fastest, as R's arrays; true and false as 1 and 0
  def self.column_major(a)
    return a.map { |v| v == true ? 1.0 : v == false ? 0.0 : v } unless a.first.is_a?(Array)

    a.map { |sub| column_major(sub) }.transpose.flatten
  end

  def same(actual, expected)
    actual = TestDiagnostics.column_major(Array(actual))
    actual.size == expected.size && actual.zip(expected).all? { |a, e| a == e || (a.to_f.nan? && e.nan?) }
  end

  def same_results(diagnostics, expected)
    assert_equal expected.keys, diagnostics.results.keys
    expected.each do |name, numbers|
      # R's (and the reference's) indexes are from 1, the package's from 0 (NaN stays NaN)
      numbers = numbers.map { |v| v - 1 } if %w[row rows chains_f].include?(name)
      assert same(diagnostics[name], numbers), name
    end
  end

  def first(x, k) = x.transform_values { |values| values.first(k) }

  @nodes = {}
  def self.nodes(ref)
    @nodes[ref] ||= [BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: THREADS, keep_leaf_y_avg: true, **ref.options),
                     values_file(File.join(NODES, "#{ref.classification ? "classification" : "regression"}.txt"))]
  end

  REFERENCES.each do |kind, ref|
    folder = File.dirname(ref.path)
    values = ->(name) { TestDiagnostics.values_file(File.join(folder, "#{name}_values.txt")) }
    read = ->(name) { File.read(File.join(folder, "#{name}.txt")) }

    # R's bart_machine_convergence_diagnostics() and its print()
    define_method("test_convergence_diagnostics_of_#{kind}_are_rs") do
      model = BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: THREADS, **ref.options)
      diagnostics = model.bart_machine_convergence_diagnostics(ref.x, num_threads: THREADS)
      same_results(diagnostics, values.call("convergence_fit"))
      assert_equal read.call("convergence_fit"), diagnostics.to_s
      assert_equal diagnostics.to_s, diagnostics.text(max_rows_shown: 10)
      loaded = BartMachine.bart_machine_load(ref.path).bart_machine_convergence_diagnostics
      same_results(loaded, values.call("convergence_loaded"))
      assert_equal read.call("convergence_loaded"), loaded.to_s
      next if ref.classification

      rows = model.bart_machine_convergence_diagnostics(ref.x, rows: [4, 0, 59, 21, 36], rhat_threshold: 1.05, geweke_frac1: 0.2, geweke_frac2: 0.4,
                                                  geweke_z_threshold: 1, num_threads: 1)
      same_results(rows, values.call("convergence_rows"))
      assert_equal read.call("convergence_rows"), rows.text(max_rows_shown: 1)
      # indexes from 0: the rows asked for, the first row of f(x) and the chains; the text keeps R's numbers from 1
      assert_equal [4, 0, 59, 21, 36], rows["rows"]
      assert_equal 4, rows["row"][rows["quantity"].index(3)]
      assert_equal 0, rows["chains_f"].min
      assert_match(/between 0 and/, assert_raises(ArgumentError) { model.bart_machine_convergence_diagnostics(ref.x, rows: [ref.y.size]) }.message)
      uneven = BartMachine.bart_machine(ref.x, ref.y, num_threads: 2, **ref.options.merge(num_chains: 3, thin: 2, dispersed_starts: true))
      diagnostics = uneven.bart_machine_convergence_diagnostics(ref.x, num_rows: 7, num_threads: 1)
      same_results(diagnostics, values.call("convergence_uneven"))
      assert_equal read.call("convergence_uneven"), diagnostics.to_s
    end

    define_method("test_residuals_and_model_matrix_of_#{kind}_are_rs") do
      _, expected = TestDiagnostics.nodes(ref)
      assert same(BartMachine.ols_residuals(ref.x, ref.y), expected["ols_residuals"])
      matrix, features = BartMachine.dummify_data(ref.x)
      assert_equal %w[x1 x2 group_blue group_green group_red], features
      assert same(matrix, expected["model_matrix"])
    end

    define_method("test_nodes_of_#{kind}_are_rs") do
      model, expected = TestDiagnostics.nodes(ref)
      assert_equal ref.bytes, model.to_bytes # the averages of the leaves are kept in memory only, and no draw changes
      assert_equal ref.predictions["mean"], model.predict(ref.x)
      new = first(ref.x, 9)
      [1, 3].each { |threads| assert same(model.get_projection_weights(ref.x, new, num_threads: threads), expected["projection_weights"]) }
      node_prediction_training_data_indices = model.node_prediction_training_data_indices(ref.x, new)
      assert_equal [9, model.num_samples, model.num_trees, ref.y.size], [node_prediction_training_data_indices.size, node_prediction_training_data_indices[0].size, node_prediction_training_data_indices[0][0].size, node_prediction_training_data_indices[0][0][0].size]
      assert same(node_prediction_training_data_indices.map { |s| s.map { |g| g.map { |m| m.count(true) } } }, expected["same_leaf_counts"])
      assert same(node_prediction_training_data_indices.map { |s| s.first(2) }, expected["same_leaf_samples_1_2"])
      # the leaves of the rows, which reach the same leaf where node_prediction_training_data_indices says so
      leaves = model.leaves(ref.x)
      assert_equal [ref.y.size, model.num_samples, model.num_trees], [leaves.size, leaves[0].size, leaves[0][0].size]
      by_leaves = ->(n) { Array.new(n) { |s| Array.new(model.num_samples) { |g| Array.new(model.num_trees) { |m| leaves.map { |row| row[g][m] == leaves[s][g][m] } } } } }
      assert_equal by_leaves.call(9), node_prediction_training_data_indices
      assert_equal by_leaves.call(ref.y.size), model.node_prediction_training_data_indices(ref.x)
      # numbered from 0: the first tree, the root, the leaves and the split features
      first_tree = model.extract_raw_node_data(0)
      assert_equal [0, 0, 0, 0], [first_tree["tree"][0], first_tree["node"][0], first_tree["depth"][0], leaves.flatten.min]
      splits = first_tree["split_feature"].each_index.group_by { |i| first_tree["is_leaf"][i] == 1 }
      assert splits[false].map { |i| first_tree["split_feature"][i] }.all? { |f| f.between?(0, model.features.size - 1) }
      assert splits[true].all? { |i| first_tree["split_feature"][i].nan? }
      [1, 40].each do |sample| # the reference's samples are R's, from 1; its tree, node, left and split_feature are from 0 as here
        table = model.extract_raw_node_data(sample - 1, ref.x)
        names = expected.keys.select { |name| name.start_with?("nodes_#{sample}.") }.map { |name| name.split(".", 2)[1] }
        assert_equal names, table.keys
        names.each { |name| assert same(table[name], expected["nodes_#{sample}.#{name}"]), name }
      end
      without = model.extract_raw_node_data(39)
      assert without["num_records"].all?(&:nan?)
      assert without["posterior_variance"].all?(&:nan?)
      assert same(without["leaf_value"], expected["nodes_40.leaf_value"])
      loaded = BartMachine.bart_machine_load(ref.path)
      table = loaded.extract_raw_node_data(39, ref.x)
      assert same(table["num_records"], expected["nodes_40.num_records"])
      assert same(table["leaf_value"], expected["nodes_40.leaf_value"])
      assert same(loaded.get_projection_weights(ref.x, new), expected["projection_weights"])
    end

    define_method("test_refusals_of_the_node_functions_of_#{kind}") do
      model, = TestDiagnostics.nodes(ref)
      assert_raises(ArgumentError) { model.node_prediction_training_data_indices(first(ref.x, 10)) } # not the training data
      assert_raises(ArgumentError) { model.extract_raw_node_data(model.num_samples) }
    end
  end

  def test_convergence_diagnostics_refusals
    loaded = BartMachine.bart_machine_load(REFERENCES["regression"].path)
    assert_match(/training data/, assert_raises(ArgumentError) { loaded.bart_machine_convergence_diagnostics(rows: [1]) }.message)
    assert_raises(ArgumentError) { loaded.bart_machine_convergence_diagnostics(geweke_frac1: 0.6) }
    assert_raises(ArgumentError) { loaded.bart_machine_convergence_diagnostics(rhat_threshold: 0.99) }
  end

  def test_the_early_stop_is_rs
    ref = REFERENCES["regression"]
    _, expected = TestDiagnostics.nodes(ref)
    options = ref.options.merge(keep_leaf_y_avg: true)
    [1, 3].each do |threads|
      result = BartMachine.cov_importance_test(ref.x, ref.y, "x2", num_permutations: 19, stop_alpha: 0.2, num_threads: threads, **options)
      assert_equal [expected["permutation.fit"][0], expected["permutation.p_value"][0]], [result.fit, result.p_value]
      assert_equal expected["permutation.permuted_fits"], result.permuted_fits
    end
    everything = BartMachine.cov_importance_test(ref.x, ref.y, "x2", num_permutations: 19, num_threads: 2, **options)
    assert_equal 19, everything.permuted_fits.size
    assert_raises(ArgumentError) { BartMachine.cov_importance_test(ref.x, ref.y, "x2", num_permutations: 19, stop_alpha: 1.5, **options) }
  end

  def test_the_linearity_test_is_rs
    header, *rows = File.readlines(File.join(Reference::FOLDER, "wrappers", "data.csv"), chomp: true).map { |line| line.split(",") }
    data = header.zip(rows.transpose).to_h
    x = { "x1" => data["x1"].map { |v| Float(v) }, "x2" => data["x2"].map { |v| Float(v) }, "g" => data["g"] }
    y = data["end_time"].map { |v| Float(v) }
    expected = TestDiagnostics.values_file(File.join(NODES, "linearity.txt"))
    assert same(BartMachine.ols_residuals(x, y), expected["ols_residuals"])
    [1, 4].each do |threads|
      result = BartMachine.linearity_test(x, y, num_permutations: 19, stop_alpha: 0.2, num_threads: threads, num_trees: 10, num_burn_in: 50,
                                                num_samples: 100, num_chains: 2, seed: 11)
      assert_operator result.permuted_fits.size, :<, 19
      assert_equal [], result.columns
      assert_equal [expected["permutation.fit"][0], expected["permutation.p_value"][0]], [result.fit, result.p_value]
      assert_equal expected["permutation.permuted_fits"], result.permuted_fits
    end
  end
end
