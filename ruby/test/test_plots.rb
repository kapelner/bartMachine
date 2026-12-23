require_relative "helper"
require "tempfile"
require "zlib"

class TestPlots < Minitest::Test
  OPTIONS = SMALL.reject { |name, _| name == :num_trees }.freeze
  MODEL = BartMachine.bart_machine(X, Y, **SMALL)
  MIDDLE = Y.sum / Y.size
  CLASSIFIER = BartMachine.bart_machine(X, Y.map { |v| v > MIDDLE }, **SMALL)
  IMPORTANCE = BartMachine.investigate_var_importance(X, Y, num_replicates: 3, num_trees: 5, **OPTIONS)
  PAIRS = BartMachine.interaction_investigator(X, Y, num_replicates: 3, num_trees: 5, **OPTIONS)
  RMSES = BartMachine.rmse_by_num_trees(X, Y, [2, 10], num_replicates: 2, **OPTIONS)
  CHOSEN = BartMachine.var_selection_by_permute(X, Y, num_replicates: 2, num_permutations: 20, num_trees: 5, num_threads: THREADS,
                                              options: { num_burn_in: 20, num_samples: 40, num_chains: 2, seed: 3 })

  # every figure with its number of panels
  def figures
    plots = BartMachine::Plots
    quantiles = X.map(&:first).sort.values_at(4, 20, 40, 60, 75)
    {
      "normality of the errors" => [MODEL.check_assumption_error_normality.figure, 1],
      "variance of the errors" => [MODEL.check_assumption_homoskedasticity(X, tests: "white").figure, 1],
      "variance of the errors against y" => [MODEL.check_assumption_homoskedasticity(X, tests: "white", hetero_plot: "ys").figure, 1],
      "convergence" => [plots.plot_convergence_diagnostics(MODEL), 4],
      "convergence of a classification" => [plots.plot_convergence_diagnostics(CLASSIFIER), 3],
      "one convergence plot" => [plots.plot_convergence_diagnostics(MODEL, [:tree_depths]), 1],
      "y against its fit" => [plots.plot_y_vs_yhat(MODEL, X, Y), 1],
      "credible intervals" => [plots.plot_y_vs_yhat(MODEL, X, Y, intervals: :credible), 1],
      "prediction intervals" => [plots.plot_y_vs_yhat(MODEL, X, Y, intervals: :prediction, conf_level: 0.9, in_sample: false), 1],
      "sigma^2" => [plots.sigsqs_histogram(MODEL), 1],
      "sigma" => [plots.sigsqs_histogram(MODEL, sigma: true, conf_level: 0.5), 1],
      "partial dependence" => [MODEL.pd_plot(X, "x1", quantiles).figure, 1],
      "partial dependence of a classification" => [CLASSIFIER.pd_plot(X, 0, [0.2, 0.5, 0.8]).figure, 1],
      "importance" => [IMPORTANCE.figure, 1],
      "interactions" => [PAIRS.figure(num_var_plot: 3), 1],
      "rmse by number of trees" => [RMSES.figure, 1],
      "permutation test" => [BartMachine.cov_importance_test(X, Y, :x1, num_permutations: 9, **SMALL).figure, 1],
      "variable selection" => [CHOSEN.figure, 2]
    }
  end

  # the engine's sums and means, with which the gem averages what R averages, so that the bits are R's
  ENGINE_REDUCE = ->(x, **how) { BartMachine.const_get(:Data).reduce(x, **how) } # internal: not a public method

  def test_engine_reduce
    assert_raises(NoMethodError) { BartMachine.reduce([1.0], of_rows: false, mean: true) } # not public
    nan = Float::NAN
    x = [[1.0, nan], [nan, nan], [2.0, nan]] # 3 x 2, the second column all NaN
    means = ENGINE_REDUCE.(x, of_rows: false, mean: true, skip_nan: true)
    assert_equal 2, means.size
    assert_equal 1.5, means[0]
    assert_predicate means[1], :nan?
    assert_predicate ENGINE_REDUCE.(x, of_rows: false, mean: true)[0], :nan?
    assert_equal [1.0, 0.0, 2.0], ENGINE_REDUCE.(x, of_rows: true, mean: false, skip_nan: true)
    assert_equal [0.1 + 0.2 + 0.3, 6.0], ENGINE_REDUCE.([[0.1, 0.2, 0.3], [1, 2, 3]], of_rows: true, mean: false)
    assert_equal [1.0], ENGINE_REDUCE.([1e16, 1, -1e16, 1], of_rows: false, mean: false) # plain doubles in index order, not Ruby's compensated sum
    assert_equal [2.0], ENGINE_REDUCE.([1, nil, 3], of_rows: false, mean: true, skip_nan: true)
    assert_equal ENGINE_REDUCE.(IMPORTANCE.proportions, of_rows: false, mean: true), IMPORTANCE.mean.values
  end

  def test_results_behind_the_plots
    assert_equal [%w[x1 x2 x3], 3, 3], [IMPORTANCE.features, IMPORTANCE.proportions.size, IMPORTANCE.proportions[0].size]
    IMPORTANCE.proportions.each { |row| assert_in_delta 1, row.sum, 1e-12 }
    assert_equal "x1", IMPORTANCE.mean.max_by(&:last).first
    assert(IMPORTANCE.sd.values.all? { |s| s >= 0 })
    by_trees = BartMachine.investigate_var_importance(X, Y, num_replicates: 3, num_trees: 5, type: "trees", **OPTIONS)
    refute_equal IMPORTANCE.proportions, by_trees.proportions
    assert_equal [3, 3], [PAIRS.mean.size, PAIRS.sd[0].size]
    assert PAIRS.mean[2][0].nan?
    assert_operator PAIRS.mean[0][0], :>=, 0
    assert_equal [2, 2], [RMSES.rmses.size, RMSES.rmses[0].size]
    assert_operator RMSES.rmses.sum(&:last), :<, RMSES.rmses.sum(&:first)
    assert_equal RMSES.rmses, BartMachine.rmse_by_num_trees(X, Y, [2, 10], num_replicates: 2, **OPTIONS).rmses
    depths, nodes = MODEL.tree_depths, MODEL.tree_num_nodes
    assert_equal [40, 10, 40, 10], [depths.size, depths[0].size, nodes.size, nodes[0].size]
    assert(depths.flatten.zip(nodes.flatten).all? { |d, n| n >= 2 * d + 1 })
    assert_equal [40, 2, 20, 1], [MODEL.num_iterations, MODEL.num_chains, MODEL.num_burn_in, MODEL.thin]
    record = MODEL.sigsq_record
    assert_equal [41, 2], [record.size, record[0].size]
    # the draw that is kept with the trees of an iteration is the one they were drawn with: that of the iteration before
    assert_equal MODEL.get_sigsqs, record[20...40].map(&:first) + record[20...40].map(&:last)
    acceptance = MODEL.acceptance_record
    assert_equal [0.0, 0.0], acceptance.first
    assert(acceptance.flatten.all? { |a| a.between?(0, 1) })
    assert_raises(ArgumentError) { BartMachine.investigate_var_importance(X, Y, num_replicates: 1) }
    assert_match(/type must be/, assert_raises(ArgumentError) { BartMachine.investigate_var_importance(X, Y, type: "nodes") }.message)
  end

  def test_selection_cutoffs
    share = CHOSEN.inclusion_proportions
    assert_equal share.keys.select { |f| share[f] > CHOSEN.local_cutoffs[f] }.sort, CHOSEN.local.sort
    assert_equal share.keys.select { |f| share[f] > CHOSEN.global_max_cutoff }.sort, CHOSEN.global_max.sort
    assert_equal share.keys.select { |f| share[f] > CHOSEN.global_se_cutoffs[f] }.sort, CHOSEN.global_se.sort
  end

  def test_descriptions_and_pixels
    figures.each do |name, (figure, panels)|
      description = figure.description
      assert_equal panels, description.sum { |part| part["panels"].size }, name
      assert_equal description, JSON.parse(figure.to_json)
      description.each do |part|
        part["panels"].each { |panel| refute_empty panel["layers"], name }
      end
      pixels = figure.pixels(width: 300, height: 200)
      assert_equal [300 * 200 * 4, Encoding::BINARY], [pixels.bytesize, pixels.encoding], name
      assert_operator pixels.unpack("L*").uniq.size, :>, 2, name
      assert figure.png(width: 300, height: 200).start_with?("\x89PNG\r\n\x1A\n".b), name
      assert_includes figure.inspect, "BartMachine::Figure"
    end
  end

  # A PNG file holds exactly the pixels
  def test_png_files
    { "sigma^2" => [120, 80], "convergence" => [240, 160], "one convergence plot" => [121, 81] }.each do |name, (width, height)|
      figure = figures[name][0]
      file = Tempfile.create("figure") do |f|
        figure.save(f.path, width: width, height: height)
        File.binread(f.path)
      end
      assert_equal [width, height, 8, 6], file[16, 10].unpack("NNCC")
      data = +""
      at = 8
      while at < file.bytesize
        size = file[at, 4].unpack1("N")
        assert_equal Zlib.crc32(file[at + 4, 4 + size]), file[at + 8 + size, 4].unpack1("N")
        data << file[at + 8, size] if file[at + 4, 4] == "IDAT"
        at += 12 + size
      end
      rows = Zlib::Inflate.inflate(data).bytes.each_slice(1 + width * 4).to_a
      assert(rows.all? { |row| row[0].zero? })
      assert_equal figure.pixels(width: width, height: height).bytes, rows.flat_map { |row| row[1..] }
    end
  end

  def test_images
    figure = figures["sigma^2"][0]
    image = figure.image(width: 60, height: 50)
    if defined?(ChunkyPNG::Image)
      assert_equal [60, 50], [image.width, image.height]
    else
      assert_equal [BartMachine::Image, 60, 50, 12_000], [image.class, image.width, image.height, image.pixels.bytesize]
    end
    refute_equal figure.pixels(width: 60, height: 50), figure.pixels(width: 60, height: 50, scale: 2)
    assert_match(/pixels/, assert_raises(ArgumentError) { figure.pixels(width: 10, height: 10) }.message)
  end

  def test_what_cannot_be_plotted
    plots = BartMachine::Plots
    loaded = BartMachine.from_bytes(MODEL.to_bytes)
    assert_equal [0, [], []], [loaded.num_iterations, loaded.sigsq_record, loaded.acceptance_record]
    assert_raises(ArgumentError) { plots.plot_convergence_diagnostics(loaded) }
    refute_empty plots.sigsqs_histogram(loaded).png(width: 100, height: 100) # the draws are in the file
    [-> { CLASSIFIER.check_assumption_error_normality }, -> { plots.plot_y_vs_yhat(CLASSIFIER, X, Y) }, -> { plots.sigsqs_histogram(CLASSIFIER) }].each do |call|
      assert_match(/regression/, assert_raises(ArgumentError, &call).message)
    end
    assert_match(/no plot/, assert_raises(ArgumentError) { plots.plot_convergence_diagnostics(MODEL, [:trees]) }.message)
    assert_match(/no sigma/, assert_raises(ArgumentError) { plots.plot_convergence_diagnostics(CLASSIFIER, [:sigsqs]) }.message)
    assert_match(/intervals must be/, assert_raises(ArgumentError) { plots.plot_y_vs_yhat(MODEL, X, Y, intervals: :both) }.message)
  end
end
