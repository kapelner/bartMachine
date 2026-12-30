require_relative "helper"
require_relative "test_extended"

# What is done with many ordinal models, and their partial dependence, against bindings/reference/ordinal (what R gives, make_ordinal_reference.R): every number with ==
class TestOrdinal < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "ordinal")
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  X = TestExtended::X
  Y = TestExtended::LEVELS
  LEVELS = %w[low mid high].freeze
  SMALL = { num_burn_in: 50, num_samples: 100, num_chains: 2, seed: 7 }.freeze
  CASES = { "plain" => {}, "mixed" => { linear_covariates: ["x2"], random_intercepts: "g" }, "cloglog" => { ordinal_link: "cloglog" } }.freeze
  MORE = { alpha_cvs: [0.95, 0.5], num_cuts_cvs: [nil, 20] }.freeze

  def self.expected(name)
    File.readlines(File.join(FOLDER, "#{name}.txt"), chomp: true).to_h do |line|
      what, *values = line.split(" ")
      [what, values.map { |v| v == "nan" ? Float::NAN : Float(v) }]
    end
  end

  def same(wanted, values)
    values = values.flatten.map(&:to_f)
    assert_equal wanted.size, values.size
    wanted.zip(values).each_with_index { |(a, b), i| assert(a == b || (a.nan? && b.nan?), "number #{i}: #{a} and #{b}") }
  end

  def by_columns(matrix) = matrix.transpose.flatten

  # [row][column][layer], the row fastest
  def by_layers(cube) = cube.first.first.each_index.flat_map { |k| cube.first.each_index.flat_map { |j| cube.map { |row| row[j][k] } } }

  CASES.each do |name, own|
    given = { **own, levels: LEVELS, **SMALL }.freeze

    define_method("test_cross_validation_#{name}") do
      want = self.class.expected(name)
      [1, 2].each do |num_threads|
        r = BartMachine.k_fold_cv(X, Y, k_folds: 3, num_trees: 10, num_threads: num_threads, **given)
        same want["k_fold.phat"], by_columns(r.predictions.map(&:first))
        same want["k_fold.folds"], r.folds.map { |f| f + 1 }
        same want["k_fold.confusion_matrix"], by_columns(r.errors["confusion_matrix"].first.values)
        %w[misclassification_error ranked_probability_score brier_score log_loss].each { |what| same want["k_fold.#{what}"], r.errors[what] }
        assert_equal r.errors["ranked_probability_score"], r.oos_error
        assert_equal [0, LEVELS], [r.best, r.errors["confusion_matrix"].first.classes]
      end
      r = BartMachine.k_fold_cv(X, Y, { num_trees: [5, 10] }, k_folds: 3, loss_function: "log", num_threads: 2, **given)
      same want["k_fold.phat"], by_columns(r.predictions.map(&:last))
      assert_equal r.errors["log_loss"], r.oos_error
    end

    define_method("test_the_search_for_the_settings_#{name}") do
      want = self.class.expected(name)
      grid = { num_trees_cvs: [5, 10], k_folds: 3, num_threads: 2, **(name == "cloglog" ? {} : { k_cvs: [1, 2] }) }
      cases = { "cv" => {}, "cv_more" => { **MORE, cv_chain_share: 0.5, loss_function: "log" } }
      cases["cv_flags"] = flags = { sparse_cvs: [true, false], **(name == "cloglog" ? {} : { sample_k_cvs: [false, true] }) }
      %w[random halving bayesopt].each { |search| cases[search] = { search: search, search_budget: 4 } }
      cases.each do |what, extra|
        r = BartMachine.bart_machine_cv(X, Y, **grid, **extra, **given)
        assert_equal ["ordinal", LEVELS], [r.model.kind, r.model.classes]
        same want["#{what}.prediction"], by_columns(r.model.predict(TestExtended::NINE, num_threads: 2)["class_probs"])
        same want["#{what}.folds"], r.folds.map { |f| f + 1 }
        %w[k num_trees alpha oos_error percent_diff].each do |column|
          same want["#{what}.#{column}"], r.cv_stats[column]
          same want["#{what}.trial_#{column}"], r.cv_trials[column] if r.cv_trials && column != "percent_diff"
        end
        assert_equal what.start_with?("cv"), r.cv_trials.nil?
      end
      { "cv" => {}, "cv_random" => { **MORE, search: "random", search_budget: 3 }, "cv_flags" => flags }.each do |what, extra|
        said, = capture_io { BartMachine.bart_machine_cv(X, Y, verbose: true, **grid, **extra, **given) }
        assert_equal TEXTS["#{name}.#{what}"].lines(chomp: true), said.lines(chomp: true).grep(/\A  bartMachine CV/)
      end
    end

    define_method("test_the_covariate_test_#{name}") do
      want = self.class.expected(name)
      tests = { "x1" => ["x1", 5, nil], "all" => [nil, 5, nil], "stop" => [name == "mixed" ? "x1" : %w[x1 x2], 19, 0.15] }
      tests.update("linear" => ["x2", 5, nil], "groups" => ["g", 5, nil]) if name == "mixed"
      tests.each do |what, (covariates, num_permutations, stop_alpha)|
        [1, 2].each do |num_threads|
          t = BartMachine.cov_importance_test(X, Y, covariates, num_permutations: num_permutations, stop_alpha: stop_alpha, num_trees: 10, num_threads: num_threads, **given)
          same want["test_#{what}.fit"], [t.fit]
          same want["test_#{what}.permuted_fits"], t.permuted_fits
          same want["test_#{what}.p_value"], [t.p_value]
          assert_kind_of BartMachine::Figure, t.figure
        end
      end
    end

    define_method("test_partial_dependence_#{name}") do
      want = self.class.expected(name)
      model = BartMachine.bart_machine_ordinal(X, Y, LEVELS, **own, **SMALL, num_trees: 10, num_threads: 2)
      { "pd" => "x1", **(name == "mixed" ? { "pd_linear" => :x2 } : {}) }.each do |what, j|
        pd = model.pd_plot(X, j, want["#{what}.values"], num_threads: 2)
        # rows of values, draws, levels
        same want["#{what}.averages"], by_layers(pd.averages)
        same want["#{what}.latent"], by_columns(pd.latent)
        assert_kind_of BartMachine::Figure, pd.figure
        assert_nil model.pd_plot(X, j, [0.5], plot: false).figure
      end
      assert_raises(ArgumentError, IndexError, KeyError) { model.pd_plot(X, "g", [0.5]) }
    end

    define_method("test_importance_and_selection_#{name}") do
      want = self.class.expected(name)
      r = BartMachine.investigate_var_importance(X, Y, num_replicates: 3, num_trees: 5, num_threads: 2, **given)
      features = name == "mixed" ? %w[x1] : %w[x1 x2 g_a g_b g_c]
      assert_equal features, r.features
      same want["inclusion"], by_columns(r.proportions)
      same want["inclusion_trees"], by_columns(BartMachine.investigate_var_importance(X, Y, num_replicates: 3, num_trees: 5, type: "trees", num_threads: 2, **given).proportions)
      r = BartMachine.interaction_investigator(X, Y, num_replicates: 3, num_trees: 5, num_threads: 2, **given)
      same want["interactions.mean"], by_columns(r.mean)
      same want["interactions.sd"], by_columns(r.sd)
      own_options = { num_replicates: 2, num_permutations: 19, num_trees: 5, num_threads: 2, options: { num_trees: 10, **given } }
      s = BartMachine.var_selection_by_permute(X, Y, **own_options)
      same want["select.inclusion"], s.inclusion_proportions.values
      same want["select.chosen"], [s.local, s.global_max, s.global_se].flat_map { |rule| features.map { |f| rule.include?(f) ? 1 : 0 } }
      assert_kind_of BartMachine::Figure, s.figure
      cv = BartMachine.var_selection_by_permute_cv(X, Y, k_folds: 3, num_trees_final: 10, **own_options)
      same want["selection.error_by_method"], cv.error_by_method.values
      same want["selection.best_method"], [%w[local global_max global_se].index(cv.best_method)]
      same want["selection.important_vars_cv"], cv.important_vars_cv.map { |f| features.index(f) }
    end
  end

  def test_errors
    options = { num_trees: 5, num_burn_in: 5, num_samples: 10, num_chains: 1, seed: 1 }
    refused = ->(pattern, &call) { assert_match pattern, assert_raises(ArgumentError, &call).message }
    refused.call(/levels/) { BartMachine.k_fold_cv(X, TestExtended::Y, ordinal_link: "cloglog", **options) }
    refused.call(/ordinal/) { BartMachine.k_fold_cv(X, Y, levels: LEVELS, classification: true, **options) }
    refused.call(/nu and q/) { BartMachine.k_fold_cv(X, Y, { nu: [3] }, levels: LEVELS, **options) }
    refused.call(/for ordinal responses/) { BartMachine.k_fold_cv(X, TestExtended::Y, loss_function: "rps", **options) }
    refused.call(/k has no effect/) { BartMachine.bart_machine_cv(X, Y, levels: LEVELS, ordinal_link: "cloglog", k_cvs: [1, 2], **options.except(:num_trees)) }
    refused.call(/ordinal/) { BartMachine.bart_machine_extended(X, TestExtended::Y, linear_covariates: ["x2"], **options).pd_plot(X, "x1", [0.5]) }
  end
end
