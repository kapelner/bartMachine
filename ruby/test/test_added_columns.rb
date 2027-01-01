require_relative "helper"

# Covariates that have the name of a column that the model adds, and the imputation of the covariates of a causal forest
class TestAddedColumns < Minitest::Test
  N = 80
  A = Array.new(N) { |i| (37 * i % N) / N.to_f }
  B = Array.new(N) { |i| (23 * i % 79) / 79.0 }
  G = A.map { |a| a < 0.4 ? "low" : a < 0.7 ? "mid" : "top" }
  TREATMENT = Array.new(N) { |i| (i % 3).zero? ? 1 : 0 }
  Y = Array.new(N) { |i| (2 * A[i]) + B[i] + (0.5 * TREATMENT[i]) + (0.1 * Math.sin(i)) }
  TIME = Array.new(N) { |i| 1 + (7 * i % 5) }
  EVENT = Array.new(N) { |i| (i % 4).zero? ? 0 : 1 }
  CAUSE = Array.new(N) { |i| i % 3 }
  HISTORIES = Array.new(N) { |i| i.even? ? [1, 2 + B[i]] : [] }
  END_TIME = [4] * N
  OPTIONS = { num_trees: 5, num_burn_in: 20, num_samples: 30, num_chains: 2, seed: 3, num_threads: 1 }.freeze

  def self.forest(x, **more) = BartMachine.bart_machine_bcf(x, TREATMENT, Y, num_effect_trees: 3, **OPTIONS, **more)

  # what fits x, the results that are compared, the name that the model adds
  KINDS = {
    "causal" => [->(x, **o) { BartMachine.bart_machine_causal(x, TREATMENT, Y, **OPTIONS, **o) }, ->(m, x) { m.predict(x)["cate_mean"] }, "treatment"],
    "survival" => [->(x, **o) { BartMachine.bart_machine_survival(x, TIME, EVENT, **OPTIONS, **o) }, ->(m, x) { m.predict(x)["survival_mean"] }, "time"],
    "competing_risks" => [->(x, **o) { BartMachine.bart_machine_competing_risks(x, TIME, CAUSE, **OPTIONS, **o) }, ->(m, x) { m.predict(x)["incidence_mean"] }, "time"],
    "recurrent" => [->(x, **o) { BartMachine.bart_machine_recurrent(x, HISTORIES, END_TIME, **OPTIONS, **o) },
                    ->(m, x) { m.predict(x, HISTORIES, END_TIME)["expected_mean"] }, "num_previous"],
    "bcf" => [->(x, **o) { forest(x, **o) }, ->(m, x) { m.bcf_effects(x)["cate_mean"] }, "propensity"]
  }.freeze

  # the value of the block and what it warns
  def warned
    value = nil
    text = capture_io { value = yield }[1]
    [value, text]
  end

  KINDS.each do |kind, (fit, predict, added)|
    define_method("test_a_covariate_with_the_name_of_an_added_column_of_#{kind}") do
      x = { added => A, "b" => B }
      model, warning = warned { fit.call(x) }
      assert_equal "The model adds a column \"#{added}\" of its own, so the covariate \"#{added}\" is called \"x_#{added}\" in the model (its trees and variable importances). " \
                   "New data keep the name \"#{added}\".\n", warning
      assert_equal [added, "b"], model.columns.keys
      other_x = { "x_#{added}" => A, "b" => B }
      other, none = warned { fit.call(other_x) }
      assert_empty none
      want = predict.call(other, other_x)
      assert_equal want, predict.call(model, x)
      loaded, none = warned { BartMachine.from_bytes(model.to_bytes) }
      assert_empty none
      assert_equal want, predict.call(loaded, x)
      build, none = warned { fit.call(x, wait: false) }
      assert_empty none
      waited, later = warned { build.bart_machine_wait }
      assert_equal warning, later
      assert_equal want, predict.call(waited, x)
    end
  end

  def test_in_interaction_constraints_the_name_is_the_covariate_and_the_number_the_added_column
    fit, predict, = KINDS["survival"]
    x = { "time" => A, "b" => B }
    other = { "x_time" => A, "b" => B }
    model, = warned { fit.call(x, interaction_constraints: [["time"], ["b", 2]]) }
    assert_equal predict.call(fit.call(other, interaction_constraints: [["x_time"], %w[b time]]), other), predict.call(model, x)
    assert_match(/no column 3/, assert_raises(ArgumentError) { fit.call(x, interaction_constraints: [[3]]) }.message)
  end

  WITH_MISSING = { "a" => A.each_with_index.map { |v, i| (i % 9).zero? ? nil : v }, "b" => B, "g" => G.each_with_index.map { |v, i| (i % 11).zero? ? nil : v } }.freeze

  def test_a_causal_forest_imputes_its_covariates
    model = TestAddedColumns.forest(WITH_MISSING)
    assert_match(/^missing values imputed: 9 of a, 8 of g$/, model.summary)
    whole = { "a" => [0.1, 0.9], "b" => [0.2, 0.3], "g" => %w[low top] }
    missing = { "a" => [nil, 0.9], "b" => [0.2, 0.3], "g" => ["low", nil] }
    [whole, missing].each { |data| assert(model.bcf_effects(data)["cate_mean"].all?(&:finite?)) }
    assert_match(/"b" has missing values here and had none/, assert_raises(ArgumentError) { model.bcf_effects(whole.merge("b" => [nil, 0.3])) }.message)
    assert(model.check_causal_assumptions(WITH_MISSING, plot: false, seed: 1).balance["mean_treated"].all?(&:finite?))
    loaded = BartMachine.from_bytes(model.to_bytes)
    assert_equal model.bcf_effects(whole)["cate_mean"], loaded.bcf_effects(whole)["cate_mean"]
    assert_match(/no models to impute them/, assert_raises(ArgumentError) { loaded.bcf_effects(missing) }.message)
  end

  def test_a_causal_forest_that_is_not_to_impute
    assert_match(/missing/, assert_raises(ArgumentError) { TestAddedColumns.forest(WITH_MISSING, impute: false) }.message)
    whole = { "a" => A, "b" => B, "g" => G }
    assert_equal TestAddedColumns.forest(whole).to_bytes, TestAddedColumns.forest(whole, impute: false).to_bytes
  end
end
