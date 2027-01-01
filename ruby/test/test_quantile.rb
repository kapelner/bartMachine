require_relative "helper"
require_relative "test_extended"

# Quantile models against bindings/reference/quantile (what R gives, make_quantile_reference.R): the same files, numbers with ==, texts line for line with the build
# time masked
class TestQuantile < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "quantile")
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  X, Y, NEW, NEW_GROUP, OPTIONS, DATA = %i[X Y NEW NEW_GROUP OPTIONS DATA].map { |name| TestExtended.const_get(name) }
  MODELS = { "upper" => { quantile: 0.8 }, "upper_k2" => { quantile: 0.8, k: 2 }, "mixed" => { quantile: 0.3, linear_covariates: ["x2"], random_intercepts: "g" } }.freeze
  ERRORS = %w[check_loss PseudoR1 share_below].freeze

  def numbers(name)
    File.readlines(File.join(FOLDER, "#{name}.txt"), chomp: true).to_h do |line|
      what, *values = line.split(" ")
      [what, values.map { |v| v == "nan" ? Float::NAN : Float(v) }]
    end
  end

  def same(want, name, actual)
    actual = [actual].flatten if actual.is_a?(Numeric)
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    assert_equal want.fetch(name).size, actual.size, name
    want[name].zip(actual) { |a, b| assert a == b || (a.nan? && b.nan?), "#{name}: #{a} #{b}" }
  end

  MODELS.each do |name, given|
    define_method("test_#{name}_is_rs") do
      want = numbers(name)
      file = File.join(FOLDER, "#{name}.bart")
      one, model = [1, 2].map { |threads| BartMachine.bart_machine_extended(X, Y, num_threads: threads, **given, **OPTIONS) }
      bytes = File.binread(file)
      assert_equal [bytes, bytes], [one.to_bytes, model.to_bytes]
      assert_equal bytes, BartMachine.bart_machine(X, Y, **given, **OPTIONS).to_bytes unless name == "mixed"
      loaded = BartMachine.bart_machine_load(file)
      assert_equal bytes, loaded.to_bytes
      { "fit" => model, "loaded" => loaded }.each do |state, m|
        assert_instance_of BartMachine::ExtendedModel, m
        assert_equal ["quantile", given[:quantile]], [m.kind, m.quantile]
        predicted = m.predict(name == "mixed" ? NEW_GROUP : NEW, keep_draws: true, num_threads: 2)
        assert_equal predicted["mean"], predicted.delete("y_hat")
        assert_equal %w[draws lower mean upper], predicted.keys.sort
        predicted.merge!(m.get_linear_part) if name == "mixed"
        predicted.each { |key, values| same(want, key, values) }
        same(want, "sigsqs", m.trees.get_sigsqs)
        assert_equal TEXTS["#{name}.#{state}"], m.summary.gsub(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,")
        test = m.bart_predict_for_test_data(X, Y.reverse)
        assert_equal ["y_hat", "e", *ERRORS], test.keys
        test.each { |key, values| same(want, "test.#{key}", values) }
        values, glance = m.summary_values, m.glance
        refute(values.key?("rmse") || values.key?("normality_p_val"))
        ["quantile", "prior_k", "sigsq_mean", *(state == "fit" ? [*ERRORS, "rhat", "sig_sq_est"] : [])].each { |key| same(want, "summary.#{key}", values[key]) }
        ["sigma", "rmse", "r.squared", "quantile", *(state == "fit" ? ["rhat", "check_loss", "pseudo.r1"] : [])].each { |key| same(want, "glance.#{key}", glance[key]) }
        [-> { m.trees.calc_prediction_intervals(X) }, -> { m.check_assumption_error_normality(plot: false) }, -> { m.summary(new_data: X, new_y: Y) }].each do |refused|
          assert_includes assert_raises(ArgumentError, &refused).message, "does not support quantile models (this one was built with quantile = #{given[:quantile]})"
        end
      end
      same(want, "summary.check_loss", model.fit_results["check_loss"])
    end
  end

  def test_k_fold_cv_gives_the_check_loss
    want, folds = numbers("cv"), Array.new(Y.size) { |i| i % 3 }
    { "upper" => {}, "upper_k2" => { k: 2 } }.each do |name, given|
      cv = BartMachine.k_fold_cv(X, Y, k_folds: 3, folds_vec: folds, quantile: 0.8, **given, **OPTIONS)
      same(want, "#{name}.y_hat", cv.predictions)
      assert_equal ERRORS, cv.errors.keys
      ERRORS.each { |key| same(want, "#{name}.#{key}", cv.errors[key]) }
      assert_equal cv.errors["check_loss"], cv.oos_error
    end
  end

  def test_the_default_of_k_and_what_is_refused
    file = ->(**o) { BartMachine.bart_machine(X, Y, **o, **OPTIONS).to_bytes }
    assert_equal file.call(quantile: 0.8), file.call(quantile: 0.8, k: 5)
    assert_equal file.call(quantile: 0.8), file.call(quantile: 0.8, k: nil)
    refute_equal file.call(quantile: 0.8), file.call(quantile: 0.8, k: 2)
    assert_equal file.call, file.call(k: 2)
    assert_equal file.call, file.call(quantile: nil)

    refused = lambda do |message, y = Y, how: :bart_machine_extended, **o|
      assert_match message, assert_raises(ArgumentError) { BartMachine.public_send(how, X, y, **{ quantile: 0.5, **OPTIONS, **o }) }.message
    end
    [0, 1, -0.1, 1.1, Float::NAN].each { |p| %i[bart_machine k_fold_cv].each { |how| refused.call(/strictly between 0 and 1/, how: how, quantile: p) } }
    refused.call(/censored/, censored: DATA["event"].map(&:zero?))
    refused.call(/censored/, y_upper: Y.map { |v| v + 1 })
    refused.call(/heteroskedastic/, heteroskedastic: true)
    refused.call(/exp\(\) of the predictions/, response_transform: "log")
    refused.call(/num_warm_start/, num_warm_start: 2)
    refused.call(/must be numeric/, Y.map { |v| v > 1 ? "a" : "b" })
    refused.call(/check loss/, how: :bart_machine_cv, k_folds: 2)
    refused.call(/quantile models/, how: :cov_importance_test, num_permutations: 2)
    refused.call(/quantile models/, how: :bart_machine_arr)
    plain = BartMachine.bart_machine_extended(X, Y, linear_covariates: ["x2"], **OPTIONS)
    assert_nil plain.quantile
    assert_match(/for quantile models/, assert_raises(ArgumentError) { plain.bart_predict_for_test_data(X, Y) }.message)
  end
end
