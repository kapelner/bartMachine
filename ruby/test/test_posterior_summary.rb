require_relative "helper"
require_relative "test_extended"

# summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R): every number with ==, and R's two warnings
class TestPosteriorSummary < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "posterior_summary")
  WANT = File.readlines(File.join(FOLDER, "numbers.txt"), chomp: true).to_h { |line| [line.split(" ").first, line.split(" ").drop(1).map { |v| Float(v) }] }
  WARNINGS = File.readlines(File.join(FOLDER, "warnings.txt"), chomp: true)
  X, Y, OPTIONS, DATA = %i[X Y OPTIONS DATA].map { |name| TestExtended.const_get(name) }
  VIA = %w[mean median mode].freeze
  NO = "is for regression: the predictions of this model are the posterior means of class probabilities".freeze

  def same(name, actual) = assert_equal(WANT.fetch(name), [actual].flatten, name)

  def load(*path) = BartMachine.bart_machine_load(File.join(Reference::FOLDER, *path))

  # The value of the block, which warns of this text only ("": of nothing)
  def told(warning)
    value = nil
    _, err = capture_io { value = yield }
    assert_equal warning, err.strip
    value
  end

  def test_a_plain_model
    ref, model = REFERENCES["regression"], load("regression", "model.bart")
    VIA.each do |via|
      same("regression.#{via}", model.predict(ref.x, summarize_posterior_via: via))
      test = model.bart_predict_for_test_data(ref.x, ref.y.reverse, summarize_posterior_via: via.to_sym)
      %w[L1_err L2_err rmse].each { |what| same("test.#{via}.#{what}", test[what]) }
    end
    assert_includes assert_raises(ArgumentError) { model.predict(ref.x, summarize_posterior_via: "average") }.message, "must be mean, median or mode"
  end

  def test_models_with_additions
    { "upper" => %w[quantile upper.bart], "heteroskedastic" => %w[extended heteroskedastic.bart], "of_log" => %w[extended of_log.bart],
      "unreliable" => %w[posterior_summary unreliable.bart] }.each do |name, path|
      model = load(*path)
      VIA.each do |via|
        r = told(name == "unreliable" && via == "mean" ? WARNINGS[0] : "") { model.predict(X, summarize_posterior_via: via, verbose: true) }
        same("#{name}.#{via}", r["y_hat"])
        same("#{name}.mean", r["mean"])
        same("unreliable_means", r["unreliable_means"]) if name == "unreliable" && via == "mean"
        next unless name == "upper"

        test = model.bart_predict_for_test_data(X, Y.reverse, summarize_posterior_via: via)
        %w[check_loss PseudoR1 share_below].each { |what| same("test_upper.#{via}.#{what}", test[what]) }
      end
      next unless %w[of_log unreliable].include?(name) # the held-out RMSE is that of the means

      time = DATA["time"].map { |v| Float(v) }
      warning, count = name == "unreliable" ? [WARNINGS[0], WANT["unreliable_means"][0]] : ["", 0]
      assert_equal count, told(warning) { model.summary_values(new_data: X, new_y: time, verbose: true) }["unreliable_means"]
      told(warning) { model.summary(new_data: X, new_y: time, verbose: true) }
      told("") { model.summary(new_data: X, new_y: time) }
      told(warning) { BartMachine::Plots.plot_y_vs_yhat(model, X, time, verbose: true) }
    end
    assert_includes assert_raises(ArgumentError) { load("extended", "ordinal.bart").predict(X, summarize_posterior_via: "mode") }.message, NO
  end

  def test_k_fold_cv
    folds, time = Y.each_index.map { |i| i % 3 }, DATA["time"].map { |v| Float(v) }
    noise, log = { heteroskedastic: true, num_variance_trees: 5 }, { response_transform: "log" }
    { "cv" => [Y, {}], "cv_hetero" => [Y, noise], "cv_log" => [time, log], "cv_unreliable" => [time, { **log, **noise, variance_prior_sd: 10 }] }.each do |name, (y, given)|
      VIA.each do |via|
        cv = told(name == "cv_unreliable" && via == "mean" ? WARNINGS[1] : "") do
          BartMachine.k_fold_cv(X, y, k_folds: 3, folds_vec: folds, summarize_posterior_via: via, verbose: true, **given, **OPTIONS)
        end
        same("#{name}.#{via}.y_hat", cv.predictions)
        %w[L1_err L2_err rmse PseudoRsq].each { |what| same("#{name}.#{via}.#{what}", cv.errors[what]) }
      end
    end
    classes = Y.map { |v| v > 1 ? "a" : "b" }
    assert_includes assert_raises(ArgumentError) { BartMachine.k_fold_cv(X, classes, summarize_posterior_via: "median", **OPTIONS) }.message, NO
  end
end
