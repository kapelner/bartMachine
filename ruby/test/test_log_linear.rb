require_relative "helper"
require_relative "test_studies"

# The log-linear models (Murray 2021): counts (bart_machine_count) and the multiclass method "logit", against what R gives (bindings/reference/log_linear,
# make_log_linear_reference.R): the bytes of the files, every number with == and R's texts.
class TestLogLinear < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "log_linear")
  SETTINGS = { num_trees: 10, num_burn_in: 50, num_samples: 100, num_chains: 2, seed: 7 }.freeze
  header, *lines = File.readlines(File.join(FOLDER, "data.csv"), chomp: true).map { |line| line.split(",", -1) }
  DATA = header.zip(lines.transpose).to_h
  X = { "x1" => DATA["x1"].map { |v| Float(v) }, "x2" => DATA["x2"].map { |v| Float(v) }, "g" => DATA["g"] }.freeze
  MISSING = X.merge("x2" => X["x2"].each_with_index.map { |v, i| (i % 3).zero? ? nil : v }).freeze
  EXPOSURE, POISSON, NB = %w[exposure y_poisson y_nb].map { |name| DATA[name].map { |v| Float(v) } }
  CASES = {
    "poisson" => [X, POISSON, { exposure: EXPOSURE }],
    "negative_binomial" => [X, NB, { family: :negative_binomial, exposure: EXPOSURE, prior_sd: 0.7, dispersion_prior: [4, 2], conf_level: 0.9 }],
    "poisson_missing" => [MISSING, POISSON, { use_missing_data: true, missing_indicators: true, k: 3, cov_prior_vec: [1, 2, 1, 1, 1, 1], interaction_constraints: [["x1"], %w[x2 g]] }]
  }.freeze
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  MULTI_X = TestStudies::MULTI_X
  MULTI_Y = TestStudies::MULTI_Y

  def numbers(name)
    File.readlines(File.join(FOLDER, "#{name}.txt"), chomp: true).map { |line| line.split(" ") }.to_h { |key, *v| [key, v.map { |n| n == "nan" ? Float::NAN : Float(n) }] }
  end

  # column-major, as the engine orders the numbers: a matrix is an Array of rows
  def flat(value)
    return [value] unless value.is_a?(Array)
    return value unless value.first.is_a?(Array)

    value.first.first.is_a?(Array) ? value.first.first.each_index.flat_map { |k| flat(value.map { |row| row.map { |cell| cell[k] } }) } : value.transpose.flatten
  end

  def same(want, prefix, got)
    names = want.keys.select { |name| name.start_with?(prefix) }
    refute_empty names
    names.each { |name| assert_equal want[name].map(&:to_s), flat(got.fetch(name.delete_prefix(prefix))).map { |v| v.to_f.to_s }, name }
  end

  def same_text(name, text) = assert_equal(TEXTS.fetch(name).rstrip, text.gsub(/built in [0-9.]+ secs/, "built in <time> secs").rstrip, name)

  def first(x, rows = 10) = x.transform_values { |v| v.first(rows) }

  def refused(pattern, error = ArgumentError, &block) = assert_match(pattern, assert_raises(error, &block).message)

  CASES.each do |name, (x, y, given)|
    define_method("test_#{name}_is_rs") do
      want = numbers(name)
      path = File.join(FOLDER, "#{name}.bart")
      fits = [1, 4].map { |threads| BartMachine.bart_machine_count(x, y, **SETTINGS, **given, num_threads: threads) }
      loaded = BartMachine.bart_machine_load(path)
      same_text("#{name}.loaded", loaded.summary)
      assert_empty loaded.fit_results
      fits.each do |model|
        same_text("#{name}.fit", model.summary)
        assert_equal name == "negative_binomial" ? ["dispersion_trace"] : [], model.fit_results.keys
        assert_equal want["dispersion_trace"], flat(model.fit_results["dispersion_trace"]) if name == "negative_binomial"
      end
      [*fits, loaded, Marshal.load(Marshal.dump(loaded))].each do |model|
        assert_instance_of BartMachine::CountModel, model
        assert_equal ["count", ["intensity"], File.binread(path)], [model.kind, model.roles, model.to_bytes]
        assert_equal name == "negative_binomial" ? "negative_binomial" : "poisson", model.family
        same(want, "expected.", model.predict(first(x), exposure: given[:exposure]&.first(10), keep_draws: true, num_threads: THREADS))
        rates = model.predict(first(x), conf_level: 0.8)
        refute_includes rates, "mean_draws"
        same(want, "rates.", rates)
        s = model.summary_values
        same(want, "summary.", s.merge("n" => s["num_rows"]))
        assert_equal want.fetch("dispersion", []), s["dispersion"]
      end
    end
  end

  def test_one_exposure_stands_for_all_rows
    model = BartMachine.bart_machine_load(File.join(FOLDER, "poisson.bart"))
    assert_equal model.predict(first(X), exposure: [10] * 10), model.predict(first(X), exposure: 10)
    refused(/positive/) { model.predict(first(X), exposure: 0) }
    refused(/per row/) { model.predict(first(X), exposure: [1, 2]) }
    refused(/no column/) { model.predict({ "x1" => [0.1] }) }
    refused(/count model/) { BartMachine::HurdleModel.from_bytes(model.to_bytes) }
  end

  def test_wrong_input_to_a_count_model_is_an_error
    fit = ->(y: POISSON, x: X, **more) { BartMachine.bart_machine_count(x, y, **SETTINGS, num_threads: 1, **more) }
    refused(/whole numbers/) { fit.call(y: POISSON.map { |v| v + 0.5 }) }
    refused(/not negative/) { fit.call(y: POISSON.map(&:-@)) }
    refused(/All counts are 0/) { fit.call(y: [0] * 80) }
    refused(/per row/) { fit.call(y: POISSON.drop(1)) }
    refused(/exposure must be positive/) { fit.call(exposure: EXPOSURE.map(&:-@)) }
    refused(/exposure must have a value per row/) { fit.call(exposure: EXPOSURE.drop(1)) }
    refused(/family/) { fit.call(family: "binomial") }
    refused(/prior_sd/) { fit.call(prior_sd: 0) }
    refused(/dispersion_prior/) { fit.call(dispersion_prior: [0, 3]) }
    refused(/dispersion_prior/) { fit.call(dispersion_prior: [1]) }
    refused(/does not support sample_k/) { fit.call(sample_k: true) }
    refused(/does not support num_warm_start/) { fit.call(num_warm_start: 5) }
    refused(/does not support dispersed_starts/) { fit.call(dispersed_starts: true) }
    refused(/error variance/) { fit.call(q: 0.99) }
    refused(/missing/) { fit.call(x: MISSING) }
    assert_raises(BartMachine::Interrupted) { fit.call(progress: ->(_) { false }) }
  end

  def test_logit_is_rs
    want = numbers("logit")
    path = File.join(FOLDER, "logit.bart")
    model = nil
    out, = capture_io { model = BartMachine.bart_machine(MULTI_X, MULTI_Y, multiclass_method: "logit", verbose: true, num_threads: 1, **SETTINGS) }
    same_text("logit.messages", out)
    fits = [model, BartMachine.bart_machine_multiclass(MULTI_X, MULTI_Y, multiclass_method: :logit, num_threads: 4, **SETTINGS)]
    loaded = BartMachine.bart_machine_load(path)
    same_text("logit.loaded", loaded.summary)
    fits.each do |m|
      same_text("logit.fit", m.summary)
      same(want, "fit.", m.fit_results)
      d = m.bart_machine_convergence_diagnostics(MULTI_X, num_rows: 5)
      same_text("logit.convergence", d.to_s)
      %w[rhat ess_bulk ess_tail].each { |what| assert_equal want["convergence.#{what}"].map(&:to_s), d[what].map { |v| v.nil? ? "NaN" : v.to_s } }
    end
    [*fits, loaded].each do |m|
      assert_equal ["logit", "multiclass_logit", File.binread(path)], [m.method_name, m.kind, m.to_bytes]
      assert_nil m.reference_class
      assert_equal want["probabilities.mean"], flat(m.predict(first(MULTI_X)))
      assert_equal want["probabilities.draws"], flat(m.bart_machine_get_posterior(first(MULTI_X)))
      assert_equal want["credible_intervals"], flat(m.calc_credible_intervals(first(MULTI_X)))
      { "importance" => "splits", "importance_trees" => "trees" }.each do |name, type|
        got = m.investigate_var_importance(type: type)
        assert_equal [want["#{name}.by_forest"], want["#{name}.mean"], %w[hi lo mid]], [flat(got.by_forest), got.mean.values, got.forests]
      end
      assert_equal want["pd.draws"], flat(m.pd_plot(MULTI_X, "x1", want["pd.values"], plot: false).averages)
      same(want, "errors.", m.summary_values(new_data: MULTI_X, new_y: MULTI_Y.reverse))
    end
    t = BartMachine.cov_importance_test(MULTI_X, MULTI_Y, "g", num_permutations: 7, multiclass_method: "logit", num_threads: THREADS, **SETTINGS)
    assert_equal [want["test_g.fit"], want["test_g.permuted_fits"], want["test_g.p_value"]], [[t.fit], t.permuted_fits, [t.p_value]]
  end

  def test_cross_validation_of_logit_is_rs
    want = numbers("logit")
    options = { multiclass_method: "logit", num_threads: THREADS, **SETTINGS.except(:num_trees) }
    cv = nil
    out, = capture_io do
      cv = BartMachine.bart_machine_cv(MULTI_X, MULTI_Y, num_trees_cvs: [5, 10], k_folds: 3, folds_vec: want["cv.folds"].map { |f| f.to_i - 1 }, verbose: true, **options)
    end
    assert out.start_with?(TEXTS["logit.cv"].rstrip), out
    assert_equal ["logit", [1, 2, 3.5]], [cv.model.method_name, cv.cv_stats["k"].uniq.sort]
    same(want, "cv.", cv.cv_stats.to_h.merge("folds" => cv.folds.map { |f| f + 1 }, "mean" => cv.model.predict(first(MULTI_X))))
    { sample_k: true, num_warm_start: 5, dispersed_starts: true }.each do |name, value|
      refused(/does not support #{name}/) { BartMachine.bart_machine(MULTI_X, MULTI_Y, **options, name => value) }
      refused(/does not support #{name}/) { BartMachine.bart_machine_cv(MULTI_X, MULTI_Y, num_trees_cvs: [5], **options, name => value) }
    end
    refused(/only/) { BartMachine.bart_machine(MULTI_X, MULTI_Y, reference_class: "lo", **options) }
    refused(/only/) { BartMachine.bart_machine(MULTI_X, MULTI_Y, class_order: %w[lo hi], **options) }
  end
end
