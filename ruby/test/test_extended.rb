require_relative "helper"
require "digest"
require "tempfile"

# The models whose sampler does more than the trees, and Bayesian causal forests, against bindings/reference/extended (what R gives,
# make_extended_reference.R): the same files, numbers with ==, texts line for line with the build time masked
class TestExtended < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "extended")
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  header, *lines = File.readlines(File.join(Reference::FOLDER, "wrappers", "data.csv"), chomp: true).map { |line| line.split(",") }
  DATA = header.zip(lines.transpose).to_h { |name, v| [name, name == "g" ? v : v.map { |f| Float(f) }] }
  X = DATA.slice("x1", "x2", "g").freeze
  Y = DATA["y"]
  N = Y.size
  NEW = X.transform_values { |v| v.first(9) + v.first(1) }.freeze # a tenth row like the first,
  NEW_GROUP = NEW.merge("g" => X["g"].first(9) + ["d"]).freeze # but of a new group where g is one
  NINE = X.transform_values { |v| v.first(9) }.freeze
  OPTIONS = { num_trees: 10, num_burn_in: 50, num_samples: 100, num_chains: 2, seed: 7 }.freeze
  LEVELS = Y.map { |v| v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high" }
  LOG_TIME = File.read(File.join(FOLDER, "censored_response.txt")).split.drop(1).map { |v| Float(v) }.freeze

  MODELS = {
    "mixed" => ["random_intercepts", ->(**o) { BartMachine.bart_machine_extended(X, Y, linear_covariates: ["x2"], random_intercepts: "g", **o) }],
    "mixed_class" => ["random_intercepts", ->(**o) { BartMachine.bart_machine_extended(X, DATA["event"].map(&:to_i), classification: true, random_intercepts: :g, **o) }],
    "censored" => ["censored", ->(**o) { BartMachine.bart_machine_extended(X, LOG_TIME, censored: DATA["event"].map(&:zero?), **o) }],
    "interval" => ["linear_part", lambda do |**o|
      BartMachine.bart_machine_extended(X, Y, linear_covariates: ["x2"], y_upper: Y.each_with_index.map { |v, i| i % 3 == 0 ? v + 0.5 : v }, **o)
    end],
    "ordinal" => ["ordinal", ->(**o) { BartMachine.bart_machine_ordinal(X, LEVELS, %w[low mid high], linear_covariates: ["x2"], **o) }],
    "ordinal_cloglog" => ["ordinal", ->(**o) { BartMachine.bart_machine_ordinal(X, LEVELS, %w[low mid high], ordinal_link: "cloglog", **o) }],
    "heteroskedastic" => ["heteroskedastic", ->(**o) { BartMachine.bart_machine_extended(X, Y, heteroskedastic: true, num_variance_trees: 5, **o) }],
    "heteroskedastic_prior" => ["heteroskedastic", lambda do |**o|
      BartMachine.bart_machine_extended(X, Y, heteroskedastic: true, num_variance_trees: 5, variance_prior_sd: 0.5, **o)
    end],
    "of_log" => ["log_response", ->(**o) { BartMachine.bart_machine(X, DATA["time"], response_transform: "log", **o) }],
    "of_log_mixed" => ["log_response", lambda do |**o|
      BartMachine.bart_machine_extended(X, DATA["time"], response_transform: :log, linear_covariates: ["x2"], random_intercepts: "g", heteroskedastic: true,
                                                         num_variance_trees: 5, **o)
    end]
  }.freeze

  def self.numbers(name)
    File.readlines(File.join(FOLDER, "#{name}.txt"), chomp: true).to_h do |line|
      what, *values = line.split(" ")
      [what, values.map { |v| { "nan" => Float::NAN, "inf" => Float::INFINITY, "-inf" => -Float::INFINITY }[v.downcase] || Float(v) }]
    end
  end

  def same(want, name, actual)
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    assert_equal want.fetch(name).size, actual.size, name
    want[name].zip(actual) { |a, b| assert a == b || (a.nan? && b.nan?), "#{name}: #{a} #{b}" }
  end

  def same_text(name, text) = assert_equal(TEXTS.fetch(name).chomp, text.gsub(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,").chomp, name)

  def test_one_linear_covariate_needs_no_array
    one, several = ["x2", ["x2"]].map { |names| BartMachine.bart_machine_extended(X, Y, linear_covariates: names, num_trees: 5, num_burn_in: 5, num_samples: 5, num_chains: 1, seed: 1) }
    assert_equal several.to_bytes, one.to_bytes
  end

  def test_the_prior_of_the_variance_forest
    fit = ->(sd) { BartMachine.bart_machine_extended(X, Y, heteroskedastic: true, num_variance_trees: 5, variance_prior_sd: sd, **OPTIONS) }
    same = fit.call(1.5)
    assert_equal File.binread(File.join(FOLDER, "heteroskedastic.bart")), same.to_bytes
    refute same.summary_values.key?("variance_prior_sd")
    assert_equal 0.5, fit.call(0.5).summary_values["variance_prior_sd"]
    noise, glance = %w[noise_sd_min noise_sd_median noise_sd_max], same.glance # the numbers are checked against R's with the summaries
    assert same.summary_values["sigsq_mean"].nan? && glance["sigma"].nan?
    assert_equal same.summary_values.values_at(*noise), glance.values_at(*noise)
    sds = same.bart_machine_get_sd_posterior(X).map { |draws| draws.sum / draws.size }
    assert_in_epsilon sds.min, glance["noise_sd_min"], 1e-12
    assert_in_epsilon sds.max, glance["noise_sd_max"], 1e-12
    loaded = BartMachine.from_bytes(same.to_bytes)
    assert loaded.glance.values_at(*noise).all?(&:nan?)
    [0, 0.001, 11, Float::NAN].each { |wrong| assert_match(/between 0.01 and 10/, assert_raises(ArgumentError) { fit.call(wrong) }.message) }
    few = { num_burn_in: 5, num_samples: 10, num_chains: 1, seed: 1, variance_prior_sd: 0.5 }
    [-> { BartMachine.bart_machine_extended(X, Y, random_intercepts: "g", **few) }, -> { BartMachine.k_fold_cv(X, Y, **few) },
     -> { BartMachine.bart_machine_cv(X, Y, num_trees_cvs: [5], k_cvs: [2], **few) }].each do |call|
      assert_match(/needs heteroskedastic/, assert_raises(ArgumentError) { call.call }.message)
    end
  end

  MODELS.each do |name, (kind, fit)|
    define_method("test_#{name}_is_rs") do
      want = TestExtended.numbers(name)
      bytes = File.binread(File.join(FOLDER, "#{name}.bart"))
      shares = []
      one, model = [1, 2].map { |threads| fit.call(num_threads: threads, progress: ->(s) { shares << s }, **OPTIONS) }
      assert_equal [bytes, bytes], [one.to_bytes, model.to_bytes]
      assert(shares.all? { |s| s.between?(0, 1) })
      loaded = BartMachine.bart_machine_load(File.join(FOLDER, "#{name}.bart"))
      assert_equal bytes, loaded.to_bytes
      { "fit" => model, "loaded" => loaded }.each do |state, m|
        assert_instance_of BartMachine::ExtendedModel, m
        assert_equal name.start_with?("of_log"), m.log_response?
        assert_equal [kind, 100, X.keys.sort], [m.kind, m.num_samples, m.columns.keys.sort]
        seen = compare(m, want, m.random_intercepts ? NEW_GROUP : NEW)
        same_text("#{name}.#{state}", m.summary)
        assert_equal m.summary, m.to_s
        assert_empty want.keys - seen
        # the trees alone, without the columns of the other parts
        assert_equal 3 - m.linear_covariates.size - (m.random_intercepts ? 1 : 0), m.trees.columns.size
        assert_operator m.trees.get_var_counts_over_chain.flatten.sum, :>, 0
        assert_equal ["", ""], capture_io { m.predict(NEW, verbose: true) }
        assert_match(/extra/, capture_io { m.predict(NEW.merge("extra" => [1] * 10), verbose: true) }[1])
      end
      assert_empty loaded.fit_results
      in_sample = model.predict(X)["mean"]
      unless model.log_response? # there it is on the scale of log(y)
        model.fit_results["in_sample_mean"].zip(in_sample) { |a, b| assert_in_delta a, b, 1e-12 * a.abs }
      end
      copy = Marshal.load(Marshal.dump(model))
      assert_equal [bytes, model.classes], [copy.to_bytes, copy.classes]
      assert_raises(BartMachine::Interrupted) { fit.call(progress: ->(_) { false }, **OPTIONS) }
    end
  end

  # Compares what the model gives with the lines of the reference, and returns their names
  def compare(model, want, rows)
    predictions = model.predict(rows, keep_draws: true)
    predictions.each { |what, values| same(want, what, values) if want.key?(what) }
    refute model.predict(rows).key?("draws")
    seen = predictions.keys
    if want.key?("beta") || want.key?("tau_sq")
      part = model.get_linear_part
      assert_equal %w[beta random_intercepts tau_sq] & want.keys, part.keys.sort
      part.each { |what, values| same(want, what, values) }
      seen += part.keys
    else
      assert_match(/neither/, assert_raises(ArgumentError) { model.get_linear_part }.message)
    end
    if model.heteroskedastic?
      same(want, "sd_draws", model.bart_machine_get_sd_posterior(rows))
    else
      assert_equal "This model was not built with heteroskedastic: true.", assert_raises(ArgumentError) { model.bart_machine_get_sd_posterior(rows) }.message
    end
    if model.ordinal?
      same(want, "cutpoints", model.get_cutpoints)
      seen << "cutpoints"
      assert_equal want["class"].map { |k| %w[low mid high][k.to_i] }, model.predict_class(rows)
    else
      assert_match(/ordinal/, assert_raises(ArgumentError) { model.get_cutpoints }.message)
    end
    if want.keys.any? { |what| what.start_with?("aft.") }
      curves = model.bart_machine_aft_survival(rows, [0.5, 1, 2], keep_draws: true)
      aft = want.keys.select { |what| what.start_with?("aft.") }
      aft.each { |what| same(want, what, curves[what.delete_prefix("aft.")]) }
      seen += aft
    end
    seen
  end

  PRINTED = File.read(File.join(FOLDER, "convergence_messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }

  def same_diagnostics(name, diagnostics, max_rows_shown = 10)
    want = TestExtended.numbers("convergence").select { |what, _| what.start_with?("#{name}.") }
    assert_equal want.keys, diagnostics.results.keys.map { |what| "#{name}.#{what}" }
    diagnostics.results.each do |what, values|
      # R's (and the reference's) indexes are from 1, the package's from 0
      same(want, "#{name}.#{what}", %w[row rows chains_f].include?(what) ? values.map { |v| v + 1 } : values)
    end
    assert_equal PRINTED.fetch(name), diagnostics.text(max_rows_shown: max_rows_shown), name
  end

  # f(x) of the whole model, as R's (convergence.txt)
  def test_convergence_diagnostics
    MODELS.each do |name, (_, fit)|
      model = fit.call(num_threads: 2, **OPTIONS)
      same_diagnostics(name, model.bart_machine_convergence_diagnostics(X, num_threads: 2))
      if name == "mixed"
        few = model.bart_machine_convergence_diagnostics(X, rows: [4, 0, 59, 21, 36], rhat_threshold: 1.05, geweke_frac1: 0.2, geweke_frac2: 0.4, geweke_z_threshold: 1)
        same_diagnostics("mixed_rows", few, 1)
        assert_match(/training data/, assert_raises(ArgumentError) { model.bart_machine_convergence_diagnostics(rows: [1]) }.message)
        assert_raises(ArgumentError) { model.bart_machine_convergence_diagnostics(X.slice("x1", "g")) }
      end
      next unless %w[mixed ordinal of_log].include?(name)

      same_diagnostics("#{name}_loaded", BartMachine.bart_machine_load(File.join(FOLDER, "#{name}.bart")).bart_machine_convergence_diagnostics)
    end
  end

  def test_models_of_log_y
    want = TestExtended.numbers("of_log_cv")
    time = DATA["time"]
    folds = Array.new(N) { |i| i % 3 }
    cv = BartMachine.k_fold_cv(X, time, k_folds: 3, folds_vec: folds, response_transform: "log", **OPTIONS)
    same(want, "cv.y_hat", cv.predictions)
    %w[L1_err L2_err rmse PseudoRsq].each { |what| same(want, "cv.#{what}", cv.errors[what]) }
    tuned = BartMachine.bart_machine_cv(X, time, num_trees_cvs: [5, 10], k_cvs: [2, 3], nu_q_cvs: [[3, 0.9]], k_folds: 3, folds_vec: folds,
                                                 response_transform: "log", **OPTIONS.except(:num_trees))
    same(want, "tuned.stats", tuned.cv_stats.values_at("k", "nu", "q", "num_trees", "oos_error", "alpha").flatten.map(&:to_f))
    assert_instance_of BartMachine::ExtendedModel, tuned.model
    assert_predicate tuned.model, :log_response?
    same(want, "tuned.mean", tuned.model.predict(NINE)["mean"])

    forest = { num_variance_trees: 5, k_folds: 3, folds_vec: folds, response_transform: "log" }
    cv = BartMachine.k_fold_cv(X, time, heteroskedastic: true, loss_function: "log_density", **forest, **OPTIONS)
    same(want, "cv_hetero.y_hat", cv.predictions)
    same(want, "cv_hetero.pointwise_log_density", cv.pointwise_log_density)
    %w[L1_err L2_err rmse PseudoRsq log_density].each { |what| same(want, "cv_hetero.#{what}", cv.errors[what]) }
    tuned = BartMachine.bart_machine_cv(X, time, num_trees_cvs: [5, 10], k_cvs: [2, 3], nu_q_cvs: [[3, 0.9]], heteroskedastic_cvs: [false, true], **forest,
                                                 **OPTIONS.except(:num_trees))
    same(want, "tuned_hetero.stats", tuned.cv_stats.values_at("k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic").flatten.map(&:to_f))
    assert_predicate tuned.model, :log_response?
    assert_equal tuned.cv_stats["heteroskedastic"][0] == 1, tuned.model.heteroskedastic?
    same(want, "tuned_hetero.mean", tuned.model.predict(NINE)["mean"])

    of_log = BartMachine.bart_machine(X, LOG_TIME, **OPTIONS)
    half = of_log.get_sigsqs.map { |s| s / 2 }
    by_hand = of_log.bart_machine_get_posterior(X).map { |row| row.zip(half).sum { |f, h| Math.exp(f + h) } / row.size }
    MODELS["of_log"][1].call(**OPTIONS).predict(X)["mean"].zip(by_hand) { |a, b| assert_in_delta a, b, 1e-10 * b }
    assert_instance_of BartMachine::Model, BartMachine.bart_machine(X, time, response_transform: "none", **OPTIONS)
    refusal = ->(y, **o) { assert_raises(ArgumentError) { BartMachine.bart_machine(X, y, **OPTIONS, **o) }.message }
    assert_match(/needs y > 0/, refusal.call(time.map { |t| t - time.min }, response_transform: "log"))
    assert_match(/for regression/, refusal.call(DATA["event"].map(&:to_s), response_transform: "log"))
    assert_match(/"none" or "log"/, refusal.call(time, response_transform: "sqrt"))
    censored = assert_raises(ArgumentError) { BartMachine.bart_machine_extended(X, time, censored: DATA["event"].map(&:zero?), response_transform: "log", **OPTIONS) }
    assert_match(/censored/, censored.message)
    refused = assert_raises(ArgumentError) { BartMachine.cov_importance_test(X, time, num_permutations: 2, response_transform: "log", **OPTIONS) }
    assert_match(/response_transform/, refused.message)
  end

  def test_what_the_models_hold
    model = BartMachine.bart_machine_extended(X, Y, linear_covariates: [:x2], random_intercepts: "g", **OPTIONS)
    assert_equal [["x2"], "g", %w[a b c], nil], [model.linear_covariates, model.random_intercepts, model.groups, model.classes]
    labels = DATA["event"].map { |e| e == 1 ? "yes" : "no" }
    model = BartMachine.bart_machine_extended(X, labels, random_intercepts: "g", **OPTIONS)
    assert_equal [%w[no yes], true], [model.classes, model.classification?]
    assert_equal %w[no yes], BartMachine.from_bytes(model.to_bytes).classes
    assert_equal(model.predict(X)["mean"].map { |p| p > 0.5 ? "yes" : "no" }, model.predict_class(X))
    rows = X["x1"].zip(X["x2"]) # rows without names, whose first column is linear
    unnamed = BartMachine.bart_machine_extended(rows, Y, linear_covariates: ["x1"], **OPTIONS)
    assert_equal unnamed.predict({ "x2" => X["x2"], "x1" => X["x1"] }), unnamed.predict(rows)
    numbers = BartMachine.bart_machine_ordinal(X, LEVELS.map { |l| %w[low mid high].index(l) + 1 }, [1, 2, 3], linear_covariates: ["x2"], **OPTIONS)
    assert_equal [1, 2, 3], numbers.classes
    assert_equal ["", ""], capture_io { BartMachine.bart_machine_extended(X, Y, heteroskedastic: true, **OPTIONS) }
  end

  def test_refusals
    refused = lambda do |words, y = Y, **given|
      assert_match words, assert_raises(ArgumentError) { BartMachine.bart_machine_extended(X, y, **given, **OPTIONS) }.message
    end
    refused.call(/none of the parts/)
    refused.call(/x9/, linear_covariates: ["x9"])
    refused.call(/numbers/, linear_covariates: ["g"])
    refused.call(/twice/, linear_covariates: %w[x1 x1])
    refused.call(/factor/, random_intercepts: "x1")
    refused.call(/below y/, y_upper: Y.map { |v| v - 1 })
    refused.call(/at least one predictor/, linear_covariates: %w[x1 x2], random_intercepts: "g")
    refused.call(/not both/, censored: [false] * N, y_upper: Y)
    refused.call(/per row/, censored: [true])
    assert_match(/every level/, assert_raises(ArgumentError) { BartMachine.bart_machine_ordinal(X, %w[a b] * (N / 2), %w[a b c], **OPTIONS) }.message)
    assert_match(/not one of the levels/, assert_raises(ArgumentError) { BartMachine.bart_machine_ordinal(X, LEVELS, %w[low mid], **OPTIONS) }.message)
    assert_match(/ordinal_link/, assert_raises(ArgumentError) { BartMachine.bart_machine_ordinal(X, LEVELS, %w[low mid high], ordinal_link: "logit", **OPTIONS) }.message)
    ordinal = BartMachine.bart_machine_load(File.join(FOLDER, "ordinal.bart"))
    assert_raises(ArgumentError) { ordinal.bart_machine_aft_survival(NEW, [1, 2]) }
    assert_raises(ArgumentError) { ordinal.predict([[1, 2, "a"]]) } # rows without names
    assert_raises(ArgumentError) { BartMachine.bart_machine_load(File.join(FOLDER, "ordinal.bart"), classes: %w[a b]) }
    assert_match(/another kind/, assert_raises(ArgumentError) { BartMachine::ExtendedModel.from_bytes(File.binread(File.join(FOLDER, "bcf_given.bart"))) }.message)
    assert_raises(ArgumentError) { BartMachine::BcfModel.from_bytes(File.binread(File.join(FOLDER, "ordinal.bart"))) }
    assert_match(/both values/, assert_raises(ArgumentError) { BartMachine.bart_machine_bcf(X, [1] * N, Y, **OPTIONS) }.message)
  end

  { "bcf" => nil, "bcf_given" => X["x1"].map { |v| 0.3 + (0.4 * v) } }.each do |name, scores|
    define_method("test_#{name}_is_rs") do
      want = TestExtended.numbers(name)
      shares = []
      fit = ->(**o) { BartMachine.bart_machine_bcf(X, DATA["treatment"], Y, propensity: scores, num_effect_trees: 5, **OPTIONS, **o) }
      one, model = [1, 2].map { |threads| fit.call(num_threads: threads, progress: ->(s) { shares << s }) }
      assert_equal one.to_bytes, model.to_bytes
      assert_equal shares.max, shares.last
      # the file of bcf is too large to keep: its MD5 sum
      if scores
        assert_equal File.binread(File.join(FOLDER, "#{name}.bart")), model.to_bytes
      else
        assert_equal TEXTS["bcf.md5"].chomp, Digest::MD5.hexdigest(model.to_bytes)
      end
      loaded = Tempfile.create("bcf") do |file|
        model.bart_machine_save(file.path)
        BartMachine.bart_machine_load(file.path)
      end
      assert_equal model.to_bytes, loaded.to_bytes
      seen = []
      { "fit" => model, "loaded" => loaded }.each do |state, m|
        assert_instance_of BartMachine::BcfModel, m
        assert_equal ["bcf", 100, 10, 5, scores.nil?, X.keys], [m.kind, m.num_samples, m.num_trees, m.num_effect_trees, m.estimated_propensity?, m.columns.keys]
        effects = m.bcf_effects(NINE, propensity: scores&.first(9), num_threads: 2)
        (effects.keys & want.keys).each { |what| same(want, what, effects[what]) }
        same(want, "ate_draws_training", m.summary_values["ate_draws"])
        assert_equal [[N], [DATA["treatment"].sum]], m.summary_values.values_at("num_units", "num_treated")
        same_text("#{name}.#{state}", m.summary)
        assert_equal m.summary, m.to_s
        assert_match(/extra/, capture_io { m.bcf_effects(NINE.merge("extra" => [1] * 9), propensity: scores&.first(9), verbose: true) }[1])
        seen |= (effects.keys & want.keys) + ["ate_draws_training"]
      end
      results = model.summary_values.merge(model.fit_results)
      want.keys.select { |what| what.start_with?("causal.") }.each { |what| same(want, what, results[what.delete_prefix("causal.")]) }
      same(want, "propensity", results["propensity"])
      assert_empty want.keys.grep_v(/\Acausal\./) - seen - ["propensity"]
      assert_equal results["estimates"].map(&:first), model.estimates["estimate"]
      assert_equal [nil, {}], [loaded.estimates, loaded.fit_results]
      assert_equal model.to_bytes, Marshal.load(Marshal.dump(model)).to_bytes
      assert_match(/propensity scores/, assert_raises(ArgumentError) { model.bcf_effects(NINE) }.message) if scores
      assert_raises(BartMachine::Interrupted) { fit.call(progress: ->(_) { false }) }
    end
  end

  def test_the_defaults_of_a_causal_forest
    defaults = BartMachine.default_bcf_options
    assert_equal [200, 500, 1000, 50, 0.25, 3.0, 2.0, true],
                 defaults.values_at(:num_trees, :num_burn_in, :num_samples, :num_effect_trees, :effect_alpha, :effect_beta, :effect_k, :impute)
    model = BartMachine.bart_machine_bcf(X, DATA["treatment"], Y, propensity: X["x1"], num_burn_in: 5, num_samples: 10, num_chains: 1)
    assert_equal [200, 50], [model.num_trees, model.num_effect_trees]
  end
end
