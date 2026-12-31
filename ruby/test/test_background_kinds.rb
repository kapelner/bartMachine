require_relative "helper"

# wait: false of the models that have several forests or fits, and of cross-validations (test_background.rb has the others), as R's test-background-models.R and
# test-background-cv.R
module BackgroundKinds
  LONG = 400_000 # far more draws than any test waits for
  N = 120
  random = Random.new(1)
  normal = -> { Math.sqrt(-2 * Math.log(1 - random.rand)) * Math.cos(2 * Math::PI * random.rand) }
  XK = %w[a b c].to_h { |name| [name, Array.new(N) { random.rand }] }.freeze
  YK = XK["a"].map { |a| 5 * a + 0.3 * normal.call }.freeze
  BINARY = YK.map { |v| v > 2.5 ? "high" : "low" }.freeze
  LEVELS = %w[a b c].freeze
  CLASSES = YK.map { |v| v + normal.call }.map { |v| v < 1.5 ? "a" : v < 3.5 ? "b" : "c" }.freeze
  VARYING = XK["a"].zip(XK["b"]).map { |a, b| 5 * a + normal.call * (b > 0.5 ? 3 : 0.1) }.freeze
  TREATMENT = XK["b"].map { |b| random.rand < 0.3 + 0.4 * b ? 1 : 0 }.freeze
  TIMES = Array.new(N) { random.rand(1..4) }.freeze
  EVENT = Array.new(N) { random.rand < 0.7 ? 1 : 0 }.freeze
  TYPES = Array.new(N) { |i| i % 3 }.freeze
  HISTORIES = TIMES.map { |t| t > 2 ? [1, 2] : [] }.freeze
  POSITIVE = YK.zip(CLASSES).map { |v, c| c == "a" ? 0 : v.abs + 0.1 }.freeze
  COUNTS = XK["a"].map { |a| (6 * a * random.rand).floor }.freeze
  SETTINGS = { num_trees: 8, num_burn_in: 20, seed: 3, num_threads: THREADS }.freeze

  KINDS = {
    **%w[sequential probit_independent probit logit].to_h { |m| [m, ->(**o) { BartMachine.bart_machine(XK, CLASSES, **SETTINGS, multiclass_method: m, **o) }] },
    "survival" => ->(**o) { BartMachine.bart_machine_survival(XK, TIMES, EVENT, **SETTINGS, **o) },
    "competing_risks" => ->(**o) { BartMachine.bart_machine_competing_risks(XK, TIMES, TYPES, **SETTINGS, **o) },
    "recurrent" => ->(**o) { BartMachine.bart_machine_recurrent(XK, HISTORIES, TIMES, **SETTINGS, **o) },
    "hurdle" => ->(**o) { BartMachine.bart_machine_hurdle(XK, POSITIVE, **SETTINGS, **o) },
    "count" => ->(**o) { BartMachine.bart_machine_count(XK, COUNTS, **SETTINGS, family: "negative_binomial", **o) },
    "causal_without_scores" => ->(**o) { BartMachine.bart_machine_causal(XK, TREATMENT, YK, **SETTINGS, propensity: false, **o) }
  }.freeze
  CAUSAL = {
    "causal" => ->(**o) { BartMachine.bart_machine_causal(XK, TREATMENT, YK, **SETTINGS, **o) },
    "bcf" => ->(**o) { BartMachine.bart_machine_bcf(XK, TREATMENT, YK, **SETTINGS, num_effect_trees: 5, **o) }
  }.freeze
  ALL = { **KINDS, **CAUSAL }.freeze

  def now = Process.clock_gettime(Process::CLOCK_MONOTONIC)

  def until_progress(build)
    give_up = now + 60
    sleep 0.01 until yield(build.bart_machine_progress(convergence: false)) || now > give_up
  end

  def stop_after_samples(build, num = 5)
    until_progress(build) { |at| at.num_samples_completed >= num }
    build.bart_machine_stop.bart_machine_wait
  end

  # In arrays, as assert_equal refuses nil. to_s: NaN is not equal to itself, and the text of a number has all of its bits
  def assert_same_model(expected, model)
    assert_instance_of expected.class, model
    assert expected.to_bytes == model.to_bytes, "the models differ"
    assert_equal expected.fit_results.to_s, model.fit_results.to_s if expected.respond_to?(:fit_results)
    assert_equal [expected.classes], [model.classes] if expected.respond_to?(:classes)
  end
end

class TestBackgroundKinds < Minitest::Test
  include BackgroundKinds

  [1, 2].each do |num_chains|
    ALL.each do |name, make|
      define_method("test_#{name}_with_#{num_chains}_chains_is_the_model_of_a_fit_that_waits") do
        build = make.call(num_samples: 31, num_chains: num_chains, wait: false)
        assert_instance_of BartMachine::BartMachineBuild, build
        model = build.bart_machine_wait
        assert_same model, build.bart_machine_wait
        assert_same_model make.call(num_samples: 31, num_chains: num_chains), model
        at = build.bart_machine_progress
        assert_equal [1.0, 31, true, false], [at.progress, at.num_samples_completed, at.done, at.stopped]
        assert_equal [nil, nil, nil], [at.convergence, at.sampling_error, at.cross_validated]
      end
    end

    KINDS.each do |name, make|
      define_method("test_#{name}_with_#{num_chains}_chains_when_stopped_is_that_of_a_shorter_run") do
        build = make.call(num_samples: LONG, num_chains: num_chains, wait: false)
        model = stop_after_samples(build)
        assert_includes 2...LONG, model.num_samples
        # a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
        shorter = (1..num_chains).map { |chains| make.call(num_samples: model.num_samples, num_chains: chains) }
        assert_same_model shorter.find { |m| m.to_bytes == model.to_bytes } || shorter.last, model
        assert build.bart_machine_progress.stopped
      end
    end
  end

  CAUSAL.each do |name, make|
    define_method("test_a_stopped_#{name}_model_has_all_of_its_propensity_scores") do
      # the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
      model = stop_after_samples(make.call(num_samples: name == "causal" ? 20_000 : LONG, num_chains: 1, wait: false))
      assert_operator model.num_samples, :>=, 5
      fitted = model.fit_results
      shorter = make.call(num_samples: model.num_samples, num_chains: 1, propensity: fitted["propensity"])
      assert_equal fitted.to_s, shorter.fit_results.to_s
      assert_equal model.predict(XK)["cate_mean"], shorter.predict(XK, new_propensity: fitted["propensity"])["cate_mean"] if name == "causal"
    end
  end

  def test_stopped_before_there_is_a_model
    KINDS.each_value do |make|
      build = make.call(num_samples: 10, num_burn_in: LONG, wait: false).bart_machine_stop
      assert_match(/burn-in/, assert_raises(RuntimeError) { build.bart_machine_wait }.message)
      refute build.bart_machine_progress.failed
    end
    CAUSAL.each do |name, make| # the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
      build = make.call(num_samples: LONG, num_burn_in: LONG, num_chains: 1, wait: false).bart_machine_stop
      assert_match(name == "causal" ? /propensity scores/ : /propensity scores|burn-in/, assert_raises(RuntimeError) { build.bart_machine_wait }.message)
    end
    build = CAUSAL["bcf"].call(num_samples: 10, num_burn_in: LONG, num_chains: 1, wait: false) # the scores are there, but the outcome model is in its burn-in
    until_progress(build) { |at| at.iterations[0][1].positive? }
    assert_match(/burn-in/, assert_raises(RuntimeError) { build.bart_machine_stop.bart_machine_wait }.message)
  end

  def test_the_progress_of_several_forests
    build = KINDS["competing_risks"].call(num_samples: LONG, num_chains: 2, wait: false)
    until_progress(build) { |at| at.num_samples_completed.positive? }
    at = nil
    assert_output(/% of the work/) { at = build.bart_machine_progress(verbose: true) }
    assert_equal [%w[event_1 event_2], [2, 2], 2], [at.models, at.iterations.map(&:size), at.num_iterations.size]
    assert at.progress.between?(0, 1) && at.time_remaining_estimate.positive?
    assert_match(/background/, build.to_s)
    build = CAUSAL["causal"].call(num_samples: LONG, num_chains: 1, wait: false)
    until_progress(build) { |seen| seen.iterations[0][0] > 100 }
    at = build.bart_machine_progress
    assert_equal [%w[propensity outcome], 0], [at.models, at.num_samples_completed]
    assert at.progress.positive? && at.progress < 0.5
    assert_equal ["a vs later", "b vs later"], KINDS["sequential"].call(num_samples: 10, wait: false).bart_machine_progress.models
    assert_equal %w[zero positive], KINDS["hurdle"].call(num_samples: 10, wait: false).bart_machine_progress.models
    at = KINDS["probit"].call(num_samples: 10, num_chains: 2, wait: false).bart_machine_progress
    assert_equal [nil, 2, 25], [at.models, at.iterations.size, at.num_iterations] # 5 draws in each chain
  end

  def test_builds_that_nothing_refers_to
    before = now
    ALL.each_value { |make| make.call(num_samples: LONG, wait: false) }
    GC.start
    assert_operator now - before, :<, 60
  end

  def test_mistakes_are_found_at_the_start
    few = [1, 2] + [0] * (N - 2) # which the engine finds
    assert_match(/at least 5 positive/, assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(XK, few, wait: false) }.message)
    ALL.each_value do |make|
      assert_match(/wait/, assert_raises(ArgumentError) { make.call(wait: nil) }.message)
      assert_match(/progress/, assert_raises(ArgumentError) { make.call(wait: false, progress: ->(_) { true }) }.message)
      assert_match(/num_trees/, assert_raises(ArgumentError) { make.call(num_trees: 0, wait: false) }.message)
    end
  end
end

# The convergence of the builds that show their draws
class TestBuildConvergence < Minitest::Test
  include BackgroundKinds
  OPTIONS = { num_trees: 10, num_burn_in: 20, num_samples: 60, num_chains: 2, seed: 3, num_threads: THREADS }.freeze

  def test_of_a_regression
    build = BartMachine.bart_machine(XK, YK, **OPTIONS, wait: false)
    model = build.bart_machine_wait
    at = nil
    out, = capture_io { at = build.bart_machine_progress(verbose: true) }
    seen = at.convergence
    assert_equal [["f(x)", "sigma^2"], nil, 1], [seen.diagnostics["quantity"], seen.reason, seen.every]
    assert_equal [50, 2, 30], [seen.num_rows, seen.num_chains, seen.num_draws_per_chain]
    assert_equal model.summary_values["rhat"], seen.diagnostics["rhat"][0]
    assert_equal [2, 2], [seen.diagnostics["ess_bulk"].size, seen.diagnostics["ess_tail"].size]
    assert at.sampling_error.positive?
    assert_match(/Split R-hat \(ESS\): f\(x\) .*; 2 chains of 30 draws\.$/, out)
    assert_match(/Sampling error of the mean prediction: 0\..* of the variance of y \(2 chains\)\.$/, out)
    assert_match(/Split R-hat/, build.to_s)
    quiet = build.bart_machine_progress(convergence: false)
    assert_equal [nil, nil], [quiet.convergence, quiet.sampling_error]
  end

  def test_during_the_burn_in_and_of_an_ordinal_model
    build = BartMachine.bart_machine(XK, YK, **OPTIONS, num_burn_in: LONG, wait: false)
    at = build.bart_machine_progress
    assert_equal ["too few draws after the burn-in", nil], [at.convergence.reason, at.sampling_error]
    assert_includes build.to_s, "Split R-hat: not known (too few draws after the burn-in)."
    build = BartMachine.bart_machine_ordinal(XK, CLASSES, LEVELS, **OPTIONS, wait: false)
    build.bart_machine_wait
    at = build.bart_machine_progress
    assert_equal [["f(x)"], nil], [at.convergence.diagnostics["quantity"], at.sampling_error]
    refute_match(/Sampling error/, build.to_s)
  end
end

class TestBackgroundCv < Minitest::Test
  include BackgroundKinds

  def cv(y, **more)
    BartMachine.bart_machine_cv(XK, y, num_trees_cvs: [4, 8], k_cvs: [1, 2], k_folds: 2, num_burn_in: 20, num_samples: 30, seed: 3, num_chains: 1, num_threads: THREADS, **more)
  end

  POSITIVE_Y = YK.map { |v| Math.exp(v / 5) }.freeze
  POSITIVE_VARYING = VARYING.map { |v| Math.exp(v / 5) }.freeze
  [[YK, {}], [YK, { share_models: false, num_cuts_cvs: [nil, 5], sparse_cvs: [true, false] }], [YK, { sample_k_cvs: [false, true], num_chains: 2 }],
   [YK, { search: "random", search_budget: 3, alpha_cvs: [0.5, 0.95] }], [YK, { search: "halving", search_budget: 3 }], [YK, { search: "bayesopt", search_budget: 4 }],
   [YK, { cv_chain_share: 0.5 }], [YK, { loss_function: "log_density" }], [BINARY, {}], [BINARY, { loss_function: "misclassification" }],
   [VARYING, { heteroskedastic_cvs: [false, true] }], [YK, { heteroskedastic_cvs: [false, true] }], [VARYING, { heteroskedastic: true, variance_prior_sd: 0.4 }],
   [POSITIVE_Y, { response_transform: "log" }], [POSITIVE_VARYING, { response_transform: "log", heteroskedastic_cvs: [false, true] }],
   [CLASSES, { levels: LEVELS }], [CLASSES, { levels: LEVELS, search: "random", search_budget: 3 }], [CLASSES, {}], [CLASSES, { multiclass_method: "sequential", loss_function: "log" }],
   # the default number of draws is 1500 if k is drawn, else 1000
   [BINARY, { num_trees_cvs: [4], k_cvs: [2], sample_k_cvs: [true, false], num_samples: nil }]].each_with_index do |(y, options), i|
    define_method("test_#{i}_gives_what_one_that_waits_gives") do
      build = cv(y, **options, wait: false)
      fit = build.bart_machine_wait
      assert_instance_of BartMachine::FitCV, fit
      assert_same fit, build.bart_machine_wait
      waited = cv(y, **options)
      assert_same_model waited.model, fit.model
      assert_equal [waited.cv_stats, waited.folds, waited.cv_trials].to_s, [fit.cv_stats, fit.folds, fit.cv_trials].to_s
      at = build.bart_machine_progress
      assert_equal [1.0, 1.0, fit.model.num_samples, fit.model.num_samples, nil], [at.progress, at.cross_validated, at.num_samples_completed, at.num_samples, at.convergence]
    end
  end

  def test_stopped_during_it
    build = nil
    assert_output("bartMachine cross-validates in the background...\n") { build = cv(YK, num_samples: LONG, wait: false, verbose: true) }
    at = build.bart_machine_progress
    assert at.cross_validated < 1 && at.num_samples_completed.zero?
    assert_match(/during the cross-validation/, assert_raises(RuntimeError) { build.bart_machine_stop.bart_machine_wait }.message)
    build = cv(YK, num_samples: LONG, heteroskedastic_cvs: [false, true], wait: false) # before the kind of model is chosen
    assert_match(/during the cross-validation/, assert_raises(RuntimeError) { build.bart_machine_stop.bart_machine_wait }.message)
  end

  def test_stopped_after_it
    # few and short chains in the folds, so that the last model is the long one
    [[YK, {}, 12, :bart_machine], [VARYING, { heteroskedastic: true, num_variance_trees: 5 }, 4, :bart_machine_extended]].each do |y, own, settings, function|
      fit = stop_after_samples(cv(y, num_samples: LONG, cv_chain_share: 0.0001, wait: false, **own))
      assert_includes 5...LONG, fit.model.num_samples
      assert_equal settings, fit.cv_stats["k"].size
      best = %w[k nu q alpha num_trees].to_h { |name| [name.to_sym, fit.cv_stats[name][0]] }
      shorter = BartMachine.public_send(function, XK, y, num_burn_in: 20, num_samples: fit.model.num_samples, seed: 3, num_chains: 1, num_threads: THREADS, **best, **own)
      assert shorter.to_bytes == fit.model.to_bytes, "the models differ"
    end
  end

  def test_mistakes_are_found_at_the_start
    assert_raises(ArgumentError) { cv(YK, k_cvs: [-1], wait: false) }
    assert_match(/grid only/, assert_raises(ArgumentError) { cv(CLASSES, search: "random", wait: false) }.message)
    assert_match(/wait/, assert_raises(ArgumentError) { cv(YK, wait: nil) }.message)
    assert_match(/progress/, assert_raises(ArgumentError) { cv(YK, wait: false, progress: ->(_) { true }) }.message)
    assert_raises(ArgumentError) { cv(BINARY, loss_function: "log_density", wait: false) }
  end
end
