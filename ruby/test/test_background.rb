require_relative "helper"
require "timeout"

# Models that are built in the background: wait: false and BartMachineBuild (test_background_kinds.rb has those of several forests and the cross-validations)
class TestBackground < Minitest::Test
  LONG = 2_000_000 # far more samples than any test waits for
  XB = { "a" => (1..120).map { |i| i * 0.6180339887 % 1 }, "b" => (1..120).map { |i| i * 0.7548776662 % 1 } }.freeze
  YB = (1..120).map { |i| 1 + 5 * XB["a"][i - 1] + i * 0.5698402910 % 1 }.freeze
  LEVELS = %w[low mid high].freeze
  ORDINAL = YB.map { |v| v < 3 ? "low" : v < 5 ? "mid" : "high" }.freeze

  def fit(y = YB, **more) = BartMachine.bart_machine(XB, y, **SMALL.merge(more))
  def extended(**more) = BartMachine.bart_machine_extended(XB, YB, **SMALL.merge(more))

  def until_samples(build)
    give_up = Process.clock_gettime(Process::CLOCK_MONOTONIC) + 60
    sleep 0.01 while build.bart_machine_progress(convergence: false).num_samples_completed < 5 && Process.clock_gettime(Process::CLOCK_MONOTONIC) < give_up
  end

  { "regression" => ->(t, **o) { t.fit(**o) }, "thin" => ->(t, **o) { t.fit(thin: 2, **o) },
    "classes" => ->(t, **o) { t.fit(YB.map { |v| v > 4 ? "high" : "low" }, **o) }, "quantile" => ->(t, **o) { t.fit(quantile: 0.8, **o) },
    "log" => ->(t, **o) { t.fit(response_transform: "log", **o) }, "nonparametric" => ->(t, **o) { t.fit(nonparametric_errors: true, **o) },
    "heteroskedastic" => ->(t, **o) { t.extended(heteroskedastic: true, **o) }, "linear" => ->(t, **o) { t.extended(linear_covariates: ["b"], **o) },
    "censored" => ->(t, **o) { t.extended(censored: YB.map { |v| v > 5 }, **o) },
    "ordinal" => ->(_, **o) { BartMachine.bart_machine_ordinal(XB, ORDINAL, LEVELS, **SMALL, **o) } }.each do |name, make|
    define_method("test_#{name}_is_the_model_of_a_fit_that_waits") do
      build = make.call(self, wait: false)
      assert_instance_of BartMachine::BartMachineBuild, build
      model = build.bart_machine_wait
      waited = make.call(self)
      assert_instance_of waited.class, model
      assert_equal waited.to_bytes, model.to_bytes
      assert_same model, build.bart_machine_wait
      now = build.bart_machine_progress
      assert_equal [1.0, 40, true, false, false, nil], [now.progress, now.num_samples_completed, now.done, now.stopped, now.failed, now.time_remaining_estimate]
    end
  end

  def test_a_stopped_model_is_that_of_a_shorter_run
    [{}, { thin: 3 }, { heteroskedastic: true }].each do |options|
      one = lambda do |**o|
        o = { **SMALL, num_chains: 1, **options, **o }
        options[:heteroskedastic] ? BartMachine.bart_machine_extended(XB, YB, **o) : BartMachine.bart_machine(XB, YB, **o)
      end
      build = one.call(num_samples: LONG, wait: false)
      until_samples(build)
      now = build.bart_machine_progress
      assert !now.done && !now.stopped && now.progress.between?(0, 1) && now.time_remaining_estimate.positive?
      assert_equal [1, LONG], [now.iterations.size, now.num_samples]
      assert_same build, build.bart_machine_stop
      model = build.bart_machine_wait
      assert_includes 5...LONG, model.num_samples
      assert_equal one.call(num_samples: model.num_samples).to_bytes, model.to_bytes
      assert build.bart_machine_progress.stopped
    end
  end

  def test_what_is_printed
    build = fit(num_samples: LONG, wait: false)
    until_samples(build)
    assert_output(/draws after the burn-in/) { build.bart_machine_progress(verbose: true) }
    assert_match(/bart_machine_wait\(\) returns the model/, build.to_s)
    assert_output(/\AStopping/) { build.bart_machine_stop(verbose: true) }
    build.bart_machine_wait
    assert_output(/\ANothing to stop/) { build.bart_machine_stop(verbose: true) }
    assert_silent { build.bart_machine_progress }
  end

  { "regression" => ["sigsq", ->(t, **o) { t.fit(**o) }], "classes" => ["num_leaves", ->(t, **o) { t.fit(YB.map { |v| v > 4 ? "high" : "low" }, **o) }],
    "heteroskedastic" => ["num_leaves", ->(t, **o) { t.extended(heteroskedastic: true, **o) }], "linear" => ["sigsq", ->(t, **o) { t.extended(linear_covariates: ["b"], **o) }],
    "ordinal" => ["num_leaves", ->(_, **o) { BartMachine.bart_machine_ordinal(XB, ORDINAL, LEVELS, **SMALL, **o) }] }.each do |name, (quantity, make)|
    define_method("test_#{name}_that_is_watched_is_the_model_of_a_fit") do
      build = make.call(self, num_samples: 300, wait: false)
      seen = []
      last = build.bart_machine_watch(time_delay_in_seconds: 0.1) { |now| seen << now } # the build may have ended before the first look
      assert_equal [true, false, 300], [last.done, last.failed, last.num_samples_completed]
      assert_same last, seen.last
      assert(seen.all? { |now| now.figure.is_a?(BartMachine::Figure) })
      assert_equal quantity == "sigsq" ? %w[chain iteration sigsq num_leaves] : %w[chain iteration num_leaves], last.draws.keys
      assert_equal 2 * (last.num_iterations + 1), last.draws["chain"].size
      panel = last.figure.description[0]["panels"][0]
      assert_equal quantity == "sigsq" ? "Sigsq by MCMC Iteration" : "Number of Leaves by MCMC Iteration", panel["title"]
      assert_equal last.draws[quantity].first(last.num_iterations + 1), panel["layers"][0]["y"]
      assert_equal "PNG", last.figure.png[1, 3]
      assert_equal make.call(self, num_samples: 300).to_bytes, build.bart_machine_wait.to_bytes
      assert build.bart_machine_watch.done # after the end: one look, whatever the delay
    end
  end

  def test_watching_a_build_that_runs
    build = fit(num_samples: LONG, wait: false)
    until_samples(build)
    calls = 0
    now = build.bart_machine_watch(time_delay_in_seconds: nil) { calls += 1 }
    assert calls == 1 && !now.done && now.draws["iteration"].max >= 20 && now.convergence
    assert_nil build.bart_machine_progress.draws
    assert_output(/draws after the burn-in/) { build.bart_machine_watch(time_delay_in_seconds: nil, verbose: true) }
    build.bart_machine_watch(time_delay_in_seconds: 0.1) { (calls += 1) < 4 } # false ends the watching
    assert_equal 4, calls
    assert_raises(KeyError) { build.bart_machine_watch { raise KeyError, "enough" } }
    assert_raises(Timeout::Error) { Timeout.timeout(0.3) { build.bart_machine_watch(time_delay_in_seconds: 60) } }
    now = build.bart_machine_progress
    assert !now.done && !now.stopped # and not the build
    small = fit(wait: false) # not the long one: after a stop the convergence is that of all its draws, which takes long
    model = small.bart_machine_wait
    assert_equal model.sigsq_record.transpose.flatten, small.bart_machine_watch(time_delay_in_seconds: nil).draws["sigsq"]
    [0, 0.05, -1, Float::NAN, Float::INFINITY, "5"].each do |wrong|
      assert_match(/time_delay_in_seconds/, assert_raises(ArgumentError) { build.bart_machine_watch(time_delay_in_seconds: wrong) }.message)
    end
    several = fit(ORDINAL, wait: false) # of three classes, so of several forests
    assert_equal "There is nothing to plot: this kind of model does not show its draws while it is built.",
                 assert_raises(ArgumentError) { several.bart_machine_watch(time_delay_in_seconds: nil) }.message
  end

  def test_stopped_in_the_burn_in_there_is_no_model
    build = BartMachine.bart_machine(XB, YB, **SMALL.merge(num_burn_in: LONG), wait: false).bart_machine_stop
    assert_match(/burn-in/, assert_raises(RuntimeError) { build.bart_machine_wait }.message)
  end

  def test_waiting_and_builds_that_nothing_refers_to
    build = fit(num_samples: LONG, wait: false)
    assert_raises(Timeout::Error) { Timeout.timeout(0.2) { build.bart_machine_wait } }
    refute build.bart_machine_progress.done
    waiting = Thread.new { build.bart_machine_wait }
    sleep 0.1
    assert waiting.alive? # and this thread runs
    build.bart_machine_stop
    assert_instance_of BartMachine::Model, waiting.value
    5.times { fit(num_samples: LONG, wait: false) }
    GC.start
  end

  def test_what_is_refused
    assert_match(/progress/, assert_raises(ArgumentError) { fit(wait: false, progress: ->(_) { true }) }.message)
    assert_match(/wait/, assert_raises(ArgumentError) { fit(wait: nil) }.message)
    assert_raises(ArgumentError) { BartMachine.bart_machine(XB, YB, num_trees: 0, wait: false) } # at the start
    assert_raises(TypeError) { Marshal.dump(fit(wait: false)) }
  end
end
