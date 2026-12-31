require_relative "helper"
require "tempfile"

# The models built on the existing fits against bindings/reference/wrappers: fitted with its data and settings they give the bytes of <kind>.bart, and
# loaded they give every number of <kind>_predictions.txt exactly.
class TestWrappers < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "wrappers")
  KINDS = %w[causal survival competing_risks recurrent hurdle].freeze

  def self.read(path)
    header, *rows = File.readlines(path, chomp: true).map { |line| line.split(",", -1) }
    header.zip(rows.transpose).to_h
  end

  DATA = read(File.join(FOLDER, "data.csv"))
  N = DATA["x1"].size
  X = { "x1" => DATA["x1"].map { |v| Float(v) }, "x2" => DATA["x2"].map { |v| Float(v) }, "g" => DATA["g"] }.freeze
  # options.txt: name=value per line; a note in parentheses says which kinds a line is for
  COMMON = {}
  EVENTS = {}
  File.readlines(File.join(FOLDER, "options.txt"), chomp: true).each do |line|
    assignment, note = line.split(" ", 2)
    name, value = assignment.split("=")
    (note ? EVENTS : COMMON)[name.to_sym] = Integer(value)
  end
  COMMON.replace(Reference.typed(COMMON))
  HISTORIES = Array.new(N) { [] }
  read(File.join(FOLDER, "event_times.csv")).then { |t| t["subject"].zip(t["time"]).each { |s, v| HISTORIES[Integer(s) - 1] << Float(v) } }

  def numbers(name) = DATA[name].map { |v| Float(v) }

  def rows(from, to) = X.transform_values { |v| v[from...to] }

  def fit(kind, num_threads: THREADS, **extra)
    options = COMMON.merge(num_threads: num_threads, **extra)
    case kind
    when "causal" then BartMachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), **options)
    when "survival" then BartMachine.bart_machine_survival(X, numbers("time"), numbers("event").map(&:to_i), **EVENTS, **options)
    when "competing_risks" then BartMachine.bart_machine_competing_risks(X, numbers("time"), numbers("cause").map(&:to_i), **EVENTS, **options)
    when "recurrent" then BartMachine.bart_machine_recurrent(X, HISTORIES, numbers("end_time"), **options)
    else BartMachine.bart_machine_hurdle(X, numbers("y_hurdle"), **options)
    end
  end

  # <what>.<name> => its numbers; Float() reads every shortest form exactly, and "inf" is infinity
  def expected(kind)
    File.readlines(File.join(FOLDER, "#{kind}_predictions.txt"), chomp: true).to_h do |line|
      label, *values = line.split(" ")
      numbers = values.map { |v| v == "inf" ? Float::INFINITY : Float(v) }
      # the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
      numbers = numbers.map { |v| v - 1 } if label.end_with?(".record_time")
      [label, numbers]
    end
  end

  def predictions(model, kind, num_threads: 1)
    first = rows(0, 10)
    case kind
    when "causal" then { "effects" => model.predict(first, conf_level: 0.95, num_threads: num_threads) }
    when "survival", "competing_risks"
      { "curves" => model.predict(first, conf_level: 0.95, num_threads: num_threads),
        "hazard_ratio" => model.bart_machine_hazard_ratio(first, rows(10, 20), event: 1, conf_level: 0.95, num_threads: num_threads) }
    when "recurrent" then { "recurrent" => model.predict(first, HISTORIES[0...10], numbers("end_time")[0...10], conf_level: 0.95, num_threads: num_threads) }
    else { "hurdle" => model.predict(first, conf_level: 0.95, num_threads: num_threads) }
    end
  end

  # column-major, as the C interface orders the numbers: a matrix is an Array of rows
  def flat(results) = results.transform_values { |v| v.first.is_a?(Array) ? v.transpose.flatten : v }

  def labelled(model, kind, num_threads: 1)
    predictions(model, kind, num_threads: num_threads).flat_map { |label, r| flat(r).map { |name, v| ["#{label}.#{name}", v] } }.to_h
  end

  def test_sparse_is_off_by_default_for_causal_effects_only
    unset = COMMON.reject { |name, _| name == :sparse }.merge(num_threads: 1)
    causal = ->(**more) { BartMachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), **unset, **more).to_bytes }
    hurdle = ->(**more) { BartMachine.bart_machine_hurdle(X, numbers("y_hurdle"), **unset, **more).to_bytes }
    assert_equal(-1, BartMachine.default_options[:sparse])
    [false, nil, -1].each { |v| assert_equal causal.call, causal.call(sparse: v) }
    assert_equal File.binread(File.join(FOLDER, "causal.bart")), causal.call(sparse: true)
    refute_equal causal.call, causal.call(sparse: true)
    assert_equal File.binread(File.join(FOLDER, "hurdle.bart")), hurdle.call
    assert_equal hurdle.call, hurdle.call(sparse: true)
    refute_equal hurdle.call, hurdle.call(sparse: false)
    assert_raises(ArgumentError) { causal.call(sparse: 2) }
  end

  KINDS.each do |kind|
    define_method("test_fitting_#{kind}_gives_the_bytes_of_the_reference_with_1_and_4_threads") do
      reference = File.binread(File.join(FOLDER, "#{kind}.bart"))
      [1, 4].each do |threads|
        model = fit(kind, num_threads: threads)
        assert_equal kind, model.kind
        assert_equal reference, model.to_bytes
        Tempfile.create("model") do |f|
          model.bart_machine_save(f.path)
          assert_equal reference, File.binread(f.path)
        end
      end
    end

    define_method("test_loading_#{kind}_gives_every_number_of_the_reference") do
      model = BartMachine.bart_machine_load(File.join(FOLDER, "#{kind}.bart"))
      assert_equal kind, model.kind
      assert_empty model.fit_results
      want = expected(kind)
      got = labelled(model, kind)
      assert_equal want.keys, got.keys
      want.each { |name, values| assert_equal values, got[name], name } # exact: no tolerance
      assert_equal got, labelled(model, kind, num_threads: 4)
    end

    # R's print(model) of the fit and of the file loaded, line for line
    define_method("test_the_printed_summary_of_#{kind}_is_rs") do
      model = fit(kind)
      assert_equal File.read(File.join(FOLDER, "summary_#{kind}_fit.txt")), model.summary
      assert_equal model.summary, model.to_s
      assert_equal File.read(File.join(FOLDER, "summary_#{kind}_loaded.txt")), BartMachine.bart_machine_load(File.join(FOLDER, "#{kind}.bart")).summary
    end

    define_method("test_what_a_#{kind}_model_holds") do
      model = fit(kind)
      roles = { "causal" => %w[outcome propensity], "survival" => %w[event_1], "competing_risks" => %w[event_1 event_2],
                "recurrent" => %w[intensity], "hurdle" => %w[zero positive] }.fetch(kind)
      assert_equal roles, model.roles
      assert_equal(roles.to_h { |r| [r, 10] }, model.num_trees)
      assert_equal 100, model.num_samples
      assert_equal({ "x1" => nil, "x2" => nil, "g" => %w[a b c] }, model.columns)
      assert_equal %w[x1 x2 g_a g_b g_c], model.features
      assert_in_delta 0.95, model.conf_level, 0
      refute model.use_missing_data?
      results = model.fit_results
      case kind
      when "causal"
        assert_equal [N, 100], [results["cate_draws"].size, results["cate_draws"].first.size]
        assert_equal %w[ATE ATT ATC], model.estimates["estimand"]
        assert_includes results.keys, "propensity"
      when "hurdle" then assert_empty results
      else
        assert_includes results.keys, "record_y"
        assert_equal 0, results["record_time"].first # the first record of the first subject is at times[0]
      end
      copy = Marshal.load(Marshal.dump(model))
      assert_equal model.class, copy.class
      assert_equal model.to_bytes, copy.to_bytes
      assert_match kind, model.inspect
    end
  end

  def test_the_package_load_dispatches_on_the_kind
    { "causal" => BartMachine::CausalModel, "survival" => BartMachine::SurvivalModel, "competing_risks" => BartMachine::SurvivalModel,
      "recurrent" => BartMachine::RecurrentModel, "hurdle" => BartMachine::HurdleModel }.each do |kind, klass|
      assert_instance_of klass, BartMachine.bart_machine_load(File.join(FOLDER, "#{kind}.bart"))
    end
    assert_instance_of BartMachine::Model, BartMachine.bart_machine_load(File.join(Reference::FOLDER, "regression", "model.bart"))
    assert_raises(ArgumentError) { BartMachine.bart_machine_load(File.join(FOLDER, "hurdle.bart"), classes: %w[a b]) }
  end

  def test_refusals
    error = assert_raises(ArgumentError) { BartMachine::CausalModel.from_bytes(File.binread(File.join(FOLDER, "survival.bart"))) }
    assert_match(/survival model, not a causal/, error.message)
    assert_raises(ArgumentError) { BartMachine::HurdleModel.from_bytes(File.binread(File.join(Reference::FOLDER, "regression", "model.bart"))) }
    holes = X.merge("x1" => [Float::NAN] + X["x1"][1..])
    error = assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(holes, numbers("y_hurdle"), **COMMON, num_threads: 1) }
    assert_match(/missing/, error.message)
    hurdle = BartMachine.bart_machine_load(File.join(FOLDER, "hurdle.bart"))
    error = assert_raises(ArgumentError) { hurdle.predict({ "x1" => [nil], "x2" => [0.5], "g" => ["a"] }) }
    assert_match(/missing/, error.message)
    assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(X, numbers("y_hurdle"), num_tree: 10) }
    error = assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(X, numbers("y_hurdle"), factor_orders: 2, **COMMON, num_threads: 1) }
    assert_match(/factor_orders/, error.message)
    error = assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(X, numbers("y_hurdle"), conf_level: 1.5, **COMMON, num_threads: 1) }
    assert_match(/conf_level/, error.message)
    assert_raises(ArgumentError) { BartMachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), overlap_rule: "max") }
    assert_raises(ArgumentError) { BartMachine.bart_machine_survival(X, numbers("time"), numbers("cause").map(&:to_i)) }
    assert_raises(ArgumentError) { BartMachine.bart_machine_competing_risks(X, numbers("time"), numbers("event").map(&:to_i)) }
    error = assert_raises(ArgumentError) do
      BartMachine.bart_machine_survival(X, numbers("time"), numbers("event").map(&:to_i), added_weights: [1.0], **COMMON, num_threads: 1)
    end
    assert_match(/added_weights/, error.message)
    assert_raises(ArgumentError) { BartMachine.bart_machine_hurdle(X, numbers("y_hurdle")[0...5]) }
    causal = BartMachine.bart_machine_load(File.join(FOLDER, "causal.bart"))
    assert_raises(ArgumentError) { causal.predict(rows(0, 3), new_propensity: [0.5, 0.5, 0.5]) }
    assert_raises(ArgumentError) { hurdle.predict({ "x1" => [0.1], "g" => ["a"] }) }
  end

  def test_wrapper_options_change_the_model
    base = fit("hurdle", num_threads: 1).to_bytes
    refute_equal base, fit("hurdle", num_threads: 1, log_transform: false).to_bytes
    assert_equal base, fit("hurdle", num_threads: 1, log_transform: true).to_bytes
    assert_equal %w[outcome], fit("causal", num_threads: 1, propensity: false).roles
    given = fit("causal", num_threads: 1, propensity: Array.new(N, 0.5), overlap_rule: "chisq", exclude_flagged: true)
    effects = given.predict(rows(0, 4), new_propensity: [0.5] * 4, conf_level: 0.5)
    assert_equal 4, effects["cate_draws"].size
    weighted = fit("survival", num_threads: 1, cov_prior_vec: [1, 1, 1], added_weights: [2.0])
    refute_equal File.binread(File.join(FOLDER, "survival.bart")), weighted.to_bytes
    assert_equal [0.5], fit("survival", num_threads: 1).predict(rows(0, 3), rmst_horizon: 0.5)["rmst_horizon"]
    alone = fit("causal", num_threads: 1, interaction_constraints: [%w[x1 x2 g propensity_score], %w[treatment]])
    cate = alone.fit_results["cate_mean"]
    assert(cate.all? { |v| (v - cate.first).abs < 1e-12 })
    draws = BartMachine.bart_machine_load(File.join(FOLDER, "hurdle.bart")).predict(rows(0, 3), keep_draws: true, seed: 11)
    assert_equal [3, 100], [draws["predictive_draws"].size, draws["predictive_draws"].first.size]
  end

  def test_the_sparse_prior_for_the_covariates_only
    file = File.join(FOLDER, "causal_sparse_covariates_only.bart")
    [1, 4].each { |threads| assert_equal File.binread(file), fit("causal", num_threads: threads, sparse_covariates_only: true).to_bytes }
    assert_equal expected("causal_sparse_covariates_only"), labelled(BartMachine.bart_machine_load(file), "causal")
    assert_equal File.binread(file), fit("causal", num_threads: 1, sparse: nil, sparse_covariates_only: true).to_bytes # sparse need not be given
    assert_equal File.binread(File.join(FOLDER, "causal.bart")), fit("causal", num_threads: 1, sparse_covariates_only: false).to_bytes
    error = assert_raises(ArgumentError) { fit("causal", num_threads: 1, sparse: false, sparse_covariates_only: true) }
    assert_match(/cannot be combined with sparse = FALSE/, error.message)
    error = assert_raises(ArgumentError) { fit("causal", num_threads: 1, cov_prior_vec: [1, 1, 1], added_weights: [1.0, 1.0], sparse_covariates_only: true) }
    assert_match(/of the covariates only/, error.message)
  end

  def test_progress_and_stopping
    shares = []
    fit("hurdle", num_threads: 1, progress: ->(share) { shares << share })
    refute_empty shares
    assert_equal shares.sort, shares
    assert_raises(BartMachine::Interrupted) { fit("survival", num_threads: 1, progress: ->(_) { false }) }
  end

  def test_version_one_and_two_of_the_plain_model_file
    %w[regression classification].each do |kind|
      folder = File.join(Reference::FOLDER, kind)
      v1 = BartMachine.bart_machine_load(File.join(folder, "model_v1.bart"), classes: kind == "classification" ? %w[0 1] : nil)
      v2 = BartMachine.bart_machine_load(File.join(folder, "model.bart"))
      assert_equal File.binread(File.join(folder, "model.bart")), v1.to_bytes
      assert_equal File.binread(File.join(folder, "model_v1.bart")), v2.to_bytes(version: 1)
      Tempfile.create("v1") do |f|
        v2.bart_machine_save(f.path, version: 1)
        assert_equal File.binread(File.join(folder, "model_v1.bart")), File.binread(f.path)
      end
      assert_raises(ArgumentError) { v2.to_bytes(version: kind == "classification" ? 4 : 3) }
    end
  end
end
