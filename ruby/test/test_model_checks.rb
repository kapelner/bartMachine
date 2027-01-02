require_relative "helper"
require_relative "test_extended"

# The checks of fitted models against bindings/reference/diagnostics (what R gives, make_diagnostics_reference.R): every number with ==, every text line for line, for every kind of
# model of the reference but that with soft splits, which no language has. As cpp_tests/test_model_checks.py checks them through the C interface.
class TestModelChecks < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "diagnostics")
  WANT = %w[calibration causal density extrapolation predictive regions survival].product(["", "more_"]).each_with_object({}) do |(part, before), out|
    File.foreach(File.join(FOLDER, "#{before}#{part}.txt"), chomp: true) do |line|
      name, *numbers = line.split(" ")
      out["#{part}/#{name}"] = numbers.map { |v| v == "nan" ? Float::NAN : Float(v) }
    end
  end.freeze
  TEXTS = { "texts" => "", "more_texts" => "", "printed" => "print/" }.each_with_object({}) do |(file, before), out|
    File.read(File.join(FOLDER, "#{file}.txt")).split(/^== /).drop(1).each do |part|
      name, lines = part.split("\n", 2)
      out[before + name] = lines.chomp.split("\n", -1)
    end
  end.freeze
  DATA = TestExtended::DATA
  X = TestExtended::X
  N = 80
  GAPS = { "x1" => X["x1"].each_with_index.map { |v, i| i.between?(2, 72) && (i - 2) % 10 == 0 ? nil : v }, "x2" => X["x2"],
           "g" => X["g"].each_with_index.map { |v, i| i.between?(4, 64) && (i - 4) % 20 == 0 ? nil : v } }.freeze
  COUNTS = DATA["y_hurdle"].map { |v| Float((3 * v).round) } # no value is half
  EVENT = DATA["event"].map(&:to_i)
  LABELS = %w[low mid high].freeze
  LEVEL = DATA["y"].map { |v| v <= 0.8 ? 0 : v <= 1.6 ? 1 : 2 }
  LABEL = LEVEL.map { |l| LABELS[l] }
  UPPER = DATA["time"].zip(EVENT).map { |t, e| e == 1 ? t : Float::INFINITY }
  FOLDS = [7, 2, 9, 2] * 20
  SOME = [9, 24, 49, 74, 89, 94, 98].freeze # the levels of the coverage in the reference files
  SCORES = X["x1"].map { |v| 0.3 + 0.4 * v }
  OPTIONS = { num_trees: 10, num_burn_in: 50, num_samples: 100, num_chains: 1, seed: 11, num_threads: THREADS }.freeze
  CALL = { seed: 3, num_threads: THREADS }.freeze
  B = BartMachine
  PARTS = { linear_covariates: ["x2"], random_intercepts: "g" }.freeze
  LINEAR = { linear_covariates: ["x2"] }.freeze
  # classes in the order low, mid, high: their numbers, as labels are sorted
  CLASSES = ->(method, **o) { B.bart_machine_multiclass(X, LEVEL, multiclass_method: method, **OPTIONS, **o) }

  # by kind of model: the response, and how the model is made
  MODELS = {
    "regression" => [DATA["y"], -> { B.bart_machine(X, DATA["y"], **OPTIONS) }],
    "heteroskedastic" => [DATA["y"], -> { B.bart_machine_extended(X, DATA["y"], heteroskedastic: true, num_variance_trees: 5, **OPTIONS) }],
    "nonparametric" => [DATA["y"], -> { B.bart_machine_extended(X, DATA["y"], nonparametric_errors: true, **OPTIONS) }],
    "log" => [DATA["time"], -> { B.bart_machine(X, DATA["time"], response_transform: "log", **OPTIONS) }],
    "mixed" => [DATA["y"], -> { B.bart_machine_extended(X, DATA["y"], **PARTS, **OPTIONS) }],
    "censored" => [DATA["time"], -> { B.bart_machine_extended(X, DATA["time"], y_upper: UPPER, **OPTIONS) }],
    "poisson" => [COUNTS, -> { B.bart_machine_count(X, COUNTS, **OPTIONS) }],
    "negative_binomial" => [COUNTS, -> { B.bart_machine_count(X, COUNTS, family: "negative_binomial", exposure: X["x1"].map { |v| 1 + v }, **OPTIONS) }],
    "hurdle" => [DATA["y_hurdle"], -> { B.bart_machine_hurdle(X, DATA["y_hurdle"], **OPTIONS) }],
    "class" => [EVENT, -> { B.bart_machine(X, EVENT, classification: true, **OPTIONS) }],
    "ordinal" => [LABEL, -> { B.bart_machine_ordinal(X, LABEL, LABELS, **OPTIONS) }],
    "multiclass" => [LEVEL, -> { CLASSES.call("probit_independent") }],
    "class_parts" => [EVENT, -> { B.bart_machine_extended(X, EVENT, classification: true, **PARTS, **OPTIONS) }],
    "ordinal_parts" => [LABEL, -> { B.bart_machine_ordinal(X, LABEL, LABELS, **LINEAR, **OPTIONS) }],
    "log_parts" => [DATA["time"], lambda do
      B.bart_machine_extended(X, DATA["time"], response_transform: "log", heteroskedastic: true, num_variance_trees: 5, **LINEAR, **OPTIONS)
    end],
    "incomplete" => [DATA["y"], -> { B.bart_machine(GAPS, DATA["y"], use_missing_data: true, missing_indicators: true, **OPTIONS) }],
    "sequential" => [LEVEL, -> { CLASSES.call("sequential") }],
    "probit" => [LEVEL, -> { CLASSES.call("probit", num_mc: 50) }],
    "logit" => [LEVEL, -> { CLASSES.call("logit") }],
    "quantile" => [DATA["y"], -> { B.bart_machine(X, DATA["y"], quantile: 0.3, k: 5, **OPTIONS) }],
    "settings" => [DATA["y"], -> { B.bart_machine(X, DATA["y"], **OPTIONS, num_trees: 5, num_chains: 2, s_sq_y: "var") }],
    # log() of another platform can differ from that of the reference by a last bit
    "aft" => [nil, -> { B.bart_machine_extended(X, WANT["survival/aft.response"], censored: EVENT.map(&:zero?), **OPTIONS) }],
    "discrete" => [nil, -> { B.bart_machine_survival(X, DATA["time"], EVENT, **OPTIONS) }],
    "grid" => [nil, -> { B.bart_machine_survival(X, DATA["time"], EVENT, num_time_points: 8, **OPTIONS) }],
    "causal" => [nil, -> { B.bart_machine_causal(X, DATA["treatment"], DATA["y"], **OPTIONS) }],
    "causal_binary" => [nil, -> { B.bart_machine_causal(X, DATA["treatment"], DATA["event"], binary: true, **OPTIONS) }],
    "causal_scores" => [nil, -> { B.bart_machine_causal(X, DATA["treatment"], DATA["y"], propensity: SCORES, **OPTIONS) }],
    "causal_none" => [nil, -> { B.bart_machine_causal(X, DATA["treatment"], DATA["y"], propensity: false, conf_level: 0.9, **OPTIONS) }],
    "bcf" => [nil, -> { B.bart_machine_bcf(X, DATA["treatment"], DATA["y"], num_effect_trees: 5, **OPTIONS) }]
  }.freeze
  MADE = {} # rubocop:disable Style/MutableConstant

  def model(kind) = MADE[kind] ||= MODELS[kind].last.call
  def loaded(kind) = B.from_bytes(model(kind).to_bytes)
  def table(kind) = kind == "incomplete" ? GAPS : X

  def new_arguments(kind)
    out = { new_data: table(kind), new_y: MODELS[kind].first.reverse }
    out[:new_exposure] = X["x2"].map { |v| 1 + v } if %w[poisson negative_binomial].include?(kind)
    out[:new_y_upper] = UPPER.reverse if kind == "censored"
    out
  end

  def compared = @compared ||= []

  def equal(name, actual)
    compared << name
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    want = WANT.fetch(name)
    assert_equal want.size, actual.size, name
    want.zip(actual) { |a, b| assert a == b || (a.nan? && b.to_f.nan?), "#{name}: #{a} #{b}" }
  end

  def equal_text(name, lines)
    compared << name
    assert_equal TEXTS.fetch(name), lines, name
  end

  def printed(name, check, digits: 0)
    equal_text("print/#{name}", check.text(digits: digits).chomp.split("\n", -1)) if TEXTS.key?("print/#{name}")
  end

  # columns: Strings, or a Hash from the names in the reference
  def equal_columns(name, table, *columns)
    columns.flat_map { |c| c.is_a?(Hash) ? c.to_a : [[c, c]] }.each { |to, column| equal("#{name}.#{to}", table.fetch(column)) }
  end

  def refused(pattern, error = ArgumentError, &block) = assert_match(pattern, assert_raises(error, &block).message)

  def same_calibration(kind, check)
    name = "calibration/#{kind}"
    equal_columns(name, check.table, "statistic", "df", "p_value")
    assert_equal [N], check.table["n"].uniq
    assert_equal WANT.key?("#{name}.folds"), !check.folds.nil?
    equal("#{name}.folds", check.folds) if check.folds
    if check.pit
      assert_equal %w[location spread skewness omnibus coverage], check.table["test"]
      equal("#{name}.pit", check.pit)
      equal_columns(name, check.histogram, "density")
      bins = check.histogram["from"].size
      assert_equal (0..bins).map { |b| b.fdiv(bins) }, check.histogram["from"] + [check.histogram["to"].last]
      %w[lower upper].each do |bound|
        assert_equal 1, check.histogram[bound].uniq.size
        equal("#{name}.density_#{bound}", check.histogram[bound].first(1))
      end
      %w[from to n coverage lower upper].each { |column| equal("#{name}.group_#{column}", check.coverage_by_prediction[column]) }
      some = check.coverage.transform_values { |values| values.values_at(*SOME) }
      equal_columns(name, some, "coverage", { "coverage_lower" => "lower", "coverage_upper" => "upper" })
      assert_equal (1..99).map { |i| i / 100.0 }, check.coverage["level"]
      return
    end
    assert_equal kind.start_with?("class") ? 2 : 3, check.levels.size
    equal("#{name}.bin_level", check.bins["level"].map { |level| check.levels.index(level) })
    equal_columns(name, check.bins, "predicted", "observed", "lower", "upper", { "bin_n" => "n" })
    assert_equal check.table["level"].uniq, check.calibration_error.keys
    equal("#{name}.calibration_error", check.calibration_error.values)
    equal("#{name}.p_hat", check.p_hat)
  end

  def same_density(kind, check)
    assert_equal [N], check.table["n"]
    equal_columns("density/#{kind}", check.table, "log_density", "se", "mean")
    equal("density/#{kind}.pointwise", check.pointwise)
  end

  # All in one test, so that it can tell what was not compared
  def test_every_number_and_text_is_rs
    calibration_and_density
    posterior_predictive
    survival
    causal
    error_regions
    extrapolation
    left = (WANT.keys + TEXTS.keys - compared).reject { |name| name.include?("/soft.") }
    assert_empty left
  end

  def calibration_and_density
    kinds = WANT.keys.filter_map { |name| name[%r{\Adensity/(.*)\.pointwise\z}, 1] } - ["soft"]
    kinds.each do |kind|
      next same_density(kind, model(kind).log_predictive_density(X, k_folds: Float::INFINITY, **CALL)) if kind == "settings"

      base = kind.delete_suffix("_new")
      x = base == kind ? table(base) : nil
      given = base == kind ? { k_folds: 3, **CALL } : { **new_arguments(base), **CALL }
      check = model(base).check_calibration(x, num_bins: 5, **given)
      same_calibration(kind, check)
      if kind == "multiclass"
        words = ->(lines) { lines.map { |line| line.split.map { |word| (LABELS.index(word) || word).to_s } } }
        compared << "print/calibration.multiclass"
        assert_equal words.call(TEXTS["print/calibration.multiclass"]), words.call(check.to_s.lines)
      else
        printed("calibration.#{kind}", check)
      end
      density = model(base).log_predictive_density(x, **given)
      same_density(kind, density)
      printed("density.#{kind}", density)
    end
    same_calibration("given_folds", model("regression").check_calibration(X, folds_vec: FOLDS, num_bins: 5, **CALL))
    same_calibration("given_groups", model("regression").check_calibration(X, **CALL, k_folds: 3, num_bins: 5, num_groups: 3, coverage_level: 0.8))
  end

  def same_predictive(name, check)
    equal_columns("predictive/#{name}", check.table, "observed", "mean", "lower", "upper", "p_value")
    equal("predictive/#{name}.replicated", check.replicated)
  end

  def posterior_predictive
    statistics = %w[mean variance skewness min max share_zeros]
    %w[regression heteroskedastic nonparametric log mixed poisson negative_binomial hurdle].each do |kind|
      { "in_sample" => "", :out_of_fold => "_folds" }.each do |predictions, after|
        check = model(kind).check_posterior_predictive(X, statistics: statistics, predictions: predictions, k_folds: 3, num_draws: 40, **CALL)
        same_predictive(kind + after, check)
        assert_equal [statistics, [40] * 6], check.table.values_at("statistic", "num_draws")
      end
    end
    { "log_parts" => "log_parts", "poisson_default" => "poisson" }.each do |name, kind|
      check = model(kind).check_posterior_predictive(X, **CALL)
      same_predictive(name, check)
      equal_text("predictive.#{name}", check.table["statistic"])
      printed("predictive.#{name}", check)
    end
    above = ->(y) { y.count { |v| v > 2 }.fdiv(y.size) }
    squares = ->(y) { y.sum { |v| v * v } }
    check = model("poisson").check_posterior_predictive(X, statistics: [{ above: above }, :max, squares, { "max" => "min" }, "max"], num_draws: 40, conf_level: 0.8, **CALL)
    same_predictive("functions", check)
    equal_text("predictive.functions", check.table["statistic"])
    printed("predictive.functions", check)
  end

  def new_subjects = { new_data: X, new_time: DATA["time"].reverse, new_event: EVENT.reverse }

  def survival
    compared << "survival/aft.response"
    { "discrete" => ["discrete", { k_folds: 3 }], "grid" => ["grid", { k_folds: 3, times: [0.5, 1, 2] }], "aft" => ["aft", { k_folds: 3 }],
      "new" => ["discrete", { num_groups: 2, **new_subjects }], "aft_new" => ["aft", new_subjects], "time" => ["censored", { k_folds: 3, log_scale: false }],
      "time_new" => ["censored", { log_scale: false, times: [0.5, 1], num_groups: 1, **new_subjects }],
      "settings" => ["discrete", { conf_level: 0.8, num_groups: 5, folds_vec: FOLDS }] }.each do |name, (kind, given)|
      check = model(kind).check_survival_predictions(given.key?(:new_data) ? nil : X, **given, **CALL)
      name_of = "survival/#{name}"
      equal_columns(name_of, check.summary, "estimate", "lower", "upper")
      equal_columns(name_of, check.risk_groups, "n", "observed", "expected", "statistic", "p_value")
      equal_columns(name_of, check.brier, "time", "brier", "brier_km", "scaled_brier")
      equal_columns(name_of, check.curves, "predicted", "at_risk", { "km" => "observed", "km_lower" => "lower", "km_upper" => "upper" })
      equal("survival/grid.survival", check.survival) if name == "grid"
      printed("survival.#{name}", check)
      printed("survival.#{name}.digits5", check, digits: 5)
      assert check.to_s.start_with?(check.title)
    end
  end

  def causal
    { "folds" => ["causal", { k_folds: 3 }], "model" => ["causal", { propensity: "model", estimand: "ATT" }], "given" => ["causal", { propensity: SCORES, estimand: :ATC }],
      "binary" => ["causal_binary", { k_folds: 3 }], "bcf" => ["bcf", { k_folds: 3 }], "scores" => ["causal_scores", { k_folds: 3 }],
      "none" => ["causal_none", { k_folds: 3 }] }.each do |name, (kind, given)|
      check = model(kind).check_causal_assumptions(X, **given, **CALL)
      WANT.keys.select { |key| key.start_with?("causal/#{name}.") }.each do |key|
        member, column = key.delete_prefix("causal/#{name}.").split(".")
        values = check.public_send(member)
        equal(key, column ? values.fetch(column) : values)
      end
      printed("causal.#{name}", check)
      printed("causal.#{name}.digits5", check, digits: 5)
    end
  end

  def error_regions
    calls = %w[regression class poisson hurdle mixed incomplete].to_h { |kind| [kind, {}] }
    calls["deep"] = { new_data: X, new_y: DATA["y"].reverse, max_depth: 3, min_size: 5 }
    calls["elsewhere"] = { search_in: DATA.slice("time", "end_time") }
    %w[negative_binomial hurdle class censored].each { |kind| calls["#{kind}_new"] = new_arguments(kind).except(:new_y_upper) }
    calls.each do |name, given|
      kind = %w[deep elsewhere].include?(name) ? "regression" : name.delete_suffix("_new")
      check = model(kind).check_systematic_error_regions(table(kind), num_sign_flips: 39, k_folds: 3, **given, **CALL)
      equal_columns("regions/#{name}", check.table, "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse")
      equal("regions/#{name}.errors", check.errors)
      equal("regions/#{name}.region_of_record", check.region_of_record)
      equal_text("regions.#{name}", check.table["region"])
      printed("regions.#{name}", check)
    end
  end

  def extrapolation
    far = { "x1" => [-1, 0.2, 0.5, 3, 0.7], "x2" => [0.5, 0.5, 9, -9, 0.1], "g" => X["g"].first(5) }
    %w[regression multiclass mixed heteroskedastic class_parts ordinal quantile incomplete].each do |kind|
      rows = kind == "incomplete" ? GAPS.transform_values { |v| v.first(5) } : far
      check = model(kind).check_extrapolation(table(kind), rows, num_threads: THREADS)
      name = "extrapolation/#{kind}"
      equal("#{name}.dissimilarity", check.table["dissimilarity"])
      equal("#{name}.flagged", check.table["flagged"].map { |f| { true => 1.0, false => 0.0, nil => Float::NAN }.fetch(f) })
      equal("#{name}.nearest", check.table["nearest"].map { |row| row + 1 }) # from 0 here
      equal("#{name}.training", check.training)
      equal("#{name}.threshold", [check.threshold])
      equal("#{name}.weights", check.weights.values)
      equal_text("extrapolation.#{kind}", check.table["outside"])
      printed("extrapolation.#{kind}", check)
    end
  end

  def test_loaded_models
    other = /needs the training data, which a model loaded from a file does not have: rebuild the model\./
    main = /check_calibration\(\) needs the training data, which an imported model does not have \(see bart_machine_import\): rebuild the model\./
    %w[regression mixed log class ordinal multiclass poisson hurdle].each do |kind|
      again = loaded(kind)
      refused(%w[poisson hurdle].include?(kind) ? other : main) { again.check_calibration(X) }
      # the model itself still predicts new data
      equal("calibration/#{kind}_new.statistic", again.check_calibration(nil, num_bins: 5, **new_arguments(kind), **CALL).table["statistic"])
      next unless %w[class hurdle].include?(kind)

      regions = again.check_systematic_error_regions(nil, num_sign_flips: 39, **new_arguments(kind), **CALL)
      equal("regions/#{kind}_new.statistic", regions.table["statistic"])
    end
    survival = loaded("discrete")
    equal("survival/new.estimate", survival.check_survival_predictions(nil, num_groups: 2, **new_subjects, **CALL).summary["estimate"])
    refused(other) { survival.check_survival_predictions(X) }
    refused(other) { loaded("causal").check_causal_assumptions(X) }
    refused(other) { loaded("poisson").check_posterior_predictive(X) }
    refused(/check_extrapolation\(\) needs the training data/) { loaded("regression").check_extrapolation(X, X) }
  end

  def test_what_is_refused
    y = DATA["y"].reverse
    all = { new_data: X, new_y: y }
    refused(/give the table the model was fitted to/) { model("regression").check_calibration(nil) }
    [[{ new_y: y }, "Give new_data and new_y together."], [{ new_data: X, new_y: y.first(5) }, "new_y must have a value, not missing, for each row of new_data."],
     [{ new_data: X, new_y: [nil, *y.drop(1)] }, "new_y must have a value, not missing"], [{ **all, new_y_upper: y }, "new_y_upper is for models built with censored or y_upper"],
     [{ **all, new_exposure: 1 }, "new_exposure is for count models."], [{ **all, new_data: GAPS }, "new_data has rows with missing values"],
     [{ k_folds: 81 }, "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out)."], [{ k_folds: Float::NAN }, "k_folds must be at least 2"],
     [{ folds_vec: [4] * N }, "folds_vec must have at least two folds."], [{ folds_vec: [1, 2] }, "folds_vec must have the fold of each of the 80 training rows"],
     [{ conf_level: 1 }, "conf_level"], [{ num_bins: 1 }, "num_bins"]].each do |given, message|
      refused(Regexp.new(Regexp.escape(message))) { model("regression").check_calibration(X, **given) }
    end
    refused(/new_y must be positive: the model is one of log\(y\)\./) { model("log").check_calibration(X, new_data: X, new_y: [0] * N) }
    refused(/new_y must have whole numbers: the model is of counts\./) { model("poisson").check_calibration(X, new_data: X, new_y: [0.5] * N) }
    refused(/\Anew_y has levels the model was not trained on: 3\.\z/) { model("multiclass").check_calibration(X, new_data: X, new_y: [3, *LEVEL.drop(1)]) }
    refused(/new_y must have a value, not missing/) { model("ordinal").check_calibration(X, new_data: X, new_y: [nil, *LABEL.drop(1)]) }
    refused(/check_calibration\(\) does not support quantile models \(this one was built with quantile = 0\.3\)/) { model("quantile").check_calibration(X) }
    refused(/check_calibration\(\) does not support survival models: see check_survival_predictions\(\)\./) { model("discrete").check_calibration(X) }
    refused(/this object has the class "bartMachineBCF"/) { model("bcf").check_calibration(X) }
    refused(/for the probabilities of a classification model see check_calibration\(\)\./) { model("class").check_posterior_predictive(X) }
    refused(/check_posterior_predictive\(\) does not support censored responses/) { model("censored").check_posterior_predictive(X) }
    refused(/predictions must be "in_sample" or "out_of_fold"/) { model("regression").check_posterior_predictive(X, predictions: "all") }
    refused(/binary classification models, not for ordinal ones, which have an error per level\./) { model("ordinal").check_systematic_error_regions(X) }
    refused(/does not support censored responses, whose errors are not known/) { model("censored").check_systematic_error_regions(X) }
    refused(/search_in must have a row for each of the 80 records; it has 5\./) { model("regression").check_systematic_error_regions(X, search_in: { "a" => [1] * 5 }) }
    refused(/for models of bartMachine\(\)/) { model("poisson").check_extrapolation(X, X) }
    refused(/needs a model of bart_machine_survival\(\)/) { model("regression").check_survival_predictions(X) }
    refused(/Give new_data, new_time and new_event together\./) { model("discrete").check_survival_predictions(X, new_time: DATA["time"]) }
    refused(/There are no events, so there is nothing to compare/) { model("discrete").check_survival_predictions(nil, **new_subjects, new_event: [false] * N) }
    refused(/new_event must be 1 \(or TRUE\) for an event/) { model("discrete").check_survival_predictions(nil, **new_subjects, new_event: [2] * N) }
    refused(/propensity = FALSE/) { model("causal_none").check_causal_assumptions(X, propensity: :model) }
    refused(/above 0 and below 1/) { model("causal").check_causal_assumptions(X, propensity: [0] * N) }
    refused(/a score, not missing, for each of the 80 training rows/) { model("causal").check_causal_assumptions(X, propensity: [0.5]) }
    refused(/propensity must be "model"/) { model("causal").check_causal_assumptions(X, propensity: "scores") }
    refused(/estimand must be "ATE" or "ATT" or "ATC"/) { model("causal").check_causal_assumptions(X, estimand: "LATE") }
    refused(/this object has the class "bartMachineCount"/) { model("poisson").check_causal_assumptions(X) }
  end

  def test_the_users_statistics
    run = ->(statistics) { model("poisson").check_posterior_predictive(X, statistics: statistics, num_draws: 40, **CALL) }
    refused(/The statistic "two" must return one number for a vector of responses\./) { run.call({ two: ->(_) { [1, 2] } }) }
    refused(/not defined for the data or for a simulated set: none\./) { run.call({ none: ->(_) { Float::NAN } }) }
    refused(/mine/, RangeError) { run.call(->(_) { raise RangeError, "mine" }) }
    refused(/statistics must have names of statistics \(mean, variance, skewness, min, max, share_zeros\)/) { run.call("median") }
    refused(/names of statistics or functions/) { run.call([3]) }
    # a function that sorts its argument changes nothing for the others
    largest = run.call([{ a: ->(y) { y.sort!.last } }, { b: ->(y) { y.first } }])
    assert_equal COUNTS.max, largest.table["observed"][0]
    assert_equal COUNTS.first, largest.table["observed"][1]
  end

  def test_stopping_and_threads
    stop = { k_folds: Float::INFINITY, progress: ->(_) { false } }
    %w[regression mixed ordinal multiclass poisson hurdle].each { |kind| assert_raises(B::Interrupted) { model(kind).check_calibration(X, **stop) } }
    assert_raises(B::Interrupted) { model("causal").check_causal_assumptions(X, **stop) }
    one, two = [1, 2].map { |threads| model("mixed").check_calibration(X, seed: 3, k_folds: 3, num_threads: threads) }
    assert_equal one.to_h.inspect, two.to_h.inspect # as text: a NaN is not equal to itself
    shares = []
    model("mixed").check_calibration(X, k_folds: 3, progress: ->(share) { shares << share }, **CALL)
    assert(shares.any? && shares.all? { |share| share.between?(0, 1) })
  end

  def test_the_figures_and_the_texts
    few = { k_folds: 3, **CALL }
    mixed = model("mixed")
    calibration = mixed.check_calibration(X, **few)
    figures = [calibration, model("ordinal").check_calibration(X, **few), model("poisson").check_posterior_predictive(X, **CALL), mixed.check_systematic_error_regions(X, **few),
               mixed.check_extrapolation(X, X)].map(&:figure)
    survival = model("discrete").check_survival_predictions(X, **few)
    causal = model("causal").check_causal_assumptions(X, **few)
    assert_equal [%w[brier risk_groups], %w[overlap balance sensitivity]], [survival.figures.keys, causal.figures.keys]
    assert_nil survival.figure
    [*figures, *survival.figures.values, *causal.figures.values].each do |figure|
      assert_instance_of B::Figure, figure
      panels = figure.description.first["panels"]
      assert(panels.any? && panels.all? { |panel| panel["layers"].any? })
      assert_equal 800 * [600, 230 * panels.size].max * 4, figure.pixels.bytesize
    end
    without = mixed.check_calibration(X, plot: false, **few)
    assert_nil without.figure
    assert_equal calibration.figure.description, without.plot.description
    density = mixed.log_predictive_density(X, **few)
    assert_equal [nil, nil, nil], [density.figure, density.plot, density.bins]
    assert_equal density.text + "\n", capture_io { puts density, "" }.first
    assert_match(/log_predictive_density: table, pointwise, folds/, density.inspect)
  end
end
