require_relative "helper"
require "timeout"
begin
  require "matrix"
rescue LoadError
  nil
end

class TestModel < Minitest::Test
  MODEL = BartMachine.bart_machine(X, Y, **SMALL)

  def error_message(error, &block) = assert_raises(error, &block).message

  def test_versions_and_defaults
    # the gem's major.minor is the engine's (2.4.x holds the engine of 2.4); the patch number is the gem's own
    assert_equal BartMachine.engine_version.split(".").first(2), BartMachine::VERSION.split(".").first(2)
    assert_match(/\A\d+\.\d+\.\d+\z/, BartMachine.engine_version)
    defaults = BartMachine.default_options
    assert_equal [50, [2.5, 2.5, 4.0], nil, -1], defaults.values_at(:num_trees, :mh_prob_steps, :seed, :sparse)
    assert_equal MODEL.to_bytes, BartMachine.bart_machine(X, Y, **defaults, **SMALL).to_bytes
  end

  def test_results_have_the_documented_shapes
    assert_equal %w[x1 x2 x3], MODEL.features
    draws = MODEL.bart_machine_get_posterior(X)
    assert_equal [80, 40], [draws.size, draws.first.size]
    draws.zip(MODEL.predict(X)) { |row, mean| assert_in_delta mean, row.sum / 40, 1e-9 }
    credible, future = MODEL.calc_credible_intervals(X, conf_level: 0.5), MODEL.calc_prediction_intervals(X, conf_level: 0.5)
    assert(credible.all? { |low, high| low <= high })
    assert_operator future.sum { |low, high| high - low }, :>, credible.sum { |low, high| high - low }
    simulated = MODEL.calc_prediction_intervals(X, conf_level: 0.5, num_draws_per_row: 50)
    assert_equal 80, simulated.size
    refute_equal future, simulated
    assert_equal 40, MODEL.get_sigsqs.size
    shares = MODEL.get_var_props_over_chain
    assert_in_delta 1, shares.values.sum, 1e-12
    assert_equal "x1", shares.max_by(&:last).first
    counts = MODEL.interaction_counts
    assert_equal [3, 3, 0], [counts.size, counts[0].size, counts[2][0]]
    assert_operator MODEL.convergence.rhat, :>, 0.9
    assert_operator MODEL.convergence.ess_bulk, :>, 0
    assert_includes MODEL.inspect, "regression, 10 trees, 40 draws, 3 features"
  end

  def test_partial_dependence
    result = MODEL.pd_plot(X, :x1, [0.1, 0.9])
    draws = result.averages
    assert_equal [[0.1, 0.9], "x1"], [result.values, result.figure.description[0]["panels"][0]["x_label"][/x1/]]
    assert_nil MODEL.pd_plot(X, :x1, [0.1, 0.9], plot: false).figure
    assert_equal [2, 40], [draws.size, draws[0].size]
    assert_operator draws[1].sum, :>, draws[0].sum + 40
    assert_equal draws, MODEL.pd_plot(X, 0, [0.1, 0.9]).averages
    ["x9", 3, -1].each { |wrong| assert_match(/there is no feature/, error_message(ArgumentError) { MODEL.pd_plot(X, wrong, [1]) }) }
    assert_match(/no value/, error_message(ArgumentError) { MODEL.pd_plot(X, 0, []) })
  end

  def test_the_errors_of_new_data
    new, y = X.last(30), Y.last(30)
    r = MODEL.bart_predict_for_test_data(new, y)
    assert_equal %w[y_hat e L1_err L2_err rmse PseudoRsq], r.keys
    assert_equal [MODEL.predict(new), y.zip(MODEL.predict(new)).map { |a, b| a - b }], r.values_at("y_hat", "e")
    assert_equal BartMachine.regression_errors(y, r["y_hat"]), r.slice("L1_err", "L2_err", "rmse", "PseudoRsq")
    labels = Y.map { |v| v > 2 ? "yes" : "no" }
    model = BartMachine.bart_machine(X, labels, **SMALL)
    [0.5, 0.8].each do |cut|
      r = model.bart_predict_for_test_data(new, labels.last(30), prob_rule_class: cut)
      assert_equal %w[y_hat p_hat counts misclassification_error brier_score log_loss], r.keys
      assert_equal [model.predict_class(new, prob_rule_class: cut), model.predict(new)], r.values_at("y_hat", "p_hat")
      assert_in_delta r["y_hat"].zip(labels.last(30)).count { |a, b| a != b } / 30.0, r["misclassification_error"], 1e-12
      assert_equal r["y_hat"].zip(labels.last(30)).count(%w[yes yes]), r["counts"][0][0]
    end
    assert_match(/was not trained on: maybe/, error_message(ArgumentError) { model.bart_predict_for_test_data(new, ["maybe"] * 30) })
    loaded = BartMachine.from_bytes(model.to_bytes)
    assert_equal model.bart_predict_for_test_data(new, labels.last(30)), loaded.bart_predict_for_test_data(new, labels.last(30))
    loaded = BartMachine.from_bytes(model.to_bytes(version: 2))
    assert_match(/no labels of its classes/, error_message(ArgumentError) { loaded.bart_predict_for_test_data(new, labels.last(30)) })
  end

  def test_the_names_are_rs
    %i[fit fit_cv fit_array fit_multiclass fit_extended fit_bcf load cross_validate permutation_test select_variables var_importance interactions average_prediction
       model_matrix build_info].each { |name| refute_respond_to BartMachine, name }
    %i[posterior credible_intervals prediction_intervals partial_dependence sigsqs split_counts inclusion_proportions node_table same_leaf projection_weights
       convergence_diagnostics save].each { |name| refute_respond_to MODEL, name }
    %i[y_vs_yhat convergence_diagnostics partial_dependence].each { |name| refute_respond_to BartMachine::Plots, name }
    [BartMachine::BcfModel, BartMachine::WrapperModel].each { |kind| refute kind.method_defined?(:summary_text) }
    refute BartMachine::BcfModel.method_defined?(:predict)
  end

  def test_every_option_is_used
    changes = { num_trees: 11, num_burn_in: 21, num_samples: 42, alpha: 0.5, beta: 1, k: 3, q: 0.75, nu: 10, mh_prob_steps: [1, 1, 1], num_chains: 1, thin: 2,
                num_cuts: 5, dispersed_starts: true, change_any_node: true, sample_k: 1, sparse: false, num_warm_start: 2, s_sq_y: "var", sig_sq_est: 5,
                seed: 4, cov_prior_vec: [1, 5, 1], interaction_constraints: [[:x1], [1, 2]] }
    changes.each { |name, value| refute_equal MODEL.to_bytes, BartMachine.bart_machine(X, Y, **SMALL, name => value).to_bytes, name }
    missing = X.each_with_index.map { |row, i| i % 5 == 0 ? [row[0], nil, row[2]] : row }
    assert_equal %w[x1 x2 x3 M_x2], BartMachine.bart_machine(missing, Y, use_missing_data: true, missing_indicators: true, **SMALL).features
    levels = { "x" => X.map(&:first), "f" => Array.new(80) { |i| "level #{i % 7}" } }
    assert_equal %w[x f_order_1 f_order_2 f_order_3], BartMachine.bart_machine(levels, Y, factor_orders: 3, **SMALL).features
    assert_equal BartMachine.default_options.keys.sort, (changes.keys + %i[use_missing_data missing_indicators factor_orders keep_leaf_y_avg response_transform quantile nonparametric_errors error_prior constant_variance_share]).sort
  end

  def test_missing_values_and_levels_of_new_data
    model = BartMachine.bart_machine_load(REFERENCES["classification"].path)
    full = { "x1" => [0.5025, 0.5, 0.1, 0.7], "x2" => [0.1026, 0.2, 0.3, 0.3], "group" => [nil, "red", "green", "blue"] }
    together = model.predict(full)
    4.times { |i| assert_equal together[i], model.predict(full.transform_values { |v| [v[i]] }).first }
    unseen = model.predict({ "x1" => [0.5025], "x2" => [0.1026], "group" => ["violet"] })
    refute_equal together[0], unseen[0]
    assert_equal unseen, model.predict({ x1: [0.5025], x2: [0.1026], group: [:another] })
  end

  def test_matrix
    skip "the gem matrix is not installed" unless defined?(Matrix)
    assert_equal MODEL.to_bytes, BartMachine.bart_machine(Matrix[*X], Y, **SMALL).to_bytes
    assert_equal MODEL.predict(X), MODEL.predict(Matrix[*X])
  end

  def test_levels_are_sorted_by_bytes
    f = %w[é z a Z] * 20
    model = BartMachine.bart_machine({ "f" => f.map { |v| v.encode("UTF-16LE") }, "ok" => Array.new(80, &:even?) }, Y, **SMALL)
    assert_equal({ "f" => %w[Z a z é], "ok" => nil }, model.columns)
    assert_equal Encoding::UTF_8, model.features.last.encoding
  end

  def test_classes
    middle = Y.sum / Y.size
    labels = Y.map { |v| v > middle ? "yes" : "no" }
    model = BartMachine.bart_machine(X, labels, **SMALL)
    assert_equal %w[no yes], model.classes
    assert_operator model.predict_class(X).zip(labels).count { |a, b| a == b }, :>, 64
    other = BartMachine.bart_machine(X, labels, positive_class: "no", **SMALL)
    assert_equal %w[yes no], other.classes
    assert_equal [false, true], BartMachine.bart_machine(X, Y.map { |v| v > middle }, **SMALL).classes
    numbers = BartMachine.bart_machine(X, Y.map { |v| v > middle ? 10 : 9 }, classification: true, **SMALL)
    assert_equal [[9, 10], model.to_bytes(version: 2)], [numbers.classes, numbers.to_bytes(version: 2)]
    again = Marshal.load(Marshal.dump(model))
    assert_equal [model.to_bytes, model.classes], [again.to_bytes, again.classes]
    assert_match(/two classes, and has 1/, error_message(ArgumentError) { BartMachine.bart_machine(X, ["a"] * 80) })
    assert_match(/positive_class/, error_message(ArgumentError) { BartMachine.bart_machine(X, labels, positive_class: "maybe") })
    assert_match(/no classes/, error_message(ArgumentError) { BartMachine.from_bytes(MODEL.to_bytes, classes: %w[a b]) })
  end

  def test_the_file_has_the_labels
    middle = Y.sum / Y.size
    fitted = ->(a, b) { BartMachine.bart_machine(X, Y.map { |v| v > middle ? b : a }, classification: true, **SMALL) }
    model = fitted.call("no", "yes")
    loaded = BartMachine.from_bytes(model.to_bytes)
    assert_equal [%w[no yes], model.predict_class(X), model.to_bytes], [loaded.classes, loaded.predict_class(X), loaded.to_bytes]
    # labels that contradict the file
    message = error_message(ArgumentError) { BartMachine.from_bytes(model.to_bytes, classes: %w[yes no]) }
    assert_match(/the classes of the model are "yes", whose probability it predicts, and "no".*in the other order/, message)
    assert_match(/the labels given are "b" and "a"/, error_message(ArgumentError) { BartMachine.from_bytes(model.to_bytes, classes: %w[a b]) })
    # labels are text in the file: given again they have their types, and Marshal keeps them
    { [9, 10] => %w[9 10], [false, true] => %w[false true], [0.5, 2.0] => %w[0.5 2], ["", "\u662f \u{1f333}"] => ["", "\u662f \u{1f333}"] }.each do |kinds, texts|
      typed = fitted.call(*kinds)
      assert_equal texts, BartMachine.from_bytes(typed.to_bytes).classes
      assert_equal [kinds] * 2, [BartMachine.from_bytes(typed.to_bytes, classes: kinds), Marshal.load(Marshal.dump(typed))].map(&:classes)
    end
  end

  def test_files_without_labels
    middle = Y.sum / Y.size
    model = BartMachine.bart_machine(X, Y.map { |v| v > middle ? "yes" : "no" }, **SMALL)
    [1, 2].each do |version|
      saved = model.to_bytes(version: version)
      loaded = BartMachine.from_bytes(saved)
      assert_nil loaded.classes
      assert_equal [model.predict(X), saved, model.to_bytes(version: 2)], [loaded.predict(X), loaded.to_bytes(version: version), loaded.to_bytes]
      assert_match(/no labels of its classes/, error_message(ArgumentError) { loaded.predict_class(X) })
      named = BartMachine.from_bytes(saved, classes: %w[no yes])
      assert_equal [model.predict_class(X), model.to_bytes], [named.predict_class(X), named.to_bytes]
      assert_match(/version/, error_message(ArgumentError) { loaded.to_bytes(version: 3) })
    end
  end

  def test_damaged_labels_are_refused
    middle = Y.sum / Y.size
    head = BartMachine.bart_machine(X, Y.map { |v| v > middle ? "b" : "a" }, **SMALL).to_bytes[0...-26] # without the number of labels, and the two with their lengths
    file = ->(labels) { head + [labels.size].pack("q<") + labels.map { |l| [l.bytesize].pack("q<") + l.b }.join }
    assert_equal %w[a b], BartMachine.from_bytes(file.call(%w[b a])).classes
    [[], %w[a], %w[a b c], %w[a a], ["a", "\xFF"], ["\xC3(", "a"], ["a\0b", "a"]].each do |labels|
      assert_match(/label/, error_message(ArgumentError) { BartMachine.from_bytes(file.call(labels)) })
    end
    longer = head + [2, 1].pack("q<2") + "a" + [10**6].pack("q<") + "b"
    assert_match(/cut short/, error_message(ArgumentError) { BartMachine.from_bytes(longer) })
  end

  def test_cross_validation
    folds = Array.new(80) { |i| i % 4 } # from 0
    cv = BartMachine.k_fold_cv(X, Y, { k: [1, 2, 3], num_trees: [5, 10] }, k_folds: 4, folds_vec: folds, **SMALL)
    assert_equal [6, { k: 1, num_trees: 10 }, 80, 6], [cv.points.size, cv.points[1], cv.predictions.size, cv.predictions[0].size]
    one = BartMachine.k_fold_cv(X, Y, k_folds: 4, folds_vec: folds, **SMALL, num_threads: 1)
    assert_equal [{}], one.points
    assert_equal cv.predictions.map { |row| row[3] }, one.predictions.map(&:first) # k = 2 and 10 trees are the options
    assert_match(/cannot be in the grid/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, { thin: [1] }) })
    assert_match(/fold must be/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, k_folds: 3, folds_vec: folds, **SMALL) }) # 3 is not a fold
    assert_match(/fold must be/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, k_folds: 4, folds_vec: folds.map { |f| f + 1 }, **SMALL) })
  end

  def test_cross_validation_with_a_list_of_points
    folds = Array.new(80) { |i| i % 4 }
    grid = BartMachine.k_fold_cv(X, Y, { k: [1, 2, 3], num_trees: [5, 10] }, k_folds: 4, folds_vec: folds, **SMALL)
    list = BartMachine.k_fold_cv(X, Y, grid.points, k_folds: 4, folds_vec: folds, **SMALL)
    assert_equal grid.points, list.points
    assert_equal grid.predictions, list.predictions
    pairs = [{ nu: 3, q: 0.9 }, { nu: 10, q: 0.75 }]
    paired = BartMachine.k_fold_cv(X, Y, pairs, k_folds: 4, folds_vec: folds, **SMALL)
    assert_equal [pairs, 80, 2], [paired.points, paired.predictions.size, paired.predictions[0].size]
    assert_match(/no points/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, [], **SMALL) })
    assert_match(/same names/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, [{ k: 1 }, { nu: 3 }], **SMALL) })
    assert_match(/cannot be in the grid/, error_message(ArgumentError) { BartMachine.k_fold_cv(X, Y, [{ thin: 1 }], **SMALL) })
  end

  def test_permutation_test
    test = BartMachine.cov_importance_test(X, Y, :x1, num_permutations: 19, **SMALL)
    assert_equal [0.05, 19], [test.p_value, test.permuted_fits.size]
    assert_operator test.fit, :>, test.permuted_fits.max
    assert_operator BartMachine.cov_importance_test(X, Y, ["x2", 2], num_permutations: 9, **SMALL).p_value, :>, 0.1
    assert_equal 0.1, BartMachine.cov_importance_test(X, Y, num_permutations: 9, **SMALL).p_value
    assert_match(/there is no column/, error_message(ArgumentError) { BartMachine.cov_importance_test(X, Y, "x7") })
  end

  def test_variable_selection
    chosen = BartMachine.var_selection_by_permute(X, Y, num_replicates: 3, num_permutations: 30, num_trees: 10, num_threads: THREADS,
                                                options: { num_burn_in: 20, num_samples: 40, num_chains: 2, seed: 3 })
    assert_equal %w[x1 x2 x3], chosen.inclusion_proportions.keys
    [chosen.local, chosen.global_max, chosen.global_se].each { |rule| assert_includes rule, "x1" }
  end

  def test_errors
    {
      /num_trees must be at least 1/ => -> { BartMachine.bart_machine(X, Y, num_trees: 0) },
      /factor_orders/ => -> { BartMachine.bart_machine(X, Y, factor_orders: -1) },
      /s_sq_y/ => -> { BartMachine.bart_machine(X, Y, s_sq_y: "ols") },
      /no option trees/ => -> { BartMachine.bart_machine(X, Y, trees: 1) },
      /seed is beyond/ => -> { BartMachine.bart_machine(X, Y, seed: 2**40) },
      /80 rows and the response 79/ => -> { BartMachine.bart_machine(X, Y[1..]) },
      /different lengths/ => -> { BartMachine.bart_machine({ a: [1, 2], b: [1] }, [1, 2]) },
      /Hash of columns or an Array of rows/ => -> { BartMachine.bart_machine([1, 2], [1, 2]) },
      /response has missing/ => -> { BartMachine.bart_machine(X, [nil] + Y[1..]) },
      /response has missing or infinite/ => -> { BartMachine.bart_machine(X, [Float::NAN] + Y[1..]) },
      /set use_missing_data/ => -> { BartMachine.bart_machine([[nil, 1, 2]] + X[1..], Y) },
      /without use_missing_data/ => -> { MODEL.predict([[1, nil, 2]]) },
      /2 columns and the model was built with 3/ => -> { MODEL.predict([[1, 2]]) },
      /no column "x2"/ => -> { MODEL.predict({ x1: [1], x3: [1] }) },
      /must not be a factor/ => -> { MODEL.predict({ x1: [1], x2: ["a"], x3: [1] }) },
      /data are empty/ => -> { MODEL.predict([]) },
      /conf_level/ => -> { MODEL.calc_credible_intervals(X, conf_level: 95) },
      /not a file/ => -> { BartMachine.from_bytes("something else") },
      /damaged/ => -> { BartMachine.from_bytes(MODEL.to_bytes[..-9]) }
    }.each { |expected, call| assert_match expected, error_message(ArgumentError, &call) }
    assert_match(/num_trees has a value of the wrong type/, error_message(TypeError) { BartMachine.bart_machine(X, Y, num_trees: "many") })
    assert_match(/only numbers/, error_message(TypeError) { BartMachine.bart_machine({ a: [1, "b"] }, [1, 2]) })
    assert_raises(Errno::ENOENT) { BartMachine.bart_machine_load("there is no such file") }
  end

  LONG = { **SMALL, num_samples: 1_000_000 }.freeze

  def test_progress_stops_a_fit
    shares = []
    BartMachine.bart_machine(X, Y, progress: ->(share) { shares << share }, **SMALL, num_samples: 2000)
    refute_empty shares
    assert_equal shares.sort, shares
    assert_operator shares.last, :<=, 1
    assert_raises(BartMachine::Interrupted) { BartMachine.bart_machine(X, Y, progress: ->(_) { false }, **LONG) }
    assert_match(/of the user/, error_message(KeyError) { BartMachine.bart_machine(X, Y, progress: ->(_) { raise KeyError, "of the user" }, **LONG) })
    assert_equal :thrown, (catch(:out) { BartMachine.bart_machine(X, Y, progress: ->(_) { throw :out, :thrown }, **LONG) })
  end

  def test_ruby_interrupts_a_call
    start = Process.clock_gettime(Process::CLOCK_MONOTONIC)
    assert_raises(Timeout::Error) { Timeout.timeout(0.5) { BartMachine.bart_machine(X, Y, **LONG) } }
    thread = Thread.new { BartMachine.bart_machine(X, Y, **LONG) }
    thread.report_on_exception = false
    sleep 0.3 # other threads run during a fit
    thread.kill
    assert thread.join(10)
    many = X * 20_000
    assert_raises(Timeout::Error) { Timeout.timeout(5) { loop { MODEL.predict(many, num_threads: 1) } } }
    assert_operator Process.clock_gettime(Process::CLOCK_MONOTONIC) - start, :<, 40
    assert_equal 80, MODEL.predict(X).size
  end

  def test_ctrl_c_and_signals_that_do_not_stop
    # Windows has no SIGUSR1, and Process.kill("INT") at oneself is not a console Ctrl+C there
    skip "no SIGUSR1 on this system" unless Signal.list.key?("USR1")
    handled = 0
    old = trap("USR1") { handled += 1 }
    killer = Thread.new { sleep 0.3; Process.kill("USR1", Process.pid); sleep 0.4; Process.kill("INT", Process.pid) }
    assert_raises(Interrupt) { BartMachine.bart_machine(X, Y, **LONG) }
    killer.join
    assert_equal 1, handled # its handler ran during the fit, which went on
  ensure
    trap("USR1", old || "DEFAULT") if Signal.list.key?("USR1")
  end

  def test_several_threads_use_a_model
    expected = MODEL.predict(X)
    assert_equal [expected] * 8, Array.new(8) { Thread.new { MODEL.predict(X, num_threads: 1) } }.map(&:value)
  end

  # regression_errors and classification_errors: R's names, and the numbers of the engine's errors (R's bart_errors_cpp) with ==
  def test_errors_are_the_engines
    core = BartMachine.const_get(:Core)
    y = [1.0, 2.0, 3.0, 5.0]
    prediction = [1.0, 2.5, 4.0, 4.0]
    errors = BartMachine.regression_errors(y, prediction)
    assert_equal %w[L1_err L2_err rmse PseudoRsq], errors.keys
    assert_equal core.regression_errors(y.pack("d*"), prediction.pack("d*")).unpack("d*"), errors.values
    assert_equal [2.5, 2.25], errors.values_at("L1_err", "L2_err")
    assert_in_delta 1 - (2.25 / 8.75), errors["PseudoRsq"], 1e-15
    prob = [0.9, 0.2, 0.4, 0.6, 0.7]
    errors = BartMachine.classification_errors([true, false, true, false, true], prob)
    counts, values = core.classification_errors([1.0, 0.0, 1.0, 0.0, 1.0].pack("d*"), prob.pack("d*"), 0.5)
    assert_equal [[2, 1], [1, 1]], errors["counts"] # actual by predicted, the class of the probabilities first
    assert_equal counts.unpack("l*").each_slice(2).to_a, errors["counts"]
    assert_equal values.unpack("d*"), errors.values_at("misclassification_error", "brier_score", "log_loss")
    assert_equal 0.4, errors["misclassification_error"]
    assert_equal [[2, 1], [0, 2]], BartMachine.classification_errors([1, 0, 1, 0, 1], prob, prob_rule_class: 0.65)["counts"]
    assert_raises(ArgumentError) { BartMachine.regression_errors(y, prediction.first(3)) }
    assert_raises(ArgumentError) { BartMachine.classification_errors([2, 0], [0.1, 0.2]) }
    cv = BartMachine.k_fold_cv(X, Y, k_folds: 3, **SMALL)
    oof = cv.predictions.map(&:first)
    assert_equal core.regression_errors(Y.pack("d*"), oof.pack("d*")).unpack("d*"), BartMachine.regression_errors(Y, oof).values
  end

  # predict_bart_machine_arr: R's predict() of a bartMachineArr, by the engine
  def test_average_prediction_is_the_engines
    core = BartMachine.const_get(:Core)
    second = BartMachine.bart_machine(X, Y, **SMALL.merge(seed: 99))
    assert_equal MODEL.predict(X), BartMachine.predict_bart_machine_arr([MODEL, MODEL], X)
    assert_equal MODEL.predict(X), BartMachine.predict_bart_machine_arr([MODEL], X)
    both = BartMachine.predict_bart_machine_arr([MODEL, second], X, num_threads: 1)
    data, rows = MODEL.send(:table, X)
    assert_equal core.average_prediction([MODEL.core, second.core], data, rows, 2).unpack("d*"), both
    refute_equal MODEL.predict(X), both
    MODEL.predict(X).zip(second.predict(X), both).each { |a, b, m| assert_in_delta((a + b) / 2, m, 1e-12) }
    other = BartMachine.bart_machine(X.map { |row| row.first(2) }, Y, **SMALL)
    assert_raises(ArgumentError) { BartMachine.predict_bart_machine_arr([MODEL, other], X) }
    classifier = BartMachine.bart_machine(X, Y.map { |v| v > 2 }, **SMALL)
    assert_raises(ArgumentError) { BartMachine.predict_bart_machine_arr([MODEL, classifier], X) }
    assert_raises(ArgumentError) { BartMachine.predict_bart_machine_arr([], X) }
  end
end
