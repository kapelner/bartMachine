require "fileutils"
require "tmpdir"
require "zlib"
require_relative "helper"
require_relative "test_extended"
require_relative "test_studies"

# The checks of the assumptions about the noise, the numbers of R's summary(), tidy(), glance() and augment(), and the messages of the extended models, against
# bindings/reference/checks (what R gives, make_checks_reference.R): numbers with ==, but R's own shapiro.test() and t.test() to 1e-9
class TestChecks < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "checks")
  WANT = %w[regression classification multiclass extended causal].to_h do |kind|
    lines = File.readlines(File.join(FOLDER, "#{kind}.txt"), chomp: true).map { |line| line.split(" ") }
    [kind, lines.to_h { |name, *numbers| [name, numbers.map { |v| v == "nan" ? Float::NAN : Float(v) }] }]
  end
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  TESTS = %w[breusch_pagan white bart ljung_box durbin_watson bart_order groups bart_groups morans_i bart_coordinates shapiro_wilk t_test_mean_zero].freeze
  FROM_R = %w[normality_p_val zero_mean_p_val].freeze

  def same(want, actual, name, tolerance: 0)
    actual = actual.is_a?(Array) ? actual : [actual]
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    actual = actual.map { |v| { true => 1, false => 0 }.fetch(v, v) }
    assert_equal want.size, actual.size, name
    want.zip(actual) { |a, b| assert a == b || (a.nan? && b.to_f.nan?) || (a - b).abs <= tolerance * a.abs, "#{name}: #{a} #{b}" }
  end

  def same_check(name, check)
    want = WANT["regression"]
    same(want["#{name}.test"], check.table["test"].map { |test| TESTS.index(test) }, name)
    %w[statistic df p_value n].each do |column|
      assert_equal want.key?("#{name}.#{column}"), check.table.key?(column)
      same(want["#{name}.#{column}"], check.table[column], column, tolerance: name == "normality" ? 1e-9 : 0) if check.table.key?(column)
    end
    same(want["#{name}.residuals"], check.residuals, name)
  end

  # Every number of the reference is there, and nothing else but what is no number of R's list
  def same_list(kind, name, list)
    want = WANT[kind].select { |key, _| key.start_with?("#{name}.") }.transform_keys { |key| key.delete_prefix("#{name}.") }
    refute_empty want
    assert_empty list.keys - want.keys - %w[version pred_type rhat_of time_to_build num_cores multiclass_method classes]
    want.each { |key, values| same(values, list.fetch(key), "#{name}.#{key}", tolerance: FROM_R.include?(key) ? 1e-9 : 0) }
  end

  def test_the_checks_have_the_plots_of_r
    ref = REFERENCES["regression"]
    model = BartMachine.bart_machine(ref.x, ref.y, num_threads: 2, **ref.options)
    variance = ->(**o) { model.check_assumption_homoskedasticity(ref.x, tests: "white", seed: 1, **o) }
    { "Sample" => ->(**o) { model.check_assumption_error_normality(**o) }, "Fitted Values" => variance,
      "Actual Values" => ->(**o) { variance.call(hetero_plot: "ys", **o) } }.each do |name, call|
      check, without = call.call, call.call(plot: false)
      panel, *none = check.figure.description[0]["panels"]
      assert_empty none
      assert_equal name != "Sample", panel["title"].include?("Assessment of Heteroskedasticity")
      assert_equal name, panel["x_label"] unless name == "Sample"
      assert_nil without.figure
      assert_equal [check.table.to_s, check.residuals], [without.table.to_s, without.residuals]
    end
    # as in R, the plot is of the residuals that were tested
    points = ->(check) { check.figure.description[0]["panels"][0]["layers"].select { |layer| layer["y"] }.max_by { |layer| layer["y"].size } }
    inside, folds = variance.call, variance.call(residuals: "out_of_fold", k_folds: 3)
    refute_equal inside.residuals, folds.residuals
    [inside, folds].each { |check| assert_equal [check.fitted, check.residuals], points.call(check).values_at("x", "y") }
    against_y = points.call(variance.call(residuals: "out_of_fold", k_folds: 3, hetero_plot: "ys"))
    assert_equal folds.residuals, against_y["y"]
    against_y["x"].zip(ref.y) { |a, b| assert_in_delta a, b, 1e-9 }
    assert_nil model.check_assumption_independence(order: ref.y, tests: "ljung_box").figure
    assert_match(/hetero_plot/, assert_raises(ArgumentError) { variance.call(hetero_plot: "x") }.message)
    %i[check_homoskedasticity check_independence check_error_normality].each do |name|
      refute_respond_to model, name
      refute BartMachine::ExtendedModel.method_defined?(name)
    end
    refute_respond_to BartMachine::Plots, :error_assumptions
  end

  def test_the_checks_are_rs
    ref = REFERENCES["regression"]
    model = BartMachine.bart_machine(ref.x, ref.y, num_threads: 2, **ref.options)
    want = WANT["regression"]
    small = { num_permutations: 19, num_trees: 5, seed: 3, num_threads: THREADS }
    check = model.check_assumption_homoskedasticity(ref.x, **small)
    same_check("homoskedasticity", check)
    ref.y.each_with_index { |y, i| assert_in_delta y - check.fitted[i], check.residuals[i], 1e-12 }
    same_check("homoskedasticity_folds", model.check_assumption_homoskedasticity(ref.x, residuals: "out_of_fold", k_folds: 4, **small))
    assert_equal({ "white" => want["homoskedasticity.p_value"][1] }, model.check_assumption_homoskedasticity(ref.x, tests: "white", **small).p_values)
    structures = { order: want["order"], groups: ref.x["group"], coordinates: ref.x["x1"].zip(ref.x["x2"]) }
    small = { num_permutations: 99, bart_permutations: 19, num_trees: 5, seed: 4, num_threads: THREADS }
    check = model.check_assumption_independence(**structures, **small)
    same_check("independence", check)
    assert_equal %w[order order order groups groups coordinates coordinates], check.table["structure"]
    same_check("independence_some", model.check_assumption_independence(**structures, tests: %w[morans_i ljung_box], max_lag: 3, k_neighbors: 4, **small))
    same_check("normality", model.check_assumption_error_normality)
    assert_equal %w[test statistic p_value n], model.check_assumption_error_normality.to_s.lines.first.split
    refusals(model, ref.x)
  end

  def refusals(model, x)
    assert_match(/no test/, assert_raises(ArgumentError) { model.check_assumption_homoskedasticity(x, tests: ["nothing"]) }.message)
    assert_match(/k_folds/, assert_raises(ArgumentError) { model.check_assumption_homoskedasticity(x, residuals: "out_of_fold", k_folds: 1) }.message)
    assert_match(/structure/, assert_raises(ArgumentError) { model.check_assumption_independence }.message)
    assert_match(/order/, assert_raises(ArgumentError) { model.check_assumption_independence(order: [1, 2]) }.message)
    assert_match(/missing/, assert_raises(ArgumentError) { model.check_assumption_independence(groups: [nil, *x["group"].drop(1)]) }.message)
    assert_raises(BartMachine::Interrupted) { model.check_assumption_homoskedasticity(x, progress: ->(_) { false }) }
    loaded = BartMachine.from_bytes(model.to_bytes)
    assert_match(/loaded model/, assert_raises(ArgumentError) { loaded.check_assumption_homoskedasticity(x) }.message)
    assert_match(/loaded model/, assert_raises(ArgumentError) { loaded.check_assumption_error_normality }.message)
  end

  def test_the_check_with_missing_values_is_rs
    x = REFERENCES["classification"].x
    model = BartMachine.bart_machine(x, WANT["regression"]["y_missing"], num_trees: 10, num_burn_in: 50, num_samples: 100, num_chains: 2, seed: 12, use_missing_data: true,
                                                                missing_indicators: true, num_threads: 2)
    same_check("homoskedasticity_missing", model.check_assumption_homoskedasticity(x, num_permutations: 19, num_trees: 5, seed: 3, num_threads: THREADS))
  end

  REFERENCES.each do |kind, ref|
    define_method("test_summary_tidy_and_glance_are_rs_#{kind}") do
      model = BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: 2, **ref.options)
      loaded = BartMachine.from_bytes(model.to_bytes)
      same_list(kind, "summary", model.summary_values)
      same_list(kind, "summary_loaded", loaded.summary_values)
      assert_equal [kind, BartMachine.engine_version], model.summary_values.values_at("pred_type", "version")
      { "tidy" => "splits", "tidy_trees" => "trees" }.each do |name, type|
        tidy = model.tidy(type: type)
        same(WANT[kind]["#{name}.term"], tidy["term"].map { |term| model.features.index(term) }, name)
        %w[inclusion_proportion count].each { |column| same(WANT[kind]["#{name}.#{column}"], tidy[column], column) }
      end
      same_list(kind, "glance", model.glance)
      assert_predicate loaded.glance["nobs"], :nan?
      assert_raises(ArgumentError) { model.tidy(type: "nodes") }
      assert_match(/regression/, assert_raises(ArgumentError) { model.check_assumption_error_normality }.message) if ref.classification
    end
  end

  %w[mixed mixed_class censored ordinal heteroskedastic].each do |name|
    define_method("test_summary_and_messages_of_#{name}") do
      model = nil
      out, = capture_io { model = TestExtended::MODELS[name][1].call(num_threads: 2, verbose: true, **TestExtended::OPTIONS) }
      assert_equal TEXTS[name].chomp, out.chomp
      quiet = capture_io { TestExtended::MODELS[name][1].call(num_threads: 2, **TestExtended::OPTIONS) }
      assert_equal ["", ""], quiet # nothing without verbose
      same_list("extended", "summary_#{name}", model.summary_values)
      if %w[mixed censored heteroskedastic].include?(name) # as in R, of the residuals of the whole model
        check, want = model.check_assumption_error_normality, WANT["extended"]
        %w[statistic p_value n].each { |column| same(want["normality_#{name}.#{column}"], check.table[column], column, tolerance: 1e-9) }
        same(want["normality_#{name}.residuals"], check.residuals, "residuals", tolerance: 1e-12)
        assert_match(/linear part/, assert_raises(ArgumentError) { model.trees.check_assumption_independence(order: TestExtended::X["x1"]) }.message)
      else
        assert_match(/regression/, assert_raises(ArgumentError) { model.check_assumption_error_normality }.message)
      end
      assert_equal TestExtended::N, model.glance["nobs"]
      assert_equal name == "ordinal", model.glance["rhat"].nan?
      assert_equal model.trees.tidy, model.tidy
    end
  end

  # The held-out errors of data given as test data, in the list and in the text
  def same_errors(kind, name, model, x, y)
    given = { new_data: x, new_y: y.reverse, num_threads: 2 }
    list = model.summary_values(**given)
    errors, others = list.partition { |key, _| key.start_with?("held_out") }.map(&:to_h)
    same_list(kind, name, errors)
    assert_equal model.summary_values.keys + (name == "errors_of_log" ? ["unreliable_means"] : []), others.keys
    text = model.summary(**given)
    assert_includes text, "held-out statistics (n = #{y.size}"
    refute_includes text, "held-out error:"
    assert_includes model.summary, "held-out error:"
    text
  end

  def test_the_held_out_errors_are_rs
    %w[regression classification].each do |kind|
      ref = REFERENCES[kind]
      model = BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: 2, **ref.options)
      lines = ->(text) { text.lines(chomp: true).reject { |line| line.start_with?("built in") } }
      assert_equal lines.call(File.read(File.join(Reference::FOLDER, kind, "summary_held_out.txt"))), lines.call(same_errors(kind, "errors", model, ref.x, ref.y))
      assert_equal "f(x)", model.summary_values["rhat_of"]
      assert_match(/both new_data and new_y/, assert_raises(ArgumentError) { model.summary(new_data: ref.x) }.message)
      assert_match(/one value for every row/, assert_raises(ArgumentError) { model.summary(new_data: ref.x, new_y: ref.y.drop(1)) }.message)
    end
  end

  %w[mixed mixed_class ordinal heteroskedastic of_log].each do |name|
    define_method("test_the_held_out_errors_of_#{name}") do
      y = { "mixed_class" => TestExtended::DATA["event"], "ordinal" => TestExtended::LEVELS, "of_log" => TestExtended::DATA["time"] }.fetch(name, TestExtended::Y)
      text = same_errors("extended", "errors_#{name}", TestExtended::MODELS[name][1].call(num_threads: 2, **TestExtended::OPTIONS), TestExtended::X, y)
      assert_equal name == "of_log", text.include?("on the scale of y")
    end
  end

  def test_a_censored_model_has_no_held_out_error
    model = TestExtended::MODELS["censored"][1].call(num_threads: 2, **TestExtended::OPTIONS)
    refute_includes model.summary, "held-out error:"
    assert_match(/censored/, assert_raises(ArgumentError) { model.summary(new_data: TestExtended::X, new_y: TestExtended::Y) }.message)
  end

  def test_messages_with_more_options
    %w[interval ordinal_cloglog].each do |name|
      out, = capture_io { TestExtended::MODELS[name][1].call(num_threads: 2, verbose: true, **TestExtended::OPTIONS) }
      assert_equal TEXTS[name].chomp, out.chomp
    end
    options = { **TestExtended::OPTIONS, num_trees: 7, dispersed_starts: true, thin: 2, num_cuts: 20, sig_sq_est: 2.0, use_missing_data: true, missing_indicators: true }
    out, = capture_io { BartMachine.bart_machine_extended(TestExtended::X, TestExtended::DATA["event"].map(&:to_i), random_intercepts: "g", verbose: true, **options) }
    assert_equal TEXTS["mixed_options"].chomp, out.chomp
  end

  def test_the_plot_of_y_against_the_fit_of_an_extended_model
    x, y = TestExtended::X, TestExtended::Y
    model = TestExtended::MODELS["heteroskedastic"][1].call(num_threads: 2, **TestExtended::OPTIONS)
    r = model.predict(x, conf_level: 0.9)
    { nil => [[], []], credible: r.values_at("lower", "upper"), prediction: r.values_at("prediction_lower", "prediction_upper") }.each_with_index do |(intervals, ends), kind|
      figure = BartMachine.const_get(:Core).figure_y_vs_yhat(y.pack("d*"), r["mean"].pack("d*"), ends[0].pack("d*"), ends[1].pack("d*"), kind, 0.9, true)
      assert_equal BartMachine::Figure.new([figure]).description, BartMachine::Plots.plot_y_vs_yhat(model, x, y, intervals: intervals, conf_level: 0.9).description
    end
    ordinal = TestExtended::MODELS["ordinal"][1].call(num_threads: 2, **TestExtended::OPTIONS)
    assert_match(/regression/, assert_raises(ArgumentError) { BartMachine::Plots.plot_y_vs_yhat(ordinal, x, y) }.message)
  end

  def test_tidy_and_augment_of_a_causal_forest
    x, z, y = TestExtended::X, *TestExtended::DATA.values_at("treatment", "y")
    want = TestExtended.numbers("bcf")
    model = BartMachine.bart_machine_bcf(x, z, y, num_effect_trees: 5, num_threads: 2, **TestExtended::OPTIONS)
    [model.tidy, model.tidy(conf_level: 0.95)].each do |tidy|
      same(want["causal.estimates"], tidy.values_at("estimate", "std.error", "conf.low", "conf.high").flatten, "tidy")
      same(want["causal.num_averaged"], tidy["n"], "n")
    end
    assert_operator model.tidy(conf_level: 0.5)["conf.low"][0], :>, model.tidy["conf.low"][0]
    data, r = model.augment(x, z), model.fit_results
    assert_equal r["cate_mean"], data[".cate"]
    assert_equal(z.each_with_index.map { |t, i| r[t == 1 ? "mu_1" : "mu_0"][i] }, data[".fitted"])
    loaded = BartMachine.from_bytes(model.to_bytes)
    assert_match(/loaded/, assert_raises(ArgumentError) { loaded.tidy }.message)
    assert_match(/loaded/, assert_raises(ArgumentError) { loaded.augment(x, z) }.message)
    # with units flagged and left out of the averages, where the ATE is not the mean effect over all units
    want = WANT["causal"]
    some = BartMachine.bart_machine_bcf(x, z, y, propensity: x["x1"].map { |v| 0.3 + (0.4 * v) }, num_effect_trees: 5, exclude_flagged: true, overlap_cut: 0.1,
                               num_threads: 2, **TestExtended::OPTIONS)
    same(want["forest.num_flagged"], some.summary_values["num_flagged"], "num_flagged")
    [["forest", some.tidy], ["forest", some.tidy(conf_level: 0.95)], ["forest_80", some.tidy(conf_level: 0.8)]].each do |name, tidy|
      %w[estimate std.error conf.low conf.high n].each { |column| same(want["#{name}.#{column}"], tidy[column], "#{name} #{column}") }
    end
  end

  { "sequential" => [{ class_order: %w[lo mid hi] }, ["lo vs later", "mid vs later"]], "probit_independent" => [{}, %w[hi lo mid]],
    "probit" => [{ reference_class: "lo" }, %w[hi mid]] }.each do |method, (extra, forests)|
    define_method("test_importance_partial_dependence_and_the_permutation_test_of_#{method}") do
      want = WANT["multiclass"]
      x, y, options = TestStudies::MULTI_X, TestStudies::MULTI_Y, { multiclass_method: method, **TestStudies::MULTI, **extra }
      model = BartMachine.bart_machine_multiclass(x, y, num_threads: 2, **options)
      [model, BartMachine.from_bytes(model.to_bytes)].each do |m|
        { "importance" => "splits", "importance_trees" => :trees }.each do |name, type|
          got = m.investigate_var_importance(type: type)
          order = got.features.each_index.sort_by { |j| [-got.mean.values[j], j] }
          assert_equal [forests, model.features], [got.forests, got.features]
          same(want["#{name}_#{method}.term"], order, name)
          same(want["#{name}_#{method}.mean"], got.mean.values.values_at(*order), name)
          same(want["#{name}_#{method}.by_forest"], got.by_forest.map { |row| row.values_at(*order) }, name)
        end
      end
      assert_match(/average over the forests/, model.investigate_var_importance.figure(num_var_plot: 2).description[0]["panels"][0]["y_label"])
      values = want["pd_#{method}.values"]
      [1, 2].each do |num_threads|
        draws = model.pd_plot(x, "x1", values, plot: false, num_threads: num_threads).averages
        assert_equal [3, model.num_samples, 3], [draws.size, draws[0].size, draws[0][0].size]
        same(want["pd_#{method}.draws"], (0...3).flat_map { |k| (0...model.num_samples).flat_map { |g| draws.map { |v| v[g][k] } } }, "partial dependence")
      end
      figure = model.pd_plot(x, 0, values, conf_level: 0.9).figure
      assert_equal model.classes, figure.description[0]["panels"].map { |panel| panel["title"] }
      assert_match(/feature/, assert_raises(ArgumentError) { model.pd_plot(x, "nope", values) }.message)
      { "test_g" => ["g", "importance of covariate(s): g (multiclass)"], "test_all" => [nil, "omnibus test for covariate importance (multiclass)"] }.each do |name, (covariates, title)|
        [1, 2].each do |num_threads|
          t = BartMachine.cov_importance_test(x, y, covariates, num_permutations: 7, num_threads: num_threads, **options)
          %w[fit permuted_fits p_value].each { |part| same(want["#{name}_#{method}.#{part}"], t[part], "#{name} #{part}") }
          assert_equal [true, y.size], [t.multiclass, t.num_rows]
          assert_includes t.figure.description[0]["panels"][0]["title"], title
        end
      end
      assert_match(/stop_alpha/, assert_raises(ArgumentError) { BartMachine.cov_importance_test(x, y, "g", stop_alpha: 0.1, **options) }.message)
      assert_raises(BartMachine::Interrupted) { BartMachine.cov_importance_test(x, y, num_permutations: 7, progress: ->(_) { false }, **options) }
    end
  end

  def test_summary_of_the_multiclass_models
    { "sequential" => { class_order: %w[lo mid hi] }, "probit_independent" => {}, "probit" => { reference_class: "lo" } }.each do |method, extra|
      model = BartMachine.bart_machine_multiclass(TestStudies::MULTI_X, TestStudies::MULTI_Y, multiclass_method: method, **TestStudies::MULTI, num_threads: 2, **extra)
      list = model.summary_values
      same_errors("multiclass", "errors_#{method}", model, TestStudies::MULTI_X, TestStudies::MULTI_Y)
      same_list("multiclass", "summary_#{method}", list)
      assert_equal [method, %w[hi lo mid]], list.values_at("multiclass_method", "classes")
    end
  end

  def test_tidy_and_augment_of_a_causal_model
    model = BartMachine.bart_machine_load(File.join(Reference::FOLDER, "wrappers", "causal.bart"))
    { "tidy" => nil, "tidy_80" => 0.8 }.each do |name, conf_level|
      tidy = model.tidy(conf_level: conf_level)
      assert_equal %w[ATE ATT ATC], tidy.delete("term")
      tidy.each { |column, values| same(WANT["causal"]["#{name}.#{column}"], values, column) }
    end
    x, z, y = TestExtended::X, *TestExtended::DATA.values_at("treatment", "y")
    assert_match(/loaded/, assert_raises(ArgumentError) { model.augment(x, z) }.message)
    small = { num_trees: 5, num_burn_in: 5, num_samples: 10, num_chains: 1, seed: 7 }
    fitted = BartMachine.bart_machine_causal(x, z, y, **small)
    data, r = fitted.augment(x, z), fitted.fit_results
    assert_equal %w[x1 x2 g .treatment .fitted], data.keys.first(5)
    assert_equal r["cate_mean"], data[".cate"]
    z.each_with_index { |t, i| assert_equal r[t == 1 ? "mu_1" : "mu_0"][i], data[".fitted"][i] }

    out, = capture_io { BartMachine.bart_machine_bcf(x, z, y, num_effect_trees: 2, verbose: true, **small) }
    assert_equal TEXTS["bcf"].chomp, out.chomp
    assert_equal ["", ""], capture_io { BartMachine.bart_machine_bcf(x, z, y, propensity: [0.5] * y.size, num_effect_trees: 2, verbose: true, **small) }
    assert_equal ["", ""], capture_io { BartMachine.bart_machine_bcf(x, z, y, num_effect_trees: 2, **small) }
  end

  # The trees drawn to files, with the sizes of R's (bindings/reference/illustrations)
  def test_tree_illustrations
    x, y = REFERENCES["regression"].then { |r| [r.x, r.y] }
    fit = { num_trees: 3, num_burn_in: 50, num_samples: 4, num_chains: 1, seed: 5 }
    sizes = File.readlines(File.join(Reference::FOLDER, "illustrations", "layouts.txt"), chomp: true).map { |line| line.split("\t") }
                .select { |what, model| what == "size" && model == "small" }.map { |fields| fields.last(2).map { |v| Integer(v) } }
    assert_equal 4, sizes.size
    two = %w[BART_sample_00001.png BART_sample_00002.png]
    Dir.mktmpdir do |folder|
      Dir.chdir(folder) do
        plain = BartMachine.bart_machine(x, y, **fit)
        assert_empty Dir.children(".")
        drawn = nil
        out, = capture_io { drawn = BartMachine.bart_machine(x, y, verbose: true, print_tree_illustrations: true, **fit) }
        assert out.end_with?("printing the illustrations of the trees of 4 posterior samples, which is slow...\n"), out
        assert_equal plain.to_bytes, drawn.to_bytes
        assert_equal two + %w[BART_sample_00003.png BART_sample_00004.png], Dir.children(".").sort
        Dir.children(".").sort.zip(sizes) do |name, (width, height)|
          file = File.binread(name)
          assert_equal "\x89PNG\r\n\x1A\n".b, file[0, 8]
          assert_equal [width, height], file[16, 8].unpack("N2")
          assert_equal height * (width + 1), Zlib::Inflate.inflate(file[821, file[813, 4].unpack1("N")]).bytesize
        end
        FileUtils.rm(Dir.children("."))
        few = { num_burn_in: 5, num_samples: 2, num_chains: 1, seed: 1, print_tree_illustrations: true }
        thirds = y.map { |v| v < 5 ? "a" : v < 9 ? "b" : "c" }
        [-> { BartMachine.bart_machine_extended(x, y, num_trees: 2, heteroskedastic: true, **few) },
         -> { BartMachine.bart_machine_ordinal(x, thirds, %w[a b c], num_trees: 2, **few) },
         -> { BartMachine.bart_machine_cv(x, y, num_trees_cvs: [2], k_cvs: [2], k_folds: 2, **few) },
         -> { BartMachine.bart_machine_cv(x, thirds, levels: %w[a b c], num_trees_cvs: [2], k_cvs: [2], k_folds: 2, **few) }].each do |other|
          other.call
          assert_equal two, Dir.children(".").sort
          FileUtils.rm(two)
        end
        # with response_transform: "log", by bart_machine and by the cross-validation: once
        positive = y.map { |v| v - y.min + 1 }
        assert_instance_of BartMachine::ExtendedModel, BartMachine.bart_machine(x, positive, response_transform: "log", print_tree_illustrations: true, **fit)
        of_log = File.readlines(File.join(Reference::FOLDER, "illustrations", "layouts.txt"), chomp: true).map { |line| line.split("\t") }
                     .select { |what, model| what == "size" && model == "small_log" }.map { |fields| fields.last(2).map { |v| Integer(v) } }
        assert_equal of_log, Dir.children(".").sort.map { |name| File.binread(name)[16, 8].unpack("N2") }
        FileUtils.rm(Dir.children("."))
        out, = capture_io do
          tuned = BartMachine.bart_machine_cv(x, positive, num_trees_cvs: [2], k_cvs: [2], k_folds: 2, response_transform: "log", verbose: true, **few)
          assert_instance_of BartMachine::ExtendedModel, tuned.model
        end
        assert_equal 1, out.scan("printing the illustrations of the trees of 2 posterior samples").size
        assert_equal two, Dir.children(".").sort
        FileUtils.rm(two)
        [-> { BartMachine.bart_machine(x, thirds, **few) }, -> { BartMachine.bart_machine_cv(x, thirds, **few) },
         -> { BartMachine.bart_machine_hurdle(x, y.map(&:abs), **few) }, -> { BartMachine.bart_machine_arr(x, y, 2, **few) }].each do |refused|
          assert_match(/print_tree_illustrations/, assert_raises(ArgumentError) { refused.call }.message)
        end
        assert_empty Dir.children(".")
      end
    end
  end

  def test_build_info
    info = BartMachine.bart_machine_build_info
    assert_equal %w[version compiler openmp kernels fast_math], info.keys
    assert_equal [BartMachine.engine_version, false], info.values_at("version", "fast_math")
  end

  def test_the_choice_of_a_gpu
    BartMachine.set_bart_machine_gpu("off")
    assert_equal "CPU (no GPU was asked for)", BartMachine.bart_machine_gpu_status
    BartMachine.set_bart_machine_gpu
    refute_empty BartMachine.bart_machine_gpu_status
    BartMachine.bart_machine_gpu_devices.each { |gpu| assert_equal %i[name vendor backend precision integrated memory], gpu.keys }
    assert_match(/gpu must be auto, off/, assert_raises(ArgumentError) { BartMachine.set_bart_machine_gpu(:cuda) }.message)
  ensure
    BartMachine.set_bart_machine_gpu("off")
  end
end
