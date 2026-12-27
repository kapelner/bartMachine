require_relative "helper"
require "tempfile"

class TestReference < Minitest::Test
  REFERENCES.each do |kind, ref|
    [1, 4].each do |num_threads|
      define_method("test_fit_of_#{kind}_with_#{num_threads}_threads") do
        model = BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: num_threads, **ref.options)
        check(model, ref, num_threads)
        assert_equal ref.bytes, model.to_bytes
        Tempfile.create("model") do |f|
          model.bart_machine_save(f.path)
          assert_equal ref.bytes, File.binread(f.path)
        end
      end
    end

    # the fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit
    define_method("test_an_array_of_#{kind}_models_reproduces_r") do
      models = BartMachine.bart_machine_arr(ref.x, ref.y, 3, classification: ref.classification, num_threads: THREADS, **ref.options)
      assert_equal 3, models.size
      assert_equal ref.bytes, models.first.to_bytes
      refute_equal models[1].to_bytes, models[2].to_bytes
      assert_equal ref.array_predictions, BartMachine.predict_bart_machine_arr(models, ref.x, num_threads: THREADS)
    end

    # summary of the reference fit (1 thread) and of model.bart loaded: R's print(model), line for line, the build time masked
    define_method("test_the_summary_of_#{kind}_is_rs") do
      folder = File.dirname(ref.path)
      mask = ->(text) { text.gsub(/built in [0-9.]+ (secs|mins)/, "built in TIME") }
      labels = ref.classification ? %w[1 0] : nil
      model = BartMachine.bart_machine(ref.x, ref.y, classification: ref.classification, num_threads: 1, **ref.options)
      assert_equal ref.y.size, model.core.num_rows
      assert_equal mask.call(File.read(File.join(folder, "summary_fit.txt"))), mask.call(model.summary(labels: labels))
      assert_equal model.summary, model.to_s
      if ref.classification
        assert_equal model.summary(labels: %w[1 0]), model.summary # the classes 0.0 and 1.0 print as R's levels
        assert_equal mask.call(File.read(File.join(folder, "summary_fit_prob_rule_0.7.txt"))), mask.call(model.summary(labels: labels, prob_rule_class: 0.7))
      end
      loaded = BartMachine.bart_machine_load(ref.path)
      assert_equal 0, loaded.core.num_rows
      assert_equal mask.call(File.read(File.join(folder, "summary_loaded.txt"))), mask.call(loaded.summary(labels: labels))
      assert_match(/\A#<BartMachine::Model /, loaded.inspect)
    end

    define_method("test_the_file_of_#{kind}_loads") do
      model = BartMachine.bart_machine_load(ref.path)
      check(model, ref, 1)
      assert_equal ref.bytes, model.to_bytes
      assert_equal [10, 100], [model.num_trees, model.num_samples]
      assert_equal({ "x1" => nil, "x2" => nil, "group" => %w[blue green red] }, model.columns)
    end

    define_method("test_the_version_1_file_of_#{kind}_loads") do
      v1 = ref.path.sub("model.bart", "model_v1.bart")
      model = BartMachine.bart_machine_load(v1)
      check(model, ref, 1)
      if ref.classification # without labels, as model_v2.bart; the user gives them
        v2 = ref.path.sub("model.bart", "model_v2.bart")
        assert_nil model.classes
        assert_equal [File.binread(v2)] * 2, [model.to_bytes, BartMachine.bart_machine_load(v2).to_bytes]
        assert_equal ref.bytes, BartMachine.bart_machine_load(v2, classes: [0, 1]).to_bytes
        assert_equal %w[0 1], BartMachine.bart_machine_load(ref.path).classes
        model = BartMachine.bart_machine_load(v1, classes: [0.0, 1.0])
      end
      assert_equal ref.bytes, model.to_bytes
      assert_equal File.binread(v1), model.to_bytes(version: 1)
    end
  end

  def check(model, ref, num_threads)
    expected = ref.predictions
    assert_equal ref.classification, model.classification?
    assert_equal expected["mean"], model.predict(ref.x, num_threads: num_threads)
    assert_equal expected.values_at("credible_lower", "credible_upper"), model.calc_credible_intervals(ref.x, num_threads: num_threads).transpose
    if ref.classification
      error = assert_raises(ArgumentError) { model.calc_prediction_intervals(ref.x) }
      assert_match(/prediction intervals are not possible/, error.message)
    else
      assert_equal expected.values_at("prediction_lower", "prediction_upper"), model.calc_prediction_intervals(ref.x, num_threads: num_threads).transpose
    end
    assert_equal ref.sigsqs, model.get_sigsqs
    assert_equal ref.posterior_row1, model.bart_machine_get_posterior(ref.x, num_threads: num_threads).first
    assert_equal ref.split_counts.keys, model.features
    assert_equal ref.split_counts.values, model.get_var_counts_over_chain.transpose
  end
end
