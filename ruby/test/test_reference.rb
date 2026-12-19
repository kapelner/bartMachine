require_relative "helper"
require "tempfile"

class TestReference < Minitest::Test
  REFERENCES.each do |kind, ref|
    [1, 4].each do |num_threads|
      define_method("test_fit_of_#{kind}_with_#{num_threads}_threads") do
        model = BartMachine.fit(ref.x, ref.y, classification: ref.classification, num_threads: num_threads, **ref.options)
        check(model, ref, num_threads)
        assert_equal ref.bytes, model.to_bytes
        Tempfile.create("model") do |f|
          model.save(f.path)
          assert_equal ref.bytes, File.binread(f.path)
        end
      end
    end

    # the fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit
    define_method("test_an_array_of_#{kind}_models_reproduces_r") do
      models = BartMachine.fit_array(ref.x, ref.y, 3, classification: ref.classification, num_threads: THREADS, **ref.options)
      assert_equal 3, models.size
      assert_equal ref.bytes, models.first.to_bytes
      refute_equal models[1].to_bytes, models[2].to_bytes
      assert_equal ref.array_predictions, BartMachine.average_prediction(models, ref.x, num_threads: THREADS)
    end

    define_method("test_the_file_of_#{kind}_loads") do
      model = BartMachine.load(ref.path)
      check(model, ref, 1)
      assert_equal ref.bytes, model.to_bytes
      assert_equal [10, 100], [model.num_trees, model.num_samples]
      assert_equal({ "x1" => nil, "x2" => nil, "group" => %w[blue green red] }, model.columns)
    end

    define_method("test_the_version_1_file_of_#{kind}_loads") do
      v1 = ref.path.sub("model.bart", "model_v1.bart")
      model = BartMachine.load(v1)
      check(model, ref, 1)
      assert_equal ref.bytes, model.to_bytes
      assert_equal File.binread(v1), model.to_bytes(version: 1)
    end
  end

  def check(model, ref, num_threads)
    expected = ref.predictions
    assert_equal ref.classification, model.classification?
    assert_equal expected["mean"], model.predict(ref.x, num_threads: num_threads)
    assert_equal expected.values_at("credible_lower", "credible_upper"), model.credible_intervals(ref.x, num_threads: num_threads).transpose
    if ref.classification
      error = assert_raises(ArgumentError) { model.prediction_intervals(ref.x) }
      assert_match(/prediction intervals are not possible/, error.message)
    else
      assert_equal expected.values_at("prediction_lower", "prediction_upper"), model.prediction_intervals(ref.x, num_threads: num_threads).transpose
    end
    assert_equal ref.sigsqs, model.sigsqs
    assert_equal ref.posterior_row1, model.posterior(ref.x, num_threads: num_threads).first
    assert_equal ref.split_counts.keys, model.features
    assert_equal ref.split_counts.values, model.split_counts.transpose
  end
end
