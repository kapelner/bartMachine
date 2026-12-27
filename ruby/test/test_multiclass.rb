require_relative "helper"
require "tempfile"

# Multiclass classification against bindings/reference/multiclass: fitted with its data and settings each method gives the bytes of <method>.bart and
# the numbers of the "fit." lines; loaded, every other number of <method>_predictions.txt, exactly.
class TestMulticlass < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "multiclass")
  METHODS = %w[sequential probit_independent probit].freeze

  header, *lines = File.readlines(File.join(FOLDER, "data.csv"), chomp: true).map { |line| line.split(",", -1) }
  DATA = header.zip(lines.transpose).to_h
  X = { "x1" => DATA["x1"].map { |v| Float(v) }, "x2" => DATA["x2"].map { |v| Float(v) }, "g" => DATA["g"] }.freeze
  Y = DATA["y"]
  # options.txt: name=value lines; lines with a colon are notes (the classes, and the settings of a method)
  COMMON = {}
  NOTES = {}
  File.readlines(File.join(FOLDER, "options.txt"), chomp: true).each do |line|
    if line.include?(":")
      key, value = line.split(":", 2)
      NOTES[key.strip] = value.strip
    else
      name, value = line.split("=")
      COMMON[name.to_sym] = Integer(value)
    end
  end
  COMMON.replace(Reference.typed(COMMON))
  FIRST = X.transform_values { |v| v.first(10) }

  def method_options(method)
    return {} unless NOTES.key?(method)

    name, value = NOTES[method].split(" ", 2)
    labels = value.split(",").map(&:strip)
    { name.to_sym => name == "class_order" ? labels : labels.first }
  end

  def fit(method, num_threads: 1, **extra)
    BartMachine.bart_machine_multiclass(X, Y, multiclass_method: method, num_threads: num_threads, **method_options(method), **COMMON, **extra)
  end

  def expected(method)
    File.readlines(File.join(FOLDER, "#{method}_predictions.txt"), chomp: true).to_h do |line|
      label, *values = line.split(" ")
      [label, values.map { |v| Float(v) }]
    end
  end

  # column-major, as the C interface orders the numbers
  def flat(matrix) = matrix.transpose.flatten
  def flat3(cube) = cube.first.first.size.times.flat_map { |k| cube.first.size.times.flat_map { |j| cube.map { |row| row[j][k] } } }

  METHODS.each do |method|
    define_method("test_fitting_#{method}_gives_the_bytes_and_fit_results_of_the_reference") do
      want = expected(method)
      bytes = File.binread(File.join(FOLDER, "#{method}.bart"))
      [1, 4].each do |threads|
        model = fit(method, num_threads: threads)
        assert_equal bytes, model.to_bytes, "#{threads} threads"
        results = model.fit_results
        %w[p_hat_train counts misclassified brier log_loss].each do |key|
          value = results[key]
          assert_equal want["fit.#{key}"], value.first.is_a?(Array) ? flat(value) : value, key
        end
      end
    end

    # R's print(model) of the fit (the build time masked) and of the file loaded, line for line
    define_method("test_the_summary_of_#{method}_is_rs") do
      mask = ->(text) { text.gsub(/built in [0-9.]+ (secs|mins)/, "built in TIME") }
      model = fit(method)
      assert_equal mask.call(File.read(File.join(FOLDER, "summary_#{method}_fit.txt"))), mask.call(model.summary)
      assert_equal model.summary, model.to_s
      assert_equal File.read(File.join(FOLDER, "summary_#{method}_loaded.txt")), BartMachine.bart_machine_load(File.join(FOLDER, "#{method}.bart")).summary
    end

    define_method("test_loading_#{method}_gives_every_number_of_the_reference") do
      model = BartMachine.bart_machine_load(File.join(FOLDER, "#{method}.bart"))
      assert_instance_of BartMachine::MulticlassModel, model
      assert_equal [method, "multiclass_#{method}"], [model.method_name, model.kind]
      assert_equal Y.uniq.sort, model.classes
      assert_empty model.fit_results
      want = expected(method)
      [1, 4].each do |threads|
        assert_equal want["probabilities.mean"], flat(model.predict(FIRST, num_threads: threads))
        assert_equal want["probabilities.draws"], flat3(model.bart_machine_get_posterior(FIRST, num_threads: threads))
        assert_equal want["credible_intervals"], flat3(model.calc_credible_intervals(FIRST, conf_level: 0.95, num_threads: threads))
      end
    end
  end

  def test_what_a_model_holds
    model = fit("probit")
    assert_equal [3, 100, 10], [model.num_classes, model.num_samples, model.num_trees]
    assert_equal "lo", model.reference_class
    assert_equal 2 * 2 * 100, model.covariances.size
    assert_equal %w[lo mid hi], fit("sequential").class_order
    assert(model.predict_class(FIRST).all? { |l| model.classes.include?(l) })
    errors = model.errors(Y.first(10), model.predict(FIRST))
    assert_equal 10, errors["counts"].flatten.sum
    r = model.bart_predict_for_test_data(FIRST, Y.first(10))
    assert_equal [model.predict_class(FIRST), model.predict(FIRST), errors], [r["y_hat"], r["p_hat"], r.except("y_hat", "p_hat")]
    copy = Marshal.load(Marshal.dump(model))
    assert_equal [model.to_bytes, model.classes], [copy.to_bytes, copy.classes]
    assert_match(/3 classes/, model.inspect)
    Tempfile.create("m") do |f|
      model.bart_machine_save(f.path)
      assert_equal model.to_bytes, BartMachine::MulticlassModel.from_bytes(File.binread(f.path)).to_bytes
    end
  end

  def test_fit_makes_a_multiclass_model_for_three_classes
    model = BartMachine.bart_machine(X, Y, num_threads: 1, **COMMON)
    assert_instance_of BartMachine::MulticlassModel, model
    assert_equal "probit_independent", model.method_name
    assert_equal File.binread(File.join(FOLDER, "probit_independent.bart")), model.to_bytes
    numbers = BartMachine.bart_machine(X, Y.map { |v| { "hi" => 3, "lo" => 1, "mid" => 2 }[v] }, classification: true, num_threads: 1, **COMMON, num_samples: 20)
    assert_equal [1, 2, 3], numbers.classes
  end

  def test_refusals
    assert_raises(ArgumentError) { BartMachine.bart_machine_multiclass(X, Y.each_index.map { |i| i.even? ? "a" : "b" }) }
    assert_raises(ArgumentError) { BartMachine.bart_machine_multiclass(X, Y, multiclass_method: "sequential", class_order: %w[lo nope]) }
    error = assert_raises(ArgumentError) { BartMachine.bart_machine_multiclass(X, Y, class_order: %w[lo mid hi], **COMMON, num_threads: 1) }
    assert_match(/class_order is only/, error.message)
    assert_raises(ArgumentError) { BartMachine.bart_machine_multiclass(X, Y, multiclass_method: "softmax") }
    assert_raises(ArgumentError) { BartMachine.bart_machine(X, Y.each_index.map(&:to_f), multiclass_method: "probit") }
    assert_raises(ArgumentError) { BartMachine.bart_machine_multiclass(X.merge("x1" => [Float::NAN] + X["x1"][1..]), Y, **COMMON, num_threads: 1) }
    assert_raises(ArgumentError) { BartMachine::CausalModel.from_bytes(File.binread(File.join(FOLDER, "probit.bart"))) }
    assert_raises(ArgumentError) { BartMachine.bart_machine_load(File.join(FOLDER, "probit.bart"), classes: %w[a b]) }
  end

  def test_progress_and_stopping
    shares = []
    fit("sequential", progress: ->(share) { shares << share })
    refute_empty shares
    assert_raises(BartMachine::Interrupted) { fit("probit", progress: ->(_) { false }) }
  end
end
