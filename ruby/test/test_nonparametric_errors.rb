require_relative "helper"
require_relative "test_extended"

# Models with nonparametric errors against bindings/reference/dpm (what R gives, make_dpm_reference.R): the same files, numbers with ==, texts line for line with the
# build time masked
class TestNonparametricErrors < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "dpm")
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }
  X = TestExtended::X
  Y = TestExtended::Y
  OPTIONS = TestExtended::OPTIONS
  MISSING = X.merge("x2" => X["x2"].each_with_index.map { |v, i| i % 7 == 2 ? nil : v }).freeze
  MODELS = {
    "plain" => [X, {}],
    "linear" => [X, { linear_covariates: ["x2"], error_prior: { nu: 5, q: 0.9, "mean_scale" => 5, concentration: 0.7 } }],
    "missing" => [MISSING, { use_missing_data: true, error_prior: { max_clusters: 20, power: 0 } }],
    "mean" => [X, { s_sq_y: "var" }]
  }.freeze

  def same(want, name, actual)
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    assert_equal want.fetch(name).size, actual.size, name
    want[name].zip(actual) { |a, b| assert a == b || (a.nan? && b.nan?), "#{name}: #{a} #{b}" }
  end

  def same_text(name, text) = assert_equal(TEXTS.fetch(name).chomp, text.gsub(/built in [0-9.e-]+ secs on [0-9]+ cores?,/, "built in <time> secs on 2 cores,").chomp, name)

  MODELS.each do |name, (x, options)|
    define_method("test_#{name}_is_rs") do
      want = TestExtended.numbers("../dpm/#{name}")
      bytes = File.binread(File.join(FOLDER, "#{name}.bart"))
      one = BartMachine.bart_machine_extended(x, Y, nonparametric_errors: true, num_threads: 1, **OPTIONS, **options)
      by = options.key?(:linear_covariates) ? :bart_machine_extended : :bart_machine
      plain = BartMachine.public_send(by, x, Y, nonparametric_errors: true, num_threads: 2, **OPTIONS, **options)
      assert_equal [bytes, bytes], [one.to_bytes, plain.to_bytes]
      loaded = BartMachine.bart_machine_load(File.join(FOLDER, "#{name}.bart"))
      assert_equal bytes, loaded.to_bytes
      { "fit" => plain, "loaded" => loaded }.each do |state, m|
        assert_instance_of BartMachine::ExtendedModel, m
        assert_equal ["nonparametric_errors", true, false], [m.kind, m.nonparametric_errors?, m.heteroskedastic?]
        rows = x.transform_values { |v| v.first(9) }
        got = m.predict(rows, keep_draws: true)
        %w[mean lower upper draws prediction_lower prediction_upper].each { |what| same(want, what, got[what]) }
        got = m.predict(rows, conf_level: 0.8)
        %w[lower upper].each { |end_| same(want, "prediction_80_#{end_}", got["prediction_#{end_}"]) }
        errors = m.get_error_density
        assert_equal %w[grid density intervals density_posterior_samples num_clusters concentration], errors.keys
        assert_equal [201, 100, 2], [errors["density_posterior_samples"].size, errors["density_posterior_samples"][0].size, errors["intervals"][0].size]
        %w[grid density intervals num_clusters concentration].each { |what| same(want, "density.#{what}", errors[what]) }
        errors = m.get_error_density(grid: [-1, -0.5, 0, 0.5, 1], conf_level: 0.8, num_threads: 1)
        %w[density intervals density_posterior_samples].each { |what| same(want, "density_at.#{what}", errors[what]) }
        same(want, "sigsqs", m.trees.get_sigsqs)
        same(want, "beta", m.get_linear_part["beta"]) if want.key?("beta")
        same_text("#{name}.#{state}", m.summary)
        held_out = m.summary_values(new_data: x, new_y: Y.reverse)
        %w[held_out_n held_out_rmse held_out_coverage].each { |what| same(want, "errors.#{what}", [held_out[what]].map(&:to_f)) }
      end
      same_text("plain.held_out", plain.summary(new_data: x, new_y: Y.reverse)) if name == "plain"
      values = plain.summary_values
      refute values.key?("normality_p_val")
      %w[sigsq_mean num_clusters_mean rmse rhat].each { |what| same(want, "summary.#{what}", [values[what]]) }
      assert_in_delta(want["summary.zero_mean_p_val"][0], values["zero_mean_p_val"], 1e-9) # R's own t-test
      same_text("#{name}.convergence", plain.bart_machine_convergence_diagnostics(x).text)
      assert_match(/does not assume normal errors/, assert_raises(ArgumentError) { plain.check_assumption_error_normality(plot: false) }.message)
    end
  end

  def refused(pattern, error = ArgumentError, y: Y, by: :bart_machine, **options)
    assert_match(pattern, assert_raises(error) { BartMachine.public_send(by, X, y, **{ nonparametric_errors: true }, **OPTIONS, **options) }.message)
  end

  def test_what_is_refused
    refused(/heteroskedastic/, by: :bart_machine_extended, heteroskedastic: true)
    refused(/random_intercepts/, by: :bart_machine_extended, random_intercepts: "g")
    refused(/censored/, by: :bart_machine_extended, censored: Y.map { |v| v > 1 })
    refused(/response_transform/, y: Y.map { |v| Math.exp(v) }, response_transform: "log")
    refused(/num_warm_start/, num_warm_start: 2)
    refused(/numeric response/, y: Y.map { |v| v > 1 ? "a" : "b" })
    refused(/above 2/, error_prior: { nu: 2 })
    refused(/it has df/, error_prior: { df: 2 })
    refused(/must be a Hash/, TypeError, error_prior: 3)
    refused(/only used with/, nonparametric_errors: false, error_prior: { nu: 5 })
    %i[k_fold_cv bart_machine_cv cov_importance_test investigate_var_importance bart_machine_arr].each do |by|
      refused(/nonparametric_errors/, by: by)
    end
    selection = assert_raises(ArgumentError) { BartMachine.var_selection_by_permute(X, Y, options: { nonparametric_errors: true }) }
    assert_match(/nonparametric_errors = TRUE is for/, selection.message)
    other = BartMachine.bart_machine_load(File.join(TestExtended::FOLDER, "heteroskedastic.bart"))
    refute other.nonparametric_errors?
    assert_match(/not built with nonparametric_errors/, assert_raises(ArgumentError) { other.get_error_density }.message)
    model = BartMachine.bart_machine_load(File.join(FOLDER, "plain.bart"))
    assert_raises(ArgumentError) { model.get_error_density(grid: []) }
    assert_raises(ArgumentError) { model.get_error_density(conf_level: 1) }
  end
end
