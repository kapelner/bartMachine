require_relative "helper"

# Messages and warnings, cross-validation, the search for hyperparameters, tree counts, split probabilities and the diagnostics of multiclass models,
# against bindings/reference/studies (what R gives, make_studies_reference.R): numbers with ==, scaled_weights to 1e-10, texts line for line
class TestStudies < Minitest::Test
  FOLDER = File.join(Reference::FOLDER, "studies")
  # by kind and name; each kind's test of `everything_is_compared` looks for what no test names
  EXPECTED = %w[regression classification multiclass].to_h do |kind|
    lines = File.readlines(File.join(FOLDER, "#{kind}.txt"), chomp: true).map { |line| line.split(" ") }
    [kind, lines.to_h { |name, *numbers| [name, numbers.map { |v| v == "nan" ? Float::NAN : Float(v) }] }]
  end
  TEXTS = File.read(File.join(FOLDER, "messages.txt")).split(/^== /).drop(1).to_h { |part| part.split("\n", 2) }

  HEADER, *LINES = File.readlines(File.join(Reference::FOLDER, "multiclass", "data.csv"), chomp: true).map { |line| line.split(",", -1) }
  COLUMNS = HEADER.zip(LINES.transpose).to_h
  MULTI_X = { "x1" => COLUMNS["x1"].map { |v| Float(v) }, "x2" => COLUMNS["x2"].map { |v| Float(v) }, "g" => COLUMNS["g"] }.freeze
  MULTI_Y = COLUMNS["y"]
  MULTI = { num_trees: 10, num_burn_in: 50, num_samples: 100, num_chains: 2, seed: 7, num_threads: THREADS }.freeze

  # Compares what was computed (nested Arrays are matrices, rows first; true, false and nil are 1, 0 and NaN) with a line of the reference
  def same(kind, name, actual, tolerance: 0)
    want = EXPECTED[kind].fetch(name)
    actual = actual.transpose.flatten if actual.first.is_a?(Array)
    assert_equal want.size, actual.size, name
    want.zip(actual) do |a, b|
      b = b.nil? ? Float::NAN : b
      assert a == b || (a.nan? && b.to_f.nan?) || (a - b).abs <= tolerance * a.abs, "#{kind} #{name}: #{a} #{b}"
    end
  end

  # The names of the reference that start with the prefix, without it
  def names(kind, prefix) = EXPECTED[kind].keys.filter_map { |name| name.delete_prefix("#{prefix}.") if name.start_with?("#{prefix}.") }

  def same_text(name, text) = assert_equal(TEXTS.fetch(name).chomp, text.chomp, name)

  def first(x, k) = x.transform_values { |values| values.first(k) }

  def from_one(folds) = folds.map { |f| f + 1 }

  # What a block prints on standard output, and its warnings
  def said(&block) = capture_io(&block)

  def same_cv(kind, name, result, prediction)
    names(kind, name).each do |what|
      actual = case what
               when "folds" then from_one(result.folds)
               when "prediction" then prediction
               when /\Atrial_/ then result.cv_trials.fetch(what.delete_prefix("trial_"))
               else result.cv_stats.fetch(what)
               end
      same(kind, "#{name}.#{what}", actual)
    end
  end

  REFERENCES.each do |kind, ref|
    regression = !ref.classification
    # for a classification the class coded 1 is the last of the two
    arguments = { classification: ref.classification, **ref.options }
    grid = { num_trees_cvs: [5, 10], k_cvs: [2, 3], k_folds: 3 }
    grid[:nu_q_cvs] = [[3, 0.9], [10, 0.75]] if regression
    flags = { sample_k_cvs: [false, true], sparse_cvs: [true, false] }
    more = { alpha_cvs: [0.95, 0.5], num_cuts_cvs: [nil, 20] }

    define_method("test_the_errors_of_cross_validation_of_#{kind}_are_rs") do
      { "k_fold" => [1, 3], "k_fold_one_chain" => [2] }.each do |name, all_threads|
        options = name == "k_fold" ? arguments : arguments.except(:num_chains)
        all_threads.each do |threads|
          cv = BartMachine.k_fold_cv(ref.x, ref.y, k_folds: 5, num_threads: threads, **options)
          names(kind, name).each do |what|
            actual = case what
                     when "y_hat" then cv.predictions
                     when "folds" then from_one(cv.folds)
                     when "confusion_matrix" then cv.errors[what][0].values
                     else cv.errors.fetch(what)
                     end
            same(kind, "#{name}.#{what}", actual)
          end
          assert_equal [0, cv.errors[regression ? "rmse" : "brier_score"]], [cv.best, cv.oos_error]
          assert_equal [1.0, 0.0], cv.errors["confusion_matrix"][0].classes unless regression
        end
      end
    end

    { "cv" => {}, "cv_more" => { cv_chain_share: 0.5, loss_function: regression ? "brier" : "log", **more }, "random" => { search: "random", search_budget: 6 },
      "halving" => { search: :halving, search_budget: 6 }, "bayesopt" => { search: "bayesopt", search_budget: 6 }, "cv_flags" => flags,
      "flags_random" => { search: "random", search_budget: 2, **flags } }.each do |name, given|
      define_method("test_fit_cv_#{name}_of_#{kind}_is_rs") do
        shares = []
        result = nil
        out, err = said { result = BartMachine.bart_machine_cv(ref.x, ref.y, **grid, **given, progress: ->(s) { shares << s }, num_threads: THREADS, **arguments) }
        assert_equal ["", ""], [out, err]
        same_cv(kind, name, result, result.model.predict(first(ref.x, 9)))
        assert_equal [shares.sort, true], [shares, shares.last <= 1]
        assert_equal !given.key?(:search), result.cv_trials.nil?
        assert_instance_of BartMachine::Model, result.model
        assert_equal result.cv_stats["num_trees"][0], result.model.num_trees
      end
    end

    noise = { heteroskedastic_cvs: [false, true], num_variance_trees: 5 }
    if regression
      { "cv_density" => { loss_function: "log_density" }, "density_bayesopt" => { loss_function: :log_density, search: "bayesopt", search_budget: 6 },
        "cv_hetero" => noise, "hetero_random" => { search: "random", search_budget: 2, loss_function: "rmse", **noise },
        "cv_hetero_prior" => { variance_prior_sd: 0.5, **noise }, "cv_all_hetero" => { heteroskedastic: true, num_variance_trees: 5 } }.each do |name, given|
        define_method("test_the_noise_in_fit_cv_#{name}_is_rs") do
          result = BartMachine.bart_machine_cv(ref.x, ref.y, **grid, **given, num_threads: THREADS, **arguments)
          heteroskedastic = name == "cv_all_hetero" || result.cv_stats.fetch("heteroskedastic", [0])[0] == 1
          assert_instance_of heteroskedastic ? BartMachine::ExtendedModel : BartMachine::Model, result.model
          prediction = result.model.predict(first(ref.x, 9))
          same_cv(kind, name, result, heteroskedastic ? prediction["mean"] : prediction)
        end
      end

      define_method("test_the_log_densities_of_cross_validation_are_rs") do
        { "k_fold_density" => {}, "k_fold_hetero" => { heteroskedastic: true, num_variance_trees: 5 },
          "k_fold_hetero_prior" => { heteroskedastic: true, num_variance_trees: 5, variance_prior_sd: 0.5 } }.each do |name, given|
          cv = BartMachine.k_fold_cv(ref.x, ref.y, k_folds: 5, loss_function: "log_density", num_threads: THREADS, **given, **arguments)
          names(kind, name).each do |what|
            actual = case what
                     when "y_hat" then cv.predictions
                     when "folds" then from_one(cv.folds)
                     when "pointwise_log_density" then cv.pointwise_log_density
                     else cv.errors.fetch(what)
                     end
            same(kind, "#{name}.#{what}", actual)
          end
          assert_equal cv.errors["log_density"].map(&:-@), cv.oos_error
        end
        assert_nil BartMachine.k_fold_cv(ref.x, ref.y, k_folds: 2, num_threads: THREADS, **arguments).pointwise_log_density
      end

      define_method("test_the_messages_of_the_noise_are_rs") do
        { "cv_hetero" => noise, "hetero_random" => { num_cuts_cvs: [nil, 20], search: "random", loss_function: "rmse", **noise } }.each do |name, given|
          out, = said { BartMachine.bart_machine_cv(ref.x, ref.y, **grid, **given, num_threads: THREADS, verbose: true, **arguments) }
          same_text("#{kind}.#{name}", out.lines.grep(/\A  bartMachine CV/).join)
          assert_match(/Now building bartMachine for regression/, out)
        end
      end
    end

    define_method("test_the_messages_of_#{kind}_are_rs") do
      { "cv" => {}, "cv_random" => { **more, search: "random", search_budget: 3 } }.each do |name, given|
        result = nil
        out, = said { result = BartMachine.bart_machine_cv(ref.x, ref.y, **grid, **given, num_threads: THREADS, verbose: true, **arguments) }
        # then the messages of the model that is built, as those of a fit with the chosen numbers of trees and cuts
        best = { num_trees: result.cv_stats["num_trees"][0], num_cuts: result.cv_stats["num_cuts"][0] || 0 }
        fitting, = said { BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, verbose: true, **arguments, **best) }
        assert_match(/initializing with #{best[:num_trees]} trees/, fitting)
        same_text("#{kind}.#{name}", out.delete_suffix(fitting))
        assert out.end_with?(fitting)
      end
      model = nil
      out, err = said { model = BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, verbose: true, **arguments) }
      same_text("#{kind}.fit", out)
      assert_equal ["", ref.bytes], [err, model.to_bytes]
      assert_equal ["", ""], said { BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, **arguments) }
      all = { **arguments, num_trees: 7, dispersed_starts: true, thin: 2, num_cuts: 20 }
      all[:sig_sq_est] = 2 if regression
      out, = said { BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, verbose: true, **all) }
      same_text("#{kind}.fit_all", out)

      new = first(ref.x, 3).merge("extra" => [1, 2, 3], "group" => %w[violet blue red])
      silent = model.predict(new)
      calls = [-> { assert_equal silent, model.predict(new, verbose: true) }, -> { model.bart_machine_get_posterior(new, verbose: true) },
               -> { model.calc_credible_intervals(new, verbose: true) }, -> { BartMachine.predict_bart_machine_arr([model], new, verbose: true) }]
      calls << -> { model.predict_class(new, verbose: true) } if ref.classification
      calls << -> { model.calc_prediction_intervals(new, verbose: true) } if regression
      calls.each do |call|
        out, err = said(&call)
        assert_equal "", out
        same_text("#{kind}.new_data", err)
      end
      assert_equal ["", ""], said { model.predict(new) }
      assert_equal ["", ""], said { model.predict(first(ref.x, 9), verbose: true) }
      _, err = said { model.predict(first(ref.x, 1).merge("dates" => [Time.now]), verbose: true) } # what is ignored may hold anything
      assert_match(/dates/, err)
    end

    define_method("test_variable_selection_of_#{kind}_is_rs") do
      # 2 threads, as in R there: for classification, the models have a chain per thread, whatever num_chains says
      s = BartMachine.var_selection_by_permute(ref.x, ref.y, num_replicates: 2, num_permutations: 39, num_trees: 10, num_threads: 2,
                                               classification: ref.classification, options: { **ref.options, num_chains: 5 })
      features = s.inclusion_proportions.keys
      same(kind, "select.inclusion", s.inclusion_proportions.values)
      same(kind, "select.chosen", [s.local, s.global_max, s.global_se].flat_map { |rule| features.map { |f| rule.include?(f) ? 1 : 0 } })
      same(kind, "select.local_cutoffs", s.local_cutoffs.values)
      same(kind, "select.global_max_cutoff", [s.global_max_cutoff])
      same(kind, "select.global_se_cutoffs", s.global_se_cutoffs.values)
    end

    define_method("test_variable_selection_by_cross_validation_of_#{kind}_is_rs") do
      # 2 threads, as in R there: for classification, the models that select have a chain per thread
      chosen = BartMachine.var_selection_by_permute_cv(ref.x, ref.y, k_folds: 3, num_replicates: 2, num_permutations: 39, num_trees: 10, num_trees_final: 10,
                                                             num_threads: 2, classification: ref.classification, options: ref.options)
      features = BartMachine.dummify_data(ref.x, classification: ref.classification, **ref.options)[1]
      same(kind, "selection.error_by_method", chosen.error_by_method.values.transpose)
      same(kind, "selection.best_method", [%w[local global_max global_se].index(chosen.best_method)])
      same(kind, "selection.important_vars_cv", chosen.important_vars_cv.map { |name| features.index(name) })
      assert_equal chosen[chosen.best_method].sort, chosen.important_vars_cv.sort
      assert_equal [features, [0, 1, 2]], [chosen.inclusion_proportions.keys, chosen.folds.uniq.sort]
      assert_raises(BartMachine::Interrupted) do
        BartMachine.var_selection_by_permute_cv(ref.x, ref.y, classification: ref.classification, options: ref.options, progress: ->(_) { false })
      end
    end

    define_method("test_what_is_in_a_model_of_#{kind}_is_rs") do
      model = BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, **arguments)
      same(kind, "tree_counts", model.get_var_counts_over_chain(type: "trees"))
      same(kind, "tree_shares", model.get_var_props_over_chain(type: "trees").values)
      same(kind, "split_shares", model.get_var_props_over_chain.values)
      same(kind, "split_probs", model.split_probabilities.values)
      assert_equal model.features, model.split_probabilities.keys
      same(kind, "split_concentrations", model.split_concentrations)
      assert_equal [model.num_iterations + 1, 2], [model.split_concentrations.size, model.split_concentrations[0].size]
      weights = -> { model.get_projection_weights(ref.x, first(ref.x, 9), regression_kludge: true, y: ref.y, num_threads: THREADS) }
      if regression
        same(kind, "scaled_weights", weights.call, tolerance: 1e-10)
        assert_match(/needs y/, assert_raises(ArgumentError) { model.get_projection_weights(ref.x, regression_kludge: true) }.message)
      else
        assert_match(/regression/, assert_raises(ArgumentError, &weights).message)
      end
      loaded = BartMachine.from_bytes(model.to_bytes)
      assert_match(/loaded/, assert_raises(ArgumentError) { loaded.split_probabilities }.message)
      assert_match(/loaded/, assert_raises(ArgumentError) { loaded.split_concentrations }.message)
      assert_raises(ArgumentError) { BartMachine.bart_machine(ref.x, ref.y, num_threads: THREADS, **arguments, sparse: false).split_probabilities }
    end

    define_method("test_refusals_of_#{kind}") do
      refused = lambda do |words, error = ArgumentError, **given|
        assert_match words, assert_raises(error) { BartMachine.bart_machine_cv(ref.x, ref.y, num_threads: THREADS, **arguments, **given) }.message
      end
      refused.call(/search_budget/, search_budget: 3)
      refused.call(/k_folds/, k_folds: 1)
      refused.call(/fold must be/, k_folds: 3, folds_vec: ref.y.each_index.map { |i| 1 + (i % 3) })
      refused.call(/loss_function must be/, loss_function: "RMSE")
      refused.call(/for ordinal responses/, loss_function: "rps")
      refused.call(/not both/, heteroskedastic: true, heteroskedastic_cvs: [false, true])
      refused.call(/none of them twice/, heteroskedastic_cvs: [true, true])
      refused.call(/search must be/, search: "annealing")
      refused.call(/k_cvs has no values/, k_cvs: [])
      refused.call(/pairs/, nu_q_cvs: [3, 0.9])
      refused.call(/whole numbers/, TypeError, num_trees_cvs: [5.5])
      unless regression
        refused.call(/regression only/, nu_q_cvs: [[3, 0.9]])
        %w[rmse log_density].each do |loss|
          refused.call(/for regression/, loss_function: loss)
          assert_match(/for regression/, assert_raises(ArgumentError) { BartMachine.k_fold_cv(ref.x, ref.y, loss_function: loss, **arguments) }.message)
        end
        refused.call(/for regression/, heteroskedastic: true)
        assert_match(/numeric response/, assert_raises(ArgumentError) { BartMachine.k_fold_cv(ref.x, ref.y, heteroskedastic: true, **arguments) }.message)
      end
      assert_raises(BartMachine::Interrupted) { BartMachine.bart_machine_cv(ref.x, ref.y, **grid, progress: ->(_) { false }, **arguments) }
    end
  end

  def test_messages_of_few_rows_and_of_whole_numbers
    ref = REFERENCES["regression"]
    out, = said { BartMachine.bart_machine(first(ref.x, 4), ref.y.first(4), num_trees: 5, num_burn_in: 5, num_samples: 10, num_chains: 1, seed: 1, verbose: true) }
    same_text("few_rows.fit", out)
    out, = said { BartMachine.bart_machine(ref.x, ref.y.map(&:round), verbose: true, num_threads: THREADS, **ref.options) }
    assert_match(/The response y is integer/, out)
  end

  # The name of the target level is that of the class whose probability is predicted
  def test_the_target_level_is_the_label
    labels = Y.map { |v| v > 2 ? "yes" : "no" }
    assert_match(/where "yes" is considered/, said { BartMachine.bart_machine(X, labels, verbose: true, **SMALL) }[0])
    assert_match(/where "no" is considered/, said { BartMachine.bart_machine(X, labels, positive_class: "no", verbose: true, **SMALL) }[0])
    cv = BartMachine.k_fold_cv(X, labels, positive_class: "no", loss_function: "misclassification", k_folds: 3, **SMALL)
    assert_equal [%w[no yes], cv.errors["misclassification_error"][0]], [cv.errors["confusion_matrix"][0].classes, cv.errors["confusion_matrix"][0].values[2][2]]
    fitted = BartMachine.bart_machine_cv(X, labels, positive_class: "no", num_trees_cvs: [5], k_cvs: [2], k_folds: 3, **SMALL)
    assert_equal %w[yes no], fitted.model.classes
  end

  def test_best_is_the_point_with_the_smallest_error
    folds = Array.new(80) { |i| i % 4 }
    cv = BartMachine.k_fold_cv(X, Y, { num_trees: [1, 10] }, k_folds: 4, folds_vec: folds, **SMALL)
    assert_equal [cv.errors["rmse"], folds], [cv.oos_error, cv.folds]
    assert_equal cv.oos_error.each_with_index.min[1], cv.best
    fitted = BartMachine.bart_machine_cv(X, Y, num_trees_cvs: [1, 10], k_cvs: [2], nu_q_cvs: [[3, 0.9]], folds_vec: folds, k_folds: 4, share_models: false, **SMALL)
    assert_equal [cv.oos_error.sort, folds], [fitted.cv_stats["oos_error"], fitted.folds]
    assert_equal cv.points[cv.best][:num_trees], fitted.model.num_trees
    assert_equal fitted.model.to_bytes, BartMachine.bart_machine(X, Y, **SMALL, num_trees: fitted.model.num_trees).to_bytes
  end

  def test_the_warning_about_permutations_is_rs
    warned = TEXTS.select { |name, _| name.start_with?("permutations.") }
    assert_equal 3, warned.size
    warned.each do |name, text|
      permutations, alpha = name.delete_prefix("permutations.").split("_")
      given = { num_permutations: Integer(permutations), alpha: Float(alpha), num_replicates: 1, num_trees: 3, num_threads: THREADS, options: SMALL.except(:num_threads) }
      calls = [-> { BartMachine.var_selection_by_permute_cv(X, Y, verbose: true, k_folds: 2, num_trees_final: 3, **given) }]
      calls << -> { BartMachine.var_selection_by_permute(X, Y, verbose: true, **given) } if given[:alpha].positive? # which refuses alpha = 0
      calls.each { |call| assert_equal ["", text], said(&call) }
      next if given[:alpha].zero?

      assert_equal ["", ""], said { BartMachine.var_selection_by_permute(X, Y, **given) }
    end
    enough = { num_permutations: 19, num_replicates: 1, num_trees: 3, num_threads: THREADS, options: SMALL.except(:num_threads) }
    assert_equal ["", ""], said { BartMachine.var_selection_by_permute(X, Y, verbose: true, **enough) }
  end

  { "sequential" => { class_order: %w[lo mid hi] }, "probit_independent" => {}, "probit" => { reference_class: "lo" } }.each do |method, given|
    define_method("test_the_convergence_of_#{method}_is_rs") do
      model = BartMachine.bart_machine_multiclass(MULTI_X, MULTI_Y, multiclass_method: method, **given, **MULTI)
      diagnostics = model.bart_machine_convergence_diagnostics(MULTI_X, num_rows: 4, num_threads: THREADS)
      names("multiclass", "convergence_#{method}").each do |what|
        actual = what == "row" ? diagnostics[what].map { |v| v + 1 } : diagnostics[what] # from 0 here
        same("multiclass", "convergence_#{method}.#{what}", actual)
      end
      assert_equal [diagnostics["rhat"].size, [0, 1, 2]], [diagnostics["class"].size, diagnostics["class"].last(12).uniq]
      same_text("multiclass.convergence_#{method}", diagnostics.to_s)
      same = model.bart_machine_convergence_diagnostics(MULTI_X, rows: diagnostics["rows"].map(&:to_i), num_threads: 1)
      assert_equal diagnostics.to_s, same.text(max_rows_shown: 10)
      refute_match(/probabilities at/, model.bart_machine_convergence_diagnostics.to_s) # without the data, only the leaves
      loaded = BartMachine.from_bytes(model.to_bytes)
      assert_match(/no record/, assert_raises(ArgumentError) { loaded.bart_machine_convergence_diagnostics(MULTI_X, num_rows: 4) }.message)
      assert_equal ["", ""], said { model.predict(MULTI_X, verbose: true) }
      assert_match(/extra/, said { model.predict_class(MULTI_X.merge("extra" => [1] * 90), verbose: true) }[1])
    end
  end

  def test_fit_cv_of_three_classes_is_rs
    grid = { num_trees_cvs: [5, 10], k_cvs: [1, 2], k_folds: 3 }
    [1, 3].each do |threads|
      result = nil
      out, = said { result = BartMachine.bart_machine_cv(MULTI_X, MULTI_Y, **grid, **MULTI, num_threads: threads, verbose: true) }
      assert_equal TEXTS["multiclass.cv"] + TEXTS["multiclass.fit"], out
      assert_instance_of BartMachine::MulticlassModel, result.model
      assert_equal MULTI_Y.uniq.sort, result.model.classes
      same_cv("multiclass", "cv", result, result.model.predict(first(MULTI_X, 9)))
      assert_nil result.cv_trials
    end
    assert_match(/grid/, assert_raises(ArgumentError) { BartMachine.bart_machine_cv(MULTI_X, MULTI_Y, search: "random", **MULTI) }.message)
    assert_raises(BartMachine::Interrupted) { BartMachine.bart_machine_cv(MULTI_X, MULTI_Y, **grid, **MULTI, progress: ->(_) { false }) }
    out, = said { BartMachine.bart_machine(MULTI_X, MULTI_Y, verbose: true, **MULTI, num_trees: 5, num_samples: 10) }
    same_text("multiclass.fit", out)
  end

  # The tests above go through the names by prefix; here, that there are no others
  def test_everything_is_compared
    known = /\A(k_fold|k_fold_one_chain|select|cv|cv_more|random|halving|bayesopt|cv_flags|flags_random|k_fold_density|k_fold_hetero|k_fold_hetero_prior|cv_density|density_bayesopt|cv_hetero|cv_hetero_prior|hetero_random|cv_all_hetero|convergence_\w+)\.|\Aselection\.(error_by_method|best_method|important_vars_cv)\z/
    single = %w[tree_counts tree_shares split_shares split_probs split_concentrations scaled_weights]
    EXPECTED.each_value { |lines| assert_empty(lines.keys.grep_v(known) - single) }
    assert_empty(TEXTS.keys.grep_v(/\A(regression|classification)\.(fit|fit_all|cv|cv_random|cv_flags|flags_random|cv_hetero|hetero_random|new_data)\z|\Amulticlass\.(cv|fit|convergence_\w+)\z|\Apermutations\./) - ["few_rows.fit"])
  end

  # The models built on the fits: their predictions warn as the others
  def test_wrapper_models_warn_of_new_features
    treatment = X.each_index.map { |i| i % 2 }
    x = { "a" => X.map { |r| r[0] }, "g" => X.each_index.map { |i| %w[u v][i % 2] } }
    causal = nil
    assert_equal ["", ""], said { causal = BartMachine.bart_machine_causal(x, treatment, Y, propensity: false, verbose: true, **SMALL) } # as R, they print nothing
    new = { "a" => [0.5], "g" => ["w"], "extra" => [1] }
    out, err = said { causal.predict(new, verbose: true) }
    assert_equal "", out
    assert_match(/extra, g_w|g_w, extra/, err)
    assert_equal ["", ""], said { causal.predict(new) }
  end
end
