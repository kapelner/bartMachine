module BartMachine
  # The errors of a classification by the actual and the predicted class, as R's k_fold_cv() gives them. `classes`: the two labels, the one whose
  # probability is predicted first; `values`: three rows (the actual classes in that order, then the shares of errors by predicted class) of three
  # values (the predicted classes, then the share of errors by actual class); the last value of the last row is the share of all rows misclassified.
  # The shares are rounded to 3 decimals, as R's.
  ConfusionMatrix = Struct.new(:classes, :values)

  # Of {BartMachine.k_fold_cv}. `points`: the combinations of hyperparameters, as Hashes; `predictions`: a row per row of the data with the prediction
  # at every point, of models that did not see the row; `folds`: the fold of every row, from 0
  #
  # `errors`: R's k_fold_cv() errors under R's names, a value per point: "L1_err", "L2_err", "rmse" and "PseudoRsq"; for classification
  # "confusion_matrix" ({ConfusionMatrix}), "misclassification_error" (rounded to 3 decimals, as R's), "brier_score" and "log_loss"; with the
  # option `quantile` "check_loss", "PseudoR1" and "share_below" ({ExtendedModel#bart_predict_for_test_data}); with `loss_function: "log_density"` also
  # "log_density", the mean log predictive density of the responses (larger is better). `oos_error`: a value
  # per point, the RMSE, the check loss or the error that `loss_function` names (minus "log_density"); `best`: the number, from 0, of the point with the
  # smallest (the first of ties; nil: none is defined)
  #
  # `pointwise_log_density`: with `loss_function: "log_density"` a row per row of the data with the log predictive density of its response, on the scale of y, at every
  # point; else nil
  CrossValidation = Struct.new(:points, :predictions, :folds, :errors, :oos_error, :best, :pointwise_log_density)

  # Of {BartMachine.bart_machine_cv}. `model`: of all rows with the best setting, a {Model} or {MulticlassModel} like any other, or an
  # {ExtendedModel} if it is of an ordinal response, of log(y) or heteroskedastic
  #
  # `cv_stats`: R's table of the settings tried, best first, as columns: "k", "nu", "q", "num_trees", "oos_error", "percent_diff" (the difference with
  # the lowest error in percent; for "log_density", whose errors can have any sign, that of their exponentials), "alpha", "num_cuts" (nil: the values
  # of the data) and "share" (of the length of the chains that the error is from).
  # With two values of sample_k_cvs, sparse_cvs or heteroskedastic_cvs also "sample_k", "sparse" or "heteroskedastic" (1 or 0).
  # Those of a multiclass model are "k", "num_trees", "alpha", "brier_score", "log_loss", "misclassification_error", "oos_error" and "percent_diff".
  #
  # `folds`: the fold of every row, from 0; `cv_trials`: of a search, its trials in their order, as columns: "k", "nu", "q", "alpha", "num_trees", "share",
  # "oos_error", "round" (from 1) and "num_cuts"; nil for a grid
  FitCV = Struct.new(:model, :cv_stats, :folds, :cv_trials) do
    # @return [String]
    def inspect = "#<BartMachine::FitCV #{model.inspect}, #{cv_stats["k"].size} settings>"
  end

  # Of {BartMachine.var_selection_by_permute_cv}. `best_method`: the rule whose features predict best out of fold, "local", "global_max" or "global_se";
  # `important_vars_cv`: the names of the features that it selects from all rows; `error_by_method`: by rule, its error in every fold (the squared
  # errors, or the number misclassified; of an ordinal response the sum of the ranked probability scores); `folds`: the fold of every row, from 0; `inclusion_proportions`, `local`, `global_max` and `global_se`: of the
  # selection from all rows, as in {SelectedVariables}
  SelectedVariablesCV = Struct.new(:best_method, :important_vars_cv, :error_by_method, :folds, :inclusion_proportions, :local, :global_max, :global_se)

  # The errors that a choice among settings can minimize (R's loss_function), by their codes; the engine checks which of them the response allows. "rps", the ranked
  # probability score, is for ordinal responses, whose default it is: the sum over the cutpoints of the Brier scores of P(y <= level). "rmse" and "log_density" are for regression
  LOSSES = %w[brier log misclassification rps rmse log_density].freeze
  # The ways to look for the best setting, by their codes
  SEARCHES = %w[grid random halving bayesopt].freeze
  SELECTION_RULES = %w[local global_max global_se].freeze
  private_constant :SELECTION_RULES

  class << self
    # Cross-validation of every combination of values of hyperparameters (R: k_fold_cv() at each): the out-of-fold predictions and their errors.
    #
    # As in R, the models of the folds of a regression have one chain unless `num_chains` is given.
    #
    # An ordinal response is one given with its `levels` among the options, from the lowest to the highest; `ordinal_link`, `linear_covariates` and `random_intercepts` of
    # {bart_machine_ordinal} can then be given too. The grid has no nu and q then, `predictions` are the
    # probabilities of the levels, [row][point][level], the classes of the confusion matrices the levels in their order, and the errors have "ranked_probability_score" too.
    #
    # @param grid [Hash, Array<Hash>] Arrays of values for any of `k`, `q`, `nu`, `alpha` and `num_trees`, whose every combination is a point (the
    #   first name varying slowest), or an Array of points, each a Hash of such values (e.g. to pair `nu` and `q`, as R's `nu_q_cvs`); the others are as
    #   in the options
    # @param folds_vec [Array<Integer>, nil] the fold, 0, ..., k_folds - 1, of every row; by default at random, following from the seed
    # @param loss_function [String, Symbol] what `oos_error` and `best` are of, for classification: "brier" (the default), "log" or "misclassification"; for regression
    #   "rmse" (the default) or "log_density", minus the mean log predictive density of the responses on the scale of y, which judges the whole predictive distribution, not only
    #   its mean (the models of the folds then have other seeds, as in R); for an ordinal response also "rps", its default
    # @param heteroskedastic [Boolean] for regression: the models have a noise whose standard deviation depends on the predictors, as in {bart_machine_extended}; `nu` and `q` have no
    #   effect on them
    # @param num_variance_trees [Integer, nil] the trees of the forest of that standard deviation (50)
    # @param variance_prior_sd [Float, nil] the prior of that forest, as in {bart_machine_extended} (1.5)
    # @param prob_rule_class [Float] a class is predicted where its probability is above this
    # @param summarize_posterior_via [String, Symbol] for regression: whether the prediction of a row is the "mean", the "median" or the "mode" of its posterior draws, as for
    #   {Model#predict}. The errors are those of these predictions
    # @param verbose [Boolean] warn (`warn`), as R does, if a few extreme draws rule some of the means of models of log(y)
    # @return [CrossValidation]
    def k_fold_cv(x, y, grid = {}, k_folds: 5, folds_vec: nil, loss_function: nil, prob_rule_class: 0.5, heteroskedastic: false, num_variance_trees: nil,
                  variance_prior_sd: nil, summarize_posterior_via: "mean", classification: nil, positive_class: nil, num_threads: nil, progress: nil, verbose: false, **options)
      via = summary_code(summarize_posterior_via)
      ordinal = ordinal_problem(x, y, options, classification, positive_class)
      points, columns = grid_points(grid)
      of_noise = heteroskedastic || !variance_prior_sd.nil? # the engine refuses the prior without heteroskedastic models
      raise ArgumentError, "heteroskedastic needs a numeric response" if of_noise && ordinal
      raise ArgumentError, "summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities" if ordinal && via != 0
      return ordinal_k_fold_cv(ordinal, points, columns, k_folds, folds_vec, loss_function, num_threads, progress) if ordinal

      arguments, classes = problem(x, y, classification, positive_class, without_ordinal(options))
      points_and_folds = [columns, points.size, engine_folds(folds_vec, k_folds), k_folds, code_of(loss_function || "brier", LOSSES, "loss_function")]
      if of_noise
        raise ArgumentError, "heteroskedastic needs a numeric response" if classes

        table, response, _, given = arguments
        entries = Core.regression_k_fold_cv(table, response, given, variance_forest(heteroskedastic, num_variance_trees, variance_prior_sd), *points_and_folds, threads(num_threads),
                                            progress, via)
      else
        entries = Core.k_fold_cv(*arguments, *points_and_folds, Float(prob_rule_class), threads(num_threads), progress, via)
      end
      results = WrapperModel.results(entries)
      warn_unreliable_means(results, results["folds"].size) if verbose
      errors = results.slice("L1_err", "L2_err", "rmse", "PseudoRsq", "log_density", "check_loss", "PseudoR1", "share_below", "confusion_matrix",
                             "misclassification_error", "brier_score", "log_loss")
      if classes
        matrices = errors["confusion_matrix"]
        errors["confusion_matrix"] = points.each_index.map { |g| ConfusionMatrix.new(classes.reverse, matrices.map { |row| row[3 * g, 3] }) }
      end
      best = results["best"].first
      CrossValidation.new(points, results["y_hat"], from_zero(results["folds"]), errors, results["oos_error"], best.nan? ? nil : best.to_i, results["pointwise_log_density"])
    end

    # R's bartMachineCV(): tries settings of the hyperparameters by cross-validation and builds the model of all rows with the best one. A y with
    # more than two classes makes a {MulticlassModel}, for which only a grid of num_trees, k and alpha can be tried.
    #
    # An ordinal response is one given with its `levels` among the options, from the lowest to the highest; `ordinal_link`, `linear_covariates` and `random_intercepts` of
    # {bart_machine_ordinal} can then be given too. The model is then an {ExtendedModel}, chosen by any
    # search and without nu_q_cvs; with the link "cloglog", whose prior has no k, k_cvs has one value.
    #
    # @param num_trees_cvs [Array<Integer>, nil] the numbers of trees to try (50 and 200)
    # @param k_cvs [Array<Numeric>, nil] the values of k (2, 3, 5 for regression, 0.5, 1, 2 for classification and ordinal responses, 1, 2, 3.5 for "logit", only 2 if k is drawn)
    # @param nu_q_cvs [Array<Array(Numeric, Numeric)>, nil] pairs of nu and q, for regression only ([3, 0.9], [3, 0.99], [10, 0.75])
    # @param alpha_cvs [Array<Float>, nil] the values of alpha (that of the options)
    # @param num_cuts_cvs [Array<Integer, nil>, nil] the values of num_cuts; nil (or 0) in it: the values of the data
    # @param sample_k_cvs [Array<Boolean>, nil] [false, true] compares a k that is drawn with the trees with the fixed values of k: one more setting for each
    #   combination of the others (sample_k is that of the options). Not for multiclass models; nor is sparse_cvs
    # @param sparse_cvs [Array<Boolean>, nil] [true, false] compares models with and without the sparse prior, twice the grid (sparse is that of the options)
    # @param heteroskedastic_cvs [Array<Boolean>, nil] for regression: [false, true] compares models with a constant variance of the noise with those of `heteroskedastic`, by
    #   "log_density" unless `loss_function` says otherwise. nu and q have no effect on the latter, so only the first pair of nu_q_cvs is tried with them
    # @param k_folds [Integer, nil] 5 by default
    # @param folds_vec [Array<Integer>, nil] the fold, 0, ..., k_folds - 1, of every row; by default at random, following from the seed
    # @param loss_function [String, Symbol, nil] what a classification minimizes: "brier" (the default), "log" or "misclassification"; a regression "rmse" (the default)
    #   or "log_density", minus the mean log predictive density of the held-out responses on the scale of y, which judges the whole predictive distribution, not only its mean;
    #   an ordinal response "rps", the ranked probability score (its default), or one of the others
    # @param prob_rule_class [Float, nil] of the misclassification loss (0.5)
    # @param search [String, Symbol, nil] "grid" (the default) tries every combination; "random", "halving" and "bayesopt" search between the smallest
    #   and the largest of the values above
    # @param search_budget [Integer, nil] the work of a search, in settings; by default the size of the grid
    # @param cv_chain_share [Float, nil] the share of the burn-in and the samples that the models of the folds have (1)
    # @param share_models [Boolean, nil] let settings that differ in nu and q only share their models where that is accurate (true)
    # @param heteroskedastic [Boolean] for regression: all models have a noise whose standard deviation depends on the predictors, as in {bart_machine_extended}
    # @param num_variance_trees [Integer, nil] the trees of the forest of that standard deviation (50)
    # @param variance_prior_sd [Float, nil] the prior of that forest, as in {bart_machine_extended} (1.5)
    # @param verbose [Boolean] print R's lines: the settings before they are tried, the one that was chosen, and the messages of the model that is built with it
    # @param print_tree_illustrations [Boolean] draw the trees of the model that is built, as in {bart_machine}
    # @param options those of {bart_machine}
    # @param wait [Boolean] false returns at once, a {BartMachineBuild} as of {bart_machine}, whose bart_machine_wait returns the {FitCV}. A stop during the cross-validation
    #   leaves nothing; after it, only the final model has fewer draws
    # @return [FitCV, BartMachineBuild] the model with the table of the settings. With `response_transform: "log"` it is an {ExtendedModel}, and the errors are those of log(y), as in R, but
    #   "log_density" is of the density of y. It is one too if the chosen setting is heteroskedastic
    def bart_machine_cv(x, y, num_trees_cvs: nil, k_cvs: nil, nu_q_cvs: nil, alpha_cvs: nil, num_cuts_cvs: nil, sample_k_cvs: nil, sparse_cvs: nil, heteroskedastic_cvs: nil,
               k_folds: nil, folds_vec: nil, heteroskedastic: false, num_variance_trees: nil, variance_prior_sd: nil, loss_function: nil, prob_rule_class: nil, search: nil, search_budget: nil,
               cv_chain_share: nil, share_models: nil, classification: nil, positive_class: nil,
               num_threads: nil, progress: nil, verbose: false, print_tree_illustrations: false, wait: true, **options)
      refuse_in_background(wait, progress)
      raise ArgumentError, "nu_q_cvs must be pairs of nu and q" if nu_q_cvs && !nu_q_cvs.all? { |pair| pair.is_a?(Array) && pair.size == 2 }
      raise ArgumentError, "give heteroskedastic_cvs or heteroskedastic, not both" if heteroskedastic && heteroskedastic_cvs

      heteroskedastic_cvs = [true] if heteroskedastic
      engine_folds(nil, k_folds) if k_folds && folds_vec.nil?
      ordinal = ordinal_problem(x, y, options, classification, positive_class)
      loss_function ||= "rps" if ordinal
      loss = loss_function && code_of(loss_function, LOSSES, "loss_function")
      cv = {
        "num_trees_cvs" => integers(num_trees_cvs, "num_trees_cvs"), "k_cvs" => floats(k_cvs, "k_cvs"),
        "nu_cvs" => floats(nu_q_cvs&.map(&:first), "nu_q_cvs"), "q_cvs" => floats(nu_q_cvs&.map(&:last), "nu_q_cvs"),
        "alpha_cvs" => floats(alpha_cvs, "alpha_cvs"), "num_cuts_cvs" => integers(num_cuts_cvs&.map { |v| v.nil? ? 0 : v }, "num_cuts_cvs"),
        "sample_k_cvs" => flags(sample_k_cvs, "sample_k_cvs"), "sparse_cvs" => flags(sparse_cvs, "sparse_cvs"),
        "heteroskedastic_cvs" => flags(heteroskedastic_cvs, "heteroskedastic_cvs"),
        "folds" => folds_vec && engine_folds(folds_vec, k_folds || 5), "num_folds" => k_folds, "loss" => loss,
        "prob_rule" => prob_rule_class, "search" => search && code_of(search, SEARCHES, "search"), "search_budget" => search_budget,
        "cv_chain_share" => cv_chain_share, "share_models" => share_models
      }.compact
      options = without_ordinal(options)
      if ordinal
        messages = ->(stats) { Core.ordinal_cv_messages(ordinal.given, ordinal.extended, cv, stats) }
        fitted = -> { Core.fit_ordinal_cv(*ordinal.arguments, cv, threads(num_threads), progress) }
        started = -> { Core::Build.fit_ordinal_cv(*ordinal.arguments, cv, threads(num_threads)) }
        classes = ordinal.levels
        fit_messages = ->(best) { Core.extended_fit_messages(ordinal.table, ordinal.codes.size, false, ordinal.given.merge(best), ordinal.extended, true, "1", false) }
        kind = ExtendedModel
      elsif multiclass?(y, classification, positive_class)
        refuse_illustrations if print_tree_illustrations
        table, codes, classes, given, multiclass = multiclass_problem(x, y, options.slice(*MULTICLASS_OPTIONS), options.except(*MULTICLASS_OPTIONS))
        messages = ->(stats) { Core.multiclass_cv_messages(given, multiclass, cv, stats) }
        fitted = -> { Core.fit_multiclass_cv(table, codes, class_texts(classes), given, multiclass, cv, threads(num_threads), progress) }
        started = -> { Core::Build.fit_multiclass_cv(table, codes, class_texts(classes), given, multiclass, cv, threads(num_threads)) }
        fit_messages = ->(_) { Core.multiclass_fit_messages(classes.size, given, multiclass) }
        kind = MulticlassModel
      else
        arguments, classes = problem(x, y, classification, positive_class, without_multiclass(options))
        raise ArgumentError, "variance_prior_sd needs a numeric response" if variance_prior_sd && classes

        table, response, classified, given = arguments
        of_noise = !classes && (variance_prior_sd || heteroskedastic_cvs&.include?(true)) # the engine refuses the prior without heteroskedastic models
        messages = ->(stats) { Core.cv_messages(classified, given, cv, stats) }
        fitted = lambda do
          if of_noise
            Core.fit_regression_cv(table, response, given, variance_forest(false, num_variance_trees, variance_prior_sd), cv, threads(num_threads), progress)
          else
            Core.public_send(of_log?(options) ? :fit_extended_cv : :fit_cv, *arguments, cv, threads(num_threads), progress)
          end
        end
        started = lambda do
          next Core::Build.fit_cv(*arguments, cv, threads(num_threads)) unless of_noise || (of_log?(options) && !classes)

          Core::Build.fit_regression_cv(table, response, given, of_noise ? variance_forest(false, num_variance_trees, variance_prior_sd) : {}, cv, threads(num_threads))
        end
        fit_messages = ->(best) { fit_messages_of(table, classified, given.merge(best), classes, y) }
      end
      result_of = lambda do |core, stats|
        kind ||= core.is_a?(Core::Extended) ? ExtendedModel : Model
        cv_result(kind.new(core, classes), stats)
      end
      draw = ->(core) { illustrate(core.is_a?(Core::Extended) ? core.trees : core, verbose) if print_tree_illustrations }
      unless wait
        build = started.call
        say("bartMachine cross-validates in the background...") if verbose
        return BartMachineBuild.new(build) { |core| result_of.call(core, build.stats).tap { draw.call(core) } }
      end

      say(messages.call(nil)) if verbose
      core, stats = fitted.call
      result = result_of.call(core, stats)
      if verbose
        say(messages.call(stats))
        best = result.cv_stats.slice("k", "nu", "q", "alpha", "num_trees", "num_cuts").transform_values(&:first)
        say(fit_messages.call(best.transform_values { |v| v.nil? ? 0 : v })) # num_cuts: the values of the data
      end
      draw.call(core)
      result
    end

    # R's var_selection_by_permute_cv(): which of the three rules of {var_selection_by_permute} selects the features that predict best out of fold, and what it
    # selects from all rows. The models that select have R's settings: one chain for regression and one per thread for classification (whose result
    # therefore depends on num_threads, as in R), at most 250 iterations of burn-in, at least 100 samples and no sparse prior.
    #
    # An ordinal response, given with its `levels` in `options`, is as in {var_selection_by_permute}; its rules are compared by the ranked probability score.
    #
    # @param folds_vec [Array<Integer>, nil] the fold, 0, ..., k_folds - 1, of every row; by default at random, following from the seed of the options
    # @param num_replicates [Integer] models whose shares of the splits are averaged
    # @param num_trees [Integer] of the models that select
    # @param alpha [Float] the level, which needs at least 1 / alpha - 1 permutations
    # @param num_trees_final [Integer] of the models that predict from the selected features
    # @param prob_rule_class [Float] for classification: a class is predicted where its probability is above this
    # @param verbose [Boolean] warn as R does (`warn`) when no feature can be selected with so few permutations at this alpha
    # @param options [Hash] the options of the models; num_trees and alpha belong to the selection here
    # @return [SelectedVariablesCV]
    def var_selection_by_permute_cv(x, y, k_folds: 5, folds_vec: nil, num_replicates: 5, num_permutations: 100, num_trees: 20, alpha: 0.05, num_trees_final: 50,
                            prob_rule_class: 0.5, classification: nil, positive_class: nil, num_threads: nil, progress: nil, verbose: false, options: {})
      ordinal = ordinal_problem(x, y, options, classification, positive_class)
      arguments, = problem(x, y, classification, positive_class, without_ordinal(options)) unless ordinal
      warn_permutations(num_permutations, alpha) if verbose
      if ordinal
        features, results = ordinal_function(ordinal, "select_variables_cv",
                                             { "folds" => engine_folds(folds_vec, k_folds), "num_folds" => k_folds, "num_replicates" => num_replicates,
                                               "num_permutations" => num_permutations, "num_trees" => num_trees, "alpha" => Float(alpha), "num_trees_final" => num_trees_final },
                                             num_threads, progress)
      else
        features, entries = Core.select_variables_cv(*arguments, engine_folds(folds_vec, k_folds), k_folds, num_replicates, num_permutations, num_trees,
                                                     Float(alpha), num_trees_final, Float(prob_rule_class), threads(num_threads), progress)
        results = WrapperModel.results(entries)
      end
      rules = results["chosen"].transpose.map { |rule| features.zip(rule).select { |_, chosen| chosen == 1 }.map(&:first) }
      SelectedVariablesCV.new(SELECTION_RULES[results["best_method"].first.to_i], results["important_vars_cv"].map { |j| features[j.to_i] },
                              SELECTION_RULES.zip(results["error_by_method"].transpose).to_h, from_zero(results["folds"]),
                              features.zip(results["inclusion"]).to_h, *rules)
    end

    private

    # The points of a grid (a Hash of Arrays or an Array of Hashes), and their values by name as the compiled part takes them
    def grid_points(grid)
      if grid.is_a?(Array)
        raise ArgumentError, "the grid has no points" if grid.empty?

        points = grid.map { |point| point.transform_keys(&:to_sym) }
        names = points.first.keys
        raise ArgumentError, "every point of the grid must have the same names" unless points.all? { |point| point.keys.sort == names.sort }
      else
        grid = grid.transform_keys(&:to_sym)
        names = grid.keys
        first, *others = grid.values.map(&:to_a)
        points = first ? first.product(*others).map { |values| names.zip(values).to_h } : [{}]
        raise ArgumentError, "a part of the grid is empty" if points.empty?
      end
      unknown = names - %i[k q nu alpha num_trees]
      raise ArgumentError, "#{unknown.first} cannot be in the grid: it can have k, q, nu, alpha and num_trees" unless unknown.empty?

      [points, names.to_h { |name| [name.to_s, points.map { |p| p[name] }.pack(name == :num_trees ? "l*" : "d*")] }]
    end

    # Folds from 0 as those of the engine, from 1; nil: at random
    def engine_folds(folds, k_folds)
      raise ArgumentError, "k_folds must be at least 2" if Integer(k_folds) < 2
      return "".b if folds.nil?
      raise ArgumentError, "folds_vec is empty" if folds.empty?

      folds = folds.map { |f| Integer(f) }
      raise ArgumentError, "fold must be 0, ..., k_folds - 1" if folds.any? { |f| !f.between?(0, k_folds - 1) }

      folds.map { |f| f + 1 }.pack("l*")
    end

    def from_zero(values) = values.map { |v| v.to_i - 1 }

    def code_of(value, names, what)
      names.index(value.to_s) || raise(ArgumentError, "#{what} must be one of #{names.join(", ")}")
    end

    def variance_forest(heteroskedastic, num_variance_trees, variance_prior_sd)
      extended_options(nil, nil, heteroskedastic: heteroskedastic, num_variance_trees: num_variance_trees, variance_prior_sd: variance_prior_sd && Float(variance_prior_sd))
    end

    def floats(values, name) = values && given_values(values, name).map { |v| Float(v) }.pack("d*")

    def integers(values, name)
      return nil if values.nil?
      raise TypeError, "#{name} must be whole numbers" unless given_values(values, name).all?(Integer)

      values.to_a.pack("l*")
    end

    def flags(values, name)
      return nil if values.nil?
      raise TypeError, "#{name} must be true or false values" unless given_values(values, name).all? { |v| [true, false].include?(v) }

      values.to_a.map { |v| v ? 1 : 0 }.pack("l*")
    end

    def given_values(values, name)
      values = values.to_a
      raise ArgumentError, "#{name} has no values" if values.empty?

      values
    end

    def cv_result(model, entries)
      results = WrapperModel.results(entries)
      columns = results.except("folds").to_h do |name, values|
        whole = %w[num_trees round num_cuts].include?(name.delete_prefix("trial_"))
        [name, whole ? values.map { |v| v.nan? ? nil : v.to_i } : values]
      end
      trials, stats = columns.partition { |name, _| name.start_with?("trial_") }.map(&:to_h)
      FitCV.new(model, stats, from_zero(results["folds"]), trials.empty? ? nil : trials.transform_keys { |name| name.delete_prefix("trial_") })
    end
  end
end
