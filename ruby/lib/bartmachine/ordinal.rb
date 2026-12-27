module BartMachine
  # The keywords that make a response ordinal, those of {BartMachine.bart_machine_ordinal}. {BartMachine.k_fold_cv}, {BartMachine.bart_machine_cv},
  # {BartMachine.cov_importance_test}, {BartMachine.investigate_var_importance} and {BartMachine.interaction_investigator} take them among their options,
  # {BartMachine.var_selection_by_permute} and {BartMachine.var_selection_by_permute_cv} in the Hash of the options of the models: `levels`, the values of y from the
  # lowest to the highest, which every ordinal response needs, and `ordinal_link`, `linear_covariates` and `random_intercepts`.
  ORDINAL_OPTIONS = %i[levels ordinal_link linear_covariates random_intercepts].freeze
  # The losses of an ordinal response, by their codes. "rps", the ranked probability score, is the default: the sum over the cutpoints of the Brier scores of P(y <= level)
  ORDINAL_LOSSES = (LOSSES + %w[rps]).freeze

  # An ordinal response with its data and options, as the compiled part takes them
  OrdinalProblem = Struct.new(:table, :codes, :given, :extended, :levels) do
    def arguments = [table, codes.pack("l*"), given, extended]
    def names = table.map(&:first)
  end
  private_constant :OrdinalProblem

  class << self
    private

    # The problem if the options have levels; else nil, and an error if they have another of ORDINAL_OPTIONS
    def ordinal_problem(x, y, options, classification = nil, positive_class = nil)
      own = options.transform_keys(&:to_sym).slice(*ORDINAL_OPTIONS).compact
      unless own.key?(:levels)
        raise ArgumentError, "#{own.keys.first} is for an ordinal response here: give its levels from the lowest to the highest" unless own.empty?

        return nil
      end
      unless classification.nil? && positive_class.nil?
        raise ArgumentError, "classification and positive_class are for a response of two classes, and y is ordinal"
      end

      ordinal_problem_of(x, y, own[:levels], own[:ordinal_link], own[:linear_covariates], own[:random_intercepts], without_ordinal(options))
    end

    def without_ordinal(options) = options.reject { |name, _| ORDINAL_OPTIONS.include?(name.to_sym) }

    def ordinal_problem_of(x, y, levels, ordinal_link, linear_covariates, random_intercepts, options)
      code = levels.to_a.each_with_index.to_h
      raise ArgumentError, "a level is given twice" if code.size != levels.size

      codes = y.to_a.map { |v| code.fetch(v) { raise ArgumentError, "#{v.inspect} is not one of the levels" } }
      table = Data.training(x)
      raise ArgumentError, "the data have #{Data.size(table)} rows and the response #{codes.size} values" if Data.size(table) != codes.size

      linear_covariates = [linear_covariates] if linear_covariates.is_a?(String) || linear_covariates.is_a?(Symbol)
      extended = extended_options(linear_covariates, random_intercepts, ordinal_link: ordinal_link && code_of(ordinal_link, ORDINAL_LINKS, "ordinal_link"),
                                                                        labels: levels.map { |v| Model.label(v).encode("UTF-8") })
      OrdinalProblem.new(table, codes, Data.options(options, table.map(&:first)), extended, levels.to_a)
    end

    # One of the functions of the engine with many ordinal models: the names of the features and the results
    def ordinal_function(problem, what, arguments, num_threads, progress)
      features, entries = Core.ordinal_function(*problem.arguments, what, arguments.compact, threads(num_threads), progress)
      [features, WrapperModel.results(entries)]
    end

    def ordinal_k_fold_cv(problem, points, columns, k_folds, folds_vec, loss_function, num_threads, progress)
      arguments = { "num_points" => points.size, "folds" => engine_folds(folds_vec, k_folds), "num_folds" => k_folds,
                    "loss" => code_of(loss_function || "rps", ORDINAL_LOSSES, "loss_function"), **columns.transform_keys { |name| "grid_#{name}" } }
      _, results = ordinal_function(problem, "k_fold_cv", arguments, num_threads, progress)
      size = problem.levels.size
      errors = results.slice("misclassification_error", "ranked_probability_score", "brier_score", "log_loss")
      errors["confusion_matrix"] = points.each_index.map do |g|
        ConfusionMatrix.new(problem.levels, results["confusion_matrix"].map { |row| row[(size + 1) * g, size + 1] })
      end
      predictions = results["phat"].map { |row| row.each_slice(size).to_a }
      best = results["best"].first
      CrossValidation.new(points, predictions, from_zero(results["folds"]), errors, results["oos_error"], best.nan? ? nil : best.to_i)
    end

    def ordinal_permutation_test(problem, which, num_permutations, stop_after, num_threads, progress)
      numbers = which.map { |c| Data.index(c, problem.names) }
      _, results = ordinal_function(problem, "permutation_test", { "columns" => numbers.pack("l*"), "num_permutations" => Integer(num_permutations), "stop_after" => stop_after },
                                    num_threads, progress)
      PermutationTest.new(results["fit"].first, results["permuted_fits"], results["p_value"].first, true, problem.codes.size, problem.names.values_at(*numbers), false, true)
    end

    def ordinal_selection(problem, num_replicates, num_permutations, num_trees, alpha, num_threads, progress)
      features, results = ordinal_function(problem, "select_variables", { "num_replicates" => num_replicates, "num_permutations" => num_permutations, "num_trees" => num_trees,
                                                                          "alpha" => Float(alpha) }, num_threads, progress)
      rules = %w[local global_max global_se].map { |rule| results[rule].map { |j| features[j.to_i] } }
      SelectedVariables.new(features.zip(results["inclusion"]).to_h, *rules, features.zip(results["local_cutoff"]).to_h, results["global_max_cutoff"].first,
                            features.zip(results["global_se_cutoff"]).to_h)
    end
  end

  class ExtendedModel
    # R's `pd_plot()` of an ordinal model: the average probability of every level over the rows of x if a feature had each of the values in all of them, and the same of
    # the latent mean, whose larger values mean higher levels. The figure has a panel per level.
    # @param j [String, Symbol, Integer] a name or number (from 0) of the features of {#trees}, or a name of {#linear_covariates}
    # @param values [Array<Numeric>]
    # @param plot [Boolean] whether the result has the plot, as `figure`
    # @param verbose [Boolean] as for {#predict}
    # @return [PartialDependence] whose averages are [value][draw][level] and latent [value][draw]
    def pd_plot(x, j, values, conf_level: 0.95, plot: true, num_threads: nil, verbose: false)
      raise ArgumentError, "pd_plot is for ordinal models here: R has none for the others with additions to the sampler" unless ordinal?

      names = trees.features + linear_covariates
      number = Data.index(j, names, "feature")
      values = values.map { |v| Float(v) }
      data, rows = table(x, verbose)
      results = WrapperModel.results(@core.partial_dependence(data, rows, number, values.pack("d*"), BartMachine.threads(num_threads)))
      averages = results["averages"].map { |row| row.each_slice(num_samples).to_a.transpose }
      if plot
        flat = results["averages"].transpose.flatten.pack("d*") # value fastest
        figure = Figure.new([Core.figure_multiclass_partial_dependence(values.pack("d*"), flat, num_samples, classes.map { |c| c.to_s.encode("UTF-8") }, Float(conf_level),
                                                                       names[number].encode("UTF-8"))])
      end
      PartialDependence.new(values, averages, figure, results["latent"])
    end
  end
end
