require "etc"

module BartMachine
  # `fit`: of the model to its training data, the pseudo R^2 or, for classification, the share misclassified; `permuted_fits`: of the models of permuted data;
  # `p_value`: (b + 1) / (number of permutations + 1), where b of them fit at least as well; `multiclass`: whether the response has three or more classes, whose
  # fits are multiclass Brier scores; `ordinal`: whether it is ordinal, whose fits are ranked probability scores
  PermutationTest = Struct.new(:fit, :permuted_fits, :p_value, :classification, :num_rows, :columns, :multiclass, :ordinal) do
    # The fits of the permuted models and that of the model (R: cov_importance_test).
    # @return [Figure]
    def figure(title: nil)
      given = title
      title ||= columns.empty? ? "bartMachine omnibus test for covariate importance" : "bartMachine test for importance of covariate(s)"
      if multiclass
        title += "#{": " unless columns.empty?}#{columns.join(", ")} (multiclass)" if given.nil?
        return Figure.new([Core.figure_multiclass_permutation_test(fit, permuted_fits.pack("d*"), p_value, title.encode("UTF-8"))])
      end
      if ordinal
        title += ": #{columns.join(", ")}" if given.nil? && !columns.empty?
        return Figure.new([Core.figure_ordinal_permutation_test(fit, permuted_fits.pack("d*"), p_value, title.encode("UTF-8"))])
      end
      Figure.new([Core.figure_permutation_test(fit, permuted_fits.pack("d*"), p_value, classification, num_rows, title.encode("UTF-8"))])
    end
  end

  # `inclusion_proportions`: the average share of the splits on every feature; `local`, `global_max` and `global_se`: the features that the three rules choose, of
  # which the first is the least strict and the second the strictest
  #
  # `local_cutoffs`, `global_max_cutoff` and `global_se_cutoffs` are what the share of a feature must exceed to be chosen by each rule.
  SelectedVariables = Struct.new(:inclusion_proportions, :local, :global_max, :global_se, :local_cutoffs, :global_max_cutoff, :global_se_cutoffs) do
    # The shares of the features with what they must exceed, by the local and by the global rules (R: var_selection_by_permute).
    # @param num_var_plot [Integer, nil] only so many of the features with the largest shares
    # @return [Figure]
    def figure(num_var_plot: nil)
      features = inclusion_proportions.keys
      chosen = [local, global_max, global_se].map { |rule| rule.map { |name| features.index(name) }.pack("l*") }
      Figure.new([Core.figure_variable_selection(features, inclusion_proportions.values.pack("d*"), *chosen, local_cutoffs.values.pack("d*"),
                                                 global_max_cutoff, global_se_cutoffs.values.pack("d*"), num_var_plot || features.size)])
    end
  end

  # `features`; `proportions`: a row per model with the share of each feature among its splits
  VarImportance = Struct.new(:features, :proportions) do
    # @return [Hash{String => Float}] the average share of each feature
    def mean = features.zip(Data.reduce(proportions, of_rows: false, mean: true)).to_h

    # @return [Hash{String => Float}] the standard deviation of the shares between the models
    def sd
      features.zip(proportions.transpose.map { |v| Math.sqrt(v.sum { |x| (x - v.sum / v.size)**2 } / (v.size - 1)) }).to_h
    end

    # The average shares with their standard errors, largest first (R: investigate_var_importance).
    # @return [Figure]
    def figure(num_var_plot: nil)
      Figure.new([Core.figure_var_importance(features, mean.values.pack("d*"), sd.values.pack("d*"), proportions.size, num_var_plot || features.size)])
    end
  end

  # `features`; `mean` and `sd`: matrices, of which the upper triangle says how often two features interact, on average over the models, and how much that
  # varies (the rest is NaN); `num_replicates`
  Interactions = Struct.new(:features, :mean, :sd, :num_replicates) do
    # The pairs that interact most, with their standard errors (R: interaction_investigator).
    # @return [Figure]
    def figure(num_var_plot: 50)
      Figure.new([Core.figure_interactions(features, mean.transpose.flatten.pack("d*"), sd.transpose.flatten.pack("d*"), num_replicates, num_var_plot)])
    end
  end

  # `tree_counts`: the numbers of trees; `rmses`: a row per replicate with the error for each number of trees; `in_sample`
  RmseByNumTrees = Struct.new(:tree_counts, :rmses, :in_sample) do
    # The average RMSE with its spread for every number of trees (R: rmse_by_num_trees).
    # @return [Figure]
    def figure
      Figure.new([Core.figure_rmse_by_num_trees(tree_counts.pack("l*"), rmses.transpose.flatten.pack("d*"), rmses.size, in_sample)])
    end
  end

  class << self
    # @return [String] the version of the C++ engine, which is that of the R package it comes from
    def engine_version = Core::ENGINE_VERSION

    # How the engine was compiled (R's bart_machine_build_info()): "version", "compiler", "openmp", "kernels" (the vectorized version of the inner loops in use
    # on this processor) and "fast_math". Results do not depend on any of them.
    # @return [Hash{String => String, Boolean}]
    def bart_machine_build_info
      info = Core.build_info.lines(chomp: true).to_h { |line| line.split("=", 2) }
      { "version" => engine_version, **info.transform_values { |v| { "true" => true, "false" => false }.fetch(v, v) } }
    end

    # Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's set_bart_machine_gpu()). It needs
    # the GPU library, whose path is the environment variable BARTMACHINE_GPU_LIBRARY. The CPU does the work whenever a GPU cannot: {bart_machine_gpu_status} says why.
    # @param gpu [String, Symbol] "auto" for the best one there is, "nvidia", "amd", "intel", "apple", or "off", with which a process starts
    # @return [nil]
    def set_bart_machine_gpu(gpu = "auto")
      Core.set_gpu(gpu.to_s)
      nil
    end

    # @return [String] the GPU that predicted last, or CPU and why; before the first prediction, what would be used (R's bart_machine_gpu_status())
    def bart_machine_gpu_status = Core.gpu_status

    # The GPUs of this computer, best first (R's bart_machine_gpu_devices()); none without the GPU library. :precision is "double" or "single", :integrated
    # whether it is part of the processor, which "auto" leaves out, and :memory in bytes.
    # @return [Array<Hash{Symbol => String, Boolean, Integer}>]
    def bart_machine_gpu_devices
      Core.gpu_devices.lines(chomp: true).map do |line|
        name, vendor, backend, precision, integrated, memory = line.split("\t")
        { name: name, vendor: vendor, backend: backend, precision: precision, integrated: integrated == "true", memory: memory.to_i }
      end
    end

    # The average of the predictions of several models at the rows of x, by the engine (R's predict() of a bartMachineArr): of the response or, for
    # classification, of the probability of the last of their classes. The models must have the same columns (as models of the same data do) and be
    # all regressions or all classifications.
    # @param models [Array<Model>]
    # @return [Array<Float>]
    def predict_bart_machine_arr(models, x, num_threads: nil, verbose: false)
      models = models.to_a
      raise ArgumentError, "give one or more models (BartMachine::Model)" if models.empty? || !models.all?(Model)

      data, rows = models.first.send(:table, x, verbose)
      Core.average_prediction(models.map(&:core), data, rows, threads(num_threads)).unpack("d*")
    end

    # The errors of predictions of y, by the engine, with the bits of R's (the in-sample errors of a model, k_fold_cv).
    # @return [Hash{String => Float}] "L1_err" (the sum of the absolute errors), "L2_err" (the sum of their squares), "rmse" and "PseudoRsq"
    #   (1 - L2 / the sum of squares of y around its mean)
    def regression_errors(y, prediction)
      l1, l2, rmse, rsq = Core.regression_errors(numbers(y, "y").pack("d*"), numbers(prediction, "prediction").pack("d*")).unpack("d*")
      { "L1_err" => l1, "L2_err" => l2, "rmse" => rmse, "PseudoRsq" => rsq }
    end

    # The errors of the probabilities of a class, by the engine, with the bits of R's (k_fold_cv, the confusion matrix of a model).
    # @param y [Array] true (or 1) where the row is of the class whose probability prob is, false (or 0) otherwise
    # @param prob_rule_class [Float] the class is predicted where its probability is above this
    # @return [Hash{String => Object}] "counts" (2 x 2, actual by predicted, that class first), "misclassification_error" (the share),
    #   "brier_score" and "log_loss"
    def classification_errors(y, prob, prob_rule_class: 0.5)
      actual = y.to_a.map do |v|
        case v
        when true, 1, 1.0 then 1.0
        when false, 0, 0.0 then 0.0
        else raise ArgumentError, "y must be true (or 1) for the class of the probabilities and false (or 0) otherwise"
        end
      end
      counts, values = Core.classification_errors(actual.pack("d*"), numbers(prob, "prob").pack("d*"), Float(prob_rule_class))
      misclassified, brier, log_loss = values.unpack("d*")
      { "counts" => counts.unpack("l*").each_slice(2).to_a, "misclassification_error" => misclassified, "brier_score" => brier, "log_loss" => log_loss }
    end

    # @return [Hash{Symbol => Object}] the options of a model with their defaults, as the engine has them. nil: not set. The guide explains them.
    def default_options = Core.default_options.transform_keys(&:to_sym)

    # Fits a BART model.
    #
    # @param x the predictors, see {BartMachine}
    # @param y [Array] the response: numbers for a regression; Strings, Symbols or true and false, with two values, for a classification
    # @param classification [Boolean, nil] whether numbers in y are classes. By default the type of y decides.
    # @param positive_class the class whose probability is predicted. By default the second of the two in sorted order.
    # @param num_threads [Integer, nil] by default as many as there are processors
    # @param progress [#call, nil] called now and then with the share of the work that is done. If it returns `false`, {Interrupted} is raised.
    # @param verbose [Boolean] print what R's bartMachine(verbose = TRUE) prints before the sampler starts, to $stdout
    # @param print_tree_illustrations [Boolean] also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by
    #   side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
    #   there are as many files as samples: use it with few trees and samples. Not for more than two classes, as in R.
    # @param wait [Boolean] false returns a {BartMachineBuild} at once, while the model is built in the background: its bart_machine_progress tells how far it is,
    #   bart_machine_stop ends it early and bart_machine_wait returns the model. Without progress.
    # @param options see {default_options}. With `seed` and `num_chains` the model is the same on every machine and for any number of threads.
    # @return [Model, MulticlassModel, ExtendedModel, BartMachineBuild] a {MulticlassModel} if y has more than two classes (as {bart_machine_multiclass}, whose options it then takes);
    #   an {ExtendedModel} of log(y) with `response_transform: "log"`, of a quantile of y with `quantile`, and one with `nonparametric_errors: true`
    def bart_machine(x, y, classification: nil, positive_class: nil, num_threads: nil, progress: nil, verbose: false, print_tree_illustrations: false,
                     wait: true, **options)
      refuse_in_background(wait, progress)
      if multiclass?(y, classification, positive_class)
        refuse_illustrations if print_tree_illustrations
        return bart_machine_multiclass(x, y, num_threads: num_threads, progress: progress, verbose: verbose, wait: wait, **options)
      end

      if of_log?(options) || !options[:quantile].nil? || options[:nonparametric_errors]
        return bart_machine_extended(x, y, classification: classification, positive_class: positive_class, num_threads: num_threads, progress: progress,
                                           verbose: verbose, print_tree_illustrations: print_tree_illustrations, wait: wait, **without_multiclass(options))
      end

      arguments, classes = problem(x, y, classification, positive_class, without_multiclass(options))
      say(fit_messages_of(arguments[0], arguments[2], arguments[3], classes, y)) if verbose
      complete = lambda do |core|
        illustrate(core, verbose) if print_tree_illustrations
        Model.new(core, classes)
      end
      return BartMachineBuild.new(Core::Build.fit(*arguments, threads(num_threads)), &complete) unless wait

      complete.call(Core::Model.fit(*arguments, threads(num_threads), progress))
    end

    # R's bartMachineArr(bartMachine(x, y, ...), R = num_models): the model that {bart_machine} gives and num_models - 1 more of the same data and options with
    # other trees (the engine's replicates, whose seeds follow from seed:), bit for bit. {predict_bart_machine_arr} averages their predictions as R's
    # predict() of a bartMachineArr. progress is called for the first model, then for the others.
    # @return [Array<Model>]
    def bart_machine_arr(x, y, num_models = 10, classification: nil, positive_class: nil, num_threads: nil, progress: nil,
                  verbose: false, **options)
      raise ArgumentError, "num_models must be at least 1" if num_models < 1
      raise ArgumentError, "an array of models is for regressions and classifications of two classes" if multiclass?(y, classification, positive_class)
      raise ArgumentError, "response_transform is not for an array of models: give the logarithm of y" if of_log?(options)
      raise ArgumentError, "bart_machine_arr does not support quantile models" unless options[:quantile].nil?
      raise ArgumentError, "nonparametric_errors is not for an array of models" if options[:nonparametric_errors]

      arguments, classes = problem(x, y, classification, positive_class, options.except(*MULTICLASS_OPTIONS))
      first = bart_machine(x, y, classification: classification, positive_class: positive_class, num_threads: num_threads, progress: progress,
                                 verbose: verbose, **options)
      return [first] if num_models == 1

      [first] + Core::Model.replicates(*arguments, num_models - 1, threads(num_threads), progress).map { |core| Model.new(core, classes) }
    end

    # A model from a file that {Model#bart_machine_save} (or that of a model of another kind), this engine in another language or R's bart_machine_save()
    # wrote, of any kind: a {Model} for a regression or classification, else the class of its kind ({CausalModel},
    # {SurvivalModel}, {RecurrentModel}, {HurdleModel}, {CountModel}, {MulticlassModel}, {ExtendedModel}, {BcfModel}).
    # @param classes [Array, nil] the two labels of a classification whose file has none (of bartMachine 2.2, or saved with version 1 or 2), the one whose
    #   probability is predicted last. For a file with labels they are not needed, and must be the same in the same order, else it is an error; the model then
    #   has them with their types, such as numbers.
    # @return [Model, WrapperModel]
    def bart_machine_load(path, classes: nil) = from_bytes(File.binread(path), classes: classes)

    # @param bytes [String] from {Model#to_bytes}, or of a model of any kind, as {bart_machine_load}
    # @param classes as in {bart_machine_load}
    # @return [Model, WrapperModel]
    def from_bytes(bytes, classes: nil)
      own = { 20..23 => MulticlassModel, 30..33 => ExtendedModel, 34..34 => BcfModel, 35..38 => ExtendedModel }.find { |kinds, _| kinds.cover?(Core.kind_of(bytes)) }
      if own
        raise ArgumentError, "the file of such a model holds the labels of its classes, if it has any" unless classes.nil?

        return own.last.from_bytes(bytes)
      end
      if wrapper_kind?(bytes)
        raise ArgumentError, "only a classification has classes" unless classes.nil?

        return wrapper_from_bytes(bytes)
      end
      Model.new(Core::Model.deserialize(bytes), classes)
    end

    # Tests whether columns of the data matter for the response, given the others: their rows are permuted together. Without columns the response is
    # permuted, which tests all of them. With three or more classes in y the fits are the in-sample multiclass Brier scores, and the options may also be those
    # of {bart_machine_multiclass}; there is no stop_alpha then, as in R.
    #
    # An ordinal response is one given with its `levels` among the options, from the lowest to the highest; `ordinal_link`, `linear_covariates` and `random_intercepts` of
    # {bart_machine_ordinal} can then be given too. The fits are then the in-sample ranked probability scores,
    # small for a good fit, and the covariates can also be linear ones and the column of the random intercepts.
    # This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value
    # does not say how much it matters: for that, compare the error out of sample (`k_fold_cv`) with and without the
    # column.
    #
    # @param covariates [Array, String, Symbol, Integer, nil] the columns to test: names or numbers from 0
    # @param stop_alpha [Float, nil] R's stop_alpha: stop early once so many permutations fit at least as well that the p-value cannot fall below it
    #   (the sequential p-value of Besag and Clifford 1991); permuted_fits is shorter then. nil: all permutations.
    # @return [PermutationTest]
    def cov_importance_test(x, y, covariates = nil, num_permutations: 100, stop_alpha: nil, classification: nil, positive_class: nil, num_threads: nil,
                         progress: nil, **options)
      which = Array(covariates)
      raise ArgumentError, "covariates is empty: leave it out to test all columns" if covariates && which.empty?

      ordinal = ordinal_problem(x, y, options, classification, positive_class)
      if ordinal
        stop_after = stop_alpha.nil? ? 0 : Core.permutation_stop_after(Float(stop_alpha), Integer(num_permutations))
        return ordinal_permutation_test(ordinal, which, num_permutations, stop_after, num_threads, progress)
      end
      options = without_ordinal(options)
      if multiclass?(y, classification, positive_class)
        raise ArgumentError, "stop_alpha is not for three or more classes: every permutation is done" unless stop_alpha.nil?

        return multiclass_permutation_test(x, y, which, Integer(num_permutations), num_threads, progress, options)
      end
      arguments, = problem(x, y, classification, positive_class, without_multiclass(options))
      numbers = which.map { |c| Data.index(c, arguments[0].map(&:first)) }
      stop_after = stop_alpha.nil? ? 0 : Core.permutation_stop_after(Float(stop_alpha), Integer(num_permutations))
      fit, p_value, *permuted = Core.permutation_test(*arguments, numbers.pack("l*"), num_permutations, threads(num_threads), progress, stop_after)
                                    .unpack("d*")
      PermutationTest.new(fit, permuted, p_value, arguments[2], y.to_a.size, numbers.map { |j| arguments[0][j][0] })
    end

    # The residuals of the least-squares regression of y on the model matrix of x ({dummify_data}), as R's linearity_test() takes them: NaN for
    # rows with missing values, which the regression leaves out.
    # @return [Array<Float>]
    def ols_residuals(x, y)
      table = Data.training(x)
      response = numbers(y, "y")
      raise ArgumentError, "the data have #{Data.size(table)} rows and y #{response.size} values" if Data.size(table) != response.size

      Core.ols_residuals(table, response.pack("d*")).unpack("d*")
    end

    # R's linearity_test(X = x, y = y): whether y depends on x beyond a linear model. BART is fitted to the residuals of the least-squares
    # regression ({ols_residuals}), and its pseudo R^2 is compared with those of models of num_permutations null draws of them, as in the omnibus
    # {cov_importance_test}. A regression only; neither x nor y may have missing values.
    #
    # The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage),
    # and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random
    # sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not
    # (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire
    # 2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the
    # leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5%
    # in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
    # @param stop_alpha [Float, nil] as in {cov_importance_test}: stop early once so many null draws fit at least as well that the p-value cannot fall
    #   below it; permuted_fits is shorter then. nil: all draws.
    # @return [PermutationTest]
    def linearity_test(x, y, num_permutations: 100, stop_alpha: nil, num_threads: nil, progress: nil, **options)
      (table, response, _, given), = problem(x, y, false, nil, options)
      stop_after = stop_alpha.nil? ? 0 : Core.permutation_stop_after(Float(stop_alpha), Integer(num_permutations))
      fit, p_value, *permuted = Core.linearity_test(table, response, given, num_permutations, threads(num_threads), progress, stop_after).unpack("d*")
      PermutationTest.new(fit, permuted, p_value, false, y.to_a.size, [])
    end

    # R's dummify_data(): the matrix the trees of a model of x with these options split on (an indicator per level of a factor and, with
    # use_missing_data and missing_indicators, the indicators of missing values), NaN where a value is missing, and the names of its columns
    # (the model's features).
    # @return [Array(Array<Array<Float>>, Array<String>)] the matrix (a row per row of x) and the names of its columns
    def dummify_data(x, classification: false, **options)
      table = Data.training(x)
      rows = Data.size(table)
      features, values = Core.model_matrix(table, rows, classification ? true : false, Data.options(options, table.map(&:first)))
      [Data.matrix(values, rows), features]
    end

    # Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014).
    #
    # As in R, the models have one chain for a regression and one per thread for a classification, whatever num_chains says, at most 250
    # iterations of burn-in and at least 100 samples; so the result for a classification depends on num_threads, also with a seed.
    # The models always have uniform split probabilities, so sparse in options is ignored: the sparse prior piles the splits of every model, null ones
    # included, onto a few features, which raises the cutoffs until hardly anything is selected.
    #
    # How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
    # (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
    # with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful
    # feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
    # classification 40-65%, where the local rule found 60-90%. The error rates kept to alpha in every setting. This is a property of the procedures,
    # not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false
    # selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
    #
    # An ordinal response is one given with its `levels` in `options`, from the lowest to the highest, where `ordinal_link`, `linear_covariates` and `random_intercepts` of
    # {bart_machine_ordinal} can then be too. The selection is among the features of the trees (linear covariates and random intercepts are in every model), and as in R the
    # models have one chain per thread then, so the result depends on num_threads.
    # Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of
    # the splits, push the others below their own proportions under permuted responses, however much they matter; and
    # every level of a factor is judged by itself. To ask whether a column matters, use `cov_importance_test`.
    #
    # @param num_replicates [Integer] models whose shares of the splits are averaged
    # @param num_trees [Integer] few trees make the features compete
    # @param alpha [Float] the level, which needs at least 1 / alpha - 1 permutations
    # @param verbose [Boolean] warn as R does (`warn`) when no feature can be selected with so few permutations at this alpha
    # @param options [Hash] the options of the models; num_trees and alpha belong to the selection here
    # @return [SelectedVariables]
    def var_selection_by_permute(x, y, num_replicates: 10, num_permutations: 100, num_trees: 20, alpha: 0.05, classification: nil, positive_class: nil, num_threads: nil,
                         progress: nil, verbose: false, options: {})
      ordinal = ordinal_problem(x, y, options, classification, positive_class)
      arguments, = problem(x, y, classification, positive_class, without_ordinal(options)) unless ordinal
      warn_permutations(num_permutations, alpha) if verbose
      return ordinal_selection(ordinal, num_replicates, num_permutations, num_trees, alpha, num_threads, progress) if ordinal

      features, inclusion, local, global_max, global_se, local_cutoff, global_max_cutoff, global_se_cutoff =
        Core.select_variables(*arguments, num_replicates, num_permutations, num_trees, alpha, threads(num_threads), progress)
      rules = [local, global_max, global_se].map { |rule| rule.unpack("l*").map { |j| features[j] } }
      SelectedVariables.new(features.zip(inclusion.unpack("d*")).to_h, *rules, features.zip(local_cutoff.unpack("d*")).to_h,
                            global_max_cutoff.unpack1("d"), features.zip(global_se_cutoff.unpack("d*")).to_h)
    end

    # How much of the splits each feature gets, in several models of the data (R: investigate_var_importance).
    #
    # An ordinal response is one given with its `levels` among the options, from the lowest to the highest; `ordinal_link`, `linear_covariates` and `random_intercepts` of
    # {bart_machine_ordinal} can then be given too. Linear covariates and random intercepts are no features.
    # The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion per
    # level (add them up for the column), and strong features take splits from the others. To ask whether a column
    # matters, use `cov_importance_test`.
    #
    # @param num_trees [Integer] few trees make the features compete for the splits
    # @param type [String, Symbol] "splits", or "trees" to count the trees that use a feature and not its splits
    # @return [VarImportance]
    def investigate_var_importance(x, y, num_replicates: 5, num_trees: 20, type: "splits", classification: nil, positive_class: nil, num_threads: nil, progress: nil,
                       **options)
      raise ArgumentError, "num_replicates must be at least 2" if num_replicates < 2

      ordinal = ordinal_problem(x, y, options.merge(num_trees: num_trees), classification, positive_class)
      if ordinal
        features, results = ordinal_function(ordinal, "replicate_inclusion", { "num_replicates" => num_replicates, "count_trees" => count_trees?(type) ? 1 : 0 },
                                             num_threads, progress)
        return VarImportance.new(features, results["shares"])
      end
      arguments, = problem(x, y, classification, positive_class, without_ordinal(options).merge(num_trees: num_trees))
      features, shares = Core.replicate_inclusion(*arguments, num_replicates, count_trees?(type), threads(num_threads), progress)
      VarImportance.new(features, Data.matrix(shares, num_replicates))
    end

    # How often pairs of features are split on in the same tree, one below the other, in several models of the data (R: interaction_investigator).
    # Ordinal responses are as in {investigate_var_importance}.
    #
    # @return [Interactions]
    def interaction_investigator(x, y, num_replicates: 5, num_trees: 20, classification: nil, positive_class: nil, num_threads: nil, progress: nil, **options)
      raise ArgumentError, "num_replicates must be at least 2" if num_replicates < 2

      ordinal = ordinal_problem(x, y, options.merge(num_trees: num_trees), classification, positive_class)
      if ordinal
        features, results = ordinal_function(ordinal, "replicate_interactions", { "num_replicates" => num_replicates }, num_threads, progress)
        mean, sd = %w[mean sd].map { |name| results[name].each_slice(features.size).to_a.transpose }
        return Interactions.new(features, mean, sd, num_replicates)
      end
      arguments, = problem(x, y, classification, positive_class, without_ordinal(options).merge(num_trees: num_trees))
      features, mean, sd = Core.replicate_interactions(*arguments, num_replicates, threads(num_threads), progress)
      Interactions.new(features, Data.matrix(mean, features.size), Data.matrix(sd, features.size), num_replicates)
    end

    # The error of regressions with several numbers of trees (num_trees), on rows that are held out at random or, with in_sample, on the training data.
    #
    # @return [RmseByNumTrees]
    def rmse_by_num_trees(x, y, num_trees = [5, 10, 20, 30, 40, 50, 100, 150, 200], num_replicates: 4, in_sample: false, holdout_share: 0.3, num_threads: nil,
                          progress: nil, **options)
      arguments, = problem(x, y, false, nil, options)
      rmses = Core.rmse_by_num_trees(arguments[0], arguments[1], arguments[3], num_trees.pack("l*"), num_replicates, in_sample, holdout_share,
                                     threads(num_threads), progress)
      RmseByNumTrees.new(num_trees, Data.matrix(rmses, num_replicates), in_sample)
    end

    # @private
    def threads(number) = number || Etc.nprocessors

    # How the posterior draws of a row become its prediction (R's summarize_posterior_via), as the engine numbers it
    # @private
    def summary_code(name)
      code = %w[mean median mode].index(name.to_s)
      code.nil? ? raise(ArgumentError, "summarize_posterior_via must be mean, median or mode; it is #{name}") : code
    end

    # R's warning about means of a model of log(y) that a few extreme draws rule, if the results have any
    # @private
    def warn_unreliable_means(results, rows)
      text = Core.unreliable_means_warning((results["unreliable_means"] || [0]).max.to_i, rows)
      warn(text) unless text.empty?
    end

    # @private whether R's argument type asks for the trees that use a feature, and not for its splits
    def count_trees?(type)
      raise ArgumentError, 'type must be "splits" or "trees"' unless %w[splits trees].include?(type.to_s)

      type.to_s == "trees"
    end

    private

    # print_tree_illustrations: true: the trees of a model that was just built, to files in the working directory
    def illustrate(core, verbose)
      say(core.tree_illustrations_message) if verbose
      core.print_tree_illustrations
    end

    def refuse_illustrations = raise(ArgumentError, "print_tree_illustrations is not available for models of three or more classes")

    # Prints a text of the engine, of whole lines
    def say(text) = $stdout.print(text.end_with?("\n") ? text : "#{text}\n")

    def of_log?(options) = options[:response_transform].to_s == "log"

    def fit_messages_of(table, classification, options, classes, y)
      target = classes ? Model.label(classes.last).encode("UTF-8") : "1"
      Core.fit_messages(table, Data.size(table), classification, options, target, options["response_transform"] != "log" && y.to_a.all?(Integer))
    end

    def warn_permutations(num_permutations, alpha)
      text = Core.permutations_warning(Integer(num_permutations), Float(alpha))
      warn(text) unless text.empty?
    end

    # {cov_importance_test} for three or more classes
    def multiclass_permutation_test(x, y, which, num_permutations, num_threads, progress, options)
      table, codes, labels, given, multiclass = multiclass_problem(x, y, options.slice(*MULTICLASS_OPTIONS), options.except(*MULTICLASS_OPTIONS))
      names = table.map(&:first)
      numbers = which.map { |c| Data.index(c, names) }
      fit, p_value, *permuted = Core.multiclass_permutation_test(table, codes, class_texts(labels), given, multiclass, numbers.pack("l*"), num_permutations,
                                                                 threads(num_threads), progress).unpack("d*")
      PermutationTest.new(fit, permuted, p_value, true, y.to_a.size, names.values_at(*numbers), true)
    end

    # The options of a model that is not multiclass
    def without_multiclass(options)
      given = MULTICLASS_OPTIONS.select { |name| !options[name].nil? }
      raise ArgumentError, "#{given.first} is an option of models of three or more classes, and y has fewer" unless given.empty?

      options.except(*MULTICLASS_OPTIONS)
    end

    def numbers(x, name)
      x.to_a.map { |v| v.nil? ? Float::NAN : Float(v) }
    rescue ArgumentError, TypeError
      raise ArgumentError, "#{name} must be numbers"
    end

    def problem(x, y, classification, positive_class, options)
      table = Data.training(x)
      response, classes = Data.response(y, classification, positive_class)
      rows = Data.size(table)
      raise ArgumentError, "the data have #{rows} rows and the response #{response.bytesize / 8} values" if rows != response.bytesize / 8

      [[table, response, !classes.nil?, Data.options(options, table.map(&:first))], classes]
    end
  end
  private_constant :Core
end
