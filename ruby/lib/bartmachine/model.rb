module BartMachine
  # Of the draws of sigma^2 or, for classification, of the number of leaves. NaN where they cannot be computed.
  #
  # `rhat` (split R-hat) is close to 1, below 1.01 or at least 1.05, if the chains agree. `ess_bulk` and `ess_tail` are the numbers of independent draws that
  # they are worth, for means and for the ends of intervals.
  Convergence = Struct.new(:rhat, :ess_bulk, :ess_tail)

  # Of {Model#pd_plot} and {MulticlassModel#pd_plot}. `values`: of the feature; `averages`: the draws of the average prediction at each of them; `figure`: their
  # means with a credible interval, a {Figure} (nil with `plot: false`)
  # `latent`: of an ordinal model, the draws of the average latent mean at each value
  PartialDependence = Struct.new(:values, :averages, :figure, :latent) do
    # @return [String]
    def inspect = "#<BartMachine::PartialDependence at #{values.join(", ")}>"
  end

  # R's `bart_machine_convergence_diagnostics()`, made by {Model#bart_machine_convergence_diagnostics}: R-hat (rank-normalised split), bulk and tail ESS and
  # Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and f(x) at rows of the training data, with the flags. `puts`
  # prints R's text.
  #
  # {#results} has an entry per result under R's names: per quantity (sigma^2, k, number of leaves, then the rows) "quantity" (0 sigma^2, 1 k,
  # 2 number of leaves, 3 f(x), 5 tau^2 of random intercepts), "row" (the row number from 0; NaN but for f(x)), "rhat", "ess_bulk", "ess_tail", "flag",
  # "geweke_z_max", "geweke_flag", "geweke_z" (a row per quantity, a value per chain); and "max_rhat", "converged", "num_chains",
  # "draws_per_chain", "thin", "draws_per_chain_f", "chains_f" (the chains used for f(x), from 0), "rows" (from 0), "rhat_threshold",
  # "geweke_frac", "geweke_z_threshold", "dispersed_starts", "classification". NaN is R's NA. The printed text numbers the rows from 1, as
  # R's does.
  #
  # Of a {MulticlassModel} the quantities are the number of leaves of every forest (2) and the probability of every class at the rows (4, all rows of
  # the first class first), and "class" has the number of the class of each, from 0, in {MulticlassModel#classes} (for the leaves, that of the forest).
  #
  # Of an {ExtendedModel} f(x) is that of the whole model, with the linear part and the random intercepts, not of its trees alone: the latent mean of an
  # ordinal model, and on the scale of log(y) for a model of log(y), for which "log_response" is 1.
  class ConvergenceDiagnostics
    # The results that are indexes: from 1 in the engine (as R's), from 0 here
    INDEXES = %w[row rows chains_f].freeze
    private_constant :INDEXES

    # @private
    def initialize(entries, multiclass = nil)
      @entries = entries.freeze # as the engine gave them, for the text
      @multiclass = multiclass # the core of a multiclass model, which writes its text
      @results = WrapperModel.results(entries).to_h { |name, values| [name, INDEXES.include?(name) ? values.map { |v| v - 1 } : values] }.freeze
    end

    # @return [Hash{String => Array}] the results by name: a vector is an Array of Floats, a matrix an Array of rows
    attr_reader :results

    # @return [Array] the result of that name
    def [](name) = @results.fetch(name.to_s)

    # R's print() of the diagnostics, line for line (its row numbers are from 1, as R's).
    # @param max_rows_shown [Integer] rows of f(x) named among those flagged
    # @return [String]
    def text(max_rows_shown: 10) = (@multiclass || Core).convergence_text(@entries, Integer(max_rows_shown))

    # @return [String] {#text}, so that puts prints it as R's print()
    def to_s = text

    # @return [String]
    def inspect = "#<BartMachine::ConvergenceDiagnostics #{@results["quantity"]&.size} quantities, converged: #{@results["converged"]&.first == 1}>"
  end

  # The check of the sampler's convergence, of {Model}, {MulticlassModel} and {ExtendedModel}
  module Diagnosable
    # R's `bart_machine_convergence_diagnostics()`, with R's defaults; `puts` of the result prints R's text.
    # R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to
    # 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones.
    # Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or draws.
    # The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
    # the printed line says; look at that of f(x).
    # @param x the training data, needed to check f(x), or the probabilities of the classes, at its rows (a model does not
    #   keep them); without them that is not checked
    # @param num_rows [Integer, nil] so many evenly spaced rows of x to check (R's default 50, and 0 without x)
    # @param rows [Array<Integer>, nil] the row numbers to check instead, from 0 (as in the results; the printed text numbers them from 1, as R's)
    # @return [ConvergenceDiagnostics]
    def bart_machine_convergence_diagnostics(x = nil, num_rows: nil, rows: nil, rhat_threshold: 1.01, geweke_frac1: 0.1, geweke_frac2: 0.5, geweke_z_threshold: 1.96,
                                num_threads: nil)
      data, n = x.nil? ? [nil, 0] : table(x)
      chosen = rows.nil? ? [] : rows.to_a.map { |r| Integer(r) }
      if !x.nil? && chosen.any? { |r| !r.between?(0, n - 1) }
        raise ArgumentError, "the rows must be between 0 and #{n - 1}, the last row of the training data"
      end
      count = if rows.nil?
                num_rows.nil? ? (x.nil? ? 0 : 50) : Integer(num_rows)
              else
                chosen.size
              end
      raise ArgumentError, "checking f(x) needs the training data x (or num_rows: 0)" if (count.positive? || !chosen.empty?) && x.nil?

      # the engine numbers the rows from 1
      entries = @core.convergence_diagnostics(data, n, count, chosen.map { |r| r + 1 }.pack("l*"), Float(rhat_threshold), Float(geweke_frac1), Float(geweke_frac2),
                                              Float(geweke_z_threshold), BartMachine.threads(num_threads))
      ConvergenceDiagnostics.new(entries, is_a?(MulticlassModel) ? @core : nil)
    end
  end

  # A fitted model, made by {BartMachine.bart_machine}, {BartMachine.bart_machine_load} or {BartMachine.from_bytes}.
  #
  # It does not change and several threads can use it at once. New data (`x` in the methods) have the columns of the training data by name, in any order, or, as rows
  # of numbers, in the same order. `num_threads` is the number of processors by default. Models can be given to Marshal. With `verbose: true` the
  # predictions warn as R does (`warn`) of features of the new data that the training data did not have, which are ignored.
  class Model
    include Diagnosable
    include Checkable
    include ModelCheckable
    include Broom

    # @private
    def initialize(core, classes = nil)
      unless classes.nil?
        raise ArgumentError, "a regression has no classes" unless core.classification?

        classes = classes.to_a
        raise ArgumentError, "classes must be two different labels" if classes.size != 2 || classes.uniq.size != 2

        core.set_labels(classes.reverse.map { |v| Model.label(v).encode("UTF-8") }) # an error if the file has others
      end
      classes ||= core.labels.reverse unless core.labels.empty?
      @core = core
      @classes = classes&.dup&.freeze
    end

    # @return [Array, nil] the labels of the two classes; {#predict} gives the probability of the last. Of a loaded model they are the
    #   Strings that its file holds, unless it was loaded with classes. nil for a regression, and for a model from a file without labels.
    attr_reader :classes

    # @return [Boolean]
    def classification? = @core.classification?

    # @return [Integer]
    def num_trees = @core.num_trees

    # @return [Integer] the number of posterior draws
    def num_samples = @core.num_samples

    # @return [Hash{String => Array<String>, nil}] the columns of the training data: the levels of a factor, nil for numbers
    def columns = @core.columns.to_h

    # @return [Array<String>] what the trees split on: the numeric columns, an indicator `<column>_<level>` per level of each factor and, with
    #   `missing_indicators`, `M_<feature>` for those with missing values
    def features = @core.features

    # @return [Array<Float>] the draws of sigma^2, the variance of the errors (regression; empty for classification)
    def get_sigsqs = @core.sigsqs.unpack("d*")

    # @param type [String, Symbol] "splits", or "trees" to count the trees that split on a feature and not its splits
    # @return [Array<Array<Integer>>] the number of splits on each feature, a row per draw
    def get_var_counts_over_chain(type: "splits") = Data.matrix(@core.inclusion_counts(BartMachine.count_trees?(type)), num_samples, "l*")

    # @param type [String, Symbol] as in {#get_var_counts_over_chain}
    # @return [Hash{String => Float}] the share of all splits that are on each feature, a measure of its importance
    def get_var_props_over_chain(type: "splits") = features.zip(@core.inclusion_shares(BartMachine.count_trees?(type)).unpack("d*")).to_h

    # The posterior means of the split probabilities of the sparse prior (R's fit$split_probs). ArgumentError for a model with `sparse: false`, and for a
    # loaded one, whose file does not keep them.
    # @return [Hash{String => Float}] by feature
    def split_probabilities = features.zip(@core.split_probabilities.unpack("d*")).to_h

    # The draws of the concentration of the Dirichlet distribution of the split probabilities (R's fit$split_concentrations); errors as those of
    # {#split_probabilities}.
    # @return [Array<Array<Float>>] a row per iteration, the burn-in included (the first is the start), with a value per chain
    def split_concentrations = Data.matrix(@core.split_concentrations, num_iterations + 1)

    # @return [Array<Array<Integer>>] how many trees split on one feature below a split on the other: the upper triangle of a matrix
    def interaction_counts = Data.matrix(@core.interaction_counts, features.size, "l*")

    # @return [Convergence] whether the chains agree and how many independent draws they are worth
    def convergence = Convergence.new(*@core.convergence.unpack("d*"))

    # The leaf that every row of x reaches in every tree, by its position in the tree (the "node" of {#extract_raw_node_data}, from 0 at the root).
    # @return [Array<Array<Array<Integer>>>] [row][sample][tree]
    def leaves(x)
      data, rows = table(x)
      Data.shaped(@core.leaves(data, rows).unpack("l*"), [rows, num_samples, num_trees])
    end

    # R's `node_prediction_training_data_indices()`: whether a row of x_new (by default the training data) and a training row reach the same leaf
    # of a tree. x_train must be the data the model was fitted to, which a model does not keep.
    # @return [Array] [new row][sample][tree][training row] of true and false
    def node_prediction_training_data_indices(x_train, x_new = nil)
      training, n = table(x_train)
      other, m = x_new.nil? ? [nil, 0] : table(x_new)
      flags = @core.same_leaf(training, n, other, m).unpack("C*").map { |v| v == 1 }
      Data.shaped(flags, [x_new.nil? ? n : m, num_samples, num_trees, n])
    end

    # R's `get_projection_weights()`: the weight of every training row in the prediction at every row of x_new (by default the training data).
    # x_train must be the data the model was fitted to.
    # @param regression_kludge [Boolean] R's option of that name: scale the weights by the slope of the least-squares line of the predictions at x_new on
    #   the averages of y with these weights (regression only)
    # @param y [Array<Numeric>, nil] the response of the training data, which regression_kludge needs
    # @return [Array<Array<Float>>] a row per row of x_new with a weight per training row
    def get_projection_weights(x_train, x_new = nil, regression_kludge: false, y: nil, num_threads: nil)
      training, n = table(x_train)
      other, m = x_new.nil? ? [nil, 0] : table(x_new)
      if regression_kludge
        raise ArgumentError, "regression_kludge needs y, the response of the training data" if y.nil?

        response = WrapperModel.vector("y", y, n)
        return Data.matrix(@core.scaled_projection_weights(training, response, other, m, BartMachine.threads(num_threads)), x_new.nil? ? n : m)
      end
      Data.matrix(@core.projection_weights(training, n, other, m, BartMachine.threads(num_threads)), x_new.nil? ? n : m)
    end

    # R's `extract_raw_node_data()` of posterior sample `g` (from 0; R's g is from 1): a row per node, the trees in order and the nodes of a tree root first,
    # as columns "tree" (from 0), "node" (the position in the tree, from 0 at the root), "depth" (0 at the root), "is_leaf", "left" (the node of
    # the left daughter, NaN for a leaf; the right is the next), "split_feature" (from 0, in {#features}; NaN for a leaf), "split_value", "missing_right", "leaf_value", "num_records", "y_avg", "posterior_mean", "posterior_variance" (NaN where not defined). With
    # x_train, the data the model was fitted to, the numbers of records and the posterior moments of the leaves (the mean needs the option
    # keep_leaf_y_avg).
    # @return [Hash{String => Array<Float>}]
    def extract_raw_node_data(g = 0, x_train = nil)
      training, n = x_train.nil? ? [nil, 0] : table(x_train)
      @core.node_table(training, n, Integer(g)).to_h { |name, values| [name, values.unpack("d*")] }
    end

    # @return [Array<Array<Integer>>] the depth of the deepest leaf of every tree, a row per draw
    def tree_depths = Data.matrix(@core.tree_shapes[0], num_samples, "l*")

    # @return [Array<Array<Integer>>] the number of nodes of every tree, a row per draw
    def tree_num_nodes = Data.matrix(@core.tree_shapes[1], num_samples, "l*")

    # @return [Integer] the iterations of each chain, the burn-in included, if the model has the record of its sampler; 0 for a model that was loaded
    def num_iterations = @core.num_iterations

    # @return [Integer]
    def num_chains = @core.num_chains

    # @return [Integer]
    def num_burn_in = @core.num_burn_in

    # @return [Integer]
    def thin = @core.thin

    # @return [Array<Array<Float>>] sigma^2 after every iteration, the burn-in included: a row per iteration (the first is the start) with a value per
    #   chain. Empty for a classification and for a model that was loaded.
    def sigsq_record = Data.matrix(@core.sigsq_record, num_iterations + 1)

    # @return [Array<Array<Float>>] the share of the trees whose proposal was accepted, by iteration and chain, as {#sigsq_record}
    def acceptance_record = Data.matrix(@core.acceptance_record, num_iterations + 1)

    # @private
    attr_reader :core

    # @param verbose [Boolean] warn as R does (`warn`) of features of x that the training data did not have, which are ignored
    # @param summarize_posterior_via [String, Symbol] of a regression: "mean", "median" or "mode", the peak of a kernel density, of the posterior draws of a row, as in R
    # @return [Array<Float>] the posterior mean at each row: of the response or, for classification, of the probability of the last of {#classes}
    def predict(x, summarize_posterior_via: "mean", num_threads: nil, verbose: false)
      via = BartMachine.summary_code(summarize_posterior_via)
      @core.predict(*table(x, verbose), BartMachine.threads(num_threads), via).unpack("d*")
    end

    # @return [Array] the label of each row: the last of {#classes} where its probability is above prob_rule_class
    def predict_class(x, prob_rule_class: 0.5, num_threads: nil, verbose: false)
      raise ArgumentError, "the model is a regression" unless classification?
      raise ArgumentError, "the file of the model has no labels of its classes: give them to bart_machine_load or from_bytes" if classes.nil?

      predict(x, num_threads: num_threads, verbose: verbose).map { |p| classes[p > prob_rule_class ? 1 : 0] }
    end

    # @return [Array<Array<Float>>] every posterior draw of f, or of the probability: a row of `num_samples` draws per row of x
    def bart_machine_get_posterior(x, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      Data.matrix(@core.posterior(data, rows, BartMachine.threads(num_threads)), rows)
    end

    # @return [Array<Array(Float, Float)>] the ends of a central interval for f, or for the probability, per row
    def calc_credible_intervals(x, conf_level: 0.95, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      Data.matrix(@core.credible_intervals(data, rows, conf_level, BartMachine.threads(num_threads)), rows)
    end

    # @param num_draws_per_row [Integer] 0 for the exact quantiles of the posterior predictive distribution, else those of so many simulated responses
    # @return [Array<Array(Float, Float)>] the ends of a central interval for a new response per row (regression)
    def calc_prediction_intervals(x, conf_level: 0.95, num_draws_per_row: 0, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      Data.matrix(@core.prediction_intervals(data, rows, conf_level, num_draws_per_row, BartMachine.threads(num_threads)), rows)
    end

    # R's `pd_plot()`: the average prediction over the rows of x if a feature had each of the values in all of them, with a credible interval. For classification
    # on the probit scale. R takes the quantiles {Plots::PD_QUANTILES} of the feature.
    # @param j [String, Symbol, Integer] a name or number (from 0) of {#features}
    # @param values [Array<Numeric>]
    # @param plot [Boolean] whether the result has the plot, as `figure`
    # @return [PartialDependence] whose averages are a row of `num_samples` draws per value
    def pd_plot(x, j, values, conf_level: 0.95, plot: true, num_threads: nil)
      data, rows = table(x)
      number = Data.index(j, features, "feature")
      values = values.map { |v| Float(v) }
      packed = @core.partial_dependence(data, rows, number, values.pack("d*"), BartMachine.threads(num_threads))
      if plot
        figure = Figure.new([Core.figure_partial_dependence(values.pack("d*"), packed, num_samples, Float(conf_level), features[number].encode("UTF-8"),
                                                            classification?)])
      end
      PartialDependence.new(values, Data.matrix(packed, values.size), figure)
    end

    # R's `bart_predict_for_test_data()`: the predictions at the rows of new_data, and their errors for the responses new_y.
    # @param new_y [Array] numbers for a regression, else labels among {#classes}
    # @param prob_rule_class [Float] as for {#predict_class}
    # @param summarize_posterior_via [String, Symbol] as for {#predict}; the errors are those of these predictions
    # @return [Hash{String => Object}] regression: "y_hat", "e" (the errors new_y - y_hat) and what {BartMachine.regression_errors} gives; classification:
    #   "y_hat" (the predicted labels), "p_hat" (the probabilities of the last of {#classes}) and what {BartMachine.classification_errors} gives, with that class first
    def bart_predict_for_test_data(new_data, new_y, prob_rule_class: 0.5, summarize_posterior_via: "mean", num_threads: nil, verbose: false)
      new_y = new_y.to_a
      unless classification?
        y_hat = predict(new_data, summarize_posterior_via: summarize_posterior_via, num_threads: num_threads, verbose: verbose)
        errors = BartMachine.regression_errors(new_y, y_hat)
        return { "y_hat" => y_hat, "e" => new_y.zip(y_hat).map { |v, fitted| v - fitted }, **errors }
      end
      raise ArgumentError, "the file of the model has no labels of its classes: give them to bart_machine_load or from_bytes" if classes.nil?

      unknown = new_y.uniq - classes
      raise ArgumentError, "new_y has levels the model was not trained on: #{unknown.join(", ")}" unless unknown.empty?

      p_hat = predict(new_data, summarize_posterior_via: summarize_posterior_via, num_threads: num_threads, verbose: verbose)
      errors = BartMachine.classification_errors(new_y.map { |v| v == classes[1] }, p_hat, prob_rule_class: prob_rule_class)
      { "y_hat" => p_hat.map { |p| classes[p > prob_rule_class ? 1 : 0] }, "p_hat" => p_hat, **errors }
    end

    # @param version [Integer, nil] of the format. By default that which holds all of the model: 3 for a classification with labels, else 2. 2 has compact trees, and
    #   1 is the layout of bartMachine 2.2, for programs that read only that; neither holds labels. Every version of this gem reads all of them.
    # @return [String] the model in the engine's format, which its versions for all languages read. It has the labels of the classes, as text, but not the
    #   training data.
    def to_bytes(version: nil) = @core.serialize(Integer(version || 0))

    # Writes {#to_bytes} (of that version) to a file, which {BartMachine.bart_machine_load} reads. Labels that are not Strings come back as Strings, 1 as "1"; Marshal
    # keeps them as they are.
    # @return [void]
    def bart_machine_save(path, version: nil)
      File.binwrite(path, to_bytes(version: version))
      nil
    end

    # @private
    def marshal_dump = [to_bytes, classes]

    # @private
    def marshal_load(state) = initialize(Core::Model.deserialize(state[0]), state[1])

    # @return [String]
    def inspect
      "#<BartMachine::Model #{classification? ? "classification" : "regression"}, #{num_trees} trees, #{num_samples} draws, #{features.size} features>"
    end

    # R's summary() (and print()) of the model, line for line: the settings, the size of the training data, the time it took, sigma^2 before and
    # after, the largest split R-hat of f(x) at 50 training rows, and the in-sample errors with the tests of the residuals or, for classification, the confusion matrix. A loaded model
    # has no in-sample information, as in R.
    # @param labels [Array, nil] for classification, the names of the class whose probability is predicted and of the other (R's levels coded 1 and
    #   0); by default {#classes} (last, then first), or "1" and "0" if the model has none
    # @param prob_rule_class [Float] the class is predicted where its probability is above this, for the confusion matrix
    # @param new_data [Hash, nil] rows that the model was not fitted to (this is not checked), for the held-out errors as R's: the RMSE and the coverage of the 95%
    #   prediction intervals or, for classification, the share misclassified and the Brier score
    # @param new_y [Array, nil] their responses, as for {#bart_predict_for_test_data}
    # @return [String]
    def summary(labels: nil, prob_rule_class: 0.5, new_data: nil, new_y: nil, num_threads: nil)
      errors = held_out(new_data, new_y, prob_rule_class, num_threads)
      names = if labels
                raise ArgumentError, "labels must be the names of the two classes" unless labels.to_a.size == 2

                labels.to_a.map { |v| Model.label(v) }
              elsif classification? && classes
                [Model.label(classes[1]), Model.label(classes[0])]
              else
                []
              end
      Broom.with_held_out(@core.summary(names, Float(prob_rule_class)), errors)
    end

    # The numbers of {#summary}, unrounded, by R's names (the list that R's summary() returns): "version", "pred_type", "rhat_of" (what "rhat" is of: "f(x)",
    # the largest over 50 training rows; "rhat" is NaN for a loaded model), "n", "p" (the features), "num_trees", "num_burn_in", "num_samples", "num_chains", "num_cores", "thin", "time_to_build" (seconds),
    # "use_missing_data", "rhat", "sampling_error" (that of the mean prediction, as a share of the variance of the response;
    # NaN with one chain, a censored response or a loaded model) and, if it was sampled, "k" (mean and 95% interval); regression: "sig_sq_est", "sigsq_mean"
    # (of a heteroskedastic model NaN, and then "noise_sd_min", "noise_sd_median", "noise_sd_max":
    # the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), "L1_err", "L2_err", "rmse",
    # "PseudoRsq", "normality_p_val", "zero_mean_p_val"; classification: "confusion_matrix" (a row per actual class, the class whose probability is
    # predicted first, the shares of errors in the margins) and "misclassification_error". What a loaded model does not know is NaN or not there, as in R.
    # With new_data and new_y also "held_out_n" and "held_out_rmse", "held_out_coverage" or "held_out_misclassification_error", "held_out_brier_score".
    # The parameters are those of {#summary}.
    # @return [Hash{String => Object}]
    def summary_values(prob_rule_class: 0.5, new_data: nil, new_y: nil, num_threads: nil)
      errors = held_out(new_data, new_y, prob_rule_class, num_threads)
      Broom.summary_values(@core.summary_values(Float(prob_rule_class)) + (errors || []),
                           "pred_type" => classification? ? "classification" : "regression", "rhat_of" => "f(x)")
    end

    # The summary, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @private
    # a class as R prints its level: 1 and not 1.0
    def self.label(value) = value.is_a?(Float) && value == value.floor && value.finite? ? value.to_i.to_s : value.to_s

    private

    # the held-out errors of summary() as the core gives them, or nil without test data
    def held_out(new_data, new_y, prob_rule_class, num_threads)
      return unless Broom.both_given?(new_data, new_y)

      raise ArgumentError, "the file of the model has no labels of its classes: give them to bart_machine_load or from_bytes" if classification? && classes.nil?

      y = classification? ? Broom.codes(new_y, classes) : new_y.to_a.map { |v| Float(v) }
      @core.held_out_errors(*table(new_data), y.pack("d*"), Float(prob_rule_class), BartMachine.threads(num_threads))
    end

    def labels_by_code = classification? ? (classes || [0, 1]) : nil

    def table(x, verbose = false)
      data = Data.new_data(x, @core.columns)
      Data.warn_ignored(@core, x) if verbose
      [data, Data.size(data)]
    end
  end
end
