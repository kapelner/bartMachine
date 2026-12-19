module BartMachine
  # Of the draws of sigma^2 or, for classification, of the number of leaves. NaN where they cannot be computed.
  #
  # `rhat` (split R-hat) is close to 1, below 1.01 or at least 1.05, if the chains agree. `ess_bulk` and `ess_tail` are the numbers of independent draws that
  # they are worth, for means and for the ends of intervals.
  Convergence = Struct.new(:rhat, :ess_bulk, :ess_tail)

  # A fitted model, made by {BartMachine.fit}, {BartMachine.load} or {BartMachine.from_bytes}.
  #
  # It does not change and several threads can use it at once. New data (`x` in the methods) have the columns of the training data by name, in any order, or, as rows
  # of numbers, in the same order. `num_threads` is the number of processors by default. Models can be given to Marshal.
  class Model
    # @private
    def initialize(core, classes = nil)
      unless classes.nil?
        raise ArgumentError, "a regression has no classes" unless core.classification?

        classes = classes.to_a
        raise ArgumentError, "classes must be two different labels" if classes.size != 2 || classes.uniq.size != 2
      end
      @core = core
      @classes = classes&.dup&.freeze
    end

    # @return [Array, nil] the labels of the two classes; {#predict} gives the probability of the last. nil for a regression, and for a model that
    #   was loaded without them.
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
    def sigsqs = @core.sigsqs.unpack("d*")

    # @return [Array<Array<Integer>>] the number of splits on each feature, a row per draw
    def split_counts = Data.matrix(@core.split_counts, num_samples, "l*")

    # @return [Hash{String => Float}] the share of all splits that are on each feature, a measure of its importance
    def inclusion_proportions
      counts = @core.split_counts.unpack("l*").each_slice(num_samples).map(&:sum)
      total = counts.sum.to_f
      features.zip(counts.map { |c| c / total }).to_h
    end

    # @return [Array<Array<Integer>>] how many trees split on one feature below a split on the other: the upper triangle of a matrix
    def interaction_counts = Data.matrix(@core.interaction_counts, features.size, "l*")

    # @return [Convergence] whether the chains agree and how many independent draws they are worth
    def convergence = Convergence.new(*@core.convergence.unpack("d*"))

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

    # @return [Array<Float>] the posterior mean at each row: of the response or, for classification, of the probability of the last of {#classes}
    def predict(x, num_threads: nil) = @core.predict(*table(x), BartMachine.threads(num_threads)).unpack("d*")

    # @return [Array] the label of each row: the last of {#classes} where its probability is above prob_rule (R's prob_rule_class)
    def predict_class(x, prob_rule: 0.5, num_threads: nil)
      raise ArgumentError, "the model is a regression" unless classification?
      raise ArgumentError, "the model was loaded without the labels of its classes: give them to load or from_bytes" if classes.nil?

      predict(x, num_threads: num_threads).map { |p| classes[p > prob_rule ? 1 : 0] }
    end

    # @return [Array<Array<Float>>] every posterior draw of f, or of the probability: a row of `num_samples` draws per row of x
    def posterior(x, num_threads: nil)
      data, rows = table(x)
      Data.matrix(@core.posterior(data, rows, BartMachine.threads(num_threads)), rows)
    end

    # @return [Array<Array(Float, Float)>] the ends of a central interval for f, or for the probability, per row
    def credible_intervals(x, conf_level: 0.95, num_threads: nil)
      data, rows = table(x)
      Data.matrix(@core.credible_intervals(data, rows, conf_level, BartMachine.threads(num_threads)), rows)
    end

    # @param num_draws_per_row [Integer] 0 for the exact quantiles of the posterior predictive distribution, else those of so many simulated responses
    # @return [Array<Array(Float, Float)>] the ends of a central interval for a new response per row (regression)
    def prediction_intervals(x, conf_level: 0.95, num_draws_per_row: 0, num_threads: nil)
      data, rows = table(x)
      Data.matrix(@core.prediction_intervals(data, rows, conf_level, num_draws_per_row, BartMachine.threads(num_threads)), rows)
    end

    # The average prediction over the rows of x if a feature had each of the values in all of them. For classification on the probit scale.
    # @param feature [String, Symbol, Integer] a name or number (from 0) of {#features}
    # @param values [Array<Numeric>]
    # @return [Array<Array<Float>>] a row of `num_samples` draws per value
    def partial_dependence(x, feature, values, num_threads: nil)
      data, rows = table(x)
      number = Data.index(feature, features, "feature")
      values = values.map { |v| Float(v) }
      Data.matrix(@core.partial_dependence(data, rows, number, values.pack("d*"), BartMachine.threads(num_threads)), values.size)
    end

    # @param version [Integer] of the format: 2 (the default) has compact trees; 1 is the layout of bartMachine 2.2, for programs that read only that.
    #   Every version of this gem reads both.
    # @return [String] the model in the engine's format, which its versions for all languages read. It has neither the training data nor the labels of
    #   the classes.
    def to_bytes(version: 2) = @core.serialize(Integer(version))

    # Writes {#to_bytes} (of that version) to a file. Note the labels of the classes, which the file does not hold, and give them to {BartMachine.load};
    # Marshal keeps them.
    # @return [void]
    def save(path, version: 2)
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
    # after, the split R-hat, and the in-sample errors with the tests of the residuals or, for classification, the confusion matrix. A loaded model
    # has no in-sample information, as in R.
    # @param labels [Array, nil] for classification, the names of the class whose probability is predicted and of the other (R's levels coded 1 and
    #   0); by default {#classes} (last, then first), or "1" and "0" if the model was loaded without them
    # @param prob_rule [Float] the class is predicted where its probability is above this, for the confusion matrix (R's prob_rule_class)
    # @return [String]
    def summary(labels: nil, prob_rule: 0.5)
      names = if labels
                raise ArgumentError, "labels must be the names of the two classes" unless labels.to_a.size == 2

                labels.to_a.map { |v| Model.label(v) }
              elsif classification? && classes
                [Model.label(classes[1]), Model.label(classes[0])]
              else
                []
              end
      @core.summary(names, Float(prob_rule))
    end

    # The summary, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @private
    # a class as R prints its level: 1 and not 1.0
    def self.label(value) = value.is_a?(Float) && value == value.floor && value.finite? ? value.to_i.to_s : value.to_s

    private

    def table(x)
      data = Data.new_data(x, @core.columns)
      [data, Data.size(data)]
    end
  end
end
