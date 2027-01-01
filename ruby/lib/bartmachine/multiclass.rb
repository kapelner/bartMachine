module BartMachine
  # Of {MulticlassModel#investigate_var_importance}. `features`; `forests`: the class of every forest, for the sequential method "<class> vs later"; `by_forest`: a row per
  # forest with the share of each feature among its splits; `mean`: a Hash of the average share of each feature over the forests
  MulticlassImportance = Struct.new(:features, :forests, :by_forest, :mean) do
    # The average shares, largest first (R: investigate_var_importance).
    # @return [Figure]
    def figure(num_var_plot: nil) = Figure.new([Core.figure_multiclass_var_importance(features, mean.values.pack("d*"), num_var_plot || features.size)])
  end

  # A model of three or more classes (engine 2.3.0; R's bartMachine() with a factor of more than two levels), made by {BartMachine.bart_machine_multiclass},
  # {BartMachine.bart_machine} (with more than two classes in y), {BartMachine.bart_machine_load} or {BartMachine.from_bytes}. The file holds the labels of the classes (as
  # Strings), so a loaded model has them. New data (`x`) are as for {Model}. Models do not change, and can be given to Marshal.
  class MulticlassModel
    include Diagnosable
    include ModelCheckable

    # The methods, by their codes
    METHODS = %w[sequential probit_independent probit logit].freeze

    # @private
    def initialize(core, labels = nil)
      @core = core
      @classes = (labels || core.class_labels).dup.freeze
    end

    class << self
      # A model from {#to_bytes} or a multiclass file of R's bart_machine_save(); a model of another kind is refused
      # @return [MulticlassModel]
      def from_bytes(bytes) = new(Core::Multiclass.deserialize(bytes))
    end

    # @return [Array] the labels of the classes, in the order of the columns of the probabilities: those of the fit (sorted), or the Strings the file holds
    attr_reader :classes

    # @return [String] "multiclass_sequential", "multiclass_probit_independent", "multiclass_probit" or "multiclass_logit"
    def kind = Core.kind_name(@core.kind)

    # @return [String] "sequential", "probit_independent", "probit" or "logit"
    def method_name = METHODS[@core.method]

    # @return [Integer]
    def num_classes = @core.num_classes

    # @return [Integer]
    def num_samples = @core.num_samples

    # @return [Integer] the trees of every forest
    def num_trees = @core.num_trees

    # @return [Hash{String => Array<String>, nil}]
    def columns = @core.columns.to_h

    # @return [Array<String>]
    def features = @core.features

    # @return [Array] the class of every forest, then the last class: for the sequential method the order of the binary models; for the probit the
    #   classes of the utilities, then the reference class
    def class_order = @core.class_order.unpack("l*").map { |c| classes[c] }

    # @return [Object, nil] the probit method: the class whose utility is 0; nil for the others
    def reference_class
      code = @core.reference_class
      code.negative? ? nil : classes[code]
    end

    # R's summary() (and print()) of the model, line for line: the method, the order of the classes or the reference class and the mean covariance of
    # the utilities, the size of the training data, the time it took and the in-sample confusion matrix. A loaded model has no in-sample information,
    # as in R.
    # @param new_data [Hash, nil] rows that the model was not fitted to, for the held-out share misclassified and multiclass Brier score, as R's
    # @param new_y [Array, nil] their classes
    # @return [String]
    def summary(new_data: nil, new_y: nil, num_threads: nil)
      errors = held_out(new_data, new_y, num_threads)
      Broom.with_held_out(@core.summary, errors)
    end

    # @return [Hash{String => Object}] the numbers of {#summary} by R's names (the list that R's summary() returns): "version", "pred_type",
    #   "multiclass_method", "classes", "n", "num_trees", "num_burn_in", "num_samples", "time_to_build" (seconds) and, of a model that was not loaded,
    #   "confusion_matrix" (actual by predicted, the shares of errors in the margins). NaN: a loaded model does not know it.
    #   The parameters are those of {#summary}.
    def summary_values(new_data: nil, new_y: nil, num_threads: nil)
      errors = held_out(new_data, new_y, num_threads)
      Broom.summary_values(@core.summary_values + (errors || []), "pred_type" => "multiclass", "multiclass_method" => method_name, "classes" => classes)
    end

    # The summary, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @return [Hash{String => Array}] what only fitting gives (empty after loading): p_hat_train (a row per row), the in-sample errors counts
    #   (actual by predicted), misclassified, brier, log_loss, num_leaves_<f> per forest and, for the probit, sigma22
    def fit_results = WrapperModel.results(@core.fit_results)

    # @return [Array<Float>] the probit method: the covariance of the utilities of every kept draw ((K - 1) x (K - 1) x num_samples, column-major);
    #   empty for the others
    def covariances = @core.covariances.unpack("d*")

    # @param verbose [Boolean] warn as R does (`warn`) of features of x that the training data did not have, which are ignored
    # @return [Array<Array<Float>>] the posterior mean probability of each class: a row per row of x, a column per class
    def predict(x, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      mean, = @core.probabilities(data, rows, BartMachine.threads(num_threads), false)
      Data.matrix(mean, rows)
    end

    # @return [Array] the most probable class of each row
    def predict_class(x, num_threads: nil, verbose: false)
      most_probable(predict(x, num_threads: num_threads, verbose: verbose))
    end

    # @return [Array<Array<Array<Float>>>] every draw of the probabilities: [row][draw][class]
    def bart_machine_get_posterior(x, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      _, draws = @core.probabilities(data, rows, BartMachine.threads(num_threads), true)
      MulticlassModel.cube(draws.unpack("d*"), rows, num_samples, num_classes)
    end

    # @return [Array<Array<Array<Float>>>] the ends of central intervals for each class probability: [row][end][class]
    def calc_credible_intervals(x, conf_level: 0.95, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      MulticlassModel.cube(@core.credible_intervals(data, rows, Float(conf_level), BartMachine.threads(num_threads)).unpack("d*"), rows, 2, num_classes)
    end

    # R's `pd_plot()`: the average probability of every class over the rows of x if a feature had each of the values in all of them. The figure has a panel per class.
    # @param j [String, Symbol, Integer] a name or number (from 0) of {#features}
    # @param values [Array<Numeric>]
    # @param plot [Boolean] whether the result has the plot, as `figure`
    # @return [PartialDependence] whose averages are [value][draw][class]
    def pd_plot(x, j, values, conf_level: 0.95, plot: true, num_threads: nil)
      data, rows = table(x)
      number = Data.index(j, features, "feature")
      values = values.map { |v| Float(v) }
      packed = @core.partial_dependence(data, rows, number, values.pack("d*"), BartMachine.threads(num_threads))
      if plot
        labels = classes.map { |c| c.to_s.encode("UTF-8") }
        figure = Figure.new([Core.figure_multiclass_partial_dependence(values.pack("d*"), packed, num_samples, labels, Float(conf_level),
                                                                       features[number].encode("UTF-8"))])
      end
      PartialDependence.new(values, MulticlassModel.cube(packed.unpack("d*"), values.size, num_samples, num_classes), figure)
    end

    # R's `bart_predict_for_test_data()`: the predictions at the rows of new_data, and their errors for the classes new_y.
    # @return [Hash{String => Array}] "y_hat" (the most probable classes), "p_hat" (as {#predict}) and what {#errors} gives
    def bart_predict_for_test_data(new_data, new_y, num_threads: nil, verbose: false)
      p_hat = predict(new_data, num_threads: num_threads, verbose: verbose)
      { "y_hat" => most_probable(p_hat), "p_hat" => p_hat, **errors(new_y, p_hat) }
    end

    # How much of the splits of every forest each feature gets, and the average over the forests (R: investigate_var_importance of a multiclass model). R fits
    # no other models here, unlike {BartMachine.investigate_var_importance}, so there is no standard deviation.
    # @param type [String, Symbol] "splits", or "trees" to count the trees that use a feature and not its splits
    # @return [MulticlassImportance]
    def investigate_var_importance(type: "splits")
      r = WrapperModel.results(@core.inclusion(BartMachine.count_trees?(type)))
      later = method_name == "sequential" ? " vs later" : ""
      forests = r["forest_class"].map { |k| @core.class_labels[k.to_i] + later }
      MulticlassImportance.new(features, forests, r["by_forest"], features.zip(r["mean"]).to_h)
    end

    # The errors of probabilities (a row per row, a column per class) for the classes y.
    # @return [Hash{String => Array}] counts (actual by predicted), misclassified, brier, log_loss
    def errors(y, probabilities)
      WrapperModel.results(Core.multiclass_errors(codes(y).pack("l*"), probabilities.transpose.flatten.pack("d*"), num_classes))
    end

    # @return [String] the model as a file of the engine's format (version 3), which R and every language's package read
    def to_bytes = @core.serialize

    # @return [void]
    def bart_machine_save(path)
      File.binwrite(path, to_bytes)
      nil
    end

    # @private
    def marshal_dump = [to_bytes, classes]

    # @private
    def marshal_load(state) = initialize(Core::Multiclass.deserialize(state[0]), state[1])

    # @return [String]
    def inspect = "#<BartMachine::MulticlassModel #{method_name}, #{num_classes} classes, #{num_trees} trees, #{num_samples} draws, #{features.size} features>"

    # @private column-major numbers as [i][j][k]
    def self.cube(values, a, b, c) = Array.new(a) { |i| Array.new(b) { |j| Array.new(c) { |k| values[i + (a * (j + (b * k)))] } } }

    private

    def most_probable(probabilities) = probabilities.map { |p| classes[p.each_with_index.max_by(&:first)[1]] }

    def codes(y)
      index = classes.each_with_index.to_h
      text = classes.each_with_index.to_h { |c, k| [c.to_s, k] }
      y.to_a.map { |v| index[v] || text[v.to_s] || raise(ArgumentError, "#{v.inspect} is not a class of the model") }
    end

    # as Model's
    def held_out(new_data, new_y, num_threads)
      return unless Broom.both_given?(new_data, new_y)

      @core.held_out_errors(*table(new_data), codes(new_y).pack("l*"), BartMachine.threads(num_threads))
    end

    def labels_by_code = classes

    def table(x, verbose = false)
      data = Data.new_data(x, @core.columns)
      Data.warn_ignored(@core, x) if verbose
      [data, Data.size(data)]
    end
  end

  # The options of multiclass models besides those of {BartMachine.default_options}
  MULTICLASS_OPTIONS = %i[multiclass_method class_order reference_class gamma_variance phi_df phi_scale num_mc].freeze

  class << self
    # A model of three or more classes (R: bartMachine() with a factor of more than two levels). {bart_machine} calls it when y has more than two classes.
    #
    # @param y [Array] the class of every row: Strings, Symbols or numbers, three or more different ones, sorted (texts by their bytes, numbers by value)
    # @param multiclass_method [String, Symbol, nil] "probit_independent" (the engine's default, as R's): a probit BART model per class, normalized; "sequential":
    #   binary models of one class against the rest, one after the other; "probit": the multinomial probit with correlated utilities; "logit": multinomial
    #   logistic regression (Murray 2021), without sample_k: true, num_warm_start and dispersed_starts
    # @param class_order [Array, nil] the sequential method: the classes in the order of the binary models (all, or all but the last)
    # @param reference_class the probit method: the class whose utility is 0 (by default the last)
    # @param gamma_variance [Float, nil] the probit method: the prior of the covariance of the utilities, with phi_df and phi_scale
    # @param num_mc [Integer, nil] the probit method: the normal vectors that simulate the probabilities of a prediction
    # @param verbose [Boolean] print what R's bartMachine(verbose = TRUE) prints when it starts to build the model
    # @param wait as in {bart_machine}: false returns a {BartMachineBuild} at once
    # @param options those of {bart_machine}, for every forest
    # @return [MulticlassModel, BartMachineBuild]
    def bart_machine_multiclass(x, y, multiclass_method: nil, class_order: nil, reference_class: nil, gamma_variance: nil, phi_df: nil, phi_scale: nil, num_mc: nil,
                       num_threads: nil, progress: nil, verbose: false, wait: true, **options)
      refuse_in_background(wait, progress)
      multiclass = { multiclass_method: multiclass_method, class_order: class_order, reference_class: reference_class, gamma_variance: gamma_variance, phi_df: phi_df,
                     phi_scale: phi_scale, num_mc: num_mc }
      table, codes, labels, given, multiclass = multiclass_problem(x, y, multiclass, options)
      say(Core.multiclass_fit_messages(labels.size, given, multiclass)) if verbose
      arguments = [table, codes, class_texts(labels), given, multiclass, threads(num_threads)]
      return BartMachineBuild.new(Core::Build.fit_multiclass(*arguments)) { |core| MulticlassModel.new(core, labels) } unless wait

      MulticlassModel.new(Core::Multiclass.fit(*arguments, progress), labels)
    end

    # @private whether y makes a model of three or more classes
    def multiclass?(y, classification, positive_class)
      return false if classification == false || !positive_class.nil?

      values = y.to_a
      return false if values.any? { |v| Data.missing?(v) }

      numeric = values.all? { |v| v.is_a?(Numeric) && v.real? }
      return false if numeric && !classification

      values.uniq.size > 2
    end

    private

    def class_texts(labels) = labels.map { |l| l.to_s.encode("UTF-8") }

    # [the table, the packed codes of the classes, their labels, the options, those of MULTICLASS_OPTIONS] as the compiled part takes them; multiclass: a
    # Hash of MULTICLASS_OPTIONS, nil or left out where not given
    def multiclass_problem(x, y, multiclass, options)
      values = y.to_a
      raise ArgumentError, "the response has missing values" if values.any? { |v| Data.missing?(v) }

      labels = multiclass_labels(values)
      raise ArgumentError, "a multiclass model needs at least 3 classes, and y has #{labels.size}: use bart_machine for 2" if labels.size < 3

      code = labels.each_with_index.to_h
      table = Data.training(x)
      rows = Data.size(table)
      raise ArgumentError, "the data have #{rows} rows and the response #{values.size} values" if rows != values.size

      class_code = ->(label, what) { code.fetch(label) { raise ArgumentError, "#{what} #{label.inspect} is not a class of y" } }
      method, class_order, reference_class = multiclass.values_at(:multiclass_method, :class_order, :reference_class)
      out = {}
      unless method.nil?
        raise ArgumentError, "multiclass_method must be one of #{MulticlassModel::METHODS.join(", ")}" unless MulticlassModel::METHODS.include?(method.to_s)

        out["method"] = MulticlassModel::METHODS.index(method.to_s)
      end
      out["class_order"] = class_order.map { |c| class_code.call(c, "the class") }.pack("l*") unless class_order.nil?
      out["reference_class"] = class_code.call(reference_class, "reference_class") unless reference_class.nil?
      %i[gamma_variance phi_df phi_scale num_mc].each { |name| out[name.to_s] = multiclass[name] unless multiclass[name].nil? }
      [table, values.map { |v| code[v] }.pack("l*"), labels, Data.options(options, table.map(&:first)), out]
    end

    def multiclass_labels(values)
      distinct = values.uniq
      return distinct.sort if distinct.all? { |v| v.is_a?(Numeric) && v.real? }

      distinct.sort_by { |v| v.to_s.b }
    end
  end
end
