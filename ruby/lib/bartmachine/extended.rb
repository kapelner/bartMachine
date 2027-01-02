module BartMachine
  # A model whose sampler does more than the trees (engine 2.3.0; R's bartMachine() with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  # `heteroskedastic`, `nonparametric_errors`, or an ordered factor as the response), made by {BartMachine.bart_machine_extended}, {BartMachine.bart_machine_ordinal}, {BartMachine.bart_machine_load} or
  # {BartMachine.from_bytes}.
  #
  # The file (version 3 of the model file, which R's `bart_machine_load()` reads too) holds the labels of the classes or levels, as Strings. New data
  # (`x`) are as for {Model} and need every column of the training data. Models do not change, and can be given to Marshal.
  class ExtendedModel
    include Broom
    include Diagnosable
    include ModelCheckable

    # @private
    def initialize(core, classes = nil)
      @core = core
      labels = core.labels
      labels = labels.reverse if core.classification? # the engine has the class whose probability is predicted first
      @classes = labels.empty? ? nil : (classes || labels).dup.freeze
    end

    class << self
      # A model from {#to_bytes} or such a file of R's bart_machine_save(); a model of another kind is refused
      # @return [ExtendedModel]
      def from_bytes(bytes) = new(Core::Extended.deserialize(bytes))
    end

    # @return [Array, nil] of an ordinal model the levels of the response, from the lowest; of a classification the two classes, of which {#predict} gives
    #   the probability of the last; nil for a regression. Those of the fit, or the Strings the file holds.
    attr_reader :classes

    # @return [String] the first that applies of "quantile", "log_response", "ordinal", "nonparametric_errors", "heteroskedastic", "random_intercepts", "linear_part" and "censored"
    def kind = Core.kind_name(@core.kind)

    # @return [Boolean] whether the response has two classes
    def classification? = @core.classification?

    # @return [Boolean]
    def ordinal? = @core.ordinal?

    # @return [Boolean]
    def censored? = @core.censored?

    # @return [Boolean]
    def heteroskedastic? = @core.heteroskedastic?

    # @return [Boolean] whether it is a model of log(y) (`response_transform: "log"`): its predictions, their draws and the intervals are on the scale of y; the
    #   standard deviation of the noise, the linear part, {#trees}, the in-sample mean of {#fit_results} and {#summary} are on that of log(y)
    def log_response? = @core.log_response?

    # @return [Float, nil] the probability of the quantile of y that the model is of (the option `quantile`), nil: none. Its predictions, their draws and the credible
    #   intervals are then of that quantile, and the sigma^2 of {#trees} is the variance of the working (asymmetric Laplace) errors, not that of the noise.
    def quantile
      value = @core.quantile
      value.nan? ? nil : value
    end

    # @return [Boolean] whether the errors are a Dirichlet-process mixture of normals (`nonparametric_errors: true`). The mean of {#predict} is then E(y | x), in every
    #   draw f(x) plus the mean of the errors; the prediction intervals are those of the mixture; the variance of the errors is where sigma^2 is for normal errors
    def nonparametric_errors? = @core.nonparametric_errors?

    # @return [Integer] the number of posterior draws
    def num_samples = @core.num_samples

    # @return [Array<String>] the columns that enter linearly
    def linear_covariates = @core.linear_covariates

    # @return [String, nil] the column whose levels have intercepts of their own
    def random_intercepts
      name = @core.random_intercepts
      name.empty? ? nil : name
    end

    # @return [Array<String>] the levels of {#random_intercepts}
    def groups = @core.groups

    # The trees as a model of their own, for what is asked about trees: features, split counts and shares, the shapes of the trees, the draws of
    # sigma^2, the record of the sampler. Its predictions leave the other parts of the model out: {#predict} is that of the whole model.
    # @return [Model]
    def trees = Model.new(@core.trees, classification? ? classes : nil)

    # @return [Hash{String => Array<String>, nil}] the columns of the training data: the levels of a factor, nil for numbers. Those that enter
    #   linearly and that of the random intercepts are last.
    def columns = expected.to_h

    # The predictions at the rows of x. A group that the training data did not have has the intercept 0, and the variance of the intercepts as further noise.
    # @param keep_draws [Boolean] also give the draws
    # @param summarize_posterior_via [String, Symbol] what y_hat of a regression is of the posterior draws of a row: "mean", "median" or "mode", the peak of a kernel density of them, as in
    #   R. For a model of log(y) whose noise depends on the predictors (`response_transform: "log"`, `heteroskedastic: true`) use the median: a few extreme draws can make the mean far too large
    # @param verbose [Boolean] warn as R does (`warn`) of features of x that the training data did not have, which are ignored, and of means that a few extreme draws rule
    # @return [Hash{String => Array}] mean (the response, the probability of the last of {#classes}, or the latent mean of an ordinal model), lower and upper
    #   (its credible interval); for a regression y_hat (the prediction), of a model of log(y) with "mean" also unreliable_means (one number: of how many rows a few extreme draws
    #   rule the mean), prediction_lower and prediction_upper (the interval of a new response) and sd_mean (the
    #   posterior mean of the standard deviation of the noise), but not for a {#quantile}: for an interval that contains a new response with probability 0.9, fit two models,
    #   with `quantile: 0.05` and `quantile: 0.95`, and take the predictions of both; for an ordinal model class_probs (a row per row, a column per level) and class (the number
    #   of the most probable level, from 0). With keep_draws also draws (a row of draws per row), sd_draws (regression) and class_draws (ordinal:
    #   num_samples columns per level).
    def predict(x, conf_level: 0.95, keep_draws: false, summarize_posterior_via: "mean", num_threads: nil, verbose: false)
      via = BartMachine.summary_code(summarize_posterior_via)
      data, rows = table(x, verbose)
      results = WrapperModel.results(@core.predict(data, rows, Float(conf_level), keep_draws ? true : false, BartMachine.threads(num_threads), via))
      BartMachine.warn_unreliable_means(results, rows) if verbose
      results
    end

    # @return [Array] the class of each row: of an ordinal model the most probable level, of a classification the last of {#classes} where its probability is
    #   above prob_rule_class
    def predict_class(x, prob_rule_class: 0.5, num_threads: nil, verbose: false)
      raise ArgumentError, "the model is a regression" if classes.nil?

      results = predict(x, num_threads: num_threads, verbose: verbose)
      ordinal? ? results["class"].map { |k| classes[k.to_i] } : results["mean"].map { |p| classes[p > prob_rule_class ? 1 : 0] }
    end

    # R's `bart_predict_for_test_data()` of a quantile model: the predictions at the rows of new_data, and their errors for the responses new_y. Those of the other models
    # are in {#summary_values} with new_data and new_y.
    # @param new_y [Array<Numeric>]
    # @param summarize_posterior_via [String, Symbol] as for {#predict}, of the draws of the quantile
    # @return [Hash{String => Object}] "y_hat" (the predicted quantiles), "e" (the errors new_y - y_hat), "check_loss" (the mean check loss), "PseudoR1" (1 minus its ratio to
    #   that of the sample quantile of new_y) and "share_below" (the share of the responses at most their predictions, about {#quantile} for a good model)
    def bart_predict_for_test_data(new_data, new_y, summarize_posterior_via: "mean", num_threads: nil, verbose: false)
      raise ArgumentError, "bart_predict_for_test_data is for quantile models here: summary_values(new_data:, new_y:) has the errors of the others" if quantile.nil?

      new_y = new_y.to_a.map { |v| Float(v) }
      y_hat = predict(new_data, summarize_posterior_via: summarize_posterior_via, num_threads: num_threads, verbose: verbose)["y_hat"]
      errors = Core.quantile_errors(new_y.pack("d*"), y_hat.pack("d*"), quantile).unpack("d*")
      { "y_hat" => y_hat, "e" => new_y.zip(y_hat).map { |v, fitted| v - fitted }, **%w[check_loss PseudoR1 share_below].zip(errors).to_h }
    end

    # R's `bart_machine_get_sd_posterior()` of a heteroskedastic model: the posterior draws of the standard deviation of the noise. R's `sd_hat` is the mean over
    # the draws, which {#predict} gives as sd_mean.
    # This is the noise of such a model. The sigsq of its summary is not: it is a constant, the squared range of the
    # responses, so it can be far above their variance.
    # @return [Array<Array<Float>>] a row of draws per row of x
    def bart_machine_get_sd_posterior(x, num_threads: nil, verbose: false)
      raise ArgumentError, "This model was not built with heteroskedastic: true." unless heteroskedastic?

      predict(x, keep_draws: true, num_threads: num_threads, verbose: verbose)["sd_draws"]
    end

    # R's `get_linear_part()`: the draws of what the model has of beta (a row per draw, a column per linear covariate, per unit of it), random_intercepts (a
    # column per group) and tau_sq (their variance), on the scale of the response (the probit scale for classes). ArgumentError if it has neither.
    # @return [Hash{String => Array}]
    def get_linear_part = WrapperModel.results(@core.linear_part)

    # R's `get_cutpoints()` of an ordinal model
    # @return [Array<Array<Float>>] a row per draw, a column per cutpoint (one less than the levels)
    def get_cutpoints = WrapperModel.results(@core.cutpoints)["cutpoints"]

    # R's `get_error_density()` of a model with `nonparametric_errors: true`: the density of the errors y - E(y | x), on the scale of the response
    # @param grid [Array<Numeric>, nil] the errors at which it is wanted; nil: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error
    # @param conf_level [Float] of the credible intervals of the density
    # @return [Hash{String => Array}] grid; density, the posterior mean at every point, which is the predictive density of an error; intervals (a row per point, its
    #   ends); density_posterior_samples (a row of draws per point); and per draw num_clusters, the number of clusters of the training rows, and concentration
    def get_error_density(grid: nil, conf_level: 0.95, num_threads: nil)
      raise ArgumentError, "the grid must have a point" if grid && grid.empty?

      WrapperModel.results(@core.error_density((grid || []).map { |v| Float(v) }.pack("d*"), Float(conf_level), BartMachine.threads(num_threads)))
    end

    # R's `bart_machine_aft_survival()`: the survival curves of a censored model of the logarithm of the time (an accelerated failure time model).
    # @param times [Array<Numeric>] increasing
    # @param log_scale [Boolean] false: the response of the model is the time itself
    # @param rmst_horizon [Float, nil] the end of the restricted mean survival time; by default the last of times
    # @return [Hash{String => Array}] times, survival_mean, survival_lower, survival_upper (a row per time, a column per row of x), median_estimate, _lower,
    #   _upper, rmst_mean, _sd, _lower, _upper, average_rmst_mean, ..., rmst_horizon, average_survival_mean, _lower, _upper; with keep_draws also median
    #   and rmst (a row of draws per row)
    def bart_machine_aft_survival(x, times, log_scale: true, rmst_horizon: nil, conf_level: 0.95, keep_draws: false, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      WrapperModel.results(@core.aft_survival(data, rows, times.map { |t| Float(t) }.pack("d*"), log_scale ? true : false,
                                              rmst_horizon.nil? ? Float::NAN : Float(rmst_horizon), Float(conf_level), keep_draws ? true : false,
                                              BartMachine.threads(num_threads)))
    end

    # @return [Hash{String => Array}] what only fitting gives, at the rows of the training data (empty after loading): in_sample_mean and, for an ordinal
    #   model, class_probs, class (from 0) and misclassification_error; for a quantile model check_loss, PseudoR1 and share_below
    def fit_results = WrapperModel.results(@core.fit_results)

    # R's summary() (and print()) of the model, line for line
    # @param new_data [Hash, nil] rows that the model was not fitted to, for the held-out errors as {Model#summary}: on the scale of y for a model of log(y); an ordinal
    #   model has the share misclassified and the multiclass Brier score; an error for a censored model
    #   and for a quantile model, whose errors {#bart_predict_for_test_data} gives
    # @param new_y [Array, nil] their responses, or labels among {#classes}
    # @param verbose [Boolean] warn as R does (`warn`) if a few extreme draws rule some of the means of a model of log(y), and so the RMSE
    # @return [String]
    def summary(new_data: nil, new_y: nil, num_threads: nil, verbose: false)
      errors = held_out(new_data, new_y, num_threads, verbose)
      Broom.with_held_out(@core.summary, errors)
    end

    # @return [Hash{String => Object}] the numbers of {#summary} by R's names, as {Model#summary_values}. An ordinal model has no "rhat", and its
    #   "misclassification_error" is not rounded.
    #   With new_data a model of log(y) also has "unreliable_means", as {#predict}. The parameters are those of {#summary}.
    def summary_values(new_data: nil, new_y: nil, num_threads: nil, verbose: false)
      errors = held_out(new_data, new_y, num_threads, verbose)
      of = if ordinal? then { "pred_type" => "ordinal" }
           else { "pred_type" => classification? ? "classification" : "regression", "rhat_of" => "f(x)" }
           end
      Broom.summary_values(@core.summary_values + (errors || []), of)
    end

    # The tests of R's check_assumption_error_normality() of a regression, as {Checkable#check_assumption_error_normality} of a {Model}
    # @return [AssumptionCheck]
    def check_assumption_error_normality(plot: true) = trees.check_assumption_error_normality(plot: plot)

    # R's tidy() of the trees, as {Model#tidy}
    # @return [Hash{String => Array}]
    def tidy(type: "splits") = trees.tidy(type: type)

    # The summary, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @return [String] the model as a file of version 3 of the engine's format
    def to_bytes = @core.serialize

    # Writes {#to_bytes} to a file.
    # @return [void]
    def bart_machine_save(path)
      File.binwrite(path, to_bytes)
      nil
    end

    # @private
    def marshal_dump = [to_bytes, classes]

    # @private
    def marshal_load(state) = initialize(Core::Extended.deserialize(state[0]), state[1])

    # @return [String]
    def inspect = "#<BartMachine::ExtendedModel #{kind}, #{num_samples} draws, #{expected.size} columns>"

    private

    # as Model's
    def held_out(new_data, new_y, num_threads, verbose)
      return unless Broom.both_given?(new_data, new_y)

      y = ordinal? || classification? ? Broom.codes(new_y, classes) : new_y.to_a.map { |v| Float(v) }
      errors = @core.held_out_errors(*table(new_data, false), y.pack("d*"), BartMachine.threads(num_threads))
      BartMachine.warn_unreliable_means(WrapperModel.results(errors), y.size) if verbose
      errors
    end

    # The columns as those of the core of a {Model}, which has no others
    def expected
      group = random_intercepts
      @core.trees.columns + linear_covariates.map { |name| [name, nil] } + (group ? [[group, groups]] : [])
    end

    def labels_by_code = classes

    def table(x, verbose = false)
      columns = expected
      if Data.named(x).nil? # rows of a model that was fitted to rows: its columns are x1, x2, ... in their order
        raise ArgumentError, "the data must be columns with names, as the training data" unless columns.all? { |name, _| name.match?(/\Ax\d+\z/) }

        columns = columns.sort_by { |name, _| name.delete_prefix("x").to_i }
      end
      data = Data.new_data(x, columns)
      Data.warn_ignored(@core, x, columns) if verbose
      [data, Data.size(data)]
    end
  end

  # A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R's bart_machine_bcf()): y = mu(x, propensity) + b(x) treatment + noise, with a forest for mu and
  # one of shallower trees for the effect b. Made by {BartMachine.bart_machine_bcf}, {BartMachine.bart_machine_load} or {BartMachine.from_bytes}. Its files are version 3 of the
  # model file, which R reads too. Models do not change, and can be given to Marshal.
  class BcfModel
    include ModelCheckable

    # @private
    def initialize(core)
      @core = core
    end

    class << self
      # A model from {#to_bytes} or such a file of R's bart_machine_save(); a model of another kind is refused
      # @return [BcfModel]
      def from_bytes(bytes) = new(Core::Bcf.deserialize(bytes))
    end

    # @return [String] "bcf"
    def kind = "bcf"

    # @return [Integer] the number of posterior draws
    def num_samples = @core.num_samples

    # @return [Integer] of mu
    def num_trees = @core.num_trees

    # @return [Integer] of the effect
    def num_effect_trees = @core.num_effect_trees

    # @return [Boolean] whether the model has a model of the propensity score; false: it was given the scores
    def estimated_propensity? = @core.estimated_propensity?

    # @return [Hash{String => Array<String>, nil}] the columns of the covariates: the levels of a factor, nil for numbers
    def columns = @core.columns.to_h

    # @return [Hash{String => Array}] num_units, num_treated and ate_draws, the draws of the average effect over the training rows; of a model that was
    #   not loaded also averaged_ate_draws (without the units that exclude_flagged leaves out), att_draws, atc_draws, estimates (rows ATE, ATT, ATC; columns mean, sd, lower, upper), num_averaged and num_flagged
    def summary_values = WrapperModel.results(@core.summary)

    # @return [Hash{String => Array}, nil] as {CausalModel#estimates}: the columns "estimand" (ATE, ATT, ATC), "estimate", "sd", "lower", "upper" and "n";
    #   nil for a model that was loaded, whose file does not hold them
    def estimates
      s = summary_values
      s.key?("estimates") ? CausalModel.estimates_of(s) : nil
    end

    # R's tidy() of bart_machine_causal(method = "bcf"), as {CausalModel#tidy}
    # @param conf_level [Float, nil] by default that of the fit
    # @return [Hash{String => Array}]
    def tidy(conf_level: nil)
      e = estimates
      raise ArgumentError, 'a loaded model has only the draws of the average effect: summary_values["ate_draws"]' if e.nil?
      return CausalModel.tidy_of(summary_values, Float(conf_level)) unless conf_level.nil?

      { "term" => e["estimand"], "estimate" => e["estimate"], "std.error" => e["sd"], "conf.low" => e["lower"], "conf.high" => e["upper"], "n" => e["n"] }
    end

    # R's augment() of bart_machine_causal(method = "bcf"), as {CausalModel#augment}
    # @return [Hash{String => Array}]
    def augment(x, treatment) = CausalModel.augmented(fit_results, x, treatment)

    # @return [Hash{String => Array}] what only fitting gives, at the rows of the training data (empty after loading), under the names of
    #   {CausalModel#fit_results}: cate_draws, cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged,
    #   propensity
    def fit_results = WrapperModel.results(@core.fit_results)

    # The effects b(x) at the rows of x (R's `bcf_effects()`).
    # @param propensity [Array<Float>, nil] the propensity scores of the rows, if the model was given scores when it was fitted (and only then)
    # @param verbose [Boolean] warn as R does (`warn`) of features of x that the training data did not have, which are ignored
    # @return [Hash{String => Array}] ate_draws (the draws of the mean effect over the rows), cate_draws (a row of draws per row), cate_mean, cate_sd,
    #   cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1
    def bcf_effects(x, propensity: nil, conf_level: 0.95, num_threads: nil, verbose: false)
      data = Data.new_data(x, @core.columns)
      Data.warn_ignored(@core, x) if verbose
      rows = Data.size(data)
      scores = propensity.nil? ? nil : WrapperModel.vector("propensity", propensity, rows)
      WrapperModel.results(@core.effects(data, rows, scores, Float(conf_level), BartMachine.threads(num_threads)))
    end

    # @return [String] R's print() of the model, line for line; {#summary_values} has the numbers
    def summary = @core.summary_text

    # The text of {#summary}, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @return [String] the model as a file of version 3 of the engine's format
    def to_bytes = @core.serialize

    # Writes {#to_bytes} to a file.
    # @return [void]
    def bart_machine_save(path)
      File.binwrite(path, to_bytes)
      nil
    end

    # @private
    def marshal_dump = to_bytes

    # @private
    def marshal_load(bytes) = initialize(Core::Bcf.deserialize(bytes))

    # @return [String]
    def inspect = "#<BartMachine::BcfModel #{num_trees} and #{num_effect_trees} trees, #{num_samples} draws, #{columns.size} columns>"

    private

    def table(x)
      data = Data.new_data(x, @core.columns)
      [data, Data.size(data)]
    end
  end

  # The links of an ordinal response, by their codes
  ORDINAL_LINKS = %w[probit cloglog].freeze

  class << self
    # A regression, or a classification of two classes, whose sampler does more than the trees. At least one of the parts must be used; they can be combined,
    # but censoring and heteroskedastic noise need a regression.
    #
    # @param x the predictors, as for {bart_machine}, with the columns of the linear part and of the random intercepts
    # @param y as for {bart_machine}
    # @param linear_covariates [Array<String, Symbol>, String, Symbol, nil] columns of numbers that enter linearly; the trees do not split on them
    # @param random_intercepts [String, Symbol, nil] a column of texts whose levels are groups with an intercept each; the trees do not split on it either
    # @param censored [Array<Boolean>, nil] regression: whether the response of the row is right censored, so that it is above y
    # @param y_upper [Array<Numeric>, nil] regression, instead of censored: the response of the row lies between y and this (equal: it was observed;
    #   Float::INFINITY: right censored)
    # @param heteroskedastic [Boolean] regression: the standard deviation of the noise depends on the predictors, by a forest of its own
    # @param num_variance_trees [Integer, nil] the trees of that forest (50)
    # @param variance_prior_sd [Float, nil] how much that standard deviation, s(x), may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10 (1.5).
    #   With a probability of about 95% s(x) is a priori within a factor of exp(variance_prior_sd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75.
    #   Heteroskedastic models only
    # @param prob_rule_class [Float, nil] classification: the class is predicted where its probability is above this, in the summary (0.5)
    # @param options those of {bart_machine}. The weights and interaction constraints are on all columns of x, and the constraints must not name one that the trees do
    #   not split on. With `verbose: true` R's lines are printed before the sampler starts. `response_transform: "log"`, a model of log(y), needs none of the parts
    #   and combines with all but censoring; `quantile`, a model of a quantile of y, needs none either and combines with linear covariates and random intercepts.
    #   Nor does `nonparametric_errors: true` (with `error_prior:`), which combines with linear covariates only.
    # @param print_tree_illustrations as in {bart_machine}: the trees of f(x), without the other parts of the model
    # @param wait as in {bart_machine}: false returns a {BartMachineBuild} at once
    # @return [ExtendedModel, BartMachineBuild]
    def bart_machine_extended(x, y, linear_covariates: nil, random_intercepts: nil, censored: nil, y_upper: nil, heteroskedastic: false, num_variance_trees: nil,
                     variance_prior_sd: nil, prob_rule_class: nil, classification: nil, positive_class: nil, num_threads: nil, progress: nil,
                     print_tree_illustrations: false, wait: true, **options)
      refuse_in_background(wait, progress)
      arguments, classes = problem(x, y, classification, positive_class, options.except(:verbose))
      table, response, classified, given = arguments
      rows = Data.size(table)
      unless censored.nil?
        raise ArgumentError, "give censored or y_upper, not both" unless y_upper.nil?
        raise ArgumentError, "censored must have a value per row of the data (#{rows})" if censored.size != rows

        y_upper = response.unpack("d*").zip(censored.to_a).map { |v, c| [true, 1].include?(c) ? Float::INFINITY : v }
      end
      extended = extended_options(linear_covariates, random_intercepts, y_upper: y_upper && WrapperModel.vector("y_upper", y_upper, rows),
                                                                        heteroskedastic: heteroskedastic, num_variance_trees: num_variance_trees,
                                                                        variance_prior_sd: variance_prior_sd && Float(variance_prior_sd),
                                                                        prob_rule: prob_rule_class && Float(prob_rule_class),
                                                                        labels: classes&.reverse&.map { |v| Model.label(v).encode("UTF-8") })
      if options[:verbose]
        target = classes ? Model.label(classes.last).encode("UTF-8") : "1"
        say(Core.extended_fit_messages(table, rows, classified, given, extended, false, target, !classified && !of_log?(options) && y.to_a.all?(Integer)))
      end
      complete = extended_completion(classes, print_tree_illustrations, options[:verbose])
      return BartMachineBuild.new(Core::Build.fit_extended(table, response, classified, given, extended, threads(num_threads)), &complete) unless wait

      complete.call(Core::Extended.fit(table, response, classified, given, extended, threads(num_threads), progress))
    end

    # A model of an ordinal response (R: bartMachine() with an ordered factor of three or more levels): a cumulative probit or cloglog model.
    #
    # @param y [Array] the level of every row
    # @param levels [Array] the levels from the lowest to the highest, each of which must occur; at least three
    # @param ordinal_link [String, Symbol, nil] "probit" (the default) or "cloglog", which takes neither a linear part nor random intercepts
    # @param linear_covariates as in {bart_machine_extended}
    # @param random_intercepts as in {bart_machine_extended}
    # @param print_tree_illustrations as in {bart_machine_extended}
    # @param options those of {bart_machine}, as in {bart_machine_extended}
    # @param wait as in {bart_machine}: false returns a {BartMachineBuild} at once
    # @return [ExtendedModel, BartMachineBuild]
    def bart_machine_ordinal(x, y, levels, ordinal_link: nil, linear_covariates: nil, random_intercepts: nil, num_threads: nil, progress: nil,
                    print_tree_illustrations: false, wait: true, **options)
      refuse_in_background(wait, progress)
      problem = ordinal_problem_of(x, y, levels, ordinal_link, linear_covariates, random_intercepts, options.except(:verbose))
      say(Core.extended_fit_messages(problem.table, problem.codes.size, false, problem.given, problem.extended, true, "1", false)) if options[:verbose]
      complete = extended_completion(problem.levels, print_tree_illustrations, options[:verbose])
      return BartMachineBuild.new(Core::Build.fit_ordinal(*problem.arguments, threads(num_threads)), &complete) unless wait

      complete.call(Core::Extended.fit_ordinal(*problem.arguments, threads(num_threads), progress))
    end

    # @return [Hash{Symbol => Object}] the options of {bart_machine_bcf} with their defaults: those of {default_options} for mu, of which it has more trees and a longer
    #   burn-in, and those of the effect
    def default_bcf_options = Core.default_bcf_options.transform_keys(&:to_sym)

    # A Bayesian causal forest (R: bart_machine_bcf()): the effect of a binary treatment by a forest of its own.
    #
    # @param x the covariates, as for {bart_machine}. Missing values are imputed (see impute). A column of numbers called "propensity", as the column that the model adds, is called
    #   "x_propensity" in the trees, with a warning; new data keep the name
    # @param treatment [Array<Numeric>] 0 or 1 per row (both must occur)
    # @param y [Array<Numeric>] the response
    # @param propensity [Array<Float>, nil] the propensity scores of the rows; nil: estimated by a probit model of the treatment
    # @param num_effect_trees [Integer, nil] of the effect (50), with their prior effect_alpha (0.25), effect_beta (3) and effect_k (2)
    # @param overlap_rule [String, nil] which units lack overlap, as in {bart_machine_causal}, with overlap_cut and exclude_flagged
    # @param conf_level [Float, nil] of the intervals at the training rows (0.95)
    # @param impute [Boolean, nil] true (the default): each covariate that has missing values is predicted from the other covariates by a {bart_machine} model of the rows that have it, a
    #   number by its posterior mean and a factor by its most probable level; never from the treatment or the response, which would bias the effects. These models also impute new data. The
    #   uncertainty of the imputed values is not part of that of the effects. They are in the model, not in its file: a model that was loaded needs new data without missing values.
    #   false: missing values are an error
    # @param options those of {bart_machine}, for mu, whose defaults are here those of {default_bcf_options}. `verbose: true` says that the propensity scores are
    #   estimated, if they are, as R.
    # @param wait as in {bart_machine}: false returns a {BartMachineBuild} at once
    # @return [BcfModel, BartMachineBuild]
    def bart_machine_bcf(x, treatment, y, propensity: nil, num_effect_trees: nil, effect_alpha: nil, effect_beta: nil, effect_k: nil, overlap_rule: nil,
                overlap_cut: nil, exclude_flagged: nil, conf_level: nil, impute: nil, num_threads: nil, progress: nil, wait: true, **options)
      refuse_in_background(wait, progress)
      raise ArgumentError, 'overlap_rule must be "sd" or "chisq"' unless [nil, "sd", "chisq"].include?(overlap_rule&.to_s)

      table, rows, given = covariates(x, options)
      bcf = { "propensity_scores" => propensity && WrapperModel.vector("propensity", propensity, rows), "num_effect_trees" => num_effect_trees,
              "effect_alpha" => effect_alpha, "effect_beta" => effect_beta, "effect_k" => effect_k,
              "overlap_chisq" => overlap_rule && overlap_rule.to_s == "chisq", "overlap_cut" => overlap_cut, "exclude_flagged" => exclude_flagged,
              "conf_level" => conf_level, "impute" => impute }.compact
      said = options[:verbose] ? Core.bcf_fit_messages(given, bcf) : ""
      say(said) unless said.empty?
      arguments = [table, WrapperModel.vector("treatment", treatment, rows), WrapperModel.vector("y", y, rows), given, bcf, threads(num_threads)]
      return BartMachineBuild.new(Core::Build.fit_bcf(*arguments)) { |core| just_fitted(BcfModel, core) } unless wait

      just_fitted(BcfModel, Core::Bcf.fit(*arguments, progress))
    end

    private

    # What makes the model of what the engine built
    def extended_completion(classes, illustrations, verbose)
      lambda do |core|
        illustrate(core.trees, verbose) if illustrations
        ExtendedModel.new(core, classes)
      end
    end

    # as the compiled part takes them: without those that were not given
    def extended_options(linear_covariates, random_intercepts, **others)
      { "linear_covariates" => linear_covariates && Array(linear_covariates).map { |name| name.to_s.encode("UTF-8") }, "random_intercepts" => random_intercepts&.to_s&.encode("UTF-8"),
        **others.transform_keys(&:to_s) }.compact
    end
  end
end
