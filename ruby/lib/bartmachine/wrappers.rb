module BartMachine
  # What the models built on the existing fits have in common (engine 2.3.0): causal effects, survival and competing risks, recurrent events,
  # hurdle models and counts, R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
  # `bart_machine_hurdle()` and `bart_machine_count()`. Made by {BartMachine.bart_machine_causal} and the other `bart_machine_...` functions, {BartMachine.bart_machine_load} or {BartMachine.from_bytes}.
  #
  # The engine computes everything; files are version 3 of the model file, which R's `bart_machine_save()` writes and `bart_machine_load()` reads.
  # Results are Hashes by the engine's names (R's where R has them): a vector is an Array of Floats, a matrix an Array of rows. New data (`x`) are as
  # for {Model}, with `verbose:`. Models do not change, and can be given to Marshal.
  class WrapperModel
    include ModelCheckable

    # The kinds of model of this class
    KINDS = [].freeze

    # @private
    def initialize(core)
      kind = Core.kind_name(core.kind)
      raise ArgumentError, "the model is a #{kind} model, not a #{self.class::KINDS.join(" or ")} model" unless self.class::KINDS.include?(kind)

      @core = core
    end

    class << self
      # A model of this class from {#to_bytes} or a file of R's `bart_machine_save()`; a model of another kind is refused
      # @return [WrapperModel]
      def from_bytes(bytes) = new(Core::Wrapper.deserialize(bytes))
    end

    # @return [String] "causal", "survival", "competing_risks", "recurrent", "hurdle" or "count"
    def kind = Core.kind_name(@core.kind)

    # @return [Hash{String => Array<String>, nil}] the columns of the covariates: the levels of a factor, nil for numbers
    def columns = @core.columns.to_h

    # @return [Array<String>] the features of the covariates, which the forests split on besides the columns the model adds
    def features = @core.features

    # @return [Boolean]
    def use_missing_data? = @core.use_missing_data?

    # @return [Array<String>] the forests by role: "outcome", "propensity" (causal); "event_1", ... (survival, competing risks); "intensity"
    #   (recurrent, count); "zero", "positive" (hurdle)
    def roles = @core.roles

    # @return [Integer] the posterior draws of each forest
    def num_samples = @core.num_samples

    # @return [Hash{String => Integer}] the trees of each forest, by role
    def num_trees = roles.to_h { |role| [role, @core.num_trees(role)] }

    # @return [Float] the confidence level of the intervals at fitting time (R's conf_level), the default of the predictions' intervals
    def conf_level = summary_values["conf_level"].first

    # @return [Hash{String => Array}] what the file holds besides the forests: what R's print() and $estimates show (estimates, the grid of
    #   times, counts, the settings of the kind). Counts: "base_rate" (the overall rate), "prior_sd" (as used), "dispersion" (the draws of kappa, none for Poisson) and,
    #   negative binomial, "dispersion_mean", "dispersion_lower" and "dispersion_upper"
    def summary_values = WrapperModel.results(@core.summary)

    # @return [String] R's print() of the model (and summary() of a causal one), line for line
    def summary = @core.summary_text

    # The text of {#summary}, so that puts model prints it as R's print(model)
    # @return [String]
    def to_s = summary

    # @return [Hash{String => Array}] what only fitting gives, at the rows of the training data (empty after loading). Causal: cate_draws (a row
    #   of draws per row), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged,
    #   propensity (if any). Survival, competing risks and recurrent: the person-time records record_subject (from 0), record_time (the
    #   position in the grid times, from 0), record_y and, for recurrent events, record_num_previous, record_time_since.
    def fit_results = WrapperModel.results(@core.fit_results)

    # @return [String] the model as a file of version 3 of the engine's format. It holds neither the training data nor {#fit_results}.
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
    def marshal_load(bytes) = initialize(Core::Wrapper.deserialize(bytes))

    # @return [String]
    def inspect = "#<#{self.class.name} #{kind}, forests #{roles.join(", ")}, #{num_samples} draws, #{features.size} features>"

    # @private
    def self.results(entries)
      entries.to_h do |name, dims, values|
        dim = dims.unpack("l*")
        values = dim.size == 2 ? Data.matrix(values, dim[0]) : values.unpack("d*")
        # record_time: the C interface gives the position in the grid from 1; Ruby indexes from 0
        values = values.map { |v| v - 1 } if name == "record_time"
        [name, values]
      end
    end

    # @private
    def self.vector(name, values, rows)
      values = values.to_a
      raise ArgumentError, "#{name} must have a value per row of the data (#{rows})" if values.size != rows
      raise TypeError, "#{name} must be numbers" unless values.all? { |v| v.is_a?(Numeric) && v.real? }
      raise ArgumentError, "#{name} has missing values" if values.any? { |v| v.to_f.nan? }

      values.map(&:to_f).pack("d*")
    end

    # @private event times per subject as offsets and one list of times
    def self.histories(event_times, end_time, rows)
      event_times = event_times.to_a
      raise ArgumentError, "event_times must have an Array of times per row of the data (#{rows})" if event_times.size != rows

      lists = event_times.map { |times| times.to_a.map { |t| Float(t) } }
      offsets = lists.each_with_object([0]) { |list, out| out << (out.last + list.size) }
      [offsets.pack("l*"), lists.flatten.pack("d*"), vector("end_time", end_time, rows)]
    end

    private

    def table(x, verbose = false)
      data = Data.new_data(x, @core.columns)
      Data.warn_ignored(@core, x) if verbose
      [data, Data.size(data)]
    end

    def conf_level_or_default(given) = given.nil? ? conf_level : Float(given)
  end

  # Causal effects of a binary treatment (Hill 2011; R: bart_machine_causal()), made by {BartMachine.bart_machine_causal}.
  class CausalModel < WrapperModel
    # The kinds of model of this class
    KINDS = %w[causal].freeze

    # @return [Hash{String => Array}] R's $estimates: the columns "estimand" (ATE, ATT, ATC), "estimate", "sd", "lower", "upper" and "n" (the
    #   units averaged)
    def estimates = CausalModel.estimates_of(summary_values)

    # R's tidy(): {#estimates} under the names of broom, with intervals of any level.
    # @param conf_level [Float, nil] by default that of the model
    # @return [Hash{String => Array}] the columns "term", "estimate", "std.error", "conf.low", "conf.high" and "n"
    def tidy(conf_level: nil) = CausalModel.tidy_of(summary_values, conf_level_or_default(conf_level))

    # R's augment(): the training data, which the model does not keep, with its results at each row. A loaded model has none: use {#predict}.
    # @param x the covariates of the fit
    # @param treatment [Array<Numeric>] the treatment of the fit
    # @return [Hash{String => Array}] the columns of x, then ".treatment", ".fitted" (the mean of the unit's own arm), ".mu_0", ".mu_1", ".cate", ".cate_sd",
    #   ".cate_lower", ".cate_upper" and ".flagged" (no overlap)
    def augment(x, treatment) = CausalModel.augmented(fit_results, x, treatment)

    # @private
    def self.tidy_of(s, conf_level)
      # of a causal forest ate_draws has the units left out as flagged too
      draws = [s.key?("averaged_ate_draws") ? "averaged_ate_draws" : "ate_draws", "att_draws", "atc_draws"].map { |name| s[name].flatten }
      e = Data.matrix(Core.summarize_draws(draws.transpose.flatten.pack("d*"), 3, draws[0].size, conf_level), 3).transpose
      { "term" => %w[ATE ATT ATC], "estimate" => e[0], "std.error" => e[1], "conf.low" => e[2], "conf.high" => e[3], "n" => s["num_averaged"].map(&:to_i) }
    end

    # @private
    def self.augmented(r, x, treatment)
      raise ArgumentError, "a loaded model has no results at the training data: use predict or bcf_effects" unless r.key?("cate_mean")

      rows = r["cate_mean"].size
      z = WrapperModel.vector("treatment", treatment, rows).unpack("d*")
      columns = Data.columns(x)
      raise ArgumentError, "the model was fitted to #{rows} rows, and x has others" unless columns.each_value.all? { |values| values.size == rows }

      fitted = z.each_with_index.map { |treated, i| r[treated == 1 ? "mu_1" : "mu_0"][i] }
      columns.merge(".treatment" => z, ".fitted" => fitted, ".mu_0" => r["mu_0"], ".mu_1" => r["mu_1"], ".cate" => r["cate_mean"], ".cate_sd" => r["cate_sd"],
                    ".cate_lower" => r["cate_lower"], ".cate_upper" => r["cate_upper"], ".flagged" => r["flagged"].map { |v| v == 1 })
    end

    # @private
    def self.estimates_of(s)
      e = s["estimates"]
      { "estimand" => %w[ATE ATT ATC], "estimate" => e.map { |r| r[0] }, "sd" => e.map { |r| r[1] }, "lower" => e.map { |r| r[2] },
        "upper" => e.map { |r| r[3] }, "n" => s["num_averaged"].map(&:to_i) }
    end

    # The individual (conditional) effects at the rows of x.
    # @param new_propensity [Array<Float>, nil] the propensity scores of the rows, if the model was given scores when it was fitted (and only then)
    # @param conf_level [Float, nil] of the intervals; by default that of the model
    # @return [Hash{String => Array}] cate_draws (a row of draws per row), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1
    def predict(x, new_propensity: nil, conf_level: nil, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      scores = new_propensity.nil? ? nil : WrapperModel.vector("new_propensity", new_propensity, rows)
      WrapperModel.results(@core.causal_effects(data, rows, scores, conf_level_or_default(conf_level), BartMachine.threads(num_threads)))
    end
  end

  # A discrete-time survival model (Sparapani et al. 2016) or, with more than one type of event, competing risks (R: bart_machine_survival(),
  # bart_machine_competing_risks()), made by {BartMachine.bart_machine_survival} or {BartMachine.bart_machine_competing_risks}.
  class SurvivalModel < WrapperModel
    # The kinds of model of this class
    KINDS = %w[survival competing_risks].freeze

    # @return [Array<Float>] the grid of times
    def times = summary_values["times"]

    # @return [Integer] the number of types of event (1 for survival)
    def num_events = roles.size

    # The curves at the rows of x on the grid of K times.
    # @param rmst_horizon [Float, nil] the end of the restricted mean survival time; by default the last time of the grid, and at most that
    # @return [Hash{String => Array}] times; survival_mean, survival_lower, survival_upper (K rows, a column per row of x); for competing risks
    #   incidence_mean, incidence_lower, incidence_upper (K rows, columns by event, then row); rmst and median (a row of draws per row);
    #   median_estimate, median_lower, median_upper (Infinity where the curve stays above 1/2); average_survival, average_incidence,
    #   average_hazard (K rows of draws); rmst_mean, rmst_sd, rmst_lower, rmst_upper, average_rmst_mean, _sd, _lower, _upper, rmst_horizon,
    #   average_survival_mean, _lower, _upper and, for competing risks, average_incidence_mean, _lower, _upper (K rows, a column per event)
    def predict(x, rmst_horizon: nil, conf_level: nil, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      end_at = rmst_horizon.nil? ? Float::NAN : Float(rmst_horizon)
      WrapperModel.results(@core.event_curves(data, rows, end_at, conf_level_or_default(conf_level), BartMachine.threads(num_threads)))
    end

    # The ratio of the average hazard of the type of event (from 1) over the rows of new_data_1 to that over the rows of new_data_0, at each time of the grid and,
    # last, of their sums over the grid (R: bart_machine_hazard_ratio()).
    # @return [Hash{String => Array<Float>}] mean, median, lower, upper
    def bart_machine_hazard_ratio(new_data_1, new_data_0, event: 1, conf_level: nil, num_threads: nil, verbose: false)
      one, rows_1 = table(new_data_1, verbose)
      zero, rows_0 = table(new_data_0, verbose)
      WrapperModel.results(@core.hazard_ratio(one, rows_1, zero, rows_0, Integer(event), conf_level_or_default(conf_level), BartMachine.threads(num_threads)))
    end
  end

  # Recurrent events (Sparapani et al. 2020; R: bart_machine_recurrent()), made by {BartMachine.bart_machine_recurrent}.
  class RecurrentModel < WrapperModel
    # The kinds of model of this class
    KINDS = %w[recurrent].freeze

    # @return [Array<Float>] the grid of times
    def times = summary_values["times"]

    # For subjects with covariates x and their histories: the times of their events (increasing) and the ends of their follow-up.
    # @return [Hash{String => Array}] per record (subject and grid time of its follow-up): record_subject (from 0), record_time (from 0),
    #   record_y, record_num_previous, record_time_since, intensity_mean, intensity_sd, intensity_lower, intensity_upper, cumulative_mean,
    #   cumulative_lower, cumulative_upper; per subject: expected_draws (a row of draws per subject), expected_mean, expected_sd,
    #   expected_lower, expected_upper, the expected number of events up to the end of its follow-up
    def predict(x, event_times, end_time, conf_level: nil, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      histories = WrapperModel.histories(event_times, end_time, rows)
      WrapperModel.results(@core.recurrent(data, rows, *histories, conf_level_or_default(conf_level), BartMachine.threads(num_threads)))
    end
  end

  # A two-part (hurdle) model of a response with zeros (R: bart_machine_hurdle()), made by {BartMachine.bart_machine_hurdle}.
  class HurdleModel < WrapperModel
    # The kinds of model of this class
    KINDS = %w[hurdle].freeze

    # @param seed [Integer, nil] of the predictive draws; by default the model's seed (or a fresh one if it had none)
    # @return [Hash{String => Array}] mean, sd, lower, upper of E(y | x); pi_lower, pi_upper, the prediction interval of a new response; prob_zero;
    #   positive_mean; with keep_draws also mean_draws and predictive_draws (a row of draws per row)
    def predict(x, conf_level: nil, seed: nil, keep_draws: false, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      WrapperModel.results(@core.hurdle(data, rows, conf_level_or_default(conf_level), seed, keep_draws ? true : false, BartMachine.threads(num_threads)))
    end
  end

  # Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R: bart_machine_count()), made by {BartMachine.bart_machine_count}.
  # {#fit_results} of a negative binomial model has "dispersion_trace", kappa in every iteration (a row each) of every chain.
  class CountModel < WrapperModel
    # The kinds of model of this class
    KINDS = %w[count].freeze
    # The families of counts
    FAMILIES = %w[poisson negative_binomial].freeze

    # @return [String] "poisson" or "negative_binomial"
    def family = FAMILIES[summary_values["negative_binomial"].first.to_i]

    # @param exposure [Array<Numeric>, Numeric, nil] the exposure of every row, or one number for all; by default 1, so that the expected count is the rate per unit
    #   of exposure. The model does not keep its data: for the training rows, give their exposures.
    # @return [Hash{String => Array}] mean, sd, lower, upper of the expected count; pi_lower, pi_upper, the prediction interval of a new count, from its exact
    #   predictive distribution (whole numbers, so it covers at least conf_level); prob_zero, the probability that it is 0; with keep_draws also mean_draws (a row of draws per row)
    def predict(x, exposure: nil, conf_level: nil, keep_draws: false, num_threads: nil, verbose: false)
      data, rows = table(x, verbose)
      exposure = [exposure] * rows if exposure.is_a?(Numeric)
      exposure = WrapperModel.vector("exposure", exposure, rows) unless exposure.nil?
      WrapperModel.results(@core.count(data, rows, exposure, conf_level_or_default(conf_level), keep_draws ? true : false, BartMachine.threads(num_threads)))
    end
  end

  WRAPPER_CLASSES = { "causal" => CausalModel, "survival" => SurvivalModel, "competing_risks" => SurvivalModel, "recurrent" => RecurrentModel,
                      "hurdle" => HurdleModel, "count" => CountModel }.freeze
  private_constant :WRAPPER_CLASSES

  class << self
    # Causal effects of a binary treatment (R: bart_machine_causal()): a BART model of y given the covariates and the treatment (and the
    # propensity score), whose differences at treatment 1 and 0 are the effects.
    #
    # @param x the covariates, as for {bart_machine}
    # @param treatment [Array<Numeric>] 0 or 1 per row (both must occur)
    # @param y [Array<Numeric>] the response; 0 or 1 with binary
    # @param binary [Boolean, nil] y is 0/1 and the effects are differences of P(y = 1)
    # @param propensity [Boolean, Array<Float>, nil] true (the engine's default): a probit model of the treatment, whose posterior mean becomes a
    #   covariate; false: none; or the propensity scores of the rows
    # @param overlap_rule [String, nil] which units lack overlap (Hill and Su 2013): "sd" (the default) or "chisq"
    # @param overlap_cut [Float, nil] the cut of that rule; by default 1 for sd and 0.05 for chisq
    # @param exclude_flagged [Boolean, nil] leave the units without overlap out of the averages
    # @param event_level [String, nil] for display: the level of a binary response that is coded 1
    # @param conf_level [Float, nil] of the intervals at fitting time (R's conf_level; 0.95 by default)
    # @param added_weights [Array<Float>, nil] with cov_prior_vec, the weights of the columns the model adds: treatment and, with a propensity score,
    #   propensity_score
    # @param sparse_covariates_only [Boolean, nil] the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
    #   For observational studies with a numeric response and many covariates of which few are expected to matter; off by default. It cannot be combined with sparse: false or added_weights
    # @param options those of {bart_machine} ({default_options}), for every forest; sparse is off here unless it is given, factor_orders is not taken, and `verbose:` prints nothing, as R does not for
    #   these models. The groups of interaction_constraints may
    #   name the columns the model adds ("treatment", "propensity_score"; "time"; "time", "num_previous", "time_since"), or number them after the
    #   covariates; an added column that no group names interacts with every column. A covariate of numbers may have the name of such a column: it is called "x_<name>" in the features of
    #   the model, with a warning, and new data keep the name. In interaction_constraints the name is then the covariate, and the added column is given by its number.
    # @param wait as in {bart_machine}: false returns a {BartMachineBuild} at once, here and in the functions below
    # @return [CausalModel, BartMachineBuild]
    def bart_machine_causal(x, treatment, y, binary: nil, propensity: nil, sparse_covariates_only: nil, overlap_rule: nil, overlap_cut: nil, exclude_flagged: nil,
                   event_level: nil, conf_level: nil, added_weights: nil, num_threads: nil, progress: nil, wait: true, **options)
      refuse_in_background(wait, progress)
      table, rows, given = covariates(x, options, ["treatment"] + (propensity == false ? [] : ["propensity_score"]))
      raise ArgumentError, 'overlap_rule must be "sd" or "chisq"' unless [nil, "sd", "chisq"].include?(overlap_rule&.to_s)

      mode = scores = nil
      case propensity
      when nil then nil
      when true, false then mode = propensity ? 1 : 0
      else
        mode = 2
        scores = WrapperModel.vector("propensity", propensity, rows)
      end
      wrapper = wrapper_options(binary: binary, propensity: mode, propensity_scores: scores,
                                overlap_chisq: overlap_rule.nil? ? nil : overlap_rule.to_s == "chisq", overlap_cut: overlap_cut,
                                exclude_flagged: exclude_flagged, event_level: event_level&.to_s, conf_level: conf_level, added_weights: added_weights,
                                sparse_covariates_only: sparse_covariates_only)
      fit_wrapper(CausalModel, :fit_causal, [table, WrapperModel.vector("treatment", treatment, rows), WrapperModel.vector("y", y, rows), given, wrapper, threads(num_threads)],
                  progress, wait)
    end

    # A discrete-time survival model (Sparapani et al. 2016; R: bart_machine_survival()): a probit BART model of an event at each time of a grid,
    # given the covariates and the time.
    #
    # @param time [Array<Numeric>] positive, per row: of the event or of censoring
    # @param event [Array<Integer>] 1 for an event, 0 for censored
    # @param num_time_points [Integer, nil] the grid has so many quantiles of the times; by default every distinct time
    # @param added_weights [Array<Float>, nil] with cov_prior_vec, the weight of the column time
    # @return [SurvivalModel, BartMachineBuild]
    def bart_machine_survival(x, time, event, num_time_points: nil, conf_level: nil, added_weights: nil, num_threads: nil, progress: nil, wait: true, **options)
      fit_events(x, time, event, num_time_points, conf_level, added_weights, num_threads, progress, wait, options, false)
    end

    # Competing risks (R: bart_machine_competing_risks()): as {bart_machine_survival}, with event 0 for censored and 1, ..., C for the type of event (each
    # must occur, C at least 2), a model per type.
    # @return [SurvivalModel, BartMachineBuild]
    def bart_machine_competing_risks(x, time, event, num_time_points: nil, conf_level: nil, added_weights: nil, num_threads: nil, progress: nil, wait: true, **options)
      fit_events(x, time, event, num_time_points, conf_level, added_weights, num_threads, progress, wait, options, true)
    end

    # Recurrent events (Sparapani et al. 2020; R: bart_machine_recurrent()): a probit BART model of an event at each time of a grid, given the
    # covariates, the time, the number of earlier events and the time since the last.
    #
    # @param event_times [Array<Array<Numeric>>] per subject (row of x), the times of its events, increasing and not after its end_time (possibly none)
    # @param end_time [Array<Numeric>] per subject, the end of its follow-up
    # @param added_weights [Array<Float>, nil] with cov_prior_vec, the weights of time, num_previous and time_since
    # @return [RecurrentModel, BartMachineBuild]
    def bart_machine_recurrent(x, event_times, end_time, num_time_points: nil, conf_level: nil, added_weights: nil, num_threads: nil, progress: nil, wait: true, **options)
      refuse_in_background(wait, progress)
      table, rows, given = covariates(x, options, %w[time num_previous time_since])
      histories = WrapperModel.histories(event_times, end_time, rows)
      wrapper = wrapper_options(num_time_points: num_time_points, conf_level: conf_level, added_weights: added_weights)
      fit_wrapper(RecurrentModel, :fit_recurrent, [table, rows, *histories, given, wrapper, threads(num_threads)], progress, wait)
    end

    # A two-part (hurdle) model (R: bart_machine_hurdle()): a probit BART model of whether y is zero, and a BART regression of the positive values.
    #
    # @param y [Array<Numeric>] not negative, with zeros and at least 5 positive values
    # @param log_transform [Boolean, nil] model the positive part on the log scale (the engine's default: true)
    # @return [HurdleModel, BartMachineBuild]
    def bart_machine_hurdle(x, y, log_transform: nil, conf_level: nil, num_threads: nil, progress: nil, wait: true, **options)
      refuse_in_background(wait, progress)
      table, rows, given = covariates(x, options)
      wrapper = wrapper_options(log_transform: log_transform, conf_level: conf_level)
      fit_wrapper(HurdleModel, :fit_hurdle, [table, WrapperModel.vector("y", y, rows), given, wrapper, threads(num_threads)], progress, wait)
    end

    # Regression of counts with log-linear BART (Murray 2021; R: bart_machine_count()): the logarithm of the rate is a sum of trees, and the mean of a row is its exposure
    # times its rate.
    #
    # @param y [Array<Numeric>] the counts: whole numbers, not negative and not all 0
    # @param family [String, Symbol] "poisson", or "negative_binomial" for counts that vary more: the variance is mean + mean^2 / kappa
    # @param exposure [Array<Numeric>, nil] a positive number per row, the time or the population that the counts are of; by default 1 each
    # @param prior_sd [Float, nil] the prior standard deviation of the logarithm of the rate; by default from the counts and k
    # @param dispersion_prior [Array<Numeric>, nil] negative binomial: two positive numbers a and b, kappa / (1 + kappa) ~ Beta(a, b); by default 5 and 3
    # @param options those of {bart_machine}, but sample_k: true, num_warm_start, dispersed_starts and those of the error variance (q, nu, s_sq_y, sig_sq_est), which a count model
    #   does not have
    # @return [CountModel, BartMachineBuild]
    def bart_machine_count(x, y, family: "poisson", exposure: nil, prior_sd: nil, dispersion_prior: nil, conf_level: nil, num_threads: nil, progress: nil, wait: true, **options)
      refuse_in_background(wait, progress)
      raise ArgumentError, "family must be one of #{CountModel::FAMILIES.join(", ")}" unless CountModel::FAMILIES.include?(family.to_s)
      raise ArgumentError, "dispersion_prior must be two positive numbers" unless dispersion_prior.nil? || dispersion_prior.size == 2
      raise ArgumentError, "prior_sd must be a positive number" unless prior_sd.nil? || prior_sd.positive?

      table, rows, given = covariates(x, options)
      a, b = dispersion_prior&.map { |v| Float(v) }
      wrapper = wrapper_options(negative_binomial: family.to_s == "negative_binomial", exposure: exposure && WrapperModel.vector("exposure", exposure, rows),
                                prior_sd: prior_sd, dispersion_prior_a: a, dispersion_prior_b: b, conf_level: conf_level)
      fit_wrapper(CountModel, :fit_count, [table, WrapperModel.vector("y", y, rows), given, wrapper, threads(num_threads)], progress, wait)
    end

    # @private
    def wrapper_from_bytes(bytes)
      core = Core::Wrapper.deserialize(bytes)
      WRAPPER_CLASSES.fetch(Core.kind_name(core.kind)).new(core)
    end

    # @private
    def wrapper_kind?(bytes) = Core.kind_of(bytes) >= 10

    private

    # added: the columns the model adds after the covariates, which interaction_constraints may name (or number, after the covariates; a name that a covariate has
    # too is the covariate)
    def covariates(x, options, added = [])
      table = Data.training(x)
      names = table.map(&:first)
      [table, Data.size(table), Data.options(options.except(:verbose), names + added)]
    end

    def wrapper_options(**given)
      given.each_with_object({}) do |(name, value), out|
        next if value.nil?

        out[name.to_s] = %i[added_weights].include?(name) ? value.map { |v| Float(v) }.pack("d*") : value
      end
    end

    def fit_events(x, time, event, num_time_points, conf_level, added_weights, num_threads, progress, wait, options, competing)
      refuse_in_background(wait, progress)
      table, rows, given = covariates(x, options, %w[time])
      codes = event.to_a
      raise ArgumentError, "event must have a value per row of the data (#{rows})" if codes.size != rows
      raise TypeError, "event must be whole numbers: 0 for censored, else the type of event" unless codes.all?(Integer)
      if !competing && !codes.all? { |c| [0, 1].include?(c) }
        raise ArgumentError, "event must be 0 (censored) or 1: for more types of event, use bart_machine_competing_risks"
      end
      if competing && (codes.max || 0) < 2
        raise ArgumentError, "competing risks need at least two types of event (codes 1 and 2): for one, use bart_machine_survival"
      end

      wrapper = wrapper_options(num_time_points: num_time_points, conf_level: conf_level, added_weights: added_weights)
      fit_wrapper(SurvivalModel, :fit_events, [table, WrapperModel.vector("time", time, rows), codes.pack("l*"), given, wrapper, threads(num_threads)], progress, wait)
    end

    # The model of one of the functions of the engine, or its build
    def fit_wrapper(kind, function, arguments, progress, wait)
      return BartMachineBuild.new(Core::Build.public_send(function, *arguments)) { |core| just_fitted(kind, core) } unless wait

      just_fitted(kind, Core::Wrapper.public_send(function, *arguments, progress))
    end

    # The model, with R's warning of covariates that have the name of a column that the model adds
    def just_fitted(kind, core)
      text = core.fit_warning
      warn(text) unless text.empty?
      kind.new(core)
    end
  end
end
