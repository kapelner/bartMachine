module BartMachine
  # What one of R's checks of a fitted model finds ({ModelCheckable}): R's tables and numbers under R's names, the text that R prints (`puts check`) and R's plots.
  #
  # A table is a Hash with an Array per column, by R's names: `check.table["p_value"]`. NaN is R's NA. A matrix is an Array of rows. What a check does not have is nil:
  #
  # - {ModelCheckable#check_calibration}: `table` ("level" of classes only, "test", "statistic", "df", "p_value", "n"). Of classes also `bins` ("level", "predicted", "observed",
  #   "lower", "upper", "n": the points of the plot), `calibration_error` (by label, the mean distance of the points from the diagonal), `p_hat` (a row per record, a probability
  #   per label of `levels`); of the others `pit` (the probability integral transform of every record), `histogram` ("from", "to", "density", "lower", "upper"), `coverage`
  #   ("level", "coverage", "lower", "upper") and `coverage_by_prediction` ("from", "to", "n", "coverage", "lower", "upper": of the intervals of one level, by the size of the held-out
  #   prediction).
  # - {ModelCheckable#log_predictive_density}: `table` (one row: "log_density", "se", "mean", "n") and `pointwise`.
  # - {ModelCheckable#check_posterior_predictive}: `table` ("statistic", "observed", "mean", "lower", "upper", "p_value", "num_draws") and `replicated` (a row per simulated set).
  # - {ModelCheckable#check_survival_predictions}: `title`, `summary` ("measure", "estimate", "lower", "upper"), `risk_groups` ("group", "n", "observed", "expected", "statistic",
  #   "p_value"), `brier` ("time", "brier", "brier_km", "scaled_brier"), `curves` ("group", "time", "predicted", "observed", "lower", "upper", "at_risk") and `survival` (a row per
  #   subject, a value per time of `brier`).
  # - {ModelCheckable#check_causal_assumptions}: `title`, `overlap` ("arm", "n", "effective_n", "min", "median", "max", "outside", "flagged"), `balance` ("covariate", "mean_treated",
  #   "mean_control", "difference", "weighted_difference", "variance_ratio", "weighted_variance_ratio"), `sensitivity` ("estimand", "estimate", "lower", "upper", "bias_estimate",
  #   "bias_interval", "strength_estimate", "strength_interval"), `benchmarks` ("covariate", "difference", "effect", "bias"), `propensity` and `weights` (a number per unit).
  # - {ModelCheckable#check_systematic_error_regions}: `table` ("region", "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"), `errors` and
  #   `region_of_record` (the row of the table, from 1 as in R).
  # - {ModelCheckable#check_extrapolation}: `table` ("dissimilarity", "flagged": true, false or nil if not known, "nearest": the training row most like it, from 0 as every index of
  #   this package, "outside": the columns whose values the training data do not reach), `threshold`, `training` (the dissimilarity of every training row) and `weights` (by feature).
  #
  # `folds`, the fold of every training row, is there where folds were used, numbered from 1 as in R.
  class ModelCheck
    # The members, besides `figure` and `figures`
    MEMBERS = %w[table bins histogram coverage coverage_by_prediction summary risk_groups brier curves overlap balance sensitivity benchmarks title levels calibration_error p_hat pit pointwise replicated survival
                 propensity errors region_of_record threshold training weights folds].freeze
    # The figures of the checks that have several, in the engine's order
    FIGURES = { "check_survival_predictions" => %w[brier risk_groups], "check_causal_assumptions" => %w[overlap balance sensitivity] }.freeze
    # The columns and vectors of whole numbers
    INTEGERS = %w[n num_draws at_risk folds region_of_record].freeze
    private_constant :MEMBERS, :FIGURES, :INTEGERS

    MEMBERS.each { |name| define_method(name) { @values[name] } }

    # @private
    def initialize(entries, plot)
      @entries = entries.freeze # as the engine gave them, for the text and the figures
      @check = raw("check").first
      @values = {}
      entries.each do |name, dims, values|
        table, column = name.split(".", 2)
        if column
          (@values[table] ||= {})[column] = column(column, unpacked(values))
        elsif MEMBERS.include?(name)
          @values[name] = member(name, dims.unpack("l*"), values)
        end
      end
      figures = plot ? self.plot : nil
      @figure = figures if figures.is_a?(Figure)
      @figures = figures if figures.is_a?(Hash)
    end

    # @return [Figure, nil] R's plot; nil with `plot: false`, for a check that has several, and for the log predictive density, which has none
    attr_reader :figure

    # @return [Hash{String => Figure}, nil] R's plots of the checks that have several: "brier" and "risk_groups" of survival, "overlap", "balance" and "sensitivity" of causal effects
    attr_reader :figures

    # R's plot, or the Hash of them, also of a check that was made with `plot: false`
    # @return [Figure, Hash{String => Figure}, nil]
    def plot
      drawn = Core.check_figures(@entries).map do |part|
        Figure.new([part], height: [600, 230 * JSON.parse(part.to_json)["panels"].size].max) # the panels are one above the other
      end
      FIGURES.key?(@check) ? FIGURES[@check].zip(drawn).to_h : drawn.first
    end

    # @return [Hash{String => Object}] all that the check has, by name
    def to_h = @values.dup

    # What R prints of the check, line for line
    # @param digits [Integer] the significant digits; 0 for R's default (3 for survival and causal models, else 7)
    # @return [String]
    def text(digits: 0) = Core.check_text(@entries, Integer(digits))

    # @return [String] {#text}, so that puts prints it
    def to_s = text

    # @return [String]
    def inspect = "#<BartMachine::ModelCheck #{@check}: #{@values.keys.join(", ")}>"

    private

    def raw(name) = unpacked(@entries.assoc(name)[2])

    def unpacked(values) = values.is_a?(Array) ? values : values.unpack("d*")

    def column(name, values)
      if @check == "check_extrapolation"
        return values.map { |v| v.nan? ? nil : v == 1 } if name == "flagged"
        return values.map { |v| v.nan? ? nil : v.to_i - 1 } if name == "nearest"
      end
      INTEGERS.include?(name) && values.none? { |v| v.is_a?(String) || v.nan? } ? values.map(&:to_i) : values
    end

    def member(name, dims, values)
      case name
      when "title", "threshold" then unpacked(values).first
      when "calibration_error" then raw("shown_levels").zip(unpacked(values)).to_h
      when "weights" then @entries.assoc("features") ? raw("features").zip(unpacked(values)).to_h : unpacked(values)
      else dims.size == 2 && values.is_a?(String) ? Data.matrix(values, dims[0]) : column(name, unpacked(values))
      end
    end
  end

  # R's checks of a fitted model, which every class of models has: one that does not apply to a kind of model is an ArgumentError that says why.
  #
  # `x` is the training data (of models of causal effects, survival, counts and hurdles the covariates), which a model does not keep. It can be nil where new data are given. A model that was loaded
  # does not know its response, so it can only be checked at new data. Without new data every row is predicted by a model of the other folds, so a check takes about as long as `k_folds` fits. The
  # same seed gives R's numbers.
  #
  # The options that they share: `k_folds`, the number of folds, `Float::INFINITY` to leave out one row at a time; `folds_vec`, the fold of every training row, any Integers, in the place of
  # random ones; `conf_level` of the intervals; `seed` of the folds and of all that is random; `plot`, whether the result has R's plot; `progress` as for {BartMachine.bart_machine}.
  # All return a {ModelCheck}.
  module ModelCheckable
    # R's `check_calibration()`: whether the predicted probabilities of classes, ordinal or not, are the shares that occur, or the responses of a regression, count or hurdle model are where
    # their predictive distributions have them. Small p-values speak against it.
    # The tests but `coverage` are averages over the records: prediction intervals that are too wide for small
    # predictions and too narrow for large ones can pass them. `coverage` and the table `coverage_by_prediction`
    # look at groups of records by the size of the held-out prediction (4, `num_groups`): whether the 90% intervals
    # (`coverage_level`) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
    # intervals follow the noise.
    # @param new_y [Array, nil] the response of the rows of new_data: numbers, or labels
    # @param new_exposure [Array<Numeric>, Numeric, nil] of a count model: the exposure of every new row, or one for all
    # @param new_y_upper [Array<Numeric>, nil] of a model with censored responses: the upper end of each, infinite for a right-censored one; by default all are observed
    # @param num_bins [Integer] the bins of the histogram, or the points of every class
    # @param num_groups [Integer] the groups by the size of the prediction, for the coverage in each; not of classes
    # @param coverage_level [Float] the level of the prediction intervals whose coverage is given by group
    # @return [ModelCheck]
    def check_calibration(x, new_data: nil, new_y: nil, new_exposure: nil, new_y_upper: nil, k_folds: 5, folds_vec: nil, num_bins: 10, num_groups: 4, coverage_level: 0.9,
                          conf_level: 0.95, seed: nil, plot: true, num_threads: nil, progress: nil)
      run_check("check_calibration", x, { new_data:, new_y:, new_exposure:, new_y_upper:, k_folds:, folds_vec:, num_bins:, num_groups:, coverage_level:, conf_level:,
                                            seed: }, plot, num_threads, progress)
    end

    # R's `log_predictive_density()`: the log density (or probability) of held-out responses, by which models of the same response are compared; larger is better.
    # @param (see #check_calibration)
    # @return [ModelCheck]
    def log_predictive_density(x, new_data: nil, new_y: nil, new_exposure: nil, new_y_upper: nil, k_folds: 5, folds_vec: nil, seed: nil, num_threads: nil, progress: nil)
      run_check("log_predictive_density", x, { new_data:, new_y:, new_exposure:, new_y_upper:, k_folds:, folds_vec:, seed: }, false, num_threads, progress)
    end

    # R's `check_posterior_predictive()` of a regression, count or hurdle model: statistics of the responses against those of responses that the model simulates.
    # @param statistics [Array, Hash, String, Symbol, #call, nil] the engine's by name ("mean", "variance", "skewness", "min", "max", "share_zeros"), and anything with `call`, such as a lambda, that
    #   gives a number for an Array of responses; a Hash, also in the Array, has the names to show, as `{ "above" => ->(y) { y.count { |v| v > 2 } } }`. By default R's choice
    # @param predictions [String, Symbol] "in_sample", the model itself, or "out_of_fold", for every fold a model of the others
    # @param num_draws [Integer] the sets of simulated responses
    # @return [ModelCheck]
    def check_posterior_predictive(x, statistics: nil, predictions: "in_sample", k_folds: 5, folds_vec: nil, num_draws: 1000, conf_level: 0.95, seed: nil, plot: true, num_threads: nil,
                                   progress: nil)
      out_of_fold = choice("predictions", predictions, %w[in_sample out_of_fold]) == 1
      run_check("check_posterior_predictive", x, { statistics:, out_of_fold:, k_folds:, folds_vec:, num_draws:, conf_level:, seed: }, plot, num_threads, progress)
    end

    # R's `check_survival_predictions()` of a model of survival, or of a regression with right-censored times: discrimination, Brier score, and the predicted against the observed survival in groups
    # of risk. The result has two `figures`.
    # @param new_time [Array<Numeric>, nil] the time of every row of new_data, with new_event: 1 or true for an event, 0 or false if it is censored
    # @param times [Array<Numeric>, nil] increasing times at which the survival is compared; by default chosen from the data
    # @param num_groups [Integer] the groups of predicted risk
    # @param log_scale [Boolean] whether a regression is of the logarithm of the time
    # @return [ModelCheck]
    def check_survival_predictions(x, new_data: nil, new_time: nil, new_event: nil, times: nil, num_groups: 3, log_scale: true, k_folds: 5, folds_vec: nil, conf_level: 0.95, seed: nil,
                                   plot: true, num_threads: nil, progress: nil)
      new_event = new_event&.map { |e| { true => 1, false => 0 }.fetch(e, e) }
      given = { new_data:, new_time:, new_event:, times:, num_groups:, log_scale: log_scale ? true : false, k_folds:, folds_vec:, conf_level:, seed: }
      run_check("check_survival_predictions", x, given, plot, num_threads, progress)
    end

    # R's `check_causal_assumptions()` of a model of causal effects or a causal forest: overlap of the propensity scores, balance of the covariates, and how strong an unmeasured confounder would
    # have to be. The result has three `figures`.
    # @param estimand [String, Symbol] "ATE", "ATT" or "ATC", whose weights are used
    # @param propensity [Array<Numeric>, String, Symbol, nil] the score of every training row, or "model" for those of the model's own; by default those given to the model, else scores out of fold
    # @param conf_level [Float, nil] by default that of the model
    # @return [ModelCheck]
    def check_causal_assumptions(x, estimand: "ATE", propensity: nil, k_folds: 5, folds_vec: nil, conf_level: nil, seed: nil, plot: true, num_threads: nil, progress: nil)
      given = { estimand: choice("estimand", estimand, %w[ATE ATT ATC]), k_folds:, folds_vec:, conf_level:, seed: }
      if propensity.is_a?(String) || propensity.is_a?(Symbol)
        choice("propensity", propensity, %w[model])
        given[:model_propensity] = true
      else
        given[:propensity] = propensity
      end
      run_check("check_causal_assumptions", x, given, plot, num_threads, progress)
    end

    # R's `check_systematic_error_regions()`: regions of the predictors in which the model predicts too low or too high on average.
    # @param new_y (see #check_calibration)
    # @param new_exposure (see #check_calibration)
    # @param search_in other columns to search in, data with a row for every record; by default the columns of the model
    # @param max_depth [Integer] the splits that define a region, at most
    # @param min_size [Integer, nil] the records of a region, at least; by default the larger of 10 and 5% of the records
    # @param num_sign_flips [Integer] of the test
    # @return [ModelCheck]
    def check_systematic_error_regions(x, new_data: nil, new_y: nil, new_exposure: nil, search_in: nil, max_depth: 2, min_size: nil, num_sign_flips: 199, k_folds: 5, folds_vec: nil,
                                       conf_level: 0.95, seed: nil, plot: true, num_threads: nil, progress: nil)
      given = { new_data:, new_y:, new_exposure:, search_in:, max_depth:, min_size:, num_sign_flips:, k_folds:, folds_vec:, conf_level:, seed: }
      run_check("check_systematic_error_regions", x, given, plot, num_threads, progress)
    end

    # R's `check_extrapolation()`: which rows of new_data are unlike the training data, so that their predictions are extrapolations.
    # @return [ModelCheck]
    def check_extrapolation(x, new_data, plot: true, num_threads: nil) = run_check("check_extrapolation", x, { new_data: }, plot, num_threads, nil)

    private

    # The labels of the response by their codes, nil if it is of numbers
    def labels_by_code = nil

    def choice(name, value, known)
      known.index(value.to_s) || raise(ArgumentError, "#{name} must be #{known.map(&:inspect).join(" or ")}")
    end

    # given: by the names of the engine; nil: R's default
    def run_check(name, x, given, plot, num_threads, progress)
      functions = []
      options = given.compact.to_h do |key, value|
        converted = case key
                    when :new_data then table(value)
                    when :search_in then Data.training(value).then { |data| [data, Data.size(data)] }
                    when :new_y then response_codes(value.to_a).pack("d*")
                    when :new_y_upper, :new_time, :times, :propensity, :new_exposure then Array(value).map { |v| Data.missing?(v) ? Float::NAN : Float(v) }.pack("d*")
                    when :new_event, :folds_vec then value.to_a.map { |v| Integer(v) }.pack("l*")
                    when :k_folds, :conf_level, :coverage_level then Float(value)
                    when :log_scale, :out_of_fold, :model_propensity, :statistics then value
                    else Integer(value)
                    end
        [key.to_s, converted]
      end
      if options["statistics"]
        chosen = named_statistics(options["statistics"])
        functions = chosen.map(&:last).reject { |s| s.is_a?(String) }
        options["statistics"] = chosen.map { |_, s| s.is_a?(String) ? s : "" }
        options["statistic_names"] = chosen.map(&:first)
      end
      entries = @core.check(name, x.nil? ? nil : table(x), options, BartMachine.threads(num_threads), progress)
      entries = apply_statistics(entries, functions) unless functions.empty?
      ModelCheck.new(entries, plot)
    end

    # The code of every label, NaN for a missing one, which the engine refuses
    def response_codes(new_y)
      return new_y.map { |v| Data.missing?(v) ? Float::NAN : Float(v) } if labels_by_code.nil?

      place = labels_by_code.each_with_index.to_h { |label, k| [Model.label(label), k] }
      labels = new_y.map { |v| Data.missing?(v) ? nil : Model.label(v) }
      unknown = labels.compact.uniq - place.keys
      raise ArgumentError, "new_y has levels the model was not trained on: #{unknown.join(", ")}." unless unknown.empty?

      labels.map { |label| label.nil? ? Float::NAN : Float(place[label]) }
    end

    # Pairs of a name ("": none) and a statistic, a String of the engine's or a function
    def named_statistics(given)
      pairs = (given.is_a?(Array) ? given : [given]).flat_map { |s| s.is_a?(Hash) ? s.map { |name, one| [name.to_s, one] } : [["", s]] }
      pairs.map do |name, s|
        s = s.to_s if s.is_a?(Symbol)
        raise ArgumentError, "statistics must have names of statistics or functions" unless s.is_a?(String) || s.respond_to?(:call)

        [name, s]
      end
    end

    # The values of the user's functions at the responses and at every simulated set, with which the engine finishes the check
    def apply_statistics(entries, functions)
      open = entries.to_h { |name, dims, values| [name, values.is_a?(Array) ? values : [dims, values.unpack("d*")]] }
      names = open["statistics"].zip(open["is_function"].last).filter_map { |name, function| name if function == 1 }
      y = open["y"].last
      sets = open["replicates"].last.each_slice(y.size).to_a
      values = functions.zip(names).map do |function, name|
        [y, *sets].map do |responses|
          value = function.call(responses.dup) # a function may sort it in place
          raise ArgumentError, "The statistic \"#{name}\" must return one number for a vector of responses." unless value.is_a?(Numeric) && value.real?

          Float(value)
        end
      end
      Core.finish_posterior_predictive(entries, values.map(&:first).pack("d*"), values.flat_map { |v| v.drop(1) }.pack("d*"))
    end
  end
end
