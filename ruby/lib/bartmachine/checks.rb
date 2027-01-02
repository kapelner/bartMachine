module BartMachine
  # The tests of an assumption about the noise of a regression: `table` is R's table, a Hash with an Array per column and a value per test ("test",
  # "structure" ("order", "groups" or "coordinates"; independence only), "statistic", "df" (NaN: none; not in the check of normality), "p_value" and "n", the rows
  # used), `residuals` the residuals that were tested, one per row of the training data, and `fitted` the fitted values (the check of homoskedasticity).
  # `figure` is the plot of R's function, a {Figure}: the normal QQ plot of the residuals, or the residuals against the fitted values (nil with `plot: false` and for
  # independence).
  AssumptionCheck = Struct.new(:table, :residuals, :fitted, :figure) do
    # @return [Hash{String => Float}] the p-value of every test, by its name
    def p_values = table["test"].zip(table["p_value"]).to_h

    # The table, so that puts shows it
    # @return [String]
    def to_s
      cells = table.map { |name, values| [name, *values.map { |v| v.is_a?(Float) ? (v.nan? ? "" : format("%.5g", v)) : v.to_s }] }
      cells.map { |column| column.map { |cell| cell.rjust(column.map(&:size).max) } }.transpose.map { |row| row.join("  ") }.join("\n")
    end

    # @return [String]
    def inspect = "#<BartMachine::AssumptionCheck #{p_values.map { |test, p| "#{test}: #{p.round(4)}" }.join(", ")}>"
  end

  # The checks of the assumptions about the noise, of a regression that was fitted and not loaded: small p-values speak against the assumption.
  module Checkable
    # The tests by their numbers in the engine's results: R's name, and the structure of the rows that a test of independence needs
    TESTS = Core.assumption_tests.each_slice(2).to_a.freeze
    private_constant :TESTS

    # R's `check_assumption_homoskedasticity()`: whether the noise has the same variance everywhere, as the model assumes. If not,
    # {BartMachine.bart_machine_extended} with `heteroskedastic: true` models the variance.
    # @param x the training data
    # @param tests [Array<String>, String, nil] of "breusch_pagan" (the squared residuals on the predictors, by least squares), "white" (on the fitted values and
    #   their squares) and "bart" (a BART model of them, compared with those of permutations); by default all
    # @param residuals [String] "in_sample", or "out_of_fold" for those of models of k_folds folds, which reject too often
    # @param num_permutations [Integer] of the test "bart", whose models have num_trees trees
    # @param seed [Integer, nil] of the folds and of the test "bart"
    # @param hetero_plot [String] the plot is of the residuals that were tested against the fitted values ("yhats"; out of fold if the residuals are) or
    #   against the response ("ys")
    # @param plot [Boolean] whether the result has that plot, as `figure`
    # @return [AssumptionCheck]
    def check_assumption_homoskedasticity(x, tests: nil, residuals: "in_sample", k_folds: 5, num_permutations: 50, num_trees: 20, seed: nil, hetero_plot: "yhats", plot: true,
                                          num_threads: nil, progress: nil)
      raise ArgumentError, 'residuals must be "in_sample" or "out_of_fold"' unless %w[in_sample out_of_fold].include?(residuals.to_s)

      in_sample = residuals.to_s == "in_sample"
      raise ArgumentError, "k_folds must be at least 2" if !in_sample && Integer(k_folds) < 2
      raise ArgumentError, 'hetero_plot must be "yhats" or "ys"' unless %w[yhats ys].include?(hetero_plot.to_s)

      codes = test_codes(tests, %w[breusch_pagan white bart])
      check = checked(@core.check_homoskedasticity(*table(x), codes, in_sample ? 0 : Integer(k_folds), Integer(num_permutations), Integer(num_trees), seed,
                                                   BartMachine.threads(num_threads), progress))
      check.figure = hetero_figure(check, hetero_plot.to_s == "yhats") if plot
      check
    end

    # R's `check_assumption_independence()`: whether the noise of the rows is independent, along the structures that are given (at least one).
    # @param order [Array<Numeric>, nil] a number per row of the training data, by which they are sorted, such as the time: the tests "ljung_box",
    #   "durbin_watson" and "bart_order"
    # @param groups [Array, nil] the group of each row, such as the person or the site: "groups" (the intraclass correlation) and "bart_groups"
    # @param coordinates [Array<Array<Numeric>>, nil] a row of coordinates per row, such as the place: "morans_i" and "bart_coordinates"
    # @param tests [Array<String>, String, nil] some of these; by default every one that the structures allow
    # @param max_lag [Integer, nil] of the Ljung-Box test; by default the smaller of 10 and a fifth of the number of rows
    # @param k_neighbors [Integer] the nearest neighbours of a row, for Moran's I
    # @param num_permutations [Integer] of the Durbin-Watson, the group and Moran's I tests
    # @param bart_permutations [Integer] the permuted fits of each "bart_..." test, whose models have num_trees trees
    # @param seed [Integer, nil] of the permutations and the BART models
    # @return [AssumptionCheck]
    def check_assumption_independence(order: nil, groups: nil, coordinates: nil, tests: nil, max_lag: nil, k_neighbors: 8, num_permutations: 199, bart_permutations: 39,
                           num_trees: 20, seed: nil, num_threads: nil, progress: nil)
      raise ArgumentError, "max_lag must be at least 1" if max_lag && Integer(max_lag) < 1

      { "order" => order, "groups" => groups, "coordinates" => coordinates }.compact.each do |name, given|
        raise ArgumentError, "#{name} must not have missing values" if given.to_a.flatten.any? { |v| Data.missing?(v) }

        rows = @core.num_rows
        raise ArgumentError, "#{name} must have a value for each of the #{rows} training rows; it has #{given.to_a.size}" if rows.positive? && given.to_a.size != rows
      end
      at = coordinates.to_a.map { |row| Array(row).map { |v| Float(v) } }
      raise ArgumentError, "the rows of coordinates have different lengths" if at.map(&:size).uniq.size > 1

      checked(@core.check_independence(order.to_a.map { |v| Float(v) }.pack("d*"), group_codes(groups.to_a).pack("l*"), at.transpose.flatten.pack("d*"), at.first.to_a.size,
                                       test_codes(tests, TESTS.filter_map { |name, structure| name unless structure.empty? }), Integer(max_lag || 0), Integer(k_neighbors),
                                       Integer(num_permutations), Integer(bart_permutations), Integer(num_trees), seed, BartMachine.threads(num_threads), progress),
              structures: true)
    end

    # The tests of R's `check_assumption_error_normality()` of the in-sample residuals: Shapiro and Wilk's of normal noise ("shapiro_wilk") and the t-test of a mean
    # of zero ("t_test_mean_zero").
    # @param plot [Boolean] whether the result has the normal QQ plot of the residuals, as `figure`
    # @return [AssumptionCheck]
    def check_assumption_error_normality(plot: true)
      check = checked(@core.check_error_normality)
      check.figure = Figure.new([Core.figure_residuals_qq(check.residuals.pack("d*"))]) if plot
      check
    end

    private

    # The residuals that were tested (as in R), against the fitted values that they are of or the response
    def hetero_figure(check, against_fitted)
      x = against_fitted ? check.fitted : check.fitted.zip(check.residuals).map(&:sum)
      Figure.new([Core.figure_residuals_vs(x.pack("d*"), check.residuals.pack("d*"), against_fitted)])
    end

    def checked(entries, structures: false)
      r = WrapperModel.results(entries)
      tests = r["test"].map { |code| TESTS[code.to_i] }
      table = { "test" => tests.map(&:first) }
      table["structure"] = tests.map(&:last) if structures
      table.merge!(r.slice("statistic", "df", "p_value"), "n" => r["n"].map(&:to_i))
      AssumptionCheck.new(table, r["residuals"], r["fitted"])
    end

    # The numbers of the tests; none: all of them
    def test_codes(tests, known)
      return "".b if tests.nil?

      names = Array(tests).map(&:to_s)
      raise ArgumentError, "tests is empty" if names.empty?

      names.map do |name|
        raise ArgumentError, "there is no test #{name.inspect}: they are #{known.join(", ")}" unless known.include?(name)

        TESTS.index { |test, _| test == name }
      end.pack("l*")
    end

    # A number from 0 per row, in the order of the sorted labels: numbers by value, others as texts by their bytes
    def group_codes(groups)
      labels = groups.all?(Numeric) ? groups : groups.map { |g| Data.text(g) }
      code = labels.uniq.sort_by { |label| label.is_a?(String) ? label.b : label }.each_with_index.to_h
      labels.map { |label| code[label] }
    end
  end

  # What the generics of R's broom return of a model
  module Broom
    COUNTS = %w[n p num_trees num_burn_in num_samples num_chains num_cores thin held_out_n unreliable_means].freeze
    private_constant :COUNTS

    # @private whether there is test data for the held-out errors
    def self.both_given?(new_data, new_y)
      raise ArgumentError, "The held-out error needs both new_data and new_y." if new_data.nil? != new_y.nil?

      !new_data.nil?
    end

    # @private the places of labels among the classes of a model
    def self.codes(new_y, classes)
      place = classes.each_with_index.to_h { |c, k| [Model.label(c), k] }
      labels = new_y.to_a.map { |v| Model.label(v) }
      unknown = labels.uniq - place.keys
      raise ArgumentError, "new_y has levels the model was not trained on: #{unknown.join(", ")}" unless unknown.empty?

      labels.map { |label| Float(place[label]) }
    end

    # @private the text of a summary with the held-out errors, if there are any
    def self.with_held_out(text, errors) = errors.nil? ? text : Core.summary_with_held_out(text, errors)

    # @private the results of the engine as single values: counts as Integers, NaN (R's NA) stays
    def self.summary_values(entries, first)
      { "version" => Core::ENGINE_VERSION, **first }.merge(WrapperModel.results(entries).to_h do |name, values|
        value = values.size == 1 && !values[0].is_a?(Array) ? values[0] : values
        value = value == 1 if name == "use_missing_data"
        value = value.to_i if COUNTS.include?(name) && !value.nan?
        [name, value]
      end)
    end

    # R's tidy(): a row per feature, the most used first.
    # @param type [String] "splits", or "trees" to count the trees that use the feature
    # @return [Hash{String => Array}] the columns "term", "inclusion_proportion" and "count"
    def tidy(type: "splits")
      shares = @core.inclusion_shares(BartMachine.count_trees?(type)).unpack("d*")
      counts = get_var_counts_over_chain(type: type).transpose.map(&:sum)
      order = shares.each_index.sort_by { |j| [-shares[j], j] } # ties in the order of the features
      { "term" => features.values_at(*order), "inclusion_proportion" => shares.values_at(*order), "count" => counts.values_at(*order) }
    end

    # R's glance(), one row about the model.
    # @return [Hash{String => Object}] "pred_type", "nobs", "num_predictors", "num_trees", "num_samples", "num_chains", "rhat" and "sigma", "rmse",
    #   "r.squared" (regression) or "misclassification_error"; NaN: not known, such as of a loaded model. For a quantile model these three are NaN, and "quantile",
    #   "check_loss" and "pseudo.r1" follow. For a heteroskedastic model "sigma" is NaN, and "noise_sd_min", "noise_sd_median" and "noise_sd_max" follow (the
    #   smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows).
    def glance
      s = summary_values
      s.default = Float::NAN
      out = { "pred_type" => s["pred_type"], "nobs" => s["n"], "num_predictors" => s["p"], **%w[num_trees num_samples num_chains rhat].to_h { |name| [name, s[name]] } }
      return out.merge("misclassification_error" => s["misclassification_error"]) unless s["pred_type"] == "regression"

      if s.key?("quantile")
        return out.merge("sigma" => Float::NAN, "rmse" => Float::NAN, "r.squared" => Float::NAN, "quantile" => s["quantile"], "check_loss" => s["check_loss"],
                         "pseudo.r1" => s["PseudoR1"])
      end

      out.merge("sigma" => Math.sqrt(s["sigsq_mean"]), "rmse" => s["rmse"], "r.squared" => s["PseudoRsq"], **s.slice("noise_sd_min", "noise_sd_median", "noise_sd_max"))
    end
  end
end
