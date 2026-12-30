require_relative "bartmachine/version"

# Bayesian additive regression trees (BART) for regression and classification, on the C++ engine of the R package bartMachine.
#
#     model = BartMachine.bart_machine({ "age" => ages, "group" => groups }, heights, seed: 1, num_chains: 4)
#     model.predict({ "age" => [40], "group" => ["a"] })
#
# Data (`x`) are a Hash with a column per name, or anything else that has `keys` and `to_h`, such as a data frame of Rover, or rows of numbers: an
# Array of Arrays, a Matrix or a Numo::NArray. The columns of rows have no names and are called x1, x2, ... A column of Strings or Symbols is a factor; its levels
# are sorted by their bytes. `nil` and NaN are missing values, which need `use_missing_data: true`.
#
# Ctrl+C, Timeout and Thread#raise stop every long call, and other threads of Ruby run during it.
module BartMachine
  # Raised when the progress function stopped the work by returning `false`
  class Interrupted < StandardError; end
end

require "bartmachine/bartmachine"
require_relative "bartmachine/data"
require_relative "bartmachine/checks"
require_relative "bartmachine/model_checks"
require_relative "bartmachine/model"
require_relative "bartmachine/figure"
require_relative "bartmachine/functions"
require_relative "bartmachine/cross_validation"
require_relative "bartmachine/wrappers"
require_relative "bartmachine/multiclass"
require_relative "bartmachine/extended"
require_relative "bartmachine/ordinal"
require_relative "bartmachine/background"
