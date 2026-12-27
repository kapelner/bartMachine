require "minitest/autorun"
require "bartmachine"

# The reference models of bindings/reference, which every language reproduces bit by bit
class Reference
  FOLDER = ENV.fetch("BARTMACHINE_REFERENCE", File.expand_path("../../bindings/reference", __dir__))
  attr_reader :x, :y, :options, :classification, :predictions, :array_predictions, :posterior_row1, :sigsqs, :split_counts, :bytes, :path

  def initialize(kind)
    folder = File.join(FOLDER, kind)
    data = read(File.join(folder, "data.csv"))
    @x = { "x1" => floats(data["x1"]), "x2" => floats(data["x2"]), "group" => data["group"] }
    @y = floats(data["y"])
    @options = File.readlines(File.join(folder, "options.txt"), chomp: true).to_h { |line| line.split("=") }.to_h { |k, v| [k.to_sym, Integer(v)] }
    @classification = @options.delete(:classification) == 1
    @options = Reference.typed(@options)
    @predictions = read(File.join(folder, "predictions.csv")).transform_values { |v| floats(v) }
    @array_predictions = floats(read(File.join(folder, "array_predictions.csv"))["mean"])
    @posterior_row1 = floats(read(File.join(folder, "posterior_row1.csv"))["draw"])
    @sigsqs = @classification ? [] : floats(read(File.join(folder, "sigsqs.csv"))["sigsq"])
    @split_counts = read(File.join(folder, "split_counts.csv")).transform_values { |v| v.map { |n| Integer(n) } }
    @path = File.join(folder, "model.bart")
    @bytes = File.binread(@path)
  end

  # Values of options.txt (numbers) as the options take them: true or false where the engine's default is a boolean
  def self.typed(options)
    defaults = BartMachine.default_options
    options.to_h { |name, v| [name, [true, false].include?(defaults[name]) ? v == 1 : v] }
  end

  private

  def floats(values) = values.map { |v| v && Float(v) }

  def read(path)
    header, *rows = File.readlines(path, chomp: true).map { |line| line.split(",", -1).map { |v| v.empty? ? nil : v } }
    header.zip(rows.transpose).to_h
  end
end

REFERENCES = %w[regression classification].to_h { |kind| [kind, Reference.new(kind)] }
# BARTMACHINE_THREADS: what scripts/dev/compute_slot.sh allows on a shared machine
THREADS = Integer(ENV.fetch("BARTMACHINE_THREADS", 2))
SMALL = { num_trees: 10, num_burn_in: 20, num_samples: 40, num_chains: 2, seed: 3, num_threads: THREADS }.freeze

generator = Random.new(1)
X = Array.new(80) { Array.new(3) { generator.rand } }
Y = X.map { |row| 4 * row[0] + 0.3 * (generator.rand - 0.5) }
