require "json"
require "zlib"

module BartMachine
  # Pixels: `width`, `height`, and `pixels`, a binary String with 4 bytes (red, green, blue, alpha) per pixel, row by row from the top
  Image = Struct.new(:width, :height, :pixels)

  # A plot of this package: one of the figures of the R package, or several side by side. Ruby has no graphics of its own, so the engine draws them.
  #
  #     figure = BartMachine::Plots.plot_y_vs_yhat(model, x, y, intervals: :credible)
  #     figure.save("fit.png")
  #     figure.image            # a ChunkyPNG::Image if that gem is loaded, else a BartMachine::Image
  class Figure
    # @private
    def initialize(parts, columns: 1, height: 600)
      @parts = parts
      @height = height # where none is asked for
      @columns = columns.clamp(1, parts.size)
    end

    # @return [Array<Hash>] what is drawn, a Hash per part: panels of layers with their titles and limits, as bindings/plot/README.md of the repository explains
    def description = @parts.map { |part| JSON.parse(part.to_json) }

    # @return [String]
    def to_json(*) = JSON.generate(description)

    # @param scale [Numeric] enlarges texts, marks and lines (2 for screens of high density)
    # @return [String] width x height x 4 bytes: red, green, blue and alpha of every pixel, row by row from the top
    def pixels(width: 800, height: @height, scale: 1.0)
      return @parts.first.render(width, height, scale.to_f) if @parts.size == 1

      rows = (@parts.size.to_f / @columns).ceil
      w = width / @columns
      h = height / rows
      rendered = @parts.map { |part| part.render(w, h, scale.to_f) }
      white = "\xFF".b * (w * 4)
      out = String.new(capacity: w * @columns * h * rows * 4, encoding: Encoding::BINARY)
      rows.times do |r|
        h.times do |line|
          @columns.times do |c|
            part = rendered[r * @columns + c]
            out << (part ? part.byteslice(line * w * 4, w * 4) : white)
          end
        end
      end
      out
    end

    # @return [String] a PNG file of {#pixels}
    def png(width: 800, height: @height, scale: 1.0)
      bytes = pixels(width: width, height: height, scale: scale)
      w, h = size(width, height)
      rows = String.new(capacity: bytes.bytesize + h, encoding: Encoding::BINARY)
      h.times { |line| rows << "\x00".b << bytes.byteslice(line * w * 4, w * 4) } # a filter byte per row: none
      chunk = ->(kind, data) { [data.bytesize].pack("N") + kind + data + [Zlib.crc32(kind + data)].pack("N") }
      "\x89PNG\r\n\x1A\n".b + chunk.call("IHDR", [w, h, 8, 6, 0, 0, 0].pack("NNCCCCC")) + # 8 bits per channel, RGBA
        chunk.call("IDAT", Zlib::Deflate.deflate(rows, Zlib::BEST_COMPRESSION)) + chunk.call("IEND", "".b)
    end

    # Writes {#png} to a file.
    # @return [void]
    def save(path, width: 800, height: @height, scale: 1.0)
      File.binwrite(path, png(width: width, height: height, scale: scale))
      nil
    end

    # @return [ChunkyPNG::Image, Image] the pixels as an image of the gem chunky_png if it is loaded (`require "chunky_png"`), else as an {Image}
    def image(width: 800, height: @height, scale: 1.0)
      bytes = pixels(width: width, height: height, scale: scale)
      w, h = size(width, height)
      return ChunkyPNG::Image.from_rgba_stream(w, h, bytes) if defined?(ChunkyPNG::Image)

      Image.new(w, h, bytes)
    end

    def inspect = "#<BartMachine::Figure #{description.flat_map { |part| part["panels"].map { |panel| panel["title"].lines.first.to_s.strip } }.join(" | ")}>"

    private

    # of the pixels: parts side by side have the same whole number of them
    def size(width, height)
      return [width, height] if @parts.size == 1

      rows = (@parts.size.to_f / @columns).ceil
      [width / @columns * @columns, height / rows * rows]
    end
  end

  # The plots of the R package that show a model: each function gives a {Figure}. Those of the results of {BartMachine.investigate_var_importance},
  # {BartMachine.interaction_investigator}, {BartMachine.rmse_by_num_trees}, {BartMachine.cov_importance_test} and {BartMachine.var_selection_by_permute} are their `figure`, and that of the partial
  # dependence is of {Model#pd_plot}.
  module Plots
    # The quantiles of a feature at which R's pd_plot evaluates it, for {Model#pd_plot}
    PD_QUANTILES = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95].freeze

    module_function

    CONVERGENCE = { sigsqs: :figure_sigsq_trace, mh_acceptance: :figure_acceptance, num_nodes: :figure_tree_num_nodes, tree_depths: :figure_tree_depths }.freeze
    private_constant :CONVERGENCE

    # How the sampler went (R: plot_convergence_diagnostics): sigma^2 by iteration (regression), the share of the trees whose proposals were accepted, and
    # the numbers of nodes and the depths of the trees. A model that was loaded from a file has no record of its sampler: fit it again.
    # @param plots [Array<Symbol>] any of :sigsqs, :mh_acceptance, :num_nodes and :tree_depths
    # @return [Figure]
    def plot_convergence_diagnostics(model, plots = CONVERGENCE.keys)
      wanted = plots.map(&:to_sym)
      unknown = wanted - CONVERGENCE.keys
      raise ArgumentError, "there is no plot #{unknown.first}: they are #{CONVERGENCE.keys.join(", ")}" unless unknown.empty?

      wanted -= [:sigsqs] if model.classification?
      raise ArgumentError, "a classification has no sigma^2 to plot" if wanted.empty?

      Figure.new(wanted.map { |name| Core.public_send(CONVERGENCE[name], model.core) }, columns: wanted.size > 1 ? 2 : 1)
    end

    # The fitted against the actual values of a regression (R: plot_y_vs_yhat), with `intervals: :credible` or `:prediction` and whether each covers the
    # actual value. in_sample: whether x, y are the training data, for the title. verbose: warn as the model's predict does.
    # @return [Figure]
    def plot_y_vs_yhat(model, x, y, intervals: nil, conf_level: 0.95, in_sample: true, num_threads: nil, verbose: false)
      regression!(model, "the plot of y against its fit")
      raise ArgumentError, "the plot of y against its fit is for regression models" if model.is_a?(ExtendedModel) && model.ordinal?

      kind = { nil => 0, credible: 1, prediction: 2 }.fetch(intervals&.to_sym) { raise ArgumentError, "intervals must be nil, :credible or :prediction" }
      call = { conf_level: conf_level, num_threads: num_threads }
      if model.is_a?(ExtendedModel) # its predictions hold everything
        r = model.predict(x, verbose: verbose, **call)
        fitted = r["mean"]
        ends = [[], %w[lower upper], %w[prediction_lower prediction_upper]][kind].map { |name| r[name] }.transpose
      else
        fitted = model.predict(x, num_threads: num_threads, verbose: verbose)
        ends = [-> { [] }, -> { model.calc_credible_intervals(x, **call) }, -> { model.calc_prediction_intervals(x, **call) }][kind].call
      end
      Figure.new([Core.figure_y_vs_yhat(y.to_a.map(&:to_f).pack("d*"), fitted.pack("d*"), ends.map(&:first).pack("d*"), ends.map(&:last).pack("d*"), kind,
                                        conf_level.to_f, in_sample)])
    end

    # The posterior draws of sigma^2, or with `sigma: true` of sigma, with their mean and a credible interval (R: get_sigsqs(plot_hist = TRUE)).
    # @return [Figure]
    def sigsqs_histogram(model, conf_level: 0.95, sigma: false)
      regression!(model, "the histogram of sigma^2")
      Figure.new([Core.figure_sigsq_histogram(model.core, conf_level.to_f, sigma)])
    end

    def regression!(model, what)
      raise ArgumentError, "#{what} is for regression models" if model.classification?
    end
    private_class_method :regression!
  end
end
