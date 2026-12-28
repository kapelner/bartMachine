module BartMachine
  # Turns data of Ruby into tables of the engine: [name, levels or nil, numbers or codes as a binary String] per column
  # @private
  module Data
    module_function

    def missing?(value) = value.nil? || (value.is_a?(Float) && value.nan?)

    def named(x)
      return nil if !x.is_a?(Hash) && !(x.respond_to?(:keys) && x.respond_to?(:to_h))

      columns = x.to_h.map { |name, values| [name.to_s, values.to_a] }
      raise ArgumentError, "two columns of the data have the same name" if columns.map(&:first).uniq.size < columns.size

      columns.to_h
    end

    # Rows as an Array of columns
    def transposed(x)
      rows = x.respond_to?(:to_a) ? x.to_a : nil
      raise ArgumentError, "the data must be a Hash of columns or an Array of rows" if !rows.is_a?(Array) || !rows.all?(Array)
      raise ArgumentError, "the rows of the data have different lengths" if rows.map(&:size).uniq.size > 1

      rows.transpose
    end

    # is_factor: what the model expects, which decides only where all values are missing
    def column(name, values, is_factor: false)
      given = values.reject { |v| missing?(v) }
      if given.all? { |v| v.is_a?(String) || v.is_a?(Symbol) } && (is_factor || !given.empty?)
        factor(name, values, given)
      elsif given.all? { |v| (v.is_a?(Numeric) && v.real?) || v == true || v == false }
        [name.encode("UTF-8"), nil, values.map { |v| number(v) }.pack("d*")]
      else
        raise TypeError, "column \"#{name}\" must have only numbers (or true and false) or only texts"
      end
    end

    def number(value)
      case value
      when nil then Float::NAN
      when true then 1.0
      when false then 0.0
      else value.to_f
      end
    end

    def factor(name, values, given)
      levels = given.map { |v| text(v) }.uniq.sort_by(&:b)
      code = levels.each_with_index.to_h
      [name.encode("UTF-8"), levels, values.map { |v| missing?(v) ? -1 : code.fetch(text(v)) }.pack("l*")]
    end

    def text(value) = value.to_s.encode("UTF-8")

    def size(table) = table.empty? ? 0 : table.first[2].bytesize / (table.first[1] ? 4 : 8)

    # The columns by name; those of rows are called x1, x2, ...
    def columns(x) = named(x) || transposed(x).each_with_index.to_h { |values, j| ["x#{j + 1}", values] }

    def training(x)
      columns(x).map { |name, values| column(name, values) }
    end

    # The columns of a model in new data, by name or, without names, by position
    def new_data(x, expected)
      columns = named(x)
      unless columns
        values = transposed(x)
        if values.size != expected.size && !x.to_a.empty?
          raise ArgumentError, "the data have #{values.size} columns and the model was built with #{expected.size}"
        end

        columns = expected.map(&:first).zip(values).to_h { |name, v| [name, v || []] }
      end
      expected.map do |name, levels|
        raise ArgumentError, "the data have no column \"#{name}\"" unless columns.key?(name)

        column(name, columns[name], is_factor: !levels.nil?)
      end
    end

    # R's warning about features of new data that the training data of a model (its core) did not have, if there are any
    def warn_ignored(core, x, training = core.columns)
      expected = training.to_h
      columns = named(x)
      table = if columns
                rows = columns[expected.keys.first].size
                columns.map do |name, values|
                  column(name, values, is_factor: !expected[name].nil?)
                rescue TypeError
                  [name.encode("UTF-8"), nil, ([Float::NAN] * rows).pack("d*")] # a column that is ignored may hold anything
                end
              else
                new_data(x, training)
              end
      text = core.new_data_warning(table, size(table))
      warn(text) unless text.empty?
    end

    # The response as numbers and the two classes (nil: regression), the second being the one whose probability is predicted
    def response(y, classification, positive_class)
      y = y.to_a
      raise ArgumentError, "the response has missing values" if y.any?(&:nil?)

      numeric = y.all? { |v| v.is_a?(Numeric) && v.real? }
      classification = !numeric || !positive_class.nil? if classification.nil?
      unless classification
        raise TypeError, "the response of a regression must be numeric" unless numeric

        return [y.map(&:to_f).pack("d*"), nil]
      end
      raise ArgumentError, "the response has missing values" if y.any? { |v| missing?(v) }

      classes = y.uniq
      raise ArgumentError, "the response of a classification must have two classes, and has #{classes.size}" if classes.size != 2

      classes = numeric ? classes.sort : classes.sort_by { |c| c.to_s.b }
      unless positive_class.nil?
        unless classes.include?(positive_class)
          raise ArgumentError, "positive_class is #{positive_class.inspect}, and the classes are #{classes.map(&:inspect).join(" and ")}"
        end

        classes.reverse! if classes.first == positive_class
      end
      [y.map { |v| v == classes.last ? 1.0 : 0.0 }.pack("d*"), classes]
    end

    def index(which, names, what = "column")
      number = which.is_a?(Integer) ? which : names.index(which.to_s)
      raise ArgumentError, "there is no #{what} #{which.inspect}" if number.nil? || !number.between?(0, names.size - 1)

      number
    end

    # The options as the compiled part takes them
    def options(given, names)
      defaults = BartMachine.default_options
      given.each_with_object({}) do |(name, value), out|
        name = name.to_sym
        raise ArgumentError, "there is no option #{name}: they are #{defaults.keys.join(", ")}" unless defaults.key?(name)
        next if value.nil?

        out[name.to_s] =
          case name
          when :mh_prob_steps, :cov_prior_vec then value.map { |v| Float(v) }.pack("d*")
          when :interaction_constraints then value.map { |group| group.map { |c| index(c, names) }.pack("l*") }
          when :s_sq_y, :response_transform then value.to_s
          when :error_prior
            raise TypeError, "error_prior must be a Hash of the parts of the prior: #{value.inspect}" unless value.is_a?(Hash)

            value.map { |part, v| [part.to_s, Float(v)] }
          when :sample_k, :sparse then [true, false].include?(value) ? (value ? 1 : 0) : checked(name, value, defaults[name])
          else checked(name, value, defaults[name])
          end
      end
    end

    def checked(name, value, default)
      fits =
        if name == :seed || default.is_a?(Integer) then value.is_a?(Integer)
        elsif [true, false].include?(default) then [true, false].include?(value)
        else value.is_a?(Numeric)
        end
      raise TypeError, "#{name} has a value of the wrong type: #{value.inspect}" unless fits
      raise ArgumentError, "#{name} is beyond the range of 32 bits" if value.is_a?(Integer) && value.bit_length > 31

      value
    end

    # Sums or means of the rows (of_rows) or the columns of a matrix (an Array of rows; a vector, an Array of numbers, is one column), by the engine in
    # plain double arithmetic and index order: R's averages bit for bit. skip_nan: leave NaN and nil out of the sums and counts (none left: a mean is NaN, a sum 0).
    # Internal: what the package averages as R does (the mean shares of investigate_var_importance; the vignette's averages).
    def reduce(x, of_rows:, mean:, skip_nan: false)
      rows = x.to_a.map { |row| row.is_a?(Array) ? row : [row] }
      raise ArgumentError, "the rows of the matrix have different lengths" if rows.map(&:size).uniq.size > 1

      values = rows.transpose.flatten.map { |v| v.nil? ? Float::NAN : Float(v) }
      Core.reduce(values.pack("d*"), rows.size, rows.empty? ? 0 : rows.first.size, of_rows, mean, skip_nan).unpack("d*")
    end

    # Column-major values (the first index fastest) as nested Arrays, [i][j][k]... for dimensions dims
    def shaped(values, dims)
      return values if dims.size == 1

      return [] if dims[0].zero?
      return Array.new(dims[0]) { shaped([], dims[1..]) } if values.empty?

      values.each_slice(dims[0]).to_a.transpose.map { |v| shaped(v, dims[1..]) }
    end

    # Column-major numbers as an Array of rows
    def matrix(packed, rows, format = "d*")
      values = packed.unpack(format)
      values.empty? ? [] : values.each_slice(rows).to_a.transpose
    end
  end
  private_constant :Data
end
