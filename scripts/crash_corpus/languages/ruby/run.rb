# The crash corpus in Ruby: runs the cases and writes what the package makes of them (../README.md has the format, ../python/run.py is the template).
#
#     ruby -I ruby/lib run.rb CORPUS_DIR RESULTS_FILE [FIRST_CASE]
require "digest"
require "tmpdir"
require "bartmachine"

CORPUS, results_file, first = ARGV
OUT = File.open(results_file, "a:UTF-8")
OUT.sync = true # a crash must not lose what came before it

def say(*fields) = OUT.write(fields.map { |f| f.to_s.encode("UTF-8", invalid: :replace, undef: :replace).tr("\t\n\r", " ") }.join("\t") + "\n")

def read(path) = File.readlines(path, chomp: true, encoding: "UTF-8").map { |line| line.split("\t", -1) }

def number(text) = { "NaN" => Float::NAN, "Inf" => Float::INFINITY, "-Inf" => -Float::INFINITY }.fetch(text) { Float(text) } # NaN is a missing value

def written(value) = value.to_f.to_s.sub("Infinity", "Inf") # the shortest text that is read back as the same number

# The columns from the line after the head, until a line that is none
def read_table(lines, at)
  columns = {}
  while %w[number factor].include?(lines[at][0])
    kind, name, *values = lines[at]
    if kind == "number"
      columns[name] = values.map { |v| number(v) }
    else
      k = Integer(values[0])
      levels = values[1, k]
      columns[name] = values.drop(1 + k).map { |c| c == "-1" ? nil : levels.fetch(Integer(c)) }
    end
    at += 1
  end
  [columns, at]
end

Case = Struct.new(:id, :dataset, :model, :function, :arguments, :classes, :training, :odd, :rows)
CONVERT = { "real" => method(:number), "integer" => method(:Integer), "flag" => ->(v) { v == "1" }, "text" => ->(v) { v } }.freeze

def each_case
  lines = read(File.join(CORPUS, "cases.txt"))
  at = 0
  while at < lines.size
    c = Case.new(*lines[at][1, 4], {}, {})
    at += 1
    while lines[at][0] != "end"
      kind, name, *values = lines[at]
      at += 1
      case kind
      when "training", "odd" then c[kind], at = read_table(lines, at)
      when "rows" then c.rows = [name, *values].map { |v| Integer(v) }
      when "events", "groups"
        lists = lines[at, Integer(values[0])].map { |line| line.drop(1) }
        c.arguments[name] = kind == "groups" ? lists : lists.map { |times| times.reject(&:empty?).map { |v| number(v) } }
        at += lists.size
      when "classes"
        k = Integer(values[0])
        c.classes[name] = values[1, k]
        c.arguments[name] = values.drop(1 + k).map { |code| c.classes[name].fetch(Integer(code)) }
      else
        convert = CONVERT.fetch(kind.delete_suffix("s"))
        c.arguments[name] = kind.end_with?("s") || values.size > 1 ? values.map { |v| convert.call(v) } : convert.call(values[0])
      end
    end
    at += 1
    yield c
  end
end

FIRST_ARGUMENTS = { "bart_machine_causal" => %w[treatment y], "bart_machine_bcf" => %w[treatment y], "bart_machine_survival" => %w[time event],
                    "bart_machine_competing_risks" => %w[time event], "bart_machine_recurrent" => %w[event_times end_time],
                    "bart_machine_ordinal" => %w[y levels] }.freeze

def fit(c, x, num_threads)
  a = c.arguments.dup
  if a.key?("nu_cvs")
    a["nu_q_cvs"] = a.delete("nu_cvs").zip(a.delete("q_cvs"))
    a["k_folds"] = 2
  end
  a["linear_covariates"] = [*a["linear_covariates"]] if a.key?("linear_covariates") # an Array in Ruby
  a["positive_class"] = c.classes["y"][0] if c.function == "bart_machine" && c.classes.key?("y") # R predicts the probability of the first level
  a["levels"] = c.classes["y"] if c.function == "bart_machine_ordinal"
  given = FIRST_ARGUMENTS.fetch(c.function, %w[y]).map { |name| a.delete(name) }
  m = BartMachine.public_send(c.function, x, *given, num_threads: num_threads, **a.transform_keys(&:to_sym))
  c.function == "bart_machine_cv" ? m.model : m
end

WANTED = { "bart_machine_extended" => %w[mean lower upper prediction_lower prediction_upper], "bart_machine_ordinal" => %w[class_probs],
           "bart_machine_count" => %w[mean lower upper pi_lower pi_upper prob_zero], "bart_machine_hurdle" => %w[mean lower upper pi_lower pi_upper],
           "bart_machine_survival" => %w[survival_mean survival_lower survival_upper], "bart_machine_competing_risks" => %w[survival_mean incidence_mean],
           "bart_machine_recurrent" => %w[expected_mean], "bart_machine_causal" => %w[cate_mean mu_0 mu_1],
           "bart_machine_bcf" => %w[cate_mean cate_lower cate_upper] }.freeze

# The results, each an Array of numbers or of rows
def predictions(c, m, x)
  a = c.arguments
  case c.function
  when "bart_machine", "bart_machine_cv"
    lower, upper = m.calc_credible_intervals(x).transpose
    r = { "mean" => m.predict(x), "lower" => lower, "upper" => upper }
    r["prediction_lower"], r["prediction_upper"] = m.calc_prediction_intervals(x).transpose unless m.classification?
    return r
  when "bart_machine_multiclass" then return { "mean" => m.predict(x) }
  when "bart_machine_recurrent" then r = m.predict(x, a["event_times"].values_at(*c.rows), a["end_time"].values_at(*c.rows))
  when "bart_machine_bcf" then r = m.bcf_effects(x)
  when "bart_machine_count" then r = m.predict(x, exposure: 1.0)
  else r = m.predict(x)
  end
  picked = r.slice(*WANTED.fetch(c.function))
  # times x rows (x events): here row by row
  %w[bart_machine_survival bart_machine_competing_risks].include?(c.function) ? picked.transform_values(&:transpose) : picked
end

INTERNAL = [NameError, IndexError, ZeroDivisionError, FloatDomainError, FrozenError, EncodingError, NoMatchingPatternError].freeze

def attempt(what)
  yield
rescue StandardError, NotImplementedError => e # the package's own errors; a crash ends the process
  # or an argument that the function does not know
  internal = INTERNAL.any? { |kind| e.is_a?(kind) } || (e.is_a?(ArgumentError) && e.message.match?(/\A(unknown keyword|missing keyword|wrong number of arguments|there is no option )/))
  say(what, internal ? "error" : "refused", internal ? "#{e.class}: #{e.message}" : e.message)
  nil
end

def saved(m, what)
  Dir.mktmpdir do |folder|
    path = File.join(folder, "m.bart")
    m.bart_machine_save(path)
    say(what, "sha256", Digest::SHA256.file(path).hexdigest)
    BartMachine.bart_machine_load(path)
  end
end

def write_predictions(what, c, m, x)
  predictions(c, m, x).each { |name, values| say(what, name, *values.flatten.map { |v| written(v) }) }
end

tables = Hash.new { |known, name| known[name] = read_table(read(File.join(CORPUS, "data", "#{name}.txt")), 1)[0] }
each_case do |c|
  next if Integer(c.id) < Integer(first || 0)

  say("case", c.id, c.dataset, c.model)
  x = tables[c.dataset]
  m = attempt("fit") { fit(c, x, 2) } # of a cross-validation, its model
  if m
    say("fit", "ok")
    %w[training odd].each { |what| attempt(what) { write_predictions(what, c, m, c[what]) } }
    unless c.arguments.key?("factor_orders") # no language can write a model with them
      loaded = attempt("saved") { saved(m, "saved") }
      attempt("loaded") { write_predictions("loaded", c, loaded, c.training) } if loaded
      again = attempt("threads") { fit(c, x, 1) }
      attempt("threads") { saved(again, "threads") } if again
    end
    say("lacking", "ok") if x.size > 1 && attempt("lacking") { predictions(c, m, c.training.drop(1).to_h) }
    say("text", "ok") if attempt("text") { m.summary }
  end
  say("end")
end
say("finished")
