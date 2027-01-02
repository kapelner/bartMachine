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

def written(value) = ({ nil => Float::NAN, true => 1, false => 0 }.fetch(value, value)).to_f.to_s.sub("Infinity", "Inf") # the shortest text that is read back as the same number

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

# What comes after the predictors: the response and the like, and the options by this package's names
def arguments_of(c)
  a = c.arguments.dup
  if a.key?("nu_cvs")
    a["nu_q_cvs"] = a.delete("nu_cvs").zip(a.delete("q_cvs"))
    a["k_folds"] = 2
  end
  a["linear_covariates"] = [*a["linear_covariates"]] if a.key?("linear_covariates") # an Array in Ruby
  a["positive_class"] = c.classes["y"][0] if c.function == "bart_machine" && c.classes.key?("y") # R predicts the probability of the first level
  a["levels"] = c.classes["y"] if c.function == "bart_machine_ordinal"
  given = FIRST_ARGUMENTS.fetch(c.function, %w[y]).map { |name| a.delete(name) }
  [given, a.transform_keys(&:to_sym)]
end

def fit(c, x, num_threads)
  given, options = arguments_of(c)
  m = BartMachine.public_send(c.function, x, *given, num_threads: num_threads, **options)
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

# Columns of the table of a check, and its other results
def columns(check, names, *more) = check.table.slice(*names).merge(check.to_h.transform_keys(&:to_s).slice(*more).compact)

def permuted(test) = { "fit" => test.fit, "permuted_fits" => test.permuted_fits, "p_value" => test.p_value }

# {result: a number, an Array of numbers or of rows} of an analysis function, on one thread as R's: refits of a classification have a chain per thread
def analysis(c, m, x, name, v)
  (y,), a = arguments_of(c)
  one = { num_threads: 1 }
  seeded = { seed: 1, **one }
  drawn = { plot: false, **seeded }
  kind = a.slice(:positive_class)
  a = a.except(:positive_class)
  fewer = a.except(:num_trees)
  types = %w[splits trees]
  test = %w[statistic p_value]
  case name
  when "get_var_counts_over_chain" then types.to_h { |type| [type, m.get_var_counts_over_chain(type: type)] }
  when "get_var_props_over_chain" then types.to_h { |type| [type, m.get_var_props_over_chain(type: type).values] }
  when "get_sigsqs" then { "sigsqs" => m.get_sigsqs }
  when "bart_machine_convergence_diagnostics"
    d = m.bart_machine_convergence_diagnostics(x, num_rows: 5, **one)
    %w[rhat ess_bulk ess_tail geweke_z_max max_rhat].to_h { |result| [result, d[result]] }
  when "check_assumption_homoskedasticity" then columns(m.check_assumption_homoskedasticity(x, num_permutations: 3, num_trees: 5, **drawn), test, "residuals")
  when "check_assumption_independence"
    columns(m.check_assumption_independence(order: y.size.downto(1).to_a, num_permutations: 9, bart_permutations: 3, num_trees: 5, **seeded), test)
  when "check_assumption_error_normality" then columns(m.check_assumption_error_normality(plot: false), test)
  when "check_calibration" then columns(m.check_calibration(x, k_folds: 2, num_bins: 5, **drawn), test, "folds", "pit", "p_hat")
  when "log_predictive_density" then columns(m.log_predictive_density(x, k_folds: 2, **seeded), %w[log_density se mean], "pointwise")
  when "check_posterior_predictive"
    columns(m.check_posterior_predictive(x, statistics: %w[mean variance min max], num_draws: 20, **drawn), %w[observed mean lower upper p_value], "replicated")
  when "check_systematic_error_regions"
    columns(m.check_systematic_error_regions(x, num_sign_flips: 9, k_folds: 2, **drawn), %w[n mean_error lower upper statistic p_value share_of_mse], "errors")
  when "check_extrapolation" then columns(m.check_extrapolation(x, c.odd, plot: false, **one), %w[dissimilarity flagged], "threshold")
  when "cov_importance_test" then permuted(BartMachine.cov_importance_test(x, y, v[0], num_permutations: 3, **kind, **a, **one))
  when "linearity_test" then permuted(BartMachine.linearity_test(x, y, num_permutations: 3, **a, **one))
  when "k_fold_cv"
    r = BartMachine.k_fold_cv(x, y, k_folds: 2, **kind, **a, **one)
    { "predictions" => r.predictions, "folds" => r.folds, **r.errors.except("confusion_matrix") }
  when "investigate_var_importance" then { "mean" => BartMachine.investigate_var_importance(x, y, num_replicates: 2, num_trees: 5, **kind, **fewer, **one).mean.values }
  when "interaction_investigator" then { "mean" => BartMachine.interaction_investigator(x, y, num_replicates: 2, num_trees: 5, **kind, **fewer, **one).mean }
  when "var_selection_by_permute"
    s = BartMachine.var_selection_by_permute(x, y, num_replicates: 2, num_permutations: 3, num_trees: 5, options: a, **kind, **one)
    { "inclusion" => s.inclusion_proportions.values }
  when "rmse_by_num_trees" then { "rmses" => BartMachine.rmse_by_num_trees(x, y, [2, 5], num_replicates: 1, **fewer, **one).rmses }
  when "pd_plot" then { "averages" => m.pd_plot(x, v[0], v.drop(1).map { |value| number(value) }, plot: false, **one).averages }
  when "get_projection_weights" then { "weights" => m.get_projection_weights(x, c.training, **one) }
  when "tidy.bartMachine" then m.tidy.except("term")
  when "glance.bartMachine" then m.glance.except("pred_type")
  when "bartMachineArr" then { "mean" => BartMachine.predict_bart_machine_arr(BartMachine.bart_machine_arr(x, y, 2, **kind, **a, **one), c.training, **one) }
  else raise NameError, "the runner does not know the analysis #{name}"
  end
end

# A matrix column by column
def write_analysis(c, m, x, name, v)
  analysis(c, m, x, name, v).each do |result, values|
    values = [*values]
    values = values.transpose.flatten if values.first.is_a?(Array)
    say("fn:#{name}", result, *values.map { |value| written(value) })
  end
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
analyses = read(File.join(CORPUS, "analyses.txt")).group_by(&:first)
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
    analyses.fetch(c.id, []).each { |_, name, *v| attempt("fn:#{name}") { write_analysis(c, m, x, name, v) } }
    say("lacking", "ok") if x.size > 1 && attempt("lacking") { predictions(c, m, c.training.drop(1).to_h) }
    say("text", "ok") if attempt("text") { m.summary }
  end
  say("end")
end
say("finished")
