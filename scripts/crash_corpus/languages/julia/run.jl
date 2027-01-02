# The crash corpus in Julia: runs the cases and writes what the package makes of them (../README.md has the format)
#     julia --project=PROJECT run.jl CORPUS_DIR RESULTS_FILE [FIRST_CASE]
using BartMachine, DataFrames, Logging, SHA

disable_logging(Logging.Warn)

const corpus, results_file = ARGS[1], ARGS[2]
const first_case = length(ARGS) > 2 ? parse(Int, ARGS[3]) : 0
const out = open(results_file, "a")

function say(fields...)
    println(out, join((replace(string(f), r"[\t\n\r]" => " ") for f in fields), "\t"))
    flush(out)  # a crash must not lose what came before it
end

read_lines(path) = [split(line, '\t') for line in eachline(path)]
real_of(v) = parse(Float64, v)
integer_of(v) = parse(Int, v)

"The columns from the line after the head, until a line that is none"
function read_table(lines, at)
    table = DataFrame()
    while lines[at][1] in ("number", "factor")
        f = lines[at]
        if f[1] == "number"
            table[!, Symbol(f[2])] = real_of.(f[3:end])  # NaN is a missing value
        else
            k = parse(Int, f[3])
            levels = String.(f[4:(3 + k)])
            table[!, Symbol(f[2])] = Union{Missing, String}[c == "-1" ? missing : levels[integer_of(c) + 1] for c in f[(4 + k):end]]
        end
        at += 1
    end
    return table, at
end

"The case whose first line is lines[at], and the line after it"
function read_case(lines, at)
    case = Dict{Symbol, Any}(zip((:id, :dataset, :model, :function), String.(lines[at][2:5])))
    a, classes = Dict{Symbol, Any}(), Dict{Symbol, Vector{String}}()
    at += 1
    while lines[at][1] != "end"
        kind, name, values = lines[at][1], Symbol(lines[at][2]), lines[at][3:end]
        at += 1
        if kind in ("training", "odd")
            case[Symbol(kind)], at = read_table(lines, at)
        elseif kind == "rows"
            case[:rows] = integer_of.(lines[at - 1][2:end]) .+ 1
        elseif kind in ("events", "groups")
            n = parse(Int, values[1])
            of = [filter(!isempty, line[2:end]) for line in lines[at:(at + n - 1)]]
            a[name] = kind == "groups" ? [String.(v) for v in of] : [real_of.(v) for v in of]
            at += n
        elseif kind == "classes"
            k = parse(Int, values[1])
            classes[name] = String.(values[2:(1 + k)])
            a[name] = [classes[name][integer_of(c) + 1] for c in values[(2 + k):end]]
        else
            convert_one = Dict("real" => real_of, "integer" => integer_of, "flag" => ==("1"), "text" => String)[chopsuffix(kind, "s")]
            a[name] = endswith(kind, "s") || length(values) > 1 ? convert_one.(values) : convert_one(values[1])
        end
    end
    case[:arguments], case[:classes] = a, classes
    return case, at + 1
end

const COLUMNS = (:linear_covariates, :random_intercepts)  # texts that are names of columns; the others are choices, Symbols here
const FIRST_ARGUMENTS = Dict("bart_machine_causal" => (:treatment, :y), "bart_machine_bcf" => (:treatment, :y), "bart_machine_survival" => (:time, :event),
    "bart_machine_competing_risks" => (:time, :event), "bart_machine_recurrent" => (:event_times, :end_time))

"What comes after the predictors: the response and the like, and the options by this package's names"
function arguments_of(case)
    a, name = copy(case[:arguments]), case[:function]
    if haskey(a, :nu_cvs)
        a[:nu_q_cvs] = collect(zip(pop!(a, :nu_cvs), pop!(a, :q_cvs)))
        a[:k_folds] = 2
        a[:folds_vec] = a[:folds_vec] .+ 1  # from 1 in Julia
    end
    for (key, value) in a
        value isa String && !(key in COLUMNS) && (a[key] = Symbol(value))
    end
    haskey(a, :s_sq_y) && (a[:s_sq_y] = Dict(:var => :variance, :mse => :ols, :mse_df => :ols_df)[a[:s_sq_y]])  # the package's names of R's
    given = Any[pop!(a, key) for key in get(FIRST_ARGUMENTS, name, (:y,))]
    name == "bart_machine" && haskey(case[:classes], :y) && (a[:target] = case[:classes][:y][1])  # R predicts the probability of the first level
    name == "bart_machine_ordinal" && push!(given, case[:classes][:y])
    return given, a
end

function fit_case(case, X, num_threads)
    (given, a), name = arguments_of(case), case[:function]
    m = getfield(BartMachine, Symbol(name))(X, given...; num_threads, a...)
    return name == "bart_machine_cv" ? m.model : m
end

by_row(v::AbstractVector) = v
by_row(v::AbstractMatrix) = vec(permutedims(v))

const WANTED = Dict("bart_machine_extended" => (:mean, :lower, :upper, :prediction_lower, :prediction_upper), "bart_machine_ordinal" => (:class_probs,),
    "bart_machine_count" => (:mean, :lower, :upper, :pi_lower, :pi_upper, :prob_zero), "bart_machine_hurdle" => (:mean, :lower, :upper, :pi_lower, :pi_upper),
    "bart_machine_survival" => (:survival_mean, :survival_lower, :survival_upper), "bart_machine_competing_risks" => (:survival_mean, :incidence_mean),
    "bart_machine_recurrent" => (:expected_mean,), "bart_machine_causal" => (:cate_mean, :mu_0, :mu_1), "bart_machine_bcf" => (:cate_mean, :cate_lower, :cate_upper))

"Pairs of the name of a result and its numbers, row by row"
function predictions(case, m, X)
    name, a = case[:function], case[:arguments]
    if name in ("bart_machine", "bart_machine_cv")
        ci = calc_credible_intervals(m, X)
        r = ["mean" => predict(m, X), "lower" => ci[:, 1], "upper" => ci[:, 2]]
        if !is_classification(m)
            pi = calc_prediction_intervals(m, X)
            push!(r, "prediction_lower" => pi[:, 1], "prediction_upper" => pi[:, 2])
        end
        return r
    end
    name == "bart_machine_multiclass" && return ["mean" => by_row(predict(m, X))]
    r = if name == "bart_machine_recurrent"
        predict(m, X, a[:event_times][case[:rows]], a[:end_time][case[:rows]])
    elseif name == "bart_machine_bcf"
        bcf_effects(m, X)
    elseif name == "bart_machine_count"
        predict(m, X; exposure = 1.0)
    elseif name in ("bart_machine_extended", "bart_machine_ordinal")
        extended_predictions(m, X)
    else
        predict(m, X)
    end
    curves = name in ("bart_machine_survival", "bart_machine_competing_risks")  # times x rows (x events), the times first in memory
    return [string(key) => (curves ? vec(r[key]) : by_row(r[key])) for key in WANTED[name] if haskey(r, key)]
end

const TEST = (:statistic, :p_value)

"Columns of the table of a check, and its other results"
columns(check, names, more...) = [[name => check.table[name] for name in names if haskey(check.table, name)]; [name => getproperty(check, name) for name in more if hasproperty(check, name)]]
permuted(t) = (; t.fit, t.permuted_fits, t.p_value)

"Pairs of the name of a result and its numbers, or a matrix (column by column), of an analysis function. The model and the refits have one thread, as R's"
function analysis(case, m, X, name, v)
    (y,), a = arguments_of(case)
    a[:num_threads] = 1  # refits of a classification have a chain per thread
    kind = (; (key => pop!(a, key) for key in (:target,) if haskey(a, key))...)
    fewer = filter(option -> first(option) != :num_trees, a)
    if name == "get_var_counts_over_chain"
        return [type => get_var_counts_over_chain(m; type) for type in (:splits, :trees)]
    elseif name == "get_var_props_over_chain"
        return [type => last.(get_var_props_over_chain(m; type)) for type in (:splits, :trees)]
    elseif name == "get_sigsqs"
        return ["sigsqs" => get_sigsqs(m)]
    elseif name == "bart_machine_convergence_diagnostics"
        d = bart_machine_convergence_diagnostics(m, X; num_rows = 5).results
        return [result => d[result] for result in (:rhat, :ess_bulk, :ess_tail, :geweke_z_max, :max_rhat)]
    elseif name == "check_assumption_homoskedasticity"
        return columns(check_assumption_homoskedasticity(m, X; num_permutations = 3, num_trees = 5, seed = 1, plot = false), TEST, :residuals)
    elseif name == "check_assumption_independence"
        return columns(check_assumption_independence(m; order = nrow(X):-1:1, num_permutations = 9, bart_permutations = 3, num_trees = 5, seed = 1), TEST)
    elseif name == "check_assumption_error_normality"
        return columns(check_assumption_error_normality(m; plot = false), TEST)
    elseif name == "check_calibration"
        return columns(check_calibration(m, X; k_folds = 2, num_bins = 5, seed = 1, plot = false), TEST, :folds, :pit, :p_hat)
    elseif name == "log_predictive_density"
        return columns(log_predictive_density(m, X; k_folds = 2, seed = 1), (:log_density, :se, :mean), :pointwise)
    elseif name == "check_posterior_predictive"
        t = check_posterior_predictive(m, X; statistics = ["mean", "variance", "min", "max"], num_draws = 20, seed = 1, plot = false)
        return columns(t, (:observed, :mean, :lower, :upper, :p_value), :replicated)
    elseif name == "check_systematic_error_regions"
        t = check_systematic_error_regions(m, X; num_sign_flips = 9, k_folds = 2, seed = 1, plot = false)
        return columns(t, (:n, :mean_error, :lower, :upper, :statistic, :p_value, :share_of_mse), :errors)
    elseif name == "check_extrapolation"
        return columns(check_extrapolation(m, X, case[:odd]; plot = false), (:dissimilarity, :flagged), :threshold)
    elseif name == "cov_importance_test"
        return pairs(permuted(cov_importance_test(X, y; covariates = v[1:1], num_permutations = 3, kind..., a...)))
    elseif name == "linearity_test"
        return pairs(permuted(linearity_test(X, y; num_permutations = 3, a...)))
    elseif name == "k_fold_cv"
        r = k_fold_cv(X, y; k_folds = 2, kind..., a...)
        errors = haskey(r, :rmse) ? ["rmse" => r.rmse, "L1_err" => r.L1] : ["brier_score" => r.brier_score, "log_loss" => r.log_loss]
        return ["predictions" => r.predictions; "folds" => r.folds .- 1; errors]  # from 1 in Julia
    elseif name == "investigate_var_importance"
        return ["mean" => investigate_var_importance(X, y; num_replicates = 2, num_trees = 5, kind..., fewer...).mean]
    elseif name == "interaction_investigator"
        return ["mean" => interaction_investigator(X, y; num_replicates = 2, num_trees = 5, kind..., fewer...).mean]
    elseif name == "var_selection_by_permute"
        return ["inclusion" => var_selection_by_permute(X, y; num_replicates = 2, num_permutations = 3, num_trees = 5, options = (; a...), kind...).inclusion]
    elseif name == "rmse_by_num_trees"
        return ["rmses" => rmse_by_num_trees(X, y; num_trees = [2, 5], num_replicates = 1, fewer...).rmse]
    elseif name == "pd_plot"
        return ["averages" => pd_plot(m, X, v[1], real_of.(v[2:end]); plot = false).averages]
    elseif name == "get_projection_weights"
        return ["weights" => get_projection_weights(m, X, case[:training])]
    elseif name == "tidy.bartMachine"
        return columns((; table = tidy(m)), (:inclusion_proportion, :count))
    elseif name == "glance.bartMachine"  # r_squared is R's r.squared
        return [replace(string(key), "r_squared" => "r.squared") => value for (key, value) in pairs(glance(m)) if key != :pred_type]
    elseif name == "bartMachineArr"
        return ["mean" => predict_bart_machine_arr(bart_machine_arr(X, y, 2; kind..., a...), case[:training])]
    end
    throw(KeyError(name))  # the runner does not know the analysis
end

function write_analysis(case, m, X, name, v)
    for (result, values) in analysis(case, m, X, name, v)
        say("fn:" * name, result, (Float64(coalesce(value, NaN)) for value in values)...)
    end
    return true
end

function attempt(action, what)
    try
        return action()
    catch e  # the package's own errors are ArgumentErrors and ErrorExceptions (one about an unknown argument is the runner's); a crash ends the process
        own = e isa Union{ArgumentError, ErrorException} && !startswith(e.msg, "there is no option")
        say(what, own ? "refused" : "error", own ? e.msg : sprint(showerror, e))
        return nothing
    end
end

function saved(m, what)
    path = tempname()
    try
        bart_machine_save(m, path)
        say(what, "sha256", bytes2hex(open(sha256, path)))
        return bart_machine_load(path)
    finally
        rm(path; force = true)
    end
end

function write_predictions(what, case, m, X)
    foreach(((name, values),) -> say(what, name, values...), predictions(case, m, X))
    return true
end

function run_case(case, X, analyses)
    say("case", case[:id], case[:dataset], case[:model])
    m = attempt(() -> fit_case(case, X, 2), "fit")
    if m !== nothing
        say("fit", "ok")
        for what in (:training, :odd)
            attempt(() -> write_predictions(what, case, m, case[what]), what)
        end
        if !haskey(case[:arguments], :factor_orders)  # no language can write a model with them
            loaded = attempt(() -> saved(m, "saved"), "saved")
            loaded === nothing || attempt(() -> write_predictions("loaded", case, loaded, case[:training]), "loaded")
            again = attempt(() -> fit_case(case, X, 1), "threads")
            again === nothing || attempt(() -> saved(again, "threads"), "threads")
        end
        m.num_threads = 1  # the functions of a model have no argument for it
        for (_, name, v...) in analyses
            attempt(() -> write_analysis(case, m, X, name, v), "fn:" * name)
        end
        ncol(X) > 1 && attempt(() -> predictions(case, m, case[:training][:, 2:end]), "lacking") !== nothing && say("lacking", "ok")
        attempt(() -> summary(m), "text") === nothing || say("text", "ok")
    end
    say("end")
end

function main()
    lines, at, tables = read_lines(joinpath(corpus, "cases.txt")), 1, Dict{String, DataFrame}()
    analyses = [String.(line) for line in read_lines(joinpath(corpus, "analyses.txt"))]
    while at <= length(lines)
        case, at = read_case(lines, at)
        parse(Int, case[:id]) < first_case && continue
        X = get!(() -> read_table(read_lines(joinpath(corpus, "data", case[:dataset] * ".txt")), 2)[1], tables, case[:dataset])
        run_case(case, X, filter(line -> line[1] == case[:id], analyses))
    end
    say("finished")
end

main()
