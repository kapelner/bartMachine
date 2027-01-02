//! The crash corpus in Rust: runs the cases and writes what the package makes of them (../../README.md has the format).
//!
//!     crash-corpus CORPUS_DIR RESULTS_FILE [FIRST_CASE]
use bartmachine::{
    bart_machine_load, predict_bart_machine_arr, AnyModel, AssumptionChecks, BcfOptions, CalibrationOptions, ConvergenceOptions, CountFamily, CountType, CvOptions, Error,
    ExtendedOptions, ExtrapolationOptions, Folds, Grid, HomoskedasticityOptions, IndependenceOptions, LogPredictiveDensityOptions, Matrix, Model, MulticlassMethod, MulticlassOptions,
    NormalityOptions, Options, OrdinalLink, PermutationTest, PosteriorPredictiveOptions, Response, ResponseTransform, Results, Selection, SystematicErrorRegionsOptions, Table,
    VarianceEstimate, WrapperModel, WrapperOptions,
};
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::fs::{read_to_string, File, OpenOptions};
use std::io::Write;
use std::panic::{catch_unwind, AssertUnwindSafe};

enum Column {
    Number(String, Vec<f64>),
    Factor(String, Vec<String>, Vec<i32>),
}
type Columns = Vec<Column>;
type Predictions = Vec<(&'static str, Vec<f64>)>;

#[derive(Default)]
struct Case {
    id: i64,
    data_set: String,
    model: String,
    function: String,
    arguments: HashMap<String, Vec<String>>,
    groups: HashMap<String, Vec<Vec<String>>>,
    levels: Vec<String>,
    labels: Vec<String>,
    rows: Vec<usize>,
    training: Columns,
    odd: Columns,
}

fn parsed<T: std::str::FromStr>(values: &[String]) -> Vec<T> {
    values.iter().map(|v| v.parse().unwrap_or_else(|_| panic!("the corpus has the number {v:?}"))).collect()
}

fn read(path: &str) -> Vec<Vec<String>> {
    let text = read_to_string(path).unwrap_or_else(|e| panic!("{path}: {e}"));
    text.strip_suffix('\n').unwrap_or(&text).split('\n').map(|line| line.split('\t').map(String::from).collect()).collect()
}

/// The columns from the line after the head, until a line that is none
fn read_columns(lines: &[Vec<String>], at: &mut usize) -> Columns {
    let mut columns = Columns::new();
    while let [kind, name, values @ ..] = &lines[*at][..] {
        columns.push(match kind.as_str() {
            "number" => Column::Number(name.clone(), parsed(values)), // NaN is a missing value
            "factor" => {
                let k = 1 + values[0].parse::<usize>().unwrap();
                Column::Factor(name.clone(), values[1..k].to_vec(), parsed(&values[k..]))
            }
            _ => break,
        });
        *at += 1;
    }
    columns
}

fn read_cases(path: &str) -> Vec<Case> {
    let lines = read(path);
    let (mut cases, mut at) = (Vec::new(), 0);
    while at < lines.len() {
        let head = &lines[at];
        let mut case = Case { id: head[1].parse().unwrap(), data_set: head[2].clone(), model: head[3].clone(), function: head[4].clone(), ..Case::default() };
        at += 1;
        while lines[at][0] != "end" {
            let line = &lines[at];
            at += 1;
            match line[0].as_str() {
                "training" => case.training = read_columns(&lines, &mut at),
                "odd" => case.odd = read_columns(&lines, &mut at),
                "rows" => case.rows = parsed(&line[1..]),
                "events" | "groups" => {
                    let n: usize = line[2].parse().unwrap();
                    case.groups.insert(line[1].clone(), lines[at..at + n].iter().map(|l| l[1..].to_vec()).collect());
                    at += n;
                }
                "classes" => {
                    let k = 3 + line[2].parse::<usize>().unwrap();
                    case.levels = line[3..k].to_vec();
                    case.labels = parsed::<usize>(&line[k..]).iter().map(|&c| case.levels[c].clone()).collect();
                }
                _ => {
                    case.arguments.insert(line[1].clone(), line[2..].to_vec());
                }
            }
        }
        at += 1;
        cases.push(case);
    }
    cases
}

fn table(columns: &[Column]) -> Result<Table<'_>, Error> {
    columns.iter().try_fold(Table::new(), |table, column| match column {
        Column::Number(name, values) => table.numbers(name, values),
        Column::Factor(name, levels, codes) => table.factor_codes(name, codes.clone(), levels),
    })
}

/// The arguments of a case in the forms of the package
struct Settings {
    o: Options,
    extended: ExtendedOptions,
    multiclass: MulticlassOptions,
    wrapper: WrapperOptions,
    bcf: BcfOptions,
    cv: CvOptions,
    y: Vec<f64>,
    treatment: Vec<f64>,
    time: Vec<f64>,
    end_time: Vec<f64>,
    event: Vec<i32>,
}

impl Settings {
    /// R predicts the probability of the first level
    fn response<'a>(&'a self, case: &'a Case) -> Result<Response<'a>, Error> {
        if case.labels.is_empty() { Ok(Response::from(&self.y)) } else { Response::target_class(&case.labels, &case.levels[0]) }
    }
}

fn settings(case: &Case, num_threads: usize) -> Result<Settings, Error> {
    let mut o = if case.function == "bart_machine_bcf" { Options::for_bcf() } else { Options::new() }.num_threads(num_threads);
    let (mut extended, mut multiclass, mut wrapper, mut bcf, mut cv) =
        (ExtendedOptions::new(), MulticlassOptions::new(), WrapperOptions::new(), BcfOptions::new(), CvOptions::new());
    let (mut y, mut treatment, mut time, mut end_time, mut event) = (Vec::new(), Vec::new(), Vec::new(), Vec::new(), Vec::new());
    for (name, v) in &case.arguments {
        let numbers = || parsed::<f64>(v);
        // a number that the type of an option does not have, which no program could give, counts as refused
        let typed = |type_name: &str| Error::Invalid(format!("{name} = {} is no {type_name}", v[0]));
        let size = || v[0].parse::<usize>().map_err(|_| typed("usize"));
        let flag = || v[0] == "1";
        match name.as_str() {
            "y" => y = numbers(),
            "treatment" => treatment = numbers(),
            "time" => time = numbers(),
            "end_time" => end_time = numbers(),
            "event" => event = parsed(v),
            "num_trees" => o = o.num_trees(size()?),
            "num_burn_in" => o = o.num_burn_in(size()?),
            "num_samples" => o = o.num_samples(size()?),
            "num_chains" => o = o.num_chains(size()?),
            "num_cuts" => o = o.num_cuts(size()?),
            "num_warm_start" => o = o.num_warm_start(size()?),
            "factor_orders" => o = o.factor_orders(size()?),
            "thin" => o = o.thin(size()?),
            "seed" => o = o.seed(v[0].parse().map_err(|_| typed("i32"))?),
            "alpha" => o = o.alpha(numbers()[0]),
            "beta" => o = o.beta(numbers()[0]),
            "k" => o = o.k(numbers()[0]),
            "q" => o = o.q(numbers()[0]),
            "nu" => o = o.nu(numbers()[0]),
            "sig_sq_est" => o = o.sig_sq_est(numbers()[0]),
            "mh_prob_steps" => o = o.mh_prob_steps(numbers().try_into().expect("3 numbers")),
            "cov_prior_vec" => o = o.cov_prior_vec(numbers()),
            "keep_leaf_y_avg" => o = o.keep_leaf_y_avg(flag()),
            "quantile" => o = o.quantile(numbers()[0]),
            "change_any_node" => o = o.change_any_node(flag()),
            "dispersed_starts" => o = o.dispersed_starts(flag()),
            "missing_indicators" => o = o.missing_indicators(flag()),
            "nonparametric_errors" => o = o.nonparametric_errors(flag()),
            "sample_k" => o = o.sample_k(flag()),
            "sparse" => o = o.sparse(flag()),
            "use_missing_data" => o = o.use_missing_data(flag()),
            "s_sq_y" if v[0] == "var" => o = o.s_sq_y(VarianceEstimate::Variance),
            "s_sq_y" if v[0] == "mse_df" => o = o.s_sq_y(VarianceEstimate::OlsDf),
            "s_sq_y" if v[0] == "mse" => o = o.s_sq_y(VarianceEstimate::Ols),
            "response_transform" if v[0] == "log" => o = o.response_transform(ResponseTransform::Log),
            "censored" => extended = extended.censored(v.iter().map(|c| c == "1").collect::<Vec<_>>()),
            "heteroskedastic" => extended = extended.heteroskedastic(flag()),
            "num_variance_trees" => extended = extended.num_variance_trees(size()?),
            "variance_prior_sd" => extended = extended.variance_prior_sd(numbers()[0]),
            "linear_covariates" => extended = extended.linear_covariates(v),
            "random_intercepts" => extended = extended.random_intercepts(&v[0]),
            "ordinal_link" if v[0] == "cloglog" => extended = extended.ordinal_link(OrdinalLink::Cloglog),
            "ordinal_link" if v[0] == "probit" => extended = extended.ordinal_link(OrdinalLink::Probit),
            "multiclass_method" => {
                multiclass = multiclass.multiclass_method(match v[0].as_str() {
                    "sequential" => MulticlassMethod::Sequential,
                    "probit_independent" => MulticlassMethod::ProbitIndependent,
                    "probit" => MulticlassMethod::Probit,
                    "logit" => MulticlassMethod::Logit,
                    other => panic!("the corpus has the method {other}"),
                })
            }
            "family" if v[0] == "negative_binomial" => wrapper = wrapper.family(CountFamily::NegativeBinomial),
            "family" if v[0] == "poisson" => wrapper = wrapper.family(CountFamily::Poisson),
            "prior_sd" => wrapper = wrapper.prior_sd(numbers()[0]),
            "dispersion_prior" => wrapper = wrapper.dispersion_prior(numbers().try_into().expect("2 numbers")),
            "log_transform" => wrapper = wrapper.log_transform(flag()),
            "conf_level" => (wrapper, bcf) = (wrapper.conf_level(numbers()[0]), bcf.conf_level(numbers()[0])),
            "num_time_points" => wrapper = wrapper.num_time_points(size()?),
            "exposure" => wrapper = wrapper.exposure(numbers()),
            "num_effect_trees" => bcf = bcf.num_effect_trees(size()?),
            "effect_alpha" => bcf = bcf.effect_alpha(numbers()[0]),
            "effect_beta" => bcf = bcf.effect_beta(numbers()[0]),
            "effect_k" => bcf = bcf.effect_k(numbers()[0]),
            "impute" => bcf = bcf.impute(flag()),
            "num_trees_cvs" => cv = cv.num_trees_cvs(v.iter().map(|n| n.parse::<usize>().map_err(|_| typed("usize"))).collect::<Result<Vec<_>, _>>()?),
            "k_cvs" => cv = cv.k_cvs(numbers()),
            "nu_cvs" => cv = cv.nu_q_cvs([(numbers()[0], parsed(&case.arguments["q_cvs"])[0])]),
            "q_cvs" => {} // with nu_cvs
            "folds_vec" => cv = cv.folds(Folds::FoldsVec(parsed(v))),
            other => panic!("the corpus has the argument {other} = {v:?}"),
        }
    }
    if let Some(groups) = case.groups.get("interaction_constraints") {
        o = o.interaction_constraints(groups);
    }
    Ok(Settings { o, extended, multiclass, wrapper, bcf, cv, y, treatment, time, end_time, event })
}

fn fit(case: &Case, x: &[Column], num_threads: usize) -> Result<AnyModel, Error> {
    let (x, s) = (table(x)?, settings(case, num_threads)?);
    Ok(match case.function.as_str() {
        "bart_machine" => AnyModel::Plain(s.o.bart_machine(&x, s.response(case)?)?),
        "bart_machine_cv" => AnyModel::Plain(s.o.bart_machine_cv(&x, s.response(case)?, &s.cv)?.model),
        "bart_machine_extended" => AnyModel::Extended(s.o.bart_machine_extended(&x, s.response(case)?, &s.extended)?),
        "bart_machine_ordinal" => AnyModel::Extended(s.o.bart_machine_ordinal(&x, &case.labels, &case.levels, &s.extended)?),
        "bart_machine_multiclass" => AnyModel::Multiclass(s.o.bart_machine_multiclass(&x, &case.labels, &s.multiclass)?),
        "bart_machine_bcf" => AnyModel::Bcf(s.o.bart_machine_bcf(&x, &s.treatment, &s.y, &s.bcf)?),
        "bart_machine_causal" => AnyModel::Wrapper(s.o.bart_machine_causal(&x, &s.treatment, &s.y, &s.wrapper)?),
        "bart_machine_survival" => AnyModel::Wrapper(s.o.bart_machine_survival(&x, &s.time, &s.event, &s.wrapper)?),
        "bart_machine_competing_risks" => AnyModel::Wrapper(s.o.bart_machine_competing_risks(&x, &s.time, &s.event, &s.wrapper)?),
        "bart_machine_recurrent" => AnyModel::Wrapper(s.o.bart_machine_recurrent(&x, &event_times(case), &s.end_time, &s.wrapper)?),
        "bart_machine_hurdle" => AnyModel::Wrapper(s.o.bart_machine_hurdle(&x, &s.y, &s.wrapper)?),
        "bart_machine_count" => AnyModel::Wrapper(s.o.bart_machine_count(&x, &s.y, &s.wrapper)?),
        other => panic!("the corpus has the function {other}"),
    })
}

fn event_times(case: &Case) -> Vec<Vec<f64>> {
    case.groups["event_times"].iter().map(|times| parsed(times)).collect()
}

/// Those of the results that there are. Their first dimension is the fastest: the times of the survival curves, as wanted, and the rows of `class_probs`.
fn picked(results: Results, names: &[&'static str]) -> Predictions {
    let by_row = |name: &str| {
        let m = results[name].to_matrix();
        (0..m.num_rows()).flat_map(|i| m.row(i).copied().collect::<Vec<_>>()).collect()
    };
    names
        .iter()
        .filter(|name| results.get(name).is_some())
        .map(|&name| (name, if name == "class_probs" { by_row(name) } else { results[name].values.clone() }))
        .collect()
}

fn predictions(case: &Case, model: &AnyModel, x: &[Column]) -> Result<Predictions, Error> {
    let x = table(x)?;
    Ok(match model {
        AnyModel::Plain(m) => {
            let credible = m.calc_credible_intervals(&x, 0.95)?;
            let mut r = vec![("mean", m.predict(&x)?), ("lower", credible.iter().map(|i| i.lower).collect()), ("upper", credible.iter().map(|i| i.upper).collect())];
            if !m.is_classification() {
                let prediction = m.calc_prediction_intervals(&x, 0.95, None)?;
                r.push(("prediction_lower", prediction.iter().map(|i| i.lower).collect()));
                r.push(("prediction_upper", prediction.iter().map(|i| i.upper).collect()));
            }
            r
        }
        AnyModel::Multiclass(m) => {
            let p = m.predict(&x)?;
            vec![("mean", (0..p.num_rows()).flat_map(|i| p.row(i).copied().collect::<Vec<_>>()).collect())]
        }
        AnyModel::Extended(m) if case.function == "bart_machine_ordinal" => picked(m.predict(&x, 0.95, false)?, &["class_probs"]),
        AnyModel::Extended(m) => picked(m.predict(&x, 0.95, false)?, &["mean", "lower", "upper", "prediction_lower", "prediction_upper"]),
        AnyModel::Bcf(m) => picked(m.bcf_effects(&x, None, 0.95)?, &["cate_mean", "cate_lower", "cate_upper"]),
        AnyModel::Wrapper(m) => wrapper_predictions(case, m, &x)?,
        _ => panic!("another kind of model"),
    })
}

fn wrapper_predictions(case: &Case, m: &WrapperModel, x: &Table<'_>) -> Result<Predictions, Error> {
    let level = case.arguments.get("conf_level").map_or(0.95, |v| parsed(v)[0]); // as R: that of the fit
    Ok(match case.function.as_str() {
        "bart_machine_causal" => picked(m.predict_causal(x, None, level)?, &["cate_mean", "mu_0", "mu_1"]),
        "bart_machine_survival" => picked(m.predict_survival(x, None, level)?, &["survival_mean", "survival_lower", "survival_upper"]),
        "bart_machine_competing_risks" => picked(m.predict_survival(x, None, level)?, &["survival_mean", "incidence_mean"]),
        "bart_machine_recurrent" => {
            let (histories, ends) = (event_times(case), parsed::<f64>(&case.arguments["end_time"]));
            let histories: Vec<_> = case.rows.iter().map(|&i| histories[i].clone()).collect();
            let ends: Vec<_> = case.rows.iter().map(|&i| ends[i]).collect();
            picked(m.predict_recurrent(x, &histories, &ends, level)?, &["expected_mean"])
        }
        "bart_machine_hurdle" => picked(m.predict_hurdle(x, level, None, false)?, &["mean", "lower", "upper", "pi_lower", "pi_upper"]),
        _ => picked(m.predict_count(x, Some(&[1.0]), level, false)?, &["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"]),
    })
}

fn floats(values: &[usize]) -> Vec<f64> {
    values.iter().map(|&v| v as f64).collect()
}

fn tested(checks: &AssumptionChecks) -> Predictions {
    vec![("statistic", checks.tests.iter().map(|t| t.statistic).collect()), ("p_value", checks.tests.iter().map(|t| t.p_value).collect())]
}

fn permuted(t: PermutationTest) -> Predictions {
    vec![("fit", vec![t.fit]), ("permuted_fits", t.permuted_fits), ("p_value", vec![t.p_value])]
}

/// The results of an analysis function, a matrix column by column. The model has one thread, as R's: refits of a classification have a chain per thread.
fn analysis(case: &Case, m: &Model, x: &[Column], name: &str, values: &[String]) -> Result<Predictions, Error> {
    let (x, s) = (&table(x)?, settings(case, 1)?);
    let (o, y) = (&s.o, || s.response(case));
    let counts = |m: Matrix<i32>| m.as_slice().iter().map(|&v| f64::from(v)).collect::<Vec<_>>();
    let shares = |v: Vec<(String, f64)>| v.into_iter().map(|(_, share)| share).collect::<Vec<_>>();
    Ok(match name {
        "get_var_counts_over_chain" => {
            vec![("splits", counts(m.get_var_counts_over_chain(CountType::Splits)?)), ("trees", counts(m.get_var_counts_over_chain(CountType::Trees)?))]
        }
        "get_var_props_over_chain" => {
            vec![("splits", shares(m.get_var_props_over_chain(CountType::Splits)?)), ("trees", shares(m.get_var_props_over_chain(CountType::Trees)?))]
        }
        "get_sigsqs" => vec![("sigsqs", m.get_sigsqs()?)],
        "bart_machine_convergence_diagnostics" => {
            let d = m.bart_machine_convergence_diagnostics(Some(x), &ConvergenceOptions::new().num_rows(5))?;
            picked(d.results().clone(), &["rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat"])
        }
        "check_assumption_homoskedasticity" => {
            let t = m.check_assumption_homoskedasticity(x, &HomoskedasticityOptions::new().num_permutations(3).num_trees(5).seed(1).plot(false))?;
            [tested(&t), vec![("residuals", t.residuals)]].concat()
        }
        "check_assumption_independence" => {
            let order: Vec<f64> = (1..=m.num_rows()).rev().map(|i| i as f64).collect();
            let options = IndependenceOptions::new().order(order).num_permutations(9).bart_permutations(3).num_trees(5).seed(1);
            tested(&m.check_assumption_independence(&options)?)
        }
        "check_assumption_error_normality" => tested(&m.check_assumption_error_normality(&NormalityOptions::new().plot(false))?),
        "check_calibration" => {
            let t = m.check_calibration(x, &CalibrationOptions::new().k_folds(2).num_bins(5).seed(1).plot(false))?;
            let p_hat = t.p_hat.into_vec();
            vec![("statistic", t.table.statistic), ("p_value", t.table.p_value), ("folds", floats(&t.folds)), ("pit", t.pit), ("p_hat", p_hat)]
        }
        "log_predictive_density" => {
            let t = m.log_predictive_density(x, &LogPredictiveDensityOptions::new().k_folds(2).seed(1))?;
            vec![("log_density", t.table.log_density), ("se", t.table.se), ("mean", t.table.mean), ("pointwise", t.pointwise)]
        }
        "check_posterior_predictive" => {
            let options = PosteriorPredictiveOptions::new().statistics(["mean", "variance", "min", "max"]).num_draws(20).seed(1).plot(false);
            let check = m.check_posterior_predictive(x, &options)?;
            let (t, replicated) = (check.table, check.replicated.into_vec());
            vec![("observed", t.observed), ("mean", t.mean), ("lower", t.lower), ("upper", t.upper), ("p_value", t.p_value), ("replicated", replicated)]
        }
        "check_systematic_error_regions" => {
            let check = m.check_systematic_error_regions(x, &SystematicErrorRegionsOptions::new().num_sign_flips(9).k_folds(2).seed(1).plot(false))?;
            let (t, errors) = (check.table, check.errors);
            vec![
                ("n", floats(&t.n)), ("mean_error", t.mean_error), ("lower", t.lower), ("upper", t.upper), ("statistic", t.statistic), ("p_value", t.p_value),
                ("share_of_mse", t.share_of_mse), ("errors", errors),
            ]
        }
        "check_extrapolation" => {
            let t = m.check_extrapolation(x, &table(&case.odd)?, &ExtrapolationOptions::new().plot(false))?;
            let flagged = t.table.flagged.iter().map(|f| f.map_or(f64::NAN, f64::from)).collect();
            vec![("dissimilarity", t.table.dissimilarity), ("flagged", flagged), ("threshold", vec![t.threshold])]
        }
        "cov_importance_test" => permuted(o.cov_importance_test(x, y()?, &[&values[0]], 3, None)?),
        "linearity_test" => permuted(o.linearity_test(x, &s.y, 3, None)?),
        "k_fold_cv" => {
            let r = o.k_fold_cv(x, y()?, &Grid::new(), &Folds::KFolds(2))?;
            let mut p = vec![("predictions", r.predictions.into_vec()), ("folds", r.folds.iter().map(|&f| f64::from(f)).collect())];
            p.extend(r.regression_errors.iter().flat_map(|e| [("rmse", vec![e.rmse]), ("L1_err", vec![e.l1])]));
            p.extend(r.classification_errors.iter().flat_map(|e| [("brier_score", vec![e.brier_score]), ("log_loss", vec![e.log_loss])]));
            p
        }
        "investigate_var_importance" => vec![("mean", o.investigate_var_importance(x, y()?, 2, 5, CountType::Splits)?.mean())],
        "interaction_investigator" => vec![("mean", o.interaction_investigator(x, y()?, 2, 5)?.mean.into_vec())],
        "var_selection_by_permute" => {
            let selection = Selection { num_replicates: 2, num_permutations: 3, num_trees: 5, ..Selection::default() };
            vec![("inclusion", o.var_selection_by_permute(x, y()?, selection)?.inclusion)]
        }
        "rmse_by_num_trees" => vec![("rmses", o.rmse_by_num_trees(x, y()?, &[2, 5], 1, Some(0.3))?.rmse.into_vec())],
        "pd_plot" => vec![("averages", m.pd_plot(x, &values[0], &parsed::<f64>(&values[1..]), 0.95, false)?.averages.into_vec())],
        "get_projection_weights" => vec![("weights", m.get_projection_weights(x, None, Some(&table(&case.training)?))?.into_vec())],
        "tidy.bartMachine" => {
            let t = m.tidy(CountType::Splits)?;
            vec![("inclusion_proportion", t.iter().map(|f| f.inclusion_proportion).collect()), ("count", t.iter().map(|f| f.count as f64).collect())]
        }
        "glance.bartMachine" => {
            let g = m.glance()?;
            let known = |v: Option<f64>| vec![v.unwrap_or(f64::NAN)];
            let mut p = vec![
                ("nobs", known(g.nobs.map(|n| n as f64))), ("num_predictors", floats(&[g.num_predictors])), ("num_trees", floats(&[g.num_trees])),
                ("num_samples", floats(&[g.num_samples])), ("num_chains", floats(&[g.num_chains])), ("rhat", known(g.rhat)),
            ];
            if m.is_classification() {
                p.push(("misclassification_error", known(g.misclassification_error)));
            } else {
                p.extend([("sigma", known(g.sigma)), ("rmse", known(g.rmse)), ("r.squared", known(g.r_squared))]);
            }
            p
        }
        "bartMachineArr" => {
            let models = o.bart_machine_arr(x, y()?, 2)?;
            vec![("mean", predict_bart_machine_arr(&models.iter().collect::<Vec<_>>(), &table(&case.training)?)?)]
        }
        other => panic!("the runner does not know the analysis {other}"),
    })
}

fn summary(model: &AnyModel) -> Result<String, Error> {
    match model {
        AnyModel::Plain(m) => m.summary(),
        AnyModel::Wrapper(m) => m.summary(),
        AnyModel::Multiclass(m) => m.summary(),
        AnyModel::Extended(m) => m.summary(),
        AnyModel::Bcf(m) => m.summary(),
        _ => panic!("another kind of model"),
    }
}

fn save(model: &AnyModel, path: &str) -> Result<String, Error> {
    match model {
        AnyModel::Plain(m) => m.bart_machine_save(path)?,
        AnyModel::Wrapper(m) => m.bart_machine_save(path)?,
        AnyModel::Multiclass(m) => m.bart_machine_save(path)?,
        AnyModel::Extended(m) => m.bart_machine_save(path)?,
        AnyModel::Bcf(m) => m.bart_machine_save(path)?,
        _ => panic!("another kind of model"),
    }
    Ok(Sha256::digest(std::fs::read(path)?).iter().map(|b| format!("{b:02x}")).collect())
}

struct Out(File);

impl Out {
    fn say(&mut self, fields: &[&str]) {
        let line: Vec<_> = fields.iter().map(|f| f.replace(['\t', '\n', '\r'], " ")).collect();
        self.0.write_all((line.join("\t") + "\n").as_bytes()).unwrap(); // unbuffered: a crash must not lose what came before it
    }

    /// `refused`: the package's own errors; `error`: a panic
    fn attempt<T>(&mut self, what: &str, action: impl FnOnce() -> Result<T, Error>) -> Option<T> {
        match catch_unwind(AssertUnwindSafe(action)) {
            Ok(Ok(result)) => return Some(result),
            Ok(Err(e)) => self.say(&[what, "refused", &e.to_string()]),
            Err(panic) => {
                let text = panic.downcast_ref::<String>().map(String::as_str).or(panic.downcast_ref::<&str>().copied()).unwrap_or("");
                self.say(&[what, "error", &format!("panicked: {text}")]);
            }
        }
        None
    }

    fn predictions(&mut self, what: &str, case: &Case, model: &AnyModel, x: &[Column]) {
        self.results(what, || predictions(case, model, x));
    }

    fn results(&mut self, what: &str, results: impl FnOnce() -> Result<Predictions, Error>) {
        for (name, values) in self.attempt(what, results).unwrap_or_default().into_iter().filter(|(_, values)| !values.is_empty()) {
            let numbers: Vec<String> = values.iter().map(|v| format!("{v:?}").replace("inf", "Inf")).collect(); // the shortest form, and NaN
            self.say(&[&[what, name][..], &numbers.iter().map(String::as_str).collect::<Vec<_>>()].concat());
        }
    }
}

fn main() {
    let arguments: Vec<String> = std::env::args().collect();
    let (corpus, results) = (&arguments[1], &arguments[2]);
    let first: i64 = arguments.get(3).map_or(0, |a| a.parse().unwrap());
    let mut out = Out(OpenOptions::new().append(true).create(true).open(results).unwrap());
    let file = std::env::temp_dir().join(format!("crash-corpus-{}.bart", std::process::id()));
    let file = file.to_str().unwrap();
    let analyses = read(&format!("{corpus}/analyses.txt"));
    for case in read_cases(&format!("{corpus}/cases.txt")).iter().filter(|c| c.id >= first) {
        out.say(&["case", &case.id.to_string(), &case.data_set, &case.model]);
        let x = read_columns(&read(&format!("{corpus}/data/{}.txt", case.data_set)), &mut 1);
        if let Some(mut model) = out.attempt("fit", || fit(case, &x, 2)) {
            out.say(&["fit", "ok"]);
            out.predictions("training", case, &model, &case.training);
            out.predictions("odd", case, &model, &case.odd);
            if !case.arguments.contains_key("factor_orders") {
                if let Some(hash) = out.attempt("saved", || save(&model, file)) {
                    out.say(&["saved", "sha256", &hash]);
                    if let Some(loaded) = out.attempt("loaded", || bart_machine_load(file)) {
                        out.predictions("loaded", case, &loaded, &case.training);
                    }
                }
                if let Some(hash) = out.attempt("threads", || save(&fit(case, &x, 1)?, file)) {
                    out.say(&["threads", "sha256", &hash]);
                }
            }
            if let AnyModel::Plain(m) = &mut model {
                m.set_num_threads(1);
                for f in analyses.iter().filter(|f| f[0] == case.id.to_string()) {
                    out.results(&format!("fn:{}", f[1]), || analysis(case, m, &x, &f[1], &f[2..]));
                }
            }
            if x.len() > 1 && out.attempt("lacking", || predictions(case, &model, &case.training[1..])).is_some() {
                out.say(&["lacking", "ok"]);
            }
            if out.attempt("text", || summary(&model)).is_some() {
                out.say(&["text", "ok"]);
            }
        }
        out.say(&["end"]);
    }
    let _ = std::fs::remove_file(file);
    out.say(&["finished"]);
}
