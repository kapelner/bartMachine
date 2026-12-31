//! What is done with many models of an ordinal response, and the partial dependence of one, against bindings/reference/ordinal (what R gives,
//! make_ordinal_reference.R): every number with `==`, whatever the number of threads. The data are those of bindings/reference/wrappers.

use bartmachine::*;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;
use std::process::Command;

const LEVELS: [&str; 3] = ["low", "mid", "high"];
const TALK: &str = "BARTMACHINE_TEST_TALK_ORDINAL";

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

struct Data {
    rows: Vec<[f64; 2]>,
    groups: Vec<String>,
    y: Vec<f64>,
}

impl Data {
    fn new() -> Self {
        let text = fs::read_to_string(folder("wrappers").join("data.csv")).unwrap();
        let lines: Vec<Vec<&str>> = text.lines().map(|line| line.split(',').collect()).collect();
        let column = |name: &str| {
            let j = lines[0].iter().position(|n| *n == name).unwrap();
            lines[1..].iter().map(|line| line[j].to_string()).collect::<Vec<String>>()
        };
        let numbers = |name: &str| column(name).iter().map(|v| v.parse().unwrap()).collect::<Vec<f64>>();
        let rows = numbers("x1").into_iter().zip(numbers("x2")).map(|(a, b)| [a, b]).collect();
        Data { rows, groups: column("g"), y: numbers("y") }
    }
    /// The first rows of the predictors
    fn first(&self, n: usize) -> Table<'static> {
        let pick = |j: usize| self.rows[..n].iter().map(|row| row[j]).collect::<Vec<f64>>();
        let groups: Vec<&str> = self.groups[..n].iter().map(String::as_str).collect();
        Table::new().numbers("x1", pick(0)).unwrap().numbers("x2", pick(1)).unwrap().factor("g", &groups).unwrap()
    }
    fn table(&self) -> Table<'static> {
        self.first(self.y.len())
    }
    fn labels(&self) -> Vec<&'static str> {
        self.y.iter().map(|&v| if v <= 0.8 { "low" } else if v <= 1.6 { "mid" } else { "high" }).collect()
    }
}

struct Expected {
    name: &'static str,
    values: HashMap<String, Vec<f64>>,
    compared: HashSet<String>,
}

impl Expected {
    fn new(name: &'static str) -> Self {
        let text = fs::read_to_string(folder("ordinal").join(format!("{name}.txt"))).unwrap();
        let line = |line: &str| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        };
        Expected { name, values: text.lines().map(line).collect(), compared: HashSet::new() }
    }
    fn same(&mut self, what: &str, got: &[f64]) {
        let want = &self.values[what];
        assert_eq!(want.len(), got.len(), "{} {what}", self.name);
        for (i, (a, b)) in want.iter().zip(got).enumerate() {
            assert!(a == b || (a.is_nan() && b.is_nan()), "{} {what}[{i}]: {b:?}, R {a:?}", self.name);
        }
        self.compared.insert(what.to_string());
    }
    /// Those of the results that the reference has
    fn same_results(&mut self, prefix: &str, results: &Results) {
        for array in results.iter() {
            let what = format!("{prefix}{}", array.name);
            if self.values.contains_key(&what) {
                self.same(&what, &array.values);
            }
        }
    }
    fn nothing_is_left(&self) {
        let left: Vec<_> = self.values.keys().filter(|what| !self.compared.contains(*what)).collect();
        assert!(left.is_empty(), "{}: {left:?} were not compared", self.name);
    }
}

fn small(num_threads: usize) -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).num_threads(num_threads)
}

fn additions(name: &str) -> ExtendedOptions {
    match name {
        "mixed" => ExtendedOptions::new().linear_covariates(["x2"]).random_intercepts("g"),
        "cloglog" => ExtendedOptions::new().ordinal_link(OrdinalLink::Cloglog),
        _ => ExtendedOptions::new(),
    }
}

/// The settings of the reference `cv`, `cv_more`, `random`, `halving`, `bayesopt`, `cv_flags` or `cv_random` (that of the messages)
fn tuning(name: &str, what: &str) -> CvOptions {
    let mut cv = CvOptions::new().num_trees_cvs([5, 10]).folds(Folds::KFolds(3));
    if name != "cloglog" {
        cv = cv.k_cvs([1.0, 2.0]);
    }
    if what == "cv_more" || what == "cv_random" {
        cv = cv.alpha_cvs([0.95, 0.5]).num_cuts_cvs([0, 20]);
    }
    match what {
        "cv_more" => cv.cv_chain_share(0.5).loss_function(Loss::Log),
        "cv_random" => cv.search(Search::Random).search_budget(3),
        "cv_flags" if name == "cloglog" => cv.sparse_cvs([true, false]),
        "cv_flags" => cv.sparse_cvs([true, false]).sample_k_cvs([false, true]),
        "random" => cv.search(Search::Random).search_budget(4),
        "halving" => cv.search(Search::Halving).search_budget(4),
        "bayesopt" => cv.search(Search::Bayesopt).search_budget(4),
        _ => cv,
    }
}

fn from_1(folds: &[i32]) -> Vec<f64> {
    folds.iter().map(|&f| f64::from(f) + 1.0).collect()
}

fn check(name: &'static str) {
    let (data, mut want, e) = (Data::new(), Expected::new(name), additions(name));
    let (x, y, nine) = (data.table(), data.labels(), data.first(9));

    for threads in [1, 2] {
        let r = small(threads).k_fold_cv_ordinal(&x, &y, &LEVELS, &e, &Grid::new(), &Folds::KFolds(3), Loss::Default).unwrap();
        want.same("k_fold.phat", r.probabilities[0].as_slice());
        want.same("k_fold.y_hat", &r.predicted[0].iter().map(|&k| k as f64).collect::<Vec<_>>());
        want.same("k_fold.folds", &from_1(&r.folds));
        want.same("k_fold.confusion_matrix", r.confusion_matrices[0].as_slice());
        want.same("k_fold.misclassification_error", &r.misclassification_error);
        want.same("k_fold.ranked_probability_score", &r.ranked_probability_score);
        want.same("k_fold.brier_score", &r.brier_score);
        want.same("k_fold.log_loss", &r.log_loss);
        assert_eq!((r.oos_error, r.best), (r.ranked_probability_score, Some(0)));
    }
    let r = small(2).k_fold_cv_ordinal(&x, &y, &LEVELS, &e, &Grid::new().num_trees([5, 10]), &Folds::KFolds(3), Loss::Log).unwrap();
    want.same("k_fold.phat", r.probabilities[1].as_slice());
    assert_eq!((r.points.len(), &r.oos_error), (2, &r.log_loss));

    for what in ["cv", "cv_more", "random", "halving", "bayesopt", "cv_flags"] {
        let fit = small(2).bart_machine_ordinal_cv(&x, &y, &LEVELS, &e, &tuning(name, what)).unwrap();
        assert_eq!(fit.model.classes(), LEVELS);
        want.same(&format!("{what}.prediction"), &fit.model.predict(&nine, 0.95, false).unwrap()["class_probs"].values);
        want.same(&format!("{what}.folds"), &from_1(&fit.folds));
        want.same_results(&format!("{what}."), &fit.cv_stats);
        assert_eq!(fit.cv_trials.is_none(), what.starts_with("cv"));
        if let Some(trials) = &fit.cv_trials {
            want.same_results(&format!("{what}.trial_"), trials);
        }
    }

    let stopped: &[&str] = if name == "mixed" { &["x1"] } else { &["x1", "x2"] };
    let mut tests: Vec<(&str, &[&str], usize, Option<f64>)> = vec![("x1", &["x1"], 5, None), ("all", &[], 5, None), ("stop", stopped, 19, Some(0.15))];
    if name == "mixed" {
        tests.extend([("linear", &["x2"][..], 5, None), ("groups", &["g"][..], 5, None)]);
    }
    for (what, covariates, num_permutations, stop_alpha) in tests {
        for threads in [1, 2] {
            let t = small(threads).cov_importance_test_ordinal(&x, &y, &LEVELS, &e, covariates, num_permutations, stop_alpha).unwrap();
            want.same(&format!("test_{what}.fit"), &[t.fit]);
            want.same(&format!("test_{what}.permuted_fits"), &t.permuted_fits);
            want.same(&format!("test_{what}.p_value"), &[t.p_value]);
            plot::cov_importance_test_ordinal(&t, "bartMachine test for covariate importance").unwrap();
        }
    }

    let model = small(2).bart_machine_ordinal(&x, &y, &LEVELS, &e).unwrap();
    let mut shown = vec![("pd", "x1")];
    if name == "mixed" {
        shown.push(("pd_linear", "x2"));
    }
    for (what, j) in shown {
        let values = want.values[&format!("{what}.values")].clone();
        let pd = model.pd_plot(&x, j, &values, 0.95, true).unwrap();
        assert_eq!(pd.averages.dims, [values.len(), 100, 3]);
        want.same(&format!("{what}.values"), &pd.values);
        want.same(&format!("{what}.averages"), &pd.averages.values);
        want.same(&format!("{what}.latent"), pd.latent.as_slice());
        assert!(pd.figure.is_some() && model.pd_plot(&x, j, &[0.5], 0.95, false).unwrap().figure.is_none());
    }
    assert!(model.pd_plot(&x, "g", &[0.5], 0.95, false).is_err());

    let features: &[&str] = if name == "mixed" { &["x1"] } else { &["x1", "x2", "g_a", "g_b", "g_c"] };
    for (what, count_type) in [("inclusion", CountType::Splits), ("inclusion_trees", CountType::Trees)] {
        let r = small(2).investigate_var_importance_ordinal(&x, &y, &LEVELS, &e, 3, 5, count_type).unwrap();
        assert_eq!(r.features, features);
        want.same(what, r.shares.as_slice());
    }
    let r = small(2).interaction_investigator_ordinal(&x, &y, &LEVELS, &e, 3, 5).unwrap();
    want.same("interactions.mean", r.mean.as_slice());
    want.same("interactions.sd", r.sd.as_slice());

    let as_numbers = |rules: [&[bool]; 3]| rules.concat().iter().map(|&c| f64::from(u8::from(c))).collect::<Vec<f64>>();
    let selection = Selection { num_replicates: 2, num_permutations: 19, num_trees: 5, ..Selection::default() };
    let s = small(2).var_selection_by_permute_ordinal(&x, &y, &LEVELS, &e, selection).unwrap();
    want.same("select.inclusion", &s.inclusion);
    want.same("select.chosen", &as_numbers([&s.local, &s.global_max, &s.global_se]));
    let selection = SelectionCv { folds: Folds::KFolds(3), num_replicates: 2, num_permutations: 19, num_trees: 5, num_trees_final: 10, ..SelectionCv::default() };
    let s = small(2).var_selection_by_permute_cv_ordinal(&x, &y, &LEVELS, &e, &selection).unwrap();
    want.same("selection.error_by_method", s.error_by_method.as_slice());
    want.same("selection.best_method", &[f64::from(s.best_method as i32)]);
    want.same("selection.important_vars_cv", &s.important_vars_cv.iter().map(|f| features.iter().position(|g| g == f).unwrap() as f64).collect::<Vec<_>>());
    want.nothing_is_left();
}

#[test]
fn plain() {
    check("plain");
}

#[test]
fn mixed() {
    check("mixed");
}

#[test]
fn cloglog() {
    check("cloglog");
}

#[test]
fn refusals_and_stopping() {
    let (data, e) = (Data::new(), ExtendedOptions::new());
    let (x, y) = (data.table(), data.labels());
    let options = Options::new().num_trees(5).num_burn_in(5).num_samples(10).num_chains(1).seed(1);
    let refused = |what: &str, message: String| assert!(message.contains(what), "{message}");
    let folds = Folds::KFolds(3);
    refused("nu and q", options.k_fold_cv_ordinal(&x, &y, &LEVELS, &e, &Grid::new().nu([3.0]), &folds, Loss::Default).unwrap_err().to_string());
    refused("not one of the levels", options.k_fold_cv_ordinal(&x, &y, &["low", "mid", "top"], &e, &Grid::new(), &folds, Loss::Default).unwrap_err().to_string());
    refused("rows", options.k_fold_cv_ordinal(&x, &y[1..], &LEVELS, &e, &Grid::new(), &folds, Loss::Default).unwrap_err().to_string());
    refused("k has no effect", options.bart_machine_ordinal_cv(&x, &y, &LEVELS, &additions("cloglog"), &CvOptions::new().k_cvs([1.0, 2.0])).unwrap_err().to_string());
    // the ranked probability score is for ordinal responses only
    let two: Vec<&str> = y.iter().map(|&l| if l == "low" { "low" } else { "more" }).collect();
    assert!(options.k_fold_cv_with(&x, Response::classes(&two).unwrap(), &Grid::new(), &folds, Loss::RankedProbability, 0.5).is_err());
    let other = options.bart_machine_extended(&x, &data.y, &additions("mixed")).unwrap();
    refused("ordinal", other.pd_plot(&x, "x1", &[0.5], 0.95, false).unwrap_err().to_string());

    let mut run = options.progress(|_| ControlFlow::Break(()));
    assert!(matches!(run.cov_importance_test_ordinal(&x, &y, &LEVELS, &e, &["x1"], 19, None), Err(Error::Interrupted)));
}

/// Not a test of its own: `what_verbose_tuning_prints` runs it in a process of its own, to read what it prints
#[test]
fn talk() {
    let Ok(what) = std::env::var(TALK) else { return };
    let (name, cv) = what.split_once('.').unwrap();
    let data = Data::new();
    println!("BEGIN");
    drop(small(2).verbose(true).bart_machine_ordinal_cv(&data.table(), &data.labels(), &LEVELS, &additions(name), &tuning(name, cv)).unwrap());
}

#[test]
fn what_verbose_tuning_prints() {
    let all = format!("\n{}", fs::read_to_string(folder("ordinal").join("messages.txt")).unwrap());
    for (what, text) in all.split("\n== ").skip(1).map(|part| part.split_once('\n').unwrap()) {
        let output = Command::new(std::env::current_exe().unwrap()).args(["--exact", "talk", "--nocapture"]).env(TALK, what).output().unwrap();
        assert!(output.status.success(), "{what}: {}", String::from_utf8_lossy(&output.stderr));
        let said = String::from_utf8(output.stdout).unwrap();
        let said: Vec<&str> = said.split_once("BEGIN\n").unwrap().1.lines().filter(|line| line.starts_with("  bartMachine CV")).collect();
        assert_eq!(said, text.lines().filter(|line| !line.is_empty()).collect::<Vec<_>>(), "{what}");
    }
}
