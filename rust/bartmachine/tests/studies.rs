//! Messages and warnings, cross-validation, the search for hyperparameters, tree counts, split probabilities and the diagnostics of multiclass models,
//! against bindings/reference/studies (what R gives: make_studies_reference.R): numbers with `==`, scaled_weights to 1e-10, texts line for line

use bartmachine::*;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;
use std::process::Command;

const THREADS: usize = 2;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

/// What R gives for one kind of model, and which of it was compared
struct Expected {
    kind: &'static str,
    values: HashMap<String, Vec<f64>>,
    compared: HashSet<String>,
}

impl Expected {
    fn new(kind: &'static str) -> Self {
        let text = fs::read_to_string(folder("studies").join(format!("{kind}.txt"))).unwrap();
        let line = |line: &str| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        };
        Expected { kind, values: text.lines().map(line).collect(), compared: HashSet::new() }
    }
    /// The names that start with the prefix and a point, without them
    fn names(&self, prefix: &str) -> Vec<String> {
        self.values.keys().filter_map(|name| name.strip_prefix(prefix)?.strip_prefix('.').map(String::from)).collect()
    }
    fn near(&mut self, name: &str, got: &[f64], tolerance: f64) {
        let want = self.values.get(name).unwrap_or_else(|| panic!("{} has no {name}", self.kind));
        assert_eq!(want.len(), got.len(), "{} {name}", self.kind);
        for (i, (a, b)) in want.iter().zip(got).enumerate() {
            assert!(a == b || (a.is_nan() && b.is_nan()) || (a - b).abs() <= tolerance * a.abs(), "{} {name}[{i}]: {b:?}, R {a:?}", self.kind);
        }
        self.compared.insert(name.to_string());
    }
    fn same(&mut self, name: &str, got: &[f64]) {
        self.near(name, got, 0.0);
    }
    fn same_cv<M>(&mut self, name: &str, fit: &CvFit<M>, prediction: &[f64]) {
        for what in self.names(name) {
            let full = format!("{name}.{what}");
            match what.as_str() {
                "folds" => self.same(&full, &from_1(&fit.folds)),
                "prediction" => self.same(&full, prediction),
                _ => match what.strip_prefix("trial_") {
                    Some(trial) => self.same(&full, &fit.cv_trials.as_ref().unwrap()[trial].values),
                    None => self.same(&full, &fit.cv_stats[what.as_str()].values),
                },
            }
        }
    }
    fn nothing_is_left(&self) {
        let left: Vec<_> = self.values.keys().filter(|name| !self.compared.contains(*name)).collect();
        assert!(left.is_empty(), "{}: {left:?} were not compared", self.kind);
    }
}

fn from_1(folds: &[i32]) -> Vec<f64> {
    folds.iter().map(|&f| f64::from(f) + 1.0).collect()
}

/// The texts of messages.txt by name, without the last end of line
fn texts() -> HashMap<String, String> {
    let all = fs::read_to_string(folder("studies").join("messages.txt")).unwrap();
    let mut texts: HashMap<String, String> = HashMap::new();
    let mut name = String::new();
    for line in all.lines() {
        if let Some(n) = line.strip_prefix("== ") {
            name = n.to_string();
            texts.insert(name.clone(), String::new());
        } else {
            let text = texts.get_mut(&name).unwrap();
            if !text.is_empty() {
                text.push('\n');
            }
            text.push_str(line);
        }
    }
    texts
}

struct Case {
    kind: &'static str,
    columns: HashMap<String, Vec<String>>,
}

impl Case {
    fn new(kind: &'static str) -> Self {
        let text = fs::read_to_string(folder(kind).join("data.csv")).unwrap();
        let mut lines = text.lines();
        let names: Vec<&str> = lines.next().unwrap().split(',').collect();
        let mut columns: HashMap<String, Vec<String>> = names.iter().map(|n| (n.to_string(), Vec::new())).collect();
        for line in lines {
            for (name, field) in names.iter().zip(line.split(',')) {
                columns.get_mut(*name).unwrap().push(field.to_string());
            }
        }
        Case { kind, columns }
    }
    fn regression(&self) -> bool {
        self.kind == "regression"
    }
    fn rows(&self) -> usize {
        self.columns["y"].len()
    }
    fn numbers(&self, name: &str, rows: usize) -> Vec<f64> {
        self.columns[name][..rows].iter().map(|v| if v.is_empty() { f64::NAN } else { v.parse().unwrap() }).collect()
    }
    fn table(&self, rows: usize) -> Table<'static> {
        let factor = if self.kind == "multiclass" { "g" } else { "group" };
        let levels: Vec<Option<&String>> = self.columns[factor][..rows].iter().map(|v| Some(v).filter(|v| !v.is_empty())).collect();
        let table = Table::new().numbers("x1", self.numbers("x1", rows)).unwrap().numbers("x2", self.numbers("x2", rows)).unwrap();
        table.factor_with_missing(factor, &levels).unwrap()
    }
    fn response(&self) -> Response<'static> {
        if self.regression() {
            self.numbers("y", self.rows()).into()
        } else {
            Response::classes(&self.columns["y"]).unwrap()
        }
    }
    fn options(&self) -> Options {
        let c = self.kind == "classification";
        let seed = HashMap::from([("regression", 11), ("classification", 12), ("multiclass", 7)])[self.kind];
        let o = Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(seed).num_threads(THREADS);
        o.use_missing_data(c).missing_indicators(c)
    }
    fn grid(&self) -> CvOptions {
        let cv = CvOptions::new().num_trees_cvs([5, 10]).k_cvs([2.0, 3.0]).folds(Folds::KFolds(3));
        if self.regression() {
            cv.nu_q_cvs([(3.0, 0.9), (10.0, 0.75)])
        } else {
            cv
        }
    }
    /// The first 3 rows with a column and a level that the training data do not have
    fn new_data(&self) -> Table<'static> {
        let table = Table::new().numbers("x1", self.numbers("x1", 3)).unwrap().numbers("x2", self.numbers("x2", 3)).unwrap();
        table.factor("group", &["violet", "blue", "red"]).unwrap().numbers("extra", vec![1.0, 2.0, 3.0]).unwrap()
    }
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

fn study(kind: &'static str) {
    let (case, mut expected, texts) = (Case::new(kind), Expected::new(kind), texts());
    let (data, first, options, regression) = (case.table(case.rows()), case.table(9), case.options(), case.regression());

    // k_fold_cv()
    for (name, chains, threads) in [("k_fold", 2, 1), ("k_fold", 2, 3), ("k_fold_one_chain", 0, 2)] {
        let cv = options.clone().num_chains(chains).num_threads(threads).k_fold_cv(&data, case.response(), &Grid::new(), &Folds::KFolds(5)).unwrap();
        assert_eq!((cv.best, cv.points.len()), (Some(0), 1));
        expected.same(&format!("{name}.y_hat"), cv.predictions.as_slice());
        assert_eq!(cv.column(0), cv.predictions.column(0)); // it is also the matrix of the predictions
        expected.same(&format!("{name}.folds"), &from_1(&cv.folds));
        if regression {
            let e = cv.regression_errors[0];
            for (what, v) in [("L1_err", e.l1), ("L2_err", e.l2), ("rmse", e.rmse), ("PseudoRsq", e.pseudo_rsq)] {
                expected.same(&format!("{name}.{what}"), &[v]);
            }
            assert_eq!((cv.oos_error[0], cv.classification_errors.len()), (e.rmse, 0));
        } else {
            let e = &cv.classification_errors[0];
            let m = &e.confusion_matrix;
            assert_eq!(m.classes, ["1", "0"]);
            expected.same(&format!("{name}.confusion_matrix"), &(0..9).map(|i| m.values[i % 3][i / 3]).collect::<Vec<_>>());
            for (what, v) in [("misclassification_error", e.misclassification_error), ("brier_score", e.brier_score), ("log_loss", e.log_loss)] {
                expected.same(&format!("{name}.{what}"), &[v]);
            }
            assert_eq!((cv.oos_error[0], cv.regression_errors.len()), (e.brier_score, 0));
        }
    }
    let grid = Grid::new().num_trees([1, 10]);
    let cv = options.k_fold_cv_with(&data, case.response(), &grid, &Folds::KFolds(3), Loss::Log, 0.5).unwrap();
    assert_eq!(cv.best, Some(usize::from(cv.oos_error[1] < cv.oos_error[0])));
    if !regression {
        assert_eq!(cv.oos_error, cv.classification_errors.iter().map(|e| e.log_loss).collect::<Vec<_>>());
    }

    // bartMachineCV() and its searches
    let more = case.grid().alpha_cvs([0.95, 0.5]).num_cuts_cvs([0, 20]);
    let searches = [("random", Search::Random), ("halving", Search::Halving), ("bayesopt", Search::Bayesopt)];
    let mut cases = vec![("cv", case.grid()), ("cv_more", more.clone().cv_chain_share(0.5).loss_function(if regression { Loss::Brier } else { Loss::Log }))];
    let flags = case.grid().sample_k_cvs([false, true]).sparse_cvs([true, false]);
    cases.extend([("cv_flags", flags.clone()), ("flags_random", flags.search(Search::Random).search_budget(2))]);
    cases.extend(searches.map(|(name, search)| (name, case.grid().search(search).search_budget(6))));
    for (name, cv) in cases {
        let mut shares = Vec::new();
        let mut report = |share| {
            shares.push(share);
            ControlFlow::Continue(())
        };
        let fit = options.progress(&mut report).bart_machine_cv(&data, case.response(), &cv).unwrap();
        expected.same_cv(name, &fit, &fit.model.predict(&first).unwrap());
        assert_eq!(fit.cv_trials.is_some(), cv.search != Search::Grid);
        assert_eq!(fit.model.num_trees() as f64, fit.cv_stats["num_trees"].values[0]);
        assert!(shares.windows(2).all(|w| w[0] <= w[1]) && shares.iter().all(|s| (0.0..=1.0).contains(s)), "{name}: {shares:?}");
    }
    let folds = Folds::KFolds(5);
    let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    let both = CvOptions::new().heteroskedastic_cvs([false, true]).heteroskedastic(true);
    if regression {
        // the log density, and heteroskedastic models: the chosen one is of one of two kinds
        let plain = options.k_fold_cv_with(&data, case.response(), &Grid::new(), &folds, Loss::LogDensity, 0.5).unwrap();
        let hetero = options.k_fold_cv_extended(&data, case.response(), &noise, &Grid::new(), &folds, Loss::LogDensity).unwrap();
        let other = noise.clone().variance_prior_sd(0.5);
        let prior = options.k_fold_cv_extended(&data, case.response(), &other, &Grid::new(), &folds, Loss::LogDensity).unwrap();
        for (name, cv) in [("k_fold_density", plain), ("k_fold_hetero", hetero), ("k_fold_hetero_prior", prior)] {
            let e = cv.regression_errors[0];
            expected.same(&format!("{name}.y_hat"), cv.predictions.as_slice());
            expected.same(&format!("{name}.folds"), &from_1(&cv.folds));
            for (what, v) in [("L1_err", e.l1), ("L2_err", e.l2), ("rmse", e.rmse), ("PseudoRsq", e.pseudo_rsq), ("log_density", cv.log_density[0])] {
                expected.same(&format!("{name}.{what}"), &[v]);
            }
            expected.same(&format!("{name}.pointwise_log_density"), cv.pointwise_log_density.as_ref().unwrap().as_slice());
            assert_eq!(cv.oos_error[0], -cv.log_density[0]);
        }
        let without = options.k_fold_cv_extended(&data, case.response(), &ExtendedOptions::new(), &Grid::new(), &folds, Loss::Default).unwrap();
        expected.same("k_fold.y_hat", without.predictions.as_slice());
        assert!(without.log_density.is_empty() && without.pointwise_log_density.is_none());

        let density = case.grid().loss_function(Loss::LogDensity);
        let compared = case.grid().heteroskedastic_cvs([false, true]).num_variance_trees(5);
        let all = case.grid().heteroskedastic(true).num_variance_trees(5);
        for (name, cv) in [
            ("cv_density", density.clone()),
            ("density_bayesopt", density.search(Search::Bayesopt).search_budget(6)),
            ("cv_hetero", compared.clone()),
            ("hetero_random", compared.clone().search(Search::Random).search_budget(2).loss_function(Loss::Rmse)),
            ("cv_hetero_prior", compared.clone().variance_prior_sd(0.5)),
            ("cv_all_hetero", all.clone()),
        ] {
            let fit = options.bart_machine_regression_cv(&data, case.response(), &cv).unwrap();
            let heteroskedastic = name == "cv_all_hetero" || fit.cv_stats.get("heteroskedastic").is_some_and(|h| h.values[0] == 1.0);
            let prediction = match &fit.model {
                AnyModel::Extended(model) if heteroskedastic => model.predict(&first, 0.95, false).unwrap()["mean"].values.clone(),
                AnyModel::Plain(model) if !heteroskedastic => model.predict(&first).unwrap(),
                _ => panic!("{name}: a model of another kind"),
            };
            expected.same_cv(name, &fit, &prediction);
        }
        let fit = options.bart_machine_cv(&data, case.response(), &case.grid().loss_function(Loss::LogDensity)).unwrap();
        expected.same_cv("cv_density", &fit, &fit.model.predict(&first).unwrap());
        let fit = options.bart_machine_extended_cv(&data, case.response(), &all).unwrap();
        expected.same_cv("cv_all_hetero", &fit, &fit.model.predict(&first, 0.95, false).unwrap()["mean"].values);
        assert!(message(options.bart_machine_extended_cv(&data, case.response(), &compared)).contains("plain one"));
        assert!(message(options.bart_machine_cv(&data, case.response(), &compared)).contains("bart_machine_regression_cv"));
        assert!(message(options.bart_machine_regression_cv(&data, case.response(), &both)).contains("not both"));
    } else {
        for loss in [Loss::Rmse, Loss::LogDensity] {
            assert!(message(options.bart_machine_cv(&data, case.response(), &CvOptions::new().loss_function(loss))).contains("for regression"));
            assert!(message(options.k_fold_cv_with(&data, case.response(), &Grid::new(), &folds, loss, 0.5)).contains("for regression"));
        }
        for cv in [CvOptions::new().heteroskedastic_cvs([false, true]), CvOptions::new().heteroskedastic(true)] {
            assert!(message(options.bart_machine_cv(&data, case.response(), &cv)).contains("for regression"));
            assert!(message(options.bart_machine_regression_cv(&data, case.response(), &cv)).contains("for regression"));
        }
        assert!(message(options.k_fold_cv_extended(&data, case.response(), &noise, &Grid::new(), &folds, Loss::Rmse)).contains("numeric response"));
    }
    let refused = |cv: CvOptions| message(options.bart_machine_cv(&data, case.response(), &cv));
    assert!(refused(CvOptions::new().search_budget(3)).contains("search_budget"));
    assert!(refused(CvOptions::new().folds(Folds::KFolds(1))).contains("num_folds"));
    assert!(refused(CvOptions::new().folds(Folds::FoldsVec(vec![0, 1]))).contains("one fold per row"));
    if !regression {
        assert!(refused(CvOptions::new().nu_q_cvs([(3.0, 0.9)])).contains("regression only"));
    }
    let stopped = options.progress(|_| ControlFlow::Break(())).bart_machine_cv(&data, case.response(), &case.grid());
    assert!(matches!(stopped, Err(Error::Interrupted)));

    // var_selection_by_permute(), whose models have R's chains, not those of the options
    let selection = Selection { num_replicates: 2, num_permutations: 39, num_trees: 10, ..Default::default() };
    let s = options.clone().num_chains(5).var_selection_by_permute(&data, case.response(), selection).unwrap();
    let chosen: Vec<f64> = [&s.local, &s.global_max, &s.global_se].iter().flat_map(|rule| rule.iter().map(|&c| f64::from(u8::from(c)))).collect();
    expected.same("select.inclusion", &s.inclusion);
    expected.same("select.chosen", &chosen);
    expected.same("select.local_cutoffs", &s.local_cutoffs);
    expected.same("select.global_max_cutoff", &[s.global_max_cutoff]);
    expected.same("select.global_se_cutoffs", &s.global_se_cutoffs);

    // var_selection_by_permute_cv()
    let selection = SelectionCv { folds: Folds::KFolds(3), num_replicates: 2, num_permutations: 39, num_trees: 10, num_trees_final: 10, ..Default::default() };
    let s = options.var_selection_by_permute_cv(&data, case.response(), &selection).unwrap();
    expected.same("selection.error_by_method", s.error_by_method.as_slice());
    let (rule, chosen) = match s.best_method {
        SelectionRule::Local => (0.0, &s.local),
        SelectionRule::GlobalMax => (1.0, &s.global_max),
        SelectionRule::GlobalSe => (2.0, &s.global_se),
    };
    expected.same("selection.best_method", &[rule]);
    let position = |name: &String| s.features.iter().position(|f| f == name).unwrap() as f64;
    expected.same("selection.important_vars_cv", &s.important_vars_cv.iter().map(position).collect::<Vec<_>>());
    assert_eq!(chosen.iter().filter(|&&c| c).count(), s.important_vars_cv.len());
    assert_eq!((s.folds.len(), s.inclusion.len()), (case.rows(), s.features.len()));

    // what is in the model
    let model = options.bart_machine(&data, case.response()).unwrap();
    let values = |shares: Vec<(String, f64)>| shares.into_iter().map(|(_, v)| v).collect::<Vec<_>>();
    expected.same("tree_counts", &model.get_var_counts_over_chain(CountType::Trees).unwrap().as_slice().iter().map(|&c| f64::from(c)).collect::<Vec<_>>());
    expected.same("tree_shares", &values(model.get_var_props_over_chain(CountType::Trees).unwrap()));
    expected.same("split_shares", &values(model.get_var_props_over_chain(CountType::Splits).unwrap()));
    assert_eq!(model.split_probabilities().unwrap()[0].0, "x1");
    expected.same("split_probs", &values(model.split_probabilities().unwrap()));
    let concentrations = model.split_concentrations().unwrap();
    assert_eq!((concentrations.num_rows(), concentrations.num_columns()), (model.num_iterations() + 1, 2));
    expected.same("split_concentrations", concentrations.as_slice());
    let y = case.numbers("y", case.rows());
    let weights = model.get_projection_weights(&data, Some(&y), Some(&first));
    if regression {
        expected.near("scaled_weights", weights.unwrap().as_slice(), 1e-10);
        assert!(message(model.get_projection_weights(&data, Some(&y[1..]), None)).contains("rows"));
    } else {
        assert!(message(weights).contains("regression"));
    }
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert!(message(loaded.split_probabilities()).contains("loaded"));
    assert!(message(loaded.split_concentrations()).contains("loaded"));
    assert!(message(options.clone().sparse(false).bart_machine(&data, case.response()).unwrap().split_probabilities()).contains("sparse"));

    // messages and warnings
    assert_eq!(model.new_data_warning(&case.new_data()).unwrap().as_ref(), Some(&texts[&format!("{kind}.new_data")]));
    assert_eq!(model.new_data_warning(&first).unwrap(), None);
    let said = |o: &Options| o.fit_messages(&data, case.response()).unwrap().trim_end_matches('\n').to_string();
    assert_eq!(said(&options), texts[&format!("{kind}.fit")]);
    let mut all = options.clone().num_trees(7).dispersed_starts(true).thin(2).num_cuts(20);
    if regression {
        all = all.sig_sq_est(2.0);
    }
    assert_eq!(said(&all), texts[&format!("{kind}.fit_all")]);
    if !regression {
        assert!(options.fit_messages(&data, Response::target_class(&case.columns["y"], "0").unwrap()).unwrap().contains("where \"0\" is considered"));
    }
    expected.nothing_is_left();
}

#[test]
fn a_regression_is_rs() {
    study("regression");
}

#[test]
fn a_classification_is_rs() {
    study("classification");
}

#[test]
fn few_rows_and_too_few_permutations() {
    let (case, texts) = (Case::new("regression"), texts());
    let said = case.options().num_trees(5).fit_messages(&case.table(4), case.numbers("y", 4)).unwrap();
    assert_eq!(said.trim_end_matches('\n'), texts["few_rows.fit"]);
    let mut warnings = 0;
    for (name, text) in &texts {
        if let Some((permutations, alpha)) = name.strip_prefix("permutations.").and_then(|n| n.split_once('_')) {
            let warning = permutations_warning(permutations.parse().unwrap(), alpha.parse().unwrap()).unwrap();
            assert_eq!(warning.as_ref(), Some(text));
            warnings += 1;
        }
    }
    assert_eq!((warnings, permutations_warning(19, 0.05).unwrap()), (3, None));
}

#[test]
fn a_multiclass_model_is_rs() {
    let (case, mut expected, texts) = (Case::new("multiclass"), Expected::new("multiclass"), texts());
    let (data, first, labels, options) = (case.table(case.rows()), case.table(9), &case.columns["y"], case.options());
    for (name, multiclass) in [
        ("sequential", MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential).class_order(&["lo", "mid", "hi"])),
        ("probit_independent", MulticlassOptions::new()),
        ("probit", MulticlassOptions::new().multiclass_method(MulticlassMethod::Probit).reference_class("lo")),
    ] {
        let model = options.bart_machine_multiclass(&data, labels, &multiclass).unwrap();
        let diagnostics = model.bart_machine_convergence_diagnostics(Some(&data), &ConvergenceOptions::new().num_rows(4)).unwrap();
        for what in expected.names(&format!("convergence_{name}")) {
            let mut values = diagnostics.results()[what.as_str()].values.clone();
            if what == "row" {
                values.iter_mut().for_each(|v| *v += 1.0); // from 0 here
            }
            expected.same(&format!("convergence_{name}.{what}"), &values);
        }
        assert_eq!(diagnostics.results()["class"].values.len(), diagnostics.results()["rhat"].values.len());
        assert_eq!(model.new_data_warning(&data).unwrap(), None);
        let loaded = MulticlassModel::from_bytes(&model.to_bytes().unwrap()).unwrap();
        assert!(message(loaded.bart_machine_convergence_diagnostics(Some(&data), &ConvergenceOptions::new())).contains("no record"));
        drop(model); // the diagnostics keep what their text needs
        assert_eq!(diagnostics.text(10).unwrap().trim_end_matches('\n'), texts[&format!("multiclass.convergence_{name}")]);
    }
    let cv = CvOptions::new().num_trees_cvs([5, 10]).k_cvs([1.0, 2.0]).folds(Folds::KFolds(3));
    for threads in [1, 3] {
        let fit = options.clone().num_threads(threads).bart_machine_multiclass_cv(&data, labels, &MulticlassOptions::new(), &cv).unwrap();
        expected.same_cv("cv", &fit, fit.model.predict(&first).unwrap().as_slice());
        assert!(fit.cv_trials.is_none());
    }
    let fit = options.bart_machine_classes_cv(&data, labels, &cv.clone().num_trees_cvs([5]).k_cvs([2.0])).unwrap();
    assert!(matches!(fit.model, AnyModel::Multiclass(_)));
    let two: Vec<&str> = labels.iter().map(|l| if l == "lo" { "lo" } else { "other" }).collect();
    let fit = options.bart_machine_classes_cv(&data, &two, &cv.clone().num_trees_cvs([5]).k_cvs([2.0])).unwrap();
    assert!(matches!(&fit.model, AnyModel::Plain(m) if m.classes() == Some(["lo", "other"])));
    let search = options.bart_machine_multiclass_cv(&data, labels, &MulticlassOptions::new(), &cv.clone().search(Search::Random));
    assert!(message(search).contains("grid"));
    let stopped = options.progress(|_| ControlFlow::Break(())).bart_machine_multiclass_cv(&data, labels, &MulticlassOptions::new(), &cv);
    assert!(matches!(stopped, Err(Error::Interrupted)));
    expected.nothing_is_left();
}

// ---- what `verbose` prints. The test harness does not say what a test prints, so the test runs itself again as another program.

const TALK: &str = "BARTMACHINE_TEST_TALK";

/// Not a test of its own: what the other program does, for the case that the environment variable names
#[test]
fn talk() {
    let Ok(what) = std::env::var(TALK) else { return };
    let (what, verbose) = what.rsplit_once(' ').unwrap();
    let kind = ["regression", "classification", "multiclass"].into_iter().find(|&kind| what.starts_with(kind)).unwrap();
    let case = Case::new(kind);
    let (data, options, labels) = (case.table(case.rows()), case.options().verbose(verbose == "true"), &case.columns["y"]);
    println!("BEGIN");
    eprintln!("BEGIN");
    match what.split_once('.').unwrap().1 {
        "fit" if kind == "multiclass" => drop(options.num_trees(5).num_samples(10).bart_machine_multiclass(&data, labels, &MulticlassOptions::new()).unwrap()),
        "cv" if kind == "multiclass" => {
            let cv = CvOptions::new().num_trees_cvs([5, 10]).k_cvs([1.0, 2.0]).folds(Folds::KFolds(3));
            drop(options.bart_machine_multiclass_cv(&data, labels, &MulticlassOptions::new(), &cv).unwrap());
        }
        "fit" => drop(options.bart_machine(&data, case.response()).unwrap()),
        "cv" => drop(options.bart_machine_cv(&data, case.response(), &case.grid()).unwrap()),
        "cv_random" => {
            let cv = case.grid().alpha_cvs([0.95, 0.5]).num_cuts_cvs([0, 20]).search(Search::Random).search_budget(3);
            drop(options.bart_machine_cv(&data, case.response(), &cv).unwrap());
        }
        "cv_hetero" => {
            let cv = case.grid().heteroskedastic_cvs([false, true]).num_variance_trees(5);
            drop(options.bart_machine_regression_cv(&data, case.response(), &cv).unwrap());
        }
        "hetero_random" => {
            let cv = case.grid().heteroskedastic_cvs([false, true]).num_variance_trees(5).num_cuts_cvs([0, 20]).search(Search::Random).loss_function(Loss::Rmse);
            drop(options.bart_machine_regression_cv(&data, case.response(), &cv).unwrap());
        }
        "new_data" => {
            let mut model = options.verbose(false).bart_machine(&data, case.response()).unwrap();
            model.set_verbose(verbose == "true");
            model.predict(&case.new_data()).unwrap();
        }
        _ => {
            let selection = Selection { num_replicates: 1, num_permutations: 10, num_trees: 3, alpha: 0.05 };
            options.var_selection_by_permute(&data, case.response(), selection).unwrap();
        }
    }
    println!("END");
    eprintln!("END");
}

#[test]
fn verbose_prints_what_r_prints() {
    let texts = texts();
    let said = |what: &str, verbose: bool| {
        let program = std::env::current_exe().unwrap();
        let output = Command::new(program).args(["--exact", "talk", "--nocapture"]).env(TALK, format!("{what} {verbose}")).output().unwrap();
        assert!(output.status.success(), "{what}: {}", String::from_utf8_lossy(&output.stderr));
        let between = |bytes: Vec<u8>| {
            let text = String::from_utf8(bytes).unwrap();
            text.split_once("BEGIN\n").unwrap().1.split_once("END\n").unwrap().0.trim_end_matches('\n').to_string()
        };
        (between(output.stdout), between(output.stderr))
    };
    for what in ["regression.fit", "classification.fit", "multiclass.fit"] {
        assert_eq!(said(what, true), (texts[what].clone(), String::new()), "{what}");
    }
    // after the lines of the cross-validation, those of the model that is built with the chosen setting (that of cv has the 10 trees of the reference's fit)
    for (what, trees, cuts) in [
        ("regression.cv", 10, 0),
        ("regression.cv_random", 8, 0),
        ("regression.cv_hetero", 10, 0),
        ("regression.hetero_random", 9, 20),
        ("classification.cv", 5, 0),
        ("classification.cv_random", 5, 20),
        ("multiclass.cv", 10, 0),
    ] {
        let (kind, _) = what.split_once('.').unwrap();
        let fit = if kind == "multiclass" {
            texts["multiclass.fit"].clone()
        } else {
            let case = Case::new(kind);
            let options = case.options().num_trees(trees).num_cuts(cuts);
            options.fit_messages(&case.table(case.rows()), case.response()).unwrap().trim_end_matches('\n').to_string()
        };
        assert_eq!(said(what, true), (format!("{}\n{fit}", texts[what]), String::new()), "{what}");
    }
    for what in ["regression.new_data", "classification.new_data"] {
        assert_eq!(said(what, true), (String::new(), texts[what].clone()), "{what}");
    }
    assert_eq!(said("regression.selection", true), (String::new(), texts["permutations.10_0.05"].clone()));
    for what in ["regression.fit", "classification.cv", "multiclass.fit", "regression.new_data", "regression.selection"] {
        assert_eq!(said(what, false), (String::new(), String::new()), "{what}");
    }
}

#[test]
fn wrapper_models_warn_of_new_features() {
    let case = Case::new("regression");
    let n = case.rows();
    let treatment: Vec<f64> = (0..n).map(|i| (i % 2) as f64).collect();
    let options = case.options().num_samples(20);
    let model = options.bart_machine_causal(&case.table(n), &treatment, &case.numbers("y", n), &WrapperOptions::new().propensity(Propensity::None)).unwrap();
    let warning = model.new_data_warning(&case.new_data()).unwrap().unwrap();
    assert!(warning.contains("extra") && warning.contains("group_violet"), "{warning}");
    assert!(!model.verbose() && model.new_data_warning(&case.table(9)).unwrap().is_none());
}
