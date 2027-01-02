//! The models whose sampler does more than the trees, and Bayesian causal forests, against bindings/reference/extended (what R gives:
//! make_extended_reference.R): the same files, numbers with `==`, texts line for line with the build time masked. Of `bcf`, whose file is too large to
//! keep, the reference has the MD5 sum: `md5sum` computes it where there is one.

use bartmachine::*;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;
use std::process::Command;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

fn texts() -> HashMap<String, String> {
    let all = format!("\n{}", fs::read_to_string(folder("extended").join("messages.txt")).unwrap());
    let part = |part: &str| part.split_once('\n').map(|(name, text)| (name.to_string(), text.trim_end_matches('\n').to_string())).unwrap();
    all.split("\n== ").skip(1).map(part).collect()
}

/// A text with "built in <time> secs on 2 cores," for the time that the build took and the cores it used (one without OpenMP), without the last ends of line
fn masked(text: &str) -> String {
    let mut text = text.trim_end_matches('\n').to_string();
    if let Some(start) = text.find("built in ").map(|i| i + "built in ".len()) {
        let end = start + text[start..].find(',').unwrap();
        text.replace_range(start..end, "<time> secs on 2 cores");
    }
    text
}

struct Data {
    columns: HashMap<String, Vec<String>>,
    n: usize,
}

impl Data {
    fn new() -> Self {
        let text = fs::read_to_string(folder("wrappers").join("data.csv")).unwrap();
        let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
        let names = lines.next().unwrap();
        let rows: Vec<_> = lines.collect();
        let columns = names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect();
        Data { columns, n: rows.len() }
    }
    fn numbers(&self, name: &str) -> Vec<f64> {
        self.columns[name].iter().map(|v| v.parse().unwrap()).collect()
    }
    /// The predictors at some rows, with the groups
    fn at(&self, rows: &[usize], groups: &[&str]) -> Table<'static> {
        let pick = |name: &str| rows.iter().map(|&i| self.numbers(name)[i]).collect::<Vec<f64>>();
        Table::new().numbers("x1", pick("x1")).unwrap().numbers("x2", pick("x2")).unwrap().factor("g", groups).unwrap()
    }
    fn first(&self, rows: usize) -> Table<'static> {
        let groups: Vec<&str> = self.columns["g"][..rows].iter().map(String::as_str).collect();
        self.at(&(0..rows).collect::<Vec<_>>(), &groups)
    }
    /// The 10 rows of the reference: the first 9, and one like the first, of a new group if g is a group
    fn new_rows(&self, new_group: bool) -> Table<'static> {
        let mut groups: Vec<&str> = self.columns["g"][..9].iter().map(String::as_str).collect();
        groups.push(if new_group { "d" } else { &self.columns["g"][0] });
        self.at(&[0, 1, 2, 3, 4, 5, 6, 7, 8, 0], &groups)
    }
    fn levels(&self) -> Vec<&'static str> {
        self.numbers("y").iter().map(|&v| if v <= 0.8 { "low" } else if v <= 1.6 { "mid" } else { "high" }).collect()
    }
}

fn small() -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7)
}

struct Expected {
    name: &'static str,
    values: HashMap<String, Vec<f64>>,
    compared: HashSet<String>,
}

impl Expected {
    fn new(name: &'static str) -> Self {
        let text = fs::read_to_string(folder("extended").join(format!("{name}.txt"))).unwrap();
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

/// The convergence diagnostics of the whole model, with the linear part and the random intercepts in f(x), against R's
fn same_diagnostics(name: &str, diagnostics: &ConvergenceDiagnostics, max_rows_shown: usize) {
    let mut expected = Expected::new("convergence");
    let prefix = format!("{name}.");
    expected.values.retain(|what, _| what.starts_with(&prefix));
    for array in diagnostics.results().iter() {
        // R's indexes are from 1, Rust's from 0
        let by = if ["row", "rows", "chains_f"].contains(&array.name.as_str()) { 1.0 } else { 0.0 };
        expected.same(&format!("{prefix}{}", array.name), &array.values.iter().map(|v| v + by).collect::<Vec<_>>());
    }
    expected.nothing_is_left();
    let printed = format!("\n{}", fs::read_to_string(folder("extended").join("convergence_messages.txt")).unwrap());
    let want = printed.split("\n== ").find_map(|part| part.strip_prefix(name)?.strip_prefix('\n')).unwrap();
    assert_eq!(diagnostics.text(max_rows_shown).unwrap().trim_end_matches('\n'), want.trim_end_matches('\n'), "{name}");
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

fn extended(name: &'static str, kind: Kind, fit: impl Fn(&mut Run<'_>) -> Result<ExtendedModel>) {
    extended_with(name, kind, |threads| small().num_threads(threads), fit);
}

fn extended_with(name: &'static str, kind: Kind, options: impl Fn(usize) -> Options, fit: impl Fn(&mut Run<'_>) -> Result<ExtendedModel>) {
    let (data, mut expected, texts) = (Data::new(), Expected::new(name), texts());
    let path = folder("extended").join(format!("{name}.bart"));
    let file = fs::read(&path).unwrap();
    let fitted = |threads: usize| {
        let mut shares = Vec::new();
        let options = options(threads);
        let report = |share| {
            shares.push(share);
            ControlFlow::Continue(())
        };
        let model = fit(&mut options.progress(report)).unwrap();
        assert!(shares.iter().all(|s| (0.0..=1.0).contains(s)));
        assert!(model.to_bytes().unwrap() == file, "{name}: the file differs from R's with {threads} threads");
        model
    };
    fitted(1);
    let model = fitted(2);
    let AnyModel::Extended(loaded) = bart_machine_load(&path).unwrap() else { panic!("{name} is loaded as another kind") };
    assert!(loaded.to_bytes().unwrap() == file);
    for (model, state) in [(&model, "fit"), (&loaded, "loaded")] {
        assert_eq!((model.kind(), model.num_samples(), model.is_ordinal()), (kind, 100, kind == Kind::Ordinal));
        let rows = data.new_rows(model.random_intercepts().is_some());
        let predictions = model.predict(&rows, 0.95, true).unwrap();
        expected.same_results("", &predictions);
        assert!(model.predict(&rows, 0.95, false).unwrap().get("draws").is_none());
        if model.is_heteroskedastic() {
            expected.same("sd_draws", model.bart_machine_get_sd_posterior(&rows).unwrap().as_slice());
        } else {
            assert!(message(model.bart_machine_get_sd_posterior(&rows)).contains("This model was not built with heteroskedastic = true."));
        }
        if model.linear_covariates().is_empty() && model.random_intercepts().is_none() {
            assert!(message(model.get_linear_part()).contains("neither"));
        } else {
            expected.same_results("", &model.get_linear_part().unwrap());
        }
        if model.is_ordinal() {
            expected.same("cutpoints", model.get_cutpoints().unwrap().as_slice());
            let classes: Vec<String> = predictions["class"].values.iter().map(|&k| ["low", "mid", "high"][k as usize].to_string()).collect();
            assert_eq!(model.predict_class(&rows, 0.5).unwrap(), classes);
        } else {
            assert!(message(model.get_cutpoints()).contains("ordinal"));
        }
        assert_eq!(model.is_censored(), name == "censored" || name == "interval");
        if name == "censored" {
            expected.same_results("aft.", &model.bart_machine_aft_survival(&rows, &[0.5, 1.0, 2.0], true, None, 0.95, true).unwrap());
        }
        assert_eq!(masked(&model.summary().unwrap()), texts[&format!("{name}.{state}")], "{name}.{state}");
        // the trees alone, without the columns of the other parts
        let trees = model.trees().unwrap();
        assert_eq!(trees.training_columns().len(), 3 - model.linear_covariates().len() - usize::from(model.random_intercepts().is_some()));
        assert!(trees.get_var_counts_over_chain(CountType::Splits).unwrap().as_slice().iter().sum::<i32>() > 0);
        assert_eq!(model.new_data_warning(&data.first(9)).unwrap(), None);
        let extra = data.first(9).numbers("extra", vec![1.0; 9]).unwrap();
        assert!(model.new_data_warning(&extra).unwrap().unwrap().contains("extra"));
    }
    expected.nothing_is_left();
    let all = data.first(data.n);
    same_diagnostics(name, &model.bart_machine_convergence_diagnostics(Some(&all), &ConvergenceOptions::new()).unwrap(), 10);
    if ["mixed", "ordinal", "of_log"].contains(&name) {
        same_diagnostics(&format!("{name}_loaded"), &loaded.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new().num_rows(0)).unwrap(), 10);
    }
    if name == "mixed" {
        let few = ConvergenceOptions { rows: Some(vec![4, 0, 59, 21, 36]), rhat_threshold: 1.05, geweke_frac1: 0.2, geweke_frac2: 0.4, geweke_z_threshold: 1.0, ..ConvergenceOptions::new() };
        same_diagnostics("mixed_rows", &model.bart_machine_convergence_diagnostics(Some(&all), &few).unwrap(), 1);
        assert!(message(model.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new())).contains("training data"));
        let without = Table::new().numbers("x1", data.numbers("x1")).unwrap();
        assert!(message(model.bart_machine_convergence_diagnostics(Some(&without), &ConvergenceOptions::new())).contains("x2"));
    }
    assert!(loaded.fit_results().unwrap().is_empty());
    assert_eq!((model.is_log_response(), loaded.is_log_response()), (kind == Kind::LogResponse, kind == Kind::LogResponse));
    // the fitted values of a model of log(y) are on the logarithmic scale
    if !model.is_log_response() {
        let in_sample = model.predict(&data.first(data.n), 0.95, false).unwrap();
        for (a, b) in model.fit_results().unwrap()["in_sample_mean"].values.iter().zip(&in_sample["mean"].values) {
            assert!((a - b).abs() <= 1e-12 * a.abs(), "{a} {b}");
        }
    }
    let options = options(1);
    assert!(matches!(fit(&mut options.progress(|_| ControlFlow::Break(()))), Err(Error::Interrupted)));
}

#[test]
fn a_linear_part_and_random_intercepts() {
    let data = Data::new();
    let (x, y) = (data.first(data.n), data.numbers("y"));
    extended("mixed", Kind::RandomIntercepts, |run| {
        let model = run.bart_machine_extended(&x, &y, &ExtendedOptions::new().linear_covariates(["x2"]).random_intercepts("g"))?;
        assert_eq!((model.linear_covariates(), model.random_intercepts(), model.groups()), (vec!["x2".into()], Some("g".into()), ["a", "b", "c"].map(String::from).into()));
        assert!(model.classes().is_empty() && message(model.predict_class(&x, 0.5)).contains("regression"));
        Ok(model)
    });
    extended("mixed_class", Kind::RandomIntercepts, |run| {
        let model = run.bart_machine_extended(&x, Response::classes(&data.columns["event"])?, &ExtendedOptions::new().random_intercepts("g"))?;
        assert!(model.is_classification() && model.classes() == ["0", "1"] && model.trees()?.classes() == Some(["0", "1"]));
        Ok(model)
    });
}

#[test]
fn censored_responses() {
    let data = Data::new();
    let (x, y) = (data.first(data.n), data.numbers("y"));
    let times = Expected::new("censored_response").values["log_time"].clone();
    let censored: Vec<bool> = data.numbers("event").iter().map(|&e| e == 0.0).collect();
    extended("censored", Kind::Censored, |run| run.bart_machine_extended(&x, &times, &ExtendedOptions::new().censored(censored.clone())));
    let upper: Vec<f64> = y.iter().enumerate().map(|(i, v)| if i % 3 == 0 { v + 0.5 } else { *v }).collect();
    extended("interval", Kind::LinearPart, |run| run.bart_machine_extended(&x, &y, &ExtendedOptions::new().linear_covariates(["x2"]).y_upper(upper.clone())));
}

#[test]
fn ordinal_responses() {
    let data = Data::new();
    let (x, labels, levels) = (data.first(data.n), data.levels(), ["low", "mid", "high"]);
    extended("ordinal", Kind::Ordinal, |run| {
        let model = run.bart_machine_ordinal(&x, &labels, &levels, &ExtendedOptions::new().linear_covariates(["x2"]))?;
        assert_eq!(model.classes(), levels);
        Ok(model)
    });
    extended("ordinal_cloglog", Kind::Ordinal, |run| run.bart_machine_ordinal(&x, &labels, &levels, &ExtendedOptions::new().ordinal_link(OrdinalLink::Cloglog)));
}

#[test]
fn heteroskedastic_noise() {
    let data = Data::new();
    let (x, y) = (data.first(data.n), data.numbers("y"));
    extended("heteroskedastic", Kind::Heteroskedastic, |run| {
        let model = run.bart_machine_extended(&x, &y, &ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5))?;
        assert!(model.is_heteroskedastic());
        Ok(model)
    });
    let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    extended("heteroskedastic_prior", Kind::Heteroskedastic, |run| run.bart_machine_extended(&x, &y, &noise.clone().variance_prior_sd(0.5)));
    assert_eq!(noise.variance_prior_sd, 1.5);
    // the numbers are checked against R's with the summaries
    let model = small().bart_machine_extended(&x, &y, &noise).unwrap();
    let (values, glance) = (model.summary_values().unwrap().values, model.glance().unwrap());
    let of = |name: &str| values.get(name).unwrap().values[0];
    assert!(of("sigsq_mean").is_nan() && glance.sigma.is_none());
    assert!(of("noise_sd_min") < of("noise_sd_median") && of("noise_sd_median") < of("noise_sd_max"));
    assert_eq!((glance.noise_sd_min, glance.noise_sd_median, glance.noise_sd_max), (Some(of("noise_sd_min")), Some(of("noise_sd_median")), Some(of("noise_sd_max"))));
    assert!(ExtendedModel::from_bytes(&model.to_bytes().unwrap()).unwrap().glance().unwrap().noise_sd_max.is_none());
    for wrong in [0.0, 0.001, 11.0, f64::NAN] {
        assert!(message(small().bart_machine_extended(&x, &y, &noise.clone().variance_prior_sd(wrong))).contains("between 0.01 and 10"));
    }
    let alone = ExtendedOptions::new().variance_prior_sd(0.5);
    assert!(message(small().bart_machine_extended(&x, &y, &alone.clone().random_intercepts("g"))).contains("needs heteroskedastic"));
    assert!(message(small().k_fold_cv_extended(&x, &y, &alone, &Grid::new(), &Folds::KFolds(3), Loss::Rmse)).contains("needs heteroskedastic"));
    let cv = CvOptions::new().num_trees_cvs([5]).k_cvs([2.0]).variance_prior_sd(0.5);
    assert!(message(small().bart_machine_cv(&x, &y, &cv)).contains("needs heteroskedastic"));
    assert!(message(small().bart_machine_regression_cv(&x, &y, &cv)).contains("needs heteroskedastic"));
}

#[test]
fn models_of_the_logarithm_of_the_response() {
    let data = Data::new();
    let (x, time) = (data.first(data.n), data.numbers("time"));
    let of_log = |threads: usize| small().response_transform(ResponseTransform::Log).num_threads(threads);
    let mixed = ExtendedOptions::new().linear_covariates(["x2"]).random_intercepts("g").heteroskedastic(true).num_variance_trees(5);
    extended_with("of_log", Kind::LogResponse, of_log, |run| run.bart_machine_extended(&x, &time, &ExtendedOptions::new()));
    extended_with("of_log_mixed", Kind::LogResponse, of_log, |run| {
        let model = run.bart_machine_extended(&x, &time, &mixed)?;
        assert!(model.is_heteroskedastic() && model.is_log_response());
        Ok(model)
    });

    let mut expected = Expected::new("of_log_cv");
    let folds = Folds::FoldsVec((0..data.n as i32).map(|i| i % 3).collect());
    for threads in [1, 3] {
        let cv = of_log(threads).k_fold_cv(&x, &time, &Grid::new(), &folds).unwrap();
        expected.same("cv.y_hat", cv.predictions.as_slice());
        let errors = &cv.regression_errors[0];
        expected.same("cv.L1_err", &[errors.l1]);
        expected.same("cv.L2_err", &[errors.l2]);
        expected.same("cv.rmse", &[errors.rmse]);
        expected.same("cv.PseudoRsq", &[errors.pseudo_rsq]);
    }
    let mut grid = CvOptions::new().num_trees_cvs([5, 10]).k_cvs([2.0, 3.0]).nu_q_cvs([(3.0, 0.9)]);
    grid.folds = folds;
    let tuned = of_log(2).bart_machine_extended_cv(&x, &time, &grid).unwrap();
    let stats: Vec<f64> = ["k", "nu", "q", "num_trees", "oos_error", "alpha"].iter().flat_map(|name| tuned.cv_stats[name].values.clone()).collect();
    expected.same("tuned.stats", &stats);
    expected.same("tuned.mean", &tuned.model.predict(&data.first(9), 0.95, false).unwrap()["mean"].values);
    assert_eq!(tuned.model.kind(), Kind::LogResponse);

    let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    let cv = of_log(2).k_fold_cv_extended(&x, &time, &noise, &Grid::new(), &grid.folds, Loss::LogDensity).unwrap();
    let errors = &cv.regression_errors[0];
    expected.same("cv_hetero.y_hat", cv.predictions.as_slice());
    expected.same("cv_hetero.L1_err", &[errors.l1]);
    expected.same("cv_hetero.L2_err", &[errors.l2]);
    expected.same("cv_hetero.rmse", &[errors.rmse]);
    expected.same("cv_hetero.PseudoRsq", &[errors.pseudo_rsq]);
    expected.same("cv_hetero.log_density", &cv.log_density);
    expected.same("cv_hetero.pointwise_log_density", cv.pointwise_log_density.as_ref().unwrap().as_slice());
    let compared = grid.clone().heteroskedastic_cvs([false, true]).num_variance_trees(5);
    let tuned = of_log(2).bart_machine_extended_cv(&x, &time, &compared).unwrap();
    let columns = ["k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic"];
    let stats: Vec<f64> = columns.iter().flat_map(|name| tuned.cv_stats[name].values.clone()).collect();
    expected.same("tuned_hetero.stats", &stats);
    expected.same("tuned_hetero.mean", &tuned.model.predict(&data.first(9), 0.95, false).unwrap()["mean"].values);
    assert_eq!(tuned.model.kind(), Kind::LogResponse);
    assert_eq!(tuned.model.is_heteroskedastic(), tuned.cv_stats["heteroskedastic"].values[0] == 1.0);
    expected.nothing_is_left();

    let parts = ExtendedOptions::new;
    let mut with_zero = time.clone();
    with_zero[0] = 0.0;
    assert!(message(of_log(1).bart_machine_extended(&x, &with_zero, &parts())).contains("needs y > 0"));
    assert!(message(of_log(1).k_fold_cv(&x, &with_zero, &Grid::new(), &Folds::KFolds(3))).contains("needs y > 0"));
    assert!(message(of_log(1).bart_machine_extended(&x, &time, &parts().censored(vec![true; data.n]))).contains("does not support censored"));
    let event = Response::classes(&data.columns["event"]).unwrap();
    assert!(message(of_log(1).bart_machine_extended(&x, event, &parts())).contains("for regression"));
    // the plain model has no such response, nor have the tests
    assert!(message(of_log(1).bart_machine(&x, &time)).contains("response_transform"));
    assert!(message(of_log(1).bart_machine_cv(&x, &time, &grid)).contains("response_transform"));
    assert!(message(small().bart_machine_extended_cv(&x, &time, &grid)).contains("response_transform"));
    assert_eq!(Options::new().response_transform, ResponseTransform::None);
}

#[test]
fn refusals() {
    let data = Data::new();
    let (x, y, labels) = (data.first(data.n), data.numbers("y"), data.levels());
    let refused = |parts: ExtendedOptions| message(small().bart_machine_extended(&x, &y, &parts));
    let parts = ExtendedOptions::new;
    assert!(refused(parts()).contains("none of the parts"));
    assert!(refused(parts().linear_covariates(["x9"])).contains("x9"));
    assert!(refused(parts().linear_covariates(["g"])).contains("numbers"));
    assert!(refused(parts().linear_covariates(["x1", "x1"])).contains("twice"));
    assert!(refused(parts().random_intercepts("x1")).contains("factor"));
    assert!(refused(parts().y_upper(y.iter().map(|v| v - 1.0).collect::<Vec<_>>())).contains("below y"));
    assert!(refused(parts().linear_covariates(["x1", "x2"]).random_intercepts("g")).contains("at least one predictor"));
    assert!(refused(parts().censored(vec![true; data.n]).y_upper(y.clone())).contains("not both"));
    assert!(refused(parts().censored(vec![true])).contains("per row"));
    assert!(message(small().bart_machine_ordinal(&x, &labels, &["low", "mid"], &parts())).contains("not one of the levels"));
    assert!(message(small().bart_machine_ordinal(&x, &labels, &["low", "mid", "high", "top"], &parts())).contains("every level"));
    assert!(message(small().bart_machine_ordinal(&x, &labels, &["low", "mid", "high"], &parts().censored(vec![true; data.n]))).contains("ordinal"));
    let file = fs::read(folder("extended").join("bcf_given.bart")).unwrap();
    assert!(message(ExtendedModel::from_bytes(&file)).contains("another kind"));
    assert!(message(WrapperModel::from_bytes(&file)).contains("bcf"));
    assert!(BcfModel::try_from(bart_machine_load(folder("extended").join("mixed.bart")).unwrap()).is_err());
    assert!(message(small().bart_machine_bcf(&x, &vec![1.0; data.n], &y, &BcfOptions::new())).contains("both values"));
}

fn causal_forest(name: &'static str, scores: Option<Vec<f64>>) {
    let (data, mut expected, texts) = (Data::new(), Expected::new(name), texts());
    let (x, y, treatment) = (data.first(data.n), data.numbers("y"), data.numbers("treatment"));
    let mut bcf = BcfOptions::new().num_effect_trees(5);
    bcf.propensity = scores.clone();
    let options = |threads| Options::for_bcf().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).num_threads(threads);
    let mut shares = Vec::new();
    let one = options(1).bart_machine_bcf(&x, &treatment, &y, &bcf).unwrap();
    let report = |share| {
        shares.push(share);
        ControlFlow::Continue(())
    };
    let model = options(2).progress(report).bart_machine_bcf(&x, &treatment, &y, &bcf).unwrap();
    assert!(shares.windows(2).all(|w| w[0] <= w[1]) && shares.last().is_some_and(|&s| s <= 1.0));
    let file = model.to_bytes().unwrap();
    assert!(one.to_bytes().unwrap() == file);
    if scores.is_some() {
        assert!(fs::read(folder("extended").join(format!("{name}.bart"))).unwrap() == file, "{name}: the file differs from R's");
    } else {
        let path = std::env::temp_dir().join(format!("bcf_{}.bart", std::process::id()));
        model.bart_machine_save(&path).unwrap();
        // from standard input: before the sum of a file whose path has a backslash, as on Windows, md5sum writes a backslash
        match Command::new("md5sum").stdin(fs::File::open(&path).unwrap()).output() {
            Ok(output) => assert!(String::from_utf8(output.stdout).unwrap().starts_with(&texts["bcf.md5"]), "bcf: the file differs from R's"),
            Err(_) => eprintln!("SKIPPED: there is no md5sum to compare the file of bcf with"),
        }
        fs::remove_file(path).unwrap();
    }
    let AnyModel::Bcf(loaded) = from_bytes(&file).unwrap() else { panic!("{name} is loaded as another kind") };
    assert!(loaded.to_bytes().unwrap() == file);
    let (nine, given) = (data.first(9), scores.as_ref().map(|s| &s[..9]));
    for (model, state) in [(&model, "fit"), (&loaded, "loaded")] {
        assert_eq!((model.num_trees(), model.num_effect_trees(), model.num_samples(), model.estimated_propensity()), (10, 5, 100, scores.is_none()));
        assert_eq!((model.kind(), model.training_columns().len()), (Kind::Bcf, 3));
        expected.same_results("", &model.bcf_effects(&nine, given, 0.95).unwrap());
        let summary = model.summary_values().unwrap();
        expected.same("ate_draws_training", &summary["ate_draws"].values);
        assert_eq!((summary["num_units"].values[0], summary["num_treated"].values[0]), (data.n as f64, treatment.iter().sum()));
        assert_eq!(masked(&model.summary().unwrap()), texts[&format!("{name}.{state}")]);
        assert_eq!(model.new_data_warning(&nine).unwrap(), None);
        assert!(model.new_data_warning(&data.first(9).numbers("extra", vec![1.0; 9]).unwrap()).unwrap().unwrap().contains("extra"));
    }
    let fitted = model.fit_results().unwrap();
    expected.same_results("causal.", &model.summary_values().unwrap());
    expected.same_results("causal.", &fitted);
    expected.same("propensity", &fitted["propensity"].values);
    let effects = model.tidy(0.95).unwrap(); // R's estimates, column by column
    let column = |value: fn(&AverageEffect) -> f64| effects.iter().map(value).collect::<Vec<f64>>();
    expected.same("causal.estimates", &[column(|e| e.estimate), column(|e| e.std_error), column(|e| e.conf_low), column(|e| e.conf_high)].concat());
    for (i, unit) in model.augment(&treatment).unwrap().iter().enumerate() {
        assert_eq!(unit.cate, fitted["cate_mean"].values[i]);
        assert_eq!(unit.fitted, fitted[if treatment[i] == 1.0 { "mu_1" } else { "mu_0" }].values[i]);
    }
    assert!(message(loaded.tidy(0.95)).contains("fitted in this program"));
    assert!(message(loaded.augment(&treatment)).contains("training rows"));
    expected.nothing_is_left();
    assert!(loaded.fit_results().unwrap().is_empty() && loaded.summary_values().unwrap().get("estimates").is_none());
    if scores.is_some() {
        assert!(message(model.bcf_effects(&nine, None, 0.95)).contains("propensity scores"));
    }
    assert!(message(model.bcf_effects(&nine, Some(&[0.5]), 0.95)).contains("per row"));
    let stopped = options(1).progress(|_| ControlFlow::Break(())).bart_machine_bcf(&x, &treatment, &y, &bcf);
    assert!(matches!(stopped, Err(Error::Interrupted)));
}

#[test]
fn a_causal_forest_with_estimated_scores() {
    causal_forest("bcf", None);
}

#[test]
fn a_causal_forest_with_given_scores() {
    causal_forest("bcf_given", Some(Data::new().numbers("x1").iter().map(|v| 0.3 + 0.4 * v).collect()));
}

#[test]
fn the_defaults_of_a_causal_forest_are_its_own() {
    let (mu, effect) = (Options::for_bcf(), BcfOptions::new());
    assert_eq!((mu.num_trees, mu.num_burn_in, mu.num_samples), (200, 500, 1000));
    assert_eq!((effect.num_effect_trees, effect.effect_alpha, effect.effect_beta, effect.effect_k), (50, 0.25, 3.0, 2.0));
}

#[test]
fn the_kinds_have_the_names_of_the_engine() {
    let kinds = [Kind::LinearPart, Kind::RandomIntercepts, Kind::Ordinal, Kind::Heteroskedastic, Kind::Bcf, Kind::Censored, Kind::LogResponse, Kind::Quantile];
    assert_eq!(kinds.map(Kind::name), ["linear_part", "random_intercepts", "ordinal", "heteroskedastic", "bcf", "censored", "log_response", "quantile"]);
}

#[test]
fn a_causal_forest_imputes_missing_covariates() {
    let data = Data::new();
    let (treatment, y) = (data.numbers("treatment"), data.numbers("y"));
    let x1: Vec<f64> = data.numbers("x1").iter().enumerate().map(|(i, &v)| if i % 7 == 0 { f64::NAN } else { v }).collect();
    let g: Vec<Option<&str>> = data.columns["g"].iter().enumerate().map(|(i, v)| (i % 9 != 0).then_some(v.as_str())).collect();
    let table = |rows: usize| {
        let x = Table::new().numbers("x1", x1[..rows].to_vec()).unwrap().numbers("x2", data.numbers("x2")[..rows].to_vec()).unwrap();
        x.factor_with_missing("g", &g[..rows]).unwrap()
    };
    let (x, options) = (table(data.n), Options::for_bcf().num_trees(10).num_burn_in(50).num_samples(20).num_chains(1).num_threads(2).seed(7));
    // given, as the last bits of estimated scores differ between the fit and its rows as new data
    let scores: Vec<f64> = data.numbers("x1").iter().map(|v| 0.3 + 0.4 * v).collect();
    let bcf = BcfOptions::new().num_effect_trees(5).propensity(scores.clone());
    assert!(bcf.impute);
    let model = options.bart_machine_bcf(&x, &treatment, &y, &bcf).unwrap();
    let missing = (x1.iter().filter(|v| v.is_nan()).count(), g.iter().filter(|v| v.is_none()).count());
    assert!(model.summary().unwrap().contains(&format!("missing values imputed: {} of x1, {} of g", missing.0, missing.1)));
    let effects = model.bcf_effects(&table(9), Some(&scores[..9]), 0.95).unwrap();
    assert!(effects["cate_mean"].values.iter().zip(&model.fit_results().unwrap()["cate_mean"].values).all(|(a, b)| (a - b).abs() < 1e-10));
    let gap = Table::new().numbers("x1", vec![0.5]).unwrap().numbers("x2", vec![f64::NAN]).unwrap().factor("g", &["a"]).unwrap();
    assert!(message(model.bcf_effects(&gap, Some(&scores[..1]), 0.95)).contains("\"x2\" has missing values here and had none"));
    let check = model.check_causal_assumptions(&x, &CausalAssumptionsOptions::new().k_folds(2)).unwrap();
    assert!(check.to_string().contains("x1"));
    let loaded = BcfModel::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert!(message(loaded.bcf_effects(&table(9), Some(&scores[..9]), 0.95)).contains("no models to impute"));
    let whole = data.first(9);
    assert_eq!(loaded.bcf_effects(&whole, Some(&scores[..9]), 0.95).unwrap(), model.bcf_effects(&whole, Some(&scores[..9]), 0.95).unwrap());
    assert!(message(options.bart_machine_bcf(&x, &treatment, &y, &bcf.impute(false))).contains("missing"));
}
