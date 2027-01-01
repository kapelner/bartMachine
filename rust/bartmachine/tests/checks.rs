//! The checks of the assumptions about the noise, the list of summary(), `glance`, `tidy` and `augment` against bindings/reference/checks (what R gives:
//! make_checks_reference.R): numbers with `==` but the p-values of R's own shapiro.test() and t.test(), texts line for line

use bartmachine::*;
use std::collections::HashMap;
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;
use std::process::Command;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

struct Expected(HashMap<String, Vec<f64>>);

impl Expected {
    fn new(kind: &str) -> Self {
        let text = fs::read_to_string(folder("checks").join(format!("{kind}.txt"))).unwrap();
        let line = |line: &str| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        };
        Expected(text.lines().map(line).collect())
    }
    fn near(&self, name: &str, got: &[f64], tolerance: f64) {
        let want = &self.0.get(name).unwrap_or_else(|| panic!("there is no {name}"));
        assert_eq!(want.len(), got.len(), "{name}");
        for (a, b) in want.iter().zip(got) {
            assert!(a == b || (a.is_nan() && b.is_nan()) || (a - b).abs() <= tolerance * a.abs(), "{name}: {b:?}, R {a:?}");
        }
    }
    fn same(&self, name: &str, got: impl IntoIterator<Item = f64>) {
        self.near(name, &got.into_iter().collect::<Vec<_>>(), 0.0);
    }
    fn checks(&self, name: &str, got: &AssumptionChecks) {
        const TESTS: [&str; 12] = [
            "breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates",
            "shapiro_wilk", "t_test_mean_zero",
        ];
        let of = |what: &str, value: &dyn Fn(&AssumptionTest) -> f64, tolerance: f64| {
            self.near(&format!("{name}.{what}"), &got.tests.iter().map(value).collect::<Vec<_>>(), tolerance);
        };
        let tolerance = if name.starts_with("normality") { 1e-9 } else { 0.0 };
        of("test", &|t| TESTS.iter().position(|&n| n == t.test).unwrap() as f64, 0.0);
        of("statistic", &|t| t.statistic, tolerance);
        of("p_value", &|t| t.p_value, tolerance);
        of("n", &|t| t.n as f64, 0.0);
        if name.starts_with("normality") {
            assert!(got.tests.iter().all(|t| t.df.is_none()));
        } else {
            of("df", &|t| t.df.unwrap_or(f64::NAN), 0.0);
        }
        // the residuals of the models with additions to the sampler, which R takes from its own sums: normality_<model>
        self.near(&format!("{name}.residuals"), &got.residuals, if name.starts_with("normality_") { 1e-12 } else { 0.0 });
    }
    /// Every number of the reference is there, and nothing else is but the time of the build and, of a loaded model, the threads.
    fn summary(&self, name: &str, got: &SummaryValues) {
        let names: Vec<&str> = self.0.keys().filter_map(|key| key.strip_prefix(name)?.strip_prefix('.')).collect();
        assert!(!names.is_empty(), "{name}");
        for what in &names {
            self.near(&format!("{name}.{what}"), &got.values[*what].values, if what.ends_with("_p_val") { 1e-9 } else { 0.0 });
        }
        for array in got.values.iter() {
            assert!(names.contains(&array.name.as_str()) || ["time_to_build", "num_cores"].contains(&array.name.as_str()), "{name}: {}", array.name);
        }
        assert_eq!(got.version, engine_version());
    }
}

impl Expected {
    /// The errors at data given as test data, in the list and in the text; `without`: the text of the summary without them
    fn held_out(&self, name: &str, got: &HeldOutSummary, without: &str) {
        let names: Vec<&str> = self.0.keys().filter_map(|key| key.strip_prefix(name)?.strip_prefix('.')).collect();
        assert_eq!(names.len(), 3, "{name}");
        for what in names {
            self.near(&format!("{name}.{what}"), &got.values.values[what].values, 0.0);
        }
        assert!(got.text.contains("held-out statistics (n = ") && !got.text.contains("held-out error:"), "{}", got.text);
        assert!(without.contains("held-out error:"), "{without}");
    }
}

/// The columns of a data.csv
fn columns(kind: &str) -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(folder(kind).join("data.csv")).unwrap();
    let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<_> = lines.collect();
    names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect()
}

fn numbers(texts: &[String]) -> Vec<f64> {
    texts.iter().map(|v| if v.is_empty() { f64::NAN } else { v.parse().unwrap() }).collect()
}

fn table(d: &HashMap<String, Vec<String>>, group: &str) -> Table<'static> {
    let t = Table::new().numbers("x1", numbers(&d["x1"])).unwrap().numbers("x2", numbers(&d["x2"])).unwrap();
    t.factor_with_missing(group, &d[group].iter().map(|g| Some(g.as_str()).filter(|g| !g.is_empty())).collect::<Vec<_>>()).unwrap()
}

/// The settings of the reference models
fn small(seed: i32) -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).num_threads(2).seed(seed)
}

fn reference(kind: &str) -> (Table<'static>, Model) {
    let d = columns(kind);
    let x = table(&d, "group");
    let model = if kind == "regression" {
        small(11).bart_machine(&x, &numbers(&d["y"]))
    } else {
        small(12).use_missing_data(true).missing_indicators(true).bart_machine(&x, Response::classes(&d["y"]).unwrap())
    };
    (x, model.unwrap())
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

#[test]
fn the_checks_of_the_noise_are_rs() {
    let (want, d) = (Expected::new("regression"), columns("regression"));
    let (x, mut model) = reference("regression");
    let y = numbers(&d["y"]);
    let quick = HomoskedasticityOptions::new().num_permutations(19).num_trees(5).seed(3);
    let places = Matrix::from_columns(y.len(), 2, [numbers(&d["x1"]), numbers(&d["x2"])].concat());
    let few = IndependenceOptions::new().num_permutations(99).bart_permutations(19).num_trees(5).seed(4);
    let along = few.clone().order(want.0["order"].clone()).groups(&d["group"]).coordinates(places);
    for threads in [1, 3] {
        model.set_num_threads(threads);
        let checks = model.check_assumption_homoskedasticity(&x, &quick).unwrap();
        want.checks("homoskedasticity", &checks);
        for ((y, f), e) in y.iter().zip(checks.fitted.as_ref().unwrap()).zip(&checks.residuals) {
            assert!((y - f - e).abs() < 1e-12);
        }
        want.checks("homoskedasticity_folds", &model.check_assumption_homoskedasticity(&x, &quick.clone().residuals(Residuals::OutOfFold).k_folds(4)).unwrap());
        want.checks("independence", &model.check_assumption_independence(&along).unwrap());
    }
    let white = model.check_assumption_homoskedasticity(&x, &quick.clone().tests(["white"])).unwrap();
    assert!(white.tests.len() == 1 && white.test("white").is_some() && white.test("bart").is_none());
    let some = model.check_assumption_independence(&along.clone().tests(["morans_i", "ljung_box"]).max_lag(3).k_neighbors(4)).unwrap();
    want.checks("independence_some", &some);
    assert_eq!(some.tests.iter().map(|t| t.structure.as_str()).collect::<Vec<_>>(), ["order", "coordinates"]);
    assert!(some.fitted.is_none());
    // the plots, drawn unless turned off, with the same tests
    let title = |checks: &AssumptionChecks, part: &str| assert!(checks.figure.as_ref().unwrap().to_json().unwrap().contains(part), "{part}");
    let normality = model.check_assumption_error_normality(&NormalityOptions::new()).unwrap();
    want.checks("normality", &normality);
    title(&normality, "Assessment of Normality");
    let quiet = model.check_assumption_error_normality(&NormalityOptions::new().plot(false)).unwrap();
    assert!(quiet.figure.is_none() && quiet.tests == normality.tests);
    let quiet = model.check_assumption_homoskedasticity(&x, &quick.clone().plot(false)).unwrap();
    want.checks("homoskedasticity", &quiet);
    assert!(quiet.figure.is_none() && some.figure.is_none());
    let drawn = model.check_assumption_homoskedasticity(&x, &quick).unwrap();
    title(&drawn, "Fitted Values");
    let in_sample = drawn.figure.unwrap().to_json().unwrap();
    // the plot shows the residuals that were tested, in sample or out of fold
    for residuals in [Residuals::InSample, Residuals::OutOfFold] {
        for against in [plot::Against::Fitted, plot::Against::Response] {
            let checks = model.check_assumption_homoskedasticity(&x, &quick.clone().residuals(residuals).k_folds(4).hetero_plot(against)).unwrap();
            let mut at = checks.fitted.unwrap();
            if against == plot::Against::Response {
                at.iter_mut().zip(&checks.residuals).for_each(|(f, e)| *f += e);
            }
            let (got, by_hand) = (checks.figure.unwrap().to_json().unwrap(), plot::check_assumption_homoskedasticity(&at, &checks.residuals, against).unwrap());
            assert_eq!(got, by_hand.to_json().unwrap());
            assert_eq!(got.contains("Actual Values"), against == plot::Against::Response);
            assert_eq!(got == in_sample, (residuals, against) == (Residuals::InSample, plot::Against::Fitted));
        }
    }
    assert!(message(model.check_assumption_homoskedasticity(&x, &quick.clone().residuals(Residuals::OutOfFold).k_folds(1))).contains("k_folds"));

    assert!(message(model.check_assumption_homoskedasticity(&x, &quick.clone().tests(["levene"]))).contains("there is no test"));
    assert!(message(model.check_assumption_homoskedasticity(&x, &quick.clone().tests(["ljung_box"]))).contains("ljung_box"));
    assert!(message(model.check_assumption_independence(&few)).contains("structure"));
    assert!(message(model.check_assumption_independence(&few.clone().order([1.0, 2.0]))).contains("per training row"));
    let stop = Stop::new();
    stop.request();
    assert!(matches!(stop.run(|| model.check_assumption_homoskedasticity(&x, &quick)), Err(Error::Interrupted)));
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert!(message(loaded.check_assumption_error_normality(&NormalityOptions::new())).contains("loaded model"));
    assert!(message(loaded.check_assumption_independence(&along)).contains("loaded model"));
}

#[test]
fn summary_glance_and_tidy_are_rs() {
    for kind in ["regression", "classification"] {
        let (want, (training, model)) = (Expected::new(kind), reference(kind));
        let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
        let summary = model.summary_values(0.5).unwrap();
        want.summary("summary", &summary);
        assert_eq!((summary.pred_type, summary.rhat_of), (kind, Some("f(x)")));
        assert!(summary.values["time_to_build"].values[0] >= 0.0);
        // the errors of predictions of the training data are R's in-sample ones, but for the last bits: the summary's are of the sampler's own sums
        let d = columns(kind);
        if kind == "regression" {
            let e = model.bart_predict_for_test_data(&training, numbers(&d["y"]), 0.5).unwrap().regression_errors.unwrap();
            want.near("summary.L1_err", &[e.l1], 1e-12);
            want.near("summary.L2_err", &[e.l2], 1e-12);
            want.near("summary.rmse", &[e.rmse], 1e-12);
        } else {
            let counts = model.bart_predict_for_test_data(&training, Response::classes(&d["y"]).unwrap(), 0.5).unwrap().classification_errors.unwrap().counts;
            let m = &want.0["summary.confusion_matrix"];
            assert_eq!([m[0], m[1], m[3], m[4]], [counts[0][0], counts[1][0], counts[0][1], counts[1][1]].map(f64::from));
        }
        want.summary("summary_loaded", &loaded.summary_values(0.5).unwrap());
        let g = model.glance().unwrap();
        for (what, value) in [
            ("nobs", g.nobs.map(|n| n as f64)),
            ("num_predictors", Some(g.num_predictors as f64)),
            ("num_trees", Some(g.num_trees as f64)),
            ("num_samples", Some(g.num_samples as f64)),
            ("num_chains", Some(g.num_chains as f64)),
            ("rhat", g.rhat),
            ("sigma", g.sigma),
            ("rmse", g.rmse),
            ("r.squared", g.r_squared),
            ("misclassification_error", g.misclassification_error),
        ] {
            assert_eq!(value, want.0.get(&format!("glance.{what}")).map(|v| v[0]), "{kind} {what}");
        }
        let g = loaded.glance().unwrap();
        assert_eq!((g.nobs, g.rmse, g.misclassification_error), (None, None, None));
        for (name, count_type) in [("tidy", CountType::Splits), ("tidy_trees", CountType::Trees)] {
            let (rows, names) = (model.tidy(count_type).unwrap(), model.feature_names());
            want.same(&format!("{name}.term"), rows.iter().map(|r| names.iter().position(|n| *n == r.term).unwrap() as f64));
            want.same(&format!("{name}.inclusion_proportion"), rows.iter().map(|r| r.inclusion_proportion));
            want.same(&format!("{name}.count"), rows.iter().map(|r| r.count as f64));
        }
        let held_out = if kind == "regression" {
            let y: Vec<f64> = numbers(&d["y"]).into_iter().rev().collect();
            assert!(message(model.summary_held_out(&training, &y[1..], 0.5)).contains("rows"));
            model.summary_held_out(&training, &y, 0.5)
        } else {
            let y: Vec<&String> = d["y"].iter().rev().collect();
            model.summary_held_out(&training, Response::test_classes(&y), 0.5)
        }
        .unwrap();
        want.held_out("errors", &held_out, &model.summary().unwrap());
        let lines = |text: &str| text.lines().filter(|line| !line.starts_with("built in")).map(String::from).collect::<Vec<_>>();
        assert_eq!(lines(&held_out.text), lines(&fs::read_to_string(folder(kind).join("summary_held_out.txt")).unwrap()));
        if kind == "classification" {
            assert!(message(model.check_assumption_error_normality(&NormalityOptions::new())).contains("regression"));
            assert!(message(model.summary_values(1.0)).contains("prob_rule"));
        }
    }
}

#[test]
fn tidy_and_augment_of_a_causal_model_are_rs() {
    let (want, d) = (Expected::new("causal"), columns("wrappers"));
    let loaded = WrapperModel::try_from(bartmachine::bart_machine_load(folder("wrappers").join("causal.bart")).unwrap()).unwrap();
    for (name, level) in [("tidy", 0.95), ("tidy_80", 0.8)] {
        let rows = loaded.tidy(level).unwrap();
        assert_eq!(rows.iter().map(|r| r.term).collect::<Vec<_>>(), ["ATE", "ATT", "ATC"]);
        want.same(&format!("{name}.estimate"), rows.iter().map(|r| r.estimate));
        want.same(&format!("{name}.std.error"), rows.iter().map(|r| r.std_error));
        want.same(&format!("{name}.conf.low"), rows.iter().map(|r| r.conf_low));
        want.same(&format!("{name}.conf.high"), rows.iter().map(|r| r.conf_high));
        want.same(&format!("{name}.n"), rows.iter().map(|r| r.n as f64));
    }
    let z = numbers(&d["treatment"]);
    let fitted = small(7).bart_machine_causal(&table(&d, "g"), &z, &numbers(&d["y"]), &WrapperOptions::new()).unwrap();
    let fit = fitted.fit_results().unwrap();
    let rows = fitted.augment(&z).unwrap();
    assert_eq!(rows.len(), z.len());
    for (i, u) in rows.iter().enumerate() {
        assert_eq!(u.fitted, fit[if z[i] == 1.0 { "mu_1" } else { "mu_0" }].values[i]);
        assert_eq!((u.treatment, u.cate, u.cate_upper), (z[i], fit["cate_mean"].values[i], fit["cate_upper"].values[i]));
    }
    assert!(message(loaded.augment(&z)).contains("training rows"));
    assert!(message(fitted.augment(&z[..1])).contains("1 values"));
    assert!(message(WrapperModel::try_from(bartmachine::bart_machine_load(folder("wrappers").join("hurdle.bart")).unwrap()).unwrap().tidy(0.95)).contains("causal"));
}

const EXTENDED: [(&str, &str); 5] = [
    ("mixed", "regression"),
    ("mixed_class", "classification"),
    ("censored", "regression"),
    ("ordinal", "ordinal"),
    ("heteroskedastic", "regression"),
];

fn extended(name: &str, verbose: bool) -> ExtendedModel {
    let d = columns("wrappers");
    let (x, y, parts, options) = (table(&d, "g"), numbers(&d["y"]), ExtendedOptions::new(), small(7).verbose(verbose));
    let fitted = match name {
        "mixed" => options.bart_machine_extended(&x, &y, &parts.linear_covariates(["x2"]).random_intercepts("g")),
        "mixed_class" => options.bart_machine_extended(&x, Response::classes(&d["event"]).unwrap(), &parts.random_intercepts("g")),
        "censored" => {
            let text = fs::read_to_string(folder("extended").join("censored_response.txt")).unwrap();
            let times: Vec<f64> = text.split_whitespace().skip(1).map(|v| v.parse().unwrap()).collect();
            options.bart_machine_extended(&x, &times, &parts.censored(d["event"].iter().map(|e| e == "0").collect::<Vec<_>>()))
        }
        "ordinal" => {
            let labels: Vec<&str> = y.iter().map(|&v| if v <= 0.8 { "low" } else if v <= 1.6 { "mid" } else { "high" }).collect();
            options.bart_machine_ordinal(&x, &labels, &["low", "mid", "high"], &parts.linear_covariates(["x2"]))
        }
        "of_log" => options.response_transform(ResponseTransform::Log).bart_machine_extended(&x, &numbers(&d["time"]), &parts),
        "interval" => {
            let upper: Vec<f64> = y.iter().enumerate().map(|(i, v)| if i % 3 == 0 { v + 0.5 } else { *v }).collect();
            options.bart_machine_extended(&x, &y, &parts.linear_covariates(["x2"]).y_upper(upper))
        }
        "ordinal_cloglog" => {
            let labels: Vec<&str> = y.iter().map(|&v| if v <= 0.8 { "low" } else if v <= 1.6 { "mid" } else { "high" }).collect();
            options.bart_machine_ordinal(&x, &labels, &["low", "mid", "high"], &parts.ordinal_link(OrdinalLink::Cloglog))
        }
        "mixed_options" => options
            .num_trees(7)
            .dispersed_starts(true)
            .thin(2)
            .num_cuts(20)
            .sig_sq_est(2.0)
            .use_missing_data(true)
            .missing_indicators(true)
            .bart_machine_extended(&x, &y, &parts.random_intercepts("g")),
        _ => options.bart_machine_extended(&x, &y, &parts.heteroskedastic(true).num_variance_trees(5)),
    };
    fitted.unwrap()
}

#[test]
fn held_out_errors_of_the_extended_models_are_rs() {
    let (want, d) = (Expected::new("extended"), columns("wrappers"));
    let x = table(&d, "g");
    let y: Vec<f64> = numbers(&d["y"]).into_iter().rev().collect();
    let time: Vec<f64> = numbers(&d["time"]).into_iter().rev().collect();
    let levels: Vec<&str> = y.iter().map(|&v| if v <= 0.8 { "low" } else if v <= 1.6 { "mid" } else { "high" }).collect();
    let event: Vec<&String> = d["event"].iter().rev().collect();
    for name in ["mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log"] {
        let model = extended(name, false);
        let got = match name {
            "mixed_class" => model.summary_held_out(&x, Response::test_classes(&event)),
            "ordinal" => model.summary_held_out(&x, Response::test_classes(&levels)),
            "of_log" => model.summary_held_out(&x, &time),
            _ => model.summary_held_out(&x, &y),
        };
        let got = got.unwrap();
        want.held_out(&format!("errors_{name}"), &got, &model.summary().unwrap());
        assert_eq!(got.text.contains("on the scale of y"), name == "of_log");
    }
    let censored = extended("censored", false);
    assert!(!censored.summary().unwrap().contains("held-out error:"));
    assert!(message(censored.summary_held_out(&x, &y)).contains("censored"));
}

#[test]
fn summaries_of_the_other_models_are_rs() {
    let want = Expected::new("extended");
    for (name, pred_type) in EXTENDED {
        let model = extended(name, false);
        let summary = model.summary_values().unwrap();
        want.summary(&format!("summary_{name}"), &summary);
        assert_eq!((summary.pred_type, model.glance().unwrap().nobs), (pred_type, Some(80)));
        if name == "mixed" {
            // R's plot_y_vs_yhat() of such a model
            let d = columns("wrappers");
            let at = model.predict(&table(&d, "g"), 0.95, false).unwrap();
            let ends = at["prediction_lower"].values.iter().zip(&at["prediction_upper"].values);
            let future: Vec<Interval> = ends.map(|(&lower, &upper)| Interval { lower, upper }).collect();
            let figure = plot::plot_y_vs_yhat(&numbers(&d["y"]), &at["mean"].values, Some((&future, plot::Intervals::Prediction)), 0.95, true).unwrap();
            assert!(figure.png(300, 200, 1.0).unwrap().len() > 1000);
        }
        if pred_type == "regression" {
            let checks = model.check_assumption_error_normality(&NormalityOptions::new()).unwrap();
            want.checks(&format!("normality_{name}"), &checks);
            let tests = checks.tests;
            want.near(&format!("summary_{name}.normality_p_val"), &[tests[0].p_value], 1e-9);
            want.near(&format!("summary_{name}.zero_mean_p_val"), &[tests[1].p_value], 1e-9);
            let refused = model.trees().unwrap().check_assumption_homoskedasticity(&table(&columns("wrappers"), "g"), &HomoskedasticityOptions::new());
            assert!(message(refused).contains("linear part"));
        } else {
            assert!(message(model.check_assumption_error_normality(&NormalityOptions::new())).contains("regression"));
        }
    }
    let (want, d) = (Expected::new("multiclass"), columns("multiclass"));
    for (name, options) in [
        ("sequential", MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential).class_order(&["lo", "mid", "hi"])),
        ("probit_independent", MulticlassOptions::new()),
        ("probit", MulticlassOptions::new().multiclass_method(MulticlassMethod::Probit).reference_class("lo")),
    ] {
        let model = small(7).bart_machine_multiclass(&table(&d, "g"), &d["y"], &options).unwrap();
        let summary = model.summary_values().unwrap();
        let reversed: Vec<&String> = d["y"].iter().rev().collect();
        want.held_out(&format!("errors_{name}"), &model.summary_held_out(&table(&d, "g"), &reversed).unwrap(), &model.summary().unwrap());
        want.summary(&format!("summary_{name}"), &summary);
        assert_eq!((summary.pred_type, summary.multiclass_method, summary.classes.len()), ("multiclass", Some(name), 3));
    }
}

#[test]
fn importance_partial_dependence_and_the_permutation_test_of_a_multiclass_model_are_rs() {
    let (want, d) = (Expected::new("multiclass"), columns("multiclass"));
    let (x, y) = (table(&d, "g"), &d["y"]);
    for (name, options, forests) in [
        (
            "sequential",
            MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential).class_order(&["lo", "mid", "hi"]),
            vec!["lo vs later", "mid vs later"],
        ),
        ("probit_independent", MulticlassOptions::new(), vec!["hi", "lo", "mid"]),
        ("probit", MulticlassOptions::new().multiclass_method(MulticlassMethod::Probit).reference_class("lo"), vec!["hi", "mid"]),
    ] {
        let model = small(7).bart_machine_multiclass(&x, y, &options).unwrap();
        let loaded = MulticlassModel::from_bytes(&model.to_bytes().unwrap()).unwrap();
        for (what, count_type) in [("importance", CountType::Splits), ("importance_trees", CountType::Trees)] {
            let got = model.investigate_var_importance(count_type).unwrap();
            assert_eq!(got, loaded.investigate_var_importance(count_type).unwrap());
            assert_eq!((&got.features, &got.forests), (&model.feature_names(), &forests.iter().map(|f| f.to_string()).collect()));
            let mut term: Vec<usize> = (0..got.mean.len()).collect();
            term.sort_by(|&a, &b| got.mean[b].total_cmp(&got.mean[a]));
            want.same(&format!("{what}_{name}.term"), term.iter().map(|&j| j as f64));
            want.same(&format!("{what}_{name}.mean"), term.iter().map(|&j| got.mean[j]));
            want.same(&format!("{what}_{name}.by_forest"), term.iter().flat_map(|&j| got.by_forest.column(j).iter().copied()));
            let figure = plot::investigate_var_importance_multiclass(&got, term.len()).unwrap();
            assert!(figure.to_json().unwrap().contains("average over the forests") && figure.png(300, 200, 1.0).unwrap().len() > 1000);
        }
        let values = &want.0[&format!("pd_{name}.values")];
        for m in [&model, &loaded] {
            let dependence = m.pd_plot(&x, "x1", values, 0.95, true).unwrap();
            let averages = &dependence.averages;
            assert_eq!(averages.dims, [3, 100, 3]);
            want.same(&format!("pd_{name}.draws"), averages.values.iter().copied());
            assert_eq!(&dependence.values, values);
            assert_eq!(dependence.figure.unwrap().to_json().unwrap().matches("class probability").count(), 3);
            let quiet = m.pd_plot(&x, "x1", values, 0.95, false).unwrap();
            assert!(quiet.figure.is_none() && quiet.averages == *averages);
        }
        assert!(message(model.pd_plot(&x, "x9", values, 0.95, true)).contains("x9"));
        for (what, permuted) in [("test_g", &["g"][..]), ("test_all", &[])] {
            for threads in [1, 2] {
                let mut shares = Vec::new();
                let report = |share| {
                    shares.push(share);
                    ControlFlow::Continue(())
                };
                let test = small(7).num_threads(threads).progress(report).cov_importance_test_multiclass(&x, y, &options, permuted, 7).unwrap();
                want.same(&format!("{what}_{name}.fit"), [test.fit]);
                want.same(&format!("{what}_{name}.permuted_fits"), test.permuted_fits.iter().copied());
                want.same(&format!("{what}_{name}.p_value"), [test.p_value]);
                assert!(shares.windows(2).all(|w| w[0] <= w[1]) && shares.last() == Some(&1.0));
                let figure = plot::cov_importance_test_multiclass(&test, "bartMachine omnibus test for covariate importance (multiclass)").unwrap();
                assert!(figure.to_json().unwrap().contains("Null Samples of Multiclass Brier Scores"));
            }
        }
        assert!(message(small(7).cov_importance_test_multiclass(&x, y, &options, &["x9"], 7)).contains("x9"));
        assert!(small(7).cov_importance_test_multiclass(&x, y, &options, &[], 0).is_err());
        let stopped = small(7).progress(|_| ControlFlow::Break(())).cov_importance_test_multiclass(&x, y, &options, &[], 7);
        assert!(matches!(stopped, Err(Error::Interrupted)));
    }
}

/// The ATE of a causal forest that leaves flagged units out is over the others, as the ATT and the ATC
#[test]
fn tidy_of_a_causal_forest_without_flagged_units_is_rs() {
    let (want, d) = (Expected::new("causal"), columns("wrappers"));
    let mut bcf = BcfOptions::new().num_effect_trees(5).overlap_cut(0.1).exclude_flagged(true);
    bcf.propensity = Some(numbers(&d["x1"]).iter().map(|v| 0.3 + 0.4 * v).collect());
    let options = Options::for_bcf().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).num_threads(2).seed(7);
    let model = options.bart_machine_bcf(&table(&d, "g"), &numbers(&d["treatment"]), &numbers(&d["y"]), &bcf).unwrap();
    let summary = model.summary_values().unwrap();
    want.same("forest.num_flagged", summary["num_flagged"].values.iter().copied());
    assert_ne!(summary["ate_draws"].values, summary["averaged_ate_draws"].values);
    for (name, conf_level) in [("forest", 0.95), ("forest_80", 0.8)] {
        let rows = model.tidy(conf_level).unwrap();
        want.same(&format!("{name}.estimate"), rows.iter().map(|r| r.estimate));
        want.same(&format!("{name}.std.error"), rows.iter().map(|r| r.std_error));
        want.same(&format!("{name}.conf.low"), rows.iter().map(|r| r.conf_low));
        want.same(&format!("{name}.conf.high"), rows.iter().map(|r| r.conf_high));
        want.same(&format!("{name}.n"), rows.iter().map(|r| r.n as f64));
    }
}

const TALK: &str = "BARTMACHINE_TEST_CHECKS_TALK";

/// Not a test of its own: `what_verbose_fits_print` runs it in a process of its own, to read what it prints
#[test]
fn talk() {
    let Ok(what) = std::env::var(TALK) else { return };
    println!("BEGIN");
    eprintln!("BEGIN");
    if let Some(name) = what.strip_prefix("named ") {
        let d = columns("wrappers");
        let x = Table::new().numbers(name, numbers(&d["x1"])).unwrap();
        let o = Options::new().num_trees(5).num_burn_in(5).num_samples(10).num_chains(1).seed(7);
        let (z, y) = (numbers(&d["treatment"]), numbers(&d["y"]));
        if name == "propensity" {
            drop(o.bart_machine_bcf_no_wait(&x, &z, &y, &BcfOptions::new()).unwrap().bart_machine_wait().unwrap());
        } else {
            let file = o.bart_machine_causal(&x, &z, &y, &WrapperOptions::new()).unwrap().to_bytes().unwrap();
            drop(from_bytes(&file).unwrap()); // without the warning
        }
    } else if let Some(scores) = what.trim_end_matches(" quiet").strip_prefix("bcf") {
        let d = columns("wrappers");
        let mut bcf = BcfOptions::new().num_effect_trees(2);
        bcf.propensity = (scores == "_given").then(|| vec![0.5; 80]);
        let options = Options::for_bcf().num_trees(5).num_burn_in(5).num_samples(10).num_chains(1).seed(7).verbose(!what.ends_with(" quiet"));
        drop(options.bart_machine_bcf(&table(&d, "g"), &numbers(&d["treatment"]), &numbers(&d["y"]), &bcf).unwrap());
    } else {
        drop(extended(what.trim_end_matches(" quiet"), !what.ends_with(" quiet")));
    }
    println!("END");
    eprintln!("END");
}

#[test]
fn what_verbose_fits_print() {
    let all = format!("\n{}", fs::read_to_string(folder("checks").join("messages.txt")).unwrap());
    let texts: HashMap<&str, &str> = all.split("\n== ").skip(1).map(|part| part.split_once('\n').unwrap()).collect();
    let said = |what: &str| {
        let output = Command::new(std::env::current_exe().unwrap()).args(["--exact", "talk", "--nocapture"]).env(TALK, what).output().unwrap();
        assert!(output.status.success(), "{what}: {}", String::from_utf8_lossy(&output.stderr));
        let between = |bytes: Vec<u8>| {
            let text = String::from_utf8(bytes).unwrap();
            text.split_once("BEGIN\n").unwrap().1.split_once("END\n").unwrap().0.trim_end_matches('\n').to_string()
        };
        (between(output.stdout), between(output.stderr))
    };
    for what in EXTENDED.map(|(name, _)| name).into_iter().chain(["interval", "ordinal_cloglog", "bcf"]) {
        assert_eq!(said(what), (texts[what].trim_end_matches('\n').to_string(), String::new()), "{what}");
    }
    // a response of f64 is never integer, so R's line on it does not come
    let options = texts["mixed_options"].replace("Warning: The response y is integer, bartMachine will run regression.\n", "");
    assert_eq!(said("mixed_options"), (options.trim_end_matches('\n').to_string(), String::new()));
    for what in EXTENDED.map(|(name, _)| format!("{name} quiet")).into_iter().chain(["interval quiet", "ordinal_cloglog quiet", "mixed_options quiet", "bcf_given", "bcf quiet"].map(String::from)) {
        assert_eq!(said(&what), (String::new(), String::new()), "{what}");
    }
}

/// On the standard error and always, here of options that are not verbose
#[test]
fn a_covariate_with_the_name_of_an_added_column_is_told() {
    for name in ["treatment", "propensity"] {
        let output = Command::new(std::env::current_exe().unwrap()).args(["--exact", "talk", "--nocapture"]).env(TALK, format!("named {name}")).output().unwrap();
        let text = String::from_utf8(output.stderr).unwrap();
        assert!(output.status.success(), "{text}");
        assert_eq!(text.matches(&format!("\"{name}\" is called \"x_{name}\"")).count(), 1, "{text}");
    }
}

#[test]
fn the_build_of_the_engine() {
    let info = bart_machine_build_info().unwrap();
    assert_eq!(info.keys().map(String::as_str).collect::<Vec<_>>(), ["compiler", "fast_math", "kernels", "openmp", "version"]);
    assert_eq!(info["version"], engine_version());
}

#[test]
fn the_choice_of_a_gpu() {
    set_bart_machine_gpu("off").unwrap();
    assert_eq!(bart_machine_gpu_status().unwrap(), "CPU (no GPU was asked for)");
    set_bart_machine_gpu("auto").unwrap();
    assert!(!bart_machine_gpu_status().unwrap().is_empty());
    assert!(bart_machine_gpu_devices().unwrap().iter().all(|gpu| gpu.memory > 0));
    assert!(set_bart_machine_gpu("cuda").unwrap_err().to_string().contains("gpu must be auto, off"));
    set_bart_machine_gpu("off").unwrap();
}
