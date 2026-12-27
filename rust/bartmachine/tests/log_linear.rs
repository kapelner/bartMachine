//! The log-linear models (Murray 2021): counts (`bart_machine_count`) and `MulticlassMethod::Logit`, against what R gives (bindings/reference/log_linear,
//! make_log_linear_reference.R): the bytes of the files, every number with `==` and R's texts

use bartmachine::*;
use std::collections::HashMap;
use std::fmt::Debug;
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;
use std::process::Command;

type Columns = HashMap<String, Vec<String>>;
type Numbers = HashMap<String, Vec<f64>>;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

fn columns(kind: &str) -> Columns {
    let text = fs::read_to_string(folder(kind).join("data.csv")).unwrap();
    let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<Vec<String>> = lines.collect();
    names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|row| row[j].clone()).collect())).collect()
}

fn numbers(values: &[String]) -> Vec<f64> {
    values.iter().map(|v| v.parse().unwrap()).collect()
}

/// The first rows of the covariates; with holes, x2 is missing in the rows 0, 3, 6, ...
fn table(d: &Columns, rows: usize, holes: bool) -> Table<'static> {
    let x2: Vec<f64> = numbers(&d["x2"][..rows]).into_iter().enumerate().map(|(i, v)| if holes && i % 3 == 0 { f64::NAN } else { v }).collect();
    Table::new().numbers("x1", numbers(&d["x1"][..rows])).and_then(|t| t.numbers("x2", x2)).and_then(|t| t.factor("g", &d["g"][..rows])).unwrap()
}

fn reference(name: &str) -> Numbers {
    let text = fs::read_to_string(folder("log_linear").join(format!("{name}.txt"))).unwrap();
    text.lines()
        .map(|line| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        })
        .collect()
}

/// `text` is R's, the build time masked
fn same_text(name: &str, text: &str) {
    assert_eq!(masked(text).trim_end_matches('\n'), text_of(name), "{name}");
}
fn text_of(name: &str) -> String {
    let all = format!("\n{}", fs::read_to_string(folder("log_linear").join("messages.txt")).unwrap());
    let (_, rest) = all.split_once(&format!("\n== {name}\n")).unwrap();
    rest.split("\n== ").next().unwrap().trim_end_matches('\n').to_string()
}
fn masked(text: &str) -> String {
    let Some((before, rest)) = text.split_once("built in ") else { return text.to_string() };
    match rest.split_once(" secs") {
        Some((time, after)) if time.parse::<f64>().is_ok() => format!("{before}built in <time> secs{after}"),
        _ => text.to_string(),
    }
}

/// Every number `<prefix><what>` of the reference is that of `got`
fn same(want: &Numbers, prefix: &str, got: impl Fn(&str) -> Vec<f64>) {
    let names: Vec<&String> = want.keys().filter(|name| name.starts_with(prefix)).collect();
    assert!(!names.is_empty(), "{prefix}");
    for name in names {
        let values = got(&name[prefix.len()..]);
        assert_eq!(want[name].len(), values.len(), "{name}");
        assert!(want[name].iter().zip(&values).all(|(a, b)| a == b || (a.is_nan() && b.is_nan())), "{name}");
    }
}

fn message<T: Debug>(result: Result<T>) -> String {
    match result.unwrap_err() {
        Error::Invalid(message) => message,
        other => panic!("{other:?}"),
    }
}

fn settings() -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).num_threads(2)
}

#[test]
fn counts_are_rs() {
    let d = columns("log_linear");
    let exposure = numbers(&d["exposure"]);
    for (name, y, holes) in [("poisson", "y_poisson", false), ("negative_binomial", "y_nb", false), ("poisson_missing", "y_poisson", true)] {
        let (want, y, negative_binomial) = (reference(name), numbers(&d[y]), name == "negative_binomial");
        let mut o = settings();
        let mut w = WrapperOptions::new();
        if holes {
            o = o.use_missing_data(true).missing_indicators(true).k(3.0).cov_prior_vec([1.0, 2.0, 1.0, 1.0, 1.0, 1.0]).interaction_constraints([vec!["x1"], vec!["x2", "g"]]);
        } else {
            w = w.exposure(exposure.clone());
        }
        if negative_binomial {
            w = w.family(CountFamily::NegativeBinomial).prior_sd(0.7).dispersion_prior([4.0, 2.0]).conf_level(0.9);
        }
        let path = folder("log_linear").join(format!("{name}.bart"));
        let bytes = fs::read(&path).unwrap();
        let loaded = WrapperModel::try_from(bart_machine_load(&path).unwrap()).unwrap();
        same_text(&format!("{name}.loaded"), &loaded.summary().unwrap());
        assert!(loaded.fit_results().unwrap().is_empty());
        let mut models = vec![loaded];
        for threads in [1, 4] {
            let model = o.clone().num_threads(threads).bart_machine_count(&table(&d, 80, holes), &y, &w).unwrap();
            same_text(&format!("{name}.fit"), &model.summary().unwrap());
            let fitted = model.fit_results().unwrap();
            assert_eq!(fitted.is_empty(), !negative_binomial);
            if negative_binomial {
                assert_eq!(fitted["dispersion_trace"].dims, [101, 2]);
                assert!(fitted["dispersion_trace"].values == want["dispersion_trace"]);
            }
            models.push(model);
        }
        let first = table(&d, 10, holes);
        for model in &models {
            assert_eq!((model.kind(), model.kind().name().as_str()), (Kind::Count, "count"));
            assert!(model.to_bytes().unwrap() == bytes, "{name}");
            let expected = model.predict_count(&first, (!holes).then_some(&exposure[..10]), if negative_binomial { 0.9 } else { 0.95 }, true).unwrap();
            same(&want, "expected.", |what| expected[what].values.clone());
            let rates = model.predict_count(&first, None, 0.8, false).unwrap();
            assert!(rates.get("mean_draws").is_none());
            same(&want, "rates.", |what| rates[what].values.clone());
            let summary = model.summary_values().unwrap();
            same(&want, "summary.", |what| summary[if what == "n" { "num_rows" } else { what }].values.clone());
            assert_eq!(summary["negative_binomial"].values, [f64::from(negative_binomial)]);
            assert_eq!(summary["dispersion"].values, want.get("dispersion").cloned().unwrap_or_default());
        }
    }
}

#[test]
fn one_exposure_stands_for_all_rows_and_refusals() {
    let d = columns("log_linear");
    let (x, first, y, exposure) = (table(&d, 80, false), table(&d, 10, false), numbers(&d["y_poisson"]), numbers(&d["exposure"]));
    let model = WrapperModel::try_from(bart_machine_load(folder("log_linear").join("poisson.bart")).unwrap()).unwrap();
    assert_eq!(model.predict_count(&first, Some(&[10.0]), 0.95, true).unwrap(), model.predict_count(&first, Some(&[10.0; 10]), 0.95, true).unwrap());
    assert!(message(model.predict_count(&first, Some(&[0.0]), 0.95, false)).contains("exposure must be positive"));
    assert!(model.predict_count(&first, Some(&[1.0, 2.0]), 0.95, false).is_err());
    assert!(message(model.predict_hurdle(&first, 0.95, None, false)).contains("another kind"));
    let (o, w) = (settings(), WrapperOptions::new());
    let changed = |f: fn(f64) -> f64| y.iter().map(|&v| f(v)).collect::<Vec<f64>>();
    assert!(message(o.bart_machine_count(&x, &changed(|v| v + 0.5), &w)).contains("whole numbers"));
    assert!(message(o.bart_machine_count(&x, &changed(|v| -v), &w)).contains("not negative"));
    assert!(message(o.bart_machine_count(&x, &changed(|_| 0.0), &w)).contains("All counts are 0"));
    assert!(o.bart_machine_count(&x, &y[1..], &w).is_err());
    assert!(message(o.bart_machine_count(&table(&d, 80, true), &y, &w)).contains("missing"));
    for (part, bad) in [
        ("exposure must be positive", w.clone().exposure(exposure.iter().map(|v| -v).collect::<Vec<f64>>())),
        ("exposure", w.clone().exposure(&exposure[1..])),
        ("prior_sd", w.clone().prior_sd(0.0)),
        ("dispersion_prior", w.clone().dispersion_prior([0.0, 3.0])),
    ] {
        assert!(message(o.bart_machine_count(&x, &y, &bad)).contains(part), "{part}");
    }
    for (part, bad) in [
        ("does not support sample_k", settings().sample_k(true)),
        ("does not support num_warm_start", settings().num_warm_start(5)),
        ("does not support dispersed_starts", settings().dispersed_starts(true)),
        ("q is for the error variance", settings().q(0.99)),
    ] {
        assert!(message(bad.bart_machine_count(&x, &y, &w)).contains(part), "{part}");
    }
    assert!(matches!(o.progress(|_| ControlFlow::Break(())).bart_machine_count(&x, &y, &w), Err(Error::Interrupted)));
}

fn logit() -> MulticlassOptions {
    MulticlassOptions::new().multiclass_method(MulticlassMethod::Logit)
}
fn cv(want: &Numbers) -> CvOptions {
    CvOptions::new().num_trees_cvs([5, 10]).folds(Folds::FoldsVec(want["cv.folds"].iter().map(|&f| f as i32 - 1).collect()))
}

#[test]
fn logit_is_rs() {
    let (want, d) = (reference("logit"), columns("multiclass"));
    let (x, first, y) = (table(&d, 90, false), table(&d, 10, false), &d["y"]);
    let path = folder("log_linear").join("logit.bart");
    let bytes = fs::read(&path).unwrap();
    let loaded = MulticlassModel::try_from(bart_machine_load(&path).unwrap()).unwrap();
    same_text("logit.loaded", &loaded.summary().unwrap());
    let mut models = vec![loaded];
    for threads in [1, 4] {
        let model = settings().num_threads(threads).bart_machine_multiclass(&x, y, &logit()).unwrap();
        same_text("logit.fit", &model.summary().unwrap());
        let fitted = model.fit_results().unwrap();
        same(&want, "fit.", |what| fitted[what].values.clone());
        let diagnostics = model.bart_machine_convergence_diagnostics(Some(&x), &ConvergenceOptions::new().num_rows(5)).unwrap();
        same_text("logit.convergence", &diagnostics.text(10).unwrap());
        same(&want, "convergence.", |what| diagnostics.results()[what].values.clone());
        models.push(model);
    }
    let reversed: Vec<&String> = y.iter().rev().collect();
    for model in &models {
        assert_eq!((model.method(), model.kind(), model.summary_values().unwrap().multiclass_method), (MulticlassMethod::Logit, Kind::MulticlassLogit, Some("logit")));
        assert!(model.to_bytes().unwrap() == bytes);
        assert!(model.reference_class().is_none());
        assert_eq!(model.predict(&first).unwrap().as_slice(), &want["probabilities.mean"][..]);
        assert!(model.bart_machine_get_posterior(&first).unwrap().values == want["probabilities.draws"]);
        assert!(model.calc_credible_intervals(&first, 0.95).unwrap().values == want["credible_intervals"]);
        for (what, count_type) in [("importance", CountType::Splits), ("importance_trees", CountType::Trees)] {
            let got = model.investigate_var_importance(count_type).unwrap();
            assert_eq!(got.by_forest.as_slice(), &want[&format!("{what}.by_forest")][..]);
            assert_eq!(got.mean, want[&format!("{what}.mean")]);
            assert_eq!(got.forests, ["hi", "lo", "mid"]);
        }
        assert!(model.pd_plot(&x, "x1", &want["pd.values"], 0.95, false).unwrap().averages.values == want["pd.draws"]);
        let held_out = model.summary_held_out(&x, &reversed).unwrap();
        same(&want, "errors.", |what| held_out.values.values[what].values.clone());
    }
    let test = settings().cov_importance_test_multiclass(&x, y, &logit(), &["g"], 7).unwrap();
    assert_eq!((vec![test.fit], &test.permuted_fits, vec![test.p_value]), (want["test_g.fit"].clone(), &want["test_g.permuted_fits"], want["test_g.p_value"].clone()));
}

#[test]
fn cross_validation_of_logit_is_rs() {
    let (want, d) = (reference("logit"), columns("multiclass"));
    let (x, y) = (table(&d, 90, false), &d["y"]);
    let fit = settings().bart_machine_multiclass_cv(&x, y, &logit(), &cv(&want)).unwrap();
    assert_eq!(fit.model.method(), MulticlassMethod::Logit);
    assert!(fit.cv_stats["k"].values.iter().all(|k| [1.0, 2.0, 3.5].contains(k)) && fit.cv_stats["k"].values.len() == 6);
    let mean = fit.model.predict(&table(&d, 10, false)).unwrap();
    same(&want, "cv.", |what| match what {
        "folds" => fit.folds.iter().map(|&f| f64::from(f) + 1.0).collect(),
        "mean" => mean.as_slice().to_vec(),
        _ => fit.cv_stats[what].values.clone(),
    });
    for (part, bad) in [
        ("does not support sample_k", settings().sample_k(true)),
        ("does not support num_warm_start", settings().num_warm_start(5)),
        ("does not support dispersed_starts", settings().dispersed_starts(true)),
    ] {
        assert!(message(bad.bart_machine_multiclass(&x, y, &logit())).contains(part), "{part}");
        let refused = bad.bart_machine_multiclass_cv(&x, y, &logit(), &cv(&want)).map(|_| ());
        assert!(message(refused).contains(part), "{part}");
    }
    assert!(message(settings().bart_machine_multiclass(&x, y, &logit().reference_class("lo"))).contains("only"));
    assert!(message(settings().bart_machine_multiclass(&x, y, &logit().class_order(&["lo", "hi"]))).contains("only"));
}

/// What `verbose` prints: the test harness does not say what a test prints, so the test runs itself again as another program
const TALK: &str = "BARTMACHINE_TEST_LOG_LINEAR";

#[test]
fn messages_are_rs() {
    let (want, d) = (reference("logit"), columns("multiclass"));
    let x = table(&d, 90, false);
    let options = settings().verbose(true);
    match std::env::var(TALK).as_deref() {
        Ok("fit") => drop(options.bart_machine_multiclass(&x, &d["y"], &logit()).unwrap()),
        Ok("cv") => drop(options.bart_machine_multiclass_cv(&x, &d["y"], &logit(), &cv(&want)).unwrap()),
        _ => {
            for (what, name) in [("fit", "logit.messages"), ("cv", "logit.cv")] {
                let output = Command::new(std::env::current_exe().unwrap()).args(["messages_are_rs", "--exact", "--nocapture"]).env(TALK, what).output().unwrap();
                let said = String::from_utf8(output.stdout).unwrap();
                assert!(output.status.success() && said.contains(&text_of(name)), "{said}");
            }
        }
    }
}
