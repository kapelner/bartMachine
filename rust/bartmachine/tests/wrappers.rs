//! The models built on the fits against bindings/reference/wrappers: fitted, the bytes of <kind>.bart; loaded, every number of
//! <kind>_predictions.txt, exactly

use bartmachine::{AnyModel, Error, Kind, Options, Results, Table, WrapperModel, WrapperOptions};
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn folder() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference/wrappers")
}

struct Data {
    columns: HashMap<String, Vec<String>>,
    histories: Vec<Vec<f64>>,
}

fn numbers(values: &[String]) -> Vec<f64> {
    values.iter().map(|v| v.parse().unwrap()).collect()
}
fn codes(values: &[String]) -> Vec<i32> {
    values.iter().map(|v| v.parse().unwrap()).collect()
}

impl Data {
    fn read() -> Data {
        let text = fs::read_to_string(folder().join("data.csv")).unwrap();
        let mut lines = text.lines();
        let names: Vec<String> = lines.next().unwrap().split(',').map(String::from).collect();
        let mut columns: HashMap<String, Vec<String>> = names.iter().map(|n| (n.clone(), Vec::new())).collect();
        for line in lines {
            for (name, field) in names.iter().zip(line.split(',')) {
                columns.get_mut(name).unwrap().push(field.to_string());
            }
        }
        let n = columns["x1"].len();
        let mut histories = vec![Vec::new(); n];
        for line in fs::read_to_string(folder().join("event_times.csv")).unwrap().lines().skip(1) {
            let (subject, time) = line.split_once(',').unwrap();
            histories[subject.parse::<usize>().unwrap() - 1].push(time.parse().unwrap());
        }
        Data { columns, histories }
    }
    fn column(&self, name: &str) -> &[String] {
        &self.columns[name]
    }
    /// The covariates of the rows `from..to`
    fn table(&self, from: usize, to: usize) -> Table<'static> {
        Table::new()
            .numbers("x1", numbers(&self.column("x1")[from..to]))
            .and_then(|t| t.numbers("x2", numbers(&self.column("x2")[from..to])))
            .and_then(|t| t.factor("g", &self.column("g")[from..to]))
            .unwrap()
    }
    fn n(&self) -> usize {
        self.column("x1").len()
    }
}

/// options.txt: the settings of bart_options, and num_time_points for survival and competing risks
fn options(num_threads: usize) -> (Options, usize) {
    let mut o = Options::new().num_threads(num_threads);
    let mut time_points = 0;
    for line in fs::read_to_string(folder().join("options.txt")).unwrap().lines() {
        let (name, value) = line.split_once('=').unwrap();
        let value: i32 = value.split_whitespace().next().unwrap().parse().unwrap();
        match name {
            "num_trees" => o.num_trees = value as usize,
            "num_burn_in" => o.num_burn_in = value as usize,
            "num_samples" => o.num_samples = value as usize,
            "num_chains" => o.num_chains = value as usize,
            "seed" => o.seed = Some(value),
            "sparse" => o.sparse = Some(value != 0),
            "sample_k" => o.sample_k = (value >= 0).then_some(value != 0),
            "num_time_points" => time_points = value as usize,
            _ => panic!("unknown option {name}"),
        }
    }
    (o, time_points)
}

const KINDS: [&str; 5] = ["causal", "survival", "competing_risks", "recurrent", "hurdle"];

fn fit(d: &Data, kind: &str, num_threads: usize) -> WrapperModel {
    let (o, time_points) = options(num_threads);
    let w = WrapperOptions::new();
    let x = d.table(0, d.n());
    let time = numbers(d.column("time"));
    match kind {
        "causal" => o.bart_machine_causal(&x, &numbers(d.column("treatment")), &numbers(d.column("y")), &w),
        "survival" => o.bart_machine_survival(&x, &time, &codes(d.column("event")), &w.num_time_points(time_points)),
        "competing_risks" => o.bart_machine_competing_risks(&x, &time, &codes(d.column("cause")), &w.num_time_points(time_points)),
        "recurrent" => o.bart_machine_recurrent(&x, &d.histories, &numbers(d.column("end_time")), &w),
        "hurdle" => o.bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w),
        _ => unreachable!(),
    }
    .unwrap_or_else(|e| panic!("{kind}: {e}"))
}

/// What <kind>_predictions.txt holds, computed with the model, as `<what>.<name>` and the numbers
fn predictions(d: &Data, kind: &str, model: &WrapperModel) -> Vec<(String, Vec<f64>)> {
    let first = d.table(0, 10);
    let mut out: Vec<(&str, Results)> = Vec::new();
    match kind {
        "causal" => out.push(("effects", model.predict_causal(&first, None, 0.95).unwrap())),
        "survival" | "competing_risks" => {
            out.push(("curves", model.predict_survival(&first, None, 0.95).unwrap()));
            out.push(("hazard_ratio", model.bart_machine_hazard_ratio(&first, &d.table(10, 20), 1, 0.95).unwrap()));
        }
        "recurrent" => {
            let end = numbers(&d.column("end_time")[..10]);
            out.push(("recurrent", model.predict_recurrent(&first, &d.histories[..10], &end, 0.95).unwrap()));
        }
        "hurdle" => out.push(("hurdle", model.predict_hurdle(&first, 0.95, None, false).unwrap())),
        _ => unreachable!(),
    }
    out.iter().flat_map(|(what, r)| r.iter().map(move |a| (format!("{what}.{}", a.name), a.values.clone()))).collect()
}

fn expected(kind: &str) -> Vec<(String, Vec<f64>)> {
    fs::read_to_string(folder().join(format!("{kind}_predictions.txt")))
        .unwrap()
        .lines()
        .map(|line| {
            let mut fields = line.split(' ');
            let name = fields.next().unwrap().to_string();
            // Rust's parser is exact and reads "inf"
            let values: Vec<f64> = fields.filter(|f| !f.is_empty()).map(|f| f.parse::<f64>().unwrap()).collect();
            // the reference files hold record_time as the C interface gives it, from 1; the crate gives it from 0
            let values = if name.ends_with(".record_time") { values.iter().map(|v| v - 1.0).collect() } else { values };
            (name, values)
        })
        .collect()
}

#[test]
fn fitted_models_have_the_bytes_of_the_reference() {
    let d = Data::read();
    for kind in KINDS {
        let bytes = fs::read(folder().join(format!("{kind}.bart"))).unwrap();
        let model = fit(&d, kind, 1);
        assert_eq!(model.kind().name(), kind);
        assert!(model.to_bytes().unwrap() == bytes, "{kind}: the bytes of the saved model differ");
        assert_eq!(model.summary().unwrap(), fs::read_to_string(folder().join(format!("summary_{kind}_fit.txt"))).unwrap());
        // what only fitting gives, at the training rows
        let fitted = model.fit_results().unwrap();
        assert_eq!(fitted.is_empty(), kind == "hurdle", "{kind}");
        if kind == "causal" {
            assert_eq!(fitted["cate_draws"].dims, [d.n(), model.num_samples()]);
        } else if kind != "hurdle" {
            // the first record of the first subject is at times[0]
            assert_eq!(fitted["record_time"].values[0], 0.0, "{kind}");
        }
        let path = std::env::temp_dir().join(format!("bartmachine-rust-{kind}-{}.bart", std::process::id()));
        model.bart_machine_save(&path).unwrap();
        assert!(fs::read(&path).unwrap() == bytes);
        fs::remove_file(&path).unwrap();
    }
}

#[test]
fn four_threads_give_the_same() {
    let d = Data::read();
    for kind in ["causal", "competing_risks", "recurrent"] {
        let bytes = fs::read(folder().join(format!("{kind}.bart"))).unwrap();
        let model = fit(&d, kind, 4);
        assert!(model.to_bytes().unwrap() == bytes, "{kind} with 4 threads");
        assert_eq!(predictions(&d, kind, &model), expected(kind), "{kind} with 4 threads");
    }
}

#[test]
fn loaded_models_predict_every_number_of_the_reference() {
    let d = Data::read();
    for kind in KINDS {
        let path = folder().join(format!("{kind}.bart"));
        assert_eq!(Kind::of_file(&path).unwrap().name(), kind);
        let AnyModel::Wrapper(model) = bartmachine::bart_machine_load(&path).unwrap() else { panic!("{kind} loaded as a plain model") };
        assert_eq!(model.kind().name(), kind);
        assert!(model.fit_results().unwrap().is_empty());
        let found = predictions(&d, kind, &model);
        let expected = expected(kind);
        assert_eq!(found.iter().map(|f| &f.0).collect::<Vec<_>>(), expected.iter().map(|e| &e.0).collect::<Vec<_>>(), "{kind}");
        for ((name, found), (_, expected)) in found.iter().zip(&expected) {
            // == on every number; no NaN occurs in the files
            assert!(found == expected, "{kind} {name}: {found:?} != {expected:?}");
        }
        assert!(model.to_bytes().unwrap() == fs::read(&path).unwrap(), "{kind}: saving a loaded model");
        // what is in it
        let columns = model.training_columns();
        assert_eq!(columns.iter().map(|c| c.name.as_str()).collect::<Vec<_>>(), ["x1", "x2", "g"]);
        assert_eq!(columns[2].levels, ["a", "b", "c"]);
        assert_eq!(model.feature_names(), ["x1", "x2", "g_a", "g_b", "g_c"]);
        assert_eq!(model.num_samples(), 100);
        assert!(!model.use_missing_data());
        let roles: Vec<String> = model.roles().into_iter().map(|r| r.name).collect();
        let expected_roles: &[&str] = match kind {
            "causal" => &["outcome", "propensity"],
            "survival" => &["event_1"],
            "competing_risks" => &["event_1", "event_2"],
            "recurrent" => &["intensity"],
            _ => &["zero", "positive"],
        };
        assert_eq!(roles, expected_roles, "{kind}");
        assert!(model.roles().iter().all(|r| r.num_trees == 10));
        assert_eq!(model.summary().unwrap(), fs::read_to_string(folder().join(format!("summary_{kind}_loaded.txt"))).unwrap());
        let summary = model.summary_values().unwrap();
        assert!(summary.get("conf_level").is_some(), "{kind}: {:?}", summary.names().collect::<Vec<_>>());
        if kind == "causal" {
            assert_eq!(summary["estimates"].dims, [3, 4]);
            assert_eq!(summary["estimates"].to_matrix().num_columns(), 4);
        }
    }
}

#[test]
fn plain_models_load_through_the_same_function() {
    let path = folder().join("../regression/model.bart");
    let model = bartmachine::bart_machine_load(&path).unwrap();
    assert_eq!(model.kind(), Kind::Regression);
    assert!(matches!(model, AnyModel::Plain(_)));
    assert!(matches!(bartmachine::bart_machine_load(folder().join("../classification/model_v1.bart")).unwrap().kind(), Kind::Classification));
    // each kind's own loader refuses the others
    let message = |e: Error| e.to_string();
    assert!(!message(WrapperModel::try_from(bartmachine::bart_machine_load(&path).unwrap()).unwrap_err()).is_empty());
    assert!(message(bartmachine::Model::try_from(bartmachine::bart_machine_load(folder().join("hurdle.bart")).unwrap()).unwrap_err()).contains("hurdle"));
    assert!(Kind::of_bytes(b"something else").is_err());
}

#[test]
fn refusals() {
    let d = Data::read();
    let (o, _) = options(1);
    let w = WrapperOptions::new();
    let x = d.table(0, d.n());
    let first = d.table(0, 10);
    let time = numbers(d.column("time"));
    let hurdle = WrapperModel::try_from(bartmachine::bart_machine_load(folder().join("hurdle.bart")).unwrap()).unwrap();
    let survival = WrapperModel::try_from(bartmachine::bart_machine_load(folder().join("survival.bart")).unwrap()).unwrap();
    // a function of another kind
    assert!(matches!(hurdle.predict_survival(&first, None, 0.95), Err(Error::Invalid(_))));
    assert!(matches!(survival.predict_hurdle(&first, 0.95, None, false), Err(Error::Invalid(_))));
    assert!(matches!(survival.predict_causal(&first, None, 0.95), Err(Error::Invalid(_))));
    // a missing value without use_missing_data
    let mut x1 = numbers(d.column("x1"));
    x1[3] = f64::NAN;
    let with_missing = Table::new().numbers("x1", x1).and_then(|t| t.numbers("x2", numbers(d.column("x2")))).and_then(|t| t.factor("g", d.column("g"))).unwrap();
    assert!(matches!(o.bart_machine_hurdle(&with_missing, &numbers(d.column("y_hurdle")), &w), Err(Error::Invalid(_))));
    // bad options and data
    assert!(matches!(o.bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w.clone().conf_level(1.5)), Err(Error::Invalid(_))));
    assert!(matches!(o.clone().num_trees(0).bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_survival(&x, &time, &codes(d.column("cause")), &w), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_competing_risks(&x, &time, &codes(d.column("event")), &w), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_hurdle(&x, &time[..10], &w), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_causal(&x, &numbers(d.column("y")), &numbers(d.column("y")), &w), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w.clone().added_weights([1.0])), Err(Error::Invalid(_))));
    // the wrong columns at prediction
    let wrong = Table::new().numbers("x1", vec![0.5]).unwrap();
    assert!(matches!(hurdle.predict_hurdle(&wrong, 0.95, None, false), Err(Error::Invalid(_))));
    assert!(matches!(survival.bart_machine_hazard_ratio(&first, &first, 2, 0.95), Err(Error::Invalid(_))));
    // stopping a fit
    let stopped = o.progress(|_| std::ops::ControlFlow::Break(())).bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w);
    assert!(matches!(stopped, Err(Error::Interrupted)));
}

#[test]
fn options_reach_the_engine() {
    let d = Data::read();
    let (o, _) = options(1);
    let x = d.table(0, d.n());
    let y = numbers(d.column("y_hurdle"));
    let usual = o.bart_machine_hurdle(&x, &y, &WrapperOptions::new()).unwrap();
    let raw = o.bart_machine_hurdle(&x, &y, &WrapperOptions::new().log_transform(false)).unwrap();
    assert!(usual.to_bytes().unwrap() != raw.to_bytes().unwrap());
    // the weights of the columns a model adds, and an interaction group that names one
    let survival = o
        .clone()
        .cov_prior_vec([1.0, 1.0, 2.0])
        .interaction_constraints([&["x1", "time"][..], &["x2", "g"]])
        .bart_machine_survival(&x, &numbers(d.column("time")), &codes(d.column("event")), &WrapperOptions::new().added_weights([3.0]).num_time_points(5))
        .unwrap();
    assert_eq!(survival.summary_values().unwrap()["times"].values.len(), 5);
    let causal = o
        .bart_machine_causal(
            &x,
            &numbers(d.column("treatment")),
            &numbers(d.column("y")),
            &WrapperOptions::new().propensity(bartmachine::Propensity::None).overlap_rule(bartmachine::OverlapRule::Chisq).exclude_flagged(true),
        )
        .unwrap();
    assert_eq!(causal.roles().len(), 1);
    let progress_calls = std::cell::Cell::new(0);
    o.progress(|_| {
        progress_calls.set(progress_calls.get() + 1);
        std::ops::ControlFlow::Continue(())
    })
    .bart_machine_hurdle(&x, &y, &WrapperOptions::new())
    .unwrap();
    assert!(progress_calls.get() > 0);
    let draws = usual.predict_hurdle(&d.table(0, 5), 0.9, Some(3), true).unwrap();
    assert_eq!(draws["predictive_draws"].dims, [5, 100]);
}

#[test]
fn the_sparse_prior_for_the_covariates_only() {
    let d = Data::read();
    let x = d.table(0, d.n());
    let fit = |o: &Options, w: WrapperOptions| o.bart_machine_causal(&x, &numbers(d.column("treatment")), &numbers(d.column("y")), &w.sparse_covariates_only(true));
    let file = folder().join("causal_sparse_x.bart");
    let want = fs::read(&file).unwrap();
    for threads in [1, 4] {
        assert!(fit(&options(threads).0, WrapperOptions::new()).unwrap().to_bytes().unwrap() == want, "{threads} threads");
    }
    let (mut o, _) = options(1);
    let model = fit(&o, WrapperOptions::new()).unwrap();
    assert_eq!(predictions(&d, "causal", &WrapperModel::from_bytes(&want).unwrap()), expected("causal_sparse_x"));
    assert_eq!(predictions(&d, "causal", &model), expected("causal_sparse_x"));
    let message = |r: Result<WrapperModel, Error>| r.err().expect("an error").to_string();
    assert!(message(fit(&o.clone().cov_prior_vec([1.0, 1.0, 1.0]), WrapperOptions::new().added_weights([1.0, 1.0]))).contains("of the covariates only"));
    o.sparse = None; // it need not be given
    assert!(fit(&o, WrapperOptions::new()).unwrap().to_bytes().unwrap() == want);
    o.sparse = Some(false);
    assert!(message(fit(&o, WrapperOptions::new())).contains("cannot be combined with sparse = FALSE"));
    assert!(!WrapperOptions::new().sparse_covariates_only);
}

#[test]
fn sparse_is_off_by_default_for_causal_effects_only() {
    let d = Data::read();
    let x = d.table(0, d.n());
    let bytes = |kind: &str, sparse: Option<bool>| {
        let (mut o, _) = options(1);
        o.sparse = sparse;
        let w = WrapperOptions::new();
        let model = match kind {
            "causal" => o.bart_machine_causal(&x, &numbers(d.column("treatment")), &numbers(d.column("y")), &w),
            _ => o.bart_machine_hurdle(&x, &numbers(d.column("y_hurdle")), &w),
        };
        model.unwrap().to_bytes().unwrap()
    };
    assert_eq!(Options::new().sparse, None);
    for (kind, by_default) in [("causal", false), ("hurdle", true)] {
        assert!(bytes(kind, Some(true)) == fs::read(folder().join(format!("{kind}.bart"))).unwrap(), "{kind}");
        assert!(bytes(kind, None) == bytes(kind, Some(by_default)), "{kind}");
        assert!(bytes(kind, None) != bytes(kind, Some(!by_default)), "{kind}");
    }
}

#[test]
fn a_covariate_keeps_the_name_of_an_added_column_in_the_data() {
    let d = Data::read();
    let (o, _) = options(1);
    let (time, event, end) = (numbers(d.column("time")), codes(d.column("event")), numbers(d.column("end_time")));
    let x = |name: &str, rows: usize| Table::new().numbers(name, numbers(&d.column("x1")[..rows])).unwrap().numbers("x2", numbers(&d.column("x2")[..rows])).unwrap();
    let fit = |name: &str, o: &Options| match name {
        "num_previous" => o.bart_machine_recurrent(&x(name, d.n()), &d.histories, &end, &WrapperOptions::new()).unwrap(),
        _ => o.bart_machine_survival(&x(name, d.n()), &time, &event, &WrapperOptions::new()).unwrap(),
    };
    let predicted = |model: &WrapperModel, name: &str| match name {
        "num_previous" => model.predict_recurrent(&x(name, 9), &d.histories[..9], &end[..9], 0.95).unwrap(),
        _ => model.predict_survival(&x(name, 9), None, 0.95).unwrap(),
    };
    assert_eq!(fit("x1", &o).fit_warning().unwrap(), None);
    for name in ["time", "num_previous"] {
        let model = fit(name, &o);
        assert!(model.fit_warning().unwrap().unwrap().contains(&format!("\"{name}\" is called \"x_{name}\"")));
        assert!(model.training_columns()[0].name == name && model.feature_names()[0] == format!("x_{name}"));
        let loaded = WrapperModel::from_bytes(&model.to_bytes().unwrap()).unwrap();
        assert_eq!(predicted(&loaded, name), predicted(&model, name));
    }
    assert_eq!(predicted(&fit("time", &o), "time"), predicted(&fit("x1", &o), "x1")); // the name changes nothing but the name
    // in a constraint the name is the covariate, and the number 2, after the covariates 0 and 1, the column that the model adds
    let constrained = |name: &str, groups: [&[&str]; 2]| predicted(&fit(name, &o.clone().interaction_constraints(groups)), name);
    assert_eq!(constrained("time", [&["time", "2"], &["x2"]]), constrained("x1", [&["x1", "time"], &["x2"]]));
}
