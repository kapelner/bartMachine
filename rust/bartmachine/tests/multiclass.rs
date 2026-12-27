//! Multiclass classification against bindings/reference/multiclass: fitted, the bytes of <method>.bart and the fit results of
//! <method>_predictions.txt; loaded, the probabilities, their draws and intervals, exactly

use bartmachine::{AnyModel, Error, Kind, MulticlassMethod, MulticlassModel, MulticlassOptions, Options, Table};
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn folder() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference/multiclass")
}

fn data() -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(folder().join("data.csv")).unwrap();
    let mut lines = text.lines();
    let names: Vec<String> = lines.next().unwrap().split(',').map(String::from).collect();
    let mut columns: HashMap<String, Vec<String>> = names.iter().map(|n| (n.clone(), Vec::new())).collect();
    for line in lines {
        for (name, field) in names.iter().zip(line.split(',')) {
            columns.get_mut(name).unwrap().push(field.to_string());
        }
    }
    columns
}
fn numbers(values: &[String]) -> Vec<f64> {
    values.iter().map(|v| v.parse().unwrap()).collect()
}
fn table(d: &HashMap<String, Vec<String>>, to: usize) -> Table<'static> {
    Table::new()
        .numbers("x1", numbers(&d["x1"][..to]))
        .and_then(|t| t.numbers("x2", numbers(&d["x2"][..to])))
        .and_then(|t| t.factor("g", &d["g"][..to]))
        .unwrap()
}

/// options.txt: the settings, and the class order and reference class of the methods
fn options(num_threads: usize) -> Options {
    let mut o = Options::new().num_threads(num_threads);
    for line in fs::read_to_string(folder().join("options.txt")).unwrap().lines() {
        let Some((name, value)) = line.split_once('=') else { continue };
        let value: i32 = value.trim().parse().unwrap();
        match name {
            "num_trees" => o.num_trees = value as usize,
            "num_burn_in" => o.num_burn_in = value as usize,
            "num_samples" => o.num_samples = value as usize,
            "num_chains" => o.num_chains = value as usize,
            "seed" => o.seed = Some(value),
            "sparse" => o.sparse = Some(value != 0),
            "sample_k" => o.sample_k = (value >= 0).then_some(value != 0),
            _ => panic!("unknown option {name}"),
        }
    }
    o
}
fn method_options(name: &str) -> MulticlassOptions {
    let text = fs::read_to_string(folder().join("options.txt")).unwrap();
    let setting = |prefix: &str| text.lines().find_map(|l| l.strip_prefix(prefix)).map(|s| s.trim().to_string());
    match name {
        "sequential" => {
            let order: Vec<String> = setting("sequential: class_order").unwrap().split(", ").map(String::from).collect();
            MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential).class_order(&order)
        }
        "probit" => MulticlassOptions::new().multiclass_method(MulticlassMethod::Probit).reference_class(&setting("probit: reference_class").unwrap()),
        _ => MulticlassOptions::new(),
    }
}

const METHODS: [&str; 3] = ["sequential", "probit_independent", "probit"];

fn expected(name: &str) -> HashMap<String, Vec<f64>> {
    fs::read_to_string(folder().join(format!("{name}_predictions.txt")))
        .unwrap()
        .lines()
        .map(|line| {
            let mut fields = line.split(' ');
            let key = fields.next().unwrap().to_string();
            (key, fields.map(|f| f.parse::<f64>().unwrap()).collect())
        })
        .collect()
}

/// A summary without the build time: "built in 0.06 secs"
fn masked(text: &str) -> String {
    let (before, rest) = text.split_once("built in ").expect("no build time");
    let end = rest.find(" secs").or_else(|| rest.find(" mins")).expect("no unit of the build time");
    assert!(rest[..end].parse::<f64>().is_ok());
    format!("{before}built in TIME{}", &rest[end..])
}

#[test]
fn fitted_models_have_the_bytes_and_fit_results_of_the_reference() {
    let d = data();
    let x = table(&d, d["x1"].len());
    for name in METHODS {
        let want = expected(name);
        for threads in [1, 4] {
            let model = options(threads).bart_machine_multiclass(&x, &d["y"], &method_options(name)).unwrap_or_else(|e| panic!("{name}: {e}"));
            assert!(model.to_bytes().unwrap() == fs::read(folder().join(format!("{name}.bart"))).unwrap(), "{name}, {threads} threads: the bytes differ");
            let printed = fs::read_to_string(folder().join(format!("summary_{name}_fit.txt"))).unwrap();
            assert_eq!(masked(&model.summary().unwrap()), masked(&printed), "{name}");
            let fit = model.fit_results().unwrap();
            for key in ["p_hat_train", "counts", "misclassified", "brier", "log_loss"] {
                assert!(fit[key].values == want[&format!("fit.{key}")], "{name} fit.{key}");
            }
            // the errors of the in-sample probabilities, recomputed
            let p = fit["p_hat_train"].to_matrix();
            let errors = model.errors(&d["y"], &p).unwrap();
            assert!(errors["brier"].values == want["fit.brier"], "{name} errors");
            // and with the predictions of the training data as test data
            let test = model.bart_predict_for_test_data(&x, &d["y"]).unwrap();
            assert!(test.p_hat.as_slice() == &want["fit.p_hat_train"][..] && test.y_hat == model.predict_class(&x).unwrap(), "{name}");
            for key in ["counts", "misclassified", "brier", "log_loss"] {
                assert!(test.errors[key].values == want[&format!("fit.{key}")], "{name}: {key} of bart_predict_for_test_data");
            }
            assert!(model.bart_predict_for_test_data(&x, &d["y"][1..]).is_err() && model.bart_predict_for_test_data(&x, &d["g"]).is_err());
        }
    }
    // the default method is probit_independent, and bart_machine_classes makes a multiclass model of three labels
    let AnyModel::Multiclass(model) = options(1).bart_machine_classes(&x, &d["y"]).unwrap() else { panic!("not multiclass") };
    assert_eq!(model.method(), MulticlassMethod::ProbitIndependent);
    assert!(model.to_bytes().unwrap() == fs::read(folder().join("probit_independent.bart")).unwrap());
}

#[test]
fn loaded_models_predict_every_number_of_the_reference() {
    let d = data();
    let first = table(&d, 10);
    for name in METHODS {
        let path = folder().join(format!("{name}.bart"));
        assert_eq!(Kind::of_file(&path).unwrap().name(), format!("multiclass_{name}"));
        let AnyModel::Multiclass(model) = bartmachine::bart_machine_load(&path).unwrap() else { panic!("{name}") };
        let want = expected(name);
        assert!(model.predict(&first).unwrap().as_slice() == &want["probabilities.mean"][..], "{name} mean");
        let draws = model.bart_machine_get_posterior(&first).unwrap();
        assert_eq!(draws.dims, [10, 100, 3]);
        assert!(draws.values == want["probabilities.draws"], "{name} draws");
        assert!(model.calc_credible_intervals(&first, 0.95).unwrap().values == want["credible_intervals"], "{name} intervals");
        assert_eq!(model.class_labels(), ["hi", "lo", "mid"]);
        assert_eq!((model.num_classes(), model.num_samples(), model.num_trees()), (3, 100, 10));
        assert_eq!(model.feature_names(), ["x1", "x2", "g_a", "g_b", "g_c"]);
        assert_eq!(model.training_columns()[2].levels, ["a", "b", "c"]);
        assert!(model.fit_results().unwrap().is_empty());
        assert_eq!(model.summary().unwrap(), fs::read_to_string(folder().join(format!("summary_{name}_loaded.txt"))).unwrap());
        assert_eq!(model.predict_class(&first).unwrap().len(), 10);
        assert!(model.to_bytes().unwrap() == fs::read(&path).unwrap());
        match name {
            "sequential" => assert_eq!(model.class_order(), ["lo", "mid", "hi"]),
            "probit" => {
                assert_eq!(model.reference_class().as_deref(), Some("lo"));
                assert_eq!(model.class_order().last().map(String::as_str), Some("lo"));
                assert_eq!(model.covariances().unwrap().dims, [2, 2, 100]);
            }
            _ => assert!(model.reference_class().is_none()),
        }
    }
}

#[test]
fn refusals() {
    let d = data();
    let x = table(&d, d["x1"].len());
    let o = options(1);
    assert!(matches!(o.bart_machine_multiclass(&x, &d["y"][..10], &MulticlassOptions::new()), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_multiclass(&x, &d["y"], &MulticlassOptions::new().reference_class("nope")), Err(Error::Invalid(_))));
    assert!(matches!(o.clone().num_trees(0).bart_machine_multiclass(&x, &d["y"], &MulticlassOptions::new()), Err(Error::Invalid(_))));
    let two: Vec<&str> = d["y"].iter().map(|y| if y == "hi" { "hi" } else { "other" }).collect();
    assert!(matches!(o.bart_machine_classes(&x, &two).unwrap(), AnyModel::Plain(_)));
    let mut x1 = numbers(&d["x1"]);
    x1[0] = f64::NAN;
    let missing = Table::new().numbers("x1", x1).and_then(|t| t.numbers("x2", numbers(&d["x2"]))).and_then(|t| t.factor("g", &d["g"])).unwrap();
    assert!(matches!(o.bart_machine_multiclass(&missing, &d["y"], &MulticlassOptions::new()), Err(Error::Invalid(_))));
    let loaded = MulticlassModel::try_from(bartmachine::bart_machine_load(folder().join("sequential.bart")).unwrap()).unwrap();
    assert!(matches!(loaded.covariances(), Err(Error::Invalid(_))));
    assert!(matches!(loaded.predict(&Table::new().numbers("x1", vec![0.5]).unwrap()), Err(Error::Invalid(_))));
    assert!(MulticlassModel::try_from(bartmachine::bart_machine_load(folder().join("../regression/model.bart")).unwrap()).is_err());
    let stopped = o.progress(|_| std::ops::ControlFlow::Break(())).bart_machine_multiclass(&x, &d["y"], &MulticlassOptions::new());
    assert!(matches!(stopped, Err(Error::Interrupted)));
}
