//! Models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers with `==`, texts with the build
//! time masked

use bartmachine::*;
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

fn columns() -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(folder("wrappers").join("data.csv")).unwrap();
    let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<_> = lines.collect();
    names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect()
}

fn numbers(d: &HashMap<String, Vec<String>>, name: &str) -> Vec<f64> {
    d[name].iter().map(|v| v.parse().unwrap()).collect()
}

/// The predictors at some rows, the last one in the group given
fn at(d: &HashMap<String, Vec<String>>, rows: &[usize], last: Option<&str>) -> Table<'static> {
    let pick = |name: &str| rows.iter().map(|&i| numbers(d, name)[i]).collect::<Vec<f64>>();
    let mut groups: Vec<&str> = rows.iter().map(|&i| d["g"][i].as_str()).collect();
    if let Some(last) = last {
        *groups.last_mut().unwrap() = last;
    }
    Table::new().numbers("x1", pick("x1")).unwrap().numbers("x2", pick("x2")).unwrap().factor("g", &groups).unwrap()
}

fn all(d: &HashMap<String, Vec<String>>) -> Table<'static> {
    at(d, &(0..d["y"].len()).collect::<Vec<_>>(), None)
}

fn expected(name: &str) -> HashMap<String, Vec<f64>> {
    let text = fs::read_to_string(folder("quantile").join(format!("{name}.txt"))).unwrap();
    text.lines()
        .map(|line| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        })
        .collect()
}

fn same(want: &HashMap<String, Vec<f64>>, what: &str, got: &[f64]) {
    let equal = want[what].len() == got.len() && want[what].iter().zip(got).all(|(a, b)| a == b || (a.is_nan() && b.is_nan()));
    assert!(equal, "{what}: {got:?}, R {:?}", want[what]);
}

fn small(quantile: f64) -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).quantile(quantile)
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

#[test]
fn the_models_are_rs() {
    let d = columns();
    let (x, y) = (all(&d), numbers(&d, "y"));
    let backwards: Vec<f64> = y.iter().rev().copied().collect();
    let texts = format!("\n{}== ", fs::read_to_string(folder("quantile").join("messages.txt")).unwrap());
    let mixed = ExtendedOptions::new().linear_covariates(["x2"]).random_intercepts("g");
    for (name, quantile, options, parts) in [
        ("upper", 0.8, small(0.8), ExtendedOptions::new()),
        ("upper_k2", 0.8, small(0.8).k(2.0), ExtendedOptions::new()),
        ("mixed", 0.3, small(0.3), mixed),
    ] {
        let (want, file) = (expected(name), fs::read(folder("quantile").join(format!("{name}.bart"))).unwrap());
        let one = options.clone().num_threads(1).bart_machine_extended(&x, &y, &parts).unwrap();
        let model = options.num_threads(2).bart_machine_extended(&x, &y, &parts).unwrap();
        assert!(one.to_bytes().unwrap() == file && model.to_bytes().unwrap() == file, "{name}");
        let AnyModel::Extended(loaded) = from_bytes(&file).unwrap() else { panic!("not an extended model") };
        assert!(loaded.to_bytes().unwrap() == file);
        // a group that the training data did not have
        let rows = at(&d, &[0, 1, 2, 3, 4, 5, 6, 7, 8, 0], (name == "mixed").then_some("d"));
        for (m, state) in [(&model, "fit"), (&loaded, "loaded")] {
            assert_eq!((m.kind(), m.quantile()), (Kind::Quantile, Some(quantile)));
            let p = m.predict(&rows, 0.95, true).unwrap();
            assert_eq!(p.iter().count(), 5);
            p.iter().for_each(|a| same(&want, if a.name == "y_hat" { "mean" } else { &a.name }, &a.values));
            if name == "mixed" {
                m.get_linear_part().unwrap().iter().for_each(|a| same(&want, &a.name, &a.values));
            }
            let trees = m.trees().unwrap();
            same(&want, "sigsqs", &trees.get_sigsqs().unwrap());
            let mut text = m.summary().unwrap();
            if let Some(start) = text.find("built in ").map(|i| i + "built in ".len()) {
                let end = start + text[start..].find(',').unwrap(); // the time and the number of cores, which is 1 without OpenMP
                text.replace_range(start..end, "<time> secs on 2 cores");
            }
            let of_r = texts.split_once(&format!("\n== {name}.{state}\n")).unwrap().1.split_once("== ").unwrap().0;
            assert_eq!(text, of_r, "{name}.{state}");
            let test = m.bart_predict_for_test_data(&x, &backwards).unwrap();
            same(&want, "test.y_hat", &test.y_hat);
            same(&want, "test.e", &test.e);
            same(&want, "test.check_loss", &[test.errors.check_loss]);
            same(&want, "test.PseudoR1", &[test.errors.pseudo_r1]);
            same(&want, "test.share_below", &[test.errors.share_below]);
            let (values, glance) = (m.summary_values().unwrap().values, m.glance().unwrap());
            for what in ["quantile", "prior_k", "sigsq_mean"] {
                same(&want, &format!("summary.{what}"), &values[what].values);
            }
            assert!(values.get("rmse").is_none());
            assert_eq!((glance.sigma, glance.rmse, glance.r_squared, glance.quantile), (None, None, None, Some(quantile)));
            if state == "fit" {
                for what in ["check_loss", "PseudoR1", "share_below", "rhat", "sig_sq_est"] {
                    same(&want, &format!("summary.{what}"), &values[what].values);
                }
                same(&want, "glance.check_loss", &[glance.check_loss.unwrap()]);
                same(&want, "glance.pseudo.r1", &[glance.pseudo_r1.unwrap()]);
                same(&want, "summary.check_loss", &m.fit_results().unwrap()["check_loss"].values);
            }
            let no = format!("does not support quantile models (this one was built with quantile = {quantile})");
            assert!(message(trees.calc_prediction_intervals(&x, 0.95, None)).contains(&no));
            assert!(message(m.check_assumption_error_normality(&NormalityOptions::new())).contains(&no));
            assert!(message(m.summary_held_out(&x, &y)).contains(&no));
        }
    }
}

#[test]
fn k_fold_cv_gives_the_check_loss() {
    let d = columns();
    let (x, y, want) = (all(&d), numbers(&d, "y"), expected("cv"));
    let folds = Folds::FoldsVec((0..y.len() as i32).map(|i| i % 3).collect());
    for (name, options) in [("upper", small(0.8)), ("upper_k2", small(0.8).k(2.0))] {
        let cv = options.num_threads(2).k_fold_cv(&x, &y, &Grid::new(), &folds).unwrap();
        same(&want, &format!("{name}.y_hat"), cv.predictions.as_slice());
        let e = cv.quantile_errors[0];
        same(&want, &format!("{name}.check_loss"), &[e.check_loss]);
        same(&want, &format!("{name}.PseudoR1"), &[e.pseudo_r1]);
        same(&want, &format!("{name}.share_below"), &[e.share_below]);
        assert!(cv.regression_errors.is_empty() && cv.oos_error == [e.check_loss]);
    }
}

#[test]
fn the_default_of_k_and_refusals() {
    let d = columns();
    let (x, y, parts) = (all(&d), numbers(&d, "y"), ExtendedOptions::new);
    let file = |options: Options| options.num_threads(2).bart_machine_extended(&x, &y, &parts()).unwrap().to_bytes().unwrap();
    assert!(file(small(0.8)) == file(small(0.8).k(5.0)) && file(small(0.8)) != file(small(0.8).k(2.0)));
    let mut plain = small(0.5);
    plain.quantile = None;
    let of = |options: Options| options.bart_machine(&x, &y).unwrap().to_bytes().unwrap();
    assert!(of(plain.clone()) == of(plain.clone().k(2.0)));

    let refused = |options: Options, parts: ExtendedOptions| message(options.bart_machine_extended(&x, &y, &parts));
    for bad in [0.0, 1.0, -0.1, 1.1, f64::NAN] {
        assert!(refused(small(bad), parts()).contains("strictly between 0 and 1"));
        assert!(message(small(bad).k_fold_cv(&x, &y, &Grid::new(), &Folds::KFolds(3))).contains("strictly between 0 and 1"));
    }
    assert!(refused(small(0.5).k(0.0), parts()).contains("k must be positive"));
    assert!(refused(small(0.5), parts().censored(vec![true; y.len()])).contains("censored"));
    assert!(refused(small(0.5), parts().heteroskedastic(true)).contains("heteroskedastic"));
    assert!(refused(small(0.5).response_transform(ResponseTransform::Log), parts()).contains("exp() of the predictions"));
    assert!(refused(small(0.5).num_warm_start(2), parts()).contains("num_warm_start"));
    let event = Response::classes(&d["event"]).unwrap();
    assert!(message(small(0.5).bart_machine_extended(&x, event, &parts())).contains("must be numeric"));
    assert!(message(small(0.5).bart_machine(&x, &y)).contains("bart_machine_extended"));
    assert!(message(small(0.5).bart_machine_cv(&x, &y, &CvOptions::new())).contains("check loss"));
    let model = plain.bart_machine_extended(&x, &y, &parts().linear_covariates(["x2"])).unwrap();
    assert_eq!(model.quantile(), None);
    assert!(message(model.bart_predict_for_test_data(&x, &y)).contains("for quantile models"));
}
