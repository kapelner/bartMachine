//! `summarize_posterior_via` against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R)

use bartmachine::*;
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

const VIAS: [(&str, SummarizePosteriorVia); 3] =
    [("mean", SummarizePosteriorVia::Mean), ("median", SummarizePosteriorVia::Median), ("mode", SummarizePosteriorVia::Mode)];
const NO: &str = "is for regression: the predictions of this model are the posterior means of class probabilities";

fn file(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

fn columns(folder: &str) -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(file(folder).join("data.csv")).unwrap();
    let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<_> = lines.collect();
    names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect()
}

fn numbers(d: &HashMap<String, Vec<String>>, name: &str) -> Vec<f64> {
    d[name].iter().map(|v| v.parse().unwrap()).collect()
}

fn table(d: &HashMap<String, Vec<String>>, group: &str) -> Table<'static> {
    let groups: Vec<&str> = d[group].iter().map(String::as_str).collect();
    Table::new().numbers("x1", numbers(d, "x1")).unwrap().numbers("x2", numbers(d, "x2")).unwrap().factor(group, &groups).unwrap()
}

fn expected() -> HashMap<String, Vec<f64>> {
    let text = fs::read_to_string(file("posterior_summary/numbers.txt")).unwrap();
    text.lines()
        .map(|line| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse().unwrap()).collect())
        })
        .collect()
}

fn warnings() -> Vec<String> {
    fs::read_to_string(file("posterior_summary/warnings.txt")).unwrap().lines().map(String::from).collect()
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

fn load(name: &str) -> AnyModel {
    from_bytes(&fs::read(file(name)).unwrap()).unwrap()
}

#[test]
fn a_plain_model() {
    let (d, want) = (columns("regression"), expected());
    let (x, backwards) = (table(&d, "group"), numbers(&d, "y").into_iter().rev().collect::<Vec<f64>>());
    let AnyModel::Plain(m) = load("regression/model.bart") else { panic!("not a plain model") };
    for (name, via) in VIAS {
        assert_eq!(m.predict_via(&x, via).unwrap(), want[&format!("regression.{name}")]);
        let test = m.bart_predict_for_test_data_via(&x, &backwards, 0.5, via).unwrap();
        let e = test.regression_errors.unwrap();
        let of_r = |what: &str| want[&format!("test.{name}.{what}")][0];
        assert_eq!((e.l1, e.l2, e.rmse), (of_r("L1_err"), of_r("L2_err"), of_r("rmse")));
    }
}

#[test]
fn models_with_additions() {
    let (d, want) = (columns("wrappers"), expected());
    let (x, backwards) = (table(&d, "g"), numbers(&d, "y").into_iter().rev().collect::<Vec<f64>>());
    for (name, of) in [
        ("upper", "quantile/upper.bart"),
        ("heteroskedastic", "extended/heteroskedastic.bart"),
        ("of_log", "extended/of_log.bart"),
        ("unreliable", "posterior_summary/unreliable.bart"),
    ] {
        let AnyModel::Extended(mut m) = load(of) else { panic!("not an extended model") };
        m.set_verbose(true); // the warning goes to the standard error
        for (by, via) in VIAS {
            let r = m.predict_via(&x, 0.95, false, via).unwrap();
            assert_eq!(r["y_hat"].values, want[&format!("{name}.{by}")]);
            assert_eq!(r["mean"].values, want[&format!("{name}.mean")]);
            assert_eq!(r.get("unreliable_means").is_some(), by == "mean" && m.is_log_response());
            if name == "upper" {
                let e = m.bart_predict_for_test_data_via(&x, &backwards, via).unwrap().errors;
                let of_r = |what: &str| want[&format!("test_upper.{by}.{what}")][0];
                assert_eq!((e.check_loss, e.pseudo_r1, e.share_below), (of_r("check_loss"), of_r("PseudoR1"), of_r("share_below")));
            }
        }
        if m.is_log_response() {
            // the held-out RMSE is that of the means
            let held_out = m.summary_held_out(&x, &numbers(&d, "time")).unwrap();
            let count = if name == "unreliable" { want["unreliable_means"][0] } else { 0.0 };
            assert_eq!(held_out.values.values["unreliable_means"].values, [count]);
        }
        if name == "unreliable" {
            let count = &m.predict(&x, 0.95, false).unwrap()["unreliable_means"].values;
            assert_eq!(count, &want["unreliable_means"]);
            assert_eq!(unreliable_means_warning(count[0] as usize, x.num_rows()).unwrap().unwrap().trim_end(), warnings()[0]);
        }
    }
    assert_eq!(unreliable_means_warning(0, 10).unwrap(), None);
    let AnyModel::Extended(ordinal) = load("extended/ordinal.bart") else { panic!("not an extended model") };
    assert!(message(ordinal.predict_via(&x, 0.95, false, SummarizePosteriorVia::Mode)).contains(NO));
}

#[test]
fn k_fold_cv() {
    let (d, want) = (columns("wrappers"), expected());
    let (x, y, time) = (table(&d, "g"), numbers(&d, "y"), numbers(&d, "time"));
    let folds = Folds::FoldsVec((0..y.len() as i32).map(|i| i % 3).collect());
    let options = Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).num_threads(2).verbose(true);
    let of_log = options.clone().response_transform(ResponseTransform::Log);
    let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    let wild = noise.clone().variance_prior_sd(10.0);
    for (name, response, o, parts) in
        [("cv", &y, &options, None), ("cv_hetero", &y, &options, Some(&noise)), ("cv_log", &time, &of_log, None), ("cv_unreliable", &time, &of_log, Some(&wild))]
    {
        for (by, via) in VIAS {
            let cv = o.k_fold_cv_via(&x, response, parts, &Grid::new(), &folds, Loss::Default, 0.5, via).unwrap();
            let of_r = |what: &str| &want[&format!("{name}.{by}.{what}")];
            assert_eq!(cv.predictions.as_slice(), of_r("y_hat"), "{name} {by}");
            let e = cv.regression_errors[0];
            assert_eq!([e.l1, e.l2, e.rmse, e.pseudo_rsq], ["L1_err", "L2_err", "rmse", "PseudoRsq"].map(|what| of_r(what)[0]));
        }
    }
    let count = want["cv_unreliable_means"][0] as usize;
    assert_eq!(unreliable_means_warning(count, y.len()).unwrap().unwrap().trim_end(), warnings()[1]);
    let labels: Vec<&str> = (0..y.len()).map(|i| if i % 2 == 0 { "a" } else { "b" }).collect();
    let classes = Response::classes(&labels).unwrap();
    assert!(message(options.k_fold_cv_via(&x, classes, None, &Grid::new(), &folds, Loss::Default, 0.5, SummarizePosteriorVia::Median)).contains(NO));
}
