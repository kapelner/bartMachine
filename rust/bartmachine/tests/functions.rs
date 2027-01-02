//! Every function at least once, and what must be an error

use bartmachine::{classification_errors, engine_version, regression_errors, CountType, Error, Folds, Grid, Matrix, Model, Options, Response, Selection, Stop, Table, VarianceEstimate};
use std::ops::ControlFlow;
use std::time::{Duration, Instant};

const N: usize = 120;

struct Data {
    x1: Vec<f64>,
    x2: Vec<f64>,
    group: Vec<&'static str>,
    y: Vec<f64>,
}
impl Data {
    fn new() -> Self {
        // a simple generator: only the engine's random numbers matter here
        let mut state = 1u64;
        let mut uniform = || {
            state = state.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            (state >> 11) as f64 / (1u64 << 53) as f64
        };
        let x1: Vec<f64> = (0..N).map(|_| uniform()).collect();
        let x2: Vec<f64> = (0..N).map(|_| uniform()).collect();
        let group: Vec<_> = (0..N).map(|_| ["a", "b", "c"][(3.0 * uniform()) as usize]).collect();
        let y = (0..N).map(|i| 5.0 * x1[i] + if group[i] == "b" { 3.0 } else { 0.0 } + 0.2 * (uniform() - 0.5)).collect();
        Data { x1, x2, group, y }
    }
    fn table(&self) -> Table<'_> {
        Table::new().numbers("x1", &self.x1).unwrap().numbers("x2", &self.x2).unwrap().factor("group", &self.group).unwrap()
    }
    fn labels(&self) -> Vec<&'static str> {
        self.y.iter().map(|&y| if y > 4.0 { "high" } else { "low" }).collect()
    }
}
fn small() -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(60).num_chains(2).seed(3).num_threads(1)
}
fn message<T>(result: Result<T, Error>) -> String {
    match result {
        Err(Error::Invalid(message)) => message,
        Err(other) => panic!("another error: {other:?}"),
        Ok(_) => panic!("no error"),
    }
}

#[test]
fn defaults_come_from_the_engine() {
    let o = Options::new();
    assert_eq!((o.num_trees, o.k, o.alpha, o.seed, o.sig_sq_est), (50, None, 0.95, None, None));
    assert_eq!((o.quantile, Options::new() == o), (None, true));
    assert!(o.num_threads >= 1);
    assert!(engine_version().split('.').count() >= 3);
}

#[test]
fn a_model_and_what_is_in_it() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let model = options.bart_machine(&table, &d.y).unwrap();
    assert_eq!((model.num_trees(), model.num_samples(), model.num_features(), model.is_classification()), (10, 60, 5, false));
    assert_eq!(model.feature_names(), ["x1", "x2", "group_a", "group_b", "group_c"]);
    let mean = model.predict(&table).unwrap();
    let rmse = (mean.iter().zip(&d.y).map(|(m, y)| (m - y).powi(2)).sum::<f64>() / N as f64).sqrt();
    assert!(rmse < 0.5, "{rmse}");
    let draws = model.bart_machine_get_posterior(&table).unwrap();
    assert!((draws.row(7).sum::<f64>() / 60.0 - mean[7]).abs() < 1e-9 && draws[(7, 3)] == draws.column(3)[7]);
    for (i, m) in model.calc_credible_intervals(&table, 0.9).unwrap().iter().zip(&mean) {
        assert!(i.lower <= *m && *m <= i.upper);
    }
    let exact = model.calc_prediction_intervals(&table, 0.9, None).unwrap();
    let simulated = model.calc_prediction_intervals(&table, 0.9, Some(5000)).unwrap();
    assert!(exact.iter().zip(&simulated).all(|(a, b)| a != b && (a.lower - b.lower).abs() < 0.3 && (a.upper - b.upper).abs() < 0.3));
    assert!(message(model.calc_prediction_intervals(&table, 0.9, Some(0))).contains("positive"));

    let shares = model.get_var_props_over_chain(CountType::Splits).unwrap();
    assert!((shares.iter().map(|s| s.1).sum::<f64>() - 1.0).abs() < 1e-12 && shares[0].0 == "x1" && shares[0].1 > shares[1].1);
    let pairs = model.interaction_counts().unwrap();
    assert!((pairs.num_rows(), pairs.num_columns()) == (5, 5) && pairs[(1, 0)] == 0 && pairs.as_slice().iter().sum::<i32>() > 0);
    let c = model.convergence().unwrap();
    assert!(c.rhat > 0.9 && c.ess_bulk > 0.0 && c.ess_tail > 0.0);
    let dependence = model.pd_plot(&table, "x1", &[0.1, 0.9], 0.9, false).unwrap().averages;
    assert_eq!((dependence.num_rows(), dependence.num_columns()), (2, 60));
    let average = |i| dependence.row(i).sum::<f64>() / 60.0;
    let difference = average(1) - average(0);
    assert!((3.0..5.0).contains(&difference), "{difference}");
    assert!(message(model.pd_plot(&table, "x3", &[0.1], 0.95, true)).contains("x3"));
    assert!(message(model.pd_plot(&table, "x1", &[], 0.95, true)).contains("values"));
}

#[test]
fn predictions_for_test_data_come_with_their_errors() {
    let d = Data::new();
    let table = d.table();
    let model = small().bart_machine(&table, &d.y).unwrap();
    let p = model.bart_predict_for_test_data(&table, &d.y, 0.5).unwrap();
    let y_hat = p.y_hat.unwrap();
    assert_eq!(y_hat, model.predict(&table).unwrap());
    assert_eq!(p.regression_errors, Some(regression_errors(&d.y, &y_hat).unwrap()));
    assert_eq!(p.e.unwrap()[3], d.y[3] - y_hat[3]);
    assert!(p.y_hat_labels.is_none() && p.p_hat.is_none() && p.classification_errors.is_none());
    let labels: Vec<&str> = d.y.iter().map(|&y| if y > 4.0 { "high" } else { "low" }).collect();
    assert!(message(model.bart_predict_for_test_data(&table, Response::test_classes(&labels), 0.5)).contains("regression"));
    assert!(message(model.bart_predict_for_test_data(&table, &d.y[1..], 0.5)).contains("new_y"));

    let model = small().bart_machine(&table, Response::target_class(&labels, "high").unwrap()).unwrap();
    let y: Vec<f64> = labels.iter().map(|&l| f64::from(l == "high")).collect();
    for prob_rule_class in [0.5, 0.3] {
        // the class whose probability is predicted is the model's, not that of the response
        for new_y in [Response::test_classes(&labels), Response::classes(&labels).unwrap(), Response::target_class(&labels, "high").unwrap()] {
            let p = model.bart_predict_for_test_data(&table, new_y, prob_rule_class).unwrap();
            let p_hat = p.p_hat.unwrap();
            assert_eq!(p_hat, model.predict(&table).unwrap());
            assert_eq!(p.y_hat_labels.unwrap(), model.predict_class(&table, prob_rule_class).unwrap());
            assert_eq!(p.classification_errors, Some(classification_errors(&y, &p_hat, prob_rule_class).unwrap()));
            assert!(p.y_hat.is_none() && p.e.is_none() && p.regression_errors.is_none());
        }
    }
    // the rows may be of one class only, but not of an unknown one
    let same = vec!["high"; N];
    let counts = model.bart_predict_for_test_data(&table, Response::test_classes(&same), 0.5).unwrap().classification_errors.unwrap().counts;
    assert_eq!(counts[1], [0, 0]);
    assert!(message(model.bart_predict_for_test_data(&table, Response::test_classes(&vec!["medium"; N]), 0.5)).contains("medium"));
    assert!(message(model.bart_predict_for_test_data(&table, &d.y, 0.5)).contains("classification"));
    assert!(message(small().bart_machine(&table, Response::test_classes(&labels))).contains("bart_predict_for_test_data"));
}

#[test]
fn every_option_reaches_the_engine() {
    let d = Data::new();
    let table = d.table();
    let base = small();
    let usual = base.bart_machine(&table, &d.y).unwrap().to_bytes().unwrap();
    assert!(base.bart_machine(&table, &d.y).unwrap().to_bytes().unwrap() == usual, "the same seed must give the same model");
    let other = |name: &str, o: Options| {
        let bytes = o.bart_machine(&table, &d.y).unwrap_or_else(|e| panic!("{name}: {e}")).to_bytes().unwrap();
        assert!(bytes != usual, "{name} changes nothing");
    };
    let b = || base.clone();
    other("num_trees", b().num_trees(11));
    other("num_burn_in", b().num_burn_in(51));
    other("num_samples", b().num_samples(62));
    other("alpha", b().alpha(0.5));
    other("beta", b().beta(1.0));
    other("k", b().k(3.0));
    other("q", b().q(0.99));
    other("nu", b().nu(10.0));
    other("mh_prob_steps", b().mh_prob_steps([0.2, 0.2, 0.6]));
    other("num_chains", b().num_chains(3));
    other("thin", b().thin(2));
    other("num_cuts", b().num_cuts(10));
    other("dispersed_starts", b().dispersed_starts(true));
    other("change_any_node", b().change_any_node(true));
    other("sample_k", b().sample_k(true));
    other("sparse", b().sparse(false));
    other("num_warm_start", b().num_warm_start(3));
    other("factor_orders", b().factor_orders(4));
    other("s_sq_y", b().s_sq_y(VarianceEstimate::Variance));
    other("s_sq_y", b().s_sq_y(VarianceEstimate::OlsDf));
    other("sig_sq_est", b().sig_sq_est(2.0));
    other("seed", b().seed(4));
    other("use_missing_data", b().use_missing_data(true));
    other("cov_prior_vec", b().cov_prior_vec([5.0, 1.0, 1.0]));
    other("interaction_constraints", b().interaction_constraints([&["x1"][..], &["x2", "group"]]));
    // keep_leaf_y_avg changes no draw, and the file never holds the averages
    assert!(!Options::new().keep_leaf_y_avg);
    assert!(base.clone().keep_leaf_y_avg(true).bart_machine(&table, &d.y).unwrap().to_bytes().unwrap() == usual, "keep_leaf_y_avg changed the model");

    let mut holes = d.x1.clone();
    holes[0] = f64::NAN;
    let table = Table::new().numbers("x1", &holes).unwrap();
    let features = |o: Options| o.bart_machine(&table, &d.y).unwrap().feature_names();
    assert_eq!(features(b().use_missing_data(true)), ["x1"]);
    assert_eq!(features(b().use_missing_data(true).missing_indicators(true)), ["x1", "M_x1"]);

    let constrained = base.clone().interaction_constraints([&["x1"][..], &["x2", "group"]]).bart_machine(&d.table(), &d.y).unwrap();
    let pairs = constrained.interaction_counts().unwrap();
    assert!((1..5).all(|j| pairs[(0, j)] == 0));
}

#[test]
fn classes() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let labels = d.labels();
    let model = options.bart_machine(&table, Response::classes(&labels).unwrap()).unwrap();
    assert!(model.is_classification());
    assert_eq!(model.classes(), Some(["high", "low"]));
    let p = model.predict(&table).unwrap();
    assert!(p.iter().all(|p| (0.0..=1.0).contains(p)));
    let right = model.predict_class(&table, 0.5).unwrap().iter().zip(&labels).filter(|(a, b)| a == b).count();
    assert!(right > 100, "{right}");
    // the other class asked for: the same data with the response turned round
    let high = options.bart_machine(&table, Response::target_class(&labels, "high").unwrap()).unwrap();
    assert_eq!(high.classes(), Some(["low", "high"]));
    let q = high.predict(&table).unwrap();
    assert!((0..N).filter(|&i| (p[i] > 0.5) != (q[i] > 0.5)).count() > 100);

    assert!(message(model.get_sigsqs()).contains("sigma"));
    assert!(message(model.calc_prediction_intervals(&table, 0.9, None)).contains("classification"));
    assert!(model.convergence().unwrap().rhat > 0.9);
    // a file has the names; others, or these in the other order, are an error
    let (saved, predicted) = (model.to_bytes().unwrap(), model.predict_class(&table, 0.5).unwrap());
    let load = |bytes: &[u8]| Model::from_bytes(bytes);
    let loaded = load(&saved).unwrap();
    assert_eq!(loaded.classes(), Some(["high", "low"]));
    assert!(loaded.predict_class(&table, 0.5).unwrap() == predicted && loaded.to_bytes().unwrap() == saved);
    assert!(loaded.with_classes(["high", "low"]).unwrap().to_bytes().unwrap() == saved);
    assert!(message(load(&saved).unwrap().with_classes(["low", "high"])).contains("in the other order"));
    assert!(message(load(&saved).unwrap().with_classes(["a", "b"])).contains("the classes of the model are \"low\""));
    assert_eq!(load(&high.to_bytes().unwrap()).unwrap().classes(), Some(["low", "high"]));
    let odd: Vec<&str> = labels.iter().map(|l| if *l == "low" { "是 🌳" } else { "" }).collect();
    let odd = options.bart_machine(&table, Response::classes(&odd).unwrap()).unwrap().to_bytes().unwrap();
    assert_eq!(load(&odd).unwrap().classes(), Some(["", "是 🌳"]));
    // files of versions 1 and 2 have none
    for version in [1, 2] {
        let plain = model.to_bytes_version(version).unwrap();
        let unnamed = load(&plain).unwrap();
        assert!(unnamed.classes().is_none());
        assert!(unnamed.to_bytes_version(version).unwrap() == plain && unnamed.to_bytes().unwrap() == model.to_bytes_version(2).unwrap());
        assert!(message(unnamed.predict_class(&table, 0.5)).contains("with_classes"));
        let named = unnamed.with_classes(["high", "low"]).unwrap();
        assert!(named.predict_class(&table, 0.5).unwrap() == predicted && named.to_bytes().unwrap() == saved);
    }
    // damaged names: "low" and "high" end the file
    let damaged = |names: &[&[u8]]| {
        let mut bytes = saved[..saved.len() - 31].to_vec();
        bytes.extend((names.len() as u64).to_le_bytes());
        for name in names {
            bytes.extend((name.len() as u64).to_le_bytes());
            bytes.extend(*name);
        }
        Model::from_bytes(&bytes)
    };
    assert_eq!(damaged(&[b"b", b"a"]).unwrap().classes(), Some(["a", "b"]));
    let bad: [&[&[u8]]; 6] = [&[], &[b"a"], &[b"a", b"b", b"c"], &[b"a", b"a"], &[b"a", b"\xff"], &[b"a\0b", b"a"]];
    for names in bad {
        assert!(message(damaged(names)).contains("label"), "{names:?}");
    }

    assert!(message(Response::classes(&["a", "a"])).contains("two classes"));
    assert!(message(Response::classes(&["a", "b", "c"])).contains("has 3"));
    assert!(message(Response::target_class(&["a", "b"], "z")).contains("\"z\""));
    let regression = options.bart_machine(&table, &d.y).unwrap();
    assert!(message(regression.predict_class(&table, 0.5)).contains("no classes"));
    assert!(message(regression.with_classes(["a", "b"])).contains("no classes"));
}

#[test]
fn files_and_bytes() {
    let d = Data::new();
    let table = d.table();
    let mut model = small().bart_machine(&table, &d.y).unwrap();
    let path = std::path::Path::new(env!("CARGO_TARGET_TMPDIR")).join("a model with a \u{e9}.bart");
    model.bart_machine_save(&path).unwrap();
    let loaded = Model::try_from(bartmachine::bart_machine_load(&path).unwrap()).unwrap();
    assert_eq!(loaded.predict(&table).unwrap(), model.predict(&table).unwrap());
    model.set_num_threads(1);
    assert_eq!(loaded.bart_machine_get_posterior(&table).unwrap(), model.bart_machine_get_posterior(&table).unwrap());
    std::fs::remove_file(&path).unwrap();
    assert!(matches!(bartmachine::bart_machine_load(&path), Err(Error::Io(_))));
    let bytes = model.to_bytes().unwrap();
    assert!(message(Model::from_bytes(&bytes[..bytes.len() - 1])).contains("cut short"));
    assert!(message(Model::from_bytes(b"something else")).contains("not a file"));
    assert!(message(Model::from_bytes(&[])).contains("not a file"));
}

#[test]
fn new_data() {
    let d = Data::new();
    let model = small().bart_machine(&d.table(), &d.y).unwrap();
    let mean = model.predict(&d.table()).unwrap();
    // another order, and a column more
    let other = Table::new().factor("group", &d.group).unwrap().numbers("z", &d.y).unwrap().numbers("x2", &d.x2).unwrap().numbers("x1", &d.x1).unwrap();
    assert_eq!(model.predict(&other).unwrap(), mean);
    assert!(message(model.predict(&Table::new().numbers("x1", &d.x1).unwrap())).contains("no column"));
    let numbers = Table::new().numbers("x1", &d.x1).unwrap().numbers("x2", &d.x2).unwrap().numbers("group", &d.x2).unwrap();
    assert!(message(model.predict(&numbers)).contains("factor"));
    let holes = Table::new().numbers("x1", vec![f64::NAN]).unwrap().numbers("x2", vec![0.5]).unwrap().factor("group", &["a"]).unwrap();
    assert!(message(model.predict(&holes)).contains("use_missing_data"));
    assert!(message(model.predict(&Table::new())).contains("rows"));
}

#[test]
fn missing_and_unseen_levels() {
    let d = Data::new();
    let group: Vec<Option<&str>> = d.group.iter().enumerate().map(|(i, g)| (i % 7 != 0).then_some(*g)).collect();
    let table = Table::new().numbers("x1", &d.x1).unwrap().factor_with_missing("group", &group).unwrap();
    assert!(message(small().bart_machine(&table, &d.y)).contains("use_missing_data"));
    for indicators in [false, true] {
        let model = small().use_missing_data(true).missing_indicators(indicators).bart_machine(&table, &d.y).unwrap();
        // rows 0 to 4 have x1 = 0.1, ..., 0.5 and the group `first`, then come all levels that the table lists
        let at = |first: Option<&str>, levels: &[&str], codes: Vec<i32>| {
            let x1: Vec<f64> = (1..=codes.len()).map(|i| i as f64 / 10.0).collect();
            let table = Table::new().numbers("x1", x1).unwrap();
            let table = match first {
                None => table.factor_codes("group", codes, levels).unwrap(),
                Some(level) => table.factor("group", &[level; 5]).unwrap(),
            };
            model.bart_machine_get_posterior(&table).unwrap()
        };
        // a missing level predicts the same, whatever levels the new data list, or none
        let missing = at(None, &["a", "b", "c"], vec![-1; 5]);
        assert_eq!(at(None, &[], vec![-1; 5]), missing);
        assert_eq!(at(None, &["c"], vec![-1; 5]), missing);
        assert_eq!(at(None, &["z", "b"], vec![-1; 5]), missing);
        let nothing: [Option<&str>; 5] = [None; 5];
        let x1 = [0.1, 0.2, 0.3, 0.4, 0.5];
        let from_values = Table::new().numbers("x1", &x1).unwrap().factor_with_missing("group", &nothing).unwrap();
        assert_eq!(model.bart_machine_get_posterior(&from_values).unwrap(), missing);
        // an unseen level is not a missing value, and all unseen levels are alike
        let unseen = at(Some("z"), &[], vec![0; 5]);
        assert_ne!(unseen, missing);
        assert_eq!(at(Some("another"), &[], vec![0; 5]), unseen);
        assert_ne!(at(Some("b"), &[], vec![0; 5]), unseen);
    }
}

#[test]
fn many_models() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let grid = Grid::new().k([2.0, 5.0]).num_trees([5, 10]).q([0.9]).nu([3.0]).alpha([0.95]);
    let out = options.k_fold_cv(&table, &d.y, &grid, &Folds::KFolds(4)).unwrap();
    assert_eq!((out.num_rows(), out.num_columns()), (N, 4));
    assert_ne!(out.column(0), out.column(1));
    let folds = Folds::FoldsVec((0..N).map(|i| (i % 4) as i32).collect()); // folds 0 to 3, from 0 as Rust indexes
    let one = options.k_fold_cv(&table, &d.y, &Grid::new(), &folds).unwrap();
    // the grid's third point is (5, 5 trees): the same as setting the options
    let set = options.clone().k(5.0).num_trees(5).k_fold_cv(&table, &d.y, &Grid::new(), &folds).unwrap();
    let in_grid = options.k_fold_cv(&table, &d.y, &Grid::new().k([2.0, 5.0]).num_trees([5, 10]), &folds).unwrap();
    assert_eq!(in_grid.column(2), set.column(0));
    assert_eq!(in_grid.column(1), one.column(0));
    let classes = Response::classes(&d.labels()).unwrap();
    let p = options.k_fold_cv(&table, classes.clone(), &Grid::new(), &folds).unwrap();
    assert!(p.as_slice().iter().all(|p| (0.0..=1.0).contains(p)));
    assert!(message(options.k_fold_cv(&table, &d.y, &grid, &Folds::KFolds(1))).contains("num_folds"));
    assert!(message(options.k_fold_cv(&table, &d.y, &grid, &Folds::FoldsVec(vec![0, 1]))).contains("fold"));
    let below = Folds::FoldsVec((0..N).map(|i| (i % 4) as i32 - 1).collect());
    assert!(message(options.k_fold_cv(&table, &d.y, &grid, &below)).contains("from 0"));

    let test = options.cov_importance_test(&table, &d.y, &["x1"], 19, None).unwrap();
    assert!((test.p_value - 0.05).abs() < 1e-12 && test.fit > 0.9 && test.permuted_fits.len() == 19, "{test:?}");
    let all = options.cov_importance_test(&table, classes, &[], 19, None).unwrap();
    assert!((all.p_value - 0.05).abs() < 1e-12 && all.fit < 0.2, "{all:?}");
    assert!(message(options.cov_importance_test(&table, &d.y, &["x9"], 19, None)).contains("x9"));

    let selection = Selection { num_replicates: 2, num_permutations: 19, num_trees: 10, alpha: 0.05 };
    let selected = options.var_selection_by_permute(&table, &d.y, selection).unwrap();
    assert_eq!(selected.features, ["x1", "x2", "group_a", "group_b", "group_c"]);
    assert!((selected.inclusion.iter().sum::<f64>() - 1.0).abs() < 1e-9);
    assert!(selected.names(&selected.local).contains(&"x1") && !selected.names(&selected.global_max).contains(&"x2"), "{selected:?}");
    let orders = options.clone().factor_orders(3).var_selection_by_permute(&table, &d.y, selection).unwrap();
    assert_eq!(orders.features, options.clone().factor_orders(3).bart_machine(&table, &d.y).unwrap().feature_names());
}

#[test]
fn wrong_arguments() {
    let d = Data::new();
    let table = d.table();
    for (o, name) in [
        (small().num_trees(0), "num_trees"),
        (small().alpha(2.0), "alpha"),
        (small().cov_prior_vec([1.0]), "cov_prior_vec"),
        (small().interaction_constraints([["x7"]]), "x7"),
        (small().num_trees(usize::MAX), "num_trees is too large"),
        (small().sig_sq_est(f64::NAN), "sig_sq_est"),
    ] {
        let m = message(o.bart_machine(&table, &d.y));
        assert!(m.contains(name), "{m}");
    }
    assert!(message(small().bart_machine(&table, &d.y[1..])).contains("119 rows"));
    let mut y = d.y.clone();
    y[3] = f64::NAN;
    assert!(message(small().bart_machine(&table, &y)).contains("missing"));
    assert!(message(small().bart_machine(&Table::new(), &[0.0; 0])).contains("rows"));
    assert!(message(d.table().numbers("x1", &d.x1)).contains("two columns"));
    assert!(message(d.table().numbers("x3", vec![1.0])).contains("1 rows"));
    assert!(message(Table::new().factor_codes("g", vec![0, 3], &["a", "b"])).contains("beyond"));
    assert!(message(Table::new().factor_codes("g", vec![0, 1], &["a", "a"])).contains("twice"));
    assert!(message(small().bart_machine(&Table::new().numbers("a\0b", &d.x1).unwrap(), &d.y)).contains("zero byte"));
    assert!(Error::Interrupted.to_string().contains("interrupted"));
}

#[test]
fn progress_stops_and_panics() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let mut shares = Vec::new();
    let with = options
        .progress(|share| {
            shares.push(share);
            ControlFlow::Continue(())
        })
        .bart_machine(&table, &d.y)
        .unwrap();
    assert!(!shares.is_empty() && shares.iter().all(|s| (0.0..=1.0).contains(s)));
    assert!(with.to_bytes().unwrap() == options.bart_machine(&table, &d.y).unwrap().to_bytes().unwrap());

    let stopped = options.progress(|_| ControlFlow::Break(())).bart_machine(&table, &d.y);
    assert!(matches!(stopped, Err(Error::Interrupted)));
    let mut calls = 0;
    let mut run = options.progress(|_| {
        calls += 1;
        ControlFlow::Break(())
    });
    assert!(matches!(run.k_fold_cv(&table, &d.y, &Grid::new(), &Folds::KFolds(3)), Err(Error::Interrupted)));
    assert!(matches!(run.cov_importance_test(&table, &d.y, &[], 5, None), Err(Error::Interrupted)));
    assert!(matches!(run.var_selection_by_permute(&table, &d.y, Selection::default()), Err(Error::Interrupted)));
    drop(run);
    assert_eq!(calls, 3);

    let panicked = std::panic::catch_unwind(|| options.progress(|_| panic!("in the progress function")).bart_machine(&d.table(), &d.y));
    assert_eq!(panicked.unwrap_err().downcast_ref::<&str>(), Some(&"in the progress function"));
    assert!(options.bart_machine(&table, &d.y).is_ok(), "the engine works after a panic");
}

#[test]
fn stopping_from_another_thread() {
    let d = Data::new();
    let table = d.table();
    let model = small().bart_machine(&table, &d.y).unwrap();
    let stop = Stop::new();
    let start = Instant::now();
    std::thread::scope(|s| {
        s.spawn(|| {
            std::thread::sleep(Duration::from_millis(200));
            stop.request();
        });
        let long = small().num_samples(1_000_000);
        assert!(matches!(stop.run(|| long.bart_machine(&table, &d.y)), Err(Error::Interrupted)));
    });
    assert!(start.elapsed() < Duration::from_secs(5), "{:?}", start.elapsed());
    // the flag stays raised, also for predictions, but only inside of run()
    assert!(matches!(stop.run(|| model.predict(&table)), Err(Error::Interrupted)));
    assert!(model.predict(&table).is_ok());
    // an inner run() has its own flag, and the outer one is back after it
    let inner = Stop::new();
    stop.run(|| {
        assert!(inner.run(|| model.predict(&table)).is_ok());
        assert!(matches!(model.predict(&table), Err(Error::Interrupted)));
    });
    stop.reset();
    assert!(stop.run(|| model.predict(&table)).is_ok());
}

#[test]
fn threads_share_a_model() {
    fn is_send_and_sync<T: Send + Sync>() {}
    is_send_and_sync::<(Model, Table, Options, Stop, Error)>();
    let d = Data::new();
    let table = d.table();
    let model = small().bart_machine(&table, &d.y).unwrap();
    let expected = model.predict(&table).unwrap();
    std::thread::scope(|s| {
        for t in 0..4 {
            let (model, table, expected) = (&model, &table, &expected);
            s.spawn(move || {
                for _ in 0..20 {
                    assert_eq!(&model.predict(table).unwrap(), expected);
                    // each thread reads its own error
                    let name = format!("no such column {t}");
                    assert!(message(small().interaction_constraints([[&name]]).bart_machine(table, expected)).contains(&name));
                    assert!(message(small().num_trees(0).bart_machine(table, expected)).contains("num_trees"));
                }
            });
        }
    });
    let moved = std::thread::spawn(move || model.num_trees()).join().unwrap();
    assert_eq!(moved, 10);
}

#[test]
fn matrices() {
    let m = Matrix::from_columns(2, 3, vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
    assert_eq!((m[(1, 0)], m[(0, 2)], m.column(1)), (2.0, 5.0, &[3.0, 4.0][..]));
    assert_eq!(m.row(1).copied().collect::<Vec<_>>(), [2.0, 4.0, 6.0]);
    assert!(std::panic::catch_unwind(|| m[(2, 0)]).is_err() && std::panic::catch_unwind(|| m[(0, 3)]).is_err());
    let table = Table::from_matrix(&["a", "b", "c"], &m).unwrap();
    assert_eq!(table.column_names().collect::<Vec<_>>(), ["a", "b", "c"]);
    assert!(Table::from_matrix(&["a"], &m).is_err());
    let empty = Matrix::<f64>::from_columns(2, 0, vec![]);
    assert_eq!(empty.row(1).count(), 0);
}

#[cfg(feature = "ndarray")]
#[test]
fn arrays() {
    use ndarray::{array, Array2, ShapeBuilder};
    let by_rows = array![[1.0, 3.0, 5.0], [2.0, 4.0, 6.0]];
    let m = Matrix::from_columns(2, 3, vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
    assert_eq!(Array2::from(m), by_rows);
    let d = Data::new();
    let names = ["x1", "x2"];
    let columns: Vec<f64> = d.x1.iter().chain(&d.x2).copied().collect();
    let by_columns = Array2::from_shape_vec((N, 2).f(), columns).unwrap();
    let by_rows = Array2::from_shape_fn((N, 2), |(i, j)| by_columns[(i, j)]);
    let table = Table::new().numbers("x1", &d.x1).unwrap().numbers("x2", &d.x2).unwrap();
    let expected = small().bart_machine(&table, &d.y).unwrap().to_bytes().unwrap();
    for array in [&by_columns, &by_rows] {
        let table = Table::from_array(&names, array).unwrap();
        assert!(small().bart_machine(&table, &d.y).unwrap().to_bytes().unwrap() == expected);
    }
    assert!(Table::from_array(&["a"], &by_rows).is_err());
}
