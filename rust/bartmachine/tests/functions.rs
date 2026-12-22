//! Every function at least once, and what must be an error

use bartmachine::{engine_version, Error, Folds, Grid, Matrix, Model, Options, Response, Selection, Stop, Table, VarianceEstimate};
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
    assert_eq!((o.num_trees, o.k, o.alpha, o.seed, o.sig_sq_est), (50, 2.0, 0.95, None, None));
    assert!(o.num_threads >= 1);
    assert!(engine_version().split('.').count() >= 3);
}

#[test]
fn a_model_and_what_is_in_it() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let model = options.fit(&table, &d.y).unwrap();
    assert_eq!((model.num_trees(), model.num_samples(), model.num_features(), model.is_classification()), (10, 60, 5, false));
    assert_eq!(model.feature_names(), ["x1", "x2", "group_a", "group_b", "group_c"]);
    let mean = model.predict(&table).unwrap();
    let rmse = (mean.iter().zip(&d.y).map(|(m, y)| (m - y).powi(2)).sum::<f64>() / N as f64).sqrt();
    assert!(rmse < 0.5, "{rmse}");
    let draws = model.posterior(&table).unwrap();
    assert!((draws.row(7).sum::<f64>() / 60.0 - mean[7]).abs() < 1e-9 && draws[(7, 3)] == draws.column(3)[7]);
    for (i, m) in model.credible_intervals(&table, 0.9).unwrap().iter().zip(&mean) {
        assert!(i.lower <= *m && *m <= i.upper);
    }
    let exact = model.prediction_intervals(&table, 0.9).unwrap();
    let simulated = model.simulated_prediction_intervals(&table, 0.9, 5000).unwrap();
    assert!(exact.iter().zip(&simulated).all(|(a, b)| a != b && (a.lower - b.lower).abs() < 0.3 && (a.upper - b.upper).abs() < 0.3));
    assert!(message(model.simulated_prediction_intervals(&table, 0.9, 0)).contains("positive"));

    let shares = model.inclusion_proportions().unwrap();
    assert!((shares.iter().map(|s| s.1).sum::<f64>() - 1.0).abs() < 1e-12 && shares[0].0 == "x1" && shares[0].1 > shares[1].1);
    let pairs = model.interaction_counts().unwrap();
    assert!((pairs.num_rows(), pairs.num_columns()) == (5, 5) && pairs[(1, 0)] == 0 && pairs.as_slice().iter().sum::<i32>() > 0);
    let c = model.convergence().unwrap();
    assert!(c.rhat > 0.9 && c.ess_bulk > 0.0 && c.ess_tail > 0.0);
    let dependence = model.partial_dependence(&table, "x1", &[0.1, 0.9]).unwrap();
    assert_eq!((dependence.num_rows(), dependence.num_columns()), (2, 60));
    let average = |i| dependence.row(i).sum::<f64>() / 60.0;
    let difference = average(1) - average(0);
    assert!((3.0..5.0).contains(&difference), "{difference}");
    assert!(message(model.partial_dependence(&table, "x3", &[0.1])).contains("x3"));
    assert!(message(model.partial_dependence(&table, "x1", &[])).contains("values"));
}

#[test]
fn every_option_reaches_the_engine() {
    let d = Data::new();
    let table = d.table();
    let base = small();
    let usual = base.fit(&table, &d.y).unwrap().to_bytes().unwrap();
    assert!(base.fit(&table, &d.y).unwrap().to_bytes().unwrap() == usual, "the same seed must give the same model");
    let other = |name: &str, o: Options| {
        let bytes = o.fit(&table, &d.y).unwrap_or_else(|e| panic!("{name}: {e}")).to_bytes().unwrap();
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
    other("sparse", b().sparse(!Options::new().sparse));
    other("num_warm_start", b().num_warm_start(3));
    other("factor_orders", b().factor_orders(4));
    other("s_sq_y", b().s_sq_y(VarianceEstimate::Variance));
    other("sig_sq_est", b().sig_sq_est(2.0));
    other("seed", b().seed(4));
    other("use_missing_data", b().use_missing_data(true));
    other("cov_prior_vec", b().cov_prior_vec([5.0, 1.0, 1.0]));
    other("interaction_constraints", b().interaction_constraints([&["x1"][..], &["x2", "group"]]));
    // keep_leaf_y_avg changes no draw, and the file never holds the averages
    assert!(!Options::new().keep_leaf_y_avg);
    assert!(base.clone().keep_leaf_y_avg(true).fit(&table, &d.y).unwrap().to_bytes().unwrap() == usual, "keep_leaf_y_avg changed the model");

    let mut holes = d.x1.clone();
    holes[0] = f64::NAN;
    let table = Table::new().numbers("x1", &holes).unwrap();
    let features = |o: Options| o.fit(&table, &d.y).unwrap().feature_names();
    assert_eq!(features(b().use_missing_data(true)), ["x1"]);
    assert_eq!(features(b().use_missing_data(true).missing_indicators(true)), ["x1", "M_x1"]);

    let constrained = base.clone().interaction_constraints([&["x1"][..], &["x2", "group"]]).fit(&d.table(), &d.y).unwrap();
    let pairs = constrained.interaction_counts().unwrap();
    assert!((1..5).all(|j| pairs[(0, j)] == 0));
}

#[test]
fn classes() {
    let (d, options) = (Data::new(), small());
    let table = d.table();
    let labels = d.labels();
    let model = options.fit(&table, Response::classes(&labels).unwrap()).unwrap();
    assert!(model.is_classification());
    assert_eq!(model.classes(), Some(["high", "low"]));
    let p = model.predict(&table).unwrap();
    assert!(p.iter().all(|p| (0.0..=1.0).contains(p)));
    let right = model.predict_classes(&table, 0.5).unwrap().iter().zip(&labels).filter(|(a, b)| a == b).count();
    assert!(right > 100, "{right}");
    // the other class asked for: the same data with the response turned round
    let high = options.fit(&table, Response::target_class(&labels, "high").unwrap()).unwrap();
    assert_eq!(high.classes(), Some(["low", "high"]));
    let q = high.predict(&table).unwrap();
    assert!((0..N).filter(|&i| (p[i] > 0.5) != (q[i] > 0.5)).count() > 100);

    assert!(message(model.sigsqs()).contains("sigma"));
    assert!(message(model.prediction_intervals(&table, 0.9)).contains("classification"));
    assert!(model.convergence().unwrap().rhat > 0.9);
    // a file does not hold the names
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert!(loaded.classes().is_none());
    assert!(message(loaded.predict_classes(&table, 0.5)).contains("with_classes"));
    let loaded = loaded.with_classes(["high", "low"]).unwrap();
    assert_eq!(loaded.predict_classes(&table, 0.5).unwrap(), model.predict_classes(&table, 0.5).unwrap());

    assert!(message(Response::classes(&["a", "a"])).contains("two classes"));
    assert!(message(Response::classes(&["a", "b", "c"])).contains("has 3"));
    assert!(message(Response::target_class(&["a", "b"], "z")).contains("\"z\""));
    let regression = options.fit(&table, &d.y).unwrap();
    assert!(message(regression.predict_classes(&table, 0.5)).contains("no classes"));
    assert!(message(regression.with_classes(["a", "b"])).contains("no classes"));
}

#[test]
fn files_and_bytes() {
    let d = Data::new();
    let table = d.table();
    let mut model = small().fit(&table, &d.y).unwrap();
    let path = std::path::Path::new(env!("CARGO_TARGET_TMPDIR")).join("a model with a \u{e9}.bart");
    model.save(&path).unwrap();
    let loaded = Model::load(&path).unwrap();
    assert_eq!(loaded.predict(&table).unwrap(), model.predict(&table).unwrap());
    model.set_num_threads(1);
    assert_eq!(loaded.posterior(&table).unwrap(), model.posterior(&table).unwrap());
    std::fs::remove_file(&path).unwrap();
    assert!(matches!(Model::load(&path), Err(Error::Io(_))));
    let bytes = model.to_bytes().unwrap();
    assert!(message(Model::from_bytes(&bytes[..bytes.len() - 1])).contains("cut short"));
    assert!(message(Model::from_bytes(b"something else")).contains("not a file"));
    assert!(message(Model::from_bytes(&[])).contains("not a file"));
}

#[test]
fn new_data() {
    let d = Data::new();
    let model = small().fit(&d.table(), &d.y).unwrap();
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
    assert!(message(small().fit(&table, &d.y)).contains("use_missing_data"));
    for indicators in [false, true] {
        let model = small().use_missing_data(true).missing_indicators(indicators).fit(&table, &d.y).unwrap();
        // rows 0 to 4 have x1 = 0.1, ..., 0.5 and the group `first`, then come all levels that the table lists
        let at = |first: Option<&str>, levels: &[&str], codes: Vec<i32>| {
            let x1: Vec<f64> = (1..=codes.len()).map(|i| i as f64 / 10.0).collect();
            let table = Table::new().numbers("x1", x1).unwrap();
            let table = match first {
                None => table.factor_codes("group", codes, levels).unwrap(),
                Some(level) => table.factor("group", &[level; 5]).unwrap(),
            };
            model.posterior(&table).unwrap()
        };
        // a missing level predicts the same, whatever levels the new data list, or none
        let missing = at(None, &["a", "b", "c"], vec![-1; 5]);
        assert_eq!(at(None, &[], vec![-1; 5]), missing);
        assert_eq!(at(None, &["c"], vec![-1; 5]), missing);
        assert_eq!(at(None, &["z", "b"], vec![-1; 5]), missing);
        let nothing: [Option<&str>; 5] = [None; 5];
        let x1 = [0.1, 0.2, 0.3, 0.4, 0.5];
        let from_values = Table::new().numbers("x1", &x1).unwrap().factor_with_missing("group", &nothing).unwrap();
        assert_eq!(model.posterior(&from_values).unwrap(), missing);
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
    let out = options.cross_validate(&table, &d.y, &grid, &Folds::Random(4)).unwrap();
    assert_eq!((out.num_rows(), out.num_columns()), (N, 4));
    assert_ne!(out.column(0), out.column(1));
    let folds = Folds::Given((0..N).map(|i| (i % 4) as i32).collect()); // folds 0 to 3, from 0 as Rust indexes
    let one = options.cross_validate(&table, &d.y, &Grid::new(), &folds).unwrap();
    // the grid's third point is (5, 5 trees): the same as setting the options
    let set = options.clone().k(5.0).num_trees(5).cross_validate(&table, &d.y, &Grid::new(), &folds).unwrap();
    let in_grid = options.cross_validate(&table, &d.y, &Grid::new().k([2.0, 5.0]).num_trees([5, 10]), &folds).unwrap();
    assert_eq!(in_grid.column(2), set.column(0));
    assert_eq!(in_grid.column(1), one.column(0));
    let classes = Response::classes(&d.labels()).unwrap();
    let p = options.cross_validate(&table, classes.clone(), &Grid::new(), &folds).unwrap();
    assert!(p.as_slice().iter().all(|p| (0.0..=1.0).contains(p)));
    assert!(message(options.cross_validate(&table, &d.y, &grid, &Folds::Random(1))).contains("num_folds"));
    assert!(message(options.cross_validate(&table, &d.y, &grid, &Folds::Given(vec![0, 1]))).contains("fold"));
    let below = Folds::Given((0..N).map(|i| (i % 4) as i32 - 1).collect());
    assert!(message(options.cross_validate(&table, &d.y, &grid, &below)).contains("from 0"));

    let test = options.permutation_test(&table, &d.y, &["x1"], 19).unwrap();
    assert!((test.p_value - 0.05).abs() < 1e-12 && test.fit > 0.9 && test.permuted_fits.len() == 19, "{test:?}");
    let all = options.permutation_test(&table, classes, &[], 19).unwrap();
    assert!((all.p_value - 0.05).abs() < 1e-12 && all.fit < 0.2, "{all:?}");
    assert!(message(options.permutation_test(&table, &d.y, &["x9"], 19)).contains("x9"));

    let selection = Selection { num_replicates: 2, num_permutations: 19, num_trees: 10, alpha: 0.05 };
    let selected = options.select_variables(&table, &d.y, selection).unwrap();
    assert_eq!(selected.features, ["x1", "x2", "group_a", "group_b", "group_c"]);
    assert!((selected.inclusion.iter().sum::<f64>() - 1.0).abs() < 1e-9);
    assert!(selected.names(&selected.local).contains(&"x1") && !selected.names(&selected.global_max).contains(&"x2"), "{selected:?}");
    let orders = options.clone().factor_orders(3).select_variables(&table, &d.y, selection).unwrap();
    assert_eq!(orders.features, options.clone().factor_orders(3).fit(&table, &d.y).unwrap().feature_names());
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
        let m = message(o.fit(&table, &d.y));
        assert!(m.contains(name), "{m}");
    }
    assert!(message(small().fit(&table, &d.y[1..])).contains("119 rows"));
    let mut y = d.y.clone();
    y[3] = f64::NAN;
    assert!(message(small().fit(&table, &y)).contains("missing"));
    assert!(message(small().fit(&Table::new(), &[0.0; 0])).contains("rows"));
    assert!(message(d.table().numbers("x1", &d.x1)).contains("two columns"));
    assert!(message(d.table().numbers("x3", vec![1.0])).contains("1 rows"));
    assert!(message(Table::new().factor_codes("g", vec![0, 3], &["a", "b"])).contains("beyond"));
    assert!(message(Table::new().factor_codes("g", vec![0, 1], &["a", "a"])).contains("twice"));
    assert!(message(small().fit(&Table::new().numbers("a\0b", &d.x1).unwrap(), &d.y)).contains("zero byte"));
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
        .fit(&table, &d.y)
        .unwrap();
    assert!(!shares.is_empty() && shares.iter().all(|s| (0.0..=1.0).contains(s)));
    assert!(with.to_bytes().unwrap() == options.fit(&table, &d.y).unwrap().to_bytes().unwrap());

    let stopped = options.progress(|_| ControlFlow::Break(())).fit(&table, &d.y);
    assert!(matches!(stopped, Err(Error::Interrupted)));
    let mut calls = 0;
    let mut run = options.progress(|_| {
        calls += 1;
        ControlFlow::Break(())
    });
    assert!(matches!(run.cross_validate(&table, &d.y, &Grid::new(), &Folds::Random(3)), Err(Error::Interrupted)));
    assert!(matches!(run.permutation_test(&table, &d.y, &[], 5), Err(Error::Interrupted)));
    assert!(matches!(run.select_variables(&table, &d.y, Selection::default()), Err(Error::Interrupted)));
    drop(run);
    assert_eq!(calls, 3);

    let panicked = std::panic::catch_unwind(|| options.progress(|_| panic!("in the progress function")).fit(&d.table(), &d.y));
    assert_eq!(panicked.unwrap_err().downcast_ref::<&str>(), Some(&"in the progress function"));
    assert!(options.fit(&table, &d.y).is_ok(), "the engine works after a panic");
}

#[test]
fn stopping_from_another_thread() {
    let d = Data::new();
    let table = d.table();
    let model = small().fit(&table, &d.y).unwrap();
    let stop = Stop::new();
    let start = Instant::now();
    std::thread::scope(|s| {
        s.spawn(|| {
            std::thread::sleep(Duration::from_millis(200));
            stop.request();
        });
        let long = small().num_samples(1_000_000);
        assert!(matches!(stop.run(|| long.fit(&table, &d.y)), Err(Error::Interrupted)));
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
    let model = small().fit(&table, &d.y).unwrap();
    let expected = model.predict(&table).unwrap();
    std::thread::scope(|s| {
        for t in 0..4 {
            let (model, table, expected) = (&model, &table, &expected);
            s.spawn(move || {
                for _ in 0..20 {
                    assert_eq!(&model.predict(table).unwrap(), expected);
                    // each thread reads its own error
                    let name = format!("no such column {t}");
                    assert!(message(small().interaction_constraints([[&name]]).fit(table, expected)).contains(&name));
                    assert!(message(small().num_trees(0).fit(table, expected)).contains("num_trees"));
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
    let expected = small().fit(&table, &d.y).unwrap().to_bytes().unwrap();
    for array in [&by_columns, &by_rows] {
        let table = Table::from_array(&names, array).unwrap();
        assert!(small().fit(&table, &d.y).unwrap().to_bytes().unwrap() == expected);
    }
    assert!(Table::from_array(&["a"], &by_rows).is_err());
}
