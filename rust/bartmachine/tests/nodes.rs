//! The functions of 2.3.0 for convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix,
//! against bindings/reference (what R gives: make_convergence_reference.R, make_nodes_reference.R), number for number with `==`

use bartmachine::{dummify_data, ols_residuals, permutation_stop_after, ConvergenceOptions, Model, Options, Response, Table};
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

/// The columns of a CSV file by name, as texts
fn csv(path: PathBuf) -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(path).unwrap();
    let mut lines = text.lines();
    let mut columns: Vec<_> = lines.next().unwrap().split(',').map(|h| (h.to_string(), Vec::new())).collect();
    for line in lines {
        for (column, field) in columns.iter_mut().zip(line.split(',')) {
            column.1.push(field.to_string());
        }
    }
    columns.into_iter().collect()
}
fn numbers(values: &[String]) -> Vec<f64> {
    values.iter().map(|v| if v.is_empty() { f64::NAN } else { v.parse().unwrap() }).collect()
}

/// A file of lines "<name> <numbers>", in its order
fn lines(path: PathBuf) -> Vec<(String, Vec<f64>)> {
    fs::read_to_string(path)
        .unwrap()
        .lines()
        .map(|line| {
            let mut parts = line.split(' ');
            (parts.next().unwrap().to_string(), parts.map(|v| v.parse::<f64>().unwrap()).collect())
        })
        .collect()
}
fn same(name: &str, got: &[f64], expected: &[f64]) {
    assert_eq!(got.len(), expected.len(), "{name}: the number of numbers");
    for (k, (g, e)) in got.iter().zip(expected).enumerate() {
        assert!(g == e || (g.is_nan() && e.is_nan()), "{name}[{k}]: {g:?}, R {e:?}");
    }
}

struct Reference {
    name: &'static str,
    data: HashMap<String, Vec<String>>,
}

impl Reference {
    fn new(name: &'static str) -> Self {
        Reference { name, data: csv(folder(name).join("data.csv")) }
    }
    fn table(&self, rows: usize) -> Table<'static> {
        let group: Vec<Option<&String>> = self.data["group"][..rows].iter().map(|g| Some(g).filter(|g| !g.is_empty())).collect();
        Table::new()
            .numbers("x1", numbers(&self.data["x1"][..rows]))
            .and_then(|t| t.numbers("x2", numbers(&self.data["x2"][..rows])))
            // every level, in the order of the training data, also for rows that miss some
            .and_then(|t| {
                let codes = group.iter().map(|g| g.map_or(-1, |g| ["blue", "green", "red"].iter().position(|l| l == g).unwrap() as i32)).collect();
                t.factor_codes("group", codes, &["blue", "green", "red"])
            })
            .unwrap()
    }
    fn classification(&self) -> bool {
        self.name == "classification"
    }
    fn options(&self) -> Options {
        let c = self.classification();
        Options::new()
            .num_trees(10)
            .num_burn_in(50)
            .num_samples(100)
            .num_chains(2)
            .seed(if c { 12 } else { 11 })
            .use_missing_data(c)
            .missing_indicators(c)
            .num_threads(2)
    }
    fn y(&self) -> Vec<f64> {
        numbers(&self.data["y"])
    }
    fn response(&self) -> Response<'static> {
        if self.classification() {
            Response::classes(&self.data["y"]).unwrap()
        } else {
            self.y().into()
        }
    }
    fn fit(&self, options: Options) -> Model {
        options.bart_machine(&self.table(60), self.response()).unwrap()
    }
}

// ---- convergence diagnostics

fn same_diagnostics(kind: &str, file: &str, d: &bartmachine::ConvergenceDiagnostics, max_rows_shown: usize) {
    let expected = lines(folder(kind).join(format!("{file}_values.txt")));
    assert_eq!(d.results().len(), expected.len(), "{kind}/{file}: the number of results");
    for (name, values) in &expected {
        // the reference counts the rows and chains from 1, as R does; Rust counts them from 0
        let shifted: Vec<f64>;
        let want = if ["row", "rows", "chains_f"].contains(&name.as_str()) {
            shifted = values.iter().map(|v| v - 1.0).collect();
            &shifted
        } else {
            values
        };
        same(&format!("{kind}/{file}: {name}"), &d.results()[name.as_str()].values, want);
    }
    let text = fs::read_to_string(folder(kind).join(format!("{file}.txt"))).unwrap();
    assert_eq!(d.text(max_rows_shown).unwrap(), text, "{kind}/{file}");
    if max_rows_shown == 10 {
        assert_eq!(d.to_string(), text);
    }
}

#[test]
fn convergence_diagnostics_are_those_of_r() {
    for kind in ["regression", "classification"] {
        let r = Reference::new(kind);
        let training = r.table(60);
        let model = r.fit(r.options());
        let d = model.bart_machine_convergence_diagnostics(Some(&training), &ConvergenceOptions::new()).unwrap();
        same_diagnostics(kind, "convergence_fit", &d, 10);
        assert_eq!(d.converged(), Some(false));
        if kind == "regression" {
            // R's rows 5, 1, 60, 22, 37, from 0
            let rows = ConvergenceOptions::new().rows([4, 0, 59, 21, 36]).rhat_threshold(1.05).geweke_frac1(0.2).geweke_frac2(0.4).geweke_z_threshold(1.0);
            let d = model.bart_machine_convergence_diagnostics(Some(&training), &rows).unwrap();
            same_diagnostics(kind, "convergence_rows", &d, 1);
            // the base: the first f(x) entry is row 4 (R's 5), the rows checked include row 0 (R's 1), the chains used for f(x) start at 0
            let (quantity, row) = (&d.results()["quantity"].values, &d.results()["row"].values);
            let first = quantity.iter().position(|&q| q == 3.0).unwrap();
            assert!(row[first] == 4.0 && row[0].is_nan() && d.results()["rows"].values.contains(&0.0) && d.results()["chains_f"].values[0] == 0.0);
            let uneven = r.fit(r.options().num_chains(3).thin(2).dispersed_starts(true));
            let d = uneven.bart_machine_convergence_diagnostics(Some(&training), &ConvergenceOptions::new().num_rows(7)).unwrap();
            same_diagnostics(kind, "convergence_uneven", &d, 10);
        }
        // refusals: a row beyond the data (60 rows: 0 to 59), f(x) without the training data, thresholds out of range
        assert!(model.bart_machine_convergence_diagnostics(Some(&training), &ConvergenceOptions::new().rows([60])).is_err());
        assert!(model.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new()).is_err());
        assert!(model.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new().num_rows(0).geweke_frac1(0.6)).is_err());
        assert!(model.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new().num_rows(0).rhat_threshold(0.99)).is_err());

        let loaded = Model::try_from(bartmachine::bart_machine_load(folder(kind).join("model.bart")).unwrap()).unwrap();
        let d = loaded.bart_machine_convergence_diagnostics(None, &ConvergenceOptions::new().num_rows(0)).unwrap();
        same_diagnostics(kind, "convergence_loaded", &d, 10);
    }
}

// ---- nodes, the model matrix, the linearity test

fn check_nodes(kind: &'static str) {
    const K: usize = 9; // the rows of new data
    let r = Reference::new(kind);
    let expected: HashMap<String, Vec<f64>> = lines(folder("nodes").join(format!("{kind}.txt"))).into_iter().collect();
    let training = r.table(60);
    let first_k = r.table(K);
    let y = r.y();

    same("ols_residuals", &ols_residuals(&training, &y).unwrap(), &expected["ols_residuals"]);
    let (names, matrix) = dummify_data(&training, None).unwrap();
    assert_eq!(names, ["x1", "x2", "group_blue", "group_green", "group_red"]);
    same("model_matrix", matrix.as_slice(), &expected["model_matrix"]);

    let mut options = r.options();
    options.keep_leaf_y_avg = true;
    let (names_with, with_options) = dummify_data(&training, Some(&options)).unwrap();
    assert_eq!(names_with.len(), with_options.num_columns());
    same("model matrix with the options: x1", with_options.column(0), &numbers(&r.data["x1"]));

    let model = r.fit(options.clone());
    let (g, m, n) = (model.num_samples(), model.num_trees(), 60);
    let weights = model.get_projection_weights(&training, None, Some(&first_k)).unwrap();
    assert_eq!((weights.num_rows(), weights.num_columns()), (K, n));
    same("projection_weights", weights.as_slice(), &expected["projection_weights"]);
    let all_weights = model.get_projection_weights(&training, None, None).unwrap();
    for i in 0..n {
        same("projection_weights of the training rows", &all_weights.column(i)[..K], weights.column(i));
    }

    let same_leaf = model.node_prediction_training_data_indices(&training, Some(&first_k)).unwrap();
    assert_eq!(same_leaf.len(), K * g * m * n);
    let mut counts = vec![0.0; K * g * m];
    let mut first_two = vec![0.0; K * 2 * m * n];
    for i in 0..n {
        for t in 0..m {
            for s in 0..g {
                for row in 0..K {
                    let v = f64::from(u8::from(same_leaf[row + K * (s + g * (t + m * i))]));
                    counts[row + K * (s + g * t)] += v;
                    if s < 2 {
                        first_two[row + K * (s + 2 * (t + m * i))] = v;
                    }
                }
            }
        }
    }
    same("same_leaf_counts", &counts, &expected["same_leaf_counts"]);
    same("same_leaf_samples_1_2", &first_two, &expected["same_leaf_samples_1_2"]);
    let (leaves, leaves_k) = (model.leaves(&training).unwrap(), model.leaves(&first_k).unwrap());
    assert!(leaves.iter().all(|&l| l >= 0), "a leaf below 0, the root");
    for i in 0..n {
        for t in 0..m {
            for s in 0..g {
                for row in 0..K {
                    let shared = leaves_k[row + K * (s + g * t)] == leaves[i + n * (s + g * t)];
                    assert_eq!(shared, same_leaf[row + K * (s + g * (t + m * i))]);
                }
            }
        }
    }

    for sample in [0, 39] {
        let nodes = model.extract_raw_node_data(Some(&training), sample).unwrap();
        assert_eq!(nodes.len(), 13);
        // the base: the first tree is 0, its root node 0 at depth 0 (as the reference, from 0 like Rust)
        assert_eq!((nodes["tree"].values[0], nodes["node"].values[0], nodes["depth"].values[0]), (0.0, 0.0, 0.0));
        for column in nodes.iter() {
            let name = format!("nodes_{}.{}", sample + 1, column.name);
            same(&name, &column.values, &expected[&name]);
        }
        let without = model.extract_raw_node_data(None, sample).unwrap();
        assert!(without["num_records"].values.iter().chain(&without["posterior_variance"].values).all(|v| v.is_nan()));
        same("leaf_value without the training data", &without["leaf_value"].values, &nodes["leaf_value"].values);
    }
    assert!(model.extract_raw_node_data(Some(&first_k), 0).is_err());
    assert!(model.extract_raw_node_data(Some(&training), g).is_err());
    assert!(model.get_projection_weights(&first_k, None, None).is_err());

    // a loaded model has the trees, without y_avg and the record of sigma^2 and k
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    let nodes = loaded.extract_raw_node_data(Some(&training), 39).unwrap();
    same("nodes_40.num_records", &nodes["num_records"].values, &expected["nodes_40.num_records"]);
    same("nodes_40.leaf_value", &nodes["leaf_value"].values, &expected["nodes_40.leaf_value"]);
    assert!(nodes["y_avg"].values.iter().chain(&nodes["posterior_variance"].values).all(|v| v.is_nan()));
    same("projection_weights", loaded.get_projection_weights(&training, None, Some(&first_k)).unwrap().as_slice(), &expected["projection_weights"]);

    // cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)
    if let Some(stop_after) = expected.get("permutation.stop_after") {
        assert_eq!(permutation_stop_after(0.2, 19).unwrap() as f64, stop_after[0]);
        for threads in [1, 3] {
            let test = options.clone().num_threads(threads).cov_importance_test(&training, r.response(), &["x2"], 19, Some(0.2)).unwrap();
            same("permutation.fit", &[test.fit], &expected["permutation.fit"]);
            same("permutation.permuted_fits", &test.permuted_fits, &expected["permutation.permuted_fits"]);
            same("permutation.p_value", &[test.p_value], &expected["permutation.p_value"]);
        }
        let all = options.cov_importance_test(&training, r.response(), &["x2"], 19, None).unwrap();
        assert_eq!(all.permuted_fits.len(), 19);
        assert_eq!(all.permuted_fits[..expected["permutation.permuted_fits"].len()], expected["permutation.permuted_fits"][..]);
    }
}

#[test]
fn nodes_and_model_matrix_of_regression_are_those_of_r() {
    check_nodes("regression");
}

#[test]
fn nodes_and_model_matrix_of_classification_are_those_of_r() {
    check_nodes("classification");
}

#[test]
fn stop_after_is_that_of_r() {
    assert_eq!(permutation_stop_after(f64::NAN, 19).unwrap(), 0);
    assert_eq!(permutation_stop_after(0.0, 19).unwrap(), 1);
    assert_eq!(permutation_stop_after(0.05, 99).unwrap(), 5);
    assert!(permutation_stop_after(1.5, 19).is_err());
}

/// linearity_test(X = x1, x2, g of wrappers/data.csv, y = end_time, stop_alpha = 0.2), which stops early
#[test]
fn linearity_test_is_that_of_r() {
    let d = csv(folder("wrappers").join("data.csv"));
    let expected: HashMap<String, Vec<f64>> = lines(folder("nodes").join("linearity.txt")).into_iter().collect();
    let table = Table::new()
        .numbers("x1", numbers(&d["x1"]))
        .and_then(|t| t.numbers("x2", numbers(&d["x2"])))
        .and_then(|t| t.factor("g", &d["g"]))
        .unwrap();
    let end_time = numbers(&d["end_time"]);
    same("ols_residuals", &ols_residuals(&table, &end_time).unwrap(), &expected["ols_residuals"]);
    let options = Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(11);
    for threads in [1, 4] {
        let test = options.clone().num_threads(threads).linearity_test(&table, &end_time, 19, Some(0.2)).unwrap();
        assert!(test.permuted_fits.len() < 19);
        same("permutation.fit", &[test.fit], &expected["permutation.fit"]);
        same("permutation.permuted_fits", &test.permuted_fits, &expected["permutation.permuted_fits"]);
        same("permutation.p_value", &[test.p_value], &expected["permutation.p_value"]);
    }
}
