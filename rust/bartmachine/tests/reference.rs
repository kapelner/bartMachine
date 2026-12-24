//! The reference models of bindings/reference, which every language reproduces exactly

use bartmachine::{CountType, Model, Options, Response, Table};
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

/// The columns of a CSV file by name, as texts
fn read(name: &str, file: &str) -> Vec<(String, Vec<String>)> {
    let text = fs::read_to_string(folder(name).join(file)).unwrap();
    let mut lines = text.lines();
    let mut columns: Vec<_> = lines.next().unwrap().split(',').map(|h| (h.to_string(), Vec::new())).collect();
    for line in lines {
        for (column, field) in columns.iter_mut().zip(line.split(',')) {
            column.1.push(field.to_string());
        }
    }
    columns
}
fn numbers(values: &[String]) -> Vec<f64> {
    values.iter().map(|v| if v.is_empty() { f64::NAN } else { v.parse().unwrap() }).collect()
}

struct Reference {
    name: &'static str,
    data: HashMap<String, Vec<String>>,
}

impl Reference {
    fn new(name: &'static str) -> Self {
        Reference { name, data: read(name, "data.csv").into_iter().collect() }
    }
    fn table(&self) -> Table<'static> {
        let group: Vec<Option<&String>> = self.data["group"].iter().map(|g| Some(g).filter(|g| !g.is_empty())).collect();
        Table::new()
            .numbers("x1", numbers(&self.data["x1"]))
            .and_then(|t| t.numbers("x2", numbers(&self.data["x2"])))
            .and_then(|t| t.factor_with_missing("group", &group))
            .unwrap()
    }
    fn options(&self, num_threads: usize) -> Options {
        let mut o = Options::new().num_threads(num_threads);
        for line in fs::read_to_string(folder(self.name).join("options.txt")).unwrap().lines() {
            let (name, value) = line.split_once('=').unwrap();
            let value: i32 = value.parse().unwrap();
            match name {
                "num_trees" => o.num_trees = value as usize,
                "num_burn_in" => o.num_burn_in = value as usize,
                "num_samples" => o.num_samples = value as usize,
                "num_chains" => o.num_chains = value as usize,
                "seed" => o.seed = Some(value),
            "sparse" => o.sparse = Some(value != 0),
            "sample_k" => o.sample_k = (value >= 0).then_some(value != 0),
                "classification" => assert_eq!(self.name, "classification"),
                "use_missing_data" => o.use_missing_data = value != 0,
                "missing_indicators" => o.missing_indicators = value != 0,
                _ => panic!("unknown option {name}"),
            }
        }
        o
    }
    fn response(&self) -> Response<'static> {
        let y = &self.data["y"];
        if self.name == "classification" {
            Response::classes(y).unwrap()
        } else {
            numbers(y).into()
        }
    }
    fn fit(&self, num_threads: usize) -> Model {
        self.options(num_threads).bart_machine(&self.table(), self.response()).unwrap()
    }
    /// R's print() of the fit (1 thread) and of the file, with the build time masked
    fn test_summary(&self) {
        let mask = |t: &str| {
            let at = t.find("built in ").map(|i| {
                let rest = &t[i + 9..];
                let end = rest.find(|c: char| !(c.is_ascii_digit() || c == '.')).unwrap();
                assert!(rest[end..].starts_with(" secs") || rest[end..].starts_with(" mins"));
                i + 9 + end
            });
            match at {
                Some(end) => format!("{}built in TIME{}", &t[..t.find("built in ").unwrap()], &t[end..]),
                None => t.to_string(),
            }
        };
        let expected = |file: &str| mask(&fs::read_to_string(folder(self.name).join(file)).unwrap());
        let fitted = self.fit(1);
        assert_eq!(mask(&fitted.summary().unwrap()), expected("summary_fit.txt"));
        assert_eq!(fitted.num_rows(), 60);
        if self.name == "classification" {
            assert_eq!(mask(&fitted.summary_with(Some(["0", "1"]), 0.7).unwrap()), expected("summary_fit_prob_rule_0.7.txt"));
        }
        let loaded = Model::try_from(bartmachine::bart_machine_load(folder(self.name).join("model.bart")).unwrap()).unwrap();
        assert_eq!(loaded.num_rows(), 0);
        assert_eq!(mask(&loaded.summary().unwrap()), expected("summary_loaded.txt"));
    }
    /// R's bartMachineArr(fit, R = 3), averaged as R's predict() of it does
    fn test_array(&self) {
        let table = self.table();
        let expected = numbers(&read(self.name, "array_predictions.csv")[0].1);
        for num_threads in [1, 4] {
            let arr = self.options(num_threads).bart_machine_arr(&table, self.response(), 3).unwrap();
            assert_eq!(arr.len(), 3);
            assert!(arr[0].to_bytes().unwrap() == fs::read(folder(self.name).join("model.bart")).unwrap());
            let average = bartmachine::predict_bart_machine_arr(&arr.iter().collect::<Vec<_>>(), &table).unwrap();
            assert!(average == expected, "the average of the array differs from R's");
            let replicates = self.options(num_threads).replicates(&table, self.response(), 2).unwrap();
            assert!(replicates.iter().zip(&arr[1..]).all(|(a, b)| a.to_bytes().unwrap() == b.to_bytes().unwrap()));
        }
        assert!(self.options(1).replicates(&table, self.response(), 0).is_err());
    }
    /// Compares what the model predicts with the files, exactly
    fn check(&self, model: &Model) {
        let table = self.table();
        let expected = read(self.name, "predictions.csv");
        let mut found = vec![model.predict(&table).unwrap()];
        let mut intervals = vec![model.calc_credible_intervals(&table, 0.95).unwrap()];
        if !model.is_classification() {
            intervals.push(model.calc_prediction_intervals(&table, 0.95, None).unwrap());
        }
        for i in intervals {
            found.push(i.iter().map(|i| i.lower).collect());
            found.push(i.iter().map(|i| i.upper).collect());
        }
        assert_eq!(found.len(), expected.len());
        for (found, (name, expected)) in found.iter().zip(&expected) {
            assert_eq!(found, &numbers(expected), "{name}");
        }
        let posterior = model.bart_machine_get_posterior(&table).unwrap();
        assert_eq!((posterior.num_rows(), posterior.num_columns()), (60, 100));
        assert_eq!(posterior.row(0).copied().collect::<Vec<_>>(), numbers(&read(self.name, "posterior_row1.csv")[0].1));

        let counts = model.get_var_counts_over_chain(CountType::Splits).unwrap();
        let expected = read(self.name, "split_counts.csv");
        assert_eq!(model.feature_names(), expected.iter().map(|(name, _)| name.clone()).collect::<Vec<_>>());
        for (j, (name, expected)) in expected.iter().enumerate() {
            let expected: Vec<i32> = expected.iter().map(|v| v.parse().unwrap()).collect();
            assert_eq!(counts.column(j), expected, "{name}");
        }
        if model.is_classification() {
            assert!(model.get_sigsqs().is_err());
        } else {
            assert_eq!(model.get_sigsqs().unwrap(), numbers(&read(self.name, "sigsqs.csv")[0].1));
        }
    }
    /// Fitting gives the models of the files, with 1 and 4 threads
    fn test_fitted(&self) {
        let bytes = fs::read(folder(self.name).join("model.bart")).unwrap();
        for num_threads in [1, 4] {
            let model = self.fit(num_threads);
            assert_eq!(model.num_threads(), num_threads);
            self.check(&model);
            assert!(model.to_bytes().unwrap() == bytes, "the bytes of the saved model differ");
        }
        let version_1 = fs::read(folder(self.name).join("model_v1.bart")).unwrap();
        assert!(self.fit(1).to_bytes_version(1).unwrap() == version_1, "the bytes of version 1 differ");
    }
    /// The files load and predict the numbers of the files
    fn test_loaded(&self) {
        let bytes = fs::read(folder(self.name).join("model.bart")).unwrap();
        // a file of 2.2 loads and predicts the same, and saves as version 2; of a classification without names, with which it is model.bart, version 3
        let mut old = Model::try_from(bartmachine::bart_machine_load(folder(self.name).join("model_v1.bart")).unwrap()).unwrap();
        self.check(&old);
        let mut version_2 = bytes.clone();
        if old.is_classification() {
            version_2 = fs::read(folder(self.name).join("model_v2.bart")).unwrap();
            let unnamed = Model::from_bytes(&version_2).unwrap();
            self.check(&unnamed);
            assert!(unnamed.classes().is_none() && unnamed.to_bytes().unwrap() == version_2 && old.to_bytes().unwrap() == version_2);
            old = old.with_classes(["0", "1"]).unwrap();
        }
        assert!(old.to_bytes().unwrap() == bytes && old.to_bytes_version(2).unwrap() == version_2);
        assert!(old.to_bytes_version(7).is_err());
        let loaded = Model::try_from(bartmachine::bart_machine_load(folder(self.name).join("model.bart")).unwrap()).unwrap();
        self.check(&loaded);
        assert!(loaded.to_bytes().unwrap() == bytes);
        assert!(loaded.to_bytes_version(1).unwrap() == fs::read(folder(self.name).join("model_v1.bart")).unwrap());
        let columns = loaded.training_columns();
        assert_eq!(columns.iter().map(|c| c.name.as_str()).collect::<Vec<_>>(), ["x1", "x2", "group"]);
        assert!(columns[0].levels.is_empty() && columns[2].levels == ["blue", "green", "red"]);
    }
}

#[test]
fn regression_fitted() {
    Reference::new("regression").test_fitted();
}

#[test]
fn regression_loaded() {
    Reference::new("regression").test_loaded();
}

#[test]
fn classification_fitted() {
    let reference = Reference::new("classification");
    reference.test_fitted();
    assert_eq!(reference.fit(1).classes(), Some(["0", "1"]));
}

#[test]
fn classification_loaded() {
    Reference::new("classification").test_loaded();
}

#[test]
fn regression_array() {
    Reference::new("regression").test_array();
}

#[test]
fn classification_array() {
    Reference::new("classification").test_array();
}

#[test]
fn regression_summary() {
    Reference::new("regression").test_summary();
}

#[test]
fn classification_summary() {
    Reference::new("classification").test_summary();
}
