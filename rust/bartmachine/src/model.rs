use crate::engine::{all_threads, c_text, check, int, text, warn, RawTable};
use crate::error::{invalid, Error, Result};
use crate::plot::Figure;
use crate::{classification_errors, regression_errors, ClassificationErrors, Matrix, RegressionErrors, Response, SummarizePosteriorVia, Table};
use bartmachine_sys as ffi;
use std::path::Path;
use std::ptr::NonNull;

/// The ends of an interval
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Interval {
    pub lower: f64,
    pub upper: f64,
}

/// How well the chains have converged, judged by the draws of sigma^2 or, for classification, of the number of leaves
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Convergence {
    /// Split R-hat, which is near 1 when the chains agree. That of sigma^2 is often large, and no reason by itself for a longer burn-in, which can predict better or worse;
    /// [`Model::summary`] has that of f(x).
    pub rhat: f64,
    /// The number of independent draws that would tell as much about the center of the distribution
    pub ess_bulk: f64,
    /// The same for its tails
    pub ess_tail: f64,
}

/// A column of the data that a model was built with
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TrainingColumn {
    pub name: String,
    /// The levels of a factor; empty for a column of numbers
    pub levels: Vec<String>,
}

/// What is counted of the use of a feature: R's argument `type`
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CountType {
    /// Every split (R's `type = "splits"`, the default there)
    #[default]
    Splits,
    /// The trees that split on the feature, once however often they do (R's `type = "trees"`)
    Trees,
}

impl CountType {
    pub(crate) fn flag(self) -> i32 {
        (self == CountType::Trees).into()
    }
}

/// What [`Model::pd_plot`] gives
#[derive(Debug)]
pub struct PartialDependence {
    /// Those that the feature was set to
    pub values: Vec<f64>,
    /// The average prediction over the rows: a row per value and a column per posterior draw. For classification it is on the probit scale.
    pub averages: Matrix<f64>,
    /// R's plot of them with credible intervals, if it was asked for
    pub figure: Option<Figure>,
}

/// The predictions for data whose response is known, and their errors: what [`Model::bart_predict_for_test_data`] gives. What does not apply to the kind of
/// model is `None`.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct TestPredictions {
    /// Regression: the predictions
    pub y_hat: Option<Vec<f64>>,
    /// Regression: the response minus the predictions
    pub e: Option<Vec<f64>>,
    /// Classification: the predicted classes
    pub y_hat_labels: Option<Vec<String>>,
    /// Classification: the probabilities of the class that the model predicts, the second of [`Model::classes`]
    pub p_hat: Option<Vec<f64>>,
    pub regression_errors: Option<RegressionErrors>,
    /// Its counts have the class whose probability is predicted first
    pub classification_errors: Option<ClassificationErrors>,
}

/// A fitted model: posterior draws of sums of trees
///
/// Several threads can use a model at once. Its memory is freed when it is dropped, and the compiler makes sure that nothing uses it afterwards:
///
/// ```compile_fail,E0382
/// # use bartmachine::{Options, Table};
/// # let x = [1.0, 2.0, 3.0];
/// # let table = Table::new().numbers("x", &x).unwrap();
/// let model = Options::new().bart_machine(&table, &x).unwrap();
/// drop(model);
/// model.num_trees(); // error: borrow of moved value
/// ```
pub struct Model {
    pointer: NonNull<ffi::bart_model>,
    classes: Option<[String; 2]>,
    num_threads: usize,
    verbose: bool,
}

// SAFETY: bart.h: "A model may be used by several threads at once as long as none frees it or sets its labels", and only Drop, which owns the model,
// frees it, and only give_classes, which has it alone (&mut self), sets its labels.
unsafe impl Send for Model {}
unsafe impl Sync for Model {}

impl Drop for Model {
    fn drop(&mut self) {
        unsafe { ffi::bart_free(self.pointer.as_ptr()) }
    }
}

impl Model {
    pub(crate) fn from_raw(pointer: *mut ffi::bart_model, classes: Option<[String; 2]>, num_threads: usize) -> Result<Self> {
        match NonNull::new(pointer) {
            Some(pointer) => {
                let mut model = Model { pointer, classes: None, num_threads, verbose: false };
                match classes {
                    Some([other, target]) => model.give_classes([&other, &target])?,
                    None => model.read_classes(),
                }
                Ok(model)
            }
            None => Err(Error::Failed("the engine gave no model".into())),
        }
    }
    /// Takes the names of the classes from the engine, which has those of a file and lists the one coded 1 first
    fn read_classes(&mut self) {
        let label = |i| text(unsafe { ffi::bart_label(self.raw(), i) });
        self.classes = (unsafe { ffi::bart_num_labels(self.raw()) } == 2).then(|| [label(1), label(0)]);
    }
    /// Gives the engine the names of the classes, which it writes into the file: an error if the model has others, or these in the other order
    fn give_classes(&mut self, [other, target]: [&str; 2]) -> Result<()> {
        let (target, other) = (c_text(target)?, c_text(other)?);
        let names = [target.as_ptr(), other.as_ptr()];
        check(unsafe { ffi::bart_set_labels(self.pointer.as_ptr(), names.as_ptr()) })?;
        self.read_classes();
        Ok(())
    }
    pub(crate) fn raw(&self) -> *const ffi::bart_model {
        self.pointer.as_ptr()
    }

    // ---- saving

    /// Writes the model to a file that bartMachine's packages for all languages read. It has the names of the two classes of a
    /// classification model; the training data are not in it.
    /// [`bart_machine_load`](crate::bart_machine_load) reads it.
    pub fn bart_machine_save(&self, path: impl AsRef<Path>) -> Result<()> {
        Ok(std::fs::write(path, self.to_bytes()?)?)
    }
    /// Writes version `version` of the model file: 1 (the layout of bartMachine 2.2, for programs that read only that) or 2 (the compact trees), which hold no names of
    /// classes (give them to [`with_classes`](Model::with_classes) after loading), 3 (a classification with them), or 0, what
    /// [`bart_machine_save`](Model::bart_machine_save) writes: the version that holds all of the model. [`bart_machine_load`](crate::bart_machine_load) reads all of them.
    pub fn save_version(&self, path: impl AsRef<Path>, version: u32) -> Result<()> {
        Ok(std::fs::write(path, self.to_bytes_version(version)?)?)
    }
    /// What [`bart_machine_save`](Model::bart_machine_save) writes to a file: version 2 of the model file, or 3 for a classification
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        bytes_of(|buffer, size| unsafe { ffi::bart_serialize(self.raw(), buffer, size) })
    }
    /// What [`save_version`](Model::save_version) writes to a file
    pub fn to_bytes_version(&self, version: u32) -> Result<Vec<u8>> {
        let version = i32::try_from(version).map_err(|_| Error::Invalid(format!("there is no version {version} of the model file")))?;
        bytes_of(|buffer, size| unsafe { ffi::bart_serialize_version(self.raw(), version, buffer, size) })
    }
    /// A model from the bytes of a file
    pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
        let mut model = std::ptr::null_mut();
        check(unsafe { ffi::bart_deserialize(bytes.as_ptr(), bytes.len(), &mut model) })?;
        Model::from_raw(model, None, all_threads())
    }

    // ---- what it is

    /// Whether it predicts the probability of a class
    pub fn is_classification(&self) -> bool {
        unsafe { ffi::bart_is_classification(self.raw()) != 0 }
    }
    /// The two classes. The second is the one whose probability is predicted. `None` for regression and for a model from a file without them.
    pub fn classes(&self) -> Option<[&str; 2]> {
        self.classes.as_ref().map(|[other, target]| [other.as_str(), target.as_str()])
    }
    /// Names the two classes of a classification model from a file without them (of bartMachine 2.2, or of version 1 or 2). The second is the one whose probability is
    /// predicted. The names of a model that has some must be the same in the same order, else it is an error.
    pub fn with_classes(mut self, classes: [&str; 2]) -> Result<Self> {
        if !self.is_classification() {
            return invalid("a regression model has no classes");
        }
        self.give_classes(classes)?;
        Ok(self)
    }
    /// R's `summary()` (and `print()`) of the model: the text of R's `summary.bartMachine`, line for line. A model of a classification names its
    /// classes in the confusion matrix (those of [`Model::classes`], else "1" and "0") and uses the cut-off 0.5; see [`Model::summary_with`]. A
    /// loaded model, as in R, has no in-sample statistics.
    ///
    /// ```
    /// use bartmachine::{Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let model = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1).bart_machine(&Table::new().numbers("x", &x)?, &x)?;
    /// let summary = model.summary()?;
    /// assert!(summary.starts_with("bartMachine v") && summary.contains("training data size: n = 50 and p = 1"));
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn summary(&self) -> Result<String> {
        self.summary_with(self.classes(), 0.5)
    }
    /// [`Model::summary`] with the names of the two classes, in the order of [`Model::classes`] (the second is the one whose probability is
    /// predicted, R's level coded 1), and the cut-off `prob_rule_class` of the confusion matrix.
    pub fn summary_with(&self, classes: Option<[&str; 2]>, prob_rule_class: f64) -> Result<String> {
        let names = match classes {
            Some([other, target]) => Some((c_text(target)?, c_text(other)?)),
            None => None,
        };
        let (label_1, label_0) = names.as_ref().map_or((std::ptr::null(), std::ptr::null()), |(a, b)| (a.as_ptr(), b.as_ptr()));
        text_of(|buffer, size| unsafe { ffi::bart_summary(self.raw(), label_1, label_0, prob_rule_class, buffer, size) })
    }
    /// The number of rows of the training data, or 0 for a loaded model, whose file does not keep it.
    pub fn num_rows(&self) -> usize {
        usize::try_from(unsafe { ffi::bart_num_rows(self.raw()) }).unwrap_or(0)
    }
    /// The threads that predictions use: first those of the options, or all for a loaded model. The results do not depend on it.
    pub fn num_threads(&self) -> usize {
        self.num_threads
    }
    pub fn set_num_threads(&mut self, num_threads: usize) {
        self.num_threads = num_threads;
    }
    /// Whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are ignored
    /// ([`new_data_warning`](Model::new_data_warning)): first as in the options, off for a loaded model
    pub fn verbose(&self) -> bool {
        self.verbose
    }
    pub fn set_verbose(&mut self, verbose: bool) {
        self.verbose = verbose;
    }
    /// R's warning about features of new data that the training data did not have (columns, or levels of a factor), which predictions ignore; `None`:
    /// there are none
    pub fn new_data_warning(&self, data: &Table<'_>) -> Result<Option<String>> {
        let table = RawTable::new(data)?;
        some_text(|buffer, size| unsafe { ffi::bart_new_data_warning(self.raw(), table.as_ptr(), buffer, size) })
    }
    fn warn_of(&self, data: &Table<'_>) -> Result<()> {
        if self.verbose {
            warn(self.new_data_warning(data)?);
        }
        Ok(())
    }
    pub fn num_trees(&self) -> usize {
        unsafe { ffi::bart_num_trees(self.raw()) as usize }
    }
    /// The number of posterior draws
    pub fn num_samples(&self) -> usize {
        unsafe { ffi::bart_num_samples(self.raw()) as usize }
    }
    /// The columns of the training data, which new data must have
    pub fn training_columns(&self) -> Vec<TrainingColumn> {
        let m = self.raw();
        unsafe {
            (0..ffi::bart_num_columns(m))
                .map(|j| TrainingColumn {
                    name: text(ffi::bart_column_name(m, j)),
                    levels: (0..ffi::bart_column_num_levels(m, j)).map(|l| text(ffi::bart_column_level(m, j, l))).collect(),
                })
                .collect()
        }
    }
    pub fn num_features(&self) -> usize {
        unsafe { ffi::bart_num_features(self.raw()) as usize }
    }
    /// The features, which the trees split on: the columns of numbers, an indicator per level of each factor (`color_red`) and, with
    /// `missing_indicators`, those of missing values (`M_x`)
    pub fn feature_names(&self) -> Vec<String> {
        (0..self.num_features()).map(|j| text(unsafe { ffi::bart_feature_name(self.raw(), j as i32) })).collect()
    }

    // ---- predictions. The rows of data need the columns of the training data, in any order; others are ignored.

    fn at_rows(&self, data: &Table<'_>, per_row: usize, call: impl FnOnce(*const ffi::bart_table, i32, *mut f64) -> ffi::bart_status) -> Result<Vec<f64>> {
        self.warn_of(data)?;
        let table = RawTable::new(data)?;
        let Some(size) = data.num_rows().checked_mul(per_row) else {
            return invalid("the result would be too large");
        };
        let mut out = vec![0.0; size];
        check(call(table.as_ptr(), int("num_threads", self.num_threads)?, out.as_mut_ptr()))?;
        Ok(out)
    }

    /// The posterior mean at every row: of the response, or of the probability of the second class. `data` needs the columns of the
    /// training data, in any order; others are ignored.
    pub fn predict(&self, data: &Table<'_>) -> Result<Vec<f64>> {
        self.at_rows(data, 1, |t, threads, out| unsafe { ffi::bart_predict(self.raw(), t, threads, out) })
    }

    /// The mean, the median or the mode of the posterior draws at every row of a regression (R's `summarize_posterior_via`); a classification takes only the mean
    pub fn predict_via(&self, data: &Table<'_>, summarize_posterior_via: SummarizePosteriorVia) -> Result<Vec<f64>> {
        self.at_rows(data, 1, |t, threads, out| unsafe { ffi::bart_predict_via(self.raw(), t, summarize_posterior_via.code(), threads, out) })
    }

    pub(crate) fn named_classes(&self) -> Result<[&str; 2]> {
        if !self.is_classification() {
            return invalid("a regression model has no classes");
        }
        match self.classes() {
            Some(classes) => Ok(classes),
            None => invalid("the file of the model has no names of its classes: give them with with_classes()"),
        }
    }

    /// The class at every row: the second one where its probability is more than `prob_rule_class`
    pub fn predict_class(&self, data: &Table<'_>, prob_rule_class: f64) -> Result<Vec<&str>> {
        let [other, target] = self.named_classes()?;
        Ok(self.predict(data)?.into_iter().map(|p| if p > prob_rule_class { target } else { other }).collect())
    }

    /// R's `bart_predict_for_test_data()`: predicts at the rows of `new_data`, compares with their response `new_y` and gives both. `new_y` is numbers for a
    /// regression, and [`Response::test_classes`] for a classification, whose classes are those of the model. `prob_rule_class`, for a classification: the
    /// probability above which the second class is predicted (0.5 in R).
    ///
    /// ```
    /// use bartmachine::{Options, Response, Table};
    /// let x: Vec<f64> = (0..60).map(|i| f64::from(i * 7 % 60) / 60.0).collect();
    /// let (train, test) = (Table::new().numbers("x", &x[..40])?, Table::new().numbers("x", &x[40..])?);
    /// let options = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let predicted = options.bart_machine(&train, &x[..40])?.bart_predict_for_test_data(&test, &x[40..], 0.5)?;
    /// assert!(predicted.regression_errors.unwrap().rmse < 0.2);
    ///
    /// let labels: Vec<&str> = x.iter().map(|&v| if v > 0.5 { "yes" } else { "no" }).collect();
    /// let model = options.bart_machine(&train, Response::classes(&labels[..40])?)?;
    /// let predicted = model.bart_predict_for_test_data(&test, Response::test_classes(&labels[40..]), 0.5)?;
    /// assert_eq!(predicted.y_hat_labels.unwrap().len(), 20);
    /// assert!(predicted.classification_errors.unwrap().misclassified < 0.3);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_predict_for_test_data<'y>(
        &self,
        new_data: &Table<'_>,
        new_y: impl Into<Response<'y>>,
        prob_rule_class: f64,
    ) -> Result<TestPredictions> {
        self.bart_predict_for_test_data_via(new_data, new_y, prob_rule_class, SummarizePosteriorVia::Mean)
    }

    /// [`bart_predict_for_test_data`](Model::bart_predict_for_test_data) with the predictions of [`predict_via`](Model::predict_via). The errors are those of these predictions.
    pub fn bart_predict_for_test_data_via<'y>(
        &self,
        new_data: &Table<'_>,
        new_y: impl Into<Response<'y>>,
        prob_rule_class: f64,
        summarize_posterior_via: SummarizePosteriorVia,
    ) -> Result<TestPredictions> {
        let new_y = new_y.into();
        if new_y.y.len() != new_data.num_rows() {
            return invalid(format!("new_y has {} rows and the data have {}", new_y.y.len(), new_data.num_rows()));
        }
        let none = TestPredictions { y_hat: None, e: None, y_hat_labels: None, p_hat: None, regression_errors: None, classification_errors: None };
        if !self.is_classification() {
            if new_y.classes.is_some() || new_y.labels.is_some() {
                return invalid("the model is a regression, and new_y has classes");
            }
            let y_hat = self.predict_via(new_data, summarize_posterior_via)?;
            let errors = regression_errors(&new_y.y, &y_hat)?;
            let e = new_y.y.iter().zip(&y_hat).map(|(y, f)| y - f).collect();
            return Ok(TestPredictions { y_hat: Some(y_hat), e: Some(e), regression_errors: Some(errors), ..none });
        }
        // the class of every row, whichever way the response was made
        let new_labels: Vec<&str> = match (&new_y.labels, &new_y.classes) {
            (Some(labels), _) => labels.iter().map(String::as_str).collect(),
            (None, Some([first, second])) => new_y.y.iter().map(|&y| if y == 1.0 { second.as_str() } else { first.as_str() }).collect(),
            (None, None) => return invalid("the model is a classification, and new_y has no classes"),
        };
        let [other, target] = self.named_classes()?;
        if let Some(unknown) = new_labels.iter().find(|&&label| label != other && label != target) {
            return invalid(format!("new_y has the class {unknown:?}, which the model was not trained on"));
        }
        let y: Vec<f64> = new_labels.iter().map(|&label| f64::from(label == target)).collect();
        let p_hat = self.predict(new_data)?;
        let errors = classification_errors(&y, &p_hat, prob_rule_class)?;
        let labels = p_hat.iter().map(|&p| if p > prob_rule_class { target } else { other }.to_string()).collect();
        Ok(TestPredictions { y_hat_labels: Some(labels), p_hat: Some(p_hat), classification_errors: Some(errors), ..none })
    }

    /// All posterior draws of the mean response or the probability: a row per row of the data and a column per draw
    pub fn bart_machine_get_posterior(&self, data: &Table<'_>) -> Result<Matrix<f64>> {
        let draws = self.num_samples();
        let out = self.at_rows(data, draws, |t, threads, out| unsafe { ffi::bart_posterior(self.raw(), t, threads, out) })?;
        Ok(Matrix::from_columns(data.num_rows(), draws, out))
    }

    /// Intervals that hold the mean response, or the probability, with the posterior probability `conf_level`
    pub fn calc_credible_intervals(&self, data: &Table<'_>, conf_level: f64) -> Result<Vec<Interval>> {
        self.at_rows(data, 2, |t, threads, out| unsafe { ffi::bart_credible_intervals(self.raw(), t, conf_level, threads, out) }).map(intervals)
    }

    /// Intervals that hold a new response with probability `conf_level` (regression). `num_draws_per_row`: `None` (R's default) for the exact quantiles of the
    /// posterior predictive distribution, else from so many simulated responses per row.
    pub fn calc_prediction_intervals(&self, data: &Table<'_>, conf_level: f64, num_draws_per_row: Option<usize>) -> Result<Vec<Interval>> {
        if num_draws_per_row == Some(0) {
            return invalid("num_draws_per_row must be positive");
        }
        let draws = int("num_draws_per_row", num_draws_per_row.unwrap_or(0))?;
        self.at_rows(data, 2, |t, threads, out| unsafe { ffi::bart_prediction_intervals(self.raw(), t, conf_level, draws, threads, out) }).map(intervals)
    }

    /// R's `pd_plot()`: the average over the rows of `data` of the prediction when the feature `j` (one of [`feature_names`](Model::feature_names)) has each of
    /// `values`. `plot` also draws them, with credible intervals of the probability `conf_level`, as R does.
    pub fn pd_plot(&self, data: &Table<'_>, j: &str, values: &[f64], conf_level: f64, plot: bool) -> Result<PartialDependence> {
        let averages = self.partial_dependence(data, j, values)?;
        let figure = match plot {
            true => Some(crate::plot::partial_dependence(values, &averages, conf_level, j, self.is_classification())?),
            false => None,
        };
        Ok(PartialDependence { values: values.to_vec(), averages, figure })
    }

    fn partial_dependence(&self, data: &Table<'_>, feature: &str, values: &[f64]) -> Result<Matrix<f64>> {
        let Some(j) = self.feature_names().iter().position(|name| name == feature) else {
            return invalid(format!("the model has no feature \"{feature}\""));
        };
        let table = RawTable::new(data)?;
        let (num_values, draws) = (int("the number of values", values.len())?, self.num_samples());
        let mut out = vec![0.0; values.len() * draws];
        let threads = int("num_threads", self.num_threads)?;
        check(unsafe {
            ffi::bart_partial_dependence(self.raw(), table.as_ptr(), j as i32, values.as_ptr(), num_values, threads, out.as_mut_ptr())
        })?;
        Ok(Matrix::from_columns(values.len(), draws, out))
    }

    // ---- what is in it

    /// The posterior draws of sigma^2, the variance of the errors (regression)
    pub fn get_sigsqs(&self) -> Result<Vec<f64>> {
        let mut out = vec![0.0; self.num_samples()];
        check(unsafe { ffi::bart_sigsqs(self.raw(), out.as_mut_ptr()) })?;
        Ok(out)
    }
    /// The depth of the deepest leaf and the number of nodes of every tree: two matrices with a row per draw and a column per tree
    pub fn tree_shapes(&self) -> Result<(Matrix<i32>, Matrix<i32>)> {
        let (rows, columns) = (self.num_samples(), self.num_trees());
        let (mut depths, mut nodes) = (vec![0; rows * columns], vec![0; rows * columns]);
        check(unsafe { ffi::bart_tree_shapes(self.raw(), depths.as_mut_ptr(), nodes.as_mut_ptr()) })?;
        Ok((Matrix::from_columns(rows, columns, depths), Matrix::from_columns(rows, columns, nodes)))
    }
    /// The iterations of each chain, the burn-in included: the length of the record of the sampler. A model has the record only in the program
    /// that built it: for a loaded model this is 0, and the functions that need the record fail.
    pub fn num_iterations(&self) -> usize {
        unsafe { ffi::bart_num_iterations(self.raw()) as usize }
    }
    pub fn num_chains(&self) -> usize {
        unsafe { ffi::bart_num_chains(self.raw()) as usize }
    }
    pub fn num_burn_in(&self) -> usize {
        unsafe { ffi::bart_num_burn_in(self.raw()) as usize }
    }
    fn record(&self, fill: unsafe extern "C" fn(*const ffi::bart_model, *mut f64) -> ffi::bart_status) -> Result<Matrix<f64>> {
        let (rows, columns) = (self.num_iterations() + 1, self.num_chains());
        let mut out = vec![0.0; rows * columns];
        check(unsafe { fill(self.raw(), out.as_mut_ptr()) })?;
        Ok(Matrix::from_columns(rows, columns, out))
    }
    /// sigma^2 after every iteration, the burn-in included (regression): a column per chain; row 0 is the start
    pub fn sigsq_record(&self) -> Result<Matrix<f64>> {
        self.record(ffi::bart_sigsq_record)
    }
    /// The share of the trees whose proposal was accepted in every iteration: a column per chain; row 0 is 0
    pub fn acceptance_record(&self) -> Result<Matrix<f64>> {
        self.record(ffi::bart_acceptance_record)
    }
    /// How often the trees split on each feature, or with [`CountType::Trees`] how many trees do (R's `get_var_counts_over_chain()`): a row per draw and a column
    /// per feature
    pub fn get_var_counts_over_chain(&self, count_type: CountType) -> Result<Matrix<i32>> {
        let (rows, columns) = (self.num_samples(), self.num_features());
        let mut out = vec![0; rows * columns];
        check(unsafe { ffi::bart_inclusion_counts(self.raw(), count_type.flag(), out.as_mut_ptr()) })?;
        Ok(Matrix::from_columns(rows, columns, out))
    }
    /// The share of every feature among the splits of all draws, or with [`CountType::Trees`] among the uses by their trees (R's
    /// `get_var_props_over_chain()`). The shares are NaN if no tree has a split.
    pub fn get_var_props_over_chain(&self, count_type: CountType) -> Result<Vec<(String, f64)>> {
        self.per_feature(|out| unsafe { ffi::bart_inclusion_shares(self.raw(), count_type.flag(), out) })
    }
    fn per_feature(&self, fill: impl FnOnce(*mut f64) -> ffi::bart_status) -> Result<Vec<(String, f64)>> {
        let mut out = vec![0.0; self.num_features()];
        check(fill(out.as_mut_ptr()))?;
        Ok(self.feature_names().into_iter().zip(out).collect())
    }
    /// The posterior means of the split probabilities of the sparse prior, by feature (R's `fit$split_probs`). An error for a model without the
    /// [`sparse`](crate::Options#structfield.sparse) prior, and for a loaded one, whose file does not keep them.
    pub fn split_probabilities(&self) -> Result<Vec<(String, f64)>> {
        self.per_feature(|out| unsafe { ffi::bart_split_probabilities(self.raw(), out) })
    }
    /// The draws of the concentration of the Dirichlet distribution of the split probabilities after every iteration, the burn-in included (R's
    /// `fit$split_concentrations`): a column per chain; row 0 is the start. Errors as [`split_probabilities`](Model::split_probabilities).
    pub fn split_concentrations(&self) -> Result<Matrix<f64>> {
        self.record(ffi::bart_split_concentrations)
    }
    /// How many trees split on one feature below a split on another. Only elements (i, j) with i <= j are counted; the others are 0.
    pub fn interaction_counts(&self) -> Result<Matrix<i32>> {
        let p = self.num_features();
        let mut out = vec![0; p * p];
        check(unsafe { ffi::bart_interaction_counts(self.raw(), out.as_mut_ptr()) })?;
        Ok(Matrix::from_columns(p, p, out))
    }
    /// Whether the chains have converged
    pub fn convergence(&self) -> Result<Convergence> {
        let mut out = [0.0; 3];
        check(unsafe { ffi::bart_convergence(self.raw(), out.as_mut_ptr()) })?;
        Ok(Convergence { rhat: out[0], ess_bulk: out[1], ess_tail: out[2] })
    }
}

/// Bytes that C writes into a buffer after saying how large it must be
pub(crate) fn bytes_of(mut write: impl FnMut(*mut u8, &mut usize) -> ffi::bart_status) -> Result<Vec<u8>> {
    let mut size = 0;
    check(write(std::ptr::null_mut(), &mut size))?;
    let mut bytes = vec![0; size];
    check(write(bytes.as_mut_ptr(), &mut size))?;
    bytes.truncate(size);
    Ok(bytes)
}

/// A text that C writes into a buffer, with a null at its end, after saying how large it must be
pub(crate) fn text_of(mut write: impl FnMut(*mut std::ffi::c_char, &mut usize) -> ffi::bart_status) -> Result<String> {
    let mut bytes = bytes_of(|buffer, size| write(buffer.cast(), size))?;
    while bytes.last() == Some(&0) {
        bytes.pop();
    }
    String::from_utf8(bytes).map_err(|_| Error::Failed("a text of the engine is not UTF-8".into()))
}

/// A text of [`text_of`] that is empty when there is nothing to say
pub(crate) fn some_text(write: impl FnMut(*mut std::ffi::c_char, &mut usize) -> ffi::bart_status) -> Result<Option<String>> {
    text_of(write).map(|text| Some(text).filter(|t| !t.is_empty()))
}

/// The average of the predictions of several models at the rows of `data`, as R's `predict()` of a `bartMachineArr` (bit for bit): models of the
/// same data with different seeds, which must have the same columns and be all for regression or all for classification. It uses the threads of
/// the first model.
///
/// ```
/// use bartmachine::{predict_bart_machine_arr, Options, Table};
/// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
/// let table = Table::new().numbers("x", &x)?;
/// let options = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1);
/// let (a, b) = (options.clone().seed(1).bart_machine(&table, &x)?, options.seed(2).bart_machine(&table, &x)?);
/// assert_eq!(predict_bart_machine_arr(&[&a, &a], &table)?, a.predict(&table)?);
/// assert_eq!(predict_bart_machine_arr(&[&a, &b], &table)?.len(), 50);
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub fn predict_bart_machine_arr(models: &[&Model], data: &Table<'_>) -> Result<Vec<f64>> {
    let Some(first) = models.first() else {
        return invalid("there are no models to average");
    };
    first.warn_of(data)?;
    let pointers: Vec<*const ffi::bart_model> = models.iter().map(|m| m.raw()).collect();
    let table = RawTable::new(data)?;
    let mut out = vec![0.0; data.num_rows()];
    let (count, threads) = (int("the number of models", models.len())?, int("num_threads", first.num_threads)?);
    check(unsafe { ffi::bart_average_prediction(pointers.as_ptr(), count, table.as_ptr(), threads, out.as_mut_ptr()) })?;
    Ok(out)
}

fn intervals(ends: Vec<f64>) -> Vec<Interval> {
    let (lower, upper) = ends.split_at(ends.len() / 2);
    lower.iter().zip(upper).map(|(&lower, &upper)| Interval { lower, upper }).collect()
}

impl std::fmt::Debug for Model {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Model")
            .field("classification", &self.is_classification())
            .field("num_trees", &self.num_trees())
            .field("num_samples", &self.num_samples())
            .field("num_features", &self.num_features())
            .finish_non_exhaustive()
    }
}
