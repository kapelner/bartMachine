//! The held-out errors of R's `summary(new_data = , new_y = )` (bartMachine 2.3.0)

use crate::checks::SummaryValues;
use crate::engine::{check, int, RawTable};
use crate::error::{invalid, Result};
use crate::model::text_of;
use crate::tuning::warn_of_unreliable_means;
use crate::wrappers::RawResults;
use crate::{ExtendedModel, Model, MulticlassModel, Response, Table};
use bartmachine_sys as ffi;

/// The summary of a model with its errors at test data, as R's `summary(new_data = , new_y = )` gives it. The test data are rows that the model was not fitted
/// to, which is not checked.
#[derive(Debug, Clone, PartialEq)]
pub struct HeldOutSummary {
    /// The text that R prints
    pub text: String,
    /// The list that R returns: [`SummaryValues`] and `held_out_n` (the rows) and, of a regression, `held_out_rmse` and `held_out_coverage` (the share of the
    /// responses within their 95% prediction interval), both on the scale of the response also for a model of its logarithm; else
    /// `held_out_misclassification_error` and `held_out_brier_score`
    pub values: SummaryValues,
}

/// The labels of a response of classes, whichever way it was made
pub(crate) fn labels_of(y: &Response<'_>) -> Option<Vec<String>> {
    match (&y.labels, &y.classes) {
        (Some(labels), _) => Some(labels.clone()),
        (None, Some([first, second])) => Some(y.y.iter().map(|&v| if v == 1.0 { second.clone() } else { first.clone() }).collect()),
        (None, None) => None,
    }
}

/// The place of every label among the classes
fn codes<S: AsRef<str>, C: AsRef<str>>(labels: &[S], classes: &[C]) -> Result<Vec<usize>> {
    let place = |label: &S| match classes.iter().position(|c| c.as_ref() == label.as_ref()) {
        Some(k) => Ok(k),
        None => invalid(format!("new_y has the class {:?}, which the model was not trained on", label.as_ref())),
    };
    labels.iter().map(place).collect()
}

fn numbers(y: &Response<'_>, classes: Option<&[String]>) -> Result<Vec<f64>> {
    match (labels_of(y), classes) {
        (None, None) => Ok(y.y.to_vec()),
        (Some(labels), Some(classes)) => Ok(codes(&labels, classes)?.into_iter().map(|k| k as f64).collect()),
        (Some(_), None) => invalid("the model is a regression, and new_y has classes"),
        (None, Some(_)) => invalid("the model has classes, and new_y has none"),
    }
}

/// `call(table, out)` makes the errors
fn with_errors(
    text: &str,
    mut values: SummaryValues,
    new_data: &Table<'_>,
    rows: usize,
    call: impl FnOnce(*const ffi::bart_table, *mut *mut ffi::bart_results) -> ffi::bart_status,
) -> Result<HeldOutSummary> {
    if rows != new_data.num_rows() {
        return invalid(format!("new_y has {rows} rows and the data have {}", new_data.num_rows()));
    }
    let table = RawTable::new(new_data)?;
    let mut errors = RawResults::none();
    check(call(table.as_ptr(), errors.place()))?;
    let given = crate::engine::c_text(text)?;
    let text = text_of(|buffer, size| unsafe { ffi::bart_summary_with_held_out(given.as_ptr(), errors.as_ptr(), buffer, size) })?;
    values.values.arrays.extend(errors.copy().arrays);
    Ok(HeldOutSummary { text, values })
}

impl Model {
    /// [`summary`](Model::summary) and [`summary_values`](Model::summary_values) with the errors at test data, as R's `summary(new_data = , new_y = )`: the RMSE
    /// and the coverage of the 95% prediction intervals or, for a classification, the share misclassified and the Brier score. `new_y` and `prob_rule_class`
    /// are those of [`bart_predict_for_test_data`](Model::bart_predict_for_test_data).
    ///
    /// ```
    /// use bartmachine::{Options, Table};
    /// let x: Vec<f64> = (0..60).map(|i| f64::from(i * 7 % 60) / 60.0).collect();
    /// let (train, test) = (Table::new().numbers("x", &x[..40])?, Table::new().numbers("x", &x[40..])?);
    /// let model = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1).bart_machine(&train, &x[..40])?;
    /// let summary = model.summary_held_out(&test, &x[40..], 0.5)?;
    /// assert!(summary.text.contains("held-out statistics (n = 20)"));
    /// assert!(summary.values.values["held_out_rmse"].values[0] < 0.2);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn summary_held_out<'y>(&self, new_data: &Table<'_>, new_y: impl Into<Response<'y>>, prob_rule_class: f64) -> Result<HeldOutSummary> {
        let classes = match self.is_classification() {
            true => Some(self.named_classes()?.map(String::from)),
            false => None,
        };
        let y = numbers(&new_y.into(), classes.as_ref().map(|c| &c[..]))?;
        let (text, threads) = (self.summary_with(self.classes(), prob_rule_class)?, int("num_threads", self.num_threads())?);
        with_errors(&text, self.summary_values(prob_rule_class)?, new_data, y.len(), |table, out| unsafe {
            ffi::bart_held_out_errors(self.raw(), table, y.as_ptr(), prob_rule_class, threads, out)
        })
    }
}

impl ExtendedModel {
    /// [`summary`](ExtendedModel::summary) and [`summary_values`](ExtendedModel::summary_values) with the errors at test data, as
    /// [`Model::summary_held_out`]. For a model of the logarithm they are on the scale of the response. Of an ordinal model they are the share misclassified and the
    /// multiclass Brier score; `new_y` is then made by [`Response::test_classes`]. An error for a censored response.
    /// Of a model of the logarithm the values also have `unreliable_means`, as the results of [`predict`](ExtendedModel::predict): with
    /// [`verbose`](ExtendedModel::set_verbose) R's warning about these rows is written to the standard error.
    pub fn summary_held_out<'y>(&self, new_data: &Table<'_>, new_y: impl Into<Response<'y>>) -> Result<HeldOutSummary> {
        let classes = self.classes();
        let y = numbers(&new_y.into(), if classes.is_empty() { None } else { Some(&classes) })?;
        let threads = int("num_threads", self.num_threads())?;
        let summary = with_errors(&self.summary()?, self.summary_values()?, new_data, y.len(), |table, out| unsafe {
            ffi::bart_extended_held_out_errors(self.raw(), table, y.as_ptr(), threads, out)
        })?;
        warn_of_unreliable_means(self.verbose(), &summary.values.values, y.len())?;
        Ok(summary)
    }
}

impl MulticlassModel {
    /// [`summary`](MulticlassModel::summary) and [`summary_values`](MulticlassModel::summary_values) with the errors at test data, as R's
    /// `summary(new_data = , new_y = )`: the share misclassified and the multiclass Brier score
    pub fn summary_held_out<S: AsRef<str>>(&self, new_data: &Table<'_>, new_y: &[S]) -> Result<HeldOutSummary> {
        let y: Vec<i32> = codes(new_y, &self.class_labels())?.into_iter().map(|k| k as i32).collect();
        let threads = int("num_threads", self.num_threads())?;
        with_errors(&self.summary()?, self.summary_values()?, new_data, y.len(), |table, out| unsafe {
            ffi::bart_multiclass_held_out_errors(self.raw(), table, y.as_ptr(), threads, out)
        })
    }
}
