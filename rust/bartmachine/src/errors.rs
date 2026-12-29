//! The errors of predictions, as R's bartMachine computes them (the engine's): the in-sample statistics of a summary, k_fold_cv,
//! bart_predict_for_test_data

use crate::engine::{check, int};
use crate::error::{invalid, Result};
use bartmachine_sys as ffi;

/// The errors of predictions of a response
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RegressionErrors {
    /// the sum of the absolute errors
    pub l1: f64,
    /// the sum of the squared errors
    pub l2: f64,
    pub rmse: f64,
    /// 1 - L2 / the sum of the squared deviations of the response from its mean
    pub pseudo_rsq: f64,
}

/// The errors of predictions of the response `y` (the same numbers as R's summary, `k_fold_cv` and `bart_predict_for_test_data`, bit for bit)
///
/// ```
/// let e = bartmachine::regression_errors(&[1.0, 2.0, 4.0], &[1.5, 2.0, 3.0])?;
/// assert_eq!((e.l1, e.l2), (1.5, 1.25));
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub fn regression_errors(y: &[f64], prediction: &[f64]) -> Result<RegressionErrors> {
    if y.len() != prediction.len() {
        return invalid(format!("there are {} responses and {} predictions", y.len(), prediction.len()));
    }
    let mut out = [0.0; 4];
    check(unsafe { ffi::bart_regression_errors(y.as_ptr(), prediction.as_ptr(), int("the number of rows", y.len())?, out.as_mut_ptr()) })?;
    Ok(RegressionErrors { l1: out[0], l2: out[1], rmse: out[2], pseudo_rsq: out[3] })
}

/// The errors of the predictions of a quantile ([`Options::quantile`](crate::Options#structfield.quantile)), as R's `bart_predict_for_test_data` and `k_fold_cv`
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct QuantileErrors {
    /// the mean check loss
    pub check_loss: f64,
    /// 1 - its ratio to that of the sample quantile of the response (Koenker and Machado 1999)
    pub pseudo_r1: f64,
    /// the share of the responses at most their predictions, about the quantile for a good model
    pub share_below: f64,
}

pub(crate) fn quantile_errors(y: &[f64], prediction: &[f64], quantile: f64) -> Result<QuantileErrors> {
    let mut out = [0.0; 3];
    check(unsafe { ffi::bart_quantile_errors(y.as_ptr(), prediction.as_ptr(), int("the number of rows", y.len())?, quantile, out.as_mut_ptr()) })?;
    Ok(QuantileErrors { check_loss: out[0], pseudo_r1: out[1], share_below: out[2] })
}

/// The errors of predicted probabilities of two classes
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ClassificationErrors {
    /// `counts[actual][predicted]`, 0 for the first class (the one whose probability is given)
    pub counts: [[i32; 2]; 2],
    /// the share of rows misclassified
    pub misclassified: f64,
    pub brier: f64,
    pub log_loss: f64,
}

/// The errors of `prob`, the probabilities of the first class, for `y`, 1 for a row of the first class and 0 for the second; a row is predicted
/// to be of the first class when its probability is above `prob_rule_class` (as R's confusion matrices, Brier score and log loss, bit for bit)
pub fn classification_errors(y: &[f64], prob: &[f64], prob_rule_class: f64) -> Result<ClassificationErrors> {
    if y.len() != prob.len() {
        return invalid(format!("there are {} responses and {} probabilities", y.len(), prob.len()));
    }
    let (mut counts, mut out) = ([0i32; 4], [0.0; 3]);
    check(unsafe {
        ffi::bart_classification_errors(y.as_ptr(), prob.as_ptr(), int("the number of rows", y.len())?, prob_rule_class, counts.as_mut_ptr(), out.as_mut_ptr())
    })?;
    Ok(ClassificationErrors { counts: [[counts[0], counts[1]], [counts[2], counts[3]]], misclassified: out[0], brier: out[1], log_loss: out[2] })
}
