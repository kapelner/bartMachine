//! R's convergence diagnostics, linearity test, early stop of permutation tests, node functions and model matrix (bartMachine 2.3.0)

use crate::engine::{check, int, with_progress, RawTable};
use crate::error::{invalid, Error, Result};
use crate::model::text_of;
use crate::multiclass::RawMulticlass;
use crate::options::RawOptions;
use crate::run::{checked, names_of_features};
use crate::wrappers::{results, RawResults};
use crate::{ExtendedModel, Matrix, Model, MulticlassModel, Options, PermutationTest, Response, Results, Run, Table};
use bartmachine_sys as ffi;
use std::sync::Arc;

/// The settings of [`Model::bart_machine_convergence_diagnostics`], with R's defaults
#[derive(Debug, Clone, PartialEq)]
pub struct ConvergenceOptions {
    /// The rows of the training data at which f(x) is checked: so many evenly spaced rows (R's `num_rows`, 50; 0: f(x) is not checked)
    pub num_rows: usize,
    /// The rows themselves (from 0, as Rust indexes; R's `rows` count from 1), in place of `num_rows` evenly spaced ones
    pub rows: Option<Vec<usize>>,
    /// R-hat above this flags a quantity (1.01)
    pub rhat_threshold: f64,
    /// The Geweke z-score compares the mean of the first `geweke_frac1` (0.1) of each chain with that of its last `geweke_frac2` (0.5)
    pub geweke_frac1: f64,
    pub geweke_frac2: f64,
    /// |z| above this flags a quantity (1.96)
    pub geweke_z_threshold: f64,
}

impl Default for ConvergenceOptions {
    fn default() -> Self {
        ConvergenceOptions { num_rows: 50, rows: None, rhat_threshold: 1.01, geweke_frac1: 0.1, geweke_frac2: 0.5, geweke_z_threshold: 1.96 }
    }
}

macro_rules! setters {
    ($($name:ident: $type:ty),*) => {$(
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name;
            self
        }
    )*};
}

impl ConvergenceOptions {
    /// R's defaults
    pub fn new() -> Self {
        Self::default()
    }
    setters!(num_rows: usize, rhat_threshold: f64, geweke_frac1: f64, geweke_frac2: f64, geweke_z_threshold: f64);
    /// Check f(x) at these rows of the training data (from 0)
    pub fn rows(mut self, rows: impl Into<Vec<usize>>) -> Self {
        self.rows = Some(rows.into());
        self
    }
}

/// What [`Model::bart_machine_convergence_diagnostics`], [`MulticlassModel::bart_machine_convergence_diagnostics`] and
/// [`ExtendedModel::bart_machine_convergence_diagnostics`] give: R's `bart_machine_convergence_diagnostics()`, whose numbers are in
/// [`results`](ConvergenceDiagnostics::results) and whose `print()` is [`text`](ConvergenceDiagnostics::text) (and `Display`).
pub struct ConvergenceDiagnostics {
    raw: RawResults,
    results: Results,
    /// that of a multiclass model needs it for the text
    multiclass: Option<Arc<RawMulticlass>>,
}

// SAFETY: the engine's results are read only after they are made, and only Drop frees them
unsafe impl Send for ConvergenceDiagnostics {}
unsafe impl Sync for ConvergenceDiagnostics {}

impl ConvergenceDiagnostics {
    /// The numbers by R's names, one entry per quantity checked (sigma^2, k, the number of leaves, then f(x) at each row): `quantity` (0
    /// sigma^2, 1 k, 2 number of leaves, 3 f(x), 5 tau^2 of random intercepts), `row`, `rhat`, `ess_bulk`, `ess_tail`, `flag`, `geweke_z_max`, `geweke_flag`, `geweke_z`
    /// (quantities x chains), and `max_rhat`, `converged`, `num_chains`, `draws_per_chain`, `thin`, `draws_per_chain_f`, `chains_f`, `rows`,
    /// `rhat_threshold`, `geweke_frac`, `geweke_z_threshold`, `dispersed_starts`, `classification`. NaN is R's `NA`. `row`, `rows` (the training
    /// rows checked) and `chains_f` (the chains used for f(x)) count from 0, as Rust indexes; `row` is NaN but for f(x).
    ///
    /// Of a multiclass model the quantities are the number of leaves of every forest (2) and the probability of every class at the rows (4, all rows of
    /// the first class first), and `class` is the class of each: its number in [`MulticlassModel::class_labels`], from 0 (for the leaves, that of
    /// the forest).
    ///
    /// Of an extended model also `log_response`: 1 where f(x) is on the scale of log(y).
    pub fn results(&self) -> &Results {
        &self.results
    }
    /// R's `print()` of the diagnostics, line for line, listing at most `max_rows_shown` flagged rows (R's default 10); like R, it numbers the
    /// rows from 1
    pub fn text(&self, max_rows_shown: usize) -> Result<String> {
        let shown = int("max_rows_shown", max_rows_shown)?;
        text_of(|buffer, size| match &self.multiclass {
            Some(model) => unsafe { ffi::bart_multiclass_convergence_text(model.as_ptr(), self.raw.as_ptr(), shown, buffer, size) },
            None => unsafe { ffi::bart_convergence_text(self.raw.as_ptr(), shown, buffer, size) },
        })
    }
    /// Whether every R-hat is at most the threshold; `None` if no R-hat could be computed
    pub fn converged(&self) -> Option<bool> {
        let c = self.results.get("converged")?.values.first().copied()?;
        if c.is_nan() {
            None
        } else {
            Some(c != 0.0)
        }
    }
}

impl std::fmt::Display for ConvergenceDiagnostics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text(10).map_err(|_| std::fmt::Error)?)
    }
}

impl std::fmt::Debug for ConvergenceDiagnostics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ConvergenceDiagnostics").field("results", &self.results).finish()
    }
}

fn optional_table<'t>(table: Option<&'t Table<'_>>) -> Result<Option<RawTable<'t>>> {
    table.map(RawTable::new).transpose()
}

fn pointer_of(table: &Option<RawTable<'_>>) -> *const ffi::bart_table {
    table.as_ref().map_or(std::ptr::null(), |t| t.as_ptr())
}

/// The check of convergence of a model of any kind: `call` gets the rows (as C counts them) and the threads
fn diagnose(
    options: &ConvergenceOptions,
    num_threads: usize,
    multiclass: Option<Arc<RawMulticlass>>,
    call: impl FnOnce(i32, *const i32, i32, *mut *mut ffi::bart_results) -> ffi::bart_status,
) -> Result<ConvergenceDiagnostics> {
    let rows = match &options.rows {
        // C counts the rows from 1
        Some(rows) => Some(rows.iter().map(|&r| int("a row", r.saturating_add(1))).collect::<Result<Vec<i32>>>()?),
        None => None,
    };
    let (num_rows, rows_pointer) = match &rows {
        Some(rows) => (int("the number of rows", rows.len())?, rows.as_ptr()),
        None => (int("num_rows", options.num_rows)?, std::ptr::null()),
    };
    let mut raw = RawResults::none();
    check(call(num_rows, rows_pointer, int("num_threads", num_threads)?, raw.place()))?;
    // a copy of the numbers; the engine's results stay for the text
    let mut results = raw.copy();
    // C counts the rows and chains from 1, Rust from 0 (NaN, the row of a quantity that is not of a row, stays NaN)
    for name in ["row", "rows", "chains_f"] {
        if let Some(array) = results.get_mut(name) {
            array.values.iter_mut().for_each(|v| *v -= 1.0);
        }
    }
    Ok(ConvergenceDiagnostics { raw, results, multiclass })
}

impl MulticlassModel {
    /// [`Model::bart_machine_convergence_diagnostics`] of a multiclass model: the number of leaves of every forest and the probability of every class at rows of the
    /// training data. An error for a loaded model, which has no record of its chains.
    /// R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to
    /// 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones.
    /// Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or
    /// draws.
    pub fn bart_machine_convergence_diagnostics(&self, training: Option<&Table<'_>>, options: &ConvergenceOptions) -> Result<ConvergenceDiagnostics> {
        let table = optional_table(training)?;
        let o = options;
        diagnose(o, self.num_threads(), Some(self.shared()), |num_rows, rows, threads, out| unsafe {
            ffi::bart_multiclass_convergence_diagnostics(
                self.raw(),
                pointer_of(&table),
                num_rows,
                rows,
                o.rhat_threshold,
                o.geweke_frac1,
                o.geweke_frac2,
                o.geweke_z_threshold,
                threads,
                out,
            )
        })
    }
}

impl ExtendedModel {
    /// [`Model::bart_machine_convergence_diagnostics`] of the whole model: its f(x) has the linear part and the random intercepts, unlike that of the
    /// [`trees`](ExtendedModel::trees), so `training` needs their columns too. It is the latent mean of an ordinal model, and on the scale of log(y) for a
    /// model of log(y).
    /// The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
    /// the printed line says; look at that of f(x).
    pub fn bart_machine_convergence_diagnostics(&self, training: Option<&Table<'_>>, options: &ConvergenceOptions) -> Result<ConvergenceDiagnostics> {
        let table = optional_table(training)?;
        let o = options;
        diagnose(o, self.num_threads(), None, |num_rows, rows, threads, out| unsafe {
            ffi::bart_extended_convergence_diagnostics(
                self.raw(),
                pointer_of(&table),
                num_rows,
                rows,
                o.rhat_threshold,
                o.geweke_frac1,
                o.geweke_frac2,
                o.geweke_z_threshold,
                threads,
                out,
            )
        })
    }
}

impl Model {
    /// R's `bart_machine_convergence_diagnostics()`: the rank-normalised split R-hat, the bulk and tail effective sample sizes and the Geweke
    /// z-score of each chain (Vehtari et al. 2021; Geweke 1992) of sigma^2 (regression), k (if sampled), the number of leaves of the sum of trees and
    /// f(x) at rows of the training data (for classification on the probit scale), numbers equal to R's. A loaded model, as in R, has the kept
    /// draws only.
    ///
    /// `training`: the training data, as the model does not keep them; needed only to check f(x) (`None` with `num_rows` 0).
    pub fn bart_machine_convergence_diagnostics(&self, training: Option<&Table<'_>>, options: &ConvergenceOptions) -> Result<ConvergenceDiagnostics> {
        let table = optional_table(training)?;
        let o = options;
        diagnose(o, self.num_threads(), None, |num_rows, rows, threads, out| unsafe {
            ffi::bart_convergence_diagnostics(
                self.raw(),
                pointer_of(&table),
                num_rows,
                rows,
                o.rhat_threshold,
                o.geweke_frac1,
                o.geweke_frac2,
                o.geweke_z_threshold,
                threads,
                out,
            )
        })
    }

    /// The leaf that each row of `data` reaches in every tree of every posterior sample, by its position in the tree from 0 (0 is the root; the `node` of
    /// [`Model::extract_raw_node_data`]): element (i, g, m) at `i + num_rows * (g + num_samples * m)`. Two rows share a leaf where their numbers are equal, as
    /// R's `node_prediction_training_data_indices()` tells.
    pub fn leaves(&self, data: &Table<'_>) -> Result<Vec<i32>> {
        let table = RawTable::new(data)?;
        let mut out = vec![0; self.cells(data.num_rows())?];
        check(unsafe { ffi::bart_leaves(self.raw(), table.as_ptr(), out.as_mut_ptr()) })?;
        Ok(out)
    }

    /// R's `node_prediction_training_data_indices()`: whether row s of `new_data` (`None`: the training data) and training row i reach the same
    /// leaf of tree m of sample g, element (s, g, m, i) at `s + n_star * (g + num_samples * (m + num_trees * i))`. [`Model::leaves`] tells the same
    /// in far less memory. `training`: the data the model was fitted to, which it does not keep.
    pub fn node_prediction_training_data_indices(&self, training: &Table<'_>, new_data: Option<&Table<'_>>) -> Result<Vec<bool>> {
        let (t, new) = (RawTable::new(training)?, optional_table(new_data)?);
        let n_star = new_data.map_or(training.num_rows(), |d| d.num_rows());
        let size = self.cells(n_star)?.checked_mul(training.num_rows()).ok_or_else(|| Error::Invalid("the result is too large".into()))?;
        let mut out = vec![0u8; size];
        check(unsafe { ffi::bart_same_leaf(self.raw(), t.as_ptr(), pointer_of(&new), out.as_mut_ptr()) })?;
        Ok(out.into_iter().map(|v| v != 0).collect())
    }

    /// R's `get_projection_weights()`: a row per row of `new_data` (`None`: the training data) and a column per training row, the average over the samples of
    /// the sum over the trees of 1 / (num_trees * the training rows in the leaf) for the training rows in the leaf of the row. `training`: the data the model
    /// was fitted to. `y`: `None`, or the response of the training data for R's `regression_kludge = TRUE` (regression only), which multiplies the weights by
    /// the slope of the least-squares line of the predictions at `new_data` on the averages of `y` with these weights.
    pub fn get_projection_weights(&self, training: &Table<'_>, y: Option<&[f64]>, new_data: Option<&Table<'_>>) -> Result<Matrix<f64>> {
        if let Some(y) = y.filter(|y| y.len() != training.num_rows()) {
            return invalid(format!("y has {} rows and the training data have {}", y.len(), training.num_rows()));
        }
        let (t, new) = (RawTable::new(training)?, optional_table(new_data)?);
        let (n, n_star) = (training.num_rows(), new_data.map_or(training.num_rows(), |d| d.num_rows()));
        let mut out = vec![0.0; n.checked_mul(n_star).ok_or_else(|| Error::Invalid("the result is too large".into()))?];
        let threads = int("num_threads", self.num_threads())?;
        check(match y {
            None => unsafe { ffi::bart_projection_weights(self.raw(), t.as_ptr(), pointer_of(&new), threads, out.as_mut_ptr()) },
            Some(y) => unsafe { ffi::bart_scaled_projection_weights(self.raw(), t.as_ptr(), y.as_ptr(), pointer_of(&new), threads, out.as_mut_ptr()) },
        })?;
        Ok(Matrix::from_columns(n_star, n, out))
    }

    /// R's `extract_raw_node_data(model, g + 1)` as a table: a row per node of every tree of posterior sample `g` (from 0, where R counts from 1), the trees
    /// in their order, each root first and the two daughters of a node next to each other. Every index counts from 0, as Rust does. Its columns,
    /// of one number per row (NaN: none): `tree` (from 0), `node` (the position in the tree, 0 for the root), `depth` (0 at the root: a count, not an
    /// index), `is_leaf`, `left` (the position of the left daughter; the right one is next; NaN for a leaf), `split_feature`
    /// (from 0, as [`Model::feature_names`]), `split_value`, `missing_right`, `leaf_value` (on the scale of the trees), `num_records` (the training
    /// rows in the node), `y_avg` (with the option `keep_leaf_y_avg`), `posterior_mean` and `posterior_variance` of a leaf value.
    ///
    /// `training`: the data the model was fitted to, for the numbers of records and the posterior moments; `None` leaves them NaN.
    pub fn extract_raw_node_data(&self, training: Option<&Table<'_>>, g: usize) -> Result<Results> {
        let table = optional_table(training)?;
        let g = int("g", g)?;
        results(|out| unsafe { ffi::bart_node_table(self.raw(), pointer_of(&table), g, out) })
    }

    fn cells(&self, rows: usize) -> Result<usize> {
        rows.checked_mul(self.num_samples())
            .and_then(|c| c.checked_mul(self.num_trees()))
            .ok_or_else(|| Error::Invalid("the result is too large".into()))
    }
}

/// The model matrix that the trees of a model of `data` would split on, as R's `dummify_data()` with `options` `None`: the names of its columns
/// and a column for each, the numeric columns, an indicator per level of each factor and, with `use_missing_data` and `missing_indicators` in
/// `options`, those of missing values. NaN where a value is missing.
pub fn dummify_data(data: &Table<'_>, options: Option<&Options>) -> Result<(Vec<String>, Matrix<f64>)> {
    let defaults = Options::new();
    let o = RawOptions::new(options.unwrap_or(&defaults), data, false)?;
    let table = RawTable::new(data)?;
    let names = names_of_features(&table, &o)?;
    let mut out = vec![0.0; data.num_rows() * names.len()];
    let pointer = if options.is_some() { &o.options as *const ffi::bart_options } else { std::ptr::null() };
    check(unsafe { ffi::bart_model_matrix(table.as_ptr(), pointer, out.as_mut_ptr()) })?;
    let rows = data.num_rows();
    Ok((names, Matrix::from_columns(rows, out.len() / rows.max(1), out)))
}

/// The residuals of the least-squares regression of `y` on [`dummify_data`] of `data`, which R's `linearity_test(X = data, y = y)` models; NaN for
/// the rows with missing values, which the regression leaves out
pub fn ols_residuals(data: &Table<'_>, y: &[f64]) -> Result<Vec<f64>> {
    if y.len() != data.num_rows() {
        return invalid(format!("y has {} rows and the data have {}", y.len(), data.num_rows()));
    }
    let table = RawTable::new(data)?;
    let mut out = vec![0.0; y.len()];
    check(unsafe { ffi::bart_ols_residuals(table.as_ptr(), y.as_ptr(), out.as_mut_ptr()) })?;
    Ok(out)
}

/// The number of permuted models at least as good as the model after which a permutation test with R's `stop_alpha` stops, as its p-value is above
/// `stop_alpha` whatever the others do: max(1, floor(stop_alpha (num_permutations + 1))). `stop_alpha` must be between 0 and 1.
pub fn permutation_stop_after(stop_alpha: f64, num_permutations: usize) -> Result<usize> {
    let mut out = 0;
    check(unsafe { ffi::bart_permutation_stop_after(stop_alpha, int("num_permutations", num_permutations)?, &mut out) })?;
    Ok(out as usize)
}

/// 0, never to stop, for `None`
pub(crate) fn stop_after_of(stop_alpha: Option<f64>, num_permutations: usize) -> Result<usize> {
    stop_alpha.map_or(Ok(0), |alpha| permutation_stop_after(alpha, num_permutations))
}

impl Options {
    /// R's `linearity_test(X = data, y = y)`: a model of the residuals of the least-squares regression of `y` on the data ([`ols_residuals`]),
    /// whose fit is compared with that of `num_permutations` models of null draws; it is better than theirs if `y` is not linear in the data. `y`
    /// is the response, not the residuals; no value of `data` may be missing. `stop_alpha`: as of [`Options::cov_importance_test`], `None`
    /// for no stop.
    ///
    /// The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its
    /// leverage), and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric
    /// about 0, a random sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise,
    /// which permuting did not (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage
    /// scaling: Davidson & Flachaire 2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the
    /// residuals, the more so the smaller the leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets,
    /// 19 draws) linear data were rejected at 5% in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
    pub fn linearity_test(&self, data: &Table<'_>, y: &[f64], num_permutations: usize, stop_alpha: Option<f64>) -> Result<PermutationTest> {
        self.run().linearity_test(data, y, num_permutations, stop_alpha)
    }
}

impl Run<'_> {
    pub fn linearity_test(&mut self, data: &Table<'_>, y: &[f64], num_permutations: usize, stop_alpha: Option<f64>) -> Result<PermutationTest> {
        if y.len() != data.num_rows() {
            return invalid(format!("y has {} rows and the data have {}", y.len(), data.num_rows()));
        }
        let stop_after = stop_after_of(stop_alpha, num_permutations)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, false)?;
        let mut test = PermutationTest { fit: 0.0, permuted_fits: vec![0.0; num_permutations], p_value: 0.0 };
        let (n, stop) = (int("num_permutations", num_permutations)?, int("stop_after", stop_after)?);
        let mut done = 0;
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_linearity_test(
                table.as_ptr(),
                y.as_ptr(),
                &o.options,
                n,
                stop,
                o.num_threads,
                progress,
                user,
                &mut test.fit,
                test.permuted_fits.as_mut_ptr(),
                &mut done,
                &mut test.p_value,
            )
        })?;
        test.permuted_fits.truncate(done.max(0) as usize);
        Ok(test)
    }

    pub fn cov_importance_test<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        covariates: &[&str],
        num_permutations: usize,
        stop_alpha: Option<f64>,
    ) -> Result<PermutationTest> {
        let stop_after = stop_after_of(stop_alpha, num_permutations)?;
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let columns = covariates.iter().map(|name| data.position(name)).collect::<Result<Vec<i32>>>()?;
        let mut test = PermutationTest { fit: 0.0, permuted_fits: vec![0.0; num_permutations], p_value: 0.0 };
        let (n, stop) = (int("num_permutations", num_permutations)?, int("stop_after", stop_after)?);
        let mut done = 0;
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_permutation_test_ex(
                table.as_ptr(),
                response.y.as_ptr(),
                &o.options,
                columns.as_ptr(),
                columns.len() as i32,
                n,
                stop,
                o.num_threads,
                progress,
                user,
                &mut test.fit,
                test.permuted_fits.as_mut_ptr(),
                &mut done,
                &mut test.p_value,
            )
        })?;
        test.permuted_fits.truncate(done.max(0) as usize);
        Ok(test)
    }
}
