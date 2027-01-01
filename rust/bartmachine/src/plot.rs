//! The plots of the R package bartMachine, drawn by the engine: as pixels, as a PNG file or, for a program that draws itself, as a description in JSON.
//!
//! ```no_run
//! use bartmachine::{plot, Options, Table};
//! # let (x, y) = (vec![0.0; 9], vec![0.0; 9]);
//! let table = Table::new().numbers("x", &x)?;
//! let model = Options::new().bart_machine(&table, &y)?;
//! let fitted = model.predict(&table)?;
//! let intervals = model.calc_credible_intervals(&table, 0.95)?;
//! let figure = plot::plot_y_vs_yhat(&y, &fitted, Some((&intervals, plot::Intervals::Credible)), 0.95, true)?;
//! std::fs::write("fit.png", figure.png(800, 600, 1.0)?)?;
//! # Ok::<(), Box<dyn std::error::Error>>(())
//! ```
//!
//! With the feature `image`, [`Figure::to_image`] gives an `image::RgbaImage`, which that crate saves in any format.

use crate::engine::{check, int};
use crate::error::{invalid, Error, Result};
use crate::{Interval, Matrix, Model, MulticlassImportance, NamedArray, PermutationTest, ReplicateInclusion, ReplicateInteractions, RmseByNumTrees, SelectedVariables};
use bartmachine_sys as ffi;
use std::ffi::CString;
use std::ptr::NonNull;

/// A plot: panels with points, lines and bars, titles and axes. It has no size until it is drawn.
pub struct Figure(NonNull<ffi::bart_figure>);

// SAFETY: a figure is plain data in memory of its own, which any thread may read and free
unsafe impl Send for Figure {}
unsafe impl Sync for Figure {}

impl Drop for Figure {
    fn drop(&mut self) {
        unsafe { ffi::bart_figure_free(self.0.as_ptr()) }
    }
}

impl std::fmt::Debug for Figure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Figure")
    }
}

impl Figure {
    pub(crate) fn new(build: impl FnOnce(*mut *mut ffi::bart_figure) -> ffi::bart_status) -> Result<Self> {
        let mut figure = std::ptr::null_mut();
        check(build(&mut figure))?;
        NonNull::new(figure).map(Figure).ok_or_else(|| Error::Failed("the engine gave no figure".into()))
    }

    /// `None` if the engine gives no figure, as there is nothing to draw
    pub(crate) fn if_any(build: impl FnOnce(*mut *mut ffi::bart_figure) -> ffi::bart_status) -> Result<Option<Self>> {
        let mut figure = std::ptr::null_mut();
        check(build(&mut figure))?;
        Ok(NonNull::new(figure).map(Figure))
    }

    /// The pixels: `width * height` times red, green, blue and alpha, row by row from the top. `scale` enlarges text, marks and lines: 1, or 2 for
    /// screens of high density.
    pub fn render(&self, width: u32, height: u32, scale: f64) -> Result<Vec<u8>> {
        let (w, h) = (int("width", width as usize)?, int("height", height as usize)?);
        let Some(size) = (width as usize).checked_mul(height as usize).and_then(|n| n.checked_mul(4)) else {
            return invalid("the figure would be too large");
        };
        let mut pixels = vec![0; size];
        check(unsafe { ffi::bart_figure_render(self.0.as_ptr(), w, h, scale, pixels.as_mut_ptr()) })?;
        Ok(pixels)
    }

    /// A PNG file. It is not compressed; the crate `image` writes smaller ones.
    pub fn png(&self, width: u32, height: u32, scale: f64) -> Result<Vec<u8>> {
        let (w, h) = (int("width", width as usize)?, int("height", height as usize)?);
        let mut size = 0;
        check(unsafe { ffi::bart_figure_png(self.0.as_ptr(), w, h, scale, std::ptr::null_mut(), &mut size) })?;
        let mut bytes = vec![0; size];
        check(unsafe { ffi::bart_figure_png(self.0.as_ptr(), w, h, scale, bytes.as_mut_ptr(), &mut size) })?;
        bytes.truncate(size);
        Ok(bytes)
    }

    /// The description of the figure in JSON, for a program that draws it itself. Its format is in `bindings/plot/README.md` of the repository.
    pub fn to_json(&self) -> Result<String> {
        let mut size = 0;
        check(unsafe { ffi::bart_figure_json(self.0.as_ptr(), std::ptr::null_mut(), &mut size) })?;
        let mut bytes = vec![0u8; size];
        check(unsafe { ffi::bart_figure_json(self.0.as_ptr(), bytes.as_mut_ptr().cast(), &mut size) })?;
        bytes.truncate(size);
        while bytes.last() == Some(&0) {
            bytes.pop();
        }
        String::from_utf8(bytes).map_err(|_| Error::Failed("the description is not UTF-8".into()))
    }

    /// The pixels as an image of the crate `image`
    #[cfg(feature = "image")]
    pub fn to_image(&self, width: u32, height: u32, scale: f64) -> Result<image::RgbaImage> {
        let pixels = self.render(width, height, scale)?;
        image::RgbaImage::from_raw(width, height, pixels).ok_or_else(|| Error::Failed("the pixels do not fill the image".into()))
    }
}

/// The intervals drawn by [`plot_y_vs_yhat`]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Intervals {
    Credible,
    Prediction,
}

/// What [`residuals_vs`] has on its x axis
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Against {
    Fitted,
    Response,
}

fn same_length(a: usize, b: usize) -> Result<i32> {
    if a != b {
        return invalid(format!("the arguments have {a} and {b} rows"));
    }
    int("the number of rows", a)
}

fn c_names(names: &[String]) -> Result<Vec<CString>> {
    names.iter().map(|n| CString::new(n.as_str()).map_err(|_| Error::Invalid("a name has a zero byte".into()))).collect()
}

/// The QQ plot of the residuals, with the p-value of the Shapiro-Wilk test of their normality
pub fn check_assumption_error_normality(residuals: &[f64]) -> Result<Figure> {
    let n = int("the number of residuals", residuals.len())?;
    Figure::new(|out| unsafe { ffi::bart_plot_residuals_qq(residuals.as_ptr(), n, out) })
}

/// The histogram and the coverage of a calibration, or the predicted against the observed shares of classes
pub fn check_calibration(check: &crate::CalibrationCheck) -> Result<Figure> {
    crate::model_checks::figure_of_calibration(check)
}

/// The statistics of the simulated sets with those of the responses
pub fn check_posterior_predictive(check: &crate::PosteriorPredictiveCheck) -> Result<Figure> {
    crate::model_checks::figure_of_posterior_predictive(check)
}

/// The Brier score by time and the curves of the risk groups
pub fn check_survival_predictions(check: &crate::SurvivalPredictionsCheck) -> Result<crate::SurvivalPredictionsFigures> {
    crate::model_checks::figures_of_survival(check)
}

/// The overlap, the balance and the sensitivity of a causal model
pub fn check_causal_assumptions(check: &crate::CausalAssumptionsCheck) -> Result<crate::CausalAssumptionsFigures> {
    crate::model_checks::figures_of_causal(check)
}

/// The mean error of every region with its interval
pub fn check_systematic_error_regions(check: &crate::SystematicErrorRegions) -> Result<Figure> {
    crate::model_checks::figure_of_regions(check)
}

/// The dissimilarity of the training rows and of the new ones
pub fn check_extrapolation(check: &crate::ExtrapolationCheck) -> Result<Figure> {
    crate::model_checks::figure_of_extrapolation(check)
}

/// The residuals against the fitted values or the response
pub fn check_assumption_homoskedasticity(x: &[f64], residuals: &[f64], against: Against) -> Result<Figure> {
    let n = same_length(x.len(), residuals.len())?;
    Figure::new(|out| unsafe { ffi::bart_plot_residuals_vs(x.as_ptr(), residuals.as_ptr(), n, (against == Against::Fitted).into(), out) })
}

/// Fitted against actual values, with intervals if given. `in_sample` says in the title whether the rows are those of the training data.
pub fn plot_y_vs_yhat(y: &[f64], y_hat: &[f64], intervals: Option<(&[Interval], Intervals)>, conf_level: f64, in_sample: bool) -> Result<Figure> {
    let n = same_length(y.len(), y_hat.len())?;
    let (lower, upper, kind) = match intervals {
        None => (Vec::new(), Vec::new(), 0),
        Some((ends, kind)) => {
            same_length(ends.len(), y.len())?;
            (ends.iter().map(|i| i.lower).collect(), ends.iter().map(|i| i.upper).collect(), if kind == Intervals::Credible { 1 } else { 2 })
        }
    };
    let pointer = |v: &Vec<f64>| if v.is_empty() { std::ptr::null() } else { v.as_ptr() };
    Figure::new(|out| unsafe { ffi::bart_plot_y_vs_yhat(y.as_ptr(), y_hat.as_ptr(), pointer(&lower), pointer(&upper), n, kind, conf_level, in_sample.into(), out) })
}

/// The mean shares of the splits of the `num_var_plot` most used features, with error bars if there are several models
pub fn investigate_var_importance(inclusion: &ReplicateInclusion, num_var_plot: usize) -> Result<Figure> {
    let names = c_names(&inclusion.features)?;
    let pointers: Vec<_> = names.iter().map(|n| n.as_ptr()).collect();
    let (mean, sd) = (inclusion.mean(), inclusion.sd());
    let (p, models, shown) = (int("the number of features", names.len())?, int("num_replicates", inclusion.shares.num_rows())?, int("num_var_plot", num_var_plot)?);
    Figure::new(|out| unsafe { ffi::bart_plot_var_importance(pointers.as_ptr(), mean.as_ptr(), sd.as_ptr(), p, models, shown, out) })
}

/// The `num_var_plot` pairs of features that interact most
pub fn interaction_investigator(interactions: &ReplicateInteractions, num_var_plot: usize) -> Result<Figure> {
    let names = c_names(&interactions.features)?;
    let pointers: Vec<_> = names.iter().map(|n| n.as_ptr()).collect();
    let (p, models, shown) = (int("the number of features", names.len())?, int("num_replicates", interactions.num_replicates)?, int("num_var_plot", num_var_plot)?);
    Figure::new(|out| unsafe {
        ffi::bart_plot_interactions(pointers.as_ptr(), interactions.mean.as_slice().as_ptr(), interactions.sd.as_slice().as_ptr(), p, models, shown, out)
    })
}

/// The figure of [`Model::pd_plot`]
pub(crate) fn partial_dependence(values: &[f64], averages: &Matrix<f64>, conf_level: f64, feature: &str, classification: bool) -> Result<Figure> {
    let n = same_length(values.len(), averages.num_rows())?;
    let feature = CString::new(feature).map_err(|_| Error::Invalid("a name has a zero byte".into()))?;
    let draws = int("the number of draws", averages.num_columns())?;
    Figure::new(|out| unsafe {
        ffi::bart_plot_partial_dependence(values.as_ptr(), n, averages.as_slice().as_ptr(), draws, conf_level, feature.as_ptr(), classification.into(), out)
    })
}

/// The errors of models by their number of trees
pub fn rmse_by_num_trees(rmse: &RmseByNumTrees) -> Result<Figure> {
    let sizes = rmse.tree_counts.iter().map(|&t| int("tree_counts", t)).collect::<Result<Vec<i32>>>()?;
    same_length(sizes.len(), rmse.rmse.num_columns())?;
    let replicates = int("num_replicates", rmse.rmse.num_rows())?;
    Figure::new(|out| unsafe {
        ffi::bart_plot_rmse_by_num_trees(sizes.as_ptr(), sizes.len() as i32, rmse.rmse.as_slice().as_ptr(), replicates, rmse.in_sample.into(), out)
    })
}

/// The fits of the permuted models and that of the model itself. `title` is, for example, "bartMachine omnibus test for covariate importance".
pub fn cov_importance_test(test: &PermutationTest, classification: bool, num_rows: usize, title: &str) -> Result<Figure> {
    let title = CString::new(title).map_err(|_| Error::Invalid("the title has a zero byte".into()))?;
    let (n, rows) = (int("num_permutations", test.permuted_fits.len())?, int("num_rows", num_rows)?);
    Figure::new(|out| unsafe {
        ffi::bart_plot_permutation_test(test.fit, test.permuted_fits.as_ptr(), n, test.p_value, classification.into(), rows, title.as_ptr(), out)
    })
}

/// The figure of [`MulticlassModel::pd_plot`](crate::MulticlassModel::pd_plot): a panel per class with one scale
pub(crate) fn multiclass_partial_dependence(
    values: &[f64],
    averages: &NamedArray,
    class_labels: &[String],
    conf_level: f64,
    feature: &str,
) -> Result<Figure> {
    let &[rows, draws, classes] = averages.dims.as_slice() else {
        return invalid("the averages must have the dimensions values x draws x classes");
    };
    let n = same_length(values.len(), rows)?;
    let k = same_length(class_labels.len(), classes)?;
    same_length(averages.values.len(), rows * draws * classes)?;
    let names = c_names(class_labels)?;
    let pointers: Vec<_> = names.iter().map(|n| n.as_ptr()).collect();
    let feature = CString::new(feature).map_err(|_| Error::Invalid("a name has a zero byte".into()))?;
    let draws = int("the number of draws", draws)?;
    Figure::new(|out| unsafe {
        ffi::bart_plot_multiclass_partial_dependence(
            values.as_ptr(),
            n,
            averages.values.as_ptr(),
            draws,
            pointers.as_ptr(),
            k,
            conf_level,
            feature.as_ptr(),
            out,
        )
    })
}

/// The average shares over the forests of a multiclass model of the `num_var_plot` most used features
pub fn investigate_var_importance_multiclass(importance: &MulticlassImportance, num_var_plot: usize) -> Result<Figure> {
    let names = c_names(&importance.features)?;
    let pointers: Vec<_> = names.iter().map(|n| n.as_ptr()).collect();
    let p = same_length(names.len(), importance.mean.len())?;
    let shown = int("num_var_plot", num_var_plot)?;
    Figure::new(|out| unsafe { ffi::bart_plot_multiclass_var_importance(pointers.as_ptr(), importance.mean.as_ptr(), p, shown, out) })
}

/// The multiclass Brier scores of the permuted models and that of the model itself, of
/// [`Options::cov_importance_test_multiclass`](crate::Options::cov_importance_test_multiclass). `title` is, for example, "bartMachine omnibus test for covariate
/// importance (multiclass)".
pub fn cov_importance_test_multiclass(test: &PermutationTest, title: &str) -> Result<Figure> {
    let title = CString::new(title).map_err(|_| Error::Invalid("the title has a zero byte".into()))?;
    let n = int("num_permutations", test.permuted_fits.len())?;
    Figure::new(|out| unsafe { ffi::bart_plot_multiclass_permutation_test(test.fit, test.permuted_fits.as_ptr(), n, test.p_value, title.as_ptr(), out) })
}

/// The ranked probability scores of the permuted models and that of the model itself, of
/// [`Options::cov_importance_test_ordinal`](crate::Options::cov_importance_test_ordinal). `title` is, for example, "bartMachine omnibus test for covariate importance".
pub fn cov_importance_test_ordinal(test: &PermutationTest, title: &str) -> Result<Figure> {
    let title = CString::new(title).map_err(|_| Error::Invalid("the title has a zero byte".into()))?;
    let n = int("num_permutations", test.permuted_fits.len())?;
    Figure::new(|out| unsafe { ffi::bart_plot_ordinal_permutation_test(test.fit, test.permuted_fits.as_ptr(), n, test.p_value, title.as_ptr(), out) })
}

/// The local and the global procedures of a variable selection, for the `num_var_plot` most used features
pub fn var_selection_by_permute(selected: &SelectedVariables, num_var_plot: usize) -> Result<Figure> {
    let names = c_names(&selected.features)?;
    let pointers: Vec<_> = names.iter().map(|n| n.as_ptr()).collect();
    let p = names.len();
    if [selected.inclusion.len(), selected.local.len(), selected.global_max.len(), selected.global_se.len(), selected.local_cutoffs.len(), selected.global_se_cutoffs.len()]
        .iter()
        .any(|&len| len != p)
    {
        return invalid("the parts of the selection have different lengths");
    }
    let chosen: Vec<i32> = [&selected.local, &selected.global_max, &selected.global_se].iter().flat_map(|rule| rule.iter().map(|&c| i32::from(c))).collect();
    let (p, shown) = (int("the number of features", p)?, int("num_var_plot", num_var_plot)?);
    Figure::new(|out| unsafe {
        ffi::bart_plot_variable_selection(
            pointers.as_ptr(),
            p,
            selected.inclusion.as_ptr(),
            chosen.as_ptr(),
            selected.local_cutoffs.as_ptr(),
            selected.global_max_cutoff,
            selected.global_se_cutoffs.as_ptr(),
            shown,
            out,
        )
    })
}

/// The Shapiro-Wilk test of normality of 3 to 5000 numbers, as R's `shapiro.test()`: the statistic W and the p-value
pub fn shapiro_wilk(x: &[f64]) -> Result<(f64, f64)> {
    let (mut w, mut p) = (0.0, 0.0);
    check(unsafe { ffi::bart_shapiro_wilk(x.as_ptr(), int("the number of values", x.len())?, &mut w, &mut p) })?;
    Ok((w, p))
}

/// A PNG file of pixels as [`Figure::render`] gives them
pub fn png_of(rgba: &[u8], width: u32, height: u32) -> Result<Vec<u8>> {
    if (width as usize).checked_mul(height as usize).and_then(|n| n.checked_mul(4)) != Some(rgba.len()) {
        return invalid("there must be 4 bytes per pixel");
    }
    let (w, h) = (int("width", width as usize)?, int("height", height as usize)?);
    let mut size = 0;
    check(unsafe { ffi::bart_png_of(rgba.as_ptr(), w, h, std::ptr::null_mut(), &mut size) })?;
    let mut bytes = vec![0; size];
    check(unsafe { ffi::bart_png_of(rgba.as_ptr(), w, h, bytes.as_mut_ptr(), &mut size) })?;
    bytes.truncate(size);
    Ok(bytes)
}

/// The figures of [`Model::plot_convergence_diagnostics`], by the names of R's argument `plots`; `None` for one that was not asked for
#[derive(Debug, Default)]
pub struct ConvergencePlots {
    /// sigma^2 by iteration, with the burn-in; `None` for a classification, which has none
    pub sigsqs: Option<Figure>,
    /// The share of the trees whose proposal was accepted, by iteration and chain
    pub mh_acceptance: Option<Figure>,
    /// The numbers of nodes of the trees by draw
    pub num_nodes: Option<Figure>,
    /// The depths of the trees by draw
    pub tree_depths: Option<Figure>,
}

/// The plots of a model. Those of the sampler's record need a model that was built in this program, not loaded.
impl Model {
    /// The plots of R's `plot_convergence_diagnostics()`: those of `plots`, by R's names `sigsqs`, `mh_acceptance`, `num_nodes` and `tree_depths`, or all four if
    /// it is empty. The first two need the record of the sampler, which a loaded model does not have: asking for them is an error, so name the other two for such
    /// a model.
    pub fn plot_convergence_diagnostics(&self, plots: &[&str]) -> Result<ConvergencePlots> {
        let plots = if plots.is_empty() { &["sigsqs", "mh_acceptance", "num_nodes", "tree_depths"] } else { plots };
        let mut out = ConvergencePlots::default();
        for &name in plots {
            match name {
                "sigsqs" if self.is_classification() => {}
                "sigsqs" => out.sigsqs = Some(Figure::new(|f| unsafe { ffi::bart_plot_sigsqs(self.raw(), f) })?),
                "mh_acceptance" => out.mh_acceptance = Some(Figure::new(|f| unsafe { ffi::bart_plot_acceptance(self.raw(), f) })?),
                "num_nodes" => out.num_nodes = Some(Figure::new(|f| unsafe { ffi::bart_plot_tree_num_nodes(self.raw(), f) })?),
                "tree_depths" => out.tree_depths = Some(Figure::new(|f| unsafe { ffi::bart_plot_tree_depths(self.raw(), f) })?),
                _ => return invalid(format!("there is no plot {name:?}; the plots are sigsqs, mh_acceptance, num_nodes, tree_depths")),
            }
        }
        Ok(out)
    }
    /// The histogram of the draws of sigma^2, or of sigma, with a credible interval (regression)
    pub fn plot_sigsqs_histogram(&self, conf_level: f64, sigma: bool) -> Result<Figure> {
        Figure::new(|out| unsafe { ffi::bart_plot_sigsq_histogram(self.raw(), conf_level, sigma.into(), out) })
    }
}
