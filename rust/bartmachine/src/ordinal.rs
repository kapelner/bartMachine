//! What is done with many models of an ordinal response, and the partial dependence of one: the counterparts of the functions of `run` and `tuning` for the
//! labels with an order that [`Options::bart_machine_ordinal`] takes

use crate::diagnostics::stop_after_of;
use crate::engine::{check, int, say, with_progress, RawTable};
use crate::error::{invalid, Result};
use crate::extended::{say_extended, ExtendedModel, Names, RawExtendedOptions};
use crate::model::text_of;
use crate::options::RawOptions;
use crate::tuning::{from_0, pointer, raw_folds, selected_by_cv, warn_of_permutations, RawCvOptions, RawGrid};
use crate::wrappers::RawResults;
use crate::{
    CountType, CvFit, CvOptions, ExtendedOptions, Figure, Folds, Grid, GridPoint, Loss, Matrix, NamedArray, Options, PermutationTest, ReplicateInclusion, ReplicateInteractions, Results, Run,
    SelectedVariables, SelectedVariablesCv, Selection, SelectionCv, Table,
};
use bartmachine_sys as ffi;
use std::ffi::c_void;

/// The out-of-fold probabilities of the levels of an ordinal response and R's errors at every point of a grid, made by [`Options::k_fold_cv_ordinal`]. Every vector of errors has
/// a value per point.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct OrdinalCrossValidation {
    /// The combinations of settings
    pub points: Vec<GridPoint>,
    /// By point, the probability of every level (columns, from the lowest) for every row, of models that did not see the row (R's `phat`)
    pub probabilities: Vec<Matrix<f64>>,
    /// By point, the most probable level of every row, from 0
    pub predicted: Vec<Vec<usize>>,
    /// The fold of every row, from 0
    pub folds: Vec<i32>,
    /// By point, the confusion matrix as R prints it: the actual levels in rows, the predicted in columns, and the shares of errors in the last row and column
    pub confusion_matrices: Vec<Matrix<f64>>,
    /// The share of rows whose level is predicted wrongly, rounded to 3 decimals as in R
    pub misclassification_error: Vec<f64>,
    /// The sum over the cutpoints of the Brier scores of P(y <= level)
    pub ranked_probability_score: Vec<f64>,
    /// The multiclass Brier score
    pub brier_score: Vec<f64>,
    /// The mean negative log likelihood
    pub log_loss: Vec<f64>,
    /// The error that decides, which the loss function names
    pub oos_error: Vec<f64>,
    /// The point with the smallest `oos_error`, the first of ties; `None` if it is defined for none
    pub best: Option<usize>,
}

/// What [`ExtendedModel::pd_plot`] gives of an ordinal model
#[derive(Debug)]
#[non_exhaustive]
pub struct OrdinalPartialDependence {
    /// Those that the feature was set to
    pub values: Vec<f64>,
    /// The average probabilities over the rows: dimensions values x draws x levels, the value fastest
    pub averages: NamedArray,
    /// The average latent mean, whose larger values mean higher levels: a row per value and a column per draw
    pub latent: Matrix<f64>,
    /// R's plot of the probabilities, a panel per level, if it was asked for
    pub figure: Option<Figure>,
}

/// The arguments that all functions of the engine for an ordinal response share
pub(crate) struct RawOrdinal<'t> {
    pub table: RawTable<'t>,
    pub codes: Vec<i32>,
    pub names: Names,
    pub count: i32,
    pub options: RawOptions<'t>,
    pub extended: RawExtendedOptions,
}

impl<'t> RawOrdinal<'t> {
    pub fn new<S: AsRef<str>, L: AsRef<str>>(options: &'t Options, data: &'t Table<'_>, labels: &[S], levels: &[L], extended: &ExtendedOptions) -> Result<Self> {
        if labels.len() != data.num_rows() {
            return invalid(format!("the response has {} rows and the data have {}", labels.len(), data.num_rows()));
        }
        let code = |label: &S| match levels.iter().position(|l| l.as_ref() == label.as_ref()) {
            Some(k) => int("a level", k),
            None => invalid(format!("\"{}\" is not one of the levels", label.as_ref())),
        };
        Ok(RawOrdinal {
            table: RawTable::new(data)?,
            codes: labels.iter().map(code).collect::<Result<Vec<i32>>>()?,
            names: Names::new(levels)?,
            count: int("the number of levels", levels.len())?,
            options: RawOptions::new(options, data, false)?,
            extended: RawExtendedOptions::new(extended, None, data.num_rows())?,
        })
    }

    /// What the trees split on: linear covariates and the random intercepts are no features
    fn features(&self) -> Result<Vec<String>> {
        let mut size = 0;
        let (table, o, e) = (self.table.as_ptr(), &self.options.options, &self.extended.options);
        check(unsafe { ffi::bart_ordinal_feature_names_of(table, o, e, std::ptr::null_mut(), &mut size) })?;
        let mut names = vec![0u8; size];
        check(unsafe { ffi::bart_ordinal_feature_names_of(table, o, e, names.as_mut_ptr().cast(), &mut size) })?;
        Ok(names[..size].split(|&b| b == 0).filter(|name| !name.is_empty()).map(|name| String::from_utf8_lossy(name).into_owned()).collect())
    }
}

impl Options {
    /// Cross-validation of an ordinal response as R's `k_fold_cv()`, at every point of a grid without `nu` and `q`. `labels`, `levels` and `extended` are those of
    /// [`bart_machine_ordinal`](Options::bart_machine_ordinal). `loss_function` decides the best point; [`Loss::Default`] is the ranked probability score.
    #[allow(clippy::too_many_arguments)]
    pub fn k_fold_cv_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
    ) -> Result<OrdinalCrossValidation> {
        self.run().k_fold_cv_ordinal(data, labels, levels, extended, grid, folds, loss_function)
    }

    /// R's `bartMachineCV()` of an ordinal response: tries settings by cross-validation, on a grid or by a search, and builds the model of all rows with the best one. What is
    /// minimized by default is the ranked probability score. There are no `nu_q_cvs`, and with [`OrdinalLink::Cloglog`](crate::OrdinalLink::Cloglog), whose prior has no `k`,
    /// `k_cvs` has at most one value.
    pub fn bart_machine_ordinal_cv<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        cv: &CvOptions,
    ) -> Result<CvFit<ExtendedModel>> {
        self.run().bart_machine_ordinal_cv(data, labels, levels, extended, cv)
    }

    /// R's `cov_importance_test()` of an ordinal response, as [`cov_importance_test`](Options::cov_importance_test): the fits are in-sample ranked probability scores, small for a
    /// good fit. `covariates` can also name linear covariates and the column of the random intercepts.
    #[allow(clippy::too_many_arguments)]
    pub fn cov_importance_test_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        covariates: &[&str],
        num_permutations: usize,
        stop_alpha: Option<f64>,
    ) -> Result<PermutationTest> {
        self.run().cov_importance_test_ordinal(data, labels, levels, extended, covariates, num_permutations, stop_alpha)
    }

    /// R's `investigate_var_importance()` of an ordinal response, as [`investigate_var_importance`](Options::investigate_var_importance). Linear covariates and random
    /// intercepts are no features.
    #[allow(clippy::too_many_arguments)]
    pub fn investigate_var_importance_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        num_replicates: usize,
        num_trees: usize,
        count_type: CountType,
    ) -> Result<ReplicateInclusion> {
        self.run().investigate_var_importance_ordinal(data, labels, levels, extended, num_replicates, num_trees, count_type)
    }

    /// R's `interaction_investigator()` of an ordinal response, as [`interaction_investigator`](Options::interaction_investigator)
    pub fn interaction_investigator_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        num_replicates: usize,
        num_trees: usize,
    ) -> Result<ReplicateInteractions> {
        self.run().interaction_investigator_ordinal(data, labels, levels, extended, num_replicates, num_trees)
    }

    /// R's `var_selection_by_permute()` of an ordinal response, as [`var_selection_by_permute`](Options::var_selection_by_permute). The selection is among the features of the
    /// trees: linear covariates and random intercepts are in every model. As in R the models have one chain per thread, so the result depends on the number of threads.
    pub fn var_selection_by_permute_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        selection: Selection,
    ) -> Result<SelectedVariables> {
        self.run().var_selection_by_permute_ordinal(data, labels, levels, extended, selection)
    }

    /// R's `var_selection_by_permute_cv()` of an ordinal response, as [`var_selection_by_permute_cv`](Options::var_selection_by_permute_cv): the rules are compared by the ranked
    /// probability score, summed over the rows of a fold. `prob_rule_class` of the selection is not used.
    pub fn var_selection_by_permute_cv_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        selection: &SelectionCv,
    ) -> Result<SelectedVariablesCv> {
        self.run().var_selection_by_permute_cv_ordinal(data, labels, levels, extended, selection)
    }
}

impl Run<'_> {
    /// A call of the engine that gives results
    fn ordinal_results(&mut self, call: impl FnOnce(ffi::bart_progress, *mut c_void, *mut *mut ffi::bart_results) -> ffi::bart_status) -> Result<Results> {
        let mut out = RawResults::none();
        with_progress(&mut self.progress, |progress, user| call(progress, user, out.place()))?;
        Ok(out.copy())
    }

    #[allow(clippy::too_many_arguments)]
    pub fn k_fold_cv_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
    ) -> Result<OrdinalCrossValidation> {
        let a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        let raw = RawGrid::new(grid)?;
        let (fold, num_folds) = raw_folds(folds, data.num_rows())?;
        let r = self.ordinal_results(|progress, user, out| unsafe {
            ffi::bart_ordinal_k_fold_cv(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                &raw.grid,
                pointer(&fold),
                num_folds,
                loss_function.ordinal_code(),
                a.options.num_threads,
                progress,
                user,
                out,
            )
        })?;
        let (n, k) = (data.num_rows(), levels.len());
        let of = |name: &str| r[name].values.clone();
        let split = |name: &str, rows: usize, columns: usize| r[name].values.chunks(rows * columns).map(|m| Matrix::from_columns(rows, columns, m.to_vec())).collect();
        Ok(OrdinalCrossValidation {
            probabilities: split("phat", n, k),
            predicted: r["y_hat"].values.chunks(n).map(|c| c.iter().map(|&v| v as usize).collect()).collect(),
            folds: from_0(&r["folds"].values),
            confusion_matrices: split("confusion_matrix", k + 1, k + 1),
            misclassification_error: of("misclassification_error"),
            ranked_probability_score: of("ranked_probability_score"),
            brier_score: of("brier_score"),
            log_loss: of("log_loss"),
            oos_error: of("oos_error"),
            best: Some(r["best"].values[0]).filter(|b| !b.is_nan()).map(|b| b as usize),
            points: raw.points,
        })
    }

    pub fn bart_machine_ordinal_cv<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        cv: &CvOptions,
    ) -> Result<CvFit<ExtendedModel>> {
        let mut a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        let mut c = RawCvOptions::new(cv, data.num_rows())?;
        c.options.loss = cv.loss_function.ordinal_code();
        let messages =
            |stats| text_of(|buffer, size| unsafe { ffi::bart_ordinal_cv_messages(&a.options.options, &a.extended.options, &c.options, stats, buffer, size) });
        if self.options.verbose {
            say(&messages(std::ptr::null())?);
        }
        let (mut model, mut stats) = (std::ptr::null_mut(), RawResults::none());
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_ordinal_cv(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                &c.options,
                a.options.num_threads,
                progress,
                user,
                &mut model,
                stats.place(),
            )
        })?;
        let fit = CvFit::new(ExtendedModel::from_raw(model, self.options.num_threads, self.options.verbose)?, stats.copy());
        if self.options.verbose {
            say(&messages(stats.as_ptr())?);
            // the messages of the model that is built with the chosen setting
            a.options.options.num_trees = fit.cv_stats["num_trees"].values[0] as i32;
            a.options.options.num_cuts = fit.cv_stats["num_cuts"].values[0] as i32; // NaN, the values of the data, is 0
            say_extended(&a.table, &a.options, &a.extended, true, None)?;
        }
        if self.options.print_tree_illustrations {
            self.illustrate(&fit.model.trees()?)?;
        }
        Ok(fit)
    }

    #[allow(clippy::too_many_arguments)]
    pub fn cov_importance_test_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        covariates: &[&str],
        num_permutations: usize,
        stop_alpha: Option<f64>,
    ) -> Result<PermutationTest> {
        let stop_after = stop_after_of(stop_alpha, num_permutations)?;
        let a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        let columns = covariates.iter().map(|name| data.position(name)).collect::<Result<Vec<i32>>>()?;
        let mut test = PermutationTest { fit: 0.0, permuted_fits: vec![0.0; num_permutations], p_value: 0.0 };
        let (n, stop) = (int("num_permutations", num_permutations)?, int("stop_after", stop_after)?);
        let mut done = 0;
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_ordinal_permutation_test(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                columns.as_ptr(),
                columns.len() as i32,
                n,
                stop,
                a.options.num_threads,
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

    #[allow(clippy::too_many_arguments)]
    pub fn investigate_var_importance_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        num_replicates: usize,
        num_trees: usize,
        count_type: CountType,
    ) -> Result<ReplicateInclusion> {
        let options = self.options.clone().num_trees(num_trees);
        let a = RawOrdinal::new(&options, data, labels, levels, extended)?;
        let replicates = int("num_replicates", num_replicates)?;
        let r = self.ordinal_results(|progress, user, out| unsafe {
            ffi::bart_ordinal_replicate_inclusion(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                replicates,
                count_type.flag(),
                a.options.num_threads,
                progress,
                user,
                out,
            )
        })?;
        Ok(ReplicateInclusion { features: a.features()?, shares: r["inclusion"].to_matrix() })
    }

    pub fn interaction_investigator_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        num_replicates: usize,
        num_trees: usize,
    ) -> Result<ReplicateInteractions> {
        let options = self.options.clone().num_trees(num_trees);
        let a = RawOrdinal::new(&options, data, labels, levels, extended)?;
        let replicates = int("num_replicates", num_replicates)?;
        let r = self.ordinal_results(|progress, user, out| unsafe {
            ffi::bart_ordinal_replicate_interactions(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                replicates,
                a.options.num_threads,
                progress,
                user,
                out,
            )
        })?;
        Ok(ReplicateInteractions { features: a.features()?, num_replicates, mean: r["mean"].to_matrix(), sd: r["sd"].to_matrix() })
    }

    pub fn var_selection_by_permute_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        selection: Selection,
    ) -> Result<SelectedVariables> {
        let s = selection;
        warn_of_permutations(self.options, s.num_permutations, s.alpha)?;
        let a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        let (average, permutations) = (int("num_replicates", s.num_replicates)?, int("num_permutations", s.num_permutations)?);
        let trees = int("num_trees", s.num_trees)?;
        let r = self.ordinal_results(|progress, user, out| unsafe {
            ffi::bart_ordinal_select_variables(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                average,
                permutations,
                trees,
                s.alpha,
                a.options.num_threads,
                progress,
                user,
                out,
            )
        })?;
        let chosen = r["chosen"].to_matrix();
        let rule = |j: usize| chosen.column(j).iter().map(|&c| c != 0.0).collect();
        Ok(SelectedVariables {
            features: a.features()?,
            inclusion: r["inclusion"].values.clone(),
            local: rule(0),
            global_max: rule(1),
            global_se: rule(2),
            local_cutoffs: r["local_cutoffs"].values.clone(),
            global_max_cutoff: r["global_max_cutoff"].values[0],
            global_se_cutoffs: r["global_se_cutoffs"].values.clone(),
        })
    }

    pub fn var_selection_by_permute_cv_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
        selection: &SelectionCv,
    ) -> Result<SelectedVariablesCv> {
        let s = selection;
        warn_of_permutations(self.options, s.num_permutations, s.alpha)?;
        let a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        let (fold, num_folds) = raw_folds(&s.folds, data.num_rows())?;
        let (replicates, permutations) = (int("num_replicates", s.num_replicates)?, int("num_permutations", s.num_permutations)?);
        let (trees, trees_final) = (int("num_trees", s.num_trees)?, int("num_trees_final", s.num_trees_final)?);
        let r = self.ordinal_results(|progress, user, out| unsafe {
            ffi::bart_ordinal_select_variables_cv(
                a.table.as_ptr(),
                a.codes.as_ptr(),
                a.names.as_ptr(),
                a.count,
                &a.options.options,
                &a.extended.options,
                pointer(&fold),
                num_folds,
                replicates,
                permutations,
                trees,
                s.alpha,
                trees_final,
                a.options.num_threads,
                progress,
                user,
                out,
            )
        })?;
        Ok(selected_by_cv(&r, a.features()?))
    }
}

impl ExtendedModel {
    /// R's `pd_plot()` of an ordinal model: the averages over the rows of `data` of the probability of every level and of the latent mean when `j` has each of `values`. `j` is a
    /// feature of [`trees`](ExtendedModel::trees) or one of the [`linear_covariates`](ExtendedModel::linear_covariates). `plot` also draws the probabilities, with credible
    /// intervals of the probability `conf_level`, as R does.
    pub fn pd_plot(&self, data: &Table<'_>, j: &str, values: &[f64], conf_level: f64, plot: bool) -> Result<OrdinalPartialDependence> {
        if !self.is_ordinal() {
            return invalid("pd_plot is for ordinal models here: R has none for the others with additions to the sampler");
        }
        let names: Vec<String> = self.trees()?.feature_names().into_iter().chain(self.linear_covariates()).collect();
        let Some(at) = names.iter().position(|name| name == j) else {
            return invalid(format!("the model has no feature \"{j}\""));
        };
        let r = self.partial_dependence(data, int("a feature", at)?, values)?;
        let levels = self.classes();
        let averages =
            NamedArray { name: "partial_dependence".into(), dims: vec![values.len(), self.num_samples(), levels.len()], values: r["averages"].values.clone() };
        let figure = match plot {
            true => Some(crate::plot::multiclass_partial_dependence(values, &averages, &levels, conf_level, j)?),
            false => None,
        };
        Ok(OrdinalPartialDependence { values: values.to_vec(), averages, latent: r["latent"].to_matrix(), figure })
    }
}
