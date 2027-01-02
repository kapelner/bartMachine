use crate::engine::{check, int, say, with_progress, ProgressFunction, RawTable};
use crate::error::{invalid, Error, Result};
use crate::model::text_of;
use crate::options::RawOptions;
use crate::tuning::warn_of_permutations;
use crate::{CountType, Matrix, Model, Options, Response, Table};
use bartmachine_sys as ffi;
use std::ops::ControlFlow;

/// The rows that are left out together in a cross-validation
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Folds {
    /// R's `k_folds`: so many folds of random rows, the same for the same seed
    KFolds(usize),
    /// R's `folds_vec`: the fold of every row, from 0 as Rust indexes: 0, 1, ..., the largest
    FoldsVec(Vec<i32>),
}

/// Settings to try in a cross-validation. Each point of the grid is a model.
///
/// ```
/// use bartmachine::Grid;
/// let grid = Grid::new().k([2.0, 3.0, 5.0]).num_trees([50, 200]);
/// assert_eq!(grid.points().len(), 6);
/// assert_eq!((grid.points()[1].k, grid.points()[1].num_trees), (Some(2.0), Some(200)));
/// ```
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Grid {
    k: Vec<f64>,
    q: Vec<f64>,
    nu: Vec<f64>,
    alpha: Vec<f64>,
    num_trees: Vec<usize>,
    listed: Vec<GridPoint>,
}

/// A point of a [`Grid`]. What is `None` has the value in the [`Options`].
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct GridPoint {
    pub k: Option<f64>,
    pub q: Option<f64>,
    pub nu: Option<f64>,
    pub alpha: Option<f64>,
    pub num_trees: Option<usize>,
}

impl Grid {
    /// A grid of the settings in the options only
    pub fn new() -> Self {
        Grid::default()
    }
    /// Values of `k` to try
    pub fn k(mut self, values: impl Into<Vec<f64>>) -> Self {
        self.k = values.into();
        self
    }
    /// Values of `q` to try
    pub fn q(mut self, values: impl Into<Vec<f64>>) -> Self {
        self.q = values.into();
        self
    }
    /// Values of `nu` to try
    pub fn nu(mut self, values: impl Into<Vec<f64>>) -> Self {
        self.nu = values.into();
        self
    }
    /// Values of `alpha` to try
    pub fn alpha(mut self, values: impl Into<Vec<f64>>) -> Self {
        self.alpha = values.into();
        self
    }
    /// Values of `num_trees` to try
    pub fn num_trees(mut self, values: impl Into<Vec<usize>>) -> Self {
        self.num_trees = values.into();
        self
    }
    /// A grid of the points themselves, for settings that go together, such as R's pairs of `nu` and `q`. Every point must set the same
    /// settings; what none sets has the value in the [`Options`].
    ///
    /// ```
    /// use bartmachine::{Grid, GridPoint};
    /// let pair = |nu, q| GridPoint { nu: Some(nu), q: Some(q), ..GridPoint::default() };
    /// let grid = Grid::from_points([pair(3.0, 0.9), pair(10.0, 0.75)]);
    /// assert_eq!(grid.points().len(), 2);
    /// ```
    pub fn from_points(points: impl Into<Vec<GridPoint>>) -> Self {
        Grid { listed: points.into(), ..Grid::default() }
    }
    /// All combinations of the values, or the points of [`Grid::from_points`]. `num_trees` changes fastest, then `alpha`, `nu`, `q` and `k`.
    pub fn points(&self) -> Vec<GridPoint> {
        if !self.listed.is_empty() {
            return self.listed.clone();
        }
        fn cross<T: Copy>(points: Vec<GridPoint>, values: &[T], set: impl Fn(&mut GridPoint, T)) -> Vec<GridPoint> {
            if values.is_empty() {
                return points;
            }
            let with = |point: GridPoint, v: T| {
                let mut point = point;
                set(&mut point, v);
                point
            };
            points.into_iter().flat_map(|p| values.iter().map(move |&v| (p, v))).map(|(p, v)| with(p, v)).collect()
        }
        let points = cross(vec![GridPoint::default()], &self.k, |p, v| p.k = Some(v));
        let points = cross(points, &self.q, |p, v| p.q = Some(v));
        let points = cross(points, &self.nu, |p, v| p.nu = Some(v));
        let points = cross(points, &self.alpha, |p, v| p.alpha = Some(v));
        cross(points, &self.num_trees, |p, v| p.num_trees = Some(v))
    }
}

/// The result of a permutation test
#[derive(Debug, Clone, PartialEq)]
pub struct PermutationTest {
    /// The fit of the model to its training data: the pseudo R^2, or the share of rows misclassified at the probability 1/2
    pub fit: f64,
    /// The fit of the models of permuted data
    pub permuted_fits: Vec<f64>,
    /// (b + 1) / (number of permutations + 1), where b permuted models fit at least as well
    pub p_value: f64,
}

/// The result of a variable selection. The vectors have an element per feature.
#[derive(Debug, Clone, PartialEq)]
pub struct SelectedVariables {
    pub features: Vec<String>,
    /// The average share of the splits
    pub inclusion: Vec<f64>,
    /// Chosen by the local rule, the least strict one
    pub local: Vec<bool>,
    /// Chosen by the global max rule, the strictest
    pub global_max: Vec<bool>,
    /// Chosen by the global SE rule
    pub global_se: Vec<bool>,
    /// What the share of each feature must exceed to be chosen by the local rule; infinite if nothing can be chosen
    pub local_cutoffs: Vec<f64>,
    /// The same for the global max rule, one number for all features
    pub global_max_cutoff: f64,
    /// The same for the global SE rule
    pub global_se_cutoffs: Vec<f64>,
}

impl SelectedVariables {
    /// The names of the features that a rule chose, for example `selected.names(&selected.global_se)`
    pub fn names(&self, rule: &[bool]) -> Vec<&str> {
        self.features.iter().zip(rule).filter(|(_, &chosen)| chosen).map(|(name, _)| name.as_str()).collect()
    }
}

/// How variables are selected; see [`Options::var_selection_by_permute`].
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Selection {
    /// Models of the data whose shares of splits are averaged
    pub num_replicates: usize,
    /// Models of data with a permuted response. Nothing can be chosen if 1 / (num_permutations + 1) > alpha.
    pub num_permutations: usize,
    /// The trees of these models; few trees make the features compete
    pub num_trees: usize,
    /// The level of the test
    pub alpha: f64,
}

impl Default for Selection {
    /// The defaults of R's `var_selection_by_permute()`
    fn default() -> Self {
        Selection { num_replicates: 10, num_permutations: 100, num_trees: 20, alpha: 0.05 }
    }
}

#[allow(missing_debug_implementations)]
/// [`Options`] with a progress function, made by [`Options::progress`]. Its functions are those of [`Options`].
pub struct Run<'r> {
    pub(crate) options: &'r Options,
    pub(crate) progress: Option<ProgressFunction<'r>>,
}

impl Options {
    /// Calls `function` now and then with the share of the work that is done, on this thread. It returns whether to go on:
    ///
    /// ```
    /// use bartmachine::{Error, Options, Table};
    /// use std::ops::ControlFlow;
    ///
    /// let x: Vec<f64> = (0..50).map(f64::from).collect();
    /// let table = Table::new().numbers("x", &x)?;
    /// let stopped = Options::new()
    ///     .progress(|share| if share < 0.5 { ControlFlow::Continue(()) } else { ControlFlow::Break(()) })
    ///     .bart_machine(&table, &x);
    /// assert!(matches!(stopped, Err(Error::Interrupted)));
    /// # Ok::<(), Error>(())
    /// ```
    ///
    /// If it panics, the engine stops and the panic goes on from the call.
    pub fn progress<'r>(&'r self, function: impl FnMut(f64) -> ControlFlow<()> + 'r) -> Run<'r> {
        Run { options: self, progress: Some(Box::new(function)) }
    }
    pub(crate) fn run(&self) -> Run<'_> {
        Run { options: self, progress: None }
    }

    /// Fits a model: for regression if the response is numbers, for classification if it is a [`Response`] made from classes.
    pub fn bart_machine<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<Model> {
        self.run().bart_machine(data, response)
    }

    /// `num_models` more models of the data with these options, with other trees: with the model of [`Options::bart_machine`] first, they are R's
    /// `bartMachineArr(model, R = num_models + 1)`, bit for bit, as their seeds follow from the seed of the options. See [`Options::bart_machine_arr`].
    pub fn replicates<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, num_models: usize) -> Result<Vec<Model>> {
        self.run().replicates(data, response, num_models)
    }

    /// R's `bartMachineArr(model, R = num_models)`: the model of [`Options::bart_machine`] and `num_models - 1` [replicates](Options::replicates), whose
    /// predictions [`predict_bart_machine_arr`](crate::predict_bart_machine_arr) averages as R's `predict()` does. R's default is 10 models.
    ///
    /// ```
    /// use bartmachine::{predict_bart_machine_arr, Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let table = Table::new().numbers("x", &x)?;
    /// let options = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let arr = options.bart_machine_arr(&table, &x, 3)?;
    /// assert!(arr[0].to_bytes()? == options.bart_machine(&table, &x)?.to_bytes()?);
    /// let y_hat = predict_bart_machine_arr(&arr.iter().collect::<Vec<_>>(), &table)?;
    /// # assert_eq!(y_hat.len(), 50);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_arr<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, num_models: usize) -> Result<Vec<Model>> {
        self.run().bart_machine_arr(data, response, num_models)
    }

    /// R's `cov_importance_test()`: tests whether the `covariates`, columns of the data, help to explain the response: their rows are permuted together, and the model fitted again, `num_permutations`
    /// times. With no covariates, the test is of all of them, by permuting the response.
    ///
    /// `stop_alpha` is R's, `None` for no early stop: the test stops as soon as its p-value must be above `stop_alpha` (the sequential p-value of Besag and
    /// Clifford 1991), so `permuted_fits` holds the permutations done, and the p-value is (b + 1) / (permutations done + 1).
    /// This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value
    /// does not say how much it matters: for that, compare the error out of sample (`k_fold_cv`) with and without the
    /// column.
    pub fn cov_importance_test<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        covariates: &[&str],
        num_permutations: usize,
        stop_alpha: Option<f64>,
    ) -> Result<PermutationTest> {
        self.run().cov_importance_test(data, response, covariates, num_permutations, stop_alpha)
    }

    /// Selects features that the trees use more often than in models of permuted responses (Bleich et al. 2014).
    ///
    /// As in R, the models have one chain for a regression and one per thread for a classification, whatever `num_chains` says, at most 250
    /// iterations of burn-in and at least 100 samples; so the result for a classification depends on `num_threads`, also with a seed.
    /// The models always have uniform split probabilities, so `sparse` in the options is ignored: the sparse prior piles the splits of every model,
    /// null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
    ///
    /// How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
    /// (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
    /// with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
    /// useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
    /// classification 40-65%, where the local rule found 60-90%. The error rates kept to `selection.alpha` in every setting. This is a property of
    /// the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against
    /// any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
    /// Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of
    /// the splits, push the others below their own proportions under permuted responses, however much they matter;
    /// and every level of a factor is judged by itself. To ask whether a column matters, use `cov_importance_test`.
    pub fn var_selection_by_permute<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, selection: Selection) -> Result<SelectedVariables> {
        self.run().var_selection_by_permute(data, response, selection)
    }
}

pub(crate) fn checked<'y>(data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<Response<'y>> {
    let response = response.into();
    if response.labels.is_some() {
        return invalid("Response::test_classes is for bart_predict_for_test_data only: use Response::classes");
    }
    if response.y.len() != data.num_rows() {
        return invalid(format!("the response has {} rows and the data have {}", response.y.len(), data.num_rows()));
    }
    Ok(response)
}

impl Run<'_> {
    pub fn bart_machine<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<Model> {
        let response = checked(data, response)?;
        if self.options.verbose {
            say(&self.options.fit_messages(data, response.clone())?);
        }
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit(table.as_ptr(), response.y.as_ptr(), &o.options, o.num_threads, progress, user, &mut model)
        })?;
        let mut model = Model::from_raw(model, response.classes, self.options.num_threads)?;
        model.set_verbose(self.options.verbose);
        self.illustrate(&model)?;
        Ok(model)
    }

    /// The trees of a model that was just built, to files in the working directory, if the options ask for it
    pub(crate) fn illustrate(&mut self, model: &Model) -> Result<()> {
        if !self.options.print_tree_illustrations {
            return Ok(());
        }
        if self.options.verbose {
            say(&text_of(|buffer, size| unsafe { ffi::bart_tree_illustrations_message(model.raw(), buffer, size) })?);
        }
        with_progress(&mut self.progress, |progress, user| unsafe { ffi::bart_print_tree_illustrations(model.raw(), std::ptr::null(), progress, user) })
    }

    pub fn replicates<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, num_models: usize) -> Result<Vec<Model>> {
        let response = checked(data, response)?;
        if num_models == 0 {
            return invalid("there must be at least one replicate");
        }
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let count = int("num_models", num_models)?;
        let mut out = vec![std::ptr::null_mut(); num_models];
        // the engine gives all the models or none
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_replicates(table.as_ptr(), response.y.as_ptr(), &o.options, count, o.num_threads, progress, user, out.as_mut_ptr())
        })?;
        let mut models = out
            .into_iter()
            .map(|pointer| Model::from_raw(pointer, response.classes.clone(), self.options.num_threads))
            .collect::<Result<Vec<Model>>>()?;
        models.iter_mut().for_each(|m| m.set_verbose(self.options.verbose));
        Ok(models)
    }

    pub fn bart_machine_arr<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, num_models: usize) -> Result<Vec<Model>> {
        let response = checked(data, response)?;
        if num_models == 0 {
            return invalid("there must be at least one model");
        }
        self.options.refuse_illustrations("arrays of models")?;
        let mut models = vec![self.bart_machine(data, response.clone())?];
        if num_models > 1 {
            models.extend(self.replicates(data, response, num_models - 1)?);
        }
        Ok(models)
    }

    pub fn var_selection_by_permute<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        selection: Selection,
    ) -> Result<SelectedVariables> {
        let response = checked(data, response)?;
        warn_of_permutations(self.options, selection.num_permutations, selection.alpha)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let mut p = 0;
        check(unsafe { ffi::bart_count_features(table.as_ptr(), &o.options, &mut p) })?;
        let features = names_of_features(&table, &o)?;
        if features.len() != p as usize {
            return Err(Error::Failed("the engine counts the features of the data differently".into()));
        }
        let (mut local_cutoffs, mut global_se_cutoffs, mut global_max_cutoff) = (vec![0.0; features.len()], vec![0.0; features.len()], 0.0);
        let mut inclusion = vec![0.0; features.len()];
        let mut chosen = vec![0; 3 * features.len()];
        let s = selection;
        let (average, permutations) = (int("num_replicates", s.num_replicates)?, int("num_permutations", s.num_permutations)?);
        let trees = int("num_trees", s.num_trees)?;
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_select_variables_with_cutoffs(
                table.as_ptr(),
                response.y.as_ptr(),
                &o.options,
                average,
                permutations,
                trees,
                s.alpha,
                o.num_threads,
                progress,
                user,
                inclusion.as_mut_ptr(),
                chosen.as_mut_ptr(),
                local_cutoffs.as_mut_ptr(),
                &mut global_max_cutoff,
                global_se_cutoffs.as_mut_ptr(),
            )
        })?;
        let mut rules = chosen.chunks(features.len().max(1)).map(|rule| rule.iter().map(|&c| c != 0).collect::<Vec<bool>>());
        let mut next = || rules.next().unwrap_or_default();
        let (local, global_max, global_se) = (next(), next(), next());
        Ok(SelectedVariables { features, inclusion, local, global_max, global_se, local_cutoffs, global_max_cutoff, global_se_cutoffs })
    }
}

/// The names of the features that a model of this data would have
pub(crate) fn names_of_features(table: &RawTable<'_>, o: &RawOptions<'_>) -> Result<Vec<String>> {
    let mut size = 0;
    check(unsafe { ffi::bart_feature_names_of(table.as_ptr(), &o.options, std::ptr::null_mut(), &mut size) })?;
    let mut names = vec![0u8; size];
    check(unsafe { ffi::bart_feature_names_of(table.as_ptr(), &o.options, names.as_mut_ptr().cast(), &mut size) })?;
    // each name is followed by a zero byte
    Ok(names[..size].split(|&b| b == 0).filter(|name| !name.is_empty()).map(|name| String::from_utf8_lossy(name).into_owned()).collect())
}

/// The shares of the splits in several models of the same data, made by [`Options::investigate_var_importance`]
#[derive(Debug, Clone, PartialEq)]
pub struct ReplicateInclusion {
    pub features: Vec<String>,
    /// A row per model and a column per feature
    pub shares: Matrix<f64>,
}

impl ReplicateInclusion {
    /// The mean share of every feature
    pub fn mean(&self) -> Vec<f64> {
        // as R's investigate_var_importance(): the column means of the engine's reduction
        crate::reduce(&self.shares, crate::Over::Columns, true, false).unwrap_or_else(|_| vec![f64::NAN; self.shares.num_columns()])
    }
    /// The standard deviation of the shares of every feature; NaN with one model
    pub fn sd(&self) -> Vec<f64> {
        let n = self.shares.num_rows() as f64;
        let deviation = |(j, mean): (usize, f64)| (self.shares.column(j).iter().map(|v| (v - mean) * (v - mean)).sum::<f64>() / (n - 1.0)).sqrt();
        self.mean().into_iter().enumerate().map(deviation).collect()
    }
}

/// How often pairs of features interact in several models of the same data, made by [`Options::interaction_investigator`]. Only elements (i, j) with
/// i <= j are counted; the others are NaN.
#[derive(Debug, Clone, PartialEq)]
pub struct ReplicateInteractions {
    pub features: Vec<String>,
    pub num_replicates: usize,
    pub mean: Matrix<f64>,
    pub sd: Matrix<f64>,
}

/// The errors of models with several numbers of trees, made by [`Options::rmse_by_num_trees`]
#[derive(Debug, Clone, PartialEq)]
pub struct RmseByNumTrees {
    pub tree_counts: Vec<usize>,
    /// Whether the errors are those of the training data
    pub in_sample: bool,
    /// A row per replicate and a column per number of trees
    pub rmse: Matrix<f64>,
}

impl Options {
    /// The share of every feature among the splits (with [`CountType::Trees`]: among the uses by the trees) in `num_replicates` models of the data with `num_trees` trees
    /// each, which take the place of those of the options, as R's `investigate_var_importance()`, whose defaults are 5 and 20
    /// The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion
    /// per level (add them up for the column), and strong features take splits from the others. To ask whether a
    /// column matters, use `cov_importance_test`.
    pub fn investigate_var_importance<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, num_replicates: usize, num_trees: usize, count_type: CountType) -> Result<ReplicateInclusion> {
        self.run().investigate_var_importance(data, response, num_replicates, num_trees, count_type)
    }
    /// How often pairs of features interact, over `num_replicates` models of the data with `num_trees` trees each, which take the place of those of the options,
    /// as R's `interaction_investigator()`, whose defaults are 5 and 20
    pub fn interaction_investigator<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, num_replicates: usize, num_trees: usize) -> Result<ReplicateInteractions> {
        self.run().interaction_investigator(data, response, num_replicates, num_trees)
    }
    /// The RMSE of models with each of `num_trees` trees (regression): on the training data (`holdout_share` is `None`), or on that share of the rows,
    /// held out at random, as R's `rmse_by_num_trees()`, whose defaults are 5, 10, 20, 30, 40, 50, 100, 150 and 200 trees, 4 replicates and the share 0.3
    pub fn rmse_by_num_trees<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        num_trees: &[usize],
        num_replicates: usize,
        holdout_share: Option<f64>,
    ) -> Result<RmseByNumTrees> {
        self.run().rmse_by_num_trees(data, response, num_trees, num_replicates, holdout_share)
    }
}

impl Run<'_> {
    pub fn investigate_var_importance<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, num_replicates: usize, num_trees: usize, count_type: CountType) -> Result<ReplicateInclusion> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let options = self.options.clone().num_trees(num_trees);
        let o = RawOptions::new(&options, data, response.classes.is_some())?;
        let features = names_of_features(&table, &o)?;
        let replicates = int("num_replicates", num_replicates)?;
        let mut out = vec![0.0; num_replicates * features.len()];
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_replicate_inclusion(table.as_ptr(), response.y.as_ptr(), &o.options, replicates, count_type.flag(), o.num_threads, progress, user, out.as_mut_ptr())
        })?;
        Ok(ReplicateInclusion { shares: Matrix::from_columns(num_replicates, features.len(), out), features })
    }

    pub fn interaction_investigator<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, num_replicates: usize, num_trees: usize) -> Result<ReplicateInteractions> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let options = self.options.clone().num_trees(num_trees);
        let o = RawOptions::new(&options, data, response.classes.is_some())?;
        let features = names_of_features(&table, &o)?;
        let (replicates, p) = (int("num_replicates", num_replicates)?, features.len());
        let (mut mean, mut sd) = (vec![0.0; p * p], vec![0.0; p * p]);
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_replicate_interactions(table.as_ptr(), response.y.as_ptr(), &o.options, replicates, o.num_threads, progress, user, mean.as_mut_ptr(), sd.as_mut_ptr())
        })?;
        Ok(ReplicateInteractions { features, num_replicates, mean: Matrix::from_columns(p, p, mean), sd: Matrix::from_columns(p, p, sd) })
    }

    pub fn rmse_by_num_trees<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        num_trees: &[usize],
        num_replicates: usize,
        holdout_share: Option<f64>,
    ) -> Result<RmseByNumTrees> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let sizes = num_trees.iter().map(|&t| int("num_trees", t)).collect::<Result<Vec<i32>>>()?;
        let replicates = int("num_replicates", num_replicates)?;
        if replicates < 1 || sizes.is_empty() {
            return invalid("there must be a number of trees and a replicate");
        }
        let mut out = vec![0.0; num_replicates * sizes.len()];
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_rmse_by_num_trees(
                table.as_ptr(),
                response.y.as_ptr(),
                &o.options,
                sizes.as_ptr(),
                sizes.len() as i32,
                replicates,
                holdout_share.is_none().into(),
                holdout_share.unwrap_or(0.2),
                o.num_threads,
                progress,
                user,
                out.as_mut_ptr(),
            )
        })?;
        Ok(RmseByNumTrees { tree_counts: num_trees.to_vec(), in_sample: holdout_share.is_none(), rmse: Matrix::from_columns(num_replicates, sizes.len(), out) })
    }
}
