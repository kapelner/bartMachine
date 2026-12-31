//! Multiclass classification (bartMachine 2.3.0): a response of three or more classes, as R's `bartMachine()` with a factor of more than two
//! levels

use crate::engine::{all_threads, check, int, say, text, warn, with_progress, RawTable};
use crate::error::{invalid, Error, Result};
use crate::model::{bytes_of, some_text, text_of};
use crate::options::RawOptions;
use crate::wrappers::{Kind, NamedArray, Results};
use crate::plot::Figure;
use crate::{AnyModel, CountType, Matrix, Options, PermutationTest, Run, Table, TrainingColumn};
use bartmachine_sys as ffi;
use std::collections::BTreeSet;
use std::ffi::CString;
use std::path::Path;
use std::ptr::NonNull;
use std::sync::Arc;

/// How a multiclass model is built
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum MulticlassMethod {
    /// K - 1 binary probit models, one class after the other
    Sequential,
    /// The multinomial probit with independent utilities (R's default)
    ProbitIndependent,
    /// The multinomial probit with correlated utilities and their covariance
    Probit,
    /// Multinomial logistic regression (Murray 2021), without `sample_k(true)`, `num_warm_start` and `dispersed_starts`
    Logit,
}

impl MulticlassMethod {
    fn from_code(code: i32) -> MulticlassMethod {
        match code {
            ffi::BART_MULTICLASS_SEQUENTIAL => MulticlassMethod::Sequential,
            ffi::BART_MULTICLASS_PROBIT => MulticlassMethod::Probit,
            ffi::BART_MULTICLASS_LOGIT => MulticlassMethod::Logit,
            _ => MulticlassMethod::ProbitIndependent,
        }
    }
    fn code(self) -> i32 {
        match self {
            MulticlassMethod::Sequential => ffi::BART_MULTICLASS_SEQUENTIAL,
            MulticlassMethod::ProbitIndependent => ffi::BART_MULTICLASS_PROBIT_INDEPENDENT,
            MulticlassMethod::Probit => ffi::BART_MULTICLASS_PROBIT,
            MulticlassMethod::Logit => ffi::BART_MULTICLASS_LOGIT,
        }
    }
}

/// The settings of multiclass classification, besides those of [`Options`]. The defaults are the engine's.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct MulticlassOptions {
    pub multiclass_method: MulticlassMethod,
    /// Sequential: the classes in the order of the binary models (all of them, or all but the last); `None`: their sorted order
    pub class_order: Option<Vec<String>>,
    /// Probit: the class whose utility is 0; `None`: the last
    pub reference_class: Option<String>,
    /// Probit: the prior of the covariance
    pub gamma_variance: f64,
    /// Probit: the prior of the covariance; `None` for the engine's defaults
    pub phi_df: Option<f64>,
    pub phi_scale: Option<f64>,
    /// Probit: the normal vectors of the simulated probabilities of predictions
    pub num_mc: usize,
}

fn raw_default() -> ffi::bart_multiclass_options {
    // SAFETY: numbers and pointers, for which zero is a value
    let mut m: ffi::bart_multiclass_options = unsafe { std::mem::zeroed() };
    unsafe { ffi::bart_multiclass_options_default(&mut m, std::mem::size_of::<ffi::bart_multiclass_options>()) };
    m
}

impl Default for MulticlassOptions {
    fn default() -> Self {
        let m = raw_default();
        MulticlassOptions {
            multiclass_method: MulticlassMethod::from_code(m.method),
            class_order: None,
            reference_class: None,
            gamma_variance: m.gamma_variance,
            phi_df: Some(m.phi_df).filter(|v| !v.is_nan()),
            phi_scale: Some(m.phi_scale).filter(|v| !v.is_nan()),
            num_mc: m.num_mc.max(0) as usize,
        }
    }
}

impl MulticlassOptions {
    /// The defaults of the engine
    pub fn new() -> Self {
        MulticlassOptions::default()
    }
    #[must_use]
    pub fn multiclass_method(mut self, method: MulticlassMethod) -> Self {
        self.multiclass_method = method;
        self
    }
    #[must_use]
    pub fn class_order<S: AsRef<str>>(mut self, order: &[S]) -> Self {
        self.class_order = Some(order.iter().map(|s| s.as_ref().to_string()).collect());
        self
    }
    #[must_use]
    pub fn reference_class(mut self, class: &str) -> Self {
        self.reference_class = Some(class.to_string());
        self
    }
    #[must_use]
    pub fn gamma_variance(mut self, v: f64) -> Self {
        self.gamma_variance = v;
        self
    }
    #[must_use]
    pub fn phi_df(mut self, v: f64) -> Self {
        self.phi_df = Some(v);
        self
    }
    #[must_use]
    pub fn phi_scale(mut self, v: f64) -> Self {
        self.phi_scale = Some(v);
        self
    }
    #[must_use]
    pub fn num_mc(mut self, n: usize) -> Self {
        self.num_mc = n;
        self
    }
}

/// The classes of a response: the different labels sorted by their bytes, and the code of every row
fn coded<S: AsRef<str>>(labels: &[S]) -> (Vec<String>, Vec<i32>) {
    let classes: Vec<String> = labels.iter().map(|l| l.as_ref().to_string()).collect::<BTreeSet<_>>().into_iter().collect();
    let codes = labels.iter().map(|l| classes.iter().position(|c| c == l.as_ref()).unwrap() as i32).collect();
    (classes, codes)
}

/// The classes of a response as C takes them
pub(crate) struct RawClasses {
    pub classes: Vec<String>,
    pub codes: Vec<i32>,
    _names: Vec<CString>,
    pointers: Vec<*const std::ffi::c_char>,
}

impl RawClasses {
    pub fn new<S: AsRef<str>>(data: &Table<'_>, labels: &[S]) -> Result<Self> {
        if labels.len() != data.num_rows() {
            return invalid(format!("the response has {} rows and the data have {}", labels.len(), data.num_rows()));
        }
        let (classes, codes) = coded(labels);
        let names = classes
            .iter()
            .map(|c| CString::new(c.as_str()).map_err(|_| Error::Invalid(format!("the class {c:?} has a zero byte"))))
            .collect::<Result<Vec<_>>>()?;
        let pointers = names.iter().map(|n| n.as_ptr()).collect();
        int("the number of classes", classes.len())?;
        Ok(RawClasses { classes, codes, _names: names, pointers })
    }
    pub fn names(&self) -> *const *const std::ffi::c_char {
        self.pointers.as_ptr()
    }
    pub fn count(&self) -> i32 {
        self.classes.len() as i32 // new() has checked that it fits
    }
}

/// The options of C with the order they point to
pub(crate) struct RawMulticlassOptions {
    pub options: ffi::bart_multiclass_options,
    _order: Vec<i32>,
}

impl RawMulticlassOptions {
    pub fn new(multiclass: &MulticlassOptions, classes: &[String]) -> Result<Self> {
        let mut m = raw_default();
        m.method = multiclass.multiclass_method.code();
        let order = match &multiclass.class_order {
            Some(order) => order.iter().map(|c| code_of(classes, c)).collect::<Result<Vec<i32>>>()?,
            None => Vec::new(),
        };
        if multiclass.class_order.is_some() {
            static NONE: i32 = 0; // an empty order is an order of the wrong length, not none
            m.class_order = if order.is_empty() { &NONE } else { order.as_ptr() };
            m.num_class_order = int("the length of class_order", order.len())?;
        }
        if let Some(reference) = &multiclass.reference_class {
            m.reference_class = code_of(classes, reference)?;
        }
        m.gamma_variance = multiclass.gamma_variance;
        if let Some(v) = multiclass.phi_df {
            m.phi_df = v;
        }
        if let Some(v) = multiclass.phi_scale {
            m.phi_scale = v;
        }
        m.num_mc = int("num_mc", multiclass.num_mc)?;
        Ok(RawMulticlassOptions { options: m, _order: order })
    }
}

/// The arguments that all functions of the engine for a multiclass model share
pub(crate) struct RawMulticlassCall<'a> {
    pub table: RawTable<'a>,
    pub classes: RawClasses,
    pub options: RawOptions<'a>,
    pub multiclass: RawMulticlassOptions,
}

impl<'a> RawMulticlassCall<'a> {
    pub fn new<S: AsRef<str>>(options: &'a Options, data: &'a Table<'_>, labels: &[S], multiclass: &MulticlassOptions) -> Result<Self> {
        options.refuse_illustrations("models of three or more classes")?;
        let classes = RawClasses::new(data, labels)?;
        Ok(RawMulticlassCall {
            table: RawTable::new(data)?,
            options: RawOptions::new(options, data, false)?,
            multiclass: RawMulticlassOptions::new(multiclass, &classes.classes)?,
            classes,
        })
    }
    /// What R prints before the sampler starts
    pub fn messages(&self) -> Result<String> {
        text_of(|buffer, size| unsafe { ffi::bart_multiclass_fit_messages(self.classes.count(), &self.multiclass.options, buffer, size) })
    }
}

fn code_of(classes: &[String], label: &str) -> Result<i32> {
    match classes.iter().position(|c| c == label) {
        Some(k) => Ok(k as i32),
        None => invalid(format!("there is no class \"{label}\"")),
    }
}

impl Options {
    /// A model of a response of three or more classes (any labels; their codes follow the order of their bytes)
    pub fn bart_machine_multiclass<S: AsRef<str>>(&self, data: &Table<'_>, labels: &[S], multiclass: &MulticlassOptions) -> Result<MulticlassModel> {
        self.run().bart_machine_multiclass(data, labels, multiclass)
    }

    /// A model of class labels, as R's `bartMachine()` makes one: a classification [`Model`](crate::Model) for two classes, a
    /// [`MulticlassModel`] with the default [`MulticlassOptions`] for more
    pub fn bart_machine_classes<S: AsRef<str>>(&self, data: &Table<'_>, labels: &[S]) -> Result<AnyModel> {
        let different: BTreeSet<&str> = labels.iter().map(AsRef::as_ref).collect();
        if different.len() > 2 {
            return Ok(AnyModel::Multiclass(self.bart_machine_multiclass(data, labels, &MulticlassOptions::new())?));
        }
        Ok(AnyModel::Plain(self.bart_machine(data, crate::Response::classes(labels)?)?))
    }

    /// [`cov_importance_test`](Options::cov_importance_test) for a response of three or more classes (R's `cov_importance_test()` of a multiclass model): the fits
    /// are in-sample multiclass Brier scores, so the smaller the better. R has no early stop here. The sequential method reports its progress only at the end.
    pub fn cov_importance_test_multiclass<S: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
        covariates: &[&str],
        num_permutations: usize,
    ) -> Result<PermutationTest> {
        self.run().cov_importance_test_multiclass(data, labels, multiclass, covariates, num_permutations)
    }
}

impl Run<'_> {
    pub fn bart_machine_multiclass<S: AsRef<str>>(&mut self, data: &Table<'_>, labels: &[S], multiclass: &MulticlassOptions) -> Result<MulticlassModel> {
        let raw = RawMulticlassCall::new(self.options, data, labels, multiclass)?;
        if self.options.verbose {
            say(&raw.messages()?);
        }
        let RawMulticlassCall { table, classes, options: o, multiclass: m } = &raw;
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_multiclass(
                table.as_ptr(),
                classes.codes.as_ptr(),
                classes.names(),
                classes.count(),
                &o.options,
                &m.options,
                o.num_threads,
                progress,
                user,
                &mut model,
            )
        })?;
        MulticlassModel::fitted(model, self.options)
    }

    pub fn cov_importance_test_multiclass<S: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
        covariates: &[&str],
        num_permutations: usize,
    ) -> Result<PermutationTest> {
        let classes = RawClasses::new(data, labels)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, false)?;
        let m = RawMulticlassOptions::new(multiclass, &classes.classes)?;
        let columns = covariates.iter().map(|name| data.position(name)).collect::<Result<Vec<i32>>>()?;
        let n = int("num_permutations", num_permutations)?;
        let mut test = PermutationTest { fit: 0.0, permuted_fits: vec![0.0; num_permutations], p_value: 0.0 };
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_multiclass_permutation_test(
                table.as_ptr(),
                classes.codes.as_ptr(),
                classes.names(),
                classes.count(),
                &o.options,
                &m.options,
                columns.as_ptr(),
                columns.len() as i32,
                n,
                o.num_threads,
                progress,
                user,
                &mut test.fit,
                test.permuted_fits.as_mut_ptr(),
                &mut test.p_value,
            )
        })?;
        Ok(test)
    }
}

/// What [`MulticlassModel::pd_plot`] gives
#[derive(Debug)]
pub struct MulticlassPartialDependence {
    /// Those that the feature was set to
    pub values: Vec<f64>,
    /// The average probabilities over the rows: dimensions values x draws x classes, the value fastest
    pub averages: NamedArray,
    /// R's plot of them, a panel per class, if it was asked for
    pub figure: Option<Figure>,
}

/// The predictions for data whose classes are known, and their errors: what [`MulticlassModel::bart_predict_for_test_data`] gives
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct MulticlassTestPredictions {
    /// The predicted classes
    pub y_hat: Vec<String>,
    /// Their probabilities: a row per row of the data, a column per class
    pub p_hat: Matrix<f64>,
    /// Those that [`MulticlassModel::errors`] gives: `counts`, `misclassified`, `brier`, `log_loss`
    pub errors: Results,
}

/// How much the forests of a multiclass model use every feature, of [`MulticlassModel::investigate_var_importance`]
#[derive(Debug, Clone, PartialEq)]
pub struct MulticlassImportance {
    /// In the order of [`MulticlassModel::feature_names`]
    pub features: Vec<String>,
    /// The average share of every feature over the forests, by which R sorts them
    pub mean: Vec<f64>,
    /// The class of every forest; of the sequential method followed by " vs later"
    pub forests: Vec<String>,
    /// The share of every feature: a row per forest, a column per feature
    pub by_forest: Matrix<f64>,
}

/// The engine's model, which the diagnostics of a [`MulticlassModel`] also keep, as their text needs it
pub(crate) struct RawMulticlass(NonNull<ffi::bart_multiclass>);

// SAFETY: as for Model
unsafe impl Send for RawMulticlass {}
unsafe impl Sync for RawMulticlass {}

impl Drop for RawMulticlass {
    fn drop(&mut self) {
        unsafe { ffi::bart_multiclass_free(self.0.as_ptr()) }
    }
}

impl RawMulticlass {
    pub fn as_ptr(&self) -> *const ffi::bart_multiclass {
        self.0.as_ptr()
    }
}

/// A multiclass model. The file holds its class labels, so a loaded model has them. Several threads can use it at once; it is freed when it is
/// dropped.
pub struct MulticlassModel {
    pointer: Arc<RawMulticlass>,
    num_threads: usize,
    verbose: bool,
}

impl std::fmt::Debug for MulticlassModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MulticlassModel").field("method", &self.method()).field("classes", &self.class_labels()).finish_non_exhaustive()
    }
}

impl MulticlassModel {
    pub(crate) fn from_raw(pointer: *mut ffi::bart_multiclass, num_threads: usize) -> Result<Self> {
        match NonNull::new(pointer) {
            Some(pointer) => Ok(MulticlassModel { pointer: Arc::new(RawMulticlass(pointer)), num_threads, verbose: false }),
            None => Err(Error::Failed("the engine gave no model".into())),
        }
    }
    /// One that was just built, with the settings that a model keeps
    pub(crate) fn fitted(pointer: *mut ffi::bart_multiclass, options: &Options) -> Result<Self> {
        let mut model = MulticlassModel::from_raw(pointer, options.num_threads)?;
        model.verbose = options.verbose;
        Ok(model)
    }
    pub(crate) fn raw(&self) -> *const ffi::bart_multiclass {
        self.pointer.as_ptr()
    }
    pub(crate) fn shared(&self) -> Arc<RawMulticlass> {
        self.pointer.clone()
    }

    /// Writes the model (version 3 of the model file, with the class labels), which R's `bart_machine_load()` reads too
    pub fn bart_machine_save(&self, path: impl AsRef<Path>) -> Result<()> {
        Ok(std::fs::write(path, self.to_bytes()?)?)
    }
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        bytes_of(|buffer, size| unsafe { ffi::bart_multiclass_serialize(self.raw(), buffer, size) })
    }
    pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
        let mut model = std::ptr::null_mut();
        check(unsafe { ffi::bart_multiclass_deserialize(bytes.as_ptr(), bytes.len(), &mut model) })?;
        MulticlassModel::from_raw(model, all_threads())
    }

    pub fn kind(&self) -> Kind {
        match self.method() {
            MulticlassMethod::Sequential => Kind::MulticlassSequential,
            MulticlassMethod::ProbitIndependent => Kind::MulticlassProbitIndependent,
            MulticlassMethod::Probit => Kind::MulticlassProbit,
            MulticlassMethod::Logit => Kind::MulticlassLogit,
        }
    }
    pub fn method(&self) -> MulticlassMethod {
        MulticlassMethod::from_code(unsafe { ffi::bart_multiclass_method(self.raw()) })
    }
    /// The class labels, sorted by their bytes; the columns of the probabilities are in this order
    pub fn class_labels(&self) -> Vec<String> {
        let m = self.raw();
        unsafe { (0..ffi::bart_multiclass_num_classes(m)).map(|k| text(ffi::bart_multiclass_class_label(m, k))).collect() }
    }
    pub fn num_classes(&self) -> usize {
        unsafe { ffi::bart_multiclass_num_classes(self.raw()).max(0) as usize }
    }
    pub fn num_samples(&self) -> usize {
        unsafe { ffi::bart_multiclass_num_samples(self.raw()).max(0) as usize }
    }
    /// The trees of every forest
    pub fn num_trees(&self) -> usize {
        unsafe { ffi::bart_multiclass_num_trees(self.raw()).max(0) as usize }
    }
    /// The class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the utilities and
    /// then the reference class
    pub fn class_order(&self) -> Vec<String> {
        let labels = self.class_labels();
        let mut out = vec![0; labels.len()];
        let n = unsafe { ffi::bart_multiclass_class_order(self.raw(), out.as_mut_ptr()) }.max(0) as usize;
        out.into_iter().take(n).filter_map(|k| labels.get(k as usize).cloned()).collect()
    }
    /// Probit: the class whose utility is 0
    pub fn reference_class(&self) -> Option<String> {
        let k = unsafe { ffi::bart_multiclass_reference_class(self.raw()) };
        usize::try_from(k).ok().and_then(|k| self.class_labels().get(k).cloned())
    }
    pub fn training_columns(&self) -> Vec<TrainingColumn> {
        let m = self.raw();
        unsafe {
            (0..ffi::bart_multiclass_num_columns(m))
                .map(|j| TrainingColumn {
                    name: text(ffi::bart_multiclass_column_name(m, j)),
                    levels: (0..ffi::bart_multiclass_column_num_levels(m, j)).map(|l| text(ffi::bart_multiclass_column_level(m, j, l))).collect(),
                })
                .collect()
        }
    }
    pub fn feature_names(&self) -> Vec<String> {
        let m = self.raw();
        unsafe { (0..ffi::bart_multiclass_num_features(m)).map(|j| text(ffi::bart_multiclass_feature_name(m, j))).collect() }
    }
    pub fn num_threads(&self) -> usize {
        self.num_threads
    }
    pub fn set_num_threads(&mut self, num_threads: usize) {
        self.num_threads = num_threads;
    }
    /// Whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are ignored
    /// ([`new_data_warning`](MulticlassModel::new_data_warning)): first as in the options, off for a loaded model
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
        some_text(|buffer, size| unsafe { ffi::bart_multiclass_new_data_warning(self.raw(), table.as_ptr(), buffer, size) })
    }
    fn warn_of(&self, data: &Table<'_>) -> Result<()> {
        if self.verbose {
            warn(self.new_data_warning(data)?);
        }
        Ok(())
    }

    /// The posterior mean of every class probability: a row per row of `data`, a column per class (in the order of
    /// [`class_labels`](MulticlassModel::class_labels))
    pub fn predict(&self, data: &Table<'_>) -> Result<Matrix<f64>> {
        self.warn_of(data)?;
        let t = RawTable::new(data)?;
        let (n, k) = (data.num_rows(), self.num_classes());
        let mut mean = vec![0.0; n * k];
        check(unsafe { ffi::bart_multiclass_probabilities(self.raw(), t.as_ptr(), int("num_threads", self.num_threads)?, mean.as_mut_ptr(), std::ptr::null_mut()) })?;
        Ok(Matrix::from_columns(n, k, mean))
    }
    /// Every posterior draw of the class probabilities: dimensions rows x draws x classes, the row fastest
    pub fn bart_machine_get_posterior(&self, data: &Table<'_>) -> Result<NamedArray> {
        self.warn_of(data)?;
        let t = RawTable::new(data)?;
        let (n, s, k) = (data.num_rows(), self.num_samples(), self.num_classes());
        let mut draws = vec![0.0; n * s * k];
        check(unsafe { ffi::bart_multiclass_probabilities(self.raw(), t.as_ptr(), int("num_threads", self.num_threads)?, std::ptr::null_mut(), draws.as_mut_ptr()) })?;
        Ok(NamedArray { name: "draws".into(), dims: vec![n, s, k], values: draws })
    }
    /// The central intervals of every class probability: dimensions rows x 2 (lower, upper) x classes
    pub fn calc_credible_intervals(&self, data: &Table<'_>, conf_level: f64) -> Result<NamedArray> {
        self.warn_of(data)?;
        let t = RawTable::new(data)?;
        let (n, k) = (data.num_rows(), self.num_classes());
        let mut out = vec![0.0; n * 2 * k];
        check(unsafe { ffi::bart_multiclass_credible_intervals(self.raw(), t.as_ptr(), conf_level, int("num_threads", self.num_threads)?, out.as_mut_ptr()) })?;
        Ok(NamedArray { name: "credible_intervals".into(), dims: vec![n, 2, k], values: out })
    }
    /// The class of every row with the largest probability
    pub fn predict_class(&self, data: &Table<'_>) -> Result<Vec<String>> {
        Ok(self.most_probable(&self.predict(data)?))
    }
    fn most_probable(&self, p: &Matrix<f64>) -> Vec<String> {
        let labels = self.class_labels();
        (0..p.num_rows())
            .map(|i| {
                let row: Vec<f64> = p.row(i).copied().collect();
                let best = (0..row.len()).fold(0, |b, k| if row[k] > row[b] { k } else { b });
                labels[best].clone()
            })
            .collect()
    }
    /// R's `bart_predict_for_test_data()`: predicts at the rows of `new_data`, compares with their classes `new_y` and gives both
    pub fn bart_predict_for_test_data<S: AsRef<str>>(&self, new_data: &Table<'_>, new_y: &[S]) -> Result<MulticlassTestPredictions> {
        if new_y.len() != new_data.num_rows() {
            return invalid(format!("new_y has {} rows and the data have {}", new_y.len(), new_data.num_rows()));
        }
        let p_hat = self.predict(new_data)?;
        let errors = self.errors(new_y, &p_hat)?;
        Ok(MulticlassTestPredictions { y_hat: self.most_probable(&p_hat), p_hat, errors })
    }
    /// R's `summary()` (and `print()`) of the model, line for line: the method, the order of the classes or the reference class and the mean
    /// covariance of the utilities, the size of the training data, the build and the in-sample confusion matrix. A loaded model, as in R, has no
    /// in-sample information.
    pub fn summary(&self) -> Result<String> {
        text_of(|buffer, size| unsafe { ffi::bart_multiclass_summary(self.raw(), buffer, size) })
    }
    /// R's `pd_plot()`: the averages over the rows of `data` of the class probabilities when the feature `j` (one of
    /// [`feature_names`](MulticlassModel::feature_names)) has each of `values`. `plot` also draws them, with credible intervals of the probability `conf_level`,
    /// as R does.
    pub fn pd_plot(&self, data: &Table<'_>, j: &str, values: &[f64], conf_level: f64, plot: bool) -> Result<MulticlassPartialDependence> {
        let averages = self.partial_dependence(data, j, values)?;
        let figure = match plot {
            true => Some(crate::plot::multiclass_partial_dependence(values, &averages, &self.class_labels(), conf_level, j)?),
            false => None,
        };
        Ok(MulticlassPartialDependence { values: values.to_vec(), averages, figure })
    }
    fn partial_dependence(&self, data: &Table<'_>, feature: &str, values: &[f64]) -> Result<NamedArray> {
        let Some(j) = self.feature_names().iter().position(|name| name == feature) else {
            return invalid(format!("the model has no feature \"{feature}\""));
        };
        let t = RawTable::new(data)?;
        let dims = vec![values.len(), self.num_samples(), self.num_classes()];
        let mut out = vec![0.0; dims.iter().product()];
        let (n, threads) = (int("the number of values", values.len())?, int("num_threads", self.num_threads)?);
        check(unsafe { ffi::bart_multiclass_partial_dependence(self.raw(), t.as_ptr(), j as i32, values.as_ptr(), n, threads, out.as_mut_ptr()) })?;
        Ok(NamedArray { name: "partial_dependence".into(), dims, values: out })
    }
    /// The share of every feature among the splits of every forest, or with [`CountType::Trees`] among the uses by its trees (R's `investigate_var_importance()` of a
    /// multiclass model, which fits no other models). A loaded model has it too.
    pub fn investigate_var_importance(&self, count_type: CountType) -> Result<MulticlassImportance> {
        let mut out = std::ptr::null_mut();
        check(unsafe { ffi::bart_multiclass_inclusion(self.raw(), count_type.flag(), &mut out) })?;
        let r = Results::take_raw(out);
        let labels = self.class_labels();
        let later = if self.method() == MulticlassMethod::Sequential { " vs later" } else { "" };
        Ok(MulticlassImportance {
            features: self.feature_names(),
            mean: r["mean"].values.clone(),
            forests: r["forest_class"].values.iter().map(|&k| format!("{}{later}", labels[k as usize])).collect(),
            by_forest: r["by_forest"].to_matrix(),
        })
    }
    /// What fitting gives (none after loading): `p_hat_train`, `counts`, `misclassified`, `brier`, `log_loss`, the numbers of leaves and, for the
    /// probit, `sigma22`
    pub fn fit_results(&self) -> Result<Results> {
        let mut out = std::ptr::null_mut();
        check(unsafe { ffi::bart_multiclass_fit_results(self.raw(), &mut out) })?;
        Ok(Results::take_raw(out))
    }
    /// The errors of class probabilities (a row per row, a column per class) for the classes `labels`: `counts`, `misclassified`, `brier`,
    /// `log_loss`
    pub fn errors<S: AsRef<str>>(&self, labels: &[S], probabilities: &Matrix<f64>) -> Result<Results> {
        let classes = self.class_labels();
        if probabilities.num_rows() != labels.len() || probabilities.num_columns() != classes.len() {
            return invalid("the probabilities must have a row per label and a column per class");
        }
        let codes = labels.iter().map(|l| code_of(&classes, l.as_ref())).collect::<Result<Vec<i32>>>()?;
        let mut out = std::ptr::null_mut();
        check(unsafe {
            ffi::bart_multiclass_errors(codes.as_ptr(), probabilities.as_slice().as_ptr(), int("the number of rows", labels.len())?, classes.len() as i32, &mut out)
        })?;
        Ok(Results::take_raw(out))
    }
    /// Probit: the covariance of the utilities of every kept sample, dimensions D x D x draws (D = classes - 1), in the order of
    /// [`class_order`](MulticlassModel::class_order)
    pub fn covariances(&self) -> Result<NamedArray> {
        let d = self.num_classes().saturating_sub(1);
        let s = self.num_samples();
        let mut out = vec![0.0; d * d * s];
        check(unsafe { ffi::bart_multiclass_covariances(self.raw(), out.as_mut_ptr()) })?;
        Ok(NamedArray { name: "covariances".into(), dims: vec![d, d, s], values: out })
    }
}
