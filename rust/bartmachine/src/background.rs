//! Models that are built in the background: R's `wait = FALSE` of every function that builds a model, `bart_machine_progress()`, `bart_machine_watch()`,
//! `bart_machine_stop()` and `bart_machine_wait()`

use crate::engine::{check, say, text, RawTable};
use crate::error::{invalid, Error, Result};
use crate::extended::{say_extended, ExtendedOptions, Names, RawBcf, RawExtendedOptions};
use crate::model::text_of;
use crate::multiclass::RawMulticlassCall;
use crate::options::RawOptions;
use crate::ordinal::RawOrdinal;
use crate::run::checked;
use crate::tuning::{another_kind, RawCvOptions, MAY_BE_EXTENDED, MAY_BE_PLAIN};
use crate::wrappers::{check_causal, check_count, check_events, check_hurdle, Histories, RawResults, RawWrapperCall};
use crate::{
    AnyModel, BcfModel, BcfOptions, CvFit, CvOptions, ExtendedModel, Figure, Kind, Model, MulticlassModel, MulticlassOptions, Options, Response, ResponseTransform, Table, WrapperModel,
    WrapperOptions,
};
use bartmachine_sys as ffi;
use std::collections::BTreeSet;
use std::ops::ControlFlow;
use std::ptr::NonNull;
use std::sync::atomic::{AtomicBool, Ordering};

/// The numbers of a [`BuildConvergence`], a value per quantity: R's `diagnostics`
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BuildDiagnostics {
    /// `"f(x)"`, the largest R-hat and the smallest effective sizes of some training rows, and, if the model has a single one, `"sigma^2"`
    pub quantity: Vec<String>,
    /// NaN, as in the others: not known
    pub rhat: Vec<f64>,
    pub ess_bulk: Vec<f64>,
    pub ess_tail: Vec<f64>,
}

/// The convergence of the draws after the burn-in so far, the same number from every chain
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BuildConvergence {
    pub diagnostics: BuildDiagnostics,
    /// The training rows that `"f(x)"` is of
    pub num_rows: usize,
    pub num_chains: usize,
    pub num_draws_per_chain: usize,
    /// If more than 1, only 1 of every so many of these draws was used
    pub every: usize,
    /// Why there are no numbers; `None` if there are
    pub reason: Option<String>,
}

/// How far a [`BartMachineBuild`] is: what R's `bart_machine_progress()` returns
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BuildProgress {
    /// How many iterations each chain has done, burn-in included. With several [`models`](BuildProgress#structfield.models) those of all chains for the first model, then
    /// those for the second one, ...
    pub iterations: Vec<usize>,
    /// How many each will do; with several models the sum of
    /// [`num_iterations_by_model`](BuildProgress#structfield.num_iterations_by_model)
    pub num_iterations: usize,
    /// The same for every model: one number unless there are several models
    pub num_iterations_by_model: Vec<usize>,
    /// The names of the models that belong together, if there are several: propensity scores and outcome, the types of event, the two parts of a hurdle model, or the binary
    /// models of [`MulticlassMethod::Sequential`](crate::MulticlassMethod::Sequential)
    pub models: Option<Vec<String>>,
    /// Of a cross-validation, about the share of it that is done. `iterations` and `num_samples_completed` are those of the model after it
    pub cross_validated: Option<f64>,
    /// The draws after the burn-in so far, of all chains; with several models those that all of them have, and for causal effects those of the outcome model
    pub num_samples_completed: usize,
    /// The draws that were asked for
    pub num_samples: usize,
    /// The share of the iterations that is done; with several models or a cross-validation, about the share of all the work
    pub progress: f64,
    /// Whether nothing runs any more
    pub done: bool,
    /// Whether [`bart_machine_stop`](BartMachineBuild::bart_machine_stop) ended the build
    pub stopped: bool,
    /// Whether it ended by an error, which [`bart_machine_wait`](BartMachineBuild::bart_machine_wait) gives
    pub failed: bool,
    pub time_elapsed_in_min: f64,
    /// In minutes; `None` before the first iteration, after a stop and when done
    pub time_remaining_estimate: Option<f64>,
    /// Only of the models of [`bart_machine_no_wait`](Options::bart_machine_no_wait), [`bart_machine_extended_no_wait`](Options::bart_machine_extended_no_wait) and
    /// [`bart_machine_ordinal_no_wait`](Options::bart_machine_ordinal_no_wait), and if it was asked for
    pub convergence: Option<BuildConvergence>,
    /// That of the mean prediction, as a share of the variance of the response; `None` where it is not known, for the kinds without `convergence` and for ordinal models. It
    /// falls as chains or draws are added and is no sign of convergence
    pub sampling_error: Option<f64>,
}

/// The draws so far, with an element for every iteration of every chain, the burn-in included, chain after chain: R's data frame `draws`
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BuildDraws {
    /// From 1
    pub chain: Vec<usize>,
    /// From 0, the start of the chain
    pub iteration: Vec<usize>,
    /// sigma^2; `None` if the model has no single one
    pub sigsq: Option<Vec<f64>>,
    /// Of all trees
    pub num_leaves: Vec<usize>,
}

/// What [`bart_machine_watch`](BartMachineBuild::bart_machine_watch) shows of a build
#[derive(Debug)]
#[non_exhaustive]
pub struct WatchedProgress {
    /// What [`bart_machine_progress`](BartMachineBuild::bart_machine_progress) gives, at the time of the plot
    pub progress: BuildProgress,
    pub draws: BuildDraws,
    /// The plot of the draws; `None` before the first iteration
    pub figure: Option<Figure>,
}

type Complete<M> = Box<dyn Fn(*const ffi::bart_build, bool) -> Result<M> + Send + Sync>;

/// The build of the engine, given up and freed when it is dropped, which does not wait for its thread
struct RawBuild(NonNull<ffi::bart_build>);

// SAFETY: bart.h: "A build may be used by several threads at once", and only Drop, which owns it, frees it
unsafe impl Send for RawBuild {}
unsafe impl Sync for RawBuild {}

impl Drop for RawBuild {
    fn drop(&mut self) {
        unsafe { ffi::bart_build_free(self.0.as_ptr()) }
    }
}

/// A model that a thread of the engine is building (R's `wait = FALSE`), made by the functions of [`Options`] that end in `_no_wait`. `M` is what the function without
/// `_no_wait` returns: a [`Model`], [`ExtendedModel`], [`MulticlassModel`], [`WrapperModel`], [`BcfModel`] or, of a cross-validation, a [`CvFit`]. The engine has a copy of the
/// data. Dropping it gives the build up, at once.
///
/// ```
/// use bartmachine::{Options, Table};
/// let x: Vec<f64> = (0..100).map(f64::from).collect();
/// let table = Table::new().numbers("x", &x)?;
/// let options = Options::new().num_trees(10).num_samples(1_000_000).num_chains(1).seed(1);
/// let build = options.bart_machine_no_wait(&table, &x)?;
/// while build.bart_machine_progress_with(false)?.num_samples_completed < 100 { // false: without the convergence, which takes time
///     std::thread::sleep(std::time::Duration::from_millis(10));
/// }
/// build.bart_machine_stop()?; // enough: use the draws that there are
/// let model = build.bart_machine_wait()?;
/// assert!(model.num_samples() >= 100);
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub struct BartMachineBuild<M> {
    raw: RawBuild,
    verbose: bool,
    complete: Complete<M>, // told whether it is the first time
    completed: AtomicBool,
}

impl<M> std::fmt::Debug for BartMachineBuild<M> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("BartMachineBuild")
    }
}

/// What R prints of it: how far it is, with the convergence so far
impl<M> std::fmt::Display for BartMachineBuild<M> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let text = self.raw_progress(true).and_then(|r| build_text(&r, true)).map_err(|_| std::fmt::Error)?;
        f.write_str(text.trim_end())
    }
}

fn build_text(progress: &RawResults, whole: bool) -> Result<String> {
    text_of(|buffer, size| unsafe { ffi::bart_build_text(progress.as_ptr(), whole.into(), buffer, size) })
}

impl<M> BartMachineBuild<M> {
    /// `call`: a function of the engine that starts a build; `complete`: makes the model of a build that is done
    fn start(
        options: &Options,
        call: impl FnOnce(*mut *mut ffi::bart_build) -> ffi::bart_status,
        complete: impl Fn(*const ffi::bart_build, bool) -> Result<M> + Send + Sync + 'static,
    ) -> Result<Self> {
        let mut build = std::ptr::null_mut();
        check(call(&mut build))?;
        match NonNull::new(build) {
            Some(build) => Ok(BartMachineBuild { raw: RawBuild(build), verbose: options.verbose, complete: Box::new(complete), completed: AtomicBool::new(false) }),
            None => Err(Error::Failed("the engine gave no build".into())),
        }
    }

    /// The same build, whose model is made into another type
    fn map<N: 'static>(self, f: fn(M) -> Result<N>) -> BartMachineBuild<N>
    where
        M: 'static,
    {
        let complete = self.complete;
        BartMachineBuild { raw: self.raw, verbose: self.verbose, complete: Box::new(move |build, first| f(complete(build, first)?)), completed: self.completed }
    }

    fn as_ptr(&self) -> *mut ffi::bart_build {
        self.raw.0.as_ptr()
    }

    fn raw_progress(&self, convergence: bool) -> Result<RawResults> {
        let mut out = RawResults::none();
        check(unsafe {
            if convergence {
                ffi::bart_build_progress_convergence(self.as_ptr(), out.place())
            } else {
                ffi::bart_build_progress(self.as_ptr(), out.place())
            }
        })?;
        Ok(out)
    }

    /// How far the model is, and how well its chains agree so far (R's `bart_machine_progress()`). With [`verbose`](Options#structfield.verbose) it is also printed, as R
    /// does. The convergence can take a second or two when there are many draws: a loop that only looks how far it is calls
    /// [`bart_machine_progress_with(false)`](BartMachineBuild::bart_machine_progress_with).
    pub fn bart_machine_progress(&self) -> Result<BuildProgress> {
        self.bart_machine_progress_with(true)
    }

    /// [`bart_machine_progress`](BartMachineBuild::bart_machine_progress) with R's argument `convergence`: whether to calculate the convergence and the sampling error. They
    /// only inform: a small R-hat does not prove convergence, and stopping when it looks good makes it too optimistic.
    pub fn bart_machine_progress_with(&self, convergence: bool) -> Result<BuildProgress> {
        let raw = self.raw_progress(convergence)?;
        if self.verbose {
            say(&build_text(&raw, false)?);
        }
        Ok(Self::progress_of(&raw))
    }

    fn progress_of(raw: &RawResults) -> BuildProgress {
        let results = raw.copy();
        // later engines may name more, and some names are there for some kinds only
        let values = |name: &str| results.get(name).map_or_else(Vec::new, |a| a.values.clone());
        let known = |name: &str| values(name).first().copied().filter(|v| !v.is_nan());
        let number = |name: &str| known(name).unwrap_or(f64::NAN);
        let count = |name: &str| number(name) as usize;
        let counts = |name: &str| values(name).iter().map(|&n| n as usize).collect::<Vec<_>>();
        let some = |texts: Vec<String>| Some(texts).filter(|t| !t.is_empty());
        let num_iterations_by_model = counts("num_iterations");
        BuildProgress {
            iterations: counts("iterations"),
            num_iterations: num_iterations_by_model.iter().sum(),
            num_iterations_by_model,
            models: some(raw.texts("models")),
            cross_validated: known("cross_validated"),
            num_samples_completed: count("num_samples_completed"),
            num_samples: count("num_samples"),
            progress: number("progress"),
            done: number("done") != 0.0,
            stopped: number("stopped") != 0.0,
            failed: number("failed") != 0.0,
            time_elapsed_in_min: number("time_elapsed_in_min"),
            time_remaining_estimate: known("time_remaining_estimate"),
            convergence: some(raw.texts("convergence_quantity")).map(|quantity| BuildConvergence {
                diagnostics: BuildDiagnostics {
                    quantity,
                    rhat: values("convergence_rhat"),
                    ess_bulk: values("convergence_ess_bulk"),
                    ess_tail: values("convergence_ess_tail"),
                },
                num_rows: count("convergence_num_rows"),
                num_chains: count("convergence_num_chains"),
                num_draws_per_chain: count("convergence_num_draws_per_chain"),
                every: count("convergence_every"),
                reason: raw.texts("convergence_reason").into_iter().next().filter(|r| !r.is_empty()),
            }),
            sampling_error: known("sampling_error"),
        }
    }

    fn look(&self) -> Result<WatchedProgress> {
        let mut raw = RawResults::none();
        check(unsafe { ffi::bart_build_progress_draws(self.as_ptr(), raw.place()) })?;
        if self.verbose {
            say(&build_text(&raw, false)?);
        }
        let figure = Figure::if_any(|out| unsafe { ffi::bart_plot_build(raw.as_ptr(), out) })?; // an error for a kind of model that does not show its draws
        let results = raw.copy();
        let counts = |name: &str| results.get(name).map_or_else(Vec::new, |a| a.values.iter().map(|&n| n as usize).collect());
        let draws = BuildDraws {
            chain: counts("draws_chain"),
            iteration: counts("draws_iteration"),
            sigsq: results.get("draws_sigsq").map(|a| a.values.clone()),
            num_leaves: counts("draws_num_leaves"),
        };
        Ok(WatchedProgress { progress: Self::progress_of(&raw), draws, figure })
    }

    /// Plots the draws so far until the build has ended (R's `bart_machine_watch()`): sigma^2, or the number of leaves of a model without a single one, of every chain by
    /// iteration, with a gray line at the end of the burn-in and the convergence so far as subtitle. `on_plot` gets every plot, on this thread, to show it or to write it to a file again
    /// and again; it is not called before the first iteration. `ControlFlow::Break(())` ends the watching, not the build, and so does a [`Stop`](crate::Stop), with [`Error::Interrupted`].
    ///
    /// `time_delay_in_seconds` is the time between two plots, at least 0.1, in R 5; `None` plots once. With [`verbose`](Options#structfield.verbose) the progress is also printed every time,
    /// as R does. Returns the last look, with its figure and draws. Watching does not change the model. [`Error::Invalid`] for the kinds of model that do not show their draws while they are built,
    /// those whose progress has no [`convergence`](BuildProgress#structfield.convergence).
    ///
    /// ```
    /// # use bartmachine::{Options, Table};
    /// use std::ops::ControlFlow;
    /// # let x: Vec<f64> = (0..100).map(f64::from).collect();
    /// # let table = Table::new().numbers("x", &x)?;
    /// # let build = Options::new().num_trees(10).num_samples(100).seed(1).bart_machine_no_wait(&table, &x)?;
    /// let mut png = Vec::new();
    /// let last = build.bart_machine_watch(Some(1.0), |now| {
    ///     png = now.figure.as_ref().unwrap().png(800, 550, 1.0).unwrap(); // show it, or write it to a file
    ///     ControlFlow::Continue(())
    /// })?;
    /// assert!(last.progress.done && !png.is_empty());
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_watch(&self, time_delay_in_seconds: Option<f64>, mut on_plot: impl FnMut(&WatchedProgress) -> ControlFlow<()>) -> Result<WatchedProgress> {
        if time_delay_in_seconds.is_some_and(|s| !(s >= 0.1 && s.is_finite())) {
            return invalid("time_delay_in_seconds must be at least 0.1, or None to plot once");
        }
        loop {
            let now = self.look()?;
            let go_on = now.figure.is_none() || on_plot(&now).is_continue();
            match time_delay_in_seconds {
                Some(seconds) if go_on && !now.progress.done => check(unsafe { ffi::bart_build_wait(self.as_ptr(), seconds, std::ptr::null_mut()) })?,
                _ => return Ok(now),
            }
        }
    }

    /// Ends the build early, and returns at once (R's `bart_machine_stop()`). [`bart_machine_wait`](BartMachineBuild::bart_machine_wait) then gives the model with the
    /// draws that were made after the burn-in, the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far
    /// are left out. It is the model that a run with its seed, chains and samples gives. A build that has ended stays as it is. Returns whether there was something to stop.
    ///
    /// The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and
    /// the model of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
    pub fn bart_machine_stop(&self) -> Result<bool> {
        let mut was_running = 0;
        check(unsafe { ffi::bart_build_stop(self.as_ptr(), &mut was_running) })?;
        if self.verbose {
            say(&text(unsafe { ffi::bart_build_stop_text(was_running) }));
        }
        Ok(was_running != 0)
    }

    /// Waits until the model is built and returns it (R's `bart_machine_wait()`), the same one every time. With a [`seed`](Options#structfield.seed) it is the model of the
    /// function without `_no_wait`. A [`Stop`](crate::Stop) ends the waiting with [`Error::Interrupted`], not the build. [`Error::Failed`] if the build failed, or was
    /// stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a cross-validation.
    pub fn bart_machine_wait(&self) -> Result<M> {
        check(unsafe { ffi::bart_build_wait(self.as_ptr(), -1.0, std::ptr::null_mut()) })?;
        (self.complete)(self.as_ptr(), !self.completed.swap(true, Ordering::Relaxed))
    }
}

/// The model of a build that is done, from the function of the engine for its kind
fn taken<R>(build: *const ffi::bart_build, take: unsafe extern "C" fn(*const ffi::bart_build, *mut *mut R) -> ffi::bart_status) -> Result<*mut R> {
    let mut model = std::ptr::null_mut();
    check(unsafe { take(build, &mut model) })?;
    Ok(model)
}

// What makes the model of each kind of a build, as the function that waits does. `first`: whether to draw the trees, if the options ask for it

fn plain(build: *const ffi::bart_build, first: bool, classes: Option<[String; 2]>, options: &Options) -> Result<Model> {
    let mut model = Model::from_raw(taken(build, ffi::bart_build_model)?, classes, options.num_threads)?;
    model.set_verbose(options.verbose);
    if first {
        options.run().illustrate(&model)?;
    }
    Ok(model)
}

fn extended(build: *const ffi::bart_build, first: bool, options: &Options) -> Result<ExtendedModel> {
    let model = ExtendedModel::from_raw(taken(build, ffi::bart_build_extended)?, options.num_threads, options.verbose)?;
    if first && options.print_tree_illustrations {
        options.run().illustrate(&model.trees()?)?;
    }
    Ok(model)
}

/// What a cross-validation gives with its model
fn with_stats<M>(build: *const ffi::bart_build, model: M) -> Result<CvFit<M>> {
    let mut stats = RawResults::none();
    check(unsafe { ffi::bart_build_stats(build, stats.place()) })?;
    Ok(CvFit::new(model, stats.copy()))
}

fn extended_of_any(fit: CvFit<AnyModel>) -> Result<CvFit<ExtendedModel>> {
    let CvFit { model, cv_stats, folds, cv_trials } = fit;
    match model {
        AnyModel::Extended(model) => Ok(CvFit { model, cv_stats, folds, cv_trials }),
        _ => Err(another_kind()),
    }
}

/// The arguments of the engine's functions that cross-validate a regression or classification
struct CvStart<'a> {
    data: RawTable<'a>,
    response: Response<'a>,
    options: RawOptions<'a>,
    cv_options: RawCvOptions,
}

impl<'a> CvStart<'a> {
    fn new(options: &'a Options, data: &'a Table<'_>, response: Response<'a>, cv: &CvOptions) -> Result<Self> {
        let response = checked(data, response)?;
        Ok(CvStart {
            data: RawTable::new(data)?,
            options: RawOptions::new(options, data, response.classes.is_some())?,
            cv_options: RawCvOptions::new(cv, data.num_rows())?,
            response,
        })
    }
}

impl Options {
    fn say_cross_validates(&self) {
        if self.verbose {
            say("bartMachine cross-validates in the background...");
        }
    }

    /// [`bart_machine`](Options::bart_machine) in the background (R's `bartMachine(wait = FALSE)`): returns at once, while threads of the engine build the model. It has a
    /// name of its own as it returns another type. Wrong arguments are errors here. There is none with a progress function: ask
    /// [`BartMachineBuild::bart_machine_progress`]. Every function that builds a model has such a one.
    pub fn bart_machine_no_wait<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<BartMachineBuild<Model>> {
        let response = checked(data, response)?;
        if self.verbose {
            say(&self.fit_messages(data, response.clone())?);
        }
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self, data, response.classes.is_some())?;
        let (options, classes) = (self.clone(), response.classes);
        BartMachineBuild::start(
            self,
            |out| unsafe { ffi::bart_fit_start(table.as_ptr(), response.y.as_ptr(), &o.options, o.num_threads, out) },
            move |build, first| plain(build, first, classes.clone(), &options),
        )
    }

    /// [`bart_machine_extended`](Options::bart_machine_extended) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_extended_no_wait<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        extended_options: &ExtendedOptions,
    ) -> Result<BartMachineBuild<ExtendedModel>> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self, data, response.classes.is_some())?;
        let e = RawExtendedOptions::new(extended_options, Some(&response.y), data.num_rows())?;
        if self.verbose {
            say_extended(&table, &o, &e, false, response.classes.as_ref().map(|c| c[1].as_str()))?;
        }
        // C has the class coded 1 first
        let labels = response.classes.as_ref().map(|[other, target]| Names::new(&[target, other])).transpose()?;
        let labels = labels.as_ref().map_or(std::ptr::null(), |l| l.as_ptr());
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe { ffi::bart_fit_extended_start(table.as_ptr(), response.y.as_ptr(), labels, &o.options, &e.options, o.num_threads, out) },
            move |build, first| extended(build, first, &options),
        )
    }

    /// [`bart_machine_ordinal`](Options::bart_machine_ordinal) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_ordinal_no_wait<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended_options: &ExtendedOptions,
    ) -> Result<BartMachineBuild<ExtendedModel>> {
        let a = RawOrdinal::new(self, data, labels, levels, extended_options)?;
        if self.verbose {
            say_extended(&a.table, &a.options, &a.extended, true, None)?;
        }
        let (o, e) = (&a.options, &a.extended);
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe { ffi::bart_fit_ordinal_start(a.table.as_ptr(), a.codes.as_ptr(), a.names.as_ptr(), a.count, &o.options, &e.options, o.num_threads, out) },
            move |build, first| extended(build, first, &options),
        )
    }

    /// [`bart_machine_multiclass`](Options::bart_machine_multiclass) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_multiclass_no_wait<S: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
    ) -> Result<BartMachineBuild<MulticlassModel>> {
        let raw = RawMulticlassCall::new(self, data, labels, multiclass)?;
        if self.verbose {
            say(&raw.messages()?);
        }
        let RawMulticlassCall { table, classes, options: o, multiclass: m } = &raw;
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_multiclass_start(
                    table.as_ptr(),
                    classes.codes.as_ptr(),
                    classes.names(),
                    classes.count(),
                    &o.options,
                    &m.options,
                    o.num_threads,
                    out,
                )
            },
            move |build, _| MulticlassModel::fitted(taken(build, ffi::bart_build_multiclass)?, &options),
        )
    }

    /// [`bart_machine_classes`](Options::bart_machine_classes) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_classes_no_wait<S: AsRef<str>>(&self, data: &Table<'_>, labels: &[S]) -> Result<BartMachineBuild<AnyModel>> {
        if labels.iter().map(AsRef::as_ref).collect::<BTreeSet<&str>>().len() > 2 {
            return Ok(self.bart_machine_multiclass_no_wait(data, labels, &MulticlassOptions::new())?.map(|m| Ok(AnyModel::Multiclass(m))));
        }
        Ok(self.bart_machine_no_wait(data, Response::classes(labels)?)?.map(|m| Ok(AnyModel::Plain(m))))
    }

    fn wrapper_no_wait(
        &self,
        covariates: &Table<'_>,
        kind: Kind,
        wrapper: &WrapperOptions,
        call: impl FnOnce(*const ffi::bart_table, &ffi::bart_options, &ffi::bart_wrapper_options, i32, *mut *mut ffi::bart_build) -> ffi::bart_status,
    ) -> Result<BartMachineBuild<WrapperModel>> {
        let raw = RawWrapperCall::new(self, covariates, kind, wrapper)?;
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| call(raw.table.as_ptr(), &raw.options.options, raw.wrapper(), raw.options.num_threads, out),
            move |build, _| WrapperModel::fitted(taken(build, ffi::bart_build_wrapper)?, &options),
        )
    }

    /// [`bart_machine_causal`](Options::bart_machine_causal) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait). A stop while the propensity
    /// scores are estimated leaves no model.
    pub fn bart_machine_causal_no_wait(
        &self,
        covariates: &Table<'_>,
        treatment: &[f64],
        y: &[f64],
        wrapper: &WrapperOptions,
    ) -> Result<BartMachineBuild<WrapperModel>> {
        check_causal(covariates, treatment, y, wrapper)?;
        self.wrapper_no_wait(covariates, Kind::Causal, wrapper, |t, o, w, threads, out| unsafe {
            ffi::bart_fit_causal_start(t, treatment.as_ptr(), y.as_ptr(), o, w, threads, out)
        })
    }

    /// [`bart_machine_survival`](Options::bart_machine_survival) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_survival_no_wait(
        &self,
        covariates: &Table<'_>,
        time: &[f64],
        event: &[i32],
        wrapper: &WrapperOptions,
    ) -> Result<BartMachineBuild<WrapperModel>> {
        self.events_no_wait(covariates, time, event, Kind::Survival, wrapper)
    }

    /// [`bart_machine_competing_risks`](Options::bart_machine_competing_risks) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_competing_risks_no_wait(
        &self,
        covariates: &Table<'_>,
        time: &[f64],
        cause: &[i32],
        wrapper: &WrapperOptions,
    ) -> Result<BartMachineBuild<WrapperModel>> {
        self.events_no_wait(covariates, time, cause, Kind::CompetingRisks, wrapper)
    }

    fn events_no_wait(&self, covariates: &Table<'_>, time: &[f64], event: &[i32], kind: Kind, wrapper: &WrapperOptions) -> Result<BartMachineBuild<WrapperModel>> {
        check_events(covariates, time, event, kind)?;
        self.wrapper_no_wait(covariates, kind, wrapper, |t, o, w, threads, out| unsafe {
            ffi::bart_fit_events_start(t, time.as_ptr(), event.as_ptr(), o, w, threads, out)
        })
    }

    /// [`bart_machine_recurrent`](Options::bart_machine_recurrent) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_recurrent_no_wait<H: AsRef<[f64]>>(
        &self,
        covariates: &Table<'_>,
        event_times: &[H],
        end_time: &[f64],
        wrapper: &WrapperOptions,
    ) -> Result<BartMachineBuild<WrapperModel>> {
        let h = Histories::new(event_times, end_time, covariates.num_rows())?;
        self.wrapper_no_wait(covariates, Kind::Recurrent, wrapper, |t, o, w, threads, out| unsafe {
            ffi::bart_fit_recurrent_start(t, h.offsets.as_ptr(), h.times.as_ptr(), end_time.as_ptr(), o, w, threads, out)
        })
    }

    /// [`bart_machine_hurdle`](Options::bart_machine_hurdle) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_hurdle_no_wait(&self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<BartMachineBuild<WrapperModel>> {
        check_hurdle(covariates, y)?;
        self.wrapper_no_wait(covariates, Kind::Hurdle, wrapper, |t, o, w, threads, out| unsafe {
            ffi::bart_fit_hurdle_start(t, y.as_ptr(), o, w, threads, out)
        })
    }

    /// [`bart_machine_count`](Options::bart_machine_count) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_count_no_wait(&self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<BartMachineBuild<WrapperModel>> {
        check_count(covariates, y, wrapper)?;
        self.wrapper_no_wait(covariates, Kind::Count, wrapper, |t, o, w, threads, out| unsafe {
            ffi::bart_fit_count_start(t, y.as_ptr(), o, w, threads, out)
        })
    }

    /// [`bart_machine_bcf`](Options::bart_machine_bcf) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait). A stop while the propensity scores are
    /// estimated leaves no model.
    pub fn bart_machine_bcf_no_wait(&self, covariates: &Table<'_>, treatment: &[f64], y: &[f64], bcf: &BcfOptions) -> Result<BartMachineBuild<BcfModel>> {
        let raw = RawBcf::new(self, covariates, treatment, y, bcf)?;
        if self.verbose {
            raw.say()?;
        }
        let o = &raw.options;
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe { ffi::bart_fit_bcf_start(raw.table.as_ptr(), treatment.as_ptr(), y.as_ptr(), &o.options, &raw.bcf, o.num_threads, out) },
            move |build, _| BcfModel::from_raw(taken(build, ffi::bart_build_bcf)?, options.num_threads, options.verbose),
        )
    }

    /// [`bart_machine_cv`](Options::bart_machine_cv) in the background (R's `bartMachineCV(wait = FALSE)`), as [`bart_machine_no_wait`](Options::bart_machine_no_wait):
    /// [`bart_machine_wait`](BartMachineBuild::bart_machine_wait) gives the [`CvFit`]. A stop during the cross-validation leaves no model, a later one shortens the last
    /// model. With [`verbose`](Options#structfield.verbose) it prints that it began, not the settings that are tried.
    pub fn bart_machine_cv_no_wait<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<BartMachineBuild<CvFit>> {
        let response = response.into();
        if cv.tries_heteroskedastic() && response.classes.is_none() {
            return invalid(MAY_BE_EXTENDED);
        }
        cv.no_variance_prior()?;
        let c = CvStart::new(self, data, response, cv)?;
        self.say_cross_validates();
        let (options, classes) = (self.clone(), c.response.classes.clone());
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_cv_start(c.data.as_ptr(), c.response.y.as_ptr(), &c.options.options, &c.cv_options.options, c.options.num_threads, out)
            },
            move |build, first| with_stats(build, plain(build, first, classes.clone(), &options)?),
        )
    }

    /// [`bart_machine_regression_cv`](Options::bart_machine_regression_cv) in the background, as [`bart_machine_cv_no_wait`](Options::bart_machine_cv_no_wait)
    pub fn bart_machine_regression_cv_no_wait<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        cv: &CvOptions,
    ) -> Result<BartMachineBuild<CvFit<AnyModel>>> {
        let noise = ExtendedOptions::new().num_variance_trees(cv.num_variance_trees).variance_prior_sd(cv.variance_prior_sd);
        let noise = RawExtendedOptions::new(&noise, None, data.num_rows())?;
        let c = CvStart::new(self, data, response.into(), cv)?;
        self.say_cross_validates();
        let (options, classes) = (self.clone(), c.response.classes.clone());
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_regression_cv_start(
                    c.data.as_ptr(),
                    c.response.y.as_ptr(),
                    &c.options.options,
                    &noise.options,
                    &c.cv_options.options,
                    c.options.num_threads,
                    out,
                )
            },
            move |build, first| {
                // the kind is known once the cross-validation has chosen it; without a choice bart_build_model() gives the error
                let model = match unsafe { ffi::bart_build_kind(build) } {
                    ffi::BART_OF_EXTENDED => AnyModel::Extended(extended(build, first, &options)?),
                    _ => AnyModel::Plain(plain(build, first, classes.clone(), &options)?),
                };
                with_stats(build, model)
            },
        )
    }

    /// [`bart_machine_extended_cv`](Options::bart_machine_extended_cv) in the background, as [`bart_machine_cv_no_wait`](Options::bart_machine_cv_no_wait)
    pub fn bart_machine_extended_cv_no_wait<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        cv: &CvOptions,
    ) -> Result<BartMachineBuild<CvFit<ExtendedModel>>> {
        if cv.tries_heteroskedastic() {
            if self.response_transform != ResponseTransform::Log && cv.heteroskedastic_cvs.contains(&false) {
                return invalid(MAY_BE_PLAIN);
            }
            return Ok(self.bart_machine_regression_cv_no_wait(data, response, cv)?.map(extended_of_any));
        }
        cv.no_variance_prior()?;
        let c = CvStart::new(self, data, response.into(), cv)?;
        self.say_cross_validates();
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_extended_cv_start(c.data.as_ptr(), c.response.y.as_ptr(), &c.options.options, &c.cv_options.options, c.options.num_threads, out)
            },
            move |build, first| with_stats(build, extended(build, first, &options)?),
        )
    }

    /// [`bart_machine_ordinal_cv`](Options::bart_machine_ordinal_cv) in the background, as [`bart_machine_cv_no_wait`](Options::bart_machine_cv_no_wait)
    pub fn bart_machine_ordinal_cv_no_wait<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended_options: &ExtendedOptions,
        cv: &CvOptions,
    ) -> Result<BartMachineBuild<CvFit<ExtendedModel>>> {
        let a = RawOrdinal::new(self, data, labels, levels, extended_options)?;
        let mut c = RawCvOptions::new(cv, data.num_rows())?;
        c.options.loss = cv.loss_function.ordinal_code();
        self.say_cross_validates();
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_ordinal_cv_start(
                    a.table.as_ptr(),
                    a.codes.as_ptr(),
                    a.names.as_ptr(),
                    a.count,
                    &a.options.options,
                    &a.extended.options,
                    &c.options,
                    a.options.num_threads,
                    out,
                )
            },
            move |build, first| with_stats(build, extended(build, first, &options)?),
        )
    }

    /// [`bart_machine_multiclass_cv`](Options::bart_machine_multiclass_cv) in the background, as [`bart_machine_cv_no_wait`](Options::bart_machine_cv_no_wait)
    pub fn bart_machine_multiclass_cv_no_wait<S: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
        cv: &CvOptions,
    ) -> Result<BartMachineBuild<CvFit<MulticlassModel>>> {
        let raw = RawMulticlassCall::new(self, data, labels, multiclass)?;
        let c = RawCvOptions::new(cv, data.num_rows())?;
        self.say_cross_validates();
        let RawMulticlassCall { table, classes, options: o, multiclass: m } = &raw;
        let options = self.clone();
        BartMachineBuild::start(
            self,
            |out| unsafe {
                ffi::bart_fit_multiclass_cv_start(
                    table.as_ptr(),
                    classes.codes.as_ptr(),
                    classes.names(),
                    classes.count(),
                    &o.options,
                    &m.options,
                    &c.options,
                    o.num_threads,
                    out,
                )
            },
            move |build, _| with_stats(build, MulticlassModel::fitted(taken(build, ffi::bart_build_multiclass)?, &options)?),
        )
    }

    /// [`bart_machine_classes_cv`](Options::bart_machine_classes_cv) in the background, as [`bart_machine_cv_no_wait`](Options::bart_machine_cv_no_wait)
    pub fn bart_machine_classes_cv_no_wait<S: AsRef<str>>(&self, data: &Table<'_>, labels: &[S], cv: &CvOptions) -> Result<BartMachineBuild<CvFit<AnyModel>>> {
        if labels.iter().map(AsRef::as_ref).collect::<BTreeSet<&str>>().len() > 2 {
            return Ok(self.bart_machine_multiclass_cv_no_wait(data, labels, &MulticlassOptions::new(), cv)?.map(|fit| Ok(fit.map(AnyModel::Multiclass))));
        }
        Ok(self.bart_machine_cv_no_wait(data, Response::classes(labels)?, cv)?.map(|fit| Ok(fit.map(AnyModel::Plain))))
    }
}
