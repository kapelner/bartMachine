//! Models that are built in the background: R's `bartMachine(wait = FALSE)`, `bart_machine_progress()`, `bart_machine_stop()` and `bart_machine_wait()`

use crate::engine::{check, say, text, RawTable};
use crate::error::{Error, Result};
use crate::extended::{say_extended, ExtendedOptions, Names, RawExtendedOptions};
use crate::model::text_of;
use crate::options::RawOptions;
use crate::ordinal::RawOrdinal;
use crate::run::checked;
use crate::wrappers::RawResults;
use crate::{ExtendedModel, Model, Options, Response, Table};
use bartmachine_sys as ffi;
use std::ptr::NonNull;
use std::sync::atomic::{AtomicBool, Ordering};

/// How far a [`BartMachineBuild`] is: what R's `bart_machine_progress()` returns
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BuildProgress {
    /// How many iterations each chain has done, burn-in included
    pub iterations: Vec<usize>,
    /// How many each will do
    pub num_iterations: usize,
    /// The draws after the burn-in so far, of all chains
    pub num_samples_completed: usize,
    /// The draws that were asked for
    pub num_samples: usize,
    /// The share of the iterations that is done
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
}

type Complete<M> = Box<dyn Fn(*const ffi::bart_build, bool) -> Result<M> + Send + Sync>;

/// A [`Model`] or [`ExtendedModel`] that a thread of the engine is building (R's `bartMachine(wait = FALSE)`), made by [`Options::bart_machine_no_wait`],
/// [`Options::bart_machine_extended_no_wait`] or [`Options::bart_machine_ordinal_no_wait`]. The engine has a copy of the data. Dropping it gives the build up, at once.
///
/// ```
/// use bartmachine::{Options, Table};
/// let x: Vec<f64> = (0..100).map(f64::from).collect();
/// let table = Table::new().numbers("x", &x)?;
/// let options = Options::new().num_trees(10).num_samples(1_000_000).num_chains(1).seed(1);
/// let build = options.bart_machine_no_wait(&table, &x)?;
/// while build.bart_machine_progress()?.num_samples_completed < 100 {
///     std::thread::sleep(std::time::Duration::from_millis(10));
/// }
/// build.bart_machine_stop()?; // enough: use the draws that there are
/// let model = build.bart_machine_wait()?;
/// assert!(model.num_samples() >= 100);
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub struct BartMachineBuild<M> {
    pointer: NonNull<ffi::bart_build>,
    verbose: bool,
    complete: Complete<M>, // told whether it is the first time
    completed: AtomicBool,
}

// SAFETY: bart.h: "A build may be used by several threads at once", and only Drop, which owns it, frees it
unsafe impl<M> Send for BartMachineBuild<M> {}
unsafe impl<M> Sync for BartMachineBuild<M> {}

impl<M> Drop for BartMachineBuild<M> {
    fn drop(&mut self) {
        unsafe { ffi::bart_build_free(self.pointer.as_ptr()) }
    }
}

impl<M> std::fmt::Debug for BartMachineBuild<M> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("BartMachineBuild")
    }
}

/// What R prints of it: how far it is
impl<M> std::fmt::Display for BartMachineBuild<M> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let text = self.raw_progress().and_then(|r| build_text(&r, true)).map_err(|_| std::fmt::Error)?;
        f.write_str(text.trim_end())
    }
}

fn build_text(progress: &RawResults, whole: bool) -> Result<String> {
    text_of(|buffer, size| unsafe { ffi::bart_build_text(progress.as_ptr(), whole.into(), buffer, size) })
}

impl<M> BartMachineBuild<M> {
    fn new(pointer: *mut ffi::bart_build, verbose: bool, complete: Complete<M>) -> Result<Self> {
        match NonNull::new(pointer) {
            Some(pointer) => Ok(BartMachineBuild { pointer, verbose, complete, completed: AtomicBool::new(false) }),
            None => Err(Error::Failed("the engine gave no build".into())),
        }
    }

    fn raw_progress(&self) -> Result<RawResults> {
        let mut out = RawResults::none();
        check(unsafe { ffi::bart_build_progress(self.pointer.as_ptr(), out.place()) })?;
        Ok(out)
    }

    /// How far the model is (R's `bart_machine_progress()`). With [`verbose`](Options#structfield.verbose) it is also printed, as R does.
    pub fn bart_machine_progress(&self) -> Result<BuildProgress> {
        let raw = self.raw_progress()?;
        if self.verbose {
            say(&build_text(&raw, false)?);
        }
        let results = raw.copy();
        let number = |name: &str| results[name].values[0];
        Ok(BuildProgress {
            iterations: results["iterations"].values.iter().map(|&i| i as usize).collect(),
            num_iterations: number("num_iterations") as usize,
            num_samples_completed: number("num_samples_completed") as usize,
            num_samples: number("num_samples") as usize,
            progress: number("progress"),
            done: number("done") != 0.0,
            stopped: number("stopped") != 0.0,
            failed: number("failed") != 0.0,
            time_elapsed_in_min: number("time_elapsed_in_min"),
            time_remaining_estimate: Some(number("time_remaining_estimate")).filter(|t| !t.is_nan()),
        })
    }

    /// Ends the build early, and returns at once (R's `bart_machine_stop()`). [`bart_machine_wait`](BartMachineBuild::bart_machine_wait) then gives the model with the
    /// draws that were made after the burn-in, the same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far
    /// are left out. It is the model that a run with its seed, chains and samples gives. A build that has ended stays as it is. Returns whether there was something to stop.
    pub fn bart_machine_stop(&self) -> Result<bool> {
        let mut was_running = 0;
        check(unsafe { ffi::bart_build_stop(self.pointer.as_ptr(), &mut was_running) })?;
        if self.verbose {
            say(&text(unsafe { ffi::bart_build_stop_text(was_running) }));
        }
        Ok(was_running != 0)
    }

    /// Waits until the model is built and returns it (R's `bart_machine_wait()`), the same one every time. With a [`seed`](Options#structfield.seed) it is the model of the
    /// function without `_no_wait`. A [`Stop`](crate::Stop) ends the waiting with [`Error::Interrupted`], not the build. [`Error::Failed`] if the build failed, or was
    /// stopped before the burn-in was over, as there are no draws then.
    pub fn bart_machine_wait(&self) -> Result<M> {
        check(unsafe { ffi::bart_build_wait(self.pointer.as_ptr(), -1.0, std::ptr::null_mut()) })?;
        (self.complete)(self.pointer.as_ptr(), !self.completed.swap(true, Ordering::Relaxed))
    }
}

/// What makes the model of a build of `bart_fit_extended_start()` or `bart_fit_ordinal_start()`
fn complete_extended(options: &Options) -> Complete<ExtendedModel> {
    let options = options.clone();
    Box::new(move |build, first| {
        let mut model = std::ptr::null_mut();
        check(unsafe { ffi::bart_build_extended(build, &mut model) })?;
        let model = ExtendedModel::from_raw(model, options.num_threads, options.verbose)?;
        if first && options.print_tree_illustrations {
            options.run().illustrate(&model.trees()?)?;
        }
        Ok(model)
    })
}

impl Options {
    /// [`bart_machine`](Options::bart_machine) in the background (R's `bartMachine(wait = FALSE)`): returns at once, while threads of the engine build the model. It has a
    /// name of its own as it returns another type. Wrong arguments are errors here. There is none for three or more classes, cross-validation, causal forests and the
    /// models built on the fits, nor with a progress function: ask [`BartMachineBuild::bart_machine_progress`].
    pub fn bart_machine_no_wait<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<BartMachineBuild<Model>> {
        let response = checked(data, response)?;
        if self.verbose {
            say(&self.fit_messages(data, response.clone())?);
        }
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self, data, response.classes.is_some())?;
        let mut build = std::ptr::null_mut();
        check(unsafe { ffi::bart_fit_start(table.as_ptr(), response.y.as_ptr(), &o.options, o.num_threads, &mut build) })?;
        let (options, classes) = (self.clone(), response.classes);
        BartMachineBuild::new(
            build,
            self.verbose,
            Box::new(move |build, first| {
                let mut model = std::ptr::null_mut();
                check(unsafe { ffi::bart_build_model(build, &mut model) })?;
                let mut model = Model::from_raw(model, classes.clone(), options.num_threads)?;
                model.set_verbose(options.verbose);
                if first {
                    options.run().illustrate(&model)?;
                }
                Ok(model)
            }),
        )
    }

    /// [`bart_machine_extended`](Options::bart_machine_extended) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_extended_no_wait<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, extended: &ExtendedOptions) -> Result<BartMachineBuild<ExtendedModel>> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self, data, response.classes.is_some())?;
        let e = RawExtendedOptions::new(extended, Some(&response.y), data.num_rows())?;
        if self.verbose {
            say_extended(&table, &o, &e, false, response.classes.as_ref().map(|c| c[1].as_str()))?;
        }
        // C has the class coded 1 first
        let labels = response.classes.as_ref().map(|[other, target]| Names::new(&[target, other])).transpose()?;
        let labels = labels.as_ref().map_or(std::ptr::null(), |l| l.as_ptr());
        let mut build = std::ptr::null_mut();
        check(unsafe { ffi::bart_fit_extended_start(table.as_ptr(), response.y.as_ptr(), labels, &o.options, &e.options, o.num_threads, &mut build) })?;
        BartMachineBuild::new(build, self.verbose, complete_extended(self))
    }

    /// [`bart_machine_ordinal`](Options::bart_machine_ordinal) in the background, as [`bart_machine_no_wait`](Options::bart_machine_no_wait)
    pub fn bart_machine_ordinal_no_wait<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
    ) -> Result<BartMachineBuild<ExtendedModel>> {
        let a = RawOrdinal::new(self, data, labels, levels, extended)?;
        if self.verbose {
            say_extended(&a.table, &a.options, &a.extended, true, None)?;
        }
        let (o, e) = (&a.options, &a.extended);
        let mut build = std::ptr::null_mut();
        check(unsafe { ffi::bart_fit_ordinal_start(a.table.as_ptr(), a.codes.as_ptr(), a.names.as_ptr(), a.count, &o.options, &e.options, o.num_threads, &mut build) })?;
        BartMachineBuild::new(build, self.verbose, complete_extended(self))
    }
}
