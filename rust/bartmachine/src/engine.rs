//! What every call into C needs: the data in its form, the error of this thread, and the ways to stop

use crate::error::{Error, Result};
use crate::table::{Table, Values};
use bartmachine_sys as ffi;
use std::any::Any;
use std::cell::Cell;
use std::ffi::{c_int, c_void, CStr, CString};
use std::ops::ControlFlow;
use std::panic::{catch_unwind, resume_unwind, AssertUnwindSafe};
use std::sync::Arc;

pub(crate) fn check(status: ffi::bart_status) -> Result<()> {
    if status == ffi::BART_OK {
        return Ok(());
    }
    // the message belongs to this thread, which has called nothing else since
    let message = text(unsafe { ffi::bart_last_error() });
    Err(match status {
        ffi::BART_INVALID => Error::Invalid(message),
        ffi::BART_INTERRUPTED => Error::Interrupted,
        _ => Error::Failed(message),
    })
}

/// A copy of a text of the engine. A file can hold any bytes, so those that are not UTF-8 are replaced.
pub(crate) fn text(s: *const std::ffi::c_char) -> String {
    if s.is_null() {
        return String::new();
    }
    unsafe { CStr::from_ptr(s) }.to_string_lossy().into_owned()
}

pub(crate) fn c_text(s: &str) -> Result<CString> {
    CString::new(s).map_err(|_| Error::Invalid(format!("the name {s:?} has a zero byte")))
}

/// Prints a text of the engine, whole lines, for [`Options::verbose`](crate::Options#structfield.verbose)
pub(crate) fn say(text: &str) {
    if text.ends_with('\n') {
        print!("{text}");
    } else {
        println!("{text}");
    }
}

/// Writes a warning of the engine, if there is one, to the standard error
pub(crate) fn warn(text: Option<String>) {
    if let Some(text) = text {
        eprintln!("{}", text.trim_end_matches('\n'));
    }
}

pub(crate) fn int(name: &str, value: usize) -> Result<i32> {
    i32::try_from(value).map_err(|_| Error::Invalid(format!("{name} is too large")))
}

/// The table of C, made for one call: it is cheap, as C copies the codes of the factors only. It borrows the numbers of `table`.
pub(crate) struct RawTable<'t> {
    pointer: *mut ffi::bart_table,
    _numbers: std::marker::PhantomData<&'t [f64]>,
}

impl<'t> RawTable<'t> {
    pub fn new(table: &'t Table<'_>) -> Result<Self> {
        let pointer = unsafe { ffi::bart_table_new(int("the number of rows", table.num_rows())?) };
        if pointer.is_null() {
            check(ffi::BART_INVALID)?;
        }
        let raw = RawTable { pointer, _numbers: std::marker::PhantomData };
        for column in &table.columns {
            let name = c_text(&column.name)?;
            // Table makes sure that every column has num_rows() values
            check(match &column.values {
                Values::Numbers(numbers) => unsafe { ffi::bart_table_add_numbers(pointer, name.as_ptr(), numbers.as_ptr()) },
                Values::Factor { codes, levels } => {
                    let levels = levels.iter().map(|l| c_text(l)).collect::<Result<Vec<_>>>()?;
                    let pointers: Vec<_> = levels.iter().map(|l| l.as_ptr()).collect();
                    let first = if pointers.is_empty() { std::ptr::null() } else { pointers.as_ptr() };
                    unsafe { ffi::bart_table_add_factor(pointer, name.as_ptr(), codes.as_ptr(), first, int("the number of levels", levels.len())?) }
                }
            })?;
        }
        Ok(raw)
    }
    pub fn as_ptr(&self) -> *const ffi::bart_table {
        self.pointer
    }
}

impl Drop for RawTable<'_> {
    fn drop(&mut self) {
        unsafe { ffi::bart_table_free(self.pointer) }
    }
}

pub(crate) type ProgressFunction<'p> = Box<dyn FnMut(f64) -> ControlFlow<()> + 'p>;

struct ProgressState<'s, 'p> {
    function: &'s mut ProgressFunction<'p>,
    panic: Option<Box<dyn Any + Send>>,
}

unsafe extern "C" fn on_progress(share_done: f64, user: *mut c_void) -> c_int {
    let state = unsafe { &mut *user.cast::<ProgressState>() };
    // a panic must not go through C: it stops the engine and goes on when the engine has returned
    match catch_unwind(AssertUnwindSafe(|| (state.function)(share_done))) {
        Ok(ControlFlow::Continue(())) => 0,
        Ok(ControlFlow::Break(())) => 1,
        Err(panic) => {
            state.panic = Some(panic);
            1
        }
    }
}

/// Runs a call that can report its progress, with the function to hand to C
pub(crate) fn with_progress(
    progress: &mut Option<ProgressFunction<'_>>,
    call: impl FnOnce(ffi::bart_progress, *mut c_void) -> ffi::bart_status,
) -> Result<()> {
    let Some(function) = progress else {
        return check(call(None, std::ptr::null_mut()));
    };
    let mut state = ProgressState { function, panic: None };
    let result = check(call(Some(on_progress), (&mut state as *mut ProgressState).cast()));
    match state.panic {
        Some(panic) => resume_unwind(panic),
        None => result,
    }
}

struct RawStop(*mut ffi::bart_stop);
// SAFETY: it is an atomic flag, which any thread may raise while another is in the engine, as bart.h says
unsafe impl Send for RawStop {}
unsafe impl Sync for RawStop {}
impl Drop for RawStop {
    fn drop(&mut self) {
        unsafe { ffi::bart_stop_free(self.0) }
    }
}

thread_local! {
    /// the flag that the engine looks at on this thread
    static CURRENT: Cell<*const ffi::bart_stop> = const { Cell::new(std::ptr::null()) };
}

/// A flag with which another thread, or a signal handler, ends any call into the engine within about 0.1 seconds. Clones share the flag.
///
/// ```
/// use bartmachine::{Error, Options, Stop, Table};
/// use std::{thread, time::Duration};
///
/// let x: Vec<f64> = (0..2000).map(|i| i as f64).collect();
/// let table = Table::new().numbers("x", &x)?;
/// let stop = Stop::new();
/// let in_thread = stop.clone();
/// thread::spawn(move || {
///     thread::sleep(Duration::from_millis(50));
///     in_thread.request();
/// });
/// let options = Options::new().num_samples(1_000_000).num_threads(1);
/// let result = stop.run(|| options.bart_machine(&table, &x));
/// assert!(matches!(result, Err(Error::Interrupted)));
/// # Ok::<(), Error>(())
/// ```
#[derive(Clone)]
pub struct Stop(Arc<RawStop>);

impl Stop {
    /// # Panics
    /// If there is no memory for it.
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        let pointer = unsafe { ffi::bart_stop_new() };
        assert!(!pointer.is_null(), "out of memory");
        Stop(Arc::new(RawStop(pointer)))
    }

    /// Ends the calls that run inside of [`run`](Stop::run) with [`Error::Interrupted`], and later ones until [`reset`](Stop::reset). It only
    /// stores a number, so a signal handler may call it.
    pub fn request(&self) {
        unsafe { ffi::bart_stop_request(self.0 .0) }
    }

    /// Lowers the flag.
    pub fn reset(&self) {
        unsafe { ffi::bart_stop_reset(self.0 .0) }
    }

    /// Runs `calls`, in which every call into the engine from this thread looks at the flag. Inside of another `run`, only the inner flag counts.
    pub fn run<T>(&self, calls: impl FnOnce() -> T) -> T {
        struct Restore(*const ffi::bart_stop);
        impl Drop for Restore {
            fn drop(&mut self) {
                CURRENT.with(|c| c.set(self.0));
                unsafe { ffi::bart_set_stop(self.0) }
            }
        }
        let flag: *const ffi::bart_stop = self.0 .0;
        // also after a panic, so the engine never looks at a flag that is gone
        let _restore = Restore(CURRENT.with(|c| c.replace(flag)));
        unsafe { ffi::bart_set_stop(flag) }
        calls()
    }
}

impl std::fmt::Debug for Stop {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Stop")
    }
}

/// The version of the engine, which is that of the R package bartMachine, not of this crate
pub fn engine_version() -> String {
    text(unsafe { ffi::bart_version() })
}

/// as many threads as this process may use at once
pub(crate) fn all_threads() -> usize {
    std::thread::available_parallelism().map_or(1, |n| n.get())
}
