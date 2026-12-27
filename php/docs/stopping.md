# Stopping a call: time limits and progress functions

PHP runs one thing at a time, and while the engine works, PHP does not: a signal handler (`pcntl_signal()`) or `max_execution_time` takes
effect only after the call has returned. There are two ways to stop a call from inside.

## A time limit (recommended)

Every call that can take long has a `timeLimit` in seconds:

```php
try {
    $model = Bart::bartMachine($data, $y, $options, timeLimit: 30.0);
} catch (InterruptedException $e) {
    // "the time limit of 30 seconds is over"
}
```

On Linux (x86-64 and ARM64) the limit needs no PHP code at all during the call: the engine has a stop flag (`bart_stop_*` in its C interface),
and a timer of the system (`timer_create()` with `SIGEV_THREAD`) raises it from a thread of its own. The engine looks at the flag about every 0.1
seconds and returns. This stops predictions too, which have no progress function. A flag is kept for a few seconds after its call, in case its
timer still fires, and then freed.

Elsewhere (macOS, Windows, other processors) there is no such timer, and the limit is checked whenever the engine reports its progress, through
the callback described below, with its caveats; calls that do not report progress (predictions, intervals, partial dependence) are then not
stopped by the limit. `Timer::available()` says which of the two it is. That fallback was not run: the tests ran on Linux x86-64 only.

On the command line, Ctrl+C ends the script as usual, as long as no handler for `SIGINT` is installed; with a handler, it runs when the call
returns.

## A progress function

```php
$model = Bart::bartMachine($data, $y, $options, progress: function (float $share): bool {
    fprintf(STDERR, "\r%3d%%", 100 * $share);
    return true; // false stops the fit with an InterruptedException
});
```

The engine calls it now and then, on the thread of the call (PHP has no other). FFI turns the PHP function into a C function. What was found
about that:

- **It works**, on the command line and on a web server with preloading (`tests/ModelTest.php`, `tests/PreloadTest.php`), also when the
  function calls the engine itself, for example to predict with another model.
- **Exceptions**: PHP ends the script with a fatal error if an exception leaves a C callback ("Throwing from FFI callbacks is not allowed"). This
  package catches everything that the progress function throws, stops the fit, and throws it again after the engine has returned, so exceptions
  behave as you expect.
- **Leaks**: the PHP manual warns that callbacks leak resources until the end of the request, because PHP never frees the C function that it makes
  for a callback. This package makes one such function per process and sends every progress function through it, so nothing grows with the
  number of calls.
- **Fatal errors, `exit()` and `max_execution_time` inside the function are the real danger.** PHP handles them by jumping out of the request
  (`longjmp`), over the frames of the engine, whose C++ objects are then never destroyed: the memory of the fit is lost until the process ends,
  and what the engine does afterwards in this process is not defined. On the command line the process ends anyway. In a PHP-FPM worker it does
  not. PHP checks `max_execution_time` only while PHP code runs, so during a fit that is exactly inside the progress function.
- The manual also says that callbacks are "not supported on all libffi platforms". That was not examined beyond Linux x86-64.

So: on the command line, use progress functions freely. On a web server, prefer `timeLimit`, keep it below `max_execution_time`, and if you
use a progress function there, keep it short and free of anything that can end the request.
