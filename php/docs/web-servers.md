# bartMachine on a web server

PHP restricts FFI on web servers. Its setting `ffi.enable` has three values:

| `ffi.enable` | Meaning |
|---|---|
| `preload` (PHP's default) | FFI works on the command line and in files that were preloaded; elsewhere every call of the FFI API throws |
| `true` (`1`) | FFI works everywhere. Any script on the server can then call any C function, so this is for servers whose code is all yours |
| `false` (`0`) | FFI works nowhere |

The setting can be changed in `php.ini` only, not by a script. With the default, set up preloading: this package then works in every request,
and other scripts on the server still cannot use FFI.

## Preloading

In `php.ini` of the web server (PHP-FPM: `/etc/php/8.x/fpm/php.ini`):

```ini
extension=ffi
opcache.enable=1
opcache.preload=/var/www/app/vendor/kapelner/bartmachine/preload.php
opcache.preload_user=www-data
```

`opcache.preload_user` is needed when the server starts as root; it names the user that the preloading runs as. If the library is not in the
package or on the system's library path, give `BARTMACHINE_LIBRARY` to the server's environment (PHP-FPM: `env[BARTMACHINE_LIBRARY] = /path/libbart.so`
in the pool's configuration, and `clear_env = no` or that line).

If your application has a preload script of its own, require this package's from it:

```php
require __DIR__ . '/vendor/kapelner/bartmachine/preload.php';
```

`preload.php` does two things when the server starts:

1. It loads the C library once, for all requests, under the name `bartmachine` (`FFI::load()` with `FFI_SCOPE`); the package then gets it with
   `FFI::scope('bartmachine')`.
2. It compiles the classes of this package with `opcache_compile_file()`. PHP lets the FFI API through only when it is called from preloaded
   code, and all calls of it are in these classes, so your own scripts need not be preloaded.

After changing the package (`composer update`), restart the server: preloaded code is not read again.

## What was tested

`tests/PreloadTest.php` starts PHP's built-in web server (`php -S`, the SAPI `cli-server`, which counts as a web server for this) with
`ffi.enable=preload`, and requests `tests/web/fit.php`, which builds a small model:

- without `opcache.preload`, the answer is this package's `BartException`, which says to set up preloading;
- with `opcache.preload=preload.php`, the model is built and its predictions and file are those of the same model built on the command line,
  with and without a progress function.

PHP-FPM, Apache (`mod_php`) and Windows were not tested. PHP does not support preloading on Windows at all, so there the package works on the
command line and with `ffi.enable=1` only.

## Threads and forking

PHP-FPM and Apache fork their workers from a process that has already loaded the library when it is preloaded. The engine cannot use its
threads in a forked process (OpenMP does not survive a fork), so it then uses **one thread**, whatever `numThreads` says. The results are the
same; fits take longer than on the command line. For long fits, run a command-line script as a job and save the model: loading a model and
predicting is fast in a request.

## Memory and time

- A model's memory is the engine's and is not counted by `memory_limit`. It is freed when the object goes away, at the end of the request at
  the latest.
- `max_execution_time` does not interrupt the engine: PHP notices that the time is over only when the call returns. Give the calls a
  `timeLimit` that is shorter; see [stopping.md](stopping.md).
