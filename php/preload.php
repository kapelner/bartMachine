<?php

declare(strict_types=1);

// For web servers, where FFI is allowed in preloaded files only (ffi.enable=preload, PHP's default). In php.ini:
//
//     opcache.preload=/path/to/vendor/kapelner/bartmachine/preload.php
//     opcache.preload_user=www-data
//
// or require this file from your own preload script. It loads the C library once, for all requests, and compiles the classes of this package,
// which FFI then lets through. See docs/web-servers.md.

require_once __DIR__ . '/src/Library.php';
\Kapelner\BartMachine\Library::preload();
foreach (glob(__DIR__ . '/src/*.php') as $file) {
    opcache_compile_file($file);
}
