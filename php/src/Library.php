<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;

/**
 * Finds and loads the C library of bartMachine's engine.
 *
 * It is looked for in this order: the file that the environment variable BARTMACHINE_LIBRARY names, the copy for this platform in the package
 * (lib/<os>-<arch>/), the library path of the system.
 */
final class Library
{
    /** The name under which preload.php loads the library; see FFI::scope() */
    public const SCOPE = 'bartmachine';

    private static ?FFI $ffi = null;

    /** The library, loaded on first use. */
    public static function ffi(): FFI
    {
        if (self::$ffi !== null) {
            return self::$ffi;
        }
        if (!extension_loaded('ffi')) {
            throw new BartException('bartMachine needs the PHP extension FFI');
        }
        try {
            return self::$ffi = FFI::scope(self::SCOPE); // preloaded
        } catch (FFI\Exception) {
        }
        try {
            return self::$ffi = FFI::cdef(self::declarations(), self::path());
        } catch (FFI\Exception $e) {
            throw new BartException(
                'cannot load the library of bartMachine: ' . $e->getMessage() . '. On a web server, FFI is allowed in preloaded files only unless '
                . 'ffi.enable=1: set opcache.preload to preload.php of this package (see docs/web-servers.md).',
                0,
                $e
            );
        }
    }

    /** Called by preload.php: loads the library for all requests. */
    public static function preload(): void
    {
        // FFI::load() wants the name of the library inside the header
        $header = tempnam(sys_get_temp_dir(), 'bart');
        try {
            file_put_contents(
                $header,
                '#define FFI_SCOPE "' . self::SCOPE . "\"\n#define FFI_LIB \"" . addcslashes(self::path(), "\\\"") . "\"\n" . self::declarations()
            );
            FFI::load($header);
        } finally {
            unlink($header);
        }
    }

    /** The file of the library, or its bare name for the system to find. */
    public static function path(): string
    {
        $given = getenv('BARTMACHINE_LIBRARY');
        if (is_string($given) && $given !== '') {
            return $given;
        }
        [$os, $file] = match (PHP_OS_FAMILY) {
            'Windows' => ['windows', 'bart.dll'],
            'Darwin' => ['darwin', 'libbart.dylib'],
            default => [strtolower(PHP_OS_FAMILY), 'libbart.so'],
        };
        $machine = strtolower(php_uname('m'));
        $arch = match ($machine) {
            'amd64', 'x86_64', 'x64' => 'x86_64',
            'arm64', 'aarch64' => 'aarch64',
            default => $machine,
        };
        $packaged = dirname(__DIR__) . "/lib/$os-$arch/$file";
        return is_file($packaged) ? $packaged : $file;
    }

    /** bart.h as FFI reads it: without the preprocessor's lines, which it does not know. */
    public static function declarations(): string
    {
        $out = [];
        foreach (explode("\n", (string) file_get_contents(dirname(__DIR__) . '/resources/bart.h')) as $line) {
            $trimmed = trim($line);
            if (str_starts_with($trimmed, '#') || $trimmed === 'extern "C" {' || $line === '}') {
                continue;
            }
            $out[] = str_replace('BART_API ', '', $line);
        }
        return implode("\n", $out);
    }
}
