<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * Calls of the C library: conversion of arrays, errors, and what stops a call.
 *
 * @internal
 */
final class Native
{
    private const INVALID = 1;
    private const INTERRUPTED = 3;
    /** Numbers are converted in parts, as every value is an argument of pack() */
    private const PART = 8192;

    /** @var list<\stdClass> the calls that are running, the innermost last: progress, deadline, limit, thrown, stop */
    private static array $calls = [];
    /** A struct with the one C function that all progress functions go through: PHP never frees such a function before the request ends */
    private static ?CData $callback = null;

    /**
     * The sums or means of the rows or columns of an n x m matrix, given as its bytes column by column, as R computes them (the engine's
     * reduce_matrix): plain double sums in index order from 0, a mean divided once by its count, and with $skipNan NaN left out of the sum and the
     * count. The same bits on every platform; every sum or mean that R also shows goes through it.
     *
     * @return list<float>
     */
    public static function reduce(string $bytes, int $n, int $m, bool $ofRows, bool $mean, bool $skipNan): array
    {
        if (strlen($bytes) !== 8 * $n * $m) {
            throw new \InvalidArgumentException('the matrix has ' . intdiv(strlen($bytes), 8) . " numbers, not $n x $m");
        }
        $ffi = Library::ffi();
        $x = $ffi->new('double[' . max(1, $n * $m) . ']');
        if ($bytes !== '') {
            FFI::memcpy($x, $bytes, strlen($bytes));
        }
        $length = $ofRows ? $n : $m;
        $out = $ffi->new('double[' . max(1, $length) . ']');
        self::check($ffi->bart_reduce($x, $n, $m, (int) $ofRows, (int) $mean, (int) $skipNan, $out));
        return self::readDoubles($out, $length);
    }

    /** Throws for a bad status of a call that cannot take long. */
    public static function check(int $status): void
    {
        if ($status !== 0) {
            self::fail($status, (string) Library::ffi()->bart_last_error());
        }
    }

    /**
     * The text of a call that writes it into a buffer or, without one, its size with the null at its end.
     *
     * @param callable(?CData, CData): int $call gets the buffer and the address of the size
     */
    public static function textOf(callable $call): string
    {
        $ffi = Library::ffi();
        $size = $ffi->new('size_t');
        self::check($call(null, FFI::addr($size)));
        $buffer = $ffi->new('char[' . max(1, $size->cdata) . ']');
        self::check($call($buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata - 1);
    }

    /**
     * The content of a model file by a call that writes it into a buffer or, without one, its size.
     *
     * @param callable(?CData, CData): int $call gets the buffer and the address of the size
     */
    public static function bytesOf(callable $call): string
    {
        $ffi = Library::ffi();
        $size = $ffi->new('size_t');
        self::check($call(null, FFI::addr($size)));
        $buffer = $ffi->new('unsigned char[' . max(1, $size->cdata) . ']');
        self::check($call($buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata);
    }

    /** Bytes in memory of C, at least one, so that there is an address. */
    public static function buffer(string $bytes): CData
    {
        $buffer = Library::ffi()->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        return $buffer;
    }

    /**
     * Prints R's messages, if asked for. The last line may lack its end, as R goes on with it.
     *
     * @param callable(?CData, CData): int $call as for textOf()
     */
    public static function message(bool $verbose, callable $call): void
    {
        if ($verbose) {
            $text = self::textOf($call);
            echo $text === '' || str_ends_with($text, "\n") ? $text : "$text\n";
        }
    }

    /**
     * Raises R's warning as an E_USER_WARNING, if it is asked for and there is one.
     *
     * @param callable(?CData, CData): int $call as for textOf()
     */
    public static function warning(bool $verbose, callable $call): void
    {
        $text = $verbose ? rtrim(self::textOf($call)) : '';
        if ($text !== '') {
            trigger_error($text, E_USER_WARNING);
        }
    }

    /** The code of what a prediction is of the posterior draws (R's summarize_posterior_via): BART_SUMMARIZE_VIA_... */
    public static function summarizePosteriorVia(string $name): int
    {
        $code = array_search($name, ['mean', 'median', 'mode'], true);
        return $code === false ? throw new \InvalidArgumentException("summarizePosteriorVia must be \"mean\", \"median\" or \"mode\"; it is \"$name\"") : $code;
    }

    /** R's warning about means of a model of log(y) that a few extreme draws rule, if the results have any. */
    public static function warnOfUnreliableMeans(Results $results, int $rows, bool $verbose): void
    {
        if ($verbose && isset($results['unreliable_means'])) {
            $numUnreliable = (int) max($results->values('unreliable_means'));
            self::warning(true, static fn (?CData $buffer, CData $size): int =>
                Library::ffi()->bart_unreliable_means_warning($numUnreliable, $rows, $buffer, $size));
        }
    }

    /**
     * Folds are numbered from 0 here and from 1 in the engine (as R's).
     *
     * @param array<int> $folds
     * @return array{CData, int} the folds for C and their number
     */
    public static function folds(array $folds, int $rows): array
    {
        if (count($folds) !== $rows) {
            throw new \InvalidArgumentException('there must be one fold per row');
        }
        if ($folds !== [] && min($folds) < 0) {
            throw new \InvalidArgumentException('the folds are numbered from 0');
        }
        $fromOne = array_map(static fn (int $f): int => $f + 1, array_values($folds));
        return [self::ints($fromOne), $fromOne === [] ? 0 : max($fromOne)];
    }

    private static function fail(int $status, string $message): never
    {
        throw match ($status) {
            self::INVALID => new \InvalidArgumentException($message),
            self::INTERRUPTED => new InterruptedException($message),
            default => new BartException($message),
        };
    }

    /**
     * Makes a call that can take long.
     *
     * @param callable(?CData): int $call gets the C progress function, or null, and returns the status
     * @param ?callable(float): mixed $progress gets the share of the work that is done; false stops the call
     * @param ?float $timeLimit seconds after which the call is stopped
     * @param bool $reports whether the C function takes a progress function at all
     */
    public static function run(callable $call, ?callable $progress = null, ?float $timeLimit = null, bool $reports = true): void
    {
        $ffi = Library::ffi();
        if ($timeLimit !== null && !($timeLimit > 0)) {
            throw new \InvalidArgumentException('the time limit must be positive');
        }
        $frame = new \stdClass();
        $frame->progress = $progress === null ? null : $progress(...);
        $frame->limit = $timeLimit;
        $frame->deadline = $timeLimit === null ? null : microtime(true) + $timeLimit;
        $frame->thrown = null;
        $frame->stop = null;
        $timer = null;
        if ($timeLimit !== null) {
            // a flag that a timer of the system raises from a thread of its own: this works without calling back into PHP
            $frame->stop = Timer::newStop();
            $timer = Timer::start($frame->stop, $timeLimit);
        }
        // without such a timer, the limit is checked whenever the engine reports its progress
        $needsCallback = $reports && ($progress !== null || ($timeLimit !== null && $timer === null));
        self::$calls[] = $frame;
        try {
            $ffi->bart_set_stop($frame->stop);
            $status = $call($needsCallback ? self::callback() : null);
            $message = $status === 0 ? '' : (string) $ffi->bart_last_error();
        } finally {
            array_pop(self::$calls);
            $outer = self::$calls === [] ? null : self::$calls[array_key_last(self::$calls)];
            $ffi->bart_set_stop($outer?->stop); // of the call whose progress function made this one, if any
            if ($frame->stop !== null) {
                Timer::finish($timer, $frame->stop);
            }
        }
        if ($frame->thrown !== null) {
            throw $frame->thrown;
        }
        if ($status === self::INTERRUPTED && $frame->deadline !== null && microtime(true) >= $frame->deadline) {
            throw new InterruptedException(sprintf('the time limit of %g seconds is over', $frame->limit));
        }
        if ($status !== 0) {
            self::fail($status, $message);
        }
    }

    private static function callback(): CData
    {
        if (self::$callback === null) {
            self::$callback = Library::ffi()->new('struct { bart_progress call; }');
            // No exception may leave this function: PHP ends the script with a fatal error if one does.
            self::$callback->call = static function (float $share, $user): int {
                $frame = self::$calls[array_key_last(self::$calls)];
                try {
                    if ($frame->deadline !== null && microtime(true) >= $frame->deadline) {
                        return 1;
                    }
                    return $frame->progress !== null && ($frame->progress)($share) === false ? 1 : 0;
                } catch (\Throwable $e) {
                    $frame->thrown = $e;
                    return 1;
                }
            };
        }
        return self::$callback->call;
    }

    /**
     * @param array<int|float|null> $values null is NaN
     * @return CData double[count], or double[1] if there are none, so that there is an address
     */
    public static function doubles(array $values): CData
    {
        $n = count($values);
        $out = Library::ffi()->new('double[' . max(1, $n) . ']');
        $at = 0;
        foreach (array_chunk($values, self::PART) as $part) {
            foreach ($part as $i => $v) {
                if ($v === null) {
                    $part[$i] = NAN;
                } elseif (!is_int($v) && !is_float($v)) {
                    throw new \InvalidArgumentException('expected a number, got ' . get_debug_type($v));
                }
            }
            FFI::memcpy(FFI::addr($out[$at]), pack('d*', ...$part), 8 * count($part));
            $at += count($part);
        }
        return $out;
    }

    /**
     * @param array<int> $values
     * @return CData int32_t[count], or int32_t[1] if there are none
     */
    public static function ints(array $values): CData
    {
        $out = Library::ffi()->new('int32_t[' . max(1, count($values)) . ']');
        $at = 0;
        foreach (array_chunk($values, self::PART) as $part) {
            FFI::memcpy(FFI::addr($out[$at]), pack('l*', ...$part), 4 * count($part));
            $at += count($part);
        }
        return $out;
    }

    /** @return list<float> */
    public static function readDoubles(CData $array, int $n): array
    {
        return $n === 0 ? [] : self::unpackDoubles(FFI::string($array, 8 * $n));
    }

    /** @return list<float> */
    public static function unpackDoubles(string $bytes): array
    {
        $out = [];
        foreach (str_split($bytes, 8 * self::PART) as $part) {
            array_push($out, ...unpack('d*', $part));
        }
        return $out;
    }

    /** @return list<int> */
    public static function readInts(CData $array, int $n): array
    {
        $out = [];
        if ($n > 0) {
            foreach (str_split(FFI::string($array, 4 * $n), 4 * self::PART) as $part) {
                array_push($out, ...unpack('l*', $part));
            }
        }
        return $out;
    }

    /** Checks the size of a result before memory for it is asked for. */
    public static function size(int ...$dimensions): int
    {
        $size = 1;
        foreach ($dimensions as $d) {
            $size *= max(0, $d);
            if (!is_int($size) || $size > intdiv(PHP_INT_MAX, 16)) {
                throw new \InvalidArgumentException('the result is too large: pass fewer rows at a time');
            }
        }
        return $size;
    }

    public static function threads(int $numThreads): int
    {
        if ($numThreads < 1) {
            throw new \InvalidArgumentException('numThreads must be at least 1');
        }
        return $numThreads;
    }

    /** Texts must reach C whole. */
    public static function text(mixed $text, string $what): string
    {
        if (!is_string($text) || str_contains($text, "\0")) {
            throw new \InvalidArgumentException("$what must be a text without the character 0");
        }
        return $text;
    }
}
