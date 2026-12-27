<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The time limit of a call without calling back into PHP: a timer of the system (POSIX timer_create with SIGEV_THREAD) calls
 * bart_stop_request() on a thread of its own. Linux on x86-64 and ARM64 only, where a `union sigval` is passed to a function as a pointer is.
 * Elsewhere start() returns null, and the limit is checked in the progress function instead.
 *
 * @internal
 */
final class Timer
{
    private const DECLARATIONS = '
        typedef struct { long seconds; long nanoseconds; } bart_timespec;
        typedef struct { bart_timespec interval; bart_timespec value; } bart_itimerspec;
        typedef struct { uintptr_t value; int signal; int notify; uintptr_t function; uintptr_t attributes; char rest[32]; } bart_sigevent;
        int timer_create(int clock, bart_sigevent* event, uintptr_t* timer);
        int timer_settime(uintptr_t timer, int flags, const bart_itimerspec* value, bart_itimerspec* old);
        int timer_delete(uintptr_t timer);';
    private const CLOCK_MONOTONIC = 1;
    private const SIGEV_THREAD = 2;

    private static FFI|false|null $system = null;
    /** @var list<array{CData, float}> flags of timers that may still fire for a moment after they are deleted, with the time they were retired */
    private static array $retired = [];

    public static function newStop(): CData
    {
        $ffi = Library::ffi();
        $now = microtime(true);
        while (self::$retired !== [] && $now - self::$retired[0][1] > 5) {
            $ffi->bart_stop_free(array_shift(self::$retired)[0]);
        }
        $stop = $ffi->bart_stop_new();
        if ($stop === null) {
            throw new BartException('out of memory');
        }
        return $stop;
    }

    /** @return ?int the timer, or null where there is none */
    public static function start(CData $stop, float $seconds): ?int
    {
        $system = self::system();
        if ($system === null) {
            return null;
        }
        $event = $system->new('bart_sigevent');
        $event->notify = self::SIGEV_THREAD;
        $event->value = $system->cast('uintptr_t', $stop)->cdata;
        $event->function = $system->cast('uintptr_t', Library::ffi()->bart_stop_request)->cdata;
        $timer = $system->new('uintptr_t');
        if ($system->timer_create(self::CLOCK_MONOTONIC, FFI::addr($event), FFI::addr($timer)) !== 0) {
            return null;
        }
        $time = $system->new('bart_itimerspec');
        $time->value->seconds = (int) floor($seconds);
        $time->value->nanoseconds = max(1, (int) (($seconds - floor($seconds)) * 1e9));
        if ($system->timer_settime($timer->cdata, 0, FFI::addr($time), null) !== 0) {
            $system->timer_delete($timer->cdata);
            return null;
        }
        return $timer->cdata;
    }

    public static function finish(?int $timer, CData $stop): void
    {
        if ($timer === null) {
            Library::ffi()->bart_stop_free($stop);
            return;
        }
        self::system()->timer_delete($timer);
        self::$retired[] = [$stop, microtime(true)];
    }

    /** Whether time limits work without a progress function here. */
    public static function available(): bool
    {
        return self::system() !== null;
    }

    private static function system(): ?FFI
    {
        if (self::$system === null) {
            self::$system = false;
            if (PHP_OS_FAMILY === 'Linux' && PHP_INT_SIZE === 8 && in_array(php_uname('m'), ['x86_64', 'aarch64', 'arm64'], true)) {
                foreach ([null, 'librt.so.1'] as $library) { // the C library has these functions since glibc 2.34, before that librt
                    try {
                        self::$system = FFI::cdef(self::DECLARATIONS, $library);
                        break;
                    } catch (FFI\Exception) {
                    }
                }
            }
        }
        return self::$system === false ? null : self::$system;
    }
}
