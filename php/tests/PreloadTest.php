<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Options;
use PHPUnit\Framework\TestCase;

/**
 * On a web server FFI is allowed in preloaded files only (ffi.enable=preload, the default). PHP's built-in server is such a server: it is not
 * the "cli" SAPI. It serves tests/web/fit.php with and without preload.php of this package.
 */
final class PreloadTest extends TestCase
{
    /** @return array<string, mixed> what fit.php answered */
    private function serve(array $settings, string $query = ''): array
    {
        if (PHP_OS_FAMILY === 'Windows') {
            // opcache.preload is not supported on Windows (PHP manual, "Preloading"), so neither case can be served there
            self::markTestSkipped('opcache.preload does not exist on Windows');
        }
        if (!function_exists('proc_open') || !extension_loaded('Zend OPcache')) {
            self::markTestSkipped('needs proc_open() and OPcache');
        }
        $socket = stream_socket_server('tcp://127.0.0.1:0');
        $port = (int) substr(strrchr(stream_socket_get_name($socket, false), ':'), 1);
        fclose($socket);
        $command = [PHP_BINARY, '-n'];
        foreach (array_merge(['extension=ffi', 'ffi.enable=preload'], $settings) as $setting) {
            array_push($command, '-d', $setting);
        }
        array_push($command, '-S', "127.0.0.1:$port", '-t', __DIR__ . '/web');
        $log = tempnam(sys_get_temp_dir(), 'bart');
        $server = proc_open($command, [['file', '/dev/null', 'r'], ['file', $log, 'w'], ['file', $log, 'w']], $pipes);
        try {
            for ($try = 0; $try < 100; $try++) {
                usleep(100_000);
                $answer = @file_get_contents("http://127.0.0.1:$port/fit.php$query");
                if ($answer !== false) {
                    return json_decode($answer, true, 512, JSON_THROW_ON_ERROR);
                }
                if (!proc_get_status($server)['running']) {
                    break;
                }
            }
            self::fail('the server did not answer: ' . file_get_contents($log));
        } finally {
            proc_terminate($server);
            proc_close($server);
            @unlink($log);
        }
    }

    private static function extensions(): array
    {
        // -n starts PHP without the ini files of the system, so the test does not depend on them
        $settings = [];
        foreach (['json', 'tokenizer'] as $name) {
            if (!extension_loaded($name)) {
                self::markTestSkipped("needs $name");
            }
        }
        if (is_file(ini_get('extension_dir') . '/opcache.so')) {
            $settings[] = 'zend_extension=opcache'; // before PHP 8.5, where OPcache is always there
        }
        return $settings;
    }

    public function testWithoutPreloadingAWebServerRefuses(): void
    {
        $answer = $this->serve(self::extensions());
        self::assertSame('cli-server', $answer['sapi']);
        self::assertSame('preload', $answer['ffi.enable']);
        self::assertStringContainsString('BartException', $answer['error'] ?? json_encode($answer));
        self::assertStringContainsString('opcache.preload', $answer['error']);
    }

    public function testWithPreloadingItWorks(): void
    {
        $settings = array_merge(self::extensions(), ['opcache.enable=1', 'opcache.enable_cli=1', 'opcache.preload=' . dirname(__DIR__) . '/preload.php']);
        if (function_exists('posix_geteuid') && posix_geteuid() === 0) {
            $settings[] = 'opcache.preload_user=root';
        }
        foreach (['', '?progress=1'] as $query) {
            $answer = $this->serve($settings, $query);
            self::assertArrayNotHasKey('error', $answer, $answer['error'] ?? '');
            self::assertSame('cli-server', $answer['sapi']);
            self::assertSame('preload', $answer['ffi.enable']);
            $x = array_map(static fn (int $i): float => $i / 40, range(1, 40));
            $data = DataTable::fromColumns(['x' => $x, 'group' => array_map(static fn (int $i): string => $i % 2 ? 'a' : 'b', range(1, 40))]);
            $here = Bart::bartMachine($data, $x, new Options(numTrees: 5, numBurnIn: 20, numSamples: 20, numChains: 1, seed: 1));
            self::assertSame($here->predict($data), $answer['predictions']);
            self::assertSame(hash('sha256', $here->toBytes()), $answer['sha256']);
            self::assertSame($query !== '', $answer['calls'] > 0);
        }
    }
}
