<?php

// Served by PHP's built-in web server in PreloadTest: a small fit, as a web application would do it.

declare(strict_types=1);

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Options;

require dirname(__DIR__, 2) . '/vendor/autoload.php';

try {
    $x = array_map(static fn (int $i): float => $i / 40, range(1, 40));
    $data = DataTable::fromColumns(['x' => $x, 'group' => array_map(static fn (int $i): string => $i % 2 ? 'a' : 'b', range(1, 40))]);
    $calls = 0;
    $progress = isset($_GET['progress']) ? function () use (&$calls): void {
        $calls++;
    } : null;
    $model = Bart::bartMachine($data, $x, new Options(numTrees: 5, numBurnIn: 20, numSamples: 20, numChains: 1, seed: 1), 1, $progress, 30.0);
    echo json_encode(['sapi' => PHP_SAPI, 'ffi.enable' => ini_get('ffi.enable'), 'predictions' => $model->predict($data), 'calls' => $calls,
        'sha256' => hash('sha256', $model->toBytes())]);
} catch (Throwable $e) {
    echo json_encode(['sapi' => PHP_SAPI, 'ffi.enable' => ini_get('ffi.enable'), 'error' => get_class($e) . ': ' . $e->getMessage()]);
}
