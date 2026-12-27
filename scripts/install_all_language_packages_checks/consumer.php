<?php
require __DIR__ . '/vendor/autoload.php';
use Kapelner\BartMachine\{Bart, DataTable};

$ref = $argv[1];
$rows = array_map(static fn ($l) => explode(',', $l), array_slice(file("$ref/data.csv", FILE_IGNORE_NEW_LINES), 1));
$num = static fn ($v) => $v === '' ? NAN : (float) $v;
$x = DataTable::fromColumns(['x1' => array_map(static fn ($r) => $num($r[0]), $rows), 'x2' => array_map(static fn ($r) => $num($r[1]), $rows),
    'group' => array_map(static fn ($r) => $r[2] === '' ? null : $r[2], $rows)]);
$expected = array_map(static fn ($l) => (float) explode(',', $l)[0], array_slice(file("$ref/predictions.csv", FILE_IGNORE_NEW_LINES), 1));
$model = Bart::bartMachineLoad("$ref/model.bart");
$equal = $model->predict($x) === $expected;
echo 'engine ', Bart::engineVersion(), ', ', count($rows), ' rows, equal to predictions.csv: ', var_export($equal, true), "\n";
exit($equal ? 0 : 1);
