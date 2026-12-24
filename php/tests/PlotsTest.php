<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BartException;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\Figure;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Plots;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use PHPUnit\Framework\TestCase;

/** Every plot of the R package, and the numbers behind them. */
final class PlotsTest extends TestCase
{
    private static Reference $regression;
    private static Reference $classification;
    private static Model $model;
    private static Model $classifier;

    public static function setUpBeforeClass(): void
    {
        self::$regression = new Reference('regression');
        self::$classification = new Reference('classification');
        self::$model = self::$regression->fit(1);
        self::$classifier = self::$classification->fit(1);
    }

    private static function small(): Options
    {
        return new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 1);
    }

    private static function y(): array
    {
        return self::$regression->response->values;
    }

    /** That a figure is one: a PNG file of the right size, pixels with something drawn on them, and a description with a text of it. */
    public static function check(Figure $figure, string $inTheDescription): void
    {
        $png = $figure->png(400, 300);
        self::assertSame("\x89PNG\r\n\x1a\n", substr($png, 0, 8));
        self::assertSame(['width' => 400, 'height' => 300], unpack('Nwidth/Nheight', $png, 16));
        $rgba = $figure->rgba(400, 300);
        self::assertSame(400 * 300 * 4, strlen($rgba));
        $pixels = str_split($rgba, 4);
        self::assertGreaterThan(1000, count($pixels) - (array_count_values($pixels)[$pixels[0]] ?? 0), 'pixels that differ from the corner');
        self::assertSame(200 * 150 * 4, strlen($figure->rgba(200, 150, 2.0)));
        $json = json_decode($figure->json(), true, 512, JSON_THROW_ON_ERROR);
        self::assertNotEmpty($json['panels'][0]['layers']);
        self::assertStringContainsString($inTheDescription, $figure->json());
        if (extension_loaded('gd')) {
            $image = $figure->image(400, 300);
            self::assertSame([400, 300], [imagesx($image), imagesy($image)]);
        } else {
            try {
                $figure->image(400, 300);
                self::fail('image() worked without gd');
            } catch (BartException $e) {
                self::assertStringContainsString('gd', $e->getMessage());
            }
        }
        $figure->close();
    }

    private function assertThrows(string $class, callable $call): void
    {
        try {
            $call();
        } catch (\Throwable $e) {
            self::assertInstanceOf($class, $e, $e->getMessage());
            return;
        }
        self::fail("no $class was thrown");
    }

    public function testEveryPlotOfAModel(): void
    {
        $r = self::$regression;
        $fitted = self::$model->predict($r->data);
        $residuals = array_map(static fn (float $a, float $b): float => $a - $b, self::y(), $fitted);
        self::check(Plots::checkAssumptionErrorNormality($residuals), 'p-val');
        self::check(Plots::checkAssumptionHomoskedasticity($fitted, $residuals), 'Fitted Values');
        self::check(Plots::checkAssumptionHomoskedasticity(self::y(), array_fill(0, 60, 0.0), false), 'Actual Values');
        $plots = Plots::plotConvergenceDiagnostics(self::$model);
        self::assertCount(4, array_unique(array_map(static fn (Figure $f): string => $f->json(), get_object_vars($plots))));
        self::check($plots->sigsqs, 'points');
        self::check($plots->mhAcceptance, 'layers');
        self::check($plots->numNodes, 'layers');
        self::check($plots->treeDepths, 'layers');
        $plots = Plots::plotConvergenceDiagnostics(self::$classifier);
        self::assertNull($plots->sigsqs);
        self::check($plots->mhAcceptance, 'layers');
        foreach ([Plots::NONE, Plots::CREDIBLE, Plots::PREDICTION] as $intervals) {
            self::check(Plots::plotYVsYhat(self::$model, $r->data, self::y(), $intervals, 0.9), 'Fitted');
        }
        self::check(Plots::sigsqsHistogram(self::$model), 'bars');
        self::check(Plots::sigsqsHistogram(self::$model, 0.9, true), 'bars');
        self::check(self::$model->pdPlot($r->data, 'x1', [0.1, 0.3, 0.5, 0.7, 0.9])->figure, 'x1');
        self::check(self::$classifier->pdPlot(self::$classification->data, 'x2', [0.2, 0.8])->figure, 'x2');
        $this->assertThrows(\InvalidArgumentException::class, static fn () => Plots::plotYVsYhat(self::$model, $r->data, self::y(), 7));
    }

    public function testEveryPlotOfManyModels(): void
    {
        $r = self::$regression;
        $importance = Bart::investigateVarImportance($r->data, $r->response, self::small(), 3);
        self::assertSame(self::$model->featureNames, $importance->featureNames);
        self::assertSame(3, $importance->inclusion->rows);
        self::assertEqualsWithDelta(1.0, array_sum($importance->inclusion->row(1)), 1e-12);
        self::assertEqualsWithDelta(array_sum($importance->inclusion->column(0)) / 3, $importance->mean()[0], 1e-15);
        self::assertGreaterThan(0, $importance->sd()[0]);
        self::check(Plots::investigateVarImportance($importance), 'x1');
        $one = Bart::investigateVarImportance($r->data, $r->response, self::small(), 1, type: CountType::Trees);
        self::assertNan($one->sd()[0]);
        self::check(Plots::investigateVarImportance($one, 3), 'x1');

        $interactions = Bart::interactionInvestigator($r->data, $r->response, self::small(), 3);
        self::assertSame(5, $interactions->mean->rows);
        self::assertGreaterThan(0, $interactions->mean->get(0, 1));
        self::assertNan($interactions->mean->get(1, 0));
        self::check(Plots::interactionInvestigator($interactions, 6), 'x1 x x2');
        self::check(Plots::interactionInvestigator($interactions), 'x1 x x2');

        $numTrees = [2, 10, 20];
        $errors = Bart::rmseByNumTrees($r->data, $r->response, self::small(), $numTrees, 2);
        self::assertSame([2, 3], [$errors->rows, $errors->columns]);
        self::assertTrue(min($errors->row(0)) > 0 && max($errors->row(1)) < 10);
        self::check(Plots::rmseByNumTrees($numTrees, $errors), 'layers');
        self::check(Plots::rmseByNumTrees($numTrees, Bart::rmseByNumTrees($r->data, $r->response, self::small(), $numTrees, 2, true), true), 'layers');
        $c = self::$classification;
        $this->assertThrows(\InvalidArgumentException::class, static fn () => Bart::rmseByNumTrees($c->data, $c->response, $c->options, $numTrees, 2, true));

        // R's defaults: 20 trees whatever the options say; 9 numbers of trees, 4 replicates, 30% held out
        self::assertSame(Bart::investigateVarImportance($r->data, $r->response, self::small(), 5, 20)->inclusion->bytes(),
            Bart::investigateVarImportance($r->data, $r->response, self::small())->inclusion->bytes());
        self::assertSame(Bart::interactionInvestigator($r->data, $r->response, self::small(), 5, 20)->mean->bytes(),
            Bart::interactionInvestigator($r->data, $r->response, self::small())->mean->bytes());
        self::assertSame(Bart::rmseByNumTrees($r->data, $r->response, self::small(), [5, 10, 20, 30, 40, 50, 100, 150, 200], 4, false, 0.3)->bytes(),
            Bart::rmseByNumTrees($r->data, $r->response, self::small())->bytes());

        $test = Bart::covImportanceTest($r->data, $r->response, self::small(), ['x1'], 9);
        self::check(Plots::covImportanceTest($test, false, 60, 'a test of x1'), 'a test of x1');

        $selection = Bart::varSelectionByPermute($r->data, $r->response, self::small(), 2, 19, 10);
        foreach ($selection->featureNames as $j => $feature) {
            self::assertSame(in_array($feature, $selection->local, true), $selection->inclusion[$j] > $selection->localCutoffs[$j]);
            self::assertSame(in_array($feature, $selection->globalSe, true), $selection->inclusion[$j] > $selection->globalSeCutoffs[$j]);
            self::assertSame(in_array($feature, $selection->globalMax, true), $selection->inclusion[$j] > $selection->globalMaxCutoff);
        }
        self::assertCount(2, json_decode(Plots::varSelectionByPermute($selection)->json(), true)['panels'], 'a panel for the local and one for the global rules');
        self::check(Plots::varSelectionByPermute($selection, 3), 'x2');
    }

    public function testTheRecordOfTheSampler(): void
    {
        $model = self::$model;
        self::assertSame([2, 50, 100], [$model->numChains(), $model->numBurnIn(), $model->numIterations()]);
        $sigsqs = $model->sigsqRecord();
        self::assertSame([101, 2], [$sigsqs->rows, $sigsqs->columns]);
        // without thinning, the kept draw g of a chain is row numBurnIn + g of its record
        $kept = $model->getSigsqs();
        self::assertSame(array_slice($kept, 0, 50), array_slice($sigsqs->column(0), 50, 50));
        self::assertSame(array_slice($kept, 50), array_slice($sigsqs->column(1), 50, 50));
        $accepted = $model->acceptanceRecord();
        self::assertSame(101, $accepted->rows);
        self::assertSame(0.0, $accepted->get(0, 0));
        self::assertTrue(min($accepted->column(1)) >= 0 && max($accepted->column(1)) <= 1 && array_sum($accepted->column(0)) > 0);

        $depths = $model->treeDepths();
        $nodes = $model->treeNumNodes();
        self::assertSame([100, 10], [count($depths), count($depths[0])]);
        $splits = 0;
        foreach ($nodes as $g => $draw) {
            foreach ($draw as $t => $n) {
                self::assertTrue($n % 2 === 1 && $depths[$g][$t] <= ($n - 1) / 2 && ($depths[$g][$t] > 0) === ($n > 1));
                $splits += ($n - 1) / 2;
            }
        }
        self::assertSame(array_sum(array_map(array_sum(...), $model->getVarCountsOverChain())), $splits);

        // neither a file nor serialize() holds the record, and the plots of it say so
        foreach ([Bart::bartMachineLoad(self::$regression->directory . '/model.bart'), unserialize(serialize($model))] as $loaded) {
            self::assertSame(0, $loaded->numIterations());
            $this->assertThrows(\InvalidArgumentException::class, static fn () => $loaded->sigsqRecord());
            foreach ([[$loaded], [$loaded, ['sigsqs']], [$loaded, ['mh_acceptance']], [$loaded, ['nodes']]] as $arguments) {
                $this->assertThrows(\InvalidArgumentException::class, static fn () => Plots::plotConvergenceDiagnostics(...$arguments));
            }
            $plots = Plots::plotConvergenceDiagnostics($loaded, ['num_nodes', 'tree_depths']);
            self::assertSame([null, null], [$plots->sigsqs, $plots->mhAcceptance]);
            self::check($plots->numNodes, 'layers');
            self::check($plots->treeDepths, 'layers');
            self::check(Plots::sigsqsHistogram($loaded), 'bars');
        }
    }

    public function testShapiroWilkIsRs(): void
    {
        // sprintf("%.17g", ...) of shapiro.test(c(2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3)) in R (r90668, October 2026)
        $test = Bart::shapiroWilk([2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3]);
        self::assertEqualsWithDelta(0.96086375635328003, $test->w, 1e-12);
        self::assertEqualsWithDelta(0.79567565858813083, $test->pValue, 1e-9);
        $this->assertThrows(\InvalidArgumentException::class, static fn () => Bart::shapiroWilk([1, 2]));
    }

    /** The trees drawn to files in the working directory, with the sizes of R's (bindings/reference/illustrations) */
    public function testTreesAreDrawnToFiles(): void
    {
        $regression = new Reference('regression');
        $sizes = [];
        foreach (file(dirname($regression->directory) . '/illustrations/layouts.txt', FILE_IGNORE_NEW_LINES) as $line) {
            if (str_starts_with($line, "size\tsmall\t")) {
                $sizes[] = array_map(intval(...), array_slice(explode("\t", $line), 3));
            }
        }
        self::assertCount(4, $sizes);
        $folder = sys_get_temp_dir() . '/illustrations-' . bin2hex(random_bytes(6));
        mkdir($folder);
        $before = getcwd();
        chdir($folder);
        $names = static fn (): array => array_values(array_diff(scandir('.'), ['.', '..']));
        $clear = static fn () => array_map(unlink(...), $names());
        try {
            $options = new Options(numTrees: 3, numBurnIn: 50, numSamples: 4, numChains: 1, seed: 5);
            $plain = Bart::bartMachine($regression->data, $regression->response, $options);
            self::assertSame([], $names());
            ob_start();
            $drawn = Bart::bartMachine($regression->data, $regression->response, $options, verbose: true, printTreeIllustrations: true);
            self::assertStringEndsWith("printing the illustrations of the trees of 4 posterior samples, which is slow...\n", (string) ob_get_clean());
            self::assertSame($plain->toBytes(), $drawn->toBytes());
            self::assertSame(['BART_sample_00001.png', 'BART_sample_00002.png', 'BART_sample_00003.png', 'BART_sample_00004.png'], $names());
            foreach ($names() as $g => $name) {
                self::assertSame([...$sizes[$g], IMAGETYPE_PNG], array_slice(getimagesize($name), 0, 3));
                $png = file_get_contents($name);
                $pixels = gzuncompress(substr($png, 821, unpack('N', $png, 813)[1]));
                self::assertSame($sizes[$g][1] * ($sizes[$g][0] + 1), strlen($pixels));
            }
            $clear();
            $few = new Options(numTrees: 2, numBurnIn: 5, numSamples: 2, numChains: 1, seed: 1);
            $y = Reference::numbers($regression->raw['y']);
            $thirds = array_map(static fn (float $v): string => $v < 5 ? 'a' : ($v < 9 ? 'b' : 'c'), $y);
            foreach ([
                static fn () => Bart::bartMachineExtended($regression->data, $y, $few, new ExtendedOptions(heteroskedastic: true), printTreeIllustrations: true),
                static fn () => Bart::bartMachineOrdinal($regression->data, $thirds, ['a', 'b', 'c'], $few, printTreeIllustrations: true),
                static fn () => Bart::bartMachineCV($regression->data, $y, $few, new CvOptions(numTreesCvs: [2], kCvs: [2], kFolds: 2), printTreeIllustrations: true),
                static fn () => Bart::bartMachineCV($regression->data, $thirds, $few, new CvOptions(numTreesCvs: [2], kCvs: [2], kFolds: 2), printTreeIllustrations: true,
                    labels: ['a', 'b', 'c']),
            ] as $fit) {
                $fit();
                self::assertSame(['BART_sample_00001.png', 'BART_sample_00002.png'], $names());
                $clear();
            }
            // with a response transform, by bartMachineExtended() and by the cross-validation: once
            $positive = array_map(static fn (float $v): float => $v - min($y) + 1, $y);
            Bart::bartMachineExtended($regression->data, $positive, $options->with(responseTransform: ResponseTransform::Log), new ExtendedOptions(), printTreeIllustrations: true);
            $ofLog = array_values(array_filter(file(dirname($regression->directory) . '/illustrations/layouts.txt', FILE_IGNORE_NEW_LINES),
                static fn (string $line): bool => str_starts_with($line, "size\tsmall_log\t")));
            self::assertCount(4, $names());
            self::assertSame(array_map(static fn (string $line): array => array_map(intval(...), array_slice(explode("\t", $line), 3)), $ofLog),
                array_map(static fn (string $name): array => array_slice(getimagesize($name), 0, 2), $names()));
            $clear();
            ob_start();
            Bart::bartMachineExtendedCV($regression->data, $positive, $few->with(responseTransform: ResponseTransform::Log), new CvOptions(numTreesCvs: [2], kCvs: [2], kFolds: 2),
                verbose: true, printTreeIllustrations: true);
            self::assertSame(1, substr_count((string) ob_get_clean(), 'printing the illustrations of the trees of 2 posterior samples'));
            self::assertSame(['BART_sample_00001.png', 'BART_sample_00002.png'], $names());
            $clear();
            $this->assertThrows(\InvalidArgumentException::class,
                static fn () => Bart::bartMachine($regression->data, Response::classes($thirds), $few, printTreeIllustrations: true));
            $this->assertThrows(\InvalidArgumentException::class,
                static fn () => Bart::bartMachineCV($regression->data, Response::classes($thirds), $few, printTreeIllustrations: true));
            self::assertSame([], $names());
        } finally {
            $clear();
            chdir($before);
            rmdir($folder);
        }
    }

    public function testFiguresAreFilesAndClose(): void
    {
        $figure = Plots::plotConvergenceDiagnostics(self::$model)->treeDepths;
        $file = sys_get_temp_dir() . '/depths-' . bin2hex(random_bytes(6)) . '.png';
        try {
            $figure->savePng($file, 320, 240);
            self::assertGreaterThan(320 * 240, filesize($file));
            self::assertSame([320, 240], array_slice(getimagesize($file), 0, 2));
        } finally {
            @unlink($file);
        }
        $this->assertThrows(\InvalidArgumentException::class, static fn () => $figure->rgba(0, 10));
        $this->assertThrows(\LogicException::class, static fn () => clone $figure);
        $figure->close();
        $figure->close();
        $this->assertThrows(\LogicException::class, static fn () => $figure->png(10, 10));
        $this->assertThrows(\LogicException::class, static fn () => $figure->json());
        $this->assertThrows(\InvalidArgumentException::class, static fn () => Plots::checkAssumptionHomoskedasticity([1, 2, 3], [1, 2]));
        $this->assertThrows(\InvalidArgumentException::class, static fn () => Plots::checkAssumptionErrorNormality([]));
        $closed = Model::fromBytes(self::$model->toBytes());
        $closed->close();
        $this->assertThrows(ClosedModelException::class, static fn () => Plots::plotConvergenceDiagnostics($closed));
    }
}
