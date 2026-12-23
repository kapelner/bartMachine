<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;

/** One of the reference models in bindings/reference of the repository. */
final class Reference
{
    public readonly string $directory;
    public readonly DataTable $data;
    public readonly Response $response;
    public readonly Options $options;
    /** @var array<string, list<string>> the columns of data.csv as texts */
    public readonly array $raw;

    public function __construct(string $name)
    {
        $this->directory = dirname(__DIR__, 2) . "/bindings/reference/$name";
        $this->raw = $this->csv('data.csv');
        $this->data = DataTable::builder()
            ->numbers('x1', self::numbers($this->raw['x1']))
            ->numbers('x2', self::numbers($this->raw['x2']))
            ->factor('group', $this->factor('group'))
            ->build();
        $settings = [];
        $classification = false;
        foreach (file("{$this->directory}/options.txt", FILE_IGNORE_NEW_LINES) as $line) {
            [$key, $value] = explode('=', $line);
            match ($key) {
                'num_trees' => $settings['numTrees'] = (int) $value,
                'num_burn_in' => $settings['numBurnIn'] = (int) $value,
                'num_samples' => $settings['numSamples'] = (int) $value,
                'num_chains' => $settings['numChains'] = (int) $value,
                'seed' => $settings['seed'] = (int) $value,
                'sparse' => $settings['sparse'] = $value !== '0',
                'sample_k' => $settings['sampleK'] = (int) $value < 0 ? null : $value !== '0',
                'use_missing_data' => $settings['useMissingData'] = $value !== '0',
                'missing_indicators' => $settings['missingIndicators'] = $value !== '0',
                'classification' => $classification = $value !== '0',
            };
        }
        $this->options = new Options(...$settings);
        $this->response = $classification ? Response::classes($this->raw['y']) : Response::numeric(self::numbers($this->raw['y']));
    }

    public function fit(int $numThreads): Model
    {
        return Bart::bartMachine($this->data, $this->response, $this->options, $numThreads);
    }

    /** @return list<?string> */
    public function factor(string $name): array
    {
        return array_map(static fn (string $v): ?string => $v === '' ? null : $v, $this->raw[$name]);
    }

    /** @return array<string, list<string>> the columns of a file by name */
    public function csv(string $file): array
    {
        $lines = file("{$this->directory}/$file", FILE_IGNORE_NEW_LINES);
        $names = explode(',', array_shift($lines));
        $out = array_fill_keys($names, []);
        foreach ($lines as $line) {
            $fields = explode(',', $line);
            if (count($fields) !== count($names)) {
                throw new \RuntimeException("a line of $file has " . count($fields) . ' fields');
            }
            foreach ($names as $j => $name) {
                $out[$name][] = $fields[$j];
            }
        }
        return $out;
    }

    /** @return list<float> */
    public function column(string $file, string $name): array
    {
        return self::numbers($this->csv($file)[$name]);
    }

    /**
     * The (float) cast reads the shortest decimals of the files exactly.
     *
     * @param list<string> $values
     * @return list<float>
     */
    public static function numbers(array $values): array
    {
        return array_map(static fn (string $v): float => $v === '' ? NAN : (float) $v, $values);
    }
}
