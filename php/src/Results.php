<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * Named arrays of numbers, the results of a WrapperModel, of Model::extractRawNodeData() and of Bart::bartMachineCV(), copied from the engine once, in its order. The names are R's where R has them; every
 * name and its meaning is listed in bindings/c/bart.h at bart_wrapper_summary() and the functions after it.
 *
 * `$results['cate_mean']` is a list of floats for a vector and a Matrix for a matrix; values() gives the numbers of either as a list (column by
 * column), dims() the dimensions. The results are read-only.
 *
 * @implements \ArrayAccess<string, list<float>|Matrix>
 * @implements \IteratorAggregate<string, list<float>|Matrix>
 */
final class Results implements \ArrayAccess, \Countable, \IteratorAggregate
{
    /** @var array<string, array{list<int>, string}> by name: the dimensions and the numbers as bytes */
    private array $arrays = [];

    /** @internal copies the engine's results and frees them */
    public function __construct(CData $results)
    {
        $ffi = Library::ffi();
        try {
            for ($i = 0, $count = $ffi->bart_results_count($results); $i < $count; $i++) {
                $name = (string) $ffi->bart_results_name($results, $i);
                $dims = [];
                for ($d = 0, $k = $ffi->bart_results_num_dims($results, $i); $d < $k; $d++) {
                    $dims[] = $ffi->bart_results_dim($results, $i, $d);
                }
                $length = Native::size($ffi->bart_results_length($results, $i));
                $this->arrays[$name] = [$dims, $length === 0 ? '' : FFI::string($ffi->bart_results_values($results, $i), 8 * $length)];
            }
        } finally {
            $ffi->bart_results_free($results);
        }
    }

    /**
     * @internal the same results with $by added to every number of the named arrays that are present (NAN stays NAN): the engine numbers some
     *     indexes from 1, as R does, and this package numbers every index from 0
     */
    public function shifted(float $by, string ...$names): self
    {
        $copy = clone $this;
        foreach ($names as $name) {
            if (isset($copy->arrays[$name])) {
                [$dims, $bytes] = $copy->arrays[$name];
                $values = array_map(static fn (float $v): float => $v + $by, Native::unpackDoubles($bytes));
                $copy->arrays[$name] = [$dims, $values === [] ? '' : pack('d*', ...$values)];
            }
        }
        return $copy;
    }

    /**
     * @param callable(string): ?string $name
     * @internal the arrays under other names, without those for which $name gives null
     */
    public function renamed(callable $name): self
    {
        $copy = clone $this;
        $copy->arrays = [];
        foreach ($this->arrays as $old => $array) {
            $new = $name($old);
            if ($new !== null) {
                $copy->arrays[$new] = $array;
            }
        }
        return $copy;
    }

    /** @internal these arrays and then the others */
    public function with(?self $others): self
    {
        $copy = clone $this;
        $copy->arrays = [...$this->arrays, ...($others === null ? [] : $others->arrays)];
        return $copy;
    }

    /**
     * @return list<int>
     * @internal the numbers of an array of whole numbers
     */
    public function integers(string $name): array
    {
        return array_map(intval(...), $this->values($name));
    }

    /** @return list<string> the names, in the engine's order */
    public function names(): array
    {
        return array_keys($this->arrays);
    }

    /** @return list<int> the dimensions of an array: one for a vector, rows and columns for a matrix */
    public function dims(string $name): array
    {
        return $this->find($name)[0];
    }

    /** @return list<float> the numbers of an array, column by column for a matrix */
    public function values(string $name): array
    {
        return Native::unpackDoubles($this->find($name)[1]);
    }

    /** The one number of an array of length 1. */
    public function scalar(string $name): float
    {
        $values = $this->values($name);
        if (count($values) !== 1) {
            throw new \LengthException("\"$name\" has " . count($values) . ' numbers, not one');
        }
        return $values[0];
    }

    /** An array of two dimensions as a Matrix. */
    public function matrix(string $name): Matrix
    {
        [$dims, $bytes] = $this->find($name);
        if (count($dims) !== 2) {
            throw new \InvalidArgumentException("\"$name\" is not a matrix");
        }
        return new Matrix($dims[0], $dims[1], $bytes);
    }

    /** @return array{list<int>, string} */
    private function find(string $name): array
    {
        return $this->arrays[$name] ?? throw new \OutOfBoundsException("the results have no \"$name\"; they have " . implode(', ', $this->names()));
    }

    public function offsetExists(mixed $offset): bool
    {
        return is_string($offset) && isset($this->arrays[$offset]);
    }

    /** @return list<float>|Matrix */
    public function offsetGet(mixed $offset): array|Matrix
    {
        $name = (string) $offset;
        return count($this->dims($name)) === 2 ? $this->matrix($name) : $this->values($name);
    }

    public function offsetSet(mixed $offset, mixed $value): void
    {
        throw new \LogicException('results are read-only');
    }

    public function offsetUnset(mixed $offset): void
    {
        throw new \LogicException('results are read-only');
    }

    public function count(): int
    {
        return count($this->arrays);
    }

    public function getIterator(): \Generator
    {
        foreach ($this->names() as $name) {
            yield $name => $this[$name];
        }
    }
}
