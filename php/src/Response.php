<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** What a model predicts: numbers for regression, two classes for classification, or more classes for a MulticlassModel. */
final class Response
{
    /**
     * @param list<float> $values
     * @param ?array{string, string} $labels the other class and the one whose probability is predicted
     * @param ?list<string> $classes of three or more classes, all of them in sorted order; the values are their codes from 0
     * @param bool $integers whether the numbers of regression were all given as int, of which R warns
     */
    private function __construct(
        public readonly array $values,
        public readonly ?array $labels,
        public readonly ?array $classes = null,
        public readonly bool $integers = false,
    ) {
    }

    /**
     * Numbers, for regression.
     *
     * @param array<int|float> $values one per row of the data
     */
    public static function numeric(array $values): self
    {
        $out = [];
        $integers = $values !== [];
        foreach ($values as $v) {
            $integers = $integers && is_int($v);
            if (!is_int($v) && !is_float($v)) {
                throw new \InvalidArgumentException('the response must be numbers, got ' . get_debug_type($v));
            }
            $out[] = (float) $v;
        }
        return new self($out, null, null, $integers);
    }

    /**
     * Classes: texts, whole numbers or booleans ("false" and "true"). Two classes make a classification model; three or more a MulticlassModel
     * (Bart::bartMachine() makes either), as in R's bartMachine().
     *
     * @param array<string|int|bool> $values one per row of the data, with two or more different values
     * @param string|int|bool|null $positive the class whose probability is predicted; null: the second one in sorted order, texts by their
     *     bytes and numbers by their size. Only for two classes.
     */
    public static function classes(array $values, string|int|bool|null $positive = null): self
    {
        $name = static fn (mixed $v): string => match (true) {
            is_bool($v) => $v ? 'true' : 'false',
            is_int($v), is_string($v) => (string) $v,
            default => throw new \InvalidArgumentException('a class must be a text, a whole number or a boolean, got ' . get_debug_type($v)),
        };
        $numeric = true;
        $names = [];
        foreach ($values as $v) {
            $numeric = $numeric && is_int($v);
            $names[] = $name($v);
        }
        $found = array_map(strval(...), array_keys(array_flip($names)));
        if (count($found) < 2) {
            throw new \InvalidArgumentException('the response must have at least two classes, not ' . count($found));
        }
        usort($found, $numeric ? static fn (string $a, string $b): int => (int) $a <=> (int) $b : strcmp(...));
        if (count($found) > 2) {
            if ($positive !== null) {
                throw new \InvalidArgumentException('a response of more than two classes has no positive class');
            }
            $code = array_flip($found);
            return new self(array_map(static fn (string $v): float => (float) $code[$v], $names), null, $found);
        }
        $one = $positive === null ? $found[1] : $name($positive);
        if (!in_array($one, $found, true)) {
            throw new \InvalidArgumentException("\"$one\" is not a class of the response");
        }
        $zero = $found[0] === $one ? $found[1] : $found[0];
        return new self(array_map(static fn (string $v): float => $v === $one ? 1.0 : 0.0, $names), [$zero, $one]);
    }

    /**
     * The names of the classes of new rows, all of which the model must know.
     *
     * @param array<string|int|bool|float> $newY
     * @param list<string> $classes
     * @return list<string>
     * @internal
     */
    public static function knownNames(array $newY, array $classes): array
    {
        $names = array_map(static fn (mixed $v): string => is_bool($v) ? ($v ? 'true' : 'false') : (string) $v, array_values($newY));
        $unknown = array_diff(array_unique($names), $classes);
        if ($unknown !== []) {
            throw new \InvalidArgumentException('new_y has levels the model was not trained on: ' . implode(', ', $unknown) . '. Drop those rows.');
        }
        return $names;
    }

    public function isClassification(): bool
    {
        return $this->labels !== null;
    }

    /** Whether the response has three or more classes. */
    public function isMulticlass(): bool
    {
        return $this->classes !== null;
    }
}
