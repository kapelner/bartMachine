<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::varSelectionByPermuteCv(), R's var_selection_by_permute_cv(). */
final class VariableSelectionCv
{
    /** The rules, in the order of the columns of $errorByMethod */
    public const METHODS = ['local', 'global_max', 'global_se'];

    /**
     * @param string $bestMethod the rule whose features predict best out of fold: "local", "global_max" or "global_se"
     * @param list<string> $importantVars the features that this rule selects from all rows, in the order of their names (R's important_vars_cv);
     *     may be empty
     * @param Matrix $errorByMethod the error of every fold (rows) by rule (columns: METHODS): the sum of the squared errors or, for classification,
     *     the number of rows whose class is predicted wrongly
     * @param list<int> $folds the fold of every row, from 0
     * @param list<string> $featureNames the features of a model of these data, in its order
     * @param list<float> $inclusion the average share of the splits on each feature, of all rows
     * @param array<string, list<string>> $chosen by rule, the features that it selects from all rows, in the order of $featureNames
     */
    public function __construct(
        public readonly string $bestMethod,
        public readonly array $importantVars,
        public readonly Matrix $errorByMethod,
        public readonly array $folds,
        public readonly array $featureNames,
        public readonly array $inclusion,
        public readonly array $chosen,
    ) {
    }

    /**
     * The features that each rule chooses.
     *
     * @param list<string> $features
     * @return array<string, list<string>>
     * @internal
     */
    public static function chosen(array $features, Results $r): array
    {
        $flags = $r->matrix('chosen');
        $chosen = [];
        foreach (self::METHODS as $rule => $name) {
            $of = $flags->column($rule);
            $chosen[$name] = array_values(array_filter($features, static fn (int $j): bool => $of[$j] !== 0.0, ARRAY_FILTER_USE_KEY));
        }
        return $chosen;
    }

    /**
     * @param list<string> $features
     * @internal
     */
    public static function of(array $features, Results $r): self
    {
        $r = $r->shifted(-1, 'folds');
        return new self(self::METHODS[(int) $r->scalar('best_method')], array_map(static fn (int $j): string => $features[$j], $r->integers('important_vars_cv')),
            $r->matrix('error_by_method'), $r->integers('folds'), $features, $r->values('inclusion'), self::chosen($features, $r));
    }
}
