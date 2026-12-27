<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The plots of the R package bartMachine, drawn by the engine: each method gives a Figure, which becomes an image of any size.
 *
 *     Plots::plotYVsYhat($model, $x, $y, Plots::PREDICTION)->savePng('fit.png', 800, 600);
 *
 * sigsqs and mh_acceptance of plotConvergenceDiagnostics() need a model that was built in this script: neither a file of a model nor serialize() holds the
 * record of the sampler.
 */
final class Plots
{
    /** No intervals in plotYVsYhat() */
    public const NONE = 0;
    /** Credible intervals, of the expected response */
    public const CREDIBLE = 1;
    /** Prediction intervals, of a new response */
    public const PREDICTION = 2;

    private function __construct()
    {
    }

    /**
     * @param callable(FFI, CData): int $builder gets the library and where the figure goes
     */
    private static function build(callable $builder): Figure
    {
        $ffi = Library::ffi();
        $out = $ffi->new('bart_figure*');
        Native::check($builder($ffi, FFI::addr($out)));
        return new Figure($out);
    }

    private static function sameLength(int $n, ?array ...$arrays): void
    {
        foreach ($arrays as $a) {
            if ($a !== null && count($a) !== $n) {
                throw new \InvalidArgumentException('the arrays have different lengths');
            }
        }
    }

    /**
     * The normal QQ plot of residuals, with the p-value of the Shapiro-Wilk test of normality (R's check_assumption_error_normality()).
     *
     * @param list<float> $residuals the response less its prediction, per row
     */
    public static function checkAssumptionErrorNormality(array $residuals): Figure
    {
        $r = Native::doubles(array_values($residuals));
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_residuals_qq($r, count($residuals), $out));
    }

    /**
     * Residuals against the fitted values or the response, to see whether their spread is the same everywhere.
     *
     * @param list<float> $x the fitted values or the response, per row
     * @param list<float> $residuals the response less its prediction, per row
     * @param bool $xIsFitted whether $x are the fitted values, for the label
     */
    public static function checkAssumptionHomoskedasticity(array $x, array $residuals, bool $xIsFitted = true): Figure
    {
        self::sameLength(count($x), $residuals);
        $a = Native::doubles(array_values($x));
        $r = Native::doubles(array_values($residuals));
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_residuals_vs($a, $r, count($x), (int) $xIsFitted, $out));
    }

    /**
     * R's plot_convergence_diagnostics(): sigma^2 (regression only) and the share of accepted proposals by iteration of every chain, and the numbers of nodes
     * and the depths of the trees by posterior draw. A model that was loaded has no record of the
     * sampler, which sigsqs and mh_acceptance need: ask for the others only.
     *
     * @param list<string> $plots which figures to draw, by R's names; the others are null
     */
    public static function plotConvergenceDiagnostics(Model $model, array $plots = ['sigsqs', 'mh_acceptance', 'num_nodes', 'tree_depths']): ConvergencePlots
    {
        foreach ($plots as $plot) {
            if (!in_array($plot, ['sigsqs', 'mh_acceptance', 'num_nodes', 'tree_depths'], true)) {
                throw new \InvalidArgumentException("there is no plot \"$plot\"; the plots are sigsqs, mh_acceptance, num_nodes and tree_depths");
            }
        }
        $asked = static fn (string $plot): bool => in_array($plot, $plots, true);
        return new ConvergencePlots($asked('sigsqs') && !$model->isClassification ? self::sigsqs($model) : null,
            $asked('mh_acceptance') ? self::acceptance($model) : null, $asked('num_nodes') ? self::treeNumNodes($model) : null,
            $asked('tree_depths') ? self::treeDepths($model) : null);
    }

    private static function sigsqs(Model $model): Figure
    {
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_sigsqs($model->handle(), $out));
    }

    private static function acceptance(Model $model): Figure
    {
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_acceptance($model->handle(), $out));
    }

    private static function treeNumNodes(Model $model): Figure
    {
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_tree_num_nodes($model->handle(), $out));
    }

    private static function treeDepths(Model $model): Figure
    {
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_tree_depths($model->handle(), $out));
    }

    /**
     * Fitted against actual values of a regression model on data, with its intervals (R's plot_y_vs_yhat()).
     *
     * @param list<int|float> $y the response, per row
     * @param int $intervals Plots::NONE, Plots::CREDIBLE or Plots::PREDICTION
     * @param float $confLevel the probability of the intervals
     */
    public static function plotYVsYhat(Model $model, DataTable $data, array $y, int $intervals = self::CREDIBLE, float $confLevel = 0.95): Figure
    {
        $ends = match ($intervals) {
            self::NONE => null,
            self::CREDIBLE => $model->calcCredibleIntervals($data, $confLevel),
            self::PREDICTION => $model->calcPredictionIntervals($data, $confLevel),
            default => throw new \InvalidArgumentException('intervals must be Plots::NONE, Plots::CREDIBLE or Plots::PREDICTION'),
        };
        return self::plotYVsYhatOf($y, $model->predict($data), $ends, $intervals, $confLevel, true);
    }

    /**
     * Fitted against actual values from numbers of your own.
     *
     * @param list<int|float> $y the response, per row
     * @param list<float> $yHat its prediction, per row
     * @param ?Intervals $ends the intervals of the predictions; null with Plots::NONE
     * @param int $intervals what they are: Plots::NONE, Plots::CREDIBLE or Plots::PREDICTION
     * @param float $confLevel their probability, for the title
     * @param bool $inSample whether the rows are the training data, for the title
     */
    public static function plotYVsYhatOf(array $y, array $yHat, ?Intervals $ends, int $intervals, float $confLevel = 0.95, bool $inSample = true): Figure
    {
        if ($intervals !== self::NONE && $ends === null) {
            throw new \InvalidArgumentException('there are no intervals');
        }
        $ends = $intervals === self::NONE ? null : $ends;
        self::sameLength(count($y), $yHat, $ends?->lower, $ends?->upper);
        $a = Native::doubles(array_values($y));
        $b = Native::doubles(array_values($yHat));
        $lower = $ends === null ? null : Native::doubles($ends->lower);
        $upper = $ends === null ? null : Native::doubles($ends->upper);
        return self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_y_vs_yhat($a, $b, $lower, $upper, count($y), $intervals, $confLevel, (int) $inSample, $out));
    }

    /**
     * The histogram of the draws of sigma^2, with a credible interval (R's get_sigsqs(plot_hist = TRUE)). Regression only.
     *
     * @param bool $sigma whether to show sigma instead of sigma^2
     */
    public static function sigsqsHistogram(Model $model, float $confLevel = 0.95, bool $sigma = false): Figure
    {
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_sigsq_histogram($model->handle(), $confLevel, (int) $sigma, $out));
    }

    /**
     * The inclusion proportions of the features, with error bars over the models (R's investigate_var_importance()).
     *
     * @param VariableImportance|MulticlassImportance $importance the result of Bart::investigateVarImportance() or MulticlassModel::investigateVarImportance(), whose
     *     averages over the forests are drawn without error bars
     * @param int $numVarPlot the most features to show, the most important ones; 0 for all
     */
    public static function investigateVarImportance(VariableImportance|MulticlassImportance $importance, int $numVarPlot = 0): Figure
    {
        if ($importance instanceof MulticlassImportance) {
            return self::multiclassVariableImportance($importance, $numVarPlot);
        }
        $p = count($importance->featureNames);
        [$names, $keep] = DataTable::texts($importance->featureNames);
        $mean = Native::doubles($importance->mean());
        $sd = Native::doubles($importance->sd());
        $figure = self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_var_importance($names, $mean, $sd, $p, $importance->inclusion->rows, $numVarPlot <= 0 ? $p : $numVarPlot, $out));
        unset($keep);
        return $figure;
    }

    /**
     * The pairs of features that interact most, with error bars over the models (R's interaction_investigator()).
     *
     * @param Interactions $interactions the result of Bart::interactionInvestigator()
     * @param int $numVarPlot the most pairs to show; 0 for all
     */
    public static function interactionInvestigator(Interactions $interactions, int $numVarPlot = 0): Figure
    {
        $ffi = Library::ffi();
        $p = count($interactions->featureNames);
        [$names, $keep] = DataTable::texts($interactions->featureNames);
        $mean = self::matrix($ffi, $interactions->mean);
        $sd = self::matrix($ffi, $interactions->sd);
        $show = $numVarPlot <= 0 ? intdiv($p * ($p + 1), 2) : $numVarPlot;
        $figure = self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_interactions($names, $mean, $sd, $p, $interactions->numReplicates, $show, $out));
        unset($keep);
        return $figure;
    }

    /**
     * Partial dependence from numbers of your own.
     *
     * @param list<int|float> $values the values of the feature
     * @param Matrix $averages the result of Model::pdPlot(): a row per value and a column per draw
     * @param string $feature the name of the feature, for the label
     * @param bool $classification whether the model is one for classification, whose averages are on the probit scale
     * @internal
     */
    public static function pdPlotOf(array $values, Matrix $averages, string $feature, bool $classification, float $confLevel = 0.95): Figure
    {
        if ($averages->rows !== count($values)) {
            throw new \InvalidArgumentException('there must be a row of averages per value');
        }
        $ffi = Library::ffi();
        $v = Native::doubles(array_values($values));
        $a = self::matrix($ffi, $averages);
        Native::text($feature, 'the name of the feature');
        return self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_partial_dependence($v, count($values), $a, $averages->columns, $confLevel, $feature, (int) $classification, $out));
    }

    /**
     * Partial dependence of the probability of every class on a feature, a panel per class with one scale (R's pd_plot() of a multiclass model).
     *
     * @param list<int|float> $values the values of the feature
     * @param array<string, Matrix> $averages the result of MulticlassModel::pdPlot()
     * @param string $feature the name of the feature, for the label
     * @internal
     */
    public static function pdPlotMulticlass(array $values, array $averages, string $feature, float $confLevel = 0.95): Figure
    {
        $bytes = '';
        $columns = 0;
        foreach ($averages as $matrix) {
            if ($matrix->rows !== count($values)) {
                throw new \InvalidArgumentException('there must be a row of averages per value for every class');
            }
            $columns = $matrix->columns;
            $bytes .= $matrix->bytes();
        }
        Native::text($feature, 'the name of the feature');
        [$labels, $keep] = DataTable::texts(array_map(strval(...), array_keys($averages)));
        $v = Native::doubles(array_values($values));
        $a = Native::doubles($bytes === '' ? [] : Native::unpackDoubles($bytes));
        $figure = self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_multiclass_partial_dependence($v, count($values), $a, $columns, $labels,
            count($averages), $confLevel, $feature, $out));
        unset($keep);
        return $figure;
    }

    private static function multiclassVariableImportance(MulticlassImportance $importance, int $numVarPlot = 0): Figure
    {
        $p = count($importance->featureNames);
        [$names, $keep] = DataTable::texts($importance->featureNames);
        $mean = Native::doubles($importance->mean);
        $figure = self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_multiclass_var_importance($names, $mean, $p, $numVarPlot <= 0 ? $p : $numVarPlot, $out));
        unset($keep);
        return $figure;
    }

    /** The multiclass Brier scores of the models of permuted data and that of the model itself (R's cov_importance_test() of a multiclass model). */
    public static function covImportanceTestMulticlass(PermutationTest $test, string $title = 'bartMachine omnibus test for covariate importance (multiclass)'): Figure
    {
        $fits = Native::doubles($test->permutedFits);
        Native::text($title, 'the title');
        return self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_multiclass_permutation_test($test->fit, $fits, count($test->permutedFits), $test->pValue, $title, $out));
    }

    /** The ranked probability scores of the models of permuted data and that of the model itself (R's cov_importance_test() of an ordinal model). */
    public static function covImportanceTestOrdinal(PermutationTest $test, string $title = 'bartMachine omnibus test for covariate importance'): Figure
    {
        $fits = Native::doubles($test->permutedFits);
        Native::text($title, 'the title');
        return self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_ordinal_permutation_test($test->fit, $fits, count($test->permutedFits), $test->pValue, $title, $out));
    }

    /**
     * The error by the number of trees (R's rmse_by_num_trees()).
     *
     * @param list<int> $numTrees the numbers of trees
     * @param Matrix $rmses the result of Bart::rmseByNumTrees(): a row per replicate and a column per number of trees
     * @param bool $inSample whether the errors are those on the training data, for the title
     */
    public static function rmseByNumTrees(array $numTrees, Matrix $rmses, bool $inSample = false): Figure
    {
        if ($rmses->columns !== count($numTrees)) {
            throw new \InvalidArgumentException('there must be a column of errors per number of trees');
        }
        $ffi = Library::ffi();
        $counts = Native::ints(array_values($numTrees));
        $errors = self::matrix($ffi, $rmses);
        return self::build(static fn (FFI $ffi, CData $out): int =>
            $ffi->bart_plot_rmse_by_num_trees($counts, count($numTrees), $errors, $rmses->rows, (int) $inSample, $out));
    }

    /**
     * The fits of the models of permuted data and that of the model itself (R's cov_importance_test() and linearity_test()).
     *
     * @param PermutationTest $test the result of Bart::covImportanceTest()
     * @param bool $classification whether the models are for classification
     * @param int $numRows the number of rows of the data
     */
    public static function covImportanceTest(
        PermutationTest $test,
        bool $classification,
        int $numRows,
        string $title = 'bartMachine omnibus test for covariate importance',
    ): Figure {
        $fits = Native::doubles($test->permutedFits);
        Native::text($title, 'the title');
        return self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_permutation_test(
            $test->fit,
            $fits,
            count($test->permutedFits),
            $test->pValue,
            (int) $classification,
            $numRows,
            $title,
            $out
        ));
    }

    /**
     * The inclusion of every feature with the cutoffs of the local and the global rules, in two panels (R's var_selection_by_permute()).
     *
     * @param VariableSelection $selection the result of Bart::varSelectionByPermute()
     * @param int $numVarPlot the most features to show; 0 for all
     */
    public static function varSelectionByPermute(VariableSelection $selection, int $numVarPlot = 0): Figure
    {
        $features = $selection->featureNames;
        $p = count($features);
        $chosen = [];
        foreach ([$selection->local, $selection->globalMax, $selection->globalSe] as $rule) { // the engine's order
            foreach ($features as $feature) {
                $chosen[] = in_array($feature, $rule, true) ? 1 : 0;
            }
        }
        [$names, $keep] = DataTable::texts($features);
        $inclusion = Native::doubles($selection->inclusion);
        $flags = Native::ints($chosen);
        $local = Native::doubles($selection->localCutoffs);
        $globalSe = Native::doubles($selection->globalSeCutoffs);
        $figure = self::build(static fn (FFI $ffi, CData $out): int => $ffi->bart_plot_variable_selection(
            $names,
            $p,
            $inclusion,
            $flags,
            $local,
            $selection->globalMaxCutoff,
            $globalSe,
            $numVarPlot <= 0 ? $p : $numVarPlot,
            $out
        ));
        unset($keep);
        return $figure;
    }

    /** The numbers of a matrix as C wants them: column by column, as the matrix has them. */
    private static function matrix(FFI $ffi, Matrix $matrix): CData
    {
        $bytes = $matrix->bytes();
        $out = $ffi->new('double[' . max(1, intdiv(strlen($bytes), 8)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($out, $bytes, strlen($bytes));
        }
        return $out;
    }
}
