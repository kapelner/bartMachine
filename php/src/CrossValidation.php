<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * The result of Bart::kFoldCv(): the out-of-fold predictions and the errors of R's k_fold_cv() at every point of the grid, computed by the
 * engine. The errors of regression are null for classification, and those of classification for regression.
 */
final class CrossValidation
{
    /** @var list<float> the error that decides at every point: $oosError */
    public readonly array $errors;

    /**
     * @param Matrix $predictions the out-of-fold prediction for every row of the data (rows) at every point of the grid (columns); for
     *     classification, probabilities
     * @param list<int> $folds the fold of every row, from 0
     * @param ?list<float> $l1Err regression: the sum of the absolute errors at every point (R's L1_err)
     * @param ?list<float> $l2Err regression: the sum of the squared errors (L2_err)
     * @param ?list<float> $rmse regression: the root mean squared error
     * @param ?list<float> $pseudoRsq regression: the pseudo R^2 (PseudoRsq)
     * @param ?list<ConfusionMatrix> $confusionMatrix classification: a confusion matrix per point
     * @param ?list<float> $misclassificationError classification: the share of rows whose class is predicted wrongly, rounded to 3 decimals as in R
     * @param ?list<float> $brierScore classification: the Brier score
     * @param ?list<float> $logLoss classification: the mean negative log likelihood
     * @param list<float> $oosError the error that decides: the RMSE, the check loss of a quantile or what $lossFunction names (for classification the Brier score by default; minus $logDensity)
     * @param ?int $best the point with the smallest $oosError, from 0; null if none is defined
     * @param list<Options> $points the options at every point
     * @param ?list<Matrix> $probabilities for an ordinal response, whose $predictions are the most probable levels, from 0: by point, the out-of-fold probability of every
     *     level (columns, from the lowest) for every row
     * @param ?list<float> $rankedProbabilityScore for an ordinal response, the sum over the cutpoints of the Brier scores of P(y <= level) by point
     * @param ?list<QuantileErrors> $quantileErrors regression of a quantile (Options::$quantile), for which the other errors of a regression are null: the errors at every point
     * @param ?list<float> $logDensity regression with $lossFunction "log_density": the mean log predictive density of the responses at every point (larger is better)
     * @param ?Matrix $pointwiseLogDensity that of every response (rows) at every point (columns), on the scale of y
     */
    public function __construct(
        public readonly Matrix $predictions,
        public readonly array $folds,
        public readonly ?array $l1Err,
        public readonly ?array $l2Err,
        public readonly ?array $rmse,
        public readonly ?array $pseudoRsq,
        public readonly ?array $confusionMatrix,
        public readonly ?array $misclassificationError,
        public readonly ?array $brierScore,
        public readonly ?array $logLoss,
        public readonly array $oosError,
        public readonly ?int $best,
        public readonly array $points,
        public readonly ?array $probabilities = null,
        public readonly ?array $rankedProbabilityScore = null,
        public readonly ?array $quantileErrors = null,
        public readonly ?array $logDensity = null,
        public readonly ?Matrix $pointwiseLogDensity = null,
    ) {
        $this->errors = $oosError;
    }

    /**
     * @param ?array{string, string} $labels
     * @param list<Options> $points
     * @internal
     */
    public static function of(Results $r, ?array $labels, array $points): self
    {
        $of = static fn (string $name): ?array => isset($r[$name]) ? $r->values($name) : null;
        $matrices = null;
        if ($labels !== null) {
            $bytes = $r->matrix('confusion_matrix')->bytes();
            $matrices = array_map(static fn (string $m): ConfusionMatrix => new ConfusionMatrix([$labels[1], $labels[0]], new Matrix(3, 3, $m)),
                str_split($bytes, 72));
        }
        $best = $r->scalar('best');
        return new self($r->matrix('y_hat'), $r->shifted(-1, 'folds')->integers('folds'), $of('L1_err'), $of('L2_err'), $of('rmse'), $of('PseudoRsq'),
            $matrices, $of('misclassification_error'), $of('brier_score'), $of('log_loss'), $r->values('oos_error'), is_nan($best) ? null : (int) $best,
            $points, quantileErrors: isset($r['check_loss'])
                ? array_map(static fn (float ...$e): QuantileErrors => new QuantileErrors(...$e), $of('check_loss'), $of('PseudoR1'), $of('share_below')) : null,
            logDensity: $of('log_density'), pointwiseLogDensity: isset($r['pointwise_log_density']) ? $r->matrix('pointwise_log_density') : null);
    }
}
