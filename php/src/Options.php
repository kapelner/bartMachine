<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The settings of a model: `new Options(numTrees: 100, seed: 1)`. What is not given (null) has the engine's default, which the properties then
 * show. The names are those of R's bartMachine(), whose help says more about each. The engine checks them when a model is built.
 */
final class Options
{
    /** The number of trees */
    public readonly int $numTrees;
    /** The number of iterations of each chain that are thrown away at its start */
    public readonly int $numBurnIn;
    /** The number of draws from the posterior distribution, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000 */
    public readonly int $numSamples;
    /** The number of independent Markov chains; 0 for one per thread. Set it for results that do not depend on the number of threads. */
    public readonly int $numChains;
    /** Every how many iterations after the burn-in a draw is kept */
    public readonly int $thin;
    /** Makes the results reproducible, together with numChains; null: random */
    public readonly ?int $seed;
    /** The probability that the root of a tree is split, in the prior */
    public readonly float $alpha;
    /** How fast that probability falls with depth d: alpha (1 + d)^-beta */
    public readonly float $beta;
    /** How strongly the values of the leaves are shrunk; larger is more. null (the engine's default): 5 with a quantile, else 2 */
    public readonly ?float $k;
    /** The quantile of the prior of the error variance at which its rough estimate lies. Regression only. */
    public readonly float $q;
    /** The degrees of freedom of the prior of the error variance. Regression only. */
    public readonly float $nu;
    /** @var array{float, float, float} the relative probabilities that the sampler proposes to grow, prune and change a tree */
    public readonly array $mhProbSteps;
    /** The number of evenly spaced split values of each predictor; 0 for the values in the data */
    public readonly int $numCuts;
    /** Whether the chains start from trees drawn from the prior instead of from stumps */
    public readonly bool $dispersedStarts;
    /** Whether the change step may pick any split, not only those above two leaves */
    public readonly bool $changeAnyNode;
    /** Whether the shrinkage that k sets is sampled too; k is then its start. null (the engine's default): for classification only */
    public readonly ?bool $sampleK;
    /** Whether the probabilities that predictors are chosen have a sparse prior (Linero 2018): for many predictors of which few matter.
     * null (the default): that of the model, which is true, but false for causal effects, whose small averages it shrinks */
    public readonly ?bool $sparse;
    /** How many of the first burn-in iterations grow every tree anew from its root, which helps with many predictors or strong signals */
    public readonly int $numWarmStart;
    /** With a number such as 30, a factor with more than two levels becomes that many numeric features, each with its levels in a random
     * order, instead of an indicator per level; 0: indicators */
    public readonly int $factorOrders;
    /** Whether the data may have missing values, which then are sent left or right by each split. Otherwise they are an error. */
    public readonly bool $useMissingData;
    /** Whether indicators of missing values become features as well. Needs useMissingData. */
    public readonly bool $missingIndicators;
    /** Whether the kept trees also hold the average response of the training rows in every leaf, for y_avg and the posterior moments of
     * Model::extractRawNodeData(). It changes no draw, and the model file never holds them. */
    public readonly bool $keepLeafYAvg;
    /** ResponseTransform::Log: a regression of log(y), y > 0, whose predictions, intervals and errors of Bart::kFoldCv() are on the scale of y. For
     * Bart::bartMachineExtended(), Bart::bartMachineExtendedCV() and Bart::kFoldCv(); everything else refuses it: give it log(y) as the response. */
    public readonly ResponseTransform $responseTransform;
    /** A probability strictly between 0 and 1: a regression of that quantile of the response instead of its mean, such as 0.5 for the median (quantile BART); null: the mean.
     * For Bart::bartMachineExtended(), which then needs none of its parts, and Bart::kFoldCv(), whose errors are then $quantileErrors; everything else refuses it. Not to be
     * confused with q. */
    public readonly ?float $quantile;
    /** R's nonparametric_errors: the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process mixture of normals,
     * estimated with the trees. For Bart::bartMachineExtended(), with linear covariates or without; everything else refuses it. See ExtendedModel::getErrorDensity(). */
    public readonly bool $nonparametricErrors;
    /** The prior of nonparametric errors, only with nonparametricErrors; null: none of its parts is given */
    public readonly ?ErrorPrior $errorPrior;
    /** Of a heteroskedastic model (heteroskedastic of ExtendedOptions): the share of the burn-in, at least 0 and below 1, in which the trees of the mean are fitted at a
     * constant variance, before the variance forest gives the weights. 0 (the default): none. Models of constant variance refuse it. */
    public readonly float $constantVarianceShare;
    /** From what the rough estimate of the error variance is computed. Regression only. */
    public readonly VarianceEstimate $varianceEstimate;
    /** The rough estimate of the error variance, on the scale of the response squared; null: it is computed. Regression only. */
    public readonly ?float $sigSqEst;
    /** @var ?array<int|string, float> how often the columns of the data are tried for splits, relative to each other: a positive weight per
     * column, in their order or by their names. The features of a factor share its weight. null: equal weights. */
    public readonly ?array $covPriorVec;
    /** @var ?list<list<string>> groups of names of columns: columns interact only within groups. A column may be in several. */
    public readonly ?array $interactionConstraints;

    public function __construct(
        ?int $numTrees = null,
        ?int $numBurnIn = null,
        ?int $numSamples = null,
        ?int $numChains = null,
        ?int $thin = null,
        ?int $seed = null,
        ?float $alpha = null,
        ?float $beta = null,
        ?float $k = null,
        ?float $q = null,
        ?float $nu = null,
        ?array $mhProbSteps = null,
        ?int $numCuts = null,
        ?bool $dispersedStarts = null,
        ?bool $changeAnyNode = null,
        ?bool $sampleK = null,
        ?bool $sparse = null,
        ?int $numWarmStart = null,
        ?int $factorOrders = null,
        ?bool $useMissingData = null,
        ?bool $missingIndicators = null,
        ?VarianceEstimate $varianceEstimate = null,
        ?float $sigSqEst = null,
        ?array $covPriorVec = null,
        ?array $interactionConstraints = null,
        ?bool $keepLeafYAvg = null,
        ?ResponseTransform $responseTransform = null,
        ?float $quantile = null,
        ?bool $nonparametricErrors = null,
        ?ErrorPrior $errorPrior = null,
        ?float $constantVarianceShare = null,
    ) {
        $d = self::defaults();
        $this->numTrees = $numTrees ?? $d->num_trees;
        $this->numBurnIn = $numBurnIn ?? $d->num_burn_in;
        $this->numSamples = $numSamples ?? $d->num_samples;
        $this->numChains = $numChains ?? $d->num_chains;
        $this->thin = $thin ?? $d->thin;
        $this->seed = $seed ?? ($d->has_seed !== 0 ? $d->seed : null);
        $this->alpha = $alpha ?? $d->alpha;
        $this->beta = $beta ?? $d->beta;
        $this->k = $k ?? (is_nan($d->k) ? null : $d->k);
        $this->q = $q ?? $d->q;
        $this->nu = $nu ?? $d->nu;
        if ($mhProbSteps !== null && (count($mhProbSteps) !== 3 || !array_is_list($mhProbSteps))) {
            throw new \InvalidArgumentException('mhProbSteps must be three numbers: for grow, prune and change');
        }
        $this->mhProbSteps = array_map(floatval(...), $mhProbSteps ?? [$d->mh_prob_steps[0], $d->mh_prob_steps[1], $d->mh_prob_steps[2]]);
        $this->numCuts = $numCuts ?? $d->num_cuts;
        $this->dispersedStarts = $dispersedStarts ?? $d->dispersed_starts !== 0;
        $this->changeAnyNode = $changeAnyNode ?? $d->change_any_node !== 0;
        $this->sampleK = $sampleK ?? ($d->sample_k < 0 ? null : $d->sample_k !== 0);
        $this->sparse = $sparse ?? ($d->sparse < 0 ? null : $d->sparse !== 0);
        $this->numWarmStart = $numWarmStart ?? $d->num_warm_start;
        $this->factorOrders = $factorOrders ?? $d->factor_orders;
        $this->useMissingData = $useMissingData ?? $d->use_missing_data !== 0;
        $this->missingIndicators = $missingIndicators ?? $d->missing_indicators !== 0;
        $this->varianceEstimate = $varianceEstimate ?? VarianceEstimate::from($d->s_sq_y);
        $this->sigSqEst = $sigSqEst ?? (is_nan($d->sig_sq_est) ? null : $d->sig_sq_est);
        $this->covPriorVec = $covPriorVec;
        $this->interactionConstraints = $interactionConstraints === null ? null : array_values(array_map(array_values(...), $interactionConstraints));
        $this->keepLeafYAvg = $keepLeafYAvg ?? $d->keep_leaf_y_avg !== 0;
        $this->responseTransform = $responseTransform ?? ResponseTransform::from($d->response_transform);
        if ($quantile !== null && is_nan($quantile)) { // C's "none"
            throw new \InvalidArgumentException('quantile must be strictly between 0 and 1.');
        }
        $this->quantile = $quantile;
        $this->nonparametricErrors = $nonparametricErrors ?? $d->nonparametric_errors !== 0;
        $this->errorPrior = $errorPrior;
        $this->constantVarianceShare = $constantVarianceShare ?? $d->constant_variance_share;
    }

    /**
     * A copy with some settings changed: `$options->with(k: 3, numTrees: 20)`.
     *
     * @param mixed ...$changes by the names of the constructor's arguments; null keeps the value
     */
    public function with(mixed ...$changes): self
    {
        $all = get_object_vars($this);
        foreach ($changes as $name => $value) {
            if (!is_string($name) || !array_key_exists($name, $all)) {
                throw new \InvalidArgumentException("there is no option \"$name\"");
            }
            $all[$name] = $value ?? $all[$name];
        }
        return new self(...$all);
    }

    /**
     * The settings of a bart_options, without its pointers.
     *
     * @internal
     */
    public static function of(CData $o): self
    {
        return new self(numTrees: $o->num_trees, numBurnIn: $o->num_burn_in, numSamples: $o->num_samples, numChains: $o->num_chains, thin: $o->thin,
            seed: $o->has_seed !== 0 ? $o->seed : null, alpha: $o->alpha, beta: $o->beta, k: is_nan($o->k) ? null : $o->k, q: $o->q, nu: $o->nu,
            mhProbSteps: [$o->mh_prob_steps[0], $o->mh_prob_steps[1], $o->mh_prob_steps[2]], numCuts: $o->num_cuts, dispersedStarts: $o->dispersed_starts !== 0,
            changeAnyNode: $o->change_any_node !== 0, sampleK: $o->sample_k < 0 ? null : $o->sample_k !== 0, sparse: $o->sparse < 0 ? null : $o->sparse !== 0,
            numWarmStart: $o->num_warm_start, factorOrders: $o->factor_orders, useMissingData: $o->use_missing_data !== 0,
            missingIndicators: $o->missing_indicators !== 0, varianceEstimate: VarianceEstimate::from($o->s_sq_y),
            sigSqEst: is_nan($o->sig_sq_est) ? null : $o->sig_sq_est, keepLeafYAvg: $o->keep_leaf_y_avg !== 0,
            responseTransform: ResponseTransform::from($o->response_transform), quantile: is_nan($o->quantile) ? null : $o->quantile);
    }

    /**
     * These settings with the best ones of a cross-validation (the first of its table).
     *
     * @internal
     */
    public function withBest(Results $stats, bool $regression): self
    {
        $first = static fn (string $name): float => $stats->values($name)[0];
        $best = $this->with(numTrees: (int) $first('num_trees'), k: $first('k'), alpha: $first('alpha'),
            numCuts: is_nan($first('num_cuts')) ? 0 : (int) $first('num_cuts'));
        return $regression ? $best->with(nu: $first('nu'), q: $first('q')) : $best;
    }

    private static function defaults(): CData
    {
        $ffi = Library::ffi();
        $o = $ffi->new('bart_options');
        $ffi->bart_options_default(FFI::addr($o), FFI::sizeof($o));
        return $o;
    }

    /**
     * The struct for a call about these data.
     *
     * @param list<string> $added the columns that a model built on the fits adds after those of the data, which interaction groups may name
     * @return array{CData, list<CData>} the bart_options, and the arrays it points to, which must be kept as long as it is used
     * @internal
     */
    public function forCall(DataTable $data, bool $classification, array $added = []): array
    {
        $ffi = Library::ffi();
        $o = self::defaults();
        $keep = [];
        $o->classification = $classification ? 1 : 0;
        $o->num_trees = $this->numTrees;
        $o->num_burn_in = $this->numBurnIn;
        $o->num_samples = $this->numSamples;
        $o->num_chains = $this->numChains;
        $o->thin = $this->thin;
        $o->has_seed = $this->seed === null ? 0 : 1;
        $o->seed = $this->seed ?? 0;
        $o->alpha = $this->alpha;
        $o->beta = $this->beta;
        $o->k = $this->k ?? NAN;
        $o->q = $this->q;
        $o->nu = $this->nu;
        foreach ($this->mhProbSteps as $i => $weight) {
            $o->mh_prob_steps[$i] = $weight;
        }
        $o->num_cuts = $this->numCuts;
        $o->dispersed_starts = (int) $this->dispersedStarts;
        $o->change_any_node = (int) $this->changeAnyNode;
        $o->sample_k = $this->sampleK === null ? -1 : (int) $this->sampleK;
        $o->sparse = $this->sparse === null ? -1 : (int) $this->sparse;
        $o->num_warm_start = $this->numWarmStart;
        $o->factor_orders = $this->factorOrders;
        $o->use_missing_data = (int) $this->useMissingData;
        $o->missing_indicators = (int) $this->missingIndicators;
        $o->keep_leaf_y_avg = (int) $this->keepLeafYAvg;
        $o->response_transform = $this->responseTransform->value;
        $o->quantile = $this->quantile ?? NAN;
        $o->nonparametric_errors = (int) $this->nonparametricErrors;
        $o->constant_variance_share = $this->constantVarianceShare;
        $o->error_prior_nu = $this->errorPrior?->nu ?? NAN;
        $o->error_prior_q = $this->errorPrior?->q ?? NAN;
        $o->error_prior_mean_scale = $this->errorPrior?->meanScale ?? NAN;
        $o->error_prior_max_clusters = (float) ($this->errorPrior?->maxClusters ?? NAN);
        $o->error_prior_power = $this->errorPrior?->power ?? NAN;
        $o->error_prior_concentration = $this->errorPrior?->concentration ?? NAN;
        $o->s_sq_y = $this->varianceEstimate->value;
        $o->sig_sq_est = $this->sigSqEst ?? NAN;
        $names = $data->names();
        if ($this->covPriorVec !== null) {
            $weights = $this->covPriorVec;
            if (!array_is_list($weights)) { // by name
                $byName = $weights;
                $weights = [];
                foreach ($names as $name) {
                    if (!array_key_exists($name, $byName)) {
                        throw new \InvalidArgumentException("covPriorVec has no weight for the column \"$name\"");
                    }
                    $weights[] = $byName[$name];
                }
                if (count($byName) !== count($names)) {
                    throw new \InvalidArgumentException('covPriorVec has weights for columns that the data do not have');
                }
            }
            if (count($weights) !== count($names)) {
                throw new \InvalidArgumentException('covPriorVec has ' . count($weights) . ' weights, the data ' . count($names) . ' columns');
            }
            $keep[] = $array = Native::doubles($weights);
            $o->cov_prior_vec = $ffi->cast('const double*', FFI::addr($array));
        }
        if ($this->interactionConstraints) {
            $starts = [0];
            $members = [];
            foreach ($this->interactionConstraints as $group) {
                foreach ($group as $name) {
                    $at = array_search($name, $added, true);
                    $members[] = in_array($name, $names, true) || $at === false ? $data->indexOf($name) : count($names) + $at;
                }
                $starts[] = count($members);
            }
            $keep[] = $first = Native::ints($starts);
            $keep[] = $columns = Native::ints($members);
            $o->num_interaction_groups = count($this->interactionConstraints);
            $o->interaction_group_starts = $ffi->cast('const int32_t*', FFI::addr($first));
            $o->interaction_columns = $ffi->cast('const int32_t*', FFI::addr($columns));
        }
        return [$o, $keep];
    }
}
