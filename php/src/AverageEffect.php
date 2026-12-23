<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** An average causal effect, a row of WrapperModel::tidy() and BcfModel::tidy(). */
final class AverageEffect
{
    /**
     * @param string $term ATE, ATT or ATC
     * @param float $estimate the posterior mean
     * @param float $stdError the posterior standard deviation
     * @param float $confLow the lower end of the credible interval
     * @param float $confHigh its upper end
     * @param int $n the number of units averaged
     */
    public function __construct(
        public readonly string $term,
        public readonly float $estimate,
        public readonly float $stdError,
        public readonly float $confLow,
        public readonly float $confHigh,
        public readonly int $n,
    ) {
    }

    /**
     * @return list<self>
     * @internal R's tidy() of what a causal model says of its average effects
     */
    public static function of(Results $s, float $confLevel): array
    {
        if (!isset($s['att_draws'])) {
            throw new \InvalidArgumentException('tidy() needs a model that was fitted in this script: a file does not hold the draws of its average effects');
        }
        $n = $s->integers('num_averaged');
        // the ate_draws of a causal forest are over all units; R summarizes those over the units of its averages
        [$ate, $att, $atc] = [$s->values(isset($s['averaged_ate_draws']) ? 'averaged_ate_draws' : 'ate_draws'), $s->values('att_draws'), $s->values('atc_draws')];
        $rows = [];
        foreach ($ate as $g => $draw) {
            array_push($rows, $draw, $att[$g], $atc[$g]); // draw by draw
        }
        $out = Library::ffi()->new('double[12]');
        Native::check(Library::ffi()->bart_summarize_draws(Native::doubles($rows), 3, count($ate), $confLevel, $out));
        $effects = [];
        foreach (['ATE', 'ATT', 'ATC'] as $i => $term) {
            $effects[] = new self($term, $out[$i], $out[3 + $i], $out[6 + $i], $out[9 + $i], $n[$i]);
        }
        return $effects;
    }

    /**
     * @param array<int|float> $treatment
     * @return array<string, list<float>>
     * @internal R's augment() of what fitting a causal model gave
     */
    public static function augment(Results $fit, array $treatment): array
    {
        if (!isset($fit['mu_0'])) {
            throw new \InvalidArgumentException('augment() needs a model that was fitted in this script: a loaded model does not know its training rows');
        }
        [$mu0, $mu1] = [$fit->values('mu_0'), $fit->values('mu_1')];
        if (count($treatment) !== count($mu0)) {
            throw new \InvalidArgumentException('the treatment has ' . count($treatment) . ' values, the training data ' . count($mu0) . ' rows');
        }
        $treatment = array_map(floatval(...), array_values($treatment));
        $out = ['treatment' => $treatment, 'fitted' => array_map(static fn (float $z, float $a, float $b): float => $z === 1.0 ? $b : $a, $treatment, $mu0, $mu1),
            'mu_0' => $mu0, 'mu_1' => $mu1, 'cate' => $fit->values('cate_mean')];
        foreach (['cate_sd', 'cate_lower', 'cate_upper', 'flagged'] as $name) {
            $out[$name] = $fit->values($name);
        }
        return $out;
    }
}
