# The treatment exempt from the sparse prior in bart_machine_causal()

`../small_effects/` found that the sparse Dirichlet prior shrinks a small average effect, as the treatment is one of the columns among which it
shares out the splits, and that it is the more accurate prior where there is no effect. The question here: does it keep its accuracy with many noise
covariates, without shrinking the effect, if the treatment is exempt from it and has a fixed share of the splits?

**The design and the rule below were written and committed before any result was seen.**

## The prior and its full conditional

Let `s` be the split probabilities, `E` the exempt columns with fixed `s_j = f_j`, `F = sum_E f_j < 1`. The other `m` columns have `s_j = (1 - F) t_j`,
`t ~ Dirichlet(theta b)`, `sum b = 1`, and `theta / (theta + m) ~ Beta(1/2, 1)`, as in the ordinary sparse prior, whose case is `F = 0`.

A node that can split on the columns `A` takes column `j` with probability `s_j / sum_A s`. This is what drawing columns from `s` until one is in `A`
gives. With the failed draws as extra data (Linero 2018), the node contributes `s_j` times the product of the `s_k` of its failed draws, without a
denominator. With `n_j` the number of all draws of column `j`, over all nodes, successes and failures, the likelihood is

    prod_E f_j^n_j  x  prod_(not E) ((1 - F) t_j)^n_j .

Every factor but `t_j^n_j` is constant in `t`, so `t | trees, draws ~ Dirichlet(theta b_j + n_j)` over the columns that are not exempt:

- draws of an exempt column, successes or failures, are dropped, not added to anything;
- the failed draws must still be drawn from all of `s`, exempt columns included: below a split on the treatment, the treatment cannot split again,
  fails with probability `f`, and the number of failures of the other columns depends on it;
- `theta` is drawn given `t`, not `s`: its density has `sum b_j log t_j`, without the `log(1 - F)`, and its grid uses `m`, not the number of all columns.

The Metropolis-Hastings steps use `s` as before. `f` is the share of the draws, so where the treatment cannot split a node, the others share all of it.
The check of this is `calibration/stationarity/exact_check.R` (`ONLY="exempt"`).

## Design

- The 36 settings, seeds and metrics of `../small_effects/`: its data sets bit for bit, 100 per setting, with the estimated propensity score.
- **Added**: the same 18 combinations of assignment, effect and n with p = 100 (95 noise covariates), as 15 noise covariates may show the case for the sparse
  prior too weakly. They are reported apart and never averaged with the 36.
- 5 arms on every data set, with the same seed. The propensity model has no treatment column; it is sparse in all arms but `uniform`.

| arm | covariates | treatment | propensity score |
|---|---|---|---|
| `sparse` | Dirichlet | in it | in it |
| `uniform` (today's default) | equal | equal | equal |
| `exempt_u` | Dirichlet | fixed at 1 / (p + 2) | in the Dirichlet prior |
| `exempt_0.2` | Dirichlet | fixed at 0.2 | in the Dirichlet prior |
| `exempt_u_ps` | Dirichlet | fixed at 1 / (p + 2) | fixed at 1 / (p + 2) |

Why these shares: 1 / (p + 2) is what the treatment has with the uniform prior, so `exempt_u` against `uniform` is the sparsity of the covariates and
nothing else. But it falls with every covariate added, needed or not. 0.2 does not; it is somewhat more than the 1/7 of p = 5. The propensity score stays in the
Dirichlet prior by default because it is an estimate that may be worth nothing (a randomized trial), which the prior can learn; `exempt_u_ps` tests whether
leaving it to the prior costs anything under confounding.

## The rule

An exempt arm A counts as **better than both present settings** if all of these hold (`uniform`, `sparse`: the arms rerun here; differences paired by data set):

1. It does not shrink. Effect 0.5, average over the 12 settings of the 36: `|bias(A)| <= |bias(uniform)| + 0.015` and coverage of at least 0.93; and in the
   setting that was worst for the sparse prior (randomized, n = 200, p = 20) the bias of A minus that of `uniform` is at least -0.06 (the sparse prior: -0.166).
2. Nor with p = 100. Effect 0.5, 6 settings: the bias of A minus that of `uniform` is at least -0.03, and coverage at least 0.92.
3. It gains from sparsity. p = 100, all 18 settings: the squared error of the ATE and the PEHE are both lower than those of `uniform` by at least 2 standard
   errors of the paired difference.
4. It costs nothing against `uniform`. For each effect, 12 settings of the 36: RMSE of the ATE and PEHE at most 1.03 times those of `uniform`.
5. It beats `sparse` where that fails and matches it for large effects. Effect 0.5: squared error lower by at least 2 standard errors. Effect 1.5: RMSE at most
   1.03 times.

With no effect, `sparse` is expected to stay the most accurate, as it shrinks to the truth; that is reported and not required, and rule 4 bounds the loss
against today's default. If 1 to 5 hold, A is a candidate for the default. If 1 to 3 hold but not 4 or 5, it is worth an option, off by default. Otherwise neither.

### Added after the first results were seen

On the first 100 data sets per setting `exempt_u_ps` meets all five rules, but rule 2 only just (coverage 0.922, standard error 0.011, for a bound of 0.92), and it is the one
of three arms that does. So the study is repeated with 100 fresh data sets per setting (replicates 101 to 200), the same arms and the same rule. **The repetition was decided after
seeing the first results; its own results were not known when this was written.** An arm is recommended only if it meets the rule there too.
