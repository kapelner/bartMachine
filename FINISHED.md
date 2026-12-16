# bartMachine finished roadmap items

Roadmap items that are done, moved here from ROADMAP.md. They keep the release and section headings they had there.

| Version | Item | Keeps the core assumption? | Effort | Risk |
|---|---|---|---|---|
| 1.4.5 | `loss_function` for bartMachineCV (done) | Yes | Done | Low |
| 1.4.5 | Over-dispersed starting trees, the `dispersed_starts` option (done) | Yes; only the chains' starting state changes | Done | Low |

## 1.4.5: investigations and options, no change to the model

### Investigate datasets where bartMachine is slower or less accurate

#### Speed

- [x] **Classification was about 1.4-1.7x dbarts.** Cause: `StatUtil.normal_cdf` went through commons-math's
      `Erf.erf` (an incomplete-gamma evaluation, up to 1.5 µs per call), called once per record per iteration for the
      latent variables, per kept draw for the in-sample fit and per test row per draw in prediction; worst with
      imbalanced classes. Done in 1.4.5: Cody's `pnorm`, a dbarts-style rejection sampler for the latent variables,
      and the existing running sum of trees for g(x). 12-18% faster on balanced and moderately imbalanced simulations
      (37% on a letter task in the profiling); accuracy unchanged; classification draws differ from 1.4.4.
      Remaining: classification accepts about twice as many tree proposals as regression (0.50 vs 0.24-0.34) and
      each acceptance materialises the daughters' indices; probably inherent to the probit model.
- [x] **r_treemodel_high_p (p = 1000) was 1.4x dbarts at 50 trees and 2.5x at 200.** Cause: the list of predictors
      a node can split on (`tabulatePredictorsThatCouldBeUsedToSplitAtNode`) was computed on the proposal tree and
      thrown away when the proposal was rejected, so it was rebuilt, scanning about p columns, at almost every
      proposal (38% of samples). Done in 1.4.5, bit-identical: the list is shared with the proposal's clones and
      built without a hash set or a data scan for untied predictors. 1.5-1.9x faster at p = 1000. Remaining: the
      split-value tabulation (`SplitValueRanks`, about 15% of the extra time at p = 1000), whose 16-slot cache rarely
      hits when p is large; an argmax-only pass for untied predictors would save an estimated 5-8%, bit-identically.

### Over-dispersed starting trees

- [x] An option (off by default, so results are bit-identical when off) that starts each chain from trees drawn
      from the tree prior (split with probability alpha (1 + depth)^-beta, split variables from `cov_prior_vec`, split
      values as in the grow step, and leaves drawn from their prior), so that chains start in different places.
      Done in 1.4.5 as `dispersed_starts = FALSE`.
- [x] Results must stay reproducible with a seed and the same for any number of cores when `num_chains` is set:
      draw the starting trees from each chain's own generator.
