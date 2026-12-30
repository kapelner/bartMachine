# Should a warm start be the default? The plan, fixed before the screen (2026-12-30)

- **Question**: `num_warm_start` = 0 today. Is some w > 0 a better default?
- **Split of the data sets** (`split.R`, `split.csv`, made before any fit): 26 of 77 real and 4 of 12 simulated data sets screen; these and 13 + 2 more choose w; the other 38 + 6 judge it and are not touched before.
- **Arms** (`setup.R`): 1 chain, burn-in 250 with w = 0, 5, 15, 30, 60; burn-in 100 with 15 and 60; T5 to T60: the default with as many more draws as the warm start costs in CPU time in the same unit; 4 chains with the same five w.
- **Stage 1, the screen**: all arms, 6 splits or replicates. An arm with w > 0 goes on if, at 1 chain, it is
  - near a: real mean error ratio below 1 by at least 1 SE, and the simulated one not above 1 by more than 2 SE; and
  - near c: CPU time at most 1.5 times the default's, or error below that of the default given the same time (real data, point estimate).
- **If no arm goes on, the study stops with "no".** Losses are reported, but do not stop an arm here.
- **Stage 2**, only then: the arms that went on, 0 and their T arms on the 13 + 2 further data sets, 8 splits; w = the arm with the lowest real error ratio over the whole choosing half that meets a and c there; judged once on the judging half by the full rule (a to d), losses again on 16 new splits.
- **Standard errors** are over data sets, clustered by family (data sets that share records or a generator); per data set with Nadeau and Bengio's correction for splits that share records.
