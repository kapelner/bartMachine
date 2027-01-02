# A sampled number of trees (SizeBART) was studied and is not built

## FINISHED: Algorithm audit of 2027-01
- [x] **SizeBART, a prior on the number of trees (arXiv 2612.32372): no.** A prototype written from the paper passes an exact check, and fails the rule fixed beforehand: on 35 real data sets its error is 6.7% (SE 2.6) above that of 200 trees and no better than that of 50, though it is 14% (4.7) below
      200 trees on 11 simulated functions. The number of trees does not mix (R-hat 2.1 in the median), and with long chains it depends on the start or goes to its upper limit. Patch, rules, scripts and results: `calibration/sizebart/`; GitHub runs 53325328596, 53330809690 and 53333228924.

## ROADMAP
- "Not planned", "Ensemble-structure changes": add SizeBART (arXiv 2612.32372) beside infinite BART, with the reason: studied in `calibration/sizebart/`, worse than 200 fixed trees on real data, and the number of trees does not mix.
