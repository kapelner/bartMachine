# The speed benchmark compares the same settings

## FINISHED: 2.3.0
- [x] `scripts/speed` timed the defaults of both commits, so 2.3.0 against 2.2.0 (run 51980425111: 48% slower) compared different models, and since it always asked for 1,000 iterations it did not time the 1,500 that a classification keeps by default. Every operation is now timed
      with the old and with the new defaults given to both commits, which the verdict is about, and with the defaults that each commit ships, which is reported without a verdict.
