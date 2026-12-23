# A damaged model file could make a difference of ints overflow

## NEWS: Corrections
* Reading a damaged model file no longer has undefined behaviour in one case (the difference of two positions of its trees could overflow). The file was refused before, too.

## FINISHED: 2.3.0
- [x] **`ForestView::validate()` checks the starts of two trees before it takes their difference.** Found by the fuzzing job of `cpp-checks.yml` (run 51360745036 at 12a08c5, the harness
      `model_file`); a test in `cpp_tests/test_forest.cpp`.
