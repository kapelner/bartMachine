# var_selection_by_permute() for two classes gives R's result in every language

## NEWS: Other
* The packages for the other 13 languages select variables by permutation (`var_selection_by_permute()`) with models of R's settings, and so with R's numbers for the same seed and
  number of threads: one chain for a regression and one per thread for a classification, at most 250 iterations of burn-in and at least 100 samples, whatever the options say. They took the
  chains, the burn-in and the samples of the options before, as R never did.

## FINISHED: The other languages: what R does that they don't yet
- [x] **The chains of `var_selection_by_permute()` in the other languages** (asked by the user, 2026-12-24; found by comparing the MCP servers): `bart::select_variables()` built its models with
      the options as they were, where R's `permutation_settings()` sets chains, burn-in, samples and the prior; the versions for ordinal models and by cross-validation did as R already. All now share
      `selecting_spec()`. Evidence: `select.*` in `bindings/reference/studies/{regression,classification}.txt`, by R, which `cpp_tests/test_studies.py` compares with `==` through the C
      interface, also with other chains, burn-in and samples among the options.

## ROADMAP
- None.
