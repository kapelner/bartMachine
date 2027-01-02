# Thinner wrappers: checks that the shared layer makes are no longer repeated in the language packages

## FINISHED: 2.4.0
- [x] Checks in the 13 language packages that repeated one of the shared C/C++ layer are gone: negative `factor_orders` (now checked in `cpp/bart_option_names.hpp`, for Python,
      JavaScript, MATLAB and Ruby), the partial dependence plot of a model with additions to the sampler that is not ordinal (10 packages; Java and C# keep theirs, whose
      exceptions are of another kind than the engine's), `heteroskedastic` with classes in `k_fold_cv` (Julia, Java, Rust, Go), an empty grid of `get_error_density`
      (Rust) and of `k_fold_cv` (Swift). The other messages that several packages write out stay there: they name functions and arguments as the language spells them,
      they guard a conversion or an array length that C does not get, or the engine is not reached on that path.
