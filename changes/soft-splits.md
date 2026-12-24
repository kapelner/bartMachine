# Soft splits: a prototype for regression behind soft_splits = TRUE

## NEWS: New options
* `bartMachine()` and `build_bart_machine()` have the experimental argument `soft_splits`, a prototype for regression. With `TRUE` every split sends each record partly to the left and partly to
  the right (Linero and Yang 2018), so the fitted function is smooth. Only the prediction functions, `get_sigsqs()`, `print()` and `summary()` work with such a model; everything else stops with an error. The
  default is `FALSE`, which changes no result.
