# bartmachine

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation and partial dependence. The package is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) for Python: NumPy in and out, pandas and scikit-learn if you use them.

```python
import bartmachine

model = bartmachine.bart_machine(X, y, seed=1, num_chains=4)
model.predict(X_new)
model.calc_prediction_intervals(X_new, conf_level=0.9)
```

```{toctree}
:maxdepth: 2

guide
vignette
api
```

The [vignette](vignette) is the counterpart of the R package's vignette: the same sections, data and seeds, and the same numbers.

To cite the package, see the end of the [guide](guide).
