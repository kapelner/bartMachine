"""A quantile, nonparametric errors, counts and multinomial logit exclude each other, in R's words where R has the combination, and k is by default that of each model."""

import pytest

import bartmachine

N = 60
X = {"x1": [(i * 7 % N) / N for i in range(N)], "x2": [(i * 11 % N) / N for i in range(N)]}
Y = [a + 2 * b + (i % 5) / 10 for i, (a, b) in enumerate(zip(X["x1"], X["x2"]))]
COUNTS = [i % 4 for i in range(N)]
CLASSES = ["abc"[i % 3] for i in range(N)]
SETTINGS = dict(num_trees=5, num_burn_in=10, num_samples=20, num_chains=1, seed=7, num_threads=1)
FREE = dict(nonparametric_errors=True)
NOT_BOTH = r"nonparametric_errors = TRUE does not go with quantile \(its errors are asymmetric Laplace\)\."


@pytest.mark.parametrize("build", [bartmachine.bart_machine, bartmachine.bart_machine_extended])
def test_a_quantile_does_not_go_with_nonparametric_errors(build):
    for options, words in [
        (dict(quantile=0.5, **FREE), NOT_BOTH),
        (dict(quantile=0.5, error_prior={"nu": 5}, **FREE), NOT_BOTH),
        (dict(quantile=0.5, linear_covariates=["x1"], **FREE), NOT_BOTH),
        (dict(quantile=0.5, error_prior={"nu": 5}), "error_prior is only used with nonparametric_errors = TRUE"),
        (dict(quantile=0.5, num_warm_start=2, **FREE), "quantile does not support num_warm_start"),
        (dict(quantile=1.5, **FREE), "strictly between 0 and 1"),
    ]:
        with pytest.raises(ValueError, match=words):
            build(X, Y, **SETTINGS, **options)


def test_neither_goes_with_counts_or_classes():
    for options, of_counts, of_classes in [
        (dict(quantile=0.5), "quantile", "quantile is for regression: y must be numeric"),
        (FREE, "nonparametric_errors", "nonparametric_errors"),
        (dict(error_prior={"nu": 5}), "error_prior", "error_prior"),
    ]:
        for family in ("poisson", "negative_binomial"):
            with pytest.raises(ValueError, match=of_counts):
                bartmachine.bart_machine_count(X, COUNTS, family=family, **SETTINGS, **options)
        for method in ("logit", "probit_independent"):
            with pytest.raises(ValueError, match=of_classes):
                bartmachine.bart_machine(X, CLASSES, multiclass_method=method, **SETTINGS, **options)
            with pytest.raises(ValueError, match=of_classes):
                bartmachine.bart_machine_multiclass(X, CLASSES, multiclass_method=method, **SETTINGS, **options)


def test_the_default_of_k():
    fits = {
        "count": lambda **k: bartmachine.bart_machine_count(X, COUNTS, **SETTINGS, **k),
        "logit": lambda **k: bartmachine.bart_machine(X, CLASSES, multiclass_method="logit", **SETTINGS, **k),
        "nonparametric errors": lambda **k: bartmachine.bart_machine(X, Y, **SETTINGS, **FREE, **k),
        "quantile": lambda **k: bartmachine.bart_machine(X, Y, quantile=0.5, **SETTINGS, **k),
    }
    for name, fit in fits.items():
        default, two, five = (fit(**k).to_bytes() for k in ({}, {"k": 2}, {"k": 5}))
        assert two != five and default == (five if name == "quantile" else two), name


def test_every_kind_is_read_from_a_file(tmp_path):
    for kind, model in {
        "count": bartmachine.bart_machine_count(X, COUNTS, **SETTINGS),
        "multiclass_logit": bartmachine.bart_machine(X, CLASSES, multiclass_method="logit", **SETTINGS),
        "quantile": bartmachine.bart_machine(X, Y, quantile=0.5, **SETTINGS),
        "nonparametric_errors": bartmachine.bart_machine(X, Y, **FREE, **SETTINGS),
    }.items():
        path = tmp_path / f"{kind}.bart"
        path.write_bytes(model.to_bytes())
        again = bartmachine.bart_machine_load(path)
        assert type(again) is type(model) and again.to_bytes() == model.to_bytes()
