import pickle

import numpy as np
import pytest

pytest.importorskip("sklearn")
pd = pytest.importorskip("pandas")
from sklearn.base import clone  # noqa: E402
from sklearn.model_selection import GridSearchCV, cross_val_score  # noqa: E402
from sklearn.pipeline import make_pipeline  # noqa: E402
from sklearn.preprocessing import StandardScaler  # noqa: E402
from sklearn.utils.estimator_checks import parametrize_with_checks  # noqa: E402

import bartmachine  # noqa: E402
from conftest import THREADS  # noqa: E402
from bartmachine.sklearn import BartClassifier, BartRegressor  # noqa: E402

SMALL = dict(num_trees=15, num_burn_in=60, num_samples=80, num_chains=2, random_state=0)


@parametrize_with_checks([BartRegressor(**SMALL), BartClassifier(**SMALL), BartRegressor(use_missing_data=True, **SMALL), BartClassifier(use_missing_data=True, **SMALL)])
def test_the_checks_of_scikit_learn(estimator, check):
    check(estimator)


def test_the_same_model_as_fit(regression, classification):
    for ref, kind in ((regression, BartRegressor), (classification, BartClassifier)):
        options = dict(ref.options)
        seed = options.pop("seed")
        X = pd.DataFrame(ref.X)
        estimator = kind(random_state=seed, n_jobs=THREADS, **options).fit(X, ref.y)
        assert estimator.model_.to_bytes() == ref.bytes
        p = estimator.predict(X) if kind is BartRegressor else estimator.predict_proba(X)[:, 1]
        assert p.tolist() == ref.predictions["mean"]
        assert estimator.calc_credible_intervals(X)[:, 0].tolist() == ref.predictions["credible_lower"]
        assert estimator.bart_machine_get_posterior(X)[0].tolist() == ref.posterior_row1
        assert estimator.feature_importances_.shape == (3,) and estimator.feature_importances_.sum() == pytest.approx(1)
        assert list(estimator.feature_names_in_) == ["x1", "x2", "group"]
        assert pickle.loads(pickle.dumps(estimator)).model_.to_bytes() == ref.bytes
    assert estimator.classes_.tolist() == [0, 1]


def test_in_tools_of_scikit_learn(data):
    X, y = data
    n_jobs = [BartRegressor(n_jobs=n, **SMALL).fit(X, y).predict(X) for n in (None, 2, -1)]
    assert np.array_equal(n_jobs[0], n_jobs[1]) and np.array_equal(n_jobs[0], n_jobs[2])
    assert cross_val_score(make_pipeline(StandardScaler(), BartRegressor(**SMALL)), X, y, cv=3).mean() > 0.7
    search = GridSearchCV(BartRegressor(**SMALL), {"k": [1, 3]}, cv=2).fit(X, y)
    assert search.best_params_["k"] in (1, 3)
    labels = np.where(y > y.mean(), "yes", "no")
    classifier = clone(BartClassifier(**SMALL)).fit(X, labels)
    assert classifier.classes_.tolist() == ["no", "yes"] and classifier.score(X, labels) > 0.85
    assert BartRegressor(**SMALL).fit(X, y).calc_prediction_intervals(X, conf_level=0.9).shape == (len(X), 2)
    assert bartmachine.default_options().keys() - {"seed", "keep_leaf_y_avg", "response_transform", "quantile", "nonparametric_errors", "error_prior", "constant_variance_share"} == BartRegressor().get_params().keys() - {"random_state", "n_jobs"}


def test_factor_orders_importances():
    rng = np.random.default_rng(2)
    X = pd.DataFrame({"a": rng.uniform(size=60), "f": [f"l{i % 6}" for i in range(60)]})
    r = BartRegressor(factor_orders=4, **SMALL).fit(X, X["a"])
    assert r.feature_importances_.shape == (2,) and r.feature_importances_.sum() == pytest.approx(1)


def test_the_checks_of_the_model(data):
    X, y = data
    r = BartRegressor(**SMALL).fit(X, y)
    given = dict(seed=1, k_folds=3, plot=False)
    for name in ("check_calibration", "check_posterior_predictive", "check_systematic_error_regions"):
        assert str(getattr(r, name)(X, **given)) == str(getattr(r.model_, name)(X, **given))
    assert str(r.log_predictive_density(X, seed=1)) == str(r.model_.log_predictive_density(X, seed=1))
    assert str(r.check_extrapolation(X, X + 1, plot=False)) == str(r.model_.check_extrapolation(X, X + 1, plot=False))
    labels = np.where(y > y.mean(), "yes", "no")
    c = BartClassifier(**SMALL).fit(X, labels)
    assert set(c.check_calibration(new_data=X, new_y=labels, plot=False).table["level"]) == {"yes"} and not hasattr(c, "check_posterior_predictive")
