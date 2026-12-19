"""Writes docs/vignette.ipynb, the counterpart of R's vignette (bartMachine/vignettes/bartMachine.Rnw), without outputs.

    python docs/make_vignette.py           # then docs/check_vignette.py runs it and compares its numbers with R's

The overview of BART and the appendix are copied from bindings/vignette/theory.md, never written here."""
import json
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent
THEORY = (HERE.parent.parent / "bindings" / "vignette" / "theory.md").read_text()
_body = THEORY.split("-->", 1)[1]
_first, _appendix = _body.split("\n# Sampling to Modify Tree Structure", 1)
_appendix = "# Sampling to Modify Tree Structure" + _appendix
THEORY_OVERVIEW = _first.strip()
THEORY_APPENDIX = _appendix.strip()

cells = []


def md(text):
    cells.append({"cell_type": "markdown", "id": f"cell{len(cells)}", "metadata": {}, "source": text.strip("\n")})


def code(text, r_line=None):
    metadata = {} if r_line is None else {"r_line": r_line}
    cells.append({"cell_type": "code", "id": f"cell{len(cells)}", "metadata": metadata, "execution_count": None, "outputs": [], "source": text.strip("\n")})


md(r"""
# bartmachine: the vignette in Python

This notebook is the counterpart, for the Python package `bartmachine`, of the vignette of the R package bartMachine (Kapelner and Bleich 2016,
*Journal of Statistical Software* 70(4), <https://doi.org/10.18637/jss.v070.i04>, brought up to date for version 2.3.0). It has the same sections,
data, settings and seeds, with Python code. The engine is the same C++ code in both languages, so every number below equals the number that R's
vignette prints: `docs/check_vignette.py` runs this notebook and compares them. Where the Python package lacks a function of R's, the text says so.

## Introduction

Ensemble-of-trees methods such as random forests and stochastic gradient boosting are popular choices for forecasting in regression and
classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) depart from them in that they rest on a Bayesian
probability model rather than a pure algorithm. bartMachine implements BART in C++, with many features for data analysis: credible and prediction
intervals, convergence diagnostics, variable importance and permutation tests, interaction detection, variable selection (Bleich et al. 2014),
informed priors on covariates, missing data (Kapelner and Bleich 2015), and models that can be saved and read in every language of the package.

`bartmachine` puts that engine behind NumPy. Data are NumPy arrays, pandas data frames or dicts of columns; columns of text and pandas categoricals
are factors. pandas, scikit-learn and matplotlib are used if they are there; this vignette uses pandas, matplotlib, and SciPy for two classical tests
that R's summary of a model prints.

```
pip install bartmachine                 # once the package is on PyPI
pip install pandas matplotlib scipy     # what this vignette uses besides
```

From a checkout of the repository, with a C++17 compiler and CMake: `python3 bindings/vendor.py python/engine`, then `pip install ./python`.

To cite the package or this vignette, please cite the article above.
""")

md("# Overview of BART\n\n" + THEORY_OVERVIEW.split("\n", 1)[1])

md(r"""
# Speed, threads and chains

The engine is parallelized with OpenMP: a model's Gibbs chains run on separate threads, and so do the blocks of records of predictions and
intervals, and the many models of cross-validation, the permutation tests and variable selection. Each chain draws `num_samples / num_chains`
(rounded up) posterior samples after its own burn-in of `num_burn_in` iterations; the samples of all chains are pooled.

In R, the number of cores is set once for the session (`set_bart_machine_num_cores(4)`), and a model built without `num_chains` gets one chain per
core. In Python every call that computes takes `num_threads` (by default as many as there are processors), and the number of chains is an option of
the model, `num_chains`, which is 1 unless given. **The number of threads never changes a result; the number of chains does.** R's vignette runs on 4
cores, so every model below that R builds with its default number of chains is built here with `num_chains=4`, and the models that R's functions
build with one chain (the fold models of cross-validation for regression, and the models on permuted responses for variable selection) get
`num_chains=1`. With a `seed` and `num_chains`, a model is the same on every machine, for any number of threads, and in every language.

Every long call can be stopped with Ctrl+C (`KeyboardInterrupt`), and a `progress` function can report on it or stop it. Models are freed by the
garbage collector. The memory cache of R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it.
""")

md(r"""
# Features for regression

## Computing parameters

We load the package. The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`), written by R with 17 significant digits
so that every language reads the same numbers. The automobile data (from the UCI Machine Learning Repository, $n = 201$, first explored by Kibler et
al. 1989) has 25 features and the log price of each car; we drop the rows with missing values for now (41 rows, retained later). R drops the levels of
a factor that no remaining row has; a pandas categorical made from the remaining values has only those.
""")

code(r"""
from pathlib import Path
import hashlib, urllib.request
import numpy as np
import pandas as pd
import matplotlib
matplotlib.rcParams["figure.dpi"] = 80
import bartmachine as bm

DATA = Path("../../bindings/vignette/data")   # from python/docs

NUMBERS = {}   # the numbers that docs/check_vignette.py compares with R's, by the line of the block of R's vignette
def check(line, **values):
    for name, v in values.items():
        v = list(v) if isinstance(v, list) and v and isinstance(v[0], str) else np.asarray(v, dtype=float).ravel().tolist()
        NUMBERS.setdefault(str(line), {})[name] = v

def read(name):
    # a data frame whose columns of text are categoricals with the levels that its rows have
    d = pd.read_csv(DATA / name)
    for column in d.columns:
        if not pd.api.types.is_numeric_dtype(d[column]):
            d[column] = pd.Categorical(d[column])
    return d

def complete(d):
    # the rows without missing values, with the levels that they have (R's na.omit() with its factors refit)
    d = d.dropna().reset_index(drop=True)
    for column in d.columns:
        if isinstance(d[column].dtype, pd.CategoricalDtype):
            d[column] = d[column].cat.remove_unused_categories()
    return d

automobile = complete(read("automobile.csv"))
y = automobile["log_price"].to_numpy()
X = automobile.drop(columns="log_price")
bm.__version__, bm.engine_version(), X.shape
""")

md(r"""
## Model building

The default hyperparameters follow Chipman et al. (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$, the GROW /
PRUNE / CHANGE steps with probabilities 28% / 28% / 44%, 250 burn-in iterations and 1,000 posterior samples. `bm.default_options()` lists them all.
""")

code(r"""
bart_machine = bm.fit(X, y, seed=1, num_chains=4)
bart_machine
""")

md(r"""
R's `print` of a model summarizes it. The Python model has the parts; the function below puts them together as R does: the estimate of $\sigma^2$ by
ordinary least squares that sets the prior of $\sigma^2$ (computed here with NumPy, as the engine computes it: the variance of the residuals with
divisor $n - 1$), the average of the $\sigma^2$ draws (by the engine's reduction, which adds in the same order as R's, so that the bits match), their split $\hat{R}$ over the chains, and the in-sample errors with the Shapiro-Wilk test of
normality and the $t$-test of zero mean of the residuals (SciPy).
""")

code(r"""
from scipy import stats
from bartmachine._core import reduce   # the engine's sums and means (x, of_rows, mean, skip_nan): R's bit for bit

def design(model, X):
    # the model's features as numbers: numeric columns, a 0/1 column per level of a factor and, for missing_indicators, per column with missing values
    columns = {}
    for name in X.columns:
        if isinstance(X[name].dtype, pd.CategoricalDtype):
            for level in X[name].cat.categories:
                columns[f"{name}_{level}"] = np.where(X[name].isna(), np.nan, X[name] == level)
        else:
            columns[name] = X[name].to_numpy(dtype=float)
        columns[f"M_{name}"] = X[name].isna().to_numpy(dtype=float)
    return np.column_stack([columns[feature] for feature in model.features])

def ols_residuals(model, X, y):
    # of least squares, with a missing value replaced by the mean of its column, as the engine computes them for the prior of sigma^2
    F = np.column_stack([np.ones(len(y)), design(model, X)])
    F = np.where(np.isnan(F), np.nanmean(F, axis=0), F)
    return y - F @ np.linalg.lstsq(F, y, rcond=None)[0]

def summary(model, X, y, line):
    e = y - model.predict(X)
    errors = bm.regression_errors(y, model.predict(X))   # by the engine, as R's
    r = model.convergence()
    check(line, sig_sq_est=np.var(ols_residuals(model, X, y), ddof=1), sigsq=reduce(model.sigsqs, False, True, False)[0], rhat=r.rhat,
          L1=errors["L1_err"], L2=errors["L2_err"], rmse=errors["rmse"], rsq=errors["PseudoRsq"], shapiro=stats.shapiro(e).pvalue,
          ttest=stats.ttest_1samp(e, 0).pvalue)
    print(f"bartmachine for regression: n = {len(y)}, p = {len(model.features)}, {model.num_trees} trees, {model.num_chains} chains, "
          f"{model.num_burn_in} burn-in and {model.num_samples} posterior samples")
    print(f"sigsq est for y beforehand: {np.var(ols_residuals(model, X, y), ddof=1):.3f}")
    print(f"avg sigsq estimate after burn-in: {reduce(model.sigsqs, False, True, False)[0]:.5f}")
    print(f"split R-hat for sigsq: {r.rhat:.3f} ({model.num_chains} chains)")
    print(f"in-sample statistics: L1 = {errors['L1_err']:.2f}, L2 = {errors['L2_err']:.2f}, rmse = {errors['rmse']:.2f}, "
          f"Pseudo-Rsq = {errors['PseudoRsq']:.4f}")
    print(f"p-val for shapiro-wilk test of normality of residuals: {stats.shapiro(e).pvalue:.5f}")
    print(f"p-val for zero-mean noise: {stats.ttest_1samp(e, 0).pvalue:.5f}")

summary(bart_machine, X, y, 599)
""", r_line=599)

md(r"""
The model has 41 features, as in R: the numeric columns and one indicator per level of each factor. The split $\hat{R}$ above 1.01 says that the
chains disagree (see "Multiple chains and convergence diagnostics" below). Normality of the residuals is rejected at the 5% level; the next sections
look at it more closely, for a better model.

Out-of-sample statistics come from $k$-fold cross-validation. `bm.cross_validate` returns the out-of-fold predictions of every point of a grid of
hyperparameters (here one point, the defaults), for a comparison by any loss. As R's `k_fold_cv`, it draws the folds from the seed; for a regression
R builds the fold models with one chain, so we give `num_chains=1`.
""")

code(r"""
cv = bm.cross_validate(X, y, num_folds=10, seed=1, num_chains=1)
oos = bm.regression_errors(y, cv.predictions[:, 0])   # L1, L2, RMSE and pseudo-R^2, by the engine as R's
check(651, y_hat=cv.predictions[:, 0], **oos)
print(cv.predictions[:7, 0].round(6))
{name: round(float(value), 7) for name, value in oos.items()}
""", r_line=651)

md(r"""
The pseudo-$R^2$ is lower out of sample than in sample, so the model overfits slightly (the training sets of cross-validation are also 10% smaller).
Folds can also be given, as `folds` (the fold of every row).

How the number of trees $m$ affects the out-of-sample error is shown by `bm.rmse_by_num_trees`, which builds models with each number of trees on
random splits of the data. R's figure was made with 200 replicates and up to 5,000 trees, which takes about an hour; below are the package's defaults
(up to 200 trees, 4 replicates), with R's settings for these models.
""")

code(r"""
rmses = bm.rmse_by_num_trees(X, y, seed=1, num_chains=4)
rmses.plot();
""")

md(r"""
The error falls quickly up to about $m = 50$ and only slowly after that, which is why 50 is the default.

Other hyperparameters may help. R's `bartMachineCV` builds the model with the lowest out-of-fold RMSE (5 folds) over a grid that crosses
$m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. The Python package has no such function, but
`cross_validate` does the work: a grid can be a list of points, which pairs $\nu$ with $q$, and the winner is then fitted with `fit`. As in R, the folds
come from the seed, the fold models of a regression have one chain, and settings that differ only in $(\nu, q)$ share one model per fold whose draws
are reweighted. The list is in R's order (the number of trees varying fastest), so that ties go the same way.
""")

code(r"""
NU_Q = [(3, 0.9), (3, 0.99), (10, 0.75)]

def cv_model(X, y, k_cvs=(2, 3, 5), num_trees_cvs=(50, 200), alpha_cvs=(0.95,), seed=1, **options):
    points = [dict(num_trees=m, nu=nu, q=q, k=k, alpha=alpha)
              for alpha in alpha_cvs for k in k_cvs for nu, q in NU_Q for m in num_trees_cvs]
    cv = bm.cross_validate(X, y, points, num_folds=5, seed=seed, num_chains=1, **options)
    rmse = np.array([bm.regression_errors(y, column)["rmse"] for column in cv.predictions.T])
    best = int(np.argmin(rmse))
    cv_stats = pd.DataFrame(points).assign(oos_error=rmse).sort_values("oos_error", kind="stable")
    model = bm.fit(X, y, seed=seed, num_chains=4, **points[best], **options)
    return model, points[best], cv_stats

bart_machine_cv, best, cv_stats = cv_model(X, y)
check(737, k=best["k"], nu=best["nu"], q=best["q"], num_trees=best["num_trees"])
best
""", r_line=737)

md(r"""
The cross-validated model has more trees. Its in-sample errors are lower than those of the default model, and its out-of-sample errors are slightly
lower (this slightly favors it, as its hyperparameters were chosen on the same data):
""")

code(r"""
cv = bm.cross_validate(X, y, num_folds=10, seed=1, num_chains=1, k=2, nu=3, q=0.99, num_trees=200)
check(761, **bm.regression_errors(y, cv.predictions[:, 0]))
{name: round(float(value), 7) for name, value in bm.regression_errors(y, cv.predictions[:, 0]).items()}
""", r_line=761)

md(r"""
The hyperparameter $\alpha$ of the tree prior can be cross-validated too. Here we add the value 0.5, which favors smaller trees; the lowest
out-of-fold RMSE at each value of $\alpha$:
""")

code(r"""
_, _, cv_stats_alpha = cv_model(X, y, alpha_cvs=(0.5, 0.95))
check(776, min_oos_error=cv_stats_alpha.groupby("alpha")["oos_error"].min())
print(cv_stats_alpha.groupby("alpha")["oos_error"].min().to_string(float_format="%.7f"))
""", r_line=776)

md(r"""
The default wins on these data. Each additional value multiplies the number of models built (here 36 points instead of 18). R's `bartMachineCV` can
also search ranges of hyperparameters at random, by successive halving or by Bayesian optimization (`search`); the Python package has only the grid.
The options `sample_k`, which draws $k$ along with the trees (by default for classification only), and the others of R's version 2.3.0 are options of `fit`.

Predictions are made with `predict`. Below are those for the first seven observations.
""")

code(r"""
check(828, y_hat=bart_machine_cv.predict(X.iloc[:7]))
bart_machine_cv.predict(X.iloc[:7]).round(6)
""", r_line=828)

md(r"""
## Assumption checking

The mean-centeredness of the noise is the $t$-test of the summary above. Normality and heteroskedasticity are assessed by a QQ plot and a plot of
the residuals against the fitted values (R's `check_bart_error_assumptions`); the title of the QQ plot has the $p$ value of the Shapiro-Wilk test.
""")

code(r"""
bart_machine_cv.plot_error_assumptions(X, y);
""", r_line=851)

md(r"""
The Shapiro-Wilk test just does not reject normality at the 5% level ($p = 0.06$); the QQ plot shows a mild departure, mostly in the lower tail, and
the residual plot shows little evidence of heteroskedasticity.

R's `linearity_test` checks an assumption of the *linear* model: it fits a linear model, builds a BART model on its residuals and runs the omnibus
test of "Variable effects" on that model; if the residuals can be predicted from the predictors, the relationship is not linear. In Python it is two
calls: the residuals of least squares on the model's features, and `bm.permutation_test` without columns, which permutes the response. (R computes
the residuals in its engine; NumPy's least squares can differ from them in the last digits, which here changes no number that is shown.)
""")

code(r"""
residuals = ols_residuals(bart_machine, X, y)
linearity = bm.permutation_test(X, residuals, num_permutations=100, seed=1, num_chains=4)
check(891, pval=linearity.p_value)
linearity.p_value
""", r_line=891)

md(r"""
None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals, which gives the smallest $p$ value
possible with 100 permutations, $1/101$. So a linear model misses part of the relationship between the features and the log price.

BART also requires convergence of its Gibbs sampler, which can be inspected visually:
""")

code(r"""
bart_machine_cv.plot_convergence_diagnostics();
""", r_line=911)

md(r"""
Top left: $\sigma^2$ by iteration, the burn-in of the first chain and then the post-burn-in iterations of the four chains, with their average and a 95%
band. Top right: the share of accepted Metropolis-Hastings proposals across the trees, by iteration. Bottom: the average number of nodes and the
average depth of the trees, by iteration. Each plot seems to show a stationary process.

## Multiple chains and convergence diagnostics

The option `num_chains` sets the number of chains. Each has its own burn-in of `num_burn_in` iterations and draws `num_samples / num_chains`
(rounded up) samples, which are pooled. With `dispersed_starts=True`, each chain starts from trees drawn from the prior instead of from stumps. When the
training set is large, several chains with fewer draws each are preferable to one long chain (Tan, Brooks and Roy 2024).

We illustrate with the Friedman function of "Informed prior information on covariates" below, with $n = 500$ and $p = 10$ predictors, five of
which are noise. R draws the data with its own random numbers (`set.seed(12)`), which no other language has, so they are read from the file that R
wrote.
""")

code(r"""
friedman = pd.read_csv(DATA / "friedman_chains.csv")
y_fr = friedman["y"].to_numpy()
X_fr = friedman.drop(columns="y")
bart_machine_fr = bm.fit(X_fr, y_fr, num_chains=4, dispersed_starts=True, seed=1)
c = bart_machine_fr.convergence()
check(972, sigsq_rhat=c.rhat, sigsq_ess_bulk=c.ess_bulk, sigsq_ess_tail=c.ess_tail)
print(f"{bart_machine_fr.num_chains} chains of {bart_machine_fr.num_samples // bart_machine_fr.num_chains} post burn-in draws each")
print(f"sigsq  R-hat {c.rhat:.3f}  ESS bulk {c.ess_bulk:.0f}  ESS tail {c.ess_tail:.0f}")
""", r_line=972)

md(r"""
`convergence()` gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for the draws of
$\sigma^2$ (for classification, of the number of leaves). R's `bart_machine_convergence_diagnostics` reports them also for the number of leaves and for
$f(\boldsymbol{x})$ at 50 training rows, with Geweke's $z$-scores; the Python package does not have that function. Here the chains clearly disagree: the default 250
burn-in iterations are not enough for chains that start far apart. A longer burn-in and longer chains are the remedy when $\hat{R}$ is large. The plot
shows the slow descent of $\sigma^2$ in the first chain:
""")

code(r"""
bart_machine_fr.plot_convergence_diagnostics();
""")

md(r"""
With `thin=k`, a chain runs $k$ Gibbs iterations after burn-in for every draw it keeps, so the same number of draws covers a longer stretch of the
chain, at about $k$ times the sampling time but the same memory and prediction time:
""")

code(r"""
bart_machine_thin = bm.fit(X_fr, y_fr, num_chains=4, dispersed_starts=True, thin=20, seed=1)
c = bart_machine_thin.convergence()
check(1086, sigsq=[c.rhat, c.ess_bulk, c.ess_tail])
pd.DataFrame({"rhat": [c.rhat], "ess_bulk": [c.ess_bulk], "ess_tail": [c.ess_tail]}, index=["sigsq"]).round(2)
""", r_line=1086)

md(r"""
$\hat{R}$ fell from 1.17 to 1.11 and the effective sample sizes rose, with the same 1,000 draws. The chains still do not agree fully, so thinning does
not replace a longer burn-in. With `num_warm_start=5`, the first 5 burn-in iterations draw every tree from the root down (He and Hahn 2023), a faster
way to a good start.

## Credible intervals and prediction intervals

The posterior draws give credible intervals for $f(\boldsymbol{x})$, the conditional expectation, and, combined with the normal noise, prediction intervals for
a new response: the posterior predictive distribution is an equal mixture of normal distributions, one per posterior sample, and the interval has
its quantiles as ends. For the 100th observation of the training data:
""")

code(r"""
check(1136, ci=bart_machine_cv.credible_intervals(X.iloc[[99]], coverage=0.95))
check(1144, pi=bart_machine_cv.prediction_intervals(X.iloc[[99]], coverage=0.95))
print(bart_machine_cv.credible_intervals(X.iloc[[99]], coverage=0.95).round(2))
print(bart_machine_cv.prediction_intervals(X.iloc[[99]], coverage=0.95).round(2))
""", r_line=1136)

md(r"""
Both return a matrix with a row per observation and its lower and upper ends. The prediction interval is wider, since it includes the noise.
`posterior` returns the draws of $f(\boldsymbol{x})$ themselves (rows $\times$ 1,000), from which any posterior summary can be computed.

How often the intervals contain their target can be checked when $f$ is known. We use the model of the Friedman function above and 10,000 new
observations (drawn by R with `set.seed(13)`, read from its file), and plot the first 500:
""")

code(r"""
test = pd.read_csv(DATA / "friedman_intervals_test.csv")
y_test, f_test = test["y"].to_numpy(), test["f"].to_numpy()
X_test = test.drop(columns=["y", "f"])
ci = bart_machine_fr.credible_intervals(X_test)
print(np.mean((ci[:, 0] <= f_test) & (f_test <= ci[:, 1])))
pred = bart_machine_fr.prediction_intervals(X_test)
print(np.mean((pred[:, 0] <= y_test) & (y_test <= pred[:, 1])))
check(1182, coverage=np.mean((ci[:, 0] <= f_test) & (f_test <= ci[:, 1])))
check(1189, coverage=np.mean((pred[:, 0] <= y_test) & (y_test <= pred[:, 1])))
""", r_line=1182)

code(r"""
import matplotlib.pyplot as plt
fig, axes = plt.subplots(1, 2, figsize=(12, 5.5))
bart_machine_fr.plot_y_vs_yhat(X_test.iloc[:500], f_test[:500], intervals="credible", in_sample=False, ax=axes[0])
bart_machine_fr.plot_y_vs_yhat(X_test.iloc[:500], y_test[:500], intervals="prediction", in_sample=False, ax=axes[1])
axes[0].set_xlabel("True f(x)"); axes[1].set_xlabel("Actual y");
""")

md(r"""
The 95% credible intervals contain the true $f(\boldsymbol{x})$ for 95.46% of the new observations, and the 95% prediction intervals contain the new response for
96.70%. Blue dots mark intervals that contain the value on the horizontal axis, red crosses those that do not.

**Warning: use several chains for intervals.** With one chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data
sets of the Friedman function, 95% intervals from one chain contained the true $f(\boldsymbol{x})$ only 89% of the time for $n = 250$ and 85% for $n = 1{,}000$,
against 97% with `num_chains=4` and the same total number of draws. Since `num_chains` is 1 by default in Python, give it whenever intervals matter.

## Variable importance

The inclusion proportion of a predictor is the share of all splitting rules of the posterior draws that split on it. `bm.var_importance` averages them
over several models (R's `investigate_var_importance`), with 20 trees each so that the predictors compete for the splits, and the options of the model:
""")

code(r"""
model_options = dict(k=2, nu=3, q=0.99, num_chains=4, seed=1)    # those of bart_machine_cv, besides its number of trees
importance = bm.var_importance(X, y, num_replicates=20, **model_options)
importance.plot(num_plot=len(importance.features)).set_size_inches(12, 5)
""", r_line=1283)

md(r"""
The segments atop the bars are 95% confidence intervals. Predictors with inclusion proportions of zero have only one value. With
`count_trees=True` (R's `type = "trees"`), the function instead counts, for each predictor, the trees that split on it at least once, so that
predictors that trees split on repeatedly count for less:
""")

code(r"""
vi = bm.var_importance(X, y, count_trees=True, num_replicates=5, **model_options)
top = pd.Series(vi.mean).sort_values(ascending=False, kind="stable").head(5)
check(1312, props=top, names=list(top.index))
pd.Series(vi.mean).sort_values(ascending=False, kind="stable").head(5).round(3)
""", r_line=1312)

md(r"""
The counts per posterior draw are `split_counts()` of a model.

## Variable effects

Does $\boldsymbol{x}_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column $\boldsymbol{x}_j$, which
destroys any relationship between it and $\boldsymbol{y}$, build a model of the permuted data, and record its "null" pseudo-$R^2$. Repeating this gives a null
distribution; the $p$ value is the share of the samples, the model's own counted with them, whose pseudo-$R^2$ is at least as large: if $b$ of $B$ are,
$p = (b + 1) / (B + 1)$ (Phipson and Smyth 2010). For a set of covariates, their rows are permuted together, which keeps their collinearity (a factor's
indicators are permuted as a unit); permuting $\boldsymbol{y}$ instead tests all covariates at once (the omnibus test). The models of the null samples have the
settings of the model that is tested, including its number of chains:
""")

code(r"""
top_10 = ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"]
cv_options = dict(model_options, num_trees=200)
tests = {"width": bm.permutation_test(X, y, "width", **cv_options),
         "body_style": bm.permutation_test(X, y, "body_style", **cv_options),
         "the 10 most split-on": bm.permutation_test(X, y, top_10, **cv_options),
         "all covariates": bm.permutation_test(X, y, **cv_options)}
check(1415, pvals=[test.p_value for test in tests.values()])
{name: round(float(test.p_value), 3) for name, test in tests.items()}
""", r_line=1415)

code(r"""
fig, axes = plt.subplots(2, 2, figsize=(12, 9))
for ax, (name, test) in zip(axes.ravel(), tests.items()):
    test.plot(ax=ax, title=name)
""")

md(r"""
The bars are the pseudo-$R^2$ of the 100 null samples and the blue line that of the model. `width` has no significant effect ($p = 0.98$), even though
it is among the most important variables by inclusion proportions: this is an easy prediction problem with many collinear predictors, and when `width`
is permuted the model recovers its information from `length`, `curb_weight` and the other size-related predictors. `body_style` is not significant
either ($p = 0.41$). The ten most important variables together have an effect ($p = 0.03$), but not a strong one, because the statistic is the
*in-sample* pseudo-$R^2$, and a model of 200 trees fits its training data closely whatever its predictors are. A large $p$ value is no proof that a
variable is useless. The omnibus test is significant ($p < 0.01$). R's `stop_alpha`, which ends a test early, is not in the Python package.

## Partial dependence

The partial dependence function of Friedman (2001), $f_j(\boldsymbol{x}_j) = \mathbb{E}_{\boldsymbol{x}_{-j}}[f(\boldsymbol{x}_j, \boldsymbol{x}_{-j})]$, is estimated by
$\hat{f}_j(\boldsymbol{x}_j) = \frac{1}{n}\sum_{i=1}^n \hat{f}(\boldsymbol{x}_j, \boldsymbol{x}_{-j,i})$, the average prediction over the training rows when $\boldsymbol{x}_j$ is set to a value in
all of them; quantiles of the same average over the posterior draws give credible bands. As R's `pd_plot`, we evaluate it at the 5%, 10%, 20%, ...,
90% and 95% quantiles of the predictor:
""")

code(r"""
fig, axes = plt.subplots(1, 2, figsize=(12, 5))
for ax, feature in zip(axes, ["horsepower", "stroke"]):
    values = np.unique(np.quantile(X[feature], bm.plots.PD_QUANTILES))
    bart_machine_cv.plot_partial_dependence(X, feature, values, ax=ax)
horsepower = np.quantile(X["horsepower"], [0.05, 0.95])
prices = np.exp(reduce(bart_machine_cv.partial_dependence(X, "horsepower", horsepower), True, True, False))   # the means over the draws, as R's
check(1505, prices=prices)
prices.round(-1)
""", r_line=1505)

md(r"""
Over most of the range of `horsepower`, the price is predicted to rise by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the
partial dependence at the 5% and 95% quantiles), all else held constant. `stroke` has a very small, nonlinear effect. `partial_dependence` returns the
average for every posterior draw (values $\times$ draws), for custom plots; R's `prop_data`, a random share of the rows, is a subset of the rows here.

## Incorporating missing data

With `use_missing_data=True`, the trees send missing values left or right ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and
Bleich 2015), and `missing_indicators=True` adds an indicator of missingness for each column that has missing values. We now use all 201 cars:
""")

code(r"""
automobile_all = read("automobile.csv")
y = automobile_all["log_price"].to_numpy()
X = automobile_all.drop(columns="log_price")
bart_machine = bm.fit(X, y, use_missing_data=True, missing_indicators=True, seed=1, num_chains=4)
print(f"Missing data feature ON: n = {len(y)}, p = {len(bart_machine.features)}")
summary(bart_machine, X, y, 1562)
""", r_line=1562)

md(r"""
(For the least-squares estimate of $\sigma^2$ in the summary, a missing value is replaced by the mean of its column, as the engine does.) There are 41 more observations, and $p$
has increased from 41 to 50. The nine new features are two levels of `engine_location` and two of `fuel_system` that appear only in rows with
missing values, and five indicators of missingness:
""")

code(r"""
complete_features = bm.fit(complete(automobile_all).drop(columns="log_price"), complete(automobile_all)["log_price"].to_numpy(), num_samples=10, num_burn_in=10, seed=1).features
new_features = [f for f in bart_machine.features if f not in complete_features]
check(1592, names=new_features)
new_features
""", r_line=1592)

md(r"""
Missing data are also handled in prediction, and missingness widens the credible intervals. For the rest of this section we use a model without the
indicators. Suppose that `curb_weight` and `symboling` were unavailable for the 20th car:
""")

code(r"""
bart_machine = bm.fit(X, y, use_missing_data=True, seed=1, num_chains=4)
x_star = X.iloc[[19]].copy()
print(bart_machine.credible_intervals(x_star).round(2))
check(1627, ci=bart_machine.credible_intervals(x_star))
x_star[["curb_weight", "symboling"]] = np.nan
print(bart_machine.credible_intervals(x_star).round(2))
check(1635, ci=bart_machine.credible_intervals(x_star))
""", r_line=1627)

md(r"""
To impute missing values instead, do so before calling `fit`.

## Variable selection

The procedures of Bleich et al. (2014) compare the inclusion proportions of the features (averaged over 10 models of 20 trees) with their null
distribution over 100 models of permuted responses, by three rules: Local (each feature against its own null distribution), Global Max (against the
maximum over all features) and Global SE (against a band of its own null mean and standard deviation with a multiplier shared by all). As R, the
models of permuted responses get one chain, and the options of the model:
""")

code(r"""
vs = bm.select_variables(X, y, options=dict(use_missing_data=True, seed=1, num_chains=1))
by_share = lambda names: sorted(names, key=lambda name: -vs.inclusion_proportions[name])
check(1665, names=by_share(vs.local))
check(1672, names=by_share(vs.global_max))
check(1678, names=by_share(vs.global_se))
print(by_share(vs.local))
print(by_share(vs.global_max))
print(by_share(vs.global_se))
""", r_line=1665)

code(r"""
vs.plot(num_plot=30).set_size_inches(12, 9)
""")

md(r"""
The top panel shows the Local rule: a feature is chosen (a solid dot) if its proportion exceeds its green threshold. The bottom panel shows the Global
Max threshold (red line) and the Global SE thresholds (blue); features chosen by Global SE only are stars. R's `var_selection_by_permute_cv`, which
chooses among the three rules by cross-validation, is not in the Python package.

## Informed prior information on covariates

Covariates believed to influence the response can a priori be proposed more often for splitting rules (Bleich et al. 2014). We use the Friedman (1991)
function,

$$y = 10\sin(\pi x_1 x_2) + 20(x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim N(0, \sigma^2),$$

with $\sigma = 1$, the five predictors that matter and 95 that do not, 500 observations for training and 500 for testing (drawn by R with
`set.seed(11)`). The weights are normalized internally into probabilities; the five true covariates get ten times the weight of the others:
""")

code(r"""
p, p0 = 5, 95
prior = [10] * p + [1] * p0
train = pd.read_csv(DATA / "friedman_informed_train.csv")
test = pd.read_csv(DATA / "friedman_informed_test.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
ytest, Xtest = test["y"].to_numpy(), test.drop(columns="y")
rmse = lambda model, X, y: bm.regression_errors(y, model.predict(X))["rmse"]

bart_machine = bm.fit(X, y, sparse=False, seed=1, num_chains=4)
bart_machine_informed = bm.fit(X, y, cov_prior_vec=prior, sparse=False, seed=1, num_chains=4)
print(rmse(bart_machine, Xtest, ytest))
print(rmse(bart_machine_informed, Xtest, ytest))
check(1811, rmse=rmse(bart_machine, Xtest, ytest))
check(1820, rmse=rmse(bart_machine_informed, Xtest, ytest))
""", r_line=1811)

md(r"""
A properly informed prior improves the out-of-sample predictions substantially. (Both fits fix the weights with `sparse=False`; see below for the
default.) Which predictors matter is often unknown. It can be learned: with `sparse=True`, the default since version 2.3.0 of the engine, the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on, and
`cov_prior_vec` gives their prior means:
""")

code(r"""
bart_machine_sparse = bm.fit(X, y, sparse=True, seed=1, num_chains=4)
print(rmse(bart_machine_sparse, Xtest, ytest))
check(1838, rmse=rmse(bart_machine_sparse, Xtest, ytest))
""", r_line=1838)

md(r"""
R also reports the posterior means of the weights (`bart_machine_sparse$fit$split_probs`), which single out the five predictors that matter; the
Python model does not expose them. Their inclusion proportions tell the same story:
""")

code(r"""
pd.Series(bart_machine_sparse.inclusion_proportions()).sort_values(ascending=False, kind="stable").head(7).round(3)
""")

md(r"""
By default, the indicators of the levels of a factor share the weight of one column. With `factor_orders=30`, every factor with more than two levels is
represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random sets of levels (as in
flexBART, Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree, in bartMachine's definition, if one is split on below the other along a path from the root to a leaf; the counts
are summed over the trees and the posterior draws. `bm.interactions` averages them over several models (R's `interaction_investigator`). On the
Friedman function with 10 covariates (500 observations, drawn by R with `set.seed(12)`), averaged over 25 models of 20 trees:
""")

code(r"""
train = pd.read_csv(DATA / "friedman_interactions_train.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
bart_machine = bm.fit(X, y, seed=1, num_chains=4)
interactions = bm.interactions(X, y, num_replicates=25, seed=1, num_chains=4)
interactions.plot(num_plot=10).set_size_inches(12, 5)
""", r_line=1897)

md(r"""
The interaction of $x_1$ and $x_2$ is the most important one and far ahead of all others: the model captures the single true interaction, the term
$\sin(\pi x_1 x_2)$. The segments atop the bars are 95% confidence intervals; `interactions.mean` and `interactions.sd` have the numbers.

## Interaction constraints

The option `interaction_constraints` restricts which predictors may interact: a list of groups of columns (names, or numbers from 0 in Python). Below
splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
unconstrained, and a group of one predictor makes its effect additive. Allowing only the interaction of $x_1$ and $x_2$, and comparing with the default
model on 1,000 test observations:
""")

code(r"""
test = pd.read_csv(DATA / "friedman_interactions_test.csv")
ytest, Xtest = test["y"].to_numpy(), test.drop(columns="y")
bart_machine_constrained = bm.fit(X, y, interaction_constraints=[["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed=1, num_chains=4)
print(rmse(bart_machine, Xtest, ytest))
print(rmse(bart_machine_constrained, Xtest, ytest))
check(1960, rmse=rmse(bart_machine, Xtest, ytest))
check(1971, rmse=rmse(bart_machine_constrained, Xtest, ytest))
""", r_line=1960)

md(r"""
The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the out-of-sample performance, as an
informed prior does.

## Split values from a grid

By default the split value of a rule is drawn from the distinct values of the predictor in the node. With `num_cuts`, it is drawn from a grid of that
many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a linear
effect (drawn by R with `set.seed(2)`):
""")

code(r"""
train = pd.read_csv(DATA / "heavy_tailed_train.csv")
test = pd.read_csv(DATA / "heavy_tailed_test.csv")
bart_machine_default = bm.fit(train.drop(columns="y"), train["y"], seed=2, num_chains=4)
bart_machine_grid = bm.fit(train.drop(columns="y"), train["y"], num_cuts=100, seed=2, num_chains=4)
print(rmse(bart_machine_default, test.drop(columns="y"), test["y"].to_numpy()))
print(rmse(bart_machine_grid, test.drop(columns="y"), test["y"].to_numpy()))
check(1997, rmse=rmse(bart_machine_default, test.drop(columns="y"), test["y"].to_numpy()))
check(2013, rmse=rmse(bart_machine_grid, test.drop(columns="y"), test["y"].to_numpy()))
""", r_line=1997)

md(r"""
The RMSE here is dominated by a few extreme observations; for predictors without heavy tails the grid is neutral or slightly worse, so it is not the
default.

## Additions to the sampler

R's vignette next shows the additions to the sampler of version 2.3.0: a linear part and random intercepts, censored responses, ordinal responses,
heteroskedastic BART and Bayesian causal forests. The bindings do not wrap them yet, so they are left out here: each is a subsection of R's
vignette ("A Linear Part and Random Intercepts", "Censored Responses", "Ordinal Responses", "Heteroskedastic BART", "Bayesian Causal Forests").

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ somewhat.
Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model). R's
`bartMachineArr` builds `R` models (10 by default) with the settings of a given model; `bm.fit_array` builds the same models from the data and the
options, the first being the model of `bm.fit`, and `bm.average_prediction` averages their predictions as R's `predict_bartMachineArr`. On the Friedman
data with 10 covariates and the 1,000 test observations of "Interaction constraints":
""")

code(r"""
train = pd.read_csv(DATA / "friedman_interactions_train.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
bart_machine_arr = bm.fit_array(X, y, 10, seed=1, num_chains=4)   # R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bm.average_prediction(bart_machine_arr, Xtest)
check(2285, rmse=np.sqrt(np.mean((y_hat_arr - ytest) ** 2)))
np.sqrt(np.mean((y_hat_arr - ytest) ** 2))
""", r_line=2285)

md(r"""
The RMSE is lower than that of the single model (above), at ten times the cost.

## Saving models, and reading them in every language

A model is saved in the engine's own file format, which every language of bartMachine reads: R with `bart_machine_load` (and writes with
`bart_machine_save`), and the packages for JavaScript, Ruby, MATLAB, Julia and the others. For the same data, options and seed every language writes
the same bytes, and a loaded model predicts bit for bit as the saved one did. This is the counterpart of R's "Model persistence" and "Backwards
compatibility" sections (R's `saveRDS` and its own export format concern R alone). Pickling works as well, and keeps the labels of the classes.
""")

code(r"""
bart_machine = bm.fit(X, y, seed=1, num_chains=4)   # R's bartMachine(X, y, seed = 1), on the Friedman data above
import tempfile
path = Path(tempfile.mkdtemp()) / "bart_demo.bart"
bart_machine.save(path)                             # R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bm.load(path)                              # R's bart_machine_load("bart_demo.bart"), in this or any other language
size, same = path.stat().st_size / 1e6, np.array_equal(loaded.predict(X.iloc[:4]), bart_machine.predict(X.iloc[:4]))
check(2319, y_hat=loaded.predict(X.iloc[:4]))
check(2396, size=size, same=same)
print(loaded.predict(X.iloc[:4]).round(6))
print(size, same)
""", r_line=2319)

md(r"""
The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. The file has the
trees, the $\sigma^2$ draws and how new data are made into the model's features; it has neither the training data nor the labels of the classes of a classification (give them to `load`). A loaded model predicts and
gives intervals, but functions that need the training data, and the plots of the sampler's record, need the model to be fitted again.
""")

md(r"""
## Reproducibility

The option `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021) started from the
seed. With `num_chains` given, a seeded model is identical for any number of threads: its draws, predictions, intervals and probabilities are the same.
The seed also determines everything that the functions of many models draw: folds, permutations, replicates.
""")

code(r"""
bm4 = bm.fit(X, y, num_chains=4, seed=1, num_threads=4)
bm1 = bm.fit(X, y, num_chains=4, seed=1, num_threads=1)
check(2480, same=np.array_equal(bm4.predict(X), bm1.predict(X)))
np.array_equal(bm4.predict(X), bm1.predict(X))
""", r_line=2480)

md(r"""
Without a seed, models get a random seed and differ from run to run. A model with a given seed is the same on every platform and in every language.

# Features for classification

The data are the 332 Pima women of `Pima.te` (R package MASS), of whom 109 were diagnosed with diabetes, with seven continuous predictors. MASS is
under the GPL, so the data are not copied into this repository: the code downloads them from the Rdatasets collection the first time and checks that
they are the very data that R's vignette uses.
""")

code(r"""
PIMA_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
PIMA_SHA256 = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
pima_file = DATA / "downloaded" / "Pima.te.csv"
if not pima_file.exists():
    pima_file.parent.mkdir(exist_ok=True)
    urllib.request.urlretrieve(PIMA_URL, pima_file)
digest = hashlib.sha256(pima_file.read_bytes()).hexdigest()
if digest != PIMA_SHA256:
    raise RuntimeError(f"{PIMA_URL} has changed: SHA-256 {digest}, expected {PIMA_SHA256}")
pima = pd.read_csv(pima_file).drop(columns="rownames")
X = pima.drop(columns="type")
y = pima["type"].to_numpy()
pd.Series(y).value_counts()
""")

md(r"""
Building a classification model has the same parameters except $q$ and $\nu$, since there is no $\sigma^2$. In R, the probabilities are those of the
first level of the response factor, "No", the *target*; in Python, those of the second class in sorted order unless `positive_class` says otherwise, so
we give `positive_class="No"`. Since version 2.3.0 a classification draws $k$ along with the trees by default (`sample_k`), so every model finds its own $k$, and R's
`bartMachineCV` for classification keeps $k = 2$ as the start and chooses $m \in \{50, 200\}$ by the out-of-fold Brier score
(the mean squared difference between the predicted probability and the 0/1 outcome); its fold models have one chain per core (4).
""")

code(r"""
def cv_model_classification(X, y, k_cvs=(2,), num_trees_cvs=(50, 200), seed=1, **options):
    points = [dict(num_trees=m, k=k) for k in k_cvs for m in num_trees_cvs]
    cv = bm.cross_validate(X, y, points, num_folds=5, seed=seed, num_chains=4, **options)
    target = (y == options["positive_class"]).astype(float)
    brier = np.array([bm.classification_errors(target, column)["brier_score"] for column in cv.predictions.T])
    best = int(np.argmin(brier))
    cv_stats = pd.DataFrame(points).assign(oos_error=brier).sort_values("oos_error", kind="stable")
    return bm.fit(X, y, seed=seed, num_chains=4, **points[best], **options), points[best], cv_stats

bart_machine_cv, best, cv_stats = cv_model_classification(X, y, positive_class="No")
check(2533, k=best["k"], num_trees=best["num_trees"])
best
""", r_line=2533)

code(r"""
def confusion_matrix(counts, classes=("No", "Yes")):
    # R's table, from the counts of the engine (actual x predicted, the class of the probabilities first)
    counts = np.asarray(counts, dtype=float)
    table = np.zeros((3, 3))
    table[:2, :2] = counts
    table[:2, 2] = [counts[0, 1] / counts[0].sum(), counts[1, 0] / counts[1].sum()]        # model errors: of each actual class
    table[2, :2] = [counts[1, 0] / counts[:, 0].sum(), counts[0, 1] / counts[:, 1].sum()]  # use errors: of each predicted class
    table[2, 2] = (counts[0, 1] + counts[1, 0]) / counts.sum()
    return pd.DataFrame(table, index=[f"actual {c}" for c in classes] + ["use errors"],
                        columns=[f"predicted {c}" for c in classes] + ["model errors"]).round(3)

def summary_classification(model, X, y, line, threshold=0.5):
    print(f"bartmachine for classification: n = {len(y)}, p = {len(model.features)}, {model.num_trees} trees, {model.num_chains} chains")
    print(f"split R-hat for num leaves: {model.convergence().rhat:.3f}")
    table = confusion_matrix(bm.classification_errors(y == "No", model.predict(X), threshold)["counts"])
    check(line, rhat=model.convergence().rhat, table=table.to_numpy())
    return table

summary_classification(bart_machine_cv, X, y, 2544)
""", r_line=2544)

md(r"""
For classification, $\hat{R}$ is computed on the number of leaves. The out-of-fold Brier score of each point of the grid:
""")

code(r"""
check(2571, table=cv_stats[["k", "num_trees", "oos_error"]].to_numpy())
cv_stats[["k", "num_trees", "oos_error"]].round(4)
""", r_line=2571)

md(r"""
A response of the numbers 0 and 1 is a regression unless `classification=True` is given; texts, booleans and
categoricals with two values are classes.

The threshold of the probability of the target above which it is predicted (R's `prob_rule_class`) is the argument `threshold` of `predict_class`. The
model above makes many errors for the true "Yes". Raising the threshold for predicting "No" predicts "Yes" more often; R builds a new model with its
default settings for it (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`), and so do we:
""")

code(r"""
bart_machine_07 = bm.fit(X, y, positive_class="No", seed=1, num_chains=4)
summary_classification(bart_machine_07, X, y, 2609, threshold=0.7)
""", r_line=2609)

md(r"""
This lowers the error for the "Yes" class, at the expense of the "No" class; the threshold can be cross-validated for the objective at hand.
Out-of-sample statistics by 10-fold cross-validation (R builds the fold models of a classification with one chain per core):
""")

code(r"""
cv = bm.cross_validate(X, y, num_folds=10, seed=1, num_chains=4, positive_class="No")
p_no = cv.predictions[:, 0]
oos = bm.classification_errors(y == "No", p_no)   # the counts, Brier score and log loss, by the engine as R's
print(confusion_matrix(oos["counts"]))
check(2639, table=confusion_matrix(oos["counts"]).to_numpy())
check(2649, brier_score=oos["brier_score"], log_loss=oos["log_loss"])
{"brier_score": round(oos["brier_score"], 7), "log_loss": round(oos["log_loss"], 7)}
""", r_line=2639)

md(r"""
Both probabilities (of the target "No") and labels can be predicted:
""")

code(r"""
print(bart_machine_cv.predict(X.iloc[:2]).round(3))
print(bart_machine_cv.predict_class(X.iloc[:2]))
check(2670, prob=bart_machine_cv.predict(X.iloc[:2]))
check(2676, labels=list(bart_machine_cv.predict_class(X.iloc[:2])))
""", r_line=2670)

md(r"""
In the covariate tests of "Variable effects", the statistic is now the share misclassified, and the $p$ value is the share of the samples, the model
counted with them, with a *lower or equal* error. For `age`:
""")

code(r"""
age_test = bm.permutation_test(X, y, "age", positive_class="No", **best, seed=1, num_chains=4)
print(round(age_test.p_value, 3))
check(2698, pval=age_test.p_value)
age_test.plot();
""", r_line=2698)

md(r"""
The effect of `age` is not significant at the 5% level, although it comes close. (R compares the errors after rounding them to three decimals, the
Python package without rounding; they agree here.) Partial dependence is now on the probit scale of the probability of the target:
""")

code(r"""
values = np.unique(np.quantile(X["glu"], bm.plots.PD_QUANTILES))
bart_machine_cv.plot_partial_dependence(X, "glu", values);
""", r_line=2720)

md(r"""
As glucose increases, the probit of "No" (not having diabetes) decreases roughly linearly. Credible intervals are on the probability scale of the
target; prediction intervals do not exist for classification:
""")

code(r"""
check(2746, ci=bart_machine_cv.credible_intervals(X.iloc[:2]))
bart_machine_cv.credible_intervals(X.iloc[:2]).round(3)
""", r_line=2746)

md(r"""
`posterior` returns the draws of the probabilities.

## More than two classes

A response with three or more classes makes a model of three or more classes (`bm.fit` with such a response, or `bm.fit_multiclass`), with R's
methods `"sequential"`, `"probit_independent"` (the default) and `"probit"`. R's example draws a training sample of the iris data with R's random
numbers (`sample(150, 100)` after `set.seed(1)`), which no other language can draw, and the repository does not hold that sample, so it is not
repeated here; the package's guide (`docs/guide.ipynb`) shows such a model.

# Models built on the fits

Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a treatment,
survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART
models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are in every language that the engine
is bound to: in Python `bm.fit_causal`, `bm.fit_survival`, `bm.fit_competing_risks`, `bm.fit_recurrent` and `bm.fit_hurdle`. They take the options
of `bm.fit` that set the prior and the chains (`num_trees`, `num_samples`, `seed`, ...), with the same defaults; as above, `num_chains=4` stands for R's
4 cores. Their results are dicts of NumPy arrays under R's names. Prior weights of the covariates, interaction constraints and missing covariate
values work as in `bm.fit` (the last subsection). R draws the data of its examples with its random numbers; the repository has them as CSV files.

## Causal effects of a treatment

`bm.fit_causal` estimates the effect of a binary treatment $z$ on a response as Hill (2011) proposed. The response surface $f(\mathbf{x}, z)$ is a
BART model with the treatment as one more covariate. Every unit is predicted under treatment and under control, and the differences
$f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are draws of the individual (conditional) effects. Their averages over all units, the
treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC); they are averages
over the units in the data. By default a probit BART model of the treatment is fit first, and its posterior mean, the estimated propensity score,
becomes a covariate of the response model, which protects against the confounding that the regularization of the trees can cause (Hahn et al. 2020).
A binary response is fit by classification, and the effects are then differences of probabilities. The data are R's (`set.seed(1)`, $n = 500$):
""")

code(r"""
causal_data = pd.read_csv(DATA / "causal.csv")
X = causal_data[["x1", "x2"]]
causal = bm.fit_causal(X, causal_data["z"], causal_data["y"], seed=1, num_chains=4)
s = causal.summary()
print(f"n = {int(s['num_units'][0])} ({int(s['num_treated'][0])} treated), propensity score as covariate: estimated")
print(f"overlap rule \"sd\" flags {int(s['num_flagged'][0])} units")
estimates = pd.DataFrame(causal.estimates)
check(2927, estimates=estimates[["estimate", "sd", "lower", "upper", "n"]].to_numpy(), treated=s["num_treated"], flagged=s["num_flagged"])
estimates.round({"estimate": 3, "sd": 4, "lower": 3, "upper": 3})
""", r_line=2927)

md(r"""
`causal.fit_results()` holds the posterior mean, standard deviation and credible interval of every unit's effect (`cate_mean`, ...) and their draws
(`cate_draws`); `causal.predict` gives them at new covariates. Where treated and control units do not overlap, a unit's counterfactual prediction is an
extrapolation and its posterior is much wider than that of its factual prediction. Units are flagged by the rules of Hill and Su (2013)
(`overlap_rule="sd"` or `"chisq"`), and are left out of the averages with `exclude_flagged=True`. R's `generics::tidy` gives the estimates as a data
frame; in Python it is `pd.DataFrame(causal.estimates)`, here with broom's column names:
""")

code(r"""
tidy = estimates.rename(columns={"estimand": "term", "sd": "std.error", "lower": "conf.low", "upper": "conf.high"})
check(2960, tidy=tidy[["estimate", "std.error", "conf.low", "conf.high", "n"]].to_numpy())
tidy
""", r_line=2960)

md(r"""
## Survival times

`bm.fit_survival` fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or `num_time_points` quantiles of them, form a
grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then
and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
$h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the survival
function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$. We use the lung cancer data of the R package survival, which is under
the LGPL: as `Pima.te`, they are downloaded from the Rdatasets collection the first time and checked to be the very data of R's vignette.
""")

code(r"""
LUNG_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
LUNG_SHA256 = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
lung_file = DATA / "downloaded" / "lung.csv"
if not lung_file.exists():
    lung_file.parent.mkdir(exist_ok=True)
    urllib.request.urlretrieve(LUNG_URL, lung_file)
digest = hashlib.sha256(lung_file.read_bytes()).hexdigest()
if digest != LUNG_SHA256:
    raise RuntimeError(f"{LUNG_URL} has changed: SHA-256 {digest}, expected {LUNG_SHA256}")
lung = pd.read_csv(lung_file).drop(columns="rownames")
lung = lung[["time", "status", "age", "sex", "ph.ecog"]].dropna().reset_index(drop=True)
X = lung[["age", "sex", "ph.ecog"]]
surv = bm.fit_survival(X, lung["time"], (lung["status"] == 2).astype(int), num_time_points=20, seed=1, num_chains=4)
new = pd.DataFrame({"age": [62, 62], "sex": [1, 2], "ph.ecog": [1, 1]})
curves = surv.predict(new, horizon=365)
survival = pd.DataFrame(curves["survival_mean"][:6].T, columns=[f"{t:g}" for t in curves["times"][:6]])
check(3008, times=curves["times"][:6], survival=curves["survival_mean"][:6].T)
survival.round(3)
""", r_line=3008)

code(r"""
median_survival = pd.DataFrame({"estimate": curves["median_estimate"], "lower": curves["median_lower"], "upper": curves["median_upper"]})
check(3023, median=median_survival.to_numpy())
median_survival
""", r_line=3023)

code(r"""
rmst = pd.DataFrame({"estimate": curves["rmst_mean"], "sd": curves["rmst_sd"], "lower": curves["rmst_lower"], "upper": curves["rmst_upper"]})
check(3031, rmst=rmst.to_numpy())
rmst.round(1)
""", r_line=3031)

md(r"""
The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and their
restricted mean survival times over the first year. `surv.hazard_ratio` gives the posterior of the ratio of the average hazards of two sets of
covariates at every grid time and, last, of the hazards summed over the grid (R's row `"average"`). With every patient's sex set to female and to male:
""")

code(r"""
hr = surv.hazard_ratio(X.assign(sex=2), X.assign(sex=1))
average = {name: hr[name][-1] for name in ("mean", "median", "lower", "upper")}
check(3050, average=list(average.values()))
average
""", r_line=3050)

md(r"""
## Competing risks and recurrent events

`bm.fit_competing_risks` takes an event code 0 for a censored time and $1, \dots, C$ for the type of event (Sparapani et al. 2020). Model $c$ fits the
probability of event $c$ at a grid time for subjects at risk that had none of the events $1, \dots, c - 1$ then. The likelihood is a product over the
models, so their posteriors are independent and their draws can be paired. `predict` adds the cumulative incidence of each type of event,
`incidence_mean`: a matrix with a row per grid time and a column per row of the new data and type of event, type after type. In R's simulation
(`set.seed(2)`) the rate of event 1 grows with $x_1$ and that of event 2 with $x_2$; we show the 5th, 10th and 15th grid times:
""")

code(r"""
risks_data = pd.read_csv(DATA / "competing_risks.csv")
risks = bm.fit_competing_risks(risks_data[["x1", "x2"]], risks_data["time"], risks_data["cause"], num_time_points=15, seed=1, num_chains=4)
pred = risks.predict(pd.DataFrame({"x1": [0.9, 0.1], "x2": [0.1, 0.9]}))
at = [4, 9, 14]
incidence = {f"event_{c + 1}": pd.DataFrame(pred["incidence_mean"][at, 2 * c:2 * c + 2].T, columns=[f"{t:.7g}" for t in pred["times"][at]])
             for c in range(2)}
check(3072, times=pred["times"][at], event_1=incidence["event_1"].to_numpy(), event_2=incidence["event_2"].to_numpy())
for name, table in incidence.items():
    print(name); print(table.round(3)); print()
""", r_line=3072)

md(r"""
`bm.fit_recurrent` fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its records run to the
end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the
intensity can depend on the history. `predict` gives the intensity at every record and its running sum, the expected number of events up to that time
given the history. R's data (`set.seed(3)`) have a subject per row and the event times in a file of their own:
""")

code(r"""
subjects = pd.read_csv(DATA / "recurrent.csv")
events = pd.read_csv(DATA / "recurrent_events.csv")
event_times = [events["time"][events["subject"] == i + 1].to_numpy(dtype=float) for i in range(len(subjects))]
X = subjects[["x"]]
recurrent = bm.fit_recurrent(X, event_times, subjects["end_time"], seed=1, num_chains=4)
expected = recurrent.predict(X, event_times, subjects["end_time"])
table = pd.DataFrame({"x": subjects["x"], "end_time": subjects["end_time"], "observed": [len(t) for t in event_times],
                      "estimate": expected["expected_mean"], "sd": expected["expected_sd"], "lower": expected["expected_lower"],
                      "upper": expected["expected_upper"]}).head(3)
check(3109, table=table.to_numpy())
table.round(3)
""", r_line=3109)

md(r"""
## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. `bm.fit_hurdle` fits two models, as in the two-part models of Linero et al. (2020): probit BART of whether
$y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ on the rows with $y > 0$, with mean $\mu(\mathbf{x})$ and error variance
$\sigma^2$. Each pair of posterior draws gives a draw of the mean response $p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the
posterior predictive distribution, which is zero with probability $1 - p(\mathbf{x})$ and log-normal otherwise. The data are R's (`set.seed(4)`):
""")

code(r"""
hurdle_data = pd.read_csv(DATA / "hurdle.csv")
hurdle = bm.fit_hurdle(hurdle_data[["x1", "x2"]], hurdle_data["y"], seed=1, num_chains=4)
h = hurdle.predict(pd.DataFrame({"x1": [0.1, 0.9], "x2": [0.5, 0.5]}))
summary = pd.DataFrame({"y_hat": h["mean"], "ci_lower": h["lower"], "ci_upper": h["upper"], "pi_lower": h["pi_lower"], "pi_upper": h["pi_upper"],
                        "prob_zero": h["prob_zero"], "positive_mean": h["positive_mean"]})
check(3143, summary=summary.to_numpy())
summary.round(3)
""", r_line=3143)

code(r"""
print(f"y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, "
      f"which have a zero with probability {h['prob_zero'][0]:.3f} and {h['prob_zero'][1]:.3f}.")
""")

md(r"""
## Prior weights, constraints and missing values

The options `cov_prior_vec`, `interaction_constraints`, `use_missing_data` and `missing_indicators` of `bm.fit` work in all five models and apply to
every model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts of the hurdle model. The
models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector with a
weight per column of the covariates gives the added columns weight 1; `added_weights` sets theirs too. An added column that no group of
`interaction_constraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column (by its name, or by its number after the covariates), which then belongs to the
groups that name it only. With `use_missing_data=True` the covariates may have missing values, which the trees handle as in `bm.fit` (Kapelner and
Bleich 2015) in the propensity model and the person-time records too. Here a quarter of `x2` is missing (empty fields of R's data, `set.seed(5)`), and
the treatment, in a group of its own, cannot interact with the covariates, so the response is additive in it and every unit has the same effect:
""")

code(r"""
options_data = pd.read_csv(DATA / "wrapper_options.csv")
causal = bm.fit_causal(options_data[["x1", "x2"]], options_data["z"], options_data["y"], seed=1, num_chains=4, use_missing_data=True,
                       interaction_constraints=[["x1", "x2", "propensity_score"], ["treatment"]])
estimates = pd.DataFrame(causal.estimates)
check(3186, estimates=estimates[["estimate", "sd", "lower", "upper", "n"]].to_numpy())
estimates
""", r_line=3186)

code(r"""
cate = causal.fit_results()["cate_mean"]
check(3204, range=[cate.min(), cate.max()])
cate.min(), cate.max()
""", r_line=3204)

md(r"""
## Interoperability with other languages

Every language of bartMachine reads and writes the model file of `bart_machine_save`, and a loaded model predicts bit for bit as the saved one. R's
example saves the model of "Model persistence" and writes its first four rows with `write.csv` (which keeps 15 significant digits) for another
language to predict; here the file saved above is loaded and predicts those rows, read back from such a CSV file:
""")

code(r"""
friedman = pd.read_csv(DATA / "friedman_interactions_train.csv").drop(columns="y")
csv = Path(tempfile.mkdtemp()) / "x_new.csv"
friedman.iloc[:4].to_csv(csv, index=False, float_format="%.15g")   # R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE)
model = bm.load(path)                                              # the file of bart_machine_save, from R or any other language
check(3373, y_hat=model.predict(pd.read_csv(csv)))
model.predict(pd.read_csv(csv)).round(6)
""", r_line=3373)

md(r"""
# Discussion

`bartmachine` gives Python the engine of the R package: the same models, bit for bit, for the same data, options and seed, and model files that every
language reads. What R's package does in R itself (the summaries of a model, the searches of `bartMachineCV`, `k_fold_cv`'s error statistics, the
linearity test) takes a few lines of NumPy on the out-of-fold predictions and permutation tests that the engine computes, as shown above. Not in the
Python package: R's convergence diagnostics beyond $\sigma^2$ (or the number of leaves), the cross-validated choice among the variable selection rules,
the posterior split probabilities of the sparse prior, the hyperparameter searches other than a grid, and the
additions to the sampler of version 2.3.0 (a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal
forests), which join once the bindings wrap them. R's vignette also compares bartMachine with other BART packages in a calibration study (see R's
vignette).

The numbers of this vignette, compared with those of R's by `docs/check_vignette.py`:
""")

code(r"""
import json, os
if "BARTMACHINE_VIGNETTE_NUMBERS" in os.environ:
    Path(os.environ["BARTMACHINE_VIGNETTE_NUMBERS"]).write_text(json.dumps(NUMBERS))
""")

md("# Appendix: " + THEORY_APPENDIX.split("\n", 1)[0].lstrip("# ") + "\n" + THEORY_APPENDIX.split("\n", 1)[1])

notebook = {
    "cells": cells,
    "metadata": {"kernelspec": {"display_name": "Python 3", "language": "python", "name": "python3"}, "language_info": {"name": "python"}},
    "nbformat": 4,
    "nbformat_minor": 5,
}
(HERE / "vignette.ipynb").write_text(json.dumps(notebook, indent=1) + "\n")
print(f"wrote docs/vignette.ipynb: {len(cells)} cells")
