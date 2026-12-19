# bartMachine: Machine Learning with Bayesian Additive Regression Trees, in Java

*The Java counterpart of the vignette of the R package bartMachine (Kapelner and Bleich 2016, Journal of Statistical Software 70(4),
<https://doi.org/10.18637/jss.v070.i04>, brought up to date for version 2.3.0). Please cite that article.*

This document follows R's vignette section by section, with the same data, settings and seeds, and Java code instead of R code. The engine that
does the computation is the same C++ code in both, and it gives the same bits for the same seed on every platform, so the numbers below are the
numbers of R's vignette. Every block of Java code here was run by `docs/run_vignette.py`, and the text block after it is what it printed (with
the versions in [TESTED.md](../TESTED.md)); the same script compares every number that a block marked for it prints with the number that R's
vignette prints, from `bindings/vignette/r_outputs.txt`. Where this package cannot do what R does, the text says so.

## Introduction

Ensemble-of-trees methods such as random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) are popular for prediction in
regression and classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) differ from them in that they rest on
a Bayesian probability model rather than on an algorithm alone: what comes out is a posterior distribution of the sum of trees, which gives
predictions together with their uncertainty. BART has been used, for instance, to predict avalanches on mountain roads, how transcription factors
interact with DNA, and box office revenues.

bartMachine began as an R package. Its engine is written in C++ and needs no other software; this package calls it through Java's Foreign
Function and Memory API. Building models is parallel (the Gibbs chains run on several threads), and so are prediction, cross-validation,
the permutation tests and variable selection. Beside the model itself it offers credible and prediction intervals, plots for checking
convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed priors on the
predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

**Installing.** Java 22 or later. With Maven:

```xml
<dependency>
  <groupId>io.github.kapelner</groupId>
  <artifactId>bartmachine</artifactId>
  <version>0.1.0</version>
</dependency>
```

The jar holds the engine for Linux, macOS and Windows. Start Java with `--enable-native-access=ALL-UNNAMED`. The [guide](guide.md) is a
shorter introduction; this vignette is the long one.

## Overview of BART

<!-- theory part 1 -->

## Overview of BART

BART is a Bayesian approach to nonparametric function estimation using regression trees. Regression trees rely on recursive binary partitioning of predictor space into a set of hyperrectangles in order to approximate some unknown function $f$. The predictor space has dimension equal to the number of variables, which we denote $p$. Tree-based regression models have an ability to flexibly fit interactions and nonlinearities. Models composed of sums of regression trees have an even greater ability than single trees to capture interactions and non-linearities as well as additive effects in $f$.

BART can be considered a sum-of-trees ensemble, with a novel estimation approach relying on a fully Bayesian probability model. Specifically, the BART model can be expressed as:

$$\begin{aligned}
\tag{3}
\boldsymbol{Y}= f(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}\approx \mathcal{T}_{1}^{\mathcal{M}}(\boldsymbol{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\boldsymbol{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\boldsymbol{X}) + \boldsymbol{\mathcal{E}}, \quad\quad \boldsymbol{\mathcal{E}}\sim \mathcal{N}_{n}\left(\boldsymbol{0},\,\sigma^2\boldsymbol{I}_n\right),
\end{aligned}$$

where $\boldsymbol{Y}$ is the $n \times 1$ vector of responses, $\boldsymbol{X}$ is the $n \times p$ design matrix (the predictors column-joined) and $\boldsymbol{\mathcal{E}}$ is the $n \times 1$ vector of noise. Here we have $m$ distinct regression trees, each composed of a tree structure, denoted by $\mathcal{T}_{}$, and the parameters at the terminal nodes (also called leaves), denoted by $\mathcal{M}$. The two together, denoted as $\mathcal{T}_{}^{\mathcal{M}}$ represents an entire tree with both its structure and set of leaf parameters.

The structure of a given tree $\mathcal{T}_{t}$ includes information on how any observation recurses down the tree. For each nonterminal (internal) node of the tree, there is a "splitting rule" taking the form $\boldsymbol{x}_j < c$, which consists of the "splitting variable" $\boldsymbol{x}_j$ and the "splitting value" $c$. An observation moves to the left child node if the condition set by the splitting rule is satisfied (and it moves to the right child node otherwise). The process continues until a terminal node is reached. Then, the observation receives the leaf value of the terminal node. We denote the set of the tree's leaf parameters as $\mathcal{M}_t = \{\mu_{t,1}, \mu_{t,2}, \ldots, \mu_{t_{b_t}}\}$ where $b_t$ is the number of terminal nodes for a given tree. The observation's predicted value is then the sum of the $m$ leaf values arrived at by recursing down all $m$ trees.

BART can be distinguished from other ensemble-of-trees models due to its underlying probability model. As a Bayesian model, BART consists of a set of priors for the structure and the leaf parameters and a likelihood for data in the terminal nodes. The aim of the priors is to provide regularization, preventing any single regression tree from dominating the total fit.

We provide an overview of the BART priors and likelihood and then discuss how draws from the posterior distribution are made. A more complete exposition can be found in Chipman, George, and McCulloch (2010).

### Priors and Likelihood

The prior for the BART model has three components: (1) the tree structure itself, (2) the leaf parameters given the tree structure, and (3) the error variance $\sigma^2$ which is independent of the tree structure and leaf parameters

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{1}^{\mathcal{M}},\ldots,\mathcal{T}_{m}^{\mathcal{M}}, \sigma^2\right) &=& \left[\prod_{t}\mathbb{P}\left(\mathcal{T}_{t}^{\mathcal{M}}\right)\right]\mathbb{P}\left(\sigma^2\right) 
   = \left[\prod_{t}\mathbb{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)\mathbb{P}\left(\mathcal{T}_{t}\right)\right]\mathbb{P}\left(\sigma^2\right)  \\
&=& \left[\prod_{t}\prod_{\ell}\mathbb{P}\left( \mu_{t,\ell}~|~\mathcal{T}_{t}\right)\mathbb{P}\left(\mathcal{T}_{t}\right)\right]\mathbb{P}\left(\sigma^2\right),
\end{aligned}$$

where the last equality follows from an additional assumption of conditional independence of the leaf parameters given the tree's structure.

We first describe $\mathbb{P}\left(\mathcal{T}_{t}\right)$, the component of the prior which affects the locations of nodes within the tree. Node depth is defined as distance from the root. Thus, the root itself has depth 0, its first child node has depth 1, etc. Nodes at depth $d$ are nonterminal with prior probability $\alpha(1+d)^{-\beta}$ where $\alpha \in (0,1)$ and $\beta \in [0, \infty]$. This component of the tree structure prior has the ability to enforce shallow tree structures, thereby limiting complexity of any single tree and resulting in more model regularization. Default values for these hyperparameters of $\alpha = 0.95$ and $\beta = 2$ are recommended by Chipman, George, and McCulloch (2010).

For nonterminal nodes, splitting rules occur in two parts. First, the predictor is randomly selected to serve as the splitting variable. In the original formulation, each available predictor is equally likely to be chosen from a discrete uniform distribution with probability that each variable is selected with probability $1/p$. This is relaxed in our implementation to allow for a generalized Bernoulli distribution where the user specifies $p_1, p_2, \ldots, p_p$ (such that $\sum_{j=1}^p p_j = 1$), where each denotes the probability of the $j$th variable being selected a priori. See Section *Informed Prior Information on Covariates* on the covariate prior feature for further details. Additionally, note that "structural zeroes," variables that do not have any valid split values, are assigned probability zero in the implementation (see Appendix *Grow Proposal* for details). Once the splitting variable is chosen, the splitting value is chosen from the multiset (the non-unique set) of available values at the node via the discrete uniform distribution.

We now describe the prior component $\mathbb{P}\left(\mathcal{M}_t~|~\mathcal{T}_{t}\right)$ which controls the leaf parameters. Given a tree with a set of terminal nodes, each terminal node (or leaf) has a continuous parameter (the leaf parameter) representing the "best guess" of the response in this partition of predictor space. This parameter is the fitted value assigned to any observation that lands in that node. The prior on each of the leaf parameters is given as: $\mu_\ell ~{\buildrel \text{iid} \over \sim}~\mathcal{N}\left(\mu_\mu / m,\,\sigma^2_\mu\right)$. The expectation, $\mu_\mu$, is picked to be the range center, $(y_{\text{min}} + y_{\text{max}}) / 2$. The range center can be affected by outliers. If this is a concern, the user can log-transform or windsorize the response before model construction.

The variance hyperparameter $\sigma^2_\mu$ is empirically chosen so that the range center plus or minus $k = 2$ variances cover 95% of the provided response values in the training set (where $k=2$ corresponding to 95% coverage is only by default and can be customized). Thus, since there are $m$ trees, we then choose $\sigma_\mu$ such that $m \mu_\mu - k\sqrt{m} \sigma_\mu = y_{\text{min}}$ and $m \mu_\mu + k\sqrt{m} \sigma_\mu = y_{\text{max}}$. The aim of this prior is to provide model regularization by shrinking the leaf parameters towards the center of the distribution of the response. The larger the value of $k$, the smaller the value of $\sigma^2_\mu$, resulting in more model regularization.

The final prior is on the error variance and is chosen to be $\sigma^2\sim \text{InvGamma}\left(\nu / 2,\,\nu\lambda / 2\right)$. $\lambda$ is determined from the data so that there is a $q = 90\%$ a priori chance (by default) that the BART model will improve upon the RMSE from an ordinary least squares regression. Therefore, the majority of the prior probability mass lies below the RMSE from least squares regression. Additionally, this prior limits the probability mass placed on small values of $\sigma^2$ to prevent overfitting. Thus, the higher the value of $q$, the larger the values of the sampled $\sigma^2$'s, resulting in more model regularization.

Note that the adjustable hyperparameters are $\alpha$, $\beta$, $k$, $\nu$ and $q$. Additionally, $m$, the number of trees, must be chosen. Default values generally provide good performance, but optimal tuning can be achieved automatically via cross-validation, a feature implemented and described in Section *Model Building*.

Along with a set of priors, BART specifies the likelihood of responses in the terminal nodes. They are assumed a priori normal with the mean being the "best guess" in the leaf at the moment (i.e., in the current MCMC iteration) and variance being the best guess of the variance at the moment, $y_\ell \sim \mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$.

### Posterior Distribution and Prediction

A Metropolis-within-Gibbs sampler (Geman and Geman 1984; Hastings 1970) is employed to generate draws from the posterior distribution of $\mathbb{P}(\mathcal{T}_{1}^{\mathcal{M}}, \ldots, \mathcal{T}_{m}^{\mathcal{M}}, \sigma^2~|~\boldsymbol{y})$. A key feature of this sampler for BART is to employ a form of "Bayesian backfitting" (Hastie and Tibshirani 2000) where the $j$th tree is fit iteratively, holding all other $m-1$ trees constant by exposing only the residual response that remains unfitted:

$$\begin{aligned}
\tag{4}
\boldsymbol{R}_{-j} := \boldsymbol{y}- \sum_{t \neq j} \mathcal{T}_{t}^{\mathcal{M}}(\boldsymbol{X}).
\end{aligned}$$

The sampler,

$$\begin{aligned}
\tag{5}
1: && \mathcal{T}_{1} ~|~ \boldsymbol{R}_{-1}, \sigma^2\\ \nonumber
2: && \mathcal{M}_1 ~|~ \mathcal{T}_{1}, \boldsymbol{R}_{-1}, \sigma^2\\ \nonumber
3: && \mathcal{T}_{2} ~|~ \boldsymbol{R}_{-2}, \sigma^2\\ \nonumber
4: && \mathcal{M}_2 ~|~ \mathcal{T}_{2}, \boldsymbol{R}_{-2}, \sigma^2\\  \nonumber
\vdots &&  \\\nonumber
2m -1: && \mathcal{T}_{m} ~|~ \boldsymbol{R}_{-m}, \sigma^2\\\nonumber
2m: && \mathcal{M}_m ~|~ \mathcal{T}_{m}, \boldsymbol{R}_{-m}, \sigma^2\\ \nonumber
2m + 1: && ~\,\sigma^2~|~ \mathcal{T}_{1}, \mathcal{M}_1, \ldots, \mathcal{T}_{m}, \mathcal{M}_m, \boldsymbol{\mathcal{E}}, \nonumber
\end{aligned}$$

proceeds by first proposing a change to the first tree's structure $\mathcal{T}_{}$ which is accepted or rejected via a Metropolis-Hastings step. Note that sampling from the posterior of the tree structure does not depend on the leaf parameters, as they can be analytically integrated out of the computation (see Appendix  *Grow Proposal*). Given the tree structure, samples from the posterior of the $b$ leaf parameters $\mathcal{M}_1 := \left\{\mu_1, \ldots, \mu_b\right\}$ are then drawn. This procedure progresses iteratively for each tree, using the updated set of partial residuals $\boldsymbol{R}_{-j}$. Finally, conditional on the updated set of tree structures and leaf parameters, a draw from the posterior of $\sigma^2$ is made based on the full model residuals $\boldsymbol{\mathcal{E}}:= \boldsymbol{y}- \sum_{t = 1}^m \mathcal{T}_{t}^{\mathcal{M}}(\boldsymbol{X})$.

Within a given terminal node, since both the prior and likelihood are normally distributed, the posterior of each of the leaf parameters in $\mathcal{M}$ is conjugate normal with its mean being a weighted combination of the likelihood and prior parameters (lines $2,~4, \ldots, 2m$ in Equation set (5)). Due to the normal-inverse-gamma conjugacy, the posterior of $\sigma^2$ is inverse gamma as well (line $2m+1$ in Equation set (5)). The complete expressions for these posteriors can be found in Gelman et al. (2004).

Lines $1,~3,\ldots,~2m-1$ in Equation set (5) rely on Metropolis-Hastings draws from the posterior of the tree distributions. These involve introducing small perturbations to the tree structure: growing a terminal node by adding two child nodes, pruning two child nodes (rendering their parent node terminal), or changing a split rule. We denote the three possible tree alterations as: GROW, PRUNE, and CHANGE.[^1] The mathematics associated with the Metropolis-Hastings step are tedious. Appendix *Sampling to Modify Tree Structure* contains the explicit calculations. Once again, over many MCMC iterations, trees evolve to capture the fit left currently unexplained.

Pratola et al. (2013) argue that a CHANGE step is unnecessary for sufficient mixing of the Gibbs sampler. While we too observed this to be true for estimates of the posterior means, we found that omitting CHANGE can negatively impact the variable inclusion proportions (the feature introduced in Section *Variable Importance*). As a result, we implement a modified CHANGE step where we only propose new splits for nodes that are singly internal. These are nodes where both children nodes are terminal nodes (details are given in Appendix *Change Proposal*). After a singly internal node is selected we (1) select a new split attribute from the set of available predictors and (2) select a new split value from the multiset of available values (these two uniform splitting rules were explained in detail previously). We emphasize that the CHANGE step does not alter the tree structure.

All $2m+1$ steps represent a *single* Gibbs iteration. We have observed that generally no more than 1,000 iterations are needed as "burn-in" (the default package setting is 250). See Section *Assumption Checking* for the use of convergence diagnostics. An additional 1,000 iterations are usually sufficient to serve as draws from the posterior for $f(\boldsymbol{x})$. A single predicted value $\hat{f}(\boldsymbol{x})$ can be obtained by taking the average of the posterior values and a quantile estimate can be obtained by computing the appropriate quantile of the posterior values. Additional features of the posterior distribution will be discussed in Section *sec:regression_features*.

### BART for Classification

BART can easily be modified to handle classification problems for categorical response variables. In Chipman, George, and McCulloch (2010), only binary outcomes were explored but recent work has extended BART to the multiclass problem (Kindo, Wang, and Peña 2016). Our implementation handles binary classification and we plan to implement multiclass outcomes in a future release.

For the binary classification problem (coded with outcomes "0" and "1"), we assume a probit model,

$$\begin{aligned}
\mathbb{P}\left(Y = 1~|~\boldsymbol{X}\right) = \Phi\left(\mathcal{T}_{1}^{\mathcal{M}}(\boldsymbol{X}) + \mathcal{T}_{2}^{\mathcal{M}}(\boldsymbol{X}) + \ldots + \mathcal{T}_{m}^{\mathcal{M}}(\boldsymbol{X})\right),
\end{aligned}$$

where $\Phi$ denotes the cumulative density function of the standard normal distribution. In this formulation, the sum-of-trees model serves as an estimate of the conditional probit at $\boldsymbol{x}$ which can be easily transformed into a conditional probability estimate of $Y=1$.

In the classification setting, the prior on $\sigma^2$ is not needed as the model assumes $\sigma^2=1$. The prior on the tree structure remains the same as in the regression setting and a few minor modifications are required for the prior on the leaf parameters.

Sampling from the posterior distribution is again obtained via Gibbs sampling in combination with a Metropolis-Hastings step outlined in Section *Posterior Distribution and Prediction*. Following the data augmentation approach of Albert and Chib (1993), an additional vector of latent variables $\boldsymbol{Z}$ is introduced into the Gibbs sampler. Then, a new step is created in the Gibbs sampler where draws of $\boldsymbol{Z}\,|\,\boldsymbol{y}$ are obtained by conditioning on the sum-of-trees model:

$$\begin{aligned}
Z_i~|~y_i=1 &\sim& \text{max}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\boldsymbol{X}\right),1\right), \,0\right\} ~~\text{and}~~\\
Z_i~|~y_i = 0  &\sim& \text{min}\left\{N\left(\sum_t \mathcal{T}_{t}^{\mathcal{M}}\left(\boldsymbol{X}\right),1\right), \,0\right\}.
\end{aligned}$$

Next, $\boldsymbol{Z}$ is used as the response vector instead of $\boldsymbol{y}$ in all steps of Equation (5).

Upon obtaining a sufficient number of samples from the posterior, inferences can be made using the posterior distribution of conditional probabilities and classification can be undertaken by applying a threshold to the averages (or another summary) of these posterior probabilities. The relevant classification features of **bartMachine** are discussed in Section *sec:classification_features*.

<!-- end theory part 1 -->

## Speed, threads and computing parameters

The engine is the one of the R package, so what R's vignette says about speed holds here too. A model is built by independent Gibbs chains, and
the chains run in parallel, one per thread at a time; each chain has its own burn-in and draws `numSamples / numChains` (rounded up) of the
posterior samples, which are then pooled. Each chain has its own random number generator, started from the seed, so a model with a `seed` and a
`numChains` is the same, to the last bit, for any number of threads. Prediction, intervals and partial dependence work on blocks of rows in
parallel, and the functions that build many models (cross-validation, the permutation tests, variable selection, the replicates of variable
importance) put all their chains in one queue. Every long call checks about ten times a second whether it should stop: `Thread.interrupt()`
or `Future.cancel(true)` ends it with a `BartInterruptedException`, and a progress function can stop it too.

Two settings matter for speed and for the numbers:

- **Threads** are given per call, as `RunOptions.threads(n)`; the default is the number of processors. They change the time, never the result.
- **Chains** are a setting of the model, `numChains` in `BartOptions`. In R, a model has one chain per core unless `num_chains` is set, and
  R's vignette uses four cores. So wherever R's vignette leaves the number of chains to the cores, the code below sets `numChains(4)`: this is
  what makes its numbers R's. (Where R uses one chain, as in the folds of cross-validation for regression, the code sets `numChains(1)`.)

The models live in native memory; `close()` frees it at once (a model is also freed when it is garbage collected), and `try`-with-resources
does that for you. The in-sample statistics that R's `bartMachine()` computes while it builds the model are computed here by predicting the
training data, which gives the same numbers.

The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of
`bindings/vignette/data` (the data sets of R's vignette, written by R), and `Report`, which prints a model the way R's `print()` does.

```java
RunOptions run = RunOptions.threads(Integer.parseInt(System.getenv().getOrDefault("BARTMACHINE_THREADS", "4")));
Path data = Path.of("../../bindings/vignette/data");   // in the repository
Path figures = Files.createDirectories(Path.of("vignette-figures"));

/** Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value. */
record Frame(List<String> names, List<String[]> values) {
    static Frame read(Path file) throws IOException {
        List<String> lines = Files.readAllLines(file);
        List<String> names = Arrays.stream(lines.get(0).split(",")).map(s -> s.replace("\"", "")).toList();
        List<String[]> values = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            values.add(new String[lines.size() - 1]);
        }
        for (int i = 1; i < lines.size(); i++) {
            String[] fields = lines.get(i).split(",", -1);
            for (int j = 0; j < fields.length; j++) {
                values.get(j)[i - 1] = fields[j].isEmpty() ? null : fields[j].replace("\"", "");
            }
        }
        return new Frame(names, values);
    }
    int rows() { return values.get(0).length; }
    boolean isNumeric(int j) { return Arrays.stream(values.get(j)).allMatch(v -> v == null || v.matches("-?[0-9.]+(e-?[0-9]+)?")); }
    double[] numbers(String name) {
        return Arrays.stream(values.get(names.indexOf(name))).mapToDouble(v -> v == null ? Double.NaN : Double.parseDouble(v)).toArray();
    }
    String[] texts(String name) { return values.get(names.indexOf(name)); }
    Frame without(String... drop) {
        List<String> n = new ArrayList<>();
        List<String[]> v = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            if (!Arrays.asList(drop).contains(names.get(j))) {
                n.add(names.get(j));
                v.add(values.get(j));
            }
        }
        return new Frame(n, v);
    }
    /** The rows given, counted from 0 */
    Frame rows(int... rows) {
        return new Frame(names, values.stream().map(v -> Arrays.stream(rows).mapToObj(i -> v[i]).toArray(String[]::new)).toList());
    }
    Frame rows(int from, int to) { return rows(IntStream.range(from, to).toArray()); }
    /** R's na.omit() */
    Frame completeRows() {
        return rows(IntStream.range(0, rows()).filter(i -> values.stream().allMatch(v -> v[i] != null)).toArray());
    }
    /** The same rows with these columns missing */
    Frame withMissing(String... columns) {
        List<String[]> v = new ArrayList<>(values);
        for (String c : columns) {
            v.set(names.indexOf(c), new String[rows()]);
        }
        return new Frame(names, v);
    }
    /** The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels() */
    DataTable table() {
        DataTable.Builder b = DataTable.builder();
        for (int j = 0; j < names.size(); j++) {
            if (isNumeric(j)) {
                b.numbers(names.get(j), numbers(names.get(j)));
            } else {
                b.factor(names.get(j), values.get(j));
            }
        }
        return b.build();
    }
}

/** Prints what R's print() shows of a model, and R's numbers. */
class Report {
    static String round(double x, int digits) {
        return new java.math.BigDecimal(x).setScale(digits, java.math.RoundingMode.HALF_EVEN).stripTrailingZeros().toPlainString();
    }
    static String signif(double x, int digits) {
        return new java.math.BigDecimal(x).round(new java.math.MathContext(digits)).stripTrailingZeros().toPlainString();
    }
    static double[] residuals(BartModel model, DataTable x, double[] y) {
        double[] yHat = model.predict(x);
        return IntStream.range(0, y.length).mapToDouble(i -> y[i] - yHat[i]).toArray();
    }
    /** L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them */
    static double[] errors(double[] y, double[] yHat) {
        RegressionErrors e = Bart.regressionErrors(y, yHat);
        return new double[] {e.l1(), e.l2(), e.rmse(), e.pseudoRsq()};
    }
    static void regression(BartModel model, DataTable x, double[] y) {
        double[] e = errors(y, model.predict(x));
        Convergence c = model.convergence();
        System.out.println("bartMachine for regression\n");
        System.out.printf("training data size: n = %d and p = %d%n", y.length, model.featureNames().size());
        System.out.printf("%d chains, %d trees, %d burn-in and %d post. samples%n%n", model.numChains(), model.numTrees(), model.numBurnIn(),
                model.numDraws());
        System.out.println("avg sigsq estimate after burn-in: " + round(Bart.mean(model.sigsqs()), 5));
        System.out.printf("split R-hat for sigsq: %.3f (%d chains)%n%n", c.rhat(), model.numChains());
        System.out.printf("in-sample statistics:%n L1 = %s%n L2 = %s%n rmse = %s%n Pseudo-Rsq = %s%n", round(e[0], 2), round(e[1], 2),
                round(e[2], 2), round(e[3], 4));
        System.out.println("p-val for shapiro-wilk test of normality of residuals: "
                + round(Bart.shapiroWilk(residuals(model, x, y)).pValue(), 5));
    }
    /**
     * R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as R's:
     * levels.get(0) is the class whose probability is given, predicted where it is above probRule.
     */
    static void confusion(String[] actual, double[] probability, double probRule, List<String> levels) {
        double[] isFirst = Arrays.stream(actual).mapToDouble(v -> v.equals(levels.get(0)) ? 1 : 0).toArray();
        ClassificationErrors errors = Bart.classificationErrors(isFirst, probability, probRule);
        int[][] n = errors.counts();
        String a = levels.get(0), b = levels.get(1);
        System.out.printf("%-10s %12s %13s %12s%n", "", "predicted " + a, "predicted " + b, "model errors");
        for (int i = 0; i < 2; i++) {
            System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "actual " + levels.get(i), (double) n[i][0], (double) n[i][1],
                    (double) n[i][1 - i] / (n[i][0] + n[i][1]));
        }
        System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "use errors", (double) n[1][0] / (n[0][0] + n[1][0]),
                (double) n[0][1] / (n[0][1] + n[1][1]), errors.misclassified());
    }
    static void classification(BartModel model, DataTable x, String[] y, double probRuleClass) {
        System.out.println("bartMachine for classification\n");
        System.out.printf("training data size: n = %d and p = %d%n", y.length, model.featureNames().size());
        System.out.printf("%d chains, %d trees, %d burn-in and %d post. samples%n%n", model.numChains(), model.numTrees(), model.numBurnIn(),
                model.numDraws());
        System.out.printf("split R-hat for num leaves: %.3f (%d chains)%n%nconfusion matrix:%n%n", model.convergence().rhat(), model.numChains());
        ClassLabels labels = model.classLabels();
        confusion(y, model.predict(x), probRuleClass, List.of(labels.positive(), labels.negative()));
    }
}

System.out.println("bartMachine engine " + Bart.engineVersion());
```

```text
bartMachine engine 2.3.0
```

The class `ClassLabels` and the order of the levels in `Report.confusion` are explained in the section on classification.

## bartMachine Package Features for Regression

### Computing parameters and the data

R's vignette starts with `set_bart_machine_num_cores(4)`. Here the threads are given to each call (`run` above), and the four chains that
R's four cores imply are set in every model.

The first sections use automobile data from the UCI Machine Learning Repository (Bache and Lichman 2013), which is included in the R package.
The $n = 201$ observations are automobiles, and the goal is to predict the logarithm of each automobile's price from 25 features (15 continuous
and 10 nominal), first explored by Kibler, Aha and Albert (1989). The data contain missing values. As in R's vignette, we first omit the 41 rows
with missing values (they are kept in the section on missing data) and make the predictors $X$ and the response $y$. As R's `na.omit()` and model
matrix do, the factors keep only the levels that occur in the remaining rows.

```java
Frame automobile = Frame.read(data.resolve("automobile.csv")).completeRows();
double[] y = automobile.numbers("log_price");
Frame xFrame = automobile.without("log_price");
DataTable x = xFrame.table();
System.out.println(x.rows() + " rows, " + x.names().size() + " columns");
```

```text
160 rows, 24 columns
```

### Model building

The default hyperparameters follow the recommendations of Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$,
$k = 2$, $q = 0.9$, $\nu = 3$, and the probabilities of the GROW / PRUNE / CHANGE steps are 28% / 28% / 44%. There are 250 burn-in Gibbs samples
and 1,000 posterior samples, and the predictors are equally important a priori. These defaults are the engine's, read by `BartOptions.defaults()`.
Here is a default model, with a seed and R's four chains:

```java
BartModel bartMachine = BartModel.fit(x, Response.numeric(y), BartOptions.builder().numChains(4).seed(1).build(), run);
System.out.println(bartMachine);
```

```text
BartModel[regression, 50 trees, 1000 draws, 41 features]
```

R prints a summary of the model. `Report.regression` prints the same lines (R's numbers, which the script checks):

<!-- R: 599 -->
```java
Report.regression(bartMachine, x, y);
```

```text
bartMachine for regression

training data size: n = 160 and p = 41
4 chains, 50 trees, 250 burn-in and 1000 post. samples

avg sigsq estimate after burn-in: 0.00756
split R-hat for sigsq: 1.259 (4 chains)

in-sample statistics:
 L1 = 7.99
 L2 = 0.64
 rmse = 0.06
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686
```

Line 3 gives the size of the data: $p = 41$ predictors, as each factor becomes an indicator per level. Line 4 gives the chains, trees and
samples. Line 6 is the estimate of $\sigma^2$ (the average of the draws that go with the kept trees), and line 7 the split $\hat{R}$ of the
$\sigma^2$ draws across the four chains; values above 1.01 suggest that the chains have not converged to the same distribution (see the section on
convergence). The in-sample statistics follow, and the $p$ value of the Shapiro-Wilk test of the normality of the residuals: here normality is
rejected at the 5% level. Two lines of R's summary are missing: the estimate of $\sigma^2$ by least squares, which sets the prior of $\sigma^2$
(the engine computes it, but this package does not return it), and the $p$ value of the $t$-test that the residuals have mean zero (R's 0.98717),
for which Java has no $t$ distribution.

Out-of-sample statistics, to see how much the model overfits, come from $k$-fold cross-validation. `Bart.crossValidate` predicts every row by a
model built without its fold; with a seed, the folds are R's. R builds the models of the folds of a regression with one chain each, so we do too:

<!-- R: 651 -->
```java
CrossValidation tenFold = Bart.crossValidate(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oos = Report.errors(y, tenFold.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(oos[0], 7), Report.signif(oos[1], 7),
        Report.signif(oos[2], 7), Report.signif(oos[3], 7));
```

```text
L1_err 15.78809
L2_err 2.656846
rmse 0.1288615
PseudoRsq 0.9141678
```

The out-of-fold predictions are in `tenFold.predictions()`. The pseudo-$R^2$ is lower out of sample than in sample, so the model overfits
slightly (the training sets of the folds are also 10% smaller). Folds can also be given, a fold number per row, to keep related rows together or
to compare models on the same folds.

How the number of trees $m$ affects performance can be seen with `Bart.rmseByNumTrees`, which builds models with different numbers of trees on
random splits of the data. R's vignette goes up to 5,000 trees with 200 replicates, which takes about an hour on ten cores; we run the defaults
of R's `rmse_by_num_trees()` instead (up to 200 trees, 4 replicates, 30% held out), so this figure is not that of R's vignette:

```java
int[] numTrees = {5, 10, 20, 30, 40, 50, 100, 150, 200};
Matrix rmses = Bart.rmseByNumTrees(x, Response.numeric(y), BartOptions.builder().numChains(4).seed(1).build(), numTrees, 4, false, 0.3, run);
Plots.rmseByNumTrees(numTrees, rmses, false).savePng(figures.resolve("rmse_by_num_trees.png"), 700, 500);
```

![Out-of-sample RMSE by the number of trees](vignette-figures/rmse_by_num_trees.png)

The error falls quickly up to about $m = 50$ and only slowly after that; R's vignette finds the RMSE with 5,000 trees about 3% lower than with 50,
at roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters can be chosen by cross-validation over a grid (BART-cv in Chipman, George and McCulloch 2010), as R's `bartMachineCV` does.
Its default grid for regression crosses $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and the pairs $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$,
with 5 folds. A `Grid` holds every combination of the values it is given, so the pairs of $(\nu, q)$ are three grids made one by `Grid.concat`.
That matters for the numbers: settings that differ only in $(\nu, q)$ share one model per fold, whose posterior draws are reweighted by the ratio of
the priors of $\sigma^2$, and which model they share depends on the settings in the grid. The winner is then built on all the data:

<!-- R: 737 -->
```java
Grid regressionGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).numTrees(50, 200).build());
CrossValidation cv = Bart.crossValidate(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), regressionGrid, 5, run);
BartOptions cvOptions = regressionGrid.at(cv.best(), BartOptions.builder().numChains(4).seed(1).build());
BartModel bartMachineCv = BartModel.fit(x, Response.numeric(y), cvOptions, run);
System.out.printf("  bartMachine CV win: k: %s nu, q: %s, %s m: %d%n", Report.round(cvOptions.k(), 2), Report.round(cvOptions.nu(), 2),
        Report.round(cvOptions.q(), 2), cvOptions.numTrees());
```

```text
  bartMachine CV win: k: 2 nu, q: 3, 0.99 m: 200
```

`cv.errors()` holds the out-of-fold RMSE of every point of the grid. The cross-validated model has more trees. It fits better in sample
(L1 = 7.30, L2 = 0.56 and pseudo-$R^2$ = 0.982, against 7.99, 0.64 and 0.979 for the default model) and slightly better out of sample (this slightly favors it,
as its settings were chosen on the same data). In sample:

```java
double[] inSample = Report.errors(y, bartMachineCv.predict(x));
System.out.printf("in sample: L1 %s, L2 %s, pseudo-R^2 %s%n", Report.round(inSample[0], 2), Report.round(inSample[1], 2),
        Report.round(inSample[3], 3));
```

```text
in sample: L1 7.3, L2 0.56, pseudo-R^2 0.982
```

Out of sample, by 10-fold cross-validation with its settings:

<!-- R: 761 -->
```java
CrossValidation tenFoldCv = Bart.crossValidate(x, Response.numeric(y), cvOptions.toBuilder().numChains(1).build(), Grid.builder().k(2).build(),
        10, run);
double[] outOfSample = Report.errors(y, tenFoldCv.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(outOfSample[0], 7), Report.signif(outOfSample[1], 7),
        Report.signif(outOfSample[2], 7), Report.signif(outOfSample[3], 7));
```

```text
L1_err 15.1241
L2_err 2.38429
rmse 0.122073
PseudoRsq 0.922973
```

The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. By default it
stays at 0.95; here we add 0.5, which favors smaller trees, and print the lowest out-of-fold RMSE at each value:

<!-- R: 776 -->
```java
Grid alphaGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).alpha(0.5, 0.95).numTrees(50, 200).build());
CrossValidation alphaCv = Bart.crossValidate(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), alphaGrid, 5, run);
Map<Double, Double> lowest = new TreeMap<>();
for (int g = 0; g < alphaGrid.size(); g++) {
    lowest.merge(alphaGrid.at(g, BartOptions.defaults()).alpha(), alphaCv.errors()[g], Math::min);
}
System.out.println(lowest.keySet().stream().map(String::valueOf).collect(Collectors.joining("      ")));
System.out.println(lowest.values().stream().map(e -> Report.signif(e, 7)).collect(Collectors.joining(" ")));
```

```text
0.5      0.95
0.136275 0.1283312
```

The default wins on these data. Each additional value multiplies the number of models built (here 36 grid points instead of 18). The search
strategies of R's `bartMachineCV` (`search = "random"`, `"halving"`, `"bayesopt"`) and its shorter chains for the comparison (`cv_chain_share`)
are not in this package; the grid is.

The hyperparameter $k$ can also be drawn along with the trees, so that one model averages over it: `sampleK(true)` gives the variance of the
leaf values an inverse gamma prior. On real classification data this lowered the Brier score about as much as cross-validating $k$, in a few
percent of the time; for regression it made little difference.

Predictions are made with `predict`. Here are the fits of the first seven observations:

<!-- R: 828 -->
```java
double[] firstSeven = bartMachineCv.predict(xFrame.rows(0, 7).table());
System.out.println(Arrays.stream(firstSeven).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
```

```text
9.487417 9.773217 9.801512 10.050428 9.673369 9.693852 9.90826
```

New data are matched to the training columns by name, and their factors by the names of the levels.

### Assumption checking

The residuals should be normal and their variance should not depend on the prediction. `Plots.residuals` draws a QQ-plot and the residuals by
the prediction, as R's `check_bart_error_assumptions` does:

```java
List<Figure> residualPlots = Plots.residuals(bartMachineCv, x, y);
residualPlots.get(0).savePng(figures.resolve("residuals_qq.png"), 600, 450);
residualPlots.get(1).savePng(figures.resolve("residuals_vs_fitted.png"), 600, 450);
System.out.println("Shapiro-Wilk p = " + Report.round(Bart.shapiroWilk(Report.residuals(bartMachineCv, x, y)).pValue(), 2));
```

```text
Shapiro-Wilk p = 0.05
```

![QQ-plot of the residuals](vignette-figures/residuals_qq.png) ![Residuals by prediction](vignette-figures/residuals_vs_fitted.png)

The Shapiro-Wilk test just does not reject normality at the 5% level ($p = 0.06$); the QQ-plot shows a mild departure, mostly in the lower tail,
and the residual plot shows little evidence of heteroskedasticity. (The dashed line of the QQ-plot passes through the quartiles, as R's `qqline`
does.)

R's `linearity_test` checks whether the response is a linear function of the predictors: it fits a linear model and runs the omnibus permutation
test of the section on variable effects on a model of its residuals. This package has no linear model, so it is left out here; with residuals
from a linear model fitted in Java, `Bart.permutationTest` with no columns runs the same test.

BART also requires its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots, which are four figures here: the
$\sigma^2$ draws by iteration (the burn-in of the first chain, then the kept draws of each chain), the share of accepted Metropolis-Hastings
proposals by iteration, and the average number of leaves and the average depth of the trees:

```java
Plots.sigsqs(bartMachineCv).savePng(figures.resolve("convergence_sigsqs.png"), 600, 420);
Plots.acceptance(bartMachineCv).savePng(figures.resolve("convergence_acceptance.png"), 600, 420);
Plots.treeNumNodes(bartMachineCv).savePng(figures.resolve("convergence_num_nodes.png"), 600, 420);
Plots.treeDepths(bartMachineCv).savePng(figures.resolve("convergence_depths.png"), 600, 420);
```

![sigma^2 by iteration](vignette-figures/convergence_sigsqs.png) ![Acceptance](vignette-figures/convergence_acceptance.png)
![Number of nodes](vignette-figures/convergence_num_nodes.png) ![Tree depth](vignette-figures/convergence_depths.png)

Each looks like a stationary process after the burn-in. Visual inspection can be complemented by numerical diagnostics that compare several
chains, the subject of the next section.

### Multiple chains and convergence diagnostics

Each chain has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up) samples, which are pooled. With
`dispersedStarts(true)`, each chain starts from trees drawn from the tree prior instead of from stumps, so the chains start in different places.
When the training set is large, several chains with fewer draws each are preferable to one long chain: Tan and Roy (2024) show that the number of
iterations that the BART sampler needs to reach the region of high posterior probability grows with $n$.

We illustrate with the Friedman function (equation (8) in the section on informed priors) with $n = 500$ and $p = 10$ predictors, five of which
are noise. R draws these data with its own random numbers, so they are read from the file that R wrote:

<!-- R: 972 -->
```java
Frame friedman = Frame.read(data.resolve("friedman_chains.csv"));
DataTable xFr = friedman.without("y").table();
double[] yFr = friedman.numbers("y");
BartModel bartMachineFr = BartModel.fit(xFr, Response.numeric(yFr), BartOptions.builder().numChains(4).dispersedStarts(true).seed(1).build(), run);
Convergence fr = bartMachineFr.convergence();
System.out.printf("%d chains of %d post burn-in draws each, started from trees drawn from the prior%n", bartMachineFr.numChains(),
        bartMachineFr.numDraws() / bartMachineFr.numChains());
System.out.printf("  sigsq       R-hat %.3f  ESS bulk %d  ESS tail %d%n", fr.rhat(), Math.round(fr.essBulk()), Math.round(fr.essTail()));
```

```text
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq       R-hat 1.177  ESS bulk 16  ESS tail 42
```

`convergence()` gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for
$\sigma^2$ (for classification, for the number of leaves). R's `bart_machine_convergence_diagnostics` reports more: the same for the number of
leaves and for the posterior draws of $f(\mathbf{x})$ at 50 training rows, and Geweke's $z$-scores (in R's vignette: number of leaves
$\hat{R}$ = 1.288; $f(\mathbf{x})$ $\hat{R}$ up to 1.790). This package does not compute those; the draws they come from are there
(`treeNumNodes()`, `posterior()`).

Here the chains clearly disagree: the default 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so
$\hat{R}$ is often above 1.01 at the default chain lengths. A longer burn-in and longer chains are the remedy when $\hat{R}$ is large. The plot of
$\sigma^2$ shows the slow descent of $\sigma^2$ in the first chain:

```java
Plots.sigsqs(bartMachineFr).savePng(figures.resolve("convergence_chains_sigsqs.png"), 800, 450);
```

![sigma^2 of the four chains](vignette-figures/convergence_chains_sigsqs.png)

Successive draws of a chain are strongly autocorrelated. With `thin(20)`, a chain runs 20 Gibbs iterations after burn-in for every draw it
keeps, so the same number of draws covers a longer stretch of the chain. For the model above:

<!-- R: 1086 -->
```java
BartModel bartMachineThin = BartModel.fit(xFr, Response.numeric(yFr),
        BartOptions.builder().numChains(4).dispersedStarts(true).thin(20).seed(1).build(), run);
Convergence thin = bartMachineThin.convergence();
System.out.printf("sigsq: rhat %s ess_bulk %s ess_tail %s%n", Report.round(thin.rhat(), 2), Report.round(thin.essBulk(), 2),
        Report.round(thin.essTail(), 2));
```

```text
sigsq: rhat 1.17 ess_bulk 16.2 ess_tail 68.51
```

The $\hat{R}$ of $\sigma^2$ hardly changed (1.18 without thinning, 1.17 with it), and its tail effective sample size rose from 42 to
69, with the same 1,000 draws (R's vignette shows the number of leaves too: its $\hat{R}$ fell from 1.29 to 1.05). The chains still do not agree, so thinning does not replace a longer burn-in. There is also a
faster way to a good start: with `numWarmStart(5)`, the first 5 burn-in iterations draw every tree from the root down, scoring the split values of
all predictors (He and Hahn 2023).

### Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and its quantiles are
Bayesian credible intervals for the conditional expectation $E(Y \mid \mathbf{X})$. A prediction interval is for a new response: given a posterior
sample, a new response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is an equal mixture
of as many normal distributions as there are samples, and the interval has its quantiles as ends. For the 100th observation of the training data:

<!-- R: 1136 -->
```java
DataTable row100 = xFrame.rows(99).table();
Intervals credible = bartMachineCv.credibleIntervals(row100, 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(credible.lower()[0], 2) + " " + Report.round(credible.upper()[0], 2));
```

```text
ci_lower ci_upper
8.75 8.99
```

<!-- R: 1144 -->
```java
Intervals prediction = bartMachineCv.predictionIntervals(row100, 0.95);
System.out.println("pi_lower pi_upper\n" + Report.round(prediction.lower()[0], 2) + " " + Report.round(prediction.upper()[0], 2));
```

```text
pi_lower pi_upper
8.66 9.07
```

The prediction intervals are wider, as they hold the noise too. The draws themselves are returned by `posterior()`, a matrix with a row per row
of the data and a column per draw, from which any posterior summary can be computed.

How often the intervals contain their target can be checked when $f$ is known. A credible interval is for $f(\mathbf{x})$, so it is compared with
the true $f(\mathbf{x})$; a prediction interval is for a new response, so it is compared with responses that were not used to build the model.
We use the model of the Friedman function above and 10,000 new observations (drawn by R, with $f$):

<!-- R: 1182 -->
```java
Frame test = Frame.read(data.resolve("friedman_intervals_test.csv"));
DataTable xTest = test.without("y", "f").table();
double[] fTest = test.numbers("f"), yTest = test.numbers("y");
Intervals ci = bartMachineFr.credibleIntervals(xTest, 0.95);
long fCovered = IntStream.range(0, fTest.length).filter(i -> ci.lower()[i] <= fTest[i] && fTest[i] <= ci.upper()[i]).count();
System.out.println((double) fCovered / fTest.length);
```

```text
0.9733
```

<!-- R: 1189 -->
```java
Intervals pred = bartMachineFr.predictionIntervals(xTest, 0.95);
long yCovered = IntStream.range(0, yTest.length).filter(i -> pred.lower()[i] <= yTest[i] && yTest[i] <= pred.upper()[i]).count();
System.out.println((double) yCovered / yTest.length);
```

```text
0.9705
```

The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them; a blue dot is a value inside its interval, a red cross one outside:

```java
DataTable xShown = test.without("y", "f").rows(0, 500).table();
double[] fShown = Arrays.copyOf(fTest, 500), yShown = Arrays.copyOf(yTest, 500), yHatShown = bartMachineFr.predict(xShown);
Plots.yVsYhat(fShown, yHatShown, bartMachineFr.credibleIntervals(xShown, 0.95), Plots.IntervalKind.CREDIBLE, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_credible.png"), 600, 500);
Plots.yVsYhat(yShown, yHatShown, bartMachineFr.predictionIntervals(xShown, 0.95), Plots.IntervalKind.PREDICTION, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_prediction.png"), 600, 500);
```

![Credible intervals against the true f(x)](vignette-figures/y_vs_yhat_credible.png)
![Prediction intervals against y](vignette-figures/y_vs_yhat_prediction.png)

**Warning: use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow. Over 40
simulated data sets of the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 89% of the time for
$n = 250$ and 85% for $n = 1{,}000$; with four chains and the same total number of draws this rose to 97% for both. We therefore recommend
`numChains(4)` or more whenever intervals are of interest; the chains do not need several threads, although they run faster on them.

### Variable importance

Which variables are most important? The inclusion proportion of a predictor is the share of the splitting rules among the posterior draws of the
sum of trees that split on it (Chipman, George and McCulloch 2010). `inclusionProportions()` gives them for one model; models built on the same
data differ, so R's `investigate_var_importance` averages over 20 models: the model itself and 19 new ones with its settings, which
`Bart.variableImportance` builds:

```java
VariableImportance replicates = Bart.variableImportance(x, Response.numeric(y), cvOptions, 19, false, run);
double[][] shares = new double[20][];
shares[0] = bartMachineCv.inclusionProportions();
for (int r = 0; r < 19; r++) {
    shares[r + 1] = replicates.inclusion().row(r);
}
VariableImportance importance = new VariableImportance(replicates.featureNames(), Matrix.of(shares));
Plots.variableImportance(importance, 0).savePng(figures.resolve("variable_importance.png"), 1000, 500);
```

![Inclusion proportions](vignette-figures/variable_importance.png)

The segments atop the bars are 95% confidence intervals. The predictors with inclusion proportions of zero have a single value in the data (after
the rows with missing values were dropped).

With `countTrees` true, the proportions count, for each predictor, the trees that use it in at least one splitting rule. This counts a predictor
once per tree however many times the tree splits on it, so predictors that trees split on repeatedly (e.g., to fit a nonlinear effect) count for
less. R's vignette averages five models, the first of them the model itself; this package counts trees only in new models (a model's own counts
are by splits), so the average below is over five new models and differs from R's (horsepower 0.089, curb_weight 0.089, width 0.074, city_mpg
0.067, length 0.061):

```java
VariableImportance byTrees = Bart.variableImportance(x, Response.numeric(y), cvOptions, 5, true, run);
double[] meanByTrees = byTrees.mean();
IntStream.range(0, meanByTrees.length).boxed().sorted((a, b) -> Double.compare(meanByTrees[b], meanByTrees[a])).limit(5)
        .forEach(j -> System.out.print(byTrees.featureNames().get(j) + " " + Report.round(meanByTrees[j], 3) + "  "));
System.out.println();
```

```text
curb_weight 0.085  horsepower 0.063  width 0.062  city_mpg 0.053  highway_mpg 0.045  
```

The counts of every draw are in `splitCounts()`.

### Variable effects

Does $\mathbf{x}_j$ affect the response, controlling for the other variables? This is roughly analogous to the $t$-test of ordinary least
squares, without the linearity. We record the pseudo-$R^2$ of the model built with the original data, then permute the column $\mathbf{x}_j$,
which destroys any relation between $\mathbf{x}_j$ and $y$, build a model of these data and record its "null" pseudo-$R^2$, and repeat to get a
null distribution. The $p$ value is the share of the pseudo-$R^2$'s, the observed one counted among them, that are at least as large as the
observed one: if $b$ of $B$ null samples are, $p = (b + 1)/(B + 1)$, which is never zero (Phipson and Smyth 2010). The test is conditional on the
BART model and its priors being true.

A set of covariates is tested by permuting their rows together, which keeps the relations among them (roughly a partial $F$-test). Whether
*any* covariate matters is tested by permuting the response (the omnibus test, roughly the overall $F$-test). `Bart.permutationTest` takes the
names of the columns to permute, none for the omnibus test; a factor is permuted as one column, with all its indicators. The models of the null
samples have the settings of the model, also its number of chains, and are built in parallel:

<!-- R: 1415 -->
```java
List<List<String>> covariateSets = List.of(List.of("width"), List.of("body_style"), List.of("width", "curb_weight", "city_mpg", "length",
        "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"), List.of());
List<String> titles = List.of("width", "body_style", "top_10", "omnibus");
for (int t = 0; t < covariateSets.size(); t++) {
    PermutationTest covTest = Bart.permutationTest(x, Response.numeric(y), cvOptions, covariateSets.get(t), 100, run);
    System.out.println(titles.get(t) + ": p = " + Report.signif(covTest.pValue(), 7));
    Plots.permutationTest(covTest, false, x.rows(), "bartMachine test for importance of " + titles.get(t))
            .savePng(figures.resolve("cov_test_" + titles.get(t) + ".png"), 600, 450);
}
```

```text
width: p = 0.980198
body_style: p = 0.5247525
top_10: p = 0.02970297
omnibus: p = 0.00990099
```

![width](vignette-figures/cov_test_width.png) ![body_style](vignette-figures/cov_test_body_style.png)
![The 10 most split-on variables](vignette-figures/cov_test_top_10.png) ![All covariates](vignette-figures/cov_test_omnibus.png)

The bars show the pseudo-$R^2$ of the 100 null samples and the blue line that of the model. The effect of `width` is not significant
($p = 0.98$), although it is among the most split-on variables: this is an easy prediction problem with many collinear predictors, and when
`width` is permuted, the model recovers its information from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. Nor is
that of `body_style` ($p = 0.52$). The ten most split-on variables together have an effect ($p = 0.03$), but not a strong one, although they
clearly matter. The reason is the test statistic, the *in-sample* pseudo-$R^2$: a model with 200 trees fits its training data closely whatever
its predictors are. A large $p$ value is therefore no proof that a variable is useless. The omnibus test is significant ($p < 0.01$), as expected.
R's `stop_alpha`, which ends a test as soon as it cannot reject any more, is not in this package.

### Partial dependence

How does $\mathbf{x}_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(\mathbf{x}_j) = E_{\mathbf{x}_{-j}}\left[f(\mathbf{x}_j, \mathbf{x}_{-j})\right] := \int f(\mathbf{x}_j, \mathbf{x}_{-j})\, \mathrm{dP}(\mathbf{x}_{-j})$$

is estimated by $\hat{f}_j(\mathbf{x}_j) = \frac{1}{n}\sum_{i=1}^n \hat{f}(\mathbf{x}_j, \mathbf{x}_{-j,i})$, the average prediction over the
training data with $\mathbf{x}_j$ set to a value. Computed for every posterior draw, it gives credible bands. R plots it at the 5%, 10%, 20%,
..., 90% and 95% quantiles of the predictor (R's default quantiles, which `quantiles` below computes):

```java
double[] levels = {0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95};
class Quantiles {
    /** R's quantile(), type 7, without repeated values */
    static double[] of(double[] v, double[] probabilities) {
        double[] s = Arrays.stream(v).filter(d -> !Double.isNaN(d)).sorted().toArray();
        return Arrays.stream(probabilities).map(p -> {
            double h = (s.length - 1) * p;
            int lo = (int) Math.floor(h);
            return lo + 1 < s.length ? s[lo] + (h - lo) * (s[lo + 1] - s[lo]) : s[lo];
        }).distinct().toArray();
    }
}
for (String feature : List.of("horsepower", "stroke")) {
    double[] at = Quantiles.of(xFrame.numbers(feature), levels);
    Matrix pd = bartMachineCv.partialDependence(x, feature, at);
    Plots.partialDependence(at, pd, 0.95, feature, false).savePng(figures.resolve("pd_" + feature + ".png"), 600, 450);
    double[] average = pd.rowMeans();
    System.out.printf("%s from %s to %s: price from $%,.0f to $%,.0f%n", feature, Report.round(at[0], 2), Report.round(at[at.length - 1], 2),
            Math.exp(average[0]), Math.exp(average[average.length - 1]));
}
```

```text
horsepower from 61.9 to 160: price from $9,394 to $11,577
stroke from 2.64 to 3.58: price from $10,799 to $10,217
```

![Partial dependence on horsepower](vignette-figures/pd_horsepower.png) ![Partial dependence on stroke](vignette-figures/pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about \$1,750, holding all else constant. `stroke` seemed to be
relatively unimportant by its inclusion proportion, and its partial dependence confirms this, with a very small, yet nonlinear, average partial
effect. The averages of every draw are the rows of `pd` (a row per value and a column per draw), for plots of your own.

### Incorporating missing data

bartMachine handles missing values inside the trees with "Missing Incorporated in Attributes" (Twala, Jones and Hand 2008; Kapelner and Bleich
2015): a splitting rule can also send the missing values to the left or the right, and with `missingIndicators(true)` the trees can split on
whether a predictor is missing, through an indicator per predictor with missing values. We now use all 201 automobiles:

```java
Frame automobileAll = Frame.read(data.resolve("automobile.csv"));
double[] yAll = automobileAll.numbers("log_price");
Frame xAllFrame = automobileAll.without("log_price");
DataTable xAll = xAllFrame.table();
BartModel bartMachineMissing = BartModel.fit(xAll, Response.numeric(yAll),
        BartOptions.builder().numChains(4).seed(1).useMissingData(true).missingIndicators(true).build(), run);
```

<!-- R: 1562 -->
```java
Report.regression(bartMachineMissing, xAll, yAll);
```

```text
bartMachine for regression

training data size: n = 201 and p = 50
4 chains, 50 trees, 250 burn-in and 1000 post. samples

avg sigsq estimate after burn-in: 0.00879
split R-hat for sigsq: 1.409 (4 chains)

in-sample statistics:
 L1 = 10.9
 L2 = 0.95
 rmse = 0.07
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953
```

The output reflects all the data: 41 more observations, and $p$ increased from 41 to 50. The nine new predictors are:

```java
List<String> added = new ArrayList<>(bartMachineMissing.featureNames());
added.removeAll(bartMachine.featureNames());
System.out.println(added);
```

```text
[engine_location_rear, engine_type_rotor, fuel_system_4bbl, fuel_system_spfi, M_normalized_losses, M_bore, M_stroke, M_horsepower, M_peak_rpm]
```

The first two are levels of `engine_location` and `engine_type` that occur only in the rows with missing values, the next two levels of
`fuel_system`, and the last five indicate missing values of the predictors that have them.

Missing values are also handled in prediction, where they make the credible intervals wider. For the rest of this section we use a model without
the missing-value indicators, as in the replication scripts of the original article. Suppose that `curb_weight` and `symboling` were unavailable
for the 20th automobile:

<!-- R: 1627 -->
```java
BartModel bartMachineMissing2 = BartModel.fit(xAll, Response.numeric(yAll), BartOptions.builder().numChains(4).seed(1).useMissingData(true).build(),
        run);
Frame xStar = xAllFrame.rows(19);
Intervals before = bartMachineMissing2.credibleIntervals(xStar.table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(before.lower()[0], 2) + " " + Report.round(before.upper()[0], 2));
```

```text
ci_lower ci_upper
8.62 8.9
```

<!-- R: 1635 -->
```java
Intervals after = bartMachineMissing2.credibleIntervals(xStar.withMissing("curb_weight", "symboling").table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(after.lower()[0], 2) + " " + Report.round(after.upper()[0], 2));
```

```text
ci_lower ci_upper
8.61 9.31
```

To impute missing values instead, do so before building the model.

### Variable selection

The variable selection of Bleich et al. (2014) compares the inclusion proportions of the predictors with their null distribution, which comes
from models of permuted responses; three rules (local, global max and global SE, described in R's vignette) select at three levels of
stringency. `Bart.selectVariables` averages the proportions of 10 models of the data and builds 100 models of permuted responses with 20 trees
each, as R's `var_selection_by_permute`; R builds the permuted models of a regression with one chain:

```java
VariableSelection vs = Bart.selectVariables(xAll, Response.numeric(yAll), BartOptions.builder().numChains(1).seed(1).useMissingData(true).build(),
        new SelectionOptions(10, 100, 20, 0.05), run);
Plots.variableSelection(vs, 0).savePng(figures.resolve("variable_selection.png"), 1000, 800);
Comparator<String> byInclusion = Comparator.comparingDouble(f -> -vs.inclusion()[vs.featureNames().indexOf(f)]);
System.out.println("local:      " + vs.local().stream().sorted(byInclusion).toList());
System.out.println("global max: " + vs.globalMax().stream().sorted(byInclusion).toList());
System.out.println("global SE:  " + vs.globalSe().stream().sorted(byInclusion).toList());
```

```text
local:      [body_style_convertible, engine_type_l]
global max: []
global SE:  []
```

![Variable selection](vignette-figures/variable_selection.png)

These are R's selections (in R's order, by inclusion). In the top panel, the "local" procedure: a predictor is selected (a solid dot) if its
inclusion proportion exceeds the green line, a threshold from its own permutation distribution. In the bottom panel, the red line is the cutoff of
the "global max" procedure, and the blue lines those of the "global SE" procedure. Usually the two global procedures select similarly, as both are
stringent. R chooses between the three by cross-validation (`var_selection_by_permute_cv`, whose "best" here is the local procedure); this
package does not have that function.

### Informed prior information on covariates

Bleich et al. (2014) propose a way to bring prior information about the predictors into the model: covariates believed to influence the response
are proposed more often as candidates for splitting rules. We illustrate it on the Friedman (1991) function

$$y = 10\sin(\pi x_1 x_2) + 20(x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}(0, \sigma^2), \tag{8}$$

with $\sigma = 1$, five predictors that matter and 95 that do not, 500 observations for training and 500 for testing (drawn by R). The prior gives
the five true covariates ten times the weight of the others; weights are normalized by the engine:

<!-- R: 1811 -->
```java
Frame informedTrain = Frame.read(data.resolve("friedman_informed_train.csv")), informedTest = Frame.read(data.resolve("friedman_informed_test.csv"));
DataTable xInf = informedTrain.without("y").table(), xInfTest = informedTest.without("y").table();
double[] yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y");
double[] prior = IntStream.range(0, 100).mapToDouble(j -> j < 5 ? 10 : 1).toArray();
BartModel bartMachineDefault = BartModel.fit(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).sparse(false).seed(1).build(), run);
BartModel bartMachineInformed = BartModel.fit(xInf, Response.numeric(yInf),
        BartOptions.builder().numChains(4).covPriorVec(prior).sparse(false).seed(1).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineDefault.predict(xInfTest))[2], 7));
```

```text
1.570589
```

<!-- R: 1820 -->
```java
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineInformed.predict(xInfTest))[2], 7));
```

```text
1.247462
```

The test RMSE is much lower with the properly informed prior. (Both fits fix the weights with `sparse(false)`; see below for the default.)

Which predictors matter is often unknown. It can be learned: with `sparse(true)`, the default since version 2.3.0 (an option since 2.2.0), the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on,
and the prior vector gives their prior means:

<!-- R: 1838 -->
```java
BartModel bartMachineSparse = BartModel.fit(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).seed(1).sparse(true).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineSparse.predict(xInfTest))[2], 7));
```

```text
1.230399
```

In R, the posterior means of the weights (`split_probs`) single out the five predictors that matter (0.284, 0.253, 0.158, 0.142 and 0.089 for
$x_1$, $x_2$, $x_4$, $x_3$ and $x_5$); this package does not return them. By default, the prior down-weights the indicators of a factor's levels so
that all of them together weigh as much as a numeric predictor. A split on such an indicator separates one level from all others, which is slow
when many levels behave alike; with `factorOrders(30)`, every factor with more than two levels becomes 30 numeric predictors, each with the
levels in a random order, so that a split separates two random sets of levels (Deshpande 2025).

### Interaction effect detection

Two predictors interact in a tree if they appear together on a path from the root to a leaf. Counting such pairs (a predictor may interact with
itself) over the trees and the posterior draws measures how important each interaction is. On the Friedman function with 10 predictors
($n = 500$, the last five noise), averaged over 25 models as in R (the model itself and 24 new ones; the averages and standard deviations of the
new ones are combined with the model's own counts):

```java
Frame interTrain = Frame.read(data.resolve("friedman_interactions_train.csv"));
DataTable xIt = interTrain.without("y").table();
double[] yIt = interTrain.numbers("y");
BartOptions itOptions = BartOptions.builder().numChains(4).seed(1).build();
BartModel bartMachineIt = BartModel.fit(xIt, Response.numeric(yIt), itOptions, run);
Interactions others = Bart.interactions(xIt, Response.numeric(yIt), itOptions, 24, run);
int[][] own = bartMachineIt.interactionCounts();
int p = own.length;
double[][] mean = new double[p][p], sd = new double[p][p];
for (int i = 0; i < p; i++) {
    for (int j = 0; j < p; j++) {
        double m = others.mean().get(i, j), s = others.sd().get(i, j);
        if (Double.isNaN(m)) {
            mean[i][j] = sd[i][j] = Double.NaN;
            continue;
        }
        double sum = 24 * m + own[i][j], squares = 23 * s * s + 24 * m * m + (double) own[i][j] * own[i][j];
        mean[i][j] = sum / 25;
        sd[i][j] = Math.sqrt((squares - sum * sum / 25) / 24);
    }
}
Interactions interactions = new Interactions(others.featureNames(), Matrix.of(mean), Matrix.of(sd), 25);
Plots.interactions(interactions, 10).savePng(figures.resolve("interactions.png"), 1000, 500);
```

![The ten most important interactions](vignette-figures/interactions.png)

The interaction between $x_1$ and $x_2$ is far ahead of all others: the model captures the single true interaction, the $\sin(\pi x_1 x_2)$
term. Which interactions are *significant* is not addressed here.

### Interaction constraints

`interactionConstraints` restricts which predictors may interact. It is a list of groups of predictors (by name; a factor stands for all its
indicators). Below splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors
that belong to no group are unconstrained. A group of one predictor makes its effect additive. In the Friedman function only $x_1$ and $x_2$
interact, so we allow this interaction alone and compare with the default model on 1,000 test observations:

<!-- R: 1960 -->
```java
Frame interTest = Frame.read(data.resolve("friedman_interactions_test.csv"));
DataTable xItTest = interTest.without("y").table();
double[] yItTest = interTest.numbers("y");
BartModel bartMachineConstrained = BartModel.fit(xIt, Response.numeric(yIt), itOptions.toBuilder()
        .interactionConstraints(List.of(List.of("X1", "X2"), List.of("X3"), List.of("X4"), List.of("X5"))).build(), run);
System.out.println(Report.signif(Report.errors(yItTest, bartMachineIt.predict(xItTest))[2], 7));
```

```text
1.218388
```

<!-- R: 1971 -->
```java
System.out.println(Report.signif(Report.errors(yItTest, bartMachineConstrained.predict(xItTest))[2], 7));
```

```text
1.181743
```

The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve out-of-sample performance, as
an informed prior on the covariates does.

### Split values from a grid

By default the split value of a rule is drawn from the distinct values of the predictor in the node. With `numCuts`, it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, as other BART implementations do. Such a grid has few cuts where the values are dense
and many among the extreme values, so it can help with heavy-tailed predictors. Three log-normal predictors, two with a linear effect (drawn by R):

<!-- R: 1997 -->
```java
Frame heavyTrain = Frame.read(data.resolve("heavy_tailed_train.csv")), heavyTest = Frame.read(data.resolve("heavy_tailed_test.csv"));
DataTable xHeavy = heavyTrain.without("y").table(), xHeavyTest = heavyTest.without("y").table();
double[] yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y");
BartModel bartMachineHeavy = BartModel.fit(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).build(), run);
BartModel bartMachineGrid = BartModel.fit(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).numCuts(100).build(), run);
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineHeavy.predict(xHeavyTest))[2], 7));
```

```text
42.26121
```

<!-- R: 2013 -->
```java
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineGrid.predict(xHeavyTest))[2], 7));
```

```text
36.35189
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error
was 3% *higher* with the grid. For predictors without heavy tails the grid was neutral or slightly worse, so it is not the default.

### Additions to the sampler of 2.3.0

R's vignette continues with five additions to the sampler of version 2.3.0, which this package does not wrap yet, so they are left out here:

- **A linear part and random intercepts** (R's `linear_covariates` and `random_intercepts`): not in this package yet.
- **Censored responses** (R's `censored` responses with an upper and a lower bound): not in this package yet.
- **Ordinal responses** (R's cumulative probit for an ordered factor): not in this package yet.
- **Heteroskedastic BART** (R's sum of trees for the log variance): not in this package yet.
- **Bayesian causal forests** (R's `bart_machine_bcf`): not in this package yet.

### Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ somewhat.
Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model). R's
`bartMachineArr` builds `R` models (10 by default) with the settings of a given model, and `predict_bartMachineArr` averages their predictions. Here
`Bart.replicates` builds the other models, with the same seeds as R's, so that with the model they are R's array to the last bit, and `Bart.averagePrediction` averages
their predictions (both by the engine). On the Friedman data with 10 covariates and the 1,000 test observations of the section on interaction
constraints:

<!-- R: 2285 -->
```java
List<BartModel> bartMachineArr = new ArrayList<>(List.of(bartMachineIt));
bartMachineArr.addAll(Bart.replicates(xIt, Response.numeric(yIt), itOptions, 9, run));
double[] yHatArr = Bart.averagePrediction(bartMachineArr, xItTest, run.numThreads());
System.out.println(Report.signif(Report.errors(yItTest, yHatArr)[2], 7));
```

```text
1.187795
```

compared with an RMSE of 1.218 for the single model, at ten times the cost.

### Saving models

A model is saved in the engine's own format, which every bartMachine package reads: a model saved in Java can be loaded in R (`bart_machine_import`
reads R's export format; the engine's format is read by the packages of the other languages), Python, Julia and the others, and predicts the same
bits. The training data are not saved.

As in R's example, the model of the interaction data above (R's `bartMachine(X, y, seed = 1)`) is saved, loaded again and asked for the first
four rows:

<!-- R: 2319 -->
```java
Path saved = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.save(saved);
try (BartModel loaded = BartModel.load(saved)) {
    double[] firstFour = loaded.predict(interTrain.without("y").rows(0, 4).table());
    System.out.println(Arrays.stream(firstFour).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
}
Files.delete(saved);
```

```text
11.793451 22.800002 17.371068 4.943553
```

The file is the engine's model file, which R's `bart_machine_save` writes too, with the same bytes for the same model. Its size in megabytes,
and whether the loaded model predicts the same:

<!-- R: 2396 -->
```java
Path demo = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.save(demo);
System.out.println(Files.size(demo) / 1e6);
try (BartModel loadedDemo = BartModel.load(demo)) {
    DataTable firstFourRows = interTrain.without("y").rows(0, 4).table();
    System.out.println(Arrays.equals(loadedDemo.predict(firstFourRows), bartMachineIt.predict(firstFourRows)));
}
Files.delete(demo);
```

```text
1.29143
true
```

A loaded model predicts and gives intervals, its draws of $\sigma^2$ and its trees, but the functions that need the training data (partial
dependence over the training data, the permutation tests, cross-validation) need the data again. The format does not hold the class labels of a
classification model: give them to `BartModel.load(file).withClassLabels(...)`.

### Reproducibility

A `seed` makes a model reproducible: each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021), started from the
seed. With `numChains` set, a seeded model is the same for any number of threads; the seed also determines every random step of the functions
that work with the data (the folds of cross-validation, the permutations and the replicates). Using the Friedman data from above, with four
threads and with one:

```java
BartModel bm4 = BartModel.fit(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(4));
BartModel bm1 = BartModel.fit(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(1));
System.out.println(Arrays.equals(bm4.predict(xIt), bm1.predict(xIt)));
```

```text
true
```

Since version 2.2.0 a model with a given seed is the same on every platform, and in every language.

## bartMachine Package Features for Classification

The data are those of 332 Pima Indians (`Pima.te` of the R package MASS), of whom 109 were diagnosed with diabetes, the binary response. There are
seven continuous predictors (blood pressure, glucose concentration and others) and no missing values. MASS is under the GPL, so the data are not
in this repository: the code downloads them, once, from the Rdatasets collection, and checks that they are the data of R's vignette.

```java
Path pimaFile = data.resolve("downloaded/Pima.te.csv");
String url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
String expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
if (!Files.exists(pimaFile)) {
    Files.createDirectories(pimaFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(url)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(url + ": HTTP " + got.statusCode());
    }
    Files.write(pimaFile, got.body());
}
String sha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(pimaFile)));
if (!sha256.equals(expected)) {
    throw new IllegalStateException(url + " has the SHA-256 " + sha256 + ", not " + expected + ": the numbers below are R's only for those data");
}
Frame pima = Frame.read(pimaFile).without("rownames");
DataTable xPima = pima.without("type").table();
String[] diabetes = pima.texts("type");
System.out.println(xPima + ", " + Arrays.stream(diabetes).filter("Yes"::equals).count() + " with diabetes");
```

```text
DataTable[332 rows, columns [npreg, glu, bp, skin, bmi, ped, age]], 109 with diabetes
```

A classification model has no prior on $\sigma^2$, so $q$ and $\nu$ do not apply. The response is a `Response.classes`: two labels, of which one
is the class whose probability the model predicts. R predicts the probability of the first level of the factor, here "No"; this package takes
the second label in sorted order unless it is told otherwise, so we tell it "No", which makes every probability below R's.

For classification, R's `bartMachineCV` chooses by the out-of-fold Brier score (the mean squared difference between the predicted probability
and the 0/1 outcome), over $k = 2$ and $m \in \{50, 200\}$ (with `sample_k`, which draws $k$ for classification by default since version 2.3.0, $k$ is only the start of its draws, so R's default grid for classification has the one value 2), with the folds' models built with one chain per core, four:

<!-- R: 2533 -->
```java
Response diabetesResponse = Response.classes(diabetes, "No");
Grid classificationGrid = Grid.builder().k(2).numTrees(50, 200).build();
CrossValidation pimaCv = Bart.crossValidate(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(), classificationGrid, 5, run);
double[] isNo = Arrays.stream(diabetes).mapToDouble(v -> v.equals("No") ? 1 : 0).toArray();
double[] brier = new double[classificationGrid.size()];
for (int g = 0; g < brier.length; g++) {
    double[] probabilities = pimaCv.predictions().column(g);
    brier[g] = Bart.classificationErrors(isNo, probabilities, 0.5).brier();
}
int best = IntStream.range(0, brier.length).reduce((a, b) -> brier[b] < brier[a] ? b : a).orElseThrow();
BartOptions pimaOptions = classificationGrid.at(best, BartOptions.builder().numChains(4).seed(1).build());
BartModel bartMachinePima = BartModel.fit(xPima, diabetesResponse, pimaOptions, run);
System.out.printf("  bartMachine CV win: k: %s m: %d%n", Report.round(pimaOptions.k(), 2), pimaOptions.numTrees());
```

```text
  bartMachine CV win: k: 2 m: 50
```

(`CrossValidation.errors()` is the misclassification rate for classification, R's `loss_function = "misclassification"`; the Brier score and the
log loss are computed from the out-of-fold probabilities.)

<!-- R: 2544 -->
```java
Report.classification(bartMachinePima, xPima, diabetes, 0.5);
```

```text
bartMachine for classification

training data size: n = 332 and p = 7
4 chains, 50 trees, 250 burn-in and 1000 post. samples

split R-hat for num leaves: 1.090 (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       212.000        11.000        0.049
actual Yes       36.000        73.000        0.330
use errors        0.145         0.131        0.142
```

For classification, $\hat{R}$ is that of the number of leaves, since there is no $\sigma^2$. The out-of-fold Brier score of every grid point,
lowest first:

<!-- R: 2571 -->
```java
System.out.println("  k num_trees oos_error");
IntStream.range(0, brier.length).boxed().sorted(Comparator.comparingDouble(g -> brier[g])).forEach(g -> System.out.printf("%s %d %s%n",
        Report.round(classificationGrid.at(g, BartOptions.defaults()).k(), 1), classificationGrid.at(g, BartOptions.defaults()).numTrees(),
        Report.round(brier[g], 4)));
```

```text
  k num_trees oos_error
2 50 0.1559
2 200 0.1569
```

On these data 50 trees are better than 200.

R's classification models have a threshold, `prob_rule_class`, above which the probability of the target class ("No") classifies a row as "No".
The model has an error rate of 33.0% for "Yes". *Raising* the threshold for "No" predicts "Yes" more often. In this package the threshold is an
argument of `classify`, not a setting of the model. R's example builds a model with the default settings (50 trees) and `prob_rule_class = 0.7`; here that model is
given the threshold when it classifies:

<!-- R: 2609 -->
```java
BartModel bartMachinePimaDefault = BartModel.fit(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(), run);
Report.classification(bartMachinePimaDefault, xPima, diabetes, 0.7);
```

```text
bartMachine for classification

training data size: n = 332 and p = 7
4 chains, 50 trees, 250 burn-in and 1000 post. samples

split R-hat for num leaves: 1.090 (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       177.000        46.000        0.206
actual Yes       13.000        96.000        0.119
use errors        0.068         0.324        0.178
```

This lowers the error for "Yes" to 11.9%, at the expense of the error for "No". The threshold should be chosen for the problem at hand.

Out-of-sample statistics, by 10-fold cross-validation:

<!-- R: 2639 -->
```java
CrossValidation pimaTenFold = Bart.crossValidate(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oosProbabilities = pimaTenFold.predictions().column(0);
Report.confusion(diabetes, oosProbabilities, 0.5, List.of("No", "Yes"));
```

```text
           predicted No predicted Yes model errors
actual No       199.000        24.000        0.108
actual Yes       46.000        63.000        0.422
use errors        0.188         0.276        0.211
```

<!-- R: 2649 -->
```java
ClassificationErrors oosErrors = Bart.classificationErrors(isNo, oosProbabilities, 0.5);
System.out.println("brier_score " + Report.signif(oosErrors.brier(), 7) + "\nlog_loss " + Report.signif(oosErrors.logLoss(), 7));
```

```text
brier_score 0.1504092
log_loss 0.4653977
```

Probabilities (of "No") and labels can be predicted for any rows:

<!-- R: 2670 -->
```java
DataTable firstTwo = pima.without("type").rows(0, 2).table();
System.out.println(Arrays.stream(bartMachinePima.predict(firstTwo)).mapToObj(v -> Report.round(v, 3)).collect(Collectors.joining(" ")));
```

```text
0.41 0.892
```

```java
System.out.println(String.join(" ", bartMachinePima.classify(firstTwo, 0.5)));
```

```text
Yes No
```

In the covariate tests, the statistic is the misclassification error instead of the pseudo-$R^2$, and the $p$ value is the share of the samples,
the model counted among them, with a *lower or equal* error. The test of `age`:

<!-- R: 2698 -->
```java
PermutationTest ageTest = Bart.permutationTest(xPima, diabetesResponse, pimaOptions, List.of("age"), 100, run);
System.out.println("p = " + Report.signif(ageTest.pValue(), 7));
Plots.permutationTest(ageTest, true, xPima.rows(), "bartMachine test for importance of age").savePng(figures.resolve("cov_test_age.png"), 600, 450);
```

```text
p = 0.00990099
```

![Test of age](vignette-figures/cov_test_age.png)

The effect of `age` on diabetes, controlling for the other predictors, is not significant at the 5% level, although it comes close.

Partial dependence is now on the probit scale of the probability of "No":

```java
double[] gluAt = Quantiles.of(pima.numbers("glu"), levels);
Plots.partialDependence(bartMachinePima, xPima, "glu", gluAt, 0.95).savePng(figures.resolve("pd_glu.png"), 600, 450);
```

![Partial dependence on glucose](vignette-figures/pd_glu.png)

As glucose increases, the probit of not having diabetes decreases roughly linearly. Credible intervals are on the probability scale; prediction
intervals do not exist for classification, as the probit model has no noise term:

<!-- R: 2746 -->
```java
Intervals pimaIntervals = bartMachinePima.credibleIntervals(firstTwo, 0.95);
System.out.println("ci_lower ci_upper");
for (int i = 0; i < 2; i++) {
    System.out.println(Report.round(pimaIntervals.lower()[i], 3) + " " + Report.round(pimaIntervals.upper()[i], 3));
}
```

```text
ci_lower ci_upper
0.136 0.737
0.712 0.99
```

`posterior()` gives the draws of the probabilities.

### More than two classes

R's vignette shows a multiclass model of the `iris` data, which is not among the data files of `bindings/vignette/data`, so the example is left out
here. A response with three or more classes makes a `MulticlassModel` in this package too, with R's three methods (`probit_independent` by
default, `sequential` and `probit`) and, for the same data, R's numbers; the guide shows it.

## Models Built on the Fits

Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a
treatment, survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more
ordinary BART models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are available in every
language that the engine is bound to; in Java they are `WrapperModel`, built by `fitCausal`, `fitSurvival`, `fitCompetingRisks`, `fitRecurrent` and
`fitHurdle`. They take the `BartOptions` of the fits (the prior and the chains: `numTrees`, `numSamples`, `seed`, ...), with the same defaults, and
a `WrapperOptions` for their own settings; their results are `Results`, arrays named as in R. As above, `numChains(4)` makes the numbers R's,
whose vignette runs on four cores. Prior weights of the covariates, interaction constraints and missing covariate values work as in plain models
(the last subsection).

The data that R's vignette draws with R's random numbers are read from `bindings/vignette/data`.

### Causal effects of a treatment

`WrapperModel.fitCausal` estimates the effect of a binary treatment $z$ on a response as Hill (2011) proposed. The response surface $f(\mathbf{x}, z)$
is a BART model with the treatment as one more covariate. Every unit is predicted under treatment and under control, and the differences
$f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are draws of the individual (conditional) effects. Their averages over all units, the
treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC); they are averages
over the units in the data, the conditional average effects of R's bartCause. By default a probit BART model of the treatment is fit first, and its
posterior mean, the estimated propensity score, becomes a covariate of the response model, which protects against the confounding that the
regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit by classification (`WrapperOptions.binary`), and
the effects are then differences of probabilities.

<!-- R: 2927 -->
```java
Frame causalData = Frame.read(data.resolve("causal.csv"));
BartOptions wrapperFits = BartOptions.builder().numChains(4).seed(1).build();
WrapperModel causal = WrapperModel.fitCausal(causalData.without("z", "y").table(), causalData.numbers("z"), causalData.numbers("y"),
        wrapperFits, WrapperOptions.defaults(), run);
Results causalSummary = causal.summary();
Matrix estimates = causalSummary.matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
int units = (int) causalSummary.scalar("num_units"), treated = (int) causalSummary.scalar("num_treated");
int[] unitCounts = {units, treated, units - treated};
System.out.println("causal effects of a binary treatment (continuous response)");
System.out.printf("n = %d (%d treated), propensity score as covariate: estimated%n", units, treated);
System.out.printf("overlap rule \"sd\" flags %d units%n%n", (int) causalSummary.scalar("num_flagged"));
System.out.println(" estimand estimate     sd lower_95 upper_95   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%9s %8s %6s %8s %8s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.round(estimates.get(i, 0), 3),
            Report.signif(estimates.get(i, 1), 4), Report.round(estimates.get(i, 2), 3), Report.round(estimates.get(i, 3), 3), unitCounts[i]);
}
```

```text
causal effects of a binary treatment (continuous response)
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 7 units

 estimand estimate     sd lower_95 upper_95   n
      ATE    1.299 0.1027    1.092    1.498 500
      ATT    1.307 0.1097    1.089    1.517 263
      ATC     1.29 0.1082    1.081    1.509 237
```

`causal.fitResults()` holds the posterior mean, standard deviation and credible interval of every unit's effect (`cate_mean`, `cate_sd`,
`cate_lower`, `cate_upper`) and their draws (`cate_draws`); `causalEffects` gives them at new covariates. Where treated and control units do not
overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of its factual prediction. Units are
flagged by the rules of Hill and Su (2013), as in bartCause (`WrapperOptions.Builder.overlapRule`: `SD` or `CHISQ`), and are left out of the
averages with `excludeFlagged(true)`. R's `tidy()` gives the estimates as a data frame; in Java they are the rows of `estimates`:

<!-- R: 2960 -->
```java
System.out.println("term  estimate std.error  conf.low conf.high   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%-4s %9s %9s %9s %9s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.signif(estimates.get(i, 0), 7),
            Report.signif(estimates.get(i, 1), 7), Report.signif(estimates.get(i, 2), 7), Report.signif(estimates.get(i, 3), 7), unitCounts[i]);
}
```

```text
term  estimate std.error  conf.low conf.high   n
ATE   1.298856 0.1027012  1.091851  1.498197 500
ATT   1.307159 0.1096629  1.089061  1.516982 263
ATC   1.289643 0.1081605  1.080963  1.509333 237
```

### Survival times

`WrapperModel.fitSurvival` fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or `numTimePoints` quantiles of them,
form a grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event
then and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
$h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one of the survival
function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$. We use the lung cancer data `lung` of the R package survival,
which is under the LGPL and so is downloaded, once, like `Pima.te` below:

<!-- R: 3008 -->
```java
Path lungFile = data.resolve("downloaded/lung.csv");
String lungUrl = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
String lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
if (!Files.exists(lungFile)) {
    Files.createDirectories(lungFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(lungUrl)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(lungUrl + ": HTTP " + got.statusCode());
    }
    Files.write(lungFile, got.body());
}
String lungSha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(lungFile)));
if (!lungSha256.equals(lungExpected)) {
    throw new IllegalStateException(lungUrl + " has the SHA-256 " + lungSha256 + ", not " + lungExpected + ": the numbers below are R's only for those data");
}
Frame lung = Frame.read(lungFile).without("rownames");
lung = new Frame(List.of("time", "status", "age", "sex", "ph.ecog"), Stream.of("time", "status", "age", "sex", "ph.ecog")
        .map(lung::texts).toList()).completeRows();                                     // R's na.omit() of these columns
DataTable lungX = lung.without("time", "status").table();
int[] died = Arrays.stream(lung.numbers("status")).mapToInt(s -> s == 2 ? 1 : 0).toArray();
WrapperModel surv = WrapperModel.fitSurvival(lungX, lung.numbers("time"), died, wrapperFits, WrapperOptions.builder().numTimePoints(20).build(), run);
DataTable newPatients = DataTable.builder().numbers("age", new double[] {62, 62}).numbers("sex", new double[] {1, 2})
        .numbers("ph.ecog", new double[] {1, 1}).build();
Results curves = surv.eventCurves(newPatients, 365, 0.95, run.numThreads());
double[] grid = curves.get("times");
Matrix survival = curves.matrix("survival_mean"); // times x rows
System.out.println("     " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(grid[j], 0))).collect(Collectors.joining()));
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println("[" + (i + 1) + ",] " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(survival.get(j, row), 3)))
            .collect(Collectors.joining()));
}
```

```text
         53    81   107   145   167   181
[1,]  0.939 0.881 0.828 0.775 0.724 0.679
[2,]   0.97 0.939 0.911  0.88 0.851 0.824
```

<!-- R: 3023 -->
```java
System.out.println("estimate lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %5s %5s%n", Report.round(curves.get("median_estimate")[i], 0), Report.round(curves.get("median_lower")[i], 0),
            Report.round(curves.get("median_upper")[i], 0));
}
```

```text
estimate lower upper
     284   210   363
     457   332   624
```

<!-- R: 3031 -->
```java
System.out.println("estimate   sd lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %4s %5s %5s%n", Report.round(curves.get("rmst_mean")[i], 1), Report.round(curves.get("rmst_sd")[i], 1),
            Report.round(curves.get("rmst_lower")[i], 1), Report.round(curves.get("rmst_upper")[i], 1));
}
```

```text
estimate   sd lower upper
   257.5 15.6 226.9   287
   301.4 14.5 271.4 328.3
```

The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and their
restricted mean survival times over the first year. `hazardRatio` gives the posterior of the ratio of the average hazards of two sets of
covariates at every grid time, and of the hazards summed over the grid (the last element). With every patient's sex set to female and to male:

<!-- R: 3050 -->
```java
Frame women = lung.withMissing("sex"), men = lung.withMissing("sex");
Arrays.fill(women.texts("sex"), "2");
Arrays.fill(men.texts("sex"), "1");
Results hr = surv.hazardRatio(women.without("time", "status").table(), men.without("time", "status").table(), 1, 0.95, run.numThreads());
int last = hr.get("mean").length - 1;
System.out.println("   time estimate   median     lower     upper");
System.out.printf("average %s %s %s %s%n", Report.signif(hr.get("mean")[last], 7), Report.signif(hr.get("median")[last], 7),
        Report.signif(hr.get("lower")[last], 7), Report.signif(hr.get("upper")[last], 7));
```

```text
   time estimate   median     lower     upper
average 0.6878696 0.6786875 0.5031516 0.9258533
```

### Competing risks and recurrent events

`WrapperModel.fitCompetingRisks` takes an event code 0 for a censored time and $1, \dots, C$ for the type of event (Sparapani et al. 2020). Model
$c$ fits the probability of event $c$ at a grid time for subjects at risk that had none of the events $1, \dots, c - 1$ then. The likelihood is a
product over the models, so their posteriors are independent and their draws can be paired. `eventCurves` adds the cumulative incidence of each
type of event. In a simulation where the rate of event 1 grows with $x_1$ and that of event 2 with $x_2$ (drawn by R):

<!-- R: 3072 -->
```java
Frame risksData = Frame.read(data.resolve("competing_risks.csv"));
WrapperModel risks = WrapperModel.fitCompetingRisks(risksData.without("time", "cause").table(), risksData.numbers("time"),
        Arrays.stream(risksData.numbers("cause")).mapToInt(c -> (int) c).toArray(), wrapperFits, WrapperOptions.builder().numTimePoints(15).build(), run);
DataTable twoRows = DataTable.builder().numbers("x1", new double[] {0.9, 0.1}).numbers("x2", new double[] {0.1, 0.9}).build();
Results riskCurves = risks.eventCurves(twoRows, Double.NaN, 0.95, run.numThreads());
double[] riskTimes = riskCurves.get("times");
Matrix incidence = riskCurves.matrix("incidence_mean"); // times x (rows, then events)
int[] at = {4, 9, 14};
for (int c = 0; c < 2; c++) {
    System.out.printf(", , event_%d%n%n", c + 1);
    System.out.println("     " + Arrays.stream(at).mapToObj(j -> String.format(" %10.7f", riskTimes[j])).collect(Collectors.joining()));
    for (int i = 0; i < 2; i++) {
        int column = i + 2 * c;
        System.out.println("[" + (i + 1) + ",] " + Arrays.stream(at).mapToObj(j -> String.format(" %10s", Report.round(incidence.get(j, column), 3)))
                .collect(Collectors.joining()));
    }
    System.out.println();
}
```

```text
, , event_1

       0.6254741  1.6173695 12.7674382
[1,]       0.324       0.66      0.846
[2,]       0.132      0.235      0.303

, , event_2

       0.6254741  1.6173695 12.7674382
[1,]       0.054      0.099      0.144
[2,]       0.297      0.546      0.689

```

`WrapperModel.fitRecurrent` fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its
records run to the end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the
last one, so the intensity can depend on the history. `recurrent` gives the intensity at every record and its running sum, the expected number of
events up to that time given the history:

<!-- R: 3109 -->
```java
Frame subjects = Frame.read(data.resolve("recurrent.csv")), events = Frame.read(data.resolve("recurrent_events.csv"));
double[] endTime = subjects.numbers("end_time");
List<List<Double>> history = new ArrayList<>();
for (int i = 0; i < subjects.rows(); i++) {
    history.add(new ArrayList<>());
}
double[] eventSubject = events.numbers("subject"), eventTime = events.numbers("time");
for (int k = 0; k < eventSubject.length; k++) {
    history.get((int) eventSubject[k] - 1).add(eventTime[k]);
}
double[][] eventTimes = history.stream().map(h -> h.stream().mapToDouble(Double::doubleValue).toArray()).toArray(double[][]::new);
DataTable subjectX = subjects.without("end_time").table();
WrapperModel recurrent = WrapperModel.fitRecurrent(subjectX, eventTimes, endTime, wrapperFits, WrapperOptions.defaults(), run);
Results expectedEvents = recurrent.recurrent(subjectX, eventTimes, endTime, 0.95, run.numThreads());
double[] xs = subjects.numbers("x");
System.out.println("      x end_time observed estimate    sd lower upper");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %5s %8d %8d %8s %5s %5s %5s%n", i + 1, Report.round(xs[i], 3), (int) endTime[i], eventTimes[i].length,
            Report.round(expectedEvents.get("expected_mean")[i], 3), Report.round(expectedEvents.get("expected_sd")[i], 3),
            Report.round(expectedEvents.get("expected_lower")[i], 3), Report.round(expectedEvents.get("expected_upper")[i], 3));
}
```

```text
      x end_time observed estimate    sd lower upper
1 0.168       23        1    0.883 0.165 0.545 1.198
2 0.808       29        2    3.689 0.297 3.131 4.301
3 0.385       42        1    2.184 0.335 1.459 2.857
```

### Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise
is neither normal nor of constant variance. `WrapperModel.fitHurdle` fits two models, as in the two-part models of Linero et al. (2020): probit
BART of whether $y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ on the rows with $y > 0$, with mean $\mu(\mathbf{x})$ and
error variance $\sigma^2$. Each pair of posterior draws gives a draw of the mean response $p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one
from the posterior predictive distribution, which is zero with probability $1 - p(\mathbf{x})$ and log-normal otherwise.

<!-- R: 3143 -->
```java
Frame hurdleData = Frame.read(data.resolve("hurdle.csv"));
WrapperModel hurdle = WrapperModel.fitHurdle(hurdleData.without("y").table(), hurdleData.numbers("y"), wrapperFits, WrapperOptions.defaults(), run);
DataTable hurdleNew = DataTable.builder().numbers("x1", new double[] {0.1, 0.9}).numbers("x2", new double[] {0.5, 0.5}).build();
Results h = hurdle.hurdle(hurdleNew, 0.95, null, false, run.numThreads());
String[] hurdleColumns = {"mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"};
System.out.println("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean");
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println((i + 1) + " " + Arrays.stream(hurdleColumns).map(c -> String.format("%8s", Report.round(h.get(c)[row], 3)))
            .collect(Collectors.joining(" ")));
}
```

```text
  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1    1.407    0.632    2.599        0    9.076    0.741    5.417
2    3.351    2.293    4.765        0    9.533    0.183    4.102
```

`y_hat` is the posterior mean of $E(y \mid \mathbf{x})$ with its credible interval; the prediction interval of a new response starts at zero for both
rows, which have a zero with probability 0.741 and 0.183.

### Prior weights, constraints and missing values

The settings `covPriorVec`, `interactionConstraints`, `useMissingData` and `missingIndicators` of `BartOptions` work in all five models and apply to
every model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts of the hurdle model.
The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; `WrapperOptions.Builder.addedWeights` sets theirs too. An added column
that no group of `interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary
with the covariates and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. With
`useMissingData(true)` the covariates may have missing values, which the trees handle as in plain models (Kapelner and Bleich 2015) in the propensity
model and the person-time records too. Here a quarter of `x2` is missing (empty fields of the file), and the treatment, in a group of its own,
cannot interact with the covariates, so the response is additive in it and every unit has the same effect:

<!-- R: 3186 -->
```java
Frame optionsData = Frame.read(data.resolve("wrapper_options.csv"));
WrapperModel constrained = WrapperModel.fitCausal(optionsData.without("z", "y").table(), optionsData.numbers("z"), optionsData.numbers("y"),
        wrapperFits.toBuilder().useMissingData(true)
                .interactionConstraints(List.of(List.of("x1", "x2", "propensity_score"), List.of("treatment"))).build(),
        WrapperOptions.defaults(), run);
Results constrainedSummary = constrained.summary();
Matrix constrainedEstimates = constrainedSummary.matrix("estimates");
int all = (int) constrainedSummary.scalar("num_units"), treatedToo = (int) constrainedSummary.scalar("num_treated");
int[] constrainedCounts = {all, treatedToo, all - treatedToo};
System.out.println("  estimand estimate        sd    lower    upper   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %8s %8s %9s %8s %8s %3d%n", i + 1, List.of("ATE", "ATT", "ATC").get(i), Report.signif(constrainedEstimates.get(i, 0), 7),
            Report.signif(constrainedEstimates.get(i, 1), 7), Report.signif(constrainedEstimates.get(i, 2), 7),
            Report.signif(constrainedEstimates.get(i, 3), 7), constrainedCounts[i]);
}
```

```text
  estimand estimate        sd    lower    upper   n
1      ATE 1.463629 0.1083797 1.245276 1.684756 500
2      ATT 1.463629 0.1083797 1.245276 1.684756 247
3      ATC 1.463629 0.1083797 1.245276 1.684756 253
```

<!-- R: 3204 -->
```java
double[] cate = constrained.fitResults().get("cate_mean");
System.out.println(Report.signif(Arrays.stream(cate).min().orElseThrow(), 7) + " " + Report.signif(Arrays.stream(cate).max().orElseThrow(), 7));
```

```text
1.463629 1.463629
```

## Discussion

This package brings bartMachine to Java with the engine of the R package, so a model built here is the model built in R: the same trees, the same
draws, the same intervals and tests, as every number of this document shows. It needs nothing but Java 22 or later. What it leaves to the user, and R
does not, is listed where it comes up: the linear model of `linearity_test`, the diagnostics of `bart_machine_convergence_diagnostics` beyond those
of $\sigma^2$ (or the number of leaves), the cross-validated variable selection, the averages of `bartMachineArr`, the posterior weights of the
sparse prior and R's searches for hyperparameters. The additions to the sampler of version 2.3.0 (Section "Additions to the sampler of 2.3.0") are not in it yet. The calibration study that compares bartMachine with other BART packages is described in R's vignette.

## Appendix

<!-- theory part 2 -->

## Sampling to Modify Tree Structure

This section provides details on the implementation of Equation (5) (steps 1, 3, ..., $2m-1$), the Metropolis-Hastings step for sampling new trees. Recall from Section *Posterior Distribution and Prediction* that trees can be altered via growing new child nodes from an existing terminal node, pruning two terminal nodes such that their parent becomes terminal, or changing the splitting rule in a node.

Below is the Metropolis ratio (Gelman et al. 2004, 291) where the parameter sampled is the tree and the data are the responses unexplained by other trees denoted by $\boldsymbol{R}$. We denote the new, proposal tree with an asterisk and the original tree without the asterisk.

$$\begin{aligned}
\tag{9}
r = \frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} \frac{\mathbb{P}\left(\mathcal{T}_{*}~|~\boldsymbol{R}, \sigma^2\right)}{\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right)}.
\end{aligned}$$

We accept a draw from the posterior distribution of trees if a draw from a standard uniform distribution is less than the value of $r$. Immediately we note that it is difficult (if not impossible) to calculate the posterior probabilities for the trees themselves. Instead, we employ Bayes' rule,

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{}~|~\boldsymbol{R}, \sigma^2\right) = \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right) \mathbb{P}\left(\mathcal{T}_{}~|~\sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\sigma^2\right)},
\end{aligned}$$

and plug the result into Equation (9) to obtain:

$$\begin{aligned}
r &=& \underbrace{\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)}}_{\text{transition ratio}} ~~~\times~~~ \underbrace{\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)}}_{\text{likelihood ratio}} ~~~\times \underbrace{\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)}}_{\text{tree structure ratio}}.
\end{aligned}$$

Note that the probability of the tree structure is independent of $\sigma^2$.

The goal of this section is to explicitly calculate $r$ for all possible tree proposals --- GROW, PRUNE and CHANGE. For each proposal, the calculations are organized into separate sections detailing each of the three ratios --- transition, likelihood and tree structure. Note that our actual implementation uses the following expressions in log form for numerical accuracy.

### Grow Proposal

#### Transition Ratio

Transitioning from the original tree to a new tree involves growing two child nodes from a current terminal node:

$$\begin{aligned}
\tag{10}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathbb{P}\left(\text{GROW}\right) \mathbb{P}\left(\text{selecting $\eta$ to grow from}\right) \times \\ \nonumber
&& \mathbb{P}\left(\text{selecting the $j$th attribute to split on}\right) \times \\ \nonumber
&& \mathbb{P}\left(\text{selecting the $i$th value to split on}\right) \\ \nonumber
&=& \mathbb{P}\left(\text{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{})|} \frac{1}{p_{\text{adj}}(\eta)} \frac{1}{n_{j\cdot\text{adj}}(\eta)}.
\end{aligned}$$

A terminal node is *growable* if it has at least two observations and some predictor has two or more distinct values among them; we write $g(\eta) = 1$ if $\eta$ is growable and $g(\eta) = 0$ otherwise, and $\mathcal{G}(\mathcal{T}_{})$ for the set of growable terminal nodes of $\mathcal{T}_{}$. We choose one of the $|\mathcal{G}(\mathcal{T}_{})|$ growable terminal nodes uniformly, which we denote the $\eta$th node, and then we pick an attribute and split point. $p_{\text{adj}}(\eta)$ denotes the number of predictors left available to split on. This can be less than $p$ if certain predictors do not have two or more unique values once the data reaches the $\eta$th node. For example, this regularly occurs if a dummy variable was split on in some node higher up in the lineage. $n_{j\cdot\text{adj}}(\eta)$ denotes the number of *unique* values left in the $p$th attribute after adjusting for parents' splits.

Transitioning from the new tree back to the original tree involves pruning that node:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) = \mathbb{P}\left(\text{PRUNE}\right) \mathbb{P}\left(\text{selecting $\eta$ to prune from}\right) =  \mathbb{P}\left(\text{PRUNE}\right)\frac{1}{w_2^*},
\end{aligned}$$

where $w_2^*$ denotes the number of second generation internal nodes (nodes with two terminal child nodes) in the new tree. Thus, the full transition ratio is:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathbb{P}\left(\text{PRUNE}\right)}{\mathbb{P}\left(\text{GROW}\right)} \frac{|\mathcal{G}(\mathcal{T}_{})| ~ p_{\text{adj}}(\eta)~ n_{j\cdot\text{adj}}(\eta)}{w_2^*}.
\end{aligned}$$

Here $\mathbb{P}\left(\text{GROW}\right)$ is the probability of proposing a GROW step at $\mathcal{T}_{}$: a tree that is a single root node always proposes GROW, so $\mathbb{P}\left(\text{GROW}\right) = 1$ there, and otherwise it is the first element of `mhprobsteps`; $\mathbb{P}\left(\text{PRUNE}\right)$ is the second element. Note that when no terminal node is growable, the step is automatically rejected.

#### Likelihood Ratio

To calculate the likelihood, the tree structure determines which responses fall into which of the $b$ terminal nodes. Thus,

$$\begin{aligned}
\mathbb{P}\left(R_1, \ldots, R_n~|~\mathcal{T}_{}, \sigma^2\right) = \prod_{\ell=1}^{b} \mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right),
\end{aligned}$$

where each term on the right hand side is the probability of responses in one of the $b$ terminal nodes, which are independent by assumption. The $R_\ell$'s denote the data in the $\ell$th terminal node and where $n_\ell$ denotes how many observations are in each terminal node and $n = \sum_{\ell=1}^b n_\ell$.

We now find an analytic expression for the node likelihood term. Remember, if the mean in each terminal node, which we denote $\mu_\ell$, was known, then we would have $R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}\,|\, \mu_\ell \sigma^2~~{\buildrel \text{iid} \over \sim}~$ $\mathcal{N}\left(\mu_\ell,\,\sigma^2\right)$. BART requires $\mu_\ell$ to be integrated out, allowing the Gibbs sampler in Equation (5) to avoid dealing with jumping between continuous spaces of varying dimensions (Chipman, George, and McCulloch 2010, 275). Recall that one of the BART model assumptions is a prior on the average value of $\mu \sim \mathcal{N}\left(0,\,\sigma^2_\mu\right)$ and thus,

$$\begin{aligned}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) = \int_\mathbb{R}\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\mu_\ell, \sigma^2\right) \mathbb{P}\left(\mu_\ell; \sigma^2_\mu\right) d\mu_\ell,
\end{aligned}$$

which can be shown via completion of the square or convolution to be

$$\begin{aligned}
\tag{11}
\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right) &=& \frac{1}{\left(2\pi\sigma^2\right)^{n_\ell / 2}} \sqrt{ \frac{\sigma^2}{\sigma^2+ n_\ell \sigma^2_\mu}}  \times \\ 
&& \text{exp}\left(-\frac{1}{2\sigma^2} \left(\sum_{i=1}^{n_\ell} \left(R_{\ell_i} - \bar{R}_\ell\right)^2 - \frac{\bar{R}_\ell^2 n_\ell^2}{n_\ell + \frac{\sigma^2}{\sigma^2_\mu}}+ n_\ell \bar{R}_\ell^2\right)\right), \nonumber
\end{aligned}$$

where $\bar{R}_\ell$ denotes the mean response in the node and $R_{\ell_i}$ denotes the observations $i=1\ldots n_\ell$ in the node.

Since the likelihoods are solely determined by the terminal nodes, the proposal tree differs from the original tree by only the selected node to be grown, denoted by $\ell$, which becomes two children after the GROW step denoted by $\ell_L$ and $\ell_R$. Hence, the likelihood ratio becomes:

$$\begin{aligned}
\tag{12}
&& \frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} = \frac{\mathbb{P}\left(R_{\ell_{L,1}}, \ldots, R_{\ell_{L, n_{\ell,L}}}~|~\sigma^2\right) \mathbb{P}\left(R_{\ell_{R,1}}, \ldots, R_{R,\ell_{n_{\ell,R}}}~|~\sigma^2\right)}{\mathbb{P}\left(R_{\ell_1}, \ldots, R_{\ell_{n_\ell}}~|~\sigma^2\right)}.
\end{aligned}$$

Plugging Equation (11) into Equation (12) three times yields the ratio for the GROW step:

$$\begin{aligned}
 \sqrt{\frac{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}}~~\text{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} + \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu}\right)\right),
\end{aligned}$$

where $n_{\ell_L}$ and $n_{\ell_R}$ denote the number of data points in the newly grown left and right child nodes.

#### Tree Structure Ratio

In Section *Priors and Likelihood* we discussed the prior on the tree structure (where the splits occur) as well as the tree rules. For the entire tree,

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{}\right) &=& \prod_{\eta \in H_{\text{terminals}}} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)\right)^{g(\eta)}  \prod_{\eta \in H_{\text{internals}}} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \prod_{\eta \in H_{\text{internals}}} \mathbb{P}_{\text{RULE}}\left(\eta\right),
\end{aligned}$$

where $H_{\text{terminals}}$ denotes the set of terminal nodes and $H_{\text{internals}}$ denotes the internal nodes. A terminal node that is not growable cannot split, so it splits with probability zero and contributes the factor 1 (Chipman, George, and McCulloch 2010). This $\mathbb{P}\left(\mathcal{T}_{}\right)$ is the distribution of the trees grown by splitting each node with probability $\mathbb{P}_{\text{SPLIT}}\left(\eta\right)$ if it can be split.

Recall that the probability of splitting on a given node $\eta$ is $\mathbb{P}_{\text{SPLIT}}\left(\eta\right) = \alpha / \left(1 + d_\eta\right)^{\beta}$. The probability is controlled by two hyperparameters, $\alpha$ and $\beta$, and $d_\eta$ is the depth (number of parent generations) of node $\eta$. When assigning a rule, recall that BART picks from all available attributes and then from all available unique split points. Using the notation from the transition ratio section, $\mathbb{P}_{\text{RULE}}\left(\eta\right) = 1 / p_{\text{adj}}(\eta)\times 1 / n_{j\cdot\text{adj}}(\eta)$.

Once again, the original tree features a node $\eta$ that was selected to be grown. The proposal tree differs with two child nodes denoted $\eta_L$ and $\eta_R$. We can now form the ratio:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} &=& \frac{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_L\right)\right)^{g(\eta_L)} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_R\right)\right)^{g(\eta_R)} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \mathbb{P}_{\text{RULE}}\left(\eta\right)}{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)\right)}\\
&=& \frac{\left(1 - \dfrac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \dfrac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}} \dfrac{1}{p_{\text{adj}}(\eta)}\dfrac{1}{n_{j\cdot\text{adj}}(\eta)}}{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}},
\end{aligned}$$

using that the grown node $\eta$ is growable and that the depth of the grown nodes is the depth of the parent node incremented by one ($d_{\eta_L} = d_{\eta_R} = d_{\eta} + 1$). When both child nodes are growable, some algebra gives the closed form

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} &=& \alpha \frac{\left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^2}{\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\text{adj}}(\eta)n_{j\cdot\text{adj}}(\eta)}.
\end{aligned}$$

Versions before 1.4.5 used $b$, the number of all terminal nodes, in the transition ratio (and $b - 1$ in the prune step below), omitted $\mathbb{P}\left(\text{PRUNE}\right) / \mathbb{P}\left(\text{GROW}\right)$ (which matters at a single root node and when the two probabilities differ), and gave every terminal node the factor $1 - \mathbb{P}_{\text{SPLIT}}\left(\eta\right)$, also one that cannot be split, using the closed form above for every grow step. That sampler targeted a slightly different distribution over trees; the difference matters most when trees have terminal nodes that cannot be split, e.g., with one observation.

### Prune Proposal

A prune proposal is the "opposite" of a grow proposal. Prune selects a singly internal node (a node whose children are both terminal) and removes both of its children. Thus, each ratio will be approximately the inverse of the ratios found in the previous section concerning the grow proposal. Note also that prune steps are not considered in trees that consist of a single root node.

#### Transition Ratio

We begin with transitioning from the original tree to the proposal tree:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) = \mathbb{P}\left(\text{PRUNE}\right) \mathbb{P}\left(\text{selecting $\eta$ to prune from}\right) =  \mathbb{P}\left(\text{PRUNE}\right)\frac{1}{w_2},
\end{aligned}$$

where $w_2$ denotes the number of singly internal parent nodes which have two terminal children (thus no grandchildren). To transition in the opposite direction, we are obligated to grow from node $\eta$. This is similar to Equation (10) with the growable terminal nodes of the pruned tree: those of the original tree less the child nodes of $\eta$ that are growable, plus $\eta$ itself, which is growable since it has a valid split rule, i.e., $|\mathcal{G}(\mathcal{T}_{*})| = |\mathcal{G}(\mathcal{T}_{})| - g(\eta_L) - g(\eta_R) + 1$:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right) &=&  \mathbb{P}\left(\text{GROW}\right) \frac{1}{|\mathcal{G}(\mathcal{T}_{*})|} \frac{1}{p_{\text{adj}}(\eta^*)} \frac{1}{n_{j^*\cdot\text{adj}}(\eta^*)},
\end{aligned}$$

where $\mathbb{P}\left(\text{GROW}\right) = 1$ if the pruned tree $\mathcal{T}_{*}$ is a single root node. Thus, the transition ratio is:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{\mathbb{P}\left(\text{GROW}\right)}{\mathbb{P}\left(\text{PRUNE}\right)} \frac{w_2 }{|\mathcal{G}(\mathcal{T}_{*})| p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*)}.
\end{aligned}$$

#### Likelihood Ratio

This is simply the inverse of the likelihood ratio for the grow proposal:

$$\begin{aligned}
\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=&  \sqrt{\frac{\left(\sigma^2+ n_{\ell_L} \sigma^2_\mu\right)\left(\sigma^2+ n_{\ell_R} \sigma^2_\mu\right)}{\sigma^2\left(\sigma^2+ n_\ell \sigma^2_\mu\right)}} \times \\
&& \text{exp}\left(\frac{\sigma^2_\mu}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{\ell_{~}}} R_{\ell, i}\right)^2}{\sigma^2+ n_\ell \sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_L}} R_{\ell_L, i}\right)^2}{\sigma^2+ n_{\ell_L}\sigma^2_\mu} - \frac{\left(\sum_{i=1}^{n_{\ell_R}} R_{\ell_R, i}\right)^2}{\sigma^2+ n_{\ell_R}\sigma^2_\mu}\right)\right). \\
\end{aligned}$$

#### Tree Structure Ratio

This is also simply the inverse of the tree structure ratio for the grow proposal, with $\eta_L$ and $\eta_R$ the child nodes that are pruned:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)}  &=& \frac{1 -\frac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}}{\left(1 - \dfrac{\alpha}{\left(2 + d_{\eta}\right)^{\beta}}\right)^{g(\eta_L) + g(\eta_R)} \dfrac{\alpha}{\left(1 + d_{\eta}\right)^{\beta}}} p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*),
\end{aligned}$$

which is $\left(\left(1+d_\eta\right)^{\beta} - \alpha\right) p_{\text{adj}}(\eta^*)n_{j^*\cdot\text{adj}}(\eta^*)/ \alpha\left(1 - \alpha / \left(2 + d_\eta\right)^{\beta}\right)^2$ when both child nodes are growable.

### Change Proposal

A change proposal involves picking an internal node and changing its rule by picking both a new available predictor to split on and a new valid split value among values of the selected predictor. Although this could be implemented for use in any internal node in the tree, for simplicity we limit our implementation to singly internal nodes: those that have two terminal child nodes. (In **bartMachine** $\geq 2.0$, `changeanynode = TRUE` lifts this limit; see the end of this section.)

#### Transition Ratio

The transition to a proposal tree is below:

$$\begin{aligned}
\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right) &=& \mathbb{P}\left(\text{CHANGE}\right) \mathbb{P}\left(\text{selecting node $\eta$ to change}\right) \times \\
&& \mathbb{P}\left(\text{selecting the new attribute to split on}\right) \times \\
&& \mathbb{P}\left(\text{selecting the new value to split on}\right).
\end{aligned}$$

When calculating the ratio, the first three terms are shared in both numerator and denominator. The probability of selecting the new value to split on will differ as different split features have different numbers of unique values available. Thus we are left with

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*} \rightarrow \mathcal{T}_{}\right)}{\mathbb{P}\left(\mathcal{T}_{} \rightarrow \mathcal{T}_{*}\right)} = \frac{n_{j^*\cdot\text{adj}}(\eta^*)}{n_{j\cdot\text{adj}}(\eta)},
\end{aligned}$$

where $n_{j^*\cdot\text{adj}}(\eta^*)$ is the number of split values available under the proposal tree's splitting rule and $n_{j\cdot\text{adj}}(\eta)$ is the number of split values available under the original tree's splitting rule.

#### Likelihood Ratio

The proposal tree differs from the original tree only in the two child nodes of the selected change node. These two terminal nodes have the unexplained responses apportioned differently. Denote $R_{1\cdot}$ as the residuals of the first child node and $R_{2\cdot}$ as the unexplained responses in the second child node. Thus we begin with:

$$\begin{aligned}
\frac{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{*}, \sigma^2\right)}{\mathbb{P}\left(\boldsymbol{R}~|~\mathcal{T}_{}, \sigma^2\right)} &=& \frac{\mathbb{P}\left(R_{1^*,1}, \ldots, R_{1^*, n_{1^*}}~|~\sigma^2\right)\mathbb{P}\left(R_{2^*,1}, \ldots, R_{2^*, n_{2^*}}~|~\sigma^2\right)}{\mathbb{P}\left(R_{1,1}, \ldots, R_{1, n_{1}}~|~\sigma^2\right)\mathbb{P}\left(R_{2,1}, \ldots, R_{2, n_{2}}~|~\sigma^2\right)},
\end{aligned}$$

where the responses denoted with an asterisk are the responses in the proposal tree's child nodes.

Substituting Equation (11) four times and using some algebra, the following expression is obtained for the ratio:

$$\begin{aligned}
&& \sqrt{\frac{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2\right)}{\left(\frac{\sigma^2}{\sigma^2_\mu} + n_1^*\right) \left(\frac{\sigma^2}{\sigma^2_\mu} + n_2^*\right)}} \times \\
&&  \text{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2}{n_{1^*}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{2^*}} R_{2^*, i}\right)^2}{n_{2^*}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{1}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} - \frac{\left(\sum_{i=1}^{n_{2}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right),
\end{aligned}$$

which simplifies to

$$\begin{aligned}
\text{exp}\left(\frac{1}{2\sigma^2} \left(\frac{\left(\sum_{i=1}^{n_{1^*}} R_{1^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{1, i}\right)^2}{n_{1}+ \frac{\sigma^2}{\sigma^2_\mu}} + \frac{\left(\sum_{i=1}^{n_{1^*}} R_{2^*, i}\right)^2 - \left(\sum_{i=1}^{n_{1^*}} R_{2, i}\right)^2}{n_{2}+ \frac{\sigma^2}{\sigma^2_\mu}}\right)\right),
\end{aligned}$$

if the number of responses in the children do not change in the proposal ($n_1 = n_1^*$ and $n_2 = n_2^*$).

#### Tree Structure Ratio

The proposal tree has the same structure as the original tree. Thus we only need to take into account the changed node's children:

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} = \frac{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_{1^*}\right)\right)^{g(\eta_{1^*})} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_{2^*}\right)\right)^{g(\eta_{2^*})} \mathbb{P}_{\text{SPLIT}}\left(\eta_*\right) \mathbb{P}_{\text{RULE}}\left(\eta_*\right)}{\left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_1\right)\right)^{g(\eta_1)} \left(1 - \mathbb{P}_{\text{SPLIT}}\left(\eta_2\right)\right)^{g(\eta_2)} \mathbb{P}_{\text{SPLIT}}\left(\eta\right) \mathbb{P}_{\text{RULE}}\left(\eta\right)}.
\end{aligned}$$

The probability of splits remains the same because the child nodes are at the same depths ($d_\eta + 1$). The probability of selecting the new value to split on will differ as different split features have different numbers of unique values available, and the new rule can change whether a child node is growable. We are left with

$$\begin{aligned}
\frac{\mathbb{P}\left(\mathcal{T}_{*}\right)}{\mathbb{P}\left(\mathcal{T}_{}\right)} = \frac{n_{j\cdot\text{adj}}(\eta)}{n_{j^*\cdot\text{adj}}(\eta^*)} \left(1 - \frac{\alpha}{\left(2 + d_\eta\right)^{\beta}}\right)^{g(\eta_{1^*}) + g(\eta_{2^*}) - g(\eta_1) - g(\eta_2)}.
\end{aligned}$$

The first factor is the inverse of the transition ratio. Hence, for the change step, the Metropolis-Hastings ratio $r$ is the likelihood ratio times the second factor, which is 1 unless the change makes a child node growable or not growable (versions before 1.4.5 used the likelihood ratio alone).

#### Changing Any Internal Node

With `changeanynode = TRUE` the node is picked among all internal nodes. Its new rule sends other observations to the two sides, so the split values that are available to the nodes below it change as well, and their rules must be carried over to their new observations. For the observations that a node had, every split value from its own up to just below the next larger value gives the same rule. We draw a value $u$ uniformly among the $g$ training values of the predictor in that stretch, and give the node the largest value of its new observations that is at most $u$. The reverse proposal with the same $u$ restores the old rule, because $u$ also lies in the corresponding stretch of the new one, which has $g^*$ training values. Each node carried over thus contributes the factor $g / g^*$ to the transition ratio. If one of them cannot be given a rule, the proposal is rejected. The likelihood and tree structure ratios are products over the whole subtree. On eight data sets this proposal made no difference with ten to 100 predictors; with 1,000 predictors and more change proposals (`mhprobsteps = c(0.15, 0.15, 0.7)`) it lowered the RMSE by about 4%. It takes up to a third more time.

### References

Albert, J H, and S Chib. 1993. "Bayesian Analysis of Binary and Polychotomous Response Data." *Journal of the American Statistical Association* 88 (422): 669--79. <https://doi.org/10.1080/01621459.1993.10476321>.

Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." *The Annals of Applied Statistics* 4 (1): 266--98. <https://doi.org/10.1214/09-aoas285>.

Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. *Bayesian Data Analysis*. 2nd ed. Chapman & Hall / CRC.

Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." *IEEE Transaction on Pattern Analysis and Machine Intelligence* 6: 721--41. <https://doi.org/10.1109/tpami.1984.4767596>.

Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." *Statistical Science* 15 (3): 196--213. <https://doi.org/10.1214/ss/1009212815>.

Hastings, W K. 1970. "Monte Carlo Sampling Methods Using Markov Chains and Their Applications." *Biometrika* 57 (1): 97--109. <https://doi.org/10.2307/2334940>.

Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." *Stat* 5 (1): 119--31. <https://doi.org/10.1002/sta4.110>.

Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.

[^1]: In the original formulation, Chipman, George, and McCulloch (2010) include an additional alteration called SWAP. Due to the complexity of the bookkeeping associated with this alteration, we do not implement it.

<!-- end theory part 2 -->
