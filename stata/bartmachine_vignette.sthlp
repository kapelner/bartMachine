{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{* Made by stata/tests/vignette_run.py from stata/tests/vignette.src.md (through vignette_help.smcl) and the outputs of bartmachine_vignette.do: do not edit.}{...}
{vieweralsosee "bartmachine" "help bartmachine"}{...}
{viewerjumpto "Fitting and checking a regression model" "bartmachine_vignette##regression"}{...}
{viewerjumpto "Features for classification" "bartmachine_vignette##classification"}{...}
{pstd}
{err:BETA: this package and this vignette run in StataNow 19.5 MP on Linux and Windows, where the vignette's numbers equal R's;} {err:not yet tried in Stata 14 to 18 or on macOS.} The outputs below are those of the commands of {cmd:bartmachine_vignette.do} through the
plugin that the ado files call, run with a stand-in for Stata by {cmd:stata/tests/vignette_run.py}. The outputs of Stata's own commands (import, generate,
summarize, list, count, matrix list) were computed by that script in Python and are shown in a plain form, not in Stata's layout. Please report what
fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 29 31 2}{...}
{p2col:{cmd:bartmachine_vignette} {hline 2}}The vignette of bartMachine in Stata: BART for data analysis, with the examples of R's article{p_end}
{p2colreset}{...}

{pstd}
This is the counterpart in Stata of the vignette of the R package bartMachine, {it:bartMachine: Machine Learning with Bayesian Additive Regression Trees}
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), {browse "https://doi.org/10.18637/jss.v070.i04":doi:10.18637/jss.v070.i04}, brought up to
date with version 2.4.0). Please cite that article. It has the same sections, data, settings and seeds, with the commands and outputs of the Stata
package {cmd:bartmachine}.{p_end}

{pstd}
Every block of commands below is in the do-file {cmd:bartmachine_vignette.do} ({cmd:net get bartmachine} copies it), in the order of this page. The output
under a block is what it printed when {cmd:stata/tests/vignette_run.py} ran it, and that script compares every number in it with the same number printed
by R's vignette ({cmd:bindings/vignette/r_outputs.txt} in the repository), to the digits that R prints: the engine is the same, so the numbers are the
same.{p_end}



{pstd}
Where the package has no counterpart of an R function, this page says so; where a few Stata commands make one, they are shown. Only what needs R
itself is left out: how R's package is installed, and the R packages bartMan and bartXViz.{p_end}

{title:Introduction}

{pstd}
Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. BART has done well in many simulations and applications, such as
predicting avalanches on mountain roads (Blattenberger and Fowles 2014), how transcription factors interact with DNA (Zhou and Liu 2008) and the
revenues of movies (Eliashberg, Hui and Zhang 2010). bartMachine was written for R; its engine is in C++, and this package calls the same engine from
Stata, as a plugin. Models are built, and everything computed from them, by the same code as in R: a model with a seed and a number of chains is the
same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals, plots for checking convergence,
variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed priors on the predictors, and
missing values handled inside the trees (Kapelner and Bleich 2015).{p_end}

{pstd}
bartMachine is a fast, easy-to-use machine learning package, rich in plots. It uses as many cores as desired: models are built in parallel, and so are
predictions, cross-validation, variable selection and many other features.{p_end}

{pstd}
The engine does not depend on any language, and since version 2.3.0 it has a package in fourteen of them, with a C interface for any other. Every
package gives the same models for the same data, settings and seed, and all of them read and write the same model file, so a model fitted in one
language can be used in any other (see {it:Other languages}). The table lists the registry where each package is or will be published. Until then, each
is installed from its folder of the repository {browse "https://github.com/kapelner/bartMachine"}, named after its language. Each package has this vignette on
the website, {browse "https://kapelner.github.io/bartMachine/"}.{p_end}

    Language        Package                                Registry
    --------------------------------------------------------------------------------------------
    R               bartMachine                            CRAN
    Python          bartmachine                            PyPI
    JavaScript      bartmachine                            npm
    MATLAB, Octave  bartmachine                            MATLAB File Exchange, Octave Packages
    Julia           BartMachine                            the General registry
    Java            io.github.kapelner:bartmachine         Maven Central
    Ruby            bartmachine                            RubyGems.org
    C#              BartMachine                            NuGet
    Rust            bartmachine                            crates.io
    Go              github.com/kapelner/bartMachine/go/v2  the Go module proxy
    PHP             kapelner/bartmachine                   Packagist
    Stata           bartmachine                            GitHub (net install), SSC later
    Erlang, Elixir  bartmachine                            Hex
    Swift           BartMachine                            the Swift Package Index

{pstd}
{help bartmachine} describes the commands of the Stata package; it needs Stata 14.1 or later. Run the do-file from the folder {cmd:stata} of
a checkout of the repository, which has the data of R's vignette in {cmd:../bindings/vignette/data}.{p_end}



{pstd}
The original article (Kapelner and Bleich 2016) has been cited by about 400 works. Those that used the R package applied it, for instance, to choosing
between psychotherapies for depression (Cohen et al. 2020), dosing warfarin (Steiner et al. 2021), predicting childhood asthma (Ahmadiankalati et al.
2024), gait analysis in children with cerebral palsy (Schwartz et al. 2024), forecasting peak electricity load (Chen et al. 2016), the reliability of
power grids (Dehghani, Zamanian and Shafieezadeh 2021), energy savings in buildings (Touzani et al. 2019), the recovery of forests after fire (Sun et
al. 2021), measuring soil carbon (Goodwin et al. 2022), non-response in surveys (Küfner, Sakshaug and Zins 2022), the success of crowdfunding
campaigns (Blanchard et al. 2023), the effects of contact between ethnic groups (Asimovic, Ditlmann and Samii 2024) and the arrival time of solar
storms (Chen et al. 2025).{p_end}

{pstd}
{it:Changes since the original publication} summarizes what is new since then. {it:Overview of BART} introduces the model, and {it:How bartMachine works} its
speed, its handling of missing data and its method of variable selection. {it:Fitting and checking a regression model} fits a model step by step and
checks its assumptions and convergence, and {it:Understanding a model} explores what the model has learned. {it:Missing data and variable selection} fits
data with missing values and selects variables, {it:Priors and interactions} shapes the prior and finds interactions, {it:Extensions of the model} extends
the model, and {it:Saving and reproducing} saves and reproduces models. {it:Features for classification} turns to classification, and {it:Models built on the fits} to causal effects, survival, competing risks, recurrent events and responses with many zeros. {it:Calibration and other packages} introduces other
BART packages and summarizes a study that compares them, and {it:Interoperability} shows how models move between the languages and how AI assistants can
use the package. We conclude, with our plans, in the {it:Discussion}.{p_end}

{pstd}
{bf:Changes since the original publication.} The original article describes version 1.2.1 of the R package, whose engine was written in Java. This is what has changed since. The package for Stata
came with version 2.3.0 and has all of it; the file {cmd:NEWS.md} of the R package has the full record.{p_end}

{p 4 6 2}- {bf:A new engine.} Since version 2.0 the engine is written in C++, and needs no other software. Since version 2.1.0 all computation is done in the
engine, which is why it could be given to other languages. The model is the same: before its random number generator was replaced, the new engine
reproduced the trees of the old one exactly, on 32 models that cover all settings. The license is MIT.{p_end}
{p 4 6 2}- {bf:Speed.} The engine has been rewritten for speed and memory (see {it:Speed improvements and parallelization}); in version 2.2.0 a fit takes half to
four fifths of the time of version 2.1.0. Every function that builds many models (cross-validation, the permutation tests, variable selection, and
the averages over replicates) builds them in parallel.{p_end}
{p 4 6 2}- {bf:Corrected tests.} Version 2.1.0 corrected the omnibus test of all covariates for regression and the linearity test, which had rejected always in
versions 1.4.2 to 2.0.0, the tests of several covariates, which are now permuted as a unit, the covariate tests for classification, the counts and
standard errors of the interactions, and, for data with factors, which predictors the interaction constraints apply to.{p_end}
{p 4 6 2}- {bf:Several chains and convergence diagnostics.} The number of chains does not have to equal the number of cores, and chains can start from trees
drawn from the prior. The diagnostics report the split R̂, the bulk and tail effective sample sizes (Vehtari et al. 2021) and Geweke's (1992)
z-scores, and the summary of a model shows its R̂ (see {it:Multiple chains}).{p_end}
{p 4 6 2}- {bf:Building in the background.} A build can return at once while the chains run; the model can be followed, stopped early and then used (see
{it:Building in the background}). New in version 2.4.0.{p_end}
{p 4 6 2}- {bf:Reproducibility.} A seed makes a model reproducible on any number of cores and every platform, and also everything that is computed with it, such
as the folds of cross-validation and the permutations of the tests (see {it:Reproducibility}).{p_end}
{p 4 6 2}- {bf:Interaction constraints} restrict which predictors may interact, along the whole path from the root of a tree to a leaf (see {it:Interaction constraints}).{p_end}
{p 4 6 2}- {bf:New priors and starts.} Since version 2.2.0 the sparse prior learns which predictors to split on (see {it:Informed prior information on covariates}), and k can be drawn along with the trees (see {it:Model building}); since version 2.3.0 both are defaults, the latter for classification
with two classes only. Off by default: chains that start from good trees, and splits that separate sets of levels of a factor. Turn both off for the
models of version 2.2.0.{p_end}
{p 4 6 2}- {bf:Cross-validation.} The hyperparameters can be searched over ranges instead of trying every point of a grid, and covariate tests can stop early.
For classification, they are chosen by the out-of-fold Brier score by default, with a new default grid for k. The tree prior's α can be
cross-validated too. Since version 2.4.0 a drawn k can be compared with fixed ones, models with the sparse prior with models without it, and a
constant with a varying noise variance, and a regression can be judged by the log predictive density.{p_end}
{p 4 6 2}- {bf:Sampler options.} Chains can be thinned (see {it:Multiple chains}), and split values can be drawn from an evenly spaced grid (see {it:Split values from a grid}). The change proposal can alter any split of a tree (see {it:Sampling to Modify Tree Structure}).{p_end}
{p 4 6 2}- {bf:Saving models.} Since version 2.3.0 a model is saved to a file, a fraction of the former size, that every language reads (see {it:Model persistence across sessions and languages}).{p_end}
{p 4 6 2}- {bf:Tree proposals.} Version 1.4.5 corrected the Metropolis-Hastings ratios of the grow and prune steps and the tree prior: the grow step's leaf
count is now the number of terminal nodes it can split, the probability of proposing a grow at a single root node is 1, and a terminal node that
cannot be split has prior split probability zero. On a small problem whose posterior over trees can be enumerated, the total variation distance
between the sampler's draws and the posterior fell from 0.18 to 0.004, and in an exact simulation-based calibration the share of extreme ranks of
f(x) moved from 0.193 to 0.199 (0.200 expected), removing a small excess spread of the posterior draws.{p_end}
{p 4 6 2}- {bf:New models (2.3.0; in this package with 2.4.0 at the latest).} More than two classes; models built on the fits for causal effects, survival,
competing risks, recurrent events and responses with many zeros; a linear part and random intercepts, censored and ordinal responses,
heteroskedastic BART, Bayesian causal forests, quantiles, errors of any shape and counts.{p_end}
{p 4 6 2}- {bf:Other languages (2.3.0).} Packages for thirteen languages besides R on the same engine, which read and write the same model file (see {it:Other languages}).{p_end}
{p 4 6 2}- {bf:Checks of the predictions (2.4.0).} Calibration, simulated against observed responses, regions of systematic error and extrapolation (see
{it:Checking the predictions}), the assumptions behind a causal effect (see {it:Causal effects}) and survival predictions (see {it:Survival times}).{p_end}
{p 4 6 2}- {bf:Priors (2.4.0).} The standard deviation of random intercepts has a half-Cauchy prior, which changes the results of all models with them (see {it:A linear part and random intercepts}). {cmd:variance_prior_sd()} sets how much the noise of a heteroskedastic model may vary a priori. The model of a
causal effect can keep the treatment out of the sparse prior ({cmd:sparse_covariates_only}, see {it:Causal effects}).{p_end}
{p 4 6 2}- {bf:Sampling error (2.4.0).} The summary of a model shows how far the mean prediction is still off because the draws are finite, if there are two
chains or more (see {it:Model building}).{p_end}
{p 4 6 2}- {bf:Exact prediction intervals.} Since version 2.2.0 they are the quantiles of the posterior predictive distribution instead of those of a simulation
from it (see {it:Credible intervals and prediction intervals}).{p_end}

{title:Overview of BART}

{pstd}
BART models a response as a sum of many small regression trees plus normal noise, y = T₁(x) + … + Tₘ(x) + ε. Priors keep every tree small (a node at
depth d splits with probability α(1 + d)^(-β)), shrink the leaf values toward the center of the response (k sets how much), and put an inverse gamma
prior on the variance σ² of the noise (ν and q). A Gibbs sampler draws each tree in turn, given the others, by Metropolis-Hastings steps that grow,
prune or change it, and then σ². The draws after a burn-in are the posterior: their average is the prediction, and their spread gives credible
intervals. For two classes the trees model the probit of the probability of one of them.{p_end}

{pstd}
SMCL shows no typeset formulas. The overview of BART of R's vignette, with its formulas, is in the Markdown file
{browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}, beside this file in the
repository (copied there from R's vignette by a script), together with the appendix on the Metropolis-Hastings steps.{p_end}


{title:How bartMachine works}

{pstd}
The package divides its work among threads at the level of the chains, the predictions and the models of the functions that build many. A model holds
the entire posterior distribution of the tree ensembles, so predictions and everything else about the trees need no new run of the Gibbs sampler, and
it can be saved (see {it:Model persistence across sessions and languages}). {it:Calibration and other packages} reports its predictive accuracy on many data
sets.{p_end}

{pstd}
{bf:Speed improvements and parallelization.} The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options of every command that computes decide this:{p_end}

{p 4 6 2}- {cmd:num_chains()}, the number of chains. Each runs its own burn-in of {cmd:num_burn_in()} iterations and then draws {cmd:num_samples()}/{cmd:num_chains()} (rounded
up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless
{cmd:num_chains} is set.{p_end}
{p 4 6 2}- {cmd:threads()}, the number of threads of the engine (by default the environment variable {cmd:BARTMACHINE_THREADS}, or else all processors). It does not
change any result: with {cmd:seed()} and {cmd:num_chains()}, a model is the same for every number of threads and on every machine.{p_end}

{pstd}
A machine that runs several programs with bartMachine at once should give each of them a thread or two. With the default 250 burn-in iterations, 1,000
posterior samples and four chains, each chain draws 500 samples: 250 for its burn-in and 250 that are kept. This has the drawback that the burn-in is
repeated in every chain (which suffers from Amdahl's law), but the chains are independent, so their pooled samples are less correlated, which may
predict better. Prediction and the other features scale with the number of cores without such diminishing returns.{p_end}

{pstd}
The threads are provided by OpenMP (Dagum and Menon 1998), the standard interface for shared-memory parallelism in C++. Work is split into independent
units: a Gibbs chain when models are built, and a block of records for predictions and intervals. Each thread takes the next unit as soon as it has
finished one, so the cores stay busy even if some units take longer than others. A function that builds many models puts the chains of all of them in
one such queue. All threads read the same copy of the training data, and each chain has its own random number generator, so the results do not depend
on which thread does what. The threads work in slices of about 0.1 seconds, between which the engine checks whether the user has asked to stop. If the
engine was compiled without OpenMP, everything runs on one core with the same results.{p_end}

{pstd}
A number of computational shortcuts make the sampler fast:{p_end}

{p 4 6 2}- The unfitted responses of each tree (Equation (4) of {it:Overview of BART}) need not be computed from all trees: a running vector is updated as the
Gibbs sampler goes from tree to tree, and the residuals for the draw of σ² come from it too.{p_end}
{p 4 6 2}- The likelihood ratios are functions of the squared sums of the responses only, and do not need the sum of the squares (see {it:Sampling to Modify Tree Structure}).{p_end}
{p 4 6 2}- A tree proposal is made on the tree itself and undone if rejected, instead of on a copy. Candidate split values are found from ranks computed once
per model. The running vectors are updated for one tree and prepared for the next in a single pass over the data, for which each tree stores the
leaf of every observation in two bytes.{p_end}
{p 4 6 2}- The inner loops use the vector instructions of the processor, chosen when the program runs, in a way that gives the same results on every processor.
The engine has its own exponential and logarithm, so that a model with a given seed has the same numbers on every platform.{p_end}
{p 4 6 2}- The roots of all trees share one list of the records. Folds of cross-validation and permuted predictors derive their ranks from those of the data
instead of sorting again, and a permutation copies only the columns it permutes. Whether a proposed leaf could be split further is settled by a few
of its records instead of their list, which makes fits for data with ties (integers, rounded values and the dummies of factors) about twice as fast.{p_end}
{p 4 6 2}- Prediction passes blocks of 64 records down a tree at a time. Most trees keep their splits from one posterior sample to the next; their records are
not routed again, and for the posterior mean of a regression model such a run of trees is replaced by one tree with averaged leaf values, so that
the predictions take a third of the time or less.{p_end}

{pstd}
With these, a fit of version 2.2.0 takes 0.58 to 0.79 of the time of version 2.1.0 on one core, and 0.12 to 0.47 for data with ties. R keeps the data
of a prediction in memory for the next call, which its option {cmd:keep_in_memory} controls; here nothing of the data is kept between predictions, so
there is no such option.{p_end}

{pstd}
The in-sample statistics of a model are its predictions of the training data ŷ, the residuals e = y - ŷ, the L₁ error ∑ |eᵢ|, the L₂ error ∑ eᵢ²,
the pseudo-R², which is 1 - L₂ / ∑ (yᵢ - ȳ)², and the root mean squared error √(L₂ / n).{p_end}

{pstd}
{browse "https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_full4.png":One figure} shows, and
{browse "https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_zoomed4.png":another} for small samples, the time to build a model by
the number of records n, for a linear regression with 20 normal covariates and m = 50 trees. The timings are those of the original article, for
version 1.2.1 in Java on a computer with four cores, and are kept for the record; current versions are considerably faster. The engine no longer needs
the options of that version that they compare ({cmd:mem_cache_for_speed} and {cmd:run_in_sample}).{p_end}

{pstd}
The time is approximately linear in n, and largely unaffected by the number of predictors (Chipman, George and McCulloch 2010). In version 1.2.1 four
cores instead of one saved about 30% of it, and leaving out the in-sample statistics about half.{p_end}

{pstd}
{bf:Missing data in bartMachine.} The engine incorporates missing data natively into both model building and prediction (Kapelner and Bleich 2015). Of the ways to do so in tree-based
methods (reviewed by Ding and Simonoff 2010) it uses "Missing Incorporated in Attributes" (MIA; Twala, Jones and Hand 2008), which extends the
splitting rules to (a) also send the missing values to the left or to the right and (b) use missingness itself as a variable to split on. For a
predictor j and a split value x^*ᵢⱼ the rules are:{p_end}

{p 4 6 2}- If xᵢⱼ is missing, send it to the left; if it is present and xᵢⱼ ≤ x^*ᵢⱼ, send it to the left, otherwise to the right.{p_end}
{p 4 6 2}- If xᵢⱼ is missing, send it to the right; if it is present and xᵢⱼ ≤ x^*ᵢⱼ, send it to the left, otherwise to the right.{p_end}
{p 4 6 2}- If xᵢⱼ is missing, send it to the left; if it is present, send it to the right.{p_end}

{pstd}
These rules are drawn uniformly during the grow and change steps. To split on missingness itself, dummy vectors of length n are made for the p
attributes, M₁, …, Mₚ, which are 1 where the entry is missing and 0 where it is present. The training matrix is augmented with them, which can
increase the number of predictors by up to a factor of 2; but BART's run time increases only negligibly in the number of covariates (Chipman, George
and McCulloch 2010, Section 6), which has been our experience with the augmented matrix too. {it:Incorporating missing data} below builds such a model.{p_end}

{pstd}
{bf:Variable selection by permutation.} The variable selection of Bleich et al. (2014) suits problems where few of many covariates influence the response. It uses the {it:variable inclusion proportions}: the proportion of times each predictor is chosen for a splitting rule among all splitting rules of the model (see {it:Variable importance}). First the model's proportions are computed. Then the response is permuted, which breaks its relationship with the covariates, and the
model is built again; its proportions are "null" ones. Repeated many times, this gives a null distribution. Three rules, in the order of their
stringency, select from it:{p_end}

{p 4 6 2}- {bf:Local}: select a predictor if its proportion exceeds the 1 - α quantile of its own null distribution, the observed proportion counted as one of
its values.{p_end}
{p 4 6 2}- {bf:Global SE}: select it if its proportion exceeds a threshold from the mean and the standard deviation of its own null distribution with a
multiplier shared by all predictors. (Since version 2.2.0 the multiplier comes from null proportions that are standardized as the observed ones are,
by all other values, so that this rule too selects any useless predictor with probability at most α.){p_end}
{p 4 6 2}- {bf:Global Max}: select it if its proportion exceeds the 1 - α quantile of the maximum of the null proportions over all predictors, the observed
proportion again counted as one of its values.{p_end}

{pstd}
With B permutations, the local and the global max rule select a proportion if at most α(B + 1) - 1 of the null values are at least as large, e.g., 4
of 100 for α = 0.05. At least 1/α - 1 permutations are therefore needed to select anything, 19 for α = 0.05. Bleich et al. (2014) and versions before
2.1.0 use the quantile of the null values alone, which can select a useless predictor slightly more often than α (Phipson and Smyth 2010).{p_end}

{pstd}
The global SE rule is a compromise, but behaves more similarly to the global max rule. The best rule depends on how sparse the problem is, which is
often unknown, so cross-validation can choose it. That performs favorably compared to variable selection by the "importance scores" of random forests,
which rely on the loss of out-of-bag accuracy when the values of a predictor are shuffled (Bleich et al. 2014). {it:Selecting variables} below shows all
of this.{p_end}

{marker regression}{...}
{title:Fitting and checking a regression model}

{pstd}
We illustrate the package with real and simulated data, first for regression.{p_end}

{pstd}
{bf:Computing parameters.} R's vignette sets four cores with {cmd:set_bart_machine_num_cores(4)}, so that its models have four chains. To get its numbers, every model here sets
{cmd:num_chains(4)} where R leaves it to the number of cores, and the seeds that R gives; the models that R's functions build with one chain (the models
of the folds of cross-validation for a regression, the models of permuted responses of variable selection) get {cmd:num_chains(1)}. The models whose
summary is printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads ({cmd:threads(4)}),
which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were
not.{p_end}

{pstd}
The Break key stops a fit. A machine that runs several programs with bartMachine at once should give each of them a thread or two.{p_end}


{pstd}
The data of R's vignette are in the repository as CSV files ({cmd:bindings/vignette/data}, written by {cmd:export_data.R} with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has.
{cmd:import delimited} reads them, and {cmd:set type double} keeps their numbers as doubles, as in R:{p_end}

{p 8 12 2}{cmd:. version 14}{p_end}
{p 8 12 2}{cmd:. clear all}{p_end}
{p 8 12 2}{cmd:. set type double}{p_end}
{p 8 12 2}{cmd:. local data "../bindings/vignette/data"}{p_end}
{p 8 12 2}{cmd:. local threads 4}{p_end}

{pstd}
The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's {cmd:na.omit()} does, and keep the names of the
predictors in a local macro:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. ds log_price, not}{p_end}
{p 8 12 2}{cmd:. local predictors `r(varlist)'}{p_end}

{pstd}
String variables are factors. After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.{p_end}

{pstd}
{bf:Model building.} The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important {it:a priori}. A default model:{p_end}

{p 8 12 2}{cmd:. bart_machine log_price `predictors', seed(1) threads(4) nolog}{p_end}
{p 8 12 2}{cmd:. local features_complete `e(features)'}{p_end}
{p 8 12 2}{cmd:. estimates store default}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model is for regression because {cmd:classification} is not given. After its own header (the settings, and the R̂ and effective sample sizes of the
draws of σ²), the command prints R's summary of a model (what R prints for {cmd:bart_machine}), line for line, from the engine; {cmd:bart_machine} without a
varlist shows it again:{p_end}

{p 8 12 2}{cmd:. estimates restore default}{p_end}
{p 8 12 2}{cmd:. bart_machine}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.259   ESS bulk =     12   ESS tail =     77
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00756 
    split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.99 
     L2 = 0.64 
     rmse = 0.06 
     Pseudo-Rsq = 0.9792
    p-val for shapiro-wilk test of normality of residuals: 0.03686 
    p-val for zero-mean noise: 0.98717 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
In R's summary, line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time
it took to build the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ²
is based, line 7 the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four
chains: values above 1.01 suggest that the chains have not converged to the same distribution (see {it:Multiple chains} below). Then come in-sample
statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
caution with what relies on the normality of the noise, such as prediction intervals.{p_end}

{pstd}
Out-of-sample statistics show how much a model overfits. {helpb k_fold_cv} without a grid gives the out-of-fold predictions of k-fold
cross-validation ({cmd:generate()}); R's {cmd:k_fold_cv} adds the errors, which {helpb bart_predict_for_test_data} computes as R
does. The folds are drawn from the seed, as in R. For regression, the models of the folds have one chain each, as in R:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog}{p_end}
{p 8 12 2}{cmd:. list oof1 in 1/7}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data log_price oof1}{p_end}
{p 8 12 2}{cmd:. display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)}{p_end}

    Cross-validation: 1 point of the grid, loss: rmse
        1  (the options of the model)               0.1284294
                   oof1
       1.      9.368162
       2.      9.821278
       3.      9.844347
       4.      9.904186
       5.      9.633653
       6.      9.653557
       7.      9.825278
    Errors of oof1 for log_price (160 observations), as R's:
      L1_err = 15.82445   L2_err = 2.639056   rmse = 0.1284294   PseudoRsq = 0.9147425
    L1_err = 15.82445   L2_err = 2.639056   rmse = 0.128429   PseudoRsq = 0.9147425


{pstd}
The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller).{p_end}

{pstd}
How does the number of trees m change the out-of-sample error? R's vignette answers with {cmd:rmse_by_num_trees} over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The package has the same command,
{helpb rmse_by_num_trees}; this page runs it with its defaults (up to 200 trees, 4 replicates):{p_end}

{p 8 12 2}{cmd:. rmse_by_num_trees, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph rmse_by_num_trees}{p_end}

    RMSE of each replicate (rows) by number of trees (columns)
                     trees5     trees10     trees20     trees30     trees40     trees50    trees100    trees150    trees200
    replicate1       0.2020      0.1520      0.1302      0.1324      0.1765      0.1004      0.1585      0.1375      0.1638
    replicate2       0.1225      0.1581      0.1381      0.1943      0.1593      0.1541      0.1593      0.1937      0.1346
    replicate3       0.1786      0.1331      0.1561      0.1301      0.1389      0.1252      0.1178      0.1316      0.1215
    replicate4       0.1140      0.1434      0.1237      0.1446      0.1533      0.1264      0.1575      0.1473      0.1440


{pstd}
In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.{p_end}

{pstd}
Other hyperparameters may help too. R's {cmd:bartMachineCV} builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {c -(}50, 200{c )-}, k ∈ {c -(}2, 3, 5{c )-} and (ν, q) ∈ {c -(}(3, 0.90), (3, 0.99), (10, 0.75){c )-}. {cmd:k_fold_cv} takes the points of the grid ({cmd:k_cvs()},
{cmd:nu_q_cvs()} for the pairs of ν and q, {cmd:num_trees_cvs()}) and returns the options of the winner in {cmd:r(best_options)}, with which the model is fitted
again. The grid has R's order, in which m changes fastest, as ties go to the first point; the models of the folds have one chain, the final model
four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as in R:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store cv}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  k(2) nu(3) q(0.9) num_trees(50)          0.1401989
        2  k(2) nu(3) q(0.9) num_trees(200)         0.1281986
        3  k(2) nu(3) q(0.99) num_trees(50)         0.140224
        4  k(2) nu(3) q(0.99) num_trees(200)        0.1281597  <- smallest
        5  k(2) nu(10) q(0.75) num_trees(50)        0.1401976
        6  k(2) nu(10) q(0.75) num_trees(200)       0.128652
        7  k(3) nu(3) q(0.9) num_trees(50)          0.1397271
        8  k(3) nu(3) q(0.9) num_trees(200)         0.1346042
        9  k(3) nu(3) q(0.99) num_trees(50)         0.1397008
       10  k(3) nu(3) q(0.99) num_trees(200)        0.1345075
       11  k(3) nu(10) q(0.75) num_trees(50)        0.1396933
       12  k(3) nu(10) q(0.75) num_trees(200)       0.134931
       13  k(5) nu(3) q(0.9) num_trees(50)          0.1461028
       14  k(5) nu(3) q(0.9) num_trees(200)         0.1506962
       15  k(5) nu(3) q(0.99) num_trees(50)         0.1460195
       16  k(5) nu(3) q(0.99) num_trees(200)        0.1506091
       17  k(5) nu(10) q(0.75) num_trees(50)        0.1459643
       18  k(5) nu(10) q(0.75) num_trees(200)       0.1504158
    the winner: k(2) nu(3) q(0.99) num_trees(200)
    
    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model cv is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.1 secs on 4 cores, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for f(x), largest of 50 training rows: 1.124 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data log_price oofcv1}{p_end}
{p 8 12 2}{cmd:. display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)}{p_end}

    Cross-validation: 1 point of the grid, loss: rmse
        1  (the options of the model)               0.1220338
    Errors of oofcv1 for log_price (160 observations), as R's:
      L1_err = 15.1047   L2_err = 2.382758   rmse = 0.1220338   PseudoRsq = 0.9230225
    L1_err = 15.10470   L2_err = 2.382758   rmse = 0.122034   PseudoRsq = 0.9230225


{pstd}
The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too ({cmd:alpha_cvs()}). Adding the
value 0.5, which favors smaller trees, doubles the grid to 36 points, run here as two grids of 18, one per value of α (the models of the folds are
shared only by points that differ in (ν, q), so the errors are the same); the lowest out-of-sample RMSE at each value of α shows that the default
wins:{p_end}

{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.5:  " %9.7f r(best_loss)}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. display "alpha 0.95: " %9.7f r(best_loss)}{p_end}

    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.5) k(2) nu(3) q(0.9) num_trees(50) 0.1395367
        2  alpha(0.5) k(2) nu(3) q(0.9) num_trees(200) 0.1362865
        3  alpha(0.5) k(2) nu(3) q(0.99) num_trees(50) 0.1393937
        4  alpha(0.5) k(2) nu(3) q(0.99) num_trees(200) 0.136275  <- smallest
        5  alpha(0.5) k(2) nu(10) q(0.75) num_trees(50) 0.1400195
        6  alpha(0.5) k(2) nu(10) q(0.75) num_trees(200) 0.1363267
        7  alpha(0.5) k(3) nu(3) q(0.9) num_trees(50) 0.1449466
        8  alpha(0.5) k(3) nu(3) q(0.9) num_trees(200) 0.1449214
        9  alpha(0.5) k(3) nu(3) q(0.99) num_trees(50) 0.1448934
       10  alpha(0.5) k(3) nu(3) q(0.99) num_trees(200) 0.1448163
       11  alpha(0.5) k(3) nu(10) q(0.75) num_trees(50) 0.1450094
       12  alpha(0.5) k(3) nu(10) q(0.75) num_trees(200) 0.1447265
       13  alpha(0.5) k(5) nu(3) q(0.9) num_trees(50) 0.1533662
       14  alpha(0.5) k(5) nu(3) q(0.9) num_trees(200) 0.161177
       15  alpha(0.5) k(5) nu(3) q(0.99) num_trees(50) 0.1533356
       16  alpha(0.5) k(5) nu(3) q(0.99) num_trees(200) 0.1611005
       17  alpha(0.5) k(5) nu(10) q(0.75) num_trees(50) 0.1531855
       18  alpha(0.5) k(5) nu(10) q(0.75) num_trees(200) 0.1605945
    alpha 0.5:  0.1362750
    Cross-validation: 18 points of the grid, loss: rmse
        1  alpha(0.95) k(2) nu(3) q(0.9) num_trees(50) 0.1401989
        2  alpha(0.95) k(2) nu(3) q(0.9) num_trees(200) 0.1281986
        3  alpha(0.95) k(2) nu(3) q(0.99) num_trees(50) 0.140224
        4  alpha(0.95) k(2) nu(3) q(0.99) num_trees(200) 0.1281597  <- smallest
        5  alpha(0.95) k(2) nu(10) q(0.75) num_trees(50) 0.1401976
        6  alpha(0.95) k(2) nu(10) q(0.75) num_trees(200) 0.128652
        7  alpha(0.95) k(3) nu(3) q(0.9) num_trees(50) 0.1397271
        8  alpha(0.95) k(3) nu(3) q(0.9) num_trees(200) 0.1346042
        9  alpha(0.95) k(3) nu(3) q(0.99) num_trees(50) 0.1397008
       10  alpha(0.95) k(3) nu(3) q(0.99) num_trees(200) 0.1345075
       11  alpha(0.95) k(3) nu(10) q(0.75) num_trees(50) 0.1396933
       12  alpha(0.95) k(3) nu(10) q(0.75) num_trees(200) 0.134931
       13  alpha(0.95) k(5) nu(3) q(0.9) num_trees(50) 0.1461028
       14  alpha(0.95) k(5) nu(3) q(0.9) num_trees(200) 0.1506962
       15  alpha(0.95) k(5) nu(3) q(0.99) num_trees(50) 0.1460195
       16  alpha(0.95) k(5) nu(3) q(0.99) num_trees(200) 0.1506091
       17  alpha(0.95) k(5) nu(10) q(0.75) num_trees(50) 0.1459643
       18  alpha(0.95) k(5) nu(10) q(0.75) num_trees(200) 0.1504158
    alpha 0.95: 0.1281597


{pstd}
R's {cmd:bartMachineCV} can also search the ranges of the values instead of trying every point ({cmd:search = "random"}, {cmd:"halving"} or {cmd:"bayesopt"}), and
{cmd:sample_k = TRUE} draws k along with the trees, so that one model averages over it. The package has the option {cmd:sample_k}, and
{helpb bart_machine_cv} has the searches.{p_end}

{pstd}
Predictions are made with {cmd:predict}. For the first seven automobiles:{p_end}

{p 8 12 2}{cmd:. predict yhat_cv in 1/7}{p_end}
{p 8 12 2}{cmd:. list yhat_cv in 1/7}{p_end}

                yhat_cv
       1.      9.487417
       2.      9.773217
       3.      9.801512
       4.      10.05043
       5.      9.673369
       6.      9.693852
       7.       9.90826


{pstd}
The line of the summary after the R̂ of f(x) is the sampling error of the mean prediction: how far, on average over the same 50 rows, the posterior
means are from those of infinitely many such chains, as a squared difference and a share of the variance of y. It is estimated from the variance
between the chains, and falls as chains or draws are added. It is not a sign of convergence, as it does not see what is left of the burn-in.{p_end}

{pstd}
We recommend 50 trees as a starting point rather than the 200 of Chipman, George and McCulloch (2010): the performance is often similar, and time and
memory are much less. Large values of m do no harm, as the prior shrinks each tree more when there are more of them, but they bring little. For two
classes k is drawn with the trees by default, and for every model the probabilities with which the predictors are chosen for splits are learned from
the data (see {it:Informed prior information on covariates}). A model that takes long can be built in the background (see {it:Building in the background}).{p_end}

{pstd}
{bf:Cross-validation with less work.} With {cmd:cv_chain_share} of 1/3, the models that only compare settings have chains of a third of the length, and
only the chosen model gets full chains. {cmd:share_models}, when turned off, builds a model for every setting, also for those that differ only in (ν, q).
They are also built where too few of the reweighted draws would count.{p_end}

{pstd}
{bf:Searches.} A grid grows quickly with the number of hyperparameters. {cmd:search} searches the ranges of the values given instead, with a fixed amount
of work: a random search draws settings at random (Bergstra and Bengio 2012), successive halving starts many settings with short chains and keeps the
best third twice (Jamieson and Talwalkar 2016), and Bayesian optimization tries next what a Gaussian process fitted to the errors so far expects to
improve most (Jones, Schonlau and Welch 1998). {cmd:search_budget} is the work in settings, by default the size of the grid. In our experiments the
searches did not choose better than the grid within its own ranges, where the noise of the cross-validated error is what limits the choice, but they
did when more was searched.{p_end}

{pstd}
{bf:Drawing k.} With {cmd:sample_k} the variance σ_μ² of the leaf values, which k otherwise fixes, has an inverse gamma prior and is drawn in every Gibbs
iteration (He and Hahn 2023). The prior is conjugate, so given the trees and the values μ₁, …, μ_L of all their L leaves{p_end}

{p 8 8 2}σ_μ² ~ InvGamma(3, β_μ), σ_μ² | μ₁, …, μ_L ~ InvGamma(3 + L/2, β_μ + 1/2 ∑ⱼ₌₁^L μⱼ²).{p_end}

{pstd}
Large leaf values thus raise σ_μ², which lowers k. Each draw corresponds to a k, which is 3 / (σ_μ √m) for classification and 0.5 / (σ_μ √m) for
regression, whose response is scaled to a range of 1. For regression β_μ is the variance of that response divided by 2m. For classification it is 18 /
(k² m) with the k given, so that the prior mean of σ_μ² is the variance that this k sets. For two classes a further step moves k and all leaf values
together, as k alone mixes slowly. On real classification data drawing k lowered the Brier score about as much as cross-validating k did, in a few
percent of the time. For regression it made little difference, so it is the default for two classes only.{p_end}

{pstd}
{bf:More to cross-validate (since version 2.4.0).} {cmd:sample_k_cvs} adds a drawn k to the fixed values, and {cmd:sparse_cvs} compares models with and without
the sparse prior. Neither is in the default grid: in a study on 31 simulated and real problems ({cmd:calibration/cv_grid_study} in the repository), adding
them, or k = 7, lowered the held-out error by at most 0.6% on average, within two standard errors of nothing, for 1.3 to 3.5 times the work. {cmd:predict}
and {cmd:k_fold_cv} can give the median or the mode of the posterior draws instead of their mean ({cmd:summarize_posterior_via()}; {it:Transforming the response}).{p_end}

{pstd}
{bf:The loss.} By default a regression is judged by the out-of-fold RMSE, which sees only the predicted mean. With the log density as {cmd:loss_function}
(since version 2.4.0) it is judged by the whole predictive distribution, by the mean log predictive density of the held-out responses. On 29 simulated
and real problems ({cmd:calibration/cv_log_density}) this chose models whose held-out density was 5% higher on average, with a standard error as large, so
the RMSE remains the default. Neither loss can see credible intervals for f(x) that are too narrow.{p_end}

{pstd}
When the responses of new data are known, {cmd:bart_predict_for_test_data} gives the predictions and their errors in one call.{p_end}

{pstd}
{bf:Assumption checking.} BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: {cmd:check_assumption error_normality},
{cmd:check_assumption homoskedasticity} and {cmd:check_assumption independence}. Their help is that of {helpb check_assumption}. For the
sampler see {it:Convergence of the sampler} below. This section takes the three in turn on the model of the automobile data. (Whether a linear model
would have been enough is a question about the linear model, not an assumption of BART: see {it:Is a linear model enough?}, below.){p_end}

{pstd}
{bf:Mean-zero and normal noise.} {cmd:check_assumption error_normality} tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. It shows the tests, which are then in {cmd:r(tests)}, and draws the normal QQ-plot of the residuals, as R does ({cmd:noplot}
leaves it out).{p_end}

{p 8 12 2}{cmd:. check_assumption error_normality, name(normality)}{p_end}

    Tests of the residuals: normal, with a mean of zero
      shapiro_wilk                   statistic =     0.9832   p-value = 0.0489
      t_test_mean_zero               statistic =    -0.0200   p-value = 0.9841


{pstd}
The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's {cmd:qqline} does.{p_end}

{pstd}
The residuals are not the noise: BART shrinks them, and they depend on each other. In simulations with normal noise the Shapiro-Wilk test nevertheless
keeps its level, and loses little power against the same test applied to the noise itself, which only a simulation can do ({cmd:calibration/normality/} in
the repository). The t-test says nothing about the noise: the residuals of a BART model average almost exactly zero by construction, and it did not
reject once in these 1,400 data sets. The table has the percentage of data sets in which the Shapiro-Wilk test rejected at the 5% level:{p_end}

    Noise                   Residuals, n = 200  Residuals, n = 500  The noise itself, n =  The noise itself, n =
                                                                    200                    500
    ------------------------------------------------------------------------------------------------------------
    normal (should be       5.0                 6.0                 4.5                    6.0
    about 5%)
    t, 5 degrees of         69.0                95.0                80.0                   97.0
    freedom
    t, 3 degrees of         95.0                100.0               99.0                   100.0
    freedom
    skewed (chi-squared     100.0               100.0               100.0                  100.0
    with 4 degrees of
    freedom, centered)
    5% of the records with  92.0                100.0               96.0                   100.0
    4 times the sd
    uniform                 98.0                100.0               100.0                  100.0

{pstd}
The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the noise has variance 1, and the models have one chain. There were 200 data sets with
normal noise and 100 with each other noise. The standard error is at most 1.7 points for normal noise and 4.6 otherwise.{p_end}

{pstd}
{bf:Constant variance.} {cmd:check_assumption homoskedasticity} tests in three ways whether the noise has the same variance everywhere. It draws the residuals against the fitted
values:{p_end}

{p 8 12 2}{cmd:. check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog}{p_end}

    Tests of constant variance of the noise
      breusch_pagan                  statistic =    45.5803   p-value = 0.0713   df = 33
      white                          statistic =     1.1538   p-value = 0.5616   df = 2
      bart                           statistic =     0.1970   p-value = 0.5098


{pstd}
{cmd:df} is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:{p_end}

{p 4 6 2}- {cmd:breusch_pagan}, Koenker's (1981) studentized form of the Breusch-Pagan test: nR² of the least-squares regression of the squared residuals on the
predictors, which has a χ² distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance
that changes linearly with the predictors, and is robust to non-normal noise.{p_end}
{p 4 6 2}- {cmd:white}, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
that follows the mean, as a fan does.{p_end}
{p 4 6 2}- {cmd:bart}, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-R², with the same model fitted to
permuted squared residuals, as the test of all covariates does (see {it:Does a variable matter?}). It sees variance that depends on the predictors in
any way, also on a predictor that is not in the mean, at the cost of {cmd:num_permutations()} short fits.{p_end}

{pstd}
On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.{p_end}

{pstd}
The tests use the model's in-sample residuals. Residuals of models of the other folds, {cmd:residuals(out_of_fold)}, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates ({cmd:calibration/heteroskedasticity/} in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.{p_end}

{pstd}
The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:{p_end}

{p 4 6 2}- constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with n = 200, and 3.0 / 4.0 / 2.5% with n = 500;{p_end}
{p 4 6 2}- the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with n = 200, and 5.0 / 6.0 / 5.5% with n = 500;{p_end}
{p 4 6 2}- a fan, σ = 0.05 + 2.5x₁²: 100 / 99 / 90% with n = 200, and 100 / 100 / 100% with n = 500;{p_end}
{p 4 6 2}- linear in x₁, σ = 0.5 + x₁: 97 / 87 / 47% with n = 200, and 100 / 100 / 61% with n = 500;{p_end}
{p 4 6 2}- U-shaped in x₁, σ = 0.2 + 2|x₁ - 0.5|: 10 / 74 / 59% with n = 200, and 8 / 98 / 89% with n = 500;{p_end}
{p 4 6 2}- U-shaped in x₃, which is not in the mean, σ = 0.2 + 2|x₃ - 0.5|: 10 / 4 / 69% with n = 200, and 7 / 4 / 89% with n = 500.{p_end}

{pstd}
The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings and one chain, and the BART test has 39
permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n otherwise; the other designs have in-sample
residuals.{p_end}

{pstd}
Choosing {cmd:heteroskedastic} because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.{p_end}

{pstd}
Cross-validation can make the choice between one σ² and a varying one (since version 2.4.0): {cmd:heteroskedastic_cvs} compares both kinds of models by
their out-of-fold log predictive density. In a study on simulated and real data ({cmd:calibration/cv_log_density} in the repository) it took the
heteroskedastic model in every replicate where the noise varied clearly, in 25% where it varied little and in 1% where it was constant, and the 95%
prediction intervals covered 93% of the responses in the third of the rows with the most noise, against 85% with one σ².{p_end}

{pstd}
The predicted mean can get worse or better. Where a small group of rows has responses far from the rest, the heteroskedastic model can explain them by
a large noise variance instead of a jump of the mean, and then gives them little weight. At the same settings its held-out RMSE was about 20% to 25%
higher on 2 of 10 real data sets and 29% lower on another, so compare the RMSE of both kinds of model when the predicted mean matters. A smaller
{cmd:variance_prior_sd()} (since version 2.4.0) can then help. It is the prior standard deviation of log s²(x), 1.5 by default, so that s(x) lies a priori
with a probability of about 95% within a factor of exp(1.5) = 4.5 of the prior estimate of σ; a smaller value pulls s(x) towards a constant. In a
study on 78 problems ({cmd:calibration/variance_prior_sd}) the held-out RMSE at 0.75 was 5% lower than at 1.5 on average and 2% lower on the real data
sets, but the 95% prediction intervals covered 92.8% instead of 94% of the responses in the third of the rows with the most noise.{p_end}

{pstd}
For a positive, right-skewed response, a model of its logarithm is another remedy (see {it:Transforming the response}). The heteroskedastic model is not
for a response with many equal values, such as many zeros: where all responses of a region are equal, s(x) can shrink to almost 0 there, and new
responses that differ then have practically no density ({cmd:calibration/hetero_noise_collapse}). Use a hurdle model (see {it:Responses with many zeros}), a
model of counts (see {it:Counts}) or, for few ordered levels, an ordinal model (see {it:Ordinal responses}).{p_end}

{pstd}
{bf:Independence of the rows.} BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. {cmd:check_assumption independence} takes three kinds, each a variable of the data:{p_end}

{p 4 6 2}- {cmd:order()}, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
Durbin-Watson statistic (Durbin and Watson 1950);{p_end}
{p 4 6 2}- {cmd:groups()}, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic
is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;{p_end}
{p 4 6 2}- {cmd:coordinates()}, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).{p_end}

{pstd}
For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
({cmd:calibration/independence/} in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.{p_end}

{pstd}
R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: {cmd:check_assumption independence} gives the tests and the residuals.{p_end}

{pstd}
The automobile data have no order, but cars of the same body style could share something that the predictors miss:{p_end}

{p 8 12 2}{cmd:. check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog}{p_end}

    Tests of independence of the noise
      groups            groups       statistic =    -0.0007   p-value = 0.3900
      bart_groups       groups       statistic =     0.0185   p-value = 0.6250


{pstd}
There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:{p_end}

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/independence_groups.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, groups(school) seed(7) threads(`threads') nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      300
    Response: score
    Predictors: hours prior
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.005   ESS bulk =    234   ESS tail =    487
    Model students is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 300 and p = 2 
    built in 0 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.741 
    avg sigsq estimate after burn-in: 5.28094 
    split R-hat for f(x), largest of 50 training rows: 1.053 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 530.64 
     L2 = 1363.22 
     rmse = 2.13 
     Pseudo-Rsq = 0.6928
    p-val for shapiro-wilk test of normality of residuals: 0.07357 
    p-val for zero-mean noise: 0.99115 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      groups            groups       statistic =     0.7593   p-value = 0.0050
      bart_groups       groups       statistic =     0.7673   p-value = 0.0250


{pstd}
Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school ({cmd:random_intercepts()}),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:{p_end}

{p 8 12 2}{cmd:. generate held_out = mod(_n, 5) == 0}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior if held_out == 0, seed(7) num_chains(1) threads(`threads') name(plain_s) nolog}{p_end}
{p 8 12 2}{cmd:. predict plain_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. bart_machine score hours prior school if held_out == 0, random_intercepts(school) seed(7) num_chains(1) threads(`threads') name(intercept_s) nolog}{p_end}
{p 8 12 2}{cmd:. predict intercept_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data score plain_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. display "out-of-sample RMSE, plain:             " %5.3f r(rmse)}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data score intercept_mean if held_out == 1}{p_end}
{p 8 12 2}{cmd:. display "out-of-sample RMSE, random intercepts: " %5.3f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      240
    Response: score
    Predictors: hours prior
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.024   ESS bulk =    203   ESS tail =    862
    Model plain_s is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 240 and p = 2 
    built in 0 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.595 
    avg sigsq estimate after burn-in: 5.00305 
    split R-hat for f(x), largest of 50 training rows: 1.090 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 407.66 
     L2 = 1015.69 
     rmse = 2.06 
     Pseudo-Rsq = 0.7103
    p-val for shapiro-wilk test of normality of residuals: 0.15589 
    p-val for zero-mean noise: 0.98888 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      240
    Response: score
    Predictors: hours prior school
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.016   ESS bulk =     75   ESS tail =    270
    Model intercept_s is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 240 and p = 2 
    built in 0 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.595 
    avg sigsq estimate after burn-in: 0.79838 
    split R-hat for f(x), largest of 50 training rows: 1.167 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 131.18 
     L2 = 114.48 
     rmse = 0.69 
     Pseudo-Rsq = 0.9673
    p-val for shapiro-wilk test of normality of residuals: 0.65617 
    p-val for zero-mean noise: 0.99828 
    
    held-out error: summary(model, new_data = , new_y = )
    Errors of plain_mean for score (60 observations), as R's:
      L1_err = 131.1741   L2_err = 410.5587   rmse = 2.615845   PseudoRsq = 0.5558178
    out-of-sample RMSE, plain:             2.616
    Errors of intercept_mean for score (60 observations), as R's:
      L1_err = 57.43447   L2_err = 91.05465   rmse = 1.2319   PseudoRsq = 0.9014883
    out-of-sample RMSE, random intercepts: 1.232


{pstd}
The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/independence_order.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate day = _n}{p_end}
{p 8 12 2}{cmd:. bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, order(day) seed(8) threads(`threads') nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      200
    Response: ozone
    Predictors: temperature wind
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.005   ESS bulk =    154   ESS tail =    570
    Model days is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 200 and p = 2 
    built in 0 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 1.327 
    avg sigsq estimate after burn-in: 1.06179 
    split R-hat for f(x), largest of 50 training rows: 1.106 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 141.4 
     L2 = 155.84 
     rmse = 0.88 
     Pseudo-Rsq = 0.9365
    p-val for shapiro-wilk test of normality of residuals: 0.55428 
    p-val for zero-mean noise: 0.99146 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      ljung_box         order        statistic =   101.7917   p-value = 0.0000   df = 10
      durbin_watson     order        statistic =     1.0913   p-value = 0.0050
      bart_order        order        statistic =     0.4101   p-value = 0.0250


{pstd}
And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/independence_coordinates.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      200
    Response: yield
    Predictors: rain slope
    Trees = 50   draws = 1000   chains = 1   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.015   ESS bulk =    129   ESS tail =    552
    Model land is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 200 and p = 2 
    built in 0 secs on 4 cores, 1 chain, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 2.107 
    avg sigsq estimate after burn-in: 1.63565 
    split R-hat for f(x), largest of 50 training rows: 1.079 (1 chain, halves only)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: NA (one chain cannot show it: see num_chains) 
    
    in-sample statistics:
     L1 = 174.14 
     L2 = 247.01 
     rmse = 1.11 
     Pseudo-Rsq = 0.8741
    p-val for shapiro-wilk test of normality of residuals: 0.46393 
    p-val for zero-mean noise: 0.9984 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Tests of independence of the noise
      morans_i          coordinates  statistic =     0.3904   p-value = 0.0050
      bart_coordinates  coordinates  statistic =     0.5680   p-value = 0.0250


{pstd}
Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.{p_end}

{pstd}
This table has the percentage of data sets in which each test rejected at the 5% level in the study named above:{p_end}

    Structure    Test              Independent,  Independent,  Strong, n =  Strong, n =  Weak, n =  Weak, n =
                                   n = 200       n = 500       200          500          200        500
    ---------------------------------------------------------------------------------------------------------
    order        durbin_watson     4.5           6.5           100          100          72.6       98.6
    order        ljung_box         4.0           5.5           100          100          35.8       83.5
    order        bartₒrder         4.5           4.5           99           100          44.5       59.0
    groups       groups            4.0           3.5           97           100          32.0       63.3
    groups       bart_groups       4.5           3.0           94           100          28.3       55.1
    coordinates  moransᵢ           6.5           2.5           100          100          75.1       98.4
    coordinates  bart_coordinates  1.5           5.0           98           100          61.8       93.9

{pstd}
Independent noise should give about 5 (200 data sets). Strong dependence (100 data sets) is an autocorrelation of 0.5, an intraclass correlation of
0.2, and a spatial Gaussian process with half of the variance. Weak dependence (1,000 data sets) is 0.2, 0.05 and a fifth of the variance. The
standard error is at most 1.8 points for independent noise, 2.4 for strong and 1.6 for weak dependence. For these designs the first test of each
structure was the most powerful; the BART tests are meant for other shapes too, such as a drift in time, which the designs do not contain.{p_end}

{pstd}
{bf:Is a linear model enough?.} R's vignette has this test among its {it:Tests}, as it is not an assumption of BART; here it comes with the checks of the residuals.{p_end}

{pstd}
The package can also check an assumption of the {it:linear} model: that the response is a linear function of the predictors. R's {cmd:linearity_test},
{helpb linearity_test} here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null
draws of the residuals, as the test of all covariates (see {it:Does a variable matter?}) does. The null draws are not permutations but sign flips: each
residual keeps its record and its size, divided by √(1 - hᵢ) with hᵢ its leverage, and gets a random sign, and the regression on the design is taken
once more. If the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps
its level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test,
Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second
regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983).{p_end}

{p 8 12 2}{cmd:. estimates restore default}{p_end}
{p 8 12 2}{cmd:. linearity_test, threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}

    Linearity test: sign-flip test of all predictors in a model of the residuals of the linear regression
      pseudo R-squared of the model: 0.3698
      permutations: 100    p-value: 0.0099


{pstd}
None of the 100 models of null draws predicted them as well as the model of the actual residuals (p = 1/101, the smallest p value possible with 100
draws): a linear model misses part of the relationship.{p_end}


{pstd}
{bf:Convergence of the sampler.} BART also needs its Gibbs sampler to converge. R's {cmd:plot_convergence_diagnostics} draws four plots; the package has each of them: the draws of σ² by
iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the share of accepted
Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of the trees in each kept
draw:{p_end}

{p 8 12 2}{cmd:. plot_convergence_diagnostics}{p_end}

{pstd}
Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.{p_end}

{pstd}
{bf:Multiple chains.} {cmd:num_chains()} sets the number of chains. Each has its own burn-in of {cmd:num_burn_in()} iterations and draws {cmd:num_samples()}/{cmd:num_chains()} (rounded up)
samples, which are pooled. With {cmd:dispersed_starts}, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a fixed budget
of draws among several chains lowers the RMSE and improves the coverage of credible intervals.{p_end}

{pstd}
We illustrate with the Friedman function (equation (6) below) with n = 500 and p = 10 predictors, five of which are noise. The header of
{cmd:bart_machine} gives the rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ² ({cmd:e(rhat)},
{cmd:e(ess_bulk)}, {cmd:e(ess_tail)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_chains.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr}{p_end}
{p 8 12 2}{cmd:. plot_convergence_diagnostics}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.177   ESS bulk =     16   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model fr is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Dispersed starting trees ON
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.11491 
    split R-hat for f(x), largest of 50 training rows: 1.790 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 325.92 
     L2 = 324.67 
     rmse = 0.81 
     Pseudo-Rsq = 0.9729
    p-val for shapiro-wilk test of normality of residuals: 0.9415 
    p-val for zero-mean noise: 0.99572 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
R's {cmd:bart_machine_convergence_diagnostics} computes the same for the number of leaves of the sum of trees in each iteration and for the posterior
draws of f(x) at 50 evenly spaced training rows, and for each quantity the largest Geweke |z| over the chains, a within-chain test that compares the
mean of the first 10% of a chain's draws with the mean of its last 50%. In Stata, {helpb bart_machine_convergence} after a
fit prints the same text as R. In R's vignette the R̂ of the number of leaves is 1.288, and that of f(x) up to 1.790.{p_end}


{pstd}
Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. In our calibration study (4 chains of the default lengths) the largest R̂ of a fit, over σ², the number of leaves and f(x), had a
median of 1.8 and 1.3 in two collections of real regressions and of 1.15 in binary classification. No value separates good fits from bad ones. Worry
if the predictions you report, or the held-out error, change noticeably with the seed, and then use more chains or more draws. The plot of the draws
of σ² shows their slow descent in the first chain.{p_end}

{pstd}
Successive draws of a chain are strongly autocorrelated. With {cmd:thin(20)}, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog}{p_end}
{p 8 12 2}{cmd:. display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.174   ESS bulk =     16   ESS tail =     69
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model thin is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Dispersed starting trees ON
    Thinning ON: 1 of every 20 sweeps after burn-in kept
    training data size: n = 500 and p = 10 
    built in 0.3 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 0.99215 
    split R-hat for f(x), largest of 50 training rows: 1.304 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00051 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 302.2 
     L2 = 279.73 
     rmse = 0.75 
     Pseudo-Rsq = 0.9767
    p-val for shapiro-wilk test of normality of residuals: 0.75164 
    p-val for zero-mean noise: 0.99997 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    R-hat 1.17   ESS bulk 16.20   ESS tail 68.51



{pstd}
R̂ hardly changed (from 1.18 to 1.17), though the tail effective sample size rose from 42 to 69, with the same 1,000 draws (in R's vignette the R̂ of
the number of leaves fell from 1.29 to 1.05): the chains still do not agree, and thinning does not replace a longer burn-in. With {cmd:num_warm_start(5)},
the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of all predictors (He and Hahn 2023), which can be
a much faster way to a good start.{p_end}

{pstd}
Chains that all start from stumps could in principle agree and still share the same bias. In our study on the data sets of {it:Calibration and other packages}, however, chains started from stumps forgot their start within about 25 iterations, and {cmd:dispersed_starts}, used here, neither improved
accuracy nor made non-convergence more visible.{p_end}

{pstd}
A longer burn-in brings the chains to the posterior, but that posterior need not predict better. On Friedman data with n = 200 and the defaults, σ²
keeps falling for 10,000 to 25,000 iterations and then stays near 0.56, although the true σ² is 1 (eight chains of 200,000 iterations, chain means
0.52 to 0.59). The trees do not grow meanwhile (about 124 leaves in all throughout); they fit more of the noise. This is the posterior of the model,
not a fault of the sampler: the sampler passes an exact check of σ² and of several trees on a small problem, and the R packages dbarts and BART drift
the same way, to a level that depends on the candidate split values (dbarts 0.69 with its grid of 100 cut points and 0.61 with all data values as cut
points, bartMachine 0.67 with {cmd:num_cuts()} of 100).{p_end}

{pstd}
Over 20 such data sets, 20,000 burn-in iterations instead of 250 lowered the mean of σ² from 0.96 to 0.59 and the coverage of 95% prediction intervals
from 0.964 to 0.922 (standard error of the difference 0.005), and made the RMSE of f 2.5% worse. With n = 1,000 the RMSE was 13.5% worse and the
coverage fell from 0.972 to 0.940 (10 data sets; BART on one of them: 18% worse). With n = 200, 200 trees or the more informative prior on σ² of ν =
10 and q = 0.75 made the burn-in matter little (coverage 0.958 and 0.955, and 0.980 and 0.972), but not with n = 1,000 (RMSE 9% and 11% worse). So the
default burn-in of 250 iterations is not raised: a large R̂ of σ² at the default chain lengths is expected, and what to check is the held-out error
and the coverage. The code and results are in the repository, {cmd:calibration/sigma_drift/}. Why bartMachine does not find the end of the burn-in by
itself, and what to do instead, is told on {browse "https://kapelner.github.io/bartMachine/articles/burn-in.html":a page for all languages}.{p_end}

{pstd}
Where 250 iterations are far too few, the start from good trees ({cmd:num_warm_start(5)}) helped as much as thousands more or beyond that: on a data set
with 1,000 predictors, of which three matter, the RMSE fell from 7.1 to 1.3, against 5.3 with 2,000 burn-in iterations.{p_end}

{pstd}
Whether a longer burn-in helps on your data, cross-validation can tell. We compare 250, 1,000 and 4,000 burn-in iterations on 1,000 records of ten
predictors, for two responses: the smooth Friedman function, and a function with jumps and little noise. Every value gets the same five folds
({cmd:folds_vec}), in which the rows take turns. The data are simulated by R and read from a file. The errors are out-of-fold RMSEs:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/burn_in.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate fold = mod(_n - 1, 5) + 1}{p_end}
{p 8 12 2}{cmd:. matrix BURN = J(2, 3, .)}{p_end}
{p 8 12 2}{cmd:. matrix rownames BURN = smooth jumps}{p_end}
{p 8 12 2}{cmd:. matrix colnames BURN = b250 b1000 b4000}{p_end}
{p 8 12 2}{cmd:. foreach i in 1 2 {c -(}}{p_end}
{p 8 12 2}{cmd:    local y : word `i' of smooth jumps}{p_end}
{p 8 12 2}{cmd:    quietly bart_machine `y' x1-x10, num_chains(4) seed(1) threads(`threads') name(burn) nolog}{p_end}
{p 8 12 2}{cmd:    foreach j in 1 2 3 {c -(}}{p_end}
{p 8 12 2}{cmd:        local b : word `j' of 250 1000 4000}{p_end}
{p 8 12 2}{cmd:        quietly k_fold_cv, folds_vec(fold) num_burn_in(`b') num_chains(4) nolog}{p_end}
{p 8 12 2}{cmd:        matrix BURN[`i', `j'] = r(best_loss)}{p_end}
{p 8 12 2}{cmd:    {c )-}}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. matrix list BURN, format(%5.3f)}{p_end}

                     b250       b1000       b4000
      smooth        1.184       1.157       1.197
       jumps        1.080       0.967       1.114


{pstd}
For the smooth function, 4,000 iterations were the worst choice; for the one with jumps, 1,000 beat 250. Both results came back with three more seeds.
The small difference between 250 and 1,000 for the smooth function did not: it changed its sign. So trust a difference only if it comes back with
another seed.{p_end}

{pstd}
{bf:Building in the background.} Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so Stata need not wait for the model: you
can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the commands for it, in the order in
which you may need them:{p_end}

{p 4 6 2}- {cmd:bart_machine} with the option {cmd:nowait} starts the chains and returns at once.{p_end}
{p 4 6 2}- {cmd:bart_machine_progress} tells how many draws there are, how long the rest will take and how well the chains agree so far.{p_end}
{p 4 6 2}- {cmd:bart_machine_watch} plots the draws and renews the plot until the build has ended.{p_end}
{p 4 6 2}- {cmd:bart_machine_stop} ends the chains early and keeps their draws.{p_end}
{p 4 6 2}- {cmd:bart_machine_wait} waits for the end and makes the model the active one.{p_end}

{pstd}
We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With {cmd:thin(100)} each chain runs for
100,250 iterations, which gives us some seconds to watch.{p_end}

{pstd}
{bf:A natural end.} The call returns after a moment, long before the draws are made:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. local long num_samples(4000) thin(100) num_chains(4) seed(1)}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', `long' threads(`threads') name(natural) nolog nowait}{p_end}

    The model natural is being built in the background: bart_machine_progress tells how far it is, bart_machine_stop ends it
    early, and bart_machine_wait waits for it and makes it the current model.


{pstd}
{cmd:bart_machine_progress} can be called at any time. Here we look every two seconds until the chains are done:{p_end}

{p 8 12 2}{cmd:. local done 0}{p_end}
{p 8 12 2}{cmd:. while !`done' {c -(}}{p_end}
{p 8 12 2}{cmd:    sleep 2000}{p_end}
{p 8 12 2}{cmd:    quietly bart_machine_progress, name(natural)}{p_end}
{p 8 12 2}{cmd:    local done = r(done)}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}

{pstd}
{cmd:bart_machine_progress} prints a message for each look (here {cmd:quietly} hides it, as its times differ from run to run): the draws so far, the time that
is left, the convergence and the sampling error.{p_end}

{pstd}
What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
predict with before {cmd:bart_machine_wait} has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
only the waiting ends: the model is still being built.{p_end}

{p 8 12 2}{cmd:. quietly bart_machine_wait, name(natural)}{p_end}
{p 8 12 2}{cmd:. estimates store natural}{p_end}

{pstd}
{bf:Convergence in the meantime.} The last two lines of each message are about the draws made after the burn-in so far. The first gives the split R̂ and the effective sample size (ESS)
of {it:Multiple chains}, with the same number of draws from every chain: for f(x) at 50 training rows, of which it shows the largest R̂ and the smallest
ESS, and for σ². The second is the sampling error of the mean prediction. When the build is done, as in the last message above, the R̂ of f(x) and the
sampling error are those of the summary of the model. (While a long build runs, R̂ is of at most 20,000 of its draws.){p_end}

{p 8 12 2}{cmd:. quietly bart_machine_progress, name(natural)}{p_end}
{p 8 12 2}{cmd:. matrix C = r(convergence)}{p_end}
{p 8 12 2}{cmd:. display "R-hat of f(x): " %10.6f C[1,1] "   sampling error: " %13.11f r(sampling_error)}{p_end}

    R-hat of f(x): 1.009105   sampling error: 0.00000762355


{pstd}
{cmd:bart_machine_progress} also returns these numbers. {cmd:bart_machine_watch} plots the draws of σ² so far and renews the plot every five seconds until the
build has ended:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', num_samples(4000) num_chains(4) seed(1) threads(`threads') name(watched) nolog nowait}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_watch, name(watched)}{p_end}

{pstd}
The figure is its last plot: σ² by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the R̂ and the
effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so their 1,000 draws
each agree less well (R̂ of f(x) 1.31) than those of the model above, which are 100 iterations apart. Interrupting the watching does not end the
build.{p_end}

{pstd}
These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small R̂ does not prove
convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
burn-in made the predictions worse for one function and better for another (the {browse "https://kapelner.github.io/bartMachine/articles/burn-in.html":page on the burn-in} has these studies). If you stop when R̂ looks good, that is optional stopping:
the R̂ of the stopped model is then too optimistic.{p_end}

{pstd}
{bf:A manual stop.} The same model again, but now we do not have the patience:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', `long' threads(`threads') name(manual) nolog nowait}{p_end}
{p 8 12 2}{cmd:. sleep 2000}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_stop, name(manual)}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_wait, name(manual)}{p_end}
{p 8 12 2}{cmd:. assert e(num_samples) > 0 & e(num_samples) < 4000}{p_end}
{p 8 12 2}{cmd:. estimates store manual}{p_end}

{pstd}
The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
{cmd:bart_machine_wait} then gives an error.{p_end}

{pstd}
{bf:The two models.} The model that ended by itself has all 4,000 draws. Here are their number, the R̂ and the effective sample size of σ², and the error in the training
data:{p_end}

{p 8 12 2}{cmd:. estimates restore natural}{p_end}
{p 8 12 2}{cmd:. predict yhat_natural}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data log_price yhat_natural}{p_end}
{p 8 12 2}{cmd:. display "draws " e(num_samples) "   R-hat " %4.2f e(rhat) "   ESS bulk " %7.2f e(ess_bulk) "   RMSE " %5.3f r(rmse)}{p_end}

    Errors of yhat_natural for log_price (160 observations), as R's:
      L1_err = 7.361053   L2_err = 0.552267   rmse = 0.05875091   PseudoRsq = 0.9821584
    draws 4000   R-hat 1.00   ESS bulk 1187.91   RMSE 0.059


{pstd}
When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an R̂ of 1.02 and an effective sample size of 314, and the same
error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the computer is
and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a run with that
many draws gives.{p_end}

{p 8 12 2}{cmd:. estimates restore manual}{p_end}
{p 8 12 2}{cmd:. predict yhat_manual}{p_end}
{p 8 12 2}{cmd:. local shorter num_samples(`e(num_samples)') thin(100) num_chains(`e(num_chains)') seed(1)}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', `shorter' threads(`threads') name(again) nolog}{p_end}
{p 8 12 2}{cmd:. predict yhat_again}{p_end}
{p 8 12 2}{cmd:. count if yhat_again != yhat_manual}{p_end}

      0


{pstd}
Four more things are good to know:{p_end}

{p 4 6 2}- A model can be saved when {cmd:bart_machine_wait} has returned it, not while it is built. The chains end with the program.{p_end}
{p 4 6 2}- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.{p_end}
{p 4 6 2}- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
and the models of {it:Models built on the fits}. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
final model, and the propensity scores before the effects.{p_end}
{p 4 6 2}- Only {cmd:k_fold_cv} cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.{p_end}

{pstd}
{bf:Credible intervals and prediction intervals.} If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are {it:credible intervals} for the conditional expectation of y. {it:Prediction intervals} for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi in 100, credible}{p_end}
{p 8 12 2}{cmd:. list ci_lo ci_hi in 100}{p_end}

                  ci_lo         ci_hi
     100.      8.745834      8.990288

{p 8 12 2}{cmd:. predict pi_lo pi_hi in 100, prediction}{p_end}
{p 8 12 2}{cmd:. list pi_lo pi_hi in 100}{p_end}

                  pi_lo         pi_hi
     100.      8.660736      9.066815


{pstd}
The prediction interval is wider, as it has the noise too. The Stata package does not give the posterior draws of f(x) themselves;
{helpb bartmachine_draws} writes those of σ² and of the numbers of splits.{p_end}

{pstd}
How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with {cmd:set.seed(13)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_intervals_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore fr}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi, credible}{p_end}
{p 8 12 2}{cmd:. generate covered = ci_lo <= f & f <= ci_hi}{p_end}
{p 8 12 2}{cmd:. summarize covered}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
         covered |      10000      0.9733   0.1612132          0          1

{p 8 12 2}{cmd:. predict pi_lo pi_hi, prediction}{p_end}
{p 8 12 2}{cmd:. generate covered_y = pi_lo <= y & y <= pi_hi}{p_end}
{p 8 12 2}{cmd:. summarize covered_y}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
       covered_y |      10000      0.9705   0.1692117          0          1


{pstd}
The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against y and against the true f(x):{p_end}

{p 8 12 2}{cmd:. plot_y_vs_yhat in 1/500, intervals(prediction) outofsample}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. replace y = f}{p_end}
{p 8 12 2}{cmd:. plot_y_vs_yhat in 1/500, intervals(credible) outofsample}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

{pstd}
{bf:Use several chains for intervals.} With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 91% of the time for n = 250 and 86% for n = 1,000; with
four chains and the same number of draws, 98% and 97%. In R a model has one chain per core unless {cmd:num_chains} is set; in this package one per thread.
Set {cmd:num_chains(4)} or more whenever intervals matter; the chains do not need several threads, although they run faster on them.{p_end}

{pstd}
In the sample, prediction intervals cover too often, since the model was fit to the same responses; that is why new observations are used here.
{it:Calibration and other packages} reports the coverage over many data sets. One chain explores only part of the posterior, and the larger the data set,
the smaller that part. With one chain, prediction intervals also covered somewhat too little (92% and 94%, against 96% and 97% with four chains).{p_end}

{pstd}
{bf:Checking the predictions.} The checks of {it:Assumption checking} ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. The checks are of the model in
memory; they show R's tables, which are then in {cmd:r()}, and draw R's plots ({cmd:noplot} leaves them out).{p_end}

{pstd}
{bf:Calibration.} If the predictive distribution is right, a central interval of {it:every} level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). {helpb check_calibration} computes the PIT of every row and tests its uniformity.
For the cross-validated model of the automobile data:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', `best' seed(1) threads(4) name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store cv}{p_end}
{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') noplot nolog}{p_end}

          test  statistic df   p_value   n
    1 location  0.6445189 NA 0.5192390 160
    2   spread -0.6759022 NA 0.4991028 160
    3 skewness -0.9290196 NA 0.3528789 160
    4  omnibus  1.7353259  3 0.6291088 160
    5 coverage  3.6571429  3 0.3009458 160
    
    share of the responses in the 90% prediction interval, by the size of the prediction:
     from    to  n coverage lower upper
     8.62  8.88 40    0.925 0.801 0.974
     8.88  9.12 40    0.925 0.801 0.974
     9.14  9.64 40    0.825 0.681 0.913
     9.65 10.27 40    0.825 0.681 0.913


{pstd}
The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. {cmd:location} is positive if the
responses are higher than predicted, {cmd:spread} is positive if the intervals are too narrow and negative if they are too wide, and {cmd:omnibus} is the sum
of the three squares. {cmd:coverage} tests whether the 90% intervals hold equally for small and for large predictions; the table below the tests has their
coverage in four groups by the size of the prediction. None of the tests finds anything here: the 50%, 80% and 95% intervals of the held-out rows
contain 53.1%, 81.2% and 91.9% of the prices.{p_end}

{pstd}
The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise or nonparametric errors, where a
test of normal residuals does not apply, and for counts. Models of a quantile have no predictive distribution and are refused. We use counts to show a
model that fails. {cmd:bart_machine_count} fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts
drawn by R with {cmd:set.seed(1)} (in {cmd:data/counts.csv}), vary more than a Poisson distribution allows:{p_end}

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/counts.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) threads(4) name(nb) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store nb}{p_end}
{p 8 12 2}{cmd:. quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_count y x1 x2, seed(1) threads(4) name(poisson) nolog}{p_end}
{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog}{p_end}

          test  statistic df      p_value   n
    1 location  -4.568419 NA 4.914175e-06 400
    2   spread  18.590045 NA 3.868561e-77 400
    3 skewness  -2.962469 NA 3.051826e-03 400
    4  omnibus 375.236431  3 5.113164e-81 400
    5 coverage  12.860390  3 4.948457e-03 400
    
    share of the responses in the 90% prediction interval, by the size of the prediction:
     from    to   n coverage lower upper
     1.29  2.83 100     0.62 0.522 0.709
     2.84  4.13 100     0.69 0.594 0.772
     4.14  5.87 100     0.52 0.423 0.615
     5.90 26.21 100     0.46 0.366 0.557


{pstd}
The large positive {cmd:spread} says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.{p_end}

{pstd}
In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The last panel has the share of the responses in the 90% interval for each group of predictions, which should be near 90% in
all of them. The Poisson model's intervals are too narrow at every level.{p_end}

{pstd}
Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor. {cmd:coverage} finds this where the noise changes with the size of the prediction; the
tests of {it:Constant variance} look for it in the predictors too. In a small simulation in R (60 data sets of 300 rows per model;
{cmd:calibration/model_diagnostics/} in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5% level and found
overdispersed counts always.{p_end}

{pstd}
{bf:Simulated against observed responses.} A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, {cmd:check_posterior_predictive} gives:{p_end}

{p 8 12 2}{cmd:. check_posterior_predictive, seed(1) threads(`threads') noplot nolog}{p_end}

        statistic  observed      mean     lower     upper p_value num_draws
    1 share_zeros  0.192500  0.048510  0.027500  0.070000   0.000      1000
    2    variance 33.962249 17.657941 13.679826 22.223800   0.000      1000
    3    skewness  2.358803  2.513833  1.697597  3.802644   0.878      1000
    4         max 42.000000 34.873000 24.000000 50.000000   0.332      1000


{pstd}
The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). {cmd:statistics()} takes other choices. By default the simulated responses are in sample, since out-of-fold ones, which need
{cmd:k_folds()} fits, found the same faults about equally often in the simulation.{p_end}

{pstd}
To choose between models that differ in their noise, {cmd:log_predictive_density} adds up the logarithms of the densities that the models of the other
folds give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:{p_end}

{p 8 12 2}{cmd:. log_predictive_density, seed(1) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. estimates restore nb}{p_end}
{p 8 12 2}{cmd:. log_predictive_density, seed(1) threads(`threads') nolog}{p_end}

      log_density       se     mean   n
    1   -1447.268 60.90164 -3.61817 400
      log_density      se      mean   n
    1   -1058.751 21.0303 -2.646878 400


{pstd}
The same seed gives both models the same folds, so the two can be compared row by row: {cmd:generate()} stores the log density of every one. The negative
binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling (Vehtari, Gelman
and Gabry 2017), whose weights can be unstable for models as flexible as BART.{p_end}

{pstd}
{bf:Where the model is wrong.} A model can be calibrated on the whole and still predict too low in one part of the data. {cmd:check_systematic_error_regions} fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in {cmd:data/error_regions.csv} (500 rows drawn by R with {cmd:set.seed(1)}), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/error_regions.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1, seed(1) threads(4) name(without_x2_x3) nolog}{p_end}
{p 8 12 2}{cmd:. check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog}{p_end}

                           region   n mean_error       lower       upper statistic
    1   x2 > 0.7776 & x3 > 0.6982  29  2.7422578  2.38488858  3.09962694 15.718368
    2 x2 <= 0.7776 & x3 <= 0.8824 345 -0.2106883 -0.32675819 -0.09461846 -3.570259
    3  x2 <= 0.7776 & x3 > 0.8824  43  0.2661251 -0.04936683  0.58161710  1.702301
    4  x2 > 0.7776 & x3 <= 0.6982  83 -0.1460732 -0.38785823  0.09571176 -1.201837
      p_value share_of_mse
    1   0.005  0.265659503
    2   0.145  0.018655669
    3   0.970  0.003709805
    4   1.000  0.002157398


{pstd}
The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. {helpb check_calibration}
finds nothing wrong with this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. {cmd:search_in()} is what finds the region, as the
errors do not depend on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors
that are symmetric about 0. For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets
for a binary response and in 10% for negative binomial counts, so for these take the regions as a hint.{p_end}

{pstd}
{bf:New rows far from the training data.} Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. {cmd:check_extrapolation} computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. estimates restore cv}{p_end}
{p 8 12 2}{cmd:. set obs 163}{p_end}
{p 8 12 2}{cmd:. foreach v of varlist `predictors' {c -(}}{p_end}
{p 8 12 2}{cmd:    replace `v' = `v'[_n - 160] in 161/163}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. replace horsepower = cond(_n == 161, 100, cond(_n == 162, 200, 600)) in 161/163}{p_end}
{p 8 12 2}{cmd:. replace width = cond(_n == 163, 90, 66) in 161/163}{p_end}
{p 8 12 2}{cmd:. check_extrapolation in 161/163, threads(`threads') noplot nolog}{p_end}

      dissimilarity flagged nearest           outside
    1    0.02560638   FALSE       1                  
    2    0.67449839   FALSE       2                  
    3    3.98780650    TRUE      77 width, horsepower


{pstd}
The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval.{p_end}

{title:Understanding a model}

{pstd}
This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.{p_end}

{pstd}
{bf:Variable importance.} Which variables are most important? The {it:inclusion proportion} of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's {cmd:investigate_var_importance} averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). {helpb investigate_var_importance} builds those models,
and {cmd:bartmachine_graph investigate_var_importance} draws the averages with 95% confidence intervals. The commands that fit models again need the
estimation sample, so the model is fitted again on these data (the same seed gives the same model):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog}{p_end}
{p 8 12 2}{cmd:. investigate_var_importance, num_replicates(20) num_trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph investigate_var_importance}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      160
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 200   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.057   ESS bulk =     80   ESS tail =    107
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model cv is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 160 and p = 41 
    built in 0.1 secs on 4 cores, 4 chains, 200 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.014 
    avg sigsq estimate after burn-in: 0.00696 
    split R-hat for f(x), largest of 50 training rows: 1.124 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 7.3 
     L2 = 0.56 
     rmse = 0.06 
     Pseudo-Rsq = 0.9818
    p-val for shapiro-wilk test of normality of residuals: 0.04885 
    p-val for zero-mean noise: 0.98406 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Inclusion proportions: mean and standard deviation over the models
                                   mean          sd
                 symboling       0.0160      0.0069
         normalized_losses       0.0360      0.0088
                 num_doors       0.0239      0.0081
                wheel_base       0.0375      0.0135
                    length       0.0691      0.0178
                     width       0.0773      0.0147
                    height       0.0260      0.0100
               curb_weight       0.0855      0.0243
             num_cylinders       0.0332      0.0092
               engine_size       0.0396      0.0161
                      bore       0.0246      0.0106
                    stroke       0.0361      0.0161
         compression_ratio       0.0295      0.0135
                horsepower       0.0850      0.0171
                  peak_rpm       0.0483      0.0184
                  city_mpg       0.0646      0.0200
               highway_mpg       0.0420      0.0151
          fuel_type_diesel       0.0132      0.0063
             fuel_type_gas       0.0125      0.0061
            aspiration_std       0.0198      0.0074
          aspiration_turbo       0.0198      0.0076
    body_style_convertible       0.0435      0.0068
        body_style_hardtop       0.0049      0.0046
      body_style_hatchback       0.0017      0.0009
          body_style_sedan       0.0015      0.0008
          body_style_wagon       0.0012      0.0008
           wheel_drive_4wd       0.0049      0.0028
           wheel_drive_fwd       0.0153      0.0105
           wheel_drive_rwd       0.0204      0.0114
     engine_location_front       0.0000      0.0000
          engine_type_dohc       0.0052      0.0051
             engine_type_l       0.0117      0.0065
           engine_type_ohc       0.0154      0.0081
          engine_type_ohcf       0.0047      0.0034
          engine_type_ohcv       0.0050      0.0036
          fuel_system_1bbl       0.0022      0.0018
          fuel_system_2bbl       0.0030      0.0027
           fuel_system_idi       0.0036      0.0030
           fuel_system_mfi       0.0041      0.0030
          fuel_system_mpfi       0.0080      0.0066
          fuel_system_spdi       0.0043      0.0034


{pstd}
The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule ({cmd:type(trees)}; R: {cmd:type = "trees"}), a predictor that a tree splits on many times (to
fit a nonlinear effect, say) counts once:{p_end}

{p 8 12 2}{cmd:. investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list r(importance), format(%5.3f)}{p_end}

    Inclusion proportions: mean and standard deviation over the models
                                   mean          sd
                 symboling       0.0130      0.0050
         normalized_losses       0.0296      0.0070
                 num_doors       0.0225      0.0089
                wheel_base       0.0414      0.0137
                    length       0.0614      0.0073
                     width       0.0740      0.0206
                    height       0.0198      0.0062
               curb_weight       0.0887      0.0326
             num_cylinders       0.0356      0.0110
               engine_size       0.0456      0.0205
                      bore       0.0206      0.0077
                    stroke       0.0342      0.0214
         compression_ratio       0.0323      0.0199
                horsepower       0.0888      0.0177
                  peak_rpm       0.0435      0.0129
                  city_mpg       0.0671      0.0159
               highway_mpg       0.0426      0.0079
          fuel_type_diesel       0.0116      0.0063
             fuel_type_gas       0.0125      0.0058
            aspiration_std       0.0204      0.0093
          aspiration_turbo       0.0221      0.0127
    body_style_convertible       0.0447      0.0086
        body_style_hardtop       0.0082      0.0080
      body_style_hatchback       0.0014      0.0008
          body_style_sedan       0.0013      0.0013
          body_style_wagon       0.0007      0.0003
           wheel_drive_4wd       0.0033      0.0016
           wheel_drive_fwd       0.0196      0.0182
           wheel_drive_rwd       0.0194      0.0112
     engine_location_front       0.0000      0.0000
          engine_type_dohc       0.0067      0.0066
             engine_type_l       0.0123      0.0059
           engine_type_ohc       0.0222      0.0111
          engine_type_ohcf       0.0053      0.0034
          engine_type_ohcv       0.0041      0.0038
          fuel_system_1bbl       0.0022      0.0009
          fuel_system_2bbl       0.0026      0.0032
           fuel_system_idi       0.0025      0.0009
           fuel_system_mfi       0.0030      0.0010
          fuel_system_mpfi       0.0092      0.0079
          fuel_system_spdi       0.0043      0.0041
                                   mean          sd
                 symboling        0.013       0.005
         normalized_losses        0.030       0.007
                 num_doors        0.023       0.009
                wheel_base        0.041       0.014
                    length        0.061       0.007
                     width        0.074       0.021
                    height        0.020       0.006
               curb_weight        0.089       0.033
             num_cylinders        0.036       0.011
               engine_size        0.046       0.021
                      bore        0.021       0.008
                    stroke        0.034       0.021
         compression_ratio        0.032       0.020
                horsepower        0.089       0.018
                  peak_rpm        0.044       0.013
                  city_mpg        0.067       0.016
               highway_mpg        0.043       0.008
          fuel_type_diesel        0.012       0.006
             fuel_type_gas        0.012       0.006
            aspiration_std        0.020       0.009
          aspiration_turbo        0.022       0.013
    body_style_convertible        0.045       0.009
        body_style_hardtop        0.008       0.008
      body_style_hatchback        0.001       0.001
          body_style_sedan        0.001       0.001
          body_style_wagon        0.001       0.000
           wheel_drive_4wd        0.003       0.002
           wheel_drive_fwd        0.020       0.018
           wheel_drive_rwd        0.019       0.011
     engine_location_front        0.000       0.000
          engine_type_dohc        0.007       0.007
             engine_type_l        0.012       0.006
           engine_type_ohc        0.022       0.011
          engine_type_ohcf        0.005       0.003
          engine_type_ohcv        0.004       0.004
          fuel_system_1bbl        0.002       0.001
          fuel_system_2bbl        0.003       0.003
           fuel_system_idi        0.002       0.001
           fuel_system_mfi        0.003       0.001
          fuel_system_mpfi        0.009       0.008
          fuel_system_spdi        0.004       0.004


{pstd}
{cmd:bartmachine_draws, splits} writes the number of splits on each feature in each posterior draw.{p_end}

{pstd}
{bf:Tests.} R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters ({cmd:cov_importance_test}), and whether a linear model would have captured the relationship ({cmd:linearity_test},
which this vignette runs above, with the checks of the residuals). (The checks of BART's own assumptions are in {it:Assumption checking}.){p_end}

{pstd}
{bf:Does a variable matter?.} Does xⱼ affect the response, controlling for the other variables? We record the pseudo-R² of the model, then permute the column of xⱼ, which destroys
any relationship between xⱼ and y, build a model of the permuted data and record its "null" pseudo-R², and repeat. The p value is the share of the
models, the null ones and the model itself, whose pseudo-R² is at least as large: if b of B null samples are, p = (b + 1) / (B + 1), which is never
zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of covariates, the rows of their
columns are permuted together, which keeps the relations between them; to test all covariates, the response is permuted instead. The models of the
null samples have the settings of the model, including its number of chains. {cmd:cov_importance_test} does this, and
{cmd:bartmachine_graph cov_importance_test} shows the null samples and the model:{p_end}

{p 8 12 2}{cmd:. cov_importance_test width, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test body_style, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}
{p 8 12 2}{cmd:. cov_importance_test, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}

    Permutation test of width
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.9802
    Permutation test of body_style
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.5347
    Permutation test of width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.0297
    Permutation test of all predictors
      pseudo R-squared of the model: 0.9818
      permutations: 100    p-value: 0.0099


{pstd}
{cmd:body_style} is a factor: its indicators are permuted together. Neither {cmd:width} (p = 0.98) nor {cmd:body_style} (p = 0.53) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
{cmd:width} leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from {cmd:length}, {cmd:curb_weight}, {cmd:wheel_base} and the other size-related predictors. The other reason is the test statistic, the {it:in-sample} pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be.{p_end}

{pstd}
R's {cmd:cov_importance_test} can stop early ({cmd:stop_alpha}), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can {cmd:cov_importance_test} with {cmd:stop_alpha()}. The tests above build all the null models, as
R's vignette does.{p_end}

{pstd}
These tests are roughly analogous to those of least squares: that of one variable to the t-test, that of a set to the partial F-test, and that of all
covariates to the omnibus F-test, without the constraint of linearity. With the ten variables permuted, the median pseudo-R² is still 0.97, against
0.98 without. Their importance is much clearer out of sample, where permuting them raises the RMSE of 10-fold cross-validation by 38% (from 0.122 to
0.169). A p value near 1, as for {cmd:width}, is no error: a permuted column is unrelated to the other predictors and so can give the trees more ways to
fit the training data than a predictor that repeats what others say.{p_end}



{pstd}
{bf:Partial dependence.} How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function{p_end}

{p 8 8 2}fⱼ(xⱼ) = E_(x₋ⱼ)[f(xⱼ, x₋ⱼ)]{p_end}

{pstd}
is estimated by f̂ⱼ(xⱼ) = 1/n ∑ᵢ₌₁ⁿ f̂(xⱼ, x_(-j,i)), the average prediction over the training data with xⱼ set to a value. As BART has a posterior
distribution, each draw gives such an average, and their quantiles are credible bands. R's {cmd:pd_plot} evaluates it at the 5th, 10th, 20th, ..., 90th
and 95th percentiles of the predictor, as {helpb pd_plot} does, which also draws it:{p_end}

{p 8 12 2}{cmd:. pd_plot horsepower}{p_end}
{p 8 12 2}{cmd:. matrix PD = r(pd)}{p_end}
{p 8 12 2}{cmd:. display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])}{p_end}
{p 8 12 2}{cmd:. pd_plot stroke}{p_end}

    Partial dependence on horsepower: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1      61.9000      9.1479      9.0381      9.2354
          v2      68.0000      9.1578      9.0702      9.2360
          v3      68.8000      9.1714      9.0725      9.2479
          v4      70.0000      9.1814      9.0789      9.2561
          v5      83.2000      9.1886      9.1177      9.2555
          v6      88.0000      9.1977      9.1310      9.2708
          v7      98.2000      9.2817      9.2101      9.3538
          v8     110.3000      9.2736      9.1962      9.3418
          v9     116.0000      9.2860      9.1969      9.3768
         v10     145.7000      9.3415      9.2233      9.4686
         v11     160.0000      9.3568      9.2361      9.4908
    the price at the 5% quantile: 9394, at the 95% quantile: 11577
    Partial dependence on stroke: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1       2.6400      9.2872      9.2047      9.3761
          v2       2.8630      9.2789      9.2053      9.3569
          v3       3.0700      9.2619      9.1970      9.3282
          v4       3.1500      9.2523      9.1848      9.3169
          v5       3.2300      9.2218      9.1464      9.2802
          v6       3.2700      9.2222      9.1611      9.2766
          v7       3.3660      9.2188      9.1668      9.2770
          v8       3.4000      9.2255      9.1770      9.2880
          v9       3.4600      9.2142      9.1509      9.2702
         v10       3.5220      9.2254      9.1480      9.3084
         v11       3.5800      9.2318      9.1516      9.3164


{pstd}
Over most of the range of {cmd:horsepower}, the price is predicted to increase by about $2,180 (from $9,390 to $11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. {cmd:stroke} seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.{p_end}

{pstd}
{bf:Drawing the trees.} The sections above summarize a model over all its trees. The trees themselves can be drawn: with {cmd:print_tree_illustrations}, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: {cmd:BART_sample_00001.png},
{cmd:BART_sample_00002.png}, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations}{p_end}
{p 8 12 2}{cmd:. local pictures : dir "." files "BART_sample_*.png"}{p_end}
{p 8 12 2}{cmd:. local pictures : list sort pictures}{p_end}
{p 8 12 2}{cmd:. display `"`pictures'"'}{p_end}
{p 8 12 2}{cmd:. copy BART_sample_00001.png tree_illustrations.png, replace}{p_end}
{p 8 12 2}{cmd:. foreach picture of local pictures {c -(}}{p_end}
{p 8 12 2}{cmd:    erase "`picture'"}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}

    "BART_sample_00001.png" "BART_sample_00002.png" "BART_sample_00003.png" "BART_sample_00004.png"


{pstd}
A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so {cmd:wheel_drive_fwd <= 0} sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice (m - 1 times)
the middle of the range of y, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a
model that handles missing values, the picture does not show the side to which a split sends them; {cmd:extract_raw_node_data} returns it, with everything
else about the nodes.{p_end}

{pstd}
The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of f only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.{p_end}

{title:Missing data and variable selection}

{pstd}
This section fits models to data with missing values and selects the predictors that matter (the methods are in {it:Missing data in bartMachine} and
{it:Variable selection by permutation} above).{p_end}

{pstd}
{bf:Incorporating missing data.} bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. In Stata {cmd:use_missing_data} turns this on
(without it, a missing predictor is an error). With {cmd:missing_indicators}, indicators of the missing values are added to the predictors. A model of all
201 automobiles:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/automobile.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.409   ESS bulk =      9   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model missing is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 50 
    built in 0 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.016 
    avg sigsq estimate after burn-in: 0.00879 
    split R-hat for f(x), largest of 50 training rows: 1.524 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00071 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 10.9 
     L2 = 0.95 
     rmse = 0.07 
     Pseudo-Rsq = 0.9811
    p-val for shapiro-wilk test of normality of residuals: 0.22953 
    p-val for zero-mean noise: 0.94426 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of {cmd:engine_location}, a level of {cmd:engine_type} and two levels of
{cmd:fuel_system}, which only the rows with missing values have, and the indicators of the five predictors with missing values:{p_end}

{p 8 12 2}{cmd:. local new_features `e(features)'}{p_end}
{p 8 12 2}{cmd:. local new : list new_features - features_complete}{p_end}
{p 8 12 2}{cmd:. display "`new'"}{p_end}

    engine_location_rear engine_type_rotor fuel_system_4bbl fuel_system_spfi M_normalized_losses M_bore M_stroke M_horsepower M_peak_rpm


{pstd}
Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that {cmd:curb_weight} and {cmd:symboling} of the 20th automobile were unknown:{p_end}

{p 8 12 2}{cmd:. bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog}{p_end}
{p 8 12 2}{cmd:. predict lo hi in 20, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 20}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      201
    Response: log_price
    Predictors: symboling normalized_losses fuel_type aspiration num_doors body_style wheel_drive engine_location wheel_base length width height curb_weight engine_type num_cylinders engine_size fuel_system bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.060   ESS bulk =     50   ESS tail =    149
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model missing2 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Missing data feature ON
    training data size: n = 201 and p = 45 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.017 
    avg sigsq estimate after burn-in: 0.00923 
    split R-hat for f(x), largest of 50 training rows: 1.347 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.00064 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 11.2 
     L2 = 1.01 
     rmse = 0.07 
     Pseudo-Rsq = 0.98
    p-val for shapiro-wilk test of normality of residuals: 0.58793 
    p-val for zero-mean noise: 0.96847 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
                     lo            hi
      20.      8.618263       8.89807

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. replace curb_weight = . in 20}{p_end}
{p 8 12 2}{cmd:. replace symboling = . in 20}{p_end}
{p 8 12 2}{cmd:. predict lo_m hi_m in 20, credible}{p_end}
{p 8 12 2}{cmd:. list lo_m hi_m in 20}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

                   lo_m          hi_m
      20.      8.611626      9.314665


{pstd}
To impute missing values instead, do so before fitting.{p_end}

{pstd}
{bf:Selecting variables.} Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the {it:local} one if its proportion
exceeds the 1 - α quantile of its own null distribution, the {it:global max} one if it exceeds that of the maximum over the predictors of the null
proportions, and the {it:global SE} one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. {helpb var_selection_by_permute} applies them, and
{cmd:bartmachine_graph var_selection_by_permute} draws the proportions and the cutoffs of the three rules. The models on permuted responses have one
chain, as in R:{p_end}

{p 8 12 2}{cmd:. var_selection_by_permute, num_chains(1) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph var_selection_by_permute}{p_end}

    Variables selected (features of the model: a factor has one per level)
      local rule:      wheel_base width curb_weight horsepower city_mpg body_style_convertible engine_type_l engine_type_ohc
      global SE rule:  horsepower body_style_convertible
      global max rule: curb_weight horsepower


{pstd}
How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
({cmd:calibration/inference/var_selection_study.R}, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to α in every setting. This is a property of the rules, not of their implementation
(the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection, which costs power
for weak effects, so the local rule is the one to use when weak effects matter. Not selected does not mean unimportant: a few strong predictors take
most of the splits and push the others below the cutoffs, however much these matter. To ask whether a predictor matters, use the test of {it:Does a variable matter?}.{p_end}

{pstd}
Which rule is best depends on how sparse the problem is, which is usually unknown. {helpb var_selection_by_permute##var_selection_by_permute_cv:var_selection_by_permute_cv}
(R's {cmd:var_selection_by_permute_cv}) chooses the rule by cross-validation on the out-of-sample RMSE (for classification, the number of
misclassifications): in each of 5 folds, every rule selects predictors without the rows of the fold, and a model of 50 trees of those predictors
predicts these rows. The best rule then selects from all rows:{p_end}

{p 8 12 2}{cmd:. var_selection_by_permute_cv, nolog}{p_end}

    Variable selection by cross-validation: the local rule predicts best out of fold
      variables selected: body_style_convertible curb_weight engine_type_ohc fuel_system_mpfi horsepower length peak_rpm width


{pstd}
On these data the best approach, as defined by the out-of-sample error, is the local rule. The models on permuted responses are built in parallel and
use the settings of the model and its prior on σ²; with a seed, the selection is reproducible.{p_end}

{title:Priors and interactions}

{pstd}
This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.{p_end}

{pstd}
{bf:Informed prior information on covariates.} Prior information about the predictors can be given as weights ({cmd:cov_prior_vec()}), which the engine normalizes into probabilities: covariates
believed to matter are then proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,{p_end}

{p 8 8 2}y = 10 sin(π x₁ x₂) + 20 (x₃ - 0.5)² + 10 x₄ + 5 x₅ + ε, ε ~ Nₙ(0, σ² I),   (7){p_end}

{pstd}
with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with {cmd:set.seed(11)}). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. local prior : display _dup(5) "10 " _dup(95) "1 "}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, nosparse seed(1) num_chains(4) threads(`threads') name(uninformed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store uninformed}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, cov_prior_vec(`prior') nosparse seed(1) num_chains(4) threads(`threads') name(informed) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store informed}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x100, sparse seed(1) num_chains(4) threads(`threads') name(sparse) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store sparse}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_informed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore uninformed}{p_end}
{p 8 12 2}{cmd:. predict yhat_u}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_u}{p_end}
{p 8 12 2}{cmd:. display "RMSE, uninformed: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.695   ESS bulk =      6   ESS tail =     31
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model uninformed is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 2.12834 
    split R-hat for f(x), largest of 50 training rows: 1.806 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0049 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 417.26 
     L2 = 563.86 
     rmse = 1.06 
     Pseudo-Rsq = 0.9532
    p-val for shapiro-wilk test of normality of residuals: 0.0124 
    p-val for zero-mean noise: 0.98461 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.320   ESS bulk =     10   ESS tail =     83
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model informed is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.05519 
    split R-hat for f(x), largest of 50 training rows: 1.985 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0032 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 286.99 
     L2 = 261 
     rmse = 0.72 
     Pseudo-Rsq = 0.9783
    p-val for shapiro-wilk test of normality of residuals: 0.55206 
    p-val for zero-mean noise: 0.9939 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 x100
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.173   ESS bulk =     16   ESS tail =    173
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model sparse is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 100 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.267 
    avg sigsq estimate after burn-in: 1.04388 
    split R-hat for f(x), largest of 50 training rows: 1.902 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0023 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 295.59 
     L2 = 272.99 
     rmse = 0.74 
     Pseudo-Rsq = 0.9774
    p-val for shapiro-wilk test of normality of residuals: 0.61453 
    p-val for zero-mean noise: 0.9675 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_u for y (500 observations), as R's:
      L1_err = 621.8223   L2_err = 1233.375   rmse = 1.570589   PseudoRsq = 0.8946511
    RMSE, uninformed: 1.5705892

{p 8 12 2}{cmd:. estimates restore informed}{p_end}
{p 8 12 2}{cmd:. predict yhat_i}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_i}{p_end}
{p 8 12 2}{cmd:. display "RMSE, informed: " %9.7f r(rmse)}{p_end}

    Errors of yhat_i for y (500 observations), as R's:
      L1_err = 495.7605   L2_err = 778.081   rmse = 1.247462   PseudoRsq = 0.9335401
    RMSE, informed: 1.2474622


{pstd}
Both models turn off the sparse prior ({cmd:nosparse}), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with {cmd:sparse} the weights
are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given
as above are then their prior means:{p_end}

{p 8 12 2}{cmd:. estimates restore sparse}{p_end}
{p 8 12 2}{cmd:. predict yhat_s}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_s}{p_end}
{p 8 12 2}{cmd:. display "RMSE, sparse prior: " %9.7f r(rmse)}{p_end}

    Errors of yhat_s for y (500 observations), as R's:
      L1_err = 499.5404   L2_err = 756.9413   rmse = 1.230399   PseudoRsq = 0.9353458
    RMSE, sparse prior: 1.2303994


{pstd}
The posterior means of the weights (R's {cmd:bart_machine_sparse$fit$split_probs}), the second column of the matrix of {cmd:get_var_props_over_chain} with the
option {cmd:splitprobs}, single out the five predictors that matter:{p_end}

{p 8 12 2}{cmd:. quietly get_var_props_over_chain, splitprobs}{p_end}
{p 8 12 2}{cmd:. matrix W = r(importance)}{p_end}
{p 8 12 2}{cmd:. svmat double W, names(w)}{p_end}
{p 8 12 2}{cmd:. generate feature = "x" + string(_n) if _n <= 100}{p_end}
{p 8 12 2}{cmd:. gsort -w2}{p_end}
{p 8 12 2}{cmd:. list feature w2 in 1/7}{p_end}

                feature            w2
       1.            x1     0.2836571
       2.            x2     0.2531532
       3.            x4     0.1580857
       4.            x3     0.1422523
       5.            x5    0.08946354
       6.           x14   0.007257924
       7.            x7   0.007052155


{pstd}
By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
column. With {cmd:factor_orders(30)}, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).{p_end}

{pstd}
In our experiments the sparse prior lowered the RMSE by a third when 5 of 200 predictors matter, and did no harm when all do. A split on an indicator
separates one level of a factor from all others, which is slow when there are many levels that behave alike; in simulations with 200 levels
{cmd:factor_orders(30)} lowered the RMSE by about 40%.{p_end}

{pstd}
{bf:Interaction effect detection.} Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models (of 20 trees, with
{helpb investigate_var_importance##interaction_investigator:interaction_investigator}), they show which interactions the model uses. On the Friedman function with 10 covariates
(500 observations, drawn by R with {cmd:set.seed(12)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store fr10}{p_end}
{p 8 12 2}{cmd:. interaction_investigator, num_replicates(25) num_trees(20) nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph interaction_investigator, num_var_plot(10)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model fr10 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Interaction counts: mean over the models (r(sd): their standard deviation)
    (the matrix of 10 x 10 means is not shown here; the graph shows the largest)


{pstd}
The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). Which of these
interactions are {it:significant} is not addressed here.{p_end}

{pstd}
Damien, Dellaportas, Polson and Stephens (2013) first considered two variables to interact if both appeared in a tree; here they must appear on one
downward path. A variable may interact with itself, for instance when the trees fit a linear effect.{p_end}

{pstd}
{bf:Interaction constraints.} {cmd:interaction_constraints()} restricts which predictors may interact: groups of predictors, separated by commas. Below splits on predictors of the
groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A group of one
predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare with the
default model on 1,000 test observations:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store constrained}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore fr10}{p_end}
{p 8 12 2}{cmd:. predict yhat_d}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_d}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.7f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.115   ESS bulk =     26   ESS tail =    360
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model constrained is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    number of specified covariate interactivity constraints = 4.
    training data size: n = 500 and p = 10
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.0696 
    split R-hat for f(x), largest of 50 training rows: 1.919 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.0016 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 327.11 
     L2 = 330.63 
     rmse = 0.81 
     Pseudo-Rsq = 0.9724
    p-val for shapiro-wilk test of normality of residuals: 0.50813 
    p-val for zero-mean noise: 0.94309 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_d for y (1000 observations), as R's:
      L1_err = 960.7154   L2_err = 1484.468   rmse = 1.218388   PseudoRsq = 0.9399702
    RMSE, default: 1.2183876

{p 8 12 2}{cmd:. estimates restore constrained}{p_end}
{p 8 12 2}{cmd:. predict yhat_c}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_c}{p_end}
{p 8 12 2}{cmd:. display "RMSE, constrained: " %9.7f r(rmse)}{p_end}

    Errors of yhat_c for y (1000 observations), as R's:
      L1_err = 937.6766   L2_err = 1396.516   rmse = 1.181743   PseudoRsq = 0.9435269
    RMSE, constrained: 1.1817426


{pstd}
The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.{p_end}

{pstd}
A predictor may appear in several groups, and a factor stands for all of its indicators. A group for every predictor alone gives a generalized
additive model, ∑ⱼ fⱼ(xⱼ).{p_end}

{pstd}
{bf:Split values from a grid.} By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With {cmd:num_cuts()} it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with {cmd:set.seed(2)}):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1 x2 x3, seed(2) num_chains(4) threads(`threads') name(heavy) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store heavy}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1 x2 x3, num_cuts(100) seed(2) num_chains(4) threads(`threads') name(grid) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store grid}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/heavy_tailed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. estimates restore heavy}{p_end}
{p 8 12 2}{cmd:. predict yhat_h}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_h}{p_end}
{p 8 12 2}{cmd:. display "RMSE, default: " %9.5f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.452   ESS bulk =      8   ESS tail =     42
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model heavy is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 300 and p = 3 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.21417 
    split R-hat for f(x), largest of 50 training rows: 2.000 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.000054 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 184.45 
     L2 = 186.77 
     rmse = 0.79 
     Pseudo-Rsq = 0.9995
    p-val for shapiro-wilk test of normality of residuals: 0.21174 
    p-val for zero-mean noise: 0.99367 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      300
    Response: y
    Predictors: x1 x2 x3
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.061   ESS bulk =     62   ESS tail =    337
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model grid is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    Split point grid ON: 100 evenly spaced cuts per predictor
    training data size: n = 300 and p = 3 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 0.944 
    avg sigsq estimate after burn-in: 1.54963 
    split R-hat for f(x), largest of 50 training rows: 1.647 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.000026 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 261.07 
     L2 = 350.19 
     rmse = 1.08 
     Pseudo-Rsq = 0.999
    p-val for shapiro-wilk test of normality of residuals: 0.48637 
    p-val for zero-mean noise: 0.97965 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Errors of yhat_h for y (1000 observations), as R's:
      L1_err = 6155.54   L2_err = 1786010   rmse = 42.26121   PseudoRsq = 0.5398572
    RMSE, default: 42.26121

{p 8 12 2}{cmd:. estimates restore grid}{p_end}
{p 8 12 2}{cmd:. predict yhat_g}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_g}{p_end}
{p 8 12 2}{cmd:. display "RMSE, grid of 100 cuts: " %9.5f r(rmse)}{p_end}

    Errors of yhat_g for y (1000 observations), as R's:
      L1_err = 3672.51   L2_err = 1321460   rmse = 36.35189   PseudoRsq = 0.6595426
    RMSE, grid of 100 cuts: 36.35189


{pstd}
Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
4% {it:higher} with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.{p_end}

{pstd}
The grid lowered the average RMSE of these 20 data sets by 23%. Many other implementations of BART use such a grid, usually with 100 cuts. It has few
cuts where the values are dense and many among the extreme values.{p_end}

{title:Extensions of the model}

{pstd}
This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.{p_end}

{pstd}
{bf:A linear part and random intercepts.} The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan: Y = Xₗᵢₙβ + b_g +
f(x) + ε, with β ~ N(0, I) on standardized covariates, b_g ~ N(0, τ²) and a half-Cauchy prior on τ. This prior is new in version 2.4.0. The inverse
gamma prior of τ² that version 2.3.0 had kept τ² too large: in simulations with 20 groups its 95% interval held the true value in about 78% of the
data sets, now in 92 to 97%. With many small groups that differ little τ² mixes slowly, so look at its effective sample size
({helpb bart_machine_convergence} reports it) before you use its interval.{p_end}

{pstd}
Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in {cmd:linear_covariates()} and {cmd:random_intercepts()}
are then not predictors of the trees, which keeps β identified. Predictions, credible and prediction intervals include both parts; a group that is not
in the training data gets the intercept 0, and its prediction interval the extra variance τ². Here {cmd:x1} is linear and {cmd:g} has eight groups (300 rows
drawn by R with {cmd:set.seed(1)}; {cmd:get_linear_part} gives the draws of both parts):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/random_intercepts.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2 g, linear_covariates(x1) random_intercepts(g) seed(1) num_chains(1) threads(`threads') name(mixed) nolog}{p_end}
{p 8 12 2}{cmd:. get_linear_part using linear_part, replace}{p_end}
{p 8 12 2}{cmd:. import delimited using linear_part.csv, clear}{p_end}
{p 8 12 2}{cmd:. sort beta_x1}{p_end}
{p 8 12 2}{cmd:. display "0.025 quantile: " %8.6f beta_x1[25] + 0.975 * (beta_x1[26] - beta_x1[25])}{p_end}
{p 8 12 2}{cmd:. display "median:         " %8.6f (beta_x1[500] + beta_x1[501]) / 2}{p_end}
{p 8 12 2}{cmd:. display "0.975 quantile: " %8.6f beta_x1[975] + 0.025 * (beta_x1[976] - beta_x1[975])}{p_end}

    1000 draws written to linear_part.csv: read them with import delimited
    0.025 quantile: 2.822310
    median:         2.975146
    0.975 quantile: 3.119302

{p 8 12 2}{cmd:. foreach g in a b c d e f g h {c -(}}{p_end}
{p 8 12 2}{cmd:    summarize intercept_`g', meanonly}{p_end}
{p 8 12 2}{cmd:    local mean_`g' = r(mean)}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/random_intercepts_groups.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate estimate = .}{p_end}
{p 8 12 2}{cmd:. foreach g in a b c d e f g h {c -(}}{p_end}
{p 8 12 2}{cmd:    replace estimate = `mean_`g'' if g == "`g'"}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. quietly correlate intercept estimate}{p_end}
{p 8 12 2}{cmd:. display "correlation: " %5.3f r(rho)}{p_end}

    correlation: 1.000


{pstd}
The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.{p_end}

{pstd}
{bf:Censored responses.} For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
{cmd:censored()}; {cmd:y_upper()} instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/censored.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2, censored(censored) seed(2) num_chains(1) threads(`threads') name(aft) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store aft}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2, seed(2) num_chains(1) threads(`threads') name(naive) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store naive}{p_end}
{p 8 12 2}{cmd:. clear}{p_end}
{p 8 12 2}{cmd:. set obs 3}{p_end}
{p 8 12 2}{cmd:. generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))}{p_end}
{p 8 12 2}{cmd:. generate x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. predict naive}{p_end}
{p 8 12 2}{cmd:. estimates restore aft}{p_end}
{p 8 12 2}{cmd:. predict aft}{p_end}
{p 8 12 2}{cmd:. list x1 aft naive}{p_end}

                     x1           aft         naive
       1.           0.1      1.112752      1.115232
       2.           0.5      2.027119      1.845678
       3.           0.9      2.802039      2.289382


{pstd}
{cmd:bart_machine_aft_survival} gives the survival curves of such a model with the summaries of {it:Survival times}. In every posterior draw the log-time is
normal with the draw's mean f(x) and standard deviation σ, so S(t | x) is the mean over the draws of 1 - Φ((log t - f(x))/σ), the median survival time
of a draw is exp(f(x)), and the restricted mean survival time is the area under S (computed by the trapezoid rule on the given times). The
probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine_aft_survival in 1/3, times(5 10 20 40) generate(c)}{p_end}
{p 8 12 2}{cmd:. list c_s1 c_s2 c_s3 c_s4}{p_end}

                   c_s1          c_s2          c_s3          c_s4
       1.    0.05815443  9.668657e-05  4.088067e-09  2.559797e-14
       2.     0.9067977     0.1916412   0.001189384  1.492853e-07
       3.     0.9998766     0.9396625     0.2731951   0.003163148


{pstd}
and the median survival times with their intervals:{p_end}

{p 8 12 2}{cmd:. list c_median_estimate c_median_lower c_median_upper}{p_end}

           c_median_estimate  c_median_lower  c_median_upper
       1.           3.049146        2.490416        3.664041
       2.           7.581713        6.354699        9.220342
       3.           16.44146        13.34814        20.54774


{pstd}
The true median survival times are exp(1.2) = 3.3, exp(2) = 7.4 and exp(2.8) = 16.4.{p_end}

{pstd}
For survival times, {it:Survival times} below models the hazard in discrete time instead.{p_end}

{pstd}
{bf:Heteroskedastic BART.} With {cmd:heteroskedastic} the noise variance depends on x: s²(x) is the prior estimate of σ² times the product of the leaf values of a second forest of
{cmd:num_variance_trees()} trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the variance forest of stochtree. The mean
forest's leaf updates and Metropolis-Hastings ratios then weight each row by 1/s²(x), and the variance forest is updated in the same iteration from
the squared residuals, on the logarithmic scale. {cmd:variance_prior_sd()} sets how much the noise may vary a priori. Prediction intervals use the s²(x)
of each row, and {cmd:predict, sddraws} gives the posterior of s(x). The mean of its draws at three new rows:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/heteroskedastic.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2, heteroskedastic seed(4) num_chains(1) threads(`threads') name(noisy) nolog}{p_end}
{p 8 12 2}{cmd:. clear}{p_end}
{p 8 12 2}{cmd:. set obs 3}{p_end}
{p 8 12 2}{cmd:. generate x1 = 0.5}{p_end}
{p 8 12 2}{cmd:. generate x2 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))}{p_end}
{p 8 12 2}{cmd:. predict sd_hat, sd}{p_end}
{p 8 12 2}{cmd:. list x2 sd_hat}{p_end}

                     x2        sd_hat
       1.           0.1     0.1622055
       2.           0.5     0.6026587
       3.           0.9      0.957398


{pstd}
and the prediction intervals there:{p_end}

{p 8 12 2}{cmd:. predict pi_lower pi_upper, prediction}{p_end}
{p 8 12 2}{cmd:. list x2 pi_lower pi_upper}{p_end}

                     x2      pi_lower      pi_upper
       1.           0.1       1.49797      2.729034
       2.           0.5     0.8257021      3.446623
       3.           0.9     0.1602323      4.132669


{pstd}
The true standard deviations are 0.2, 0.6 and 1.0. The printed summary of such a model gives the smallest, the largest and the median of these
estimates over the training rows in place of an average σ²; the noise of any row is what {cmd:predict, sddraws} gives.{p_end}

{pstd}
When the noise grows with a predictor, a model with one σ² is wrong in two ways. Its prediction intervals have one width everywhere, too wide where
the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the mean
is linear, 5x₁ + 3x₂, and the standard deviation is 0.05 + 2.5x₁², growing with x₁; x₃ is noise:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/growing_noise_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2 x3, heteroskedastic seed(6) num_chains(1) threads(`threads') name(het) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store het}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store plain}{p_end}

{pstd}
The residual plot of the model with one σ² shows the problem at once: the residuals fan out as the fitted values grow, which they would not if the
noise had one variance.{p_end}

{p 8 12 2}{cmd:. quietly check_assumption homoskedasticity, tests(white) name(heteroskedastic_residuals) threads(`threads') nolog}{p_end}

{pstd}
The spread of the residuals grows with the fitted values, the sign that {cmd:heteroskedastic} is needed. On new data, the heteroskedastic model estimates
the mean better, since it weights each row by 1/s²(x) (the error is that of the posterior mean against the true mean, which a simulation knows):{p_end}

{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/growing_noise_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate f = 5 * x1 + 3 * x2}{p_end}
{p 8 12 2}{cmd:. foreach model in plain het {c -(}}{p_end}
{p 8 12 2}{cmd:    estimates restore `model'}{p_end}
{p 8 12 2}{cmd:    predict yhat_`model'}{p_end}
{p 8 12 2}{cmd:    predict lower_`model' upper_`model', prediction}{p_end}
{p 8 12 2}{cmd:    quietly bart_predict_for_test_data f yhat_`model'}{p_end}
{p 8 12 2}{cmd:    display "`model': error of the mean " %5.3f r(rmse)}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}

    plain: error of the mean 0.504
    het: error of the mean 0.302


{pstd}
and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one σ² hold all of them where the
noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard deviations):{p_end}

{p 8 12 2}{cmd:. generate s = 0.05 + 2.5 * x1^2}{p_end}
{p 8 12 2}{cmd:. sort s}{p_end}
{p 8 12 2}{cmd:. generate third = cond(_n <= 667, 1, cond(_n <= 1333, 2, 3))}{p_end}
{p 8 12 2}{cmd:. foreach model in plain het {c -(}}{p_end}
{p 8 12 2}{cmd:    generate inside_`model' = lower_`model' <= y & y <= upper_`model'}{p_end}
{p 8 12 2}{cmd:    foreach t in 1 2 3 {c -(}}{p_end}
{p 8 12 2}{cmd:        quietly summarize inside_`model' if third == `t'}{p_end}
{p 8 12 2}{cmd:        display "`model', third `t' of the noise: " %5.3f r(mean)}{p_end}
{p 8 12 2}{cmd:    {c )-}}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}

    plain, third 1 of the noise: 1.000
    plain, third 2 of the noise: 0.992
    plain, third 3 of the noise: 0.711
    het, third 1 of the noise: 0.946
    het, third 2 of the noise: 0.973
    het, third 3 of the noise: 0.906


{pstd}
{bf:The tests on these data.} The three tests of {cmd:check_assumption homoskedasticity} are described, with their error rates, in {it:Constant variance}. On
the data of the example, all three reject constant variance, the BART test with the smallest p-value that 50 permutations allow:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. estimates restore plain}{p_end}
{p 8 12 2}{cmd:. check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog}{p_end}

    Tests of constant variance of the noise
      breusch_pagan                  statistic =    98.6987   p-value = 0.0000   df = 3
      white                          statistic =    74.8544   p-value = 0.0000   df = 2
      bart                           statistic =     0.5242   p-value = 0.0196


{pstd}
and with the same predictors and constant noise none does:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine y_flat x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain_flat) nolog}{p_end}
{p 8 12 2}{cmd:. check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog}{p_end}

    Tests of constant variance of the noise
      breusch_pagan                  statistic =     1.1065   p-value = 0.7755   df = 3
      white                          statistic =     2.0115   p-value = 0.3658   df = 2
      bart                           statistic =     0.1662   p-value = 0.5098


{pstd}
{bf:Transforming the response.} For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of log y. If the
effects and the noise are multiplicative, y = exp(f(x) + ε) with ε ~ N(0, σ²), the logarithm makes the noise constant and often the mean simpler,
which the variance forest cannot do. With {cmd:response_transform(log)} the model is fitted to log y and predicts on the scale of y:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine y_mult x1 x2 x3, response_transform(log) seed(8) num_chains(1) threads(`threads') name(of_log) nolog}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/growing_noise_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict yhat}{p_end}
{p 8 12 2}{cmd:. predict pi_lower pi_upper, prediction}{p_end}

{pstd}
{cmd:predict} gives the conditional mean of y, which is exp(f(x) + σ² / 2), averaged over the posterior draws; the exponential of a prediction of log y
would only estimate the conditional median. {cmd:k_fold_cv} takes the same option, and its errors are on the scale of y too. With {cmd:heteroskedastic} as
well, use {cmd:summarize_posterior_via(median)} in both functions (since version 2.4.0; {cmd:mode} is the third choice): the posterior mean of exp(f(x) +
s²(x) / 2) does not exist then, as the posterior of s²(x) has a heavy tail, and a few extreme draws can make their average far too large. A warning
says at how many rows they do.{p_end}

{pstd}
Two simulations compare the three models. Where the effects are multiplicative (y = exp(0.7u(x) + ε)), the model of log y had the smallest error in
all 20 data sets: an RMSE of the mean of 0.308, against 0.538 of the heteroskedastic model and 0.561 of that with one σ². Where the mean is additive
on the scale of y, it had a larger error than the heteroskedastic model in all 20: 1.582, against 1.156, and 1.248 with one σ². The 90% prediction
intervals of all three covered 89 to 90% of new responses. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default settings and
one chain, run in R on the same engine.{p_end}

{pstd}
The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one σ² in all 40 data sets.
Therefore try {cmd:heteroskedastic} first, since it keeps the scale of y; for a positive, right-skewed response fit the model of log y too, and keep the
one that predicts better out of sample, with both errors on the scale of y. For a response with zeros, {it:Responses with many zeros} has a model of its
own. With a model of log y, variable importance, interactions and covariate tests are about log y.{p_end}

{pstd}
{bf:Quantiles, errors of any shape and counts.} The models so far describe the mean of a continuous response with normal noise. Three options, in Stata since version 2.4.0, replace this part of the
model and keep the trees.{p_end}

{pstd}
{bf:Quantiles.} With {cmd:quantile(p)} the trees model the p quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric Laplace
distribution whose p quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals (Kozumi and
Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with {cmd:x1}: y = 4x₁ + (0.5 + x₁)E with E
exponential (500 rows drawn by R with {cmd:set.seed(11)}). The 0.05 and the 0.95 quantile at three new rows, each beside the true one:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/skewed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y_skew x1 x2, quantile(0.05) seed(11) num_chains(1) threads(`threads') name(q05) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store q05}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y_skew x1 x2, quantile(0.95) seed(11) num_chains(1) threads(`threads') name(q95) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store q95}{p_end}
{p 8 12 2}{cmd:. clear}{p_end}
{p 8 12 2}{cmd:. set obs 3}{p_end}
{p 8 12 2}{cmd:. generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))}{p_end}
{p 8 12 2}{cmd:. generate x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. predict q95}{p_end}
{p 8 12 2}{cmd:. generate true_q95 = 4 * x1 - (0.5 + x1) * ln(0.05)}{p_end}
{p 8 12 2}{cmd:. estimates restore q05}{p_end}
{p 8 12 2}{cmd:. predict q05}{p_end}
{p 8 12 2}{cmd:. generate true_q05 = 4 * x1 - (0.5 + x1) * ln(0.95)}{p_end}
{p 8 12 2}{cmd:. list q05 true_q05 q95 true_q95}{p_end}

                    q05      true_q05           q95      true_q95
       1.     0.4959182      0.430776      2.251205      2.197439
       2.      2.176804      2.051293      4.381152      4.995732
       3.      3.918028      3.671811      6.773928      7.794025


{pstd}
The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/skewed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict q05}{p_end}
{p 8 12 2}{cmd:. estimates restore q95}{p_end}
{p 8 12 2}{cmd:. predict q95}{p_end}
{p 8 12 2}{cmd:. generate below = y_skew < q05}{p_end}
{p 8 12 2}{cmd:. generate above = y_skew > q95}{p_end}
{p 8 12 2}{cmd:. summarize below above}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
           below |       5000      0.0868   0.2815699          0          1
        Variable |        Obs        Mean    Std. dev.       Min        Max
           above |       5000      0.0794   0.2703891          0          1


{pstd}
About 8.7% of the responses are below the lower end and 7.9% above the upper one instead of 5%, so the interval contains 83% of them, not 90%. With
500 rows, two quantiles this far out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond
it, here the upper one, is uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a
device and not a model of the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise ({cmd:calibration/quantile_bart/} in the
repository) the 95% intervals of the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so
their predictions can cross. {cmd:k_fold_cv} reports the check loss, by which settings can be compared; the default of k is 5 for these models.{p_end}

{pstd}
{bf:Errors of any shape.} If the shape of the noise is unknown but the same for all rows, {cmd:nonparametric_errors} estimates it along with the trees, as a Dirichlet-process
mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. {cmd:get_error_density} gives the estimated
density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95%
credible interval:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/skewed_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y_exp x1 x2, nonparametric_errors seed(12) num_chains(1) threads(`threads') name(any_shape) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store any_shape}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine y_exp x1 x2, seed(12) num_chains(1) threads(`threads') name(normal) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store normal}{p_end}
{p 8 12 2}{cmd:. estimates restore any_shape}{p_end}
{p 8 12 2}{cmd:. get_error_density using errors, grid(-1.5 -0.75 0 1 3) replace}{p_end}
{p 8 12 2}{cmd:. import delimited using errors.csv, clear}{p_end}
{p 8 12 2}{cmd:. generate truth = cond(grid >= -1, exp(-(grid + 1)), 0)}{p_end}
{p 8 12 2}{cmd:. list grid truth density ci_lower_bd ci_upper_bd}{p_end}

    the density of the errors at 5 points written to errors.csv: read it with import delimited
                   grid         truth       density   ci_lower_bd   ci_upper_bd
       1.          -1.5             0     0.0155681   0.005435002    0.03008499
       2.         -0.75     0.7788008     0.5938636     0.5058206     0.6905416
       3.             0     0.3678794     0.4037648     0.3084822     0.5115323
       4.             1     0.1353353     0.1261782     0.0923994     0.1587992
       5.             3    0.01831564    0.01900762    0.01116188    0.02724464


{pstd}
We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/skewed_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. foreach model in any_shape normal {c -(}}{p_end}
{p 8 12 2}{cmd:    estimates restore `model'}{p_end}
{p 8 12 2}{cmd:    predict lower_`model' upper_`model', prediction}{p_end}
{p 8 12 2}{cmd:    generate below_`model' = y_exp < lower_`model'}{p_end}
{p 8 12 2}{cmd:    generate above_`model' = y_exp > upper_`model'}{p_end}
{p 8 12 2}{cmd:. {c )-}}{p_end}
{p 8 12 2}{cmd:. summarize below_any_shape above_any_shape below_normal above_normal}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
    ow_any_shape |       5000      0.0084  0.09127489          0          1
        Variable |        Obs        Mean    Std. dev.       Min        Max
    ve_any_shape |       5000        0.02    0.140014          0          1
        Variable |        Obs        Mean    Std. dev.       Min        Max
    below_normal |       5000           0           0          0          0
        Variable |        Obs        Mean    Std. dev.       Min        Max
    above_normal |       5000      0.0464   0.2103708          0          1


{pstd}
The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at -1. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use {cmd:quantile(p)} or
{cmd:heteroskedastic} instead: the options cannot be combined.{p_end}

{pstd}
{bf:Counts.} {cmd:bart_machine_count} fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson, or with
{cmd:family(negative_binomial)} vary more, with variance μ + μ² / κ for the mean μ and a κ drawn with the trees. If the counts were made over different
times or populations, give these as {cmd:exposure()}. Here 500 counts of visits over 1 to 5 hours have the rate exp(1 + x₁) per hour and κ = 2; the
predictions are for 1, 1 and 4 hours:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/visits.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_count visits x1 x2, family(negative_binomial) exposure(hours) seed(13) num_chains(1) threads(`threads') name(visits) nolog}{p_end}
{p 8 12 2}{cmd:. clear}{p_end}
{p 8 12 2}{cmd:. set obs 3}{p_end}
{p 8 12 2}{cmd:. generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))}{p_end}
{p 8 12 2}{cmd:. generate x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. generate hours = cond(_n == 3, 4, 1)}{p_end}
{p 8 12 2}{cmd:. generate truth = hours * exp(1 + x1)}{p_end}
{p 8 12 2}{cmd:. predict y_hat, exposure(hours)}{p_end}
{p 8 12 2}{cmd:. predict ci_lower ci_upper, credible exposure(hours)}{p_end}
{p 8 12 2}{cmd:. predict pi_lower pi_upper, prediction exposure(hours)}{p_end}
{p 8 12 2}{cmd:. predict prob_zero, probzero exposure(hours)}{p_end}
{p 8 12 2}{cmd:. list truth y_hat ci_lower ci_upper pi_lower pi_upper prob_zero}{p_end}

    BART: a model of counts (negative_binomial)                     Number of obs =      500
    Forests: intensity   trees = 50   draws = 1000
                  truth         y_hat      ci_lower      ci_upper      pi_lower      pi_upper     prob_zero
       1.      3.004166       3.09896      2.165017      4.154379             0            10     0.1504816
       2.      4.481689      4.771134      3.460601      6.125865             0            15    0.08288767
       3.      26.74358      37.73748      24.27982      54.91197             4           109   0.002140021

{p 8 12 2}{cmd:. bartmachine_draws using kappa, dispersion replace}{p_end}
{p 8 12 2}{cmd:. import delimited using kappa.csv, clear}{p_end}
{p 8 12 2}{cmd:. sort dispersion}{p_end}
{p 8 12 2}{cmd:. display "0.025 quantile: " %4.2f dispersion[25] + 0.975 * (dispersion[26] - dispersion[25])}{p_end}
{p 8 12 2}{cmd:. display "median:         " %4.2f (dispersion[500] + dispersion[501]) / 2}{p_end}
{p 8 12 2}{cmd:. display "0.975 quantile: " %4.2f dispersion[975] + 0.025 * (dispersion[976] - dispersion[975])}{p_end}

    1000 draws written to kappa.csv: read them with import delimited
    0.025 quantile: 1.85
    median:         2.18
    0.975 quantile: 2.55


{pstd}
{cmd:y_hat} is the expected count at the given exposure, with its credible interval; {cmd:pi_lower} and {cmd:pi_upper} are the ends of the prediction interval of
a new count, and {cmd:prob_zero} is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of κ. {it:Calibration} above
shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too ({cmd:logit}, in {it:More than two classes}).{p_end}

{pstd}
{bf:Averaging several models.} The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's {cmd:bartMachineArr} builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and {cmd:predict_bartMachineArr} averages the predictions of the 10. {cmd:bart_machine_arr 10} builds R's 9 more, bit for bit (the names of the
10 are in {cmd:r(arr)}), and {cmd:predict, average()} averages the predictions as R does, here at the 1,000 test observations of the interaction constraints:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(arr) nolog}{p_end}
{p 8 12 2}{cmd:. bart_machine_arr 10, nolog}{p_end}
{p 8 12 2}{cmd:. local arr `r(arr)'}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict yhat_arr, average(`arr')}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data y yhat_arr}{p_end}
{p 8 12 2}{cmd:. display "RMSE of the average of the 10 models: " %9.6f r(rmse)}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model arr is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    (an array of 10 models, as R's bartMachineArr: arr arr_2 arr_3 arr_4 arr_5 arr_6 arr_7 arr_8 arr_9 arr_10; predict newvar, average(`r(arr)') averages them)
    Errors of yhat_arr for y (1000 observations), as R's:
      L1_err = 940.7044   L2_err = 1410.857   rmse = 1.187795   PseudoRsq = 0.942947
    RMSE of the average of the 10 models: 1.187795


{pstd}
The RMSE is lower than the 1.218 of the single model, at ten times the cost.{p_end}

{title:Saving and reproducing}

{pstd}
This section saves a model and reads it back, also in another language, and gets the same results again.{p_end}

{pstd}
{bf:Model persistence across sessions and languages.} A model is written to a file ({helpb bart_machine_save}) in the engine's own format, which the packages for every language read
alike: R reads it with {cmd:bart_machine_load()}, and a model built here predicts the same in R, Python or Julia.
{helpb bart_machine_save##bart_machine_load:bart_machine_load} loads a model and makes it the current one. The training data are not in the file; {cmd:bart_machine_save}
writes the classes and the roles of the variables in a JSON file beside it. R's example fits {cmd:bartMachine(X, y, seed = 1)} to the Friedman data above
and saves it; the file written here is R's, byte for byte, so it has R's size, and the model loaded from it predicts R's numbers:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(demo) nolog}{p_end}
{p 8 12 2}{cmd:. predict yhat_fit in 1/4}{p_end}
{p 8 12 2}{cmd:. local model "bart_demo.bart"}{p_end}
{p 8 12 2}{cmd:. bart_machine_save using "`model'", replace}{p_end}
{p 8 12 2}{cmd:. bartmachine_drop demo}{p_end}
{p 8 12 2}{cmd:. bart_machine_load using "`model'", name(demo)}{p_end}
{p 8 12 2}{cmd:. predict yhat_demo in 1/4}{p_end}
{p 8 12 2}{cmd:. list yhat_demo in 1/4}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model demo is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    model saved in bart_demo.bart, with the classes and the roles of the variables in bart_demo.bart.json
    dropped: demo
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 0
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model demo is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = unknown (loaded from a model file) and p = 10 
    built on 4 chains, 50 trees, 1000 post. samples 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x): NA (a loaded model has no training data) 
    sampling error of the mean prediction: NA (a loaded model has no training data) 
    
    no in-sample information available (a model file does not keep it)
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
              yhat_demo
       1.      11.79345
       2.          22.8
       3.      17.37107
       4.      4.943553

{p 8 12 2}{cmd:. checksum "`model'"}{p_end}
{p 8 12 2}{cmd:. display "size of the file: " %8.5f r(filelen) / 1e6 " MB"}{p_end}
{p 8 12 2}{cmd:. count if yhat_demo != yhat_fit in 1/4}{p_end}

    size of the file: 1.29143 MB
      0


{pstd}
The commands that fit models again ({cmd:k_fold_cv}, {cmd:cov_importance_test}, ...) take the data in memory, so they work with a model that was loaded, given
the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not have is the record of its sampler (the
burn-in and the acceptance of the proposals).{p_end}

{pstd}
{bf:Backwards compatibility.} Models of R's package from before version 2.0 were Java objects, which no current version can read. They can be converted without fitting them again.
Export the model in version 1.4.5 of R's package, the last one with the Java engine. Then import the file in the current version for R, and save it as
a model file, which {cmd:bart_machine_load} reads here:{p_end}

    # in an R library with bartMachine 1.4.5 (needs Java)
    bart_machine <- readRDS("old_model.rds")
    bart_machine_export(bart_machine, "portable.rds")
    
    # in the current bartMachine for R (no Java)
    bart_machine_save(bart_machine_import("portable.rds"), "old_model.bart")

{pstd}
For a regression and a classification model with a factor and missing values, the predictions, probabilities and credible intervals after the
conversion were exactly those of version 1.4.5. The model must have been built with {cmd:serialize = TRUE}; otherwise its trees were never in the saved
file, and it has to be rebuilt. Version 1.4.5 also reads the models saved by versions 1.3.4 to 1.4.4. It needs Java 21 or later, and is on GitHub, not
on CRAN: {cmd:remotes::install_github("kapelner/bartMachine", ref = "v1.4.5", subdir = "bartMachine")}.{p_end}

{pstd}
{bf:Reproducibility.} {cmd:seed()} makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started from
the seed, so that with {cmd:num_chains()} a seeded model is the same for any number of threads, and on every platform:{p_end}

{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_four}{p_end}
{p 8 12 2}{cmd:. bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog}{p_end}
{p 8 12 2}{cmd:. predict p_one}{p_end}
{p 8 12 2}{cmd:. count if p_four != p_one}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model four is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 250
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model one is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = 500 and p = 10 
    built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 
    
    sigsq est for y beforehand: 5.488 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x), largest of 50 training rows: 1.723 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
    sampling error of the mean prediction: 0.002 of the variance of y (4 chains) 
    
    in-sample statistics:
     L1 = 326.83 
     L2 = 322.38 
     rmse = 0.8 
     Pseudo-Rsq = 0.9731
    p-val for shapiro-wilk test of normality of residuals: 0.73737 
    p-val for zero-mean noise: 0.9665 
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
      0


{pstd}
The seed also decides every random step of the commands that use it: the folds of {cmd:k_fold_cv}, the permutations of {cmd:cov_importance_test} and
{cmd:var_selection_by_permute}, and the models of {cmd:investigate_var_importance} and {cmd:interaction_investigator}. Calling one of them twice gives the same
result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.{p_end}


{pstd}
Without a number of chains a model has a chain per thread, so a seeded result is then reproducible for a given number of threads but differs between
numbers of threads. Results for a given seed can differ between versions, as some changed how random numbers are drawn; since version 2.2.0 a model
with a given seed is the same on every platform.{p_end}

{marker classification}{...}
{title:Features for classification}

{pstd}
The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are {cmd:Pima.te} of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette (by their SHA-256).{p_end}

{pstd}
A model for classification has the same settings except q and ν, as there is no σ². With {cmd:classification}, a response of two values makes a
classification model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor:
{cmd:encode} gives "No" the code 1, which {cmd:positive(1)} names. For classification, R's {cmd:bartMachineCV} chooses the hyperparameters by the out-of-fold
Brier score (the mean squared difference between the predicted probability and the 0/1 outcome; {cmd:loss_function(brier)}), over m ∈ {c -(}50, 200{c )-}. Since
bartMachine 2.3.0 a model for classification draws k ({cmd:sample_k}); its draws are more autocorrelated, so such a model keeps 1,500 posterior samples by
default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only k = 2, the start of every chain; the
models of the folds have four chains here:{p_end}

{p 8 12 2}{cmd:. capture mkdir "`data'/downloaded"}{p_end}
{p 8 12 2}{cmd:. capture confirm file "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv" "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. checksum "`data'/downloaded/Pima.te.csv"}{p_end}
{p 8 12 2}{cmd:. assert r(filelen) == 10808 & r(checksum) == 100676406}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/Pima.te.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames}{p_end}
{p 8 12 2}{cmd:. encode type, generate(diabetes)}{p_end}
{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) num_chains(4) threads(`threads') nolog}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_cvs(2) num_trees_cvs(50 200) loss_function(brier) nolog}{p_end}
{p 8 12 2}{cmd:. local best `r(best_options)'}{p_end}
{p 8 12 2}{cmd:. display "the winner: `best'"}{p_end}
{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) threads(4) name(pima) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model bartmachine is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 4 chains, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       213.000        10.000        0.045
    actual Yes       39.000        70.000        0.358
    use errors        0.155         0.125        0.148
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    Cross-validation: 2 points of the grid, loss: brier
        1  k(2) num_trees(50)                       0.1579962
        2  k(2) num_trees(200)                      0.1577152  <- smallest
    the winner: k(2) num_trees(200)
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 200   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.015   ESS bulk =    127   ESS tail =    347
    Model pima is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
    training data size: n = 332 and p = 7 
    built in 0.2 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       209.000        14.000        0.063
    actual Yes       38.000        71.000        0.349
    use errors        0.154         0.165        0.157
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.{p_end}

{pstd}
R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. {cmd:bart_predict_for_test_data} makes the same counts of other predictions (the out-of-fold ones below):{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. bart_machine}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 200   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.015   ESS bulk =    127   ESS tail =    347
    Model pima is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
    training data size: n = 332 and p = 7 
    built in 0.2 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       209.000        14.000        0.063
    actual Yes       38.000        71.000        0.349
    use errors        0.154         0.165        0.157
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings ({cmd:bartMachine(X, y, prob_rule_class = 0.7, seed = 1)}); the
threshold does not change the model, only its labels ({cmd:prob_rule_class(0.7)}):{p_end}

{p 8 12 2}{cmd:. bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog}{p_end}
{p 8 12 2}{cmd:. estimates store pima07}{p_end}
{p 8 12 2}{cmd:. bart_machine, prob_rule_class(0.7)}{p_end}

    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model pima07 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       213.000        10.000        0.045
    actual Yes       39.000        70.000        0.358
    use errors        0.155         0.125        0.148
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
    
    Bayesian additive regression trees: classification        Number of obs =      332
    Probability modelled: diabetes = 1
    Predictors: npreg glu bp skin bmi ped age
    Trees = 50   draws = 1500   chains = 4   burn-in = 250
    Convergence (number of leaves):  R-hat =  1.065   ESS bulk =     59   ESS tail =    142
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model pima07 is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for classification
    
    k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
    training data size: n = 332 and p = 7 
    built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 
    
    split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
    sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)
    
    confusion matrix:
    
               predicted No predicted Yes model errors
    actual No       176.000        47.000        0.211
    actual Yes       12.000        97.000        0.110
    use errors        0.064         0.326        0.178
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()


{pstd}
This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:{p_end}

{p 8 12 2}{cmd:. estimates restore pima07}{p_end}
{p 8 12 2}{cmd:. k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog}{p_end}
{p 8 12 2}{cmd:. bart_predict_for_test_data diabetes oofp1, classification positive(1)}{p_end}
{p 8 12 2}{cmd:. matrix list r(counts)}{p_end}

    Cross-validation: 1 point of the grid, loss: brier
        1  (the options of the model)               0.148596
    Errors of the probabilities oofp1 of diabetes == 1 (332 observations), as R's:
      actual by predicted (that class first): 197 26 / 49 60
      misclassification_error = 0.2259036   brier_score = 0.148596   log_loss = 0.4595751
                 positive       other
    positive     197.0000     26.0000
       other      49.0000     60.0000

{p 8 12 2}{cmd:. display "brier_score = " %9.7f r(brier_score)}{p_end}
{p 8 12 2}{cmd:. display "log_loss = " %9.7f r(log_loss)}{p_end}

    brier_score = 0.1485960
    log_loss = 0.4595751


{pstd}
Probabilities of "No" and class labels:{p_end}

{p 8 12 2}{cmd:. estimates restore pima}{p_end}
{p 8 12 2}{cmd:. predict pr in 1/2}{p_end}
{p 8 12 2}{cmd:. predict c in 1/2, class}{p_end}
{p 8 12 2}{cmd:. label values c diabetes}{p_end}
{p 8 12 2}{cmd:. list pr c in 1/2}{p_end}

                     pr             c
       1.     0.3634896           Yes
       2.     0.9020857            No


{pstd}
In the permutation tests of {it:Does a variable matter?}, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a {it:lower or equal} error. For {cmd:age}:{p_end}

{p 8 12 2}{cmd:. cov_importance_test age, nolog}{p_end}
{p 8 12 2}{cmd:. bartmachine_graph cov_importance_test}{p_end}

    Permutation test of age
      share misclassified of the model: 0.1566
      permutations: 100    p-value: 0.0792


{pstd}
Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in {cmd:age}, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:{p_end}

{p 8 12 2}{cmd:. pd_plot glu}{p_end}

    Partial dependence on glu: posterior mean and 95% credible interval
                    value        mean       lower       upper
          v1      81.0000      1.3529      0.8501      1.9368
          v2      85.2000      1.2722      0.8581      1.7276
          v3      93.0000      1.2240      0.8313      1.6538
          v4     100.0000      1.1563      0.7758      1.5877
          v5     105.4000      0.9060      0.5343      1.2884
          v6     112.0000      0.7665      0.3830      1.1602
          v7     121.6000      0.7333      0.3635      1.1600
          v8     129.0000      0.5423      0.1415      0.9858
          v9     146.0000      0.2690     -0.1585      0.7365
         v10     169.9000     -0.5974     -1.2047     -0.0071
         v11     180.0000     -0.7580     -1.3948     -0.2114


{pstd}
Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:{p_end}

{p 8 12 2}{cmd:. predict lo hi in 1/2, credible}{p_end}
{p 8 12 2}{cmd:. list lo hi in 1/2}{p_end}

                     lo            hi
       1.     0.1062716     0.6966924
       2.     0.6980883      0.989874


{pstd}
Whether the probabilities mean what they say is checked by {helpb check_calibration} (see {it:Calibration} above). For classification
it compares the predicted probability of the target level with its observed share:{p_end}

{p 8 12 2}{cmd:. check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog}{p_end}

      level     test statistic df   p_value   n
    1    No location 0.1536027 NA 0.8779230 332
    2    No   spread 0.8364503 NA 0.4029016 332


{pstd}
{cmd:location} compares the number of subjects with "No" with the sum of their probabilities, and {cmd:spread} is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.{p_end}

{pstd}
The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.{p_end}

{pstd}
{bf:More about these models.} The log loss or the misclassification rate can choose the hyperparameters instead of the Brier score ({cmd:loss_function}).
The misclassification rate ignores how good the predicted probabilities are and, rounded to three decimals, often ties across the grid. With a fixed k
the grid for k is {c -(}0.5, 1, 2{c )-}: a smaller k shrinks the probabilities less toward the middle, and in our benchmarks this grid lowered the Brier score
on held-out data by up to 16%. Before the threshold was raised, 34.9% of the true "Yes" were predicted as "No"; with 0.7 it is 11.0%.{p_end}

{pstd}
{bf:More than two classes.} A response with K > 2 classes gives a multiclass model, chosen by {cmd:multiclass_method()}. {cmd:sequential} fits K-1 probit models: in the order of
{cmd:class_order()} (by default that of the classes), model k is fit to the records of classes k, …, K and gives qₖ(x) = P(Y = k | Y ≥ k, x), so that P(Y
= k | x) = qₖ(x) ∏_(j<k) (1 - qⱼ(x)). The models have independent posteriors, so every combination of their draws is a posterior draw of the class
probabilities. {cmd:probit_independent} (the default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities Wₖ ~
N(Gₖ(x), 1), one sum of trees per class and no reference class, and {cmd:probit} the multinomial probit with K-1 correlated utilities relative to
{cmd:reference_class()} and their covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of
McCulloch, Polson and Rossi (2000), which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so
the Gibbs sampler draws from the exact posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and
credible intervals two ends per row and class.{p_end}

{pstd}
The example is the {cmd:iris} data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/iris_test.csv", clear}{p_end}
{p 8 12 2}{cmd:. encode species, generate(class)}{p_end}
{p 8 12 2}{cmd:. quietly save iris_test, replace}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/iris_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. encode species, generate(class)}{p_end}
{p 8 12 2}{cmd:. local measures sepallength sepalwidth petallength petalwidth}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine class `measures', classification multiclass_method(sequential) seed(1) num_chains(1) threads(`threads') name(sequential) nolog}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. use iris_test, clear}{p_end}
{p 8 12 2}{cmd:. predict setosa versicolor virginica, pr}{p_end}
{p 8 12 2}{cmd:. list setosa versicolor virginica if _n == 1 | _n == 20 | _n == 40}{p_end}

                 setosa    versicolor     virginica
       1.       0.96548    0.03257353    0.00194649
      20.    0.02649719     0.9073481    0.06615471
      40.   0.007392499     0.1126531     0.8799544


{pstd}
and the share of misclassified test rows, the multiclass Brier score and the log loss:{p_end}

{p 8 12 2}{cmd:. quietly bart_predict_for_test_data class}{p_end}
{p 8 12 2}{cmd:. display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

    misclassified 0.040   Brier score 0.065   log loss 0.158


{pstd}
With {cmd:probit_independent} the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with {cmd:probit} 0.040, 0.058 and
0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are
practically equally accurate. On most of the real data one of the two probit methods is the best of the three; {cmd:sequential} is on {cmd:iris} and
{cmd:wine_red}, by little. The fit of {cmd:sequential} also depends on the order of the classes: in the study, reversing the order changed the probabilities
on average about as much as moving the reference class of {cmd:probit} did, by 0.05 at most. {cmd:sequential} is the fastest and {cmd:probit_independent} the
slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless
{cmd:probit_independent}, which treats all classes alike; {cmd:sequential} suits classes with a natural order (such as ordered categories) and large problems
where time matters, and {cmd:probit} a few classes whose alternatives may be correlated.{p_end}

{pstd}
A fourth method, {cmd:logit}, is multinomial logistic regression with log-linear trees (Murray 2021): P(Y = k | x) = fₖ(x) / ∑ₗ fₗ(x), with a sum of trees
for the logarithm of each fₖ. It treats all classes alike and needs no integration. On the same split:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine class `measures', classification multiclass_method(logit) seed(1) num_chains(1) threads(`threads') name(logit) nolog}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. use iris_test, clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_predict_for_test_data class}{p_end}
{p 8 12 2}{cmd:. display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)}{p_end}
{p 8 12 2}{cmd:. restore}{p_end}

    misclassified 0.040   Brier score 0.059   log loss 0.135


{pstd}
In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.{p_end}

{pstd}
The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, k and α by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate test
compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report R̂ and the effective sample size of
the number of leaves of every forest and of every class probability at the rows they check.{p_end}

{pstd}
The grid, with k, the number of trees, the Brier score and the log loss, the best setting first:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine_cv class `measures', classification num_trees_cvs(20 50) k_cvs(1 2) k_folds(3) seed(1) num_chains(1) threads(`threads') name(cv_iris) nolog}{p_end}
{p 8 12 2}{cmd:. matrix S = e(cv_stats)}{p_end}
{p 8 12 2}{cmd:. matrix list S, format(%6.3f)}{p_end}

                        k   num_trees       alpha  brier_score    log_loss  misclassification_error   oos_error  percent_diff
    setting1        1.000      20.000       0.950        0.091       0.173                    0.050       0.091         0.000
    setting2        1.000      50.000       0.950        0.093       0.178                    0.060       0.093         2.209
    setting3        2.000      20.000       0.950        0.103       0.221                    0.040       0.103        12.921
    setting4        2.000      50.000       0.950        0.115       0.242                    0.070       0.115        26.005


{pstd}
The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:{p_end}

{p 8 12 2}{cmd:. quietly bart_machine class `measures', classification seed(1) num_chains(1) threads(`threads') name(iris) nolog}{p_end}
{p 8 12 2}{cmd:. pd_plot petallength, values(1.4 4.4 5.81) noplot}{p_end}

    Partial dependence on petallength: posterior mean and 95% credible interval
                         value        mean       lower       upper       class
        v1_setosa       1.4000      0.5013      0.3176      0.9571      1.0000
        v2_setosa       4.4000      0.2592      0.0286      0.4025      1.0000
        v3_setosa       5.8100      0.1685      0.0000      0.3710      1.0000
    v1_versicolor       1.4000      0.3554      0.0414      0.5881      2.0000
    v2_versicolor       4.4000      0.4953      0.3046      0.8149      2.0000
    v3_versicolor       5.8100      0.1678      0.0153      0.3845      2.0000
     v1_virginica       1.4000      0.1433      0.0001      0.3851      3.0000
     v2_virginica       4.4000      0.2455      0.0672      0.4321      3.0000
     v3_virginica       5.8100      0.6637      0.3617      0.9783      3.0000


{pstd}
And the p-value of the test of the petal width:{p_end}

{p 8 12 2}{cmd:. cov_importance_test petalwidth, num_permutations(20) nolog}{p_end}
{p 8 12 2}{cmd:. display "p = " %10.8f r(p)}{p_end}

    Permutation test of petalwidth
      multiclass Brier score of the model: 0.0592
      permutations: 20    p-value: 0.0476
    p = 0.04761905


{pstd}
All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).{p_end}

{pstd}
{bf:Ordinal responses.} An ordered response with three or more levels gives a cumulative probit model: level k is observed when cₖ₋₁ < f(x) + ε ≤ cₖ, ε ~ N(0, 1), with c₁ = 0
(the trees carry the location). The latent variables are drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the
logarithms of their gaps with the latent variables integrated out (Cowles 1996). The probit link is the default. {cmd:ordinal_link(cloglog)} gives instead
the cumulative complementary log-log model, P(y ≤ k) = 1 - exp(-exp(cₖ - f(x))), as in Alam and Linero (2025): the sampler draws for each row a latent
exponential time with rate λ(x) = e^(-f(x)) between e^(cₖ₋₁) and e^(cₖ), and the trees' leaves are the logarithms of gamma-distributed factors of λ,
so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the 95% intervals
of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the more data there
are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the probabilities
differs more, and increasingly with n.{p_end}

{pstd}
The option {cmd:ordinal} of {cmd:bart_machine} fits these models. Here a grade from poor to excellent rises with {cmd:x1} (500 rows drawn by R with
{cmd:set.seed(3)}). The probabilities of the four levels at a low and a high {cmd:x1}:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/ordinal.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate grade = cond(y == "poor", 1, cond(y == "fair", 2, cond(y == "good", 3, 4)))}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine grade x1 x2, ordinal seed(3) num_chains(1) threads(`threads') name(ordinal) nolog}{p_end}
{p 8 12 2}{cmd:. clear}{p_end}
{p 8 12 2}{cmd:. set obs 2}{p_end}
{p 8 12 2}{cmd:. generate x1 = cond(_n == 1, 0.1, 0.9)}{p_end}
{p 8 12 2}{cmd:. generate x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. predict poor fair good excellent, pr}{p_end}
{p 8 12 2}{cmd:. list poor fair good excellent}{p_end}

                   poor          fair          good     excellent
       1.     0.4404099     0.3638274     0.1656564    0.03010634
       2.   0.009884937    0.08200607     0.2896943     0.6184147


{pstd}
The posterior means of the cutpoints, which {cmd:get_cutpoints} gives:{p_end}

{p 8 12 2}{cmd:. get_cutpoints using cutpoints, replace}{p_end}
{p 8 12 2}{cmd:. import delimited using cutpoints.csv, clear}{p_end}
{p 8 12 2}{cmd:. summarize cutpoint1 cutpoint2 cutpoint3}{p_end}

    1000 draws written to cutpoints.csv: read them with import delimited
        Variable |        Obs        Mean    Std. dev.       Min        Max
       cutpoint1 |       1000           0           0          0          0
        Variable |        Obs        Mean    Std. dev.       Min        Max
       cutpoint2 |       1000    1.049979  0.08189901  0.8318645    1.27515
        Variable |        Obs        Mean    Std. dev.       Min        Max
       cutpoint3 |       1000    2.119352   0.1198054   1.793258   2.462425



{marker wrappers}{...}
{title:Models built on the fits}

{pstd}
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine. In Stata they are {helpb bart_machine_causal}, {helpb bart_machine_survival},
{helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks} and {helpb bart_machine_hurdle}, with {cmd:predict} after them;
they take the options of {helpb bart_machine} ({cmd:num_trees()}, {cmd:num_samples()}, {cmd:seed()}, ...) for every forest, and {cmd:num_chains(4)}
stands for R's 4 cores. R draws the data of its examples with its random numbers; the repository has them as CSV files.{p_end}

{pstd}
{bf:Causal effects.} The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC), in {cmd:e(estimates)}; they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated
propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A
binary response is fit by classification ({cmd:binary}), and the effects are then differences of probabilities.{p_end}

{pstd}
A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
{cmd:set.seed(1)}, in {cmd:data/causal.csv}). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/causal.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog}{p_end}
{p 8 12 2}{cmd:. display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.2776      0.0990      1.0906      1.4795    500.0000
         ATT       1.2994      0.1066      1.0804      1.5169    263.0000
         ATC       1.2533      0.1070      1.0484      1.4643    237.0000
    n = 500 (263 treated); overlap rule sd flags 14 units


{pstd}
The effect of the treatment is 1 + x₂, whose mean is 1.5. R's {cmd:generics::tidy()} gives the estimates as a data frame with more digits; here the same
table:{p_end}

{p 8 12 2}{cmd:. matrix list e(estimates), format(%10.7f)}{p_end}

                 estimate          sd       lower       upper           n
         ATE    1.2775709   0.0989792   1.0906260   1.4795182 500.0000000
         ATT    1.2994313   0.1065732   1.0803694   1.5169098 263.0000000
         ATC    1.2533123   0.1070154   1.0483885   1.4642897 237.0000000


{pstd}
{cmd:predict} with {cmd:cate} gives the individual effects.{p_end}

{pstd}
Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause ({cmd:overlap_rule(sd)} or {cmd:overlap_rule(chisq)}), and are
left out of the averages with {cmd:exclude_flagged}.{p_end}

{pstd}
The sparse prior (see {it:Informed prior information on covariates}), the default of the other models, is off here ({cmd:nosparse}), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set {cmd:sparse} if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated absent
and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.{p_end}

    Average effect  Sparse prior            Bias   RMSE  Coverage   Found
    ---------------------------------------------------------------------
    0               off (default)  0.025 (0.005)  0.176     96.4%    3.6%
                    on             0.016 (0.003)  0.112     99.2%    0.8%
    0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7%
                    on            -0.060 (0.006)  0.211     92.4%   51.6%
    1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0%
                    on            -0.014 (0.005)  0.177     95.9%   99.8%

{pstd}
Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates ({cmd:calibration/causal/small_effects/} in the
repository).{p_end}

{pstd}
Since version 2.4.0 there is a middle way for observational studies with many covariates of which few matter: with {cmd:sparse_covariates_only} the sparse
prior is used for the covariates, while the treatment and the propensity score keep a fixed share of the splits. In simulations with a numeric
response this lowered the RMSE of the average effect by 5 to 7% with 5 and 20 covariates and by about 20% with 100, at a similar coverage. It gained
little in randomized trials with few covariates, next to nothing for binary responses, and nothing where half of the covariates matter, so it is off
by default.{p_end}

{pstd}
{bf:Checking the assumptions.} An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. {cmd:check_causal_assumptions} looks at the first two, and says for the third,
which no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average
effect (ATE), and the observed covariates as benchmarks:{p_end}

{p 8 12 2}{cmd:. quietly check_causal_assumptions, seed(1) threads(`threads') name(causal) nolog}{p_end}
{p 8 12 2}{cmd:. matrix BALANCE = r(balance)}{p_end}
{p 8 12 2}{cmd:. matrix BALANCE = BALANCE[1..., 3..4]}{p_end}
{p 8 12 2}{cmd:. matrix list BALANCE, format(%12.9f)}{p_end}

               difference  weighted_difference
          x1  0.635299786          0.067878309
          x2  0.007213029         -0.002564045

{p 8 12 2}{cmd:. matrix S = r(sensitivity)}{p_end}
{p 8 12 2}{cmd:. display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]}{p_end}
{p 8 12 2}{cmd:. display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]}{p_end}

    estimate = 1.277571   lower = 1.090626
    strength_estimate = 0.8171452   strength_interval = 0.754996

{p 8 12 2}{cmd:. matrix list r(benchmarks), format(%11.8f)}{p_end}

               difference      effect        bias
          x1   0.60590574  0.52674716  0.61065203
          x2  -0.03204808  0.44251918 -0.02713443


{pstd}
The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations {it:and}
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.{p_end}

{pstd}
In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.{p_end}

{pstd}
{bf:Bayesian causal forests.} {helpb bart_machine_bcf} fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020), Y = μ(x, π̂) + b(x)Z + ε for a binary
treatment Z, in one Gibbs sampler with two forests. The forest of the effect b(x) has 50 shallow trees (α = 0.25, β = 3), and its leaf updates weight
each row by Z², so only treated rows inform it. The propensity score π̂, estimated by a probit bartMachine unless it is given, is a predictor of μ. In
R the function for causal effects offers it too, as {cmd:method = "bcf"}; here it is this function that gives the same results.{p_end}

{pstd}
On the data of {it:Causal effects}, f(x, 0) = μ(x) and f(x, 1) = μ(x) + b(x), whose second forest shrinks the effect toward homogeneity. The averages and
the overlap flags are as there:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/causal.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_bcf y z x1 x2, seed(1) num_chains(4) threads(`threads') name(bcf) nolog}{p_end}

    BART: bcf                     Number of obs =      500
    Forests: mu effect propensity   trees = 200   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.2829      0.0976      1.0938      1.4734    500.0000
         ATT       1.3025      0.1042      1.0942      1.5058    263.0000
         ATC       1.2611      0.1102      1.0544      1.4802    237.0000


{pstd}
The second example has the true propensity scores (500 rows drawn by R with {cmd:set.seed(5)}). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/bcf.csv", clear}{p_end}
{p 8 12 2}{cmd:. quietly bart_machine_bcf y z x1 x2, propensity(propensity) seed(5) num_chains(1) threads(`threads') name(forest) nolog}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. bartmachine_draws using effects, effects replace}{p_end}
{p 8 12 2}{cmd:. import delimited using effects.csv, clear}{p_end}
{p 8 12 2}{cmd:. sort ate}{p_end}
{p 8 12 2}{cmd:. display "0.025 quantile: " %4.2f ate[25] + 0.975 * (ate[26] - ate[25])}{p_end}
{p 8 12 2}{cmd:. display "median:         " %4.2f (ate[500] + ate[501]) / 2}{p_end}
{p 8 12 2}{cmd:. display "0.975 quantile: " %4.2f ate[975] + 0.025 * (ate[976] - ate[975])}{p_end}

    1000 draws written to effects.csv: read them with import delimited
    0.025 quantile: 1.87
    median:         1.96
    0.975 quantile: 2.05


{pstd}
{cmd:predict, cate} gives the effects at new rows:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace x1 = 0.5}{p_end}
{p 8 12 2}{cmd:. replace x2 = cond(_n == 1, 0.1, 0.9)}{p_end}
{p 8 12 2}{cmd:. replace propensity = 0.5}{p_end}
{p 8 12 2}{cmd:. predict effect, cate propensity(propensity)}{p_end}
{p 8 12 2}{cmd:. list x1 x2 effect}{p_end}

                     x1            x2        effect
       1.           0.5           0.1     0.9988209
       2.           0.5           0.9      2.751691


{pstd}
The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.{p_end}

{pstd}
{bf:Survival times.} Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … < t_K.
Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0 otherwise, and the
grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming proportional
hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏_(l ≤ j) (1 - h(tₗ | x)).{p_end}

{pstd}
The survival times of 227 patients with advanced lung cancer, {cmd:lung} of the R package survival, which is under the LGPL, so it is downloaded like
{cmd:Pima.te}; as in R, the rows with a missing value in the five columns used are left out, and the event is {cmd:status == 2}. The model is a discrete-time
probit model on a grid of 20 times ({cmd:num_time_points(20)}), with the time as a covariate. {cmd:predict} gives the survival probability at a time of the
grid ({cmd:survival(#)}), the median survival time and the restricted mean survival time (RMST) up to a horizon ({cmd:rmst_horizon()}) with its credible
interval. {helpb bartmachine_curves} gives all of these at once, with the interval of the median and the standard deviation of
the RMST.{p_end}

{p 8 12 2}{cmd:. capture mkdir "`data'/downloaded"}{p_end}
{p 8 12 2}{cmd:. capture confirm file "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv" "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. checksum "`data'/downloaded/lung.csv"}{p_end}
{p 8 12 2}{cmd:. assert r(filelen) == 7252 & r(checksum) == 741066387}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/downloaded/lung.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop rownames inst phkarno patkarno mealcal wtloss}{p_end}
{p 8 12 2}{cmd:. egen nmiss = rowmiss(_all)}{p_end}
{p 8 12 2}{cmd:. drop if nmiss > 0}{p_end}
{p 8 12 2}{cmd:. drop nmiss}{p_end}
{p 8 12 2}{cmd:. generate died = status == 2}{p_end}
{p 8 12 2}{cmd:. bart_machine_survival time died age sex phecog, num_time_points(20) seed(1) threads(4) name(surv) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list e(times)}{p_end}
{p 8 12 2}{cmd:. preserve}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace age = 62}{p_end}
{p 8 12 2}{cmd:. replace sex = _n}{p_end}
{p 8 12 2}{cmd:. replace phecog = 1}{p_end}
{p 8 12 2}{cmd:. predict s1, survival(1)}{p_end}
{p 8 12 2}{cmd:. predict s2, survival(2)}{p_end}
{p 8 12 2}{cmd:. predict s3, survival(3)}{p_end}
{p 8 12 2}{cmd:. predict s4, survival(4)}{p_end}
{p 8 12 2}{cmd:. predict s5, survival(5)}{p_end}
{p 8 12 2}{cmd:. predict s6, survival(6)}{p_end}
{p 8 12 2}{cmd:. list s1 s2 s3 s4 s5 s6}{p_end}

    BART: survival                     Number of obs =      227
    Forests: event_1   trees = 50   draws = 1000
                       t1          t2          t3          t4          t5          t6          t7          t8          t9         t10         t11         t12         t13         t14         t15         t16         t17         t18         t19         t20
        time      53.0000     81.0000    107.0000    145.0000    167.0000    181.0000    196.0000    210.0000    229.0000    259.0000    284.0000    301.0000    332.0000    363.0000    404.0000    457.0000    529.0000    624.0000    735.0000   1022.0000
                     s1            s2            s3            s4            s5            s6
       1.     0.9370483     0.8798152     0.8242647     0.7711523     0.7220115     0.6769819
       2.     0.9690623     0.9375001     0.9071408     0.8772746     0.8488223     0.8215543


{pstd}
The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:{p_end}

{p 8 12 2}{cmd:. bartmachine_curves, generate(c) rmst_horizon(365)}{p_end}
{p 8 12 2}{cmd:. list c_median_estimate c_median_lower c_median_upper}{p_end}

    Curves of 2 observations at 20 times in c_...; the averages are in r(survival) and r(rmst)
           c_median_estimate  c_median_lower  c_median_upper
       1.                284             210             363
       2.                457             301             624


{pstd}
The restricted mean survival time up to 365 days, the expected days alive in the first year:{p_end}

{p 8 12 2}{cmd:. list c_rmst_mean c_rmst_sd c_rmst_lower c_rmst_upper}{p_end}

            c_rmst_mean     c_rmst_sd  c_rmst_lower  c_rmst_upper
       1.      256.0467      15.19398      224.5189       286.168
       2.      300.6907      15.43867      267.8938      327.9083


{pstd}
The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last row). {helpb bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio} gives it; here every patient is in the data once
as a man and once as a woman:{p_end}

{p 8 12 2}{cmd:. restore, preserve}{p_end}
{p 8 12 2}{cmd:. expand 2, generate(woman)}{p_end}
{p 8 12 2}{cmd:. replace sex = 1 + woman}{p_end}
{p 8 12 2}{cmd:. bart_machine_hazard_ratio if !missing(woman), over(woman)}{p_end}

    Hazard ratio of event 1, woman = 1 (227 observations) to woman = 0 (227), over the whole follow-up: 0.6696
                     time    estimate      median       lower       upper
          t1      53.0000      0.5052      0.4840      0.2420      0.8759
          t2      81.0000      0.5400      0.5128      0.2935      0.9697
          t3     107.0000      0.5201      0.5071      0.3146      0.7920
          t4     145.0000      0.5200      0.5111      0.3187      0.7672
          t5     167.0000      0.5184      0.5099      0.3148      0.7672
          t6     181.0000      0.5257      0.5109      0.3275      0.7906
          t7     196.0000      0.5320      0.5166      0.3216      0.8182
          t8     210.0000      0.5432      0.5262      0.3457      0.8265
          t9     229.0000      0.5430      0.5249      0.3449      0.8292
         t10     259.0000      0.5569      0.5380      0.3459      0.8901
         t11     284.0000      0.5607      0.5414      0.3426      0.9031
         t12     301.0000      0.5958      0.5686      0.3690      0.9850
         t13     332.0000      0.6157      0.5920      0.3872      0.9740
         t14     363.0000      0.6556      0.6339      0.4374      1.0218
         t15     404.0000      0.6573      0.6395      0.4326      0.9992
         t16     457.0000      0.6789      0.6600      0.4583      1.0166
         t17     529.0000      0.6978      0.6785      0.4790      1.0357
         t18     624.0000      0.7238      0.7080      0.4820      1.0567
         t19     735.0000      0.8015      0.7694      0.5347      1.2596
         t20    1022.0000      0.7927      0.7681      0.4821      1.2515
     average            .      0.6696      0.6610      0.5016      0.8778


{pstd}
Women die at about two thirds of the rate of men.{p_end}

{pstd}
{bf:Checking the predictions.} {cmd:check_survival_predictions} predicts every patient out of fold and compares with what happened:{p_end}

{p 8 12 2}{cmd:. restore, preserve}{p_end}
{p 8 12 2}{cmd:. check_survival_predictions, seed(1) threads(`threads') noplot nolog}{p_end}

    Survival predictions of 227 subjects (164 events), out of fold (5 folds)
    
    summary:
                 measure estimate lower upper
             concordance   0.6171 0.566 0.669
        integrated_brier   0.1752    NA    NA
     integrated_brier_km   0.1841    NA    NA
            scaled_brier   0.0483    NA    NA
    
    risk groups:
                group   n observed expected statistic p_value
     1 (highest risk)  75       59     73.2   -1.7894  0.0735
                    2  76       61     49.2    1.7804  0.0750
      3 (lowest risk)  76       44     41.9    0.3459  0.7294
                  all 227      164    164.2   -0.0188  0.9850


{pstd}
The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A
plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but
not competing risks or recurrent events.{p_end}

{pstd}
{bf:Competing risks and recurrent events.} Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.{p_end}

{pstd}
{bf:Competing risks.} The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.{p_end}

{pstd}
With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's {cmd:bart_machine_competing_risks}); the cumulative incidence of each
cause follows ({cmd:predict, incidence(#)}, or {cmd:bartmachine_curves} for all times and causes). 400 subjects with two causes whose hazards grow with x₁ and
x₂ (drawn by R with {cmd:set.seed(2)}), on R's grid of 15 times; we list the incidences at the 5th, 10th and 15th:{p_end}

{p 8 12 2}{cmd:. restore}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/competing_risks.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog}{p_end}
{p 8 12 2}{cmd:. matrix list e(times)}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace x1 = cond(_n == 1, 0.9, 0.1)}{p_end}
{p 8 12 2}{cmd:. replace x2 = cond(_n == 1, 0.1, 0.9)}{p_end}
{p 8 12 2}{cmd:. bartmachine_curves, generate(r)}{p_end}
{p 8 12 2}{cmd:. list r_i1_5 r_i1_10 r_i1_15}{p_end}
{p 8 12 2}{cmd:. list r_i2_5 r_i2_10 r_i2_15}{p_end}

    BART: competing_risks                     Number of obs =      400
    Forests: event_1 event_2   trees = 50   draws = 1000
                       t1          t2          t3          t4          t5          t6          t7          t8          t9         t10         t11         t12         t13         t14         t15
        time       0.1275      0.2203      0.3499      0.4944      0.6255      0.7917      0.9849      1.2438      1.4181      1.6174      1.9339      2.3151      3.1345      4.1114     12.7674
    Curves of 2 observations at 15 times in r_...; the averages are in r(survival), r(incidence) and r(rmst)
                 r_i1_5       r_i1_10       r_i1_15
       1.     0.3324845      0.632792     0.8144654
       2.     0.1195179     0.2234725     0.2910091
                 r_i2_5       r_i2_10       r_i2_15
       1.    0.06196615     0.1123316     0.1686083
       2.      0.266504     0.5306792     0.7003958


{pstd}
{bf:Recurrent events.} Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. {cmd:predict} gives its running sum over the records of a subject up to the end of its follow-up, the expected number of its
events given the history.{p_end}

{pstd}
200 subjects followed for 20 to 60 days, with events whose daily probability grows with x (drawn by R with {cmd:set.seed(3)}; the days of the events are
in {cmd:data/recurrent_events.csv}). The data of {helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent} are as in Stata's multiple-record survival data:
an observation for each event of a subject, and one for the end of its follow-up. The model is a probit model of the intensity on the person-days,
with the time, the number of earlier events and the time since the last as covariates; the expected numbers of events of the first three subjects
follow ({cmd:predict} has no option for their posterior standard deviations, which R's table shows too; {helpb bartmachine_records}
writes the intensities at every record to a file):{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/recurrent.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate subject = _n}{p_end}
{p 8 12 2}{cmd:. generate time = end_time}{p_end}
{p 8 12 2}{cmd:. generate event = 0}{p_end}
{p 8 12 2}{cmd:. tempfile ends}{p_end}
{p 8 12 2}{cmd:. save "`ends'"}{p_end}
{p 8 12 2}{cmd:. import delimited using "`data'/recurrent_events.csv", clear}{p_end}
{p 8 12 2}{cmd:. generate event = 1}{p_end}
{p 8 12 2}{cmd:. append using "`ends'"}{p_end}
{p 8 12 2}{cmd:. bysort subject (event): replace x = x[1]}{p_end}
{p 8 12 2}{cmd:. bysort subject (event): generate observed = _N - 1}{p_end}
{p 8 12 2}{cmd:. bart_machine_recurrent time event x, id(subject) seed(1) num_chains(4) threads(`threads') name(recurrent) nolog}{p_end}
{p 8 12 2}{cmd:. predict expected}{p_end}
{p 8 12 2}{cmd:. predict lower upper, credible}{p_end}
{p 8 12 2}{cmd:. drop if event == 1}{p_end}
{p 8 12 2}{cmd:. list x end_time observed expected lower upper in 1/3}{p_end}

    BART: recurrent                     Number of obs =      773
    Forests: intensity   trees = 50   draws = 1000
                      x      end_time      observed      expected         lower         upper
       1.     0.1680415            23             1     0.8295735     0.4990364      1.146875
       2.     0.8075164            29             2      3.667391      2.955397      4.438047
       3.     0.3849424            42             1      2.149454      1.281454      2.876389


{pstd}
{bf:Responses with many zeros.} A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.{p_end}

{pstd}
500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with {cmd:set.seed(4)}), predicted at x₁ = 0.1 and 0.9 with x₂ = 0.5:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/hurdle.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_hurdle y x1 x2, seed(1) num_chains(4) threads(`threads') name(hurdle) nolog}{p_end}
{p 8 12 2}{cmd:. drop if _n > 2}{p_end}
{p 8 12 2}{cmd:. replace x1 = cond(_n == 1, 0.1, 0.9)}{p_end}
{p 8 12 2}{cmd:. replace x2 = 0.5}{p_end}
{p 8 12 2}{cmd:. predict yhat, mean}{p_end}
{p 8 12 2}{cmd:. predict ci_lo ci_hi, credible}{p_end}
{p 8 12 2}{cmd:. predict pi_lo pi_hi, prediction}{p_end}
{p 8 12 2}{cmd:. predict pzero, probzero}{p_end}
{p 8 12 2}{cmd:. predict pmean, positive}{p_end}
{p 8 12 2}{cmd:. list yhat ci_lo ci_hi pi_lo pi_hi pzero pmean}{p_end}

    BART: hurdle                     Number of obs =      500
    Forests: zero positive   trees = 50   draws = 1000
                   yhat         ci_lo         ci_hi         pi_lo         pi_hi         pzero         pmean
       1.      1.378722     0.5888176      2.453099             0       9.01266     0.7445192      5.416621
       2.      3.308871      2.353925      4.550018             0      9.544121     0.1923725      4.101944


{pstd}
{cmd:yhat} ({cmd:predict} with {cmd:mean}) is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero
for both rows. The probability of a zero ({cmd:probzero}) falls from 0.745 to 0.192 between the two rows; {cmd:positive} gives the mean of the positive part.{p_end}

{pstd}
The prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.{p_end}

{pstd}
{bf:Prior weights, constraints and missing values.} The models add columns after the covariates: {cmd:treatment} and {cmd:propensity_score}, or {cmd:time}. A prior vector with a weight per column of the covariates
gives the added columns weight 1. An added column that no group of {cmd:interaction_constraints()} names joins every group, so it interacts with every
covariate: by default the treatment effect can vary with the covariates and the hazard with time. A group may also name an added column, which then
belongs to the groups that name it only. Missing values in the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in
the propensity model and the person-time records too.{p_end}

{pstd}
The options of the forests apply to every forest of a model: missing values in the covariates ({cmd:use_missing_data}, {cmd:missing_indicators}), prior
weights ({cmd:cov_prior_vec()}) and interaction constraints, which may name the columns that the model adds (here {cmd:propensity_score} and {cmd:treatment}). 500
rows with a constant effect of 1.5, of which a quarter miss x₂ (drawn by R with {cmd:set.seed(5)}); with the treatment in a group of its own, the effect
cannot depend on the covariates:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/wrapper_options.csv", clear}{p_end}
{p 8 12 2}{cmd:. bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog}{p_end}

    BART: causal                     Number of obs =      500
    Forests: outcome propensity   trees = 50   draws = 1000
                 estimate          sd       lower       upper           n
         ATE       1.4545      0.1077      1.2471      1.6787    500.0000
         ATT       1.4545      0.1077      1.2471      1.6787    247.0000
         ATC       1.4545      0.1077      1.2471      1.6787    253.0000


{pstd}
The individual effects are all the same:{p_end}

{p 8 12 2}{cmd:. predict cate, cate}{p_end}
{p 8 12 2}{cmd:. summarize cate}{p_end}

        Variable |        Obs        Mean    Std. dev.       Min        Max
            cate |        500    1.454538 2.301295e-16   1.454538   1.454538


{title:Calibration and other packages}

{pstd}
A Bayesian model should be accurate and its intervals should cover at their stated rate. The {cmd:calibration} folder of the package's {cmd:git} repository
holds a study that checks both and compares bartMachine with other packages. This section introduces those packages and the design of the study, and
reports its results for version 2.3.0, together with those of smaller studies of the sampler, the tests and the other models.{p_end}

{pstd}
{bf:The packages compared.} The study fits five other general-purpose R packages that implement the model of Chipman, George, and McCulloch (2010):{p_end}

{p 4 6 2}- BayesTree (Chipman and McCulloch 2016) is the original implementation, by the authors of the method. It does not keep the trees, so the test data
must be given when the model is built.{p_end}

{p 4 6 2}- BART (Sparapani, Spanbauer, and McCulloch 2021) covers continuous, binary, categorical and time-to-event outcomes.{p_end}

{p 4 6 2}- dbarts (Dorie, Chipman, and McCulloch 2026) has a fast C++ sampler that can be updated from R and so embedded in larger Bayesian models.{p_end}

{p 4 6 2}- stochtree (Herren et al. 2026) supports supervised learning and causal inference, and can start its chains with the fast "grow-from-root" algorithm
of XBART (He, Yalov, and Hahn 2019).{p_end}

{p 4 6 2}- flexBART (Deshpande et al. 2026) splits on sets of levels of a categorical predictor instead of on dummy variables (Deshpande 2025).{p_end}

{pstd}
Packages that fit a different model, such as soft trees, are not part of the study. Linear regression and the random forests of randomForest (Liaw and
Wiener 2002) and ranger (Wright and Ziegler 2017) serve as references from outside BART. The models of {it:Models built on the fits} and the additions to
the sampler are compared with the functions of BART, dbarts and stochtree for the same models and, for causal effects, with bartCause, which builds on
dbarts, and the causal forests of grf.{p_end}

{pstd}
Of the other languages for which bartMachine has a package ({it:Other languages}), we found maintained and released BART packages with an engine of their
own only in Python. Two of them are compared with bartmachine, the Python package of bartMachine:{p_end}

{p 4 6 2}- bartz (Petrillo 2024) fits the same model with JAX, which compiles it for the processor or for a GPU. The depth of its trees is limited, by default
to 5.{p_end}

{p 4 6 2}- pymc-bart (Quiroga et al. 2022) makes BART a component of models written in PyMC, with any likelihood. It samples the trees by particle Gibbs.{p_end}

{pstd}
{bf:Design.} Every BART package used 200 trees and four chains of 250 burn-in iterations and 250 kept draws. bartMachine was fit twice: at its other defaults,
which is what a user gets (and which for binary classification keep 1,500 draws instead of 1,000), and with the model that the other packages fit
({cmd:sparse = FALSE, sample_k = FALSE}). Only the second fit is compared with them, and their priors were set to those of bartMachine wherever an
argument allows it, so that the comparison is of implementations. (Small differences remain, such as the candidate split values and the smallest leaf
that BART allows.) The data were:{p_end}

{p 4 6 2}- {bf:Simulations} with a known f: the Friedman function (also with correlated predictors, many noise predictors, noise whose variance changes with a
predictor, and heavy-tailed noise), and linear, step and sparse functions, for n = 250 and n = 1,000. There are versions for regression and for
balanced and imbalanced classification. bartMachine at its defaults was fit to 100 replicates of each setting, and the other BART packages and the
matched bartMachine to the first 10 of them. The other models have simulations of their own ({it:The other models}).{p_end}

{p 4 6 2}- {bf:Real data}, by 10-fold cross-validation: 28 data sets of the repository, the 35 regression tasks of OpenML-CTR23 (Fischer et al. 2023) and 57
binary classification tasks of PMLB (Olson et al. 2017). The other BART packages were run on the 28 repository data sets only, on 16 of them for
three or five of the ten folds.{p_end}

{pstd}
{bf:Results.} Unless another source is named, the numbers of this section are from the runs of December 23, 2026 with a development version of 2.3.0 (commit
{cmd:a5c75b0}) on GitHub's Linux machines with four cores. Two earlier runs (commits {cmd:ee7013c} and {cmd:ab89ff4}) gave the same regression, multiclass and
other models' results. Those of {cmd:bart_machine_causal} are of December 24 (commit {cmd:98d11ae}), with its new default. Every fit of the study keeps 1,000
draws, except that bartMachine at its defaults keeps 1,500 for two classes, as a user gets. With 1,000, as in the earlier runs, these models were as
accurate, but had fewer effective draws.{p_end}

{pstd}
In the tables, "repository" is the 28 data sets of the package's repository, a number in parentheses is a standard error, and the coverage is that of
95% intervals, in percent. The "former defaults" are those of version 2.2.0 ({cmd:sparse = FALSE, sample_k = FALSE}).{p_end}

{pstd}
{bf:Regression.} {bf:Interval coverage.} Prediction intervals cover at their stated rate, in the simulations and on real data, and credible intervals are conservative
(Table 1; but see the warning about one chain in {it:Credible intervals and prediction intervals}). The coverage is an average over x. When the variance
of the noise is not constant, a single σ² cannot be right everywhere: the intervals are too wide where the noise is low and too narrow where it is
high, although the average looks fine. {cmd:heteroskedastic = TRUE} repairs this (Table 10).{p_end}

                   Sets  Prediction  Prediction  Credible  Credible   Convergence  Convergence  Convergence
                         Median      Range       Median    Range      R̂            ESS          R̂ ≤ 1.1
    -------------------------------------------------------------------------------------------------------
    Regression, simulations
    assumptions    6     94.8        94.5–97.9   98.7      97.2–99.8  1.04         92           14
    hold, n = 250
    assumptions    6     95.1        94.5–95.7   98.9      98.5–99.6  1.16         20           0
    hold, n =
    1,000
    heavy-tailed   2     95.3        95.3–95.3   98.4      98.3–98.6  1.12         45           0
    noise
    unequal        1     93.1                    98.5                 1.16         20           0
    variance, n =
    1,000
    – least noisy  1     99.9
    third
    – middle       1     95.1
    noisy third
    – most noisy   1     84.4
    third
    Regression, real data
    repository     21    94.5        91.4–99.0                        1.06         59           21
    OpenML-CTR23   35    94.7        89.3–99.3                        1.23         14           6
    Two classes, simulations
    balanced       16                            98.5      96.8–99.9  1.02         281          68
    about 7%       16                            98.3      97.5–99.5  1.03         199          69
    positives
    Two classes, real data
    repository     7                                                  1.19         19           14
    PMLB           57                                                 1.03         122          42

{pstd}
{bf:Table 1.} Coverage of the 95% prediction intervals of y and credible intervals of f(x) or P(Y = 1 | x), in percent, and convergence, of bartMachine
at its defaults with 200 trees. "Sets" are settings of the simulations, with 100 data sets each, or real data sets, with 10 folds each; the median and
the range are over them. The thirds are those of the test data by the size of the noise. R̂ and ESS (effective draws, of 1,000 for regression and
1,500 for two classes) are medians for f(x); the last column is the percentage of fits whose largest R̂, over f(x), σ² and the number of leaves, is at
most 1.1. The standard error of the coverage in one setting is at most 0.4 points, and in one real data set at most 2.3.{p_end}

{pstd}
{bf:Accuracy against other BART packages.} With the same model and matched priors the packages are close (Table 2). In the simulations flexBART was
slightly but consistently more accurate than bartMachine, and on the median real data set bartMachine was slightly more accurate than each of the
others. (The 21 sets come from 15 sources; over these, only the difference from BART is clearly more than noise.) The small {cmd:cpu} data set, whose
predictors are heavy-tailed, stands apart: there only BART did worse than bartMachine. Split values from a grid ({cmd:num_cuts}, {it:Split values from a grid}) are worth trying on such data. Follow-up experiments (Table 3) point to the prior of the split values, a part of the model that the settings do
not match. flexBART also allows splits that leave one side without records, which makes its trees effectively smaller; without such splits its
advantage in the simulations with 10 predictors disappeared. On six of the real data sets, all five packages were about as accurate as bartMachine
once their split values were spread evenly over the ranks of the data, as bartMachine's are, instead of over the range of the predictor. Neither prior
is better in general: on six other real sources bartMachine had no clear advantage over flexBART or dbarts. The simulated predictors are uniform, so
there the two are nearly the same. When we made them skewed, bartMachine's error was 9% below dbarts's if f varied evenly over the ranks of the
predictors, and 9% above it if f varied evenly over their range.{p_end}

                                    bartMachine  BayesTree  BART      dbarts    stochtree  flexBART
    -----------------------------------------------------------------------------------------------
    RMSE of bartMachine divided by the package's (below 1: bartMachine is better)
    16 simulations                               1.00       1.01      1.00      1.01       1.03
    – bartMachine better                         8 of 16    6 of 16   8 of 16   4 of 16    3 of 16
    21 real data sets                            0.98       0.98      0.99      0.98       0.99
    – bartMachine better                         15 of 21   19 of 21  14 of 21  15 of 21   15 of 21
    – cpu data, n = 209                          2.45       0.64      1.32      1.66       1.39
    Each package
    Coverage of f, credible         98.4%        98.0%      97.6%     98.0%     98.0%      98.2%
    Coverage of y, prediction       94.7%        95.0%      94.8%     94.9%     95.0%      95.2%
    R̂ of σ², simulations            1.22         1.18       1.19      1.20      1.22       1.20
    R̂ of f(x), simulations          1.20         1.19       1.23      1.20      1.26       1.23
    Seconds per fit, n = 1,000      0.5          54.5       14.1      1.0       14.6       4.8
    – bartMachine: % faster                      99%        97%       53%       97%        90%
    CPU seconds per fit, n = 1,000  1.6          54.5       14.1      3.7       55.7       4.8
    – bartMachine: % faster                      97%        89%       57%       97%        67%
    Effective draws per CPU second  8.3          0.2        0.9       3.9       0.2        2.7
    Peak memory in MB, n = 1,000    44           79         59        127       308        82
    – bartMachine: % less RAM used               45%        25%       65%       86%        46%

{pstd}
{bf:Table 2.} Regression: bartMachine and five other BART packages with the same model and matched settings (for bartMachine:
{cmd:sparse = FALSE, sample_k = FALSE}). The error ratios are medians over the settings or data sets, and for {cmd:cpu} the mean over five folds. RMSE is
against the true f in the simulations (10 data sets per setting) and out-of-sample on the real data (3 to 10 folds). Coverage, times, effective draws
of f(x) and memory are medians over the well-specified regression simulations (the last four with n = 1,000), and R̂ is the median over the fits of
all regression simulations; the intervals are at 95%. The chains of BayesTree and BART were run one after another, so compare their CPU seconds, which
add up all threads. "% faster" and "% less RAM used" are how much less time or memory bartMachine took, in percent of the package's.{p_end}

    RMSE of bartMachine divided by that of        14 simulations  6 real data sets
    ------------------------------------------------------------------------------
    flexBART                                      1.038 (0.004)   0.986 (0.006)
    – without padding of the range                1.007 (0.005)   0.988 (0.004)
    – splits between the node's data values only  1.001 (0.003)   1.003 (0.004)
    – predictors replaced by ranks                                0.998 (0.001)
    dbarts                                                        0.981 (0.008)
    – predictors replaced by ranks                                1.000 (0.002)

{pstd}
{bf:Table 3.} Follow-up experiments on the split values: geometric means of RMSE ratios over the regression simulations with 10 predictors (10 new data
sets each) and over six real data sets without {cmd:cpu} (two repeats of five-fold cross-validation), with standard errors over settings or data sets.{p_end}

{pstd}
{bf:The defaults and other methods.} At its own defaults bartMachine is more accurate than Table 2 shows, because the sparse prior ({it:Informed prior information on covariates}) ignores useless predictors: it beat the former defaults in every simulation, by most with 300 predictors (Table 4). (BART
offers a sparse prior too; it was not run.) It beat random forests in every simulation and on most of the OpenML-CTR23 tasks, but was only level with
randomForest on the repository data. It lost to randomForest by most on {cmd:forest_fires}, whose response is skewed and about half zeros, and on
{cmd:treemodel_high_p}, with as many predictors as records. Where f is linear, least squares is far better and should be used. The built-in handling of
missing values is about as good as mean imputation or better, and best where large responses made values more likely to be missing ({it:Incorporating missing data}).{p_end}

                            Data                         Sets  Median  Smallest  Largest  Below 1
    ----------------------------------------------------------------------------------------------
    bartMachine at its defaults, divided by
    randomForest            simulations                  16    0.40    0.21      0.88     16 of 16
                            OpenML-CTR23                 35    0.91    0.16      1.34     25 of 35
                            repository                   21    1.00    0.57      1.30     10 of 21
    ranger                  simulations                  16    0.40    0.13      0.88     16 of 16
                            OpenML-CTR23                 35    0.88    0.10      1.41     25 of 35
                            repository                   21    0.97    0.25      1.09     14 of 21
    least squares           simulations, nonlinear f     13    0.26    0.09      0.42     13 of 13
                            simulations, linear f        2     2.77    2.19      3.35     0 of 2
                            OpenML-CTR23                 35    0.71    0.06      1.54     31 of 35
                            repository                   19    0.76    0.22      0.95     19 of 19
    former defaults         simulations, 10 predictors   14    0.90    0.80      0.93     14 of 14
                            simulations, 300 predictors  2     0.47    0.38      0.55     2 of 2
    former defaults, tuned  simulations                  16    0.98    0.38      1.25     10 of 16
    Former defaults tuned by bartMachineCV, divided by the same untuned
                            simulations                  16    0.93    0.68      1.02     13 of 16
                            repository                   21    1.00    0.96      1.19     7 of 21
    Built-in handling of missing values, divided by mean imputation
                            repository                   9     0.98    0.91      1.02     6 of 9

{pstd}
{bf:Table 4.} Regression: ratios of RMSEs (below 1: the first is better). The ratio of a simulated setting or a real data set is the mean over its data
sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1.
Simulations: 100 data sets per setting against random forests and least squares, 10 against the former defaults.{p_end}

{pstd}
{bf:Classification.} {bf:Two classes.} The intervals of the probabilities are conservative in balanced and in imbalanced problems (Table 1). With the same model and matched
settings the BART packages are as close as in regression (Table 5), although on the {cmd:ionosphere} data bartMachine had the highest Brier score of the
six packages; it is the largest ratio of the repository data for each of them. At its defaults bartMachine beat the probability forest of ranger in
every simulation and on most real data sets. On two PMLB tasks it was no better than predicting the share of each class. The new defaults had a lower
Brier score than the former ones on {cmd:ionosphere} and the four letter recognition tasks of the repository, and a higher one on {cmd:breastcancer} and
{cmd:pima_tr2}, by differences within the noise. In the simulations they made little difference; the largest gains came with few useful predictors and
balanced classes.{p_end}

                            Data                     Sets  Median  Smallest  Largest  Below 1
    ------------------------------------------------------------------------------------------
    bartMachine with the model of the other packages, divided by
    BayesTree               simulations              32    1.00    1.00      1.00     15 of 32
                            repository               7     1.00    0.98      1.11     4 of 7
    BART                    simulations              32    1.00    1.00      1.01     14 of 32
                            repository               7     1.00    0.96      1.08     5 of 7
    dbarts                  simulations              32    1.00    1.00      1.00     20 of 32
                            repository               7     0.99    0.98      1.11     6 of 7
    stochtree               simulations              32    1.00    0.98      1.00     16 of 32
                            repository               7     0.97    0.95      1.09     4 of 7
    flexBART                simulations              32    1.00    0.99      1.01     19 of 32
                            repository               7     0.99    0.97      1.09     4 of 7
    bartMachine at its defaults, divided by
    ranger                  simulations, balanced    16    0.94    0.75      0.98     16 of 16
                            simulations, imbalanced  16    0.95    0.89      0.98     16 of 16
                            PMLB                     57    0.93    0.00      1.31     50 of 57
                            repository               7     0.91    0.76      1.09     6 of 7
    share of each class     PMLB                     57    0.43    0.00      1.03     55 of 57
                            repository               7     0.22    0.11      0.71     7 of 7
    former defaults         simulations, balanced    16    0.99    0.92      1.00     16 of 16
                            simulations, imbalanced  16    0.99    0.98      1.00     14 of 16
                            repository               7     0.81    0.62      1.05     5 of 7
    former defaults, tuned  simulations              32    0.99    0.94      1.00     31 of 32
                            repository               7     0.98    0.85      1.06     4 of 7
    Former defaults tuned by bartMachineCV, divided by the same untuned
                            simulations              32    1.00    0.97      1.03     4 of 32
                            repository               7     0.79    0.63      1.00     6 of 7

{pstd}
{bf:Table 5.} Classification with two classes: ratios of Brier scores (below 1: the first is better), with the settings of Table 2. The ratio of a
simulated setting or a real data set is that of the mean scores over its data sets or folds; the table shows the median, the smallest and the largest
of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against ranger, 10 otherwise.{p_end}

{pstd}
{bf:More than two classes.} No method of {it:More than two classes} is best everywhere, and random forests are often better on real data (Table 6). In the
simulations every method beat ranger, by little, and the intervals of the class probabilities were conservative. On the real data the default,
{cmd:"probit_independent"}, beat ranger only on {cmd:waveform} and {cmd:digit_rec}, and lost by most on {cmd:glass}, {cmd:wine_red} and the 26 letters. It is also the
slowest method; {cmd:"sequential"} is the fastest. With {cmd:"sequential"} and the model of {cmd:BART::mbart}, the two packages had practically the same Brier
scores.{p_end}

                       Classes  Brier       Brier   Brier   Brier   Seconds  Seconds  Seconds  Seconds
                                score seq.  score   score   score   per fit  per fit  per fit  per fit
                                            indep.  probit  ranger  seq.     indep.   probit   ranger
    --------------------------------------------------------------------------------------------------
    Simulations, 100 data sets
    independent        3        0.557       0.559   0.557   0.564   0.6      1.6      0.7      0.1
    utilities
    correlated         3        0.437       0.442   0.440   0.453   0.5      1.4      0.6      0.1
    utilities
    ordered            4        0.634       0.635   0.635   0.638   1.0      2.3      1.2      0.1
    classes
    two rare           6        0.746       0.747   0.743   0.748   1.4      3.7      2.1      0.1
    classes
    many               26       0.939       0.937           0.947   6.2      17.0              0.2
    classes
    Real data, 10-fold cross-validation
    iris               3        0.065       0.071   0.069   0.060   0.6      0.9      0.6      0.0
    waveform           3        0.211       0.205   0.210   0.237   1.5      3.3      1.9      0.3
    vehicle            4        0.308       0.310   0.278   0.294   1.0      1.9      1.2      0.1
    glass              6        0.436       0.423   0.388   0.347   0.7      1.2      0.9      0.0
    wineᵣed            6        0.504       0.507   0.506   0.434   3.2      6.2      4.4      0.2
    digitᵣec           10       0.088       0.085           0.121   4.8      9.9               0.2
    letterrecognition  26       0.477       0.424           0.330   8.2      20.4              0.2

{pstd}
{bf:Table 6.} Multiclass Brier score (the sum over the classes of the squared errors of the probabilities, averaged over the records) and seconds per
fit with four chains, of {cmd:"sequential"} (seq.), {cmd:"probit_independent"} (indep., the default) and {cmd:"probit"} at bartMachine's defaults with 200 trees,
and of ranger. {cmd:"probit"} was not run with ten or more classes. The simulations have n = 500, the real data at most 2,000 records. The standard error
of a Brier score is at most 0.002 in the simulations and 0.025 on the real data. The 95% credible intervals of the class probabilities covered 95.8%
to 99.4% in the simulations.{p_end}

{pstd}
{bf:Packages in Python.} This comparison was made entirely in Python: bartmachine (the engine of this package, called from Python), bartz 0.15.0 and pymc-bart 0.14.0 were fit
to the same data, each fit in a process of its own, on GitHub's Linux machines with four cores and no GPU (December 28, 2026, commit {cmd:4415b62}; 16 of
the 18 real data sets again the next day, after a correction of the study's code for pymc-bart that changed no result of the other packages). The
functions, sizes and settings of the simulations are those of the main study, with 10 data sets per setting drawn in Python; the real data are 12
regression and 6 classification sets of the repository, on 3 to 10 folds. bartz was given the priors of bartMachine. Those of pymc-bart cannot all be
matched: it sets the standard deviation of its leaf values itself, during the burn-in, and it centers f at the mean of y. It was fit twice, with the
trees, chains and iterations of the other packages, and with its own defaults (50 trees, of which a tenth is updated in an iteration, and 1,000
iterations of burn-in and 1,000 kept in each of four chains).{p_end}

                                        bartmachine  bartz        pymc-bart same budget  pymc-bart its defaults
    -----------------------------------------------------------------------------------------------------------
    Error of bartmachine divided by the package's (below 1: bartmachine is better)
    RMSE, 16 simulations                             0.99         0.95                   0.81
    – bartmachine better                             9 of 16      10 of 16               13 of 16
    RMSE, 12 real data sets                          0.99         0.94                   0.87
    – bartmachine better                             7 of 12      10 of 12               10 of 12
    Brier score, 32 simulations                      1.00         1.00                   1.00
    – bartmachine better                             18 of 32     24 of 32               11 of 32
    Brier score, 6 real data sets                    1.00         1.15                   1.10
    – bartmachine better                             2 of 6       1 of 6                 1 of 6
    Each package
    Coverage of f, credible             98.6%        98.4%        95.5%                  91.7%
    Coverage of y, prediction           95.6%        95.4%        94.6%                  96.9%
    Coverage of P(Y = 1 | x), credible  98.4%        98.4%        90.0%                  95.6%
    R̂ of f(x), regression               1.23         1.22         1.13                   1.43
    Seconds per fit, n = 1,000          0.3          8.2          71.4                   9.9
    – compiled before                   0.3          2.7          73.6                   9.0
    CPU seconds per fit, n = 1,000      1.1          19.0         194.3                  26.3
    Effective draws per CPU second      10.5         0.6          0.1                    0.2
    Peak memory in MB, n = 1,000        37           675          6,758                  912
    Seconds per fit by the number of rows, Friedman function (compiled before)
    n = 1,000                           0.3 (0.3)    10.0 (2.7)   74 (78)                11 (10)
    n = 10,000                          2.0 (2.0)    15.4 (9.2)   415 (436)              45 (45)
    n = 100,000                         25.6 (24.5)  70.4 (61.9)  not run                not run

{pstd}
{bf:Table 7.} BART packages in Python: bartmachine with the model of the other packages ({cmd:sparse=False, sample_k=False}), bartz and pymc-bart, the
latter with the same numbers of trees, chains and iterations (all trees updated in each) and with its defaults. The error ratios are medians over the
settings or data sets. Coverage is the median over the fits of the simulations, for regression the well-specified ones, and R̂ that of all regression
simulations; times, memory and effective draws of f(x) are medians over the well-specified regression simulations with n = 1,000. Seconds are for one
fit in a new process, including what the package compiles for the data but not its import; "compiled before" is the same fit repeated in that process.
The last rows are medians of three data sets.{p_end}

{pstd}
{bf:bartz} has the same model, and it agrees with bartmachine: errors, coverage and convergence are about the same (Table 7). The largest differences
on real data went both ways. On {cmd:cpu} the error of bartmachine was 21% higher, as against other packages with a grid of split values (Table 2), and on
{cmd:pole} 13% lower. bartmachine was faster at every size, but its lead shrinks as the data grow: a fit with 1,000 rows took bartz 34 times as long, or 9
times once it was compiled, and one with 100,000 rows 2.7 times as long. bartz is made for large data on a GPU, which was not tested here.{p_end}

{pstd}
{bf:pymc-bart} was more accurate where f is linear, with an error 32% below that of bartmachine for n = 1,000 (25% below that of its defaults). The
reason is the size of the leaf values: pymc-bart reduces their standard deviation during the burn-in, here to 0.4 of ours. In a follow-up on the same
data, bartmachine was as accurate with that standard deviation, which is k of about 5, and {cmd:sample_k=True} closed about 80% of the gap. Such a large k
is no better default: for n = 250 it raised the error by about 20% on the Friedman and step functions. {cmd:bartMachineCV} has k = 5 in its grid for
regression. pymc-bart was also more accurate in telling one letter from the others in {cmd:letterrecognition}: there the Brier score of bartmachine was 10
to 26% higher. The size of the leaf values does not explain this, and we do not know the reason. bartmachine at its defaults was better than pymc-bart
on all four letters. In regression bartmachine was mostly more accurate, most clearly on the real data. With 300 predictors the credible intervals of
f of pymc-bart covered only 80 to 83% of its values, and 59 to 69% at its defaults. It was also by far the slowest and used the most memory. Its
strength lies elsewhere, in likelihoods and models that the other packages do not offer. One correction was needed to compare it. Version 0.14.0
starts the tree sampler of every chain from the same seed and does not use PyMC's {cmd:random_seed} for it. As installed, the four chains of a
classification were copies of one another, so that R̂ could not show a lack of convergence. We gave each chain a seed of its own
({cmd:calibration/python_bakeoff/check_seeds.py} shows both).{p_end}

{pstd}
The defaults of bartmachine were again better than the model compared here, in all 16 settings of the regression simulations.{p_end}

{pstd}
{bf:The other models.} Table 8 compares the models of {it:Extensions of the model} and {it:Models built on the fits} with the truth of simulations and with a package that fits the
same kind of model. Their credible intervals mostly cover too much rather than too little. With the same model, bartMachine was about as accurate as
the other packages: clearly better for heavily censored responses and with the variance forest, and at most slightly worse elsewhere. At its defaults
it was clearly more accurate than BART for survival, competing risks and recurrent events, also on the same 10 data sets. The comparisons with other
packages rest on 10 data sets each.{p_end}

    Model            Estimated      Defaults  Defaults  Same model  Same model  Other      Other    Other
                                    RMSE      Cov.      RMSE        Cov.        package    package  package
                                                                                           RMSE     Cov.
    -------------------------------------------------------------------------------------------------------
    Causal,          unit           0.346     97.8      0.329       97.6        bartCause  0.342    96.1
    nonlinear        effects
    Causal,          unit           0.352     98.5      0.395       96.9        bartCause  0.395    94.8
    targeted         effects
    Causal,          unit           0.091     96.2      0.101       96.2        bartCause  0.099    92.9
    binary y         effects
    Causal           unit           0.616     95.2      0.676       93.1        stochtree  0.715    87.2
    forest           effects
    Survival         survival       0.085     97.5      0.097       99.0        BART       0.096    98.5
                     curve
    Competing        incidence,     0.080     99.6      0.104       99.0        BART       0.102    99.2
    risks            cause 1
    Recurrent        intensity      0.025     99.6      0.039       99.1        BART       0.037    98.9
    events
    Hurdle           mean of y      0.895     99.6
    Censored,        f(x)           0.269     99.3      0.279       99.2        BART       1.404    56.0
    61%
    Censored,        f(x)           0.194     99.4      0.184       99.6        BART       0.174    99.7
    14%
    Random           f(x) + b_g     0.565     98.3      0.653       98.2        dbarts     0.645    97.9
    intercepts
    Linear part      f(x)           0.204     99.4
    Heteroskedastic  f(x)           0.436     98.5      0.506       98.3        stochtree  0.563    94.8
    Ordinal,         probabilities  0.068     98.4
    probit

{pstd}
{bf:Table 8.} RMSE and coverage in percent of the 95% credible intervals, against the truth of simulations with n = 500 (survival and competing risks
300; recurrent events 150 subjects). "Defaults": bartMachine with 200 trees and otherwise its defaults, 100 data sets. "Same model": with the model of
the other package, on the first 10 data sets, as the other package. (For the Bayesian causal forest that is the default model on these 10 data sets.)
The functions are {cmd:bartc} of bartCause; {cmd:surv.bart}, {cmd:crisk.bart}, {cmd:pbart} and {cmd:abart} of BART; {cmd:rbart_vi} of dbarts; and {cmd:bcf} and {cmd:bart} of
stochtree.{p_end}

{pstd}
{bf:Causal effects.} The intervals of the average effect cover at about their stated rate over 100 data sets, although the estimates have a small bias
in two of the three simulations (Table 9). Under targeted selection, where treatment is more likely for units with a higher expected response, the
causal forest of grf, which is not a BART model, was strongly biased and its interval nearly always missed. Coverage from 10 data sets says little
more than that. The Bayesian causal forest ({it:Bayesian causal forests}) estimated the unit effects better than one forest with the treatment as a
predictor, by most when the effect was the same for all units.{p_end}

    Simulation    Method         Sets  Average        Average      Average       Unit effects   Unit effects
                                       effect Bias    effect Cov.  effect Width  RMSE           Cov.
    --------------------------------------------------------------------------------------------------------
    bartₘachine_causal and other packages, n = 500
    nonlinear     bartMachine    100   -0.047         98           0.47          0.346 (0.006)  97.8
                                       (0.010)
                  – same model   10    -0.043         90           0.47          0.329 (0.020)  97.6
                                       (0.035)
                  bartCause      10    -0.032         90           0.44          0.342 (0.017)  96.1
                                       (0.036)
                  grf            10    -0.011         90           0.45          0.420 (0.015)  70.8
                                       (0.041)
    targeted      bartMachine    100   0.006 (0.014)  95           0.57          0.352 (0.008)  98.5
    selection
                  – same model   10    0.065 (0.045)  90           0.55          0.395 (0.031)  96.9
                  bartCause      10    -0.023         100          0.55          0.395 (0.028)  94.8
                                       (0.044)
                  grf            10    0.418 (0.049)  10           0.51          0.555 (0.034)  60.9
    binary y      bartMachine    100   -0.017         96           0.17          0.091 (0.002)  96.2
                                       (0.004)
                  – same model   10    -0.054         80           0.18          0.101 (0.004)  96.2
                                       (0.011)
                  bartCause      10    -0.048         100          0.17          0.099 (0.004)  92.9
                                       (0.010)
                  grf            10    -0.040         90           0.16          0.106 (0.004)  76.2
                                       (0.009)
    Bayesian causal forest and one forest with the treatment as a predictor
    same effect,  causal forest  100   0.003 (0.015)  93           0.56          0.279 (0.009)  99.2
    n = 500
                  one forest     100   0.022 (0.014)  99           0.57          0.412 (0.009)  99.3
    same effect,  causal forest  100   0.005 (0.006)  97           0.26          0.110 (0.004)  99.5
    n = 2,000
                  one forest     100   0.010 (0.006)  98           0.27          0.199 (0.005)  99.2
    varying       causal forest  100   0.031 (0.015)  96           0.60          0.616 (0.011)  95.2
    effect, n =
    500
                  one forest     100   0.056 (0.015)  94           0.60          0.652 (0.010)  96.8
    varying       causal forest  100   0.002 (0.006)  98           0.26          0.308 (0.004)  96.1
    effect, n =
    2,000
                  one forest     100   0.009 (0.006)  97           0.27          0.347 (0.004)  97.4

{pstd}
{bf:Table 9.} Effects of a binary treatment: bias, coverage and mean width of the 95% interval of the average effect, and RMSE and coverage for the
effects of the units, over the number of data sets in the column "Sets". The simulations of the two parts differ; those of the second have targeted
selection. "Same model": bartMachine with the model of bartCause.{p_end}

{pstd}
{bf:Heteroskedastic BART.} The variance forest repairs the coverage where the noise is largest and improves the estimate of f (Table 10). There is a
price where the noise is constant: with many predictors and few records the RMSE of f was clearly higher than with one σ². On the real {cmd:forestfires}
data the intervals were much narrower but covered too little: a variance forest does not make a skewed response normal.{p_end}

{pstd}
{bf:Censored responses.} Ignoring the censoring gives a large error and intervals of f that miss it half of the time when most responses are censored.
{cmd:abart} has a large error in that case too (Table 8). It was biased upward under heavy censoring in every use of it that we tried, while the two
packages agree under light censoring.{p_end}

{pstd}
{bf:Hurdle model.} It beat a plain model of y in the simulation and on {cmd:forest_fires}. But there a plain model of log(1 + y) did as well, with a lower
absolute error and narrower intervals.{p_end}

{pstd}
{bf:Random intercepts.} They improve a little on giving the group to the trees as a factor. The intercepts are well estimated, but their variance is
not: it is overestimated, and its interval misses the truth much too often, also with more records. Do not read τ² as an estimate of the between-group
variance when there are few groups.{p_end}

    Data                 Model              RMSE           Coverage f  Coverage y  Coverage y,  Width y
                                                                                   noisiest
    ---------------------------------------------------------------------------------------------------
    Unequal variance
    simulation, n = 500  one σ²             0.569 (0.005)  98.2        92.6        80.6         4.5
                         variance forest    0.436 (0.004)  98.5        95.5        94.5         4.3
    simulation, n =      one σ²             0.418 (0.004)  98.0        92.9        80.5         4.3
    2,000
                         variance forest    0.232 (0.001)  98.4        96.0        95.4         3.9
    forestfires          one σ²             65.7 (12.0)                95.0                     139.6
                         variance forest    47.3 (14.6)                91.3                     76.3
    Equal variance, 300 predictors
    simulation, n = 500  one σ²             0.815 (0.010)  99.1        96.5        96.5         5.7
                         variance forest    0.993 (0.011)  98.5        96.9        96.9         6.4
    simulation, n =      one σ²             0.393 (0.002)  98.9        95.6        95.6         4.3
    2,000
                         variance forest    0.399 (0.002)  98.8        96.0        96.0         4.5
    Censored responses, n = 500
    61% censored         ignored            0.929 (0.006)  51.7        97.9                     4.3
                         modelled           0.269 (0.004)  99.3        94.9                     2.2
    14% censored         ignored            0.267 (0.004)  97.9        98.3                     2.7
                         modelled           0.194 (0.003)  99.4        94.9                     2.1
    Many zeros
    simulation, n = 500  plain model        1.466 (0.029)  98.3        94.6                     17.4
                         hurdle model       0.895 (0.014)  99.6        97.3                     13.4
    forest_fires         plain model        60.3 (13.2)                93.8                     128.3
                         plain model of     45.8 (15.1)                94.6                     51.1
                         log(1 + y)
                         hurdle model       46.5 (14.6)                96.5                     96.3
    20 groups
    n = 500              group as a factor  0.598 (0.004)  98.0        94.5                     4.5
                         random intercepts  0.565 (0.004)  98.3        94.4                     4.4
    n = 2,000            group as a factor  0.349 (0.002)  98.5        95.2                     4.2
                         random intercepts  0.345 (0.002)  98.5        95.0                     4.2
    Variance of the 20 intercepts, true value 1: posterior mean in place of the RMSE, and coverage
    τ², n = 500          random intercepts  1.59 (0.04)    82.0
    τ², n = 2,000        random intercepts  1.60 (0.04)    77.0

{pstd}
{bf:Table 10.} The additions of {it:Extensions of the model} and the hurdle model against bartMachine without them, all at the defaults with 200 trees.
RMSE is that of f or the mean of y in the simulations and of y on the real data. Coverage is that of the 95% credible intervals of f and prediction
intervals of y, also in the third of the data with the most noise, and the width is that of the prediction intervals (for censored responses on the
logarithmic scale). 100 data sets each; 10 folds on the real data. The mean absolute errors on {cmd:forest_fires} are 24.9, 13.0 and 19.1, in the order of
the rows, and the correlation of the estimated with the true intercepts is 0.973 for n = 500 and 0.994 for n = 2,000.{p_end}

{pstd}
{bf:Ordinal responses.} The link matters for the intervals (Table 11). With the link that generated the data they are conservative. With the other link
they cover too little, worst in the outer levels, and more data make it worse. The log loss hardly tells the two links apart.{p_end}

    Link of the data    Link used  RMSE           Coverage All levels  Coverage Worst  Log loss       Seconds
                                                                       outer
    ---------------------------------------------------------------------------------------------------------
    probit, n = 500     probit     0.068 (0.001)  98.4                 98.3            1.172 (0.002)  0.4
                        cloglog    0.077 (0.001)  90.0                 75.0            1.184 (0.002)  0.6
    probit, n = 2,000   probit     0.043 (0.000)  99.2                 99.1            1.147 (0.002)  1.0
                        cloglog    0.055 (0.000)  85.6                 68.6            1.164 (0.002)  1.8
    cloglog, n = 500    cloglog    0.067 (0.001)  97.9                 98.1            1.167 (0.002)  0.6
                        probit     0.075 (0.001)  91.2                 79.7            1.180 (0.002)  0.4
    cloglog, n = 2,000  cloglog    0.041 (0.000)  99.2                 99.1            1.144 (0.002)  1.7
                        probit     0.054 (0.000)  86.1                 73.6            1.159 (0.002)  1.0

{pstd}
{bf:Table 11.} Ordinal responses with four levels: RMSE of the class probabilities, coverage of their 95% credible intervals over all levels and in the
worse covered of the two outer levels, log loss and seconds per fit, over 100 data sets.{p_end}

{pstd}
{bf:Does the sampler draw from the right posterior?.} It does wherever we could check it. Good coverage alone would not show this, so Table 12 compares the draws with known answers, and the engines and
versions with each other:{p_end}

{p 4 6 2}- {bf:Exact posteriors.} With six records all possible trees can be enumerated and the posterior computed exactly, by code that shares nothing with the
engine. The configurations checked cover missing data, interaction constraints, the sparse prior, a sampled k, grids of cuts, every tree proposal,
the linear part, random intercepts, censoring, the leaf updates of the second forests and both ordinal links. One of three runs with three trees
exceeded our limit and a longer one did not, which we take for chance. The checks do find errors: a first version of {cmd:change_any_node} failed. Not
checked in this way are the models with two forests as a whole.{p_end}

{p 4 6 2}- {bf:Simulation-based calibration.} Data are simulated from the prior, and the rank of the true value among the posterior draws must be uniform. It is
when the prior is fixed in advance. In practice bartMachine sets its priors from the data, and its default is now the sparse prior, so the prior it
uses is not the one the data of the approximate check were simulated from; the posterior is then slightly overconfident. Longer chains, more chains
and other starting trees did not remove a similar excess in an earlier study with the Java engine; fixing the prior did.{p_end}

{p 4 6 2}- {bf:Versions.} The C++ engine reproduced the Java engine's trees when given its random numbers, and with its own the results of the calibration study
changed no more than by chance. The exact simulation-based calibration, run with the Java engine, therefore speaks for the model with the former
defaults in the present one too. The main change since is that of the defaults in version 2.3.0 (Table 4).{p_end}

    Check                   Compared               Size                   Result                  Engine
    ----------------------------------------------------------------------------------------------------------
    Exact posterior, one    frequencies of the     36 configurations, 16  all agree               2.3.0
    tree                    trees                  or more chains of
                                                   200,000 draws or more
    Exact posterior, two    trees and σ²           twice 16 chains of     agree; mean of σ²       2.2.0
    trees                                          200,000 draws          0.06076 exactly,
                                                                          0.06085 and 0.06072 in
                                                                          the chains
    Exact posterior, three  trees and σ²           three runs, the last   two of three within     2.2.0
    trees                                          of 32 chains of        the limit; mean of σ²
                                                   400,000 draws          in the last 0.05853,
                                                                          0.05851 exactly
    Exact posterior,        trees, class           chains of 100,000      largest |z| 2.78        2.3.0
    multinomial probit      probabilities,         draws                  (independent
                            covariances                                   utilities) and 2.24
                                                                          (correlated)
    Simulation-based        f(x)                   1,500 data sets        coverage 94.8%; 19.9%   1.4.5
    calibration, fixed                                                    of the ranks in the
    prior                                                                 outer fifth (20%
                                                                          expected; standard
                                                                          error 0.2)
                            σ²                     1,500 data sets        coverage 94.5%          1.4.5
                                                                          (standard error 0.6)
    The same, approximate   f(x)                   100 data sets          23.1% of the ranks in   2.3.0
                                                                          the outer fifth
                                                                          (standard error 0.8)
    Same random numbers     trees and all numbers  32 models              same trees; largest     1.4.5, 2.0.0
                                                                          relative difference 7
                                                                          × 10⁻¹⁵
    Same data               error, coverage,       3,309 comparisons      3.8% with p < 0.05,     1.4.5, 2.0.0
                            width, convergence                            0.7% with p < 0.01

{pstd}
{bf:Table 12.} Checks of the sampler, and of the engines against each other. "Engine" is the version checked, or the two compared; 1.4.5 has the Java
engine and 2.0.0 the first C++ engine. The "outer fifth" is the lowest and the highest tenth of the ranks.{p_end}

{pstd}
{bf:Tests and tools for interpretation.} {bf:Covariate tests.} {cmd:cov_importance_test} keeps its level, and is much weaker for classification than for regression (Table 13): it always found the
predictors tested in regression, but with a binary response made from the same function it often missed the weak one and sometimes the strong one.
With three classes, unordered or ordered, it found the strong one every time.{p_end}

{pstd}
{bf:Linearity test.} {cmd:linearity_test} keeps its level, also when the noise has unequal variances. The test of earlier versions, which permuted the
residuals, did not: one row of the table shows it on the same data, and is the reason for the present null distribution ({it:Is a linear model enough?}).
A nonlinear part half as large as the noise is always found with n = 500, but with n = 100 often missed unless it is quadratic, and one a quarter as
large is often missed with n = 500 too.{p_end}

                         Sets  Regression n = 250  Regression n = 500  Two classes n = 250  Two classes n = 500
    -----------------------------------------------------------------------------------------------------------
    covᵢmportanceₜest, no effect: should be at most about 5%
    all predictors,      200   3.5                 3.0                 6.0                  3.0
    response without
    signal
    one useless          200   3.5                 4.5                 4.0                  4.0
    predictor (x₆)
    covᵢmportanceₜest, an effect: should be high
    all predictors       50    100.0               100.0               98.0                 100.0
    a weak predictor     50    100.0               100.0               30.0                 66.0
    (x₅)
    a strong predictor   50    100.0               100.0               78.0                 92.0
    (x₁)
    covᵢmportanceₜest, n = 250: multiclass, ordinal
    all predictors,      100   3.0                 3.0
    response without
    signal
    one useless          100   3.0                 4.0
    predictor (x₆)
    all predictors       25    100.0               100.0
    a weak predictor     25    68.0                76.0
    (x₅)
    a strong predictor   25    100.0               100.0
    (x₁)
    linearityₜest (first column: n = 100), linear f: at most about 5%
    equal variance       200   3.5                 6.5
    equal variance,      200   5.0                 2.0
    correlated
    predictors
    unequal variance     200   4.0                 6.0
    unequal variance,    200   1.0                 10.5
    former test
    linearityₜest (first column: n = 100), nonlinear part 1/4 of the noise
    quadratic            100   25.0                65.0
    quadratic,           100   26.0                71.0
    correlated
    predictors
    interaction          100   9.0                 62.0
    step                 100   15.0                54.0
    Friedman's function  100   16.0                62.0
    linearityₜest (first column: n = 100), nonlinear part 1/2 of the noise
    quadratic            100   78.0                100.0
    quadratic,           100   81.0                100.0
    correlated
    predictors
    interaction          100   40.0                100.0
    step                 100   55.0                100.0
    Friedman's function  100   44.0                100.0

{pstd}
{bf:Table 13.} Percentage of data sets in which the tests rejected at the 5% level. {cmd:cov_importance_test}: Friedman's function with ten predictors, at
the defaults. {cmd:linearity_test}: five predictors, at the defaults; the size of the nonlinear part is the standard deviation of what a linear model
cannot capture, relative to that of the noise. With a nonlinear part as large as the noise the test rejected in at least 96% of the data sets in each
of the five simulations, also with n = 100. The former test is that of the runs of December 21 (commit {cmd:e29ded5}). The standard error is at most 1.8
points with 200 data sets (2.2 for the former test), 5.0 with 100, 6.7 with 50 and 9.3 with 25.{p_end}

{pstd}
{bf:Variable selection.} All three rules keep their promises (Table 14). The Local rule's is for each predictor, so with ten useless ones it often
selects at least one. {it:Variable selection by permutation} discusses why the Global Max rule finds less.{p_end}

{pstd}
{bf:Checks of the assumptions.} The error rates and power of the tests of constant variance and of independence are in {it:Constant variance} and
{it:Independence of the rows}.{p_end}

{pstd}
{bf:Other tools.} The bands and intervals of the tools cover the truth, and the rankings found the useful predictors and interactions in every data
set. The error of {cmd:k_fold_cv} is pessimistic; one reason is that each fold's model sees only four fifths of the records.{p_end}

                                                             Sets  n = 250  n = 500
    ---------------------------------------------------------------------------------
    varₛelection_byₚermute, no useful predictor: should be at most about 5%
    Local: share of the useless predictors selected          100   3.7      4.5
    Global Max: data sets with any selection                 100   4.0      3.0
    Global SE: data sets with any selection                  100   4.0      2.0
    Local: data sets with any selection (not bounded by 5%)  100   34.0     40.0
    The same, share of the five useful of 20 predictors found: should be high
    Local: Friedman's function, regression                   50    100.0    100.0
    Global Max: Friedman's function, regression              50    95.2     88.8
    Local: Friedman's function, two classes                  50    78.0     90.0
    Global Max: Friedman's function, two classes             50    43.2     65.2
    Local: small linear effects                              50    59.2     68.4
    Global Max: small linear effects                         50    30.8     36.0
    Coverage of 95% intervals
    pdₚlot, three predictors                                 50             97.6–98.9
    bartₘachine_hazardᵣatio, at each time                    50             95.2
    bartₘachineₐftₛurvival, survival curves                  50             98.9–99.1
    Data sets in which the useful ones are ranked first
    interactionᵢnvestigator, two interactions                50             100
    investigateᵥarᵢmportance, five of 20                     50             100
    Error above that on new data
    k_fold_cv (second column: n = 1,000)                     50    11.9     9.0

{pstd}
{bf:Table 14.} Variable selection and the tools for interpretation, in percent, at bartMachine's defaults (200 trees for the intervals). The standard
error of the share of useful predictors found is at most 3.1 points.{p_end}

{pstd}
{bf:Tuning, convergence and speed.} {bf:Tuning.} The new defaults bring much of what tuning used to (Tables 4 and 5). The study tunes the former default model with {cmd:bartMachineCV}. That
helped in the regression simulations and on the real classification data, but not on the real regression data or in the classification simulations.
The new defaults, untuned, were better than the tuned former model in most simulations, and about level with it on the real classification data. The
tuned model remained better where f is linear. What tuning adds to the new defaults was not studied.{p_end}

{pstd}
{bf:Convergence.} No package mixes well at these chain lengths: R̂ is far above 1.01 ({it:Multiple chains}) for each of them (Table 2). With bartMachine's
defaults the effective draws of f(x) are few, fewer with more records. Every R̂ is below 1.1 in about two thirds of the fits of the classification
simulations and 42% of those of the PMLB tasks, but in few fits of the other data (Table 1). The coverage in that table was reached with chains like
these.{p_end}

{pstd}
{bf:Speed.} bartMachine was the fastest package, used the least memory and gave the most effective draws per CPU second, ahead of dbarts (Table 2).{p_end}

{pstd}
{bf:The same results everywhere.} The same seed gives the same model, bit for bit, on every platform that we test. GitHub runs these checks regularly (the results are those of December
22, 2026):{p_end}

{p 4 6 2}- R's tests compare seeded fits with stored results by {cmd:identical}, with one and two threads. They passed on Linux, macOS and Windows, on Linux also
with the development and previous versions of R and with an R built without long doubles.{p_end}

{p 4 6 2}- The packages of twelve other languages and the C interface reproduced the 60 predictions of a reference model in the last bit, on Linux, macOS and
Windows (Swift and Erlang: not on Windows). Stata needs a license, so its plugin is tested there with a stand-in for Stata.{p_end}

{p 4 6 2}- The engine's own tests passed with two compilers, on an ARM processor, and under tools that detect memory errors, undefined behavior and data races.{p_end}

{pstd}
These checks found real errors during the development of 2.3.0. On Windows the package crashed at the first model with several threads, and results
differed in the last digits because a function of the system's mathematical library rounds incorrectly. Both are corrected.{p_end}

{pstd}
{bf:Comparison of versions.} The change of engine did not change the results (last rows of Table 12). The change of the defaults in version 2.3.0 did, mostly for the better
(Tables 4 and 5).{p_end}

{p 4 6 2}- The comparisons with other packages in the simulations rest on 10 replicates per setting, so differences of a few percent should not be
over-interpreted. The other packages were not run on OpenML-CTR23 and PMLB.{p_end}

{p 4 6 2}- The packages in Python were compared without a GPU, on fewer real data sets than those in R, and on three data sets per size in the study of time.{p_end}

{p 4 6 2}- The 21 real regression data sets of Table 2 come from only 15 sources (the Boston housing data are in it five times). Counted by source, only the
difference between bartMachine and BART is clearly more than chance.{p_end}

{p 4 6 2}- Five of the eight simulated functions of the main study are the Friedman function in some form, and nearly all predictors are uniform. The
simulations of Table 8 have one or two designs per model.{p_end}

{p 4 6 2}- All fits of the main study have 200 trees and four chains; the default of bartMachine is 50 trees.{p_end}

{p 4 6 2}- The study stops with an error only when prediction intervals cover too little or a test rejects too often by more than chance allows for the number
of settings. All runs used here passed, but so did the earlier run with the former linearity test, which rejected too often with unequal variances:
passing is weaker evidence than the numbers themselves.{p_end}

{pstd}
{bf:Limitations.} The full tables are in {cmd:calibration/REPORT.md}, {cmd:calibration/REPORT-extended.md} and {cmd:calibration/REPORT-python.md} in the repository. The study is
rerun every month.{p_end}

{title:Interoperability}

{pstd}
This section shows how models move between the languages, what the package offers to other software that works with its models, and how AI assistants
can use it.{p_end}

{pstd}
{bf:Other languages.} The engine is written in C++ without any other language, and the same engine is in the package of every language of the table in the {it:Introduction},
besides a C interface for any other. Each package fits and predicts with it and offers the models of this page: regression, classification with two or
more classes, a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests, quantiles, errors of
any shape, counts, causal effects, survival times, competing risks, recurrent events and responses with many zeros.{p_end}

{pstd}
All of them read and write the same model file (see {it:Model persistence across sessions and languages}). A model fitted in one language can therefore
be loaded in any other with nothing lost: the file holds every tree of every kept posterior sample and the draws of σ², and the loaded model predicts
bit for bit as the model that was saved. The engine draws its random numbers in the same way on every platform and for any number of threads, so the
same data, settings and seed give the same model, and the same bytes in the file, in every language. The tests of every package check both against
reference files that all must reproduce exactly.{p_end}

{pstd}
For instance, the model of {it:Model persistence across sessions and languages}, which any language can have fitted, is given the first four rows of its
data from a file {cmd:x_new.csv}. R's {cmd:write.csv} writes 15 significant digits, and so does this code. Every language predicts the same four numbers from
that file. Here the rows are written and read back, and the saved model predicts them:{p_end}

{p 8 12 2}{cmd:. import delimited using "`data'/friedman_interactions_train.csv", clear}{p_end}
{p 8 12 2}{cmd:. drop if _n > 4}{p_end}
{p 8 12 2}{cmd:. format x1-x10 %21.15g}{p_end}
{p 8 12 2}{cmd:. export delimited x1-x10 using "x_new.csv", datafmt replace}{p_end}
{p 8 12 2}{cmd:. bart_machine_load using "`model'", name(shared)}{p_end}
{p 8 12 2}{cmd:. import delimited using "x_new.csv", clear}{p_end}
{p 8 12 2}{cmd:. predict yhat}{p_end}
{p 8 12 2}{cmd:. list yhat}{p_end}

    Bayesian additive regression trees: regression            Number of obs =      500
    Response: y
    Predictors: x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    Trees = 50   draws = 1000   chains = 4   burn-in = 0
    Convergence (sigma^2):  R-hat =  1.253   ESS bulk =     12   ESS tail =     50
    note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().
    Model shared is in memory (engine 2.4.0); see help bartmachine for what can be done with it.
    
    bartMachine v2.4.0 for regression
    
    training data size: n = unknown (loaded from a model file) and p = 10 
    built on 4 chains, 50 trees, 1000 post. samples 
    avg sigsq estimate after burn-in: 1.09211 
    split R-hat for f(x): NA (a loaded model has no training data) 
    sampling error of the mean prediction: NA (a loaded model has no training data) 
    
    no in-sample information available (a model file does not keep it)
    
    held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()
                   yhat
       1.      11.78641
       2.      22.81038
       3.      17.65504
       4.      4.929971



{pstd}
The predictions agree bit for bit when the data agree bit for bit. The file {cmd:x_new.csv} has 15 significant digits, so the four numbers differ a little
from those of the saved model above: a value rounded across a split point gives a different prediction, in every language alike.{p_end}

{pstd}
Nearly every function of R's package has a counterpart in the other languages, under the same name in the style of the language. The few things that
only R has are listed, with the reasons, in {cmd:bindings/LANGUAGES.md} of the repository; the one kind of model among them is the experimental soft
splits. The packages, their documentation and this vignette for each language are in the folders of the repository named after the languages, and on
the website, {browse "https://kapelner.github.io/bartMachine/"}.{p_end}

{pstd}
{bf:Other packages.} A model keeps its whole posterior: every tree of every kept iteration, and the draws of σ². Besides the functions of the previous sections, the
package gives this posterior in several ways that let other software work with it:{p_end}

{p 4 6 2}- {cmd:predict, draws} returns the posterior draws of f(x) (probabilities for classification), {cmd:get_sigsqs} the draws of σ², and
{cmd:get_var_counts_over_chain} and {cmd:get_var_props_over_chain} the number, or proportion, of splits on each predictor in each draw.{p_end}
{p 4 6 2}- {cmd:extract_raw_node_data} returns the trees of a posterior draw as their nodes (split predictor, split value, leaf value, number of observations, and
so on), and {cmd:node_prediction_training_data} and {cmd:get_projection_weights} give the training observations in each leaf and the weights of the training
responses in each prediction.{p_end}
{p 4 6 2}- {cmd:bart_machine_save} writes all of the trees to a file whose layout is documented in {cmd:R/inst/model_file_format.md} of the repository.{p_end}

{pstd}
The draws can be passed to general tools for MCMC. Two visualization packages for R, bartMan (Inglis, Parnell and Hurley 2024) and bartXViz, read the
models of R's package directly and draw their trees, the importance of variables and their interactions, and Shapley values. They need R, so only R's
vignette shows them ({browse "https://kapelner.github.io/bartMachine/articles/bartMachine.html"}).{p_end}

{pstd}
{bf:AI assistants.} AI assistants and agents can use bartMachine through the Model Context Protocol (MCP), an open standard by which an assistant calls the functions of a
program. The server {cmd:bartmachine-mcp} comes in Python and in JavaScript, and R's package has one too. It is a program that the assistant starts
itself, whatever language you use, for example in Claude Code:{p_end}

    claude mcp add bartmachine -- uvx bartmachine-mcp
    claude mcp add bartmachine -- npx -y bartmachine-mcp

{pstd}
One of the two lines is enough: the first needs Python's tool uv, the second Node. The server offers the models of this page, predictions with
intervals, summaries, variable importance and selection, permutation tests, convergence diagnostics, partial dependence, cross-validation, and saving
and loading the model file. The folder {cmd:mcp} of the repository has the details. For assistants that write code, the repository has an Agent Skill
(folder {cmd:skills/bartmachine}) with tested recipes for the common tasks.{p_end}

{title:Discussion}

{pstd}
bartMachine implements Bayesian additive regression trees. Its goal is a fast, extensive and user-friendly implementation for a wide range of data
analysts, in the language that they use, and more visibility of BART for a broader audience. We hope to have provided organized, well-documented
open-source code, and we encourage the community to build on it.{p_end}

{pstd}
The package brings the engine of bartMachine to Stata with the same models, the same numbers and the same files as in every other language. Since the
original publication bartMachine has become much faster and has gained several chains with numerical convergence diagnostics, interaction constraints,
reproducible seeding on any number of cores and platforms, an engine in C++ that needs no other software, and a model file that every language reads.
Version 2.2.0 added a sparse prior on the split variables, draws of k, starts from good trees, splits on sets of levels and searches for
hyperparameters. Version 2.3.0 made the sparse prior and, for two classes, the draws of k the defaults, and added models for more than two classes,
causal effects, survival and other responses.{p_end}


{pstd}
{bf:Future work.} This section outlines what we plan to add. The versions and their order are a plan and may change; the file {cmd:ROADMAP.md} in the repository has the
details and the current state. New models will be optional: unless they are turned on, the engine will keep fitting the model described here.{p_end}

{pstd}
{bf:Done in version 2.3.0.} Causal effects, survival times, competing risks, recurrent events and responses with many zeros (see {it:Models built on the fits}); a linear part with random intercepts, censored and ordinal responses, heteroskedastic BART (Pratola et al. 2020) and Bayesian causal forests
(Hahn, Murray and Carvalho 2020); classification with more than two classes (Kindo, Wang and Peña 2016); quantile BART, errors from a
Dirichlet-process mixture, and log-linear trees for counts and for many classes; and the packages of the other languages.{p_end}

{pstd}
{bf:Better defaults (2.3.0).} Two options of version 2.2.0 did as well as the old defaults or better on nearly all of 35 simulated and real data sets:
the sparse Dirichlet prior, and for classification the draws of k. The study of {it:Calibration and other packages} confirmed it: they lowered the error
in all of its regression simulations and on most of its real classification data sets, with prediction intervals as well calibrated. So they are the
defaults since version 2.3.0. BART chains mix slowly (see {it:Multiple chains}), so for version 2.2.0 we also tried proposals that move a split value a
little (Pratola 2016) or draw it in proportion to its likelihood. They mixed better per iteration but not per second. We have no plans for particle
Gibbs samplers (Lakshminarayanan, Roy and Teh 2015): after a start with trees grown from the root (He, Yalov and Hahn 2019; He and Hahn 2023), runs 80
times as long lowered the RMSE by no more than 5%.{p_end}

{pstd}
{bf:Other kinds of trees (2.4.0).} Soft splits (Linero and Yang 2018), which suit smooth functions better, stay an experimental option of R's package,
the only one of its models that this package does not have.{p_end}

{pstd}
{bf:GPUs of all major vendors (2.3.0 and later).} Prediction passes every record down every tree of every posterior draw, which suits a graphics
processing unit (GPU). Since version 2.3.0 posterior means, posterior draws and credible intervals can be computed on a GPU. On one that computes in
double precision so can prediction intervals, the class probabilities and partial dependence of multiclass probit models, causal effects and
projection weights. This is off by default: {cmd:set_bart_machine_gpu} with "auto" turns it on, and {cmd:bart_machine_gpu_status} says which device was used,
or why it was the CPU. It needs a library that is not part of the package and that the user has to build; the folder {cmd:gpu} of the repository has the
sources and instructions. Without the library or a suitable GPU, and for small data, the CPU does the work. The code is written once, in CUDA, the
language of NVIDIA devices, and the compiler AdaptiveCpp translates it for the device that it finds when the program runs (Alpay and Heuveline 2026).
We have run it on an NVIDIA and an Intel device. On an Apple device, which computes in single precision only, we have run only a first version of the
prediction code, and we have not yet run any of it on an AMD device. Tests on these two, and libraries that need not be built by the user, are
planned.{p_end}

{pstd}
Building a model suits a GPU less. The Gibbs sampler updates one tree at a time, and each update needs the residuals left by the one before it, so the
updates of a chain cannot run at the same time. Each is also small: a few passes over the data, which for most data sets take less time than starting
a computation on a GPU. What runs in parallel is whole chains, for which a CPU with several cores is well suited. We measured what a tree update would
cost if only its passes over the data ran on a GPU, and it was not worthwhile, so models are always built on the CPU. For very large data sets a
sampler designed for a GPU reports large gains (Petrillo 2024), and we will examine whether that is worthwhile.{p_end}

{pstd}
{bf:The packages of the languages (2.4.0).} They offer the models of R's package but for soft splits, with its printed summaries, convergence
diagnostics, node functions and searches for hyperparameters. With version 2.4.0 they are to be published on the registries of the table in the
{it:Introduction}.{p_end}

{title:Replication}

{pstd}
bartMachine is released at {browse "https://github.com/kapelner/bartMachine"}, under the MIT license (versions of R's package before 1.4.3 were released under
the GPL-3). The results of the original article can be replicated with the scripts in the folder {cmd:bart_package_paper} of the repository. The numbers
and figures of this vignette were produced by the same engine as R's, with a seed for every model; the main study of {it:Calibration and other packages}
was run with a development version of 2.3.0 (commit {cmd:a5c75b0}), and the comparison on 35 data sets in {it:Future work} with the engine of 2.2.0.{p_end}

{title:Acknowledgments}

{pstd}
We thank Richard Berk, Andreas Buja, Zachary Cohen, Ed George, Alex Goldstein, Shane Jensen, Abba Krieger and Robert DeRubeis for helpful discussions.
We thank Simon Urbanek for his very generous help with the R package rJava, on which the versions of R's package before 2.0 were built. Adam Kapelner
acknowledges support from the National Science Foundation's Graduate Research Fellowship Program.{p_end}

{title:References}

{pstd}
Ahmadiankalati, M, H Boury, P Subbarao, W Lou, and Z Lu. 2024. "Bayesian Additive Regression Trees for Predicting Childhood Asthma in the CHILD Cohort
Study." {it:BMC Medical Research Methodology} 24 (1): 262. {browse "https://doi.org/10.1186/s12874-024-02376-2"}.{p_end}

{pstd}
Alam, E, and A R Linero. 2025. "A Unified Bayesian Nonparametric Framework for Ordinal, Survival, and Density Regression Using the Complementary
Log-Log Link." {browse "https://doi.org/10.48550/arXiv.2502.00606"}.{p_end}

{pstd}
Albert, J H, and S Chib. 1993. "<span class="nocase">Bayesian Analysis of Binary and Polychotomous Response Data</span>." {it:Journal of the American Statistical Association} 88 (422): 669–79. {browse "https://doi.org/10.1080/01621459.1993.10476321"}.{p_end}

{pstd}
Alpay, A, and V Heuveline. 2026. "AdaptiveCpp Portable CUDA: A SYCL-Compatible CUDA Compiler for CPUs and GPUs from Multiple Vendors." In {it:Proceedings of the International Workshop on OpenCL and SYCL}, 1–12. Association for Computing Machinery. {browse "https://doi.org/10.1145/3811257.3811262"}.{p_end}

{pstd}
Asimovic, N, R K Ditlmann, and C Samii. 2024. "Estimating the Effect of Intergroup Contact over Years: Evidence from a Youth Program in Israel."
{it:Political Science Research and Methods} 12 (3): 475–93. {browse "https://doi.org/10.1017/psrm.2024.8"}.{p_end}

{pstd}
Austin, P C. 2009. "Balance Diagnostics for Comparing the Distribution of Baseline Covariates Between Treatment Groups in Propensity-Score Matched
Samples." {it:Statistics in Medicine} 28 (25): 3083–3107. {browse "https://doi.org/10.1002/sim.3697"}.{p_end}

{pstd}
Bache, K, and M Lichman. 2013. "UCI Machine Learning Repository." University of California, Irvine, School of Information; Computer
Sciences. {browse "https://archive.ics.uci.edu/ml"}.{p_end}

{pstd}
Bergstra, J, and Y Bengio. 2012. "Random Search for Hyper-Parameter Optimization." {it:Journal of Machine Learning Research} 13:
281–305. {browse "https://jmlr.org/papers/v13/bergstra12a.html"}.{p_end}

{pstd}
Besag, J, and P Clifford. 1991. "Sequential Monte Carlo p-Values." {it:Biometrika} 78 (2): 301–4. {browse "https://doi.org/10.1093/biomet/78.2.301"}.{p_end}

{pstd}
Blackman, D, and S Vigna. 2021. "Scrambled Linear Pseudorandom Number Generators." {it:ACM Transactions on Mathematical Software} 47 (4):
1–32. {browse "https://doi.org/10.1145/3460772"}.{p_end}

{pstd}
Blanchard, S J, T J Noseworthy, E Pancer, and M Poole. 2023. "Extraction of Visual Information to Predict Crowdfunding Success." {it:Production and Operations Management} 32 (12): 4172–89. {browse "https://doi.org/10.1111/poms.14083"}.{p_end}

{pstd}
Blattenberger, G, and R Fowles. 2014. "Avalanche Forecasting: Using Bayesian Additive Regression Trees (BART)." In {it:Demand for Communications Services – Insights and Perspectives}, 211–27. Springer-Verlag.{p_end}

{pstd}
Bleich, J, A Kapelner, S T Jensen, and E I George. 2014. "Variable Selection for BART: An Application to Gene Regulation." {it:The Annals of Applied Statistics} 8 (3): 1750–81. {browse "https://doi.org/10.1214/14-aoas755"}.{p_end}

{pstd}
Breiman, L. 2001. "Statistical Modeling: The Two Cultures." {it:Statistical Science} 16 (3): 199–231. {browse "https://doi.org/10.1214/ss/1009213726"}.{p_end}

{pstd}
Chen, H, N Sachdeva, Z Huang, B van der Holst, W Manchester, A Jivani, S Zou, Y Chen, X Huan, and G Toth. 2025. "Decent Estimate of CME Arrival Time
from a Data-Assimilated Ensemble in the Alfvén Wave Solar Atmosphere Model (DECADE-AWSoM)." {it:Space Weather} 23 (1):
e2024SW004165. {browse "https://doi.org/10.1029/2024sw004165"}.{p_end}

{pstd}
Chen, T, J Lehr, O Lavrova, and M Martinez-Ramon. 2016. "Distribution-Level Peak Load Prediction Based on Bayesian Additive Regression Trees." In
{it:2016 IEEE Power and Energy Society General Meeting}, 1–5. {browse "https://doi.org/10.1109/pesgm.2016.7741565"}.{p_end}

{pstd}
Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." {it:The Annals of Applied Statistics} 4 (1):
266–98. {browse "https://doi.org/10.1214/09-aoas285"}.{p_end}

{pstd}
Chipman, H A, and R E McCulloch. 2016. {it:BayesTree: Bayesian Additive Regression Trees}. {browse "https://CRAN.R-project.org/package=BayesTree"}.{p_end}

{pstd}
Cohen, Z D, T T Kim, H L Van, J J M Dekker, and E Driessen. 2020. "A Demonstration of a Multi-Method Variable Selection Approach for Treatment
Selection: Recommending Cognitive-Behavioral Versus Psychodynamic Therapy for Mild to Moderate Adult Depression." {it:Psychotherapy Research} 30 (2):
137–50. {browse "https://doi.org/10.1080/10503307.2018.1563312"}.{p_end}

{pstd}
Cowles, M K. 1996. "Accelerating Monte Carlo Markov Chain Convergence for Cumulative-Link Generalized Linear Models." {it:Statistics and Computing} 6
(2): 101–11. {browse "https://doi.org/10.1007/BF00162520"}.{p_end}

{pstd}
Dagum, L, and R Menon. 1998. "OpenMP: An Industry Standard API for Shared-Memory Programming." {it:IEEE Computational Science and Engineering} 5 (1):
46–55. {browse "https://doi.org/10.1109/99.660313"}.{p_end}

{pstd}
Damien, P, P Dellaportas, NG Polson, and DA Stephens. 2013. {it:Bayesian Theory and Applications}. 1st ed. Oxford University Press.{p_end}

{pstd}
Davidson, R, and E Flachaire. 2008. "The Wild Bootstrap, Tamed at Last." {it:Journal of Econometrics} 146 (1):
162–69. {browse "https://doi.org/10.1016/j.jeconom.2008.08.003"}.{p_end}

{pstd}
Dehghani, N L, S Zamanian, and A Shafieezadeh. 2021. "Adaptive Network Reliability Analysis: Methodology and Applications to Power Grid." {it:Reliability Engineering & System Safety} 216: 107973. {browse "https://doi.org/10.1016/j.ress.2021.107973"}.{p_end}

{pstd}
Deshpande, S K. 2025. "<span class="nocase">flexBART</span>: Flexible Bayesian Regression Trees with Categorical Predictors." {it:Journal of Computational and Graphical Statistics} 34 (3): 1117–26. {browse "https://doi.org/10.1080/10618600.2024.2431072"}.{p_end}

{pstd}
Deshpande, S K, G Perrett, R Yee, C Balocchi, and J Hill. 2026. {it:<span class="nocase">flexBART</span>}. {browse "https://CRAN.R-project.org/package=flexBART"}.{p_end}

{pstd}
Ding, Y, and J S Simonoff. 2010. "<span class="nocase">An Investigation of Missing Data Methods for Classification Trees Applied to Binary Response
Data</span>." {it:Journal of Machine Learning Research} 11: 131–70.{p_end}

{pstd}
Dorie, V, H A Chipman, and R E McCulloch. 2026. {it:<span class="nocase">dbarts</span>: Discrete Bayesian Additive Regression Trees Sampler}. {browse "https://CRAN.R-project.org/package=dbarts"}.{p_end}

{pstd}
Dorie, V, G Perrett, J L Hill, and B Goodrich. 2022. "Stan and BART for Causal Inference: Estimating Heterogeneous Treatment Effects Using the Power
of Stan and the Flexibility of Machine Learning." {it:Entropy} 24 (12): 1782. {browse "https://doi.org/10.3390/e24121782"}.{p_end}

{pstd}
Durbin, James, and Geoffrey S. Watson. 1950. "Testing for Serial Correlation in Least Squares Regression. I." {it:Biometrika} 37 (3/4):
409–28. {browse "https://doi.org/10.2307/2332391"}.{p_end}

{pstd}
Eddelbuettel, D, and R François. 2011. "Rcpp: Seamless R and C++ Integration." {it:Journal of Statistical Software} 40 (8):
1–18. {browse "https://doi.org/10.18637/jss.v040.i08"}.{p_end}

{pstd}
Eliashberg, J. 2010. "Green-Lighting Movie Scripts: Revenue Forecasting and Risk Management." PhD thesis, University of Pennsylvania.{p_end}

{pstd}
Fischer, S F, L Harutyunyan, M Feurer, and B Bischl. 2023. "OpenML-CTR23 – a Curated Tabular Regression Benchmarking Suite." In {it:AutoML Conference 2023 (Workshop)}. {browse "https://www.openml.org/s/353"}.{p_end}

{pstd}
Freedman, D, and D Lane. 1983. "A Nonstochastic Interpretation of Reported Significance Levels." {it:Journal of Business & Economic Statistics} 1 (4):
292–98. {browse "https://doi.org/10.1080/07350015.1983.10509354"}.{p_end}

{pstd}
Friedman, J H. 1991. "Multivariate Adaptive Regression Splines." {it:The Annals of Statistics} 19: 1–67. {browse "https://doi.org/10.1214/aos/1176347963"}.{p_end}

{pstd}
———. 2001. "Greedy Function Approximation: A Gradient Boosting Machine." {it:The Annals of Statistics} 29 (5):
1189–1232. {browse "https://doi.org/10.1214/aos/1013203451"}.{p_end}

{pstd}
———. 2002. "Stochastic Gradient Boosting." {it:Computational Statistics & Data Analysis} 38 (4): 367–78. {browse "https://doi.org/10.1016/s0167-9473(01)00065-2"}.{p_end}

{pstd}
Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. {it:Bayesian Data Analysis}. 2nd ed. Chapman & Hall / CRC.{p_end}

{pstd}
Gelman, A, X L Meng, and H Stern. 1996. "Posterior Predictive Assessment of Model Fitness via Realized Discrepancies." {it:Statistica Sinica} 6 (4):
733–60.{p_end}

{pstd}
Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." {it:IEEE Transaction on Pattern Analysis and Machine Intelligence} 6: 721–41. {browse "https://doi.org/10.1109/tpami.1984.4767596"}.{p_end}

{pstd}
George, E, P Laud, B Logan, R McCulloch, and R Sparapani. 2019. "Fully Nonparametric Bayesian Additive Regression Trees." In {it:Topics in Identification, Limited Dependent Variables, Partial Observability, Experimentation, and Flexible Modeling: Part b}, 40B:89–110. Advances in
Econometrics. Emerald. {browse "https://doi.org/10.1108/S0731-90532019000040B006"}.{p_end}

{pstd}
Geweke, J. 1992. "Evaluating the Accuracy of Sampling-Based Approaches to the Calculation of Posterior Moments." In {it:Bayesian Statistics 4}, edited by
J M Bernardo, J O Berger, A P Dawid, and A F M Smith, 169–93. Oxford University Press.{p_end}

{pstd}
Gneiting, T, F Balabdaoui, and A E Raftery. 2007. "Probabilistic Forecasts, Calibration and Sharpness." {it:Journal of the Royal Statistical Society B}
69 (2): 243–68. {browse "https://doi.org/10.1111/j.1467-9868.2007.00587.x"}.{p_end}

{pstd}
Goodwin, D J, D A Kane, K Dhakal, K R Covey, C Bettigole, J Hanle, J A Ortega-S., H L Perotto-Baldivieso, W E Fox, and D R Tolleson. 2022. "Can
Low-Cost, Handheld Spectroscopy Tools Coupled with Remote Sensing Accurately Estimate Soil Organic Carbon in Semi-Arid Grazing Lands?" {it:Soil Systems}
6 (2): 38. {browse "https://doi.org/10.3390/soilsystems6020038"}.{p_end}

{pstd}
Graf, E, C Schmoor, W Sauerbrei, and M Schumacher. 1999. "Assessment and Comparison of Prognostic Classification Schemes for Survival Data."
{it:Statistics in Medicine} 18 (17–18): 2529–45.{p_end}

{pstd}
Hahn, P R, J S Murray, and C M Carvalho. 2020. "Bayesian Regression Tree Models for Causal Inference: Regularization, Confounding, and Heterogeneous
Effects (with Discussion)." {it:Bayesian Analysis} 15 (3): 965–1056. {browse "https://doi.org/10.1214/19-BA1195"}.{p_end}

{pstd}
Harrell, F E, K L Lee, and D B Mark. 1996. "Multivariable Prognostic Models: Issues in Developing Models, Evaluating Assumptions and Adequacy, and
Measuring and Reducing Errors." {it:Statistics in Medicine} 15 (4): 361–87.{p_end}

{pstd}
Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." {it:Statistical Science} 15 (3): 196–213. {browse "https://doi.org/10.1214/ss/1009212815"}.{p_end}

{pstd}
Hastings, W K. 1970. "<span class="nocase">Monte Carlo Sampling Methods Using Markov Chains and Their Applications</span>." {it:Biometrika} 57 (1):
97–109. {browse "https://doi.org/10.2307/2334940"}.{p_end}

{pstd}
He, J, and P R Hahn. 2023. "Stochastic Tree Ensembles for Regularized Nonlinear Regression." {it:Journal of the American Statistical Association} 118
(541): 551–70. {browse "https://doi.org/10.1080/01621459.2021.1942012"}.{p_end}

{pstd}
He, J, S Yalov, and P R Hahn. 2019. "XBART: Accelerated Bayesian Additive Regression Trees." In {it:Proceedings of the 22nd International Conference on Artificial Intelligence and Statistics}, 89:1130–38. Proceedings of Machine Learning Research. {browse "https://proceedings.mlr.press/v89/he19a.html"}.{p_end}

{pstd}
Hemerik, J, J J Goeman, and L Finos. 2020. "Robust Testing in Generalized Linear Models by Sign Flipping Score Contributions." {it:Journal of the Royal Statistical Society: Series B} 82 (3): 841–64. {browse "https://doi.org/10.1111/rssb.12369"}.{p_end}

{pstd}
Herren, D, R Hahn, J Murray, C Carvalho, and J He. 2026. {it:<span class="nocase">stochtree</span>: Stochastic Tree Ensembles (XBART and BART) for Supervised Learning and Causal Inference}. {browse "https://CRAN.R-project.org/package=stochtree"}.{p_end}

{pstd}
Hill, J L. 2011. "Bayesian Nonparametric Modeling for Causal Inference." {it:Journal of Computational and Graphical Statistics} 20 (1):
217–40. {browse "https://doi.org/10.1198/jcgs.2010.08162"}.{p_end}

{pstd}
Hill, J, and Y S Su. 2013. "Assessing Lack of Common Support in Causal Inference Using Bayesian Nonparametrics: Implications for Evaluating the Effect
of Breastfeeding on Children's Cognitive Outcomes." {it:The Annals of Applied Statistics} 7 (3): 1386–1420. {browse "https://doi.org/10.1214/13-AOAS630"}.{p_end}

{pstd}
Inglis, A, A Parnell, and C Hurley. 2024a. {it:<span class="nocase">bartMan</span>: Create Visualisations for BART Models}. {browse "https://CRAN.R-project.org/package=bartMan"}.{p_end}

{pstd}
———. 2024b. "Visualisations for Bayesian Additive Regression Trees." {it:Journal of Data Science, Statistics, and Visualisation} 4 (1).{p_end}

{pstd}
Jamieson, K, and A Talwalkar. 2016. "Non-Stochastic Best Arm Identification and Hyperparameter Optimization." In {it:Proceedings of the 19th International Conference on Artificial Intelligence and Statistics}, 51:240–48. PMLR. {browse "https://proceedings.mlr.press/v51/jamieson16.html"}.{p_end}

{pstd}
Jones, D R, M Schonlau, and W J Welch. 1998. "Efficient Global Optimization of Expensive Black-Box Functions." {it:Journal of Global Optimization} 13
(4): 455–92. {browse "https://doi.org/10.1023/A:1008306431147"}.{p_end}

{pstd}
Kapelner, A, and J Bleich. 2015. "Prediction with Missing Data via Bayesian Additive Regression Trees." {it:Canadian Journal of Statistics} 43 (2):
224–39. {browse "https://doi.org/10.1002/cjs.11248"}.{p_end}

{pstd}
———. 2016. "<span class="nocase">bartMachine</span>: Machine Learning with Bayesian Additive Regression Trees." {it:Journal of Statistical Software} 70
(4): 1–40. {browse "https://doi.org/10.18637/jss.v070.i04"}.{p_end}

{pstd}
Kibler, D F, D W Aha, and M K Albert. 1989. "Instance Based Prediction of Real Valued Attributes." {it:Computational Intelligence}
5: 51. {browse "https://doi.org/10.1111/j.1467-8640.1989.tb00315.x"}.{p_end}

{pstd}
Kindo, B P, H Wang, T Hanson, and E A Peña. 2016. "Bayesian Quantile Additive Regression Trees." {it:arXiv Preprint arXiv:1607.02676}.{p_end}

{pstd}
Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." {it:Stat} 5 (1):
119–31. {browse "https://doi.org/10.1002/sta4.110"}.{p_end}

{pstd}
Koenker, Roger. 1981. "A Note on Studentizing a Test for Heteroscedasticity." {it:Journal of Econometrics} 17 (1):
107–12. {browse "https://doi.org/10.1016/0304-4076(81)90062-2"}.{p_end}

{pstd}
Kozumi, H, and G Kobayashi. 2011. "Gibbs Sampling Methods for Bayesian Quantile Regression." {it:Journal of Statistical Computation and Simulation} 81
(11): 1565–78. {browse "https://doi.org/10.1080/00949655.2010.496117"}.{p_end}

{pstd}
Küfner, B, J W Sakshaug, and S Zins. 2022. "Analysing Establishment Survey Non-Response Using Administrative Data and Machine Learning." {it:Journal of the Royal Statistical Society A} 185 (Supplement 2): S310–42. {browse "https://doi.org/10.1111/rssa.12942"}.{p_end}

{pstd}
Lakshminarayanan, B, D M Roy, and Y W Teh. 2015. "Particle Gibbs for Bayesian Additive Regression Trees." In {it:Proceedings of the 18th International Conference on Artificial Intelligence and Statistics}, 38:553–61. Proceedings of Machine Learning
Research. {browse "https://proceedings.mlr.press/v38/lakshminarayanan15.html"}.{p_end}

{pstd}
Lee, D, and E Lee. 2026. {it:<span class="nocase">bartXViz</span>: Visualization of BART and BARP Using SHAP}. {browse "https://CRAN.R-project.org/package=bartXViz"}.{p_end}

{pstd}
Liaw, A, and M Wiener. 2002. "Classification and Regression by <span class="nocase">randomForest</span>." {it:R News} 2 (3):
18–22. {browse "https://CRAN.R-project.org/doc/Rnews/"}.{p_end}

{pstd}
Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." {it:Journal of the American Statistical Association} 113 (522): 626–36. {browse "https://doi.org/10.1080/01621459.2016.1264957"}.{p_end}

{pstd}
Linero, A R, D Sinha, and S R Lipsitz. 2020. "Semiparametric Mixed-Scale Models Using Shared Bayesian Forests." {it:Biometrics} 76 (1):
131–44. {browse "https://doi.org/10.1111/biom.13107"}.{p_end}

{pstd}
Linero, A R, and Y Yang. 2018. "Bayesian Regression Tree Ensembles That Adapt to Smoothness and Sparsity." {it:Journal of the Royal Statistical Society, Series B} 80 (5): 1087–1110. {browse "https://doi.org/10.1111/rssb.12293"}.{p_end}

{pstd}
Liu, R Y. 1988. "Bootstrap Procedures Under Some Non-I.I.D. Models." {it:The Annals of Statistics} 16 (4):
1696–1708. {browse "https://doi.org/10.1214/aos/1176351062"}.{p_end}

{pstd}
Ljung, Greta M., and George E. P. Box. 1978. "On a Measure of Lack of Fit in Time Series Models." {it:Biometrika} 65 (2):
297–303. {browse "https://doi.org/10.1093/biomet/65.2.297"}.{p_end}

{pstd}
Mammen, E. 1993. "Bootstrap and Wild Bootstrap for High Dimensional Linear Models." {it:The Annals of Statistics} 21 (1):
255–85. {browse "https://doi.org/10.1214/aos/1176349025"}.{p_end}

{pstd}
McCulloch, R E, N G Polson, and P E Rossi. 2000. "A Bayesian Analysis of the Multinomial Probit Model with Fully Identified Parameters." {it:Journal of Econometrics} 99 (1): 173–93. {browse "https://doi.org/10.1016/S0304-4076(00)00034-8"}.{p_end}

{pstd}
Meyer, H, and E Pebesma. 2021. "Predicting into Unknown Space? Estimating the Area of Applicability of Spatial Prediction Models." {it:Methods in Ecology and Evolution} 12 (9): 1620–33. {browse "https://doi.org/10.1111/2041-210X.13650"}.{p_end}

{pstd}
Moran, Patrick A. P. 1950. "Notes on Continuous Stochastic Phenomena." {it:Biometrika} 37 (1/2): 17–23. {browse "https://doi.org/10.2307/2332142"}.{p_end}

{pstd}
Murray, J S. 2021. "Log-Linear Bayesian Additive Regression Trees for Multinomial Logistic and Count Regression Models." {it:Journal of the American Statistical Association} 116 (534): 756–69. {browse "https://doi.org/10.1080/01621459.2020.1813587"}.{p_end}

{pstd}
Neyman, J. 1937. "‘Smooth Test' for Goodness of Fit." {it:Skandinavisk Aktuarietidskrift} 20 (3–4):
149–99. {browse "https://doi.org/10.1080/03461238.1937.10404821"}.{p_end}

{pstd}
Olson, R S, W La Cava, P Orzechowski, R J Urbanowicz, and J H Moore. 2017. "PMLB: A Large Benchmark Suite for Machine Learning Evaluation and
Comparison." {it:BioData Mining} 10: 36. {browse "https://doi.org/10.1186/s13040-017-0154-4"}.{p_end}

{pstd}
Petrillo, G. 2024. "Very Fast Bayesian Additive Regression Trees on GPU." {browse "https://doi.org/10.48550/arXiv.2410.23244"}.{p_end}

{pstd}
Phipson, B, and G K Smyth. 2010. "Permutation P-Values Should Never Be Zero: Calculating Exact P-Values When Permutations Are Randomly Drawn."
{it:Statistical Applications in Genetics and Molecular Biology} 9 (1): Article 39. {browse "https://doi.org/10.2202/1544-6115.1585"}.{p_end}

{pstd}
Pratola, M T. 2016. "Efficient Metropolis–Hastings Proposal Mechanisms for Bayesian Regression Tree Models." {it:Bayesian Analysis} 11 (3):
885–911. {browse "https://doi.org/10.1214/16-BA999"}.{p_end}

{pstd}
Pratola, M T, H A Chipman, E I George, and R E McCulloch. 2020. "Heteroscedastic BART via Multiplicative Regression Trees." {it:Journal of Computational and Graphical Statistics} 29 (2): 405–17. {browse "https://doi.org/10.1080/10618600.2019.1677243"}.{p_end}

{pstd}
Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.{p_end}

{pstd}
Quiroga, M, P G Garay, J M Alonso, J M Loyola, and O A Martin. 2022. "Bayesian Additive Regression Trees for Probabilistic Programming." {it:arXiv Preprint}. {browse "https://doi.org/10.48550/arXiv.2206.03619"}.{p_end}

{pstd}
R Core Team. 2016. {it:R: A Language and Environment for Statistical Computing}. Vienna, Austria: R Foundation for Statistical
Computing. {browse "https://www.R-project.org/"}.{p_end}

{pstd}
Schwartz, M H, A J Ries, A G Georgiadis, and H Kainz. 2024. "Demonstrating the Utility of Instrumented Gait Analysis in the Treatment of Children with
Cerebral Palsy." {it:PLOS ONE} 19 (4): e0301230. {browse "https://doi.org/10.1371/journal.pone.0301230"}.{p_end}

{pstd}
Sparapani, R A, B R Logan, R E McCulloch, and P W Laud. 2016. "Nonparametric Survival Analysis Using Bayesian Additive Regression Trees (BART)."
{it:Statistics in Medicine} 35 (16): 2741–53. {browse "https://doi.org/10.1002/sim.6893"}.{p_end}

{pstd}
———. 2020. "Nonparametric Competing Risks Analysis Using Bayesian Additive Regression Trees." {it:Statistical Methods in Medical Research} 29 (1):
57–77. {browse "https://doi.org/10.1177/0962280218822140"}.{p_end}

{pstd}
Sparapani, R A, L E Rein, S S Tarima, T A Jackson, and J R Meurer. 2020. "Non-Parametric Recurrent Events Analysis with BART and an Application to the
Hospital Admissions of Patients with Diabetes." {it:Biostatistics} 21 (1): 69–85. {browse "https://doi.org/10.1093/biostatistics/kxy032"}.{p_end}

{pstd}
Sparapani, R, C Spanbauer, and R E McCulloch. 2021. "Nonparametric Machine Learning and Efficient Computation with Bayesian Additive Regression Trees:
The BART R Package." {it:Journal of Statistical Software} 97 (1): 1–66. {browse "https://doi.org/10.18637/jss.v097.i01"}.{p_end}

{pstd}
Spiegelhalter, D J. 1986. "Probabilistic Prediction in Patient Management and Clinical Trials." {it:Statistics in Medicine} 5 (5):
421–33. {browse "https://doi.org/10.1002/sim.4780050506"}.{p_end}

{pstd}
Steiner, H E, J B Giles, H K Patterson, J Feng, N El Rouby, K Claudio, L R Marcatto, et al. 2021. "Machine Learning for Prediction of Stable Warfarin
Dose in US Latinos and Latin Americans." {it:Frontiers in Pharmacology} 12: 749786. {browse "https://doi.org/10.3389/fphar.2021.749786"}.{p_end}

{pstd}
Sun, Q, A Burrell, K Barrett, E Kukavskaya, L Buryak, J Kaduk, and R Baxter. 2021. "Climate Variability May Delay Post-Fire Recovery of Boreal Forest
in Southern Siberia, Russia." {it:Remote Sensing} 13 (12): 2247. {browse "https://doi.org/10.3390/rs13122247"}.{p_end}

{pstd}
Taddy, M A, R B Gramacy, and N G Polson. 2011. "<span class="nocase">Dynamic Trees for Learning and Design</span>." {it:Journal of the American Statistical Association} 106 (493): 109–23. {browse "https://doi.org/10.1198/jasa.2011.ap09769"}.{p_end}

{pstd}
Tan, Y S, O Ronen, T Saarinen, and B Yu. 2024. "On the Computational Efficiency of Bayesian Additive Regression Trees: An Asymptotic
Analysis." {browse "https://doi.org/10.48550/arXiv.2406.19958"}.{p_end}

{pstd}
Touzani, S, J Granderson, D Jump, and D Rebello. 2019. "Evaluation of Methods to Assess the Uncertainty in Estimated Energy Savings." {it:Energy and Buildings} 193: 216–25. {browse "https://doi.org/10.1016/j.enbuild.2019.03.041"}.{p_end}

{pstd}
Twala, B, M Jones, and D J Hand. 2008. "<span class="nocase">Good Methods for Coping with Missing Data in Decision Trees</span>." {it:Pattern Recognition Letters} 29 (7): 950–56. {browse "https://doi.org/10.1016/j.patrec.2008.01.010"}.{p_end}

{pstd}
Urbanek, S. 2026. {it:<span class="nocase">rJava</span>: Low-Level R to Java Interface}. {browse "https://doi.org/10.32614/CRAN.package.rJava"}.{p_end}

{pstd}
VanderWeele, T J, and O A Arah. 2011. "Bias Formulas for Sensitivity Analysis of Unmeasured Confounding for General Outcomes, Treatments, and
Confounders." {it:Epidemiology} 22 (1): 42–52. {browse "https://doi.org/10.1097/EDE.0b013e3181f74493"}.{p_end}

{pstd}
Vehtari, A, A Gelman, and J Gabry. 2017. "Practical Bayesian Model Evaluation Using Leave-One-Out Cross-Validation and WAIC." {it:Statistics and Computing} 27 (5): 1413–32. {browse "https://doi.org/10.1007/s11222-016-9696-4"}.{p_end}

{pstd}
Vehtari, A, A Gelman, D Simpson, B Carpenter, and P-C Bürkner. 2021. "Rank-Normalization, Folding, and Localization: An Improved R̂ for Assessing
Convergence of MCMC." {it:Bayesian Analysis} 16 (2): 667–718. {browse "https://doi.org/10.1214/20-BA1221"}.{p_end}

{pstd}
White, Halbert. 1980. "A Heteroskedasticity-Consistent Covariance Matrix Estimator and a Direct Test for Heteroskedasticity." {it:Econometrica} 48 (4):
817–38. {browse "https://doi.org/10.2307/1912934"}.{p_end}

{pstd}
Wright, M N, and A Ziegler. 2017. "<span class="nocase">ranger</span>: A Fast Implementation of Random Forests for High Dimensional Data in C++ and
R." {it:Journal of Statistical Software} 77 (1): 1–17. {browse "https://doi.org/10.18637/jss.v077.i01"}.{p_end}

{pstd}
Wu, C F J. 1986. "Jackknife, Bootstrap and Other Resampling Methods in Regression Analysis." {it:The Annals of Statistics} 14 (4):
1261–95. {browse "https://doi.org/10.1214/aos/1176350142"}.{p_end}

{pstd}
Xu, Y, J Hogan, M Daniels, R Kantor, and A Mwangi. 2025. "Augmentation Samplers for Multinomial Probit Bayesian Additive Regression Trees." {it:Journal of Computational and Graphical Statistics} 34 (2): 498–508. {browse "https://doi.org/10.1080/10618600.2024.2388605"}.{p_end}

{pstd}
Yang, Y, H J Wang, and X He. 2016. "Posterior Inference in Bayesian Quantile Regression with Asymmetric Laplace Likelihood." {it:International Statistical Review} 84 (3): 327–44. {browse "https://doi.org/10.1111/insr.12114"}.{p_end}

{pstd}
Zhou, Q, and J Liu. 2008. "Extracting Sequence Features to Predict Protein-DNA Interactions: A Comparative Study." {it:Nucleic Acids Research} 36 (12):
4137–48. {browse "https://doi.org/10.1093/nar/gkn361"}.{p_end}


{title:Also see}

{pstd}
{help bartmachine}; the theory:
{browse "https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md":bartmachine_vignette_theory.md}{p_end}
