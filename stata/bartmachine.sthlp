{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{vieweralsosee "bartmachine postestimation" "help bartmachine##postestimation"}{...}
{viewerjumpto "Syntax" "bartmachine##syntax"}{...}
{viewerjumpto "Description" "bartmachine##description"}{...}
{viewerjumpto "Options" "bartmachine##options"}{...}
{viewerjumpto "Postestimation" "bartmachine##postestimation"}{...}
{viewerjumpto "Examples" "bartmachine##examples"}{...}
{viewerjumpto "Stored results" "bartmachine##results"}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux, where its test suite passes; not yet tried in Stata 16 to 18, on Windows or on macOS.}
Please report what fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 20 22 2}{...}
{p2col:{cmd:bartmachine} {hline 2}}Bayesian additive regression trees (BART) for regression and classification{p_end}
{p2colreset}{...}


{marker syntax}{...}
{title:Syntax}

{p 8 20 2}
{cmd:bartmachine} {depvar} {it:predictors} {ifin} [{cmd:,} {it:options}]

{p 8 20 2}
{cmd:bartmachine} [{cmd:,} {opt prob:rule(#)}]    (replay: the results of the last model again)

{p 8 20 2}
{cmd:bartmachine, setup}    (checks that Stata, its Python and the Python package {cmd:bartmachine} work together)

{pstd}
{it:predictors} is a list of variables. A variable written as {cmd:i.}{it:varname} is a factor; a string variable is always a factor.
Variable lists such as {cmd:x1-x5} and {cmd:x*} are understood. Other factor-variable operators ({cmd:c.}, {cmd:#}, {cmd:ib2.}) and
time-series operators are not.

{pstd}
Typed without arguments, {cmd:bartmachine} shows the last model again.

{synoptset 34 tabbed}{...}
{synopthdr}
{synoptline}
{syntab:Model}
{synopt:{opt classification}}{depvar} has two values, the classes; the probability of the larger one is modelled{p_end}
{synopt:{opt positive(#)}}with {opt classification}: the value of {depvar} whose probability is modelled{p_end}
{synopt:{opt method(name)}}with {opt classification} and three or more values: {cmd:probit_independent} (the default), {cmd:sequential} or {cmd:probit}{p_end}
{synopt:{opt classorder(numlist)}}the sequential method: the classes in the order of its binary models{p_end}
{synopt:{opt referenceclass(#)}}the probit method: the class whose utility is 0{p_end}
{synopt:{opt usemissing}}let the trees send missing values left or right; without it missing predictors are an error{p_end}
{synopt:{opt missingindicators}}with {opt usemissing}: also add a feature that says where each predictor is missing{p_end}

{syntab:Sampler}
{synopt:{opt trees(#)}}number of trees in the sum{p_end}
{synopt:{opt burnin(#)}}first iterations of every chain, which are dropped{p_end}
{synopt:{opt samples(#)}}posterior draws that are kept, in all chains together. By default 1500 for classification with a sampled k ({opt samplek}), else 1000{p_end}
{synopt:{opt chains(#)}}independent chains; 0: one per thread{p_end}
{synopt:{opt thin(#)}}keep every #th draw of a chain{p_end}
{synopt:{opt seed(#)}}seed of the random numbers; without it every fit differs{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt dispersedstarts}}start the chains from trees drawn from the prior{p_end}
{synopt:{opt warmstart(#)}}so many burn-in iterations build every tree anew from its root{p_end}
{synopt:{opt keepleafyavg}}the kept trees also hold the average response in every leaf, for {helpb bartmachine_nodes}; changes no draw{p_end}
{synopt:{opt mhprobsteps(# # #)}}how often the sampler tries to grow, prune and change a tree: three weights{p_end}
{synopt:{opt changeanynode}}the change step may alter any split and not only the lowest ones{p_end}

{syntab:Prior}
{synopt:{opt alpha(#)}}base of the prior probability that a node is split{p_end}
{synopt:{opt beta(#)}}how fast that probability falls with the depth of the node{p_end}
{synopt:{opt k(#)}}shrinkage of the leaf values: larger is smoother{p_end}
{synopt:{opt samplek}}draw the shrinkage along with the trees; {opt k(#)} is the start. By default the engine draws it for classifications only; {opt nosamplek} never{p_end}
{synopt:{opt q(#)}}quantile of the prior of sigma^2 at which the estimate from the data is put (regression){p_end}
{synopt:{opt nu(#)}}degrees of freedom of the prior of sigma^2 (regression){p_end}
{synopt:{opt ssqy(string)}}the estimate for the prior of sigma^2: {cmd:mse} of a linear regression, or {cmd:var}, the variance of {depvar}{p_end}
{synopt:{opt sigsqest(#)}}that estimate itself, on the scale of {depvar}{p_end}

{syntab:Splits}
{synopt:{opt numcuts(#)}}split values from a grid of so many in the range of a predictor; 0: those of the data{p_end}
{synopt:{opt factororders(#)}}split a factor of many levels by so many random orders of its levels; 0: an indicator per level{p_end}
{synopt:{opt sparse}}learn which predictors to split on (Linero's sparse Dirichlet prior), for many predictors of which few matter; on by default since engine 2.3.0, {opt nosparse} turns it off{p_end}
{synopt:{opth covpriorvec(numlist)}}a weight per predictor, in their order: how often it is proposed for a split{p_end}
{synopt:{opt interactionconstraints(groups)}}groups of predictors that may interact, separated by commas: {cmd:interactionconstraints(x1 x2, x3 g)}{p_end}

{syntab:Reporting}
{synopt:{opt name(name)}}the name under which the model is kept in memory; default {cmd:bartmachine}{p_end}
{synopt:{opt array(#)}}R's {cmd:bartMachineArr(fit, R = #)}: the model and #-1 more of the same data and options with other trees, bit for bit as R's, kept as {it:name}, {it:name}{cmd:_2}, ...; {cmd:predict} {it:newvar}{cmd:, average(`e(arr)')} averages their predictions{p_end}
{synopt:{opt nolog}}do not show the progress of the sampler{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase: they are read by the package's Python module and cannot be abbreviated.
An on/off option of the engine can be turned off with {cmd:no} before its name, for example {cmd:nosparse}.{p_end}
{p 4 6 2}
An option that is not given has the default of the engine. With engine 2.3.0 these are trees(50), burnin(250), samples(0) (which stands for 1500 draws for classification with a sampled k and 1000 otherwise), alpha(0.95), beta(2),
k(2), q(0.9), nu(3), chains(0), thin(1), numcuts(0), warmstart(0), factororders(0), mhprobsteps(2.5 2.5 4) and ssqy(mse). The list of the engine
that is installed is shown by {cmd:python: import bartmachine; print(bartmachine.default_options())}.{p_end}


{marker description}{...}
{title:Getting started}

{pstd}
{cmd:bartmachine} needs Stata 16 or later and Python 3.11 or later with the Python package {cmd:bartmachine}, of the same major.minor as this
package (2.3, the engine of bartMachine 2.3):{p_end}

{phang2}1. {cmd:python query} shows the Python that Stata uses, {cmd:python search} the Pythons it can find, and
{cmd:python set exec "}{it:/full/path/to/python}{cmd:", permanently} chooses one (then restart Stata). Without a Python, install one from
python.org or with the system's package manager.{p_end}
{phang2}2. In a terminal (not in Stata), install the package into that Python: {cmd:"}{it:/full/path/to/python}{cmd:" -m pip install "bartmachine==2.3.*"}.
On Linux and macOS the system Python is often "externally managed" and pip refuses; then make a virtual environment
({cmd:python3 -m venv ~/bartmachine-venv}, {cmd:~/bartmachine-venv/bin/python -m pip install "bartmachine==2.3.*"}) and give its Python to
Stata with {cmd:python set exec}. On Windows (not tried) the Python of a virtual environment is {it:venv}{cmd:\Scripts\python.exe}.{p_end}
{phang2}3. Install this package: {cmd:net install bartmachine, from(}{it:...}{cmd:)} (see Examples).{p_end}
{phang2}4. {cmd:bartmachine, setup} checks each step on a line of its own (Stata's version, the Python, that it starts, that {cmd:bartmachine}
imports with a version that goes with this package, a tiny fit), and for a failure prints the exact command that fixes it on this machine; it
installs nothing. It stores {cmd:r(ok)} (1 or 0), {cmd:r(python)} and {cmd:r(bartmachine_version)}.{p_end}

{title:Description}

{pstd}
{bf:The output} is a header with the model in memory, followed by R's {cmd:summary()}
(what R's {cmd:print()} shows) of the model, line for line, from the engine: the settings, the size of the training data, the time the fit took,
sigma^2 before and after, the split R-hat, and the in-sample errors with the tests of the residuals or, for a classification, the confusion matrix
(classes named by their value labels); for three or more classes, the method, the order of the classes or the reference class and the mean covariance of
the utilities, the size, the time and the confusion matrix. {cmd:bartmachine} without a varlist shows it again; {opt probrule(#)} sets the probability above which the
class {cmd:e(class1)} is predicted in the confusion matrix (R's {cmd:prob_rule_class}; default 0.5). A model loaded with {helpb bartmachine_use}
has no in-sample information, as in R.{p_end}

{pstd}
{cmd:bartmachine} fits a Bayesian additive regression tree model (Chipman, George and McCulloch 2010): the response is a sum of many small
regression trees plus normal noise, with priors that keep each tree small and its leaf values close to zero, so that no tree explains much by
itself. A Markov chain Monte Carlo sampler draws trees from their posterior distribution. The model needs no specification of functional form or
of interactions, gives intervals along with its predictions, and handles missing values within the trees. For a response with two values a probit
link is used ({opt classification}).

{pstd}
The computations are those of the R package bartMachine (Kapelner and Bleich 2016), by the same C++ engine. This Stata package is a set of thin
commands over the Python package {cmd:bartmachine}, through Stata's Python integration; it therefore needs Stata 16 or later with a Python in which
{cmd:bartmachine} is installed (see {help bartmachine##installation:Installation}). With the same data, options, {opt seed()} and {opt chains()}, the
model is the same, bit for bit, as in R, Python and the other languages of bartMachine, on every machine and for any number of threads.

{pstd}
{bf:Observations.} The model is fitted to the observations of {it:if} and {it:in} that have a response. A missing value of a predictor
({cmd:.}, {cmd:.a} to {cmd:.z}, or an empty string) is an error unless {opt usemissing} is given, with which missing values are data that the trees
split on (Kapelner and Bleich 2015).

{pstd}
{bf:Factors.} The levels of a factor are texts: the value labels of the variable where it has them, else its numbers written without trailing
zeros, else its strings. Each level becomes a feature of the model, called {it:varname}{cmd:_}{it:level}. This matters when a model is used with
other data, or in another language: the levels are matched by their text.

{pstd}
{bf:Where the model is.} The fitted model lives in Stata's Python session under the name of {opt name()}, and {cmd:e(model_name)} holds that name.
It is lost by {cmd:python clear}, by {helpb bartmachine_drop} and when Stata exits; {helpb bartmachine_save} keeps it in a file.
{cmd:estimates store} and {cmd:estimates restore} work as long as the model of that name is still in memory. Fit two models under two names to
keep both.

{marker installation}{...}
{pstd}
{bf:Installation.} In Stata:

{phang2}{cmd:. net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata/") replace}{p_end}

{pstd}
Then install the Python package into the Python that Stata uses. {cmd:python query} shows which one that is, and
{cmd:python set exec} {it:path}{cmd:, permanently} chooses another. In a terminal, with that Python:

{phang2}{cmd:pip install bartmachine}{p_end}

{pstd}
{cmd:python: import bartmachine; print(bartmachine.__version__, bartmachine.engine_version())} checks that Stata finds it.


{marker options}{...}
{title:Options}

{dlgtab:Model}

{phang}
{opt classification} says that {depvar} holds two classes, as any two numbers. The model gives the probability of the larger of the two, or of
{opt positive(#)}. Without it {depvar} is a continuous response.

{pstd}
With {opt classification} and three or more values of {depvar}, the model is one of three or more classes, as R's {cmd:bartMachine()} makes for a
factor of more than two levels: {opt method(probit_independent)} (the default, as in R), {opt method(sequential)} (with {opt classorder()}) or
{opt method(probit)} (with {opt referenceclass()}). {cmd:predict} {it:newvar1 newvar2 ...}{cmd:, pr} then makes a variable per class with its
probability, and {cmd:predict} {newvar}{cmd:, class} the most probable class. The file that {helpb bartmachine_save} writes holds the classes.

{phang}
{opt usemissing} and {opt missingindicators}: see Description. A model that was fitted without {opt usemissing} predicts a missing value where
a predictor is missing.

{dlgtab:Sampler}

{phang}
{opt seed(#)} and {opt chains(#)} together make a fit reproducible. With {cmd:chains(0)}, the default, there is one chain per thread, so the result
depends on the machine: give both options for results that can be repeated ({opt seed()} with {opt threads(#)} fixes it too, as R's cores
do). The commands that fit the model again (cross-validation, importance, ...) then use as many chains as the model has.

{phang}
{opt threads(#)} is the number of threads of this command. If it is not given, the environment variable {cmd:BARTMACHINE_THREADS} is used if it
is set, and else all processors. The result does not depend on it.

{phang}
{opt burnin(#)}, {opt samples(#)} and {opt thin(#)}: every chain runs {it:burnin} iterations that are dropped, and the chains together then
keep {it:samples} draws. The R-hat that {cmd:bartmachine} shows compares the chains: if it is above 1.05, lengthen the burn-in.

{dlgtab:Prior and splits}

{phang}
The options of the table above are passed to the engine unchanged. {opth covpriorvec(numlist)} takes plain numbers, one per predictor in the order
of {cmd:e(indepvars)} (the engine documents it as a weight per column of the data). The groups of {opt interactionconstraints()} name predictors
of this model.


{marker postestimation}{...}
{title:Postestimation}

{synoptset 28}{...}
{synopt:Command}Description{p_end}
{synoptline}
{synopt:{helpb bartmachine_p:predict}}posterior means or probabilities, classes, credible and prediction intervals, posterior draws{p_end}
{synopt:{helpb bartmachine_importance}}inclusion proportions of the features, of the model or over several models{p_end}
{synopt:{helpb bartmachine_interactions}}how often pairs of features are split on in the same tree{p_end}
{synopt:{helpb bartmachine_pd}}partial dependence of the prediction on a feature{p_end}
{synopt:{helpb bartmachine_select}}variable selection by permutation (Bleich et al. 2014){p_end}
{synopt:{helpb bartmachine_permtest}}permutation test of whether predictors matter{p_end}
{synopt:{helpb bartmachine_linearity}}test of whether the response is linear in the predictors{p_end}
{synopt:{helpb bartmachine_convergence}}convergence diagnostics of the sampler{p_end}
{synopt:{helpb bartmachine_nodes}}the nodes of the trees of a posterior sample{p_end}
{synopt:{helpb bartmachine_weights}}projection weights of the training observations{p_end}
{synopt:{helpb bartmachine_cv}}cross-validation over a grid of hyperparameters{p_end}
{synopt:{helpb bartmachine_rmse}}out-of-sample RMSE by number of trees{p_end}
{synopt:{helpb bartmachine_errors}}the errors of predictions or probabilities, as R computes them (L1, L2, RMSE, pseudo R-squared; misclassification, Brier score, log loss){p_end}
{synopt:{helpb bartmachine_graph}}the graphs: convergence, errors, fitted against actual, and those of the commands above{p_end}
{synopt:{helpb bartmachine_draws}}the posterior draws of sigma^2 or of the numbers of splits, as a CSV file{p_end}
{synopt:{helpb bartmachine_save}}save the model in a file that every language of bartMachine reads{p_end}
{synopt:{helpb bartmachine_use}}load a model from such a file{p_end}
{synopt:{helpb bartmachine_drop}}free models{p_end}
{synoptline}

{pstd}
The models built on the fits of bartMachine 2.3.0 are commands of their own, followed by {cmd:predict}, {helpb bartmachine_save},
{helpb bartmachine_use} and {helpb bartmachine_drop}: {helpb bartmachine_causal} (causal effects of a binary treatment), {helpb bartmachine_survival}
(survival), {helpb bartmachine_competing_risks} (competing risks) and {helpb bartmachine_hurdle} (a two-part model of a response with zeros). R's
recurrent-event model ({cmd:bart_machine_recurrent()}) is not offered: it takes a history of event times per subject, which does not fit a dataset with
one observation per subject without a reshaping that this package does not do; the Python package {cmd:bartmachine} has it.

{pstd}
The commands that fit models again ({cmd:bartmachine_importance} with {opt replicates()}, {cmd:bartmachine_interactions} with {opt replicates()},
{cmd:bartmachine_select}, {cmd:bartmachine_permtest}, {cmd:bartmachine_cv}, {cmd:bartmachine_rmse}) use the variables and the options of the
fit, changed by the options given to them, and the observations of the estimation sample unless {it:if} or {it:in} is given.


{marker examples}{...}
{title:Examples}

{pstd}
These examples were not run in Stata (see the note at the top); {cmd:bartmachine_example.do}, installed with the package, has them all.

{pstd}Regression, with intervals and a look at convergence{p_end}
{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bartmachine price mpg weight length i.foreign, seed(1) chains(4)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. predict lo hi, credible level(90)}{p_end}
{phang2}{cmd:. predict plo phi, prediction}{p_end}
{phang2}{cmd:. bartmachine_graph convergence}{p_end}
{phang2}{cmd:. bartmachine_graph yvsyhat, intervals(prediction)}{p_end}

{pstd}Classification{p_end}
{phang2}{cmd:. bartmachine foreign mpg weight price, classification seed(1) chains(4)}{p_end}
{phang2}{cmd:. predict pr, pr}{p_end}
{phang2}{cmd:. predict class, class}{p_end}

{pstd}Missing values{p_end}
{phang2}{cmd:. bartmachine price mpg weight rep78, usemissing missingindicators seed(1) chains(4)}{p_end}

{pstd}Importance, selection, cross-validation, partial dependence{p_end}
{phang2}{cmd:. bartmachine_importance, replicates(5) trees(20)}{p_end}
{phang2}{cmd:. bartmachine_select}{p_end}
{phang2}{cmd:. bartmachine_cv, kgrid(2 3 5) treesgrid(50 200)}{p_end}
{phang2}{cmd:. bartmachine_pd weight}{p_end}
{phang2}{cmd:. bartmachine_graph pd}{p_end}

{pstd}Saving a model and using it later, or in R or Python{p_end}
{phang2}{cmd:. bartmachine_save using mymodel, replace}{p_end}
{phang2}{cmd:. bartmachine_use using mymodel}{p_end}


{marker results}{...}
{title:Stored results}

{pstd}
{cmd:bartmachine, setup} stores {cmd:r(ok)} (1 if everything works, else 0), {cmd:r(python)} (the Python that Stata uses) and
{cmd:r(bartmachine_version)} (the version of the Python package {cmd:bartmachine}, empty if it does not import).{p_end}

{pstd}
{cmd:bartmachine} stores the following in {cmd:e()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations{p_end}
{synopt:{cmd:e(classification)}}1 for a classification, 0 for a regression{p_end}
{synopt:{cmd:e(class0)}, {cmd:e(class1)}}the two values of {depvar}; the probability is that of {cmd:e(class1)}{p_end}
{synopt:{cmd:e(num_trees)}}number of trees{p_end}
{synopt:{cmd:e(num_samples)}}number of posterior draws{p_end}
{synopt:{cmd:e(num_chains)}}number of chains{p_end}
{synopt:{cmd:e(num_burn_in)}}burn-in iterations of each chain{p_end}
{synopt:{cmd:e(thin)}}thinning{p_end}
{synopt:{cmd:e(num_features)}}number of features that the trees split on{p_end}
{synopt:{cmd:e(rhat)}}split R-hat of the draws of sigma^2 or, for a classification, of the number of leaves{p_end}
{synopt:{cmd:e(sigsq_mean)}}average of the draws of sigma^2, with the bits of R's summary (missing for a classification){p_end}
{synopt:{cmd:e(ess_bulk)}}effective number of independent draws, for means{p_end}
{synopt:{cmd:e(ess_tail)}}the same for the ends of intervals{p_end}
{synopt:{cmd:e(usemissing)}}1 if the model takes missing values{p_end}
{synopt:{cmd:e(num_classes)}}the number of classes (2 for a classification, three or more for a multiclass model; missing for a regression){p_end}

{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(classes)}}the classes of a multiclass model{p_end}
{synopt:{cmd:e(method)}}the method of a multiclass model{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bartmachine}{p_end}
{synopt:{cmd:e(cmdline)}}command as typed{p_end}
{synopt:{cmd:e(title)}}title of the model{p_end}
{synopt:{cmd:e(depvar)}}name of the response{p_end}
{synopt:{cmd:e(indepvars)}}names of the predictors{p_end}
{synopt:{cmd:e(factorvars)}}those of them that are factors{p_end}
{synopt:{cmd:e(features)}}names of the features: the numeric predictors, {it:varname}{cmd:_}{it:level} for every level of a factor, and
{cmd:M_}{it:feature} for the indicators of missing values{p_end}
{synopt:{cmd:e(model_name)}}name of the model in Stata's Python session{p_end}
{synopt:{cmd:e(arr)}}with {opt array()}: the names of the models of the array{p_end}
{synopt:{cmd:e(engine_version)}}version of the C++ engine{p_end}
{synopt:{cmd:e(has_esample)}}1 after {cmd:bartmachine}, 0 after {cmd:bartmachine_use}{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}

{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(inclusion)}}share of all splits that are on each feature (a row; the column names are the features, with characters that
Stata does not allow in such names replaced by _){p_end}

{p2col 5 24 28 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}marks the estimation sample{p_end}

{pstd}
There is no {cmd:e(b)} and no {cmd:e(V)}: the model has no coefficients.


{marker methods}{...}
{title:Methods and formulas}

{pstd}
The model, its priors, the Metropolis-within-Gibbs sampler and the treatment of missing values are described in Kapelner and Bleich (2016) and
the references there. Predictions are means over the posterior draws; credible intervals are quantiles of the draws of the regression function,
and prediction intervals are the exact quantiles of the posterior predictive distribution. For a classification the draws are probabilities.

{pstd}
This package computes no statistics itself, with one exception: {helpb bartmachine_cv} summarizes the out-of-fold predictions of the engine by
their root mean squared error or, for a classification, the share misclassified at a probability of 0.5.


{marker references}{...}
{title:References}

{phang}
Bleich, J., A. Kapelner, E. I. George, and S. T. Jensen. 2014. Variable selection for BART: an application to gene regulation.
{it:Annals of Applied Statistics} 8: 1750-1781.

{phang}
Chipman, H. A., E. I. George, and R. E. McCulloch. 2010. BART: Bayesian additive regression trees. {it:Annals of Applied Statistics} 4: 266-298.

{phang}
Kapelner, A., and J. Bleich. 2015. Prediction with missing data via Bayesian additive regression trees.
{it:Canadian Journal of Statistics} 43: 224-239.

{phang}
Kapelner, A., and J. Bleich. 2016. bartMachine: Machine learning with Bayesian additive regression trees.
{it:Journal of Statistical Software} 70(4): 1-40. {browse "https://doi.org/10.18637/jss.v070.i04"}.


{marker cite}{...}
{title:How to cite}

{pstd}
Please cite Kapelner and Bleich (2016), doi 10.18637/jss.v070.i04, and give the version of the engine, {cmd:e(engine_version)}.


{title:Author}

{pstd}
Adam Kapelner and the contributors of bartMachine. Source, issues and the packages for other languages:
{browse "https://github.com/kapelner/bartMachine"}.{p_end}
