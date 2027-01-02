{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{vieweralsosee "bartmachine: the overview" "help bartmachine"}{...}
{viewerjumpto "Syntax" "bart_machine##syntax"}{...}
{viewerjumpto "Description" "bart_machine##description"}{...}
{viewerjumpto "Options" "bart_machine##options"}{...}
{viewerjumpto "Building in the background" "bart_machine##background"}{...}
{viewerjumpto "Examples" "bart_machine##examples"}{...}
{viewerjumpto "Stored results" "bart_machine##results"}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows, not yet tried in Stata 14 to 18 or on macOS.}
Please report what fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 22 24 2}{...}
{p2col:{cmd:bart_machine} {hline 2}}fits a BART model: a regression or a classification (R's bartMachine()){p_end}
{p2colreset}{...}


{marker syntax}{...}
{title:Syntax}

{p 8 20 2}
{cmd:bart_machine} {depvar} {it:predictors} {ifin} [{cmd:,} {it:options}]

{p 8 20 2}
{cmd:bart_machine} [{cmd:,} {opt prob_rule_class(#)}]    (replay: the results of the last model again)

{p 8 20 2}
{cmd:bart_machine_progress} [{cmd:,} {opt name(name)} {opt noconvergence}]    (after {opt nowait}, as the next three)

{p 8 20 2}
{cmd:bart_machine_watch} [{cmd:,} {opt name(name)} {opt time_delay_in_seconds(#)} {opt once}]

{p 8 20 2}
{cmd:bart_machine_stop} [{cmd:,} {opt name(name)}]

{p 8 20 2}
{cmd:bart_machine_wait} [{cmd:,} {opt name(name)}]

{pstd}
{it:predictors} is a list of variables. A variable written as {cmd:i.}{it:varname} is a factor; a string variable is always a factor.
Variable lists such as {cmd:x1-x5} and {cmd:x*} are understood. Other factor-variable operators ({cmd:c.}, {cmd:#}, {cmd:ib2.}) and
time-series operators are not.

{pstd}
Typed without arguments, {cmd:bart_machine} shows the last model again.

{synoptset 34 tabbed}{...}
{synopthdr}
{synoptline}
{syntab:Model}
{synopt:{opt classification}}{depvar} has two values, the classes; the probability of the larger one is modelled{p_end}
{synopt:{opt positive(#)}}with {opt classification}: the value of {depvar} whose probability is modelled{p_end}
{synopt:{opt multiclass_method(name)}}with {opt classification} and three or more values: {cmd:probit_independent} (the default), {cmd:sequential}, {cmd:probit} or {cmd:logit}{p_end}
{synopt:{opt class_order(numlist)}}the sequential method: the classes in the order of its binary models{p_end}
{synopt:{opt reference_class(#)}}the probit method: the class whose utility is 0{p_end}
{synopt:{opt use_missing_data}}let the trees send missing values left or right; without it missing predictors are an error{p_end}
{synopt:{opt missing_indicators}}with {opt use_missing_data}: also add a feature that says where each predictor is missing{p_end}

{syntab:Beyond the trees}
{synopt:{opth linear_covariates(varlist)}}these predictors, numbers, enter linearly; the trees do not split on them{p_end}
{synopt:{opth random_intercepts(varname)}}this predictor, a factor, has a random intercept per level; the trees do not split on it{p_end}
{synopt:{opth censored(varname)}}right censored where this variable is not 0: the response is then at least {depvar} (regression){p_end}
{synopt:{opth y_upper(varname)}}the response lies between {depvar} and this variable: equal where it is observed exactly, missing where it is right censored (regression){p_end}
{synopt:{opt heteroskedastic}}the standard deviation of the noise depends on the predictors, by a forest of its own (regression){p_end}
{synopt:{opt num_variance_trees(#)}}the trees of that forest; default 50{p_end}
{synopt:{opt variance_prior_sd(#)}}its prior: the standard deviation of log s(x)^2, from 0.01 to 10; default 1.5{p_end}
{synopt:{opt response_transform(name)}}{cmd:none} (the default), or {cmd:log}: a regression of the logarithm of {depvar}, which must be above 0, that predicts on the scale of {depvar}{p_end}
{synopt:{opt quantile(#)}}a probability strictly between 0 and 1: a regression of that quantile of {depvar} instead of its mean, such as 0.5 for the median; not to be confused with {opt q()}{p_end}
{synopt:{opt nonparametric_errors}}the errors are a mixture of normals of any shape, estimated with the trees, instead of normal (regression){p_end}
{synopt:{opt error_prior(parts)}}with {opt nonparametric_errors}: its prior, any of {cmd:nu(#)}, {cmd:q(#)}, {cmd:mean_scale(#)}, {cmd:max_clusters(#)}, {cmd:power(#)}, {cmd:concentration(#)}{p_end}
{synopt:{opt ordinal}}the values of {depvar}, three or more, are ordered categories{p_end}
{synopt:{opt ordinal_link(name)}}with {opt ordinal}: {cmd:probit} (the default) or {cmd:cloglog}{p_end}

{syntab:Sampler}
{synopt:{opt num_trees(#)}}number of trees in the sum{p_end}
{synopt:{opt num_burn_in(#)}}first iterations of every chain, which are dropped{p_end}
{synopt:{opt num_samples(#)}}posterior draws that are kept, in all chains together. By default 1500 for classification with a sampled k ({opt sample_k}), else 1000{p_end}
{synopt:{opt num_chains(#)}}independent chains; 0: one per thread{p_end}
{synopt:{opt thin(#)}}keep every #th draw of a chain{p_end}
{synopt:{opt seed(#)}}seed of the random numbers; without it every fit differs{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt dispersed_starts}}start the chains from trees drawn from the prior{p_end}
{synopt:{opt num_warm_start(#)}}so many burn-in iterations build every tree anew from its root{p_end}
{synopt:{opt keep_leaf_y_avg}}the kept trees also hold the average response in every leaf, for {helpb extract_raw_node_data}; changes no draw{p_end}
{synopt:{opt mh_prob_steps(# # #)}}how often the sampler tries to grow, prune and change a tree: three weights{p_end}
{synopt:{opt change_any_node}}the change step may alter any split and not only the lowest ones{p_end}

{syntab:Prior}
{synopt:{opt alpha(#)}}base of the prior probability that a node is split{p_end}
{synopt:{opt beta(#)}}how fast that probability falls with the depth of the node{p_end}
{synopt:{opt k(#)}}shrinkage of the leaf values: larger is smoother. The default is 2, and 5 with {opt quantile()}{p_end}
{synopt:{opt sample_k}}draw the shrinkage along with the trees; {opt k(#)} is the start. By default the engine draws it for classifications only; {opt nosample_k} never{p_end}
{synopt:{opt q(#)}}quantile of the prior of sigma^2 at which the estimate from the data is put (regression){p_end}
{synopt:{opt nu(#)}}degrees of freedom of the prior of sigma^2 (regression){p_end}
{synopt:{opt s_sq_y(string)}}the estimate for the prior of sigma^2: {cmd:mse} of a linear regression ({cmd:var} if that leaves fewer than a fifth of the rows as degrees of freedom), {cmd:mse_df}, its squared residuals divided by the degrees of freedom, or {cmd:var}, the variance of {depvar}{p_end}
{synopt:{opt sig_sq_est(#)}}that estimate itself, on the scale of {depvar}{p_end}

{syntab:Splits}
{synopt:{opt num_cuts(#)}}split values from a grid of so many in the range of a predictor; 0: those of the data{p_end}
{synopt:{opt factor_orders(#)}}split a factor of many levels by so many random orders of its levels; 0: an indicator per level{p_end}
{synopt:{opt sparse}}learn which predictors to split on (Linero's sparse Dirichlet prior), for many predictors of which few matter; on by default since engine 2.3.0 ({opt nosparse} turns it off), but off for {helpb bart_machine_causal}, whose small average effects it shrinks{p_end}
{synopt:{opth cov_prior_vec(numlist)}}a weight per predictor, in their order: how often it is proposed for a split{p_end}
{synopt:{opt interaction_constraints(groups)}}groups of predictors that may interact, separated by commas: {cmd:interaction_constraints(x1 x2, x3 g)}{p_end}

{syntab:Reporting}
{synopt:{opt name(name)}}the name under which the model is kept in memory; default {cmd:bartmachine}{p_end}
{synopt:{opt nolog}}do not show the progress of the sampler{p_end}
{synopt:{opt nowait}}return at once and build the model in the background: see {help bart_machine##background:below}{p_end}
{synopt:{opt verbose}}show what R's {cmd:bartMachine(verbose = TRUE)} prints before the sampler starts: the settings, and warnings about the data; also an option of {cmd:predict} and of the commands that select variables{p_end}
{synopt:{opt print_tree_illustrations}}also draw the trees (of a model with more than trees: those of f(x)) to PNG files in the working directory, a file per posterior draw with its trees side by side: BART_sample_00001.png, BART_sample_00002.png, ... (files of these names are replaced); at a split is its rule, which sends an observation to the left, at a leaf its value; this is slow, and there are as many files as draws: use it with few trees and draws; not for three or more classes, as in R{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase: they are read by the package's plugin and cannot be abbreviated.
An on/off option of the engine can be turned off with {cmd:no} before its name, for example {cmd:nosparse}.{p_end}
{p 4 6 2}
An option that is not given has the default of the engine. With engine 2.4.0 these are num_trees(50), num_burn_in(250), num_samples(0) (which stands for 1500 draws for classification with a sampled k and 1000 otherwise), alpha(0.95), beta(2),
k(2), q(0.9), nu(3), num_chains(0), thin(1), num_cuts(0), num_warm_start(0), factor_orders(0), mh_prob_steps(2.5 2.5 4) and s_sq_y(mse). The list of the engine
is that of {cmd:help bartMachine} in R.{p_end}


{marker description}{...}
{title:Description}

{pstd}
{cmd:bart_machine} fits a Bayesian additive regression tree model (Chipman, George and McCulloch 2010): the response is a sum of many small
regression trees plus normal noise, with priors that keep each tree small and its leaf values close to zero, so that no tree explains much by
itself. A Markov chain Monte Carlo sampler draws trees from their posterior distribution. The model needs no specification of functional form or
of interactions, gives intervals along with its predictions, and handles missing values within the trees. For a response with two values a probit
link is used ({opt classification}).

{pstd}
The computations are those of the R package bartMachine (Kapelner and Bleich 2016), by the same C++ engine. That engine is compiled into a
plugin of Stata, so the package needs neither R nor Python (see {help bartmachine##installation:Installation}). With the same data, options, {opt seed()} and {opt num_chains()}, the
model is the same, bit for bit, as in R, Python and the other languages of bartMachine, on every machine and for any number of threads.

{pstd}
{bf:Observations.} The model is fitted to the observations of {it:if} and {it:in} that have a response. A missing value of a predictor
({cmd:.}, {cmd:.a} to {cmd:.z}, or an empty string) is an error unless {opt use_missing_data} is given, with which missing values are data that the trees
split on (Kapelner and Bleich 2015).

{pstd}
{bf:Factors.} The levels of a factor are texts: the value labels of the variable where it has them, else its numbers written without trailing
zeros, else its strings. Each level becomes a feature of the model, called {it:varname}{cmd:_}{it:level}. This matters when a model is used with
other data, or in another language: the levels are matched by their text.

{pstd}
{bf:Where the model is.} The fitted model lives in the memory of the plugin under the name of {opt name()}, and {cmd:e(model_name)} holds that name.
It outlives {cmd:clear all} and {cmd:discard}, and is lost by {helpb bart_machine_save##bartmachine_drop:bartmachine_drop} and when Stata exits; {helpb bart_machine_save} keeps it in a file.
{cmd:estimates store} and {cmd:estimates restore} work as long as the model of that name is still in memory. Fit two models under two names to
keep both.

{pstd}
{bf:The output} is a header with the model in memory, followed by R's {cmd:summary()}
(what R's {cmd:print()} shows) of the model, line for line, from the engine: the settings, the size of the training data, the time the fit took,
sigma^2 before and after, the split R-hat, and the in-sample errors with the tests of the residuals or, for a classification, the confusion matrix
(classes named by their value labels); for three or more classes, the method, the order of the classes or the reference class and the mean covariance of
the utilities, the size, the time and the confusion matrix. {cmd:bart_machine} without a varlist shows it again; {opt prob_rule_class(#)} sets the probability above which the
class {cmd:e(class1)} is predicted in the confusion matrix (R's {cmd:prob_rule_class}; default 0.5). A model loaded with {helpb bart_machine_save##bart_machine_load:bart_machine_load}
has no in-sample information, as in R.{p_end}


{marker options}{...}
{title:Options}

{dlgtab:Model}

{phang}
{opt classification} says that {depvar} holds two classes, as any two numbers. The model gives the probability of the larger of the two, or of
{opt positive(#)}. Without it {depvar} is a continuous response.

{pstd}
With {opt classification} and three or more values of {depvar}, the model is one of three or more classes, as R's {cmd:bartMachine()} makes for a
factor of more than two levels: {opt multiclass_method(probit_independent)} (the default, as in R), {opt multiclass_method(sequential)} (with {opt class_order()}) or
{opt multiclass_method(probit)} (with {opt reference_class()}), or multinomial logistic regression, {opt multiclass_method(logit)} (Murray 2021). {cmd:predict} {it:newvar1 newvar2 ...}{cmd:, pr} then makes a variable per class with its
probability, and {cmd:predict} {newvar}{cmd:, class} the most probable class. The file that {helpb bart_machine_save} writes holds the classes.

{pstd}
{opt linear_covariates()}, {opt random_intercepts()}, {opt censored()} or {opt y_upper()}, {opt heteroskedastic} and {opt ordinal} are R's {cmd:linear_covariates},
{cmd:random_intercepts}, {cmd:censored}, {cmd:y_upper}, {cmd:heteroskedastic} and an ordered factor as the response. They can be combined, but censoring and unequal variances
need a regression, and the cloglog link takes neither of the first two. Name the variables of the first two among the predictors too. {cmd:predict} then gives the whole model's
predictions (see {helpb bartmachine_p}), {cmd:get_linear_part} the draws of the linear part and the intercepts, {cmd:get_cutpoints} those of the cutpoints (both: {helpb bartmachine_draws}), and
{helpb bart_machine_survival##bart_machine_aft_survival:bart_machine_aft_survival} the survival curves of a censored time. {helpb get_var_counts_over_chain##get_var_props_over_chain:get_var_props_over_chain}, {helpb investigate_var_importance##interaction_investigator:interaction_investigator} and
{helpb get_var_counts_over_chain} describe their trees; the commands that fit models again
do not take them, but {helpb bart_machine_cv} takes {opt heteroskedastic}, and {helpb k_fold_cv} follows such a model.

{pstd}
{opt variance_prior_sd(#)} says how much the standard deviation s(x) of the noise may vary a priori: with a probability of about 95% it is within a factor of exp(#) of the prior
estimate of sigma, 4.5 for 1.5 and 2.1 for 0.75.

{pstd}
{opt response_transform(log)} is R's {cmd:response_transform = "log"}: the model is fitted to the logarithm of {depvar}, and {cmd:predict} gives the mean of {depvar} itself, exp(f + sigma^2/2) averaged over
the draws, with its intervals and draws on the scale of {depvar}. All else is on the scale of the logarithm: {cmd:e(sigsq_mean)}, {cmd:predict, sd}, the linear part, the summary and
{helpb check_assumption}. It can be combined with the options above but {opt censored()}, {opt y_upper()} and {opt ordinal}. {helpb bart_machine_cv} takes it too, and
{helpb k_fold_cv} follows a model that has none of the other options but {opt heteroskedastic}; the other commands that fit models again do not.

{pstd}
{opt quantile(p)} is R's {cmd:quantile = p}, quantile BART: the errors are asymmetric Laplace, so that {cmd:predict}, its credible intervals and draws are of the {it:p} quantile of {depvar}. It can be
combined with {opt linear_covariates()} and {opt random_intercepts()}, not with the other options above, {opt response_transform(log)} or {opt num_warm_start()}. There are no prediction intervals: for an
interval that contains a new response with probability 0.9, fit two models, with {cmd:quantile(0.05)} and {cmd:quantile(0.95)}, and take the predictions of both. {cmd:e(sigsq_mean)} is that
of the variance of these working errors, not of the noise. {helpb bart_predict_for_test_data} and {helpb k_fold_cv} give the check loss, by which to compare settings; {helpb bart_machine_cv} and the
other commands that fit models again refuse such a model. The credible intervals are not automatically calibrated, and the predictions of two quantiles can cross.

{pstd}
{opt nonparametric_errors} is R's {cmd:nonparametric_errors = TRUE}: the errors are a Dirichlet-process mixture of normals, so they may be skewed, have several modes or heavy tails, with the
same distribution at every observation. {cmd:predict} gives the mean of {depvar} given the predictors, and its prediction intervals are those of the mixture; {helpb get_sigsqs:get_error_density}
writes the density of the errors; {cmd:e(sigsq_mean)} is the mean of their variance. It can be combined with {opt linear_covariates()} only. {opt error_prior()} is R's
{cmd:error_prior}; what is not given is {cmd:nu(10)}, {cmd:q(0.95)}, {cmd:mean_scale(10)}, {cmd:max_clusters()} a tenth of the observations and {cmd:power(0.5)}, and the
concentration is sampled. The commands that fit models again do not take it.

{phang}
{opt use_missing_data} and {opt missing_indicators}: see Description. A model that was fitted without {opt use_missing_data} predicts a missing value where
a predictor is missing.

{dlgtab:Sampler}

{phang}
{opt seed(#)} and {opt num_chains(#)} together make a fit reproducible. With {cmd:num_chains(0)}, the default, there is one chain per thread, so the result
depends on the machine: give both options for results that can be repeated ({opt seed()} with {opt threads(#)} fixes it too, as R's cores
do). The commands that fit the model again (cross-validation, importance, ...) then use as many chains as the model has.

{phang}
{opt threads(#)} is the number of threads of this command. If it is not given, the environment variable {cmd:BARTMACHINE_THREADS} is used if it
is set, and else all processors. The result does not depend on it.

{phang}
{opt num_burn_in(#)}, {opt num_samples(#)} and {opt thin(#)}: every chain runs {it:num_burn_in} iterations that are dropped, and the chains together then
keep {it:num_samples} draws. The R-hat that {cmd:bart_machine} shows compares the chains: if it is above 1.05, lengthen the burn-in.

{dlgtab:Prior and splits}

{phang}
The options of the table above are passed to the engine unchanged. {opth cov_prior_vec(numlist)} takes plain numbers, one per predictor in the order
of {cmd:e(indepvars)} (the engine documents it as a weight per column of the data). The groups of {opt interaction_constraints()} name predictors
of this model.


{marker background}{...}
{title:Building in the background}

{pstd}
With {opt nowait}, R's {cmd:wait = FALSE}, {cmd:bart_machine} returns at once, and threads of the plugin build the model while Stata is free for other work. The plugin has a copy of the data, which
may change or be cleared meanwhile. {cmd:e()} is empty until {cmd:bart_machine_wait}. Every command that builds a model has this option: also {helpb bart_machine_cv}, {helpb bart_machine_causal},
{helpb bart_machine_bcf}, {helpb bart_machine_survival}, {helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks},
{helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent}, {helpb bart_machine_hurdle} and {helpb bart_machine_count}. The options that make variables of results, {opt generate()} and
{opt genfolds()}, do not go with it, as the data may be others when the model is built: use {cmd:predict} afterwards, and give the folds in {opt folds_vec()}.

{marker bart_machine_progress}{...}
{phang}
{cmd:bart_machine_progress} shows how many draws there are and how long the rest will take, as R's {cmd:bart_machine_progress()}.
With several models that belong together (propensity scores and outcome, the types of event, the two parts of a hurdle model, the binary models of the sequential multiclass method) the share is about that of all
the work; the draws are those that all of them have, for causal effects those of the outcome. A cross-validation comes first, and the draws are those of the model after it.
For the models of {cmd:bart_machine} but those of three or more unordered classes it also shows the split R-hat and the effective sample size of the draws after the burn-in so far, of f(x) at 50
observations (the largest and the smallest) and of sigma^2, and the sampling error of the mean prediction (with two chains or more, not for ordinal models). They only inform: a small R-hat does not prove
convergence, and stopping when it looks good makes it too optimistic. With many draws they take a second or two: {opt noconvergence} leaves them out, for a loop that waits.

{marker bart_machine_watch}{...}
{phang}
{cmd:bart_machine_watch} plots the draws so far, as R's {cmd:bart_machine_watch()}: sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a gray line at the end of the
burn-in and the convergence so far below the title. It shows the progress too, and renews both every {opt time_delay_in_seconds(#)} seconds (default 5, at least 0.1) until the build has ended; {opt once} plots
once. The graph is {cmd:bartmachine}, always the same window. The Break key ends the watching, not the build, and watching does not change the model or the data. It is for the models whose convergence
{cmd:bart_machine_progress} shows, and an error for the others.

{marker bart_machine_stop}{...}
{phang}
{cmd:bart_machine_stop} ends the build early, and returns at once. The model then has the draws that were made after the burn-in, the same number from every chain: the chains that are behind the
furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its {opt seed()}, {opt num_chains()} and {opt num_samples()} gives. If no chain was past
its burn-in, there is no model, and {cmd:bart_machine_wait} is an error. All forests of a model, as of all classes or types of event, have the same draws. Stopped while propensity scores are estimated or
during a cross-validation there is no model either; a stop after them only shortens the outcome model, or the last model. (The Break key, in contrast, gives a fit up.)

{marker bart_machine_wait}{...}
{phang}
{cmd:bart_machine_wait} waits until the model is built, makes it the current one and shows it, as the command that began it does without {opt nowait}, with the same results in {cmd:e()}. With a {opt seed()} it is the model of a fit without {opt nowait}. The Break key
ends the waiting, not the build. As the data may be others by then, there is no {cmd:e(sample)}, as after {helpb bart_machine_save##bart_machine_load:bart_machine_load}: commands that need the data of the fit take {it:if} and {it:in}, or use all
observations.

{pstd}
{opt name(name)} is the name that the model has or will have, by default {cmd:bartmachine}. {helpb bart_machine_save##bartmachine_drop:bartmachine_drop} gives a build up, as does the end of Stata.


{marker examples}{...}
{title:Examples}

{pstd}Regression, with intervals and a look at convergence{p_end}
{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bart_machine price mpg weight length i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. predict lo hi, credible level(90)}{p_end}
{phang2}{cmd:. predict plo phi, prediction}{p_end}
{phang2}{cmd:. plot_convergence_diagnostics}{p_end}
{phang2}{cmd:. plot_y_vs_yhat, intervals(prediction)}{p_end}

{pstd}Classification{p_end}
{phang2}{cmd:. bart_machine foreign mpg weight price, classification seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict pr, pr}{p_end}
{phang2}{cmd:. predict class, class}{p_end}

{pstd}Missing values{p_end}
{phang2}{cmd:. bart_machine price mpg weight rep78, use_missing_data missing_indicators seed(1) num_chains(4)}{p_end}

{pstd}In the background{p_end}
{phang2}{cmd:. bart_machine price mpg weight length, num_samples(100000) seed(1) num_chains(4) nowait}{p_end}
{phang2}{cmd:. bart_machine_progress}{p_end}
{phang2}{cmd:. bart_machine_watch, time_delay_in_seconds(1)}{p_end}
{phang2}{cmd:. bart_machine_stop}{p_end}
{phang2}{cmd:. bart_machine_wait}{p_end}
{phang2}{cmd:. bart_machine_cv price mpg weight, seed(1) num_chains(4) name(chosen) nowait}{p_end}
{phang2}{cmd:. bart_machine_wait, name(chosen)}{p_end}
{phang2}{cmd:. matrix list e(cv_stats)}{p_end}


{marker results}{...}
{title:Stored results}

{pstd}
{cmd:bart_machine} stores the following in {cmd:e()}:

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
{synopt:{cmd:e(sigsq_mean)}}average of the draws of sigma^2, with the bits of R's summary (missing for a classification, and with {opt heteroskedastic}: {helpb bartmachine_summary} then gives {cmd:r(noise_sd_min)}, {cmd:r(noise_sd_median)} and {cmd:r(noise_sd_max)}){p_end}
{synopt:{cmd:e(ess_bulk)}}effective number of independent draws, for means{p_end}
{synopt:{cmd:e(ess_tail)}}the same for the ends of intervals{p_end}
{synopt:{cmd:e(usemissing)}}1 if the model takes missing values{p_end}
{synopt:{cmd:e(num_classes)}}the number of classes (2 for a classification, three or more for a multiclass model; missing for a regression){p_end}

{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(classes)}}the classes of a multiclass or ordinal model{p_end}
{synopt:{cmd:e(method)}}the method of a multiclass model; of a model with more than trees its kind: {cmd:quantile}, {cmd:log_response}, {cmd:ordinal}, {cmd:heteroskedastic}, {cmd:random_intercepts}, {cmd:linear_part} or {cmd:censored}, the first that applies{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bart_machine}{p_end}
{synopt:{cmd:e(cmdline)}}command as typed{p_end}
{synopt:{cmd:e(title)}}title of the model{p_end}
{synopt:{cmd:e(depvar)}}name of the response{p_end}
{synopt:{cmd:e(indepvars)}}names of the predictors{p_end}
{synopt:{cmd:e(factorvars)}}those of them that are factors{p_end}
{synopt:{cmd:e(features)}}names of the features: the numeric predictors, {it:varname}{cmd:_}{it:level} for every level of a factor, and
{cmd:M_}{it:feature} for the indicators of missing values{p_end}
{synopt:{cmd:e(model_name)}}name of the model in memory{p_end}
{synopt:{cmd:e(engine_version)}}version of the C++ engine{p_end}
{synopt:{cmd:e(has_esample)}}1 after {cmd:bart_machine}, 0 after {cmd:bart_machine_load} and {cmd:bart_machine_wait}{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}

{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(inclusion)}}share of all splits that are on each feature (a row; the column names are the features, with characters that
Stata does not allow in such names replaced by _){p_end}

{p2col 5 24 28 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}marks the estimation sample{p_end}

{pstd}
{cmd:bart_machine_wait} stores what the command that began the build stores, but {cmd:e(sample)}. {cmd:bart_machine_progress} stores the following in {cmd:r()}, and
{cmd:bart_machine_watch} the same:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_iterations)}}iterations that each chain will do, burn-in included; with several models a matrix with a column for each{p_end}
{synopt:{cmd:r(num_samples_completed)}}draws after the burn-in so far, of all chains; with several models those that all have, and for causal effects those of the outcome{p_end}
{synopt:{cmd:r(num_samples)}}draws that were asked for{p_end}
{synopt:{cmd:r(progress)}}share of the iterations that is done; with several models or a cross-validation about that of all the work{p_end}
{synopt:{cmd:r(cross_validated)}}of a cross-validation: about the share of it that is done{p_end}
{synopt:{cmd:r(done)}}1 once nothing runs any more{p_end}
{synopt:{cmd:r(stopped)}}1 if {cmd:bart_machine_stop} ended the build{p_end}
{synopt:{cmd:r(failed)}}1 if an error did, which {cmd:bart_machine_wait} gives{p_end}
{synopt:{cmd:r(time_elapsed_in_min)}}minutes since the build began, or that it took{p_end}
{synopt:{cmd:r(time_remaining_estimate)}}minutes; missing before the first iteration, after a stop and when done{p_end}
{synopt:{cmd:r(sampling_error)}}sampling error of the mean prediction so far, a share of the variance of {depvar}; not there if it is not known{p_end}
{synopt:{cmd:r(convergence_num_rows)}}with {cmd:r(convergence)}: observations at which f(x) is compared{p_end}
{synopt:{cmd:r(convergence_num_chains)}}chains that are compared{p_end}
{synopt:{cmd:r(convergence_num_draws)}}draws of each that are compared{p_end}
{synopt:{cmd:r(convergence_every)}}if more than 1, only 1 of every so many of these draws was used{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(models)}}the names of the models, if there are several that belong together{p_end}
{synopt:{cmd:r(convergence_reason)}}why the convergence is not known; empty if it is{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(iterations)}}iterations that each chain has done, a row per chain; with several models a column for each{p_end}
{synopt:{cmd:r(convergence)}}the convergence so far: rows f_x and, if the model has a single one, sigsq; columns rhat, ess_bulk and ess_tail{p_end}

{pstd}
There is no {cmd:e(b)} and no {cmd:e(V)}: the model has no coefficients.


{title:Also see}

{pstd}
{help bartmachine}, with the commands that follow a fit, the installation, the methods, the references and how to cite.{p_end}
