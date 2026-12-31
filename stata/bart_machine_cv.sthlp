{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_cv} {hline 2}}a model whose hyperparameters cross-validation chooses (R's bartMachineCV()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_cv} {depvar} {it:predictors} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth num_trees_cvs(numlist)}}values of {opt num_trees()}; default 50 200{p_end}
{synopt:{opth k_cvs(numlist)}}values of {opt k()}; default 2 3 5 or, for a classification, 0.5 1 2 (only 2 with {opt sample_k}; 1 2 3.5 with {cmd:multiclass_method(logit)}){p_end}
{synopt:{opth nu_q_cvs(numlist)}}pairs of values of {opt nu()} and {opt q()}, for a regression; default 3 0.9 3 0.99 10 0.75{p_end}
{synopt:{opth alpha_cvs(numlist)}}values of {opt alpha()}; default that of the options{p_end}
{synopt:{opth num_cuts_cvs(numlist)}}values of {opt num_cuts()}, 0 for the values of the data; default that of the options{p_end}
{synopt:{opth sample_k_cvs(numlist)}}{cmd:0 1} compares a {opt k()} that is drawn with the trees ({opt sample_k}) with the fixed values, one more setting for each combination of the others; default that of the options. Not for three or more unordered classes{p_end}
{synopt:{opth sparse_cvs(numlist)}}{cmd:1 0} compares models with and without the sparse prior ({opt sparse}), twice the grid; default that of the options. Not for three or more unordered classes{p_end}
{synopt:{opth heteroskedastic_cvs(numlist)}}for a regression: {cmd:0 1} compares models with a constant variance of the noise with those of {opt heteroskedastic}, by {cmd:loss_function(log_density)} unless another is given{p_end}
{synopt:{opt heteroskedastic}}for a regression: in every model the standard deviation of the noise depends on the predictors, as for {helpb bart_machine}; not with {opt heteroskedastic_cvs()}{p_end}
{synopt:{opt num_variance_trees(#)}}the trees of the forest of that standard deviation; default 50{p_end}
{synopt:{opt variance_prior_sd(#)}}the prior of that forest, as for {helpb bart_machine}; default 1.5{p_end}
{synopt:{opt k_folds(#)}}number of folds, at random; default 5{p_end}
{synopt:{opth folds_vec(varname)}}a variable with the fold, 1, 2, ..., of every observation{p_end}
{synopt:{opth genfolds(newvar)}}keep the fold of every observation in this new variable{p_end}
{synopt:{opt ordinal}}the values of {depvar}, three or more, are ordered categories{p_end}
{synopt:{opt ordinal_link(name)}}with {opt ordinal}: {cmd:probit} (the default) or {cmd:cloglog}{p_end}
{synopt:{opth linear_covariates(varlist)}}with {opt ordinal}: predictors that enter linearly{p_end}
{synopt:{opth random_intercepts(varname)}}with {opt ordinal}: the predictor whose levels have intercepts of their own{p_end}
{synopt:{opt loss_function(name)}}what an ordinal model minimizes: {cmd:rps} (the default), {cmd:brier}, {cmd:log} or {cmd:misclassification}; what a classification minimizes: {cmd:brier} (the default), {cmd:log} or {cmd:misclassification}; a regression: {cmd:rmse} (the default) or {cmd:log_density}{p_end}
{synopt:{opt prob_rule_class(#)}}the probability above which the class is predicted, for {cmd:loss_function(misclassification)}; default 0.5{p_end}
{synopt:{opt search(name)}}{cmd:grid} (the default) tries every combination; {cmd:random}, {cmd:halving} and {cmd:bayesopt} search between the smallest and the largest of the values{p_end}
{synopt:{opt search_budget(#)}}the work of a search, in settings; default the size of the grid{p_end}
{synopt:{opt cv_chain_share(#)}}the share of the burn-in and the samples that the models of the folds have; default 1{p_end}
{synopt:{opt noshare_models}}fit a model per fold for settings that differ in nu and q only, too{p_end}
{synopt:{opt classification}}{depvar} holds classes, as for {helpb bart_machine}, with its options {opt positive()} and, for three or more classes, {opt multiclass_method()}, {opt class_order()} and {opt reference_class()}{p_end}
{synopt:{opt positive(#)}}the value of {depvar} whose probability is modelled{p_end}
{synopt:{opt multiclass_method(name)}}of three or more classes: {cmd:probit_independent}, {cmd:sequential}, {cmd:probit} or {cmd:logit}{p_end}
{synopt:{opt class_order(numlist)}}the sequential method: the classes in the order of its binary models{p_end}
{synopt:{opt reference_class(#)}}the probit method: the class whose utility is 0{p_end}
{synopt:{opt name(name)}}the name under which the model is kept in memory; default {cmd:bartmachine}{p_end}
{synopt:{opt verbose}}show what R's {cmd:bartMachineCV(verbose = TRUE)} prints of the settings and of the model{p_end}
{synopt:{opt print_tree_illustrations}}draw the trees of the model that is built to PNG files in the working directory, as for {helpb bart_machine}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{opt nowait}}return at once, and cross-validate and build the model in the background; {cmd:bart_machine_wait} then posts both: see {help bart_machine##background:help bart_machine}; not with {opt genfolds()}{p_end}
{synopt:{it:options of the models}}any other option of {helpb bart_machine}; not {opt num_trees()}, {opt k()}, {opt nu()} and {opt q()}, which are chosen here{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
R's {cmd:bartMachineCV()}: tries settings of the hyperparameters by cross-validation and fits the model of all observations with the best one. That model is
like one of {helpb bart_machine}: it is shown in the same way, stores the same results, and {cmd:predict} and all commands of {help bartmachine##postestimation:postestimation}
follow it. With the same data, folds or {opt seed()}, and options, the settings, their errors and the model are R's.

{pstd}
The out-of-fold error is the root mean squared error or that of {opt loss_function()}. With {opt cv_chain_share()} below 1, or a halving search, the
errors of some settings come from shorter chains; only settings with full chains are chosen.

{pstd}
{cmd:loss_function(log_density)}, for a regression, is minus the mean log predictive density of the held-out responses, on the scale of the response. It judges the whole predictive
distribution and not only the mean, as the root mean squared error does. It can have any sign, so percent_diff is then the difference of the exponentials. With {cmd:heteroskedastic_cvs(0 1)}
it is the default. {opt nu()} and {opt q()} have no effect on a heteroskedastic model, so only the first pair of {opt nu_q_cvs()} is tried with it. If a heteroskedastic model is chosen, it is one of
{helpb bart_machine:bart_machine, heteroskedastic}: {cmd:e(method)} is {cmd:heteroskedastic}, and {cmd:predict, sd} gives the standard deviation of the noise.

{pstd}
With {opt response_transform(log)} the errors are those of the logarithm of the response, as in R, but that of {cmd:loss_function(log_density)}, and the model predicts on the scale of the response.

{pstd}
A response of three or more classes has a grid of {opt num_trees_cvs()}, {opt k_cvs()} and {opt alpha_cvs()} only, and no search.

{pstd}
{helpb k_fold_cv} compares the points of a grid for a model that is already fitted, and can keep the out-of-fold predictions.



{pstd}
With {opt ordinal} the values of {depvar} are ordered categories and the models are those of {helpb bart_machine:bart_machine, ordinal}, also with {opt linear_covariates()} and
{opt random_intercepts()}. They are compared by the ranked probability score, {cmd:loss_function(rps)}, which is aware of the order: the sum over the cutpoints of the Brier scores
of P(y <= level). There is no {opt nu_q_cvs()} then, and with the link {cmd:cloglog}, whose prior has no k, {opt k_cvs()} has at most one value.

{title:Examples}

{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bart_machine_cv price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. matrix list e(cv_stats)}{p_end}
{phang2}{cmd:. bart_machine_cv price mpg weight, k_cvs(1 5) num_trees_cvs(20 100) search(halving) search_budget(8) seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. matrix list e(cv_trials)}{p_end}
{phang2}{cmd:. bart_machine_cv price mpg weight, heteroskedastic_cvs(0 1) seed(1) num_chains(4)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_cv} stores the results of {helpb bart_machine} in {cmd:e()}, with {cmd:e(cmd)} {cmd:bart_machine}, and:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:e(best_loss)}}out-of-fold error of the chosen setting{p_end}
{synopt:{cmd:e(num_settings)}}number of settings tried{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(best_options)}}the chosen setting, as {cmd:bart_machine} takes it{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(cv_stats)}}the settings tried, the chosen one first (R's cv_stats): k, nu, q, num_trees, oos_error, percent_diff (from the lowest), alpha, num_cuts (missing: the values of the data) and share (of the length of the chains), with two values of {opt sample_k_cvs()}, {opt sparse_cvs()} or {opt heteroskedastic_cvs()} also sample_k, sparse or heteroskedastic (1 or 0); of three or more classes k, num_trees, alpha, the three errors, oos_error and percent_diff{p_end}
{synopt:{cmd:e(cv_trials)}}with {opt search()}: its trials in their order (R's cv_trials), with their round{p_end}

{pstd}
The results of {helpb bart_machine}: {cmd:e(N)}, {cmd:e(classification)}, {cmd:e(class0)}, {cmd:e(class1)}, {cmd:e(num_trees)}, {cmd:e(num_samples)},
{cmd:e(num_chains)}, {cmd:e(num_burn_in)}, {cmd:e(thin)}, {cmd:e(num_features)}, {cmd:e(rhat)}, {cmd:e(sigsq_mean)}, {cmd:e(ess_bulk)}, {cmd:e(ess_tail)},
{cmd:e(usemissing)}, {cmd:e(num_classes)}, {cmd:e(classes)}, {cmd:e(method)}, {cmd:e(engine_version)}, {cmd:e(features)}, {cmd:e(factorvars)},
{cmd:e(indepvars)}, {cmd:e(depvar)}, {cmd:e(model_name)}, {cmd:e(title)}, {cmd:e(predict)}, {cmd:e(has_esample)}, {cmd:e(cmdline)}, {cmd:e(cmd)},
{cmd:e(inclusion)} and {cmd:e(sample)}. With {opt nowait} {cmd:bart_machine_wait} stores all of them but {cmd:e(sample)}.


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
