{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_fit_cv} {hline 2}}a model whose hyperparameters cross-validation chooses (R's bartMachineCV()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_fit_cv} {depvar} {it:predictors} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth treesgrid(numlist)}}values of {opt trees()}; default 50 200{p_end}
{synopt:{opth kgrid(numlist)}}values of {opt k()}; default 2 3 5 or, for a classification, 0.5 1 2 (only 2 with {opt samplek}){p_end}
{synopt:{opth nuqgrid(numlist)}}pairs of values of {opt nu()} and {opt q()}, for a regression; default 3 0.9 3 0.99 10 0.75{p_end}
{synopt:{opth alphagrid(numlist)}}values of {opt alpha()}; default that of the options{p_end}
{synopt:{opth numcutsgrid(numlist)}}values of {opt numcuts()}, 0 for the values of the data; default that of the options{p_end}
{synopt:{opt folds(#)}}number of folds, at random; default 5{p_end}
{synopt:{opth foldvar(varname)}}a variable with the fold, 1, 2, ..., of every observation{p_end}
{synopt:{opth genfolds(newvar)}}keep the fold of every observation in this new variable{p_end}
{synopt:{opt loss(name)}}what a classification minimizes: {cmd:brier} (the default), {cmd:log} or {cmd:misclassification}; a regression has {cmd:rmse}{p_end}
{synopt:{opt probrule(#)}}the probability above which the class is predicted, for {cmd:loss(misclassification)}; default 0.5{p_end}
{synopt:{opt search(name)}}{cmd:grid} (the default) tries every combination; {cmd:random}, {cmd:halving} and {cmd:bayesopt} search between the smallest and the largest of the values{p_end}
{synopt:{opt searchbudget(#)}}the work of a search, in settings; default the size of the grid{p_end}
{synopt:{opt chainshare(#)}}the share of the burn-in and the samples that the models of the folds have; default 1{p_end}
{synopt:{opt noshare}}fit a model per fold for settings that differ in nu and q only, too{p_end}
{synopt:{opt classification}}{depvar} holds classes, as for {helpb bartmachine}, with its options {opt positive()} and, for three or more classes, {opt method()}, {opt classorder()} and {opt referenceclass()}{p_end}
{synopt:{opt positive(#)}}the value of {depvar} whose probability is modelled{p_end}
{synopt:{opt method(name)}}of three or more classes: {cmd:probit_independent}, {cmd:sequential} or {cmd:probit}{p_end}
{synopt:{opt classorder(numlist)}}the sequential method: the classes in the order of its binary models{p_end}
{synopt:{opt referenceclass(#)}}the probit method: the class whose utility is 0{p_end}
{synopt:{opt name(name)}}the name under which the model is kept in memory; default {cmd:bartmachine}{p_end}
{synopt:{opt verbose}}show what R's {cmd:bartMachineCV(verbose = TRUE)} prints of the settings and of the model{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any other option of {helpb bartmachine}; not {opt trees()}, {opt k()}, {opt nu()} and {opt q()}, which are chosen here{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
R's {cmd:bartMachineCV()}: tries settings of the hyperparameters by cross-validation and fits the model of all observations with the best one. That model is
like one of {helpb bartmachine}: it is shown in the same way, stores the same results, and {cmd:predict} and all commands of {help bartmachine##postestimation:postestimation}
follow it. With the same data, folds or {opt seed()}, and options, the settings, their errors and the model are R's.

{pstd}
The out-of-fold error is the root mean squared error or, for a classification, that of {opt loss()}. With {opt chainshare()} below 1, or a halving search, the
errors of some settings come from shorter chains; only settings with full chains are chosen.

{pstd}
A response of three or more classes has a grid of {opt treesgrid()}, {opt kgrid()} and {opt alphagrid()} only, and no search.

{pstd}
{helpb bartmachine_cv} compares the points of a grid for a model that is already fitted, and can keep the out-of-fold predictions.



{title:Examples}

{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bartmachine_fit_cv price mpg weight i.foreign, seed(1) chains(4)}{p_end}
{phang2}{cmd:. matrix list e(cv_stats)}{p_end}
{phang2}{cmd:. bartmachine_fit_cv price mpg weight, kgrid(1 5) treesgrid(20 100) search(halving) searchbudget(8) seed(1) chains(4)}{p_end}
{phang2}{cmd:. matrix list e(cv_trials)}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_fit_cv} stores the results of {helpb bartmachine} in {cmd:e()}, with {cmd:e(cmd)} {cmd:bartmachine}, and:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:e(best_loss)}}out-of-fold error of the chosen setting{p_end}
{synopt:{cmd:e(num_settings)}}number of settings tried{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(best_options)}}the chosen setting, as {cmd:bartmachine} takes it{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(cv_stats)}}the settings tried, the chosen one first (R's cv_stats): k, nu, q, num_trees, oos_error, percent_diff (from the lowest), alpha, num_cuts (missing: the values of the data) and share (of the length of the chains); of three or more classes k, num_trees, alpha, the three errors, oos_error and percent_diff{p_end}
{synopt:{cmd:e(cv_trials)}}with {opt search()}: its trials in their order (R's cv_trials), with their round{p_end}

{pstd}
The results of {helpb bartmachine}: {cmd:e(N)}, {cmd:e(classification)}, {cmd:e(class0)}, {cmd:e(class1)}, {cmd:e(num_trees)}, {cmd:e(num_samples)},
{cmd:e(num_chains)}, {cmd:e(num_burn_in)}, {cmd:e(thin)}, {cmd:e(num_features)}, {cmd:e(rhat)}, {cmd:e(sigsq_mean)}, {cmd:e(ess_bulk)}, {cmd:e(ess_tail)},
{cmd:e(usemissing)}, {cmd:e(num_classes)}, {cmd:e(classes)}, {cmd:e(method)}, {cmd:e(engine_version)}, {cmd:e(features)}, {cmd:e(factorvars)},
{cmd:e(indepvars)}, {cmd:e(depvar)}, {cmd:e(model_name)}, {cmd:e(title)}, {cmd:e(predict)}, {cmd:e(has_esample)}, {cmd:e(cmdline)}, {cmd:e(cmd)},
{cmd:e(inclusion)} and {cmd:e(sample)}.


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
