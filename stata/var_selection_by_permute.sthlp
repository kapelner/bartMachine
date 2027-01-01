{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about variable selection by permutation. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help var_selection_by_permute##var_selection_by_permute:var_selection_by_permute}}variable selection by permutation{p_end}
{synopt:{help var_selection_by_permute##var_selection_by_permute_cv:var_selection_by_permute_cv}}variable selection by permutation, the rule chosen by cross-validation (R's var_selection_by_permute_cv()){p_end}
{synoptline}


{hline}

{marker var_selection_by_permute}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:var_selection_by_permute} {hline 2}}variable selection by permutation{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:var_selection_by_permute} {ifin} [{cmd:,} {opt num_replicates(#)} {opt num_permutations(#)} {opt num_trees(#)} {opt alpha(#)} {opt verbose} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_replicates(#)}}models of the data; default 10{p_end}
{synopt:{opt num_permutations(#)}}models of permuted data; default 100. A level of {opt alpha()} needs at least 1/alpha - 1{p_end}
{synopt:{opt num_trees(#)}}trees of these models; default 20{p_end}
{synopt:{opt alpha(#)}}level of the selection; default 0.05{p_end}
{synopt:{opt verbose}}show R's warning if there are too few permutations for any variable to be selected{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014; R's var_selection_by_permute()): the inclusion proportions of models of the data are compared with those of models of data whose response was permuted, by three rules, the local one (the least strict), the global SE and the global max (the strictest).

{pstd}
The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there is no estimation sample, and all observations are used. The number of trees of these models is {opt num_trees()}, not that of the fit: few trees make the features compete.

{pstd}
As in R, the models have one chain for a regression and one per thread for a classification, whatever {opt num_chains()} says, at most 250 iterations of burn-in and at least 100 samples; so the result for a classification depends on {opt threads()}, also with a seed.

{pstd}
The models always have uniform split probabilities, so {opt sparse} (of the fit or given here) is ignored: the sparse prior piles the splits of every model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.

{pstd}
How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification 40-65%, where the local rule found 60-90%. The error rates kept to {opt alpha()} in every setting. This is a property of the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.

{pstd}
{helpb var_selection_by_permute##var_selection_by_permute_cv:var_selection_by_permute_cv} chooses among the three rules by cross-validation.

{pstd}
The features are those of the model: a factor has one per level. {cmd:bartmachine_graph var_selection_by_permute} draws the last result.

{pstd}
This takes long: ({opt num_replicates()} + {opt num_permutations()}) models are fitted.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the models are ordinal too, with the linear covariates and the random intercepts of the model, which are not among the features. They have a chain per thread, as in R.

{pstd}
Not selected does not mean unimportant. The proportions sum to 1, so a few strong predictors, which take most of the splits, push the others below their own proportions under permuted responses, however much they matter; and every level of a factor is judged by itself. To ask whether a column matters, use {helpb cov_importance_test}.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. var_selection_by_permute}{p_end}
{phang2}{cmd:. var_selection_by_permute, num_replicates(5) num_permutations(50) seed(2)}{p_end}
{phang2}{cmd:. bartmachine_graph var_selection_by_permute}{p_end}


{title:Stored results}

{pstd}
{cmd:var_selection_by_permute} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(global_max_cutoff)}}what a share must exceed by the global max rule{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{synopt:{cmd:r(local)}}features chosen by the local rule{p_end}
{synopt:{cmd:r(global_se)}}by the global SE rule{p_end}
{synopt:{cmd:r(global_max)}}by the global max rule{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(selection)}}features by {cmd:proportion}, the three cutoffs, and 0/1 for each rule{p_end}


{hline}

{marker var_selection_by_permute_cv}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:var_selection_by_permute_cv} {hline 2}}variable selection by permutation, the rule chosen by cross-validation (R's var_selection_by_permute_cv()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:var_selection_by_permute_cv} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt k_folds(#)}}number of folds, at random; default 5{p_end}
{synopt:{opth folds_vec(varname)}}a variable with the fold, 1, 2, ..., of every observation{p_end}
{synopt:{opth genfolds(newvar)}}keep the fold of every observation in this new variable{p_end}
{synopt:{opt num_replicates(#)}}models of the data; default 5{p_end}
{synopt:{opt num_permutations(#)}}models of permuted data; default 100. A level of {opt alpha()} needs at least 1/alpha - 1{p_end}
{synopt:{opt num_trees(#)}}trees of these models; default 20{p_end}
{synopt:{opt alpha(#)}}level of the selection; default 0.05{p_end}
{synopt:{opt num_trees_final(#)}}trees of the models that predict the left-out observations; default 50{p_end}
{synopt:{opt prob_rule_class(#)}}for a classification: the probability above which the class is predicted; default 0.5{p_end}
{synopt:{opt verbose}}show R's warning if there are too few permutations for any variable to be selected{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
R's {cmd:var_selection_by_permute_cv()}: which of the three rules of {helpb var_selection_by_permute##var_selection_by_permute:var_selection_by_permute} (the local, the global max and the global SE rule) selects
the features that predict best out of fold, and what that rule selects from all observations.

{pstd}
The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here; the models that select have
one chain for a regression, at most 250 iterations of burn-in, at least 100 samples and no sparse prior, as R's. For a classification they have one chain per thread, so give {opt threads()} for a result that can be repeated on another machine. The observations are those of the estimation
sample or, if {it:if} or {it:in} is given, those. This takes long: ({opt k_folds()} + 1) times ({opt num_replicates()} + {opt num_permutations()}) models are fitted.



{pstd}
After {helpb bart_machine:bart_machine, ordinal} the models are ordinal too, with the linear covariates and the random intercepts of the model, which are not among the features. The rules are compared by the ranked probability score, summed over the observations of a fold, and {opt prob_rule_class()} is not used.

{title:Examples}

{phang2}{cmd:. var_selection_by_permute_cv, k_folds(3) num_replicates(2) num_permutations(40)}{p_end}
{phang2}{cmd:. display "`r(best_method)': `r(important_vars)'"}{p_end}


{title:Stored results}

{pstd}
{cmd:var_selection_by_permute_cv} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_folds)}}number of folds{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(best_method)}}the rule that predicts best: {cmd:local}, {cmd:global_max} or {cmd:global_se}{p_end}
{synopt:{cmd:r(important_vars)}}the features that it selects from all observations, in the order of their names (possibly none){p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(errors)}}folds by rules: the squared errors or, for a classification, the numbers misclassified{p_end}
{synopt:{cmd:r(selection)}}features by {cmd:proportion} and 0/1 for each rule, from all observations{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
