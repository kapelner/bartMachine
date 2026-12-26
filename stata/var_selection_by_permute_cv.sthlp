{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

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
R's {cmd:var_selection_by_permute_cv()}: which of the three rules of {helpb var_selection_by_permute} (the local, the global max and the global SE rule) selects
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
