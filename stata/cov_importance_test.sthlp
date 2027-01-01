{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:cov_importance_test} {hline 2}}permutation test of whether predictors matter{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:cov_importance_test} [{it:predictors}] {ifin} [{cmd:,} {opt num_permutations(#)} {opt stop_alpha(#)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_permutations(#)}}number of permutations; default 100{p_end}
{synopt:{opt stop_alpha(#)}}stop early once so many permuted models fit at least as well that the p-value cannot fall below this (R's stop_alpha; the sequential p-value of Besag and Clifford 1991); by default no early stop; not for three or more classes{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Tests whether the named predictors of the model matter for the response, given the others (R's cov_importance_test()): their values are permuted together over the observations, the model is fitted again, and its fit (pseudo R-squared; for a classification, the share misclassified; for three or more classes, the multiclass Brier score) is compared with that of the model of the data. Without {it:predictors} the response is permuted, which tests all of them at once.

{pstd}
The p-value is (b + 1) / (permutations + 1), where b of the permuted models fit at least as well. The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there is no estimation sample, and all observations are used.

{pstd}
{cmd:bartmachine_graph cov_importance_test} draws the last result.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the fits are in-sample ranked probability scores, small for a good fit, and the predictors can also be linear covariates and the variable of the
random intercepts.

{pstd}
This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does not say how much it matters: for that, compare the error out of sample ({helpb k_fold_cv}) with and without the column.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. cov_importance_test}{p_end}
{phang2}{cmd:. cov_importance_test weight length, num_permutations(200)}{p_end}
{phang2}{cmd:. bartmachine_graph cov_importance_test}{p_end}


{title:Stored results}

{pstd}
{cmd:cov_importance_test} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(p)}}p-value{p_end}
{synopt:{cmd:r(fit)}}fit of the model of the data{p_end}
{synopt:{cmd:r(num_permutations)}}number of permutations done{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(tested)}}the predictors tested; empty: all{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(permuted)}}fits of the permuted models (not stored if there are more than 800){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
