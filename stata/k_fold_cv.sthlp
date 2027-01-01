{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:k_fold_cv} {hline 2}}cross-validation over a grid of hyperparameters{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:k_fold_cv} {ifin} [{cmd:,} {opth k_cvs(numlist)} {opth q_cvs(numlist)} {opth nu_cvs(numlist)} {opth nu_q_cvs(numlist)} {opth alpha_cvs(numlist)} {opth num_trees_cvs(numlist)} {opt k_folds(#)} {opth folds_vec(varname)} {opth genfolds(newvar)} {opt loss_function(name)} {opt prob_rule_class(#)} {opt generate(stub)} {opt pointwise_log_density(stub)} {opt heteroskedastic} {opt num_variance_trees(#)} {opt variance_prior_sd(#)} {opt summarize_posterior_via(name)} {opt verbose} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth k_cvs(numlist)}}values of {opt k()}{p_end}
{synopt:{opth q_cvs(numlist)}}values of {opt q()}{p_end}
{synopt:{opth nu_cvs(numlist)}}values of {opt nu()}{p_end}
{synopt:{opth nu_q_cvs(numlist)}}pairs of values of {opt nu()} and {opt q()}, as R's {cmd:nu_q_cvs}: {cmd:nu_q_cvs(3 0.9 3 0.99 10 0.75)}; not with {opt nu_cvs()} or {opt q_cvs()}{p_end}
{synopt:{opth alpha_cvs(numlist)}}values of {opt alpha()}{p_end}
{synopt:{opth num_trees_cvs(numlist)}}values of {opt num_trees()}{p_end}
{synopt:{opt k_folds(#)}}number of folds, at random; default 5{p_end}
{synopt:{opth folds_vec(varname)}}a variable with the fold, 1, 2, ..., of every observation{p_end}
{synopt:{opth genfolds(newvar)}}keep the fold of every observation in this new variable{p_end}
{synopt:{opt loss_function(name)}}for a classification: {cmd:brier} (the Brier score; the default, as R's), {cmd:log} (the log loss) or {cmd:misclassification}; for a regression: {cmd:rmse} (the default) or {cmd:log_density}{p_end}
{synopt:{opt prob_rule_class(#)}}for a classification: the probability above which the class is predicted, for the misclassification error and {cmd:r(confusion)}; default 0.5{p_end}
{synopt:{opt generate(stub)}}keep the out-of-fold predictions of point j of the grid in the new variable {it:stub}j{p_end}
{synopt:{opt pointwise_log_density(stub)}}with {cmd:loss_function(log_density)}: keep the log predictive density of every observation at point j in the new variable {it:stub}j{p_end}
{synopt:{opt heteroskedastic}}for a regression: the standard deviation of the noise depends on the predictors, as for {helpb bart_machine}; after a heteroskedastic model it always does{p_end}
{synopt:{opt num_variance_trees(#)}}the trees of the forest of that standard deviation; default that of the model or 50{p_end}
{synopt:{opt variance_prior_sd(#)}}the prior of that forest, as for {helpb bart_machine}; default that of the model or 1.5{p_end}
{synopt:{opt summarize_posterior_via(name)}}for a regression: whether the prediction of an observation is the {cmd:mean} (the default), the {cmd:median} or the {cmd:mode} of its posterior draws, as for {help bartmachine_p:predict}; the errors are those of these predictions{p_end}
{synopt:{opt verbose}}show R's warning if a few extreme draws rule some of the means of models of the logarithm of the response{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Fits the model for every combination of the values in the grids, in every fold, and shows the loss of the out-of-fold predictions of each combination: the root mean squared error or, for a classification, the Brier score, the log loss or the share misclassified, rounded to 3 decimals as in R ({opt loss_function()}). It is R's {cmd:k_fold_cv()} at every point; {cmd:r(errors)} has all of R's errors, and {opt generate()} keeps the predictions for any other loss.

{pstd}
Without a grid the model's own options are cross-validated. The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there is no estimation sample, and all observations are used.

{pstd}
After a model with {opt response_transform(log)}, or with this option, the predictions and errors are on the scale of the response. After one with {opt quantile()}, or with this option, the
predictions are of that quantile and {cmd:r(errors)} has {cmd:check_loss}, which is compared, {cmd:PseudoR1} and {cmd:share_below}.

{pstd}
{cmd:loss_function(log_density)}, for a regression, is minus the mean log predictive density of the responses out of fold, on the scale of the response. It judges the whole predictive distribution and
not only the mean, and can have any sign; {cmd:r(errors)} has the mean itself, {cmd:log_density}, of which larger is better. The models of the folds then have other seeds than with {cmd:rmse}, as in R.
{opt nu()} and {opt q()} have no effect on a heteroskedastic model.

{pstd}
With {opt nu_q_cvs()}, the points are every combination of {opt alpha_cvs()}, {opt k_cvs()}, the pairs of {opt nu_q_cvs()} and {opt num_trees_cvs()}, the
last varying fastest, the order of R's {cmd:bartMachineCV}, whose default grid for a regression is
{cmd:k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200)}. For a regression, points that differ only in nu and q share one model per fold,
whose draws are reweighted, as in R; {help bartmachine_vignette} reproduces R's cross-validation so.

{pstd}
Choose the model by fitting {helpb bart_machine} again with {cmd:r(best_options)}; {helpb bart_machine_cv} (R's {cmd:bartMachineCV()}) does both.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the grid can have {opt k()}, {opt alpha()} and {opt num_trees()}, the default loss is {cmd:rps}, the ranked probability score (the sum over the cutpoints of the Brier
scores of P(y <= level)), {cmd:r(errors)} and {cmd:r(confusion)} are of all categories, and {opt generate(stub)} makes a variable per category and point, with its out-of-fold
probability: those of point 1 from the lowest category to the highest, then those of point 2, and so on.

{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. k_fold_cv, k_cvs(2 3 5) num_trees_cvs(50 200)}{p_end}
{phang2}{cmd:. matrix list r(cv)}{p_end}
{phang2}{cmd:. k_fold_cv, nu_cvs(3 10) k_folds(10) generate(oof)}{p_end}
{phang2}{cmd:. k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1)}{p_end}


{title:Stored results}

{pstd}
{cmd:k_fold_cv} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(best)}}row of the point with the smallest loss{p_end}
{synopt:{cmd:r(best_loss)}}its loss{p_end}
{synopt:{cmd:r(num_points)}}number of points of the grid{p_end}
{synopt:{cmd:r(num_folds)}}number of folds{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(loss)}}{cmd:rmse}, {cmd:log_density}, {cmd:misclassification}, {cmd:brier} or {cmd:log}{p_end}
{synopt:{cmd:r(best_options)}}the options of the best point, as bart_machine takes them{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(cv)}}points by the hyperparameters and the loss (for {cmd:log_density}, minus the mean log density){p_end}
{synopt:{cmd:r(errors)}}points by R's errors: L1_err, L2_err, rmse and PseudoRsq, with {cmd:loss_function(log_density)} also log_density, with {cmd:quantile()} check_loss, PseudoR1 and share_below or, for a classification, misclassification_error (rounded to 3 decimals, as in R), brier_score and log_loss{p_end}
{synopt:{cmd:r(confusion)}}for a classification, three rows per point: the actual classes by the predicted, the class of the probability first, with the shares of errors in the margins, as R prints it (not stored if there are more than 800 rows){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
