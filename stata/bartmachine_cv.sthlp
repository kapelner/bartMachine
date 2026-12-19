{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_cv} {hline 2}}cross-validation over a grid of hyperparameters{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_cv} {ifin} [{cmd:,} {opth kgrid(numlist)} {opth qgrid(numlist)} {opth nugrid(numlist)} {opth nuqgrid(numlist)} {opth alphagrid(numlist)} {opth treesgrid(numlist)} {opt folds(#)} {opth foldvar(varname)} {opt loss(name)} {opt generate(stub)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth kgrid(numlist)}}values of {opt k()}{p_end}
{synopt:{opth qgrid(numlist)}}values of {opt q()}{p_end}
{synopt:{opth nugrid(numlist)}}values of {opt nu()}{p_end}
{synopt:{opth nuqgrid(numlist)}}pairs of values of {opt nu()} and {opt q()}, as R's {cmd:nu_q_cvs}: {cmd:nuqgrid(3 0.9 3 0.99 10 0.75)}; not with {opt nugrid()} or {opt qgrid()}{p_end}
{synopt:{opth alphagrid(numlist)}}values of {opt alpha()}{p_end}
{synopt:{opth treesgrid(numlist)}}values of {opt trees()}{p_end}
{synopt:{opt folds(#)}}number of folds, at random; default 5{p_end}
{synopt:{opth foldvar(varname)}}a variable with the fold, 1, 2, ..., of every observation{p_end}
{synopt:{opt loss(name)}}for a classification: {cmd:misclassification} (the default), {cmd:brier} (the Brier score, R's default) or {cmd:log} (the log loss); a regression has {cmd:rmse}{p_end}
{synopt:{opt generate(stub)}}keep the out-of-fold predictions of point j of the grid in the new variable {it:stub}j{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bartmachine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Fits the model for every combination of the values in the grids, in every fold, and shows the loss of the out-of-fold predictions of each combination: the root mean squared error or, for a classification, the share misclassified at a probability of 0.5, the Brier score or the log loss ({opt loss()}). This summary is the only statistic that the Stata package computes itself; {opt generate()} keeps the predictions for any other loss.

{pstd}
Without a grid the model's own options are cross-validated. The models are fitted with the variables and the options of the fit of {helpb bartmachine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bartmachine_use} there is no estimation sample, and all observations are used.

{pstd}
With {opt nuqgrid()}, the points are every combination of {opt alphagrid()}, {opt kgrid()}, the pairs of {opt nuqgrid()} and {opt treesgrid()}, the
last varying fastest, the order of R's {cmd:bartMachineCV}, whose default grid for a regression is
{cmd:kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200)}. For a regression, points that differ only in nu and q share one model per fold,
whose draws are reweighted, as in R; {help bartmachine_vignette} reproduces R's cross-validation so.

{pstd}
Choose the model by fitting {helpb bartmachine} again with {cmd:r(best_options)}.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_cv, kgrid(2 3 5) treesgrid(50 200)}{p_end}
{phang2}{cmd:. matrix list r(cv)}{p_end}
{phang2}{cmd:. bartmachine_cv, nugrid(3 10) folds(10) generate(oof)}{p_end}
{phang2}{cmd:. bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) chains(1)}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_cv} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(best)}}row of the point with the smallest loss{p_end}
{synopt:{cmd:r(best_loss)}}its loss{p_end}
{synopt:{cmd:r(num_points)}}number of points of the grid{p_end}
{synopt:{cmd:r(num_folds)}}number of folds{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(loss)}}{cmd:rmse}, {cmd:misclassification}, {cmd:brier} or {cmd:log}{p_end}
{synopt:{cmd:r(best_options)}}the options of the best point, as bartmachine takes them{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(cv)}}points by the hyperparameters and the loss{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
