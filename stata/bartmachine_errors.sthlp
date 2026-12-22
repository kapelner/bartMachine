{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_errors} {hline 2}}the errors of predictions, as R computes them{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_errors} {depvar} {it:prediction} {ifin} [{cmd:,} {it:options}]

{p 8 20 2}
{cmd:bartmachine_errors} {depvar} {it:pr1 pr2 pr3 ...} {ifin}{cmd:, classification} [{opth outcomes(numlist)}]    (three or more classes)

{synoptset 24 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opt classification}}{it:prediction} is the probability that {depvar} is {opt positive()}{p_end}
{synopt:{opt positive(#)}}with {opt classification}: the value of {depvar} whose probability {it:prediction} is; default 1{p_end}
{synopt:{opt probrule(#)}}with {opt classification}: the class is predicted where its probability is above this (R's {cmd:prob_rule_class}); default 0.5{p_end}
{synopt:{opth outcomes(numlist)}}three or more classes: the values of {depvar} whose probabilities the variables are, in their order; default those of the model fitted last, in the order in which
{cmd:predict} {it:pr1 pr2 pr3 ...}{cmd:, pr} makes them{p_end}
{synoptline}


{title:Description}

{pstd}
Computes the errors of predictions as R's bartMachine does, by its engine, so that they have R's bits: for a regression the sum of the absolute
errors, the sum of their squares, the RMSE and the pseudo R-squared (1 - L2 / the sum of squares of {depvar} around its mean); for a classification
the counts of actual by predicted class, the share misclassified, the Brier score and the log loss. They are the in-sample errors of R's summary of
a model ({cmd:predict} after {cmd:bartmachine}), those of R's {cmd:k_fold_cv} (the out-of-fold predictions of {cmd:bartmachine_cv, generate()}) and
of R's {cmd:bart_predict_for_test_data}. Observations with a missing value in either variable are left out.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}
{phang2}{cmd:. bartmachine y x1-x5, seed(1)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. bartmachine_errors y yhat}{p_end}
{phang2}{cmd:. bartmachine_cv, folds(10) generate(oof)}{p_end}
{phang2}{cmd:. bartmachine_errors y oof1}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_errors} stores the following in {cmd:r()}:

{synoptset 28 tabbed}{...}
{p2col 5 28 32 2: Scalars}{p_end}
{synopt:{cmd:r(N)}}number of observations{p_end}
{synopt:{cmd:r(num_classes)}}classification: the number of classes{p_end}
{synopt:{cmd:r(L1_err)}}regression: the sum of the absolute errors{p_end}
{synopt:{cmd:r(L2_err)}}regression: the sum of the squared errors{p_end}
{synopt:{cmd:r(rmse)}}regression: the root mean squared error{p_end}
{synopt:{cmd:r(PseudoRsq)}}regression: 1 - L2 / the sum of squares of {depvar} around its mean{p_end}
{synopt:{cmd:r(misclassification_error)}}classification: the share misclassified{p_end}
{synopt:{cmd:r(brier_score)}}classification: the mean squared difference between the probability and the 0/1 outcome{p_end}
{synopt:{cmd:r(log_loss)}}classification: the log loss{p_end}
{p2col 5 28 32 2: Matrices}{p_end}
{synopt:{cmd:r(counts)}}classification: actual (rows) by predicted (columns), the class of {opt positive()} first; three or more classes: in the order of the variables{p_end}


{title:Also see}

{pstd}
{help bartmachine}, {help bartmachine_cv}.{p_end}
