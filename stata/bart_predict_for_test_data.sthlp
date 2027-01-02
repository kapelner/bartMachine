{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_predict_for_test_data} {hline 2}}predictions of test data and their errors (R's bart_predict_for_test_data()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_predict_for_test_data} {depvar} {ifin} [{cmd:,} {opt prob_rule_class(#)} {opt generate(newvar)} {opt summarize_posterior_via(name)} {opt verbose} {opt threads(#)}]    (the model in memory predicts)

{p 8 20 2}
{cmd:bart_predict_for_test_data} {depvar} {it:prediction} {ifin} [{cmd:,} {it:options}]

{p 8 20 2}
{cmd:bart_predict_for_test_data} {depvar} {it:pr1 pr2 pr3 ...} {ifin}{cmd:, classification} [{opth outcomes(numlist)}]    (three or more classes)

{synoptset 24 tabbed}{...}
{synopthdr}
{synoptline}
{syntab:the model in memory predicts}
{synopt:{opt generate(newvar)}}keep the predictions: the posterior means, or for two classes the probabilities of {cmd:e(class1)}; for three or more classes a probability per class, in {it:newvar}1, {it:newvar}2, ...{p_end}
{synopt:{opt summarize_posterior_via(name)}}for a regression: {cmd:mean} (the default), {cmd:median} or {cmd:mode} of the posterior draws as the prediction, as for {help bartmachine_p:predict}{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{syntab:given predictions}
{synopt:{opt classification}}{it:prediction} is the probability that {depvar} is {opt positive()}{p_end}
{synopt:{opt positive(#)}}with {opt classification}: the value of {depvar} whose probability {it:prediction} is; default 1{p_end}
{synopt:{opt prob_rule_class(#)}}for two classes, of the model or with {opt classification}: the class is predicted where its probability is above this (R's {cmd:prob_rule_class}); default 0.5{p_end}
{synopt:{opth outcomes(numlist)}}three or more classes: the values of {depvar} whose probabilities the variables are, in their order; default those of the model fitted last, in the order in which
{cmd:predict} {it:pr1 pr2 pr3 ...}{cmd:, pr} makes them{p_end}
{synoptline}


{title:Description}

{pstd}
With {depvar} alone, predicts the observations of {it:if} and {it:in} from the model that {helpb bart_machine} fitted last, and computes the errors of these predictions for {depvar}, as R's
{cmd:bart_predict_for_test_data()}: for a regression, two classes, or three or more classes. A value of {depvar} that the model was not trained on is an error.

{pstd}
With further variables these are the predictions, and no model is needed.

{pstd}
Computes the errors of predictions as R's bartMachine does, by its engine, so that they have R's bits: for a regression the sum of the absolute
errors, the sum of their squares, the RMSE and the pseudo R-squared (1 - L2 / the sum of squares of {depvar} around its mean); for a classification
the counts of actual by predicted class, the share misclassified, the Brier score and the log loss. They are the in-sample errors of R's summary of
a model ({cmd:predict} after {cmd:bart_machine}), and those of R's {cmd:k_fold_cv} (the out-of-fold predictions of {cmd:k_fold_cv, generate()}). Observations with a missing value in either variable are left out.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}
{phang2}{cmd:. bart_machine y x1-x5, seed(1)}{p_end}
{phang2}{cmd:. bart_predict_for_test_data y if test, generate(yhat_test)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. bart_predict_for_test_data y yhat}{p_end}
{phang2}{cmd:. k_fold_cv, k_folds(10) generate(oof)}{p_end}
{phang2}{cmd:. bart_predict_for_test_data y oof1}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_predict_for_test_data} stores the following in {cmd:r()}:

{synoptset 28 tabbed}{...}
{p2col 5 28 32 2: Scalars}{p_end}
{synopt:{cmd:r(N)}}number of observations{p_end}
{synopt:{cmd:r(num_classes)}}classification: the number of classes{p_end}
{synopt:{cmd:r(L1_err)}}regression: the sum of the absolute errors{p_end}
{synopt:{cmd:r(L2_err)}}regression: the sum of the squared errors{p_end}
{synopt:{cmd:r(rmse)}}regression: the root mean squared error{p_end}
{synopt:{cmd:r(PseudoRsq)}}regression: 1 - L2 / the sum of squares of {depvar} around its mean{p_end}
{synopt:{cmd:r(check_loss)}}after a model with option {cmd:quantile()}, whose four results above are missing: the mean check loss{p_end}
{synopt:{cmd:r(PseudoR1)}}after that option: 1 - its ratio to that of the sample quantile of {depvar}{p_end}
{synopt:{cmd:r(share_below)}}after that option: the share of the observations at most their predictions, about the quantile for a good model{p_end}
{synopt:{cmd:r(misclassification_error)}}classification: the share misclassified{p_end}
{synopt:{cmd:r(brier_score)}}classification: the mean squared difference between the probability and the 0/1 outcome{p_end}
{synopt:{cmd:r(log_loss)}}classification: the log loss{p_end}
{p2col 5 28 32 2: Matrices}{p_end}
{synopt:{cmd:r(counts)}}classification: actual (rows) by predicted (columns), the class of {opt positive()} first; three or more classes: in the order of the variables{p_end}


{title:Also see}

{pstd}
{help bartmachine}, {help k_fold_cv}.{p_end}
