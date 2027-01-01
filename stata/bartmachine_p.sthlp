{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:predict} {hline 2}}predictions, intervals and posterior draws after bart_machine{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:predict} {newvar} {ifin} [{cmd:,} {opt mean} | {opt pr} | {opt class} | {opt draws}  {it:options}]

{p 8 20 2}
{cmd:predict} {it:newvar_lower} {it:newvar_upper} {ifin}{cmd:,} {c -(}{opt credible} | {opt prediction}{c )-} [{it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt mean}}posterior mean of the regression function or, for a classification, of the probability; the default{p_end}
{synopt:{opt pr}}the same, for classifications only{p_end}
{synopt:{opt class}}the predicted class: {cmd:e(class1)} where its probability is above {opt prob_rule_class()}, else {cmd:e(class0)}{p_end}
{synopt:{opt credible}}ends of the credible interval of the regression function, or of the probability: two new variables{p_end}
{synopt:{opt prediction}}ends of the prediction interval of a new response (regression): two new variables{p_end}
{synopt:{opt draws}}every posterior draw, in {it:newvar}{cmd:1}, {it:newvar}{cmd:2}, ...{p_end}
{synopt:{opt num_draws_per_row(#)}}with {opt prediction}: the interval from so many simulated responses per observation, and not the exact quantiles (R's {cmd:num_draws_per_row}){p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt prob_rule_class(#)}}with {opt class}: the probability above which the class is {cmd:e(class1)}; default 0.5{p_end}
{synopt:{opt summarize_posterior_via(name)}}for a regression: {cmd:mean} (the default), {cmd:median} or {cmd:mode} (the peak of a kernel density) of the posterior draws as the prediction, as in R{p_end}
{synopt:{opt average(names)}}with {opt mean} or {opt pr}: the average of the posterior means (or probabilities) of these models, which have the predictors of the current one (name it to include it), by the engine, as R's {cmd:predict()} of a {cmd:bartMachineArr}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt verbose}}show R's warnings: about levels of factors that the training data did not have, which predictions ignore, after every kind of model; and about means of a model of the logarithm of the response that a few extreme draws rule{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
{cmd:predict} after {helpb bart_machine} or {helpb bart_machine_save##bart_machine_load:bart_machine_load} creates new variables, always as doubles (a storage type before the name is accepted and ignored), for all observations of {it:if} and {it:in}, in or out of the estimation sample. The data in memory must have the predictors of the model under their names; the levels of factors are matched by their text (see {help bartmachine}).

{pstd}
{bf:After a model with more than trees} ({opt linear_covariates()}, {opt random_intercepts()}, {opt censored()}, {opt y_upper()}, {opt heteroskedastic} or {opt ordinal} of
{helpb bart_machine}): {opt mean}, {opt credible} and, for a regression, {opt prediction}, {opt sd} (the posterior mean of the standard deviation of the noise), {opt draws} and
{opt sddraws}; for two classes {opt pr}, {opt class}, {opt credible} and {opt draws}; for an ordinal response {opt pr} (the default: a new variable per category), {opt class}, {opt mean}
(the latent mean), {opt credible} (its interval) and {opt draws}, with {opt outcome(#)} those of the probability of that value. A level of {opt random_intercepts()} that the training data did
not have gets the intercept 0 and more noise. After {opt response_transform(log)} all are on the scale of the response, but {opt sd} and {opt sddraws} on that of its logarithm. After {opt quantile(#)} all are of that quantile of the response, and there are no
{opt prediction}, {opt sd} and {opt sddraws}.

{pstd}
After {opt response_transform(log)} with {opt heteroskedastic}, use {cmd:summarize_posterior_via(median)}: the posterior mean of such a model does not exist, and a few extreme draws can make the average far too large.

{pstd}
{bf:After a model of three or more classes}: {opt pr} (a new variable per class), {opt class}, and of the probability of the value {opt outcome(#)} of the response {opt credible} and
{opt draws}.

{pstd}
If the model was fitted without {opt use_missing_data}, observations with a missing predictor get missing values, and a note says how many.

{pstd}
With {opt draws}, {it:newvar} is a stub: the variables {it:newvar}{cmd:1}, {it:newvar}{cmd:2}, ... hold the posterior draws of the regression function, or of the probability, one variable per draw ({cmd:e(num_samples)} of them).


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bart_machine price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. predict lo hi, credible level(90)}{p_end}
{phang2}{cmd:. predict plo phi if foreign, prediction}{p_end}
{phang2}{cmd:. predict draw, draws}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
