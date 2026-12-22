{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:predict} {hline 2}}predictions, intervals and posterior draws after bartmachine{p_end}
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
{synopt:{opt class}}the predicted class: {cmd:e(class1)} where its probability is above {opt probrule()}, else {cmd:e(class0)}{p_end}
{synopt:{opt credible}}ends of the credible interval of the regression function, or of the probability: two new variables{p_end}
{synopt:{opt prediction}}ends of the prediction interval of a new response (regression): two new variables{p_end}
{synopt:{opt draws}}every posterior draw, in {it:newvar}{cmd:1}, {it:newvar}{cmd:2}, ...{p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt probrule(#)}}with {opt class}: the probability above which the class is {cmd:e(class1)}; default 0.5{p_end}
{synopt:{opt average(names)}}with {opt mean} or {opt pr}: the average of the posterior means (or probabilities) of these models, which have the predictors of the current one (name it to include it), by the engine, as R's {cmd:predict()} of a {cmd:bartMachineArr}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have, which predictions ignore; after every kind of model{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
{cmd:predict} after {helpb bartmachine} or {helpb bartmachine_use} creates new variables, always as doubles (a storage type before the name is accepted and ignored), for all observations of {it:if} and {it:in}, in or out of the estimation sample. The data in memory must have the predictors of the model under their names; the levels of factors are matched by their text (see {help bartmachine}).

{pstd}
If the model was fitted without {opt usemissing}, observations with a missing predictor get missing values, and a note says how many.

{pstd}
With {opt draws}, {it:newvar} is a stub: the variables {it:newvar}{cmd:1}, {it:newvar}{cmd:2}, ... hold the posterior draws of the regression function, or of the probability, one variable per draw ({cmd:e(num_samples)} of them).


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine price mpg weight i.foreign, seed(1) chains(4)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. predict lo hi, credible level(90)}{p_end}
{phang2}{cmd:. predict plo phi if foreign, prediction}{p_end}
{phang2}{cmd:. predict draw, draws}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
