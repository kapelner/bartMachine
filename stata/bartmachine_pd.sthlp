{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_pd} {hline 2}}partial dependence of the prediction on a feature{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_pd} {it:feature} {ifin} [{cmd:,} {opth values(numlist)} {opt level(#)} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth values(numlist)}}the values of the feature; plain numbers, {it:a}{cmd:/}{it:b} and {it:a}{cmd:(}{it:d}{cmd:)}{it:b}{p_end}
{synopt:{opt level(#)}}coverage of the interval in percent; default {cmd:c(level)}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Gives the average prediction over the observations if {it:feature} had each of several values in all of them, with a credible interval, as R's pd_plot(). For a classification it is on the probit scale. {it:feature} is one of {cmd:e(features)}: a numeric predictor, or the indicator of a level of a factor ({it:varname}{cmd:_}{it:level}).

{pstd}
After a model of three or more classes the averages are of the probability of every class, and {cmd:r(pd)} has the rows of the first class, then those of the second, ...
with the column {cmd:class}, the number of the class in {cmd:e(classes)}; {cmd:bartmachine_graph pd} draws a graph per class.

{pstd}
Without {opt values()}, a numeric predictor is evaluated at its quantiles 5%, 10%, 20%, ..., 90%, 95% in these observations (as R does) and an indicator at 0 and 1. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bartmachine_use} there is no estimation sample, and all observations are used. Observations that the model cannot predict (a missing predictor, without {opt usemissing}) are left out.

{pstd}
{cmd:bartmachine_graph pd} draws the last result.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_pd weight}{p_end}
{phang2}{cmd:. bartmachine_pd weight, values(2000(500)4500) level(90)}{p_end}
{phang2}{cmd:. bartmachine_graph pd}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_pd} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_values)}}number of values{p_end}
{synopt:{cmd:r(level)}}coverage of the interval in percent{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(feature)}}the feature{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(pd)}}values by {cmd:value}, {cmd:mean}, {cmd:lower}, {cmd:upper} (and {cmd:class}){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
