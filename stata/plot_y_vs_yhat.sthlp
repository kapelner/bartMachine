{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:plot_y_vs_yhat} {hline 2}}fitted against actual values (R's plot_y_vs_yhat()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:plot_y_vs_yhat} {ifin} [{cmd:,} {opt intervals(string)} {opt level(#)} {opt outofsample} {opt name(name)} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt intervals(string)}}{cmd:none} (default), {cmd:credible} or {cmd:prediction}: R's credible_intervals and prediction_intervals{p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt outofsample}}the data are not those of the fit (for the title){p_end}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Draws the fitted against the actual values of a regression, also of one with a linear part, random intercepts, a censored response or unequal variances. With intervals it also
shows which of them cover the actual value.

{pstd}
It uses the data in memory. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there is no estimation
sample, and all observations are used. {helpb bartmachine_graph} says how the graphs are made.


{title:Examples}

{phang2}{cmd:. plot_y_vs_yhat}{p_end}
{phang2}{cmd:. plot_y_vs_yhat, intervals(credible) name(fit)}{p_end}
{phang2}{cmd:. plot_y_vs_yhat if test, intervals(prediction) outofsample}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
