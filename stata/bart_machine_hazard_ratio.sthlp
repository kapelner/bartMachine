{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:bart_machine_hazard_ratio} {hline 2}}the hazard ratio of two sets of observations, after a survival model{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_hazard_ratio} {ifin}{cmd:,} {opth over(varname)} [{opt event(#)} {opt level(#)} {opt verbose} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth over(varname)}}required: 1 for the observations of the numerator, 0 for those of the denominator{p_end}
{synopt:{opt event(#)}}after {helpb bart_machine_competing_risks}: the cause; default 1{p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
After {helpb bart_machine_survival} and {helpb bart_machine_competing_risks}: the ratio of the average hazard of the observations where {opt over()} is 1 to that of those where
it is 0, at each time of the model's grid and, in the row {cmd:average}, over the whole follow-up (R's {cmd:bart_machine_hazard_ratio()}, whose two sets of new data are the two
groups of {opt over()}). The hazards need not be proportional, so the ratio may change with time. Without {it:if} and {it:in} the observations are the estimation sample if the model
was fitted in this session, else all.

{pstd}
To compare two groups with the same covariates, such as everybody treated with nobody treated, make two copies of each observation that differ in the treatment only, as in the
example.


{title:Examples}

{phang2}{cmd:. bart_machine_survival time died drug age, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. preserve}{p_end}
{phang2}{cmd:. expand 2, generate(copy)}{p_end}
{phang2}{cmd:. replace drug = copy}{p_end}
{phang2}{cmd:. bart_machine_hazard_ratio if !missing(copy), over(copy)}{p_end}
{phang2}{cmd:. restore}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_hazard_ratio} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(estimate)}}the hazard ratio over the whole follow-up: the posterior mean{p_end}
{synopt:{cmd:r(median)}}its posterior median{p_end}
{synopt:{cmd:r(lower)}, {cmd:r(upper)}}the ends of its credible interval{p_end}
{synopt:{cmd:r(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:r(num_times)}}number of times{p_end}
{synopt:{cmd:r(num_rows_1)}, {cmd:r(num_rows_0)}}number of observations of each group{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(hazard_ratio)}}times by time, estimate, median, lower, upper; the last row, {cmd:average}, is that of the whole follow-up (not stored if there are more than 800 rows){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
