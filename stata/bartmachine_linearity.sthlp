{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_linearity} {hline 2}}test of whether the response is linear in the predictors (R's linearity_test()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_linearity} {ifin} [{cmd:,} {opt permutations(#)} {opt stopalpha(#)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt permutations(#)}}number of permutations; default 100{p_end}
{synopt:{opt stopalpha(#)}}stop early once the p-value cannot fall below this (R's stop_alpha); by default no early stop{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bartmachine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}


{title:Description}

{pstd}
R's {cmd:linearity_test(X = X, y = y)} for the response and the predictors of the regression fitted by {helpb bartmachine}: the residuals of
the least-squares regression of the response on the predictors (factors as indicators) are modelled by BART, and the permutation test of all
predictors of that model ({helpb bartmachine_permtest}) says whether they explain the residuals, that is whether the linear model misses
something. The observations are those of the estimation sample or, with {it:if} or {it:in}, those.

{pstd}
Permuting assumes that the residuals are exchangeable, which unequal variances break, so the test takes heteroskedasticity for non-linearity. In
bartMachine's calibration study ({cmd:calibration/inference/linearity_study.R}: 200 data sets per cell, 100 permutations, 50 trees), a response
linear in its mean whose noise sd rises from 0.5 to 1.5 along one predictor was rejected at n = 500 in 10.5% of the data sets at the 5% level and
17% at the 10% level, about twice the promised rate (1% and 2.5% at n = 100). A rejection therefore says that the residuals are not exchangeable
noise (non-linearity or heteroskedasticity), not necessarily that the mean is non-linear: check the residuals' spread, e.g. plotted against the
fitted values, before concluding. With homoskedastic linear data the test is conservative (at most 4.5% rejected at the 5% level, 0 to 1.5% at
n = 100), which costs it power against small departures, especially with few records.


{title:Examples}

{phang2}{cmd:. bartmachine_linearity, permutations(99) stopalpha(0.05)}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_linearity} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(p)}}p-value{p_end}
{synopt:{cmd:r(fit)}}pseudo R-squared of the model of the residuals{p_end}
{synopt:{cmd:r(num_permutations)}}number of permutations done{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(permuted)}}fits of the permuted models{p_end}

{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
