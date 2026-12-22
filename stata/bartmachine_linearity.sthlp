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
the least-squares regression of the response on the predictors (factors as indicators) are modelled by BART, and that model is compared with
models of null draws of the residuals, as in the permutation test of all predictors ({helpb bartmachine_permtest}): it says whether the
predictors explain the residuals, that is whether the linear model misses something. The observations are those of the estimation sample or,
with {it:if} or {it:in}, those.

{pstd}
The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and
gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign
does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the
wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008;
re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages;
strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5%
(n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%. {opt permutations(#)} is the number of these draws.


{title:Examples}

{phang2}{cmd:. bartmachine_linearity, permutations(99) stopalpha(0.05)}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_linearity} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(p)}}p-value{p_end}
{synopt:{cmd:r(fit)}}pseudo R-squared of the model of the residuals{p_end}
{synopt:{cmd:r(num_permutations)}}number of sign-flip draws done{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(permuted)}}fits of the models of the sign-flip draws{p_end}

{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
