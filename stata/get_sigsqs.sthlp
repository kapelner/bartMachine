{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:get_sigsqs} {hline 2}}the posterior draws of sigma^2 (R's get_sigsqs()){p_end}
{p2col:{cmd:get_error_density} {hline 2}}the density of nonparametric errors (R's get_error_density()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_sigsqs} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{p 8 20 2}
{cmd:get_error_density} {cmd:using} {it:filename} [{cmd:,} {opth grid(numlist)} {opt level(#)} {opt draws} {opt threads(#)} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replace}}overwrite the file{p_end}
{synopt:{opth grid(numlist)}}the errors at which the density is wanted; default 201 points between the 0.001 and the 0.999 quantile of an error{p_end}
{synopt:{opt level(#)}}the level of the credible intervals of the density, in percent; default {cmd:c(level)}{p_end}
{synopt:{opt draws}}a row per posterior draw instead of one per point{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the posterior draws of sigma^2, the variance of the errors of a regression, as R's {cmd:get_sigsqs()}, to a CSV file with a row per draw, to be read with {cmd:import delimited}. They are not returned as a matrix, which in some editions of Stata is too small for them.
Without an extension, {cmd:.csv} is added.

{pstd}
{cmd:bartmachine_graph sigsqs} draws their histogram, and {cmd:e(sigsq_mean)} is their average.

{pstd}
After {helpb bart_machine} with {opt nonparametric_errors}, {cmd:get_sigsqs} writes the draws of the variance of the errors, and {cmd:get_error_density} their estimated density, as R's
{cmd:get_error_density()}: a row per point with {cmd:grid}, {cmd:density} (the posterior mean, which is the predictive density of an error), {cmd:ci_lower_bd} and {cmd:ci_upper_bd}. With
{opt draws} it writes a row per posterior draw: {cmd:num_clusters}, the number of clusters of the observations, {cmd:concentration}, and the density at every point, {cmd:density1}, {cmd:density2}, ...

{pstd}
After {helpb bart_machine} with {opt heteroskedastic}, the draws are not the variance of the noise but a constant, the squared range of the response, and {cmd:e(sigsq_mean)} is missing. The summary prints the range of the noise instead, and {cmd:predict} with {opt sd} gives that of every record.


{title:Examples}

{phang2}{cmd:. get_sigsqs using sigsq, replace}{p_end}
{phang2}{cmd:. bartmachine_graph sigsqs}{p_end}
{phang2}{cmd:. bart_machine y x1-x5, nonparametric_errors seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. get_error_density using errors, replace}{p_end}


{title:Stored results}

{pstd}
{cmd:get_sigsqs} and {cmd:get_error_density} store the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws (rows of the file, but for {cmd:get_error_density} without {opt draws}){p_end}
{synopt:{cmd:r(num_points)}}{cmd:get_error_density}: points of the grid{p_end}
{synopt:{cmd:r(num_clusters_mean)}}{cmd:get_error_density}: the average number of clusters{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
