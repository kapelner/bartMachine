{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:get_sigsqs} {hline 2}}the posterior draws of sigma^2 (R's get_sigsqs()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_sigsqs} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the posterior draws of sigma^2, the variance of the errors of a regression, as R's {cmd:get_sigsqs()}, to a CSV file with a row per draw, to be read with {cmd:import delimited}. They are not returned as a matrix, which in some editions of Stata is too small for them.
Without an extension, {cmd:.csv} is added.

{pstd}
{cmd:bartmachine_graph sigsqs} draws their histogram, and {cmd:e(sigsq_mean)} is their average.


{title:Examples}

{phang2}{cmd:. get_sigsqs using sigsq, replace}{p_end}
{phang2}{cmd:. bartmachine_graph sigsqs}{p_end}


{title:Stored results}

{pstd}
{cmd:get_sigsqs} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws (rows of the file){p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
