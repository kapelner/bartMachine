{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_draws} {hline 2}}posterior draws as a CSV file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_draws} {cmd:using} {it:filename} [{cmd:,} {opt sigsq} | {opt splits}  {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt sigsq}}the draws of sigma^2 (regression){p_end}
{synopt:{opt splits}}the numbers of splits by feature{p_end}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the posterior draws of sigma^2, the variance of the errors of a regression ({opt sigsq}, the default), or the number of splits on each feature in each draw ({opt splits}), to a CSV file with a row per draw, to be read with {cmd:import delimited}. They are not returned as matrices, which in some editions of Stata are too small for them. Without an extension, {cmd:.csv} is added.

{pstd}
The draws of the regression function at the observations are made by {cmd:predict} {it:stub}{cmd:, draws}.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_draws using sigsq, replace}{p_end}
{phang2}{cmd:. bartmachine_draws using splits, splits replace}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_draws} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
