{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:get_projection_weights} {hline 2}}projection weights of the training observations (R's get_projection_weights()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_projection_weights} {ifin} [{cmd:using} {it:filename}] [{cmd:,} {opt regression_kludge} {opt replace} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt regression_kludge}}R's regression_kludge: see below{p_end}
{synopt:{opt replace}}with {cmd:using}: overwrite the file{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}


{title:Description}

{pstd}
R's {cmd:get_projection_weights()}: the weight of every training observation (the estimation sample of a fit in this session) in the
prediction at each observation of {it:if} and {it:in} (by default the estimation sample), in {cmd:r(weights)}, a row per observation and a column
per training observation. Each row sums to 1. A matrix has at most 800 rows and columns: with {cmd:using} the weights are written to a CSV file of the same rows and columns
(t1, t2, ...), of any size, to be read with {cmd:import delimited}, and not to {cmd:r(weights)}.

{pstd}
{opt regression_kludge} multiplies the weights by the slope of the least-squares line of the predictions at these observations on the averages of the
training responses with the weights, as R's {cmd:regression_kludge = TRUE} (regression only). The rows then sum to that slope.


{title:Examples}

{phang2}{cmd:. get_projection_weights in 1/5}{p_end}
{phang2}{cmd:. matrix list r(weights)}{p_end}


{title:Stored results}

{pstd}
{cmd:get_projection_weights} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_rows)}}number of observations weighed{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}with {cmd:using}: the file that was written{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(weights)}}the weights (at most 800 rows and columns){p_end}

{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
