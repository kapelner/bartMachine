{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:get_var_counts_over_chain} {hline 2}}the numbers of splits on each feature in every draw (R's get_var_counts_over_chain()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_var_counts_over_chain} {cmd:using} {it:filename} [{cmd:,} {opt type(string)} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt type(string)}}{cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the number of splits on each feature in each posterior draw or, with {cmd:type(trees)}, the number of trees that split on it, as R's
{cmd:get_var_counts_over_chain()}, to a CSV file with a row per draw, to be read with {cmd:import delimited}. They are not returned as a matrix, which in some editions of Stata is too small for them.
Without an extension, {cmd:.csv} is added.

{pstd}
{helpb get_var_props_over_chain} gives their shares over all draws.


{title:Examples}

{phang2}{cmd:. get_var_counts_over_chain using splits, replace}{p_end}
{phang2}{cmd:. get_var_counts_over_chain using trees, type(trees) replace}{p_end}


{title:Stored results}

{pstd}
{cmd:get_var_counts_over_chain} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws (rows of the file){p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
