{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:rmse_by_num_trees} {hline 2}}RMSE by number of trees{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:rmse_by_num_trees} {ifin} [{cmd:,} {opth num_trees(numlist)} {opt num_replicates(#)} {opt in_sample} {opt holdout_share(#)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth num_trees(numlist)}}the numbers of trees; default 5 10 20 30 40 50 100 150 200{p_end}
{synopt:{opt num_replicates(#)}}fits per number of trees; default 4{p_end}
{synopt:{opt in_sample}}the error on the training data{p_end}
{synopt:{opt holdout_share(#)}}share of the observations that is held out; default 0.3{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Fits regressions with each of several numbers of trees, several times, and gives the root mean squared error of each on observations that were held out at random or, with {opt in_sample}, on the data themselves (R's rmse_by_num_trees()). For regressions only. The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there is no estimation sample, and all observations are used.

{pstd}
{cmd:bartmachine_graph rmse_by_num_trees} draws the last result.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. rmse_by_num_trees, num_trees(10 50 100 200) num_replicates(3)}{p_end}
{phang2}{cmd:. bartmachine_graph rmse_by_num_trees}{p_end}


{title:Stored results}

{pstd}
{cmd:rmse_by_num_trees} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(insample)}}1 with {opt in_sample}{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(treecounts)}}the numbers of trees{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(rmse)}}replicates by numbers of trees{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
