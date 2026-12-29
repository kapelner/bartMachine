{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_graph} {hline 2}}the graphs of the posterior of sigma^2 and of the results of other commands{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_graph} {it:kind} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{synopt:{opt level(#)}}coverage of intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt plot_sigma}}sigsqs: draws of sigma, not sigma^2{p_end}
{synopt:{opt num_var_plot(#)}}only so many of the features, or pairs, with the largest values{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Draws the figures of the R package, with their content, titles and colors, as Stata graphs. {it:kind} is one of

{pstd}
{cmd:sigsqs}: histogram of the posterior draws of sigma^2 or, with {opt plot_sigma}, of sigma; option {opt level()}.

{pstd}
{cmd:investigate_var_importance}, {cmd:interaction_investigator}, {cmd:rmse_by_num_trees}, {cmd:cov_importance_test}, {cmd:var_selection_by_permute}: the last result of {helpb investigate_var_importance##investigate_var_importance:investigate_var_importance}, {helpb investigate_var_importance##interaction_investigator:interaction_investigator} (with {opt num_replicates()}), {helpb rmse_by_num_trees}, {helpb cov_importance_test} and {helpb var_selection_by_permute##var_selection_by_permute:var_selection_by_permute}; run that command first. Option {opt num_var_plot()} for importance, interactions and select.

{pstd}
{helpb bart_machine_convergence##plot_convergence_diagnostics:plot_convergence_diagnostics}, {helpb plot_y_vs_yhat}, {helpb pd_plot} and {helpb check_assumption} draw their graphs themselves, in the same way.

{pstd}
How it works: the data in memory are set aside with {cmd:preserve}, the numbers of the figure are put into an empty dataset, one {cmd:twoway} command per panel is run, several panels are put together with {cmd:graph combine}, and the data are restored. The graph is in memory under the name of {opt name()} and can be changed with the Graph Editor or saved with {cmd:graph export}. With several panels, they are also in memory as {it:name}{cmd:_1}, {it:name}{cmd:_2}, ...

{pstd}
Differences from R's figures: sizes of marks and lines follow Stata's scheme in a few steps, there is no grid in the panel, and limits of axes only widen an axis. A double quote, a left quote or a dollar sign in a label is replaced.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_graph sigsqs, plot_sigma}{p_end}
{phang2}{cmd:. graph export sigma.png, name(bartmachine) replace}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
