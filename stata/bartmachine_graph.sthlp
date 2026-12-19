{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_graph} {hline 2}}the graphs of bartMachine{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_graph} {it:kind} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{synopt:{opt plots(names)}}convergence: any of {cmd:sigsqs mhacceptance numnodes treedepths}{p_end}
{synopt:{opt against(string)}}errors: {cmd:fitted} (default) or {cmd:response}{p_end}
{synopt:{opt intervals(string)}}yvsyhat: {cmd:none} (default), {cmd:credible} or {cmd:prediction}{p_end}
{synopt:{opt outofsample}}yvsyhat: the data are not those of the fit (for the title){p_end}
{synopt:{opt level(#)}}coverage of intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt sigma}}sigsq: draws of sigma, not sigma^2{p_end}
{synopt:{opt numplot(#)}}only so many of the features, or pairs, with the largest values{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Draws the figures of the R package, with their content, titles and colors, as Stata graphs. {it:kind} is one of

{pstd}
{cmd:convergence}: sigma^2 by iteration (regression), the share of the trees whose proposals were accepted, and the numbers of nodes and the depths of the trees; option {opt plots()}. Not for a model that was loaded from a file, which has no record of its sampler.

{pstd}
{cmd:errors}: the normal QQ plot of the residuals with the Shapiro-Wilk test, and the residuals against the fitted values or, with {cmd:against(response)}, against the response (regression).

{pstd}
{cmd:yvsyhat}: fitted against actual values (regression); options {opt intervals()}, {opt level()}, {opt outofsample}.

{pstd}
{cmd:sigsq}: histogram of the posterior draws of sigma^2 or, with {opt sigma}, of sigma; option {opt level()}.

{pstd}
{cmd:pd}, {cmd:importance}, {cmd:interactions}, {cmd:rmse}, {cmd:permtest}, {cmd:select}: the last result of {helpb bartmachine_pd}, {helpb bartmachine_importance} and {helpb bartmachine_interactions} (with {opt replicates()}), {helpb bartmachine_rmse}, {helpb bartmachine_permtest} and {helpb bartmachine_select}; run that command first. Option {opt numplot()} for importance, interactions and select.

{pstd}
{cmd:errors} and {cmd:yvsyhat} use the data in memory. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bartmachine_use} there is no estimation sample, and all observations are used.

{pstd}
How it works: the data in memory are set aside with {cmd:preserve}, the numbers of the figure are put into an empty dataset, one {cmd:twoway} command per panel is run, several panels are put together with {cmd:graph combine}, and the data are restored. The graph is in memory under the name of {opt name()} and can be changed with the Graph Editor or saved with {cmd:graph export}. With several panels, they are also in memory as {it:name}{cmd:_1}, {it:name}{cmd:_2}, ...

{pstd}
Differences from R's figures: sizes of marks and lines follow Stata's scheme in a few steps, there is no grid in the panel, and limits of axes only widen an axis. A double quote, a left quote or a dollar sign in a label is replaced.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_graph convergence}{p_end}
{phang2}{cmd:. bartmachine_graph errors}{p_end}
{phang2}{cmd:. bartmachine_graph yvsyhat, intervals(credible) name(fit)}{p_end}
{phang2}{cmd:. bartmachine_graph sigsq, sigma}{p_end}
{phang2}{cmd:. graph export convergence.png, name(bartmachine) replace}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
