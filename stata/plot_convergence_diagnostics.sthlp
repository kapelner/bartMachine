{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:plot_convergence_diagnostics} {hline 2}}how the sampler went (R's plot_convergence_diagnostics()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:plot_convergence_diagnostics} [{cmd:,} {opt plots(names)} {opt name(name)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt plots(names)}}R's plots: any of {cmd:sigsqs mh_acceptance num_nodes tree_depths}; default all{p_end}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Draws sigma^2 by iteration (regression), the share of the trees whose proposals were accepted, and the numbers of nodes and the depths of the trees, one graph with a panel for each. Not
for a model that was loaded from a file, which has no record of its sampler.

{pstd}
{helpb bart_machine_convergence} gives the diagnostics as numbers, and {helpb bartmachine_graph} says how the graphs are made.


{title:Examples}

{phang2}{cmd:. plot_convergence_diagnostics}{p_end}
{phang2}{cmd:. plot_convergence_diagnostics, plots(sigsqs) name(sigma)}{p_end}
{phang2}{cmd:. graph export convergence.png, name(bartmachine) replace}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
