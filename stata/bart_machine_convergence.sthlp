{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about has the sampler converged? diagnostics and graphs. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help bart_machine_convergence##bart_machine_convergence:bart_machine_convergence}}convergence diagnostics of the sampler (R's bart_machine_convergence_diagnostics()){p_end}
{synopt:{help bart_machine_convergence##plot_convergence_diagnostics:plot_convergence_diagnostics}}how the sampler went (R's plot_convergence_diagnostics()){p_end}
{synoptline}


{hline}

{marker bart_machine_convergence}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_convergence} {hline 2}}convergence diagnostics of the sampler (R's bart_machine_convergence_diagnostics()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_convergence} {ifin} [{cmd:,} {opt num_rows(#)} {opt rows(numlist)} {opt rhat_threshold(#)} {opt geweke_frac1(#)} {opt geweke_frac2(#)} {opt geweke_z_threshold(#)} {opt max_rows_shown(#)} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_rows(#)}}check f(x) at so many evenly spaced observations of the training data; default 50 (0 after {helpb bart_machine_save##bart_machine_load:bart_machine_load}){p_end}
{synopt:{opt rows(numlist)}}check f(x) at these observations instead, numbered from 1 within the training data{p_end}
{synopt:{opt rhat_threshold(#)}}R-hat above which a quantity is flagged; default 1.01{p_end}
{synopt:{opt geweke_frac1(#)}}share of the draws of a chain at its start that Geweke's test compares; default 0.1{p_end}
{synopt:{opt geweke_frac2(#)}}share at its end; default 0.5{p_end}
{synopt:{opt geweke_z_threshold(#)}}|z| above which a quantity is flagged; default 1.96{p_end}
{synopt:{opt max_rows_shown(#)}}flagged observations named in the output; default 10{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}


{title:Description}

{pstd}
R's {cmd:bart_machine_convergence_diagnostics()} and its print(), line for line: the rank-normalised split R-hat, the bulk and tail effective
sample sizes and the Geweke z-scores of each chain (Vehtari et al. 2021; Geweke 1992) of sigma^2 (regression), k (if sampled), the number of
leaves and f(x) at observations of the training data (for a classification on the probit scale), with the quantities that are flagged.

{pstd}
The training data are the estimation sample or, if {it:if} or {it:in} is given, those observations, which must be as many as those of the fit.
After {helpb bart_machine_save##bart_machine_load:bart_machine_load} there are no training data and f(x) is not checked; as in R, a loaded model has only its kept draws.

{pstd}
Of a model with a linear part, random intercepts, a censored or ordinal response, unequal variances or {opt response_transform(log)}, f(x) is that of the whole model, with the linear part and
the intercepts: the latent mean of an ordinal response, and on the scale of the logarithm with {opt response_transform(log)}.

{pstd}
Of a model of three or more classes, the quantities are the number of leaves of every forest and the probability of every class at the observations. Such a model that was
loaded has no record of its chains, which is an error.

{pstd}
R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or draws. The sigsq of a model with {opt heteroskedastic} is a constant, so it has no R-hat (missing), as the printed line says; look at that of f(x).


{title:Examples}

{phang2}{cmd:. bart_machine_convergence}{p_end}
{phang2}{cmd:. bart_machine_convergence, rows(5 1 60) rhat_threshold(1.05) max_rows_shown(1)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_convergence} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(max_rhat)}}the largest R-hat{p_end}
{synopt:{cmd:r(converged)}}1 if no R-hat is above the threshold, else 0 (missing if none could be computed){p_end}
{synopt:{cmd:r(num_chains)}}number of chains{p_end}
{synopt:{cmd:r(draws_per_chain)}}draws of each chain{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(rows)}}the observations whose f(x) was checked{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(diagnostics)}}a row per quantity: quantity (0 sigma^2, 1 k, 2 number of leaves, 3 f(x), 4 the probability of a class, 5 the variance of random intercepts), row, rhat, ess_bulk, ess_tail, flag, geweke_z_max, geweke_flag and, of three or more classes, class (its number, from 1, in {cmd:e(classes)}) (not stored if there are more than 800 rows){p_end}


{hline}

{marker plot_convergence_diagnostics}{...}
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
{helpb bart_machine_convergence##bart_machine_convergence:bart_machine_convergence} gives the diagnostics as numbers, and {helpb bartmachine_graph} says how the graphs are made.


{title:Examples}

{phang2}{cmd:. plot_convergence_diagnostics}{p_end}
{phang2}{cmd:. plot_convergence_diagnostics, plots(sigsqs) name(sigma)}{p_end}
{phang2}{cmd:. graph export convergence.png, name(bartmachine) replace}{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
