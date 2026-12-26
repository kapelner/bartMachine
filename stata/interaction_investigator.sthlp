{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:interaction_investigator} {hline 2}}interactions of the features{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:interaction_investigator} {ifin} [{cmd:,} {opt num_replicates(#)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_replicates(#)}}fit so many models again{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Without {opt num_replicates()}, gives for every pair of features the number of times that a tree of the fitted model splits on one below a split on the other (the upper triangle of a matrix).

{pstd}
With {opt num_replicates(#)}, fits so many models (at least 2) and gives the mean and the standard deviation of these counts, as R's interaction_investigator(). The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_load} there is no estimation sample, and all observations are used.

{pstd}
{cmd:bartmachine_graph interaction_investigator} draws the last result with {opt num_replicates()}.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the models are ordinal too, with the linear covariates and the random intercepts of the model, which are not among the features.

{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. interaction_investigator}{p_end}
{phang2}{cmd:. interaction_investigator, num_replicates(5) num_trees(20)}{p_end}
{phang2}{cmd:. bartmachine_graph interaction_investigator, num_var_plot(10)}{p_end}


{title:Stored results}

{pstd}
{cmd:interaction_investigator} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(replicated)}}1 if {opt num_replicates()} was given{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(counts)}}without {opt num_replicates()}: features by features{p_end}
{synopt:{cmd:r(mean)}}with {opt num_replicates()}: mean counts, upper triangle, the rest missing{p_end}
{synopt:{cmd:r(sd)}}with {opt num_replicates()}: their standard deviations{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
