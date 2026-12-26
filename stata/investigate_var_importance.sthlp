{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:investigate_var_importance} {hline 2}}inclusion proportions of the features over several models (R's investigate_var_importance()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:investigate_var_importance} {ifin} [{cmd:,} {opt num_replicates(#)} {opt type(string)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_replicates(#)}}fit so many models again, at least 2; default 5{p_end}
{synopt:{opt type(string)}}{cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Fits several models and gives the mean and the standard deviation of the shares over them, as R's investigate_var_importance(). Few trees, such as {cmd:num_trees(20)}, make the features compete for the splits. The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_load} there is no estimation sample, and all observations are used. {helpb get_var_props_over_chain} gives the shares of the fitted model itself.

{pstd}
After a model of three or more classes, R's investigate_var_importance() fits no other models: the column mean is the average of the shares over the forests of the model, and
the columns class# are those of the forest of each class (# is its number in {cmd:e(classes)}). Only {opt type()} is allowed then.

{pstd}
{cmd:bartmachine_graph investigate_var_importance} draws the last result.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the models are ordinal too, with the linear covariates and the random intercepts of the model, which are not among the features.

{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. investigate_var_importance, num_replicates(5) num_trees(20)}{p_end}
{phang2}{cmd:. bartmachine_graph investigate_var_importance}{p_end}


{title:Stored results}

{pstd}
{cmd:investigate_var_importance} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(replicated)}}1 if models were fitted again, 0 after three or more classes{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(importance)}}features by {cmd:mean} and {cmd:sd}; after three or more classes by {cmd:mean} and {cmd:class}#{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
