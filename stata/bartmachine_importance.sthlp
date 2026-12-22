{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_importance} {hline 2}}inclusion proportions of the features{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_importance} {ifin} [{cmd:,} {opt replicates(#)} {opt counttrees} {opt splitprobs} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replicates(#)}}fit so many models again{p_end}
{synopt:{opt counttrees}}count the trees that use a feature and not its splits{p_end}
{synopt:{opt splitprobs}}of the fitted model: also the posterior means of the split probabilities of the sparse prior; not with {opt replicates()}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bartmachine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Without {opt replicates()}, shows the share of all splits of the fitted model that are on each feature (also in {cmd:e(inclusion)}) or, with {opt counttrees}, in the counts of the trees that use the features, as R's get_var_props_over_chain(). No model is fitted. {opt splitprobs} adds the column split_prob, R's fit$split_probs: an error for a model fitted with {opt nosparse} and for one loaded with {helpb bartmachine_use}, which does not keep them. {helpb bartmachine_draws} has the counts of each draw.

{pstd}
With {opt replicates(#)}, fits so many models (at least 2) and gives the mean and the standard deviation of the shares over them, as R's investigate_var_importance(). Few trees, such as {cmd:trees(20)}, make the features compete for the splits. The models are fitted with the variables and the options of the fit of {helpb bartmachine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bartmachine_use} there is no estimation sample, and all observations are used.

{pstd}
After a model of three or more classes, R's investigate_var_importance() fits no other models: the column mean is the average of the shares over the forests of the model, and
the columns class# are those of the forest of each class (# is its number in {cmd:e(classes)}). Only {opt counttrees} is allowed then.

{pstd}
{cmd:bartmachine_graph importance} draws the last result with {opt replicates()}, or after three or more classes.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_importance}{p_end}
{phang2}{cmd:. bartmachine_importance, replicates(5) trees(20)}{p_end}
{phang2}{cmd:. bartmachine_graph importance}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_importance} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(replicated)}}1 if {opt replicates()} was given{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(importance)}}features by {cmd:proportion} (and {cmd:split_prob}), or by {cmd:mean} and {cmd:sd}; after three or more classes by {cmd:mean} and {cmd:class}#{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
