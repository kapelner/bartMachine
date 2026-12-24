{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:var_selection_by_permute} {hline 2}}variable selection by permutation{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:var_selection_by_permute} {ifin} [{cmd:,} {opt num_replicates(#)} {opt num_permutations(#)} {opt num_trees(#)} {opt alpha(#)} {opt verbose} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_replicates(#)}}models of the data; default 10{p_end}
{synopt:{opt num_permutations(#)}}models of permuted data; default 100. A level of {opt alpha()} needs at least 1/alpha - 1{p_end}
{synopt:{opt num_trees(#)}}trees of these models; default 20{p_end}
{synopt:{opt alpha(#)}}level of the selection; default 0.05{p_end}
{synopt:{opt verbose}}show R's warning if there are too few permutations for any variable to be selected{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bart_machine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014; R's var_selection_by_permute()): the inclusion proportions of models of the data are compared with those of models of data whose response was permuted, by three rules, the local one (the least strict), the global SE and the global max (the strictest).

{pstd}
The models are fitted with the variables and the options of the fit of {helpb bart_machine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bart_machine_load} there is no estimation sample, and all observations are used. The number of trees of these models is {opt num_trees()}, not that of the fit: few trees make the features compete.

{pstd}
As in R, the models have one chain for a regression and one per thread for a classification, whatever {opt num_chains()} says, at most 250 iterations of burn-in and at least 100 samples; so the result for a classification depends on {opt threads()}, also with a seed.

{pstd}
The models always have uniform split probabilities, so {opt sparse} (of the fit or given here) is ignored: the sparse prior piles the splits of every model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.

{pstd}
How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification 40-65%, where the local rule found 60-90%. The error rates kept to {opt alpha()} in every setting. This is a property of the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.

{pstd}
{helpb var_selection_by_permute_cv} chooses among the three rules by cross-validation.

{pstd}
The features are those of the model: a factor has one per level. {cmd:bartmachine_graph var_selection_by_permute} draws the last result.

{pstd}
This takes long: ({opt num_replicates()} + {opt num_permutations()}) models are fitted.


{pstd}
After {helpb bart_machine:bart_machine, ordinal} the models are ordinal too, with the linear covariates and the random intercepts of the model, which are not among the features. They have a chain per thread, as in R.

{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. var_selection_by_permute}{p_end}
{phang2}{cmd:. var_selection_by_permute, num_replicates(5) num_permutations(50) seed(2)}{p_end}
{phang2}{cmd:. bartmachine_graph var_selection_by_permute}{p_end}


{title:Stored results}

{pstd}
{cmd:var_selection_by_permute} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(global_max_cutoff)}}what a share must exceed by the global max rule{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{synopt:{cmd:r(local)}}features chosen by the local rule{p_end}
{synopt:{cmd:r(global_se)}}by the global SE rule{p_end}
{synopt:{cmd:r(global_max)}}by the global max rule{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(selection)}}features by {cmd:proportion}, the three cutoffs, and 0/1 for each rule{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
