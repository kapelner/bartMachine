{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_select} {hline 2}}variable selection by permutation{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_select} {ifin} [{cmd:,} {opt replicates(#)} {opt permutations(#)} {opt seltrees(#)} {opt selalpha(#)} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replicates(#)}}models of the data; default of the Python package: 10{p_end}
{synopt:{opt permutations(#)}}models of permuted data; default 100. A level of {opt selalpha()} needs at least 1/selalpha - 1{p_end}
{synopt:{opt seltrees(#)}}trees of these models; default 20{p_end}
{synopt:{opt selalpha(#)}}level of the selection; default 0.05{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{it:options of the models}}any option of {helpb bartmachine} for the sampler, the prior and the splits, to change those of the fit{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014; R's var_selection_by_permute()): the inclusion proportions of models of the data are compared with those of models of data whose response was permuted, by three rules, the local one (the least strict), the global SE and the global max (the strictest).

{pstd}
The models are fitted with the variables and the options of the fit of {helpb bartmachine}, changed by the options given here. The observations are those of the estimation sample or, if {it:if} or {it:in} is given, those. After {helpb bartmachine_use} there is no estimation sample, and all observations are used. The number of trees of these models is {opt seltrees()}, not that of the fit: few trees make the features compete.

{pstd}
The features are those of the model: a factor has one per level. {cmd:bartmachine_graph select} draws the last result.

{pstd}
This takes long: ({opt replicates()} + {opt permutations()}) models are fitted.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_select}{p_end}
{phang2}{cmd:. bartmachine_select, replicates(5) permutations(50) seed(2)}{p_end}
{phang2}{cmd:. bartmachine_graph select}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_select} stores the following in {cmd:r()}:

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
