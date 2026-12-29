{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about how often the trees split on each feature. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help get_var_counts_over_chain##get_var_counts_over_chain:get_var_counts_over_chain}}the numbers of splits on each feature in every draw (R's get_var_counts_over_chain()){p_end}
{synopt:{help get_var_counts_over_chain##get_var_props_over_chain:get_var_props_over_chain}}the share of the splits of the model on each feature (R's get_var_props_over_chain()){p_end}
{synoptline}


{hline}

{marker get_var_counts_over_chain}{...}
{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:get_var_counts_over_chain} {hline 2}}the numbers of splits on each feature in every draw (R's get_var_counts_over_chain()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_var_counts_over_chain} {cmd:using} {it:filename} [{cmd:,} {opt type(string)} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt type(string)}}{cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the number of splits on each feature in each posterior draw or, with {cmd:type(trees)}, the number of trees that split on it, as R's
{cmd:get_var_counts_over_chain()}, to a CSV file with a row per draw, to be read with {cmd:import delimited}. They are not returned as a matrix, which in some editions of Stata is too small for them.
Without an extension, {cmd:.csv} is added.

{pstd}
{helpb get_var_counts_over_chain##get_var_props_over_chain:get_var_props_over_chain} gives their shares over all draws.


{title:Examples}

{phang2}{cmd:. get_var_counts_over_chain using splits, replace}{p_end}
{phang2}{cmd:. get_var_counts_over_chain using trees, type(trees) replace}{p_end}


{title:Stored results}

{pstd}
{cmd:get_var_counts_over_chain} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws (rows of the file){p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{hline}

{marker get_var_props_over_chain}{...}
{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:get_var_props_over_chain} {hline 2}}the share of the splits of the model on each feature (R's get_var_props_over_chain()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_var_props_over_chain} [{cmd:,} {opt type(string)} {opt splitprobs}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt type(string)}}{cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt splitprobs}}also the posterior means of the split probabilities of the sparse prior{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Shows the share of all splits of the fitted model that are on each feature (also in {cmd:e(inclusion)}) or, with {cmd:type(trees)}, in the counts of the trees that use the
features, as R's {cmd:get_var_props_over_chain()}. No model is fitted; {helpb investigate_var_importance##investigate_var_importance:investigate_var_importance} averages the shares over several models.

{pstd}
{opt splitprobs} adds the column split_prob, R's fit$split_probs: an error for a model fitted with {opt nosparse} and for one loaded with {helpb bart_machine_save##bart_machine_load:bart_machine_load}, which does not keep
them. {helpb get_var_counts_over_chain##get_var_counts_over_chain:get_var_counts_over_chain} has the counts of each draw.


{title:Examples}

{phang2}{cmd:. get_var_props_over_chain}{p_end}
{phang2}{cmd:. get_var_props_over_chain, type(trees) splitprobs}{p_end}


{title:Stored results}

{pstd}
{cmd:get_var_props_over_chain} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(importance)}}features by {cmd:proportion} (and {cmd:split_prob}){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
