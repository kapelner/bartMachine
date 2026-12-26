{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:extract_raw_node_data} {hline 2}}the nodes of the trees of a posterior sample (R's extract_raw_node_data()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:extract_raw_node_data} {ifin} [{cmd:using} {it:filename}] [{cmd:,} {opt g(#)} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt g(#)}}the posterior sample, from 1; default 1{p_end}
{synopt:{opt replace}}with {cmd:using}: overwrite the file{p_end}
{synoptline}


{title:Description}

{pstd}
R's {cmd:extract_raw_node_data(g = #)}: a row per node of the trees of the posterior sample, the trees in their order and the nodes of a tree
root first, in {cmd:r(nodes)}, with the columns tree, node (the position in the tree, 0 for the root), depth, is_leaf, left (the position of the
left daughter; the right one is the next), split_feature (from 0, in the order of {cmd:e(features)}), split_value, missing_right, leaf_value
(on the scale of the trees), num_records, y_avg, posterior_mean and posterior_variance (missing where they are not defined). The numbers of
records and the posterior moments need the training data: the estimation sample of a fit in this session. y_avg and the posterior mean also need
the option {opt keep_leaf_y_avg} of the fit.

{pstd}
A matrix has at most 800 rows. With {cmd:using} the table is written to a CSV file, of any length, to be read with {cmd:import delimited}, and not to {cmd:r(nodes)}.


{title:Examples}

{phang2}{cmd:. extract_raw_node_data, g(40)}{p_end}
{phang2}{cmd:. matrix list r(nodes)}{p_end}


{title:Stored results}

{pstd}
{cmd:extract_raw_node_data} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_nodes)}}number of nodes{p_end}
{synopt:{cmd:r(num_leaves)}}number of leaves{p_end}
{synopt:{cmd:r(sample)}}the posterior sample{p_end}
{synopt:{cmd:r(with_data)}}1 if the training data were used{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}with {cmd:using}: the file that was written{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(nodes)}}the nodes (at most 800){p_end}

{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
