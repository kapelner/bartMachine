{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about the nodes of the trees, the leaves of observations, and projection weights. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help extract_raw_node_data##extract_raw_node_data:extract_raw_node_data}}the nodes of the trees of a posterior sample (R's extract_raw_node_data()){p_end}
{synopt:{help extract_raw_node_data##node_prediction_training_data:node_prediction_training_data}}the leaves of the trees that observations reach (R's node_prediction_training_data_indices()){p_end}
{synopt:{help extract_raw_node_data##get_projection_weights:get_projection_weights}}projection weights of the training observations (R's get_projection_weights()){p_end}
{synoptline}


{hline}

{marker extract_raw_node_data}{...}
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


{hline}

{marker node_prediction_training_data}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:node_prediction_training_data} {hline 2}}the leaves of the trees that observations reach (R's node_prediction_training_data_indices()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:node_prediction_training_data} {ifin} [{cmd:using} {it:filename}] [{cmd:,} {opt sample(#)} {opt same} {opt tree(#)} {opt generate(stub)} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt sample(#)}}the posterior sample, from 1; default 1{p_end}
{synopt:{opt same}}also which training observations are in the same leaf{p_end}
{synopt:{opt tree(#)}}with {opt same}: of this tree only, from 1{p_end}
{synopt:{opt generate(stub)}}keep the leaf in tree j in the new variable {it:stub}j{p_end}
{synopt:{opt replace}}with {cmd:using}: overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
The leaf that each observation of {it:if} and {it:in} (by default the estimation sample) reaches in every tree of a posterior sample, in {cmd:r(leaves)}: a
row per observation and a column per tree. A leaf is given by its position in the tree, the column node of {cmd:r(nodes)} of {helpb extract_raw_node_data##extract_raw_node_data:extract_raw_node_data} (0 is the root,
so a tree without splits has 0 everywhere); tree # here is the one with tree #-1 there.

{pstd}
With {opt same}, {cmd:r(same_leaf)} has a row per observation and a column per training observation (the estimation sample of a fit in this session): the number of
trees of the sample in which the two are in the same leaf or, with {opt tree(#)}, 1 if they are in that tree and else 0, which is what R's
{cmd:node_prediction_training_data_indices()} says for that sample and tree. A matrix has at most 800 rows and columns: with {cmd:using} this table is
written to a CSV file of the same rows and columns (t1, t2, ...), of any size, to be read with {cmd:import delimited}, and not to {cmd:r(same_leaf)}.

{pstd}
Observations with a missing predictor are left out if the model was fitted without {opt use_missing_data}; the variables of {opt generate()} are missing there.



{title:Examples}

{phang2}{cmd:. node_prediction_training_data in 1/3}{p_end}
{phang2}{cmd:. matrix list r(leaves)}{p_end}
{phang2}{cmd:. node_prediction_training_data in 1/3, sample(40) same tree(1)}{p_end}
{phang2}{cmd:. matrix list r(same_leaf)}{p_end}


{title:Stored results}

{pstd}
{cmd:node_prediction_training_data} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(sample)}}the posterior sample{p_end}
{synopt:{cmd:r(num_rows)}}number of observations{p_end}
{synopt:{cmd:r(num_trees)}}number of trees{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}with {cmd:using}: the file that was written{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(leaves)}}the leaves (not stored if there are more than 800 rows or trees){p_end}
{synopt:{cmd:r(same_leaf)}}with {opt same} (at most 800 rows and columns){p_end}


{hline}

{marker get_projection_weights}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:get_projection_weights} {hline 2}}projection weights of the training observations (R's get_projection_weights()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:get_projection_weights} {ifin} [{cmd:using} {it:filename}] [{cmd:,} {opt regression_kludge} {opt replace} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt regression_kludge}}R's regression_kludge: see below{p_end}
{synopt:{opt replace}}with {cmd:using}: overwrite the file{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}


{title:Description}

{pstd}
R's {cmd:get_projection_weights()}: the weight of every training observation (the estimation sample of a fit in this session) in the
prediction at each observation of {it:if} and {it:in} (by default the estimation sample), in {cmd:r(weights)}, a row per observation and a column
per training observation. Each row sums to 1. A matrix has at most 800 rows and columns: with {cmd:using} the weights are written to a CSV file of the same rows and columns
(t1, t2, ...), of any size, to be read with {cmd:import delimited}, and not to {cmd:r(weights)}.

{pstd}
{opt regression_kludge} multiplies the weights by the slope of the least-squares line of the predictions at these observations on the averages of the
training responses with the weights, as R's {cmd:regression_kludge = TRUE} (regression only). The rows then sum to that slope.


{title:Examples}

{phang2}{cmd:. get_projection_weights in 1/5}{p_end}
{phang2}{cmd:. matrix list r(weights)}{p_end}


{title:Stored results}

{pstd}
{cmd:get_projection_weights} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_rows)}}number of observations weighed{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}with {cmd:using}: the file that was written{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(weights)}}the weights (at most 800 rows and columns){p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
