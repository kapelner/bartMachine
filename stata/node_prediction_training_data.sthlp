{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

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
row per observation and a column per tree. A leaf is given by its position in the tree, the column node of {cmd:r(nodes)} of {helpb extract_raw_node_data} (0 is the root,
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


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
