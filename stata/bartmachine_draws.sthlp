{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_draws} {hline 2}}posterior draws that no function of R gives, as a CSV file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_draws} {cmd:using} {it:filename} {cmd:,} {opt concentrations} | {opt effects} | {opt dispersion} [{opt replace}]

{p 8 20 2}
{cmd:get_linear_part} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{p 8 20 2}
{cmd:get_cutpoints} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt concentrations}}the concentration of the split probabilities of the sparse prior{p_end}
{synopt:{opt effects}}after {helpb bart_machine_causal} and {helpb bart_machine_bcf}: the average effects ate, att and atc (only ate of a causal forest from a file); the ate of a causal forest is over all units, also with {opt exclude_flagged}{p_end}
{synopt:{opt dispersion}}after {helpb bart_machine_count} with {opt family(negative_binomial)}: the dispersion kappa{p_end}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes posterior draws to a CSV file, to be read with {cmd:import delimited}. Without an extension, {cmd:.csv} is added. The other draws are written by {helpb get_sigsqs} (sigma^2),
and {helpb get_var_counts_over_chain##get_var_counts_over_chain:get_var_counts_over_chain} (the numbers of splits).

{pstd}
{cmd:get_linear_part}, after {helpb bart_machine} with {opt linear_covariates()} or {opt random_intercepts()}, writes the posterior draws of beta_{it:x} for each linear predictor, of
intercept_{it:level} for each level and of tau_sq, the variance of the intercepts, as R's {cmd:get_linear_part()}, with a row per draw. They are not returned as a matrix, which in some
editions of Stata is too small for them.

{pstd}
{cmd:get_cutpoints}, after {helpb bart_machine} with {opt ordinal}, writes the posterior draws of the cutpoints of the latent variable, one fewer than the levels of the response, as R's
{cmd:get_cutpoints()}, with a row per draw.

{pstd}
{opt dispersion} has a row per draw.

{pstd}
{opt effects} has a row per draw and a column per average effect.

{pstd}
{opt concentrations} writes the draws of the concentration of the Dirichlet distribution of the split probabilities (R's fit$split_concentrations) after every
iteration of every chain, the burn-in included: a row per iteration, from 0 for the start, and a column per chain. It is an error for a model fitted with
{opt nosparse} and for one loaded with {helpb bart_machine_save##bart_machine_load:bart_machine_load}, which does not keep them.

{pstd}
The draws of the regression function at the observations are made by {cmd:predict} {it:stub}{cmd:, draws}.


{title:Examples}

{phang2}{cmd:. bartmachine_draws using concentrations, concentrations replace}{p_end}
{phang2}{cmd:. bart_machine_causal y treated x1-x5, seed(1)}{p_end}
{phang2}{cmd:. bartmachine_draws using effects, effects replace}{p_end}
{phang2}{cmd:. bart_machine y x1-x5 i.school, linear_covariates(x1) random_intercepts(school) seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. get_linear_part using parts, replace}{p_end}
{phang2}{cmd:. bart_machine grade x1-x5, ordinal seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. get_cutpoints using cutpoints, replace}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_draws}, {cmd:get_linear_part} and {cmd:get_cutpoints} store the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_draws)}}number of draws (rows of the file){p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
