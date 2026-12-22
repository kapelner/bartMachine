{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_summary} {hline 2}}the numbers of the summary of a model, as stored results{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_summary} [{cmd:,} {opt prob_rule_class(#)} {opt type(string)} {opt level(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt prob_rule_class(#)}}for a classification of two classes: the cut-off of the confusion matrix; default 0.5{p_end}
{synopt:{opt type(string)}}in {cmd:r(tidy)}: {cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt level(#)}}after {helpb bart_machine_causal} and {helpb bart_machine_bcf}: coverage of the intervals in {cmd:r(tidy)}, in percent; default that of the model{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine} shows R's {cmd:summary()} of a model as text; {cmd:bartmachine_summary} stores its numbers, unrounded, as the list that R's {cmd:summary()} returns, among
them those of R's {cmd:glance()} (whose r.squared is {cmd:r(PseudoRsq)}). {cmd:r(tidy)}, which it also shows, is R's {cmd:tidy()}: how much the trees use each feature, the most used first, or,
after {helpb bart_machine_causal} and {helpb bart_machine_bcf}, the average effects ATE, ATT and ATC. What a model does not have, or a model from {helpb bart_machine_load} does not know, is missing.


{title:Examples}

{phang2}{cmd:. bart_machine price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. bartmachine_summary}{p_end}
{phang2}{cmd:. display r(rmse) "  " r(PseudoRsq)}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_summary} stores the following in {cmd:r()}:

{synoptset 28 tabbed}{...}
{p2col 5 28 32 2: Scalars}{p_end}
{synopt:{cmd:r(n)}}observations of the fit{p_end}
{synopt:{cmd:r(p)}}features{p_end}
{synopt:{cmd:r(num_trees)}}trees{p_end}
{synopt:{cmd:r(num_burn_in)}}burn-in iterations of each chain{p_end}
{synopt:{cmd:r(num_samples)}}posterior draws{p_end}
{synopt:{cmd:r(num_chains)}}chains{p_end}
{synopt:{cmd:r(num_cores)}}threads of the fit{p_end}
{synopt:{cmd:r(thin)}}thinning{p_end}
{synopt:{cmd:r(time_to_build)}}the time that the fit took, in seconds{p_end}
{synopt:{cmd:r(use_missing_data)}}1 if the trees take missing values{p_end}
{synopt:{cmd:r(rhat)}}split R-hat, of sigma^2 or, for a classification, of the number of leaves{p_end}
{synopt:{cmd:r(sig_sq_est)}}the estimate of sigma^2 for the prior{p_end}
{synopt:{cmd:r(sigsq_mean)}}posterior mean of sigma^2{p_end}
{synopt:{cmd:r(sigma)}}its square root{p_end}
{synopt:{cmd:r(L1_err)}}sum of the absolute residuals{p_end}
{synopt:{cmd:r(L2_err)}}sum of the squared residuals{p_end}
{synopt:{cmd:r(rmse)}}root mean squared error in sample{p_end}
{synopt:{cmd:r(PseudoRsq)}}pseudo R-squared in sample{p_end}
{synopt:{cmd:r(normality_p_val)}}p-value of the Shapiro-Wilk test of the residuals{p_end}
{synopt:{cmd:r(zero_mean_p_val)}}p-value of the t-test of a mean of zero{p_end}
{synopt:{cmd:r(misclassification_error)}}share misclassified in sample{p_end}
{p2col 5 28 32 2: Macros}{p_end}
{synopt:{cmd:r(pred_type)}}{cmd:regression}, {cmd:classification}, {cmd:multiclass}, {cmd:ordinal} or {cmd:causal}{p_end}
{p2col 5 28 32 2: Matrices}{p_end}
{synopt:{cmd:r(tidy)}}features by inclusion_proportion and count, or effects by estimate, std_error, conf_low, conf_high, n (not for three or more classes){p_end}
{synopt:{cmd:r(k)}}if k was sampled: its posterior mean and the ends of its 95% interval{p_end}
{synopt:{cmd:r(confusion)}}the actual classes by the predicted ones in sample, with the shares of errors in the last row and column; for two classes the one whose probability is modelled comes first{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
