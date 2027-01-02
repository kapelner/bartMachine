{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_summary} {hline 2}}the numbers of the summary of a model, as stored results{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_summary} [{depvar}] {ifin} [{cmd:,} {opt prob_rule_class(#)} {opt type(string)} {opt level(#)} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt prob_rule_class(#)}}for a classification of two classes: the cut-off of the confusion matrix; default 0.5{p_end}
{synopt:{opt type(string)}}in {cmd:r(tidy)}: {cmd:splits} (the default), or {cmd:trees}: count the trees that use a feature and not its splits{p_end}
{synopt:{opt level(#)}}after {helpb bart_machine_causal} and {helpb bart_machine_bcf}: coverage of the intervals in {cmd:r(tidy)}, in percent; default that of the model{p_end}
{synopt:{opt threads(#)}}with {depvar}: the threads of the predictions; default all{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine} shows R's {cmd:summary()} of a model as text; {cmd:bartmachine_summary} stores its numbers, unrounded, as the list that R's {cmd:summary()} returns, among
them those of R's {cmd:glance()} (whose r.squared is {cmd:r(PseudoRsq)}). {cmd:r(tidy)}, which it also shows, is R's {cmd:tidy()}: how much the trees use each feature, the most used first, or,
after {helpb bart_machine_causal} and {helpb bart_machine_bcf}, the average effects ATE, ATT and ATC. What a model does not have, or a model from {helpb bart_machine_save##bart_machine_load:bart_machine_load} does not know, is missing.

{pstd}
With {depvar}, the observations of {cmd:if} and {cmd:in} are test data, which the model was not fitted to (this is not checked): the command shows and stores the held-out errors, as R's
{cmd:summary(model, new_data = , new_y = )}. For a regression they are the root mean squared error and the share of {depvar} within its 95% prediction interval, both on the scale of {depvar} also with
{cmd:response_transform(log)}, where a warning says if a few extreme draws rule some of the predicted means, and so the error; for classes and levels the share misclassified and the Brier score. Observations with a missing {depvar}, or a missing predictor that the model does not take, are left out. A
model with a censored response has none.


{title:Examples}

{phang2}{cmd:. bart_machine price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. bartmachine_summary}{p_end}
{phang2}{cmd:. display r(rmse) "  " r(PseudoRsq)}{p_end}

{pstd}The errors at observations that the model was not fitted to{p_end}
{phang2}{cmd:. bart_machine price mpg weight i.foreign if _n <= 50, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. bartmachine_summary price if _n > 50}{p_end}
{phang2}{cmd:. display r(held_out_rmse) "  " r(held_out_coverage)}{p_end}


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
{synopt:{cmd:r(rhat)}}the largest split R-hat of f(x) at 50 observations of the fit (missing for a model from a file){p_end}
{synopt:{cmd:r(sampling_error)}}the sampling error of the mean prediction there, as a share of the variance of the response (missing with one chain, a censored response or a model from a file){p_end}
{synopt:{cmd:r(sig_sq_est)}}the estimate of sigma^2 for the prior{p_end}
{synopt:{cmd:r(sigsq_mean)}}posterior mean of sigma^2; missing with {cmd:heteroskedastic}, where it is a constant{p_end}
{synopt:{cmd:r(noise_sd_min)}}with {cmd:heteroskedastic}: the smallest posterior mean of the standard deviation of the noise over the training records ({cmd:predict} with {cmd:sd} gives that of every record); missing for a model from a file{p_end}
{synopt:{cmd:r(noise_sd_median)}}the median of them{p_end}
{synopt:{cmd:r(noise_sd_max)}}the largest of them{p_end}
{synopt:{cmd:r(num_clusters_mean)}}with {cmd:nonparametric_errors}: the average number of clusters of the errors; {cmd:r(sigsq_mean)} is then the mean of their variance{p_end}
{synopt:{cmd:r(variance_prior_sd)}}after {cmd:heteroskedastic} with another {cmd:variance_prior_sd()} than the default: that value{p_end}
{synopt:{cmd:r(sigma)}}its square root{p_end}
{synopt:{cmd:r(L1_err)}}sum of the absolute residuals{p_end}
{synopt:{cmd:r(L2_err)}}sum of the squared residuals{p_end}
{synopt:{cmd:r(rmse)}}root mean squared error in sample{p_end}
{synopt:{cmd:r(PseudoRsq)}}pseudo R-squared in sample{p_end}
{synopt:{cmd:r(quantile)}}after option {cmd:quantile()}, whose {cmd:r(sigma)} and four results above are missing: the quantile{p_end}
{synopt:{cmd:r(prior_k)}}after that option: the {cmd:k()} of the model{p_end}
{synopt:{cmd:r(check_loss)}}after that option: the mean check loss in sample{p_end}
{synopt:{cmd:r(PseudoR1)}}after that option: 1 - its ratio to that of the sample quantile{p_end}
{synopt:{cmd:r(share_below)}}after that option: the share of the responses at most their fitted values{p_end}
{synopt:{cmd:r(normality_p_val)}}p-value of the Shapiro-Wilk test of the residuals{p_end}
{synopt:{cmd:r(zero_mean_p_val)}}p-value of the t-test of a mean of zero{p_end}
{synopt:{cmd:r(misclassification_error)}}share misclassified in sample{p_end}
{synopt:{cmd:r(held_out_n)}}with {depvar}: the observations of the test data{p_end}
{synopt:{cmd:r(held_out_rmse)}}their root mean squared error (regression){p_end}
{synopt:{cmd:r(held_out_coverage)}}the share within the 95% prediction intervals (regression){p_end}
{synopt:{cmd:r(held_out_misclassification_error)}}the share misclassified (classes and levels){p_end}
{synopt:{cmd:r(held_out_brier_score)}}the Brier score (classes and levels){p_end}
{p2col 5 28 32 2: Macros}{p_end}
{synopt:{cmd:r(pred_type)}}{cmd:regression}, {cmd:classification}, {cmd:multiclass}, {cmd:ordinal} or {cmd:causal}{p_end}
{p2col 5 28 32 2: Matrices}{p_end}
{synopt:{cmd:r(tidy)}}features by inclusion_proportion and count, or effects by estimate, std_error, conf_low, conf_high, n (not for three or more classes){p_end}
{synopt:{cmd:r(k)}}if k was sampled: its posterior mean and the ends of its 95% interval{p_end}
{synopt:{cmd:r(confusion)}}the actual classes by the predicted ones in sample, with the shares of errors in the last row and column; for two classes the one whose probability is modelled comes first{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
