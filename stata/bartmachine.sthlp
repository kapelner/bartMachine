{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{vieweralsosee "bart_machine" "help bart_machine"}{...}
{vieweralsosee "bartmachine postestimation" "help bartmachine##postestimation"}{...}
{viewerjumpto "Description" "bartmachine##description"}{...}
{viewerjumpto "Commands" "bartmachine##postestimation"}{...}
{viewerjumpto "Examples" "bartmachine##examples"}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows, where its test suite passes; not yet tried in Stata 14 to 18 or on macOS.}
Please report what fails, and what works, at {browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 20 22 2}{...}
{p2col:{bf:bartmachine} {hline 2}}Bayesian additive regression trees (BART) for regression and classification: the commands of the package{p_end}
{p2colreset}{...}

{pstd}
The command that fits a model is {cmd:bart_machine} ({helpb bart_machine}), with an underscore: the package is called bartmachine, and its commands have the names of the functions of the R package
bartMachine. There is no command called bartmachine.{p_end}


{marker description}{...}
{title:Getting started}

{pstd}
The package needs Stata 14.1 or later, on Windows or Linux (64-bit x86-64) or macOS (Apple Silicon or Intel), and nothing else: the engine is in
a plugin that is installed with the commands.{p_end}

{phang2}1. {cmd:net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/") replace}{p_end}
{phang2}2. {helpb bart_machine_build_info} checks that the plugin of this computer is there and that a tiny fit works.{p_end}

{title:Description}

{pstd}
Bayesian additive regression trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus normal noise, with priors that keep each tree small.
{helpb bart_machine} fits the model; the commands below predict, check, draw, select variables, tune and save. The computations are those of the R package bartMachine (Kapelner and Bleich
2016), by the same C++ engine, compiled into a plugin of Stata, so the package needs neither R nor Python.

{pstd}
Where Stata has a way of its own the package follows it: credible and prediction intervals and posterior draws are options of {helpb bartmachine_p:predict}. Three names of R are too long
for Stata: {helpb check_assumption} {cmd:error_normality}, {cmd:homoskedasticity} and {cmd:independence} is R's check_assumption_error_normality() and the other two,
{helpb bart_machine_convergence} is bart_machine_convergence_diagnostics(), and {helpb extract_raw_node_data##node_prediction_training_data:node_prediction_training_data} is node_prediction_training_data_indices(). Commands for
which R has no function begin with bartmachine_.

{marker installation}{...}
{pstd}
{bf:Installation.} In Stata:

{phang2}{cmd:. net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/") replace}{p_end}

{pstd}
Stata takes the plugin of its computer from there. After an update restart Stata: a plugin that is in memory stays there until Stata exits, and the
commands say so if it is not of their version.


{marker postestimation}{...}
{title:Postestimation}

{synoptset 28}{...}
{synopt:Command}Description{p_end}
{synoptline}
{synopt:{helpb bart_machine}}fits a model, and shows it again; the commands below follow it{p_end}
{synopt:{helpb bartmachine_p:predict}}posterior means or probabilities, classes, credible and prediction intervals, posterior draws{p_end}
{synopt:{helpb get_var_counts_over_chain##get_var_props_over_chain:get_var_props_over_chain}}inclusion proportions of the features in the model{p_end}
{synopt:{helpb investigate_var_importance}}the same over several models, after which {helpb bartmachine_graph} draws them{p_end}
{synopt:{helpb investigate_var_importance##interaction_investigator:interaction_investigator}}how often pairs of features are split on in the same tree{p_end}
{synopt:{helpb pd_plot}}partial dependence of the prediction on a feature{p_end}
{synopt:{helpb var_selection_by_permute}}variable selection by permutation (Bleich et al. 2014){p_end}
{synopt:{helpb var_selection_by_permute##var_selection_by_permute_cv:var_selection_by_permute_cv}}the same, with the rule chosen by cross-validation{p_end}
{synopt:{helpb cov_importance_test}}permutation test of whether predictors matter{p_end}
{synopt:{helpb linearity_test}}test of whether the response is linear in the predictors, by sign flips of the residuals{p_end}
{synopt:{helpb check_assumption}}tests of the assumptions about the noise: constant variance, independence, normality; with their plots{p_end}
{synopt:{helpb check_calibration}}whether the predicted probabilities or distributions fit the data, out of fold or at new data, with its plot{p_end}
{synopt:{helpb check_calibration##log_predictive_density:log_predictive_density}}the log predictive density of held-out or new data, to compare models{p_end}
{synopt:{helpb check_calibration##check_posterior_predictive:check_posterior_predictive}}responses that the model simulates against the observed ones, with its plot{p_end}
{synopt:{helpb check_calibration##check_survival_predictions:check_survival_predictions}}survival predictions against what happened: concordance, Brier score, groups of risk{p_end}
{synopt:{helpb check_calibration##check_causal_assumptions:check_causal_assumptions}}overlap, balance and sensitivity to an unmeasured confounder of a causal model{p_end}
{synopt:{helpb check_calibration##check_systematic_error_regions:check_systematic_error_regions}}regions of the predictors where the predictions are too low or too high{p_end}
{synopt:{helpb check_calibration##check_extrapolation:check_extrapolation}}new observations that are far from those of the fit{p_end}
{synopt:{helpb bartmachine_summary}}the numbers of the summary, as stored results{p_end}
{synopt:{helpb bart_machine_convergence}}convergence diagnostics of the sampler{p_end}
{synopt:{helpb extract_raw_node_data}}the nodes of the trees of a posterior sample{p_end}
{synopt:{helpb extract_raw_node_data##node_prediction_training_data:node_prediction_training_data}}the leaves that observations reach, and share with the training observations{p_end}
{synopt:{helpb extract_raw_node_data##get_projection_weights:get_projection_weights}}projection weights of the training observations{p_end}
{synopt:{helpb k_fold_cv}}cross-validation over a grid of hyperparameters{p_end}
{synopt:{helpb bart_machine_cv}}a new model whose hyperparameters cross-validation chooses, over a grid or by a search{p_end}
{synopt:{helpb bart_machine_arr}}more models of the same data and options, whose predictions {cmd:predict} averages{p_end}
{synopt:{helpb dummify_data}}the model matrix of predictors (needs no model){p_end}
{synopt:{helpb rmse_by_num_trees}}out-of-sample RMSE by number of trees{p_end}
{synopt:{helpb bart_predict_for_test_data}}predictions of test data and their errors, or the errors of given predictions (L1, L2, RMSE, pseudo R-squared; misclassification, Brier score, log loss){p_end}
{synopt:{helpb bart_machine_convergence##plot_convergence_diagnostics:plot_convergence_diagnostics}}graphs of how the sampler went{p_end}
{synopt:{helpb plot_y_vs_yhat}}graph of fitted against actual values{p_end}
{synopt:{helpb bartmachine_graph}}the graphs of sigma^2 and of the results of the commands above{p_end}
{synopt:{helpb get_sigsqs}}the posterior draws of sigma^2, as a CSV file{p_end}
{synopt:{helpb get_sigsqs:get_error_density}}the density of the errors of a model with {opt nonparametric_errors}, as a CSV file{p_end}
{synopt:{helpb get_var_counts_over_chain}}the numbers of splits on each feature in every draw{p_end}
{synopt:{helpb bartmachine_draws}}the draws of the concentration of the sparse prior, of average effects, or of the dispersion of counts; also {helpb bartmachine_draws:get_linear_part}, those of the linear part and of the random intercepts, and {helpb bartmachine_draws:get_cutpoints}, those of the cutpoints of an ordinal model{p_end}
{synopt:{helpb bart_machine_survival##bart_machine_aft_survival:bart_machine_aft_survival}}survival curves of a censored model{p_end}
{synopt:{helpb bartmachine_curves}}survival curves, cumulative incidences and survival times after survival and competing risks{p_end}
{synopt:{helpb bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio}}the hazard ratio of two sets of observations, after survival and competing risks{p_end}
{synopt:{helpb bart_machine_save}}save the model in a file that every language of bartMachine reads{p_end}
{synopt:{helpb bart_machine_save##bart_machine_load:bart_machine_load}}load a model from such a file{p_end}
{synopt:{helpb bart_machine_save##bartmachine_drop:bartmachine_drop}}free models{p_end}
{synopt:{helpb bart_machine##bart_machine_progress:bart_machine_progress}}how far a model is that is built in the background, with the option {opt nowait} of the commands that build a model; also {helpb bart_machine##bart_machine_watch:bart_machine_watch}, which plots its draws until it is done, {helpb bart_machine##bart_machine_stop:bart_machine_stop}, which ends it early, and {helpb bart_machine##bart_machine_wait:bart_machine_wait}, which waits for it{p_end}
{synopt:{helpb set_bart_machine_gpu}}whether predictions use a GPU; also {helpb set_bart_machine_gpu:bart_machine_gpu_status} (what is used, and why) and {helpb set_bart_machine_gpu:bart_machine_gpu_devices}{p_end}
{synoptline}

{pstd}
The models built on the fits of bartMachine 2.3.0 are commands of their own, followed by {cmd:predict}, {helpb bart_machine_save},
{helpb bart_machine_save##bart_machine_load:bart_machine_load} and {helpb bart_machine_save##bartmachine_drop:bartmachine_drop}: {helpb bart_machine_causal} (causal effects of a binary treatment), {helpb bart_machine_survival}
(survival), {helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks} (competing risks), {helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent} (recurrent events, with {helpb bartmachine_records}),
{helpb bart_machine_hurdle} (a two-part model of a response with zeros) and {helpb bart_machine_count} (Poisson and negative binomial counts). {helpb bart_machine_bcf} fits Bayesian causal forests.

{pstd}
The commands that fit models again ({cmd:investigate_var_importance}, {cmd:interaction_investigator} with {opt num_replicates()},
{cmd:var_selection_by_permute}, {cmd:var_selection_by_permute_cv}, {cmd:cov_importance_test}, {cmd:k_fold_cv}, {cmd:rmse_by_num_trees}) use the variables and the options of the
fit, changed by the options given to them, and the observations of the estimation sample unless {it:if} or {it:in} is given.


{marker examples}{...}
{title:Examples}

{pstd}
These examples were not run in Stata (see the note at the top); {cmd:bartmachine_example.do}, installed with the package, has them all.

{pstd}Regression, with intervals and a look at convergence{p_end}
{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bart_machine price mpg weight length i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. predict lo hi, credible level(90)}{p_end}
{phang2}{cmd:. predict plo phi, prediction}{p_end}
{phang2}{cmd:. plot_convergence_diagnostics}{p_end}
{phang2}{cmd:. plot_y_vs_yhat, intervals(prediction)}{p_end}

{pstd}Classification{p_end}
{phang2}{cmd:. bart_machine foreign mpg weight price, classification seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict pr, pr}{p_end}
{phang2}{cmd:. predict class, class}{p_end}

{pstd}Missing values{p_end}
{phang2}{cmd:. bart_machine price mpg weight rep78, use_missing_data missing_indicators seed(1) num_chains(4)}{p_end}

{pstd}Importance, selection, cross-validation, partial dependence{p_end}
{phang2}{cmd:. investigate_var_importance, num_replicates(5) num_trees(20)}{p_end}
{phang2}{cmd:. var_selection_by_permute}{p_end}
{phang2}{cmd:. k_fold_cv, k_cvs(2 3 5) num_trees_cvs(50 200)}{p_end}
{phang2}{cmd:. bart_machine_cv price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. pd_plot weight}{p_end}

{pstd}Saving a model and using it later, or in R or Python{p_end}
{phang2}{cmd:. bart_machine_save using mymodel, replace}{p_end}
{phang2}{cmd:. bart_machine_load using mymodel}{p_end}


{marker methods}{...}
{title:Methods and formulas}

{pstd}
The model, its priors, the Metropolis-within-Gibbs sampler and the treatment of missing values are described in Kapelner and Bleich (2016) and
the references there. Predictions are means over the posterior draws; credible intervals are quantiles of the draws of the regression function,
and prediction intervals are the exact quantiles of the posterior predictive distribution. For a classification the draws are probabilities.

{pstd}
This package computes no statistics itself: the errors of {helpb k_fold_cv} and the choice of the best point are the engine's too, as R's.


{marker references}{...}
{title:References}

{phang}
Bleich, J., A. Kapelner, E. I. George, and S. T. Jensen. 2014. Variable selection for BART: an application to gene regulation.
{it:Annals of Applied Statistics} 8: 1750-1781.

{phang}
Chipman, H. A., E. I. George, and R. E. McCulloch. 2010. BART: Bayesian additive regression trees. {it:Annals of Applied Statistics} 4: 266-298.

{phang}
Kapelner, A., and J. Bleich. 2015. Prediction with missing data via Bayesian additive regression trees.
{it:Canadian Journal of Statistics} 43: 224-239.

{phang}
Kapelner, A., and J. Bleich. 2016. bartMachine: Machine learning with Bayesian additive regression trees.
{it:Journal of Statistical Software} 70(4): 1-40. {browse "https://doi.org/10.18637/jss.v070.i04"}.


{marker cite}{...}
{title:How to cite}

{pstd}
Please cite Kapelner and Bleich (2016), doi 10.18637/jss.v070.i04, and give the version of the engine, {cmd:e(engine_version)}.


{title:Author}

{pstd}
Adam Kapelner and the contributors of bartMachine. Source, issues and the packages for other languages:
{browse "https://github.com/kapelner/bartMachine"}.{p_end}
