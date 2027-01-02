{smcl}
{* *! version 2.4.0-beta  30dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about the checks of a fitted model. Each command has its own part:{p_end}

{phang2}{help check_calibration##check_calibration:check_calibration}: do the predicted probabilities or distributions fit the data?{p_end}
{phang2}{help check_calibration##log_predictive_density:log_predictive_density}: a score of the predictive distribution, to compare models{p_end}
{phang2}{help check_calibration##check_posterior_predictive:check_posterior_predictive}: does the model simulate data like those observed?{p_end}
{phang2}{help check_calibration##check_survival_predictions:check_survival_predictions}: survival predictions against what happened{p_end}
{phang2}{help check_calibration##check_causal_assumptions:check_causal_assumptions}: overlap, balance, and sensitivity to an unmeasured confounder{p_end}
{phang2}{help check_calibration##check_systematic_error_regions:check_systematic_error_regions}: where are the predictions wrong in one direction?{p_end}
{phang2}{help check_calibration##check_extrapolation:check_extrapolation}: new observations unlike those of the fit{p_end}
{phang2}{help check_calibration##data:Data, options and results that they share}{p_end}

{pstd}
They have the names, defaults, numbers and printed text of R's functions. The assumptions about the noise of a regression are in {helpb check_assumption}.


{marker check_calibration}{...}
{title:check_calibration}

{p 8 20 2}
{cmd:check_calibration} [{depvar}] {ifin} [{cmd:,} {opt num_bins(#)} {opt num_groups(#)} {opt coverage_level(#)} {opth new_exposure(varname)} {opth new_y_upper(varname)} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_bins(#)}}the bars of the histogram, or the groups of probabilities; default 10{p_end}
{synopt:{opt num_groups(#)}}the groups by the size of the prediction, for the coverage in each; default 4; not of classes{p_end}
{synopt:{opt coverage_level(#)}}the level of the prediction intervals whose coverage is given by group, as a share; default 0.9{p_end}
{synopt:{opth new_exposure(varname)}}of a count model, with new data: the exposures, a variable or one number{p_end}
{synopt:{opth new_y_upper(varname)}}of a model with {opt censored()} or {opt y_upper()}, with new data: the upper ends of the outcome, missing where it is censored on the right{p_end}
{synoptline}

{pstd}
For {bf:classifications}, ordinal ones included, the graph shows the observed share of each class against its predicted probability; points on the dashed line are calibrated. For each class
the test {cmd:location} compares the number of observations with the sum of their probabilities (positive: the class is more frequent than predicted), and {cmd:spread} is Spiegelhalter's
test (positive: the probabilities are too extreme, negative: too cautious). Of two classes only the predicted one is shown.

{pstd}
For {bf:regressions, counts and hurdle models} the check uses the share of the predictive distribution that lies below each response (the probability integral transform, PIT), which is uniform for the
right model. The graph has its histogram and the coverage of the central intervals of all levels: high ends mean intervals that are too narrow, a hump in the middle intervals that are too wide, a
slope predictions that are too low or too high. The tests are the parts of Neyman's smooth test: {cmd:location}, {cmd:spread}, {cmd:skewness}, and {cmd:omnibus}, all together.

{pstd}
With many observations a test finds deviations too small to matter: judge their size from the graph. Quantile, survival and causal models are refused.

{pstd}
Stored: {cmd:r(table)} (tests by {cmd:statistic}, {cmd:df}, {cmd:p_value}, {cmd:n}); of classes {cmd:r(levels)}, their names, the predicted one first, {cmd:r(bins)} ({cmd:level}, the number of the class in
{cmd:r(levels)}, {cmd:predicted}, {cmd:observed}, {cmd:lower}, {cmd:upper}, {cmd:n}) and {cmd:r(calibration_error)}; of the others {cmd:r(histogram)} ({cmd:from}, {cmd:to}, {cmd:density},
{cmd:lower}, {cmd:upper}), {cmd:r(coverage)} ({cmd:level}, {cmd:coverage}, {cmd:lower}, {cmd:upper}) and {cmd:r(coverage_by_prediction)} ({cmd:from}, {cmd:to}, {cmd:n}, {cmd:coverage}, {cmd:lower}, {cmd:upper}). {opt generate(stub)}: {it:stub}{cmd:_pit}, or {it:stub}{cmd:_p_hat1}, {it:stub}{cmd:_p_hat2}, ..., the probabilities of the classes in
the order of {cmd:r(levels)}; {it:stub}{cmd:_folds}.

{pstd}
The tests but {cmd:coverage} are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large ones can pass them. {cmd:coverage} and the table {cmd:r(coverage_by_prediction)} look at groups of records by the size of the held-out prediction (4, {opt num_groups()}): whether the 90% intervals ({opt coverage_level()}) contain 90% of the responses in each. If they do not, fit a model with {opt heteroskedastic}, whose intervals follow the noise.

{marker log_predictive_density}{...}
{title:log_predictive_density}

{p 8 20 2}
{cmd:log_predictive_density} [{depvar}] {ifin} [{cmd:,} {opth new_exposure(varname)} {opth new_y_upper(varname)} {it:options}]

{pstd}
The logarithm of the density (of a discrete response the probability) that the model gives to responses it was not fitted to; larger is better. It compares models with the same mean and different
noise, such as a Poisson and a negative binomial model, which the errors of {helpb k_fold_cv} cannot tell apart. Give the models that you compare the same {opt folds_vec()} or {opt seed()}, and compute the
standard error of the difference from the differences of {it:stub}{cmd:_pointwise}. It takes the models of {cmd:check_calibration}, draws no graph and has no {opt level()}.

{pstd}
Stored: {cmd:r(log_density)}, the sum, {cmd:r(se)}, its standard error, {cmd:r(mean)}, {cmd:r(N)}. {opt generate(stub)}: {it:stub}{cmd:_pointwise}, by observation; {it:stub}{cmd:_folds}.


{marker check_posterior_predictive}{...}
{title:check_posterior_predictive}

{p 8 20 2}
{cmd:check_posterior_predictive} [{cmd:using} {it:filename}] [{cmd:,} {opt statistics(names)} {opt predictions(string)} {opt num_draws(#)} {opt replace} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opt statistics(names)}}some of {cmd:mean}, {cmd:variance}, {cmd:skewness}, {cmd:min}, {cmd:max} and {cmd:share_zeros}; default those that suit the kind of model{p_end}
{synopt:{opt predictions(string)}}{cmd:in_sample} (the default), or {cmd:out_of_fold}: simulate each fold from a model of the others{p_end}
{synopt:{opt num_draws(#)}}the simulated sets, at most the posterior draws; default 1000{p_end}
{synopt:{opt replace}}replace the file of {cmd:using}{p_end}
{synoptline}

{pstd}
Simulates new responses for the observations of the fit, a set per posterior draw, and compares a statistic of each set with that of the observed responses. A statistic far from the simulated ones shows
what the model does not reproduce, as a Poisson model does with too few zeros. For regressions without censoring, counts and hurdle models. R's function also takes functions of the user's as statistics;
that has no natural form in Stata, so {bf:only the statistics named above are offered}.

{pstd}
Stored: {cmd:r(statistics)}, {cmd:r(table)} (statistics by {cmd:observed}, {cmd:mean}, {cmd:lower}, {cmd:upper}, {cmd:p_value}, {cmd:num_draws}) and {cmd:r(replicated)} (sets by statistics), which is left out
with more than 800 sets; {cmd:using} writes it to a CSV file, whose name is in {cmd:r(filename)}. There is no {opt generate()}.


{marker check_survival_predictions}{...}
{title:check_survival_predictions}

{p 8 20 2}
{cmd:check_survival_predictions} [{it:timevar} {it:eventvar}] {ifin} [{cmd:,} {opth times(numlist)} {opt num_groups(#)} {opt nolog_scale} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opth times(numlist)}}where the survival curves are compared, positive and increasing; default chosen from the data{p_end}
{synopt:{opt num_groups(#)}}the groups of subjects by predicted risk; default 3{p_end}
{synopt:{opt nolog_scale}}after {helpb bart_machine} with {opt censored()} or {opt y_upper()}: the response is the time itself, not its logarithm{p_end}
{synoptline}

{pstd}
For {helpb bart_machine_survival} and for regressions with right-censored times; not for competing risks and recurrent events. It gives the concordance index with its interval, the Brier score over time
beside that of the Kaplan-Meier curve, which has no predictors (scaled: 1 is perfect, 0 no better), and by group of risk the observed and expected events. The graphs are the Brier score ({it:name}{cmd:_brier}) and the
predicted against the Kaplan-Meier survival of each group ({it:name}{cmd:_risk_groups}). New data are given by the time, then the event (1, or 0 for a censored time).

{pstd}
Stored: {cmd:r(title)}, {cmd:r(summary)} (measures by {cmd:estimate}, {cmd:lower}, {cmd:upper}), {cmd:r(risk_groups)} ({cmd:n}, {cmd:observed}, {cmd:expected}, {cmd:statistic}, {cmd:p_value}), {cmd:r(brier)} ({cmd:time}, {cmd:brier},
{cmd:brier_km}, {cmd:scaled_brier}) and {cmd:r(curves)} ({cmd:group}, from 1, the highest risk, {cmd:time}, {cmd:predicted}, {cmd:observed}, {cmd:lower}, {cmd:upper}, {cmd:at_risk}). {opt generate(stub)}: {it:stub}{cmd:_survival1},
{it:stub}{cmd:_survival2}, ..., the predicted survival at the times of {cmd:r(brier)}; {it:stub}{cmd:_folds}.


{marker check_causal_assumptions}{...}
{title:check_causal_assumptions}

{p 8 20 2}
{cmd:check_causal_assumptions} [{cmd:,} {opt estimand(string)} {opth propensity(varname)} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opt estimand(string)}}the effect that the weights are for: {cmd:ATE} (the default), {cmd:ATT} or {cmd:ATC}{p_end}
{synopt:{opth propensity(varname)}}the propensity scores; {cmd:propensity(model)} takes those of the model, which are in sample. Default: those that the model was given, else estimated out of fold{p_end}
{synoptline}

{pstd}
For {helpb bart_machine_causal} and {helpb bart_machine_bcf}, at the observations of the fit. {bf:Overlap}: do treated and controls have similar propensity scores? {bf:Balance}: are the covariates distributed
alike in both arms, before and after weighting (a standardized difference below 0.1 is commonly taken as balanced)? {bf:Sensitivity}: how strong would an unmeasured confounder have to be to explain the effect away?
The benchmarks say the same of each observed covariate, as if it had been left out. No data can show that there is no such confounder. The graphs are {it:name}{cmd:_overlap}, {it:name}{cmd:_balance} and
{it:name}{cmd:_sensitivity}. The default of {opt level()} is the level of the model.

{pstd}
Stored: {cmd:r(title)}, {cmd:r(estimand)}, {cmd:r(propensity_source)}, {cmd:r(overlap)} (arms by {cmd:n}, {cmd:effective_n}, {cmd:min}, {cmd:median}, {cmd:max}, {cmd:outside}, {cmd:flagged}), {cmd:r(balance)} (covariates by
{cmd:mean_treated}, {cmd:mean_control}, {cmd:difference}, {cmd:weighted_difference}, {cmd:variance_ratio}, {cmd:weighted_variance_ratio}), {cmd:r(sensitivity)} ({cmd:estimate}, {cmd:lower}, {cmd:upper}, {cmd:bias_estimate},
{cmd:bias_interval}, {cmd:strength_estimate}, {cmd:strength_interval}) and {cmd:r(benchmarks)} ({cmd:difference}, {cmd:effect}, {cmd:bias}). {opt generate(stub)}: {it:stub}{cmd:_propensity} and {it:stub}{cmd:_weights}.


{marker check_systematic_error_regions}{...}
{title:check_systematic_error_regions}

{p 8 20 2}
{cmd:check_systematic_error_regions} [{depvar}] {ifin} [{cmd:,} {opth search_in(varlist)} {opt max_depth(#)} {opt min_size(#)} {opt num_sign_flips(#)} {opth new_exposure(varname)} {it:options}]

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opth search_in(varlist)}}other variables to look for regions in, such as a time or a predictor that was left out; {cmd:i.}{it:varname} is a factor{p_end}
{synopt:{opt max_depth(#)}}the most splits that define a region; default 2{p_end}
{synopt:{opt min_size(#)}}the fewest observations of a region; default the larger of 10 and 5% of them{p_end}
{synopt:{opt num_sign_flips(#)}}the random signs of the test; default 199{p_end}
{synopt:{opth new_exposure(varname)}}as for {cmd:check_calibration}{p_end}
{synoptline}

{pstd}
A small regression tree of the held-out errors (the response minus its prediction) divides the observations into regions, and a test by random signs says whether the mean error of each is more than the search
would find by chance. A positive mean error says that the predictions are too low there. The p-values allow for the search and for all regions together; the intervals do not allow for the search. For regressions, counts,
hurdle models and classifications of two classes; a model with a censored response needs new data.

{pstd}
Stored: {cmd:r(regions)}, the regions as quoted texts, and {cmd:r(table)} (a row per region by {cmd:n}, {cmd:mean_error}, {cmd:lower}, {cmd:upper}, {cmd:statistic}, {cmd:p_value}, {cmd:share_of_mse}). {opt generate(stub)}:
{it:stub}{cmd:_errors}, {it:stub}{cmd:_region_of_record}, the row of {cmd:r(table)}, and {it:stub}{cmd:_folds}.


{marker check_extrapolation}{...}
{title:check_extrapolation}

{p 8 20 2}
{cmd:check_extrapolation} {ifin} [{cmd:,} {it:options}]

{pstd}
Compares the observations chosen (without {it:if} and {it:in} all of the dataset, as {cmd:predict} does) with those of the fit, which have to be in memory too: {cmd:append} the new ones to them. The dissimilarity of an observation is
its distance to the nearest one of the fit, where each predictor counts as much as the model splits on it, over the mean distance between those of the fit (Meyer and Pebesma 2021). It is flagged above a threshold that a few
percent of ordinary observations pass too. {cmd:outside} names the numeric predictors that are beyond their range in the fit. Neither the predictions of trees nor their intervals show an extrapolation. For the models of
{helpb bart_machine}. Of the options below it has {opt digits()}, {opt generate()}, {opt noplot}, {opt name()}, {opt threads()} and {opt nolog}.

{pstd}
Stored: {cmd:r(threshold)}, {cmd:r(table)} (observations by {cmd:dissimilarity}, {cmd:flagged}, {cmd:nearest}), {cmd:r(outside)}, the different texts of {cmd:outside}, and {cmd:r(feature_weights)}, what each feature counts. {opt generate(stub)}:
{it:stub}{cmd:_dissimilarity}, {it:stub}{cmd:_flagged}, {it:stub}{cmd:_nearest}, {it:stub}{cmd:_outside}, whose value labels are the texts, and {it:stub}{cmd:_training}, the index of the observations of the fit. {cmd:nearest} is the number of
the observation in the dataset ({cmd:_n}); the text shown has, as R's, its number among those of the fit.


{marker data}{...}
{title:Data, options and results that they share}

{pstd}
{bf:Without an outcome} a check is about the estimation sample, which must still be in memory in the same order. The predictions of a model at its own data look better than they are, so each of {opt k_folds()} folds is
predicted by a model with the same settings (and one chain, unless {opt num_chains()} was set) fitted to the others. {bf:With an outcome} it is about new data: the observations chosen by {it:if} and {it:in}, which the model itself predicts, as in
{cmd:check_calibration y if !train}. They must not be those of the fit. Observations with a missing outcome, or a missing predictor that the model cannot handle, are left out. A model from a file
({helpb bart_machine_save##bart_machine_load:bart_machine_load}) has no estimation sample and takes new data only.
After {helpb bart_machine##bart_machine_wait:bart_machine_wait} all observations are taken, so those of the fit, and no others, must be in memory.

{synoptset 30 tabbed}{...}
{synopthdr}
{synoptline}
{synopt:{opt k_folds(#)}}the number of folds; {cmd:inf} leaves out one observation at a time; default 5{p_end}
{synopt:{opth folds_vec(varname)}}the fold of every observation of the fit, any whole numbers, in the place of random folds{p_end}
{synopt:{opt level(#)}}the confidence level in percent; default {cmd:c(level)}{p_end}
{synopt:{opt seed(#)}}seed of the random numbers of the check{p_end}
{synopt:{opt digits(#)}}the significant digits of the text, as those of R's {cmd:print()}{p_end}
{synopt:{opt generate(stub)}}keep what there is per observation in new variables {it:stub}{cmd:_}{it:name}{p_end}
{synopt:{opt noplot}}no graph{p_end}
{synopt:{opt name(name)}}name of the graph; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}

{pstd}
All store {cmd:r(N)}, the number of observations. A table with more than 800 rows, the largest matrix of Stata/BE, is not returned, and of a longer text the first 800 lines are shown; {opt generate()} keeps everything.


{title:Examples}

{phang2}{cmd:. bart_machine price mpg weight i.foreign, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. check_calibration, seed(1)}{p_end}
{phang2}{cmd:. log_predictive_density, seed(1) generate(lpd)}{p_end}
{phang2}{cmd:. check_posterior_predictive, statistics(skewness max) seed(1)}{p_end}
{phang2}{cmd:. check_systematic_error_regions, search_in(length turn) seed(1)}{p_end}

{pstd}New data{p_end}
{phang2}{cmd:. bart_machine price mpg weight i.foreign in 1/50, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. check_calibration price in 51/74}{p_end}
{phang2}{cmd:. check_extrapolation in 51/74, generate(far)}{p_end}

{pstd}After {helpb bart_machine_survival} and {helpb bart_machine_causal}{p_end}
{phang2}{cmd:. check_survival_predictions, num_groups(2) seed(1)}{p_end}
{phang2}{cmd:. check_causal_assumptions, estimand(ATT) seed(1)}{p_end}


{title:Reference}

{phang}
Meyer, H., and E. Pebesma. 2021. Predicting into unknown space? Estimating the area of applicability of spatial prediction models.
{it:Methods in Ecology and Evolution} 12: 1620-1633.


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
