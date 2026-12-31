{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 36 38 2}{...}
{p2col:{cmd:bart_machine_count} {hline 2}}Poisson and negative binomial regression of counts{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_count} {depvar} {it:covariates} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt family(name)}}{cmd:poisson} (the default), or {cmd:negative_binomial} for counts that vary more (the variance is mean + mean^2 / kappa){p_end}
{synopt:{opt exposure(varname)}}the time or the population that each count is of, positive; by default 1 each{p_end}
{synopt:{opt prior_sd(#)}}the prior standard deviation of the logarithm of the rate; by default from the counts and {opt k()}{p_end}
{synopt:{opt dispersion_prior(# #)}}negative binomial: a and b, kappa / (1 + kappa) ~ Beta(a, b); default 5 3{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time and the default of {cmd:predict}, in percent; default the engine's (95){p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}threads; default all processors{p_end}
{synopt:{opt nolog}}no dots while the model is fitted{p_end}
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but R prints nothing when it builds this model, and neither does this command{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_samples(#)}, {opt seed(#)}, {opt use_missing_data}, ...); not {opt factor_orders()}, {opt sample_k}, {opt num_warm_start()}, {opt dispersed_starts} and those of the error variance ({opt q()}, {opt nu()}, {opt s_sq_y()}, {opt sig_sq_est()}), which a model of counts does not have{p_end}
{synoptline}
{p 4 6 2}
Covariates are variables or {cmd:i.}{it:variable} (a factor); string variables are factors. Options are written in full and in lowercase.
Options that are not given keep the engine's defaults.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine_count} fits counts with log-linear BART (Murray 2021), as R's {cmd:bart_machine_count()}: the logarithm of the rate is a sum of trees, and the mean
of an observation is its exposure times its rate. {it:depvar} has whole numbers, not negative and not all 0.

{pstd}
The engine computes everything; the model is the one that R and the packages for other languages fit for the same data, settings and seed,
and {helpb bart_machine_save} writes the file that they read. {helpb bart_machine_save##bart_machine_load:bart_machine_load} loads it again.

{pstd}
The output ends with what R's {cmd:print()} shows of the model, line for line, from the engine; {helpb bart_machine_save##bart_machine_load:bart_machine_load} shows it for a model from a file.{p_end}


{title:Postestimation}

{phang}{cmd:predict} {newvar}{cmd:, mean} (the default): the posterior mean of the expected count{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible} [{opt level(#)}]: its credible interval{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, prediction}: the prediction interval of a new count, from its exact predictive distribution: whole numbers, so it covers at least the level{p_end}
{phang}{cmd:predict} {newvar}{cmd:, probzero}: Pr(y = 0 | x){p_end}
{phang}{cmd:predict} {it:stub}{cmd:, draws}: the posterior draws of the expected count, a variable per draw: {it:stub}1, {it:stub}2, ...{p_end}
{phang}{opt exposure(varname)} or {opt exposure(#)}, with any of them: the exposures of the observations, or one for all. By default 1, as in R: the expected count is then the rate
per unit of exposure. For the expected counts of the estimation sample, give the variable that the fit had.{p_end}
{phang}{helpb bartmachine_draws} with {opt dispersion} writes the draws of kappa to a file.{p_end}


{title:Examples}

{phang2}{cmd:. bart_machine_count claims age i.region, exposure(years) family(negative_binomial) seed(1)}{p_end}
{phang2}{cmd:. predict lower upper, prediction exposure(10)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_count} stores in {cmd:e()}:

{synoptset 22 tabbed}{...}
{p2col 5 22 26 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations{p_end}
{synopt:{cmd:e(num_trees)}}trees of each forest{p_end}
{synopt:{cmd:e(num_samples)}}posterior draws{p_end}
{synopt:{cmd:e(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:e(usemissing)}}1 if the trees take missing values{p_end}
{synopt:{cmd:e(num_flagged)}}missing (units without overlap are those of {helpb bart_machine_causal}){p_end}
{synopt:{cmd:e(num_treated)}}missing (for {helpb bart_machine_causal}: the treated units){p_end}
{p2col 5 22 26 2: Macros}{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_count}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(family)}}{cmd:poisson} or {cmd:negative_binomial}{p_end}
{synopt:{cmd:e(roles)}}the forests by role{p_end}
{synopt:{cmd:e(depvar)}}the response{p_end}
{synopt:{cmd:e(secondvar)}}empty{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{p2col 5 22 26 2: Matrices}{p_end}
{synopt:{cmd:e(results)}}the observations, the overall rate, the prior standard deviation used and, negative binomial, the posterior mean and interval of kappa{p_end}
{p2col 5 22 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}

{title:Also see}

{pstd}
{help bartmachine}, {helpb bart_machine_save}, {helpb bart_machine_save##bart_machine_load:bart_machine_load}
