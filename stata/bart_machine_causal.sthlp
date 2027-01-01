{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 36 38 2}{...}
{p2col:{cmd:bart_machine_causal} {hline 2}}causal effects of a binary treatment{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_causal} {depvar} {it:treatvar} {it:covariates} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt propensity(varname)}}the propensity scores of the observations, given; by default they are estimated by a probit BART model{p_end}
{synopt:{opt nopropensity}}no propensity score{p_end}
{synopt:{opt binary}}{it:depvar} is 0/1 and the effects are differences of probabilities{p_end}
{synopt:{opt overlap_rule(sd|chisq)}}which units lack overlap (Hill and Su 2013); default {cmd:sd}{p_end}
{synopt:{opt overlap_cut(#)}}the cut of that rule; default 1 for sd and 0.05 for chisq{p_end}
{synopt:{opt exclude_flagged}}leave the units without overlap out of the averages{p_end}
{synopt:{opt sparse_covariates_only}}the sparse prior for the covariates but not for the treatment and the propensity score; see below{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time and the default of {cmd:predict}, in percent; default the engine's (95){p_end}
{synopt:{opt generate(stub)}}keep the results at the observations of the fit in new variables: see below{p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}threads; default all processors{p_end}
{synopt:{opt nolog}}no dots while the model is fitted{p_end}
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}; not with {opt generate()}{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but R prints nothing when it builds this model, and neither does this command{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_samples(#)}, {opt seed(#)}, {opt use_missing_data}, ...), for every forest; not {opt factor_orders()}. {opt sparse} is off here unless it is given{p_end}
{synoptline}
{p 4 6 2}
Covariates are variables or {cmd:i.}{it:variable} (a factor); string variables are factors. Options are written in full and in lowercase.
Options that are not given keep the engine's defaults.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine_causal} estimates the effects of a binary treatment {it:treatvar} (0 or 1) on {it:depvar} with BART (Hill 2011), as R's
{cmd:bart_machine_causal()}: a BART model of the response given the covariates, the treatment and, by default, an estimated propensity score.
The average effects ATE, ATT and ATC with their posterior standard deviations and credible intervals are in {cmd:e(estimates)}.

{pstd}
The engine computes everything; the model is the one that R and the packages for other languages fit for the same data, settings and seed,
and {helpb bart_machine_save} writes the file that they read. {helpb bart_machine_save##bart_machine_load:bart_machine_load} loads it again.

{pstd}
The output ends with what R's {cmd:print()} shows of the model, line for line, from the engine; {helpb bart_machine_save##bart_machine_load:bart_machine_load} shows it for a model from a file.{p_end}

{pstd}
{opt generate(stub)} makes the variables that R's {cmd:augment()} adds to the data: {it:stub}_fitted (the expected response under the treatment that the unit had), _mu_0 and
_mu_1 (untreated and treated), _cate, _cate_sd, _cate_lower and _cate_upper (the effect of the unit) and _flagged (1 if it lacks overlap).{p_end}


{pstd}
{opt sparse_covariates_only} uses the sparse prior of {helpb bart_machine} for the covariates, in both models, but not for the treatment and the propensity score, which have the
fixed share 1 / (number of covariates + 2) of the splits each, so that small effects are not shrunk by it. It is for observational studies with a numeric response and many covariates of which few
are expected to matter; with a binary response it gains next to nothing. It cannot be combined with {opt nosparse}.{p_end}

{pstd}
A covariate of numbers that has the name of a column that the model adds (treatment, propensity_score) is called {cmd:x_}{it:name} in the trees, with a warning;
new data keep the name. In {opt interaction_constraints()} such a name is the covariate, and the added column is given by its number: the first after k covariates is k + 1.


{title:Postestimation}

{phang}{cmd:predict} {newvar}{cmd:, cate} (the default): the conditional average treatment effect of each observation{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible} [{opt level(#)}]: its credible interval{p_end}
{phang}{cmd:predict} {newvar}{cmd:, mu0} and {cmd:, mu1}: the posterior mean of the response untreated and treated{p_end}
{phang}{cmd:predict} {it:stub}{cmd:, draws}: the posterior draws of the effect of each observation, a variable per draw: {it:stub}1, {it:stub}2, ...{p_end}
{phang}{helpb bartmachine_draws} with {opt effects} writes the draws of ATE, ATT and ATC, and {helpb bartmachine_summary} gives them with intervals of any level.{p_end}
{phang}A model with {opt propensity()} needs {opt new_propensity(varname)} in {cmd:predict}: the scores of the observations. {helpb bart_machine_bcf} fits Bayesian causal forests.{p_end}


{title:Examples}

{phang2}{cmd:. bart_machine_causal y treated age i.site, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict effect, cate}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_causal} stores in {cmd:e()}:

{synoptset 22 tabbed}{...}
{p2col 5 22 26 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations{p_end}
{synopt:{cmd:e(num_trees)}}trees of each forest{p_end}
{synopt:{cmd:e(num_samples)}}posterior draws{p_end}
{synopt:{cmd:e(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:e(usemissing)}}1 if the trees take missing values{p_end}
{synopt:{cmd:e(num_flagged)}}units without overlap{p_end}
{synopt:{cmd:e(num_treated)}}treated units{p_end}
{p2col 5 22 26 2: Macros}{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_causal}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(roles)}}the forests by role{p_end}
{synopt:{cmd:e(depvar)}}the response{p_end}
{synopt:{cmd:e(secondvar)}}the treatment{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{p2col 5 22 26 2: Matrices}{p_end}
{synopt:{cmd:e(estimates)}}ATE, ATT, ATC: estimate, sd, lower, upper, n{p_end}
{p2col 5 22 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}

{title:Also see}

{pstd}
{help bartmachine}, {helpb bart_machine_save}, {helpb bart_machine_save##bart_machine_load:bart_machine_load}
