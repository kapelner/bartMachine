{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_bcf} {hline 2}}Bayesian causal forests (R's bart_machine_bcf()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_bcf} {depvar} {it:treatvar covariates} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth propensity(varname)}}the propensity scores of the observations; by default a probit model of the treatment estimates them{p_end}
{synopt:{opt num_effect_trees(#)}}trees of the effect; default 50{p_end}
{synopt:{opt effect_alpha(#)}}base of the prior probability that a node of these trees is split; default 0.25{p_end}
{synopt:{opt effect_beta(#)}}how fast it falls with the depth of the node; default 3{p_end}
{synopt:{opt effect_k(#)}}shrinkage of their leaf values; default 2{p_end}
{synopt:{opt overlap_rule(sd|chisq)}}which units lack overlap, as for {helpb bart_machine_causal}; default {cmd:sd}{p_end}
{synopt:{opt overlap_cut(#)}}the cut of that rule; default 1 for sd and 0.05 for chisq{p_end}
{synopt:{opt exclude_flagged}}leave the units without overlap out of the averages{p_end}
{synopt:{opt noimpute}}missing values of the covariates are an error; by default they are imputed: see below{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time, in percent; default the engine's (95){p_end}
{synopt:{opt generate(stub)}}keep the results at the observations of the fit in new variables: see below{p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt verbose}}say, as R, that the propensity scores are estimated, if they are{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}; not with {opt generate()}{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_burn_in(#)}, {opt num_samples(#)}, {opt seed(#)}, ...), for the forest mu. Their defaults are R's of this model: num_trees(200), num_burn_in(500) and num_samples(1000){p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
A Bayesian causal forest (Hahn, Murray and Carvalho 2020), R's {cmd:bart_machine_bcf()}: the response is mu(x, propensity score) + b(x) treatment + noise, where
the effect b has a forest of its own, with a prior of shallower trees than that of mu. {it:treatvar} is 0 or 1. {cmd:e(estimates)} has the average effects over all units, the treated and the others, as R's {cmd:bart_machine_causal(method = "bcf")}.

{pstd}
{bf:Missing values} of a covariate are imputed: each covariate that has some is predicted from the other covariates by a model (of 250 samples) of the observations that have it, a number by its
posterior mean and a factor by its most probable level among the 10 most frequent. Never from the treatment or the response, which would bias the effects. These models also impute new data in {cmd:predict}.
The uncertainty of the imputed values is not part of that of the effects. With {opt noimpute} missing values are an error. The models are in memory, not in the file of
{helpb bart_machine_save}: a model read from it needs new data without missing values. ({helpb bart_machine_causal} can also let the trees use the missing values:
{opt use_missing_data}.)

{pstd}
A covariate of numbers called propensity, as the column that the model adds, is called x_propensity in the trees, with a warning; new data keep the name.

{pstd}
{opt generate(stub)} makes the variables {it:stub}_cate_mean, _cate_sd, _cate_lower and _cate_upper (the effect of each unit), _mu_0 and _mu_1 (its expected response
untreated and treated), _sd_factual, _sd_counterfactual and _flagged (the overlap) and _propensity.

{pstd}
{cmd:predict} {newvar}{cmd:, cate} (the default) gives the effects at any observations, {cmd:predict} {it:lower upper}{cmd:, credible} their intervals, and {cmd:mu0} and
{cmd:mu1} the expected responses, {cmd:predict} {it:stub}{cmd:, draws} the posterior draws of the effects, a variable per draw (their average over observations is a draw of the
average effect of these); a model with {opt propensity()} needs {opt propensity(varname)} there too. {helpb bartmachine_draws} with {opt effects} writes the draws of the
average effects. {helpb bart_machine_save} writes the file that R and the other languages read; a model from a file has only the draws of the first average.



{title:Examples}

{phang2}{cmd:. bart_machine_bcf y treated age i.site, seed(1) num_chains(4) generate(b)}{p_end}
{phang2}{cmd:. predict effect if age > 50, cate}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_bcf} stores the following in {cmd:e()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations{p_end}
{synopt:{cmd:e(num_trees)}}trees of mu{p_end}
{synopt:{cmd:e(num_effect_trees)}}trees of the effect{p_end}
{synopt:{cmd:e(num_samples)}}posterior draws{p_end}
{synopt:{cmd:e(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:e(usemissing)}}0{p_end}
{synopt:{cmd:e(num_flagged)}}units without overlap{p_end}
{synopt:{cmd:e(num_treated)}}treated units{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_bcf}{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(roles)}}its forests{p_end}
{synopt:{cmd:e(depvar)}}the response{p_end}
{synopt:{cmd:e(secondvar)}}the treatment{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(estimates)}}ATE, ATT, ATC: estimate, sd, lower, upper, n{p_end}
{p2col 5 24 28 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
