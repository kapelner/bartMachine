{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 36 38 2}{...}
{p2col:{cmd:bart_machine_competing_risks} {hline 2}}competing risks{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_competing_risks} {it:timevar} {it:eventvar} {it:covariates} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_time_points(#)}}the grid has so many quantiles of the times; by default every distinct time{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time and the default of {cmd:predict}, in percent; default the engine's (95){p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}threads; default all processors{p_end}
{synopt:{opt nolog}}no dots while the model is fitted{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but R prints nothing when it builds this model, and neither does this command{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_samples(#)}, {opt seed(#)}, {opt use_missing_data}, ...), for every forest; not {opt factor_orders()}{p_end}
{synoptline}
{p 4 6 2}
Covariates are variables or {cmd:i.}{it:variable} (a factor); string variables are factors. Options are written in full and in lowercase.
Options that are not given keep the engine's defaults.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine_competing_risks} is {helpb bart_machine_survival} for several types of event, as R's {cmd:bart_machine_competing_risks()}:
{it:eventvar} is 0 for censored and 1, 2, ... for the type of event (each must occur, at least two), a model per type.

{pstd}
The engine computes everything; the model is the one that R and the packages for other languages fit for the same data, settings and seed,
and {helpb bart_machine_save} writes the file that they read. {helpb bart_machine_load} loads it again.

{pstd}
The output ends with what R's {cmd:print()} shows of the model, line for line, from the engine; {helpb bart_machine_load} shows it for a model from a file.{p_end}


{title:Postestimation}

{phang}{cmd:predict} takes the options of {helpb bart_machine_survival}: {cmd:rmst}, {cmd:credible}, {cmd:median}, {cmd:survival(#)}.{p_end}
{phang}{cmd:predict} {newvar}{cmd:, incidence(#)} [{opt cause(#)}]: the cumulative incidence of a cause (default 1) up to the #th time of the grid{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible survival(#)} or {cmd:credible incidence(#)} [{opt cause(#)}]: the credible interval of either{p_end}
{phang}{helpb bartmachine_curves}: all curves, of the observations and on average{p_end}
{phang}{helpb bart_machine_hazard_ratio}: the hazard ratio of two sets of observations{p_end}


{title:Examples}

{phang2}{cmd:. bart_machine_competing_risks time cause age i.stage, num_time_points(20) seed(1)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_competing_risks} stores in {cmd:e()}:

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
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_competing_risks}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(roles)}}the forests by role{p_end}
{synopt:{cmd:e(depvar)}}the time{p_end}
{synopt:{cmd:e(secondvar)}}the event{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{p2col 5 22 26 2: Matrices}{p_end}
{synopt:{cmd:e(times)}}the grid of times{p_end}
{p2col 5 22 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}

{title:Also see}

{pstd}
{help bartmachine}, {helpb bart_machine_save}, {helpb bart_machine_load}
