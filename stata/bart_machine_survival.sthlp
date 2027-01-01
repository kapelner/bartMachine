{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about survival models: discrete-time survival, competing risks, recurrent events, hazard ratios, and the curves of accelerated failure time models. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help bart_machine_survival##bart_machine_survival:bart_machine_survival}}a discrete-time survival model{p_end}
{synopt:{help bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks}}competing risks{p_end}
{synopt:{help bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent}}recurrent events (R's bart_machine_recurrent()){p_end}
{synopt:{help bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio}}the hazard ratio of two sets of observations, after a survival model{p_end}
{synopt:{help bart_machine_survival##bart_machine_aft_survival:bart_machine_aft_survival}}survival curves of a censored model of the time (R's bart_machine_aft_survival()){p_end}
{synoptline}


{hline}

{marker bart_machine_survival}{...}
{title:Title}

{p2colset 5 36 38 2}{...}
{p2col:{cmd:bart_machine_survival} {hline 2}}a discrete-time survival model{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_survival} {it:timevar} {it:eventvar} {it:covariates} {ifin} [{cmd:,} {it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt num_time_points(#)}}the grid has so many quantiles of the times; by default every distinct time{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time and the default of {cmd:predict}, in percent; default the engine's (95){p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt threads(#)}}threads; default all processors{p_end}
{synopt:{opt nolog}}no dots while the model is fitted{p_end}
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but R prints nothing when it builds this model, and neither does this command{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_samples(#)}, {opt seed(#)}, {opt use_missing_data}, ...), for every forest; not {opt factor_orders()}{p_end}
{synoptline}
{p 4 6 2}
Covariates are variables or {cmd:i.}{it:variable} (a factor); string variables are factors. Options are written in full and in lowercase.
Options that are not given keep the engine's defaults.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine_survival} fits a discrete-time survival model with BART (Sparapani et al. 2016), as R's {cmd:bart_machine_survival()}:
{it:timevar} is the time of the event or of censoring and {it:eventvar} is 1 for an event and 0 for censored. The grid of times is in {cmd:e(times)}.
For more than one type of event see {helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks}.

{pstd}
The engine computes everything; the model is the one that R and the packages for other languages fit for the same data, settings and seed,
and {helpb bart_machine_save} writes the file that they read. {helpb bart_machine_save##bart_machine_load:bart_machine_load} loads it again.

{pstd}
The output ends with what R's {cmd:print()} shows of the model, line for line, from the engine; {helpb bart_machine_save##bart_machine_load:bart_machine_load} shows it for a model from a file.{p_end}

{pstd}
A covariate of numbers that has the name of a column that the model adds (time; for recurrent events also num_previous and time_since) is called {cmd:x_}{it:name} in the trees, with a warning;
new data keep the name. In {opt interaction_constraints()} such a name is the covariate, and the added column is given by its number: the first after k covariates is k + 1.


{title:Postestimation}

{phang}{cmd:predict} {newvar}{cmd:, rmst} [{opt rmst_horizon(#)}] (the default): the restricted mean survival time up to the last time of the grid, or
up to {opt rmst_horizon(#)} (at most the last time of the grid){p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible} [{opt level(#)} {opt rmst_horizon(#)}]: its credible interval{p_end}
{phang}{cmd:predict} {newvar}{cmd:, median}: the median survival time (missing where the curve stays above 1/2){p_end}
{phang}{cmd:predict} {newvar}{cmd:, survival(#)}: the survival probability at the #th time of the grid{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible survival(#)}: its credible interval{p_end}
{phang}{helpb bartmachine_curves}: all curves, of the observations and on average{p_end}
{phang}{helpb bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio}: the hazard ratio of two sets of observations{p_end}


{title:Examples}

{phang2}{cmd:. bart_machine_survival time died age i.stage, num_time_points(20) seed(1)}{p_end}
{phang2}{cmd:. predict rmst}{p_end}
{phang2}{cmd:. predict s5, survival(5)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_survival} stores in {cmd:e()}:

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
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_survival}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(roles)}}the forests by role{p_end}
{synopt:{cmd:e(depvar)}}the time{p_end}
{synopt:{cmd:e(secondvar)}}the event{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{p2col 5 22 26 2: Matrices}{p_end}
{synopt:{cmd:e(times)}}the grid of times{p_end}
{p2col 5 22 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}


{hline}

{marker bart_machine_competing_risks}{...}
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
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but R prints nothing when it builds this model, and neither does this command{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_samples(#)}, {opt seed(#)}, {opt use_missing_data}, ...), for every forest; not {opt factor_orders()}{p_end}
{synoptline}
{p 4 6 2}
Covariates are variables or {cmd:i.}{it:variable} (a factor); string variables are factors. Options are written in full and in lowercase.
Options that are not given keep the engine's defaults.{p_end}


{title:Description}

{pstd}
{cmd:bart_machine_competing_risks} is {helpb bart_machine_survival##bart_machine_survival:bart_machine_survival} for several types of event, as R's {cmd:bart_machine_competing_risks()}:
{it:eventvar} is 0 for censored and 1, 2, ... for the type of event (each must occur, at least two), a model per type.

{pstd}
The engine computes everything; the model is the one that R and the packages for other languages fit for the same data, settings and seed,
and {helpb bart_machine_save} writes the file that they read. {helpb bart_machine_save##bart_machine_load:bart_machine_load} loads it again.

{pstd}
The output ends with what R's {cmd:print()} shows of the model, line for line, from the engine; {helpb bart_machine_save##bart_machine_load:bart_machine_load} shows it for a model from a file.{p_end}


{title:Postestimation}

{phang}{cmd:predict} takes the options of {helpb bart_machine_survival##bart_machine_survival:bart_machine_survival}: {cmd:rmst}, {cmd:credible}, {cmd:median}, {cmd:survival(#)}.{p_end}
{phang}{cmd:predict} {newvar}{cmd:, incidence(#)} [{opt cause(#)}]: the cumulative incidence of a cause (default 1) up to the #th time of the grid{p_end}
{phang}{cmd:predict} {it:lower upper}{cmd:, credible survival(#)} or {cmd:credible incidence(#)} [{opt cause(#)}]: the credible interval of either{p_end}
{phang}{helpb bartmachine_curves}: all curves, of the observations and on average{p_end}
{phang}{helpb bart_machine_survival##bart_machine_hazard_ratio:bart_machine_hazard_ratio}: the hazard ratio of two sets of observations{p_end}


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
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{p2col 5 22 26 2: Matrices}{p_end}
{synopt:{cmd:e(times)}}the grid of times{p_end}
{p2col 5 22 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}


{hline}

{marker bart_machine_recurrent}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_recurrent} {hline 2}}recurrent events (R's bart_machine_recurrent()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_recurrent} {it:timevar eventvar covariates} {ifin}{cmd:,} {opth id(varname)} [{it:options}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth id(varname)}}whose observation each is; required{p_end}
{synopt:{opt num_time_points(#)}}a grid of so many quantiles of the times; default every distinct time{p_end}
{synopt:{opt level(#)}}coverage of the intervals at fitting time, in percent; default the engine's (95){p_end}
{synopt:{opt name(name)}}the name under which the model is kept; default {cmd:bartmachine}{p_end}
{synopt:{opt verbose}}taken as by {helpb bart_machine}, but this command prints nothing more{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synopt:{opt nowait}}return at once and build the model in the background; {cmd:bart_machine_wait} then posts it: see {help bart_machine##background:help bart_machine}{p_end}
{synopt:{it:engine options}}those of {helpb bart_machine} ({opt num_trees(#)}, {opt num_burn_in(#)}, {opt num_samples(#)}, {opt seed(#)}, ...){p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
A probit BART model of an event at each time of a grid, given the covariates, the time, the number of earlier events and the time since the last one
(Sparapani et al. 2020), as R's {cmd:bart_machine_recurrent()}.

{pstd}
{bf:The data} have several observations per subject, as Stata's multiple-record survival data: one for each of its events, with {it:eventvar} 1 and {it:timevar} the time of
the event, and one with {it:eventvar} 0 at the end of its follow-up (not needed if that is the time of its last event). Times count from 0, the start of the follow-up of each
subject. The covariates must be the same in all observations of a subject; their order does not matter.

{pstd}
{cmd:predict} {newvar}{cmd:, expected} (the default) gives the expected number of events of the subject up to the end of its follow-up, in all of its observations, and
{cmd:predict} {it:lower upper}{cmd:, credible} the credible interval; new subjects need their histories in the same form. {helpb bartmachine_records} writes the intensity of
each subject at each time to a file.



{title:Examples}

{phang2}{cmd:. bart_machine_recurrent time event age i.arm, id(patient) seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. predict expected}{p_end}
{phang2}{cmd:. bartmachine_records using intensities, replace}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_recurrent} stores the following in {cmd:e()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations{p_end}
{synopt:{cmd:e(num_subjects)}}number of subjects{p_end}
{synopt:{cmd:e(num_trees)}}number of trees{p_end}
{synopt:{cmd:e(num_samples)}}posterior draws{p_end}
{synopt:{cmd:e(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:e(usemissing)}}1 if the trees take missing values{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:e(cmd)}}{cmd:bart_machine_recurrent}{p_end}
{synopt:{cmd:e(kind)}}the kind of the model{p_end}
{synopt:{cmd:e(roles)}}its forests{p_end}
{synopt:{cmd:e(depvar)}}the time{p_end}
{synopt:{cmd:e(secondvar)}}the event{p_end}
{synopt:{cmd:e(indepvars)}}the covariates{p_end}
{synopt:{cmd:e(factorvars)}}the covariates that are factors{p_end}
{synopt:{cmd:e(model_name)}}the name of the model{p_end}
{synopt:{cmd:e(has_esample)}}0 after {cmd:bart_machine_wait}, which stores the same but {cmd:e(sample)}; else not there{p_end}
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(times)}}the grid of times{p_end}
{p2col 5 24 28 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}


{hline}

{marker bart_machine_hazard_ratio}{...}
{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:bart_machine_hazard_ratio} {hline 2}}the hazard ratio of two sets of observations, after a survival model{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_hazard_ratio} {ifin}{cmd:,} {opth over(varname)} [{opt event(#)} {opt level(#)} {opt verbose} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth over(varname)}}required: 1 for the observations of the numerator, 0 for those of the denominator{p_end}
{synopt:{opt event(#)}}after {helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks}: the cause; default 1{p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
After {helpb bart_machine_survival##bart_machine_survival:bart_machine_survival} and {helpb bart_machine_survival##bart_machine_competing_risks:bart_machine_competing_risks}: the ratio of the average hazard of the observations where {opt over()} is 1 to that of those where
it is 0, at each time of the model's grid and, in the row {cmd:average}, over the whole follow-up (R's {cmd:bart_machine_hazard_ratio()}, whose two sets of new data are the two
groups of {opt over()}). The hazards need not be proportional, so the ratio may change with time. Without {it:if} and {it:in} the observations are the estimation sample if the model
was fitted in this session, else all.

{pstd}
To compare two groups with the same covariates, such as everybody treated with nobody treated, make two copies of each observation that differ in the treatment only, as in the
example.


{title:Examples}

{phang2}{cmd:. bart_machine_survival time died drug age, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. preserve}{p_end}
{phang2}{cmd:. expand 2, generate(copy)}{p_end}
{phang2}{cmd:. replace drug = copy}{p_end}
{phang2}{cmd:. bart_machine_hazard_ratio if !missing(copy), over(copy)}{p_end}
{phang2}{cmd:. restore}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_hazard_ratio} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(estimate)}}the hazard ratio over the whole follow-up: the posterior mean{p_end}
{synopt:{cmd:r(median)}}its posterior median{p_end}
{synopt:{cmd:r(lower)}, {cmd:r(upper)}}the ends of its credible interval{p_end}
{synopt:{cmd:r(level)}}coverage of the intervals, in percent{p_end}
{synopt:{cmd:r(num_times)}}number of times{p_end}
{synopt:{cmd:r(num_rows_1)}, {cmd:r(num_rows_0)}}number of observations of each group{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(hazard_ratio)}}times by time, estimate, median, lower, upper; the last row, {cmd:average}, is that of the whole follow-up (not stored if there are more than 800 rows){p_end}


{hline}

{marker bart_machine_aft_survival}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_aft_survival} {hline 2}}survival curves of a censored model of the time (R's bart_machine_aft_survival()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_aft_survival} {ifin}{cmd:,} {opth times(numlist)} [{opt nolog_scale} {opt rmst_horizon(#)} {opt level(#)} {opt generate(stub)} {opt draws} {opt verbose} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opth times(numlist)}}required: the increasing times of the curves{p_end}
{synopt:{opt nolog_scale}}the response of the model is the time itself and not its logarithm (R's log_scale = FALSE){p_end}
{synopt:{opt rmst_horizon(#)}}the end of the restricted mean survival time; default the last time{p_end}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt generate(stub)}}keep the curves of each observation in new variables: see below{p_end}
{synopt:{opt draws}}with {opt generate()}: also the draws of the median and the restricted mean{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
After {helpb bart_machine} with {opt censored()} or {opt y_upper()} and a response of times or their logarithms, an accelerated failure time model: its survival curves at {opt times()}, with the
median and the restricted mean survival time, as R's {cmd:bart_machine_aft_survival()}. The averages over the observations of {it:if} and {it:in} (by default the estimation
sample) are in {cmd:r(survival)} and {cmd:r(rmst)}. {helpb bartmachine_curves} gives those of {helpb bart_machine_survival##bart_machine_survival:bart_machine_survival}.

{pstd}
{opt generate(stub)} makes, for time t (1, 2, ...), {it:stub}_s{it:t} (survival), _s_l{it:t} and _s_u{it:t} (its interval), and _median_estimate, _median_lower, _median_upper, _rmst_mean,
_rmst_sd, _rmst_lower and _rmst_upper; a median beyond the last time is missing.
With {opt draws}, also {it:stub}_median{it:d} and {it:stub}_rmst{it:d} for every posterior draw d.



{title:Examples}

{phang2}{cmd:. bart_machine logtime age i.arm, censored(lost) seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. bart_machine_aft_survival, times(1 2 5 10)}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_aft_survival} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_rows)}}number of observations{p_end}
{synopt:{cmd:r(num_times)}}number of times{p_end}
{synopt:{cmd:r(rmst_horizon)}}the end of the restricted mean survival time{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:r(survival)}}times by time, mean, lower, upper (not stored if there are more than 800 rows){p_end}
{synopt:{cmd:r(rmst)}}the average restricted mean survival time: mean, sd, lower, upper{p_end}


{title:Also see}

{pstd}
{help bartmachine}, {helpb bart_machine_save}, {helpb bart_machine_save##bart_machine_load:bart_machine_load}

{pstd}
{help bartmachine}, {helpb bart_machine_save}, {helpb bart_machine_save##bart_machine_load:bart_machine_load}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
