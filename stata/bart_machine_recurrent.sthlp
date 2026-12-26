{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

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
{synopt:{cmd:e(engine_version)}}the version of the engine{p_end}
{synopt:{cmd:e(title)}}the title{p_end}
{synopt:{cmd:e(predict)}}{cmd:bartmachine_p}{p_end}
{synopt:{cmd:e(cmdline)}}the command as typed{p_end}
{p2col 5 24 28 2: Matrices}{p_end}
{synopt:{cmd:e(times)}}the grid of times{p_end}
{p2col 5 24 28 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}the observations used{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
