{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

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
sample) are in {cmd:r(survival)} and {cmd:r(rmst)}. {helpb bartmachine_curves} gives those of {helpb bart_machine_survival}.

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
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
