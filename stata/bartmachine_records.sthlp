{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_records} {hline 2}}the intensities of recurrent events by subject and time, as a CSV file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_records} {ifin} {cmd:using} {it:filename} [{cmd:,} {opt level(#)} {opt replace} {opt verbose} {opt threads(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt level(#)}}coverage of the intervals in percent; default {cmd:c(level)}{p_end}
{synopt:{opt replace}}overwrite the file{p_end}
{synopt:{opt verbose}}show R's warning about levels of factors that the training data did not have{p_end}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
After {helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent}: a row per subject and time of the grid up to the end of its follow-up, with id, time, event (whether it had one), num_previous (its
events before), time_since (the time since the last), intensity (the posterior mean of the probability of an event at that time) with intensity_sd, intensity_lower and
intensity_upper, and cumulative (the expected number of events up to that time) with its interval; to be read with {cmd:import delimited}. The observations are those of
{it:if} and {it:in}, by default the estimation sample, in the form that {helpb bart_machine_survival##bart_machine_recurrent:bart_machine_recurrent} describes. Without an extension, {cmd:.csv} is added.



{title:Examples}

{phang2}{cmd:. bartmachine_records using intensities, replace}{p_end}
{phang2}{cmd:. import delimited using intensities, clear}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_records} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_records)}}rows of the file{p_end}
{synopt:{cmd:r(num_subjects)}}number of subjects{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
