{smcl}
{* *! version 2.4.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:bart_machine_arr} {hline 2}}more models of the same data and options (R's bartMachineArr()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_arr} [{it:#}] [{cmd:,} {opt threads(#)} {opt nolog}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt threads(#)}}number of threads; by default all processors{p_end}
{synopt:{opt nolog}}do not show the progress{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
R's {cmd:bartMachineArr(fit, R = #)}: the model that {helpb bart_machine} fitted last and #-1 more of the same data and options with other trees, bit for bit as R's, kept in memory
as {it:name}, {it:name}{cmd:_2}, ...; by default 10 models, as in R. For regressions and classifications of two classes.

{pstd}
{cmd:predict} {it:newvar}{cmd:, average(`r(arr)')} averages their predictions, as R's {cmd:predict()} of such an array. The data of the fit must be in memory; after
{helpb bart_machine_save##bart_machine_load:bart_machine_load} all observations are taken for them.


{title:Examples}

{phang2}{cmd:. bart_machine y x1-x5, seed(1) num_chains(4)}{p_end}
{phang2}{cmd:. bart_machine_arr 5}{p_end}
{phang2}{cmd:. predict yhat, average(`r(arr)')}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_arr} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_models)}}number of models{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(arr)}}the names of the models{p_end}


{title:Also see}

{pstd}
{helpb bartmachine_p:predict}, {helpb bart_machine_save##bartmachine_drop:bartmachine_drop}, {help bartmachine}, where the methods, the references and how to cite are.{p_end}
