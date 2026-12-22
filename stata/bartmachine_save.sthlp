{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_save} {hline 2}}save the model in a file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_save} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the model in the format of the engine, which the packages of bartMachine for R ({cmd:bart_machine_import()}), Python ({cmd:bartmachine.load()}) and the other languages read. Without an extension, {cmd:.bart} is added.

{pstd}
The file of the model holds neither the two values of the response of a classification nor which Stata variable was the response. These are written, with the options of the fit, to a small JSON file beside it, {it:filename}{cmd:.json}, which {helpb bartmachine_use} reads. Other languages do not need it.

{pstd}
The file does not hold the data, and not the record of the sampler: the convergence graph is not available for a model that was loaded.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_save using mymodel, replace}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_save} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
