{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Commands of this topic}

{pstd}
This file is about saving, loading and freeing models. Each command has its own part:{p_end}

{synoptset 32}{...}
{synoptline}
{synopt:{help bart_machine_save##bart_machine_save:bart_machine_save}}save the model in a file{p_end}
{synopt:{help bart_machine_save##bart_machine_load:bart_machine_load}}load a model from a file{p_end}
{synopt:{help bart_machine_save##bartmachine_drop:bartmachine_drop}}free models{p_end}
{synoptline}


{hline}

{marker bart_machine_save}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_save} {hline 2}}save the model in a file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_save} {cmd:using} {it:filename} [{cmd:,} {opt replace}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt replace}}overwrite the file{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Writes the model in the format of the engine, which the packages of bartMachine for R ({cmd:bart_machine_import()}), Python ({cmd:bartmachine.bart_machine_load()}) and the other languages read. Without an extension, {cmd:.bart} is added.

{pstd}
The file of the model holds the names of the two classes of a classification: the value labels of the response, else its values. It holds neither the values that value labels stand for nor which Stata variable was the response. These are written, with the options of the fit, to a small JSON file beside it, {it:filename}{cmd:.json}, which {helpb bart_machine_save##bart_machine_load:bart_machine_load} reads. Other languages do not need it.

{pstd}
The file does not hold the data, and not the record of the sampler: the convergence graph is not available for a model that was loaded.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bart_machine_save using mymodel, replace}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_save} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(filename)}}the file that was written{p_end}


{hline}

{marker bart_machine_load}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_load} {hline 2}}load a model from a file{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_load} {cmd:using} {it:filename} [{cmd:,} {opt name(name)} {opt classes(# #)} {opt depvar(varname)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt name(name)}}the name under which the model is kept in memory; default {cmd:bartmachine}{p_end}
{synopt:{opt classes(# #)}}the two values of the response of a classification, if the file does not say them{p_end}
{synopt:{opth depvar(varname)}}the response{p_end}
{synopt:{opth id(varname)}}of recurrent events: the variable that says whose observation each is{p_end}
{synopt:{opth event(varname)}}of recurrent events: the event variable; {opt depvar()} is then the time{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
Loads a model that {helpb bart_machine_save##bart_machine_save:bart_machine_save}, or bartMachine in another language, wrote, and makes it the current model, as after {helpb bart_machine}: {cmd:predict} and the other commands work. There is no estimation sample.

{pstd}
A file from another language has no JSON file beside it. Its predictors, which of them are factors and the names of the classes are in the model file. If these names are not numbers, or the file has none (those of bartMachine 2.2), give the two values of the response with {opt classes()}, that whose probability is predicted last; the output says which value is which class. Values that contradict the file, also in the other order, are an error. For the commands that fit models again name the response with {opt depvar()}; they then use the defaults of the engine unless options are given.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bart_machine_load using mymodel}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. bart_machine_load using from_r.bart, classes(0 1) depvar(y) name(fromr)}{p_end}


{hline}

{marker bartmachine_drop}{...}
{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_drop} {hline 2}}free models{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_drop} [{it:names} | {cmd:_all}]


{title:Description}

{pstd}
Removes models from memory and frees their memory: the models named, all of them, or without arguments the current one ({cmd:e(model_name)}). A command that needs a model that was dropped says so. A model is also replaced when another is fitted or loaded under its name.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bartmachine_drop}{p_end}
{phang2}{cmd:. bartmachine_drop _all}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_drop} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(dropped)}}the names of the models that were dropped{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
