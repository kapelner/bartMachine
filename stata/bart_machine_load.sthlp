{smcl}
{* *! version 2.4.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bart_machine_load} {hline 2}}load a model from a file{p_end}
{p2col:{cmd:bartmachine_drop} {hline 2}}free models{p_end}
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

{p 8 20 2}
{cmd:bartmachine_drop} [{it:names} | {cmd:_all}]


{title:Description}

{pstd}
Loads a model that {helpb bart_machine_save}, or bartMachine in another language, wrote, and makes it the current model, as after {helpb bart_machine}: {cmd:predict} and the other commands work. There is no estimation sample.

{pstd}
A file from another language has no JSON file beside it. Its predictors, which of them are factors and the names of the classes are in the model file. If these names are not numbers, or the file has none (those of bartMachine 2.2), give the two values of the response with {opt classes()}, that whose probability is predicted last; the output says which value is which class. Values that contradict the file, also in the other order, are an error. For the commands that fit models again name the response with {opt depvar()}; they then use the defaults of the engine unless options are given.

{pstd}
Removes models from memory and frees their memory: the models named, all of them, or without arguments the current one ({cmd:e(model_name)}). A command that needs a model that was dropped says so. A model is also replaced when another is fitted or loaded under its name.


{title:Examples}

{pstd}
Not run in Stata (see the note at the top).{p_end}

{phang2}{cmd:. bart_machine_load using mymodel}{p_end}
{phang2}{cmd:. predict yhat}{p_end}
{phang2}{cmd:. bart_machine_load using from_r.bart, classes(0 1) depvar(y) name(fromr)}{p_end}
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
