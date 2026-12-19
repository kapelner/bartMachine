{smcl}
{* *! version 2.3.0-beta  18dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_drop} {hline 2}}free models{p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_drop} [{it:names} | {cmd:_all}]


{title:Description}

{pstd}
Removes models from Stata's Python session and frees their memory: the models named, all of them, or without arguments the current one ({cmd:e(model_name)}). A command that needs a model that was dropped says so. A model is also replaced when another is fitted or loaded under its name.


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
