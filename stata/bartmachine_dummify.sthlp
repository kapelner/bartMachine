{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 30 32 2}{...}
{p2col:{cmd:bartmachine_dummify} {hline 2}}the model matrix of predictors (R's dummify_data()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bartmachine_dummify} {it:predictors} {ifin}{cmd:,} {opt generate(stub)} [{opt usemissing} {opt missingindicators} {opt factororders(#)}]

{synoptset 30}{...}
{synopthdr}
{synoptline}
{synopt:{opt generate(stub)}}the new variables {it:stub}1, {it:stub}2, ..., a feature each; required{p_end}
{synopt:{opt usemissing}}with {opt missingindicators}: as for {helpb bartmachine}{p_end}
{synopt:{opt missingindicators}}with {opt usemissing}: also the indicators of missing values, {cmd:M_}{it:feature}{p_end}
{synopt:{opt factororders(#)}}split factors by so many orders of their levels, as for {helpb bartmachine}; default 0, an indicator per level{p_end}
{synoptline}
{p 4 6 2}
Options are written in full and in lowercase; they cannot be abbreviated.{p_end}


{title:Description}

{pstd}
R's {cmd:dummify_data()}: the matrix that the trees of a model of these predictors split on, as new variables: the numeric predictors and an indicator per level
of each factor. {it:predictors} are written as for {helpb bartmachine}: {cmd:i.}{it:varname} and string variables are factors. No model is needed. The label of each new
variable is the name of the feature, as {cmd:e(features)} of a model has it. A feature is missing where its predictor is.



{title:Examples}

{phang2}{cmd:. sysuse auto, clear}{p_end}
{phang2}{cmd:. bartmachine_dummify mpg i.foreign i.rep78, generate(d)}{p_end}
{phang2}{cmd:. describe d*}{p_end}


{title:Stored results}

{pstd}
{cmd:bartmachine_dummify} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_features)}}number of features{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(features)}}names of the features{p_end}
{synopt:{cmd:r(varlist)}}the new variables{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
