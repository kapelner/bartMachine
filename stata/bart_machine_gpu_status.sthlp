{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:bart_machine_gpu_status} {hline 2}}the GPU that predictions use (R's bart_machine_gpu_status()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_gpu_status} 


{title:Description}

{pstd}
Shows the GPU that predicted last, or CPU and why; before the first prediction, what would be used. {help set_bart_machine_gpu} chooses.


{title:Examples}

{phang2}{cmd:. bart_machine_gpu_status}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_gpu_status} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(status)}}the GPU, or CPU and why{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
