{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:set_bart_machine_gpu} {hline 2}}whether predictions use a GPU (R's set_bart_machine_gpu()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:set_bart_machine_gpu} [{cmd:auto}|{cmd:off}|{cmd:nvidia}|{cmd:amd}|{cmd:intel}|{cmd:apple}]


{title:Description}

{pstd}
Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the session: {cmd:auto}, the default of the
command, for the best one there is; one of a vendor; or {cmd:off}, with which a session starts. It needs the GPU library, which is not part of this
package: the folder gpu of its repository has the sources and instructions, and the environment variable BARTMACHINE_GPU_LIBRARY, set before Stata
starts, is its path. The CPU does the work whenever a GPU cannot, and {help bart_machine_gpu_status} says why.


{title:Examples}

{phang2}{cmd:. set_bart_machine_gpu auto}{p_end}
{phang2}{cmd:. set_bart_machine_gpu off}{p_end}


{title:Stored results}

{pstd}
{cmd:set_bart_machine_gpu} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(status)}}the GPU, or CPU and why{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
