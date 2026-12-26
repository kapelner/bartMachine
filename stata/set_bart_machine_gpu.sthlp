{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:set_bart_machine_gpu} {hline 2}}whether predictions use a GPU (R's set_bart_machine_gpu()){p_end}
{p2col:{cmd:bart_machine_gpu_status} {hline 2}}the GPU that they use (R's bart_machine_gpu_status()){p_end}
{p2col:{cmd:bart_machine_gpu_devices} {hline 2}}the GPUs of this computer (R's bart_machine_gpu_devices()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:set_bart_machine_gpu} [{cmd:auto}|{cmd:off}|{cmd:nvidia}|{cmd:amd}|{cmd:intel}|{cmd:apple}]

{p 8 20 2}
{cmd:bart_machine_gpu_status}

{p 8 20 2}
{cmd:bart_machine_gpu_devices}


{title:Description}

{pstd}
{cmd:set_bart_machine_gpu} chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the session: {cmd:auto}, the default of the
command, for the best one there is; one of a vendor; or {cmd:off}, with which a session starts. It needs the GPU library, which is not part of this
package: the folder gpu of its repository has the sources and instructions, and the environment variable BARTMACHINE_GPU_LIBRARY, set before Stata
starts, is its path. The CPU does the work whenever a GPU cannot, and models are always fitted on it.

{pstd}
{cmd:bart_machine_gpu_status} shows the GPU that predicted last, or CPU and why; before the first prediction, what would be used.

{pstd}
{cmd:bart_machine_gpu_devices} lists the GPUs that predictions can use, the best first. There are none without the GPU library.


{title:Examples}

{phang2}{cmd:. bart_machine_gpu_devices}{p_end}
{phang2}{cmd:. set_bart_machine_gpu auto}{p_end}
{phang2}{cmd:. bart_machine_gpu_status}{p_end}
{phang2}{cmd:. set_bart_machine_gpu off}{p_end}


{title:Stored results}

{pstd}
{cmd:set_bart_machine_gpu} and {cmd:bart_machine_gpu_status} store the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(status)}}the GPU, or CPU and why{p_end}

{pstd}
{cmd:bart_machine_gpu_devices} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(num_devices)}}how many there are{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(names)}}their names, in quotes{p_end}
{synopt:{cmd:r(vendors)}}nvidia, amd, intel, apple or other, a word each as in all that follow{p_end}
{synopt:{cmd:r(backends)}}the interface that each is used through{p_end}
{synopt:{cmd:r(precisions)}}double or single{p_end}
{synopt:{cmd:r(integrated)}}true if it is part of the processor, which {cmd:auto} leaves out{p_end}
{synopt:{cmd:r(memory)}}bytes{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
