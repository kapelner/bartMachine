{smcl}
{* *! version 2.3.0-beta  22dec2026}{...}
{pstd}
{err:BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS.} See {help bartmachine}; please
report what fails, and what works, at
{browse "https://github.com/kapelner/bartMachine/issues"}.{p_end}

{title:Title}

{p2colset 5 34 36 2}{...}
{p2col:{cmd:bart_machine_build_info} {hline 2}}whether the installation works, and how the engine was compiled (R's bart_machine_build_info()){p_end}
{p2colreset}{...}


{title:Syntax}

{p 8 20 2}
{cmd:bart_machine_build_info} 


{title:Description}

{pstd}
Checks that the plugin of this computer is there and that a tiny fit works, a line for each check, and shows how the engine was compiled. It installs nothing and changes neither the
data nor {cmd:e()}.


{title:Examples}

{phang2}{cmd:. bart_machine_build_info}{p_end}


{title:Stored results}

{pstd}
{cmd:bart_machine_build_info} stores the following in {cmd:r()}:

{synoptset 24 tabbed}{...}
{p2col 5 24 28 2: Scalars}{p_end}
{synopt:{cmd:r(ok)}}1 if everything works, else 0{p_end}
{p2col 5 24 28 2: Macros}{p_end}
{synopt:{cmd:r(bartmachine_version)}}version of this package{p_end}
{synopt:{cmd:r(engine_version)}}version of its engine{p_end}
{synopt:{cmd:r(compiler)}}the compiler{p_end}
{synopt:{cmd:r(openmp)}}whether it has OpenMP, for several threads{p_end}
{synopt:{cmd:r(kernels)}}the vectorized version of its loops that runs here{p_end}


{title:Also see}

{pstd}
{help bartmachine}, where the methods, the references and how to cite are.{p_end}
