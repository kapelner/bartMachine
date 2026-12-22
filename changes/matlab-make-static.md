# MATLAB on Linux: `make` links the C++ runtime statically

## NEWS
- MATLAB on Linux: `make` links GCC's C++ runtime statically, so that releases of MATLAB whose own libstdc++ is older than the compiler's load the
  MEX file (R2023b refused it: "version `GLIBCXX_3.4.29' not found"). `make('shared')` links the shared one, as before.
