# Compiles the engine for the stand-in of bartmachine_jll: julia dev/build.jl
# It needs python3 (with R's packages RcppEigen, BH and dqrng, or BART_INCLUDE_DIRS: see bindings/vendor.py), CMake and a C++17 compiler.
const dev = @__DIR__
run(`python3 $(joinpath(dev, "..", "..", "bindings", "vendor.py")) $(joinpath(dev, "engine"))`)
run(`cmake -S $(joinpath(dev, "engine")) -B $(joinpath(dev, "build")) -DCMAKE_LIBRARY_OUTPUT_DIRECTORY=$(joinpath(dev, "lib")) -DCMAKE_RUNTIME_OUTPUT_DIRECTORY=$(joinpath(dev, "lib"))`)
run(`cmake --build $(joinpath(dev, "build")) --config Release`)
