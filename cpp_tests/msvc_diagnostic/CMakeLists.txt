# The engine's computations layer by layer (diagnostic.cpp), for comparing compilers: built with MSVC and with MinGW's GCC by the job
# msvc-diagnostic of .github/workflows/languages.yml. Needs BART_INCLUDE_DIRS (Eigen, Boost, dqrng), as bindings/c does.
#   cmake -S cpp_tests/msvc_diagnostic -B build-diag -DBART_INCLUDE_DIRS="..." && cmake --build build-diag --config Release
cmake_minimum_required(VERSION 3.18)
project(bart_diagnostic LANGUAGES CXX)
# the engine's core library, as every binding builds it
add_subdirectory(${CMAKE_CURRENT_SOURCE_DIR}/../../bindings/c ${CMAKE_CURRENT_BINARY_DIR}/bart)
add_executable(diagnostic diagnostic.cpp)
target_link_libraries(diagnostic PRIVATE core)
