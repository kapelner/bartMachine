# Tests of the C++ engine without R: bartMachine/src (all but the files that use R) with Catch2, run by CTest, with options for
# the sanitizers and libFuzzer. See README.md.
cmake_minimum_required(VERSION 3.18)
project(bartmachine_cpp_tests LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE RelWithDebInfo CACHE STRING "Build type" FORCE)
endif()
set(BART_SANITIZE "" CACHE STRING "Sanitizers for every target: empty, \"address,undefined\" or \"thread\"")
option(BART_FUZZ "Build the libFuzzer harnesses in fuzz/ (clang only, with the address and undefined sanitizers)" OFF)
set(BART_SRC ${CMAKE_CURRENT_SOURCE_DIR}/../bartMachine/src)

# --- Headers: Eigen, Boost.Random and dqrng's xoshiro.h. Those of the R packages are used if R has them (the versions the package
# is built with); -DBART_INCLUDE_DIRS=<a;b;c> gives others. Without either they are downloaded.
set(BART_INCLUDE_DIRS "" CACHE STRING "Directories with Eigen/, boost/ and xoshiro.h")
if(NOT BART_INCLUDE_DIRS)
  find_program(RSCRIPT Rscript)
  if(RSCRIPT)
    execute_process(COMMAND ${RSCRIPT} -e "cat(vapply(c('RcppEigen', 'BH', 'dqrng'), function(p) system.file('include', package = p), ''), sep = ';')"
      OUTPUT_VARIABLE R_INCLUDES ERROR_QUIET)
  endif()
  if(R_INCLUDES AND NOT R_INCLUDES MATCHES "(^;|;;|;$)")
    set(BART_INCLUDE_DIRS ${R_INCLUDES})
  else()
    include(FetchContent)
    foreach(package "RcppEigen_0.3.4.0.2" "BH_1.87.0-1" "dqrng_0.4.1")
      string(REGEX REPLACE "_.*" "" name ${package})
      FetchContent_Declare(${name} URL https://cran.r-project.org/src/contrib/${package}.tar.gz
        https://cran.r-project.org/src/contrib/Archive/${name}/${package}.tar.gz)
      FetchContent_GetProperties(${name})
      if(NOT ${name}_POPULATED)
        FetchContent_Populate(${name})
      endif()
      string(TOLOWER ${name} lower)
      list(APPEND BART_INCLUDE_DIRS ${${lower}_SOURCE_DIR}/inst/include)
    endforeach()
  endif()
endif()
message(STATUS "headers: ${BART_INCLUDE_DIRS}")

find_package(OpenMP)
add_library(settings INTERFACE)
target_include_directories(settings INTERFACE ${BART_SRC})
target_include_directories(settings SYSTEM INTERFACE ${BART_INCLUDE_DIRS})
target_compile_options(settings INTERFACE -Wall -Wextra -Wno-ignored-attributes)
if(OpenMP_CXX_FOUND)
  target_link_libraries(settings INTERFACE OpenMP::OpenMP_CXX)
endif()
if(BART_FUZZ)
  if(NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang")
    message(FATAL_ERROR "BART_FUZZ needs clang")
  endif()
  set(BART_SANITIZE "address,undefined")
  add_compile_options(-fsanitize=fuzzer-no-link)
  add_link_options(-fsanitize=fuzzer-no-link)
endif()
if(BART_SANITIZE)
  add_compile_options(-fsanitize=${BART_SANITIZE} -fno-sanitize-recover=all -fno-omit-frame-pointer)
  add_link_options(-fsanitize=${BART_SANITIZE})
  # a sanitized engine is slow, so its long statistical tests are shortened
  target_compile_definitions(settings INTERFACE BART_TESTS_SANITIZED)
endif()

# the core: every source that does not use R
file(GLOB CORE_SOURCES CONFIGURE_DEPENDS ${BART_SRC}/bart_*.cpp)
add_library(core STATIC ${CORE_SOURCES})
target_link_libraries(core PUBLIC settings)

add_executable(bench bench.cpp)
target_link_libraries(bench PRIVATE core)
add_executable(bench_kernels bench_kernels.cpp)
target_link_libraries(bench_kernels PRIVATE core)

# Catch2 v3, the amalgamated pair
add_library(catch2 STATIC third_party/catch2/catch_amalgamated.cpp)
target_include_directories(catch2 SYSTEM PUBLIC third_party/catch2)
include(CTest)
foreach(test math rng kernels data forest chain model)
  add_executable(test_${test} test_${test}.cpp)
  target_link_libraries(test_${test} PRIVATE core catch2)
  add_test(NAME ${test} COMMAND test_${test})
  # the OpenMP library is not instrumented, so what it does inside looks like races to ThreadSanitizer; races in the engine are
  # still found
  set_tests_properties(${test} PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")
endforeach()

if(BART_FUZZ)
  foreach(harness forest sampler kernels)
    add_executable(fuzz_${harness} fuzz/${harness}.cpp)
    target_link_libraries(fuzz_${harness} PRIVATE core)
    target_link_options(fuzz_${harness} PRIVATE -fsanitize=fuzzer)
    # as a test: the corpus, without new inputs
    add_test(NAME fuzz_${harness}_corpus COMMAND fuzz_${harness} -runs=0 ${CMAKE_CURRENT_SOURCE_DIR}/fuzz/corpus/${harness})
  endforeach()
endif()
