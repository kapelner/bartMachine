# Tests of the C++ engine without R: R/src (all but the files that use R) with Catch2, run by CTest, with options for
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
set(BART_SRC ${CMAKE_CURRENT_SOURCE_DIR}/../R/src)

include(${CMAKE_CURRENT_SOURCE_DIR}/../cmake/BartHeaders.cmake)
message(STATUS "headers: ${BART_INCLUDE_DIRS}")

find_package(OpenMP)
add_library(settings INTERFACE)
target_include_directories(settings INTERFACE ${BART_SRC})
target_include_directories(settings SYSTEM INTERFACE ${BART_INCLUDE_DIRS})
target_compile_options(settings INTERFACE -Wall -Wextra)
if(OpenMP_CXX_FOUND)
  target_link_libraries(settings INTERFACE OpenMP::OpenMP_CXX)
endif()
if(BART_FUZZ)
  if(NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang")
    message(FATAL_ERROR "BART_FUZZ needs clang")
  endif()
  set(BART_SANITIZE "address,undefined")
  add_compile_options($<$<COMPILE_LANGUAGE:CXX>:-fsanitize=fuzzer-no-link>)
  add_link_options($<$<LINK_LANGUAGE:CXX>:-fsanitize=fuzzer-no-link>)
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
target_link_libraries(core PUBLIC settings ${CMAKE_DL_LIBS})  # dlopen: bart_gpu.cpp
find_package(Threads REQUIRED)  # bart_background.h, in a test only

# the C interface, from its own directory
set(BART_CORE_TARGET core)
set_target_properties(core PROPERTIES POSITION_INDEPENDENT_CODE ON)
add_subdirectory(${CMAKE_CURRENT_SOURCE_DIR}/../bindings/c bindings_c)

add_executable(bench bench.cpp)
target_link_libraries(bench PRIVATE core)
add_executable(bench_interfaces bench_interfaces.cpp)
target_link_libraries(bench_interfaces PRIVATE bart bart_cpp core)
add_executable(bench_kernels bench_kernels.cpp)
target_link_libraries(bench_kernels PRIVATE core)
add_executable(bench_candidates bench_candidates.cpp)
target_link_libraries(bench_candidates PRIVATE core)

# Catch2 v3, the amalgamated pair
add_library(catch2 STATIC third_party/catch2/catch_amalgamated.cpp)
target_include_directories(catch2 SYSTEM PUBLIC third_party/catch2)
include(CTest)
foreach(test math elementary rng kernels data forest chain model refits search preprocess summaries diagnostics wrappers augment quantile dpm model_file multinomial kinds heteroskedasticity independence ordinal log_linear soft checks_of_models background)
  add_executable(test_${test} test_${test}.cpp)
  target_link_libraries(test_${test} PRIVATE core catch2 Threads::Threads)
  target_compile_definitions(test_${test} PRIVATE BART_SOURCE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/..")
  add_test(NAME ${test} COMMAND test_${test})
  # the OpenMP library is not instrumented, so what it does inside looks like races to ThreadSanitizer; races in the engine are
  # still found
  set_tests_properties(${test} PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")
endforeach()

# prediction on a GPU, with a library whose GPUs are the CPU. test_gpu [real] with BARTMACHINE_GPU_LIBRARY set tests the GPUs of this machine
add_library(fake_gpu MODULE fake_gpu.cpp)
target_link_libraries(fake_gpu PRIVATE settings)
add_executable(test_gpu test_gpu.cpp)
target_link_libraries(test_gpu PRIVATE core catch2)
target_compile_definitions(test_gpu PRIVATE FAKE_GPU_LIBRARY="$<TARGET_FILE:fake_gpu>")
add_dependencies(test_gpu fake_gpu)
add_test(NAME gpu COMMAND test_gpu)
add_test(NAME gpu_integrated COMMAND test_gpu [integrated])
set_tests_properties(gpu gpu_integrated PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")  # as above

# the statistics and the number formatting of the bindings' own C++ files, against numbers from R
add_executable(test_bindings test_bindings.cpp)
target_link_libraries(test_bindings PRIVATE bart_cpp core catch2)
target_compile_definitions(test_bindings PRIVATE BART_REFERENCE="${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference")
add_test(NAME bindings COMMAND test_bindings)

# the C interface from C and from Python (with nothing but its standard library)
enable_language(C)
add_executable(test_c_interface test_c_interface.c)
set_target_properties(test_c_interface PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_interface PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_interface PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_interface PRIVATE m)
endif()
add_test(NAME c_interface COMMAND test_c_interface)
# the models built on the existing fits through the C interface, against bindings/reference/wrappers
add_executable(test_c_wrappers test_c_wrappers.c)
set_target_properties(test_c_wrappers PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_wrappers PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_wrappers PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_wrappers PRIVATE m)
endif()
add_test(NAME c_wrappers COMMAND test_c_wrappers ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference/wrappers)
# the convergence diagnostics through the C interface, against bindings/reference (R's numbers and printed text)
add_executable(test_c_convergence test_c_convergence.c)
set_target_properties(test_c_convergence PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_convergence PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_convergence PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_convergence PRIVATE m)
endif()
add_test(NAME c_convergence COMMAND test_c_convergence ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)

# the linearity test, the early stop of permutation tests, the nodes and the model matrix through the C interface, against bindings/reference/nodes
add_executable(test_c_nodes test_c_nodes.c)
set_target_properties(test_c_nodes PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_nodes PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_nodes PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_nodes PRIVATE m)
endif()
add_test(NAME c_nodes COMMAND test_c_nodes ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
# models built in the background through the C interface
add_executable(test_c_background test_c_background.c)
set_target_properties(test_c_background PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_background PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_background PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_background PRIVATE m)
endif()
add_test(NAME c_background COMMAND test_c_background)
add_executable(test_c_background_kinds test_c_background_kinds.c)
set_target_properties(test_c_background_kinds PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_compile_options(test_c_background_kinds PRIVATE -Wall -Wextra -pedantic)
target_link_libraries(test_c_background_kinds PRIVATE bart)
if(UNIX)
  target_link_libraries(test_c_background_kinds PRIVATE m)
endif()
add_test(NAME c_background_kinds COMMAND test_c_background_kinds)
# every figure of the plots, drawn to files (also a test that each can be made)
add_executable(plot_gallery plot_gallery.c)
set_target_properties(plot_gallery PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF LINKER_LANGUAGE CXX)
target_link_libraries(plot_gallery PRIVATE bart)
if(UNIX)
  target_link_libraries(plot_gallery PRIVATE m)
endif()
add_test(NAME plot_gallery COMMAND plot_gallery ${CMAKE_CURRENT_BINARY_DIR})
# OpenMP's runtime is not instrumented: without this, ThreadSanitizer reports its internal mutexes as races (every C test that fits with threads)
set_tests_properties(c_interface c_wrappers c_convergence c_nodes c_background c_background_kinds PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")
find_package(Python3 COMPONENTS Interpreter)
if(Python3_FOUND AND NOT BART_SANITIZE)  # a sanitized library cannot be loaded by an ordinary Python
  add_test(NAME python COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_from_python.py $<TARGET_FILE:bart>)
  # the GPU is part of the engine, so that every language has it through the C interface, with nothing of its own
  add_test(NAME gpu_from_python COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_gpu_from_python.py $<TARGET_FILE:bart> $<TARGET_FILE:fake_gpu>)
  # messages, cross-validation, the search for hyperparameters, tree counts and multiclass diagnostics against bindings/reference/studies
  add_test(NAME studies COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_studies.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # the assumptions about the noise, the list of summary(), tidy() and glance(), against bindings/reference/checks
  add_test(NAME checks COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_checks.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # the checks of fitted models (calibration, replicated data, survival, causal assumptions, error regions, extrapolation), against bindings/reference/diagnostics
  add_test(NAME checks_of_models_in_c COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_model_checks.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise and Bayesian causal forests, against bindings/reference/extended
  add_test(NAME extended COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_extended.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # quantile models, against bindings/reference/quantile
  add_test(NAME quantile_in_c COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_quantile.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # the mean, the median or the mode as the prediction, against bindings/reference/posterior_summary
  add_test(NAME posterior_summary_in_c COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_posterior_summary.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # nonparametric errors, against bindings/reference/dpm
  add_test(NAME nonparametric_errors COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_nonparametric_errors.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # the pictures of the trees (print_tree_illustrations), against bindings/reference/illustrations
  add_test(NAME illustrations COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_illustrations.py $<TARGET_FILE:bart>
           ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # counts and multinomial logistic classification with log-linear BART, against bindings/reference/log_linear
  add_test(NAME log_linear_in_c COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_log_linear.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # quantile, nonparametric errors, counts and multinomial logit together: what excludes what, and the default of k
  add_test(NAME combinations COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_combinations.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
  # cross-validation, tests, importance, selection and partial dependence of ordinal models, against bindings/reference/ordinal
  add_test(NAME ordinal_in_c COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_ordinal.py $<TARGET_FILE:bart>
    ${CMAKE_CURRENT_SOURCE_DIR}/../bindings/reference)
endif()

# the C++ interface from Python, through pybind11 if it is there
find_package(pybind11 CONFIG QUIET)
if(NOT pybind11_FOUND AND Python3_FOUND)
  execute_process(COMMAND ${Python3_EXECUTABLE} -c "import pybind11; print(pybind11.get_include())" OUTPUT_VARIABLE PYBIND11_INCLUDE
    OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
  execute_process(COMMAND ${Python3_EXECUTABLE} -c "import sysconfig; print(sysconfig.get_path('include'))" OUTPUT_VARIABLE PYTHON_INCLUDE
    OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
endif()
if(PYBIND11_INCLUDE AND EXISTS ${PYTHON_INCLUDE}/Python.h AND NOT BART_SANITIZE)
  add_library(bart_pybind_test MODULE test_pybind.cpp)
  set_target_properties(bart_pybind_test PROPERTIES PREFIX "" CXX_VISIBILITY_PRESET hidden)
  target_include_directories(bart_pybind_test SYSTEM PRIVATE ${PYBIND11_INCLUDE} ${PYTHON_INCLUDE})
  target_link_libraries(bart_pybind_test PRIVATE bart_cpp)
  add_test(NAME pybind COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_pybind.py $<TARGET_FILE_DIR:bart_pybind_test>)
endif()

if(BART_FUZZ)
  foreach(harness forest sampler kernels model_file)
    add_executable(fuzz_${harness} fuzz/${harness}.cpp)
    target_link_libraries(fuzz_${harness} PRIVATE bart core)
    target_link_options(fuzz_${harness} PRIVATE -fsanitize=fuzzer)
    # as a test: the corpus, without new inputs
    add_test(NAME fuzz_${harness}_corpus COMMAND fuzz_${harness} -runs=0 ${CMAKE_CURRENT_SOURCE_DIR}/fuzz/corpus/${harness})
  endforeach()
endif()
