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

include(${CMAKE_CURRENT_SOURCE_DIR}/../cmake/BartHeaders.cmake)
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
target_link_libraries(core PUBLIC settings)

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

# Catch2 v3, the amalgamated pair
add_library(catch2 STATIC third_party/catch2/catch_amalgamated.cpp)
target_include_directories(catch2 SYSTEM PUBLIC third_party/catch2)
include(CTest)
foreach(test math elementary rng kernels data forest chain model refits search preprocess summaries diagnostics)
  add_executable(test_${test} test_${test}.cpp)
  target_link_libraries(test_${test} PRIVATE core catch2)
  add_test(NAME ${test} COMMAND test_${test})
  # the OpenMP library is not instrumented, so what it does inside looks like races to ThreadSanitizer; races in the engine are
  # still found
  set_tests_properties(${test} PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")
endforeach()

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
set_tests_properties(c_interface PROPERTIES ENVIRONMENT "TSAN_OPTIONS=ignore_noninstrumented_modules=1")
find_package(Python3 COMPONENTS Interpreter)
if(Python3_FOUND AND NOT BART_SANITIZE)  # a sanitized library cannot be loaded by an ordinary Python
  add_test(NAME python COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_from_python.py $<TARGET_FILE:bart>)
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
