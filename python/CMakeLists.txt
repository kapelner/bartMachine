cmake_minimum_required(VERSION 3.18)
project(bartmachine_python LANGUAGES CXX)

if(NOT EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/engine/CMakeLists.txt)
  message(FATAL_ERROR "The engine is missing. In a checkout of the repository, run: python3 bindings/vendor.py python/engine")
endif()
file(STRINGS engine/VERSION BART_ENGINE_VERSION LIMIT_COUNT 1)

find_package(Python REQUIRED COMPONENTS Interpreter Development.Module)
find_package(pybind11 CONFIG REQUIRED)
add_subdirectory(engine EXCLUDE_FROM_ALL)

pybind11_add_module(_core src/_core.cpp)
target_compile_features(_core PRIVATE cxx_std_17)
target_compile_definitions(_core PRIVATE BART_VERSION="${BART_ENGINE_VERSION}")
target_link_libraries(_core PRIVATE bart_cpp)
install(TARGETS _core LIBRARY DESTINATION bartmachine)
