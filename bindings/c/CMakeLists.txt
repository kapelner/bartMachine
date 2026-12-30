# The engine as ordinary libraries: bart_cpp (static, the C++ interface bindings/cpp/bart.hpp) and bart (shared, the C interface bart.h over it).
# By itself:
#   cmake -S bindings/c -B build && cmake --build build -j 4 && cmake --install build --prefix <where>
# cpp_tests/ includes this directory and gives its own build of the core.
cmake_minimum_required(VERSION 3.18)
# the version is that of the R package, from its DESCRIPTION; CMake runs again when that file changes
set(BART_DESCRIPTION ${CMAKE_CURRENT_SOURCE_DIR}/../../R/DESCRIPTION)
file(STRINGS ${BART_DESCRIPTION} BART_VERSION_LINE REGEX "^Version:")
if(NOT BART_VERSION_LINE MATCHES "^Version: *([0-9]+(\\.[0-9]+)*)")
  message(FATAL_ERROR "no version in ${BART_DESCRIPTION}")
endif()
project(bart VERSION ${CMAKE_MATCH_1} LANGUAGES CXX)
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${BART_DESCRIPTION})

if(NOT BART_CORE_TARGET)
  set(CMAKE_CXX_STANDARD 17)
  set(CMAKE_CXX_STANDARD_REQUIRED ON)
  if(NOT CMAKE_BUILD_TYPE)
    set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
  endif()
  include(${CMAKE_CURRENT_SOURCE_DIR}/../../cmake/BartHeaders.cmake)
  set(BART_SRC ${CMAKE_CURRENT_SOURCE_DIR}/../../R/src)
  find_package(OpenMP)
  file(GLOB CORE_SOURCES CONFIGURE_DEPENDS ${BART_SRC}/bart_*.cpp)
  add_library(core STATIC ${CORE_SOURCES})
  set_target_properties(core PROPERTIES POSITION_INDEPENDENT_CODE ON CXX_VISIBILITY_PRESET hidden)
  target_include_directories(core PUBLIC ${BART_SRC})
  target_include_directories(core SYSTEM PUBLIC ${BART_INCLUDE_DIRS})
  include(CheckCXXCompilerFlag)
  check_cxx_compiler_flag(-Wno-ignored-attributes HAS_IGNORED_ATTRIBUTES)
  if(HAS_IGNORED_ATTRIBUTES)
    target_compile_options(core PRIVATE -Wno-ignored-attributes)
  endif()
  if(OpenMP_CXX_FOUND)
    target_link_libraries(core PUBLIC OpenMP::OpenMP_CXX)
  endif()
  target_link_libraries(core PUBLIC ${CMAKE_DL_LIBS})  # dlopen: bart_gpu.cpp
  set(BART_CORE_TARGET core)
endif()

add_library(bart_cpp STATIC ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart.cpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_plot.cpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_wrapper_models.cpp
  ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_model_checks.cpp)
set_target_properties(bart_cpp PROPERTIES POSITION_INDEPENDENT_CODE ON CXX_VISIBILITY_PRESET hidden)
# the header needs bart_types.h but neither Eigen nor Boost
target_include_directories(bart_cpp PUBLIC $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/../cpp>
  $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/../../R/src>)
target_link_libraries(bart_cpp PRIVATE ${BART_CORE_TARGET})
# models built in the background (bart_build.hpp); -DBART_BACKGROUND=OFF where there are no threads
option(BART_BACKGROUND "Build models in the background, on threads" ON)
if(BART_BACKGROUND)
  set(THREADS_PREFER_PTHREAD_FLAG ON)
  find_package(Threads REQUIRED)
  target_link_libraries(bart_cpp PUBLIC Threads::Threads)
else()
  target_compile_definitions(bart_cpp PRIVATE BART_NO_BACKGROUND)
endif()

add_library(bart SHARED bart_c.cpp)
set_target_properties(bart PROPERTIES VERSION ${PROJECT_VERSION} SOVERSION ${PROJECT_VERSION_MAJOR} CXX_VISIBILITY_PRESET hidden
  PUBLIC_HEADER ${CMAKE_CURRENT_SOURCE_DIR}/bart.h)
target_compile_definitions(bart PRIVATE BART_BUILD BART_VERSION="${PROJECT_VERSION}")
target_include_directories(bart PUBLIC $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}> $<INSTALL_INTERFACE:include>)
target_link_libraries(bart PRIVATE bart_cpp)
include(GNUInstallDirs)
install(TARGETS bart LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR} RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
  ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR} PUBLIC_HEADER DESTINATION ${CMAKE_INSTALL_INCLUDEDIR})
# for C++: link bart_cpp and core (and OpenMP)
install(TARGETS bart_cpp ${BART_CORE_TARGET} ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR})
install(FILES ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_plot.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_wrapper_models.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_extended_models.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_build.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_model_checks.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_option_names.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../cpp/bart_ordinal_call.hpp ${CMAKE_CURRENT_SOURCE_DIR}/../../R/src/bart_types.h
  DESTINATION ${CMAKE_INSTALL_INCLUDEDIR})
# the licenses of bartMachine and of the code of others in the library
install(FILES ${CMAKE_CURRENT_SOURCE_DIR}/../LICENSES DESTINATION ${CMAKE_INSTALL_DOCDIR})
