# The Stata plugin: one file, with the engine and its C interface linked in. Needs neither Stata nor Python.
#   cmake -S stata/plugin -B build && cmake --build build --target plugin -j 4      makes build/bartmachine.plugin
# In the repository it builds bindings/c; -DBART_ENGINE=<folder made by bindings/vendor.py> takes that copy instead (as the release workflow does).
cmake_minimum_required(VERSION 3.18)
project(bartmachine_stata LANGUAGES C CXX)
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif()
set(BART_ENGINE ${CMAKE_CURRENT_SOURCE_DIR}/../../bindings/c CACHE PATH "bindings/c, or a folder made by bindings/vendor.py")
add_subdirectory(${BART_ENGINE} engine EXCLUDE_FROM_ALL)
if(EXISTS ${BART_ENGINE}/c/bart_c.cpp)
  set(BART_C_DIR ${BART_ENGINE}/c)
else()
  set(BART_C_DIR ${BART_ENGINE})
endif()
# the version of the package is in the first line of bartmachine.ado, where scripts/sync_version.py writes it
file(STRINGS ${CMAKE_CURRENT_SOURCE_DIR}/../bartmachine.ado FIRST_LINE LIMIT_COUNT 1)
string(REGEX MATCH "version ([^ ]+)" _ "${FIRST_LINE}")
set(PACKAGE_VERSION ${CMAKE_MATCH_1})
get_target_property(BART_DEFINITIONS bart COMPILE_DEFINITIONS)
list(REMOVE_ITEM BART_DEFINITIONS BART_BUILD)  # which would export the C interface from the plugin on Windows

add_library(plugin MODULE commands.cpp engine.cpp graphs.cpp host.cpp json.cpp stplugin.c ${BART_C_DIR}/bart_c.cpp)
target_include_directories(plugin PRIVATE ${BART_C_DIR})
target_compile_definitions(plugin PRIVATE ${BART_DEFINITIONS} BARTMACHINE_STATA_VERSION="${PACKAGE_VERSION}")
target_link_libraries(plugin PRIVATE bart_cpp)
set_target_properties(plugin PROPERTIES OUTPUT_NAME bartmachine PREFIX "" SUFFIX ".plugin" CXX_VISIBILITY_PRESET hidden)
# stplugin.h's SYSTEM: STWIN32 (the default), APPLEMAC, OPUNIX
if(APPLE)
  target_compile_definitions(plugin PRIVATE SYSTEM=APPLEMAC)
  target_link_options(plugin PRIVATE -Wl,-exported_symbols_list,${CMAKE_CURRENT_SOURCE_DIR}/exports.apple)
elseif(UNIX)
  target_compile_definitions(plugin PRIVATE SYSTEM=OPUNIX)
  # only Stata's two functions are visible, and the C++ runtime is linked in, so that nothing of Stata's own libraries is mixed with it
  target_link_options(plugin PRIVATE -Wl,--version-script=${CMAKE_CURRENT_SOURCE_DIR}/exports.map -static-libstdc++ -static-libgcc -Wl,--no-undefined)
  target_link_libraries(plugin PRIVATE ${CMAKE_DL_LIBS})
elseif(MINGW)
  target_link_options(plugin PRIVATE -static)
endif()
