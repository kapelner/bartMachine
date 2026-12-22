#!/usr/bin/env python3
"""Copies what is needed to compile the engine into a directory, for packages that ship their sources (sdist, crate, gem, npm):

    python3 bindings/vendor.py DEST [--check]

DEST gets src/ (the engine), cpp/ and c/ (the two interfaces), include/ (the used headers of Eigen and Boost, and xoshiro.h),
CMakeLists.txt (targets bart_cpp and bart), VERSION and LICENSES. --check compiles it afterwards. Nothing in DEST is edited by hand or committed.

Only the files that the compiler opens are copied: Eigen/Core (MPL 2.0), Boost.Random and what it includes (BSL 1.0), and
xoshiro.h, which its authors dedicated to the public domain. The rest of the R package dqrng is under the AGPL, so nothing else of it may be
copied: the mystdint.h that xoshiro.h includes is written here. The plot renderer's font (cpp/bart_font.h) is made from DejaVu Sans, whose
license (bindings/plot/LICENSE_DEJAVU) must be in every copy: it goes into LICENSES, and nothing is vendored without it. See LICENSES."""
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "bartMachine" / "src"
FONT_LICENSE = ROOT / "bindings" / "plot" / "LICENSE_DEJAVU"


def include_dirs():
    given = os.environ.get("BART_INCLUDE_DIRS")
    if given:
        return [Path(d) for d in given.split(";")]
    code = "cat(vapply(c('RcppEigen', 'BH', 'dqrng'), function(p) system.file('include', package = p), ''), sep = ';')"
    out = subprocess.run(["Rscript", "-e", code], capture_output=True, text=True, check=True).stdout
    dirs = [d for d in out.split(";") if d]
    if len(dirs) != 3:
        sys.exit("set BART_INCLUDE_DIRS=<dir of Eigen>;<dir of boost>;<dir of xoshiro.h>, or install the R packages RcppEigen, BH and dqrng")
    return [Path(d) for d in dirs]


def licenses():
    """The text of LICENSES"""
    mit = (ROOT / "LICENSE").read_text(encoding="utf-8") if (ROOT / "LICENSE").exists() else ""
    return LICENSES + mit + "\n" + "-" * 80 + "\nThe license of DejaVu Sans, for cpp/bart_font.h\n\n" + FONT_LICENSE.read_text(encoding="utf-8")


def check_font_license(dest):
    """Stops if DEST has a font whose license is not complete in its LICENSES, or in the font's own file"""
    def words(text):
        return " ".join(re.sub(r"^//", "", text, flags=re.M).split())

    wanted = words(FONT_LICENSE.read_text(encoding="utf-8"))
    if not all(part in wanted for part in ("Bitstream Vera Fonts Copyright", "Arev Fonts Copyright", "this permission notice shall")):
        sys.exit(f"{FONT_LICENSE} is not the license of DejaVu")
    for f in sorted(p for part in ("src", "cpp", "c") for p in (dest / part).glob("*") if p.is_file()):
        text = f.read_text(encoding="utf-8")
        if "font" in f.name.lower() or "Bitstream" in text:
            for name, where in ((f, text), (dest / "LICENSES", (dest / "LICENSES").read_text(encoding="utf-8"))):
                if wanted not in words(where):
                    sys.exit(f"{f} holds a font, but {name} lacks its license ({FONT_LICENSE})")


def main():
    args = [a for a in sys.argv[1:] if a != "--check"]
    if len(args) != 1:
        sys.exit(__doc__)
    dest = Path(args[0]).resolve()
    version = re.search(r"^Version: *(\S+)", (ROOT / "bartMachine" / "DESCRIPTION").read_text(), re.M).group(1)
    if dest.exists():
        if any(dest.iterdir()) and not (dest / "VERSION").exists():
            sys.exit(f"{dest} is not empty and was not made by this script")
        shutil.rmtree(dest)
    for part in ("src", "cpp", "c", "include"):
        (dest / part).mkdir(parents=True)
    sources = sorted(SRC.glob("bart_*.cpp"))
    for f in sources + sorted(SRC.glob("bart_*.h")):
        shutil.copy(f, dest / "src")
    for f in sorted((ROOT / "bindings" / "cpp").iterdir()):
        if f.suffix in (".hpp", ".cpp", ".h"):
            shutil.copy(f, dest / "cpp")
    for f in ("bart.h", "bart_c.cpp"):
        shutil.copy(ROOT / "bindings" / "c" / f, dest / "c")

    dirs = include_dirs()
    used = set()
    # every vector extension and platform has headers of its own, so whole directories of Eigen's core are taken, and Boost's platform files
    flags = [f"-I{d}" for d in dirs] + [f"-I{SRC}"]
    for f in sources:
        out = subprocess.run([os.environ.get("CXX", "g++"), "-std=c++17", "-M", *flags, str(f)], capture_output=True, text=True, check=True).stdout
        used.update(Path(p) for p in out.replace("\\\n", " ").split()[1:])
    for d in dirs:
        d = d.resolve()
        for f in used:
            f = f.resolve()
            if f.name == "mystdint.h":
                continue
            if d == dirs[2].resolve() and f.is_relative_to(d) and f.name != "xoshiro.h":
                sys.exit(f"{f} is a part of dqrng (AGPL) and must not be copied")
            if f.is_relative_to(d):
                to = dest / "include" / f.relative_to(d)
                to.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy(f, to)
    (dest / "include" / "mystdint.h").write_text("// for xoshiro.h\n#include <cstdint>\n")
    shutil.copytree(dirs[0] / "Eigen" / "src" / "Core", dest / "include" / "Eigen" / "src" / "Core", dirs_exist_ok=True)
    shutil.copytree(dirs[0] / "Eigen" / "src" / "misc", dest / "include" / "Eigen" / "src" / "misc", dirs_exist_ok=True)
    for part in ("config", "predef"):
        shutil.copytree(dirs[1] / "boost" / part, dest / "include" / "boost" / part, dirs_exist_ok=True)

    (dest / "VERSION").write_text(version + "\n")
    (dest / "CMakeLists.txt").write_text(CMAKE.replace("@VERSION@", version))
    (dest / "LICENSES").write_text(licenses(), encoding="utf-8")
    check_font_license(dest)
    n = sum(1 for f in dest.rglob("*") if f.is_file())
    size = sum(f.stat().st_size for f in dest.rglob("*") if f.is_file())
    print(f"engine {version}: {n} files, {size / 1e6:.1f} MB in {dest}")
    if "--check" in sys.argv:
        build = dest.parent / (dest.name + "-check")
        subprocess.run(["cmake", "-S", str(dest), "-B", str(build)], check=True, stdout=subprocess.DEVNULL)
        subprocess.run(["cmake", "--build", str(build)], check=True)


CMAKE = """# Made by bindings/vendor.py. Targets: bart_cpp (static, cpp/bart.hpp) and bart (shared, c/bart.h)
cmake_minimum_required(VERSION 3.18)
project(bart VERSION @VERSION@ LANGUAGES CXX)
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "" FORCE)
endif()
option(BART_OPENMP "Run chains in parallel with OpenMP" ON)
file(GLOB BART_SOURCES ${CMAKE_CURRENT_SOURCE_DIR}/src/bart_*.cpp)
file(GLOB BART_INTERFACE ${CMAKE_CURRENT_SOURCE_DIR}/cpp/*.cpp)
add_library(bart_cpp STATIC ${BART_SOURCES} ${BART_INTERFACE})
set_target_properties(bart_cpp PROPERTIES CXX_VISIBILITY_PRESET hidden)
target_include_directories(bart_cpp PUBLIC ${CMAKE_CURRENT_SOURCE_DIR}/cpp ${CMAKE_CURRENT_SOURCE_DIR}/src)
target_include_directories(bart_cpp SYSTEM PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/include)
if(BART_OPENMP)
  find_package(OpenMP)
  if(OpenMP_CXX_FOUND)
    target_link_libraries(bart_cpp PUBLIC OpenMP::OpenMP_CXX)
  endif()
endif()
add_library(bart SHARED ${CMAKE_CURRENT_SOURCE_DIR}/c/bart_c.cpp)
set_target_properties(bart PROPERTIES CXX_VISIBILITY_PRESET hidden)
target_compile_definitions(bart PRIVATE BART_BUILD BART_VERSION="${PROJECT_VERSION}")
target_include_directories(bart PUBLIC ${CMAKE_CURRENT_SOURCE_DIR}/c)
target_link_libraries(bart PRIVATE bart_cpp)
"""

LICENSES = """The engine of bartMachine (src/, cpp/, c/) is under the MIT license below. include/ holds parts of other projects, unchanged:

Eigen/            Eigen, Mozilla Public License 2.0, https://www.mozilla.org/MPL/2.0/ ; source: https://gitlab.com/libeigen/eigen
boost/            Boost, Boost Software License 1.0, https://www.boost.org/LICENSE_1_0.txt
xoshiro.h         by D. Blackman, S. Vigna and R. Stubner, dedicated to the public domain (CC0 1.0), as its header says
mystdint.h        of bartMachine

cpp/bart_font.h holds bitmaps of the printable ASCII glyphs of the font DejaVu Sans (Bitstream Vera license, (c) Bitstream and Tavmjong Bah),
which every library compiled from this engine contains. Its license, at the end of this file, must accompany them.

"""

if __name__ == "__main__":
    main()
