#!/usr/bin/env python3
"""Copies what is needed to compile the engine into a directory, for packages that ship their sources (sdist, crate, gem, npm):

    python3 bindings/vendor.py DEST [--check]

DEST gets src/ (the engine), cpp/ and c/ (the two interfaces), include/ (the used headers of Eigen and Boost, and xoshiro.h),
CMakeLists.txt (targets bart_cpp and bart), VERSION and LICENSES. --check compiles it afterwards. Nothing in DEST is edited by hand or committed.

Only the files that the compiler opens are copied: Eigen/Core (MPL 2.0), Boost.Random and what it includes (BSL 1.0), and
xoshiro.h, which its authors dedicated to the public domain. The rest of the R package dqrng is under the AGPL, so nothing else of it may be
copied: the mystdint.h that xoshiro.h includes is written here.

LICENSES is a copy of bindings/LICENSES, the one file with the full texts of all the licenses, which every package ships, as source code or compiled.
check_licenses() stops if a copied file has a license that is not in it. A DEST beside a pyproject.toml also gets LICENSES_WHEELS, for the
libraries that the wheels carry."""
import hashlib
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "R" / "src"
FONT_LICENSE = ROOT / "bindings" / "plot" / "LICENSE_DEJAVU"
LICENSES = ROOT / "bindings" / "LICENSES"
LICENSES_WHEELS = ROOT / "bindings" / "LICENSES_WHEELS"
# the start of each section's title in LICENSES, and license_hash() of its text: a text changes only on purpose, here too
LICENSE_HASHES = {
    "fdlibm: the notice of Sun Microsystems": "d5c97f9ac39cdb9f",
    "incbeta by Lewis Van Winkle: zlib License": "00ea798ba0fae0e1",
    "Eigen: Mozilla Public License 2.0": "ddbad8f9ca559096",
    "Eigen, interfaces to Intel MKL": "e4db6649c4a4d6f8",
    "Eigen, interface to LAPACK": "194c00c78f601250",
    "Eigen, conversions in arch/Default/Half.h": "0ea370ebfa5f3384",
    "Eigen, arch/Default/BFloat16.h: Apache License 2.0": "c53a94202431a964",
    "Boost: Boost Software License 1.0": "a796d5730b603370",
    "DejaVu Sans, the font in cpp/bart_font.h": "311c66cbfd405fef",
    "Apache License 2.0": "0ffddef9e48f8a09",
    "LLVM's exceptions to the Apache License 2.0": "da3d4038196f6143",
    "LLVM's libc++, libc++abi, libunwind and compiler-rt: their older licenses": "1c485e746602dcc5",
    "MinGW-w64 runtime": "9d0b36786e6181ce",
    "GCC Runtime Library Exception 3.1": "5303f8f10d5f395d",
    "winpthreads": "90259f31ea04b2f9",
    "pybind11: BSD 3-clause": "2afba0ce475b7faa",
    "node-addon-api: MIT": "3ebe8ad61b8f5557",
    "node-gyp: MIT": "beed789f9350770b",
    "Emscripten: MIT or NCSA": "b00ff36f4684dec0",
    "musl: MIT": "2854653f3d621500",
}
LICENSE_HASHES_WHEELS = {
    "GCC Runtime Library Exception 3.1": "5303f8f10d5f395d",
    "GNU General Public License 3": "972a178adadacfbd",
}
# what a file of others says of its license, when it names one whose text is in LICENSES, or CC0 (the last), which asks for nothing
KNOWN_LICENSES = (
    "Mozilla Public License v. 2.0", "Boost Software License, Version 1.0", "Apache License, Version 2.0",
    "This notice may not be removed or altered from any source distribution",  # zlib License: incbeta
    "dedicated all copyright and related and neighboring rights to this software to the public domain",
)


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


def words(text):
    """The text without comment signs, line breaks and indentation"""
    return " ".join(re.sub(r"^[ \t]*(//+|/\*+|\*+/?|#+)", "", text, flags=re.M).split())


def license_hash(text):
    return hashlib.sha256(words(text).encode()).hexdigest()[:16]


def license_sections(text):
    """title -> text, for LICENSES and LICENSES_WHEELS"""
    parts = re.split(r"^={76}\n(.+)\n\(.+\)\n={76}\n", text, flags=re.M)
    return dict(zip(parts[1::2], parts[2::2]))


def check_license_file(text, wheels=False):
    """Stops if a text of LICENSES (or of LICENSES_WHEELS) is missing or not complete"""
    sections = license_sections(text)
    for start, wanted in (LICENSE_HASHES_WHEELS if wheels else LICENSE_HASHES).items():
        if [license_hash(s) for title, s in sections.items() if title.startswith(start)] != [wanted]:
            sys.exit(f"LICENSES: the text of \"{start}\" is missing or changed (LICENSE_HASHES in bindings/vendor.py)")
    if not wheels and words((ROOT / "LICENSE").read_text(encoding="utf-8")) not in words(text):
        sys.exit("LICENSES lacks the text of bartMachine's own LICENSE")


def check_licenses(dest):
    """Stops if DEST has a file whose license is not in full in its LICENSES, a file of others that does not say its license, or an incomplete LICENSES"""
    text = (dest / "LICENSES").read_text(encoding="utf-8")
    check_license_file(text)
    text = words(text)
    font = words(FONT_LICENSE.read_text(encoding="utf-8"))
    if not all(part in font for part in ("Bitstream Vera Fonts Copyright", "Arev Fonts Copyright", "this permission notice shall")):
        sys.exit(f"{FONT_LICENSE} is not the license of DejaVu")
    for f in sorted(p for part in ("src", "cpp", "c", "include") for p in (dest / part).rglob("*") if p.is_file()):
        name = f.relative_to(dest).as_posix()
        raw = f.read_text(encoding="utf-8", errors="replace")
        says = words(raw)
        if "font" in f.name.lower() or "Bitstream" in says:
            for where, there in ((name, says), ("LICENSES", text)):
                if font not in there:
                    sys.exit(f"{name} holds a font, but {where} lacks its license ({FONT_LICENSE})")
            continue
        if re.search(r"\b[AL]?GPL|General Public License", says) and name.startswith("include/"):
            sys.exit(f"{name} names the GPL: its license does not fit")
        known = any(sign in says for sign in KNOWN_LICENSES)
        # a license written out in the file (BSD, MIT and the like) must be in LICENSES word for word, with the lines that name its owners
        for notice in re.findall(r"(?:Redistribution and use in|Permission is hereby|Permission to use).*?(?:SUCH DAMAGE|DEALINGS IN THE SOFTWARE|this notice is preserved|$)", says):
            known = True
            if notice not in text:
                sys.exit(f"{name} has a license that is not in bindings/LICENSES: {notice[:80]}...")
            for line in raw.splitlines():
                if re.search(r"copyright (\(c\)|©|\d)", line, re.I) and "Mozilla" not in says and words(line) not in text:
                    sys.exit(f"{name}: bindings/LICENSES lacks the line \"{words(line)}\"")
        if known or name == "include/mystdint.h":
            continue
        if re.search(r"licen[cs]e|copyright|\(c\) ?\d|public domain|permission to", says, re.I):
            sys.exit(f"{name} has a license or an owner that bindings/vendor.py does not know: add it to bindings/LICENSES and KNOWN_LICENSES")
        # a few headers of Eigen say nothing: Eigen's license holds for them. A new project must say its license
        if name.startswith("include/") and not name.startswith("include/Eigen/"):
            sys.exit(f"{name} does not say its license")


def main():
    args = [a for a in sys.argv[1:] if a != "--check"]
    if len(args) != 1:
        sys.exit(__doc__)
    dest = Path(args[0]).resolve()
    version = re.search(r"^Version: *(\S+)", (ROOT / "R" / "DESCRIPTION").read_text(), re.M).group(1)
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
    shutil.copy(LICENSES, dest)
    check_licenses(dest)
    if (dest.parent / "pyproject.toml").exists():
        check_license_file(LICENSES_WHEELS.read_text(encoding="utf-8"), wheels=True)
        shutil.copy(LICENSES_WHEELS, dest)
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
target_link_libraries(bart_cpp PUBLIC ${CMAKE_DL_LIBS})
option(BART_BACKGROUND "Build models in the background, on threads" ON)
if(BART_BACKGROUND)
  set(THREADS_PREFER_PTHREAD_FLAG ON)
  find_package(Threads REQUIRED)
  target_link_libraries(bart_cpp PUBLIC Threads::Threads)
else()
  target_compile_definitions(bart_cpp PRIVATE BART_NO_BACKGROUND)
endif()
add_library(bart SHARED ${CMAKE_CURRENT_SOURCE_DIR}/c/bart_c.cpp)
set_target_properties(bart PROPERTIES CXX_VISIBILITY_PRESET hidden)
target_compile_definitions(bart PRIVATE BART_BUILD BART_VERSION="${PROJECT_VERSION}")
target_include_directories(bart PUBLIC ${CMAKE_CURRENT_SOURCE_DIR}/c)
target_link_libraries(bart PRIVATE bart_cpp)
"""

if __name__ == "__main__":
    main()
