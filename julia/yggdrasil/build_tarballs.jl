# The recipe of BinaryBuilder for the engine: it becomes B/bartmachine/build_tarballs.jl in https://github.com/JuliaPackaging/Yggdrasil, whose
# servers build the library for every platform and make the package bartmachine_jll of it.
#
# Run with BinaryBuilder 0.6.6 on 2026-12-22 for x86_64-linux-gnu-cxx11, aarch64-apple-darwin and x86_64-w64-mingw32-cxx11 (README.md). Before the
# pull request: put the hash of the released commit below (now a commit of 2.3.0's development, whose engine still needs Eigen_jll; 2.4.0's does not);
# ready_releases.sh julia makes a copy that has it.
using BinaryBuilder, Pkg

name = "bartmachine"
version = v"2.4.0"

sources = [
    GitSource("https://github.com/kapelner/bartMachine.git", "4ab55c48713d932d0f9cc18e8640c1d465d2a8f8"),
    # dqrng 0.4.1, from CRAN's mirror on GitHub (CRAN moves a tarball to Archive/ at the next version, so neither of its URLs lasts). Only
    # xoshiro.h is used, which its authors dedicated to the public domain; the rest of dqrng is under the AGPL and is not copied
    GitSource("https://github.com/cran/dqrng.git", "f0c4a6e47712250375610caa3df50d3215588884"),
]

script = raw"""
cd ${WORKSPACE}/srcdir
mkdir xoshiro
cp dqrng/inst/include/xoshiro.h xoshiro/
printf '// for xoshiro.h\n#include <cstdint>\n' > xoshiro/mystdint.h

cmake -S bartMachine/bindings/c -B build \
    -DCMAKE_INSTALL_PREFIX=${prefix} \
    -DCMAKE_TOOLCHAIN_FILE=${CMAKE_TARGET_TOOLCHAIN} \
    -DCMAKE_BUILD_TYPE=Release \
    "-DBART_INCLUDE_DIRS=${includedir};${WORKSPACE}/srcdir/xoshiro"
cmake --build build --parallel ${nproc} --target bart
rm -f build/libbart.dll.a   # MinGW's import library, which the glob below would install beside the DLL
install -Dvm 755 build/libbart.${dlext}* -t ${libdir}
install -Dvm 644 bartMachine/bindings/c/bart.h -t ${includedir}
install_license bartMachine/LICENSE bartMachine/bindings/LICENSES   # the latter: with those of the code of others in the library
"""

# the C++ standard library is linked, so there is a build for each of its two string ABIs
platforms = expand_cxxstring_abis(supported_platforms())

products = [
    LibraryProduct("libbart", :libbart),
]

dependencies = [
    BuildDependency("boost_jll"),
    # OpenMP: GCC's library, and LLVM's where the compiler is clang
    Dependency(PackageSpec(name = "CompilerSupportLibraries_jll", uuid = "e66e0078-7015-5450-92f7-15fbd957f2ae"); platforms = filter(!Sys.isbsd, platforms)),
    Dependency(PackageSpec(name = "LLVMOpenMP_jll", uuid = "1d63c593-3942-5779-bab2-d838dc0a180e"); platforms = filter(Sys.isbsd, platforms)),
]

# C++17 needs GCC 8; Yggdrasil asks for the oldest compiler that works
build_tarballs(ARGS, name, version, sources, script, platforms, products, dependencies; julia_compat = "1.10", preferred_gcc_version = v"8")
