# The recipe of BinaryBuilder for the engine: it becomes B/bartmachine/build_tarballs.jl in https://github.com/JuliaPackaging/Yggdrasil, whose
# servers build the library for every platform and make the package bartmachine_jll of it.
#
# NOT RUN YET. Before the pull request: put the hash of the released commit in place of the zeros, and check the hash of the dqrng archive.
using BinaryBuilder, Pkg

name = "bartmachine"
version = v"2.3.0"

sources = [
    GitSource("https://github.com/kapelner/bartMachine.git", "0000000000000000000000000000000000000000"),
    # only xoshiro.h is used, which its authors dedicated to the public domain; the rest of dqrng is under the AGPL and is not copied
    ArchiveSource("https://cran.r-project.org/src/contrib/Archive/dqrng/dqrng_0.4.1.tar.gz",
                  "0000000000000000000000000000000000000000000000000000000000000000"),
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
    "-DBART_INCLUDE_DIRS=${includedir}/eigen3;${includedir};${WORKSPACE}/srcdir/xoshiro"
cmake --build build --parallel ${nproc} --target bart
install -Dvm 755 build/libbart.${dlext}* -t ${libdir}
install -Dvm 644 bartMachine/bindings/c/bart.h -t ${includedir}
install_license bartMachine/LICENSE
"""

# the C++ standard library is linked, so there is a build for each of its two string ABIs
platforms = expand_cxxstring_abis(supported_platforms())

products = [
    LibraryProduct("libbart", :libbart),
]

dependencies = [
    BuildDependency("Eigen_jll"),
    BuildDependency("boost_jll"),
    # OpenMP: GCC's library, and LLVM's where the compiler is clang
    Dependency(PackageSpec(name = "CompilerSupportLibraries_jll", uuid = "e66e0078-7015-5450-92f7-15fbd957f2ae"); platforms = filter(!Sys.isbsd, platforms)),
    Dependency(PackageSpec(name = "LLVMOpenMP_jll", uuid = "1d63c593-3942-5779-bab2-d838dc0a180e"); platforms = filter(Sys.isbsd, platforms)),
]

# C++17 needs GCC 8; Yggdrasil asks for the oldest compiler that works
build_tarballs(ARGS, name, version, sources, script, platforms, products, dependencies; julia_compat = "1.10", preferred_gcc_version = v"8")
