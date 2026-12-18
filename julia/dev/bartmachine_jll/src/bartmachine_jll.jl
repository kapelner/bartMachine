"""
A stand-in for the package that BinaryBuilder makes from `yggdrasil/build_tarballs.jl`, with its name, UUID and the two names that
BartMachine uses. It has no binaries: it points to the library that `dev/build.jl` compiles on this machine.
"""
module bartmachine_jll

export libbart, libbart_path

const libbart_path = normpath(joinpath(@__DIR__, "..", "..", "lib", Sys.iswindows() ? "bart.dll" : Sys.isapple() ? "libbart.dylib" : "libbart.so"))
const libbart = libbart_path

is_available() = isfile(libbart_path)

end
