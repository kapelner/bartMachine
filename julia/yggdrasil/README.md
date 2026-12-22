# The binaries

`build_tarballs.jl` is the recipe from which Yggdrasil builds the engine for every platform and makes the package `bartmachine_jll`. It was run on
2026-12-22 with BinaryBuilder 0.6.6 and Julia 1.13.5 for `x86_64-linux-gnu-cxx11`, `x86_64-linux-musl-cxx11`, `x86_64-w64-mingw32-cxx11` and
`aarch64-apple-darwin`: all four build, and the first library reproduces the 300 numbers of `bindings/reference/regression/predictions.csv` exactly
(`scripts/check_native_library.py`); the other platforms of `supported_platforms()` are left to Yggdrasil's servers. To run it again:

```sh
export JULIA_DEPOT_PATH=~/.cache/bartmachine-yggdrasil/depot BINARYBUILDER_AUTOMATIC_APPLE=true   # the latter accepts the terms of Apple's SDK
mkdir -p env && julia --project=env -e 'using Pkg; Pkg.add("BinaryBuilder")'
julia --project=env build_tarballs.jl --verbose x86_64-linux-gnu-cxx11
```

Until `bartmachine_jll` is registered, `../dev/bartmachine_jll` stands in for it: a package of that name and UUID that points to a library compiled on
this machine by `julia dev/build.jl` (or to `BARTMACHINE_LIBRARY`). `[sources]` in `../Project.toml` names it.

The UUID of a JLL package follows from its name. BinaryBuilder computes it so:

```julia
using SHA, UUIDs
function jll_uuid(name)   # name = "bartmachine_jll"
    namespace = UUID("cfb74b52-ec16-5bb7-a574-95d9e393895e")
    bytes = [reinterpret(UInt8, [namespace.value]); codeunits(name * "_jll")]   # "_jll" twice, for historical reasons
    u = reinterpret(UInt128, sha1(bytes)[1:16])[1]
    u &= 0xffffffffffff0fff3fffffffffffffff
    u |= 0x00000000000050008000000000000000
    return UUID(u)
end
```

This gives `83775a58-1f1d-513f-b197-d71354ab007a` for `Zlib_jll`, which is its UUID, and `3513d0db-115a-5979-9504-ad8b877d5bef` for
`bartmachine_jll`.
