# Stata on Windows, and OpenMP in the Windows libraries

## FINISHED: 2.3.0, The other languages
- [x] **The Stata package runs in Stata for Windows** (StataNow/MP 19.5, 2026-12-26): all 13 tests of `stata/tests/stata_*.do` ran to their ends, 329 of 329 checks against `bindings/reference` passed, and the logs
      of the example, the recipes and the vignette are those of Linux. Without `run_in_stata.py`, which needs a Python on Windows (`stata/TESTED.md`, "Run in Stata for Windows").
- [x] **The Windows library of Java and C# (`native-libraries.yml`) and the Stata plugin have OpenMP again.** MSYS2 has libgomp in a package of its own now; without it CMake found no OpenMP and went on, so they
      ran on one thread, with the same results. The workflows install it, it is linked statically (CMake took `libgomp.dll.a`), and the builds with MinGW stop without OpenMP
      (`CMAKE_REQUIRE_FIND_PACKAGE_OpenMP`). On 67c906a2 `native-libraries`, `release-java`, `release-csharp` and `release-stata` pass. Stata's vignette on Windows took 2 minutes instead of 12.
      Not run: the test program of `gpu-libraries.yml`, changed the same way.

## ROADMAP
- Remove "Stata: run `stata/tests/run_in_stata.py` in Stata 19.5 on Windows" (2.3.0, "Releasing the other languages"): done here.
- New, 2.4.0: a build without OpenMP says "built in ... on 12 cores" though it uses one thread (seen in Stata for Windows; the macOS builds have no OpenMP either).
