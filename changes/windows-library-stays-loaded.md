# The C library stays loaded on Windows

## NEWS: Other
* On Windows, a program that unloads the library right after a parallel computation, as PHP does at its end, no longer crashes.

## FINISHED: 2.3.0, The other languages
- [x] **PHP crashed at its end on Windows** (languages.yml, run 51440510331 at a5c75b0: 2 of 2 times, after all 120 tests had passed). `bart_c.cpp` now keeps the library loaded until the program ends
      (`GetModuleHandleExW` with the pin flag). With it the job passed 3 of 3 times (branch php-windows-exit, run 51460987187), and so did every other language. The likely cause, without a stack trace: the
      threads of Microsoft's OpenMP still wait in a loop when PHP unloads `bart.dll`, and OpenMP's library with it; since 229a97d the last tests end with a parallel summary.
