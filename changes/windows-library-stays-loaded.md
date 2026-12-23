# The C library stays loaded on Windows

## NEWS: Other
* On Windows, a program that unloads the library right after a parallel computation, as PHP does at its end, no longer crashes.

## FINISHED: 2.3.0, The other languages
- [ ] **PHP crashed at its end on Windows** (languages.yml, run 51440510331 at a5c75b0, twice, after all 120 tests had passed). Likely cause: the threads of Microsoft's OpenMP still wait in a loop when PHP
      unloads `bart.dll`, and OpenMP's library with it; since 229a97d the last tests end with a parallel summary. `bart_c.cpp` now pins the library. To confirm: the job `php (windows-latest)`.
