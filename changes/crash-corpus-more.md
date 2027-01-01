# The crash corpus: wrong arguments, several models at once, interrupts, tuning, old files, sanitizers, other systems

## FINISHED: Tests
- [x] **The crash corpus looks for more** (`scripts/crash_corpus/suites/`, `.github/workflows/crash-corpus.yml`): every argument of every exported function with up to 48 wrong values; several models that predict in turn while
      their data change; builds that are stopped, and calls that are interrupted, at random times; `bartMachineCV()` with every search, loss and `*_cvs` argument; models that 1.4.5, 2.2.0 and 2.3.0 wrote; a part of all
      cases under AddressSanitizer and UndefinedBehaviorSanitizer; all cases on Windows and macOS, whose numbers must be those of Linux to the last bit.
- [x] **The analysis functions in the corpus of the other languages** (`scripts/crash_corpus/languages/README.md`): 23 functions in Python, compared with R's numbers; the other runners do not have them yet.
