# Security policy

bartMachine is a statistics package: an R package whose engine is written in C++ (Rcpp, OpenMP) from version 2.0.0, and in
Java (rJava) before that. It does no networking and stores no credentials. It reads only the data and files that its caller
passes in. The realistic security surface is therefore:

- **memory safety in the C++ engine**: out-of-bounds access, use-after-free, or uninitialized reads reachable from
  user-supplied data, settings or model files;
- **model files**: `bart_machine_import()` reads a file written by `bart_machine_export()` (an RDS file) and passes its trees
  to the engine;
- **supply chain**: whether the published packages contain what the tagged source does.

## Supported versions

| Version | Supported |
|---|---|
| 2.x (C++ engine) | Yes |
| 1.4.x (Java engine, last release 1.4.5) | Critical fixes only, until 2.x is on CRAN |
| < 1.4 | No |

Fixes ship in the next patch release.

## Reporting a vulnerability

**Please don't open a public issue for a security problem.** Use GitHub's private vulnerability reporting for this
repository: <https://github.com/kapelner/bartMachine/security/advisories/new>. If that isn't available to you, email the
maintainer at the address in `bartMachine/DESCRIPTION`, with "bartMachine security" in the subject.

Please include:

- the version (`packageVersion("bartMachine")` and `bart_machine_build_info()`);
- a minimal reproducer: data, settings or a model file that triggers the fault;
- what you observed: a crash, a sanitizer report, or a wrong result.

A report with an AddressSanitizer, UndefinedBehaviorSanitizer or valgrind trace can be acted on directly. All three are already
part of CI (`cpp-checks.yaml`, for the engine on its own and for the R package), and `scripts/dev/run sanitize` reproduces them
locally.

You can expect an acknowledgement within a week. For a confirmed memory-safety bug, expect a fix and a note in the release's
NEWS.

## What is and isn't in scope

In scope:

- crashes or memory errors in `bartMachine/src/` or `bindings/` reachable through the public API, including from a damaged or
  crafted model file given to `bart_machine_import()`. The engine is meant to refuse such trees: this is tested and fuzzed
  (`cpp_tests/`);
- anything that ends the R session from R code that uses the package as documented;
- a published package that doesn't match the tagged source;
- a dependency that pulls in a known-vulnerable version.

Not in scope:

- **Statistical incorrectness** (wrong coverage, a biased estimate). That is a bug, and a serious one, but not a security issue.
  Report it as an issue.
- **Resource exhaustion from deliberately enormous inputs** (records, predictors, trees, iterations). The API doesn't try to
  bound these.
- **The risks of R's own `readRDS()`.** `bart_machine_import()` uses it, so only import model files from sources you trust, as
  with any RDS file.

## Verifying what you installed

Releases are tagged `v<version>` in this repository, published on [CRAN](https://CRAN.R-project.org/package=bartMachine), and
mirrored on [R-universe](https://kapelner.r-universe.dev/bartMachine). `bart_machine_build_info()` reports how the installed copy
was compiled. If you need to verify a package, build it from the tag.
