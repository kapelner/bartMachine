#!/usr/bin/env python3
"""The core of the engine must not use R or Rcpp: every file of R/src but rcpp_bart.cpp and build_info.cpp. It is
then compiled without R by cpp_tests/ and can be bound to other languages. Also checks that every .cpp file includes
bart_core.h first (it defines NDEBUG before the standard library and Boost, whose failed asserts could otherwise end the R session) and that
xoshiro.h is the only header of dqrng in use, as the others are under the AGPL."""
import re
import sys
import cpp_source as cpp

core = [f for f in cpp.files() if f not in cpp.R_LAYER]
problems = cpp.find([
    (r"#\s*include\s*[<\"](Rcpp|RcppEigen|R|Rinternals|Rmath|R_ext|Rdefines)\b", "the core includes an R header"),
    (r"\bRcpp\b|\bSEXP\b|\bRf_\w+|\bR_(Check|Na|Pos|Neg|Fin|alloc|Cdollar|Print|Show)\w*|\bREprintf\b|\bRprintf\b|\bNA_(REAL|INTEGER|LOGICAL)\b"
     r"|\b(unif|norm|exp)_rand\s*\(", "the core uses R"),
], core)
problems += cpp.find([(r"#\s*include\s*[<\"](dqrng|pcg_|threefry|minimal_int_set|convert_seed|R_randgen)", "a header of dqrng that is under the AGPL")],
                     cpp.files())
for name in cpp.files():
    if name.endswith(".cpp"):
        first = re.search(r"#\s*include\s*[<\"]([^>\"]+)", cpp.read(name, raw=True))
        if first.group(1) != "bart_core.h":
            problems.append(f"R/src/{name}: bart_core.h must be the first include")
sys.exit(cpp.report("check_core_no_rcpp", problems))
