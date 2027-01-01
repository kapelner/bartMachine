#!/usr/bin/env python3
"""Rules that keep the engine from ending the R session or corrupting it:
  - OpenMP is used in bart_parallel.h only, whose loop catches every exception (one that leaves a parallel region ends the
    process). The functions given to parallel_blocks must not use R (R is not thread safe): no Rcpp, no SEXP, no printing.
  - No raw new, delete, malloc or free.
  - No exit, abort, or printing to stdout / stderr, which R CMD check forbids."""
import re
import sys
import cpp_source as cpp

names = cpp.files()
problems = cpp.find([(r"#\s*pragma\s+omp|\bomp_\w+\s*\(|#\s*include\s*<omp\.h>", "OpenMP outside bart_parallel.h")],
                    [f for f in names if f != "bart_parallel.h"])
problems += cpp.find([
    (r"\bnew\b(?!>)", "raw new"),  # not #include <new>
    (r"\bdelete\b(?!;)|\b(malloc|calloc|realloc|free)\s*\(", "raw memory management"),
    (r"\b(std::)?(exit|abort|terminate|_Exit|quick_exit)\s*\(", "ends the process"),
    (r"\bstd::(cout|cerr|clog|printf|puts)\b|\b(printf|fprintf|puts)\s*\(", "prints outside R's console"),
], names)

# the arguments of every call of parallel_blocks, up to the matching parenthesis
R_USE = re.compile(r"\bRcpp\b|\bSEXP\b|\bRf_|\bR_\w+\s*\(|\bcheck_interrupt\b|\bbetween_slices\b")
for name in names:
    text = cpp.read(name)
    for call in re.finditer(r"\bparallel_blocks\s*\(", text):
        depth, i = 1, call.end()
        while depth and i < len(text):
            depth += {"(": 1, ")": -1}.get(text[i], 0)
            i += 1
        for use in R_USE.finditer(text[call.end():i]):
            line = text.count("\n", 0, call.end() + use.start()) + 1
            problems.append(f"R/src/{name}:{line}: uses R in a parallel region: {use.group(0)}")
sys.exit(cpp.report("check_cpp_safety", problems))
