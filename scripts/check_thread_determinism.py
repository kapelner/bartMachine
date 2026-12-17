#!/usr/bin/env python3
"""The same seed must give the same result whatever the number of threads, the compiler and the platform:
  - random numbers come from bart_rng.h only. <random>, std::shuffle and rand() are banned, as their algorithms differ
    between implementations; std::random_device, as it cannot be seeded;
  - nothing may depend on the number of the thread;
  - no OpenMP reduction, atomic or critical section, and no std::atomic on a floating-point number, since the order of
    the additions would depend on the threads;
  - no exp, log, pow and the like of the C library, whose last bits differ between platforms and processors: bart_elementary.h has the engine's own;
  - no -ffast-math and no pragma that lets the compiler reorder sums."""
import os
import re
import sys
import cpp_source as cpp

problems = cpp.find([
    (r"#\s*include\s*<random>|\bstd::(mt19937|minstd|ranlux|knuth_b|default_random_engine|seed_seq|random_device|\w+_distribution\b)",
     "<random> differs between implementations"),
    (r"\bstd::(shuffle|random_shuffle|sample)\b", "std::shuffle differs between implementations"),
    (r"\b(s?rand|rand_r|drand48|random)\s*\(", "a C random number generator"),
    (r"\bomp_get_thread_num\b|\bthis_thread\b|\bpthread_self\b", "depends on the thread"),
    (r"#\s*pragma\s+omp\b.*\b(reduction|atomic|critical)\b", "an OpenMP reduction, atomic or critical section"),
    (r"\batomic<\s*(double|float|long double)\s*>", "an atomic floating-point number"),
    (r"\bstd::(exp2?|expm1|log(1p|2|10)?|pow|erfc?|[lt]gamma|cbrt|(a?(sin|cos|tan)h?|atan2))\s*\(", "a C library function whose last bits differ: use bart_elementary.h"),
    (r"fast-math|associative-math|fp\s+(reassociate|contract\s*\(\s*(on|fast))", "lets the compiler reorder arithmetic"),
], cpp.files())
configure = os.path.join(cpp.SRC, "..", "configure")
with open(configure, encoding="utf-8") as f:
    for number, line in enumerate(f, 1):
        if re.search(r"fast-math|associative-math|-Ofast", line):
            problems.append(f"bartMachine/configure:{number}: {line.strip()}")
sys.exit(cpp.report("check_thread_determinism", problems))
