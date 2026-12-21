#!/usr/bin/env python3
"""The same seed must give the same result whatever the number of threads, the compiler and the platform:
  - random numbers come from bart_rng.h only. <random>, std::shuffle and rand() are banned, as their algorithms differ
    between implementations; std::random_device, as it cannot be seeded;
  - nothing may depend on the number of the thread;
  - no OpenMP reduction, atomic or critical section, and no std::atomic on a floating-point number, since the order of
    the additions would depend on the threads;
  - no exp, log, pow and the like of the C library, whose last bits differ between platforms and processors: bart_elementary.h has the engine's own;
  - no two random draws in one expression where C++ does not fix their order (the operands of + or *, the arguments of one call): compilers
    evaluate them in different orders (MSVC drew the uniform of Rng::ln_gamma before its gamma, GCC and Clang after), so the draws would
    come in another order. Statements are cut where the order is fixed (at ;, at commas outside parentheses, which separate declarators or
    are the comma operator, and between the branches of ?:, of which only one runs); a draw is a call of a method of bart::Rng or a call that
    is given the generator (rng, rng_);
  - no -ffast-math and no pragma that lets the compiler reorder sums;
  - no fused multiply-adds that the code does not ask for: bart_core.h, which every source includes first, must keep the pragmas that turn
    contraction off (GCC contracts a * b + c by default under -std=gnu++NN, R's dialect, where the processor has FMA; clang within an
    expression in every dialect; -ffp-contract=off itself cannot be in Makevars, as R CMD check calls it non-portable), and neither
    configure nor the CMake files of the engine may turn it on."""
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
# two random draws in one unsequenced expression. A method of bart::Rng called on an object (rng.uniform(), rng_->gaussian()), called bare
# only inside bart_rng.* (its own members: uniform(), std_gamma()), or a call given the generator (f(rng), g(x, rng_))
RNG_METHODS = r"(?:uniform|gaussian|exponential|std_gamma|ln_gamma|inverse_gamma|lower_truncated_gaussian|normal|shuffle)\s*\("
DRAW = re.compile(r"(?:\.|->)\s*" + RNG_METHODS + r"|[(,]\s*rng_?\s*[,)]")
DRAW_IN_RNG = re.compile(r"(?<![\w:.>])" + RNG_METHODS + r"|(?:\.|->)\s*" + RNG_METHODS + r"|\bengine_\s*\(")


def sequenced_pieces(statement):
    """The parts of a statement between which C++ fixes the order of evaluation, or of which only one is evaluated: cut at commas outside
    parentheses, brackets and braces (they separate declarators or are the comma operator), and at the ? and : of conditional expressions
    at any depth (the condition comes first, and only one branch runs)."""
    pieces, depth, start = [], 0, 0
    for i, c in enumerate(statement):
        if c in "([{":
            depth += 1
        elif c in ")]}":
            depth -= 1
        elif (c == "," and depth == 0) or c == "?" or (c == ":" and statement[i - 1:i] != ":" and statement[i + 1:i + 2] != ":"):
            pieces.append(statement[start:i])
            start = i + 1
    pieces.append(statement[start:])
    return pieces


for name in cpp.files():
    text = cpp.read(name)
    draw = DRAW_IN_RNG if name.startswith("bart_rng.") else DRAW
    # statements: cut at ; and at braces
    for m in re.finditer(r"[^;{}]+", text):
        for piece in sequenced_pieces(m.group(0)):
            if len(draw.findall(piece)) >= 2:
                offset = m.start() + m.group(0).find(piece)
                problems.append(f"bartMachine/src/{name}:{text.count(chr(10), 0, offset) + 1}: two random draws in one expression, in an order "
                                f"C++ leaves to the compiler: {' '.join(piece.split())}")

CONTRACT_ON = r"-ffp-contract=(fast|on)\b|-mfma\b"
configure = os.path.join(cpp.SRC, "..", "configure")
with open(configure, encoding="utf-8") as f:
    text = f.read()
for number, line in enumerate(text.splitlines(), 1):
    if re.search(r"fast-math|associative-math|-Ofast", line):
        problems.append(f"bartMachine/configure:{number}: {line.strip()}")
    if re.search(CONTRACT_ON, line):
        problems.append(f"bartMachine/configure:{number}: turns on fused multiply-adds: {line.strip()}")
with open(os.path.join(cpp.SRC, "bart_core.h"), encoding="utf-8") as f:
    core = f.read()
for pragma in (r"#\s*pragma\s+clang\s+fp\s+contract\s*\(\s*off\s*\)", r'#\s*pragma\s+GCC\s+optimize\s*\(\s*"fp-contract=off"\s*\)'):
    if not re.search(pragma, core):
        problems.append("bart_core.h: the pragma that turns off fused multiply-adds is missing (" + pragma.replace("\\s*", " ").replace("\\s+", " ").replace("\\", "") + ")")
# the CMake builds of the engine (absent in the copies that scripts/test_checks.py makes)
root = os.path.join(cpp.SRC, "..", "..")
for name in ("cpp_tests/CMakeLists.txt", "bindings/c/CMakeLists.txt"):
    path = os.path.join(root, name)
    if not os.path.exists(path):
        continue
    with open(path, encoding="utf-8") as f:
        for number, line in enumerate(f, 1):
            if re.search(CONTRACT_ON + r"|fast-math|associative-math|-Ofast", line):
                problems.append(f"{name}:{number}: lets the compiler reorder or fuse arithmetic: {line.strip()}")
sys.exit(cpp.report("check_thread_determinism", problems))
