#!/usr/bin/env python3
"""Tests of the static checks: each must pass on the sources and fail when a violation is added to a copy of them."""
import os
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
VIOLATIONS = {
    "check_core_no_rcpp.py": [("bart_chain.cpp", '#include <Rcpp.h>'), ("bart_math.cpp", 'void f() { Rcpp::stop("x"); }'),
                              ("bart_rng.h", "#include <dqrng_distribution.h>"), ("bart_data.h", "void f(SEXP x);")],
    "check_cpp_safety.py": [("bart_chain.cpp", "#pragma omp parallel for"), ("bart_data.cpp", "double* p = new double[3];"),
                            ("bart_math.cpp", "void f() { std::abort(); }"), ("bart_math.cpp", 'void f() { std::cout << 1; }'),
                            ("rcpp_bart.cpp", "void g() { bart::parallel_blocks(1, 1, [] { return [](int) { Rcpp::stop(\"no\"); }; }); }")],
    "check_thread_determinism.py": [("bart_rng.cpp", "#include <random>"), ("bart_chain.cpp", "std::shuffle(a, b, c);"),
                                    ("bart_math.cpp", "int t = omp_get_thread_num();"), ("bart_jobs.cpp", "std::atomic<double> total;"),
                                    ("bart_parallel.h", "#pragma omp parallel for reduction(+ : total)"),
                                    ("bart_chain.cpp", "double f(double x) { return std::exp(x); }"), ("bart_math.cpp", "double g(double x) { return std::pow(x, 2); }"),
                                    # two draws whose order C++ leaves to the compiler (the bug of Rng::ln_gamma under MSVC)
                                    ("bart_math.cpp", "double h(bart::Rng& r) { return r.uniform() + r.gaussian(); }"),
                                    ("bart_chain.cpp", "double k(bart::Rng& rng) { return f(g(rng), rng.uniform()); }"),
                                    ("bart_rng.cpp", "double bart::Rng::twice() { return uniform() * std_gamma(2); }")],
}
failures = 0


def run(check, src):
    return subprocess.run([sys.executable, os.path.join(HERE, check)], env={**os.environ, "BARTMACHINE_SRC": src},
                          capture_output=True, text=True)


source = os.path.join(HERE, "..", "bartMachine", "src")
for check, cases in VIOLATIONS.items():
    result = run(check, source)
    if result.returncode:
        failures += 1
        print(f"{check} fails on the sources:\n{result.stdout}")
    for name, line in cases:
        with tempfile.TemporaryDirectory() as tmp:
            copy = os.path.join(tmp, "pkg", "src")
            shutil.copytree(source, copy, ignore=shutil.ignore_patterns("*.o", "*.so"))
            shutil.copy(os.path.join(source, "..", "configure"), os.path.join(tmp, "pkg"))
            with open(os.path.join(copy, name), "a", encoding="utf-8") as f:
                f.write("\n" + line + "\n")
            result = run(check, copy)
            if result.returncode == 0 or name not in result.stdout:
                failures += 1
                print(f"{check} misses in {name}: {line}")
            # the same text in a comment is fine
            shutil.copy(os.path.join(source, name), os.path.join(copy, name))
            with open(os.path.join(copy, name), "a", encoding="utf-8") as f:
                f.write("\n// " + line + "\n")
            if not line.startswith("#") and run(check, copy).returncode:
                failures += 1
                print(f"{check} complains about a comment in {name}: {line}")
# check_thread_determinism.py: bart_core.h must keep the pragmas against contraction, and configure must not turn it on
for target, edit, label in (("src/bart_core.h", lambda t: t.replace('#pragma GCC optimize("fp-contract=off")', ""), "bart_core.h without the GCC pragma"),
                            ("src/bart_core.h", lambda t: t.replace("#pragma clang fp contract(off)", ""), "bart_core.h without the clang pragma"),
                            ("configure", lambda t: t + '\npkg_cxxflags="$pkg_cxxflags -ffp-contract=fast"\n', "configure with -ffp-contract=fast")):
    with tempfile.TemporaryDirectory() as tmp:
        copy = os.path.join(tmp, "pkg", "src")
        shutil.copytree(source, copy, ignore=shutil.ignore_patterns("*.o", "*.so"))
        shutil.copy(os.path.join(source, "..", "configure"), os.path.join(tmp, "pkg"))
        path = os.path.join(tmp, "pkg", target)
        with open(path, encoding="utf-8") as f:
            text = f.read()
        with open(path, "w", encoding="utf-8") as f:
            f.write(edit(text))
        result = run("check_thread_determinism.py", copy)
        if result.returncode == 0:
            failures += 1
            print(f"check_thread_determinism.py misses {label}")
# bindings/vendor.py: the font is not vendored without its complete license, and what ships a compiled library without LICENSES ships the license
sys.path.insert(0, os.path.join(HERE, "..", "bindings"))
import vendor  # noqa: E402
font = (vendor.ROOT / "bindings" / "cpp" / "bart_font.h").read_text(encoding="utf-8")
bare = font[font.index("#ifndef"):]
for header, text, should_fail, label in ((font, vendor.licenses(), False, "the font with its license"), (font, vendor.LICENSES, True, "LICENSES without it"),
                                         (font, vendor.licenses().split("Arev Fonts Copyright")[0], True, "LICENSES with a part of it"),
                                         (bare, vendor.licenses(), True, "a header without it")):
    with tempfile.TemporaryDirectory() as tmp:
        dest = vendor.Path(tmp)
        (dest / "cpp").mkdir()
        (dest / "cpp" / "bart_font.h").write_text(header, encoding="utf-8")
        (dest / "LICENSES").write_text(text, encoding="utf-8")
        try:
            vendor.check_font_license(dest)
            failed = False
        except SystemExit:
            failed = True
        if failed != should_fail:
            failures += 1
            print(f"vendor.py is wrong about {label}")
for name in ("java/pom.xml", "csharp/src/BartMachine/BartMachine.csproj", "julia/yggdrasil/build_tarballs.jl", "scripts/place_stata_package.sh",
             "bindings/c/CMakeLists.txt"):
    if vendor.FONT_LICENSE.name not in (vendor.ROOT / name).read_text(encoding="utf-8"):
        failures += 1
        print(f"{name} does not ship the font's license ({vendor.FONT_LICENSE.name})")
# check_r_reductions.py: a mean in R's result path is found, the same line with the marker is not
r_source = os.path.join(HERE, "..", "bartMachine", "R")
for line, should_fail in (("out$average = colMeans(draws)", True), ("out$average = colMeans(draws) #same bits: printed only", False),
                          ("# colMeans(draws) in a comment", False)):
    with tempfile.TemporaryDirectory() as tmp:
        copy = os.path.join(tmp, "R")
        shutil.copytree(r_source, copy)
        with open(os.path.join(copy, "bart_package_survival.R"), "a", encoding="utf-8") as f:
            f.write("\n" + line + "\n")
        result = subprocess.run([sys.executable, os.path.join(HERE, "check_r_reductions.py")], env={**os.environ, "BARTMACHINE_R": copy},
                                capture_output=True, text=True)
        if (result.returncode != 0) != should_fail:
            failures += 1
            print(f"check_r_reductions.py is wrong about: {line}")
print("test_checks:", "FAILED" if failures else "ok")
sys.exit(1 if failures else 0)
