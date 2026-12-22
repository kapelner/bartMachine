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
# bindings/vendor.py: nothing is vendored whose license is not in LICENSES in full
sys.path.insert(0, os.path.join(HERE, "..", "bindings"))
import vendor  # noqa: E402
licenses = vendor.LICENSES.read_text(encoding="utf-8")
font = (vendor.ROOT / "bindings" / "cpp" / "bart_font.h").read_text(encoding="utf-8")
bsd = licenses[licenses.index("Copyright (c) 2010, Intel Corp."):]
bsd = "/*\n" + bsd[:bsd.index("SUCH DAMAGE.") + 12] + "\n*/\n"
mpl = "// Copyright (C) 2030 A. Person\n// This Source Code Form is subject to the terms of the Mozilla\n// Public License v. 2.0. If a copy\n"
boost = "// Copyright A. Person 2030. Distributed under the Boost\n// Software License, Version 1.0. (See accompanying file\n"
for name, header, text, should_fail, label in (
        ("cpp/bart_font.h", font, licenses, False, "the font with its license"),
        ("cpp/bart_font.h", font, licenses.replace("Arev Fonts Copyright", ""), True, "LICENSES with a part of the font's"),
        ("cpp/bart_font.h", font[font.index("#ifndef"):], licenses, True, "a font's header without its license"),
        ("include/Eigen/a.h", mpl, licenses, False, "a header under the MPL"),
        ("include/Eigen/a.h", "#pragma once\n", licenses, False, "a header of Eigen that says nothing"),
        ("include/boost/a.hpp", boost, licenses, False, "a header under Boost's license"),
        ("include/boost/a.hpp", boost, licenses.replace("Permission is hereby granted, free of charge, to any person or organization", ""), True,
         "LICENSES with a part of Boost's"),
        ("include/Eigen/a.h", mpl, licenses.replace("3.2. Distribution of Executable Form", ""), True, "LICENSES with a part of the MPL"),
        ("include/Eigen/a.h", bsd, licenses, False, "a header with a BSD license that LICENSES has"),
        ("include/Eigen/a.h", bsd.replace("Intel Corporation", "Somebody"), licenses, True, "a header with another BSD license"),
        ("include/Eigen/a.h", bsd.replace("2010, Intel Corp.", "2030, Somebody"), licenses, True, "a BSD header of another owner"),
        ("include/new/a.h", "// Copyright 2030 Somebody. All rights reserved.\n", licenses, True, "a header with an unknown license"),
        ("include/new/a.h", "#pragma once\n", licenses, True, "a new project's header that says nothing"),
        ("include/new/a.h", mpl + "// or the GNU Lesser General Public License\n", licenses, True, "a header that names the GPL")):
    with tempfile.TemporaryDirectory() as tmp:
        dest = vendor.Path(tmp)
        (dest / name).parent.mkdir(parents=True)
        (dest / name).write_text(header, encoding="utf-8")
        (dest / "LICENSES").write_text(text, encoding="utf-8")
        try:
            vendor.check_licenses(dest)
            failed = False
        except SystemExit:
            failed = True
        if failed != should_fail:
            failures += 1
            print(f"vendor.py is wrong about {label}")
vendor.check_license_file(vendor.LICENSES_WHEELS.read_text(encoding="utf-8"), wheels=True)
# every package ships LICENSES: with the engine that vendor.py copies, or by itself beside a compiled library
for name, wanted in (("java/pom.xml", "<directory>../bindings</directory><targetPath>META-INF</targetPath><includes><include>LICENSES<"),
                     ("csharp/src/BartMachine/BartMachine.csproj", '"../../../bindings/LICENSES" Pack="true"'),
                     ("julia/yggdrasil/build_tarballs.jl", "install_license bartMachine/LICENSE bartMachine/bindings/LICENSES"),
                     ("scripts/place_stata_package.sh", "bindings/LICENSES"), ("bindings/c/CMakeLists.txt", "../LICENSES DESTINATION"),
                     ("python/pyproject.toml", '"engine/LICENSES*"'), ("javascript/package.json", '"engine"'),
                     ("mcp/javascript/scripts/vendor.mjs", '"engine/LICENSES"'), ("matlab/package_toolbox.m", "listed(fullfile(here, 'engine'), '*')"),
                     ("ruby/bartmachine.gemspec", "ext/bartmachine/engine/**/*"), ("rust/bartmachine-sys/Cargo.toml", '"/engine"'),
                     ("erlang/src/bartmachine.app.src", '"c_src/engine"')):
    if wanted not in (vendor.ROOT / name).read_text(encoding="utf-8"):
        failures += 1
        print(f"{name} no longer ships LICENSES (looked for {wanted})")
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
