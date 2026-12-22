#!/usr/bin/env python3
"""Tests of the static checks: each must pass on the sources and fail when a violation is added to a copy of them."""
import csv
import io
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
# check_parity.py: the manifest of the languages' names for R's functions. The root of the copy links to the sources; what a case changes is a file of its own.
root = os.path.abspath(os.environ.get("BARTMACHINE_ROOT", os.path.join(HERE, "..")))
MANIFEST, GUIDE, NAMESPACE = "bindings/parity.csv", "bindings/LANGUAGES.md", "bartMachine/NAMESPACE"


def original(path):
    with open(os.path.join(root, path), encoding="utf-8", newline="") as f:
        return f.read()


def parity(changed, *arguments):
    """The check of the sources with some files changed ({path: text}); with --write first, whose result is then checked"""
    with tempfile.TemporaryDirectory() as tmp:
        for name in os.listdir(root):
            if name not in ("bindings", "bartMachine", "ROADMAP.md", "javascript", "changes") and not name.startswith("."):
                os.symlink(os.path.join(root, name), os.path.join(tmp, name))
        shutil.copytree(os.path.join(root, "javascript", "lib"), os.path.join(tmp, "javascript", "lib"))
        shutil.copytree(os.path.join(root, "changes"), os.path.join(tmp, "changes"))
        for path in {MANIFEST, GUIDE, NAMESPACE, "ROADMAP.md", *changed}:
            os.makedirs(os.path.dirname(os.path.join(tmp, path)), exist_ok=True)
            with open(os.path.join(tmp, path), "w", encoding="utf-8", newline="") as f:
                f.write(changed.get(path) or original(path))
        command = [sys.executable, os.path.join(HERE, "check_parity.py")]
        env = {**os.environ, "BARTMACHINE_ROOT": tmp}
        if arguments:
            subprocess.run([*command, *arguments], env=env, capture_output=True, text=True)
        return subprocess.run(command, env=env, capture_output=True, text=True)


def with_cell(r_name, column, value, **more):
    """The manifest with a cell, or some, changed"""
    rows = list(csv.reader(io.StringIO(original(MANIFEST))))
    row = next(r for r in rows if r[0] == r_name)
    for name, v in {**({column: value} if column else {}), **more}.items():
        row[rows[0].index(name)] = v
    out = io.StringIO()
    csv.writer(out, lineterminator="\n").writerows(rows)
    return out.getvalue()


result = parity({})
if result.returncode:
    failures += 1
    print(f"check_parity.py fails on the sources:\n{result.stdout}{result.stderr}")
without_row = "".join(line for line in original(MANIFEST).splitlines(True) if not line.startswith("linearity_test,"))
item = "\n- [ ] **A gap**: `linearity_test` in\n      Ruby and Go.\n"
cases = [("a new export of R's", {NAMESPACE: original(NAMESPACE) + "export(a_new_function)\n"}, "no row for a_new_function"),
         ("a new method of R's", {NAMESPACE: original(NAMESPACE) + "S3method(plot,bartMachine)\n"}, "no row for plot.bartMachine"),
         ("a row taken away", {MANIFEST: without_row}, "no row for linearity_test"),
         ("a function R does not have", {MANIFEST: original(MANIFEST).replace("\nlinearity_test,", "\nlinearity_tests,", 1)}, "not an export"),
         ("an empty cell", {MANIFEST: with_cell("linearity_test", "go", "")}, "empty"),
         ("n/a without a reason", {MANIFEST: with_cell("linearity_test", "go", "n/a", reason="")}, "without a reason"),
         ("a missing cell without an item", {MANIFEST: with_cell("linearity_test", "ruby", "missing")}, "no open item"),
         ("a missing cell whose item names another language", {MANIFEST: with_cell("linearity_test", "java", "missing"), "ROADMAP.md": original("ROADMAP.md") + item}, "missing in Java"),
         ("a missing cell whose item is done", {MANIFEST: with_cell("linearity_test", "ruby", "missing"),
                                               "ROADMAP.md": original("ROADMAP.md") + item.replace("[ ]", "[x]")}, "missing in Ruby"),
         ("an edited table", {GUIDE: original(GUIDE).replace("`Bart.linearityTest`", "`Bart.linearTest`")}, "not what"),
         ("a table without its marks", {GUIDE: original(GUIDE).replace("<!-- end of names -->", "")}, "marks")]
for label, changed, expected in cases:
    result = parity(changed, *(["--write"] if MANIFEST in changed else []))
    if result.returncode == 0 or expected not in result.stdout:
        failures += 1
        print(f"check_parity.py misses {label}:\n{result.stdout}{result.stderr}")
# a name that no language has, and names that are in the sources but not public, each reported for its language
languages = next(csv.reader(io.StringIO(original(MANIFEST))))[2:-1]
hidden = {"python": "_is_frame", "csharp": "Native.Find", "erlang": "bcf_call", "swift": "BartModel.printFitMessages", "php": "Model::printFitMessages", "go": "int32Of"}
for names in ({language: "no_such_function" for language in languages}, hidden):
    result = parity({MANIFEST: with_cell("linearity_test", None, None, **names)}, "--write")
    for language, name in names.items():  # one line for each
        if f"has no public {name}\n" not in result.stdout or result.stdout.count("has no public") != len(names):
            failures += 1
            print(f"check_parity.py misses the name {name} of {language}:\n{result.stdout}{result.stderr}")
# words that are in the sources or the help, but are no option there (found by a review of the check); an option of another command's help
for name, where in (("the (option)", [g for g in languages if g != "stata"]), ("a (option)", ["swift", "java"]), ("R (option)", ["swift", "java"])):
    result = parity({MANIFEST: with_cell("linearity_test", None, None, **{g: name for g in where})}, "--write")
    if result.stdout.count(f"has no public {name}\n") != len(where):
        failures += 1
        print(f"check_parity.py takes {name} for an option:\n{result.stdout}{result.stderr}")
for name in ("predict, of", "bart_machine_causal, the", "get_projection_weights, observations", "predict, cate probrule", "bartmachine_graph, errors"):
    result = parity({MANIFEST: with_cell("linearity_test", "stata", name)}, "--write")
    if f"has no public {name}\n" not in result.stdout:
        failures += 1
        print(f"check_parity.py takes Stata's {name}:\n{result.stdout}{result.stderr}")
# a name of another kind of model than the row's
others = {"python": "CausalModel.tidy", "julia": "tidy(::BartWrapperModel)", "erlang": "tidy(wrapper)", "java": "WrapperModel.tidy", "go": "WrapperModel.Tidy", "ruby": "Model#tidy"}
for names in (others, {"julia": "tidy", "erlang": "tidy"}):
    result = parity({MANIFEST: with_cell("tidy.bartMachineCausal (bcf)", None, None, **names)}, "--write")
    if result.stdout.count("is not of the kind bcf") != len(names):
        failures += 1
        print(f"check_parity.py takes names of another kind of model:\n{result.stdout}{result.stderr}")
# declared in index.d.ts and not defined in the JavaScript
types = "javascript/lib/index.d.ts"
result = parity({types: original(types) + "\nexport function onlyDeclared(): void;\n", MANIFEST: with_cell("linearity_test", "javascript", "onlyDeclared")}, "--write")
if "has no public onlyDeclared" not in result.stdout:
    failures += 1
    print(f"check_parity.py takes a declaration without its definition:\n{result.stdout}{result.stderr}")
# a reason of one cell, and an item that waits in changes/
result = parity({MANIFEST: with_cell("linearity_test", "go", "n/a: a reason of its own", ruby="missing"),
                 "changes/x.md": "# x\n\n## FINISHED: y\n- [ ] `linearity_test` in Go.\n\n## ROADMAP\n" + item}, "--write")
if result.returncode:
    failures += 1
    print(f"check_parity.py refuses a reason in a cell or an item of changes/:\n{result.stdout}{result.stderr}")
result = parity({MANIFEST: with_cell("linearity_test", "ruby", "missing", go="missing"), "ROADMAP.md": original("ROADMAP.md") + item}, "--write")
if result.returncode:
    failures += 1
    print(f"check_parity.py complains about missing cells with their item:\n{result.stdout}{result.stderr}")
print("test_checks:", "FAILED" if failures else "ok")
sys.exit(1 if failures else 0)
