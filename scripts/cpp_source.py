"""Shared by the static checks: the package's C++ files with comments and string literals blanked (line numbers kept)."""
import os
import re

SRC = os.environ.get("BARTMACHINE_SRC") or os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "bartMachine", "src")
GENERATED = re.compile(r"^(RcppExports\.cpp|unity_\d+\.cpp|bartmachine_build_flags\.h)$")
# the files that may use R; every other one belongs to the R-free core
R_LAYER = {"rcpp_bart.cpp", "build_info.cpp"}


def files():
    return sorted(f for f in os.listdir(SRC) if re.search(r"\.(cpp|h)$", f) and not GENERATED.match(f))


def blank(text):
    """Replaces comments and the contents of string and character literals by spaces."""
    pattern = re.compile(r'//[^\n]*|/\*.*?\*/|"(?:\\.|[^"\\\n])*"|\'(?:\\.|[^\'\\\n])*\'', re.S)

    def spaces(m):
        s = m.group(0)
        if s[0] in "\"'":
            return s[0] + re.sub(r"[^\n]", " ", s[1:-1]) + s[0]
        return re.sub(r"[^\n]", " ", s)

    # an include keeps its file name
    return re.sub(r"(?m)^(?!\s*#\s*include).*(?:\n|$)", lambda m: m.group(0), pattern.sub(
        lambda m: m.group(0) if re.match(r"\s*#\s*include\s*$", text[text.rfind("\n", 0, m.start()) + 1:m.start()]) else spaces(m), text))


def read(name, raw=False):
    with open(os.path.join(SRC, name), encoding="utf-8") as f:
        text = f.read()
    return text if raw else blank(text)


def find(rules, names):
    """Reports every match of the rules [(regular expression, message)] as 'file:line: message'."""
    problems = []
    for name in names:
        for number, line in enumerate(read(name).split("\n"), 1):
            for regex, message in rules:
                if re.search(regex, line):
                    problems.append(f"bartMachine/src/{name}:{number}: {message}: {line.strip()}")
    return problems


def report(check, problems):
    for p in problems:
        print(p)
    print(f"{check}: {'FAILED' if problems else 'ok'}")
    return 1 if problems else 0
