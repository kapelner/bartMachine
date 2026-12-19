"""Checks of the ado files, the help files, the do-file and the package files, read as texts. They catch
slips (a file that is not listed, a macro that one side sets and the other does not read), not errors of Stata's syntax: see ../TESTED.md."""
import inspect
import re

import pytest

import bartmachine_stata
from conftest import STATA

VERSION = re.search(r"^Version:\s*(\S+)", (STATA.parent / "bartMachine" / "DESCRIPTION").read_text(), re.M).group(1) + "-beta"
ADOS = sorted(STATA.glob("*.ado"))
HELPS = sorted(STATA.glob("*.sthlp"))
ISSUES = "https://github.com/kapelner/bartMachine/issues"
FUNCTIONS = {name: f for name, f in vars(bartmachine_stata).items() if inspect.isfunction(f) and f.__module__ == "bartmachine_stata"}


def closure(function):
    """The source of a function of bartmachine_stata.py and of every function of the module that it calls, directly or not."""
    seen, todo, sources = set(), [function], []
    while todo:
        f = todo.pop()
        if f.__name__ in seen:
            continue
        seen.add(f.__name__)
        source = inspect.getsource(f)
        sources.append(source)
        for name in re.findall(r"(?<![.\w])([A-Za-z_]\w*)\(", source):
            if name in FUNCTIONS and name not in seen:
                todo.append(FUNCTIONS[name])
    return "\n".join(sources)


def test_there_are_ado_and_help_files():
    # besides the help file of every command, that of the vignette
    assert len(ADOS) == 19 and {p.stem for p in ADOS} | {"bartmachine_vignette"} == {p.stem for p in HELPS}
    assert (STATA / "bartmachine.ado").exists() and (STATA / "bartmachine_p.ado").exists()


def test_the_package_file_lists_every_file():
    lines = (STATA / "bartmachine.pkg").read_text().splitlines()
    listed = [line.split()[1] for line in lines if re.match(r"[fF] ", line)]
    assert len(listed) == len(set(listed))
    for name in listed:
        assert (STATA / name).is_file(), name
    installed = {p.name for pattern in ("*.ado", "*.sthlp", "*.py", "*.do") for p in STATA.glob(pattern)}
    assert set(listed) == installed
    assert lines[0].startswith("v 3")
    assert any(line.startswith("d ") and VERSION in line for line in lines)
    assert any("StataNow 19.5 MP" in line and "not yet tried" in line for line in lines)
    toc = (STATA / "stata.toc").read_text()
    assert toc.splitlines()[0].startswith("v 3") and re.search(r"^p bartmachine ", toc, re.M) and VERSION in toc
    assert "StataNow 19.5 MP" in toc and "not yet tried" in toc


def test_the_version_is_the_same_everywhere():
    # the engine's version (bartMachine/DESCRIPTION, which scripts/sync_version.py writes everywhere), as a beta
    assert bartmachine_stata.VERSION == VERSION
    for path in ADOS:
        assert path.read_text().startswith(f"*! version {VERSION} "), path.name
    assert f"## {VERSION}" in (STATA / "CHANGELOG.md").read_text()
    assert f"stata-v{VERSION}" in (STATA / "README.md").read_text()


@pytest.mark.parametrize("path", ADOS, ids=lambda p: p.name)
def test_ado_file(path):
    text = path.read_text()
    lines = text.splitlines()
    assert re.match(r"\*! version \d+\.\d+\.\d+\S*\s+\d{2}[a-z]{3}\d{4}\s+\S", lines[0])
    assert "BETA" in lines[1] and "StataNow 19.5 MP" in lines[1] and "not yet tried" in lines[1] and ISSUES in lines[2]
    programs = re.findall(r"^program define (\w+)", text, re.M)
    assert programs and programs[0] == path.stem
    assert len(programs) == len(re.findall(r"^end\s*$", text, re.M))
    assert sum(line.strip() == "version 16" for line in lines) == len(programs)
    assert "\t" not in text and "\r" not in text
    # braces are balanced, and a line that opens a block ends with the brace
    code = [re.sub(r'`"[^\n]*?"\'|"[^"\n]*"', '""', line) for line in lines if not line.lstrip().startswith("*")]
    assert sum(line.count("{") for line in code) == sum(line.count("}") for line in code)
    for line in code:
        if "{" in line:
            assert line.rstrip().endswith("{") and line.count("{") == 1, line
        if "}" in line:
            assert line.strip() == "}", line
    # macro quotes are balanced on every line
    for line in lines:
        assert line.count("`") == line.count("'"), line
    # the lines that call Python
    commands = re.findall(r'^\s*python: bartmachine_stata\.run\("(\w+)"\)$', text, re.M)
    assert commands, "the ado file does not call Python"
    for command in commands:
        assert command in bartmachine_stata.COMMANDS
    assert text.count("quietly findfile bartmachine_stata.py") == 1
    assert text.index("findfile bartmachine_stata.py") < text.index("python: import bartmachine_stata")
    if "program define LoadPython" in text:  # the loading in a subprogram, called before every run (bartmachine.ado: the fit and its replay)
        assert text.count("    LoadPython\n") == text.count("bartmachine_stata.run(")
    else:
        assert text.index("python: import bartmachine_stata") < text.index("bartmachine_stata.run(")
    assert 'python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))' in text
    assert text.count("bartmachine_stata.run(") == text.count('if "`bm_rc\'" != "0" {')


@pytest.mark.parametrize("path", ADOS, ids=lambda p: p.name)
def test_the_macros_of_an_ado_file_and_of_its_python_function_agree(path):
    text = path.read_text()
    sets = set()
    for words in re.findall(r"^\s*(?:local|tempname)\s+((?:bm_\w+\s*)+)", text, re.M):
        sets.update(words.split())
    uses = set(re.findall(r"`(bm_\w+)", text))
    read_in_ado = set(re.findall(r'getLocal\("(bm_\w+)"\)', text))
    reads, written = set(), set()
    for command in re.findall(r'bartmachine_stata\.run\("(\w+)"\)', text):
        source = closure(bartmachine_stata.COMMANDS[command]) + inspect.getsource(bartmachine_stata.run)
        reads.update(re.findall(r'_get\("(bm_\w+)"', source))
        written.update(re.findall(r'_set\("(bm_\w+)"', source))
        # every macro is read and set through _get and _set with its name written out
        assert not re.findall(r"(?<!def )\b_[gs]et\((?!\"bm_\w+\")", source), command
        assert "Macro.getLocal" not in source.replace("sfi.Macro.getLocal(name)", "") and "Macro.setLocal" not in source.replace("sfi.Macro.setLocal(name,", "")
    assert reads - sets == set(), f"Python reads macros that {path.name} does not set"
    assert sets - reads - read_in_ado - {"bm_rc"} == set(), f"{path.name} sets macros that Python does not read"
    assert written - uses == set(), f"Python sets macros that {path.name} does not use"
    assert uses - written - sets == set(), f"{path.name} uses macros that nobody sets"
    assert read_in_ado == {"bm_pyfile"} and "bm_rc" in sets and "bm_rc" in written


def test_every_command_of_the_module_has_an_ado_file():
    called = set()
    for path in ADOS:
        called.update(re.findall(r'bartmachine_stata\.run\("(\w+)"\)', path.read_text()))
    assert called == set(bartmachine_stata.COMMANDS)


def smcl_balanced(text):
    depth = 0
    for c in text:
        depth += c == "{"
        depth -= c == "}"
        if depth < 0:
            return False
    return depth == 0


@pytest.mark.parametrize("path", HELPS, ids=lambda p: p.name)
def test_help_file(path):
    text = path.read_text()
    lines = text.splitlines()
    assert lines[0] == "{smcl}"
    assert lines[1].startswith(f"{{* *! version {VERSION}")
    head = "\n".join(lines[:12])
    assert "StataNow 19.5 MP" in head and "not yet tried" in head and ISSUES in head
    for number, line in enumerate(lines, 1):
        assert smcl_balanced(line), f"{path.name}:{number}: {line}"
        assert "\t" not in line
    # only directives that this package uses and that were looked up, so that a misspelt one is noticed
    known = {
        "smcl", "*", "...", "pstd", "p_end", "err", "browse", "title", "p2colset", "p2col", "p2colreset", "hline", "cmd", "it", "bf", "help", "helpb",
        "p", "phang", "phang2", "synoptset", "synopthdr", "synoptline", "syntab", "synopt", "opt", "opth", "marker", "dlgtab", "depvar", "ifin",
        "newvar", "c", "vieweralsosee", "viewerjumpto",
    }
    for directive in re.findall(r"\{([a-z_0-9*.]+)", text):
        assert directive in known, directive
    # every help file that is linked exists; every command has the title of its file
    for target in re.findall(r"\{(?:help|helpb|manhelp|opt help) (bartmachine\w*)", text):
        assert (STATA / f"{target}.sthlp").exists(), target
    assert f"{{cmd:{path.stem}}}" in text or f"{{bf:{path.stem}}}" in text or f"{{cmd:predict}}" in text
    if path.stem != "bartmachine":
        assert "{help bartmachine}" in text or "{helpb bartmachine}" in text


def test_the_main_help_file_documents_everything():
    text = (STATA / "bartmachine.sthlp").read_text()
    for name, (_, kind) in bartmachine_stata.ENGINE_OPTIONS.items():
        assert re.search(r"\{opt(?:h)? %s[}(]" % name, text) or f"{{opt {name}}}" in text, f"option {name} is not in the help file"
    for path in ADOS:
        if path.stem not in ("bartmachine", "bartmachine_p"):
            assert f"{{helpb {path.stem}}}" in text, path.stem
    for title in ("Syntax", "Description", "Options", "Postestimation", "Examples", "Stored results", "Methods", "References", "How to cite"):
        assert f"{{title:{title}" in text, title
    assert "10.18637/jss.v070.i04" in text and "Kapelner" in text and "Bleich" in text
    for name in re.findall(r"ereturn (?:scalar|local|matrix) (\w+)", (STATA / "bartmachine.ado").read_text()):
        assert f"e({name})" in text, f"e({name}) is not in the help file"
    assert "e(sample)" in text and "e(N)" in text


@pytest.mark.parametrize("path", [p for p in ADOS if p.stem not in ("bartmachine", "bartmachine_p", "bartmachine_use")], ids=lambda p: p.name)
def test_help_files_document_the_stored_results_and_options(path):
    help_text = (STATA / f"{path.stem}.sthlp").read_text()
    for e, name in re.findall(r"\b(e?)return (?:scalar|local|matrix) (\w+)", path.read_text()):
        which = "e" if e else "r"
        assert f"{which}({name})" in help_text, f"{which}({name}) is not in {path.stem}.sthlp"
    # the options that the Python function of the command takes
    command = re.findall(r'bartmachine_stata\.run\("(\w+)"\)', path.read_text())[0]
    source = inspect.getsource(bartmachine_stata.COMMANDS[command])
    own = set(re.findall(r'"(\w+)": "(?:int|real|reals|ints|flag|word|words)"', source))
    for kind in re.findall(r'kinds = \(([^)]*)\)', source):
        own.update(re.findall(r'"(\w+)"', kind))
    for grid in re.findall(r'grids = \{([^}]*)\}', source):
        own.update(re.findall(r'"(\w+grid)"', grid))
    for name in own:
        assert re.search(r"\{opth? %s[}(]" % name, help_text) or f"{{opt {name}}}" in help_text, f"option {name} is not in {path.stem}.sthlp"


def test_the_do_file_uses_every_command():
    text = (STATA / "bartmachine_example.do").read_text()
    assert "StataNow 19.5 MP" in "".join(text.split("\n")[:12]) and "not yet tried" in "".join(text.split("\n")[:12])
    for path in ADOS:
        command = "predict" if path.stem == "bartmachine_p" else path.stem
        assert re.search(rf"^\s*(?:quietly )?{command}\b", text, re.M), command
    for kind in bartmachine_stata.GRAPH_KINDS:
        assert re.search(rf"^\s*bartmachine_graph {kind}\b", text, re.M), kind


@pytest.mark.parametrize("name", ["bartmachine_example.do", "bartmachine_vignette.do"])
def test_the_do_files_use_options_that_exist(name):
    text = (STATA / name).read_text()
    assert "StataNow 19.5 MP" in "".join(text.split("\n")[:12])
    # only options that exist
    for line in text.splitlines():
        line = line.strip()
        match = re.match(r"(?:quietly )?(bartmachine\w*)\b[^,]*,(.*)$", line)
        if not match or line.startswith("*"):
            continue
        ado = STATA / f"{match.group(1)}.ado"
        assert ado.exists(), line
        allowed = set(bartmachine_stata.ENGINE_OPTIONS) | set(bartmachine_stata.COMMON_OPTIONS)
        if re.match(r"(?:quietly )?bartmachine\s*,", line):  # the replay of bartmachine: its own options
            allowed |= set(re.findall(r"syntax \[, (\w+)\(", ado.read_text().lower()))
        else:
            command = re.findall(r'bartmachine_stata\.run\("(\w+)"\)', ado.read_text())[0]
            allowed |= set(re.findall(r'"(\w+)"', closure(bartmachine_stata.COMMANDS[command])))
        # a flag of the engine is turned off with no<name>
        allowed |= {"no" + name for name, (_, kind) in bartmachine_stata.ENGINE_OPTIONS.items() if kind == "flag"}
        # an option in a macro (`best') is checked where the macro is used up
        for option, _ in bartmachine_stata.split_options(re.sub(r"`[^`']*'", "", match.group(2))):
            assert option in allowed, line


def test_the_documents_are_honest_about_what_was_run():
    readme = (STATA / "README.md").read_text()
    assert "beta" in "\n".join(readme.splitlines()[:6]).lower() and ISSUES in "\n".join(readme.splitlines()[:6])
    assert "run_in_stata.py" in readme
    assert "net install bartmachine, from(" in readme and 'pip install "bartmachine==' in readme and "python query" in readme
    assert "bartmachine, setup" in readme
    tested = (STATA / "TESTED.md").read_text()
    for words in ("StataNow 19.5", "run_in_stata.py", "Break", "fake", "Stata 16"):
        assert words in tested, words
    assert (STATA / "LICENSE").read_text() == (STATA.parent / "LICENSE").read_text()
    assert "__pycache__" in (STATA / ".gitignore").read_text()


def test_the_defaults_that_the_help_files_state_are_those_of_the_python_package():
    """The help files name a few defaults of functions of the Python package (not of the engine's options, which they leave to the engine)."""
    import bartmachine

    def default(function, name):
        return inspect.signature(function).parameters[name].default

    select = (STATA / "bartmachine_select.sthlp").read_text()
    assert f"default of the Python package: {default(bartmachine.select_variables, 'num_replicates')}" in select
    assert f"models of permuted data; default {default(bartmachine.select_variables, 'num_permutations')}" in select
    assert f"trees of these models; default {default(bartmachine.select_variables, 'num_trees')}" in select
    assert f"level of the selection; default {default(bartmachine.select_variables, 'alpha')}" in select
    assert f"default of the Python package: {default(bartmachine.permutation_test, 'num_permutations')}" in (STATA / "bartmachine_permtest.sthlp").read_text()
    rmse = (STATA / "bartmachine_rmse.sthlp").read_text()
    assert "default of the Python package: " + " ".join(str(m) for m in default(bartmachine.rmse_by_num_trees, "tree_counts")) in rmse
    assert f"fits per number of trees; default {default(bartmachine.rmse_by_num_trees, 'num_replicates')}" in rmse
    assert f"is held out; default {default(bartmachine.rmse_by_num_trees, 'holdout_share')}" in rmse
    assert f"at random; default {default(bartmachine.cross_validate, 'num_folds')}" in (STATA / "bartmachine_cv.sthlp").read_text()
    main = (STATA / "bartmachine.sthlp").read_text()
    assert f"With engine {bartmachine.engine_version()} these are" in main
    stated = dict(re.findall(r"(\w+)\(([^()]*)\)", main.split("these are")[1].split("The list of the engine")[0]))
    engine = bartmachine.default_options()
    assert len(stated) == 15
    for name, value in stated.items():
        python, kind = bartmachine_stata.ENGINE_OPTIONS[name]
        if kind == "reals":
            assert [float(v) for v in value.split()] == list(engine[python])
        elif kind == "word":
            assert value == engine[python]
        else:
            assert float(value) == engine[python]
