"""Checks of the ado files, the help files, the do-file and the package files, read as texts. They catch
slips (a file that is not listed, a macro that one side sets and the other does not read), not errors of Stata's syntax: see ../TESTED.md."""
import re

import pytest

import host
from conftest import STATA

VERSION = re.search(r"^Version:\s*(\S+)", (STATA.parent / "bartMachine" / "DESCRIPTION").read_text(encoding="utf-8"), re.M).group(1) + "-beta"
ADOS = sorted(p for p in STATA.glob("*.ado") if not p.name.startswith("_"))  # the commands
HELPERS = sorted(STATA.glob("_*.ado"))  # _bartmachine_load, _bartmachine_plugin, _bartmachine_run
HELPS = sorted(STATA.glob("*.sthlp"))
ISSUES = "https://github.com/kapelner/bartMachine/issues"
SOURCE = (STATA / "plugin" / "commands.cpp").read_text(encoding="utf-8")
CALLS = """    _bartmachine_load
    plugin call _bartmachine_plugin, begin {command}
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {{
        exit `bm_rc'
    }}
"""


def commands_of(path):
    """The commands of the plugin that an ado file runs"""
    return re.findall(r"plugin call _bartmachine_plugin, begin (\w+)", path.read_text(encoding="utf-8"))


def function_of(command):
    """The source of the function of a command (commands.cpp)"""
    name = {"fit": "fit_model", "fit_cv": "fit_model", "causal": "wrapper_fit", "survival": "wrapper_fit", "competing_risks": "wrapper_fit", "hurdle": "wrapper_fit",
            "check": "check_assumption"}.get(command, command)
    return re.search(rf"^void {name}\([^{{]*\) \{{\n(.*?)^\}}", SOURCE, re.M | re.S).group(1)


def options_of(command):
    """The options of its own that a command takes: those of its read_options()"""
    source = function_of(command)
    if command == "cv":
        source += '{"kgrid", "reals"} {"qgrid", "reals"} {"nugrid", "reals"} {"alphagrid", "reals"} {"treesgrid", "ints"}'  # made from the names of the grid
    if command in ("fit", "fit_cv"):  # one function for the two, with the options of each in a branch
        first, rest = source.split("if (by_cv) {", 1)
        chosen, rest = rest.split("} else {", 1)
        source = first + (chosen if command == "fit_cv" else rest.split("}", 1)[0])
    kinds = {"causal": ("causal",), "hurdle": ("hurdle",), "survival": (), "competing_risks": ()}
    if command in kinds:  # one function for the four, with the options of each in a branch
        first, rest = source.split('if (kind == "causal") {', 1)
        causal, rest = rest.split('} else if (kind == "hurdle") {', 1)
        hurdle, rest = rest.split("} else {", 1)
        source = first + (causal if command == "causal" else hurdle if command == "hurdle" else rest.split("}", 1)[0])
    options = set(re.findall(r'\{"(\w+)", "(?:int|real|reals|ints|flag|word|words)"\}', source)) | set(re.findall(r'own\["(\w+)"\]', source))
    return options - set(host.COMMON_OPTIONS)


def test_there_are_ado_and_help_files():
    # besides the help file of every command, that of the vignette
    assert len(ADOS) == 34 and len(HELPERS) == 3 and {p.stem for p in ADOS} | {"bartmachine_vignette"} == {p.stem for p in HELPS}
    assert (STATA / "bartmachine.ado").exists() and (STATA / "bartmachine_p.ado").exists()


def test_the_package_file_lists_every_file():
    lines = (STATA / "bartmachine.pkg").read_text(encoding="utf-8").splitlines()
    listed = [line.split()[1] for line in lines if re.match(r"[fF] ", line)]
    assert len(listed) == len(set(listed))
    for name in listed:
        assert (STATA / name).is_file(), name
    installed = {p.name for pattern in ("*.ado", "*.sthlp", "*.do") for p in STATA.glob(pattern)}
    assert set(listed) == installed
    # a plugin for every platform of Stata, under one name on the user's computer, without which nothing is installed
    plugins = dict(re.findall(r"^g (\S+) (\S+) bartmachine\.plugin$", "\n".join(lines), re.M))
    assert set(plugins) == {"WIN64", "WIN64A", "LINUX64", "LINUX64P", "MACARM64", "OSX.ARM64", "MACINTEL64", "OSX.X8664"}
    assert set(plugins.values()) == {"bartmachine_win64.plugin", "bartmachine_linux64.plugin", "bartmachine_macarm64.plugin", "bartmachine_macintel64.plugin"}
    assert "h bartmachine.plugin" in lines
    assert lines[0].startswith("v 3")
    assert any(line.startswith("d ") and VERSION in line for line in lines)
    assert any("StataNow 19.5 MP" in line and "not yet tried" in line for line in lines)
    toc = (STATA / "stata.toc").read_text(encoding="utf-8")
    assert toc.splitlines()[0].startswith("v 3") and re.search(r"^p bartmachine ", toc, re.M) and VERSION in toc
    assert "StataNow 19.5 MP" in toc and "not yet tried" in toc


def test_the_version_is_the_same_everywhere():
    # the engine's version (bartMachine/DESCRIPTION, which scripts/sync_version.py writes everywhere), as a beta
    assert host.VERSION == VERSION and f'local wanted "{VERSION}"' in (STATA / "_bartmachine_load.ado").read_text(encoding="utf-8")
    for path in ADOS + HELPERS:
        assert path.read_text(encoding="utf-8").startswith(f"*! version {VERSION} "), path.name
    assert f"## {VERSION}" in (STATA / "CHANGELOG.md").read_text(encoding="utf-8")
    assert f"stata-v{VERSION}" in (STATA / "README.md").read_text(encoding="utf-8")


@pytest.mark.parametrize("path", ADOS + HELPERS, ids=lambda p: p.name)
def test_ado_file(path):
    text = path.read_text(encoding="utf-8")
    lines = text.splitlines()
    assert re.match(r"\*! version \d+\.\d+\.\d+\S*\s+\d{2}[a-z]{3}\d{4}\s+\S", lines[0])
    assert "BETA" in lines[1] and "StataNow 19.5 MP" in lines[1] and "not yet tried" in lines[1] and ISSUES in lines[2]
    programs = re.findall(r"^program define (\w+)", text, re.M)
    if path.stem == "_bartmachine_plugin":  # it defines the plugin and nothing else
        assert lines[-1] == 'program _bartmachine_plugin, plugin using("bartmachine.plugin")'
        return
    assert programs and programs[0] == path.stem
    assert len(programs) == len(re.findall(r"^end\s*$", text, re.M))
    assert sum(line.strip() == "version 14" for line in lines) == len(programs)
    assert not re.search(r"^\s*(python|frame|frames)\b", text, re.M), "needs a later Stata than 14"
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
    # the calls of the plugin
    if path in ADOS:
        assert commands_of(path), "the ado file does not call the plugin"
        for command in commands_of(path):
            assert command in host.COMMANDS
            calls = CALLS.format(command=command)
            if command == "setup":  # reports a failure and goes on
                continue
            assert calls in text or "".join(f"    {line}\n" for line in calls.splitlines()) in text, (path.name, command)


@pytest.mark.parametrize("path", ADOS, ids=lambda p: p.name)
def test_the_macros_of_an_ado_file_and_of_the_plugin_agree(path):
    text = path.read_text(encoding="utf-8")
    inputs = set(re.findall(r'"(\w+)"', re.search(r"INPUTS\[\] = \{(.*?)\};", (STATA / "plugin" / "host.cpp").read_text(encoding="utf-8"), re.S).group(1)))
    outputs = set(re.findall(r's\.set\("(\w+)"', SOURCE)) | set(re.findall(r'session\(\)\.set\("(\w+)"', SOURCE)) | {"rc", "command"}
    for names in re.findall(r"for \(const char\* \w+ : \{([^}]*)\}\) \{\n +s\.set\(", SOURCE):
        outputs.update(re.findall(r'"(\w+)"', names))
    sets = set()
    for words in re.findall(r"^\s*(?:local|tempname)\s+((?:bm_\w+\s*)+)", text, re.M):
        sets.update(word[3:] for word in words.split())
    assert sets - inputs == set(), f"{path.name} sets macros that the plugin does not read"
    uses = {name[3:] for name in re.findall(r"`(bm_\w+)", text)}
    assert uses - outputs - sets == set(), f"{path.name} uses macros that nobody sets"
    # the matrices that its commands make have a name
    for command in commands_of(path):
        shared = {"permtest": ("test_by_permutation",), "linearity": ("test_by_permutation",), "fit_cv": ("cv_results",)}
        source = function_of(command) + "".join(function_of(f) for f in shared.get(command, ()))
        assert {m for m in re.findall(r'add_matrix\("(\w+)"', source)} <= sets, command


def test_every_command_of_the_plugin_has_an_ado_file():
    called = {command for path in ADOS for command in commands_of(path)}
    assert called == host.COMMANDS - {"describe", "draw"}  # which are for the tests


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
    text = path.read_text(encoding="utf-8")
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
    text = (STATA / "bartmachine.sthlp").read_text(encoding="utf-8")
    for name in host.ENGINE_OPTIONS:
        assert re.search(r"\{opt(?:h)? %s[}(]" % name, text) or f"{{opt {name}}}" in text, f"option {name} is not in the help file"
    for path in ADOS:
        if path.stem not in ("bartmachine", "bartmachine_p"):
            assert f"{{helpb {path.stem}}}" in text, path.stem
    for title in ("Syntax", "Description", "Options", "Postestimation", "Examples", "Stored results", "Methods", "References", "How to cite"):
        assert f"{{title:{title}" in text, title
    assert "10.18637/jss.v070.i04" in text and "Kapelner" in text and "Bleich" in text
    for name in re.findall(r"ereturn (?:scalar|local|matrix) (\w+)", (STATA / "bartmachine.ado").read_text(encoding="utf-8")):
        assert f"e({name})" in text, f"e({name}) is not in the help file"
    assert "e(sample)" in text and "e(N)" in text


@pytest.mark.parametrize("path", [p for p in ADOS if p.stem not in ("bartmachine", "bartmachine_p", "bartmachine_use")], ids=lambda p: p.name)
def test_help_files_document_the_stored_results_and_options(path):
    help_text = (STATA / f"{path.stem}.sthlp").read_text(encoding="utf-8")
    for e, name in re.findall(r"\b(e?)return (?:scalar|local|matrix) (\w+)", path.read_text(encoding="utf-8")):
        which = "e" if e else "r"
        assert f"{which}({name})" in help_text, f"{which}({name}) is not in {path.stem}.sthlp"
    # the options that the command of the plugin takes
    own = options_of(commands_of(path)[0])
    for name in own:
        assert re.search(r"\{opth? %s[}(]" % name, help_text) or f"{{opt {name}}}" in help_text, f"option {name} is not in {path.stem}.sthlp"


def test_the_do_file_uses_every_command():
    text = (STATA / "bartmachine_example.do").read_text(encoding="utf-8")
    assert "StataNow 19.5 MP" in "".join(text.split("\n")[:12]) and "not yet tried" in "".join(text.split("\n")[:12])
    for path in ADOS:
        command = "predict" if path.stem == "bartmachine_p" else path.stem
        assert re.search(rf"^\s*(?:quietly )?{command}\b", text, re.M), command
    for kind in host.GRAPH_KINDS:
        assert re.search(rf"^\s*bartmachine_graph {kind}\b", text, re.M), kind


RECIPES = STATA.parent / "skills" / "bartmachine" / "references" / "recipes_stata.md"  # run by stata_recipes.do in real Stata


@pytest.mark.parametrize("path", [STATA / "bartmachine_example.do", STATA / "bartmachine_vignette.do", RECIPES], ids=lambda p: p.name)
def test_the_do_files_use_options_that_exist(path):
    text = path.read_text(encoding="utf-8")
    if path == RECIPES:
        text = re.sub(r"\s+//.*", "", "\n".join(re.findall(r"^```stata\n(.*?)^```", text, re.M | re.S)))
        assert text.count("bartmachine") > 20
    else:
        assert "StataNow 19.5 MP" in "".join(text.split("\n")[:12])
    # only options that exist
    for line in text.splitlines():
        line = line.strip()
        match = re.match(r"(?:quietly )?(bartmachine\w*)\b[^,]*,(.*)$", line)
        if not match or line.startswith("*"):
            continue
        ado = STATA / f"{match.group(1)}.ado"
        assert ado.exists(), line
        allowed = set(host.ENGINE_OPTIONS) | set(host.COMMON_OPTIONS)
        if re.match(r"(?:quietly )?bartmachine\s*,", line):  # the replay of bartmachine: its own options
            allowed |= set(re.findall(r"syntax \[, (\w+)\(", ado.read_text(encoding="utf-8").lower()))
        else:
            allowed |= options_of(commands_of(ado)[0])
        # a flag of the engine is turned off with no<name>
        allowed |= {"no" + name for name, (_, kind) in host.ENGINE_OPTIONS.items() if kind == "flag"}
        # an option in a macro (`best') is checked where the macro is used up
        for option, _ in host.split_options(re.sub(r"`[^`']*'", "", match.group(2))):
            assert option in allowed, line


def test_the_documents_are_honest_about_what_was_run():
    readme = (STATA / "README.md").read_text(encoding="utf-8")
    assert "beta" in "\n".join(readme.splitlines()[:6]).lower() and ISSUES in "\n".join(readme.splitlines()[:6])
    assert "run_in_stata.py" in readme
    assert "net install bartmachine, from(" in readme and "pip install" not in readme
    assert "bartmachine, setup" in readme
    tested = (STATA / "TESTED.md").read_text(encoding="utf-8")
    for words in ("StataNow 19.5", "run_in_stata.py", "Break", "host.py", "Stata 14"):
        assert words in tested, words
    assert (STATA / "LICENSE").read_text(encoding="utf-8") == (STATA.parent / "LICENSE").read_text(encoding="utf-8")
    assert "__pycache__" in (STATA / ".gitignore").read_text(encoding="utf-8")


def test_the_defaults_that_the_help_files_state_are_those_of_the_plugin():
    """The help files name a few defaults, which are the plugin's or the engine's"""
    import bartmachine

    def default(command, option):
        source = function_of(command) + (function_of("test_by_permutation") if command in ("permtest", "linearity") else "")
        return re.search(rf'(?:integer|number)\("{option}", ([\d.]+)\)', source).group(1)

    def stated(command):
        return (STATA / f"bartmachine_{command}.sthlp").read_text(encoding="utf-8")

    assert f"{{opt replicates(#)}}}}models of the data; default {default('select', 'replicates')}{{" in stated("select")
    assert f"models of permuted data; default {default('select', 'permutations')}" in stated("select")
    assert f"trees of these models; default {default('select', 'seltrees')}" in stated("select")
    assert f"level of the selection; default {default('select', 'selalpha')}" in stated("select")
    for command in ("permtest", "linearity"):
        assert f"number of permutations; default {default(command, 'permutations')}" in stated(command)
    counts = re.search(r'has\("treecounts"\) \?[^:]*: Numbers\{([^}]*)\}', SOURCE).group(1).replace(",", "")
    assert f"the numbers of trees; default {counts}" in stated("rmse")
    assert f"fits per number of trees; default {re.search(r'replicates_of.options, (.), 1', SOURCE).group(1)}" in stated("rmse")
    assert f"is held out; default {default('rmse', 'holdoutshare')}" in stated("rmse")
    folds = re.search(r"^struct Folds \{.*?int count = (\d+);", SOURCE, re.M | re.S).group(1)
    for command in ("cv", "fit_cv", "select_cv"):
        assert f"at random; default {folds}" in stated(command)
    for option, words in {"replicates": "models of the data; default {}", "permutations": "models of permuted data; default {}", "seltrees": "trees of these models; default {}",
                          "selalpha": "level of the selection; default {}", "finaltrees": "predict the left-out observations; default {}"}.items():
        assert words.format(default("select_cv", option)) in stated("select_cv"), option
    main = (STATA / "bartmachine.sthlp").read_text(encoding="utf-8")
    assert f"With engine {bartmachine.engine_version()} these are" in main
    values = dict(re.findall(r"(\w+)\(([^()]*)\)", main.split("these are")[1].split("The list of the engine")[0]))
    engine = bartmachine.default_options()
    assert len(values) == 15
    for name, value in values.items():
        python, kind = host.ENGINE_OPTIONS[name]
        if kind == "reals":
            assert [float(v) for v in value.split()] == list(engine[python])
        elif kind == "word":
            assert value == engine[python]
        else:
            assert float(value) == engine[python]
