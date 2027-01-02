"""Checks of the ado files, the help files, the do-file and the package files, read as texts. They catch
slips (a file that is not listed, a macro that one side sets and the other does not read), not errors of Stata's syntax: see ../TESTED.md."""
import csv
import re

import pytest

import host
from conftest import STATA

VERSION = re.search(r"^Version:\s*(\S+)", (STATA.parent / "R" / "DESCRIPTION").read_text(encoding="utf-8"), re.M).group(1) + "-beta"
ADOS = sorted(p for p in STATA.glob("*.ado") if not p.name.startswith("_"))  # the commands
HELPERS = sorted(STATA.glob("_*.ado"))  # _bartmachine_run
HELPS = sorted(STATA.glob("*.sthlp"))
# commands without a help file of their own, as Stata installs only so many files: MOST_FILES
SHARED_HELP = {"bart_machine_gpu_status": "set_bart_machine_gpu", "bart_machine_gpu_devices": "set_bart_machine_gpu",
               "get_error_density": "get_sigsqs", "get_linear_part": "bartmachine_draws", "get_cutpoints": "bartmachine_draws",
               "bart_machine_progress": "bart_machine", "bart_machine_watch": "bart_machine", "bart_machine_stop": "bart_machine", "bart_machine_wait": "bart_machine",
               "bart_machine_competing_risks": "bart_machine_survival", "bart_machine_recurrent": "bart_machine_survival",
               "bart_machine_hazard_ratio": "bart_machine_survival", "bart_machine_aft_survival": "bart_machine_survival",
               "bart_machine_load": "bart_machine_save", "bartmachine_drop": "bart_machine_save", "var_selection_by_permute_cv": "var_selection_by_permute",
               "node_prediction_training_data": "extract_raw_node_data", "get_projection_weights": "extract_raw_node_data",
               "get_var_props_over_chain": "get_var_counts_over_chain", "interaction_investigator": "investigate_var_importance",
               "plot_convergence_diagnostics": "bart_machine_convergence", "log_predictive_density": "check_calibration",
               "check_posterior_predictive": "check_calibration", "check_survival_predictions": "check_calibration", "check_causal_assumptions": "check_calibration",
               "check_systematic_error_regions": "check_calibration", "check_extrapolation": "check_calibration"}
# StataNow 19.5 installs at most 100 files of a package: more are refused with "package file too long", r(640). The files that count are the lines f and
# the plugin of the user's computer; the lines g of other computers, h and d do not. (Each measured with packages of 95 to 107 files, 2026-12-24.)
MOST_FILES = 100
# The lines f that bartmachine.pkg may have: MOST_FILES in all, with the plugin of the user's computer and the licenses that the release adds. It has 96: there is
# room for one more command with its help; the next needs a second package, or a file less
MOST_LISTED = 98
ISSUES = "https://github.com/kapelner/bartMachine/issues"
SOURCE = (STATA / "plugin" / "commands.cpp").read_text(encoding="utf-8")
CALLS = """    _bartmachine_run load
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
    name = {"fit": "fit_model", "fit_cv": "fit_model", "causal": "wrapper_fit", "survival": "wrapper_fit", "competing_risks": "wrapper_fit", "hurdle": "wrapper_fit", "count": "wrapper_fit",
            "check": "check_assumption", "progress": "build_progress", "watch": "build_watch", "stop": "build_stop", "wait": "build_wait"}.get(command, command)
    return re.search(rf"^void {name}\([^{{]*\) \{{\n(.*?)^\}}", SOURCE, re.M | re.S).group(1)


def options_of(command):
    """The options of its own that a command takes: those of its read_options()"""
    source = function_of(command)
    if command == "cv":
        source += '{"k_cvs", "reals"} {"q_cvs", "reals"} {"nu_cvs", "reals"} {"alpha_cvs", "reals"} {"num_trees_cvs", "ints"}'  # made from the names of the grid
    if command in ("fit", "fit_cv"):  # one function for the two, with the options of each in a branch
        first, rest = source.split("if (by_cv) {", 1)
        chosen, rest = rest.split("} else {", 1)
        source = first + (chosen if command == "fit_cv" else rest.split("}", 1)[0])
    kinds = {"causal": ("causal",), "hurdle": ("hurdle",), "count": ("count",), "survival": (), "competing_risks": ()}
    if command in kinds:  # one function for the five, with the options of each in a branch
        first, rest = source.split('if (kind == "causal") {', 1)
        causal, rest = rest.split('} else if (kind == "hurdle") {', 1)
        hurdle, rest = rest.split('} else if (kind == "count") {', 1)
        count, rest = rest.split("} else {", 1)
        source = first + (causal if command == "causal" else hurdle if command == "hurdle" else count if command == "count" else rest.split("}", 1)[0])
    options = set(re.findall(r'\{"(\w+)", "(?:int|real|reals|ints|flag|word|words)"\}', source)) | set(re.findall(r'own\["(\w+)"\]', source))
    return options - set(host.COMMON_OPTIONS)


def test_there_are_ado_and_help_files():
    # besides the help file of every command, the overview (help bartmachine) and that of the vignette
    assert len(ADOS) == 59 and len(HELPERS) == 1 and {p.stem for p in ADOS} - set(SHARED_HELP) | {"bartmachine", "bartmachine_vignette"} == {p.stem for p in HELPS}
    assert (STATA / "bart_machine.ado").exists() and (STATA / "bartmachine_p.ado").exists()
    assert all(len(p.stem) <= 32 for p in ADOS)  # Stata's limit


def test_the_names_are_rs():
    """A command has the name of R's function: the exports of the R package, but for the three that are too long for Stata and what Stata does otherwise"""
    with open(STATA.parent / "bindings" / "parity.csv", newline="", encoding="utf-8") as f:
        exports = {row["r"] for row in csv.DictReader(f) if row["kind"] == "export"}
    assert len(exports) > 40
    names = {p.stem for p in ADOS}
    own = {name for name in names if name.startswith("bartmachine_")}
    assert own == {"bartmachine_p", "bartmachine_curves", "bartmachine_records", "bartmachine_summary", "bartmachine_drop", "bartmachine_graph", "bartmachine_draws"}
    snake = {re.sub("bartMachine", "bart_machine_", name).lower().rstrip("_") for name in exports}
    shortened = {"check_assumption", "bart_machine_convergence", "node_prediction_training_data"}
    assert names - own - shortened <= snake, names - own - shortened - snake
    old = ["cv", "fit_cv", "select", "select_cv", "permtest", "linearity", "importance", "interactions", "rmse", "dummify", "errors", "pd", "nodes", "leaves", "weights",
           "convergence", "check", "save", "use", "causal", "survival", "competing_risks", "recurrent", "hurdle", "count", "bcf", "hazard_ratio"]
    assert not names & ({f"bartmachine_{name}" for name in old} | {"bartmachine"})
    texts = "".join(p.read_text(encoding="utf-8") for p in [*STATA.glob("*.ado"), *STATA.glob("*.sthlp"), *STATA.glob("*.do"), *STATA.glob("*.md"), STATA / "plugin" / "commands.cpp"])
    assert not re.findall(r"\bbartmachine_(?:%s)\b" % "|".join(old), texts)


def test_the_package_file_lists_every_file():
    lines = (STATA / "bartmachine.pkg").read_text(encoding="utf-8").splitlines()
    listed = [line.split()[1] for line in lines if re.match(r"[fF] ", line)]
    assert len(listed) == len(set(listed))
    for name in listed:
        assert (STATA / name).is_file(), name
    installed = {p.name for pattern in ("*.ado", "*.sthlp", "*.do") for p in STATA.glob(pattern)}
    assert set(listed) == installed
    assert len(listed) <= MOST_LISTED and MOST_LISTED + 2 <= MOST_FILES, (
        f"the package lists {len(listed)} files, and may list {MOST_LISTED}, as Stata's net install takes at most {MOST_FILES} (r(640)) with the plugin of the user's "
        "computer and bartmachine_licenses.sthlp, which scripts/place_stata_package.sh adds: let a new command share a help file (SHARED_HELP)")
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
    # the engine's version (R/DESCRIPTION, which scripts/sync_version.py writes everywhere), as a beta
    assert host.VERSION == VERSION and f'local wanted "{VERSION}"' in (STATA / "_bartmachine_run.ado").read_text(encoding="utf-8")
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
    if path in HELPERS:  # defines the plugin
        assert '\n    program _bartmachine_plugin, plugin using("bartmachine.plugin")\n' in text and "' plugin\n" in text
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
    for pairs in re.findall(r"pair<const char\*, const char\*> \w+\[\] = \{(\{.*?\})\};", SOURCE, re.S):  # a macro and the name of its result
        outputs.update(re.findall(r'\{"(\w+)", "\w+"\}', pairs))
    sets = set()
    for words in re.findall(r"^\s*(?:local|tempname)\s+((?:bm_\w+\s*)+)", text, re.M):
        sets.update(word[3:] for word in words.split())
    assert sets - inputs == set(), f"{path.name} sets macros that the plugin does not read"
    uses = {name[3:] for name in re.findall(r"`(bm_\w+)", text)}
    assert uses - outputs - sets == set(), f"{path.name} uses macros that nobody sets"
    # the matrices that its commands make have a name
    for command in commands_of(path):
        shared = {"permtest": ("test_by_permutation",), "linearity": ("test_by_permutation",), "fit_cv": ("cv_results",), "curves": ("curves_of",),
                  "errors": ("class_errors", "errors_of_probabilities")}
        source = function_of(command) + "".join(function_of(f) for f in shared.get(command, ()))
        assert {m for m in re.findall(r'add_matrix\("(\w+)"', source)} <= sets, command


def test_every_command_of_the_plugin_has_an_ado_file():
    called = {command for path in ADOS for command in commands_of(path)}
    assert called == host.COMMANDS - {"describe", "draw"}  # which are for the tests


STATAS_HELP = set()  # help files of Stata itself that ours link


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
    for target, marker in re.findall(r"\{(?:help|helpb|manhelp|opt help) (\w+)(?:##(\w+))?", text):
        assert (STATA / f"{target}.sthlp").exists() or target in STATAS_HELP, target
        assert not marker or f"{{marker {marker}}}" in (STATA / f"{target}.sthlp").read_text(encoding="utf-8"), (target, marker)
    assert f"{{cmd:{path.stem}}}" in text or f"{{bf:{path.stem}}}" in text or f"{{cmd:predict}}" in text
    if path.stem != "bartmachine":
        assert "{help bartmachine}" in text or "{helpb bartmachine}" in text


def test_the_main_help_file_documents_everything():
    overview = (STATA / "bartmachine.sthlp").read_text(encoding="utf-8")
    text = (STATA / "bart_machine.sthlp").read_text(encoding="utf-8")
    for name in host.ENGINE_OPTIONS:
        assert re.search(r"\{opt(?:h)? %s[}(]" % name, text) or f"{{opt {name}}}" in text, f"option {name} is not in the help file"
    for path in ADOS:
        if path.stem != "bartmachine_p":
            assert re.search(r"\{helpb %s\}" % path.stem if path.stem not in SHARED_HELP else r"\{helpb %s(##%s)?:%s\}" % (SHARED_HELP[path.stem], path.stem, path.stem), overview), path.stem
    assert "{cmd:bart_machine}" in overview.split("{title:Title}")[1].split("{title:")[0]  # the first section says what the command is called
    for title in ("Syntax", "Description", "Options", "Examples", "Stored results"):
        assert f"{{title:{title}" in text, title
    for title in ("Description", "Postestimation", "Examples", "Methods", "References", "How to cite"):
        assert f"{{title:{title}" in overview, title
    assert "10.18637/jss.v070.i04" in overview and "Kapelner" in overview and "Bleich" in overview
    for name in re.findall(r"ereturn (?:scalar|local|matrix) (\w+)", (STATA / "bart_machine.ado").read_text(encoding="utf-8")):
        assert f"e({name})" in text, f"e({name}) is not in the help file"
    assert "e(sample)" in text and "e(N)" in text


@pytest.mark.parametrize("path", [p for p in ADOS if p.stem not in ("bart_machine", "bartmachine_p", "bart_machine_load")], ids=lambda p: p.name)
def test_help_files_document_the_stored_results_and_options(path):
    file = SHARED_HELP.get(path.stem, path.stem)
    help_text = (STATA / f"{file}.sthlp").read_text(encoding="utf-8")
    for e, name in re.findall(r"\b(e?)return (?:scalar|local|matrix) (\w+)", path.read_text(encoding="utf-8")):
        which = "e" if e else "r"
        assert f"{which}({name})" in help_text, f"{which}({name}) is not in {file}.sthlp"
    assert f"{{cmd:{path.stem}}}" in help_text
    # the options that the command of the plugin takes
    own = options_of(commands_of(path)[0])
    for name in own:
        assert re.search(r"\{opth? %s[}(]" % name, help_text) or f"{{opt {name}}}" in help_text, f"option {name} is not in {file}.sthlp"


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
        assert text.count("bart_machine") > 20
    else:
        assert "StataNow 19.5 MP" in "".join(text.split("\n")[:12])
    # only options that exist
    found = set()
    for line in text.splitlines():
        line = line.strip()
        match = re.match(r"(?:quietly )?(\w+)\b[^,]*,(.*)$", line)
        if not match or line.startswith("*") or not ((STATA / f"{match.group(1)}.ado").exists() or match.group(1).startswith("bartmachine")):
            continue  # a command of Stata
        ado = STATA / f"{match.group(1)}.ado"
        assert ado.exists(), line
        found.add(ado.stem)
        allowed = set(host.ENGINE_OPTIONS) | set(host.COMMON_OPTIONS)
        if re.match(r"(?:quietly )?bart_machine\s*,", line):  # the replay of bart_machine: its own options
            allowed |= set(re.findall(r"syntax \[, (\w+)\(", ado.read_text(encoding="utf-8").lower()))
        else:
            allowed |= options_of(commands_of(ado)[0])
        # a flag of the engine is turned off with no<name>
        allowed |= {"no" + name for name, (_, kind) in host.ENGINE_OPTIONS.items() if kind == "flag"}
        # an option in a macro (`best') is checked where the macro is used up
        for option, _ in host.split_options(re.sub(r"`[^`']*'", "", match.group(2))):
            assert option in allowed, line
    assert len(found) > 10, "the lines of the commands were not found"


def test_the_documents_are_honest_about_what_was_run():
    readme = (STATA / "README.md").read_text(encoding="utf-8")
    assert "beta" in "\n".join(readme.splitlines()[:6]).lower() and ISSUES in "\n".join(readme.splitlines()[:6])
    assert "run_in_stata.py" in readme
    assert "net install bartmachine, from(" in readme and "pip install" not in readme
    assert "bart_machine_build_info" in readme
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
        names = {"select": "var_selection_by_permute", "select_cv": "var_selection_by_permute_cv", "permtest": "cov_importance_test", "linearity": "linearity_test",
                 "rmse": "rmse_by_num_trees", "cv": "k_fold_cv", "fit_cv": "bart_machine_cv"}
        file = SHARED_HELP.get(names[command], names[command])
        text = (STATA / f"{file}.sthlp").read_text(encoding="utf-8")
        return text if file == names[command] else text.split(f"{{marker {names[command]}}}")[1]

    assert f"{{opt num_replicates(#)}}}}models of the data; default {default('select', 'num_replicates')}{{" in stated("select")
    assert f"models of permuted data; default {default('select', 'num_permutations')}" in stated("select")
    assert f"trees of these models; default {default('select', 'num_trees')}" in stated("select")
    assert f"level of the selection; default {default('select', 'alpha')}" in stated("select")
    for command in ("permtest", "linearity"):
        assert f"number of permutations; default {default(command, 'num_permutations')}" in stated(command)
    counts = re.search(r'has\("num_trees"\) \?[^:]*: Numbers\{([^}]*)\}', SOURCE).group(1).replace(",", "")
    assert f"the numbers of trees; default {counts}" in stated("rmse")
    assert f"fits per number of trees; default {re.search(r'replicates_of.options, (.), 1', SOURCE).group(1)}" in stated("rmse")
    assert f"is held out; default {default('rmse', 'holdout_share')}" in stated("rmse")
    folds = re.search(r"^struct Folds \{.*?int count = (\d+);", SOURCE, re.M | re.S).group(1)
    for command in ("cv", "fit_cv", "select_cv"):
        assert f"at random; default {folds}" in stated(command)
    for option, words in {"num_replicates": "models of the data; default {}", "num_permutations": "models of permuted data; default {}", "num_trees": "trees of these models; default {}",
                          "alpha": "level of the selection; default {}", "num_trees_final": "predict the left-out observations; default {}"}.items():
        assert words.format(default("select_cv", option)) in stated("select_cv"), option
    main = (STATA / "bart_machine.sthlp").read_text(encoding="utf-8")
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
