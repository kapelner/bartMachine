"""A stand-in for Stata that drives the compiled plugin (stata/plugin), for tests on a machine without Stata.

It fills the table of functions that Stata hands to a plugin (ST_plugin of stplugin.h) with functions of Python over one dataset, and plays the part of
the helper _bartmachine_run.ado: what a test runs is the plugin that is shipped, not a model of it. It is strict where Stata is: a new variable
needs a valid name that is not taken, a matrix must exist with the right size before it is filled, and has as many names as rows or columns.

The plugin: the environment variable BARTMACHINE_PLUGIN, else build/stata/bartmachine.plugin of the repository, which is built if it is not there."""
import ctypes as c
import json
import os
import re
import subprocess
import tempfile
from pathlib import Path

STATA = Path(__file__).resolve().parent.parent
REPO = STATA.parent
MISSING = 8.98846567431158e307  # Stata's `.`; .a to .z are larger
_NAME = re.compile(r"^[A-Za-z_][A-Za-z0-9_]{0,31}$")


class StataError(Exception):
    """A command of the plugin that failed, with Stata's return code"""

    def __init__(self, rc, message):
        super().__init__(message)
        self.rc = rc


class State:
    """What Stata has: a dataset, value labels, the local macros of the ado file, matrices, and what was shown"""

    def __init__(self):
        self.reset()

    def reset(self):
        self.obs = 0
        self.variables = {}  # name -> list of float or str, in the order of the dataset
        self.var_labels = {}  # variable -> name of its value label
        self.value_labels = {}  # name of a value label -> {int: text}
        self.locals = {}
        self.scalars = {}
        self.matrices = {}  # name -> {"values": rows, "rows": names, "cols": names}
        self.displayed = []
        self.errors = []
        self.polls = 0
        self.break_at_poll = 0  # the Break key is pressed at this poll (0: never)

    def set_data(self, columns, labels=None):
        """columns: name -> list of numbers (None: missing) or of strings. labels: variable -> {value: text}."""
        self.variables = {}
        self.var_labels, self.value_labels = {}, {}
        lengths = {len(v) for v in columns.values()}
        assert len(lengths) <= 1, "columns of different lengths"
        self.obs = lengths.pop() if lengths else 0
        for name, values in columns.items():
            assert _NAME.match(name), name
            if any(isinstance(v, str) for v in values):
                self.variables[name] = ["" if v is None else v for v in values]
            else:
                self.variables[name] = [MISSING if v is None or v != v else float(v) for v in values]
        for name, mapping in (labels or {}).items():
            self.var_labels[name] = name + "_lbl"
            self.value_labels[name + "_lbl"] = dict(mapping)

    def column(self, name):
        """The values of a variable, with None for Stata's missing value."""
        return [None if (not isinstance(v, str) and v >= MISSING) else v for v in self.variables[name]]


state = State()


# ---- The table of functions

S, I, D, B = c.c_char_p, c.c_int, c.c_double, c.c_ubyte
P = c.POINTER(c.c_char)
PD = c.POINTER(c.c_double)
_NONE = c.c_void_p
_TYPES = {
    "IS": c.CFUNCTYPE(I, S), "IV": c.CFUNCTYPE(I), "ISS": c.CFUNCTYPE(I, S, S), "ISSI": c.CFUNCTYPE(I, S, P, I), "BD": c.CFUNCTYPE(B, D), "BI": c.CFUNCTYPE(B, I),
    "IIID": c.CFUNCTYPE(I, I, I, D), "ISIID": c.CFUNCTYPE(I, S, I, I, D), "IIIDp": c.CFUNCTYPE(I, I, I, PD), "IIIS": c.CFUNCTYPE(I, I, I, P),
    "III": c.CFUNCTYPE(I, I, I), "IIISI": c.CFUNCTYPE(I, I, I, P, I),
}
# the members of ST_plugin in their order: a name of _TYPES for those that the plugin may use, None for the others
_MEMBERS = [
    ("spoutsml", "IS"), ("spoutnosml", None), ("spoutflush", None), ("set_outputlevel", None), ("get_input", None), ("pollstd", "IV"), ("pollnow", "IV"),
    ("safereforms", None), ("safereforml", None), ("gettok", None), ("macresave", "ISS"), ("macuse", "ISSI"), ("scalaruse", None), ("scalarsave", None),
    ("matrixstore", None), ("matrixload", None), ("matrixinfo", None), ("matrixel", None), ("matsize", I), ("data", None), ("safedata", None), ("nobs", "IV"),
    ("nvar", "IV"), ("missval", D), ("ismissing", "BD"), ("stfindvar", None), ("isstr", "BI"), ("abvarfcn", None), ("stopflag", c.POINTER(I)), ("stround", None),
    ("stsqrt", None), ("stpow", None), ("stlog", None), ("stexp", None), ("strandom", None), ("store", None), ("safestore", "IIID"), ("sstore", None), ("selobs", None),
    ("nobs1", None), ("nobs2", None), ("nvars", "IV"), ("spouterr", "IS"), ("safematel", None), ("safematstore", "ISIID"), ("matel", None), ("matstore", None),
    ("safevdata", "IIIDp"), ("vdata", None), ("colsof", None), ("rowsof", None), ("scalsave", None), ("sdata", "IIIS"), ("major", c.c_int16), ("minor", c.c_int16),
    ("isstrl", "BI"), ("isbinary", None), ("sdatalen", "III"), ("strldata", "IIISI"),
]


class _Plugin(c.Structure):
    _fields_ = [(name, _TYPES[t] if isinstance(t, str) else _NONE if t is None else t) for name, t in _MEMBERS]


_stop = I(0)
_macros = {}  # the local macros of the program that calls the plugin
_given = []  # the names of the variables of the call


def _poll():
    state.polls += 1
    if state.break_at_poll and state.polls >= state.break_at_poll:
        _stop.value = 1
    return _stop.value


def _macro_save(name, value):
    name = name.decode()
    assert name.startswith("_") and len(name) <= 32, name
    _macros[name[1:]] = value.decode()
    return 0


def _macro_use(name, buffer, length):
    text = _macros.get(name.decode()[1:], "").encode()[:length]
    c.memmove(buffer, text + b"\0", len(text) + 1)
    return 0


def _values(j):
    return state.variables[_given[j - 1]]


def _number(j, i, out):
    v = _values(j)[i - 1]
    if isinstance(v, str):
        return 198
    out[0] = v
    return 0


def _text(j, i, out):
    data = _values(j)[i - 1].encode()
    assert len(data) <= 2045, "a longer string is a strL"
    c.memmove(out, data + b"\0", len(data) + 1)
    return 0


def _long_text(j, i, out, length):
    data = _values(j)[i - 1].encode()[: length - 1]
    c.memmove(out, data + b"\0", len(data) + 1)
    return len(data)


def _store(j, i, v):
    assert v == v and abs(v) != float("inf"), "Stata has no such number"
    column = _values(j)
    if not 1 <= i <= len(column) or isinstance(column[i - 1], str):
        return 198
    column[i - 1] = v
    return 0


def _matrix_store(name, i, j, v):
    m = state.matrices.get(name.decode())
    if m is None or not (1 <= i <= len(m["values"]) and 1 <= j <= len(m["values"][0])):
        return 503
    m["values"][i - 1][j - 1] = v
    return 0


def _shown(where):
    def show(text):
        where().append(text.decode())
        return 0

    return show


_functions = {
    "spoutsml": _shown(lambda: state.displayed), "spouterr": _shown(lambda: state.errors), "pollstd": _poll, "pollnow": _poll, "macresave": _macro_save,
    "macuse": _macro_use, "nobs": lambda: state.obs, "nvar": lambda: len(state.variables), "nvars": lambda: len(_given), "ismissing": lambda v: v >= MISSING,
    "isstr": lambda j: any(isinstance(v, str) for v in _values(j)), "isstrl": lambda j: any(isinstance(v, str) and len(v.encode()) > 2045 for v in _values(j)),
    "safestore": _store, "safematstore": _matrix_store, "safevdata": _number, "sdata": _text, "sdatalen": lambda j, i: len(_values(j)[i - 1].encode()),
    "strldata": _long_text,
}
_table = _Plugin()
_kept = {}  # so that the callbacks are not collected
for _name, _type in _MEMBERS:
    if isinstance(_type, str):
        _kept[_name] = _TYPES[_type](_functions[_name])
        setattr(_table, _name, _kept[_name])
_table.missval = MISSING
_table.stopflag = c.pointer(_stop)


def plugin_path():
    given = os.environ.get("BARTMACHINE_PLUGIN")
    if given:
        return Path(given)
    build = REPO / "build" / "stata"
    path = build / "bartmachine.plugin"
    if not path.exists():
        jobs = os.environ.get("CMAKE_BUILD_PARALLEL_LEVEL", "4")
        subprocess.run(["cmake", "-S", str(STATA / "plugin"), "-B", str(build)], check=True)
        subprocess.run(["cmake", "--build", str(build), "--target", "plugin", "--config", "Release", "--parallel", jobs], check=True)
    return path


_library = c.CDLL(str(plugin_path()))
_library.pginit(c.byref(_table))


def plugin_call(macros, variables, *args):
    """`plugin call _bartmachine_plugin variables, args` in a program with these local macros"""
    global _macros, _given
    _macros, _given = macros, list(variables)
    for v in _given:
        assert v in state.variables, v
    argv = (S * (len(args) + 1))(*[str(a).encode() for a in args], None)
    return _library.stata_call(len(args), argv)


# ---- What the ado files do

def _helper():
    """_bartmachine_run.ado. Returns 0 or the code with which it exits."""
    mine = {}

    def fail(rc, message):
        state.errors.append(message + "\n")
        return rc

    variables, made = [], 0
    try:
        while True:
            rc = plugin_call(mine, variables, "run")
            if rc:
                return rc
            if mine["bm_state"] != "need":
                break
            for v in mine["bm_new"].split():
                if v in state.variables:
                    return fail(110, f"variable {v} already defined")
            variables, passed = [], []
            for item in mine["bm_need"].split():
                v = item[2:]
                if v not in state.variables:
                    return fail(111, f"variable {v} not found")
                if item.startswith("v:"):
                    variables.append(v)
                    passed.append(item)
                elif v not in state.var_labels:  # decode fails without value labels
                    passed.append("x:" + v)
                else:
                    labels = {float(k): text for k, text in state.value_labels[state.var_labels[v]].items()}
                    made += 1
                    name = f"__00d{made}"
                    state.variables[name] = [labels.get(value, "") for value in state.variables[v]]
                    if not any(state.variables[name]):  # so that it stays a variable of strings here
                        state.variables[name] = [""] * state.obs
                    variables.append(name)
                    passed.append(item)
            mine["bm_passed"] = " ".join(passed)
    finally:
        for j in range(1, made + 1):
            state.variables.pop(f"__00d{j}", None)
    if mine["bm_state"] != "create":
        return 0
    for i in range(1, int(mine["bm_num_matrices"]) + 1):
        assert plugin_call(mine, [], "matrix", i) == 0
        rows, cols = int(mine["bm_rows"]), int(mine["bm_cols"])
        names = {"rows": mine["bm_rownames"].split(), "cols": mine["bm_colnames"].split()}
        assert rows >= 1 and cols >= 1 and _NAME.match(mine["bm_name"])
        assert len(names["rows"]) == rows and len(names["cols"]) == cols, "conformability error"
        assert all(_NAME.match(n) for n in names["rows"] + names["cols"])
        state.matrices[mine["bm_name"]] = {"values": [[MISSING] * cols for _ in range(rows)], **names}
        assert plugin_call(mine, [], "fill", i) == 0
    new = mine["bm_create"].split()
    if new:
        if int(mine["bm_num_obs"]):
            assert not state.variables
            state.obs = int(mine["bm_num_obs"])
        for v in new:
            if v in state.variables:
                return fail(110, f"variable {v} already defined")
            assert _NAME.match(v), v
            state.variables[v] = [MISSING] * state.obs
        assert plugin_call(mine, new, "store") == 0
    return 0


def run(command):
    """What an ado file does around its call: begin, the helper, finish. The local macros are state.locals."""
    _stop.value = 0
    assert plugin_call(state.locals, [], "version", VERSION) == 0
    assert plugin_call(state.locals, [], "begin", command) == 0
    rc = _helper()
    if rc:  # the helper failed, and with it the ado file
        state.locals["bm_rc"] = str(rc)
        return
    assert plugin_call(state.locals, [], "finish") == 0


def _call(command, **macros):
    kept, state.locals = state.locals, {"bm_" + name: value for name, value in macros.items()}
    errors = len(state.errors)
    try:
        run(command)
        out = {name[3:]: value for name, value in state.locals.items()}
    finally:
        state.locals = kept
    if out["rc"] != "0":
        raise StataError(int(out["rc"]), "".join(state.errors[errors:]).strip())
    return out


VERSION = re.match(r"\*! version (\S+)", (STATA / "_bartmachine_load.ado").read_text(encoding="utf-8")).group(1)
DESCRIPTION = json.loads(_call("describe")["description"])
ENGINE_OPTIONS = {name: tuple(option) for name, option in DESCRIPTION["engine_options"].items()}  # Stata's name -> (the engine's, kind)
COMMON_OPTIONS = DESCRIPTION["common_options"]
COMMANDS = set(DESCRIPTION["commands"])
GRAPH_KINDS = DESCRIPTION["graph_kinds"]


def model_names():
    return set(json.loads(_call("describe")["description"])["models"])


def model(name="bartmachine"):
    """The model of that name as the Python package reads its file"""
    import bartmachine

    with tempfile.TemporaryDirectory() as folder:
        path = Path(folder) / "model.bart"
        _call("save", model=name, file=str(path), options="")
        state.displayed.pop()
        return bartmachine.bart_machine_load(path)


def graph_data(count, **macros):
    """The empty dataset of bartmachine_graph.ado filled with the numbers of the figure, and the commands that draw it"""
    kept = (state.obs, state.variables, state.var_labels, state.value_labels)
    state.obs, state.variables, state.var_labels, state.value_labels = 0, {}, {}, {}
    try:
        _call("graph_data")
        commands = []
        for i in range(1, count + 1):
            mine = {}
            assert plugin_call(mine, [], "graph_command", i) == 0
            commands.append(mine["bm_command"])
        return {name: state.column(name) for name in state.variables}, commands
    finally:
        state.obs, state.variables, state.var_labels, state.value_labels = kept


def graph_commands(description, name="bartmachine", columns=1, stata="19.5"):
    out = _call("draw", options=json.dumps({"parts": description, "name": name, "columns": columns}), stata=stata)
    return graph_data(int(out["num_commands"]))


def split_options(text):
    """[(name, value or None)] of a text of options, for the static checks of the do-files"""
    out = []
    while text := text.strip(" ,"):
        name = re.match(r"\w+", text).group(0)
        text, value = text[len(name) :], None
        if text.startswith("("):
            depth = 0
            for i, ch in enumerate(text):
                depth += (ch == "(") - (ch == ")")
                if depth == 0:
                    value, text = text[1:i], text[i + 1 :]
                    break
        out.append((name, value))
    return out
