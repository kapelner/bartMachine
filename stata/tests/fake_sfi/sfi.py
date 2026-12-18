"""A stand-in for Stata's Python module `sfi`, for the tests of bartmachine_stata.py on a machine without Stata.

It was written from memory of Stata's documentation of the Stata Function Interface, not by looking at a real Stata, so it proves only that
bartmachine_stata.py is consistent with this reading of the documentation. Where the documentation leaves room (does Data.get() of one variable
give a flat list or a list of lists?), the fake can be switched (`_state.nested`) and the tests run both ways.

It holds one dataset as columns, with Stata's missing values (a double of at least 8.988e307 for numbers, "" for strings), value labels, local
macros, scalars and matrices, and records what SFIToolkit is asked to display and to run. It is strict where Stata is: a new variable needs a
valid name that is not taken, the number of values stored must be the number of observations selected, a matrix must exist with the right size
before it is filled, and it has as many names as rows or columns."""
import re

MISSING = 8.98846567431158e307  # Stata's `.`; .a to .z are larger
_NAME = re.compile(r"^[A-Za-z_][A-Za-z0-9_]{0,31}$")
_DEFAULT = object()


class _State:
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
        self.commands = []
        self.polls = 0
        self.nested = False  # Data.get() of one variable gives [[v], [v], ...] and not [v, v, ...]

    # ---- helpers of the tests, not part of sfi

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


_state = _State()


def _variable(var):
    if isinstance(var, int) and not isinstance(var, bool):
        names = list(_state.variables)
        if not 0 <= var < len(names):
            raise ValueError("variable index out of range")
        return names[var]
    if var not in _state.variables:
        raise ValueError(f"variable {var} not found")
    return var


def _selected(selectvar):
    if selectvar is None or selectvar == "":
        return list(range(_state.obs))
    values = _state.variables[_variable(selectvar)]
    return [i for i, v in enumerate(values) if v != 0]


class Data:
    @staticmethod
    def getObsTotal():
        return _state.obs

    @staticmethod
    def setObsTotal(nobs):
        if nobs < _state.obs:
            raise ValueError("the number of observations cannot be reduced")
        for name, values in _state.variables.items():
            fill = "" if values and isinstance(values[0], str) else MISSING
            values.extend([fill] * (nobs - _state.obs))
        _state.obs = nobs

    @staticmethod
    def getVarCount():
        return len(_state.variables)

    @staticmethod
    def getVarName(index):
        return list(_state.variables)[index]

    @staticmethod
    def getVarIndex(name):
        return list(_state.variables).index(_variable(name))

    @staticmethod
    def isVarTypeStr(var):
        values = _state.variables[_variable(var)]
        return bool(values) and isinstance(values[0], str)

    @staticmethod
    def addVarDouble(name):
        if not _NAME.match(name):
            raise ValueError(f"{name} invalid name")
        if name in _state.variables:
            raise ValueError(f"variable {name} already defined")
        _state.variables[name] = [MISSING] * _state.obs

    @staticmethod
    def addVarStr(name, length):
        if not _NAME.match(name):
            raise ValueError(f"{name} invalid name")
        if name in _state.variables:
            raise ValueError(f"variable {name} already defined")
        if not 1 <= length <= 2045:
            raise ValueError("invalid string length")
        _state.variables[name] = [""] * _state.obs

    @staticmethod
    def get(var=None, obs=None, selectvar=None, valuelabel=False, missingval=_DEFAULT):
        if valuelabel:
            raise NotImplementedError("the fake has no valuelabel=True")
        if obs is not None:
            raise NotImplementedError("the fake has no obs=")
        rows = _selected(selectvar)
        many = isinstance(var, (list, tuple))
        names = [_variable(v) for v in (var if many else [var])]
        columns = []
        for name in names:
            values = [_state.variables[name][i] for i in rows]
            if missingval is not _DEFAULT:
                values = [missingval if (not isinstance(v, str) and v >= MISSING) else v for v in values]
            columns.append(values)
        if many or _state.nested:
            return [list(row) for row in zip(*columns)]
        return columns[0]

    @staticmethod
    def store(var, obs, val, selectvar=None):
        if obs is not None:
            raise NotImplementedError("the fake has no obs=")
        name = _variable(var)
        rows = _selected(selectvar)
        values = list(val)
        if len(values) != len(rows):
            raise ValueError(f"{len(values)} values for {len(rows)} observations")
        column = _state.variables[name]
        is_str = Data.isVarTypeStr(name) or (not column) or all(isinstance(v, str) for v in column) and all(isinstance(v, str) for v in values)
        for i, v in zip(rows, values):
            if isinstance(v, str) != (isinstance(column[i], str)):
                raise TypeError(f"a {'string' if isinstance(v, str) else 'number'} cannot be stored in {name}")
            if not isinstance(v, str):
                v = float(v)
                if v != v:
                    raise ValueError("NaN stored: use sfi.Missing.getValue() (the fake is strict about this; a real Stata was not asked)")
            column[i] = v
        del is_str


class Missing:
    @staticmethod
    def getValue(val=None):
        return MISSING

    @staticmethod
    def isMissing(val):
        return val >= MISSING


class ValueLabel:
    @staticmethod
    def getVarValueLabel(var):
        return _state.var_labels.get(_variable(var), "")

    @staticmethod
    def getValueLabels(name):
        return dict(_state.value_labels[name])


class Macro:
    @staticmethod
    def getLocal(name):
        return _state.locals.get(name, "")

    @staticmethod
    def setLocal(name, value):
        if not isinstance(value, str):
            raise TypeError("the value of a macro is a string")
        if len(name) > 31:
            raise ValueError("the name of a local macro has at most 31 characters")
        _state.locals[name] = value


class Scalar:
    @staticmethod
    def getValue(name):
        return _state.scalars.get(name)

    @staticmethod
    def setValue(name, value):
        _state.scalars[name] = float(value)


class Matrix:
    @staticmethod
    def create(name, nrows, ncols, initialValue):
        if not _NAME.match(name):
            raise ValueError(f"{name} invalid name")
        if nrows < 1 or ncols < 1:
            raise ValueError("a matrix has at least one row and one column")
        _state.matrices[name] = {
            "values": [[float(initialValue)] * ncols for _ in range(nrows)],
            "rows": [f"r{i + 1}" for i in range(nrows)],
            "cols": [f"c{j + 1}" for j in range(ncols)],
        }

    @staticmethod
    def store(name, val):
        m = _state.matrices[name]
        rows = [list(r) for r in val]
        if len(rows) != len(m["values"]) or any(len(r) != len(m["values"][0]) for r in rows):
            raise ValueError("conformability error")
        for r in rows:
            for v in r:
                if v != v:
                    raise ValueError("NaN stored in a matrix: use sfi.Missing.getValue()")
        m["values"] = [[float(v) for v in r] for r in rows]

    @staticmethod
    def get(name):
        return [list(r) for r in _state.matrices[name]["values"]]

    @staticmethod
    def _names(name, names, which, count):
        names = list(names)
        if len(names) != count:
            raise ValueError("conformability error")
        for n in names:
            if not _NAME.match(n):
                raise ValueError(f"{n} invalid name")
        _state.matrices[name][which] = names

    @staticmethod
    def setRowNames(name, names):
        Matrix._names(name, names, "rows", len(_state.matrices[name]["values"]))

    @staticmethod
    def setColNames(name, names):
        Matrix._names(name, names, "cols", len(_state.matrices[name]["values"][0]))

    @staticmethod
    def getRowNames(name):
        return list(_state.matrices[name]["rows"])

    @staticmethod
    def getColNames(name):
        return list(_state.matrices[name]["cols"])


class SFIToolkit:
    @staticmethod
    def display(s):
        _state.displayed.append(s)

    @staticmethod
    def displayln(s):
        _state.displayed.append(s + "\n")

    @staticmethod
    def errprint(s):
        _state.errors.append(s)

    @staticmethod
    def errprintln(s):
        _state.errors.append(s + "\n")

    @staticmethod
    def stata(s, echo=False):
        _state.commands.append(s)

    @staticmethod
    def pollnow():
        _state.polls += 1
