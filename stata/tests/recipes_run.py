"""Runs a do-file without Stata: python stata/tests/recipes_run.py FILE.do

There is no Stata on GitHub, so this script interprets the do-file and the package's own ado files (stata/*.ado) as Stata would, and the ado files call the compiled plugin
against the stand-in for Stata of host.py. It is how scripts/dev/run_recipes.sh runs the recipes of the Agent Skill (skills/bartmachine/references/recipes_stata.md) there; on a
machine with Stata, run_in_stata.py runs them in the real one (the test `recipes`).

It knows the part of Stata's language that the ado files and the recipes use, and stops at anything else, rather than passing over it. What is not Stata:
- random numbers (runiform() and the others) are NumPy's, so the data of the recipes are not those that Stata draws;
- graphs: the plugin computes them and gives the commands that draw them, which are counted and not run, as only Stata can draw;
- _bartmachine_run.ado is host.py's version of it, and what the commands of Stata itself show is in a plain form.

Exits with 1 at the first error, as a do-file stops there."""
import math
import re
import sys
import tempfile
import time
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
import host  # noqa: E402  (the stand-in for Stata)

MISSING = host.MISSING
RANDOM = np.random.default_rng(1)
ESAMPLE = "__esample"  # e(sample), a hidden variable of the dataset, so that it follows its rows
GRAPHS = ("twoway", "graph", "scatter", "histogram", "line")


class Exit(Exception):
    """exit # and errors of Stata, with the return code"""

    def __init__(self, rc, message=""):
        super().__init__(message)
        self.rc = rc


class Leave(Exception):
    """exit without a code: the end of a program"""


class Break(Exception):
    """continue, break"""


# ---- text

def closing(text, start):
    """The index after the macro that begins at text[start] == '`'"""
    i = start + 1
    while i < len(text):
        if text[i] == "`" and text[i + 1 : i + 2] != '"':
            i = closing(text, i)
        elif text[i] == "'":
            return i + 1
        else:
            i += 1
    raise Exit(132, f"too few quotes: {text}")


def strings(text):
    """The places (start, end) of the quoted strings of a line: "..." and `"..."' """
    found, i = [], 0
    while i < len(text):
        if text.startswith('`"', i):
            depth, j = 1, i + 2
            while j < len(text) and depth:
                if text.startswith('`"', j):
                    depth, j = depth + 1, j + 2
                elif text.startswith("\"'", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
            found.append((i, j))
            i = j
        elif text[i] == '"':
            j = text.find('"', i + 1)
            if j < 0:
                raise Exit(132, f"too few quotes: {text}")
            found.append((i, j + 1))
            i = j + 1
        else:
            i += 1
    return found


def unquote(text):
    text = text.strip()
    if text.startswith('`"') and text.endswith("\"'"):
        return text[2:-2]
    return text[1:-1] if len(text) > 1 and text[0] == text[-1] == '"' else text


def split_top(text, pattern):
    """Splits at the first match of pattern outside of quotes and parentheses: (before, the match or None, after)"""
    quoted = [False] * (len(text) + 1)
    for a, b in strings(text):
        quoted[a:b] = [True] * (b - a)
    depth = 0
    expression = re.compile(pattern)
    for i, ch in enumerate(text):
        if quoted[i]:
            continue
        if depth == 0:
            m = expression.match(text, i)
            if m:
                return text[:i], m, text[m.end() :]
        depth += (ch in "([") - (ch in ")]")
    return text, None, ""


def words_of(text):
    """The words of a text, a quoted string being one"""
    out, i, quotes = [], 0, dict(strings(text))
    while i < len(text):
        if text[i].isspace():
            i += 1
            continue
        j = i
        while j < len(text) and not text[j].isspace():
            j = quotes[j] if j in quotes else j + 1
        out.append(text[i:j])
        i = j
    return out


def lines_of(text):
    """The logical lines of a file: without comments, with /// joined"""
    out, pending = [], ""
    for line in text.split("\n"):
        if not pending and line.lstrip().startswith("*"):
            continue
        quotes = strings_or_none(line)
        for m in re.finditer(r"(?:^|(?<=\s))//+", line):
            if not any(a <= m.start() < b for a, b in quotes):
                joined = m.group(0) == "///"
                line = line[: m.start()]
                break
        else:
            joined = False
        pending += line.rstrip() + " "
        if not joined:
            if pending.strip():
                out.append(pending.strip())
            pending = ""
    return out


def strings_or_none(line):
    try:
        return strings(re.sub(r"`\"(?=')", "  ", line))
    except Exit:
        return []


def number_text(v):
    """A number as a macro holds it"""
    if isinstance(v, str):
        return v
    v = float(v)
    if math.isnan(v):
        return "."
    return str(int(v)) if v == int(v) and abs(v) < 1e15 else repr(v)


# ---- the data: numbers are NaN where they are missing, while an expression is computed

def state():
    return host.state


def visible():
    return [name for name in state().variables if not name.startswith("__")]


def column(name):
    values = state().variables[name]
    if values and isinstance(values[0], str):
        return np.array(values, dtype=object)
    return np.array([np.nan if v >= MISSING else v for v in values], dtype=np.float64)


def store(name, values, rows):
    """Sets a variable, new or not, at the rows (numbers of observations)"""
    s = state()
    text = isinstance(values, str) or (isinstance(values, np.ndarray) and values.dtype == object)
    old = s.variables.get(name) or ["" if text else MISSING] * s.obs
    if text:
        values = np.broadcast_to(np.asarray(values, dtype=object), (len(rows),))
        new = list(values)
    else:
        new = [MISSING if math.isnan(v) or math.isinf(v) else float(v) for v in np.broadcast_to(np.asarray(values, dtype=np.float64), (len(rows),))]
    for i, v in zip(rows, new):
        old[i] = v
    s.variables[name] = old


def take(rows):
    """The dataset of these observations, in this order"""
    s = state()
    for name in s.variables:
        s.variables[name] = [s.variables[name][i] for i in rows]
    s.obs = len(rows)


def matches(pattern):
    """The variables that a name or pattern (x*, a-b) means"""
    order = visible()
    if pattern in state().variables:
        return [pattern]
    if "*" in pattern or "?" in pattern:
        found = [v for v in order if re.fullmatch(re.escape(pattern).replace(r"\*", ".*").replace(r"\?", "."), v)]
    elif "-" in pattern and all(p in order for p in pattern.split("-", 1)):
        a, b = pattern.split("-", 1)
        found = order[order.index(a) : order.index(b) + 1]
    elif pattern == "_all":
        found = order
    else:
        found = []
    if not found:
        raise Exit(111, f"variable {pattern} not found")
    return found


# ---- expressions

TOKEN = re.compile(r'\s*(?:(?P<number>(?:\d+\.?\d*|\.\d+)(?:[eE][-+]?\d+)?)|(?P<name>[A-Za-z_]\w*)|(?P<missing>\.)|(?P<op>==|!=|~=|<=|>=|[-+*/^<>&|!~(),\[\]]))')
LEVELS = [("|",), ("&",), ("==", "!=", "~=", "<", ">", "<=", ">="), ("+", "-"), ("*", "/"), ("^",)]


def truth(v):
    return np.isnan(v) | (np.asarray(v) != 0)


def upper(v):
    """A missing value is larger than every number"""
    return np.where(np.isnan(v), np.inf, v)


class Expression:
    """Computes one expression from the start of a text, over the observations `rows` of the data"""

    def __init__(self, stata, text, rows=None):
        self.stata, self.text, self.at = stata, text, 0
        self.rows = np.arange(state().obs) if rows is None else rows

    def whole(self):
        value = self.parse()
        if self.text[self.at :].strip():
            raise Exit(198, f"invalid syntax: {self.text}")
        return value

    def peek(self):
        m = TOKEN.match(self.text, self.at)
        return m.group("op") if m else None

    def next(self):
        rest = self.text[self.at :]
        lead = len(rest) - len(rest.lstrip())
        if rest.lstrip().startswith(('"', '`"')):
            a, b = strings(rest)[0]
            self.at += b
            return "string", unquote(rest[lead:b])
        m = TOKEN.match(self.text, self.at)
        if not m:
            raise Exit(198, f"invalid syntax: {self.text}")
        self.at = m.end()
        return m.lastgroup, m.group(m.lastgroup)

    def expect(self, op):
        if self.next()[1] != op:
            raise Exit(198, f"{op} expected: {self.text}")

    def parse(self, level=0):
        if level == len(LEVELS):
            return self.unary()
        left = self.parse(level + 1)
        while self.peek() in LEVELS[level]:
            op = self.next()[1]
            left = self.apply(op, left, self.parse(level + 1))
        return left

    @staticmethod
    def apply(op, a, b):
        texts = [isinstance(v, str) or (isinstance(v, np.ndarray) and v.dtype == object) for v in (a, b)]
        if any(texts):
            if not all(texts):
                raise Exit(109, "type mismatch")
            if op == "+":
                return a + b
            a, b = np.asarray(a, dtype=object), np.asarray(b, dtype=object)
            return np.asarray({"==": a == b, "!=": a != b, "~=": a != b}[op], dtype=np.float64)
        with np.errstate(all="ignore"):
            if op in ("&", "|"):
                out = truth(a) & truth(b) if op == "&" else truth(a) | truth(b)
            elif op in ("==", "!=", "~=", "<", ">", "<=", ">="):
                a, b = upper(a), upper(b)
                out = {"==": a == b, "!=": a != b, "~=": a != b, "<": a < b, ">": a > b, "<=": a <= b, ">=": a >= b}[op]
            else:
                out = np.asarray(a + b if op == "+" else a - b if op == "-" else a * b if op == "*" else np.power(a, b) if op == "^" else np.divide(a, b), dtype=np.float64)
                out = np.where(np.isfinite(out), out, np.nan)
        return np.asarray(out, dtype=np.float64)

    def unary(self):
        op = self.peek()
        if op in ("-", "+", "!", "~"):
            self.next()
            value = self.parse(len(LEVELS) - 1)
            return -value if op == "-" else value if op == "+" else np.asarray(~truth(value), dtype=np.float64)
        return self.primary()

    def arguments(self):
        out = []
        if self.peek() == ")":
            self.next()
            return out
        while True:
            out.append(self.parse())
            op = self.next()[1]
            if op == ")":
                return out
            if op != ",":
                raise Exit(198, f"invalid syntax: {self.text}")

    def inside(self):
        """The text in the parentheses that were just opened"""
        text, _, after = split_top(self.text[self.at :] + ")", r"\)")
        self.at += len(text) + 1
        return text.strip()

    def primary(self):
        kind, token = self.next()
        if kind == "string":
            return token
        if kind == "number":
            return np.float64(token)
        if kind == "missing":
            return np.float64("nan")
        if token == "(":
            value = self.parse()
            self.expect(")")
            return value
        if kind != "name":
            raise Exit(198, f"invalid syntax: {self.text}")
        if self.peek() == "(":
            self.next()
            return self.function(token)
        if token == "_pi":
            return np.float64(math.pi)
        if token == "_rc":
            return np.float64(self.stata.rc)
        if token in ("_n", "_N"):
            return np.arange(1, len(self.rows) + 1, dtype=np.float64) if token == "_n" else np.float64(len(self.rows))
        if self.peek() == "[":
            self.next()
            first = self.parse()
            if token in state().matrices:
                self.expect(",")
                second = self.parse()
                self.expect("]")
                v = state().matrices[token]["values"][int(first) - 1][int(second) - 1]
                return np.float64("nan" if v >= MISSING else v)
            self.expect("]")
            return column(matches(token)[0])[self.rows][int(first) - 1]
        return column(matches(token)[0])[self.rows]

    def function(self, name):
        if name in ("e", "r", "c", "rowsof", "colsof", "missing", "mi"):
            inner = self.inside()
            if name in ("rowsof", "colsof"):
                m = self.stata.matrix(inner)
                return np.float64(len(m["rows" if name == "rowsof" else "cols"]))
            if name in ("missing", "mi"):
                value = Expression(self.stata, inner, self.rows).whole()
                text = isinstance(value, str) or (isinstance(value, np.ndarray) and value.dtype == object)
                return np.asarray(np.asarray(value, dtype=object) == "" if text else np.isnan(value), dtype=np.float64)
            if name == "e" and inner == "sample":
                return column(ESAMPLE)[self.rows] if ESAMPLE in state().variables else np.zeros(len(self.rows))
            value = self.stata.result(name, inner)
            return value if isinstance(value, str) else np.float64(value)
        if name == "replay":  # a command given again without a variable list: nothing, or only options
            self.expect(")")
            return np.float64(self.stata.given == "" or self.stata.given.startswith(","))
        a = self.arguments()
        n = len(self.rows)
        one = {"abs": np.abs, "exp": np.exp, "ln": np.log, "log": np.log, "sqrt": np.sqrt, "ceil": np.ceil, "floor": np.floor, "int": np.trunc,
               "invlogit": lambda v: 1 / (1 + np.exp(-v)), "sin": np.sin, "cos": np.cos, "sum": lambda v: np.cumsum(np.nan_to_num(np.broadcast_to(v, (n,))))}
        with np.errstate(all="ignore"):
            if name in one:
                out = np.asarray(one[name](a[0]), dtype=np.float64)
                return np.where(np.isfinite(out), out, np.nan)
            if name == "runiform":
                return RANDOM.uniform(size=n)
            if name == "rnormal":
                return RANDOM.normal(a[0] if a else 0, a[1] if a else 1, size=n)
            if name == "rexponential":
                return RANDOM.exponential(a[0], size=n)
            if name == "rpoisson":
                return RANDOM.poisson(a[0], size=n).astype(np.float64)
            if name in ("min", "max"):  # missing values are passed over
                out = a[0]
                for v in a[1:]:
                    out = (np.fmin if name == "min" else np.fmax)(out, v)
                return out
            if name == "cond":
                texts = any(isinstance(v, str) or getattr(v, "dtype", None) == object for v in a[1:3])
                return np.where(truth(a[0]), a[1], a[2]).astype(object if texts else np.float64)
            if name == "inrange":
                return self.apply("&", self.apply(">=", a[0], a[1]), self.apply("<=", a[0], a[2]))
            if name == "inlist":
                out = self.apply("==", a[0], a[1])
                for v in a[2:]:
                    out = self.apply("|", out, self.apply("==", a[0], v))
                return out
            if name == "mod":
                return np.mod(a[0], a[1])
            if name == "strpos":
                return np.float64(a[0].find(a[1]) + 1)
            if name == "substr":
                def cut(text, start, count):
                    start = int(start) - 1 if start > 0 else len(text) + int(start)
                    return text[start:] if math.isnan(count) else text[start : start + int(count)]
                if all(np.ndim(v) == 0 for v in a):
                    return cut(str(a[0]), a[1], a[2])
                return np.array([cut(t, s, c) for t, s, c in np.broadcast(np.asarray(a[0], dtype=object), a[1], a[2])], dtype=object)
        raise Exit(133, f"unknown function {name}()")


# ---- programs

class Frame:
    """A program while it runs: its macros, its temporary names, the data that it set aside, and the other programs of its file"""

    def __init__(self, macros, programs, kind=""):
        self.macros, self.programs, self.kind = macros, programs, kind
        self.temporary, self.kept, self.returned = [], [], {}


class Stata:
    def __init__(self, folder):
        self.folder = folder
        self.e, self.r, self.rc = {}, {}, 0
        self.files, self.quiet, self.count, self.graphs = {}, 0, 0, 0
        self.given = ""  # what follows the name of the program that runs

    def say(self, text=""):
        if not self.quiet:
            print(text, flush=True)

    # ---- results and matrices
    def result(self, where, name):
        if where == "c":
            return {"level": 95.0, "stata_version": 19.5, "os": "Unix", "machine_type": "PC", "tmpdir": str(self.folder), "matsize": 11000.0}[name]
        value = (self.e if where == "e" else self.r).get(name, float("nan"))
        if isinstance(value, dict):
            raise Exit(109, f"{where}({name}) is a matrix")
        return value

    def matrix(self, name):
        name = name.strip()
        m = re.fullmatch(r"([er])\((\w+)\)", name)
        found = (self.e if m.group(1) == "e" else self.r).get(m.group(2)) if m else state().matrices.get(name)
        if not isinstance(found, dict):
            raise Exit(111, f"matrix {name} not found")
        return found

    # ---- macros
    def expand(self, text, frame):
        out, i = [], 0
        while i < len(text):
            if text[i] == "`" and text[i + 1 : i + 2] != '"':
                j = closing(text, i)
                out.append(self.macro(text[i + 1 : j - 1], frame))
                i = j
            else:
                out.append(text[i])
                i += 1
        return "".join(out)

    def macro(self, inner, frame):
        inner = self.expand(inner, frame)
        if inner.startswith("="):
            return number_text(Expression(self, inner[1:]).whole())
        if inner.startswith(":"):
            return self.extended(inner[1:].strip(), frame)
        if inner.startswith("++"):
            frame.macros[inner[2:]] = number_text(float(frame.macros.get(inner[2:], 0)) + 1)
            return frame.macros[inner[2:]]
        m = re.fullmatch(r"([erc])\((\w+)\)", inner)
        if m:
            if m.group(1) != "c" and m.group(2) not in (self.e if m.group(1) == "e" else self.r):
                return ""
            return number_text(self.result(m.group(1), m.group(2)))
        if not re.fullmatch(r"\w*", inner):
            raise Exit(198, f"unknown macro: {inner}")
        return frame.macros.get(inner, "")

    def extended(self, text, frame):
        """Macro functions: `: word # of ...', `: word count ...', `: type var', `: list uniq name'"""
        what, _, rest = text.partition(" ")
        if what == "word":
            first, _, rest = rest.strip().partition(" ")
            if first == "count":
                return str(len(words_of(rest)))
            words = words_of(rest.strip().removeprefix("of").strip())
            return unquote(words[int(first) - 1]) if 1 <= int(first) <= len(words) else ""
        if what == "type":
            values = column(matches(rest.strip())[0])
            return "str" if values.dtype == object else "byte" if np.all(np.isnan(values) | (values == np.round(values))) else "double"
        if what == "list" and rest.split()[0] == "uniq":
            return " ".join(dict.fromkeys(words_of(frame.macros.get(rest.split()[1], ""))))
        raise Exit(198, f"unknown macro function: {text}")

    # ---- the observations of if and in
    def chosen(self, text):
        """(the text without them, the numbers of the observations)"""
        before, m, after = split_top(text, r"(?:^|(?<=\s))(if|in)\s+")
        rows = np.arange(state().obs)
        while m:
            word, mine = m.group(1), after
            mine, m, after = split_top(mine, r"(?<=\s)(if|in)\s+")
            if word == "in":
                first, _, last = mine.strip().partition("/")
                rows = rows[(rows >= int(first) - 1) & (rows < int(last or first))]
            else:
                true = np.broadcast_to(truth(Expression(self, mine).whole()), (state().obs,))
                rows = rows[true[rows]]
        return before.strip(), rows

    # ---- blocks
    def run(self, lines, frame):
        i = 0
        while i < len(lines):
            line = lines[i]
            if line.endswith("{"):
                end = self.block_end(lines, i)
                i = self.block(lines, i, end, frame)
            else:
                self.line(line, frame)
                i += 1

    @staticmethod
    def block_end(lines, start):
        depth = 0
        for i in range(start, len(lines)):
            depth += lines[i].endswith("{") - lines[i].startswith("}") * (i > start)
            if depth == 0:
                return i
        raise Exit(198, f"a block without an end: {lines[start]}")

    def block(self, lines, i, end, frame):
        """Runs the block lines[i] .. lines[end], and for `if` the blocks of else after it. The index of the line after them"""
        head, body = lines[i][:-1].strip(), lines[i + 1 : end]
        word = head.split(None, 1)[0]
        if word == "if":
            done = self.condition(head[2:], frame)
            if done:
                self.run(body, frame)
            i = end + 1
            while i < len(lines) and re.match(r"else\b", lines[i]):
                end = self.block_end(lines, i)
                head = lines[i][:-1].strip()[4:].strip()
                if not done and (not head or self.condition(head[2:], frame)):
                    done = True
                    self.run(lines[i + 1 : end], frame)
                i = end + 1
            return i
        try:
            if word == "while":
                while self.condition(head[5:], frame):
                    self.run(body, frame)
            elif word == "forvalues":
                name, first, last = re.fullmatch(r"forvalues (\w+)\s*=\s*(\S+?)/(\S+)", self.expand(head, frame)).groups()
                for v in range(int(first), int(last) + 1):
                    frame.macros[name] = str(v)
                    self.run(body, frame)
            elif word == "foreach":
                name, kind, rest = re.fullmatch(r"foreach (\w+) (in|of local|of varlist)\s*(.*)", self.expand(head, frame)).groups()
                items = words_of(frame.macros.get(rest, "")) if kind == "of local" else words_of(rest)
                if kind == "of varlist":
                    items = [v for item in items for v in matches(item)]
                for v in items:
                    frame.macros[name] = unquote(v)
                    self.run(body, frame)
            else:
                raise Exit(199, f"unknown block: {head}")
        except Break:
            pass
        return end + 1

    def condition(self, text, frame):
        value = Expression(self, self.expand(text, frame)).whole()
        return bool(np.ravel(truth(value))[0])

    # ---- one command
    def line(self, line, frame):
        word = re.match(r"\S*", line).group(0)
        if word in ("quietly", "capture", "noisily"):
            rest = line[len(word) :].strip()
            before = self.quiet
            self.quiet = 0 if word == "noisily" else before + 1
            try:
                self.line(rest, frame)
                self.rc = 0 if word == "capture" else self.rc
            except Exit as error:
                if word != "capture":
                    raise
                self.rc = error.rc
            finally:
                self.quiet = before
            return
        if word == "if":  # on one line
            condition, command = self.one_line_if(line, frame)
            if condition:
                self.line(command, frame)
            return
        text = self.expand(line, frame).strip()
        if not text:
            return
        m = re.match(r"(bysort|by)\s+([\w ]+?)\s*:\s*", text)
        groups = None
        if m:
            by = [v for name in m.group(2).split() for v in matches(name)]
            keys = list(zip(*(state().variables[v] for v in by)))
            if m.group(1) == "bysort":
                take(sorted(range(state().obs), key=lambda i: keys[i]))
                keys = sorted(keys)
            starts = [i for i in range(len(keys)) if i == 0 or keys[i] != keys[i - 1]]
            groups = [np.arange(a, b) for a, b in zip(starts, starts[1:] + [len(keys)])]
            text = text[m.end() :]
        m = re.match(r"\w+", text)
        if not m:
            raise Exit(199, f"unknown command: {text}")
        command, rest = m.group(0), text[m.end() :].strip()
        if command in ("generate", "replace"):
            self.generate(command, rest, groups)
        elif groups is not None:
            raise Exit(199, f"by is not known for {command}")
        elif hasattr(self, "do_" + command):
            getattr(self, "do_" + command)(rest, frame)
        elif command in GRAPHS:
            self.graphs += 1
        else:
            self.program(command, rest, frame)

    def one_line_if(self, line, frame):
        """`if exp command`: the longest start that is an expression"""
        text = self.expand(line[2:], frame).strip()
        expression = Expression(self, text)
        value = expression.parse()
        return bool(np.ravel(truth(value))[0]), text[expression.at :].strip()

    def find(self, command, frame):
        """The lines of a program, and the programs of its file"""
        if command in frame.programs:
            return frame.programs[command], frame.programs
        if command not in self.files:
            path = host.STATA / f"{command}.ado"
            if not path.exists():
                raise Exit(199, f"command {command} is unrecognized")
            programs, name = {}, None
            for line in lines_of(path.read_text(encoding="utf-8")):
                m = re.match(r"program (?:define )?(\w+)(?:\s*,\s*(.*))?$", line)
                if m and name is None:
                    name, programs[m.group(1)] = m.group(1), ((m.group(2) or "").strip(), [])
                elif line == "end":
                    name = None
                elif name:
                    programs[name][1].append(line)
            self.files[command] = programs
        return self.files[command][command], self.files[command]

    def program(self, command, rest, frame):
        (kind, lines), programs = self.find(command, frame)
        arguments = {"0": rest}
        arguments.update({str(i): unquote(word) for i, word in enumerate(words_of(rest), 1)})
        mine = Frame(arguments, programs, kind)
        before, given = self.quiet, self.given
        self.given = rest
        try:
            self.run(lines, mine)
        except Leave:
            pass
        finally:
            self.quiet, self.given = before, given
            if mine.kept:
                self.back(mine.kept[0])
            for name in mine.temporary:
                state().variables.pop(name, None)
                state().matrices.pop(name, None)
        if "rclass" in kind:
            self.r = mine.returned

    # ---- commands that programs are made of
    def do_version(self, rest, frame):
        pass

    def do_program(self, rest, frame):
        raise Exit(199, "a program in the do-file")

    def do_exit(self, rest, frame):
        if rest and int(float(rest)):
            raise Exit(int(float(rest)))
        raise Leave

    def do_error(self, rest, frame):
        raise Exit(int(rest), f"error {rest}")

    def do_continue(self, rest, frame):
        if rest.replace(" ", "") != ",break":
            raise Exit(198, "only continue, break")
        raise Break

    def do_local(self, rest, frame):
        m = re.match(r"(\+\+|--)?(\w+)\s*", rest)
        name, rest = m.group(2), rest[m.end() :]
        if m.group(1):
            value = number_text(float(frame.macros.get(name, 0)) + (1 if m.group(1) == "++" else -1))
        elif rest.startswith("="):
            value = number_text(np.ravel(np.asarray(Expression(self, rest[1:]).whole(), dtype=object))[0])
        elif rest.startswith(":"):
            value = self.extended(rest[1:].strip(), frame)
        else:
            value = unquote(rest)
        frame.macros[name] = value

    def new_names(self, rest, frame, make):
        for name in rest.split():
            self.count += 1
            frame.macros[name] = make(f"__{self.count:06d}")
            frame.temporary.append(frame.macros[name])

    def do_tempname(self, rest, frame):
        self.new_names(rest, frame, str)

    def do_tempvar(self, rest, frame):
        self.new_names(rest, frame, str)

    def do_tempfile(self, rest, frame):
        self.new_names(rest, frame, lambda name: str(Path(self.folder) / name))

    def do_gettoken(self, rest, frame):
        names, _, source = rest.partition(":")
        token, remainder = (names.split() + [None])[:2]
        text = frame.macros.get(source.strip(), "")
        words = words_of(text)
        frame.macros[token] = unquote(words[0]) if words else ""
        if remainder:
            frame.macros[remainder] = text.lstrip()[len(words[0]) :] if words else ""

    def do_tokenize(self, rest, frame):
        for name in [n for n in frame.macros if n.isdigit() and n != "0"]:
            del frame.macros[name]
        frame.macros.update({str(i): unquote(w) for i, w in enumerate(words_of(rest), 1)})

    def do_args(self, rest, frame):
        for i, name in enumerate(rest.split(), 1):
            frame.macros[name] = frame.macros.get(str(i), "")

    def do_unab(self, rest, frame):
        name, _, names = rest.partition(":")
        names, _, options = names.partition(",")
        found = [v for item in names.split() for v in matches(item)]
        limit = re.search(r"max\((\d+)\)", options)
        if limit and len(found) > int(limit.group(1)):
            raise Exit(103, "too many variables specified")
        frame.macros[name.strip()] = " ".join(found)

    def do_confirm(self, rest, frame):
        words = rest.partition(",")[0].split()
        if words[0] == "new":
            for v in words[2:]:
                if v in state().variables:
                    raise Exit(110, f"variable {v} already defined")
            return
        kind = words.pop(0) if words[0] in ("numeric", "string") else None
        if words.pop(0) != "variable":
            raise Exit(198, f"confirm {rest}")
        for item in words:
            for v in matches(item):
                if kind and (column(v).dtype == object) != (kind == "string"):
                    raise Exit(7, f"{v} is not a {kind} variable")

    def do_syntax(self, rest, frame):
        """Parses `0' as the syntax line says: a variable list, anything, if, in, using and options"""
        form, _, options = split_top(rest.replace("[,", ",").replace("[if]", " if ").replace("[in]", " in "), r",")
        options = options.rstrip("] ").strip()
        given, _, mine = split_top(frame.macros.get("0", ""), r",")
        m = frame.macros
        for name in ("if", "in", "using", "varlist", "options"):
            m[name] = ""
        # the parts of the line: what is before the first of if, in and using, and these
        parts, rest_of = [], " " + given
        before, found, after = split_top(rest_of, r"(?<=\s)(if|in|using)\s+")
        while found:
            word = found.group(1)
            text, following, later = split_top(after, r"(?<=\s)(if|in|using)\s+")
            parts.append((word, text.strip()))
            found, after = following, later
        for word, text in parts:
            if not re.search(rf"\b{word}\b", form):
                raise Exit(101, f"{word} not allowed")
            m[word] = unquote(text) if word == "using" else f"{word} {text}"
        before = before.strip()
        if "using" in form and "[using/]" not in form and not m["using"]:
            raise Exit(100, "using required")
        optional = form.strip().startswith("[") and not form.strip().startswith("[using")
        kind = re.search(r"(newvarlist|varlist|anything)(?:\(([^)]*)\))?", form)
        if kind and before:
            if kind.group(1) == "anything":
                m[re.search(r"name=(\w+)", kind.group(2)).group(1)] = before
            elif kind.group(1) == "newvarlist":
                words = before.split()
                if words[0] in ("byte", "int", "long", "float", "double"):
                    words.pop(0)
                for v in words:
                    self.do_confirm(f"new variable {v}", frame)
                m["varlist"] = " ".join(words)
            else:
                names = [v for item in before.split() for v in matches(item)]
                limit = re.search(r"max=(\d+)", kind.group(2) or "")
                if limit and len(names) > int(limit.group(1)):
                    raise Exit(103, "too many variables specified")
                if "numeric" in (kind.group(2) or "") and any(column(v).dtype == object for v in names):
                    raise Exit(109, "string variables not allowed")
                m["varlist"] = " ".join(names)
        elif kind and not optional:
            raise Exit(100, f"{kind.group(1)} required")
        elif kind and kind.group(1) == "anything":
            m[re.search(r"name=(\w+)", kind.group(2)).group(1)] = ""
        elif before:
            raise Exit(101, f"{before} not allowed")
        if options == "*":
            m["options"] = mine.strip()
            return
        known = dict(re.findall(r"(\w+)(?:\(([^)]*)\))?", options))
        for name, form in known.items():
            m[name] = form.split()[1] if len(form.split()) > 1 else ""  # real #: its default
        for name, value in host.split_options(mine):
            if name not in known:
                raise Exit(198, f"option {name} not allowed")
            m[name] = name if value is None else value

    def do_marksample(self, rest, frame):
        name = rest.partition(",")[0].strip()
        self.do_tempvar(name, frame)
        _, rows = self.chosen(f"{frame.macros.get('if', '')} {frame.macros.get('in', '')}".strip())
        store(frame.macros[name], 0.0, range(state().obs))
        store(frame.macros[name], 1.0, rows)

    def do_markout(self, rest, frame):
        mark, *names = rest.split()
        for v in names:
            store(mark, 0.0, np.flatnonzero(np.isnan(column(v))))

    def do_plugin(self, rest, frame):
        m = re.fullmatch(r"call _bartmachine_plugin\s*([^,]*),\s*(.*)", rest)
        rc = host.plugin_call(frame.macros, m.group(1).split(), *map(unquote, m.group(2).split()))
        self.shown()
        if rc:
            raise Exit(rc, "the plugin failed")

    def do__bartmachine_run(self, rest, frame):
        if rest == "load":
            return
        rc = host._helper()
        self.shown()
        if rc:
            raise Exit(rc, "".join(state().errors))

    def shown(self):
        if state().displayed:
            self.say("".join(state().displayed).rstrip("\n"))
        state().displayed = []

    def do_return(self, rest, frame):
        self.post(rest, frame.returned)

    def do_ereturn(self, rest, frame):
        if rest == "clear":
            self.e = {}
            state().variables.pop(ESAMPLE, None)
            return
        m = re.match(r"post,\s*esample\((\w+)\)", rest)
        if m:
            self.e = {"N": float(re.search(r"obs\((\d+)\)", rest).group(1))}
            state().variables[ESAMPLE] = state().variables.pop(m.group(1))
            return
        self.post(rest, self.e)

    def post(self, rest, where):
        kind, name, value = re.fullmatch(r"(scalar|local|matrix)\s+(\w+)\s*(.*)", rest, re.S).groups()
        value = value.strip().removeprefix("=").strip()
        if kind == "scalar":
            where[name] = float(Expression(self, value).whole())
        elif kind == "local":
            where[name] = unquote(value)
        else:
            where[name] = self.matrix(value)
            state().matrices.pop(value, None)

    # ---- commands of Stata itself
    def do_set(self, rest, frame):
        words = rest.split()
        if words[0] == "obs":
            s = state()
            more = int(words[1]) - s.obs
            for values in s.variables.values():
                values.extend(["" if values and isinstance(values[0], str) else MISSING] * more)
            s.obs += more
        elif words[0] not in ("seed", "matsize", "more"):
            raise Exit(198, f"set {rest}")

    def do_clear(self, rest, frame):
        state().reset()
        if rest == "all":
            self.e, self.r = {}, {}

    def generate(self, command, rest, groups):
        target, _, rest = rest.partition("=")
        *kind, name = target.split()
        if kind and kind[0] not in ("byte", "int", "long", "float", "double"):
            raise Exit(198, f"generate {target}")
        if command == "generate":
            self.do_confirm(f"new variable {name}", None)
        elif name not in state().variables:
            raise Exit(111, f"variable {name} not found")
        expression, rows = self.chosen(rest)
        new = {}
        for group in [np.arange(state().obs)] if groups is None else groups:
            value = Expression(self, expression, group).whole()
            if not isinstance(value, str):
                value = np.broadcast_to(value, (len(group),))
            new.update(zip(group.tolist(), [value] * len(group) if isinstance(value, str) else value.tolist()))
        text = any(isinstance(v, str) for v in new.values())
        if command == "generate":
            state().variables[name] = ["" if text else MISSING] * state().obs
        store(name, np.array([new[i] for i in rows], dtype=object if text else np.float64), rows)

    def do_assert(self, rest, frame):
        expression, rows = self.chosen(rest)
        true = np.broadcast_to(truth(Expression(self, expression).whole()), (state().obs,))[rows] if state().obs else truth(Expression(self, expression).whole())
        if not np.all(true):
            raise Exit(9, f"assertion is false: {rest}")

    def do_sort(self, rest, frame):
        keys = [np.where(np.isnan(v), np.inf, v) if v.dtype != object else v for v in (column(matches(name)[0]) for name in rest.split())]
        take(sorted(range(state().obs), key=lambda i: tuple(k[i] for k in keys)))

    def do_tabstat(self, rest, frame):
        """tabstat var, by(group): the means"""
        name, group = re.fullmatch(r"(\w+), by\((\w+)\)", rest).groups()
        values, groups = column(name), column(group)
        for g in np.unique(groups):
            self.say(f"{number_text(g):>12} | {np.nanmean(values[groups == g]):.4f}")

    def do_count(self, rest, frame):
        self.r = {"N": float(len(self.chosen(rest)[1]))}
        self.say(f"  {self.r['N']:.0f}")

    def do_display(self, rest, frame):
        out, text = [], rest.strip()
        while text:
            m = re.match(r"as \w+|in \w+|_col\([^)]*\)|_newline|_n\b(?!\s*[-+*/])|_continue|%[-\w.]+", text)
            if m:
                text = text[m.end() :].strip()
                continue
            expression = Expression(self, text)
            value = expression.parse()
            out.append(value if isinstance(value, str) else number_text(np.ravel(value)[0]))
            text = text[expression.at :].strip()
        self.say("".join(out))

    def do_matrix(self, rest, frame):
        word, _, more = rest.partition(" ")
        if word == "list":
            m = self.matrix(more.partition(",")[0])
            self.say("\n".join([" ".join([" " * 12] + [f"{c:>12}" for c in m["cols"][:8]])] + [
                " ".join([f"{r:>12}"] + [f"{'.' if v >= MISSING else format(v, '.4f'):>12}" for v in row[:8]]) for r, row in zip(m["rows"][:30], m["values"])]))
            return
        raise Exit(198, f"matrix {rest}")

    def do_label(self, rest, frame):
        what, _, more = rest.partition(" ")
        if what == "define":
            words = words_of(split_top(more, ",")[0])
            labels = state().value_labels.setdefault(words[0], {})
            labels.update({int(number): unquote(text) for number, text in zip(words[1::2], words[2::2])})
        elif what == "values":
            variable, name = more.split()
            state().var_labels[matches(variable)[0]] = name
        elif what == "drop":
            if more.strip() not in state().value_labels:
                raise Exit(111, f"value label {more.strip()} not found")
            del state().value_labels[more.strip()]
        elif what != "variable":
            raise Exit(198, f"label {rest}")

    def do_drop(self, rest, frame):
        if re.match(r"(if|in)\b", rest):
            gone = set(self.chosen(rest)[1].tolist())
            return take([i for i in range(state().obs) if i not in gone])
        for v in [v for item in rest.split() for v in (matches(item) if item != "_all" else list(state().variables))]:
            state().variables.pop(v, None)
        if rest == "_all":
            state().obs = 0

    def do_keep(self, rest, frame):
        if re.match(r"(if|in)\b", rest):
            return take(self.chosen(rest)[1].tolist())
        keep = {v for item in rest.split() for v in matches(item)}
        for v in [v for v in visible() if v not in keep]:
            del state().variables[v]

    def do_expand(self, rest, frame):
        copies = np.broadcast_to(Expression(self, rest).whole(), (state().obs,))
        more = [i for i in range(state().obs) for _ in range(max(int(copies[i]), 1) - 1)]
        take(list(range(state().obs)) + more)

    def do_preserve(self, rest, frame):
        s = state()
        frame.kept.append((s.obs, {k: list(v) for k, v in s.variables.items()}, dict(s.var_labels), dict(s.value_labels)))

    def do_restore(self, rest, frame):
        self.back(frame.kept.pop())

    @staticmethod
    def back(kept):
        s = state()
        s.obs, s.variables, s.var_labels, s.value_labels = kept

    def do_sleep(self, rest, frame):
        time.sleep(float(rest) / 1000)

    def do_predict(self, rest, frame):
        if "predict" not in self.e:
            raise Exit(301, "last estimates not found")
        self.program(self.e["predict"], rest, frame)


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    with tempfile.TemporaryDirectory() as folder:
        stata = Stata(folder)
        frame = Frame({}, {})
        lines = lines_of(Path(sys.argv[1]).read_text(encoding="utf-8"))
        host.state.reset()
        try:
            stata.run(lines, frame)
        except Exit as error:
            sys.exit(f"r({error.rc}): {error or ''.join(host.state.errors)}")
    print(f"{stata.graphs} commands that draw graphs were not run: only Stata can draw them")


if __name__ == "__main__":
    main()
