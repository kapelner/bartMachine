#!/usr/bin/env python3
"""Every function that R's bartMachine exports has a counterpart in each of the 13 language packages, or a reason why not: the rule of
bindings/CONTRACT.md. bindings/parity.csv is the manifest: a row per export and S3 method of R/NAMESPACE, and rows of kind `option` for what a
name alone would hide: a kind of model or a main argument that the function takes, as `pd_plot (multiclass)`; a column per language. Checks, from the
sources alone (no toolchain):

- the manifest has every export and S3 method of NAMESPACE, and names none that is not there;
- every name in a cell is one that the language's package offers to its users, and in a row of a kind of model it belongs to that kind;
- a cell `missing` has an open item, in ROADMAP.md or waiting under "## ROADMAP" in changes/*.md, that names the R function, the case in parentheses and the
  language (or "every language");
- a cell `n/a` (the language has no use for it) has its reason in the last column, or in the cell: `n/a: why`;
- the generated parts of bindings/LANGUAGES.md are what the manifest gives.

It reads names, not behavior: that a function gives R's numbers is for the packages' tests.

    scripts/check_parity.py            check
    scripts/check_parity.py --write    regenerate the parts of LANGUAGES.md
    scripts/check_parity.py --names LANG   the public names found in a language's sources

A cell holds one or more names, separated by "; ", each written as its language writes it: `bart_machine`, `Bart.bartMachine`, `BartModel::predict`, `Model#predict`;
`num_threads (option)`, an option or argument of public functions; `bartmachine-mcp (mcp/python)`, a program that has a folder of its own beside the package; Julia and Erlang, where a function belongs to a kind of model by the type of an argument:
`tidy(::BartBcfModel)`, `tidy(bcf)` (the types of -spec); Stata: a command, with a subcommand or after a comma options, all in one help file:
`check_assumption independence`, `predict, credible`."""
import ast
import csv
import json
import os
import re
import sys
from pathlib import Path

ROOT = Path(os.environ.get("BARTMACHINE_ROOT", Path(__file__).resolve().parent.parent))
LANGUAGES = {"python": "Python", "julia": "Julia", "javascript": "JavaScript", "matlab": "MATLAB", "java": "Java", "csharp": "C#", "ruby": "Ruby",
             "rust": "Rust", "go": "Go", "php": "PHP", "erlang": "Erlang", "swift": "Swift", "stata": "Stata"}
HEADER = ["r", "kind", *LANGUAGES, "reason"]
MANIFEST, GUIDE = "bindings/parity.csv", "bindings/LANGUAGES.md"


def text_of(*parts):
    return (ROOT.joinpath(*parts)).read_text(encoding="utf-8")


def files(folder, pattern):
    found = sorted(p for p in (ROOT / folder).glob(pattern) if p.is_file())
    if not found:
        raise SystemExit(f"check_parity: no sources in {folder}/{pattern}")
    return found


# ---- What each package offers: {names}, a member as "Class.member" ----------------------------------------------------------------------

def inherit(names, bases):
    """Adds to a class the members of those it extends or includes"""
    for _ in range(4):
        for child, parents in bases.items():
            for parent in parents:
                names |= {f"{child}.{n.split('.', 1)[1]}" for n in list(names) if n.startswith(parent + ".")}
    return names


def python_names():
    names, bases, public = set(), {}, set()
    for path in files("python/src/bartmachine", "*.py"):
        tree = ast.parse(path.read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, ast.Assign) and path.name == "__init__.py" and any(isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
                public = set(ast.literal_eval(node.value))
            if isinstance(node, ast.ClassDef):
                bases[node.name] = [b.id for b in node.bases if isinstance(b, ast.Name)]
                for member in node.body:
                    if isinstance(member, ast.FunctionDef) and (not member.name.startswith("_") or member.name in ("__str__", "__repr__")):
                        names.add(f"{node.name}.{member.name}")
    names = inherit(names, bases)
    submodules = {p.stem + "." + node.name for p in files("python/src/bartmachine", "[!_]*.py") for node in ast.parse(p.read_text(encoding="utf-8")).body
                  if isinstance(node, ast.FunctionDef) and not node.name.startswith("_")}
    return public | submodules | {n for n in names if n.split(".")[0] in public}


def julia_names():
    source = "\n".join(p.read_text(encoding="utf-8") for p in files("julia/src", "*.jl"))
    source = re.sub(r'"""[\s\S]*?"""|#[^\n"]*$', "", source, flags=re.M)
    exported = {n.strip() for line in re.findall(r"^(?:export|public)\s+(.*)$", source, re.M) for n in line.split(",")}
    typed = set()
    # methods: name(argument::Type, ...), of an exported function or one of Base or StatsAPI
    for base, name, arguments in re.findall(r"^\s*(?:function\s+)?(Base\.|StatsAPI\.)?(\w+!?)\(((?:[^()]|\([^()]*\))*)\)[^\n]*", source, re.M):
        if base or name in exported:
            typed |= {f"{name}(::{t})" for types in re.findall(r"::(?:Union\{([^}]*)\}|(\w+))", arguments) for t in re.findall(r"\w+", " ".join(types))}
    return exported | typed


def class_members(lines, indent):
    """The classes of JavaScript or a .d.ts whose declarations are indented by `indent`, with their members; and their bases"""
    names, bases, scope = set(), {}, None
    for line in lines:
        top = re.match(indent + r"(?:export )?(?:declare )?(function|async function|class|interface|const) (\w+)(?:<.*?>)?(?: extends (\w+))?", line)
        if top:
            names.add(top[2])
            scope = None if "function" in top[1] else top[2]
            if top[3]:
                bases.setdefault(top[2], []).append(top[3])  # a class of a .d.ts can have more by an interface of its name
        elif re.match(indent + r"\S", line):
            scope = None
        elif scope:
            member = re.match(indent + r"  (?:static |readonly |async |get )*(\w+)\??\s*(?:[(:<,]|=(?!=))", line)
            if member and member[1] not in ("constructor", "if", "for", "while", "return", "switch"):
                names.add(f"{scope}.{member[1]}")
    return inherit(names, bases)


def javascript_names():
    """What index.d.ts declares and the sources define: a function or class at the top of a module or of the factory in api.js, and its members"""
    declared = class_members(text_of("javascript", "lib", "index.d.ts").splitlines(), "")
    defined = set()
    for path in files("javascript/lib", "*.js"):
        lines = re.sub(r"/\*[\s\S]*?\*/", "", path.read_text(encoding="utf-8")).splitlines()
        defined |= class_members(lines, "") | class_members(lines, "  ")
        # properties set in a constructor, and names that are exported as others or by destructuring
        defined |= set(re.findall(r"\b(\w+)\b", " ".join(re.findall(r"(?:export (?:const )?|return )\{([^{}]*)\}", "\n".join(lines)))))
    top = {n for n in declared if "." not in n and n in defined}
    return top | {n for n in declared if "." in n and n in defined}


def matlab_names():
    names, bases = set(), {}
    for path in files("matlab/+bartmachine", "*.m"):
        names |= {path.stem, "bartmachine." + path.stem}  # the functions of the package +bartmachine
        source = path.read_text(encoding="utf-8")
        declared = re.search(r"^classdef\s*(?:\(.*?\))?\s*(\w+)(?:\s*<\s*([\w.& ]+))?", source, re.M)
        if not declared:
            continue
        bases[declared[1]] = [b.strip().split(".")[-1] for b in (declared[2] or "").split("&") if b.strip() and b.strip() != "handle"]
        hidden = False
        for line in source.splitlines():
            block = re.match(r"    (methods|properties)\b(.*)", line)
            if block:
                hidden = bool(re.search(r"(?<!Set)Access\s*=\s*'?(private|protected|\?|\{)", block[2]))
            member = re.match(r"        function\s+(?:(?:\[.*?\]|\w+)\s*=\s*)?(\w+)", line)
            if member and not hidden:
                names.add(f"{declared[1]}.{member[1]}")
    return inherit(names, bases)


def ruby_names():
    names, bases = set(), {}
    for path in files("ruby/lib", "**/*.rb"):
        scopes, hidden = [], None  # (indent, name or None for `class << self`); the indent of the block after `private`
        for line in path.read_text(encoding="utf-8").splitlines():
            if not line.strip() or line.lstrip().startswith("#"):
                continue
            indent = len(line) - len(line.lstrip())
            while scopes and indent <= scopes[-1][0]:
                scopes.pop()
            if hidden is not None and indent < hidden:
                hidden = None
            where = ".".join(n for _, n in scopes if n and n != "BartMachine")
            opened = re.match(r"\s*(?:module|class)\s+(<<\s*self|[\w:]+)(?:\s*<\s*([\w:]+))?", line)
            struct = re.match(r"\s*(\w+)\s*=\s*(?:Struct|Data)\S*\.(?:new|define)\(", line)
            if opened and not line.rstrip().endswith("end"):
                name = None if opened[1].startswith("<<") else opened[1]
                scopes.append((indent, name))
                hidden = None
                if name and name != "BartMachine":
                    names.add(name)
                    if opened[2]:
                        bases.setdefault(name, []).append(opened[2])
            elif struct:
                names.add(struct[1])
                if line.rstrip().endswith("do"):
                    scopes.append((indent, struct[1]))
            elif re.match(r"\s*private\s*$", line):
                hidden = indent
            elif re.match(r"\s*include\s+\w+", line) and where:
                bases.setdefault(where, []).append(line.split()[1])
            elif hidden is None:
                prefix = where + "." if where else ""
                member = re.match(r"\s*def\s+(?:self\.)?([\w]+[?!=]?)", line)
                if member:
                    names.add(prefix + member[1])
                for attribute in re.findall(r":(\w+)", line) if re.match(r"\s*(attr_reader|alias_method)", line) else []:
                    names.add(prefix + attribute)
        for hidden_method in re.findall(r"private_class_method\s+:(\w+!?)", path.read_text(encoding="utf-8")):
            names = {n for n in names if n.split(".")[-1] != hidden_method}
        for constant in re.findall(r"private_constant\s+:(\w+)", path.read_text(encoding="utf-8")):
            names = {n for n in names if n.split(".")[0] != constant}
    return inherit(names, bases)


def without_comments(source, language):
    """Comments and the contents of strings out, so that every brace left is one of the code"""
    marks = r'"""[\s\S]*?"""|//[^\n]*|/\*[\s\S]*?\*/|"(?:\\[\s\S]|[^"\\\n])*"'
    if language == "php":
        marks += r"|#(?!\[)[^\n]*|'(?:\\[\s\S]|[^'\\])*'"
    else:
        marks += r"|'(?:\\[^\n]{1,8}|[^'\\\n])'"
    if language == "csharp":
        marks = r'@\$?"(?:""|[^"])*"|\$@"(?:""|[^"])*"|' + marks
    return re.sub(marks, lambda m: " " if m[0][0] in "/#" else '""', source)


TYPES = {"java": r"\b(?:class|interface|enum|record)\s+(\w+)", "csharp": r"\b(?:class|struct|interface|enum|record)\s+(?:struct\s+)?(\w+)",
         "php": r"\b(?:class|interface|trait|enum)\s+(\w+)", "swift": r"\b(?:class|struct|enum|extension|protocol|actor)\s+(\w+)",
         "rust": r"\b(?:struct|enum|trait|impl(?:<[^{]*?>)?(?:\s+[^{]*?\bfor)?)\s+(?:\w+::)*(\w+)"}
MEMBERS = {"java": r"\b(?:public|default)\s+(?:(?:static|final|abstract|synchronized|default)\s+)*(?:<[^>(]*>\s*)?[\w.<>\[\], ?]+?\s+(\w+)\s*\(",
           "csharp": r"\bpublic\s+(?:(?:static|override|virtual|sealed|abstract|async|readonly|required|partial|new|const)\s+)*(?:\([^()]*\)|[\w.<>\[\],? ]+?)\s+(\w+)\s*(?:<\w+>)?\s*(?:\(|=>|$|=)",
           "php": r"\bpublic\s+(?:(?:static|final|abstract|readonly)\s+)*(?:function\s+&?(\w+)|[\w|?\\]+\s+\$(\w+))",
           "swift": r"\bpublic\s+(?:(?:static|final|override|mutating|private\(set\)|internal\(set\))\s+)*(?:func|let|var)\s+(\w+)",
           "rust": r"\bpub\s+(?:(?:const|unsafe)\s+)*fn\s+(\w+)"}


def braces(language, paths):
    """The public members of the types of a language with braces: what is declared directly inside a type (or, for Rust, a module)"""
    names, private_types = set(), set()
    for path in paths:
        scopes, start = [], 0
        source = without_comments(path.read_text(encoding="utf-8"), language)
        depth = 0  # parentheses: a brace inside them (a default value, a closure) opens no scope of declarations
        for i, mark in ((m.start(), m[0]) for m in re.finditer(r"[{};()]", source)):
            if mark in "()":
                depth += 1 if mark == "(" else -1
                continue
            if depth > 0 and mark == ";":
                continue
            head = source[start:i]
            inside = scopes[-1] if scopes else ""
            if inside is not None:
                prefix = inside + "." if inside else ""
                types = list(re.finditer(TYPES[language], head)) if mark == "{" else []
                members = list(re.finditer(MEMBERS[language], head))
                names |= {prefix + (m[1] or m[m.lastindex]) for m in members}
                if types and (not members or types[-1].start() > members[-1].start()):
                    name = types[-1][1]
                    if re.search(r"\b(public|pub|open|extension|impl)\b", head[head.rfind("\n\n") + 1:]) or language == "php":
                        names.add(name)
                    else:
                        private_types.add(name)
                    record = re.search(r"\brecord\s+(?:struct\s+)?\w+(?:<\w+>)?\s*\((.*)\)", head[types[-1].start():], re.S)
                    if record:  # its components are members
                        names |= {f"{name}.{m}" for m in re.findall(r"(\w+)\s*(?:=[^,]*)?(?:,|$)", record[1])}
                    opened = name
                elif language == "rust" and re.search(r"\bpub mod (\w+)\s*$", head):
                    opened = ""
                elif language in ("csharp", "php") and re.search(r"\bnamespace\b", head):
                    opened = ""
                else:
                    opened = None
            else:
                opened = None
            if mark == "{":
                scopes.append(opened)
            elif mark == "}" and scopes:
                scopes.pop()
            start = i + 1
    return {n for n in names if n.split(".")[0] not in private_types - names}


def rust_names():
    names = braces("rust", files("rust/bartmachine/src", "*.rs"))
    # methods by a macro: an arm ($model:ident: <word> ...) => {impl $model {...}} for each word, and lines <macro>!(<Type>: <word> <word>);
    for path in files("rust/bartmachine/src", "*.rs"):
        source = without_comments(path.read_text(encoding="utf-8"), "rust")
        for macro, body in re.findall(r"^macro_rules! (\w+) \{\n(.*?)^\}", source, re.M | re.S):
            arms = dict(re.findall(r"^    \(\$model:ident: (\w+)[^\n]*=> \{\n(.*?)^    \};?", body, re.M | re.S))
            for model, words in re.findall(r"^" + macro + r"!\((\w+): ([\w ]+)\);", source, re.M):
                names |= {f"{model}.{f}" for w in words.split() for f in re.findall(r"^            pub fn (\w+)", arms.get(w, ""), re.M)}
            # and types by a macro, <macro>! { <Type> { ... } }, with the functions of its impl $name {...}
            functions = [f for part in re.findall(r"^        impl \$name \{\n(.*?)^        \}", body, re.M | re.S) for f in re.findall(r"^            pub fn (\w+)", part, re.M)]
            for block in re.findall(r"^" + macro + r"! \{\n(.*?)^\}$", source, re.M | re.S):
                names |= {f"{kind}.{f}" for kind in re.findall(r"^([A-Z]\w*) \{", block, re.M) for f in functions}
    root = text_of("rust/bartmachine/src/lib.rs")
    exported = {n.strip() for group in re.findall(r"^pub use [\w:]+::(\{[^}]*\}|\w+);", root, re.M) for n in group.strip("{}").split(",") if n.strip()}
    in_modules = set()
    for module in re.findall(r"^pub mod (\w+);", root, re.M):
        source = without_comments(text_of(f"rust/bartmachine/src/{module}.rs"), "rust")
        in_modules |= {f"{module}.{n}" for n in re.findall(r"^pub fn (\w+)", source, re.M)} | set(re.findall(r"^pub (?:struct|enum) (\w+)", source, re.M))
    return exported | in_modules | {n for n in names if "." in n and n.split(".")[0] in exported | in_modules}


def go_names():
    names, promoted, embeds = set(), {}, []  # methods of types that are not exported belong to the types that embed these
    for path in files("go", "*.go"):
        if path.name.endswith("_test.go"):
            continue
        source = path.read_text(encoding="utf-8")
        names |= {f"{kind}.{name}" for kind, name in re.findall(r"^func \(\w*\s*\*?([A-Z]\w*)(?:\[\w+\])?\) ([A-Z]\w*)\(", source, re.M)}
        for kind, name in re.findall(r"^func \(\w*\s*\*?([a-z]\w*)\) ([A-Z]\w*)\(", source, re.M):
            promoted.setdefault(kind, set()).add(name)
        names |= set(re.findall(r"^func ([A-Z]\w*)[(\[]", source, re.M)) | set(re.findall(r"^type ([A-Z]\w*)", source, re.M))
        for kind, body in re.findall(r"^type ([A-Z]\w*) struct \{\n(.*?)^\}", source, re.M | re.S):
            embeds += [(kind, e) for e in re.findall(r"^\t\*?([a-z]\w*)$", body, re.M)]
            for line in body.splitlines():
                field = re.match(r"\t([A-Z]\w*(?:, [A-Z]\w*)*)\s", line)
                names |= {f"{kind}.{n}" for n in field[1].split(", ")} if field else {f"{kind}.{n}" for n in re.findall(r"^\t([A-Z]\w*)$", line)}
    return names | {f"{kind}.{name}" for kind, embedded in embeds for name in promoted.get(embedded, ())}


def erlang_names():
    source = text_of("erlang/src/bartmachine.erl")
    exported = {n.split("/")[0].strip() for group in re.findall(r"^-export\(\[(.*?)\]\)", source, re.M | re.S) for n in group.split(",")}
    typed = {f"{name}({t})" for name, arguments in re.findall(r"^-spec (\w+)\((.*?)\)\s*->", source, re.M | re.S) if name in exported
             for t in re.findall(r"(\w+)\(\)", arguments)}
    return exported | typed


def stata_names():
    """The commands: every ado file but the helpers, whose names begin with _"""
    return {p.stem for p in files("stata", "[!_]*.ado")} | {"predict"}


NAMES = {"python": python_names, "julia": julia_names, "javascript": javascript_names, "matlab": matlab_names, "ruby": ruby_names, "rust": rust_names,
         "go": go_names, "erlang": erlang_names, "stata": stata_names,
         "java": lambda: braces("java", files("java/src/main/java/io/github/kapelner/bartmachine", "*.java")),
         "csharp": lambda: braces("csharp", files("csharp/src/BartMachine", "*.cs")),
         "php": lambda: braces("php", files("php/src", "*.php")),
         "swift": lambda: braces("swift", files("swift/Sources/BartMachine", "*.swift"))}
SOURCES = {"python": ("python/src/bartmachine", "*.py"), "julia": ("julia/src", "*.jl"), "javascript": ("javascript/lib", "index.d.ts"),
           "matlab": ("matlab/+bartmachine", "**/*.m"), "ruby": ("ruby/lib", "**/*.rb"), "rust": ("rust/bartmachine/src", "*.rs"), "go": ("go", "*.go"),
           "erlang": ("erlang/src", "bartmachine.erl"), "stata": ("stata", "*.sthlp"),
           "java": ("java/src/main/java/io/github/kapelner/bartmachine", "*.java"), "csharp": ("csharp/src/BartMachine", "*.cs"),
           "php": ("php/src", "*.php"), "swift": ("swift/Sources/BartMachine", "*.swift")}


STATA_WORDS = {"multiclass": r"three or more\s+(?:classes|values|categories)", "bcf": r"bart_machine_bcf", "extended": r"linear part|more than trees",
               "ordinal": r"\bordinal\b"}
STATA_KINDS = ("causal", "bcf", "survival", "competing_risks", "recurrent", "hurdle", "count")


def stata_help_of(command):
    """The text of a command's help: its file, or its part of the topic that it shares with others, as Stata installs at most 100 files of a package. The part goes from
    {marker <command>} to the marker of the next command; without a marker it is the whole of the file whose syntax begins with the command. None: there is no help"""
    folder = ROOT / "stata"
    own, marker = folder / (command + ".sthlp"), "{marker " + command + "}"
    texts = [text_of("stata", p.name) for p in ([own] if own.is_file() else files("stata", "*.sthlp"))]
    text = next((x for x in texts if marker in x), None)
    if text is None:
        return texts[0] if own.is_file() else next((x for x in texts if re.search(r"^\{p 8 20 2\}\n\{cmd:%s\}" % command, x, re.M)), None)
    part = text[text.index(marker) + len(marker):]
    ends = [m.start() for m in re.finditer(r"\{marker (\w+)\}", part) if (folder / (m[1] + ".ado")).is_file()]
    return part[:ends[0]] if ends else part


def stata_help_has(help_of, command, words, options):
    """Whether the help of help_of documents all these subcommands of a command, and all these options: {opt name}, {opth name}, or after a comma in {cmd:...}"""
    text = stata_help_of(help_of)
    if text is None:
        return False
    documented = {(m[0] + m[1]).lower() for m in re.findall(r"\{opth? (\w+)(?::(\w+))?", text)}  # {opt tr:ees(#)} is the option trees()
    documented |= {o for part in re.findall(r"\{cmd:[^{}]*?,\s*([\w ()#]+)\}", text) for o in re.findall(r"[a-z]\w*", part)}
    subcommands = {w for part in re.findall(r"\{cmd:([^{}]*)\}", text) for w in re.findall(r"\w+", part)}
    return set(words) <= subcommands and set(options) <= documented


def options_of(language, names):
    """The names of options and arguments of the public functions of a package, from their declarations"""
    paths = files(*SOURCES[language])
    texts = [p.read_text(encoding="utf-8") for p in paths]
    if language == "python":
        out = set()
        for text in texts:
            for node in ast.walk(ast.parse(text)):
                if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                    out |= {a.arg for a in node.args.args + node.args.kwonlyargs}
        return out
    source = "\n".join(texts)
    if language == "julia":  # keyword arguments
        return set(re.findall(r"[;,(]\s*(\w+)(?:::[\w{}., ]+)?\s*=(?!=)", re.sub(r"#[^\n]*", "", source)))
    if language == "ruby":
        return set(re.findall(r"[(,]\s*(\w+):", " ".join(re.findall(r"^\s*def [^\n]*", source, re.M))))
    if language == "matlab":  # the defaults of an option structure, or its names in a list
        return set(re.findall(r"'([A-Z]\w*)'", re.sub(r"^\s*%[^\n]*", "", source, flags=re.M)))
    if language == "erlang":  # keys of the maps of options
        return set(re.findall(r"(?:maps:get\(|[\[,|#{]\s*)([a-z]\w*)(?=\s*(?:[,\]|}]|=>|:=))", re.sub(r"%[^\n]*", "", re.sub(r'"""[\s\S]*?"""', "", source))))
    source = without_comments(source, language if language in TYPES else "java")
    if language == "javascript":  # the members of the interfaces of options
        return set(re.findall(r"(?<!\w)(\w+)\?:", source))
    members = {n.split(".")[-1] for n in names if "." in n}
    if language in ("go", "rust"):  # fields of the structs of options, or the methods that set them
        return members | set(re.findall(r"\bpub (\w+):", source)) | set(re.findall(r"^\s*(\w+): [\w<>:]+ =>", source, re.M))
    heads = " ".join(re.findall(r"\bpublic\b[^{};]*", source))
    parameter = r"(?<!_ )(?<!\w)(\w+)\s*:" if language == "swift" else r"[\w>\])?]\s+\$?(\w+)\s*(?:=[^,()]*)?(?=[,)])"
    return members | set(re.findall(parameter, heads))


def is_program(name, folder):
    """Whether the package in a folder of mcp/ installs a command of this name, by its pyproject.toml or package.json"""
    project, package = ROOT / folder / "pyproject.toml", ROOT / folder / "package.json"
    if project.is_file():
        scripts = re.search(r"^\[project\.scripts\]\n(.*?)(?=^\[|\Z)", project.read_text(encoding="utf-8"), re.M | re.S)
        return scripts is not None and re.search(rf"^{re.escape(name)}\s*=", scripts[1], re.M) is not None
    return package.is_file() and name in json.loads(package.read_text(encoding="utf-8")).get("bin", {})


class Package:
    def __init__(self, language):
        self.language, self.names, self._options = language, NAMES[language](), None

    def has(self, name, of_kind=None):
        program = re.fullmatch(r"(\S+) \((mcp/\w+)\)", name)
        if program:
            return program[2] == f"mcp/{self.language}" and is_program(program[1], program[2])
        option = re.fullmatch(r"(\S+) \(option\)", name)
        if option:
            if self._options is None and self.language == "stata":
                self._options = set()
            if self._options is None:
                self._options = options_of(self.language, self.names)
            return option[1] in self._options
        if self.language in ("julia", "erlang") and "(" in name:
            return name in self.names
        if self.language == "stata":
            of = re.search(r" \((\w+)\)$", name)
            if of:  # a command for a kind of model, which its help must speak of
                command = re.split(r"[\s,]", name)[0]
                text = stata_help_of("bartmachine_p" if command == "predict" else command)
                return self.has(name[:of.start()], of_kind) and text is not None and re.search(STATA_WORDS[of[1]], text, re.I) is not None
            command = re.split(r"[\s,]", name)[0]
            if command not in self.names:
                return False
            words = [w for w in re.split(r"[\s|]+", name.partition(",")[0])[1:] if w]
            options = [o.split("(")[0] for o in re.split(r"[\s|]+", name.partition(",")[2]) if o]
            # the options of predict after a special model are in the help of the command that fits it
            helps = (("bartmachine_p", *(f"bart_machine_{m}" for m in STATA_KINDS)) if command == "predict" else (command,))
            return not words and not options or any(stata_help_has(h, command, words, options) for h in helps if of_kind not in STATA_KINDS + ("bcf",) or of_kind in h or command != "predict")
        return re.sub(r"::|#", ".", name) in self.names


# ---- The manifest -----------------------------------------------------------------------------------------------------------------------

def r_exports():
    """{name: kind} of NAMESPACE: "export", or "method" as generic.class"""
    source = text_of("R", "NAMESPACE")
    out = {n: "export" for n in re.findall(r"^export\((\S+)\)", source, re.M)}
    out.update({f"{generic.split('::')[-1]}.{of}": "method" for generic, of in re.findall(r"^S3method\(([\w:]+),(\w+)\)", source, re.M)})
    return out


def read_manifest(problems):
    with open(ROOT / MANIFEST, encoding="utf-8", newline="") as f:
        rows = list(csv.reader(f))
    if not rows or rows[0] != HEADER:
        problems.append(f"{MANIFEST}: the header must be {','.join(HEADER)}")
        return []
    out = []
    for number, row in enumerate(rows[1:], 2):
        if len(row) != len(HEADER):
            problems.append(f"{MANIFEST}:{number}: {len(row)} cells, not {len(HEADER)}")
        else:
            out.append({**dict(zip(HEADER, row)), "line": number})
    return out


def open_items():
    """The open items of ROADMAP.md, and those of changes/*.md that wait to be merged into it, each as one text"""
    waiting = [re.split(r"^## ", p.read_text(encoding="utf-8"), flags=re.M) for p in sorted((ROOT / "changes").glob("*.md")) if p.name != "README.md"]
    waiting = ["\n" + part.partition("\n")[2] for parts in waiting for part in parts if part.startswith("ROADMAP")]
    items, current = [], None
    for line in [*text_of("ROADMAP.md").splitlines(), *"\n".join(waiting).splitlines(), ""]:
        if line.startswith("- "):
            current = [line] if line.startswith("- [ ]") else None
            if current:
                items.append(current)
        elif current is not None and line.startswith("  "):
            current.append(line)
        else:
            current = None
    return [" ".join(" ".join(i).split()) for i in items]


def in_roadmap(items, r_name, language):
    r_name, _, case = r_name.partition(" (")
    named = re.compile(r"(?<![\w.])" + re.escape(r_name) + r"(?![\w.]*\w)")
    spoken = re.compile(r"every language|(?<!\w)" + re.escape(LANGUAGES[language]) + r"(?![\w#])", re.I)
    return any(named.search(i) and spoken.search(i) and case.rstrip(")").lower() in i.lower() for i in items)


# The kinds of model that a row can be about, by S3 class or by the case in parentheses, and what the class (or type) of a name for it holds
KINDS = {"multiclass": "multiclass", "ordinal": "extended|ordinal", "additions to the sampler": "extended", "bcf": "bcf", "causal": "causal|wrapper", "survival": "survival|wrapper", "recurrent": "recurrent|wrapper",
         "hurdle": "hurdle|wrapper", "count": "count|wrapper"}


def kind_of_row(r_name):
    case = re.search(r"\((.*)\)$", r_name)
    if case and any(k in case[1] for k in KINDS):
        return next(k for k in KINDS if k in case[1])
    of = re.search(r"\.bartMachine(Causal|Survival|Recurrent|Hurdle|Count|BCF)\b", r_name)
    return of[1].lower() if of else None


def belongs_to_kind(name, kind, language):
    """A member of a class of that kind, or a function of Julia or Erlang for its type; a function that takes data and no model is taken at its word"""
    owner = re.search(r"\((?:::)?(\w+)\)$", name) if language in ("julia", "erlang") else re.match(r"(\w+)(?:\.|::|#)\w", name)
    if not owner:  # a plot takes numbers, not a model; a function that fits the kind has it in its name, as bart_machine_multiclass
        return language not in ("julia", "erlang") or name.startswith("plot_") or kind in name
    if owner[1].lower() in ("bart", "bartmachine", "plot", "plots", "options", "table") and language != "python":
        return True
    return re.search(KINDS[kind], owner[1], re.I) is not None


# Functions that take data and no model have one name for every kind: the package must then call what the C or C++ interface has for that kind
NEEDS = {"cov_importance_test (multiclass)": r"multiclass_permutation_test|MulticlassPermutationTest",
         # or bindings/cpp/bart_ordinal_call.hpp, which has them all (in the JavaScript of the package: ordinal_function)
         **{f"{r_name} (ordinal)": rf"\b(?:bart_)?ordinal_{call}\b|\bbart_ordinal_call\b|\bordinal_function\b" for r_name, call in (
             ("k_fold_cv", "k_fold_cv"), ("bartMachineCV", r"cv_\w+"), ("cov_importance_test", "permutation_test"), ("investigate_var_importance", "replicate_inclusion"),
             ("interaction_investigator", "replicate_interactions"), ("var_selection_by_permute", "select_variables"),
             ("var_selection_by_permute_cv", "select_variables_cv"))}}


def calls(language, pattern):
    paths = [p for p in (ROOT / language).rglob("*") if p.suffix in (".py", ".jl", ".cpp", ".cs", ".java", ".rs", ".go", ".php", ".erl", ".swift", ".m", ".rb", ".js", ".hpp")
             and not re.search(r"/(tests?|Tests|docs?|doc|engine|node_modules|target|build|_build|deps|obj|bin|vendor)/|_test\.|/test_", p.as_posix()[len(ROOT.as_posix()):])]
    return any(re.search(pattern, p.read_text(encoding="utf-8", errors="replace")) for p in paths)


def check_manifest(rows, problems):
    exports, seen = r_exports(), set()
    packages = {language: Package(language) for language in LANGUAGES}
    items = open_items()
    for row in rows:
        at = f"{MANIFEST}:{row['line']}: {row['r']}"
        if row["r"] in seen:
            problems.append(f"{at}: twice in the manifest")
        seen.add(row["r"])
        if row["kind"] not in ("export", "method", "option"):
            problems.append(f"{at}: kind is export, method or option (a feature of R that NAMESPACE does not list)")
        elif row["kind"] == "option" and not row["r"].startswith("options(") and not (
                re.search(r" \(.+\)$", row["r"]) and row["r"].split(" (")[0] in exports):
            problems.append(f"{at}: a row of kind option is a function of R's with the case in parentheses, or options(...)")
        elif row["kind"] != "option" and exports.get(row["r"]) != row["kind"]:
            problems.append(f"{at}: not an {row['kind']} of R/NAMESPACE")
        for language, package in packages.items():
            cell = row[language].strip()
            if cell == "missing":
                if not in_roadmap(items, row["r"], language):
                    problems.append(f"{at}: missing in {LANGUAGES[language]}, and no open item of ROADMAP.md (or waiting in changes/) names both")
            elif re.match(r"n/a\b", cell):
                if not re.fullmatch(r"n/a: \S.*", cell) and not (cell == "n/a" and row["reason"].strip()):
                    problems.append(f"{at}: n/a in {LANGUAGES[language]} without a reason in the last column or the cell")
            elif not cell:
                problems.append(f"{at}: the cell of {LANGUAGES[language]} is empty (a name, missing, or n/a with a reason)")
            else:
                kind = kind_of_row(row["r"])
                if row["r"] in NEEDS and not calls(language, NEEDS[row["r"]]):
                    problems.append(f"{at}: the package for {LANGUAGES[language]} does not call the interface's function for this")
                for name in cell.split("; "):
                    if kind and row["r"] not in NEEDS and language != "stata" and not belongs_to_kind(name, kind, language):
                        problems.append(f"{at}: {name} of {LANGUAGES[language]} is not of the kind {kind}")
                    if not package.has(name, kind):
                        problems.append(f"{at}: the package for {LANGUAGES[language]} has no public {name}")
    for name, kind in exports.items():
        if name not in seen:
            problems.append(f"{MANIFEST}: no row for {name} ({kind} of R/NAMESPACE)")


# ---- The parts of LANGUAGES.md that the manifest gives ----------------------------------------------------------------------------------

def code(cell):
    return "`" + cell.replace("|", "\\|") + "`"


def shown(cell):
    if cell == "missing" or re.match(r"n/a\b", cell):
        return "**missing**" if cell == "missing" else "–"
    return ", ".join(code(n[:-len(" (option)")]) + " (option)" if n.endswith(" (option)") else code(n) for n in cell.split("; "))


def table(rows, languages):
    out = ["| R | " + " | ".join(LANGUAGES[g] for g in languages) + " |", "|---" * (len(languages) + 1) + "|"]
    return out + [f"| {code(r['r'])} | " + " | ".join(shown(r[g]) for g in languages) + " |" for r in rows]


def among(languages):
    return ", ".join(LANGUAGES[g] for g in languages)


def generated(rows):
    groups = [["python", "ruby", "julia", "rust", "erlang"], ["javascript", "matlab", "java", "php", "swift"], ["csharp", "go", "stata"]]
    without = lambda r, what: [g for g in LANGUAGES if r[g] == what or what == "n/a" and r[g].startswith("n/a:")]
    only_r = [r for r in rows if len(without(r, "n/a")) + len(without(r, "missing")) == len(LANGUAGES)]
    lines = []
    for r in only_r:
        gap = "" if not without(r, "missing") else " Planned (ROADMAP.md)."
        lines.append(f"- {code(r['r'])}: {(r['reason'] or 'not yet in the other languages').rstrip('.')}.{gap}")
    some = [r for r in rows if r not in only_r and (without(r, "n/a") or without(r, "missing"))]
    differ = ["| R | not in | why |", "|---|---|---|"]
    for r in some:
        own = [f"{LANGUAGES[g]}: {r[g][len('n/a: '):].rstrip('.')}" for g in LANGUAGES if r[g].startswith("n/a:")]
        why = "; ".join([r["reason"].rstrip(".")] * any(r[g] == "n/a" for g in LANGUAGES) + own)
        where = [among(without(r, what)) + note for what, note in (("n/a", ""), ("missing", " (planned: ROADMAP.md)")) if without(r, what)]
        differ.append(f"| {code(r['r'])} | {'; '.join(where)} | {why} |")
    names = []
    for group in groups:
        names += table([r for r in rows if r not in only_r], group) + [""]
    return {"only-r": "\n".join(lines) if lines else "Nothing.",
            "differ": "\n".join(differ) if some else "Every other function of R's is in all 13 languages.",
            "names": "\n".join(names).rstrip()}


def with_generated(text, parts, problems):
    for part, content in parts.items():
        begin, end = f"<!-- generated from parity.csv by scripts/check_parity.py --write: {part} -->", f"<!-- end of {part} -->"
        if text.count(begin) != 1 or text.count(end) != 1 or text.index(begin) > text.index(end):
            problems.append(f"{GUIDE}: the marks of the generated part \"{part}\" are not there")
            continue
        text = text[:text.index(begin) + len(begin)] + "\n" + content + "\n" + text[text.index(end):]
    return text


def main():
    if sys.argv[1:2] == ["--names"]:
        print("\n".join(sorted(NAMES[sys.argv[2]]())))
        return
    problems = []
    rows = read_manifest(problems)
    guide = text_of(GUIDE)
    if rows:
        check_manifest(rows, problems)
        updated = with_generated(guide, generated(rows), problems)
        if "--write" in sys.argv[1:]:
            (ROOT / GUIDE).write_text(updated, encoding="utf-8")
        elif updated != guide:
            problems.append(f"{GUIDE}: not what {MANIFEST} gives: run scripts/check_parity.py --write")
    for p in problems:
        print(p)
    if problems:
        sys.exit(1)
    cells = [r[g] for r in rows for g in LANGUAGES]
    missing = [r["r"] + ": " + among([g for g in LANGUAGES if r[g] == "missing"]) for r in rows if "missing" in (r[g] for g in LANGUAGES)]
    print("".join(f"missing, with an item in the roadmap: {m}\n" for m in missing), end="")
    print(f"check_parity: {len(rows)} functions and cases of R in {len(LANGUAGES)} languages, {cells.count('missing')} missing, {sum(c.startswith('n/a') for c in cells)} not applicable")


if __name__ == "__main__":
    main()
