"""Runs the package in real Stata: installs it into a scratch folder and runs the test do-files of stata/tests (stata_*.do).

    python stata/tests/run_in_stata.py [--python PYTHON] [--stata STATA] [--work DIR] [--keep] [TEST ...]

- Stata: --stata, else the environment variable STATA, else stata-mp, stata-se or stata on the PATH, else ~/stata/stata-mp (-se, plain). On
  Windows: StataMP-64.exe, StataSE-64.exe or StataBE-64.exe on the PATH, else in the newest C:\\Program Files\\StataNow<N> or Stata<N>. Without
  one, every test is skipped and the exit code is 0.
- The plugin: BARTMACHINE_PLUGIN, else build/stata/bartmachine.plugin of the repository, which is built if it is not there (tests/host.py). On
  Windows it is not built: BARTMACHINE_PLUGIN, else build/stata/bartmachine_win64.plugin, which release-stata.yml makes. It is put beside the files
  of stata/ under the name that bartmachine.pkg gives it on this platform.
- Python: --python, else BARTMACHINE_PYTHON, else ~/.venvs/bartmachine/bin/python (on Windows, the Python that runs this script): a Python with the
  bartmachine package of this tree, which only the tests need, to compare. It is set with `python set exec` for this session only (without
  `permanently`).
- Nothing is installed into the user's ado folders: sysdir PLUS and PERSONAL point into the scratch folder, where `net install bartmachine,
  from(<that folder>)` puts the package (as a user installs it).
- Every session runs with `set varabbrev off`, which SSC requires.
- Each test is a do-file of stata/tests named stata_<name>.do, run in batch mode (stata -b do, on Windows /e do), in its own Stata session;
  it passes if its log ends with the line BM_TEST_PASSED (any error stops a do-file before it). TEST: names (e.g. commands vignette) to run only
  those.

Exit code 0 if every test passed (or there is no Stata), else 1. The logs stay in the scratch folder with --keep (its path is printed).

On Windows this runs in a Python for Windows, not in WSL: the Python inside Stata has to be one too. stata/TESTED.md has the steps."""
import argparse
import os
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
STATA_DIR = HERE.parent
REPO = STATA_DIR.parent
PASSED = "BM_TEST_PASSED"
WINDOWS = sys.platform == "win32"
WINDOWS_STATA = ("StataMP-64.exe", "StataSE-64.exe", "StataBE-64.exe")  # [GSW] B.2


def find_windows_stata(program_files):
    """The Stata of the newest version in these folders (StataNow19 before Stata19), and of its editions MP before SE before BE"""
    found = []
    for root in program_files:
        for folder in Path(root).glob("Stata*"):
            version = re.fullmatch(r"Stata(Now)?(\d+)", folder.name)
            for rank, name in enumerate(WINDOWS_STATA):
                if version and (folder / name).exists():
                    found.append(((int(version[2]), version[1] is not None, -rank), str(folder / name)))
    return max(found)[1] if found else None


def find_stata(given=None):
    for candidate in [given, os.environ.get("STATA")]:
        if candidate:
            return candidate if Path(candidate).exists() or shutil.which(candidate) else None
    for name in WINDOWS_STATA if WINDOWS else ("stata-mp", "stata-se", "stata"):
        if shutil.which(name):
            return shutil.which(name)
    if WINDOWS:
        return find_windows_stata([os.environ.get("ProgramFiles", r"C:\Program Files")])
    for name in ("stata-mp", "stata-se", "stata"):
        path = Path.home() / "stata" / name
        if path.exists():
            return str(path)
    return None


def find_python(given=None):
    default = sys.executable if WINDOWS else str(Path.home() / ".venvs" / "bartmachine" / "bin" / "python")
    return given or os.environ.get("BARTMACHINE_PYTHON") or default


def find_windows_plugin():
    """The plugin for Windows as an absolute path, or None: tests/host.py would try to build one"""
    given = os.environ.get("BARTMACHINE_PLUGIN")
    path = Path(given) if given else REPO / "build" / "stata" / "bartmachine_win64.plugin"
    return str(path.resolve()) if path.exists() else None


def batch_command(stata, do_file):
    """Runs a do-file of the current folder and leaves its log there. /e, not /b, on Windows: /b waits for a click at the end ([GSW] B.5)"""
    return [stata, "/e" if WINDOWS else "-b", "do", do_file]


def tests():
    return sorted(p.stem[len("stata_"):] for p in HERE.glob("stata_*.do"))


def package_folder(work):
    """What a user installs from: the files of bartmachine.pkg, with the plugin of this platform"""
    sys.path.insert(0, str(HERE))
    from host import plugin_path

    folder = work / "net"
    shutil.rmtree(folder, ignore_errors=True)
    folder.mkdir()
    lines = (STATA_DIR / "bartmachine.pkg").read_text(encoding="utf-8").splitlines()
    for name in ["stata.toc", "bartmachine.pkg"] + [line.split()[1] for line in lines if line.startswith("f ")]:
        shutil.copy(STATA_DIR / name, folder)
    name = {"linux": "linux64", "darwin": "macarm64" if platform.machine() == "arm64" else "macintel64"}.get(sys.platform, "win64")
    shutil.copy(plugin_path(), folder / f"bartmachine_{name}.plugin")
    return folder


def preamble(work, python, threads, repo=REPO):
    """What every session does first: the scratch ado folders, the Python, the package installed as a user installs it. Paths have forward slashes,
    which Stata takes on Windows too: a backslash before a macro ($ or `) keeps it from being expanded."""
    return "\n".join([
        "version 16",
        "clear all",
        "set more off",
        "set linesize 255",
        "set varabbrev off",  # SSC requires that programs work with variable abbreviation off
        f'sysdir set PLUS "{(work / "ado" / "plus").as_posix()}"',
        f'sysdir set PERSONAL "{(work / "ado" / "personal").as_posix()}"',
        f'python set exec "{python}"',
        f'net install bartmachine, from("{(work / "net").as_posix()}") replace',
        f'global BM_REPO "{repo.as_posix()}"',
        f'global BM_WORK "{work.as_posix()}"',
        f'global BM_PYTHON "{python.replace(chr(92), "/")}"',
        f'global BM_THREADS {threads}',
        "",
    ])


def vignette_driver(work_folder):
    """bartmachine_vignette.do with a call of vignette_hook after each of its top-level lines and at the end of each block (* ==> N), so that the
    numbers that vignette_run.py records can be recorded from real Stata"""
    import base64

    # each call imports the hook again: clear all at the top of the do-file may clear Python's state (the hook keeps nothing before it)
    hook = f'python: __import__("sys").path.insert(0, r"{HERE.as_posix()}"); import vignette_hook;'
    out = []
    block, depth = "setup", 0
    for raw in (STATA_DIR / "bartmachine_vignette.do").read_text(encoding="utf-8").splitlines():
        line = raw.strip()
        marker = re.match(r"\* ==> (\S+)", line)
        if marker and depth == 0:
            out.append(f'{hook} vignette_hook.end_block("{block}")')
            block = marker.group(1)
        out.append(raw)
        if line.startswith(("*", "capture ")) or not line or line.endswith("///"):  # after capture, _rc is still to be read
            continue
        depth += line.count("{") - line.count("}")
        if depth == 0 and not line.startswith("}"):
            out.append(f'{hook} vignette_hook.after_line("{block}", "{base64.b64encode(line.encode()).decode()}")')
        elif depth == 0 and line.startswith("}"):
            out.append(f'{hook} vignette_hook.after_line("{block}", "{base64.b64encode(line.encode()).decode()}")')
    out.append(f'{hook} vignette_hook.end_block("{block}")')
    out.append(f'{hook} vignette_hook.finish(r"{(work_folder / "vignette_dump.json").as_posix()}")')
    return "\n".join(out) + "\n"


def compare_vignette(python, dump):
    """vignette_run.py records the numbers from the dump and compares them with R's (in the Python of the package, which it needs)"""
    result = subprocess.run([python, "-X", "utf8", str(HERE / "vignette_run.py"), "--compare-dump", str(dump)], capture_output=True, text=True,
                            encoding="utf-8")
    lines = result.stdout.strip().splitlines() + (result.stderr.strip().splitlines()[-5:] if result.returncode else [])
    return result.returncode == 0, lines


def place_bindings(folder):
    """bindings/ of the repository in this folder: a link, on Windows a copy, since a link needs a privilege there"""
    if WINDOWS:
        shutil.copytree(REPO / "bindings", folder / "bindings")
    else:
        (folder / "bindings").symlink_to(REPO / "bindings")


def run_test(stata, name, work, python, threads):
    folder = work / name
    if folder.exists():
        shutil.rmtree(folder)
    (folder / "stata").mkdir(parents=True)
    # the vignette and the example run from a folder stata/ beside a link to the repository's bindings (data of R's vignette)
    place_bindings(folder)
    driver = folder / "stata" / f"run_{name}.do"
    body = f'do "{(HERE / f"stata_{name}.do").as_posix()}"\n'
    if name == "vignette":  # the do-file itself, with the calls that keep its numbers
        (folder / "stata" / "vignette_driver.do").write_text(vignette_driver(folder), encoding="utf-8")
        body = f'do "{(folder / "stata" / "vignette_driver.do").as_posix()}"\n'
    driver.write_text(preamble(work, python, threads) + f'cd "{(folder / "stata").as_posix()}"\n' + body + f'display "{PASSED}"\n',
                      encoding="utf-8")
    started = time.time()
    subprocess.run(batch_command(stata, driver.name), cwd=driver.parent, stdin=subprocess.DEVNULL, check=False,
                   env=dict(os.environ, BARTMACHINE_THREADS=str(threads)))
    log = driver.with_suffix(".log")
    text = log.read_text(encoding="utf-8", errors="replace") if log.exists() else ""
    ok = re.search(rf"^{PASSED}\s*$", text, re.M) is not None
    error = ""
    if not ok:
        found = re.findall(r"^r\((\d+)\);\s*$", text, re.M)
        lines = text.rstrip().splitlines()
        error = (f"r({found[-1]})" if found else "no error code") + ": " + (" | ".join(lines[-8:]) if log.exists() else "Stata wrote no log")
    if ok and name == "vignette":
        ok, lines = compare_vignette(python, folder / "vignette_dump.json")
        (folder / "vignette_comparison.txt").write_text("\n".join(lines) + "\n", encoding="utf-8")
        print("\n".join(f"        {line}" for line in lines if not line.startswith("same")))
        if not ok:
            error = f"the vignette's numbers differ from R's, or were not compared: see {folder / 'vignette_comparison.txt'}"
    return ok, time.time() - started, log, error


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("names", nargs="*", help="tests to run (default: all)")
    parser.add_argument("--stata")
    parser.add_argument("--python")
    parser.add_argument("--work", help="scratch folder (default: a new temporary one)")
    parser.add_argument("--keep", action="store_true", help="keep the scratch folder and its logs")
    parser.add_argument("--threads", type=int, default=int(os.environ.get("BARTMACHINE_THREADS", 4)))
    args = parser.parse_args()
    if WINDOWS:  # a console or a redirected output with an old code page
        sys.stdout.reconfigure(errors="replace")
    stata = find_stata(args.stata)
    if stata is None:
        names = "StataMP-64.exe, StataSE-64.exe or StataBE-64.exe" if WINDOWS else "stata-mp, stata-se or stata"
        print(f"SKIPPED: no Stata found (set STATA, or put {names} on the PATH)")
        return 0
    python = find_python(args.python)
    if not Path(python).exists():
        print(f"FAILED: the Python {python} does not exist (give --python or BARTMACHINE_PYTHON: a Python with the package bartmachine)")
        return 1
    check = subprocess.run([python, "-c", "import bartmachine; print(bartmachine.__version__)"], capture_output=True, text=True)
    if check.returncode != 0:
        print(f"FAILED: {python} cannot import bartmachine: {check.stderr.strip().splitlines()[-1] if check.stderr.strip() else ''}")
        return 1
    if WINDOWS:
        plugin = find_windows_plugin()
        if plugin is None:
            print("FAILED: no plugin for Windows: put bartmachine_win64.plugin (the artifact stata-plugin-windows-x86_64 of release-stata.yml) into "
                  f"{REPO / 'build' / 'stata'}, or set BARTMACHINE_PLUGIN to it")
            return 1
        os.environ["BARTMACHINE_PLUGIN"] = plugin  # read by tests/host.py, here and in vignette_run.py
    names = args.names or tests()
    unknown = [n for n in names if n not in tests()]
    if unknown:
        print(f"unknown tests: {' '.join(unknown)} (there are: {' '.join(tests())})")
        return 1
    work = Path(args.work).resolve() if args.work else Path(tempfile.mkdtemp(prefix="bartmachine_stata_"))
    work.mkdir(parents=True, exist_ok=True)
    if WINDOWS:
        work = work.resolve()  # TEMP can be a short name (C:\Users\SOMEON~1)
    print(f"Stata: {stata}\nPython: {python} (bartmachine {check.stdout.strip()})\nscratch: {work}")
    package_folder(work)
    failures = 0
    for name in names:
        ok, seconds, log, error = run_test(stata, name, work, python, args.threads)
        failures += not ok
        print(f"{'PASSED' if ok else 'FAILED'}  {name}  ({seconds:.0f} s)  {log or error}")
        if not ok:
            print(f"        {error}")
    print(f"{len(names) - failures} of {len(names)} tests passed")
    if not args.keep and failures == 0 and not args.work:
        shutil.rmtree(work, ignore_errors=True)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
