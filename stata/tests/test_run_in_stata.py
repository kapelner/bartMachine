"""run_in_stata.py's parts that differ between Windows and the other platforms, on any platform and without Stata: how Stata, the Python and the
plugin are found, the command line, the paths that a session gets, and a whole run with a script in the place of Stata."""
import os
import subprocess
import sys
from pathlib import Path, PureWindowsPath

import pytest

import run_in_stata as runner


@pytest.fixture
def clean(monkeypatch):
    """No Stata, Python or plugin named by the environment, and nothing on the PATH"""
    for name in ("STATA", "BARTMACHINE_PYTHON", "BARTMACHINE_PLUGIN"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setattr(runner.shutil, "which", lambda name: None)
    return monkeypatch


def touch(path):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.touch()
    return str(path)


def test_the_newest_stata_of_windows_is_found(clean, tmp_path):
    clean.setattr(runner, "WINDOWS", True)
    clean.setenv("ProgramFiles", str(tmp_path))
    assert runner.find_stata() is None
    touch(tmp_path / "Stata" / "StataMP-64.exe")  # not a folder of Stata's installer
    touch(tmp_path / "Stata19" / "setup.exe")
    assert runner.find_stata() is None
    # each one is better than those before it: a newer version, StataNow, a larger edition
    for name in ("Stata9/StataMP-64.exe", "Stata18/StataMP-64.exe", "Stata19/StataBE-64.exe", "Stata19/StataMP-64.exe", "StataNow19/StataBE-64.exe",
                 "StataNow19/StataSE-64.exe", "StataNow19/StataMP-64.exe"):
        assert runner.find_stata() != str(tmp_path / name)
        assert runner.find_stata(touch(tmp_path / name)) == str(tmp_path / name)
        assert runner.find_stata() == str(tmp_path / name)


def test_a_stata_on_the_path_or_given_comes_first(clean, tmp_path):
    on_path = {"StataSE-64.exe": r"D:\Stata\StataSE-64.exe", "stata-se": "/opt/stata/stata-se"}
    clean.setattr(runner.shutil, "which", on_path.get)
    clean.setenv("ProgramFiles", str(tmp_path / "programs"))
    touch(tmp_path / "programs" / "StataNow19" / "StataMP-64.exe")
    clean.setattr(runner, "WINDOWS", True)
    assert runner.find_stata() == on_path["StataSE-64.exe"]
    clean.setattr(runner, "WINDOWS", False)
    assert runner.find_stata() == on_path["stata-se"]
    given = touch(tmp_path / "mine")
    clean.setenv("STATA", given)
    assert runner.find_stata() == given
    assert runner.find_stata(str(tmp_path / "nowhere")) is None


def test_the_unix_stata_in_the_home_folder(clean, tmp_path):
    clean.setattr(runner, "WINDOWS", False)
    clean.setattr(runner.Path, "home", lambda: tmp_path)
    assert runner.find_stata() is None
    se = touch(tmp_path / "stata" / "stata-se")
    assert runner.find_stata() == se
    assert runner.find_stata() != touch(tmp_path / "stata" / "stata-mp") == runner.find_stata()


def test_the_python(clean):
    clean.setattr(runner, "WINDOWS", True)
    assert runner.find_python() == sys.executable
    clean.setattr(runner, "WINDOWS", False)
    assert runner.find_python() == str(Path.home() / ".venvs" / "bartmachine" / "bin" / "python")
    clean.setenv("BARTMACHINE_PYTHON", "from the environment")
    assert runner.find_python() == "from the environment"
    assert runner.find_python("given") == "given"


def test_the_plugin_of_windows(clean, tmp_path):
    clean.setattr(runner, "REPO", tmp_path)
    assert runner.find_windows_plugin() is None
    placed = touch(tmp_path / "build" / "stata" / "bartmachine_win64.plugin")
    assert Path(runner.find_windows_plugin()) == Path(placed).resolve()
    other = touch(tmp_path / "other.plugin")
    clean.chdir(tmp_path)
    clean.setenv("BARTMACHINE_PLUGIN", "other.plugin")
    assert Path(runner.find_windows_plugin()) == Path(other).resolve()  # absolute: Stata and vignette_run.py run elsewhere
    clean.setenv("BARTMACHINE_PLUGIN", "nowhere.plugin")
    assert runner.find_windows_plugin() is None


def test_the_command_line(monkeypatch):
    monkeypatch.setattr(runner, "WINDOWS", False)
    assert runner.batch_command("stata-mp", "run_help.do") == ["stata-mp", "-b", "do", "run_help.do"]
    monkeypatch.setattr(runner, "WINDOWS", True)
    command = runner.batch_command(r"C:\Program Files\StataNow19\StataMP-64.exe", "run_help.do")
    # what Windows gets from Python's subprocess
    assert subprocess.list2cmdline(command) == r'"C:\Program Files\StataNow19\StataMP-64.exe" /e do run_help.do'


def test_the_preamble_with_paths_of_windows():
    python = r"C:\Program Files\Python313\python.exe"
    work, repo = PureWindowsPath(r"C:\Users\Some One\Temp\bm"), PureWindowsPath(r"C:\Users\Some One\bartMachine")
    lines = runner.preamble(work, python, 4, repo=repo).split("\n")
    assert 'sysdir set PLUS "C:/Users/Some One/Temp/bm/ado/plus"' in lines
    assert 'sysdir set PERSONAL "C:/Users/Some One/Temp/bm/ado/personal"' in lines
    assert 'net install bartmachine, from("C:/Users/Some One/Temp/bm/net") replace' in lines
    assert 'global BM_REPO "C:/Users/Some One/bartMachine"' in lines
    assert 'global BM_WORK "C:/Users/Some One/Temp/bm"' in lines
    # as [P] PyStata integration writes it for Windows; the only path with backslashes
    assert [line for line in lines if "\\" in line] == [f'python set exec "{python}"']


def test_the_do_files_have_no_backslash_before_a_macro_and_quote_temporary_files():
    for path in runner.HERE.glob("stata_*.do"):
        text = path.read_text(encoding="utf-8")
        assert "\\$" not in text and "\\`" not in text, path.name
        assert "save `" not in text and "use `" not in text, path.name  # the folder of temporary files can have a space


# In the place of Stata: takes the command line of batch mode, and leaves the log in the current folder
STAND_IN = """#!{python}
import pathlib, sys
flag, do, name = sys.argv[1:]
text = pathlib.Path(name).read_text(encoding="utf-8")
assert flag == "{flag}" and do == "do" and pathlib.Path("../bindings/reference").is_dir()
assert pathlib.Path("../bindings").is_symlink() == ({flag!r} == "-b")
pathlib.Path(name).with_suffix(".log").write_text(text + "\\n{end}\\n", encoding="utf-8")
"""


@pytest.mark.skipif(sys.platform == "win32", reason="a script cannot stand in for an .exe")
@pytest.mark.parametrize("windows", [False, True])
@pytest.mark.parametrize("passes", [True, False])
def test_a_run_with_a_script_in_the_place_of_stata(monkeypatch, tmp_path, capsys, windows, passes):
    import host

    monkeypatch.setattr(runner, "WINDOWS", windows)
    # what the reading side of main() sees: pytest's stdout has no reconfigure on some versions
    monkeypatch.setattr(sys.stdout, "reconfigure", lambda **options: None, raising=False)
    monkeypatch.setenv("BARTMACHINE_PLUGIN", str(host.plugin_path()))
    script = tmp_path / "stata with a space"
    script.write_text(STAND_IN.format(python=sys.executable, flag="/e" if windows else "-b", end=runner.PASSED if passes else "r(198);"))
    os.chmod(script, 0o755)
    monkeypatch.setattr(sys, "argv", ["run_in_stata.py", "--stata", str(script), "--python", sys.executable, "--work", str(tmp_path / "work"), "help"])
    assert runner.main() == (0 if passes else 1)
    shown = capsys.readouterr().out
    assert ("1 of 1 tests passed" in shown) if passes else ("r(198)" in shown and "0 of 1 tests passed" in shown)


def test_without_a_plugin_for_windows_nothing_is_built(clean, tmp_path, capsys):
    clean.setattr(runner, "WINDOWS", True)
    clean.setattr(runner, "REPO", tmp_path)
    clean.setattr(sys.stdout, "reconfigure", lambda **options: None, raising=False)
    clean.setattr(sys, "argv", ["run_in_stata.py", "--stata", touch(tmp_path / "StataMP-64.exe"), "--python", sys.executable])
    assert runner.main() == 1
    assert "stata-plugin-windows-x86_64" in capsys.readouterr().out
