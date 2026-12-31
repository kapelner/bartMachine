#!/usr/bin/env python3
"""Tests of scripts/dev/clean_tmp.py: every rule that keeps a folder, on made-up folders and a made-up /proc."""
import contextlib
import io
import os
import sys
import tempfile
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "dev"))
sys.dont_write_bytecode = True
import clean_tmp  # noqa: E402

failures = 0
OLD = time.time() - 48 * 3600


def check(condition, what):
    global failures
    if not condition:
        failures += 1
        print(f"clean_tmp: {what}")


def age(top):
    for here, folders, files in os.walk(top, topdown=False):
        for name in files + folders:
            os.utime(os.path.join(here, name), (OLD, OLD), follow_symlinks=False)
    os.utime(top, (OLD, OLD))


def folder(root, name, *files):
    path = os.path.join(root, name)
    os.makedirs(path)
    for f in files or ("a/b.txt",):
        os.makedirs(os.path.dirname(os.path.join(path, f)), exist_ok=True)
        with open(os.path.join(path, f), "w") as out:
            out.write("x")
    age(path)
    return path


def program(proc, pid, cwd="/", cmdline="", environ="", maps="", fd=None):
    p = os.path.join(proc, str(pid))
    os.makedirs(os.path.join(p, "fd"))
    os.symlink(cwd, os.path.join(p, "cwd"))
    if fd:
        os.symlink(fd, os.path.join(p, "fd", "3"))
    for name, text in (("cmdline", cmdline), ("environ", environ), ("maps", maps), ("comm", "systemd\n" if pid == 1 else "x\n")):
        with open(os.path.join(p, name), "w") as f:
            f.write(text)


def run(*args, proc):
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        code = clean_tmp.main(list(args), proc=proc)
    return code, out.getvalue()


for name in ("tmp.6FEBXSfYE7", "tmpab12cd_9", "RtmpkuOccv", "pytest-of-someone", "pip-build-env-nw2zomze", "pip-unpack-1a3ypje5", "test-lang-nmKGiy", "mcp-test-u34ngL", "vignettes-aB3dE6"):
    check(clean_tmp.NAMES.fullmatch(name), f"{name} is an automatic name")
for name in ("bakeoff", "tmp", "tmpfiles", "tmp.old", "results", "bartmachine-slots", "test-lang", "Rtmp", "s", "claude-1000", "pip-cache", "tmp.6FEBXSfYE7.bak", "manuscript"):
    check(not clean_tmp.NAMES.fullmatch(name), f"{name} is a name that somebody gave")

with tempfile.TemporaryDirectory() as work:
    work = os.path.realpath(work)
    root, proc, elsewhere = (os.path.join(work, d) for d in ("root", "proc", "elsewhere"))
    os.makedirs(root), os.makedirs(proc)
    precious = folder(work, "elsewhere", "precious.txt")
    idle = [folder(root, "tmp.AAAAAAAAAA"), folder(root, "Rtmpaaaaaa"), folder(root, "test-lang-aaaaaa", "venv/bin/python")]
    os.symlink(precious, os.path.join(idle[0], "link"))  # what it points to must survive
    age(idle[0])
    os.chmod(os.path.join(idle[1], "a"), 0o500)  # a read-only folder in it
    keep = {"named": folder(root, "bakeoff"), "a repository": folder(root, "tmp.BBBBBBBBBB", "x/.git/HEAD"), "a manuscript": folder(root, "tmp.CCCCCCCCCC", "paper.tex"),
            "its working directory": folder(root, "tmp.DDDDDDDDDD"), "an open file": folder(root, "tmp.EEEEEEEEEE"), "a command line": folder(root, "tmp.FFFFFFFFFF"),
            "an environment": folder(root, "tmp.GGGGGGGGGG"), "a mapped library": folder(root, "tmp.HHHHHHHHHH"), "changed deep inside": folder(root, "tmp.IIIIIIIIII", "a/b/c/d.txt")}
    os.utime(os.path.join(keep["changed deep inside"], "a/b/c/d.txt"))
    with open(os.path.join(root, "tmp.JJJJJJJJJJ"), "w"):
        pass
    os.utime(os.path.join(root, "tmp.JJJJJJJJJJ"), (OLD, OLD))
    keep["a file"] = os.path.join(root, "tmp.JJJJJJJJJJ")
    os.symlink(precious, os.path.join(root, "tmp.KKKKKKKKKK"))
    keep["a link"] = os.path.join(root, "tmp.KKKKKKKKKK")
    os.utime(keep["a link"], (OLD, OLD), follow_symlinks=False)
    program(proc, 1)
    program(proc, 20, cwd=keep["its working directory"] + "/a", fd=keep["an open file"] + "/a/b.txt")
    program(proc, 21, cmdline=f"Rscript\0{keep['a command line']}/run.R\0", environ=f"A=1\0R_LIBS={keep['an environment']}\0", maps=f"7f00-7f01 r-xp 0 0 0  {keep['a mapped library']}/x.so\n")
    program(proc, 22, cmdline=f"cat\0{idle[0]}2/x\0")  # another folder, whose name begins the same

    code, out = run("--root", root, proc=proc)
    check(code == 0 and "would delete 3 folders" in out and all(map(os.path.isdir, idle)), f"the list names the three idle folders and deletes nothing:\n{out}")
    sandbox = os.path.join(work, "sandbox")
    program(sandbox, 2)
    code, out = run("--root", root, "--delete", proc=sandbox)
    check(code == 1 and "RESULT clean-tmp fail" in out and all(map(os.path.isdir, idle)), "--delete is refused where not all programs can be seen")
    code, out = run("--root", root, "--delete", "--hours", "72", proc=proc)
    check("deleted 0 folders" in out and all(map(os.path.isdir, idle)), "--hours is obeyed")
    code, out = run("--root", root, "--delete", proc=proc)
    check(code == 0 and "deleted 3 folders" in out and not any(map(os.path.lexists, idle)), f"the three idle folders are deleted:\n{out}")
    for why, path in keep.items():
        check(os.path.lexists(path), f"a folder is kept: {why}")
    check(os.path.exists(os.path.join(precious, "precious.txt")), "what a link points to is kept")

print("test_clean_tmp:", "ok" if not failures else f"{failures} failed")
sys.exit(failures > 0)
