#!/usr/bin/env python3
"""Deletes idle folders with automatic temp names from /tmp: what mktemp, Python's tempfile, R, pytest, pip and this toolbox leave behind.

    scripts/dev/run clean-tmp [--delete] [--hours N] [--root DIR]...

Without --delete it only lists what would go. The folders searched are /tmp and /tmp/claude-<user id>, or those of --root, not deeper. A folder
goes only if all of this holds:

- its name is one that a program made up (NAMES below); a folder that somebody named is never touched, nor is a file or a symbolic link;
- it belongs to you;
- nothing in it, at any depth, has changed for N hours (default 12);
- no running program has it or anything in it as its working directory, open or mapped, or names it in its command line or environment;
- it holds no git repository, and no .tex, .docx or .odt file at its top, which may be somebody's manuscript.

The check of the running programs needs to see them all. In a sandbox or a container, where /proc shows only a few, --delete is refused: run it
outside. /tmp is in memory on many machines, so what is freed is memory too."""
import argparse
import glob
import os
import re
import shutil
import sys
import time

NAMES = re.compile(r"""(
    tmp\.[A-Za-z0-9]{10}                                # mktemp
  | tmp[a-z0-9_]{8}                                     # Python's tempfile
  | Rtmp[A-Za-z0-9]{6}                                  # an R session
  | pytest-of-[^/]+                                     # pytest
  | pip-[a-z]+(-[a-z]+)*-[a-z0-9_]{8}                   # pip-build-env-..., pip-unpack-...
  | (test-lang|vignettes|mcp-test)-[A-Za-z0-9]{6}       # scripts/dev/test_lang.sh, vignettes.sh, mcp/test_servers.sh
)""", re.VERBOSE)
DOCUMENTS = (".tex", ".docx", ".odt")


def sees_all_programs(proc="/proc"):
    """Process 1 is the system's own only outside of sandboxes and containers"""
    try:
        with open(os.path.join(proc, "1", "comm")) as f:
            return f.read().strip() in ("systemd", "init")
    except OSError:
        return False


def in_programs(proc="/proc"):
    """What the running programs have open or name, as one text"""
    found = []
    for p in glob.glob(os.path.join(proc, "[0-9]*")):
        if os.path.basename(p) == str(os.getpid()):
            continue
        for link in [os.path.join(p, "cwd"), os.path.join(p, "root")] + glob.glob(os.path.join(p, "fd", "*")):
            try:
                found.append(os.readlink(link))
            except OSError:  # it has ended, or is another user's
                pass
        for name in ("cmdline", "environ", "maps"):
            try:
                with open(os.path.join(p, name), "rb") as f:
                    found.append(f.read().decode(errors="replace").replace("\0", "\n"))
            except OSError:
                pass
    return "\n".join(found)


def is_used(folder, programs):
    return re.search(re.escape(folder) + r"(?![A-Za-z0-9_.-])", programs) is not None


def look(folder):
    """The time of the last change in the folder, its size on the disk, and whether it holds a git repository. OSError if something cannot be read"""
    def fail(error):
        raise error

    newest, size, git = os.lstat(folder).st_mtime, 0, False
    for here, folders, files in os.walk(folder, onerror=fail):
        git = git or ".git" in folders or ".git" in files
        for name in folders + files:
            s = os.lstat(os.path.join(here, name))
            newest, size = max(newest, s.st_mtime), size + s.st_blocks * 512
    return newest, size, git


def reason_to_keep(folder, programs, hours, now=None):
    """(None or why the folder stays, its size)"""
    try:
        if os.path.ismount(folder):
            return "a mount", 0
        newest, size, git = look(folder)
        if git:
            return "a git repository in it", size
        if any(name.lower().endswith(DOCUMENTS) for name in os.listdir(folder)):
            return "a document in it", size
    except OSError:
        return "not readable, or changing", 0
    if (time.time() if now is None else now) - newest < hours * 3600:
        return "changed lately", size
    return ("in use", size) if is_used(folder, programs) else (None, size)


def candidates(roots):
    for root in roots:
        try:
            names = sorted(os.listdir(root))
        except OSError:
            continue
        for name in names:
            path = os.path.join(root, name)
            if NAMES.fullmatch(name) and not os.path.islink(path) and os.path.isdir(path) and os.lstat(path).st_uid == os.getuid():
                yield path


def remove(folder):
    def make_writable(function, path, _):  # read-only folders, as package managers leave them
        try:
            os.chmod(os.path.dirname(path), 0o700)
            function(path)
        except OSError:
            pass

    if sys.version_info >= (3, 12):
        shutil.rmtree(folder, onexc=make_writable)
    else:
        shutil.rmtree(folder, onerror=make_writable)
    return not os.path.lexists(folder)


def main(argv=None, proc="/proc"):
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0], epilog="See the top of this file for the rules.")
    parser.add_argument("--delete", action="store_true", help="delete them (default: only list them)")
    parser.add_argument("--hours", type=float, default=12, help="idle for at least so many hours (default 12, at least 1)")
    parser.add_argument("--root", action="append", help="where to look (default /tmp and /tmp/claude-<user id>)")
    args = parser.parse_args(argv)
    if not args.hours >= 1:
        parser.error("--hours must be at least 1")
    complete = sees_all_programs(proc)
    if args.delete and not complete:
        print("Not all running programs can be seen from here (a sandbox or a container), so a folder in use could be taken for an idle one. Run it outside.")
        print("RESULT clean-tmp fail (sandbox)")
        return 1
    roots = [os.path.realpath(r) for r in args.root or ["/tmp", f"/tmp/claude-{os.getuid()}"]]
    programs, kept, idle = in_programs(proc), {}, []
    for folder in candidates(roots):
        why, size = reason_to_keep(folder, programs, args.hours)
        if why is None:
            idle.append((size, folder))
        else:
            n, total = kept.get(why, (0, 0))
            kept[why] = (n + 1, total + size)
    done = freed = 0
    if args.delete:
        programs = in_programs(proc)  # again: listing can take a while
    for size, folder in sorted(idle, reverse=True):
        if args.delete:
            if reason_to_keep(folder, programs, args.hours)[0] is not None or not remove(folder):
                print(f"  left, in use by now or not deletable: {folder}")
                continue
        elif done < 20:
            print(f"  {size / 2**20:8.1f} MB  {folder}")
        done, freed = done + 1, freed + size
    if not args.delete and done > 20:
        print(f"  ... and {done - 20} smaller ones")
    for why, (n, total) in sorted(kept.items()):
        print(f"  kept {n} ({total / 2**20:.0f} MB): {why}")
    if not args.delete and not complete:
        print("  From here not all running programs can be seen: some of these may be in use.")
    print(f"RESULT clean-tmp ok {'deleted' if args.delete else 'would delete'} {done} folders, {freed / 2**20:.0f} MB")
    return 0


if __name__ == "__main__":
    sys.exit(main())
