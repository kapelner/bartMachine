#!/usr/bin/env python3
"""
Collects the source code of the GCC runtime libraries (libgomp, libstdc++, libgcc_s) that auditwheel copied into the Linux wheels of the Python package.

They are under the GPL 3 with the GCC Runtime Library Exception, so whoever distributes them has to offer their source. release-python.yml attaches what
this script collects to the GitHub release of the same version, and publishes nothing if it fails.

Usage: collect_gcc_sources.py WHEELS OUT        WHEELS: the folder of the wheels; OUT: a new folder
       collect_gcc_sources.py --list WHEELS     only prints the packages

The packages and their versions are read from each wheel's SBOM (sboms/auditwheel.cdx.json). For AlmaLinux (manylinux) the source package is saved. For
Alpine (musllinux): the folder main/gcc of aports at the commit that has this version, and GCC's archive, checked against the SHA-512 there.
A library in bartmachine.libs that no SBOM names, or a package of another kind, is an error.
"""
import hashlib
import json
import re
import sys
import time
import urllib.parse
import urllib.request
import zipfile
from pathlib import Path

ALMA = ["https://vault.almalinux.org/{major}/{repo}/Source/Packages/", "https://repo.almalinux.org/vault/{major}/{repo}/Source/Packages/"]
APORTS = "https://gitlab.alpinelinux.org/api/v4/projects/alpine%2Faports/repository/"
GNU = ["https://ftp.gnu.org/gnu/gcc/gcc-{v}/gcc-{v}.tar.xz", "https://gcc.gnu.org/pub/gcc/releases/gcc-{v}/gcc-{v}.tar.xz"]
GCC_PACKAGES = {"libgomp", "libgcc", "libstdc++"}


def fetch(urls, path=None):
    """The content of the first address that answers, or, with PATH, saved there"""
    problems = []
    for attempt in range(3):
        for url in urls:
            try:
                with urllib.request.urlopen(urllib.request.Request(url, headers={"User-Agent": "collect-gcc-sources"}), timeout=60) as answer:
                    if path is None:
                        return answer.read()
                    with open(path, "wb") as out:
                        while block := answer.read(1 << 20):
                            out.write(block)
                    return path
            except OSError as problem:
                problems.append(f"{url}: {problem}")
        time.sleep(5 * (attempt + 1))
    sys.exit("collect_gcc_sources: nothing to download:\n  " + "\n  ".join(problems))


def packages(folder):
    """{(distribution, version)} of the GCC packages in the Linux wheels of FOLDER"""
    found = set()
    wheels = sorted(p for p in Path(folder).rglob("*.whl") if "linux" in p.name)
    if not wheels:
        sys.exit(f"collect_gcc_sources: no Linux wheel in {folder}")
    for wheel in wheels:
        with zipfile.ZipFile(wheel) as z:
            libraries = {re.sub(r"-[0-9a-f]{8}\.so.*$", "", Path(n).name) for n in z.namelist() if ".libs/" in n and ".so" in n}
            sboms = [n for n in z.namelist() if n.endswith("sboms/auditwheel.cdx.json")]
            named = set()
            for sbom in sboms:
                for component in json.loads(z.read(sbom))["components"]:
                    purl = urllib.parse.unquote(component["purl"].split("#")[0].split("?")[0])
                    if purl.startswith("pkg:pypi/bartmachine@"):
                        continue
                    match = re.fullmatch(r"pkg:(?:rpm|apk)/(almalinux|alpine)/([^@]+)@(.+)", purl)
                    if not match or match[2] not in GCC_PACKAGES:
                        sys.exit(f"collect_gcc_sources: {wheel.name} holds {purl}, whose source and license this script does not know")
                    named.add(match[2])
                    found.add((match[1], match[3]))
        # libgcc_s is in the package libgcc
        missing = {library.replace("libgcc_s", "libgcc") for library in libraries} - named
        if missing:
            sys.exit(f"collect_gcc_sources: {wheel.name} holds {', '.join(sorted(missing))}, which its SBOM does not name")
    return sorted(found)


def collect_almalinux(version, out):
    major = re.search(r"\.el(\d+)", version)[1]
    name = f"gcc-{version}.src.rpm"
    urls = [base.format(major=major, repo=repo) + name for repo in ("BaseOS", "AppStream") for base in ALMA]
    fetch(urls, out / name)
    if (out / name).open("rb").read(4) != b"\xed\xab\xee\xdb":
        sys.exit(f"collect_gcc_sources: {name} is not an RPM package")


def collect_alpine(version, out):
    pkgver, pkgrel = version.rsplit("-r", 1)

    def recipe(commit):
        return fetch([APORTS + f"files/main%2Fgcc%2FAPKBUILD/raw?ref={commit}"]).decode()

    def is_wanted(text):
        return re.search(r"^pkgver=(\S+)", text, re.M)[1] == pkgver and re.search(r"^pkgrel=(\d+)", text, re.M)[1] == pkgrel

    branches = json.loads(fetch([APORTS + "branches?search=-stable&per_page=100"]))
    names = [b["name"] for b in branches if re.fullmatch(r"3\.\d+-stable", b["name"])]
    for branch in sorted(names, key=lambda n: -int(n[2:].split("-")[0]))[:8]:
        commits = json.loads(fetch([APORTS + f"commits?path=main/gcc&ref_name={branch}&per_page=15"]))
        for commit in commits:
            text = recipe(commit["id"])
            if is_wanted(text):
                break
        else:
            continue
        break
    else:
        sys.exit(f"collect_gcc_sources: no commit of aports has gcc {version}")
    fetch([APORTS + f"archive.tar.gz?sha={commit['id']}&path=main/gcc"], out / f"alpine-gcc-{version}-aports-{commit['id'][:12]}.tar.gz")
    archive = f"gcc-{pkgver}.tar.xz"
    wanted = re.search(rf"^([0-9a-f]{{128}})  {re.escape(archive)}$", text, re.M)
    if not wanted:
        sys.exit(f"collect_gcc_sources: the recipe of gcc {version} has no SHA-512 of {archive}")
    if not (out / archive).exists():
        fetch([u.format(v=pkgver) for u in GNU], out / archive)
    with (out / archive).open("rb") as f:
        if hashlib.file_digest(f, "sha512").hexdigest() != wanted[1]:
            sys.exit(f"collect_gcc_sources: {archive} has not the SHA-512 of Alpine's recipe")


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    if sys.argv[1] == "--list":
        print("\n".join(" ".join(p) for p in packages(sys.argv[2])))
        return
    found = packages(sys.argv[1])
    out = Path(sys.argv[2])
    out.mkdir(parents=True)
    for distribution, version in found:
        print(f"gcc {version} of {distribution}", flush=True)
        {"almalinux": collect_almalinux, "alpine": collect_alpine}[distribution](version, out)
    sums = []
    for path in sorted(out.iterdir()):
        with path.open("rb") as f:
            sums.append(f"{hashlib.file_digest(f, 'sha256').hexdigest()}  {path.name}\n")
    (out / "GCC_SOURCES_SHA256SUMS").write_text("".join(sums))
    print("".join(sums), end="")


if __name__ == "__main__":
    main()
