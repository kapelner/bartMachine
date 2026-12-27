#!/usr/bin/env python3
"""Downloads the parts of NVIDIA's CUDA toolkit that the GPU library is built from, without NVIDIA's installer:

    python3 gpu/get_cuda.py FOLDER linux-x86_64|windows-x86_64

FOLDER then has the layout of a toolkit (include, lib64 or lib/x64, bin, nvvm) and NVIDIA's license as LICENSE.txt. The files are those of
https://developer.download.nvidia.com/compute/cuda/redist/, checked by their SHA-256."""
import hashlib
import io
import json
import sys
import tarfile
import urllib.request
import zipfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path, PurePosixPath

VERSION = "13.2.0"  # what the packages were tested with. It needs NVIDIA's driver 580 or later
MANIFEST = "https://developer.download.nvidia.com/compute/cuda/redist/"
PARTS = ("cuda_cudart", "cuda_crt", "cuda_nvcc", "libnvvm")  # the runtime; headers; nvcc, by which CMake finds a toolkit; libdevice


def get(url):
    with urllib.request.urlopen(url, timeout=120) as answer:
        return answer.read()


def files_of(name, data):
    """(path, mode, link or None, bytes or None) of an archive's files"""
    if name.endswith(".zip"):
        with zipfile.ZipFile(io.BytesIO(data)) as archive:
            for entry in archive.infolist():
                if not entry.is_dir():
                    yield entry.filename, 0o755, None, archive.read(entry)
    else:
        with tarfile.open(fileobj=io.BytesIO(data)) as archive:
            for entry in archive.getmembers():
                if entry.issym():
                    yield entry.name, 0o755, entry.linkname, None
                elif entry.isfile():
                    yield entry.name, entry.mode, None, archive.extractfile(entry).read()


def main():
    if len(sys.argv) != 3 or sys.argv[2] not in ("linux-x86_64", "windows-x86_64"):
        sys.exit(__doc__)
    folder, platform = Path(sys.argv[1]).resolve(), sys.argv[2]
    parts = json.loads(get(f"{MANIFEST}redistrib_{VERSION}.json"))
    with ThreadPoolExecutor() as pool:
        archives = list(pool.map(lambda part: get(MANIFEST + parts[part][platform]["relative_path"]), PARTS))
    for part, data in zip(PARTS, archives):
        about = parts[part][platform]
        if hashlib.sha256(data).hexdigest() != about["sha256"]:
            sys.exit(f"{about['relative_path']}: not the file that NVIDIA's list describes")
        for name, mode, link, content in files_of(about["relative_path"], data):
            inside = PurePosixPath(name).parts[1:]  # without the archive's own folder
            if not inside or ".." in inside:
                sys.exit(f"{about['relative_path']}: unexpected file {name}")
            if platform == "linux-x86_64" and inside[0] == "lib":  # an installed toolkit has lib64
                inside = ("lib64",) + inside[1:]
            to = folder.joinpath(*("LICENSE.txt",) if inside == ("LICENSE",) else inside)
            to.parent.mkdir(parents=True, exist_ok=True)
            if to.is_symlink() or to.exists():
                to.unlink()
            if link is not None:
                if PurePosixPath(link).is_absolute() or ".." in PurePosixPath(link).parts:
                    sys.exit(f"{about['relative_path']}: unexpected link {name} -> {link}")
                to.symlink_to(link)
            else:
                to.write_bytes(content)
                to.chmod(mode)
        print(f"{part} {parts[part]['version']}")
    (folder / "include" / "cccl").mkdir(exist_ok=True)  # CMake wants the folder of NVIDIA's C++ libraries, which are not needed


if __name__ == "__main__":
    main()
