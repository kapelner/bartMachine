"""The test do-files (stata_*.do) in real Stata, through run_in_stata.py, with the Python of this pytest (which has the package bartmachine).
Skipped where there is no Stata. The vignette fits about two thousand models (some minutes); BARTMACHINE_STATA_SKIP=vignette leaves it out."""
import os
import subprocess
import sys

import pytest

import run_in_stata

STATA = run_in_stata.find_stata()
SKIPPED = set(os.environ.get("BARTMACHINE_STATA_SKIP", "").split())


@pytest.mark.skipif(STATA is None, reason="no Stata here (set STATA, or put stata-mp, stata-se or stata on the PATH)")
@pytest.mark.parametrize("name", run_in_stata.tests())
def test_in_stata(name, tmp_path):
    if name in SKIPPED:
        pytest.skip(f"BARTMACHINE_STATA_SKIP leaves out {name}")
    result = subprocess.run([sys.executable, str(run_in_stata.HERE / "run_in_stata.py"), "--python", sys.executable, "--work", str(tmp_path), name],
                            capture_output=True, text=True)
    assert result.returncode == 0, result.stdout + result.stderr
