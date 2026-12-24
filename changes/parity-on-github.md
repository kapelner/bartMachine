# The parity check runs on GitHub

## FINISHED: 2.3.0, The other languages
- [x] **The parity check on GitHub** (asked by the user, 2026-12-23): `.github/workflows/parity.yml` runs `scripts/check_parity.py` on every push to `master` and the version branches and on pull
      requests: a function that is missing or has another name than R's in a language fails there too. A workflow of its own, without a filter by paths, since it takes a second and reads all the language
      folders; `cpp-checks.yaml` runs its sanitizers for hours and starts for engine changes only. Tried from a clean checkout: it passes, and fails for a function renamed in Java, for a new
      export of R's without a row, and for a function missing in Python without a roadmap item.

## ROADMAP
- Remove the item "The parity check on GitHub".
