# The power of the tests of check_assumption_independence() on weaker dependence

## FINISHED: Agents (under 2.3.0, after "Independence tests")
- [x] **The power of the seven tests of `check_assumption_independence()` on weaker dependence**: `calibration/independence/level_and_power.R` has
      weaker designs (a fifth argument, off by default; the earlier usage prints the same output as before), run on 1000 data sets for each n =
      200, 500, the same for every test of a structure (standard errors at most 1.6 points). Power at 5%, n = 200 / 500: AR(1) with
      coefficient 0.2: Durbin-Watson 73 / 99%, Ljung-Box 36 / 84%, BART on the time 45 / 59%; intraclass correlation 0.05: the permutation
      test of the intraclass correlation 32 / 63%, BART on the group 28 / 55%; a spatial Gaussian process with 0.2 of the variance: Moran's I
      75 / 98%, BART on the coordinates 62 / 94%, and with 0.125: 48 / 85% and 34 / 76%. The classical test made for each structure leads, by
      little for groups; the BART tests ran with their default 39 permutations against 199, whose share of the difference was not measured.
      Table and reading: `calibration/independence/README.md`.

## ROADMAP
- Remove from "Smaller items": "The power of the seven tests of `check_assumption_independence()` on weaker dependence".
