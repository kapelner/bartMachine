# The C++ engine of 2.0.0 against the Java engine of 1.4.5

The port was checked in two steps.

1. **Draw for draw.** A build of the C++ engine with a port of the Java engine's random number generators (Mersenne Twister, its
   normals and gammas, and its logarithm) built the same 32 models as 1.4.5 (`cases.R`: regression and classification, missing
   data, interaction constraints, priors on the predictors, thinning, several chains, dispersed starts, grids of cuts, odd data),
   and their permutation tests and cross-validations. Trees, acceptances, inclusion and interaction counts were the same, and the
   largest relative difference of any number was about 7e-15. `record_java.R` records 1.4.5, `compare.R` compares.
2. **In distribution.** Then the generator was replaced (xoshiro256++ with ziggurat normals), and the path-wise interaction
   constraints and `change_any_node` came in. `compare_in_distribution.R` compares two builds on many seeds. Generators: 378
   statistics, mean z^2 0.93, none beyond 3 standard errors. `calibration/stationarity` checks the sampler on its own.

Later changes for speed must not change results at all: they are compared bit for bit with the build before them.

Step 1 needs the build with the Java generators, which is not part of the package; to repeat it, see `bart_rng.h` for the four
draws to replace.
