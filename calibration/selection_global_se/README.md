# The Global SE rule of var_selection_by_permute()

The rule of Bleich et al. (2014) compares each inclusion proportion with the mean plus C standard deviations of its null proportions, C from the null models'
standardized maxima. The null models were standardized by their own mean and standard deviation, the data by those of others, so useless variables were selected more often than `alpha`.

* `simulate.R` (results in `results.txt`) compares rules on simulated proportions without signal and with it: predictors 20, 100, 500; permutations 19, 100, 500; independent, summing to 1, and
  with rare predictors.
* `fits.R` (results in `fits.txt`) compares the old and the chosen rule on real fits, 100 data sets per cell.

Chosen for 2.2.0: every row, the data's too, is standardized by the mean and standard deviation of all other rows, with the average standard deviation as a floor. The rows are then exchangeable
without signal, so the test is exact, and the floor keeps predictors that are almost never split on from setting C. The numbers are in FINISHED.md, section 2.2.0.
