
## rmse_f : paired ratio exp30_30 / cgm30 and exp95_25 / cgm (SE)

| cell | reps | exp30_30/cgm30 | exp95_25/cgm |
|---|---|---|---|
| sim-friedman n=250 | 20 | 0.986 (0.009) | 0.994 (0.010) |
| sim-sparse n=250 | 20 | 1.004 (0.009) | 1.005 (0.008) |
| sim-highdim n=250 | 20 | 0.999 (0.009) | 0.988 (0.013) |
| sim-linear n=250 | 20 | 1.004 (0.005) | 1.008 (0.008) |
| sim-friedman n=1000 | 20 | 1.014 (0.013) | 1.034 (0.015) |
| sim-sparse n=1000 | 20 | 1.001 (0.011) | 0.987 (0.016) |
| sim-highdim n=1000 | 20 | 0.981 (0.024) | 1.061 (0.027) |
| sim-linear n=1000 | 20 | 1.004 (0.009) | 1.015 (0.011) |
| sim-step n=250 | 15 | 1.013 (0.012) | 1.003 (0.013) |
| sim-heavytail n=250 | 15 | 0.997 (0.017) | 1.003 (0.014) |
| sim-step n=1000 | 15 | 0.987 (0.025) | 1.004 (0.014) |
| sim-heavytail n=1000 | 15 | 0.999 (0.013) | 0.994 (0.019) |
| sim-friedman n=1000 m=50 | 10 | 0.994 (0.021) | 1.023 (0.020) |
| sim-sparse n=1000 m=50 | 10 | 0.985 (0.017) | 0.991 (0.015) |
| geometric mean over cells | | 0.998 | 1.008 |

## rmse_y : paired ratio exp30_30 / cgm30 and exp95_25 / cgm (SE)

| cell | reps | exp30_30/cgm30 | exp95_25/cgm |
|---|---|---|---|
| r_boston | 8 | 0.979 (0.011) | 0.995 (0.011) |
| r_concretedata | 8 | 1.004 (0.007) | 1.002 (0.014) |
| r_ozone | 8 | 0.999 (0.001) | 0.996 (0.002) |
| r_wine_red | 8 | 1.000 (0.001) | 1.000 (0.001) |
| r_cpu | 8 | 0.935 (0.064) | 1.048 (0.090) |
| r_baseballsalary | 8 | 1.001 (0.002) | 1.000 (0.004) |
| r_triazine | 8 | 0.999 (0.001) | 0.998 (0.002) |
| r_ankara | 8 | 0.986 (0.010) | 0.996 (0.008) |
| geometric mean over cells | | 0.988 | 1.004 |

## brier : paired ratio exp30_30 / cgm30 and exp95_25 / cgm (SE)

| cell | reps | exp30_30/cgm30 | exp95_25/cgm |
|---|---|---|---|
| c_breastcancer | 8 | 0.999 (0.003) | 1.002 (0.006) |
| c_ionosphere | 8 | 1.006 (0.004) | 0.995 (0.005) |
| sim-friedman n=250 | 15 | 1.000 (0.001) | 0.999 (0.001) |
| sim-friedman n=1000 | 15 | 0.998 (0.001) | 1.000 (0.001) |
| geometric mean over cells | | 1.001 | 0.999 |

## cov_ci_f: paired difference exp30_30 - cgm30 (pp), mean over cells: +0.43 
