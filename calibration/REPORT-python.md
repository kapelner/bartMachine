# BART in Python: bartmachine, bartz and pymc-bart

Commit `4415b622c57e995384c3ed67d085e473f48dade5`, 2026-12-28 22:59 UTC. Every fit was made in Python, in a process of its own; `calibration/python_bakeoff/fit.py` says what is matched. `bartmachine` is bartMachine's Python package with the model of the others (`sparse=False, sample_k=False`): 200 trees, 4 chains of 250 burn-in iterations and 250 kept draws. `bartz` has the same model and settings, except that its trees have a depth of at most 5. `pymc-bart` samples with particle Gibbs and has priors that no argument changes: "matched budget" has the same trees, chains and iterations, all trees updated in each; "its defaults" are 50 trees, a tenth updated in each of 1000 + 1000 iterations of 4 chains. In both, each chain's tree sampler was given a seed of its own, which pymc-bart 0.14.0 does not do (`check_seeds.py`). Reported only: nothing here is a gate.

```
bartmachine @ file:///home/runner/work/bartMachine/bartMachine/inputs/wheel/bartmachine-2.3.1-cp313-cp313-linux_x86_64.whl#sha256=8c9a60368abce5607fdee310ec624cd99162a9d5ad97944802081d0e74fca0c3
bartrs==0.4.0
bartz==0.15.0
jax==0.12.2
jaxlib==0.12.2
numba==0.68.1
numpy==2.5.5
pymc==6.5.1
```

## Fits

| package | fits | failed |
|---|---|---|
| bartmachine | 585 | 0 |
| bartmachine, its defaults | 585 | 0 |
| bartz | 585 | 0 |
| pymc-bart, matched budget | 521 | 61 |
| pymc-bart, its defaults | 521 | 61 |

| failed | component | setting | n | fits |
|---|---|---|---|---|
| pymcbart | py-bench-large | r_compactiv | 8192 | 3 |
| pymcbart | py-bench-large | r_pole | 5000 | 3 |
| pymcbart | py-bench-letters | c_letter_A_vs_rest | 2000 | 5 |
| pymcbart | py-bench-letters | c_letter_E_vs_rest | 2000 | 5 |
| pymcbart | py-bench-letters | c_letter_M_vs_rest | 2000 | 5 |
| pymcbart | py-bench-letters | c_letter_Z_vs_rest | 2000 | 5 |
| pymcbart | py-bench-small | c_breastcancer | 683 | 5 |
| pymcbart | py-bench-small | c_ionosphere | 351 | 5 |
| pymcbart | py-bench-small | r_baseballsalary | 337 | 5 |
| pymcbart | py-bench-small | r_boston | 506 | 5 |
| pymcbart | py-bench-small | r_concretedata | 1030 | 5 |
| pymcbart | py-bench-small | r_cpu | 209 | 5 |
| pymcbart | py-bench-small | r_ozone | 330 | 5 |
| pymcbartdefault | py-bench-large | r_compactiv | 8192 | 3 |
| pymcbartdefault | py-bench-large | r_pole | 5000 | 3 |
| pymcbartdefault | py-bench-letters | c_letter_A_vs_rest | 2000 | 5 |
| pymcbartdefault | py-bench-letters | c_letter_E_vs_rest | 2000 | 5 |
| pymcbartdefault | py-bench-letters | c_letter_M_vs_rest | 2000 | 5 |
| pymcbartdefault | py-bench-letters | c_letter_Z_vs_rest | 2000 | 5 |
| pymcbartdefault | py-bench-small | c_breastcancer | 683 | 5 |
| pymcbartdefault | py-bench-small | c_ionosphere | 351 | 5 |
| pymcbartdefault | py-bench-small | r_baseballsalary | 337 | 5 |
| pymcbartdefault | py-bench-small | r_boston | 506 | 5 |
| pymcbartdefault | py-bench-small | r_concretedata | 1030 | 5 |
| pymcbartdefault | py-bench-small | r_cpu | 209 | 5 |
| pymcbartdefault | py-bench-small | r_ozone | 330 | 5 |

## Regression

### Simulations: ratio of the RMSE against the true f

| bartmachine divided by | sets | median | smallest | largest | below 1 |
|---|---|---|---|---|---|
| bartmachine, its defaults | 16 | 1.136 | 1.081 | 2.693 | 0 of 16 |
| bartz | 16 | 0.994 | 0.869 | 1.020 | 9 of 16 |
| pymc-bart, matched budget | 16 | 0.954 | 0.857 | 1.482 | 10 of 16 |
| pymc-bart, its defaults | 16 | 0.805 | 0.649 | 1.474 | 13 of 16 |

### Real data: ratio of the RMSE out of sample

| bartmachine divided by | sets | median | smallest | largest | below 1 |
|---|---|---|---|---|---|
| bartmachine, its defaults | 12 | 1.002 | 0.945 | 1.957 | 5 of 12 |
| bartz | 12 | 0.994 | 0.872 | 1.209 | 7 of 12 |
| pymc-bart, matched budget | 5 | 0.989 | 0.903 | 1.049 | 4 of 5 |
| pymc-bart, its defaults | 5 | 0.966 | 0.631 | 1.013 | 4 of 5 |

### Well-specified simulations: intervals and convergence

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| coverage of f, 95% credible interval | 0.986 | 0.990 | 0.984 | 0.955 | 0.917 |
| coverage of y, 95% prediction interval | 0.956 | 0.951 | 0.954 | 0.946 | 0.969 |
| width of the credible interval | 3.010 | 2.717 | 2.942 | 2.570 | 2.580 |
| width of the prediction interval | 4.603 | 4.420 | 4.626 | 4.955 | 5.738 |
| R-hat of sigma^2 | 1.157 | 1.168 | 1.163 | 1.146 | 1.341 |
| R-hat of f(x) | 1.176 | 1.175 | 1.203 | 1.120 | 1.423 |

### Real data

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| coverage of y, 95% prediction interval | 0.952 | 0.954 | 0.952 | 0.930 | 0.940 |
| R-hat of sigma^2 | 1.182 | 1.242 | 1.200 | 1.191 | 1.668 |

### Well-specified simulations, n = 1000: time and memory

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| seconds a fit, compiling included | 0.28 | 0.29 | 8.22 | 71.40 | 9.91 |
| CPU seconds, compiling included | 1.12 | 1.16 | 18.99 | 194.27 | 26.32 |
| seconds, compiled before | 0.28 | 0.29 | 2.71 | 73.62 | 9.01 |
| CPU seconds, compiled before | 1.11 | 1.15 | 6.45 | 196.28 | 24.94 |
| peak memory (MB) | 37 | 38 | 675 | 6758 | 912 |
| effective draws of f(x) | 12 | 13 | 12 | 15 | 6 |
| effective draws per CPU second | 10.54 | 11.15 | 0.65 | 0.07 | 0.22 |

## Classification with two classes

### Simulations: ratio of the Brier score

| bartmachine divided by | sets | median | smallest | largest | below 1 |
|---|---|---|---|---|---|
| bartmachine, its defaults | 32 | 1.009 | 0.997 | 1.082 | 4 of 32 |
| bartz | 32 | 0.999 | 0.994 | 1.003 | 18 of 32 |
| pymc-bart, matched budget | 32 | 0.996 | 0.968 | 1.007 | 24 of 32 |
| pymc-bart, its defaults | 32 | 1.002 | 0.992 | 1.015 | 11 of 32 |

### Simulations: ratio of the mean absolute error of P(y = 1 | x)

| bartmachine divided by | sets | median | smallest | largest | below 1 |
|---|---|---|---|---|---|
| bartmachine, its defaults | 32 | 1.066 | 0.992 | 1.463 | 2 of 32 |
| bartz | 32 | 1.000 | 0.970 | 1.012 | 15 of 32 |
| pymc-bart, matched budget | 32 | 1.022 | 0.874 | 1.158 | 10 of 32 |
| pymc-bart, its defaults | 32 | 1.034 | 0.932 | 1.169 | 7 of 32 |

### Real data: ratio of the Brier score

| bartmachine divided by | sets | median | smallest | largest | below 1 |
|---|---|---|---|---|---|
| bartmachine, its defaults | 6 | 1.370 | 0.952 | 1.655 | 1 of 6 |
| bartz | 6 | 1.001 | 0.979 | 1.039 | 2 of 6 |

### Simulations: intervals

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| coverage of P(y = 1 | x), 95% credible interval | 0.984 | 0.990 | 0.984 | 0.900 | 0.956 |
| R-hat of the latent f(x) | 1.016 | 1.024 | 1.023 | 1.006 | 1.039 |

### Simulations, n = 1000: time and memory

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| seconds a fit, compiling included | 0.38 | 0.54 | 8.11 | 160.59 | 17.55 |
| CPU seconds, compiling included | 1.46 | 2.06 | 18.61 | 549.31 | 58.13 |
| seconds, compiled before | 0.38 | 0.53 | 2.73 | 164.88 | 17.14 |
| CPU seconds, compiled before | 1.46 | 2.03 | 6.33 | 548.88 | 57.99 |
| peak memory (MB) | 69 | 102 | 665 | 6483 | 796 |
| effective draws of f(x) | 142 | 166 | 128 | 682 | 46 |
| effective draws per CPU second | 101.37 | 78.67 | 6.93 | 1.29 | 0.80 |

## Time by the number of rows

Friedman's function with 10 predictors, 3 data sets.

### n = 1000

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| RMSE against the true f | 0.572 | 0.498 | 0.573 | 0.564 | 0.802 |
| seconds a fit, compiling included | 0.30 | 0.30 | 10.00 | 74.10 | 10.91 |
| CPU seconds, compiling included | 1.17 | 1.19 | 22.14 | 199.09 | 28.82 |
| seconds, compiled before | 0.30 | 0.30 | 2.68 | 77.83 | 9.87 |
| CPU seconds, compiled before | 1.21 | 1.13 | 6.41 | 202.22 | 27.64 |
| peak memory (MB) | 37 | 36 | 673 | 6955 | 1047 |
| effective draws of f(x) | 12 | 13 | 12 | 12 | 6 |
| effective draws per CPU second | 10.03 | 11.14 | 0.55 | 0.06 | 0.19 |

### n = 10000

| median over fits | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|
| RMSE against the true f | 0.231 | 0.225 | 0.249 | 0.374 | 0.893 |
| seconds a fit, compiling included | 1.99 | 2.15 | 15.42 | 414.97 | 44.90 |
| CPU seconds, compiling included | 7.87 | 8.24 | 26.91 | 1534.41 | 163.45 |
| seconds, compiled before | 1.95 | 2.26 | 9.24 | 435.68 | 44.83 |
| CPU seconds, compiled before | 7.77 | 8.98 | 13.56 | 1565.26 | 163.52 |
| peak memory (MB) | 91 | 89 | 702 | 7308 | 1395 |
| effective draws of f(x) | 7 | 8 | 8 | 5 | 5 |
| effective draws per CPU second | 0.81 | 0.90 | 0.29 | 0.00 | 0.03 |

### n = 100000

| median over fits | bartmachine | bartmachine, its defaults | bartz |
|---|---|---|---|
| RMSE against the true f | 0.113 | 0.111 | 0.122 |
| seconds a fit, compiling included | 25.61 | 25.45 | 70.38 |
| CPU seconds, compiling included | 100.96 | 99.98 | 138.43 |
| seconds, compiled before | 24.49 | 23.95 | 61.91 |
| CPU seconds, compiled before | 95.76 | 94.38 | 120.98 |
| peak memory (MB) | 753 | 770 | 1148 |
| effective draws of f(x) | 6 | 6 | 6 |
| effective draws per CPU second | 0.06 | 0.06 | 0.04 |

## Every setting and data set

### RMSE against the true f

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-sim-correlated | regression | 250 | 1.0171 | 0.9251 | 1.0089 | 0.9848 | 1.1072 |
| py-sim-correlated | regression | 1000 | 0.5746 | 0.5152 | 0.5787 | 0.5825 | 0.7886 |
| py-sim-friedman | regression | 250 | 1.1105 | 0.9617 | 1.0884 | 1.2337 | 1.3750 |
| py-sim-friedman | regression | 1000 | 0.5869 | 0.5021 | 0.5765 | 0.6106 | 0.8987 |
| py-sim-heavytail | regression-misspecified | 250 | 1.0488 | 0.8851 | 1.0302 | 1.1608 | 1.3368 |
| py-sim-heavytail | regression-misspecified | 1000 | 0.5701 | 0.5257 | 0.5923 | 0.6123 | 0.8790 |
| py-sim-hetero | regression-misspecified | 250 | 1.2980 | 1.1141 | 1.2872 | 1.3713 | 1.4623 |
| py-sim-hetero | regression-misspecified | 1000 | 0.7342 | 0.6580 | 0.7341 | 0.7248 | 0.9439 |
| py-sim-highdim | regression | 250 | 2.0621 | 1.1312 | 2.2019 | 2.2913 | 2.7360 |
| py-sim-highdim | regression | 1000 | 1.3744 | 0.5103 | 1.3905 | 1.5387 | 1.7874 |
| py-sim-linear | regression | 250 | 0.2536 | 0.2330 | 0.2489 | 0.1996 | 0.1976 |
| py-sim-linear | regression | 1000 | 0.1836 | 0.1644 | 0.1864 | 0.1239 | 0.1246 |
| py-sim-sparse | regression | 250 | 0.3807 | 0.3087 | 0.3845 | 0.3636 | 0.3859 |
| py-sim-sparse | regression | 1000 | 0.2479 | 0.2063 | 0.2534 | 0.2125 | 0.2374 |
| py-sim-step | regression | 250 | 0.7149 | 0.6611 | 0.7185 | 0.8340 | 0.7844 |
| py-sim-step | regression | 1000 | 0.4195 | 0.3838 | 0.4830 | 0.4765 | 0.5225 |

### RMSE out of sample

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-bench-highdim | r_friedman_hd | 100 | 3.1922 | 2.0309 | 3.1312 | 3.0442 | 3.1526 |
| py-bench-highdim | r_treemodel_high_p | 1000 | 6.2194 | 3.1774 | 6.9365 | 6.3244 | 9.8498 |
| py-bench-large | r_compactiv | 8192 | 2.1803 | 2.1373 | 2.1952 |  |  |
| py-bench-large | r_pole | 5000 | 8.1680 | 7.1130 | 9.3680 |  |  |
| py-bench-small | r_ankara | 1609 | 1.2822 | 1.2903 | 1.3229 | 1.4195 | 1.6319 |
| py-bench-small | r_baseballsalary | 337 | 659.7812 | 657.9428 | 651.1469 |  |  |
| py-bench-small | r_boston | 506 | 2.6217 | 2.6361 | 2.6896 |  |  |
| py-bench-small | r_concretedata | 1030 | 3.7038 | 3.6545 | 3.8715 |  |  |
| py-bench-small | r_cpu | 209 | 35.3617 | 37.4091 | 29.2503 |  |  |
| py-bench-small | r_ozone | 330 | 4.5723 | 4.5886 | 4.5483 |  |  |
| py-bench-small | r_triazine | 186 | 0.1451 | 0.1455 | 0.1443 | 0.1467 | 0.1502 |
| py-bench-small | r_wine_red | 1599 | 0.6222 | 0.6220 | 0.6251 | 0.6248 | 0.6233 |

### Brier score, simulations

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-sim-correlated | classification | 250 | 0.1499 | 0.1489 | 0.1499 | 0.1511 | 0.1497 |
| py-sim-correlated | classification | 1000 | 0.1474 | 0.1459 | 0.1470 | 0.1467 | 0.1465 |
| py-sim-correlated | classification-imbalanced | 250 | 0.0607 | 0.0607 | 0.0608 | 0.0617 | 0.0609 |
| py-sim-correlated | classification-imbalanced | 1000 | 0.0519 | 0.0520 | 0.0518 | 0.0522 | 0.0519 |
| py-sim-friedman | classification | 250 | 0.1766 | 0.1746 | 0.1764 | 0.1763 | 0.1765 |
| py-sim-friedman | classification | 1000 | 0.1694 | 0.1671 | 0.1690 | 0.1693 | 0.1685 |
| py-sim-friedman | classification-imbalanced | 250 | 0.0606 | 0.0605 | 0.0607 | 0.0608 | 0.0603 |
| py-sim-friedman | classification-imbalanced | 1000 | 0.0530 | 0.0531 | 0.0531 | 0.0532 | 0.0532 |
| py-sim-heavytail | classification | 250 | 0.1789 | 0.1772 | 0.1794 | 0.1793 | 0.1790 |
| py-sim-heavytail | classification | 1000 | 0.1600 | 0.1571 | 0.1600 | 0.1602 | 0.1600 |
| py-sim-heavytail | classification-imbalanced | 250 | 0.0545 | 0.0545 | 0.0544 | 0.0558 | 0.0547 |
| py-sim-heavytail | classification-imbalanced | 1000 | 0.0570 | 0.0571 | 0.0570 | 0.0571 | 0.0571 |
| py-sim-hetero | classification | 250 | 0.1736 | 0.1730 | 0.1738 | 0.1742 | 0.1729 |
| py-sim-hetero | classification | 1000 | 0.1653 | 0.1629 | 0.1659 | 0.1655 | 0.1652 |
| py-sim-hetero | classification-imbalanced | 250 | 0.0636 | 0.0638 | 0.0635 | 0.0642 | 0.0636 |
| py-sim-hetero | classification-imbalanced | 1000 | 0.0541 | 0.0539 | 0.0540 | 0.0543 | 0.0539 |
| py-sim-highdim | classification | 250 | 0.2200 | 0.2033 | 0.2213 | 0.2273 | 0.2192 |
| py-sim-highdim | classification | 1000 | 0.1755 | 0.1673 | 0.1766 | 0.1807 | 0.1769 |
| py-sim-highdim | classification-imbalanced | 250 | 0.0654 | 0.0648 | 0.0654 | 0.0661 | 0.0650 |
| py-sim-highdim | classification-imbalanced | 1000 | 0.0557 | 0.0548 | 0.0558 | 0.0565 | 0.0550 |
| py-sim-linear | classification | 250 | 0.1552 | 0.1519 | 0.1554 | 0.1562 | 0.1541 |
| py-sim-linear | classification | 1000 | 0.1526 | 0.1511 | 0.1528 | 0.1520 | 0.1517 |
| py-sim-linear | classification-imbalanced | 250 | 0.0556 | 0.0556 | 0.0559 | 0.0572 | 0.0560 |
| py-sim-linear | classification-imbalanced | 1000 | 0.0536 | 0.0532 | 0.0537 | 0.0538 | 0.0536 |
| py-sim-sparse | classification | 250 | 0.1641 | 0.1539 | 0.1638 | 0.1629 | 0.1617 |
| py-sim-sparse | classification | 1000 | 0.1533 | 0.1512 | 0.1534 | 0.1532 | 0.1522 |
| py-sim-sparse | classification-imbalanced | 250 | 0.0571 | 0.0568 | 0.0569 | 0.0572 | 0.0572 |
| py-sim-sparse | classification-imbalanced | 1000 | 0.0548 | 0.0537 | 0.0546 | 0.0548 | 0.0547 |
| py-sim-step | classification | 250 | 0.1699 | 0.1678 | 0.1696 | 0.1714 | 0.1680 |
| py-sim-step | classification | 1000 | 0.1562 | 0.1556 | 0.1571 | 0.1590 | 0.1564 |
| py-sim-step | classification-imbalanced | 250 | 0.0619 | 0.0613 | 0.0621 | 0.0626 | 0.0613 |
| py-sim-step | classification-imbalanced | 1000 | 0.0604 | 0.0599 | 0.0604 | 0.0603 | 0.0596 |

### Brier score, real data

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-bench-letters | c_letter_A_vs_rest | 2000 | 0.0090 | 0.0054 | 0.0091 |  |  |
| py-bench-letters | c_letter_E_vs_rest | 2000 | 0.0221 | 0.0169 | 0.0221 |  |  |
| py-bench-letters | c_letter_M_vs_rest | 2000 | 0.0101 | 0.0071 | 0.0100 |  |  |
| py-bench-letters | c_letter_Z_vs_rest | 2000 | 0.0161 | 0.0097 | 0.0164 |  |  |
| py-bench-small | c_breastcancer | 683 | 0.0237 | 0.0249 | 0.0237 |  |  |
| py-bench-small | c_ionosphere | 351 | 0.0607 | 0.0537 | 0.0585 |  |  |

### Coverage of f

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-sim-correlated | regression | 250 | 0.9784 | 0.9796 | 0.9782 | 0.9502 | 0.9428 |
| py-sim-correlated | regression | 1000 | 0.9832 | 0.9874 | 0.9836 | 0.9854 | 0.9278 |
| py-sim-friedman | regression | 250 | 0.9706 | 0.9760 | 0.9766 | 0.9094 | 0.8946 |
| py-sim-friedman | regression | 1000 | 0.9836 | 0.9898 | 0.9868 | 0.9764 | 0.8914 |
| py-sim-heavytail | regression-misspecified | 250 | 0.9784 | 0.9872 | 0.9786 | 0.9034 | 0.8918 |
| py-sim-heavytail | regression-misspecified | 1000 | 0.9862 | 0.9814 | 0.9802 | 0.9706 | 0.8920 |
| py-sim-hetero | regression-misspecified | 250 | 0.9696 | 0.9750 | 0.9714 | 0.8912 | 0.8928 |
| py-sim-hetero | regression-misspecified | 1000 | 0.9836 | 0.9870 | 0.9844 | 0.9634 | 0.8876 |
| py-sim-highdim | regression | 250 | 0.9806 | 0.9882 | 0.9780 | 0.8280 | 0.6938 |
| py-sim-highdim | regression | 1000 | 0.9532 | 0.9940 | 0.9576 | 0.7976 | 0.5876 |
| py-sim-linear | regression | 250 | 0.9964 | 0.9964 | 0.9972 | 0.9730 | 0.9824 |
| py-sim-linear | regression | 1000 | 0.9964 | 0.9972 | 0.9956 | 0.9958 | 0.9918 |
| py-sim-sparse | regression | 250 | 0.9954 | 0.9928 | 0.9958 | 0.9662 | 0.9620 |
| py-sim-sparse | regression | 1000 | 0.9926 | 0.9908 | 0.9878 | 0.9922 | 0.9566 |
| py-sim-step | regression | 250 | 0.9800 | 0.9772 | 0.9760 | 0.7984 | 0.8562 |
| py-sim-step | regression | 1000 | 0.9872 | 0.9872 | 0.9756 | 0.9096 | 0.8756 |

### Coverage of y

| component | setting | n | bartmachine | bartmachine, its defaults | bartz | pymc-bart, matched budget | pymc-bart, its defaults |
|---|---|---|---|---|---|---|---|
| py-sim-correlated | regression | 250 | 0.9480 | 0.9438 | 0.9498 | 0.9576 | 0.9766 |
| py-sim-correlated | regression | 1000 | 0.9566 | 0.9494 | 0.9544 | 0.9824 | 0.9892 |
| py-sim-friedman | regression | 250 | 0.9410 | 0.9340 | 0.9498 | 0.9314 | 0.9616 |
| py-sim-friedman | regression | 1000 | 0.9492 | 0.9490 | 0.9526 | 0.9676 | 0.9788 |
| py-sim-heavytail | regression-misspecified | 250 | 0.9564 | 0.9526 | 0.9504 | 0.9332 | 0.9672 |
| py-sim-heavytail | regression-misspecified | 1000 | 0.9536 | 0.9472 | 0.9526 | 0.9672 | 0.9750 |
| py-sim-hetero | regression-misspecified | 250 | 0.9252 | 0.9268 | 0.9308 | 0.9224 | 0.9500 |
| py-sim-hetero | regression-misspecified | 1000 | 0.9378 | 0.9346 | 0.9396 | 0.9468 | 0.9630 |
| py-sim-highdim | regression | 250 | 0.9812 | 0.9794 | 0.9790 | 0.8904 | 0.9592 |
| py-sim-highdim | regression | 1000 | 0.9648 | 0.9486 | 0.9698 | 0.9476 | 0.9682 |
| py-sim-linear | regression | 250 | 0.9452 | 0.9460 | 0.9468 | 0.9148 | 0.9512 |
| py-sim-linear | regression | 1000 | 0.9480 | 0.9492 | 0.9508 | 0.9472 | 0.9602 |
| py-sim-sparse | regression | 250 | 0.9636 | 0.9510 | 0.9600 | 0.9348 | 0.9706 |
| py-sim-sparse | regression | 1000 | 0.9478 | 0.9490 | 0.9492 | 0.9700 | 0.9824 |
| py-sim-step | regression | 250 | 0.9510 | 0.9482 | 0.9480 | 0.9116 | 0.9496 |
| py-sim-step | regression | 1000 | 0.9506 | 0.9554 | 0.9478 | 0.9430 | 0.9602 |

