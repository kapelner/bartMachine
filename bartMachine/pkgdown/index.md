# bartMachine <img src="man/figures/logo.png" align="right" height="139" alt="bartMachine hex logo" />

`bartMachine` is an implementation of Bayesian Additive Regression
Trees (BART) for regression and classification.

## Installation

Install the CRAN release with:

```r
install.packages("bartMachine")
```

Install the latest build from the kapelner R-universe with:

```r
install.packages(
  "bartMachine",
  repos = c(
    kapelner = "https://kapelner.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)
```

Versions 2.0.0 and later have a C++ engine and do not need Java. See the
[repository README](https://github.com/kapelner/bartMachine#moving-from-1x) for moving from 1.x.
