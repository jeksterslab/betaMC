# Changelog

## betaMC 1.3.5

### Minor

- New
  [`FSqMC()`](https://jeksterslab.github.io/betaMC/reference/FSqMC.md):
  Cohen’s f-squared and the local f-squared of each regressor.
- New
  [`SCorSqMC()`](https://jeksterslab.github.io/betaMC/reference/SCorSqMC.md):
  the image of a signed-semipartial interval under squaring.
- Faster Monte Carlo: the draws are screened and the effect sizes
  computed in C++ (Rcpp, RcppArmadillo), once per
  [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md) or
  [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  call.
- `decomposition = "eigen"` (the default) uses the symmetric square root
  of the sampling variance-covariance matrix (randomGaussian 0.9.5). The
  draws no longer depend on the signs of the eigenvectors, which are
  arbitrary and can change with the number of BLAS threads. Results for
  a fixed seed differ from 1.3.4 within Monte Carlo error.
- The `thetahatstar` elements of `mc` and `betamc` objects are now
  matrices (one draw per row) instead of lists. `mc` objects also hold
  `vechsigmacap` and `es`.
- A draw that fails the admissibility checks 1000 times in a row is
  dropped (earlier versions could loop without end).
- Selective standardization: the arguments `std_y` and `std_x`
  standardize only y or only the named regressors (for example, leave a
  dummy variable in its 0-1 units). The defaults give the same results
  as before.
- The internal copies from linearAlgebra 0.0.5 (a faster duplication
  matrix and its inverse), nBootstrap 0.1.0 (quantiles in C++),
  strRegression 0.0.2, and processLM 0.0.11 are current. The
  pseudo-inverse of the duplication matrix is now exact.

### Patch

- [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md) and
  [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  stop with an error for an `lm` fit without an intercept, with
  `weights`, or with an `offset`. These fits were accepted before, and
  the results were wrong.
- [`DiffBetaMC()`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)
  computes the differences of the standardized slopes without a loop.
- Documentation: the
  [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md) and
  [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  help pages list
  [`FSqMC()`](https://jeksterslab.github.io/betaMC/reference/FSqMC.md)
  and
  [`SCorSqMC()`](https://jeksterslab.github.io/betaMC/reference/SCorSqMC.md)
  among the functions that accept their output;
  [`SCorSqMC()`](https://jeksterslab.github.io/betaMC/reference/SCorSqMC.md)
  joins the Beta Monte Carlo family.
- Documentation: formulas use `\operatorname{}` and `\boldsymbol{}`; the
  undefined `\matnrm{}` macro in the Monte Carlo bias, variance, and
  RMSE help pages is now `\mathrm{}`; the DOI links use `https`.

### Documentation

- The examples name every argument and call
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html).
- [`DeltaRSqMC()`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)
  cites Algina, Keselman, and Penfield (2007, 2008a, 2008b, 2010), as
  `DeltaRSqSandwich()` and `DeltaRSqNB()` do.
- [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md) and
  [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  return `screen`, the counts of the screened Monte Carlo draws:
  requested, retained, rejected (inadmissible first-pass draws),
  redraws, and exhausted (dropped after 1000 failed redraws).
- Internal copies refreshed from semmcci 1.1.7 (`1076264`:
  `.ThetaHatStarScreen()` counts the draws; its redraws use the same
  `pd` and `tol` as the first pass) and processLM 0.0.12 (`d6e0211`:
  `.MCLM()` returns the counts).
- The [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  example runs only when `mice` is installed. `betaDelta`,
  `betaSandwich`, and `betaNB` are no longer in `Suggests` (they were
  not used).

## betaMC 1.3.4

CRAN release: 2026-06-11

### Patch

- Minor documentation edits.

## betaMC 1.3.3

CRAN release: 2025-10-19

### Patch

- Minor edits to methods.

## betaMC 1.3.2

CRAN release: 2024-04-14

### Patch

- Minor documentation edits.

## betaMC 1.3.1

CRAN release: 2023-10-15

### Patch

- Minor edits to setting seed.

## betaMC 1.3.0

CRAN release: 2023-08-22

### Minor

- Added the
  [`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
  function to perform Monte Carlo simulation of parameters for data sets
  with missing values using multiple imputation.

## betaMC 1.2.0

CRAN release: 2023-04-13

### Minor

- The Monte Carlo simulation of parameters is done by the
  [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md)
  function. The output of the
  [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md)
  function is passed to the
  [`BetaMC()`](https://jeksterslab.github.io/betaMC/reference/BetaMC.md),
  [`RSqMC()`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md),
  [`SCorMC()`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md),
  [`DeltaRSqMC()`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md),
  [`PCorMC()`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md),
  and
  [`DiffBetaMC()`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)
  functions to generate Monte Carlo confidence intervals for various
  regression effect sizes.

## betaMC 1.0.0

CRAN release: 2023-01-09

### Major

- And so it begins.
