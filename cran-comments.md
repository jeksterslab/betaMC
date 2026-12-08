## Release summary

This is a minor update (1.3.4 -> 1.3.5).

- New functions: `FSqMC()` and `SCorSqMC()`.
- Faster Monte Carlo: the draws are screened and the effect sizes are computed in C++ (Rcpp, RcppArmadillo).
- The default Monte Carlo draws (`decomposition = "eigen"`) no longer depend on the signs of the eigenvectors, which can change with the BLAS. Results for a fixed seed differ from 1.3.4 within Monte Carlo error.
- The `MCMI()` example runs only when `mice` is installed. `betaDelta`, `betaSandwich`, and `betaNB` were removed from `Suggests` (not used).
- Selective standardization through `std_y` and `std_x`.
- The `thetahatstar` elements of `mc` and `betamc` objects are matrices (one draw per row) instead of lists.
- `MC()` and `MCMI()` now stop with an error for an `lm` fit without an intercept, with `weights`, or with an `offset` (these fits gave wrong results before).
- A draw that fails the admissibility checks 1000 times in a row is dropped (earlier versions could loop without end).
- `MC()` and `MCMI()` return the counts of the screened draws (requested, retained, rejected, redraws, exhausted) as `screen`.
- Documentation edits (formulas, links).

## Test environments

- Linux (x86_64, Apptainer image), R 4.6.2 (2026-10-29): `R CMD check --as-cran` (2026-12-07), Status: 2 NOTEs (environment only, see below). `R CMD check` without the suggested packages: Status OK. Test coverage is 95.56%.
- win-builder (R-devel): TODO (the maintainer runs this before submission).
- R-hub: TODO (the maintainer runs this before submission).

## R CMD check results

Linux (R 4.6.2): 0 errors | 0 warnings | 2 notes.

- Compilation flags (`-Wdate-time`, `-Werror=format-security`, `-Wformat`): they come from the distribution's R build, not from the package's `Makevars`.
- HTML validation skipped: no `tidy` in the test environment.

TODO: the win-builder and R-hub results.

## Reverse dependencies

betaDelta, betaNB, and betaSandwich Suggest betaMC. A search of their `R/`, `tests/`, and `vignettes/` finds no call to a betaMC function or to the `thetahatstar` elements of `mc` objects.
I checked the CRAN versions betaDelta 1.0.7, betaNB 1.0.7, and betaSandwich 1.0.9 with betaMC 1.3.5 installed (`R CMD check`): Status OK for all three. (TODO: confirm the list with `tools::package_dependencies(reverse = TRUE)` before submission.)
