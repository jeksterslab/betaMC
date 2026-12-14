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

- Linux (x86_64-pc-linux-gnu, Apptainer image), R 4.6.2: `R CMD check --as-cran` of a local build of the source (2026-12-13), Status: 2 NOTEs (see below). Without the suggested packages (`_R_CHECK_DEPENDS_ONLY_=true`): Status OK.
- win-builder (2026-12-13): R-devel (2026-12-12 r91071), R 4.6.2, and R 4.5.3: Status OK.
- GitHub Actions (builds of 2026-12-13): Ubuntu (R-devel, R-release, and the four releases before it; R-devel and R-release on arm64 too), Windows (R-release, also on arm64, and the release before it), and macOS (R-devel and R-release): all pass, except macOS R-devel, where the suggested package foreign does not compile on the runner.
- R-hub containers (2026-12-13): ubuntu-release, ubuntu-next, ubuntu-gcc16, ubuntu-clang, nosuggests, donttest; rchk, gcc-asan, clang-asan, clang-ubsan, valgrind, m1-san; atlas, blis, mkl; clang23, lto, vnu, gcc16, nold, debian-clang: all pass.

## R CMD check results

Linux (above): 0 errors | 0 warnings | 2 notes.

- Compilation flags (`-Wdate-time`, `-Werror=format-security`, `-Wformat`): they come from the distribution's R build, not from the package's `Makevars`.
- HTML validation skipped: no `tidy` in the test environment.

win-builder: OK.

## Reverse dependencies

betaDelta, betaNB, and betaSandwich Suggest betaMC (`tools::package_dependencies(reverse = TRUE)`, 2026-12-09). A search of their `R/`, `tests/`, and `vignettes/` finds no call to a betaMC function or to the `thetahatstar` elements of `mc` objects.
I checked their CRAN versions betaDelta 1.0.7, betaNB 1.0.7, and betaSandwich 1.0.9 with betaMC 1.3.5 installed (`R CMD check`, 2026-12-13): Status OK for all three.
