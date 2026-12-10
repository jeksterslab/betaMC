# Shared test helpers (testthat sources helper-*.R before the tests).
# rProject writes this file once; it is yours after that.

# Slow tests: run on CI and on request, skipped in local builds and on CRAN.
.SkipSlow <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(
    condition = Sys.getenv(x = "CI") == "true" ||
      Sys.getenv(x = "RPROJECT_SLOW_TESTS") == "true",
    message = "set RPROJECT_SLOW_TESTS=true to run slow tests"
  )
}

# Proprietary software: never on CI or CRAN, and only where it is found.
.SkipIfMissing <- function(program) {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if(
    condition = Sys.which(names = program) == "",
    message = paste0(program, " is not installed")
  )
}

# From the strRegression test helper, for the tests of its copied functions.
.StrFixture <- function() {
  beta <- c(0.5, 0.3)
  sigmacapx <- matrix(data = c(1, 0.2, 0.2, 2), nrow = 2)
  sigmacap <- matrix(
    data = c(0.89, 0.56, 0.7, 0.56, 1, 0.2, 0.7, 0.2, 2),
    nrow = 3
  )
  rhocap <- stats::cov2cor(V = sigmacap)
  rsq <- 0.49 / 0.89
  list(
    beta = beta,
    sigmacapx = sigmacapx,
    sigmacap = sigmacap,
    vechsigmacap = sigmacap[lower.tri(x = sigmacap, diag = TRUE)],
    betastar = as.vector(
      x =
        solve(a = rhocap[2:3, 2:3], b = rhocap[2:3, 1])
    ),
    rsq = rsq,
    srsq = rsq - c(rhocap[1, 3], rhocap[1, 2])^2
  )
}

# From the miHelper test helper, for the tests of its copied functions.
.TestCoefs <- function() {
  nm <- c("a", "b")
  list(
    coefs = list(
      c(a = 1, b = 2),
      c(a = 3, b = 2)
    ),
    vcovs = list(
      matrix(data = c(1, 0, 0, 1), nrow = 2, dimnames = list(nm, nm)),
      matrix(data = c(3, 0, 0, 3), nrow = 2, dimnames = list(nm, nm))
    )
  )
}
