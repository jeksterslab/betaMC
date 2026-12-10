## ---- test-betaMC-theta-hat-star-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    message(text)
    testthat::skip_on_cran()
    location <- c(
      a = 0.5,
      b = 1,
      c = -1
    )
    scale <- stats::toeplitz(x = (3:1) / 3)
    testthat::test_that(
      desc = paste(text, "eigen and svd give the same draws"),
      code = {
        draws <- lapply(
          X = c("eigen", "svd"),
          FUN = function(decomposition) {
            set.seed(seed = 42)
            betaMC:::.ThetaHatStar(
              R = 100L,
              scale = scale,
              location = location,
              decomposition = decomposition
            )$thetahatstar
          }
        )
        testthat::expect_equal(
          object = draws[[1]],
          expected = draws[[2]]
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "decompositions and their fallbacks"),
      code = {
        testthat::expect_error(
          object = betaMC:::.ThetaHatStar(
            R = 5L,
            scale = matrix(
              data = c(1, 2, 2, 1),
              nrow = 2
            ),
            location = c(0, 0)
          ),
          regexp = "not positive semidefinite"
        )
        # chol() fails on a singular matrix; the draws use eigen()
        singular <- betaMC:::.ThetaHatStar(
          R = 5L,
          scale = matrix(
            data = 1,
            nrow = 2,
            ncol = 2
          ),
          location = c(a = 0, b = 0),
          decomposition = "chol"
        )
        testthat::expect_identical(
          object = singular$decomposition,
          expected = "eigen"
        )
        testthat::expect_equal(
          object = singular$thetahatstar[, "a"],
          expected = singular$thetahatstar[, "b"]
        )
        for (decomposition in c("chol", "eigen")) {
          out <- betaMC:::.ThetaHatStar(
            R = 5L,
            scale = scale,
            location = location,
            decomposition = decomposition,
            pd = FALSE
          )
          testthat::expect_identical(
            object = out$decomposition,
            expected = decomposition
          )
          testthat::expect_equal(
            object = dim(x = out$thetahatstar),
            expected = c(5L, 3L)
          )
        }
      }
    )
  },
  text = "test-betaMC-theta-hat-star-dot"
)
