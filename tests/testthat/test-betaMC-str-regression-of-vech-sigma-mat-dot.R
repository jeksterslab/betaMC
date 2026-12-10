## ---- test-betaMC-str-regression-of-vech-sigma-mat-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "gives NaN for an inadmissible matrix"),
      code = {
        sigmacap <- matrix(
          data = c(4, 1, 1, 1, 9, 2, 1, 2, 16),
          nrow = 3
        )
        vech <- sigmacap[lower.tri(x = sigmacap, diag = TRUE)]
        bad <- vech
        bad[1L] <- -4
        out <- betaMC:::.StrRegressionofVechSigmaMat(
          vechsigmacap = rbind(
            vech,
            bad
          ),
          k = 3
        )
        rhocap <- stats::cov2cor(V = sigmacap)
        testthat::expect_equal(
          object = out$betastar[1L, ],
          expected = drop(
            x = solve(
              a = rhocap[2:3, 2:3],
              b = rhocap[2:3, 1L]
            )
          )
        )
        testthat::expect_true(
          object = all(
            x = is.nan(
              x = c(
                out$betastar[2L, ],
                out$rsq[2L],
                out$spcor[2L, ],
                out$pcorsq[2L, ]
              )
            )
          )
        )
      }
    )
  },
  text = "test-betaMC-str-regression-of-vech-sigma-mat-dot"
)
