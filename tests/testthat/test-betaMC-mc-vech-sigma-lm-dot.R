## ---- test-betaMC-mc-vech-sigma-lm-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "gives NaN for an inadmissible draw"),
      code = {
        # theta = (beta, sigmasq, vech(sigmacapx)) with p = 1
        out <- betaMC:::.MCVechSigmaLM(
          thetahatstar = rbind(
            c(0.5, 1, 2),
            c(0.5, -1, 2)
          ),
          p = 1
        )
        testthat::expect_equal(
          object = out[1L, ],
          expected = c(1.5, 1, 2)
        )
        testthat::expect_true(
          object = all(x = is.nan(x = out[2L, ]))
        )
      }
    )
  },
  text = "test-betaMC-mc-vech-sigma-lm-dot"
)
