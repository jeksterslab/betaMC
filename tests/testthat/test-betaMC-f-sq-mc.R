## ---- test-betaMC-f-sq-mc
lapply(
  X = 1,
  FUN = function(i, text, tol) {
    testthat::skip_on_cran()
    message(text)
    testthat::test_that(
      desc = paste(text, "f-squared"),
      code = {
        object <- stats::lm(
          formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
          data = nas1982
        )
        rsq <- summary(object = object)$r.squared
        mc <- MC(object = object, R = 100L, seed = 42)
        out <- FSqMC(object = mc)
        sr <- stats::coef(object = SCorMC(object = mc))
        testthat::expect_true(
          object = abs(
            x = stats::coef(object = out)[["fsq"]] - rsq / (1 - rsq)
          ) <= tol
        )
        testthat::expect_true(
          object = all(
            abs(x = stats::coef(object = out)[-1] - sr^2 / (1 - rsq)) <= tol
          )
        )
        draws <- as.matrix(x = mc$es$rsq)[, 1]
        testthat::expect_true(
          object = all(
            abs(x = out$thetahatstar[, "fsq"] - draws / (1 - draws)) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "f-squared after multiple imputation"),
      code = {
        df <- nas1982
        df[1:3, "NARTIC"] <- NA
        object <- stats::lm(
          formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
          data = df
        )
        mi <- mice::mice(
          data = df,
          m = 3,
          seed = 42,
          print = FALSE
        )
        out <- FSqMC(
          object = MCMI(
            object = object,
            mi = mi,
            R = 100L,
            seed = 42
          )
        )
        fsq <- vapply(
          X = seq_len(length.out = 3),
          FUN = function(m) {
            rsq <- summary(
              object = stats::lm(
                formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
                data = mice::complete(
                  data = mi,
                  action = m
                )
              )
            )$r.squared
            rsq / (1 - rsq)
          },
          FUN.VALUE = numeric(length = 1)
        )
        testthat::expect_true(
          object = abs(
            x = stats::coef(object = out)[["fsq"]] - mean(x = fsq)
          ) <= tol
        )
        testthat::expect_output(
          object = print(x = summary(object = out)),
          regexp = "f-squared"
        )
        testthat::expect_error(
          object = MCMI(
            object = object,
            mi = 1
          ),
          regexp = "Invalid"
        )
      }
    )
  },
  text = "test-betaMC-f-sq-mc",
  tol = 1e-10
)
