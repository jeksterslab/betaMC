## ---- test-betaMC-mc-mi
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol,
                 n,
                 p,
                 beta,
                 R) {
    testthat::skip_on_cran()
    # This test is based on the assumption
    # that the sampling covariance matrix
    # for all the methods are asymptotically equivalent
    # when the regressors are multivariate normal
    # and the error term is homoskedastic and normally distributed.
    message(text)

    set.seed(seed = 42)

    testthat::test_that(
      desc = paste(text, "means"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        adf <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "adf")
        )
        hc0 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc0")
        )
        hc1 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc1")
        )
        hc2 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc2")
        )
        hc3 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc3")
        )
        hc4 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc4")
        )
        hc4m <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc4m")
        )
        hc5 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc5")
        )
        print.summary.mc(x = mvn)
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = adf$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc0$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc1$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc2$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc3$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc4$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc4m$mean - theta
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = hc5$mean - theta
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "adf"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        adf <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "adf")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = adf$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc0"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc0 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc0")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc0$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc1"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc1 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc1")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc1$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc2"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        adf <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "adf")
        )
        hc2 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc2")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc2$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc3"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc3 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc3")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc3$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc4"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc4 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc4")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc4$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc4m"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc4m <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc4m")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc4m$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "hc5"),
      code = {
        set.seed(seed = 42)
        sigmacapx <- diag(x = p)
        beta <- rep(x = beta, times = p)
        sigmasq <- (
          1 - (
            tcrossprod(x = beta, y = sigmacapx) %*% beta
          )
        )
        theta <- c(
          beta,
          sigmasq,
          .Vech(x = sigmacapx)
        )
        x <- scale(
          x = matrix(
            data = stats::rnorm(
              n = n * p
            ),
            nrow = n,
            ncol = p
          )
        )
        y <- (
          x %*% beta
        ) + stats::rnorm(
          n = n,
          sd = sqrt(x = sigmasq)
        )
        df <- cbind(
          y,
          x
        )
        colnames(x = df) <- c(
          "y",
          paste0("x", seq_len(length.out = p))
        )
        df <- as.data.frame(x = df)
        object <- stats::lm(formula = y ~ ., data = df)
        mi <- mice::mice(
          data = df,
          m = 10,
          seed = 42,
          print = FALSE
        )
        mvn <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "mvn")
        )
        hc5 <- summary.mc(
          object = MCMI(object = object, mi = mi, R = R, type = "hc5")
        )
        mvn_cov <- as.vector(x = mvn$var)
        testthat::expect_true(
          object = all(
            abs(
              x = mvn_cov - as.vector(x = hc5$var)
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "screen counts"),
      code = {
        if (!exists(x = "nas1982")) {
          try(
            expr = utils::data(
              "nas1982",
              package = "betaMC"
            ),
            silent = TRUE
          )
        }
        object <- stats::lm(
          formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
          data = nas1982
        )
        out <- MCMI(
          object = object,
          mi = mice::mice(
            data = nas1982,
            m = 5,
            seed = 42,
            print = FALSE
          ),
          R = R,
          seed = 42
        )
        counts <- out$screen
        testthat::expect_equal(
          object = names(x = counts),
          expected = c(
            "requested", "retained", "rejected",
            "redraws", "exhausted", "iter"
          )
        )
        testthat::expect_equal(
          object = counts[["requested"]],
          expected = R
        )
        testthat::expect_equal(
          object = counts[["retained"]],
          expected = nrow(x = out$thetahatstar)
        )
        testthat::expect_equal(
          object = counts[["retained"]],
          expected = counts[["requested"]] - counts[["exhausted"]]
        )
        testthat::expect_true(
          object = counts[["redraws"]] >= counts[["rejected"]]
        )
      }
    )

    testthat::test_that(
      desc = paste(text, "amelia object and its list of data sets"),
      code = {
        testthat::skip_if_not_installed(pkg = "Amelia")
        if (!exists(x = "nas1982")) {
          try(
            expr = utils::data(
              "nas1982",
              package = "betaMC"
            ),
            silent = TRUE
          )
        }
        df <- nas1982[, c("QUALITY", "NARTIC", "PCTGRT", "PCTSUPP")]
        df[1:5, "NARTIC"] <- NA
        df[6:10, "PCTGRT"] <- NA
        set.seed(seed = 42)
        mi <- Amelia::amelia(x = df, m = 5, p2s = 0)
        object <- stats::lm(
          formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
          data = df
        )
        out <- MCMI(object = object, mi = mi, R = R, seed = 42)
        out_list <- MCMI(
          object = object,
          mi = lapply(X = seq_len(length.out = 5), FUN = function(m) {
            mi$imputations[[m]]
          }),
          R = R,
          seed = 42
        )
        testthat::expect_equal(
          object = out$thetahatstar,
          expected = out_list$thetahatstar
        )
        testthat::expect_equal(
          object = coef(object = BetaMC(object = out)),
          expected = coef(object = BetaMC(object = out_list))
        )
      }
    )
  },
  text = "test-betaMC-mc-mi",
  tol = 0.05,
  n = 1000L,
  p = 2,
  beta = 0.5,
  R = 100L
)
