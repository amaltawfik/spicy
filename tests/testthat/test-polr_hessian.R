# A MASS::polr() fitted without `Hess = TRUE` keeps no Hessian, and vcov()
# of MASS refits it on the data named in the call, read again. The table
# computes the information at the estimates on the model frame the fit keeps
# (.polr_vcov()), whether the fit kept its Hessian or not. Most cases compare
# a fit whose Hessian was taken away with the same fit that kept it, to 1e-8.
# The variance in closed form is compared with vcov() of the fit that kept its
# Hessian, that of optim(), whose steps leave it 1e-6 away. Two fits of the
# optimizer are compared to 1e-6 for the estimates and 1e-3 for the inference.
# Real data: MASS::housing, one row per respondent.

.ph_data <- function() {
  h <- MASS::housing
  d <- h[rep(seq_len(nrow(h)), h$Freq), c("Sat", "Infl", "Type", "Cont")]
  rownames(d) <- NULL
  set.seed(3)
  d$x <- stats::rnorm(nrow(d))
  d$w <- rep(c(1, 2), length.out = nrow(d))
  d$g <- rep(seq_len(41), length.out = nrow(d))
  d
}

# The fit as polr() returns it without `Hess = TRUE`: the same estimates,
# no Hessian.
.ph_drop <- function(fit) {
  fit$Hessian <- NULL
  fit$call$Hess <- NULL
  fit
}

.ph_inference <- c(
  "std_error",
  "statistic",
  "p_value",
  "ci_lower",
  "ci_upper"
)

# The rows and the cut-points of `fit` are those of `ref`.
.ph_expect_same <- function(fit, ref, ..., estimate = 1e-8, inference = 1e-8) {
  fa <- as_regression_frame(fit, ...)
  fb <- as_regression_frame(ref, ...)
  testthat::expect_identical(fa$coefs$term, fb$coefs$term)
  testthat::expect_identical(fa$coefs$estimate_type, fb$coefs$estimate_type)
  testthat::expect_equal(
    fa$coefs$estimate,
    fb$coefs$estimate,
    tolerance = estimate
  )
  for (col in .ph_inference) {
    testthat::expect_equal(
      fa$coefs[[col]],
      fb$coefs[[col]],
      tolerance = inference
    )
  }
  ta <- fa$info$extras$thresholds
  tb <- fb$info$extras$thresholds
  testthat::expect_identical(ta$term, tb$term)
  testthat::expect_equal(ta$estimate, tb$estimate, tolerance = estimate)
  testthat::expect_equal(ta$std_error, tb$std_error, tolerance = inference)
  invisible(fa)
}

test_that("a polr without its Hessian gives the table of the fit that kept it", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fits <- list(
    MASS::polr(Sat ~ Infl + Type + x, data = d, Hess = TRUE),
    MASS::polr(
      Sat ~ Infl + Type + x,
      data = d,
      weights = w,
      method = "probit",
      Hess = TRUE
    ),
    MASS::polr(
      Sat ~ Infl + Cont + offset(0.3 * x),
      data = d,
      subset = x > -1,
      method = "cloglog",
      Hess = TRUE
    ),
    MASS::polr(Sat ~ Infl * Cont + x, data = d, weights = w, Hess = TRUE)
  )
  for (fh in fits) {
    f0 <- .ph_drop(fh)
    expect_null(f0$Hessian)
    .ph_expect_same(f0, fh)
    expect_equal(.fit_vcov(f0), stats::vcov(fh), tolerance = 1e-3)
  }
})

test_that("a polr fitted without Hess = TRUE gives the table of one fitted with it", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  f0 <- MASS::polr(Sat ~ Infl + Type + x, data = d, weights = w)
  fh <- MASS::polr(Sat ~ Infl + Type + x, data = d, weights = w, Hess = TRUE)
  expect_null(f0$Hessian)
  # Two fits of the optimizer.
  .ph_expect_same(f0, fh, estimate = 1e-6, inference = 1e-3)
  # MASS refits nothing: its message is not raised.
  expect_no_message(as_regression_frame(f0))
})

test_that("data changed after the fit leave the standard errors as they were", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fit <- MASS::polr(Sat ~ Infl + Type + x, data = d)
  fh <- MASS::polr(Sat ~ Infl + Type + x, data = d, Hess = TRUE)
  before <- as_regression_frame(fit)
  # Rows dropped: the refit of MASS gave standard errors off by 45 %.
  keep <- d
  d <- keep[-(1:600), ]
  .ph_expect_same(fit, fh, estimate = 1e-6, inference = 1e-3)
  expect_equal(as_regression_frame(fit)$coefs, before$coefs)
  # A variable recoded: the standard error of x was halved.
  d <- keep
  d$x <- 2 * d$x
  .ph_expect_same(fit, fh, estimate = 1e-6, inference = 1e-3)
  expect_equal(as_regression_frame(fit)$coefs, before$coefs)
  # The data gone: vcov() of MASS stopped on "object 'd' not found".
  rm(d)
  .ph_expect_same(fit, fh, estimate = 1e-6, inference = 1e-3)
  expect_equal(as_regression_frame(fit)$coefs, before$coefs)
})

test_that("a polr fitted inside a function is read", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  make <- function(...) {
    local_data <- .ph_data()
    MASS::polr(Sat ~ Infl + Type + x, data = local_data, ...)
  }
  fit <- make()
  fh <- make(Hess = TRUE)
  .ph_expect_same(fit, fh, estimate = 1e-6, inference = 1e-3)
  tb <- table_regression(fit)
  expect_s3_class(tb, "data.frame")
  expect_true("x" %in% tb$Variable)
  # A fit read from a file, in a session that never held its data.
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(fit, path)
  .ph_expect_same(readRDS(path), fh, estimate = 1e-6, inference = 1e-3)
})

test_that("a polr that dropped an aliased column is read", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  d$x2 <- 2 * d$x
  # polr() warns that it drops a coefficient: the warning of the fit, not
  # of the table.
  fh <- suppressWarnings(
    MASS::polr(Sat ~ Infl + x + x2, data = d, Hess = TRUE)
  )
  expect_false("x2" %in% names(stats::coef(fh)))
  # vcov() of MASS stopped on "'start' is not of the correct length".
  f0 <- .ph_drop(fh)
  expect_equal(.fit_vcov(f0), stats::vcov(fh), tolerance = 1e-3)
  .ph_expect_same(f0, fh)
})

test_that("the sandwich, the cut-points and the AME need no Hessian either", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("marginaleffects")
  d <- .ph_data()
  fh <- MASS::polr(Sat ~ Infl + x, data = d, Hess = TRUE)
  f0 <- .ph_drop(fh)
  .ph_expect_same(f0, fh, vcov = "CR1", cluster = d$g)
  fa <- .ph_expect_same(f0, fh, show_columns = c("b", "ame"))
  expect_true("ame" %in% tolower(fa$coefs$estimate_type))
})

test_that("a model without predictors has the variance of its cut-points", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fh <- MASS::polr(Sat ~ 1, data = d, weights = w, Hess = TRUE)
  expect_equal(.fit_vcov(fh), stats::vcov(fh), tolerance = 1e-3)
})

test_that("an ordinal fit without its model frame is refused", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  refused <- function(fit, class) {
    err <- expect_error(table_regression(fit), class = "spicy_unsupported")
    expect_match(
      conditionMessage(err),
      sprintf("This `%s` fit keeps no model frame.", class),
      fixed = TRUE
    )
    expect_match(conditionMessage(err), "`model = TRUE`", fixed = TRUE)
    expect_error(as_regression_frame(fit), class = "spicy_unsupported")
  }
  f <- Sat ~ Infl + Type + x
  refused(MASS::polr(f, data = d, model = FALSE), "polr")
  # With its Hessian too: the null model of its pseudo-R2 was fitted on the
  # data read again, and its AME rows did not name the level.
  refused(MASS::polr(f, data = d, model = FALSE, Hess = TRUE), "polr")
  skip_if_not_installed("ordinal")
  refused(ordinal::clm(f, data = d, model = FALSE), "clm")
})

test_that("a model frame that is not the data of the fit is refused", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fit <- MASS::polr(Sat ~ Infl + Type + x, data = d)
  # A frame changed after the fit: the deviance at the estimates moves.
  changed <- fit
  changed$model$x <- 2 * changed$model$x
  err <- tryCatch(as_regression_frame(changed), error = function(e) e)
  expect_s3_class(err, "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "The likelihood at the estimates is not that of the fit.",
    fixed = TRUE
  )
  # A frame that lost a predictor: the design matrix cannot be built.
  cut <- fit
  cut$model$x <- NULL
  err <- tryCatch(as_regression_frame(cut), error = function(e) e)
  expect_s3_class(err, "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "cannot be computed on its model frame",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "Refit the model.", fixed = TRUE)
  # The gap that separates the two deviances.
  expect_no_error(.check_criterion(3500, 3500 * (1 + 1e-12)))
  expect_error(.check_criterion(3500, 3500 * (1 + 1e-6)), "not that of the fit")
  expect_error(.check_criterion(NA_real_, 3500), "not that of the fit")
})
