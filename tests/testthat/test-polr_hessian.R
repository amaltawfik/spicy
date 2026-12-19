# A MASS::polr() fitted without `Hess = TRUE` keeps no Hessian, and vcov()
# of MASS refits it on the data named in the call, read again. The table
# evaluates the Hessian at the estimates on the model frame the fit keeps
# (.polr_with_hessian()). Most cases compare a fit whose Hessian was taken
# away with the same fit that kept it: one fit, so the gap is that of two
# evaluations of one Hessian (3e-14 at most on 23 fits, Windows) and the
# tolerance is 1e-8. Two fits of the optimizer are compared to 1e-6 for
# the estimates and 1e-3 for the inference. Real data: MASS::housing, one
# row per respondent.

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
    fr <- .ph_expect_same(f0, fh)
    # The fit leaves with the Hessian the table read.
    expect_equal(attr(fr, "fit")$Hessian, fh$Hessian, tolerance = 1e-8)
    expect_identical(
      dimnames(attr(fr, "fit")$Hessian),
      dimnames(fh$Hessian)
    )
  }
  # A fit that kept its Hessian is read as it is.
  expect_identical(.polr_with_hessian(fits[[1L]]), fits[[1L]])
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
  expect_equal(
    .polr_with_hessian(f0)$Hessian,
    fh$Hessian,
    tolerance = 1e-8
  )
  .ph_expect_same(f0, fh)
})

test_that("the sandwich, the cut-points and the AME read the same Hessian", {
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

test_that("a model without predictors is evaluated on its cut-points alone", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fh <- MASS::polr(Sat ~ 1, data = d, weights = w, Hess = TRUE)
  expect_equal(
    .polr_with_hessian(.ph_drop(fh))$Hessian,
    fh$Hessian,
    tolerance = 1e-8
  )
})

test_that("a polr with neither Hessian nor model frame is refused", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .ph_data()
  fit <- MASS::polr(Sat ~ Infl + Type + x, data = d, model = FALSE)
  err <- tryCatch(as_regression_frame(fit), error = function(e) e)
  expect_s3_class(err, "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "keeps neither its Hessian nor its model frame",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "`Hess = TRUE`", fixed = TRUE)
  expect_s3_class(
    tryCatch(table_regression(fit), error = function(e) e),
    "spicy_unsupported"
  )
  # With its Hessian the same fit is read as it is.
  fh <- MASS::polr(
    Sat ~ Infl + Type + x,
    data = d,
    model = FALSE,
    Hess = TRUE
  )
  fr <- as_regression_frame(fh)
  expect_equal(
    fr$coefs$std_error[fr$coefs$term == "x"],
    sqrt(diag(stats::vcov(fh)))[["x"]],
    tolerance = 1e-10
  )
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
    "The deviance at the estimates is not that of the fit.",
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
  expect_match(conditionMessage(err), "keeps its Hessian", fixed = TRUE)
  # The gap that separates the two deviances.
  expect_true(.polr_same_deviance(3500, 3500 * (1 + 1e-12)))
  expect_false(.polr_same_deviance(3500, 3500 * (1 + 1e-6)))
  expect_false(.polr_same_deviance(NA_real_, 3500))
})
