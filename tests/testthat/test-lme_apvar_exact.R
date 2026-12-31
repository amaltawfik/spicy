# ---------------------------------------------------------------------------
# The SE and the CI of the random effects of an lme come from the covariance
# matrix of its variance parameters (fit$apVar), which nlme computes by finite
# differences. With its default step the matrix is imprecise when a parameter
# is close to zero on its scale, and .lme_exact_apvar() computes it again.
# 0.14.1 gave the SE and the CI of nlme: on 10,000 rows, 0.028 for the SE of a
# correlation whose SE is 0.144 with lmer().
#
# The size of the error of nlme depends on the platform: it is never pinned.
# ---------------------------------------------------------------------------

.lxa_rows <- function(x, ...) {
  td <- as.data.frame(broom::tidy(table_regression(x, ...)))
  td[td$estimate_type == "vc", c("std.error", "conf.low", "conf.high")]
}

# The largest relative gap between two sets of SE and bounds.
.lxa_gap <- function(a, b) {
  expect_identical(dim(a), dim(b))
  expect_false(anyNA(a) || anyNA(b))
  max(abs(as.matrix(a) / as.matrix(b) - 1))
}

.lxa_rounding <- function(fit) {
  spicy:::.lme_apvar_rounding(fit, nlme::lmeControl())
}

# No refit: a call that needs one stops.
.lxa_no_refit <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .lme_refit_apvar = function(...) stop("the model is fitted again"),
    .package = "spicy",
    .env = env
  )
}

.lxa_sleep <- function(...) {
  nlme::lme(
    Reaction ~ Days,
    data = lme4::sleepstudy,
    random = ~ Days | Subject,
    ...
  )
}

.lxa_large <- function() {
  withr::with_seed(12, {
    d <- data.frame(id = factor(rep(1:50, each = 200)), x = stats::rnorm(1e4))
    u <- matrix(stats::rnorm(100), 50)
    d$y <- u[d$id, 1] + 0.7 * u[d$id, 2] * d$x + stats::rnorm(1e4)
  })
  d
}

test_that("an imprecise matrix is computed again: SE and CI of lmer()", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  fit <- .lxa_sleep()
  expect_gt(.lxa_rounding(fit), 10 * spicy:::.LME_APVAR_ROUNDING)
  lmer <- .lxa_rows(lme4::lmer(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy
  ))
  # Measured: 3e-5. The SE of the correlation of nlme is 4 % too small on
  # Windows, 13 % too large with another optimizer.
  expect_lt(.lxa_gap(.lxa_rows(fit), lmer), 1e-3)
  # The string nlme leaves in place of the matrix is computed again too.
  fit$apVar <- "Non-positive definite approximate variance-covariance"
  expect_lt(.lxa_gap(.lxa_rows(fit), lmer), 1e-3)
  expect_no_match(
    paste(utils::capture.output(print(table_regression(fit))), collapse = " "),
    "not positive definite"
  )
})

test_that("on 10,000 rows, the SE and CI of an lme are those of lmer()", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  d <- .lxa_large()
  fit <- nlme::lme(
    y ~ x,
    data = d,
    random = ~ x | id,
    control = nlme::lmeControl(opt = "optim")
  )
  lmer <- lme4::lmer(y ~ x + (x | id), data = d)
  # Measured: 0.0013, against 0.8 for the matrix of nlme.
  expect_lt(.lxa_gap(.lxa_rows(fit), .lxa_rows(lmer)), 0.04)
})

test_that("a precise matrix of nlme is kept, and its intervals are shown", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  .lxa_no_refit()
  fit <- nlme::lme(yield ~ nitro, data = nlme::Oats, random = ~ 1 | Block)
  expect_lt(.lxa_rounding(fit), spicy:::.LME_APVAR_ROUNDING / 10)
  ci <- nlme::intervals(fit, which = "var-cov")
  want <- rbind(ci$reStruct$Block, ci$sigma)
  got <- .lxa_rows(fit)
  expect_equal(got$conf.low, unname(want[, "lower"]), tolerance = 1e-10)
  expect_equal(got$conf.high, unname(want[, "upper"]), tolerance = 1e-10)
})

test_that("a step set in the call does not bias the SE", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("numDeriv")
  # The cross derivatives of nlme are off in proportion to the step: at 1e-3,
  # the residual SE is 25 % too small.
  d <- withr::with_seed(4, {
    d <- data.frame(id = factor(rep(1:40, each = 8)))
    d$v <- stats::runif(320, 100, 1000)
    d$y <- 5 +
      stats::rnorm(40)[d$id] +
      0.002 * d$v +
      stats::rnorm(320) * exp(0.001 * d$v)
    d
  })
  control <- nlme::lmeControl(.relStep = 1e-3)
  fit <- nlme::lme(
    y ~ v,
    data = d,
    random = ~ 1 | id,
    weights = nlme::varPower(form = ~v),
    control = control
  )
  # The restricted log-likelihood in log(sd), the power and log(sigma).
  X <- cbind(1, d$v)
  same <- outer(d$id, d$id, "==")
  loglik <- function(p) {
    L <- chol(exp(2 * p[1]) * same + diag(exp(2 * p[3]) * d$v^(2 * p[2])))
    q <- qr(backsolve(L, X, transpose = TRUE))
    e <- qr.resid(q, backsolve(L, d$y, transpose = TRUE))
    -sum(log(diag(L))) -
      sum(e^2) / 2 -
      sum(log(abs(diag(qr.R(q))))) -
      (nrow(X) - 2) / 2 * log(2 * pi)
  }
  pars <- attr(fit$apVar, "Pars")
  expect_equal(loglik(pars), as.numeric(fit$logLik), tolerance = 1e-8)
  se <- sqrt(diag(solve(-numDeriv::hessian(loglik, pars))))
  want <- exp(pars[c(1, 3)]) * se[c(1, 3)]
  own <- exp(pars[c(1, 3)]) * sqrt(diag(fit$apVar))[c(1, 3)]
  expect_gt(max(abs(own / want - 1)), 0.1)
  # Measured: 2e-4.
  expect_lt(max(abs(.lxa_rows(fit)$std.error / want - 1)), 6e-3)
})

test_that("without the data of the fit, the SE of nlme and one warning", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  fit <- nlme::lme(
    Reaction ~ Days,
    data = d,
    random = ~ Days | Subject,
    keep.data = FALSE
  )
  rm(d)
  # The warnings on the SE, and the value of `expr`.
  caught <- function(expr) {
    warnings <- list()
    value <- withCallingHandlers(expr, warning = function(w) {
      if (grepl("may be wrong", conditionMessage(w), fixed = TRUE)) {
        warnings <<- c(warnings, list(w))
      }
      invokeRestart("muffleWarning")
    })
    list(value = value, warnings = warnings)
  }
  one <- caught(.lxa_rows(fit))
  expect_length(one$warnings, 1L)
  expect_s3_class(one$warnings[[1L]], "spicy_caveat")
  ci <- nlme::intervals(fit, which = "var-cov")$reStruct$Subject
  expect_equal(
    one$value$conf.low[1:3],
    unname(ci[, "lower"]),
    tolerance = 1e-10
  )
  # Two such models, one warning that names both.
  two <- caught(table_regression(list(A = fit, B = fit)))
  expect_length(two$warnings, 1L)
  expect_match(conditionMessage(two$warnings[[1L]]), "of A, B may be wrong")
  expect_length(caught(table_regression(fit, show_re = FALSE))$warnings, 0L)
})

test_that("a variance covariate changed since the fit is not another model", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- withr::with_seed(8, {
    d <- data.frame(
      id = factor(rep(1:30, each = 6)),
      v = stats::runif(180, 1, 9)
    )
    d$x <- stats::rnorm(180)
    d$y <- stats::rnorm(30)[d$id] + d$x + stats::rnorm(180) * sqrt(d$v)
    d
  })
  fit <- nlme::lme(
    y ~ x,
    data = d,
    random = ~ 1 | id,
    weights = nlme::varPower(form = ~v),
    control = nlme::lmeControl(.relStep = 1e-3),
    keep.data = FALSE
  )
  refit <- function() {
    spicy:::.lme_refit_apvar(fit, nlme::lmeControl(), environment())
  }
  expect_true(is.matrix(refit()))
  d$v <- rev(d$v)
  expect_null(refit())
  out <- spicy:::.lme_exact_apvar(fit)
  expect_true(out$imprecise)
  expect_identical(out$apVar, fit$apVar)
})

test_that("rows that are not shown, and apVar = FALSE, ask for no refit", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  fit <- .lxa_sleep()
  .lxa_no_refit()
  expect_error(table_regression(fit), "fitted again")
  expect_no_error(table_regression(fit, show_re = FALSE))
  expect_no_error(table_regression(fit, show_columns = "ame"))
  off <- .lxa_sleep(control = nlme::lmeControl(apVar = FALSE))
  expect_true(all(is.na(.lxa_rows(off))))
})

test_that("a matrix that is not positive definite once computed gets the note", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  fit <- .lxa_sleep()
  # The information grows as the square of the step: extrapolated linearly to
  # a step of zero, it is negative.
  testthat::local_mocked_bindings(
    .lme_refit_apvar = function(fit, control, env) {
      fit$apVar / control$.relStep^2
    },
    .package = "spicy"
  )
  out <- spicy:::.lme_exact_apvar(fit)
  expect_match(out$apVar, "Non-positive definite")
  expect_false(out$imprecise)
  frame <- as_regression_frame(fit, model_id = "M1")
  expect_true(frame$info$extras$re_apvar_not_pd)
  expect_true(all(is.na(
    frame$info$random_effects$variance_components$std_error
  )))
})
