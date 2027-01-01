# ---------------------------------------------------------------------------
# A glmmTMB fit whose `map` holds a parameter at its starting value or makes
# two of them equal: its average marginal effects, the null model of its
# R-squared of Nakagawa and that of the LR test of its random effects.
#
# The AME of a log link are known: b * mean(mu), with the gradient over the
# estimated parameters written out. The reference fits are glm() or glmmTMB()
# with the held coefficient as an offset, or the sum of the two predictors.
# ---------------------------------------------------------------------------

gm_skip <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("glmmTMB")
  testthat::skip_if_not_installed("marginaleffects")
}

gm_data <- function(n = 600L, groups = 30L) {
  set.seed(4)
  d <- data.frame(
    g = factor(rep(seq_len(groups), each = n / groups)),
    x1 = rnorm(n),
    x2 = rnorm(n)
  )
  u <- rnorm(groups, 0, 0.5)[d$g]
  d$po <- rpois(n, exp(0.3 + 0.4 * d$x1 + 0.3 * d$x2 + u))
  d$nb <- rnbinom(n, size = 2, mu = exp(0.3 + 0.4 * d$x1 - 0.35 * d$x2 + u))
  d$zi <- d$po * rbinom(n, 1, 0.7)
  d$s <- d$x1 + d$x2
  d$o <- 0.3 * d$x2
  d$y <- exp(0.3 + 0.2 * d$x1 + 0.1 * d$x2 + u / 5) + rnorm(n, 0, 0.3)
  d
}
gm_d <- gm_data()

# x2 held at 0.3; x1 and x2 with one coefficient; the size held at 2.
gm_held <- function(f, ...) {
  glmmTMB::glmmTMB(
    f,
    gm_d,
    ...,
    map = list(beta = factor(c(1, 2, NA))),
    start = list(beta = c(0, 0, 0.3))
  )
}
gm_tied <- function(f, ...) {
  glmmTMB::glmmTMB(f, gm_d, ..., map = list(beta = factor(c(1, 2, 2))))
}
gm_size <- function(f, ...) {
  glmmTMB::glmmTMB(
    f,
    gm_d,
    family = glmmTMB::nbinom2(),
    ...,
    map = list(betadisp = factor(NA)),
    start = list(betadisp = log(2))
  )
}

gm_ame <- function(fit, ...) {
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  lo <- lo[lo$estimate_type == "ame", ]
  stats::setNames(
    data.frame(lo$term, lo$estimate, lo$std.error),
    c("term", "est", "se")
  )
}

# The rows of x1 and x2 against estimates, gradients (one row each) and the
# covariance of the parameters.
gm_expect <- function(got, est, J, V, label) {
  V <- unname(as.matrix(V))
  expect_identical(got$term, c("x1", "x2"), label = label)
  expect_equal(got$est, est, tolerance = 1e-5, label = label)
  se <- sqrt(rowSums((J %*% V) * J))
  expect_true(all(se > 0), label = label)
  expect_equal(got$se, se, tolerance = 2e-3, label = label)
}

# The gradient of b1 * mean(mu) and 0.3 * mean(mu) over (b0, b1).
gm_grad_held <- function(b1, mu) {
  x <- gm_d$x1
  rbind(
    c(b1 * mean(mu), mean(mu) + b1 * mean(mu * x)),
    c(0.3 * mean(mu), 0.3 * mean(mu * x))
  )
}
# The same for one coefficient b of x1 + x2.
gm_grad_tied <- function(b, mu) {
  g <- c(b * mean(mu), mean(mu) + b * mean(mu * gm_d$s))
  rbind(g, g, deparse.level = 0L)
}

# The cluster sandwich of a Poisson glm, from its scores.
gm_cr0 <- function(fit) {
  X <- stats::model.matrix(fit)
  mu <- stats::fitted(fit)
  B <- solve(crossprod(X * mu, X))
  B %*% crossprod(rowsum(X * (fit$y - mu), gm_d$g)) %*% B
}

test_that("the AME of a fit with a held or a shared coefficient", {
  gm_skip()
  ctrl <- stats::glm.control(epsilon = 1e-12)
  held <- gm_held(po ~ x1 + x2, family = stats::poisson())
  ref <- stats::glm(po ~ x1 + offset(o), stats::poisson(), gm_d, control = ctrl)
  mu <- stats::fitted(ref)
  b1 <- stats::coef(ref)[[2L]]
  est <- c(b1, 0.3) * mean(mu)
  J <- gm_grad_held(b1, mu)
  V <- list(classical = stats::vcov(ref), CR0 = gm_cr0(ref))
  V$CR1 <- V$CR0 * 30 / 29
  expect_no_warning(got <- gm_ame(held))
  gm_expect(got, est, J, V$classical, "held")
  for (type in c("CR0", "CR1")) {
    expect_no_warning(got <- gm_ame(held, vcov = type, cluster = ~g))
    gm_expect(got, est, J, V[[type]], paste("held,", type))
  }

  tied <- gm_tied(po ~ x1 + x2, family = stats::poisson())
  ref <- stats::glm(po ~ s, stats::poisson(), gm_d, control = ctrl)
  mu <- stats::fitted(ref)
  b <- stats::coef(ref)[[2L]]
  V <- list(classical = stats::vcov(ref), CR0 = gm_cr0(ref))
  V$CR1 <- V$CR0 * 30 / 29
  expect_no_warning(got <- gm_ame(tied))
  gm_expect(got, rep(b * mean(mu), 2), gm_grad_tied(b, mu), V$classical, "tied")
  for (type in c("CR0", "CR1")) {
    expect_no_warning(got <- gm_ame(tied, vcov = type, cluster = ~g))
    gm_expect(
      got,
      rep(b * mean(mu), 2),
      gm_grad_tied(b, mu),
      V[[type]],
      paste("tied,", type)
    )
  }
})

test_that("the AME of a fit with a held dispersion", {
  gm_skip()
  fit <- gm_size(nb ~ x1 + x2)
  b <- glmmTMB::fixef(fit)$cond
  X <- cbind(1, gm_d$x1, gm_d$x2)
  mu <- exp(drop(X %*% b))
  # The observed information of the negative binomial of size 2.
  w <- mu * (1 + gm_d$nb / 2) / (1 + mu / 2)^2
  J <- rbind(
    b[[2L]] * colMeans(X * mu) + c(0, mean(mu), 0),
    b[[3L]] * colMeans(X * mu) + c(0, 0, mean(mu))
  )
  expect_no_warning(got <- gm_ame(fit))
  gm_expect(got, unname(b[2:3]) * mean(mu), J, solve(crossprod(X * w, X)), "nb")
})

test_that("a held coefficient does not move those of the zero part", {
  gm_skip()
  # b2 was written over the coefficient of the zero part, and that one over
  # the variance of the random intercept.
  fit <- gm_held(
    zi ~ x1 + x2 + (1 | g),
    family = stats::poisson(),
    ziformula = ~1
  )
  b1 <- glmmTMB::fixef(fit)$cond[["x1"]]
  got <- gm_ame(fit)
  expect_equal(
    got$est,
    c(b1, 0.3) * mean(stats::fitted(fit)),
    tolerance = 1e-5
  )
  # The intercept of the zero part held: 0.2 of extra zeros.
  fit <- glmmTMB::glmmTMB(
    zi ~ x1 + x2,
    gm_d,
    family = stats::poisson(),
    ziformula = ~1,
    map = list(betazi = factor(NA)),
    start = list(betazi = stats::qlogis(0.2))
  )
  b <- unname(glmmTMB::fixef(fit)$cond)
  X <- cbind(1, gm_d$x1, gm_d$x2)
  mu <- 0.8 * exp(drop(X %*% b))
  J <- rbind(
    b[2L] * colMeans(X * mu) + c(0, mean(mu), 0),
    b[3L] * colMeans(X * mu) + c(0, 0, mean(mu))
  )
  expect_no_warning(got <- gm_ame(fit))
  gm_expect(got, b[2:3] * mean(mu), J, fit$sdr$cov.fixed, "zero intercept")
  # A held slope of the zero part, before the coefficients of the dispersion.
  fit <- glmmTMB::glmmTMB(
    zi ~ x1 + x2,
    gm_d,
    family = glmmTMB::nbinom2(),
    ziformula = ~x1,
    dispformula = ~x2,
    map = list(betazi = factor(c(1, NA)), betadisp = factor(c(1, 1))),
    start = list(betazi = c(-1, 0.4))
  )
  b <- glmmTMB::fixef(fit)$cond
  p <- stats::plogis(glmmTMB::fixef(fit)$zi[[1L]] + 0.4 * gm_d$x1)
  mu <- exp(b[[1L]] + b[[2L]] * gm_d$x1 + b[[3L]] * gm_d$x2)
  got <- gm_ame(fit)
  # Over b0, b1, b2 and the intercept of the zero part.
  slope <- (1 - p) * mu * (b[[2L]] - 0.4 * p)
  X <- cbind(1, gm_d$x1, gm_d$x2)
  J <- rbind(
    c(
      colMeans(X * slope) + c(0, mean((1 - p) * mu), 0),
      mean(-p * slope - 0.4 * p * (1 - p)^2 * mu)
    ),
    c(
      b[[3L]] * colMeans(X * (1 - p) * mu) + c(0, 0, mean((1 - p) * mu)),
      -b[[3L]] * mean(p * (1 - p) * mu)
    )
  )
  V <- stats::vcov(fit, full = TRUE)[1:4, 1:4]
  gm_expect(got, c(mean(slope), b[[3L]] * mean((1 - p) * mu)), J, V, "zero")
})

test_that("`map` with a column the design has dropped", {
  gm_skip()
  fit <- suppressMessages(gm_held(
    po ~ x1 + I(2 * x1) + x2,
    family = stats::poisson()
  ))
  expect_identical(
    .glmmTMB_ranks(fit),
    c("(Intercept)" = 1L, x1 = 2L, "I(2 * x1)" = NA, x2 = NA)
  )
  b1 <- glmmTMB::fixef(fit)$cond[["x1"]]
  # vcov() of glmmTMB warns about such a fit: another matrix is read.
  expect_no_warning(got <- gm_ame(fit))
  got <- got[match(c("x1", "x2"), got$term), ]
  want <- c(b1, 0.3) * mean(stats::fitted(fit))
  expect_equal(got$est, want, tolerance = 1e-5)
  plain <- gm_ame(gm_held(po ~ x1 + x2, family = stats::poisson()))
  expect_equal(got$se, plain$se, tolerance = 2e-3)
})

# The rows of the coefficients and of the AME of a fit.
gm_rows <- function(fit, ...) {
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "long",
    ...
  ))
  lo <- lo[lo$estimate_type %in% c("B", "ame"), ]
  rownames(lo) <- NULL
  lo[c("term", "estimate_type", "estimate", "std.error")]
}

test_that("the labels of `map` are in any order", {
  gm_skip()
  # TMB orders the parameters by the levels of the factor of `map`, and
  # vcov() of glmmTMB 1.1.15.2 names them in the order of the design. The
  # standard errors of the intercept, of x1 and of o differ by 10 % or more,
  # thirty times the tolerance: an exchange would be seen.
  same <- function(other, ref, label, ...) {
    got <- gm_rows(other, ...)
    want <- gm_rows(ref, ...)
    expect_identical(got[1:2], want[1:2], label = label)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-3, label = label)
    expect_equal(got$std.error, want$std.error, tolerance = 3e-3, label = label)
  }
  fit <- function(labels, ...) {
    glmmTMB::glmmTMB(
      po ~ x1 + o + (1 | g),
      gm_d,
      family = stats::poisson(),
      map = if (!is.null(labels)) list(beta = factor(labels)),
      ...
    )
  }
  b <- list(beta = c(0, 0, 1))
  pairs <- list(
    free = list(fit(c("c", "a", "b")), fit(NULL)),
    held = list(fit(c("b", "a", NA), start = b), fit(c(1, 2, NA), start = b)),
    tied = list(fit(c("b", "a", "a")), fit(c(1, 2, 2)))
  )
  expect_identical(.glmmTMB_free_coefs(pairs$held[[1L]]), 2:1)
  for (k in names(pairs)) {
    for (type in c("classical", "CR0")) {
      same(pairs[[k]][[1L]], pairs[[k]][[2L]], paste(k, type), vcov = type)
    }
    same(
      pairs[[k]][[1L]],
      pairs[[k]][[2L]],
      paste(k, "conditional"),
      ame_re = "conditional"
    )
  }
  se <- gm_rows(pairs$free[[2L]])$std.error[1:3]
  expect_gt(min(abs(diff(log(sort(se))))), 0.05)

  # The tests of the terms and the VIF read the same matrix.
  chi2 <- function(fit) {
    lo <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "partial_chi2"),
      output = "long"
    ))
    lo$statistic[lo$estimate_type == "partial_chi2"]
  }
  want <- chi2(pairs$free[[2L]])
  expect_length(want, 2L)
  expect_equal(chi2(pairs$free[[1L]]), want, tolerance = 1e-2)

  # The zero-inflation part.
  zero <- function(labels) {
    fit <- glmmTMB::glmmTMB(
      zi ~ x1 + (1 | g),
      gm_d,
      family = stats::poisson(),
      ziformula = ~o,
      map = if (!is.null(labels)) list(betazi = factor(labels))
    )
    sqrt(diag(.fit_vcov(fit)))[3:4]
  }
  expect_equal(zero(c("b", "a")), zero(NULL), tolerance = 3e-3)
})

test_that("the AME of a held coefficient has no standard error of its own", {
  gm_skip()
  # In a linear mean it is the coefficient.
  fit <- gm_held(po ~ x1 + x2 + (1 | g))
  for (type in c("classical", "CR1")) {
    got <- gm_ame(fit, vcov = type)
    expect_equal(got$est[[2L]], 0.3, label = type)
    expect_identical(is.na(got$se), c(FALSE, TRUE), label = type)
  }
  # An interaction left free enters it, by the mean of x1. That mean is moved
  # away from 0, where the error of the numerical derivative is large beside it.
  d <- transform(gm_d, x1 = x1 + 1)
  fit <- glmmTMB::glmmTMB(
    po ~ x1 * x2,
    d,
    map = list(beta = factor(c(1, 2, NA, 3))),
    start = list(beta = c(0, 0, 0.3, 0))
  )
  got <- gm_ame(fit)
  want <- mean(d$x1) * sqrt(diag(.fit_vcov(fit)))[["x1:x2"]]
  expect_equal(got$se[[2L]], want, tolerance = 1e-3)
})

test_that("without an estimated coefficient, no AME has a standard error", {
  gm_skip()
  # The fit without random effects, that of the LR test of the others and the
  # last one have no parameter at all.
  skip_if_zero_parameter_crash()
  b <- c(0.3, 0.4, 0.3)
  whole <- function(f) {
    glmmTMB::glmmTMB(
      f,
      gm_d,
      family = stats::poisson(),
      map = list(beta = factor(c(NA, NA, NA))),
      start = list(beta = b)
    )
  }
  mu <- exp(b[1L] + b[2L] * gm_d$x1 + b[3L] * gm_d$x2)
  expect_no_warning(got <- gm_ame(whole(po ~ x1 + x2)))
  expect_equal(got$est, b[2:3] * mean(mu), tolerance = 1e-6)
  expect_true(all(is.na(got$se)))
  fit <- whole(po ~ x1 + x2 + (1 | g))
  expect_no_warning(got <- gm_ame(fit, ame_re = "zero", vcov = "CR0"))
  expect_equal(got$est, b[2:3] * mean(mu), tolerance = 1e-6)
  expect_true(all(is.na(got$se)))
  # A marginal AME depends on the variance of the random effects, unless it
  # is held too.
  expect_false(anyNA(gm_ame(fit)$se))
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + (1 | g),
    gm_d,
    family = stats::poisson(),
    map = list(beta = factor(c(NA, NA, NA)), theta = factor(NA)),
    start = list(beta = b, theta = log(0.5))
  )
  for (type in c("classical", "CR0")) {
    expect_no_warning(got <- gm_ame(fit, vcov = type))
    expect_equal(got$est, b[2:3] * mean(mu) * exp(0.125), tolerance = 1e-6)
    expect_true(all(is.na(got$se)))
  }
})

test_that("the AME of a variable held at 0 is a constant under any link", {
  gm_skip()
  at0 <- function(f, ...) {
    glmmTMB::glmmTMB(
      f,
      gm_d,
      family = stats::poisson(),
      map = list(beta = factor(c(1, 2, NA))),
      ...
    )
  }
  fit <- at0(po ~ x1 + x2 + (1 | g))
  for (type in c("marginal", "conditional", "zero")) {
    got <- gm_ame(fit, ame_re = type)
    expect_equal(got$est[[2L]], 0, label = type)
    expect_identical(is.na(got$se), c(FALSE, TRUE), label = type)
  }
  # Unless it is in the zero-inflation too, or has a random slope.
  fit <- at0(zi ~ x1 + x2, ziformula = ~x2)
  expect_false(anyNA(gm_ame(fit)$se))
  fit <- at0(po ~ x1 + x2 + (0 + x2 | g))
  got <- gm_ame(fit, ame_re = "conditional")
  expect_gt(abs(got$est[[2L]]), 1e-4)
  expect_false(anyNA(got$se))
})

test_that("coefficients that do not match the parameters give no AME", {
  gm_skip()
  fit <- gm_held(po ~ x1 + x2, family = stats::poisson())
  local_mocked_bindings(.glmmTMB_free_coefs = function(fit) 2:1)
  expect_warning(
    got <- gm_ame(fit),
    "do not match its estimated parameters",
    class = "spicy_fallback"
  )
  expect_false(any(is.finite(got$est)))
})

test_that("the three AME of a mixed fit with a held coefficient", {
  gm_skip()
  fit <- gm_held(po ~ x1 + x2 + (1 | g), family = stats::poisson())
  ref <- glmmTMB::glmmTMB(
    po ~ x1 + offset(0.3 * x2) + (1 | g),
    gm_d,
    family = stats::poisson()
  )
  b <- glmmTMB::fixef(ref)$cond
  s2 <- exp(2 * ref$fit$par[["theta"]])
  eta <- b[[1L]] + b[[2L]] * gm_d$x1 + gm_d$o
  V <- stats::vcov(ref, full = TRUE)
  R <- .glmmTMB_cluster_robust_vcov(ref, "CR0")
  mu <- list(
    marginal = exp(eta + s2 / 2),
    zero = exp(eta),
    conditional = stats::fitted(ref)
  )
  for (re in names(mu)) {
    m <- mu[[re]]
    est <- c(b[[2L]], 0.3) * mean(m)
    J <- gm_grad_held(b[[2L]], m)
    at <- 1:2
    if (re == "marginal") {
      # theta is the log of the SD of the intercepts.
      J <- cbind(J, s2 * est)
      at <- 1:3
    }
    expect_no_warning(got <- gm_ame(fit, ame_re = re))
    gm_expect(got, est, J, V[at, at], re)
    expect_no_warning(got <- gm_ame(fit, ame_re = re, vcov = "CR0"))
    gm_expect(got, est, J, R[at, at], paste(re, "CR0"))
    got <- gm_ame(fit, ame_re = re, vcov = "CR1")
    gm_expect(got, est, J, R[at, at] * 30 / 29, paste(re, "CR1"))
  }
  expect_equal(gm_ame(fit), gm_ame(fit, ame_re = "marginal"))
})

test_that("the marginal AME with a shared coefficient or a held dispersion", {
  gm_skip()
  fit <- gm_tied(po ~ x1 + x2 + (1 | g), family = stats::poisson())
  ref <- glmmTMB::glmmTMB(po ~ s + (1 | g), gm_d, family = stats::poisson())
  b <- glmmTMB::fixef(ref)$cond
  s2 <- exp(2 * ref$fit$par[["theta"]])
  mu <- exp(b[[1L]] + b[[2L]] * gm_d$s + s2 / 2)
  est <- rep(b[[2L]] * mean(mu), 2)
  J <- cbind(gm_grad_tied(b[[2L]], mu), s2 * est)
  gm_expect(gm_ame(fit), est, J, stats::vcov(ref, full = TRUE), "tied")

  fit <- gm_size(nb ~ x1 + x2 + (1 | g))
  b <- unname(glmmTMB::fixef(fit)$cond)
  s2 <- exp(2 * fit$fit$par[["theta"]])
  X <- cbind(1, gm_d$x1, gm_d$x2)
  mu <- exp(drop(X %*% b) + s2 / 2)
  est <- b[2:3] * mean(mu)
  J <- rbind(
    c(b[2L] * colMeans(X * mu) + c(0, mean(mu), 0), s2 * est[1L]),
    c(b[3L] * colMeans(X * mu) + c(0, 0, mean(mu)), s2 * est[2L])
  )
  V <- stats::vcov(fit, full = TRUE)
  expect_true(is.na(V[4L, 4L]))
  gm_expect(gm_ame(fit), est, J, V[-4L, -4L], "size")
})

test_that("the marginal AME with a held or a shared variance", {
  gm_skip()
  X <- cbind(1, gm_d$x1, gm_d$x2)
  # `s2` is the variance of the random part; the gradient is over the three
  # coefficients.
  by_hand <- function(fit, s2) {
    b <- unname(glmmTMB::fixef(fit)$cond)
    mu <- exp(drop(X %*% b) + s2 / 2)
    list(
      est = b[2:3] * mean(mu),
      J = outer(b[2:3], colMeans(X * mu)) +
        mean(mu) * rbind(c(0, 1, 0), c(0, 0, 1))
    )
  }
  # The SD of the intercepts held at 0.5 is a constant.
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + (1 | g),
    gm_d,
    family = stats::poisson(),
    map = list(theta = factor(NA)),
    start = list(theta = log(0.5))
  )
  want <- by_hand(fit, 0.25)
  gm_expect(gm_ame(fit), want$est, want$J, stats::vcov(fit)$cond, "held")
  R <- .glmmTMB_cluster_robust_vcov(fit, "CR0")[1:3, 1:3]
  gm_expect(gm_ame(fit, vcov = "CR0"), want$est, want$J, R, "held, CR0")
  got <- gm_ame(fit, ame_re = "conditional")
  b <- unname(glmmTMB::fixef(fit)$cond)
  expect_equal(got$est, b[2:3] * mean(stats::fitted(fit)), tolerance = 1e-5)

  # One SD for two factors is one parameter.
  d <- transform(gm_d, h = factor(rep_len(1:12, 600)))
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + (1 | g) + (1 | h),
    d,
    family = stats::poisson(),
    map = list(theta = factor(c(1, 1)))
  )
  s2 <- 2 * exp(2 * fit$fit$par[["theta"]])
  want <- by_hand(fit, s2)
  J <- cbind(want$J, s2 * want$est)
  gm_expect(gm_ame(fit), want$est, J, fit$sdr$cov.fixed, "shared")
})

test_that("the marginal AME under propto() is that of the same intercepts", {
  gm_skip()
  skip_if_not_installed("glmmTMB", "1.1.10")
  d <- transform(gm_d, one = factor(1))
  I <- diag(nlevels(d$g))
  dimnames(I) <- list(levels(d$g), levels(d$g))
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + propto(0 + g | one, I),
    d,
    family = stats::poisson()
  )
  ref <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + (1 | g),
    d,
    family = stats::poisson()
  )
  got <- gm_ame(fit)
  want <- gm_ame(ref)
  expect_true(all(want$se > 0))
  expect_equal(got$est, want$est, tolerance = 1e-5)
  expect_equal(got$se, want$se, tolerance = 2e-3)
})

test_that("a family parameter held by `map` leaves the rest of the fit", {
  gm_skip()
  # A t distribution of a million degrees of freedom is the normal one.
  for (link in c("identity", "log")) {
    fit <- glmmTMB::glmmTMB(
      y ~ x1 + x2 + (1 | g),
      gm_d,
      family = glmmTMB::t_family(link = link),
      map = list(psi = factor(NA)),
      start = list(psi = log(1e6))
    )
    ref <- glmmTMB::glmmTMB(
      y ~ x1 + x2 + (1 | g),
      gm_d,
      family = stats::gaussian(link = link)
    )
    for (type in c("classical", "CR0")) {
      expect_no_warning(got <- gm_rows(fit, vcov = type))
      want <- gm_rows(ref, vcov = type)
      expect_true(all(want$std.error > 0))
      label <- paste(link, type)
      expect_identical(got[1:2], want[1:2], label = label)
      expect_equal(got$estimate, want$estimate, tolerance = 1e-3, label = label)
      expect_equal(
        got$std.error,
        want$std.error,
        tolerance = 3e-3,
        label = label
      )
    }
  }
})

test_that("the cut-points of an ordinal fit, whatever `map` does to them", {
  gm_skip()
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- withr::with_seed(6, {
    d <- gm_d
    u <- stats::rnorm(30, sd = 0.5)[d$g]
    d$rating <- cut(
      0.4 * d$x1 + u + stats::rlogis(nrow(d)),
      c(-Inf, -0.5, 0.6, 1.8, Inf),
      labels = c("a", "b", "c", "d"),
      ordered_result = TRUE
    )
    d
  })
  fit <- function(labels = NULL, psi = NULL) {
    glmmTMB::glmmTMB(
      rating ~ x1 + (1 | g),
      d,
      family = glmmTMB::ordinal(),
      map = if (!is.null(labels)) list(psi = factor(labels)),
      start = if (!is.null(psi)) list(psi = psi)
    )
  }
  terms <- c("a|b", "b|c", "c|d")
  cuts <- function(fit) {
    rows <- as.data.frame(table_regression(fit, output = "long"))
    rows <- rows[match(terms, rows$term), c("estimate", "std.error")]
    rownames(rows) <- terms
    rows
  }
  free <- fit()
  want <- cuts(free)
  # The model of ordinal::clmm().
  clmm <- summary(ordinal::clmm(rating ~ x1 + (1 | g), data = d))$coefficients
  expect_equal(want$estimate, unname(clmm[terms, 1L]), tolerance = 1e-3)
  expect_equal(want$std.error, unname(clmm[terms, 2L]), tolerance = 3e-3)
  # glmmTMB estimates three parameters, `psi`, and keeps their variance in the
  # order of the labels. summary() reads it in the order of the cut-points, and
  # has other standard errors for the same model.
  got <- cuts(fit(c("c", "b", "a")))
  expect_equal(got$estimate, want$estimate, tolerance = 1e-3)
  expect_equal(got$std.error, want$std.error, tolerance = 3e-3)
  se <- sqrt(diag(.fit_vcov(free)))[c("psi_1", "psi_3")]
  expect_gt(abs(log(se[[1L]] / se[[2L]])), 0.1)

  # One held, on which summary() stops, then two made equal. `full`: the three
  # parameters, from those the fit estimates.
  own <- function(psi) {
    S <- function(x) log(sum(exp(x)))
    vapply(
      1:3,
      function(j) S(psi[seq_len(j)]) - S(c(psi[-seq_len(j)], 0)),
      numeric(1)
    )
  }
  check <- function(fit, full) {
    V <- solve(numDeriv::hessian(fit$obj$fn, fit$fit$par))
    at <- names(fit$fit$par) == "psi"
    p <- unname(fit$fit$par[at])
    J <- numDeriv::jacobian(function(p) own(full(p)), p)
    got <- cuts(fit)
    expect_equal(got$estimate, own(full(p)), tolerance = 1e-6)
    se <- sqrt(diag(J %*% V[at, at] %*% t(J)))
    expect_equal(got$std.error, se, tolerance = 3e-3)
  }
  psi <- unname(free$fit$par[names(free$fit$par) == "psi"])
  check(fit(c("b", "a", NA), psi), function(p) c(p[2:1], psi[[3L]]))
  check(fit(c("b", "a", "a")), function(p) p[c(2L, 1L, 1L)])
  # Cut-points that are all given have no standard error.
  got <- cuts(fit(c(NA, NA, NA), psi))
  expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
  expect_identical(got$std.error, rep(NA_real_, 3L))
})

# ---- The null models -------------------------------------------------------

test_that("the R-squared of Nakagawa of a fit with `map`", {
  gm_skip()
  # The marginal and the conditional R-squared, then the ICC of a Poisson.
  r2 <- function(fit) {
    poisson <- stats::family(fit)$family == "poisson"
    gl <- broom::glance(table_regression(
      fit,
      show_fit_stats = c("r2_marginal", "r2_conditional", if (poisson) "icc")
    ))
    c(gl$r.squared.marginal, gl$r.squared.conditional, if (poisson) gl$icc)
  }
  # From the estimated part of the predictor, the SD of the intercepts and
  # the null model; `size` = Inf for a Poisson.
  by_hand <- function(fit, null, size) {
    held <- 3L %in% which(is.na(fit$modelInfo$map$beta))
    lp <- stats::predict(fit, re.form = NA) - held * gm_d$o
    s2 <- exp(2 * fit$fit$par[["theta"]])
    lambda <- exp(
      glmmTMB::fixef(null)$cond[[1L]] + exp(2 * null$fit$par[["theta"]]) / 2
    )
    f <- stats::var(lp)
    d <- log1p(1 / lambda + 1 / size)
    c(c(f, f + s2) / (f + s2 + d), s2 / (s2 + d))
  }
  null <- glmmTMB::glmmTMB(po ~ 1 + (1 | g), gm_d, family = stats::poisson())
  held <- gm_held(po ~ x1 + x2 + (1 | g), family = stats::poisson())
  tied <- gm_tied(po ~ x1 + x2 + (1 | g), family = stats::poisson())
  for (fit in list(held, tied)) {
    expect_no_warning(got <- r2(fit))
    expect_equal(got, by_hand(fit, null, Inf), tolerance = 1e-5)
  }
  # The dispersion stays held in the null model, with a coefficient or alone.
  null <- gm_size(nb ~ 1 + (1 | g))
  both <- glmmTMB::glmmTMB(
    nb ~ x1 + x2 + (1 | g),
    gm_d,
    family = glmmTMB::nbinom2(),
    map = list(beta = factor(c(1, 2, NA)), betadisp = factor(NA)),
    start = list(beta = c(0, 0, 0.3), betadisp = log(2))
  )
  for (fit in list(gm_size(nb ~ x1 + x2 + (1 | g)), both)) {
    expect_no_warning(got <- r2(fit))
    expect_equal(got[1:2], by_hand(fit, null, 2)[1:2], tolerance = 1e-5)
    frame <- .nakagawa_r2(fit)
    # The same null model from the data of the call.
    local({
      local_mocked_bindings(.nakagawa_null_on_frame = function(...) NULL)
      expect_equal(.nakagawa_r2(fit), frame, tolerance = 1e-5)
    })
  }
  # None without random effects, as for the same model without `map`.
  plain <- glmmTMB::glmmTMB(po ~ x1 + x2, gm_d, family = stats::poisson())
  shown <- function(fit) table_regression(fit, output = "data.frame")$variable
  for (fit in list(
    gm_held(po ~ x1 + x2, family = stats::poisson()),
    gm_tied(po ~ x1 + x2, family = stats::poisson())
  )) {
    expect_no_warning(rows <- shown(fit))
    expect_false("r2_marginal" %in% rows)
    expect_identical(rows, shown(plain))
  }
})

# The LR test of the random intercept.
gm_chi2 <- function(fit) {
  lrt <- as_regression_frame(fit, model_id = "M1")$info$random_effects$null_lrt
  testthat::expect_identical(lrt$df, 1L)
  lrt$chi2
}

test_that("a held coefficient is an offset", {
  gm_skip()
  stats_of <- function(fit) {
    tokens <- c("r2_marginal", "r2_conditional", "aic", "icc")
    n <- if (stats::family(fit)$family == "poisson") 4L else 3L
    gl <- broom::glance(
      table_regression(fit, show_fit_stats = tokens[seq_len(n)])
    )
    ame <- gm_ame(fit)
    c(
      r2m = gl$r.squared.marginal,
      r2c = gl$r.squared.conditional,
      aic = gl$AIC,
      icc = if (n == 4L) gl$icc,
      chi2 = gm_chi2(fit),
      ame = ame$est[[1L]],
      se = ame$se[[1L]]
    )
  }
  held <- list(
    gm_held(po ~ x1 + x2 + (1 | g), family = stats::poisson()),
    gm_held(nb ~ x1 + x2 + (1 | g), family = glmmTMB::nbinom2())
  )
  twin <- list(
    glmmTMB::glmmTMB(
      po ~ x1 + offset(0.3 * x2) + (1 | g),
      gm_d,
      family = stats::poisson()
    ),
    glmmTMB::glmmTMB(
      nb ~ x1 + offset(0.3 * x2) + (1 | g),
      gm_d,
      family = glmmTMB::nbinom2()
    )
  )
  for (i in 1:2) {
    want <- stats_of(twin[[i]])
    expect_true(all(is.finite(want)))
    expect_equal(stats_of(held[[i]]), want, tolerance = 1e-3)
  }
})

test_that("the LR test of the random effects holds what `map` holds", {
  gm_skip()
  skip_if_not_installed("MASS")
  against <- function(fit, null) {
    ref <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(null))
    expect_gt(ref, 1)
    expect_equal(gm_chi2(fit), ref, tolerance = 1e-5)
  }
  against(
    gm_held(po ~ x1 + x2 + (1 | g), family = stats::poisson()),
    stats::logLik(stats::glm(po ~ x1 + offset(o), stats::poisson(), gm_d))
  )
  against(
    gm_tied(po ~ x1 + x2 + (1 | g), family = stats::poisson()),
    stats::logLik(stats::glm(po ~ s, stats::poisson(), gm_d))
  )
  null <- stats::glm(nb ~ x1 + x2, MASS::negative.binomial(2), gm_d)
  against(
    gm_size(nb ~ x1 + x2 + (1 | g)),
    sum(stats::dnbinom(gm_d$nb, size = 2, mu = stats::fitted(null), log = TRUE))
  )
})

# The fit keeps a held variance and the model without random effects does
# not: the two are not nested, and their difference is no chi-square.
test_that("a held variance leaves no LR test of the random effects", {
  gm_skip()
  skip_if_not_installed("lme4")
  lrt <- function(fit) {
    as_regression_frame(fit, model_id = "M1")$info$random_effects$null_lrt
  }
  d <- gm_d
  d$h <- factor(rep(1:10, length.out = nrow(d)))
  two <- function(...) {
    f <- po ~ x1 + (1 | g) + (1 | h)
    glmmTMB::glmmTMB(f, d, family = stats::poisson(), ...)
  }
  expect_identical(lrt(two())$df, 2L)
  held <- two(
    map = list(theta = factor(c(1, NA))),
    start = list(theta = c(0, log(0.5)))
  )
  expect_null(lrt(held))
  # A held correlation leaves the null nested.
  null <- stats::lm(Reaction ~ Days, lme4::sleepstudy)
  fit <- glmmTMB::glmmTMB(
    Reaction ~ Days + (Days | Subject),
    lme4::sleepstudy,
    map = list(theta = factor(c(1, 2, NA))),
    start = list(theta = c(0, 0, 0))
  )
  expect_identical(lrt(fit)$df, 2L)
  expect_equal(
    lrt(fit)$chi2,
    2 * as.numeric(stats::logLik(fit) - stats::logLik(null)),
    tolerance = 1e-5
  )
})

test_that("so does one held in the zero-inflation part", {
  gm_skip()
  lrt <- function(...) {
    fit <- glmmTMB::glmmTMB(
      zi ~ x1 + (1 | g),
      gm_d,
      family = stats::poisson(),
      ziformula = ~ 1 + (1 | g),
      ...
    )
    as_regression_frame(fit, model_id = "M1")$info$random_effects$null_lrt
  }
  expect_identical(lrt()$df, 2L)
  expect_null(lrt(
    map = list(thetazi = factor(NA)),
    start = list(thetazi = log(0.5))
  ))
})

test_that("a known variance (equalto()) leaves no LR test either", {
  gm_skip()
  skip_if_not_installed("glmmTMB", "1.1.14")
  d <- gm_d
  d$h <- factor(rep(1:10, length.out = nrow(d)))
  d$one <- factor(1)
  V <- 0.04 * diag(10)
  dimnames(V) <- list(levels(d$h), levels(d$h))
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + (1 | g) + equalto(0 + h | one, V),
    d,
    family = stats::poisson()
  )
  re <- as_regression_frame(fit, model_id = "M1")$info$random_effects
  expect_null(re$null_lrt)
})
