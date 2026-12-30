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
  expect_identical(.glmmTMB_coef_parameter(fit), c(1L, 2L, NA, NA))
  b1 <- glmmTMB::fixef(fit)$cond[["x1"]]
  # The warning is that of glmmTMB on the covariance matrix of such a fit.
  expect_warning(got <- gm_ame(fit), "rank-deficiency", fixed = TRUE)
  got <- got[match(c("x1", "x2"), got$term), ]
  want <- c(b1, 0.3) * mean(stats::fitted(fit))
  expect_equal(got$est, want, tolerance = 1e-5)
  plain <- gm_ame(gm_held(po ~ x1 + x2, family = stats::poisson()))
  expect_equal(got$se, plain$se, tolerance = 2e-3)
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

test_that("a held variance parameter is refused for what it is", {
  gm_skip()
  fit <- glmmTMB::glmmTMB(
    po ~ x1 + x2 + (1 | g),
    gm_d,
    family = stats::poisson(),
    map = list(theta = factor(NA)),
    start = list(theta = log(0.5))
  )
  expect_error(
    gm_ame(fit),
    "variance parameters are not estimated (`map`)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  b <- unname(glmmTMB::fixef(fit)$cond)
  got <- gm_ame(fit, ame_re = "conditional")
  expect_equal(got$est, b[2:3] * mean(stats::fitted(fit)), tolerance = 1e-5)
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
