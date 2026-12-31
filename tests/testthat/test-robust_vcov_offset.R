# Robust variances of the fits with an offset. The scores of sandwich for a
# polr and a clm, the residuals of clubSandwich for an lmer and of
# AER::ivreg(), and the linear predictors of an rms lrm leave the offset
# out: the oracles are the scores differentiated by hand, the same model on
# `y - offset` where it is linear, and the glm twin of an lrm.

off_data <- function(seed = 1L, n = 300L, g = 25L) {
  withr::with_seed(seed, {
    d <- data.frame(
      x = stats::rnorm(n),
      z = stats::rnorm(n),
      cl = sample(g, n, TRUE),
      o = stats::runif(n, 0, 3),
      w = sample(1:3, n, TRUE)
    )
    d$y <- cut(
      0.8 * d$x + d$o + stats::rlogis(n),
      c(-Inf, 0.5, 1.8, 3, Inf),
      labels = c("a", "b", "c", "e"),
      ordered_result = TRUE
    )
    d$v <- d$x + d$o + stats::rnorm(g)[d$cl] + stats::rnorm(n)
    d$b <- stats::rbinom(n, 1L, stats::plogis(d$x + d$o - 2))
    d
  })
}

# The cumulative model of `y` on `x` with `offset`, by observation:
# parameters c(beta, zeta). clm() maximises with outer cut-points at
# -1e5 and 1e5, which the tails of a cauchit link show.
off_loglik <- function(par, d, cdf, offset, w = 1, end = Inf) {
  z <- c(-end, par[-1L], end)
  eta <- par[1L] * d$x + offset
  k <- as.integer(d$y)
  w * log(cdf(z[k + 1L] - eta) - cdf(z[k] - eta))
}

off_cdf <- list(
  logit = stats::plogis,
  probit = stats::pnorm,
  cloglog = function(q) 1 - exp(-exp(q)),
  cauchit = stats::pcauchy
)

# CR1 by hand, in the order c(beta, zeta).
off_cr1 <- function(par, d, cdf, offset, w = 1) {
  s <- numDeriv::jacobian(
    off_loglik,
    par,
    d = d,
    cdf = cdf,
    offset = offset,
    w = w
  )
  h <- numDeriv::hessian(
    function(p) sum(off_loglik(p, d, cdf, offset, w)),
    par
  )
  u <- rowsum(s, d$cl)
  g <- nrow(u)
  b <- solve(-h)
  g / (g - 1) * b %*% crossprod(u) %*% b
}

test_that("the scores of a polr and a clm with an offset are the gradient", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- off_data()
  for (link in names(off_cdf)) {
    # polr's optimum is that of optim(): tightened.
    fp <- MASS::polr(
      y ~ x + offset(o),
      data = d,
      weights = w,
      method = if (link == "logit") "logistic" else link,
      Hess = TRUE,
      control = list(reltol = 1e-14)
    )
    fc <- ordinal::clm(
      y ~ x + offset(o),
      data = d,
      weights = w,
      link = link
    )
    sp <- .cumulative_estfun(fp)
    sc <- .cumulative_estfun(fc)
    gp <- numDeriv::jacobian(
      off_loglik,
      c(fp$coefficients, fp$zeta),
      d = d,
      cdf = off_cdf[[link]],
      offset = d$o,
      w = d$w
    )
    gc <- numDeriv::jacobian(
      off_loglik,
      c(fc$beta, fc$alpha),
      d = d,
      cdf = off_cdf[[link]],
      offset = d$o,
      w = d$w,
      end = 1e5
    )
    expect_equal(sp, gp, tolerance = 1e-6, info = link)
    expect_equal(sc, gc[, c(2:4, 1L)], tolerance = 1e-6, info = link)
    expect_lt(max(abs(colSums(sc)) / apply(sc, 2L, stats::sd)), 1e-3)
  }
})

test_that("CR1 of a polr and a clm with an offset is the sandwich by hand", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("sandwich")
  d <- off_data()
  fits <- list(
    MASS::polr(
      y ~ x + offset(o),
      data = d,
      Hess = TRUE,
      control = list(reltol = 1e-14)
    ),
    ordinal::clm(y ~ x + offset(o), data = d)
  )
  for (fit in fits) {
    par <- c(
      if (inherits(fit, "clm")) fit$beta else fit$coefficients,
      if (inherits(fit, "clm")) fit$alpha else fit$zeta
    )
    hand <- sqrt(off_cr1(par, d, stats::plogis, d$o)[1L, 1L])
    # The defect: what sandwich gives without the offset is far from it.
    raw <- sandwich::vcovCL(fit, cluster = d$cl, type = "HC0")
    expect_gt(abs(sqrt(raw["x", "x"]) / hand - 1), 0.05)
    out <- table_regression(
      fit,
      vcov = "CR1",
      cluster = d$cl,
      show_columns = c("b", "se", "ame", "ame_se"),
      output = "long"
    )
    b <- out[out$term == "x" & out$estimate_type == "B", ]
    expect_equal(nrow(b), 1L)
    # Both sides rest on numerical derivatives (3e-8 and 2e-6 apart on
    # Windows); the defect moves them by 5 percent or more.
    expect_equal(b$std.error, hand, tolerance = 1e-3)
    # The AME of the last category, by the delta method.
    ame <- function(p) {
      mean(p[1L] * stats::dlogis(p[4L] - p[1L] * d$x - d$o))
    }
    j <- numDeriv::grad(ame, par)
    v <- off_cr1(par, d, stats::plogis, d$o)
    a <- out[out$estimate_type == "ame" & out$outcome_level %in% "e", ]
    expect_equal(nrow(a), 1L)
    expect_equal(a$std.error, sqrt(drop(j %*% v %*% j)), tolerance = 1e-3)
  }
})

test_that("the offset scores are those of sandwich when the offset is 0", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("sandwich")
  d <- off_data()
  d$zero <- 0
  fits <- list(
    MASS::polr(y ~ x + z + offset(zero), data = d, Hess = TRUE),
    ordinal::clm(y ~ x + z + offset(zero), data = d),
    # No slope: the offset is the whole linear predictor.
    ordinal::clm(y ~ offset(zero), data = d)
  )
  for (fit in fits) {
    expect_equal(
      .cumulative_estfun(fit),
      unname(sandwich::estfun(fit)),
      tolerance = 1e-12
    )
    vc <- compute_model_vcov(fit, "CR1", d$cl)
    expect_equal(vc, own_vcovCL(fit, d$cl), tolerance = 1e-10)
    # The bread of a polr is a numerical Hessian there.
    ref <- sandwich::vcovCL(fit, cluster = d$cl, type = "HC0")
    expect_equal(sqrt(diag(vc)), sqrt(diag(ref)), tolerance = 1e-3)
  }
})

test_that("a polr with a loglog link takes CR1", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("numDeriv")
  d <- off_data()
  fit <- MASS::polr(
    y ~ x + offset(o),
    data = d,
    method = "loglog",
    Hess = TRUE,
    control = list(reltol = 1e-14)
  )
  y <- as.integer(d$y)
  i <- seq_along(y)
  ll <- function(t) {
    u <- cbind(-Inf, outer(-t[1L] * d$x - d$o, t[-1L], `+`), Inf)
    p <- exp(-exp(-u))
    log(p[cbind(i, y + 1L)] - p[cbind(i, y)])
  }
  b <- unname(c(fit$coefficients, fit$zeta))
  expect_equal(sum(ll(b)), as.numeric(logLik(fit)), tolerance = 1e-10)
  J <- rowsum(numDeriv::jacobian(ll, b), d$cl)
  D <- vcov(fit)
  g <- nrow(J)
  ref <- sqrt(diag(D %*% crossprod(J) %*% D) * g / (g - 1))
  se <- sqrt(diag(compute_model_vcov(fit, "CR1", d$cl)))
  expect_lt(max(abs(se / ref - 1)), 1e-3)
})

test_that("CR* of an lmer with an offset is that of the model on y - offset", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- off_data()
  d$vo <- d$v - d$o
  ref <- lme4::lmer(vo ~ x + (1 | cl), data = d)
  fits <- list(
    lme4::lmer(v ~ x + offset(o) + (1 | cl), data = d),
    lme4::lmer(v ~ x + (1 | cl), data = d, offset = o)
  )
  for (fit in fits) {
    for (type in c("CR0", "CR2")) {
      expect_equal(
        as.matrix(compute_model_vcov(fit, type, d$cl)),
        as.matrix(compute_model_vcov(ref, type, d$cl)),
        tolerance = 1e-5
      )
    }
    # The user's fit is left as it was.
    expect_equal(unname(lme4::getME(fit, "y")), d$v)
  }
})

test_that("CR0 of an lrm with an offset is that of its glm twin", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("clubSandwich")
  d <- off_data()
  d$x[c(4L, 9L)] <- NA
  fit <- rms::lrm(b ~ x + offset(o), data = d, x = TRUE, y = TRUE)
  twin <- stats::glm(b ~ x + offset(o), stats::binomial(), data = d)
  cl <- d$cl[!is.na(d$x)]
  # Two optimizers, 2e-6 apart on Windows.
  expect_equal(
    unname(compute_model_vcov(fit, "CR0", cl)),
    unname(as.matrix(compute_model_vcov(twin, "CR0", cl))),
    tolerance = 1e-4
  )
  # The offset is read in the data: with other rows, no variance.
  d <- d[1:100, ]
  expect_error(
    compute_model_vcov(fit, "CR0", cl),
    "model.frame() failed",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})

test_that("HC1 and CR1 of an ivreg with an offset are those of y - offset", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- off_data()
  d$e <- d$x + d$z
  d$vo <- d$v - d$o
  for (engine in list(AER::ivreg, ivreg::ivreg)) {
    fit <- engine(v ~ e + offset(o) | z, data = d)
    ref <- engine(vo ~ e | z, data = d)
    for (type in c("HC1", "CR1")) {
      expect_equal(
        as.matrix(compute_model_vcov(fit, type, d$cl)),
        as.matrix(compute_model_vcov(ref, type, d$cl)),
        tolerance = 1e-8
      )
    }
  }
  bare <- AER::ivreg(v ~ e + offset(o) | z, data = d, model = FALSE)
  expect_error(
    compute_model_vcov(bare, "HC1"),
    "not enough information",
    class = "spicy_unsupported_vcov"
  )
})
