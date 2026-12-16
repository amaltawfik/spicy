# Coverage of the mixed-model extractors: the null model the LR test of
# the random effects names for each glmmTMB family, the ICC of a cloglog
# glmer, the per-slope LR test of a bar without intercept, and the
# classical variance of a merMod.

cov15_glmmtmb_data <- function() {
  set.seed(1)
  n <- 300
  d <- data.frame(g = factor(rep(1:30, each = 10)), x = runif(n))
  u <- rnorm(30, sd = 0.3)[d$g]
  d$yb <- rbinom(n, 1, stats::plogis(-0.3 + 0.8 * d$x + 2 * u))
  d$yc <- stats::rpois(n, exp(0.5 + 0.3 * d$x + u))
  d$yg <- exp(1 + 0.2 * d$x + u + stats::rnorm(n, sd = 0.3))
  d$yp <- stats::plogis(0.2 * d$x + u + stats::rnorm(n, sd = 0.5))
  # log and inverse binomial links: glmmTMB starts every coefficient at
  # 0, where p = exp(0) = 1 and p = 1 / 0 have no likelihood. A constant
  # offset moves that start inside (0, 1), for the null refit too.
  d$o_log <- log(0.2)
  d$yl <- rbinom(n, 1, pmin(0.9, exp(log(0.2) + 0.3 * d$x + u)))
  d$o_inv <- 3
  d$yi <- rbinom(n, 1, 1 / (3 + 0.5 * d$x + 0.3 * u))
  d
}

cov15_null_label <- function(key, ...) {
  spicy:::.re_null_model(key, ...)$family_label
}

test_that("the RE LR test of a glmmTMB names the null of its family and link", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- cov15_glmmtmb_data()
  fit_tmb <- function(f, family) {
    suppressWarnings(glmmTMB::glmmTMB(f, data = d, family = family))
  }
  cases <- list(
    list(
      yb ~ x + (1 | g),
      stats::binomial("probit"),
      "note_re_null_family",
      "probit"
    ),
    list(yg ~ x + (1 | g), stats::gaussian("log"), "note_re_null_gaussian"),
    list(yc ~ x + (1 | g), glmmTMB::nbinom2(), "note_re_null_nb"),
    list(yp ~ x + (1 | g), glmmTMB::beta_family(), "note_re_null_beta"),
    list(
      yl ~ x + (1 | g) + offset(o_log),
      stats::binomial("log"),
      "note_re_null_log_binomial"
    ),
    list(
      yi ~ x + (1 | g) + offset(o_inv),
      stats::binomial("inverse"),
      "note_re_null_binomial"
    )
  )
  for (cs in cases) {
    fit <- fit_tmb(cs[[1L]], cs[[2L]])
    r <- spicy:::.null_lrt_glmmTMB(fit)
    want <- do.call(cov15_null_label, cs[-(1:2)])
    expect_identical(r$family_label, want, label = cs[[3L]])
    expect_identical(r$df, 1L, label = cs[[3L]])
  }
  # The statistic is that of the two fits, for the log-binomial one.
  fit <- fit_tmb(yl ~ x + (1 | g) + offset(o_log), stats::binomial("log"))
  fit0 <- fit_tmb(yl ~ x + offset(o_log), stats::binomial("log"))
  expect_equal(
    spicy:::.null_lrt_glmmTMB(fit)$chi2,
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0))),
    tolerance = 1e-6
  )
})

test_that("a log-binomial glmmTMB without offset keeps its RE LR test", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- cov15_glmmtmb_data()
  # Without the offset, the null refit starts at beta = 0 (p = 1, NaN
  # likelihood): it is retried from the fitted fixed effects.
  start <- list(beta = c(log(0.2), 0))
  fit <- suppressWarnings(glmmTMB::glmmTMB(
    yl ~ x + (1 | g),
    data = d,
    family = stats::binomial("log"),
    start = start
  ))
  fit0 <- suppressWarnings(glmmTMB::glmmTMB(
    yl ~ x,
    data = d,
    family = stats::binomial("log"),
    start = start
  ))
  expect_no_warning(r <- spicy:::.null_lrt_glmmTMB(fit))
  expect_identical(
    r$family_label,
    cov15_null_label("note_re_null_log_binomial")
  )
  expect_equal(
    r$chi2,
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0))),
    tolerance = 1e-6
  )
})

test_that("the ICC of a cloglog glmer uses the latent variance pi^2 / 6", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  set.seed(1)
  n <- 200
  d <- data.frame(g = factor(rep(1:20, each = 10)), x = stats::rnorm(n))
  eta <- -0.5 + 0.4 * d$x + stats::rnorm(20, sd = 0.7)[d$g]
  d$y <- rbinom(n, 1, 1 - exp(-exp(eta)))
  fit <- lme4::glmer(y ~ x + (1 | g), data = d, family = binomial("cloglog"))
  vu <- as.numeric(lme4::VarCorr(fit)$g)
  expect_equal(
    spicy:::.merMod_link_distribution_variance(fit, vu),
    pi^2 / 6
  )
  re <- spicy:::.merMod_random_effects(fit)
  expect_equal(re$icc, vu / (vu + pi^2 / 6), tolerance = 1e-10)
})

test_that("the LR test of a slope in a bar without intercept keeps the other slope", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  set.seed(9)
  n <- 300
  d <- data.frame(
    gr = factor(rep(1:30, each = 10)),
    x = stats::rnorm(n),
    z = stats::rnorm(n)
  )
  d$y <- 1 +
    (0.5 + stats::rnorm(30, sd = 0.6)[d$gr]) * d$x +
    (0.3 + stats::rnorm(30, sd = 0.4)[d$gr]) * d$z +
    stats::rnorm(n)
  fit <- lme4::lmer(y ~ x + z + (0 + x + z | gr), data = d, REML = FALSE)
  res <- spicy:::.compute_re_term_tests(fit, "lrt")
  expect_identical(res$term, c("x", "z"))
  # Dropping x leaves (0 + z | gr): one variance and one covariance out.
  red_x <- lme4::lmer(y ~ x + z + (0 + z | gr), data = d, REML = FALSE)
  chi2_x <- 2 *
    (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(red_x)))
  expect_equal(res$statistic[1L], chi2_x, tolerance = 1e-6)
  expect_identical(res$df, c(2, 2))
  expect_equal(
    res$p_value[1L],
    0.5 *
      stats::pchisq(chi2_x, 2, lower.tail = FALSE) +
      0.5 * stats::pchisq(chi2_x, 1, lower.tail = FALSE),
    tolerance = 1e-10
  )
})

test_that("the classical variance is lme4's for a merMod and vcov() otherwise", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_equal(
    as.matrix(spicy:::compute_model_vcov(fit, type = "classical")),
    as.matrix(spicy:::.merMod_vcov(fit))
  )
  expect_equal(
    as.matrix(spicy:::compute_model_vcov(fit, type = "classical")),
    as.matrix(stats::vcov(fit))
  )
  g <- stats::glm(am ~ wt, data = mtcars, family = binomial())
  expect_identical(
    spicy:::compute_model_vcov(g, type = "classical"),
    stats::vcov(g)
  )
})
