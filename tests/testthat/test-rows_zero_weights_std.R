# ---------------------------------------------------------------------------
# Rows of prior weight 0: standardized coefficients.
#
# A row of weight 0 stays in the model frame without being an observation.
# The SDs of every standardization method are taken on the other rows, so
# the beta rows of the fit with zero weights are those of the same model
# refitted without them (`d[d$w > 0, ]`), every numeric column. Since
# 2026-12-18 the SDs are weighted (weights brought to the number of rows
# of positive weight, denominator n - 1; integer binomial weights are
# trials, denominator sum(w) - 1). lmer is not held to this: lme4 counts a
# row of weight 0 in its estimates. Decision records:
# dev/decisions/2026-12-17-lignes-poids-nuls-standardisation.md and
# dev/decisions/2026-12-18-standardisation-ponderee.md.
# ---------------------------------------------------------------------------

# Weighted mean and SD by hand, on the rows of positive weight: the
# general rule, and the trials of a binomial fit.
.zws_moments <- function(x, w, trials = FALSE) {
  keep <- w > 0
  x <- x[keep]
  w <- w[keep]
  if (!trials) {
    w <- w * length(w) / sum(w)
  }
  m <- sum(w * x) / sum(w)
  c(m, sqrt(sum(w * (x - m)^2) / (sum(w) - 1)))
}
.zws_sd <- function(x, w, trials = FALSE) .zws_moments(x, w, trials)[2L]

# MASS::birthwt, 189 rows, weights 1 to 3, 8 rows of weight 0: 181
# observations. `wf` is a non-integer weight with the same zeros.
.zws_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  d$id <- rep(1:40, length.out = nrow(d))
  d <- d[order(d$id), ]
  rownames(d) <- NULL
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  d$wf <- d$w * 0.37 + (d$w > 0) * 0.11
  d$off <- log(1 + d$age / 10)
  d
}

# The three warnings these tables give by design, and only them: the
# caveat on interaction terms (both sides), the dispersion of a glm whose
# summary() sets the rows of weight 0 aside (the fit with zero weights)
# and the refit of a binomial glm with non-integer weights. Every other
# warning reaches the test.
.zws_expected_warning <- function(w) {
  msg <- conditionMessage(w)
  (inherits(w, "spicy_caveat") &&
    grepl("requested on models with non-additive terms", msg, fixed = TRUE)) ||
    grepl(
      "observations with zero weight not used for calculating dispersion",
      msg,
      fixed = TRUE
    ) ||
    grepl("non-integer #successes in a binomial glm", msg, fixed = TRUE)
}

# The long table of a fit.
.zws_long <- function(fit, method, ...) {
  withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      standardized = method,
      output = "long",
      ...
    )),
    warning = function(w) {
      if (.zws_expected_warning(w)) invokeRestart("muffleWarning")
    }
  )
}

# Every numeric column of the two long tables, for each method. The
# inference columns take `tol_inference` (by default `tol`).
.zws_inference_cols <- c(
  "std.error",
  "statistic",
  "p.value",
  "conf.low",
  "conf.high"
)
.zws_expect_same <- function(
  fZ,
  fD,
  methods,
  tol = 1e-8,
  tol_inference = tol,
  ...
) {
  for (m in methods) {
    a <- .zws_long(fZ, m, ...)
    b <- .zws_long(fD, m, ...)
    expect_identical(
      paste(a$term, a$estimate_type),
      paste(b$term, b$estimate_type)
    )
    expect_true(any(a$estimate_type == "beta" & is.finite(a$estimate)))
    num <- names(a)[vapply(a, is.numeric, logical(1))]
    for (col in num) {
      tl <- if (col %in% .zws_inference_cols) tol_inference else tol
      expect_equal(a[[col]], b[[col]], tolerance = tl, info = paste(m, col))
    }
  }
}

.ZWS_M4 <- c("posthoc", "basic", "smart", "refit")

test_that("lm: every method equals the fit without the rows of weight 0", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .zws_data()
  dD <- d[d$w > 0, ]
  .zws_expect_same(
    lm(bwt ~ age * smoke + lwt, d, weights = w),
    lm(bwt ~ age * smoke + lwt, dD, weights = w),
    .ZWS_M4
  )
  # A factor in an interaction, non-integer weights.
  .zws_expect_same(
    lm(bwt ~ age + race * lwt, d, weights = wf),
    lm(bwt ~ age + race * lwt, dD, weights = wf),
    .ZWS_M4
  )
  # An offset argument, divided by the SD of the response in the refit.
  .zws_expect_same(
    lm(bwt ~ age + lwt, d, weights = w, offset = 100 * off),
    lm(bwt ~ age + lwt, dD, weights = w, offset = 100 * off),
    .ZWS_M4
  )
  # `subset` and rows with a missing value.
  d$lwt[c(5, 60, 61)] <- NA
  dD <- d[d$w > 0, ]
  .zws_expect_same(
    lm(bwt ~ age + lwt + race, d, weights = w, subset = age > 17),
    lm(bwt ~ age + lwt + race, dD, weights = w, subset = age > 17),
    .ZWS_M4
  )
})

test_that("lm: the betas are b x SD(x) / SD(y) on the 181 observations", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  # The rows of the reproduction of the defect: birthwt in its own order.
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  dD <- d[d$w > 0, ]
  fZ <- lm(bwt ~ age * smoke + lwt, d, weights = w)
  b <- coef(fZ)
  l <- .zws_long(fZ, "posthoc")
  beta <- l[l$estimate_type == "beta", ]
  # By hand on the 181 rows, weighted SDs. The unweighted SDs gave
  # 0.084171936 and 0.194899393 on the 181 rows, 0.087142675 and
  # 0.191296634 on the 189.
  expect_equal(
    beta$estimate[beta$term == "age"],
    b[["age"]] * .zws_sd(dD$age, dD$w) / .zws_sd(dD$bwt, dD$w),
    tolerance = 1e-10
  )
  expect_equal(
    beta$estimate[beta$term == "lwt"],
    b[["lwt"]] * .zws_sd(dD$lwt, dD$w) / .zws_sd(dD$bwt, dD$w),
    tolerance = 1e-10
  )
  # The refit by hand: weighted z-scores on the 181 rows, the same weights.
  sc <- function(x) {
    m <- .zws_moments(x, dD$w)
    (x - m[1L]) / m[2L]
  }
  r <- lm(sc(bwt) ~ sc(age) + smoke + sc(lwt), dD, weights = w)
  l <- .zws_long(lm(bwt ~ age + smoke + lwt, d, weights = w), "refit")
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "lwt"],
    coef(r)[["sc(lwt)"]],
    tolerance = 1e-10
  )
})

test_that("glm, glm.nb, brglmFit: every method equals the fit without them", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .zws_data()
  dD <- d[d$w > 0, ]
  .zws_expect_same(
    glm(low ~ age + lwt + race + smoke, binomial, d, weights = w),
    glm(low ~ age + lwt + race + smoke, binomial, dD, weights = w),
    c(.ZWS_M4, "pseudo")
  )
  .zws_expect_same(
    glm(low ~ age * smoke + lwt, binomial("probit"), d, weights = wf),
    glm(low ~ age * smoke + lwt, binomial("probit"), dD, weights = wf),
    c(.ZWS_M4, "pseudo")
  )
  .zws_expect_same(
    glm(ftv ~ age + lwt + smoke, poisson, d, weights = w, offset = off),
    glm(ftv ~ age + lwt + smoke, poisson, dD, weights = w, offset = off),
    .ZWS_M4
  )
  .zws_expect_same(
    glm(bwt ~ age + lwt + race, Gamma("log"), d, weights = w),
    glm(bwt ~ age + lwt + race, Gamma("log"), dD, weights = w),
    .ZWS_M4
  )
  .zws_expect_same(
    suppressWarnings(MASS::glm.nb(ftv ~ age + lwt + smoke, d, weights = w)),
    suppressWarnings(MASS::glm.nb(ftv ~ age + lwt + smoke, dD, weights = w)),
    .ZWS_M4
  )
  skip_if_not_installed("brglm2")
  # The bias-reduced estimates agree to 7.5e-9 between the two fits.
  .zws_expect_same(
    glm(
      low ~ age + lwt + race,
      binomial,
      d,
      weights = w,
      method = brglm2::brglmFit
    ),
    glm(
      low ~ age + lwt + race,
      binomial,
      dD,
      weights = w,
      method = brglm2::brglmFit
    ),
    c(.ZWS_M4, "pseudo"),
    tol = 1e-7
  )
})

test_that("glm pseudo: SD(Y*) is taken on the 181 observations", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .zws_data()
  fZ <- glm(low ~ age + lwt + smoke, binomial, d, weights = w)
  pos <- d$w > 0
  eta <- predict(fZ, type = "link")[pos]
  # Menard: b x SD(x) / sqrt(var(eta) + pi^2 / 3), every SD on the 181 rows,
  # those of the trials (integer binomial weights).
  w <- d$w[pos]
  expected <- coef(fZ)[["lwt"]] *
    .zws_sd(d$lwt[pos], w, TRUE) /
    sqrt(.zws_sd(eta, w, TRUE)^2 + pi^2 / 3)
  l <- .zws_long(fZ, "pseudo")
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "lwt"],
    expected,
    tolerance = 1e-10
  )
})

# Weights 1 to 3 with a few zeros.
.zws_w <- function(n, zero) {
  w <- rep(c(1, 2, 3), length.out = n)
  w[zero] <- 0
  w
}

# A fit that converged: no warning and no message from the engine
# (singular fit, gradient, Hessian).
.zws_clean_fit <- function(expr) {
  out <- character(0)
  fit <- withCallingHandlers(
    expr,
    warning = function(w) {
      out <<- c(out, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      out <<- c(out, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(out, character(0))
  fit
}

# Fit statistics without R-squared: the R-squared of a mixed fit under
# weights of 0 is not what these tests are about.
.ZWS_FS <- c("aic", "bic", "nobs")

test_that("glmer and glmmTMB: the refit equals the fit without the rows", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  # Binomial: MASS::bacteria, 220 rows, 50 children, 6 rows of weight 0.
  bac <- MASS::bacteria
  bac$w <- .zws_w(nrow(bac), c(3, 40, 77, 120, 160, 200))
  bacD <- bac[bac$w > 0, ]
  fZ <- .zws_clean_fit(
    lme4::glmer(y ~ week + trt + (1 | ID), bac, binomial, weights = w)
  )
  fD <- .zws_clean_fit(
    lme4::glmer(y ~ week + trt + (1 | ID), bacD, binomial, weights = w)
  )
  # Two Laplace fits (Windows, mean relative gap as expect_equal() reads
  # it): estimates 1.7e-7, inference columns up to 4.2e-6 (p-values).
  .zws_expect_same(
    fZ,
    fD,
    "refit",
    tol = 2e-5,
    tol_inference = 1e-3,
    show_fit_stats = .ZWS_FS
  )
  # The refit by hand: week z-scored on the rows of positive weight. It
  # converges, and the table carries its estimate.
  pos <- bac$w > 0
  # Integer binomial weights: the moments of the trials.
  mw <- .zws_moments(bac$week, bac$w, TRUE)
  bac$week_z <- (bac$week - mw[1L]) / mw[2L]
  r <- .zws_clean_fit(
    lme4::glmer(y ~ week_z + trt + (1 | ID), bac, binomial, weights = w)
  )
  l <- .zws_long(fZ, "refit", show_fit_stats = .ZWS_FS)
  # Two glmer fits: measured 0 apart (Windows).
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "week"],
    lme4::fixef(r)[["week_z"]],
    tolerance = 1e-6
  )
  # Poisson: MASS::epil, 236 rows, 59 patients, 5 rows of weight 0.
  ep <- MASS::epil
  ep$w <- .zws_w(nrow(ep), c(5, 30, 99, 150, 200))
  epD <- ep[ep$w > 0, ]
  f_ep <- y ~ lbase * trt + lage + V4 + (1 | subject)
  # Estimates 9e-10 apart, inference columns up to 5.7e-6 (p-values).
  .zws_expect_same(
    .zws_clean_fit(lme4::glmer(f_ep, ep, poisson, weights = w)),
    .zws_clean_fit(lme4::glmer(f_ep, epD, poisson, weights = w)),
    "refit",
    tol = 2e-5,
    tol_inference = 1e-3,
    show_fit_stats = .ZWS_FS
  )
  skip_if_not_installed("glmmTMB")
  # Two glmmTMB fits, here and below: every column at most 5e-13 apart for
  # the first two models, 4.8e-11 for the estimates and 1.7e-10 for the
  # standard errors of the third (Windows).
  .zws_expect_same(
    .zws_clean_fit(glmmTMB::glmmTMB(
      y ~ week + trt + (1 | ID),
      bac,
      binomial,
      weights = w
    )),
    .zws_clean_fit(glmmTMB::glmmTMB(
      y ~ week + trt + (1 | ID),
      bacD,
      binomial,
      weights = w
    )),
    "refit",
    tol = 1e-6,
    tol_inference = 1e-3,
    show_fit_stats = .ZWS_FS
  )
  .zws_expect_same(
    .zws_clean_fit(glmmTMB::glmmTMB(f_ep, ep, poisson, weights = w)),
    .zws_clean_fit(glmmTMB::glmmTMB(f_ep, epD, poisson, weights = w)),
    "refit",
    tol = 1e-6,
    tol_inference = 1e-3,
    show_fit_stats = .ZWS_FS
  )
  # Gaussian: lme4::sleepstudy, 180 rows, 18 subjects, 4 rows of weight 0;
  # the response is z-scored too.
  ss <- lme4::sleepstudy
  ss$w <- .zws_w(nrow(ss), c(4, 33, 90, 140))
  ssD <- ss[ss$w > 0, ]
  .zws_expect_same(
    .zws_clean_fit(glmmTMB::glmmTMB(
      Reaction ~ Days + (Days | Subject),
      ss,
      weights = w
    )),
    .zws_clean_fit(glmmTMB::glmmTMB(
      Reaction ~ Days + (Days | Subject),
      ssD,
      weights = w
    )),
    "refit",
    tol = 1e-6,
    tol_inference = 1e-3,
    show_fit_stats = .ZWS_FS
  )
})

test_that("a fit without a row of weight 0 reads every row", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, mtcars, weights = rep(2, nrow(mtcars)))
  expect_null(.std_obs_rows(fit))
  expect_null(.std_obs_rows(lm(mpg ~ wt, mtcars)))
  expect_equal(
    .z_on_rows(mtcars$wt)$z,
    as.numeric(scale(mtcars$wt)),
    tolerance = 1e-15
  )
})

# ---- Bayesian fits ---------------------------------------------------------
# No Z = D benchmark here: the autoscaled priors of rstanarm read every
# row, and the draws carry Monte Carlo noise. The benchmark is the scale
# factor itself, b x SD(x) / SD(y) on the rows of positive weight, applied
# to the draws of the same fit. Local only, like every Stan fixture.

# mtcars with weights 1 to 3 and 3 rows of weight 0: 29 observations.
.zws_mtcars <- function() {
  d <- mtcars
  d$w <- .zws_w(nrow(d), c(2, 11, 25))
  d
}

test_that("stanreg: the betas take their SDs on the rows of positive weight", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- .stan_cached_fit(
    "stanreg_zero_weights",
    .STAN_CACHE_PKGS_RSTANARM,
    function() {
      d <- .zws_mtcars()
      rstanarm::stan_glm(
        mpg ~ wt + hp,
        data = d,
        weights = w,
        seed = 17,
        chains = 1,
        iter = 2000,
        refresh = 0
      )
    }
  )
  d <- .zws_mtcars()
  pos <- d$w > 0
  sf <- .stan_beta_scale_factors(fit, c("(Intercept)", "wt", "hp"), "posthoc")
  sdw <- function(x) .zws_sd(x, d$w)
  expect_equal(sf[2:3], c(sdw(d$wt), sdw(d$hp)) / sdw(d$mpg))
  l <- .zws_long(fit, "posthoc")
  draws <- as.matrix(fit)[, "wt"]
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "wt"],
    stats::median(draws * sdw(d$wt) / sdw(d$mpg)),
    tolerance = 1e-8
  )
})

test_that("brmsfit: the betas take their SDs on the rows of positive weight", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("posterior")
  fit <- .stan_cached_fit(
    "brms_zero_weights",
    .STAN_CACHE_PKGS_BRMS,
    function() {
      d <- .zws_mtcars()
      brms::brm(
        am | weights(w) ~ wt + hp,
        data = d,
        family = brms::bernoulli(),
        seed = 17,
        chains = 1,
        iter = 2000,
        refresh = 0,
        silent = 2,
        backend = "rstan"
      )
    }
  )
  d <- .zws_mtcars()
  pos <- d$w > 0
  # A logit link: predictors only (SD(y) is not divided). Bernoulli is
  # not the binomial family: the general rule.
  sf <- .stan_beta_scale_factors(fit, c("(Intercept)", "wt", "hp"), "posthoc")
  expect_equal(sf[2:3], c(.zws_sd(d$wt, d$w), .zws_sd(d$hp, d$w)))
})

test_that("Bayesian grouped fits with weights: the SDs of the weighted trials", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("brms")
  g <- data.frame(
    x = c(1.2, 2.5, 3.1, 4.8, 5.0, 6.3, 7.7, 8.1, 9.4, 10.2),
    s = c(1, 2, 2, 4, 3, 5, 6, 6, 8, 9),
    n = c(10, 9, 8, 10, 7, 9, 10, 8, 10, 10),
    k = c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1)
  )
  g$f <- g$n - g$s
  # The weights weight the likelihood, and multiply the trials of the
  # response.
  sr <- .stan_cached_fit(
    "stanreg_binomial_weights",
    .STAN_CACHE_PKGS_RSTANARM,
    function() {
      rstanarm::stan_glm(
        cbind(s, f) ~ x,
        data = g,
        family = binomial,
        weights = k,
        seed = 17,
        chains = 1,
        iter = 1000,
        refresh = 0
      )
    }
  )
  bf <- .stan_cached_fit(
    "brms_binomial_weights",
    .STAN_CACHE_PKGS_BRMS,
    function() {
      brms::brm(
        s | trials(n) + weights(k) ~ x,
        data = g,
        family = binomial(),
        seed = 17,
        chains = 1,
        iter = 1000,
        refresh = 0,
        silent = 2,
        backend = "rstan"
      )
    }
  )
  for (fit in list(sr, bf)) {
    sf <- .stan_beta_scale_factors(fit, c("(Intercept)", "x"), "posthoc")
    expect_equal(
      unname(sf[2]),
      .zws_sd(g$x, g$k * g$n, trials = TRUE),
      tolerance = 1e-12
    )
  }
})
