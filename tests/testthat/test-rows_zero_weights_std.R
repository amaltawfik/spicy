# ---------------------------------------------------------------------------
# Rows of prior weight 0: standardized coefficients.
#
# A row of weight 0 stays in the model frame without being an observation.
# The SDs of every standardization method are taken on the other rows, so
# the beta rows of the fit with zero weights are those of the same model
# refitted without them (`d[d$w > 0, ]`), every numeric column. The SDs
# stay unweighted, as before. lmer is not held to this: lme4 counts a row
# of weight 0 in its estimates. Decision record:
# dev/decisions/2026-12-17-lignes-poids-nuls-standardisation.md.
# ---------------------------------------------------------------------------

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

# Every numeric column of the two long tables, for each method.
.zws_expect_same <- function(fZ, fD, methods, tol = 1e-8, ...) {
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
      expect_equal(a[[col]], b[[col]], tolerance = tol, info = paste(m, col))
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
  # By hand on the 181 rows (0.084171936 and 0.194899393); the same
  # formula on the 189 rows gave 0.087142675 and 0.191296634 before.
  expect_equal(
    beta$estimate[beta$term == "age"],
    b[["age"]] * sd(dD$age) / sd(dD$bwt),
    tolerance = 1e-10
  )
  expect_equal(
    beta$estimate[beta$term == "lwt"],
    b[["lwt"]] * sd(dD$lwt) / sd(dD$bwt),
    tolerance = 1e-10
  )
  expect_equal(
    beta$estimate[beta$term == "lwt"],
    0.194899393,
    tolerance = 1e-8
  )
  # The refit by hand: z-scores on the 181 rows, the same weights.
  sc <- function(x) as.numeric(scale(x))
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
  # Menard: b x SD(x) / sqrt(var(eta) + pi^2 / 3), every SD on the 181 rows.
  expected <- coef(fZ)[["lwt"]] * sd(d$lwt[pos]) / sqrt(var(eta) + pi^2 / 3)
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
  # The two Laplace fits agree to 5e-6 (the tolerance of the optimizer).
  .zws_expect_same(fZ, fD, "refit", tol = 2e-5, show_fit_stats = .ZWS_FS)
  # The refit by hand: week z-scored on the rows of positive weight. It
  # converges, and the table carries its estimate.
  pos <- bac$w > 0
  bac$week_z <- (bac$week - mean(bac$week[pos])) / sd(bac$week[pos])
  r <- .zws_clean_fit(
    lme4::glmer(y ~ week_z + trt + (1 | ID), bac, binomial, weights = w)
  )
  l <- .zws_long(fZ, "refit", show_fit_stats = .ZWS_FS)
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "week"],
    lme4::fixef(r)[["week_z"]],
    tolerance = 1e-8
  )
  # Poisson: MASS::epil, 236 rows, 59 patients, 5 rows of weight 0.
  ep <- MASS::epil
  ep$w <- .zws_w(nrow(ep), c(5, 30, 99, 150, 200))
  epD <- ep[ep$w > 0, ]
  f_ep <- y ~ lbase * trt + lage + V4 + (1 | subject)
  .zws_expect_same(
    .zws_clean_fit(lme4::glmer(f_ep, ep, poisson, weights = w)),
    .zws_clean_fit(lme4::glmer(f_ep, epD, poisson, weights = w)),
    "refit",
    tol = 2e-5,
    show_fit_stats = .ZWS_FS
  )
  skip_if_not_installed("glmmTMB")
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
    tol = 1e-8,
    show_fit_stats = .ZWS_FS
  )
  .zws_expect_same(
    .zws_clean_fit(glmmTMB::glmmTMB(f_ep, ep, poisson, weights = w)),
    .zws_clean_fit(glmmTMB::glmmTMB(f_ep, epD, poisson, weights = w)),
    "refit",
    tol = 1e-8,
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
    tol = 1e-8,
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
  expect_equal(sf[2:3], c(sd(d$wt[pos]), sd(d$hp[pos])) / sd(d$mpg[pos]))
  l <- .zws_long(fit, "posthoc")
  draws <- as.matrix(fit)[, "wt"]
  expect_equal(
    l$estimate[l$estimate_type == "beta" & l$term == "wt"],
    stats::median(draws * sd(d$wt[pos]) / sd(d$mpg[pos])),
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
  # A logit link: predictors only (SD(y) is not divided).
  sf <- .stan_beta_scale_factors(fit, c("(Intercept)", "wt", "hp"), "posthoc")
  expect_equal(sf[2:3], c(sd(d$wt[pos]), sd(d$hp[pos])))
})
