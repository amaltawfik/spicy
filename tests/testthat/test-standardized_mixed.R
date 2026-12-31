# ---------------------------------------------------------------------------
# Phase 7c20 tests: standardized = "refit" for mixed-effects fits
#
# The Cohen et al. 2003 / Gelman 2008 gold-standard z-score-then-refit
# approach. Gaussian (lmer / lme / glmmTMB Gaussian) standardizes both
# response and predictors; non-Gaussian (glmer / glmmTMB binomial /
# Poisson) standardizes predictors only (response is bounded /
# integer-valued).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lmer_std <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
}

.fit_glmer_std <- function() {
  skip_if_not_installed("lme4")
  set.seed(1)
  n <- 500
  g <- factor(rep(1:25, length.out = n))
  x <- rnorm(n)
  y <- rbinom(n, 1, plogis(0.5 + 0.8 * x + rnorm(25)[g]))
  lme4::glmer(y ~ x + (1 | g), family = binomial)
}

.fit_glmmTMB_std <- function() {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_lme_std <- function() {
  skip_if_not_installed("nlme")
  nlme::lme(distance ~ age, data = nlme::Orthodont, random = ~ 1 | Subject)
}


# ---- 1. Beta rows injected for each engine ----------------------------

test_that("lmer + standardized='refit' injects beta rows", {
  fit <- .fit_lmer_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  expect_true("beta" %in% fr$coefs$estimate_type)
  # Oracle: spicy's beta rows are the fixed effects of an lmer refit on
  # z-scored data -- reproduce that refit here and pin est + SE. In the
  # random term the covariate is divided by its SD without centring.
  d <- lme4::sleepstudy
  d$Days_sd <- d$Days / sd(d$Days)
  d$Reaction <- as.numeric(scale(d$Reaction))
  d$Days <- as.numeric(scale(d$Days))
  refit <- lme4::lmer(Reaction ~ Days + (Days_sd | Subject), data = d)
  be <- fr$coefs[fr$coefs$estimate_type == "beta", ]
  be <- be[match(names(lme4::fixef(refit)), be$term), ]
  expect_equal(be$estimate, unname(lme4::fixef(refit)), tolerance = 1e-10)
  expect_equal(
    be$std_error,
    unname(sqrt(diag(as.matrix(stats::vcov(refit))))),
    tolerance = 1e-10
  )
})

test_that("glmer + standardized='refit' injects beta rows", {
  fit <- .fit_glmer_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  expect_true("beta" %in% fr$coefs$estimate_type)
  # Oracle: refit glmer with x z-scored (predictor-only scaling; the
  # binary response stays 0/1) and pin the beta row's est + SE to it.
  mf <- stats::model.frame(fit)
  dd <- data.frame(y = mf$y, x = as.numeric(scale(mf$x)), g = mf$g)
  refit <- lme4::glmer(y ~ x + (1 | g), data = dd, family = binomial)
  be_x <- fr$coefs[fr$coefs$estimate_type == "beta" & fr$coefs$term == "x", ]
  expect_equal(be_x$estimate, lme4::fixef(refit)[["x"]], tolerance = 1e-10)
  expect_equal(
    be_x$std_error,
    sqrt(diag(as.matrix(stats::vcov(refit))))[["x"]],
    tolerance = 1e-10
  )
})

test_that("glmmTMB + standardized='refit' injects beta rows", {
  fit <- .fit_glmmTMB_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  expect_true("beta" %in% fr$coefs$estimate_type)
  # Oracle: reproduce the z-scored glmmTMB refit and pin est + SE.
  d <- lme4::sleepstudy
  d$Reaction <- as.numeric(scale(d$Reaction))
  d$Days <- as.numeric(scale(d$Days))
  refit <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = d)
  be_days <- fr$coefs[
    fr$coefs$estimate_type == "beta" &
      fr$coefs$term == "Days",
  ]
  expect_equal(
    be_days$estimate,
    glmmTMB::fixef(refit)$cond[["Days"]],
    tolerance = 1e-10
  )
  expect_equal(
    be_days$std_error,
    sqrt(diag(as.matrix(stats::vcov(refit)$cond)))[["Days"]],
    tolerance = 1e-10
  )
})

test_that("lme + standardized='refit' injects beta rows", {
  fit <- .fit_lme_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  expect_true("beta" %in% fr$coefs$estimate_type)
  # Oracle: reproduce the z-scored lme refit (all numeric columns of
  # getData() are scaled, factors untouched) and pin est + SE.
  d <- nlme::Orthodont
  d$distance <- as.numeric(scale(d$distance))
  d$age <- as.numeric(scale(d$age))
  refit <- nlme::lme(distance ~ age, data = d, random = ~ 1 | Subject)
  be_age <- fr$coefs[
    fr$coefs$estimate_type == "beta" &
      fr$coefs$term == "age",
  ]
  expect_equal(be_age$estimate, nlme::fixef(refit)[["age"]], tolerance = 1e-10)
  expect_equal(
    be_age$std_error,
    sqrt(diag(as.matrix(stats::vcov(refit))))[["age"]],
    tolerance = 1e-10
  )
})


# ---- 2. Beta formula: Gaussian -> beta = B * sd(X) / sd(Y) ----------

test_that("lmer Gaussian: beta_Days = B_Days * sd(Days) / sd(Reaction)", {
  fit <- .fit_lmer_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  b_days <- fr$coefs$estimate[
    fr$coefs$estimate_type == "B" &
      fr$coefs$term == "Days"
  ]
  beta_days <- fr$coefs$estimate[
    fr$coefs$estimate_type == "beta" &
      fr$coefs$term == "Days"
  ]
  d <- lme4::sleepstudy
  expected_beta <- b_days * stats::sd(d$Days) / stats::sd(d$Reaction)
  # REML estimates are exactly equivariant under the z-scoring, so the
  # refit reproduces the sd-ratio formula up to optimizer tolerance
  # (observed agreement ~2e-15 relative; 1e-8 leaves optimizer slack).
  expect_equal(beta_days, expected_beta, tolerance = 1e-8)
})


# ---- 3. Non-Gaussian: response NOT standardized -----------------------

test_that("glmer binomial: response y stays 0/1 (predictor-only scaling)", {
  fit <- .fit_glmer_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = "refit"
  )
  beta_x <- fr$coefs$estimate[
    fr$coefs$estimate_type == "beta" &
      fr$coefs$term == "x"
  ]
  b_x <- fr$coefs$estimate[
    fr$coefs$estimate_type == "B" &
      fr$coefs$term == "x"
  ]
  # Predictor scaling only: beta = B * sd(x)  (sd of x ~ 1 here since
  # rnorm), so beta is approximately B. The key check is that beta is
  # finite (and not multiplied by 1/sd(y) which would crash binomial).
  expect_true(is.finite(beta_x))
  expect_true(is.finite(b_x))
  # B is the original fit's fixed effect, untouched.
  expect_equal(b_x, lme4::fixef(fit)[["x"]], tolerance = 1e-12)
  # Latent-scale oracle: scaling x reparametrizes the logistic linear
  # predictor exactly, so beta = B * sd(x). The identity only holds up
  # to glmer's joint (theta, beta) optimizer tolerance across the two
  # parametrizations (observed rel. diff ~4e-6), hence 1e-4 -- still
  # tight enough to catch a spurious 1/sd(y) factor (~2x here). The
  # exact-refit oracle below pins spicy's actual computation at 1e-10.
  mf <- stats::model.frame(fit)
  expect_equal(beta_x, b_x * stats::sd(mf$x), tolerance = 1e-4)
  dd <- data.frame(y = mf$y, x = as.numeric(scale(mf$x)), g = mf$g)
  refit <- lme4::glmer(y ~ x + (1 | g), data = dd, family = binomial)
  expect_equal(beta_x, lme4::fixef(refit)[["x"]], tolerance = 1e-10)
})


# ---- 4. No-op when standardized = 'none' --------------------------

test_that("standardized = 'none' does NOT inject beta rows", {
  fit <- .fit_lmer_std()
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b"),
    standardized = "none"
  )
  expect_false("beta" %in% fr$coefs$estimate_type)
  # ... and the B rows are the original fit's fixed effects, untouched.
  b_days <- fr$coefs$estimate[
    fr$coefs$estimate_type == "B" &
      fr$coefs$term == "Days"
  ]
  expect_equal(b_days, lme4::fixef(fit)[["Days"]], tolerance = 1e-12)
})


# ---- 5. End-to-end rendering: beta column populated -------------------

test_that("table_regression(lmer, standardized='refit') prints beta column", {
  fit <- .fit_lmer_std()
  out <- capture.output(print(
    table_regression(fit, standardized = "refit")
  ))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "β", fixed = TRUE)
  # Both B and beta have decimal numbers on the same row.
  expect_true(grepl("Days", combined, fixed = TRUE))
  # Pin the printed Days row: B = fixef of the original fit, beta = the
  # sd-ratio oracle, both at the table's 2-decimal formatting.
  d <- lme4::sleepstudy
  b_str <- sprintf("%.2f", lme4::fixef(fit)[["Days"]])
  beta_str <- sprintf(
    "%.2f",
    lme4::fixef(fit)[["Days"]] *
      stats::sd(d$Days) /
      stats::sd(d$Reaction)
  )
  days_line <- out[grepl("^ Days ", out)]
  expect_length(days_line, 1L)
  expect_match(days_line, b_str, fixed = TRUE)
  expect_match(days_line, beta_str, fixed = TRUE)
})

test_that("table_regression(glmer, standardized='refit') prints beta column", {
  fit <- .fit_glmer_std()
  out <- capture.output(print(
    table_regression(fit, standardized = "refit")
  ))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "β", fixed = TRUE)
  # Pin the printed x row: B from the original fit, beta from the
  # latent-scale oracle beta = B * sd(x), at 2-decimal formatting.
  mf <- stats::model.frame(fit)
  b_str <- sprintf("%.2f", lme4::fixef(fit)[["x"]])
  beta_str <- sprintf("%.2f", lme4::fixef(fit)[["x"]] * stats::sd(mf$x))
  x_line <- out[grepl("^ x ", out)]
  expect_length(x_line, 1L)
  expect_match(x_line, b_str, fixed = TRUE)
  expect_match(x_line, beta_str, fixed = TRUE)
})


# ---- 6. Fallback warning for non-refit methods ----------------------

test_that("standardized = 'posthoc' on mixed warns + falls back to refit", {
  fit <- .fit_lmer_std()
  expect_warning(
    fr <- as_regression_frame(
      fit,
      model_id = "M1",
      show_columns = c("b", "beta"),
      standardized = "posthoc"
    ),
    "falling back to \"refit\"",
    fixed = TRUE
  )
  expect_true("beta" %in% fr$coefs$estimate_type)
  # The fallback states what refit does, without praising it.
  w <- tryCatch(
    as_regression_frame(
      fit,
      show_columns = c("b", "beta"),
      standardized = "basic"
    ),
    spicy_fallback = function(w) w
  )
  expect_match(conditionMessage(w), "sd(Y) decomposition", fixed = TRUE)
  expect_no_match(conditionMessage(w), "gold standard", fixed = TRUE)
})

test_that("standardized = 'pseudo' on an lm: the hint does not praise refit", {
  err <- expect_error(
    table_regression(lm(mpg ~ wt, mtcars), standardized = "pseudo"),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "z-scored data", fixed = TRUE)
  expect_no_match(conditionMessage(err), "gold standard", fixed = TRUE)
})

test_that("M1: beta rows inherit the B rows' Satterthwaite reference (lmerTest)", {
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  fr <- as_regression_frame(
    fit,
    standardized = "refit",
    show_columns = c("b", "beta", "p")
  )
  cf <- fr$coefs
  b <- cf[cf$term == "Days" & cf$estimate_type == "B", ]
  be <- cf[cf$term == "Days" & cf$estimate_type == "beta", ]
  # Was: beta carried Wald z (df = Inf) next to B's Satterthwaite t --
  # same statistic, different p in the same table.
  expect_identical(be$test_type, "t")
  expect_equal(be$df, b$df, tolerance = 1e-6)
  expect_equal(be$p_value, b$p_value, tolerance = 1e-6)
  # CI rebuilt from the t critical value
  crit <- qt(0.975, df = be$df)
  expect_equal(
    be$ci_lower,
    be$estimate - crit * be$std_error,
    tolerance = 1e-10
  )
})


# ---- Models that hold values in the units of their data -------------------
#
# A parameter held by `map`, a prior, a covariance given to equalto() and the
# `sigma` of lmeControl() are in the units of the data. The same call on
# z-scored data would hold them in other units, those of another model. The
# oracle is the fit on z-scored data with the held values converted.

held_std_data <- function() {
  set.seed(21)
  d <- data.frame(
    x = rnorm(160, 50, 5),
    z = rnorm(160, 0, 0.2),
    k = factor(rep(c("a", "b"), 80)),
    g = factor(rep(1:16, each = 10))
  )
  d$y <- 10 +
    0.3 * d$x +
    2 * d$z +
    (d$k == "b") +
    rnorm(16, 0, 2)[d$g] +
    rnorm(160, 0, 3)
  d$count <- rpois(
    160,
    exp(0.02 * d$x + 0.5 * d$z + rnorm(16, 0, 0.3)[d$g])
  )
  d
}

z_scored <- function(d) {
  for (v in c("x", "z", "y")) {
    d[[v]] <- as.numeric(scale(d[[v]]))
  }
  d
}

# The standardized coefficients of `fit` against `b` and `se`.
expect_std_coefs <- function(fit, b, se) {
  out <- withCallingHandlers(
    table_regression(
      fit,
      standardized = "refit",
      show_columns = c("b", "beta"),
      output = "long"
    ),
    # The caveat on a standardized interaction, tested elsewhere.
    spicy_caveat = function(w) {
      if (grepl("non-additive terms", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  out <- out[out$estimate_type == "beta", ]
  expect_identical(out$term, names(b))
  expect_equal(out$estimate, unname(b), tolerance = 1e-3)
  expect_equal(out$std.error, unname(se), tolerance = 1e-3)
}

expect_glmmTMB_twin <- function(fit, twin) {
  expect_std_coefs(
    fit,
    glmmTMB::fixef(twin)$cond,
    sqrt(diag(vcov(twin)$cond))
  )
}

test_that("glmmTMB: standardized coefficients beside a held value", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- held_std_data()
  s <- z_scored(d)
  # The coefficient of `z` held at 2.
  held_coef <- function(d, value) {
    glmmTMB::glmmTMB(
      y ~ x * k + z + (1 | g),
      d,
      map = list(beta = factor(c(1, 2, 3, NA, 4))),
      start = list(beta = c(0, 0, 0, value, 0))
    )
  }
  expect_glmmTMB_twin(held_coef(d, 2), held_coef(s, 2 * sd(d$z) / sd(d$y)))

  # The SD of `g` held at 2.
  held_sd <- function(d, value) {
    glmmTMB::glmmTMB(
      y ~ x * k + (1 | g),
      d,
      map = list(theta = factor(NA)),
      start = list(theta = log(value))
    )
  }
  expect_glmmTMB_twin(held_sd(d, 2), held_sd(s, 2 / sd(d$y)))

  # A prior on the coefficient of `x`.
  with_prior <- function(d, value) {
    glmmTMB::glmmTMB(
      y ~ x + k + (1 | g),
      d,
      priors = data.frame(
        prior = sprintf("normal(0, %s)", value),
        class = "fixef",
        coef = "x"
      )
    )
  }
  expect_glmmTMB_twin(
    with_prior(d, 0.05),
    with_prior(s, 0.05 * sd(d$x) / sd(d$y))
  )

  # Every coefficient free in `map`: the model without it.
  expect_glmmTMB_twin(
    glmmTMB::glmmTMB(
      y ~ x * k + z + (1 | g),
      d,
      map = list(beta = factor(1:5))
    ),
    glmmTMB::glmmTMB(y ~ x * k + z + (1 | g), s)
  )
})

test_that("glmmTMB: standardized coefficients under known variances", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.14")
  d <- held_std_data()[1:40, ]
  d$obs <- factor(1:40)
  d$one <- factor(1)
  known <- function(d, value) {
    V <- diag(value, 40)
    dimnames(V) <- list(levels(d$obs), levels(d$obs))
    glmmTMB::glmmTMB(
      y ~ x + z + (1 | g) + equalto(0 + obs | one, V),
      d,
      dispformula = ~0
    )
  }
  expect_glmmTMB_twin(known(d, 9), known(z_scored(d), 9 / var(d$y)))
})

test_that("glmmTMB: a held coefficient of a count model is per SD", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- held_std_data()
  held <- function(d, value) {
    glmmTMB::glmmTMB(
      count ~ x + z + (1 | g),
      d,
      family = poisson(),
      map = list(beta = factor(c(1, NA, 2))),
      start = list(beta = c(0, value, 0))
    )
  }
  expect_glmmTMB_twin(held(d, 0.02), held(z_scored(d), 0.02 * sd(d$x)))
})

test_that("glmmTMB: cluster-robust standardized coefficients, a held SD", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    y ~ x + k + (1 | g),
    held_std_data(),
    map = list(theta = factor(NA)),
    start = list(theta = log(2))
  )
  z <- function(...) {
    out <- table_regression(
      fit,
      standardized = "refit",
      show_columns = c("b", "beta"),
      output = "long",
      ...
    )
    z <- out$estimate / out$std.error
    lapply(c("B", "beta"), function(type) {
      z[out$estimate_type == type & out$term %in% c("x", "kb")]
    })
  }
  robust <- z(vcov = "CR0", cluster = "g")
  expect_length(robust[[1L]], 2L)
  expect_equal(robust[[2L]], robust[[1L]], tolerance = 1e-10)
  expect_gt(max(abs(robust[[2L]] / z()[[2L]] - 1)), 0.01)
})

test_that("lme: standardized coefficients under a known sigma", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- held_std_data()
  known <- function(d, value) {
    nlme::lme(
      y ~ x * k + z,
      d,
      random = ~ 1 | g,
      control = nlme::lmeControl(sigma = value)
    )
  }
  twin <- known(z_scored(d), 1 / sd(d$y))
  expect_std_coefs(known(d, 1), nlme::fixef(twin), sqrt(diag(vcov(twin))))
})

test_that("a held value and a model that centring changes: no standardization", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- held_std_data()
  std <- function(formula) {
    fit <- glmmTMB::glmmTMB(
      formula,
      d,
      map = list(theta = factor(NA)),
      start = list(theta = log(2))
    )
    table_regression(
      fit,
      standardized = "refit",
      show_columns = c("b", "beta"),
      output = "long"
    )
  }
  expect_warning(
    out <- std(y ~ 0 + x + (1 | g)),
    "centring its variables makes it another model",
    class = "spicy_fallback"
  )
  expect_identical(out$term[out$estimate_type == "B"], "x")
  expect_false("beta" %in% out$estimate_type)
  # A transformation in the formula is declined as without a held value.
  expect_warning(std(y ~ log(x) + (1 | g)), "log", class = "spicy_fallback")
})

test_that("a held value and a function of a variable beside it: the same model, or no standardization", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- held_std_data()
  # The coefficient of the function, held at `value`.
  held <- function(term, value) {
    glmmTMB::glmmTMB(
      reformulate(c("x", term, "(1 | g)"), "count"),
      d,
      family = poisson(),
      map = list(beta = factor(c(1, 2, NA))),
      start = list(beta = c(0, 0, value))
    )
  }
  # Another function of the z-score, which has no logarithm and no square root
  # below the mean.
  for (term in c("log(x)", "sqrt(x)", "log1p(x)", "I(1/x)")) {
    expect_warning(
      out <- table_regression(
        held(term, 0.01),
        standardized = "refit",
        show_columns = c("b", "beta"),
        output = "long"
      ),
      "cannot be re-evaluated on z-scored data",
      class = "spicy_fallback"
    )
    b <- out$term[out$estimate_type == "B"]
    expect_identical(b, c("(Intercept)", "x", term))
    expect_false("beta" %in% out$estimate_type)
  }
  # The square of `x` is a square of its z-score: x = m + s z.
  fit <- held("I(x^2)", 0.001)
  m <- mean(d$x)
  s <- sd(d$x)
  A <- rbind(c(1, m, m^2), c(0, s, 2 * m * s), c(0, 0, s^2))
  V <- vcov(fit)$cond
  V[is.na(V)] <- 0
  b <- glmmTMB::fixef(fit)$cond
  expect_std_coefs(
    fit,
    setNames(drop(A %*% b), names(b)),
    c(sqrt(diag(A %*% V %*% t(A)))[1:2], NA)
  )
})
