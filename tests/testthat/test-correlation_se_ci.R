# ---------------------------------------------------------------------------
# Wald SE + 95% CI for the random-effect correlation rows (rho) of the
# random-effects panel. The CI of every engine is the Wald interval on
# atanh(rho). The SE comes from the Hessian of the deviance in (SD,
# correlation) for lme4 (lmer / glmer) and from the parameters of the fit for
# glmmTMB and nlme::lme. The oracles: another engine on the same model,
# numerical derivatives, nlme::intervals().
#
# Matches Stata `mixed` / SAS `PROC MIXED` panels which report
# `corr(_cons, slope) Subject | SE | 95% CI`.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lmer_slope_corr <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
}

.fit_glmer_slope_corr <- function() {
  skip_if_not_installed("lme4")
  set.seed(42)
  n <- 1000
  g <- factor(rep(1:30, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(30)
  b1 <- rnorm(30, 0, 0.5)
  y <- rbinom(n, 1, plogis(0.5 + b0[g] + (0.8 + b1[g]) * x))
  lme4::glmer(y ~ x + (x | g), family = binomial)
}

.fit_glmmTMB_slope_corr <- function() {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
}

.fit_lme_slope_corr <- function() {
  skip_if_not_installed("nlme")
  nlme::lme(distance ~ age, data = nlme::Orthodont, random = ~ age | Subject)
}


# ---- 1. lmer: correlation row has finite SE + CI ------------------------

# SE of a two-term glmmTMB correlation: theta = rho / sqrt(1 - rho^2), so
# SE(rho) = SE(theta) (1 + theta^2)^(-3/2) (see test 4 below).
.tmb_rho_se <- function(tm) {
  sdr <- summary(tm$sdr, "fixed")
  th <- sdr[rownames(sdr) == "theta", , drop = FALSE]
  unname(th[3L, "Std. Error"] * (1 + th[3L, "Estimate"]^2)^(-3 / 2))
}

test_that("lmer (Days | Subject): rho row has the Wald SE + CI of glmmTMB", {
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("glmmTMB")
  fit <- .fit_lmer_slope_corr()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  rho_rows <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(nrow(rho_rows), 1L)
  expect_true(is.finite(rho_rows$std_error))
  expect_identical(rho_rows$ci_method, "wald")

  # Oracle: glmmTMB on the same REML model. Both SEs are the observed
  # information; the residual drift comes from the two optima.
  tm <- glmmTMB::glmmTMB(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy,
    REML = TRUE
  )
  g_vc <- lme4::VarCorr(fit)[["Subject"]]
  rho_est <- attr(g_vc, "correlation")[1L, 2L]
  expect_equal(rho_rows$corr, rho_est, tolerance = 1e-12)
  expect_equal(rho_rows$std_error, .tmb_rho_se(tm), tolerance = 1e-4)
  # CI: Wald on atanh(rho), back-transformed.
  z <- qnorm(0.975)
  half <- z * rho_rows$std_error / (1 - rho_est^2)
  expect_equal(
    rho_rows$ci_lower,
    tanh(atanh(rho_est) - half),
    tolerance = 1e-12
  )
  expect_equal(
    rho_rows$ci_upper,
    tanh(atanh(rho_est) + half),
    tolerance = 1e-12
  )
})

test_that("lmer rho CI stays inside (-1, 1)", {
  skip_if_not_installed("numDeriv")
  fit <- .fit_lmer_slope_corr()
  fr <- as_regression_frame(fit, model_id = "M1")
  rho <- fr$info$random_effects$variance_components
  rho <- rho[rho$is_correlation %in% TRUE, ]
  expect_gt(rho$ci_lower, -1)
  expect_lt(rho$ci_upper, 1)
})


# ---- 2. lmer SE pinned to the value lmer, lme and glmmTMB share ---------

test_that("lmer rho SE is 0.3250 on sleepstudy (REML)", {
  skip_if_not_installed("numDeriv")
  fit <- .fit_lmer_slope_corr()
  fr <- as_regression_frame(fit, model_id = "M1")
  rho_row <- fr$info$random_effects$variance_components
  rho_row <- rho_row[rho_row$is_correlation %in% TRUE, ]
  # glmmTMB 0.325024, lme with .relStep = 1e-4 0.325098 (decision
  # 2026-11-19-re-se-delta.md); the Hessian of lme4's deviance 0.325025.
  expect_equal(rho_row$std_error, 0.3250, tolerance = 1e-4)
})


# ---- 2b. THREE-term random block: column-major positions ----------------
# Regression guard for the Phase 7c25 fix. lme4's theta, and the
# parameter vector of the Hessian, lay each random block out COLUMN-MAJOR
# (lower triangle, column by column). Row-major positions coincide with
# column-major only for n <= 2, so a 3-term random block (n = 3) would
# pull SEs from the wrong cells. Cross-validate every SD row and every
# correlation row against glmmTMB, whose correlations are mapped by
# glmmTMB::get_cor().

test_that("lmer 3-term random block: SD + correlation SE are correct (column-major)", {
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("glmmTMB")
  set.seed(123)
  n <- 600
  g <- factor(rep(1:30, length.out = n))
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  b0 <- rnorm(30, 0, 2)
  b1 <- rnorm(30, 0, 1.5)
  b2 <- rnorm(30, 0, 1)
  y <- 1 + 0.5 * x1 - 0.3 * x2 + b0[g] + b1[g] * x1 + b2[g] * x2 + rnorm(n)
  fit <- lme4::lmer(
    y ~ x1 + x2 + (1 + x1 + x2 | g),
    control = lme4::lmerControl(check.conv.singular = "ignore")
  )
  skip_if(lme4::isSingular(fit), "fit was singular this round")
  # glmmTMB() warns "use of the 'data' argument is recommended": the
  # variables are local on purpose, the same ones lmer() reads.
  tm <- suppressWarnings(
    glmmTMB::glmmTMB(y ~ x1 + x2 + (1 + x1 + x2 | g), REML = TRUE)
  )

  # glmmTMB: theta = (log SD x 3, correlation parameters x 3); delta
  # method to (SD, correlation) in lower-triangle column-major order:
  # sd1, cor21, cor31, sd2, cor32, sd3.
  est <- tm$sdr$par.fixed
  it <- which(names(est) == "theta")
  h <- function(th) {
    m <- glmmTMB::get_cor(th[4:6], return_val = "mat")
    diag(m) <- exp(th[1:3])
    m[lower.tri(m, diag = TRUE)]
  }
  J <- numDeriv::jacobian(h, est[it])
  se_tmb <- sqrt(diag(J %*% tm$sdr$cov.fixed[it, it] %*% t(J)))

  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  sd_rows <- vc[!(vc$is_correlation %in% TRUE) & vc$group == "g", ]
  expect_identical(sd_rows$term, c("(Intercept)", "x1", "x2"))
  expect_equal(
    sd_rows$std_error / (2 * sqrt(sd_rows$variance)),
    se_tmb[c(1L, 4L, 6L)],
    tolerance = 1e-3
  )
  corr <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(
    corr$term,
    c("(Intercept), x1", "(Intercept), x2", "x1, x2")
  )
  expect_equal(corr$std_error, se_tmb[c(2L, 3L, 5L)], tolerance = 1e-3)
})

# Random effects whose names hold a comma, `poly(x, 2)1` or a level "Bern,
# city", beside the same columns under plain names.
.comma_data <- function() {
  d <- data.frame(
    cl = factor(rep(1:8, each = 75L)),
    id = factor(rep(1:40, each = 15L)),
    w = c("a", "b", "b")
  )
  k <- nrow(d)
  withr::with_seed(45, {
    d$x <- stats::rnorm(k)
    u <- matrix(stats::rnorm(160L), 40L)[d$id, ]
    d$y <- u[, 1L] + u[, 2L] * d$x + u[, 3L] * d$x^2 + stats::rnorm(k)
    d$v <- 1 + u[cbind(seq_len(k), 1L + (d$w == "b"))]
    d$z <- d$v + 2 * stats::rnorm(8L)[d$cl] + stats::rnorm(k)
    d$b <- stats::rbinom(k, 1L, stats::plogis(d$v))
  })
  d$town <- factor(d$w, labels = c("Bern, city", "Bern, land"))
  d$w <- factor(d$w, labels = c("city", "land"))
  d[c("p1", "p2")] <- stats::poly(d$x, 2)
  d
}

# The numbers of the rows of the random effects, and the pairs.
.re_rows <- function(fit) {
  frame <- as_regression_frame(fit, model_id = "M1")
  frame$info$random_effects$variance_components
}
.RE_NUMBERS <- c("sd", "corr", "std_error", "ci_lower", "ci_upper")

test_that("lme4: a correlation has its SE + CI whatever the names", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  # 0.14.1 cut the pair at every ", " and left the SE and CI empty.
  d <- .comma_data()
  rho <- function(rows) rows[rows$is_correlation, ]

  # The columns of poly() are small, and lme4 warns of their gradient.
  control <- lme4::lmerControl(calc.derivs = FALSE)
  own <- .re_rows(lme4::lmer(y ~ x + (poly(x, 2) | id), d, control = control))
  expect_identical(
    rho(own)$term,
    c(
      "(Intercept), poly(x, 2)1",
      "(Intercept), poly(x, 2)2",
      "poly(x, 2)1, poly(x, 2)2"
    )
  )
  expect_false(anyNA(rho(own)$std_error))
  plain <- .re_rows(lme4::lmer(y ~ x + (p1 + p2 | id), d, control = control))
  expect_equal(own[.RE_NUMBERS], plain[.RE_NUMBERS], tolerance = 1e-6)

  # A second block of random effects.
  own <- .re_rows(lme4::lmer(z ~ x + (0 + town | id) + (1 | cl), d))
  plain <- .re_rows(lme4::lmer(z ~ x + (0 + w | id) + (1 | cl), d))
  expect_identical(rho(own)$term, "townBern, city, townBern, land")
  expect_false(anyNA(own$std_error))
  expect_equal(own[.RE_NUMBERS], plain[.RE_NUMBERS], tolerance = 1e-6)

  own <- .re_rows(lme4::glmer(b ~ x + (0 + town | id), d, binomial))
  plain <- .re_rows(lme4::glmer(b ~ x + (0 + w | id), d, binomial))
  expect_false(anyNA(rho(own)$std_error))
  expect_equal(own[.RE_NUMBERS], plain[.RE_NUMBERS], tolerance = 1e-6)
})

test_that("nlme: a correlation has its SE + CI whatever the names", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- .comma_data()
  rho <- function(rows) rows[rows$is_correlation, ]
  control <- nlme::lmeControl(opt = "optim")
  fit <- function(fixed, random) {
    nlme::lme(fixed, d, random, control = control)
  }

  own <- fit(y ~ x, list(id = ~ poly(x, 2)))
  plain <- fit(y ~ x, list(id = ~ p1 + p2))
  expect_identical(
    rho(.re_rows(own))$term,
    c(
      "(Intercept), poly(x, 2)1",
      "(Intercept), poly(x, 2)2",
      "poly(x, 2)1, poly(x, 2)2"
    )
  )
  # The interval is that of nlme, row by row.
  ci <- nlme::intervals(own, which = "var-cov")$reStruct$id
  ci <- ci[startsWith(rownames(ci), "cor("), ]
  expect_identical(nrow(ci), 3L)
  expect_equal(
    as.matrix(rho(.re_rows(own))[c("ci_lower", "corr", "ci_upper")]),
    as.matrix(ci),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    .re_rows(own)[.RE_NUMBERS],
    .re_rows(plain)[.RE_NUMBERS],
    tolerance = 1e-6
  )

  # A level of a factor, alone, in the inner level of a nested fit, and with
  # one correlation for all the pairs.
  cases <- list(
    list(id = ~ 0 + town),
    list(cl = ~1, id = ~ 0 + town),
    list(id = nlme::pdCompSymm(~ 0 + town))
  )
  for (random in cases) {
    own <- .re_rows(fit(z ~ x, random))
    random$id <- if (inherits(random$id, "pdMat")) {
      nlme::pdCompSymm(~ 0 + w)
    } else {
      ~ 0 + w
    }
    plain <- .re_rows(fit(z ~ x, random))
    expect_identical(rho(own)$term, "townBern, city, townBern, land")
    expect_false(is.na(rho(own)$std_error))
    expect_equal(own[.RE_NUMBERS], plain[.RE_NUMBERS], tolerance = 1e-6)
  }
})


# ---- 3. glmer: rho row has finite SE + CI (no residual -> same path) ----

test_that("glmer (binomial logit) (x | g): rho row has finite Wald SE + CI", {
  skip_if_not_installed("numDeriv")
  fit <- .fit_glmer_slope_corr()
  skip_if(lme4::isSingular(fit), "skip when glmer fit is singular")
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  rho_rows <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(nrow(rho_rows), 1L)
  expect_true(is.finite(rho_rows$std_error))
  expect_true(is.finite(rho_rows$ci_lower))
  expect_true(is.finite(rho_rows$ci_upper))
  expect_identical(rho_rows$ci_method, "wald")

  # Oracle: glmmTMB on the same model (the glmer deviance has no
  # residual, the (x | g) block is the whole parameter vector).
  skip_if_not_installed("glmmTMB")
  set.seed(42)
  n <- 1000
  g <- factor(rep(1:30, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(30)
  b1 <- rnorm(30, 0, 0.5)
  y <- rbinom(n, 1, plogis(0.5 + b0[g] + (0.8 + b1[g]) * x))
  # glmmTMB() warns "use of the 'data' argument is recommended": the
  # variables are local on purpose.
  tm <- suppressWarnings(glmmTMB::glmmTMB(y ~ x + (x | g), family = binomial))
  rho_est <- attr(lme4::VarCorr(fit)[["g"]], "correlation")[1L, 2L]
  expect_equal(rho_rows$corr, rho_est, tolerance = 1e-12)
  expect_equal(rho_rows$std_error, .tmb_rho_se(tm), tolerance = 5e-4)
  z <- qnorm(0.975)
  half <- z * rho_rows$std_error / (1 - rho_est^2)
  expect_equal(
    rho_rows$ci_lower,
    tanh(atanh(rho_est) - half),
    tolerance = 1e-12
  )
  expect_equal(
    rho_rows$ci_upper,
    tanh(atanh(rho_est) + half),
    tolerance = 1e-12
  )
})


# ---- 4. Engine parity: glmmTMB and lme still populate rho SE/CI --------

test_that("glmmTMB (Days | Subject): rho row has finite SE + CI", {
  fit <- .fit_glmmTMB_slope_corr()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  rho_rows <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(nrow(rho_rows), 1L)
  expect_true(all(is.finite(rho_rows$std_error)))

  # The SE is the delta-method one from the scale glmmTMB estimates the
  # correlation of two terms on, theta = rho / sqrt(1 - rho^2): SE(theta) of
  # its sdreport times d rho / d theta.
  sdr <- summary(fit$sdr, "fixed")
  th <- sdr[rownames(sdr) == "theta", , drop = FALSE]
  expect_identical(nrow(th), 3L)
  theta <- th[3L, "Estimate"]
  expect_equal(theta / sqrt(1 + theta^2), rho_rows$corr, tolerance = 1e-8)
  expect_equal(
    rho_rows$std_error,
    unname(th[3L, "Std. Error"] * (1 + theta^2)^(-3 / 2)),
    tolerance = 1e-10
  )
  # The CI is on atanh(rho).
  half <- qnorm(0.975) * rho_rows$std_error / (1 - rho_rows$corr^2)
  expect_equal(
    c(rho_rows$ci_lower, rho_rows$ci_upper),
    tanh(atanh(rho_rows$corr) + c(-half, half)),
    tolerance = 1e-10
  )
  # Not the half-width of the interval, which is skewed on rho.
  half_width <- (rho_rows$ci_upper - rho_rows$ci_lower) / (2 * qnorm(0.975))
  expect_gt(abs(rho_rows$std_error - half_width), 1e-3)
})

test_that("lmer, glmmTMB and lme give a rho the same SE + CI", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("nlme")
  numbers <- c("estimate", "std.error", "conf.low", "conf.high")
  rho <- function(fit) {
    td <- as.data.frame(broom::tidy(table_regression(fit)))
    unlist(td[endsWith(td$term, "::cor"), numbers])
  }
  d <- lme4::sleepstudy
  f <- Reaction ~ Days + (Days | Subject)
  lmm <- rho(lme4::lmer(f, data = d))
  expect_length(lmm, 4L)
  # 0.14.1 gave this rho of glmmTMB the interval of confint(), on
  # rho / sqrt(1 - rho^2).
  tmb <- glmmTMB::glmmTMB(f, data = d, REML = TRUE)
  expect_equal(rho(tmb), lmm, tolerance = 1e-3)
  # A finer step than the default of nlme, whose Hessian is off here.
  lme <- nlme::lme(
    Reaction ~ Days,
    random = ~ Days | Subject,
    data = d,
    control = nlme::lmeControl(.relStep = 1e-4)
  )
  expect_equal(rho(lme), lmm, tolerance = 1e-2)
})

# The rows of the random effects of a glmmTMB fit but the residual, without
# the refits that the rest of its frame needs, and those of its correlations.
.tmb_rows <- function(fit) {
  vc <- glmmTMB::VarCorr(fit)$cond
  blocks <- .glmmTMB_re_blocks(fit, names(vc))
  .glmmTMB_re_rows(fit, blocks, vc, sigma = numeric(0))
}

.RHO_NUMBERS <- c("corr", "std_error", "ci_lower", "ci_upper")

.tmb_rho <- function(fit) {
  rows <- .tmb_rows(fit)
  rows[rows$is_correlation, c("term", .RHO_NUMBERS)]
}

test_that("a glmmTMB row has its SE + CI whatever the names in its term", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  # 0.14.1 read "^" and "+" as a pattern and cut a pair of names at every
  # ", ": the SD of `I(x^2)`, of `log(xp + 1)` and of the level "65+" had no
  # SE, nor had the rho of `town`. The oracle is the same model under plain
  # names.
  d <- data.frame(g = factor(rep(1:40, each = 12)), w = c("a", "b"))
  d$id.2 <- d$g
  d$age <- factor(d$w, labels = c("18-64", "65+"))
  d$town <- factor(d$w, labels = c("Bern, city", "Bern, land"))
  withr::with_seed(1, {
    d$x <- stats::rnorm(480)
    u <- matrix(stats::rnorm(160), 40)[d$g, ]
    d$y <- u[, 1] +
      u[, 2] * d$x +
      u[, 3] * d$x^2 +
      u[, 4] * (d$w == "b") +
      stats::rnorm(480)
  })
  d$xp <- exp(d$x)
  d$x2 <- d$x^2
  d$lx <- log(d$xp + 1)
  d[c("p1", "p2")] <- stats::poly(d$x, 2)
  rows <- function(bar) {
    f <- stats::as.formula(sprintf("y ~ (%s)", bar))
    .tmb_rows(glmmTMB::glmmTMB(f, data = d))
  }
  numbers <- function(rows) {
    as.matrix(rows[c("std_error", "ci_lower", "ci_upper")])
  }
  cases <- list(
    c("I(x^2) | g", "x2 | g"),
    c("log(xp + 1) | g", "lx | g"),
    c("x2 | id.2", "x2 | g"),
    c("0 + age | g", "0 + w | g"),
    c("0 + town | g", "0 + w | g"),
    c("poly(x, 2) | g", "p1 + p2 | g")
  )
  for (case in cases) {
    own <- rows(case[1L])
    expect_false(anyNA(numbers(own)), info = case[1L])
    expect_equal(numbers(own), numbers(rows(case[2L])), info = case[1L])
    # Each effect has the name of its column in the design, "poly(x, 2)1".
    lhs <- stats::as.formula(paste("~", sub(" [|].*$", "", case[1L])))
    expect_identical(
      own$term[!own$is_correlation],
      colnames(stats::model.matrix(lhs, d)),
      info = case[1L]
    )
  }
})

# Three random effects on 60 groups of 15 observations: a Gaussian response
# `y`, one whose dispersion varies with the group too, `s`, and a
# zero-inflated count, `n`.
.re3_data <- function() {
  S <- matrix(c(1, 0.4, -0.3, 0.4, 0.64, 0.2, -0.3, 0.2, 0.81), 3L)
  d <- data.frame(g = factor(rep(1:60, each = 15L)))
  k <- nrow(d)
  withr::with_seed(38, {
    d$x1 <- stats::rnorm(k)
    d$x2 <- stats::rnorm(k)
    d$w <- stats::runif(k, 0.5, 2)
    effects <- function() {
      u <- matrix(stats::rnorm(180L), 60L) %*% chol(S)
      rowSums(u[d$g, ] * cbind(1, d$x1, d$x2))
    }
    a <- effects()
    b <- effects()
    d$y <- a + stats::rnorm(k)
    d$s <- a + stats::rnorm(k, sd = exp(0.3 * b))
    d$n <- stats::rpois(k, exp(1 + 0.5 * a)) *
      stats::rbinom(k, 1L, stats::plogis(1 - b))
  })
  d
}

# The correlations of the block of a glmmTMB fit by the delta method on
# atanh(rho), with numerical derivatives. `map`: that of theta, where a
# parameter that is held is a constant.
.rho_delta <- function(fit, map = seq_along(theta)) {
  theta <- glmmTMB::getME(fit, "theta")
  sds <- seq_len(nrow(glmmTMB::VarCorr(fit)$cond$g))
  free <- seq_len(max(map, na.rm = TRUE))
  on <- !is.na(map)
  f <- function(v) {
    theta[on] <- v[map[on]]
    R <- glmmTMB::get_cor(theta[-sds], return_val = "mat")
    atanh(R[lower.tri(R)])
  }
  at <- theta[match(free, map)]
  own <- which(rownames(fit$sdr$cov.fixed) == "theta")[free]
  J <- numDeriv::jacobian(f, at)
  s <- sqrt(diag(J %*% fit$sdr$cov.fixed[own, own] %*% t(J)))
  half <- stats::qnorm(0.975) * s
  z <- f(at)
  data.frame(
    corr = tanh(z),
    std_error = s * (1 - tanh(z)^2),
    ci_lower = tanh(z - half),
    ci_upper = tanh(z + half)
  )
}

test_that("glmmTMB (x1 + x2 | g): the SE + CI of each rho are its own", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("lme4")
  # Beyond two effects a rho depends on several parameters, and confint()
  # moves them all at once: 0.14.1 showed its interval, and the half width
  # of it for the SE.
  d <- .re3_data()
  f <- y ~ x1 + x2 + (x1 + x2 | g)
  random <- ~ 1 + (x1 + x2 | g)
  fits <- list(
    ML = glmmTMB::glmmTMB(f, data = d),
    REML = glmmTMB::glmmTMB(f, data = d, REML = TRUE),
    weights = glmmTMB::glmmTMB(f, data = d, weights = w),
    ziformula = glmmTMB::glmmTMB(
      n ~ x1 + x2 + (x1 + x2 | g),
      data = d,
      ziformula = random,
      family = stats::poisson()
    ),
    dispformula = glmmTMB::glmmTMB(
      s ~ x1 + x2 + (x1 + x2 | g),
      data = d,
      dispformula = random
    )
  )
  for (nm in names(fits)) {
    rows <- .tmb_rho(fits[[nm]])
    expect_identical(
      rows$term,
      c("(Intercept), x1", "(Intercept), x2", "x1, x2"),
      info = nm
    )
    expect_equal(
      rows[.RHO_NUMBERS],
      .rho_delta(fits[[nm]]),
      tolerance = 1e-3,
      ignore_attr = "row.names",
      info = nm
    )
    # A standard deviation depends on one parameter: confint() is right there.
    sds <- .tmb_rows(fits[[nm]])[1:3, c("ci_lower", "ci_upper")]
    ci <- stats::confint(fits[[nm]])
    ci <- ci[grepl("^(cond\\.)?Std\\.Dev\\.", rownames(ci)), ]
    expect_equal(
      unname(as.matrix(sqrt(sds))),
      unname(ci[, 1:2]),
      tolerance = 1e-10,
      info = nm
    )
  }
  # In the table, beside lmer() for the same model: the same SE + CI.
  shown <- function(fit) {
    td <- as.data.frame(broom::tidy(table_regression(fit)))
    td[startsWith(td$term, "re::g::"), ]
  }
  tmb <- shown(fits$REML)
  lmm <- shown(lme4::lmer(f, data = d))
  expect_identical(tmb$term, lmm$term)
  expect_length(tmb$term, 6L)
  for (nm in c("estimate", "std.error", "conf.low", "conf.high")) {
    expect_equal(tmb[[nm]], lmm[[nm]], tolerance = 1e-3, info = nm)
  }
})

test_that("the SE + CI of each rho are its own in a block of four effects", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("numDeriv")
  # The parameters of the correlations are in the same order by rows and by
  # columns up to three effects, not beyond.
  d <- .re3_data()
  withr::with_seed(39, {
    d$x3 <- stats::rnorm(nrow(d))
    d$y <- d$y + stats::rnorm(60L, sd = 0.7)[d$g] * d$x3
  })
  fit <- glmmTMB::glmmTMB(y ~ x1 + x2 + x3 + (x1 + x2 + x3 | g), data = d)
  rows <- .tmb_rho(fit)
  pairs <- c("(Intercept), x1", "(Intercept), x2", "(Intercept), x3")
  expect_identical(rows$term, c(pairs, "x1, x2", "x1, x3", "x2, x3"))
  expect_equal(
    rows[.RHO_NUMBERS],
    .rho_delta(fit),
    tolerance = 1e-3,
    ignore_attr = "row.names"
  )
})

test_that("a rho has a row, without SE, when no parameter of it is estimated", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("numDeriv")
  d <- .re3_data()
  mapped <- function(f, map, theta) {
    glmmTMB::glmmTMB(
      f,
      data = d,
      map = list(theta = factor(map)),
      start = list(theta = theta)
    )
  }
  # The first rho is held, the others depend on it and on two parameters.
  f <- y ~ x1 + x2 + (x1 + x2 | g)
  held <- c(1, 2, 3, NA, 4, 5)
  fit <- mapped(f, held, c(0, 0, 0, 0.4, 0, 0))
  rows <- .tmb_rho(fit)
  expect_equal(rows$corr[1L], 0.4 / sqrt(1.16))
  expect_identical(is.na(rows$std_error), c(TRUE, FALSE, FALSE))
  expect_equal(
    rows[2:3, .RHO_NUMBERS],
    .rho_delta(fit, held)[2:3, ],
    tolerance = 1e-3,
    ignore_attr = "row.names"
  )
  # Parameters that are equal are one, with its SE.
  tied <- c(1, 1, 1, 2, 2, 3)
  fit <- mapped(f, tied, rep(0, 6L))
  expect_equal(
    .tmb_rho(fit)[.RHO_NUMBERS],
    .rho_delta(fit, tied),
    tolerance = 1e-3,
    ignore_attr = "row.names"
  )
  # 0.14.1 had no row for the rho of these two.
  f <- y ~ x1 + (x1 | g)
  fits <- list(
    mapped(f, c(1, 2, NA), c(0, 0, 0.5)),
    glmmTMB::glmmTMB(f, data = d, se = FALSE)
  )
  for (fit in fits) {
    rows <- .tmb_rho(fit)
    R <- attr(glmmTMB::VarCorr(fit)$cond$g, "correlation")
    expect_equal(rows$corr, R[2L, 1L])
    expect_true(all(is.na(rows[.RHO_NUMBERS[-1L]])))
  }
})

test_that("the SE of a rho keeps its digits near 1", {
  skip_on_cran()
  # With two effects, t = rho / sqrt(1 - rho^2) is the parameter, and
  # atanh(rho) = asinh(t).
  b <- list(effects = c("(Intercept)", "x"), theta = c(0, 0, 1e6))
  out <- .glmmTMB_pair_correlations(b, diag(c(1, 1, 4)))
  want <- list(z = asinh(1e6), se = 2 / sqrt(1 + 1e12))
  expect_equal(out, want, tolerance = 1e-12)
})

test_that("nlme::lme (age | Subject): rho row has finite SE + CI", {
  fit <- .fit_lme_slope_corr()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  rho_rows <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(nrow(rho_rows), 1L)
  expect_true(all(is.finite(rho_rows$std_error)))

  # Oracle: nlme::intervals() on the natural rho scale is spicy's CI
  # verbatim. The SE is the delta-method one from the scale nlme
  # estimates a correlation on, log((1 + rho) / (1 - rho)): the SE of
  # that parameter in `apVar` times d rho / d parameter.
  iv <- nlme::intervals(fit, level = 0.95, which = "var-cov")$reStruct$Subject
  cor_rn <- grep("^cor\\(", rownames(iv), value = TRUE)
  expect_identical(length(cor_rn), 1L)
  z <- qnorm(0.975)
  expect_equal(rho_rows$corr, unname(iv[cor_rn, "est."]), tolerance = 1e-12)
  expect_equal(
    rho_rows$ci_lower,
    unname(iv[cor_rn, "lower"]),
    tolerance = 1e-12
  )
  expect_equal(
    rho_rows$ci_upper,
    unname(iv[cor_rn, "upper"]),
    tolerance = 1e-12
  )
  rho <- rho_rows$corr
  se_nat <- sqrt(diag(fit$apVar))
  cor_par <- grep("^reStruct", names(se_nat), value = TRUE)[3L]
  expect_equal(
    rho_rows$std_error,
    unname(se_nat[cor_par] * (1 - rho^2) / 2),
    tolerance = 1e-6
  )
  # No longer the half-width of the interval, which is skewed on rho.
  half_width <- unname((iv[cor_rn, "upper"] - iv[cor_rn, "lower"]) / (2 * z))
  expect_gt(abs(rho_rows$std_error - half_width), 1e-3)
})


# ---- 5. End-to-end rendering: rho row carries SE + CI (rows layout) -----

test_that("table_regression(lmer slope) renders the rho row with SE + CI", {
  skip_if_not_installed("numDeriv")
  fit <- .fit_lmer_slope_corr()
  # The printed table: its columns are the displayed cells.
  df <- table_regression(fit, show_columns = c("b", "se", "ci"))
  # the correlation row's label ends in ", Days)"; unique to it
  rho <- df[grepl(", Days)", df$Variable, fixed = TRUE), , drop = FALSE]
  expect_equal(nrow(rho), 1L)
  se_col <- grep("SE", names(df), value = TRUE)[1]
  ci_col <- grep("CI", names(df), value = TRUE)[1]
  expect_true(grepl("[0-9]", rho[[se_col]][1])) # SE populated, no en-dash
  expect_true(grepl("[0-9]", rho[[ci_col]][1])) # CI populated
})


# ---- 6. Single-term random structure: no rho row (regression guard) ----

test_that("lmer (1 | Subject) has NO rho row in variance_components", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  expect_false(any(vc$is_correlation %in% TRUE))
})


# ---- 7. Singular fit: rho SE/CI stays NA (regression guard) -------------

test_that("lme4::isSingular fits leave rho row at NA (no Delta on singular)", {
  skip_if_not_installed("lme4")
  set.seed(2)
  n <- 60
  g <- factor(rep(1:5, length.out = n))
  x <- rnorm(n)
  y <- 1 + 0.5 * x + rnorm(n)
  fit <- suppressMessages(suppressWarnings(
    lme4::lmer(y ~ x + (x | g))
  ))
  skip_if(!lme4::isSingular(fit), "fit happened to be non-singular")
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  rho_rows <- vc[vc$is_correlation %in% TRUE, ]
  if (nrow(rho_rows) > 0L) {
    expect_true(all(is.na(rho_rows$std_error)))
  }
})
