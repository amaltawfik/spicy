# ---------------------------------------------------------------------------
# standardized = "refit" and the covariates of random terms.
#
# Centring a covariate of a random term changes the model when the term
# has no correlated intercept (`(0 + x | g)`, `(x || g)`, glmmTMB's
# `diag()`, nlme's `pdDiag`). In the random terms the refit reads a copy
# divided by the SD, without centring, and a function of the covariate reads
# it as it is: it is the same model, its log-likelihood that of the original
# fit up to the Jacobian of the scale, and without interaction its beta is
# that of "posthoc", b x SD(x) / SD(y).
# Oracles: refits by hand with the scaled copy. Decision record:
# dev/decisions/2026-12-18-standardisation-ponderee.md (point 13c).
# ---------------------------------------------------------------------------

# lme4::sleepstudy without 50 rows (seed 9): unbalanced, so that the fixed
# effects depend on the random structure.
.rs_data <- function() {
  ss <- lme4::sleepstudy
  set.seed(9)
  ss <- ss[-sample(nrow(ss), 50), ]
  sx <- sd(ss$Days)
  sy <- sd(ss$Reaction)
  ss$Dz <- (ss$Days - mean(ss$Days)) / sx
  ss$Ds <- ss$Days / sx
  ss$Rz <- (ss$Reaction - mean(ss$Reaction)) / sy
  attr(ss, "sx") <- sx
  attr(ss, "sy") <- sy
  ss
}

.rs_beta <- function(fit) {
  l <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      standardized = "refit",
      output = "long"
    )),
    message = function(m) invokeRestart("muffleMessage")
  )
  b <- l[l$estimate_type == "beta", ]
  stats::setNames(b$estimate, b$term)
}

test_that("lmer: random slopes without a correlated intercept, functions", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- .rs_data()
  sx <- attr(ss, "sx")
  sy <- attr(ss, "sy")
  forms <- c(
    "(0 + Days | Subject)" = "(0 + Ds | Subject)",
    "(Days || Subject)" = "(Ds || Subject)",
    "(0 + I(Days^2) | Subject)" = "(0 + I(Days^2) | Subject)",
    "(log(Days + 1) || Subject)" = "(log(Days + 1) || Subject)"
  )
  for (re in names(forms)) {
    f0 <- lme4::lmer(
      stats::as.formula(paste("Reaction ~ Days +", re)),
      data = ss,
      REML = FALSE
    )
    hand <- lme4::lmer(
      stats::as.formula(paste("Rz ~ Dz +", forms[[re]])),
      data = ss,
      REML = FALSE
    )
    # The hand refit is the same model: log-likelihood up to n log(sy).
    # Measured up to 1.6e-10 apart (Windows); the betas below 0.
    expect_equal(
      as.numeric(logLik(hand)) - nrow(ss) * log(sy),
      as.numeric(logLik(f0)),
      tolerance = 1e-6,
      info = re
    )
    got <- .rs_beta(f0)
    expect_equal(
      got[["Days"]],
      lme4::fixef(hand)[["Dz"]],
      tolerance = 1e-6,
      info = re
    )
    # Two optimizer runs: measured up to 9.3e-7 apart (Windows).
    expect_equal(
      got[["Days"]],
      lme4::fixef(f0)[["Days"]] * sx / sy,
      tolerance = 2e-4,
      info = re
    )
  }
  # 0.14.1 centred the covariate: 0.5983356 for `(0 + Days | Subject)`,
  # against 0.5608888 for the same model. A value written to 7 digits:
  # 8.9e-8 apart (Windows, 0.560888750094).
  f0 <- lme4::lmer(
    Reaction ~ Days + (0 + Days | Subject),
    data = ss,
    REML = FALSE
  )
  expect_equal(.rs_beta(f0)[["Days"]], 0.5608888, tolerance = 1e-5)
  # With a correlated intercept the model was already the same.
  f1 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = ss, REML = FALSE)
  # Two optimizer runs: measured 1.0e-6 apart (Windows).
  expect_equal(
    .rs_beta(f1)[["Days"]],
    lme4::fixef(f1)[["Days"]] * sx / sy,
    tolerance = 2e-4
  )
})

test_that("glmer: a random slope without intercept keeps the model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  e <- MASS::epil
  e$t <- as.numeric(e$period)
  st <- sd(e$t)
  e$tz <- (e$t - mean(e$t)) / st
  e$ts <- e$t / st
  e$agez <- (e$age - mean(e$age)) / sd(e$age)
  g0 <- lme4::glmer(y ~ t + age + (0 + t | subject), data = e, family = poisson)
  hand <- lme4::glmer(
    y ~ tz + agez + (0 + ts | subject),
    data = e,
    family = poisson
  )
  # Measured 4.6e-12 apart (Windows); the betas below 0.
  expect_equal(
    as.numeric(logLik(hand)),
    as.numeric(logLik(g0)),
    tolerance = 1e-6
  )
  got <- .rs_beta(g0)
  expect_equal(got[["t"]], lme4::fixef(hand)[["tz"]], tolerance = 1e-6)
  # posthoc on the link scale: b x SD(t). 0.14.1 gave -0.0636013.
  # Two optimizer runs: measured 7.2e-6 apart (Windows).
  expect_equal(got[["t"]], lme4::fixef(g0)[["t"]] * st, tolerance = 1e-3)
})

test_that("glmmTMB: diag() and a slope without intercept", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  ss <- .rs_data()
  sx <- attr(ss, "sx")
  sy <- attr(ss, "sy")
  forms <- c(
    "diag(Days | Subject)" = "diag(Ds | Subject)",
    "(0 + Days | Subject)" = "(0 + Ds | Subject)",
    "diag(log(Days + 1) | Subject)" = "diag(log(Days + 1) | Subject)"
  )
  for (re in names(forms)) {
    f0 <- glmmTMB::glmmTMB(
      stats::as.formula(paste("Reaction ~ Days +", re)),
      data = ss
    )
    hand <- glmmTMB::glmmTMB(
      stats::as.formula(paste("Rz ~ Dz +", forms[[re]])),
      data = ss
    )
    # Measured up to 3.9e-13 apart (Windows); the betas below 0.
    expect_equal(
      as.numeric(logLik(hand)) - nrow(ss) * log(sy),
      as.numeric(logLik(f0)),
      tolerance = 1e-6,
      info = re
    )
    got <- .rs_beta(f0)
    expect_equal(
      got[["Days"]],
      glmmTMB::fixef(hand)$cond[["Dz"]],
      tolerance = 1e-6,
      info = re
    )
    # Two optimizer runs: measured up to 1.9e-6 apart (Windows).
    expect_equal(
      got[["Days"]],
      glmmTMB::fixef(f0)$cond[["Days"]] * sx / sy,
      tolerance = 2e-4,
      info = re
    )
  }
})

test_that("glmmTMB: the zero-inflation and the dispersion of the fit are kept", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  set.seed(6)
  d <- data.frame(g = factor(rep(1:20, each = 15)), x = runif(300, 1, 4))
  mu <- exp(0.4 * d$x + rnorm(20, sd = 0.3)[d$g])
  d$y <- rnbinom(300, mu = mu, size = d$x) * rbinom(300, 1, plogis(d$x - 1))
  # Without an intercept, a centred covariate would make another model of
  # them.
  fits <- list(
    glmmTMB::glmmTMB(y ~ x + (1 | g), d, poisson, ziformula = ~ 0 + x),
    glmmTMB::glmmTMB(
      y ~ x + (1 | g),
      d,
      glmmTMB::nbinom2,
      dispformula = ~ 0 + log(x)
    )
  )
  for (fit in fits) {
    # b x SD(x): a count is not scaled.
    expect_equal(
      .rs_beta(fit)[["x"]],
      glmmTMB::fixef(fit)$cond[["x"]] * sd(d$x),
      tolerance = 1e-3
    )
  }
  # The scale of a response goes into the constant of its dispersion, here
  # within a factor.
  d$h <- factor(rep_len(c("u", "v"), 300))
  d$t <- 2 * d$x + rnorm(300, sd = d$x)
  fit <- glmmTMB::glmmTMB(t ~ x + (1 | g), d, dispformula = ~ 0 + h)
  expect_equal(
    .rs_beta(fit)[["x"]],
    glmmTMB::fixef(fit)$cond[["x"]] * sd(d$x) / sd(d$t),
    tolerance = 1e-3
  )
  fit <- glmmTMB::glmmTMB(t ~ x + (1 | g), d, dispformula = ~ 0 + x)
  expect_warning(
    expect_length(.rs_beta(fit), 0L),
    "has no constant: it has no counterpart on a z-scored response",
    fixed = TRUE,
    class = "spicy_fallback"
  )
})

test_that("lme: pdDiag and a slope-only random formula", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  o <- as.data.frame(nlme::Orthodont)
  set.seed(2)
  o <- o[-sample(nrow(o), 20), ]
  sa <- sd(o$age)
  sd_y <- sd(o$distance)
  o$agez <- (o$age - mean(o$age)) / sa
  o$ages <- o$age / sa
  o$dz <- (o$distance - mean(o$distance)) / sd_y
  l0 <- nlme::lme(
    distance ~ age + Sex,
    random = list(Subject = nlme::pdDiag(~age)),
    data = o,
    method = "ML"
  )
  hand <- nlme::lme(
    dz ~ agez + Sex,
    random = list(Subject = nlme::pdDiag(~ages)),
    data = o,
    method = "ML"
  )
  # Measured 0 apart (Windows); the betas below 2.8e-11.
  expect_equal(
    as.numeric(logLik(hand)) - nrow(o) * log(sd_y),
    as.numeric(logLik(l0)),
    tolerance = 1e-6
  )
  expect_equal(
    .rs_beta(l0)[["age"]],
    nlme::fixef(hand)[["agez"]],
    tolerance = 1e-6
  )
  # Two optimizer runs: measured 1.4e-10 apart (Windows).
  expect_equal(
    .rs_beta(l0)[["age"]],
    nlme::fixef(l0)[["age"]] * sa / sd_y,
    tolerance = 1e-5
  )
  l1 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 0 + age | Subject,
    data = o,
    method = "ML"
  )
  # Two optimizer runs: measured 7e-16 apart (Windows).
  expect_equal(
    .rs_beta(l1)[["age"]],
    nlme::fixef(l1)[["age"]] * sa / sd_y,
    tolerance = 1e-5
  )
  l2 <- nlme::lme(
    distance ~ age + Sex,
    random = list(Subject = nlme::pdDiag(~ exp(age / 14))),
    data = o,
    method = "ML"
  )
  expect_equal(
    .rs_beta(l2)[["age"]],
    nlme::fixef(l2)[["age"]] * sa / sd_y,
    tolerance = 1e-5
  )
})
