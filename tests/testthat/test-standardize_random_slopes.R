# ---------------------------------------------------------------------------
# standardized = "refit" and the covariates of random terms.
#
# Centring a covariate of a random term changes the model when the term
# has no correlated intercept (`(0 + x | g)`, `(x || g)`, glmmTMB's
# `diag()`, nlme's `pdDiag`). In the random terms the refit reads a copy
# divided by the SD, without centring: it is the same model, its
# log-likelihood that of the original fit up to the Jacobian of the scale,
# and without interaction its beta is that of "posthoc", b x SD(x) / SD(y).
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

test_that("lmer: random slopes without a correlated intercept, I(x^2)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- .rs_data()
  sx <- attr(ss, "sx")
  sy <- attr(ss, "sy")
  forms <- c(
    "(0 + Days | Subject)",
    "(Days || Subject)",
    "(0 + I(Days^2) | Subject)"
  )
  for (re in forms) {
    f0 <- lme4::lmer(
      stats::as.formula(paste("Reaction ~ Days +", re)),
      data = ss,
      REML = FALSE
    )
    hand <- lme4::lmer(
      stats::as.formula(paste("Rz ~ Dz +", gsub("Days", "Ds", re))),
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
  for (re in c("diag(Days | Subject)", "(0 + Days | Subject)")) {
    f0 <- glmmTMB::glmmTMB(
      stats::as.formula(paste("Reaction ~ Days +", re)),
      data = ss
    )
    hand <- glmmTMB::glmmTMB(
      stats::as.formula(paste("Rz ~ Dz +", gsub("Days", "Ds", re))),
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
})
