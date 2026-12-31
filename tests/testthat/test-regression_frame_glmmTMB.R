# ---------------------------------------------------------------------------
# Phase 4a tests: as_regression_frame() method for glmmTMB fits.
#
# Coverage:
#   * Gaussian (Linear mixed) -- vcov, ICC, variance components.
#   * Binomial (Logistic mixed) -- Wald z, exponentiate support.
#   * Poisson (Count mixed).
#   * Zero-inflated Poisson -- zi_coefs / has_zi extras, title suffix.
#   * Factor predictor -- reference-row synthesis.
#   * Schema validity in all paths.
#   * Oracle cross-validation against parameters::model_parameters()
#     with component = "conditional" (skipped if not installed).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_glmmTMB_gauss <- function() {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_glmmTMB_gauss_factor <- function() {
  skip_if_not_installed("glmmTMB")
  d <- lme4::sleepstudy
  d$treatment <- factor(rep(c("A", "B", "C"), length.out = nrow(d)))
  glmmTMB::glmmTMB(Reaction ~ Days + treatment + (1 | Subject), data = d)
}

.fit_glmmTMB_binom <- function() {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial
  )
}

.fit_glmmTMB_poisson <- function() {
  skip_if_not_installed("glmmTMB")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$counter <- as.integer(d$gear)
  glmmTMB::glmmTMB(
    counter ~ mpg + (1 | cyl),
    data = d,
    family = poisson(link = "log")
  )
}

.fit_glmmTMB_zi <- function() {
  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB", envir = environment())
  glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    zi = ~mined,
    data = Salamanders,
    family = poisson
  )
}


# ---- 1. Gaussian: schema validity + core fields --------------------------

test_that("as_regression_frame.glmmTMB produces a schema-valid frame (Gaussian)", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("glmmTMB: required attributes are attached", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("glmmTMB: info$class is 'glmmTMB'", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "glmmTMB")
})

test_that("glmmTMB Gaussian: info$family is gaussian/identity", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("glmmTMB: info$dv reads the response variable name", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "Reaction")
})

test_that("glmmTMB Gaussian: info$n_groups reports per-grouping-factor counts", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$n_groups, c(Subject = 18L))
})


# ---- 2. Gaussian: coef extraction ----------------------------------------

test_that("glmmTMB Gaussian: coefs estimates match glmmTMB::fixef(fit)$cond", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- glmmTMB::fixef(fit)$cond
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(legacy)) {
    expect_equal(
      b_rows$estimate[b_rows$term == nm],
      unname(legacy[nm]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})

test_that("glmmTMB Gaussian: coefs SE matches sqrt(diag(vcov$cond))", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  V <- as.matrix(stats::vcov(fit)$cond)
  expected_se <- sqrt(diag(V))
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(expected_se)) {
    expect_equal(
      b_rows$std_error[b_rows$term == nm],
      unname(expected_se[nm]),
      tolerance = 1e-10
    )
  }
})


# ---- 3. Inference: Wald z uniformly --------------------------------------

test_that("glmmTMB Gaussian: ci_method = 'wald'; test_type = 'z'; df = Inf", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z" | fr$coefs$is_ref))
  expect_true(all(is.infinite(fr$coefs$df) | fr$coefs$is_ref))
})

test_that("glmmTMB Gaussian: p-values match summary(fit)$coefficients$cond", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  smc <- summary(fit)$coefficients$cond
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(smc)) {
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(smc[nm, "Pr(>|z|)"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})


# ---- 4. Gaussian: random effects + ICC -----------------------------------

test_that("glmmTMB Gaussian: random_effects has one row per (group,term) + residual", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  expect_identical(nrow(vc), 2L)
  expect_setequal(vc$group, c("Subject", "Residual"))
})

test_that("glmmTMB Gaussian: ICC is in (0,1) for a single random-intercept fit", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  icc <- fr$info$random_effects$icc
  expect_true(is.finite(icc))
  expect_true(icc > 0 & icc < 1)
})

test_that("glmmTMB Gaussian: ICC matches var_random / (var_random + var_resid)", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  var_r <- vc$variance[vc$group == "Subject"]
  var_e <- vc$variance[vc$group == "Residual"]
  expect_equal(
    fr$info$random_effects$icc,
    var_r / (var_r + var_e),
    tolerance = 1e-10
  )
})


# ---- 5. Gaussian: fit statistics -----------------------------------------

test_that("glmmTMB Gaussian: fit_stats$r_squared / adj_r_squared are NA", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(is.na(fr$info$fit_stats$r_squared))
  expect_true(is.na(fr$info$fit_stats$adj_r_squared))
})

test_that("glmmTMB Gaussian: fit_stats$sigma matches stats::sigma()", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$sigma, stats::sigma(fit), tolerance = 1e-10)
})

test_that("glmmTMB: AIC/BIC/logLik/nobs match stats:: helpers", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$aic, stats::AIC(fit), tolerance = 1e-10)
  expect_equal(fr$info$fit_stats$bic, stats::BIC(fit), tolerance = 1e-10)
  expect_equal(
    fr$info$fit_stats$log_lik,
    as.numeric(stats::logLik(fit)),
    tolerance = 1e-10
  )
  expect_identical(fr$info$fit_stats$nobs, as.integer(stats::nobs(fit)))
})


# ---- 6. Supports capabilities --------------------------------------------

test_that("glmmTMB Gaussian: supports flags are correct", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  sp <- fr$info$supports
  expect_true(sp$ame)
  expect_true(sp$partial_effect_size) # partial chi^2 path
  expect_false(sp$classical_r2)
  expect_true(sp$nested_lrt)
  expect_false(sp$exponentiate) # identity link
  expect_true(sp$standardise_refit)
})

test_that("glmmTMB binomial: supports$exponentiate = TRUE (non-identity link)", {
  fit <- .fit_glmmTMB_binom()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$exponentiate)
})


# ---- 7. Factor predictor: reference rows ---------------------------------

test_that("glmmTMB: factor predictor synthesizes a reference row + non-ref rows", {
  fit <- .fit_glmmTMB_gauss_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  treat_rows <- fr$coefs[fr$coefs$parent_var == "treatment", ]
  expect_identical(nrow(treat_rows), 3L)
  expect_identical(sum(treat_rows$is_ref), 1L)
  expect_true(all(is.na(treat_rows$estimate[treat_rows$is_ref])))
})


# ---- 8. Binomial / Poisson families --------------------------------------

test_that("glmmTMB binomial: info$family is binomial/logit; Wald z", {
  fit <- .fit_glmmTMB_binom()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "binomial")
  expect_identical(fr$info$family$link, "logit")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z" | fr$coefs$is_ref))
})

test_that("glmmTMB binomial: title_prefix names 'Logistic'", {
  fit <- .fit_glmmTMB_binom()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Logistic mixed-effects regression"
  )
  expect_no_match(
    fr$info$extras$title_prefix,
    "\\((glmmTMB|nlme|rms|mlogit|stanreg|brmsfit)\\)"
  )
})

test_that("glmmTMB poisson: info$family is poisson/log; title 'Poisson'", {
  fit <- .fit_glmmTMB_poisson()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "poisson")
  expect_identical(fr$info$family$link, "log")
  expect_match(fr$info$extras$title_prefix, "Poisson", fixed = TRUE)
})


# ---- 9. Zero-inflation ---------------------------------------------------

test_that("glmmTMB zero-inflated: info$extras$has_zi = TRUE; component block captured", {
  fit <- .fit_glmmTMB_zi()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_true(fr$info$extras$has_zi)
  blocks <- fr$info$extras$component_blocks
  expect_true(is.list(blocks) && length(blocks) >= 1L)
  blk <- blocks[[1L]]
  expect_identical(blk$label, "Zero-inflation")
  expect_identical(blk$link, "logit")
  non_ref <- blk$coefs[!blk$coefs$is_ref, , drop = FALSE]
  expect_setequal(non_ref$term, names(glmmTMB::fixef(fit)$zi))
  expect_true(all(is.finite(non_ref$std_error)))
})

test_that("glmmTMB zero-inflated: title_prefix starts 'Zero-inflated'", {
  fit <- .fit_glmmTMB_zi()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_match(fr$info$extras$title_prefix, "^Zero-inflated ")
})

test_that("glmmTMB non-zi: zi_coefs is NULL, has_zi = FALSE", {
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_null(fr$info$extras$zi_coefs)
  expect_false(fr$info$extras$has_zi)
})


# ---- 10. Oracle: parameters::model_parameters() --------------------------

test_that("glmmTMB Gaussian coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_glmmTMB_gauss()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    effects = "fixed",
    component = "conditional"
  )

  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in oracle$Parameter) {
    spicy_row <- b_rows[b_rows$term == nm, ]
    oracle_row <- oracle[oracle$Parameter == nm, ]
    # Both lookups must hit exactly one row: an unmatched term
    # would otherwise compare a zero-row frame and the counter
    # below would never see it.
    expect_identical(nrow(oracle_row), 1L, info = nm)
    expect_identical(nrow(spicy_row), 1L, info = nm)
    expect_equal(
      spicy_row$estimate,
      oracle_row$Coefficient,
      tolerance = 1e-6,
      info = paste("oracle B mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-6,
      info = paste("oracle SE mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$p_value,
      oracle_row$p,
      tolerance = 1e-6,
      info = paste("oracle p mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})

test_that("glmmTMB binomial coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_glmmTMB_binom()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    effects = "fixed",
    component = "conditional",
    exponentiate = FALSE
  )

  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in oracle$Parameter) {
    spicy_row <- b_rows[b_rows$term == nm, ]
    oracle_row <- oracle[oracle$Parameter == nm, ]
    # Both lookups must hit exactly one row: an unmatched term
    # would otherwise compare a zero-row frame and the counter
    # below would never see it.
    expect_identical(nrow(oracle_row), 1L, info = nm)
    expect_identical(nrow(spicy_row), 1L, info = nm)
    expect_equal(
      spicy_row$estimate,
      oracle_row$Coefficient,
      tolerance = 1e-6,
      info = paste("oracle B mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-6,
      info = paste("oracle SE mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$p_value,
      oracle_row$p,
      tolerance = 1e-6,
      info = paste("oracle p mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})


# ---- 11. Boundary (singular) fits ----------------------------------------

# glmmTMB has no isSingular() of its own. The criterion is
# det(V / sigma^2) < 1e-5 for any random-effect covariance block, over
# all three components (cond / zi / disp). Being relative, it is
# invariant to the units of the response -- the property that ties the
# verdict to lme4::isSingular() rather than to
# performance::check_singularity.glmmTMB(), which tests absolute
# variances and is pinned as a documented divergence below.

.fit_glmmTMB_singular <- function() {
  skip_if_not_installed("glmmTMB")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  # Three groups, no between-group signal: the random intercept
  # collapses onto 0 (the glmmTMB twin of the classic singular glmer).
  suppressWarnings(glmmTMB::glmmTMB(
    am ~ mpg + (1 | cyl),
    data = d,
    family = binomial
  ))
}

.fit_glmmTMB_singular_zi <- function() {
  skip_if_not_installed("glmmTMB")
  # Healthy random intercept in the conditional model, collapsed one in
  # the zero-inflation model: only the "all components" convention sees it.
  set.seed(2026)
  n_g <- 25L
  d <- data.frame(g = factor(rep(seq_len(n_g), each = 12L)))
  d$x <- rnorm(nrow(d))
  b <- rnorm(n_g, sd = 1.2)
  lambda <- exp(0.4 + 0.3 * d$x + b[as.integer(d$g)])
  d$y <- rpois(nrow(d), lambda) * rbinom(nrow(d), 1L, 0.75)
  suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    ziformula = ~ 1 + (1 | g),
    family = poisson,
    data = d
  ))
}

test_that("glmmTMB singular fit sets extras$has_singular (and a healthy one does not)", {
  fit <- .fit_glmmTMB_singular()
  expect_true(spicy:::.glmmTMB_is_singular(fit))
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$extras$has_singular)
  expect_identical(fr$info$extras$singular_terms, character(0))
  expect_invisible(spicy:::validate_regression_frame(fr))

  clean <- .fit_glmmTMB_gauss()
  expect_false(spicy:::.glmmTMB_is_singular(clean))
  expect_false(
    as_regression_frame(clean, model_id = "M1")$info$extras$has_singular
  )
})

test_that("glmmTMB singularity agrees with the oracle where the scale is neutral", {
  skip_if_not_installed("performance")
  # Non-Gaussian families have no residual scale (VarCorr's useSc is
  # FALSE, sigma is 1 or a dispersion parameter), so the criterion
  # reduces to performance::check_singularity.glmmTMB()'s exactly, and
  # the oracle is a genuine one there. The Gaussian fixtures below are
  # included because their sigma leaves the verdict unchanged.
  fits <- list(
    singular = .fit_glmmTMB_singular(),
    singular_zi = .fit_glmmTMB_singular_zi(),
    gauss = .fit_glmmTMB_gauss(),
    binom = .fit_glmmTMB_binom(),
    zi = .fit_glmmTMB_zi()
  )
  for (nm in names(fits)) {
    expect_identical(
      spicy:::.glmmTMB_is_singular(fits[[nm]]),
      isTRUE(performance::check_singularity(fits[[nm]])),
      info = paste("oracle mismatch on fixture:", nm)
    )
  }
})

test_that("glmmTMB singularity is invariant to the scale of the response", {
  skip_if_not_installed("lme4")
  # A healthy Gaussian fit stays healthy when the response is divided by
  # 1000, and a collapsed component stays collapsed when it is multiplied
  # by 100. lme4::isSingular() on the equivalent lmer fit says the same
  # at both scales.
  ss <- lme4::sleepstudy
  ss_small <- ss
  ss_small$Reaction <- ss_small$Reaction / 1000
  for (d in list(ss, ss_small)) {
    fit <- glmmTMB::glmmTMB(Reaction ~ Days + (Days | Subject), data = d)
    expect_false(spicy:::.glmmTMB_is_singular(fit))
  }

  set.seed(7)
  n_g <- 15L
  d0 <- data.frame(g = factor(rep(seq_len(n_g), each = 6L)))
  d0$x <- rnorm(nrow(d0))
  d0$y <- 1 + 0.5 * d0$x + rnorm(nrow(d0)) # no between-group variance
  for (k in c(1, 100)) {
    d <- d0
    d$y <- d$y * k
    fit <- suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), data = d))
    twin <- suppressMessages(suppressWarnings(
      lme4::lmer(y ~ x + (1 | g), data = d)
    ))
    expect_true(
      spicy:::.glmmTMB_is_singular(fit),
      info = paste("collapsed component missed at scale", k)
    )
    expect_true(lme4::isSingular(twin), info = paste("twin at scale", k))
  }
})

test_that("the unit of the response makes no other fit singular", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- withr::with_seed(2, {
    d <- data.frame(g = gl(40, 10), x = stats::rnorm(400))
    u <- stats::rnorm(40, sd = 0.4)[d$g]
    e <- stats::rnorm(400)
    d$y <- 1 + 0.5 * d$x + 2 * u + e
    d$pos <- exp(1 + 0.3 * d$x + u) + e / 2
    # The groups have the same mean.
    d$flat <- 1 + 0.5 * d$x + e - stats::ave(0.5 * d$x + e, d$g)
    eta <- 1 + 0.1 * d$x + 0.4 * u
    d$inverse <- stats::rgamma(400, shape = 5, rate = 5 * eta)
    d
  })
  fitted_to <- function(response, by, ...) {
    d$y <- d[[response]] * by
    # A variance at 0 makes glmmTMB() warn of its convergence.
    suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), d, ...))
  }
  singular <- function(...) .glmmTMB_is_singular(fitted_to(...))
  # Under a log link, sigma has the unit of the response and the effects have
  # none: 0.14.1 found this fit singular.
  expect_false(singular("pos", 1000, family = stats::gaussian("log")))
  # Without a single sigma, the variances were read in the unit squared.
  expect_false(singular("y", 1 / 1000, dispformula = ~x))
  expect_false(singular("y", 1 / 1000, family = glmmTMB::t_family()))
  for (by in c(1 / 1000, 1)) {
    expect_true(singular("flat", by, dispformula = ~x))
  }
  # Under an inverse link, the linear predictor has the inverse of the unit.
  fit <- fitted_to(
    "inverse",
    1000,
    family = stats::Gamma(),
    start = list(beta = c(1e-3, 0), theta = log(1e-4))
  )
  expect_identical(fit$fit$convergence, 0L)
  expect_false(.glmmTMB_is_singular(fit))
})

test_that("the divergence from performance::check_singularity.glmmTMB is deliberate", {
  skip_if_not_installed("performance")
  skip_if_not_installed("lme4")
  # performance tests absolute variances: a perfectly ordinary fit whose
  # response happens to be small is declared singular. Pinned to OUR
  # verdict, with lme4::isSingular() on the equivalent lmer fit as the
  # tiebreaker.
  d <- lme4::sleepstudy
  d$Reaction <- d$Reaction / 1000
  fit <- glmmTMB::glmmTMB(Reaction ~ Days + (Days | Subject), data = d)
  twin <- suppressMessages(suppressWarnings(
    lme4::lmer(Reaction ~ Days + (Days | Subject), data = d)
  ))
  expect_true(performance::check_singularity(fit))
  expect_false(lme4::isSingular(twin))
  expect_false(spicy:::.glmmTMB_is_singular(fit))
})

test_that(".glmmTMB_re_scale2 only divides by a genuine residual scale", {
  skip_if_not_installed("glmmTMB")
  scale2 <- function(fit, part = "cond") {
    .glmmTMB_re_scale2(fit, part, glmmTMB::VarCorr(fit)[[part]])
  }
  # Gaussian: sigma IS the residual scale of the linear predictor.
  gauss <- .fit_glmmTMB_gauss()
  expect_true(attr(glmmTMB::VarCorr(gauss)$cond, "useSc"))
  expect_equal(scale2(gauss), stats::sigma(gauss)^2, tolerance = 1e-12)
  # nbinom2: sigma() returns the dispersion parameter, which is NOT a
  # scale for the random effects -- VarCorr says so with useSc = FALSE,
  # and the divisor stays 1.
  data(Salamanders, package = "glmmTMB", envir = environment())
  nb <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    data = Salamanders,
    family = glmmTMB::nbinom2
  )
  nb_vc <- glmmTMB::VarCorr(nb)$cond
  expect_false(isTRUE(attr(nb_vc, "useSc")))
  expect_true(abs(stats::sigma(nb) - 1) > 0.1) # would have moved the verdict
  expect_identical(scale2(nb), 1)
  # A modeled dispersion has no single residual scale, sc is NA: the mean
  # square of the response around its fixed part stands in for it.
  disp <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    dispformula = ~Days,
    data = lme4::sleepstudy
  )
  disp_vc <- glmmTMB::VarCorr(disp)$cond
  expect_true(isTRUE(attr(disp_vc, "useSc")))
  expect_true(is.na(attr(disp_vc, "sc")))
  rest <- lme4::sleepstudy$Reaction - stats::predict(disp, re.form = NA)
  expect_equal(scale2(disp), mean(rest^2), tolerance = 1e-8)
  expect_false(.glmmTMB_is_singular(disp))
  # VarCorr() gives the same sigma to the other parts, on another scale.
  zi <- glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~ 1 + (1 | site),
    data = Salamanders
  )
  zi_vc <- glmmTMB::VarCorr(zi)$zi
  expect_equal(attr(zi_vc, "sc"), stats::sigma(zi), tolerance = 1e-12)
  expect_identical(scale2(zi, "zi"), 1)
})

test_that("glmmTMB singularity covers the zero-inflation component", {
  skip_if_not_installed("performance")
  fit <- .fit_glmmTMB_singular_zi()
  # The oracle's per-term breakdown: conditional healthy, zi collapsed.
  per_term <- performance::check_singularity(fit, check = "terms")
  expect_false(any(per_term$cond))
  expect_true(any(per_term$zi))
  # A conditional-only walk would miss it; the frame does not.
  expect_true(
    as_regression_frame(fit, model_id = "M1")$info$extras$has_singular
  )
})

test_that("glmmTMB singular fit: the boundary VC keeps no Wald SE or CI", {
  fit <- .fit_glmmTMB_singular()
  # Left to itself the Wald machinery answers [0, Inf] with an infinite
  # SE -- the numbers the singular note says are omitted.
  raw <- suppressWarnings(stats::confint(fit, method = "Wald", parm = "theta_"))
  expect_true(any(!is.finite(as.matrix(raw))))

  vc <- as_regression_frame(
    fit,
    model_id = "M1"
  )$info$random_effects$variance_components
  expect_true(all(is.na(vc$std_error)))
  expect_true(all(is.na(vc$ci_lower)))
  expect_true(all(is.na(vc$ci_upper)))
  expect_true(all(is.na(vc$ci_method)))
  # The estimate itself still renders: only its uncertainty is withheld.
  expect_true(all(is.finite(vc$variance)))
})

test_that("glmmTMB singularity tolerance sits between the two regimes", {
  fit <- .fit_glmmTMB_singular()
  vc <- glmmTMB::VarCorr(fit)$cond
  rel <- det(as.matrix(vc[[1L]]) / .glmmTMB_re_scale2(fit, "cond", vc))
  # Collapsed by orders of magnitude, not by a hair's breadth: the
  # verdict does not hang on the exact tolerance.
  expect_lt(rel, 1e-7)
  clean <- .fit_glmmTMB_gauss()
  clean_vc <- glmmTMB::VarCorr(clean)$cond
  expect_gt(
    det(
      as.matrix(clean_vc[[1L]]) / .glmmTMB_re_scale2(clean, "cond", clean_vc)
    ),
    1
  )
  # An explicit tolerance argument is honored. Only the loosening
  # direction is asserted: how far below the tolerance the optimizer
  # happened to stop is not a property of the fit.
  expect_true(spicy:::.glmmTMB_is_singular(
    .fit_glmmTMB_gauss(),
    tolerance = 1e6
  ))
})

test_that("a non-converged glmmTMB fit prints no NaN uncertainty", {
  skip_if_not_installed("glmmTMB")
  # Stopped after one iteration: the fit sits on its starting values, its
  # information matrix is meaningless and confint() returns NaN. The
  # boundary flag does NOT catch this (the starting variances are 1, not
  # 0) -- the degeneracy guard does, independently.
  fit <- suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy,
    control = glmmTMB::glmmTMBControl(
      optCtrl = list(iter.max = 1L, eval.max = 1L)
    )
  ))
  skip_if(fit$fit$convergence == 0L, "fit converged after all")
  expect_false(spicy:::.glmmTMB_is_singular(fit))
  raw <- suppressWarnings(
    stats::confint(fit, method = "Wald", parm = "theta_")
  )
  # What the guard has to absorb -- IF this platform produces it. The
  # one-iteration stop-point is optimizer- and platform-dependent
  # (macOS lands on an invertible information matrix and returns
  # finite bounds); the guard itself is exercised deterministically on
  # every platform by the synthetic unit test below.
  skip_if(
    !any(is.nan(as.matrix(raw))),
    "this platform's stop-point yields finite Wald bounds"
  )

  # suppressWarnings: glmmTMB's own summary() warns on this fit's
  # degenerate Hessian. That noise is left visible to users -- a broken
  # fit should be loud -- and only muted here.
  vc <- suppressWarnings(
    as_regression_frame(fit, model_id = "M1")
  )$info$random_effects$variance_components
  expect_false(any(is.nan(vc$std_error)))
  expect_false(any(is.nan(vc$ci_lower)))
  expect_false(any(is.nan(vc$ci_upper)))
  expect_true(all(is.na(vc$ci_method[is.na(vc$std_error)])))
})

test_that(".glmmTMB_blank_degenerate_vc drops non-finite Wald quantities", {
  vc <- data.frame(
    group = c("g", "g", "Residual"),
    term = c("(Intercept)", "x", ""),
    variance = c(1, 2, 3),
    std_error = c(NaN, 0.5, Inf),
    ci_lower = c(0, 0.1, 0),
    ci_upper = c(Inf, 0.9, 10),
    ci_method = c("wald", "wald", "wald"),
    stringsAsFactors = FALSE
  )
  out <- spicy:::.glmmTMB_blank_degenerate_vc(vc)
  expect_identical(is.na(out$std_error), c(TRUE, FALSE, TRUE))
  expect_identical(is.na(out$ci_upper), c(TRUE, FALSE, TRUE))
  expect_identical(out$ci_method, c(NA, "wald", NA))
  expect_identical(out$std_error[2L], 0.5)
  expect_identical(out$variance, c(1, 2, 3))
  # Idempotent: a frame that is already clean comes back unchanged.
  expect_identical(spicy:::.glmmTMB_blank_degenerate_vc(out), out)
})


# ---- 12. Ordinal family (cumulative-link mixed model) ---------------------

.fit_glmmTMB_ordinal <- function(link = "logit", re = TRUE) {
  # The ordinal() family is new in glmmTMB 1.1.15: skip, not error, below.
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("ordinal")
  f <- if (re) {
    rating ~ temp + contact + (1 | judge)
  } else {
    rating ~ temp + contact
  }
  glmmTMB::glmmTMB(
    f,
    data = ordinal::wine,
    family = glmmTMB::ordinal(link = link)
  )
}

test_that("glmmTMB ordinal: the fixed intercept is dropped, no more crash", {
  fit <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_false("(Intercept)" %in% fr$coefs$term)
  expect_identical(fr$info$family, list(family = "cumulative", link = "logit"))
  expect_false(fr$info$supports$ame)
  expect_identical(fr$info$extras$response_levels, as.character(1:5))
  expect_true(is.na(fr$info$fit_stats$r2_marginal))
  expect_identical(
    fr$info$extras$title_prefix,
    "Cumulative logit mixed-effects regression (proportional odds)"
  )
  expect_no_match(
    fr$info$extras$title_prefix,
    "\\((glmmTMB|nlme|rms|mlogit|stanreg|brmsfit)\\)"
  )
  expect_s3_class(table_regression(fit), "spicy_regression_table")
})

test_that("glmmTMB ordinal: B, SE, p and thresholds are the engine's, pinned (oracle)", {
  fit <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit, model_id = "M1")
  smc <- summary(fit)$coefficients$cond
  smt <- summary(fit)$thresholds
  b <- fr$coefs[!fr$coefs$is_ref, ]
  th <- fr$info$extras$thresholds
  # summary() gives the cut-points' Estimate, Std. Error and z, not p:
  # the p of the Thresholds rows is the Wald normal p of that z.
  live <- rbind(
    data.frame(
      term = rownames(smc),
      est = smc[, "Estimate"],
      se = smc[, "Std. Error"],
      p = smc[, "Pr(>|z|)"]
    ),
    data.frame(
      term = rownames(smt),
      est = smt[, "Estimate"],
      se = smt[, "Std. Error"],
      p = 2 * stats::pnorm(-abs(smt[, "z value"]))
    )
  )
  got <- rbind(
    data.frame(
      term = b$term,
      est = b$estimate,
      se = b$std_error,
      p = b$p_value
    ),
    data.frame(
      term = th$term,
      est = th$estimate,
      se = th$std_error,
      p = th$p_value
    )
  )
  # glmmTMB 1.1.15.2 on wine.
  pinned <- data.frame(
    term = c("tempwarm", "contactyes", "1|2", "2|3", "3|4", "4|5"),
    est = c(
      3.063000374,
      1.834900569,
      -1.623669485,
      1.513356905,
      4.228520384,
      6.088769341
    ),
    se = c(
      0.5953910071,
      0.5125582679,
      0.6824365664,
      0.6037351315,
      0.8089554663,
      0.9724559564
    ),
    p = c(
      2.682070488e-07,
      3.437431075e-04,
      1.734912784e-02,
      1.218789110e-02,
      1.721557071e-07,
      3.819553720e-10
    )
  )
  n_checked <- 0L
  for (i in seq_len(nrow(pinned))) {
    tm <- pinned$term[i]
    g <- got[got$term == tm, ]
    l <- live[live$term == tm, ]
    expect_identical(nrow(g), 1L, info = tm)
    expect_equal(g$est, l$est, tolerance = 1e-10)
    expect_equal(g$se, l$se, tolerance = 1e-10)
    expect_equal(g$p, l$p, tolerance = 1e-10)
    expect_equal(g$est, pinned$est[i], tolerance = 1e-5)
    expect_equal(g$se, pinned$se[i], tolerance = 1e-5)
    expect_equal(g$p, pinned$p[i], tolerance = 1e-4)
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, nrow(got))
})

test_that("glmmTMB ordinal: the random SD and its Wald CI are glmmTMB's", {
  fit <- .fit_glmmTMB_ordinal()
  vc <- as_regression_frame(fit)$info$random_effects$variance_components
  expect_equal(
    vc$sd,
    unname(attr(glmmTMB::VarCorr(fit)$cond$judge, "stddev")),
    tolerance = 1e-12
  )
  expect_equal(vc$sd, 1.131139594, tolerance = 1e-5)
  # The full Wald table, not parm = "theta_": on an ordinal fit that one
  # returns the first cut-point (glmmTMB 1.1.15.2).
  ci <- stats::confint(fit, method = "Wald")
  row <- "cond.Std.Dev.(Intercept)|judge"
  expect_equal(sqrt(vc$ci_lower), unname(ci[row, 1]), tolerance = 1e-10)
  expect_equal(sqrt(vc$ci_upper), unname(ci[row, 2]), tolerance = 1e-10)
  lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
  expect_identical(lrt$family_label, "cumulative logit regression")
})

test_that("clmm and glmmTMB ordinal agree on wine (cross-engine triangulation)", {
  skip_if_not_installed("ordinal")
  fit_tmb <- .fit_glmmTMB_ordinal()
  fit_clmm <- ordinal::clmm(
    rating ~ temp + contact + (1 | judge),
    data = ordinal::wine
  )
  a <- as_regression_frame(fit_clmm)
  b <- as_regression_frame(fit_tmb)
  key <- function(fr) {
    k <- fr$coefs[!fr$coefs$is_ref, ]
    th <- fr$info$extras$thresholds
    data.frame(
      term = c(k$term, th$term),
      est = c(k$estimate, th$estimate),
      se = c(k$std_error, th$std_error)
    )
  }
  ka <- key(a)
  kb <- key(b)[match(ka$term, key(b)$term), ]
  expect_identical(kb$term, ka$term)
  # Both engines maximize the same Laplace likelihood (logLik agree to
  # 3.5e-6); the gaps are their optimizers' stopping points. Measured
  # 2026-10-09 (ordinal 2026.7.26, glmmTMB 1.1.15.2): estimates 1.6e-5,
  # SEs 2.7e-5, random SD 7.0e-6. Pinned just above, at 5e-5.
  expect_lt(max(abs(ka$est - kb$est)), 5e-5)
  expect_lt(max(abs(ka$se - kb$se)), 5e-5)
  va <- a$info$random_effects$variance_components
  vb <- b$info$random_effects$variance_components
  expect_lt(abs(va$sd - vb$sd), 5e-5)
  expect_lt(max(abs(sqrt(va$ci_upper) - sqrt(vb$ci_upper))), 5e-4)
})

test_that("insight and spicy agree on the glmmTMB ordinal thresholds (second oracle)", {
  skip_if_not_installed("insight", "1.6.0")
  skip_if_not_installed("glmmTMB", "1.1.15")
  fit <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit)
  th <- fr$info$extras$thresholds
  b <- fr$coefs[!fr$coefs$is_ref, ]
  # A second oracle besides clmm (test above). insight >= 1.6.0 returns the
  # cut-points as conditional parameters, without the fixed intercept, and
  # their delta-method SEs through get_varcov() (parameters 0.29.3 does not:
  # its standard_error() recycles the slopes' SEs). Unlike clmm it is not
  # another engine: its cut-points are glmmTMB::family_params(), and their
  # SEs apply glmmTMB's Jacobian of the softmax map to vcov(fit, full = TRUE).
  # Measured 2026-10-14 (insight 1.6.0, glmmTMB 1.1.15.2): a gap of 0 on
  # every estimate and SE, slopes included. Pinned at 1e-12, which leaves
  # room for another BLAS.
  gp <- insight::get_parameters(fit, component = "conditional")
  se <- sqrt(diag(insight::get_varcov(fit, component = "conditional")))
  expect_setequal(gp$Parameter, c(th$term, b$term))
  i <- match(th$term, gp$Parameter)
  expect_equal(th$estimate, gp$Estimate[i], tolerance = 1e-12)
  expect_equal(th$std_error, unname(se[th$term]), tolerance = 1e-12)
  j <- match(b$term, gp$Parameter)
  expect_equal(b$estimate, gp$Estimate[j], tolerance = 1e-12)
  expect_equal(b$std_error, unname(se[b$term]), tolerance = 1e-12)
})

test_that("clmm (several random terms) and glmmTMB ordinal agree on the RE rows", {
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("ordinal")
  set.seed(1)
  d <- expand.grid(a = factor(1:12), b = factor(1:10), rep = 1:3)
  ua <- stats::rnorm(12, 0, 1)
  ub <- stats::rnorm(10, 0, 0.7)
  d$x <- stats::rnorm(nrow(d))
  eta <- 0.8 * d$x + ua[d$a] + ub[d$b]
  d$y <- cut(
    eta + stats::rlogis(nrow(d)),
    c(-Inf, -1, 0.5, 2, Inf),
    ordered_result = TRUE
  )
  fit_clmm <- ordinal::clmm(y ~ x + (1 | a) + (1 | b), data = d)
  fit_tmb <- glmmTMB::glmmTMB(
    y ~ x + (1 | a) + (1 | b),
    data = d,
    family = glmmTMB::ordinal()
  )
  # With two random terms clmm optimizes the SDs themselves, not their
  # logs: the ST rows of vcov() are carried to the log scale by the delta
  # method, and the rows then match glmmTMB's (measured gap 3e-7).
  st_par <- utils::tail(fit_clmm$optRes$par, 2L)
  expect_equal(unname(st_par), c(fit_clmm$ST$a[1, 1], fit_clmm$ST$b[1, 1]))
  va <- as_regression_frame(fit_clmm)$info$random_effects$variance_components
  vb <- as_regression_frame(fit_tmb)$info$random_effects$variance_components
  expect_identical(va$group, vb$group)
  expect_lt(max(abs(va$sd - vb$sd)), 5e-5)
  expect_lt(max(abs(va$std_error - vb$std_error)), 5e-5)
  expect_lt(max(abs(va$ci_lower - vb$ci_lower)), 5e-5)
})

test_that("glmmTMB ordinal: exponentiate follows the clm rule", {
  fit <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit, exponentiate = TRUE)
  b <- glmmTMB::fixef(fit)$cond[c("tempwarm", "contactyes")]
  k <- fr$coefs[!fr$coefs$is_ref, ]
  expect_equal(k$estimate, unname(exp(b)), tolerance = 1e-10)
  expect_identical(fr$info$extras$exp_header, "OR")
  # cloglog: glmmTMB parametrizes the cumulative cloglog as clm does
  # (the fixed-effects fits coincide), so the hazard ratio is exp(-B).
  fit0 <- .fit_glmmTMB_ordinal("cloglog", re = FALSE)
  clm0 <- ordinal::clm(
    rating ~ temp + contact,
    data = ordinal::wine,
    link = "cloglog"
  )
  expect_equal(
    unname(glmmTMB::fixef(fit0)$cond[-1]),
    unname(clm0$beta),
    tolerance = 1e-5
  )
  fit_cl <- .fit_glmmTMB_ordinal("cloglog")
  fr_cl <- as_regression_frame(fit_cl, exponentiate = TRUE)
  k_cl <- fr_cl$coefs[!fr_cl$coefs$is_ref, ]
  expect_equal(
    k_cl$estimate,
    unname(exp(-glmmTMB::fixef(fit_cl)$cond[c("tempwarm", "contactyes")])),
    tolerance = 1e-10
  )
  expect_identical(fr_cl$info$extras$exp_header, "HR")
  # The title spells the link out, as the clm title does.
  expect_identical(
    fr_cl$info$extras$title_prefix,
    paste(
      "Cumulative complementary log-log mixed-effects regression",
      "(proportional hazards)"
    )
  )
  expect_error(
    table_regression(.fit_glmmTMB_ordinal("probit"), exponentiate = TRUE),
    class = "spicy_invalid_input"
  )
})

test_that("glmmTMB ordinal: AME, robust vcov and standardized are refused", {
  fit <- .fit_glmmTMB_ordinal()
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = ~judge),
    class = "spicy_unsupported_vcov"
  )
  # CR0 too: glmmTMB's sandwich does not cover the cut-points.
  expect_identical(spicy:::.robust_vcov_support(fit), "classical")
  err <- expect_error(
    table_regression(fit, vcov = "CR0"),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(err), "ordinal family", fixed = TRUE)
  expect_error(
    table_regression(fit, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
})

test_that("glmmTMB ordinal: the partial chi-square skips the fixed intercept", {
  fit <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  z <- summary(fit)$coefficients$cond[, "z value"]
  expect_equal(pc$estimate, unname(z^2), tolerance = 1e-8)
})

test_that("glmmTMB ordinal: an intercept-only fit renders, alone and as Model 1 of a hierarchy", {
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("ordinal")
  # Without a predictor the dropped fixed intercept left a zero-row
  # coefficient frame whose parent_var was logical: spicy_invalid_frame.
  fit0 <- glmmTMB::glmmTMB(
    rating ~ 1 + (1 | judge),
    data = ordinal::wine,
    family = glmmTMB::ordinal()
  )
  fit1 <- .fit_glmmTMB_ordinal()
  fr <- as_regression_frame(fit0)
  expect_identical(nrow(fr$coefs), 0L)
  expect_identical(nrow(fr$info$extras$thresholds), 4L)
  expect_s3_class(
    table_regression(list(fit0, fit1), nested = TRUE),
    "spicy_regression_table"
  )
  nested <- spicy:::compute_nested_comparisons(list(fit0, fit1))
  oracle <- stats::anova(fit0, fit1)
  expect_equal(nested$lrt_change[1], oracle[["Chisq"]][2], tolerance = 1e-8)
  expect_equal(nested$p_change[1], oracle[["Pr(>Chisq)"]][2], tolerance = 1e-8)
})

test_that("snapshot: glmmTMB ordinal table", {
  fit <- .fit_glmmTMB_ordinal()
  txt <- capture.output(print(table_regression(fit)))
  expect_snapshot(cat(paste(sub("[ \t]+$", "", txt), collapse = "\n")))
})


# ---- Dispersion fit statistics by family ----------------------------------
# glmmTMB's sigma() is the residual SD only for gaussian (1/sqrt(shape)
# for Gamma); elsewhere it is the family's own dispersion parameter
# (?glmmTMB::sigma.glmmTMB). sigma() is the oracle of every cell.

.fit_glmmTMB_salamanders <- function(family, ...) {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    data = glmmTMB::Salamanders,
    family = family,
    ...
  )
}

.fit_glmmTMB_beta <- function(...) {
  skip_if_not_installed("glmmTMB")
  set.seed(11)
  d <- data.frame(g = factor(rep(1:15, each = 12)), x = rnorm(180))
  mu <- stats::plogis(0.2 + 0.5 * d$x + stats::rnorm(15, sd = 0.4)[d$g])
  d$p <- stats::rbeta(180, mu * 8, (1 - mu) * 8)
  glmmTMB::glmmTMB(
    p ~ x + (1 | g),
    data = d,
    family = glmmTMB::beta_family(),
    ...
  )
}

test_that("glmmTMB nbinom2: theta and alpha = 1/theta, sigma blank", {
  fit <- .fit_glmmTMB_salamanders(glmmTMB::nbinom2)
  fs <- as_regression_frame(fit)$info$fit_stats
  expect_equal(fs$theta, stats::sigma(fit), tolerance = 1e-10)
  expect_equal(fs$alpha, 1 / stats::sigma(fit), tolerance = 1e-10)
  expect_true(is.na(fs$sigma))
  expect_true(is.na(fs$phi))
  tbl <- table_regression(fit, show_fit_stats = c("theta", "alpha"))
  out <- paste(utils::capture.output(print(tbl)), collapse = "\n")
  expect_match(
    out,
    paste0(
      "θ \\(dispersion\\)\\s+│\\s+",
      sprintf("%.2f", stats::sigma(fit))
    )
  )
})

test_that("glmmTMB beta: phi = sigma(fit), sigma blank", {
  fit <- .fit_glmmTMB_beta()
  fs <- as_regression_frame(fit)$info$fit_stats
  expect_equal(fs$phi, stats::sigma(fit), tolerance = 1e-10)
  expect_true(is.na(fs$sigma))
  expect_true(is.na(fs$theta))
  expect_no_error(table_regression(fit, show_fit_stats = "phi"))
})

test_that("glmmTMB nbinom1: delta = sigma(fit), the other cells blank", {
  fit <- .fit_glmmTMB_salamanders(glmmTMB::nbinom1)
  fs <- as_regression_frame(fit)$info$fit_stats
  # ?glmmTMB::sigma.glmmTMB: for nbinom1 the variance is mu(1 + sigma(fit)).
  expect_equal(fs$delta, stats::sigma(fit), tolerance = 1e-10)
  expect_true(is.na(fs$sigma))
  expect_true(is.na(fs$theta))
  expect_true(is.na(fs$alpha))
  expect_true(is.na(fs$phi))
  expect_identical(fit_stat_label("delta"), "δ (NB1 dispersion)")
  tbl <- table_regression(fit, show_fit_stats = c("nobs", "delta"))
  out <- paste(utils::capture.output(print(tbl)), collapse = "\n")
  expect_match(
    out,
    paste0(
      "δ \\(NB1 dispersion\\)\\s+│\\s+",
      sprintf("%.2f", stats::sigma(fit))
    )
  )
  # theta / alpha are NB2's and phi is beta's: refused when no model in
  # the table has them.
  expect_error(
    table_regression(fit, show_fit_stats = "theta"),
    "NB2",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_fit_stats = "phi"),
    class = "spicy_invalid_input"
  )
  # A LaTeX table sets the delta in math, as the other Greek letters.
  expect_identical(
    spicy:::.spicy_latex_unicode("δ (NB1 dispersion)"),
    "\\ensuremath{\\delta} (NB1 dispersion)"
  )
})

test_that("NB1 beside NB2: each dispersion row only in its own column", {
  fit1 <- .fit_glmmTMB_salamanders(glmmTMB::nbinom1)
  fit2 <- .fit_glmmTMB_salamanders(glmmTMB::nbinom2)
  tbl <- table_regression(
    list(NB1 = fit1, NB2 = fit2),
    show_fit_stats = c("theta", "alpha", "delta")
  )
  df <- as.data.frame(tbl)
  row <- function(tk) df[df$variable == tk & df$.row_role == "fit_stat", ]
  expect_equal(row("delta")[["NB1: B"]], stats::sigma(fit1), tolerance = 1e-10)
  expect_equal(row("theta")[["NB2: B"]], stats::sigma(fit2), tolerance = 1e-10)
  expect_equal(
    row("alpha")[["NB2: B"]],
    1 / stats::sigma(fit2),
    tolerance = 1e-10
  )
  expect_true(is.na(row("delta")[["NB2: B"]]))
  expect_true(is.na(row("theta")[["NB1: B"]]))
  expect_true(is.na(row("alpha")[["NB1: B"]]))
  # A blank cell prints as the undefined en-dash, in its own column.
  out <- utils::capture.output(print(tbl))
  delta_line <- grep("NB1 dispersion", out, value = TRUE)
  expect_match(
    delta_line,
    paste0(sprintf("%.2f", stats::sigma(fit1)), "\\s+–\\s*$")
  )
  # delta needs an NB1 model in the table.
  expect_error(
    table_regression(fit2, show_fit_stats = "delta"),
    "NB1",
    class = "spicy_invalid_input"
  )
})

test_that("glmmTMB poisson and binomial keep sigma = 1, as glm and glmer do", {
  fit <- .fit_glmmTMB_salamanders(stats::poisson)
  expect_equal(as_regression_frame(fit)$info$fit_stats$sigma, 1)
  fit_b <- .fit_glmmTMB_binom()
  expect_equal(as_regression_frame(fit_b)$info$fit_stats$sigma, 1)
  # The zero-truncated Poisson fixes it too.
  fit_t <- .fit_glmmTMB_salamanders(glmmTMB::truncated_poisson, zi = ~1)
  expect_equal(stats::sigma(fit_t), 1)
  expect_equal(as_regression_frame(fit_t)$info$fit_stats$sigma, 1)
})

test_that("glmmTMB tweedie: sigma is the square root of its dispersion", {
  fit <- .fit_glmmTMB_salamanders(glmmTMB::tweedie)
  fs <- as_regression_frame(fit)$info$fit_stats
  # sigma() is phi in Var = phi * mu^p, the GLM dispersion: the glm rule
  # takes its square root.
  expect_equal(fs$sigma, sqrt(stats::sigma(fit)), tolerance = 1e-10)
  expect_true(all(is.na(c(fs$theta, fs$alpha, fs$delta, fs$phi))))
})

test_that("glmmTMB betabinomial and ordbeta: phi = sigma(fit), sigma blank", {
  skip_if_not_installed("glmmTMB")
  set.seed(3)
  d <- data.frame(g = factor(rep(1:20, each = 10)), x = stats::rnorm(200))
  p <- stats::plogis(0.3 + 0.4 * d$x + stats::rnorm(20, sd = 0.3)[d$g])
  d$y <- stats::rbinom(200, 20, stats::rbeta(200, p * 5, (1 - p) * 5))
  fit_bb <- glmmTMB::glmmTMB(
    cbind(y, 20 - y) ~ x + (1 | g),
    data = d,
    family = glmmTMB::betabinomial()
  )
  fs <- as_regression_frame(fit_bb)$info$fit_stats
  expect_equal(fs$phi, stats::sigma(fit_bb), tolerance = 1e-10)
  expect_true(is.na(fs$sigma))
  expect_no_error(table_regression(fit_bb, show_fit_stats = "phi"))
  # ordbeta: ?sigma.glmmTMB sends it to the beta entry ("see details for
  # beta"), the precision of its continuous part.
  d$p <- stats::rbeta(200, p * 6, (1 - p) * 6)
  d$p[1:15] <- 0
  d$p[16:30] <- 1
  fit_ob <- glmmTMB::glmmTMB(
    p ~ x + (1 | g),
    data = d,
    family = glmmTMB::ordbeta()
  )
  fs_ob <- as_regression_frame(fit_ob)$info$fit_stats
  expect_equal(fs_ob$phi, stats::sigma(fit_ob), tolerance = 1e-10)
  expect_true(is.na(fs_ob$sigma))
})

test_that("glmmTMB modeled dispersion: cells blank, theta and phi refused", {
  fit <- .fit_glmmTMB_salamanders(glmmTMB::nbinom2, dispformula = ~mined)
  fs <- as_regression_frame(fit)$info$fit_stats
  expect_true(all(is.na(c(fs$sigma, fs$theta, fs$alpha))))
  expect_error(
    table_regression(fit, show_fit_stats = "theta"),
    "constant dispersion",
    class = "spicy_invalid_input"
  )
  fit_b <- .fit_glmmTMB_beta(dispformula = ~x)
  expect_true(is.na(as_regression_frame(fit_b)$info$fit_stats$phi))
  expect_error(
    table_regression(fit_b, show_fit_stats = "phi"),
    "constant precision",
    class = "spicy_invalid_input"
  )
  fit_1 <- .fit_glmmTMB_salamanders(glmmTMB::nbinom1, dispformula = ~mined)
  expect_true(is.na(as_regression_frame(fit_1)$info$fit_stats$delta))
  expect_error(
    table_regression(fit_1, show_fit_stats = "delta"),
    "constant dispersion",
    class = "spicy_invalid_input"
  )
})

test_that("a residual SD that varies has no Residual row and no ICC", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  set.seed(8)
  d <- data.frame(g = gl(20, 10), x = rnorm(200), v = runif(200, -1, 1))
  d$y <- d$x + rnorm(20)[d$g] + rnorm(200, 0, exp(d$v))
  re <- function(dispformula) {
    fit <- glmmTMB::glmmTMB(y ~ x + (1 | g), d, dispformula = dispformula)
    out <- as.data.frame(table_regression(fit, output = "long"))
    expect_true("re::g::(Intercept)" %in% out$term)
    as_regression_frame(fit)$info$random_effects
  }
  constant <- re(~1)
  expect_identical(constant$variance_components$group, c("g", "Residual"))
  expect_true(is.finite(constant$icc))
  # sigma() is NA, then that of an offset of 0, then numeric(0).
  for (dispformula in list(~v, ~ offset(v), ~ 0 + offset(v))) {
    got <- re(dispformula)
    expect_identical(got$variance_components$group, "g")
    expect_true(is.na(got$icc))
  }
})

test_that("a Gaussian fit with a log link has a Residual row and no ICC", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  d <- withr::with_seed(2, {
    d <- data.frame(id = gl(40, 10), x = stats::rnorm(400))
    u <- stats::rnorm(40, sd = 0.4)
    d$y <- exp(1 + 0.3 * d$x + u[d$id]) + stats::rnorm(400, sd = 0.5)
    d
  })
  link <- stats::gaussian("log")
  tmb <- function(...) {
    glmmTMB::glmmTMB(y ~ x + (1 | id), d, family = link, ...)
  }
  fit <- tmb()
  # The parameter of the residual is the log of its standard deviation.
  par <- summary(fit$sdr, "fixed")["betadisp", ]
  rows <- as.data.frame(table_regression(fit, output = "long"))
  row <- rows[rows$term == "re::Residual::", ]
  expect_identical(nrow(row), 1L)
  expect_equal(row$estimate, stats::sigma(fit), tolerance = 1e-10)
  expect_equal(row$std.error, row$estimate * par[[2L]], tolerance = 1e-6)
  expect_equal(
    c(row$conf.low, row$conf.high),
    exp(par[[1L]] + c(-1, 1) * stats::qnorm(0.975) * par[[2L]]),
    tolerance = 1e-6
  )
  # That variance is on the scale of y and the one of the groups on the log
  # scale, so no ICC adds them. The same model by glmer() has the same rows.
  twin <- lme4::glmer(y ~ x + (1 | id), d, family = link)
  for (f in list(fit, twin)) {
    re <- as_regression_frame(f)$info$random_effects
    expect_identical(re$variance_components$group, c("id", "Residual"))
    expect_equal(re$variance_components$sd[[2L]], stats::sigma(f))
    expect_true(is.na(re$icc))
  }
  # One residual SD per row: no row for it.
  re <- as_regression_frame(tmb(dispformula = ~x))$info$random_effects
  expect_identical(re$variance_components$group, "id")
  expect_true(is.na(re$icc))
})

test_that("dispersion covariates refuse a token only for its own family", {
  # A gaussian glmmTMB with a dispformula beside an NB2 fit: theta is
  # still one number for the NB2 column.
  fit_nb <- .fit_glmmTMB_salamanders(glmmTMB::nbinom2)
  fit_g <- .fit_glmmTMB_salamanders(stats::gaussian, dispformula = ~mined)
  tbl <- table_regression(
    list(NB2 = fit_nb, Gaussian = fit_g),
    show_fit_stats = c("nobs", "theta")
  )
  df <- as.data.frame(tbl)
  theta <- df[df$variable == "theta", ]
  expect_equal(theta[["NB2: B"]], stats::sigma(fit_nb), tolerance = 1e-10)
  expect_true(is.na(theta[["Gaussian: B"]]))
  # The NB2 fit with dispersion covariates is still refused, whatever
  # stands beside it.
  fit_nb_d <- .fit_glmmTMB_salamanders(glmmTMB::nbinom2, dispformula = ~mined)
  expect_error(
    table_regression(list(fit_nb, fit_nb_d), show_fit_stats = "theta"),
    "constant dispersion",
    class = "spicy_invalid_input"
  )
})

test_that("glmmTMB hurdle: title names the count family, null LRT too", {
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    zi = ~1,
    data = glmmTMB::Salamanders,
    family = glmmTMB::truncated_nbinom2
  )
  fr <- as_regression_frame(fit)
  expect_identical(
    fr$info$extras$title_prefix,
    "Negative-binomial hurdle mixed-effects regression"
  )
  expect_equal(fr$info$fit_stats$theta, stats::sigma(fit), tolerance = 1e-10)
  note <- attr(table_regression(fit), "note")
  # The null keeps the zero part (the hurdle model without the random
  # effect), and is named so.
  expect_match(
    note,
    "LR test vs negative-binomial hurdle regression, ",
    fixed = TRUE
  )
  expect_no_match(note, "truncated", fixed = TRUE)
  # The zi part is the zero hurdle, which glmmTMB models as Pr(y = 0).
  blk <- fr$info$extras$component_blocks[[1L]]
  expect_identical(blk$label, "Zero hurdle, Pr(y = 0)")
  expect_match(
    note,
    nb("Zero hurdle, Pr(y = 0) component: log-odds of a zero count."),
    fixed = TRUE
  )
  expect_no_match(note, "structural", fixed = TRUE)
  # A zero-inflated (non-truncated) fit keeps its Zero-inflation block.
  zi <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    zi = ~1,
    data = glmmTMB::Salamanders,
    family = stats::poisson
  )
  expect_identical(
    as_regression_frame(zi)$info$extras$component_blocks[[1L]]$label,
    "Zero-inflation"
  )
})

test_that("every glmmTMB null-model key exists in English and French", {
  keys <- unname(.GLMMTMB_NULL_KEYS)
  expect_true(all(keys %in% names(.spicy_strings)))
  expect_true(all(keys %in% names(.spicy_strings_fr)))
  # Every labeled family but the ones with their own arm has a key.
  own_arm <- c("poisson", "inverse.gaussian")
  expect_setequal(
    c(names(.GLMMTMB_NULL_KEYS), own_arm),
    names(.GLMMTMB_FAMILY_LABELS)
  )
})

# ---- Hurdle-Gamma, two-part nulls, fits without random effects ------------

test_that("glmmTMB ziGamma with a zi formula is a hurdle model", {
  skip_if_not_installed("glmmTMB")
  set.seed(20261104)
  n <- 400
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(sprintf("g%02d", 1:20), n, replace = TRUE))
  )
  u <- stats::rnorm(20, sd = 0.4)[as.integer(d$g)]
  mu <- exp(0.5 + 0.3 * d$x + u)
  d$y <- ifelse(
    stats::runif(n) < 0.3,
    0,
    stats::rgamma(n, shape = 2, rate = 2 / mu)
  )
  fit <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    ziformula = ~1,
    data = d,
    family = glmmTMB::ziGamma(link = "log")
  )
  # A Gamma has no zeros, so the zi part models them all: with an
  # intercept-only zi formula its estimate is the empirical log-odds of a
  # zero (an oracle by hand).
  expect_equal(
    unname(glmmTMB::fixef(fit)$zi),
    stats::qlogis(mean(d$y == 0)),
    tolerance = 1e-5
  )
  fr <- as_regression_frame(fit)
  expect_identical(
    fr$info$extras$title_prefix,
    "Gamma hurdle mixed-effects regression"
  )
  expect_identical(
    fr$info$extras$component_blocks[[1L]]$label,
    "Zero hurdle, Pr(y = 0)"
  )
  note <- attr(table_regression(fit), "note")
  # The response is continuous: its zero is a value, not a count.
  expect_match(
    note,
    nb("Zero hurdle, Pr(y = 0) component: log-odds of a zero."),
    fixed = TRUE
  )
  expect_no_match(note, "structural", fixed = TRUE)
  expect_match(note, "LR test vs gamma hurdle regression, ", fixed = TRUE)
  # Without the random intercept, the fixed-effects title of the family.
  fit0 <- glmmTMB::glmmTMB(
    y ~ x,
    ziformula = ~1,
    data = d,
    family = glmmTMB::ziGamma(link = "log")
  )
  expect_identical(
    as_regression_frame(fit0)$info$extras$title_prefix,
    "Gamma hurdle regression"
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    attr(table_regression(fit), "title"),
    "R\u00e9gression gamma \u00e0 effets mixtes (mod\u00e8le hurdle)\u00a0: y"
  )
})

test_that("glmmTMB lognormal and beta_family with a zi formula are hurdle models", {
  skip_if_not_installed("glmmTMB")
  set.seed(20261105)
  n <- 400
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(sprintf("g%02d", 1:20), n, replace = TRUE))
  )
  u <- stats::rnorm(20, sd = 0.4)[as.integer(d$g)]
  zero <- stats::runif(n) < 0.3
  d$y_ln <- ifelse(zero, 0, stats::rlnorm(n, 0.5 + 0.3 * d$x + u, 0.6))
  d$y_b <- ifelse(zero, 0, stats::plogis(0.2 * d$x + u + stats::rnorm(n)))
  cases <- list(
    list(y = "y_ln", family = glmmTMB::lognormal(), head = "Log-normal"),
    list(y = "y_b", family = glmmTMB::beta_family(), head = "Beta")
  )
  for (cs in cases) {
    f_re <- stats::as.formula(paste(cs$y, "~ x + (1 | g)"))
    f_fe <- stats::as.formula(paste(cs$y, "~ x"))
    fit <- suppressWarnings(glmmTMB::glmmTMB(
      f_re,
      ziformula = ~1,
      data = d,
      family = cs$family
    ))
    fit0 <- suppressWarnings(glmmTMB::glmmTMB(
      f_fe,
      ziformula = ~1,
      data = d,
      family = cs$family
    ))
    # The density has no mass at zero, so the zi part models every zero:
    # with an intercept-only zi formula its estimate is the empirical
    # log-odds of a zero (an oracle by hand).
    for (m in list(fit, fit0)) {
      expect_equal(
        unname(glmmTMB::fixef(m)$zi),
        stats::qlogis(mean(d[[cs$y]] == 0)),
        tolerance = 1e-4,
        label = cs$head
      )
    }
    fr <- as_regression_frame(fit)
    expect_identical(
      fr$info$extras$title_prefix,
      paste(cs$head, "hurdle mixed-effects regression")
    )
    expect_identical(
      as_regression_frame(fit0)$info$extras$title_prefix,
      paste(cs$head, "hurdle regression")
    )
    expect_identical(
      fr$info$extras$component_blocks[[1L]]$label,
      "Zero hurdle, Pr(y = 0)"
    )
    note <- attr(table_regression(fit), "note")
    expect_match(
      note,
      nb("Zero hurdle, Pr(y = 0) component: log-odds of a zero."),
      fixed = TRUE
    )
    expect_no_match(note, "structural", fixed = TRUE)
    expect_match(
      note,
      paste0("LR test vs ", tolower(cs$head), " hurdle regression, "),
      fixed = TRUE
    )
    fr_title <- withr::with_options(
      list(spicy.language = "fr"),
      attr(table_regression(fit0), "title")
    )
    expect_match(fr_title, "^R\u00e9gression .* \\(mod\u00e8le hurdle\\)")
  }
})

test_that("the null of a two-part glmmTMB fit keeps its zero part, and its name", {
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  ll <- function(m) as.numeric(stats::logLik(m))
  cases <- list(
    list(
      family = glmmTMB::truncated_poisson,
      en = "Poisson hurdle regression",
      fr = "r\u00e9gression de Poisson (mod\u00e8le hurdle)"
    ),
    list(
      family = glmmTMB::truncated_nbinom2,
      en = "negative-binomial hurdle regression",
      fr = "r\u00e9gression binomiale n\u00e9gative (mod\u00e8le hurdle)"
    ),
    list(
      family = stats::poisson,
      en = "zero-inflated Poisson regression",
      fr = "r\u00e9gression de Poisson (inflation de z\u00e9ros)"
    ),
    list(
      family = glmmTMB::nbinom2,
      en = "zero-inflated negative-binomial regression",
      fr = "r\u00e9gression binomiale n\u00e9gative (inflation de z\u00e9ros)"
    ),
    # NB1: the French null is written as the French two-part title writes
    # it, "binomiale negative NB1 (...)", without a second parenthesis.
    list(
      family = glmmTMB::nbinom1,
      en = "zero-inflated negative-binomial (NB1) regression",
      fr = "r\u00e9gression binomiale n\u00e9gative NB1 (inflation de z\u00e9ros)"
    ),
    list(
      family = glmmTMB::truncated_nbinom1,
      en = "negative-binomial (NB1) hurdle regression",
      fr = "r\u00e9gression binomiale n\u00e9gative NB1 (mod\u00e8le hurdle)"
    )
  )
  for (cs in cases) {
    full <- glmmTMB::glmmTMB(
      count ~ mined + (1 | site),
      ziformula = ~mined,
      data = d,
      family = cs$family
    )
    # The oracle: the same two-part model refitted without the random
    # intercept, by glmmTMB.
    null <- glmmTMB::glmmTMB(
      count ~ mined,
      ziformula = ~mined,
      data = d,
      family = cs$family
    )
    fr <- as_regression_frame(full)
    lrt <- fr$info$random_effects$null_lrt
    expect_equal(lrt$chi2, 2 * (ll(full) - ll(null)), tolerance = 1e-6)
    expect_identical(lrt$family_label, cs$en)
    line_en <- spicy:::.format_random_effects_for_frame(fr, ".")
    expect_match(line_en, paste0("LR test vs ", cs$en, ", "), fixed = TRUE)
    line_fr <- withr::with_options(
      list(spicy.language = "fr"),
      spicy:::.format_random_effects_for_frame(fr, ",")
    )
    expect_match(line_fr, paste0("contre la ", cs$fr, ", "), fixed = TRUE)
    expect_no_match(line_fr, "(NB1) (", fixed = TRUE)
  }
  # A zero-inflated Gaussian is named as its title names it: linear.
  set.seed(3)
  dg <- data.frame(
    x = stats::rnorm(200),
    g = factor(sample(letters[1:8], 200, replace = TRUE))
  )
  dg$y <- ifelse(
    stats::runif(200) < 0.2,
    0,
    2 + dg$x + stats::rnorm(200) + stats::rnorm(8)[as.integer(dg$g)]
  )
  zg <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    ziformula = ~1,
    data = dg,
    family = stats::gaussian
  )
  fr <- as_regression_frame(zg)
  expect_identical(
    fr$info$extras$title_prefix,
    "Zero-inflated linear mixed-effects regression"
  )
  expect_identical(
    fr$info$random_effects$null_lrt$family_label,
    "zero-inflated linear regression"
  )
  # The family word of a note: the English head lowercased as in a title,
  # or the word the French titles compose with; a family the language has
  # no word for keeps its English word.
  expect_identical(
    spicy:::.title_family_word("Negative-binomial", "en"),
    "negative-binomial"
  )
  expect_identical(spicy:::.title_family_word("Poisson", "fr"), "de Poisson")
  expect_identical(spicy:::.title_family_word("Foo-bar", "fr"), "foo-bar")
})

test_that("the null of a glmmTMB fit has no random effect in any part", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  tmb <- function(...) glmmTMB::glmmTMB(..., data = d)
  # Each fit, the same model without its random effects, the number of their
  # parameters and the name of the null.
  cases <- list(
    zi = list(
      tmb(
        count ~ mined + (1 | site),
        ziformula = ~ mined + (1 | site),
        family = stats::poisson
      ),
      tmb(count ~ mined, ziformula = ~mined, family = stats::poisson),
      2L,
      "zero-inflated Poisson regression"
    ),
    hurdle = list(
      tmb(
        count ~ mined + (1 | site),
        ziformula = ~ poly(cover, 2) + (1 | site) + (1 | spp),
        family = glmmTMB::truncated_poisson
      ),
      tmb(
        count ~ mined,
        ziformula = ~ poly(cover, 2),
        family = glmmTMB::truncated_poisson
      ),
      3L,
      "Poisson hurdle regression"
    ),
    disp = list(
      tmb(
        count ~ mined + (1 | site),
        dispformula = ~ (1 | spp),
        family = glmmTMB::nbinom2
      ),
      tmb(count ~ mined, family = glmmTMB::nbinom2),
      2L,
      "negative-binomial regression"
    )
  )
  for (nm in names(cases)) {
    cs <- cases[[nm]]
    want <- 2 *
      as.numeric(stats::logLik(cs[[1L]]) - stats::logLik(cs[[2L]]))
    lrt <- as_regression_frame(cs[[1L]])$info$random_effects$null_lrt
    expect_equal(lrt$chi2, want, tolerance = 1e-6, label = nm)
    expect_identical(lrt$df, cs[[3L]], label = nm)
    expect_match(
      attr(table_regression(cs[[1L]]), "note"),
      sprintf(
        nb("LR test vs %s, \u03c7\u0304\u00b2(%d) = %.2f, p"),
        cs[[4L]],
        cs[[3L]],
        want
      ),
      fixed = TRUE,
      label = nm
    )
  }
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(cases$zi[[1L]]), "note"),
    nb("contre la r\u00e9gression de Poisson (inflation de z\u00e9ros), "),
    fixed = TRUE
  )
})

test_that("a part of a glmmTMB fit can have random effects alone", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  lr <- function(fit, null) 2 * (as.numeric(stats::logLik(fit)) - null)
  # Without them, a zero of `ziformula = ~ 0 + (1 | site)` is structural with
  # probability 1/2.
  d <- glmmTMB::Salamanders
  fit <- glmmTMB::glmmTMB(
    count ~ mined,
    d,
    family = stats::poisson(),
    ziformula = ~ 0 + (1 | site)
  )
  X <- stats::model.matrix(~mined, d)
  loglik <- function(b) {
    p <- stats::dpois(d$count, exp(drop(X %*% b)))
    sum(log((p + (d$count == 0)) / 2))
  }
  null <- stats::optim(
    c(0, 0),
    loglik,
    method = "BFGS",
    control = list(fnscale = -1, reltol = 1e-14)
  )
  lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
  expect_gt(lr(fit, null$value), 1)
  expect_equal(lrt$chi2, lr(fit, null$value), tolerance = 1e-5)
  expect_identical(lrt$df, 1L)
  tab <- table_regression(fit)
  expect_identical(
    attr(tab, "title"),
    "Zero-inflated Poisson mixed-effects regression: count"
  )
  expect_match(
    attr(tab, "note"),
    "LR test vs zero-inflated Poisson regression, ",
    fixed = TRUE
  )
  # And the residual SD of `dispformula = ~ 0 + (1 | g)` is 1.
  d <- withr::with_seed(2, {
    d <- data.frame(g = gl(20, 10), x = stats::rnorm(200))
    d$y <- d$x + stats::rnorm(200, sd = exp(stats::rnorm(20, sd = 0.6))[d$g])
    d
  })
  fit <- glmmTMB::glmmTMB(y ~ x, d, dispformula = ~ 0 + (1 | g))
  ols <- stats::fitted(stats::lm(y ~ x, d))
  null <- sum(stats::dnorm(d$y, ols, log = TRUE))
  lrt <- as_regression_frame(fit)$info$random_effects$null_lrt
  expect_gt(lr(fit, null), 1)
  expect_equal(lrt$chi2, lr(fit, null), tolerance = 1e-6)
})

test_that("a glmmTMB fit without random effects takes the fixed-effects title", {
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  title_of <- function(fit) as_regression_frame(fit)$info$extras$title_prefix
  pois <- glmmTMB::glmmTMB(count ~ mined, data = d, family = stats::poisson)
  # One method, one title: the oracle is the title of the same model fitted
  # by stats::glm(), or by ordinal::clm() for the ordinal family.
  glm_fit <- stats::glm(count ~ mined, data = d, family = stats::poisson)
  expect_identical(title_of(pois), title_of(glm_fit))
  expect_identical(title_of(pois), "Poisson regression")
  expect_identical(
    attr(table_regression(list(glm_fit, pois)), "title"),
    "Poisson regression comparison: count"
  )
  w <- ordinal::wine
  ord <- glmmTMB::glmmTMB(
    rating ~ temp + contact,
    data = w,
    family = glmmTMB::ordinal("logit")
  )
  expect_identical(
    title_of(ord),
    title_of(ordinal::clm(rating ~ temp + contact, data = w))
  )
  # A two-part model takes the title of the same model fitted by pscl, and
  # a pscl and glmmTMB pair of it the family title of a comparison.
  hu <- glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~mined,
    data = d,
    family = glmmTMB::truncated_poisson
  )
  p_hu <- pscl::hurdle(count ~ mined | mined, data = d, dist = "poisson")
  expect_identical(title_of(hu), title_of(p_hu))
  expect_identical(
    attr(table_regression(list(p_hu, hu)), "title"),
    paste0(title_of(p_hu), " comparison: count")
  )
  zi <- glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~mined,
    data = d,
    family = glmmTMB::nbinom2
  )
  p_zi <- pscl::zeroinfl(count ~ mined | mined, data = d, dist = "negbin")
  expect_identical(title_of(zi), title_of(p_zi))
  expect_identical(
    attr(table_regression(list(p_zi, zi)), "title"),
    paste0(title_of(p_zi), " comparison: count")
  )
  # NB1 keeps one pair of parentheses.
  zi1 <- glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~mined,
    data = d,
    family = glmmTMB::nbinom1
  )
  expect_identical(
    title_of(zi1),
    "Zero-inflated negative-binomial (NB1) regression"
  )
  tr <- glmmTMB::glmmTMB(
    count ~ mined,
    data = d[d$count > 0, ],
    family = glmmTMB::truncated_poisson
  )
  expect_identical(title_of(tr), "Zero-truncated Poisson regression")
  # No random term: no random-effects test either.
  expect_no_match(attr(table_regression(hu), "note"), "LR test", fixed = TRUE)
  # A random intercept in the zi formula alone still makes a mixed model.
  zi_re <- glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~ (1 | site),
    data = d,
    family = stats::poisson
  )
  expect_identical(
    title_of(zi_re),
    "Zero-inflated Poisson mixed-effects regression"
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    attr(table_regression(hu), "title"),
    "R\u00e9gression de Poisson (mod\u00e8le hurdle)\u00a0: count"
  )
  expect_identical(
    attr(table_regression(list(p_zi, zi)), "title"),
    paste0(
      "R\u00e9gression binomiale n\u00e9gative (inflation de z\u00e9ros) ",
      "\u2014 comparaison de mod\u00e8les\u00a0: count"
    )
  )
  expect_identical(
    attr(table_regression(zi1), "title"),
    paste0(
      "R\u00e9gression binomiale n\u00e9gative NB1 ",
      "(inflation de z\u00e9ros)\u00a0: count"
    )
  )
  expect_identical(
    attr(table_regression(tr), "title"),
    "R\u00e9gression de Poisson tronqu\u00e9e en z\u00e9ro\u00a0: count"
  )
})

test_that("a glmmTMB offset variable gets no AME row", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(4)
  n <- 300
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    id = factor(sample(1:20, n, TRUE)),
    exposure = stats::runif(n, 1, 5)
  )
  d$y <- stats::rpois(n, d$exposure * exp(0.3 * d$x))
  fit <- glmmTMB::glmmTMB(
    y ~ x + g + offset(log(exposure)) + (1 | id),
    data = d,
    family = stats::poisson
  )
  # The marginal AME leaves the offset variable out too.
  co <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
  expect_false("exposure" %in% co$term[co$estimate_type == "ame"])
  # The conditional AME, the one avg_slopes() computes by default.
  local_ame_re("conditional")
  co <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
  a <- co[co$estimate_type == "ame" & !co$is_ref, ]
  at_optimum(fit)
  ame <- function(...) {
    as.data.frame(suppressWarnings(suppressMessages(
      marginaleffects::avg_slopes(fit, ...)
    )))
  }
  expect_true("exposure" %in% ame()$term)
  # The other rows are avg_slopes() over the predictors, unchanged.
  ref <- ame(variables = c("x", "g"))
  key <- ifelse(
    grepl(" - ", ref$contrast, fixed = TRUE),
    paste0(ref$term, sub(" - .*$", "", ref$contrast)),
    ref$term
  )
  expect_setequal(a$term, key)
  i <- match(a$term, key)
  expect_equal(a$estimate, ref$estimate[i], tolerance = 1e-10)
  expect_equal(a$std_error, ref$std.error[i], tolerance = 1e-10)
  # A variable of the zero-inflation formula is a predictor: its row stays.
  # (the data carry no excess zero: the zero part converges poorly)
  zi <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + offset(log(exposure)),
    ziformula = ~exposure,
    data = d,
    family = stats::poisson
  ))
  co <- suppressWarnings(as_regression_frame(zi, show_columns = c("b", "ame")))
  expect_true("exposure" %in% co$coefs$term[co$coefs$estimate_type == "ame"])
})


# ---- ICC of a non-Gaussian fit: that of glmer ----------------------------

.icc_of <- function(fit) {
  as_regression_frame(fit, model_id = "M1")$info$random_effects$icc
}

test_that("a binomial logit glmmTMB fit has the ICC of glmer", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  skip_if_not_installed("performance")
  f <- y ~ trt + (1 | ID)
  tmb <- glmmTMB::glmmTMB(f, data = MASS::bacteria, family = binomial)
  mer <- lme4::glmer(f, data = MASS::bacteria, family = binomial)
  # 0.226998 and 0.227001 (glmmTMB 1.1.15, lme4 2.1.0).
  expect_equal(.icc_of(tmb), .icc_of(mer), tolerance = 1e-3)
  expect_equal(
    .icc_of(tmb),
    performance::icc(tmb, verbose = FALSE)$ICC_adjusted,
    tolerance = 1e-6
  )
  # By hand: the latent variance of the logit is pi^2 / 3.
  v <- glmmTMB::VarCorr(tmb)$cond$ID[1, 1]
  expect_equal(.icc_of(tmb), v / (v + pi^2 / 3), tolerance = 1e-8)
  out <- paste(capture.output(print(table_regression(tmb))), collapse = "\n")
  expect_match(out, "\n ICC ", fixed = TRUE)
})

test_that("a cbind() glmmTMB fit has the ICC of its 0/1 rows, as glmer", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  tmb <- .fit_glmmTMB_binom()
  mer <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial
  )
  expect_equal(.icc_of(tmb), .icc_of(mer), tolerance = 1e-3)
})

test_that("a Poisson log glmmTMB fit has the ICC of glmer", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  skip_if_not_installed("performance")
  f <- y ~ trt + lbase + (1 | subject)
  tmb <- glmmTMB::glmmTMB(f, data = MASS::epil, family = poisson)
  mer <- lme4::glmer(f, data = MASS::epil, family = poisson)
  # 0.697132 and 0.697125 (glmmTMB 1.1.15, lme4 2.1.0).
  expect_equal(.icc_of(tmb), .icc_of(mer), tolerance = 1e-3)
  expect_equal(
    .icc_of(tmb),
    performance::icc(tmb, verbose = FALSE)$ICC_adjusted,
    tolerance = 1e-6
  )
  out <- paste(capture.output(print(table_regression(tmb))), collapse = "\n")
  expect_match(out, "\n ICC ", fixed = TRUE)
})

test_that("a non-Gaussian glmmTMB fit without an ICC stays without one", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  owls <- glmmTMB::Owls
  owls$hour <- factor(floor(owls$ArrivalTime))
  fit <- function(f, ...) glmmTMB::glmmTMB(f, data = owls, ...)
  one <- SiblingNegotiation ~ FoodTreatment + (1 | Nest)
  fits <- list(
    "a family glmer gives no ICC for" = fit(one, family = glmmTMB::nbinom2),
    "zero-inflation" = fit(one, family = poisson, ziformula = ~1),
    "a dispersion formula" = fit(
      one,
      family = glmmTMB::nbinom2,
      dispformula = ~FoodTreatment
    ),
    "a random slope" = fit(
      SiblingNegotiation ~ FoodTreatment + (FoodTreatment | Nest),
      family = poisson
    )
  )
  for (nm in names(fits)) {
    re <- as_regression_frame(fits[[nm]], model_id = "M1")$info$random_effects
    expect_true(is.na(re$icc), info = nm)
    # The note speaks of several grouping factors only.
    expect_true(is.na(re$icc_omitted), info = nm)
  }
  # The refusal of a requested ICC reads the same rule in the registry.
  for (nm in setdiff(names(fits), "a random slope")) {
    expect_false(spicy:::.reg_offers(fits[[nm]], "icc", "fit_stats"), info = nm)
  }
  expect_true(spicy:::.reg_offers(
    fit(one, family = poisson),
    "icc",
    "fit_stats"
  ))
  crossed <- fit(
    SiblingNegotiation ~ FoodTreatment + (1 | Nest) + (1 | hour),
    family = poisson
  )
  re <- as_regression_frame(crossed, model_id = "M1")$info$random_effects
  expect_true(is.na(re$icc))
  expect_identical(re$icc_omitted, "multi_group")
  out <- paste(
    capture.output(print(table_regression(crossed))),
    collapse = "\n"
  )
  expect_no_match(out, "\n ICC ", fixed = TRUE)
  expect_match(out, spicy:::spicy_str("note_icc_multi_group"), fixed = TRUE)
})

test_that("a zero-inflated Gaussian glmmTMB fit has no ICC and no R-squared", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$y <- ifelse(d$Days < 3, 0, d$Reaction)
  fit <- glmmTMB::glmmTMB(y ~ Days + (1 | Subject), data = d, ziformula = ~1)
  info <- as_regression_frame(fit, model_id = "M1")$info
  expect_true(is.na(info$random_effects$icc))
  expect_true(is.na(info$random_effects$icc_omitted))
  expect_true(is.na(info$fit_stats$r2_marginal))
  expect_true(is.na(info$fit_stats$r2_conditional))
  expect_false(spicy:::.reg_offers(fit, "icc", "fit_stats"))
  expect_true(spicy:::.reg_offers(.fit_glmmTMB_gauss(), "icc", "fit_stats"))
  expect_error(
    table_regression(fit, show_fit_stats = c("nobs", "icc")),
    class = "spicy_invalid_input"
  )
})

test_that("a glmmTMB fit without a random effect has no R-squared of Nakagawa", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  owls <- glmmTMB::Owls
  bare <- glmmTMB::glmmTMB(
    SiblingNegotiation ~ FoodTreatment,
    data = owls,
    family = poisson
  )
  re <- glmmTMB::glmmTMB(
    SiblingNegotiation ~ FoodTreatment + (1 | Nest),
    data = owls,
    family = poisson
  )
  stats_of <- function(...) {
    tab <- table_regression(..., output = "data.frame")
    tab[tab$.row_role == "fit_stat", ]
  }
  r2 <- c("r2_marginal", "r2_conditional")
  expect_false(any(c(r2, "icc") %in% stats_of(bare)$variable))
  expect_true(all(c(r2, "icc") %in% stats_of(re)$variable))
  # Beside a mixed model, its cells are empty.
  both <- stats_of(list(bare, re))
  both <- both[both$variable %in% r2, ]
  expect_equal(nrow(both), 2L)
  expect_true(all(is.na(both[["Model 1: B"]])))
  expect_true(all(is.finite(both[["Model 2: B"]])))
  # The registry offers what the table shows, and the refusal says why.
  for (tk in c(r2, "icc", "n_groups")) {
    expect_false(.reg_offers(bare, tk), info = tk)
    expect_true(.reg_offers(re, tk), info = tk)
  }
  for (tk in c(r2, "icc")) {
    expect_error(
      table_regression(bare, show_fit_stats = c("nobs", tk)),
      "is computed for a model with a random effect",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
})
