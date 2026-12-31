# ---------------------------------------------------------------------------
# Phase 1 tests: as_regression_frame() methods for lme4 mixed-effects fits.
#
# Coverage:
#   * lmer (lmerMod / lmerModLmerTest) -- fixed effects extraction,
#     Satterthwaite df via lmerTest when available, Wald fallback;
#     ICC + variance components from VarCorr().
#   * glmer (glmerMod) -- Wald z-asymptotic; family-aware title;
#     binomial / poisson / Gamma supported.
#   * Schema validity in all paths.
#   * Oracle cross-validation against parameters::model_parameters()
#     (skipped if not installed).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lmer_basic <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_lmer_factor <- function() {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  # Inject a 3-level treatment factor so we exercise the reference-row
  # path. The fixed-effect block is `Days + treatment`; the grouping
  # factor stays `Subject`.
  d$treatment <- factor(rep(c("A", "B", "C"), length.out = nrow(d)))
  lme4::lmer(Reaction ~ Days + treatment + (1 | Subject), data = d)
}

.fit_glmer_logit <- function() {
  skip_if_not_installed("lme4")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  lme4::glmer(am ~ mpg + (1 | cyl), data = d, family = binomial(link = "logit"))
}

.fit_glmer_poisson <- function() {
  skip_if_not_installed("lme4")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$counter <- as.integer(d$gear)
  lme4::glmer(
    counter ~ mpg + (1 | cyl),
    data = d,
    family = poisson(link = "log")
  )
}

# Simulated grouped Bernoulli data with a REAL random-intercept variance.
# The mtcars-based glmer fixtures above are boundary-singular (var_r ~ 0),
# which would make any ICC pin degenerate (0 == 0). Fixed seed; 12 groups
# of 25 so the logit link-scale distribution-variance branch is exercised
# with a non-trivial ICC.
.sim_bernoulli_grouped_data <- function() {
  set.seed(42)
  d <- data.frame(
    g = factor(rep(seq_len(12L), each = 25L)),
    x = rnorm(300)
  )
  u <- rnorm(12L, sd = 1)
  eta <- -0.3 + 0.6 * d$x + u[as.integer(d$g)]
  d$y <- rbinom(300L, 1L, stats::plogis(eta))
  d
}

# Simulated grouped Poisson counts (same rationale). Fixed seed; 10 groups
# of 30; exercises the lognormal-approximation distribution variance.
.sim_poisson_grouped_data <- function() {
  set.seed(7)
  d <- data.frame(
    g = factor(rep(seq_len(10L), each = 30L)),
    x = rnorm(300)
  )
  u <- rnorm(10L, sd = 0.5)
  mu <- exp(0.8 + 0.3 * d$x + u[as.integer(d$g)])
  d$y <- rpois(300L, mu)
  d
}


# ---- 1. lmer: schema validity + core fields -------------------------------

test_that("as_regression_frame.lmerMod produces a schema-valid frame", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("as_regression_frame.lmerMod attaches required attributes", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("lmer: info$class is 'lmerMod' (stripped of lmerTest decoration)", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "lmerMod")
})

test_that("lmer: info$family is gaussian/identity", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("lmer: info$dv reads the response variable name", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "Reaction")
})

test_that("lmer: info$n_groups returns the per-group counts from lme4::ngrps()", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$n_groups, c(Subject = 18L))
})


# ---- 2. lmer: coef extraction -------------------------------------------

test_that("lmer: coefs estimates match lme4::fixef()", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- lme4::fixef(fit)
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

test_that("lmer: coefs SE matches sqrt(diag(vcov))", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  V <- as.matrix(stats::vcov(fit))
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


# ---- 3. lmer: Satterthwaite df via lmerTest -----------------------------

test_that("lmer: lmerTest in NAMESPACE -> ci_method = 'satterthwaite' with finite df", {
  skip_if_not_installed("lmerTest")
  # When lmerTest is loaded, lme4::lmer() returns lmerModLmerTest.
  d <- lme4::sleepstudy
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = d)
  expect_true(inherits(fit, "lmerModLmerTest"))
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "satterthwaite")
  expect_true(all(is.finite(fr$coefs$df)))
  expect_true(all(fr$coefs$test_type == "t"))
  # Pin df / t / p to the lmerTest Satterthwaite summary itself (oracle):
  # the frame must carry the summary values verbatim, not a recomputation.
  smc <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  idx <- match(rownames(smc), b_rows$term)
  expect_equal(b_rows$df[idx], unname(smc[, "df"]), tolerance = 1e-10)
  expect_equal(
    b_rows$statistic[idx],
    unname(smc[, "t value"]),
    tolerance = 1e-10
  )
  expect_equal(
    b_rows$p_value[idx],
    unname(smc[, "Pr(>|t|)"]),
    tolerance = 1e-10
  )
})

test_that("lmer: without lmerTest -> ci_method = 'wald', test_type = 'z', df = Inf", {
  # Phase 7c8a: changed from naive-t (df.residual) to Wald-z (df = Inf).
  # Naive-t double-counts the within-cluster correlation and is
  # methodologically wrong; Wald-z matches parameters::model_parameters
  # (ci_method = "wald"), SAS PROC MIXED (ddfm=z), and Stata xtmixed
  # (large-sample default).
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z"))
  expect_true(all(!is.finite(fr$coefs$df)))
  # Pin the Wald-z algebra (hand-derived identities): z = B / SE,
  # p = 2 * pnorm(-|z|), CI = B +/- qnorm(0.975) * SE at ci_level 0.95.
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  z <- b_rows$estimate / b_rows$std_error
  expect_equal(b_rows$statistic, z, tolerance = 1e-12)
  expect_equal(b_rows$p_value, 2 * stats::pnorm(-abs(z)), tolerance = 1e-12)
  expect_equal(
    b_rows$ci_lower,
    b_rows$estimate - stats::qnorm(0.975) * b_rows$std_error,
    tolerance = 1e-12
  )
  expect_equal(
    b_rows$ci_upper,
    b_rows$estimate + stats::qnorm(0.975) * b_rows$std_error,
    tolerance = 1e-12
  )
})

test_that("lmer: without lmerTest, the hint to refit is a message, once per session", {
  # The note names the method; the advice to the analyst is a message.
  # setup.R spends it for the suite, so reset it here and spend it again
  # on the way out.
  fit <- .fit_lmer_basic()
  rlang::reset_message_verbosity("spicy_lmertest_info")
  withr::defer(suppressMessages(inform_lmertest_hint()))
  expect_message(
    as_regression_frame(fit, model_id = "M1"),
    class = "spicy_lmertest_info"
  )
  expect_no_message(
    as_regression_frame(fit, model_id = "M1"),
    class = "spicy_lmertest_info"
  )
  note <- paste(attr(table_regression(fit), "note"), collapse = " ")
  expect_match(
    note,
    "P-values and CIs: normal distribution, large-sample approximation.",
    fixed = TRUE
  )
  expect_no_match(note, "lmerTest", fixed = TRUE)
})

test_that("the lmerTest hint is not given where Wald z is not a fallback", {
  rlang::reset_message_verbosity("spicy_lmertest_info")
  withr::defer(suppressMessages(inform_lmertest_hint()))
  # glmer: Wald z is the method, lmerTest has nothing to offer.
  fit_g <- .fit_glmer_logit()
  expect_no_message(
    as_regression_frame(fit_g, model_id = "M1"),
    class = "spicy_lmertest_info"
  )
  # A cluster-robust vcov carries its own Satterthwaite df.
  skip_if_not_installed("clubSandwich")
  fit <- .fit_lmer_basic()
  expect_no_message(
    table_regression(fit, vcov = "CR2", cluster = ~Subject),
    class = "spicy_lmertest_info"
  )
  skip_if_not_installed("lmerTest")
  fit_t <- lmerTest::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  )
  expect_no_message(
    as_regression_frame(fit_t, model_id = "M1"),
    class = "spicy_lmertest_info"
  )
})


# ---- 4. lmer: random effects + ICC --------------------------------------

test_that("lmer: random_effects$variance_components has one row per (group, term) + residual", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  # 1 group term (Subject Intercept) + 1 residual
  expect_identical(nrow(vc), 2L)
  expect_setequal(vc$group, c("Subject", "Residual"))
})

test_that("lmer: random_effects$icc is in (0, 1) for a single random-intercept model", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  icc <- fr$info$random_effects$icc
  expect_true(is.finite(icc))
  expect_true(icc > 0 & icc < 1)
  # Pin to the closed form computed from lme4::VarCorr() directly
  # (external oracle, NOT spicy's own variance_components):
  # ICC = var_ranef / (var_ranef + var_resid).
  vc_o <- as.data.frame(lme4::VarCorr(fit))
  var_r <- vc_o$vcov[vc_o$grp == "Subject"]
  var_e <- vc_o$vcov[vc_o$grp == "Residual"]
  expect_equal(icc, var_r / (var_r + var_e), tolerance = 1e-10)
})

test_that("lmer: ICC matches the canonical variance ratio var_random / (var_random + var_resid)", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components
  var_r <- vc$variance[vc$group == "Subject"]
  var_e <- vc$variance[vc$group == "Residual"]
  # Anchor the components to lme4::VarCorr() (external oracle) first, so
  # the ratio identity below is not self-referential.
  vc_o <- as.data.frame(lme4::VarCorr(fit))
  expect_equal(var_r, vc_o$vcov[vc_o$grp == "Subject"], tolerance = 1e-12)
  expect_equal(var_e, vc_o$vcov[vc_o$grp == "Residual"], tolerance = 1e-12)
  expect_equal(
    vc$sd[vc$group == "Subject"],
    vc_o$sdcor[vc_o$grp == "Subject"],
    tolerance = 1e-12
  )
  expect_equal(var_e, stats::sigma(fit)^2, tolerance = 1e-12)
  expect_equal(
    fr$info$random_effects$icc,
    var_r / (var_r + var_e),
    tolerance = 1e-10
  )
})

test_that("lmer: ICC matches performance::icc() adjusted ICC (oracle)", {
  skip_if_not_installed("performance")
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  oracle <- performance::icc(fit)
  expect_equal(
    fr$info$random_effects$icc,
    oracle$ICC_adjusted,
    tolerance = 1e-10
  )
})


# ---- 4b. glmer: adjusted ICC via link-scale distribution variance -------

test_that("glmer logit: ICC matches var_r / (var_r + pi^2/3) from lme4::VarCorr (oracle)", {
  skip_if_not_installed("lme4")
  d <- .sim_bernoulli_grouped_data()
  fit <- lme4::glmer(
    y ~ x + (1 | g),
    data = d,
    family = binomial(link = "logit")
  )
  expect_false(lme4::isSingular(fit))
  fr <- as_regression_frame(fit, model_id = "M1")
  # Nakagawa et al. (2017) adjusted ICC for Bernoulli-logit: the residual
  # term is the logistic distribution variance pi^2 / 3.
  var_r <- lme4::VarCorr(fit)$g["(Intercept)", "(Intercept)"]
  expect_equal(
    fr$info$random_effects$icc,
    var_r / (var_r + pi^2 / 3),
    tolerance = 1e-10
  )
})

test_that("glmer poisson: ICC matches the lognormal-approximation oracle (null-model refit)", {
  skip_if_not_installed("lme4")
  d <- .sim_poisson_grouped_data()
  fit <- lme4::glmer(y ~ x + (1 | g), data = d, family = poisson(link = "log"))
  expect_false(lme4::isSingular(fit))
  fr <- as_regression_frame(fit, model_id = "M1")
  # Nakagawa et al. (2017) sec. 3.6, observation-level lognormal
  # approximation: lambda = exp(b0_null + var_g_null / 2) from the NULL
  # model y ~ 1 + (1 | g); distribution variance = log(1 + 1/lambda);
  # ICC = var_r_full / (var_r_full + log1p(1/lambda)). Refit involved,
  # hence the looser tolerance.
  null_fit <- lme4::glmer(
    y ~ 1 + (1 | g),
    data = d,
    family = poisson(link = "log")
  )
  b0 <- unname(lme4::fixef(null_fit)[1L])
  var_g0 <- lme4::VarCorr(null_fit)$g["(Intercept)", "(Intercept)"]
  lambda <- exp(b0 + 0.5 * var_g0)
  var_r <- lme4::VarCorr(fit)$g["(Intercept)", "(Intercept)"]
  expect_equal(
    fr$info$random_effects$icc,
    var_r / (var_r + log1p(1 / lambda)),
    tolerance = 1e-8
  )
})

test_that("glmer poisson: ICC matches performance::icc() adjusted ICC (oracle)", {
  skip_if_not_installed("performance")
  skip_if_not_installed("lme4")
  d <- .sim_poisson_grouped_data()
  fit <- lme4::glmer(y ~ x + (1 | g), data = d, family = poisson(link = "log"))
  fr <- as_regression_frame(fit, model_id = "M1")
  oracle <- performance::icc(fit)
  expect_equal(
    fr$info$random_effects$icc,
    oracle$ICC_adjusted,
    tolerance = 1e-8
  )
})


# ---- 4c. lmer random slope: rows pinned to the shared reference --------

test_that("lmer random slope: SD and correlation SEs match the reference values", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  fr <- as_regression_frame(fit, model_id = "M1")
  vc <- fr$info$random_effects$variance_components

  # Point estimate: VarCorr's own correlation attribute (oracle).
  g_vc <- lme4::VarCorr(fit)$Subject
  rho <- attr(g_vc, "correlation")["(Intercept)", "Days"]
  corr_row <- vc[vc$is_correlation %in% TRUE, ]
  expect_identical(nrow(corr_row), 1L)
  expect_equal(corr_row$corr, rho, tolerance = 1e-12)

  # SD rows (Subject Intercept, Subject Days, Residual): SE of the SD
  # 5.8363, 1.2480, 1.5080, the values glmmTMB gives on the same model
  # (decision 2026-11-19-re-se-delta.md).
  var_rows <- vc[!(vc$is_correlation %in% TRUE), ]
  expect_equal(
    var_rows$std_error / (2 * var_rows$sd),
    c(5.8363, 1.2480, 1.5080),
    tolerance = 1e-4
  )

  # Correlation: SE 0.3250, Wald CI on atanh(rho).
  expect_equal(corr_row$std_error, 0.3250, tolerance = 1e-4)
  half <- stats::qnorm(0.975) * corr_row$std_error / (1 - rho^2)
  expect_equal(corr_row$ci_lower, tanh(atanh(rho) - half), tolerance = 1e-10)
  expect_equal(corr_row$ci_upper, tanh(atanh(rho) + half), tolerance = 1e-10)
})


# ---- 5. lmer: fit statistics --------------------------------------------

test_that("lmer: fit_stats$r_squared is NA (classical R^2 not defined)", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(is.na(fr$info$fit_stats$r_squared))
  expect_true(is.na(fr$info$fit_stats$adj_r_squared))
})

test_that("lmer: fit_stats$sigma matches lme4::sigma()", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$sigma, stats::sigma(fit), tolerance = 1e-10)
})

test_that("lmer: fit_stats$aic / bic / log_lik match stats:: helpers", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$aic, stats::AIC(fit), tolerance = 1e-10)
  expect_equal(fr$info$fit_stats$bic, stats::BIC(fit), tolerance = 1e-10)
  expect_equal(
    fr$info$fit_stats$log_lik,
    as.numeric(stats::logLik(fit)),
    tolerance = 1e-10
  )
})


# ---- 6. lmer: supports capabilities -------------------------------------

test_that("lmer: supports flags are correct", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sp <- fr$info$supports
  expect_true(sp$ame)
  expect_true(sp$partial_effect_size) # partial chi^2 path
  expect_false(sp$classical_r2)
  expect_true(sp$nested_lrt)
  expect_false(sp$exponentiate)
  expect_true(sp$standardise_refit)
})


# ---- 7. lmer with factor predictor: reference rows ----------------------

test_that("lmer: factor predictor produces a reference row + non-ref level rows", {
  fit <- .fit_lmer_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  # `treatment` has 3 levels; 1 ref row + 2 non-ref rows
  treat_rows <- fr$coefs[fr$coefs$parent_var == "treatment", ]
  expect_identical(nrow(treat_rows), 3L)
  expect_identical(sum(treat_rows$is_ref), 1L)
  # Ref row's estimate is NA per the validator's is_ref invariant.
  expect_true(all(is.na(treat_rows$estimate[treat_rows$is_ref])))
})


# ---- 8. glmer: schema validity + class-specific bits --------------------

test_that("as_regression_frame.glmerMod produces a schema-valid frame", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("glmer: info$class is 'glmerMod'", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "glmerMod")
})

test_that("glmer logit: info$family is binomial/logit", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "binomial")
  expect_identical(fr$info$family$link, "logit")
})

test_that("glmer: ci_method = 'wald' and test_type = 'z' with df = Inf", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z"))
  expect_true(all(is.infinite(fr$coefs$df)))
  # Pin the Wald-z algebra: the summary-sourced z / p must satisfy
  # z = B / SE and p = 2 * pnorm(-|z|) (same vcov source both sides).
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  expect_equal(
    b_rows$statistic,
    b_rows$estimate / b_rows$std_error,
    tolerance = 1e-10
  )
  expect_equal(
    b_rows$p_value,
    2 * stats::pnorm(-abs(b_rows$statistic)),
    tolerance = 1e-10
  )
})

test_that("glmer: supports$exponentiate = TRUE (non-identity link)", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$exponentiate)
})

test_that("glmer: supports$partial_effect_size = TRUE (partial chi^2)", {
  # The glm ARM of .merMod_info(), which the lmer test does not reach.
  # Both arms call .attach_partial_chi2_to_frame_coefs(), so both must
  # declare the capability the guard in table_regression() reads.
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$partial_effect_size)
  expect_identical(class(fit)[1L], "glmerMod")
})

test_that("glmer poisson: family + title_prefix reflect Poisson", {
  fit <- .fit_glmer_poisson()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "poisson")
  expect_identical(
    fr$info$extras$title_prefix,
    "Poisson mixed-effects regression"
  )
})


# ---- 9. lmer + glmer: title_prefix reflects the family ------------------

test_that("lmer: title_prefix = 'Linear mixed-effects regression'", {
  fit <- .fit_lmer_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Linear mixed-effects regression"
  )
})

test_that("glmer logit: title_prefix names the Logistic family", {
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Logistic mixed-effects regression"
  )
})


# ---- 10. Oracle: parameters::model_parameters() ---------------------------

test_that("lmer coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("lmerTest")
  d <- lme4::sleepstudy
  fit <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = d)
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "satterthwaite",
    test = NULL,
    effects = "fixed"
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
      tolerance = 1e-7,
      info = paste("oracle B mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-7,
      info = paste("oracle SE mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$p_value,
      oracle_row$p,
      tolerance = 1e-7,
      info = paste("oracle p mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$df,
      oracle_row$df_error,
      tolerance = 1e-2,
      info = paste("oracle df mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})

test_that("glmer coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_glmer_logit()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    test = NULL,
    effects = "fixed",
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

test_that("a Gamma glmer table does not depend on merDeriv being loaded", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("merDeriv")
  fit <- suppressWarnings(lme4::glmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy,
    family = Gamma(link = "log")
  ))
  # lme4's summary() reads lme4's own matrix whatever is loaded.
  oracle <- summary(fit)$coefficients[, "Std. Error"]
  loadNamespace("merDeriv")
  out <- suppressWarnings(table_regression(
    fit,
    show_columns = c("b", "beta", "se", "partial_chi2", "ame", "ame_se"),
    standardized = "refit",
    output = "long"
  ))
  b <- out[out$estimate_type == "B" & !is.na(out$std.error), ]
  expect_equal(b$std.error, unname(oracle[b$term]), tolerance = 1e-10)
  for (type in c("ame", "partial_chi2", "beta")) {
    rows <- out[out$estimate_type == type, ]
    expect_gt(nrow(rows), 0L)
    expect_true(all(is.finite(rows$statistic)), label = type)
  }
})

test_that("merDeriv's vcov() method adds no warning to the table of an lmer fit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("merDeriv")
  # Once merDeriv is loaded, summary() of an lmer fit runs merDeriv's
  # vcov(), which reads every component of the fit and warns about a
  # nested grouping of numeric columns. The table does not use that part.
  loadNamespace("merDeriv")
  expect_identical(
    environmentName(environment(utils::getS3method("vcov", "lmerMod"))),
    "merDeriv"
  )
  set.seed(16)
  d <- expand.grid(i = 1:10, cl = 1:6, sc = 1:12)
  d$x <- stats::rnorm(nrow(d))
  u_sc <- stats::rnorm(12, 0, 0.8)
  u_cl <- stats::rnorm(72, 0, 0.5)
  d$y <- 1 +
    0.4 * d$x +
    u_sc[d$sc] +
    u_cl[(d$sc - 1) * 6 + d$cl] +
    stats::rnorm(nrow(d))
  fit <- lme4::lmer(y ~ x + (1 | sc / cl), data = d)
  expect_no_warning(tab <- table_regression(fit, output = "long"))
  b <- tab[tab$estimate_type == "B", ]
  expect_gt(nrow(b), 0L)
  se <- sqrt(diag(as.matrix(.merMod_vcov(fit))))
  expect_equal(b$std.error, unname(se[b$term]), tolerance = 1e-10)
  # A warning raised outside merDeriv is not dropped.
  expect_false(.called_from_namespace("merDeriv"))
})

# ---- glmer.nb: the NB2 theta and alpha rows --------------------------------

test_that("glmer.nb: theta and alpha match getME(), as glm.nb and glmmTMB", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  fit <- suppressWarnings(lme4::glmer.nb(count ~ mined + (1 | site), data = d))
  fs <- as_regression_frame(fit)$info$fit_stats
  theta <- lme4::getME(fit, "glmer.nb.theta")
  expect_equal(fs$theta, theta, tolerance = 1e-10)
  expect_equal(fs$alpha, 1 / theta, tolerance = 1e-10)
  expect_no_error(table_regression(fit, show_fit_stats = c("theta", "alpha")))
  # A Poisson glmer has no theta, and the token is refused.
  fit_p <- lme4::glmer(count ~ mined + (1 | site), data = d, family = poisson)
  expect_true(is.na(as_regression_frame(fit_p)$info$fit_stats$theta %||% NA))
  expect_error(
    table_regression(fit_p, show_fit_stats = "theta"),
    class = "spicy_invalid_input"
  )
})

test_that("glmer.nb: sigma blank, theta only in its own column", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  fit <- suppressWarnings(lme4::glmer.nb(count ~ mined + (1 | site), data = d))
  # lme4's sigma() is the family's fixed 1; the dispersion is theta.
  expect_equal(stats::sigma(fit), 1)
  expect_true(is.na(as_regression_frame(fit)$info$fit_stats$sigma))
  fit_p <- lme4::glmer(count ~ mined + (1 | site), data = d, family = poisson)
  expect_equal(
    as_regression_frame(fit_p)$info$fit_stats$sigma,
    stats::sigma(fit_p)
  )
  tbl <- table_regression(
    list(Poisson = fit_p, NB = fit),
    show_fit_stats = c("theta", "sigma")
  )
  df <- as.data.frame(tbl)
  row <- function(tk) df[df$variable == tk & df$.row_role == "fit_stat", ]
  theta <- lme4::getME(fit, "glmer.nb.theta")
  expect_equal(row("theta")[["NB: B"]], theta, tolerance = 1e-10)
  expect_true(is.na(row("theta")[["Poisson: B"]]))
  expect_true(is.na(row("sigma")[["NB: B"]]))
})

test_that("every negative-binomial glmer shows its theta, as lme4 counts it", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  d <- glmmTMB::Salamanders
  nb <- suppressWarnings(lme4::glmer.nb(count ~ mined + (1 | site), data = d))
  fixed <- lme4::glmer(
    count ~ mined + (1 | site),
    data = d,
    family = MASS::negative.binomial(theta = 2)
  )
  pois <- lme4::glmer(count ~ mined + (1 | site), data = d, family = poisson)
  # update() on a glmer.nb() fit evaluates its glmer() call, theta written
  # in at the estimate; glmer.nb() alone leaves the count of its search.
  refit <- suppressWarnings(stats::update(nb, . ~ . - mined))
  # lme4::refit() on new data drops the count too.
  refit_y <- suppressWarnings(lme4::refit(nb, newresp = d$count + 1L))
  expect_false(is.null(attr(nb, "nevals")))
  expect_null(attr(fixed, "nevals"))
  expect_null(attr(refit, "nevals"))
  expect_null(attr(refit_y, "nevals"))
  # lme4 counts theta in the logLik degrees of freedom of all three: the
  # coefficients, the site SD and theta (the refit has no `mined`), one
  # more than the Poisson fit of the same terms.
  expect_equal(attr(stats::logLik(nb), "df"), 4)
  expect_equal(attr(stats::logLik(fixed), "df"), 4)
  expect_equal(attr(stats::logLik(refit), "df"), 3)
  expect_equal(attr(stats::logLik(pois), "df"), 3)
  # So each shows the theta lme4 holds, and alpha = 1/theta, with sigma
  # blank, as for glm.nb.
  for (m in list(nb, fixed, refit, refit_y)) {
    theta <- lme4::getME(m, "glmer.nb.theta")
    fs <- as_regression_frame(m)$info$fit_stats
    expect_equal(fs$theta, theta, tolerance = 1e-12)
    expect_equal(fs$alpha, 1 / theta, tolerance = 1e-12)
    expect_true(is.na(fs$sigma))
  }
  expect_equal(lme4::getME(fixed, "glmer.nb.theta"), 2)
  # No sigma in either column: the token is refused.
  expect_error(
    table_regression(
      list(NB = nb, Fixed = fixed),
      show_fit_stats = c("theta", "sigma")
    ),
    "Token `\"sigma\"`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  df <- as.data.frame(table_regression(
    list(NB = nb, Fixed = fixed),
    show_fit_stats = "theta"
  ))
  row <- function(tk) df[df$variable == tk & df$.row_role == "fit_stat", ]
  expect_equal(
    row("theta")[["NB: B"]],
    lme4::getME(nb, "glmer.nb.theta"),
    tolerance = 1e-10
  )
  expect_equal(row("theta")[["Fixed: B"]], 2)
})

test_that("nested glmer.nb() built with update(): theta in every column", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  nb <- suppressWarnings(lme4::glmer.nb(count ~ mined + (1 | site), data = d))
  m0 <- suppressWarnings(stats::update(nb, . ~ . - mined))
  m2 <- suppressWarnings(stats::update(nb, . ~ . + spp))
  fits <- list(m0 = m0, m1 = nb, m2 = m2)
  tbl <- table_regression(
    fits,
    nested = TRUE,
    show_fit_stats = c("nobs", "theta", "alpha", "aic")
  )
  df <- as.data.frame(tbl)
  row <- function(tk) df[df$variable == tk & df$.row_role == "fit_stat", ]
  for (nm in names(fits)) {
    theta <- lme4::getME(fits[[nm]], "glmer.nb.theta")
    col <- paste0(nm, ": B")
    expect_equal(row("theta")[[col]], theta, tolerance = 1e-12, info = nm)
    expect_equal(row("alpha")[[col]], 1 / theta, tolerance = 1e-12, info = nm)
    expect_equal(row("aic")[[col]], stats::AIC(fits[[nm]]), info = nm)
  }
  expect_error(
    table_regression(fits, nested = TRUE, show_fit_stats = c("nobs", "sigma")),
    "Token `\"sigma\"`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # The random-effect test of each column, in the footer, names the theta
  # its row shows.
  txt <- gsub(
    "\\s+",
    " ",
    paste(utils::capture.output(print(tbl)), collapse = " ")
  )
  theta <- vapply(fits, lme4::getME, numeric(1), name = "glmer.nb.theta")
  shown <- stats::setNames(sprintf("%.2f", theta), names(fits))
  for (nm in names(fits)) {
    expect_match(
      txt,
      sprintf(
        "%s: random effects \\(ML\\): LR test vs negative-binomial regression \\([^=]+=\u00a0%s\\)",
        nm,
        shown[[nm]]
      ),
      info = nm
    )
  }
})

test_that("a glmer fit without a Hessian says what its standard errors hold fixed", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  f <- cbind(incidence, size - incidence) ~ period + (1 | herd)
  fit <- lme4::glmer(f, lme4::cbpp, binomial)
  bare <- update(fit, control = lme4::glmerControl(calc.derivs = FALSE))
  note <- function(x, ...) {
    attr(table_regression(x, output = "data.frame", ...), "note")
  }
  said <- "take the random-effect variances as known"
  expect_no_match(note(fit), said, fixed = TRUE)
  expect_match(note(bare), said, fixed = TRUE)
  both <- note(list(A = fit, B = bare))
  expect_match(
    both,
    paste("B: std. errors of the coefficients", said),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(note(bare), "variances des effets al\u00e9atoires pour connues")
})

test_that("a mixed model without a fixed coefficient has its random part", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("nlme")
  skip_if_not_installed("glmmTMB")
  # 0.14.1 stopped with an internal error: "`coefs` missing required
  # column(s)".
  d <- lme4::sleepstudy
  d$y <- d$Reaction - 300
  rows <- function(fit) {
    out <- table_regression(fit, output = "long")
    expect_identical(unique(out$estimate_type), "vc")
    as.matrix(out[c("estimate", "std.error", "conf.low", "conf.high")])
  }
  f <- y ~ 0 + (1 | Subject)
  lmm <- lme4::lmer(f, d)
  own <- rows(lmm)
  expect_identical(nrow(own), 2L)
  expect_false(anyNA(own))
  expect_equal(own, rows(glmmTMB::glmmTMB(f, d)), tolerance = 1e-3)
  # lme() does not reach the maximum of such a model, whose variance it leaves
  # at 0: its rows are those of its own VarCorr().
  lme <- nlme::lme(y ~ 0, d, ~ 1 | Subject, method = "ML")
  frame <- as_regression_frame(lme)
  expect_identical(nrow(frame$coefs), 0L)
  expect_equal(
    frame$info$random_effects$variance_components$sd,
    as.numeric(nlme::VarCorr(lme)[, "StdDev"]),
    tolerance = 1e-4
  )
  # The null of its LR test has no coefficient either.
  null <- as.numeric(stats::logLik(stats::lm(y ~ 0, d)))
  expect_equal(
    as_regression_frame(lmm)$info$random_effects$null_lrt$chi2,
    2 * (as.numeric(stats::logLik(lmm)) - null),
    tolerance = 1e-8
  )

  g <- cbind(incidence, size - incidence) ~ 0 + (1 | herd)
  own <- rows(lme4::glmer(g, lme4::cbpp, binomial))
  expect_identical(nrow(own), 1L)
  tmb <- glmmTMB::glmmTMB(g, lme4::cbpp, family = binomial)
  expect_equal(own, rows(tmb), tolerance = 1e-3)

  # Beside a model with a coefficient.
  both <- table_regression(
    list(lmm, lme4::lmer(y ~ 1 + (1 | Subject), d)),
    output = "long"
  )
  expect_identical(
    as.vector(tapply(both$estimate_type %in% "B", both$model_id, sum)),
    c(0L, 1L)
  )
})

test_that("a lmer fit whose estimates are NaN is refused", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # What lmer() gives for `cs(0 + f | g)` in one sample out of two (lme4
  # 2.1.0), where 0.14.1 stopped with the error of lme4's vcov().
  nan <- function(formula) {
    fit <- lme4::lmer(formula, lme4::sleepstudy)
    fit@beta[] <- NaN
    fit@devcomp$cmp[["sigmaREML"]] <- NaN
    fit@devcomp$cmp[["sigmaML"]] <- NaN
    fit
  }
  for (fit in list(
    nan(Reaction ~ Days + (1 | Subject)),
    nan(Reaction ~ 0 + (1 | Subject))
  )) {
    expect_error(
      table_regression(fit),
      "This `lmerMod` fit has no estimates.",
      fixed = TRUE,
      class = "spicy_unsupported"
    )
  }
})

test_that("a lmer fit with a residual SD of 0 has its estimates", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # lme4's vcov() stops for such a fit, and 0.14.1 stopped with it.
  d <- transform(lme4::sleepstudy, y = 0)
  fit <- suppressMessages(lme4::lmer(
    y ~ Days + (1 | Subject),
    d,
    control = lme4::lmerControl(calc.derivs = FALSE)
  ))
  expect_identical(stats::sigma(fit), 0)
  seen <- character()
  out <- withCallingHandlers(
    table_regression(fit, output = "long"),
    warning = function(w) {
      seen <<- c(seen, class(w)[1L])
      invokeRestart("muffleWarning")
    }
  )
  expect_true("spicy_undefined_stat" %in% seen)
  b <- out[out$estimate_type %in% "B", ]
  expect_identical(nrow(b), 2L)
  expect_equal(b$estimate, c(0, 0), tolerance = 1e-12)
  for (col in c("std.error", "p.value", "conf.low", "conf.high")) {
    expect_true(all(is.na(b[[col]])), info = col)
  }
})
