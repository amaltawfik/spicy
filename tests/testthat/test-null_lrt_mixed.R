# ---------------------------------------------------------------------------
# Phase 7c19 tests: LR test vs no-random-effects model
#
# Adds the single line every Stata `mixed` / `melogit` / `mepoisson` output
# ships at the bottom of the panel:
#
#   LR test vs linear regression: chibar^2(q) = 121.07, p < .001
#
# answering the publication-substantive question "are the random effects
# needed at all?". Statistic:
#
#   LRT = 2 * ( logLik(fit_full_ml) - logLik(fit_null) )
#
# where fit_null is an lm / glm (no random effects) fit on the same data.
# p_chibar^2 = 0.5 * pchisq(LRT, q, lower.tail = FALSE) following Stata's
# chi-bar-squared convention (Self & Liang 1987).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lmer_lrt <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_lmer_slope_lrt <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
}

.fit_glmer_lrt <- function() {
  skip_if_not_installed("lme4")
  set.seed(1)
  n <- 500
  g <- factor(rep(1:25, length.out = n))
  x <- rnorm(n)
  y <- rbinom(n, 1, plogis(0.5 + 0.8 * x + rnorm(25)[g]))
  lme4::glmer(y ~ x + (1 | g), family = binomial)
}

.fit_glmmTMB_lrt <- function() {
  skip_if_not_installed("glmmTMB")
  d <- lme4::sleepstudy
  glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = d)
}

.fit_lme_lrt <- function() {
  skip_if_not_installed("nlme")
  nlme::lme(distance ~ age, data = nlme::Orthodont, random = ~ 1 | Subject)
}


# ---- 1. info$random_effects$null_lrt populated per engine -------------

test_that("lmer: null_lrt populated with finite chi^2 + df + p_chibar2", {
  fit <- .fit_lmer_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expect_true(!is.null(lrt))
  expect_true(is.finite(lrt$chi2))
  expect_identical(as.integer(lrt$df), 1L) # single variance (1|Subject)
  expect_true(is.finite(lrt$p_chibar2))
  expect_identical(lrt$family_label, "linear regression")
})

test_that("lmer (Days|Subject): df = 3 (2 variances + 1 covariance)", {
  fit <- .fit_lmer_slope_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expect_identical(as.integer(lrt$df), 3L)
})

test_that("glmer: null_lrt populated, family_label = 'logistic regression'", {
  fit <- .fit_glmer_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expect_true(!is.null(lrt))
  expect_true(is.finite(lrt$chi2))
  expect_identical(lrt$family_label, "logistic regression")
})

test_that("glmmTMB: null_lrt populated, family_label = 'linear regression'", {
  fit <- .fit_glmmTMB_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expect_true(!is.null(lrt))
  expect_true(is.finite(lrt$chi2))
  expect_identical(lrt$family_label, "linear regression")
})

test_that("lme: null_lrt populated, family_label = 'linear regression'", {
  fit <- .fit_lme_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expect_true(!is.null(lrt))
  expect_true(is.finite(lrt$chi2))
  expect_identical(lrt$family_label, "linear regression")
})


# ---- 2. p_chibar2 = 0.5 * pchisq(chi^2, df, upper-tail) ----------------

test_that("p_chibar2 = 0.5 * pchisq(chi2, df, lower.tail = FALSE)", {
  fit <- .fit_lmer_lrt()
  fr <- as_regression_frame(fit, model_id = "M1")
  lrt <- fr$info$random_effects$null_lrt
  expected_p <- 0.5 * stats::pchisq(lrt$chi2, df = lrt$df, lower.tail = FALSE)
  expect_equal(lrt$p_chibar2, expected_p, tolerance = 1e-12)
})


# ---- 3. lmer chi^2 matches manual 2 * (logLik_full - logLik_null) -----

test_that("lmer (REML) chi^2 follows the fit estimator (ranova convention)", {
  # 2026-07-09 (dev/re_lrt_ml_reml_finding.md): the whole-block LRT is
  # computed on the FIT'S OWN likelihood -- REML vs the null model's
  # REML logLik (gls) -- matching lmerTest::ranova / Stata mixed.
  # (Previously: silent refitML under a "(REML)" label.)
  skip_if_not_installed("nlme")
  fit <- .fit_lmer_lrt()
  g0 <- nlme::gls(Reaction ~ Days, data = lme4::sleepstudy, method = "REML")
  expected_chi2 <- 2 *
    (as.numeric(stats::logLik(fit)) -
      as.numeric(stats::logLik(g0)))
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(
    fr$info$random_effects$null_lrt$chi2,
    expected_chi2,
    tolerance = 1e-10
  )
  # External oracle: lmerTest::ranova reproduces the same statistic.
  skip_if_not_installed("lmerTest")
  rv <- lmerTest::ranova(lmerTest::as_lmerModLmerTest(fit))
  expect_equal(
    fr$info$random_effects$null_lrt$chi2,
    rv$LRT[2],
    tolerance = 1e-8
  )
})

test_that("lmer (ML) chi^2 keeps the ML-vs-lm comparison", {
  fit <- lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy,
    REML = FALSE
  )
  fit_null <- lm(Reaction ~ Days, data = lme4::sleepstudy)
  expected_chi2 <- 2 *
    (as.numeric(stats::logLik(fit)) -
      as.numeric(stats::logLik(fit_null)))
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(
    fr$info$random_effects$null_lrt$chi2,
    expected_chi2,
    tolerance = 1e-10
  )
})


# ---- 4. End-to-end: LRT line appears at the bottom of the panel -------

test_that("table_regression(lmer) prints LRT line under N (group)", {
  fit <- .fit_lmer_lrt()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "LR test vs linear regression", fixed = TRUE)
  expect_match(combined, "χ̄²", fixed = TRUE)
})

test_that("table_regression(glmer) names 'logistic regression'", {
  fit <- .fit_glmer_lrt()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "LR test vs logistic regression", fixed = TRUE)
})

test_that("table_regression(lme) names 'linear regression'", {
  fit <- .fit_lme_lrt()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "LR test vs linear regression", fixed = TRUE)
})


# ---- 5. show_re = FALSE suppresses the LRT line ----------------------

test_that("show_re = FALSE suppresses both the panel AND the LRT line", {
  fit <- .fit_lmer_lrt()
  out <- capture.output(print(table_regression(fit, show_re = FALSE)))
  combined <- paste(out, collapse = "\n")
  expect_false(grepl("LR test vs", combined, fixed = TRUE))
})


# ---- 6. Degradation guards: gls null failure -> no LRT, no error ------

test_that(".null_reml_loglik_lm returns NA when gls fails", {
  skip_if_not_installed("nlme")
  # 0-row data: gls errors; the helper degrades to NA so callers drop
  # the LRT line instead of printing a number under a wrong label.
  expect_identical(
    spicy:::.null_reml_loglik_lm(y ~ 1, data.frame(y = numeric(0))),
    NA_real_
  )
})

test_that("the null of a lmer has the REML log-likelihood of gls()", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  set.seed(7)
  d <- lme4::sleepstudy
  d$w <- runif(nrow(d), 0.5, 2)
  d$v <- 1 / d$w
  expect_equal(
    spicy:::.null_loglik_lmer(
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = d)
    ),
    as.numeric(stats::logLik(
      nlme::gls(Reaction ~ Days, data = d, method = "REML")
    )),
    tolerance = 1e-10
  )
  expect_equal(
    spicy:::.null_loglik_lmer(
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = d, weights = w)
    ),
    as.numeric(stats::logLik(nlme::gls(
      Reaction ~ Days,
      data = d,
      weights = nlme::varFixed(~v),
      method = "REML"
    ))),
    tolerance = 1e-10
  )
})

test_that("a REML lme drops the LRT line (not the table) when gls fails", {
  skip_if_not_installed("nlme")
  testthat::local_mocked_bindings(
    .null_reml_loglik_lm = function(...) NA_real_,
    .package = "spicy"
  )
  expect_null(spicy:::.null_lrt_lme(.fit_lme_lrt()))
})


# ---- 7. Weights and within-group structures reach the null refit ------

test_that("weighted lmer LRT matches ranova exactly (REML and ML)", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("nlme")
  set.seed(7)
  d <- lme4::sleepstudy
  d$w <- runif(nrow(d), 0.5, 2)
  fitw <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = d, weights = w)
  out <- spicy:::.null_lrt_merMod(fitw)
  # Oracle 1: lmerTest::ranova() on the weighted fit.
  rv <- lmerTest::ranova(fitw)
  expect_equal(out$chi2, rv$LRT[2], tolerance = 1e-6)
  # Oracle 2 (independent engine): logLik(lm weighted, REML = TRUE).
  lmw <- stats::lm(Reaction ~ Days, data = d, weights = w)
  expect_equal(
    out$chi2,
    2 *
      (as.numeric(stats::logLik(fitw)) -
        as.numeric(stats::logLik(lmw, REML = TRUE))),
    tolerance = 1e-9
  )
  # ML estimator: identity against the weighted-lm ML null.
  fit_ml <- lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = d,
    weights = w,
    REML = FALSE
  )
  expect_equal(
    spicy:::.null_lrt_merMod(fit_ml)$chi2,
    2 *
      (as.numeric(stats::logLik(fit_ml)) -
        as.numeric(stats::logLik(lmw))),
    tolerance = 1e-9
  )
})


test_that("weighted glmer LRT compares against the weighted glm null", {
  skip_if_not_installed("lme4")
  set.seed(11)
  db <- data.frame(
    g = factor(rep(1:15, each = 12)),
    x = rnorm(180),
    w2 = sample(1:3, 180, TRUE)
  )
  db$y <- rbinom(
    180,
    1,
    stats::plogis(0.3 * db$x + rep(rnorm(15, 0, 0.8), each = 12))
  )
  fg <- suppressMessages(
    lme4::glmer(y ~ x + (1 | g), data = db, family = binomial(), weights = w2)
  )
  g0 <- stats::glm(y ~ x, data = db, family = binomial(), weights = w2)
  expect_equal(
    spicy:::.null_lrt_merMod(fg)$chi2,
    2 *
      (as.numeric(stats::logLik(fg)) -
        as.numeric(stats::logLik(g0))),
    tolerance = 1e-9
  )
})


test_that("lme variance/correlation structures survive into the gls null", {
  skip_if_not_installed("nlme")
  # varPower, REML: the null must carry the same variance model, or its
  # improvement is mislabeled as the random-effect test.
  fl <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont,
    random = ~ 1 | Subject,
    weights = nlme::varPower(form = ~age),
    method = "REML"
  )
  gn <- nlme::gls(
    distance ~ age,
    data = nlme::Orthodont,
    method = "REML",
    weights = nlme::varPower(form = ~age)
  )
  out <- spicy:::.null_lrt_lme(fl)
  expect_equal(
    out$chi2,
    2 *
      (as.numeric(stats::logLik(fl)) -
        as.numeric(stats::logLik(gn))),
    tolerance = 1e-6
  )
  # nlme has its own LRT of the same comparison: anova(gls, lme).
  a <- stats::anova(gn, fl)
  expect_equal(out$chi2, a$L.Ratio[2], tolerance = 1e-6)

  # corAR1, ML: same contract for correlation structures.
  fo <- nlme::lme(
    follicles ~ sin(2 * pi * Time),
    data = nlme::Ovary,
    random = ~ 1 | Mare,
    correlation = nlme::corAR1(),
    method = "ML"
  )
  go <- nlme::gls(
    follicles ~ sin(2 * pi * Time),
    data = nlme::Ovary,
    correlation = nlme::corAR1(form = ~ 1 | Mare),
    method = "ML"
  )
  expect_equal(
    spicy:::.null_lrt_lme(fo)$chi2,
    2 *
      (as.numeric(stats::logLik(fo)) -
        as.numeric(stats::logLik(go))),
    tolerance = 1e-6
  )
})


test_that("glmmTMB null is engine-native: weighted, nbinom, unweighted pins", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  set.seed(7)
  d <- lme4::sleepstudy
  d$w <- runif(nrow(d), 0.5, 2)
  # Weighted gaussian REML: glmmTMB weights multiply the log-likelihood
  # (frequency weights), so the null must be glmmTMB too -- the old
  # lm/gls null produced a nonsense negative chi2 here.
  ftw <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = d,
    weights = w,
    REML = TRUE
  )
  n0 <- glmmTMB::glmmTMB(Reaction ~ Days, data = d, weights = w, REML = TRUE)
  out <- spicy:::.null_lrt_glmmTMB(ftw)
  expect_equal(
    out$chi2,
    2 *
      (as.numeric(stats::logLik(ftw)) -
        as.numeric(stats::logLik(n0))),
    tolerance = 1e-6
  )
  expect_gt(out$chi2, 0)

  # nbinom2: previously NO LRT at all (a glm() null cannot fit nbinom).
  set.seed(5)
  dn <- data.frame(g = factor(rep(1:12, each = 10)), x = rnorm(120))
  dn$y <- stats::rnbinom(
    120,
    mu = exp(0.5 + 0.3 * dn$x + rep(rnorm(12, 0, 0.6), each = 10)),
    size = 1.5
  )
  fn <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    data = dn,
    family = glmmTMB::nbinom2()
  )
  n0n <- glmmTMB::glmmTMB(y ~ x, data = dn, family = glmmTMB::nbinom2())
  expect_equal(
    spicy:::.null_lrt_glmmTMB(fn)$chi2,
    2 *
      (as.numeric(stats::logLik(fn)) -
        as.numeric(stats::logLik(n0n))),
    tolerance = 1e-6
  )

  # Unweighted: the engine-native null reproduces the old gls REML null
  # (equivalence cross-checked against the lmer chi2 on the same model).
  ft0 <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy,
    REML = TRUE
  )
  fl0 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_equal(
    spicy:::.null_lrt_glmmTMB(ft0)$chi2,
    spicy:::.null_lrt_merMod(fl0)$chi2,
    tolerance = 1e-4
  )
})

test_that("a glmmTMB model without a residual variance has no LR test", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  # Under `dispformula = ~0` the random effects hold the whole variance: the
  # null model has none, and chi2 was above 1e9.
  set.seed(4)
  d <- data.frame(g = gl(20, 4), obs = gl(80, 1), x = rnorm(80))
  d$y <- d$x + rnorm(20)[d$g] + rnorm(80)
  fit <- glmmTMB::glmmTMB(
    y ~ x + (1 | g) + (1 | obs),
    d,
    dispformula = ~0
  )
  re <- as_regression_frame(fit)$info$random_effects
  expect_true(all(c("g", "obs") %in% re$variance_components$group))
  expect_null(re$null_lrt)
  # `obs` stands for the residual: the conditional R-squared has a meaning.
  sd <- vapply(
    glmmTMB::VarCorr(fit)$cond,
    function(v) attr(v, "stddev")[[1L]],
    numeric(1)
  )
  var_f <- stats::var(stats::predict(fit, re.form = NA))
  expect_equal(
    .nakagawa_r2(fit)$conditional,
    (var_f + sd[["g"]]^2) / (var_f + sum(sd^2)),
    tolerance = 1e-6
  )
})


# ---- 8. Boundary: a zero (or negative-epsilon) statistic --------------

test_that("the LR statistic clamps at 0 and the boundary p is 1", {
  skip_if_not_installed("lme4")
  # A singular fit's REML difference is zero up to the precision of the two
  # fits, on either side; the footer must never print "-0.00", and at a zero
  # statistic the point mass at the boundary makes P(chibar2 >= 0) = 1.
  fit <- .fit_lmer_lrt()
  for (noise in c(-1e-12, 4.5e-13, 1e-7)) {
    testthat::local_mocked_bindings(
      .null_lrt_merMod = function(fit) {
        list(chi2 = noise, df = 1L, family_label = "linear regression")
      },
      .package = "spicy"
    )
    nl <- spicy:::.compute_null_model_lrt(fit)
    expect_identical(nl$chi2, 0)
    expect_identical(nl$p_chibar2, 1)
  }
})


# ---- 9. A gaussian GLMM with a link other than identity ---------------

# Age in decades from 50: on its raw scale lme4 warns that the same model
# is nearly unidentifiable.
.fit_glmer_gaussian_log <- function(rows = NULL) {
  skip_if_not_installed("lme4")
  d <- as.data.frame(sochealth)
  if (!is.null(rows)) {
    d <- d[rows, ]
  }
  d$age_c <- (d$age - 50) / 10
  lme4::glmer(
    bmi ~ age_c + (1 | education),
    data = d,
    family = gaussian(link = "log")
  )
}

test_that("glmer gaussian(log): the null keeps the family and the link", {
  fit <- .fit_glmer_gaussian_log()
  mf <- stats::model.frame(fit)
  ll <- as.numeric(stats::logLik(fit))
  g0 <- stats::glm(bmi ~ age_c, data = mf, family = gaussian(link = "log"))
  out <- spicy:::.null_lrt_merMod(fit)
  expect_equal(
    out$chi2,
    2 * (ll - as.numeric(stats::logLik(g0))),
    tolerance = 1e-6
  )
  # lme4 2.1-0 (2026-10-23) changed how an estimated dispersion enters the
  # PIRLS fit (`glmerControl(disp_method = "moment")`): the fit and its
  # log-likelihood moved, and the statistic with them, under both the
  # oracle above and this pin, which holds one value per lme4.
  pinned <- if (utils::packageVersion("lme4") >= "2.1-0") {
    159.991912675595
  } else {
    150.601796603
  }
  expect_equal(out$chi2, pinned, tolerance = 1e-6)
  # The identity-link lm() null, which this fit does not nest, gives a
  # statistic about 0.14 lower under either lme4 (150.46, then 159.85).
  lm0 <- stats::lm(bmi ~ age_c, data = mf)
  expect_gt(abs(out$chi2 - 2 * (ll - as.numeric(stats::logLik(lm0)))), 0.1)
  expect_identical(out$family_label, "Gaussian regression")
})

test_that("table_regression(glmer gaussian(log)) names the null in its footer", {
  # Below 1,000 rows, so the variance components keep their SEs.
  fit <- .fit_glmer_gaussian_log(rows = 1:600)
  note <- attr(table_regression(fit), "note")
  expect_match(note, "LR test vs Gaussian regression, ", fixed = TRUE)
  expect_no_match(note, "linear regression", fixed = TRUE)
  # In French the family takes its French name, as the inverse-gaussian
  # family does, rather than the engine's English one.
  withr::local_options(spicy.language = "fr")
  note_fr <- attr(table_regression(fit), "note")
  expect_match(note_fr, "contre la r\u00e9gression gaussienne, ", fixed = TRUE)
  expect_no_match(note_fr, "gaussian", fixed = TRUE)
})

test_that("glmmTMB gaussian(log): the engine-native null is named as in lme4", {
  skip_if_not_installed("glmmTMB")
  d <- as.data.frame(sochealth)
  d$age_c <- (d$age - 50) / 10
  fit <- glmmTMB::glmmTMB(
    bmi ~ age_c + (1 | education),
    data = d,
    family = gaussian(link = "log")
  )
  n0 <- glmmTMB::glmmTMB(
    bmi ~ age_c,
    data = stats::model.frame(fit),
    family = gaussian(link = "log")
  )
  out <- spicy:::.null_lrt_glmmTMB(fit)
  expect_equal(
    out$chi2,
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(n0))),
    tolerance = 1e-6
  )
  expect_identical(out$family_label, "Gaussian regression")
  withr::local_options(spicy.language = "fr")
  expect_identical(
    do.call(spicy_fmt, c(list(out$family_key), out$family_args)),
    "r\u00e9gression gaussienne"
  )
})


# ---- glmmTMB: the null model is named as the title names the family ----

test_that("a glmmTMB negative binomial names NB1 in its title and null model", {
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  nb1 <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    family = glmmTMB::nbinom1,
    data = d
  )
  nb2 <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    family = glmmTMB::nbinom2,
    data = d
  )
  t1 <- table_regression(nb1)
  t2 <- table_regression(nb2)
  # NB1 (variance linear in the mean) is marked; NB2, the standard
  # formulation, is not.
  expect_identical(
    attr(t1, "title"),
    "Negative-binomial (NB1) mixed-effects regression: count"
  )
  expect_identical(
    attr(t2, "title"),
    "Negative-binomial mixed-effects regression: count"
  )
  n1 <- attr(t1, "note")
  n2 <- attr(t2, "note")
  expect_match(
    n1,
    "LR test vs negative-binomial (NB1) regression, ",
    fixed = TRUE
  )
  expect_match(n2, "LR test vs negative-binomial regression, ", fixed = TRUE)
  # glmmTMB's family code never reaches the note.
  expect_no_match(n1, "nbinom", fixed = TRUE)
  expect_no_match(n2, "nbinom", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_identical(
    attr(table_regression(nb1), "title"),
    paste0(
      "R\u00e9gression binomiale n\u00e9gative (NB1) \u00e0 effets mixtes",
      "\u00a0: count"
    )
  )
  # The null model translates too, never half English.
  expect_match(
    attr(table_regression(nb1), "note"),
    "contre la r\u00e9gression binomiale n\u00e9gative (NB1), ",
    fixed = TRUE
  )
  expect_match(
    attr(table_regression(nb2), "note"),
    "contre la r\u00e9gression binomiale n\u00e9gative, ",
    fixed = TRUE
  )
})

test_that("a glmmTMB probit or cloglog null is named as lme4 names it", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  f <- cbind(incidence, size - incidence) ~ period + (1 | herd)
  for (link in c("probit", "cloglog")) {
    tmb <- glmmTMB::glmmTMB(
      f,
      data = lme4::cbpp,
      family = stats::binomial(link = link)
    )
    mer <- lme4::glmer(
      f,
      data = lme4::cbpp,
      family = stats::binomial(link = link)
    )
    a <- spicy:::.null_lrt_glmmTMB(tmb)
    b <- spicy:::.null_lrt_merMod(mer)
    expect_identical(a$family_label, b$family_label, label = link)
    expect_identical(a$family_key, b$family_key, label = link)
    expect_identical(a$family_args, b$family_args, label = link)
  }
  expect_identical(a$family_label, "complementary log-log regression")
  expect_match(
    attr(table_regression(tmb), "note"),
    "LR test vs complementary log-log regression, ",
    fixed = TRUE
  )
})

test_that("the cumulative null model spells cloglog and loglog out, in each language", {
  label <- function(link) spicy:::.re_null_cumulative(link)$family_label
  expect_identical(label("logit"), "cumulative logit regression")
  expect_identical(label("PROBIT"), "cumulative probit regression")
  expect_identical(
    label("cloglog"),
    "cumulative complementary log-log regression"
  )
  expect_identical(label("loglog"), "cumulative log-log regression")
  # The table language renders the key, never the English label.
  withr::local_options(spicy.language = "fr")
  fr <- function(link) {
    out <- spicy:::.re_null_cumulative(link)
    do.call(spicy_fmt, c(list(out$family_key), out$family_args))
  }
  expect_identical(fr("logit"), "régression à logit cumulatif")
  expect_identical(
    fr("cloglog"),
    "régression à log-log complémentaire cumulatif"
  )
  expect_identical(fr("loglog"), "régression à log-log cumulatif")
})


# ---- Transformed terms and offsets: the null evaluates on the model frame ---
# The model frame holds `log(x)`, `factor(z)` or `offset(o)` as columns, not
# their variables. Refitted on it, a null that named the variables failed and
# the LR line vanished; an `offset =` argument was left out of the null. The
# oracle is the null fitted by hand on the original data.

.null_terms_data <- function() {
  d <- lme4::sleepstudy
  set.seed(1)
  d$x <- d$Days + 1
  d$z <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  d$o <- stats::rnorm(nrow(d), 0, 20)
  d$w <- stats::runif(nrow(d), 0.5, 2)
  d$pop <- round(stats::runif(nrow(d), 50, 500))
  d$cnt <- stats::rpois(
    nrow(d),
    d$pop * exp(-3 + 0.05 * d$Days + rep(stats::rnorm(18, 0, 0.3), each = 10))
  )
  d$k <- stats::rpois(nrow(d), exp(0.2 + 0.1 * d$Days))
  d$k[seq(1, nrow(d), by = 3)] <- 0L
  d$ord <- factor(
    cut(
      d$Reaction + rep(stats::rnorm(18, 0, 30), each = 10),
      4,
      labels = FALSE
    ),
    ordered = TRUE
  )
  d
}

.chi2_by_hand <- function(fit, null, reml = FALSE) {
  ll0 <- if (reml) stats::logLik(null, REML = TRUE) else stats::logLik(null)
  2 * (as.numeric(stats::logLik(fit)) - as.numeric(ll0))
}

test_that("lmer: transformed terms and offsets reach the null", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .null_terms_data()
  fit <- lme4::lmer(Reaction ~ log(x) + factor(z) + (1 | Subject), d)
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(fit, stats::lm(Reaction ~ log(x) + factor(z), d), TRUE),
    tolerance = 1e-6
  )
  fit <- lme4::lmer(
    Reaction ~ Days + offset(o) + (1 | Subject),
    d,
    REML = FALSE
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(fit, stats::lm(Reaction ~ Days + offset(o), d)),
    tolerance = 1e-6
  )
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), d, offset = o, weights = w)
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(
      fit,
      stats::lm(Reaction ~ Days, d, offset = o, weights = w),
      TRUE
    ),
    tolerance = 1e-6
  )
  expect_match(
    attr(table_regression(fit), "note"),
    "LR test vs linear regression",
    fixed = TRUE
  )
})

test_that("a lmer with a dropped coefficient keeps its LR test", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  set.seed(7)
  d <- lme4::sleepstudy
  d$w <- runif(nrow(d), 0.5, 2)
  d$o <- 5 * d$Days^2
  d$D2 <- 2 * d$Days
  # D2 is twice Days: lme4 drops it, and the model is the one without it. The
  # likelihood by REML depends on the columns, so the null has to drop it too.
  f <- Reaction ~ Days + D2 + (1 | Subject)
  chi2 <- function(fit) spicy:::.compute_null_model_lrt(fit)$chi2
  dropped <- suppressMessages(lme4::lmer(f, d))
  sound <- lme4::lmer(Reaction ~ Days + (1 | Subject), d)
  expect_named(lme4::fixef(dropped), c("(Intercept)", "Days"))
  expect_equal(
    chi2(dropped),
    .chi2_by_hand(sound, stats::lm(Reaction ~ Days, d), TRUE),
    tolerance = 1e-6
  )
  ml <- suppressMessages(lme4::lmer(f, d, REML = FALSE))
  expect_equal(
    chi2(ml),
    .chi2_by_hand(ml, stats::lm(Reaction ~ Days, d)),
    tolerance = 1e-6
  )
  wo <- suppressMessages(lme4::lmer(f, d, weights = w, offset = o))
  expect_equal(
    chi2(wo),
    .chi2_by_hand(
      wo,
      stats::lm(Reaction ~ Days, d, weights = w, offset = o),
      TRUE
    ),
    tolerance = 1e-6
  )

  # In the note, alone and beside the model without the column, and in the
  # tests of the random terms.
  test <- nb(paste0(
    "LR test vs linear regression, ",
    "\u03c7\u0304\u00b2(1) = 107.20, p < .001"
  ))
  note <- attr(table_regression(dropped), "note")
  expect_match(note, "Rank-deficient model", fixed = TRUE)
  expect_match(note, test, fixed = TRUE)
  both <- attr(
    table_regression(list(Dropped = dropped, Sound = sound)),
    "note"
  )
  expect_length(gregexpr(test, both, fixed = TRUE)[[1L]], 2L)
  long <- lapply(list(dropped, sound), function(fit) {
    out <- table_regression(fit, re_test = "lrt", output = "long")
    out[out$estimate_type %in% "vc", ]
  })
  expect_true(any(is.finite(long[[1L]]$p.value)))
  expect_equal(long[[1L]]$p.value, long[[2L]]$p.value, tolerance = 1e-6)
})

test_that("glmer: offset() and `offset =` reach the null", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .null_terms_data()
  oracle <- .chi2_by_hand(
    lme4::glmer(
      cnt ~ Days + (1 | Subject),
      d,
      family = poisson,
      offset = log(pop)
    ),
    stats::glm(cnt ~ Days, poisson, d, offset = log(pop))
  )
  fit <- lme4::glmer(
    cnt ~ Days + offset(log(pop)) + (1 | Subject),
    d,
    family = poisson
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    oracle,
    tolerance = 1e-6
  )
  fit <- lme4::glmer(
    cnt ~ Days + (1 | Subject),
    d,
    family = poisson,
    offset = log(pop)
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    oracle,
    tolerance = 1e-6
  )
})

test_that("glmmTMB: transformed terms in every formula, and `offset =`", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .null_terms_data()
  tmb <- function(...) suppressWarnings(glmmTMB::glmmTMB(...))
  fit <- tmb(
    k ~ log(x) + (1 | Subject),
    d,
    family = poisson,
    ziformula = ~ log(x)
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(
      fit,
      tmb(k ~ log(x), d, family = poisson, ziformula = ~ log(x))
    ),
    tolerance = 1e-6
  )
  fit <- tmb(
    cnt ~ Days + (1 | Subject),
    d,
    family = glmmTMB::nbinom2,
    dispformula = ~ factor(z)
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(
      fit,
      tmb(cnt ~ Days, d, family = glmmTMB::nbinom2, dispformula = ~ factor(z))
    ),
    tolerance = 1e-6
  )
  fit <- glmmTMB::glmmTMB(
    cnt ~ Days + (1 | Subject),
    d,
    family = poisson,
    offset = log(pop)
  )
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(fit, stats::glm(cnt ~ Days, poisson, d, offset = log(pop))),
    tolerance = 1e-6
  )
})

test_that("clmm: a transformed term reaches the null", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- .null_terms_data()
  fit <- ordinal::clmm(ord ~ log(x) + factor(z) + (1 | Subject), data = d)
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(fit, ordinal::clm(ord ~ log(x) + factor(z), data = d)),
    tolerance = 1e-6
  )
})

test_that("the gls null gives no value with an offset", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  expect_identical(
    spicy:::.null_reml_loglik_lm(
      Reaction ~ Days + offset(o),
      .null_terms_data()
    ),
    NA_real_
  )
})

test_that(".rhs_on_frame() names frame columns and keeps bars and offsets", {
  skip_on_cran()
  fr <- data.frame(1, 2, 3, 4, check.names = FALSE)
  names(fr) <- c("log(x)", "z", "offset(log(p))", "(offset)")
  out <- spicy:::.rhs_on_frame(
    quote(log(x):z + offset(log(p)) + (log(x) | g)),
    fr,
    offset = TRUE
  )
  expect_identical(
    deparse1(out, backtick = TRUE),
    "`log(x)`:z + offset(`offset(log(p))`) + (log(x) | g) + offset(`(offset)`)"
  )
})

test_that("the null keeps an offset() of glmmTMB and of glmer.nb", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Owls
  f <- SiblingNegotiation ~
    FoodTreatment + ArrivalTime + offset(log(BroodSize)) + (1 | Nest)
  g0 <- function(family) {
    stats::glm(
      SiblingNegotiation ~ FoodTreatment + ArrivalTime,
      offset = log(BroodSize),
      family = family,
      data = d
    )
  }
  # 332.4426 on Owls, as the glmer of the same model.
  fit <- glmmTMB::glmmTMB(f, family = poisson, data = d)
  expect_equal(
    spicy:::.compute_null_model_lrt(fit)$chi2,
    .chi2_by_hand(fit, g0(poisson)),
    tolerance = 1e-4
  )
  # glmer.nb: the glm at the fitted theta (13.50796).
  nb <- suppressWarnings(lme4::glmer.nb(f, data = d))
  theta <- lme4::getME(nb, "glmer.nb.theta")
  expect_equal(
    spicy:::.compute_null_model_lrt(nb)$chi2,
    .chi2_by_hand(nb, g0(MASS::negative.binomial(theta))),
    tolerance = 1e-6
  )
})

test_that("a null of the LR test whose fit fails is said", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    family = binomial,
    data = lme4::cbpp
  )
  # A null formula on a column the frame does not hold: glm() fails.
  local_mocked_bindings(.rhs_on_frame = function(...) quote(no_such_column))
  expect_warning(
    out <- spicy:::.null_lrt_merMod(m),
    class = "spicy_fallback"
  )
  expect_null(out)
})

test_that("a glmmTMB null without a log-likelihood is said", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    glmmTMB::Salamanders,
    poisson
  )
  real <- glmmTMB::glmmTMB
  tried <- 0L
  # logLik() gives none to a fit whose Hessian is not positive definite.
  local_mocked_bindings(
    glmmTMB = function(...) {
      tried <<- tried + 1L
      null <- real(...)
      null$sdr$pdHess <- FALSE
      null
    },
    .package = "glmmTMB"
  )
  expect_warning(
    expect_null(.compute_null_model_lrt(fit)),
    "Its Hessian matrix is not positive definite.",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  # From the default start, then from the coefficients of the fit.
  expect_identical(tried, 2L)
})

test_that("a failed null is said once per table, side by side or stacked", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m1 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    family = binomial,
    data = lme4::cbpp
  )
  m2 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ 1 + (1 | herd),
    family = binomial,
    data = lme4::cbpp
  )
  # Two models, two different errors: one warning names both models and
  # keeps each error with its model.
  local_mocked_bindings(
    .rhs_on_frame = function(rhs, ...) {
      if ("period" %in% all.vars(rhs)) quote(col_a) else quote(col_b)
    }
  )
  for (layout in c("columns", "stacked")) {
    msgs <- character()
    withCallingHandlers(
      table_regression(list(m1, m2), layout = layout),
      spicy_fallback = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(msgs, 1L)
    expect_match(msgs, "note for Model 1, Model 2:", fixed = TRUE)
    expect_match(msgs, "Model 1: [^\n]*col_a")
    expect_match(msgs, "Model 2: [^\n]*col_b")
  }
  # One model: the text names none.
  expect_warning(
    table_regression(m1),
    "left out of the note: the model without",
    class = "spicy_fallback"
  )
})

test_that("no warning where the LR test is not attempted", {
  skip_on_cran()
  # Not a mixed model: the test is not tried, and nothing is said.
  expect_no_warning(
    expect_null(spicy:::.compute_null_model_lrt(lm(mpg ~ wt, mtcars)))
  )
})

test_that("the null model of the LR test is not fitted under show_re = FALSE", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  fitted <- 0L
  real <- .null_lrt_merMod
  local_mocked_bindings(
    .null_lrt_merMod = function(fit) {
      fitted <<- fitted + 1L
      real(fit)
    }
  )
  shown <- table_regression(fit, output = "long")
  expect_identical(fitted, 1L)
  hidden <- table_regression(fit, show_re = FALSE, output = "long")
  expect_identical(fitted, 1L)
  # The coefficients and the fit statistics are those of the full table.
  same <- shown[!shown$estimate_type %in% "vc", ]
  expect_equal(hidden$estimate, same$estimate)
})
