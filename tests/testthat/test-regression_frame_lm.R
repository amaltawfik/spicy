# ---------------------------------------------------------------------------
# Phase 0b sub-step 2 tests: as_regression_frame.lm() / .glm().
#
# Validates that the strangler-fig wrappers produce frames that:
#   * pass validate_regression_frame() on the documented schema
#   * preserve the legacy extractor's numeric content (no silent drift)
#   * cross-validate (when packages are installed) against parameters and
#     marginaleffects as oracles, with explicit argument pinning per the
#     audit discipline in dev/design_as_regression_frame.md section 7
# ---------------------------------------------------------------------------

# ---- Shared fixtures ------------------------------------------------------

# `sochealth` is the bundled survey-style data frame in spicy. Using it
# matches the audit-with-real-data rule (memory: audit_real_data_varied_inputs).
.fixture_lm <- function() {
  lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
}

.fixture_lm_multilevel <- function() {
  # Multi-level treatment-coded factor stress test. sochealth ships
  # `income_group` as an ordered factor (polynomial contrasts produce
  # `.L` / `.Q` / `.C` columns instead of per-level coefficients), so
  # we coerce to plain `factor` here to exercise factor_level_pos and
  # the reference-row path under contr.treatment -- the convention
  # `as_regression_frame.lm()` is designed for.
  d <- sochealth
  d$inc <- factor(
    as.character(d$income_group),
    levels = c("Low", "Lower middle", "Upper middle", "High")
  )
  lm(wellbeing_score ~ inc + sex, data = d)
}

.fixture_glm_logistic <- function() {
  # smoking is a binary factor in sochealth; a simple logistic fit
  # exercises the glm path including family / pseudo_r2 / exponentiate.
  d <- sochealth
  d$smoker_bin <- as.integer(d$smoking == "Yes")
  glm(
    smoker_bin ~ age + sex + physical_activity,
    data = d,
    family = binomial(link = "logit")
  )
}


# ---- lm: schema validity --------------------------------------------------

test_that("as_regression_frame.lm() produces a schema-valid frame", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  expect_invisible(validate_regression_frame(frame))
})

test_that("as_regression_frame.lm() attaches required attributes", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  expect_identical(attr(frame, "spicy_frame_version"), spicy_frame_version())
  # The fit attribute round-trips the original object so downstream AME
  # and refit-standardization can read it without re-fitting.
  expect_identical(attr(frame, "fit"), fit)
})

test_that("as_regression_frame.lm() populates required info fields correctly", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  info <- frame$info

  expect_identical(info$class, "lm")
  expect_identical(info$family$family, "gaussian")
  expect_identical(info$family$link, "identity")
  expect_identical(info$dv, "wellbeing_score")
  expect_identical(as.integer(info$n_obs), as.integer(stats::nobs(fit)))
  expect_identical(info$weights_kind, "none")
  expect_identical(info$random_effects, spicy:::empty_random_effects())
  expect_null(info$n_groups)
  expect_identical(info$ci_level, 0.95)
  expect_identical(info$ci_method, "wald")
  # The canon, not the "classical" synonym the argument still spells:
  # new_regression_frame() normalizes on the way in (register n. 228).
  expect_identical(info$vcov_kind, "model")
  # The wording the note prints ("Std. errors: classical (OLS)."): the
  # label goes through the registry derivation of the footer.
  expect_identical(info$vcov_label, "classical (OLS)")
})

test_that("as_regression_frame.lm() reports lm capabilities", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  sp <- frame$info$supports
  expect_true(sp$ame)
  expect_true(sp$partial_effect_size)
  expect_true(sp$classical_r2)
  expect_true(sp$nested_lrt)
  expect_false(sp$exponentiate)
  expect_true(sp$standardise_refit)
})

test_that("as_regression_frame.lm() preserves fit_stats from legacy extractor", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  fs <- frame$info$fit_stats

  # Required schema field
  expect_identical(as.integer(fs$nobs), as.integer(stats::nobs(fit)))

  # Schema-named aliases (additive on top of legacy keys; sub-step 4 will
  # pick a canonical naming).
  expect_equal(fs$r_squared, summary(fit)$r.squared, tolerance = 1e-10)
  expect_equal(fs$adj_r_squared, summary(fit)$adj.r.squared, tolerance = 1e-10)
  expect_equal(fs$aic, stats::AIC(fit), tolerance = 1e-10)
  expect_equal(fs$bic, stats::BIC(fit), tolerance = 1e-10)
  expect_equal(fs$log_lik, as.numeric(stats::logLik(fit)), tolerance = 1e-10)

  # Legacy keys still present (sub-step 4 will delete the legacy aliases
  # once downstream consumers all migrate to the schema names).
  expect_true(!is.null(fs$r2))
  expect_true(!is.null(fs$AIC))
})


# ---- lm: coefs reshape ----------------------------------------------------

test_that("coefs has one B row per legacy coefficient (excluding ref rows)", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  # Reference rows also carry estimate_type = "B" but they are
  # placeholders (NA estimate, is_ref = TRUE) emitted by
  # `build_reference_rows()` -- they don't correspond to a fitted
  # coefficient, so we exclude them from the count.
  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
  legacy_coefs <- stats::coef(fit)
  expect_identical(nrow(b_rows), length(legacy_coefs))
})

test_that("coefs estimates match coef(fit) for non-factor and factor terms", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
  legacy_coefs <- stats::coef(fit)
  # Match by term name; numeric agreement to machine precision (we pass
  # through the legacy values, no re-computation).
  for (nm in names(legacy_coefs)) {
    row <- b_rows[b_rows$term == nm, ]
    expect_equal(
      row$estimate,
      unname(legacy_coefs[nm]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})

test_that("coefs SE / CI / p match summary(fit) for non-factor terms", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
  sm <- summary(fit)$coefficients

  for (nm in rownames(sm)) {
    row <- b_rows[b_rows$term == nm, ]
    expect_equal(
      row$std_error,
      unname(sm[nm, "Std. Error"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
    expect_equal(
      row$statistic,
      unname(sm[nm, "t value"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
    expect_equal(
      row$p_value,
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})

test_that("coefs CI matches confint(fit)", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  ci_legacy <- stats::confint(fit, level = 0.95)
  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
  for (nm in rownames(ci_legacy)) {
    row <- b_rows[b_rows$term == nm, ]
    expect_equal(
      row$ci_lower,
      unname(ci_legacy[nm, 1]),
      tolerance = 1e-8,
      info = paste("term:", nm)
    )
    expect_equal(
      row$ci_upper,
      unname(ci_legacy[nm, 2]),
      tolerance = 1e-8,
      info = paste("term:", nm)
    )
  }
})


# ---- lm: factor structure -------------------------------------------------

test_that("factor coefs carry parent_var, label, and factor_level_pos", {
  fit <- .fixture_lm_multilevel()
  frame <- as_regression_frame(fit)

  # Pick the rows that came from the multi-level factor `inc`.
  factor_rows <- frame$coefs[
    !is.na(frame$coefs$factor_level_pos) &
      frame$coefs$parent_var == "inc",
  ]
  expect_gt(nrow(factor_rows), 0L)

  # parent_var is the variable name (not the level concatenation).
  expect_true(all(factor_rows$parent_var == "inc"))

  # label is the bare level name (no variable prefix). Each label
  # appears among the variable's defined levels.
  inc_levels <- c("Low", "Lower middle", "Upper middle", "High")
  expect_true(all(factor_rows$label %in% inc_levels))

  # factor_level_pos is a 1-based index into levels(). Always positive
  # for actual factor coefficients (reference rows handled separately).
  expect_true(all(factor_rows$factor_level_pos >= 1L))
})

test_that("non-factor predictors get fallback parent_var = label = term", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)
  # `age` is numeric -- no factor metadata.
  age_row <- frame$coefs[frame$coefs$term == "age", ]
  expect_identical(age_row$parent_var, "age")
  expect_identical(age_row$label, "age")
  expect_true(is.na(age_row$factor_level_pos))
})

test_that("reference rows are marked is_ref and have NA estimate", {
  fit <- .fixture_lm_multilevel()
  frame <- as_regression_frame(fit)
  ref_rows <- frame$coefs[frame$coefs$is_ref, ]
  # income_group has at least one reference row under contr.treatment.
  expect_gt(nrow(ref_rows), 0L)
  expect_true(all(is.na(ref_rows$estimate)))
  expect_true(all(is.na(ref_rows$std_error)))
  expect_true(all(is.na(ref_rows$ci_lower)))
  expect_true(all(is.na(ref_rows$ci_upper)))
})


# ---- glm: schema validity + class-specific bits ---------------------------

test_that("as_regression_frame.glm() produces a schema-valid frame", {
  fit <- .fixture_glm_logistic()
  frame <- as_regression_frame(fit)
  expect_invisible(validate_regression_frame(frame))
})

test_that("as_regression_frame.glm() populates family from the fit", {
  fit <- .fixture_glm_logistic()
  frame <- as_regression_frame(fit)
  expect_identical(frame$info$class, "glm")
  expect_identical(frame$info$family$family, "binomial")
  expect_identical(frame$info$family$link, "logit")
})

test_that("as_regression_frame.glm() reports glm capabilities", {
  fit <- .fixture_glm_logistic()
  frame <- as_regression_frame(fit)
  sp <- frame$info$supports
  expect_true(sp$ame)
  expect_true(sp$partial_effect_size) # partial chi^2 path
  expect_false(sp$classical_r2) # use pseudo_r2 instead
  expect_true(sp$nested_lrt)
  expect_true(sp$exponentiate) # OR / RR / IRR on response scale
  expect_true(sp$standardise_refit)
})

test_that("as_regression_frame.glm() carries pseudo_r2 with all three methods", {
  fit <- .fixture_glm_logistic()
  frame <- as_regression_frame(fit)
  pr2 <- frame$info$fit_stats$pseudo_r2
  expect_type(pr2, "list")
  expect_named(pr2, c("mcfadden", "nagelkerke", "tjur"), ignore.order = TRUE)
  expect_true(is.finite(pr2$mcfadden))
  expect_true(is.finite(pr2$nagelkerke))
  expect_true(is.finite(pr2$tjur))
})


# ---- vcov: HC* path -------------------------------------------------------

test_that("vcov = 'HC3' is reflected in vcov_kind and vcov_label", {
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit, vcov = "HC3")
  expect_identical(frame$info$vcov_kind, "HC3")
  expect_identical(frame$info$vcov_label, "heteroskedasticity-robust (HC3)")
})

test_that("the standard-error sentence prints the frame's label once, in each language", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  skip_if_not_installed("survival")
  fits <- list(
    lm = .fixture_lm(),
    glm = .fixture_glm_logistic(),
    negbin = MASS::glm.nb(Days ~ Sex + Age, data = MASS::quine),
    lmer = lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy),
    coxph = survival::coxph(
      survival::Surv(time, status) ~ age + sex,
      data = survival::lung
    )
  )
  expected <- list(
    en = c(
      lm = "Std. errors: classical (OLS).",
      glm = "Std. errors: classical (Fisher information).",
      negbin = "Std. errors: classical (Fisher information).",
      lmer = "Std. errors: classical (model-based).",
      coxph = "Std. errors: classical (Fisher information)."
    ),
    fr = c(
      lm = "Erreurs standards\u00A0: classiques (MCO).",
      glm = "Erreurs standards\u00A0: classiques (information de Fisher).",
      negbin = "Erreurs standards\u00A0: classiques (information de Fisher).",
      lmer = "Erreurs standards\u00A0: classiques (fond\u00E9es sur le mod\u00E8le).",
      coxph = "Erreurs standards\u00A0: classiques (information de Fisher)."
    )
  )
  for (lang in names(expected)) {
    withr::local_options(spicy.language = lang)
    for (cls in names(fits)) {
      note <- attr(table_regression(fits[[cls]]), "note")
      # One sentence, exactly this one: a label wrapped twice
      # ("classical (classical (OLS))") or printed twice fails here.
      expect_identical(
        regmatches(
          note,
          gregexpr("(Std\\. errors|Erreurs standards)[^.]*\\.", note)
        )[[1L]],
        expected[[lang]][[cls]],
        info = paste(lang, cls)
      )
      # The frame holds the very label the sentence prints.
      expect_identical(
        spicy_fmt(
          "note_std_errors_single",
          as_regression_frame(fits[[cls]])$info$vcov_label
        ),
        expected[[lang]][[cls]],
        info = paste(lang, cls)
      )
    }
  }
})

test_that("HC3 standard errors differ from classical (sanity check)", {
  fit <- .fixture_lm()
  f_classical <- as_regression_frame(fit, vcov = "classical")
  f_hc3 <- as_regression_frame(fit, vcov = "HC3")

  # Pick the same non-reference B row in both frames and confirm the
  # SE moved -- HC3 is a different estimator than the OLS classical
  # one. We don't pin a specific magnitude, just non-equality.
  pick <- function(fr, term) {
    r <- fr$coefs[fr$coefs$term == term & fr$coefs$estimate_type == "B", ]
    r$std_error
  }
  se_classical <- pick(f_classical, "age")
  se_hc3 <- pick(f_hc3, "age")
  expect_false(isTRUE(all.equal(se_classical, se_hc3, tolerance = 1e-6)))
})


# ---- Oracle: parameters::model_parameters() -------------------------------

test_that("lm coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fixture_lm()
  frame <- as_regression_frame(fit)

  # Per audit discipline: pin every argument explicitly so future default
  # drift in parameters does not break this test.
  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    standardize = NULL,
    test = NULL
  )

  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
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
      tolerance = 1e-8,
      info = paste("oracle B mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-8,
      info = paste("oracle SE mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$ci_lower,
      oracle_row$CI_low,
      tolerance = 1e-6,
      info = paste("oracle CI lower mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$ci_upper,
      oracle_row$CI_high,
      tolerance = 1e-6,
      info = paste("oracle CI upper mismatch on term:", nm)
    )
    expect_equal(
      spicy_row$p_value,
      oracle_row$p,
      tolerance = 1e-8,
      info = paste("oracle p mismatch on term:", nm)
    )
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})

test_that("glm coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fixture_glm_logistic()
  frame <- as_regression_frame(fit)

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    standardize = NULL,
    test = NULL,
    exponentiate = FALSE
  )

  b_rows <- frame$coefs[
    frame$coefs$estimate_type == "B" & !frame$coefs$is_ref,
  ]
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
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})


# ---- Unsupported class -- the default fallback still wins ----------------

test_that("a non-lm class falls through to the default error", {
  expect_error(
    as_regression_frame(structure(list(), class = "made_up_fit")),
    class = "spicy_unsupported_class"
  )
})


# ============================================================================
# Phase 3 matrix – rd-core:vcov-matrix-lm-glm-all (lm half)
# ============================================================================

test_that("lm supports every HC* estimator with the sandwich oracle", {
  skip_if_not_installed("sandwich")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  nm <- names(coef(fit))
  for (hc in paste0("HC", 0:5)) {
    out <- table_regression(fit, vcov = hc)
    s <- as_structured(out)
    rows <- match(nm, s$body$Variable)
    expect_false(anyNA(rows), info = hc)
    oracle <- sqrt(diag(sandwich::vcovHC(fit, type = hc)))
    expect_equal(
      s$body$SE[rows],
      unname(oracle[nm]),
      tolerance = 1e-10,
      info = hc
    )
  }
})

test_that("lm supports every CR* estimator with the clubSandwich oracle", {
  skip_if_not_installed("clubSandwich")
  d <- sochealth
  fit <- lm(wellbeing_score ~ age, data = d)
  cl <- d$region
  nm <- names(coef(fit))
  for (cr in paste0("CR", 0:3)) {
    out <- table_regression(fit, vcov = cr, cluster = cl)
    s <- as_structured(out)
    rows <- match(nm, s$body$Variable)
    expect_false(anyNA(rows), info = cr)
    oracle <- sqrt(diag(as.matrix(
      clubSandwich::vcovCR(fit, cluster = cl, type = cr)
    )))
    expect_equal(
      s$body$SE[rows],
      unname(oracle[seq_along(nm)]),
      tolerance = 1e-8,
      info = cr
    )
  }
})

test_that("lm jackknife matches the manual leave-one-out oracle", {
  mt2 <- mtcars
  mt2$cyl <- factor(mt2$cyl)
  fit <- lm(mpg ~ wt + cyl, data = mt2)
  out <- table_regression(fit, vcov = "jackknife")
  s <- as_structured(out)
  rows <- match(c("(Intercept)", "wt", "6", "8"), trimws(s$body$Variable))
  # Independent oracle: n leave-one-out lm() refits, Tukey scaling
  n <- nrow(mt2)
  beta_loo <- t(vapply(
    seq_len(n),
    function(i) coef(lm(mpg ~ wt + cyl, data = mt2[-i, ])),
    numeric(length(coef(fit)))
  ))
  centered <- sweep(beta_loo, 2L, colMeans(beta_loo))
  vc <- (n - 1L) / n * crossprod(centered)
  expect_equal(
    s$body$SE[rows],
    unname(sqrt(diag(vc))),
    tolerance = 1e-8
  )
})

test_that("lm bootstrap runs and reports finite resampled SEs", {
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  set.seed(20260801)
  out <- table_regression(fit, vcov = "bootstrap", boot_n = 40L)
  s <- as_structured(out)
  rows <- match(names(coef(fit)), s$body$Variable)
  expect_true(all(is.finite(s$body$SE[rows])))
  expect_match(attr(out, "note"), "bootstrap", ignore.case = TRUE)
})

test_that("a model without its model frame or its data is refused", {
  skip_on_cran()
  e <- new.env()
  local(
    {
      gone <- data.frame(y = stats::rnorm(20), x = stats::rnorm(20))
      m <- stats::lm(y ~ x, gone, model = FALSE)
    },
    envir = e
  )
  rm(list = "gone", envir = e)
  expect_error(
    table_regression(e$m),
    "has no model frame, and its data `gone` cannot be read",
    class = "spicy_invalid_data"
  )
})

test_that("a linear model whose response is a factor is refused", {
  skip_on_cran()
  d <- transform(
    mtcars,
    f = factor(am),
    o = factor(gear, ordered = TRUE)
  )
  refused <- function(object, message) {
    err <- expect_error(object, class = "spicy_unsupported")
    for (text in message) {
      expect_match(conditionMessage(err), text, fixed = TRUE)
    }
  }
  why <- c(
    "The response of this `lm` model is a factor.",
    "fitted it on the integer codes of its levels",
    "fit `glm(family = binomial)`"
  )
  # lm() itself warns of the factor.
  two <- suppressWarnings(lm(f ~ wt, data = d))
  bare <- suppressWarnings(lm(o ~ wt, data = d, model = FALSE))
  num <- lm(mpg ~ wt, data = d)
  refused(table_regression(two), why)
  expect_no_warning(refused(table_regression(bare), why))
  refused(table_regression(list(num, two)), why)
  refused(as_regression_frame(two), why)
  refused(
    table_regression_outcomes(
      outcomes = list(am = two, mpg = num),
      exposure = wt
    ),
    why
  )
  skip_if_not_installed("estimatr")
  # Labels that are not numbers leave estimatr without a coefficient.
  d$g <- factor(d$am, labels = c("auto", "manual"))
  for (cls in c("lm_robust", "iv_robust")) {
    fit <- suppressWarnings(suppressMessages(switch(
      cls,
      lm_robust = estimatr::lm_robust(g ~ wt, data = d),
      iv_robust = estimatr::iv_robust(g ~ wt | hp, data = d)
    )))
    msg <- c(
      sprintf("The response of this `%s` model is a factor.", cls),
      sprintf("`%s()` estimated no coefficient from its labels.", cls),
      "Code a factor with two levels 0/1"
    )
    refused(table_regression(fit), msg)
    refused(as_regression_frame(fit), msg)
  }
  # Labels 0 and 1 are read as numbers: the model of the 0/1 variable.
  fit <- suppressWarnings(estimatr::lm_robust(f ~ wt, data = d))
  td <- as.data.frame(broom::tidy(table_regression(fit)))
  expect_equal(td$estimate, unname(coef(lm(am ~ wt, data = d))))
  expect_true(all(td$std.error > 0))
})

test_that("a logical response is a linear probability model", {
  skip_on_cran()
  d <- transform(mtcars, l = am == 1)
  rows <- function(fit) {
    td <- as.data.frame(broom::tidy(table_regression(fit)))
    td[, c("term", "estimate", "std.error", "p.value")]
  }
  expect_no_warning(got <- rows(lm(l ~ wt, data = d)))
  expect_equal(nrow(got), 2L)
  expect_equal(got, rows(lm(am ~ wt, data = d)))
  # A factor response stays with the models that read it.
  bin <- glm(factor(am) ~ wt, data = d, family = binomial)
  expect_equal(rows(bin)$estimate, unname(coef(bin)))
  skip_if_not_installed("estimatr")
  got <- rows(estimatr::lm_robust(l ~ wt, data = d))
  expect_equal(got$estimate, unname(coef(lm(am ~ wt, data = d))))
})

# Two and three ordered categories cut from the same numeric outcome.
coded_data <- function() {
  withr::local_seed(20261228)
  d <- data.frame(
    x = stats::rnorm(120L),
    id = factor(rep(1:30, each = 4L)),
    t = factor(rep(1:4, 30L))
  )
  y <- d$x + stats::rnorm(120L)
  d$two <- factor(y > 0, labels = c("no", "yes"))
  d$three <- cut(y, c(-Inf, -1, 1, Inf), labels = c("lo", "mid", "hi"))
  d
}

# The table of `fit`, which warns once that its response is a factor.
expect_codes_warned <- function(fit, cls) {
  said <- list()
  tab <- withCallingHandlers(
    table_regression(fit),
    spicy_caveat = function(w) {
      said <<- c(said, list(w))
      invokeRestart("muffleWarning")
    }
  )
  text <- vapply(said, conditionMessage, "")
  text <- grep("is a factor", text, value = TRUE)
  expect_length(text, 1L)
  for (part in c(
    sprintf("The response of this `%s` model is a factor.", cls),
    "on the integer codes of its levels",
    "a linear model of a 0/1 variable or `glm(family = binomial)`",
    "`MASS::polr()` or `nnet::multinom()`"
  )) {
    expect_match(text, part, fixed = TRUE)
  }
  as.data.frame(broom::tidy(tab))
}

test_that("an ols or a gls of a factor warns that it is fitted on the codes", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- coded_data()
  for (v in c("two", "three")) {
    ref <- unname(coef(lm(as.integer(d[[v]]) ~ d$x)))
    form <- stats::reformulate("x", v)
    if (requireNamespace("rms", quietly = TRUE)) {
      fit <- suppressWarnings(rms::ols(form, data = d))
      expect_equal(expect_codes_warned(fit, "ols")$estimate, ref)
    }
    skip_if_not_installed("nlme")
    fit <- suppressWarnings(eval(bquote(nlme::gls(.(form), data = d))))
    expect_equal(expect_codes_warned(fit, "gls")$estimate, ref)
  }
})

test_that("an rq of a factor warns that it is fitted on the codes", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("quantreg")
  d <- coded_data()
  d$code <- as.integer(d$three)
  fit <- suppressWarnings(quantreg::rq(three ~ x, data = d))
  td <- expect_codes_warned(fit, "rq")
  ref <- quantreg::rq(code ~ x, data = d)
  expect_equal(td$estimate, unname(coef(ref)))
})

test_that("an lmrob of a factor warns that it is fitted on the codes", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("robustbase")
  d <- coded_data()
  d$code <- as.integer(d$three)
  withr::local_seed(1)
  fit <- suppressWarnings(robustbase::lmrob(three ~ x, data = d))
  td <- expect_codes_warned(fit, "lmrob")
  expect_equal(td$estimate, unname(coef(fit)))
})

test_that("an mmrm of a factor warns that it is fitted on the codes", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("mmrm")
  d <- coded_data()
  fit <- mmrm::mmrm(three ~ x + cs(t | id), data = d)
  td <- expect_codes_warned(fit, "mmrm")
  d$code <- as.integer(d$three)
  ref <- mmrm::mmrm(code ~ x + cs(t | id), data = d)
  expect_equal(td$estimate, unname(coef(ref)), tolerance = 1e-3)
})

test_that("a glmmTMB warns of a factor of three levels, not of two", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("glmmTMB")
  d <- coded_data()
  fit <- glmmTMB::glmmTMB(three ~ x, data = d)
  td <- expect_codes_warned(fit, "glmmTMB")
  # The codes of glmmTMB start at 0.
  ref <- unname(coef(lm(as.integer(d$three) - 1 ~ d$x)))
  expect_equal(td$estimate, ref, tolerance = 1e-3)
  expect_no_warning(
    td <- broom::tidy(table_regression(glmmTMB::glmmTMB(two ~ x, data = d)))
  )
  ref <- unname(coef(lm(as.integer(d$two) - 1 ~ d$x)))
  expect_equal(td$estimate, ref, tolerance = 1e-3)
  # A binomial or an ordinal model reads the factor.
  expect_no_warning(table_regression(
    glmmTMB::glmmTMB(three ~ x, data = d, family = binomial)
  ))
  skip_if_not("ordinal" %in% getNamespaceExports("glmmTMB"))
  d$three <- factor(d$three, ordered = TRUE)
  fit <- glmmTMB::glmmTMB(three ~ x, data = d, family = glmmTMB::ordinal())
  expect_no_warning(table_regression(fit))
})

test_that("each model of a factor warns, in a table of outcomes too", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- coded_data()
  d$num <- as.integer(d$two)
  fits <- suppressWarnings(list(
    a = rms::ols(two ~ x, data = d),
    b = rms::ols(num ~ x, data = d)
  ))
  for (one in list(
    function() table_regression(fits),
    function() table_regression_outcomes(outcomes = fits, exposure = x)
  )) {
    n <- 0L
    withCallingHandlers(
      one(),
      spicy_caveat = function(w) {
        n <<- n + 1L
        expect_match(conditionMessage(w), "of this `ols` model is a factor")
        invokeRestart("muffleWarning")
      }
    )
    expect_equal(n, 1L)
  }
})

# The rows of the table of `fit`, whose one warning, of any class, is that
# its response is a factor. The outcome is left out: a twin has another.
coded_rows <- function(fit, ...) {
  said <- list()
  tab <- withCallingHandlers(
    table_regression(fit, ...),
    warning = function(w) {
      said <<- c(said, list(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(said, 1L)
  expect_s3_class(said[[1L]], "spicy_caveat")
  expect_match(conditionMessage(said[[1L]]), "is a factor", fixed = TRUE)
  td <- as.data.frame(broom::tidy(tab))
  td[setdiff(names(td), "outcome")]
}
twin_rows <- function(fit, ...) {
  td <- as.data.frame(broom::tidy(table_regression(fit, ...)))
  td[setdiff(names(td), "outcome")]
}
coded_twins <- function() {
  d <- coded_data()
  d$g <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  d$code <- as.integer(d$three)
  d$ord <- factor(d$three, ordered = TRUE)
  d
}
with_ame <- c("b", "se", "ame", "ame_se")

test_that("an rq of a factor has one warning and the rows of its codes", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("quantreg")
  skip_if_not_installed("marginaleffects")
  d <- coded_twins()
  # On so few values, rq() warns that its solution may be nonunique.
  ref <- suppressWarnings(quantreg::rq(code ~ x + g, data = d))
  for (v in c("three", "ord")) {
    form <- stats::reformulate(c("x", "g"), v)
    fit <- suppressWarnings(quantreg::rq(form, data = d))
    expect_equal(coded_rows(fit), twin_rows(ref))
    expect_equal(
      coded_rows(fit, show_columns = with_ame),
      twin_rows(ref, show_columns = with_ame)
    )
  }
  # The one estimator that reads the residuals of the fit.
  expect_equal(coded_rows(fit, vcov = "iid"), twin_rows(ref, vcov = "iid"))
})

test_that("an ols of a factor has the AME of its codes, still checked", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects")
  d <- coded_twins()
  fit <- suppressWarnings(rms::ols(three ~ x + g, data = d))
  ref <- rms::ols(code ~ x + g, data = d)
  td <- coded_rows(fit, show_columns = with_ame)
  expect_equal(sum(td$estimate_type == "ame"), 3L)
  expect_equal(td, twin_rows(ref, show_columns = with_ame))
  # A basis rebuilt from the data it is evaluated on is still seen.
  fit <- suppressWarnings(rms::ols(three ~ scale(x) + g, data = d))
  expect_type(.ame_prediction_check(fit, d), "character")
})

test_that("the data of a gls of a factor are found by its predictions", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("nlme")
  skip_if_not_installed("marginaleffects")
  d <- coded_twins()
  ref <- nlme::gls(code ~ x + g, data = d)
  for (v in c("three", "ord")) {
    form <- stats::reformulate(c("x", "g"), v)
    fit <- suppressWarnings(eval(bquote(nlme::gls(.(form), data = d))))
    td <- coded_rows(fit, show_columns = with_ame)
    expect_true("g" %in% td$factor_term)
    expect_equal(td, twin_rows(ref, show_columns = with_ame), tolerance = 1e-6)
  }
  # A predictor changed since the fit, or gone: these are not its data.
  expect_true(.nlme_rows_match_fit(fit, d))
  expect_false(.nlme_rows_match_fit(fit, transform(d, x = x + 1)))
  expect_false(.nlme_rows_match_fit(fit, d[setdiff(names(d), "x")]))
})

test_that("the AME of an lmrob, mmrm or glmmTMB of a factor are its codes'", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- coded_twins()
  same <- function(fit, ref, tolerance) {
    ame <- function(td) {
      td <- td[td$estimate_type == "ame", ]
      expect_equal(nrow(td), 3L)
      td[c("term", "estimate", "std.error")]
    }
    expect_equal(
      ame(coded_rows(fit, show_columns = with_ame)),
      ame(twin_rows(ref, show_columns = with_ame)),
      tolerance = tolerance
    )
  }
  if (requireNamespace("robustbase", quietly = TRUE)) {
    lmrob <- function(form) {
      withr::local_seed(1)
      suppressWarnings(robustbase::lmrob(form, data = d))
    }
    same(lmrob(three ~ x + g), lmrob(code ~ x + g), 1e-3)
  }
  if (requireNamespace("mmrm", quietly = TRUE)) {
    same(
      mmrm::mmrm(three ~ x + g + cs(t | id), data = d),
      mmrm::mmrm(code ~ x + g + cs(t | id), data = d),
      1e-3
    )
  }
  if (requireNamespace("glmmTMB", quietly = TRUE)) {
    same(
      glmmTMB::glmmTMB(three ~ x + g, data = d),
      glmmTMB::glmmTMB(code ~ x + g, data = d),
      1e-3
    )
  }
})

test_that("a fit without its model frame is refused on data that changed", {
  skip_on_cran()
  whole <- transform(mtcars, heavy = wt > 3)
  d <- whole
  fits <- list(
    lm(mpg ~ hp + offset(wt), data = d, model = FALSE),
    glm(am ~ hp, family = binomial, data = d, model = FALSE),
    glm(am ~ hp, family = binomial, data = d, model = FALSE, y = FALSE),
    glm(heavy ~ hp, family = binomial, data = d, model = FALSE)
  )
  refused <- "has no model frame, and its data `d` are no longer those"
  for (fit in fits) {
    d <- whole
    expect_s3_class(table_regression(fit), "spicy_table")
    d <- transform(whole, hp = rev(hp))
    expect_error(table_regression(fit), refused, class = "spicy_error")
    d <- whole[1:20, ]
    expect_error(table_regression(fit), refused, class = "spicy_error")
  }
  # The response changed.
  d <- transform(whole, mpg = rev(mpg))
  expect_error(table_regression(fits[[1L]]), refused, class = "spicy_error")
})

test_that("the data of a fit without its model frame are compared in its units", {
  skip_on_cran()
  for (unit in c(1e-9, 1, 1e12)) {
    whole <- transform(mtcars, y = mpg * unit, x = hp * unit)
    d <- whole
    fits <- list(
      lm(y ~ x, data = d, model = FALSE),
      glm(y ~ x, data = d, model = FALSE)
    )
    # Fitted values that are 0 but for the rounding.
    centered <- lm(I(y - mean(y)) ~ 1, data = d, model = FALSE)
    expect_true(.lm_frame_gives_fit(centered))
    for (fit in fits) {
      d <- whole
      expect_true(.lm_frame_gives_fit(fit))
      d <- transform(whole, x = rev(x))
      expect_false(.lm_frame_gives_fit(fit))
      d <- transform(whole, y = rev(y))
      expect_false(.lm_frame_gives_fit(fit))
    }
  }
})

test_that("an lm without its model frame has the table of the whole one", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- transform(mtcars, cyl = factor(cyl))
  stats::contrasts(d$cyl) <- stats::contr.sum(3)
  long <- function(fit) {
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ))
  }
  whole <- long(lm(mpg ~ hp + cyl, data = d))
  expect_gt(sum(is.finite(whole$estimate[whole$estimate_type == "ame"])), 2L)
  # R warns, each time it reads these data again, that `cyl` loses its
  # contrasts.
  expect_no_warning(bare <- long(lm(mpg ~ hp + cyl, data = d, model = FALSE)))
  expect_equal(bare, whole)
})
