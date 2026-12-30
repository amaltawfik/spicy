# ---------------------------------------------------------------------------
# Phase 5a tests: as_regression_frame() methods for survival fits.
#
# Coverage:
#   * coxph -- partial likelihood Wald z, no intercept row, hazard
#              ratios via exponentiate, n_obs vs n_events distinction,
#              concordance + Cox-Snell pseudo-R2 in extras.
#   * survreg (Weibull / lognormal / gaussian / exponential) -- AFT
#              Wald z, scale parameter excluded from coefs and stashed
#              in extras, family-dependent exponentiate flag.
#   * Factor predictor -- reference-row synthesis.
#   * Schema validity in all paths.
#   * Oracle cross-validation against parameters::model_parameters()
#     (skipped if not installed).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_coxph_basic <- function() {
  skip_if_not_installed("survival")
  survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
}

.fit_coxph_factor <- function() {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$ph.ecog <- factor(d$ph.ecog, labels = c("0", "1", "2", "3"))
  survival::coxph(survival::Surv(time, status) ~ age + ph.ecog, data = d)
}

.fit_survreg_weibull <- function() {
  skip_if_not_installed("survival")
  survival::survreg(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung,
    dist = "weibull"
  )
}

.fit_survreg_lognormal <- function() {
  skip_if_not_installed("survival")
  survival::survreg(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung,
    dist = "lognormal"
  )
}

.fit_survreg_gaussian <- function() {
  skip_if_not_installed("survival")
  survival::survreg(
    survival::Surv(time, status) ~ age,
    data = survival::lung,
    dist = "gaussian"
  )
}

.fit_survreg_factor <- function() {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$ph.ecog <- factor(d$ph.ecog, labels = c("0", "1", "2", "3"))
  survival::survreg(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = d,
    dist = "weibull"
  )
}


# ---- 1. coxph: schema validity + core fields -----------------------------

test_that("as_regression_frame.coxph produces a schema-valid frame", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("coxph: required attributes are attached", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("coxph: info$class is 'coxph'", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "coxph")
})

test_that("coxph: info$family is cox/log (hardcoded; no family slot)", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "cox")
  expect_identical(fr$info$family$link, "log")
})

test_that("coxph: info$dv is the full Surv(...) LHS expression", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  # dv echoes the formula LHS without the namespace prefix the user
  # wrote (`survival::Surv(...)` reads `Surv(...)`).
  expect_identical(fr$info$dv, "Surv(time, status)")
})

test_that("coxph: n_obs = fit$n; n_events = fit$nevent (distinct)", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$n_obs, as.integer(fit$n))
  expect_identical(fr$info$extras$n_events, as.integer(fit$nevent))
  # Sanity: events <= subjects (and in lung the two differ).
  expect_true(fr$info$extras$n_events <= fr$info$n_obs)
})


# ---- 2. coxph: no intercept row ------------------------------------------

test_that("coxph: coefs table has no (Intercept) row", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false("(Intercept)" %in% fr$coefs$term)
})


# ---- 3. coxph: coef extraction -------------------------------------------

test_that("coxph: coefs estimates match stats::coef(fit)", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- stats::coef(fit)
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

test_that("coxph: p-values match summary(fit)$coefficients", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|z|)"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})


# ---- 4. coxph: inference + supports --------------------------------------

test_that("coxph: Wald z asymptotic (test_type='z', df=Inf, ci_method='wald')", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z" | fr$coefs$is_ref))
  expect_true(all(is.infinite(fr$coefs$df) | fr$coefs$is_ref))
})

test_that("coxph: supports$exponentiate = TRUE (hazard ratios canonical)", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$exponentiate)
})

test_that("coxph: supports flags are correct", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sp <- fr$info$supports
  # AME is undefined for Cox PH (ambiguous survival scale, unreliable SEs):
  # report hazard ratios via exponentiate instead.
  expect_false(sp$ame)
  # The term-level chi-square (`partial_chi2`).
  expect_true(sp$partial_effect_size)
  expect_false(sp$classical_r2)
  expect_true(sp$nested_lrt)
})


# ---- 5. coxph: extras + fit stats ----------------------------------------

test_that("coxph: title_prefix = 'Cox proportional hazards regression'", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Cox proportional hazards regression"
  )
})

test_that("coxph: the concordance is in the extras of the frame", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(is.numeric(fr$info$extras$concordance$c))
  expect_true(fr$info$extras$concordance$c > 0.5)
})

test_that("coxph: AIC/BIC/logLik match stats:: helpers", {
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$aic, stats::AIC(fit), tolerance = 1e-10)
  expect_equal(fr$info$fit_stats$bic, stats::BIC(fit), tolerance = 1e-10)
  expect_equal(
    fr$info$fit_stats$log_lik,
    as.numeric(stats::logLik(fit)),
    tolerance = 1e-10
  )
})

test_that("coxph null model: the first model of a hierarchy, refused alone", {
  d <- survival::lung
  f0 <- survival::coxph(survival::Surv(time, status) ~ 1, data = d)
  f1 <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  f2 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  fr <- as_regression_frame(f0)
  expect_identical(nrow(fr$coefs), 0L)
  expect_equal(fr$info$fit_stats$aic, stats::AIC(f0), tolerance = 1e-10)
  expect_s3_class(
    table_regression(list(f0, f1, f2), nested = TRUE),
    "spicy_regression_table"
  )
  # Oracle: anova.coxph, chi-square 4.2409 then 9.8822 on lung.
  nested <- spicy:::compute_nested_comparisons(list(f0, f1, f2))
  oracle <- stats::anova(f0, f1, f2)
  expect_equal(nested$lrt_change, oracle[["Chisq"]][2:3], tolerance = 1e-8)
  expect_equal(nested$p_change, oracle[["Pr(>|Chi|)"]][2:3], tolerance = 1e-8)

  s0 <- survival::coxph(survival::Surv(time, status) ~ strata(sex), data = d)
  s1 <- survival::coxph(
    survival::Surv(time, status) ~ age + strata(sex),
    data = d
  )
  expect_s3_class(
    table_regression(list(s0, s1), nested = TRUE),
    "spicy_regression_table"
  )
  nested <- spicy:::compute_nested_comparisons(list(s0, s1))
  oracle <- stats::anova(s0, s1)
  expect_equal(nested$lrt_change, oracle[["Chisq"]][2], tolerance = 1e-8)

  err <- expect_error(table_regression(f0), class = "spicy_invalid_input")
  expect_match(conditionMessage(err), "without a predictor", fixed = TRUE)
  expect_error(table_regression(s0), class = "spicy_invalid_input")
})


# ---- 6. coxph: factor predictor reference rows ---------------------------

test_that("coxph: factor predictor synthesizes ref row + (k-1) non-ref rows", {
  fit <- .fit_coxph_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  rows <- fr$coefs[fr$coefs$parent_var == "ph.ecog", ]
  expect_identical(nrow(rows), 4L)
  expect_identical(sum(rows$is_ref), 1L)
  ref <- rows[rows$is_ref, ]
  expect_identical(ref$label, "0")
  expect_identical(ref$factor_level_pos, 1L)
})


# ---- 7. survreg: schema validity + core fields ---------------------------

test_that("as_regression_frame.survreg produces a schema-valid frame (Weibull)", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("survreg: info$class is 'survreg'", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "survreg")
})

test_that("survreg Weibull: info$family$family = 'weibull'; link = 'log'", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "weibull")
  expect_identical(fr$info$family$link, "log")
})

test_that("survreg Gaussian: info$family$link = 'identity'", {
  fit <- .fit_survreg_gaussian()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("survreg: info$dv is the full Surv(...) LHS expression", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "Surv(time, status)")
})


# ---- 8. survreg: Log(scale) excluded from coefs --------------------------

test_that("survreg: coefs table excludes the Log(scale) nuisance row", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false("Log(scale)" %in% fr$coefs$term)
  expect_true("(Intercept)" %in% fr$coefs$term)
  expect_true("age" %in% fr$coefs$term)
})

test_that("survreg: scale parameter is stashed in info$extras$scale_parameter", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$extras$scale_parameter, fit$scale, tolerance = 1e-10)
  expect_identical(fr$info$extras$distribution, "weibull")
})

test_that("survreg: sigma is the AFT scale, blank with one scale per stratum", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$sigma, fit$scale, tolerance = 1e-12)
  # strata() give each stratum its own scale: no single sigma, and the
  # table renders (the footer's scale used to fail on the two values).
  fit_s <- survival::survreg(
    survival::Surv(time, status) ~ age + strata(sex),
    data = survival::lung
  )
  expect_length(fit_s$scale, 2L)
  fr_s <- as_regression_frame(fit_s, model_id = "M1")
  expect_true(is.na(fr_s$info$fit_stats$sigma))
  expect_true(is.na(fr_s$info$extras$scale_parameter))
  expect_error(
    table_regression(fit_s, show_fit_stats = c("nobs", "sigma")),
    "Token `\"sigma\"`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  tbl <- table_regression(fit_s, show_fit_stats = "nobs")
  expect_no_match(attr(tbl, "note"), "scale =", fixed = TRUE)
})


# ---- 9. survreg: coef extraction -----------------------------------------

test_that("survreg Weibull: coefs estimates match stats::coef(fit)", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- stats::coef(fit)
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

test_that("survreg Weibull: p-values match summary(fit)$table", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$table
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    if (nm == "Log(scale)") {
      next
    }
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "p"]),
      tolerance = 1e-10,
      info = paste("term:", nm)
    )
  }
})


# ---- 10. survreg: inference + supports -----------------------------------

test_that("survreg: Wald z asymptotic (test_type='z', df=Inf)", {
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "z" | fr$coefs$is_ref))
  expect_true(all(is.infinite(fr$coefs$df) | fr$coefs$is_ref))
})

test_that("survreg log-scale dists: supports$exponentiate = TRUE", {
  for (fit in list(.fit_survreg_weibull(), .fit_survreg_lognormal())) {
    fr <- as_regression_frame(fit, model_id = "M1")
    expect_true(fr$info$supports$exponentiate)
  }
})

test_that("survreg gaussian: supports$exponentiate = FALSE", {
  fit <- .fit_survreg_gaussian()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false(fr$info$supports$exponentiate)
})


# ---- 11. survreg: title prefix -------------------------------------------

test_that("survreg: title_prefix names the distribution", {
  expect_identical(
    as_regression_frame(.fit_survreg_weibull())$info$extras$title_prefix,
    "Weibull AFT regression"
  )
  expect_identical(
    as_regression_frame(.fit_survreg_lognormal())$info$extras$title_prefix,
    "Log-normal AFT regression"
  )
  # A gaussian survreg models T itself: a censored regression, not an AFT
  # model.
  expect_identical(
    as_regression_frame(.fit_survreg_gaussian())$info$extras$title_prefix,
    "Censored regression (Gaussian)"
  )
})


# ---- 12. survreg: factor predictor reference rows ------------------------

test_that("survreg: factor predictor synthesizes a reference row", {
  fit <- .fit_survreg_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  rows <- fr$coefs[fr$coefs$parent_var == "ph.ecog", ]
  expect_identical(nrow(rows), 4L)
  expect_identical(sum(rows$is_ref), 1L)
})


# ---- 13. Oracle: parameters::model_parameters() --------------------------

test_that("coxph coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_coxph_basic()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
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

test_that("survreg Weibull coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_survreg_weibull()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(
    fit,
    ci = 0.95,
    ci_method = "wald",
    exponentiate = FALSE
  )

  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  # parameters may report Log(scale) or auxiliary rows; only check the
  # rows the frame surfaces.
  n_checked <- 0L
  for (nm in b_rows$term) {
    oracle_row <- oracle[oracle$Parameter == nm, ]
    if (nrow(oracle_row) == 0L) {
      next
    }
    spicy_row <- b_rows[b_rows$term == nm, ]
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
  expect_oracle_covered(n_checked)
})

# ---- A coefficient the fit could not estimate ------------------------------

.na_coef_data <- function() {
  skip_if_not_installed("survival")
  set.seed(1)
  d <- data.frame(
    time = rexp(200),
    status = rbinom(200, 1, 0.8),
    x = rnorm(200),
    g = factor(
      sample(c("a", "b", "c"), 200, TRUE),
      levels = c("a", "b", "c", "e")
    )
  )
  d$x2 <- 2 * d$x
  d
}

test_that("an unestimated coxph coefficient has no SE, statistic, p or CI", {
  d <- .na_coef_data()
  fit <- survival::coxph(survival::Surv(time, status) ~ x + g, d)
  # vcov.coxph() puts 0 on the row of the NA coefficient.
  expect_identical(unname(stats::vcov(fit)["ge", "ge"]), 0)
  long <- table_regression(fit, output = "long")
  row <- long[long$term == "ge", ]
  expect_true(is.na(row$estimate))
  for (col in c("std.error", "statistic", "p.value", "conf.low", "conf.high")) {
    expect_true(is.na(row[[col]]), info = col)
  }
  out <- capture.output(print(table_regression(fit)))
  expect_false(any(grepl(
    "0.00",
    grep("^ +e ", out, value = TRUE),
    fixed = TRUE
  )))
  expect_match(
    paste(out, collapse = "\n"),
    "Rank-deficient model: dropped coefficient(s) shown as",
    fixed = TRUE
  )
})

test_that("an aliased survreg or tobit coefficient gets the rank-deficiency note", {
  skip_if_not_installed("AER")
  d <- .na_coef_data()
  fits <- list(
    survival::survreg(survival::Surv(time, status) ~ x + x2, d),
    AER::tobit(time ~ x + x2, left = 0.5, data = d)
  )
  for (fit in fits) {
    long <- table_regression(fit, output = "long")
    row <- long[long$term == "x2", ]
    expect_true(is.na(row$std.error))
    expect_true(is.na(row$p.value))
    expect_match(
      paste(capture.output(print(table_regression(fit))), collapse = "\n"),
      "Rank-deficient model",
      fixed = TRUE
    )
  }
})

test_that("RMST and risk-difference columns refuse an unestimated coefficient", {
  d <- .na_coef_data()
  fit <- survival::coxph(survival::Surv(time, status) ~ x + g, d)
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 1),
    "Not estimated: `ge`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "risk_diff"), at_time = 1),
    "need every coefficient of the fit estimated",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- A warning of the model frame, once per table -------------------------

test_that("a warning the model frame gives at each rebuild is said once", {
  # `Surv()` reads the three statuses of pbc as invalid: the table repeated
  # its warning 4 times, 10 with a partial chi-square.
  skip_on_cran()
  pbc <- survival::pbc
  muffle <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      if (grepl("Invalid status", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    })
  }
  fit <- muffle(survival::coxph(
    survival::Surv(time, status) ~ age + edema,
    data = pbc
  ))
  fit2 <- muffle(survival::coxph(
    survival::Surv(time, status) ~ age + edema + bili,
    data = pbc
  ))
  said <- function(expr) {
    n <- 0L
    withCallingHandlers(expr, warning = function(w) {
      if (grepl("Invalid status", conditionMessage(w))) {
        n <<- n + 1L
      }
      invokeRestart("muffleWarning")
    })
    n
  }
  expect_identical(said(table_regression(fit)), 1L)
  # Once per call: the next table says it again.
  expect_identical(said(table_regression(fit)), 1L)
  expect_identical(
    said(table_regression(fit, show_columns = c("b", "p", "partial_chi2"))),
    1L
  )
  expect_identical(
    said(table_regression(fit, vcov = "CR0", cluster = ~sex)),
    1L
  )
  expect_identical(said(table_regression(list(fit, fit2), nested = TRUE)), 1L)
  expect_identical(
    said(table_regression(list(fit, fit2), nested = TRUE, layout = "stacked")),
    1L
  )
  expect_identical(
    said(table_regression_uv(
      pbc,
      outcome = survival::Surv(time, status),
      predictors = c(age, edema),
      method = "coxph"
    )),
    1L
  )
  expect_identical(
    said(table_regression_outcomes(
      pbc,
      outcomes = !!rlang::exprs(
        a = survival::Surv(time, status),
        b = survival::Surv(time, status)
      ),
      exposure = age,
      method = "coxph"
    )),
    1L
  )
  # Outside a table each rebuild says it, and no log is left open.
  expect_identical(said(.spicy_contrast_specs(fit)), 1L)
  expect_identical(said(.spicy_contrast_specs(fit)), 1L)
  expect_null(.engine_warnings$seen)
})
