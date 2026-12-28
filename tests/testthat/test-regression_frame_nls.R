# ---------------------------------------------------------------------------
# Phase 6j tests: as_regression_frame() method for stats::nls.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_nls_mm <- function() {
  # Exponential-decay (Michaelis-Menten-like) fit on Indometh.
  data(Indometh, package = "datasets", envir = environment())
  nls(conc ~ A * exp(-k * time), data = Indometh, start = list(A = 2, k = 0.5))
}

.fit_nls_sslogis <- function() {
  # Self-starting 3-parameter logistic on DNase.
  data(DNase, package = "datasets", envir = environment())
  nls(density ~ SSlogis(log(conc), Asym, xmid, scal), data = DNase)
}


# ---- 1. Schema validity + core fields ------------------------------------

test_that("as_regression_frame.nls produces a schema-valid frame", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("nls: required attributes are attached", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("nls: info$class is 'nls'", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "nls")
})

test_that("nls: info$family is gaussian/identity", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("nls: title_prefix = 'Non-linear least squares regression'", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Non-linear least squares regression"
  )
})

test_that("nls: info$dv reads the response variable from the formula", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "conc")
})

test_that("nls: parameter_names surfaced in extras", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$parameter_names, c("A", "k"))
})

test_that("nls: nls_formula string in extras", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_match(fr$info$extras$nls_formula, "conc ~", fixed = TRUE)
})

# ---- 2. No intercept / factor / reference rows ---------------------------

test_that("nls: coefs has no (Intercept) row (non-linear params only)", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false("(Intercept)" %in% fr$coefs$term)
})

test_that("nls: coefs has no is_ref rows (no factor predictors possible)", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(sum(fr$coefs$is_ref), 0L)
})


# ---- 3. Coef extraction: byte-equivalent to engine summary --------------

test_that("nls: coefs estimates match stats::coef(fit)", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- stats::coef(fit)
  for (nm in names(legacy)) {
    expect_equal(
      fr$coefs$estimate[fr$coefs$term == nm],
      unname(legacy[nm]),
      tolerance = 1e-10
    )
  }
})

test_that("nls: SE / t / p byte-equivalent to summary(fit)$coefficients", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  for (nm in rownames(sm)) {
    expect_equal(
      fr$coefs$std_error[fr$coefs$term == nm],
      unname(sm[nm, "Std. Error"]),
      tolerance = 1e-10
    )
    expect_equal(
      fr$coefs$statistic[fr$coefs$term == nm],
      unname(sm[nm, "t value"]),
      tolerance = 1e-10
    )
    expect_equal(
      fr$coefs$p_value[fr$coefs$term == nm],
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
  }
})


# ---- 4. Inference: Wald-t with df.residual ------------------------------

test_that("nls: Wald-t (test_type='t', df = df.residual(fit))", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "t"))
  expect_true(all(fr$coefs$df == stats::df.residual(fit)))
})


# ---- 5. Supports flags + fit stats --------------------------------------

test_that("nls: supports flags reflect non-parametric inference family", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  sp <- fr$info$supports
  expect_false(sp$ame)
  expect_false(sp$classical_r2)
  expect_false(sp$exponentiate)
  expect_true(sp$nested_lrt)
})

test_that("nls: fit_stats$sigma matches stats::sigma()", {
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$sigma, stats::sigma(fit), tolerance = 1e-10)
})

test_that("nls: AIC / BIC / logLik / nobs match stats:: helpers", {
  fit <- .fit_nls_mm()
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


# ---- 6. SSlogis 3-parameter fixture works -------------------------------

test_that("nls SSlogis: 3-parameter logistic produces a schema-valid frame", {
  fit <- .fit_nls_sslogis()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_identical(fr$info$extras$parameter_names, c("Asym", "xmid", "scal"))
  expect_identical(nrow(fr$coefs), 3L)
})


# ---- 7. Oracle: parameters::model_parameters() --------------------------

test_that("nls coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_nls_mm()
  fr <- as_regression_frame(fit, model_id = "M1")
  oracle <- parameters::model_parameters(fit, ci = 0.95)
  n_checked <- 0L
  for (nm in oracle$Parameter) {
    spicy_row <- fr$coefs[fr$coefs$term == nm, ]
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


# ---- Label overrides (register 55) ---------------------------------------

test_that("nls accepts `labels =` keyed on parameter names", {
  # `stats::terms()` has no method for nls, and the label validator used
  # to call it unguarded: every `labels =` key was refused with base R's
  # "no 'terms' component nor attribute" before reaching the table. The
  # keys (`.reg_label_keys()`) fall back to the coefficient (parameter)
  # names.
  fit <- .fit_nls_mm()
  out <- table_regression(fit, labels = c(k = "Decay rate"))
  expect_true("Decay rate" %in% out$Variable)
  expect_false("k" %in% out$Variable)
  # An unknown key warns and is left out (decision 54, and decision 14 of
  # the ADR of 2026-10-20), the parameter key still applies next to it.
  expect_warning(
    out2 <- table_regression(fit, labels = c(nope = "X", k = "Decay rate")),
    class = "spicy_unknown_name"
  )
  expect_identical(out2$Variable, out$Variable)
})


# ---- A coefficient whose name starts with a dot ---------------------------

test_that("the linear parameter of a plinear fit is no polynomial trend", {
  skip_on_cran()
  rlang::reset_message_verbosity("spicy_polynomial_contrasts_info")
  fit <- nls(
    rate ~ conc / (K + conc),
    data = datasets::Puromycin,
    subset = state == "treated",
    start = c(K = 0.05),
    algorithm = "plinear"
  )
  expect_identical(names(stats::coef(fit)), c("K", ".lin"))
  expect_no_message(tab <- table_regression(fit))
  expect_true(".lin" %in% trimws(tab$Variable))
  expect_no_match(attr(tab, "note"), "Ordered factor", fixed = TRUE)

  # The same model by the default algorithm.
  twin <- nls(
    rate ~ V * conc / (K + conc),
    data = datasets::Puromycin,
    subset = state == "treated",
    start = c(K = 0.05, V = 200)
  )
  long <- as.data.frame(table_regression(fit, output = "long"))
  expected <- as.data.frame(table_regression(twin, output = "long"))
  expect_equal(long$estimate, expected$estimate, tolerance = 1e-4)
  expect_equal(long$std.error, expected$std.error, tolerance = 1e-3)
})

test_that("a variable or a level that starts with a dot is no trend", {
  skip_on_cran()
  d <- datasets::mtcars
  d$.x <- d$wt
  d$dose <- factor(d$gear, labels = c("0", ".5", "^a"))
  d$grade <- factor(d$gear, ordered = TRUE)
  note <- function(...) attr(table_regression(...), "note")
  expect_no_match(note(lm(mpg ~ .x, d)), "Ordered factor", fixed = TRUE)
  expect_no_match(note(lm(mpg ~ dose, d)), "Ordered factor", fixed = TRUE)
  expect_match(
    note(lm(mpg ~ grade, d)),
    "Ordered factor grade: polynomial trends (.L",
    fixed = TRUE
  )
  # The first level row carries its reference in a flat table.
  flat <- table_regression(
    lm(mpg ~ dose, d),
    factor_layout = "flat",
    reference_style = "annotation"
  )
  expect_match(flat$Variable[2L], "dose.5 [vs 0]", fixed = TRUE)
})
