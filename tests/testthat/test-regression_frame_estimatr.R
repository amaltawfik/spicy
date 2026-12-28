# ---------------------------------------------------------------------------
# Phase 6a tests: as_regression_frame() methods for estimatr fits.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lm_robust_basic <- function() {
  skip_if_not_installed("estimatr")
  estimatr::lm_robust(mpg ~ wt + cyl, data = mtcars)
}

.fit_lm_robust_cluster <- function() {
  skip_if_not_installed("estimatr")
  estimatr::lm_robust(mpg ~ wt, data = mtcars, clusters = cyl)
}

.fit_lm_robust_hc3 <- function() {
  skip_if_not_installed("estimatr")
  estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "HC3")
}

.fit_lm_robust_factor <- function() {
  skip_if_not_installed("estimatr")
  d <- mtcars
  d$cyl_f <- factor(d$cyl, labels = c("4cyl", "6cyl", "8cyl"))
  estimatr::lm_robust(mpg ~ wt + cyl_f, data = d)
}

.fit_iv_robust_basic <- function() {
  skip_if_not_installed("estimatr")
  estimatr::iv_robust(mpg ~ wt | hp, data = mtcars)
}


# ---- 1. lm_robust: schema validity + core fields -------------------------

test_that("as_regression_frame.lm_robust produces a schema-valid frame", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("lm_robust: info$class is 'lm_robust'", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "lm_robust")
})

test_that("lm_robust: required attributes are attached", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("lm_robust: info$family is gaussian/identity", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("lm_robust: info$dv reads the response variable name", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "mpg")
})

test_that("lm_robust: title_prefix names robust SE", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$title_prefix, "Linear regression (robust SE)")
})


# ---- 2. lm_robust: coef extraction matches summary byte-equivalent -------

test_that("lm_robust: coefs estimates match stats::coef(fit)", {
  fit <- .fit_lm_robust_basic()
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

test_that("lm_robust: SE / p / df / CI byte-match summary(fit)$coefficients", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    expect_equal(
      b_rows$std_error[b_rows$term == nm],
      unname(sm[nm, "Std. Error"]),
      tolerance = 1e-10
    )
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
    expect_equal(b_rows$df[b_rows$term == nm], unname(sm[nm, "DF"]))
    expect_equal(
      b_rows$ci_lower[b_rows$term == nm],
      unname(sm[nm, "CI Lower"]),
      tolerance = 1e-10
    )
    expect_equal(
      b_rows$ci_upper[b_rows$term == nm],
      unname(sm[nm, "CI Upper"]),
      tolerance = 1e-10
    )
  }
})


# ---- 3. lm_robust: inference + supports ----------------------------------

test_that("lm_robust: Wald-t (test_type='t', finite df, ci_method='wald')", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "t" | fr$coefs$is_ref))
  expect_true(all(is.finite(fr$coefs$df) | fr$coefs$is_ref))
})

test_that("lm_robust: supports$nested_lrt = FALSE (no logLik)", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false(fr$info$supports$nested_lrt)
  expect_false(fr$info$supports$exponentiate)
  expect_true(fr$info$supports$classical_r2)
})


# ---- 4. lm_robust: se_type variants surfaced -----------------------------

test_that("lm_robust default: vcov_label = 'heteroskedasticity-robust (HC2)'", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$vcov_label, "heteroskedasticity-robust (HC2)")
  expect_identical(fr$info$extras$se_type, "HC2")
  expect_false(fr$info$extras$clustered)
})

test_that("lm_robust se_type='HC3': vcov_label updates", {
  fit <- .fit_lm_robust_hc3()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$vcov_label, "heteroskedasticity-robust (HC3)")
})

test_that("lm_robust clustered: the label names the cluster variable", {
  fit <- .fit_lm_robust_cluster()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$vcov_label, "cluster-robust (CR2), clusters by cyl")
  # An expression is named as the call writes it, a column by its name.
  label <- function(fit) as_regression_frame(fit)$info$vcov_label
  expect_identical(
    label(estimatr::lm_robust(mpg ~ wt, mtcars, clusters = mtcars$cyl)),
    "cluster-robust (CR2), clusters by cyl"
  )
  expect_identical(
    label(estimatr::lm_robust(
      mpg ~ wt,
      mtcars,
      clusters = paste(cyl, gear),
      se_type = "CR0"
    )),
    "cluster-robust (CR0), clusters by paste(cyl, gear)"
  )
  iv <- estimatr::iv_robust(
    mpg ~ wt | hp,
    data = mtcars,
    clusters = paste(cyl),
    se_type = "stata"
  )
  expect_match(
    label(iv),
    "clusters by paste(cyl)",
    fixed = TRUE
  )
  # The values themselves in the call, or the dots of a function: nothing
  # to name.
  through <- function(...) estimatr::lm_robust(mpg ~ wt, mtcars, ...)
  expect_identical(label(through(clusters = cyl)), "cluster-robust (CR2)")
  by_value <- do.call(
    estimatr::lm_robust,
    list(mpg ~ wt, data = mtcars, clusters = mtcars$cyl)
  )
  expect_identical(label(by_value), "cluster-robust (CR2)")
  expect_true(fr$info$extras$clustered)
})

test_that("lm_robust under clustered CR2 names its Satterthwaite df", {
  sat <- "t distribution with cluster-robust Satterthwaite df."
  fit <- .fit_lm_robust_cluster()
  # estimatr tests each coefficient on Bell-McCaffrey df, fractional.
  expect_true(any(fit$df != round(fit$df)))
  expect_match(
    attr(table_regression(fit, output = "data.frame"), "note"),
    paste("P-values and CIs:", sat),
    fixed = TRUE
  )
  # Beside an lm under CR2, the sentence holds for both and is bare.
  note <- attr(
    table_regression(
      list(LM = lm(mpg ~ wt, data = mtcars), LMR = fit),
      vcov = list("CR2", "classical"),
      cluster = list(~cyl, NULL),
      output = "data.frame"
    ),
    "note"
  )
  expect_match(note, paste("P-values:", sat), fixed = TRUE)
  expect_no_match(note, "LM: p-values", fixed = TRUE)
  # Under CR0 and "stata" estimatr tests on G - 1: no Satterthwaite
  # sentence. CR0 says its t, "stata" has it in its label (CR1S).
  t_df <- "P-values and CIs: t distribution with 2 df."
  for (st in c("CR0", "stata")) {
    f0 <- estimatr::lm_robust(
      mpg ~ wt,
      data = mtcars,
      clusters = cyl,
      se_type = st
    )
    expect_identical(unique(f0$df), 2)
    note0 <- attr(table_regression(f0, output = "data.frame"), "note")
    expect_no_match(note0, sat, fixed = TRUE)
    if (st == "CR0") {
      expect_match(note0, t_df, fixed = TRUE)
    } else {
      expect_no_match(note0, "t distribution", fixed = TRUE)
      expect_match(note0, "(CR1S, t(G", fixed = TRUE)
    }
  }
})

test_that("lm_robust and iv_robust under clustered CR0 name their t(G - 1)", {
  skip_if_not_installed("estimatr")
  set.seed(3)
  d <- data.frame(g = rep(1:20, each = 15), h = rep(1:10, each = 30))
  d$x <- rnorm(300) + rnorm(20)[d$g]
  d$z <- rnorm(300) + 0.5 * d$x
  d$y <- 1 + 0.5 * d$x + rnorm(20)[d$g] + rnorm(300)
  a <- estimatr::lm_robust(y ~ x, data = d, clusters = g, se_type = "CR0")
  b <- estimatr::iv_robust(y ~ x | z, data = d, clusters = g, se_type = "CR0")
  c10 <- estimatr::lm_robust(y ~ x, data = d, clusters = h, se_type = "CR0")
  expect_identical(unique(a$df), 19)
  expect_identical(unique(b$df), 19)
  t19 <- "P-values and CIs: t distribution with 19 df."
  expect_match(attr(table_regression(b), "note"), t19, fixed = TRUE)
  # Two models on the same t: one bare sentence (no CI column by default).
  t19_p <- "P-values: t distribution with 19 df."
  expect_match(
    attr(table_regression(list(A = a, B = b)), "note"),
    paste("Std. errors: cluster-robust (CR0), clusters by g.", t19_p),
    fixed = TRUE
  )
  # On two t: the df of each model, merged as for selection models.
  expect_match(
    attr(table_regression(list(A = a, B = c10)), "note"),
    "t distribution; degrees of freedom: 19 (A), 9 (B).",
    fixed = TRUE
  )
  # Beside an lm, the sentence names its model.
  expect_match(
    attr(table_regression(list(A = a, B = lm(y ~ x, data = d))), "note"),
    "A: p-values: t distribution with 19 df.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(a), "note"),
    nb("Valeurs p et IC\u00a0: loi t \u00e0 19 degr\u00e9s de libert\u00e9."),
    fixed = TRUE
  )
})


# ---- 5. lm_robust: fit stats --------------------------------------------

test_that("lm_robust: r.squared / adj.r.squared match fit slots", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$fit_stats$r_squared, fit$r.squared, tolerance = 1e-10)
  expect_equal(
    fr$info$fit_stats$adj_r_squared,
    fit$adj.r.squared,
    tolerance = 1e-10
  )
})

test_that("lm_robust: AIC / BIC / log_lik are NA (not MLE)", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(is.na(fr$info$fit_stats$aic))
  expect_true(is.na(fr$info$fit_stats$bic))
  expect_true(is.na(fr$info$fit_stats$log_lik))
})


# ---- 6. lm_robust: factor predictor reference row -----------------------

test_that("lm_robust: factor predictor synthesizes a reference row", {
  fit <- .fit_lm_robust_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  rows <- fr$coefs[fr$coefs$parent_var == "cyl_f", ]
  expect_identical(nrow(rows), 3L)
  expect_identical(sum(rows$is_ref), 1L)
})


# ---- 7. iv_robust: schema validity + class-specific bits -----------------

test_that("as_regression_frame.iv_robust produces a schema-valid frame", {
  fit <- .fit_iv_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("iv_robust: info$class is 'iv_robust'", {
  fit <- .fit_iv_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "iv_robust")
})

test_that("iv_robust: title_prefix names IV", {
  fit <- .fit_iv_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$title_prefix, "IV regression (robust SE)")
})

test_that("iv_robust: supports$classical_r2 = FALSE (IV R2 non-standard)", {
  fit <- .fit_iv_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false(fr$info$supports$classical_r2)
})

test_that("iv_robust: SE / p byte-match summary", {
  fit <- .fit_iv_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    expect_equal(
      b_rows$std_error[b_rows$term == nm],
      unname(sm[nm, "Std. Error"]),
      tolerance = 1e-10
    )
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
  }
})


# ---- 8. Oracle: parameters::model_parameters() ---------------------------

test_that("lm_robust coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(fit, ci = 0.95)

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


## ---- Phase 3 matrix (lot T2) ----------------------------------------------

# Phase 3 matrix: rd-vcov-classes:registry-lm-robust
# Phase 3 matrix: rd-vcov-classes:registry-iv-robust
test_that("lm_robust and iv_robust AME match marginaleffects::avg_slopes", {
  skip_if_not_installed("estimatr")
  skip_if_not_installed("marginaleffects")
  for (fit in list(.fit_lm_robust_basic(), .fit_iv_robust_basic())) {
    fr <- suppressWarnings(as_regression_frame(
      fit,
      show_columns = c("b", "ame")
    ))
    expect_true(isTRUE(fr$info$supports$ame))
    a <- fr$coefs[
      fr$coefs$estimate_type == "ame" & !(fr$coefs$is_ref %in% TRUE),
      ,
      drop = FALSE
    ]
    orc <- as.data.frame(suppressWarnings(
      marginaleffects::avg_slopes(fit, df = Inf)
    ))
    expect_identical(nrow(a), nrow(orc))
    idx <- match(a$term, orc$term)
    expect_false(anyNA(idx))
    expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-8)
    expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-8)
  }
})


# estimatr bakes se_type into the fit and spicy reports those SEs
# unchanged, so a spicy-side `vcov` is a POLICY refusal, not a pending
# wiring job. The message has to say so and point at the fit argument,
# rather than inherit the generic "being added" wording.
test_that("estimatr refuses a spicy vcov and points at se_type", {
  fit <- .fit_lm_robust_basic()
  err <- tryCatch(
    table_regression(fit, vcov = "HC3", output = "data.frame"),
    spicy_unsupported_vcov = function(e) e
  )
  expect_s3_class(err, "spicy_unsupported_vcov")
  msg <- paste(conditionMessage(err), collapse = " ")
  expect_match(msg, "se_type", fixed = TRUE)
  expect_false(grepl("being added", msg, fixed = TRUE))

  iv <- .fit_iv_robust_basic()
  expect_error(
    table_regression(
      iv,
      vcov = "CR2",
      cluster = seq_len(stats::nobs(iv)),
      output = "data.frame"
    ),
    class = "spicy_unsupported_vcov"
  )
})


# The refit hint has to name the fit's OWN estimatr function. Sending an
# iv_robust user to lm_robust() would change the ESTIMATOR (2SLS -> OLS)
# in order to change a standard error -- a different model, not a
# different variance.
test_that("the estimatr refit hint names the fit's own function", {
  lmr <- .fit_lm_robust_basic()
  msg_lm <- paste(
    conditionMessage(tryCatch(
      table_regression(lmr, vcov = "HC3", output = "data.frame"),
      spicy_unsupported_vcov = function(e) e
    )),
    collapse = " "
  )
  expect_match(msg_lm, "estimatr::lm_robust(", fixed = TRUE)
  expect_false(grepl("estimatr::iv_robust(", msg_lm, fixed = TRUE))

  iv <- .fit_iv_robust_basic()
  msg_iv <- paste(
    conditionMessage(tryCatch(
      table_regression(iv, vcov = "HC3", output = "data.frame"),
      spicy_unsupported_vcov = function(e) e
    )),
    collapse = " "
  )
  expect_match(msg_iv, "estimatr::iv_robust(", fixed = TRUE)
  expect_false(grepl("estimatr::lm_robust(", msg_iv, fixed = TRUE))
})


# `cluster` alone on an own-estimator class used to advise "set vcov to
# CR0-CR3", which is advice the very next gate refuses. The hint has to
# point at the route that exists for the class.
test_that("cluster alone on estimatr points at estimatr's own clustering", {
  fit <- .fit_lm_robust_basic()
  w <- tryCatch(
    table_regression(
      fit,
      cluster = seq_len(stats::nobs(fit)),
      output = "data.frame"
    ),
    spicy_ignored_arg = function(c) c
  )
  expect_s3_class(w, "spicy_ignored_arg")
  msg <- paste(conditionMessage(w), collapse = " ")
  expect_match(msg, "clusters = ", fixed = TRUE)
  expect_match(msg, "estimatr::lm_robust(", fixed = TRUE)
  expect_false(grepl("Set `vcov` to", msg, fixed = TRUE))
})


# ---- 9. Absorbed fixed effects (estimatr 2.0.0 `fixed_effects =`) --------
#
# estimatr absorbs factors the way fixest does, so it discloses them the
# way fixest does: the Fixed effects Yes/No block, per-factor n_groups
# counts, and the FE-partialled within R-squared. Oracles: fit$felevels
# for the factor names and level counts, fit$proj_r.squared for the
# within R2. Cell strings and structured invariants mirror
# test-fixest_fe_block.R.

.fit_lm_robust_fe <- function() {
  skip_if_not_installed("estimatr")
  estimatr::lm_robust(mpg ~ wt, data = mtcars, fixed_effects = ~cyl)
}

test_that("an absorbed-FE estimatr fit carries the fixest extras shapes", {
  fit <- .fit_lm_robust_fe()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_identical(fr$info$extras$fixef_intercept, names(fit$felevels))
  expect_identical(fr$info$extras$fixef_intercept, "cyl")
  expect_identical(fr$info$extras$fixef_sizes, lengths(fit$felevels))
  expect_identical(fr$info$n_groups, c(cyl = 3L))
})

test_that("the FE block leads the default table of an estimatr FE fit", {
  fit <- .fit_lm_robust_fe()
  df <- table_regression(fit)
  lab <- trimws(df[[1L]])
  i_fe <- which(lab == "Fixed effects:")
  expect_length(i_fe, 1L)
  i_cyl <- which(lab == "cyl")
  expect_length(i_cyl, 1L)
  expect_identical(i_cyl, i_fe + 1L)
  expect_identical(trimws(as.character(df[i_cyl, 2L])), "Yes")
  # Block sits at the TOP of the fit block, as for fixest.
  expect_lt(i_fe, which(lab == "n"))
})

test_that("n_groups counts the absorbed levels of an estimatr fit", {
  fit <- .fit_lm_robust_fe()
  df <- table_regression(
    fit,
    show_fit_stats = c("fixed_effects", "nobs", "n_groups")
  )
  lab <- trimws(df[[1L]])
  i_ng <- which(lab == "Groups (cyl)")
  expect_length(i_ng, 1L)
  expect_identical(
    trimws(as.character(df[i_ng, 2L])),
    as.character(length(fit$felevels$cyl))
  )
})

test_that("as_structured exposes the estimatr FE block like a fixest one", {
  fit <- .fit_lm_robust_fe()
  s <- as_structured(table_regression(fit))
  b <- s$body
  hdr <- which(b$Variable == "Fixed effects:")
  expect_length(hdr, 1L)
  expect_identical(b$.row_role[hdr], "factor_header")
  expect_identical(b$.variable[hdr], "fixed_effects")
  i_cyl <- which(trimws(b$Variable) == "cyl")
  expect_length(i_cyl, 1L)
  expect_true(i_cyl %in% spicy:::.struct_indent_rows(s))
  # Machine contract: the numeric encoding, never the caption.
  vals <- suppressWarnings(as.numeric(unlist(b[i_cyl, -1])))
  expect_true(1 %in% vals[!is.nan(vals)])
})

test_that("two absorbed factors give two Yes rows in declared order", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(
    mpg ~ wt,
    data = mtcars,
    fixed_effects = ~ cyl + gear
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$fixef_intercept, c("cyl", "gear"))
  df <- table_regression(fit)
  lab <- trimws(df[[1L]])
  i_fe <- which(lab == "Fixed effects:")
  expect_identical(lab[i_fe + 1:2], c("cyl", "gear"))
  expect_identical(trimws(as.character(df[i_fe + 1L, 2L])), "Yes")
  expect_identical(trimws(as.character(df[i_fe + 2L, 2L])), "Yes")
})

test_that("a plain lm_robust reports no FE block and lm's fit stats", {
  fit <- .fit_lm_robust_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_null(fr$info$extras$fixef_intercept)
  expect_null(fr$info$extras$fixef_sizes)
  expect_null(fr$info$n_groups)
  expect_null(fr$info$fit_stats$pseudo_r2)
  lab <- trimws(table_regression(fit)[[1L]])
  expect_false(any(lab == "Fixed effects:"))
  # The default fit statistics are lm's, statistic for statistic: the
  # oracle is the same model fitted by lm(), not a hand-written vector.
  oracle <- trimws(
    table_regression(stats::lm(mpg ~ wt + cyl, data = mtcars))[[1L]]
  )
  expect_identical(lab, oracle)
  expect_identical(lab, c("(Intercept)", "wt", "cyl", "n", "R²", "Adj. R²"))
})

test_that("iv_robust keeps n only: the 2SLS R-squared is not classical", {
  fit <- .fit_iv_robust_basic()
  expect_false(as_regression_frame(fit)$info$supports$classical_r2)
  lab <- trimws(table_regression(fit)[[1L]])
  expect_identical(lab, c("(Intercept)", "wt", "n"))
})

test_that("a mixed lm + lm_robust table shows R-squared in BOTH columns", {
  skip_if_not_installed("estimatr")
  df <- table_regression(
    list(OLS = stats::lm(mpg ~ wt, data = mtcars), Rob = .fit_lm_robust_hc3())
  )
  lab <- trimws(df[[1L]])
  for (tk in c("R²", "Adj. R²")) {
    i <- which(lab == tk)
    expect_length(i, 1L)
    cells <- trimws(as.character(unlist(df[i, -1L])))
    cells <- cells[nzchar(cells) & !is.na(cells)]
    # Both models report it, and to the same value: the robust variance
    # changes the SEs, never the fit.
    expect_length(cells, 2L)
    expect_identical(cells[[1L]], cells[[2L]])
  }
})

test_that("in a mixed table the lm column stays blank on the FE rows", {
  fit <- .fit_lm_robust_fe()
  fl <- stats::lm(mpg ~ wt, data = mtcars)
  df <- table_regression(list(FE = fit, OLS = fl))
  lab <- trimws(df[[1L]])
  expect_length(which(lab == "Fixed effects:"), 1L)
  i_cyl <- which(lab == "cyl")
  expect_length(i_cyl, 1L)
  row <- trimws(as.character(unlist(df[i_cyl, -1L])))
  expect_true("Yes" %in% row)
  expect_true(all(row[row != "Yes"] %in% c("", NA_character_)))
})

test_that("the FE gate accepts estimatr FE fits and still refuses lm", {
  fit <- .fit_lm_robust_fe()
  fl <- stats::lm(mpg ~ wt, data = mtcars)
  for (tk in c("fixed_effects", "within_r2")) {
    expect_error(
      table_regression(fl, show_fit_stats = c("nobs", tk)),
      class = "spicy_invalid_input"
    )
    expect_no_error(table_regression(
      fit,
      show_fit_stats = c("nobs", tk),
      output = "data.frame"
    ))
  }
  expect_false(spicy:::absorbs_fixed_effects(fl))
  expect_false(spicy:::absorbs_fixed_effects(.fit_lm_robust_basic()))
  expect_true(spicy:::absorbs_fixed_effects(fit))
})

test_that("the registry says what fixed_effects = gives an iv_robust fit", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  absorbed <- estimatr::iv_robust(
    mpg ~ wt + hp | qsec + hp,
    data = mtcars,
    fixed_effects = ~cyl
  )
  plain <- estimatr::iv_robust(mpg ~ wt + hp | qsec + hp, data = mtcars)
  given <- function(fit, tokens = NULL) {
    out <- tryCatch(
      table_regression(fit, show_fit_stats = tokens, output = "data.frame"),
      spicy_invalid_input = function(e) NULL
    )
    unique(out$variable[
      out$.row_role == "fit_stat" | out$variable == "fixed_effects"
    ])
  }
  offered <- function(fit, column) {
    toks <- .reg_cell_tokens(table_regression_models()[[column]][
      table_regression_models()$class == "iv_robust"
    ])
    toks[vapply(toks, function(tk) .reg_offers(fit, tk, column), logical(1))]
  }
  expect_identical(given(absorbed), c("fixed_effects", "nobs"))
  expect_identical(offered(absorbed, "fit_stats_default"), given(absorbed))
  expect_identical(offered(plain, "fit_stats_default"), given(plain))
  for (fit in list(absorbed, plain)) {
    for (tk in .regression_tokens$show_fit_stats) {
      expect_identical(
        length(given(fit, tk)) > 0L,
        tk %in% offered(fit, "fit_stats"),
        label = tk
      )
    }
  }
})

test_that("within_r2 is estimatr's proj_r.squared, exactly", {
  fit <- .fit_lm_robust_fe()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(
    fr$info$fit_stats$pseudo_r2$within_r2,
    as.numeric(fit$proj_r.squared),
    tolerance = 1e-12
  )
  df <- table_regression(fit, show_fit_stats = c("nobs", "within_r2"))
  i <- grep("within", trimws(df[[1L]]))
  expect_length(i, 1L)
  expect_equal(
    as.numeric(df[i, 2L]),
    round(as.numeric(fit$proj_r.squared), 2),
    tolerance = 1e-12
  )
})


# ---- 10. The model type note follows se_type ----------------------------
#
# "Robust SE" is a claim about the fit: a se_type = "none" fit computes
# none, and a "classical" one is not robust. The note has to say which.

test_that("se_type = 'none': the note says so, and the cells are en dashes", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "none")
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Linear regression (no SE computed)"
  )
  expect_identical(fr$info$vcov_label, "none (se_type = \"none\")")
  out <- expect_no_error(capture.output(print(table_regression(fit))))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "Linear regression (no SE computed)", fixed = TRUE)
  expect_match(txt, "Std. errors: none (se_type = \"none\").", fixed = TRUE)
  se_col <- trimws(as.character(table_regression(fit)[["SE"]]))
  expect_true(all(se_col[nzchar(se_col)] == "–"))
})

test_that("se_type = 'classical' / 'HC3' name themselves in the note", {
  skip_if_not_installed("estimatr")
  cl <- estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "classical")
  expect_identical(
    as_regression_frame(cl, model_id = "M1")$info$extras$title_prefix,
    "Linear regression (classical SE)"
  )
  expect_identical(
    as_regression_frame(.fit_lm_robust_hc3())$info$extras$title_prefix,
    "Linear regression (robust SE)"
  )
  expect_identical(
    as_regression_frame(.fit_lm_robust_cluster())$info$extras$title_prefix,
    "Linear regression (robust SE)"
  )
})

test_that("se_type = 'stata' with clusters is labeled as vcov = 'CR1S'", {
  skip_if_not_installed("estimatr")
  skip_if_not_installed("sandwich")
  fit <- estimatr::lm_robust(
    mpg ~ wt,
    data = mtcars,
    clusters = cyl,
    se_type = "stata"
  )
  # The oracle: these are Stata's cluster-robust CR1 errors, sandwich's
  # vcovCL() with the HC1 small-sample factor, G / (G - 1) (N - 1) / (N - K).
  ols <- stats::lm(mpg ~ wt, data = mtcars)
  cr1 <- sqrt(diag(sandwich::vcovCL(ols, cluster = ~cyl, type = "HC1")))
  expect_equal(unname(fit$std.error), unname(cr1), tolerance = 1e-8)
  # The CR1S of an lm: same SEs, same t(G - 1), same label.
  se_line <- function(x) {
    sub(
      "^.*((Std\\. errors|Erreurs standards)[^.]*)\\..*$",
      "\\1",
      attr(x, "note")
    )
  }
  cols <- c("b", "se", "df", "ci", "p")
  t_est <- table_regression(fit, show_columns = cols)
  t_lm <- table_regression(
    ols,
    vcov = "CR1S",
    cluster = ~cyl,
    show_columns = cols
  )
  b_est <- broom::tidy(t_est)
  b_lm <- broom::tidy(t_lm)
  expect_equal(b_est$std.error, b_lm$std.error, tolerance = 1e-10)
  expect_equal(b_est$df, b_lm$df)
  expect_equal(b_est$p.value, b_lm$p.value, tolerance = 1e-10)
  expect_identical(se_line(t_est), se_line(t_lm))
  expect_match(
    se_line(t_est),
    "Std. errors: cluster-robust (CR1S, t(G",
    fixed = TRUE
  )
  # iv_robust beside the CR1S of an ivreg: the same again.
  if (requireNamespace("AER", quietly = TRUE)) {
    iv_est <- table_regression(
      estimatr::iv_robust(
        mpg ~ wt | hp,
        data = mtcars,
        clusters = cyl,
        se_type = "stata"
      ),
      show_columns = cols
    )
    iv_cr1s <- table_regression(
      AER::ivreg(mpg ~ wt | hp, data = mtcars),
      vcov = "CR1S",
      cluster = ~cyl,
      show_columns = cols
    )
    expect_equal(
      broom::tidy(iv_est)$std.error,
      broom::tidy(iv_cr1s)$std.error,
      tolerance = 1e-10
    )
    expect_equal(broom::tidy(iv_est)$df, broom::tidy(iv_cr1s)$df)
    expect_identical(se_line(iv_est), se_line(iv_cr1s))
  }
  # The values themselves in the call: the label of an lm given a vector.
  fit_v <- do.call(
    estimatr::lm_robust,
    list(mpg ~ wt, data = mtcars, clusters = mtcars$cyl, se_type = "stata")
  )
  expect_match(
    attr(table_regression(fit_v), "note"),
    "cluster vector supplied",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    se_line(table_regression(fit)),
    se_line(table_regression(ols, vcov = "CR1S", cluster = ~cyl))
  )
  expect_match(
    attr(table_regression(fit), "note"),
    "Erreurs standards\u00a0: robustes aux grappes (CR1S, t(G",
    fixed = TRUE
  )
  # Without clusters, "stata" is HC1, which estimatr records as such.
  hc1 <- estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "stata")
  expect_identical(hc1$se_type, "HC1")
  withr::local_options(spicy.language = "en")
  expect_match(
    attr(table_regression(hc1), "note"),
    "Std. errors: heteroskedasticity-robust (HC1)",
    fixed = TRUE
  )
})

test_that("iv_robust with se_type = 'none' names IV and the missing SE", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::iv_robust(mpg ~ wt | hp, data = mtcars, se_type = "none")
  expect_identical(
    as_regression_frame(fit, model_id = "M1")$info$extras$title_prefix,
    "IV regression (no SE computed)"
  )
})

test_that("the standard-error note writes each estimatr label as lm writes it", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  hc1 <- estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "HC1")
  cl <- estimatr::lm_robust(mpg ~ wt, data = mtcars, se_type = "classical")
  cr <- estimatr::lm_robust(mpg ~ wt, data = mtcars, clusters = cyl)
  # The label each model writes alone, at the head of the sentence.
  expect_match(
    attr(table_regression(hc1), "note"),
    "Std. errors: heteroskedasticity-robust (HC1).",
    fixed = TRUE
  )
  expect_match(
    attr(table_regression(cl), "note"),
    "Std. errors: classical (OLS).",
    fixed = TRUE
  )
  # A weighted fit is least squares weighted, as for lm(weights = ).
  for (wls in list(
    estimatr::lm_robust(
      mpg ~ wt,
      data = mtcars,
      weights = qsec,
      se_type = "classical"
    ),
    stats::lm(mpg ~ wt, data = mtcars, weights = qsec)
  )) {
    expect_match(
      attr(table_regression(wls), "note"),
      "Std. errors: classical (WLS).",
      fixed = TRUE
    )
  }
  note <- attr(
    table_regression(list(hc1, cl, cr, stats::lm(mpg ~ wt, data = mtcars))),
    "note"
  )
  expect_match(
    note,
    paste0(
      "Std. errors: Model 1: heteroskedasticity-robust (HC1); ",
      "Model 2, Model 4: classical (OLS); Model 3: cluster-robust (CR2), ",
      "clusters by cyl."
    ),
    fixed = TRUE
  )
})


test_that("sigma of lm_robust and iv_robust is lm()'s and ivreg()'s residual SE", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  skip_if_not_installed("AER")
  d <- mtcars
  d$w <- d$qsec / mean(d$qsec)
  sig <- function(fit) {
    fs <- attr(
      table_regression(fit, show_fit_stats = c("nobs", "sigma")),
      "spicy_fit_stats"
    )
    fs$sigma
  }
  # The oracles: lm() and AER::ivreg() on the same data.
  expect_equal(
    sig(estimatr::lm_robust(mpg ~ wt + hp, d)),
    stats::sigma(lm(mpg ~ wt + hp, d)),
    tolerance = 1e-10
  )
  expect_equal(
    sig(estimatr::lm_robust(mpg ~ wt + hp, d, weights = w)),
    stats::sigma(lm(mpg ~ wt + hp, d, weights = w)),
    tolerance = 1e-10
  )
  expect_equal(
    sig(estimatr::lm_robust(mpg ~ wt + hp, d, clusters = cyl, se_type = "CR2")),
    stats::sigma(lm(mpg ~ wt + hp, d)),
    tolerance = 1e-10
  )
  expect_equal(
    sig(estimatr::lm_robust(mpg ~ wt + hp, d, fixed_effects = ~cyl)),
    stats::sigma(lm(mpg ~ wt + hp + factor(cyl), d)),
    tolerance = 1e-10
  )
  # se_type = "none" keeps no res_var: the residuals give the same value.
  expect_equal(
    sig(estimatr::lm_robust(mpg ~ wt + hp, d, se_type = "none")),
    stats::sigma(lm(mpg ~ wt + hp, d)),
    tolerance = 1e-10
  )
  iv <- AER::ivreg(mpg ~ wt + hp | qsec + hp, data = d)
  expect_equal(
    sig(estimatr::iv_robust(mpg ~ wt + hp | qsec + hp, d)),
    iv$sigma,
    tolerance = 1e-10
  )
  expect_equal(sig(iv), summary(iv)$sigma, tolerance = 1e-12)
  # The value pinned: summary(ivreg) prints "Residual standard error: 2.728".
  expect_equal(sig(iv), 2.728123, tolerance = 1e-6)
  expect_equal(
    sig(AER::ivreg(mpg ~ wt + hp | qsec + hp, data = d, weights = w)),
    sig(estimatr::iv_robust(mpg ~ wt + hp | qsec + hp, d, weights = w)),
    tolerance = 1e-10
  )
  # A weighted fit without res_var has no weights to weigh its residuals.
  expect_true(is.na(spicy:::.estimatr_sigma(
    list(residuals = 1:3, weighted = TRUE, df.residual = 2)
  )))
})

# ---- An observation of leverage 1 -----------------------------------------

test_that("an estimatr fit with an observation of leverage 1 says so", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("estimatr", "2.1.0")
  d <- MASS::birthwt
  d$solo <- as.numeric(rownames(d) == "89")
  quiet_fit <- function(...) {
    withCallingHandlers(
      estimatr::lm_robust(..., data = d),
      warning = function(w) {
        if (grepl("leverage", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  said <- function(fit) {
    msgs <- character()
    withCallingHandlers(
      table_regression(fit, output = "data.frame"),
      warning = function(w) {
        if (!inherits(w, "deprecatedWarning")) {
          msgs <<- c(msgs, conditionMessage(w))
        }
        invokeRestart("muffleWarning")
      }
    )
    msgs
  }
  for (type in c("HC2", "HC3")) {
    fit <- quiet_fit(bwt ~ lwt + solo, se_type = type)
    msg <- said(fit)
    expect_length(msg, 1L)
    expect_match(
      msg,
      paste(type, "standard error of `solo` is not defined and shows a dash"),
      fixed = TRUE
    )
    expect_match(
      msg,
      "1 observation (row 89) has a leverage of 1",
      fixed = TRUE
    )
    # Without that term, no standard error is lost.
    expect_length(said(quiet_fit(bwt ~ lwt, se_type = type)), 0L)
  }
  # The words of an lm under the same estimator.
  for (type in c("HC0", "HC1")) {
    msg <- said(quiet_fit(bwt ~ lwt + solo, se_type = type))
    expect_length(msg, 1L)
    expect_match(msg, "is too small", fixed = TRUE)
    lm_msg <- tryCatch(
      table_regression(lm(bwt ~ lwt + solo, data = d), vcov = type),
      spicy_caveat = conditionMessage
    )
    expect_identical(msg, lm_msg)
  }
  expect_length(said(quiet_fit(bwt ~ lwt + solo, se_type = "classical")), 0L)
  # The effect of an absorbed factor is not shown, nor its standard error.
  d$g <- factor(ifelse(d$solo == 1, "solo", d$race))
  for (type in c("HC1", "HC3")) {
    fit <- quiet_fit(bwt ~ lwt, fixed_effects = ~g, se_type = type)
    expect_length(said(fit), 0L)
  }
})
