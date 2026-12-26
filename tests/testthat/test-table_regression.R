# Integration tests for table_regression() – Phase 1 end-to-end.

mt <- mtcars
mt$cyl <- factor(mt$cyl)

# ============================================================================
# default output
# ============================================================================

test_that("table_regression – default output: spicy_regression_table class + attrs", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  expect_s3_class(out, "spicy_regression_table")
  expect_s3_class(out, "spicy_table")
  expect_s3_class(out, "data.frame")
  expect_identical(attr(out, "title"), "Linear regression: mpg")
  expect_identical(
    attr(out, "note"),
    paste(
      "Note. Linear regression. Std. errors: classical (OLS).",
      nb("CI = confidence interval.")
    )
  )
})

test_that("table_regression – single fit and 1-list of fits behave the same", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  o1 <- table_regression(fit)
  o2 <- table_regression(list(fit))
  # Same body content (titles/labels may differ trivially)
  expect_equal(unname(unlist(o1$Variable)), unname(unlist(o2$Variable)))
})

test_that("table_regression – factor with reference: ref row en-dashed", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  ref_idx <- grep("\\(ref\\.\\)", out$Variable)
  expect_equal(length(ref_idx), 1L)
  stat_cols <- setdiff(names(out), "Variable")
  # trim padding from default decimal alignment before comparison
  expect_true(all(trimws(unlist(out[ref_idx, stat_cols])) == "–"))
})


# ============================================================================
# show_columns + standardized
# ============================================================================

test_that("table_regression – standardized != 'none' auto-injects 'beta'", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, standardized = "refit")
  expect_true("β" %in% names(out))
})

test_that("table_regression – 'beta' without standardized errors with spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, show_columns = c("b", "beta")),
    class = "spicy_invalid_input"
  )
})

test_that("table_regression – partial_eta2 + partial_eta2_ci render as atomic columns", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    show_columns = c("b", "partial_eta2", "partial_eta2_ci")
  )
  wt_row <- out[out$Variable == "wt", , drop = FALSE]
  # `partial_eta2` is the estimate-only cell (no brackets); the CI
  # is in its own column under "η² 95% CI".
  expect_match(trimws(wt_row$`η²`), "^[0-9]+\\.[0-9]+$")
  expect_match(trimws(wt_row$`η² 95% CI`), "^\\[.*\\]$")
})


# ============================================================================
# stars (Q12)
# ============================================================================

test_that("table_regression – stars = TRUE applied to B (no β requested)", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, stars = TRUE)
  wt_row <- out[out$Variable == "wt", , drop = FALSE]
  expect_match(wt_row$B, "\\*\\*\\*$")
})

test_that("table_regression – stars on B when both B and β are shown", {
  skip_on_cran()
  # Convention aligned with SPSS, Stata `esttab`, SAS, and the R
  # ecosystem (modelsummary, gtsummary, parameters): stars are
  # anchored on the raw coefficient B. β is a deterministic
  # rescaling of B; its p-value is identical, so adding stars on
  # both columns would be redundant. β stays plain, B carries
  # the significance signal.
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, standardized = "refit", stars = TRUE)
  wt_row <- out[out$Variable == "wt", , drop = FALSE]
  expect_match(wt_row$B, "\\*\\*\\*$")
  # β should NOT carry the stars when B is shown.
  expect_false(grepl("\\*", wt_row$β))
})


# ============================================================================
# Multi-model + nested
# ============================================================================

test_that("table_regression – two models: per-model column groups", {
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2))
  expect_true("Model 1: B" %in% names(out))
  expect_true("Model 2: B" %in% names(out))
})

test_that("table_regression – names(list) used as model labels", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(Crude = m1, Adjusted = m2))
  expect_true(any(grepl("^Crude: B$", names(out))))
  expect_true(any(grepl("^Adjusted: B$", names(out))))
})

test_that("table_regression – nested = TRUE injects change-stat rows + Hierarchical title", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2), nested = TRUE)
  expect_identical(attr(out, "title"), "Hierarchical linear regression: mpg")
  vars <- trimws(out$Variable)
  expect_true("ΔR²" %in% vars)
  expect_true("F-change" %in% vars)
  expect_true("p (change)" %in% vars)
  # Old footer block is gone.
  expect_no_match(attr(out, "note"), "Model comparison")
})


# ============================================================================
# Output dispatch – non-default formats
# ============================================================================

test_that("output = 'data.frame' returns plain data.frame", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, output = "data.frame")
  expect_s3_class(out, "data.frame")
  expect_false(inherits(out, "spicy_regression_table"))
  # The displayed table with its numbers: as.data.frame() of the default.
  expect_identical(out, as.data.frame(table_regression(fit)))
  expect_type(out$B, "double")
})

test_that("output = 'long' returns broom-style long format", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, output = "long")
  expect_s3_class(out, "data.frame")
  expect_true(all(
    c(
      "model_id",
      "term",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "p.value"
    ) %in%
      names(out)
  ))
})

test_that("output = 'excel' without path errors with spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, output = "excel"),
    class = "spicy_invalid_input"
  )
})

test_that("output = 'word' without path errors with spicy_invalid_input", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, output = "word"),
    class = "spicy_invalid_input"
  )
})

test_that("output = 'gt' returns a gt_tbl object when gt installed", {
  skip_on_cran()
  skip_if_not_installed("gt")
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, output = "gt")
  expect_s3_class(out, "gt_tbl")
})

test_that("output = 'flextable' returns a flextable object when installed", {
  skip_if_not_installed("flextable", "0.9.10")
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, output = "flextable")
  expect_s3_class(out, "flextable")
})

test_that("output = 'tinytable' returns a tinytable object when installed", {
  skip_if_not_installed("tinytable")
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, output = "tinytable")
  # tinytable mixes S3 and S4 across versions; inherits() works for both.
  expect_true(inherits(out, "tinytable"))
})


# ============================================================================
# Validation guarantees
# ============================================================================

test_that("table_regression – NULL models errors with spicy_invalid_input", {
  expect_error(
    table_regression(NULL),
    class = "spicy_invalid_input"
  )
})

test_that("table_regression – class without as_regression_frame method errors with spicy_unsupported", {
  skip_on_cran()
  # Phase 1-6 added methods for many classes including mixed-effects,
  # survival, ordinal, multinomial, robust, fixed-effects, GAM, rms,
  # Bayesian etc. Genuinely-unsupported off-roadmap classes still
  # error through the validate_models_input() gate.
  fake <- structure(list(), class = "rlmer_robustlmm")
  expect_error(
    table_regression(fake),
    class = "spicy_unsupported"
  )
})

test_that("an unsupported class is refused with every registry class named", {
  skip_on_cran()
  err <- expect_error(
    table_regression(structure(list(), class = "foo")),
    class = "spicy_unsupported"
  )
  msg <- conditionMessage(err)
  words <- strsplit(msg, "[^A-Za-z0-9_]+")[[1]]
  expect_identical(setdiff(table_regression_models()$class, words), character())
  expect_match(msg, "table_regression_models()", fixed = TRUE)
})

test_that("table_regression – binomial glm fits cleanly (Phase 3)", {
  fit <- glm(am ~ mpg, data = mt, family = binomial)
  out <- table_regression(fit)
  expect_s3_class(out, "spicy_regression_table")
  expect_match(attr(out, "title"), "^Logistic regression: am$")
  td <- broom::tidy(out)
  # z-asymptotic inference per glm convention (summary.glm,
  # parameters::model_parameters, Stata logit, SPSS LOGISTIC)
  expect_true(all(td$test_type == "z"))
  expect_true(all(is.infinite(td$df)))
})


# ============================================================================
# Print method
# ============================================================================

test_that("print.spicy_regression_table – invisible return + non-empty stdout", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  txt <- capture.output(p <- print(out))
  expect_identical(p, out) # invisible(x) returns x
  expect_true(any(nzchar(txt)))
  expect_true(any(grepl("Variable", txt)))
})


# ============================================================================
# Polish round 2 – Q1/Q2 conflict warnings, stars validation, AME naming
# ============================================================================

test_that("AME – binary numeric var keeps the var name (not '<var>1')", {
  skip_on_cran()
  # mtcars$am is 0/1 INTEGER (not factor). marginaleffects returns
  # the contrast string "1 - 0" for binary numerics; we must not
  # mistake that for a factor and concatenate `am1`. The AME row
  # must align with the B coef row, both keyed `am`.
  fit <- lm(mpg ~ wt + am, data = mtcars)
  td <- broom::tidy(table_regression(fit, show_columns = c("b", "ame")))
  ame <- td[td$estimate_type == "ame", ]
  expect_true("am" %in% ame$term)
  expect_false("am1" %in% ame$term)
})

test_that("AME – true factor still gets <var><level> naming", {
  skip_on_cran()
  # Sanity: factor predictors must still produce <var><level> AME
  # rows so they align with the B coef rows (cyl6, cyl8).
  fit <- lm(mpg ~ wt + cyl, data = mt)
  td <- broom::tidy(table_regression(fit, show_columns = c("b", "ame")))
  ame_terms <- td$term[td$estimate_type == "ame"]
  expect_true(all(c("cyl6", "cyl8") %in% ame_terms))
})

test_that("Q1 – names(list) + model_labels conflict warns spicy_ignored_arg", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_warning(
    table_regression(list(A = m1, B = m2), model_labels = c("X", "Y")),
    class = "spicy_ignored_arg"
  )
})

test_that("Q1 – names(list) alone (no explicit model_labels): no warning", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_no_warning(
    table_regression(list(A = m1, B = m2)),
    class = "spicy_ignored_arg"
  )
})

test_that("Q2 – show_intercept=FALSE + non-default intercept_position warns", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_warning(
    table_regression(fit, show_intercept = FALSE, intercept_position = "last"),
    class = "spicy_ignored_arg"
  )
})

test_that("Q2 – show_intercept=FALSE + default intercept_position: no warning", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_no_warning(
    table_regression(fit, show_intercept = FALSE),
    class = "spicy_ignored_arg"
  )
})

test_that("stars validation – empty numeric errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, stars = setNames(numeric(0), character(0))),
    class = "spicy_invalid_input"
  )
})

test_that("stars validation – out-of-range threshold errors", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, stars = c("*" = 0, "**" = -0.01)),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, stars = c("*" = 1.5)),
    class = "spicy_invalid_input"
  )
})

test_that("stars validation – empty / unnamed name errors", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, stars = c(0.05, 0.01)), # no names
    class = "spicy_invalid_input"
  )
  bad <- setNames(c(0.05, 0.01), c("*", ""))
  expect_error(
    table_regression(fit, stars = bad),
    class = "spicy_invalid_input"
  )
})


# ============================================================================
# Polish round 3 – full Q21 validation cascade wired into orchestrator
# ============================================================================

test_that("vcov – unknown type errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, vcov = "HC99"),
    class = "spicy_invalid_input"
  )
})

test_that("vcov – CR* without cluster errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, vcov = "CR2"),
    class = "spicy_invalid_input"
  )
})

test_that("vcov – list length mismatch errors spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(m1, m2), vcov = list("classical")),
    class = "spicy_invalid_input"
  )
})

test_that("ci_level – out of range errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, ci_level = 1.5),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, ci_level = 0),
    class = "spicy_invalid_input"
  )
})

test_that("show_columns – unknown token errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, show_columns = c("b", "BOGUS")),
    class = "spicy_invalid_input"
  )
})

test_that("show_columns – empty errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, show_columns = character(0)),
    class = "spicy_invalid_input"
  )
})

test_that("show_fit_stats – unknown token errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, show_fit_stats = c("nobs", "nope")),
    class = "spicy_invalid_input"
  )
})

test_that("show_fit_stats – change tokens accepted under nested = TRUE", {
  skip_on_cran()
  # Since 0.12 the `nested_stats` argument was removed: change tokens
  # (`r2_change`, `f_change`, `p_change`, ...) are regular
  # `show_fit_stats` entries. An unknown token raises the same
  # spicy_invalid_input as any other show_fit_stats typo.
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(
      list(m1, m2),
      nested = TRUE,
      show_fit_stats = c("f_change", "BOGUS")
    ),
    class = "spicy_invalid_input"
  )
})

test_that("digit args – non-positive integer errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, digits = -1L),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, p_digits = "three"),
    class = "spicy_invalid_input"
  )
})

test_that("decimal_mark – multi-character errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, decimal_mark = "..."),
    class = "spicy_invalid_input"
  )
})

test_that("decimal_mark – the CI note quotes the coverage with the mark", {
  skip_on_cran()
  # Decision 27, note surface: "97,5% CIs: profile likelihood." -- the
  # coverage in a footer follows the same mark as the header it glosses.
  fit <- suppressWarnings(glm(am ~ wt, data = mt, family = binomial()))
  tbl <- table_regression(
    fit,
    ci_level = 0.975,
    decimal_mark = ",",
    ci_method = "profile"
  )
  note <- attr(tbl, "note")
  expect_match(note, "97,5% CIs: profile likelihood.", fixed = TRUE)
  expect_false(grepl("97.5", note, fixed = TRUE))
  # The period stays the period, exactly as before.
  tbl_dot <- table_regression(fit, ci_level = 0.975, ci_method = "profile")
  expect_match(
    attr(tbl_dot, "note"),
    "97.5% CIs: profile likelihood.",
    fixed = TRUE
  )
})

test_that("reference_label – empty string errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(fit, reference_label = ""),
    class = "spicy_invalid_input"
  )
})

test_that("model_labels – length mismatch errors spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(m1, m2), model_labels = "only_one"),
    class = "spicy_invalid_input"
  )
})

test_that("outcome_labels – length mismatch errors spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(m1, m2), outcome_labels = "only_one"),
    class = "spicy_invalid_input"
  )
})

test_that("labels - an unknown key warns and is left out (decision 54)", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_warning(
    out <- table_regression(fit, labels = c("nonexistent_predictor" = "Foo")),
    class = "spicy_unknown_name"
  )
  expect_identical(out$Variable, table_regression(fit)$Variable)
})

# The terms the warning of `labels` cites are names `labels` accepts: a row
# named after its equation or outcome category ("selection: z", "B: x") is
# cited under its term. One call per fixture, with every name cited.
for (id in c(
  "multinom",
  "selection",
  "zeroinfl",
  "hurdle",
  "glmmTMB_disp",
  "mlogit",
  "betareg"
)) {
  test_that(paste("labels - the terms its warning cites are labels:", id), {
    skip_on_cran()
    fit <- .class_fixture(id)
    # Two multinomial models take the layout in rows ("B: x"), whose names
    # `keep` still lists.
    if (identical(id, "multinom")) {
      fit <- list(fit, fit)
      w_keep <- expect_warning(
        table_regression(fit, keep = "nope"),
        class = "spicy_no_match"
      )
      expect_match(conditionMessage(w_keep), "\"B: x\"", fixed = TRUE)
    }
    w <- expect_warning(
      table_regression(fit, labels = c(nope = "X")),
      class = "spicy_unknown_name"
    )
    hint <- sub(".*The terms of this table: ", "", conditionMessage(w))
    cited <- gsub(
      "\"",
      "",
      regmatches(hint, gregexpr("\"[^\"]*\"", hint))[[1L]]
    )
    expect_gt(length(cited), 0L)
    expect_no_warning(
      table_regression(
        fit,
        labels = stats::setNames(rep("L", length(cited)), cited)
      ),
      class = "spicy_unknown_name"
    )
  })
}

test_that("nested = TRUE – different nobs errors spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  # Drop one row to force nobs mismatch
  m2 <- lm(mpg ~ wt + cyl, data = mt[-1, ])
  expect_error(
    table_regression(list(m1, m2), nested = TRUE),
    class = "spicy_invalid_input"
  )
})

test_that("nested = TRUE – different DV errors spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(hp ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(m1, m2), nested = TRUE),
    class = "spicy_invalid_input"
  )
})

test_that("output = 'excel' with non-existent dir errors spicy_invalid_input", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(
      fit,
      output = "excel",
      excel_path = "/no/such/directory/out.xlsx"
    ),
    class = "spicy_invalid_input"
  )
})


# ============================================================================
# Polish round 4 – show_fit_stats footer block, labels for coef-style
# names, align argument
# ============================================================================

test_that("show_fit_stats – default tokens (n / R² / Adj. R²) appear in body", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_true("n" %in% out$Variable)
  expect_true("R²" %in% out$Variable)
  expect_true("Adj. R²" %in% out$Variable)
})

test_that("show_fit_stats – custom tokens (omega2, sigma, AIC) appear", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(
    fit,
    show_fit_stats = c("nobs", "omega2", "sigma", "aic")
  )
  expect_true("ω²" %in% out$Variable)
  expect_true("σ̂" %in% out$Variable)
  expect_true("AIC" %in% out$Variable)
})

test_that("show_fit_stats = FALSE drops the footer block", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  # Positive control first: a negative membership on typed-out labels
  # asserts nothing the day one of them is renamed -- it just stops
  # matching and stays green. Pin that these three strings ARE the
  # footer rows before asserting they are gone.
  kept <- table_regression(fit)
  expect_true(all(c("n", "R²", "Adj. R²") %in% kept$Variable))

  out <- table_regression(fit, show_fit_stats = FALSE)
  expect_false(any(c("n", "R²", "Adj. R²") %in% out$Variable))
})

test_that("show_fit_stats – multi-model: each model contributes its values", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2), show_fit_stats = c("nobs", "r2"))
  # Both n rows present; R² differs across the two model columns
  expect_true("n" %in% out$Variable)
  expect_true("R²" %in% out$Variable)
  r2_row <- out[out$Variable == "R²", , drop = FALSE]
  m1_first <- trimws(r2_row[["Model 1: B"]])
  m2_first <- trimws(r2_row[["Model 2: B"]])
  expect_true(nzchar(m1_first))
  expect_true(nzchar(m2_first))
  expect_false(identical(m1_first, m2_first))
})

test_that("group_sep_rows attribute marks the body / fit-stats divider", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  sep <- attr(out, "group_sep_rows")
  expect_true(length(sep) == 1L && sep > 0L)
  # Separator points to the row right after the body ends
  expect_equal(out$Variable[sep], "n")
})

test_that("labels – coef-style key (cyl6) renames the contrast row", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    labels = c("cyl6" = "6 cylinders", "cyl8" = "8 cylinders")
  )
  # Indented level rows are renamed (two-space level indent pinned)
  expect_true("  6 cylinders" %in% out$Variable)
  expect_true("  8 cylinders" %in% out$Variable)
  # Factor header still uses the term name "cyl"
  expect_true("cyl:" %in% out$Variable)
})

test_that("labels – mixed term + coef-style keys both honored", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    labels = c("cyl" = "Cylinders", "cyl6" = "Six", "wt" = "Weight")
  )
  expect_true("Weight" %in% out$Variable)
  expect_true("Cylinders:" %in% out$Variable)
  expect_true("  Six" %in% out$Variable)
})

# The reference level is named as its coefficient would be ("cyl4"); the
# reference mark stays.
test_that("labels - the reference level is named as its coefficient", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl + am, data = transform(mt, am = factor(am)))
  lab <- c(cyl4 = "Four", am0 = "Automatic")
  expect_no_warning(out <- table_regression(fit, labels = lab))
  expect_true(all(c("  Four (ref.)", "  Automatic (ref.)") %in% out$Variable))
  out <- table_regression(fit, labels = lab, reference_label = "= ref")
  expect_true("  Four = ref" %in% out$Variable)
  expect_no_warning(
    out <- table_regression(fit, labels = lab, factor_layout = "flat")
  )
  expect_true("Four (ref.)" %in% out$Variable)
  # inline() finds the row by its level, not by its label.
  tbl <- table_regression(lm(mpg ~ cyl, data = mt), labels = lab[1L])
  err <- tryCatch(inline(tbl, cyl, "4", "b"), error = identity)
  expect_match(conditionMessage(err), "reference category")
  # Two models whose references differ: one row, renamed, and unmarked;
  # the mark moves to the cell of the model whose reference it is.
  m4 <- lm(mpg ~ cyl, data = mt)
  m6 <- lm(mpg ~ cyl, data = transform(mt, cyl = relevel(cyl, "6")))
  out <- table_regression(list(m4, m6), labels = lab[1L])
  expect_identical(sum(out$Variable == "  Four"), 1L)
  expect_false(any(grepl("(ref.)", out$Variable, fixed = TRUE)))
  expect_false(any(grepl("^  4", out$Variable)))
  # A factor with no reference row keeps its unknown-name warning.
  ord <- lm(mpg ~ cyl, data = transform(mt, cyl = factor(cyl, ordered = TRUE)))
  expect_warning(
    suppressMessages(table_regression(ord, labels = lab[1L])),
    class = "spicy_unknown_name"
  )
})

test_that("labels - the reference label in the header and in the note", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl + am, data = transform(mt, am = factor(am)))
  lab <- c(cyl4 = "Four", am0 = "Automatic")
  out <- table_regression(fit, labels = lab, reference_style = "annotation")
  expect_true(all(
    c("cyl: [ref: Four]", "am: [ref: Automatic]") %in% out$Variable
  ))
  out <- table_regression(fit, labels = lab, reference_style = "footer")
  expect_match(
    attr(out, "note"),
    nb("Reference categories: cyl = Four; am = Automatic."),
    fixed = TRUE
  )
  # Two models whose references differ: each level its label, followed
  # by the model it is the reference of.
  m6 <- lm(mpg ~ cyl, data = transform(mt, cyl = relevel(cyl, "6")))
  out <- table_regression(
    list(lm(mpg ~ cyl, data = mt), m6),
    labels = c(cyl4 = "Four", cyl6 = "Six"),
    reference_style = "footer"
  )
  expect_match(
    attr(out, "note"),
    nb("cyl = Four (Model 1), Six (Model 2)."),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  out <- table_regression(fit, labels = lab, reference_style = "footer")
  expect_match(attr(out, "note"), nb("cyl = Four\u00a0; am = Automatic."))
})

test_that("labels - the reference level across model classes", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  set.seed(3)
  n <- 150
  d <- data.frame(
    y = rnorm(n),
    yb = rbinom(n, 1, 0.5),
    sex = factor(sample(c("Male", "Female"), n, TRUE), c("Male", "Female")),
    x = rnorm(n),
    o = factor(sample(c("A", "B", "C"), n, TRUE)),
    time = rexp(n),
    ev = rbinom(n, 1, 0.7),
    id = factor(rep(1:15, each = 10))
  )
  d$y <- d$y + rnorm(15)[d$id]
  d$ord <- factor(sample(c("lo", "mid", "hi"), n, TRUE), c("lo", "mid", "hi"))
  fits <- list(
    multinom = nnet::multinom(o ~ sex + x, data = d, trace = FALSE),
    lrm = rms::lrm(yb ~ sex + x, data = d),
    ols = rms::ols(y ~ sex + x, data = d),
    coxph = survival::coxph(survival::Surv(time, ev) ~ sex + x, data = d),
    lmer = lme4::lmer(y ~ sex + x + (1 | id), data = d),
    polr = MASS::polr(ord ~ sex + x, data = d, Hess = TRUE)
  )
  for (nm in names(fits)) {
    out <- suppressMessages(
      table_regression(fits[[nm]], labels = c(sexMale = "Men"))
    )
    expect_true("  Men (ref.)" %in% out$Variable, label = nm)
  }
  # Multinomial in rows (with another model): the reference row of the
  # other model takes the label; the category rows are not named.
  out <- table_regression(
    list(fits$multinom, lm(y ~ sex + x, data = d)),
    labels = c(sexMale = "Men")
  )
  expect_true("  Men (ref.)" %in% out$Variable)
  expect_true("  B: Male (ref.)" %in% out$Variable)
  expect_warning(
    table_regression(fits$multinom, labels = c("B: sexMale" = "X")),
    class = "spicy_unknown_name"
  )
})

test_that("labels – a key that exists in only ONE model applies there only", {
  skip_on_cran()
  # Mundlak-style comparison: the within / between decomposition exists
  # in the second model only. `labels` keys are validated against the
  # UNION of every model's terms, so naming a term absent from model 1
  # is legal, and the label lands on the rows where the term exists.
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + hp, data = mt)
  out <- table_regression(
    list(Naive = m1, Adjusted = m2),
    labels = c(wt = "Weight", hp = "Horsepower")
  )
  expect_true("Weight" %in% out$Variable)
  expect_true("Horsepower" %in% out$Variable)
  # The Horsepower row is empty under the model that lacks the term.
  hp_row <- out[out$Variable == "Horsepower", , drop = FALSE]
  expect_identical(nrow(hp_row), 1L)
  # A key absent from EVERY model warns and is left out, like any unknown
  # key; one that a single model holds does not warn.
  expect_warning(
    out_nope <- table_regression(list(m1, m2), labels = c(nope = "X")),
    class = "spicy_unknown_name"
  )
  expect_identical(
    out_nope$Variable,
    table_regression(list(m1, m2))$Variable
  )
})

test_that("labels - an interaction's term label names its header, or its one row when flat", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("rms")
  set.seed(2)
  d <- data.frame(
    age = rnorm(200, 40, 10),
    wc = factor(sample(c("no", "yes"), 200, TRUE)),
    g3 = factor(sample(c("a", "b", "c"), 200, TRUE))
  )
  d$y <- d$age / 10 + (d$wc == "yes") + rnorm(200)
  d$yo <- cut(d$y, 4, ordered_result = TRUE)
  d$yb <- as.integer(d$y > stats::median(d$y))
  fits <- list(
    lm = stats::lm(y ~ age * wc, data = d),
    glm = stats::glm(yb ~ age * wc, data = d, family = stats::binomial),
    ols = rms::ols(y ~ age * wc, data = d),
    polr = MASS::polr(yo ~ age * wc, data = d, Hess = TRUE)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    # The engine's own names: one interaction term, one coefficient of it.
    expect_true("age:wc" %in% attr(stats::terms(fit), "term.labels"))
    inter <- grep(
      "age.*wc",
      setdiff(names(stats::coef(fit)), "age"),
      value = TRUE
    )
    expect_length(inter, 1L)
    base <- trimws(table_regression(fit)$Variable)
    # A factor enters the term: a header, then the row named from its
    # parts, the variable and the level.
    head <- "age \u00D7 wc:"
    row <- "age \u00D7 yes"
    expect_identical(base[match(head, base) + 1L], row, label = nm)
    expect_no_warning(
      out <- trimws(
        table_regression(fit, labels = c("age:wc" = "Age x WC"))$Variable
      )
    )
    # The term label names the header, in place; the row keeps its name.
    expect_identical(out[base == head], "Age x WC:", label = nm)
    expect_identical(out[base != head], base[base != head])
    # The coefficient key names the row.
    both <- trimws(
      table_regression(
        fit,
        labels = c("age:wc" = "Term", "age:wcyes" = "Row")
      )$Variable
    )
    expect_identical(both[base == row], "Row", label = nm)
    expect_identical(both[base == head], "Term:", label = nm)
    # Flat, there is no header: the term label names its one row.
    flat <- trimws(table_regression(fit, factor_layout = "flat")$Variable)
    frow <- "age \u00D7 wcyes"
    expect_true(frow %in% flat, label = nm)
    fout <- trimws(
      table_regression(
        fit,
        labels = c("age:wc" = "Age x WC"),
        factor_layout = "flat"
      )$Variable
    )
    expect_identical(fout[flat == frow], "Age x WC", label = nm)
  }
  # A variable whose name opens another's: "age:wc" names "age:wcyes",
  # never "age2:wcyes", which belongs to "age2:wc".
  d$age2 <- d$age^2 / 100
  fit2 <- stats::lm(y ~ age2 + age + wc + age2:wc + age:wc, data = d)
  expect_true(all(
    c("age:wc", "age2:wc") %in% attr(stats::terms(fit2), "term.labels")
  ))
  expect_true(all(c("age:wcyes", "age2:wcyes") %in% names(stats::coef(fit2))))
  base2 <- trimws(table_regression(fit2, factor_layout = "flat")$Variable)
  out2 <- trimws(
    table_regression(
      fit2,
      labels = c("age:wc" = "Age x WC", "age2:wc" = "Age2 x WC"),
      factor_layout = "flat"
    )$Variable
  )
  expect_identical(out2[base2 == "age \u00D7 wcyes"], "Age x WC")
  expect_identical(out2[base2 == "age2 \u00D7 wcyes"], "Age2 x WC")
  # A factor by a three-level factor: the term names two rows. Grouped,
  # they sit under a header, which the term label names.
  fit <- stats::lm(y ~ wc * g3, data = d)
  rows <- grep(":", names(stats::coef(fit)), fixed = TRUE, value = TRUE)
  expect_identical(rows, c("wcyes:g3b", "wcyes:g3c"))
  expect_no_warning(
    grouped <- table_regression(fit, labels = c("wc:g3" = "WC x G3"))
  )
  expect_true("WC x G3:" %in% trimws(grouped$Variable))
  # Flat, there is no header: the term labels none of its rows, and the
  # warning lists them.
  w <- expect_warning(
    out <- table_regression(
      fit,
      labels = c("wc:g3" = "WC x G3"),
      factor_layout = "flat"
    ),
    class = "spicy_unknown_name"
  )
  # A warning of its own: the term is a term of the table, it spans
  # several rows.
  msg <- conditionMessage(w)
  expect_match(
    msg,
    '`labels` names a term that spans several rows: "wc:g3".',
    fixed = TRUE
  )
  expect_match(
    msg,
    "It labels none of them. Label each row by its name.",
    fixed = TRUE
  )
  expect_match(msg, '"wc:g3" names "wcyes:g3b", "wcyes:g3c".', fixed = TRUE)
  expect_false(grepl("matches nothing", conditionMessage(w), fixed = TRUE))
  expect_identical(
    out$Variable,
    table_regression(fit, factor_layout = "flat")$Variable
  )
})


# ============================================================================
# labels contract (decision 54): names by default, the label attributes on
# request, the four forms of the descriptive tables
# ============================================================================

test_that("labels - names by default: title, terms, headers, outcome spanners", {
  sh <- sochealth
  fits <- list(
    lm = lm(bmi ~ age + sex, data = sh),
    glm = glm(smoking ~ age + sex, data = sh, family = binomial())
  )
  dvs <- c(lm = "bmi", glm = "smoking")
  for (k in names(fits)) {
    out <- table_regression(fits[[k]])
    expect_match(attr(out, "title"), paste0(": ", dvs[[k]], "$"))
    expect_true(all(c("age", "sex:", "  Male") %in% out$Variable))
    expect_false(any(c("Age (years)", "Sex:") %in% out$Variable))
  }
  # Two models with different labelled outcomes: each outcome heads its
  # columns by name, and no Outcome row repeats it.
  two <- table_regression(
    list(lm(wellbeing_score ~ age + sex, data = sh), fits$lm)
  )
  expect_identical(names(attr(two, "spanners")), c("wellbeing_score", "bmi"))
  expect_false("Outcome" %in% two$Variable)
})

test_that("labels = TRUE - the outcome, numeric terms and factor headers read their label", {
  skip_on_cran()
  sh <- sochealth
  fits <- list(
    lm = lm(bmi ~ age + sex, data = sh),
    glm = glm(smoking ~ age + sex, data = sh, family = binomial())
  )
  outcome <- c(lm = "Body mass index", glm = "Current smoker")
  for (k in names(fits)) {
    out <- table_regression(fits[[k]], labels = TRUE)
    expect_match(attr(out, "title"), paste0(": ", outcome[[k]]), fixed = TRUE)
    expect_true(all(
      c("Age (years)", "Sex:", "  Female (ref.)", "  Male") %in% out$Variable
    ))
    expect_false(any(c("age", "sex:") %in% out$Variable))
    # The typed body the rich engines read says the same.
    typed <- as_structured(out)$body$Variable
    expect_true(all(c("Age (years)", "Sex:") %in% typed))
  }
  two <- table_regression(
    list(lm(wellbeing_score ~ age + sex, data = sh), fits$lm),
    labels = TRUE
  )
  expect_identical(
    names(attr(two, "spanners")),
    c("WHO-5 wellbeing index (0-100)", "Body mass index")
  )
  expect_false("Outcome" %in% two$Variable)
})

test_that("labels = TRUE - lmer: the random-effect rows name their factor by its label", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(
    wellbeing_score ~ age + sex + (1 | education),
    data = sochealth[1:600, ]
  )
  base <- table_regression(fit)$Variable
  out <- table_regression(fit, labels = TRUE)
  expect_match(
    attr(out, "title"),
    ": WHO-5 wellbeing index (0-100)",
    fixed = TRUE
  )
  expect_true(all(c("Age (years)", "Sex:", "  Male") %in% out$Variable))
  other <- !base %in% c("age", "sex:")
  # The grouping factor is a variable of the table as the others are.
  want <- sub("education", "Highest education level", base[other], fixed = TRUE)
  expect_gt(sum(want != base[other]), 1L)
  expect_identical(out$Variable[other], want)
  # A block header is set by the package: its name as a key matches no
  # term, warns and is left out.
  expect_warning(
    blocked <- table_regression(fit, labels = c("Random effects" = "RE")),
    class = "spicy_unknown_name"
  )
  expect_identical(blocked$Variable, base)
})

test_that("labels = TRUE - coxph: a label the model frame lost is read off the data", {
  skip_on_cran()
  skip_if_not_installed("survival")
  sh <- as.data.frame(sochealth[!is.na(sochealth$bmi), ])
  sh$time <- sh$bmi
  sh$status <- as.integer(sh$age > 50)
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = sh)
  # model.frame() rebuilds the factor from its levels, without its label.
  expect_null(attr(stats::model.frame(fit)$sex, "label"))
  out <- table_regression(fit, labels = TRUE)$Variable
  expect_true(all(c("Age (years)", "Sex:", "  Male") %in% out))
  # The same through the data of the call alone, insight aside.
  local_mocked_bindings(
    .reg_insight_data = function(fit) NULL,
    .package = "spicy"
  )
  expect_identical(table_regression(fit, labels = TRUE)$Variable, out)
})

test_that("labels = TRUE - lme: the terms are read off the data", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  sh <- as.data.frame(sochealth[!is.na(sochealth$bmi), ])
  fit <- nlme::lme(bmi ~ age + sex, random = ~ 1 | education, data = sh)
  out <- table_regression(fit, labels = TRUE)
  expect_match(attr(out, "title"), ": Body mass index", fixed = TRUE)
  expect_true(all(c("Age (years)", "Sex:", "  Male") %in% out$Variable))
})

test_that("labels = TRUE - a fit whose data is gone keeps its names, silently", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- local({
    dat <- as.data.frame(sochealth[!is.na(sochealth$bmi), ])
    dat$time <- dat$bmi
    dat$status <- as.integer(dat$age > 50)
    survival::coxph(survival::Surv(time, status) ~ age + sex, data = dat)
  })
  rm(list = "dat", envir = environment(stats::formula(fit)))
  expect_no_warning(out <- table_regression(fit, labels = TRUE))
  expect_true(all(c("age", "sex:") %in% out$Variable))
})

test_that("labels = TRUE - transformed terms keep their names, interactions read their parts", {
  skip_on_cran()
  fit <- lm(bmi ~ poly(age, 2) + sex * income + log(income), data = sochealth)
  out <- table_regression(fit, labels = TRUE)$Variable
  inc <- "Monthly household income (CHF)"
  expect_true(all(
    c(
      "poly(age, 2):",
      paste0("Sex \u00D7 ", inc, ":"),
      paste0("  Male \u00D7 ", inc),
      "log(income)"
    ) %in%
      out
  ))
  # The main effect of income is the variable and takes its label; the
  # log(income) column, onto which the model frame copied the attribute,
  # is not.
  expect_identical(sum(out == "Monthly household income (CHF)"), 1L)
  flat <- table_regression(fit, labels = TRUE, factor_layout = "flat")
  expect_true(all(c("sexMale", "poly(age, 2)1") %in% flat$Variable))
})

test_that("labels = var_labels() - a rename over the label attributes", {
  skip_on_cran()
  fit <- lm(bmi ~ age + sex, data = sochealth)
  out <- table_regression(fit, labels = var_labels(age = "Age in years"))
  expect_match(attr(out, "title"), ": Body mass index", fixed = TRUE)
  expect_true(all(c("Age in years", "Sex:", "  Male") %in% out$Variable))
  withr::local_options(spicy.var_labels = FALSE)
  again <- table_regression(fit, labels = var_labels(age = "Age in years"))
  expect_identical(again$Variable, out$Variable)
})

test_that("labels = c(...) - coefficient keys apply, the rest stays names", {
  skip_on_cran()
  fit <- lm(bmi ~ age + sex, data = sochealth)
  out <- table_regression(
    fit,
    labels = c(sexMale = "Men", "(Intercept)" = "Constant")
  )
  expect_match(attr(out, "title"), ": bmi$")
  expect_true(all(c("Constant", "age", "sex:", "  Men") %in% out$Variable))
  # The outcome answers to its own name.
  named_dv <- table_regression(fit, labels = c(bmi = "BMI (kg/m2)"))
  expect_match(attr(named_dv, "title"), ": BMI (kg/m2)", fixed = TRUE)
})

test_that("labels - options(spicy.var_labels = TRUE) is the base of a named vector", {
  skip_on_cran()
  fit <- lm(bmi ~ age + sex, data = sochealth)
  withr::local_options(spicy.var_labels = TRUE)
  out <- table_regression(fit, labels = c(sexMale = "Men"))
  expect_match(attr(out, "title"), ": Body mass index", fixed = TRUE)
  expect_true(all(c("Age (years)", "Sex:", "  Men") %in% out$Variable))
  # It is the default too, and a FALSE typed in the call wins over it.
  expect_identical(
    table_regression(fit)$Variable,
    table_regression(fit, labels = TRUE)$Variable
  )
  expect_true("age" %in% table_regression(fit, labels = FALSE)$Variable)
})

test_that("labels = TRUE - an explicit outcome_labels still wins", {
  skip_on_cran()
  sh <- sochealth
  ms <- list(lm(wellbeing_score ~ age, data = sh), lm(bmi ~ age, data = sh))
  out <- table_regression(
    ms,
    labels = TRUE,
    outcome_labels = c("Well-being", "BMI")
  )
  row <- out[out$Variable == "Outcome", , drop = FALSE]
  expect_identical(trimws(row[["Model 1: B"]]), "Well-being")
  expect_identical(trimws(row[["Model 2: B"]]), "BMI")
  expect_identical(names(attr(out, "spanners")), c("Model 1", "Model 2"))
})

test_that("labels = TRUE - two outcomes sharing a label head their columns by name", {
  skip_on_cran()
  sh <- sochealth
  attr(sh$life_sat_work, "label") <- attr(sh$life_sat_health, "label")
  ms <- list(
    lm(life_sat_health ~ age, data = sh),
    lm(life_sat_work ~ age, data = sh)
  )
  out <- table_regression(ms, labels = TRUE)
  expect_identical(
    names(attr(out, "spanners")),
    c("life_sat_health", "life_sat_work")
  )
})

test_that("labels - NULL and unnamed vectors are errors", {
  skip_on_cran()
  fit <- lm(bmi ~ age, data = sochealth)
  expect_error(
    table_regression(fit, labels = NULL),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, labels = c("Age (years)")),
    class = "spicy_invalid_input"
  )
})

test_that("align – 'decimal' is default; padding applied to numeric cols", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  expect_equal(attr(out, "align"), "decimal")
  # Decimal-aligned strings are pre-padded → cells contain spaces
  b_col <- out$B
  # At least some cells start or end with a space (padding)
  expect_true(any(grepl("^[ ].*", b_col) | grepl(".*[ ]$", b_col)))
})

test_that("align – 'right' / 'center' are accepted (no decimal pad)", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  for (a in c("center", "right")) {
    out <- table_regression(fit, align = a)
    expect_equal(attr(out, "align"), a)
  }
})

test_that("print – align = 'center' propagates to align_center_cols", {
  skip_on_cran()
  # Exercises the data_col_idx branch in print.spicy_regression_table
  # when align is "center" (vs "decimal" / "right").
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit, align = "center")
  txt <- capture.output(print(out))
  expect_true(any(nzchar(txt)))
})


# ============================================================================
# Final-audit fixes: duplicate-name validation, outcome attr label,
# cluster name detection via NSE
# ============================================================================

test_that("duplicate names in `list(...)` error spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(M1 = m1, M1 = m2)),
    class = "spicy_invalid_input"
  )
})

test_that("duplicate values in `model_labels` error spicy_invalid_input", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(list(m1, m2), model_labels = c("Same", "Same")),
    class = "spicy_invalid_input"
  )
})

test_that("a typed name colliding with an auto-filled label is refused", {
  skip_on_cran()
  # The two guards above compare `model_labels` with itself and
  # `names(models)` with itself. Neither compares a typed name with the
  # "Model <position>" label the auto-fill writes into the unnamed
  # slots -- so `list("Model 2" = m1, m2)` used to render two models
  # under one spanner (or, when every label collapsed, under none).
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ hp, data = mt)
  m3 <- lm(mpg ~ drat, data = mt)

  # Total collision: 2 models, 1 label.
  expect_error(
    table_regression(list("Model 2" = m1, m2)),
    class = "spicy_invalid_input"
  )
  # Adjacent collision: models 1 and 2 of 3.
  expect_error(
    table_regression(list(m1, "Model 1" = m2, m3)),
    class = "spicy_invalid_input"
  )
  # Non-adjacent collision: models 1 and 3 of 3. This is the shape that
  # produced a non-contiguous column set in the typed view, which each
  # engine then rendered its own way.
  expect_error(
    table_regression(list(m1, m2, "Model 1" = m3)),
    class = "spicy_invalid_input"
  )

  # Partial naming without a collision keeps working -- the guard must
  # not cost the feature it protects.
  expect_equal(
    names(attr(table_regression(list("Step 1" = m1, m2)), "spanners")),
    c("Step 1", "Model 2")
  )
})

test_that("the collision message names the label and both positions", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ hp, data = mt)
  m3 <- lm(mpg ~ drat, data = mt)

  # The user typed only ONE of the two colliding labels, so the message
  # has to say where the other one came from.
  err <- expect_error(table_regression(list("Model 2" = m1, m2)))
  msg <- conditionMessage(err)
  expect_match(msg, "Model labels must be unique", fixed = TRUE)
  expect_match(msg, '"Model 2" repeats', fixed = TRUE)
  expect_match(msg, "the name of model 1", fixed = TRUE)
  expect_match(msg, "the default label of model 2", fixed = TRUE)
  expect_match(msg, "`model_labels`", fixed = TRUE)

  # Provenance follows the positions, it is not hardcoded in order.
  err2 <- expect_error(table_regression(list(m1, m2, "Model 1" = m3)))
  expect_match(
    conditionMessage(err2),
    "the default label of model 1 and the name of model 3",
    fixed = TRUE
  )
})

test_that("the collision is detected against the registry, not a literal", {
  skip_on_cran()
  # The auto-fill writes `spicy_fmt("label_model_name", i)`. Under a
  # localized registry the colliding string is a different one, and the
  # guard must still see it -- proof it compares resolved labels rather
  # than matching "Model %d" by hand.
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ hp, data = mt)
  base_str <- spicy_str
  local_mocked_bindings(
    spicy_str = function(key) {
      if (identical(key, "label_model_name")) "Modele %d" else base_str(key)
    }
  )
  expect_error(
    table_regression(list("Modele 2" = m1, m2)),
    class = "spicy_invalid_input"
  )
  # The column names keep the English default under every registry, so
  # the English literal collides there and is refused too, rather than
  # renamed "Model 2: B.2".
  expect_error(
    table_regression(list("Model 2" = m1, m2)),
    class = "spicy_invalid_input"
  )
  # A name that collides with neither sits beside the localized default.
  expect_equal(
    names(attr(table_regression(list("Step 1" = m1, m2)), "spanners")),
    c("Step 1", "Modele 2")
  )
})

test_that("the collision is refused before any model is extracted", {
  skip_on_cran()
  # Fail-fast: the refusal belongs with the other argument validation,
  # not after n expensive extractions.
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ hp, data = mt)
  calls <- 0L
  local_mocked_bindings(
    as_regression_frame.lm = function(fit, ...) {
      calls <<- calls + 1L
      stop("extraction must not be reached")
    }
  )
  # Control: without the collision the same mock IS reached, so the
  # counter is measuring the extraction loop and not a typo.
  expect_error(table_regression(list(m1, m2)), "must not be reached")
  expect_identical(calls, 1L)

  calls <- 0L
  expect_error(
    table_regression(list("Model 2" = m1, m2)),
    class = "spicy_invalid_input"
  )
  expect_identical(calls, 0L)
})

test_that("DV smart spanner uses the bare variable name (NOT attr('label'))", {
  skip_on_cran()
  # With distinct DVs and no explicit labels, the response variable
  # NAME is lifted into the spanner -- not `attr("label")`, which
  # can be a long phrase that would distort column widths. The
  # Outcome body row is suppressed (info is in the header).
  df <- data.frame(y = rnorm(50), x = rnorm(50))
  attr(df$y, "label") <- "Wellbeing score (0-100)" # NOT used
  fit_a <- lm(y ~ x, data = df)
  fit_b <- lm(x ~ y, data = df)

  out <- table_regression(list(fit_a, fit_b))
  # Positive control: explicit `outcome_labels` DO produce the row, so
  # this negative membership on a typed-out row label cannot go quiet
  # the day the label is renamed.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(fit_a, fit_b),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("y", "x"))
})

test_that("outcome auto-row identical-DV check uses variable name (not label)", {
  skip_on_cran()
  # If two fits share the same response variable (same column),
  # the row must still be hidden even if labels happen to differ.
  df <- data.frame(y = rnorm(50), x = rnorm(50))
  attr(df$y, "label") <- "Y"
  fit1 <- lm(y ~ x, data = df)
  fit2 <- lm(y ~ I(x^2), data = df)
  out <- table_regression(list(fit1, fit2))
  # Positive control, as elsewhere in this block: the row exists when
  # it is asked for.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(fit1, fit2),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
})

test_that("cluster_name – `df$col` extracted to 'col' for the footer", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  set.seed(1)
  df <- data.frame(
    y = rnorm(120),
    x = rnorm(120),
    region = factor(sample(letters[1:6], 120, replace = TRUE))
  )
  fit <- lm(y ~ x, data = df)
  out <- table_regression(fit, vcov = "CR2", cluster = df$region)
  expect_identical(
    attr(out, "note"),
    paste(
      "Note. Linear regression. Std. errors: cluster-robust (CR2), clusters by region.",
      "P-values and CIs: t distribution with cluster-robust Satterthwaite df.",
      nb("CI = confidence interval.")
    )
  )
  expect_no_match(attr(out, "note"), "cluster vector supplied")
})

test_that("cluster_name – bare symbol extracted as variable name", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  set.seed(2)
  df <- data.frame(
    y = rnorm(120),
    x = rnorm(120),
    region = factor(sample(letters[1:6], 120, replace = TRUE))
  )
  region_vec <- df$region
  fit <- lm(y ~ x, data = df)
  out <- table_regression(fit, vcov = "CR2", cluster = region_vec)
  expect_identical(
    attr(out, "note"),
    paste(
      "Note. Linear regression. Std. errors: cluster-robust (CR2), clusters by region_vec.",
      "P-values and CIs: t distribution with cluster-robust Satterthwaite df.",
      nb("CI = confidence interval.")
    )
  )
})

test_that("cluster_name – list(...) with named elements per model", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  set.seed(3)
  df <- data.frame(
    y = rnorm(120),
    x = rnorm(120),
    region = factor(sample(letters[1:6], 120, replace = TRUE)),
    clinic = factor(sample(LETTERS[1:5], 120, replace = TRUE))
  )
  m1 <- lm(y ~ x, data = df)
  m2 <- lm(y ~ x, data = df)
  out <- table_regression(
    list(m1, m2),
    vcov = list("CR2", "CR2"),
    cluster = list(df$region, df$clinic)
  )
  note <- attr(out, "note")
  # One sentence for the estimators of the models, the note being one
  # paragraph; the items hold a comma, so a semicolon parts them.
  expect_identical(
    note,
    paste0(
      "Note. Linear regression models. Std. errors: ",
      "Model 1: cluster-robust (CR2), clusters by region; ",
      "Model 2: cluster-robust (CR2), clusters by clinic. ",
      "P-values: t distribution with cluster-robust Satterthwaite df."
    )
  )
})

test_that("extract_arg_column_name – handles all recognized forms", {
  skip_on_cran()
  expect_equal(spicy:::extract_arg_column_name(quote(df$col)), "col")
  expect_equal(spicy:::extract_arg_column_name(quote(df[["col"]])), "col")
  expect_equal(spicy:::extract_arg_column_name(quote(mycluster)), "mycluster")
  expect_true(is.na(spicy:::extract_arg_column_name(quote(c(1, 2, 3)))))
  expect_true(is.na(spicy:::extract_arg_column_name(NULL)))
})


# ============================================================================
# Polish round 5 – outcome_labels (Q11b) and reference_style annotation (Q5)
# ============================================================================

test_that("outcome_labels – single model: a row for a label given only", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out_null <- table_regression(fit, outcome_labels = NULL)
  out_chr <- table_regression(fit, outcome_labels = "Custom")
  out_F <- table_regression(fit, outcome_labels = FALSE)
  # The title names the outcome: the default shows no row.
  expect_false("Outcome" %in% out_null$Variable)
  expect_true("Outcome" %in% out_chr$Variable)
  expect_false("Outcome" %in% out_F$Variable)
})

test_that("outcome_labels – multi-model identical DVs: NULL hides the row", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2))
  # Positive control: explicit labels put the row back.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(m1, m2),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
})

test_that("outcome_labels – multi-model differing DVs: NULL lifts DVs into spanner", {
  skip_on_cran()
  # When `outcome_labels = NULL` (default) and DVs differ, the
  # smart default moves the auto-detected DV names into the
  # multi-model spanner and suppresses the body Outcome row.
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(list(m_mpg, m_hp))
  # Positive control: explicit labels put the row back.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(m_mpg, m_hp),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("mpg", "hp"))
})

test_that("outcome_labels – explicit labels take precedence", {
  skip_on_cran()
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(
    list(m_mpg, m_hp),
    outcome_labels = c("Fuel economy", "Horsepower")
  )
  outcome_row <- out[out$Variable == "Outcome", , drop = FALSE]
  # Cells are decimal-align padded; pin the exact trimmed content.
  expect_identical(trimws(outcome_row[, "Model 1: B"]), "Fuel economy")
  expect_identical(trimws(outcome_row[, "Model 2: B"]), "Horsepower")
})

test_that("outcome_labels – FALSE suppresses the row even with differing DVs", {
  skip_on_cran()
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(list(m_mpg, m_hp), outcome_labels = FALSE)
  # Positive control: the same two fits WITH labels carry the row, so
  # `FALSE` is what suppresses it here.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(m_mpg, m_hp),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
})

test_that("reference_style = 'annotation' – factor header annotated [ref: <level>]", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, reference_style = "annotation")
  # Header now reads "cyl: [ref: 4]" (or whichever the ref level is)
  expect_true(any(grepl("^cyl: \\[ref: 4\\]$", out$Variable)))
  # And the orphan row "4 (ref.)" must NOT appear (it was dropped)
  expect_false(any(grepl("\\(ref\\.\\)", out$Variable)))
})

test_that("reference_style = 'row' (default) – no factor header annotation", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit) # default = "row"
  expect_true("cyl:" %in% out$Variable)
  expect_false(any(grepl("\\[ref: ", out$Variable)))
  expect_true(any(grepl("\\(ref\\.\\)", out$Variable)))
})

test_that("reference_style = 'annotation' – works with multiple factors", {
  skip_on_cran()
  mt2 <- mt
  mt2$gear <- factor(mt2$gear)
  fit <- lm(mpg ~ wt + cyl + gear, data = mt2)
  out <- table_regression(fit, reference_style = "annotation")
  expect_true(any(grepl("^cyl: \\[ref: 4\\]$", out$Variable)))
  expect_true(any(grepl("^gear: \\[ref: 3\\]$", out$Variable)))
})


# ============================================================================
# Polish round 6 – no-intercept formula edge case (y ~ 0 + x)
# ============================================================================

test_that("no-intercept formula – first level of factor is a real coef, no phantom ref row", {
  skip_on_cran()
  fit <- lm(mpg ~ 0 + wt + cyl, data = mt)
  out <- table_regression(fit)
  # No "(ref.)" suffix anywhere – all 3 cyl levels are fitted coefs
  expect_false(any(grepl("\\(ref\\.\\)", out$Variable)))
  # cyl4 / cyl6 / cyl8 all displayed (indented under "cyl:")
  expect_true(any(grepl("^  4$", out$Variable)))
  expect_true(any(grepl("^  6$", out$Variable)))
  expect_true(any(grepl("^  8$", out$Variable)))
  # No standalone "cyl4" row outside the factor group
  expect_false(any(grepl("^cyl4$", out$Variable)))
})

test_that("no-intercept formula – tidy returns all factor coefs", {
  skip_on_cran()
  fit <- lm(mpg ~ 0 + wt + cyl, data = mt)
  td <- broom::tidy(table_regression(fit))
  # Expect 4 B rows (wt, cyl4, cyl6, cyl8)
  b_rows <- td[td$estimate_type == "B", ]
  expect_equal(nrow(b_rows), 4L)
  expect_setequal(b_rows$term, c("wt", "cyl4", "cyl6", "cyl8"))
  # cyl4 estimate is real, NOT NA
  expect_true(is.finite(b_rows$estimate[b_rows$term == "cyl4"]))
  # No is_intercept = TRUE row
  expect_false(any(td$is_intercept))
})

test_that("no-intercept formula – alt syntax 'y ~ x - 1' is equivalent", {
  skip_on_cran()
  fit_a <- lm(mpg ~ 0 + wt, data = mt)
  fit_b <- lm(mpg ~ wt - 1, data = mt)
  out_a <- table_regression(fit_a)
  out_b <- table_regression(fit_b)
  expect_equal(out_a$B, out_b$B)
})

test_that("no-intercept formula – works with multi-model nested lookalike", {
  skip_on_cran()
  m_with_int <- lm(mpg ~ wt + cyl, data = mt)
  m_no_int <- lm(mpg ~ 0 + wt + cyl, data = mt)
  # Side-by-side display (NOT nested – these aren't nested in the
  # likelihood sense). Validate that the rendering does not crash.
  out <- table_regression(list(m_with_int, m_no_int))
  expect_s3_class(out, "spicy_regression_table")
  # Level 4 is M1's reference and an M2 coefficient: one row, the mark
  # in M1's estimate cell.
  expect_identical(sum(trimws(out$Variable) == "4"), 1L)
  expect_true("(ref.)" %in% trimws(out[["Model 1: B"]]))
})


# ============================================================================
# Snapshot tests – golden output for the most common rendering paths
# ============================================================================

# Snapshot helper: capture the printed output and normalize trailing
# whitespace + the trailing blank line. spicy_print_table() pads
# every cell to a fixed column width, so harmless changes in the
# longest cell propagate as cascade-y diffs in the snapshot. Trimming
# trailing whitespace per line keeps the snapshot stable as long as
# the SEMANTIC content (cells + alignment) is unchanged.
capture_norm <- function(out) {
  txt <- capture.output(print(out))
  txt <- sub("[ \t]+$", "", txt) # trim trailing whitespace
  paste(txt, collapse = "\n")
}

test_that("snapshot – single lm default rendering", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_snapshot(cat(capture_norm(out)))
})

test_that("snapshot – multi-model with nested = TRUE comparison footer", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2), nested = TRUE)
  expect_snapshot(cat(capture_norm(out)))
})

test_that("snapshot – standardized + stars + reference annotation", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    standardized = "refit",
    stars = TRUE,
    reference_style = "annotation"
  )
  expect_snapshot(cat(capture_norm(out)))
})


# ============================================================================
# Multi-model column spanners (model name above each model's sub-columns)
# ============================================================================

test_that("spanner – single model: no spanner attribute", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  expect_null(attr(out, "spanners"))
})

test_that("spanner – multi-model named list: names become spanner labels", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list("Step 1" = m1, "Step 2" = m2))
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("Step 1", "Step 2"))
  # Multi-model context-aware default drops CI: each model owns
  # 3 contiguous sub-columns (B / SE / p). Restore CI explicitly
  # via show_columns when needed.
  expect_equal(spans[["Step 1"]], 2:4)
  expect_equal(spans[["Step 2"]], 5:7)
})

test_that("spanner – multi-model unnamed + same DV: 'Model N' labels", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2))
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("Model 1", "Model 2"))
})

test_that("spanner – multi-model unnamed + distinct DVs: DV smart default", {
  skip_on_cran()
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(list(m_mpg, m_hp))
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("mpg", "hp"))
  # Outcome row is folded into the spanner -> not in the body.
  # Positive control: explicit labels unfold it again.
  expect_true(
    "Outcome" %in%
      table_regression(
        list(m_mpg, m_hp),
        outcome_labels = c("A", "B")
      )$Variable
  )
  expect_false("Outcome" %in% out$Variable)
})

test_that("spanner – explicit model_labels override DV smart default", {
  skip_on_cran()
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(list(m_mpg, m_hp), model_labels = c("Fuel", "Power"))
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("Fuel", "Power"))
})

test_that("spanner – explicit outcome_labels keep the row; spanner stays generic", {
  skip_on_cran()
  m_mpg <- lm(mpg ~ wt, data = mt)
  m_hp <- lm(hp ~ wt, data = mt)
  out <- table_regression(
    list(m_mpg, m_hp),
    outcome_labels = c("Fuel economy", "Horsepower")
  )
  spans <- attr(out, "spanners")
  expect_equal(names(spans), c("Model 1", "Model 2"))
  expect_true("Outcome" %in% out$Variable)
})

test_that("spanner – multi-model print strips 'Label: ' prefix from headers", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list("A" = m1, "B" = m2))
  txt <- capture.output(print(out))
  joined <- paste(txt, collapse = "\n")
  # The spanner row is a dedicated line containing ONLY the two
  # model labels, in order ("A" alone would match e.g. "Adj. R2").
  expect_true(any(grepl("^\\s+A\\s+B\\s*$", txt)))
  # The bare sub-column tokens are shown twice (one per model);
  # the "A: B" / "B: B" prefixed form must not appear in the header.
  expect_false(grepl("A: B", joined, fixed = TRUE))
})

test_that("spanner – .validate_spanners catches malformed input", {
  skip_on_cran()
  df <- data.frame(a = 1, b = 2, c = 3, d = 4)
  expect_error(
    spicy:::build_ascii_table(df, spanners = list(2:3)), # unnamed
    class = "spicy_invalid_input"
  )
  expect_error(
    spicy:::build_ascii_table(df, spanners = list(g = 5:6)), # out of range
    class = "spicy_invalid_input"
  )
  expect_error(
    spicy:::build_ascii_table(df, spanners = list(g = c(2, 4))), # non-contiguous
    class = "spicy_invalid_input"
  )
  expect_error(
    spicy:::build_ascii_table(df, spanners = list(a = 2:3, b = 3:4)), # overlapping
    class = "spicy_invalid_input"
  )
})

test_that("spanner – gt output applies tab_spanner + cols_label", {
  skip_on_cran()
  skip_if_not_installed("gt")
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  g <- table_regression(list("A" = m1, "B" = m2), output = "gt")
  html <- as.character(gt::as_raw_html(g))
  expect_match(html, ">A<") # spanner label present
  expect_match(html, ">B<")
  # Bare sub-column labels are used (cols_label stripped the prefix).
  # ">B<" matches both the spanner "B" and the bare-token "B"; ensure
  # the prefixed "A: B" form does NOT appear as a rendered label.
  expect_false(grepl(">A: B<", html, fixed = TRUE))
})

test_that("spanner – flextable output adds a header row with spanners", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  f <- table_regression(list("A" = m1, "B" = m2), output = "flextable")
  hdr <- f$header$dataset
  # Multi-model header layout (matches gt / tinytable convention):
  #   row 1: model spanner (A / B)
  #   row 2: per-col + CI spanner (B / 95% CI / p / ...) -- only when
  #          the table has a CI pair; the labels stay in the
  #          column-labels row otherwise
  #   row 3: column-labels row (Variable / LL / UL / ...)
  # These models default to B / SE / p, so the console prints two
  # header rows and so does the engine.
  expect_equal(nrow(hdr), 2L)
  expect_true(any(unlist(hdr[1, ]) == "A"))
  expect_true(any(unlist(hdr[1, ]) == "B"))
  f_ci <- table_regression(
    list("A" = m1, "B" = m2),
    show_columns = c("b", "ci", "p"),
    output = "flextable"
  )
  expect_equal(nrow(f_ci$header$dataset), 3L)
})

test_that("ordered factor – grouped under header, poly-order, auto footer note", {
  skip_on_cran()
  set.seed(1)
  df <- data.frame(
    y = rnorm(200),
    x = rnorm(200),
    edu = ordered(
      sample(c("Low", "Med", "High", "Top"), 200, replace = TRUE),
      levels = c("Low", "Med", "High", "Top")
    )
  )
  fit <- lm(y ~ x + edu, df)
  out <- table_regression(fit)
  vars <- trimws(out$Variable)
  expect_true("edu:" %in% vars)
  # Poly-order: .L < .Q < .C (alphabetical sort would yield .C first).
  l_pos <- which(vars == ".L")
  q_pos <- which(vars == ".Q")
  c_pos <- which(vars == ".C")
  expect_true(l_pos < q_pos)
  expect_true(q_pos < c_pos)
  # No reference row (poly contrasts have none).
  expect_false(any(grepl("(ref.)", vars, fixed = TRUE)))
  # Auto footer carries the compact publication-grade note +
  # suffix legend (no "R contr.poly" leak, no "linear trend" prose
  # -- that explanation lives in the once-per-session inform).
  note <- attr(out, "note")
  expect_match(
    note,
    nb(
      "Ordered factor edu: polynomial trends (.L = linear, .Q = quadratic, .C = cubic)."
    ),
    fixed = TRUE
  )
  expect_match(note, nb(".L = linear"), fixed = TRUE)
  expect_match(note, nb(".Q = quadratic"), fixed = TRUE)
})

test_that("ordered factor – fitting with factor(ordered = FALSE) restores treatment layout", {
  skip_on_cran()
  set.seed(1)
  df <- data.frame(
    y = rnorm(200),
    edu = ordered(
      sample(c("Low", "Med", "High"), 200, replace = TRUE),
      levels = c("Low", "Med", "High")
    )
  )
  df$edu_t <- factor(df$edu, ordered = FALSE)
  fit <- lm(y ~ edu_t, df)
  out <- table_regression(fit)
  vars <- trimws(out$Variable)
  expect_true("edu_t:" %in% vars)
  expect_true("Low (ref.)" %in% vars) # vars is trimws()'d above
  # No poly footer for this fit.
  note <- attr(out, "note")
  expect_false(grepl("polynomial trends", note))
})


test_that("default show_columns context-aware: single keeps CI, multi drops it", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out1 <- table_regression(m1)
  expect_true("95% CI" %in% names(out1))
  out2 <- table_regression(list(m1, m2))
  expect_false(any(grepl("95% CI", names(out2))))
  # Explicit user override restores CI even in multi-model.
  out3 <- table_regression(list(m1, m2), show_columns = c("b", "se", "ci", "p"))
  expect_true(all(c("Model 1: 95% CI", "Model 2: 95% CI") %in% names(out3)))
})


test_that("outcome_labels = NULL: a row under spicy's headers, none under the caller's", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(hp ~ wt, data = mt)
  m3 <- lm(mpg ~ wt + hp, data = mt)
  has_row <- function(x) "Outcome" %in% x$Variable
  # Every model labeled, in the list or by `model_labels`: the columns are
  # headed as typed, and no row, even when two models share an outcome.
  expect_false(has_row(table_regression(list("Step 1" = m1, "Step 2" = m2))))
  expect_false(has_row(table_regression(
    list(m1, m2),
    model_labels = c("Step 1", "Step 2")
  )))
  expect_false(has_row(table_regression(list(A = m1, B = m3, C = m2))))
  # A slot left unnamed is headed "Model k": the row names the outcomes.
  part <- table_regression(list("Step 1" = m1, m2))
  expect_true(has_row(part))
  cells <- trimws(unlist(part[part$Variable == "Outcome", -1L]))
  expect_true(all(c("mpg", "hp") %in% cells))
  # Outcomes that several unnamed models share: "Model k" headers, a row.
  expect_true(has_row(table_regression(list(m1, m3, m2))))
  # Unnamed models whose outcomes all differ: the outcomes head the
  # columns, and no row.
  expect_false(has_row(table_regression(list(m1, m2))))
  # Labels given force the row, and FALSE removes it.
  expect_true(has_row(table_regression(
    list("Step 1" = m1, "Step 2" = m2),
    outcome_labels = c("Fuel", "Power")
  )))
  expect_false(has_row(table_regression(
    list(m1, m3, m2),
    outcome_labels = FALSE
  )))
})

test_that("the console prints the Outcome row across the columns of a model", {
  skip_on_cran()
  withr::local_options(width = 200)
  models <- list(
    Wellbeing = lm(wellbeing_score ~ age + sex, data = sochealth),
    BMI = lm(bmi ~ age + sex, data = sochealth)
  )
  shown <- capture.output(print(table_regression(
    models,
    outcome_labels = c("wellbeing_score", "bmi")
  )))
  bare <- capture.output(print(table_regression(
    models,
    outcome_labels = FALSE
  )))
  # An outcome longer than the first column of its model widens nothing.
  at <- grep("^ Outcome ", shown)
  expect_length(at, 1L)
  expect_identical(shown[-at], bare)
  expect_match(shown[[at]], "wellbeing_score", fixed = TRUE)
  # A label longer than the columns of its model widens them, uncut.
  long <- capture.output(print(table_regression(
    models,
    outcome_labels = c("Well-being score (0 to 100)", "BMI")
  )))
  expect_match(long, "Well-being score (0 to 100)", fixed = TRUE, all = FALSE)
  # Two models of one outcome, unnamed: each names it.
  three <- capture.output(print(table_regression(
    unname(c(models, list(lm(bmi ~ age, data = sochealth))))
  )))
  row <- three[[grep("^ Outcome ", three)]]
  expect_length(gregexpr("bmi", row, fixed = TRUE)[[1L]], 2L)
})

test_that("tinytable and Word merge the Outcome row over each model", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  models <- list(
    Wellbeing = lm(wellbeing_score ~ age + sex, data = sochealth),
    BMI = lm(bmi ~ age + sex, data = sochealth)
  )
  outcomes <- c("wellbeing_score", "bmi")
  # Side by side, the columns of each model (B, SE, p); stacked, the
  # columns of the panel (B, SE, LL, UL, p). The row comes first in the
  # body of a table, second in a panel, under its label row.
  for (case in list(
    list(layout = "columns", rows = c(1L, 1L), cols = c(2L, 5L), n = 3L),
    list(layout = "stacked", rows = c(2L, 12L), cols = c(2L, 2L), n = 5L)
  )) {
    tt <- table_regression(
      models,
      outcome_labels = outcomes,
      layout = case$layout,
      output = "tinytable"
    )
    html <- tinytable::save_tt(tt, output = "html")
    for (k in 1:2) {
      expect_true(
        paste(case$rows[[k]], case$cols[[k]], case$n) %in% tt_html_spans(html)
      )
    }
    typst <- tinytable::save_tt(tt, output = "typst")
    expect_match(
      typst,
      sprintf("table.cell(colspan: %d)[wellbeing\\_score]", case$n),
      fixed = TRUE
    )
    p <- withr::local_tempfile(fileext = ".docx")
    table_regression(
      models,
      outcome_labels = outcomes,
      layout = case$layout,
      output = "word",
      word_path = p
    )
    dir <- withr::local_tempdir()
    utils::unzip(p, files = "word/document.xml", exdir = dir)
    xml <- paste(
      readLines(file.path(dir, "word/document.xml"), warn = FALSE),
      collapse = ""
    )
    rows <- regmatches(xml, gregexpr("<w:tr[ >].*?</w:tr>", xml))[[1L]]
    spans <- regmatches(
      rows[grepl(">Outcome<", rows, fixed = TRUE)],
      gregexpr("w:gridSpan w:val=\"[0-9]+\"", rows[grepl(">Outcome<", rows)])
    )
    expect_identical(
      unlist(spans),
      rep(sprintf("w:gridSpan w:val=\"%d\"", case$n), 2L)
    )
  }
})

test_that("Excel merges the Outcome row over each model, out of the widths", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  wb <- lm(wellbeing_score ~ age + sex, data = sochealth)
  bmi <- lm(bmi ~ age + sex, data = sochealth)
  models <- list(Wellbeing = wb, BMI = bmi)
  sheet <- function(build) {
    p <- withr::local_tempfile(fileext = ".xlsx")
    dir <- withr::local_tempdir()
    build(p)
    utils::unzip(p, files = "xl/worksheets/sheet1.xml", exdir = dir)
    xml <- paste(
      readLines(file.path(dir, "xl/worksheets/sheet1.xml"), warn = FALSE),
      collapse = ""
    )
    list(
      merges = regmatches(
        xml,
        gregexpr("(?<=<mergeCell ref=\")[^\"]+", xml, perl = TRUE)
      )[[1L]],
      cols = regmatches(xml, regexpr("<cols>.*</cols>", xml))
    )
  }
  reg <- function(...) {
    function(p) table_regression(..., output = "excel", excel_path = p)
  }
  outcomes <- c("wellbeing_score", "bmi")
  stack <- function(labels) {
    function(p) {
      table_stack(
        A = table_regression(wb, outcome_labels = labels[[1L]]),
        B = table_regression(bmi, outcome_labels = labels[[2L]]),
        output = "excel",
        excel_path = p
      )
    }
  }
  # The merged cells of the Outcome row, and the widths of the table
  # without the row: the label widens no column.
  for (case in list(
    list(
      reg(models, outcome_labels = outcomes),
      reg(models, outcome_labels = FALSE),
      c("B5:D5", "E5:G5")
    ),
    list(
      reg(models, layout = "stacked", outcome_labels = outcomes),
      reg(models, layout = "stacked", outcome_labels = FALSE),
      c("B6:F6", "B16:F16")
    ),
    list(stack(outcomes), stack(c(FALSE, FALSE)), c("B4:F4", "B14:F14")),
    list(reg(bmi, outcome_labels = "Body mass index"), reg(bmi), "B5:F5")
  )) {
    with <- sheet(case[[1L]])
    expect_true(all(case[[3L]] %in% with$merges))
    expect_identical(with$cols, sheet(case[[2L]])$cols)
  }
})

test_that("flextable and tinytable merge the Outcome row of a single model", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("tinytable")
  m <- lm(bmi ~ age + sex, data = sochealth)
  # Its five columns: B, SE, LL, UL, p.
  ft <- table_regression(m, outcome_labels = "BMI", output = "flextable")
  html <- withr::local_tempfile(fileext = ".html")
  flextable::save_as_html(ft, path = html)
  expect_match(
    paste(readLines(html, warn = FALSE), collapse = ""),
    "<td[^>]*colspan=\"5\"[^>]*>.*?BMI",
    perl = TRUE
  )
  tt <- table_regression(m, outcome_labels = "BMI", output = "tinytable")
  expect_true(
    "1 2 5" %in% tt_html_spans(tinytable::save_tt(tt, output = "html"))
  )
})

test_that("Excel widens the columns of a merged label wider than them", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  m1 <- lm(wellbeing_score ~ age + sex, data = sochealth)
  m2 <- lm(bmi ~ age + sex, data = sochealth)
  # The width of each column of the sheet, from its `<cols>` element.
  widths <- function(...) {
    p <- withr::local_tempfile(fileext = ".xlsx")
    dir <- withr::local_tempdir()
    table_regression(
      ...,
      show_columns = c("b", "p"),
      output = "excel",
      excel_path = p
    )
    utils::unzip(p, files = "xl/worksheets/sheet1.xml", exdir = dir)
    xml <- paste(
      readLines(file.path(dir, "xl/worksheets/sheet1.xml"), warn = FALSE),
      collapse = ""
    )
    cols <- regmatches(xml, gregexpr("<col [^>]*>", xml))[[1L]]
    at <- function(a) {
      as.numeric(sub(sprintf('.* %s="([^"]+)".*', a), "\\1", cols))
    }
    rep(at("width"), at("max") - at("min") + 1)
  }
  long <- "WHO-5 wellbeing index (0-100)"
  base <- widths(list(m1, m2), outcome_labels = FALSE)
  # A model name and an Outcome label of 29 characters over B and C: the
  # two columns widen by equal parts, just enough to hold it; the others
  # keep their width.
  for (w in list(
    widths(
      stats::setNames(list(m1, m2), c(long, "BMI")),
      outcome_labels = FALSE
    ),
    widths(list(m1, m2), outcome_labels = c(long, "BMI"))
  )) {
    expect_equal(w[[2L]], w[[3L]])
    expect_equal(
      sum(w[2:3]) - sum(base[2:3]),
      nchar(long) + 2 - 2 * 8.43,
      tolerance = 0.01
    )
    expect_identical(w[-(2:3)], base[-(2:3)])
  }
  # A label that fits changes nothing.
  expect_identical(
    widths(list(Wellbeing = m1, BMI = m2), outcome_labels = c("WHO-5", "BMI")),
    widths(list(Wellbeing = m1, BMI = m2), outcome_labels = FALSE)
  )
})

test_that("outcome_labels gives a single model its Outcome row", {
  skip_on_cran()
  withr::local_options(width = 200)
  m <- lm(bmi ~ age + sex, data = sochealth)
  x <- table_regression(m, outcome_labels = "Body mass index")
  s <- as_structured(x)
  expect_identical(s$body$.row_role[[1L]], "outcome")
  expect_identical(unname(s$outcome_labels_by_col), "Body mass index")
  # The console prints it across the columns, which it widens not.
  shown <- capture.output(print(x))
  at <- grep("^ Outcome ", shown)
  expect_length(at, 1L)
  expect_identical(shown[-at], capture.output(print(table_regression(m))))
  expect_match(shown[[at]], "Body mass index", fixed = TRUE)
  expect_false(
    "Outcome" %in% table_regression(m, outcome_labels = FALSE)$Variable
  )
})

test_that("the rich outputs keep the Outcome row out of the decimal alignment", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("tinytable")
  models <- list(
    Wellbeing = lm(wellbeing_score ~ age + sex, data = sochealth),
    BMI = lm(bmi ~ age + sex, data = sochealth)
  )
  labs <- c("Well-being (0-100)", "Body mass index")
  bodies <- function(outcome_labels) {
    list(
      flextable = table_regression(
        models,
        outcome_labels = outcome_labels,
        output = "flextable"
      )$body$dataset,
      tinytable = table_regression(
        models,
        outcome_labels = outcome_labels,
        output = "tinytable"
      )@data
    )
  }
  shown <- bodies(labs)
  bare <- bodies(FALSE)
  for (engine in names(shown)) {
    b <- as.data.frame(shown[[engine]])
    ref <- as.data.frame(bare[[engine]])
    # The labels arrive as typed, spaces included.
    expect_identical(b[[2L]][[1L]], labs[[1L]])
    expect_identical(b[[5L]][[1L]], labs[[2L]])
    # The numbers keep the padding of the same table without the row.
    expect_identical(b[-1L, ], ref, ignore_attr = TRUE)
  }
})


test_that("spanner – tinytable output uses group_tt for column groups", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  tt <- table_regression(list("A" = m1, "B" = m2), output = "tinytable")
  # tinytable renders the spanner row inside the printed markdown.
  txt <- capture.output(print(tt, output = "markdown"))
  joined <- paste(txt, collapse = "\n")
  # The spanner labels appear above the sub-column headers.
  expect_match(joined, "| A ", fixed = TRUE)
  expect_match(joined, "| B ", fixed = TRUE)
})


test_that("reference row always FIRST in its factor group regardless of group_factor_levels", {
  skip_on_cran()
  # Reference-row position must be deterministic across the
  # group_factor_levels toggle. Pre-fix, FALSE put the ref AFTER
  # the active dummies (because build_reference_rows appends them
  # at the end of coef order and group_factor_terms was gated on
  # TRUE). Now we always reorder so the ref is first in its group.
  df <- data.frame(
    y = rnorm(200),
    age = rnorm(200),
    sex = factor(
      sample(c("Female", "Male"), 200, replace = TRUE),
      levels = c("Female", "Male")
    )
  )
  fit <- lm(y ~ age + sex, df)

  out_t <- table_regression(fit, factor_layout = "grouped")
  vars_t <- out_t$Variable
  ref_t <- which(vars_t == "  Female (ref.)")
  male_t <- which(vars_t == "  Male")
  expect_true(ref_t < male_t)

  out_f <- table_regression(fit, factor_layout = "flat")
  vars_f <- out_f$Variable
  ref_f <- which(vars_f == "sexFemale (ref.)")
  male_f <- which(vars_f == "sexMale")
  expect_true(ref_f < male_f)
})


# ============================================================================
# reference_style = "annotation" / "footer" / "none" + factor_layout enum
# ============================================================================

test_that("reference_style = \"annotation\" + factor_layout = \"flat\" inlines [vs <ref>] on 1st dummy only", {
  skip_on_cran()
  df <- data.frame(
    y = rnorm(200),
    sex = factor(
      sample(c("Female", "Male"), 200, replace = TRUE),
      levels = c("Female", "Male")
    ),
    edu = factor(
      sample(c("Lower", "Upper", "Tertiary"), 200, replace = TRUE),
      levels = c("Lower", "Upper", "Tertiary")
    )
  )
  fit <- lm(y ~ sex + edu, df)
  out <- table_regression(
    fit,
    reference_style = "annotation",
    factor_layout = "flat"
  )
  vars <- out$Variable
  # 2-level factor: the single non-ref dummy carries [vs Female]
  expect_true("sexMale [vs Female]" %in% vars)
  # 3-level factor: FIRST non-ref dummy carries [vs Lower]; second does not
  edu_rows <- grep("^edu", vars, value = TRUE)
  with_marker <- grep("[vs Lower]", edu_rows, fixed = TRUE, value = TRUE)
  expect_identical(with_marker, "eduUpper [vs Lower]") # exactly one, on 1st dummy
  # Reference rows themselves are NOT in the body in annotation mode
  expect_false(any(grepl("Lower (ref.)", vars, fixed = TRUE)))
})

test_that("reference_style = \"footer\" adds a single 'Reference categories: ...' line", {
  skip_on_cran()
  df <- data.frame(
    y = rnorm(200),
    sex = factor(
      sample(c("Female", "Male"), 200, replace = TRUE),
      levels = c("Female", "Male")
    ),
    edu = factor(
      sample(c("Lower", "Upper", "Tertiary"), 200, replace = TRUE),
      levels = c("Lower", "Upper", "Tertiary")
    )
  )
  fit <- lm(y ~ sex + edu, df)
  out <- table_regression(fit, reference_style = "footer")
  vars <- out$Variable
  expect_true("  Male" %in% vars) # the rows are read
  # Ref rows dropped from body; no inline annotation
  expect_false(any(grepl("(ref.)", vars, fixed = TRUE)))
  expect_false(any(grepl("[vs ", vars, fixed = TRUE)))
  # Footer line lists both factor references
  note <- attr(out, "note")
  expect_match(
    note,
    nb("Reference categories: sex = Female; edu = Lower."),
    fixed = TRUE
  )
  expect_match(note, nb("sex = Female"))
  expect_match(note, nb("edu = Lower"))
})

test_that("reference_style = \"none\" shows no reference info anywhere", {
  skip_on_cran()
  df <- data.frame(
    y = rnorm(200),
    sex = factor(
      sample(c("Female", "Male"), 200, replace = TRUE),
      levels = c("Female", "Male")
    )
  )
  fit <- lm(y ~ sex, df)
  # Suppress the spicy_inform emitted on flat+none; we test that
  # separately below.
  withCallingHandlers(
    out <- table_regression(
      fit,
      reference_style = "none",
      factor_layout = "flat"
    ),
    spicy_info = function(c) invokeRestart("muffleMessage")
  )
  vars <- out$Variable
  expect_true("sexMale" %in% vars) # the rows are read
  expect_false(any(grepl("(ref.)", vars, fixed = TRUE)))
  expect_false(any(grepl("[vs ", vars, fixed = TRUE)))
  # Footer carries the regression-type / vcov declaration but
  # nothing about references.
  expect_no_match(attr(out, "note"), "Reference categories")
})

test_that("reference_style = \"none\" + factor_layout = \"flat\" emits spicy_inform once", {
  skip_on_cran()
  df <- data.frame(
    y = rnorm(100),
    sex = factor(sample(c("Female", "Male"), 100, replace = TRUE))
  )
  fit <- lm(y ~ sex, df)
  cnd <- NULL
  withCallingHandlers(
    table_regression(fit, reference_style = "none", factor_layout = "flat"),
    spicy_info = function(c) {
      cnd <<- c
      invokeRestart("muffleMessage")
    }
  )
  expect_s3_class(cnd, "spicy_silent_reference")
  expect_s3_class(cnd, "spicy_info")
  # Pin both full sentences (the second line's leading info glyph is
  # non-ASCII, so match starts after it).
  expect_match(
    conditionMessage(cnd),
    "`reference_style = \"none\"` with `factor_layout = \"flat\"`: reference levels are not displayed anywhere.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(cnd),
    "State the reference convention in the surrounding text or table caption.",
    fixed = TRUE
  )
})

test_that("reference_style = \"none\" + factor_layout = \"grouped\" does NOT emit the info", {
  skip_on_cran()
  # Grouped still shows the `education:` header, so the silent-loss
  # warning is unnecessary -- only the FLAT case loses all visual
  # trace of the factor's existence beyond per-level dummies.
  df <- data.frame(
    y = rnorm(100),
    sex = factor(sample(c("Female", "Male"), 100, replace = TRUE))
  )
  fit <- lm(y ~ sex, df)
  cnd <- NULL
  withCallingHandlers(
    table_regression(fit, reference_style = "none", factor_layout = "grouped"),
    spicy_info = function(c) {
      cnd <<- c
      invokeRestart("muffleMessage")
    }
  )
  expect_null(cnd)
})

test_that("reference_style = \"none\" with NO factors: no spicy_inform (nothing to lose)", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mt)
  cnd <- NULL
  withCallingHandlers(
    table_regression(fit, reference_style = "none", factor_layout = "flat"),
    spicy_info = function(c) {
      cnd <<- c
      invokeRestart("muffleMessage")
    }
  )
  expect_null(cnd)
})

test_that("factor_layout = \"flat\" produces concatenated <var><level> labels", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, factor_layout = "flat")
  vars <- out$Variable
  # No "cyl:" factor header in flat mode
  expect_false("cyl:" %in% vars)
  # Each level row uses the concatenated `<var><level>` form
  expect_true(any(grepl("^cyl6$", vars)))
  expect_true(any(grepl("^cyl8$", vars)))
})

test_that("factor_layout = \"grouped\" (default) inserts factor header + indents", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit) # default grouped
  vars <- out$Variable
  expect_true("cyl:" %in% vars)
  expect_true(any(grepl("^  6$", vars)))
  expect_true(any(grepl("^  8$", vars)))
})


# ============================================================================
# Phase 3 matrix – rd-core: documented promises of table_regression()
# ============================================================================

test_that("show_columns – group tokens expand to their documented fixed vectors", {
  skip_on_cran()
  # rd-core:show-columns-group-token-expansions
  expected <- list(
    all_b = c("b", "se", "ci", "p"),
    all_b_compact = c("b", "se", "p"),
    all_b_full = c("b", "se", "ci", "t", "p"),
    all_beta = c("b", "beta", "se", "ci", "p"),
    all_ame = c("ame", "ame_se", "ame_ci", "ame_p"),
    all_ame_compact = c("ame", "ame_p"),
    all_f2 = c("partial_f2", "partial_f2_ci"),
    all_eta2 = c("partial_eta2", "partial_eta2_ci"),
    all_omega2 = c("partial_omega2", "partial_omega2_ci")
  )
  expect_identical(spicy:::.show_columns_groups, expected)
  for (g in names(expected)) {
    expect_identical(spicy:::expand_show_columns(g), expected[[g]])
  }
})

test_that("show_columns – each preset table equals its atomic-token table", {
  skip_on_cran()
  # rd-core:show-columns-group-token-expansions (end-to-end column sets)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  pairs <- list(
    list(preset = "all_b_full", atoms = c("b", "se", "ci", "t", "p")),
    list(preset = "all_f2", atoms = c("partial_f2", "partial_f2_ci")),
    list(preset = "all_eta2", atoms = c("partial_eta2", "partial_eta2_ci")),
    list(
      preset = "all_omega2",
      atoms = c("partial_omega2", "partial_omega2_ci")
    )
  )
  for (p in pairs) {
    o1 <- table_regression(fit, show_columns = p$preset)
    o2 <- table_regression(fit, show_columns = p$atoms)
    expect_identical(names(o1), names(o2))
    expect_identical(
      as.data.frame(o1, stringsAsFactors = FALSE),
      as.data.frame(o2, stringsAsFactors = FALSE)
    )
  }
  # all_beta requires a standardization method
  o1 <- table_regression(fit, show_columns = "all_beta", standardized = "refit")
  o2 <- table_regression(
    fit,
    show_columns = c("b", "beta", "se", "ci", "p"),
    standardized = "refit"
  )
  expect_identical(names(o1), names(o2))
})

test_that("show_columns – AME presets equal their atomic-token tables", {
  skip_on_cran()
  # rd-core:show-columns-group-token-expansions (all_ame / all_ame_compact)
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt + cyl, data = mt)
  for (p in list(
    list(preset = "all_ame", atoms = c("ame", "ame_se", "ame_ci", "ame_p")),
    list(preset = "all_ame_compact", atoms = c("ame", "ame_p"))
  )) {
    o1 <- table_regression(fit, show_columns = p$preset)
    o2 <- table_regression(fit, show_columns = p$atoms)
    expect_identical(names(o1), names(o2))
  }
})

test_that("show_columns – token order controls displayed column order", {
  skip_on_cran()
  # rd-core:show-columns-dedup-order
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, show_columns = c("p", "b"))
  expect_identical(names(out), c("Variable", "p", "B"))
  # Duplicate after group expansion is deduplicated to a single column.
  out2 <- table_regression(fit, show_columns = c("all_b", "se"))
  expect_identical(sum(names(out2) == "SE"), 1L)
})

test_that("show_columns – beta is auto-injected directly after b", {
  skip_on_cran()
  # rd-core:show-columns-beta-autoinject
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    standardized = "refit",
    show_columns = c("b", "p")
  )
  expect_identical(names(out), c("Variable", "B", "β", "p"))
})

test_that("show_columns – 'p' carries the B p-values, never the AME ones", {
  skip_on_cran()
  # rd-core:show-columns-p-is-b-p
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, show_columns = c("b", "ame", "p", "ame_p"))
  s <- as_structured(out)
  toks <- vapply(s$col_meta, function(m) m$token, character(1))
  p_col <- names(toks)[toks == "p"]
  amep_col <- names(toks)[toks == "ame_p"]
  expect_length(p_col, 1L)
  expect_length(amep_col, 1L)
  oracle <- summary(fit)$coefficients[, 4]
  rows <- match(c("(Intercept)", "wt"), s$body$Variable)
  expect_equal(
    s$body[[p_col]][rows],
    unname(oracle[c("(Intercept)", "wt")]),
    tolerance = 1e-12
  )
  # The AME p of the intercept row is NA (no AME for the intercept),
  # while the B p is not – the two columns are distinct quantities.
  expect_true(is.na(s$body[[amep_col]][rows[1]]))
  expect_false(isTRUE(all.equal(
    s$body[[p_col]][rows[2]],
    s$body[[amep_col]][rows[2]],
    tolerance = 1e-12
  )))
})

test_that("show_columns – an AME column shown without 'ame' names the AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("openxlsx2")
  fit <- lm(mpg ~ wt + hp, data = mt)
  sc <- c("b", "p", "ame_p", "se", "ame_se", "ci", "ame_ci", "df", "ame_df")
  hdr <- function() {
    console <- capture.output(print(table_regression(fit, show_columns = sc)))
    tt <- table_regression(fit, show_columns = sc, output = "tinytable")
    path <- withr::local_tempfile(fileext = ".xlsx")
    table_regression(
      fit,
      show_columns = sc,
      output = "excel",
      excel_path = path
    )
    xl <- openxlsx2::read_xlsx(path, col_names = FALSE)
    list(
      # A wide table prints in several blocks, each with its header.
      console = paste(console[grepl("^ Variable", console)], collapse = "\n"),
      rich = paste(capture.output(print(tt, "markdown")), collapse = "\n"),
      excel = unlist(xl[3L, ])
    )
  }
  en <- hdr()
  for (h in c("AME p", "AME SE", "AME 95% CI", "AME df")) {
    expect_match(en$console, h, fixed = TRUE)
    expect_match(en$rich, h, fixed = TRUE)
    expect_true(h %in% en$excel)
  }
  # The AME the headers name is defined in the note.
  expect_match(
    attr(table_regression(fit, show_columns = c("b", "ame_p")), "note"),
    nb("AME = average marginal effect"),
    fixed = TRUE
  )
  # The column keys stay the bare ones: a call that read them still does.
  expect_identical(
    names(table_regression(fit, show_columns = sc, output = "data.frame"))[
      -(1:4)
    ],
    c(
      "B",
      "p",
      "p.2",
      "SE",
      "SE.2",
      "95% CI LL",
      "95% CI UL",
      "95% CI.2 LL",
      "95% CI.2 UL",
      "df",
      "df.2"
    )
  )
  # Beside the 'ame' column, the headers stay bare.
  both <- capture.output(print(
    table_regression(fit, show_columns = c("b", "p", "ame", "ame_p"))
  ))
  expect_false(any(grepl("AME p", both, fixed = TRUE)))
  withr::local_options(spicy.language = "fr")
  fr <- hdr()
  ic <- spicy_fmt(
    "header_ci_spanner",
    "95",
    spicy_str("header_ci_label_confidence")
  )
  for (h in c("AME p", "AME ES", paste("AME", ic), "AME ddl")) {
    expect_match(fr$console, h, fixed = TRUE)
    expect_match(fr$rich, h, fixed = TRUE)
    expect_true(h %in% fr$excel)
  }
})

test_that("show_columns – every base atomic token adds exactly one column", {
  skip_on_cran()
  # rd-core:show-columns-atomic-tokens (incl. the never-tested bare 't')
  fit <- lm(mpg ~ wt + cyl, data = mt)
  headers <- c(b = "B", se = "SE", ci = "95% CI", t = "t", p = "p")
  for (tok in names(headers)) {
    out <- table_regression(fit, show_columns = tok)
    expect_identical(names(out), c("Variable", headers[[tok]]))
  }
  # t values match the summary() oracle
  out_t <- table_regression(fit, show_columns = c("b", "t"))
  s <- as_structured(out_t)
  rows <- match(c("(Intercept)", "wt"), s$body$Variable)
  expect_equal(
    s$body$t[rows],
    unname(summary(fit)$coefficients[c("(Intercept)", "wt"), 3]),
    tolerance = 1e-10
  )
})

test_that("boot_n – formals default is 1000L; degenerate values rejected", {
  skip_on_cran()
  # rd-core:boot-n-default
  expect_identical(formals(table_regression)$boot_n, 1000L)
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, vcov = "bootstrap", boot_n = 0),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "bootstrap", boot_n = c(10, 20)),
    class = "spicy_invalid_input"
  )
})

test_that("ci_method = 'profile' with lm raises spicy_invalid_input", {
  skip_on_cran()
  # rd-core:ci-method-profile-lm-refused
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, ci_method = "profile"),
    class = "spicy_invalid_input"
  )
})

test_that("raw formula input is refused – fit-only API", {
  skip_on_cran()
  # rd-core:models-fit-only-api
  expect_error(table_regression(mpg ~ wt), class = "spicy_unsupported")
})

test_that("ci_level moves B, beta, AME and partial CI bounds together", {
  skip_on_cran()
  # rd-core:ci-level-default-scope
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  fit <- lm(mpg ~ wt + cyl, data = mt)
  cols <- c("b", "ci", "ame", "ame_ci", "partial_eta2", "partial_eta2_ci")
  o90 <- table_regression(
    fit,
    ci_level = 0.90,
    standardized = "refit",
    show_columns = cols
  )
  o95 <- table_regression(
    fit,
    ci_level = 0.95,
    standardized = "refit",
    show_columns = cols
  )
  expect_true("90% CI" %in% names(o90))
  s90 <- as_structured(o90)
  s95 <- as_structured(o95)
  wt90 <- s90$body[s90$body$Variable == "wt", ]
  wt95 <- s95$body[s95$body$Variable == "wt", ]
  # B CI matches the confint() oracle at each level
  expect_equal(
    unname(unlist(wt90[, c("90% CI: LL", "90% CI: UL")])),
    unname(confint(fit, level = 0.90)["wt", ]),
    tolerance = 1e-10
  )
  expect_equal(
    unname(unlist(wt95[, c("95% CI: LL", "95% CI: UL")])),
    unname(confint(fit, level = 0.95)["wt", ]),
    tolerance = 1e-10
  )
  # AME + partial eta2 CI bounds move with the level too
  ame_ll90 <- wt90[[grep("CI\\.2: LL$", names(s90$body), value = TRUE)]]
  ame_ll95 <- wt95[[grep("CI\\.2: LL$", names(s95$body), value = TRUE)]]
  expect_gt(ame_ll90, ame_ll95)
  eta_ll90 <- wt90[["η² 90% CI: LL"]]
  eta_ll95 <- wt95[["η² 95% CI: LL"]]
  expect_gt(eta_ll90, eta_ll95)
  # beta CI (carried by tidy) narrows at 90%
  td90 <- broom::tidy(o90)
  td95 <- broom::tidy(o95)
  b90 <- td90[td90$estimate_type == "beta" & td90$term == "wt", ]
  b95 <- td95[td95$estimate_type == "beta" & td95$term == "wt", ]
  expect_gt(b90$conf.low, b95$conf.low)
  expect_lt(b90$conf.high, b95$conf.high)
})

test_that("'n' column is refused for a plain multivariable fit", {
  skip_on_cran()
  # rd-core:show-columns-n-uv-populated (no per-row N data -> refused,
  # as `df` is when it has nothing to show)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  err <- expect_error(
    table_regression(fit, show_columns = c("b", "n")),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`table_regression_uv()`", fixed = TRUE)
  expect_match(conditionMessage(err), "`\"nobs\"`", fixed = TRUE)
  gfit <- glm(am ~ wt, data = mt, family = binomial)
  expect_error(
    table_regression(gfit, show_columns = c("n", "b", "p")),
    class = "spicy_invalid_input"
  )
  # The stacked layout runs the same check over its panels.
  expect_error(
    table_regression(
      list(fit, gfit),
      layout = "stacked",
      show_columns = c("b", "n")
    ),
    class = "spicy_invalid_input"
  )
  # A screen keeps its n column.
  uv <- table_regression_uv(
    mt,
    outcome = mpg,
    predictors = c(wt, cyl),
    method = "lm"
  )
  expect_true("Univariable: n" %in% names(as_structured(uv)$body))
})

test_that("partial_f2 / partial_eta2 / partial_omega2 are refused for glm", {
  skip_on_cran()
  # rd-core:show-columns-partial-lm-only
  gfit <- glm(am ~ mpg + cyl, data = mt, family = binomial)
  for (tok in c("partial_f2", "partial_eta2", "partial_omega2")) {
    expect_error(
      table_regression(gfit, show_columns = c("b", tok)),
      class = "spicy_invalid_input"
    )
  }
})

test_that("r2 / adj_r2 – lm oracle values; lm-only tokens refused on all-glm", {
  skip_on_cran()
  # rd-core:fit-stats-r2-lm-only
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, show_fit_stats = c("r2", "adj_r2"))
  s <- as_structured(out)
  b <- s$body
  expect_equal(
    b$B[b$Variable == "R²"],
    summary(fit)$r.squared,
    tolerance = 1e-10
  )
  expect_equal(
    b$B[b$Variable == "Adj. R²"],
    summary(fit)$adj.r.squared,
    tolerance = 1e-10
  )
  gfit <- glm(am ~ mpg, data = mt, family = binomial)
  for (tok in c("r2", "adj_r2", "omega2")) {
    expect_error(
      table_regression(gfit, show_fit_stats = c("nobs", tok)),
      class = "spicy_invalid_input"
    )
  }
})

test_that("change tokens render under nested = TRUE and are refused without it", {
  skip_on_cran()
  # rd-core:fit-stats-change-tokens-nested-only
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  o_nested <- table_regression(
    list(m1, m2),
    nested = TRUE,
    show_fit_stats = c("r2", "r2_change")
  )
  vars_nested <- trimws(o_nested$Variable)
  expect_true("ΔR²" %in% vars_nested)
  # Same request without nested = TRUE: the change token is refused.
  expect_error(
    table_regression(list(m1, m2), show_fit_stats = c("r2", "r2_change")),
    "needs `nested = TRUE` and at least two models",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("digits controls B/SE/CI/t decimals; p and AIC are untouched", {
  skip_on_cran()
  # rd-core:digits-scope-default
  fit <- lm(mpg ~ wt + cyl, data = mt)
  o3 <- table_regression(
    fit,
    digits = 3L,
    show_columns = c("b", "se", "ci", "t", "p"),
    show_fit_stats = c("aic")
  )
  # The printed table: its columns are the displayed cells.
  d3 <- structure(o3, class = "data.frame")
  wt_row <- d3[trimws(d3$Variable) == "wt", ]
  expect_match(trimws(wt_row$B), "^-?[0-9]+\\.[0-9]{3}$")
  expect_match(trimws(wt_row$SE), "^[0-9]+\\.[0-9]{3}$")
  expect_match(trimws(wt_row$t), "^-?[0-9]+\\.[0-9]{3}$")
  expect_match(
    trimws(wt_row$`95% CI`),
    "^\\[-?[0-9]+\\.[0-9]{3}, *-?[0-9]+\\.[0-9]{3}\\]$"
  )
  # p keeps p_digits (3 by default), AIC keeps ic_digits (1)
  expect_identical(trimws(wt_row$p), "<.001")
  aic_cell <- trimws(d3$B[trimws(d3$Variable) == "AIC"])
  expect_match(aic_cell, "^[0-9]+\\.[0-9]$")
})

test_that("p_digits formats rendered p cells APA-strict at any width", {
  skip_on_cran()
  # rd-core:p-digits-apa
  fit <- lm(mpg ~ wt + cyl, data = mt)
  # The printed tables: their columns are the displayed cells.
  d3 <- table_regression(fit)
  d4 <- table_regression(fit, p_digits = 4L)
  keep <- c("(Intercept)", "wt", "6", "8")
  p3 <- trimws(d3$p[trimws(d3$Variable) %in% keep])
  p4 <- trimws(d4$p[trimws(d4$Variable) %in% keep])
  # p_digits = 3 (default): wt is 2.13e-4 -> below threshold
  expect_identical(p3, c("<.001", "<.001", ".005", "<.001"))
  # p_digits = 4: threshold scales to <.0001, wt becomes .0002
  expect_identical(p4, c("<.0001", ".0002", ".0047", ".0010"))
  # APA: no leading zero anywhere
  expect_false(any(startsWith(c(p3, p4), "0.")))
})

test_that("fit_digits controls R² decimals while AIC keeps ic_digits", {
  skip_on_cran()
  # rd-core:fit-digits
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    show_fit_stats = c("r2", "aic"),
    fit_digits = 4L
  )
  # The printed table: its columns are the displayed cells.
  r2_cell <- trimws(out$B[trimws(out$Variable) == "R²"])
  aic_cell <- trimws(out$B[trimws(out$Variable) == "AIC"])
  expect_identical(
    r2_cell,
    format(round(summary(fit)$r.squared, 4), nsmall = 4)
  )
  expect_match(aic_cell, "^[0-9]+\\.[0-9]$")
  # default fit_digits = 2L
  expect_identical(formals(table_regression)$fit_digits, 2L)
  d2 <- table_regression(fit, show_fit_stats = "r2")
  expect_match(trimws(d2$B[trimws(d2$Variable) == "R²"]), "^0\\.[0-9]{2}$")
})

test_that("effect_size_digits scopes partial_f2 only (B keeps digits)", {
  skip_on_cran()
  # rd-core:effect-size-digits
  fit <- lm(mpg ~ wt + cyl, data = mt)
  expect_identical(formals(table_regression)$effect_size_digits, 2L)
  o2 <- table_regression(fit, show_columns = c("b", "partial_f2"))
  # The printed tables: their columns are the displayed cells.
  d2 <- structure(o2, class = "data.frame")
  wt2 <- d2[trimws(d2$Variable) == "wt", ]
  expect_match(trimws(wt2$`f²`), "^[0-9]+\\.[0-9]{2}$")
  o3 <- table_regression(
    fit,
    show_columns = c("b", "partial_f2"),
    effect_size_digits = 3L
  )
  d3 <- structure(o3, class = "data.frame")
  wt3 <- d3[trimws(d3$Variable) == "wt", ]
  expect_match(trimws(wt3$`f²`), "^[0-9]+\\.[0-9]{3}$")
  # B keeps the default 2-decimal `digits`
  expect_match(trimws(wt3$B), "^-?[0-9]+\\.[0-9]{2}$")
})

test_that("default output – documented class vector and rendering attributes", {
  skip_on_cran()
  # rd-core:return-class-attributes
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_identical(
    class(out),
    c("spicy_regression_table", "spicy_table", "data.frame")
  )
  expect_type(attr(out, "title"), "character")
  expect_type(attr(out, "note"), "character")
  expect_identical(attr(out, "align"), "decimal")
  expect_identical(attr(out, "padding"), 0L)
})

test_that("provenance attributes outcome / model_ids are carried", {
  skip_on_cran()
  # rd-core:return-class-attributes (provenance half)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_identical(attr(out, "outcome"), "mpg")
  expect_identical(attr(out, "model_ids"), "M1")
  # Multi-model: one id and one outcome per model, in table order.
  fit2 <- lm(hp ~ wt, data = mt)
  out2 <- table_regression(list(A = fit, B = fit2))
  expect_identical(attr(out2, "model_ids"), c("A", "B"))
  expect_identical(attr(out2, "outcome"), c("mpg", "hp"))
  # The attributes agree with the per-row provenance in spicy_long.
  long <- attr(out2, "spicy_long")
  expect_identical(attr(out2, "model_ids"), unique(long$model_id))
})

test_that("title and note attributes are post-processable before printing", {
  skip_on_cran()
  # rd-core:i18n-attrs-postprocessable
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_type(attr(out, "title"), "character")
  expect_type(attr(out, "note"), "character")
  attr(out, "title") <- "Titre personnalise"
  attr(out, "note") <- "Note. Remarque personnalisee."
  lines <- capture.output(print(out))
  expect_identical(lines[1], "Titre personnalise")
  expect_true("Note. Remarque personnalisee." %in% lines)
})

test_that("factor_layout grouped applies to character predictors", {
  skip_on_cran()
  # rd-core:factor-layout-scope (character half)
  df <- mtcars
  df$gear_chr <- as.character(df$gear)
  fit <- lm(mpg ~ wt + gear_chr, data = df)
  out <- table_regression(fit)
  vars <- out$Variable
  expect_true("gear_chr:" %in% vars)
  expect_true(any(grepl("^  4$", vars)))
  ref_idx <- grep("\\(ref\\.\\)", vars)
  expect_length(ref_idx, 1L)
  expect_match(vars[ref_idx], "^  3 \\(ref\\.\\)$")
})

test_that("factor_layout grouped applies to logical predictors", {
  skip_on_cran()
  # rd-core:factor-layout-scope (logical half)
  df <- mtcars
  df$am_lgl <- df$am == 1
  fit <- lm(mpg ~ wt + am_lgl, data = df)
  out <- table_regression(fit)
  vars <- out$Variable
  expect_true("am_lgl:" %in% vars)
  expect_true(any(grepl("^  TRUE$", vars)))
  ref_idx <- grep("\\(ref\\.\\)", vars)
  expect_length(ref_idx, 1L)
  expect_match(vars[ref_idx], "^  FALSE \\(ref\\.\\)$")
  # No flat `am_lglTRUE` row survives alongside the grouped layout.
  expect_false("am_lglTRUE" %in% vars)
  # AME rows align on the same grouped rows (no orphan `am_lgl` row).
  skip_if_not_installed("marginaleffects")
  out_ame <- table_regression(fit, show_columns = c("b", "ame"))
  d <- structure(out_ame, class = "data.frame")
  expect_false("am_lgl" %in% trimws(d$Variable))
  true_row <- d[trimws(d$Variable) == "TRUE", ]
  expect_identical(nrow(true_row), 1L)
  expect_true(nzchar(trimws(true_row$B)))
  expect_true(nzchar(trimws(true_row$AME)))
})

test_that("reference_label defaults to '(ref.)' and only acts in row mode", {
  skip_on_cran()
  # rd-core:reference-label-default
  fit <- lm(mpg ~ wt + cyl, data = mt)
  expect_null(formals(table_regression)$reference_label)
  expect_true(any(grepl(
    "(ref.)",
    table_regression(fit)$Variable,
    fixed = TRUE
  )))
  o_row <- table_regression(fit, reference_label = "(base)")
  expect_true(any(grepl("(base)", o_row$Variable, fixed = TRUE)))
  # annotation / footer / none ignore the argument entirely: same
  # output as with the default label.
  for (style in c("annotation", "footer", "none")) {
    o_custom <- suppressMessages(table_regression(
      fit,
      reference_style = style,
      reference_label = "(base)"
    ))
    o_default <- suppressMessages(table_regression(
      fit,
      reference_style = style
    ))
    # The printed tables, cells and attributes.
    expect_identical(
      structure(o_custom, class = "data.frame"),
      structure(o_default, class = "data.frame")
    )
    expect_identical(attr(o_custom, "note"), attr(o_default, "note"))
    expect_true("wt" %in% o_custom$Variable) # the rows are read
    expect_false(any(grepl("(base)", o_custom$Variable, fixed = TRUE)))
  }
})

test_that("the default reference_label follows the language, a typed one does not", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  withr::local_options(spicy.language = "fr")
  vars <- table_regression(fit)$Variable
  expect_true(any(grepl("(r\u00e9f.)", vars, fixed = TRUE)))
  expect_false(any(grepl("(ref.)", vars, fixed = TRUE)))
  typed <- table_regression(fit, reference_label = "(ref.)")
  expect_true(any(grepl("(ref.)", typed$Variable, fixed = TRUE)))
})

test_that("a reference_label opening on punctuation attaches without a space", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(
    wave = factor(
      sample(c("T0 (2018)", "T1 (2022)"), 60, replace = TRUE),
      levels = c("T0 (2018)", "T1 (2022)")
    ),
    x = rnorm(60)
  )
  d$y <- d$x + (d$wave == "T1 (2022)") + rnorm(60)
  fit <- lm(y ~ x + wave, data = d)
  ref_row <- function(tr) trimws(grep("T0", tr$Variable, value = TRUE))

  expect_identical(ref_row(table_regression(fit)), "T0 (2018) (ref.)")
  for (lab in c(", ref.", "; ref.", ": ref.")) {
    expect_identical(
      ref_row(table_regression(fit, reference_label = lab)),
      paste0("T0 (2018)", lab)
    )
  }
  expect_identical(
    ref_row(table_regression(fit, reference_label = "[base]")),
    "T0 (2018) [base]"
  )
  expect_false(any(grepl(
    "  ,",
    table_regression(fit, reference_label = ", ref.")$Variable,
    fixed = TRUE
  )))
})

test_that("align – CI anchors are each column-aligned in decimal mode", {
  skip_on_cran()
  # rd-core:align-decimal-ci-anchors (per-anchor positions)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  # The displayed cells of the CI column of the printed table.
  ci <- out[["95% CI"]]
  ci <- ci[grepl("[0-9]", ci)]
  expect_length(ci, 4L)
  anchor_pos <- function(cells, pattern, which_match = 1L) {
    vapply(
      cells,
      function(x) {
        hits <- gregexpr(pattern, x, fixed = TRUE)[[1]]
        as.integer(hits[which_match])
      },
      integer(1)
    )
  }
  # Left bracket, LL decimal point, comma, UL decimal point, right
  # bracket: each independently at a fixed character position.
  expect_length(unique(anchor_pos(ci, "[")), 1L)
  expect_length(unique(anchor_pos(ci, ".", 1L)), 1L)
  expect_length(unique(anchor_pos(ci, ",")), 1L)
  expect_length(unique(anchor_pos(ci, ".", 2L)), 1L)
  expect_length(unique(anchor_pos(ci, "]")), 1L)
})

test_that("align – 'right' right-justifies, 'center' centers, in print", {
  skip_on_cran()
  # rd-core:align-decimal-ci-anchors ('center' / 'right' behavior)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  stats <- c("r2", "aic", "nobs")
  last_nonspace <- function(line) max(which(strsplit(line, "")[[1]] != " "))
  first_value_char <- function(line) {
    stat_side <- sub("^[^│]*│", "", line)
    as.integer(regexpr("[^ ]", stat_side))
  }
  fit_stat_lines <- function(o) {
    lines <- capture.output(print(o))
    lines[grepl("^ (R²|AIC|n) ", lines)]
  }
  o_right <- table_regression(fit, align = "right", show_fit_stats = stats)
  o_dec <- table_regression(fit, align = "decimal", show_fit_stats = stats)
  o_ctr <- table_regression(fit, align = "center", show_fit_stats = stats)
  r_lines <- fit_stat_lines(o_right)
  d_lines <- fit_stat_lines(o_dec)
  c_lines <- fit_stat_lines(o_ctr)
  expect_length(r_lines, 3L)
  # right: 0.84 / 156.6 / 32 all end at the same column
  expect_length(unique(vapply(r_lines, last_nonspace, 1L)), 1L)
  # decimal: they align on the decimal mark, so the right edges differ
  expect_gt(length(unique(vapply(d_lines, last_nonspace, 1L))), 1L)
  # center: the narrow 'n' value starts further left than under 'right'
  n_right <- r_lines[grepl("^ n ", r_lines)]
  n_ctr <- c_lines[grepl("^ n ", c_lines)]
  expect_lt(first_value_char(n_ctr), first_value_char(n_right))
})

test_that("weights come from the fit – no weights argument", {
  # rd-core:weights-from-fit (formals half)
  expect_false("weights" %in% names(formals(table_regression)))
  # weighted_nobs = sum of the fit's weights for a weighted lm
  df <- mtcars
  df$w <- seq_len(nrow(df)) / 10
  wfit <- lm(mpg ~ wt, data = df, weights = w)
  out <- table_regression(wfit, show_fit_stats = c("nobs", "weighted_nobs"))
  s <- as_structured(out)
  expect_equal(
    s$body$B[s$body$Variable == "Weighted n"],
    sum(df$w),
    tolerance = 1e-8
  )
})

test_that("AME extraction honors the fit's weights", {
  skip_on_cran()
  # rd-core:weights-from-fit (AME half)
  skip_if_not_installed("marginaleffects")
  set.seed(7)
  df <- data.frame(x = rnorm(120), z = rnorm(120))
  df$y <- rbinom(120, 1, plogis(0.4 * df$x - 0.2 * df$z))
  df$w <- ifelse(df$x > 0, 5, 1)
  # glm: response-scale AME = weighted average of the unit slopes.
  gfit <- glm(y ~ x + z, data = df, family = binomial, weights = w)
  s <- as_structured(table_regression(gfit, show_columns = c("b", "ame")))
  orc <- as.data.frame(
    marginaleffects::avg_slopes(gfit, wts = weights(gfit), df = Inf)
  )
  idx <- match(c("x", "z"), s$body$Variable)
  expect_equal(
    s$body$AME[idx],
    orc$estimate[match(c("x", "z"), orc$term)],
    tolerance = 1e-8
  )
  # SE / CI / p of the AME follow the same weighted computation.
  long <- table_regression(
    gfit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long"
  )
  ame_long <- long[long$estimate_type == "ame", ]
  expect_equal(
    ame_long$std.error[match(c("x", "z"), ame_long$term)],
    orc$std.error[match(c("x", "z"), orc$term)],
    tolerance = 1e-8
  )
  # The weighted AME differs from the unweighted average, so the
  # oracle above is discriminating.
  orc_u <- as.data.frame(marginaleffects::avg_slopes(gfit, df = Inf))
  expect_gt(
    abs(orc$estimate[orc$term == "x"] - orc_u$estimate[orc_u$term == "x"]),
    1e-6
  )
  # lm: same contract on the linear path.
  lfit <- lm(y ~ x + z, data = df, weights = w)
  s2 <- as_structured(table_regression(lfit, show_columns = c("b", "ame")))
  orc2 <- as.data.frame(
    marginaleffects::avg_slopes(lfit, wts = weights(lfit))
  )
  expect_equal(
    s2$body$AME[match(c("x", "z"), s2$body$Variable)],
    orc2$estimate[match(c("x", "z"), orc2$term)],
    tolerance = 1e-8
  )
})

test_that("weighted AME identical under na.omit and na.exclude", {
  skip_on_cran()
  # Regression (delta review D2): stats::weights() returns the
  # naresid-PADDED vector under na.exclude (NA at dropped rows), which
  # tripped the finite-weights guard and silently reverted the AME to
  # the unweighted average. The helper now strips the padding.
  skip_if_not_installed("marginaleffects")
  df <- mtcars
  set.seed(7)
  df$w <- runif(nrow(df), 0.5, 2)
  df$wt[5] <- NA
  # suppressWarnings: continuous weights trigger the expected
  # "non-integer #successes" binomial fit warning.
  fit_om <- suppressWarnings(glm(
    am ~ wt + hp,
    data = df,
    family = binomial,
    weights = w,
    na.action = na.omit
  ))
  fit_ex <- suppressWarnings(glm(
    am ~ wt + hp,
    data = df,
    family = binomial,
    weights = w,
    na.action = na.exclude
  ))
  w_ex <- spicy:::.spicy_ame_fit_wts(fit_ex)
  expect_identical(w_ex, spicy:::.spicy_ame_fit_wts(fit_om))
  expect_length(w_ex, nrow(df) - 1L)
  s_om <- as_structured(table_regression(fit_om, show_columns = c("b", "ame")))
  s_ex <- as_structured(table_regression(fit_ex, show_columns = c("b", "ame")))
  idx <- match(c("wt", "hp"), s_om$body$Variable)
  expect_equal(s_ex$body$AME[idx], s_om$body$AME[idx], tolerance = 1e-10)
  # The shared value IS the weighted average (discriminating oracle).
  orc <- as.data.frame(
    marginaleffects::avg_slopes(fit_om, wts = stats::weights(fit_om), df = Inf)
  )
  expect_equal(
    s_ex$body$AME[idx],
    orc$estimate[match(c("wt", "hp"), orc$term)],
    tolerance = 1e-8
  )
})

test_that("polr frequency weights reach the per-category AME", {
  skip_on_cran()
  # Regression (delta review D4): MASS::polr stores no weights
  # component, so stats::weights() is empty and the per-category AME
  # averaged with equal weights while B / SE were weight-aware. The
  # helper now recovers the frequency weights from the model frame.
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  # Hess = TRUE avoids the "Re-fitting to get Hessian" warning when
  # the AME path queries the vcov.
  fit <- MASS::polr(
    Sat ~ Infl + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  w <- spicy:::.spicy_ame_fit_wts(fit)
  expect_equal(w, as.numeric(MASS::housing$Freq))
  ame <- spicy:::.compute_ame_rows_for_frame(fit, ci_level = 0.95)
  orc <- as.data.frame(
    marginaleffects::avg_slopes(fit, wts = MASS::housing$Freq)
  )
  key_ame <- paste(ame$term, ame$outcome_level)
  key_orc <- paste(
    paste0(orc$term, sub(" - .*$", "", orc$contrast)),
    orc$group
  )
  expect_setequal(key_ame, key_orc)
  expect_equal(
    ame$estimate[match(key_orc, key_ame)],
    orc$estimate,
    tolerance = 1e-8
  )
  # Pinned on the audit evidence: the weighted average, not the
  # unweighted one.
  expect_equal(
    ame$estimate[key_ame == "InflHigh Low"],
    -0.266416,
    tolerance = 1e-4
  )
  orc_u <- as.data.frame(marginaleffects::avg_slopes(fit))
  expect_gt(
    abs(
      ame$estimate[key_ame == "InflHigh Low"] -
        orc_u$estimate[
          orc_u$term == "Infl" &
            orc_u$contrast == "High - Low" &
            orc_u$group == "Low"
        ]
    ),
    1e-4
  )
})


# ============================================================================
# Phase 3 matrix – rd-methods / rd-uv-estimands: output contract (lot T3)
# ============================================================================

test_that("output = 'excel' returns the file path invisibly", {
  skip_on_cran()
  # rd-methods:output-class-mapping (file outputs return their path; the
  # gt / flextable / tinytable / data.frame class halves are pinned in
  # the per-output tests above)
  fit <- lm(mpg ~ wt, data = mt)
  skip_if_not_installed("openxlsx2")
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path), add = TRUE)
  res <- expect_invisible(
    table_regression(fit, output = "excel", excel_path = path)
  )
  expect_identical(res, path)
  expect_true(file.exists(path))
})

test_that("output = 'word' returns the file path invisibly", {
  skip_on_cran()
  # rd-methods:output-class-mapping (file outputs, word engine)
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  fit <- lm(mpg ~ wt, data = mt)
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  res <- expect_invisible(
    table_regression(fit, output = "word", word_path = path)
  )
  expect_identical(res, path)
  expect_true(file.exists(path))
})

test_that("output = 'long' returns the documented tbl_df", {
  skip_on_cran()
  # rd-methods:output-class-mapping (long half): the Rd \value and the
  # `output` argument docs promise a long-format tibble.
  fit <- lm(mpg ~ wt + cyl, data = mt)
  lo <- table_regression(fit, output = "long")
  expect_s3_class(lo, "tbl_df")
  expect_true(all(
    c("model_id", "term", "estimate_type", "estimate", "std.error") %in%
      names(lo)
  ))
})

test_that("output = 'flextable' carries the spicy_flextable tag", {
  skip_on_cran()
  # rd-methods:flextable-output-tagged-class (table_regression half;
  # the table_continuous_lm half is pinned in test-tclm_notes.R)
  skip_if_not_installed("flextable", "0.9.10")
  fit <- lm(mpg ~ wt, data = mt)
  ft <- table_regression(fit, output = "flextable")
  expect_identical(class(ft), c("spicy_flextable", "flextable"))
})

test_that("console shows bare deduped labels; data.frame keeps unique names", {
  skip_on_cran()
  # rd-methods:print-header-display-labels-deduped
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt + hp, data = mt)
  out <- table_regression(
    fit,
    show_columns = c("b", "ci", "p", "ame", "ame_ci", "ame_p")
  )
  con <- paste(capture.output(print(out)), collapse = "\n")
  expect_false(grepl("CI.2", con, fixed = TRUE))
  expect_false(grepl("p.2", con, fixed = TRUE))
  # The printed object keeps the deduplicated programmatic names ...
  nms <- names(out)
  expect_true("95% CI.2" %in% nms)
  expect_true("p.2" %in% nms)
  expect_identical(sum(nms == "95% CI.2"), 1L)
  # ... and so does the data frame, each interval in its two bounds.
  dnms <- names(as.data.frame(out))
  expect_true(all(c("95% CI.2 LL", "95% CI.2 UL", "p.2") %in% dnms))
  expect_false(anyDuplicated(dnms) > 0L)
})

test_that("print honors the padding attr unless overridden at print time", {
  skip_on_cran()
  # rd-methods:print-honors-padding-attr
  fit <- lm(mpg ~ wt, data = mt)
  # No note: it prints unwrapped, and its line would be the widest.
  t0 <- table_regression(fit, padding = 0L, note = FALSE)
  t4 <- table_regression(fit, padding = 4L, note = FALSE)
  expect_lt(
    max(nchar(capture.output(print(t0)))),
    max(nchar(capture.output(print(t4))))
  )
  # print(x, padding = ) overrides the stored call-site attribute.
  expect_identical(
    capture.output(print(t0, padding = 4L)),
    capture.output(print(t4))
  )
})

test_that("boot_n – full validation domain and the 1000-replicate default", {
  skip_on_cran()
  # rd-uv-estimands:boot-n-default-1000-validated (complements
  # rd-core:boot-n-default above: -1 / 2.5 refusals, the resolved
  # default replicate count, and the boot_n = 50 vs 1000 difference)
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, vcov = "bootstrap", boot_n = -1),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "bootstrap", boot_n = 2.5),
    class = "spicy_invalid_input"
  )
  set.seed(4)
  b50a <- table_regression(fit, vcov = "bootstrap", boot_n = 50)
  set.seed(4)
  b50b <- table_regression(fit, vcov = "bootstrap", boot_n = 50)
  # Same seed, same boot_n: reproducible SEs; the footer discloses the
  # replicate count actually used.
  expect_identical(as_structured(b50a)$body$SE, as_structured(b50b)$body$SE)
  expect_match(attr(b50a, "note"), "50 replicates", fixed = TRUE)
  # Default boot_n resolves to 1000 replicates end-to-end.
  set.seed(4)
  b1000 <- table_regression(fit, vcov = "bootstrap")
  expect_match(attr(b1000, "note"), "1000 replicates", fixed = TRUE)
  expect_false(isTRUE(all.equal(
    as_structured(b50a)$body$SE,
    as_structured(b1000)$body$SE
  )))
})


# Phase 3 matrix – vignettes-news:align-auto-removed (lot T4)

test_that("align = 'auto' is removed: classed error, not a silent default", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    table_regression(fit, align = "auto"),
    class = "spicy_invalid_input"
  )
})


# Phase 3 matrix – vignettes-news:ci-header-tracks-level (lot T4)

test_that("ci_level relabels the CI header and widens the bounds", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  tbl <- table_regression(fit, ci_level = 0.99)
  out <- paste(capture.output(print(tbl)), collapse = "\n")
  expect_match(out, "99% CI", fixed = TRUE)
  expect_false(grepl("95% CI", out, fixed = TRUE))
  # Bounds are the level-0.99 confint, not the default 0.95 ones.
  td <- broom::tidy(tbl)
  ci99 <- confint(fit, level = 0.99)
  expect_equal(td$conf.low[td$term == "wt"], ci99["wt", 1], tolerance = 1e-10)
  expect_equal(td$conf.high[td$term == "wt"], ci99["wt", 2], tolerance = 1e-10)
  ci95 <- confint(fit, level = 0.95)
  expect_gt(ci95["wt", 1] - ci99["wt", 1], 0)
})


# Phase 3 matrix – vignettes-news:eta2-omega2-shared-steiger-ci and
# vignettes-news:effect-size-broadcast-factors (lot T4)

test_that("eta2 and omega2 CI cells are identical; reference row stays blank", {
  skip_on_cran()
  set.seed(7)
  n <- 60
  d <- data.frame(
    A = factor(sample(c("a", "b", "c"), n, TRUE, prob = c(.5, .3, .2))),
    B = factor(sample(c("u", "v"), n, TRUE, prob = c(.6, .4)))
  )
  d$y <- rnorm(n) + as.numeric(d$A) + 0.5 * (d$B == "v")
  fit <- lm(y ~ A + B, data = d)
  tbl <- table_regression(
    fit,
    show_columns = c(
      "b",
      "partial_eta2",
      "partial_eta2_ci",
      "partial_omega2",
      "partial_omega2_ci"
    )
  )
  # The printed table: its columns are the displayed cells.
  df <- structure(tbl, class = "data.frame")
  eta_ci_col <- grep("η² .*CI", names(df))
  om_ci_col <- grep("ω² .*CI", names(df))
  expect_length(eta_ci_col, 1L)
  expect_length(om_ci_col, 1L)
  # Single Steiger noncentral-F interval shared by both estimands
  # (MBESS convention): the rendered cells are identical row by row.
  expect_identical(df[[eta_ci_col]], df[[om_ci_col]])
  # The joint value of A belongs to the whole term: it sits once on the
  # header row "A:", and its k-1 dummies leave the cell empty.
  eta_col <- setdiff(grep("η²", names(df)), eta_ci_col)
  rows_b <- which(trimws(df$Variable) == "b")
  rows_c <- which(trimws(df$Variable) == "c")
  expect_identical(trimws(df[[eta_col]][c(rows_b, rows_c)]), c("", ""))
  expect_match(df[[eta_col]][trimws(df$Variable) == "A:"], "[0-9]")
  # Reference rows leave every effect-size cell blank (the B cell
  # carries the reference dash).
  ref_rows <- grep("(ref.)", df$Variable, fixed = TRUE)
  expect_length(ref_rows, 2L)
  for (cl in c(eta_ci_col, om_ci_col, eta_col)) {
    expect_false(any(grepl("[0-9]", df[[cl]][ref_rows])))
  }
})


# ============================================================================
# the block caption layer
# ============================================================================

test_that("both bodies print the block caption, not the block identity", {
  skip_on_cran()
  # At the English default the identity and the caption are the same
  # string, so nothing else in the suite can tell whether either body
  # reads the caption layer at all. Mocking the resolver makes the
  # difference visible -- and it has to be visible in BOTH bodies: the
  # console renders the character body, the six rich engines render the
  # typed one, and those were two independent producers of this cell
  # until `.reg_factor_header_text()`.
  skip_if_not_installed("ordinal")
  d <- data.frame(
    y = factor(
      rep(c("low", "mid", "high"), 30),
      levels = c("low", "mid", "high"),
      ordered = TRUE
    ),
    x = rep(seq(1, 9), 10),
    stringsAsFactors = FALSE
  )
  fit <- ordinal::clm(y ~ x, data = d)
  local_mocked_bindings(.reg_block_label = function(term) {
    paste0("<", term, ">")
  })

  txt <- capture.output(print(table_regression(fit, show_thresholds = TRUE)))
  # The body, not the note, whose gloss names the block in the words of
  # the registry, within its one paragraph.
  body <- txt[!startsWith(txt, "Note.")]
  expect_true(any(grepl("<Thresholds>:", body, fixed = TRUE)))
  expect_false(any(grepl(" Thresholds:", body, fixed = TRUE)))

  s <- as_structured(table_regression(fit, show_thresholds = TRUE))
  expect_true(any(s$body$Variable == "<Thresholds>:"))
  # The IDENTITY is untouched: the typed view still publishes the frozen
  # English word, which is what user code matches on.
  expect_true(any(s$body$.variable == "Thresholds"))
})

test_that("p_digits must be at least 1, as in the descriptive tables", {
  skip_on_cran()
  fit <- lm(bmi ~ age + sex, data = sochealth)
  err <- expect_error(
    table_regression(fit, p_digits = 0),
    class = "spicy_invalid_input"
  )
  expect_identical(rlang::call_name(conditionCall(err)), "table_regression")
  expect_error(
    table_regression(fit, p_digits = 2.5),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, digits = 2.5),
    class = "spicy_invalid_input"
  )
  # At the floor, the table and the sentence agree.
  tbl <- table_regression(fit, p_digits = 1)
  expect_true(inline(tbl, sex, "Male", "p") %in% trimws(tbl$p))
})

test_that("an output path is a single path with the extension of its format", {
  skip_on_cran()
  fit <- lm(bmi ~ age, data = sochealth)
  bad <- list(
    list(output = "excel", excel_path = NULL),
    list(output = "excel", excel_path = 1),
    list(output = "excel", excel_path = c("a.xlsx", "b.xlsx")),
    list(output = "excel", excel_path = tempfile(fileext = ".csv")),
    list(output = "excel", excel_path = file.path(tempfile(), "x.xlsx")),
    list(output = "word", word_path = ""),
    list(output = "word", word_path = tempfile(fileext = ".txt")),
    list(output = "word", word_path = file.path(tempfile(), "x.docx"))
  )
  for (args in bad) {
    err <- expect_error(
      do.call("table_regression", c(list(fit), args)),
      class = "spicy_invalid_input",
      info = paste(names(args), unlist(args), collapse = " ")
    )
    expect_identical(rlang::call_name(conditionCall(err)), "table_regression")
  }
  # The case of the extension does not matter.
  skip_if_not_installed("openxlsx2")
  path <- tempfile(fileext = ".XLSX")
  on.exit(unlink(path), add = TRUE)
  table_regression(fit, output = "excel", excel_path = path)
  expect_true(file.exists(path))
})

test_that("a row selection that leaves no coefficient row is refused", {
  skip_on_cran()
  # A model whose `keep`, `drop` or `show_intercept = FALSE` removes
  # every coefficient row used to come back as a bare header, without
  # fit statistics, note or typed view.
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  err <- expect_error(
    table_regression(fit, drop = "wt", show_intercept = FALSE),
    class = "spicy_empty_table"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "Model 1 has no rows to show.", fixed = TRUE)
  expect_match(
    msg,
    "`drop` and `show_intercept = FALSE` left no coefficient row.",
    fixed = TRUE
  )
  expect_false(grepl("stacked", msg, fixed = TRUE))
  # Every model emptied: one error naming them all.
  err <- expect_error(
    table_regression(
      list(A = fit, B = fit),
      drop = "wt",
      show_intercept = FALSE
    ),
    class = "spicy_empty_table"
  )
  expect_match(
    conditionMessage(err),
    "A, B have no rows to show.",
    fixed = TRUE
  )
  # Side by side, a model left without coefficients keeps its fit
  # statistics beside the others: the table is built.
  tbl <- table_regression(
    list(fit, stats::lm(mpg ~ hp, data = mtcars)),
    drop = "wt",
    show_intercept = FALSE
  )
  expect_s3_class(tbl, "spicy_regression_table")
  expect_false(is.null(attr(tbl, "structured")))
})

# The rows of a gt table that carry the light rule under them (the rule
# drawn above the next row): the bottom border the gt writer gives a
# block boundary, #cccccc.
.tr_gt_light_rule_rows <- function(g) {
  s <- g[["_styles"]]
  s <- s[s$locname == "data", , drop = FALSE]
  light <- vapply(
    s$styles,
    function(x) {
      b <- x$cell_border_bottom
      !is.null(b) && identical(tolower(b$color), "#cccccc")
    },
    logical(1)
  )
  sort(unique(s$rownum[light]))
}

test_that("gt rules off the Thresholds and Random effects blocks", {
  # Before, gt drew only the rule above the fit statistics: the block of
  # an ordinal model's cut-points and the random effects of a mixed model
  # opened without the rule the console draws above them.
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  fit_polr <- MASS::polr(
    factor(self_rated_health) ~ age + sex,
    data = sochealth,
    Hess = TRUE
  )
  fit_lmer <- lme4::lmer(
    wellbeing_score ~ age + sex + (1 | education),
    data = sochealth[1:600, ]
  )
  for (case in list(
    list(fit = fit_polr, block = "Thresholds:"),
    list(fit = fit_lmer, block = "Random effects:")
  )) {
    g <- table_regression(case$fit, output = "gt")
    lab <- trimws(as.character(g[["_data"]][[1L]]))
    at <- which(lab == case$block)
    expect_length(at, 1L)
    # The rule above the block, and still the one above the fit
    # statistics (the first row after the coefficient-type rows that
    # the model's own n opens).
    n_row <- which(lab == "n")
    expect_true((at - 1L) %in% .tr_gt_light_rule_rows(g), info = case$block)
    expect_true(
      (min(n_row) - 1L) %in% .tr_gt_light_rule_rows(g),
      info = case$block
    )
  }
})

test_that("a label that holds the word Total draws no total rule", {
  skip_on_cran()
  # The console used to rule off as a total any row whose label held the
  # word "Total": a regression table has no totals row.
  fit <- stats::lm(mpg ~ hp + wt, data = mtcars)
  out <- capture.output(print(table_regression(
    fit,
    labels = c(hp = "Total horsepower")
  )))
  expect_true(any(grepl("^ Total horsepower ", out)))
  solid <- paste0("^", intToUtf8(0x2500L))
  dashed <- paste0("^", intToUtf8(0x254CL))
  # One solid rule, under the header; the dashed rule above the fit
  # statistics stays.
  expect_identical(sum(grepl(solid, out)), 1L)
  expect_identical(grep(solid, out), grep("^ Variable ", out) + 1L)
  expect_identical(sum(grepl(dashed, out)), 1L)
  expect_identical(grep(dashed, out) + 1L, grep("^ n ", out))
})


test_that("an emptied table names what emptied it, and only that", {
  skip_on_cran()
  f0 <- stats::lm(mpg ~ 1, data = mtcars)
  expect_identical(names(stats::coef(f0)), "(Intercept)")
  e <- expect_error(
    table_regression(f0, show_intercept = FALSE),
    class = "spicy_empty_table"
  )
  expect_match(
    conditionMessage(e),
    "`show_intercept = FALSE` left no coefficient row.",
    fixed = TRUE
  )
  # No pattern was typed: no word about patterns.
  expect_no_match(conditionMessage(e), "Patterns", fixed = TRUE)
  # Two models: the verb agrees.
  w1 <- stats::lm(mpg ~ wt, data = mtcars)
  w2 <- stats::lm(mpg ~ hp, data = mtcars)
  expect_warning(
    e <- expect_error(
      table_regression(list(w1, w2), keep = "zzz", show_intercept = FALSE),
      class = "spicy_empty_table"
    ),
    class = "spicy_no_match"
  )
  expect_match(
    conditionMessage(e),
    "Model 1, Model 2 have no rows to show.",
    fixed = TRUE
  )
  skip_if_not_installed("MASS")
  pf <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  # Every coefficient matches the pattern, and the fit has cut-points.
  expect_true(all(grepl("Infl|Type|Cont", names(stats::coef(pf)))))
  expect_gt(length(pf$zeta), 0L)
  expect_true(inherits(
    table_regression(pf, drop = "Infl|Type|Cont"),
    "spicy_table"
  ))
  e <- expect_error(
    table_regression(pf, drop = "Infl|Type|Cont", show_thresholds = FALSE),
    class = "spicy_empty_table"
  )
  expect_match(
    conditionMessage(e),
    "`drop` and `show_thresholds = FALSE` left no coefficient row.",
    fixed = TRUE
  )
  # A fit with nothing but its cut-points, twice: the verb agrees there too.
  p0 <- MASS::polr(Sat ~ 1, weights = Freq, data = MASS::housing, Hess = TRUE)
  e <- expect_error(
    table_regression(list(p0, p0), show_thresholds = FALSE),
    class = "spicy_empty_table"
  )
  expect_match(
    conditionMessage(e),
    "Model 1, Model 2 have no rows to show.",
    fixed = TRUE
  )
})

test_that("the ignored intercept_position warning cites no internal tag", {
  skip_on_cran()
  w <- expect_warning(
    table_regression(
      stats::lm(mpg ~ wt, data = mtcars),
      intercept_position = "last",
      show_intercept = FALSE
    ),
    class = "spicy_ignored_arg"
  )
  expect_match(
    conditionMessage(w),
    "is ignored when `show_intercept = FALSE`.",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(w), "(Q2)", fixed = TRUE)
})


# ---- show_columns = "none": the fit statistics alone ---------------------

.fo_glms <- function() {
  d <- stats::na.omit(
    sochealth[c("dentist_12m", "age", "sex", "smoking", "education")]
  )
  list(
    m1 = stats::glm(dentist_12m ~ age, data = d, family = stats::binomial()),
    m2 = stats::glm(
      dentist_12m ~ age + sex + smoking,
      data = d,
      family = stats::binomial()
    ),
    m3 = stats::glm(
      dentist_12m ~ age + sex + smoking + education,
      data = d,
      family = stats::binomial()
    )
  )
}

.fo_lms <- function() {
  d <- stats::na.omit(
    sochealth[c("wellbeing_score", "age", "sex", "smoking", "bmi")]
  )
  list(
    m1 = stats::lm(wellbeing_score ~ age + sex, data = d),
    m2 = stats::lm(wellbeing_score ~ age + sex + smoking, data = d),
    m3 = stats::lm(wellbeing_score ~ age + sex + smoking + bmi, data = d)
  )
}

.FO_GLM_STATS <- c(
  "nobs",
  "pseudo_r2_tjur",
  "aic",
  "bic",
  "lrt_change",
  "p_change"
)

test_that("show_columns = \"none\" prints the fit statistics alone", {
  skip_on_cran()
  m <- .fo_glms()
  x <- table_regression(
    unname(m),
    show_columns = "none",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS
  )
  expect_snapshot(print(x))
  expect_snapshot(print(table_regression(m$m1, show_columns = "none")))
  withr::local_options(spicy.language = "fr")
  expect_snapshot(print(table_regression(
    unname(m),
    show_columns = "none",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS
  )))
})

test_that("show_columns = \"none\": glm values match AIC(), BIC(), nobs() and anova()", {
  skip_on_cran()
  m <- unname(.fo_glms())
  df <- as.data.frame(table_regression(
    m,
    show_columns = "none",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS
  ))
  expect_identical(df$variable, .FO_GLM_STATS)
  expect_identical(unique(df$.row_role), "fit_stat")
  expect_identical(
    names(df),
    c("variable", "label", "level", ".row_role", paste("Model", 1:3))
  )
  row <- function(tk) unlist(df[df$variable == tk, paste("Model", 1:3)])
  expect_equal(unname(row("nobs")), vapply(m, stats::nobs, numeric(1)))
  expect_equal(unname(row("aic")), vapply(m, stats::AIC, numeric(1)))
  expect_equal(unname(row("bic")), vapply(m, stats::BIC, numeric(1)))
  # Tjur's D: the mean fitted probability of the events minus that of
  # the non-events.
  tjur <- function(f) {
    mean(stats::fitted(f)[f$y == 1]) - mean(stats::fitted(f)[f$y == 0])
  }
  expect_equal(unname(row("pseudo_r2_tjur")), vapply(m, tjur, numeric(1)))
  a <- stats::anova(m[[1]], m[[2]], m[[3]], test = "LRT")
  expect_equal(unname(row("lrt_change")), c(NA, a$Deviance[2:3]))
  expect_equal(unname(row("p_change")), c(NA, a$`Pr(>Chi)`[2:3]))
  expect_equal(a$Df[2:3], c(2, 2))
})

test_that("show_columns = \"none\": lm F-change and R-squared match anova()", {
  skip_on_cran()
  m <- unname(.fo_lms())
  x <- table_regression(m, show_columns = "none", nested = TRUE)
  df <- as.data.frame(x)
  expect_identical(
    df$variable,
    c("nobs", "r2", "adj_r2", "r2_change", "f_change", "p_change")
  )
  row <- function(tk) unname(unlist(df[df$variable == tk, -(1:4)]))
  r2 <- vapply(m, function(f) summary(f)$r.squared, numeric(1))
  expect_equal(row("r2"), r2)
  expect_equal(
    row("adj_r2"),
    vapply(m, function(f) summary(f)$adj.r.squared, numeric(1))
  )
  expect_equal(row("r2_change"), c(NA, diff(r2)))
  # Each step is tested against the model before it, on the residual of
  # the larger one: the pairwise anova(), which the change in R-squared
  # gives too. anova() of the three models at once divides every step by
  # the residual of the largest, a different test.
  a12 <- stats::anova(m[[1]], m[[2]])
  a23 <- stats::anova(m[[2]], m[[3]])
  expect_equal(row("f_change"), c(NA, a12$F[2], a23$F[2]))
  expect_equal(row("p_change"), c(NA, a12$`Pr(>F)`[2], a23$`Pr(>F)`[2]))
  df2 <- vapply(m, stats::df.residual, numeric(1))
  f_r2 <- diff(r2) / ((1 - r2[-1]) / df2[-1])
  expect_equal(row("f_change"), c(NA, f_r2))
  # The cell prints the test with its df, as the full table does.
  expect_identical(
    trimws(x$`Model 3`[x$Variable == "F-change"]),
    sprintf("%.2f (1, %d)", a23$F[2], as.integer(a23$Res.Df[2]))
  )
  # The same rows as the fit-statistic block of the full table.
  full <- as.data.frame(table_regression(m, show_columns = "b", nested = TRUE))
  full <- full[full$.row_role == "fit_stat", ]
  expect_equal(
    unname(as.matrix(df[, -(1:4)])),
    unname(as.matrix(full[, -(1:4)]))
  )
})

test_that("show_columns = \"none\": machine outputs", {
  skip_on_cran()
  m <- unname(.fo_glms())
  args <- list(m, show_columns = "none", nested = TRUE)
  x <- do.call(table_regression, args)
  full <- table_regression(m, nested = TRUE)
  # tidy(): no row, with the columns of the full table's.
  td <- broom::tidy(x)
  expect_identical(nrow(td), 0L)
  expect_identical(names(td), names(broom::tidy(full)))
  # glance(): one row per model, as for the full table.
  expect_identical(broom::glance(x), broom::glance(full))
  long <- do.call(table_regression, c(args, output = "long"))
  expect_identical(nrow(long), 0L)
  expect_identical(
    names(long),
    names(table_regression(m, nested = TRUE, output = "long"))
  )
  expect_identical(attr(x, "outcome"), rep("dentist_12m", 3L))
  # The same attribute names the outcome of a model whose rows `keep`
  # selected away.
  kd <- table_regression(
    list(
      stats::lm(mpg ~ wt, data = mtcars),
      stats::lm(hp ~ qsec, data = mtcars)
    ),
    keep = "wt",
    show_intercept = FALSE
  )
  expect_identical(attr(kd, "outcome"), c("mpg", "hp"))
  s <- as_structured(x)
  expect_null(s$spanners)
  expect_identical(
    unique(vapply(s$col_meta, `[[`, "", "token")),
    "value"
  )
  expect_identical(
    unname(vapply(s$col_meta, `[[`, "", "model_id")),
    c("M1", "M2", "M3")
  )
  expect_identical(
    do.call(table_regression, c(args, output = "data.frame")),
    as.data.frame(x)
  )
})

test_that("show_columns = \"none\": inline() cites a statistic of a model", {
  skip_on_cran()
  m <- unname(.fo_glms())
  x <- table_regression(
    m,
    show_columns = "none",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS
  )
  expect_identical(
    inline(x, "aic", model = 2),
    sprintf("%.1f", stats::AIC(m[[2]]))
  )
  expect_identical(
    inline(x, "aic", model = "Model 3"),
    inline(x, "aic", model = 3)
  )
  expect_identical(inline(x, "p_change", model = 3), "<.001")
  expect_error(inline(x, "aic"), class = "spicy_invalid_input")
  e <- expect_error(inline(x, age), class = "spicy_invalid_input")
  expect_match(conditionMessage(e), "show_columns = \"none\"", fixed = TRUE)
  one <- table_regression(m[[1]], show_columns = "none")
  expect_identical(inline(one, "nobs"), "1175")
})

test_that("show_columns = \"none\": the rich outputs hold the console's cells", {
  skip_on_cran()
  m <- unname(.fo_glms())
  build <- function(o) {
    table_regression(
      m,
      show_columns = "none",
      nested = TRUE,
      show_fit_stats = .FO_GLM_STATS,
      output = o
    )
  }
  console <- trimws(as.matrix(structure(
    build("default"),
    class = "data.frame"
  )))
  dimnames(console) <- NULL
  norm <- function(df) {
    out <- as.matrix(df)
    # The phantoms of the cells (R/cells_rich.R) as padding.
    out[] <- spicy:::.cell_marks_flat(out)
    out[] <- trimws(gsub("\u2007", " ", gsub("\u2212", "-", out)))
    dimnames(out) <- NULL
    out
  }
  skip_if_not_installed("flextable", "0.9.10")
  ft <- build("flextable")
  expect_identical(
    unname(unlist(ft$header$dataset[1L, ])),
    c("Variable", paste("Model", 1:3))
  )
  expect_identical(nrow(ft$header$dataset), 1L)
  expect_identical(norm(ft$body$dataset), console)
  skip_if_not_installed("tinytable")
  expect_identical(norm(build("tinytable")@data), console)
  skip_if_not_installed("gt")
  g <- build("gt")
  expect_identical(norm(g[["_data"]]), console)
  # Each model heads its own column: no model spanner over the columns.
  expect_false(any(grepl("^model_span_", g[["_spanners"]]$spanner_id)))
  expect_match(
    clipboard_payload(build("default"), "\t"),
    "Variable\tModel 1\tModel 2\tModel 3",
    fixed = TRUE
  )
})

test_that("show_columns = \"none\": Excel writes the numbers and formats of the full table", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  m <- unname(.fo_glms())
  fmt_of <- function(path) {
    wb <- openxlsx2::wb_load(path)
    cc <- wb$worksheets[[1L]]$sheet_data$cc
    xfs <- wb$styles_mgr$styles$cellXfs
    fmts <- wb$styles_mgr$styles$numFmts
    code <- function(s) {
      if (!nzchar(s)) {
        return(NA_character_)
      }
      id <- sub('.*numFmtId="([0-9]+)".*', "\\1", xfs[[as.integer(s) + 1L]])
      hit <- grep(paste0('numFmtId="', id, '"'), fmts, value = TRUE)
      if (length(hit)) sub('.*formatCode="([^"]*)".*', "\\1", hit[1L]) else id
    }
    df <- openxlsx2::wb_to_df(wb, col_names = FALSE)
    stub <- df[[1L]]
    rows <- which(
      stub %in% c("n", "R² (Tjur)", "AIC", "BIC", "Δχ²", "p (change)")
    )
    out <- lapply(rows, function(r) {
      refs <- paste0(c("B", "C", "D"), r)
      vapply(refs, function(ref) code(cc$c_s[cc$r == ref][1L]), "")
    })
    list(
      labels = stub[rows],
      formats = do.call(rbind, out),
      values = df[rows, 2:4]
    )
  }
  p_none <- withr::local_tempfile(fileext = ".xlsx")
  p_full <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    m,
    show_columns = "none",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS,
    output = "excel",
    excel_path = p_none
  )
  table_regression(
    m,
    show_columns = "b",
    nested = TRUE,
    show_fit_stats = .FO_GLM_STATS,
    output = "excel",
    excel_path = p_full
  )
  a <- fmt_of(p_none)
  b <- fmt_of(p_full)
  expect_length(a$labels, 6L)
  expect_identical(a$labels, b$labels)
  expect_identical(unname(a$formats), unname(b$formats))
  expect_identical(unname(as.matrix(a$values)), unname(as.matrix(b$values)))
  expect_equal(
    as.numeric(unlist(a$values[a$labels == "AIC", ])),
    vapply(m, stats::AIC, numeric(1))
  )
})

test_that("show_columns = \"none\": headers, labels and the Outcome row", {
  skip_on_cran()
  m <- .fo_lms()
  x <- table_regression(
    list(Baseline = m$m1, Smoking = m$m2, BMI = m$m3),
    show_columns = "none"
  )
  expect_identical(names(x), c("Variable", "Baseline", "Smoking", "BMI"))
  # A model label longer than its numbers is printed whole, at any width.
  long <- table_regression(
    list("Baseline model with age and sex" = m$m1, "Adjusted" = m$m2),
    show_columns = "none"
  )
  for (w in c(40L, 80L)) {
    out <- withr::with_options(list(width = w), capture.output(print(long)))
    expect_true(any(grepl(
      "Baseline model with age and sex",
      out,
      fixed = TRUE
    )))
    expect_false(any(grepl("…", out, fixed = TRUE)))
  }
  # Different outcomes head the columns. Labels given to the models head
  # them instead, and the Outcome row names the outcomes on request.
  d <- stats::na.omit(sochealth[c("bmi", "wellbeing_score", "age")])
  a <- stats::lm(bmi ~ age, data = d)
  b <- stats::lm(wellbeing_score ~ age, data = d)
  expect_identical(
    names(table_regression(list(a, b), show_columns = "none")),
    c("Variable", "bmi", "wellbeing_score")
  )
  expect_false(
    "outcome" %in%
      as_structured(table_regression(
        list(A = a, B = b),
        show_columns = "none"
      ))$body$.row_role
  )
  labeled <- table_regression(
    list(A = a, B = b),
    show_columns = "none",
    outcome_labels = c("bmi", "wellbeing_score")
  )
  st <- as_structured(labeled)
  expect_identical(st$body$.row_role[1L], "outcome")
  expect_identical(
    unname(st$outcome_labels_by_col),
    c("bmi", "wellbeing_score")
  )
  # Outcomes that repeat cannot head the columns: the row names them.
  rep_dv <- as_structured(table_regression(
    list(a, b, stats::lm(bmi ~ 1, data = d)),
    show_columns = "none"
  ))
  expect_identical(
    unname(rep_dv$outcome_labels_by_col),
    c("bmi", "wellbeing_score", "bmi")
  )
  # A label named like a key column keeps its header; its column name
  # takes a suffix.
  k <- table_regression(list(level = a, label = a), show_columns = "none")
  expect_identical(names(as.data.frame(k))[5:6], c("level.2", "label.2"))
  expect_identical(
    unname(vapply(as_structured(k)$col_meta, `[[`, "", "display_label")),
    c("level", "label")
  )
})

test_that("show_columns = \"none\" refuses what it cannot show", {
  skip_on_cran()
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  e <- expect_error(
    table_regression(fit, show_columns = character(0)),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "show_columns = \"none\"", fixed = TRUE)
  e <- expect_error(
    table_regression(fit, show_columns = FALSE),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "show_columns = \"none\"", fixed = TRUE)
  e <- expect_error(
    table_regression(fit, show_columns = c("none", "b")),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "\"b\"", fixed = TRUE)
  expect_error(
    table_regression(fit, show_columns = c("none", "none")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = "none", show_fit_stats = FALSE),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = "none", show_fit_stats = character(0)),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(list(fit, fit), show_columns = "none", layout = "stacked"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = "none", show_fit_stats = "n_events"),
    "Token `\"n_events\"`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(
      mtcars,
      mpg,
      c(wt, hp),
      show_columns = "none"
    ),
    class = "spicy_invalid_input"
  )
})

test_that("show_columns = \"none\" warns once about the arguments it ignores", {
  skip_on_cran()
  m <- unname(.fo_lms())
  w <- expect_warning(
    x <- table_regression(
      m,
      show_columns = "none",
      exponentiate = TRUE,
      keep = "age",
      ci_level = 0.9,
      factor_layout = "flat",
      stars = TRUE,
      vcov = "HC3",
      digits = 3L
    ),
    class = "spicy_ignored_arg"
  )
  expect_match(
    conditionMessage(w),
    "`vcov`, `ci_level`, `exponentiate`, `keep`, `factor_layout`, `stars` are ignored",
    fixed = TRUE
  )
  # Nothing of them reaches the note: no estimator, no stars legend.
  expect_no_match(attr(x, "note"), "Std. errors", fixed = TRUE)
  expect_no_match(attr(x, "note"), "*", fixed = TRUE)
  # Typed at their defaults, or reaching a statistic, they are not ignored.
  expect_no_warning(table_regression(
    m,
    show_columns = "none",
    exponentiate = FALSE,
    ci_level = 0.95,
    factor_layout = "grouped",
    digits = 3L,
    fit_digits = 3L
  ))
  expect_no_warning(
    h <- table_regression(m, show_columns = "none", nested = TRUE, vcov = "HC3")
  )
  expect_true("wald_f_change" %in% as.data.frame(h)$variable)
  expect_match(attr(h, "note"), "HC3", fixed = TRUE)
})

test_that("show_columns = \"none\" warns when a criterion compares unlike fits", {
  skip_on_cran()
  d <- sochealth
  a <- stats::glm(dentist_12m ~ age, data = d, family = stats::binomial())
  b <- stats::glm(
    dentist_12m ~ age + smoking,
    data = d,
    family = stats::binomial()
  )
  expect_lt(stats::nobs(b), stats::nobs(a))
  w <- expect_warning(
    table_regression(list(a, b), show_columns = "none"),
    class = "spicy_caveat"
  )
  expect_match(conditionMessage(w), "n = 1,200, 1,175", fixed = TRUE)
  # No criterion shown, no warning; the full table does not warn.
  expect_no_warning(table_regression(
    list(a, b),
    show_columns = "none",
    show_fit_stats = c("nobs", "pseudo_r2_tjur")
  ))
  expect_no_warning(table_regression(list(a, b)))
  l1 <- stats::lm(bmi ~ age, data = d)
  l2 <- stats::lm(wellbeing_score ~ age, data = d)
  w <- expect_warning(
    table_regression(
      list(l1, l2),
      show_columns = "none",
      show_fit_stats = c("nobs", "bic")
    ),
    class = "spicy_caveat"
  )
  expect_match(
    conditionMessage(w),
    "different outcomes (bmi, wellbeing_score)",
    fixed = TRUE
  )
})

test_that("show_columns = \"none\" across model classes", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")
  skip_if_not_installed("survey")
  d <- stats::na.omit(sochealth[c(
    "bmi",
    "age",
    "sex",
    "region",
    "education",
    "dentist_12m",
    "weight"
  )])
  l <- stats::lm(bmi ~ age + sex, data = d)
  mx <- suppressMessages(lme4::lmer(bmi ~ age + sex + (1 | region), data = d))
  x <- suppressMessages(suppressWarnings(table_regression(
    list(l, mx),
    show_columns = "none"
  )))
  df <- as.data.frame(x)
  # A statistic the class does not define prints the dash of the full
  # table, and is NA in the data frame.
  expect_identical(trimws(x$`Model 2`[x$Variable == "R²"]), "–")
  expect_identical(trimws(x$`Model 1`[x$Variable == "ICC"]), "–")
  expect_equal(df$`Model 1`[df$variable == "aic"], stats::AIC(l))
  expect_equal(df$`Model 2`[df$variable == "aic"], stats::AIC(mx))
  expect_true(is.na(df$`Model 2`[df$variable == "r2"]))
  # The note keeps the fact of a singular random part, without the
  # variance components the table does not show; a rank-deficient design
  # concerns coefficients only.
  expect_true(lme4::isSingular(mx))
  expect_match(
    attr(x, "note"),
    paste0(
      "Model 2: singular fit: the random-effect structure is at or near ",
      "the boundary of the parameter space"
    ),
    fixed = TRUE
  )
  expect_no_match(attr(x, "note"), "Wald SE", fixed = TRUE)
  rd <- stats::lm(mpg ~ wt + I(2 * wt), data = mtcars)
  expect_true(anyNA(stats::coef(rd)))
  expect_match(
    attr(table_regression(rd), "note"),
    "Rank-deficient",
    fixed = TRUE
  )
  expect_no_match(
    attr(table_regression(rd, show_columns = "none"), "note"),
    "Rank-deficient",
    fixed = TRUE
  )
  p0 <- MASS::polr(education ~ 1, data = d, Hess = TRUE)
  p1 <- MASS::polr(education ~ age, data = d, Hess = TRUE)
  op <- as.data.frame(table_regression(
    list(p0, p1),
    show_columns = "none",
    nested = TRUE
  ))
  expect_equal(
    op$`Model 2`[op$variable == "lrt_change"],
    2 * (stats::logLik(p1)[[1]] - stats::logLik(p0)[[1]])
  )
  cx <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = survival::lung
  )
  ocx <- as.data.frame(table_regression(cx, show_columns = "none"))
  expect_identical(ocx$variable, c("nobs", "n_events", "aic"))
  # n is the sample (`cx$n`); stats::nobs() of a coxph counts the events.
  expect_equal(ocx$`Model 1`, c(cx$n, cx$nevent, stats::AIC(cx)))
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = d)
  sv <- survey::svyglm(
    dentist_12m ~ age,
    design = des,
    family = stats::quasibinomial()
  )
  osv <- as.data.frame(table_regression(sv, show_columns = "none"))
  expect_identical(osv$variable[1:2], c("nobs", "weighted_nobs"))
  expect_equal(osv$`Model 1`[1:2], c(nrow(d), sum(d$weight)))
})

test_that("show_columns = \"none\" tables stack", {
  skip_on_cran()
  m <- unname(.fo_lms())
  x <- table_regression(m, show_columns = "none", nested = TRUE)
  s <- table_stack(First = x, Second = x)
  df <- as.data.frame(s)
  expect_identical(unique(df$panel), c("First", "Second"))
  expect_identical(
    df[df$panel == "Second", -1L],
    as.data.frame(x),
    ignore_attr = TRUE
  )
})

test_that("the outputs that head LL and UL define them in their note", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mt)
  bounds <- nb("CI = confidence interval; LL = lower limit; UL = upper limit.")
  # The console prints "[a, b]" in one cell, and the data frames carry
  # the note print() shows.
  x <- table_regression(fit)
  expect_true(endsWith(attr(x, "note"), nb("CI = confidence interval.")))
  expect_identical(
    attr(table_regression(fit, output = "data.frame"), "note"),
    attr(x, "note")
  )
  expect_true(endsWith(attr(x, "spicy_bounds_note"), bounds))
  expect_match(clipboard_payload(x, "\t"), bounds, fixed = TRUE)
  skip_if_not_installed("tinytable")
  md <- capture.output(print(
    table_regression(fit, output = "tinytable"),
    output = "markdown"
  ))
  expect_match(paste(md, collapse = " "), nb("UL = upper limit"), fixed = TRUE)
  skip_if_not_installed("gt")
  html <- as.character(gt::as_raw_html(table_regression(fit, output = "gt")))
  expect_match(html, bounds, fixed = TRUE)
  # No interval column, no bounds to define.
  expect_null(attr(
    table_regression(fit, show_columns = c("b", "se")),
    "spicy_bounds_note"
  ))
  # A stack defines them as its panels do.
  st <- table_stack(
    A = table_regression(fit),
    B = table_regression(lm(qsec ~ wt, data = mt))
  )
  expect_false(grepl(nb("LL = "), attr(st, "note"), fixed = TRUE))
  expect_true(endsWith(attr(st, "spicy_bounds_note"), bounds))
})

# ---- Non-syntactic variable names (lot-bench-fixes-3, B) ------------------

.nonsyn_data <- function() {
  set.seed(3)
  d <- data.frame(
    y = rnorm(100),
    `revenu mensuel (CHF)` = rnorm(100),
    `statut pro` = factor(sample(c("a", "b", "c"), 100, TRUE)),
    `a b` = runif(100, 1, 2),
    g = factor(sample(c("u", "`v`"), 100, TRUE)),
    check.names = FALSE
  )
  d$`mon y` <- d$y
  d
}

test_that("a non-syntactic variable is shown without its backticks", {
  skip_on_cran()
  d <- .nonsyn_data()
  fit <- lm(y ~ `revenu mensuel (CHF)` + `statut pro`, d)
  out <- capture.output(print(table_regression(fit)))
  expect_true(any(grepl("^ revenu mensuel \\(CHF\\) ", out)))
  # The factor is grouped under its header, with its reference row.
  expect_true(any(grepl("^ statut pro:", out)))
  expect_true(any(grepl("^   a \\(ref\\.\\)", out)))
  expect_false(any(grepl("`", out, fixed = TRUE)))
  # The identifiers keep R's names.
  long <- table_regression(fit, output = "long")
  expect_true("`revenu mensuel (CHF)`" %in% long$term)
  expect_true("`statut pro`b" %in% long$term)
})

test_that("interactions, transforms and the outcome drop the backticks; a level keeps its own", {
  skip_on_cran()
  d <- .nonsyn_data()
  fit <- lm(`mon y` ~ `a b` * g + log(`a b`), d)
  out <- capture.output(print(table_regression(fit)))
  expect_match(out[1L], "mon y", fixed = TRUE)
  expect_true(any(grepl("^ log\\(a b\\) ", out)))
  # The interaction heads its row with the bare names; the row composes
  # the bare name and the level.
  expect_true(any(grepl("^ a b \u00D7 g:", out)))
  expect_true(any(grepl("^   a b \u00D7 u ", out)))
  # A level written with backticks is data.
  expect_true(any(grepl("^   `v` \\(ref\\.\\)", out)))
  tab <- table_regression(fit, keep = "`a b`")
  expect_true(any(grepl("^ a b ", capture.output(print(tab)))))
})

test_that("labels name a non-syntactic variable bare or backticked", {
  skip_on_cran()
  d <- .nonsyn_data()
  fit <- lm(y ~ `revenu mensuel (CHF)` + `statut pro`, d)
  for (lab in list(
    c("revenu mensuel (CHF)" = "Revenu", "statut pro" = "Statut"),
    c("`revenu mensuel (CHF)`" = "Revenu", "`statut pro`" = "Statut")
  )) {
    expect_no_warning(
      out <- capture.output(print(
        table_regression(fit, labels = lab)
      ))
    )
    expect_true(any(grepl("^ Revenu ", out)))
    expect_true(any(grepl("^ Statut:", out)))
  }
  # A user label keeps its backticks.
  out <- capture.output(print(
    table_regression(fit, labels = c("revenu mensuel (CHF)" = "`Revenu`"))
  ))
  expect_true(any(grepl("^ `Revenu` ", out)))
})

test_that("the univariable screen fits and shows non-syntactic predictors", {
  skip_on_cran()
  d <- .nonsyn_data()
  out <- capture.output(print(table_regression_uv(
    d,
    outcome = "mon y",
    predictors = c("revenu mensuel (CHF)", "statut pro")
  )))
  expect_true(any(grepl("^ revenu mensuel \\(CHF\\) ", out)))
  expect_true(any(grepl("^ statut pro:", out)))
  expect_false(any(grepl("`", out, fixed = TRUE)))
})

test_that("the rich outputs show a non-syntactic variable without backticks", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- .nonsyn_data()
  fit <- lm(y ~ `revenu mensuel (CHF)` + `statut pro`, d)
  tt <- table_regression(fit, output = "tinytable")
  v <- trimws(tt@data[[1L]])
  expect_true("revenu mensuel (CHF)" %in% v)
  expect_true("statut pro:" %in% v)
})

test_that("the events of a non-syntactic factor are counted per level", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(
    yb = rbinom(100, 1, 0.5),
    `statut pro` = factor(sample(c("a", "b", "c"), 100, TRUE)),
    check.names = FALSE
  )
  fit <- glm(yb ~ `statut pro`, binomial, d)
  long <- table_regression(
    fit,
    show_columns = c("b", "n_events"),
    output = "long"
  )
  row <- long[long$term == "`statut pro`b", ]
  expect_identical(
    as.numeric(row$events_n),
    as.numeric(sum(d$`statut pro` == "b"))
  )
})

test_that("a name already backticked, empty or missing is not ticked again", {
  skip_on_cran()
  expect_identical(
    spicy:::.reg_tick_names(c(NA, "", "`a b`", "a b", "x")),
    c(NA, "", "`a b`", "`a b`", "x")
  )
})

test_that("a term of several columns is a block, named by its variable's label", {
  fit <- lm(mpg ~ poly(hp, 2) + wt, data = mtcars)
  rows <- function(...) {
    table_regression(
      fit,
      show_columns = "b",
      show_fit_stats = FALSE,
      ...
    )$Variable
  }
  expect_identical(rows()[2:4], c("poly(hp, 2):", "  1", "  2"))
  # The label of the variable, or of the term, names the header; a label
  # given to a coefficient names its row.
  expect_identical(rows(labels = c(hp = "Horsepower"))[2L], "Horsepower:")
  expect_identical(
    rows(labels = c("poly(hp, 2)" = "Power", "poly(hp, 2)2" = "Squared"))[2:4],
    c("Power:", "  1", "  Squared")
  )
  expect_identical(
    rows(factor_layout = "flat")[2:3],
    c("poly(hp, 2)1", "poly(hp, 2)2")
  )
})

test_that("the AME of the variable of a term of several columns heads its block", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  fit <- glm(am ~ poly(hp, 2) + wt, data = mtcars, family = binomial)
  tab <- function(...) {
    suppressWarnings(table_regression(fit, show_fit_stats = FALSE, ...))
  }
  out <- tab(show_columns = c("b", "ame"))
  expect_identical(
    out$Variable,
    c("(Intercept)", "poly(hp, 2):", "  1", "  2", "wt")
  )
  expect_match(out$AME[[2L]], "[0-9]")
  expect_false(any(nzchar(trimws(out$AME[3:4]))))
  # The machine outputs name the AME after its variable, as before.
  td <- broom::tidy(out)
  expect_setequal(td$term[td$estimate_type == "ame"], c("hp", "wt"))
  long <- tab(show_columns = c("b", "ame"), output = "long")
  expect_setequal(long$term[long$estimate_type == "ame"], c("hp", "wt"))
  # Flat: a row named after the term, above its columns.
  expect_identical(
    tab(show_columns = c("b", "ame"), factor_layout = "flat")$Variable[2:4],
    c("poly(hp, 2)", "poly(hp, 2)1", "poly(hp, 2)2")
  )
  # The AME alone: the empty columns leave, the AME keeps its row.
  expect_identical(
    tab(show_columns = c("ame", "ame_ci"))$Variable,
    c("poly(hp, 2)", "wt")
  )
  # `keep` matches the name the model gives.
  expect_identical(
    tab(show_columns = c("b", "ame"), keep = "^hp$")$Variable,
    c("(Intercept)", "poly(hp, 2)")
  )
})
