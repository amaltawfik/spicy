# Tests for the per-model coefficient transforms in
# R/regression_transform.R: p_adjust application + keep/drop filter.
# Phase 0c sub-step C5: migrated to apply_p_adjust_to_frame_coefs()
# after the legacy apply_p_adjust() was deleted.

mt <- mtcars
mt$cyl <- factor(mt$cyl)


# ============================================================================
# apply_p_adjust_to_frame_coefs – direct unit tests on the helper
# ============================================================================

mk_frame_coefs <- function(formula, model_id = "M1", data = mt, ...) {
  fit <- lm(formula, data = data)
  spicy:::as_regression_frame(fit, model_id = model_id, ...)$coefs
}

test_that("apply_p_adjust_to_frame_coefs – 'none' returns input unchanged", {
  coefs <- mk_frame_coefs(mpg ~ wt + cyl + am)
  out <- spicy:::apply_p_adjust_to_frame_coefs(coefs, "none")
  expect_identical(out, coefs)
})

test_that("apply_p_adjust_to_frame_coefs – empty / NULL inputs return unchanged", {
  empty <- mk_frame_coefs(mpg ~ wt + cyl + am)[0, ]
  expect_identical(
    spicy:::apply_p_adjust_to_frame_coefs(empty, "holm"),
    empty
  )
  expect_null(spicy:::apply_p_adjust_to_frame_coefs(NULL, "holm"))
})

test_that("apply_p_adjust_to_frame_coefs – bonferroni multiplies p by family size", {
  raw <- mk_frame_coefs(mpg ~ wt + cyl + am)
  out <- spicy:::apply_p_adjust_to_frame_coefs(raw, "bonferroni")

  # Family = B-rows, no intercept, no ref, no NA
  fam <- raw$estimate_type == "B" &
    raw$term != "(Intercept)" &
    !raw$is_ref &
    !is.na(raw$p_value)
  m <- sum(fam)
  expect_equal(
    out$p_value[fam],
    pmin(1, raw$p_value[fam] * m),
    tolerance = 1e-12
  )
  # Intercept and reference rows untouched
  intercept_mask <- raw$term == "(Intercept)"
  expect_equal(out$p_value[intercept_mask], raw$p_value[intercept_mask])
  expect_equal(out$p_value[raw$is_ref], raw$p_value[raw$is_ref])
})

test_that("apply_p_adjust_to_frame_coefs – holm respects monotonicity within family", {
  raw <- mk_frame_coefs(mpg ~ wt + cyl + am + hp + disp, data = mtcars)
  out <- spicy:::apply_p_adjust_to_frame_coefs(raw, "holm")
  fam <- out$estimate_type == "B" &
    out$term != "(Intercept)" &
    !out$is_ref
  p_sorted <- sort(raw$p_value[fam])
  adj_sorted <- stats::p.adjust(p_sorted, method = "holm")
  expect_true(all(diff(adj_sorted) >= 0))
})

test_that("apply_p_adjust_to_frame_coefs – adjusts B and AME independently", {
  skip_if_not_installed("marginaleffects")
  raw <- mk_frame_coefs(
    mpg ~ wt + cyl + am,
    show_columns = c("b", "se", "p", "ame")
  )
  out <- spicy:::apply_p_adjust_to_frame_coefs(raw, "bonferroni")

  # B family
  b_fam <- raw$estimate_type == "B" &
    raw$term != "(Intercept)" &
    !raw$is_ref
  m_b <- sum(b_fam & !is.na(raw$p_value))
  # AME family (independent). The legacy used "AME" (uppercase); the
  # schema validator accepts both "AME" and "ame" during the strangler
  # phase. Filter on either token.
  a_fam <- raw$estimate_type %in%
    c("AME", "ame") &
    raw$term != "(Intercept)" &
    !raw$is_ref
  m_a <- sum(a_fam & !is.na(raw$p_value))

  expect_equal(
    out$p_value[b_fam & !is.na(raw$p_value)],
    pmin(1, raw$p_value[b_fam & !is.na(raw$p_value)] * m_b),
    tolerance = 1e-12
  )
  if (m_a > 0L) {
    expect_equal(
      out$p_value[a_fam & !is.na(raw$p_value)],
      pmin(1, raw$p_value[a_fam & !is.na(raw$p_value)] * m_a),
      tolerance = 1e-12
    )
  }
})


# ============================================================================
# apply_keep_drop_filter – direct unit tests
# Phase 0c C5: aligned object now produced by align_frames(); the
# filter consumes the same aligned shape (legacy column names preserved
# inside the aligned object as an internal contract).
# ============================================================================

mk_aligned_for_filter <- function() {
  fr <- list(spicy:::as_regression_frame(
    lm(mpg ~ wt + cyl + am + hp, data = mt),
    model_id = "M1"
  ))
  spicy:::align_frames(fr, model_ids = "M1")
}

test_that("apply_keep_drop_filter – NULL/NULL returns input unchanged", {
  aligned <- mk_aligned_for_filter()
  out <- spicy:::apply_keep_drop_filter(aligned)
  expect_identical(out$coefs_aligned, aligned$coefs_aligned)
  expect_identical(out$term_order, aligned$term_order)
})

test_that("apply_keep_drop_filter – keep regex whitelists matching terms", {
  aligned <- mk_aligned_for_filter()
  out <- spicy:::apply_keep_drop_filter(aligned, keep = "^wt$")
  # The intercept is exempt from keep/drop (governed by show_intercept
  # alone), so it survives alongside the kept predictor.
  expect_setequal(unique(out$coefs_aligned$term), c("(Intercept)", "wt"))
  expect_setequal(out$term_order, c("(Intercept)", "wt"))
})

test_that("apply_keep_drop_filter – keep with multiple patterns combines OR", {
  aligned <- mk_aligned_for_filter()
  out <- spicy:::apply_keep_drop_filter(aligned, keep = c("^wt$", "^hp$"))
  expect_setequal(
    unique(out$coefs_aligned$term),
    c("(Intercept)", "wt", "hp")
  )
})

test_that("apply_keep_drop_filter – keep '^cyl' grabs the whole factor group", {
  aligned <- mk_aligned_for_filter()
  out <- spicy:::apply_keep_drop_filter(aligned, keep = "^cyl")
  surviving <- unique(out$coefs_aligned$term)
  expect_true(all(c("cyl4", "cyl6", "cyl8") %in% surviving))
  expect_false("wt" %in% surviving)
})

test_that("apply_keep_drop_filter – drop regex removes matching terms", {
  aligned <- mk_aligned_for_filter()
  out <- spicy:::apply_keep_drop_filter(aligned, drop = "^cyl")
  surviving <- unique(out$coefs_aligned$term)
  expect_false(any(grepl("^cyl", surviving)))
  expect_true("wt" %in% surviving)
  expect_true("(Intercept)" %in% surviving)
})

test_that("apply_keep_drop_filter – intercept rows are exempt from keep/drop", {
  aligned <- mk_aligned_for_filter()
  # Intercepts are shown/hidden by `show_intercept` alone: a drop
  # pattern cannot remove them, and a keep pattern that matches a
  # predictor name never captures a univariable-screen intercept keyed
  # "<pred>: (Intercept)".
  out <- spicy:::apply_keep_drop_filter(
    aligned,
    drop = "^\\(Intercept\\)$"
  )
  expect_true("(Intercept)" %in% out$coefs_aligned$term)
  expect_setequal(
    setdiff(unique(aligned$coefs_aligned$term), "(Intercept)"),
    setdiff(unique(out$coefs_aligned$term), "(Intercept)")
  )
})

test_that("apply_keep_drop_filter – factor_ref_levels cleaned when factor fully dropped", {
  aligned <- mk_aligned_for_filter()
  expect_true("cyl" %in% names(aligned$factor_ref_levels))
  out <- spicy:::apply_keep_drop_filter(aligned, drop = "^cyl")
  expect_false("cyl" %in% names(out$factor_ref_levels))
})


# ============================================================================
# table_regression – end-to-end with p_adjust + keep + drop
# (Unchanged – these tests exercise the full pipeline regardless of
# whether the internal path is legacy or frame-based.)
# ============================================================================

test_that("table_regression – p_adjust = 'bonferroni' multiplies p, footer notes it", {
  fit <- lm(mpg ~ wt + cyl + am + hp, data = mtcars)
  raw <- table_regression(fit)
  adj <- table_regression(fit, p_adjust = "bonferroni")
  td_raw <- broom::tidy(raw)
  td_adj <- broom::tidy(adj)
  m <- nrow(td_raw[
    td_raw$estimate_type == "B" &
      !td_raw$is_intercept &
      !is.na(td_raw$p.value),
  ])
  b_raw <- td_raw[td_raw$estimate_type == "B" & !td_raw$is_intercept, ]
  b_adj <- td_adj[td_adj$estimate_type == "B" & !td_adj$is_intercept, ]
  expect_equal(b_adj$p.value, pmin(1, b_raw$p.value * m), tolerance = 1e-12)
  expect_match(
    attr(adj, "note"),
    sprintf("P-values adjusted for %d tests (Bonferroni method).", m),
    fixed = TRUE
  )
})

test_that("table_regression – invalid p_adjust errors spicy_invalid_input", {
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, p_adjust = "foo"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, p_adjust = c("holm", "BH")),
    class = "spicy_invalid_input"
  )
})

test_that("table_regression – keep filter shows only matching coefs", {
  fit <- lm(mpg ~ wt + cyl + am + hp, data = mt)
  out <- table_regression(fit, keep = "^wt$")
  surviving_terms <- broom::tidy(out)$term
  # The intercept is exempt from keep/drop (show_intercept governs it).
  expect_setequal(surviving_terms, c("(Intercept)", "wt"))
  expect_false(any(grepl("cyl|am|hp", out$Variable)))
  out_noint <- table_regression(fit, keep = "^wt$", show_intercept = FALSE)
  expect_setequal(broom::tidy(out_noint)$term, "wt")
})

test_that("table_regression – drop filter hides matching coefs", {
  fit <- lm(mpg ~ wt + cyl + am + hp, data = mt)
  out <- table_regression(fit, drop = "^cyl")
  expect_false(any(grepl("^  [468]$", out$Variable)))
  expect_false("cyl:" %in% out$Variable)
  expect_true("wt" %in% out$Variable)
  expect_true("am" %in% out$Variable)
})

test_that("table_regression – keep and drop are mutually exclusive", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  expect_error(
    table_regression(fit, keep = "wt", drop = "cyl"),
    class = "spicy_invalid_input"
  )
})

test_that("table_regression – p_adjust runs BEFORE keep filter (full family)", {
  fit <- lm(mpg ~ wt + cyl + am, data = mt)
  out <- table_regression(fit, p_adjust = "bonferroni", keep = "^wt$")
  td <- broom::tidy(out)
  expect_setequal(unique(td$term), c("(Intercept)", "wt"))
  raw <- table_regression(fit)
  td_raw <- broom::tidy(raw)
  raw_p_wt <- td_raw$p.value[
    td_raw$term == "wt" &
      td_raw$estimate_type == "B"
  ]
  expect_equal(
    td$p.value[td$estimate_type == "B" & td$term == "wt"],
    pmin(1, raw_p_wt * 4),
    tolerance = 1e-12
  )
})

test_that("table_regression – keep / drop validation: empty / NA / non-character", {
  fit <- lm(mpg ~ wt, data = mt)
  expect_error(
    table_regression(fit, keep = character(0)),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, drop = NA_character_),
    class = "spicy_invalid_input"
  )
  expect_error(table_regression(fit, keep = 1L), class = "spicy_invalid_input")
})

test_that("table_regression – a keep / drop pattern that is no regular expression", {
  fit <- lm(mpg ~ wt, data = mt)
  err <- expect_error(
    table_regression(fit, keep = "("),
    class = "spicy_invalid_input"
  )
  expect_identical(rlang::call_name(conditionCall(err)), "table_regression")
  expect_error(
    table_regression(fit, drop = c("^wt$", "[")),
    class = "spicy_invalid_input"
  )
  # An escaped parenthesis is a pattern.
  expect_no_error(table_regression(fit, keep = "^wt\\(?"))
})


# ============================================================================
# Phase 3 matrix – rd-core:p-adjust-methods-default
# ============================================================================

test_that("every p_adjust method equals stats::p.adjust over the slope family", {
  # rd-core:p-adjust-methods-default. The family is the non-intercept,
  # non-reference coefficient rows; the intercept keeps its raw p.
  fit <- lm(mpg ~ wt + cyl, data = mt)
  raw_p <- summary(fit)$coefficients[, 4]
  slope_terms <- c("wt", "6", "8")
  for (m in c("holm", "hochberg", "hommel", "bonferroni", "BH", "BY", "fdr")) {
    out <- table_regression(fit, p_adjust = m)
    s <- as_structured(out)
    b <- s$body
    shown <- b$p[match(slope_terms, trimws(b$Variable))]
    expect_equal(
      shown,
      unname(stats::p.adjust(raw_p[-1], method = if (m == "fdr") "BH" else m)),
      tolerance = 1e-12,
      info = m
    )
    # Intercept is outside the family: raw p preserved
    expect_equal(
      b$p[trimws(b$Variable) == "(Intercept)"],
      unname(raw_p[1]),
      tolerance = 1e-12,
      info = m
    )
  }
  # "none" is the formals default and leaves every p untouched
  expect_identical(formals(table_regression)$p_adjust, "none")
  s0 <- as_structured(table_regression(fit))
  expect_equal(
    s0$body$p[match(slope_terms, trimws(s0$body$Variable))],
    unname(raw_p[-1]),
    tolerance = 1e-12
  )
})


# ---- keep / drop: dead-pattern warning (spicy_no_match) -------------------

test_that("a keep / drop pattern matching no term warns spicy_no_match", {
  fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  # The classic mistake: a display label instead of a term name --
  # the drop is inert and, without the warning, invisible.
  expect_warning(
    out <- table_regression(fit, drop = "Cylindree"),
    class = "spicy_no_match"
  )
  # The inert drop leaves the table identical to the unfiltered one.
  expect_identical(
    as.data.frame(out),
    as.data.frame(table_regression(fit))
  )
  # Real term names stay silent, keep side included.
  expect_no_warning(table_regression(fit, drop = "factor[(]cyl[)]"))
  expect_no_warning(table_regression(fit, keep = "wt"))
  expect_warning(
    table_regression(fit, keep = c("wt", "Poids")),
    class = "spicy_no_match"
  )

  # A regex metacharacter survives into the message. `shQuote()` pasted
  # the backslash raw and the condition formatter then ate it, so a user
  # who wrote `keep = "\\bnope\\b"` was told that "nope" matched no term
  # -- a pattern they had not written. `.quote_val()` escapes it, so the
  # message carries the escaped form and the reader is shown the pattern
  # they typed.
  cond <- tryCatch(
    {
      table_regression(fit, keep = "\\bnope\\b")
      NULL
    },
    warning = function(w) w
  )
  expect_s3_class(cond, "spicy_no_match")
  expect_true(grepl(
    encodeString("\\bnope\\b", quote = "\""),
    conditionMessage(cond),
    fixed = TRUE
  ))

  # The message lists the first twelve terms, then an ellipsis.
  d <- data.frame(y = rnorm(39), g = factor(rep(letters[1:13], 3)))
  w <- expect_warning(
    table_regression(lm(y ~ g, data = d), keep = "nope"),
    class = "spicy_no_match"
  )
  expect_match(conditionMessage(w), "\"(Intercept)\", \"ga\",", fixed = TRUE)
  expect_match(conditionMessage(w), "\"gk\", ...", fixed = TRUE)
  expect_no_match(conditionMessage(w), "\"gl\"", fixed = TRUE)
})


test_that("keep / drop filters on term names, never on display labels", {
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  # Relabeling does not shield a term from a filter on its term name.
  out <- table_regression(fit, labels = c(wt = "Poids"), drop = "^wt$")
  td <- broom::tidy(out)
  expect_false(any(td$term == "wt"))
  expect_true(any(td$term == "hp"))
})


# ---- p_adjust: a term-level test counts once per term ---------------------

term_test_p <- function(tb, type) {
  td <- broom::tidy(tb)
  td <- td[td$estimate_type == type, ]
  stats::setNames(td$p.value, td$term)
}

test_that("p_adjust counts the partial F of a factor once, as car::Anova", {
  skip_if_not_installed("car")
  fit <- lm(mpg ~ factor(cyl) + wt + hp, data = mtcars)
  raw <- car::Anova(fit, type = 2)[["Pr(>F)"]][1:3]
  raw_b <- summary(fit)$coefficients[-1, 4]
  for (m in c("holm", "bonferroni")) {
    tb <- table_regression(
      fit,
      show_columns = c("b", "p", "partial_f"),
      p_adjust = m
    )
    # Three tests: the factor's two rows carry the same adjusted value.
    expect_equal(
      unname(term_test_p(tb, "partial_f")),
      stats::p.adjust(raw, m)[c(1, 1, 2, 3)],
      tolerance = 1e-12,
      info = m
    )
    # The coefficients keep their own family of four.
    expect_equal(
      unname(term_test_p(tb, "B")[-1]),
      unname(stats::p.adjust(raw_b, m)),
      tolerance = 1e-12,
      info = m
    )
  }
  # The oracle of the report: Holm on three tests, not four.
  tb <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_f"),
    p_adjust = "holm"
  )
  expect_equal(
    unname(term_test_p(tb, "partial_f")[c(1, 3, 4)]),
    c(0.1272254, 0.0004325, 0.1272254),
    tolerance = 1e-5
  )
})

test_that("a factor of five levels and a poly() term count once each", {
  skip_if_not_installed("car")
  d <- mtcars
  d$g <- factor(rep(1:5, length.out = 32))
  fit <- lm(mpg ~ g + poly(hp, 2) + wt, data = d)
  raw <- car::Anova(fit, type = 2)[["Pr(>F)"]][1:3]
  tb <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_f"),
    p_adjust = "holm"
  )
  expect_equal(
    unname(term_test_p(tb, "partial_f")),
    stats::p.adjust(raw, "holm")[c(1, 1, 1, 1, 2, 2, 3)],
    tolerance = 1e-12
  )
})

test_that("two terms with the same F stay two tests", {
  # A balanced 2 x 2 design gives `a` and `b` the same test, to the last
  # bit on some platforms and not on others: the terms are told apart by
  # their name, never by their values.
  d <- data.frame(
    a = rep(c(0, 0, 1, 1), 3),
    b = rep(c(0, 1, 0, 1), 3),
    y = rep(c(1, 2, 2, 3), 3) + rep(c(0.1, -0.1, 0), each = 4)
  )
  fit <- lm(y ~ a + b, data = d)
  raw <- anova(fit)[["Pr(>F)"]][1:2]
  expect_equal(raw[1], raw[2], tolerance = 1e-10)
  tb <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_f"),
    p_adjust = "bonferroni"
  )
  expect_equal(
    unname(term_test_p(tb, "partial_f")),
    2 * raw,
    tolerance = 1e-12
  )
  note <- attr(
    table_regression(fit, show_columns = "partial_f", p_adjust = "bonferroni"),
    "note"
  )
  expect_match(note, "adjusted for 2 tests", fixed = TRUE)
})

test_that("an ns() term beside a factor counts once each", {
  skip_if_not_installed("car")
  fit <- lm(mpg ~ factor(cyl) + splines::ns(disp, 3) + wt, data = mtcars)
  raw <- car::Anova(fit, type = 2)[["Pr(>F)"]][1:3]
  tb <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_f"),
    p_adjust = "holm"
  )
  expect_equal(
    unname(term_test_p(tb, "partial_f")),
    stats::p.adjust(raw, "holm")[c(1, 1, 2, 2, 2, 3)],
    tolerance = 1e-12
  )
})

test_that("the partial chi-square of a mixed model counts once per term", {
  skip_if_not_installed("car")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$g <- factor(rep(1:4, length.out = nrow(d)))
  fit <- lme4::lmer(Reaction ~ Days + g + (1 | Subject), data = d)
  raw <- car::Anova(fit, type = 2)[["Pr(>Chisq)"]]
  tb <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    p_adjust = "bonferroni"
  )
  expect_equal(
    unname(term_test_p(tb, "partial_chi2")),
    stats::p.adjust(raw, "bonferroni")[c(1, 2, 2, 2)],
    tolerance = 1e-8
  )
})

test_that("the note counts the terms when it reports the term tests", {
  fit <- lm(mpg ~ factor(cyl) + wt + hp, data = mtcars)
  note <- function(sc) {
    attr(table_regression(fit, show_columns = sc, p_adjust = "holm"), "note")
  }
  # The term tests alone: three terms.
  expect_match(note("partial_f"), "adjusted for 3 tests", fixed = TRUE)
  # Beside the coefficients, the note counts the coefficients' family.
  expect_match(
    note(c("b", "p", "partial_f")),
    "adjusted for 4 tests",
    fixed = TRUE
  )
})


# ============================================================================
# order
# ============================================================================

# The variables of the coefficient rows of a table, in display order, one
# per row (a factor's header and levels repeat its name).
order_vars <- function(tb) {
  b <- as_structured(tb)$body
  b$.variable[b$.row_role != "fit_stat"]
}

test_that("order puts the selected terms first, the others in model order", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + factor(cyl) + hp + qsec, data = mtcars)
  tb <- table_regression(fit, order = c("hp", "cyl"))
  expect_identical(
    unique(order_vars(tb)),
    c("(Intercept)", "hp", "factor(cyl)", "wt", "qsec")
  )
  # The factor moves whole, header and reference row included.
  v <- order_vars(tb)
  expect_identical(v[3:6], rep("factor(cyl)", 4L))
  # keep and drop are untouched, and the machine outputs follow.
  long <- table_regression(fit, order = c("hp", "cyl"), output = "long")
  expect_identical(
    unique(long$term),
    c(
      "(Intercept)",
      "hp",
      "factor(cyl)4",
      "factor(cyl)6",
      "factor(cyl)8",
      "wt",
      "qsec"
    )
  )
  df <- table_regression(fit, order = c("hp", "cyl"), output = "data.frame")
  expect_identical(unique(df$variable[df$.row_role != "fit_stat"]), unique(v))
})

test_that("order: a term selected by several patterns takes the first", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  tb <- table_regression(fit, order = c("qsec", "^(hp|qsec)$"))
  expect_identical(order_vars(tb), c("(Intercept)", "qsec", "hp", "wt"))
  # Within one pattern, the order of the model.
  tb <- table_regression(fit, order = "^(qsec|hp)$")
  expect_identical(order_vars(tb), c("(Intercept)", "hp", "qsec", "wt"))
})

test_that("order leaves the intercept where intercept_position puts it", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  tb <- table_regression(fit, order = "qsec", intercept_position = "last")
  expect_identical(order_vars(tb), c("qsec", "wt", "hp", "(Intercept)"))
  # A pattern that selects the intercept and other terms orders the others.
  tb <- table_regression(fit, order = c("q", "."))
  expect_identical(order_vars(tb), c("(Intercept)", "qsec", "wt", "hp"))
  # The intercept alone is refused.
  expect_error(
    table_regression(fit, order = "Intercept"),
    class = "spicy_invalid_input"
  )
})

test_that("order: a pattern that selects nothing is told as under keep", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  expect_warning(
    table_regression(fit, order = c("hp", "zzz")),
    class = "spicy_no_match"
  )
  expect_error(
    suppressWarnings(table_regression(fit, order = "(")),
    class = "spicy_invalid_input"
  )
  # Judged on the rows before `keep` filters them: a term `keep` removes
  # is still a term of the table.
  expect_no_warning(table_regression(fit, keep = "wt", order = "hp"))
  tb <- table_regression(fit, drop = "hp", order = "qsec")
  expect_identical(order_vars(tb), c("(Intercept)", "qsec", "wt"))
})

test_that("order is validated like keep", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  for (bad in list(character(0), NA_character_, "", 1L)) {
    expect_error(
      table_regression(fit, order = bad),
      class = "spicy_invalid_input"
    )
  }
  expect_warning(
    table_regression(fit, show_columns = "none", order = "hp"),
    class = "spicy_ignored_arg"
  )
})

test_that("order renders the same rows in every engine", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  first_col <- function(x) {
    x <- as.character(unlist(x))
    c(
      hp = match(TRUE, grepl("^\\s*hp", x)),
      wt = match(TRUE, grepl("^\\s*wt", x))
    )
  }
  before <- function(pos) {
    expect_false(anyNA(pos))
    expect_lt(pos[["hp"]], pos[["wt"]])
  }
  tb <- table_regression(fit, order = "hp")
  before(first_col(tb$Variable))
  out <- capture.output(print(tb))
  before(first_col(out))
  skip_if_not_installed("tinytable")
  before(first_col(table_regression(
    fit,
    order = "hp",
    output = "tinytable"
  )@data[[1L]]))
  skip_if_not_installed("gt")
  before(first_col(table_regression(fit, order = "hp", output = "gt")[[
    "_data"
  ]][[1L]]))
  skip_if_not_installed("flextable")
  before(first_col(
    table_regression(fit, order = "hp", output = "flextable")$body$dataset[[1L]]
  ))
})

test_that("order moves a multinomial term with its categories", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  mn <- nnet::multinom(factor(cyl) ~ wt + am, data = mtcars, trace = FALSE)
  # In rows, beside another model: the categories of `am` move under it,
  # and the multinomial intercepts stay where they were.
  v <- order_vars(table_regression(list(fit, mn), order = "am"))
  v <- v[c(TRUE, v[-1L] != v[-length(v)])]
  expect_identical(v[1:2], c("(Intercept)", "am"))
  expect_identical(utils::tail(v, 2L), c("(Intercept)", "wt"))
  # Alone, its categories in columns: the rows and the long output follow.
  expect_identical(
    order_vars(table_regression(mn, order = "am")),
    c("(Intercept)", "am", "wt")
  )
  long <- table_regression(mn, order = "am", output = "long")
  expect_identical(
    long$term,
    c("6: (Intercept)", "8: (Intercept)", "6: am", "8: am", "6: wt", "8: wt")
  )
})

test_that("order reorders within a component block, its intercept first", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  set.seed(11)
  d <- data.frame(x = rnorm(200), z = rnorm(200))
  d$y <- rpois(200, exp(0.5 + 0.2 * d$x)) * rbinom(200, 1, 0.7)
  fit <- pscl::zeroinfl(y ~ x + z | x + z, data = d)
  long <- table_regression(fit, order = "z", output = "long")
  expect_identical(
    long$term,
    c(
      "(Intercept)",
      "z",
      "x",
      "Zero-inflation::(Intercept)",
      "Zero-inflation::z",
      "Zero-inflation::x"
    )
  )
})

test_that("order leaves the random effects in place", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(
    Reaction ~ Days + I(Days^2) + (1 | Subject),
    data = lme4::sleepstudy
  )
  tb <- suppressMessages(table_regression(fit, order = "I\\(Days"))
  v <- unique(order_vars(tb))
  expect_identical(v[1:3], c("(Intercept)", "I(Days^2)", "Days"))
  # A random effect is no term `order` can select.
  expect_warning(
    suppressMessages(table_regression(fit, order = "Subject")),
    class = "spicy_no_match"
  )
})

test_that("order moves a univariable fit with its intercept", {
  skip_on_cran()
  tb <- table_regression_uv(
    mtcars,
    mpg,
    c(wt, qsec, hp),
    order = "hp",
    show_intercept = TRUE
  )
  b <- as_structured(tb)$body
  b <- b[b$.row_role != "fit_stat", , drop = FALSE]
  expect_identical(
    b$.variable,
    c(
      "hp: (Intercept)",
      "hp",
      "wt: (Intercept)",
      "wt",
      "qsec: (Intercept)",
      "qsec",
      "(Intercept)"
    )
  )
})

test_that("order in a stacked table: each panel, checked once for all", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + hp, data = mtcars)
  m2 <- lm(mpg ~ qsec + hp, data = mtcars)
  long <- table_regression(
    list(A = m1, B = m2),
    layout = "stacked",
    order = "hp",
    output = "long"
  )
  expect_identical(
    long$term[long$model_id == "B"],
    c("(Intercept)", "hp", "qsec")
  )
  # A pattern one panel matches is not dead.
  expect_no_warning(
    table_regression(list(A = m1, B = m2), layout = "stacked", order = "wt")
  )
  expect_warning(
    table_regression(list(A = m1, B = m2), layout = "stacked", order = "zz"),
    class = "spicy_no_match"
  )
  expect_error(
    table_regression(list(A = m1, B = m2), layout = "stacked", order = "Int"),
    class = "spicy_invalid_input"
  )
})

test_that("order is refused by table_regression_outcomes()", {
  skip_on_cran()
  expect_error(
    table_regression_outcomes(mtcars, c(mpg, qsec), wt, order = "wt"),
    class = "spicy_invalid_input"
  )
})
