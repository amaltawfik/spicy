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
  # Fitted here, where its data are found: marginaleffects warns once per
  # session about a fit whose data it reads in the model frame.
  fit <- lm(mpg ~ wt + cyl + am, data = mt)
  raw <- spicy:::as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "se", "p", "ame")
  )$coefs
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
  expect_gt(m_a, 0L)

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

test_that("apply_keep_drop_filter – factor_refs cleaned when factor fully dropped", {
  aligned <- mk_aligned_for_filter()
  expect_true("cyl" %in% aligned$factor_refs$factor)
  out <- spicy:::apply_keep_drop_filter(aligned, drop = "^cyl")
  expect_false("cyl" %in% out$factor_refs$factor)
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
  # The terms' own table shows no p-value: its note says no adjustment.
  note <- attr(
    table_regression(fit, show_columns = "partial_f", p_adjust = "bonferroni"),
    "note"
  )
  expect_true(nzchar(note))
  expect_no_match(note, "adjusted", fixed = TRUE)
  # Nor does a table of effect sizes alone, which no star marks.
  note <- attr(
    table_regression(
      fit,
      show_columns = "partial_eta2",
      p_adjust = "holm",
      stars = TRUE
    ),
    "note"
  )
  expect_true(nzchar(note))
  expect_no_match(note, "adjusted", fixed = TRUE)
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

test_that("the adjustment sentence follows the p-values the table shows", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + qsec + factor(cyl), data = mtcars)
  note <- function(...) {
    attr(table_regression(fit, p_adjust = "holm", ...), "note")
  }
  said <- "P-values adjusted for 4 tests (Holm method)."
  expect_match(note(), said, fixed = TRUE)
  # Stars read the adjusted p-values: they show the family.
  expect_match(
    note(show_columns = c("b", "se"), stars = TRUE),
    said,
    fixed = TRUE
  )
  # Neither a p column nor stars: no sentence.
  for (sc in list(c("b", "se"), c("b", "partial_f"))) {
    txt <- note(show_columns = sc)
    expect_true(nzchar(txt))
    expect_no_match(txt, "adjusted", fixed = TRUE)
  }
})

test_that("the stars legend sits under a column the stars mark", {
  skip_on_cran()
  fit <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
  note <- function(sc, ..., model = fit) {
    attr(table_regression(model, show_columns = sc, stars = TRUE, ...), "note")
  }
  legend <- nb("p < .05")
  expect_match(note(c("b", "se")), legend, fixed = TRUE)
  expect_match(
    note(
      c("beta", "se"),
      standardized = "refit",
      model = lm(mpg ~ wt + hp, data = mtcars)
    ),
    legend,
    fixed = TRUE
  )
  # The term tests alone carry no star: no legend.
  expect_true(nzchar(note("partial_f")))
  expect_no_match(note("partial_f"), legend, fixed = TRUE)
  expect_no_match(note(c("partial_f", "p")), legend, fixed = TRUE)
})

test_that("the note counts the family of the p-values the table shows", {
  fit <- lm(mpg ~ factor(cyl) + wt + hp, data = mtcars)
  note <- function(sc) {
    attr(table_regression(fit, show_columns = sc, p_adjust = "holm"), "note")
  }
  # The term tests alone show no p-value and no star: no sentence.
  expect_true(nzchar(note("partial_f")))
  expect_no_match(note("partial_f"), "adjusted", fixed = TRUE)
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
  skip_if_not_installed("flextable", "0.9.10")
  before(first_col(
    table_regression(fit, order = "hp", output = "flextable")$body$dataset[[1L]]
  ))
})

test_that("order moves a multinomial term with its categories", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  # maxit: at nnet's default of 100 the fit stops on its iteration limit,
  # which the table discloses with a warning.
  mn <- nnet::multinom(
    factor(cyl) ~ wt + am,
    data = mtcars,
    trace = FALSE,
    maxit = 1000
  )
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


# ---- p_adj: the adjusted p-value beside the raw one ----------------------

test_that("p_adj shows the adjusted p beside the raw one in every engine", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  raw <- summary(fit)$coefficients[-1L, 4L]
  adj <- stats::p.adjust(raw, "holm")
  cols <- c("b", "p", "p_adj")
  # The cells pad with a figure space; the digits are compared.
  # The phantoms of the cells (R/cells_rich.R) as padding.
  digits_of <- function(x) gsub("[^0-9.<]", "", spicy:::.cell_marks_flat(x))
  df <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    output = "data.frame"
  )
  expect_identical(names(df)[5:7], c("B", "p", "p adj."))
  rows <- match(names(raw), df$variable)
  expect_false(anyNA(rows))
  expect_equal(unname(df$p[rows]), unname(raw), tolerance = 1e-10)
  expect_equal(unname(df[["p adj."]][rows]), unname(adj), tolerance = 1e-10)
  tb <- table_regression(fit, p_adjust = "holm", show_columns = cols)
  out <- capture.output(print(tb))
  hp <- out[grepl("^ hp ", out)]
  expect_length(hp, 1L)
  expect_match(hp, ".244", fixed = TRUE)
  expect_match(hp, ".488", fixed = TRUE)
  skip_if_not_installed("tinytable")
  tt <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    output = "tinytable"
  )
  expect_identical(tt@names, c("Variable", "B", "p", "p adj."))
  expect_identical(digits_of(tt@data[[3]][3:4]), c(".244", ".255"))
  expect_identical(digits_of(tt@data[[4]][3:4]), c(".488", ".488"))
  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    output = "flextable"
  )
  expect_identical(
    digits_of(ft$body$dataset[["p adj."]][3:4]),
    c(".488", ".488")
  )
  expect_identical(digits_of(ft$body$dataset[["p"]][3:4]), c(".244", ".255"))
  skip_if_not_installed("gt")
  g <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    output = "gt"
  )
  expect_true(all(c("p", "p adj.") %in% names(g[["_data"]])))
})

test_that("p_adj: the note says which column is adjusted, and how", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  note <- attr(
    table_regression(
      fit,
      p_adjust = "holm",
      show_columns = c("b", "p", "p_adj")
    ),
    "note"
  )
  expect_match(
    note,
    "p adj.: p-values adjusted for 3 tests (Holm method). p: unadjusted p-values of the coefficients.",
    fixed = TRUE
  )
  alone <- attr(
    table_regression(fit, p_adjust = "holm", show_columns = c("b", "p_adj")),
    "note"
  )
  expect_match(alone, "p adj.: p-values adjusted", fixed = TRUE)
  expect_no_match(alone, "unadjusted", fixed = TRUE)
  # Without the token the note is unchanged.
  plain <- attr(table_regression(fit, p_adjust = "holm"), "note")
  expect_match(
    plain,
    "P-values adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
  # The AME family keeps a sentence of its own beside p_adj.
  ame <- attr(
    table_regression(
      fit,
      p_adjust = "holm",
      show_columns = c("b", "p", "p_adj", "ame", "ame_p")
    ),
    "note"
  )
  expect_match(ame, "AME p-values adjusted for 3 tests", fixed = TRUE)
  # French: the header and the non-breaking spaces of the colons.
  withr::local_options(spicy.language = "fr")
  fr <- attr(
    table_regression(
      fit,
      p_adjust = "holm",
      show_columns = c("b", "p", "p_adj")
    ),
    "note"
  )
  expect_match(fr, "p aj.\u00A0: valeurs\u00A0p ajust", fixed = TRUE)
  expect_match(fr, "p\u00A0: valeurs\u00A0p des coefficients", fixed = TRUE)
})

test_that("p_unadjusted: long and tidy keep the raw p-value under p_adjust only", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  raw <- summary(fit)$coefficients[, 4L]
  adj <- raw
  adj[-1L] <- stats::p.adjust(raw[-1L], "holm")
  # The machine outputs do not depend on the display: p.value is the
  # adjusted value and p_unadjusted the raw one, p_adj shown or not.
  for (cols in list(c("b", "p"), c("b", "p", "p_adj"), c("b", "p_adj"))) {
    tb <- table_regression(fit, p_adjust = "holm", show_columns = cols)
    lg <- table_regression(
      fit,
      p_adjust = "holm",
      show_columns = cols,
      output = "long"
    )
    expect_identical(
      match("p_unadjusted", names(lg)),
      match("p.value", names(lg)) + 1L
    )
    b <- lg[lg$estimate_type == "B", ]
    expect_gt(nrow(b), 0L)
    expect_equal(b$p_unadjusted, unname(raw[b$term]), tolerance = 1e-10)
    expect_equal(b$p.value, unname(adj[b$term]), tolerance = 1e-10)
    td <- broom::tidy(tb)
    expect_identical(
      match("p_unadjusted", names(td)),
      match("p.value", names(td)) + 1L
    )
    expect_equal(td$p_unadjusted, unname(raw[td$term]), tolerance = 1e-10)
    expect_equal(td$p.value, unname(adj[td$term]), tolerance = 1e-10)
  }
  # Without an adjustment the column is absent, as in the descriptive tables.
  expect_false(
    "p_unadjusted" %in% names(table_regression(fit, output = "long"))
  )
  expect_false("p_unadjusted" %in% names(broom::tidy(table_regression(fit))))
})

test_that("p_adjust: the typed view records the adjustment on the adjusted column", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  m2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  raw1 <- summary(m1)$coefficients[, 4L]
  for (cols in list(c("b", "p"), c("b", "p", "p_adj"))) {
    st <- as_structured(table_regression(
      list(m1, m2),
      p_adjust = "holm",
      show_columns = cols
    ))
    target <- if ("p_adj" %in% cols) "p_adj" else "p"
    metas <- Filter(function(m) identical(m$token, target), st$col_meta)
    expect_length(metas, 2L)
    expect_identical(
      vapply(metas, `[[`, "", "p_adjust"),
      c("holm", "holm"),
      ignore_attr = TRUE
    )
    expect_identical(
      vapply(metas, `[[`, 1L, "p_adjust_m"),
      c(3L, 2L),
      ignore_attr = TRUE
    )
    m1_meta <- metas[[1L]]
    expect_length(m1_meta$p_unadjusted, nrow(st$body))
    rows <- match(names(raw1), st$body$.variable)
    expect_false(anyNA(rows))
    # The intercept, outside the family, has no adjusted cell beside p.
    expected <- unname(raw1)
    if (identical(target, "p_adj")) {
      expected[[1L]] <- NA_real_
    }
    expect_equal(m1_meta$p_unadjusted[rows], expected, tolerance = 1e-10)
    # The raw p column beside p_adj carries no adjustment.
    if (identical(target, "p_adj")) {
      raw_meta <- Filter(function(m) identical(m$token, "p"), st$col_meta)
      expect_null(raw_meta[[1L]]$p_adjust)
    }
  }
  plain <- as_structured(table_regression(m1))
  p_meta <- Filter(function(m) identical(m$token, "p"), plain$col_meta)
  expect_null(p_meta[[1L]]$p_adjust)
})

# The level of a row is also the category of a multinomial model or the
# equation of a selection model, beside another model, and the smooth term of
# a gam.
test_that("p_adjust: the typed view keeps the raw p-value of every row", {
  skip_on_cran()
  beside <- .class_fixture("lm")
  shown <- list(
    list(.class_fixture("multinom"), beside),
    list(.class_fixture("selection"), beside),
    .class_fixture("gam")
  )
  for (fit in shown) {
    raw <- as_structured(table_regression(fit))$body
    st <- as_structured(table_regression(fit, p_adjust = "holm"))
    p <- names(Filter(function(m) identical(m$token, "p"), st$col_meta))
    expect_gt(length(p), 0L)
    for (nm in p) {
      expect_gt(sum(!is.na(raw[[nm]])), 1L)
      expect_equal(st$col_meta[[nm]]$p_unadjusted, raw[[nm]], tolerance = 1e-12)
    }
  }
})

test_that("p_adj: stars follow the adjusted p-value", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  df <- table_regression(
    fit,
    p_adjust = "bonferroni",
    show_columns = c("b", "p", "p_adj"),
    stars = c("*" = 0.3),
    output = "data.frame"
  )
  out <- capture.output(print(table_regression(
    fit,
    p_adjust = "bonferroni",
    show_columns = c("b", "p", "p_adj"),
    stars = c("*" = 0.3)
  )))
  # hp: raw .244 < .3, adjusted .73 > .3: no star.
  hp <- out[grepl("^ hp ", out)]
  expect_length(hp, 1L)
  expect_no_match(hp, "*", fixed = TRUE)
})

test_that("p_adj is refused without p_adjust", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    table_regression(fit, show_columns = c("b", "p_adj")),
    "needs a `p_adjust` method",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("p_adj reaches the panels of a stack and the univariable screen", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + hp, data = mtcars)
  m2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  st <- table_regression(
    list(m1, m2),
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    layout = "stacked"
  )
  note <- attr(st, "note")
  expect_match(
    note,
    "p adj.: p-values adjusted within each model",
    fixed = TRUE
  )
  expect_match(note, "p: unadjusted p-values", fixed = TRUE)
  uv <- table_regression_uv(
    mtcars,
    mpg,
    c(wt, hp),
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    output = "data.frame"
  )
  expect_true(any(grepl("p adj.", names(uv), fixed = TRUE)))
})

test_that("p_adj: a row outside the adjusted family has no adjusted cell", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  raw <- summary(fit)$coefficients[, 4L]
  df <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    output = "data.frame"
  )
  icpt <- df$variable == "(Intercept)"
  expect_true(is.na(df[["p adj."]][icpt]))
  expect_equal(df$p[icpt], unname(raw[["(Intercept)"]]), tolerance = 1e-10)
  out <- capture.output(print(table_regression(
    fit,
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    stars = c("*" = raw[["(Intercept)"]] + 0.001)
  )))
  row <- out[grepl("^ \\(Intercept\\)", out)]
  expect_length(row, 1L)
  # The blank cell, after the raw p-value, and the star of that p-value.
  p_txt <- sub(
    "^0",
    "",
    formatC(raw[["(Intercept)"]], format = "f", digits = 3)
  )
  expect_match(row, paste0(p_txt, " *$"))
  expect_match(row, "*", fixed = TRUE)
  # The cut-points of an ordinal model, outside the family too.
  pol <- suppressMessages(MASS::polr(
    Sat ~ Infl + Type,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  ))
  d2 <- table_regression(
    pol,
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    output = "data.frame"
  )
  thr <- d2$variable %in% "Thresholds" & grepl("|", d2$level, fixed = TRUE)
  expect_identical(sum(thr), 2L)
  expect_true(all(is.na(d2[["p adj."]][thr])))
  expect_false(anyNA(d2$p[thr]))
  # The machine outputs keep no trace of the flag.
  lg <- table_regression(fit, p_adjust = "holm", output = "long")
  expect_false("p_in_family" %in% names(lg))
})

test_that("p_adj: every column of adjusted p-values says so", {
  skip_on_cran()
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  cols <- c("b", "p", "p_adj", "ame", "ame_p")
  df <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    output = "data.frame"
  )
  expect_identical(names(df)[5:9], c("B", "p", "p adj.", "AME", "p adj..2"))
  tb <- table_regression(fit, p_adjust = "holm", show_columns = cols)
  head <- capture.output(print(tb))[[3L]]
  expect_identical(
    lengths(regmatches(head, gregexpr("p adj.", head, fixed = TRUE))),
    2L
  )
  # column_labels renames them, and the note names each as it is headed.
  cl <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = cols,
    column_labels = c(p = "p (raw)", p_adj = "p (Holm)", ame_p = "AME p (Holm)")
  )
  note <- attr(cl, "note")
  expect_match(
    note,
    "p (Holm): p-values adjusted for 2 tests (Holm method). p (raw): unadjusted",
    fixed = TRUE
  )
  expect_match(note, "AME p-values adjusted for 2 tests", fixed = TRUE)
  expect_no_match(note, "p adj.", fixed = TRUE)
  expect_true(
    "AME p (Holm)" %in% names(as.data.frame(cl))
  )
  # Without p_adj, the AME column keeps its "p".
  plain <- table_regression(
    fit,
    p_adjust = "holm",
    show_columns = c("b", "p", "ame", "ame_p"),
    output = "data.frame"
  )
  expect_identical(names(plain)[5:8], c("B", "p", "AME", "p.2"))
})

test_that("p_adj: column_labels reach the note in French and in a stack", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + hp, data = mtcars)
  m2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  st <- table_regression(
    list(m1, m2),
    p_adjust = "holm",
    show_columns = c("b", "p", "p_adj"),
    column_labels = c(p_adj = "p (Holm)"),
    layout = "stacked"
  )
  expect_match(
    attr(st, "note"),
    "p (Holm): p-values adjusted within each model",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  fr <- attr(
    table_regression(
      m1,
      p_adjust = "holm",
      show_columns = c("b", "p", "p_adj"),
      column_labels = c(p_adj = "p (Holm)")
    ),
    "note"
  )
  expect_match(fr, "p (Holm)\u00A0: valeurs\u00A0p ajust", fixed = TRUE)
  expect_no_match(fr, "p aj.", fixed = TRUE)
})

test_that("a pattern that matches only exempt rows names their argument", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  pol <- suppressMessages(MASS::polr(
    Sat ~ Infl + Type,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  ))
  for (arg in c("order", "keep", "drop")) {
    w <- expect_warning(
      do.call(
        table_regression,
        stats::setNames(list(pol, c("Infl", "Low[|]Medium")), c("", arg))
      ),
      class = "spicy_no_match"
    )
    verb <- c(order = "move", keep = "select", drop = "remove")[[arg]]
    expect_match(
      conditionMessage(w),
      sprintf(
        "`%s` pattern \"Low[|]Medium\" matches only cut-points of an ordinal model, which `%s` does not %s.",
        arg,
        arg,
        verb
      ),
      fixed = TRUE
    )
    expect_match(conditionMessage(w), "`show_thresholds`", fixed = TRUE)
  }
  skip_if_not_installed("lme4")
  mm <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  w <- expect_warning(
    suppressMessages(table_regression(mm, order = "Subject")),
    class = "spicy_no_match"
  )
  expect_match(
    conditionMessage(w),
    "matches only random-effect rows",
    fixed = TRUE
  )
  expect_match(conditionMessage(w), "`show_re`", fixed = TRUE)
  # A pattern that matches nothing at all keeps the general warning.
  expect_warning(
    table_regression(pol, order = "nothing_here"),
    "matched no coefficient term",
    class = "spicy_no_match"
  )
})
