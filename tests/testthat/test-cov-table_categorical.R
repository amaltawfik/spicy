# Coverage tests for R/table_categorical.R
# These exercise paths not hit by tests/testthat/test-table_categorical.R:
#   - .assoc_label() ordinal labels + identity passthrough
#   - .resolve_assoc_measures() NULL / non-character / bad-value branches
#   - parse_stats() note-text fallback for a single-level select variable
#     (fmt_p / fmt_v NA cells)
#   - one-way gt center/right alignment branches
#   - flextable output ignoring `word_path` (classed warning, no file)
#   - make_report_wide* skip-empty-label paths

# ---- .assoc_label(): ordinal labels and identity fallback -----------------

test_that(".assoc_label returns the documented ASCII labels", {
  expect_equal(spicy:::.assoc_label("tau_c"), "Stuart's Tau-c")
  expect_equal(spicy:::.assoc_label("somers_d"), "Somers' D")
  expect_equal(spicy:::.assoc_label("lambda"), "Lambda")
  # Unknown key falls through to the identity arm (display-only helper;
  # the public function validates measures before this is reached).
  expect_equal(spicy:::.assoc_label("not_a_measure"), "not_a_measure")
})

test_that("ordinal assoc_measure values produce their column names end-to-end", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )
  # The data.frame output names the column after the measure; the long
  # output names it `es_value` and reports the measure as a key.
  for (m in c("tau_c", "somers_d", "lambda")) {
    wide <- table_categorical(
      df,
      "v1",
      "grp",
      labels = c(v1 = "V1"),
      assoc_measure = m,
      output = "data.frame"
    )
    expect_true(spicy:::.assoc_label(m) %in% names(wide))
    long <- table_categorical(
      df,
      "v1",
      "grp",
      labels = c(v1 = "V1"),
      assoc_measure = m,
      output = "long"
    )
    expect_true("es_value" %in% names(long))
    expect_identical(unique(long$es_type), m)
  }
})

# ---- .resolve_assoc_measures(): input-shape branches ----------------------

test_that("assoc_measure = NULL defaults to auto resolution", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = c("Oui", "Non", "Oui", "Non", "Oui", "Non")
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "V1"),
    assoc_measure = NULL,
    output = "long"
  )
  # 2x2 -> auto picks phi
  expect_identical(unique(out$es_type), "phi")
})

test_that("non-character assoc_measure is rejected", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    v1 = c("x", "y", "x", "y")
  )
  expect_error(
    table_categorical(df, "v1", "grp", assoc_measure = 1, output = "long"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical(df, "v1", "grp", assoc_measure = 1, output = "long"),
    "must be a character string"
  )
})

test_that("named assoc_measure with an unrecognized value errors clearly", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    v1 = c("x", "y", "x", "y")
  )
  expect_error(
    table_categorical(
      df,
      "v1",
      "grp",
      assoc_measure = c(v1 = "bogus"),
      output = "long"
    ),
    "value\\(s\\) not recognized"
  )
})

test_that("unnamed positional assoc_measure with a bad value errors clearly", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    v1 = c("x", "y", "x", "y"),
    v2 = c("p", "q", "p", "q")
  )
  # length matches select (2) so it takes the positional branch, then the
  # bad value is caught.
  expect_error(
    table_categorical(
      df,
      c("v1", "v2"),
      "grp",
      assoc_measure = c("phi", "bogus"),
      output = "long"
    ),
    "value\\(s\\) not recognized"
  )
})

# ---- parse_stats() note fallback: single-level select variable ------------

test_that("single-level select variable yields NA stats (note fallback)", {
  # A select variable with a single observed level makes the internal
  # cross_tab() omit the numeric p_value / assoc_value attrs, so
  # parse_stats() falls through to the note-text fallback. With no note
  # to parse, p and the association measure resolve to NA.
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = factor(rep("only", 6))
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "V1"),
    output = "long"
  )
  expect_true("p.value" %in% names(out))
  expect_true(all(is.na(out$p.value)))
  expect_true("es_value" %in% names(out))
  expect_true(all(is.na(out$es_value)))
  # The requested measure is reported even where its value is NA.
  expect_identical(unique(out$es_type), "cramer_v")
})

test_that("single-level select variable renders undefined p / assoc cells (default)", {
  # Nothing to compare: the variable row shows the undefined mark in the
  # p and measure cells (fmt_stat() in the report-wide path), the level
  # row stays blank. Both were blank.
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B", "A", "B")),
    v1 = factor(rep("only", 6))
  )
  out <- table_categorical(
    df,
    "v1",
    "grp",
    labels = c(v1 = "V1"),
    output = "default"
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  mark <- spicy:::spicy_str("cell_undefined")
  head <- disp$Variable == "V1"
  expect_identical(disp$p[head], mark)
  expect_identical(disp[["V"]][head], mark)
  expect_true(all(disp$p[!head] == ""))
  expect_true(all(disp[["V"]][!head] == ""))
})

# ---- one-way gt alignment branches ----------------------------------------

test_that("one-way gt output honors align = 'center' and 'right'", {
  skip_if_not_installed("gt")
  g_center <- table_categorical(
    sochealth,
    select = smoking,
    output = "gt",
    align = "center"
  )
  g_right <- table_categorical(
    sochealth,
    select = smoking,
    output = "gt",
    align = "right"
  )
  expect_s3_class(g_center, "gt_tbl")
  expect_s3_class(g_right, "gt_tbl")

  # gt stores per-column horizontal alignment in its internal `_boxhead`
  # table (var -> column_align). Verify the center vs right branches in
  # the one-way gt path (R/table_categorical.R lines ~1282-1290) actually
  # produce *different* alignments on the numeric columns, so the test is
  # not a no-op that would pass under a broken alignment branch.
  align_for <- function(g) {
    bh <- g[["_boxhead"]]
    stats::setNames(as.character(bh$column_align), as.character(bh$var))
  }
  ac <- align_for(g_center)
  ar <- align_for(g_right)

  # The numeric columns ("n" and "pct") must both be present in each fit.
  expect_true(all(c("n", "pct") %in% names(ac)))
  expect_true(all(c("n", "pct") %in% names(ar)))

  # center branch: numeric columns are centered.
  expect_equal(unname(ac[["n"]]), "center")
  expect_equal(unname(ac[["pct"]]), "center")

  # right branch: numeric columns are right-aligned.
  expect_equal(unname(ar[["n"]]), "right")
  expect_equal(unname(ar[["pct"]]), "right")

  # The two branches genuinely differ on the numeric columns (guards
  # against a no-op alignment change still passing).
  expect_false(identical(ac[["n"]], ar[["n"]]))
  expect_false(identical(ac[["pct"]], ar[["pct"]]))

  # Invariant across both branches: the "Variable" label column is always
  # left-aligned regardless of `align`.
  expect_equal(unname(ac[["Variable"]]), "left")
  expect_equal(unname(ar[["Variable"]]), "left")
})

# ---- flextable output ignores word_path (0.13.0, one word_path semantic) --

test_that("one-way flextable output warns and does not write with word_path", {
  skip_if_not_installed("flextable", "0.9.10")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  expect_warning(
    ft <- table_categorical(
      sochealth,
      select = smoking,
      output = "flextable",
      word_path = tmp
    ),
    class = "spicy_ignored_arg"
  )
  expect_s3_class(ft, "flextable")
  expect_false(file.exists(tmp))
})

test_that("cross-tab flextable output warns and does not write with word_path", {
  skip_if_not_installed("flextable", "0.9.10")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  expect_warning(
    ft <- table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      output = "flextable",
      word_path = tmp
    ),
    class = "spicy_ignored_arg"
  )
  expect_s3_class(ft, "flextable")
  expect_false(file.exists(tmp))
})

# ---- make_report_wide*: a variable with no data, a label with no rows ------

test_that("one-way default output keeps an all-NA variable, undefined", {
  # No observed value: the variable keeps its declared levels, their
  # cells undefined, rather than leaving the table.
  df <- data.frame(
    good = factor(c("a", "b", "a", "b")),
    allna = factor(rep(NA_character_, 4), levels = c("x", "y"))
  )
  out <- table_categorical(
    df,
    select = c(good, allna),
    drop_na = TRUE,
    output = "default"
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  vars <- trimws(disp$Variable)
  expect_true(all(c("good", "allna", "x", "y") %in% vars))
  expect_identical(
    disp$n[vars %in% c("x", "y")],
    rep(spicy:::spicy_str("cell_undefined"), 2L)
  )
})

test_that("grouped default output keeps an all-NA variable, undefined", {
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    good = factor(c("a", "b", "a", "b")),
    allna = factor(rep(NA_character_, 4), levels = c("x", "y"))
  )
  out <- table_categorical(
    df,
    select = c(good, allna),
    by = grp,
    drop_na = TRUE,
    output = "default"
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  vars <- trimws(disp$Variable)
  expect_true(all(c("good", "allna", "x", "y") %in% vars))
  expect_true(all(
    unlist(disp[vars %in% c("x", "y"), c("A n", "B %", "Total n")]) ==
      spicy:::spicy_str("cell_undefined")
  ))
})

test_that("default outputs skip the label of a variable levels_keep drops", {
  # The dropped variable produces no long rows, so its label is skipped
  # in make_report_wide*() (the `next` at the empty-subset guard).
  df <- data.frame(
    grp = factor(c("A", "A", "B", "B")),
    good = factor(c("a", "b", "a", "b")),
    other = factor(c("x", "y", "x", "y"))
  )
  expect_warning(
    one_way <- table_categorical(
      df,
      select = c(good, other),
      levels_keep = "a",
      output = "default"
    ),
    class = "spicy_no_selection"
  )
  expect_warning(
    grouped <- table_categorical(
      df,
      select = c(good, other),
      by = grp,
      levels_keep = "a",
      output = "default"
    ),
    class = "spicy_no_selection"
  )
  for (out in list(one_way, grouped)) {
    vars <- trimws(attr(out, "display_df")$Variable)
    expect_true("good" %in% vars)
    expect_false("other" %in% vars)
  }
})

test_that("one-way default output with levels_keep reorders modalities", {
  # Exercises the levels_keep branch inside make_report_wide_oneway().
  df <- data.frame(
    good = factor(c("a", "b", "a", "b"), levels = c("a", "b"))
  )
  out <- table_categorical(
    df,
    select = good,
    levels_keep = c("b", "a"),
    output = "default"
  )
  expect_s3_class(out, "spicy_categorical_table")
  disp <- attr(out, "display_df")
  modal <- trimws(disp$Variable[startsWith(disp$Variable, "  ")])
  expect_equal(modal, c("b", "a"))
})
