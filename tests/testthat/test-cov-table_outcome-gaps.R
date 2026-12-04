# Coverage of the arms the behavior tests do not reach: the scalar
# validators, the ignored-argument warnings, and the two fallbacks
# that only fire on an object rebuilt by hand.
#
# Each block says which arm it covers, so a future refactor can tell
# a real assertion from a coverage visit.

.cto_quiet <- function(expr) {
  invisible(utils::capture.output(res <- suppressWarnings(expr)))
  res
}

.cto_d <- function() {
  data.frame(
    y = c(1, 2, 3, 4, 10, 20, 30, 40),
    g = c("a", "a", "a", "a", "b", "b", "b", "b"),
    stringsAsFactors = FALSE
  )
}

test_that("the scalar validators refuse, one message each", {
  d <- .cto_d()
  bad <- function(...) tryCatch(table_outcome(...), error = identity)

  expect_s3_class(bad("not a frame", y, select = g), "spicy_invalid_data")
  expect_s3_class(bad(d, y, select = g, ci_level = 2), "spicy_invalid_input")
  expect_s3_class(bad(d, y, select = g, ci_level = "x"), "spicy_invalid_input")
  expect_s3_class(bad(d, y, select = g, digits = -1), "spicy_invalid_input")
  expect_s3_class(
    bad(d, y, select = g, effect_size_digits = -1),
    "spicy_invalid_input"
  )
  expect_s3_class(bad(d, y, select = g, p_digits = 0), "spicy_invalid_input")
  expect_s3_class(
    bad(d, y, select = g, decimal_mark = ".."),
    "spicy_invalid_input"
  )
  expect_s3_class(
    bad(d, y, select = g, labels = "no names"),
    "spicy_invalid_input"
  )
  expect_s3_class(bad(d, y, select = g, overall = NA), "spicy_invalid_input")
  expect_s3_class(bad(d, y, select = g, drop_na = 1), "spicy_invalid_input")
  expect_s3_class(bad(d, y, select = g, user_na = NULL), "spicy_invalid_input")
  expect_s3_class(bad(d, y, select = g, p_value = "yes"), "spicy_invalid_input")
  expect_s3_class(
    bad(d, y, select = g, effect_size = c(TRUE, FALSE)),
    "spicy_invalid_input"
  )
  expect_s3_class(bad(d, y, select = g, rescale = NA), "spicy_invalid_input")
})

test_that("`effect_size` refuses the logical form it once took", {
  d <- .cto_d()
  expect_error(
    table_outcome(d, y, select = g, effect_size = TRUE),
    class = "spicy_defunct"
  )
  expect_error(
    table_outcome(d, y, select = g, effect_size = FALSE),
    class = "spicy_defunct"
  )
})

test_that("the ignored-argument warnings fire and say what won", {
  d <- .cto_d()
  # `show_columns` is sovereign over `show_n` and `ci`.
  expect_warning(
    table_outcome(d, y, select = g, show_n = TRUE, show_columns = c("m", "sd")),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    table_outcome(d, y, select = g, ci = TRUE, show_columns = c("m", "sd")),
    class = "spicy_ignored_arg"
  )
  # A `test` nobody will run.
  expect_warning(
    table_outcome(d, y, select = g, test = "student", p_value = FALSE),
    class = "spicy_ignored_arg"
  )
  # An interval implies the measure it bounds.
  expect_warning(
    table_outcome(d, y, select = g, effect_size_ci = TRUE),
    class = "spicy_ignored_arg"
  )
})

test_that("an integer64 column is refused before anything reads it", {
  skip_if_not_installed("bit64")
  d <- .cto_d()
  d$big <- bit64::as.integer64(seq_len(nrow(d)))
  err <- tryCatch(table_outcome(d, big, select = g), error = identity)
  expect_s3_class(err, "spicy_invalid_data")
  expect_match(conditionMessage(err), "integer64")
})

test_that("the membership guard names several missing columns at once", {
  d <- .cto_d()
  err <- tryCatch(
    table_outcome(d, y, select = c("nope", "alsonope")),
    error = identity
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "are not columns")
  expect_match(conditionMessage(err), "alsonope")
})

test_that("declared missing values are honored, and disclosed", {
  skip_if_not_installed("haven")
  d <- .cto_d()
  d$y <- haven::labelled_spss(d$y, na_values = 40)
  tbl <- .cto_quiet(table_outcome(d, y, select = g))
  expect_identical(tbl$n[tbl$.row_role == "summary"], 7L)
  expect_match(
    attr(tbl, "note"),
    "Declared missing values removed: 1 for y.",
    fixed = TRUE
  )
  # `user_na = FALSE` drops the declaration and keeps the code.
  kept <- .cto_quiet(table_outcome(d, y, select = g, user_na = FALSE))
  expect_identical(kept$n[kept$.row_role == "summary"], 8L)
})

test_that("the print method rebuilds a display frame it was not given", {
  # A table that traveled through `structure()` or a `[` that dropped
  # the cached frame still prints: the fallback recomputes it from the
  # attributes, which is why they are all stored.
  tbl <- .cto_quiet(table_outcome(.cto_d(), y, select = g))
  cached <- attr(tbl, "display_df")
  stripped <- tbl
  attr(stripped, "display_df") <- NULL
  expect_identical(spicy:::.outcome_rendered_df(stripped), cached)
  expect_output(print(stripped), "Overall")
})

test_that("the broom helpers fall back without tibble", {
  # `tibble` is a Suggests: the frames must still come back, as plain
  # data.frames, when it is absent -- and the coercion must say which
  # package to install.
  tbl <- .cto_quiet(table_outcome(.cto_d(), y, select = g))
  td <- with_mocked_bindings(
    spicy:::tidy.spicy_outcome_table(tbl),
    requireNamespace = function(...) FALSE,
    .package = "base"
  )
  expect_identical(class(td), "data.frame")
  gl <- with_mocked_bindings(
    spicy:::glance.spicy_outcome_table(tbl),
    requireNamespace = function(...) FALSE,
    .package = "base"
  )
  expect_identical(class(gl), "data.frame")
  err <- tryCatch(
    with_mocked_bindings(
      spicy:::as_tibble.spicy_outcome_table(tbl),
      requireNamespace = function(...) FALSE,
      .package = "base"
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_missing_pkg")
  expect_match(conditionMessage(err), "Install package 'tibble'.", fixed = TRUE)
})

# ---- the arms that only a degenerate block reaches ------------------------

test_that("a block whose outcome has no variance degrades with a classed warning", {
  # A constant outcome has no comparison to make (`t.test()` stops on
  # it). The block must lose its statistics, shown as undefined on its
  # header row, and say so, not take the table down with it.
  d <- data.frame(
    y = rep(5, 8L),
    g = c("a", "a", "a", "a", "b", "b", "b", "b"),
    stringsAsFactors = FALSE
  )
  expect_warning(
    tbl <- table_outcome(d, y, select = g),
    class = "spicy_undefined_stat"
  )
  shown <- attr(tbl, "display_df")
  header <- tbl$.row_role == "factor_header"
  expect_identical(unique(shown$p[header]), spicy_str("cell_undefined"))
  expect_true(all(!nzchar(shown$p[!header])))
  # The descriptives are untouched: only the comparison failed.
  expect_true(all(nzchar(shown$M[tbl$.row_role != "factor_header"])))
})

test_that("a non-finite effect size becomes NA cells, announced", {
  # Zero pooled SD with equal means gives 0/0; the guard must catch
  # the NaN as well as the infinities, and print no number: NA in the
  # data, the undefined mark on the block's row, the outcome having no
  # variance there.
  d <- data.frame(
    y = rep(5, 8L),
    g = c("a", "a", "a", "a", "b", "b", "b", "b"),
    stringsAsFactors = FALSE
  )
  ws <- character(0)
  tbl <- withCallingHandlers(
    table_outcome(d, y, select = g, effect_size = "hedges_g"),
    warning = function(w) {
      ws <<- c(ws, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("effect size is undefined", ws, fixed = TRUE)))
  expect_true(all(is.na(tbl$es_value)))
  expect_true(all(is.na(tbl$es_ci_lower)))
  es <- attr(tbl, "display_df")$ES
  header <- tbl$.row_role == "factor_header"
  expect_identical(unique(es[header]), spicy_str("cell_undefined"))
  expect_true(all(!nzchar(es[!header])))
})

test_that("a table with no block comparison has no test note", {
  # `.outcome_test_note()` returns NULL when no block ran a test.
  expect_null(spicy:::.outcome_test_note(
    stats::setNames(NA_character_, "g"),
    stats::setNames(NA_integer_, "g")
  ))
})

test_that("align reaches the console for all three settings", {
  # The one argument of the family that no `table_outcome()` test
  # exercised. "decimal" pads and centers, "center" centers the raw
  # strings, "right" leaves the renderer's right alignment.
  d <- .cto_d()
  widths <- list()
  for (al in c("decimal", "center", "right")) {
    tbl <- .cto_quiet(table_outcome(d, y, select = g, align = al))
    expect_identical(attr(tbl, "align"), al)
    lines <- utils::capture.output(print(tbl))
    body <- lines[grepl("\u2502", lines, fixed = TRUE)]
    expect_gt(length(body), 1L)
    widths[[al]] <- body
  }
  # The three layouts are genuinely different -- `align` is honored,
  # not swallowed -- and they carry exactly the same numbers.
  expect_false(identical(widths$decimal, widths$center))
  expect_false(identical(widths$center, widths$right))
  tokens <- function(v) {
    sort(unlist(strsplit(trimws(gsub("│", " ", v)), " +")))
  }
  expect_identical(tokens(widths$decimal), tokens(widths$center))
  expect_identical(tokens(widths$center), tokens(widths$right))
  # And under `decimal` the decimal points of a column line up: take
  # the rows that actually carry a decimal number.
  # Rows carrying several numbers: the block header holds only the p.
  n_dots <- nchar(gsub("[^.]", "", widths$decimal))
  dec_rows <- widths$decimal[n_dots > 1L]
  expect_gt(length(dec_rows), 1L)
  first_dot <- vapply(
    strsplit(sub(".*│", "", dec_rows), ""),
    function(ch) which(ch == ".")[[1L]],
    integer(1)
  )
  expect_identical(length(unique(first_dot)), 1L)
})

test_that("align reaches the engines too", {
  skip_if_not_installed("gt")
  d <- .cto_d()
  for (al in c("center", "right")) {
    g_tbl <- .cto_quiet(table_outcome(
      d,
      y,
      select = g,
      align = al,
      output = "gt"
    ))
    boxh <- g_tbl[["_boxhead"]]
    numeric_align <- unlist(boxh$column_align[boxh$var != "Variable"])
    expect_true(all(numeric_align == al), info = al)
  }
  # "decimal" centers pre-padded strings, which is the family's way of
  # stacking decimal points on an engine with no decimal alignment.
  g_dec <- .cto_quiet(table_outcome(d, y, select = g, output = "gt"))
  boxh <- g_dec[["_boxhead"]]
  numeric_align <- unlist(boxh$column_align[boxh$var != "Variable"])
  expect_true(all(numeric_align == "center"))
})

test_that("an effect size that throws degrades the block, not the table", {
  # The last arm of `.outcome_block_inference()`: the effect-size
  # producer RAISING, as opposed to returning a non-finite value
  # (covered above). No input reaches it today -- `compute_effect_size()`
  # returns NaN rather than raising on the degenerate cases -- so the
  # producer is mocked. The behavior under test is this function's:
  # warn, name the block, blank its cells, leave the rest standing.
  d <- data.frame(
    y = c(1, 2, 3, 4, 10, 20, 30, 40),
    g = c("a", "a", "a", "a", "b", "b", "b", "b"),
    h = c("x", "x", "y", "y", "z", "z", "x", "y"),
    stringsAsFactors = FALSE
  )
  local_mocked_bindings(
    compute_effect_size = function(...) stop("no effect size here"),
    .package = "spicy"
  )
  ws <- character(0)
  tbl <- withCallingHandlers(
    table_outcome(d, y, select = c(g, h), effect_size = "auto"),
    warning = function(w) {
      ws <<- c(ws, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("The effect size failed for `g`", ws, fixed = TRUE)))
  expect_true(any(grepl("no effect size here", ws, fixed = TRUE)))
  expect_true(all(is.na(tbl$es_value)))
  # The comparison itself is untouched: only the effect size failed.
  expect_false(any(is.na(tbl$p.value[tbl$.row_role == "factor_header"])))
  expect_true(all(nzchar(attr(tbl, "display_df")$p[
    tbl$.row_role == "factor_header"
  ])))
})
