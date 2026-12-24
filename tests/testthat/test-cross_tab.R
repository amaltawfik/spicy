# Ensure global spicy options don't trigger unintended behavior
old_opts <- options(spicy.rescale = FALSE, spicy.simulate_p = FALSE)
on.exit(options(old_opts)) # restore previous user options after tests

test_that("cross_tab basic two-way table works", {
  data <- mtcars
  res <- cross_tab(data, cyl, gear, output = "data.frame")

  expect_s3_class(res, "data.frame")
  expect_true("Values" %in% names(res))

  # The plain payload has no margins and no metadata attributes: the
  # cell counts alone sum to N.
  num_cols <- vapply(res, is.numeric, logical(1))
  expect_equal(sum(as.matrix(res[, num_cols])), nrow(data))
  expect_equal(attr(cross_tab(data, cyl, gear), "n_total"), nrow(data))
})


test_that("a string where a column is expected is refused, naming the argument", {
  df <- data.frame(a = c("x", "y", "x", "y"), b = c("u", "u", "v", "v"))
  for (case in list(
    list(quote(cross_tab(df, "a", b)), "`x`"),
    list(quote(cross_tab(df, a, "b")), "`y`"),
    list(quote(cross_tab(df, a, b, by = "a")), "`by`")
  )) {
    err <- expect_error(eval(case[[1L]]), class = "spicy_invalid_input")
    expect_identical(rlang::call_name(conditionCall(err)), "cross_tab")
    expect_true(startsWith(conditionMessage(err), case[[2L]]))
  }
  # The unquoted columns and the vector form are untouched.
  expect_s3_class(cross_tab(df, a, b), "spicy_cross_table")
  expect_s3_class(cross_tab(df$a, df$b), "spicy_cross_table")
})

test_that("cross_tab supports grouping with by", {
  data <- mtcars
  res <- cross_tab(data, cyl, gear, by = am, output = "data.frame")

  expect_type(res, "list")
  expect_length(res, length(unique(data$am)))
  expect_true(all(vapply(res, inherits, logical(1), "data.frame")))
})

test_that("cross_tab supports interaction() in by", {
  data <- mtcars
  res <- cross_tab(
    data,
    cyl,
    gear,
    by = interaction(vs, am),
    output = "data.frame"
  )

  expect_type(res, "list")
  expect_length(res, length(unique(interaction(data$vs, data$am))))
})

test_that("cross_tab handles weights and rescale properly", {
  data <- mtcars

  # Without rescale: sum(weights) ≠ N
  res1 <- cross_tab(
    data,
    cyl,
    gear,
    weights = mpg,
    rescale = FALSE
  )
  total1 <- attr(res1, "n_total")

  # With rescale: sum(weights) == N
  res2 <- cross_tab(
    data,
    cyl,
    gear,
    weights = mpg,
    rescale = TRUE
  )
  total2 <- attr(res2, "n_total")

  expect_false(isTRUE(all.equal(total1, nrow(data))))
  expect_true(isTRUE(all.equal(round(total2), nrow(data))))
})

test_that("cross_tab automatically ignores NA values", {
  df <- data.frame(
    x = c("A", "B", NA, "A", "B", NA),
    y = c("Yes", "No", "Yes", "No", "Yes", NA)
  )

  # xtabs() ignores missing values automatically (the exclusion is
  # disclosed in the table note since 0.13.0; see the F02 tests below)
  res <- cross_tab(df, x, y)

  complete_n <- sum(stats::complete.cases(df[, c("x", "y")]))
  total_tab <- attr(res, "n_total")

  expect_equal(total_tab, complete_n)
})


test_that("cross_tab respects global options spicy.simulate_p and spicy.rescale", {
  data <- mtcars

  # Backup current options
  old_opts <- options()

  options(spicy.simulate_p = TRUE, spicy.rescale = TRUE)
  res <- cross_tab(data, cyl, gear, weights = mpg)

  # Verify attributes and global option effect. The simulated p-value
  # varies run to run, so pin the deterministic parts of the note.
  note <- attr(res, "note")
  expect_match(note, nb("\u03c7\u00b2(NA) = 17.7, p"), fixed = TRUE)
  expect_match(note, "(simulated)", fixed = TRUE)
  expect_match(note, "Weight: mpg (rescaled)", fixed = TRUE)
  expect_true(isTRUE(all.equal(round(attr(res, "n_total")), nrow(data))))

  # Restore options
  options(old_opts)
})

test_that("cross_tab returns spicy_cross_table or list with the default output", {
  data <- mtcars
  res1 <- cross_tab(data, cyl, gear)
  res2 <- cross_tab(data, cyl, gear, by = am)

  expect_s3_class(res1, "spicy_cross_table")
  expect_s3_class(res2, "spicy_cross_table_list")
})

test_that("cross_tab accepts labelled vectors in vector mode", {
  skip_if_not_installed("haven")
  x <- haven::labelled(
    c(1, 2, 1, 2, 1, 2),
    labels = c(Non = 1, Oui = 2)
  )
  y <- factor(c("BFH", "BFH", "HESAV", "HESAV", "ZHAW", "ZHAW"))

  res <- cross_tab(x, y, percent = "c")

  expect_s3_class(res, "data.frame")
  expect_true("Values" %in% names(res))
  expect_identical(attr(res, "title"), "Crosstable: x x y (Column %)")
})

test_that("cross_tab keeps column names with $ vector calls", {
  d <- data.frame(
    pasemploiraison_1 = c("Non", "Oui", "Non", "Oui"),
    hes = c("BFH", "BFH", "HESAV", "HESAV")
  )

  res <- cross_tab(d$pasemploiraison_1, d$hes, percent = "c")

  expect_identical(
    attr(res, "title"),
    "Crosstable: pasemploiraison_1 x hes (Column %)"
  )
})

test_that("cross_tab validates weights length in data.frame and vector modes", {
  df <- data.frame(
    x = c("A", "B", "A", "B"),
    y = c("Yes", "No", "Yes", "No")
  )

  expect_error(
    cross_tab(df, x, y, weights = c(1, 2), output = "data.frame"),
    "`weights` must have the same length as the number of rows.",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )

  expect_error(
    cross_tab(df$x, df$y, weights = c(1, 2), output = "data.frame"),
    "`weights` must have the same length as `x` and `y` in vector mode.",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
})

test_that("cross_tab rejects rescale when weight sum is zero", {
  df <- data.frame(
    x = c("A", "B"),
    y = c("Yes", "No"),
    w = c(0, 0)
  )

  expect_error(
    cross_tab(df, x, y, weights = w, rescale = TRUE, output = "data.frame"),
    "`rescale = TRUE` requires a strictly positive sum of weights.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab fails early when y is explicitly NULL", {
  expect_error(
    cross_tab(mtcars, cyl, y = NULL, output = "data.frame"),
    "You must specify a `y` variable",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab computes by-group stats on non-empty margins", {
  df <- data.frame(
    g = c(rep("A", 6), rep("B", 8)),
    x = c("a", "a", "b", "b", "c", "c", "u", "u", "u", "u", "v", "v", "v", "v"),
    y = c("k", "l", "k", "l", "k", "l", "k", "k", "l", "l", "k", "k", "l", "l")
  )

  # Group A is 3x2, so `correct = TRUE` fires the new "Yates ignored"
  # warning; group B is 2x2 and gets Yates applied. The warning itself
  # is asserted in the dedicated test below.
  out <- suppressWarnings(
    cross_tab(df, x, y, by = g, correct = TRUE, output = "default")
  )
  note_b <- attr(out[["B"]], "note")

  # Pin the complete group-B note (fully deterministic).
  expect_identical(
    note_b,
    paste(
      nb("\u03c7\u00b2(1) = 0.0, p = 1.000"),
      nb("Cram\u00e9r's V = 0.00"),
      "Yates continuity correction applied.",
      "Stats computed on 2x2 sub-table after dropping empty rows / columns.",
      paste0(
        nb("Warning: 4 expected cells < 5 (100%). Minimum expected = 2. "),
        "Consider `simulate_p = TRUE` or set globally via ",
        "`options(spicy.simulate_p = TRUE)`."
      ),
      sep = "\n"
    )
  )
  expect_false(grepl(nb("p = NA"), note_b, fixed = TRUE))
})

test_that("cross_tab warns when `correct = TRUE` is ignored on non-2x2 sub-tables", {
  df <- data.frame(
    g = c(rep("A", 6), rep("B", 8)),
    x = c("a", "a", "b", "b", "c", "c", "u", "u", "u", "u", "v", "v", "v", "v"),
    y = c("k", "l", "k", "l", "k", "l", "k", "k", "l", "l", "k", "k", "l", "l")
  )
  expect_warning(
    cross_tab(df, x, y, by = g, correct = TRUE, output = "default"),
    "Yates continuity correction only applies to 2x2 tables"
  )
})

# ── Association measure features ───────────────────────────────────────────

test_that("cross_tab stores numeric attributes", {
  res <- cross_tab(mtcars, cyl, gear)
  expect_true(is.numeric(attr(res, "chi2")))
  expect_true(is.numeric(attr(res, "df")))
  expect_true(is.numeric(attr(res, "p_value")))
  expect_equal(attr(res, "assoc_measure"), "Cram\u00e9r's V")
  expect_true(is.numeric(attr(res, "assoc_value")))
  expect_true(length(attr(res, "assoc_result")) == 5)
})

test_that("cross_tab auto-detects ordinal variables", {
  mt <- mtcars
  mt$cyl <- ordered(mt$cyl)
  mt$gear <- ordered(mt$gear)
  res <- cross_tab(mt, cyl, gear)
  expect_equal(attr(res, "assoc_measure"), "Kendall's Tau-b")
})

test_that("cross_tab assoc_ci adds CI to note", {
  res <- cross_tab(mtcars, cyl, gear, assoc_ci = TRUE)
  expect_match(
    attr(res, "note"),
    nb("Cram\u00e9r's V = 0.53, 95% CI [0.22, 0.74]"),
    fixed = TRUE
  )
})

test_that("cross_tab assoc_measure = 'none' omits coefficient line", {
  res <- cross_tab(mtcars, cyl, gear, assoc_measure = "none")
  expect_false(grepl("Cram\u00e9r", attr(res, "note")))
  expect_match(
    attr(res, "note"),
    nb("\u03c7\u00b2(4) = 18.0, p = .001"),
    fixed = TRUE
  )
})

test_that("cross_tab note writes the chi-squared symbol with its df", {
  res <- cross_tab(mtcars, cyl, gear)
  expect_true(grepl("\u03c7\u00b2\\(\\d+\\)\u00a0=", attr(res, "note")))
  expect_match(
    attr(res, "note"),
    nb("\u03c7\u00b2(4) = 18.0, p = .001"),
    fixed = TRUE
  )
})

# ── Percentage modes ─────────────────────────────────────────────────────

test_that("cross_tab row percent shows row percentages", {
  res <- cross_tab(mtcars, cyl, gear, percent = "row")
  expect_true("Values" %in% names(res))
  expect_identical(attr(res, "title"), "Crosstable: cyl x gear (Row %)")
})

test_that("cross_tab column percent shows column percentages", {
  res <- cross_tab(mtcars, cyl, gear, percent = "column")
  expect_identical(attr(res, "title"), "Crosstable: cyl x gear (Column %)")
})

test_that("cross_tab default row percent includes Total and n rows", {
  res <- cross_tab(mtcars, cyl, gear, percent = "row", output = "default")
  expect_true("n" %in% names(res))
  vals <- res$Values
  expect_true("Total" %in% vals)
})

test_that("cross_tab default column percent includes Total and n rows", {
  res <- cross_tab(mtcars, cyl, gear, percent = "column", output = "default")
  vals <- res$Values
  expect_true("Total" %in% vals)
  expect_true("n" %in% vals)
})

test_that("cross_tab show_n = FALSE omits n row/column", {
  # Positive control: `expect_false("n" %in% ...)` stops asserting
  # anything the day the count header is renamed -- it just stops
  # matching. Pin that `show_n = TRUE` DOES put the header where each
  # negative below looks for it.
  kept_row <- cross_tab(mtcars, cyl, gear, percent = "row", output = "default")
  expect_true("n" %in% names(kept_row))
  kept_col <- cross_tab(
    mtcars,
    cyl,
    gear,
    percent = "column",
    output = "default"
  )
  expect_true("n" %in% kept_col$Values)

  res <- cross_tab(
    mtcars,
    cyl,
    gear,
    percent = "row",
    show_n = FALSE,
    output = "default"
  )
  expect_false("n" %in% names(res))
  res2 <- cross_tab(
    mtcars,
    cyl,
    gear,
    percent = "column",
    show_n = FALSE,
    output = "default"
  )
  expect_false("n" %in% res2$Values)
})

# ── Association measures ────────────────────────────────────────────────

test_that("cross_tab assoc_measure = 'phi' works", {
  res <- cross_tab(mtcars, am, vs, assoc_measure = "phi")
  expect_equal(attr(res, "assoc_measure"), "Phi")
})

test_that("cross_tab assoc_measure = 'gamma' works", {
  mt <- mtcars
  mt$cyl <- ordered(mt$cyl)
  mt$gear <- ordered(mt$gear)
  res <- cross_tab(mt, cyl, gear, assoc_measure = "gamma")
  expect_equal(attr(res, "assoc_measure"), "Goodman-Kruskal Gamma")
})

test_that("cross_tab assoc_measure = 'tau_c' works", {
  mt <- mtcars
  mt$cyl <- ordered(mt$cyl)
  mt$gear <- ordered(mt$gear)
  res <- cross_tab(mt, cyl, gear, assoc_measure = "tau_c")
  # "Stuart's Tau-c" is the PSPP / SPSS label, shared with the
  # table_categorical() column header.
  expect_equal(attr(res, "assoc_measure"), "Stuart's Tau-c")
})

test_that("cross_tab assoc_measure = 'somers_d' works", {
  mt <- mtcars
  mt$cyl <- ordered(mt$cyl)
  mt$gear <- ordered(mt$gear)
  res <- cross_tab(mt, cyl, gear, assoc_measure = "somers_d")
  expect_equal(attr(res, "assoc_measure"), "Somers' D")
})

test_that("requested Somers' D line survives a C == D (independence) table", {
  # Symmetric Somers' d used to be a silent NA when concordant and
  # discordant pairs were equal, so the association line the user
  # asked for vanished from the printed note without a trace. It is
  # now the correct 0 (PSPP prints .000).
  x <- factor(rep(c("a", "a", "b", "b"), 5))
  y <- factor(rep(c("u", "v", "u", "v"), 5))
  res <- cross_tab(x, y, assoc_measure = "somers_d")
  expect_identical(attr(res, "assoc_value"), 0)
  out <- capture.output(print(res))
  expect_true(any(grepl("Somers' D", out, fixed = TRUE)))
})

test_that("cross_tab assoc_measure = 'lambda' works", {
  res <- cross_tab(mtcars, cyl, gear, assoc_measure = "lambda")
  expect_equal(attr(res, "assoc_measure"), "Lambda")
})

# ── Weight note ──────────────────────────────────────────────────────────

test_that("cross_tab adds weight note", {
  res <- cross_tab(mtcars, cyl, gear, weights = mpg)
  # Pin the complete note (fully deterministic).
  expect_identical(
    attr(res, "note"),
    nb("\u03c7\u00b2(4) = 355.1, p < .001\nCram\u00e9r's V = 0.53\nWeight: mpg")
  )
})

test_that("cross_tab adds rescaled note", {
  res <- cross_tab(
    mtcars,
    cyl,
    gear,
    weights = mpg,
    rescale = TRUE
  )
  expect_match(attr(res, "note"), "Weight: mpg (rescaled)", fixed = TRUE)
})

# ── Small expected cells warning ─────────────────────────────────────────

test_that("cross_tab warns about small expected cells", {
  df <- data.frame(
    x = c("A", "A", "A", "B", "B", "C"),
    y = c("X", "X", "Y", "X", "Y", "Y")
  )
  res <- cross_tab(df, x, y)
  # Pin the complete warning sentence.
  expect_match(
    attr(res, "note"),
    paste0(
      nb("Warning: 6 expected cells < 5 (100%). 2 expected cells < 1. "),
      nb("Minimum expected = 0.5. "),
      "Consider `simulate_p = TRUE` or set ",
      "globally via `options(spicy.simulate_p = TRUE)`."
    ),
    fixed = TRUE
  )
})

# ── Simulate p ───────────────────────────────────────────────────────────

test_that("cross_tab simulate_p adds (simulated) to note", {
  skip_on_cran()
  res <- cross_tab(mtcars, cyl, gear, simulate_p = TRUE)
  # The simulated p-value varies run to run; pin the deterministic
  # prefix (df becomes NA under simulation) and the suffix marker.
  expect_match(
    attr(res, "note"),
    nb("\u03c7\u00b2(NA) = 18.0, p"),
    fixed = TRUE
  )
  expect_match(attr(res, "note"), "(simulated)", fixed = TRUE)
})

# ── include_stats = FALSE ────────────────────────────────────────────────

test_that("cross_tab include_stats = FALSE omits note", {
  res <- cross_tab(mtcars, cyl, gear, include_stats = FALSE)
  expect_null(attr(res, "note"))
})

# ── Validation ───────────────────────────────────────────────────────────

test_that("cross_tab errors when data is missing", {
  expect_error(
    cross_tab(),
    "must provide a dataset",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab refuses a survey design and names the design-based table", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- data.frame(
    a = c("x", "y", "x", "y"),
    b = c("u", "u", "v", "v"),
    w = c(1, 2, 1, 2)
  )
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  for (des in list(design, survey::as.svrepdesign(design))) {
    err <- expect_error(cross_tab(des, a, b), class = "spicy_wrong_regime")
    expect_match(
      conditionMessage(err),
      "table_categorical_svy(design, select = <x>, by = <y>)",
      fixed = TRUE
    )
  }
  # Quoted names on a design used to give a table of one constant cell.
  expect_error(cross_tab(design, "a", "b"), class = "spicy_wrong_regime")
})

test_that("cross_tab refuses a plain list or a matrix as data", {
  skip_on_cran()
  l <- list(a = c(1, 2, 2), b = c("x", "y", "x"))
  expect_error(cross_tab(l, a, b), class = "spicy_invalid_data")
  expect_error(
    cross_tab(matrix(1:6, 3), V1, V2),
    class = "spicy_invalid_data"
  )
  # What it takes still passes.
  df <- data.frame(a = c(1, 2, 2), b = c("x", "y", "x"))
  n_of <- function(x) x[x$Values != "Total", "Total"]
  expect_identical(n_of(cross_tab(df, a, b)), c(1, 2))
  expect_identical(n_of(cross_tab(tibble::as_tibble(df), a, b)), c(1, 2))
  expect_identical(n_of(cross_tab(df$a, df$b)), c(1, 2))
  expect_identical(n_of(cross_tab(factor(df$a), factor(df$b))), c(1, 2))
  skip_if_not_installed("haven")
  lab <- haven::labelled(c(1, 2, 2), c(Low = 1, High = 2))
  expect_identical(n_of(cross_tab(lab, df$b)), c(1, 2))
})

test_that("cross_tab errors when x is missing for data.frame", {
  expect_error(
    cross_tab(mtcars),
    "must specify at least one variable",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab errors with non-numeric weights", {
  expect_error(
    cross_tab(mtcars, cyl, gear, weights = "a"),
    "`weights` must be a numeric or logical vector",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab errors with negative weights", {
  df <- data.frame(x = c("A", "B"), y = c("C", "D"), w = c(-1, 1))
  expect_error(
    cross_tab(df, x, y, weights = w),
    "non-negative",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab errors with infinite weights", {
  df <- data.frame(x = c("A", "B"), y = c("C", "D"), w = c(Inf, 1))
  expect_error(
    cross_tab(df, x, y, weights = w),
    "finite",
    class = "spicy_invalid_input"
  )
})

# ── New 0.11.0 audit-fix coverage ────────────────────────────────────────────

test_that("cross_tab warns when `weights` contain NA values", {
  df <- data.frame(
    x = c("A", "B", "A", "B", "A"),
    y = c("X", "Y", "X", "Y", "X"),
    w = c(1, 2, NA, NA, 1)
  )
  expect_warning(
    cross_tab(df, x, y, weights = w, output = "data.frame"),
    "NA value.+in `weights`"
  )
  # The two NA-weighted rows are excluded -> n_total = 3
  res <- suppressWarnings(cross_tab(df, x, y, weights = w))
  expect_equal(attr(res, "n_total"), 4) # sum of c(1, 2, 1) = 4
})

test_that("cross_tab `decimal_mark = ','` propagates to all printed numbers", {
  data <- mtcars
  res <- cross_tab(
    data,
    cyl,
    gear,
    assoc_ci = TRUE,
    decimal_mark = ","
  )
  note <- attr(res, "note")
  # The chi-squared value uses the comma decimal
  expect_match(note, nb("\u03c7\u00b2\\(\\d+\\) = \\d+,\\d"))
  # Cramer's V estimate
  expect_match(note, nb("Cram\u00e9r's V = \\d+,\\d{2}"))
  # CI uses ";" separator under decimal_mark = ","
  expect_match(note, "95% CI \\[\\d+,\\d{2}; \\d+,\\d{2}\\]")
})

test_that("cross_tab keeps the p-value's leading zero under a comma", {
  # BIPM, SI brochure 9th ed., 5.4.4: a decimal marker is always
  # preceded by a zero. `p = ,659` was the form spicy 0.12.0 printed.
  d <- data.frame(
    sex = factor(c("F", "M", "F", "M", "F", "M", "F", "M")),
    smoke = factor(c("Yes", "No", "No", "Yes", "No", "No", "Yes", NA))
  )
  note <- attr(cross_tab(d, smoke, sex, decimal_mark = ","), "note")
  expect_match(note, nb("p = 0,659"), fixed = TRUE)
  expect_false(grepl(nb("p = ,"), note, fixed = TRUE))
  # The "<" floor takes the zero too.
  small <- attr(
    cross_tab(mtcars, cyl, gear, decimal_mark = ",", p_digits = 2L),
    "note"
  )
  expect_match(small, nb("p < 0,01"), fixed = TRUE)
  expect_false(grepl("< ,", small, fixed = TRUE))
  # Under a point the APA form is untouched.
  dot <- attr(cross_tab(d, smoke, sex), "note")
  expect_match(dot, nb("p = .659"), fixed = TRUE)
  expect_false(grepl("0.659", dot, fixed = TRUE))
})

test_that("cross_tab's expected-count note follows the decimal mark", {
  d <- data.frame(
    a = factor(c(rep("x", 20), rep("y", 3), "z")),
    b = factor(c(rep("p", 12), rep("q", 12)))
  )
  comma <- attr(cross_tab(d, a, b, decimal_mark = ","), "note")
  expect_match(comma, "(66,7%)", fixed = TRUE)
  expect_match(comma, nb("Minimum expected = 0,5"), fixed = TRUE)
  expect_false(grepl("66.7", comma, fixed = TRUE))
  # The English note does not move by a byte: no trailing ".0" appears
  # where `round()` never produced one.
  dot <- attr(cross_tab(d, a, b), "note")
  expect_match(dot, "(66.7%)", fixed = TRUE)
  expect_match(dot, nb("Minimum expected = 0.5."), fixed = TRUE)
})

test_that(".mark_decimal renders a number under the table's mark", {
  expect_identical(spicy:::.mark_decimal(66.7, "."), "66.7")
  expect_identical(spicy:::.mark_decimal(66.7, ","), "66,7")
  # Under a point it IS as.character(): 100 stays "100", not "100.0".
  expect_identical(spicy:::.mark_decimal(100, "."), as.character(100))
  expect_identical(spicy:::.mark_decimal(100, ","), "100")
})

test_that("cross_tab takes its default decimal mark from the language", {
  d <- data.frame(
    sex = factor(c("F", "M", "F", "M", "F", "M", "F", "M")),
    smoke = factor(c("Yes", "No", "No", "Yes", "No", "No", "Yes", NA))
  )
  withr::local_options(spicy.language = "fr")
  res <- cross_tab(d, smoke, sex, percent = "column")
  expect_identical(attr(res, "decimal_mark"), ",")
  out <- capture.output(print(res))
  expect_false(any(grepl("[0-9]\\.[0-9]", out)))
  # An argument you type wins, even when it is the package default.
  typed <- cross_tab(d, smoke, sex, percent = "column", decimal_mark = ".")
  expect_identical(attr(typed, "decimal_mark"), ".")
  expect_match(attr(typed, "note"), "p\u00A0=\u00A0.659", fixed = TRUE)
  # `missing()` is the detector, so it has to survive a constructed
  # call, and the resolved mark has to reach the by-group tables that
  # a closure builds one at a time.
  built <- do.call(cross_tab, list(data = d, x = quote(smoke), y = quote(sex)))
  expect_identical(attr(built, "decimal_mark"), ",")
  grouped <- cross_tab(d, smoke, sex, by = sex)
  expect_identical(attr(grouped[[1L]], "decimal_mark"), ",")
})

test_that("cross_tab prints the corner header in the language, keeps the column name", {
  withr::local_options(spicy.language = "fr")
  res <- cross_tab(mtcars, cyl, gear)
  expect_identical(names(res)[1L], "Values")
  out <- capture.output(print(res))
  expect_length(grep("^ Valeurs +\u2502", out), 1L)
  # A y-level that holds the translated header keeps the key header.
  d <- data.frame(g = c("A", "A", "B"), y = c("Valeurs", "x", "x"))
  out2 <- capture.output(print(cross_tab(d, g, y)))
  expect_length(grep("^ Values +\u2502", out2), 1L)
})

test_that("cross_tab `p_digits` controls p-value precision and threshold", {
  # mtcars cyl x gear has p ~ 0.0014 (chi-2 = 18.04, df=4) -> with
  # p_digits = 3, the value is above 0.001 and prints `p = .001`;
  # with p_digits = 2, the value is below 0.01 and prints `p < .01`.
  res3 <- cross_tab(mtcars, cyl, gear, p_digits = 3L)
  res2 <- cross_tab(mtcars, cyl, gear, p_digits = 2L)
  # APA format strips the leading zero from the p-value.
  expect_match(attr(res3, "note"), nb("p = \\.\\d{3}\\b"))
  expect_match(attr(res2, "note"), nb("p < \\.\\d{2}\\b"))
})

test_that("cross_tab sets '<' apart in the p-value, with no-break spaces in French", {
  expect_match(
    attr(cross_tab(mtcars, cyl, gear, p_digits = 2L), "note"),
    nb(", p < .01"),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(cross_tab(mtcars, cyl, gear, p_digits = 2L), "note"),
    "\u00a0; p\u00a0<\u00a00,01",
    fixed = TRUE
  )
})

test_that("cross_tab validates decimal_mark, p_digits and simulate_B", {
  expect_error(
    cross_tab(mtcars, cyl, gear, decimal_mark = ";"),
    "decimal_mark",
    class = "spicy_invalid_input"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, p_digits = 0L),
    "p_digits",
    class = "spicy_invalid_input"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, simulate_B = 0),
    "simulate_B",
    class = "spicy_invalid_input"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, simulate_B = -10),
    "simulate_B",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab adds a note when stats are computed on a pruned sub-table", {
  # `make_levels()` strips unused factor levels, so the by-mode (where
  # `factor(levels = full_x_levels)` puts in zero-rows for groups that
  # don't observe every x level) is the natural way to surface pruning.
  df <- data.frame(
    g = c("g1", "g1", "g1", "g1", "g2", "g2", "g2", "g2"),
    x = c("A", "A", "B", "B", "C", "C", "D", "D"),
    y = c("X", "Y", "X", "Y", "X", "Y", "X", "Y")
  )
  res <- suppressWarnings(cross_tab(df, x, y, by = g))
  pruned_line <- "Stats computed on 2x2 sub-table after dropping empty rows / columns."
  expect_match(attr(res[["g1"]], "note"), pruned_line, fixed = TRUE)
  expect_match(attr(res[["g2"]], "note"), pruned_line, fixed = TRUE)
})

test_that("cross_tab marks n row via attribute (robust to user level 'n')", {
  # User data with a level literally called "n" -- the old fragile detection
  # would have treated it as the totals row.
  df <- data.frame(
    x = c("Yes", "No", "Yes", "No", "Yes"),
    y = c("A", "B", "A", "B", "B")
  )
  res <- cross_tab(df, x, y, percent = "column", output = "default")
  # The n row attribute should point to the LAST row (after Total)
  expect_equal(attr(res, "n_row_idx"), nrow(res))
  expect_identical(attr(res, "n_col_name"), NA_character_)
  # And the user's "No" row should NOT be confused with the n row in the print
  out <- capture.output(print(res))
  expect_true(any(grepl("\\bNo\\b", out)))
  expect_true(any(grepl("^ n ", out)))
})

test_that("cross_tab marks n column via attribute in row-percent mode", {
  df <- data.frame(
    x = c("A", "B", "A", "B", "A"),
    y = c("X", "Y", "X", "Y", "Y")
  )
  res <- cross_tab(df, x, y, percent = "row", output = "default")
  expect_identical(attr(res, "n_col_name"), "n")
  expect_true(is.na(attr(res, "n_row_idx")))
})

test_that("cross_tab decimal_mark / p_digits round-trip through print method", {
  df <- data.frame(
    x = c("A", "B", "A", "B"),
    y = c("X", "Y", "X", "Y")
  )
  res <- cross_tab(
    df,
    x,
    y,
    percent = "column",
    decimal_mark = ",",
    output = "default"
  )
  out <- capture.output(print(res))
  expect_true(any(grepl(",", out)))
  expect_false(any(grepl("\\d+\\.\\d+", out)))
})

# ── Print methods ────────────────────────────────────────────────────────

test_that("print.spicy_cross_table produces output", {
  res <- cross_tab(mtcars, cyl, gear)
  expect_output(print(res))
})

test_that("print.spicy_cross_table_list produces output", {
  res <- cross_tab(mtcars, cyl, gear, by = am)
  expect_output(print(res))
})

# ── Vector input paths ──────────────────────────────────────────────────

test_that("cross_tab vector input with by works", {
  x <- c("A", "B", "A", "B")
  y <- c("X", "Y", "X", "Y")
  by <- c("G1", "G1", "G2", "G2")
  res <- cross_tab(x, y, by = by, output = "data.frame")
  expect_type(res, "list")
  expect_length(res, 2)
})

test_that("cross_tab vector input by length mismatch errors", {
  expect_error(
    cross_tab(c("A", "B"), c("X", "Y"), by = c("G1"), output = "data.frame"),
    "same length",
    class = "spicy_invalid_data"
  )
})

test_that("cross_tab vector input x/y length mismatch errors", {
  expect_error(
    cross_tab(c("A", "B", "C"), c("X", "Y"), output = "data.frame"),
    "same length",
    class = "spicy_invalid_data"
  )
})

test_that("cross_tab rescale without weights warns", {
  expect_warning(
    cross_tab(mtcars, cyl, gear, rescale = TRUE, output = "data.frame"),
    "no effect"
  )
})

test_that("cross_tab 1x1 table omits chi-2 note", {
  df <- data.frame(x = c("A", "A"), y = c("X", "X"))
  res <- cross_tab(df, x, y)
  expect_null(attr(res, "note"))
})

test_that("cross_tab percent = 'none' shows n in title", {
  res <- cross_tab(mtcars, cyl, gear, percent = "none")
  expect_identical(attr(res, "title"), "Crosstable: cyl x gear (n)")
})

test_that("cross_tab default percent = 'none' with digits", {
  res <- cross_tab(mtcars, cyl, gear, percent = "none", output = "default")
  expect_output(print(res))
})

test_that("print.spicy_cross_table formats n row in column percent", {
  res <- cross_tab(mtcars, cyl, gear, percent = "column", output = "default")
  out <- capture.output(print(res))
  # Pin the full n row (│ is the table's vertical rule); anchored
  # so a wrong label or wrong counts cannot slip through.
  n_line <- out[grepl("^ n ", out)]
  expect_length(n_line, 1L)
  expect_match(n_line, "^ n +\u2502 +15 +12 +5 \u2502 +32 $")
})

test_that("print.spicy_cross_table formats n column in row percent", {
  res <- cross_tab(mtcars, cyl, gear, percent = "row", output = "default")
  out <- capture.output(print(res))
  # Pin the full header row: the n column must sit after Total.
  header <- out[grepl("^ Values ", out)]
  expect_length(header, 1L)
  expect_match(header, "^ Values +\u2502 +3 +4 +5 \u2502 +Total +n $")
})

test_that("cross_tab vector mode errors when only one vector given", {
  expect_error(
    cross_tab(c("A", "B")),
    "must provide both",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab vector mode with interaction by", {
  x <- c("A", "B", "A", "B", "A", "B")
  y <- c("X", "Y", "X", "Y", "X", "Y")
  g1 <- c("M", "M", "F", "F", "M", "F")
  g2 <- c("Y", "Y", "Y", "O", "O", "O")
  res <- cross_tab(x, y, by = interaction(g1, g2), output = "data.frame")
  expect_type(res, "list")
})

test_that("cross_tab with [[ extraction preserves var name", {
  d <- data.frame(a = c("X", "Y", "X"), b = c("M", "F", "M"))
  res <- cross_tab(d[["a"]], d[["b"]], output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab vector mode rejects non-numeric weights", {
  x <- c("A", "B", "A")
  y <- c("X", "Y", "X")
  expect_error(
    cross_tab(x, y, weights = c("a", "b", "c")),
    "numeric",
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab vector mode rejects mismatched by length", {
  x <- c("A", "B", "A")
  y <- c("X", "Y", "X")
  expect_error(
    cross_tab(x, y, by = c("G1", "G2")),
    "same length",
    class = "spicy_invalid_data"
  )
})

test_that("cross_tab with $ accessor extracts var name", {
  d <- data.frame(aa = c("X", "Y", "X"), bb = c("M", "F", "M"))
  res <- cross_tab(d$aa, d$bb, output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab skips stats when single non-empty column", {
  d <- data.frame(
    x = c("A", "A", "B", "B"),
    y = c("X", "X", "X", "X")
  )
  out <- capture.output(cross_tab(d, x, y))
  expect_false(any(grepl("\u03c7\u00b2", out)))
})

test_that("cross_tab weighted without stats shows weight note alone", {
  d <- data.frame(
    x = c("A", "B", "A", "B"),
    y = c("X", "Y", "X", "Y"),
    w = c(2, 3, 1, 4)
  )
  out <- capture.output(cross_tab(d, x, y, weights = w, include_stats = FALSE))
  # Pin the exact weight note line printed below the table.
  expect_true("Weight: w" %in% out)
})

test_that("cross_tab percent column default output", {
  out <- capture.output(cross_tab(mtcars, cyl, gear, percent = "column"))
  expect_identical(out[1], "Crosstable: cyl x gear (Column %)")
  expect_true(any(grepl("%", out)))
})

test_that("cross_tab percent row default output", {
  out <- capture.output(cross_tab(mtcars, cyl, gear, percent = "row"))
  expect_identical(out[1], "Crosstable: cyl x gear (Row %)")
  expect_true(any(grepl("%", out)))
})

test_that("cross_tab invalid assoc_measure errors with a classed condition", {
  expect_error(
    cross_tab(mtcars, cyl, gear, assoc_measure = "invalid"),
    class = "spicy_invalid_input"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, percent = "bogus"),
    class = "spicy_invalid_input"
  )
})

test_that("print.spicy_cross_table validates digits", {
  ct <- cross_tab(mtcars, cyl, am)
  expect_error(print(ct, digits = -1), class = "spicy_invalid_input")
  expect_error(print(ct, digits = 1.5), class = "spicy_invalid_input")
  expect_error(print(ct, digits = c(1, 2)), class = "spicy_invalid_input")
  expect_output(print(ct, digits = 2), "Crosstable")
})

test_that("cross_tab tryCatch fallback for complex x/y expressions", {
  d <- data.frame(a = c("X", "Y", "X"), b = c("M", "F", "M"))
  res <- cross_tab(d, a, b, output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab print without Values column", {
  d <- data.frame(x = c("A", "B"), y = c("X", "Y"))
  res <- cross_tab(d, x, y, output = "data.frame")
  names(res)[names(res) == "Values"] <- "Category"
  class(res) <- c("spicy_cross_table", "spicy_table", "data.frame")
  attr(res, "title") <- "Test (n)"
  out <- capture.output(print(res))
  expect_true(length(out) > 0)
})

test_that("cross_tab print uses digits=1 for percent titles", {
  d <- data.frame(x = c("A", "B", "A"), y = c("X", "Y", "X"))
  res <- cross_tab(d, x, y, percent = "row", output = "data.frame")
  class(res) <- c("spicy_cross_table", "spicy_table", class(res))
  attr(res, "title") <- "Table (Row %)"
  attr(res, "digits") <- NULL
  out <- capture.output(print(res))
  expect_true(length(out) > 0)
})

test_that("cross_tab vector mode with [[ symbol index extracts name", {
  d <- data.frame(aa = c("X", "Y", "X"), bb = c("M", "F", "M"))
  col <- "aa"
  res <- cross_tab(d[[col]], d[["bb"]], output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab vector mode with function-wrapped expression", {
  d <- data.frame(aa = c("x", "y", "x"), bb = c("M", "F", "M"))
  res <- cross_tab(toupper(d$aa), d$bb, output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab handles all-NA vector in make_levels", {
  res <- cross_tab(c(NA, NA), c("A", "B"), output = "data.frame")
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab DF mode with complex x/y expressions triggers tryCatch fallback", {
  d <- data.frame(
    a = c("X", "Y", "X", "Y"),
    b = c("M", "F", "M", "F"),
    c = c("P", "Q", "P", "Q")
  )
  res <- cross_tab(d, interaction(a, b), c, output = "data.frame")
  expect_s3_class(res, "data.frame")
  res2 <- cross_tab(d, c, interaction(a, b), output = "data.frame")
  expect_s3_class(res2, "data.frame")
})

test_that("cross_tab print uses digits=0 for count titles", {
  d <- data.frame(x = c("A", "B", "A"), y = c("X", "Y", "X"))
  res <- cross_tab(d, x, y, output = "data.frame")
  class(res) <- c("spicy_cross_table", "spicy_table", class(res))
  attr(res, "title") <- "Table (n)"
  attr(res, "digits") <- NULL
  out <- capture.output(print(res))
  expect_true(length(out) > 0)
})

test_that("cross_tab auto-renames internal Total/n margin columns on collision", {
  # Anti-regression for a silent data-corruption bug: when a y
  # level was literally named "n" or "Total", `cross_tab(percent
  # = "row")` and `percent = "column"` overwrote that user column
  # with row totals, producing a plausible-looking but corrupt
  # table. Now the function auto-picks a non-conflicting margin
  # column name (e.g. "n_1", "Total_1") and emits a
  # `spicy_renamed_column` warning, leaving the user's data
  # intact.

  # y/n coding: the user's "n" level (% of "no") is preserved;
  # the sample-size column gets renamed to "n_1".
  df_yn <- data.frame(
    group = c("A", "A", "A", "B", "B", "B"),
    answer = c("y", "n", "y", "n", "y", "n")
  )
  expect_warning(
    res <- cross_tab(df_yn, group, answer, percent = "row"),
    class = "spicy_renamed_column"
  )
  expect_true("n" %in% names(res)) # user data preserved
  expect_true("n_1" %in% names(res)) # margin column renamed
  expect_true("Total" %in% names(res)) # default margin name kept
  # User's "n" column holds the % of "no" answers (not row totals).
  # Group A: 1 n out of 3 -> 33.3%; Group B: 2 n out of 3 -> 66.7%.
  expect_equal(res$n[res$Values == "A"], 33.3)
  expect_equal(res$n[res$Values == "B"], 66.7)
  # Sample-size column ("n_1") holds the row counts.
  expect_equal(res$n_1[res$Values == "A"], 3)
  expect_equal(res$n_1[res$Values == "B"], 3)

  # User-level "Total": the user's Total level data preserved;
  # the margin column gets renamed to "Total_1".
  df_total <- data.frame(
    group = c("A", "A", "B", "B"),
    answer = c("Sub", "Total", "Sub", "Total")
  )
  expect_warning(
    res2 <- cross_tab(df_total, group, answer, percent = "column"),
    class = "spicy_renamed_column"
  )
  expect_true("Total" %in% names(res2)) # user data preserved
  expect_true("Total_1" %in% names(res2)) # margin renamed

  # `percent = "none"` does not touch the user's columns.
  expect_no_warning(
    cross_tab(df_yn, group, answer, percent = "none")
  )

  # `percent = "column"` with a y/n coding does NOT trigger a
  # rename: only "Total" is reserved as a column there (the "n"
  # for sample size is a row label in this layout, not a column).
  expect_no_warning(
    cross_tab(df_yn, group, answer, percent = "column")
  )

  # User-level "Values" collides with the row-identifier column.
  # Without the fix, R's data.frame() auto-renamed the user's
  # column to "Values.1" silently AND make_named_row() then
  # overwrote the totals row's identifier label with the
  # percentage value of the y-level (because both keyed on
  # "Values"). Now the row-identifier is renamed to "Values_1"
  # explicitly and the user's "Values" column carries the
  # correct percentages.
  df_values <- data.frame(
    group = c("A", "A", "A", "B", "B", "B"),
    answer = c("Yes", "Values", "Yes", "Values", "Yes", "Values")
  )
  expect_warning(
    res3 <- cross_tab(df_values, group, answer, percent = "row"),
    class = "spicy_renamed_column"
  )
  expect_true("Values" %in% names(res3)) # user's y-level data preserved
  expect_true("Values_1" %in% names(res3)) # row identifier renamed
  # User's "Values" column holds the % of "Values" answers per row.
  expect_equal(res3$Values[res3$Values_1 == "A"], 33.3)
  expect_equal(res3$Values[res3$Values_1 == "B"], 66.7)
  # Row identifier column carries the x-levels and the "Total"
  # summary label, untouched by the y-level data.
  expect_equal(res3$Values_1, c("A", "B", "Total"))
})

# ── 0.13.0 API audit (Lot 2) ─────────────────────────────────────────────

test_that("cross_tab discloses NA rows dropped from x and y", {
  df <- data.frame(
    x = c("A", "B", NA, "A", "B", NA),
    y = c("Y", "N", "Y", "N", "Y", NA)
  )
  res <- cross_tab(df, x, y)
  note <- attr(res, "note")
  # Rows 3 and 6 carry NAs (row 6 on both variables): the per-variable
  # counts overlap, so the note discloses the deduplicated row total.
  expect_match(
    note,
    "Missing values removed: 2 for x, 1 for y; 2 rows in total.",
    fixed = TRUE
  )
  # The disclosure does not change the tabulation itself: counts still
  # cover the complete cases only.
  expect_equal(attr(res, "n_total"), sum(stats::complete.cases(df)))
})

test_that("cross_tab NA disclosure names only variables that lost rows", {
  df <- data.frame(
    x = c("A", "B", "A", "B", "A", "B"),
    y = c("Y", "N", NA, "N", "Y", "N")
  )
  res <- cross_tab(df, x, y)
  note <- attr(res, "note")
  expect_match(note, "Missing values removed: 1 for y.", fixed = TRUE)
  expect_false(grepl("x (", note, fixed = TRUE))

  # Complete data: no disclosure line at all.
  res2 <- cross_tab(mtcars, cyl, gear)
  expect_false(grepl(
    "Missing values removed",
    attr(res2, "note"),
    fixed = TRUE
  ))
})

test_that("cross_tab NA disclosure stands alone without a stats note", {
  df <- data.frame(x = c("A", NA, "B", "A"), y = c("Y", "N", "N", "Y"))
  res <- cross_tab(df, x, y, include_stats = FALSE)
  expect_identical(attr(res, "note"), "Missing values removed: 1 for x.")
})

test_that("cross_tab lists the rows dropped for a missing `by` last", {
  df <- data.frame(
    x = c("A", "B", "A", "B", "A", NA),
    y = c("Y", "N", "Y", "N", "Y", "N"),
    g = c("g1", "g1", "g2", "g2", NA, "g1")
  )
  res <- suppressWarnings(cross_tab(df, x, y, by = g))
  # The row with no `g` leaves both tables, and both list it; the x NA
  # lives in group g1, so only g1 lists x.
  expect_match(
    attr(res[["g1"]], "note"),
    "Missing values removed: 1 for x, 1 for g.",
    fixed = TRUE
  )
  expect_match(
    attr(res[["g2"]], "note"),
    "Missing values removed: 1 for g.",
    fixed = TRUE
  )
})

test_that("the rows in total of cross_tab count the rows of a missing `by`", {
  df <- data.frame(
    x = c("A", "B", NA, "A", "B", NA, "A", "B"),
    y = c("Y", "N", "Y", "N", "Y", NA, "N", "Y"),
    g = c("g1", "g1", "g1", "g1", "g1", "g1", NA, NA)
  )
  res <- suppressWarnings(cross_tab(df, x, y, by = g))
  # Rows 3 and 6 miss x, row 6 y too: two rows, which overlap. Rows 7 and
  # 8 miss g, which took them out before x and y were counted: four rows.
  expect_match(
    attr(res[["g1"]], "note"),
    "Missing values removed: 2 for x, 1 for y, 2 for g; 4 rows in total.",
    fixed = TRUE
  )
})

test_that("cross_tab joins its missing values as the table functions do", {
  df <- data.frame(
    a = c("A", "B", NA, "A", "B", "A"),
    y = c("Y", "N", "Y", NA, "Y", "N")
  )
  names(df)[1L] <- "Region, coded"
  # A name holding a comma: the items take a semicolon (`.join_note_vars()`).
  expect_match(
    attr(suppressWarnings(cross_tab(df, `Region, coded`, y)), "note"),
    "Missing values removed: 1 for Region, coded; 1 for y; 2 rows in total.",
    fixed = TRUE
  )
})

test_that("cross_tab warns when a third positional argument is given in vector mode", {
  df <- data.frame(
    x = c("A", "B", "A", "B"),
    y = c("X", "Y", "X", "Y"),
    z = c("u", "v", "u", "v")
  )
  expect_warning(
    cross_tab(df$x, df$y, df$z, output = "data.frame"),
    class = "spicy_ignored_arg"
  )
  # The result is the x-by-y table: `z` plays no role.
  expect_identical(
    suppressWarnings(cross_tab(df$x, df$y, df$z, output = "data.frame")),
    cross_tab(df$x, df$y, output = "data.frame")
  )
})

test_that("cross_tab vector-mode `y` warning never forces the promise", {
  x <- c("A", "B", "A", "B")
  y <- c("X", "Y", "X", "Y")
  forced <- FALSE
  res <- suppressWarnings(
    cross_tab(
      x,
      y,
      y = {
        forced <- TRUE
        stop("never evaluated")
      },
      output = "data.frame"
    )
  )
  expect_false(forced)
  expect_s3_class(res, "data.frame")
})

test_that("cross_tab vector mode without a third argument stays silent", {
  expect_no_warning(
    cross_tab(c("A", "B", "A"), c("X", "Y", "X"), output = "data.frame")
  )
  expect_no_warning(
    cross_tab(
      c("A", "B", "A"),
      c("X", "Y", "X"),
      y = NULL,
      output = "data.frame"
    )
  )
})

test_that("cross_tab accepts logical weights in both modes (parity with freq)", {
  df <- data.frame(
    x = c("A", "B", "A", "B"),
    y = c("X", "Y", "X", "Y"),
    keep = c(TRUE, FALSE, TRUE, TRUE)
  )
  df$keep_num <- as.numeric(df$keep)

  res_lgl <- cross_tab(df, x, y, weights = keep, output = "data.frame")
  res_num <- cross_tab(df, x, y, weights = keep_num, output = "data.frame")
  expect_identical(res_lgl, res_num)

  res_vec <- cross_tab(df$x, df$y, weights = df$keep, output = "data.frame")
  res_vec_num <- cross_tab(
    df$x,
    df$y,
    weights = df$keep_num,
    output = "data.frame"
  )
  expect_identical(res_vec, res_vec_num)

  # Same weighted total as freq() on the margin.
  f <- freq(df$x, weights = df$keep, output = "data.frame")
  expect_equal(sum(f$n), sum(df$keep_num))
  expect_equal(
    attr(cross_tab(df, x, y, weights = keep), "n_total"),
    sum(df$keep_num)
  )

  # Everything else non-numeric is still rejected.
  expect_error(
    cross_tab(df, x, y, weights = factor(c("a", "b", "a", "b"))),
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab output = 'data.frame' returns a genuinely plain payload", {
  res <- cross_tab(mtcars, cyl, gear, output = "data.frame")
  expect_setequal(names(attributes(res)), c("names", "row.names", "class"))
  expect_identical(class(res), "data.frame")

  res_by <- cross_tab(mtcars, cyl, gear, by = am, output = "data.frame")
  for (el in res_by) {
    expect_setequal(names(attributes(el)), c("names", "row.names", "class"))
    expect_identical(class(el), "data.frame")
  }
})

test_that("cross_tab validates output with a classed error", {
  expect_error(
    cross_tab(mtcars, cyl, gear, output = "console"),
    class = "spicy_invalid_input"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, output = TRUE),
    class = "spicy_invalid_input"
  )
  # table_*()-only rendered engines are refused, not silently mapped.
  expect_error(
    cross_tab(mtcars, cyl, gear, output = "flextable"),
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab styled is defunct with a migration error", {
  expect_error(
    cross_tab(mtcars, cyl, gear, styled = TRUE),
    class = "spicy_defunct"
  )
  expect_error(
    cross_tab(mtcars, cyl, gear, styled = FALSE),
    class = "spicy_defunct"
  )
})

# Phase 3 matrix – critic:pkgrd-cond-defunct-contract (lot T4)

test_that("cross_tab's defunct error names the replacement and co-signals spicy_invalid_input", {
  expect_error(
    cross_tab(mtcars, cyl, gear, styled = TRUE),
    class = "spicy_invalid_input"
  )
  err <- tryCatch(
    cross_tab(mtcars, cyl, gear, styled = TRUE),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_defunct")
  expect_match(conditionMessage(err), "output", fixed = TRUE)
})

test_that("cross_tab validates `digits` like freq()", {
  for (bad in list(-1, 1.5, "a", c(1, 2), NA, NaN, Inf)) {
    expect_error(
      cross_tab(mtcars, cyl, gear, digits = bad),
      "non-negative integer",
      class = "spicy_invalid_input",
      info = paste("digits =", deparse(bad))
    )
  }
  # NULL keeps the context-dependent default; valid integers pass.
  expect_s3_class(
    cross_tab(mtcars, cyl, gear, digits = NULL, output = "data.frame"),
    "data.frame"
  )
  expect_s3_class(
    cross_tab(
      mtcars,
      cyl,
      gear,
      digits = 2,
      percent = "row",
      output = "data.frame"
    ),
    "data.frame"
  )
})

test_that("cross_tab() rejects bit64::integer64 x, y, and weights", {
  # Manually classed vector: inherits() is all the guard needs, and
  # this is exactly the shape a bare integer64 column has when bit64
  # is not loaded (raw int64 bit patterns in a double payload).
  i64 <- structure(c(9.9e-324, 1.5e-323, 9.9e-324), class = "integer64")
  f <- factor(c("a", "b", "a"))
  g <- factor(c("u", "u", "v"))
  expect_error(cross_tab(i64, g), class = "spicy_invalid_data")
  expect_error(cross_tab(f, i64), class = "spicy_invalid_data")
  expect_error(cross_tab(f, g, weights = i64), class = "spicy_invalid_data")
  df <- data.frame(x = f, y = g)
  df$w <- i64
  expect_error(cross_tab(df, x, y, weights = w), class = "spicy_invalid_data")
})

test_that("cross_tab() tabulates an explicit NA factor level as a category", {
  d <- data.frame(
    x = addNA(factor(c("a", "a", "b", NA, NA))),
    y = factor(c("u", "v", "u", "v", "u"))
  )
  ct <- cross_tab(d, x, y, include_stats = FALSE)
  # nothing is dropped: all 5 observations tabulate, no removal note
  expect_equal(attr(ct, "n_total"), 5)
  expect_null(attr(ct, "note"))
  vals <- ct$Values
  expect_true("NA" %in% vals)
  na_row <- ct[vals == "NA", , drop = FALSE]
  expect_equal(unname(unlist(na_row[c("u", "v")])), c(1, 1))
  # y-side explicit NA level becomes a column
  d2 <- data.frame(
    x2 = factor(c("a", "a", "b", "b", "a")),
    y2 = addNA(factor(c("u", NA, "u", "v", NA)))
  )
  ct2 <- cross_tab(d2, x2, y2, include_stats = FALSE)
  expect_true("NA" %in% names(ct2))
  expect_equal(attr(ct2, "n_total"), 5)
})

test_that("cross_tab() explicit NA level dodges a genuine 'NA' string level", {
  f <- addNA(factor(c("NA", "a", NA)))
  ct <- cross_tab(f, factor(c("u", "u", "v")), include_stats = FALSE)
  expect_setequal(ct$Values[1:3], c("a", "NA", "NA_1"))
  expect_equal(attr(ct, "n_total"), 3)
})

test_that("cross_tab() weighted count margins are round-of-sum, not sum-of-rounds", {
  x <- factor(c("a", "a", "b", "b", "b"))
  y <- factor(c("u", "v", "u", "v", "u"))
  w <- c(0.5, 1.5, 2.25, 0.25, 1.0)
  ct <- cross_tab(x, y, weights = w, include_stats = FALSE)
  total_row <- ct[nrow(ct), ]
  # stored margins are the exact weighted marginals, rounded only at
  # display time: column margins 3.75 / 1.75, grand total 5.5
  expect_equal(
    unname(unlist(total_row[c("u", "v", "Total")])),
    c(3.75, 1.75, 5.5)
  )
  # row margins stay exact too (row b: 3.25 + 0.25 = 3.5)
  expect_equal(ct$Total[ct$Values == "b"], 3.5)
  # printed Total row: round(3.75) = 4, round(1.75) = 2, round(5.5) = 6
  out <- capture.output(print(ct))
  expect_true(any(grepl("Total\\s+\u2502\\s+4\\s+2\\s+\u2502\\s+6", out)))
})

test_that("cross_tab() rescaled count margins agree with their own grand total", {
  x <- factor(c("a", "a", "b", "b", "b"))
  y <- factor(c("u", "v", "u", "v", "u"))
  w <- c(0.5, 1.5, 2.25, 0.25, 1.0)
  ct <- cross_tab(x, y, weights = w, rescale = TRUE, include_stats = FALSE)
  total_row <- ct[nrow(ct), ]
  expect_equal(
    sum(unname(unlist(total_row[c("u", "v")]))),
    total_row$Total
  )
  expect_equal(total_row$Total, 5) # rescaled to raw N
})

test_that("cross_tab() falls back to neutral names for inline expressions", {
  ct <- cross_tab(
    factor(c("a", "a", "b", "b")),
    factor(c("g1", "g1", "g2", "g2")),
    include_stats = FALSE
  )
  # a data value ("g2") must never pose as the variable name
  expect_identical(attr(ct, "title"), "Crosstable: x x y (n)")
  ct2 <- cross_tab(
    factor(c("a", "a", "b", "b", "b")),
    factor(c("u", "v", "u", "v", "u")),
    weights = c(2, 1, 1, 1, 3),
    include_stats = FALSE
  )
  # typed weights are printed as written, as in freq()
  expect_match(attr(ct2, "note"), "Weight: c(2, 1, 1, 1, 3)", fixed = TRUE)
  # symbol-derived names still win
  aa <- factor(c("a", "b", "a"))
  bb <- factor(c("u", "u", "v"))
  expect_identical(
    attr(cross_tab(aa, bb, include_stats = FALSE), "title"),
    "Crosstable: aa x bb (n)"
  )
})

test_that("cross_tab() refuses an empty-string level of `y` or `by`, and counts one of `x`", {
  skip_on_cran()
  d <- data.frame(
    r = c("a", "b", "a", "b", "a", "", "", "a"),
    c = c("x", "", "y", "x", "", "y", "x", "y"),
    k = c("x", "y", "y", "x", "x", "y", "x", "y"),
    s = c("s1", "s1", "s1", "s2", "s2", "", "", "s1"),
    stringsAsFactors = FALSE
  )
  # The column headed "V1" with an empty margin cell, and the stratum whose
  # rows split() lost without a word.
  expect_error(cross_tab(d, r, c), class = "spicy_invalid_input")
  expect_error(cross_tab(d$r, d$c), class = "spicy_invalid_input")
  expect_error(cross_tab(d, r, k, by = s), class = "spicy_invalid_input")
  # A declared level that no row holds is no column.
  kf <- factor(d$k, levels = c("x", "y", ""))
  expect_s3_class(
    cross_tab(d$r, kf, include_stats = FALSE),
    "spicy_cross_table"
  )
  # A level of `x` that is the empty string is a row, and counted.
  out <- cross_tab(d, r, k, output = "data.frame")
  expect_identical(out$Values, c("", "a", "b"))
  expect_equal(c(out$x, out$y), as.vector(table(d$r, d$k)))
})

test_that("a weighted count of 1e7 or more prints whole, not in scientific notation", {
  skip_on_cran()
  d <- data.frame(
    x = c("a", "b", "a"),
    y = c("u", "v", "v"),
    w = c(2.5e8, 3, 12)
  )
  counts <- capture.output(print(cross_tab(
    d,
    x,
    y,
    weights = w,
    rescale = FALSE,
    percent = "none"
  )))
  expect_true(any(grepl("250000000", counts, fixed = TRUE)))
  expect_true(any(grepl("250000012", counts, fixed = TRUE)))
  expect_false(any(grepl("e+08", counts, fixed = TRUE)))
  # The N column of a table of percentages too.
  pct <- capture.output(print(cross_tab(
    d,
    x,
    y,
    weights = w,
    rescale = FALSE,
    percent = "row"
  )))
  expect_true(any(grepl("250000012", pct, fixed = TRUE)))
  expect_false(any(grepl("e+08", pct, fixed = TRUE)))
})

test_that("cross_tab() of vectors takes a long expression as `by`", {
  skip_on_cran()
  x <- c("a", "b", "a", "b", "a", "b")
  y <- c("u", "u", "v", "v", "u", "v")
  z <- 1:6
  # Deparsed on several lines, the expression stopped the call.
  tabs <- cross_tab(
    x,
    y,
    by = ifelse(
      z > 3,
      "a value above the threshold",
      "a value at the threshold or below"
    ),
    include_stats = FALSE
  )
  expect_length(tabs, 2L)
  # `by` is named by its variable.
  title <- gsub("\u00A0", " ", attr(tabs[[1L]], "title"))
  expect_match(title, "| z = a value above the threshold", fixed = TRUE)
  crossed <- cross_tab(
    x,
    y,
    by = interaction(
      ifelse(z > 3, "a value above the threshold", "a value below it"),
      ifelse(z > 5, "the last value of the vector", "another value")
    ),
    include_stats = FALSE
  )
  expect_length(crossed, 3L)
})

test_that("cross_tab() names the weights as the regression note does", {
  skip_on_cran()
  d <- data.frame(
    x = c("a", "b", "a", "b"),
    y = c("u", "u", "v", "v"),
    w = c(1, 2, 3, 4),
    k = c(2, 1, 2, 1)
  )
  said <- function(...) attr(cross_tab(..., include_stats = FALSE), "note")
  expect_identical(said(d, x, y, weights = w), "Weight: w")
  expect_identical(said(d, x, y, weights = d$w), "Weight: w")
  expect_identical(said(d$x, d$y, weights = d$w), "Weight: w")
  # An expression is no longer named by one of its columns.
  expect_identical(said(d, x, y, weights = w * 2), "Weight: w * 2")
  expect_identical(said(d, x, y, weights = w * k), "Weight: w * k")
  expect_identical(said(d$x, d$y, weights = d$w * 2), "Weight: w * 2")
  # Values put in the call by do.call() have no name, as in freq().
  noted <- function(args) {
    attr(do.call(cross_tab, c(args, include_stats = FALSE)), "note")
  }
  expect_identical(
    noted(list(d, quote(x), quote(y), weights = d$w)),
    "Weight: (applied)"
  )
  expect_identical(
    noted(list(d$x, d$y, weights = d$w, rescale = TRUE)),
    "Weight: (applied) (rescaled)"
  )
  # A column a wrapper passes with `{{ }}` keeps its name.
  wrapper <- function(data, wt) {
    attr(
      cross_tab(data, x, y, weights = {{ wt }}, include_stats = FALSE),
      "note"
    )
  }
  expect_identical(wrapper(d, w), "Weight: w")
})

test_that("cross_tab() names interaction() by its arguments, commas included", {
  skip_on_cran()
  d <- data.frame(
    g = rep(c("u", "v"), 4),
    h = rep(c("a", "b"), each = 4),
    y = c(1, 3, 2, 5, 4, 6, 8, 7)
  )
  by_of <- function(...) {
    titles <- vapply(
      cross_tab(..., include_stats = FALSE),
      function(t) attr(t, "title"),
      character(1)
    )
    expect_gt(length(titles), 1L)
    titles <- gsub("\u00a0", " ", titles, fixed = TRUE)
    unique(sub(" = [^=]*$", "", sub("^[^|]*[|] ", "", titles)))
  }
  written <- "ifelse(y > 3, \"hi\", \"lo\") x h"
  expect_identical(
    by_of(d, g, h, by = interaction(ifelse(y > 3, "hi", "lo"), h)),
    written
  )
  expect_identical(
    by_of(d$g, d$h, by = interaction(ifelse(d$y > 3, "hi", "lo"), d$h)),
    written
  )
  # An option of interaction() is not one of its factors.
  expect_identical(
    by_of(d, g, h, by = interaction(g, h, drop = TRUE, sep = ", ")),
    "g x h"
  )
})

test_that("cross_tab() names a `{{ w }}` its caller left out", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b"), y = c("u", "v"), w = c(1, 2))
  f <- function(d, wt) {
    cross_tab(d, x, y, weights = {{ wt }}, include_stats = FALSE)
  }
  err <- expect_error(f(d), class = "spicy_invalid_input")
  expect_match(conditionMessage(err), "`wt` was not supplied", fixed = TRUE)
  expect_identical(attr(f(d, w), "note"), "Weight: w")
})
