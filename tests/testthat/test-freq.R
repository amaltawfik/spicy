test_that("freq() works with a simple numeric vector", {
  x <- c(1, 2, 2, 3, 3, 3, NA)
  df <- freq(x, output = "data.frame")

  expect_s3_class(df, "data.frame")
  expect_identical(names(df), c("value", "n", "prop", "valid_prop"))
  expect_equal(sum(df$n, na.rm = TRUE), length(x))
  expect_equal(round(sum(df$prop, na.rm = TRUE), 1), 1)
})


test_that("freq() works with a data.frame column", {
  df <- data.frame(cat = c("A", "B", "A", "C", "A", "B", "B", "C", "C", "C"))
  res <- freq(df, cat, output = "data.frame")

  expect_s3_class(res, "data.frame")
  expect_equal(sum(res$n, na.rm = TRUE), nrow(df))
  expect_identical(res$value, c("A", "B", "C"))
})

test_that("freq() requires x when data is a data.frame", {
  expect_error(
    freq(mtcars, output = "data.frame"),
    "must supply `x`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("freq() refuses a survey design and names the design-based table", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- data.frame(a = c("x", "y", "x", "y"), w = c(1, 2, 1, 2))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  for (des in list(design, survey::as.svrepdesign(design))) {
    err <- expect_error(freq(des, a), class = "spicy_wrong_regime")
    expect_match(
      conditionMessage(err),
      "table_categorical_svy(design, select = <x>)",
      fixed = TRUE
    )
    expect_error(freq(des), class = "spicy_wrong_regime")
  }
  # The design is the first thing wrong with the call.
  expect_error(freq(design, a, digits = 1.5), class = "spicy_wrong_regime")
})

test_that("freq() refuses a plain list", {
  skip_on_cran()
  l <- list(a = c(1, 2, 2), b = c("x", "y", "x"))
  expect_error(freq(l), class = "spicy_invalid_data")
  expect_error(freq(l, a), class = "spicy_invalid_data")
  # Both used to give a table: of the string "a", of one category
  # "c(1, 2, 2)".
  expect_error(freq(l, "a"), class = "spicy_invalid_data")
  expect_error(freq(list(c(1, 2, 2))), class = "spicy_invalid_data")
  # What it takes still passes.
  df <- data.frame(a = c(1, 2, 2))
  expect_identical(freq(df, a, output = "data.frame")$n, c(1, 2))
  expect_identical(
    freq(tibble::as_tibble(df), a, output = "data.frame")$n,
    c(1, 2)
  )
  expect_identical(freq(c(1, 2, 2), output = "data.frame")$n, c(1, 2))
  expect_identical(
    freq(factor(c("x", "y", "y")), output = "data.frame")$n,
    c(1, 2)
  )
  expect_identical(
    freq(matrix(c(1, 2, 2, 2), 2), output = "data.frame")$n,
    c(1, 3)
  )
  skip_if_not_installed("haven")
  lab <- haven::labelled(c(1, 2, 2), c(Low = 1, High = 2))
  expect_identical(freq(lab, output = "data.frame")$n, c(1, 2))
})


test_that("freq() handles labelled variables correctly", {
  library(labelled)

  x <- labelled(
    c(1, 2, 3, 1, 2, 3, 1, 2, NA),
    labels = c("Low" = 1, "Medium" = 2, "High" = 3)
  )
  var_label(x) <- "Satisfaction level"

  # Prefixed (default)
  f1 <- freq(x, labelled_levels = "prefixed", output = "data.frame")
  expect_identical(f1$value, c("[1] Low", "[2] Medium", "[3] High", NA))

  # Labels only
  f2 <- freq(x, labelled_levels = "labels", output = "data.frame")
  expect_identical(f2$value, c("Low", "Medium", "High", NA))

  # Underlying values only
  f1 <- freq(x, output = "data.frame")
  f2 <- freq(x, na_val = 1, output = "data.frame")

  # After recoding, there should be one fewer distinct category
  expect_true(length(unique(f2$value)) <= length(unique(f1$value)))
})


test_that("freq() handles weights and rescaling", {
  df <- data.frame(
    sexe = factor(c("Male", "Female", "Female", "Male", NA, "Female")),
    poids = c(12, 8, 10, 15, 7, 9)
  )

  # Weighted, rescaled
  f_rescaled <- freq(
    df,
    sexe,
    weights = poids,
    rescale = TRUE,
    output = "data.frame"
  )
  total_weighted <- sum(f_rescaled$n)
  expect_true(abs(total_weighted - nrow(df)) < 1e-6)

  # Weighted, not rescaled
  f_unscaled <- freq(
    df,
    sexe,
    weights = poids,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_true(sum(f_unscaled$n) > nrow(df))
})

test_that("freq() defaults to rescale = FALSE (raw weighted counts)", {
  df <- data.frame(x = c("A", "B"), w = c(2, 2))

  res_default <- freq(df, x, weights = w, output = "data.frame")
  res_raw <- freq(df, x, weights = w, rescale = FALSE, output = "data.frame")

  expect_equal(res_default, res_raw)
  expect_equal(sum(res_default$n), sum(df$w))
})

test_that("freq() honors options(spicy.rescale) like cross_tab()", {
  df <- data.frame(x = c("A", "B"), w = c(2, 2))

  withr::local_options(spicy.rescale = TRUE)
  res_opt <- freq(df, x, weights = w, output = "data.frame")
  expect_equal(sum(res_opt$n), nrow(df))

  # An explicit argument always wins over the option.
  res_explicit <- freq(
    df,
    x,
    weights = w,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_explicit$n), sum(df$w))
})

test_that("freq() rejects rescale when sum of weights is zero", {
  df <- data.frame(x = c("A", "B"), w = c(0, 0))
  expect_error(
    freq(df, x, weights = w, rescale = TRUE, output = "data.frame"),
    "strictly positive sum of weights",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})


test_that("freq() handles missing value recoding", {
  x <- labelled(
    c(1, 2, 3, 1, 2, 3, 1),
    labels = c("Low" = 1, "Medium" = 2, "High" = 3)
  )

  f1 <- freq(x, output = "data.frame")
  f2 <- freq(x, na_val = 1, output = "data.frame")

  # Compare NA frequencies in the output table
  na_count_f1 <- f1$n[f1$value == "<NA>"]
  na_count_f2 <- f2$n[f2$value == "<NA>"]

  # Handle case where <NA> row is missing
  na_count_f1 <- if (length(na_count_f1)) na_count_f1 else 0
  na_count_f2 <- if (length(na_count_f2)) na_count_f2 else 0

  # Expect the 'Low' category to be removed after recoding:
  # only Medium, High and the new NA row remain (prefixed default)
  expect_identical(f2$value, c("[2] Medium", "[3] High", NA))

  # Optionally, confirm total frequency unchanged (only recoded)
  expect_equal(
    round(sum(f1$n, na.rm = TRUE), 5),
    round(sum(f2$n, na.rm = TRUE), 5)
  )
})

test_that("freq() correctly sorts by frequency and name", {
  x <- c("Banana", "Apple", "Cherry", "Banana", "Apple", "Cherry", "Apple")

  f_plus <- freq(x, sort = "+", output = "data.frame")
  f_minus <- freq(x, sort = "-", output = "data.frame")
  f_name_plus <- freq(x, sort = "name+", output = "data.frame")
  f_name_minus <- freq(x, sort = "name-", output = "data.frame")

  # Frequency ascending/descending
  expect_true(f_plus$n[1] <= f_plus$n[length(f_plus$n)])
  expect_true(f_minus$n[1] >= f_minus$n[length(f_minus$n)])

  # Alphabetical order
  expect_equal(sort(f_name_plus$value), f_name_plus$value)
  expect_equal(sort(f_name_minus$value, decreasing = TRUE), f_name_minus$value)
})


test_that("freq() name-sort orders labelled variables by underlying code", {
  # Regression (audit finding name-sort-labelled-display-string):
  # sorting the prefixed display string ranked "[10] Ten" before
  # "[1] One" under C-collation. With codes visible ("prefixed" /
  # "values"), name-sort follows the code, as in SPSS AVALUE.
  s <- labelled::labelled(
    c(1, 2, 10, 10, 2, 1, 10),
    labels = c(One = 1, Two = 2, Ten = 10)
  )

  f_up <- freq(s, sort = "name+", output = "data.frame")
  expect_equal(f_up$value, c("[1] One", "[2] Two", "[10] Ten"))

  f_down <- freq(s, sort = "name-", output = "data.frame")
  expect_equal(f_down$value, c("[10] Ten", "[2] Two", "[1] One"))

  f_vals <- freq(
    s,
    sort = "name+",
    labelled_levels = "values",
    output = "data.frame"
  )
  expect_equal(f_vals$value, c("1", "2", "10"))

  # With labels only, no code is visible: labels sort alphabetically.
  f_labs <- freq(
    s,
    sort = "name+",
    labelled_levels = "labels",
    output = "data.frame"
  )
  expect_equal(f_labs$value, c("One", "Ten", "Two"))
})


test_that("freq() name-sort on labelled keeps the NA row last", {
  s <- labelled::labelled(
    c(1, 10, 2, NA),
    labels = c(One = 1, Two = 2, Ten = 10)
  )
  res <- freq(s, sort = "name-", output = "data.frame")
  expect_equal(res$value, c("[10] Ten", "[2] Two", "[1] One", NA))
})


test_that("freq() handles multiple data types correctly", {
  df <- data.frame(
    logical_col = c(TRUE, FALSE, TRUE, NA),
    date_col = as.Date(c("2023-01-01", "2023-01-02", "2023-01-01", NA)),
    posix_col = as.POSIXct(c(
      "2023-01-01 12:00",
      "2023-01-02 12:00",
      NA,
      "2023-01-02 12:00"
    )),
    char_col = c("a", "a", "b", NA),
    num_col = c(1, 1, 2, NA)
  )

  expect_s3_class(freq(df, logical_col, output = "data.frame"), "data.frame")
  expect_s3_class(freq(df, date_col, output = "data.frame"), "data.frame")
  expect_s3_class(freq(df, posix_col, output = "data.frame"), "data.frame")
  expect_s3_class(freq(df, char_col, output = "data.frame"), "data.frame")
  expect_s3_class(freq(df, num_col, output = "data.frame"), "data.frame")
})


test_that("freq() handles invalid weight and sort arguments", {
  x <- c(1, 2, 3)
  expect_error(
    freq(x, weights = c(-1, 0, 1)),
    "must be non-negative",
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(x, weights = c(1, 2)),
    "same length",
    class = "spicy_invalid_data"
  )
  expect_error(
    freq(x, sort = "wrong"),
    "Invalid value for 'sort'",
    class = "spicy_invalid_input"
  )
})


test_that("freq() returns the default table visibly (auto-print model)", {
  x <- c("A", "B", "B", "C")
  expect_visible(freq(x, output = "default"))
})

test_that("freq() no longer prints as a side effect on assignment", {
  out <- capture.output(f <- freq(c("A", "B", "B")))
  expect_length(out, 0L)
  expect_s3_class(f, "spicy_freq_table")
  # Explicit print still renders the table.
  expect_true(length(capture.output(print(f))) > 0L)
})

test_that("freq() rejects unknown arguments now that `...` is gone", {
  # The old `...` forwarded to a print method that ignored everything;
  # typos were silently swallowed. Base R's unused-argument error is
  # locale-dependent, so only the error itself is asserted.
  expect_error(freq(c(1, 2), srot = "-"))
  expect_error(freq(c(1, 2), lines_color = "red"))
})

test_that("freq() cum = TRUE adds cumulative columns", {
  x <- c("A", "B", "B", "C")
  res <- freq(x, cum = TRUE, output = "data.frame")
  expect_identical(
    names(res),
    c("value", "n", "prop", "valid_prop", "cum_prop", "cum_valid_prop")
  )
  cum_vals <- res$cum_prop[!is.na(res$cum_prop)]
  expect_equal(cum_vals[length(cum_vals)], 1)
})

test_that("freq() valid = FALSE keeps valid_prop as NA", {
  x <- c(1, 2, 2, NA)
  res <- freq(x, valid = FALSE, output = "data.frame")
  expect_identical(names(res), c("value", "n", "prop", "valid_prop"))
  expect_true(all(is.na(res$valid_prop)))
})

test_that("freq() valid = TRUE includes valid_prop", {
  x <- c(1, 2, 2, NA)
  res <- freq(x, valid = TRUE, output = "data.frame")
  expect_identical(names(res), c("value", "n", "prop", "valid_prop"))
})

test_that("freq() labelled_levels = 'values' shows raw values", {
  skip_if_not_installed("labelled")
  x <- labelled::labelled(c(1, 2, 3), labels = c(A = 1, B = 2, C = 3))
  res <- freq(x, labelled_levels = "values", output = "data.frame")
  expect_identical(res$value, c("1", "2", "3"))
})

test_that("freq() with factor input works directly", {
  f <- factor(c("x", "y", "x", "z"))
  res <- freq(f, output = "data.frame")
  expect_s3_class(res, "data.frame")
  expect_equal(sum(res$n, na.rm = TRUE), 4)
})

test_that("freq() works with a tibble input", {
  tib <- tibble::tibble(
    x = c("A", "B", "B", "C", "A", "B"),
    w = c(1, 2, 3, 4, 5, 6)
  )

  # Bare-name column extraction
  res_unweighted <- freq(tib, x, output = "data.frame")
  expect_s3_class(res_unweighted, "data.frame")
  expect_equal(sum(res_unweighted$n), 6L)
  expect_setequal(res_unweighted$value, c("A", "B", "C"))

  # Bare-name weight resolves through the data mask (tidy-eval)
  res_weighted <- freq(
    tib,
    x,
    weights = w,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_weighted$n), sum(tib$w))
})

test_that("freq() works with a tibble containing a labelled column", {
  skip_if_not_installed("labelled")

  tib <- tibble::tibble(
    sat = labelled::labelled(
      c(1, 2, 3, 1, 2),
      labels = c(Low = 1, Mid = 2, High = 3)
    )
  )

  res <- freq(tib, sat, output = "data.frame")
  expect_s3_class(res, "data.frame")
  expect_equal(sum(res$n), 5L)
  # Default labelled_levels = "prefixed"
  expect_identical(res$value, c("[1] Low", "[2] Mid", "[3] High"))
})

test_that("freq() preserves footer metadata when input is a tibble", {
  tib <- tibble::tibble(
    x = c("A", "B", "B"),
    w = c(2, 3, 5)
  )
  res <- freq(tib, x, weights = w)

  expect_equal(attr(res, "var_name"), "x")
  expect_equal(attr(res, "data_name"), "tib")
  expect_true(isTRUE(attr(res, "weighted")))
  expect_equal(attr(res, "weight_var"), "w")
})

test_that("freq() cum + weighted works", {
  df <- data.frame(x = c("A", "B", "C"), w = c(2, 3, 5))
  res <- freq(df, x, weights = w, cum = TRUE, output = "data.frame")
  expect_identical(
    names(res),
    c("value", "n", "prop", "valid_prop", "cum_prop", "cum_valid_prop")
  )
})

test_that("freq() na_val with plain vector", {
  x <- c(1, 2, 3, 99, 99)
  res <- freq(x, na_val = 99, output = "data.frame")
  n_na <- res$n[is.na(res$value)]
  expect_equal(n_na, 2)
})

test_that("freq() errors with non-finite weights", {
  expect_error(
    freq(c(1, 2), weights = c(1, Inf)),
    "finite",
    class = "spicy_invalid_input"
  )
})

test_that("freq() rejects non-numeric weights with a clear type error", {
  # Without the upfront type guard, character weights pass the
  # `< 0` comparison via lexicographic coercion and only crash at
  # `is.finite` with a misleading "finite numeric values" message.
  expect_error(
    freq(c(1, 2, 3), weights = c("a", "b", "c")),
    "must be a numeric or logical vector",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2, 3), weights = factor(c("a", "b", "c"))),
    "must be a numeric or logical vector",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2, 3), weights = list(1, 2, 3)),
    "must be a numeric or logical vector",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("freq() accepts logical weights via implicit coercion", {
  # TRUE = 1, FALSE = 0 – common shorthand for "include / exclude"
  # weighting in survey contexts. Locks in the supported type set.
  res <- freq(
    c("A", "B", "C"),
    weights = c(TRUE, FALSE, TRUE),
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res$n), 2)
  expect_equal(res$n[res$value == "B"], 0)
})

test_that("freq() default output has class spicy_freq_table", {
  res <- freq(c("A", "B", "A"))
  expect_s3_class(res, "spicy_freq_table")
})

test_that("freq() cum + valid shows cumulative valid column", {
  x <- c("A", "B", "B", NA)
  res <- freq(x, cum = TRUE, valid = TRUE, output = "data.frame")
  expect_identical(
    names(res),
    c("value", "n", "prop", "valid_prop", "cum_prop", "cum_valid_prop")
  )
})

test_that("freq() default weighted output is returned visibly", {
  df <- data.frame(x = c("A", "B", "C"), w = c(2, 3, 5))
  expect_visible(freq(df, x, weights = w, output = "default"))
})

test_that("freq() labelled with non-numeric na_val warns", {
  skip_if_not_installed("labelled")
  x <- labelled::labelled(c(1, 2, 3), labels = c(A = 1, B = 2, C = 3))
  expect_warning(
    freq(x, na_val = "A", output = "data.frame"),
    "underlying numeric value"
  )
})

test_that("freq() default cum output is returned visibly", {
  expect_visible(freq(c("A", "B", "B"), cum = TRUE, output = "default"))
})

test_that("freq() errors when weight variable not found", {
  df <- data.frame(x = c("A", "B", "C"))
  expect_error(
    freq(df, x, weights = nonexistent_var, output = "data.frame"),
    "not found",
    class = "spicy_missing_column"
  )
})

test_that("freq() accepts literal `weights = NULL` as no weighting", {
  df <- data.frame(x = c("A", "B", "C"))

  expect_silent({
    res <- freq(df, x, weights = NULL, output = "data.frame")
  })
  expect_equal(sum(res$n), 3L)
})

test_that("freq() supports the `weights = if (cond) wts else NULL` pattern", {
  df <- data.frame(x = c("A", "B", "C"))
  my_w <- c(2, 3, 5)

  use_w <- FALSE
  res_off <- freq(
    df,
    x,
    weights = if (use_w) my_w else NULL,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_off$n), 3L)

  use_w <- TRUE
  res_on <- freq(
    df,
    x,
    weights = if (use_w) my_w else NULL,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_on$n), 10L)
})

test_that("freq() resolves column refs inside compound weight expressions", {
  # Tidy-eval makes `data` available as a mask, so column references
  # nested inside an `if/else` (or any other expression) work.
  df <- data.frame(x = c("A", "B", "C"), w = c(2, 3, 5))

  use_w <- TRUE
  res_on <- freq(
    df,
    x,
    weights = if (use_w) w else NULL,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_on$n), 10L)

  use_w <- FALSE
  res_off <- freq(
    df,
    x,
    weights = if (use_w) w else NULL,
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_off$n), 3L)
})

test_that("freq() treats a variable holding NULL as no weighting", {
  df <- data.frame(x = c("A", "B", "C"))
  my_w <- NULL

  expect_silent({
    res <- freq(df, x, weights = my_w, output = "data.frame")
  })
  expect_equal(sum(res$n), 3L)
})

test_that("freq() with `weights = NULL` carries no weighting metadata", {
  df <- data.frame(x = c("A", "B", "C"))
  res <- freq(df, x, weights = NULL)

  expect_false(isTRUE(attr(res, "weighted")))
  expect_null(attr(res, "weight_var"))
})

test_that("freq() cum + valid default output is returned visibly", {
  x <- c("A", "B", NA, "A")
  expect_visible(freq(x, cum = TRUE, valid = TRUE, output = "default"))
})

test_that("freq() warns when data is vector and x is given", {
  expect_warning(
    res <- freq(c(1, 2, 3), x = c(4, 5, 6), output = "data.frame"),
    "ignored"
  )
  expect_s3_class(res, "data.frame")
})

test_that("freq() aligns data_name on x when both data and x are vectors", {
  res <- suppressWarnings(freq(c(1, 2, 3), x = c(4, 5, 6)))

  expect_equal(attr(res, "var_name"), "c(4, 5, 6)")
  expect_equal(attr(res, "data_name"), attr(res, "var_name"))
})

test_that("freq() footer does not reveal the ignored `data` vector name", {
  out <- capture.output(
    suppressWarnings(freq(c(1, 2, 3), x = c(4, 5, 6)))
  )

  # The analyzed vector (x) appears in the title and the footer;
  # the ignored `data` vector must not appear anywhere.
  expect_false(any(grepl("c\\(1, 2, 3\\)", out)))
  expect_true("Frequency table: c(4, 5, 6)" %in% out)
  expect_true("Data: c(4, 5, 6)" %in% out)
})

test_that("freq() errors with invalid digits", {
  expect_error(
    freq(c(1, 2), digits = -1),
    "non-negative",
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), digits = "a"),
    "non-negative",
    class = "spicy_invalid_input"
  )
})

test_that("freq() rejects non-finite digits with the same friendly message", {
  # is.finite() catches NA, NaN, Inf and -Inf in one check. Without
  # this guard, `digits = NA` would crash inside the validation `if`
  # with "missing value where TRUE/FALSE needed", and `digits = Inf`
  # would crash later in `format(..., nsmall = Inf)`.
  # Since 0.11.0 the message also mentions "integer" -- digits is now
  # required to be a non-negative integer for cross-package consistency.
  for (bad in list(NA, NA_real_, NA_integer_, NaN, Inf, -Inf)) {
    expect_error(
      freq(c(1, 2), digits = bad),
      "non-negative integer",
      fixed = TRUE,
      class = "spicy_invalid_input",
      info = paste("digits =", deparse(bad))
    )
  }
})

test_that("freq() rejects non-integer `digits` values", {
  # 0.11.0 tightens `digits` to a non-negative integer (matches the
  # rest of the table_*() / cross_tab() family).
  expect_error(
    freq(c(1, 2), digits = 1.5),
    "non-negative integer",
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), digits = -1),
    "non-negative integer",
    class = "spicy_invalid_input"
  )
  expect_silent(freq(c(1, 2), digits = 0L, output = "data.frame"))
  expect_silent(freq(c(1, 2), digits = 3, output = "data.frame")) # 3.0 -> 3L OK
})

test_that("freq() validates `decimal_mark`", {
  expect_error(
    freq(c(1, 2), decimal_mark = ";"),
    "decimal_mark",
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), decimal_mark = c(".", ",")),
    "decimal_mark",
    class = "spicy_invalid_input"
  )
})

test_that("freq() honors `decimal_mark = ',' in the printed percentages", {
  out <- capture.output(freq(c(1, 1, 2, 2, 2), decimal_mark = ","))
  # Pin the complete body and Total rows (\u2502 is the box-bar column separator)
  expect_true(" Valid      \u2502 1               2       40,0 " %in% out)
  expect_true("            \u2502 2               3       60,0 " %in% out)
  expect_true(" Total      \u2502                 5      100,0 " %in% out)
  expect_false(any(grepl("\\b\\d+\\.\\d", out)))
})

test_that("freq() takes its default decimal mark from the language", {
  # Decision 44: the locale supplies the DEFAULT; an argument you type
  # wins, even when it is the package default.
  en <- capture.output(freq(c(1, 1, 2, 2, 2)))
  withr::local_options(spicy.language = "fr")
  fr <- capture.output(freq(c(1, 1, 2, 2, 2)))
  expect_true(any(grepl("40,0", fr, fixed = TRUE)))
  expect_false(any(grepl("[0-9]\\.[0-9]", fr)))
  # The mark is frozen on the object at build time, like every other
  # formatting argument.
  expect_identical(attr(freq(c(1, 1, 2)), "decimal_mark"), ",")
  # The argument still wins, and then the numbers are the English ones.
  typed <- capture.output(freq(c(1, 1, 2, 2, 2), decimal_mark = "."))
  expect_true(any(grepl("40.0", typed, fixed = TRUE)))
  # The English rendering itself has not moved.
  expect_true(any(grepl("40.0", en, fixed = TRUE)))
  # `missing()` is the detector, so it has to survive a constructed
  # call: absent from the argument list means absent.
  expect_identical(
    attr(do.call(freq, list(data = c(1, 1, 2))), "decimal_mark"),
    ","
  )
  expect_identical(
    attr(
      do.call(freq, list(data = c(1, 1, 2), decimal_mark = ".")),
      "decimal_mark"
    ),
    "."
  )
})

test_that("a language that carries no locale leaves freq() on the point", {
  withr::local_options(spicy.language = "en")
  out <- capture.output(freq(c(1, 1, 2, 2, 2)))
  expect_true(any(grepl("40.0", out, fixed = TRUE)))
  expect_false(any(grepl("[0-9],[0-9]", out)))
})

test_that("freq() rejects pathological sort values with the friendly message", {
  # Without `is.character` / `length == 1L` / `!is.na` guards, `sort = NULL`
  # crashed with "argument is of length zero" (logical(0) inside `if`),
  # `sort = NA` crashed with "missing value where TRUE/FALSE needed",
  # and `sort = c("+", "-")` warned about length and silently took the
  # first element.
  for (bad in list(NULL, NA_character_, NA, c("+", "-"), 1L, "")) {
    if (identical(bad, "")) {
      next # "" is a valid sort value, skip
    }
    expect_error(
      freq(c(1, 2), sort = bad),
      "Invalid value for 'sort'",
      fixed = TRUE,
      class = "spicy_invalid_input",
      info = paste("sort =", deparse(bad))
    )
  }
})

test_that("freq() validates logical arguments up front", {
  # Reuses validate_varlist_logical() – same error message format
  # as varlist() / code_book(), so users get a consistent diagnostic
  # across the package.
  expect_error(
    freq(c(1, 2), valid = "yes"),
    "`valid` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), valid = NA),
    "`valid` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), valid = c(TRUE, FALSE)),
    "`valid` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )

  expect_error(
    freq(c(1, 2), cum = "yes"),
    "`cum` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), cum = NA),
    "`cum` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )

  expect_error(
    freq(c(1, 2), rescale = "no"),
    "`rescale` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), rescale = NA),
    "`rescale` must be TRUE or FALSE",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("freq() validates output with a classed error", {
  expect_error(
    freq(c(1, 2), output = "yes"),
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), output = NA),
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), output = TRUE),
    class = "spicy_invalid_input"
  )
  # table_*()-only rendered engines are refused, not silently mapped.
  expect_error(
    freq(c(1, 2), output = "tinytable"),
    class = "spicy_invalid_input"
  )
})

test_that("freq() styled is defunct with a migration error", {
  expect_error(freq(c(1, 2), styled = TRUE), class = "spicy_defunct")
  expect_error(freq(c(1, 2), styled = FALSE), class = "spicy_defunct")
  expect_error(freq(c(1, 2), styled = NULL), class = "spicy_defunct")
})

# Phase 3 matrix – critic:pkgrd-cond-defunct-contract (lot T4)

test_that("the defunct error names the replacement and co-signals spicy_invalid_input", {
  # ?spicy: 'the message names the replacement. Signaled together with
  # spicy_invalid_input so generic input handlers still catch it.'
  expect_error(freq(c(1, 2), styled = TRUE), class = "spicy_invalid_input")
  err <- tryCatch(freq(c(1, 2), styled = TRUE), error = function(e) e)
  expect_s3_class(err, "spicy_defunct")
  expect_match(conditionMessage(err), "output", fixed = TRUE)
})

test_that("freq() validates sort early", {
  expect_error(
    freq(c(1, 2), sort = "bad"),
    "Invalid value for 'sort'",
    class = "spicy_invalid_input"
  )
})

test_that("freq() sort error message lists the valid default \"\"", {
  expect_error(
    freq(c(1, 2), sort = "bogus"),
    "Use '' (no sorting), '+', '-', 'name+', or 'name-'.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("freq() warns with NA weights and reports the count", {
  df <- data.frame(x = c("A", "B", "C"), w = c(1, NA, 3))
  expect_warning(
    res <- freq(df, x, weights = w, output = "data.frame"),
    "1 NA value in `weights`"
  )
})

test_that("freq() drops NA-weighted rows and rescales over the remaining (0.11.0)", {
  # Since spicy 0.11.0 NA-weighted observations are dropped from the
  # table entirely (matches `cross_tab()`); the previous behavior
  # (NA -> 0 with rescale to length(weights)) inflated `n_total` and
  # biased the rescale denominator.
  df <- data.frame(x = c("A", "B", "C", "D"), w = c(1, 2, NA, NA))

  res_rescaled <- suppressWarnings(
    freq(df, x, weights = w, rescale = TRUE, output = "data.frame")
  )
  res_unrescaled <- suppressWarnings(
    freq(df, x, weights = w, rescale = FALSE, output = "data.frame")
  )

  # Two rows survive (A, B); the NA-weighted C, D are dropped.
  expect_setequal(res_rescaled$value, c("A", "B"))
  expect_setequal(res_unrescaled$value, c("A", "B"))

  # Rescaled: total weighted N equals number of kept rows = 2.
  expect_equal(sum(res_rescaled$n), 2)
  # Unrescaled: total = sum of the surviving (non-NA) weights = 1 + 2 = 3.
  expect_equal(sum(res_unrescaled$n), 3)
})

test_that("freq() keeps the variable label when NA weights drop rows", {
  # Regression (audit finding var-label-lost-na-weight-drop): base `[`
  # subsetting stripped the `label` attribute from a plain atomic
  # vector, losing the Label footer on the NA-weight path.
  df <- data.frame(v = c(1, 2, 2, 3), w = c(1, 1, NA, 1))
  attr(df$v, "label") <- "Plain numeric with label"

  res <- suppressWarnings(freq(df, v, weights = w))
  expect_identical(attr(res, "var_label"), "Plain numeric with label")
  expect_identical(attr(res, "class_name"), "numeric")

  # Control: no NA weights, label present either way.
  res_ok <- freq(df, v)
  expect_identical(attr(res_ok, "var_label"), "Plain numeric with label")
})

test_that("freq() errors when total frequency is zero", {
  expect_error(
    freq(character(0), output = "data.frame"),
    "Total frequency is zero",
    class = "spicy_invalid_data"
  )
  expect_error(
    freq(
      c("A", "B"),
      weights = c(0, 0),
      rescale = FALSE,
      output = "data.frame"
    ),
    "Total frequency is zero",
    class = "spicy_invalid_data"
  )
})

test_that("freq() NA representation is consistent with and without weights", {
  x <- c("A", "B", NA)
  res_plain <- freq(x, output = "data.frame")
  df <- data.frame(x = x, w = c(1, 2, 3))
  res_weighted <- freq(df, x, weights = w, output = "data.frame")

  # Both should use true NA, not "<NA>" string
  expect_true(any(is.na(res_plain$value)))
  expect_true(any(is.na(res_weighted$value)))
  expect_false(any(res_plain$value == "<NA>", na.rm = TRUE))
  expect_false(any(res_weighted$value == "<NA>", na.rm = TRUE))
})

test_that("freq() cum_valid_prop is NA for missing rows", {
  x <- c("A", "B", NA, "A")
  res <- freq(x, cum = TRUE, valid = TRUE, output = "data.frame")
  na_row <- res[is.na(res$value), ]
  expect_true(is.na(na_row$cum_valid_prop))
})

test_that("freq() output = 'data.frame' returns plain data.frame", {
  res <- freq(c("A", "B"), output = "data.frame")
  expect_equal(class(res), "data.frame")
  expect_false(inherits(res, "spicy_freq_table"))
})

test_that("freq() output = 'data.frame' strips spicy metadata attributes", {
  df <- data.frame(
    x = c("A", "B", "C"),
    w = c(1, 2, 3)
  )
  res <- freq(df, x, weights = w, cum = TRUE, output = "data.frame")
  spicy_attrs <- c(
    "digits",
    "data_name",
    "var_name",
    "var_label",
    "class_name",
    "n_total",
    "n_valid",
    "weighted",
    "rescaled",
    "weight_var"
  )
  for (a in spicy_attrs) {
    expect_null(attr(res, a), info = paste("attribute", a))
  }
  expect_setequal(
    names(attributes(res)),
    c("names", "row.names", "class")
  )
})

test_that("freq() default output visibly returns an object carrying metadata", {
  df <- data.frame(x = c("A", "B", "C"), w = c(1, 2, 3))
  res <- withVisible(freq(df, x, weights = w))
  expect_true(res$visible)
  expect_s3_class(res$value, "spicy_freq_table")
  expect_equal(attr(res$value, "digits"), 1)
  expect_true(isTRUE(attr(res$value, "weighted")))
  expect_equal(attr(res$value, "weight_var"), "w")
})

test_that("freq() weights from a qualified expression win over data lookup", {
  # Two data frames share a column name `w` but hold different weights.
  # freq(df1, x, weights = df2$w) must use df2$w, not df1$w.
  df1 <- data.frame(x = c("A", "B", "C"), w = c(1, 1, 1))
  df2 <- data.frame(w = c(10, 20, 30))

  res_qualified <- freq(
    df1,
    x,
    weights = df2$w,
    rescale = FALSE,
    output = "data.frame"
  )
  res_bare <- freq(df1, x, weights = w, rescale = FALSE, output = "data.frame")

  expect_equal(sum(res_qualified$n), 60)
  expect_equal(sum(res_bare$n), 3)

  # Qualified expression also works with [[ ]]
  res_brackets <- freq(
    df1,
    x,
    weights = df2[["w"]],
    rescale = FALSE,
    output = "data.frame"
  )
  expect_equal(sum(res_brackets$n), 60)
})

test_that("freq() cum_prop stays monotonic with sort and missing values", {
  # When sort pushes frequent categories to the top, the NA row must still
  # be placed at the end so the valid block's cum_prop rises monotonically
  # from 0 toward the total-valid share.
  x <- c("A", "A", "A", "B", "B", "C", NA, NA)
  res <- freq(x, sort = "-", cum = TRUE, output = "data.frame")

  na_pos <- which(is.na(res$value))
  expect_equal(na_pos, nrow(res))

  valid_cum <- res$cum_prop[seq_len(nrow(res) - 1L)]
  expect_true(all(diff(valid_cum) >= 0))
  expect_equal(res$cum_prop[nrow(res)], 1)

  valid_cv <- res$cum_valid_prop[seq_len(nrow(res) - 1L)]
  expect_true(all(diff(valid_cv) >= 0))
  expect_equal(valid_cv[length(valid_cv)], 1)
  expect_true(is.na(res$cum_valid_prop[nrow(res)]))
})

test_that("freq() drops unused factor levels from the output", {
  # Documented Stata-style behavior: declared-but-unobserved levels
  # are not shown. Schema-level inspection lives in varlist() /
  # code_book(factor_levels = "all").
  x <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
  res <- freq(x, output = "data.frame")

  expect_equal(nrow(res), 2L)
  expect_setequal(res$value, c("a", "b"))
  expect_false("c" %in% res$value)
})

test_that("freq() factor_levels = 'all' keeps unused factor levels with n = 0", {
  x <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
  res <- freq(x, factor_levels = "all", output = "data.frame")

  expect_equal(nrow(res), 3L)
  expect_setequal(res$value, c("a", "b", "c"))
  expect_equal(res$n[res$value == "c"], 0)
  expect_equal(res$prop[res$value == "c"], 0)
  # Sum still equals length(x): the n = 0 row contributes nothing.
  expect_equal(sum(res$n), 3L)
})

test_that("freq() factor_levels = 'all' keeps unused labelled levels", {
  skip_if_not_installed("labelled")
  x <- labelled::labelled(
    c(1, 2, 1),
    labels = c(Low = 1, Mid = 2, High = 3)
  )
  res <- freq(x, factor_levels = "all", output = "data.frame")

  expect_equal(nrow(res), 3L)
  expect_identical(res$value, c("[1] Low", "[2] Mid", "[3] High"))
  expect_equal(res$n[res$value == "[3] High"], 0)
})

test_that("freq() factor_levels = 'all' keeps weighted unused levels at n = 0", {
  # tapply() returns NA for empty groups; freq() must coerce those
  # to 0 so the table shows the unused level with `n = 0` rather
  # than a stray `n = NA` row.
  df <- data.frame(
    x = factor(c("a", "b", "a"), levels = c("a", "b", "c")),
    w = c(2, 3, 5)
  )
  res <- freq(
    df,
    x,
    weights = w,
    factor_levels = "all",
    rescale = FALSE,
    output = "data.frame"
  )

  expect_equal(nrow(res), 3L)
  expect_equal(res$n[res$value == "c"], 0)
  expect_equal(sum(res$n), sum(df$w))
})

test_that("freq() factor_levels = 'all' interacts cleanly with sort and cum", {
  x <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))

  # sort = "+" (freq ascending): unused level (n = 0) comes first
  res_asc <- freq(x, factor_levels = "all", sort = "+", output = "data.frame")
  expect_equal(res_asc$value[1], "c")

  # sort = "-" (freq descending): unused level lands at the end
  res_desc <- freq(x, factor_levels = "all", sort = "-", output = "data.frame")
  expect_equal(res_desc$value[nrow(res_desc)], "c")

  # cum_prop monotone, reaches 1, stays at 1 across the n = 0 row
  res_cum <- freq(x, factor_levels = "all", cum = TRUE, output = "data.frame")
  expect_true(all(diff(res_cum$cum_prop) >= 0))
  expect_equal(res_cum$cum_prop[nrow(res_cum)], 1)
})

test_that("freq() factor_levels = 'all' interacts with na_val", {
  # na_val recodes some values as NA, but the original levels stay
  # in the factor's `levels` attribute – so factor_levels = "all"
  # still shows them with n = 0 alongside the new NA row.
  skip_if_not_installed("labelled")
  x <- labelled::labelled(
    c(1, 2, 1),
    labels = c(Low = 1, Mid = 2, High = 3)
  )
  res <- freq(x, na_val = 1, factor_levels = "all", output = "data.frame")

  # Low (recoded to NA, n = 0), Mid (1), High (unused, n = 0), NA (2)
  expect_equal(nrow(res), 4L)
  expect_true(any(is.na(res$value)))
  expect_equal(sum(res$n[!is.na(res$value)]), 1)
  expect_equal(res$n[is.na(res$value)], 2)
})

test_that("freq() factor_levels = 'all' is a no-op for plain character vectors", {
  # Numeric / character / logical have no declared levels – the
  # argument has nothing to do, output identical to "observed".
  res_obs <- freq(
    c("a", "b", "a"),
    factor_levels = "observed",
    output = "data.frame"
  )
  res_all <- freq(
    c("a", "b", "a"),
    factor_levels = "all",
    output = "data.frame"
  )

  expect_equal(res_obs, res_all)
})

test_that("freq() validates factor_levels", {
  expect_error(
    freq(c(1, 2), factor_levels = "bogus"),
    'must be "observed" or "all"',
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), factor_levels = NA_character_),
    'must be "observed" or "all"',
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    freq(c(1, 2), factor_levels = c("observed", "bad")),
    'must be "observed" or "all"',
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("freq() default factor_levels preserves current behavior", {
  # Regression guard: omitting the argument equals "observed".
  x <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
  expect_equal(
    freq(x, output = "data.frame"),
    freq(x, factor_levels = "observed", output = "data.frame")
  )
})

test_that("freq() drops unused labelled values from the output", {
  skip_if_not_installed("labelled")

  x <- labelled::labelled(
    c(1, 2, 1),
    labels = c(Low = 1, Mid = 2, High = 3)
  )
  res <- freq(x, output = "data.frame")

  expect_equal(nrow(res), 2L)
  expect_identical(res$value, c("[1] Low", "[2] Mid"))
})

test_that("freq() handles a single-level factor", {
  f <- factor(c("only", "only", "only"))
  res <- freq(f, output = "data.frame")
  expect_equal(nrow(res), 1L)
  expect_equal(res$n, 3)
  expect_equal(res$prop, 1)
})

test_that("freq() handles an all-NA input", {
  x <- c(NA, NA, NA)
  res <- freq(x, output = "data.frame")
  expect_true(all(is.na(res$value)))
  expect_equal(sum(res$n), 3)
  expect_equal(res$prop, 1)
  expect_true(all(is.na(res$valid_prop)))
})

test_that("freq() prints integer counts even with fractional weights", {
  # Matches SPSS/Stata/SAS convention: the Freq. column is always rendered
  # as integers, regardless of `digits` (which controls percentages only).
  df <- data.frame(x = c("A", "B", "C"), w = c(1.1, 2.2, 3.3))
  out1 <- capture.output(freq(df, x, weights = w, digits = 1, rescale = FALSE))
  out3 <- capture.output(freq(df, x, weights = w, digits = 3, rescale = FALSE))
  expect_false(any(grepl("1\\.1\\b", out1)))
  expect_false(any(grepl("1\\.100", out3)))
  # Pin the complete body rows: integer Freq. column, digits only
  # affecting the Percent column.
  expect_true(" Valid      \u2502 A               1       16.7 " %in% out1)
  expect_true("            \u2502 B               2       33.3 " %in% out1)
  expect_true("            \u2502 C               3       50.0 " %in% out1)
  expect_true(" Valid      \u2502 A               1     16.667 " %in% out3)
  expect_true("            \u2502 B               2     33.333 " %in% out3)
  expect_true("            \u2502 C               3     50.000 " %in% out3)
})

test_that("freq() labelled_levels accepts p/l/v shortcuts via partial matching", {
  skip_if_not_installed("labelled")
  x <- labelled::labelled(c(1, 2, 3), labels = c(Low = 1, Mid = 2, High = 3))
  expect_identical(
    freq(x, labelled_levels = "p", output = "data.frame")$value,
    c("[1] Low", "[2] Mid", "[3] High")
  )
  expect_identical(
    freq(x, labelled_levels = "l", output = "data.frame")$value,
    c("Low", "Mid", "High")
  )
  expect_identical(
    freq(x, labelled_levels = "v", output = "data.frame")$value,
    c("1", "2", "3")
  )
})

test_that("freq() rejects bit64::integer64 x and weights with a classed error", {
  # Manually classed vector: inherits() is all the guard needs, and
  # this is exactly the shape a bare integer64 column has when bit64
  # is not loaded (raw int64 bit patterns in a double payload).
  i64 <- structure(c(9.9e-324, 1.5e-323, 9.9e-324), class = "integer64")
  expect_error(freq(i64), class = "spicy_invalid_data")
  df <- data.frame(x = factor(c("a", "b", "a")))
  df$w <- i64
  expect_error(freq(df, x, weights = w), class = "spicy_invalid_data")
})

test_that("freq() excludes an explicit NA level from the valid denominator", {
  x <- addNA(factor(c("a", "a", "b", NA, NA)))
  res <- freq(x, output = "data.frame")
  # print classifies the NA-level row as Missing; the valid-percent
  # denominator must agree (3 valid, not 5)
  expect_equal(res$valid_prop, c(2 / 3, 1 / 3, NA))
  expect_equal(res$prop, c(0.4, 0.2, 0.4))
  f <- freq(x)
  expect_equal(attr(f, "n_valid"), 3L)
  expect_equal(attr(f, "n_total"), 5L)
})

test_that("freq() weighted explicit NA level counts its weights as missing", {
  x <- addNA(factor(c("a", "a", "b", NA, NA)))
  w <- c(1, 1, 2, 3, 1)
  f <- freq(x, weights = w)
  expect_equal(attr(f, "n_valid"), 4)
  expect_equal(attr(f, "n_total"), 8)
  res <- freq(x, weights = w, output = "data.frame")
  expect_equal(res$valid_prop, c(2 / 4, 2 / 4, NA))
})

test_that("freq() warns when labelled_levels = 'labels' merges duplicate labels", {
  skip_if_not_installed("labelled")
  x <- labelled::labelled(c(1, 1, 2, 3), labels = c(Low = 1, Low = 2, High = 3))
  expect_warning(
    res <- freq(x, labelled_levels = "labels", output = "data.frame"),
    class = "spicy_caveat"
  )
  expect_equal(res$value, c("Low", "High"))
  expect_equal(res$n, c(3, 1))
  # the default prefixed display keeps the codes apart, silently
  expect_silent(res_p <- freq(x, output = "data.frame"))
  expect_equal(nrow(res_p), 3L)
})

test_that("freq() counts an empty-string level as a row", {
  skip_on_cran()
  res <- freq(c("a", "", "b", "", "a", "a"), output = "data.frame")
  expect_identical(res$value, c("", "a", "b"))
  expect_equal(res$n, c(2, 3, 1))
})

test_that("a weighted count of 1e7 or more prints whole, not in scientific notation", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b"), w = c(2.5e8, 3))
  out <- capture.output(print(freq(d, x, weights = w, rescale = FALSE)))
  expect_true(any(grepl("250000000", out, fixed = TRUE)))
  expect_true(any(grepl("250000003", out, fixed = TRUE)))
  expect_false(any(grepl("e+08", out, fixed = TRUE)))
})

test_that("freq() names a long expression once, on one line", {
  skip_on_cran()
  v <- c(1, 2, 3, 4, 1)
  out <- capture.output(print(freq(ifelse(
    v == 1,
    "the first value of the vector",
    ifelse(v == 2, "the second value of the vector", "any other value")
  ))))
  title <- grep("^Frequency table: ", out, value = TRUE)
  expect_length(title, 1L)
  expect_match(title, "\"any other value\"))", fixed = TRUE)
  expect_length(grep("^Data: ", out), 1L)
  # A long name of the data frame, and of the variable beside it.
  df <- data.frame(x = c("a", "b", "a", "b", "a"))
  tab <- freq(
    subset(
      df,
      x == "a" | x == "b" | x == "a value that no row of the data has here"
    ),
    x
  )
  expect_length(attr(tab, "data_name"), 1L)
  expect_identical(attr(tab, "var_name"), "x")
})

test_that("freq() names the weights as the regression note does", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b", "a", "b"), w = c(1, 2, 3, 4))
  said <- function(tab) {
    grep("^Weight:", capture.output(print(tab)), value = TRUE)
  }
  expect_identical(said(freq(d, x, weights = w)), "Weight: w")
  expect_identical(said(freq(d$x, weights = d$w)), "Weight: w")
  expect_identical(said(freq(d, x, weights = d[["w"]])), "Weight: w")
  expect_identical(said(freq(d, x, weights = w * 2)), "Weight: w * 2")
  # An expression deparsed on several lines stopped the print.
  long <- said(freq(
    d,
    x,
    weights = ifelse(
      x == "a" & w > 1000,
      w * 2 + 1.5,
      ifelse(x == "b" & w > 2000, w * 3 + 2.5, w * 4 + 3.5)
    )
  ))
  expect_length(long, 1L)
  expect_match(long, "w * 4 + 3.5))", fixed = TRUE)
  # Values put in the call by do.call() have no name.
  expect_identical(
    said(do.call(freq, list(d$x, weights = d$w))),
    "Weight: (applied)"
  )
})

# ---- weights passed through a function with {{ }} --------------------------

test_that("freq() takes `weights = {{ w }}` inside a function", {
  skip_on_cran()
  d <- data.frame(
    x = c("a", "b", "a", "b"),
    w = c(1, 2, 3, 4),
    k = c(5, 1, 1, 1)
  )
  f <- function(d, v, w) freq(d, {{ v }}, weights = {{ w }})
  weight_line <- function(tab) {
    grep("^Weight:", capture.output(print(tab)), value = TRUE)
  }
  direct <- freq(d, x, weights = k)
  passed <- f(d, x, k)
  expect_equal(passed$n, c(6, 2))
  expect_equal(as.data.frame(passed), as.data.frame(direct))
  expect_match(capture.output(print(passed))[[1L]], "Frequency table: x$")
  expect_identical(weight_line(passed), "Weight: k")
  expect_identical(weight_line(passed), weight_line(direct))
  # The argument has the name of a column: what was passed is used, not
  # that column.
  expect_equal(f(d, x, w * 2)$n, c(8, 12))
  expect_identical(weight_line(f(d, x, w * 2)), "Weight: w * 2")
  expect_equal(f(d, x, NULL)$n, c(2, 2))
  expect_length(weight_line(f(d, x, NULL)), 0L)
  # Through two functions, and in vector mode.
  g <- function(d, z) f(d, x, {{ z }})
  expect_equal(g(d, k)$n, c(6, 2))
  h <- function(v, z) freq(v, weights = {{ z }})
  expect_equal(h(d$x, d$k)$n, c(6, 2))
})

test_that("freq() reads every other way to give the weights as before", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b", "a", "b"), w = c(1, 2, 3, 4))
  outside <- c(5, 1, 1, 1)
  none <- NULL
  said <- function(tab) {
    line <- grep("^Weight:", capture.output(print(tab)), value = TRUE)
    list(as.numeric(tab$n), line)
  }
  by_w <- list(c(4, 6), "Weight: w")
  expect_identical(said(freq(d, x, weights = w)), by_w)
  expect_identical(said(freq(d, x, weights = d$w)), by_w)
  expect_identical(said(freq(d, x, weights = d[["w"]])), by_w)
  expect_identical(said(freq(d$x, weights = d$w)), by_w)
  expect_identical(
    said(freq(d, x, weights = w * 2)),
    list(c(8, 12), "Weight: w * 2")
  )
  expect_identical(
    said(freq(d, x, weights = outside)),
    list(c(6, 2), "Weight: outside")
  )
  expect_identical(
    said(do.call(freq, list(d, quote(x), weights = d$w))),
    list(c(4, 6), "Weight: (applied)")
  )
  unweighted <- list(c(2, 2), character(0))
  expect_identical(said(freq(d, x, weights = NULL)), unweighted)
  expect_identical(said(freq(d, x, weights = none)), unweighted)
  # A vector of the calling function.
  local_weights <- function(d) {
    mine <- d$w * 10
    freq(d, x, weights = mine)
  }
  expect_identical(
    said(local_weights(d)),
    list(c(40, 60), "Weight: mine")
  )
})

test_that("freq() names a misspelled weights variable as written", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b"), w = c(1, 2))
  f <- function(d, v, w) freq(d, {{ v }}, weights = {{ w }})
  expect_error(
    freq(d, x, weights = pas_la),
    "The weighting variable 'pas_la' was not found",
    class = "spicy_missing_column"
  )
  expect_error(
    f(d, x, pas_la),
    "The weighting variable 'pas_la' was not found",
    class = "spicy_missing_column"
  )
})

test_that("freq() names a `{{ w }}` its caller left out", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b"), y = c("u", "v"), w = c(1, 2))
  f <- function(d, wt) freq(d, x, weights = {{ wt }})
  err <- expect_error(f(d), class = "spicy_invalid_input")
  expect_match(conditionMessage(err), "`wt` was not supplied", fixed = TRUE)
  expect_identical(attr(f(d, w), "weight_var"), "w")
})
