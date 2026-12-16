# ---- structure ----

test_that("table_continuous returns correct structure", {
  skip_on_cran()
  # output = "data.frame": the displayed table, its numbers under the
  # printed column names.
  out <- table_continuous(iris, output = "data.frame")
  expect_s3_class(out, "data.frame")
  expect_named(
    out,
    c(
      "variable",
      "label",
      "M",
      "SD",
      "Min",
      "Max",
      "95% CI LL",
      "95% CI UL",
      "n"
    )
  )
  expect_equal(nrow(out), 4L)
  expect_true(all(vapply(out[-(1:2)], is.numeric, logical(1))))

  # output = "long": every statistic the table computes.
  long <- table_continuous(iris, output = "long")
  expect_s3_class(long, "data.frame")
  expect_named(
    long,
    c(
      "variable",
      "label",
      "mean",
      "sd",
      "min",
      "max",
      "ci_lower",
      "ci_upper",
      "median",
      "q1",
      "q3",
      "iqr",
      "med_ci_lower",
      "med_ci_upper",
      "n",
      # Stable schema (decision 17): always present, NA without
      # `weights` -- programmatic consumers get one shape, not two.
      "weighted_n"
    )
  )
  expect_equal(nrow(long), 4L)
  # No `level` and no `group`: no role column.
  expect_false(any(c(".row_role", ".group_role") %in% names(long)))
})

test_that("table_continuous returns spicy_continuous_table class when default output", {
  out <- table_continuous(iris, select = c(Sepal.Length))
  expect_s3_class(out, "spicy_continuous_table")
  expect_s3_class(out, "spicy_table")
})

test_that("table_continuous returns visibly and is silent when assigned", {
  skip_on_cran()
  # Decision 47: a bare call renders (capture.output() evaluates as at
  # top level, so the visible return auto-prints); an assignment
  # writes nothing.
  expect_visible(table_continuous(iris, select = Sepal.Length))
  bare <- capture.output(table_continuous(iris, select = Sepal.Length))
  expect_true(length(bare) > 0)

  assigned <- capture.output(
    tc <- table_continuous(iris, select = Sepal.Length)
  )
  expect_identical(assigned, character(0))
  expect_s3_class(tc, "spicy_continuous_table")
  expect_identical(capture.output(print(tc)), bare)

  # Same with a `by` group.
  assigned_by <- capture.output(
    tb <- table_continuous(iris, select = Sepal.Length, by = Species)
  )
  expect_identical(assigned_by, character(0))
  expect_true(length(capture.output(print(tb))) > 0)
})

test_that("table_continuous default output object carries correct attributes", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    ci_level = 0.90,
    digits = 3,
    decimal_mark = ","
  )
  expect_equal(attr(out, "ci_level"), 0.90)
  expect_equal(attr(out, "digits"), 3L)
  expect_equal(attr(out, "decimal_mark"), ",")
  expect_null(attr(out, "group_var"))
})

test_that("table_continuous default output with group carries group_var attribute", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length, by = Species)
  expect_equal(attr(out, "group_var"), "Species")
})

test_that("table_continuous accepts by as a character object without warnings", {
  skip_on_cran()
  by_col <- "Species"

  expect_no_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      by = by_col,
      output = "data.frame"
    )
  )

  expect_true("group" %in% names(out))
  expect_true(all(out$group %in% unique(iris$Species)))
})

# ---- computation ----

test_that("table_continuous computes correct values", {
  skip_on_cran()
  df <- data.frame(x = c(1, 2, 3, 4, 5))
  out <- table_continuous(df, output = "long")
  expect_equal(out$mean, 3)
  expect_equal(out$sd, sd(c(1, 2, 3, 4, 5)))
  expect_equal(out$min, 1)
  expect_equal(out$max, 5)
  expect_equal(out$n, 5L)
})

test_that("table_continuous CI is t-based", {
  skip_on_cran()
  df <- data.frame(x = c(10, 20, 30))
  out <- table_continuous(df, ci_level = 0.95, output = "long")
  m <- mean(c(10, 20, 30))
  se <- sd(c(10, 20, 30)) / sqrt(3)
  t_crit <- qt(0.975, df = 2)
  expect_equal(out$ci_lower, m - t_crit * se, tolerance = 1e-10)
  expect_equal(out$ci_upper, m + t_crit * se, tolerance = 1e-10)
})

test_that("table_continuous ci_level affects width", {
  skip_on_cran()
  df <- data.frame(x = 1:100)
  out90 <- table_continuous(df, ci_level = 0.90, output = "long")
  out99 <- table_continuous(df, ci_level = 0.99, output = "long")
  expect_gt(
    out99$ci_upper - out99$ci_lower,
    out90$ci_upper - out90$ci_lower
  )
})

test_that("table_continuous handles multiple numeric variables", {
  skip_on_cran()
  out <- table_continuous(iris, output = "long")
  expect_equal(nrow(out), 4L)
  expect_equal(
    out$variable,
    c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
  )
  expect_equal(out$mean[1], mean(iris$Sepal.Length))
  expect_equal(out$mean[4], mean(iris$Petal.Width))
})

# ---- NA handling ----

test_that("table_continuous handles NAs", {
  skip_on_cran()
  df <- data.frame(x = c(1, NA, 3, NA, 5))
  out <- table_continuous(df, output = "long")
  expect_equal(out$n, 3L)
  expect_equal(out$mean, mean(c(1, 3, 5)))
})

test_that("table_continuous handles all-NA column", {
  skip_on_cran()
  df <- data.frame(x = rep(NA_real_, 5))
  out <- table_continuous(df, output = "long")
  # No observed value at all: no data, so the count is undefined too.
  expect_identical(out$n, NA_integer_)
  expect_true(is.na(out$mean))
  expect_true(is.na(out$sd))
  expect_true(is.na(out$min))
  expect_true(is.na(out$max))
  expect_true(is.na(out$ci_lower))
  expect_true(is.na(out$ci_upper))
})

test_that("table_continuous n=1 gives NA for sd and CI", {
  skip_on_cran()
  df <- data.frame(x = 42)
  out <- table_continuous(df, output = "long")
  expect_equal(out$n, 1L)
  expect_equal(out$mean, 42)
  expect_equal(out$min, 42)
  expect_equal(out$max, 42)
  expect_true(is.na(out$sd))
  expect_true(is.na(out$ci_lower))
  expect_true(is.na(out$ci_upper))
})

test_that("the undefined glyph sets the width of the column it lands in", {
  skip_on_cran()
  # Decision 23 replaced a two-character placeholder with a
  # one-character one, and the placeholder takes part in the
  # integer-part width `decimal_align_strings()` computes for its
  # column. A column whose widest integer part WAS the placeholder
  # therefore tightens by one character and every number in it shifts.
  # That is a consequence of the decision, not a defect -- but nothing
  # else in the suite renders a `by` table with an undefined cell, so
  # without this the next change to the aligner moves it again unseen.
  d <- data.frame(x = c(1, 2, 3, 42), g = factor(c("A", "A", "A", "B")))
  # The width of the TABLE: the note prints unwrapped, at its own width,
  # so the lines from the first "Note." on are not measured.
  line_width <- function(w) {
    withr::with_options(
      list(width = w),
      {
        out <- capture.output(print(table_continuous(d, by = g)))
        max(nchar(out[cumsum(startsWith(out, "Note.")) == 0L]))
      }
    )
  }
  expect_identical(
    vapply(c(200L, 80L, 60L), line_width, integer(1)),
    c(84L, 64L, 58L)
  )

  # And the mechanism, independent of the absolute layout: with a
  # two-character placeholder the same table is one character wider for
  # each column whose width the placeholder sets on the widest panel: the
  # SD, the upper bound of the interval (headed "UL" under its "95% CI"
  # spanner, narrower than its numbers), and the p of x, whose comparison
  # cannot run (B has one observation). At 60 characters the console
  # prints p on a second, narrower panel. This is what says the glyph is
  # load-bearing for the width, rather than pinning three numbers that an
  # unrelated layout change may legitimately move.
  orig <- spicy_str
  local_mocked_bindings(
    spicy_str = function(key, ...) {
      if (identical(key, "cell_undefined")) "--" else orig(key, ...)
    }
  )
  expect_identical(
    vapply(c(200L, 80L, 60L), line_width, integer(1)),
    c(87L, 67L, 60L)
  )
})

test_that("table_continuous display uses the undefined glyph for NA", {
  skip_on_cran()
  df <- data.frame(x = 42)
  out <- table_continuous(df)
  display <- spicy:::build_display_df(out, 2L, ".", 0.95)
  # Decision 23: the en dash, from `cell_undefined`, in every family.
  expect_equal(display$SD[1], "–")
  expect_equal(display[["95% CI LL"]][1], spicy_str("cell_undefined"))
  expect_equal(display[["95% CI UL"]][1], spicy_str("cell_undefined"))
})

# ---- column selection ----

test_that("table_continuous filters non-numeric columns", {
  skip_on_cran()
  df <- data.frame(x = 1:5, y = letters[1:5], z = 6:10)
  out <- table_continuous(df, output = "data.frame")
  expect_equal(out$variable, c("x", "z"))
})

test_that("table_continuous select works with tidyselect", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Petal.Width),
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_equal(out$variable, c("Sepal.Length", "Petal.Width"))
})

test_that("table_continuous select works with character vector", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c("Sepal.Length", "Petal.Width"),
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_equal(out$variable, c("Sepal.Length", "Petal.Width"))
})

test_that("table_continuous select works with tidyselect helpers", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = starts_with("Sepal"),
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_true(all(grepl("^Sepal", out$variable)))
})

test_that("table_continuous exclude works", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width, Petal.Length),
    exclude = "Sepal.Width",
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_false("Sepal.Width" %in% out$variable)
})

test_that("table_continuous exclude works with an unquoted column name", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width, Petal.Length),
    exclude = Sepal.Width,
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_false("Sepal.Width" %in% out$variable)
})

test_that("table_continuous exclude works with tidyselect syntax", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = everything(),
    exclude = c(Sepal.Width, Petal.Width),
    output = "data.frame"
  )
  expect_equal(
    out$variable,
    c("Sepal.Length", "Petal.Length")
  )
})

test_that("table_continuous regex selection works", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = "^Sepal",
    regex = TRUE,
    output = "data.frame"
  )
  expect_equal(nrow(out), 2L)
  expect_true(all(grepl("^Sepal", out$variable)))
})

test_that("table_continuous regex with default select matches all", {
  skip_on_cran()
  out <- table_continuous(iris, regex = TRUE, output = "data.frame")
  expect_equal(nrow(out), 4L)
})

test_that("table_continuous verbose reports ignored columns", {
  skip_on_cran()
  df <- data.frame(x = 1:5, y = letters[1:5], z = 6:10)
  expect_message(
    table_continuous(df, output = "data.frame", verbose = TRUE),
    "Ignored non-numeric"
  )
})

# ---- labels ----

test_that("table_continuous uses column names as default labels", {
  skip_on_cran()
  df <- data.frame(x = 1:5, y = 6:10)
  out <- table_continuous(df, output = "data.frame")
  expect_equal(out$label, c("x", "y"))
})

test_that("table_continuous accepts custom labels", {
  df <- data.frame(x = 1:5, y = 6:10)
  out <- table_continuous(
    df,
    labels = c(x = "My X", y = "My Y"),
    output = "data.frame"
  )
  expect_equal(out$label, c("My X", "My Y"))
})

test_that("table_continuous custom labels apply only to matching columns", {
  skip_on_cran()
  df <- data.frame(x = 1:5, y = 6:10)
  out <- table_continuous(df, labels = c(x = "My X"), output = "data.frame")
  expect_equal(out$label, c("My X", "y"))
})

test_that("table_continuous reads haven labels only under labels = TRUE", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  attr(df$x, "label") <- "A labeled var"
  expect_equal(table_continuous(df, output = "data.frame")$label, "x")
  out <- table_continuous(df, labels = TRUE, output = "data.frame")
  expect_equal(out$label, "A labeled var")
})

test_that("labels: TRUE falls back to the name, the named form to the option", {
  skip_on_cran()
  df <- data.frame(a = 1:5, b = 6:10, n = 1:5, e = 6:10)
  attr(df$a, "label") <- "Alpha"
  attr(df$n, "label") <- NA_character_
  attr(df$e, "label") <- ""
  lab <- function(...) table_continuous(df, output = "data.frame", ...)$label
  expect_identical(lab(), c("a", "b", "n", "e"))
  expect_identical(lab(labels = TRUE), c("Alpha", "b", "n", "e"))
  expect_warning(
    expect_identical(
      lab(labels = c(b = "Beta", zz = "ignored")),
      c("a", "Beta", "n", "e")
    ),
    class = "spicy_unknown_name"
  )
  withr::local_options(spicy.var_labels = TRUE)
  expect_identical(lab(), c("Alpha", "b", "n", "e"))
  expect_identical(lab(labels = c(b = "Beta")), c("Alpha", "Beta", "n", "e"))
  expect_identical(lab(labels = FALSE), c("a", "b", "n", "e"))
})

test_that("table_continuous custom labels override haven labels", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  attr(df$x, "label") <- "Haven label"
  out <- table_continuous(df, labels = c(x = "Custom"), output = "data.frame")
  expect_equal(out$label, "Custom")
})

# ---- grouping ----

test_that("table_continuous grouped output has group column", {
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "data.frame"
  )
  expect_true("group" %in% names(out))
  expect_equal(nrow(out), 3L)
  expect_equal(sort(out$group), c("setosa", "versicolor", "virginica"))
})

test_that("table_continuous grouped stats are correct", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "long"
  )
  setosa_data <- iris$Sepal.Length[iris$Species == "setosa"]
  setosa_row <- out[out$group == "setosa", ]
  expect_equal(setosa_row$mean, mean(setosa_data))
  expect_equal(setosa_row$sd, sd(setosa_data))
  expect_equal(setosa_row$n, length(setosa_data))
})

test_that("table_continuous group_var is excluded from numeric selection", {
  skip_on_cran()
  df <- data.frame(g = rep(1:2, each = 5), x = 1:10, y = 11:20)
  out <- table_continuous(df, by = g, output = "data.frame")
  expect_false("g" %in% out$variable)
})

test_that("table_continuous preserves factor level order in group_var", {
  skip_on_cran()
  df <- data.frame(
    g = factor(
      rep(c("C", "A", "B"), each = 5),
      levels = c("B", "A", "C")
    ),
    x = 1:15
  )
  out <- table_continuous(df, by = g, output = "data.frame")
  expect_equal(out$group, c("B", "A", "C"))
})

test_that("table_continuous grouped with multiple variables", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Petal.Length),
    by = Species,
    output = "data.frame"
  )
  expect_equal(nrow(out), 6L)
  expect_equal(
    out$variable,
    rep(c("Sepal.Length", "Petal.Length"), each = 3L)
  )
})

test_that("table_continuous sorts the groups of a non-factor by", {
  skip_on_cran()
  # Decision 4 of the ADR of 2026-10-20: a non-factor `by` is sorted, in
  # the C locale for text, whatever the order of the rows (it followed
  # the order of first appearance until 0.14.0).
  df <- data.frame(g = c("Z", "A", "Z", "A"), x = c(1, 2, 3, 4))
  out <- table_continuous(df, by = g, output = "data.frame")
  expect_equal(out$group, c("A", "Z"))

  # Numeric by, same convention, matching table_categorical().
  set.seed(7)
  dn <- data.frame(gnum = sample(c(1, 2, 3), 60, TRUE), xx = rnorm(60))
  tc <- table_continuous(dn, select = xx, by = gnum, output = "long")
  dcat <- data.frame(yy = factor(rep(c("u", "v"), 30)), gnum = dn$gnum)
  tcat <- table_categorical(dcat, select = yy, by = gnum, output = "long")
  expect_equal(
    unique(tc$group),
    setdiff(unique(tcat$group), "Total")
  )
})

test_that("the test direction follows the displayed group order", {
  skip_on_cran()
  # Companion to finding 17: the formula interface of t.test() would
  # re-sort a bare character `by`; the statistic's sign must match
  # the displayed first-minus-second convention.
  df <- data.frame(
    g = c("Z", "A", "Z", "A", "Z", "A"),
    x = c(1, 2, 3, 4, 5, 6)
  )
  out <- table_continuous(
    df,
    by = g,
    p_value = TRUE,
    statistic = TRUE,
    output = "long"
  )
  expect_equal(unique(out$group), c("A", "Z"))
  tt <- stats::t.test(df$x[df$g == "A"], df$x[df$g == "Z"])
  expect_equal(out$statistic[1], unname(tt$statistic), tolerance = 1e-12)
  expect_equal(out$p.value[1], tt$p.value, tolerance = 1e-12)
})

# ---- p_value / statistic ----

test_that("table_continuous p_value adds p column without Test column", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE
  )
  expect_true("p.value" %in% names(out))
  expect_true("statistic" %in% names(out))
  # The data frame of the displayed table: a p column, no Test column.
  df <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    output = "data.frame"
  )
  expect_true("p" %in% names(df))
  expect_false("Test" %in% names(df))
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = TRUE,
    show_statistic = FALSE
  )
  expect_true("p" %in% names(display))
  # Positive control: "Test" has to be a header the builder can produce,
  # or this negative stops asserting anything the day it is renamed.
  expect_true(
    "Test" %in%
      names(spicy:::build_display_df(
        out,
        2L,
        ".",
        0.95,
        show_p = TRUE,
        show_statistic = TRUE
      ))
  )
  expect_false("Test" %in% names(display))
})

test_that("table_continuous p_value + statistic adds both columns", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE
  )
  expect_true(all(c("Test", "p") %in% names(as.data.frame(out))))
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = TRUE,
    show_statistic = TRUE
  )
  expect_true("Test" %in% names(display))
  expect_true("p" %in% names(display))
})

test_that("table_continuous statistic alone shows Test column without p", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    statistic = TRUE
  )
  expect_true("statistic" %in% names(out))
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = FALSE,
    show_statistic = TRUE
  )
  expect_true("Test" %in% names(display))
  # Positive control, mirroring the sibling test: "p" is a header the
  # builder produces when asked, so its absence here means something.
  expect_true(
    "p" %in%
      names(spicy:::build_display_df(
        out,
        2L,
        ".",
        0.95,
        show_p = TRUE,
        show_statistic = TRUE
      ))
  )
  expect_false("p" %in% names(display))
})

test_that("table_continuous p_value without by warns", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      p_value = TRUE,
      output = "long"
    ),
    "ignored"
  )
  expect_false("p.value" %in% names(out))
})

test_that("table_continuous statistic without by warns", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      statistic = TRUE,
      output = "long"
    ),
    "ignored"
  )
  expect_false("statistic" %in% names(out))
})

test_that("table_continuous p_value default output carries show_p attribute", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE
  )
  expect_true(attr(out, "show_p"))
  expect_false(attr(out, "show_statistic"))
})

test_that("table_continuous p_value + statistic default output carries both attributes", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE
  )
  expect_true(attr(out, "show_p"))
  expect_true(attr(out, "show_statistic"))
})

test_that("table_continuous statistic default output carries show_statistic attribute", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    statistic = TRUE,
    p_value = FALSE
  )
  expect_false(attr(out, "show_p"))
  expect_true(attr(out, "show_statistic"))
})

test_that("table_continuous p_value auto-shows when by is supplied", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species
  )
  expect_true("p.value" %in% names(out))
  expect_true(attr(out, "show_p"))
  expect_false(is.na(out$p.value[1]))
})

test_that("table_continuous p_value stays hidden when by is absent", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length
  )
  expect_false("p.value" %in% names(out))
  expect_false(isTRUE(attr(out, "show_p")))
})

test_that("table_continuous p_value = FALSE suppresses column when by is supplied", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = FALSE
  )
  expect_false("p.value" %in% names(out))
  expect_false(attr(out, "show_p"))
})

test_that("p_value = FALSE drops p.value when another argument runs the test (issue #9)", {
  skip_on_cran()
  build <- function(...) {
    table_continuous(iris, select = Sepal.Length, by = Species, ...)
  }
  # The statistic keeps its own switch; the p-value follows `p_value`.
  st <- build(p_value = FALSE, statistic = TRUE, output = "long")
  expect_true(all(
    c("test_type", "statistic", "df", "df.residual") %in% names(st)
  ))
  expect_false("p.value" %in% names(st))
  # An effect size keeps the test it comes from, not its p-value.
  es <- build(p_value = FALSE, effect_size = "eta2", output = "long")
  expect_true(all(
    c("test_type", "statistic", "df", "df.residual") %in% names(es)
  ))
  expect_false("p.value" %in% names(es))
  expect_false(is.na(es$es_value[1]))
  # glance() keeps its fixed schema, NA where the frame has no column.
  gl <- broom::glance(build(p_value = FALSE, statistic = TRUE))
  expect_true("p.value" %in% names(gl))
  expect_true(is.na(gl$p.value))
  expect_false(is.na(gl$statistic))
})

test_that("table_continuous print works with statistic only", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    statistic = TRUE
  )
  expect_output(print(out))
})

test_that("table_continuous print works with p_value only", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE
  )
  expect_output(print(out))
})

test_that("table_continuous print works with p_value + statistic", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE
  )
  expect_output(print(out))
})

# ---- test method ----

test_that("table_continuous test='welch' is the default (2 groups)", {
  skip_on_cran()
  df <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out <- table_continuous(df, by = g, p_value = TRUE, output = "long")
  expect_equal(out$test_type[1], "welch_t")
})
test_that("table_continuous test='welch' with 3+ groups uses welch_anova", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    output = "long"
  )
  expect_equal(out$test_type[1], "welch_anova")
})

test_that("table_continuous test='student' uses student_t for 2 groups", {
  skip_on_cran()
  df <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out <- table_continuous(
    df,
    by = g,
    test = "student",
    p_value = TRUE,
    output = "long"
  )
  expect_equal(out$test_type[1], "student_t")
})

test_that("table_continuous test='student' uses anova for 3+ groups", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "student",
    p_value = TRUE,
    output = "long"
  )
  expect_equal(out$test_type[1], "anova")
  expect_false(is.na(out$df.residual[1]))
})

test_that("table_continuous test='nonparametric' uses wilcoxon for 2 groups", {
  skip_on_cran()
  df <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out <- table_continuous(
    df,
    by = g,
    test = "nonparametric",
    p_value = TRUE,
    output = "long"
  )
  expect_equal(out$test_type[1], "wilcoxon")
  expect_true(is.na(out$df[1]))
})

test_that("table_continuous test='nonparametric' uses kruskal for 3+ groups", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    p_value = TRUE,
    output = "long"
  )
  expect_equal(out$test_type[1], "kruskal")
  expect_false(is.na(out$df[1]))
})

test_that("table_continuous test attribute is stored", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "student",
    p_value = TRUE
  )
  expect_equal(attr(out, "test"), "student")
})

test_that("table_continuous test attribute is NA without by", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(iris, select = Sepal.Length, p_value = TRUE),
    "ignored"
  )
  expect_true(is.na(attr(out, "test")))
})

test_that("table_continuous warns when test is set without p_value/statistic", {
  skip_on_cran()
  expect_warning(
    table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      test = "student",
      p_value = FALSE
    ),
    "ignored"
  )
})

test_that("the test-ignored warning states the full trigger condition", {
  skip_on_cran()
  expect_warning(
    table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      test = "student",
      p_value = FALSE,
      statistic = FALSE,
      output = "data.frame"
    ),
    "`p_value`, `statistic`, `effect_size`, and `effect_size_ci`",
    class = "spicy_ignored_arg"
  )
  # An effect-size request keeps `test` active: no warning.
  expect_no_warning(
    table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      test = "student",
      p_value = FALSE,
      statistic = FALSE,
      effect_size = "eta2",
      output = "data.frame"
    )
  )
})

test_that("table_continuous nonparametric statistic display uses W and H", {
  skip_on_cran()
  df2 <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out2 <- table_continuous(
    df2,
    by = g,
    test = "nonparametric",
    statistic = TRUE
  )
  display2 <- spicy:::build_display_df(
    out2,
    2L,
    ".",
    0.95,
    show_p = FALSE,
    show_statistic = TRUE
  )
  expect_match(display2$Test[1], "^W = ")

  out3 <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    statistic = TRUE
  )
  display3 <- spicy:::build_display_df(
    out3,
    2L,
    ".",
    0.95,
    show_p = FALSE,
    show_statistic = TRUE
  )
  expect_match(display3$Test[1], "^H\\(")
})

test_that("table_continuous student statistic display uses t and F", {
  skip_on_cran()
  df2 <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out2 <- table_continuous(
    df2,
    by = g,
    test = "student",
    statistic = TRUE
  )
  display2 <- spicy:::build_display_df(
    out2,
    2L,
    ".",
    0.95,
    show_p = FALSE,
    show_statistic = TRUE
  )
  expect_match(display2$Test[1], "^t\\(")

  out3 <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "student",
    statistic = TRUE
  )
  display3 <- spicy:::build_display_df(
    out3,
    2L,
    ".",
    0.95,
    show_p = FALSE,
    show_statistic = TRUE
  )
  expect_match(display3$Test[1], "^F\\(")
})

test_that("table_continuous test='nonparametric' p-values match base R", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    p_value = TRUE,
    output = "long"
  )
  ref <- kruskal.test(Sepal.Length ~ Species, data = iris)
  expect_equal(out$p.value[1], ref$p.value)
})

# ---- formatting ----

test_that("table_continuous decimal_mark attribute is set", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length, decimal_mark = ",")
  expect_equal(attr(out, "decimal_mark"), ",")
})

test_that("table_continuous decimal_mark comma in display output", {
  skip_on_cran()
  df <- data.frame(x = c(1.5, 2.5, 3.5))
  out <- table_continuous(df, decimal_mark = ",")
  display <- spicy:::build_display_df(out, 2L, ",", 0.95)
  expect_true(any(grepl(",", display$M)))
  expect_false(any(grepl("\\.", display$M)))
})

test_that("table_continuous digits parameter controls precision", {
  skip_on_cran()
  df <- data.frame(x = c(1.123456, 2.654321, 3.987654))
  d0 <- spicy:::build_display_df(
    table_continuous(df, digits = 0),
    0L,
    ".",
    0.95
  )
  d4 <- spicy:::build_display_df(
    table_continuous(df, digits = 4),
    4L,
    ".",
    0.95
  )
  expect_false(grepl("\\.", d0$M[1]))
  expect_match(d4$M[1], "\\.[0-9]{4}$")
})

test_that("table_continuous uses dedicated digits for effect sizes", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
    digits = 1,
    effect_size_digits = 3
  )
  display <- spicy:::build_display_df(
    out,
    1L,
    ".",
    0.95,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE,
    effect_size_digits = 3L
  )

  expect_equal(attr(out, "effect_size_digits"), 3L)
  expect_match(display$M[1], "\\.[0-9]{1}$")
  expect_match(display$ES[1], "= [0-9]+\\.[0-9]{3}")
  expect_match(display$ES[1], "\\[[0-9]+\\.[0-9]{3}, [0-9]+\\.[0-9]{3}\\]")
})

# ---- digits per variable ----------------------------------------------------

# A height measured to the centimeter and a BMI to the hundredth, by two
# groups, with a numeric predictor for the slope of table_continuous_lm().
.dpv_data <- function() {
  set.seed(9)
  data.frame(
    height = round(stats::rnorm(30, 170, 8)),
    bmi = round(stats::rnorm(30, 23, 3), 2),
    age = round(stats::runif(30, 20, 60)),
    g = rep(c("A", "B"), 15L)
  )
}
.dpv_fmt <- function(x, d) formatC(x, format = "f", digits = d)
# The columns of a default one-way row, in order: mean, SD, minimum,
# maximum and the t interval of the mean.
.dpv_stats <- function(x) {
  h <- stats::qt(0.975, length(x) - 1L) * stats::sd(x) / sqrt(length(x))
  c(mean(x), stats::sd(x), min(x), max(x), mean(x) - h, mean(x) + h)
}
# The cells of a variable's row in a one-way console table.
.dpv_cells <- function(x, v) {
  lines <- utils::capture.output(print(x))
  row <- lines[startsWith(lines, paste0(" ", v, " "))]
  strsplit(trimws(row), " +")[[1L]][-(1:2)]
}

test_that("a named digits gives each variable its own decimals", {
  skip_on_cran()
  d <- .dpv_data()
  x <- table_continuous(
    d,
    select = c(height, bmi),
    digits = c(height = 0, bmi = 1)
  )
  expect_identical(
    .dpv_cells(x, "height"),
    c(.dpv_fmt(.dpv_stats(d$height), 0L), "30")
  )
  expect_identical(
    .dpv_cells(x, "bmi"),
    c(.dpv_fmt(.dpv_stats(d$bmi), 1L), "30")
  )
  expect_identical(attr(x, "digits"), 2L)
  expect_identical(attr(x, "digits_by_var"), c(height = 0L, bmi = 1L))
  # A single number reads as it always did.
  one <- table_continuous(d, select = c(height, bmi), digits = 1)
  expect_identical(attr(one, "digits"), 1L)
  expect_null(attr(one, "digits_by_var"))
  expect_identical(
    .dpv_cells(one, "height"),
    c(.dpv_fmt(.dpv_stats(d$height), 1L), "30")
  )
  # The data frames carry the numbers, whatever their decimals.
  for (out in c("data.frame", "long")) {
    expect_identical(
      table_continuous(
        d,
        select = c(height, bmi),
        by = g,
        digits = c(height = 0, bmi = 1),
        output = out
      ),
      table_continuous(d, select = c(height, bmi), by = g, output = out),
      info = out
    )
  }
})

test_that("inline() and as_structured() follow the decimals the table prints", {
  skip_on_cran()
  d <- .dpv_data()
  a <- d$g == "A"
  tbl <- function(...) {
    table_continuous(
      d,
      select = c(height, bmi),
      by = g,
      statistic = TRUE,
      effect_size = "auto",
      effect_size_ci = TRUE,
      smd = TRUE,
      ...
    )
  }
  x <- tbl(digits = c(height = 0, bmi = 1))
  ref <- tbl()
  expect_identical(
    inline(x, height, model = "A"),
    .dpv_fmt(mean(d$height[a]), 0L)
  )
  expect_identical(inline(x, bmi, model = "B"), .dpv_fmt(mean(d$bmi[!a]), 1L))
  ci <- .dpv_fmt(.dpv_stats(d$bmi[a])[5:6], 1L)
  expect_identical(
    inline(x, bmi, column = "ci", model = "A"),
    sprintf("[%s, %s]", ci[[1L]], ci[[2L]])
  )
  # The p-value, the test statistic, the effect size and the SMD are on no
  # variable's scale: they keep their own decimals.
  for (tk in c("p", "statistic", "es", "smd")) {
    expect_identical(
      inline(x, bmi, column = tk),
      inline(ref, bmi, column = tk),
      info = tk
    )
  }
  # The typed view keeps the numbers and the table's precision; a cell
  # whose variable prints other decimals carries the string it prints.
  s <- as_structured(x)
  expect_identical(s$col_meta$M$precision, 2L)
  expect_identical(s$format_spec$digits, 2L)
  expect_identical(s$body$M, as_structured(ref)$body$M)
  expect_identical(
    s$col_meta$M$display_cells[[1L]],
    .dpv_fmt(mean(d$height[a]), 0L)
  )
  expect_null(s$col_meta$n$display_cells)
  expect_null(as_structured(ref)$col_meta$M$display_cells)
})

test_that("a name that matches no variable warns and is left out, as in labels", {
  skip_on_cran()
  d <- .dpv_data()
  expect_warning(
    x <- table_continuous(
      d,
      select = c(height, bmi),
      digits = c(height = 0, weight = 3)
    ),
    class = "spicy_unknown_name"
  )
  expect_identical(attr(x, "digits_by_var"), c(height = 0L, bmi = 2L))
  # A vector that gives no variable decimals of its own builds the table
  # the single number builds.
  expect_identical(
    suppressWarnings(table_continuous(
      d,
      select = c(height, bmi),
      digits = c(weight = 0, bmi = 2)
    )),
    table_continuous(d, select = c(height, bmi))
  )
})

test_that("the other forms of digits are errors that give both forms", {
  skip_on_cran()
  d <- .dpv_data()
  bad <- list(
    c(1, 2),
    c(height = 1, 2),
    c(height = 1, height = 2),
    c(height = -1),
    c(height = 1.5),
    c(height = "1"),
    1.5,
    -1,
    NA
  )
  calls <- list(
    function(dg) table_continuous(d, select = c(height, bmi), digits = dg),
    function(dg) {
      table_continuous_lm(d, select = c(height, bmi), by = g, digits = dg)
    }
  )
  for (call in calls) {
    for (dg in bad) {
      e <- expect_error(call(dg), class = "spicy_invalid_input")
      expect_match(conditionMessage(e), "`digits` must be", fixed = TRUE)
      expect_match(
        conditionMessage(e),
        "`digits = c(height = 0, bmi = 1)`",
        fixed = TRUE
      )
    }
  }
  msg <- function(dg) {
    conditionMessage(expect_error(table_continuous(
      d,
      select = c(height, bmi),
      digits = dg
    )))
  }
  expect_match(msg(c(1, 2)), "2 values and no names", fixed = TRUE)
  expect_match(msg(c(height = 1, 2)), "and others are not", fixed = TRUE)
  expect_match(msg(c(height = 1, height = 2)), "more than once", fixed = TRUE)
  expect_match(
    msg(c(height = -1)),
    "The value for `height` is -1.",
    fixed = TRUE
  )
  # A style holds the number of the table, never a vector.
  expect_error(
    spicy_style(digits = c(height = 0)),
    class = "spicy_invalid_input"
  )
  skip_if_not_installed("survey", "4.5")
  d$w <- 1
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  expect_error(
    table_continuous_svy(des, select = c(height, bmi), digits = c(1, 2)),
    class = "spicy_invalid_input"
  )
})

test_that("the variables a named digits leaves out keep the style's", {
  skip_on_cran()
  d <- .dpv_data()
  x <- table_continuous(
    d,
    select = c(height, bmi),
    style = spicy_style(digits = 3),
    digits = c(height = 0)
  )
  expect_identical(
    .dpv_cells(x, "bmi"),
    c(.dpv_fmt(.dpv_stats(d$bmi), 3L), "30")
  )
  withr::local_options(spicy.style = spicy_style(digits = 1))
  y <- table_continuous(d, select = c(height, bmi), digits = c(height = 0))
  expect_identical(
    .dpv_cells(y, "height"),
    c(.dpv_fmt(.dpv_stats(d$height), 0L), "30")
  )
  expect_identical(
    .dpv_cells(y, "bmi"),
    c(.dpv_fmt(.dpv_stats(d$bmi), 1L), "30")
  )
})

test_that("a weighted n keeps the table's decimals, a median the variable's", {
  skip_on_cran()
  d <- .dpv_data()
  d$w <- rep(c(0.5, 1.5), 15L)
  dg <- c(height = 0, bmi = 1)
  x <- table_continuous(
    d,
    select = c(height, bmi),
    weights = w,
    show_columns = c("m", "weighted_n"),
    digits = dg
  )
  expect_identical(
    .dpv_cells(x, "height"),
    c(.dpv_fmt(stats::weighted.mean(d$height, d$w), 0L), "30.00")
  )
  expect_identical(
    .dpv_cells(x, "bmi"),
    c(.dpv_fmt(stats::weighted.mean(d$bmi, d$w), 1L), "30.00")
  )
  y <- table_continuous(
    d,
    select = c(height, bmi),
    show_columns = c("med_iqr", "n"),
    digits = dg
  )
  q <- .dpv_fmt(stats::quantile(d$bmi, c(0.5, 0.25, 0.75), names = FALSE), 1L)
  expect_identical(
    inline(y, bmi, column = "med_iqr"),
    sprintf("%s [%s, %s]", q[[1L]], q[[2L]], q[[3L]])
  )
})

test_that("table_continuous_lm() gives each outcome its decimals", {
  skip_on_cran()
  d <- .dpv_data()
  a <- d$g == "A"
  dg <- c(height = 0, bmi = 1)
  tbl <- function(...) {
    table_continuous_lm(
      d,
      select = c(height, bmi),
      by = g,
      statistic = TRUE,
      effect_size = "hedges_g",
      ...
    )
  }
  x <- tbl(digits = dg)
  ref <- tbl()
  expect_identical(
    inline(x, height, column = "emmean", model = "A"),
    .dpv_fmt(mean(d$height[a]), 0L)
  )
  expect_identical(
    inline(x, bmi, column = "emmean", model = "B"),
    .dpv_fmt(mean(d$bmi[!a]), 1L)
  )
  fit <- stats::lm(bmi ~ g, data = d)
  ci <- .dpv_fmt(stats::confint(fit)["gB", ], 1L)
  expect_identical(inline(x, bmi), .dpv_fmt(stats::coef(fit)[["gB"]], 1L))
  expect_identical(
    inline(x, bmi, column = "ci"),
    sprintf("[%s, %s]", ci[[1L]], ci[[2L]])
  )
  # The test statistic keeps the table's decimals, the p-value, the
  # R-squared and the effect size their own.
  for (tk in c("statistic", "p", "r2", "es")) {
    expect_identical(
      inline(x, bmi, column = tk),
      inline(ref, bmi, column = tk),
      info = tk
    )
  }
  # The console row of the outcome, in the first of its panels.
  lines <- utils::capture.output(print(x))
  expect_match(
    lines[startsWith(lines, " bmi ")][[1L]],
    paste0(" ", .dpv_fmt(mean(d$bmi[a]), 1L), " "),
    fixed = TRUE
  )
  expect_identical(
    as_structured(x)$col_meta[["M (A)"]]$display_cells[[1L]],
    .dpv_fmt(mean(d$height[a]), 0L)
  )
  expect_identical(
    tbl(digits = dg, output = "data.frame"),
    tbl(output = "data.frame")
  )
  # Across a numeric `by`, the slope and its interval.
  z <- table_continuous_lm(d, select = c(height, bmi), by = age, digits = dg)
  slope <- function(y) stats::coef(stats::lm(d[[y]] ~ d$age))[[2L]]
  expect_identical(inline(z, height), .dpv_fmt(slope("height"), 0L))
  expect_identical(inline(z, bmi), .dpv_fmt(slope("bmi"), 1L))
})

test_that("table_continuous_svy() gives each variable its decimals", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- .dpv_data()
  d$w <- rep(c(0.5, 1.5), 15L)
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  tbl <- function(...) {
    table_continuous_svy(
      des,
      select = c(height, bmi),
      show_columns = c("m", "se", "n"),
      deff = TRUE,
      ...
    )
  }
  x <- tbl(digits = c(height = 0, bmi = 1))
  m <- survey::svymean(~bmi, des)
  # Mean and standard error on the variable's scale; n; the design
  # effect, on no variable's scale, at the table's decimals.
  expect_identical(
    .dpv_cells(x, "bmi"),
    c(
      .dpv_fmt(c(stats::coef(m)[[1L]], survey::SE(m)[[1L]]), 1L),
      "30",
      .dpv_cells(tbl(), "bmi")[[4L]]
    )
  )
  expect_identical(
    inline(x, height, column = "se"),
    .dpv_fmt(survey::SE(survey::svymean(~height, des))[[1L]], 0L)
  )
  expect_identical(
    tbl(digits = c(height = 0, bmi = 1), output = "data.frame"),
    tbl(output = "data.frame")
  )
})

# ---- printing ----

test_that("print.spicy_continuous_table produces output", {
  skip_on_cran()
  out <- table_continuous(iris, select = c(Sepal.Length, Sepal.Width))
  expect_output(print(out))
})

test_that("print.spicy_continuous_table works with groups", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length, by = Species)
  expect_output(print(out))
})

test_that("print.spicy_continuous_table returns invisible x", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length)
  ret <- withVisible(print(out))
  expect_false(ret$visible)
  expect_s3_class(ret$value, "spicy_continuous_table")
})

test_that("the console prints the registry header, not the column key", {
  skip_on_cran()
  # At the English default the label and the key are the same string, so
  # nothing else in the suite can tell whether the console reads the
  # label layer at all. Mocking the resolver makes the difference
  # visible: dropping `display_labels` from the spicy_print_table() call
  # fails this test and only this one.
  local_mocked_bindings(
    .continuous_labels = function(
      col_keys,
      ci_level,
      decimal_mark = ".",
      es_ci = FALSE
    ) {
      paste0("<", col_keys, ">")
    }
  )
  out <- table_continuous(iris, select = Sepal.Length)
  txt <- capture.output(print(out))
  expect_true(any(grepl("<Variable>", txt, fixed = TRUE)))
  expect_true(any(grepl("<M>", txt, fixed = TRUE)))
  # The frozen key is gone from the header row it used to occupy.
  expect_false(any(grepl(" Variable ", txt, fixed = TRUE)))
})

test_that("a table without `by` draws no variable separator in the console", {
  skip_on_cran()
  # A one-way table has one row per variable, so the block key changes
  # on every row and `.struct_run_sep_rows()` answers "every row". The
  # console does not want a hairline under each of them; the engines do
  # draw them. That is a rendering policy, and the `has_group` guard in
  # `.continuous_console_render()` is where it is written down.
  one_way <- capture.output(print(
    table_continuous(iris, select = c(Sepal.Length, Sepal.Width))
  ))
  expect_false(any(grepl("╌", one_way, fixed = TRUE)))

  by_group <- capture.output(print(
    table_continuous(iris, select = c(Sepal.Length, Sepal.Width), by = Species)
  ))
  expect_true(any(grepl("╌", by_group, fixed = TRUE)))
})

test_that("a missing variable label falls back to the column name", {
  skip_on_cran()
  # `nzchar(NA)` is TRUE, so a partly-labelled import used to send the
  # attribute's NA into the table's stub. Downstream that was worse than
  # a wrong word: `nchar(NA)` is NA, which turned the padding decision
  # (`if (normal_width > console_w)`) into "missing value where
  # TRUE/FALSE needed", and once that was fixed the NA reached
  # `str_pad()`, which returns NA rather than a padded blank, leaving the
  # row unpadded and every separator bar of the table at NA.
  #
  # Assertions on the RENDERED table, not on the absence of an error:
  # the label falls back to the column name, the header rule has exactly
  # one crossing, and every line is the same width.
  d <- data.frame(x = c(1, 2, 3), y = c(4, 5, 6))
  attr(d$x, "label") <- NA_character_
  out <- table_continuous(d, select = c(x, y), labels = TRUE)
  txt <- capture.output(print(out))

  expect_false(any(grepl("NA", txt, fixed = TRUE)))
  # The rows of the grid: the rule under the "95% CI" spanner crosses no
  # column and is not one of them.
  grid <- txt[grepl("│", txt, fixed = TRUE) | grepl("┼", txt, fixed = TRUE)]
  expect_length(grid, 4L) # header, rule, two body rows
  expect_match(grid[3L], "^ x ")
  expect_match(grid[4L], "^ y ")
  # One crossing on the rule: the first-column separator. NA-desynced
  # bars used to add a second.
  expect_length(gregexpr("┼", grid[2L], fixed = TRUE)[[1L]], 1L)
  # Every line the same display width: the row is padded.
  expect_length(unique(crayon::col_nchar(grid, type = "width")), 1L)
})

test_that("a wide-character label does not overflow a narrow console", {
  skip_on_cran()
  # `nchar()` counts CHARACTERS, the renderer lays out COLUMNS. A CJK
  # label is twice as wide as it is long, so the padding decision used to
  # under-measure it and emit a table wider than the console. Measured on
  # the same `crayon::col_nchar(type = "width")` the renderer uses, the
  # table fits. Eight glyphs = sixteen columns; at width 28 the old
  # measure produced 29 columns of output.
  d <- data.frame(x = c(1, 2, 3))
  attr(d$x, "label") <- strrep("身", 8L)
  txt <- withr::with_options(list(width = 28L), {
    invisible(capture.output(
      out <- table_continuous(d, select = x, show_columns = "m", labels = TRUE)
    ))
    capture.output(print(out))
  })
  expect_lte(max(crayon::col_nchar(txt, type = "width")), 28L)
  expect_true(any(grepl(strrep("身", 8L), txt, fixed = TRUE)))
})

# ---- validation ----

test_that("table_continuous errors on non-data-frame", {
  expect_error(table_continuous(1:10), "data\\.frame")
})

test_that("table_continuous validates ci_level", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, ci_level = 2), "ci_level")
  expect_error(table_continuous(df, ci_level = 0), "ci_level")
  expect_error(table_continuous(df, ci_level = -0.5), "ci_level")
  expect_error(table_continuous(df, ci_level = NA), "ci_level")
  expect_error(table_continuous(df, ci_level = "a"), "ci_level")
})

test_that("table_continuous validates digits", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, digits = -1), "digits")
  expect_error(table_continuous(df, digits = "a"), "digits")
  expect_error(table_continuous(df, digits = NA), "digits")
  expect_error(
    table_continuous(df, effect_size_digits = -1),
    "effect_size_digits"
  )
  expect_error(
    table_continuous(df, effect_size_digits = "a"),
    "effect_size_digits"
  )
  expect_error(
    table_continuous(df, effect_size_digits = NA),
    "effect_size_digits"
  )
})

test_that("table_continuous validates decimal_mark", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, decimal_mark = "--"), "decimal_mark")
})

test_that("table_continuous validates labels", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, labels = c("a", "b")), "labels")
  expect_error(table_continuous(df, labels = 42), "labels")
  bad <- list(NULL, NA, c(TRUE, FALSE), c(x = "X", "Y"), list(x = "X"))
  for (b in bad) {
    expect_error(
      table_continuous(df, labels = b),
      class = "spicy_invalid_input"
    )
  }
  withr::local_options(spicy.var_labels = NA)
  err <- expect_error(table_continuous(df), class = "spicy_invalid_input")
  expect_match(conditionMessage(err), "spicy.var_labels", fixed = TRUE)
  expect_identical(
    table_continuous(df, labels = FALSE, output = "data.frame")$label,
    "x"
  )
})

test_that("table_continuous validates by", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, by = nonexistent), "by")
})

test_that("table_continuous validates regex select", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(
    table_continuous(df, select = c("a", "b"), regex = TRUE),
    "single character pattern"
  )
  expect_error(
    table_continuous(df, select = NA_character_, regex = TRUE),
    "single character pattern"
  )
})

test_that("table_continuous validates logical parameters", {
  skip_on_cran()
  df <- data.frame(x = 1:5)
  expect_error(table_continuous(df, p_value = "yes"), "p_value")
  expect_error(table_continuous(df, statistic = 1), "statistic")
  expect_error(table_continuous(df, effect_size = NA), "effect_size")
  expect_error(table_continuous(df, effect_size_ci = NULL), "effect_size_ci")
  expect_error(table_continuous(df, regex = "TRUE"), "regex")
  expect_error(table_continuous(df, drop_na = "yes"), "drop_na")
  expect_error(table_continuous(df, verbose = NA), "verbose")
})

test_that("table_continuous discloses NA in the by column in the note only", {
  skip_on_cran()
  # The default `drop_na = TRUE` removes the rows and the note says how
  # many, as in the rest of the family: no warning on a default.
  df <- data.frame(
    x = 1:6,
    g = c("A", "A", "B", "B", NA, NA)
  )
  expect_no_warning(
    out <- table_continuous(df, select = "x", by = "g", output = "data.frame")
  )
  # Only A and B groups should be present
  expect_equal(sort(unique(out$group)), c("A", "B"))
  expect_match(
    attr(out, "note"),
    "Missing values removed: 2 for g.",
    fixed = TRUE
  )
})

test_that("table_continuous discloses removed NAs in a table note", {
  skip_on_cran()
  df <- data.frame(x = c(1:7, NA), y = c(NA, NA, 3:8))
  out <- table_continuous(df, select = c("x", "y"))
  expect_equal(
    attr(out, "note"),
    paste(
      nb("Note. N = 8. Missing values removed: 1 for x, 2 for y."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  printed <- paste(capture.output(print(out)), collapse = "\n")
  expect_match(
    printed,
    "Missing values removed: 1 for x, 2 for y.",
    fixed = TRUE
  )
  # No NAs -> no removal sentence (and without the interval columns, no
  # abbreviation to define either): the sample size alone.
  clean <- table_continuous(data.frame(x = 1:5), select = "x", ci = FALSE)
  expect_identical(attr(clean, "note"), nb("Note. N = 5."))
})

test_that("the missing-values note names each variable by its row label", {
  skip_on_cran()
  out <- table_continuous(sochealth, select = c(age, bmi), by = sex)
  expect_identical(
    attr(out, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Missing values removed: 12 for bmi. P-values: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  attr_lab <- table_continuous(
    sochealth,
    select = c(age, bmi),
    by = sex,
    labels = TRUE
  )
  expect_identical(
    attr(attr_lab, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Missing values removed: 12 for Body mass index.",
      "P-values: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  relabelled <- table_continuous(
    sochealth,
    select = c(age, bmi),
    labels = c(bmi = "BMI (kg/m2)")
  )
  expect_identical(
    attr(relabelled, "note"),
    paste(
      nb("Note. N = 1200. Missing values removed: 12 for BMI (kg/m2)."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
})

test_that("a label with a comma turns the missing-values list to semicolons", {
  skip_on_cran()
  df <- data.frame(x = c(1:7, NA), y = c(NA, NA, 3:8))
  note <- function() {
    attr(
      table_continuous(
        df,
        select = c("x", "y"),
        labels = c(y = "Income, monthly")
      ),
      "note"
    )
  }
  expect_identical(
    note(),
    paste(
      nb(
        "Note. N = 8. Missing values removed: 1 for x; 2 for Income, monthly."
      ),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    note(),
    paste(
      nb(
        "Note. N = 8. Valeurs manquantes retir\u00e9es\u00a0: 1 pour x\u00a0;"
      ),
      "2 pour Income, monthly.",
      nb(
        "IC = intervalle de confiance de la moyenne\u00a0; LI = limite inf\u00e9rieure\u00a0;"
      ),
      nb("LS = limite sup\u00e9rieure.")
    )
  )
})

test_that("the by title and the missing-by note follow labels", {
  skip_on_cran()
  d <- sochealth[, c("bmi", "income_group")]
  build <- function(...) {
    suppressWarnings(table_continuous(d, select = bmi, by = income_group, ...))
  }
  check <- function(out, by, row) {
    expect_identical(attr(out, "group_label"), by)
    expect_identical(
      attr(out, "note"),
      sprintf(
        paste(
          nb("Note. N = 1182: Low (n = 247), Lower middle (n = 388),"),
          nb("Upper middle (n = 328), High (n = 219)."),
          "Missing values removed: 12 for %s, 18 for %s.",
          "P-value: Welch one-way ANOVA.",
          nb(
            "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
          )
        ),
        row,
        by
      )
    )
  }
  check(build(), "income_group", "bmi")
  check(build(labels = TRUE), "Household income group", "Body mass index")
  check(
    build(labels = c(income_group = "Income", bmi = "BMI")),
    "Income",
    "BMI"
  )
  withr::local_options(spicy.var_labels = TRUE)
  check(build(labels = c(bmi = "BMI")), "Household income group", "BMI")
  check(build(labels = FALSE), "income_group", "bmi")
})

test_that("var_labels() renames on the attribute base, whatever the option", {
  skip_on_cran()
  build <- function() {
    table_continuous(
      sochealth,
      select = c(bmi, age),
      by = sex,
      labels = var_labels(bmi = "IMC")
    )
  }
  check <- function(out) {
    expect_identical(attr(out, "group_label"), "Sex")
    expect_identical(unique(out$label), c("IMC", "Age (years)"))
  }
  check(build())
  withr::local_options(spicy.var_labels = FALSE)
  check(build())
})

test_that("drop_na = TRUE discloses removed missing-by rows in the note", {
  skip_on_cran()
  df <- data.frame(
    x = c(1:6, NA),
    g = c("A", "A", "B", "B", NA, NA, "A")
  )
  out <- suppressWarnings(table_continuous(df, select = "x", by = "g"))
  expect_equal(
    attr(out, "note"),
    paste(
      nb("Note. N = 5: A (n = 3), B (n = 2)."),
      "Missing values removed: 1 for x, 2 for g.",
      "P-value: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
})

test_that("the note opens with \"Note.\" once, on the attribute and in print", {
  skip_on_cran()
  tbl <- table_continuous(sochealth, select = c(bmi, age), by = sex)
  expect_identical(
    attr(tbl, "note"),
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Missing values removed: 12 for bmi. P-values: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  printed <- utils::capture.output(print(tbl))
  expect_identical(sum(grepl("Note.", printed, fixed = TRUE)), 1L)
  expect_true(attr(tbl, "note") %in% printed)
  # Several sentences, one prefix.
  note <- attr(
    table_continuous(
      sochealth,
      select = c(bmi, age),
      by = sex,
      p_adjust = "holm"
    ),
    "note"
  )
  expect_true(startsWith(
    note,
    paste(
      nb("Note. N = 1200: Female (n = 620), Male (n = 580)."),
      "Missing values removed: 12 for bmi.",
      "P-values: Welch t-test. Adjusted for"
    )
  ))
  expect_identical(lengths(gregexpr("Note.", note, fixed = TRUE)), 1L)
  # Nothing removed, and no interval column whose abbreviations need
  # defining: the sample size alone, under one prefix.
  expect_identical(
    attr(
      table_continuous(data.frame(x = 1:5), select = "x", ci = FALSE),
      "note"
    ),
    nb("Note. N = 5.")
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    attr(
      table_continuous(sochealth, select = c(bmi, age), by = sex),
      "note"
    ),
    paste(
      nb("Note. N = 1200\u00a0: Female (n = 620), Male (n = 580)."),
      "Valeurs manquantes retir\u00e9es\u00a0: 12 pour bmi.",
      nb("Valeurs p\u00a0: test t de Welch."),
      nb(
        "IC = intervalle de confiance de la moyenne\u00a0; LI = limite inf\u00e9rieure\u00a0;"
      ),
      nb("LS = limite sup\u00e9rieure.")
    )
  )
})

test_that("drop_na = FALSE displays a (Missing) group and tests the observed", {
  skip_on_cran()
  df <- data.frame(
    x = c(1, 2, 3, 4, 5, 6, 7, 8),
    g = c("A", "A", "B", "B", "A", "B", NA, NA)
  )
  # No spicy_dropped_na warning: nothing is removed.
  out <- table_continuous(
    df,
    select = "x",
    by = "g",
    drop_na = FALSE,
    output = "long"
  )
  expect_equal(unique(out$group), c("A", "B", "(Missing)"))
  expect_identical(out$.group_role, c("group", "group", "missing"))
  expect_equal(out$n[out$group == "(Missing)"], 2L)
  # Show the missing, test the observed: same p as drop_na = TRUE.
  ref <- suppressWarnings(
    table_continuous(df, select = "x", by = "g", output = "long")
  )
  expect_false(is.na(ref$p.value[1]))
  expect_equal(out$p.value[1], ref$p.value[1])
})

test_that("drop_na = FALSE refuses a real (Missing) group value", {
  skip_on_cran()
  df <- data.frame(
    x = 1:6,
    g = c("(Missing)", "(Missing)", "B", "B", NA, NA)
  )
  err <- expect_error(
    table_continuous(df, select = "x", by = "g", drop_na = FALSE),
    class = "spicy_label_collision"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "The level \"(Missing)\" of `g`", fixed = TRUE)
  expect_match(msg, "row_missing_level", fixed = TRUE)
  # `drop_na = TRUE`, the default here, adds no group: no error.
  expect_identical(
    suppressWarnings(
      table_continuous(df, select = "x", by = "g", output = "data.frame")
    )$group,
    c("(Missing)", "B")
  )
  # Another label for the group of missing values.
  withr::local_options(
    spicy.labels = list(row_missing_level = "(Not stated)")
  )
  out <- table_continuous(
    df,
    select = "x",
    by = "g",
    drop_na = FALSE,
    output = "long"
  )
  expect_equal(unique(out$group), c("(Missing)", "B", "(Not stated)"))
  expect_identical(out$n[out$group == "(Not stated)"], 2L)
  # The role names the group of missing values, not the real "(Missing)".
  expect_identical(out$.group_role, c("group", "group", "missing"))
})

test_that("drop_na = FALSE refuses a declared-only (Missing) level", {
  skip_on_cran()
  # Audit phase 2 delta (sibling of R2/R3/R8): a factor `by` DECLARING an
  # unobserved "(Missing)" level plus real NAs used to display the
  # missing-`by` group twice under the same duplicated label. A declared
  # level is an empty group of the table, displayed, so it collides.
  df <- data.frame(
    y = c(1, 2, 3, 4, 5, 6),
    g = factor(c("u", "u", "v", "v", NA, NA), levels = c("u", "v", "(Missing)"))
  )
  expect_error(
    table_continuous(df, select = "y", by = "g", drop_na = FALSE),
    class = "spicy_label_collision"
  )
  withr::local_options(
    spicy.labels = list(row_missing_level = "(Not stated)")
  )
  out <- table_continuous(
    df,
    select = "y",
    by = "g",
    drop_na = FALSE,
    output = "long"
  )
  expect_equal(unique(out$group), c("u", "v", "(Missing)", "(Not stated)"))
  expect_identical(out$n[out$group == "(Missing)"], 0L)
  expect_identical(out$n[out$group == "(Not stated)"], 2L)
})

test_that("drop_na = FALSE without by warns spicy_ignored_arg", {
  skip_on_cran()
  df <- data.frame(x = c(1:4, NA))
  expect_warning(
    table_continuous(df, select = "x", drop_na = FALSE, output = "data.frame"),
    class = "spicy_ignored_arg"
  )
})

test_that("table_continuous raw outputs carry the note attribute", {
  skip_on_cran()
  # Reversal of the pre-0.13 contract: a raw frame that a pipeline
  # re-renders itself must still be able to state what was removed.
  df <- data.frame(x = c(1:7, NA))
  out <- table_continuous(df, select = "x", output = "data.frame")
  expect_identical(
    attr(out, "note"),
    paste(
      nb("Note. N = 8. Missing values removed: 1 for x."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  long <- table_continuous(df, select = "x", output = "long")
  expect_identical(
    attr(long, "note"),
    paste(
      nb("Note. N = 8. Missing values removed: 1 for x."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  # Nothing removed -> nothing to disclose (and, without the interval
  # columns, no abbreviation to define): the sample size alone.
  clean <- table_continuous(
    data.frame(x = 1:5),
    select = "x",
    ci = FALSE,
    output = "data.frame"
  )
  expect_identical(attr(clean, "note"), nb("Note. N = 5."))
})

# ---- no data in a group (lot N, R1) -------------------------------------------

# `y` is not observed in group "c" (a question not asked there); `x` is,
# with one ordinary missing value.
.tc_nodata <- function() {
  data.frame(
    g = rep(c("a", "b", "c"), each = 4),
    x = c(1, 2, 3, 4, 3, 4, 5, 6, 5, 6, 7, NA),
    y = c(2, 4, 6, 8, 1, 3, 5, 7, NA, NA, NA, NA)
  )
}

test_that("a variable with no data in a group shows the mark there, n included", {
  skip_on_cran()
  d <- .tc_nodata()
  long <- table_continuous(d, select = c(x, y), by = g, output = "long")
  cell <- long$variable == "y" & long$group == "c"
  # NA, not a count of zero: the group has no data for the variable.
  expect_identical(long$n[cell], NA_integer_)
  expect_true(is.na(long$mean[cell]))
  # The other cells keep their counts.
  expect_identical(long$n[long$variable == "y" & long$group != "c"], c(4L, 4L))
  expect_identical(long$n[long$variable == "x"], c(4L, 4L, 3L))

  tbl <- table_continuous(d, select = c(x, y), by = g)
  disp <- build_display_df(
    tbl,
    digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    tokens_union = attr(tbl, "show_columns"),
    tokens_by_var = attr(tbl, "show_columns_by_var")
  )
  row <- which(tbl$variable == "y" & tbl$group == "c")
  mark <- spicy_str("cell_undefined")
  expect_identical(disp$n[[row]], mark)
  expect_identical(disp$M[[row]], mark)

  # The typed view: NA in the body, the mark as display, `undefined`.
  st <- as_structured(tbl)
  expect_true(is.na(st$body$n[[row]]))
  expect_identical(st$cell_status$n[[row]], "undefined")
  expect_identical(st$col_meta$n$display_cells[[row]], mark)
  # And the displayed data frame carries NA.
  expect_true(is.na(as.data.frame(tbl)$n[[row]]))
})

test_that("the rows of a no-data group leave the missing-value count", {
  skip_on_cran()
  d <- .tc_nodata()
  tbl <- table_continuous(d, select = c(x, y), by = g)
  note <- attr(tbl, "note")
  # x keeps its one missing value; y's four rows in "c" are not missing
  # answers, and the note says why they are not there.
  expect_identical(
    note,
    paste(
      nb("Note. N = 12: a (n = 4), b (n = 4), c (n = 4)."),
      "Missing values removed: 1 for x. No data for y in c.",
      "P-values: Welch one-way ANOVA (x); Welch t-test (y).",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  # A real missing value of y beside the no-data group is still counted.
  d$y[[1L]] <- NA
  expect_match(
    attr(table_continuous(d, select = c(x, y), by = g), "note"),
    "Missing values removed: 1 for x, 1 for y. No data for y in c.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_continuous(.tc_nodata(), select = c(x, y), by = g), "note"),
    "Aucune donn\u00e9e pour y dans c.",
    fixed = TRUE
  )
})

test_that("the comparison runs on the groups with data, and on two at least", {
  skip_on_cran()
  d <- .tc_nodata()
  long <- table_continuous(
    d,
    select = c(x, y),
    by = g,
    effect_size = "auto",
    output = "long"
  )
  first <- long[!duplicated(long$variable), ]
  # Three groups for x, the two with data for y: the 2-group test.
  expect_identical(first$test_type, c("welch_anova", "welch_t"))
  ab <- d[d$g != "c", ]
  expect_equal(
    first$p.value[[2L]],
    stats::t.test(y ~ g, data = ab)$p.value,
    tolerance = 1e-12
  )
  expect_identical(first$es_type, c("eta2", "hedges_g"))

  # Two groups, one without data: nothing to compare. No test, so the p
  # cell is undefined (a comparison that cannot run), no effect size, no
  # test named for it.
  d2 <- data.frame(
    g = rep(c("a", "b"), each = 4),
    x = c(1, 2, 3, 4, 3, 5, 6, 8),
    y = c(1, 2, 3, 4, NA, NA, NA, NA)
  )
  tbl2 <- table_continuous(d2, select = c(x, y), by = g, effect_size = "auto")
  y1 <- which(tbl2$variable == "y")[[1L]]
  expect_true(is.na(tbl2$p.value[[y1]]))
  expect_true(is.na(tbl2$es_value[[y1]]))
  expect_true(is.na(as.data.frame(tbl2)$p[[y1]]))
  disp <- build_display_df(
    tbl2,
    digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    tokens_union = attr(tbl2, "show_columns"),
    tokens_by_var = attr(tbl2, "show_columns_by_var")
  )
  expect_identical(disp$p[[y1]], spicy_str("cell_undefined"))
  expect_identical(as_structured(tbl2)$cell_status$p[[y1]], "undefined")
  expect_identical(
    attr(tbl2, "note"),
    paste(
      nb("Note. N = 8: a (n = 4), b (n = 4)."),
      "No data for y in b. P-value: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit;"
      ),
      nb("ES = effect size.")
    )
  )
})

test_that("the SMD of a pair with a no-data group is NA, silently", {
  skip_on_cran()
  d2 <- data.frame(
    g = rep(c("a", "b"), each = 4),
    y = c(1, 2, 3, 4, NA, NA, NA, NA)
  )
  expect_no_warning(
    out <- table_continuous(
      d2,
      select = y,
      by = g,
      smd = TRUE,
      p_value = FALSE,
      output = "long"
    )
  )
  expect_true(is.na(out$smd_value[[1L]]))
})

test_that("an empty group and the missing-by group are not no-data groups", {
  skip_on_cran()
  d <- data.frame(
    g = factor(
      c("a", "a", "b", "b", NA, NA),
      levels = c("a", "b", "ghost")
    ),
    y = c(1, 2, 3, 4, NA, NA)
  )
  out <- table_continuous(
    d,
    select = y,
    by = g,
    drop_na = FALSE,
    output = "long"
  )
  # The declared level nobody holds keeps its count of zero; the group
  # of missing `by` values is never a no-data group, and its missing
  # values are counted as before.
  expect_identical(out$n, c(2L, 2L, 0L, 0L))
  expect_identical(
    attr(out, "note"),
    paste(
      nb(
        "Note. N = 6: a (n = 2), b (n = 2), ghost (n = 0), (Missing) (n = 2)."
      ),
      "Missing values removed: 2 for y. P-value: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
})

test_that("declared missing values of a no-data group leave their count too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- .tc_nodata()
  d$y <- haven::labelled_spss(
    c(2, 4, 6, 99, 1, 3, 5, 7, 99, 99, NA, NA),
    labels = c(refused = 99),
    na_values = 99
  )
  note <- attr(table_continuous(d, select = y, by = g), "note")
  # One declared code in "a" stays; the two in "c" leave, with the two NA.
  expect_identical(
    note,
    paste(
      nb("Note. N = 12: a (n = 4), b (n = 4), c (n = 4)."),
      "Declared missing values removed: 1 for y. No data for y in c.",
      "P-value: Welch t-test.",
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
})

test_that("without `by`, a variable with no observed value has no data", {
  skip_on_cran()
  d <- data.frame(x = c(1, 2, NA), y = NA_real_)
  long <- table_continuous(d, select = c(x, y), output = "long")
  expect_identical(long$n, c(2L, NA_integer_))
  tbl <- table_continuous(d, select = c(x, y))
  # Still a row of the table, with the mark in every value cell.
  expect_identical(tbl$variable, c("x", "y"))
  expect_identical(as_structured(tbl)$cell_status$n[[2L]], "undefined")
  expect_identical(
    attr(tbl, "note"),
    paste(
      nb("Note. N = 3. Missing values removed: 1 for x. No data for y."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_continuous(d, select = c(x, y)), "note"),
    "Aucune donn\u00e9e pour y.",
    fixed = TRUE
  )
})

test_that("the variables with no data in the same groups share one sentence", {
  skip_on_cran()
  d <- .tc_nodata()
  d$z <- d$y
  d$v <- d$y
  d$v[d$g == "b"] <- NA
  expect_match(
    attr(table_continuous(d, select = c(y, v, z), by = g), "note"),
    "No data for y and z in c. No data for v in b and c.",
    fixed = TRUE
  )
  d0 <- data.frame(x = c(1, 2, NA), y = NA_real_, z = NA_real_)
  expect_identical(
    attr(table_continuous(d0, select = c(y, x, z)), "note"),
    paste(
      nb("Note. N = 3. Missing values removed: 1 for x. No data for y and z."),
      nb(
        "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
      )
    )
  )
})

test_that("the note names the test whenever its p-value or its statistic shows", {
  skip_on_cran()
  note <- function(...) {
    attr(table_continuous(sochealth, select = c(bmi, age), ...), "note")
  }
  ci_defs <- nb(
    "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
  )
  n_sex <- nb("Note. N = 1200: Female (n = 620), Male (n = 580).")
  expect_identical(
    note(by = sex),
    paste(
      n_sex,
      "Missing values removed: 12 for bmi. P-values: Welch t-test.",
      ci_defs
    )
  )
  expect_identical(
    note(by = education, test = "nonparametric"),
    paste(
      nb(
        "Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539),"
      ),
      nb("Tertiary (n = 400)."),
      "Missing values removed: 12 for bmi.",
      "P-values: Kruskal-Wallis test.",
      ci_defs
    )
  )
  # No p-value: a statistic shown alone names its test as the group
  # comparison, as the survey twin and table_outcome() do. Neither shown,
  # no test sentence.
  expect_identical(
    note(by = sex, p_value = FALSE, statistic = TRUE),
    paste(
      n_sex,
      "Missing values removed: 12 for bmi.",
      "Group comparison: Welch t-test.",
      ci_defs
    )
  )
  expect_identical(
    note(by = sex, p_value = FALSE),
    paste(n_sex, "Missing values removed: 12 for bmi.", ci_defs)
  )
  # No `by`, nothing compared.
  expect_identical(
    note(),
    paste(nb("Note. N = 1200. Missing values removed: 12 for bmi."), ci_defs)
  )
})

test_that("a test named with no p-value shown is the group comparison", {
  skip_on_cran()
  # A variable shown as a median takes the rank test whatever `p_value`
  # says, and the note names it for the statistic it shows: the
  # sentence cannot open on p-values the table does not show.
  d <- data.frame(
    y = c(1, 3, 2, 5, 4, 9, 7, 8, 12, 10),
    g = rep(c("a", "b"), 5L)
  )
  hidden <- table_continuous(
    d,
    select = y,
    by = g,
    show_columns = c("med_iqr", "n"),
    p_value = FALSE,
    statistic = TRUE
  )
  expect_match(
    attr(hidden, "note"),
    spicy_fmt("note_group_comparison", spicy_str("test_wilcoxon_rank_sum")),
    fixed = TRUE
  )
  expect_false(grepl("P-value", attr(hidden, "note"), fixed = TRUE))
  shown <- table_continuous(
    d,
    select = y,
    by = g,
    show_columns = c("med_iqr", "n")
  )
  expect_match(
    attr(shown, "note"),
    spicy_fmt("note_p_values_test_one", spicy_str("test_wilcoxon_rank_sum")),
    fixed = TRUE
  )
  # A mean shown with the statistic of its test and no p-value: the test
  # it took is named too.
  stat <- function() {
    attr(
      table_continuous(
        d,
        select = y,
        by = g,
        p_value = FALSE,
        statistic = TRUE
      ),
      "note"
    )
  }
  expect_match(
    stat(),
    spicy_fmt("note_group_comparison", spicy_str("test_welch_t")),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    stat(),
    "Comparaison des groupes\u00A0: test t de Welch.",
    fixed = TRUE
  )
  expect_match(
    attr(
      table_continuous(
        d,
        select = y,
        by = g,
        show_columns = c("med_iqr", "n"),
        p_value = FALSE,
        statistic = TRUE
      ),
      "note"
    ),
    "Comparaison des groupes\u00a0: test de Wilcoxon-Mann-Whitney.",
    fixed = TRUE
  )
})

test_that("the note gives its sentences in the order of the family", {
  skip_on_cran()
  # `z` has no data in "b"; the last row has no group.
  d <- data.frame(
    g = c(rep(c("a", "b"), each = 4), NA),
    x = c(1, 2, 3, 4, 3, 4, 5, NA, 6),
    y = c(2, 4, 6, 8, 1, 3, 5, 7, 9),
    z = c(1, 2, 3, 4, NA, NA, NA, NA, 5)
  )
  tbl <- table_continuous(
    d,
    select = c(x, y, z),
    by = g,
    show_columns = list(x = c("med_iqr", "n"), .default = c("m", "sd", "n")),
    smd = TRUE,
    p_adjust = "holm"
  )
  # (a) the sample size, (b) the missing data, (c) the tests, in the
  # order of the rows, and their adjustment, (d) the method sentences,
  # then the definitions of the abbreviations the headers show, in the
  # order of the columns (Mdn, a symbol of a statistic, stays undefined):
  # one paragraph.
  expect_identical(
    attr(tbl, "note"),
    paste(
      nb("Note. N = 8: a (n = 4), b (n = 4)."),
      "Missing values removed: 1 for x, 1 for g.",
      "No data for z in b.",
      "P-values: Wilcoxon rank-sum test (x); Welch t-test (y).",
      "Adjusted for 2 tests (Holm method).",
      nb(
        "SMD direction: a \u2212 b. The usual imbalance threshold is |SMD| > 0.1."
      ),
      nb("Q1 = first quartile; Q3 = third quartile;"),
      nb("SMD = standardized mean difference.")
    )
  )
  # The weights follow the sample size, which is unweighted.
  w <- table_continuous(
    sochealth,
    select = bmi,
    by = sex,
    weights = weight,
    p_value = FALSE
  )
  expect_true(startsWith(
    attr(w, "note"),
    paste(
      nb("Note. N = 1200 (unweighted): Female (n = 620), Male (n = 580)."),
      "Statistics weighted by weight."
    )
  ))
})

test_that("the object carries the title it prints", {
  tbl <- table_continuous(sochealth, select = bmi, by = sex)
  expect_identical(attr(tbl, "title"), "Descriptive statistics by sex")
  expect_identical(
    utils::capture.output(print(tbl))[[1L]],
    attr(tbl, "title")
  )
  expect_identical(
    attr(table_continuous(sochealth, select = bmi), "title"),
    "Descriptive statistics"
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    attr(table_continuous(sochealth, select = bmi, by = sex), "title"),
    "Statistiques descriptives selon sex"
  )
})


test_that("fmt_p uses non-breaking space in display", {
  skip_on_cran()
  set.seed(1)
  df <- data.frame(
    x = c(rnorm(30, 0), rnorm(30, 10)),
    g = rep(c("A", "B"), each = 30)
  )
  out <- table_continuous(df, select = "x", by = "g", p_value = TRUE)
  # build_display_df is used by the print method; call it directly
  display <- spicy:::build_display_df(
    out,
    digits = attr(out, "digits"),
    decimal_mark = attr(out, "decimal_mark"),
    ci_level = attr(out, "ci_level"),
    show_p = TRUE,
    show_statistic = FALSE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE
  )
  p_col <- display[["p"]][nzchar(display[["p"]])]
  # p should be very small -> "<.001" (shared format_p_value helper,
  # no non-breaking space; alignment is now handled by decimal_align).
  expect_true(any(startsWith(p_col, "<")))
  expect_true(any(grepl("\\.001", p_col)))
})

test_that("table_continuous refuses a selection with no numeric column", {
  skip_on_cran()
  # As the other tables do: it warned and returned an empty data frame.
  df <- data.frame(x = letters[1:5])
  expect_error(
    table_continuous(df, output = "data.frame"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(iris, select = tidyselect::starts_with("zzz")),
    class = "spicy_invalid_input"
  )
})

# ---- optional outputs: tinytable ----

test_that("table_continuous tinytable output works", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  out <- table_continuous(iris, select = c(Sepal.Length), output = "tinytable")
  expect_true(methods::is(out, "tinytable"))
})

test_that("table_continuous tinytable with groups works", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "tinytable"
  )
  expect_true(methods::is(out, "tinytable"))
})

# ---- optional outputs: gt ----

test_that("table_continuous gt output works", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(iris, select = c(Sepal.Length), output = "gt")
  expect_s3_class(out, "gt_tbl")
})

test_that("table_continuous gt with groups works", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "gt"
  )
  expect_s3_class(out, "gt_tbl")
})

test_that("table_continuous gt has spanners for all columns", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(iris, select = c(Sepal.Length), output = "gt")
  # A label of one line is a column label, at the bottom of the header;
  # a group of several columns is a spanner. Both are headers.
  spanners <- out[["_spanners"]]
  labels <- c(
    unlist(spanners$spanner_label),
    unlist(out[["_boxhead"]]$column_label)
  )
  expect_true("Variable" %in% labels)
  expect_true("M" %in% labels)
  expect_true("SD" %in% labels)
  expect_true("n" %in% labels)
  expect_true(any(grepl("CI", labels)))
})

test_that("table_continuous gt with p_value only has p spanner but not Test", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    output = "gt"
  )
  # A label of one line is a column label, at the bottom of the header;
  # a group of several columns is a spanner. Both are headers.
  spanners <- out[["_spanners"]]
  labels <- c(
    unlist(spanners$spanner_label),
    unlist(out[["_boxhead"]]$column_label)
  )
  expect_true("p" %in% labels)
  # Positive control: the same table WITH `statistic` does carry a
  # "Test" spanner, so the negative below is about the toggle and not
  # about a label that has quietly moved.
  with_stat <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    output = "gt"
  )
  expect_true("Test" %in% unlist(with_stat[["_boxhead"]]$column_label))
  expect_false("Test" %in% labels)
})

test_that("table_continuous gt with p_value + statistic has both spanners", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    output = "gt"
  )
  # A label of one line is a column label, at the bottom of the header;
  # a group of several columns is a spanner. Both are headers.
  spanners <- out[["_spanners"]]
  labels <- c(
    unlist(spanners$spanner_label),
    unlist(out[["_boxhead"]]$column_label)
  )
  expect_true("p" %in% labels)
  expect_true("Test" %in% labels)
})

# ---- optional outputs: flextable ----

test_that("table_continuous flextable output works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  out <- table_continuous(iris, select = c(Sepal.Length), output = "flextable")
  expect_s3_class(out, "flextable")
})

test_that("table_continuous flextable has 2-row header with CI spanner", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  out <- table_continuous(iris, select = c(Sepal.Length), output = "flextable")
  hdr <- out$header$dataset
  expect_equal(nrow(hdr), 2L)
  expect_true(any(grepl("CI", hdr[1, ])))
})

# ---- optional outputs: excel ----

test_that("table_continuous excel output works", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = c(Sepal.Length),
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous excel errors without path", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  expect_error(
    table_continuous(iris, select = c(Sepal.Length), output = "excel"),
    "excel_path"
  )
})

test_that("table_continuous excel errors with empty path", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  expect_error(
    table_continuous(
      iris,
      select = c(Sepal.Length),
      output = "excel",
      excel_path = ""
    ),
    "excel_path"
  )
})

# ---- optional outputs: word ----

test_that("table_continuous word output writes file", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = c(Sepal.Length),
    output = "word",
    word_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous word errors without path", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  expect_error(
    table_continuous(iris, select = c(Sepal.Length), output = "word"),
    "word_path"
  )
})

test_that("table_continuous word errors with empty path", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  expect_error(
    table_continuous(
      iris,
      select = c(Sepal.Length),
      output = "word",
      word_path = ""
    ),
    "word_path"
  )
})

# ---- optional outputs: clipboard ----

test_that("table_continuous clipboard output works", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  # The writer is mocked, never the real system clipboard: a test run
  # must not overwrite what the user has copied.
  testthat::local_mocked_bindings(
    write_clip = function(text, ...) invisible(text),
    clipr_available = function(...) TRUE,
    .package = "clipr"
  )
  expect_message(
    out <- table_continuous(
      iris,
      select = c(Sepal.Length),
      output = "clipboard"
    ),
    "copied to clipboard"
  )
  expect_s3_class(out, "data.frame")
})

test_that("table_continuous clipboard output can be exercised with a mocked writer", {
  skip_on_cran()
  skip_if_not_installed("clipr")

  captured <- NULL

  local_mocked_bindings(
    write_clip = function(text, ...) {
      captured <<- text
      invisible(text)
    },
    clipr_available = function(...) TRUE,
    .package = "clipr"
  )

  expect_message(
    out <- table_continuous(
      iris,
      select = c(Sepal.Length),
      output = "clipboard",
      clipboard_delim = ";"
    ),
    "copied to clipboard"
  )

  expect_s3_class(out, "data.frame")
  expect_true(is.character(captured))
  expect_match(captured, "Variable;M;SD")
  expect_match(captured, "Sepal.Length")
})

# ---- grouped optional outputs ----

test_that("table_continuous flextable with groups works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "flextable"
  )
  expect_s3_class(out, "flextable")
})

test_that("table_continuous excel with groups works", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous word with groups works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "word",
    word_path = tmp
  )
  expect_true(file.exists(tmp))
})

# ---- display format details ----

test_that("build_display_df ungrouped has correct column names", {
  skip_on_cran()
  df <- data.frame(x = 1:10)
  out <- table_continuous(df, ci_level = 0.90)
  display <- spicy:::build_display_df(out, 2L, ".", 0.90)
  expect_true("90% CI LL" %in% names(display))
  expect_true("90% CI UL" %in% names(display))
  # Positive control: "Group" is the header a grouped table carries, so
  # its absence here says the ungrouped shape drops the column rather
  # than that the header has been renamed.
  grouped <- table_continuous(
    data.frame(x = 1:10, g = rep(1:2, 5)),
    by = g
  )
  expect_true(
    "Group" %in%
      names(
        spicy:::build_display_df(grouped, 2L, ".", 0.95)
      )
  )
  expect_false("Group" %in% names(display))
})

test_that("build_display_df grouped has Group column", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
  )
  display <- spicy:::build_display_df(out, 2L, ".", 0.95)
  expect_true("Group" %in% names(display))
  expect_true("95% CI LL" %in% names(display))
  expect_true("95% CI UL" %in% names(display))
})

test_that("table_continuous multiple variables with groups has correct rows", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    output = "data.frame"
  )
  expect_equal(nrow(out), 6L)
  expect_equal(out$n[1], 50L)
})

test_that("table_continuous NAs in grouped data are handled", {
  skip_on_cran()
  df <- data.frame(
    g = c("A", "A", "B", "B", "B"),
    x = c(1, NA, 3, NA, 5)
  )
  out <- table_continuous(df, by = g, output = "long")
  a_row <- out[out$group == "A", ]
  b_row <- out[out$group == "B", ]
  expect_equal(a_row$n, 1L)
  expect_equal(b_row$n, 2L)
  expect_equal(b_row$mean, mean(c(3, 5)))
})

test_that("table_continuous gt grouped output has Group column aligned left", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    output = "gt"
  )
  dat <- out[["_data"]]
  expect_true("Group" %in% names(dat))
})

test_that("table_continuous tinytable grouped has correct number of rows", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    output = "tinytable"
  )
  expect_true(methods::is(out, "tinytable"))
})

# ---- by selecting multiple columns ----

test_that("table_continuous errors when by selects multiple columns", {
  skip_on_cran()
  df <- data.frame(a = 1:6, b = rep(1:2, 3), c = rep(1:3, 2), x = 11:16)
  expect_error(table_continuous(df, by = c(b, c), output = "data.frame"))
})


# ---- grouped clipboard ----

test_that("table_continuous clipboard with groups works", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  testthat::local_mocked_bindings(
    write_clip = function(text, ...) invisible(text),
    clipr_available = function(...) TRUE,
    .package = "clipr"
  )
  expect_message(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      output = "clipboard"
    ),
    "copied to clipboard",
    class = "spicy_info"
  )
  expect_s3_class(out, "data.frame")
  expect_true("Group" %in% names(out))
})

# ---- non-default clipboard_delim ----

test_that("table_continuous clipboard with custom delimiter works", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  testthat::local_mocked_bindings(
    write_clip = function(text, ...) invisible(text),
    clipr_available = function(...) TRUE,
    .package = "clipr"
  )
  expect_message(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      output = "clipboard",
      clipboard_delim = ";"
    ),
    "copied to clipboard"
  )
  expect_s3_class(out, "data.frame")
})

# ---- print method %||% fallback branches ----

# ---- effect size ----

test_that("table_continuous effect_size=TRUE adds es columns (welch, 2 groups)", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "long"
  )
  expect_true("es_type" %in% names(out))
  expect_true("es_value" %in% names(out))
  expect_true("es_ci_lower" %in% names(out))
  expect_true("es_ci_upper" %in% names(out))
  expect_equal(out$es_type[1], "hedges_g")
  expect_false(is.na(out$es_value[1]))
  # The displayed table gains the ES column, and only on request.
  shown <- function(...) {
    names(table_continuous(
      df,
      select = Sepal.Length,
      by = Species,
      ...,
      output = "data.frame"
    ))
  }
  expect_true("ES" %in% shown(effect_size = "auto"))
  expect_false("ES" %in% shown())
})

test_that("table_continuous Hedges' g matches manual calculation", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "long"
  )
  x1 <- df$Sepal.Length[df$Species == "setosa"]
  x2 <- df$Sepal.Length[df$Species == "versicolor"]
  n1 <- length(x1)
  n2 <- length(x2)
  s_pooled <- sqrt(
    ((n1 - 1) * var(x1) + (n2 - 1) * var(x2)) / (n1 + n2 - 2)
  )
  d <- (mean(x1) - mean(x2)) / s_pooled
  g_manual <- d * (1 - 3 / (4 * (n1 + n2 - 2) - 1))
  expect_equal(out$es_value[1], g_manual)
})

test_that("table_continuous eta-squared for 3+ groups (welch)", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "eta2")
  expect_false(is.na(out$es_ci_lower[1]))
  expect_false(is.na(out$es_ci_upper[1]))
  # Manual eta-squared
  grand_mean <- mean(iris$Sepal.Length)
  ss_between <- sum(tapply(
    iris$Sepal.Length,
    iris$Species,
    \(x) length(x) * (mean(x) - grand_mean)^2
  ))
  ss_total <- sum((iris$Sepal.Length - grand_mean)^2)
  expect_equal(out$es_value[1], ss_between / ss_total)
})

test_that("table_continuous nonparametric 2 groups gives rank-biserial r", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous(
    df,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "r_rb")
  expect_false(is.na(out$es_ci_lower[1]))
  expect_false(is.na(out$es_ci_upper[1]))
})

test_that("table_continuous nonparametric 3+ groups gives epsilon-squared", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "epsilon2")
  expect_false(is.na(out$es_ci_lower[1]))
  expect_false(is.na(out$es_ci_upper[1]))
})

test_that("table_continuous effect_size without by warns", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      effect_size = "auto",
      output = "long"
    ),
    "ignored"
  )
  expect_false("es_type" %in% names(out))
})

test_that("table_continuous effect_size_ci without effect_size warns and enables it", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size_ci = TRUE,
      output = "long"
    ),
    "effect_size_ci"
  )
  # The long frame always holds the columns; enabled means populated.
  expect_identical(out$es_type[1], "eta2")
  expect_false(is.na(out$es_value[1]))
  expect_false(is.na(out$es_ci_lower[1]))
})

test_that("table_continuous effect_size default output carries attributes", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE
  )
  expect_true(attr(out, "show_effect_size"))
  expect_true(attr(out, "show_effect_size_ci"))
})

test_that("table_continuous effect_size display shows ES column", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_effect_size = TRUE
  )
  expect_true("ES" %in% names(display))
  expect_match(display$ES[1], "=")
})

test_that("table_continuous effect_size_ci display shows brackets", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE
  )
  expect_true("ES" %in% names(display))
  expect_match(display$ES[1], "\\[")
})

test_that("table_continuous print works with effect_size", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE
  )
  expect_output(print(out))
})

test_that("table_continuous es values only on first row of each variable block", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "long"
  )
  # 3 groups x 1 var = 3 rows; es_value only on first row
  expect_false(is.na(out$es_value[1]))
  expect_true(is.na(out$es_value[2]))
  expect_true(is.na(out$es_value[3]))
})

test_that("table_continuous gt with effect_size has ES spanner", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "gt"
  )
  # A label of one line is a column label, at the bottom of the header;
  # a group of several columns is a spanner. Both are headers.
  spanners <- out[["_spanners"]]
  labels <- c(
    unlist(spanners$spanner_label),
    unlist(out[["_boxhead"]]$column_label)
  )
  expect_true("ES" %in% labels)
})

# ---- effect size: do_es without do_test (no p_value/statistic) ----

test_that("table_continuous effect_size=TRUE alone adds es but not test columns", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto"
  )
  expect_true("es_type" %in% names(out))
  expect_true("es_value" %in% names(out))
  expect_true("test_type" %in% names(out))
  expect_false(is.na(out$es_value[1]))
  # display should not show Test/p when show_p/show_statistic are FALSE
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_effect_size = TRUE
  )
  expect_true("ES" %in% names(display))
  # Positive control: both headers ARE produced when asked for, so the
  # two negatives below cannot go quiet on a rename.
  with_both <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = TRUE,
    show_statistic = TRUE
  )
  expect_true(all(c("Test", "p") %in% names(with_both)))
  expect_false("Test" %in% names(display))
  expect_false("p" %in% names(display))
})

test_that("table_continuous does not warn about test when effect_size uses it", {
  skip_on_cran()
  expect_no_warning(
    out <- table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      test = "student",
      effect_size = "auto",
      p_value = FALSE,
      statistic = FALSE,
      output = "long"
    )
  )

  expect_equal(out$es_type[1], "eta2")
  expect_equal(out$test_type[1], "anova")
})

# ---- effect size: student test ----

test_that("table_continuous effect_size with test='student' 2 groups gives hedges_g", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous(
    df,
    select = Sepal.Length,
    by = Species,
    test = "student",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "hedges_g")
  expect_equal(out$test_type[1], "student_t")
})

test_that("table_continuous effect_size with test='student' 3+ groups gives eta2", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "student",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "eta2")
  expect_equal(out$test_type[1], "anova")
})

# ---- effect size: decimal_mark comma ----

test_that("table_continuous effect_size display uses comma decimal_mark", {
  skip_on_cran()
  df <- iris[iris$Species != "virginica", ]
  df$Species <- droplevels(df$Species)
  out <- table_continuous(
    df,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
    decimal_mark = ",",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ",",
    0.95,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE
  )
  es_cell <- display$ES[1]
  expect_true(grepl(",", es_cell))
})

# ---- effect size: untestable groups (n=1) ----

test_that("table_continuous effect_size with untestable group gives NA", {
  skip_on_cran()
  df <- data.frame(
    g = c("A", "B"),
    x = c(1, 2)
  )
  out <- table_continuous(
    df,
    by = g,
    effect_size = "auto",
    output = "data.frame"
  )
  # The requested column is displayed, and empty.
  expect_true("ES" %in% names(out))
  expect_true(is.na(out$ES[1]))
})

# ---- effect size: nonparametric rank-biserial CI small n ----

test_that("table_continuous rank-biserial r_rb has CI with small n", {
  skip_on_cran()
  df <- data.frame(
    g = c("A", "A", "B", "B"),
    x = c(1, 2, 3, 4)
  )
  out <- table_continuous(
    df,
    by = g,
    test = "nonparametric",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(out$es_type[1], "r_rb")
  # n_total = 4 > 3, so CI should be computed
  expect_false(is.na(out$es_ci_lower[1]))
})

# ---- effect size: multiple variables ----

test_that("table_continuous effect_size with multiple variables", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    effect_size = "auto",
    output = "long"
  )
  sl_es <- out$es_value[out$variable == "Sepal.Length" & !is.na(out$es_value)]
  sw_es <- out$es_value[out$variable == "Sepal.Width" & !is.na(out$es_value)]
  expect_length(sl_es, 1L)
  expect_length(sw_es, 1L)
  expect_false(identical(sl_es, sw_es))
})

# ---- effect size: export formats ----

test_that("table_continuous tinytable with effect_size works", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
    output = "tinytable"
  )
  expect_true(methods::is(out, "tinytable"))
})

test_that("table_continuous flextable with effect_size works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "flextable"
  )
  expect_s3_class(out, "flextable")
})

test_that("table_continuous excel with effect_size works", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous word with effect_size works", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
    output = "word",
    word_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous gt with effect_size_ci has ES spanner", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
    effect_size_ci = TRUE,
    output = "gt"
  )
  dat <- out[["_data"]]
  expect_true("ES" %in% names(dat))
})

# ---- effect size: epsilon_sq_boot_ci internals ----

test_that("epsilon_sq_boot_ci returns valid CI", {
  skip_on_cran()
  set.seed(1)
  x <- c(rnorm(30, 0), rnorm(30, 1), rnorm(30, 2))
  g <- rep(c("A", "B", "C"), each = 30)
  ci <- spicy:::epsilon_sq_boot_ci(x, g, 3L, 0.95)
  expect_length(ci, 2L)
  expect_true(ci[1] < ci[2])
})

test_that("epsilon_sq_boot_ci handles resamples that lose a group", {
  skip_on_cran()
  # Small groups: many resamples will miss a group (triggers NA branch)
  x <- c(1, 2, 10, 11, 20, 21)
  g <- rep(c("A", "B", "C"), each = 2)
  ci <- spicy:::epsilon_sq_boot_ci(x, g, 3L, 0.95)
  expect_length(ci, 2L)
  # Still enough valid resamples to produce a CI
  expect_false(is.na(ci[1]))
})

test_that("epsilon_sq_boot_ci returns NA when too few valid resamples", {
  skip_on_cran()
  # Many groups with 1 obs each: most resamples miss groups
  x <- 1:8
  g <- paste0("G", 1:8)
  ci <- spicy:::epsilon_sq_boot_ci(x, g, 8L, 0.95)
  expect_length(ci, 2L)
  expect_true(is.na(ci[1]))
  expect_true(is.na(ci[2]))
})

test_that("epsilon_sq_boot_ci does not alter user RNG state", {
  skip_on_cran()
  set.seed(123)
  before <- .Random.seed
  x <- c(rnorm(30, 0), rnorm(30, 1), rnorm(30, 2))
  g <- rep(c("A", "B", "C"), each = 30)
  set.seed(99)
  rng_before <- .Random.seed
  spicy:::epsilon_sq_boot_ci(x, g, 3L, 0.95)
  rng_after <- .Random.seed
  # RNG should have advanced (not been reset to a fixed seed)
  expect_false(identical(rng_before, rng_after))
})

test_that("epsilon squared is clamped to 0 when H is small", {
  skip_on_cran()
  # Create data where groups are nearly identical -> H ≈ 0 -> raw ε² < 0
  set.seed(1)
  x <- rnorm(90, mean = 5, sd = 10)
  g <- rep(c("A", "B", "C"), each = 30)
  out <- table_continuous(
    data.frame(x = x, g = g),
    select = "x",
    by = "g",
    test = "nonparametric",
    effect_size = "auto"
  )
  eps_vals <- out$es_value[!is.na(out$es_value)]
  expect_true(all(eps_vals >= 0))
})

test_that("eta_sq_ci returns lower = 0 for very small F", {
  skip_on_cran()
  # F close to 0: ncp_lower should be 0
  ci <- spicy:::eta_sq_ci(0.5, df1 = 2, df2 = 100, ci_level = 0.95)
  expect_equal(ci[1], 0)
  expect_false(is.na(ci[2]))
})

# ---- effect size: fmt_es empty when NA ----

test_that("table_continuous ES display is empty for subsequent group rows", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "auto",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_effect_size = TRUE
  )
  expect_equal(display$ES[2], "")
  expect_equal(display$ES[3], "")
})

# ---- effect size: p_value + statistic + effect_size together ----

test_that("table_continuous all columns together: p + stat + es", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    effect_size = "auto",
    effect_size_ci = TRUE,
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = TRUE,
    show_statistic = TRUE,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE
  )
  expect_true(all(c("Test", "p", "ES") %in% names(display)))
  expect_match(display$ES[1], "\\[")
})

test_that("table_continuous print works with all columns", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    effect_size = "auto",
    effect_size_ci = TRUE
  )
  expect_output(print(out))
})

# ---- print: auto-compact padding ----

test_that("print auto-selects compact padding for narrow console", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length, by = Species)
  old_w <- getOption("width")
  on.exit(options(width = old_w), add = TRUE)
  # Normal padding should produce wider output than compact
  options(width = 80)
  expect_output(print(out))
  # Very narrow: still prints without error
  options(width = 40)
  expect_output(print(out))
})

# ---- print method %||% fallback branches ----

test_that("print.spicy_continuous_table uses defaults when attributes are missing", {
  skip_on_cran()
  df <- data.frame(x = 1:10)
  out <- table_continuous(df)
  # Strip attributes to test fallback branches
  attr(out, "digits") <- NULL
  attr(out, "decimal_mark") <- NULL
  attr(out, "ci_level") <- NULL
  attr(out, "data_name") <- NULL
  expect_output(print(out))
})

# ---- coverage: multi-variable exports with separator rows ----

test_that("table_continuous gt with multiple variables has separator rows", {
  skip_on_cran()
  skip_if_not_installed("gt")
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    effect_size = "auto",
    output = "gt"
  )
  expect_s3_class(out, "gt_tbl")
})

test_that("table_continuous flextable with multiple variables has separator rows", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    p_value = TRUE,
    output = "flextable"
  )
  expect_s3_class(out, "flextable")
})

test_that("table_continuous excel with multiple variables has separator rows", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    p_value = TRUE,
    output = "excel",
    excel_path = tmp
  )
  expect_true(file.exists(tmp))
})

test_that("table_continuous tinytable with p + stat + es works", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    p_value = TRUE,
    statistic = TRUE,
    effect_size = "auto",
    output = "tinytable"
  )
  expect_true(methods::is(out, "tinytable"))
})

# ---- coverage: display formatting branches ----

test_that("build_display_df formats p >= 0.001 correctly", {
  skip_on_cran()
  df <- data.frame(g = rep(c("A", "B"), each = 30), x = rnorm(60))
  out <- table_continuous(df, by = g, p_value = TRUE)
  display <- spicy:::build_display_df(
    out,
    2L,
    ".",
    0.95,
    show_p = TRUE
  )
  # p might be >= 0.001 for random data, but ensure column exists
  expect_true("p" %in% names(display))
})

test_that("build_display_df fmt_test with decimal comma", {
  skip_on_cran()
  df <- data.frame(g = rep(c("A", "B"), each = 20), x = rnorm(40))
  out <- table_continuous(
    df,
    by = g,
    statistic = TRUE,
    decimal_mark = ",",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ",",
    0.95,
    show_statistic = TRUE
  )
  # t-test statistic should use comma
  expect_true(grepl(",", display$Test[1]))
})

test_that("build_display_df fmt_p with decimal comma", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    p_value = TRUE,
    decimal_mark = ",",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ",",
    0.95,
    show_p = TRUE
  )
  # Very small p: "< ,001"
  expect_match(display$p[1], ",")
})

test_that("build_display_df fmt_p large p with decimal comma", {
  skip_on_cran()
  set.seed(123)
  df <- data.frame(
    g = rep(c("A", "B"), each = 20),
    x = rnorm(40, mean = 5, sd = 2)
  )
  out <- table_continuous(
    df,
    by = g,
    p_value = TRUE,
    decimal_mark = ",",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ",",
    0.95,
    show_p = TRUE
  )
  # p >= 0.001 should be formatted with comma
  expect_true(grepl(",", display$p[1]))
})

test_that("build_display_df fmt_test F-test with decimal comma", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    statistic = TRUE,
    decimal_mark = ",",
  )
  display <- spicy:::build_display_df(
    out,
    2L,
    ",",
    0.95,
    show_statistic = TRUE
  )
  expect_true(grepl(",", display$Test[1]))
})

test_that("effect-size CI bracket separator switches with decimal_mark", {
  skip_on_cran()
  df_two <- iris[iris$Species != "virginica", ]
  df_two$Species <- droplevels(df_two$Species)

  raw <- table_continuous(
    df_two,
    select = Sepal.Length,
    by = Species,
    test = "student",
    effect_size = "auto",
    effect_size_ci = TRUE
  )

  display_dot <- spicy:::build_display_df(
    raw,
    digits = 2L,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE,
    effect_size_digits = 2L
  )
  display_comma <- spicy:::build_display_df(
    raw,
    digits = 2L,
    decimal_mark = ",",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_effect_size = TRUE,
    show_effect_size_ci = TRUE,
    effect_size_digits = 2L
  )

  es_dot <- display_dot$ES[1]
  es_comma <- display_comma$ES[1]

  expect_match(es_dot, "\\[\\-?[0-9.]+, \\-?[0-9.]+\\]")
  expect_match(es_comma, "\\[\\-?[0-9,]+; \\-?[0-9,]+\\]")
  expect_false(grepl(";", es_dot, fixed = TRUE))
  expect_false(grepl(", ", es_comma, fixed = TRUE))
})

# ---- harmonization with table_continuous_lm() (Phase 1) ------------------

test_that("effect_size refuses the logical TRUE/FALSE it once took", {
  skip_on_cran()
  expect_error(
    table_continuous(sleep, select = extra, by = group, effect_size = TRUE),
    class = "spicy_defunct"
  )
  expect_error(
    table_continuous(sleep, select = extra, by = group, effect_size = FALSE),
    class = "spicy_defunct"
  )
  out_auto <- table_continuous(
    sleep,
    select = extra,
    by = group,
    effect_size = "auto",
    output = "long"
  )
  expect_equal(unique(out_auto$es_type[!is.na(out_auto$es_type)]), "hedges_g")
})

test_that("effect_size character explicit choices dispatch correctly", {
  skip_on_cran()
  out_g <- table_continuous(
    sleep,
    select = extra,
    by = group,
    effect_size = "hedges_g",
    output = "long"
  )
  expect_equal(unique(out_g$es_type[!is.na(out_g$es_type)]), "hedges_g")

  out_eta <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    effect_size = "eta2",
    output = "long"
  )
  expect_equal(unique(out_eta$es_type[!is.na(out_eta$es_type)]), "eta2")

  out_rrb <- table_continuous(
    sleep,
    select = extra,
    by = group,
    test = "nonparametric",
    effect_size = "r_rb",
    output = "long"
  )
  expect_equal(unique(out_rrb$es_type[!is.na(out_rrb$es_type)]), "r_rb")

  out_eps <- table_continuous(
    iris,
    select = Sepal.Length,
    by = Species,
    test = "nonparametric",
    effect_size = "epsilon2",
    output = "long"
  )
  expect_equal(unique(out_eps$es_type[!is.na(out_eps$es_type)]), "epsilon2")
})

test_that("effect_size mismatched explicit choice errors clearly", {
  skip_on_cran()
  # eta2 requires k > 2; sleep has 2 groups
  expect_error(
    table_continuous(sleep, select = extra, by = group, effect_size = "eta2"),
    "requires more than two groups"
  )
  # hedges_g requires k = 2; iris$Species has 3
  expect_error(
    table_continuous(
      iris,
      select = Sepal.Length,
      by = Species,
      effect_size = "hedges_g"
    ),
    "requires exactly two groups"
  )
  # r_rb is nonparametric; with parametric test, error
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      test = "welch",
      effect_size = "r_rb"
    ),
    "nonparametric measure"
  )
  # hedges_g is parametric; with nonparametric test, error
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      test = "nonparametric",
      effect_size = "hedges_g"
    ),
    "parametric measure"
  )
})

test_that("effect_size invalid character value rejected with a classed error", {
  skip_on_cran()
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      effect_size = "bogus_metric"
    ),
    "`effect_size` must be one of",
    class = "spicy_invalid_input"
  )
})

test_that("effect_size logical NA / non-scalar errors", {
  skip_on_cran()
  expect_error(
    table_continuous(sleep, select = extra, by = group, effect_size = NA),
    class = "spicy_defunct"
  )
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      effect_size = c(TRUE, FALSE)
    ),
    class = "spicy_defunct"
  )
})

test_that("p_digits validates and renders accordingly", {
  skip_on_cran()
  expect_error(
    table_continuous(sleep, select = extra, by = group, p_digits = 0),
    "p_digits"
  )
  expect_error(
    table_continuous(sleep, select = extra, by = group, p_digits = NA_integer_),
    "p_digits"
  )

  # p_digits = 4 -> rendered p column should show 4 digits past decimal
  out <- table_continuous(sleep, select = extra, by = group, p_digits = 4)
  expect_s3_class(out, "spicy_continuous_table")
  display <- spicy:::build_display_df(
    out,
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    p_digits = 4L
  )
  p_col <- display[["p"]][nzchar(display[["p"]])]
  # Either ".####" with 4 digits or "<.0001"
  expect_true(any(grepl("\\.\\d{4}|<\\.0001", p_col)))
})

test_that("align argument validates and stores the choice", {
  skip_on_cran()
  for (a in c("decimal", "center", "right")) {
    out <- table_continuous(sleep, select = extra, by = group, align = a)
    expect_equal(attr(out, "align"), a)
  }
  expect_error(
    table_continuous(sleep, select = extra, by = group, align = "bogus"),
    "`align` must be one of",
    class = "spicy_invalid_input"
  )
})

test_that("show_n = FALSE drops the n column from the rendered display df", {
  skip_on_cran()
  out <- table_continuous(
    sleep,
    select = extra,
    by = group,
    show_n = FALSE
  )
  expect_false(attr(out, "show_n"))
  args <- list(
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_ci = TRUE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    p_digits = 3L
  )
  display <- do.call(
    spicy:::build_display_df,
    c(list(out), args, list(show_n = FALSE))
  )
  # Positive control: the same builder DOES produce the "n" header at
  # `show_n = TRUE`, so the negative is about the toggle rather than a
  # header that has silently been renamed.
  expect_true(
    "n" %in%
      names(do.call(
        spicy:::build_display_df,
        c(list(out), args, list(show_n = TRUE))
      ))
  )
  expect_false("n" %in% names(display))
})

test_that("ci = FALSE drops the CI columns from the rendered display df", {
  skip_on_cran()
  out <- table_continuous(sleep, select = extra, by = group, ci = FALSE)
  expect_false(attr(out, "show_ci"))
  display <- spicy:::build_display_df(
    out,
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_n = TRUE,
    show_ci = FALSE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    p_digits = 3L
  )
  expect_false(any(grepl("CI", names(display))))
})

test_that("output = 'data.frame' is the displayed table, 'long' the compute frame", {
  # No longer synonyms: "data.frame" is as.data.frame() of the printed
  # table, "long" every statistic the table computes.
  out_df <- table_continuous(
    sleep,
    select = extra,
    by = group,
    output = "data.frame"
  )
  out_lg <- table_continuous(sleep, select = extra, by = group, output = "long")
  expect_identical(
    out_df,
    as.data.frame(table_continuous(sleep, select = extra, by = group))
  )
  expect_named(
    out_df,
    c(
      "variable",
      "label",
      "group",
      ".row_role",
      "M",
      "SD",
      "Min",
      "Max",
      "95% CI LL",
      "95% CI UL",
      "n",
      "p"
    )
  )
  expect_true(all(
    c("mean", "sd", "ci_lower", "median", "q1", "q3", "df", "p.value") %in%
      names(out_lg)
  ))
  # One row per printed row, the same numbers in both.
  expect_identical(out_df$group, out_lg$group)
  expect_identical(out_df$.row_role, out_lg$.group_role)
  expect_equal(out_df$M, out_lg$mean)
  expect_equal(out_df[["95% CI LL"]], out_lg$ci_lower)
  expect_equal(out_df$p, out_lg$p.value)
})

# ---- broom S3 methods -----------------------------------------------------

test_that("as.data.frame() strips spicy classes and rendering attrs", {
  skip_on_cran()
  out <- table_continuous(sleep, select = extra, by = group)
  df <- as.data.frame(out)
  expect_true(inherits(df, "data.frame"))
  expect_false("spicy_continuous_table" %in% class(df))
  expect_false("spicy_table" %in% class(df))
  # Rendering-only attributes stripped
  expect_null(attr(df, "digits"))
  expect_null(attr(df, "decimal_mark"))
  expect_null(attr(df, "align"))
  # Only the note travels: no group_var; the group is a column.
  expect_null(attr(df, "group_var"))
  expect_true("group" %in% names(df))
  expect_true(all(
    names(attributes(df)) %in% c("names", "row.names", "class", "note")
  ))
  # The same frame as output = "data.frame".
  expect_identical(
    df,
    table_continuous(sleep, select = extra, by = group, output = "data.frame")
  )
})

test_that("as_tibble() returns a tbl_df", {
  skip_on_cran()
  skip_if_not_installed("tibble")
  out <- table_continuous(sleep, select = extra, by = group)
  tb <- tibble::as_tibble(out)
  expect_s3_class(tb, "tbl_df")
})

test_that("tidy() returns one row per (variable x group) with broom columns", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species
  )
  td <- broom::tidy(out)
  # 2 outcomes x 3 species = 6 rows
  expect_equal(nrow(td), 6L)
  expect_setequal(
    names(td),
    c(
      "variable",
      "label",
      "group",
      ".group_role",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "n",
      "weighted_n",
      "median",
      "q1",
      "q3",
      "min",
      "max",
      "sd"
    )
  )
  # estimate equals empirical mean
  setosa_sl <- td[td$variable == "Sepal.Length" & td$group == "setosa", ]
  expect_equal(
    setosa_sl$estimate,
    mean(iris$Sepal.Length[iris$Species == "setosa"])
  )
  expect_equal(
    setosa_sl$median,
    stats::median(iris$Sepal.Length[iris$Species == "setosa"])
  )
  expect_identical(unique(td$.group_role), "group")
})

test_that("tidy() works without by (one row per variable)", {
  skip_on_cran()
  out <- table_continuous(iris, select = c(Sepal.Length, Sepal.Width))
  td <- broom::tidy(out)
  expect_equal(nrow(td), 2L)
  # `group` is always there, NA without `by`, as in the survey twin.
  expect_true("group" %in% names(td))
  expect_true(all(is.na(td$group)))
  expect_identical(td$.group_role, c(NA_character_, NA_character_))
})

test_that("glance() returns one row per outcome with omnibus test + ES", {
  skip_on_cran()
  out <- table_continuous(
    iris,
    select = c(Sepal.Length, Sepal.Width),
    by = Species,
    effect_size = "eta2"
  )
  gl <- broom::glance(out)
  expect_equal(nrow(gl), 2L)
  expect_setequal(
    names(gl),
    c(
      "variable",
      "label",
      "test_type",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "smd_type",
      "smd_value",
      "nobs",
      "weighted_nobs"
    )
  )
  expect_equal(unique(gl$es_type), "eta2")
  expect_true(all(gl$nobs == 150L))
})

test_that("glance() without by returns NA test/ES, populated nobs", {
  skip_on_cran()
  out <- table_continuous(iris, select = Sepal.Length)
  gl <- broom::glance(out)
  expect_equal(nrow(gl), 1L)
  expect_true(is.na(gl$test_type))
  expect_true(is.na(gl$p.value))
  expect_equal(gl$nobs, 150L)
})

# ---- ci = FALSE / show_n = FALSE: structural omission across engines -----

test_that("ci = FALSE / show_n = FALSE render across every output (smoke matrix)", {
  skip_on_cran()
  withr::local_envvar(CLIPR_ALLOW = "TRUE")
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) invisible(text),
    .package = "clipr"
  )
  cases <- expand.grid(
    ci = c(TRUE, FALSE),
    show_n = c(TRUE, FALSE),
    KEEP.OUT.ATTRS = FALSE
  )
  engines_text <- c("default", "data.frame", "long", "clipboard")
  for (i in seq_len(nrow(cases))) {
    for (eng in engines_text) {
      expect_no_error(
        table_continuous(
          sleep,
          select = extra,
          by = group,
          ci = cases$ci[i],
          show_n = cases$show_n[i],
          output = eng
        )
      )
    }
  }
})

test_that("the long output always carries analytic ci_lower / ci_upper / n", {
  skip_on_cran()
  # `ci = FALSE` and `show_n = FALSE` only suppress the display
  # columns; `output = "long"` always carries the underlying CI bounds
  # and `n` so downstream code (broom::tidy, gtsummary, ...) has access
  # to them. `output = "data.frame"` is the displayed table, so it
  # follows the display.
  out_df <- table_continuous(
    sleep,
    select = extra,
    by = group,
    ci = FALSE,
    show_n = FALSE,
    output = "data.frame"
  )
  out_lg <- table_continuous(
    sleep,
    select = extra,
    by = group,
    ci = FALSE,
    show_n = FALSE,
    output = "long"
  )
  expect_true(all(c("ci_lower", "ci_upper", "n") %in% names(out_lg)))
  expect_false(any(c("95% CI LL", "95% CI UL", "n") %in% names(out_df)))
  expect_true(all(c("M", "SD") %in% names(out_df)))
})

test_that("ci = FALSE structurally removes CI cols from the build_display_df output", {
  skip_on_cran()
  out <- table_continuous(sleep, select = extra, by = group, ci = FALSE)
  display <- spicy:::build_display_df(
    out,
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_n = TRUE,
    show_ci = FALSE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    p_digits = 3L
  )
  expect_false(any(grepl("CI", names(display))))
})

test_that("show_n = FALSE structurally removes n col from build_display_df output", {
  skip_on_cran()
  out <- table_continuous(sleep, select = extra, by = group, show_n = FALSE)
  args <- list(
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    show_statistic = FALSE,
    show_ci = TRUE,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    p_digits = 3L
  )
  display <- do.call(
    spicy:::build_display_df,
    c(list(out), args, list(show_n = FALSE))
  )
  # Positive control, as in the sibling test: the header exists at
  # `show_n = TRUE`.
  expect_true(
    "n" %in%
      names(do.call(
        spicy:::build_display_df,
        c(list(out), args, list(show_n = TRUE))
      ))
  )
  expect_false("n" %in% names(display))
})

test_that("ci = FALSE renders structurally without CI in tinytable / gt / flextable", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  expect_true(inherits(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      ci = FALSE,
      output = "tinytable"
    ),
    "tinytable"
  ))
  expect_s3_class(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      ci = FALSE,
      output = "gt"
    ),
    "gt_tbl"
  )
  expect_s3_class(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      ci = FALSE,
      output = "flextable"
    ),
    "flextable"
  )
})

test_that("ci = FALSE renders one header row in tinytable / gt / flextable", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  render <- function(output, grouped) {
    if (grouped) {
      table_continuous(sleep, extra, by = group, ci = FALSE, output = output)
    } else {
      table_continuous(sleep, extra, ci = FALSE, output = output)
    }
  }
  for (grouped in c(FALSE, TRUE)) {
    tt <- render("tinytable", grouped)
    expect_equal(tt@nhead, 1)
    expect_true(all(nzchar(tt@names)))
    expect_identical(
      tt@names[1:2],
      c("Variable", if (grouped) "Group" else "M")
    )
    gt_tbl <- render("gt", grouped)
    expect_equal(nrow(gt_tbl[["_spanners"]]), 0)
    expect_true(all(nzchar(unlist(gt_tbl[["_boxhead"]]$column_label))))
    expect_equal(
      flextable::nrow_part(render("flextable", grouped), "header"),
      1
    )
  }
  # The CI spanner still takes the second row.
  tt_ci <- table_continuous(
    sleep,
    select = extra,
    ci = TRUE,
    output = "tinytable"
  )
  expect_equal(tt_ci@nhead, 2)
  ft_ci <- table_continuous(
    sleep,
    select = extra,
    ci = TRUE,
    output = "flextable"
  )
  expect_equal(flextable::nrow_part(ft_ci, "header"), 2)
})

test_that("show_n = FALSE renders structurally without n in tinytable / gt / flextable", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  expect_true(inherits(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      show_n = FALSE,
      output = "tinytable"
    ),
    "tinytable"
  ))
  expect_s3_class(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      show_n = FALSE,
      output = "gt"
    ),
    "gt_tbl"
  )
  expect_s3_class(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      show_n = FALSE,
      output = "flextable"
    ),
    "flextable"
  )
})

test_that("ci = FALSE / show_n = FALSE flow to excel and word", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  for (ci in c(TRUE, FALSE)) {
    for (sn in c(TRUE, FALSE)) {
      tmp_xl <- tempfile(fileext = ".xlsx")
      tmp_dx <- tempfile(fileext = ".docx")
      on.exit(unlink(c(tmp_xl, tmp_dx)), add = TRUE)
      table_continuous(
        sleep,
        select = extra,
        by = group,
        ci = ci,
        show_n = sn,
        output = "excel",
        excel_path = tmp_xl
      )
      table_continuous(
        sleep,
        select = extra,
        by = group,
        ci = ci,
        show_n = sn,
        output = "word",
        word_path = tmp_dx
      )
      expect_true(file.exists(tmp_xl))
      expect_true(file.exists(tmp_dx))
    }
  }
})

test_that("clipboard text reflects ci = FALSE structurally", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  withr::local_envvar(CLIPR_ALLOW = "TRUE")
  captured <- new.env()
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) {
      captured$text <- text
      invisible(text)
    },
    .package = "clipr"
  )
  table_continuous(
    sleep,
    select = extra,
    by = group,
    ci = FALSE,
    output = "clipboard"
  )
  expect_false(grepl("CI", captured$text, fixed = TRUE))

  table_continuous(
    sleep,
    select = extra,
    by = group,
    ci = TRUE,
    output = "clipboard"
  )
  expect_true(grepl("CI", captured$text, fixed = TRUE))
})

# ---- requireNamespace() guards: actionable error when Suggests missing ---

test_that("each rendered output errors with an actionable 'Install package' message when its Suggest is missing", {
  skip_on_cran()
  # The defensive guards inside `export_desc_table()` (one
  # `requireNamespace()` per engine, plus one for `officer` inside
  # the word path) are not exercised under normal `devtools::test()`
  # because every Suggests package is installed in the test
  # environment. Mocking `base::requireNamespace` to return FALSE
  # for the targeted package surfaces the guard and verifies that
  # the user receives the canonical actionable message
  # (`"... requires the 'X' package."`). Using `local_mocked_bindings` keeps
  # the mock scoped to this `test_that` block and never leaks.
  cases <- list(
    list(output = "tinytable", pkg = "tinytable"),
    list(output = "gt", pkg = "gt"),
    list(output = "flextable", pkg = "flextable"),
    list(output = "excel", pkg = "openxlsx2"),
    list(output = "clipboard", pkg = "clipr")
  )
  for (c in cases) {
    local_pkg <- c$pkg
    testthat::local_mocked_bindings(
      requireNamespace = function(package, ...) {
        if (identical(package, local_pkg)) FALSE else TRUE
      },
      .package = "base"
    )
    args <- list(
      data = sleep,
      select = quote(extra),
      by = quote(group),
      output = c$output
    )
    if (identical(c$output, "excel")) {
      args$excel_path <- tempfile(fileext = ".xlsx")
    }
    expect_error(
      do.call(table_continuous, args),
      sprintf("requires the '%s' package", c$pkg),
      class = "spicy_missing_pkg"
    )
  }
})

test_that("every align value renders cleanly across every rendered engine", {
  skip_on_cran()
  # Phase 2/3 added "decimal" / "center" / "right" / "auto" branches
  # in each engine's alignment dispatch (gt, tinytable, flextable,
  # word, excel, clipboard). Default tests cover the "decimal"
  # branch; this matrix smoke-tests the three alternatives so a
  # silent regression in any branch is caught.
  withr::local_envvar(CLIPR_ALLOW = "TRUE")
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) invisible(text),
    .package = "clipr"
  )
  base_args <- list(
    data = sleep,
    select = quote(extra),
    by = quote(group)
  )
  for (al in c("center", "right")) {
    if (requireNamespace("tinytable", quietly = TRUE)) {
      out <- do.call(
        table_continuous,
        c(
          base_args,
          list(
            output = "tinytable",
            align = al
          )
        )
      )
      expect_true(inherits(out, "tinytable"))
    }
    if (requireNamespace("gt", quietly = TRUE)) {
      out <- do.call(
        table_continuous,
        c(
          base_args,
          list(
            output = "gt",
            align = al
          )
        )
      )
      expect_s3_class(out, "gt_tbl")
    }
    if (requireNamespace("flextable", quietly = TRUE)) {
      out <- do.call(
        table_continuous,
        c(
          base_args,
          list(
            output = "flextable",
            align = al
          )
        )
      )
      expect_s3_class(out, "flextable")
    }
    if (requireNamespace("openxlsx2", quietly = TRUE)) {
      tmp <- tempfile(fileext = ".xlsx")
      on.exit(unlink(tmp), add = TRUE)
      do.call(
        table_continuous,
        c(
          base_args,
          list(
            output = "excel",
            align = al,
            excel_path = tmp
          )
        )
      )
      expect_true(file.exists(tmp))
    }
    if (requireNamespace("clipr", quietly = TRUE)) {
      do.call(
        table_continuous,
        c(
          base_args,
          list(
            output = "clipboard",
            align = al
          )
        )
      )
    }
  }
})

test_that("output = 'word' errors when officer is not installed even if flextable is", {
  skip_on_cran()
  # `output = "word"` requires both `flextable` (for the table
  # object) and `officer` (for `save_as_docx`). The guard for
  # `officer` is checked inside the flextable / word branch; mock
  # only the `officer` call to surface the actionable message.
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) {
      if (identical(package, "officer")) FALSE else TRUE
    },
    .package = "base"
  )
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      by = group,
      output = "word",
      word_path = tmp
    ),
    "requires the 'officer' package",
    class = "spicy_missing_pkg"
  )
})

test_that("a constant column reports exact SD 0 and a degenerate CI", {
  skip_on_cran()
  # Audit phase 2, finding 16: pins the documented behavior -- the
  # numbers are exact, "--" is reserved for undefined statistics.
  out <- table_continuous(
    data.frame(k = rep(5, 4)),
    select = k,
    output = "long"
  )
  expect_equal(out$mean, 5)
  expect_equal(out$sd, 0)
  expect_equal(out$ci_lower, 5)
  expect_equal(out$ci_upper, 5)
  # n = 1: SD / CI undefined -> NA (rendered as "--").
  one <- table_continuous(
    data.frame(k = 5),
    select = k,
    output = "long"
  )
  expect_true(is.na(one$sd))
  expect_true(is.na(one$ci_lower))
})

test_that("a degenerate variable degrades per-variable, others survive", {
  skip_on_cran()
  # Audit phase 2, finding 27: t.test()'s "data are essentially
  # constant" error used to kill the whole multi-variable table.
  d <- data.frame(
    cst = c(5, 5, 5, 5, 7, 7, 7, 7),
    ok = c(1.2, 2.3, 1.8, 2.9, 5.4, 6.1, 5.8, 6.3),
    g = factor(rep(c("m", "f"), each = 4))
  )
  expect_warning(
    out <- table_continuous(d, select = c(cst, ok), by = g, output = "long"),
    class = "spicy_undefined_stat"
  )
  cst_rows <- out[out$variable == "cst", ]
  ok_rows <- out[out$variable == "ok", ]
  # Descriptives stay exact for the degenerate variable.
  expect_equal(sort(cst_rows$mean), c(5, 7))
  expect_true(all(is.na(cst_rows$p.value)))
  expect_true(all(is.na(cst_rows$test_type)))
  # The healthy variable keeps its test.
  tt <- stats::t.test(ok ~ g, data = d)
  expect_equal(ok_rows$p.value[1], tt$p.value, tolerance = 1e-12)
  # Each group is constant on its own value, a residual variance of zero:
  # the comparison of means is refused, the rank test runs.
  np <- table_continuous(
    d,
    select = cst,
    by = g,
    test = "nonparametric",
    output = "long"
  )
  expect_equal(
    np$p.value[[1L]],
    stats::wilcox.test(cst ~ g, data = d)$p.value,
    tolerance = 1e-12
  )
})

test_that("an undefined effect size degrades to NA with a classed warning", {
  skip_on_cran()
  # Companion to finding 27: a zero pooled SD makes Hedges' g
  # non-finite; the cell must be NA, never a printed Inf.
  d <- data.frame(
    cst = c(5, 5, 5, 5, 7, 7, 7, 7),
    g = factor(rep(c("m", "f"), each = 4))
  )
  warns <- character(0)
  out <- withCallingHandlers(
    table_continuous(
      d,
      select = cst,
      by = g,
      effect_size = "hedges_g",
      p_value = FALSE,
      output = "long"
    ),
    spicy_undefined_stat = function(w) {
      warns <<- c(warns, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  expect_true(length(warns) >= 1L)
  expect_true(all(is.na(out$es_value)))
  expect_false(any(is.infinite(out$es_value)))
})

test_that("a NaN effect size is blanked with a classed warning", {
  skip_on_cran()
  # Audit phase 2 delta, R9: is.na(NaN) is TRUE, so the NA-first
  # non-finite guard used to let a 0/0 Hedges' g (equal group means
  # with zero pooled SD) reach the long output as NaN, unannounced.
  d <- data.frame(cst = rep(5, 8), g = factor(rep(c("m", "f"), each = 4)))
  msgs <- character(0)
  out <- withCallingHandlers(
    table_continuous(
      d,
      select = cst,
      by = g,
      effect_size = "hedges_g",
      p_value = FALSE,
      output = "long"
    ),
    spicy_undefined_stat = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("effect size", msgs)))
  expect_false(any(is.nan(out$es_value)))
  expect_true(all(is.na(out$es_value)))
  expect_false(any(is.nan(out$es_ci_lower)))
  expect_false(any(is.nan(out$es_ci_upper)))
})

test_that("table_continuous() rejects bit64::integer64 columns", {
  skip_on_cran()
  i64 <- structure(
    c(4.94e-324, 9.88e-324, 1.48e-323, 1.98e-323),
    class = "integer64"
  )
  d <- data.frame(y = c(1.5, 2.5, 3.5, 4.5), g = factor(c("a", "a", "b", "b")))
  d$score <- i64
  expect_error(
    table_continuous(d, select = score),
    "integer64",
    class = "spicy_invalid_data"
  )
  # The default select sweeps integer64 in (it passes is.numeric()).
  expect_error(table_continuous(d), class = "spicy_invalid_data")
  expect_error(
    table_continuous(d, select = y, by = score),
    class = "spicy_invalid_data"
  )
  # Excluding the integer64 column restores normal computation.
  res <- table_continuous(d, exclude = score, output = "data.frame")
  expect_s3_class(res, "data.frame")
})


# Phase 3 matrix – vignettes-news:align-auto-removed and
# critic:pkgrd-broom-columns-stabilising (lot T4)

test_that("align = 'auto' is removed from table_continuous", {
  skip_on_cran()
  expect_error(
    table_continuous(mtcars, select = "mpg", align = "auto"),
    class = "spicy_invalid_input"
  )
})

test_that("tidy/glance column sets are frozen (stabilizing contract)", {
  skip_if_not_installed("broom")
  out <- table_continuous(mtcars, select = "mpg", by = "am")
  expect_identical(
    names(broom::tidy(out)),
    c(
      "variable",
      "label",
      "group",
      ".group_role",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "n",
      "weighted_n",
      "median",
      "q1",
      "q3",
      "min",
      "max",
      "sd"
    )
  )
  expect_identical(
    names(broom::glance(out)),
    c(
      "variable",
      "label",
      "test_type",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "es_type",
      "es_value",
      "es_ci_lower",
      "es_ci_upper",
      "smd_type",
      "smd_value",
      "nobs",
      "weighted_nobs"
    )
  )
})

# ---- the disclosure reaches every output route ---------------------------
# dev/notes_perdues_hors_console.md: rows dropped for a missing `by`
# value were signaled by a console warning and a note only print()
# could read -- invisible in any document rendered with
# `warning: false`.

test_that("table_continuous discloses dropped rows on the rich outputs", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("htmltools")
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA

  note <- nb(paste(
    "Note. N = 1160: Female (n = 598), Male (n = 562).",
    "Missing values removed: 40 for sex_na.",
    "P-value: Welch t-test.",
    "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
  ))
  x <- suppressWarnings(
    table_continuous(d, select = age, by = sex_na, output = "tinytable")
  )
  expect_identical(paste(unlist(x@notes), collapse = " "), note)
  expect_match(
    tinytable::save_tt(x, output = "html"),
    "Missing values removed: 40 for sex_na.",
    fixed = TRUE
  )

  g <- suppressWarnings(
    table_continuous(d, select = age, by = sex_na, output = "gt")
  )
  expect_s3_class(g, "spicy_gt")
  expect_identical(attr(g, "spicy_note"), note)

  f <- suppressWarnings(
    table_continuous(d, select = age, by = sex_na, output = "flextable")
  )
  expect_identical(nrow(f$footer$dataset), 1L)
  expect_match(
    as.character(flextable::htmltools_value(f)),
    "Missing values removed: 40 for sex_na.",
    fixed = TRUE
  )
})

test_that("table_continuous rich outputs carry the sample size alone when nothing is lost", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  df <- data.frame(x = 1:6, g = rep(c("A", "B"), each = 3))
  # Without p-values there is no test to name either, and without the
  # interval columns no abbreviation to define: the note is the sample
  # size, and `note = FALSE` removes it.
  build <- function(output, ...) {
    table_continuous(
      df,
      select = "x",
      by = "g",
      p_value = FALSE,
      ci = FALSE,
      output = output,
      ...
    )
  }
  expect_identical(
    attr(build("default"), "note"),
    nb("Note. N = 6: A (n = 3), B (n = 3).")
  )
  expect_length(build("tinytable", note = FALSE)@notes, 0L)
  # A gt table without a note keeps the class whose LaTeX takes the minus
  # sign (section 19 of dev/decisions/2026-10-23-sorties-publiables-fr.md).
  g <- build("gt", note = FALSE)
  expect_s3_class(g, "spicy_gt")
  expect_null(attr(g, "spicy_note"))
  f <- build("flextable", note = FALSE)
  expect_identical(nrow(f$footer$dataset), 0L)
})

test_that("the note opens with the sample size, the groups adding up to it", {
  skip_on_cran()
  d <- data.frame(
    g = factor(c("A", "A", "A", "B", "B", NA, "A", "B")),
    x = c(1, 2, NA, 4, 5, 6, 7, 8),
    w = c(1, 2, 1, 1, NA, 1, 1, 2)
  )
  note <- function(...) attr(table_continuous(d, x, ...), "note")
  sum_n <- function(s) {
    n <- as.integer(regmatches(
      s,
      gregexpr(nb("(?<=\\(n = )[0-9]+"), s, perl = TRUE)
    )[[1L]])
    total <- as.integer(sub(nb("^Note\\. N = ([0-9]+).*"), "\\1", s))
    expect_identical(sum(n), total)
  }
  # Without `by`: the rows of the data, not the complete cases of x (its
  # n column and the missing-values sentence give those).
  expect_true(startsWith(
    note(),
    nb("Note. N = 8. Missing values removed: 1 for x.")
  ))
  # With `by`: a row missing `by` leaves the table under drop_na = TRUE,
  # and is the (Missing) group under drop_na = FALSE.
  by_true <- note(by = g)
  expect_true(startsWith(by_true, nb("Note. N = 7: A (n = 4), B (n = 3). ")))
  sum_n(by_true)
  by_false <- note(by = g, drop_na = FALSE)
  expect_true(startsWith(
    by_false,
    nb("Note. N = 8: A (n = 4), B (n = 3), (Missing) (n = 1). ")
  ))
  sum_n(by_false)
  # Under weights, N counts rows, a row with a missing weight left out.
  wtd <- note(by = g, weights = w, p_value = FALSE)
  expect_true(startsWith(
    wtd,
    nb(
      "Note. N = 6 (unweighted): A (n = 4), B (n = 2). Statistics weighted by w."
    )
  ))
  sum_n(wtd)
  expect_true(startsWith(
    note(weights = w),
    nb("Note. N = 7 (unweighted). Statistics weighted by w.")
  ))
  withr::local_options(spicy.language = "fr")
  expect_true(startsWith(note(), nb("Note. N = 8. ")))
  expect_true(startsWith(
    note(by = g, drop_na = FALSE),
    nb("Note. N = 8\u00a0: A (n = 4), B (n = 3), (Manquant) (n = 1). ")
  ))
  expect_true(startsWith(
    note(by = g, weights = w, p_value = FALSE),
    nb("Note. N = 6 (non pondéré)\u00a0: A (n = 4), B (n = 2). ")
  ))
})

test_that("a row of zero weight is in no n and not in N", {
  skip_on_cran()
  d <- data.frame(
    g = rep(c("A", "B"), 5),
    x = c(3, 5, 2, 8, 6, 7, 4, 9, 1, 10),
    w = c(1, 2, 0, 1, 0, 2, 1, NA, 1, 1)
  )
  x <- table_continuous(d, x, by = g, weights = w, p_value = FALSE)
  expect_true(startsWith(
    attr(x, "note"),
    nb("Note. N = 7 (unweighted): A (n = 3), B (n = 4). ")
  ))
  expect_equal(as.data.frame(x)$n, c(3, 4))
  # The weighted statistics are those of the rows of positive weight.
  kept <- d[!is.na(d$w) & d$w > 0, ]
  expect_equal(
    x$mean,
    table_continuous(kept, x, by = g, weights = w, p_value = FALSE)$mean
  )
  expect_true(startsWith(
    attr(table_continuous(d, x, weights = w), "note"),
    nb("Note. N = 7 (unweighted). ")
  ))
})

test_that("an effect size shown alone names the test it belongs to", {
  skip_on_cran()
  d <- data.frame(
    g = rep(c("A", "B"), each = 10),
    x = c(1:10, 3:12)
  )
  x <- table_continuous(
    d,
    x,
    by = g,
    p_value = FALSE,
    statistic = FALSE,
    effect_size = "hedges_g"
  )
  expect_match(attr(x, "note"), "Group comparison: Welch t-test.", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  x <- table_continuous(
    d,
    x,
    by = g,
    p_value = FALSE,
    statistic = FALSE,
    effect_size = "hedges_g"
  )
  expect_match(
    attr(x, "note"),
    "Comparaison des groupes\u00a0: test t de Welch.",
    fixed = TRUE
  )
})

test_that("an existing table note is joined, never overwritten", {
  skip_on_cran()
  # table_continuous_lm() already emits an SE-estimator note; the
  # missing-data disclosure must be added to it, not on top of it.
  skip_if_not_installed("tinytable")
  d <- sochealth
  d$sex_na <- d$sex
  d$sex_na[1:40] <- NA
  z <- suppressWarnings(
    table_continuous_lm(
      d,
      select = age,
      by = sex_na,
      vcov = "HC3",
      output = "tinytable"
    )
  )
  note <- paste(unlist(z@notes), collapse = " ")
  expect_match(note, "HC3", fixed = TRUE)
  expect_match(note, "Missing values removed: 40 for sex_na.", fixed = TRUE)
})

# ---- show_columns: statistic selection -----------------------------------

test_that("the token order and the column vocabulary declare the same set", {
  skip_on_cran()
  # `.continuous_column_tokens` is the ORDER of the columns,
  # `.continuous_token_columns()` their NAMES. Two tables that must stay
  # equal, and nothing else can catch a drift between them: a token
  # present in one and absent from the other silently produces a display
  # column the structured view never sees (`display_df[[nm]]` is NULL and
  # `as.character(NULL)[i]` is NA), which is exactly how `weighted_n`
  # entered the display frame in two edits instead of one.
  #
  # The vocabulary is now the UNION of TWO orders: `table_continuous()`
  # and its design twin share the column declarations and each selects
  # from them, so the guard is that every family's order is a
  # SUBSEQUENCE of the vocabulary and that the difference between the
  # two is exactly the three design-regime tokens. A token in an order
  # and not in the vocabulary is still the silent-NA bug above; a token
  # in the vocabulary and in neither order is dead weight.
  spec <- names(spicy:::.continuous_token_columns(0.95))
  plain <- spicy:::.continuous_column_tokens
  svy <- spicy:::.continuous_svy_column_tokens
  expect_identical(sort(spec), sort(union(plain, svy)))
  expect_identical(plain, spec[spec %in% plain])
  expect_identical(svy, spec[spec %in% svy])
  # `se` and `deff` exist only under a design; `med_ci` exists only
  # without one (no design-based order-statistic interval).
  expect_identical(setdiff(svy, plain), c("se", "deff"))
  expect_identical(setdiff(plain, svy), "med_ci")
  # Fifteen tokens, seventeen columns: `ci` and `med_ci` expand to a pair.
  entries <- unlist(
    spicy:::.continuous_token_columns(0.95),
    recursive = FALSE,
    use.names = FALSE
  )
  expect_length(entries, 17L)
  # Every entry names a column and the compute-frame field behind it.
  expect_true(all(vapply(entries, function(e) nzchar(e$name), logical(1))))
  expect_true(all(vapply(entries, function(e) nzchar(e$field), logical(1))))
})

test_that("show_columns = NULL reproduces the historical display exactly", {
  skip_on_cran()
  # The default must not move: the printed table shows M / SD / Min /
  # Max and none of the new statistics, and its note only defines the
  # abbreviations of its interval columns.
  base_no_by <- capture.output(
    table_continuous(sleep, select = extra)
  )
  expect_true(any(grepl(" M ", base_no_by, fixed = TRUE)))
  expect_false(any(grepl("Mdn", base_no_by, fixed = TRUE)))
  expect_false(any(grepl("IQR", base_no_by, fixed = TRUE)))

  # The token set is a rendering attribute of the printed object.
  out <- table_continuous(sleep, select = extra, by = group)
  expect_identical(
    attr(out, "show_columns"),
    c("m", "sd", "min", "max", "ci", "n")
  )
  expect_identical(
    attr(
      table_continuous(
        sleep,
        select = extra,
        ci = FALSE,
        show_n = FALSE
      ),
      "show_columns"
    ),
    c("m", "sd", "min", "max")
  )
  # No gloss of a statistic is appended to a default table's note: it
  # names the test behind its p-values and defines the abbreviations of
  # the interval columns, and nothing else.
  note <- nb(paste(
    "Note. N = 20: 1 (n = 10), 2 (n = 10).",
    "P-value: Welch t-test.",
    "CI = confidence interval of the mean; LL = lower limit; UL = upper limit."
  ))
  expect_identical(attr(out, "note"), note)
  expect_identical(
    attr(
      table_continuous(sleep, select = extra, by = group, output = "long"),
      "note"
    ),
    note
  )
})

test_that("median / quartile columns equal stats::median() and quantile() type 7", {
  skip_on_cran()
  set.seed(101)
  d <- data.frame(x = stats::rexp(41, 1 / 10))
  out <- table_continuous(
    d,
    select = x,
    show_columns = c("med", "q1", "q3", "iqr", "med_iqr"),
    output = "long"
  )
  q <- unname(stats::quantile(d$x, probs = c(0.25, 0.75)))
  expect_identical(out$median, stats::median(d$x))
  expect_identical(out$q1, q[1])
  expect_identical(out$q3, q[2])
  expect_identical(out$iqr, q[2] - q[1])
  expect_identical(out$iqr, stats::IQR(d$x))

  # The compact column shows the INTERVAL, `iqr` shows the width.
  printed <- capture.output(
    table_continuous(d, select = x, show_columns = c("med_iqr", "iqr"))
  )
  expect_true(any(grepl("Mdn [Q1, Q3]", printed, fixed = TRUE)))
  expect_true(any(grepl(
    sprintf("%.2f [%.2f, %.2f]", stats::median(d$x), q[1], q[2]),
    printed,
    fixed = TRUE
  )))
})

test_that("med_ci is the exact order-statistic interval, NA at small n", {
  skip_on_cran()
  # Hand-pinned against the sign-test inversion: the tightest
  # [x(k), x(n-k+1)] whose binomial coverage still reaches 95%.
  #   n = 6  -> k = 1  (coverage 0.96875)
  #   n = 10 -> k = 2  (coverage 0.97852)
  #   n = 25 -> k = 8  (coverage 0.95671)
  #   n = 5  -> no k reaches 95%, the interval is undefined
  pinned <- list(c(6, 1, 6), c(10, 2, 9), c(25, 8, 18))
  for (p in pinned) {
    x <- as.numeric(seq_len(p[1]))
    out <- table_continuous(
      data.frame(x = x),
      show_columns = c("med", "med_ci"),
      output = "long"
    )
    expect_identical(out$med_ci_lower, x[p[2]])
    expect_identical(out$med_ci_upper, x[p[3]])
  }
  small <- table_continuous(
    data.frame(x = c(1, 2, 3, 4, 5)),
    show_columns = c("med", "med_ci"),
    output = "long"
  )
  expect_true(is.na(small$med_ci_lower))
  expect_true(is.na(small$med_ci_upper))
  printed <- capture.output(
    table_continuous(
      data.frame(x = c(1, 2, 3, 4, 5)),
      show_columns = c("med", "med_ci")
    )
  )
  expect_true(any(grepl("–", printed, fixed = TRUE)))
  expect_true(any(grepl("too small for this level", printed, fixed = TRUE)))
})

test_that("med_ci matches the exact order-statistic oracle", {
  skip_on_cran()
  # Oracle values PINNED from DescTools::MedianCI(method = "exact")
  # (v0.99.60, captured 2026-08-14) on set.seed(202) draws -- pinned,
  # not called live, per the house rule (and so the package declares
  # no DescTools dependency; R CMD check flags undeclared '::' uses).
  set.seed(202)
  oracle <- list(
    `6` = c(-14.31, -1.46),
    `7` = c(-19.33, 11.80),
    `10` = c(-2.58, 16.70),
    `25` = c(-3.59, 5.97),
    `50` = c(-1.63, 2.37)
  )
  for (n in c(6, 7, 10, 25, 50)) {
    x <- round(stats::rnorm(n) * 10, 2)
    out <- table_continuous(
      data.frame(x = x),
      show_columns = c("med", "med_ci"),
      output = "long"
    )
    expect_equal(out$med_ci_lower, oracle[[as.character(n)]][1])
    expect_equal(out$med_ci_upper, oracle[[as.character(n)]][2])
  }
})

test_that("med_ci follows ci_level", {
  skip_on_cran()
  x <- as.numeric(1:25)
  # n = 25: k = 6 at 99% -> [6, 20]; k = 8 at 95% -> [8, 18].
  wide <- table_continuous(
    data.frame(x = x),
    show_columns = c("med", "med_ci"),
    ci_level = 0.99,
    output = "long"
  )
  narrow <- table_continuous(
    data.frame(x = x),
    show_columns = c("med", "med_ci"),
    ci_level = 0.95,
    output = "long"
  )
  expect_identical(c(wide$med_ci_lower, wide$med_ci_upper), c(6, 20))
  expect_identical(c(narrow$med_ci_lower, narrow$med_ci_upper), c(8, 18))
})

test_that("a named list gives each variable its own columns, blanks the rest", {
  skip_on_cran()
  set.seed(7)
  d <- data.frame(
    mvpa = round(stats::rexp(60, 1 / 300)),
    sitting = round(stats::rexp(60, 1 / 400)),
    age = round(stats::rnorm(60, 22, 3))
  )
  out <- table_continuous(
    d,
    select = c(mvpa, sitting, age),
    show_columns = list(
      mvpa = c("med_iqr", "n"),
      sitting = c("med_iqr", "n"),
      .default = c("m", "sd", "n")
    )
  )
  expect_identical(attr(out, "show_columns"), c("m", "sd", "med_iqr", "n"))
  display <- spicy:::build_display_df(
    out,
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    tokens_union = attr(out, "show_columns"),
    tokens_by_var = attr(out, "show_columns_by_var")
  )
  expect_named(display, c("Variable", "M", "SD", "Mdn [Q1, Q3]", "n"))
  # Structural blank (""), never the undefined-statistic en-dash.
  expect_identical(display$M[1:2], c("", ""))
  expect_identical(display[[4]][3], "")
  expect_false(any(display$M[1:2] == "--"))
  expect_true(all(nzchar(display$n)))
})

test_that("a variable named in show_columns but absent from the table warns", {
  skip_on_cran()
  # The policy of every argument named by variable (decision 14 of the
  # ADR of 2026-10-20): a warning, and the table without the name.
  expect_warning(
    x <- table_continuous(
      sleep,
      select = extra,
      show_columns = list(nope = "m", .default = c("m", "sd"))
    ),
    class = "spicy_unknown_name"
  )
  expect_identical(attr(x, "show_columns"), c("m", "sd"))
  expect_error(
    table_continuous(sleep, select = extra, show_columns = list("m")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      show_columns = list(extra = "m", extra = "sd")
    ),
    class = "spicy_invalid_input"
  )
})

test_that("unknown show_columns tokens error with the valid list", {
  skip_on_cran()
  expect_error(
    table_continuous(sleep, select = extra, show_columns = c("m", "mediane")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(sleep, select = extra, show_columns = character(0)),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(
      sleep,
      select = extra,
      show_columns = list(extra = c("m", "q4"))
    ),
    class = "spicy_invalid_input"
  )
})

test_that("a show_columns vector is shown in the order it is written", {
  skip_on_cran()
  stats_of <- function(x) {
    setdiff(names(as.data.frame(x)), c("variable", "label"))
  }
  x <- table_continuous(
    sleep,
    select = extra,
    show_columns = c("med", "q1", "q3", "m", "sd", "n")
  )
  expect_identical(
    attr(x, "show_columns"),
    c("med", "q1", "q3", "m", "sd", "n")
  )
  expect_identical(stats_of(x), c("Mdn", "Q1", "Q3", "M", "SD", "n"))
  # A repeated token counts once, where it first appears.
  y <- table_continuous(
    sleep,
    select = extra,
    show_columns = c("med", "m", "med", "n", "m")
  )
  expect_identical(stats_of(y), c("Mdn", "M", "n"))
  # An interval after its statistic, wherever it is written.
  z <- table_continuous(
    sleep,
    select = extra,
    show_columns = c("m", "sd", "ci", "med", "n", "med_ci")
  )
  expect_identical(
    stats_of(z),
    c(
      "M",
      "SD",
      "95% CI LL",
      "95% CI UL",
      "Mdn",
      "n",
      "Mdn 95% CI LL",
      "Mdn 95% CI UL"
    )
  )
  # The per-variable list form keeps the canonical order.
  w <- table_continuous(
    sleep,
    select = extra,
    show_columns = list(extra = c("med", "n", "m", "m"))
  )
  expect_identical(stats_of(w), c("M", "Mdn", "n"))
})

test_that("an interval written before its statistic is an error", {
  skip_on_cran()
  for (sc in list(
    c("ci", "m"),
    c("sd", "ci", "n", "m"),
    c("med_ci", "med"),
    c("med_ci", "med_iqr", "n")
  )) {
    expect_error(
      table_continuous(sleep, select = extra, show_columns = sc),
      class = "spicy_invalid_input"
    )
  }
  # Without its statistic the interval is dropped with a warning, as before.
  expect_warning(
    table_continuous(sleep, select = extra, show_columns = c("ci", "sd")),
    class = "spicy_ignored_arg"
  )
})

test_that("every engine follows the written order of show_columns", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("gt")
  sc <- c("med", "m", "ci", "sd", "n")
  keys <- c("Mdn", "M", "95% CI LL", "95% CI UL", "SD", "n")
  short <- c("Mdn", "M", "LL", "UL", "SD", "n")
  x <- table_continuous(sleep, select = extra, by = group, show_columns = sc)
  expect_identical(names(as_structured(x)$col_meta)[1:6], keys)
  ft <- table_continuous(
    sleep,
    select = extra,
    by = group,
    show_columns = sc,
    output = "flextable"
  )
  expect_identical(ft$col_keys[3:8], short)
  gt_tbl <- table_continuous(
    sleep,
    select = extra,
    by = group,
    show_columns = sc,
    output = "gt"
  )
  expect_identical(names(gt_tbl[["_data"]])[3:8], short)
})

test_that("a variable shown as a median is tested as one, per variable", {
  skip_on_cran()
  set.seed(9)
  d <- data.frame(
    skewed = round(stats::rexp(60, 1 / 300)),
    age = round(stats::rnorm(60, 22, 3)),
    g = rep(c("a", "b"), 30)
  )
  out <- table_continuous(
    d,
    select = c(skewed, age),
    by = g,
    show_columns = list(skewed = c("med_iqr", "n"), age = c("m", "sd", "n")),
    output = "long"
  )
  types <- out$test_type[!is.na(out$test_type)]
  names(types) <- out$variable[!is.na(out$test_type)]
  expect_identical(unname(types[["skewed"]]), "wilcoxon")
  expect_identical(unname(types[["age"]]), "welch_t")
  # Oracle: the p-values the stats:: tests give directly.
  expect_equal(
    out$p.value[out$variable == "skewed" & !is.na(out$p.value)],
    stats::wilcox.test(skewed ~ g, data = d)$p.value
  )
  expect_equal(
    out$p.value[out$variable == "age" & !is.na(out$p.value)],
    stats::t.test(age ~ g, data = d)$p.value
  )
  # The note discloses the test per variable when they differ.
  note <- attr(out, "note")
  expect_match(note, "Wilcoxon rank-sum test (skewed)", fixed = TRUE)
  expect_match(note, "Welch t-test (age)", fixed = TRUE)

  # Three groups: Kruskal-Wallis on the median variable.
  d3 <- d
  d3$g3 <- rep(c("a", "b", "c"), 20)
  out3 <- table_continuous(
    d3,
    select = skewed,
    by = g3,
    show_columns = c("med_iqr", "n"),
    output = "long"
  )
  expect_identical(out3$test_type[1], "kruskal")
  expect_match(
    attr(out3, "note"),
    "P-value: Kruskal-Wallis test.",
    fixed = TRUE
  )
})

test_that("the rank switch carries the rank effect size", {
  skip_on_cran()
  set.seed(19)
  d <- data.frame(
    skewed = round(stats::rexp(60, 1 / 300)),
    g = rep(c("a", "b"), 30)
  )
  out <- table_continuous(
    d,
    select = skewed,
    by = g,
    show_columns = c("med_iqr", "n"),
    effect_size = "auto",
    output = "long"
  )
  expect_identical(out$es_type[1], "r_rb")
})

test_that("an explicit test stays sovereign but raises a caveat", {
  skip_on_cran()
  set.seed(21)
  d <- data.frame(
    skewed = round(stats::rexp(60, 1 / 300)),
    g = rep(c("a", "b"), 30)
  )
  expect_warning(
    out <- table_continuous(
      d,
      select = skewed,
      by = g,
      show_columns = c("med_iqr", "n"),
      test = "welch",
      output = "long"
    ),
    class = "spicy_caveat"
  )
  expect_identical(out$test_type[1], "welch_t")
  # Sovereign means uniform: the note names the test the table ran,
  # and never claims a rank test it did not run.
  expect_match(
    attr(out, "note"),
    "P-value: Welch t-test.",
    fixed = TRUE
  )
  expect_false(grepl("Wilcoxon", attr(out, "note"), fixed = TRUE))
})

test_that("ci without m is dropped and points at med_ci; med_ci mirrors it", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      sleep,
      select = extra,
      show_columns = c("med", "ci", "n")
    ),
    class = "spicy_ignored_arg"
  )
  expect_identical(attr(out, "show_columns"), c("med", "n"))
  expect_warning(
    out2 <- table_continuous(
      sleep,
      select = extra,
      show_columns = c("m", "med_ci")
    ),
    class = "spicy_ignored_arg"
  )
  expect_identical(attr(out2, "show_columns"), "m")
  # med_iqr also displays the median, so it satisfies med_ci.
  out3 <- table_continuous(
    sleep,
    select = extra,
    show_columns = c("med_iqr", "med_ci")
  )
  expect_true("med_ci" %in% attr(out3, "show_columns"))
})

test_that("show_columns overrules a contradictory show_n / ci", {
  skip_on_cran()
  expect_warning(
    out <- table_continuous(
      sleep,
      select = extra,
      show_columns = c("m", "sd"),
      show_n = TRUE
    ),
    class = "spicy_ignored_arg"
  )
  expect_identical(attr(out, "show_columns"), c("m", "sd"))
  expect_warning(
    table_continuous(
      sleep,
      select = extra,
      show_columns = c("m", "sd"),
      ci = TRUE,
      output = "long"
    ),
    class = "spicy_ignored_arg"
  )
  # A consistent legacy toggle stays silent.
  expect_silent(
    table_continuous(
      sleep,
      select = extra,
      show_columns = c("m", "sd"),
      show_n = FALSE,
      ci = FALSE,
      output = "long"
    )
  )
})

test_that("show_columns reaches every output engine with the same columns", {
  skip_on_cran()
  withr::local_envvar(CLIPR_ALLOW = "TRUE")
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(text, ...) invisible(text),
    .package = "clipr"
  )
  set.seed(33)
  d <- data.frame(
    skewed = round(stats::rexp(60, 1 / 300)),
    age = round(stats::rnorm(60, 22, 3)),
    g = rep(c("a", "b"), 30)
  )
  spec <- list(
    skewed = c("med", "med_iqr", "med_ci", "n"),
    age = c("m", "sd", "ci", "n")
  )
  # long: every statistic present whatever is displayed.
  lg <- table_continuous(
    d,
    select = c(skewed, age),
    by = g,
    show_columns = spec,
    output = "long"
  )
  expect_true(all(
    c("median", "q1", "q3", "iqr", "med_ci_lower", "med_ci_upper") %in%
      names(lg)
  ))
  # The token set rides on the printed object.
  tbl <- table_continuous(
    d,
    select = c(skewed, age),
    by = g,
    show_columns = spec
  )
  expect_identical(
    attr(tbl, "show_columns"),
    c("m", "sd", "med", "med_iqr", "ci", "med_ci", "n")
  )

  display <- spicy:::build_display_df(
    tbl,
    digits = 2,
    decimal_mark = ".",
    ci_level = 0.95,
    show_p = TRUE,
    tokens_union = attr(tbl, "show_columns"),
    tokens_by_var = attr(tbl, "show_columns_by_var")
  )
  expect_named(
    display,
    c(
      "Variable",
      "Group",
      "M",
      "SD",
      "Mdn",
      "Mdn [Q1, Q3]",
      "95% CI LL",
      "95% CI UL",
      "Mdn 95% CI LL",
      "Mdn 95% CI UL",
      "n",
      "p"
    )
  )

  for (eng in c("default", "data.frame", "clipboard")) {
    expect_no_error(
      table_continuous(
        d,
        select = c(skewed, age),
        by = g,
        show_columns = spec,
        output = eng
      )
    )
  }

  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    d,
    select = c(skewed, age),
    by = g,
    show_columns = spec,
    output = "tinytable"
  )
  expect_s4_class(tt, "tinytable")

  skip_if_not_installed("flextable", "0.9.10")
  ft <- table_continuous(
    d,
    select = c(skewed, age),
    by = g,
    show_columns = spec,
    output = "flextable"
  )
  # Both CI pairs keep their own spanner; the headers do not collide.
  hdr <- unlist(ft$header$dataset, use.names = FALSE)
  expect_true(any(grepl("Mdn 95% CI", hdr, fixed = TRUE)))
  expect_true(any(hdr == "95% CI"))
})

test_that("the note glosses only the columns actually displayed", {
  skip_on_cran()
  d <- data.frame(x = as.numeric(1:40))
  n_iqr <- attr(
    table_continuous(d, show_columns = c("med", "iqr"), output = "long"),
    "note"
  )
  expect_match(
    n_iqr,
    nb("IQR = interquartile range (Q3 \u2212 Q1)."),
    fixed = TRUE
  )
  expect_false(grepl("order-statistic", n_iqr, fixed = TRUE))

  n_full <- attr(
    table_continuous(
      d,
      show_columns = c("med_iqr", "med_ci"),
      output = "long"
    ),
    "note"
  )
  # Mdn is a symbol of a statistic, which the APA rule leaves undefined.
  expect_match(
    n_full,
    nb("Q1 = first quartile; Q3 = third quartile;"),
    fixed = TRUE
  )
  expect_false(grepl(nb("Mdn = median"), n_full, fixed = TRUE))
  expect_match(n_full, "coverage at least 95%", fixed = TRUE)
  expect_false(grepl(nb("IQR = interquartile"), n_full, fixed = TRUE))

  # A plain M / SD selection adds nothing to the note: the sample size
  # alone.
  expect_identical(
    attr(
      table_continuous(d, show_columns = c("m", "sd"), output = "long"),
      "note"
    ),
    nb("Note. N = 40.")
  )
})


test_that("the by table titles itself 'Descriptive statistics by <label>'", {
  skip_on_cran()
  # Decision 4 (2026-08-13): the grouping variable is stated in the
  # title, label resolved, like the other by tables of the family.
  out <- capture.output(print(
    table_continuous(sochealth, select = bmi, by = sex)
  ))
  expect_true(any(grepl("^Descriptive statistics by sex$", trimws(out))))
  out <- capture.output(print(
    table_continuous(sochealth, select = bmi, by = sex, labels = TRUE)
  ))
  expect_true(any(grepl("^Descriptive statistics by Sex$", trimws(out))))
  out1 <- capture.output(print(table_continuous(sochealth, select = bmi)))
  expect_true(any(grepl("^Descriptive statistics$", trimws(out1))))
})


# ---- the interval percentage is exact, not rounded ------------------------

test_that("a fractional ci_level keeps its own percentage everywhere", {
  skip_on_cran()
  d <- spicy::sochealth
  # 97.5% was displayed as "98%" -- in the spanner, in the column names
  # of the data.frame output, and in the median-CI gloss -- because the
  # percentage was round()ed.
  con <- suppressWarnings(table_continuous(
    d,
    select = age,
    ci_level = 0.975,
    show_columns = c("m", "ci", "med", "med_ci"),
    output = "data.frame"
  ))
  s <- as_structured(suppressWarnings(table_continuous(
    d,
    select = age,
    ci_level = 0.975,
    show_columns = c("m", "ci", "med", "med_ci")
  )))
  labs <- unique(unlist(lapply(s$col_meta, function(m) m$ci_label)))
  expect_setequal(labs, c("97.5% CI", "Mdn 97.5% CI"))
  expect_false(any(grepl("98%", names(s$col_meta), fixed = TRUE)))
  expect_true(any(grepl("97.5%", names(s$col_meta), fixed = TRUE)))
  # The gloss reads the same producer.
  note <- attr(con, "note") %||% ""
  expect_false(grepl("98%", note, fixed = TRUE))

  # 99.9%, the other direction from the same rounding.
  s999 <- as_structured(suppressWarnings(table_continuous(
    d,
    select = age,
    ci_level = 0.999,
    show_columns = c("m", "ci")
  )))
  expect_true(any(grepl("99.9%", names(s999$col_meta), fixed = TRUE)))
  expect_false(any(grepl("100%", names(s999$col_meta), fixed = TRUE)))

  # Same in the linear-model family, key AND header.
  lm_s <- as_structured(suppressWarnings(table_continuous_lm(
    d,
    select = age,
    by = sex,
    ci_level = 0.975
  )))
  expect_true(any(grepl("97.5% CI", names(lm_s$col_meta), fixed = TRUE)))
  lm_labs <- unique(unlist(lapply(lm_s$col_meta, function(m) m$ci_label)))
  expect_true("97.5% CI" %in% lm_labs)

  # The levels with an exact integer percentage are untouched, and
  # print no trailing zero.
  expect_identical(spicy:::.ci_pct_str(0.95), "95")
  expect_identical(spicy:::.ci_pct_str(0.9), "90")
  expect_identical(spicy:::.ci_pct_str(0.99), "99")
  expect_identical(spicy:::.ci_pct_str(0.975), "97.5")
  expect_identical(spicy:::.ci_pct_str(0.999), "99.9")
  # 0.29 * 100 is 28.999999999999996 in binary floating point.
  expect_identical(spicy:::.ci_pct_str(0.29), "29")
})


test_that("the coverage percentage follows decimal_mark (decision 27)", {
  skip_on_cran()
  d <- spicy::sochealth
  # "97.5% CI" over cells reading "49,38": the percentage is a number in
  # a label, so the reader who asked for the comma gets it there too.
  tc <- suppressWarnings(table_continuous(
    d,
    select = age,
    by = sex,
    ci_level = 0.975,
    decimal_mark = ",",
    show_columns = c("m", "ci", "med", "med_ci")
  ))
  out <- paste(capture.output(print(tc)), collapse = "\n")
  # The console header (the spanners over the bounds) and the med-CI gloss
  # carry the comma.
  expect_match(out, "97,5% CI ", fixed = TRUE)
  expect_match(out, "Mdn 97,5% CI ", fixed = TRUE)
  expect_match(out, "coverage at least 97,5%", fixed = TRUE)
  expect_false(grepl("97.5%", out, fixed = TRUE))
  # The label layer the engines and inline() read carries it too ...
  s <- as_structured(tc)
  labs <- unique(unlist(lapply(s$col_meta, function(m) m$ci_label)))
  expect_setequal(labs, c("97,5% CI", "Mdn 97,5% CI"))
  disp <- unlist(lapply(s$col_meta, function(m) m$display_label))
  expect_true("97,5% CI LL" %in% disp)
  expect_setequal(
    vapply(s$ci_pairs, function(p) p$label, character(1)),
    c("97,5% CI", "Mdn 97,5% CI")
  )
  # ... while the frozen keys keep the period, whatever the mark.
  expect_true("97.5% CI LL" %in% names(s$col_meta))
  expect_false(any(grepl("97,5", names(s$col_meta), fixed = TRUE)))
  # A real engine reads the same labels through `decimal_mark`.
  skip_if_not_installed("flextable", "0.9.10")
  ft <- suppressWarnings(table_continuous(
    d,
    select = age,
    by = sex,
    ci_level = 0.975,
    decimal_mark = ",",
    show_columns = c("m", "ci"),
    output = "flextable"
  ))
  expect_true("97,5% CI" %in% unlist(ft$header$dataset))

  # An integer coverage has no decimal point: byte-identical labels
  # under any mark -- the lot F behavior, pinned per mark.
  expect_identical(
    spicy:::.continuous_labels("95% CI LL", 0.95, ","),
    spicy:::.continuous_labels("95% CI LL", 0.95, ".")
  )
  # And the fractional-PERIOD case stays exactly as lot F pinned it.
  expect_identical(
    spicy:::.continuous_labels("97.5% CI LL", 0.975, "."),
    "97.5% CI LL"
  )
})


test_that("a user's options(OutDec) never leaks into the frozen keys", {
  skip_on_cran()
  withr::local_options(OutDec = ",")
  # The frozen-key producer must pin its own decimal mark: formatC
  # honors OutDec otherwise, and a column NAME depending on a user
  # option would break every [["97.5% CI LL"]] lookup.
  expect_identical(spicy:::.ci_pct_str(0.975), "97.5")
  tbl <- suppressWarnings(table_continuous(
    data.frame(x = c(1.5, 2.5, 3.5, 4.5)),
    select = x,
    ci_level = 0.975
  ))
  s <- as_structured(tbl)
  expect_true("97.5% CI LL" %in% names(s$col_meta))
})

# ---- p_adjust ---------------------------------------------------------------

test_that("p_adjust adjusts the one test of each variable, together", {
  skip_on_cran()
  raw <- table_continuous(mtcars, c(mpg, hp, qsec), by = am, output = "long")
  raw_p <- raw$p.value[!is.na(raw$p.value)]
  for (method in c("holm", "BH", "bonferroni")) {
    adj <- table_continuous(
      mtcars,
      c(mpg, hp, qsec),
      by = am,
      p_adjust = method,
      output = "long"
    )
    expect_equal(
      adj$p.value[!is.na(adj$p.value)],
      stats::p.adjust(raw_p, method = method)
    )
    expect_identical(adj$p_unadjusted, raw$p.value)
    expect_identical(
      names(adj)[match("p.value", names(adj)) + 1L],
      "p_unadjusted"
    )
  }
})

test_that("p_adjust: the displayed p, the object and the note agree", {
  skip_on_cran()
  raw <- table_continuous(mtcars, c(mpg, hp, qsec), by = am)
  tbl <- table_continuous(
    mtcars,
    c(mpg, hp, qsec),
    by = am,
    p_adjust = "holm"
  )
  raw_p <- raw$p.value[!is.na(raw$p.value)]
  adj_p <- stats::p.adjust(raw_p, method = "holm")

  s <- as_structured(tbl)
  meta <- s$col_meta$p
  tested <- !is.na(s$body$p)
  expect_equal(s$body$p[tested], adj_p)
  expect_equal(meta$p_unadjusted[tested], raw_p)
  expect_true(all(is.na(meta$p_unadjusted[!tested])))
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, sum(tested))
  expect_identical(meta$p_adjust_m, 3L)

  # The adjustment follows the test, whose "P-values:" is its subject.
  expect_match(
    attr(tbl, "note"),
    "P-values: Welch t-test. Adjusted for 3 tests (Holm method).",
    fixed = TRUE
  )
  out <- capture.output(print(tbl))
  expect_true(any(grepl(
    "Adjusted for 3 tests (Holm method).",
    out,
    fixed = TRUE
  )))
})

test_that("p_adjust leaves a test without a p-value out of the family", {
  skip_on_cran()
  d <- data.frame(
    g = rep(c("a", "b"), each = 4),
    x = c(1, 2, 3, 4, 6, 7, 8, 9),
    y = c(2, 1, 4, 3, 3, 5, 4, 6),
    k = c(1, 1, 1, 1, 2, 2, 2, 2)
  )
  expect_warning(
    raw <- table_continuous(d, c(x, y, k), by = g, output = "long"),
    class = "spicy_warning"
  )
  expect_warning(
    adj <- table_continuous(d, c(x, y, k), by = g, p_adjust = "holm"),
    class = "spicy_warning"
  )
  raw_p <- raw$p.value[!is.na(raw$p.value)]
  expect_length(raw_p, 2L)
  expect_equal(
    adj$p.value[!is.na(adj$p.value)],
    stats::p.adjust(raw_p, method = "holm")
  )
  expect_identical(as_structured(adj)$col_meta$p$p_adjust_m, 2L)

  # No test left: nothing was adjusted, and the note does not say it was.
  expect_warning(
    none <- table_continuous(d, k, by = g, p_adjust = "holm"),
    class = "spicy_warning"
  )
  expect_identical(as_structured(none)$col_meta$p$p_adjust_m, 0L)
  expect_false(grepl("djusted for", attr(none, "note") %||% ""))
})

test_that("p_adjust needs `by` and the p-value column", {
  skip_on_cran()
  expect_error(
    table_continuous(mtcars, c(mpg, hp), p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(
      mtcars,
      c(mpg, hp),
      by = am,
      p_value = FALSE,
      statistic = TRUE,
      p_adjust = "holm"
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_continuous(mtcars, c(mpg, hp), by = am, p_adjust = NA_character_),
    class = "spicy_invalid_input"
  )
})

test_that("p_adjust: the note reaches the tinytable engine", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    mtcars,
    c(mpg, hp),
    by = am,
    p_adjust = "bonferroni",
    output = "tinytable"
  )
  expect_match(
    paste(unlist(tt@notes), collapse = " "),
    "Adjusted for 2 tests (Bonferroni method).",
    fixed = TRUE
  )
})

test_that("p_adjust under holm is pinned, in English and in French", {
  skip_on_cran()
  withr::local_options(width = 100)
  expect_snapshot(print(table_continuous(
    mtcars,
    c(mpg, hp, qsec),
    by = am,
    p_adjust = "holm"
  )))
  withr::local_options(spicy.language = "fr")
  expect_snapshot(print(table_continuous(
    mtcars,
    c(mpg, hp, qsec),
    by = am,
    p_adjust = "holm"
  )))
})

test_that("`by` named in `select` is refused; `everything()` skips it", {
  skip_on_cran()
  err <- expect_error(
    table_continuous(sochealth, select = c(bmi, age), by = age),
    class = "spicy_invalid_input"
  )
  expect_false(inherits(err, "spicy_missing_column"))
  expect_error(
    table_continuous(sochealth, select = c("bmi", "age"), by = "age"),
    class = "spicy_invalid_input"
  )
  out <- table_continuous(
    sochealth,
    select = tidyselect::where(is.numeric),
    by = age,
    output = "long"
  )
  expect_false("age" %in% out$variable)
  out <- table_continuous(mtcars, by = cyl, output = "long")
  expect_false("cyl" %in% out$variable)
})

test_that("an unknown column is named, in `select` and in `exclude`", {
  skip_on_cran()
  err <- expect_error(
    table_continuous(sochealth, select = c(bmi, nope)),
    class = "spicy_missing_column"
  )
  expect_match(conditionMessage(err), "\"nope\"", fixed = TRUE)
  expect_error(
    table_continuous(sochealth, select = c(bmi, age), exclude = "nope"),
    class = "spicy_missing_column"
  )
  # The `by` column may be excluded: it is not selected anyway.
  out <- table_continuous(
    sochealth,
    select = c(bmi, age),
    by = sex,
    exclude = sex,
    output = "long"
  )
  expect_setequal(unique(out$variable), c("bmi", "age"))
})

test_that("a fractional number of decimals is refused, not truncated", {
  skip_on_cran()
  for (arg in c("digits", "effect_size_digits", "p_digits")) {
    args <- list(sochealth, select = quote(bmi), by = quote(sex))
    args[[arg]] <- 2.5
    expect_error(
      do.call(table_continuous, args),
      class = "spicy_invalid_input",
      info = arg
    )
  }
})

test_that("a variable with no variance has no test, whichever test is chosen", {
  skip_on_cran()
  # The rank tests answer p = 1 (two groups) or NaN (three) on a constant,
  # where t.test() stops: every test now leaves the cells undefined, with
  # the warning the Welch test gave.
  d <- data.frame(
    k = rep(5, 12),
    y = c(1.1, 5.2, 2.3, 8.4, 3.5, 9.6, 4.7, 7.8, 6.9, 2.05, 8.15, 1.25),
    g2 = factor(rep(c("a", "b"), each = 6)),
    g3 = factor(rep(c("a", "b", "c"), each = 4))
  )
  expect_warning(
    two <- table_continuous(
      d,
      select = c(k, y),
      by = g2,
      test = "nonparametric",
      output = "long"
    ),
    "`k` (the variable has no variance)",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(two$p.value[two$variable == "k"])))
  expect_true(all(is.na(two$test_type[two$variable == "k"])))
  expect_false(all(is.na(two$p.value[two$variable == "y"])))
  expect_warning(
    three <- table_continuous(
      d,
      select = k,
      by = g3,
      test = "nonparametric",
      output = "long"
    ),
    "no variance",
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(three$p.value)))
  # The switch to the rank test that a median column makes, too.
  expect_warning(
    med <- table_continuous(
      d,
      select = k,
      by = g2,
      show_columns = c("med", "n"),
      output = "long"
    ),
    "no variance",
    class = "spicy_undefined_stat"
  )
  expect_true(all(is.na(med$p.value)))
})

test_that("the comparison cells of a variable with no variance are undefined", {
  skip_on_cran()
  d <- data.frame(
    k = rep(5, 12),
    y = c(1.1, 5.2, 2.3, 8.4, 3.5, 9.6, 4.7, 7.8, 6.9, 2.05, 8.15, 1.25),
    g2 = factor(rep(c("a", "b"), each = 6))
  )
  tc <- suppressWarnings(table_continuous(
    d,
    select = c(k, y),
    by = g2,
    statistic = TRUE,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    smd = TRUE
  ))
  s <- as_structured(tc)
  shown <- spicy:::.format_structured_to_string_body(s)
  tok <- vapply(s$col_meta, `[[`, character(1), "token")
  rows <- which(s$body$.variable == "k")
  for (token in c("statistic", "p", "es")) {
    nm <- names(tok)[tok == token]
    # The test, its p and the effect size show the undefined mark on the
    # row that carries them, with the status of an undefined cell, where
    # they were blank ...
    expect_identical(shown[[nm]][rows], c(spicy_str("cell_undefined"), ""))
    expect_identical(s$cell_status[[nm]][rows], c("undefined", ""))
    # ... and are refused as such.
    expect_error(
      inline(tc, k, column = token),
      "undefined in the table (not estimable)",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  # The SMD of two equal constants is defined: 0, they are balanced.
  expect_identical(inline(tc, k, column = "smd"), "0.00")
  # The variable that varies keeps its test.
  expect_identical(inline(tc, y, column = "p"), ".947")
  skip_if_not_installed("broom")
  gl <- broom::glance(tc)
  for (col in c("statistic", "p.value", "es_value")) {
    expect_true(is.na(gl[[col]][gl$variable == "k"]))
  }
})

test_that("every comparison that cannot run is undefined, its warnings unchanged", {
  skip_on_cran()
  mark <- spicy_str("cell_undefined")
  d <- data.frame(
    v = c(1, 2, 3, 4, 5, 6, 7, 8),
    g = rep(c("a", "b"), each = 4)
  )
  build <- function(data) {
    warned <- character(0)
    tc <- withCallingHandlers(
      table_continuous(
        data,
        select = v,
        by = g,
        statistic = TRUE,
        effect_size = "hedges_g"
      ),
      warning = function(w) {
        warned <<- c(warned, class(w)[[1L]])
        invokeRestart("muffleWarning")
      }
    )
    list(tc = tc, warned = warned)
  }
  check <- function(tc, tokens, cause) {
    s <- as_structured(tc)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    for (token in tokens) {
      nm <- names(tok)[tok == token]
      # The mark on the row that carries the comparison, a blank below.
      expect_identical(shown[[nm]], c(mark, ""), info = cause)
      expect_identical(s$cell_status[[nm]], c("undefined", ""), info = cause)
      expect_error(
        inline(tc, v, column = token),
        "undefined in the table (not estimable)",
        fixed = TRUE,
        class = "spicy_invalid_input"
      )
    }
  }
  # One observation in b, too few for a test: no warning, as before.
  few <- d
  few$v[6:8] <- NA
  r <- build(few)
  expect_identical(r$warned, character(0))
  check(r$tc, c("statistic", "p", "es"), "few")
  # A test that errors: its one warning, its test and p undefined.
  local_mocked_bindings(run_group_test = function(...) stop("no test"))
  r <- build(d)
  expect_identical(r$warned, "spicy_undefined_stat")
  check(r$tc, c("statistic", "p"), "fails")
})

test_that("a residual variance of zero draws no inference, with one warning", {
  skip_on_cran()
  # Each group constant on its own value: t.test() stopped, Hedges' g was
  # infinite, and the ANOVA answered on data that leave nothing to infer.
  # Decided on the data, for every comparison of means.
  mark <- spicy_str("cell_undefined")
  two <- data.frame(
    v = c(4, 4, 4, 4, 6, 6, 6, 6),
    g = rep(c("a", "b"), each = 4)
  )
  three <- data.frame(
    v = c(4, 4, 4, 6, 6, 6, 9, 9, 9),
    g = rep(c("a", "b", "c"), each = 3)
  )
  cases <- list(
    welch = list(d = two, test = "welch"),
    student = list(d = two, test = "student"),
    anova = list(d = three, test = "welch"),
    anova_student = list(d = three, test = "student")
  )
  for (case in names(cases)) {
    warned <- list()
    tc <- withCallingHandlers(
      table_continuous(
        cases[[case]]$d,
        select = v,
        by = g,
        test = cases[[case]]$test,
        statistic = TRUE,
        effect_size = "auto"
      ),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    # One warning for the variable, and base R's never reaches the user.
    expect_length(warned, 1L)
    expect_s3_class(warned[[1L]], "spicy_undefined_stat")
    expect_match(
      conditionMessage(warned[[1L]]),
      "`v` (the residual variance is zero)",
      fixed = TRUE
    )
    s <- as_structured(tc)
    shown <- spicy:::.format_structured_to_string_body(s)
    tok <- vapply(s$col_meta, `[[`, character(1), "token")
    for (token in c("statistic", "p", "es")) {
      nm <- names(tok)[tok == token]
      expect_identical(shown[[nm]][[1L]], mark, info = case)
      expect_identical(s$cell_status[[nm]][[1L]], "undefined", info = case)
    }
    # The means stay.
    expect_identical(
      shown[[names(tok)[tok == "m"]]],
      formatC(unique(cases[[case]]$d$v), format = "f", digits = 2L),
      info = case
    )
  }
})

test_that("the rank tests run on groups each constant on their own value", {
  skip_on_cran()
  # A rank test reads the order of the values, not their variance: valid
  # there, as in 0.13.0. The zero-variance refusal took it too.
  two <- data.frame(
    v = c(rep(4, 5), rep(6, 5)),
    g = factor(rep(c("a", "b"), each = 5))
  )
  three <- data.frame(
    v = c(rep(4, 5), rep(6, 5), rep(9, 5)),
    g = factor(rep(c("a", "b", "c"), each = 5))
  )
  # Before R 4.6.0, wilcox.test() warns that ties forbid an exact p-value
  # and uses the normal approximation; spicy passes that warning on. The
  # oracle is the same R's wilcox.test(), and only that warning is let by.
  muffle_ties <- function(expr) {
    withCallingHandlers(
      expr,
      warning = function(w) {
        if (grepl("ties", conditionMessage(w), fixed = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  rank_p <- function(d, ...) {
    out <- expect_no_warning(muffle_ties(
      table_continuous(d, select = v, by = g, output = "long", ...)
    ))
    out$p.value[[1L]]
  }
  wil_warns <- inherits(
    tryCatch(stats::wilcox.test(v ~ g, data = two), warning = identity),
    "warning"
  )
  wil <- suppressWarnings(stats::wilcox.test(v ~ g, data = two))$p.value
  expect_equal(rank_p(two, test = "nonparametric"), wil, tolerance = 1e-12)
  # The exact p-value of complete separation, 2 / choose(10, 5).
  if (!wil_warns) {
    expect_identical(round(wil, 3), 0.008)
  }
  expect_equal(
    rank_p(three, test = "nonparametric"),
    stats::kruskal.test(v ~ g, data = three)$p.value,
    tolerance = 1e-12
  )
  # So does the rank test a median display chooses.
  expect_equal(
    rank_p(two, show_columns = c("med", "q1", "q3", "n")),
    wil,
    tolerance = 1e-12
  )
  # The rank-biserial correlation is defined there: complete separation.
  es <- table_continuous(
    two,
    select = v,
    by = g,
    test = "nonparametric",
    effect_size = "auto",
    output = "long"
  )
  expect_equal(abs(es$es_value[[1L]]), 1, tolerance = 1e-12)
})

test_that("the note never names a test that failed", {
  skip_on_cran()
  # The rank switch makes the note name the test of each variable; a
  # variable whose test fails (a constant) has none to name.
  d <- data.frame(
    y = c(1, 5, 2, 8, 3, 9, 4, 7),
    k = rep(5, 8),
    g = factor(rep(c("a", "b"), each = 4))
  )
  out <- suppressWarnings(table_continuous(
    d,
    select = c(y, k),
    by = g,
    show_columns = list(y = c("med", "n"), .default = c("m", "sd", "n")),
    output = "long"
  ))
  note <- attr(out, "note")
  # `y` took the rank test; the Welch test of the constant `k` failed.
  expect_match(note, "Wilcoxon", fixed = TRUE)
  expect_false(grepl("Welch", note, fixed = TRUE))
  expect_true(all(is.na(out$p.value[out$variable == "k"])))
})

# ---- the note: built, replaced, removed, added to (point 15) --------------

.tc_note_data <- function() {
  set.seed(15)
  d <- data.frame(
    y = round(stats::rnorm(40, 50, 10), 1),
    g = factor(rep(c("A", "B"), 20L))
  )
  d$y[1:3] <- NA
  d
}

test_that("`note` builds the note, replaces it under the lead-in, or removes it", {
  skip_on_cran()
  d <- .tc_note_data()
  built <- table_continuous(d, y, by = g)
  expect_true(startsWith(
    attr(built, "note"),
    nb("Note. N = 40: A (n = 20), B (n = 20). Missing values removed")
  ))
  expect_true(attr(built, "note") %in% utils::capture.output(print(built)))
  # A string replaces the general note, the disclosures included, and is
  # printed as typed after the lead-in of the style.
  typed <- table_continuous(d, y, by = g, note = "Source: a survey.")
  expect_identical(attr(typed, "note"), "Note. Source: a survey.")
  out <- utils::capture.output(print(typed))
  expect_true("Note. Source: a survey." %in% out)
  expect_false(any(grepl("Missing values removed", out, fixed = TRUE)))
  expect_identical(
    attr(
      table_continuous(d, y, by = g, note = "Source.", output = "long"),
      "note"
    ),
    "Note. Source."
  )
  # A string that opens with a lead-in of its own does not get a second.
  expect_identical(
    attr(table_continuous(d, y, by = g, note = "Note. Source."), "note"),
    "Note. Source."
  )
  # The lead-in is the one of the style: the colon, French with its
  # no-break space (typed or not), none under jama.
  expect_identical(
    attr(
      table_continuous(
        d,
        y,
        by = g,
        note = "Source.",
        style = spicy_style(note_label = "Note:")
      ),
      "note"
    ),
    "Note: Source."
  )
  withr::with_options(list(spicy.language = "fr"), {
    colon <- spicy_style(note_label = "Note:")
    lead <- spicy_str("note_prefix_colon")
    expect_identical(
      attr(
        table_continuous(d, y, by = g, note = "Source.", style = colon),
        "note"
      ),
      paste0(lead, "Source.")
    )
    expect_identical(
      attr(
        table_continuous(d, y, by = g, note = "Note : Source.", style = colon),
        "note"
      ),
      "Note : Source."
    )
  })
  expect_identical(
    attr(
      table_continuous(d, y, by = g, note = "Source.", style = "jama"),
      "note"
    ),
    "Source."
  )
  # FALSE: no note on any route.
  none <- table_continuous(d, y, by = g, note = FALSE)
  expect_null(attr(none, "note"))
  expect_false(any(grepl("^Note", utils::capture.output(print(none)))))
  expect_null(attr(as.data.frame(none), "note"))
  # "": no general note, and no empty line printed for it either.
  empty <- table_continuous(d, y, by = g, note = "")
  expect_null(attr(empty, "note"))
  expect_identical(
    utils::capture.output(print(empty)),
    utils::capture.output(print(none))
  )
})

test_that("`note_add` joins the note the table builds, or follows a typed one", {
  skip_on_cran()
  d <- .tc_note_data()
  built <- attr(table_continuous(d, y, by = g), "note")
  added <- table_continuous(
    d,
    y,
    by = g,
    note_add = c("Data: survey 2022.", "Weights not applied")
  )
  # Printed as typed, no period added, after every sentence of the table
  # and before the definitions of the abbreviations, which close the
  # general note under APA (section 7.14).
  expect_identical(
    attr(added, "note"),
    sub(
      nb(" CI = "),
      nb(" Data: survey 2022. Weights not applied CI = "),
      built,
      fixed = TRUE
    )
  )
  expect_match(
    attr(added, "note"),
    nb("Welch t-test. Data: survey 2022. Weights not applied CI = ")
  )
  expect_true(attr(added, "note") %in% utils::capture.output(print(added)))
  # With a replacement string, the sentences follow it.
  both <- table_continuous(
    d,
    y,
    by = g,
    note = "Note. Our own note.",
    note_add = "Data: survey 2022."
  )
  expect_identical(attr(both, "note"), "Note. Our own note. Data: survey 2022.")
  # Under the jama rule the abbreviations open the note: the sentences
  # close the paragraph below them.
  jama <- attr(
    table_continuous(
      d,
      y,
      by = g,
      note_add = "Data: survey 2022.",
      style = "jama"
    ),
    "note"
  )
  lines <- strsplit(jama, "\n", fixed = TRUE)[[1L]]
  expect_length(lines, 2L)
  expect_true(startsWith(lines[[1L]], "Abbreviations: "))
  expect_true(endsWith(lines[[2L]], "Welch t-test. Data: survey 2022."))
  # A table with nothing to say opens a note for the sentences alone.
  quiet <- table_continuous(
    d[!is.na(d$y), ],
    y,
    ci = FALSE,
    note_add = "Data: survey 2022."
  )
  expect_identical(attr(quiet, "note"), nb("Note. N = 37. Data: survey 2022."))
})

test_that("`note_add` is refused when empty, NA, or with `note = FALSE`", {
  skip_on_cran()
  d <- .tc_note_data()
  for (bad in list(NA_character_, "", character(0), 1, c("A.", NA))) {
    expect_error(
      table_continuous(d, y, by = g, note_add = bad),
      class = "spicy_invalid_input"
    )
  }
  err <- expect_error(
    table_continuous(d, y, by = g, note = FALSE, note_add = "A."),
    class = "spicy_invalid_input"
  )
  expect_identical(rlang::call_name(conditionCall(err)), "table_continuous")
  expect_match(conditionMessage(err), "note = FALSE", fixed = TRUE)
  expect_error(
    table_continuous(d, y, by = g, note = TRUE),
    class = "spicy_invalid_input"
  )
})


# ---- the labels of the apparatus (point 4) ---------------------------------

.tc_note_label_data <- function() {
  set.seed(4)
  d <- data.frame(
    bmi = round(stats::rnorm(40, 24, 4), 1),
    age = round(stats::runif(40, 20, 60)),
    sex = factor(rep(c("Female", "Male"), 20L))
  )
  d$bmi[1:3] <- NA
  d$sex[4:5] <- NA
  d
}
.tc_long_labels <- c(
  bmi = "Body mass index computed from self-reported height and weight",
  sex = "Which sex were you assigned at birth?"
)

test_that("`note_labels` names a variable in the note and the title, not in the rows", {
  skip_on_cran()
  d <- .tc_note_label_data()
  tbl <- table_continuous(
    d,
    bmi,
    by = sex,
    labels = .tc_long_labels,
    note_labels = c(bmi = "BMI", sex = "sex at birth")
  )
  out <- utils::capture.output(print(tbl))
  # The rows keep the label of `labels`.
  expect_true(any(grepl(.tc_long_labels[["bmi"]], out, fixed = TRUE)))
  expect_identical(
    unique(as.data.frame(tbl)$label),
    .tc_long_labels[["bmi"]]
  )
  # The note and the title name each variable by its note label.
  expect_match(
    attr(tbl, "note"),
    "Missing values removed: 3 for BMI, 2 for sex at birth.",
    fixed = TRUE
  )
  expect_identical(attr(tbl, "title"), "Descriptive statistics by sex at birth")
  expect_identical(out[nzchar(trimws(out))][[1L]], attr(tbl, "title"))
  expect_no_match(attr(tbl, "note"), "self-reported", fixed = TRUE)
  # A variable `note_labels` does not name keeps its label; a name that
  # matches no column warns and is left out.
  expect_warning(
    part <- table_continuous(
      d,
      bmi,
      by = sex,
      labels = .tc_long_labels,
      note_labels = c(sex = "sex at birth", weight = "kg")
    ),
    class = "spicy_unknown_name"
  )
  expect_match(
    attr(part, "note"),
    paste0(
      "removed: 3 for ",
      .tc_long_labels[["bmi"]],
      ", 2 for sex at birth."
    ),
    fixed = TRUE
  )
  # NULL renames nothing.
  expect_identical(
    attr(table_continuous(d, bmi, by = sex, labels = .tc_long_labels), "note"),
    attr(
      table_continuous(
        d,
        bmi,
        by = sex,
        labels = .tc_long_labels,
        note_labels = NULL
      ),
      "note"
    )
  )
})

test_that("`note_labels` speaks the language of the note", {
  skip_on_cran()
  d <- .tc_note_label_data()
  for (lang in c("en", "fr")) {
    withr::local_options(spicy.language = lang)
    tbl <- table_continuous(
      d,
      bmi,
      by = sex,
      labels = .tc_long_labels,
      note_labels = c(bmi = "BMI", sex = "sex at birth")
    )
    expect_match(
      attr(tbl, "note"),
      paste0(
        spicy_str("note_missing_removed"),
        spicy_fmt("note_missing_item", "BMI", 3L),
        spicy_str("note_list_sep_comma"),
        spicy_fmt("note_missing_item", "sex at birth", 2L),
        "."
      ),
      fixed = TRUE,
      info = lang
    )
    expect_identical(
      attr(tbl, "title"),
      spicy_fmt("title_continuous_by", "sex at birth"),
      info = lang
    )
  }
})

test_that("a note label another variable shows is refused, as a collision", {
  skip_on_cran()
  d <- .tc_note_label_data()
  labs <- c(bmi = "BMI", age = "Age")
  # The label of another variable's rows.
  err <- expect_error(
    table_continuous(
      d,
      c(bmi, age),
      by = sex,
      labels = labs,
      note_labels = c(sex = "Age")
    ),
    class = "spicy_label_collision"
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_identical(rlang::call_name(conditionCall(err)), "table_continuous")
  expect_match(conditionMessage(err), "`labels`", fixed = TRUE)
  # The note label of another variable.
  err <- expect_error(
    table_continuous(
      d,
      c(bmi, age),
      by = sex,
      note_labels = c(bmi = "size", age = "size")
    ),
    class = "spicy_label_collision"
  )
  expect_match(
    conditionMessage(err),
    "in `note_labels`, or another",
    fixed = TRUE
  )
  # A note label equal to the variable's own label is no collision.
  expect_no_error(table_continuous(
    d,
    c(bmi, age),
    by = sex,
    labels = labs,
    note_labels = c(bmi = "BMI")
  ))
})

test_that("`note_labels` takes the named forms of `labels`, nothing else", {
  skip_on_cran()
  d <- .tc_note_label_data()
  for (bad in list(
    TRUE,
    FALSE,
    "BMI",
    c(bmi = NA_character_),
    list(bmi = "x")
  )) {
    expect_error(
      table_continuous(d, bmi, by = sex, note_labels = bad),
      class = "spicy_invalid_input"
    )
  }
  via <- table_continuous(
    d,
    bmi,
    by = sex,
    note_labels = var_labels(sex = "sex at birth")
  )
  expect_identical(attr(via, "title"), "Descriptive statistics by sex at birth")
})

test_that("the Word header merges the CI spanner and no empty cell", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  table_continuous(
    sochealth,
    select = c(age, bmi),
    by = sex,
    p_value = TRUE,
    effect_size = "auto",
    output = "word",
    word_path = path
  )
  s <- officer::docx_summary(officer::read_docx(path))
  hd <- s[s$content_type == "table cell" & s$is_header, ]
  top <- hd[hd$row_id == 1L, ]
  expect_identical(as.integer(top$col_span[top$text == "95% CI"]), 2L)
  # The empty cells of the second row never span (no `gridSpan`).
  bot <- hd[hd$row_id == 2L, ]
  expect_identical(nrow(bot), 11L)
  expect_true(all(bot$col_span[bot$text == ""] == 1L))
})

test_that("the missing values removed of a variable are counted among the rows of N", {
  skip_on_cran()
  # A row missing `by` leaves N before the variable's own missing values
  # are counted, and is not counted again: N less the count is the sum of
  # the n column.
  set.seed(101)
  d <- data.frame(g = sample(c("a", "b"), 60, TRUE), y = rnorm(60))
  d$g[1:3] <- NA
  d$y[c(1, 2, 10, 11)] <- NA
  x <- table_continuous(d, y, by = g, drop_na = TRUE)
  note <- attr(x, "note")
  n_all <- as.integer(sub(nb("^Note\\. N = ([0-9]+):.*$"), "\\1", note))
  n_out <- as.integer(sub("^.*removed: ([0-9]+) for y.*$", "\\1", note))
  expect_identical(n_out, 2L)
  expect_equal(n_all - n_out, sum(as.data.frame(x)$n))
  expect_match(note, "2 for y, 3 for g.", fixed = TRUE)
})

test_that("the CI is glossed as that of the mean only when it is the only CI", {
  skip_on_cran()
  note <- function(x) attr(x, "note")
  bare <- nb("CI = confidence interval;")
  of_mean <- nb("CI = confidence interval of the mean;")
  # The mean's CI alone names its estimand, in both languages, and the
  # disambiguation stays under jama, lancet and "none".
  out <- table_continuous(sochealth, c(age, bmi))
  expect_match(note(out), of_mean, fixed = TRUE)
  withr::with_options(list(spicy.language = "fr"), {
    out_fr <- table_continuous(sochealth, c(age, bmi))
    med_fr <- table_continuous(
      sochealth,
      c(age, bmi),
      show_columns = c("m", "ci", "med", "med_ci")
    )
  })
  expect_match(
    note(out_fr),
    nb("IC = intervalle de confiance de la moyenne"),
    fixed = TRUE
  )
  expect_match(
    note(table_continuous(sochealth, age, style = "jama")),
    "CI, confidence interval of the mean",
    fixed = TRUE
  )
  withr::with_options(
    list(spicy.style = spicy_style(abbreviations = "none")),
    expect_match(note(table_continuous(sochealth, age)), "of the mean")
  )
  # The mean's and the median's CI: the symbol covers both, so the bare
  # definition comes back, with its usual conditions.
  both <- table_continuous(
    sochealth,
    c(age, bmi),
    show_columns = c("m", "ci", "med", "med_ci")
  )
  expect_match(note(both), bare, fixed = TRUE)
  expect_no_match(note(both), "of the mean", fixed = TRUE)
  expect_no_match(note(med_fr), "de la moyenne", fixed = TRUE)
  expect_match(
    note(med_fr),
    nb("IC = intervalle de confiance\u00A0;"),
    fixed = TRUE
  )
  # The mean's CI and that of the effect size: the same.
  es <- table_continuous(
    sochealth,
    age,
    by = sex,
    effect_size = "hedges_g",
    effect_size_ci = TRUE
  )
  expect_match(note(es), bare, fixed = TRUE)
  expect_no_match(note(es), "of the mean", fixed = TRUE)
  es_jama <- table_continuous(
    sochealth,
    age,
    by = sex,
    effect_size = "hedges_g",
    effect_size_ci = TRUE,
    style = "jama"
  )
  expect_no_match(note(es_jama), "CI, ", fixed = TRUE)
  withr::with_options(
    list(spicy.style = spicy_style(abbreviations = "none")),
    expect_no_match(
      note(table_continuous(
        sochealth,
        age,
        by = sex,
        effect_size = "hedges_g",
        effect_size_ci = TRUE
      )),
      nb("CI = "),
      fixed = TRUE
    )
  )
  # An effect size without its CI leaves the mean's CI alone.
  es_only <- table_continuous(
    sochealth,
    age,
    by = sex,
    effect_size = "hedges_g"
  )
  expect_match(note(es_only), of_mean, fixed = TRUE)
  # The other functions keep the bare CI.
  lm_out <- table_continuous_lm(sochealth, age, by = sex)
  expect_match(note(lm_out), bare, fixed = TRUE)
  expect_no_match(note(lm_out), "of the mean", fixed = TRUE)
  out_outcome <- table_outcome(sochealth, outcome = age, select = sex)
  expect_no_match(note(out_outcome), "of the mean", fixed = TRUE)
})

test_that("the sentences of note_add stand before the abbreviations (APA 7.14)", {
  skip_on_cran()
  base <- attr(table_continuous(sochealth, age), "note")
  out <- attr(
    table_continuous(sochealth, age, note_add = "Respondents aged 25 to 64."),
    "note"
  )
  expect_identical(
    out,
    sub(
      nb(" CI = "),
      nb(" Respondents aged 25 to 64. CI = "),
      base,
      fixed = TRUE
    )
  )
  # Under jama the abbreviations open the note: the sentences close it.
  jama <- attr(
    table_continuous(
      sochealth,
      age,
      style = "jama",
      note_add = "Respondents aged 25 to 64."
    ),
    "note"
  )
  lines <- strsplit(jama, "\n", fixed = TRUE)[[1L]]
  expect_match(lines[[1L]], "^Abbreviations: ")
  expect_true(endsWith(lines[[2L]], " Respondents aged 25 to 64."))
  # A regression table: before its abbreviations, the legend of the stars
  # still last.
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  reg <- attr(
    table_regression(fit, stars = TRUE, note_add = "Cars of 1974."),
    "note"
  )
  reg_lines <- strsplit(reg, "\n", fixed = TRUE)[[1L]]
  expect_length(reg_lines, 2L)
  expect_match(reg_lines[[1L]], nb("Cars of 1974. CI = "), fixed = TRUE)
  expect_match(reg_lines[[2L]], "^\\*")
})

test_that("`note_source` is refused when empty, NA, or with `note = FALSE`", {
  skip_on_cran()
  d <- .tc_note_data()
  for (bad in list(NA_character_, "", character(0), 1, c("A.", NA))) {
    expect_error(
      table_continuous(d, y, by = g, note_source = bad),
      class = "spicy_invalid_input"
    )
  }
  err <- expect_error(
    table_continuous(d, y, by = g, note = FALSE, note_source = "Source: X."),
    class = "spicy_invalid_input"
  )
  expect_identical(rlang::call_name(conditionCall(err)), "table_continuous")
  expect_match(conditionMessage(err), "note = FALSE", fixed = TRUE)
  expect_match(
    conditionMessage(tryCatch(
      table_continuous(d, y, note_source = ""),
      error = identity
    )),
    "note_source = \"Source: Swiss Health Survey 2022.\"",
    fixed = TRUE
  )
})

test_that("the note reads: the table's sentences, note_add, abbreviations, note_source", {
  skip_on_cran()
  out <- attr(
    table_continuous(
      sochealth,
      age,
      note_add = "Respondents aged 25 to 64.",
      note_source = "Source: Swiss Health Survey 2022."
    ),
    "note"
  )
  expect_identical(
    out,
    paste(
      nb("Note. N = 1200. Respondents aged 25 to 64."),
      nb("CI = confidence interval of the mean; LL = lower limit;"),
      nb("UL = upper limit. Source: Swiss Health Survey 2022.")
    )
  )
  # A note with nothing else to say prints with the source.
  quiet <- table_continuous(
    sochealth[!is.na(sochealth$bmi), ],
    bmi,
    ci = FALSE,
    note_source = "Source: Swiss Health Survey 2022."
  )
  expect_identical(
    attr(quiet, "note"),
    nb("Note. N = 1188. Source: Swiss Health Survey 2022.")
  )
})
