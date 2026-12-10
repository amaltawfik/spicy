# ci_layout = "inline" and se_layout = "inline": the statistics set in the
# cell of their estimate, "0.52 (0.11) [0.30, 0.74]", in every output.

fit_in <- function() lm(mpg ~ wt, data = mtcars)

# The text of a rich engine's cells, its figure spaces and minus signs as
# plain spaces and hyphens.
norm_cells <- function(z) {
  z <- unlist(lapply(z, as.character))
  z <- gsub("\u2007", " ", z, fixed = TRUE)
  gsub("\u2212", "-", z, fixed = TRUE)
}

test_that("the console sets the interval after the estimate", {
  skip_on_cran()
  x <- table_regression(fit_in(), ci_layout = "inline")
  out <- capture.output(print(x))
  expect_true(any(grepl("B [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("37.29 [33.45, 41.12]", out, fixed = TRUE)))
  expect_false("95% CI" %in% names(x))
})

test_that("the SE goes between parentheses, before the interval", {
  skip_on_cran()
  x <- table_regression(
    fit_in(),
    se_layout = "inline",
    ci_layout = "inline"
  )
  out <- capture.output(print(x))
  expect_true(any(grepl("B (SE) [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("37.29 (1.88) [33.45, 41.12]", out, fixed = TRUE)))
  y <- table_regression(fit_in(), se_layout = "inline")
  out_y <- capture.output(print(y))
  expect_true(any(grepl("B (SE)", out_y, fixed = TRUE)))
  expect_true(any(grepl("95% CI", out_y, fixed = TRUE)))
})

test_that("the typed view keeps its numbers and records the cell", {
  skip_on_cran()
  x <- table_regression(fit_in(), ci_layout = "inline", se_layout = "inline")
  s <- attr(x, "structured")
  g <- s$col_meta[["B"]]$in_cell
  expect_identical(g$se, "SE")
  expect_length(g$ci, 2L)
  expect_identical(g$label, "B (SE) [95% CI]")
  expect_true(all(c("B", "SE", g$ci) %in% names(s$body)))
  expect_true(is.numeric(s$body[["SE"]]))
  expect_identical(s$ci_pairs[[1L]]$layout, "inline")
  expect_identical(s$ci_pairs[[1L]]$anchor, "B")
})

test_that("the engine view prints one cell and drops the SE and the bounds", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(m, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  expect_length(v$ci_pairs, 0L)
  expect_false(any(c("SE", "95% CI: LL") %in% names(v$body)))
  expect_identical(v$col_meta[["B"]]$display_label, "B (SE) [95% CI]")
  cells <- v$col_meta[["B"]]$display_cells
  expect_true("33.99 (1.89) [30.12, 37.86]" %in% cells)
  # Padded, every cell has one width and the intervals open in one place.
  b <- spicy:::.format_structured_to_string_body(v)
  b <- spicy:::.pad_for_decimal_align(b, v)
  filled <- b[["B"]][nzchar(b[["B"]])]
  expect_gt(length(filled), 0L)
  expect_length(unique(nchar(filled)), 1L)
  coef <- v$body$.row_role %in% c("coef", "level")
  open <- regexpr("[", b[["B"]][coef], fixed = TRUE)
  expect_length(unique(open), 1L)
})

test_that("each rich engine prints the cell under its header", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  cell <- "37.29 [33.45, 41.12]"
  tt <- table_regression(fit_in(), ci_layout = "inline", output = "tinytable")
  expect_true(any(grepl(cell, norm_cells(tt@data), fixed = TRUE)))
  g <- table_regression(fit_in(), ci_layout = "inline", output = "gt")
  expect_true(any(grepl(cell, norm_cells(g[["_data"]]), fixed = TRUE)))
  ft <- table_regression(fit_in(), ci_layout = "inline", output = "flextable")
  d <- flextable::information_data_chunk(ft)
  body_txt <- norm_cells(d$txt[d$.part == "body"])
  expect_true(any(grepl(cell, body_txt, fixed = TRUE)))
  expect_true("B [95% CI]" %in% d$txt[d$.part == "header"])
})

test_that("Excel and the data frame hold the cell as text", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    fit_in(),
    ci_layout = "inline",
    output = "excel",
    excel_path = f
  )
  sheet <- openxlsx2::wb_to_df(openxlsx2::wb_load(f), col_names = FALSE)
  expect_true(any(grepl("37.29 [33.45, 41.12]", unlist(sheet), fixed = TRUE)))
  df <- table_regression(fit_in(), ci_layout = "inline", output = "data.frame")
  expect_true("B [95% CI]" %in% names(df))
  expect_type(df[["B [95% CI]"]], "character")
  expect_true("37.29 [33.45, 41.12]" %in% df[["B [95% CI]"]])
  expect_false(any(grepl("LL|UL", names(df))))
  expect_true(is.numeric(df[["SE"]]))
})

test_that("stars follow the estimate, a reference level keeps its dash", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(m, ci_layout = "inline", stars = TRUE)
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  cells <- v$col_meta[["B"]]$display_cells
  expect_gt(sum(!is.na(cells)), 0L)
  expect_true(any(grepl("^-3\\.21\\*+ \\[", cells)))
  out <- capture.output(print(x))
  ref <- out[grepl("4 (ref.)", out, fixed = TRUE)]
  expect_length(ref, 1L)
  expect_false(grepl("[", ref, fixed = TRUE))
})

test_that("headers compose with column_labels, styles and French", {
  skip_on_cran()
  x <- table_regression(
    fit_in(),
    ci_layout = "inline",
    se_layout = "inline",
    column_labels = c(b = "Coef.", se = "Std. err.")
  )
  expect_identical(
    attr(x, "structured")$col_meta[["Coef."]]$in_cell$label,
    "Coef. (Std. err.) [95% CI]"
  )
  y <- table_regression(
    fit_in(),
    ci_layout = "inline",
    style = spicy_style(ci_sep = " to ", ci_brackets = c("(", ")")),
    output = "data.frame"
  )
  expect_true("37.29 (33.45 to 41.12)" %in% y[["B (95% CI)"]])
  withr::local_options(spicy.language = "fr")
  z <- table_regression(
    fit_in(),
    ci_layout = "inline",
    decimal_mark = ",",
    output = "data.frame"
  )
  expect_true("B [95% CI]" %in% names(z))
  expect_true("37,29 [33,45; 41,12]" %in% z[["B [95% CI]"]])
})

test_that("a statistic without its estimate keeps a column, with a warning", {
  skip_on_cran()
  expect_warning(
    x <- table_regression(
      fit_in(),
      show_columns = c("se", "ci", "p"),
      ci_layout = "inline",
      se_layout = "inline"
    ),
    "`SE`, `95% CI`",
    class = "spicy_ignored_arg"
  )
  expect_true(all(c("SE", "95% CI") %in% names(x)))
  expect_identical(attr(x, "structured")$ci_pairs[[1L]]$layout, "joined")
  expect_warning(
    df <- table_regression(
      fit_in(),
      show_columns = c("se", "ci", "p"),
      ci_layout = "inline",
      output = "data.frame"
    ),
    class = "spicy_ignored_arg"
  )
  expect_true("95% CI" %in% names(df))
})

test_that("panels of different widths align part by part", {
  skip_on_cran()
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(disp ~ wt + factor(cyl), data = mtcars)
  # The column of the opening of an interval or of an SE, on the
  # coefficient rows of the console.
  at <- function(out, re) {
    rows <- out[grepl("\\[ *-?[0-9]+\\.", out)]
    expect_gt(length(rows), 3L)
    unique(regexpr(re, rows))
  }
  s <- table_stack(
    table_regression(a, ci_layout = "inline", se_layout = "inline"),
    table_regression(b, ci_layout = "inline", se_layout = "inline")
  )
  out <- capture.output(print(s))
  expect_true(any(grepl("37.29 ( 1.88) [ 33.45,  41.12]", out, fixed = TRUE)))
  expect_length(at(out, "\\[ *-?[0-9]"), 1L)
  expect_length(at(out, "\\( *[0-9]"), 1L)
  # The engines: one width for every cell of the column.
  v <- spicy:::.reg_engine_view(attr(s, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )
  filled <- p[[2L]][nzchar(p[[2L]])]
  expect_gt(length(filled), 0L)
  expect_length(unique(nchar(filled)), 1L)
  j <- table_stack(
    table_regression(a, ci_layout = "joined"),
    table_regression(b, ci_layout = "joined")
  )
  out_j <- capture.output(print(j))
  expect_length(at(out_j, "\\[ *-?[0-9]"), 1L)
  vj <- spicy:::.reg_engine_view(attr(j, "structured"))
  pj <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(vj),
    vj
  )
  ci <- pj[["95% CI"]][nzchar(pj[["95% CI"]])]
  expect_gt(length(ci), 0L)
  expect_length(unique(nchar(ci)), 1L)
})

test_that("align = \"center\" centers the dash of a reference level", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(
    m,
    ci_layout = "inline",
    se_layout = "inline",
    align = "center"
  )
  out <- capture.output(print(x))
  ref <- out[grepl("4 (ref.)", out, fixed = TRUE)]
  coef <- out[grepl("(Intercept)", out, fixed = TRUE)]
  expect_length(ref, 1L)
  # The dash sits under the middle of the cells, not at their left edge.
  open <- regexpr("[0-9]", coef)
  expect_gt(regexpr("\u2013", ref), open + 5L)
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  b <- spicy:::.format_structured_to_string_body(v)
  expect_true("\u2013" %in% b[["B"]])
})

test_that("se_layout is ignored with a warning when no SE is shown", {
  skip_on_cran()
  expect_warning(
    table_regression(
      fit_in(),
      show_columns = c("b", "p"),
      se_layout = "inline"
    ),
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(fit_in(), se_layout = "below"),
    class = "spicy_invalid_input"
  )
})

test_that("the cells follow the estimates, not a wider change test", {
  skip_on_cran()
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(mpg ~ wt + hp, data = mtcars)
  n <- table_regression(
    list(a, b),
    nested = TRUE,
    show_columns = c("b", "se", "ci", "p"),
    ci_layout = "inline",
    se_layout = "inline"
  )
  out <- capture.output(print(n))
  expect_true(any(grepl("37.23 (1.60) [33.96, 40.50]", out, fixed = TRUE)))
  expect_true(any(grepl("12.38 (1, 29)", out, fixed = TRUE)))
  expect_true("Model 2: B (SE) [95% CI]" %in% names(as.data.frame(n)))
})

test_that("AME, exponentiated, multinomial, mixed and stacked tables", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("lme4")
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  x <- suppressWarnings(table_regression(
    g,
    show_columns = c("b", "ci", "ame", "ame_ci"),
    exponentiate = TRUE,
    ci_layout = "inline"
  ))
  out <- capture.output(print(x))
  expect_true(any(grepl("OR [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("AME [95% CI]", out, fixed = TRUE)))
  mm <- nnet::multinom(factor(gear) ~ wt, data = mtcars, trace = FALSE)
  y <- table_regression(
    mm,
    show_columns = c("ame", "ame_ci"),
    ci_layout = "inline"
  )
  labs <- vapply(
    Filter(function(m) !is.null(m$in_cell), attr(y, "structured")$col_meta),
    function(m) m$in_cell$label,
    character(1)
  )
  expect_length(labs, 3L)
  expect_true(all(startsWith(labs, "AME [95% CI]")))
  lm4 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  z <- table_regression(lm4, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(z, "structured"))
  vc <- v$body$.row_role == "vc"
  expect_gt(sum(vc), 0L)
  cells <- v$col_meta[["B"]]$display_cells[vc]
  expect_true(all(grepl("[", cells, fixed = TRUE)))
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(mpg ~ wt + hp, data = mtcars)
  s <- table_stack(
    table_regression(a, ci_layout = "inline"),
    table_regression(b, ci_layout = "inline")
  )
  out_s <- capture.output(print(s))
  expect_true(any(grepl("-0.03 [-0.05, -0.01]", out_s, fixed = TRUE)))
})

test_that("factor and interaction headers stay blank, their rows align", {
  skip_on_cran()
  m <- lm(mpg ~ wt * factor(am) + factor(cyl) + hp * qsec, data = mtcars)
  x <- table_regression(m, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )
  lab <- trimws(v$body[[1]])
  role <- v$body$.row_role
  head_rows <- role == "factor_header"
  expect_equal(sum(head_rows), 3L)
  expect_true("wt \u00d7 factor(am):" %in% lab[head_rows])
  expect_true(all(!nzchar(trimws(p[["B"]][head_rows]))))
  # A factor's interaction opens a header, even over one row.
  expect_identical(role[match("wt \u00d7 1", lab)], "level")
  # Two numeric variables give one row, without a header.
  expect_identical(role[match("hp \u00d7 qsec", lab)], "coef")
  cells <- p[["B"]][role %in% c("coef", "level")]
  expect_length(cells, 9L)
  expect_length(unique(regexpr("[", cells, fixed = TRUE)), 1L)
  expect_length(unique(regexpr("(", cells, fixed = TRUE)), 1L)
})

test_that("table_regression_outcomes() sets the cells in both forms", {
  skip_on_cran()
  cols <- c("b", "se", "ci", "p")
  a <- table_regression_outcomes(
    mtcars,
    outcomes = c("mpg", "qsec"),
    exposure = "wt",
    show_columns = cols,
    ci_layout = "inline",
    se_layout = "inline"
  )
  expect_true(any(grepl(
    "-5.34 (0.56) [-6.49, -4.20]",
    capture.output(print(a)),
    fixed = TRUE
  )))
  fits <- list(
    mpg = lm(mpg ~ wt + hp, data = mtcars),
    qsec = lm(qsec ~ wt + hp, data = mtcars)
  )
  b <- table_regression_outcomes(
    outcomes = fits,
    exposure = "wt",
    show_columns = cols,
    ci_layout = "inline",
    se_layout = "inline",
    output = "data.frame"
  )
  expect_true("B (SE) [95% CI]" %in% names(b))
  expect_true("-3.88 (0.63) [-5.17, -2.58]" %in% b[["B (SE) [95% CI]"]])
})

test_that("a descriptive stack carries no parts to align", {
  skip_on_cran()
  cat_tab <- table_categorical(mtcars, select = c("cyl", "gear"), by = "am")
  con_tab <- table_continuous(mtcars, select = c("mpg", "wt"), by = "am")
  expect_null(attr(cat_tab, "spicy_inline_parts"))
  expect_null(attr(con_tab, "spicy_inline_parts"))
  s <- table_stack(cat_tab, con_tab)
  out <- capture.output(print(s))
  expect_true(any(grepl("17.15", out, fixed = TRUE)))
})
