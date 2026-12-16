# ci_layout: how the interval of the coefficient is laid out in the
# rich outputs. "split" (default) keeps two columns LL / UL; "joined"
# prints one column with the console's cell.

fit_ci <- function() lm(mpg ~ wt, data = mtcars)
cell_ci <- "[33.45, 41.12]"

has_cell <- function(x, cell = cell_ci) {
  any(grepl(cell, unlist(lapply(x, as.character)), fixed = TRUE))
}

test_that("the default stays split and the typed view has no joined field", {
  skip_on_cran()
  x <- table_regression(fit_ci())
  pairs <- attr(x, "structured")$ci_pairs
  expect_gt(length(pairs), 0L)
  expect_null(pairs[[1L]]$layout)
  y <- table_regression(fit_ci(), ci_layout = "split")
  expect_equal(attr(x, "structured"), attr(y, "structured"))
  df <- table_regression(fit_ci(), output = "data.frame")
  expect_identical(sum(grepl("LL|UL", names(df))), 2L)
})

test_that("joined keeps the console and the two numeric bounds", {
  skip_on_cran()
  x <- table_regression(fit_ci())
  y <- table_regression(fit_ci(), ci_layout = "joined")
  expect_identical(capture.output(print(x)), capture.output(print(y)))
  s <- attr(y, "structured")
  pair <- s$ci_pairs[[1L]]
  expect_identical(pair$layout, "joined")
  expect_identical(pair$name, "95% CI")
  expect_length(pair$cols, 2L)
  shown <- names(spicy:::.struct_display_body(s$body))
  expect_true(is.numeric(s$body[[shown[pair$cols[[1L]]]]]))
  expect_true(is.numeric(s$body[[shown[pair$cols[[2L]]]]]))
  expect_equal(
    attr(x, "structured")$body[shown[pair$cols]],
    s$body[shown[pair$cols]]
  )
})

test_that("the engine view has one interval column and no CI pair", {
  skip_on_cran()
  x <- table_regression(fit_ci(), ci_layout = "joined")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  expect_length(v$ci_pairs, 0L)
  expect_true("95% CI" %in% names(v$body))
  expect_false(any(grepl("LL|UL", names(v$body))))
  cells <- v$col_meta[["95% CI"]]$display_cells
  expect_true(cell_ci %in% cells)
  expect_identical(v$col_meta[["95% CI"]]$ci_joined$brackets, c("[", "]"))
})

test_that("joined data.frame has one text column named after the interval", {
  skip_on_cran()
  df <- table_regression(fit_ci(), ci_layout = "joined", output = "data.frame")
  expect_true("95% CI" %in% names(df))
  expect_type(df[["95% CI"]], "character")
  expect_false(any(grepl("LL|UL", names(df))))
  expect_true(cell_ci %in% df[["95% CI"]])
  expect_false(is.null(attr(df, "note")))
  relab <- table_regression(
    fit_ci(),
    ci_layout = "joined",
    column_labels = c(ci = "CI (95%)"),
    output = "data.frame"
  )
  expect_true("CI (95%)" %in% names(relab))
})

test_that("each rich engine prints the joined cell", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  tt <- table_regression(fit_ci(), ci_layout = "joined", output = "tinytable")
  expect_true(has_cell(tt@data))
  g <- table_regression(fit_ci(), ci_layout = "joined", output = "gt")
  expect_true(has_cell(g[["_data"]]))
  ft <- table_regression(fit_ci(), ci_layout = "joined", output = "flextable")
  expect_true(has_cell(ft$body$dataset))
  expect_false(has_cell(ft$header$dataset, "LL"))
})

test_that("Excel writes the joined cells as text", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    fit_ci(),
    ci_layout = "joined",
    output = "excel",
    excel_path = f
  )
  cc <- openxlsx2::wb_load(f)$worksheets[[1L]]$sheet_data$cc
  expect_true(any(grepl(cell_ci, cc$is, fixed = TRUE)))
  expect_false(any(grepl(">LL<", cc$is, fixed = TRUE)))
})

test_that("the note of the rich outputs does not define LL and UL", {
  skip_on_cran()
  x <- table_regression(fit_ci())
  y <- table_regression(fit_ci(), ci_layout = "joined")
  expect_match(spicy:::.reg_bounds_note(x), "LL", fixed = TRUE)
  expect_no_match(spicy:::.reg_bounds_note(y), "LL", fixed = TRUE)
  expect_match(attr(y, "note"), "confidence interval", fixed = TRUE)
})

test_that("delimiters follow the style and the decimal mark", {
  skip_on_cran()
  x <- table_regression(
    fit_ci(),
    ci_layout = "joined",
    style = spicy_style(ci_sep = " to ", ci_brackets = c("(", ")")),
    output = "data.frame"
  )
  expect_true("(33.45 to 41.12)" %in% x[["95% CI"]])
  y <- table_regression(
    fit_ci(),
    ci_layout = "joined",
    decimal_mark = ",",
    output = "data.frame"
  )
  expect_true(has_cell(y, "[33,45; 41,12]"))
})

test_that("random effects and thresholds join their intervals", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  v <- spicy:::.reg_engine_view(
    attr(table_regression(m, ci_layout = "joined"), "structured")
  )
  rows <- v$body$.row_role == "vc"
  cells <- v$col_meta[["95% CI"]]$display_cells
  expect_gt(sum(rows), 0L)
  expect_true(any(grepl("^\\[", cells[rows])))
  mp <- MASS::polr(factor(gear) ~ wt, data = mtcars, Hess = TRUE)
  df <- table_regression(mp, ci_layout = "joined", output = "data.frame")
  expect_true("95% CI" %in% names(df))
  expect_gt(sum(grepl("^\\[", df[["95% CI"]])), 1L)
})

test_that("table_stack() puts a joined panel under a split panel", {
  skip_on_cran()
  a <- table_regression(fit_ci())
  b <- table_regression(fit_ci(), ci_layout = "joined")
  s <- table_stack(a, b)
  # The joined panel has its own header row; columns match by position.
  expect_length(attr(s, "header_rows"), 1L)
  expect_match(spicy:::.reg_bounds_note(s), "LL", fixed = TRUE)
  expect_no_match(
    spicy:::.reg_bounds_note(table_stack(b, b)),
    "LL",
    fixed = TRUE
  )
  skip_if_not_installed("flextable", "0.9.10")
  ds <- table_stack(a, b, output = "flextable")$body$dataset
  expect_gt(nrow(ds), 0L)
  # Panel 1 prints the bounds apart, panel 2 the joined cell, in the
  # column of the lower bound.
  expect_true(any(ds[[4L]] == "33.45"))
  expect_true(any(grepl(cell_ci, ds[[4L]], fixed = TRUE)))
})

test_that("ci_layout is ignored with a warning when no interval is shown", {
  skip_on_cran()
  expect_warning(
    table_regression(
      fit_ci(),
      show_columns = c("b", "p"),
      ci_layout = "joined"
    ),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    table_regression(fit_ci(), show_columns = "none", ci_layout = "joined"),
    "ci_layout",
    class = "spicy_ignored_arg"
  )
})

test_that("ci_layout accepts only the layouts it draws", {
  skip_on_cran()
  expect_error(
    table_regression(fit_ci(), ci_layout = "under"),
    class = "spicy_invalid_input"
  )
})
