skip_on_cran()

# `add_rows`: rows the caller adds at the bottom of a regression table,
# above the fit statistics.

m1 <- lm(mpg ~ wt + hp, data = mtcars)
m2 <- suppressWarnings(glm(am ~ wt + hp, data = mtcars, family = binomial))
ar <- data.frame(
  term = c("Controls", "Clusters"),
  m1 = c("Yes", NA),
  m2 = c("No", "12")
)

test_that("add_rows: rows above the fit statistics, in the first column", {
  x <- table_regression(list(m1, m2), add_rows = ar)
  v <- x$Variable
  expect_identical(which(v == "Controls"), 4L)
  expect_identical(which(v == "Clusters"), 5L)
  expect_identical(which(v == "n"), 6L)
  # The rule opens the block at the added rows.
  expect_identical(attr(x, "group_sep_rows"), 4L)
  expect_identical(trimws(x[["mpg: B"]][4:5]), c("Yes", ""))
  expect_identical(trimws(x[["am: B"]][4:5]), c("No", "12"))
  expect_identical(trimws(x[["mpg: SE"]][4L]), "")
})

test_that("add_rows: numbers take digits, integers print as counts", {
  x <- table_regression(
    m1,
    add_rows = data.frame(r = c("Rho", "Clusters"), v = c(0.5, NA)),
    decimal_mark = ","
  )
  expect_identical(trimws(x$B[x$Variable == "Rho"]), "0,50")
  y <- table_regression(m1, add_rows = data.frame(r = "Clusters", v = 12L))
  expect_identical(trimws(y$B[y$Variable == "Clusters"]), "12")
})

test_that("add_rows: a row with no cell is a subheading and stays", {
  x <- table_regression(
    m1,
    add_rows = data.frame(r = c("A", "B", "C"), v = c("x", NA, "  "))
  )
  expect_identical(x$Variable[4:6], c("A", "B", "C"))
  expect_identical(trimws(x$B[5:6]), c("", ""))
  y <- table_regression(m1, add_rows = data.frame(r = "B", v = NA))
  expect_identical(y$Variable[[4L]], "B")
})

test_that("add_rows: alone in the block under fit_stats_layout = 'note'", {
  x <- table_regression(
    list(m1, m2),
    add_rows = ar,
    fit_stats_layout = "note"
  )
  expect_identical(utils::tail(x$Variable, 2L), c("Controls", "Clusters"))
  expect_identical(attr(x, "group_sep_rows"), 4L)
})

test_that("add_rows: typed view v5, role added, text in display_cells", {
  x <- table_regression(list(m1, m2), add_rows = ar)
  s <- as_structured(x)
  expect_identical(s$version, 5L)
  rows <- which(s$body$.row_role == "added")
  expect_identical(rows, 4:5)
  expect_true(all(is.na(s$body$.variable[rows])))
  expect_true(all(is.na(s$body[["mpg: B"]][rows])))
  expect_identical(
    s$col_meta[["mpg: B"]]$display_cells[rows],
    c("Yes", NA)
  )
  expect_identical(s$col_meta[["am: B"]]$display_cells[rows], c("No", "12"))
  expect_true("added" %in% spicy:::.STRUCT_ROW_ROLES)
})

test_that("add_rows: a v4 view is refused, with the v5 change", {
  x <- table_regression(m1, add_rows = data.frame(r = "A", v = "x"))
  s <- attr(x, "structured")
  s$version <- 4L
  attr(x, "structured") <- s
  err <- expect_error(as_structured(x), class = "spicy_structured_version")
  expect_match(conditionMessage(err), "v5 added the row role", fixed = TRUE)
})

test_that("add_rows: data.frame has NA cells and keeps add_rows as given", {
  df <- table_regression(list(m1, m2), add_rows = ar, output = "data.frame")
  rows <- which(df$.row_role == "added")
  expect_identical(df$label[rows], c("Controls", "Clusters"))
  expect_true(all(is.na(df[["mpg: B"]][rows])))
  expect_identical(attr(df, "add_rows"), ar)
  # The machine outputs leave them out.
  lg <- table_regression(list(m1, m2), add_rows = ar, output = "long")
  expect_false(any(c("Controls", "Clusters") %in% lg$term))
  expect_identical(
    nrow(broom::tidy(table_regression(list(m1, m2), add_rows = ar))),
    nrow(broom::tidy(table_regression(list(m1, m2))))
  )
})

test_that("add_rows: the rich engines print the cells", {
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable")
  skip_if_not_installed("gt")
  # The engines pad a cell with figure spaces to align it.
  bare <- function(x) gsub("[^[:alnum:]]", "", x)
  tt <- table_regression(list(m1, m2), add_rows = ar, output = "tinytable")
  expect_identical(bare(tt@data[4L, 2L]), "Yes")
  expect_identical(bare(tt@data[5L, 5L]), "12")
  ft <- table_regression(list(m1, m2), add_rows = ar, output = "flextable")
  expect_identical(bare(ft$body$dataset[4L, 5L]), "No")
  g <- table_regression(list(m1, m2), add_rows = ar, output = "gt")
  expect_identical(bare(g[["_data"]][[2L]][[4L]]), "Yes")
  # Text is not padded: the engine centers it in its column.
  expect_identical(tt@data[4L, 2L], "Yes")
  expect_identical(ft$body$dataset[4L, 5L], "No")
  # Under "merged" the rows join the merged block: the cell of row 4
  # spans the three columns of each model.
  tm <- table_regression(
    list(m1, m2),
    add_rows = ar,
    output = "tinytable",
    fit_stats_layout = "merged"
  )
  expect_identical(tm@data[4L, 2L], "Yes")
  html <- tinytable::save_tt(tm, output = "html")
  expect_match(html, "spanCell(4, 2, 1, 3)", fixed = TRUE)
  expect_match(html, "spanCell(4, 5, 1, 3)", fixed = TRUE)
})

test_that("add_rows: Excel writes the text of the cells", {
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    list(m1, m2),
    add_rows = ar,
    output = "excel",
    excel_path = f
  )
  wb <- openxlsx2::read_xlsx(f, col_names = FALSE)
  expect_true("Yes" %in% wb[[2L]])
  expect_true("No" %in% wb[[5L]])
})

test_that("add_rows: stacked panels take their model's column", {
  x <- table_regression(list(m1, m2), add_rows = ar, layout = "stacked")
  df <- as.data.frame(x)
  added <- df[df$.row_role == "added", c("panel", "label")]
  # The "Clusters" row is empty for m1: its panel leaves it out.
  expect_identical(added$panel, c("mpg", "am", "am"))
  expect_identical(added$label, c("Controls", "Controls", "Clusters"))
  # A subheading, with no cell for any model, stays in every panel.
  sub <- data.frame(
    r = c("Fixed effects", "Region", "Year"),
    a = c(NA, "Yes", ""),
    b = c(NA, "Yes", "Yes")
  )
  y <- as.data.frame(
    table_regression(list(m1, m2), add_rows = sub, layout = "stacked")
  )
  added <- y[y$.row_role == "added", c("panel", "label")]
  expect_identical(added$panel, c("mpg", "mpg", "am", "am", "am"))
  expect_identical(
    added$label,
    c("Fixed effects", "Region", "Fixed effects", "Region", "Year")
  )
})

test_that("add_rows: fit-only tables, uv screens and multinomial columns", {
  x <- suppressWarnings(
    table_regression(list(m1, m2), add_rows = ar, show_columns = "none")
  )
  expect_identical(x$Variable[1:2], c("Controls", "Clusters"))
  u <- table_regression_uv(
    mtcars,
    mpg,
    c(wt, hp),
    add_rows = data.frame(r = "Adjusted", a = "No", b = "Yes")
  )
  expect_true("Adjusted" %in% u$Variable)
  skip_if_not_installed("nnet")
  mn <- nnet::multinom(factor(gear) ~ wt, data = mtcars, trace = FALSE)
  y <- table_regression(mn, add_rows = data.frame(r = "Note", a = "x"))
  row <- unlist(y[y$Variable == "Note", -1L])
  # One model shown in two column groups: its cell goes to the first.
  expect_identical(sum(nzchar(trimws(row))), 1L)
})

test_that("add_rows: invalid values are refused", {
  expect_error(
    table_regression(m1, add_rows = "x"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(m1, add_rows = data.frame(r = "a", v = 1)[0, ]),
    "at least one row"
  )
  expect_error(
    table_regression(m1, add_rows = data.frame(r = "a", b = 1, c = 2)),
    "where a table of 1 model needs 2"
  )
  expect_error(
    table_regression(
      list(m1, m2),
      layout = "stacked",
      add_rows = data.frame(r = "a", b = 1)
    ),
    "where a table of 2 models needs 3"
  )
  expect_error(
    table_regression(m1, add_rows = data.frame(r = NA_character_, b = 1)),
    "labels of the rows"
  )
  expect_error(
    table_regression(m1, add_rows = data.frame(r = "a", b = I(list(1)))),
    "must hold text or numbers"
  )
  expect_error(
    table_regression_outcomes(
      mtcars,
      exposure = wt,
      outcomes = c(mpg, qsec),
      add_rows = data.frame(r = "a", b = 1)
    ),
    "not available for `table_regression_outcomes()`",
    fixed = TRUE
  )
})

test_that("add_rows: text takes no part in the decimal alignment", {
  # A short text does not widen the column: centered on the mark.
  base <- table_regression(m1)
  x <- table_regression(m1, add_rows = data.frame(r = "Ctl", v = "Yes"))
  expect_identical(unique(nchar(x$B)), unique(nchar(base$B)))
  expect_identical(x$B[x$Variable == "n"], base$B[base$Variable == "n"])
  # A longer one widens it to its own width, the numbers centered under it.
  long <- "Within, two-way demeaned"
  y <- table_regression(m1, add_rows = data.frame(r = "Est", v = long))
  expect_identical(unique(nchar(y$B)), nchar(long))
  expect_identical(y$B[y$Variable == "Est"], long)
  dots <- regexpr(".", y$B[y$Variable %in% c("wt", "hp", "R²")], fixed = TRUE)
  expect_length(unique(dots), 1L)
  # A number of the rows keeps the alignment of its column.
  z <- table_regression(m1, add_rows = data.frame(r = "Rho", v = 0.5))
  expect_identical(
    regexpr(".", z$B[z$Variable == "Rho"], fixed = TRUE),
    regexpr(".", z$B[z$Variable == "wt"], fixed = TRUE)
  )
})

test_that("add_rows: the Yes of a fixed-effects block keeps its place", {
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  f2 <- fixest::feols(mpg ~ wt + hp | cyl + gear, data = mtcars)
  base <- table_regression(list(f1, f2))
  x <- table_regression(
    list(f1, f2),
    add_rows = data.frame(r = "Ctl", a = "Yes", b = "No")
  )
  keep <- x$Variable != "Ctl"
  expect_identical(x[keep, ]$`Model 1: B`, base$`Model 1: B`)
  expect_identical(x[keep, ]$`Model 2: B`, base$`Model 2: B`)
  expect_identical(
    x$`Model 1: B`[x$Variable == "Ctl"],
    x$`Model 1: B`[x$Variable == "  cyl"]
  )
})
