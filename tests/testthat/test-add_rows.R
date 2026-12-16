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

test_that("add_rows: the numbers of a row print alike", {
  x <- table_regression(
    m1,
    add_rows = data.frame(r = c("Rho", "Clusters"), v = c(0.5, NA)),
    decimal_mark = ","
  )
  expect_identical(trimws(x$B[x$Variable == "Rho"]), "0,50")
  y <- table_regression(m1, add_rows = data.frame(r = "Clusters", v = 12L))
  expect_identical(trimws(y$B[y$Variable == "Clusters"]), "12")
  # A whole double is a count, with the thousands separator of the style.
  rows <- data.frame(
    r = c("Clusters", "Mean DV", "Big"),
    a = c(12345, 20.0906, 2),
    b = c(12, 0.4375, 2.5)
  )
  z <- table_regression(
    list(m1, m1),
    add_rows = rows,
    style = spicy_style(big_mark = ",")
  )
  cell <- function(row, col) trimws(z[[col]][z$Variable == row])
  expect_identical(cell("Clusters", "Model 1: B"), "12,345")
  expect_identical(cell("Clusters", "Model 2: B"), "12")
  # A row with one decimal number gives every number of the row decimals.
  expect_identical(cell("Mean DV", "Model 1: B"), "20.09")
  expect_identical(cell("Big", "Model 1: B"), "2.00")
  expect_identical(cell("Big", "Model 2: B"), "2.50")
  # A stacked panel keeps the rule of the whole row.
  st <- as.data.frame(
    table_regression(list(m1, m1), add_rows = rows, layout = "stacked")
  )
  big <- st[st$label %in% "Big", ]
  expect_identical(big$B, c(2, 2.5))
  sz <- table_regression(list(m1, m1), add_rows = rows, layout = "stacked")
  expect_identical(trimws(sz$B[sz$Variable == "Big"]), c("2.00", "2.50"))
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
  # A number is a value, with the format of its row.
  n <- as_structured(
    table_regression(
      m1,
      add_rows = data.frame(r = c("Rho", "G"), v = c(0.5, 12))
    )
  )
  added <- which(n$body$.row_role == "added")
  expect_identical(n$body$B[added], c(0.5, 12))
  expect_true(all(is.na(n$col_meta$B$display_cells[added])))
  fmt <- lapply(added, function(i) spicy:::.resolve_cell_fmt(n$col_meta$B, i))
  expect_equal(fmt[[1L]]$precision, 2)
  expect_identical(fmt[[2L]]$fit_stat, "added_count")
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
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("gt")
  # The engines pad a cell to align it, with phantoms of the characters
  # of the other cells (R/cells_rich.R) set as figure spaces here.
  bare <- function(x) gsub("[^[:alnum:]]", "", spicy:::.cell_marks_flat(x))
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

test_that("add_rows: Excel writes text as text and numbers as numbers", {
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  rows <- data.frame(
    r = c("Controls", "Clusters", "Mean DV"),
    a = c("Yes", NA, NA),
    b = c(NA, 1234, 0.4375)
  )
  table_regression(
    list(m1, m2),
    add_rows = rows,
    output = "excel",
    excel_path = f
  )
  wb <- openxlsx2::wb_load(f)
  cc <- wb$worksheets[[1L]]$sheet_data$cc
  # The row of the sheet whose label cell reads `label`.
  at <- function(label, col) {
    lab <- cc[
      startsWith(cc$r, "A") &
        grepl(paste0("<t>", label, "</t>"), cc$is, fixed = TRUE),
    ]
    cc[cc$r == paste0(col, sub("^A", "", lab$r[[1L]])), ]
  }
  # Text: a string cell.
  expect_identical(at("Controls", "B")$c_t, "inlineStr")
  # Numbers: numeric cells holding the value, formatted as the row is.
  for (lab in c("Clusters", "Mean DV")) {
    cell <- at(lab, "E")
    expect_true(cell$c_t %in% c("", "n"))
  }
  expect_identical(as.numeric(at("Clusters", "E")$v), 1234)
  expect_identical(as.numeric(at("Mean DV", "E")$v), 0.4375)
  fmt_of <- function(cell) {
    xf <- wb$styles_mgr$styles$cellXfs[[as.integer(cell$c_s) + 1L]]
    id <- sub('.*numFmtId="([0-9]+)".*', "\\1", xf)
    hit <- grep(
      paste0('numFmtId="', id, '"'),
      wb$styles_mgr$styles$numFmts,
      value = TRUE
    )
    sub('.*formatCode="([^"]*)".*', "\\1", hit[[1L]])
  }
  expect_false(grepl(".", fmt_of(at("Clusters", "E")), fixed = TRUE))
  expect_match(fmt_of(at("Mean DV", "E")), ".00", fixed = TRUE)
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
  refused <- function(expr, msg = NULL, ...) {
    err <- expect_error(expr, class = "spicy_invalid_input")
    if (!is.null(msg)) expect_match(conditionMessage(err), msg, ...)
  }
  refused(table_regression(m1, add_rows = "x"))
  refused(
    table_regression(m1, add_rows = data.frame(r = "a", v = 1)[0, ]),
    "at least one row"
  )
  refused(
    table_regression(m1, add_rows = data.frame(r = "a", b = 1, c = 2)),
    "where a table of 1 model needs 2"
  )
  refused(
    table_regression(
      list(m1, m2),
      layout = "stacked",
      add_rows = data.frame(r = "a", b = 1)
    ),
    "where a table of 2 models needs 3"
  )
  refused(
    table_regression(m1, add_rows = data.frame(r = NA_character_, b = 1)),
    "labels of the rows"
  )
  refused(
    table_regression(m1, add_rows = data.frame(r = "a", b = I(list(1)))),
    "must hold text or numbers"
  )
  refused(
    table_regression_outcomes(
      mtcars,
      exposure = wt,
      outcomes = c(mpg, qsec),
      add_rows = data.frame(r = "a", b = 1)
    ),
    "not available for `table_regression_outcomes()`",
    fixed = TRUE
  )
  # A number the table cannot print, named by its row and its column.
  for (v in c(Inf, -Inf, NaN)) {
    refused(
      table_regression(
        list(m1, m2),
        add_rows = data.frame(r = c("ok", "Bad"), a = 1, b = c(2, v))
      ),
      'in row "Bad", column "b"',
      fixed = TRUE
    )
  }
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
