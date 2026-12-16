# A level row has the same indent, set the same way, in a table alone
# and in its panel of a stack, in every engine.

.li_data <- function() {
  data.frame(
    smoking = factor(rep(c("No", "Yes"), c(12L, 8L))),
    sex = factor(rep(c("F", "M"), 10L))
  )
}

.li_tables <- function(output) {
  d <- .li_data()
  alone <- table_categorical(d, smoking, by = sex, output = output)
  stacked <- table_stack(
    table_categorical(d, smoking, by = sex),
    output = output
  )
  list(alone = alone, stacked = stacked)
}

test_that("tinytable indents a level row by its cell, alone and stacked", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  x <- .li_tables("tinytable")
  for (tt in x) {
    lab <- tt@data[[1L]]
    expect_true(all(c("No", "Yes") %in% lab))
    expect_false(any(grepl("^[\\h]", lab, perl = TRUE)))
    html <- tinytable::save_tt(tt, output = "html")
    expect_match(html, "padding-left: 1.4em;", fixed = TRUE)
    expect_no_match(html, "padding-left: 0.8em;", fixed = TRUE)
    expect_match(
      tinytable::save_tt(tt, output = "latex"),
      "preto={\\hspace{1em}}",
      fixed = TRUE
    )
  }
})

test_that("gt opens a level label with the same spaces, alone and stacked", {
  skip_on_cran()
  skip_if_not_installed("gt")
  x <- .li_tables("gt")
  nbsp4 <- strrep(intToUtf8(0xA0L), 4L)
  for (g in x) {
    lab <- g[["_data"]][[1L]]
    expect_true(all(paste0(nbsp4, c("No", "Yes")) %in% lab))
    html <- as.character(gt::as_raw_html(g, inline_css = FALSE))
    expect_no_match(html, "style=\"[^\"]*text-indent")
  }
  expect_identical(.spicy_gt_level_label("  Male"), paste0(nbsp4, "Male"))
})

test_that("flextable pads a level row the same, alone and stacked", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  x <- .li_tables("flextable")
  pads <- lapply(x, function(ft) {
    lab <- ft$body$dataset[[1L]]
    pad <- ft$body$styles$pars$padding.left$data[, 1L]
    unname(pad[lab %in% c("No", "Yes")])
  })
  expect_identical(pads$alone, c(20, 20))
  expect_identical(pads$stacked, pads$alone)
})

test_that("a sheet indents a level row once, alone and stacked", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  d <- .li_data()
  f_alone <- withr::local_tempfile(fileext = ".xlsx")
  f_stack <- withr::local_tempfile(fileext = ".xlsx")
  table_categorical(
    d,
    smoking,
    by = sex,
    output = "excel",
    excel_path = f_alone
  )
  table_stack(
    table_categorical(d, smoking, by = sex),
    output = "excel",
    excel_path = f_stack
  )
  read <- function(f) {
    wb <- openxlsx2::wb_load(f)
    a <- openxlsx2::wb_to_df(
      wb,
      col_names = FALSE,
      cols = 1,
      skip_empty_rows = FALSE
    )[[1L]]
    rows <- grep("(No|Yes)$", a)
    xf <- vapply(
      rows,
      function(r) {
        s <- openxlsx2::wb_get_cell_style(wb, dims = paste0("A", r))
        wb$styles_mgr$styles$cellXfs[as.integer(s) + 1L]
      },
      ""
    )
    list(label = a[rows], indent = grepl("indent", xf))
  }
  alone <- read(f_alone)
  stacked <- read(f_stack)
  expect_identical(stacked$label, alone$label)
  expect_true(all(startsWith(alone$label, intToUtf8(0xA0L))))
  # The no-break spaces of the sheet indent the label; the cell style
  # would indent it a second time.
  expect_false(any(alone$indent))
  expect_false(any(stacked$indent))
})

test_that("a one-way table indents its levels as the crossed one", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  d <- .li_data()
  tt <- table_categorical(d, smoking, output = "tinytable")
  expect_true(all(c("No", "Yes") %in% tt@data[[1L]]))
  expect_match(
    tinytable::save_tt(tt, output = "html"),
    "padding-left: 1.4em;",
    fixed = TRUE
  )
  g <- table_categorical(d, smoking, output = "gt")
  nbsp4 <- strrep(intToUtf8(0xA0L), 4L)
  expect_true(all(paste0(nbsp4, c("No", "Yes")) %in% g[["_data"]][[1L]]))
})
