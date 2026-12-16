# The descriptive tables of `export_desc_table()` and
# `table_continuous_lm()` in the rich engines: the padding as phantoms,
# the same cells as in a panel of `table_stack()`, and the labels of one
# line at the bottom of the header.

.dce_marks <- "[\uE000-\uE003]"

.dce_engines <- list(
  tinytable = function(x) as.data.frame(x@data),
  gt = function(x) as.data.frame(x[["_data"]]),
  flextable = function(x) as.data.frame(attr(x, "spicy_cells")$marked)
)

.dce_numeric <- function(df) {
  m <- as.matrix(df[, -1L, drop = FALSE])
  m[is.na(m)] <- ""
  unname(m)
}

test_that("a descriptive table alone has the cells of its panel in a stack", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  d <- as.data.frame(sochealth)
  build <- function(o) {
    table_continuous(
      d,
      c(age, bmi),
      by = sex,
      effect_size = "hedges_g",
      output = o
    )
  }
  for (e in names(.dce_engines)) {
    alone <- .dce_engines[[e]](build(e))
    st <- .dce_engines[[e]](table_stack(build("default"), output = e))
    st <- st[-1L, seq_len(ncol(alone)), drop = FALSE]
    expect_identical(.dce_numeric(alone), .dce_numeric(st), info = e)
  }
  # The padding is phantoms: the effect size keeps its label in place.
  cells <- .dce_engines$tinytable(build("tinytable"))
  expect_true(any(grepl(.dce_marks, unlist(cells), perl = TRUE)))
  es <- cells[[ncol(cells)]]
  expect_true(any(startsWith(es[nzchar(es)], "g = ")))
})

test_that("the outputs read as text keep no phantom", {
  skip_on_cran()
  d <- as.data.frame(sochealth)
  df <- table_continuous(d, c(age, bmi), by = sex, output = "data.frame")
  expect_false(any(grepl(.dce_marks, unlist(df), perl = TRUE)))
  lm_df <- table_continuous_lm(d, c(age, bmi), by = sex, output = "data.frame")
  expect_false(any(grepl(.dce_marks, unlist(lm_df), perl = TRUE)))
})

test_that("a label of one line sits at the bottom of a descriptive header", {
  skip_on_cran()
  hdr <- spicy:::build_header_rows_from(
    c("a", "ll", "ul", "p"),
    function(k) c("A", "LL", "UL", "p"),
    function(k) {
      list(
        list(key = "a", label = "A", cols = 1L),
        list(
          key = "ci",
          label = "95% CI",
          cols = 2:3,
          bounds = c("LL", "UL")
        ),
        list(key = "p", label = "p", cols = 4L)
      )
    }
  )
  expect_identical(hdr$top, c("", "95% CI", "95% CI", ""))
  expect_identical(hdr$bottom, c("A", "LL", "UL", "p"))
  expect_true(hdr$spanned)
  # No spanner: one row, the labels on it.
  one <- spicy:::build_header_rows_from(
    c("a", "p"),
    function(k) c("A", "p"),
    function(k) list(list(key = "a", label = "A", cols = 1L))
  )
  expect_identical(one$top, c("A", "p"))
  expect_false(one$spanned)

  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  d <- as.data.frame(sochealth)
  tt <- table_continuous(d, c(age, bmi), by = sex, output = "tinytable")
  expect_identical(tt@names[1:3], c("Variable", "Group", "M"))
  g <- table_continuous(d, c(age, bmi), by = sex, output = "gt")
  labs <- unlist(g[["_boxhead"]]$column_label)
  expect_identical(labs[1:3], c("Variable", "Group", "M"))
  expect_false(any(c("Variable", "M") %in% g[["_spanners"]]$spanner_label))
})

test_that("table_continuous_lm() sets its phantoms and its labels at the bottom", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  d <- as.data.frame(sochealth)
  tt <- table_continuous_lm(d, c(age, bmi), by = sex, output = "tinytable")
  expect_identical(tt@names[[1L]], "Variable")
  expect_true(any(grepl(.dce_marks, unlist(tt@data), perl = TRUE)))
  g <- table_continuous_lm(d, c(age, bmi), by = sex, output = "gt")
  expect_identical(unlist(g[["_boxhead"]]$column_label)[[1L]], "Variable")
  expect_false("Variable" %in% unlist(g[["_spanners"]]$spanner_label))
  ft <- table_continuous_lm(d, c(age, bmi), by = sex, output = "flextable")
  expect_identical(ft$header$dataset[2L, 1L], "Variable")
  expect_identical(ft$header$dataset[1L, 1L], "")
  hdr <- spicy:::build_header_rows_lm(
    c("Variable", "B", "LL", "UL"),
    "95% CI"
  )
  expect_identical(hdr$top[[1L]], "")
  expect_identical(hdr$bottom[[1L]], "Variable")
})

test_that("Word sets the descriptive cells on its decimal tab stops", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  d <- as.data.frame(sochealth)
  ft <- table_continuous(d, c(age, bmi), by = sex, output = "flextable")
  cells <- attr(ft, "spicy_cells")
  expect_true(is.matrix(cells$groups))
  # An empty cell (the p-value of a second group row) is in no group.
  marked <- as.matrix(cells$marked)
  expect_true(all(cells$groups[!is.na(marked) & marked == ""] == 0L))
  word <- spicy:::.spicy_ft_word_tabs(ft)
  tabs <- word$body$styles$pars$tabs$data
  expect_true(any(nzchar(tabs[!is.na(tabs)])))
  p <- withr::local_tempfile(fileext = ".docx")
  table_continuous(d, c(age, bmi), by = sex, output = "word", word_path = p)
  expect_true(file.exists(p))
  p2 <- withr::local_tempfile(fileext = ".docx")
  table_continuous_lm(d, c(age, bmi), by = sex, output = "word", word_path = p2)
  expect_true(file.exists(p2))
})
