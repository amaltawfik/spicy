# Two models side by side whose same factor has a different reference
# level. One row per level, in the level order of the first model; the
# row label carries no reference mark (it is not true of every model);
# the estimate cell of the model whose reference the level is carries the
# mark, its other cells stay blank; the other models print their
# coefficient once. When the models agree, nothing changes.

.ref_mismatch_data <- function() {
  set.seed(1)
  d <- data.frame(
    y = rnorm(200),
    yb = rbinom(200, 1, 0.4),
    x = rnorm(200),
    sex = factor(sample(c("Men", "Women"), 200, TRUE)),
    g = factor(sample(c("A", "B", "C"), 200, TRUE))
  )
  d2 <- d
  d2$sex <- stats::relevel(d$sex, "Women")
  d2$g <- stats::relevel(d$g, "B")
  list(d = d, d2 = d2)
}

.ref_mismatch_rows <- function(out, level) {
  out[grepl(paste0("^\\s+", level, "\\b"), out)]
}

.ref_mismatch_fmt <- function(x) {
  formatC(x, format = "f", digits = 2L)
}

test_that("a two-level factor with two references prints one row per level", {
  withr::local_options(spicy.language = "en")
  dd <- .ref_mismatch_data()
  m1 <- lm(y ~ sex, dd$d)
  m2 <- lm(y ~ sex, dd$d2)
  out <- capture.output(print(table_regression(list(m1, m2))))

  men <- .ref_mismatch_rows(out, "Men")
  women <- .ref_mismatch_rows(out, "Women")
  expect_length(men, 1L)
  expect_length(women, 1L)
  # The order of the first model's levels.
  expect_lt(
    grep("^\\s+Men\\b", out),
    grep("^\\s+Women\\b", out)
  )
  # The label is unmarked; the cell carries the mark.
  expect_match(men, "^\\s+Men\\s+\\S\\s+\\(ref\\.\\)")
  expect_match(women, "\\(ref\\.\\)\\s*$")
  # Each coefficient once, on its own row.
  b_men <- .ref_mismatch_fmt(coef(m2)[["sexMen"]])
  b_women <- .ref_mismatch_fmt(coef(m1)[["sexWomen"]])
  expect_identical(sum(grepl(b_men, out, fixed = TRUE)), 1L)
  b_women_rx <- paste0("\\s", gsub(".", "\\.", b_women, fixed = TRUE), "\\s")
  expect_identical(sum(grepl(b_women_rx, out)), 1L)
  expect_match(men, b_men, fixed = TRUE)
  expect_match(women, b_women, fixed = TRUE)
})

test_that("models that agree on the reference keep the marked reference row", {
  withr::local_options(spicy.language = "en")
  dd <- .ref_mismatch_data()
  m1 <- lm(y ~ sex, dd$d)
  out <- capture.output(print(table_regression(list(m1, m1))))
  men <- .ref_mismatch_rows(out, "Men")
  expect_length(men, 1L)
  # The mark on the label only, en dashes in the cells.
  expect_match(men, "^\\s+Men \\(ref\\.\\)")
  expect_length(gregexpr("(ref.)", men, fixed = TRUE)[[1L]], 1L)
  expect_match(men, "\u2013")
})

test_that("three levels, two references, three models of which two agree", {
  withr::local_options(spicy.language = "en")
  dd <- .ref_mismatch_data()
  g1 <- lm(y ~ g + x, dd$d)
  g2 <- lm(y ~ g + x, dd$d2)
  g3 <- lm(y ~ g, dd$d)
  tbl <- table_regression(list(g1, g2, g3))
  out <- capture.output(print(tbl))

  a <- .ref_mismatch_rows(out, "A")
  b <- .ref_mismatch_rows(out, "B")
  cc <- .ref_mismatch_rows(out, "C")
  expect_length(a, 1L)
  expect_length(b, 1L)
  expect_length(cc, 1L)
  expect_identical(
    order(c(
      grep("^\\s+A\\b", out),
      grep("^\\s+B\\b", out),
      grep("^\\s+C\\b", out)
    )),
    1:3
  )
  expect_false(any(grepl("[ABC] \\(ref\\.\\)", out)))
  # A: the reference of models 1 and 3, a coefficient of model 2.
  expect_length(gregexpr("(ref.)", a, fixed = TRUE)[[1L]], 2L)
  expect_match(a, .ref_mismatch_fmt(coef(g2)[["gA"]]), fixed = TRUE)
  # B: the reference of model 2 only.
  expect_length(gregexpr("(ref.)", b, fixed = TRUE)[[1L]], 1L)
  expect_match(b, .ref_mismatch_fmt(coef(g1)[["gB"]]), fixed = TRUE)
  expect_match(b, .ref_mismatch_fmt(coef(g3)[["gB"]]), fixed = TRUE)
  expect_false(grepl("(ref.)", cc, fixed = TRUE))

  # The typed body: the mark is a status and a display on the estimate
  # cell, the other cells of that model are absent.
  s <- as_structured(tbl)
  i <- which(s$body$.level == "B")
  expect_length(i, 1L)
  expect_identical(s$body$.row_role[[i]], "level")
  expect_identical(s$cell_status[["Model 2: B"]][[i]], "reference")
  expect_identical(s$col_meta[["Model 2: B"]]$display_cells[[i]], "(ref.)")
  expect_true(is.na(s$body[["Model 2: SE"]][[i]]))
  expect_identical(.struct_cell_status(s, "Model 2: SE")[[i]], "")
  expect_equal(s$body[["Model 1: B"]][[i]], coef(g1)[["gB"]], tolerance = 1e-10)
  expect_identical(.struct_cell_status(s, "Model 1: B")[[i]], "")

  # tidy() stays one row per coefficient and model, no reference rows.
  td <- broom::tidy(tbl)
  expect_identical(
    sort(td$term[td$model_id == "M1" & td$factor_term %in% "g"]),
    c("gB", "gC")
  )
  expect_identical(
    sort(td$term[td$model_id == "M2" & td$factor_term %in% "g"]),
    c("gA", "gC")
  )
})

test_that("the AME columns carry the mark of their own estimate cell", {
  withr::local_options(spicy.language = "en")
  dd <- .ref_mismatch_data()
  b1 <- glm(yb ~ g, binomial, dd$d)
  b2 <- glm(yb ~ g, binomial, dd$d2)
  out <- capture.output(print(table_regression(
    list(b1, b2),
    show_columns = c("b", "se", "ame", "ame_se")
  )))
  a <- .ref_mismatch_rows(out, "A")
  b <- .ref_mismatch_rows(out, "B")
  expect_length(a, 1L)
  expect_length(b, 1L)
  # Model 1's B and AME cells on A, model 2's on B.
  expect_match(a, "^\\s+A\\s+\\S\\s+\\(ref\\.\\)\\s+\\(ref\\.\\)\\s+-?\\d")
  expect_match(b, "\\(ref\\.\\)\\s+\\(ref\\.\\)\\s*$")
})

test_that("the mark follows the language and reference_label", {
  dd <- .ref_mismatch_data()
  m1 <- lm(y ~ sex, dd$d)
  m2 <- lm(y ~ sex, dd$d2)
  withr::local_options(spicy.language = "fr")
  out <- capture.output(print(table_regression(list(m1, m2))))
  expect_match(.ref_mismatch_rows(out, "Men"), "(r\u00e9f.)", fixed = TRUE)
  expect_false(any(grepl("Men (r\u00e9f.)", out, fixed = TRUE)))

  withr::local_options(spicy.language = "en")
  out <- capture.output(print(table_regression(
    list(m1, m2),
    reference_label = ", ref."
  )))
  men <- .ref_mismatch_rows(out, "Men")
  expect_match(men, "^\\s+Men\\s+\\S\\s+ref\\.\\s")
})

test_that("tinytable and Excel print the mark in the estimate cell", {
  withr::local_options(spicy.language = "en")
  dd <- .ref_mismatch_data()
  g1 <- lm(y ~ g, dd$d)
  g2 <- lm(y ~ g, dd$d2)

  skip_if_not_installed("tinytable")
  tt <- table_regression(list(g1, g2), output = "tinytable")
  # The phantoms of the cells (R/cells_rich.R) as padding.
  dat <- as.data.frame(lapply(tt@data, spicy:::.cell_marks_flat))
  a <- unlist(dat[trimws(dat[[1L]]) == "A", , drop = TRUE])
  b <- unlist(dat[trimws(dat[[1L]]) == "B", , drop = TRUE])
  # The string engines pad a numeric column to align its decimals.
  pad <- "[\\h\\v]"
  expect_identical(
    trimws(unname(a[2:4]), whitespace = pad),
    c("(ref.)", "", "")
  )
  expect_identical(
    trimws(unname(b[5:7]), whitespace = pad),
    c("(ref.)", "", "")
  )

  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(list(g1, g2), output = "excel", excel_path = f)
  x <- openxlsx2::read_xlsx(f, col_names = FALSE)
  ia <- which(x[[1L]] == "A")
  ib <- which(x[[1L]] == "B")
  expect_identical(x[[2L]][[ia]], "(ref.)")
  expect_true(is.na(x[[3L]][[ia]]))
  expect_identical(x[[5L]][[ib]], "(ref.)")
  expect_true(is.na(x[[6L]][[ib]]))
})

# The styles that move the reference off the rows: the cell says it, and
# the annotation or the note asserts nothing a model contradicts.
.ref_mismatch_three <- function() {
  dd <- .ref_mismatch_data()
  d3 <- dd$d
  d3$g <- stats::relevel(dd$d$g, "B")
  list(
    m1 = lm(y ~ sex + g, dd$d),
    m2 = lm(y ~ sex + g, transform(dd$d, sex = stats::relevel(sex, "Women"))),
    m3 = lm(y ~ sex + g, d3)
  )
}

test_that("annotation: no header annotation for a factor the models disagree on", {
  withr::local_options(spicy.language = "en")
  m <- .ref_mismatch_three()
  out <- capture.output(print(table_regression(
    list(m$m1, m$m2),
    reference_style = "annotation"
  )))
  # sex: two references, no annotation, the mark in the cells.
  expect_true(any(grepl("^ sex:\\s+\\S\\s*$", out)))
  expect_false(any(grepl("[ref: Men]", out, fixed = TRUE)))
  expect_match(.ref_mismatch_rows(out, "Men"), "(ref.)", fixed = TRUE)
  expect_match(.ref_mismatch_rows(out, "Women"), "(ref.)", fixed = TRUE)
  # g: one reference, its annotation kept, no reference row.
  expect_true(any(grepl("g: [ref: A]", out, fixed = TRUE)))
  expect_length(.ref_mismatch_rows(out, "A"), 0L)

  # Flat layout, three models: no "[vs ...]" on a factor they disagree on.
  out <- capture.output(print(table_regression(
    list(m$m1, m$m2, m$m3),
    reference_style = "annotation",
    factor_layout = "flat"
  )))
  expect_false(any(grepl("[vs ", out, fixed = TRUE)))
  expect_length(grep("(ref.)", out, fixed = TRUE), 4L)
})

test_that("footer: each reference followed by the models it belongs to", {
  withr::local_options(spicy.language = "en")
  m <- .ref_mismatch_three()
  note <- function(tbl) paste(capture.output(print(tbl)), collapse = " ")
  out <- note(table_regression(list(m$m1, m$m2), reference_style = "footer"))
  expect_match(
    out,
    nb("Reference categories: sex = Men (Model 1), Women (Model 2); g = A."),
    fixed = TRUE
  )
  out <- note(table_regression(
    list(m$m1, m$m2, m$m3),
    reference_style = "footer"
  ))
  expect_match(
    out,
    paste0(
      nb(
        "Reference categories: sex = Men (Model 1, Model 3), Women (Model 2); "
      ),
      nb("g = A (Model 1, Model 2), B (Model 3).")
    ),
    fixed = TRUE
  )
  # The models' own labels name them.
  out <- note(table_regression(
    list(Crude = m$m1, Adjusted = m$m2),
    reference_style = "footer"
  ))
  expect_match(out, nb("sex = Men (Crude), Women (Adjusted)"), fixed = TRUE)
  # A shared reference stays unattributed.
  out <- note(table_regression(list(m$m1, m$m1), reference_style = "footer"))
  expect_match(out, nb("Reference categories: sex = Men; g = A."), fixed = TRUE)

  withr::local_options(spicy.language = "fr")
  out <- note(table_regression(
    list(m$m1, m$m2, m$m3),
    reference_style = "footer"
  ))
  expect_match(
    out,
    paste0(
      nb("sex = Men (Mod\u00E8le 1, Mod\u00E8le 3), Women (Mod\u00E8le 2)"),
      nb("\u00A0; g = A (Mod\u00E8le 1, Mod\u00E8le 2), B (Mod\u00E8le 3).")
    ),
    fixed = TRUE
  )
  out <- capture.output(print(table_regression(
    list(m$m1, m$m2),
    reference_style = "annotation"
  )))
  expect_false(any(grepl("Men]", out, fixed = TRUE)))
  expect_match(.ref_mismatch_rows(out, "Men"), "(r\u00E9f.)", fixed = TRUE)
})
