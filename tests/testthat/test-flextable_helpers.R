test_that("spicy_fp_border returns an fp_border-compatible object", {
  border <- spicy:::spicy_fp_border(color = "black", width = 1)

  expect_s3_class(border, "fp_border")
  expect_equal(border$color, "black")
  expect_equal(border$width, 1)
  expect_equal(border$style, "solid")
})

test_that("a note of several lines takes one flextable footer line each", {
  skip_if_not_installed("flextable", "0.9.10")
  ft <- flextable::flextable(data.frame(a = 1))
  ft <- spicy:::.spicy_ft_attach_note(ft, "Note. First line.\nSecond line.")
  expect_identical(flextable::nrow_part(ft, "footer"), 2L)
  expect_identical(ft$footer$dataset[[2L, 1L]], "Second line.")
})

test_that("the gt minus sign rewrites the text columns and only them", {
  skip_if_not_installed("gt")
  # No text column after the stub: the table is left to gt.
  tbl <- gt::gt(data.frame(Variable = "a", b = -1.5))
  expect_identical(spicy:::.spicy_gt_minus_cells(tbl), tbl)
  # A text column gets the typographic minus in HTML.
  tbl <- gt::gt(data.frame(Variable = "a", b = "-1.5"))
  html <- gt::as_raw_html(
    spicy:::.spicy_gt_minus_cells(tbl),
    inline_css = FALSE
  )
  expect_match(html, "\u{2212}1.5", fixed = TRUE)
})

# ---- word_append: several tables in one .docx ------------------------------

.wa_skip <- function() {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
}

# The body of a .docx (its `word/document.xml`) as one string, without
# the revision ids officer stamps on each write.
.wa_xml <- function(path) {
  dir <- tempfile("docx")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  f <- utils::unzip(path, "word/document.xml", exdir = dir)
  x <- paste(
    readLines(f, encoding = "UTF-8", warn = FALSE),
    collapse = "\n"
  )
  gsub(" w:rsid[A-Za-z]*=\"[^\"]*\"", "", x)
}

# Each table of the body, as XML.
.wa_tables <- function(path) {
  x <- .wa_xml(path)
  regmatches(x, gregexpr("(?s)<w:tbl[ >].*?</w:tbl>", x, perl = TRUE))[[1L]]
}

# Start positions of a pattern in the body.
.wa_at <- function(path, pattern) {
  at <- gregexpr(pattern, .wa_xml(path), perl = TRUE)[[1L]]
  if (at[1L] == -1L) integer(0) else as.integer(at)
}

# The SEQ field of each caption: the runs from its begin to its end mark.
.wa_fields <- function(path) {
  x <- .wa_xml(path)
  regmatches(
    x,
    gregexpr(
      "(?s)<w:fldChar w:fldCharType=\"begin\".*?w:fldCharType=\"end\"[^>]*/>",
      x,
      perl = TRUE
    )
  )[[1L]]
}

.wa_cont <- function(...) {
  suppressMessages(table_continuous(
    sochealth,
    select = c(bmi, age),
    by = sex,
    output = "word",
    ...
  ))
}
.wa_cat <- function(...) {
  suppressMessages(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "word",
    ...
  ))
}
.wa_reg <- function(...) {
  table_regression(
    lm(bmi ~ age + sex, data = sochealth),
    output = "word",
    ...
  )
}

test_that("word_append adds tables of three families to one document", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "tables.docx")
  solo <- file.path(dir, "solo.docx")
  .wa_cont(word_path = solo)
  .wa_cont(word_path = p)
  expect_identical(.wa_cat(word_path = p, word_append = TRUE), p)
  expect_identical(.wa_reg(word_path = p, word_append = TRUE), p)

  # Three tables, in the order written; the first is the table written
  # alone, unchanged by the two writes after it.
  tbl <- .wa_tables(p)
  expect_length(tbl, 3L)
  expect_length(.wa_tables(solo), 1L)
  expect_identical(tbl[[1L]], .wa_tables(solo)[[1L]])

  # A page break before each table added, none before the first.
  at_tbl <- .wa_at(p, "<w:tbl[ >]")
  at_br <- .wa_at(p, "<w:br w:type=\"page\"/>")
  expect_length(at_tbl, 3L)
  expect_length(at_br, 2L)
  expect_true(at_tbl[1L] < at_br[1L])
  expect_true(at_br[1L] < at_tbl[2L])
  expect_true(at_tbl[2L] < at_br[2L])
  expect_true(at_br[2L] < at_tbl[3L])

  # Each table has its caption right above it, and each caption the same
  # SEQ field as a table written alone: no number stored in the file, so
  # Word numbers them 1, 2, 3.
  s <- officer::docx_summary(officer::read_docx(p))
  tc <- s[s$content_type == "table cell", ]
  cap <- s$doc_index[
    s$content_type == "paragraph" & s$style_name %in% "Table Caption"
  ]
  first_cell <- vapply(split(tc$doc_index, tc$table_index), min, integer(1))
  expect_length(cap, 3L)
  expect_identical(as.integer(cap + 1L), unname(first_cell))
  fields <- .wa_fields(p)
  expect_length(fields, 3L)
  expect_length(.wa_fields(solo), 1L)
  expect_identical(unique(fields), .wa_fields(solo))
  # No cached result in any of the three fields (their begin marks are
  # counted above, from the same XML).
  expect_length(.wa_at(p, "fldCharType=\"begin\""), 3L)
  expect_length(.wa_at(p, "fldCharType=\"separate\""), 0L)

  # Each table keeps its note: the last row of each holds text.
  last_row <- vapply(
    split(tc, tc$table_index),
    function(t) paste(t$text[t$row_id == max(t$row_id)], collapse = ""),
    character(1)
  )
  expect_length(last_row, 3L)
  expect_true(all(nzchar(last_row)))
})

test_that("word_append keeps a regression table as it was written", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "reg.docx")
  .wa_reg(word_path = p)
  before <- .wa_tables(p)
  expect_length(before, 1L)
  .wa_cont(word_path = p, word_append = TRUE)
  .wa_reg(word_path = p, word_append = TRUE)
  after <- .wa_tables(p)
  expect_length(after, 3L)
  # Repeated header, rows kept whole, widths and footer: the same XML.
  expect_identical(after[[1L]], before[[1L]])
  expect_identical(after[[3L]], before[[1L]])
})

test_that("word_append = FALSE replaces the file, TRUE creates a missing one", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  .wa_cont(word_path = p)
  .wa_cat(word_path = p, word_append = TRUE)
  .wa_cat(word_path = p)
  expect_length(.wa_tables(p), 1L)

  q <- file.path(dir, "new.docx")
  r <- file.path(dir, "ref.docx")
  expect_no_condition(.wa_cat(word_path = q, word_append = TRUE))
  .wa_cat(word_path = r)
  expect_length(.wa_tables(q), 1L)
  expect_length(.wa_tables(r), 1L)
  expect_length(.wa_at(q, "<w:br w:type=\"page\"/>"), 0L)
  expect_identical(.wa_xml(q), .wa_xml(r))
})

test_that("word_append ignores a template once the file exists", {
  .wa_skip()
  dir <- withr::local_tempdir()
  tpl <- file.path(dir, "template.docx")
  print(officer::read_docx(), target = tpl)
  p <- file.path(dir, "t.docx")
  # The first write reads the template, silently.
  expect_no_warning(
    .wa_cont(word_path = p, word_template = tpl, word_append = TRUE),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    .wa_cat(word_path = p, word_template = tpl, word_append = TRUE),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    .wa_reg(word_path = p, word_template = tpl, word_append = TRUE),
    class = "spicy_ignored_arg"
  )
  expect_length(.wa_tables(p), 3L)
})

test_that("word_append adds a stacked regression table and a table_stack()", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  m1 <- lm(bmi ~ age, data = sochealth)
  m2 <- lm(bmi ~ age + sex, data = sochealth)
  .wa_cat(word_path = p)
  table_regression(
    list(m1, m2),
    layout = "stacked",
    output = "word",
    word_path = p,
    word_append = TRUE
  )
  table_stack(
    table_regression(m1),
    table_regression(m2),
    output = "word",
    word_path = p,
    word_append = TRUE
  )
  expect_length(.wa_tables(p), 3L)
  expect_length(.wa_at(p, "<w:br w:type=\"page\"/>"), 2L)
})

test_that("word_append reaches table_regression_outcomes() through `...`", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  .wa_cat(word_path = p)
  table_regression_outcomes(
    sochealth,
    outcomes = c(wellbeing_score, bmi),
    exposure = age,
    covariates = sex,
    output = "word",
    word_path = p,
    word_append = TRUE
  )
  expect_length(.wa_tables(p), 2L)
})

test_that("word_append must be TRUE or FALSE", {
  .wa_skip()
  dir <- withr::local_tempdir()
  p <- file.path(dir, "t.docx")
  m <- lm(bmi ~ age, data = sochealth)
  for (bad in list("yes", NA, c(TRUE, TRUE), 1)) {
    expect_error(
      .wa_cont(word_path = p, word_append = bad),
      class = "spicy_invalid_input"
    )
    expect_error(
      .wa_cat(word_path = p, word_append = bad),
      class = "spicy_invalid_input"
    )
    expect_error(
      suppressMessages(table_categorical(
        sochealth,
        select = smoking,
        output = "word",
        word_path = p,
        word_append = bad
      )),
      class = "spicy_invalid_input"
    )
    expect_error(
      suppressMessages(table_continuous_lm(
        sochealth,
        select = bmi,
        by = sex,
        output = "word",
        word_path = p,
        word_append = bad
      )),
      class = "spicy_invalid_input"
    )
    expect_error(
      .wa_reg(word_path = p, word_append = bad),
      class = "spicy_invalid_input"
    )
  }
  expect_false(file.exists(p))
})
