# Six defects of the stack, the Word outputs and the table of outcomes,
# found by the visual check before 0.15.0.

stack_cat_cont <- function(style = NULL, ...) {
  table_stack(
    Characteristics = table_categorical(
      sochealth,
      select = c(smoking, education),
      by = sex,
      style = style
    ),
    Measures = table_continuous(
      sochealth,
      select = c(age, bmi),
      by = sex,
      style = style
    ),
    ...
  )
}

kwn <- function(ft, part) ft[[part]]$styles$pars$keep_with_next$data[, 1L]

# The body of a .docx, as Word reads it.
unz_document <- function(path) {
  dir <- withr::local_tempdir()
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  paste(
    readLines(
      file.path(dir, "word", "document.xml"),
      encoding = "UTF-8",
      warn = FALSE
    ),
    collapse = ""
  )
}

# ---- 1. Word: headings kept with their rows, no header over another panel ----

test_that("a stack in Word keeps each heading with its rows and repeats no header", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  st <- stack_cat_cont()
  ft <- stack_cat_cont(output = "flextable")
  role <- attr(st, "structured")$body$.row_role
  body <- kwn(ft, "body")
  expect_length(body, nrow(st))
  # The label rows ("Characteristics:", "smoking", "Measures:") and the
  # header rows of the continuous panel keep with the next row.
  heading <- role %in% c("factor_header", "header")
  expect_true(all(body[heading]))
  expect_false(any(body[!heading][-sum(!heading)]))
  # The last row keeps with the note, the note lines with each other.
  expect_true(body[[length(body)]])
  expect_true(all(kwn(ft, "header")))
  foot <- kwn(ft, "footer")
  expect_false(foot[[length(foot)]])
  # The header of the first panel is not repeated over the second.
  expect_false(ft$properties$opts_word$repeat_headers)
  # The other properties are kept.
  expect_identical(ft$properties$layout, "fixed")
  expect_false(is.null(ft$properties$opts_html$scroll))
})

test_that("a flextable that keeps its properties otherwise still gives the table", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  st <- stack_cat_cont()
  ft <- stack_cat_cont(output = "flextable")
  called <- FALSE
  local_mocked_bindings(
    set_table_properties = function(...) {
      called <<- TRUE
      stop("another shape")
    },
    .package = "flextable"
  )
  out <- .reg_ft_keep_headings(ft, st)
  expect_true(called)
  expect_s3_class(out, "flextable")
  expect_identical(out$properties, ft$properties)
})

test_that("a stack whose panels share one header still repeats it", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  st <- table_stack(
    Women = table_regression(lm(
      bmi ~ age,
      data = sochealth,
      subset = sex == "Female"
    )),
    Men = table_regression(lm(
      bmi ~ age,
      data = sochealth,
      subset = sex == "Male"
    ))
  )
  expect_length(attr(st, "header_rows"), 0L)
  ft <- table_stack(
    Women = table_regression(lm(
      bmi ~ age,
      data = sochealth,
      subset = sex == "Female"
    )),
    Men = table_regression(lm(
      bmi ~ age,
      data = sochealth,
      subset = sex == "Male"
    )),
    output = "flextable"
  )
  expect_true(ft$properties$opts_word$repeat_headers)
  expect_true(all(kwn(ft, "header")))
})

test_that("a table alone in Word keeps its header and its note with the body", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  check <- function(ft) {
    body <- kwn(ft, "body")
    expect_true(all(kwn(ft, "header")))
    expect_true(body[[length(body)]])
    foot <- kwn(ft, "footer")
    expect_false(foot[[length(foot)]])
    expect_true(ft$properties$opts_word$repeat_headers)
  }
  check(table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "flextable"
  ))
  check(table_categorical(sochealth, select = smoking, output = "flextable"))
  check(table_continuous(
    sochealth,
    select = c(age, bmi),
    by = sex,
    output = "flextable"
  ))
  check(table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    output = "flextable"
  ))
  # A regression table: each block heading keeps with its first row.
  m <- lm(wellbeing_score ~ age + education, data = sochealth)
  ft <- table_regression(m, output = "flextable")
  check(ft)
  role <- attr(table_regression(m), "structured")$body$.row_role
  expect_true(all(kwn(ft, "body")[role == "factor_header"]))
  # A table with no note: only the header keeps with the body.
  ft <- table_continuous(
    sochealth,
    select = age,
    note = FALSE,
    output = "flextable"
  )
  expect_true(all(kwn(ft, "header")))
  expect_false(any(kwn(ft, "body")))
})

test_that("a stack written to Word turns off the repeated header in the file", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  path <- withr::local_tempfile(fileext = ".docx")
  stack_cat_cont(output = "word", word_path = path)
  doc <- unz_document(path)
  expect_false(grepl("<w:tblHeader", doc, fixed = TRUE))
  expect_true(grepl("<w:keepNext", doc, fixed = TRUE))
})

# ---- 2. Console: the bounds of an interval stay in one block ----------------

test_that("a stack split by width keeps LL and UL under their interval", {
  skip_on_cran()
  skip_if_not_installed("withr")
  st <- stack_cat_cont()
  for (w in c(58L, 77L, 80L, 85L)) {
    withr::local_options(width = w)
    out <- capture.output(print(st))
    hdr <- grep("\\bLL\\b|\\bUL\\b", out, value = TRUE)
    expect_true(
      all(grepl("\\bLL\\b", hdr) & grepl("\\bUL\\b", hdr)),
      label = paste("LL and UL together at width", w)
    )
  }
})

test_that("the groups a split keeps together merge where they overlap", {
  skip_on_cran()
  skip_if_not_installed("withr")
  withr::local_options(width = 80)
  expect_identical(
    ascii_split_units(
      list(Female = 2:3, Male = 4:5, Total = 6:7),
      list(
        list(row = 12L, spans = list(`95% CI` = 7:8), unit = TRUE),
        list(row = 3L, spans = list(m = 2:9), rule = FALSE)
      )
    ),
    list(2:3, 4:5, 6:8)
  )
  expect_identical(ascii_split_units(NULL), list())
})

# ---- 3. No title, no caption ------------------------------------------------

test_that("a stack or a table without a title has no caption in tinytable", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  tt <- stack_cat_cont(output = "tinytable")
  expect_null(tt@caption)
  expect_false(grepl("caption", tinytable::save_tt(tt, "latex"), fixed = TRUE))
  expect_false(grepl("caption", tinytable::save_tt(tt, "typst"), fixed = TRUE))
  m <- lm(wellbeing_score ~ age, data = sochealth)
  expect_null(table_regression(m, title = FALSE, output = "tinytable")@caption)
  expect_identical(
    stack_cat_cont(title = "Sample", output = "tinytable")@caption,
    "Sample"
  )
})

# ---- 4. The Word caption in the language of the table -----------------------

test_that("the Word caption takes the label and the colon of the language", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  ft <- flextable::flextable(data.frame(x = 1))
  withr::local_options(spicy.language = "fr")
  cap <- .spicy_ft_word_caption(ft, "Variables")$caption$autonum
  expect_identical(cap$pre_label, "Tableau ")
  expect_identical(cap$post_label, "\u00A0: ")
  withr::local_options(spicy.language = "en")
  cap <- .spicy_ft_word_caption(ft, "Variables")$caption$autonum
  expect_identical(cap$pre_label, "Table ")
  expect_identical(cap$post_label, ": ")
})

test_that("a French table written to Word is captioned 'Tableau 1 :'", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  withr::local_options(spicy.language = "fr")
  path <- withr::local_tempfile(fileext = ".docx")
  table_continuous_lm(
    sochealth,
    select = bmi,
    by = sex,
    output = "word",
    word_path = path
  )
  doc <- unz_document(path)
  expect_true(grepl(">Tableau <", doc, fixed = TRUE))
  expect_true(grepl("\u00A0: <", doc, fixed = TRUE))
  expect_false(grepl(">Table <", doc, fixed = TRUE))
})

# ---- 5. Console: the p of a table of outcomes is "p" ------------------------

test_that("a split table of outcomes heads its p column 'p', not 'p (Estimate)'", {
  skip_on_cran()
  skip_if_not_installed("withr")
  oc <- table_regression_outcomes(
    sochealth,
    outcomes = c(wellbeing_score, bmi, smoking),
    exposure = age,
    covariates = sex,
    family = list(smoking = binomial()),
    exponentiate = TRUE,
    labels = TRUE
  )
  withr::local_options(width = 70)
  out <- capture.output(print(oc))
  expect_false(any(grepl("p (Estimate)", out, fixed = TRUE)))
  expect_true(any(grepl("^ Outcome +\\S +p +$", out)))
  # A table whose carrier names a measure still names it.
  uv <- table_regression_uv(
    sochealth,
    outcome = wellbeing_score,
    predictors = c(age, bmi, sex)
  )
  withr::local_options(width = 50)
  expect_true(any(grepl("p (B)", capture.output(print(uv)), fixed = TRUE)))
})

# ---- 6. A note does not repeat the n the header shows -----------------------

test_that("under a style that heads the groups with their n, the note says N once", {
  skip_on_cran()
  skip_if_not_installed("withr")
  withr::local_options(spicy.language = "en")
  st <- stack_cat_cont(style = "jama")
  note <- attr(st, "note")
  expect_false(grepl("Female (n", note, fixed = TRUE))
  expect_false(grepl("Measures: N", note, fixed = TRUE))
  expect_identical(
    lengths(regmatches(note, gregexpr("N\u00A0=\u00A01200", note))),
    1L
  )
  # The same panels under the default style keep the groups in the note.
  expect_true(grepl(
    "Female (n\u00A0=\u00A0620)",
    attr(stack_cat_cont(), "note"),
    fixed = TRUE
  ))
})

test_that("a panel whose groups count otherwise keeps them in the note", {
  skip_on_cran()
  skip_if_not_installed("withr")
  withr::local_options(spicy.language = "en")
  st <- table_stack(
    Characteristics = table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      style = "jama"
    ),
    Measures = table_continuous(
      sochealth[-(1:10), ],
      select = age,
      by = sex,
      style = "jama"
    )
  )
  note <- attr(st, "note")
  expect_true(grepl("Measures: N\u00A0=\u00A01190: ", note, fixed = TRUE))
})
