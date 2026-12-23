# The Word table tinytable writes itself since 0.20.0, in a knit to Word
# and for `save_tt(x, "table.docx")`: spicy sets in it what it sets in the
# other outputs.

.tw_xml <- function(tt) {
  paste(tinytable::save_tt(tt, output = "docx"), collapse = "\n")
}
.tw_note <- function(xml) sub("(?s).*</w:tbl>", "", xml, perl = TRUE)
.tw_text <- function(x) paste0("<w:t xml:space=\"preserve\">", x, "</w:t>")
.tw_fit <- function() {
  lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
}

test_that("a Word table prints the minus sign, the superscripts and the merges", {
  skip_on_cran()
  skip_if_not_installed("tinytable", "0.20.0")
  minus <- intToUtf8(0x2212)
  build <- function(...) {
    table_regression(
      .tw_fit(),
      output = "tinytable",
      stars = c(a = 0.05, b = 0.01),
      outcome_labels = "Wellbeing",
      ...
    )
  }
  xml <- .tw_xml(build())
  expect_match(xml, paste0(minus, "1.72"), fixed = TRUE)
  expect_no_match(xml, "[>\u2007]-[0-9]")
  sup <- paste0("<w:vertAlign w:val=\"superscript\"/></w:rPr>", .tw_text("b"))
  expect_match(xml, sup, fixed = TRUE)
  expect_no_match(xml, "^b^", fixed = TRUE)
  # In the legend of the note too.
  expect_match(.tw_note(xml), sup, fixed = TRUE)
  # "95% CI" over LL and UL, the outcome over the five columns.
  span <- function(n, text) {
    sprintf("<w:gridSpan w:val=\"%d\"/>(?:(?!</w:tc>).)*%s", n, text)
  }
  expect_match(xml, span(2L, "95% CI"), perl = TRUE)
  expect_match(xml, span(5L, "Wellbeing"), perl = TRUE)
  ascii <- .tw_xml(build(style = spicy_style(minus_sign = "ascii")))
  expect_no_match(ascii, minus, fixed = TRUE)
  expect_match(ascii, "-1.72", fixed = TRUE)
  # A group over its n and %, the label of a variable over the groups.
  tc <- .tw_xml(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "tinytable"
  ))
  expect_match(tc, span(2L, "Female"), perl = TRUE)
  expect_match(tc, span(7L, "smoking"), perl = TRUE)
})

test_that("the note of a Word table: italic lead-in, its lines, its size", {
  skip_on_cran()
  skip_if_not_installed("tinytable", "0.20.0")
  build <- function(...) {
    table_regression(.tw_fit(), output = "tinytable", stars = TRUE, ...)
  }
  tt <- build(note_add = "Costs in $5 and $6 for a_b.")
  note <- .tw_note(.tw_xml(tt))
  expect_match(
    note,
    paste0("<w:rPr><w:i/><w:sz w:val=\"20\"/></w:rPr>", .tw_text("Note.")),
    fixed = TRUE
  )
  # As typed: no math, no emphasis.
  expect_match(note, "Costs in $5 and $6 for a_b.", fixed = TRUE)
  expect_no_match(note, "<m:oMath", fixed = TRUE)
  # The legend of the stars is a paragraph of its own.
  expect_length(gregexpr("<w:p>", note, fixed = TRUE)[[1L]], 2L)
  # Every run has the size.
  n <- function(x) lengths(regmatches(note, gregexpr(x, note, fixed = TRUE)))
  expect_identical(n("<w:r>"), n("<w:sz w:val=\"20\"/>"))
  # The size of the body cells is followed, a size set on the note kept.
  small <- tinytable::style_tt(tt, fontsize = 0.5)
  expect_match(.tw_note(.tw_xml(small)), "<w:sz w:val=\"10\"/>", fixed = TRUE)
  own <- tinytable::style_tt(tt, i = "notes", fontsize = 2)
  own <- .tw_note(.tw_xml(own))
  expect_match(own, "<w:sz w:val=\"44\"/>", fixed = TRUE)
  expect_no_match(own, "<w:sz w:val=\"20\"/>", fixed = TRUE)
  withr::with_options(
    list(spicy.note_style = "none"),
    expect_no_match(.tw_note(.tw_xml(tt)), "<w:sz ", fixed = TRUE)
  )
  # A raw segment is read as markdown.
  raw <- .tw_note(.tw_xml(build(note_add = I("See **this**."))))
  expect_match(
    raw,
    paste0("<w:rPr><w:b/><w:sz w:val=\"20\"/></w:rPr>", .tw_text("this")),
    fixed = TRUE
  )
})

test_that("a knit to Word holds the table save_tt() writes", {
  skip_on_cran()
  skip_if_not_installed("tinytable", "0.20.0")
  skip_if_not_installed("knitr")
  tt <- table_regression(.tw_fit(), output = "tinytable")
  withr::local_options(knitr.in.progress = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = NULL), add = TRUE)
  out <- paste(as.character(knitr::knit_print(tt)), collapse = "\n")
  expect_match(out, "```{=openxml}", fixed = TRUE)
  flat <- function(x) gsub("\\s+", " ", x)
  expect_match(flat(out), flat(.tw_xml(tt)), fixed = TRUE)
})

test_that("the grid of a Word table follows the text of its columns", {
  skip_on_cran()
  skip_if_not_installed("tinytable", "0.20.0")
  grid <- function(tt) {
    m <- regmatches(tt, gregexpr("<w:gridCol w:w=\"[0-9]+\"/>", tt))[[1L]]
    as.integer(gsub("[^0-9]", "", m))
  }
  tt <- table_categorical(
    sochealth,
    select = c(smoking, physical_activity),
    by = education,
    output = "tinytable"
  )
  w <- grid(.tw_xml(tt))
  expect_length(w, 11L)
  expect_equal(sum(w), 9360, tolerance = 1e-3)
  # "(Missing)" with its indent, "69.6" and "V" (".14"): in proportion.
  # "physical_activity" spans the groups and sizes nothing.
  chars <- function(n) 216 + 130 * n
  expect_equal(w[[3L]] / w[[11L]], chars(4) / chars(3), tolerance = 5e-3)
  expect_equal(
    w[[1L]] / w[[3L]],
    (chars(9) + 220) / chars(4),
    tolerance = 5e-3
  )
  # A long label takes the room the words leave, and no number breaks.
  long <- tt
  long@names[[1L]] <- strrep("word ", 40L)
  l <- grid(.tw_xml(long))
  expect_equal(sum(l), 9360, tolerance = 1e-3)
  expect_equal(l[[3L]], chars(4), tolerance = 5e-3)
  # Words wider than the page: shared in proportion.
  long@names[[2L]] <- strrep("x", 200L)
  l <- grid(.tw_xml(long))
  expect_equal(sum(l), 9360, tolerance = 1e-3)
  expect_equal(l[[3L]] / l[[11L]], chars(4) / chars(3), tolerance = 2e-2)
  # A width set by the user is kept.
  set <- tt
  set@width <- 1
  expect_length(unique(grid(.tw_xml(set))), 1L)
})

test_that("a string without a Word table is left as it is", {
  skip_on_cran()
  expect_identical(spicy:::.spicy_tt_note_docx_size("x"), "x")
  expect_identical(
    spicy:::.spicy_tt_docx_grid("x", "a", data.frame(a = "b")),
    "x"
  )
})
