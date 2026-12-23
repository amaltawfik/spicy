# ---- file: the table written by the tinytable engine -----------------------

.tf_read <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
# tinytable draws random ids for the html page and its styles.
.tf_norm <- function(x) gsub("[a-z0-9]{20}", "ID", x)
.tf_model <- function() {
  d <- sochealth
  d$body_mass_ix <- d$bmi
  lm(wellbeing_score ~ body_mass_ix + sex + age, data = d)
}
# The markdown a knit to Word gives for `tt`: the reference of a `.md`
# file. tinytable 0.20.0 writes a Word table there, unless asked for
# markdown.
.tf_knit_md <- function(tt) {
  withr::local_options(
    knitr.in.progress = TRUE,
    tinytable_print_output = "markdown"
  )
  knitr::opts_knit$set(rmarkdown.pandoc.to = "docx")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = NULL), add = TRUE)
  paste(as.character(knitr::knit_print(tt)), collapse = "\n")
}

test_that("file writes what save_tt() writes for .tex and .typ", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m <- .tf_model()
  tt <- table_regression(m, output = "tinytable")
  for (ext in c("tex", "typ", "TeX")) {
    f <- file.path(dir, paste0("t.", ext))
    ref <- file.path(dir, paste0("ref.", tolower(ext)))
    res <- withVisible(table_regression(m, file = f))
    expect_false(res$visible, label = ext)
    expect_identical(res$value, f, label = ext)
    tinytable::save_tt(tt, ref, overwrite = TRUE)
    expect_identical(
      .tf_norm(.tf_read(f)),
      .tf_norm(.tf_read(ref)),
      label = ext
    )
  }
  # `output = "tinytable"` with `file` writes the same file.
  g <- file.path(dir, "g.typ")
  expect_identical(table_regression(m, output = "tinytable", file = g), g)
  expect_identical(.tf_read(g), .tf_read(file.path(dir, "t.typ")))
})

test_that("a .html file is a page that loads nothing from the web", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m <- .tf_model()
  f <- file.path(dir, "t.HTML")
  res <- withVisible(table_regression(m, file = f))
  expect_false(res$visible)
  expect_identical(res$value, f)
  page <- .tf_read(f)
  # No script or style sheet from a CDN: both are in the file.
  expect_false(grepl("(src|href)=\"https?://", page))
  expect_false(grepl("cdn.jsdelivr.net", page, fixed = TRUE))
  expect_match(page, "createTableFunctions", fixed = TRUE)
  # The table itself is the one save_tt() writes.
  ref <- file.path(dir, "ref.html")
  tinytable::save_tt(table_regression(m, output = "tinytable"), ref)
  table_of <- function(x) {
    sub("(?s).*?(<table.*</table>).*", "\\1", .tf_norm(x), perl = TRUE)
  }
  expect_identical(table_of(page), table_of(.tf_read(ref)))
  expect_match(.tf_read(ref), "cdn.jsdelivr.net", fixed = TRUE)
})

test_that("a .md file holds the markdown of a document, not the console grid", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("knitr")
  dir <- withr::local_tempdir()
  m <- .tf_model()
  f <- file.path(dir, "t.md")
  table_regression(m, file = f, note_add = "Data: a_b_c survey.")
  tt <- table_regression(
    m,
    output = "tinytable",
    note_add = "Data: a_b_c survey."
  )
  md <- .tf_read(f)
  expect_identical(trimws(md), trimws(.tf_knit_md(tt)))
  expect_match(md, "*Note.*", fixed = TRUE)
  expect_match(md, "body\\_mass\\_ix", fixed = TRUE)
  expect_match(md, "\\<.001", fixed = TRUE)
  expect_match(md, intToUtf8(0x2212), fixed = TRUE)
  # The writer leaves no state behind: the console grid is unchanged.
  expect_false(spicy:::.spicy_tt_state$md_document)
  ref <- file.path(dir, "ref.md")
  tinytable::save_tt(tt, ref)
  expect_false(grepl("*Note.*", .tf_read(ref), fixed = TRUE))
  # A descriptive table too.
  g <- file.path(dir, "c.md")
  suppressMessages(table_continuous(
    sochealth,
    select = bmi,
    by = sex,
    file = g
  ))
  tc <- suppressMessages(table_continuous(
    sochealth,
    select = bmi,
    by = sex,
    output = "tinytable"
  ))
  expect_identical(trimws(.tf_read(g)), trimws(.tf_knit_md(tc)))
})

test_that("file is refused, by class, where it writes nothing", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m <- lm(bmi ~ age, data = sochealth)
  bad_file <- list(
    NA_character_,
    "",
    c("a.html", "b.html"),
    1,
    file.path(dir, "t.docx"),
    file.path(dir, "t.xlsx"),
    file.path(dir, "t.pdf"),
    file.path(dir, "noext"),
    file.path(dir, "nodir", "t.html")
  )
  for (f in bad_file) {
    expect_error(
      table_regression(m, file = f),
      class = "spicy_invalid_file"
    )
    expect_error(
      suppressMessages(table_categorical(
        sochealth,
        select = smoking,
        file = f
      )),
      class = "spicy_invalid_file"
    )
  }
  for (o in c("data.frame", "long", "gt", "flextable", "excel", "word")) {
    expect_error(
      table_regression(m, output = o, file = file.path(dir, "t.html")),
      class = "spicy_invalid_file"
    )
  }
  expect_error(
    table_stack(
      table_regression(m),
      table_regression(m),
      output = "gt",
      file = file.path(dir, "t.html")
    ),
    class = "spicy_invalid_file"
  )
  expect_length(list.files(dir), 0L)
})

test_that("file replaces a file there, and refuses one it cannot write", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m <- lm(bmi ~ age, data = sochealth)
  f <- file.path(dir, "t.tex")
  writeLines("old", f)
  table_regression(m, file = f)
  expect_match(.tf_read(f), "talltblr", fixed = TRUE)
  Sys.chmod(f, "0444")
  withr::defer(Sys.chmod(f, "0666"))
  skip_if(file.access(f, 2L) == 0L, "the read-only file is writable")
  err <- expect_error(
    table_regression(m, file = f),
    class = "spicy_file_locked"
  )
  # The error names the function called, not the engine, and Excel is
  # named for a workbook only.
  expect_identical(as.character(err$call[[1L]]), "table_regression")
  expect_match(conditionMessage(err), "Close it in the program", fixed = TRUE)
  expect_false(grepl("Excel", conditionMessage(err), fixed = TRUE))
  # Refused before the table is built, by every family.
  expect_error(
    suppressMessages(table_continuous(
      sochealth,
      select = no_such_column,
      file = f
    )),
    class = "spicy_file_locked"
  )
})

test_that("file reaches every route of the regression tables", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m1 <- lm(bmi ~ age, data = sochealth)
  m2 <- lm(bmi ~ age + sex, data = sochealth)
  paths <- file.path(dir, c("uv.typ", "oc.typ", "st.typ", "sk.typ"))
  res <- list(
    withVisible(suppressMessages(table_regression_uv(
      sochealth,
      outcome = bmi,
      predictors = c(age, sex),
      file = paths[[1L]]
    ))),
    withVisible(suppressMessages(table_regression_outcomes(
      sochealth,
      outcomes = c(wellbeing_score, bmi),
      exposure = age,
      covariates = sex,
      file = paths[[2L]]
    ))),
    withVisible(table_stack(
      table_regression(m1),
      table_regression(m2),
      file = paths[[3L]]
    )),
    withVisible(table_regression(
      list(m1, m2),
      layout = "stacked",
      file = paths[[4L]]
    ))
  )
  for (i in seq_along(paths)) {
    expect_false(res[[i]]$visible, label = paths[[i]])
    expect_identical(res[[i]]$value, paths[[i]])
    expect_true(file.exists(paths[[i]]))
  }
  ref <- file.path(dir, "ref.typ")
  tinytable::save_tt(
    table_stack(
      table_regression(m1),
      table_regression(m2),
      output = "tinytable"
    ),
    ref
  )
  expect_identical(.tf_read(paths[[3L]]), .tf_read(ref))
})

test_that("file writes a table of each descriptive family", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  q <- function(e) suppressMessages(suppressWarnings(e))
  calls <- list(
    table_categorical = function(...) {
      table_categorical(sochealth, select = smoking, by = sex, ...)
    },
    table_continuous = function(...) {
      table_continuous(sochealth, select = bmi, by = sex, ...)
    },
    table_continuous_lm = function(...) {
      table_continuous_lm(sochealth, select = bmi, by = sex, ...)
    },
    table_outcome = function(...) {
      table_outcome(sochealth, bmi, select = sex, ...)
    },
    table_multiresponse = function(...) {
      table_multiresponse(
        sochealth,
        select = tidyselect::starts_with("info_"),
        ...
      )
    },
    table_battery = function(...) {
      table_battery(sochealth, select = tidyselect::starts_with("info_"), ...)
    }
  )
  if (
    requireNamespace("survey", quietly = TRUE) &&
      utils::packageVersion("survey") >= "4.5"
  ) {
    des <- survey::svydesign(ids = ~1, weights = ~weight, data = sochealth)
    calls$table_categorical_svy <- function(...) {
      table_categorical_svy(des, select = smoking, by = sex, ...)
    }
    calls$table_continuous_svy <- function(...) {
      table_continuous_svy(des, select = bmi, by = sex, ...)
    }
    calls$table_outcome_svy <- function(...) {
      table_outcome_svy(des, bmi, select = sex, ...)
    }
    calls$table_battery_svy <- function(...) {
      table_battery_svy(des, select = tidyselect::starts_with("info_"), ...)
    }
  }
  for (fn in names(calls)) {
    f <- file.path(dir, paste0(fn, ".typ"))
    ref <- file.path(dir, paste0(fn, "-ref.typ"))
    res <- withVisible(q(calls[[fn]](file = f)))
    expect_false(res$visible, label = fn)
    expect_identical(res$value, f, label = fn)
    tinytable::save_tt(q(calls[[fn]](output = "tinytable")), ref)
    expect_identical(.tf_read(f), .tf_read(ref), label = fn)
  }
  # The one-way categorical table has its own tinytable route.
  f <- file.path(dir, "oneway.typ")
  ref <- file.path(dir, "oneway-ref.typ")
  q(table_categorical(sochealth, select = smoking, file = f))
  tinytable::save_tt(
    q(table_categorical(sochealth, select = smoking, output = "tinytable")),
    ref
  )
  expect_identical(.tf_read(f), .tf_read(ref))
})

test_that("the .md writer gives back the state it found, error or not", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  state <- spicy:::.spicy_tt_state
  tt <- table_regression(lm(bmi ~ age, data = sochealth), output = "tinytable")
  # An error raised while tinytable writes the file.
  broken <- tinytable::style_tt(tt, finalize = function(x) stop("boom"))
  expect_false(state$md_document)
  expect_error(spicy:::.spicy_tt_file(broken, file.path(dir, "a.md")), "boom")
  expect_false(state$md_document)
  # Entered with the flag up (a nested write), it is left up.
  state$md_document <- TRUE
  withr::defer(state$md_document <- FALSE)
  spicy:::.spicy_tt_file(tt, file.path(dir, "b.md"))
  expect_true(state$md_document)
  expect_error(spicy:::.spicy_tt_file(broken, file.path(dir, "c.md")), "boom")
  expect_true(state$md_document)
})

test_that("an argument of another output is ignored in the name of `file`", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  dir <- withr::local_tempdir()
  m <- lm(bmi ~ age, data = sochealth)
  w <- expect_warning(
    table_regression(
      m,
      file = file.path(dir, "t.html"),
      excel_path = file.path(dir, "t.xlsx")
    ),
    class = "spicy_ignored_arg"
  )
  expect_match(
    conditionMessage(w),
    "`excel_path` is ignored when `file` is given",
    fixed = TRUE
  )
  w <- expect_warning(
    suppressMessages(table_continuous(
      sochealth,
      select = bmi,
      file = file.path(dir, "c.html"),
      word_append = TRUE
    )),
    class = "spicy_ignored_arg"
  )
  expect_match(conditionMessage(w), "when `file` is given", fixed = TRUE)
  expect_false(file.exists(file.path(dir, "t.xlsx")))
})
