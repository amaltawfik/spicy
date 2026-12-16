# No private mark of the rich cells (U+E000 to U+E003, R/cells_rich.R)
# reaches the user, whatever the path a table takes out of the package:
# the console, the data frames, each engine's own writers and the files
# of spicy.

.lk_pat <- paste0("[\uE000-\uE003]|&#x[Ee]00[0-3];|&#5734[4-7];")

.lk_none <- function(x, what) {
  x <- paste(as.character(unlist(x)), collapse = "\n")
  expect_false(grepl(.lk_pat, x, perl = TRUE), info = what)
}

# The text of a file, a docx or xlsx unzipped to its XML parts.
.lk_file <- function(path) {
  if (grepl("\\.(docx|xlsx)$", path)) {
    dir <- tempfile()
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    utils::unzip(path, exdir = dir)
    parts <- list.files(
      dir,
      pattern = "\\.xml$",
      recursive = TRUE,
      full.names = TRUE
    )
    return(unlist(lapply(parts, readLines, warn = FALSE, encoding = "UTF-8")))
  }
  readLines(path, warn = FALSE, encoding = "UTF-8")
}

.lk_tables <- function() {
  d <- as.data.frame(sochealth)
  fit <- lm(bmi ~ age + sex + smoking, data = d)
  fit2 <- lm(bmi ~ age + sex, data = d)
  st <- c(a = 0.001, b = 0.01, c = 0.05)
  list(
    regression = function(o, ...) {
      table_regression(
        fit,
        show_columns = c("b", "se", "ci", "p"),
        se_layout = "inline",
        ci_layout = "below",
        stars = st,
        output = o,
        ...
      )
    },
    stack = function(o, ...) {
      table_stack(
        A = table_regression(fit, stars = st, ci_layout = "inline"),
        B = table_regression(fit2, stars = st, ci_layout = "inline"),
        output = o,
        ...
      )
    },
    continuous = function(o, ...) {
      table_continuous(
        d,
        c(age, bmi),
        by = sex,
        effect_size = "hedges_g",
        output = o,
        ...
      )
    },
    categorical = function(o, ...) {
      table_categorical(d, c(smoking, education), by = sex, output = o, ...)
    }
  )
}

test_that("the console, the data frames and the clipboard hold no mark", {
  skip_on_cran()
  for (nm in names(b <- .lk_tables())) {
    x <- b[[nm]]("default")
    .lk_none(utils::capture.output(print(x)), paste(nm, "print"))
    .lk_none(as.data.frame(x), paste(nm, "as.data.frame"))
    .lk_none(b[[nm]]("data.frame"), paste(nm, "data.frame"))
    .lk_none(b[[nm]]("long"), paste(nm, "long"))
    if (requireNamespace("broom", quietly = TRUE)) {
      td <- tryCatch(broom::tidy(x), error = function(e) NULL)
      .lk_none(td, paste(nm, "tidy"))
    }
    if (requireNamespace("clipr", quietly = TRUE)) {
      got <- new.env()
      local_mocked_bindings(
        clipr_available = function(...) TRUE,
        write_clip = function(content, ...) {
          got$text <- content
          invisible(content)
        },
        .package = "clipr"
      )
      suppressMessages(b[[nm]]("clipboard"))
      .lk_none(got$text, paste(nm, "clipboard"))
    }
  }
})

test_that("the files of spicy hold no mark", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  skip_if_not_installed("openxlsx2")
  for (nm in names(b <- .lk_tables())) {
    docx <- tempfile(fileext = ".docx")
    xlsx <- tempfile(fileext = ".xlsx")
    on.exit(unlink(c(docx, xlsx)), add = TRUE)
    b[[nm]]("word", word_path = docx)
    .lk_none(.lk_file(docx), paste(nm, "word"))
    b[[nm]]("excel", excel_path = xlsx)
    .lk_none(.lk_file(xlsx), paste(nm, "excel"))
  }
})

test_that("tinytable prints and saves no mark", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  for (nm in names(b <- .lk_tables())) {
    tt <- b[[nm]]("tinytable")
    # The cells carry marks until tinytable writes them: the sweep below
    # would see one.
    expect_true(grepl(
      .lk_pat,
      paste(unlist(tt@data), collapse = ""),
      perl = TRUE
    ))
    .lk_none(
      utils::capture.output(print(tt, "markdown")),
      paste(nm, "tt print")
    )
    for (fmt in c("markdown", "html", "latex", "typst")) {
      .lk_none(tinytable::save_tt(tt, fmt), paste(nm, "tt", fmt))
    }
    for (ext in c(".html", ".tex", ".typ", ".md")) {
      f <- tempfile(fileext = ext)
      tinytable::save_tt(tt, f)
      .lk_none(.lk_file(f), paste(nm, "tt file", ext))
      unlink(f)
    }
    # tinytable writes a .docx through the pandoc package, from the
    # markdown tested above.
    if (requireNamespace("pandoc", quietly = TRUE)) {
      f <- tempfile(fileext = ".docx")
      tinytable::save_tt(tt, f)
      .lk_none(.lk_file(f), paste(nm, "tt file .docx"))
      unlink(f)
    }
  }
})

test_that("gt renders and saves no mark", {
  skip_on_cran()
  skip_if_not_installed("gt")
  for (nm in names(b <- .lk_tables())) {
    g <- b[[nm]]("gt")
    .lk_none(gt::as_raw_html(g), paste(nm, "gt html"))
    .lk_none(gt::as_latex(g), paste(nm, "gt latex"))
    .lk_none(gt::as_rtf(g), paste(nm, "gt rtf"))
    .lk_none(gt::as_word(g), paste(nm, "gt word"))
    .lk_none(gt::extract_body(g), paste(nm, "gt body"))
    for (ext in c(".html", ".tex", ".rtf", ".docx")) {
      f <- tempfile(fileext = ext)
      gt::gtsave(g, f)
      .lk_none(.lk_file(f), paste(nm, "gtsave", ext))
      unlink(f)
    }
  }
})

test_that("flextable prints and saves no mark", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  for (nm in names(b <- .lk_tables())) {
    ft <- b[[nm]]("flextable")
    .lk_none(ft$body$dataset, paste(nm, "ft data"))
    .lk_none(
      unlist(lapply(ft$body$content$content$data, function(p) p$txt)),
      paste(nm, "ft chunks")
    )
    h <- tempfile(fileext = ".html")
    flextable::save_as_html(ft, path = h)
    .lk_none(.lk_file(h), paste(nm, "ft html"))
    unlink(h)
    f <- tempfile(fileext = ".docx")
    flextable::save_as_docx(ft, path = f)
    .lk_none(.lk_file(f), paste(nm, "ft docx"))
    unlink(f)
  }
})
