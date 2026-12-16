# A note in `I()` (`note`, `note_add`, `note_source`) is markup of the
# output engine: passed unescaped to the engines with markup (Typst,
# LaTeX, HTML for tinytable; markdown for gt and for tinytable's markdown
# in a document), printed as typed everywhere else. The rest of the note
# is escaped as before, and the marks that carry a raw segment to the
# engines never reach the user.

.nr_data <- function() {
  set.seed(1)
  data.frame(
    g = factor(sample(c("a", "b"), 60, TRUE)),
    y = round(stats::rnorm(60), 2)
  )
}

# No mark of a raw segment, anywhere in `x`.
.nr_no_mark <- function(x) {
  marks <- paste0("[", .NOTE_RAW_OPEN, .NOTE_RAW_CLOSE, "]")
  expect_false(any(grepl(marks, unlist(x), perl = TRUE)))
}

# The note cell of each tinytable output, as one string.
.nr_tt <- function(tt, output) {
  paste(as.character(tinytable::save_tt(tt, output = output)), collapse = "\n")
}

test_that("`I()` marks the note arguments, a plain string is left alone", {
  f <- function(note = NULL, note_add = NULL, note_source = NULL) {
    .check_note_args(note, note_add, note_source)
    note <- .note_raw_arg(note)
    note_add <- .note_raw_arg(note_add)
    note_source <- .note_raw_arg(note_source)
    list(note, note_add, note_source)
  }
  mk <- function(x) paste0(.NOTE_RAW_OPEN, x, .NOTE_RAW_CLOSE)
  out <- f(I("a"), I(c("b", "c")), "d")
  expect_identical(out[[1L]], mk("a"))
  expect_identical(out[[2L]], mk(c("b", "c")))
  expect_identical(out[[3L]], "d")
  expect_null(f()[[1L]])
  expect_false(f(FALSE)[[1L]])
  # Read twice, as the stacked layout of table_regression() reads it.
  expect_identical(.note_raw_arg(out[[2L]]), out[[2L]])
  expect_identical(.note_raw_arg(.note_raw_arg(I("a"))), mk("a"))
  # A mark typed by the user, in I() or not, is removed: a mark in a
  # note is always one of ours.
  expect_identical(.note_raw_arg(paste0("x", .NOTE_RAW_OPEN, "y")), "xy")
  expect_identical(.note_raw_arg(I(mk("z"))), mk("z"))
  # An empty raw note stays empty: no bare lead-in.
  expect_identical(f(I(""))[[1L]], "")
  # The errors of today are unchanged.
  expect_error(f(note_add = I(1)), class = "spicy_invalid_input")
  expect_error(f(note_add = I(c("a", ""))), class = "spicy_invalid_input")
  expect_error(f(note = I(c("a", "b"))), class = "spicy_invalid_input")
  expect_error(
    f(note = FALSE, note_add = I("a")),
    class = "spicy_invalid_input"
  )
})

test_that("the raw helpers escape around a segment and remove its marks", {
  x <- paste0("a*b ", .note_raw_mark("*c*"), " d*")
  up <- function(s) gsub("*", "\\*", s, fixed = TRUE)
  expect_identical(
    .note_plain(.note_raw_apply(x, up)),
    "a\\*b *c* d\\*"
  )
  expect_identical(.note_plain(x), "a*b *c* d*")
  expect_null(.note_raw_apply(NULL, up))
  expect_null(.note_plain(NULL))
  expect_identical(.note_raw_mark(1), 1)
  # Empty, missing and empty strings are never wrapped.
  mk <- function(x) paste0(.NOTE_RAW_OPEN, x, .NOTE_RAW_CLOSE)
  expect_identical(.note_raw_mark(I(character(0))), character(0))
  expect_identical(.note_raw_mark(I(NA_character_)), NA_character_)
  expect_identical(.note_raw_mark(I("")), "")
  expect_identical(.note_raw_mark(I(c("a", ""))), c(mk("a"), ""))
  # An opening mark with no closing one (a truncated text): the whole
  # text is escaped, with no error.
  cut <- paste0("a* ", .NOTE_RAW_OPEN, "b*")
  expect_identical(.note_plain(.note_raw_apply(cut, up)), "a\\* b\\*")
})

test_that("a mark in the table's own sentences never makes them raw", {
  out <- .compose_note(
    what = paste0("Label ", .NOTE_RAW_OPEN, "x", .NOTE_RAW_CLOSE, "."),
    add = .note_raw_mark("Raw.")
  )
  expect_identical(
    .note_plain(out),
    paste0(.note_prefix_text(), "Label x. Raw.")
  )
  expect_identical(
    out,
    paste0(.note_prefix_text(), "Label x. ", .note_raw_mark("Raw."))
  )
})

test_that("tinytable passes a raw `note_add` unescaped in Typst, LaTeX and HTML", {
  skip_if_not_installed("tinytable")
  d <- .nr_data()
  tt <- table_continuous(
    d,
    select = y,
    note_add = I("Self-reported.#super[a] *b*"),
    note_source = "Source: *survey* #1.",
    output = "tinytable"
  )
  typ <- .nr_tt(tt, "typst")
  expect_match(typ, "Self-reported.#super[a] *b*", fixed = TRUE)
  expect_match(typ, "Source: \\*survey\\* \\#1.", fixed = TRUE)
  expect_match(typ, "#emph[Note.]", fixed = TRUE)
  .nr_no_mark(typ)

  tt <- table_continuous(
    d,
    select = y,
    note_add = I("\\cite{k} 50%"),
    note_source = "50% of $5_x.",
    output = "tinytable"
  )
  tex <- .nr_tt(tt, "latex")
  expect_match(tex, "\\cite{k} 50%", fixed = TRUE)
  expect_match(tex, "50\\% of \\$5\\_x.", fixed = TRUE)
  .nr_no_mark(tex)

  tt <- table_continuous(
    d,
    select = y,
    note_add = I("<sup>a</sup>"),
    note_source = "<b>x</b>",
    output = "tinytable"
  )
  html <- .nr_tt(tt, "html")
  expect_match(html, "<sup>a</sup>", fixed = TRUE)
  expect_match(html, "&lt;b&gt;x&lt;/b&gt;", fixed = TRUE)
  .nr_no_mark(html)
})

test_that("a whole `note` in I() follows the lead-in of the style", {
  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    .nr_data(),
    select = y,
    note = I("Weighted.#super[a]"),
    note_add = "Plain #x.",
    output = "tinytable"
  )
  typ <- .nr_tt(tt, "typst")
  expect_match(
    typ,
    "[#emph[Note.] Weighted.#super[a] Plain \\#x.]",
    fixed = TRUE
  )
  # The object keeps the note as typed.
  x <- table_continuous(.nr_data(), select = y, note = I("Weighted.#super[a]"))
  expect_identical(attr(x, "note"), "Note. Weighted.#super[a]")
})

test_that("the minus sign is set beside a raw segment, never inside it", {
  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    .nr_data(),
    select = y,
    note_add = I("Raw -1."),
    note_source = "Plain -2.",
    style = spicy_style(minus_sign = "typographic"),
    output = "tinytable"
  )
  typ <- .nr_tt(tt, "typst")
  expect_match(typ, "Raw -1.", fixed = TRUE)
  expect_match(typ, "Plain \u22122.", fixed = TRUE)
  tex <- .nr_tt(tt, "latex")
  expect_match(tex, "Raw -1.", fixed = TRUE)
  expect_match(tex, "Plain \\ensuremath{-}2.", fixed = TRUE)
})

test_that("LaTeX maps no character of a raw segment", {
  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    .nr_data(),
    select = y,
    note_add = I("$\u03b2$"),
    note_source = "\u03b2.",
    output = "tinytable"
  )
  tex <- .nr_tt(tt, "latex")
  expect_match(tex, "$\u03b2$", fixed = TRUE)
  expect_match(tex, "\\ensuremath{\\beta}.", fixed = TRUE)
})

test_that("tinytable's markdown: raw in a document, as typed in a terminal", {
  skip_if_not_installed("tinytable")
  tt <- table_continuous(
    .nr_data(),
    select = y,
    note_add = I("Raw^a^"),
    note_source = "Plain *x*.",
    output = "tinytable"
  )
  # The grid wraps the note between words: each word is read alone.
  doc <- withr::with_options(
    list(knitr.in.progress = TRUE),
    .nr_tt(tt, "markdown")
  )
  expect_match(doc, "Raw^a^", fixed = TRUE)
  expect_match(doc, "\\*x\\*.", fixed = TRUE)
  expect_match(doc, "*Note.*", fixed = TRUE)
  .nr_no_mark(doc)
  term <- withr::with_options(
    list(knitr.in.progress = NULL),
    .nr_tt(tt, "markdown")
  )
  expect_match(term, "Raw^a^", fixed = TRUE)
  expect_match(term, " *x*.", fixed = TRUE)
  .nr_no_mark(term)
})

test_that("a plain note prints as typed in the markdown of a document", {
  skip_if_not_installed("tinytable")
  tt <- table_categorical(
    .nr_data(),
    select = g,
    note = "Weights *w*, see [1] and <x> $5.",
    output = "tinytable"
  )
  doc <- withr::with_options(
    list(knitr.in.progress = TRUE),
    .nr_tt(tt, "markdown")
  )
  expect_match(doc, "\\*w\\*", fixed = TRUE)
  expect_match(doc, "\\[1\\]", fixed = TRUE)
  expect_match(doc, "\\<x\\>", fixed = TRUE)
  expect_match(doc, "\\$5", fixed = TRUE)
})

test_that("gt: a raw segment is markdown, the rest prints as typed", {
  skip_if_not_installed("gt")
  g <- table_continuous(
    .nr_data(),
    select = y,
    note_add = I("**Bold**"),
    note_source = "Plain *x*.",
    output = "gt"
  )
  html <- as.character(gt::as_raw_html(g, inline_css = FALSE))
  expect_match(html, "<strong>Bold</strong>", fixed = TRUE)
  expect_match(html, "Plain *x*.", fixed = TRUE)
  .nr_no_mark(html)
  .nr_no_mark(unlist(g[["_source_notes"]]))
})

test_that("gt prints two dollar signs of a note as typed", {
  skip_if_not_installed("gt")
  g <- table_categorical(
    .nr_data(),
    select = g,
    note = "Costs: $5 to $10.",
    output = "gt"
  )
  # gt read the text between them as an equation in HTML, which stopped
  # without the katex package.
  html <- as.character(gt::as_raw_html(g, inline_css = FALSE))
  expect_match(html, "Costs: $5 to $10.", fixed = TRUE)
  expect_match(
    as.character(gt::as_latex(g)),
    "Costs: \\$5 to \\$10.",
    fixed = TRUE
  )
  expect_match(as.character(gt::as_rtf(g)), "Costs: $5 to $10.", fixed = TRUE)
  expect_match(as.character(gt::as_word(g)), "Costs: $5 to $10.", fixed = TRUE)
})

test_that("the outputs with no markup print a raw note as typed", {
  d <- .nr_data()
  raw <- "Raw #super[a] *b*"
  x <- table_continuous(
    d,
    select = y,
    note_add = I(raw),
    note_source = I("Src.")
  )
  expect_match(attr(x, "note"), paste(raw, "CI"), fixed = TRUE)
  expect_true(endsWith(attr(x, "note"), "Src."))
  out <- capture.output(print(x))
  expect_true(any(grepl(raw, out, fixed = TRUE)))
  .nr_no_mark(out)
  df <- table_continuous(
    d,
    select = y,
    note_add = I(raw),
    output = "data.frame"
  )
  expect_match(attr(df, "note"), raw, fixed = TRUE)
  .nr_no_mark(attr(df, "note"))
  .nr_no_mark(attr(as.data.frame(x), "note"))
  long <- table_continuous(d, select = y, note_add = I(raw), output = "long")
  .nr_no_mark(attr(long, "note"))
  # The clipboard payload.
  .nr_no_mark(.clipboard_payload_desc(
    matrix("a"),
    "\t",
    note = .note_raw_mark(raw)
  ))
})

test_that("flextable and Excel print a raw note as typed", {
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  d <- .nr_data()
  raw <- "Raw #super[a] -1"
  ft <- table_continuous(
    d,
    select = y,
    note_add = I(raw),
    style = spicy_style(minus_sign = "typographic"),
    output = "flextable"
  )
  fd <- ft$footer$content$data
  txt <- vapply(
    seq_len(nrow(fd)),
    function(i) paste(fd[[i, 1L]]$txt, collapse = ""),
    ""
  )
  expect_true(any(grepl(raw, txt, fixed = TRUE)))
  .nr_no_mark(txt)
  path <- withr::local_tempfile(fileext = ".xlsx")
  table_continuous(
    d,
    select = y,
    note_add = I(raw),
    output = "excel",
    excel_path = path
  )
  cells <- unlist(openxlsx2::wb_to_df(path, col_names = FALSE))
  expect_true(any(grepl(raw, cells, fixed = TRUE)))
  .nr_no_mark(cells)
})

test_that("table_regression: raw note in every route, marks nowhere", {
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  d <- .nr_data()
  fit <- stats::lm(y ~ g, data = d)
  r <- table_regression(fit, note_add = I("\\cite{k} 50%"))
  expect_match(attr(r, "note"), "\\cite{k} 50%", fixed = TRUE)
  .nr_no_mark(attr(r, "note"))
  .nr_no_mark(capture.output(print(r)))
  .nr_no_mark(attr(as.data.frame(r), "note"))
  .nr_no_mark(attr(
    table_regression(fit, note_add = I("a"), output = "long"),
    "note"
  ))
  .nr_no_mark(clipboard_payload(
    table_regression(fit, note_add = I("#a"), output = "default"),
    "\t"
  ))
  tt <- table_regression(
    fit,
    note_add = I("\\cite{k} 50%"),
    output = "tinytable"
  )
  tex <- .nr_tt(tt, "latex")
  expect_match(tex, "\\cite{k} 50%", fixed = TRUE)
  .nr_no_mark(tex)
  ft <- table_regression(fit, note = I("#raw"), output = "flextable")
  .nr_no_mark(attr(ft, "spicy_note"))
  expect_match(attr(ft, "spicy_note"), "#raw", fixed = TRUE)
})

test_that("a stack merges the raw sentences of its panels", {
  skip_if_not_installed("tinytable")
  d <- .nr_data()
  m1 <- table_regression(stats::lm(y ~ g, data = d), note_add = I("#p1"))
  m2 <- table_regression(stats::lm(y ~ 1, data = d))
  st <- table_stack(
    A = m1,
    B = m2,
    note_source = I("#st"),
    output = "tinytable"
  )
  typ <- .nr_tt(st, "typst")
  expect_match(typ, "A: #p1", fixed = TRUE)
  # The stack's source closes the general note, before A's line.
  expect_match(typ, "upper limit. #st ", fixed = TRUE)
  st0 <- table_stack(A = m1, B = m2, note_source = I("#st"))
  .nr_no_mark(attr(st0, "note"))
  .nr_no_mark(attr(table_stack(A = m1, B = m2, output = "long"), "note"))
})

test_that("raw notes in French and under the jama style", {
  skip_if_not_installed("tinytable")
  d <- .nr_data()
  withr::with_options(list(spicy.language = "fr"), {
    tt <- table_categorical(
      d,
      select = g,
      note_add = I("#super[a] Brut."),
      output = "tinytable"
    )
    expect_match(.nr_tt(tt, "typst"), "#super[a] Brut.", fixed = TRUE)
  })
  tt <- table_continuous(
    d,
    select = y,
    by = g,
    note_add = I("#super[b] Raw."),
    style = "jama",
    output = "tinytable"
  )
  typ <- .nr_tt(tt, "typst")
  # The abbreviations open the note, the raw sentence closes the general
  # note.
  expect_match(typ, "[Abbreviations:", fixed = TRUE)
  expect_match(typ, "#super[b] Raw.])", fixed = TRUE)
})

# Property: no output of any exported table function shows a mark. The
# functions come from the NAMESPACE (every export with a `note` formal),
# so a table function added later without reading its note arguments
# through `.note_raw_arg()` -- or without a recipe here -- turns this red.
test_that("no export with a `note` formal lets a mark reach any output", {
  # Fourteen functions, ten outputs each: about two minutes, one build
  # per output (a tinytable or gt object is rendered several times).
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("clipr")
  skip_if_not_installed("survey")
  d <- .nr_data()
  d$z <- round(stats::rnorm(60), 2)
  d$h <- factor(sample(c("a", "b"), 60, TRUE))
  d$m1 <- rep(c(0, 1), 30)
  d$m2 <- rep(c(1, 1, 0), 20)
  d$w <- 1
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  fit <- stats::lm(y ~ g, data = d)
  recipes <- list(
    table_battery = function(...) table_battery(d, select = c(g, h), ...),
    table_battery_svy = function(...) {
      table_battery_svy(des, select = c(g, h), ...)
    },
    table_categorical = function(...) table_categorical(d, select = g, ...),
    table_categorical_svy = function(...) {
      table_categorical_svy(des, select = g, ...)
    },
    table_continuous = function(...) table_continuous(d, select = y, ...),
    table_continuous_lm = function(...) {
      table_continuous_lm(d, select = y, by = g, ...)
    },
    table_continuous_svy = function(...) {
      table_continuous_svy(des, select = y, ...)
    },
    table_multiresponse = function(...) {
      table_multiresponse(d, select = c(m1, m2), ...)
    },
    table_outcome = function(...) {
      table_outcome(d, outcome = y, select = g, ...)
    },
    table_outcome_svy = function(...) {
      table_outcome_svy(des, outcome = y, select = g, ...)
    },
    table_regression = function(...) table_regression(fit, ...),
    table_regression_outcomes = function(...) {
      table_regression_outcomes(d, outcomes = c(y, z), exposure = g, ...)
    },
    table_regression_uv = function(...) {
      table_regression_uv(d, outcome = y, predictors = c(g, z), ...)
    },
    table_stack = function(...) {
      table_stack(A = table_regression(fit), B = table_regression(fit), ...)
    }
  )
  ns <- asNamespace("spicy")
  exported <- Filter(
    function(f) {
      fn <- get(f, envir = ns)
      is.function(fn) && "note" %in% names(formals(fn))
    },
    getNamespaceExports("spicy")
  )
  # The console printer takes a note and has no note to compose.
  exported <- setdiff(exported, "spicy_print_table")
  expect_setequal(names(recipes), exported)

  raw <- list(
    note = I("#NQ *n*"),
    note_add = I("#AQ"),
    note_source = I("#SQ")
  )
  marks <- paste0("[", .NOTE_RAW_OPEN, .NOTE_RAW_CLOSE, "]")
  check <- function(what, x) {
    hit <- any(grepl(marks, unlist(x), perl = TRUE))
    expect_false(hit, label = what)
  }
  for (nm in names(recipes)) {
    run <- function(...) do.call(recipes[[nm]], c(raw, list(...)))
    x <- run()
    expect_match(attr(x, "note"), "#AQ", fixed = TRUE, label = nm)
    check(paste(nm, "attr"), attr(x, "note"))
    check(paste(nm, "console"), capture.output(print(x)))
    # `output = "data.frame"` is `as.data.frame()` of the same object.
    df <- as.data.frame(x)
    check(paste(nm, "data.frame"), c(attr(df, "note"), unlist(df)))
    check(paste(nm, "long"), attr(run(output = "long"), "note"))
    tt <- run(output = "tinytable")
    for (o in c("html", "latex", "typst", "markdown")) {
      check(paste(nm, "tinytable", o), .nr_tt(tt, o))
    }
    check(
      paste(nm, "tinytable markdown knit"),
      withr::with_options(
        list(knitr.in.progress = TRUE),
        .nr_tt(tt, "markdown")
      )
    )
    g <- run(output = "gt")
    check(paste(nm, "gt html"), as.character(gt::as_raw_html(g)))
    check(paste(nm, "gt latex"), as.character(gt::as_latex(g)))
    ft <- run(output = "flextable")
    fd <- ft$footer$content$data
    check(
      paste(nm, "flextable"),
      lapply(seq_len(nrow(fd)), function(i) fd[[i, 1L]]$txt)
    )
    clip <- NULL
    testthat::local_mocked_bindings(
      clipr_available = function(...) TRUE,
      write_clip = function(content, ...) {
        clip <<- content
        invisible(content)
      },
      .package = "clipr"
    )
    suppressMessages(run(output = "clipboard"))
    expect_false(is.null(clip), label = paste(nm, "clipboard written"))
    check(paste(nm, "clipboard"), clip)
    path <- withr::local_tempfile(fileext = ".xlsx")
    run(output = "excel", excel_path = path)
    check(
      paste(nm, "excel"),
      unlist(openxlsx2::wb_to_df(path, col_names = FALSE))
    )
  }
  # The console printer prints a raw note as typed.
  out <- capture.output(spicy_print_table(data.frame(a = 1), note = raw$note))
  check("spicy_print_table", out)
  expect_true(any(grepl("#NQ *n*", out, fixed = TRUE)))
})
