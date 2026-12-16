# The notes of the lot of 2026-12-16 (dev/decisions/2026-12-16-notes.md):
# the note of a stack grouped by panel, a table printed in the language it
# was built in, the source on a line of its own, the header of one
# association measure, the adjustment of several families, the
# abbreviations a table shows.

# The note with its no-break spaces (around "=", "<") written as spaces.
sp <- function(x) gsub("\u00a0", " ", x)
note_lines <- function(x) {
  strsplit(sp(attr(x, "note", exact = TRUE)), "\n")[[1L]]
}
note_of <- function(x, which = "note") sp(attr(x, which, exact = TRUE))

with_language <- function(lang, code) {
  old <- options(spicy.language = lang)
  on.exit(options(old), add = TRUE)
  force(code)
}

# ---- The note of a stack, grouped by panel -----------------------------------

test_that("a stack says once what every panel says, then each panel on its line", {
  skip_on_cran()
  x <- table_stack(
    Categorical = table_categorical(
      sochealth,
      c(smoking, education),
      by = sex,
      p_adjust = "holm"
    ),
    Continuous = table_continuous(
      sochealth,
      c(age, bmi),
      by = sex,
      p_adjust = "holm"
    )
  )
  lines <- note_lines(x)
  expect_length(lines, 3L)
  # The general note: the sentences of every panel, once, bare.
  expect_match(lines[[1L]], "^Note\\. N = 1200: Female")
  expect_match(lines[[1L]], "adjusted within each panel for 2 tests")
  expect_identical(
    lengths(regmatches(lines, gregexpr("N = 1200", lines))),
    c(1L, 0L, 0L)
  )
  # Each panel on its own line, its label once.
  expect_match(lines[[2L]], "^Categorical: ")
  expect_match(
    lines[[2L]],
    "Phi: smoking. Cram\u00e9r's V: education.",
    fixed = TRUE
  )
  expect_match(lines[[3L]], "^Continuous: missing values removed: 12 for bmi. ")
  for (lab in c("Categorical", "Continuous")) {
    expect_identical(
      sum(lengths(regmatches(lines, gregexpr(lab, lines, fixed = TRUE)))),
      1L
    )
  }
  # The console prints the same lines.
  out <- capture.output(print(x))
  expect_true(all(lines[-1L] %in% out))
})

test_that("a regression stack keeps a typed note and a removed note apart", {
  skip_on_cran()
  fit <- lm(bmi ~ age + sex, data = sochealth)
  g <- glm(dentist_12m ~ age + sex, data = sochealth, family = binomial)
  x <- table_stack(
    A = table_regression(fit, note = "Typed for A."),
    B = table_regression(g, note_add = "Added for B."),
    C = table_regression(lm(bmi ~ age, data = sochealth), note = FALSE)
  )
  lines <- note_lines(x)
  expect_identical(lines[[2L]], "A: Typed for A.")
  expect_match(lines[[3L]], "^B: logistic regression\\. ")
  expect_true(endsWith(
    lines[[3L]],
    "Std. errors: classical (Fisher information). Added for B."
  ))
  expect_false(any(grepl("^C:", lines)))
  # The estimator of B is said on its line only.
  expect_false(grepl("B:", lines[[1L]], fixed = TRUE))
})

test_that("the panels of a stacked regression open their lines in French", {
  skip_on_cran()
  x <- with_language(
    "fr",
    table_stack(
      Femmes = table_regression(lm(
        bmi ~ age,
        data = sochealth[sochealth$sex == "Female", ]
      )),
      Hommes = table_regression(lm(
        bmi ~ age,
        data = sochealth[sochealth$sex == "Male", ]
      ))
    )
  )
  lines <- note_lines(x)
  expect_match(
    lines[[1L]],
    "^Note\\. Mod\u00e8les de r\u00e9gression lin\u00e9aire\\."
  )
  expect_match(lines[[2L]], "^Femmes : lignes retir\u00e9es")
  expect_match(lines[[3L]], "^Hommes : lignes retir\u00e9es")
})

# ---- A table prints in the language it was built in ------------------------------

test_that("a table built in one language prints in it under another", {
  skip_on_cran()
  makers <- list(
    categorical = function() table_categorical(sochealth, smoking, by = sex),
    continuous = function() table_continuous(sochealth, age, by = sex),
    continuous_lm = function() {
      table_continuous_lm(sochealth, select = wellbeing_score, by = sex)
    },
    outcome = function() table_outcome(sochealth, bmi, select = sex),
    regression = function() table_regression(lm(bmi ~ age, data = sochealth)),
    stack = function() {
      table_stack(
        A = table_categorical(sochealth, smoking, by = sex),
        B = table_continuous(sochealth, age, by = sex)
      )
    },
    freq = function() freq(sochealth$smoking),
    cross_tab = function() cross_tab(sochealth, smoking, sex)
  )
  for (nm in names(makers)) {
    for (lang in c("en", "fr")) {
      other <- if (lang == "en") "fr" else NULL
      x <- with_language(if (lang == "en") NULL else lang, makers[[nm]]())
      expect_identical(attr(x, "language"), lang, info = nm)
      same <- with_language(
        if (lang == "en") NULL else lang,
        capture.output(print(x))
      )
      moved <- with_language(other, capture.output(print(x)))
      expect_identical(moved, same, info = paste(nm, lang))
    }
  }
  # And the option in force is left as it was.
  old <- options(spicy.language = "fr")
  on.exit(options(old), add = TRUE)
  x <- with_language(NULL, table_categorical(sochealth, smoking, by = sex))
  out <- capture.output(print(x))
  expect_match(out[[1L]], "^Categorical table by sex")
  expect_identical(getOption("spicy.language"), "fr")
})

test_that("a table that records no language prints in the language in force", {
  skip_on_cran()
  x <- table_categorical(sochealth, smoking, by = sex)
  attr(x, "language") <- NULL
  out <- with_language("fr", capture.output(print(x)))
  expect_match(out[[1L]], "^Tableau des variables cat\u00e9gorielles")
})

test_that("a table built in French renders in French under English, in every output", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  skip_if_not_installed("openxlsx2")
  fit <- lm(bmi ~ age + sex, data = sochealth)
  in_fr <- function(code) with_language("fr", code)
  knit_to <- function(x, to) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = to)
    on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = NULL), add = TRUE)
    paste(as.character(knitr::knit_print(x)), collapse = "\n")
  }
  french <- "r\u00e9gression lin\u00e9aire"
  # The rich outputs, built under fr and knitted under en.
  g <- in_fr(table_regression(fit, output = "gt"))
  ft <- in_fr(table_regression(fit, output = "flextable"))
  gc <- in_fr(table_continuous(sochealth, bmi, by = sex, output = "gt"))
  with_language("en", {
    expect_match(knit_to(g, "docx"), french, ignore.case = TRUE)
    expect_match(knit_to(ft, "docx"), french, ignore.case = TRUE)
    typ <- knit_to(gc, "typst")
    expect_match(typ, "Statistiques descriptives", fixed = TRUE)
    expect_no_match(typ, "Descriptive statistics", fixed = TRUE)
  })
  # A stack of French panels, built under en: title, headers, cells and
  # note in French, the language recorded.
  r <- in_fr(table_regression(lm(bmi ~ age, data = sochealth)))
  st <- with_language("en", table_stack(A = r, B = r))
  expect_identical(attr(st, "language"), "fr")
  expect_match(attr(st, "title"), french, ignore.case = TRUE)
  expect_match(note_of(st), "^Note\\. Mod\u00e8les de r\u00e9gression")
  out <- with_language("en", capture.output(print(st)))
  expect_true(any(grepl("R\u00b2 ajust\u00e9", out, fixed = TRUE)))
  expect_true(any(grepl("24,20", out, fixed = TRUE)))
  # Its exports, written under en.
  xlsx <- withr::local_tempfile(fileext = ".xlsx")
  with_language(
    "en",
    table_stack(A = r, B = r, output = "excel", excel_path = xlsx)
  )
  cells <- unlist(openxlsx2::read_xlsx(xlsx, col_names = FALSE))
  expect_true(any(grepl(
    "Mod\u00e8les de r\u00e9gression",
    cells,
    fixed = TRUE
  )))
  # The other way: built under en, rendered under fr.
  ge <- table_regression(fit, output = "gt")
  with_language("fr", {
    expect_match(knit_to(ge, "docx"), "Linear regression", fixed = TRUE)
  })
  expect_null(getOption("spicy.language"))
})

test_that("panels of two languages do not stack", {
  skip_on_cran()
  r_fr <- with_language("fr", table_regression(lm(bmi ~ age, data = sochealth)))
  r_en <- table_regression(lm(bmi ~ sex, data = sochealth))
  old <- options(spicy.language = "fr")
  on.exit(options(old), add = TRUE)
  err <- expect_error(
    table_stack(A = r_fr, B = r_en),
    class = "spicy_stack_mismatch"
  )
  expect_match(conditionMessage(err), "\"fr\"", fixed = TRUE)
  expect_match(conditionMessage(err), "\"en\"", fixed = TRUE)
  expect_match(conditionMessage(err), "spicy.language", fixed = TRUE)
  expect_identical(getOption("spicy.language"), "fr")
})

test_that("the option in force is restored when a print fails", {
  skip_on_cran()
  x <- with_language("fr", table_categorical(sochealth, smoking, by = sex))
  local_mocked_bindings(.style_restore = function(...) stop("boom"))
  with_language(NULL, {
    expect_error(print(x), "boom")
    expect_null(getOption("spicy.language"))
  })
})

test_that("a codebook that records no language follows the option", {
  skip_on_cran()
  # A panel that records no language does not stack: it was built by an
  # older spicy, and the stack asks to rebuild it.
  a <- table_categorical(sochealth, smoking, by = sex)
  attr(a, "language") <- NULL
  expect_error(table_stack(A = a, B = a), "older spicy")
  cb <- code_book(sochealth[, c("sex", "bmi")])
  attr(cb, "language") <- NULL
  out <- with_language("fr", capture.output(print(cb)))
  expect_true(any(grepl("Observations", out, fixed = TRUE)))
  expect_true(any(grepl("Manquants", out, fixed = TRUE)))
})

# ---- The source on a line of its own -----------------------------------------------

test_that("`source_place = \"last\"` sets the source on the last line", {
  skip_on_cran()
  src <- "Source: Swiss Health Survey 2022."
  last <- spicy_style(source_place = "last")
  x <- table_categorical(
    sochealth,
    smoking,
    by = sex,
    note_source = src,
    style = last
  )
  lines <- note_lines(x)
  expect_identical(lines[[length(lines)]], src)
  expect_false(grepl(src, lines[[1L]], fixed = TRUE))
  # The default keeps it in the general note, last.
  x <- table_categorical(sochealth, smoking, by = sex, note_source = src)
  expect_length(note_lines(x), 1L)
  expect_match(attr(x, "note"), paste0(" ", src, "$"))
  # After the legend of the stars.
  r <- table_regression(
    lm(bmi ~ age, data = sochealth),
    stars = TRUE,
    note_source = src,
    style = last
  )
  lines <- note_lines(r)
  expect_length(lines, 3L)
  expect_match(lines[[2L]], "p < .05", fixed = TRUE)
  expect_identical(lines[[3L]], src)
  # A typed note keeps it on its line, and a source alone takes no lead-in.
  r <- table_regression(
    lm(bmi ~ age, data = sochealth),
    note = "My note.",
    note_source = src,
    style = last
  )
  expect_identical(note_lines(r), c("Note. My note.", src))
  r <- table_regression(
    lm(bmi ~ age, data = sochealth),
    note = "",
    note_source = src,
    style = last
  )
  expect_identical(attr(r, "note"), src)
  # A note with nothing but its source is that source.
  spicy:::.style_push(list(source_place = "last"))
  alone <- tryCatch(
    spicy:::.compose_note(source = src),
    finally = spicy:::.style_pop()
  )
  expect_identical(alone, src)
})

test_that("a stack takes the place of the source of its panels", {
  skip_on_cran()
  last <- spicy_style(source_place = "last")
  x <- table_stack(
    A = table_categorical(sochealth, smoking, by = sex, style = last),
    B = table_continuous(sochealth, age, by = sex, style = last),
    note_source = "Source: survey."
  )
  lines <- note_lines(x)
  expect_identical(lines[[length(lines)]], "Source: survey.")
  expect_error(
    table_stack(
      A = table_categorical(sochealth, smoking, by = sex, style = last),
      B = table_continuous(sochealth, age, by = sex)
    ),
    "place of the source",
    class = "spicy_stack_mismatch"
  )
})

test_that("`source_place` takes \"inline\" or \"last\"", {
  skip_on_cran()
  expect_identical(spicy_style(source_place = "inline")$source_place, "inline")
  expect_error(
    spicy_style(source_place = "first"),
    class = "spicy_invalid_input"
  )
  expect_output(print(spicy_style(source_place = "last")), "source_place +last")
})

# ---- One association measure left names the column -------------------------------

test_that("the measure column is named by the one measure it shows", {
  skip_on_cran()
  d <- data.frame(
    x = factor(rep(NA, 6), levels = c("p", "q")),
    y = factor(c("a", "b", "a", "b", "a", "b")),
    g = factor(rep(c("G1", "G2"), 3))
  )
  expect_warning(
    x <- table_categorical(d, c(x, y), by = g, levels_keep = "a"),
    "levels_keep"
  )
  out <- capture.output(print(x))
  header <- out[grepl("Variable", out)]
  expect_match(header, "\u03c6")
  expect_false(grepl("Effect size", header, fixed = TRUE))
  # The header names the measure: the note does not list it.
  expect_false(grepl("Phi:", attr(x, "note"), fixed = TRUE))
  # The data frame names the column by the measure, as for one measure
  # from the start.
  expect_true("\u03c6" %in% names(x))
  expect_false("Effect size" %in% names(x))
  # Two measures shown keep the generic header and the list.
  y <- table_categorical(sochealth, c(smoking, education), by = sex)
  out <- capture.output(print(y))
  expect_match(out[grepl("Variable", out)], "Effect size")
  expect_match(
    attr(y, "note"),
    "Phi: smoking. Cram\u00e9r's V: education.",
    fixed = TRUE
  )
  # In French, the symbol all the same.
  z <- with_language(
    "fr",
    suppressWarnings(
      table_categorical(d, c(x, y), by = g, levels_keep = "a")
    )
  )
  out <- capture.output(print(z))
  expect_false(grepl(
    "Taille d'effet",
    out[grepl("Variable", out)],
    fixed = TRUE
  ))
})

# ---- The adjustment of several families --------------------------------------------

test_that("one sentence names the families adjusted alike", {
  skip_on_cran()
  g <- glm(dentist_12m ~ age + sex, data = sochealth, family = binomial)
  x <- table_regression(
    g,
    show_columns = c("b", "p", "ame", "ame_p"),
    p_adjust = "holm"
  )
  expect_match(
    attr(x, "note"),
    "P-values adjusted for 2 tests in each family (coefficients and AME; Holm method).",
    fixed = TRUE
  )
  expect_false(grepl("AME p-values adjusted", attr(x, "note"), fixed = TRUE))
  fr <- with_language(
    "fr",
    table_regression(
      g,
      show_columns = c("b", "p", "ame", "ame_p"),
      p_adjust = "holm"
    )
  )
  expect_match(
    attr(fr, "note"),
    "Valeurs\u00a0p ajust\u00e9es pour 2 tests dans chaque famille (coefficients et AME\u00a0; m\u00e9thode de Holm).",
    fixed = TRUE
  )
  # Several models whose families agree within each model.
  g2 <- glm(dentist_12m ~ age, data = sochealth, family = binomial)
  x <- table_regression(
    list(g, g2),
    show_columns = c("b", "p", "ame", "ame_p"),
    p_adjust = "holm"
  )
  expect_match(
    attr(x, "note"),
    "P-values adjusted within each model and family (coefficients and AME; Holm method), for 2 and 1 tests respectively.",
    fixed = TRUE
  )
  x <- table_regression(
    list(g, g),
    show_columns = c("b", "p", "ame", "ame_p"),
    p_adjust = "holm"
  )
  expect_match(
    attr(x, "note"),
    "P-values adjusted within each model for 2 tests in each family (coefficients and AME; Holm method).",
    fixed = TRUE
  )
})

test_that("the sentence of the families covers their sizes and their count", {
  skip_on_cran()
  fams <- function(...) lapply(list(...), function(m) list(m = m, ref = NULL))
  s <- spicy:::.p_adjust_families_sentence
  expect_identical(
    s("holm", fams(coef = 1L, rmst = 1L)),
    "P-values adjusted for 1 test in each family (coefficients and dRMST; Holm method)."
  )
  expect_identical(
    s("holm", fams(coef = c(1L, 1L), ame = c(1L, 1L))),
    "P-values adjusted within each model for 1 test in each family (coefficients and AME; Holm method)."
  )
  expect_identical(
    s("holm", fams(coef = 2L, ame = 4L, risk_diff = 2L)),
    "P-values adjusted within each family (coefficients, AME, and dRisk; Holm method), for 2, 4, and 2 tests respectively."
  )
  # Sizes that differ between the families and between the models, or a
  # family on some models only: no sentence for all.
  expect_null(s("holm", fams(coef = c(2L, 3L), ame = c(2L, 4L))))
  odd <- fams(coef = c(2L, 3L), ame = 2L)
  odd$ame$ref <- "Model 1"
  expect_null(s("holm", odd))
  # A relabeled estimand is named by its label; a named p column words
  # each family apart.
  expect_identical(
    s("holm", fams(coef = 2L, rmst = 2L), labels = list(rmst = "Gain")),
    "P-values adjusted for 2 tests in each family (coefficients and Gain; Holm method)."
  )
  expect_null(s(
    "holm",
    fams(coef = 2L, rmst = 2L),
    labels = list(rmst_p = "q")
  ))
})

test_that("beside another family, the coefficients' sentence names its family", {
  skip_on_cran()
  txt <- spicy:::.p_adjust_note_text(
    "holm",
    m = c(2L, 3L),
    ame = c(2L, 4L),
    show_columns = c("b", "p", "ame", "ame_p"),
    show_p = TRUE
  )
  expect_match(txt, "^Coefficients: p-values adjusted within each model")
  expect_match(txt, "AME p-values adjusted within each model", fixed = TRUE)
  fr <- with_language(
    "fr",
    spicy:::.p_adjust_note_text(
      "holm",
      m = c(2L, 3L),
      ame = c(2L, 4L),
      show_columns = c("b", "p", "ame", "ame_p"),
      show_p = TRUE
    )
  )
  expect_match(fr, "^Coefficients\u00a0: valeurs\u00a0p ajust\u00e9es")
})

# ---- The abbreviations a table shows ---------------------------------------------

test_that("the note defines no interval the table does not show", {
  skip_on_cran()
  m <- lm(mpg ~ factor(am):factor(vs) + wt, data = mtcars)
  k <- "factor\\(am\\)1:factor\\(vs\\)1"
  x <- table_regression(
    m,
    ci_layout = "below",
    show_intercept = FALSE,
    keep = k
  )
  expect_false(grepl("CI = confidence interval", note_of(x), fixed = TRUE))
  expect_false(grepl(
    "CI = confidence interval",
    sp(attr(x, "spicy_bounds_note") %||% ""),
    fixed = TRUE
  ))
  # Shown in a header, the interval keeps its definition.
  y <- table_regression(
    m,
    ci_layout = "joined",
    show_intercept = FALSE,
    keep = k
  )
  expect_match(note_of(y), "CI = confidence interval", fixed = TRUE)
  # Set below the estimates of other rows, it is named by the note.
  z <- table_regression(m, ci_layout = "below")
  expect_match(note_of(z), "CI = confidence interval", fixed = TRUE)
})

test_that("an abbreviation is kept by its symbol or by its registry symbol", {
  skip_on_cran()
  shown <- spicy:::.abbrev_items_shown
  items <- list(
    "ci",
    "ll",
    "ul",
    list(id = "f", term = "partial F", symbol = "F (Model 2)")
  )
  kept <- shown(items, c("B", "F", "p"))
  expect_identical(
    vapply(kept, function(it) if (is.list(it)) it$id else it, ""),
    c("f")
  )
  kept <- shown(items, c("95% CI"), bounds = TRUE)
  expect_identical(
    vapply(kept, function(it) if (is.list(it)) it$id else it, ""),
    c("ci", "ll", "ul")
  )
  expect_length(shown(list(), "x"), 0L)
})
