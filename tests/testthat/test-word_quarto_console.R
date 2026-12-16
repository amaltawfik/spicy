# Word, Quarto and the console: the fonts of the flextable defaults, the
# caption of a flextable in Quarto, the leading zero of the AMA, the rules
# of a console table under LaTeX, the cut of a column group too wide, the
# flush-left LaTeX note.

wqc_docx <- function(path) {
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

wqc_local_ft_defaults <- function(..., env = parent.frame()) {
  old <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, old), envir = env)
  flextable::set_flextable_defaults(...)
}

wqc_local_knit <- function(to, quarto = TRUE, env = parent.frame()) {
  old <- knitr::opts_knit$get(c("rmarkdown.pandoc.to", "quarto.version"))
  withr::defer(do.call(knitr::opts_knit$set, old), envir = env)
  knitr::opts_knit$set(
    rmarkdown.pandoc.to = to,
    quarto.version = if (quarto) "1.11.9"
  )
}

wqc_fit <- function() lm(wellbeing_score ~ age + sex, data = sochealth)

# ---- Fonts ------------------------------------------------------------------

test_that("a flextable takes the font and the size of the flextable defaults", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("withr")
  wqc_local_ft_defaults(font.family = "Times New Roman", font.size = 9)
  tables <- list(
    table_regression(wqc_fit(), output = "flextable"),
    table_continuous(sochealth, select = age, by = sex, output = "flextable")
  )
  for (ft in tables) {
    for (part in c("header", "body", "footer")) {
      st <- ft[[part]]$styles$text
      expect_true(all(st$font.family$data == "Times New Roman"))
      expect_true(all(st$font.size$data == 9))
    }
    expect_identical(unique(ft$caption$value$font.family), "Times New Roman")
    expect_identical(unique(ft$caption$value$font.size), 9)
  }
})

test_that("every Word table, caption and note in the flextable defaults", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("withr")
  wqc_local_ft_defaults(font.family = "Times New Roman", font.size = 9)
  path <- withr::local_tempfile(fileext = ".docx")
  table_regression(wqc_fit(), output = "word", word_path = path)
  table_regression_outcomes(
    sochealth,
    outcomes = c(wellbeing_score, bmi),
    exposure = age,
    covariates = sex,
    output = "word",
    word_path = path,
    word_append = TRUE
  )
  table_stack(
    Characteristics = table_categorical(sochealth, select = smoking, by = sex),
    Measures = table_continuous(sochealth, select = age, by = sex),
    output = "word",
    word_path = path,
    word_append = TRUE
  )
  doc <- wqc_docx(path)
  fonts <- regmatches(doc, gregexpr("w:ascii=\"[^\"]+\"", doc))[[1L]]
  sizes <- regmatches(doc, gregexpr("<w:sz w:val=\"[0-9]+\"", doc))[[1L]]
  expect_gt(length(fonts), 100L)
  expect_identical(unique(fonts), "w:ascii=\"Times New Roman\"")
  expect_identical(unique(sizes), "<w:sz w:val=\"18\"")
  expect_false(grepl("Calibri", doc, fixed = TRUE))
})

test_that("the HTML note of a flextable takes the font of the defaults", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("withr")
  wqc_local_ft_defaults(font.family = "Times New Roman", font.size = 9)
  html <- .spicy_ft_html_postprocess("<table ></table>", "Note. A note.")
  expect_match(
    html,
    "font-family: 'Times New Roman'; font-size: 9pt;",
    fixed = TRUE
  )
  expect_false(grepl("Calibri", html, fixed = TRUE))
})

# ---- The caption of a flextable in Quarto ------------------------------------

test_that("Quarto without tbl-cap: the title is set above the table", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("withr")
  ft <- table_regression(wqc_fit(), output = "flextable")
  local_mocked_bindings(.spicy_quarto_tbl_cap = function() FALSE)

  wqc_local_knit("typst")
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_match(s, "```{=typst}\n#block(width: 100%", fixed = TRUE)
  # Aligned as the table, centered by the flextable defaults.
  expect_match(s, "#set align(center)", fixed = TRUE)
  expect_match(s, "Linear regression: wellbeing\\_score]]", fixed = TRUE)
  expect_lt(
    regexpr("Linear regression", s, fixed = TRUE),
    regexpr("#table(", s, fixed = TRUE)
  )

  wqc_local_knit("latex")
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_match(
    s,
    "\\par{\\centering Linear regression: wellbeing\\_score\\par}\\nopagebreak",
    fixed = TRUE
  )

  wqc_local_knit("docx")
  local_mocked_bindings(.spicy_quarto_tbl_float = function() FALSE)
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_match(
    s,
    "<w:pStyle w:val=\"TableCaption\"/><w:keepNext/><w:jc w:val=\"center\"/>",
    fixed = TRUE
  )
  expect_match(s, ">Linear regression: wellbeing_score</w:t>", fixed = TRUE)
  expect_false(grepl("w:lineRule=\"exact\"", s, fixed = TRUE))
})

test_that("a flextable in LaTeX sets the minus sign of its font, a digit wide", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("withr")
  # Under Quarto, as in the caption test: outside it, flextable warns that
  # pdflatex ignores its fonts.
  local_mocked_bindings(.spicy_quarto_tbl_cap = function() TRUE)
  wqc_local_knit("latex")
  deps <- function(out) {
    vapply(attr(out, "knit_meta"), function(m) m$name %||% "", character(1))
  }
  ft <- table_regression(wqc_fit(), output = "flextable")
  out <- knitr::knit_print(ft)
  s <- paste(as.character(out), collapse = "")
  expect_match(
    s,
    "\\resizebox{\\fontcharwd\\font`0}{\\height}{\\textminus}0.02",
    fixed = TRUE
  )
  expect_false(grepl("\\ensuremath{-}", s, fixed = TRUE))
  expect_false(grepl(intToUtf8(0x2212), s, fixed = TRUE))
  expect_true(all(c("graphicx", "textcomp") %in% deps(out)))
  # No negative number, no scaling box: graphicx is not asked for.
  pos <- lm(wellbeing_score ~ sex, data = sochealth)
  out <- knitr::knit_print(table_regression(pos, output = "flextable"))
  expect_false(grepl("resizebox", paste(out, collapse = ""), fixed = TRUE))
})

test_that("Quarto with tbl-cap: the caption is Quarto's, the Word cell closed", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("withr")
  ft <- table_regression(wqc_fit(), output = "flextable")
  local_mocked_bindings(
    .spicy_quarto_tbl_cap = function() TRUE,
    .spicy_quarto_tbl_float = function() TRUE
  )
  wqc_local_knit("docx")
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_false(grepl("TableCaption", s, fixed = TRUE))
  # The empty paragraph after the table, the last block of Quarto's cell.
  expect_match(s, "</w:tbl>\\s*`+\\s*```\\{=openxml\\}\\s*<w:p><w:pPr>")
  expect_true(endsWith(s, "</w:pPr></w:p>\n```\n"))
  # HTML: no second caption under Quarto's.
  wqc_local_knit("html")
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_false(grepl("<caption", s, fixed = TRUE))
  expect_match(s, "spicy-ft-note", fixed = TRUE)
})

test_that("outside Quarto the knitted flextable is unchanged", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("withr")
  ft <- table_regression(wqc_fit(), output = "flextable")
  wqc_local_knit("docx", quarto = FALSE)
  s <- paste(as.character(knitr::knit_print(ft)), collapse = "")
  expect_false(grepl("TableCaption\"/><w:keepNext/><w:jc", s, fixed = TRUE))
  expect_false(grepl("w:lineRule=\"exact\"", s, fixed = TRUE))
})

test_that("the Quarto helpers read the block and the caption", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  expect_false(.spicy_quarto_tbl_cap())
  expect_false(.spicy_quarto_tbl_float())
  local_mocked_bindings(.spicy_quarto_tbl_cap = function() TRUE)
  expect_true(.spicy_quarto_tbl_float())
  ft <- flextable::flextable(data.frame(x = 1))
  expect_null(.spicy_ft_caption_text(ft))
  ft$caption$value <- list("not a data frame")
  expect_null(.spicy_ft_caption_text(ft))
  ft <- flextable::set_caption(ft, caption = "")
  expect_null(.spicy_ft_caption_text(ft))
  ft$caption$value <- data.frame(
    txt = NA_character_,
    font.family = "Arial",
    font.size = 10
  )
  expect_null(.spicy_ft_caption_text(ft))
  # The alignment of the table, centered when flextable stores none.
  ft$caption$value$txt <- "Title"
  expect_identical(.spicy_ft_caption_text(ft)$align, "center")
  ft$properties$align <- "right"
  expect_identical(.spicy_ft_caption_text(ft)$align, "right")
  ft$properties$align <- NULL
  expect_identical(.spicy_ft_caption_text(ft)$align, "center")
  cap <- list(text = "A & <B>", family = "F\"x", size = 10.5, align = "left")
  docx <- .spicy_ft_quarto_caption(cap, "docx")
  expect_match(docx, ">A &amp; &lt;B&gt;</w:t>", fixed = TRUE)
  expect_match(docx, "w:ascii=\"F&quot;x\"", fixed = TRUE)
  expect_match(docx, "<w:sz w:val=\"21\"/>", fixed = TRUE)
  typ <- .spicy_ft_quarto_caption(cap, "typst")
  expect_match(typ, "font: \"F\\\"x\"", fixed = TRUE)
  expect_match(typ, "[A & \\<B\\>]", fixed = TRUE)
  expect_match(
    .spicy_ft_quarto_caption(cap, "latex"),
    "\\par{\\noindent{}A \\& <B>\\par}",
    fixed = TRUE
  )
  expect_match(docx, "<w:jc w:val=\"left\"/>", fixed = TRUE)
  expect_match(typ, "#set align(left)", fixed = TRUE)
  cap$align <- "right"
  expect_match(
    .spicy_ft_quarto_caption(cap, "latex"),
    "\\par{\\raggedleft A",
    fixed = TRUE
  )
})

test_that("the Word table and its caption take the alignment of the defaults", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("withr")
  caption_jc <- function(doc) {
    p <- regmatches(
      doc,
      regexpr(
        "<w:p>(?:(?!</w:p>).)*SEQ tab(?:(?!</w:p>).)*</w:p>",
        doc,
        perl = TRUE
      )
    )
    sub(".*<w:jc w:val=\"([a-z]+)\"/>.*", "\\1", p)
  }
  path <- withr::local_tempfile(fileext = ".docx")
  table_regression(wqc_fit(), output = "word", word_path = path)
  expect_identical(caption_jc(wqc_docx(path)), "center")

  wqc_local_ft_defaults(table_align = "left")
  table_regression(wqc_fit(), output = "word", word_path = path)
  doc <- wqc_docx(path)
  expect_identical(caption_jc(doc), "left")
  expect_match(
    doc,
    "<w:tblPr>\\s*<w:tblLayout w:type=\"fixed\"/>\\s*<w:jc w:val=\"start\"/>"
  )
  # The appending route keeps it too.
  table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    output = "word",
    word_path = path,
    word_append = TRUE
  )
  doc <- wqc_docx(path)
  jc <- regmatches(
    doc,
    gregexpr(
      "<w:tblPr>\\s*<w:tblLayout w:type=\"fixed\"/>\\s*<w:jc w:val=\"[a-z]+\"/>",
      doc
    )
  )[[1L]]
  expect_length(jc, 2L)
  expect_true(all(grepl("start", jc, fixed = TRUE)))
})

# ---- The leading zero of the AMA ---------------------------------------------

test_that("jama drops the zero of a p-value only, in English and French", {
  skip_on_cran()
  skip_if_not_installed("withr")
  df_of <- function(style = NULL) {
    as.data.frame(table_categorical(
      sochealth,
      select = smoking,
      by = sex,
      assoc_ci = TRUE,
      style = style
    ))
  }
  out <- capture.output(print(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE,
    style = "jama"
  )))
  expect_true(any(grepl(" \\.71 ", out)))
  expect_true(any(grepl("0.01 [0.00, 0.07]", out, fixed = TRUE)))
  # The APA default drops both.
  out <- capture.output(print(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE
  )))
  expect_true(any(grepl(".01 [.00, .07]", out, fixed = TRUE)))
  withr::local_options(spicy.language = "fr")
  out <- capture.output(print(table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    assoc_ci = TRUE,
    style = "jama"
  )))
  expect_true(any(grepl(" ,71 ", out)))
  expect_true(any(grepl("0,01 [0,00; 0,07]", out, fixed = TRUE)))
})

test_that("the AMA rule reaches the tokens of the typed columns", {
  skip_on_cran()
  .style_push(list(p_style = "apa", zero_rule = "ama"))
  withr::defer(.style_pop())
  expect_false(.style_p_leading_zero("."))
  expect_true(.style_bounded_leading_zero("."))
  expect_identical(.style_bounded_style_token("."), "standard")
  expect_identical(.style_p_style_token("."), "apa")
  pd <- format_cell_value(
    long_row = data.frame(pd = 0.975),
    cs = list(token = "pd", fields = "pd"),
    stars_map = NULL,
    digits = 2L,
    p_digits = 3L,
    effect_size_digits = 2L,
    decimal_mark = ".",
    show_columns = "pd"
  )
  expect_identical(pd, "0.975")
})

test_that("a jama table keeps its zero rule when the theme is modified", {
  skip_on_cran()
  st <- spicy_style("jama", p_digits = 3L)
  expect_identical(attr(st, "provenance")$zero_rule, "ama")
  expect_null(attr(spicy_style("apa"), "provenance")$zero_rule)
})

# ---- The rules of a console table under LaTeX --------------------------------

test_that("a console table knitted to LaTeX spells the glyphs its font lacks", {
  skip_on_cran()
  skip_if_not_installed("withr")
  df <- data.frame(
    Variable = c("", "a", "b"),
    x = c("", "1", "2"),
    y = c("", "\u03b7\u00b2 = 0.21", "\u2264\u20073")
  )
  names(df)[3L] <- "\u03c6"
  bs <- list(list(
    row = 1L,
    spans = list("\u03c7 group" = 2:3),
    text = c("\u03c7 group" = "\u03c7\u00b2 test")
  ))
  greek <- "[\u03b1-\u03c9\u2264\u2265\u2007\u2009\u202f]"
  args <- list(
    df,
    title = "\u03c4 title",
    note = "\u03c3 note",
    spanners = list("\u03b1" = 2:3),
    body_spanners = bs,
    align_left_cols = 1L
  )
  plain <- capture.output(do.call(spicy_print_table, args))
  expect_true(any(grepl(greek, plain)))
  withr::local_options(knitr.in.progress = TRUE)
  wqc_local_knit("latex", quarto = FALSE)
  tex <- capture.output(do.call(spicy_print_table, args))
  expect_false(any(grepl(greek, tex)))
  for (s in c("tau title", "sigma note", "alpha", "chi\u00b2 test", "phi")) {
    expect_true(any(grepl(s, tex, fixed = TRUE)), info = s)
  }
  expect_true(any(grepl("eta\u00b2 = 0.21", tex, fixed = TRUE)))
  expect_true(any(grepl("<= 3", tex, fixed = TRUE)))
  # Spelled before the widths are measured: every line of the table, its
  # rules included, has the same width.
  rows <- tex[grepl("|", tex, fixed = TRUE) | grepl("^-+\\+-+$", tex)]
  expect_length(
    unique(nchar(sub("\\s+$", "", rows[grepl("+", rows, fixed = TRUE)]))),
    1L
  )
  expect_true(all(
    regexpr("|", rows[grepl("|", rows, fixed = TRUE)], fixed = TRUE) ==
      regexpr("+", rows[grepl("+", rows, fixed = TRUE)][1L], fixed = TRUE)
  ))
  # The note wraps at the width of the table.
  long <- paste(rep("word", 40), collapse = " ")
  wrapped <- capture.output(spicy_print_table(
    df,
    note = long,
    align_left_cols = 1L
  ))
  table_width <- max(nchar(
    wrapped[grepl("|", wrapped, fixed = TRUE)],
    type = "width"
  ))
  note_lines <- wrapped[grepl("^word", wrapped)]
  expect_gt(length(note_lines), 1L)
  expect_true(all(nchar(note_lines) <= table_width))
  # The console itself keeps the note on one line.
  one <- withr::with_options(
    list(knitr.in.progress = FALSE),
    capture.output(spicy_print_table(df, note = long, align_left_cols = 1L))
  )
  expect_true(long %in% one)
  # A second paragraph keeps its line.
  two <- capture.output(spicy_print_table(
    df,
    note = "a\nb",
    align_left_cols = 1L
  ))
  expect_true(all(c("a", "b") %in% two))
  # A column that is not text is left as it is.
  parts <- .ascii_latex_parts(data.frame(a = 1.5, b = "\u03c6"), NULL, NULL)
  expect_identical(parts$x$a, 1.5)
  expect_identical(parts$x$b, "phi")
  # `build_ascii_table()` alone, as `code_book()` calls it.
  direct <- build_ascii_table(df, align_left_cols = 1L, body_spanners = bs)
  expect_false(grepl(greek, direct))
})

test_that("a console table knitted to LaTeX draws its rules in ASCII", {
  skip_on_cran()
  skip_if_not_installed("withr")
  df <- data.frame(Variable = c("a", "b", "Total"), n = c("1", "2", "3"))
  box <- "[─╌│┼┴]"
  plain <- build_ascii_table(df, group_sep_rows = 2L, bottom_line = TRUE)
  expect_match(plain, box)
  withr::local_options(knitr.in.progress = TRUE)
  wqc_local_knit("latex", quarto = FALSE)
  tex <- build_ascii_table(df, group_sep_rows = 2L, bottom_line = TRUE)
  expect_false(grepl(box, tex))
  expect_identical(
    nchar(strsplit(tex, "\n")[[1L]]),
    nchar(strsplit(plain, "\n")[[1L]])
  )
  expect_match(tex, "-+-", fixed = TRUE)
  expect_match(tex, " | ", fixed = TRUE)
  wqc_local_knit("html", quarto = FALSE)
  expect_identical(
    build_ascii_table(df, group_sep_rows = 2L, bottom_line = TRUE),
    plain
  )
})

# ---- A column group too wide for the console ---------------------------------

test_that("a merged group is cut between its groups before its interval", {
  skip_on_cran()
  skip_if_not_installed("withr")
  st <- table_stack(
    Characteristics = table_categorical(sochealth, select = smoking, by = sex),
    Measures = table_continuous(sochealth, select = age, by = sex)
  )
  withr::local_options(width = 45)
  out <- capture.output(print(st))
  hdr <- grep("\u2502.*(\\bLL\\b|\\bUL\\b)", out, value = TRUE)
  expect_length(hdr, 1L)
  expect_match(hdr, "LL\\s+UL")
})

test_that("ascii_unit_pieces() cuts at the clean joints, then keeps intervals", {
  skip_on_cran()
  parts <- list(
    list(cols = 6:7, interval = FALSE),
    list(cols = 7:8, interval = TRUE),
    list(cols = 9:10, interval = FALSE)
  )
  wide <- function(limit) function(u) length(u) <= limit
  # A clean joint between 8 and 9: the two pieces fit.
  expect_identical(
    ascii_unit_pieces(6:10, parts, wide(3L)),
    list(6:8, 9:10)
  )
  # 6:8 too wide: the interval stays whole, the other group splits.
  expect_identical(
    ascii_unit_pieces(6:10, parts, wide(2L)),
    list(6L, 7:8, 9:10)
  )
  # The interval alone too wide: single columns.
  expect_identical(
    ascii_unit_pieces(6:10, parts, wide(1L)),
    list(6L, 7L, 8L, 9L, 10L)
  )
  # No parts: single columns, as before.
  expect_identical(ascii_unit_pieces(2:3, NULL, wide(1L)), list(2L, 3L))
})

test_that("ascii_split_parts() reads the interval from its header", {
  skip_on_cran()
  x <- data.frame(
    a = c("", "", "Group"),
    LL = c("", "", "LL"),
    UL = c("", "", "UL")
  )
  parts <- ascii_split_parts(
    list(g = 2:3),
    list(list(row = 2L, spans = list(`95% CI` = 2:3), unit = TRUE)),
    x
  )
  expect_identical(vapply(parts, `[[`, logical(1), "interval"), c(TRUE, TRUE))
  parts <- ascii_split_parts(
    list(g = 1:2),
    list(list(row = 2L, spans = list(m = 1:2), rule = FALSE)),
    x
  )
  expect_identical(vapply(parts, `[[`, logical(1), "interval"), FALSE)
  expect_identical(ascii_split_parts(NULL), list())
})

# ---- The LaTeX note, flush left ----------------------------------------------

test_that("the LaTeX note of tinytable and gt is flush left, unhyphenated", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("withr")
  rag <- "\\raggedright\\hyphenpenalty=10000\\exhyphenpenalty=10000\\relax "
  tt <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "tinytable"
  )
  tex <- tinytable::save_tt(tt, "latex")
  expect_match(tex, paste0(rag, "\\emph{Note.}"), fixed = TRUE)
  expect_match(tex, "education.\\endgraf}", fixed = TRUE)
  g <- table_categorical(
    sochealth,
    select = c(smoking, education),
    by = sex,
    output = "gt"
  )
  wqc_local_knit("latex", quarto = FALSE)
  s <- paste(as.character(knitr::knit_print(g)), collapse = "")
  expect_match(s, paste0("\\begin{minipage}{\\linewidth}\n", rag), fixed = TRUE)
})
