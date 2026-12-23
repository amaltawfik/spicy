# Labels holding quotes, backslashes, Typst markup and a non-ASCII letter:
# the source must keep them as text. Code 9 is declared without a label.
cbt_data <- function() {
  data.frame(
    q = labelled::labelled_spss(
      c(1, 2, 8, 9, NA),
      labels = c("Yes \"really\"" = 1, "No \\ never" = 2, "#DK *_@<" = 8),
      na_values = c(8, 9),
      label = "Quote \" backslash \\ #hash *bold* _under_ @ref <lt> été"
    ),
    n = c(1.5, 2, NA, 4, 5.5),
    day = as.Date("2024-05-01") + 0:4
  )
}

skip_without_quarto <- function() {
  skip_on_cran()
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()), "Quarto is not installed")
  skip_if(quarto::quarto_version() < "1.7", "Quarto is older than 1.7")
}

# The pages of the PDF, counted as the PNG files, one per page, that Typst
# makes of the source `code_book()` writes: no PDF reader is needed.
cbt_pages <- function(...) {
  dir <- withr::local_tempdir()
  typ <- file.path(dir, "cb.typ")
  code_book(..., output = typ)
  png <- file.path(dir, "page-{p}.png")
  system2(
    quarto::quarto_path(),
    c("typst", "compile", shQuote(typ), shQuote(png), "--ppi", "10")
  )
  length(list.files(dir, "^page-.*[.]png$"))
}

test_that("the Typst source is the template, then the codebook as literals", {
  path <- withr::local_tempfile(fileext = ".typ")
  code_book(
    cbt_data(),
    title = "Survey \"2026\"",
    subtitle = "Wave 1",
    authors = list(
      list(
        name = "Jane Doe",
        affiliation = "HESAV",
        orcid = "0000-0002-1825-0097"
      )
    ),
    notes = "Coded with # and \\.",
    source = c(q = "Q1"),
    output = path
  )
  src <- readLines(path, encoding = "UTF-8")
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  expect_identical(src[seq_along(tpl)], tpl)
  # The band row of declared codes: on q, the one variable declaring them.
  has <- function(x) sum(grepl(x, src, fixed = TRUE))
  expect_identical(has("declared_codes: \"8, 9\","), 1L)
  expect_identical(has("declared_codes: none,"), 2L)
  expect_snapshot(
    cat(src[-seq_along(tpl)], sep = "\n"),
    transform = function(x) {
      x <- sub("date: \"[^\"]+\"", "date: \"<date>\"", x)
      x <- sub(
        "(key: \"generated_on\", field: \"[^\"]+\", value: )\"[^\"]+\"",
        "\\1\"<date>\"",
        x
      )
      sub("\"spicy [^\"]+\"", "\"spicy <version>, R <version>\"", x)
    }
  )
})

test_that("the running header and the cover say Codebook once", {
  data <- function(...) {
    code_book_typst_data(code_book(data.frame(x = 1:2), ...))$data
  }
  a <- data(title = "Social health survey", subtitle = "Wave 1")
  expect_identical(a$header, "Codebook – Social health survey")
  expect_identical(a$genre, "Codebook")
  expect_identical(a$subtitle, "Wave 1")
  b <- data(title = "The CODEBOOK of 2026")
  expect_identical(b$header, "The CODEBOOK of 2026")
  expect_null(b$genre)
  expect_true(is.na(b$subtitle))
  expect_identical(data()$header, "Codebook")
  none <- data(title = NULL)
  expect_identical(none$header, "Codebook")
  expect_identical(none$genre, "Codebook")
  expect_true(is.na(none$title))
})

test_that("the title of the document adds the subtitle", {
  skip_on_cran()
  title <- function(...) {
    code_book_typst_data(code_book(data.frame(x = 1:2), ...))$data$doc_title
  }
  expect_identical(
    title(title = "Social health survey", subtitle = "Wave 1"),
    "Codebook – Social health survey – Wave 1"
  )
  expect_identical(
    title(title = "Social health survey"),
    "Codebook – Social health survey"
  )
  expect_identical(
    title(title = "The CODEBOOK of 2026", subtitle = "Wave 2"),
    "The CODEBOOK of 2026 – Wave 2"
  )
  expect_identical(
    title(title = NULL, subtitle = "Wave 3"),
    "Codebook – Wave 3"
  )
  expect_identical(title(), "Codebook")
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  expect_true(any(grepl(
    "set document(title: data.doc_title,",
    tpl,
    fixed = TRUE
  )))
})

test_that("the facts end on the date in words, and the colophon is found by key", {
  skip_on_cran()
  cb <- code_book(data.frame(x = 1:2))
  cb$header$date <- as.Date("2026-10-01")
  meta <- code_book_typst_data(cb)$data$meta
  expect_identical(
    meta$key,
    c("observations", "variables", "generated_on", "generated_with")
  )
  expect_identical(meta$field[[3]], "Generated on")
  expect_identical(meta$value[[3]], "1 October 2026")
  expect_identical(meta$code, rep(FALSE, 4))
  withr::local_options(spicy.language = "fr")
  fr <- code_book(data.frame(x = 1:2))
  fr$header$date <- as.Date("2026-10-01")
  meta <- code_book_typst_data(fr)$data$meta
  expect_identical(meta$field[[3]], "Généré le")
  expect_identical(meta$value[[3]], "1er octobre 2026")
  # Rows added to the facts must not move the colophon of the cover.
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  expect_false(any(grepl("data.meta.last()", tpl, fixed = TRUE)))
  expect_true(any(grepl(
    "data.meta.find(m => m.key == \"generated_with\")",
    tpl,
    fixed = TRUE
  )))
})

test_that("the data files and their checksums reach the facts of the PDF", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  path <- file.path(dir, "abc.csv")
  writeBin(charToRaw("abc"), path)
  meta <- code_book_typst_data(code_book(
    data.frame(x = 1:2),
    data_files = path,
    checksum = TRUE
  ))$data$meta
  expect_identical(
    meta$key,
    c(
      "observations",
      "variables",
      "data_file",
      "checksum",
      "generated_on",
      "generated_with"
    )
  )
  expect_identical(meta$value[[3]], "abc.csv (CSV, 3\u00A0B)")
  # Only the checksum is set in the code font.
  expect_identical(meta$code, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("French typography spaces the notes of the PDF, not code or addresses", {
  skip_on_cran()
  nb <- "\u00a0"
  thin <- "\u202f"
  fr <- code_book_typo_fr
  # Before %, and inside guillemets: added when not typed.
  expect_identical(fr("50% et 12 %"), paste0("50", nb, "% et 12", nb, "%"))
  expect_identical(
    fr("«mot» et « mot »"),
    paste0("«", nb, "mot", nb, "» et «", nb, "mot", nb, "»")
  )
  # Before : a no-break space, before ; ! ? a narrow one, in place of the
  # typed space only.
  expect_identical(
    fr("Note : a ; b ! c ? d: e;"),
    paste0(
      "Note",
      nb,
      ": a",
      thin,
      "; b",
      thin,
      "! c",
      thin,
      "? d: e",
      thin,
      ";"
    )
  )
  # Already spaced: unchanged, but a no-break space typed before ; ! ?
  # becomes the narrow one.
  done <- paste0("a", nb, ": 5", nb, "% b", thin, "? «", thin, "c", thin, "»")
  expect_identical(fr(done), done)
  expect_identical(fr(paste0("a", nb, "; b")), paste0("a", thin, "; b"))
  # Under the narrow lever of spicy_style(), every space is the narrow one.
  withr::with_options(
    list(spicy.style = spicy_style(punct_space = "narrow")),
    expect_identical(
      fr("50% : «mot» ; `a :b`"),
      paste0(
        "50",
        thin,
        "%",
        thin,
        ": «",
        thin,
        "mot",
        thin,
        "»",
        thin,
        "; `a :b`"
      )
    )
  )
  # Before ; ! ? the narrow space is added when none is typed, before a
  # space, the end of the text or a closing mark.
  expect_identical(
    fr("Oui; non! Pourquoi? (vraiment?) «ah!»"),
    paste0(
      "Oui",
      thin,
      "; non",
      thin,
      "! Pourquoi",
      thin,
      "? (vraiment",
      thin,
      "?) «",
      nb,
      "ah",
      thin,
      "!",
      nb,
      "»"
    )
  )
  # A word or "=" after the mark, or no word before it: not punctuation.
  expect_identical(fr("see ?sochealth, x != y"), "see ?sochealth, x != y")
  expect_identical(fr("a;b"), "a;b")
  # A run of marks takes one space, before its first mark.
  expect_identical(
    fr("Quoi !? Non?!"),
    paste0("Quoi", thin, "!? Non", thin, "?!")
  )
  # A mark right after a code span is spaced as after a word.
  expect_identical(
    fr("Poids : `w`; suite"),
    paste0("Poids", nb, ": `w`", thin, "; suite")
  )
  # Code, web addresses and DOIs keep their characters.
  expect_identical(fr("`50% ; x`"), "`50% ; x`")
  expect_identical(
    fr("https://a.org/b%20c?d=1 : ici"),
    paste0("https://a.org/b%20c?d=1", nb, ": ici")
  )
  expect_identical(fr("doi:10.1000/x%y ok"), "doi:10.1000/x%y ok")
  expect_identical(fr(c(NA, "")), c(NA, ""))
  expect_identical(fr(character()), character())

  # The notes and the sentence on unweighted counts, in French only.
  note <- "Taux de 50% ; voir `a %`."
  en <- code_book_typst_data(code_book(
    data.frame(x = 1),
    notes = note,
    unweighted_note = "Register: 100%."
  ))
  expect_identical(en$data$notes$text, note)
  expect_identical(en$strings$unweighted, "Register: 100%.")
  withr::local_options(spicy.language = "fr")
  cb <- code_book(data.frame(x = 1), notes = paste("-", note))
  d <- code_book_typst_data(cb)
  expect_identical(
    d$data$notes$text,
    paste0("Taux de 50", nb, "%", thin, "; voir `a %`.")
  )
  expect_true(d$data$notes$bullet)
  # The object and the console keep the note as typed.
  expect_identical(cb$header$notes, paste("-", note))
  # The French sentence carries its space already.
  expect_identical(d$strings$unweighted, spicy_str("note_codebook_unweighted"))
  mine <- code_book(data.frame(x = 1), unweighted_note = "Registre : 100%.")
  expect_identical(
    code_book_typst_data(mine)$strings$unweighted,
    paste0("Registre", nb, ": 100", nb, "%.")
  )
})

test_that("the new facts, the title and the French notes compile", {
  skip_without_quarto()
  skip_if_not_installed("pdftools")
  skip_if(getRversion() < "4.5.0", "tools::sha256sum() needs R 4.5.0")
  dir <- withr::local_tempdir()
  data <- file.path(dir, "abc.csv")
  writeBin(charToRaw("abc"), data)
  pdf <- file.path(dir, "cb.pdf")
  withr::with_options(
    list(spicy.language = "fr"),
    code_book(
      data.frame(x = 1:2),
      title = "Survey",
      subtitle = "Wave 2",
      notes = c("Taux de 50% ; «mot» !", "- `a %` : https://a.org/b%20c"),
      unweighted_note = "Registre : **tous** les résidents.",
      data_files = data,
      checksum = TRUE,
      font_size = 24,
      output = pdf
    )
  )
  expect_identical(
    pdftools::pdf_info(pdf)$keys$Title,
    "Codebook – Survey – Wave 2"
  )
  text <- pdftools::pdf_text(pdf)
  # The colophon of the cover, though rows follow the counts.
  expect_match(text[[1]], "Généré avec spicy")
  expect_match(text[[2]], "abc.csv")
  # The checksum stays within the page at the largest text size.
  sha <- "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  words <- pdftools::pdf_data(pdf)[[2]]
  hit <- words[words$text == sha, ]
  expect_identical(nrow(hit), 1L)
  width <- pdftools::pdf_pagesize(pdf)$width[[2]]
  expect_lte(hit$x + hit$width, width - 0.98 * 72)
})

test_that("a note typed with a dash or an asterisk is a list item", {
  notes <- function(x) {
    code_book_typst_data(code_book(data.frame(x = 1), notes = x))$data$notes
  }
  n <- notes(c("Plain.", "- Weight: design.", "* BMI."))
  expect_identical(n$text, c("Plain.", "Weight: design.", "BMI."))
  expect_identical(n$bullet, c(FALSE, TRUE, TRUE))
  # The marker needs its space, at the very start.
  expect_false(any(notes(c("A.", "-B", "*C", " - D"))$bullet))
})

test_that("a note typed '### ' is a heading of level 3 in the PDF", {
  skip_on_cran()
  notes <- function(x) {
    code_book_typst_data(code_book(data.frame(x = 1), notes = x))$data$notes
  }
  n <- notes(c("### Sampling", "Text.", "- Item.", "### A", "### B"))
  expect_identical(n$text, c("Sampling", "Text.", "Item.", "A", "B"))
  expect_identical(n$heading, c(TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(n$bullet, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  # Without the space, or with four hashes, a paragraph as typed.
  edge <- notes(c("###No", "#### Four"))
  expect_false(any(edge$heading))
  expect_identical(edge$text, c("###No", "#### Four"))
  # The markup stays for the template, and French typography applies.
  expect_identical(notes("### **Bold** `q`")$text, "**Bold** `q`")
  withr::local_options(spicy.language = "fr")
  expect_identical(
    notes("### Échantillon : tirage")$text,
    "Échantillon\u00A0: tirage"
  )
  # The template sets the heading at level 3, out of the outline and the
  # bookmarks, in a style of its own.
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  expect_true(any(grepl("show heading.where(level: 3)", tpl, fixed = TRUE)))
  expect_true(any(grepl(
    "heading(level: 3, outlined: false, bookmarked: false, n.text)",
    tpl,
    fixed = TRUE
  )))
})

test_that("the identifier reaches the facts and the sheets of the PDF", {
  skip_on_cran()
  d <- data.frame(hhid = c(1, 1, 2), pid = c(1, 2, 1), age = c(30, 40, 25))
  x <- code_book_typst_data(code_book(d, id = c(hhid, pid)))
  meta <- x$data$meta
  expect_identical(
    meta$key,
    c(
      "observations",
      "variables",
      "identifier",
      "generated_on",
      "generated_with"
    )
  )
  expect_identical(meta$value[[3]], "hhid + pid")
  expect_identical(meta$field[[3]], "Identifier")
  # In the code font, as the names of the variables.
  expect_identical(meta$code, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  ids <- lapply(x$data$vars, `[[`, "id")
  expect_identical(ids[1:2], list("hhid + pid", "hhid + pid"))
  expect_null(ids[[3]])
  expect_identical(x$strings$identifier, "Identifier")
  # Without id, no row and no mark.
  y <- code_book_typst_data(code_book(d))
  expect_false("identifier" %in% y$data$meta$key)
  expect_true(all(vapply(y$data$vars, \(v) is.null(v$id), logical(1))))
  # Described in part: only the sheets of its columns are marked.
  z <- code_book_typst_data(code_book(d, pid, age, id = c(hhid, pid)))
  expect_identical(
    lapply(z$data$vars, `[[`, "id"),
    list("hhid + pid", NULL)
  )
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  expect_true(any(grepl(
    "wide(s.identifier, mono(x.id))",
    tpl,
    fixed = TRUE
  )))
  withr::local_options(spicy.language = "fr")
  fr <- code_book_typst_data(code_book(d, id = c(hhid, pid)))
  expect_identical(fr$data$meta$field[[3]], "Identifiant")
})

test_that("groups reach the list and the index of the PDF", {
  skip_on_cran()
  d <- data.frame(a = 1:2, b = 3:4, c = 5:6)
  x <- code_book_typst_data(code_book(d, groups = list(G = c(c, a))))
  expect_true(x$data$grouped)
  expect_identical(
    vapply(x$data$vars, `[[`, "", "name"),
    c("c", "a", "b")
  )
  expect_identical(
    lapply(x$data$vars, `[[`, "group"),
    list("G", "G", NA_character_)
  )
  expect_identical(x$strings$group, "Group")
  expect_identical(x$strings$other_variables, "Other variables")
  # The index points at the sheets in their new order.
  expect_identical(unlist(x$data$index), c(1L, 2L, 0L))
  # Without groups, nothing changes in the list or the index.
  expect_false(code_book_typst_data(code_book(d))$data$grouped)
  tpl <- readLines(system.file("typst", "codebook.typ", package = "spicy"))
  has <- function(s) any(grepl(s, tpl, fixed = TRUE))
  expect_true(has("heading(level: 2, g)"))
  expect_true(has("if x.group == none { s.other_variables } else { x.group }"))
  expect_true(has("(if data.grouped { (s.group,) } else { () })"))
  # Without groups, the bookmark of a sheet stays at level 2.
  expect_true(has("heading(level: if data.grouped { 3 } else { 2 },"))
  withr::local_options(spicy.language = "fr")
  fr <- code_book_typst_data(code_book(d, groups = list(G = a)))
  expect_identical(fr$strings$other_variables, "Autres variables")
  expect_identical(fr$strings$group, "Groupe")
})

test_that("groups compile, their headings in the bookmarks", {
  skip_without_quarto()
  skip_if_not_installed("pdftools")
  pdf <- withr::local_tempfile(fileext = ".pdf")
  d <- data.frame(bmi = 1:3, job = 4:6, age = 7:9)
  code_book(
    d,
    groups = list("Health block" = bmi, "Work block" = job),
    output = pdf
  )
  toc <- pdftools::pdf_toc(pdf)
  titles <- function(n) vapply(n$children, `[[`, "", "title")
  top <- toc$children
  # The list names the groups; the sheets go group, then its variables.
  list_ <- top[[which(titles(toc) == "List of variables")]]
  expect_identical(
    titles(list_),
    c("Health block", "Work block", "Other variables")
  )
  sheets <- top[[which(titles(toc) == "Variable sheets")]]
  expect_identical(
    titles(sheets),
    c("Health block", "Work block", "Other variables")
  )
  expect_identical(titles(sheets$children[[1]]), "bmi")
  expect_identical(titles(sheets$children[[3]]), "age")
  text <- pdftools::pdf_text(pdf)
  # The index, last, gives the group beside each name.
  index <- text[[length(text)]]
  expect_match(index, "bmi\\s+Health block")
  expect_match(index, "job\\s+Work block")
})

test_that("an identifier and headings in the notes compile", {
  skip_without_quarto()
  skip_if_not_installed("pdftools")
  pdf <- withr::local_tempfile(fileext = ".pdf")
  d <- data.frame(hhid = c(1, 1, 2), pid = c(1, 2, 1), age = c(30, 40, 25))
  code_book(
    d,
    id = c(hhid, pid),
    notes = c("### Sampling frame", "Text.", "### Coding", "### Last"),
    output = pdf
  )
  text <- paste(pdftools::pdf_text(pdf), collapse = "\n")
  expect_match(text, "Identifier\\s+hhid \\+ pid")
  expect_match(text, "Sampling frame", fixed = TRUE)
  expect_false(grepl("###", text, fixed = TRUE))
  # The headings stay out of the bookmarks, which name the variables.
  toc <- unlist(pdftools::pdf_toc(pdf))
  expect_true(any(grepl("hhid", toc, fixed = TRUE)))
  expect_false(any(grepl("Sampling frame|Coding|Last", toc)))
})

test_that("statistics: min and max as the data, summaries at the SD's precision", {
  # The sign of a negative statistic has a test of its own, below.
  withr::local_options(spicy.style = spicy_style(minus_sign = "ascii"))
  d <- data.frame(
    rate = c(-0.001, 0.0034, 0.0051),
    z = as.vector(scale(c(0.1, 0.2, 0.7))),
    zero = c(-0, -0, -0)
  )
  stats <- function(...) {
    vars <- code_book_typst_data(code_book(d, ...))$data$vars
    lapply(vars, \(x) unname(unlist(x$stats)))
  }
  # min, max, mean, sd, median. min and max at the precision of the data,
  # trailing zeros kept; mean, sd and median at three significant digits
  # of the SD. An unrounded variable (a z-score) writes min and max like
  # its summaries, the noise of its mean is zero, and zero is never signed.
  s <- stats()
  expect_identical(
    s[[1]],
    c("-0.0010", "0.0051", "0.00250", "0.00315", "0.00340")
  )
  expect_identical(s[[2]], c("-0.73", "1.14", "0.00", "1.00", "-0.41"))
  expect_identical(s[[3]], c("0", "0", "0", "0", "0"))
  expect_identical(stats(decimal_mark = ",")[[1]][[4]], "0,00315")
  # A column holding Inf: its infinite min and max are written as R
  # writes them, its NaN mean and sd are left out.
  inf <- code_book(data.frame(x = c(1, Inf, -Inf, NaN, 2)))
  expect_identical(
    unlist(code_book_typst_data(inf)$data$vars[[1]]$stats),
    c(min = "-Inf", max = "Inf", median = "1.50")
  )
  expect_identical(typst_literal("a\tb"), "\"a b\"")
})

test_that("a negative statistic takes the minus sign, a code keeps its hyphen", {
  minus <- intToUtf8(0x2212)
  d <- data.frame(
    temp = c(-2.5, -1, 0.5),
    q = labelled::labelled_spss(
      c(1, -9, 1),
      labels = c(Yes = 1, Refused = -9),
      na_values = -9
    )
  )
  data <- function() code_book_typst_data(code_book(d))$data
  x <- data()
  expect_identical(
    unlist(x$vars[[1L]]$stats),
    c(
      min = paste0(minus, "2.5"),
      max = "0.5",
      mean = paste0(minus, "1.00"),
      sd = "1.50",
      median = paste0(minus, "1.00")
    )
  )
  # A code is what a reader types back into a filter: as the data has it.
  expect_identical(x$vars[[2L]]$values$code, c("1", "-9"))
  expect_identical(x$vars[[2L]]$declared_codes, "-9")
  expect_identical(x$declared[[1L]]$code, "-9")
  # `options(spicy.style)` carries the lever, as it carries the mark.
  withr::local_options(spicy.style = spicy_style(minus_sign = "ascii"))
  expect_identical(
    unlist(data()$vars[[1L]]$stats),
    c(min = "-2.5", max = "0.5", mean = "-1.00", sd = "1.50", median = "-1.00")
  )
})

test_that("a time of day has its own row labels on its sheet", {
  skip_if_not_installed("hms")
  d <- data.frame(t = hms::as_hms(c("09:15:00", "08:30:00")))
  out <- code_book_typst_data(code_book(d))
  expect_identical(
    out$data$vars[[1]]$stats,
    list(earliest_time = "08:30:00", latest_time = "09:15:00")
  )
  expect_identical(out$strings$earliest_time, "Earliest time")
  expect_identical(out$strings$latest_time, "Latest time")
  withr::local_options(spicy.language = "fr")
  out <- code_book_typst_data(code_book(d))
  expect_identical(out$strings$earliest_time, "Première heure")
})

test_that("colors merge over the palette, and paper sets the page", {
  d <- data.frame(x = 1)
  look <- attr(code_book(d, colors = c(band = "#112233")), "appearance")
  expect_length(look$colors, 8L)
  expect_identical(
    look$colors[c("primary", "band")],
    c(primary = "#133B52", band = "#112233")
  )
  # A custom band or band_dark brings its zebra or grid, unless given.
  tint <- attr(
    code_book(d, colors = c(band = "#112233", band_dark = "#5F1F1F")),
    "appearance"
  )$colors
  expect_identical(
    tint[c("zebra", "grid")],
    c(zebra = "#889099", grid = "#DFD2D2")
  )
  given <- attr(
    code_book(d, colors = c(band = "#112233", zebra = "#ABCDEF")),
    "appearance"
  )$colors
  expect_identical(given[["zebra"]], "#ABCDEF")
  expect_identical(
    attr(code_book(d), "appearance")$colors[c("zebra", "grid")],
    c(zebra = "#F4F8FA", grid = "#D3DCE2")
  )
  expect_identical(
    look[c("font", "font_code", "paper")],
    list(
      font = "New Computer Modern",
      font_code = "DejaVu Sans Mono",
      paper = "a4"
    )
  )
  letter <- code_book(d, paper = "letter")
  expect_identical(attr(letter, "appearance")$paper, "letter")
  expect_identical(code_book_typst_data(letter)$data$paper, "us-letter")

  bad <- list(
    "#112233",
    c(bandd = "#112233"),
    c(band = "#123"),
    c(band = "red"),
    c(band = NA),
    list(band = "#112233"),
    c(band = "#112233", band = "#445566")
  )
  for (b in bad) {
    expect_error(code_book(d, colors = b), class = "spicy_invalid_input")
  }
  expect_error(code_book(d, paper = "A3"), class = "spicy_invalid_input")
  for (f in list(1, NA_character_, "", c("a", "b"))) {
    expect_error(code_book(d, font = f), class = "spicy_invalid_input")
    expect_error(code_book(d, font_code = f), class = "spicy_invalid_input")
  }
})

test_that("font_size sets the text size of the PDF", {
  d <- data.frame(x = 1)
  expect_identical(attr(code_book(d), "appearance")$font_size, 10)
  big <- code_book(d, font_size = 12L)
  expect_identical(attr(big, "appearance")$font_size, 12)
  expect_identical(code_book_typst_data(big)$data$font_size, 12)
  typ <- withr::local_tempfile(fileext = ".typ")
  code_book(d, font_size = 11.5, output = typ)
  expect_true(any(grepl("font_size: 11.5,", readLines(typ), fixed = TRUE)))
  for (s in list("12", 0, 5, 25, NA_real_, c(10, 12), Inf)) {
    expect_error(code_book(d, font_size = s), class = "spicy_invalid_input")
  }
})

test_that("notes with markup and a font size compile", {
  skip_without_quarto()
  # Cover, about, list, the sheet, index.
  expect_identical(
    cbt_pages(
      cbt_data(),
      q,
      notes = c(
        "See *this*, **that**, and `q`: https://example.org/a, doi:10.1000/x.1.",
        "- It's a list : ok ?"
      ),
      font_size = 12
    ),
    5L
  )
})

test_that("a PDF needs the quarto package and Quarto 1.7", {
  pdf <- file.path(tempdir(), "cb-missing.pdf")
  with_mocked_bindings(
    expect_error(
      code_book(cbt_data(), output = pdf),
      class = "spicy_missing_pkg"
    ),
    spicy_pkg_available = function(pkg) FALSE
  )
  skip_if_not_installed("quarto")
  # No Quarto, then a stale QUARTO_PATH, then a Quarto too old.
  bin <- withr::local_tempfile(lines = "")
  for (found in list(NULL, file.path(tempdir(), "no-quarto"), bin)) {
    local_mocked_bindings(
      quarto_path = function(...) found,
      quarto_version = function() numeric_version("1.6.42"),
      .package = "quarto"
    )
    expect_error(
      code_book(cbt_data(), output = pdf),
      if (identical(found, bin)) "Found Quarto 1.6.42." else "not found",
      fixed = TRUE,
      class = "spicy_missing_quarto"
    )
  }
  expect_false(file.exists(pdf))
})

test_that("Typst's warnings reach the user as one warning", {
  skip_if_not_installed("quarto")
  bin <- withr::local_tempfile(lines = "")
  local_mocked_bindings(
    quarto_path = function(...) bin,
    quarto_version = function() numeric_version("1.7"),
    .package = "quarto"
  )
  # A compile that wrote its PDF and warned twice for the same font, as
  # Typst prints it: each warning, then lines pointing into the source.
  local_mocked_bindings(
    code_book_typst_compile = function(quarto, typ, path) {
      c(
        "warning: unknown font family: nope",
        paste0("  --> ", typ, ":1:16"),
        "",
        "warning: unknown font family: nope",
        "warning: a second warning"
      )
    }
  )
  pdf <- file.path(tempdir(), "cb-warned.pdf")
  w <- expect_warning(
    code_book(cbt_data(), output = pdf),
    class = "spicy_typst_warning"
  )
  expect_s3_class(w, "spicy_passthrough")
  msg <- conditionMessage(w)
  expect_identical(
    lengths(regmatches(msg, gregexpr("unknown font family: nope", msg))),
    1L
  )
  expect_match(msg, "a second warning", fixed = TRUE)
  # The log rides along, without the line naming the temporary source,
  # which is gone.
  expect_no_match(msg, "-->", fixed = TRUE)
  expect_identical(
    w$stderr[c(1L, 4L)],
    c(
      "warning: unknown font family: nope",
      "warning: a second warning"
    )
  )
  expect_false(any(grepl("-->", w$stderr, fixed = TRUE)))
  # A compile without warnings says nothing.
  local_mocked_bindings(
    code_book_typst_compile = function(quarto, typ, path) character()
  )
  expect_no_warning(code_book(cbt_data(), output = pdf))
})

test_that("the fonts of the PDF must be ones Typst lists, exactly", {
  skip_if_not_installed("quarto")
  bin <- withr::local_tempfile(lines = "")
  local_mocked_bindings(
    quarto_path = function(...) bin,
    quarto_version = function() numeric_version("1.7"),
    .package = "quarto"
  )
  local_mocked_bindings(
    code_book_typst_fonts = function(quarto) c("Libertinus Serif", "Arial")
  )
  pdf <- file.path(tempdir(), "cb-fonts.pdf")
  for (f in list(list(font = "libertinus serif"), list(font_code = "Nope"))) {
    expect_error(
      do.call(code_book, c(list(cbt_data(), output = pdf), f)),
      class = "spicy_invalid_input"
    )
  }
  expect_false(file.exists(pdf))
  # A source compiled elsewhere keeps the font as given.
  typ <- withr::local_tempfile(fileext = ".typ")
  code_book(cbt_data(), font = "Nope", output = typ)
  expect_true(any(grepl("font: \"Nope\"", readLines(typ), fixed = TRUE)))
})

test_that("the PDF compiles with the Typst that Quarto bundles", {
  skip_without_quarto()
  pdf <- withr::local_tempfile(fileext = ".pdf")
  res <- withVisible(code_book(
    sochealth,
    authors = c("Jane Doe" = "HESAV"),
    notes = "Fictitious data.",
    output = pdf
  ))
  expect_false(res$visible)
  expect_s3_class(res$value, "spicy_codebook")
  expect_gt(file.size(pdf), 0)
  # Cover, the page about the data, list, eight pages of sheets, index.
  expect_identical(cbt_pages(sochealth), 12L)

  two <- withr::local_tempfile(fileext = ".pdf")
  code_book(
    cbt_data(),
    q,
    n,
    font = "Libertinus Serif",
    font_code = "DejaVu Sans Mono",
    paper = "letter",
    output = two
  )
  expect_gt(file.size(two), 0)
  # Cover, about, list, the two sheets on one page, index.
  expect_identical(
    cbt_pages(cbt_data(), q, n, font = "Libertinus Serif", paper = "letter"),
    5L
  )

  local_mocked_bindings(code_book_typst_source = function(cb) "#let x = (")
  err <- expect_error(
    code_book(cbt_data(), output = two),
    class = "spicy_typst_failed"
  )
  expect_gt(length(err$stderr), 0)
  # The temporary source is gone: the message names the way to inspect it.
  expect_no_match(conditionMessage(err), "file[0-9a-f]+[.]typ")
  expect_match(conditionMessage(err), "output = \"<path>.typ\"", fixed = TRUE)
})

test_that("a sheet taller than a page breaks across pages", {
  skip_without_quarto()
  item <- paste(
    "the school nurse should coordinate the health promotion activities",
    "of the whole school, with parents and teachers"
  )
  labels <- stats::setNames(1:25, sprintf("Item %02d - %s", 1:25, item))
  d <- data.frame(q = labelled::labelled(1:25, labels = labels), n = 1:25)
  # Cover, about, list, the sheet of q on pages 4 and 5, its values
  # continued under a header naming it, the sheet of n, index.
  expect_identical(cbt_pages(d), 6L)
})

test_that("a name past 45 characters compiles on a band row of its own", {
  skip_without_quarto()
  # 91 characters: past 45 in the band, and past 60, so that the list and
  # the index do not keep their rows together.
  long <- paste0(strrep("satisfaction_", 6), strrep("x", 13))
  d <- data.frame(id = 1:3, x = c(1, 2, NA))
  names(d)[[2]] <- long
  expect_identical(nchar(long), 91L)
  # Cover, about, list, the two sheets, index.
  expect_identical(cbt_pages(d), 5L)
})

test_that("the PDF accounts for the categories past `values` in one row", {
  d <- data.frame(f = factor(c("a", "b", "c", "d", "e", "a", "b", NA)))
  rows <- code_book_typst_data(code_book(d, values = 2))$data$vars[[1]]$values
  expect_identical(rows$code, c("a", "b", "", "NA"))
  expect_identical(rows$other, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(rows$label[[3]], "Other categories (3)")
  # 8 observations, 7 valid: a 2, b 2, and 3 in the other categories.
  expect_identical(rows$n[[3]], "3")
  expect_identical(rows$pct[[3]], "37.5")
  expect_identical(rows$valid[[3]], "42.9")
  withr::local_options(spicy.language = "fr")
  rows <- code_book_typst_data(code_book(d, values = 2))$data$vars[[1]]$values
  expect_identical(rows$label[[3]], "Autres modalit\u00e9s (3)")
  # No such row when everything is listed.
  rows <- code_book_typst_data(code_book(d))$data$vars[[1]]$values
  expect_false(any(rows$other))
})

test_that("index_columns settles the columns of the index, or lets the size decide", {
  expect_error(
    code_book(cbt_data(), index_columns = 3),
    class = "spicy_invalid_input"
  )
  expect_error(
    code_book(cbt_data(), index_columns = "2"),
    class = "spicy_invalid_input"
  )
  expect_error(
    code_book(cbt_data(), index_columns = c(1, 2)),
    class = "spicy_invalid_input"
  )
  expect_null(attr(code_book(cbt_data()), "appearance")$index_columns)
  expect_identical(
    attr(code_book(cbt_data(), index_columns = 2), "appearance")$index_columns,
    2L
  )
  d <- code_book_typst_data(code_book(cbt_data(), index_columns = 1))$data
  expect_identical(d$index_columns, 1L)
  expect_null(code_book_typst_data(code_book(cbt_data()))$data$index_columns)
  # The two-column index compiles.
  skip_without_quarto()
  expect_identical(
    cbt_pages(
      cbt_data(),
      q,
      n,
      index_columns = 2,
      font = "Libertinus Serif",
      paper = "letter"
    ),
    5L
  )
})

test_that("the cover dates the codebook in words, in its language", {
  expect_identical(
    code_book_cover_date(as.Date("2026-10-08")),
    "8 October 2026"
  )
  expect_identical(
    code_book_cover_date(as.Date("2026-01-01")),
    "1 January 2026"
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    code_book_cover_date(as.Date("2026-10-08")),
    "8 octobre 2026"
  )
  expect_identical(
    code_book_cover_date(as.Date("2026-08-01")),
    "1er ao\u00fbt 2026"
  )
  expect_identical(
    code_book_cover_date(as.Date("2026-02-15")),
    "15 f\u00e9vrier 2026"
  )
})
