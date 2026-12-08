# spicy_style(punct_space = ): the narrow no-break space (U+202F) of
# French typography before ":", ";", "!", "?", "%" and inside the
# guillemets, in the strings of a language set only.

narrow <- spicy_style(punct_space = "narrow")

# The two spaces made visible, so that a snapshot shows which one is set.
ps_show <- function(x) {
  x <- gsub("\u00a0", "<U+00A0>", x, fixed = TRUE)
  gsub("\u202f", "<U+202F>", x, fixed = TRUE)
}

ps_print <- function(x) paste(capture.output(print(x)), collapse = "\n")

ps_data <- function() {
  data.frame(
    g = factor(c("a", "b", "b", NA, "a", "b")),
    h = factor(c("x", "y", "x", "y", "x", "y"))
  )
}

test_that("punct_space takes \"nbsp\" or \"narrow\", and no theme sets it", {
  expect_null(spicy_style()$punct_space)
  expect_identical(spicy_style(punct_space = "nbsp")$punct_space, "nbsp")
  expect_identical(narrow$punct_space, "narrow")
  for (bad in list("thin", "", NA_character_, c("nbsp", "narrow"), 1, TRUE)) {
    expect_error(
      spicy_style(punct_space = bad),
      "`punct_space` must be one of",
      class = "spicy_invalid_input"
    )
  }
  for (theme in spicy_style_names()) {
    expect_null(spicy_style(theme)$punct_space)
  }
  expect_identical(
    spicy_style("apa", punct_space = "narrow")$punct_space,
    "narrow"
  )
})

test_that("every French string takes the narrow space, and no hole breaks", {
  fr <- spicy:::.spicy_strings_fr
  withr::local_options(spicy.language = "fr", spicy.style = narrow)
  got <- vapply(names(fr), spicy_str, character(1))
  # No no-break space left before the punctuation or inside the guillemets.
  expect_false(any(grepl("\u00a0[:;!?\u00bb]", got)))
  expect_false(any(grepl("\u00ab\u00a0", got)))
  expect_false(any(grepl("\u00a0%(%|[^-+#0-9.$sdifeEgGxX%])", got)))
  expect_false(any(grepl("\u00a0%$", got)))
  # The other no-break spaces stay where they were: only the character
  # changes, and only at the places the rule names.
  changed <- got != fr
  expect_gt(sum(changed), 150L)
  expect_identical(
    unname(gsub("\u202f", "\u00a0", got, fixed = TRUE)),
    unname(fr)
  )
  expect_identical(
    unname(nchar(gsub("[^\u202f]", "", got))),
    unname(lengths(regmatches(
      fr,
      gregexpr(spicy:::.SPICY_PUNCT_SPACE_RX, fr, perl = TRUE)
    )))
  )
  expect_true(all(grepl(
    "\u202f([:;!?%\u00bb])|\u00ab\u202f",
    got[changed]
  )))
  # "=", "<", ">" and the hole of a template keep U+00A0.
  expect_identical(spicy_str("note_p_prefix_lt"), fr[["note_p_prefix_lt"]])
  expect_identical(spicy_str("note_min_expected"), fr[["note_min_expected"]])
  # Every template still takes the arguments its English default asks for.
  en <- spicy:::.spicy_strings
  for (k in names(fr)) {
    expect_true(spicy:::.spicy_holes_compatible(got[[k]], en[[k]]), info = k)
  }
})

test_that("\"nbsp\" and no lever leave the French strings byte for byte", {
  fr <- spicy:::.spicy_strings_fr
  withr::local_options(spicy.language = "fr")
  expect_identical(vapply(names(fr), spicy_str, character(1)), fr)
  withr::local_options(spicy.style = spicy_style(punct_space = "nbsp"))
  expect_identical(vapply(names(fr), spicy_str, character(1)), fr)
})

test_that("the lever has no effect in English", {
  en <- spicy:::.spicy_strings
  withr::local_options(spicy.style = narrow)
  expect_identical(vapply(names(en), spicy_str, character(1)), en)
  withr::local_options(spicy.language = "en")
  expect_identical(vapply(names(en), spicy_str, character(1)), en)
  d <- ps_data()
  expect_identical(
    ps_print(table_categorical(d, g, by = h, style = narrow)),
    ps_print(table_categorical(d, g, by = h))
  )
})

test_that("the user's text keeps its spaces", {
  withr::local_options(
    spicy.language = "fr",
    spicy.labels = list(note_label = "Lib\u00a0: %s")
  )
  withr::local_options(spicy.style = narrow)
  expect_identical(spicy_str("note_label"), "Lib\u00a0: %s")
  d <- ps_data()
  out <- ps_print(table_categorical(
    d,
    g,
    by = h,
    note_add = "Enqu\u00eate \u00ab\u00a0pilote\u00a0\u00bb\u00a0; 95\u00a0%.",
    note_source = "Source\u00a0: donn\u00e9es fictives."
  ))
  expect_match(
    out,
    "Enqu\u00eate \u00ab\u00a0pilote\u00a0\u00bb\u00a0; 95\u00a0%.",
    fixed = TRUE
  )
  expect_match(out, "Source\u00a0: donn\u00e9es fictives.", fixed = TRUE)
  # The note spicy writes takes the narrow space.
  expect_match(out, "Valeur\u00a0p\u202f:", fixed = TRUE)
})

test_that("a table call's style reaches its strings, and wins over the option", {
  withr::local_options(spicy.language = "fr")
  d <- ps_data()
  out <- ps_print(table_categorical(d, g, by = h, style = narrow))
  expect_match(out, "\u202f:", fixed = TRUE)
  expect_no_match(out, "\u00a0:", fixed = TRUE)
  withr::local_options(spicy.style = narrow)
  out <- ps_print(table_categorical(
    d,
    g,
    by = h,
    style = spicy_style(punct_space = "nbsp")
  ))
  expect_match(out, "\u00a0:", fixed = TRUE)
  expect_no_match(out, "\u202f", fixed = TRUE)
})

test_that("freq() and cross_tab() read the lever from options(spicy.style)", {
  withr::local_options(spicy.language = "fr")
  d <- ps_data()
  expect_no_match(ps_print(freq(d$g)), "\u202f", fixed = TRUE)
  # A theme named in the option never sets the lever.
  withr::local_options(spicy.style = "apa")
  expect_no_match(ps_print(freq(d$g)), "\u202f", fixed = TRUE)
  withr::local_options(spicy.style = narrow)
  out <- ps_print(freq(d$g))
  expect_match(out, "\u202f:", fixed = TRUE)
  expect_no_match(out, "\u00a0:", fixed = TRUE)
  ct <- ps_print(cross_tab(d, g, h))
  expect_match(ct, "\u202f:", fixed = TRUE)
  expect_no_match(ct, "\u00a0:", fixed = TRUE)
})

test_that("varlist() titles its window with the lever of options(spicy.style)", {
  withr::local_options(spicy.language = "fr")
  expect_identical(varlist_title(quote(d)), "vl\u00a0: d")
  withr::local_options(spicy.style = narrow)
  expect_identical(varlist_title(quote(d)), "vl\u202f: d")
  expect_identical(varlist_title(quote(d[1:3])), "vl\u202f: d*")
})

test_that("code_book() reads the lever from options(spicy.style)", {
  withr::local_options(spicy.language = "fr")
  d <- ps_data()
  before <- ps_print(code_book(d))
  expect_match(before, "Observations\u00a0:", fixed = TRUE)
  withr::local_options(spicy.style = narrow)
  out <- ps_print(code_book(d))
  expect_match(out, "Observations\u202f:", fixed = TRUE)
  expect_match(out, "pond\u00e9r\u00e9s\u202f:", fixed = TRUE)
  expect_no_match(out, "\u00a0:", fixed = TRUE)
  # The Typst source of the PDF writes the same note.
  typ <- withr::local_tempfile(fileext = ".typ")
  code_book(d, output = typ)
  src <- paste(readLines(typ, encoding = "UTF-8"), collapse = "\n")
  expect_match(src, "pond\u00e9r\u00e9s\u202f:", fixed = TRUE)
})

test_that("a theme's own header still applies under the narrow space", {
  # A header key whose French string holds a no-break space before a
  # colon: `.style_header()` must recognise it as the language's own
  # word once the space is narrowed, and give the theme's word.
  withr::local_options(spicy.language = "fr")
  spicy:::.style_push(list(
    punct_space = "narrow",
    headers = c(note_class = "note_data")
  ))
  withr::defer(spicy:::.style_pop())
  expect_identical(
    spicy:::.style_header("note_class"),
    "Donn\u00e9es\u202f: %s"
  )
})

test_that("a French table with the narrow space is pinned: console and Typst", {
  withr::local_options(spicy.language = "fr", width = 100)
  d <- ps_data()
  expect_snapshot(cat(ps_show(ps_print(table_categorical(
    d,
    g,
    by = h,
    style = narrow
  )))))
  skip_if_not_installed("tinytable")
  typ <- tinytable::save_tt(
    table_categorical(d, g, by = h, style = narrow, output = "tinytable"),
    output = "typst"
  )
  # The note's cell only: the rest of the Typst source is pinned elsewhere.
  note <- grep("Note.", strsplit(typ, "\n", fixed = TRUE)[[1L]], value = TRUE)
  expect_snapshot(cat(ps_show(note)))
})

test_that("LaTeX sets the narrow space as no-break glue, not a kern", {
  # Under babel's French a kern such as `\,` and babel's own space before
  # ":" and ";" add up; babel replaces glue instead.
  expect_identical(
    spicy:::.spicy_latex_unicode("Note\u202f: a\u202f; 5\u202f%"),
    paste0(
      "Note\\nobreak\\hskip.16667em\\relax : ",
      "a\\nobreak\\hskip.16667em\\relax ; ",
      "5\\nobreak\\hskip.16667em\\relax %"
    )
  )
})
