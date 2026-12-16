# Rich outputs: the padding of an aligned cell set as phantoms of the
# characters it stands for, outside the delimiters, letter markers as
# superscripts, and the header labels on the bottom row.

fig <- "\u2007"
ph_open <- "\uE000"
ph_close <- "\uE001"
sup_open <- "\uE002"
sup_close <- "\uE003"

test_that("a padding character becomes a phantom of the digit it stands for", {
  skip_on_cran()
  x <- c("12.34", paste0(fig, "1.20"))
  out <- spicy:::.reg_phantom_cells(x)
  expect_identical(out[[1L]], "12.34")
  expect_identical(out[[2L]], paste0(ph_open, "1", ph_close, "1.20"))
  # The flat version gives back the width of the padded cell.
  expect_identical(spicy:::.cell_marks_flat(out), x)
})

test_that("a padding shared by every cell at a margin is dropped", {
  skip_on_cran()
  x <- c(paste0("1.20", fig), paste0("3.40", fig))
  expect_identical(spicy:::.reg_phantom_cells(x), c("1.20", "3.40"))
  # Inside the cells it separates two statistics and stays.
  y <- c(paste0("1.20", fig, "(0.10)"), paste0("3.40", fig, "(0.20)"))
  expect_identical(spicy:::.reg_phantom_cells(y), y)
})

test_that("a phantom moves out of its delimiters", {
  skip_on_cran()
  x <- c("(12.30)", paste0("(", fig, "1.20)"))
  out <- spicy:::.reg_phantom_cells(x)
  expect_identical(out[[2L]], paste0(ph_open, "1", ph_close, "(1.20)"))
  y <- c("[-0.30, -0.08]", paste0("[", fig, "2.09, ", fig, "5.22]"))
  out <- spicy:::.reg_phantom_cells(y)
  expect_identical(
    out[[2L]],
    paste0(ph_open, "-", ph_close, "[2.09, 5.22]", ph_open, "-", ph_close)
  )
})

test_that("a letter marker and its phantom are superscripts", {
  skip_on_cran()
  x <- c("0.21a", paste0("1.01", fig))
  out <- spicy:::.reg_phantom_cells(x, sup = c("a", ""))
  expect_identical(out[[1L]], paste0("0.21", sup_open, "a", sup_close))
  expect_identical(
    out[[2L]],
    paste0("1.01", ph_open, sup_open, "a", sup_close, ph_close)
  )
  # A symbol marker stays on the line.
  y <- spicy:::.reg_phantom_cells(
    c("0.21*", paste0("1.01", fig)),
    sup = c("*", "")
  )
  expect_false(any(grepl(sup_open, y, fixed = TRUE)))
  # The exponent of a number is no marker.
  expect_identical(spicy:::.reg_star_at("1.2e-05", "e"), 0L)
  expect_identical(spicy:::.reg_star_at("1.25a", "a"), 5L)
})

test_that("a lone dash goes to the last digit before the decimal mark", {
  skip_on_cran()
  dash <- "\u2013"
  x <- c(
    paste0("12.30", fig, "[11.00, 13.60]"),
    paste0(dash, strrep(fig, 19L))
  )
  out <- spicy:::.reg_phantom_cells(x)
  flat <- spicy:::.cell_marks_flat(out)
  expect_identical(regexpr(dash, flat[[2L]], fixed = TRUE)[[1L]], 2L)
  expect_identical(nchar(flat[[2L]]), nchar(flat[[1L]]))
  # Without a decimal mark in the other cells, it stays.
  y <- c("<.001", paste0(dash, strrep(fig, 4L)))
  expect_identical(
    spicy:::.cell_marks_flat(spicy:::.reg_phantom_cells(y))[[2L]],
    y[[2L]]
  )
})

test_that("each engine sets the phantom and the superscript in its markup", {
  skip_on_cran()
  x <- paste0(ph_open, "1 ", ph_close, "0.21", sup_open, "a", sup_close)
  expect_identical(
    spicy:::.cell_marks_tt(x, "typst"),
    "#hide[1\u00A0];0.21#super[a];"
  )
  expect_identical(
    spicy:::.cell_marks_tt(x, "latex"),
    "\\phantom{1~}0.21\\textsuperscript{a}"
  )
  expect_match(
    spicy:::.cell_marks_tt(x, "html"),
    "visibility:hidden.*<sup>a</sup>"
  )
  expect_identical(
    spicy:::.cell_marks_tt(x, "markdown"),
    paste0(strrep(fig, 2L), "0.21a")
  )
})

test_that("the legend of the letter markers sets them as superscripts", {
  skip_on_cran()
  s <- "Note. a p\u00A0<\u00A0.001, b p\u00A0<\u00A0.01."
  expect_identical(
    spicy:::.cell_legend_sup(s, c("a", "b"), "html"),
    "Note. <sup>a</sup> p\u00A0<\u00A0.001, <sup>b</sup> p\u00A0<\u00A0.01."
  )
  expect_identical(
    spicy:::.cell_legend_sup("a p~\\<~.001", "a", "typst"),
    "#super[a]; p~\\<~.001"
  )
  expect_identical(spicy:::.cell_legend_sup(s, character(0), "html"), s)
})

test_that("tinytable, gt and flextable set the cells of a letter-starred table", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  args <- list(
    fit,
    show_columns = c("b", "se", "ci", "p"),
    se_layout = "below",
    ci_layout = "below",
    stars = c(a = 0.001, b = 0.01, c = 0.05)
  )
  tt <- do.call(table_regression, c(args, output = "tinytable"))
  typ <- tinytable::save_tt(tt, output = "typst")
  expect_match(typ, "#hide[", fixed = TRUE)
  expect_match(typ, "#super[", fixed = TRUE)
  expect_false(grepl("\uE000|\uE002", typ))
  tex <- tinytable::save_tt(tt, output = "latex")
  expect_match(tex, "\\phantom{", fixed = TRUE)
  expect_match(tex, "\\textsuperscript{", fixed = TRUE)

  g <- do.call(table_regression, c(args, output = "gt"))
  html <- gt::as_raw_html(g, inline_css = FALSE)
  expect_match(html, "visibility:hidden", fixed = TRUE)
  expect_match(html, "<sup>c</sup>", fixed = TRUE)
  expect_false(grepl("\uE000|\uE002", html))

  ft <- do.call(table_regression, c(args, output = "flextable"))
  txt <- ft$body$dataset
  expect_false(any(grepl("\uE000|\uE002", unlist(txt))))
  cells <- attr(ft, "spicy_cells")
  expect_true(any(cells$groups > 0L))
  word <- spicy:::.spicy_ft_word_tabs(ft)
  tabs <- word$body$styles$pars$tabs$data
  expect_true(any(nzchar(tabs[!is.na(tabs)])))
})

test_that("the Word text of a cell drops its phantoms before the decimal mark", {
  skip_on_cran()
  x <- paste0(
    ph_open,
    "-",
    ph_close,
    "[2.09, ",
    ph_open,
    "-",
    ph_close,
    "5.22]"
  )
  expect_identical(
    spicy:::.spicy_ft_tab_text(x, ".", fig),
    paste0("[2.09, ", fig, "5.22]")
  )
  expect_identical(spicy:::.spicy_ft_tab_text("0.21", ".", fig), "0.21")
})

test_that("a one-line header label sits on the bottom row", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  tt <- table_regression(fit, output = "tinytable")
  expect_true(all(c("B", "SE", "p") %in% tt@names))
  ft <- table_regression(fit, output = "flextable")
  hdr <- ft$header$dataset
  last <- unlist(hdr[nrow(hdr), ], use.names = FALSE)
  expect_true(all(c("B", "SE", "p") %in% last))
  g <- table_regression(fit, output = "gt")
  labs <- vapply(g[["_boxhead"]]$column_label, as.character, character(1))
  expect_true(all(c("B", "SE", "p") %in% labs))
})

test_that("a hyphen in a phantom takes the minus sign", {
  skip_on_cran()
  minus <- "\u2212"
  x <- paste0(ph_open, "12-", ph_close, "0.03")
  expect_identical(
    spicy:::.cell_marks_minus(x),
    paste0(ph_open, "12", minus, ph_close, "0.03")
  )
  expect_identical(spicy:::.cell_marks_minus("-0.03"), "-0.03")
  expect_identical(
    spicy:::.spicy_gt_phantom_minus("\\phantom{12-}0.03 & -1"),
    paste0("\\phantom{12", minus, "}0.03 & -1")
  )
})

test_that("gt knitted to Typst writes its cells and legend as raw Typst", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("knitr")
  withr::local_options(knitr.in.progress = TRUE)
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  knitr::opts_knit$set(rmarkdown.pandoc.to = "typst")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old), add = TRUE)
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  g <- table_regression(
    fit,
    show_columns = c("b", "se", "p"),
    se_layout = "below",
    stars = c(a = 0.001, b = 0.01, c = 0.05),
    output = "gt"
  )
  html <- gt::as_raw_html(g, inline_css = FALSE)
  expect_match(html, "data-qmd=\"`#hide[", fixed = TRUE)
  expect_match(html, "#super[c];`{=typst}", fixed = TRUE)
  expect_false(grepl("visibility:hidden", html, fixed = TRUE))
  # The cell's text is escaped for Typst, the markup is not.
  expect_identical(
    spicy:::.cell_marks_qmd_typst(paste0("0.21*", ph_open, "1", ph_close)),
    paste0(
      "<span data-qmd=\"`0.21\\*#hide[1];`{=typst}\"></span>"
    )
  )
  # The spaces after a label do not break in a narrow column.
  expect_match(
    spicy:::.cell_marks_qmd_typst(paste0(
      "g = ",
      ph_open,
      "1",
      ph_close,
      "0.02"
    )),
    "`g~\\=~#hide[1];0.02`",
    fixed = TRUE
  )
})

test_that("Word sets a cell of several statistics flush left, unchanged", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  ft <- table_regression(fit, ci_layout = "inline", output = "flextable")
  word <- spicy:::.spicy_ft_word_tabs(ft)
  # No tab stop: the inline column keeps its figure spaces.
  tabs <- word$body$styles$pars$tabs$data[, 2L]
  expect_false(any(nzchar(tabs[!is.na(tabs)])))
  expect_identical(
    unname(word$body$styles$pars$text.align$data[2L, 2L]),
    "left"
  )
  # A flextable built otherwise is left as it is.
  plain <- flextable::flextable(data.frame(a = "1.2"))
  expect_identical(spicy:::.spicy_ft_word_tabs(plain), plain)
})

test_that("a missing thousands separator and a style's brackets pad as the rest", {
  skip_on_cran()
  # A space that stands for a missing separator joins the phantom.
  spicy:::.style_push(list(big_mark = " "))
  out <- spicy:::.reg_phantom_cells(c(
    "1 234.50",
    paste0(fig, " ", fig, "12.50")
  ))
  spicy:::.style_pop()
  expect_identical(out[[2L]], paste0(ph_open, "1 2", ph_close, "12.50"))
  # The brackets of a style are delimiters too.
  spicy:::.style_push(list(ci_brackets = c("{", "}")))
  on.exit(spicy:::.style_pop(), add = TRUE)
  expect_true("{" %in% spicy:::.reg_cell_delims()$open)
  out <- spicy:::.reg_phantom_cells(c(
    "{1.20, 3.40}",
    paste0("{", fig, "1.2, 3.40}")
  ))
  expect_identical(out[[2L]], paste0(ph_open, "1", ph_close, "{1.2, 3.40}"))
})

test_that("cells with nothing to pad come back as they are", {
  skip_on_cran()
  expect_identical(spicy:::.reg_phantom_cells(c(NA, "")), c(NA, ""))
  blank <- paste(rep(fig, 4L), collapse = "")
  # A cell of padding only is left empty.
  expect_identical(
    spicy:::.reg_phantom_cells(c("1.20", blank)),
    c("1.20", "")
  )
  # An opening delimiter with no closing one keeps its phantoms.
  out <- spicy:::.reg_phantom_cells(c("(1.20", paste0("(", fig, "1.2")))
  expect_identical(out[[2L]], paste0("(", ph_open, "1", ph_close, "1.2"))
  # A closed pair with no phantom inside, a marker after it.
  out <- spicy:::.reg_phantom_cells(c("(1.20)*", paste0("(1.20)", fig)))
  expect_identical(out[[2L]], paste0("(1.20)", ph_open, "*", ph_close))
  body <- data.frame(a = c("", NA), stringsAsFactors = FALSE)
  res <- spicy:::.reg_phantom_body(body, list(list(1:2)), list(NULL))
  expect_identical(res$a, body$a)
  expect_identical(
    spicy:::.cell_legend_sup("a p < .001", "a", "console"),
    "a p < .001"
  )
  expect_identical(
    spicy:::.spicy_ft_text_widths(c("", ""), "Arial", 10),
    c(0, 0)
  )
})

test_that("the engines leave a table without marks alone", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  skip_if_not_installed("gt")
  ft <- flextable::flextable(data.frame(a = "1"))
  expect_identical(spicy:::.spicy_ft_cell_marks(ft, data.frame(a = "1")), ft)
  g <- gt::gt(data.frame(a = "1"))
  expect_identical(spicy:::.spicy_gt_cell_marks(g), g)
})

test_that("Word widens a column too narrow for its tab stop", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  ft <- flextable::width(
    table_regression(fit, output = "flextable"),
    width = 0.1
  )
  word <- spicy:::.spicy_ft_word_tabs(ft)
  expect_gt(sum(word$body$colwidths), sum(ft$body$colwidths))
})

test_that("a label before the number keeps its place, the phantom after it", {
  skip_on_cran()
  x <- c("g = -0.14", paste0(fig, "g = 0.02"))
  out <- spicy:::.reg_phantom_cells(x)
  expect_identical(out[[2L]], paste0("g = ", ph_open, "-", ph_close, "0.02"))
  # Without the same label in another cell, the padding stays in front.
  y <- c("-0.14", paste0(fig, "g0.2"))
  expect_identical(
    spicy:::.reg_phantom_cells(y)[[2L]],
    paste0(ph_open, "-", ph_close, "g0.2")
  )
})

test_that("Word drops the phantom of a marker in a cell of several statistics", {
  skip_on_cran()
  nn <- "\u202f"
  x <- paste0(
    ph_open,
    "1",
    ph_close,
    "-0.91",
    ph_open,
    "***",
    nn,
    ph_close,
    "(1.60)",
    ph_open,
    "]",
    ph_close
  )
  expect_identical(
    spicy:::.spicy_ft_inline_text(x, fig),
    paste0(fig, "-0.91", nn, "(1.60)")
  )
  expect_identical(spicy:::.spicy_ft_inline_text("1.2", fig), "1.2")
})

test_that("a descriptive frame gets the phantoms of a stacked panel", {
  skip_on_cran()
  df <- data.frame(
    v = c("a", "b", "c"),
    n = c("475", paste0(fig, "14"), paste0(fig, fig, fig))
  )
  out <- spicy:::.desc_cell_marks(df, 2L)
  expect_identical(out$n, c("475", paste0(ph_open, "4", ph_close, "14"), ""))
  expect_identical(out$v, df$v)
  expect_true(is.matrix(attr(out, "spicy_cell_groups")))
})

test_that("the delimiters of a cell move its phantoms at the edges too", {
  skip_on_cran()
  delims <- spicy:::.reg_cell_delims()
  # An empty pair holds no phantom.
  tok <- list(g = c("(", ")", "1"), t = c("v", "v", "p"), u = logical(3))
  expect_identical(spicy:::.reg_phantom_unbracket(tok, delims), tok)
  # A closing delimiter at the end of the cell.
  tok <- list(
    g = c("(", "1", "2", ")"),
    t = c("v", "p", "v", "v"),
    u = logical(4)
  )
  out <- spicy:::.reg_phantom_unbracket(tok, delims)
  expect_identical(out$g, c("1", "(", "2", ")"))
  # A missing thousands separator at the first place of a cell.
  spicy:::.style_push(list(big_mark = " "))
  on.exit(spicy:::.style_pop(), add = TRUE)
  x <- c("1 234.50", paste0(" ", fig, fig, "12.50"))
  out <- spicy:::.reg_phantom_cells(x)
  expect_identical(nchar(spicy:::.cell_marks_flat(out)), nchar(x))
  expect_true(spicy:::.cell_marks_has(out[[2L]]))
})

test_that("a cell of an estimate, its standard error and its interval keeps each delimiter against its number", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  mt <- transform(mtcars, wt_k = wt / 100)
  fit <- lm(mpg ~ wt_k + hp, data = mt)
  ft <- table_regression(
    fit,
    se_layout = "inline",
    ci_layout = "inline",
    output = "flextable"
  )
  cells <- gsub("\u2212", "-", attr(ft, "spicy_cells")$marked$B[1:3])
  # The widest cell, "-387.78 (63.27) [-517.19, -258.37]", has no phantom.
  # In the cell of the intercept, the phantom in the parenthesis goes
  # before it, and the interval after it moves its own phantoms out of
  # its brackets.
  expect_identical(
    cells[[1L]],
    paste0(
      ph_open,
      "-3",
      ph_close,
      "37.23",
      fig,
      ph_open,
      "6",
      ph_close,
      "(1.60)",
      fig,
      ph_open,
      "-5",
      ph_close,
      "[33.96, 40.50]",
      ph_open,
      "-2",
      ph_close
    )
  )
  expect_false(spicy:::.cell_marks_has(cells[[2L]]))
  # Every cell keeps the width of the widest.
  expect_identical(
    nchar(spicy:::.cell_marks_flat(cells)),
    rep(nchar(cells[[2L]]), 3L)
  )
})
