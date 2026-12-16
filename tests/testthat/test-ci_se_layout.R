# ci_layout = "inline" and se_layout = "inline": the statistics set in the
# cell of their estimate, "0.52 (0.11) [0.30, 0.74]", in every output.

fit_in <- function() lm(mpg ~ wt, data = mtcars)

# The text of a rich engine's cells, its figure spaces and minus signs as
# plain spaces and hyphens.
norm_cells <- function(z) {
  z <- unlist(lapply(z, as.character))
  z <- gsub("\u2007", " ", z, fixed = TRUE)
  gsub("\u2212", "-", z, fixed = TRUE)
}

test_that("the console sets the interval after the estimate", {
  skip_on_cran()
  x <- table_regression(fit_in(), ci_layout = "inline")
  out <- capture.output(print(x))
  expect_true(any(grepl("B [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("37.29 [33.45, 41.12]", out, fixed = TRUE)))
  expect_false("95% CI" %in% names(x))
})

test_that("the SE goes between parentheses, before the interval", {
  skip_on_cran()
  x <- table_regression(
    fit_in(),
    se_layout = "inline",
    ci_layout = "inline"
  )
  out <- capture.output(print(x))
  expect_true(any(grepl("B (SE) [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("37.29 (1.88) [33.45, 41.12]", out, fixed = TRUE)))
  y <- table_regression(fit_in(), se_layout = "inline")
  out_y <- capture.output(print(y))
  expect_true(any(grepl("B (SE)", out_y, fixed = TRUE)))
  expect_true(any(grepl("95% CI", out_y, fixed = TRUE)))
})

test_that("the typed view keeps its numbers and records the cell", {
  skip_on_cran()
  x <- table_regression(fit_in(), ci_layout = "inline", se_layout = "inline")
  s <- attr(x, "structured")
  g <- s$col_meta[["B"]]$in_cell
  expect_identical(g$se, "SE")
  expect_length(g$ci, 2L)
  expect_identical(g$label, "B (SE) [95% CI]")
  expect_true(all(c("B", "SE", g$ci) %in% names(s$body)))
  expect_true(is.numeric(s$body[["SE"]]))
  expect_identical(s$ci_pairs[[1L]]$layout, "inline")
  expect_identical(s$ci_pairs[[1L]]$anchor, "B")
})

test_that("the engine view prints one cell and drops the SE and the bounds", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(m, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  expect_length(v$ci_pairs, 0L)
  expect_false(any(c("SE", "95% CI: LL") %in% names(v$body)))
  expect_identical(v$col_meta[["B"]]$display_label, "B (SE) [95% CI]")
  cells <- v$col_meta[["B"]]$display_cells
  expect_true("33.99 (1.89) [30.12, 37.86]" %in% cells)
  # Padded, every cell has one width and the intervals open in one place.
  b <- spicy:::.format_structured_to_string_body(v)
  b <- spicy:::.pad_for_decimal_align(b, v)
  filled <- b[["B"]][nzchar(b[["B"]])]
  expect_gt(length(filled), 0L)
  expect_length(unique(nchar(filled)), 1L)
  coef <- v$body$.row_role %in% c("coef", "level")
  open <- regexpr("[", b[["B"]][coef], fixed = TRUE)
  expect_length(unique(open), 1L)
})

test_that("each rich engine prints the cell under its header", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  cell <- "37.29 [33.45, 41.12]"
  tt <- table_regression(fit_in(), ci_layout = "inline", output = "tinytable")
  expect_true(any(grepl(cell, norm_cells(tt@data), fixed = TRUE)))
  g <- table_regression(fit_in(), ci_layout = "inline", output = "gt")
  expect_true(any(grepl(cell, norm_cells(g[["_data"]]), fixed = TRUE)))
  ft <- table_regression(fit_in(), ci_layout = "inline", output = "flextable")
  d <- flextable::information_data_chunk(ft)
  body_txt <- norm_cells(d$txt[d$.part == "body"])
  expect_true(any(grepl(cell, body_txt, fixed = TRUE)))
  expect_true("B [95% CI]" %in% d$txt[d$.part == "header"])
})

test_that("Excel and the data frame hold the cell as text", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    fit_in(),
    ci_layout = "inline",
    output = "excel",
    excel_path = f
  )
  sheet <- openxlsx2::wb_to_df(openxlsx2::wb_load(f), col_names = FALSE)
  expect_true(any(grepl("37.29 [33.45, 41.12]", unlist(sheet), fixed = TRUE)))
  df <- table_regression(fit_in(), ci_layout = "inline", output = "data.frame")
  expect_true("B [95% CI]" %in% names(df))
  expect_type(df[["B [95% CI]"]], "character")
  expect_true("37.29 [33.45, 41.12]" %in% df[["B [95% CI]"]])
  expect_false(any(grepl("LL|UL", names(df))))
  expect_true(is.numeric(df[["SE"]]))
})

test_that("stars follow the estimate, a reference level keeps its dash", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(m, ci_layout = "inline", stars = TRUE)
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  cells <- v$col_meta[["B"]]$display_cells
  expect_gt(sum(!is.na(cells)), 0L)
  expect_true(any(grepl("^-3\\.21\\*+ \\[", cells)))
  out <- capture.output(print(x))
  ref <- out[grepl("4 (ref.)", out, fixed = TRUE)]
  expect_length(ref, 1L)
  expect_false(grepl("[", ref, fixed = TRUE))
})

test_that("headers compose with column_labels, styles and French", {
  skip_on_cran()
  x <- table_regression(
    fit_in(),
    ci_layout = "inline",
    se_layout = "inline",
    column_labels = c(b = "Coef.", se = "Std. err.")
  )
  expect_identical(
    attr(x, "structured")$col_meta[["Coef."]]$in_cell$label,
    "Coef. (Std. err.) [95% CI]"
  )
  y <- table_regression(
    fit_in(),
    ci_layout = "inline",
    style = spicy_style(ci_sep = " to ", ci_brackets = c("(", ")")),
    output = "data.frame"
  )
  expect_true("37.29 (33.45 to 41.12)" %in% y[["B (95% CI)"]])
  withr::local_options(spicy.language = "fr")
  z <- table_regression(
    fit_in(),
    ci_layout = "inline",
    decimal_mark = ",",
    output = "data.frame"
  )
  expect_true("B [95% CI]" %in% names(z))
  expect_true("37,29 [33,45; 41,12]" %in% z[["B [95% CI]"]])
})

test_that("a statistic without its estimate keeps a column, with a warning", {
  skip_on_cran()
  expect_warning(
    x <- table_regression(
      fit_in(),
      show_columns = c("se", "ci", "p"),
      ci_layout = "inline",
      se_layout = "inline"
    ),
    "`SE`, `95% CI`",
    class = "spicy_ignored_arg"
  )
  expect_true(all(c("SE", "95% CI") %in% names(x)))
  expect_identical(attr(x, "structured")$ci_pairs[[1L]]$layout, "joined")
  expect_warning(
    df <- table_regression(
      fit_in(),
      show_columns = c("se", "ci", "p"),
      ci_layout = "inline",
      output = "data.frame"
    ),
    class = "spicy_ignored_arg"
  )
  expect_true("95% CI" %in% names(df))
})

test_that("panels of different widths align part by part", {
  skip_on_cran()
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(disp ~ wt + factor(cyl), data = mtcars)
  # The column of the opening of an interval or of an SE, on the
  # coefficient rows of the console.
  at <- function(out, re) {
    rows <- out[grepl("\\[ *-?[0-9]+\\.", out)]
    expect_gt(length(rows), 3L)
    unique(regexpr(re, rows))
  }
  s <- table_stack(
    table_regression(a, ci_layout = "inline", se_layout = "inline"),
    table_regression(b, ci_layout = "inline", se_layout = "inline")
  )
  out <- capture.output(print(s))
  expect_true(any(grepl("37.29 ( 1.88) [ 33.45,  41.12]", out, fixed = TRUE)))
  expect_length(at(out, "\\[ *-?[0-9]"), 1L)
  expect_length(at(out, "\\( *[0-9]"), 1L)
  # The engines: one width for every cell of the column.
  v <- spicy:::.reg_engine_view(attr(s, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )
  filled <- p[[2L]][nzchar(p[[2L]])]
  expect_gt(length(filled), 0L)
  expect_length(unique(nchar(filled)), 1L)
  j <- table_stack(
    table_regression(a, ci_layout = "joined"),
    table_regression(b, ci_layout = "joined")
  )
  out_j <- capture.output(print(j))
  expect_length(at(out_j, "\\[ *-?[0-9]"), 1L)
  vj <- spicy:::.reg_engine_view(attr(j, "structured"))
  pj <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(vj),
    vj
  )
  ci <- pj[["95% CI"]][nzchar(pj[["95% CI"]])]
  expect_gt(length(ci), 0L)
  expect_length(unique(nchar(ci)), 1L)
})

test_that("align = \"center\" centers the dash of a reference level", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(
    m,
    ci_layout = "inline",
    se_layout = "inline",
    align = "center"
  )
  out <- capture.output(print(x))
  ref <- out[grepl("4 (ref.)", out, fixed = TRUE)]
  coef <- out[grepl("(Intercept)", out, fixed = TRUE)]
  expect_length(ref, 1L)
  # The dash sits under the middle of the cells, not at their left edge.
  open <- regexpr("[0-9]", coef)
  expect_gt(regexpr("\u2013", ref), open + 5L)
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  b <- spicy:::.format_structured_to_string_body(v)
  expect_true("\u2013" %in% b[["B"]])
})

test_that("se_layout is ignored with a warning when no SE is shown", {
  skip_on_cran()
  expect_warning(
    table_regression(
      fit_in(),
      show_columns = c("b", "p"),
      se_layout = "inline"
    ),
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(fit_in(), se_layout = "under"),
    class = "spicy_invalid_input"
  )
})

test_that("the cells follow the estimates, not a wider change test", {
  skip_on_cran()
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(mpg ~ wt + hp, data = mtcars)
  n <- table_regression(
    list(a, b),
    nested = TRUE,
    show_columns = c("b", "se", "ci", "p"),
    ci_layout = "inline",
    se_layout = "inline"
  )
  out <- capture.output(print(n))
  expect_true(any(grepl("37.23 (1.60) [33.96, 40.50]", out, fixed = TRUE)))
  expect_true(any(grepl("12.38 (1, 29)", out, fixed = TRUE)))
  expect_true("Model 2: B (SE) [95% CI]" %in% names(as.data.frame(n)))
})

test_that("AME, exponentiated, multinomial, mixed and stacked tables", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("lme4")
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  x <- suppressWarnings(table_regression(
    g,
    show_columns = c("b", "ci", "ame", "ame_ci"),
    exponentiate = TRUE,
    ci_layout = "inline"
  ))
  out <- capture.output(print(x))
  expect_true(any(grepl("OR [95% CI]", out, fixed = TRUE)))
  expect_true(any(grepl("AME [95% CI]", out, fixed = TRUE)))
  mm <- nnet::multinom(factor(gear) ~ wt, data = mtcars, trace = FALSE)
  y <- table_regression(
    mm,
    show_columns = c("ame", "ame_ci"),
    ci_layout = "inline"
  )
  labs <- vapply(
    Filter(function(m) !is.null(m$in_cell), attr(y, "structured")$col_meta),
    function(m) m$in_cell$label,
    character(1)
  )
  expect_length(labs, 3L)
  expect_true(all(startsWith(labs, "AME [95% CI]")))
  lm4 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  z <- table_regression(lm4, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(z, "structured"))
  vc <- v$body$.row_role == "vc"
  expect_gt(sum(vc), 0L)
  cells <- v$col_meta[["B"]]$display_cells[vc]
  expect_true(all(grepl("[", cells, fixed = TRUE)))
  a <- lm(mpg ~ wt, data = mtcars)
  b <- lm(mpg ~ wt + hp, data = mtcars)
  s <- table_stack(
    table_regression(a, ci_layout = "inline"),
    table_regression(b, ci_layout = "inline")
  )
  out_s <- capture.output(print(s))
  expect_true(any(grepl("-0.03 [-0.05, -0.01]", out_s, fixed = TRUE)))
})

test_that("factor and interaction headers stay blank, their rows align", {
  skip_on_cran()
  m <- lm(mpg ~ wt * factor(am) + factor(cyl) + hp * qsec, data = mtcars)
  x <- table_regression(m, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )
  lab <- trimws(v$body[[1]])
  role <- v$body$.row_role
  head_rows <- role == "factor_header"
  expect_equal(sum(head_rows), 3L)
  expect_true("wt \u00d7 factor(am):" %in% lab[head_rows])
  expect_true(all(!nzchar(trimws(p[["B"]][head_rows]))))
  # A factor's interaction opens a header, even over one row.
  expect_identical(role[match("wt \u00d7 1", lab)], "level")
  # Two numeric variables give one row, without a header.
  expect_identical(role[match("hp \u00d7 qsec", lab)], "coef")
  cells <- p[["B"]][role %in% c("coef", "level")]
  expect_length(cells, 9L)
  expect_length(unique(regexpr("[", cells, fixed = TRUE)), 1L)
  expect_length(unique(regexpr("(", cells, fixed = TRUE)), 1L)
})

test_that("table_regression_outcomes() sets the cells in both forms", {
  skip_on_cran()
  cols <- c("b", "se", "ci", "p")
  a <- table_regression_outcomes(
    mtcars,
    outcomes = c("mpg", "qsec"),
    exposure = "wt",
    show_columns = cols,
    ci_layout = "inline",
    se_layout = "inline"
  )
  expect_true(any(grepl(
    "-5.34 (0.56) [-6.49, -4.20]",
    capture.output(print(a)),
    fixed = TRUE
  )))
  fits <- list(
    mpg = lm(mpg ~ wt + hp, data = mtcars),
    qsec = lm(qsec ~ wt + hp, data = mtcars)
  )
  b <- table_regression_outcomes(
    outcomes = fits,
    exposure = "wt",
    show_columns = cols,
    ci_layout = "inline",
    se_layout = "inline",
    output = "data.frame"
  )
  expect_true("B (SE) [95% CI]" %in% names(b))
  expect_true("-3.88 (0.63) [-5.17, -2.58]" %in% b[["B (SE) [95% CI]"]])
})

test_that("a descriptive stack carries no parts to align", {
  skip_on_cran()
  cat_tab <- table_categorical(mtcars, select = c("cyl", "gear"), by = "am")
  con_tab <- table_continuous(mtcars, select = c("mpg", "wt"), by = "am")
  expect_null(attr(cat_tab, "spicy_inline_parts"))
  expect_null(attr(con_tab, "spicy_inline_parts"))
  s <- table_stack(cat_tab, con_tab)
  out <- capture.output(print(s))
  expect_true(any(grepl("17.15", out, fixed = TRUE)))
})

# ---- Corrections of the audit of steps 1 and 2 ------------------------------

# The padded engine cells of column `col` of table `x`.
eng_cells <- function(x, col) {
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )[[col]]
}

n_dash <- function(z) lengths(regmatches(z, gregexpr("\u2013", z)))

test_that("an aliased coefficient keeps one dash in every output", {
  skip_on_cran()
  m <- lm(mpg ~ factor(am):factor(vs) + wt, data = mtcars)
  x <- table_regression(m, ci_layout = "inline", se_layout = "inline")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  i <- which(spicy:::.struct_cell_status(v, "B") == "undefined")
  expect_length(i, 1L)
  expect_identical(v$col_meta[["B"]]$display_cells[[i]], NA_character_)
  expect_identical(n_dash(eng_cells(x, "B")[[i]]), 1L)
  out <- capture.output(print(x))
  # The cell and the p-value.
  expect_identical(n_dash(out[grepl("1 \u00d7 1", out)]), 2L)
})

test_that("an undefined SE or interval after a number leaves a blank", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- suppressMessages(lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy
  ))
  mk <- function(re) {
    suppressMessages(table_regression(
      m,
      ci_layout = "inline",
      se_layout = "inline",
      re_columns = re
    ))
  }
  x <- mk(c("est", "ci"))
  out <- capture.output(print(x))
  vc <- out[grepl("\u03c3 Subject", out)]
  expect_match(vc, "37.12 +\\[ ?25.91, +53.19\\]")
  # The dash left is the p-value's.
  expect_identical(n_dash(vc), 1L)
  role <- attr(x, "structured")$body$.row_role
  cells <- eng_cells(x, "B")[role == "vc"]
  expect_identical(sum(n_dash(cells)), 0L)
  # The parts keep their place: the intervals open in one column.
  coef <- eng_cells(x, "B")[role %in% c("coef", "vc")]
  expect_length(unique(regexpr("[", coef, fixed = TRUE)), 1L)
  y <- mk("est")
  vc_y <- capture.output(print(y))
  expect_identical(n_dash(vc_y[grepl("\u03c3 Subject", vc_y)]), 1L)
})

test_that("panels laid out differently keep their padding in the engines", {
  skip_on_cran()
  for (lay in list(
    list(ci_layout = "inline", se_layout = "inline"),
    list(ci_layout = "joined")
  )) {
    a <- do.call(table_regression, c(list(lm(mpg ~ wt, data = mtcars)), lay))
    b <- do.call(
      table_regression,
      c(list(lm(disp ~ wt + factor(cyl), data = mtcars), digits = 3), lay)
    )
    s <- table_stack(a, b)
    v <- attr(s, "structured")
    p <- spicy:::.pad_for_decimal_align(
      spicy:::.format_structured_to_string_body(v),
      v
    )
    first <- attr(s, "panel_rows")[[1L]]
    cells <- unlist(lapply(p[-1L], function(col) col[first]))
    cells <- cells[grepl("[", cells, fixed = TRUE)]
    expect_gt(length(cells), 0L)
    # No blank inside a delimiter of the first panel, whose numbers are
    # all as wide.
    expect_false(any(grepl("[([]\u2007", cells)), info = names(lay)[[1L]])
    expect_false(any(grepl("\u2007[])]", cells)), info = names(lay)[[1L]])
  }
})

test_that("the padding of an SE goes after its parenthesis", {
  skip_on_cran()
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  x <- table_regression(g, exponentiate = TRUE, se_layout = "inline")
  out <- capture.output(print(x))
  expect_true(any(grepl("0.00     (0.00) ", out, fixed = TRUE)))
  expect_false(any(grepl("(0.00 ", out, fixed = TRUE)))
  cells <- eng_cells(x, "OR")
  expect_true(any(grepl("(0.00)\u2007", cells, fixed = TRUE)))
  expect_false(any(grepl("(0.00\u2007", cells, fixed = TRUE)))
})

test_that("align = \"center\" and \"right\" set a cell as a joined interval", {
  skip_on_cran()
  m <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  mk <- function(al, ...) table_regression(m, align = al, stars = TRUE, ...)
  for (al in c("center", "right")) {
    # The console sets the parts one after the other, as it leaves a
    # joined interval and a number unpadded.
    out <- capture.output(print(mk(
      al,
      ci_layout = "inline",
      se_layout = "inline"
    )))
    expect_true(any(grepl("-4.26** (1.39) [-7.09, -1.42]", out, fixed = TRUE)))
    joined <- capture.output(print(mk(al, ci_layout = "joined")))
    expect_true(any(grepl(" -4.26** ", joined, fixed = TRUE)))
    # The engines pad them under every `align`, the joined interval too.
    inl <- "B (SE) [95% CI]"
    expect_identical(
      eng_cells(mk(al, ci_layout = "inline", se_layout = "inline"), inl),
      eng_cells(mk("decimal", ci_layout = "inline", se_layout = "inline"), inl)
    )
    expect_identical(
      eng_cells(mk(al, ci_layout = "joined"), "95% CI"),
      eng_cells(mk("decimal", ci_layout = "joined"), "95% CI")
    )
  }
})

test_that("the warning of an SE alone says nothing of intervals", {
  skip_on_cran()
  w <- tryCatch(
    table_regression(
      fit_in(),
      show_columns = c("se", "p"),
      se_layout = "inline"
    ),
    warning = function(w) w
  )
  expect_s3_class(w, "spicy_ignored_arg")
  expect_false(grepl("joined", conditionMessage(w), fixed = TRUE))
  expect_match(conditionMessage(w), "keeps a column of its own", fixed = TRUE)
})

# The cells of `inl`, recomposed from the columns of `spl`, the same table
# with each statistic in a column: the estimate, then its SE between
# parentheses and its interval between the brackets of the style, a part
# blank or reduced to a dash left out.
recompose <- function(spl, inl) {
  txt <- function(x) {
    v <- spicy:::.reg_engine_view(attr(x, "structured"))
    spicy:::.format_structured_to_string_body(v)
  }
  a <- txt(spl)
  b <- txt(inl)
  meta <- attr(inl, "structured")$col_meta
  anchors <- Filter(function(nm) !is.null(meta[[nm]]$in_cell), names(meta))
  expect_gt(length(anchors), 0L)
  dash <- "\u2013"
  for (nm in anchors) {
    g <- meta[[nm]]$in_cell
    exp <- a[[nm]]
    num <- nzchar(exp) & exp != dash
    if (!is.null(g$se)) {
      s <- a[[g$se]]
      add <- num & nzchar(s) & s != dash
      exp[add] <- paste0(exp[add], " (", s[add], ")")
    }
    if (!is.null(g$ci)) {
      lo <- a[[g$ci[[1L]]]]
      hi <- a[[g$ci[[2L]]]]
      add <- num & nzchar(lo) & nzchar(hi) & lo != dash
      exp[add] <- paste0(
        exp[add],
        " ",
        g$brackets[[1L]],
        lo[add],
        g$sep,
        hi[add],
        g$brackets[[2L]]
      )
    }
    got <- trimws(gsub("\u2007", " ", b[[nm]], fixed = TRUE))
    expect_identical(got, trimws(exp), info = nm)
  }
}

test_that("each composed cell is its separate columns, set together", {
  skip_on_cran()
  both <- function(f) {
    recompose(f(), f(ci_layout = "inline", se_layout = "inline"))
  }
  lm1 <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  both(function(...) table_regression(lm1, stars = TRUE, ...))
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  both(function(...) table_regression(g, exponentiate = TRUE, ...))
  if (requireNamespace("marginaleffects", quietly = TRUE)) {
    cols <- c("b", "se", "ci", "p", "ame", "ame_se", "ame_ci", "ame_p")
    both(function(...) table_regression(g, show_columns = cols, ...))
  }
  if (requireNamespace("survival", quietly = TRUE)) {
    cox <- survival::coxph(
      survival::Surv(time, status) ~ age + factor(sex),
      data = survival::lung
    )
    both(function(...) table_regression(cox, ...))
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    pol <- MASS::polr(factor(gear) ~ wt + hp, data = mtcars, Hess = TRUE)
    both(function(...) table_regression(pol, ...))
  }
  if (requireNamespace("lme4", quietly = TRUE)) {
    mm <- suppressMessages(lme4::lmer(
      Reaction ~ Days + (1 | Subject),
      data = lme4::sleepstudy
    ))
    both(function(...) suppressMessages(table_regression(mm, ...)))
  }
})

test_that("Excel keeps the fit statistics as numbers beside the cells", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  f <- withr::local_tempfile(fileext = ".xlsx")
  table_regression(
    fit_in(),
    ci_layout = "inline",
    se_layout = "inline",
    output = "excel",
    excel_path = f
  )
  cc <- openxlsx2::wb_load(f)$worksheets[[1L]]$sheet_data$cc
  num <- !cc$c_t %in% c("inlineStr", "str", "s", "e")
  expect_true(any(num & cc$v %in% "32"))
  expect_true(any(grepl("37.29 (1.88) [33.45, 41.12]", cc$is, fixed = TRUE)))
})

test_that("Word and the files carry the cell and its header", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("tinytable")
  mk <- function(...) {
    table_regression(fit_in(), ci_layout = "inline", se_layout = "inline", ...)
  }
  d <- withr::local_tempfile(fileext = ".docx")
  mk(output = "word", word_path = d)
  s <- officer::docx_summary(officer::read_docx(d))
  txt <- norm_cells(s$text[s$content_type == "table cell"])
  expect_true(any(grepl("37.29 (1.88) [33.45, 41.12]", txt, fixed = TRUE)))
  expect_true("B (SE) [95% CI]" %in% txt)
  for (ext in c("html", "tex", "typ")) {
    f <- withr::local_tempfile(fileext = paste0(".", ext))
    mk(file = f)
    txt <- norm_cells(readLines(f, encoding = "UTF-8", warn = FALSE))
    expect_true(any(grepl("(1.88)", txt, fixed = TRUE)), info = ext)
    expect_true(any(grepl("B (SE)", txt, fixed = TRUE)), info = ext)
  }
})

test_that("align = \"right\" and the French header in the console", {
  skip_on_cran()
  out <- capture.output(print(table_regression(
    fit_in(),
    ci_layout = "inline",
    se_layout = "inline",
    align = "right"
  )))
  expect_true(any(grepl("37.29 (1.88) [33.45, 41.12]", out, fixed = TRUE)))
  withr::local_options(spicy.language = "fr")
  fr <- capture.output(print(table_regression(
    fit_in(),
    ci_layout = "inline",
    se_layout = "inline",
    decimal_mark = ","
  )))
  expect_true(any(grepl("B (ES) [IC \u00e0 95\u00a0%]", fr, fixed = TRUE)))
  expect_true(any(grepl("37,29 (1,88) [33,45; 41,12]", fr, fixed = TRUE)))
})
