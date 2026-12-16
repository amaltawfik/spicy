# Coverage of the rendering helpers of the regression tables (cycle 0.15):
# the alignment of a column without decimals, the cells of the "below"
# layouts, the stacked layout, the note of the delimiters, the minus sign
# of the LaTeX output of gt, the checks of `file`, the warnings of
# `labels`, and the readers of the typed view (`inline()`,
# `p_adjust_tables()`). Each test pins a value, a position or a condition.

# The line of the console output `out` whose label is `lab`, and the
# column of the first match of `pattern` in it.
.cov015_line <- function(out, lab) {
  out[grepl(paste0("^ ", lab, " +\u2502"), out)][[1L]]
}

# ---- table_helpers.R: a column without decimals and a marker -------------

test_that("a column of whole numbers puts n under the units of the estimates", {
  skip_on_cran()
  fit <- lm(disp ~ wt + hp, data = mtcars)
  out <- capture.output(print(table_regression(
    fit,
    digits = 0,
    stars = c("*" = 0.05),
    show_fit_stats = "nobs"
  )))
  wt <- .cov015_line(out, "wt")
  n <- .cov015_line(out, "n")
  # "82*" and "32 ": the units in one column, the marker after them and a
  # space in its place on the row of n.
  at <- regexpr("82\\*", wt)
  expect_identical(regexpr("32", n)[[1L]], at[[1L]])
  expect_identical(substr(n, at + 2L, at + 2L), " ")
  expect_identical(substr(wt, at + 2L, at + 2L), "*")
})

test_that("with se_layout = \"below\" the parenthesis also sits past the units", {
  skip_on_cran()
  fit <- lm(disp ~ wt + hp, data = mtcars)
  out <- capture.output(print(table_regression(
    fit,
    digits = 0,
    stars = c("*" = 0.05),
    show_fit_stats = "nobs",
    se_layout = "below"
  )))
  i <- which(grepl("^ wt +\u2502", out))
  wt <- out[[i]]
  se <- out[[i + 1L]]
  n <- .cov015_line(out, "n")
  at <- regexpr("82\\*", wt)[[1L]]
  # "(12)" under "82*": its units under the units, ")" under the star.
  expect_identical(regexpr("\\(12\\)", se)[[1L]], at - 1L)
  expect_identical(regexpr("32", n)[[1L]], at)
})

test_that("`file` naming a directory is refused", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  path <- tempfile(fileext = ".html")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  expect_error(
    table_regression(lm(mpg ~ wt, data = mtcars), file = path),
    "names a directory, not a file",
    class = "spicy_invalid_file"
  )
})

test_that(".group_levels() sorts the codes of a labelled vector without labels", {
  skip_on_cran()
  skip_if_not_installed("haven")
  x <- haven::labelled(c(3, 1, NA, 2, 1, 10))
  # Numbers ascending, not as text ("10" after "3"), missing values left out.
  expect_identical(.group_levels(x), c("1", "2", "3", "10"))
})

test_that("a test statistic defines no abbreviation of its own", {
  skip_on_cran()
  expect_null(.note_abbreviations("chi2"))
  expect_identical(
    .note_abbreviations(c("chi2", "ci")),
    .note_abbreviations("ci")
  )
})

# ---- tt_theme.R: the minus sign of a value that is no text ---------------

test_that(".apply_minus_sign() leaves a number as it is", {
  skip_on_cran()
  expect_identical(
    .apply_minus_sign(c(1.5, -2), style = "typographic"),
    c(1.5, -2)
  )
  expect_identical(.apply_minus_sign(NA, style = "typographic"), NA)
})

# ---- regression_dispatch.R: the minus sign of the LaTeX output of gt -----

test_that(".spicy_gt_latex_minus() rewrites the body cells only", {
  skip_on_cran()
  minus <- list(sign = "typographic", stub = 1L)
  # No body between \midrule and \bottomrule: the text is left as it is.
  s <- "\\toprule\nA & -1\n"
  expect_identical(.spicy_gt_latex_minus(s, minus), s)
  # A line of the body without a cell boundary (a spanning note) keeps
  # its hyphen; the cell of a number takes the sign.
  s <- paste(
    "\\toprule",
    "Variable & B",
    "\\midrule",
    "wt & -5.34",
    "\\multicolumn{2}{l}{x-y}",
    "\\bottomrule",
    sep = "\n"
  )
  out <- strsplit(.spicy_gt_latex_minus(s, minus), "\n", fixed = TRUE)[[1L]]
  expect_identical(out[[2L]], "Variable & B")
  expect_false(grepl("-", out[[4L]], fixed = TRUE))
  expect_match(out[[4L]], "5.34", fixed = TRUE)
  expect_identical(out[[5L]], "\\multicolumn{2}{l}{x-y}")
})

test_that("the Outcome row of a fit-only table is printed in its cells", {
  skip_on_cran()
  # A fit-only table has no column group: the Outcome row spans nothing,
  # each label stays in the column of its model.
  x <- table_regression(
    list(lm(mpg ~ wt, data = mtcars), lm(qsec ~ wt, data = mtcars)),
    show_columns = "none",
    outcome_labels = c("Miles", "Seconds")
  )
  expect_null(.outcome_row_spanner(x, 1L))
  out <- capture.output(print(x))
  orow <- .cov015_line(out, "Outcome")
  expect_match(orow, "Miles +Seconds")
  expect_null(attr(x, "spanners", exact = TRUE))
})

# ---- regression_render.R ---------------------------------------------------

test_that("an AME by category takes its category in the inline header", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  fit <- MASS::polr(
    Sat ~ Infl + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  x <- table_regression(
    fit,
    show_columns = c("ame", "ame_se", "ame_ci"),
    se_layout = "inline",
    ci_layout = "inline",
    output = "data.frame"
  )
  hdr <- grep("^AME", names(x), value = TRUE)
  expect_identical(
    hdr,
    c(
      "AME (SE) [95% CI] Low",
      "AME (SE) [95% CI] Medium",
      "AME (SE) [95% CI] High"
    )
  )
})

test_that("se_layout = \"below\" adds no row when no SE is shown", {
  skip_on_cran()
  d <- mtcars
  d$wt2 <- d$wt * 2
  fit <- lm(mpg ~ wt + wt2, data = d)
  x <- table_regression(
    fit,
    keep = "wt2",
    show_intercept = FALSE,
    se_layout = "below"
  )
  # The aliased coefficient has no SE: no row below it, in the console
  # body or in the typed view.
  expect_identical(x$Variable[[1L]], "wt2")
  expect_false("below_se" %in% attr(x, "structured")$body$.row_role)
  out <- capture.output(print(x))
  i <- which(grepl("^ wt2 +\u2502", out))
  expect_match(out[[i + 1L]], "^\u254c")
})

test_that("intervals between other delimiters are named in the note", {
  skip_on_cran()
  x <- table_regression(
    lm(mpg ~ wt, data = mtcars),
    ci_layout = "below",
    style = spicy_style(ci_brackets = c("<", ">"))
  )
  out <- capture.output(print(x))
  expect_true(any(grepl("<33.45, 41.12>", out, fixed = TRUE)))
  expect_true(any(grepl("95% CIs between < and >.", out, fixed = TRUE)))
})

test_that("a stacked table keeps the inline parts of its panels", {
  skip_on_cran()
  x <- table_regression(
    list(lm(mpg ~ wt, data = mtcars), lm(qsec ~ wt, data = mtcars)),
    layout = "stacked",
    ci_layout = "inline"
  )
  # Each panel takes an Outcome row above its rows: the interval stays in
  # the cell of its own estimate, one panel under the other.
  out <- capture.output(print(x))
  i <- which(grepl("^ wt +\u2502", out))
  expect_length(i, 2L)
  expect_match(out[[i[[1L]]]], "-5.34 [-6.49, -4.20]", fixed = TRUE)
  expect_match(out[[i[[2L]]]], "-0.32 [-0.99,  0.35]", fixed = TRUE)
  expect_gt(i[[2L]], which(grepl("^ qsec:", out)))
})

test_that("a stack of inline tables keeps their parts under an Outcome row", {
  skip_on_cran()
  inl <- function(f) table_regression(f, ci_layout = "inline")
  # Two panels share an outcome: the stack names them "Panel k", and each
  # takes the Outcome row of its model.
  out <- capture.output(print(table_stack(
    inl(lm(mpg ~ wt, data = mtcars)),
    inl(lm(mpg ~ hp, data = mtcars)),
    inl(lm(qsec ~ wt, data = mtcars))
  )))
  o <- which(grepl("^ Outcome +\u2502", out))
  i <- which(grepl("^ wt +\u2502", out))
  expect_length(o, 3L)
  expect_match(out[[o[[3L]]]], "qsec", fixed = TRUE)
  # The interval stays in the cell of its estimate, under the Outcome row.
  expect_length(i, 2L)
  expect_gt(i[[1L]], o[[1L]])
  expect_match(out[[i[[1L]]]], "-5.34 [-6.49, -4.20]", fixed = TRUE)
  expect_match(out[[i[[2L]]]], "-0.32 [-0.99,  0.35]", fixed = TRUE)
})

test_that("a stacked panel without a row of `add_rows` gets none", {
  skip_on_cran()
  ar <- data.frame(term = "Controls", M1 = NA, M2 = "Yes")
  out <- capture.output(print(table_regression(
    list(lm(mpg ~ wt, data = mtcars), lm(qsec ~ wt, data = mtcars)),
    layout = "stacked",
    add_rows = ar
  )))
  # One "Controls" row, in the second panel (after "qsec:").
  ctl <- which(grepl("^ Controls +\u2502", out))
  expect_length(ctl, 1L)
  expect_gt(ctl, which(grepl("^ qsec:", out)))
  expect_null(.reg_add_rows_panel(ar, 1L))
})

test_that("the information criteria of a Bayesian fit take ic_digits", {
  skip_on_cran()
  # The tokens of the loo and waic statistics, reached by Bayesian fits
  # only: the precision of the information criteria.
  for (tk in c("elpd_loo", "looic", "waic")) {
    expect_identical(
      format_fit_stat_value(tk, -1234.567, 2L, 3L, 1L),
      "-1234.6"
    )
  }
})

# ---- table_regression.R: `vcov` given as a list -----------------------------

test_that("a list `vcov` reaches the checks of ci_method and boot_n", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  g1 <- glm(am ~ wt, family = binomial, data = mtcars)
  g2 <- glm(am ~ wt + hp, family = binomial, data = mtcars)
  # The robust model alone is named.
  expect_warning(
    table_regression(
      list(g1, g2),
      vcov = list("HC3", "classical"),
      ci_method = "profile"
    ),
    "robust or resampling `vcov`: Model 1.",
    fixed = TRUE,
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(
      list(g1, g2),
      vcov = list("bootstrap", "HC3"),
      ci_method = "boot_percentile"
    ),
    "for every model",
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_regression(
      list(g1, g2),
      vcov = list("HC3", "classical"),
      boot_n = 100
    ),
    "`boot_n` is ignored when no bootstrap runs",
    class = "spicy_ignored_arg"
  )
})

test_that("a single `vcov` reaches the checks of ci_method and boot_n", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  g1 <- glm(am ~ wt, family = binomial, data = mtcars)
  expect_warning(
    table_regression(g1, vcov = "HC3", ci_method = "profile"),
    "robust or resampling `vcov`: Model 1.",
    fixed = TRUE,
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(g1, vcov = "HC3", ci_method = "boot_percentile"),
    "for every model",
    class = "spicy_invalid_input"
  )
  expect_warning(
    table_regression(g1, vcov = "HC3", boot_n = 100),
    "`boot_n` is ignored when no bootstrap runs",
    class = "spicy_ignored_arg"
  )
})

test_that("`labels` naming one term of several rows warns in the singular", {
  skip_on_cran()
  d <- mtcars
  d$g3 <- factor(rep(c("a", "b", "c"), length.out = 32))
  d$f2 <- factor(rep(c("x", "y"), each = 16))
  fit <- lm(mpg ~ g3 * f2, data = d)
  w <- expect_warning(
    table_regression(fit, labels = c("g3:f2" = "A"), factor_layout = "flat"),
    "names a term that spans several rows: \"g3:f2\"",
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
  expect_match(conditionMessage(w), "It labels none of them.", fixed = TRUE)
})

test_that("`labels` naming two terms of several rows warns in the plural", {
  skip_on_cran()
  d <- mtcars
  d$g3 <- factor(rep(c("a", "b", "c"), length.out = 32))
  d$f2 <- factor(rep(c("x", "y"), each = 16))
  fit <- lm(mpg ~ g3 * f2 + g3:wt, data = d)
  w <- expect_warning(
    table_regression(
      fit,
      labels = c("g3:f2" = "A", "g3:wt" = "B"),
      factor_layout = "flat"
    ),
    "names 2 terms that span several rows",
    class = "spicy_unknown_name"
  )
  expect_match(conditionMessage(w), "They label none of them.", fixed = TRUE)
})

# ---- regression_structured.R and inline.R: the rows of "below" ------------

test_that("a fractional df column keeps its precision across the rows below", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  x <- table_regression(
    fit,
    vcov = "CR2",
    cluster = mtcars$cyl,
    show_columns = c("b", "se", "df", "p"),
    se_layout = "below",
    stars = TRUE,
    p_adjust = "holm"
  )
  st <- attr(x, "structured")
  role <- st$body$.row_role
  fmt <- st$col_meta$df$row_fmt
  expect_length(fmt, length(role))
  # One decimal on the coefficient rows, nothing on the rows below.
  expect_true(all(vapply(
    fmt[role == "coef"],
    function(f) identical(f$precision, 1L),
    logical(1)
  )))
  expect_true(all(vapply(fmt[role == "below_se"], is.null, logical(1))))
  # inline() reads the typed view without the rows below.
  df_wt <- st$body$df[st$body$.variable == "wt" & role == "coef"]
  expect_identical(
    inline(x, "wt", column = "df"),
    format(round(df_wt, 1), nsmall = 1)
  )
  expect_identical(inline(x, "wt"), "-3.88")
})

test_that("inline() reads an interaction coefficient under its block", {
  skip_on_cran()
  d <- mtcars
  d$g <- factor(rep(c("a", "b"), 16))
  fit <- lm(mpg ~ g * wt, data = d)
  x <- table_regression(fit)
  # The row of "gb:wt" is a level of the block "g:wt".
  expect_false("gb:wt" %in% attr(x, "structured")$body$.variable)
  expect_identical(
    inline(x, "gb:wt"),
    format(round(unname(coef(fit)["gb:wt"]), 2), nsmall = 2)
  )
})

test_that("inline() does not take a dropped interaction level for a row", {
  skip_on_cran()
  d <- mtcars
  d$g <- factor(rep(c("a", "b"), 16))
  x <- table_regression(lm(mpg ~ g * wt, data = d), drop = "gb:wt")
  expect_error(
    inline(x, "gb:wt"),
    "No variable \"gb:wt\" in this table.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("inline() finds the Total row under a relabelled margin", {
  skip_on_cran()
  withr::local_options(spicy.labels = list(header_margin_total = "All"))
  x <- table_categorical(
    sochealth,
    select = smoking,
    by = sex,
    total_row = TRUE
  )
  body <- attr(x, "structured")$body
  expect_false("Total" %in% body$.level)
  n_male <- sum(sochealth$sex == "Male", na.rm = TRUE)
  expect_identical(
    inline(x, "smoking", "Total", model = "Male"),
    as.character(n_male)
  )
})

test_that("inline() lists and finds a relabelled margin as its header shows it", {
  skip_on_cran()
  withr::local_options(spicy.labels = list(header_margin_total = "All"))
  d <- data.frame(
    x = factor(c("a", "b", "a", "b", "a", "b")),
    g = factor(rep(c("G1", "G2"), 3))
  )
  x <- table_categorical(d, x, by = g)
  expect_error(
    inline(x, "x", "a", model = "zzz"),
    "Available: \"G1\", \"G2\", \"All\".",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_identical(inline(x, "x", "b", model = "All"), "3")
  expect_identical(inline(x, "x", "b", model = "Total"), "3")
  # A group named "Total" keeps its name; the margin is "All".
  d$g <- factor(rep(c("Total", "G2"), 3))
  x2 <- table_categorical(d, x, by = g)
  expect_error(
    inline(x2, "x", "a", model = "zzz"),
    "Available: \"G2\", \"Total\", \"All\".",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_identical(inline(x2, "x", "b", model = "Total"), "0")
  expect_identical(inline(x2, "x", "b", model = "All"), "3")
})

# ---- p_adjust_tables.R ---------------------------------------------------

test_that("p_adjust_tables() refuses a table whose tests change between builds", {
  skip_on_cran()
  f1 <- lm(mpg ~ wt, data = mtcars)
  f2 <- lm(mpg ~ wt + hp, data = mtcars)
  f3 <- lm(qsec ~ wt, data = mtcars)
  # The model of the first build, then another one.
  switcher <- function(first, then) {
    n <- 0L
    function() {
      n <<- n + 1L
      if (n == 1L) first else then
    }
  }
  # Two models then one: fewer adjustment sites in the second build.
  fewer <- switcher(list(f1, f2), f1)
  expect_error(
    p_adjust_tables(a = table_regression(fewer()), b = table_regression(f3)),
    "changed between its two evaluations",
    class = "spicy_p_adjust_tables_mismatch"
  )
  more <- switcher(f1, list(f1, f2))
  expect_error(
    p_adjust_tables(a = table_regression(more()), b = table_regression(f3)),
    "changed between its two evaluations",
    class = "spicy_p_adjust_tables_mismatch"
  )
})
