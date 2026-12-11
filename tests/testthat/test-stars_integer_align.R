# An integer estimate with its stars (`digits = 0`): its units under those
# of the other estimates in the engines, and a console column no wider
# than its cells.

units_end <- function(z) {
  at <- regexpr("[0-9]+([^0-9*][0-9]{3})*", z)
  as.integer(at) + attr(at, "match.length") - 1L
}

engine_b <- function(x) {
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )[["B"]]
  list(all = p, est = p[v$body$.row_role %in% c("coef", "level")])
}

console_b <- function(x) {
  bar <- intToUtf8(0x2502)
  out <- capture.output(print(x))
  rows <- grep("^ (\\(Intercept\\)|wt|  +6|  +8) ", out, value = TRUE)
  sub(paste0("^[^", bar, "]*", bar), "", rows)
}

test_that("an integer with its stars keeps its units in the column", {
  skip_on_cran()
  m <- lm(disp ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(
    m,
    digits = 0,
    stars = TRUE,
    show_columns = c("b", "se", "p")
  )
  cells <- console_b(x)
  expect_length(cells, 4L)
  expect_match(cells[[4L]], "147***", fixed = TRUE)
  # The units end in the fourth column: " -30", "  59***", " 147***".
  expect_identical(units_end(cells), rep(4L, 4L))
  # The engines set "147***" as "59***" and "-30" (0.14.1 put the stars
  # in the place of the units).
  p <- engine_b(x)
  b <- p$est[grepl("[0-9]", p$est)]
  expect_length(b, 4L)
  expect_length(unique(units_end(b)), 1L)
  expect_length(unique(nchar(p$all[nzchar(p$all)])), 1L)
})

test_that("a starred integer with thousands separators keeps its units", {
  skip_on_cran()
  m <- lm(I(disp * 100) ~ wt + factor(cyl), data = mtcars)
  withr::local_options(spicy.style = spicy_style(big_mark = ","))
  x <- table_regression(
    m,
    digits = 0,
    stars = TRUE,
    show_columns = c("b", "p")
  )
  cells <- console_b(x)
  expect_length(cells, 4L)
  expect_match(cells[[4L]], "14,691***", fixed = TRUE)
  expect_length(unique(units_end(cells)), 1L)
  p <- engine_b(x)
  b <- p$est[grepl("[0-9]", p$est)]
  expect_length(b, 4L)
  expect_match(b[[4L]], "14,691***", fixed = TRUE)
  expect_length(unique(units_end(b)), 1L)
})

test_that("the marker of each cell comes off as it is", {
  skip_on_cran()
  x <- c("147***", "-30a", "14,691\u1d43", "1301", "45%", "3.5*", "", NA)
  s <- c("***", "a", "\u1d43", "1", "", "*", "*", "*")
  expect_identical(
    spicy:::.star_marked(x, s),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
  expect_identical(spicy:::.star_marked(x, NULL), logical(8L))
})

test_that("any marker keeps the units of an integer where the stars do", {
  skip_on_cran()
  m <- lm(disp ~ wt + factor(cyl), data = mtcars)
  # The column of the units of each integer cell: its last digit before
  # its marker.
  units_at <- function(cells, mk) {
    t <- sub("[ \u2007]+$", "", cells)
    t <- substr(t, 1L, nchar(t) - nchar(mk))
    at <- regexpr("[0-9][^0-9]*$", t)
    ifelse(grepl("[0-9]", cells) & !grepl(".", cells, fixed = TRUE), at, NA)
  }
  cells <- function(x) {
    s <- attr(x, "structured")
    v <- spicy:::.reg_engine_view(s)
    p <- spicy:::.pad_for_decimal_align(
      spicy:::.format_structured_to_string_body(v),
      v
    )[["B"]]
    list(
      console = units_at(x[["B"]], s$stars$markers[["B"]]),
      engine = units_at(p, v$stars$markers[["B"]])
    )
  }
  markers <- list(
    letters = c(c = 0.05, b = 0.01, a = 0.001),
    superscript = stats::setNames(
      c(0.05, 0.01, 0.001),
      c("\u1d9c", "\u1d47", "\u1d43")
    ),
    digits = c("3" = 0.05, "2" = 0.01, "1" = 0.001)
  )
  for (se in c("column", "below")) {
    build <- function(stars) {
      table_regression(
        m,
        digits = 0,
        stars = stars,
        show_columns = c("b", "se", "p"),
        se_layout = se
      )
    }
    ref <- cells(build(TRUE))
    expect_length(unique(stats::na.omit(ref$console)), 1L)
    expect_length(unique(stats::na.omit(ref$engine)), 1L)
    for (k in names(markers)) {
      x <- build(markers[[k]])
      expect_match(x[["B"]], "147", fixed = TRUE, all = FALSE)
      got <- cells(x)
      expect_identical(got$console, ref$console, info = paste(se, k))
      expect_identical(got$engine, ref$engine, info = paste(se, k))
    }
  }
})

test_that("every table carries one marker per row of its aligned body", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  skip_if_not_installed("nnet")
  skip_if_not_installed("pscl")
  mt <- mtcars
  mt$cyl_f <- factor(mt$cyl)
  d <- as.data.frame(sochealth)
  tr <- function(m, ...) {
    suppressMessages(table_regression(m, digits = 0, stars = TRUE, ...))
  }
  m1 <- lm(disp ~ wt + cyl_f, data = mt)
  m2 <- lm(I(hp * 3) ~ wt + qsec, data = mt)
  tables <- list(
    one = tr(m1),
    multi = tr(list(lm(disp ~ wt, data = mt), m1)),
    nested = tr(list(lm(disp ~ wt, data = mt), m1), nested = TRUE),
    outcome = tr(list(m1, m2), outcome_labels = c("Disp", "HP")),
    add_rows = tr(m1, add_rows = data.frame(r = "Clusters", v = 12L)),
    thresholds = tr(MASS::polr(
      self_rated_health ~ age + sex,
      data = d,
      Hess = TRUE
    )),
    mixed = tr(lme4::lmer(
      Reaction ~ Days + (Days | Subject),
      data = lme4::sleepstudy
    )),
    multinom_cols = tr(nnet::multinom(
      education ~ age + sex,
      data = d,
      trace = FALSE
    )),
    multinom_rows = tr(list(
      nnet::multinom(education ~ age, data = d, trace = FALSE),
      nnet::multinom(education ~ age + sex, data = d, trace = FALSE)
    )),
    components = tr(pscl::hurdle(art ~ fem + ment, data = pscl::bioChemists)),
    se_inline = tr(m1, se_layout = "inline"),
    ci_inline = tr(m1, ci_layout = "inline"),
    se_below = tr(m1, se_layout = "below"),
    ci_below = tr(m1, ci_layout = "below"),
    fit_n = tr(m1, show_fit_stats = "nobs"),
    uv = table_regression_uv(
      mt,
      outcome = "disp",
      predictors = c("wt", "cyl_f"),
      digits = 0,
      stars = TRUE
    ),
    outcomes = table_regression_outcomes(
      mt,
      outcomes = c("disp", "hp"),
      exposure = "wt",
      digits = 0,
      stars = TRUE
    ),
    stack = table_stack(tr(m1), tr(m2, se_layout = "below"))
  )
  for (k in names(tables)) {
    x <- tables[[k]]
    s <- attr(x, "structured")
    expect_gt(length(s$stars$markers), 0L)
    # The console aligns the rows of `x` with the markers of the view.
    for (nm in names(s$stars$markers)) {
      expect_length(s$stars$markers[[nm]], nrow(x))
    }
    expect_true(any(nzchar(unlist(s$stars$markers))), info = k)
    # The engines pad the body of the engine view with its markers.
    v <- spicy:::.reg_engine_view(s)
    body <- spicy:::.format_structured_to_string_body(v)
    for (nm in names(v$stars$markers)) {
      expect_true(nm %in% names(body), info = paste(k, nm))
      expect_length(v$stars$markers[[nm]], nrow(body))
      # A stack reads the markers of each panel by the names of its console
      # columns (`.stack_build()`).
      if (k != "stack") {
        expect_true(nm %in% names(x), info = paste(k, nm))
      }
    }
  }
})
