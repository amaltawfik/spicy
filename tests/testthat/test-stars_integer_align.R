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

test_that("a percent sign or a letter is not a star", {
  skip_on_cran()
  expect_identical(
    spicy:::.is_starred_int(
      c("147***", "-30*", "14,691**", "45%", "12a", "3.5*", "\u221230\u2020")
    ),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE)
  )
})
