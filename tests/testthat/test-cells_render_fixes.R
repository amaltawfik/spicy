test_that("the note names no statistic that no row below holds", {
  skip_on_cran()
  set.seed(1)
  d <- data.frame(x = rnorm(50))
  d$z <- 2 * d$x
  d$y <- d$x + rnorm(50)
  m <- lm(y ~ x + z, data = d)
  # Only the aliased coefficient is shown: no row below holds an SE or an
  # interval.
  only_aliased <- table_regression(
    m,
    show_columns = c("b", "se", "ci", "p"),
    se_layout = "below",
    ci_layout = "below",
    keep = "z",
    show_intercept = FALSE,
    output = "data.frame"
  )
  note <- attr(
    table_regression(
      m,
      show_columns = c("b", "se", "ci", "p"),
      se_layout = "below",
      ci_layout = "below",
      keep = "z",
      show_intercept = FALSE
    ),
    "note"
  )
  expect_false(any(only_aliased$.row_role %in% c("below_se", "below_ci")))
  expect_no_match(note, "in parentheses", fixed = TRUE)
  expect_no_match(note, "in brackets", fixed = TRUE)
  # With the intercept, its rows below are named again.
  note2 <- attr(
    table_regression(
      m,
      show_columns = c("b", "se", "ci", "p"),
      se_layout = "below",
      ci_layout = "below",
      keep = "z"
    ),
    "note"
  )
  expect_match(note2, "Standard errors in parentheses.", fixed = TRUE)
  expect_match(note2, "95% CIs in brackets.", fixed = TRUE)
})

test_that("the note names an ordered factor without backticks", {
  skip_on_cran()
  d <- data.frame(
    y = rnorm(60),
    g = factor(rep(c("a", "b", "c"), 20), ordered = TRUE)
  )
  note <- suppressMessages(attr(table_regression(lm(y ~ g, data = d)), "note"))
  expect_match(note, "Ordered factor g: polynomial trends", fixed = TRUE)
  expect_no_match(note, "`", fixed = TRUE)
})
