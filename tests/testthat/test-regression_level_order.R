# Several models: the levels of a factor, and the rows of an interaction
# with it, follow the order of the levels when a model has lost one
# (droplevels()), whichever model comes first.

test_that("a model that lost a level keeps the order of the levels", {
  skip_on_cran()
  set.seed(7)
  n <- 300
  d <- data.frame(
    x = stats::rnorm(n),
    f4 = factor(sample(c("k", "l", "m", "n"), n, TRUE))
  )
  d$y <- d$x + stats::rnorm(n)
  d_b <- droplevels(d[d$f4 != "l", ])
  expect_identical(levels(d_b$f4), c("k", "m", "n"))
  full <- c("k (ref.)", "l", "m", "n")
  inter <- paste("x", c("l", "m", "n"), sep = " \u00D7 ")
  for (models in list(
    list(A = lm(y ~ x * f4, data = d), B = lm(y ~ x * f4, data = d_b)),
    list(B = lm(y ~ x * f4, data = d_b), A = lm(y ~ x * f4, data = d))
  )) {
    out <- trimws(table_regression(models)$Variable)
    at <- match("f4:", out)
    expect_false(is.na(at))
    expect_identical(out[at + 1:4], full, label = names(models)[[1L]])
    at <- match("x \u00D7 f4:", out)
    expect_false(is.na(at))
    expect_identical(out[at + 1:3], inter, label = names(models)[[1L]])
  }
})
