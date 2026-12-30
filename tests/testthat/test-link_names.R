# statmod::tweedie() writes its link as a power of the mean: `mu^0` is the
# log, `mu^1` the identity.

ln_data <- function() {
  withr::local_seed(5)
  n <- 200L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b"), length.out = n))
  )
  mean <- exp(0.4 + 0.3 * d$x + 0.2 * (d$g == "b"))
  d$y <- stats::rgamma(n, 2, 2 / mean) * rep(c(1, 1, 1, 0), length.out = n)
  d
}

ln_fit <- function(power, d = ln_data()) {
  glm(y ~ x + g, statmod::tweedie(var.power = 1.5, link.power = power), d)
}

ln_long <- function(x) {
  rows <- as.data.frame(x)
  rows[c("term", "estimate", "std.error", "conf.low", "conf.high")]
}

test_that("a log link written mu^0 is exponentiated under its name", {
  skip_on_cran()
  skip_if_not_installed("statmod")
  skip_if_not_installed("broom")
  fit <- ln_fit(0)
  expect_identical(fit$family$link, "mu^0")
  expect_no_warning(
    x <- table_regression(
      fit,
      show_columns = c("b", "ci"),
      exponentiate = TRUE
    )
  )
  rows <- broom::tidy(x)
  at <- match(names(stats::coef(fit)), rows$term)
  expect_equal(rows$estimate[at], unname(exp(stats::coef(fit))))
  # The header and the note are those of the fit whose family says "log".
  named <- fit
  named$family$link <- "log"
  want <- table_regression(
    named,
    show_columns = c("b", "ci"),
    exponentiate = TRUE
  )
  expect_equal(capture.output(print(x)), capture.output(print(want)))
  # In a univariable table too, whose family is an argument.
  expect_no_error(table_regression_uv(
    ln_data(),
    outcome = y,
    predictors = x,
    method = "glm",
    family = statmod::tweedie(var.power = 1.5, link.power = 0),
    exponentiate = TRUE
  ))
})

test_that("the other powers keep the rule of their link", {
  skip_on_cran()
  skip_if_not_installed("statmod")
  d <- ln_data()
  d$y <- d$y + 1
  expect_warning(
    table_regression(ln_fit(1, d), exponentiate = TRUE),
    "identity",
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(ln_fit(0.5, d), exponentiate = TRUE),
    "square-root",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(ln_fit(2, d), exponentiate = TRUE),
    "mu^2",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # A family without a link, or a fit without a family, is left as it is.
  expect_null(.name_fit_link(NULL))
  expect_identical(.name_link(list(family = "x"))$family, "x")
})
