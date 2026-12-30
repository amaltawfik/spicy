# A level that holds " - ", "25 - 34", has its AME on its row, as under a name
# without it. marginaleffects writes a contrast "level - reference".

dash_levels <- c("18 - 24", "25 - 34", "35 - 44", "35 - 44 - other")

dash_data <- function(levels) {
  withr::local_seed(12)
  n <- 240L
  k <- rep(1:4, length.out = n)
  d <- data.frame(
    x = stats::rnorm(n),
    age = factor(levels[k], levels = levels),
    id = factor(rep(1:24, each = 10L))
  )
  eta <- 0.5 * d$x + c(0, 0.5, -0.4, 0.9)[k]
  d$y <- eta + stats::rnorm(n) + 0.4 * stats::rnorm(24L)[d$id]
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta))
  d$event <- rep(c(1, 1, 1, 0, 1), length.out = n)
  d
}

dash_rows <- function(call, levels, show_columns, ...) {
  d <- dash_data(levels)
  fit <- suppressMessages(eval(call))
  rows <- withr::with_seed(
    1,
    as.data.frame(table_regression(
      fit,
      show_columns = show_columns,
      output = "long",
      ...
    ))
  )
  # The rows of a multinomial fit start with their category, "low: ".
  bare <- sub("^(low|mid|high): ", "", rows$factor_level)
  rows$factor_level <- match(bare, levels)
  rows[c(
    "estimate_type",
    "factor_term",
    "factor_level",
    "is_reference",
    "estimate",
    "std.error"
  )]
}

expect_dash_rows <- function(call, ..., show_columns = c("b", "ame")) {
  info <- deparse1(call)
  got <- dash_rows(call, dash_levels, show_columns, ...)
  want <- dash_rows(call, c("a", "b", "c", "d"), show_columns, ...)
  other <- want$estimate_type != "B" & want$factor_level %in% 2:4
  expect_gte(sum(!is.na(want$estimate[other])), 3L)
  expect_equal(got, want, tolerance = 1e-3, ignore_attr = TRUE, info = info)
}

test_that("a level that holds a dash has its AME on its row", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  for (pkg in c("clubSandwich", "lme4", "MASS", "nnet", "survival")) {
    skip_if_not_installed(pkg)
  }
  linear <- quote(lm(y ~ x + age, d))
  expect_dash_rows(linear)
  expect_dash_rows(linear, vcov = "CR2", cluster = ~id)
  expect_dash_rows(quote(glm(z ~ x + age, binomial, d)))
  expect_dash_rows(quote(lme4::lmer(y ~ x + age + (1 | id), d)))
  expect_dash_rows(quote(MASS::polr(level ~ x + age, d, Hess = TRUE)))
  expect_dash_rows(quote(nnet::multinom(level ~ x + age, d, trace = FALSE)))
  expect_dash_rows(
    quote(survival::coxph(survival::Surv(time, event) ~ x + age, d)),
    show_columns = c("b", "rmst"),
    tau = 1,
    boot_n = 5
  )
})

test_that("a contrast is cut between two levels", {
  skip_on_cran()
  level <- function(contrast) .contrast_level(contrast, dash_levels)
  expect_identical(level("25 - 34 - 18 - 24"), "25 - 34")
  expect_identical(level("35 - 44 - 18 - 24"), "35 - 44")
  expect_identical(level("35 - 44 - other - 18 - 24"), "35 - 44 - other")
  expect_identical(level("18 - 24 - 35 - 44 - other"), "18 - 24")
  # No level of the variable: what stands before the dash.
  expect_identical(.contrast_level("1 - 0", character()), "1")
})
