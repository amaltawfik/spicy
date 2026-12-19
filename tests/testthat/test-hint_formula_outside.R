# A model fitted inside a function, on data local to it, with a formula
# written outside: the `data` of its call is looked up where the formula
# was written, and an object of the same name found there is not the data
# of the fit. Three refusals met such data and named one cause, data
# changed after the fit (2026-12-19). They name both, as the warning of
# the AME columns does (.hint_data_modified()).

test_that("a cluster column read in other data of the same name: both causes, and the remedy", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  fm <- mpg ~ wt + hp
  fit_in_fun <- function(f) {
    d <- mtcars[1:24, ]
    d$g <- rep(1:6, 4)
    stats::lm(f, data = d)
  }
  refusal <- function() {
    tryCatch(
      table_regression(fit_in_fun(fm), vcov = "CR2", cluster = ~g),
      error = function(e) e
    )
  }
  # Where the formula was written, an object of the same name with more
  # rows than the fit: the refusal on the length.
  d <- mtcars[5:32, ]
  d$g <- rep(1:7, 4)
  err <- refusal()
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "gives 28 values", fixed = TRUE)
  expect_match(
    msg,
    "they have probably changed since the model was fitted",
    fixed = TRUE
  )
  expect_match(msg, "formula written outside it", fixed = TRUE)
  # As many rows, other rows: the refusal on the values.
  d <- mtcars[9:32, ]
  d$g <- rep(1:6, 4)
  err <- refusal()
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "probably been reordered or modified since the model was fitted",
    fixed = TRUE
  )
  expect_match(msg, "formula written outside it", fixed = TRUE)
  # The remedy: the formula written in the call of the model function.
  # The clusters are then those of the data of the fit.
  fit_in_fun2 <- function() {
    d <- mtcars[1:24, ]
    d$g <- rep(1:6, 4)
    stats::lm(mpg ~ wt + hp, data = d)
  }
  tab <- table_regression(fit_in_fun2(), vcov = "CR2", cluster = ~g)
  d_fit <- mtcars[1:24, ]
  d_fit$g <- rep(1:6, 4)
  ref <- table_regression(
    stats::lm(mpg ~ wt + hp, data = d_fit),
    vcov = "CR2",
    cluster = ~g
  )
  expect_equal(as.data.frame(tab), as.data.frame(ref))
})

test_that("RMST columns on other data of the same name: both causes, and the remedy", {
  skip_on_cran()
  skip_if_not_installed("survival")
  big <- survival::lung
  big <- big[stats::complete.cases(big[, c("time", "status", "age", "sex")]), ]
  fm <- survival::Surv(time, status) ~ age + sex
  fit_in_fun <- function(f) {
    d <- big[1:150, ]
    survival::coxph(f, data = d)
  }
  # Where the formula was written, an object of the same name: other rows.
  d <- big[60:228, ]
  err <- tryCatch(
    table_regression(
      fit_in_fun(fm),
      show_columns = c("b", "rmst"),
      tau = 365,
      boot_n = 5
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "does not match the fitted sample", fixed = TRUE)
  expect_match(
    msg,
    "probably modified after the model was fitted",
    fixed = TRUE
  )
  expect_match(msg, "formula written outside it", fixed = TRUE)
  # A parametric survival model takes the same path.
  sr_in_fun <- function(f) {
    d <- big[1:150, ]
    survival::survreg(f, data = d)
  }
  expect_error(
    spicy:::.survreg_estimand_data(sr_in_fun(fm)),
    "formula written outside it",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # The remedy: the formula written in the call of the model function.
  fit_in_fun2 <- function() {
    d <- big[1:150, ]
    survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  }
  rows <- spicy:::.coxph_estimand_data(fit_in_fun2())
  expect_identical(nrow(rows), 150L)
  expect_identical(rownames(rows), rownames(big)[1:150])
})
