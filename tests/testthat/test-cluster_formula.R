# A `cluster` formula of several variables: `~a:b` clusters on their cells,
# and `~a + b`, which could also mean two-way clustering, is an error.

.clf_data <- function() {
  d <- MASS::birthwt
  d$race <- factor(d$race)
  d
}

test_that("`~a:b` and interaction() cluster on the cells", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("clubSandwich")
  d <- .clf_data()
  fit <- lm(bwt ~ age + lwt, d)
  se <- function(cluster) {
    table_regression(
      fit,
      vcov = "CR1",
      cluster = cluster,
      output = "data.frame"
    )$SE
  }
  ref <- se(interaction(d$race, d$smoke))
  expect_equal(se(~ race:smoke), ref, tolerance = 1e-10)
  expect_equal(se(~ interaction(race, smoke)), ref, tolerance = 1e-10)
  # One variable, whatever is written around it.
  expect_equal(se(~ factor(race)), se("race"), tolerance = 1e-10)
})

test_that("a formula of several terms is refused with both writings", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .clf_data()
  d[["my smoke"]] <- d$smoke
  fit <- lm(bwt ~ age + lwt, d)
  msg <- function(cluster, ...) {
    err <- expect_error(
      table_regression(fit, vcov = "CR1", cluster = cluster, ...),
      class = "spicy_invalid_input"
    )
    conditionMessage(err)
  }
  m <- msg(~ race + smoke)
  expect_match(m, "`cluster = ~race + smoke`", fixed = TRUE)
  expect_match(m, "`cluster = ~race:smoke`", fixed = TRUE)
  expect_match(m, "Two-way clustering is not computed here", fixed = TRUE)
  for (f in list(~ race * smoke, ~ race / smoke, ~ . + smoke)) {
    expect_match(msg(f), "or two-way clustering", fixed = TRUE)
  }
  # A name that is not syntactic keeps its backticks.
  expect_match(msg(~ race + `my smoke`), "~race:`my smoke`", fixed = TRUE)
  # A left-hand side was read as a second variable.
  expect_match(msg(bwt ~ race), "one-sided", fixed = TRUE)
  # One formula per model.
  expect_match(
    conditionMessage(expect_error(
      table_regression(
        list(fit, fit),
        vcov = "CR1",
        cluster = list(~race, ~ race + smoke)
      ),
      class = "spicy_invalid_input"
    )),
    "or two-way clustering",
    fixed = TRUE
  )
})

test_that("a table of outcomes from fitted models refuses `~a + b` too", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .clf_data()
  fits <- list(
    bwt = lm(bwt ~ smoke, d),
    lwt = lm(lwt ~ smoke, d)
  )
  err <- expect_error(
    table_regression_outcomes(
      outcomes = fits,
      exposure = smoke,
      vcov = "CR1",
      cluster = ~ race + ht
    ),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err$parent %||% err),
    "or two-way clustering",
    fixed = TRUE
  )
})
