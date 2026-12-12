# Coverage of table_regression_outcomes() and its lists of fitted models
# (R/regression_outcomes.R, R/regression_outcomes_fitted.R): the
# branches the rest of the suite leaves unexercised, each tested on what
# it does for the user.

.cov15_soc <- function() as.data.frame(sochealth)

test_that("an empty list of models is no list of models: `data` is asked for", {
  skip_on_cran()
  # `list()` evaluates without error, so the refusal carries no parent.
  err <- expect_error(
    table_regression_outcomes(outcomes = list(), exposure = age),
    "`data` is required.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_null(err$parent)
  # A selection that evaluates (a character vector) without `data`: the
  # same refusal, no parent either.
  err <- expect_error(
    table_regression_outcomes(outcomes = c("bmi", "age"), exposure = sex),
    "`data` is required.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_null(err$parent)
})

test_that("an unnamed element that cannot be evaluated is named by its place", {
  skip_on_cran()
  d <- .cov15_soc()
  m1 <- stats::lm(bmi ~ age + sex, data = d)
  err <- expect_error(
    table_regression_outcomes(
      outcomes = list(m1, cov15_object_that_does_not_exist),
      exposure = age
    ),
    "The element 2 of `outcomes` cannot be evaluated.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err$parent),
    "cov15_object_that_does_not_exist",
    fixed = TRUE
  )
})

test_that("a list as `cluster` is refused for a list of models", {
  skip_on_cran()
  d <- .cov15_soc()
  m1 <- stats::lm(bmi ~ age + sex, data = d)
  m2 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  expect_error(
    table_regression_outcomes(
      outcomes = list(BMI = m1, Wellbeing = m2),
      exposure = age,
      cluster = list("region")
    ),
    "`cluster` must be one formula or one column name for a list of models.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a fitting warning raised by one model names that model alone", {
  skip_on_cran()
  # `y1` is separated by `x`: its glm warns, the glm of `y2` does not.
  set.seed(15)
  d <- data.frame(x = seq_len(60))
  d$y1 <- as.integer(d$x > 30)
  d$y2 <- stats::rbinom(60, 1, 0.5)
  ws <- list()
  withCallingHandlers(
    table_regression_outcomes(
      d,
      outcomes = c(y1, y2),
      exposure = x,
      method = "glm"
    ),
    warning = function(w) {
      ws[[length(ws) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  fw <- Filter(function(w) inherits(w, "spicy_fit_warning"), ws)
  expect_true(length(fw) >= 1L)
  for (w in fw) {
    expect_match(
      conditionMessage(w),
      "Raised by the model for `y1`.",
      fixed = TRUE
    )
  }
})

test_that("the terms of a model whose formula is a brmsformula are read", {
  skip_on_cran()
  # A fit without terms(), whose formula() is a brmsformula: the formula
  # it holds gives the term labels. Built by hand, so no Stan model runs.
  bf <- structure(list(formula = y ~ a + b), class = c("brmsformula", "bform"))
  tt <- spicy:::.outcomes_fit_terms(list(formula = bf))
  expect_identical(attr(tt, "term.labels"), c("a", "b"))
})

test_that("an exposure only in the zero part of a glmmTMB model is refused", {
  skip_on_cran()
  # glmmTMB may warn on load about the TMB it was built with.
  suppressWarnings(skip_if_not_installed("glmmTMB"))
  set.seed(15)
  d <- data.frame(x = stats::rnorm(200), z = stats::rnorm(200))
  d$y <- stats::rpois(200, exp(0.3 + 0.2 * d$x)) * stats::rbinom(200, 1, 0.7)
  d$y2 <- stats::rpois(200, 2)
  zi <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x,
    ziformula = ~z,
    family = stats::poisson,
    data = d
  ))
  plain <- suppressWarnings(glmmTMB::glmmTMB(
    y2 ~ x + z,
    family = stats::poisson,
    data = d
  ))
  expect_identical(spicy:::.outcomes_zero_part_labels(zi), "z")
  expect_identical(spicy:::.outcomes_zero_part_labels(plain), character(0))
  expect_error(
    table_regression_outcomes(
      outcomes = list(Count = plain, Inflated = zi),
      exposure = z
    ),
    "The exposure `z` is in the zero part of the model for `Inflated` only",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a table of Bayesian models leaves the p-value out of its default columns", {
  skip_on_cran()
  d <- .cov15_soc()
  # Frequentist fits classed as rstanarm fits: the class is all the
  # branch reads, and the call into table_regression() is mocked, so no
  # Stan model runs.
  as_bayes <- function(fit) structure(fit, class = c("stanreg", class(fit)))
  b1 <- as_bayes(stats::lm(bmi ~ age + sex, data = d))
  b2 <- as_bayes(stats::lm(wellbeing_score ~ age + sex, data = d))
  m1 <- stats::lm(bmi ~ age + sex, data = d)
  m2 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  local_mocked_bindings(
    .screen_call_table_regression = function(models, args, ...) {
      args$show_columns
    }
  )
  freq <- table_regression_outcomes(
    outcomes = list(A = m1, B = m2),
    exposure = age
  )
  bayes <- table_regression_outcomes(
    outcomes = list(A = b1, B = b2),
    exposure = age
  )
  expect_true("p" %in% freq)
  expect_identical(bayes, setdiff(freq, "p"))
  # Columns the user chose are kept as they are.
  typed <- table_regression_outcomes(
    outcomes = list(A = b1, B = b2),
    exposure = age,
    show_columns = c("b", "p")
  )
  expect_identical(typed, c("b", "p"))
})

test_that("a vcov refusal names the models that refuse, in the plural", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .cov15_soc()
  l1 <- suppressMessages(lme4::lmer(bmi ~ age + (1 | region), data = d))
  l2 <- suppressMessages(lme4::lmer(
    wellbeing_score ~ age + (1 | region),
    data = d
  ))
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = l1, B = l2),
      exposure = age,
      vcov = "HC3"
    ),
    "`vcov = \"HC3\"` is not available for the models of `A` and `B` (`lmerMod`).",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  m2 <- stats::lm(wellbeing_score ~ age, data = d)
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = l1, B = m2),
      exposure = age,
      vcov = "HC3"
    ),
    "is not available for the model of `A` (`lmerMod`).",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})

test_that("a covariate whose label attribute is NA is named by its term", {
  skip_on_cran()
  d <- .cov15_soc()
  attr(d$sex, "label") <- NA_character_
  m1 <- stats::lm(bmi ~ age + sex, data = d)
  m2 <- stats::lm(wellbeing_score ~ age + sex, data = d)
  tbl <- table_regression_outcomes(
    outcomes = list(BMI = m1, Wellbeing = m2),
    exposure = age,
    labels = TRUE
  )
  expect_match(attr(tbl, "note"), "Adjusted for sex.", fixed = TRUE)
})
