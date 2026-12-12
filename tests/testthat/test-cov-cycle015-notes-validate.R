# Coverage of the argument checks of the regression tables, cycle 0.15:
# R/regression_validate.R, R/regression_transform.R and
# R/regression_screen.R. Each test asserts the message the user reads.

# ---- cluster length: the label names the model of a list -----------------

test_that("a cluster of the wrong length names `cluster` for one rq model", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  fit <- quantreg::rq(mpg ~ hp, data = mtcars)
  expect_error(
    table_regression(fit, vcov = "bootstrap", cluster = 1:5),
    "`cluster` has length 5 but the model requires length 32.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a cluster of the wrong length names `cluster[[1]]` for two rq models", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  fit <- quantreg::rq(mpg ~ hp, data = mtcars)
  expect_error(
    table_regression(list(fit, fit), vcov = "bootstrap", cluster = 1:5),
    "`cluster[[1]]` has length 5 but the model requires length 32.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a CR cluster of the wrong length names its model in a list", {
  skip_on_cran()
  m1 <- lm(mpg ~ hp, data = mtcars)
  m2 <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    table_regression(m1, vcov = "CR1", cluster = 1:5),
    "`cluster` has length 5 but the model requires length 32.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(list(m1, m2), vcov = "CR1", cluster = 1:5),
    "`cluster[[1]]` has length 5 but the model requires length 32.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- term tests: two models without the requested test -------------------

test_that("the models without a partial F are named, in the plural or not", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m_lm <- lm(mpg ~ cyl, data = d)
  m_glm <- suppressWarnings(glm(am ~ cyl, data = d, family = binomial))
  m_cox <- survival::coxph(survival::Surv(mpg) ~ cyl, data = d)
  expect_error(
    table_regression(
      list(m_lm, m_glm, m_cox),
      show_columns = c("b", "partial_f")
    ),
    paste0(
      "Model 2 (class `glm`, binomial) and model 3 (class `coxph`) have no ",
      "`\"partial_f\"`: their term-level test is `\"partial_chi2\"`."
    ),
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # One such model: the singular.
  expect_error(
    table_regression(list(m_lm, m_glm), show_columns = c("b", "partial_f")),
    paste0(
      "Model 2 (class `glm`, binomial) has no `\"partial_f\"`: its ",
      "term-level test is `\"partial_chi2\"`."
    ),
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- add_rows: the singular of "column" ----------------------------------

test_that("add_rows of the wrong width counts its columns", {
  skip_on_cran()
  fit <- lm(mpg ~ hp, data = mtcars)
  expect_error(
    table_regression(fit, add_rows = data.frame(a = "x")),
    "`add_rows` has 1 column, where a table of 1 model needs 2.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, add_rows = data.frame(a = "x", b = "1", c = "2")),
    "`add_rows` has 3 columns, where a table of 1 model needs 2.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- keep / drop / order: several patterns named at once -----------------

test_that("drop patterns that match only cut-points are named and counted", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- mtcars
  d$gear <- factor(d$gear)
  fit <- MASS::polr(gear ~ hp, data = d, Hess = TRUE)
  expect_warning(
    out <- table_regression(
      fit,
      drop = c("^3\\|4$", "^4\\|5$"),
      output = "data.frame"
    ),
    paste0(
      "`drop` patterns \"^3\\\\|4$\", \"^4\\\\|5$\" match only cut-points ",
      "of an ordinal model, which `drop` does not remove."
    ),
    fixed = TRUE
  )
  # The cut-points stay, header and two rows: `show_thresholds` governs
  # them.
  expect_identical(sum(out$variable == "Thresholds"), 3L)
  expect_warning(
    table_regression(fit, drop = "^3\\|4$", output = "data.frame"),
    paste0(
      "`drop` pattern \"^3\\\\|4$\" matches only cut-points of an ordinal ",
      "model, which `drop` does not remove."
    ),
    fixed = TRUE
  )
})

test_that("order patterns that select the intercept only are refused", {
  skip_on_cran()
  expect_error(
    table_regression(
      lm(mpg ~ hp, data = mtcars),
      order = c("Intercept", "^\\(Intercept\\)$")
    ),
    "`order` patterns \"Intercept\", \"^\\\\(Intercept\\\\)$\" select the intercept only.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(lm(mpg ~ hp, data = mtcars), order = "Intercept"),
    "`order` pattern \"Intercept\" selects the intercept only.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a table without coefficients exempts no row", {
  skip_on_cran()
  expect_identical(
    spicy:::.reg_exempt_names(list(coefs_aligned = NULL)),
    list()
  )
  expect_identical(
    spicy:::.reg_exempt_names(list(coefs_aligned = data.frame())),
    list()
  )
})

# ---- univariable screen: the weights column ------------------------------

test_that("an ordered weights column is named with 'an'", {
  skip_on_cran()
  d <- mtcars
  d$w <- factor(rep(1:2, 16), ordered = TRUE)
  expect_error(
    table_regression_uv(d, mpg, c(hp, wt), weights = w),
    "`weights` must be a numeric column; `w` is an `ordered`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_identical(spicy:::.screen_class_phrase(1L), "an `integer`")
  expect_identical(spicy:::.screen_class_phrase("a"), "a `character`")
})

test_that("a Cox screen counts its rows of weight 0", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung[1:60, ]
  d$w <- 1
  d$w[3] <- 0
  expect_error(
    table_regression_uv(
      d,
      survival::Surv(time, status),
      c(age, sex),
      method = "coxph",
      weights = w
    ),
    "The `weights` column `w` has 1 row of weight 0, which a Cox model refuses.",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
  d$w[4] <- 0
  expect_error(
    table_regression_uv(
      d,
      survival::Surv(time, status),
      c(age, sex),
      method = "coxph",
      weights = w
    ),
    "The `weights` column `w` has 2 rows of weight 0, which a Cox model refuses.",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
})
