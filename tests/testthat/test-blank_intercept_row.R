# An intercept row with no value in any displayed column (a table of AME
# columns alone) leaves the display. tidy() and the long output keep it.

ame_cols <- c("ame", "ame_se", "ame_p")
has_icpt <- function(x) any(trimws(x) == "(Intercept)")

test_that("a glm under AME columns alone shows no intercept row", {
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  df <- table_regression(fit, show_columns = ame_cols)
  expect_false(has_icpt(df$Variable))
  expect_identical(trimws(df$Variable[1:2]), c("wt", "hp"))
  out <- capture.output(print(df))
  expect_false(any(grepl("(Intercept)", out, fixed = TRUE)))
  # As soon as B is displayed, the intercept has a value and stays.
  df_b <- table_regression(fit, show_columns = c("b", "ame"))
  expect_true(has_icpt(df_b$Variable))
})

test_that("an lm under AME columns alone shows no intercept row", {
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  expect_false(has_icpt(
    table_regression(fit, show_columns = ame_cols)$Variable
  ))
  expect_true(has_icpt(
    table_regression(fit, show_columns = c("b", "ame"))$Variable
  ))
})

test_that("intercept_position = \"last\" drops the empty row silently", {
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  expect_no_warning(
    df <- table_regression(
      fit,
      show_columns = ame_cols,
      intercept_position = "last"
    )
  )
  expect_false(has_icpt(df$Variable))
})

test_that("two models side by side drop an intercept empty in both", {
  m1 <- lm(mpg ~ wt + hp, data = mtcars)
  m2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  df <- table_regression(list(m1, m2), show_columns = ame_cols)
  expect_false(has_icpt(df$Variable))
  expect_true(has_icpt(
    table_regression(list(m1, m2), show_columns = c("b", "ame"))$Variable
  ))
})

test_that("a column with a value for the intercept keeps its row", {
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  df <- table_regression(fit, show_columns = "n_events")
  expect_true(has_icpt(df$Variable))
})

test_that("partial effect sizes alone drop the intercept, not factor levels", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- lm(mpg ~ wt + cyl, data = d)
  df <- table_regression(fit, show_columns = "partial_eta2")
  expect_false(has_icpt(df$Variable))
  expect_true(all(c("6", "8") %in% trimws(df$Variable)))
})

test_that("table_regression_uv(show_intercept = TRUE) drops empty intercepts", {
  df <- table_regression_uv(
    mtcars,
    outcome = "am",
    predictors = c("wt", "hp"),
    family = binomial,
    show_columns = ame_cols,
    show_intercept = TRUE
  )
  out <- capture.output(print(df))
  expect_false(any(grepl("(Intercept)", out, fixed = TRUE)))
})

test_that("table_stack() of two AME tables shows no intercept row", {
  m1 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  m2 <- glm(vs ~ wt + hp, data = mtcars, family = binomial)
  st <- table_stack(
    table_regression(m1, show_columns = ame_cols),
    table_regression(m2, show_columns = ame_cols)
  )
  out <- capture.output(print(st))
  expect_false(any(grepl("(Intercept)", out, fixed = TRUE)))
})

test_that("a rich engine shows no intercept row under AME columns", {
  skip_if_not_installed("tinytable")
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  tt <- table_regression(fit, show_columns = ame_cols, output = "tinytable")
  expect_false(has_icpt(tt@data[[1L]]))
})

test_that("tidy() and the long output keep the intercept's B row", {
  skip_if_not_installed("broom")
  fit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  tab <- table_regression(fit, show_columns = ame_cols)
  td <- broom::tidy(tab)
  expect_true(any(td$term == "(Intercept)" & td$estimate_type == "B"))
  long <- table_regression(fit, show_columns = ame_cols, output = "long")
  expect_true(any(long$term == "(Intercept)" & long$estimate_type == "B"))
})
