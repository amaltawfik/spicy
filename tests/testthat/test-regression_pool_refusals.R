# What table_regression() refuses among the objects and the fits of
# multiply imputed data (R/regression_pool.R).

pool_data <- function(m = 3L) {
  suppressWarnings(mice::mice(
    mice::nhanes2,
    m = m,
    seed = 1,
    print = FALSE
  ))
}

test_that("the pooled object and the imputed data are refused with the way out", {
  skip_on_cran()
  skip_if_not_installed("mice")
  imp <- pool_data()
  fits <- with(imp, lm(chl ~ bmi + age))
  for (fb in list(NULL, "broom")) {
    err <- expect_error(
      table_regression(mice::pool(fits), fallback = fb),
      class = "spicy_unsupported"
    )
    expect_match(
      conditionMessage(err),
      "Pass the object that `with()` returned",
      fixed = TRUE
    )
    expect_false(grepl("fallback", conditionMessage(err), fixed = TRUE))
  }
  err <- expect_error(table_regression(imp), class = "spicy_unsupported")
  expect_match(conditionMessage(err), "with(imp, lm(y ~ x))", fixed = TRUE)
  err <- expect_error(
    table_regression_uv(imp, outcome = chl, predictors = c(bmi, age)),
    class = "spicy_invalid_data"
  )
  expect_match(conditionMessage(err), "`mids` holds several", fixed = TRUE)
})
