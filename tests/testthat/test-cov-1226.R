# Coverage-targeted tests for three branches that the CI coverage of
# 2026-12-26 reported without a test:
#   * the data of the call of a fit whose formula has no environment
#   * the warning of a term-level statistic left empty, with and without
#     the name of its model
#   * a table of outcomes that carries no plot data
#   * the blocks of a table of outcomes on several scales, without labels

test_that("the data of the call are not read for a formula without environment", {
  skip_on_cran()
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_identical(rownames(.ame_formula_env_data(fit)), rownames(mtcars))
  attr(fit$terms, ".Environment") <- NULL
  expect_null(.ame_formula_env_data(fit))
})

test_that("the warning of a statistic left empty names its model when it has one", {
  skip_on_cran()
  expect_warning(
    .warn_partial_undefined("partial F", "x", "its design has no row"),
    "The partial F of `x` is not computed: its design has no row.",
    fixed = TRUE
  )
  expect_warning(
    .warn_partial_undefined("partial F", "x", "its design has no row", 1L),
    "The partial F of `x` in .+ is not computed: its design has no row\\."
  )
})

test_that("a table of outcomes without plot data keeps none", {
  skip_on_cran()
  frames <- list(list(
    info = list(
      extras = list(
        outcome_blocks = data.frame(
          outcome = "y",
          measure = "B",
          mixed_scale = FALSE,
          display = "B"
        )
      )
    )
  ))
  expect_null(.reg_plot_outcome_measures(NULL, frames))
})

test_that("the blocks of outcomes on several scales are named without labels", {
  skip_on_cran()
  frames <- list(list(
    info = list(
      extras = list(
        outcome_keys = data.frame(key = "y", outcome = "y", term = "y"),
        outcome_blocks = data.frame(
          outcome = "y",
          measure = "B",
          mixed_scale = TRUE
        )
      )
    )
  ))
  out <- .reg_outcome_block_labels(frames, NULL)
  expect_identical(out$terms, c(y = "y (B)"))
  expect_identical(out$frames[[1L]]$info$extras$outcome_blocks$display, "y")
})

test_that("the reference note leaves out a model that has not the factor", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d2 <- d
  d2$cyl <- stats::relevel(d2$cyl, "6")
  tb <- table_regression(
    list(
      lm(mpg ~ wt + cyl, data = d),
      lm(mpg ~ wt + cyl, data = d2),
      lm(mpg ~ wt, data = d)
    ),
    reference_style = "footer"
  )
  note <- gsub(
    "\u00a0",
    " ",
    paste(attr(tb, "note"), collapse = " "),
    fixed = TRUE
  )
  expect_match(
    note,
    "Reference categories: cyl = 4 (Model 1), 6 (Model 2).",
    fixed = TRUE
  )
  expect_no_match(note, "Model 3", fixed = TRUE)
})
