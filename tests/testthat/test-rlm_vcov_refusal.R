# The refusal of a robust or resampled variance for MASS::rlm says why, by
# family of values: sandwich's HC leverages come from the last reweighted
# least-squares step, clubSandwich takes the model as an lm, and the
# resamplers refit by least squares.

test_that("the rlm refusal gives the reason of each family of values", {
  skip_if_not_installed("MASS")
  fit <- MASS::rlm(stack.loss ~ ., stackloss)
  msg <- function(v) {
    err <- expect_error(
      table_regression(fit, vcov = v),
      class = "spicy_unsupported_vcov"
    )
    conditionMessage(err)
  }
  hc <- msg("HC3")
  expect_match(
    hc,
    "`vcov = \"HC3\"` is not available for `rlm` models.",
    fixed = TRUE
  )
  expect_match(hc, "leverages of HC2-HC5", fixed = TRUE)
  expect_match(
    hc,
    "spicy has not validated them for an M-estimator.",
    fixed = TRUE
  )
  expect_match(hc, "This class supports: classical.", fixed = TRUE)
  expect_match(msg("CR1"), "clubSandwich has no `rlm` method", fixed = TRUE)
  expect_match(
    msg("bootstrap"),
    "The bootstrap and the jackknife refit by least squares, not by the M-estimator.",
    fixed = TRUE
  )
  expect_match(msg("jackknife"), "refit by least squares", fixed = TRUE)
  # A value of another class (quantile regression) keeps the generic text.
  nid <- msg("nid")
  expect_no_match(nid, "least squares|leverages|clubSandwich")
  expect_match(nid, "This class supports: classical.", fixed = TRUE)
})

test_that("the rlm refusals keep their text", {
  skip_if_not_installed("MASS")
  fit <- MASS::rlm(stack.loss ~ ., stackloss)
  for (v in c("HC0", "CR2", "bootstrap")) {
    expect_snapshot(
      table_regression(fit, vcov = v),
      error = TRUE
    )
  }
})
