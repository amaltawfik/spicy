# Cluster-robust (CR*) Satterthwaite df edge cases for glm / lm_robust.
#
# These cover two genuinely-reachable but previously-untested branches:
#   * glm + CR2 where clubSandwich returns a NON-finite Satterthwaite df
#     (perfect separation by a between-cluster predictor) -> z fallback.
#   * estimatr::lm_robust + CR2 where the Satterthwaite df VARIES across
#     coefficients -> the vectorized qt() CI rebuild must use per-coef df.

test_that("glm CR2 + perfect separation: non-finite Satterthwaite df falls back to z", {
  skip_if_not_installed("clubSandwich")
  # A predictor perfectly separating y and constant within every cluster makes
  # clubSandwich::coef_test(test = "Satterthwaite") return df_Satt = NaN for
  # that coefficient (verified empirically). Inference must fall back to the
  # normal (z) critical value rather than erroring.
  cl <- factor(rep(1:2, each = 15))
  d <- data.frame(y = rep(c(0, 1), each = 15), x = rep(c(0, 1), each = 15))
  fit <- suppressWarnings(glm(y ~ x, data = d, family = binomial))
  td <- suppressWarnings(
    broom::tidy(table_regression(fit, vcov = "CR2", cluster = cl))
  )
  xrow <- td[td$estimate_type == "B" & td$term == "x", ]
  expect_identical(nrow(xrow), 1L)
  # NaN Satterthwaite df: the row is a z-test, df Inf.
  expect_identical(xrow$df, Inf)
  expect_identical(xrow$test_type, "z")
  expect_true(
    is.finite(xrow$conf.low) && # z fallback still produced a CI
      is.finite(xrow$conf.high)
  )
})

test_that("the B rows of a CR2 lm take one coef_test() for all coefficients", {
  skip_if_not_installed("clubSandwich")
  set.seed(31)
  d <- data.frame(cl = rep(1:20, each = 5), x1 = rnorm(100), x2 = rnorm(100))
  d$x3 <- rnorm(100) + rnorm(20)[d$cl]
  d$y <- 1 + d$x1 - d$x3 + rnorm(100) + rnorm(20)[d$cl]
  fit <- lm(y ~ x1 + x2 + x3, d)
  real <- clubSandwich::coef_test
  n_calls <- 0L
  local_mocked_bindings(
    coef_test = function(...) {
      n_calls <<- n_calls + 1L
      real(...)
    },
    .package = "clubSandwich"
  )
  td <- as.data.frame(broom::tidy(
    table_regression(fit, vcov = "CR2", cluster = ~cl)
  ))
  b <- td[td$estimate_type == "B", ]
  expect_identical(nrow(b), 4L)
  expect_gte(n_calls, 1L)
  expect_identical(n_calls, 1L)
  ct <- real(
    fit,
    vcov = clubSandwich::vcovCR(fit, cluster = d$cl, type = "CR2"),
    test = "Satterthwaite"
  )
  expect_equal(b$df, unname(ct$df_Satt[match(b$term, rownames(ct))]))
})

test_that("estimatr lm_robust CR2: per-coefficient (varying) df is carried through", {
  skip_if_not_installed("estimatr")
  set.seed(8)
  d <- data.frame(
    y = rnorm(60),
    x = rnorm(60),
    z = rnorm(60),
    cl = factor(rep(1:10, each = 6))
  )
  fit <- estimatr::lm_robust(
    y ~ x + z,
    data = d,
    clusters = cl,
    se_type = "CR2"
  )
  sm_df <- summary(fit)$coefficients[, "DF"]
  td <- broom::tidy(table_regression(fit))
  frame_df <- td$df[td$estimate_type == "B" & !is.na(td$df)]
  # The CR2 df genuinely varies across coefficients; the frame must carry the
  # per-coefficient df (so each CI uses the right qt() df), not one scalar.
  expect_gt(length(unique(round(frame_df, 4))), 1L)
  expect_equal(sort(unname(frame_df)), sort(unname(sm_df)), tolerance = 1e-6)
})
