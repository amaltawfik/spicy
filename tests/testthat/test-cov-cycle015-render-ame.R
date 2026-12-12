# Coverage of the AME helpers (R/regression_ame.R and
# R/regression_ame_marginal.R), cycle 0.15: the data check of a fit that
# predicts nothing on its data, the df of an AME on t, and the design of
# the random effects of a marginal AME. Each test pins a value or a
# condition.

test_that("a fit whose predict() fails on its data is not compared", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  fit <- ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine)
  # clmm has no predict(): nothing is known to be wrong with the data.
  expect_null(.ame_data_predict(fit))
  expect_null(.ame_data_check(fit, ordinal::wine))
  # Against a fit that predicts, rows gone are a reason.
  g <- glm(am ~ wt, family = binomial, data = mtcars)
  expect_type(.ame_data_check(g, mtcars[-1L, ]), "character")
})

test_that("an AME of a model nonlinear in its coefficients takes the smallest df", {
  skip_on_cran()
  fit <- glm(mpg ~ wt + hp, family = Gamma(link = "log"), data = mtcars)
  df_coef <- c("(Intercept)" = 1.2, wt = 3.5, hp = 2.4)
  rows <- data.frame(
    term = c("wt", "hp"),
    parent_var = c("wt", "hp"),
    is_ref = FALSE,
    estimate = c(-4, -0.03),
    std_error = c(1, 0.02),
    df = Inf,
    test_type = "z",
    p_value = NA_real_,
    ci_lower = NA_real_,
    ci_upper = NA_real_
  )
  out <- .ame_rows_min_df(rows, fit, df_coef, 0.95)
  # No Jacobian loading is known exactly: every coefficient counts.
  expect_identical(out$df, c(1.2, 1.2))
  expect_identical(out$test_type, c("t", "t"))
  expect_equal(
    out$p_value,
    2 * stats::pt(-abs(rows$estimate / rows$std_error), 1.2)
  )
  crit <- stats::qt(0.975, 1.2)
  expect_equal(out$ci_lower, rows$estimate - crit * rows$std_error)
})

# ---- the random-effect design of a marginal AME ---------------------------

.cov015_re_data <- function() {
  set.seed(11)
  G <- 25
  d <- data.frame(
    g = factor(rep(seq_len(G), each = 16)),
    x = stats::rnorm(G * 16),
    ch = rep(c("lo", "hi"), length.out = G * 16),
    stringsAsFactors = FALSE
  )
  d$yl <- stats::rbinom(
    nrow(d),
    1L,
    stats::plogis(0.3 * d$x + stats::rnorm(G)[d$g] + 0.4 * (d$ch == "hi"))
  )
  d
}

test_that("a random slope on a text variable keeps its sorted levels", {
  skip_on_cran()
  # A glmmTMB built against another TMB warns when it loads, on some
  # machines: not the object of this test.
  suppressWarnings(skip_if_not_installed("glmmTMB"))
  d <- .cov015_re_data()
  # glmmTMB keeps the text column as text in its model frame.
  fit <- suppressMessages(suppressWarnings(glmmTMB::glmmTMB(
    yl ~ x + ch + (1 + ch | g),
    family = binomial,
    data = d
  )))
  expect_type(stats::model.frame(fit)$ch, "character")
  p <- .ame_re_parts(fit)
  expect_identical(p$xlev$ch, c("hi", "lo"))
  expect_length(p$terms, 1L)
})

test_that("the data of the fit out of reach leave the model frame alone", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("insight")
  d <- .cov015_re_data()
  fit <- lme4::glmer(yl ~ x + (1 | g), family = binomial, data = d)
  ref <- .ame_re_parts(fit)
  local_mocked_bindings(
    get_data = function(...) stop("no data"),
    .package = "insight"
  )
  got <- .ame_re_parts(fit)
  expect_equal(got$beta, ref$beta)
  expect_equal(got$V, ref$V)
})

test_that("a random-effect design rebuilt unlike the fit's is refused", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .cov015_re_data()
  fit <- lme4::glmer(yl ~ x + (1 + x | g), family = binomial, data = d)
  # Each column rebuilt twice as large: the sums of squares by row no
  # longer match those of the fit's Z.
  real <- .ame_re_z
  local_mocked_bindings(.ame_re_z = function(p, lhs, nd) 2 * real(p, lhs, nd))
  expect_error(
    .ame_re_parts(fit),
    "could not be rebuilt term by term",
    class = "spicy_invalid_input"
  )
})
