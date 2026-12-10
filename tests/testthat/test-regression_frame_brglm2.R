# as_regression_frame() method for a glm fitted by brglm2::brglmFit():
# the glm table, its title naming the estimator of `type`, and no quantity
# of a likelihood the fit does not maximize.

br_data <- function() {
  set.seed(20261210)
  d <- data.frame(
    x = rnorm(80),
    g = factor(sample(c("a", "b", "c"), 80, TRUE))
  )
  d$y <- stats::rbinom(80, 1, stats::plogis(0.3 + d$x))
  d$cnt <- stats::rpois(80, exp(0.5 + 0.3 * d$x))
  d
}

br_fit <- function(
  d,
  type = "AS_mean",
  formula = y ~ x + g,
  family = binomial
) {
  glm(
    formula,
    family = family,
    data = d,
    method = brglm2::brglmFit,
    type = type
  )
}

br_table <- function(fit, ...) {
  suppressWarnings(table_regression(fit, ..., output = "data.frame"))
}

br_title_of <- function(fit, ...) {
  suppressWarnings(table_regression(fit, ...))
}

test_that("a bias-reduced fit gives the estimates and Wald tests of summary()", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  fit <- br_fit(br_data())
  fr <- as_regression_frame(fit)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  sm <- stats::coef(summary(fit))
  expect_equal(b$estimate, unname(sm[, 1L]), tolerance = 1e-10)
  expect_equal(b$std_error, unname(sm[, 2L]), tolerance = 1e-10)
  expect_equal(b$p_value, unname(sm[, 4L]), tolerance = 1e-10)
  expect_true(all(b$test_type == "z"))
})

test_that("Firth's estimates (AS_mean) are those of logistf", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  skip_if_not_installed("logistf")
  d <- logistf::sex2
  f <- case ~ age + oc + vic + vicl + vis + dia
  br <- glm(
    f,
    family = binomial,
    data = d,
    method = brglm2::brglmFit,
    type = "AS_mean",
    epsilon = 1e-12
  )
  lf <- logistf::logistf(
    f,
    data = d,
    control = logistf::logistf.control(
      xconv = 1e-10,
      gconv = 1e-10
    )
  )
  expect_equal(
    unname(stats::coef(br)),
    unname(stats::coef(lf)),
    tolerance = 1e-6
  )
})

test_that("the title names the estimator of the type", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  titles <- c(
    AS_mean = "Logistic regression (mean bias reduction)",
    AS_median = "Logistic regression (median bias reduction)",
    AS_mixed = "Logistic regression (mixed bias reduction)",
    MPL_Jeffreys = "Logistic regression (Jeffreys-prior penalty)",
    correction = "Logistic regression (bias correction)"
  )
  for (ty in names(titles)) {
    expect_match(
      attr(br_title_of(br_fit(d, ty)), "title"),
      titles[[ty]],
      fixed = TRUE,
      label = ty
    )
  }
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(br_title_of(br_fit(d)), "title"),
    "Régression logistique (réduction du biais moyen)",
    fixed = TRUE
  )
})

test_that("no fit statistic of a likelihood, Tjur's R-squared on request", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  fit <- br_fit(br_data())
  out <- br_table(fit)
  expect_false(any(out$.row_role == "fit_stat" & out$variable != "nobs"))
  for (tk in c("aic", "bic", "pseudo_r2_mcfadden", "pseudo_r2_nagelkerke")) {
    expect_error(
      table_regression(fit, show_fit_stats = tk),
      class = "spicy_invalid_input",
      label = tk
    )
  }
  out <- br_table(fit, show_fit_stats = c("nobs", "pseudo_r2_tjur"))
  expect_true("pseudo_r2_tjur" %in% out$variable)
})

test_that("type = \"ML\" is the glm of maximum likelihood", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  fit <- br_fit(d, "ML")
  ref <- glm(y ~ x + g, family = binomial, data = d)
  out <- br_table(fit)
  expect_identical(
    attr(br_title_of(fit), "title"),
    attr(br_title_of(ref), "title")
  )
  expect_true("aic" %in% out$variable)
  fr <- as_regression_frame(fit)
  expect_true(fr$info$supports$nested_lrt)
})

test_that("nested = TRUE is refused for a bias-reduced fit", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  expect_error(
    table_regression(
      list(br_fit(d, formula = y ~ x), br_fit(d)),
      nested = TRUE
    ),
    "not available for `brglmFit`",
    class = "spicy_invalid_input"
  )
})

test_that("partial_chi2 is the Wald test of the covariance matrix of the fit", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  fit <- br_fit(br_data())
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  b <- stats::coef(fit)
  V <- stats::vcov(fit)
  i <- c("gb", "gc")
  w <- drop(t(b[i]) %*% solve(V[i, i], b[i]))
  expect_equal(pc$estimate[pc$parent_var == "g"][1L], w, tolerance = 1e-8)
  expect_equal(
    pc$estimate[pc$parent_var == "x"][1L],
    unname((b[["x"]] / sqrt(V["x", "x"]))^2),
    tolerance = 1e-8
  )
  expect_match(
    attr(br_table(fit, show_columns = c("b", "partial_chi2")), "note"),
    "partial Wald chi-squared",
    fixed = TRUE
  )
})

test_that("only the classical variance is offered", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  fit <- br_fit(br_data())
  expect_error(
    table_regression(fit, vcov = "HC1"),
    class = "spicy_unsupported_vcov"
  )
})

test_that("the AME of a Firth fit is noted as biased toward 0.5", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- br_data()
  note <- attr(br_table(br_fit(d), show_columns = c("b", "ame")), "note")
  expect_match(note, "biased toward 0.5", fixed = TRUE)
  note <- attr(
    br_table(br_fit(d, "AS_median"), show_columns = c("b", "ame")),
    "note"
  )
  expect_no_match(note, "biased toward 0.5", fixed = TRUE)
})

test_that("a Poisson fit keeps its family title and drops its AIC", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  fit <- br_fit(br_data(), "AS_mixed", cnt ~ x, poisson)
  out <- br_table(fit)
  expect_match(
    attr(br_title_of(fit), "title"),
    "Poisson regression (mixed bias reduction)",
    fixed = TRUE
  )
  expect_false("aic" %in% out$variable)
})

test_that("brmultinom, bracl and bias-reduced brnb fits are refused", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  d$o <- factor(sample(1:3, nrow(d), TRUE), ordered = TRUE)
  expect_error(
    table_regression(brglm2::brmultinom(g ~ x, data = d)),
    "multinomial",
    class = "spicy_unsupported_class"
  )
  expect_error(
    table_regression(brglm2::bracl(o ~ x, data = d)),
    "adjacent-category",
    class = "spicy_unsupported_class"
  )
  expect_error(
    table_regression(brglm2::brnb(cnt ~ x, data = d)),
    "type = \"ML\"",
    class = "spicy_unsupported_class"
  )
  expect_no_error(suppressWarnings(
    table_regression(brglm2::brnb(cnt ~ x, data = d, type = "ML"))
  ))
})
