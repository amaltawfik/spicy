# Coverage of the extractors of lm, multinom, mgcv and fixest fits, of
# the contrast readers, of the jackknife with an offset, of the Type II
# test of a fit without intercept, and of two refusals.

test_that("an lm fit made with model = FALSE is rebuilt from its data", {
  skip_on_cran()
  f0 <- lm(mpg ~ wt + hp, data = mtcars, model = FALSE)
  f1 <- lm(mpg ~ wt + hp, data = mtcars)
  expect_null(f0$model)
  expect_equal(
    table_regression(f0, output = "data.frame"),
    table_regression(f1, output = "data.frame")
  )
})

test_that("a binary multinom fit is one row block, named by its non-reference outcome", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- mtcars
  d$am2 <- factor(d$am, levels = 0:1, labels = c("auto", "manual"))
  fit <- nnet::multinom(am2 ~ wt, data = d, trace = FALSE)
  # coef() of a binary multinom is a vector, not a matrix.
  expect_false(is.matrix(stats::coef(fit)))
  fr <- as_regression_frame(fit)
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  expect_identical(unique(b$outcome_level), "manual")
  expect_equal(b$estimate, unname(stats::coef(fit)), tolerance = 1e-12)
  expect_equal(
    b$std_error,
    unname(summary(fit)$standard.errors),
    tolerance = 1e-10
  )
})

test_that("a GAM with a Tweedie family of fixed power is titled 'Tweedie GAM'", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  set.seed(2)
  d <- data.frame(x = runif(100))
  d$y <- stats::rgamma(100, 2, 2) * rbinom(100, 1, 0.8)
  fit <- mgcv::gam(y ~ s(x, k = 5), data = d, family = mgcv::Tweedie(1.5))
  expect_identical(fit$family$family, "Tweedie(1.5)")
  expect_identical(
    spicy:::.gam_title_prefix(fit$family, is_gaussian_identity = FALSE),
    "Tweedie GAM"
  )
  expect_match(
    attr(table_regression(fit), "title"),
    "Tweedie GAM",
    fixed = TRUE
  )
})

test_that("Type II F of a term whose base model is empty (no intercept)", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(
    x = stats::rnorm(40),
    g = factor(rep(c("a", "b"), 20)),
    w = runif(40, 0.5, 2),
    off = stats::rnorm(40, sd = 0.1)
  )
  d$y <- 1 + d$x + stats::rnorm(40)
  # g is tested without g:x, in a model with no other column: its base
  # model is empty, and its residual sum of squares is that of y.
  fit <- lm(y ~ 0 + g + g:x, data = d)
  r <- spicy:::compute_lm_type2_f_stat(fit, "g")
  rss_with <- stats::deviance(lm(y ~ 0 + g, data = d))
  expect_equal(
    r$f_obs,
    ((sum(d$y^2) - rss_with) / 2) /
      (stats::deviance(fit) / stats::df.residual(fit)),
    tolerance = 1e-10
  )
  expect_identical(r$df1, 2L)
  # Weighted, with an offset: the base residual is y - offset.
  fit_w <- lm(y ~ 0 + g + g:x, data = d, weights = w, offset = off)
  r_w <- spicy:::compute_lm_type2_f_stat(fit_w, "g")
  rss_with_w <- stats::deviance(lm(
    y ~ 0 + g,
    data = d,
    weights = w,
    offset = off
  ))
  expect_equal(
    r_w$f_obs,
    ((sum(d$w * (d$y - d$off)^2) - rss_with_w) / 2) /
      (stats::deviance(fit_w) / stats::df.residual(fit_w)),
    tolerance = 1e-10
  )
})

test_that("the jackknife of a glm with an offset leaves the offset of each row out", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(x = stats::rnorm(30), t = runif(30, 1, 5))
  d$y <- stats::rpois(30, d$t * exp(0.2 + 0.3 * d$x))
  fit <- stats::glm(y ~ x + offset(log(t)), data = d, family = poisson())
  b <- t(vapply(
    seq_len(nrow(d)),
    function(i) {
      stats::coef(stats::glm(
        y ~ x + offset(log(t)),
        data = d[-i, ],
        family = poisson()
      ))
    },
    numeric(2)
  ))
  ctr <- sweep(b, 2L, colMeans(b))
  want <- (nrow(d) - 1) / nrow(d) * crossprod(ctr)
  got <- spicy:::compute_resample_vcov_jackknife(fit)
  expect_equal(unname(got), unname(want), tolerance = 1e-6)
})

test_that("df is refused for a posterior, whatever its value", {
  skip_on_cran()
  for (cls in c("stanreg", "brmsfit")) {
    expect_error(
      spicy:::validate_df_arg(
        Inf,
        list(structure(list(), class = cls)),
        "classical",
        NULL,
        "wald"
      ),
      "A posterior has no Wald test",
      class = "spicy_unsupported",
      label = cls
    )
  }
})

test_that("a refusal names the classes a univariable screen stands for", {
  skip_on_cran()
  frames <- list(
    list(
      info = list(
        class = "uv_screen",
        extras = list(screen_classes = c("coxph", "glm"))
      )
    ),
    list(info = list(class = "lm", extras = list())),
    list(info = list(extras = list()))
  )
  expect_identical(
    spicy:::.frame_class_labels(frames),
    c("coxph", "glm", "lm", "?")
  )
})

test_that("only an indicator coding gives a factor its reference level", {
  skip_on_cran()
  lv <- c("a", "b", "c")
  codings <- function(spec) {
    spicy:::.spicy_indicator_codings(list(g = lv), list(g = spec))
  }
  # A function, not a name or a matrix: no matrix to read.
  expect_null(spicy:::.spicy_contrast_matrix(stats::contr.sum, lv))
  expect_identical(codings(stats::contr.sum), list())
  # Sum coding: not 0 / 1.
  expect_identical(codings(stats::contr.sum(3)), list())
  # One indicator column for three levels: two rows of zeros, no reference.
  expect_identical(
    codings(stats::contr.treatment(3)[, 2L, drop = FALSE]),
    list()
  )
  # contr.SAS: the last level is the reference.
  expect_identical(codings("contr.SAS")$g$reference, "c")
})

test_that("the factor levels of a fixest fit leave an i() term out", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  set.seed(4)
  d <- data.frame(
    g = factor(sample(c("a", "b", "c"), 90, replace = TRUE)),
    h = factor(sample(c("u", "v"), 90, replace = TRUE)),
    x = stats::rnorm(90),
    fe = factor(rep(1:9, 10))
  )
  d$y <- 1 + d$x + as.integer(d$g) + stats::rnorm(90)
  # fixest finds i() on the search path at the fit. Evaluated alone,
  # i(g) is not a factor: only the plain factor h is read.
  fit <- local({
    withr::local_package("fixest")
    fixest::feols(y ~ i(g) + h + x | fe, data = d, notes = FALSE)
  })
  expect_identical(spicy:::.spicy_get_xlevels_base(fit), list(h = c("u", "v")))
})

test_that("an i() factor interacted with a variable is not a plain i() factor", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  set.seed(4)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), 30)), x = stats::rnorm(90))
  d$y <- 1 + d$x + stats::rnorm(90)
  fit <- fixest::feols(y ~ i(g):x, data = d, notes = FALSE)
  expect_identical(attr(stats::terms(fit), "term.labels"), "i(g):x")
  expect_identical(spicy:::.fixest_i_factors(fit), list())
})

test_that("a lean fixest fit without its weights or fitted values has no log-likelihood", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  set.seed(4)
  d <- data.frame(
    x = stats::rnorm(60),
    w = runif(60, 0.5, 2),
    fe = factor(rep(1:6, 10))
  )
  d$y <- 1 + d$x + stats::rnorm(60)
  d$yp <- stats::rgamma(60, 2, 1)
  k_df <- function(ll) attr(ll, "df")
  # Weighted feols and Gaussian feglm: lean = TRUE drops the weights.
  f1 <- fixest::feols(
    y ~ x | fe,
    data = d,
    weights = ~w,
    lean = TRUE,
    notes = FALSE
  )
  f2 <- fixest::feglm(
    y ~ x | fe,
    data = d,
    weights = ~w,
    lean = TRUE,
    family = stats::gaussian(),
    notes = FALSE
  )
  # Unweighted Gamma feglm: lean = TRUE drops the fitted values.
  f3 <- fixest::feglm(
    yp ~ x | fe,
    data = d,
    lean = TRUE,
    family = stats::Gamma(link = "log"),
    notes = FALSE
  )
  for (f in list(f1, f2, f3)) {
    ll <- spicy:::.fixest_twin_loglik(f)
    expect_true(is.na(ll))
    expect_identical(k_df(ll), f$nparams + 1)
  }
  # Kept, the weights give the Gaussian log-likelihood back.
  f1k <- fixest::feols(y ~ x | fe, data = d, weights = ~w, notes = FALSE)
  expect_true(is.finite(spicy:::.fixest_twin_loglik(f1k)))
})
