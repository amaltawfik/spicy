# CR0 of the rms fits with prior weights, which rms::robcov() leaves out of
# the scores of an ols, an lrm and a cph, and of a Glm with an estimated
# dispersion, which it takes twice, differently. The oracles are the lm, glm
# and coxph of the same model.

rw_data <- function(seed = 3L, n = 400L, g = 30L) {
  withr::with_seed(seed, {
    d <- data.frame(
      x = stats::rnorm(n),
      z = stats::rnorm(n),
      cl = sample(g, n, TRUE),
      o = stats::runif(n, 0, 1.5),
      w = sample(1:4, n, TRUE) / 2
    )
    m <- 0.3 + 0.4 * d$x + d$o + stats::rnorm(g, 0, 0.6)[d$cl]
    d$b <- stats::rbinom(n, 1L, stats::plogis(m - 1))
    d$y <- m + stats::rnorm(n)
    d$t <- stats::rexp(n, exp(m - 1))
    d$e <- stats::rbinom(n, 1L, 0.8)
    d$y4 <- cut(
      m + stats::rlogis(n),
      c(-Inf, 0, 1, 2, Inf),
      labels = 1:4,
      ordered_result = TRUE
    )
    d$x[c(3L, 50L, 77L)] <- NA
    d
  })
}

# The widest relative gap between the standard errors of an rms fit under
# CR0 and those of `ref`, on the clusters of the rows used.
rw_gap <- function(fit, ref, d) {
  se <- sqrt(diag(compute_model_vcov(fit, "CR0", d$cl[!is.na(d$x)])))
  ref <- sqrt(diag(as.matrix(ref)))
  expect_length(se, length(ref))
  if (all(names(se) %in% names(ref))) {
    ref <- ref[names(se)]
  }
  max(abs(unname(se) / unname(ref) - 1))
}

rw_hc0 <- function(fit, d) {
  sandwich::vcovCL(
    fit,
    cluster = d$cl[!is.na(d$x)],
    type = "HC0",
    cadjust = FALSE
  )
}

# rms warns that the weights are not used by its validation functions, and
# glm() that weighted counts are not whole.
rw_quiet <- function(expr) suppressWarnings(expr)

test_that("CR0 of a weighted ols and lrm is that of the lm and the glm", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("sandwich")
  d <- rw_data()
  for (off in c(0, 1)) {
    d$k <- off * d$o
    f <- rms::ols(
      y ~ x + z + offset(k),
      data = d,
      weights = w,
      x = TRUE,
      y = TRUE
    )
    ref <- rw_hc0(stats::lm(y ~ x + z + offset(k), d, weights = w), d)
    expect_lt(rw_gap(f, ref, d), 1e-8)
    fb <- rw_quiet(rms::lrm(
      b ~ x + z + offset(k),
      data = d,
      weights = w,
      x = TRUE,
      y = TRUE
    ))
    g <- rw_quiet(stats::glm(
      b ~ x + z + offset(k),
      stats::binomial(),
      d,
      weights = w,
      epsilon = 1e-12
    ))
    expect_lt(rw_gap(fb, rw_hc0(g, d), d), 1e-4)
  }
  # What robcov() gives, the weights left out: the defect.
  raw <- rms::robcov(fb, cluster = d$cl)$var
  expect_gt(max(abs(sqrt(diag(raw) / diag(rw_hc0(g, d))) - 1)), 0.03)
})

test_that("CR0 of a weighted ordinal lrm is that of the polr", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  d <- rw_data()
  f <- rw_quiet(rms::lrm(
    y4 ~ x + z + offset(o),
    data = d,
    weights = w,
    x = TRUE,
    y = TRUE
  ))
  p <- rw_quiet(MASS::polr(
    y4 ~ x + z + offset(o),
    data = d,
    weights = w,
    Hess = TRUE,
    control = list(reltol = 1e-14)
  ))
  # CR1 of the polr is CR0 by G / (G - 1). Its bread is a numeric Hessian.
  g <- length(unique(d$cl[!is.na(d$x)]))
  ref <- compute_model_vcov(p, "CR1", d$cl[!is.na(d$x)]) * (g - 1) / g
  ref <- ref[c(3:5, 1:2), c(3:5, 1:2)]
  expect_lt(rw_gap(f, unname(ref), d), 1e-3)
})

test_that("CR0 of a weighted cph is the variance of coxph(cluster = )", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- rw_data()
  f <- rms::cph(
    survival::Surv(t, e) ~ x + z + offset(o),
    data = d,
    weights = w,
    x = TRUE,
    y = TRUE
  )
  ref <- survival::coxph(
    survival::Surv(t, e) ~ x + z + offset(o),
    data = d,
    weights = w,
    cluster = cl
  )
  expect_lt(rw_gap(f, ref$var, d), 1e-3)
})

test_that("CR0 of a Glm with an estimated dispersion is that of the glm", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("sandwich")
  d <- rw_data()
  for (fam in list(stats::Gamma("log"), stats::gaussian(), stats::poisson())) {
    for (w in list(rep(1, nrow(d)), d$w)) {
      d$w <- w
      d$r <- if (fam$family == "Gamma") d$t else round(d$t)
      f <- rw_quiet(rms::Glm(
        r ~ x + z,
        family = fam,
        data = d,
        weights = w,
        x = TRUE,
        y = TRUE
      ))
      g <- rw_quiet(stats::glm(r ~ x + z, fam, d, weights = w))
      expect_lt(rw_gap(f, rw_hc0(g, d), d), 1e-8)
    }
  }
  # Without weights too, when the working weights are not 1.
  d$r <- 1 / (4 + d$x + d$y / 5)
  f <- rms::Glm(r ~ x, family = stats::Gamma(), data = d, x = TRUE, y = TRUE)
  ref <- rw_hc0(stats::glm(r ~ x, stats::Gamma(), d), d)
  expect_lt(rw_gap(f, ref, d), 1e-8)
  raw <- rms::robcov(f, cluster = d$cl[!is.na(d$x)])$var
  expect_gt(max(abs(sqrt(diag(raw) / diag(ref)) - 1)), 0.03)
})

test_that("the table and the AME of a weighted lrm take that variance", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("marginaleffects")
  d <- rw_data()
  f <- rw_quiet(rms::lrm(b ~ x + z, d, weights = w, x = TRUE, y = TRUE))
  g <- rw_quiet(stats::glm(b ~ x + z, stats::binomial(), d, weights = w))
  V <- rw_hc0(g, d)
  out <- as.data.frame(table_regression(
    f,
    vcov = "CR0",
    cluster = ~cl,
    show_columns = c("b", "se", "ame", "ame_se"),
    output = "long"
  ))
  b <- out[out$estimate_type == "B", ]
  expect_equal(nrow(b), 3L)
  se <- unname(sqrt(diag(V))[b$term])
  expect_lt(max(abs(b$std.error / se - 1)), 1e-4)
  # The derivative of the mean predicted probability, by hand. The mean is
  # weighted.
  a <- out[out$estimate_type == "ame" & out$term == "x", ]
  expect_equal(nrow(a), 1L)
  X <- stats::model.matrix(g)
  b0 <- stats::coef(g)
  p <- stats::fitted(g)
  h <- p * (1 - p)
  w <- d$w[!is.na(d$x)] / sum(d$w[!is.na(d$x)])
  j <- colSums(w * b0[["x"]] * h * (1 - 2 * p) * X) + c(0, sum(w * h), 0)
  ref <- sqrt(drop(j %*% V %*% j))
  expect_lt(abs(a$std.error / ref - 1), 1e-3)
  # A fit already passed through robcov() has its own bread put back.
  o <- rms::ols(y ~ x + z, d, weights = w, x = TRUE, y = TRUE)
  cl <- d$cl[!is.na(d$x)]
  expect_equal(
    compute_model_vcov(rms::robcov(o, cluster = d$cl), "CR0", cl),
    compute_model_vcov(o, "CR0", cl),
    tolerance = 1e-10
  )
})

test_that("a weighted fit passed through robcov() is shown with a warning", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- rw_data()
  d <- d[!is.na(d$x), ]
  Surv <- survival::Surv
  fits <- list(
    ols = rms::ols(y ~ x, data = d, weights = w, x = TRUE, y = TRUE),
    cph = rms::cph(Surv(t, e) ~ x, data = d, weights = w, x = TRUE, y = TRUE)
  )
  # rms warns that its bootstrap ignores the weights of an lrm.
  expect_warning(
    fits$lrm <- rms::lrm(b ~ x, data = d, weights = w, x = TRUE, y = TRUE),
    "weights are ignored"
  )
  for (cls in names(fits)) {
    fit <- rms::robcov(fits[[cls]], d$cl)
    wrn <- testthat::capture_warnings(
      td <- broom::tidy(table_regression(fit))
    )
    expect_length(wrn, 1L)
    expect_match(
      wrn,
      sprintf(
        "The variance `rms::robcov()` gave this `%s` fit leaves the weights out.",
        cls
      ),
      fixed = TRUE
    )
    # The table keeps that variance; CR0 on the same fit counts the weights.
    se <- function(v) unname(sqrt(diag(as.matrix(v)))["x"])
    x_row <- which(td$term == "x" & td$estimate_type == "B")
    expect_length(x_row, 1L)
    expect_equal(td$std.error[x_row], se(fit$var), tolerance = 1e-8)
    expect_no_warning(cr0 <- as_regression_frame(fit, "CR0", cluster = d$cl))
    expect_equal(
      cr0$coefs$std_error[cr0$coefs$term == "x"],
      se(compute_model_vcov(fits[[cls]], "CR0", d$cl)),
      tolerance = 1e-8
    )
  }
})

test_that("a weighted fit passed through bootcov() is shown with a warning", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- rw_data()
  d <- d[!is.na(d$x), ]
  Surv <- survival::Surv
  # rms warns that its bootstrap ignores the weights of an lrm.
  expect_warning(
    l <- rms::lrm(b ~ x, data = d, weights = w, x = TRUE, y = TRUE),
    "weights are ignored"
  )
  fits <- list(
    ols = rms::ols(y ~ x, data = d, weights = w, x = TRUE, y = TRUE),
    cph = rms::cph(Surv(t, e) ~ x, data = d, weights = w, x = TRUE, y = TRUE),
    Glm = rms::Glm(
      round(t) ~ x,
      data = d,
      family = stats::poisson(),
      weights = w,
      x = TRUE,
      y = TRUE
    ),
    lrm = l
  )
  for (cls in names(fits)) {
    withr::with_seed(1L, bo <- rms::bootcov(fits[[cls]], d$cl, B = 10))
    wrn <- testthat::capture_warnings(td <- broom::tidy(table_regression(bo)))
    expect_length(wrn, 1L)
    expect_match(
      wrn,
      sprintf(
        "The variance `rms::bootcov()` gave this `%s` fit leaves the weights out.",
        cls
      ),
      fixed = TRUE
    )
    expect_match(wrn, "give the fit as it was before `bootcov()`", fixed = TRUE)
    x_row <- which(td$term == "x" & td$estimate_type == "B")
    expect_length(x_row, 1L)
    expect_equal(
      td$std.error[x_row],
      unname(sqrt(diag(as.matrix(bo$var)))["x"]),
      tolerance = 1e-8
    )
    # The advice of the warning.
    expect_no_warning(as_regression_frame(fits[[cls]], "CR0", cluster = d$cl))
  }
  # Without weights, nothing to say.
  o <- rms::ols(y ~ x, data = d, x = TRUE, y = TRUE)
  withr::with_seed(1L, bo <- rms::bootcov(o, d$cl, B = 10))
  expect_no_warning(as_regression_frame(bo))
})

test_that("a Glm with an estimated dispersion after robcov(): a warning", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("sandwich")
  d <- rw_data()
  for (w in list(rep(1, nrow(d)), d$w)) {
    d$w <- w
    fit <- rms::Glm(
      t ~ x,
      data = d,
      family = stats::Gamma("log"),
      weights = w,
      x = TRUE,
      y = TRUE
    )
    cl <- d$cl[!is.na(d$x)]
    rc <- rms::robcov(fit, cl)
    wrn <- testthat::capture_warnings(table_regression(rc))
    expect_length(wrn, 1L)
    expect_match(
      wrn,
      paste0(
        "The variance `rms::robcov()` gave this `Glm` fit takes two different ",
        "values for its dispersion."
      ),
      fixed = TRUE
    )
    # The advice of the warning, on the fit that carries that variance.
    g <- stats::glm(t ~ x, stats::Gamma("log"), d, weights = w)
    expect_lt(rw_gap(rc, rw_hc0(g, d), d), 1e-8)
    expect_no_warning(as_regression_frame(rc, "CR0", cluster = cl))
  }
})

test_that("robcov() without weights, and on a Poisson Glm, is not warned of", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- rw_data()
  d <- d[!is.na(d$x), ]
  o <- rms::ols(y ~ x, data = d, x = TRUE, y = TRUE)
  expect_no_warning(as_regression_frame(rms::robcov(o, d$cl)))
  # robcov() counts the weights of a Glm.
  g <- rms::Glm(
    b ~ x,
    data = d,
    family = stats::poisson(),
    weights = w,
    x = TRUE,
    y = TRUE
  )
  expect_no_warning(as_regression_frame(rms::robcov(g, d$cl)))
})
