# betareg() on a response that takes the value 0 or 1: an extended-support
# beta regression (`dist = "xbetax"`), whose exceedance nu is estimated or
# fixed in the call; `dist = "xbeta"` needs it fixed. The components are named
# mu, phi and nu, where those of a beta fit are named mean and precision. The
# oracles are computed from the definition of the law (Kosmidis & Zeileis
# 2026, doi:10.1093/jrsssc/qlaf039, eq. 7 to 10).

xs_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  # betareg() needs both when it estimates nu.
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("statmod")
}

xs_data <- function() {
  set.seed(1)
  n <- 90L
  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n),
    k = factor(rep(c("a", "b", "c"), length.out = n)),
    g = rep(1:15, 6),
    w = rep(c(1, 2, 3), length.out = n),
    o = rep(c(-0.2, 0, 0.3), each = n / 3)
  )
  # A beta variable on (-0.2, 1.2), censored at 0 and 1.
  mu <- plogis(-0.9 + 0.5 * d$x + 0.5 * (d$k == "c"))
  phi <- exp(0.8 + 0.6 * d$z)
  latent <- 1.4 * rbeta(n, mu * phi, (1 - mu) * phi) - 0.2
  d$y <- pmin(pmax(latent, 0), 1)
  d
}

# The fits of this file, each built once: nu estimated or given, the
# precision constant or modeled.
xs_cache <- new.env(parent = emptyenv())
xs_fit <- function(id) {
  if (is.null(xs_cache[[id]])) {
    d <- xs_data()
    given <- function(...) {
      betareg::betareg(..., data = d, dist = "xbeta", nu = 0.1)
    }
    xs_cache[[id]] <- switch(
      id,
      estimated = betareg::betareg(y ~ x + k, data = d, quad = 5),
      estimated_precision = betareg::betareg(y ~ x | z, data = d, quad = 5),
      given = given(y ~ x + k),
      given_small = given(y ~ x),
      given_precision = betareg::betareg(
        y ~ x * k + offset(o) | x + z,
        data = d,
        weights = w,
        dist = "xbeta",
        nu = 0.1
      )
    )
  }
  xs_cache[[id]]
}

# The rows of a table as a data frame.
xs_long <- function(...) {
  as.data.frame(table_regression(..., output = "long"))
}

# The table reads the variance of the likelihood itself (.fit_as_omit()):
# betareg takes that of optim(), by finite differences.
xs_summary <- function(fit, part) {
  summary(.fit_as_omit(fit), type = "response")$coefficients[[part]]
}

# The log-density of each row, as a function of the parameters.
xs_loglik <- function(fit, d, w = rep(1, nrow(d))) {
  function(b) {
    law <- xbeta_law(fit, b, d)
    w *
      if (fit$dist == "xbeta") {
        betareg::dxbeta(d$y, law$mu, law$phi, law$nu, log = TRUE)
      } else {
        betareg::dxbetax(
          d$y,
          law$mu,
          law$phi,
          law$nu,
          log = TRUE,
          quad = fit$control$quad
        )
      }
  }
}

# D M D: M is the cross-product of the scores summed by cluster, each score
# the numerical derivative of the log-density of its row in the parameters.
xs_sandwich <- function(fit, d, cluster, w = rep(1, nrow(d))) {
  D <- stats::vcov(fit, phi = TRUE)
  loglik <- xs_loglik(fit, d, w)
  u <- numDeriv::jacobian(loglik, unlist(fit$coefficients, use.names = FALSE))
  V <- D %*% crossprod(rowsum(u, cluster)) %*% D
  dimnames(V) <- dimnames(D)
  V
}


# ---- The rows --------------------------------------------------------------

test_that("the table has the coefficients of an extended-support fit", {
  xs_skip()
  # Refused until 0.14.1: "Every row the model could contribute has been
  # switched off", when no argument was set.
  fit <- xs_fit("estimated")
  expect_named(fit$coefficients, c("mu", "phi", "nu"))
  tab <- table_regression(fit)
  x <- xs_long(fit)
  x <- x[x$estimate_type %in% "B" & !x$is_reference, ]
  s <- xs_summary(fit, "mu")
  expect_identical(x$term, rownames(s))
  expect_equal(x$estimate, unname(s[, "Estimate"]))
  expect_equal(x$std.error, unname(s[, "Std. Error"]))
  expect_equal(x$statistic, unname(s[, "z value"]))
  expect_equal(x$p.value, unname(s[, "Pr(>|z|)"]))
  # The factor has its reference row.
  ref <- xs_long(fit)
  expect_identical(ref$factor_level[ref$is_reference], "a")

  # The precision and the exceedance are fit statistics, after n.
  shown <- as.data.frame(tab)
  stats <- shown[shown$.row_role == "fit_stat", ]
  expect_identical(stats$variable, c("nobs", "phi", "nu", "aic"))
  expect_equal(
    stats$B,
    c(90, unname(fit$coefficients$phi), fit$nu, stats::AIC(fit))
  )
  gl <- broom::glance(tab)
  expect_equal(gl$phi, unname(fit$coefficients$phi))
  expect_equal(gl$nu, exp(unname(fit$coefficients$nu)))
  expect_equal(gl$AIC, stats::AIC(fit))
  expect_equal(gl$BIC, stats::BIC(fit))
  expect_equal(gl$logLik, as.numeric(stats::logLik(fit)))
})

test_that("the model of its precision is a Precision block", {
  xs_skip()
  fit <- xs_fit("estimated_precision")
  x <- broom::tidy(table_regression(fit))
  s <- xs_summary(fit, "phi")
  at <- startsWith(x$term, "Precision::")
  expect_identical(x$term[at], paste0("Precision::", c("(Intercept)", "z")))
  expect_equal(x$estimate[at], unname(s[, "Estimate"]))
  expect_equal(x$std.error[at], unname(s[, "Std. Error"]))
  # No phi: it is no longer one number. nu still is.
  gl <- broom::glance(table_regression(fit))
  expect_true(is.na(gl$phi))
  expect_equal(gl$nu, fit$nu)
  expect_match(
    attr(table_regression(fit), "note"),
    "Precision component: log scale.",
    fixed = TRUE
  )

  # Interactions, an offset and weights in both parts: the rows of coef().
  fit <- xs_fit("given_precision")
  x <- broom::tidy(table_regression(fit))
  expect_equal(x$estimate, unname(stats::coef(fit)))
  V <- stats::vcov(.fit_as_omit(fit))
  expect_equal(x$std.error, unname(sqrt(diag(V))))
  expect_match(attr(table_regression(fit), "note"), "Offset: o", fixed = TRUE)
})

test_that("the variance is that of the likelihood written by hand", {
  xs_skip()
  d <- xs_data()
  se <- function(V) sqrt(diag(V))
  for (id in c("given_precision", "estimated_precision", "estimated")) {
    fit <- xs_fit(id)
    own <- .fit_as_omit(fit)$vcov
    expect_identical(dimnames(own), dimnames(fit$vcov))
    loglik <- xs_loglik(fit, d, fit$weights %||% rep(1, nrow(d)))
    H <- numDeriv::hessian(
      function(b) sum(loglik(b)),
      unlist(fit$coefficients, use.names = FALSE)
    )
    expect_equal(unname(se(own)), se(solve(-H)), tolerance = 1e-3)
    # The predictors have a standard deviation of 1: betareg is right too.
    expect_equal(se(own), se(fit$vcov), tolerance = 1e-3)
  }
})

test_that("printing the table leaves the random generator of the session", {
  xs_skip()
  # The residuals summary() draws for such a fit are randomized.
  fit <- xs_fit("given")
  set.seed(1)
  before <- .Random.seed
  table_regression(fit)
  expect_identical(.Random.seed, before)
})


# ---- Title and note --------------------------------------------------------

test_that("the title and the note name the model and what its coefficients are", {
  xs_skip()
  tab <- table_regression(xs_fit("estimated"))
  expect_identical(attr(tab, "title"), "Extended-support beta regression: y")
  expect_match(
    attr(tab, "note"),
    paste(
      "Extended-support beta regression. The coefficients act on the location",
      "parameter of the latent (uncensored) outcome."
    ),
    fixed = TRUE
  )
  expect_no_match(attr(tab, "note"), "fixed at")
  # A nu fixed in the call is not an estimate: a sentence, and no row.
  tab <- table_regression(xs_fit("given"))
  expect_match(
    attr(tab, "note"),
    "Exceedance parameter \u03BD fixed at 0.1.",
    fixed = TRUE
  )
  expect_false("nu" %in% as.data.frame(tab)$variable)
  expect_true(is.na(broom::glance(tab)$nu))

  withr::local_options(spicy.language = "fr")
  tab <- table_regression(xs_fit("given"))
  expect_identical(
    attr(tab, "title"),
    "R\u00E9gression b\u00EAta \u00E0 support \u00E9tendu\u00A0: y"
  )
  expect_match(
    attr(tab, "note"),
    paste(
      "Les coefficients portent sur le param\u00E8tre de position de la",
      "variable latente (non censur\u00E9e). Param\u00E8tre de",
      "d\u00E9passement \u03BD fix\u00E9 \u00E0 0,1."
    ),
    fixed = TRUE
  )
  shown <- as.data.frame(table_regression(xs_fit("estimated")))
  expect_true("\u03BD (d\u00E9passement)" %in% shown$label)
})

test_that("nu is written in the glyphs of a PDF", {
  skip_on_cran()
  label <- spicy_str("fitstat_nu")
  expect_identical(
    .spicy_latex_unicode(label),
    "\\ensuremath{\\nu} (exceedance)"
  )
  expect_identical(.ascii_latex_text(label), "nu (exceedance)")
})

test_that("beside a beta regression, the note says which model is which", {
  xs_skip()
  d <- xs_data()
  d$y <- pmin(pmax(d$y, 0.03), 0.97)
  beta <- betareg::betareg(y ~ x, data = d)
  tab <- table_regression(
    list(Beta = beta, Extended = xs_fit("given_small")),
    show_fit_stats = c("nobs", "phi", "pseudo_r2_ferrari")
  )
  note <- attr(tab, "note")
  expect_match(
    note,
    "Beta: beta regression; Extended: extended-support beta regression.",
    fixed = TRUE
  )
  expect_match(note, "Extended: the coefficients act on", ignore.case = TRUE)
  # The pseudo-R2 is that of the first model; the second has none.
  shown <- as.data.frame(tab)
  r2 <- shown[shown$variable %in% "pseudo_r2_ferrari", ]
  expect_equal(r2[["Beta: B"]], beta$pseudo.r.squared)
  expect_true(is.na(r2[["Extended: B"]]))
})

test_that("exponentiated coefficients are not called odds ratios", {
  xs_skip()
  # mu / (1 - mu) is the odds of a location of the latent variable.
  tab <- table_regression(xs_fit("given"), exponentiate = TRUE)
  expect_true("exp(B)" %in% names(as.data.frame(tab)))
  expect_match(attr(tab, "note"), "displayed as exp(B)", fixed = TRUE)
  expect_no_match(attr(tab, "note"), "odds")
  d <- xs_data()
  cloglog <- betareg::betareg(
    y ~ x,
    data = d,
    dist = "xbeta",
    nu = 0.1,
    link = "cloglog"
  )
  expect_error(
    table_regression(cloglog, exponentiate = TRUE),
    "Under an extended-support beta model the cloglog coefficient",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_match(
    attr(table_regression(cloglog), "title"),
    "^Complementary log-log extended-support beta regression"
  )
})


# ---- AME -------------------------------------------------------------------

test_that("the AME are those of the expected outcome", {
  xs_skip()
  skip_if_not_installed("marginaleffects")
  d <- xs_data()
  vars <- list(
    given = c("x", "k"),
    estimated = c("x", "k"),
    # z is in the precision alone, and the expected outcome depends on it.
    estimated_precision = c("x", "z")
  )
  for (id in names(vars)) {
    fit <- xs_fit(id)
    expect_ame_matches(
      ame_spicy(fit),
      ame_xbeta_oracle(fit, d, vars[[id]]),
      tol = 1e-3
    )
  }
  # Interactions, an offset, and the weights of the fit in the average.
  fit <- xs_fit("given_precision")
  expect_ame_matches(
    ame_spicy(fit),
    ame_xbeta_oracle(fit, d, c("x", "k", "z"), w = d$w),
    tol = 1e-3
  )
})

test_that("the standard errors of the AME count the uncertainty of nu", {
  xs_skip()
  skip_if_not_installed("marginaleffects")
  # marginaleffects moves log(nu) in the coefficients of the fit, and
  # predict() reads nu elsewhere: its standard errors leave nu out.
  fit <- xs_fit("estimated_precision")
  V <- stats::vcov(fit, phi = TRUE)
  V["Log(nu)", ] <- V[, "Log(nu)"] <- 0
  without <- ame_xbeta_oracle(fit, xs_data(), c("x", "z"), V)
  ame <- ame_spicy(fit)
  gap <- ame$se[match(without$key, ame$key)] / without$se - 1
  expect_gt(max(abs(gap)), 0.1)
})

test_that("the AME take the cluster-robust variance", {
  xs_skip()
  skip_if_not_installed("marginaleffects")
  d <- xs_data()
  fit <- xs_fit("estimated")
  expect_ame_matches(
    ame_spicy(fit, vcov = "CR1", cluster = d$g),
    ame_xbeta_oracle(fit, d, c("x", "k"), xs_sandwich(fit, d, d$g) * 15 / 14),
    tol = 1e-3
  )
})


# ---- Cluster-robust variance -----------------------------------------------

test_that("CR0 and CR1 are the sandwich of the scores by cluster", {
  xs_skip()
  # sandwich::estfun() stops for these fits: "not yet implemented".
  d <- xs_data()
  for (id in c("given_precision", "estimated")) {
    fit <- xs_fit(id)
    w <- fit$weights %||% rep(1, nrow(d))
    u <- .betareg_estfun(fit)
    expect_identical(colnames(u), names(stats::coef(fit)))
    # The scores add up to zero at the estimates.
    expect_lt(max(abs(colSums(u))), 1e-3)
    V <- xs_sandwich(fit, d, d$g, w)
    expect_gt(max(abs(sqrt(diag(V) / diag(stats::vcov(fit))) - 1)), 0.05)
    x <- broom::tidy(table_regression(fit, vcov = "CR0", cluster = d$g))
    n <- nrow(x)
    expect_gt(n, 0L)
    expect_equal(
      x$std.error,
      unname(sqrt(diag(V)))[seq_len(n)],
      tolerance = 1e-3
    )
    x1 <- broom::tidy(table_regression(fit, vcov = "CR1", cluster = d$g))
    expect_equal(x1$std.error, x$std.error * sqrt(15 / 14))
  }
})

test_that("the same scores are those of sandwich for a beta regression", {
  xs_skip()
  # A nu of 0 is the beta regression, for which sandwich::estfun() exists.
  d <- xs_data()
  d$y <- pmin(pmax(d$y, 0.03), 0.97)
  beta <- betareg::betareg(y ~ x + offset(o) | z, data = d, weights = w)
  as_extended <- beta
  as_extended$dist <- "xbeta"
  as_extended$nu <- 0
  expect_equal(
    .betareg_estfun(as_extended),
    sandwich::estfun(beta),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_equal(
    .weighted_cluster_vcov(as_extended, d$g, "CR1"),
    sandwich::vcovCL(beta, d$g, type = "HC0", cadjust = TRUE),
    tolerance = 1e-6
  )
})

test_that("the rows of zero weight are left out of the cluster variance", {
  xs_skip()
  d <- xs_data()
  d$w[c(4, 9, 33)] <- 0
  fit <- function(d) {
    betareg::betareg(y ~ x, data = d, weights = w, dist = "xbeta", nu = 0.1)
  }
  kept <- d[d$w > 0, ]
  expect_equal(
    compute_model_vcov(fit(d), type = "CR1", cluster = d$g),
    compute_model_vcov(fit(kept), type = "CR1", cluster = kept$g),
    tolerance = 1e-3
  )
})

test_that("the rows with a missing value are left out", {
  xs_skip()
  skip_if_not_installed("marginaleffects")
  d <- xs_data()
  d$x[c(3, 40)] <- NA
  d$z[7] <- NA
  rows <- function(d) {
    fit <- betareg::betareg(
      y ~ x + z,
      data = d,
      dist = "xbeta",
      nu = 0.1,
      na.action = stats::na.exclude
    )
    x <- xs_long(
      fit,
      vcov = "CR1",
      cluster = d$g,
      show_columns = c("b", "ame")
    )
    x[c("term", "estimate_type", "estimate", "std.error", "nobs")]
  }
  want <- rows(d[stats::complete.cases(d), ])
  expect_identical(sum(want$estimate_type == "ame"), 2L)
  expect_equal(rows(d), want, tolerance = 1e-6)
})

test_that("the variances without a definition for the class are refused", {
  xs_skip()
  d <- xs_data()
  for (v in c("HC0", "HC3", "CR2")) {
    expect_error(
      table_regression(xs_fit("given"), vcov = v, cluster = d$g),
      class = "spicy_unsupported_vcov"
    )
  }
})


# ---- Nested models, collinearity -------------------------------------------

test_that("a nested pair is tested by the likelihood ratio, or by Wald", {
  xs_skip()
  small <- xs_fit("given_small")
  full <- xs_fit("given")
  tab <- as.data.frame(table_regression(list(small, full), nested = TRUE))
  lr <- 2 * as.numeric(stats::logLik(full) - stats::logLik(small))
  change <- function(tab, token) tab[tab$variable %in% token, "Model 2: B"]
  expect_equal(change(tab, "lrt_change"), lr)
  expect_equal(
    change(tab, "p_change"),
    stats::pchisq(lr, 2, lower.tail = FALSE)
  )
  # Under CR1, the coefficients added are tested on the matrix by hand.
  d <- xs_data()
  tab <- as.data.frame(table_regression(
    list(small, full),
    nested = TRUE,
    vcov = "CR1",
    cluster = d$g
  ))
  V <- (xs_sandwich(full, d, d$g) * 15 / 14)[3:4, 3:4]
  b <- stats::coef(full)[3:4]
  wald <- drop(b %*% solve(V, b))
  expect_equal(change(tab, "wald_chi2_change"), wald, tolerance = 1e-2)
})


# ---- Fit statistics that do not exist --------------------------------------

test_that("nu and the pseudo-R2 are refused with their reason", {
  xs_skip()
  expect_error(
    table_regression(xs_fit("given"), show_fit_stats = "nu"),
    "A nu fixed in the call (`nu =`) is not an estimate and has no row",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  err <- expect_error(
    table_regression(xs_fit("given"), show_fit_stats = "pseudo_r2_ferrari"),
    "not defined for an extended-support beta regression",
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "a response of 0 or 1 to infinity")
  expect_error(
    table_regression(stats::lm(mpg ~ wt, mtcars), show_fit_stats = "nu"),
    "defined only for extended-support beta regressions",
    class = "spicy_invalid_input"
  )
})


# ---- A fit whose coefficients are not found --------------------------------

test_that("a fit whose coefficients are not found is not said to be switched off", {
  xs_skip()
  skip_if_not_installed("marginaleffects")
  fit <- xs_fit("given_small")
  local_mocked_bindings(.betareg_part = function(...) NULL)
  # Until 0.14.1, a table with an AME showed them beside empty coefficients.
  for (columns in list("b", c("b", "ame"))) {
    err <- expect_error(
      table_regression(fit, show_columns = columns),
      class = "spicy_empty_table"
    )
    msg <- conditionMessage(err)
    expect_match(msg, "Model 1 has no rows to show.", fixed = TRUE)
    expect_match(msg, "No coefficient was found in the fit.", fixed = TRUE)
    expect_no_match(msg, "switched off", fixed = TRUE)
  }
})
