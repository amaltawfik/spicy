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
  # "AS_mixed", for a family whose dispersion is fixed, is "AS_mean".
  titles <- c(
    AS_mean = "Logistic regression (mean bias reduction)",
    AS_median = "Logistic regression (median bias reduction)",
    AS_mixed = "Logistic regression (mean bias reduction)",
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
    "Poisson regression (mean bias reduction)",
    fixed = TRUE
  )
  expect_false("aic" %in% out$variable)
})

test_that("AS_mixed is AS_mean for a fixed dispersion, and named so", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  for (fm in list(
    list(f = y ~ x + g, family = binomial),
    list(f = cnt ~ x + g, family = poisson)
  )) {
    a <- br_fit(d, "AS_mixed", fm$f, fm$family)
    b <- br_fit(d, "AS_mean", fm$f, fm$family)
    expect_equal(stats::coef(a), stats::coef(b), tolerance = 1e-12)
    expect_equal(stats::vcov(a), stats::vcov(b), tolerance = 1e-12)
    expect_match(
      attr(br_title_of(a), "title"),
      "(mean bias reduction)",
      fixed = TRUE
    )
  }
  # With an estimated dispersion, whose median bias AS_mixed reduces,
  # "mixed" stays.
  d$yg <- 1 + d$x + stats::rnorm(nrow(d))
  expect_match(
    attr(br_title_of(br_fit(d, "AS_mixed", yg ~ x, gaussian)), "title"),
    "Linear regression (mixed bias reduction)",
    fixed = TRUE
  )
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

# ---- Other families, weights, the refit ---------------------------------------

br_data_cont <- function() {
  set.seed(20261211)
  d <- data.frame(
    x = stats::rnorm(120, 5, 2),
    z = stats::runif(120, 0, 10),
    g = factor(sample(c("a", "b", "c"), 120, TRUE)),
    w = stats::runif(120, 0.5, 2)
  )
  d$yg <- 2 + 0.5 * d$x - 0.2 * d$z + stats::rnorm(120)
  d$yG <- stats::rgamma(120, shape = 3, rate = 3 / exp(0.2 + 0.05 * d$x))
  d$yb <- stats::rbinom(120, 1, stats::plogis(-1 + 0.3 * d$x - 0.1 * d$z))
  d
}

test_that("Gaussian and Gamma fits, weighted or not, are those of summary()", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data_cont()
  fits <- list(
    gaussian = glm(
      yg ~ x + z + g,
      gaussian,
      d,
      method = brglm2::brglmFit
    ),
    gamma = glm(
      yG ~ x + z,
      stats::Gamma("log"),
      d,
      method = brglm2::brglmFit,
      type = "AS_median"
    ),
    weighted = glm(
      yg ~ x + z,
      gaussian,
      d,
      weights = w,
      method = brglm2::brglmFit,
      type = "AS_mean"
    )
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    fr <- as_regression_frame(fit)
    b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
    sm <- stats::coef(summary(fit))
    expect_equal(b$estimate, unname(sm[, 1L]), tolerance = 1e-10, label = nm)
    expect_equal(b$std_error, unname(sm[, 2L]), tolerance = 1e-10, label = nm)
    expect_equal(b$p_value, unname(sm[, 4L]), tolerance = 1e-10, label = nm)
    # z for every family.
    expect_true(all(b$test_type == "z"), label = nm)
    expect_false(any(
      br_table(fit)$.row_role == "fit_stat" &
        br_table(fit)$variable != "nobs"
    ))
  }
  expect_identical(
    as_regression_frame(fits$weighted)$info$weights_kind,
    "case"
  )
})

test_that("standardized = \"refit\" refits with the estimator of the fit", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data_cont()
  ds <- d
  ds$x <- as.numeric(scale(d$x))
  ds$z <- as.numeric(scale(d$z))
  # The outcome of the Gaussian case, which has the identity link.
  ds$yg <- as.numeric(scale(d$yg))
  cases <- list(
    list(f = yb ~ x + z + g, family = stats::binomial(), type = "AS_mean"),
    list(f = yg ~ x + z + g, family = stats::gaussian(), type = "AS_mixed"),
    list(f = yG ~ x + z, family = stats::Gamma("log"), type = "AS_median")
  )
  for (cs in cases) {
    fit <- glm(cs$f, cs$family, d, method = brglm2::brglmFit, type = cs$type)
    hand <- glm(cs$f, cs$family, ds, method = brglm2::brglmFit, type = cs$type)
    lo <- as.data.frame(suppressWarnings(table_regression(
      fit,
      standardized = "refit",
      output = "long"
    )))
    lo <- lo[lo$estimate_type != "B" & lo$term %in% c("x", "z"), ]
    expect_equal(
      lo$estimate,
      unname(stats::coef(hand)[lo$term]),
      tolerance = 1e-8,
      label = cs$type
    )
    expect_equal(
      lo$std.error,
      unname(sqrt(diag(stats::vcov(hand)))[lo$term]),
      tolerance = 1e-8,
      label = cs$type
    )
  }
})

test_that("partial_f, r2_deviance and the variance partials name the estimator", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data_cont()
  fg <- glm(yg ~ x + g, gaussian, d, method = brglm2::brglmFit)
  expect_error(
    table_regression(fg, show_columns = c("b", "partial_f")),
    "not defined for a bias-reduced `brglmFit` fit",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fg, show_columns = c("b", "partial_f")),
    "the Wald test of the term",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fg, show_fit_stats = "r2_deviance"),
    "has no value for a bias-reduced `brglmFit` fit",
    class = "spicy_invalid_input"
  )
  fb <- glm(yb ~ x + g, binomial, d, method = brglm2::brglmFit)
  for (tk in c("partial_f2", "partial_eta2")) {
    expect_error(
      table_regression(fb, show_columns = c("b", tk)),
      "partial Wald chi-square",
      class = "spicy_invalid_input",
      label = tk
    )
  }
})

test_that("partial_chi2 under type = \"ML\" is the likelihood-ratio test of the glm", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data()
  tests <- function(fit, type = "II") {
    co <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "partial_chi2"),
      partial_type = type,
      output = "long"
    ))
    co <- co[co$estimate_type == "partial_chi2", ]
    expect_gt(nrow(co), 0L)
    co[c("term", "estimate", "df", "p.value")]
  }
  forms <- list(II = y ~ x * g, III = y ~ x + g)
  for (type in names(forms)) {
    fit <- br_fit(d, "ML", forms[[type]])
    ref <- glm(forms[[type]], family = binomial, data = d)
    expect_equal(tests(fit, type), tests(ref, type), tolerance = 1e-6)
  }
  # The Poisson fit against the two nested models.
  fit <- br_fit(d, "ML", cnt ~ x + g, poisson)
  lr <- stats::anova(
    glm(cnt ~ x, poisson, d),
    glm(cnt ~ x + g, poisson, d),
    test = "LRT"
  )
  out <- tests(fit)
  expect_equal(
    out$estimate[out$term == "gb"],
    lr$Deviance[2L],
    tolerance = 1e-6
  )
})

test_that("the exponentiate cell of the registry names every ratio of a glm", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  reg <- table_regression_models()
  d <- br_data()
  ratios <- function(fit) {
    header <- as_regression_frame(fit, exponentiate = TRUE)$info$extras
    header$exp_header
  }
  for (link in c("logit", "cloglog")) {
    ref <- glm(y ~ x, family = binomial(link), data = d)
    fit <- br_fit(d, formula = y ~ x, family = binomial(link))
    expect_identical(ratios(fit), if (link == "logit") "OR" else "HR")
    expect_identical(ratios(fit), ratios(ref))
    for (cl in c("glm", "brglmFit")) {
      expect_match(reg$exponentiate[reg$class == cl], ratios(fit), fixed = TRUE)
    }
  }
})

test_that("type = \"ML\" has the F tests of the glm when the dispersion is estimated", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- br_data_cont()
  rows <- c("f_change", "p_change")
  cases <- list(
    list(f = yg ~ x, g = yg ~ x + z + g, family = stats::gaussian()),
    list(f = yG ~ x, g = yG ~ x + z + g, family = stats::Gamma("log"))
  )
  for (cs in cases) {
    lab <- cs$family$family
    fits <- lapply(cs[1:2], br_fit, d = d, type = "ML", family = cs$family)
    refs <- lapply(cs[1:2], stats::glm, data = d, family = cs$family)
    av <- stats::anova(refs[[1L]], refs[[2L]], test = "F")
    cmp <- compute_nested_comparisons(fits)
    expect_equal(cmp$f_change, av$F[2L], tolerance = 1e-6, label = lab)
    expect_equal(cmp$p_change, av[["Pr(>F)"]][2L], tolerance = 1e-6)
    expect_equal(c(cmp$change_df1, cmp$change_df2), c(3, 115))
    # The F change is the row the table gives by default.
    out <- br_table(unname(fits), nested = TRUE)
    expect_true(all(rows %in% out$variable), label = lab)
    expect_false("lrt_change" %in% out$variable, label = lab)
    part <- lapply(list(fits[[2L]], refs[[2L]]), function(fit) {
      co <- as.data.frame(suppressWarnings(table_regression(
        fit,
        show_columns = c("b", "partial_f"),
        output = "long"
      )))
      co <- co[co$estimate_type == "partial_f", ]
      expect_gt(nrow(co), 0L)
      co[c("term", "estimate", "df", "p.value")]
    })
    expect_equal(part[[1L]], part[[2L]], tolerance = 1e-6, label = lab)
  }
  # The chi-square of the lm twin, for a gaussian pair alone.
  g <- lapply(
    list(yg ~ x, yg ~ x + z),
    br_fit,
    d = d,
    type = "ML",
    family = gaussian
  )
  lr <- 2 * diff(vapply(g, function(m) as.numeric(stats::logLik(m)), 0))
  expect_equal(compute_nested_comparisons(g)$lrt_change, lr, tolerance = 1e-8)
})
