# as_regression_frame() methods for logistf::logistf(), flic() and flac():
# Firth's penalized logistic regression, the tests the fit computed
# (profile penalized likelihood by default, Wald with `pl = FALSE`), its
# covariance matrix (that of FLIC recomputed) and its term tests.

lf_data <- function() {
  e <- new.env()
  utils::data("sex2", package = "logistf", envir = e)
  e$sex2
}

lf_coefs <- function(fit, ...) {
  fr <- as_regression_frame(fit, ...)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  rownames(b) <- b$term
  b
}

lf_note <- function(fit, ...) {
  out <- table_regression(fit, ..., output = "data.frame")
  attr(out, "note")
}

lf_title <- function(fit, ...) {
  out <- table_regression(fit, ...)
  attr(out, "title")
}

# ---- logistf: the fit's own estimates and tests ----------------------------

test_that("a Firth fit gives the estimates, p-values and profile CIs of the fit", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic + vicl + vis + dia, data = d)
  b <- lf_coefs(fit)
  nm <- names(stats::coef(fit))
  expect_identical(b$term, nm)
  expect_equal(b$estimate, unname(stats::coef(fit)), tolerance = 1e-12)
  expect_equal(b$p_value, unname(fit$prob), tolerance = 1e-12)
  expect_equal(b$ci_lower, unname(fit$ci.lower), tolerance = 1e-12)
  expect_equal(b$ci_upper, unname(fit$ci.upper), tolerance = 1e-12)
  expect_equal(b$std_error, unname(sqrt(diag(fit$var))), tolerance = 1e-12)
  # Profile tests: the chi-square on 1 df of their p-value.
  expect_true(all(b$test_type == "X2"))
  expect_equal(b$df, rep(1, length(nm)))
  expect_equal(
    b$statistic,
    stats::qchisq(unname(fit$prob), 1, lower.tail = FALSE),
    tolerance = 1e-10
  )
})

test_that("the standard errors are the Fisher information of the augmented data", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  d$w <- rep(1:3, length.out = nrow(d))
  ctl <- logistf::logistf.control(xconv = 1e-12, gconv = 1e-12)
  X <- stats::model.matrix(~ age + oc + vic + vicl + vis + dia, d)
  # The inverse of X' diag((w + h) p (1 - p)) X, h the leverages of the
  # weighted design at the estimates: the Fisher information of the data
  # with two pseudo-observations of weight h / 2 per row (Puhr et al.
  # 2017, section 2), with and without weights.
  for (w in list(rep(1, nrow(d)), d$w)) {
    d$ww <- w
    fit <- logistf::logistf(
      case ~ age + oc + vic + vicl + vis + dia,
      data = d,
      weights = ww,
      control = ctl
    )
    p <- stats::plogis(drop(X %*% stats::coef(fit)))
    v <- w * p * (1 - p)
    H <- sqrt(v) * X %*% solve(crossprod(X, X * v), t(X * sqrt(v)))
    V <- solve(crossprod(X, X * ((w + diag(H)) * p * (1 - p))))
    expect_equal(
      lf_coefs(fit)$std_error,
      unname(sqrt(diag(V))),
      tolerance = 1e-8
    )
  }
  expect_match(
    lf_note(fit),
    "Std. errors: classical (Fisher information of the augmented data)",
    fixed = TRUE
  )
  # Without the penalty, the Fisher information of the data.
  ml <- logistf::logistf(case ~ age + oc, data = d, firth = FALSE)
  expect_match(
    lf_note(ml),
    "Std. errors: classical (Fisher information).",
    fixed = TRUE
  )
})

test_that("a Wald fit (pl = FALSE) is tested by z", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(
    case ~ age + oc + vic + vicl + vis + dia,
    data = d,
    pl = FALSE
  )
  b <- lf_coefs(fit)
  expect_true(all(b$test_type == "z"))
  expect_true(all(is.infinite(b$df)))
  expect_equal(b$statistic, b$estimate / b$std_error, tolerance = 1e-12)
  expect_equal(b$p_value, unname(fit$prob), tolerance = 1e-8)
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$ci_method, "wald")
  # No profile sentence for an all-Wald fit.
  expect_no_match(lf_note(fit), "profile", fixed = TRUE)
})

test_that("the note names the profile penalized likelihood and the Wald rows", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic + vicl + vis + dia, data = d)
  expect_match(
    lf_note(fit),
    "P-values and 95% CIs: profile penalized likelihood.",
    fixed = TRUE
  )
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$ci_method, "fit_profile")
  expect_identical(fr$info$extras$logistf_inference$profile, "penalized")
})

test_that("coefficients left out of the profile (plconf) have no p or CI", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(
    case ~ age + oc + vic + vicl + vis + dia,
    data = d,
    plconf = 2
  )
  b <- lf_coefs(fit)
  out <- setdiff(b$term, c("(Intercept)", "age"))
  expect_true(all(is.na(b[out, "p_value"])))
  expect_true(all(is.na(b[out, "ci_lower"])))
  expect_true(all(is.na(b[out, "statistic"])))
  expect_false(is.na(b["age", "p_value"]))
  expect_match(lf_note(fit), "P-values and CIs not computed for", fixed = TRUE)
})

test_that("the title names the estimator", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  expect_match(
    lf_title(logistf::logistf(
      case ~ age + oc + vic + vicl + vis + dia,
      data = d
    )),
    "^Firth logistic regression"
  )
  expect_match(
    lf_title(logistf::logistf(case ~ age + oc + vic, data = d, firth = FALSE)),
    "^Logistic regression"
  )
  expect_match(
    lf_title(logistf::flic(
      case ~ age + oc + vic + vicl + vis + dia,
      data = logistf::sex2
    )),
    "intercept correction (FLIC)",
    fixed = TRUE
  )
  expect_match(
    lf_title(logistf::flac(
      case ~ age + oc + vic + vicl + vis + dia,
      data = logistf::sex2
    )),
    "added covariate (FLAC)",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    lf_title(logistf::logistf(
      case ~ age + oc + vic + vicl + vis + dia,
      data = d
    )),
    "^Régression logistique de Firth"
  )
})

test_that("a maximum-likelihood fit (firth = FALSE) names the likelihood", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic, data = d, firth = FALSE)
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$extras$logistf_inference$profile, "likelihood")
  expect_identical(fr$info$extras$partial_chi2_test, "lrt")
  expect_false(fr$info$extras$firth_predictions)
  expect_match(lf_note(fit), "profile likelihood.", fixed = TRUE)
  expect_match(
    lf_note(fit),
    "Std. errors: classical (Fisher information)",
    fixed = TRUE
  )
})

test_that("exponentiate gives odds ratios and their profile bounds", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic + vicl + vis + dia, data = d)
  lo <- as.data.frame(table_regression(
    fit,
    exponentiate = TRUE,
    output = "long"
  ))
  b <- lo[lo$estimate_type == "B" & lo$term == "dia", ]
  expect_equal(b$estimate, exp(stats::coef(fit)[["dia"]]), tolerance = 1e-10)
  expect_equal(b$conf.low, exp(fit$ci.lower[["dia"]]), tolerance = 1e-10)
  expect_equal(b$conf.high, exp(fit$ci.upper[["dia"]]), tolerance = 1e-10)
})

# ---- flic and flac -------------------------------------------------------

test_that("FLIC: the slopes are those of the Firth fit, row for row", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fit <- logistf::logistf(
    case ~ age + oc + vic + vicl + vis + dia,
    data = logistf::sex2
  )
  a <- lf_coefs(fit)
  b <- lf_coefs(logistf::flic(fit))
  s <- setdiff(a$term, "(Intercept)")
  cols <- c(
    "estimate",
    "std_error",
    "statistic",
    "p_value",
    "ci_lower",
    "ci_upper",
    "test_type"
  )
  expect_equal(b[s, cols], a[s, cols], tolerance = 1e-8, ignore_attr = TRUE)
})

test_that("FLIC: the intercept has the variance of Puhr et al. and a Wald test", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::flic(
    case ~ age + oc + vic + vicl + vis + dia,
    data = logistf::sex2
  )
  # The upper-left entry of (X' W X)^-1, W = diag(p (1 - p)) at the FLIC
  # predictions (section 2).
  X <- stats::model.matrix(~ age + oc + vic + vicl + vis + dia, d)
  p <- stats::plogis(drop(X %*% stats::coef(fit)))
  V <- solve(crossprod(X, X * (p * (1 - p))))
  i <- lf_coefs(fit)["(Intercept)", ]
  expect_equal(i$std_error, sqrt(V[1L, 1L]), tolerance = 1e-8)
  # The stored `var` of logistf 1.26.1 weights by p, not p (1 - p).
  expect_false(isTRUE(all.equal(sqrt(fit$var[1L, 1L]), sqrt(V[1L, 1L]))))
  expect_equal(
    i$p_value,
    2 * stats::pnorm(-abs(i$estimate / i$std_error)),
    tolerance = 1e-12
  )
  z <- stats::qnorm(0.975)
  expect_equal(i$ci_lower, i$estimate - z * i$std_error, tolerance = 1e-12)
  expect_equal(i$ci_upper, i$estimate + z * i$std_error, tolerance = 1e-12)
  expect_equal(i$statistic, (i$estimate / i$std_error)^2, tolerance = 1e-12)
  note <- lf_note(fit, show_columns = c("b", "se", "t", "p"))
  expect_match(note, "Wald for (Intercept)", fixed = TRUE)
  expect_match(
    note,
    "In the LR \u03C7\u00B2 column, a Wald row gives z\u00B2.",
    fixed = TRUE
  )
  expect_match(note, "for the intercept)", fixed = TRUE)
})

test_that("FLIC and FLAC: no Firth predictions, no term tests", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  for (fit in list(
    logistf::flic(
      case ~ age + oc + vic + vicl + vis + dia,
      data = logistf::sex2
    ),
    logistf::flac(
      case ~ age + oc + vic + vicl + vis + dia,
      data = logistf::sex2
    )
  )) {
    fr <- as_regression_frame(fit)
    expect_false(fr$info$extras$firth_predictions)
    expect_false(fr$info$supports$partial_effect_size)
  }
  # The `var` of a FLAC fit is the covariance of the maximum-likelihood
  # fit of its augmented data.
  fa <- logistf::flac(
    case ~ age + oc + vic + vicl + vis + dia,
    data = logistf::sex2
  )
  ad <- fa$augmented.data
  ml <- suppressWarnings(stats::glm(
    newresp ~ age + oc + vic + vicl + vis + dia + temp.pseudo,
    family = stats::binomial,
    data = ad,
    weights = ad$temp.neww,
    control = stats::glm.control(epsilon = 1e-14, maxit = 100)
  ))
  k <- seq_along(stats::coef(fa))
  expect_equal(
    lf_coefs(fa)$std_error,
    unname(sqrt(diag(stats::vcov(ml))[k])),
    tolerance = 1e-6
  )
  expect_match(
    lf_note(fa),
    "Std. errors: classical (Fisher information of the augmented data)",
    fixed = TRUE
  )
})

# ---- The AME ----------------------------------------------------------------

test_that("the AME of a Firth fit is noted as biased toward 0.5", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic + vicl + vis + dia, data = d)
  note <- lf_note(fit, show_columns = c("b", "p", "ame"))
  expect_match(note, "biased toward 0.5", fixed = TRUE)
  expect_match(note, "AME inference: Wald (delta method).", fixed = TRUE)
  note <- lf_note(
    logistf::flac(
      case ~ age + oc + vic + vicl + vis + dia,
      data = logistf::sex2
    ),
    show_columns = c("b", "p", "ame")
  )
  expect_no_match(note, "biased toward 0.5", fixed = TRUE)
})

test_that("a fit without a predictor has no AME, and says why", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  m <- logistf::logistf(case ~ 1, data = logistf::sex2)
  for (fit in list(m, logistf::flic(m))) {
    expect_warning(
      out <- table_regression(
        fit,
        show_columns = c("b", "ame"),
        output = "long"
      ),
      "not computed: the model has no predictor of its outcome.",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_false("ame" %in% out$estimate_type)
  }
})

# Data with a factor, a predictor logged in the formula, weights and
# missing values.
lf_flic_data <- function(n = 160) {
  set.seed(29)
  d <- data.frame(
    x = stats::rexp(n) + 0.2,
    z = stats::rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    w = sample(1:3, n, TRUE)
  )
  eta <- -1.6 + 0.6 * log(d$x) + 0.5 * d$z + 0.7 * (d$g == "b")
  d$y <- stats::rbinom(n, 1, stats::plogis(eta))
  d$z[c(4, 50)] <- NA
  d
}

test_that("the AME of a FLIC fit is that of a delta method by hand", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- lf_flic_data()
  used <- d[stats::complete.cases(d), ]
  rhs <- ~ g * log(x) + z
  f <- stats::update(rhs, y ~ .)
  firth <- list(
    plain = logistf::logistf(f, data = d, pl = FALSE),
    weighted = logistf::logistf(f, data = d, weights = w, pl = FALSE)
  )
  for (nm in names(firth)) {
    m <- firth[[nm]]
    fit <- logistf::flic(m)
    V <- ame_flic_V(fit, m)
    expect_equal(
      .flic_ame_vcov(fit, .logistf_vcov(fit)),
      V,
      tolerance = 1e-5,
      label = nm
    )
    # The AME of `x` stands on the row of log(x).
    sp <- ame_spicy(fit)
    sp$key <- sub("log(x)", "x", sp$key, fixed = TRUE)
    expect_ame_matches(
      sp,
      ame_oracle(
        ame_prep_rhs(rhs, used),
        ame_pf_link(stats::plogis),
        stats::coef(fit),
        V,
        used,
        c("g", "x", "z"),
        w = if (nm == "weighted") used$w
      ),
      tol = 1e-5
    )
  }
})

test_that("the AME of a one-unit or one-SD increase in a FLIC fit, by hand", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  d <- lf_flic_data()
  d <- d[stats::complete.cases(d), ]
  rhs <- ~ g * x + log(x) + z
  f <- stats::update(rhs, y ~ .)
  ones <- rep(1, nrow(d))
  for (w in list(ones, d$w)) {
    d$sw <- w
    m <- logistf::logistf(f, data = d, weights = sw, pl = FALSE)
    fit <- logistf::flic(m)
    sd_w <- function(x) {
      p <- w / sum(w)
      sqrt(sum(p * (x - sum(p * x))^2) * length(x) / (length(x) - 1))
    }
    for (type in c("unit", "sd")) {
      expect_ame_matches(
        ame_spicy(fit, ame_type = type),
        ame_oracle(
          ame_prep_rhs(rhs, d),
          ame_pf_link(stats::plogis),
          stats::coef(fit),
          ame_flic_V(fit, m),
          d,
          c("g", "x", "z"),
          w = w,
          gap = if (type == "sd") sd_w else function(x) 1
        ),
        tol = 1e-5
      )
    }
  }
})

test_that("the AME of a FLIC fit with four events and a separated predictor", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
  set.seed(4)
  d <- data.frame(x = stats::rnorm(120), s = rep(0:1, each = 60))
  # The events of the group `s = 1` alone.
  d$y <- replace(numeric(120), c(70, 85, 100, 115), 1)
  expect_identical(sum(d$y[d$s == 0]), 0)
  m <- logistf::logistf(y ~ x + s, data = d, pl = FALSE)
  fit <- logistf::flic(m)
  expect_ame_matches(
    ame_spicy(fit),
    ame_oracle(
      ame_prep_rhs(~ x + s, d),
      ame_pf_link(stats::plogis),
      stats::coef(fit),
      ame_flic_V(fit, m),
      d,
      c("x", "s")
    ),
    tol = 1e-5
  )
})

test_that("a row of zero weight is no observation of a FLIC fit", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  d$w[seq(1, nrow(d), by = 5)] <- 0
  rows <- function(d) {
    fit <- logistf::flic(
      logistf::logistf(y ~ x + z + g, d, weights = w, pl = FALSE)
    )
    as_regression_frame(fit, show_columns = c("b", "ame"))
  }
  all <- rows(d)
  used <- rows(d[d$w > 0, ])
  expect_identical(sum(all$coefs$estimate_type == "ame"), 5L)
  # Two fits, each stopped by the criterion of logistf().
  cols <- c("term", "estimate_type", "estimate", "std_error")
  expect_equal(all$coefs[cols], used$coefs[cols], tolerance = 1e-3)
  expect_identical(all$info$n_obs, used$info$n_obs)
})

test_that("the variances of the intercept of a FLIC fit, in the table and for its AME", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  m <- logistf::logistf(case ~ age + oc + vic, data = logistf::sex2)
  fit <- logistf::flic(m)
  # In the table, the one of the interval of flic(): b -/+ 1.96 times it.
  shown <- lf_coefs(fit)["(Intercept)", "std_error"]
  expect_equal(
    shown,
    unname(fit$ci.upper - stats::coef(fit))[1L] / 1.96,
    tolerance = 1e-6
  )
  # For the AME, the one the slopes of the Firth fit give.
  V <- .flic_ame_vcov(fit, .logistf_vcov(fit))
  expect_equal(V, ame_flic_V(fit, m), tolerance = 1e-6)
  expect_gt(abs(sqrt(V[1L, 1L]) / shown - 1), 0.005)
})

test_that("the AME of a FLIC fit on many rows is that of the glm", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  set.seed(30)
  n <- 4000
  d <- data.frame(x = stats::rnorm(n), g = factor(rep(c("a", "b"), n / 2)))
  d$y <- stats::rbinom(n, 1, stats::plogis(-2 + 0.7 * d$x + 0.8 * (d$g == "b")))
  fl <- ame_spicy(logistf::flic(logistf::logistf(y ~ x + g, d, pl = FALSE)))
  gl <- ame_spicy(stats::glm(y ~ x + g, stats::binomial, d))
  expect_identical(fl$key, gl$key)
  expect_gt(nrow(fl), 1L)
  # The penalty is of order 1 / n: with 700 events, under half a percent.
  expect_equal(fl$est, gl$est, tolerance = 0.01)
  expect_equal(fl$se, gl$se, tolerance = 0.01)
})

test_that("the note says where the variance of a FLIC AME comes from", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  text <- "AME of a FLIC fit: the covariance of the corrected intercept"
  sc <- c("b", "se", "ame", "ame_se")
  m <- logistf::logistf(case ~ age + oc + vic, data = logistf::sex2)
  fit <- logistf::flic(m)
  note <- lf_note(fit, show_columns = sc)
  expect_match(note, text, fixed = TRUE)
  expect_match(note, "AME inference: Wald (delta method).", fixed = TRUE)
  expect_no_match(note, "biased toward 0.5", fixed = TRUE)
  expect_no_match(lf_note(fit), text, fixed = TRUE)
  expect_no_match(lf_note(m, show_columns = sc), text, fixed = TRUE)
  expect_match(
    withr::with_options(
      list(spicy.language = "fr"),
      lf_note(fit, show_columns = sc)
    ),
    "AME d'un mod\u00E8le FLIC\u00A0: la covariance de la constante corrig\u00E9e",
    fixed = TRUE
  )
  # logistf(flic = TRUE) is the same model: same AME, same note.
  own <- logistf::logistf(
    case ~ age + oc + vic,
    data = logistf::sex2,
    flic = TRUE
  )
  note <- lf_note(own, show_columns = sc)
  expect_match(note, text, fixed = TRUE)
  expect_no_match(note, "biased toward 0.5", fixed = TRUE)
  expect_equal(ame_spicy(own), ame_spicy(fit), tolerance = 1e-6)
  # The B columns are those of a table without the AME: the matrix built
  # for the AME leaves the standard error of the intercept as it is.
  b <- as_regression_frame(fit)$coefs
  with_ame <- as_regression_frame(fit, show_columns = sc)$coefs
  expect_equal(
    with_ame[with_ame$estimate_type == "B", names(b)],
    b,
    tolerance = 1e-12,
    ignore_attr = TRUE
  )
})

test_that("the AME of flic(fit) reads the data of `fit`, or its model frame", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  m <- logistf::logistf(y ~ x + z, data = d, pl = FALSE)
  fit <- logistf::flic(m)
  ref <- ame_spicy(fit)
  expect_identical(ref$key, c("x|NA", "z|NA"))
  inline <- logistf::flic(logistf::logistf(y ~ x + z, data = d, pl = FALSE))
  expect_equal(ame_spicy(inline), ref, tolerance = 1e-10)
  # Another fit under the same name, on other data.
  other <- d[1:80, ]
  m <- logistf::logistf(y ~ x + z, data = other, pl = FALSE)
  expect_null(.flic_with_data(fit)$call$data)
  expect_warning(
    sp <- ame_spicy(fit),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  expect_equal(sp, ref, tolerance = 1e-6)
  # An object that is no logistf fit, then none.
  m <- 1
  expect_null(.flic_with_data(fit)$call$data)
  rm(m)
  expect_warning(
    sp <- ame_spicy(fit),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  expect_equal(sp, ref, tolerance = 1e-6)
})

# The fit of flic() itself: it refits where data local to a test are not seen,
# and is given the data themselves.
lf_flic <- function(formula, d) {
  do.call(logistf::flic, list(formula, data = d, pl = FALSE))
}

test_that("the data of flic(logistf(...)) are read in the call", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  # The model frame holds none of `x`, `z` and `w`.
  f <- y ~ poly(x, 2) + I(z^2) + cut(w, c(0, 1, 4)) + g
  d <- d[stats::complete.cases(d), ]
  ref <- ame_spicy(lf_flic(f, d), ame_type = "unit")
  expect_setequal(ref$key, paste0(c("x", "I(z^2)", "w", "gb", "gc"), "|NA"))
  same <- function(fit) {
    expect_no_warning(sp <- ame_spicy(fit, ame_type = "unit"))
    expect_equal(sp, ref, tolerance = 1e-8)
  }
  # A formula written outside the function that fits the model.
  same(lapply(list(f), function(ff) {
    logistf::flic(logistf::logistf(ff, data = d, pl = FALSE))
  })[[1L]])
  same(lapply(list(f), function(ff) {
    logistf::logistf(ff, d, pl = FALSE) |> logistf::flic()
  })[[1L]])
  # Data that only the function holds, the table made in it.
  local({
    dat <- d[1:20, ]
    (function(ff, dat) {
      m <- logistf::logistf(ff, data = dat, pl = FALSE)
      same(logistf::flic(m))
      same(logistf::flic(logistf::logistf(ff, data = dat, pl = FALSE)))
    })(f, d)
  })
  # update(), of the formula or of the data.
  m <- logistf::logistf(y ~ x, data = d, pl = FALSE)
  same(logistf::flic(update(m, f)))
  m <- logistf::logistf(f, data = d[1:100, ], pl = FALSE)
  same(logistf::flic(update(m, data = d)))
  # Levels moved after the fit.
  m <- logistf::logistf(f, data = d, pl = FALSE)
  fits <- list(m = m)
  fit <- logistf::flic(fits$m)
  d$g <- stats::relevel(d$g, "c")
  same(fit)
})

test_that("a flic() fit whose data are gone says so, and what to keep", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  for (f in list(y ~ poly(w, 2), y ~ I(x^2), y ~ cut(x, c(0, 1, 9)))) {
    m <- logistf::logistf(f, data = d, pl = FALSE)
    fit <- logistf::flic(m)
    rm(m)
    cnd <- expect_warning(
      out <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs,
      "its data were not found, and its model frame does not hold all",
      class = "spicy_fallback"
    )
    expect_match(
      conditionMessage(cnd),
      "Keep that fit and its data, or write `flic(logistf(..., data = d))`",
      fixed = TRUE
    )
    expect_no_match(conditionMessage(cnd), "fitted without", fixed = TRUE)
    expect_false("ame" %in% out$estimate_type)
  }
})

test_that("a table runs no call of the user again, and leaves the seed", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  runs <- 0
  fitted_by <- function(d) {
    runs <<- runs + 1
    logistf::logistf(y ~ x + z, data = d, pl = FALSE)
  }
  # flic() runs it itself.
  fit <- logistf::flic(fitted_by(d))
  made <- runs
  ref <- ame_spicy(lf_flic(y ~ x + z, d))
  cnd <- expect_warning(
    sp <- ame_spicy(fit),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  expect_match(conditionMessage(cnd), "`flic()` keeps no data", fixed = TRUE)
  expect_equal(sp, ref, tolerance = 1e-6)
  expect_equal(runs, made)
  # Beside a fit that names no data either, each with its remedy.
  bare <- with(d, logistf::logistf(y ~ x + z, pl = FALSE))
  bare$call$data <- quote(gone)
  cnd <- expect_warning(
    table_regression(list(fit, bare), show_columns = c("b", "ame")),
    "The AME for Model 1, Model 2 are computed on the model frame",
    class = "spicy_fallback"
  )
  expect_match(conditionMessage(cnd), "`flic()` keeps no data", fixed = TRUE)
  expect_match(
    conditionMessage(cnd),
    "set_modeldata(model, data)",
    fixed = TRUE
  )

  # Random data: those of the fit are not found, the seed stays.
  withr::local_seed(1)
  fit <- logistf::flic(logistf::logistf(
    y ~ x + r,
    data = transform(d, r = stats::rnorm(nrow(d))),
    pl = FALSE
  ))
  seed <- .Random.seed
  expect_warning(ame_spicy(fit), "computed on the model frame")
  expect_identical(.Random.seed, seed)
})

test_that("the unit of a predictor changes a FLIC table by its factor alone", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_flic_data()
  fit <- logistf::flic(
    logistf::logistf(y ~ x + z, data = d, weights = w, pl = FALSE)
  )
  cols <- c("estimate", "std_error")
  ref <- lf_coefs(fit)[cols]
  # The fit put in the other unit by hand: solve() finds the information
  # singular at 1e8, and stops flic() too (logistf 1.26.1).
  for (k in c(1e8, 1e-2)) {
    moved <- fit
    moved$model$x <- fit$model$x * k
    moved$coefficients[["x"]] <- fit$coefficients[["x"]] / k
    now <- lf_coefs(moved)[cols]
    now["x", ] <- now["x", ] * k
    expect_equal(now, ref, tolerance = 1e-4)
  }
})

test_that("a table reads a fit under the contrasts it was made with", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  d$o <- factor(rep(1:4, 40), ordered = TRUE)
  d$l <- d$w > 1
  f <- y ~ x * g + o + l
  tab <- function(fit, cols = c("b", "ame", "vif")) {
    as.data.frame(table_regression(
      fit,
      show_columns = cols,
      show_fit_stats = c("nobs", "pseudo_r2_tjur"),
      output = "long"
    ))
  }
  plain <- ame_spicy(lf_flic(f, d))
  std <- getOption("contrasts")
  for (coding in list(
    c("contr.sum", "contr.poly"),
    c("contr.helmert", "contr.treatment")
  )) {
    withr::with_options(list(contrasts = coding), {
      m <- logistf::logistf(f, d, pl = FALSE)
      fits <- list(
        m,
        logistf::flic(m),
        do.call(logistf::flac, list(f, data = d, pl = FALSE))
      )
      ref <- lapply(fits, tab)
      chi2 <- tab(m, c("b", "partial_chi2"))
    })
    expect_no_warning(now <- lapply(fits, tab))
    expect_equal(now, ref, tolerance = 1e-8)
    expect_equal(tab(m, c("b", "partial_chi2")), chi2, tolerance = 1e-8)
    # flic() itself run under the option of the session.
    expect_equal(tab(logistf::flic(m)), ref[[2L]], tolerance = 1e-8)
    # The coding moves the coefficients, not the predictions.
    expect_equal(ame_spicy(fits[[2L]]), plain, tolerance = 1e-3)
    expect_identical(getOption("contrasts"), std)
  }
})

test_that("contrasts that are not found are the reason of what is not computed", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  withr::local_package("MASS")
  d <- lf_flic_data()
  coding <- list(contrasts = c("contr.sdif", "contr.poly"))
  withr::with_options(coding, {
    m <- logistf::logistf(y ~ x + g, d, pl = FALSE)
    fit <- logistf::flic(m)
  })
  why <- "its factors were coded by other contrasts than those of `options("
  hint <- "Set `options(contrasts = )` as it was when the model was fitted."
  for (token in c("ame", "partial_chi2", "vif")) {
    cnd <- expect_warning(
      out <- table_regression(m, show_columns = c("b", token), output = "long"),
      why,
      fixed = TRUE
    )
    if (token != "vif") {
      expect_match(conditionMessage(cnd), hint, fixed = TRUE)
    }
    expect_false(any(is.finite(out$estimate[out$estimate_type == token])))
  }
  err <- expect_error(as_regression_frame(fit), class = "spicy_unsupported")
  expect_match(conditionMessage(err), why, fixed = TRUE)
  expect_match(conditionMessage(err), hint, fixed = TRUE)
  withr::with_options(coding, expect_no_warning(sp <- ame_spicy(fit)))
  expect_equal(sp, ame_spicy(lf_flic(y ~ x + g, d)), tolerance = 1e-3)
})

test_that("a fit with an offset refuses its AME with the reason", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  set.seed(1)
  d <- data.frame(x = rnorm(80), off = runif(80, -1, 1))
  d$y <- stats::rbinom(80, 1, stats::plogis(0.3 + d$x + d$off))
  fit <- logistf::logistf(y ~ x + offset(off), data = d)
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame")),
    "leave the offset out",
    class = "spicy_fallback"
  )
  # So does a FLIC fit, whose intercept logistf(flic = TRUE) corrects.
  fit <- logistf::logistf(y ~ x + offset(off), data = d, flic = TRUE)
  expect_warning(
    out <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs,
    "leave the offset out",
    class = "spicy_fallback"
  )
  expect_false("ame" %in% out$estimate_type)
})

# ---- partial_chi2: the penalized likelihood-ratio test of each term ---------

test_that("partial_chi2 is the penalized likelihood-ratio test of drop1()", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  d$grp <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  fit <- logistf::logistf(case ~ age + oc + grp, data = d)
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  d1 <- stats::drop1(fit)
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  for (t in c("age", "oc", "grp")) {
    r <- pc[pc$parent_var == t, ]
    expect_equal(r$estimate[1L], d1[t, "ChiSq"], tolerance = 1e-10)
    expect_equal(r$df[1L], d1[t, "df"])
    expect_equal(r$p_value[1L], d1[t, "P-value"], tolerance = 1e-10)
  }
  expect_match(
    lf_note(fit, show_columns = c("b", "partial_chi2")),
    "partial penalized likelihood-ratio chi-squared",
    fixed = TRUE
  )
})

# The chi-square of logistftest() on the columns `cols` of a fit.
lf_plr <- function(obj, cols) {
  t <- logistf::logistftest(obj, test = cols)
  -2 * unname(t$loglik[["null"]] - t$loglik[["full"]])
}

test_that("partial_chi2 with an interaction: Type II tests a term without it", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  d$grp <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  fit <- logistf::logistf(case ~ age * grp + oc, data = d)
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  got <- function(t) pc$estimate[pc$parent_var == t][1L]
  # The main effects: logistftest() on the model without the interaction.
  red <- logistf::logistf(case ~ age + grp + oc, data = d)
  a <- attr(stats::model.matrix(~ age + grp + oc, d), "assign")
  expect_equal(got("age"), lf_plr(red, which(a == 1L)), tolerance = 1e-6)
  expect_equal(got("grp"), lf_plr(red, which(a == 2L)), tolerance = 1e-6)
  # oc and the interaction: logistftest() on the model itself.
  a <- attr(stats::model.matrix(~ age * grp + oc, d), "assign")
  expect_equal(got("oc"), lf_plr(fit, which(a == 3L)), tolerance = 1e-6)
  expect_equal(
    pc$estimate[pc$term == "age:grpb"],
    lf_plr(fit, which(a == 4L)),
    tolerance = 1e-6
  )
})

test_that("partial_chi2 with an interaction: Type III on the sum-to-zero coding", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  d$grp <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  fit <- logistf::logistf(case ~ age * grp + oc, data = d)
  # The type table_regression(partial_type = "III") sets for its frames.
  .partial_state$type <- "III"
  withr::defer(.partial_state$type <- NULL)
  fr <- as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  got <- function(t) pc$estimate[pc$parent_var == t][1L]
  ds <- d
  stats::contrasts(ds$grp) <- stats::contr.sum(3)
  fs <- logistf::logistf(case ~ age * grp + oc, data = ds)
  a <- attr(stats::model.matrix(~ age * grp + oc, ds), "assign")
  expect_equal(got("age"), lf_plr(fs, which(a == 1L)), tolerance = 1e-6)
  expect_equal(got("grp"), lf_plr(fs, which(a == 2L)), tolerance = 1e-6)
  # Without interactions both types are drop1()'s test.
  add <- logistf::logistf(case ~ age + grp + oc, data = d)
  fr <- as_regression_frame(add, show_columns = c("b", "partial_chi2"))
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  expect_equal(
    pc$estimate[pc$parent_var == "grp"][1L],
    stats::drop1(add)["grp", "ChiSq"],
    tolerance = 1e-6
  )
})

test_that("partial_chi2 needs no data: a fit made in a function, with weights and offset", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  make <- function() {
    dl <- logistf::sex2
    dl$w <- rep(1:2, length.out = nrow(dl))
    dl$off <- seq(-0.2, 0.2, length.out = nrow(dl))
    logistf::logistf(
      case ~ age * oc + vic + offset(off),
      data = dl,
      weights = w
    )
  }
  fit <- make()
  fr <- expect_no_warning(
    as_regression_frame(fit, show_columns = c("b", "partial_chi2"))
  )
  pc <- fr$coefs[fr$coefs$estimate_type == "partial_chi2", ]
  dl <- logistf::sex2
  dl$w <- rep(1:2, length.out = nrow(dl))
  dl$off <- seq(-0.2, 0.2, length.out = nrow(dl))
  red <- logistf::logistf(
    case ~ age + oc + vic + offset(off),
    data = dl,
    weights = w
  )
  expect_equal(
    pc$estimate[pc$parent_var == "age"][1L],
    lf_plr(red, 2L),
    tolerance = 1e-6
  )
})

test_that("partial_chi2 is refused for FLIC and FLAC, with the reason", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  fits <- list(
    logistf::flic(case ~ age + oc + vic, data = logistf::sex2),
    logistf::flac(case ~ age + oc + vic, data = logistf::sex2)
  )
  for (fit in fits) {
    expect_error(
      table_regression(fit, show_columns = c("b", "partial_chi2")),
      "spicy computes no term-level test for it",
      class = "spicy_invalid_input",
      label = class(fit)[1L]
    )
  }
  # The classes that have it name logistf.
  expect_error(
    table_regression(fits[[2L]], show_columns = c("b", "partial_chi2")),
    "`glm`, `logistf`, `coxph`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- What the fit does not support --------------------------------------------

test_that("a level other than that of the fit, nested and refit are refused", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic + vicl + vis + dia, data = d)
  fit0 <- logistf::logistf(case ~ age + oc + vic + vicl + vis, data = d)
  expect_error(
    table_regression(fit, ci_level = 0.9),
    class = "spicy_invalid_input"
  )
  expect_no_error(table_regression(
    logistf::logistf(
      case ~ age + oc + vic + vicl + vis + dia,
      data = d,
      alpha = 0.1
    ),
    ci_level = 0.9
  ))
  expect_error(
    table_regression(list(fit0, fit), nested = TRUE),
    "not available for `logistf`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  expect_error(
    table_regression(fit, vcov = "HC1"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fit, df = 30),
    "This class takes no `df`",
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression(fit, show_fit_stats = "aic"),
    class = "spicy_invalid_input"
  )
})

test_that("rows with missing values and weights are those of the fit", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  d$vic[c(3, 7)] <- NA
  d$w <- rep(c(1, 2), length.out = nrow(d))
  fit <- logistf::logistf(
    case ~ age + oc + vic + vicl + vis + dia,
    data = d,
    weights = w
  )
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$n_obs, nrow(d) - 2L)
  expect_identical(fr$info$weights_kind, "case")
  expect_equal(
    lf_coefs(fit)$estimate,
    unname(stats::coef(fit)),
    tolerance = 1e-12
  )
})

test_that("Tjur's R-squared is given on request, on the predictions of the fit", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  for (fit in list(
    logistf::logistf(case ~ age + oc + vic, data = d),
    logistf::flic(case ~ age + oc + vic, data = logistf::sex2)
  )) {
    out <- table_regression(
      fit,
      show_fit_stats = c("nobs", "pseudo_r2_tjur"),
      output = "data.frame"
    )
    p <- fit$predict
    y <- d$case
    expect_equal(
      out$B[out$variable == "pseudo_r2_tjur"],
      mean(p[y == 1]) - mean(p[y == 0]),
      tolerance = 1e-10
    )
    # Not shown by default.
    out <- table_regression(fit, output = "data.frame")
    expect_false("pseudo_r2_tjur" %in% out$variable)
  }
})

# ---- Factor levels of flic and flac ------------------------------------------

lf_factor_data <- function() {
  set.seed(20261210)
  d <- data.frame(
    x = stats::rnorm(250),
    g = factor(sample(c("a", "b", "c"), 250, TRUE)),
    z = stats::rnorm(250)
  )
  d$y <- stats::rbinom(250, 1, stats::plogis(-1 + d$x + 0.5 * (d$g == "b")))
  d
}

# flac() evaluates its refit where only the global environment and the
# search path are seen: data local to a test are not found. The data are
# put in the global environment for the test, and removed after it.
lf_flac <- function(formula, d, env = parent.frame()) {
  assign(".lf_flac_data", d, envir = globalenv())
  # Two calls in one test defer two removals: only the first finds the data.
  withr::defer(
    rm(
      list = intersect(".lf_flac_data", ls(globalenv(), all.names = TRUE)),
      envir = globalenv()
    ),
    envir = env
  )
  eval(bquote(logistf::flac(.(formula), data = .lf_flac_data)))
}

test_that("FLIC and FLAC: a factor has its header and reference row", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_factor_data()
  m <- logistf::logistf(y ~ x + g + z, data = d)
  for (fit in list(m, logistf::flic(m), lf_flac(y ~ x + g + z, d))) {
    fr <- as_regression_frame(fit)
    ref <- fr$coefs[fr$coefs$is_ref, ]
    expect_identical(ref$parent_var, "g", label = class(fit)[1L])
    expect_identical(ref$label, "a", label = class(fit)[1L])
    lv <- fr$coefs[fr$coefs$term %in% c("gb", "gc"), ]
    expect_identical(lv$parent_var, c("g", "g"), label = class(fit)[1L])
    expect_identical(lv$label, c("b", "c"), label = class(fit)[1L])
  }
  # An interaction with the factor keeps the factor's rows.
  fr <- as_regression_frame(lf_flac(y ~ x * g + z, d))
  expect_identical(fr$coefs$label[fr$coefs$is_ref], "a")
  expect_true(all(c("x:gb", "x:gc") %in% fr$coefs$term))
})

test_that("logistf and FLIC side by side: their rows align", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_factor_data()
  m <- logistf::logistf(y ~ x + g + z, data = d)
  out <- table_regression(
    list(m, logistf::flic(m)),
    show_columns = c("b", "p"),
    output = "data.frame"
  )
  coef_rows <- out[out$.row_role != "fit_stat", ]
  expect_identical(
    coef_rows$variable,
    c("(Intercept)", "x", "g", "g", "g", "g", "z")
  )
  # Each slope on one row, equal in both models.
  s <- coef_rows$variable != "(Intercept)" & !is.na(coef_rows[["Model 1: B"]])
  expect_equal(
    coef_rows[["Model 2: B"]][s],
    coef_rows[["Model 1: B"]][s],
    tolerance = 1e-6
  )
})

test_that("the AME of a FLAC fit sits on the rows of its coefficients", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("broom")
  d <- lf_factor_data()
  fa <- lf_flac(y ~ x + g + z, d)
  tab <- table_regression(fa, show_columns = c("b", "ame"))
  out <- table_regression(
    fa,
    show_columns = c("b", "ame"),
    output = "data.frame"
  )
  for (t in c("x", "z")) {
    expect_false(is.na(out$AME[out$variable == t]), label = t)
  }
  lv <- out[out$variable == "g", ]
  expect_identical(sum(!is.na(lv$AME) & !is.na(lv$B)), 2L)
  td <- as.data.frame(broom::tidy(tab))
  expect_setequal(
    td$term[td$estimate_type == "ame"],
    c("x", "gb", "gc", "z")
  )
  expect_setequal(
    td$term[td$estimate_type == "B"],
    c("(Intercept)", "x", "gb", "gc", "z")
  )
})

# predict() codes a character variable by its values on the rows it is given,
# and a contrast puts them all at one level.
test_that("a character variable has the AME of its factor", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  text <- lf_factor_data()
  text$g <- as.character(text$g)
  text$side <- ifelse(text$z > 0.3, "up", "down")
  coded <- transform(text, g = factor(g), side = factor(side))
  ame <- function(fit) {
    long <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long"
    ))
    long[long$estimate_type == "ame", c("term", "estimate", "std.error")]
  }
  for (f in c(y ~ g, y ~ side + x)) {
    rows <- list()
    for (d in list(coded, text)) {
      m <- logistf::logistf(f, d, pl = FALSE)
      rows <- c(rows, lapply(list(m, logistf::flic(m), lf_flac(f, d)), ame))
    }
    for (k in 1:3) {
      want <- rows[[k]]
      got <- rows[[k + 3L]]
      expect_gt(sum(!is.na(want$std.error)), 0L)
      expect_identical(got$term, want$term)
      expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
      expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
    }
  }
})

test_that("the terms of a FLIC or FLAC fit are those of its formula", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- lf_flic_data()
  d$p <- exp(d$z)
  flac <- function(f) do.call(logistf::flac, list(f, data = d, pl = FALSE))
  rows <- function(fit) {
    out <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
    out <- out[out$estimate_type == "ame" & !out$is_ref, ]
    as.list(out[c("term", "parent_var", "label")])
  }
  # They place its AME as those of the logistf() fit do.
  f <- y ~ x + log(p) + g + I(w^2)
  m <- logistf::logistf(f, data = d, pl = FALSE)
  ref <- rows(m)
  expect_identical(ref$term, c("x", "log(p)", "gb", "gc", "I(w^2)"))
  expect_identical(rows(logistf::flic(m)), ref)
  expect_identical(rows(flac(f)), ref)
  # Without the data, `z` is not read back from the column of its term.
  f <- y ~ x + I(abs(z))
  m <- logistf::logistf(f, data = d, pl = FALSE)
  for (fit in list(logistf::flic(m), flac(f))) {
    fit$call$data <- quote(gone)
    expect_warning(
      ame <- rows(fit),
      "keeps `I(abs(z))`, from which `z` cannot be read back",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_length(ame$term, 0L)
  }
})

test_that("a fit without its model frame says why it has no AME", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (fitter in list(logistf::logistf, logistf::flac)) {
    fit <- fitter(case ~ age + oc, data = logistf::sex2, model = FALSE)
    expect_warning(
      out <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs,
      "which `model = FALSE` leaves out",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_false("ame" %in% out$estimate_type)
  }
})

# ---- The statistic column of the profile tests ---------------------------------

test_that("the statistic of a profile row is headed and defined as LR chi2", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fit <- logistf::logistf(case ~ age + oc + vic, data = d)
  out <- table_regression(
    fit,
    show_columns = c("b", "t", "p", "partial_chi2"),
    output = "data.frame"
  )
  lr <- "LR χ²"
  expect_true(lr %in% names(out))
  expect_true("χ²" %in% names(out))
  expect_false(anyDuplicated(names(out)) > 0L)
  note <- attr(out, "note")
  expect_match(
    note,
    paste0(lr, "\u00a0=\u00a0penalized likelihood-ratio chi-squared, 1 df"),
    fixed = TRUE
  )
  expect_match(
    note,
    "χ²\u00a0=\u00a0partial penalized likelihood-ratio chi-squared",
    fixed = TRUE
  )
  # Without the penalty, and for FLAC, the likelihood ratio.
  note <- lf_note(
    list(fit, logistf::flac(case ~ age + oc + vic, data = logistf::sex2)),
    show_columns = c("b", "t", "p")
  )
  expect_match(
    note,
    paste0(lr, " (Model 2)\u00a0=\u00a0likelihood-ratio chi-squared, 1 df"),
    fixed = TRUE
  )
  # A Wald fit keeps z, and no definition.
  wald <- logistf::logistf(case ~ age + oc, data = d, pl = FALSE)
  out <- table_regression(
    wald,
    show_columns = c("b", "t", "p"),
    output = "data.frame"
  )
  expect_true("z" %in% names(out))
  expect_no_match(attr(out, "note"), "LR", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  note <- lf_note(fit, show_columns = c("b", "t", "p"))
  expect_match(
    note,
    "χ² RV\u00a0=\u00a0khi-deux du rapport de vraisemblance pénalisée",
    fixed = TRUE
  )
})

test_that("said by model, the inference sentence opens in lower case", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  fits <- list(
    logistf::logistf(case ~ age + oc, data = d),
    logistf::logistf(case ~ age + oc, data = d, firth = FALSE)
  )
  note <- lf_note(fits, show_columns = c("b", "p"))
  expect_match(note, "Model 1: p-values and 95% CIs:", fixed = TRUE)
  expect_match(note, "Model 2: p-values and 95% CIs:", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  note <- lf_note(fits, show_columns = c("b", "p"))
  expect_match(note, "Modèle 1\u00A0: valeurs\u00A0p", fixed = TRUE)
  # One model: the sentence opens the note's sentence, capitalized.
  withr::local_options(spicy.language = "en")
  expect_match(
    lf_note(fits[[1L]], show_columns = c("b", "p")),
    "P-values and 95% CIs:",
    fixed = TRUE
  )
})

# ---- Inputs ---------------------------------------------------------------------

test_that("a tibble, a factor response and a separated fit are read", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("tibble")
  d <- lf_data()
  ref <- lf_coefs(logistf::logistf(case ~ age + oc, data = d))
  tb <- lf_coefs(logistf::logistf(case ~ age + oc, data = tibble::as_tibble(d)))
  expect_equal(tb$estimate, ref$estimate, tolerance = 1e-12)
  d$fy <- factor(ifelse(d$case == 1, "yes", "no"))
  fy <- logistf::logistf(fy ~ age + oc, data = d)
  expect_equal(lf_coefs(fy)$estimate, ref$estimate, tolerance = 1e-10)
  expect_match(lf_title(fy), ": fy", fixed = TRUE)
  # Complete separation: finite estimates and profile intervals.
  s <- data.frame(
    x = c(seq(-3, -0.1, length.out = 20), seq(0.1, 3, length.out = 20))
  )
  s$y <- as.integer(s$x > 0)
  # logistf() warns about separation and non-converged profile limits:
  # the separated data are the point.
  fs <- suppressWarnings(logistf::logistf(y ~ x, data = s))
  b <- lf_coefs(fs)
  expect_true(all(is.finite(b$estimate)))
  expect_true(all(is.finite(b$ci_upper)))
})

test_that("keep, drop and labels act on logistf, FLIC and FLAC rows", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- lf_data()
  m <- logistf::logistf(case ~ age + oc + vic, data = d)
  fits <- list(
    m,
    logistf::flic(m),
    logistf::flac(case ~ age + oc + vic, data = logistf::sex2)
  )
  out <- table_regression(
    fits,
    keep = c("age", "vic"),
    labels = c(vic = "Victim"),
    output = "data.frame"
  )
  rows <- out[out$.row_role != "fit_stat", ]
  expect_identical(rows$variable, c("(Intercept)", "age", "vic"))
  expect_identical(rows$label[rows$variable == "vic"], "Victim")
  out <- table_regression(
    m,
    drop = "oc",
    output = "data.frame"
  )
  expect_false("oc" %in% out$variable)
})

# ---- survreg beside logistf ------------------------------------------------------

test_that("a survreg pair broken by formula.tools names the cause", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("survival")
  loadNamespace("logistf")
  # The method of formula.tools, which the helpers replace for the suite,
  # put back for this test.
  ft <- get("as.character.formula", envir = asNamespace("formula.tools"))
  registerS3method("as.character", "formula", ft)
  withr::defer(.restore_formula_as_character())
  lung <- survival::lung
  s0 <- survival::survreg(survival::Surv(time, status) ~ age, data = lung)
  s1 <- survival::survreg(survival::Surv(time, status) ~ age + sex, data = lung)
  expect_error(
    table_regression(list(s0, s1), nested = TRUE),
    "Make this table in an R session where logistf is not loaded",
    class = "spicy_invalid_input"
  )
})

.lf_offset_data <- function() {
  set.seed(1)
  d <- data.frame(x = rnorm(200), off = rnorm(200), w = rep(1:2, 100))
  d$y <- rbinom(200, 1, plogis(-1 + d$x + d$off))
  d
}

# The mean predicted probability less the proportion observed, by hand.
.lf_flic_gap <- function(fit, d, off = 0, w = 1) {
  p <- plogis(coef(fit)[[1L]] + coef(fit)[["x"]] * d$x + off)
  weighted.mean(p, w * rep(1, nrow(d))) -
    weighted.mean(d$y, w * rep(1, nrow(d)))
}

test_that("logistf(flic = TRUE) is tabulated as the fit of flic()", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- .lf_offset_data()
  a <- logistf::flic(logistf::logistf(y ~ x, data = d))
  b <- logistf::logistf(y ~ x, data = d, flic = TRUE)
  fa <- as_regression_frame(a)
  fb <- as_regression_frame(b)
  num <- c("estimate", "std_error", "p_value", "ci_lower", "ci_upper")
  expect_equal(fb$coefs[num], fa$coefs[num], tolerance = 1e-6)
  expect_identical(fb$info$extras$title_prefix, fa$info$extras$title_prefix)
  expect_identical(fb$info$vcov_label, fa$info$vcov_label)
  expect_true(fb$info$supports$ame)
  # The slope keeps the standard error of the Firth fit.
  firth <- logistf::logistf(y ~ x, data = d)
  expect_equal(
    fb$coefs$std_error[fb$coefs$term == "x"],
    sqrt(diag(firth$var))[[2L]],
    tolerance = 1e-6
  )
  # Its penalized likelihood-ratio tests are those of the Firth fit.
  t2 <- function(m) {
    out <- table_regression(
      m,
      show_columns = c("b", "partial_chi2"),
      output = "long"
    )
    out$estimate[out$estimate_type == "partial_chi2"]
  }
  expect_equal(t2(b), t2(firth), tolerance = 1e-6)
})

test_that("a flic() fit that counts its offset twice is refused", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- .lf_offset_data()
  ref <- logistf::logistf(y ~ x, data = d, offset = off, flic = TRUE)
  expect_lt(abs(.lf_flic_gap(ref, d, d$off)), 1e-5)
  expect_s3_class(as_regression_frame(ref), "spicy_regression_frame")

  fit <- logistf::flic(logistf::logistf(y ~ x, data = d, offset = off))
  # Sentinel on logistf 1.26.1.
  skip_if(
    abs(.lf_flic_gap(fit, d, d$off)) < 1e-4,
    "flic() counts the offset once"
  )
  err <- expect_error(table_regression(fit), class = "spicy_unsupported")
  msg <- conditionMessage(err)
  expect_match(msg, "counts the offset twice", fixed = TRUE)
  expect_match(msg, "Fit the model with `logistf(flic = TRUE)`", fixed = TRUE)
})

test_that("a logistf(flic = TRUE) fit that leaves its weights out is refused", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- .lf_offset_data()
  ref <- logistf::flic(logistf::logistf(y ~ x, data = d, weights = w))
  expect_lt(abs(.lf_flic_gap(ref, d, w = d$w)), 1e-5)
  long <- d[rep(seq_len(nrow(d)), d$w), ]
  rep_fit <- logistf::flic(logistf::logistf(y ~ x, data = long))
  num <- c("estimate", "std_error", "p_value", "ci_lower", "ci_upper")
  expect_equal(
    as_regression_frame(ref)$coefs[num],
    as_regression_frame(rep_fit)$coefs[num],
    tolerance = 1e-6
  )

  fit <- logistf::logistf(y ~ x, data = d, weights = w, flic = TRUE)
  skip_if(
    abs(.lf_flic_gap(fit, d, w = d$w)) < 1e-4,
    "logistf(flic = TRUE) counts the weights"
  )
  err <- expect_error(table_regression(fit), class = "spicy_unsupported")
  msg <- conditionMessage(err)
  expect_match(msg, "leaves the case weights out", fixed = TRUE)
  expect_match(msg, "Use `flic()` on the `logistf()` fit", fixed = TRUE)

  both <- logistf::logistf(
    y ~ x,
    data = d,
    weights = w,
    offset = off,
    flic = TRUE
  )
  expect_error(
    table_regression(both),
    "With an offset and weights",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("a FLIC or FLAC fit without an intercept is refused with the reason", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  # logistf(flic = TRUE) fails on missing values.
  d <- lf_flic_data()
  d <- d[stats::complete.cases(d), ]
  f <- y ~ 0 + x + z + w
  fits <- list(
    FLIC = lf_flic(f, d),
    FLIC = logistf::logistf(f, d, pl = FALSE, flic = TRUE),
    FLAC = do.call(
      logistf::flac,
      list(y ~ x + z + w - 1, data = d, pl = FALSE)
    )
  )
  for (i in seq_along(fits)) {
    err <- expect_error(
      as_regression_frame(fits[[i]]),
      class = "spicy_unsupported"
    )
    msg <- conditionMessage(err)
    expect_match(
      msg,
      sprintf("A %s fit needs an intercept", names(fits)[i]),
      fixed = TRUE
    )
    expect_match(msg, "in the place of its first coefficient", fixed = TRUE)
  }
  # The Firth fit needs none.
  b <- lf_coefs(logistf::logistf(f, d, pl = FALSE))
  expect_identical(b$term, c("x", "z", "w"))
})

test_that("a FLAC fit that leaves its offset out says so", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- .lf_offset_data()
  d$z <- rev(d$off)
  flac <- function(...) {
    do.call(logistf::flac, list(y ~ x + z, data = d, pl = FALSE, ...))
  }
  fit <- flac(offset = d$off)
  bare <- flac()
  # Sentinel on logistf 1.26.1.
  skip_if(
    abs(stats::coef(fit)[["x"]] - stats::coef(bare)[["x"]]) > 0.05,
    "flac() counts the offset"
  )
  for (f in list(fit, flac(offset = d$off, model = FALSE))) {
    expect_warning(
      tab <- table_regression(f),
      "`flac()` left the offset out of the fit.",
      fixed = TRUE,
      class = "spicy_caveat"
    )
    expect_identical(attr(tab, "note"), attr(table_regression(bare), "note"))
  }
  # The AME are those of the fit shown.
  expect_warning(sp <- ame_spicy(fit), "left the offset out", fixed = TRUE)
  expect_equal(sp$est, ame_spicy(bare)$est, tolerance = 0.05)
  # With weights too, no FLIC fit counts both.
  expect_warning(
    table_regression(flac(offset = d$off, weights = d$w)),
    "Tabulate the `logistf()` fit, which counts it.",
    fixed = TRUE
  )
})

test_that("the check of the FLIC intercept names no cause it does not know", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- .lf_offset_data()
  for (fit in list(
    logistf::flic(logistf::logistf(y ~ x, data = d, weights = w)),
    logistf::logistf(y ~ x, data = d, offset = off, flic = TRUE)
  )) {
    # Another intercept than the one of FLIC.
    fit$coefficients[[1L]] <- fit$coefficients[[1L]] + 1
    fit$linear.predictors <- fit$linear.predictors + 1
    err <- expect_error(as_regression_frame(fit), class = "spicy_unsupported")
    msg <- conditionMessage(err)
    expect_match(msg, "is not the one FLIC defines", fixed = TRUE)
    expect_no_match(msg, "offset", fixed = TRUE)
    expect_no_match(msg, "weights", fixed = TRUE)
  }
})

test_that("the check of the FLIC intercept reads a factor outcome", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  d <- .lf_offset_data()
  d$y <- factor(d$y, labels = c("no", "yes"))
  fit <- logistf::flic(logistf::logistf(y ~ x, data = d))
  expect_silent(.logistf_check_flic_intercept(fit, .logistf_design(fit)))
})

test_that("the coefficients without a profile interval have their labels", {
  skip_on_cran()
  skip_if_not_installed("logistf")
  set.seed(11)
  d <- data.frame(x = rnorm(200), g = factor(rep(c("a", "b", "c", "d"), 50)))
  d$y <- rbinom(200, 1, plogis(d$x))
  said <- function(fit, ...) {
    note <- gsub("\u00a0", " ", attr(table_regression(fit, ...), "note"))
    expect_match(note, "not computed for", fixed = TRUE)
    sub("^.*not computed for (.*?)\\. .*$", "\\1", note, perl = TRUE)
  }
  fit <- logistf::logistf(y ~ x + g, data = d, plconf = 2)
  # "gb" is the name of a coefficient, the level b of `g`.
  expect_identical(said(fit), "(Intercept), gb, gc, gd")
  expect_identical(
    said(fit, labels = c(g = "Group")),
    "(Intercept), Group: b, Group: c, Group: d"
  )
  expect_identical(
    said(fit, labels = c(g = "Group", gb = "Beta")),
    "(Intercept), Group: Beta, Group: c, Group: d"
  )
  expect_identical(
    said(fit, labels = c(gb = "Beta")),
    "(Intercept), Beta, gc, gd"
  )
  # A flat table has no header that shows the label of `g`.
  expect_identical(
    said(fit, labels = c(g = "Group"), factor_layout = "flat"),
    "(Intercept), gb, gc, gd"
  )

  crossed <- logistf::logistf(y ~ x * g, data = d, plconf = 2:5)
  expect_identical(
    said(crossed, labels = c(g = "Group", x = "Dose", "x:gd" = "Slope in d")),
    "(Intercept), Dose \u00d7 Group: b, Dose \u00d7 Group: c, Slope in d"
  )
  # A ":" in a level is no interaction.
  levels(d$g) <- c("a", "b:1", "c", "d")
  fit <- logistf::logistf(y ~ x + g, data = d, plconf = 2)
  expect_identical(
    said(fit, labels = c(g = "Group")),
    "(Intercept), Group: b:1, Group: c, Group: d"
  )
})

test_that("a level a panel model drops has the label of its factor", {
  skip_on_cran()
  skip_if_not_installed("plm")
  set.seed(12)
  d <- data.frame(id = rep(1:30, each = 5), t = rep(1:5, 30), x = rnorm(150))
  d$k <- factor(c("p", "q")[1 + d$id %% 2])
  d$inv <- d$id %% 7
  d$y <- d$x + rnorm(150)
  fit <- plm::plm(y ~ x + k + inv, d, index = c("id", "t"), model = "within")
  labs <- c(k = "Kind", inv = "Rank", id = "Person")
  expect_warning(
    tab <- table_regression(fit, labels = labs),
    "no variation within"
  )
  note <- gsub("\u00a0", " ", attr(tab, "note"))
  expect_match(note, "Kind: q, Rank", fixed = TRUE)
  expect_match(note, "Person", fixed = TRUE)
  expect_no_match(note, "kq", fixed = TRUE)
})
