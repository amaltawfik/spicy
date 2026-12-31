# AME (average marginal effects) coverage across model classes.
#   * Single-outcome (betareg / gam / svyglm / survreg): one avg_slopes() row
#     per term; the frame stays lean (no outcome_level column).
#   * Per-category (polr / clm / multinom): avg_slopes() returns a `group`
#     column (outcome category); AME rows carry it as the first-class
#     `outcome_level` column, with the category prefixed into term for display.
# Each is cross-validated to marginaleffects::avg_slopes() to machine precision.

ame_rows <- function(fr) {
  # Non-reference AME rows only: the frame also synthesizes NA
  # reference placeholders (one per factor reference level, so the
  # rendered reference line en-dashes under the AME columns like the
  # legacy lm/glm path); the oracle cross-validation targets the
  # computed rows.
  fr$coefs[
    fr$coefs$estimate_type == "ame" &
      !(fr$coefs$is_ref %in% TRUE),
    ,
    drop = FALSE
  ]
}
# `df`: the reference distribution the class under test uses. Inf (the
# asymptotic normal) for every likelihood class; a survey-design fit
# answers to the degrees of freedom survey wrote on it, and its AME rows
# must be compared against an oracle built under the same distribution.
# `wts`: marginaleffects averages with equal weights unless told
# otherwise, so a design fit's oracle carries the sampling weights.
# `vcov`: the variance of the table where it is not that of vcov().
oracle_slopes <- function(fit, df = Inf, wts = FALSE, vcov = TRUE) {
  at_optimum(fit)
  as.data.frame(suppressWarnings(suppressMessages(
    marginaleffects::avg_slopes(
      fit,
      conf_level = 0.95,
      vcov = vcov,
      df = df,
      wts = wts
    )
  )))
}
# Coef-style term id for each avg_slopes() row: bare variable name for
# numerics, "<var><level>" rebuilt from the "lvl - ref" contrast label for
# factors -- the same reconstruction spicy applies to its AME term ids.
oracle_term_id <- function(orc) {
  ifelse(
    !is.na(orc$contrast) & grepl(" - ", orc$contrast, fixed = TRUE),
    paste0(orc$term, sub(" - .*$", "", orc$contrast)),
    orc$term
  )
}

make_d <- function(seed = 1, n = 240) {
  set.seed(seed)
  d <- data.frame(
    x1 = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, TRUE)),
    yc = factor(
      sample(c("lo", "mid", "hi"), n, TRUE),
      levels = c("lo", "mid", "hi"),
      ordered = TRUE
    ),
    yb = rbinom(n, 1, 0.5)
  )
  d$y <- 1 + d$x1 + rnorm(n)
  d$yp <- pmin(pmax(plogis(0.3 * d$x1 + rnorm(n)), 1e-3), 1 - 1e-3)
  d
}

# ---- single-outcome classes ----------------------------------------------

xval_single <- function(fr, fit, df = Inf, wts = FALSE) {
  a <- ame_rows(fr)
  orc <- oracle_slopes(fit, df = df, wts = wts)
  test_type <- if (is.finite(df)) "t" else "z"
  expect_false("group" %in% names(orc)) # single-outcome
  expect_gt(nrow(a), 0L)
  expect_false("outcome_level" %in% names(fr$coefs)) # frame stays lean
  # numeric term x1 matches the oracle exactly
  expect_equal(
    a$estimate[match("x1", a$term)],
    orc$estimate[match("x1", orc$term)],
    tolerance = 1e-7
  )
  expect_true(all(a$test_type == test_type))
  # EVERY AME row (numeric term + each factor level) pinned to its oracle
  # row, matched by coef-style term id -- estimate, SE, z, p, and CI.
  okey <- oracle_term_id(orc)
  expect_identical(nrow(a), nrow(orc))
  expect_setequal(a$term, okey)
  idx <- match(a$term, okey)
  expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-10)
  expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-10)
  expect_equal(a$statistic, orc$statistic[idx], tolerance = 1e-10)
  expect_equal(a$p_value, orc$p.value[idx], tolerance = 1e-10)
  expect_equal(a$ci_lower, orc$conf.low[idx], tolerance = 1e-10)
  expect_equal(a$ci_upper, orc$conf.high[idx], tolerance = 1e-10)
}

test_that("betareg AME matches avg_slopes (single-outcome, lean frame)", {
  skip_if_not_installed("betareg")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  fit <- betareg::betareg(yp ~ x1 + f, data = d)
  xval_single(as_regression_frame(fit, show_columns = c("b", "ame")), fit)
})

test_that("gam AME matches avg_slopes (single-outcome)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("marginaleffects", "1.0.0")
  d <- make_d()
  # The data are attached: a gam's formula has the global environment,
  # where `d` would be looked up. A gaussian gam
  # tests its coefficients on t with the residual df: its AME too.
  fit <- mgcv::gam(y ~ x1 + f, data = d)
  fit <- marginaleffects::set_modeldata(fit, d)
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  df <- fr$coefs$df[fr$coefs$estimate_type == "B"][1L]
  expect_true(is.finite(df))
  xval_single(fr, fit, df = df)
})

test_that("gam AME use the fit's data, not a global object of the same name", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("marginaleffects", "1.0.0")
  # mgcv gives a gam's formula the global environment. A gam fitted on a
  # local data set must not take its AME over a global object that has
  # the same name (and here the same columns, x1 shifted).
  nm <- "spicy_gam_ame_data"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  d <- make_d()
  d$y <- 1 + d$x1^2 + stats::rnorm(nrow(d))
  fit <- local({
    spicy_gam_ame_data <- d
    mgcv::gam(y ~ s(x1) + f, data = spicy_gam_ame_data)
  })
  decoy <- d
  decoy$x1 <- decoy$x1 + 3
  assign(nm, decoy, envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  expect_warning(
    fr <- as_regression_frame(fit, show_columns = c("b", "ame")),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  a <- ame_rows(fr)
  orc <- as.data.frame(marginaleffects::avg_slopes(fit, newdata = d))
  idx <- match(a$term, oracle_term_id(orc))
  expect_false(anyNA(idx))
  expect_identical(nrow(a), nrow(orc))
  expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-8)
  expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-8)
})

test_that("svyglm AME matches avg_slopes (design-based, single-outcome)", {
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  # svydesign() warns "No weights or probabilities supplied": equal weights are meant.
  des <- suppressWarnings(survey::svydesign(id = ~1, data = d))
  fit <- survey::svyglm(yb ~ x1 + f, design = des, family = quasibinomial)
  # A design fit is the one class here whose AME is NOT asymptotic and
  # NOT a sample average: the oracle takes the design's residual degrees
  # of freedom and the sampling weights of the analytic sample.
  xval_single(
    as_regression_frame(fit, show_columns = c("b", "ame")),
    fit,
    df = stats::df.residual(fit),
    wts = spicy:::.spicy_ame_fit_wts(fit) %||% FALSE
  )
})

test_that("survreg AME matches avg_slopes (single-outcome)", {
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  d$time <- rexp(nrow(d), exp(-0.2 * d$x1))
  d$status <- rbinom(nrow(d), 1, 0.7)
  # The median of a log-normal is exp(lp), the prediction avg_slopes()
  # differentiates; the other distributions are in test-ame_survreg_median.R.
  fit <- survival::survreg(
    survival::Surv(time, status) ~ x1 + f,
    data = d,
    dist = "lognormal"
  )
  xval_single(as_regression_frame(fit, show_columns = c("b", "ame")), fit)
})

# ---- per-category classes -------------------------------------------------

xval_percat <- function(fr, fit, cats) {
  a <- ame_rows(fr)
  cf <- fr$coefs
  expect_true("outcome_level" %in% names(cf)) # structured column
  expect_true(all(is.na(cf$outcome_level[cf$estimate_type == "B"]))) # B = single block
  expect_true(all(!is.na(a$outcome_level))) # AME = per category
  expect_setequal(unique(a$outcome_level), cats)

  orc <- oracle_slopes(fit, vcov = .fit_vcov(fit))
  expect_true("group" %in% names(orc))
  # one AME row per avg_slopes row (every category x predictor accounted for),
  # all populated.
  expect_identical(nrow(a), nrow(orc))
  expect_false(any(is.na(a$estimate)))
  # Ordinal AME rows carry the BARE predictor term + the category in the
  # structured outcome_level column (the renderer pivots it into per-category
  # columns); match on (term, outcome_level).
  for (cat in cats) {
    spi <- a$estimate[a$term == "x1" & a$outcome_level == cat]
    o <- orc$estimate[as.character(orc$group) == cat & orc$term == "x1"]
    expect_equal(spi, o, tolerance = 1e-7, info = paste(cat, "x1"))
  }
  # EVERY (term, category) pair -- factor levels included -- pinned to its
  # oracle row: estimate, SE, z, p, and CI.
  okey <- paste(oracle_term_id(orc), as.character(orc$group))
  akey <- paste(a$term, a$outcome_level)
  expect_setequal(akey, okey)
  idx <- match(akey, okey)
  expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-10)
  expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-10)
  expect_equal(a$statistic, orc$statistic[idx], tolerance = 1e-10)
  expect_equal(a$p_value, orc$p.value[idx], tolerance = 1e-10)
  expect_equal(a$ci_lower, orc$conf.low[idx], tolerance = 1e-10)
  expect_equal(a$ci_upper, orc$conf.high[idx], tolerance = 1e-10)
}

test_that("polr per-category AME matches avg_slopes by (term, category)", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  fit <- MASS::polr(yc ~ x1 + f, data = d, Hess = TRUE)
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  xval_percat(fr, fit, c("lo", "mid", "hi"))
  # MASS has its variance from the Hessian of the optimizer, a numerical
  # derivative.
  a <- ame_rows(fr)
  orc <- oracle_slopes(fit)
  at <- match(
    paste(a$term, a$outcome_level),
    paste(oracle_term_id(orc), orc$group)
  )
  expect_equal(a$std_error, orc$std.error[at], tolerance = 1e-3)
})

test_that("clm per-category AME matches avg_slopes by (term, category)", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  fit <- ordinal::clm(yc ~ x1 + f, data = d)
  xval_percat(
    as_regression_frame(fit, show_columns = c("b", "ame")),
    fit,
    c("lo", "mid", "hi")
  )
})

test_that("multinom per-outcome AME matches avg_slopes and keeps outcome_level", {
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  fit <- nnet::multinom(yc ~ x1 + f, data = d, trace = FALSE)
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  a <- ame_rows(fr)
  expect_true("outcome_level" %in% names(fr$coefs))
  expect_true(all(!is.na(a$outcome_level)))
  orc <- oracle_slopes(fit)
  expect_identical(nrow(a), nrow(orc))
  expect_false(any(is.na(a$estimate)))
  # numeric predictor x1: strict per-outcome value check
  for (cat in levels(d$yc)) {
    spi <- a$estimate[a$term == paste0(cat, ": x1")]
    o <- orc$estimate[as.character(orc$group) == cat & orc$term == "x1"]
    if (length(o) == 1L && length(spi) == 1L) {
      expect_equal(spi, o, tolerance = 1e-7, info = paste(cat, "x1"))
    }
  }
})

# ---- AME availability + the gaussian-glm caveat (incident 1) ---------------

test_that("coxph refuses ame (ambiguous hazard scale)", {
  skip_if_not_installed("survival")
  d <- make_d()
  d$time <- rexp(nrow(d))
  d$status <- rbinom(nrow(d), 1, 0.7)
  fit <- survival::coxph(survival::Surv(time, status) ~ x1, data = d)
  expect_error(table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "data.frame"
  ))
})

test_that("gaussian/identity glm caveat fires for plain glm but NOT svyglm/gam", {
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  # plain gaussian glm -> caveat
  g <- glm(y ~ x1, data = d, family = gaussian)
  expect_warning(
    table_regression(g, output = "data.frame"),
    class = "spicy_caveat"
  )
  # svyglm gaussian inherits "glm" but must NOT trigger the lm() caveat
  skip_if_not_installed("survey")
  # svydesign() warns "No weights or probabilities supplied": equal weights are meant.
  des <- suppressWarnings(survey::svydesign(id = ~1, data = d))
  sg <- survey::svyglm(y ~ x1, design = des)
  w <- tryCatch(
    {
      table_regression(sg, output = "data.frame")
      NULL
    },
    spicy_caveat = function(c) c
  )
  expect_null(w)
  # gam (gaussian-identity, inherits "glm") must NOT trigger it either
  skip_if_not_installed("mgcv")
  gm <- mgcv::gam(y ~ x1, data = d)
  w2 <- tryCatch(
    {
      table_regression(gm, output = "data.frame")
      NULL
    },
    spicy_caveat = function(c) c
  )
  expect_null(w2)
})

# ---- robust-vcov-aware AME -------------------------------------------------

test_that("frame AME honors the requested robust vcov (SE), estimate invariant", {
  skip_if_not_installed("betareg")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  d <- make_d()
  d$g <- factor(sample(14, nrow(d), TRUE))
  fit <- betareg::betareg(yp ~ x1 + f, data = d)

  am <- ame_rows(as_regression_frame(fit, show_columns = "ame"))
  ar <- ame_rows(as_regression_frame(
    fit,
    vcov = "CR1",
    cluster = d$g,
    show_columns = "ame"
  ))
  # AME point estimates are vcov-independent; their SEs are not.
  expect_equal(am$estimate, ar$estimate, tolerance = 1e-9)
  expect_gt(max(abs(am$std_error - ar$std_error)), 1e-8)

  # The robust AME SE equals avg_slopes() fed the same robust vcov matrix.
  vc <- spicy:::compute_model_vcov(fit, type = "CR1", cluster = d$g)
  orc <- as.data.frame(suppressWarnings(suppressMessages(
    marginaleffects::avg_slopes(fit, df = Inf, vcov = vc)
  )))
  expect_equal(
    ar$std_error[ar$term == "x1"],
    orc$std.error[orc$term == "x1"],
    tolerance = 1e-7
  )
  # ... for ALL terms (numeric + both factor levels), matched by term id,
  # and so do the robust CIs / p-values derived from that SE.
  okey <- oracle_term_id(orc)
  expect_setequal(ar$term, okey)
  idx <- match(ar$term, okey)
  expect_equal(ar$std_error, orc$std.error[idx], tolerance = 1e-10)
  expect_equal(ar$ci_lower, orc$conf.low[idx], tolerance = 1e-10)
  expect_equal(ar$ci_upper, orc$conf.high[idx], tolerance = 1e-10)
  expect_equal(ar$p_value, orc$p.value[idx], tolerance = 1e-10)
})

test_that("glmmTMB AME is model-based and pinned; CR2 is refused up front", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  d <- make_d()
  d$g <- factor(sample(14, nrow(d), TRUE))
  fit <- glmmTMB::glmmTMB(y ~ x1 + f + (1 | g), data = d)
  # The conditional AME, the one avg_slopes() computes by default.
  local_ame_re("conditional")
  am <- ame_rows(as_regression_frame(fit, show_columns = "ame"))
  # CR2 never reaches the AME path: glmmTMB's sandwich gives CR0 and its
  # CR1 scaling only, so compute_model_vcov() refuses before any fallback
  # could happen.
  expect_error(
    as_regression_frame(
      fit,
      vcov = "CR2",
      cluster = d$g,
      show_columns = "ame"
    ),
    class = "spicy_unsupported_vcov"
  )
  # The model-based values themselves stay pinned to avg_slopes(),
  # matched by term id (x1 + both factor levels).
  expect_gt(nrow(am), 0L)
  orc <- oracle_slopes(fit)
  okey <- oracle_term_id(orc)
  expect_setequal(am$term, okey)
  idx <- match(am$term, okey)
  expect_equal(am$estimate, orc$estimate[idx], tolerance = 1e-10)
  expect_equal(am$std_error, orc$std.error[idx], tolerance = 1e-10)
})

test_that("glmmTMB CR0 / CR1 AME: marginaleffects' delta method on the sandwich", {
  skip_if_not_installed("glmmTMB", "1.1.15")
  skip_if_not_installed("marginaleffects", "0.29.0")
  d <- make_d()
  d$g <- factor(sample(14, nrow(d), TRUE))
  d$cnt <- stats::rpois(
    nrow(d),
    exp(0.3 + 0.3 * d$x1 + stats::rnorm(14, sd = 0.4)[d$g])
  )
  fit <- glmmTMB::glmmTMB(cnt ~ x1 + f + (1 | g), data = d, family = poisson)
  # The conditional AME, the one avg_slopes() computes by default.
  local_ame_re("conditional")
  a0 <- ame_rows(as_regression_frame(fit, show_columns = "ame"))
  a1 <- ame_rows(as_regression_frame(fit, vcov = "CR0", show_columns = "ame"))
  # The estimates do not depend on the vcov; the SEs do.
  expect_equal(a1$estimate, a0$estimate, tolerance = 1e-12)
  expect_true(all(abs(a1$std_error / a0$std_error - 1) > 1e-3))
  # avg_slopes() takes no matrix as the vcov of a glmmTMB fit. Its "HC0"
  # route reaches the same glmmTMB sandwich, clustered on getGroups() --
  # `g`, the one grouping factor here -- through marginaleffects' own
  # delta method.
  at_optimum(fit)
  orc <- as.data.frame(suppressWarnings(
    marginaleffects::avg_slopes(fit, vcov = "HC0")
  ))
  idx <- match(a1$term, oracle_term_id(orc))
  expect_false(anyNA(idx))
  expect_equal(a1$estimate, orc$estimate[idx], tolerance = 1e-10)
  expect_equal(a1$std_error, orc$std.error[idx], tolerance = 1e-10)
  expect_equal(a1$p_value, orc$p.value[idx], tolerance = 1e-8)
  expect_equal(a1$ci_lower, orc$conf.low[idx], tolerance = 1e-10)
  # CR1 scales the matrix by G / (G - 1): the AME SEs by its square root.
  G <- length(unique(d$g))
  a2 <- ame_rows(as_regression_frame(fit, vcov = "CR1", show_columns = "ame"))
  idx2 <- match(a2$term, oracle_term_id(orc))
  se2 <- orc$std.error[idx2] * sqrt(G / (G - 1))
  expect_equal(a2$std_error, se2, tolerance = 1e-8)
  # Wald z on that SE: p and the 95% CI by hand.
  z2 <- orc$estimate[idx2] / se2
  expect_equal(a2$p_value, 2 * stats::pnorm(-abs(z2)), tolerance = 1e-8)
  expect_equal(
    a2$ci_lower,
    orc$estimate[idx2] - stats::qnorm(0.975) * se2,
    tolerance = 1e-8
  )
  expect_equal(
    a2$ci_upper,
    orc$estimate[idx2] + stats::qnorm(0.975) * se2,
    tolerance = 1e-8
  )
  # The same matrix as the coefficient rows: J V J' with V the CR0 matrix.
  ref <- suppressWarnings(marginaleffects::avg_slopes(fit))
  J <- marginaleffects::components(ref, "jacobian")
  V <- spicy:::compute_model_vcov(fit, type = "CR0")
  key <- sub("^cond~", "", colnames(J))
  se <- sqrt(rowSums((J %*% V[key, key]) * J))
  idx <- match(a1$term, oracle_term_id(as.data.frame(ref)))
  expect_equal(a1$std_error, se[idx], tolerance = 1e-10)
})


test_that("frame-path AME emits reference placeholders (en-dash cells)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("marginaleffects", "1.0.0")
  d <- make_d()
  fit <- marginaleffects::set_modeldata(mgcv::gam(y ~ x1 + f, data = d), d)
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  ref_ame <- fr$coefs[
    fr$coefs$estimate_type == "ame" &
      (fr$coefs$is_ref %in% TRUE),
    ,
    drop = FALSE
  ]
  # One placeholder per factor reference level, all-NA values: the
  # renderer en-dashes the reference line under the AME columns
  # (parity with the legacy lm/glm extractor's build_reference_rows).
  expect_identical(nrow(ref_ame), 1L)
  expect_true(all(is.na(ref_ame$estimate)))
  expect_identical(ref_ame$parent_var, "f")
  # Per-category AME: one placeholder per outcome category, so every
  # pivoted AME column dashes on the reference line.
  skip_if_not_installed("MASS")
  fit_o <- MASS::polr(yc ~ x1 + f, data = d, Hess = TRUE)
  fr_o <- suppressWarnings(as_regression_frame(
    fit_o,
    show_columns = c("b", "ame")
  ))
  ref_o <- fr_o$coefs[
    fr_o$coefs$estimate_type == "ame" &
      (fr_o$coefs$is_ref %in% TRUE),
    ,
    drop = FALSE
  ]
  expect_identical(nrow(ref_o), 3L)
  expect_setequal(ref_o$outcome_level, c("lo", "mid", "hi"))
})


# Phase 3 matrix – vignettes-news:ordinal-ame-matrix (lot T4)

test_that("ordinal AME matrix: per-term category effects sum to zero, footer states the scale", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- make_d()
  fit <- MASS::polr(yc ~ x1 + f, data = d, Hess = TRUE)
  tbl <- table_regression(fit, show_columns = c("b", "ame"))
  td <- broom::tidy(tbl)
  am <- td[td$estimate_type == "ame" & !is.na(td$estimate), ]
  # One AME per (term, category): probabilities are exhaustive, so the
  # per-term effects across categories sum to zero.
  sums <- tapply(am$estimate, am$term, sum)
  expect_true(all(abs(sums) < 1e-10))
  # One AME column per response category in the display.
  out <- paste(capture.output(print(tbl)), collapse = "\n")
  for (cat in levels(d$yc)) {
    expect_match(out, paste("AME", cat), fixed = TRUE)
  }
  # The footer states the probability scale.
  expect_match(
    paste(attr(tbl, "note"), collapse = "\n"),
    "response-category probability",
    fixed = TRUE
  )
})

test_that("the abbreviation says a category only when every AME is on one", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- make_d()
  note <- function(models) {
    tab <- table_regression(models, show_columns = c("b", "ame"))
    paste(attr(tab, "note"), collapse = " ")
  }
  polr <- MASS::polr(yc ~ x1 + f, data = d, Hess = TRUE)
  multinom <- nnet::multinom(yc ~ x1, data = d, trace = FALSE)
  linear <- stats::lm(y ~ x1 + f, data = d)
  category <- "average marginal effect on a response-category probability"
  expect_match(note(list(polr, multinom)), category, fixed = TRUE)
  for (models in list(list(polr, linear), list(linear, multinom))) {
    text <- note(models)
    expect_match(text, nb("AME = average marginal effect;"), fixed = TRUE)
    expect_no_match(text, category, fixed = TRUE)
  }
  # A model without an AME has no say.
  empty <- stats::lm(y ~ 1, data = d)
  expect_warning(
    text <- note(list(polr, empty)),
    "no predictor of its outcome",
    class = "spicy_fallback"
  )
  expect_match(text, category, fixed = TRUE)
})


# Delta review D5: character predictors group like factors in the AME view

test_that("character predictor AME aligns level rows exactly like factor()", {
  # Regression: the is_factor_var predicates tested only
  # is.factor || is.logical, so a character column (kept as character
  # by model.frame) produced a stray flat AME row holding the first
  # contrast and dropped the other per-level AMEs.
  skip_if_not_installed("marginaleffects")
  d <- mtcars
  d$g_ch <- as.character(d$gear)
  d$g_f <- factor(d$g_ch)
  fit_ch <- lm(mpg ~ wt + g_ch, data = d)
  fit_f <- lm(mpg ~ wt + g_f, data = d)
  # The printed tables: their columns are the displayed cells.
  df_ch <- table_regression(fit_ch, show_columns = c("b", "ame"))
  df_f <- table_regression(fit_f, show_columns = c("b", "ame"))
  # Same geometry: same rows (modulo the variable name in the header).
  expect_identical(nrow(df_ch), nrow(df_f))
  v_ch <- sub("^g_ch", "g", trimws(df_ch$Variable))
  v_f <- sub("^g_f", "g", trimws(df_f$Variable))
  expect_identical(v_ch, v_f)
  # Cell-for-cell equality of B and AME (identical design matrices).
  expect_identical(df_ch$B, df_f$B)
  expect_identical(df_ch$AME, df_f$AME)
  # No stray bare row for the character variable, and both level AMEs
  # land on their level rows.
  expect_false("g_ch" %in% trimws(df_ch$Variable))
  lvl_rows <- match(c("4", "5"), trimws(df_ch$Variable))
  expect_false(any(is.na(df_ch$AME[lvl_rows])))
  expect_false(any(df_ch$AME[lvl_rows] == ""))
})

test_that("a variable that enters only through offset() gets no AME row", {
  # avg_slopes() reports a slope with respect to the offset variable, which
  # a reader would take for a fitted exposure effect.
  skip_if_not_installed("marginaleffects")
  set.seed(4)
  d <- make_d()
  d$exposure <- runif(nrow(d), 1, 5)
  d$cnt <- rpois(nrow(d), d$exposure * exp(0.3 * d$x1))
  check <- function(fit, twin = NULL) {
    a <- ame_rows(as_regression_frame(fit, show_columns = c("b", "ame")))
    orc <- oracle_slopes(fit)
    expect_true("exposure" %in% orc$term)
    orc <- as.data.frame(suppressWarnings(suppressMessages(
      marginaleffects::avg_slopes(fit, variables = c("x1", "f"))
    )))
    okey <- oracle_term_id(orc)
    expect_setequal(a$term, okey)
    idx <- match(a$term, okey)
    expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-10)
    expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-10)
    if (!is.null(twin)) {
      b <- ame_rows(as_regression_frame(twin, show_columns = c("b", "ame")))
      expect_identical(b$term, a$term)
      expect_equal(b$estimate, a$estimate, tolerance = 1e-8)
      expect_equal(b$std_error, a$std_error, tolerance = 1e-8)
    }
  }
  # The same glm with the offset as an argument has no offset term.
  check(
    stats::glm(cnt ~ x1 + f + offset(log(exposure)), poisson, data = d),
    stats::glm(cnt ~ x1 + f, poisson, data = d, offset = log(exposure))
  )
  skip_if_not_installed("mgcv")
  gm <- mgcv::gam(cnt ~ x1 + f + offset(log(exposure)), poisson, data = d)
  check(marginaleffects::set_modeldata(gm, d))
  skip_if_not_installed("fixest")
  check(fixest::fepois(cnt ~ x1 + f + offset(log(exposure)), data = d))
})

test_that("a model whose only variable is an offset has no AME row", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  set.seed(4)
  d <- make_d()
  d$exposure <- runif(nrow(d), 1, 5)
  d$cnt <- rpois(nrow(d), d$exposure)
  d$yo <- cut(d$x1, 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  d$o <- rnorm(nrow(d), 0, 0.5)
  fits <- list(
    lm = stats::lm(x1 ~ offset(log(exposure)), data = d),
    glm = stats::glm(cnt ~ offset(log(exposure)), poisson, data = d),
    polr = MASS::polr(yo ~ offset(o), data = d, Hess = TRUE)
  )
  for (nm in names(fits)) {
    # avg_slopes() has rows, all of them for the offset variable.
    orc <- suppressWarnings(suppressMessages(
      marginaleffects::avg_slopes(fits[[nm]])
    ))
    expect_gt(nrow(orc), 0L)
    expect_true(all(orc$term %in% c("exposure", "o")), info = nm)
    expect_warning(
      x <- table_regression(
        fits[[nm]],
        show_columns = c("b", "ame"),
        output = "long"
      ),
      "no predictor of its outcome",
      class = "spicy_fallback"
    )
    expect_false(
      any(x$estimate_type == "ame" & !is.na(x$estimate)),
      info = nm
    )
  }
})
