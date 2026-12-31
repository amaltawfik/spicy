# ---------------------------------------------------------------------------
# as_regression_frame() for survey::svyolr(): a design-weighted
# cumulative-link model.
#
# Three traps this class sets, each of which the borrowed polr path
# would have walked into:
#   * coef(fit) returns the slopes AND the cut-points, so a table built
#     from it publishes two cut-points as slopes;
#   * nobs(fit) is the SUM OF THE WEIGHTS (6194 for 200 schools);
#   * AIC / BIC / logLik / family() all fail -- there is no likelihood.
#
# Oracles are survey's own numbers, pinned at 17 digits; MASS::polr with
# the same weights triangulates the point estimates only (different
# optimizer, and its standard errors are model-based by construction).
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.olr_data <- function() {
  skip_if_not_installed("survey")
  skip_if_not_installed("MASS")
  data(api, package = "survey", envir = environment())
  d <- apistrat
  d$grade <- ordered(cut(d$api00, c(0, 600, 700, 1000)))
  d
}

.olr_design <- function(d = .olr_data()) {
  survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = d,
    fpc = ~fpc
  )
}

.olr_fit <- function() {
  survey::svyolr(grade ~ ell + stype, design = .olr_design())
}

.olr_b <- function(fr) {
  fr$coefs[
    fr$coefs$estimate_type == "B" &
      !(fr$coefs$is_ref %in% TRUE) &
      !(fr$coefs$parent_var %in% spicy:::.REG_BLOCK_THRESH),
  ]
}


# ---- 1. Schema and the slope / cut-point split ----------------------------

test_that("svyolr produces a schema-valid frame", {
  fr <- as_regression_frame(.olr_fit(), model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_identical(fr$info$class, "svyolr")
  expect_identical(attr(fr, "fit"), .olr_fit())
})

test_that("the cut-points never enter the coefficient rows", {
  fit <- .olr_fit()
  fr <- as_regression_frame(fit)
  b <- .olr_b(fr)
  # coef(svyolr) has five entries: three slopes and two cut-points.
  expect_length(stats::coef(fit), 5L)
  expect_identical(b$term, c("ell", "stypeH", "stypeM"))
  # And the cut-points are where they belong.
  th <- fr$info$extras$thresholds
  expect_identical(nrow(th), 2L)
  expect_identical(th$term, names(fit$zeta))
})

test_that("svyolr coefficients and design SEs match survey, pinned", {
  fit <- .olr_fit()
  fr <- as_regression_frame(fit)
  b <- .olr_b(fr)
  expect_equal(
    b$estimate,
    c(-0.093444893105364163, -1.864871214324368, -1.3545190646806959),
    tolerance = 1e-6
  )
  se <- sqrt(diag(spicy:::.fit_vcov(fit)))[seq_len(3L)]
  expect_equal(b$std_error, unname(se), tolerance = 1e-10)
  # survey differentiates the likelihood by steps of 1e-3 on the coefficients,
  # so of 0.08 on the linear predictor for `ell`: 2e-4 off here.
  expect_equal(
    b$std_error,
    c(0.013741936286179798, 0.37485217033329765, 0.34278245094454135),
    tolerance = 1e-2
  )
  # The standard errors are the DESIGN's: the naive inverse Hessian gives
  # 0.0020 / 0.083 / 0.072 on the same fit, an order of magnitude apart.
  naive <- sqrt(diag(solve(fit$Hessian)))[seq_len(3L)]
  expect_true(all(b$std_error / naive > 4))
})

test_that("MASS::polr with the same weights reproduces the point estimates", {
  d <- .olr_data()
  fit <- survey::svyolr(grade ~ ell + stype, design = .olr_design(d))
  ref <- suppressWarnings(MASS::polr(
    grade ~ ell + stype,
    data = d,
    weights = d$pw,
    Hess = TRUE
  ))
  # Different optimizers: agreement to ~1.6e-6 relative, not to the bit.
  expect_equal(
    unname(stats::coef(ref)),
    unname(fit$coefficients),
    tolerance = 1e-4
  )
  expect_equal(unname(ref$zeta), unname(fit$zeta), tolerance = 1e-4)
  # And its standard errors are NOT the design's -- that is the point.
  expect_false(isTRUE(all.equal(
    unname(sqrt(diag(stats::vcov(ref)))[1L]),
    unname(sqrt(diag(stats::vcov(fit)))[1L]),
    tolerance = 1e-2
  )))
})


# ---- 2. One reference distribution for the whole table --------------------

test_that("slopes and cut-points are t at the model's degrees of freedom", {
  fit <- .olr_fit()
  fr <- as_regression_frame(fit)
  b <- .olr_b(fr)
  # survey writes degf(design) - length(beta) = 197 - 3.
  expect_equal(stats::df.residual(fit), 194)
  expect_true(all(b$df == 194))
  expect_true(all(b$test_type == "t"))
  th <- fr$info$extras$thresholds
  expect_true(all(th$df == 194))
  expect_true(all(th$test_type == "t"))
  p <- 2 * stats::pt(-abs(b$estimate / b$std_error), 194)
  expect_equal(b$p_value, p, tolerance = 1e-10)
  # Those of survey.
  p <- c(1.2608525863742167e-10, 1.4339335141643623e-06, 1.0867501400278062e-04)
  expect_lt(max(abs(b$p_value - p)), 1e-5)
})

test_that("the cut-point p is a t, not a normal left behind by the CI", {
  fr <- as_regression_frame(.olr_fit())
  th <- fr$info$extras$thresholds
  p <- 2 * stats::pt(-abs(th$estimate / th$std_error), 194)
  expect_equal(th$p_value, p, tolerance = 1e-10)
  # Those of survey.
  p <- c(1.0582353820794546e-13, 3.8182570569938606e-07)
  expect_lt(max(abs(th$p_value - p)), 1e-6)
  # The normal answer is two orders of magnitude away on the first
  # cut-point: parameterizing only the interval would have left a p from
  # one distribution beside a CI from another, in one row.
  expect_gt(th$p_value[1L] / 1.1745772275875659e-15, 50)
})

test_that("the promoted Thresholds rows use the same t for their interval", {
  fit <- .olr_fit()
  out <- table_regression(fit, output = "data.frame")
  fr <- as_regression_frame(fit)
  th <- fr$info$extras$thresholds
  rows <- spicy:::.append_threshold_rows(fr$coefs, th, 0.95)
  thr_rows <- rows[rows$parent_var %in% spicy:::.REG_BLOCK_THRESH, ]
  expect_true(all(thr_rows$test_type == "t"))
  expect_equal(
    thr_rows$ci_lower,
    th$estimate - stats::qt(0.975, df = 194) * th$std_error,
    tolerance = 1e-6
  )
  expect_s3_class(out, "data.frame")
})

test_that("polr and clm cut-points are untouched by the parameterization", {
  skip_if_not_installed("MASS")
  d <- .olr_data()
  fit <- suppressWarnings(MASS::polr(
    grade ~ ell + stype,
    data = d,
    Hess = TRUE
  ))
  fr <- as_regression_frame(fit)
  th <- fr$info$extras$thresholds
  expect_true(all(is.infinite(th$df)))
  expect_true(all(th$test_type == "z"))
  # qt(p, Inf) IS qnorm(p): the promoted rows keep the historical CI.
  rows <- spicy:::.append_threshold_rows(fr$coefs, th, 0.95)
  thr_rows <- rows[rows$parent_var %in% spicy:::.REG_BLOCK_THRESH, ]
  expect_equal(
    thr_rows$ci_lower,
    th$estimate - stats::qnorm(0.975) * th$std_error,
    tolerance = 1e-15
  )
  expect_equal(
    th$p_value,
    2 * stats::pnorm(-abs(th$estimate / th$std_error)),
    tolerance = 1e-15
  )
})


# ---- 3. Counts and fit statistics -----------------------------------------

test_that("n is the observed count, not the sum of the weights", {
  fit <- .olr_fit()
  fr <- as_regression_frame(fit)
  # survey sets nobs = sum(wt) on this class and ships no nobs.svyolr.
  expect_equal(stats::nobs(fit), 6194, tolerance = 1e-3)
  expect_identical(fr$info$n_obs, 200L)
  expect_identical(fr$info$fit_stats$nobs, 200L)
  expect_equal(
    fr$info$fit_stats$weighted_nobs,
    6193.9999580383301,
    tolerance = 1e-6
  )
})

test_that("no likelihood statistic is invented for a design-weighted fit", {
  fit <- .olr_fit()
  fr <- as_regression_frame(fit)
  fs <- fr$info$fit_stats
  for (k in c("aic", "bic", "log_lik", "deviance", "sigma")) {
    expect_true(is.na(fs[[k]]), info = k)
  }
  expect_null(fs$pseudo_r2)
  # Because survey has none to give.
  expect_error(stats::AIC(fit))
  expect_error(stats::logLik(fit))
  expect_error(stats::family(fit))
  # fit$deviance exists but is the WEIGHTED objective -- it scales with
  # the population, not with the fit -- so it is not published.
  expect_true(is.finite(fit$deviance))
  expect_false(isTRUE(all.equal(fs$deviance, fit$deviance)))
})

test_that("an explicit token cannot republish an absent statistic", {
  fit <- .olr_fit()
  # Refused outright rather than left out of the table.
  for (tk in c("deviance", "aic", "aicc", "bic")) {
    expect_error(
      table_regression(fit, show_fit_stats = c("nobs", tk)),
      class = "spicy_invalid_input",
      info = tk
    )
  }
})


# ---- 4. Capabilities, title, variance label -------------------------------

test_that("the title names the link and the parallel-slopes assumption", {
  fr <- as_regression_frame(.olr_fit())
  expect_identical(
    fr$info$extras$title_prefix,
    "Survey-weighted cumulative logit regression (proportional odds)"
  )
  expect_identical(fr$info$family$family, "cumulative")
  expect_identical(fr$info$family$link, "logit")
  expect_identical(fr$info$weights_kind, "sampling")
  expect_identical(fr$info$vcov_label, "design-based (Taylor linearization)")
})

test_that("a probit svyolr is not titled logit", {
  d <- .olr_data()
  fit <- survey::svyolr(
    grade ~ ell,
    design = .olr_design(d),
    method = "probit"
  )
  fr <- as_regression_frame(fit)
  expect_match(fr$info$extras$title_prefix, "probit", fixed = TRUE)
  # "proportional odds" only exists under the logit link.
  expect_match(fr$info$extras$title_prefix, "parallel slopes", fixed = TRUE)
  expect_identical(fr$info$family$link, "probit")
})

# The probabilities of a svyolr of numeric predictors under each link.
.olr_probabilities <- function(fit, d) {
  eta <- drop(as.matrix(d[names(fit$coefficients)]) %*% fit$coefficients)
  q <- outer(-eta, fit$zeta, `+`)
  lapply(
    list(
      logit = stats::plogis(q),
      probit = stats::pnorm(q),
      cauchit = stats::pcauchy(q),
      cloglog = -expm1(-exp(q)),
      loglog = exp(-exp(-q))
    ),
    function(p) unname(cbind(p, 1) - cbind(0, p))
  )
}

test_that("the link is that of the fitted probabilities, on any design", {
  skip_on_cran()
  d <- .olr_data()
  d$meals <- d$meals / 25
  d$block <- rep(1:10, length.out = nrow(d))
  designs <- list(
    survey::svydesign(~1, strata = ~stype, weights = ~pw, data = d),
    survey::as.svrepdesign(survey::svydesign(~block, weights = ~pw, data = d))
  )
  titles <- c(
    logit = "logit regression (proportional odds)",
    probit = "probit regression (parallel slopes)",
    cauchit = "cauchit regression (parallel slopes)",
    cloglog = "complementary log-log regression (proportional hazards)",
    loglog = "log-log regression (parallel slopes)"
  )
  # glm.fit() does not find the starting values of every link.
  start <- c(0, -1, 1)
  for (design in designs) {
    for (method in c("logistic", "probit", "cauchit", "cloglog")) {
      fit <- suppressWarnings(
        survey::svyolr(grade ~ meals, design, method = method, start = start)
      )
      off <- vapply(
        .olr_probabilities(fit, d),
        function(p) max(abs(p - unname(as.matrix(fit$fitted.values)))),
        numeric(1)
      )
      link <- names(which.min(off))
      expect_lt(off[[link]], 1e-10)
      expect_identical(.svyolr_fitted_link(fit), link)
      info <- suppressWarnings(as_regression_frame(fit))$info
      expect_identical(info$family$link, link)
      expect_identical(
        info$extras$title_prefix,
        paste("Survey-weighted cumulative", titles[[link]])
      )
    }
  }
})

test_that("a cloglog svyolr is shown as the log-log model survey fits", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- .olr_data()
  d$meals <- d$meals / 25
  tight <- list(reltol = 1e-12)
  svyolr <- function(f) {
    survey::svyolr(
      f,
      survey::svydesign(~1, weights = ~1, data = d),
      method = "cloglog",
      control = tight
    )
  }
  polr <- function(method) {
    MASS::polr(grade ~ meals, d, method = method, control = tight)
  }
  fit <- svyolr(grade ~ meals)
  p <- unname(as.matrix(fit$fitted.values))
  skip_if(
    max(abs(.olr_probabilities(fit, d)$loglog - p)) > 1e-6,
    "survey fits the cloglog link."
  )
  ref <- polr("loglog")
  se <- sqrt(diag(stats::vcov(fit)))
  gap <- c(fit$coefficients, fit$zeta) - c(ref$coefficients, ref$zeta)
  expect_lt(max(abs(gap / se)), 1e-3)

  shown <- c("b", "se", "ame")
  expect_warning(
    tab <- table_regression(fit, show_columns = shown),
    "This `svyolr` fit did not apply the cloglog link of its call.",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  td <- as.data.frame(broom::tidy(tab))
  own <- td[match(names(se), td$term), ]
  expect_false(anyNA(own$std.error))
  expect_lt(max(abs(own$std.error / se - 1)), 1e-3)
  # predict() of survey takes the cloglog link.
  ame <- function(td) td$estimate[td$estimate_type == "ame"]
  want <- ame(as.data.frame(broom::tidy(
    table_regression(ref, show_columns = shown)
  )))
  expect_length(want, 3L)
  expect_lt(max(abs(ame(td) - want)), 1e-4)
  # As for a polr with the loglog link.
  expect_error(
    suppressWarnings(table_regression(fit, exponentiate = TRUE)),
    "Ordinal loglog coefficients are not log hazard ratios",
    class = "spicy_invalid_input"
  )

  # The remedy of the warning.
  d$down <- factor(d$grade, levels = rev(levels(d$grade)), ordered = TRUE)
  gap <- svyolr(down ~ meals)$coefficients + polr("cloglog")$coefficients
  expect_lt(abs(gap / se[["meals"]]), 1e-3)
})

# A replicate design of ten jackknife blocks.
.olr_jackknife <- function(d) {
  d$block <- rep(1:10, length.out = nrow(d))
  survey::as.svrepdesign(survey::svydesign(~block, weights = ~pw, data = d))
}

test_that("on replicate weights, the variance is that of the model of the fit", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .olr_data()
  d$meals <- d$meals / 25
  d$meals[1:3] <- NA
  d$off <- d$ell / 50
  f <- grade ~ meals + stype + offset(off)
  design <- .olr_jackknife(d)
  # survey (4.5) estimates the replicates under the logit link.
  fit <- survey::svyolr(f, design, method = "probit")
  at <- stats::coef(fit)
  over <- apply(stats::weights(design, "analysis"), 2L, function(w) {
    environment(f) <- environment()
    m <- MASS::polr(f, d, weights = w, start = at, method = "probit")
    c(m$coefficients, m$zeta)
  })
  V <- survey::svrVar(
    t(over),
    design$scale,
    design$rscales,
    mse = design$mse,
    coef = at
  )
  td <- as.data.frame(broom::tidy(table_regression(fit)))
  se <- td$std.error[match(names(at), td$term)]
  expect_false(anyNA(se))
  expect_equal(se, unname(sqrt(diag(as.matrix(V)))), tolerance = 1e-6)
})

test_that("a column `w` does not take the place of the replicate weights", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- .olr_data()
  d$meals <- d$meals / 25
  rows <- function(d) {
    fit <- survey::svyolr(grade ~ meals + stype, .olr_jackknife(d))
    tab <- table_regression(
      fit,
      show_columns = c("b", "se", "ci", "ame", "ame_se", "ame_ci")
    )
    td <- as.data.frame(broom::tidy(tab))
    td[c("estimate", "std.error", "statistic", "conf.low", "conf.high")]
  }
  # Without it, survey estimates the replicates of the logit model of the fit,
  # and the table does not estimate them again.
  want <- with_mocked_bindings(
    rows(d),
    withReplicates = function(...) stop("A refit."),
    .package = "survey"
  )
  expect_gt(min(want$std.error, na.rm = TRUE), 1e-3)
  # With it, survey (4.5) gives standard errors of 0.
  d$w <- d$pw
  expect_equal(rows(d), want, tolerance = 1e-6)
})

test_that("the AME of a svyolr keeps its offset", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- .olr_data()
  d$meals <- d$meals / 25
  d$off <- d$ell / 20
  designs <- list(
    survey::svydesign(~1, strata = ~stype, weights = ~pw, data = d),
    .olr_jackknife(d)
  )
  for (design in designs) {
    fit <- survey::svyolr(grade ~ meals + offset(off), design)
    td <- as.data.frame(broom::tidy(
      table_regression(fit, show_columns = c("b", "ame"))
    ))
    eta <- fit$coefficients * d$meals + d$off
    f <- stats::dlogis(outer(-eta, fit$zeta, `+`))
    slope <- fit$coefficients * (cbind(0, f) - cbind(f, 0))
    expect_equal(
      td$estimate[td$estimate_type == "ame"],
      unname(colSums(d$pw * slope)) / sum(d$pw),
      tolerance = 1e-6
    )
  }
})

test_that("the AME columns keep the order of the outcome without its data", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .olr_data()
  levels(d$grade) <- c("low", "mid", "high")
  # marginaleffects looks for the data where the formula was written. They are
  # not there for a fit made in a function, or read back from a file.
  in_function <- function(f, data) {
    own_design <- .olr_design(data)
    survey::svyolr(f, own_design)
  }
  ame <- function(fit) {
    rows <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
    rows[rows$estimate_type == "ame", c("term", "outcome_level", "estimate")]
  }
  design <- .olr_design(d)
  at_hand <- ame(survey::svyolr(grade ~ ell + stype, design))
  expect_identical(unique(at_hand$outcome_level), levels(d$grade))
  expect_equal(ame(in_function(grade ~ ell + stype, d)), at_hand)
})

test_that("the capabilities say what the class can and cannot do", {
  fr <- as_regression_frame(.olr_fit())
  sup <- fr$info$supports
  expect_true(sup$ame)
  expect_true(sup$exponentiate)
  # No likelihood, so no nested LRT: survey's omnibus test is
  # regTermTest(), a Wald test at the same degrees of freedom.
  expect_false(sup$nested_lrt)
  expect_false(sup$classical_r2)
  expect_false(sup$partial_effect_size)
  expect_false(sup$standardise_refit)
})

test_that("exponentiating gives odds ratios and leaves the cut-points alone", {
  fit <- .olr_fit()
  out <- table_regression(fit, exponentiate = TRUE, output = "data.frame")
  expect_s3_class(out, "data.frame")
  txt <- paste(
    utils::capture.output(print(table_regression(fit, exponentiate = TRUE))),
    collapse = "\n"
  )
  expect_match(txt, "OR", fixed = TRUE)
  # exp(-3.68) = 0.025 would appear if the cut-points were exponentiated.
  expect_match(txt, "-3.68", fixed = TRUE)
})


# ---- 5. The design engine, the replicate engine, and missing rows ---------

test_that("a svyolr on a replicate design is still class svyolr", {
  d <- .olr_data()
  # NOT named `rep`: survey's model.frame.svyolr() re-evaluates the
  # `design` argument BY NAME in the formula's environment, where a
  # design called `rep` resolves to base::rep and the call dies on a
  # primitive.
  rep_design <- survey::as.svrepdesign(.olr_design(d), type = "JKn")
  fit <- suppressWarnings(survey::svyolr(
    grade ~ ell + stype,
    design = rep_design
  ))
  # survey has no svrepolr: svyolr.svyrep.design sets class(rval) <-
  # "svyolr" outright.
  expect_identical(class(fit), "svyolr")
  fr <- as_regression_frame(fit)
  expect_invisible(spicy:::validate_regression_frame(fr))
  expect_identical(
    fr$info$vcov_label,
    "design-based (replicate weights, JKn)"
  )
  expect_true(all(.olr_b(fr)$test_type == "t"))
})

test_that("with missing rows, the counts and the df follow the analytic sample", {
  d <- .olr_data()
  d$ell[1:20] <- NA
  fit <- survey::svyolr(grade ~ ell + stype, design = .olr_design(d))
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$n_obs, 180L)
  expect_equal(
    fr$info$fit_stats$weighted_nobs,
    5487.2699661254883,
    tolerance = 1e-6
  )
  # degf of the REDUCED design (177) minus three slopes.
  expect_equal(unique(.olr_b(fr)$df), 174)
})


# ---- 6. AME: weighted by the design, t at the model's df ------------------

test_that("the per-category AME is design-weighted and t", {
  skip_if_not_installed("marginaleffects")
  d <- .olr_data()
  fit <- survey::svyolr(grade ~ ell + meals, design = .olr_design(d))
  w <- .spicy_ame_fit_wts(fit)
  expect_length(w, 200L)
  expect_equal(sum(w), 6193.9999580383301, tolerance = 1e-12)
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  ame <- fr$coefs[fr$coefs$estimate_type == "ame", ]
  expect_gt(nrow(ame), 0L)
  expect_true(all(ame$test_type == "t"))
  expect_true(all(ame$df == stats::df.residual(fit)))
  # One row per (predictor, response category).
  expect_true("outcome_level" %in% names(ame))
  expect_setequal(unique(ame$outcome_level), as.character(fit$lev))
  # Design-weighted, pinned: the unweighted average is 0.00211063677.
  ell_low <- ame$estimate[
    ame$term == "ell" & ame$outcome_level == levels(d$grade)[1L]
  ]
  expect_equal(ell_low, 0.0021969631, tolerance = 1e-6)
})


# ---- 7. The variance gate now reaches this class --------------------------

test_that("a robust vcov request gets the design message, not the generic one", {
  fit <- .olr_fit()
  err <- expect_error(
    table_regression(fit, vcov = "HC3"),
    class = "spicy_unsupported_vcov"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "svyolr", fixed = TRUE)
  expect_match(msg, "svydesign", fixed = TRUE)
  # Before the class had a frame method it was refused earlier still,
  # with "no as_regression_frame() method"; now it reaches the gate.
  expect_false(grepl("as_regression_frame", msg, fixed = TRUE))
  expect_false(grepl("This class supports", msg, fixed = TRUE))
})

test_that("svyolr appears in the supported-models registry", {
  tb <- table_regression_models()
  expect_true("svyolr" %in% tb[[2L]])
  row <- tb[tb[[2L]] == "svyolr", ]
  expect_identical(row[[1L]], "Survey-weighted")
  expect_match(row[[3L]], "svyolr", fixed = TRUE)
})


# ---- 8. What a replicate-design svyolr cannot do --------------------------

test_that("a replicate-design svyolr still counts and weights correctly", {
  d <- .olr_data()
  rep_design <- survey::as.svrepdesign(.olr_design(d), type = "JKn")
  fit <- suppressWarnings(survey::svyolr(
    grade ~ ell + stype,
    design = rep_design
  ))
  # model.frame() is unusable on this engine (survey re-evaluates the
  # `design` argument in an environment that does not hold it), so the
  # counts must not depend on it.
  expect_error(stats::model.frame(fit))
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$n_obs, 200L)
  expect_equal(
    fr$info$fit_stats$weighted_nobs,
    6193.9999580383301,
    tolerance = 1e-6
  )
  expect_length(.spicy_ame_fit_wts(fit), 200L)
})

test_that("an AME request on a replicate-design svyolr reads the design's data", {
  skip_if_not_installed("marginaleffects")
  d <- .olr_data()
  rep_design <- survey::as.svrepdesign(.olr_design(d), type = "JKn")
  fit <- suppressWarnings(survey::svyolr(
    grade ~ ell + stype,
    design = rep_design
  ))
  # marginaleffects cannot recover the data of this engine, where survey
  # cannot rebuild the model frame: the design's own data are passed,
  # one AME row per predictor contrast and category (checked against
  # the hand oracle in test-ame_new_data.R).
  fr <- as_regression_frame(fit, show_columns = c("b", "ame"))
  a <- fr$coefs[fr$coefs$estimate_type == "ame" & !fr$coefs$is_ref, ]
  expect_setequal(unique(a$term), c("ell", "stypeH", "stypeM"))
  expect_true(all(is.finite(a$estimate) & is.finite(a$std_error)))
  expect_invisible(spicy:::validate_regression_frame(fr))
})


test_that("the compact footer keeps the cut-points when they are not rows", {
  # show_thresholds = FALSE falls back to a one-line footer gloss, whose
  # builder is guarded BY CLASS: a class missing from that list loses its
  # cut-points entirely instead of moving them.
  d <- .olr_data()
  fit <- survey::svyolr(grade ~ ell, design = .olr_design(d))
  out <- paste(
    utils::capture.output(print(table_regression(
      fit,
      show_thresholds = FALSE
    ))),
    collapse = "\n"
  )
  expect_match(out, "Thresholds: ", fixed = TRUE)
  expect_match(out, nb("(0,600]|(600,700] = "), fixed = TRUE)
  # And they really left the body.
  expect_false(grepl("(0,600] | (600,700]", out, fixed = TRUE))
})
