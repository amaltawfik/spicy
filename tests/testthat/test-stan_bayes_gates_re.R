# Bayesian gates + multilevel random-effects block (findings a, b, c
# of the Bayesian-vignette reconnaissance). Fits are tiny and seeded;
# skipped where rstanarm is not installed (CI convention of
# test-regression_frame_stan.R).

.tiny_stan_glmer <- function() {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  sh <- sochealth
  suppressWarnings(rstanarm::stan_glmer(
    smoking ~ age + (1 | region),
    data = sh,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 42
  ))
}


test_that("p_adjust is refused for all-Bayesian tables", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  expect_error(
    table_regression(fit, p_adjust = "holm"),
    class = "spicy_invalid_input"
  )
  # Likelihood-based fit stats are refused too (finding b) ...
  expect_error(
    table_regression(fit, show_fit_stats = c("nobs", "aic")),
    class = "spicy_invalid_input"
  )
  # ... and the class-aware DEFAULT no longer injects them: the
  # default table renders with n only.
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_false(grepl("AIC", out, fixed = TRUE))
  expect_match(out, "posterior MAD SD", fixed = TRUE)
  # Mixed-class tables keep the frequentist columns adjustable/filled.
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  out2 <- paste(
    capture.output(print(table_regression(
      list(G = gf, B = fit),
      show_columns = c("b", "ci")
    ))),
    collapse = "\n"
  )
  expect_match(out2, "AIC", fixed = TRUE)
})


test_that("stan_glmer renders an RE block, not per-group b[] rows", {
  fit <- .tiny_stan_glmer()
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_false(grepl("b[(Intercept)", out, fixed = TRUE))
  expect_match(out, "Random effects:", fixed = TRUE)
  expect_match(out, "region (Intercept)", fixed = TRUE)
  expect_match(out, "Random effects (MCMC).", fixed = TRUE)
  # No chi-bar-squared LRT line: there is no likelihood-ratio test
  # for a posterior.
  expect_false(grepl("LR test", out, fixed = TRUE))

  # Oracle: the sigma row's estimate and CrI are the posterior median
  # and quantiles of sqrt(Sigma) from the draws themselves.
  dr <- posterior::as_draws_matrix(fit)
  v <- dr[, "Sigma[region:(Intercept),(Intercept)]"]
  sd_draws <- sqrt(pmax(v, 0))
  td <- broom::tidy(table_regression(fit))
  row <- td[grepl("^re::region", td$term), ]
  expect_equal(row$estimate, median(sd_draws), tolerance = 1e-10)
  expect_equal(
    row$conf.low,
    unname(quantile(sd_draws, 0.025)),
    tolerance = 1e-10
  )
  expect_equal(
    row$conf.high,
    unname(quantile(sd_draws, 0.975)),
    tolerance = 1e-10
  )

  # n_groups feeds the N (region) fit-stat machinery. Named INTEGER
  # VECTOR, the schema's shape and the one lme4::ngrps() gives the
  # merMod builder -- this test used to read it with `$`, which only
  # works on the list the Bayesian builders wrongly published.
  fr <- as_regression_frame(fit)
  expect_type(fr$info$n_groups, "integer")
  expect_identical(fr$info$n_groups[["region"]], 6L)
})


test_that("the pd token renders the probability of direction (finding d)", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  out <- paste(
    capture.output(print(table_regression(
      fit,
      show_columns = c("b", "ci", "pd")
    ))),
    collapse = "\n"
  )
  expect_match(out, "pd", fixed = TRUE)
  dr <- posterior::as_draws_matrix(fit)[, "wt"]
  oracle <- max(mean(dr > 0), mean(dr < 0))
  fr <- as_regression_frame(fit)
  expect_equal(fr$coefs$pd[fr$coefs$term == "wt"], oracle, tolerance = 1e-10)
  # Frequentist fits refuse the token.
  expect_error(
    table_regression(stats::lm(mpg ~ wt, mtcars), show_columns = c("b", "pd")),
    class = "spicy_invalid_input"
  )
})


test_that("all-Bayesian defaults drop p and label the interval CrI", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "95% CrI", fixed = TRUE)
  # No p column in the header (the footer's "p" in "Posterior" aside).
  header <- capture.output(print(table_regression(fit)))[3]
  expect_false(grepl("\\bp\\b", header))
  # Explicit atomic p refused; the all_b preset expands without it.
  expect_error(
    table_regression(fit, show_columns = c("b", "ci", "p")),
    class = "spicy_invalid_input"
  )
  h2 <- capture.output(print(table_regression(fit, show_columns = "all_b")))[3]
  expect_false(grepl("\\bp\\b", h2))
  # Mixed-class tables keep the shared CI label and the p column.
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  outm <- paste(
    capture.output(print(table_regression(
      list(G = gf, B = fit),
      show_columns = c("b", "ci", "p")
    ))),
    collapse = "\n"
  )
  expect_match(outm, "95% CI", fixed = TRUE)
  expect_false(grepl("95% CrI", outm, fixed = TRUE))
})


test_that("Bayesian fit statistics: r2_bayes default, loo pair opt-in", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  skip_if_not_installed("loo")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "R² (Bayes)", fixed = TRUE)
  fr <- as_regression_frame(fit)
  expect_equal(
    fr$info$fit_stats$r2_bayes,
    median(rstanarm::bayes_R2(fit)),
    tolerance = 1e-10
  )
  l <- suppressWarnings(loo::loo(fit))
  fr2 <- as_regression_frame(
    fit,
    show_fit_stats = c("nobs", "elpd_loo", "looic")
  )
  expect_equal(
    fr2$info$fit_stats$elpd_loo,
    unname(l$estimates["elpd_loo", "Estimate"]),
    tolerance = 1e-6
  )
  expect_equal(
    fr2$info$fit_stats$looic,
    unname(l$estimates["looic", "Estimate"]),
    tolerance = 1e-6
  )
  # Refused outside the Bayesian world; mixed default stays legal.
  expect_error(
    table_regression(
      stats::lm(mpg ~ wt, mtcars),
      show_fit_stats = c("nobs", "r2_bayes")
    ),
    class = "spicy_invalid_input"
  )
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  expect_no_error(table_regression(
    list(G = gf, B = fit),
    show_columns = c("b", "ci")
  ))
})


test_that("waic token and the PSIS-LOO SE footer render", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("loo")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  out <- paste(
    capture.output(print(table_regression(
      fit,
      show_fit_stats = c("nobs", "elpd_loo", "waic")
    ))),
    collapse = "\n"
  )
  expect_match(out, "WAIC", fixed = TRUE)
  expect_match(
    out,
    nb("Predictive accuracy by PSIS-LOO / WAIC; SE(ELPD) = "),
    fixed = TRUE
  )
  expect_match(out, nb("SE(WAIC) = "), fixed = TRUE)
  fr <- as_regression_frame(fit, show_fit_stats = c("nobs", "waic"))
  w <- suppressWarnings(loo::waic(fit))
  expect_equal(
    fr$info$fit_stats$waic,
    unname(w$estimates["waic", "Estimate"]),
    tolerance = 1e-6
  )
})


test_that("diagnostic columns render and the convergence guard fires", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  # A deliberately under-sampled fit: 1 chain x 400 iter -> 200
  # retained draws, ESS below the 400 target -> guard footer + warning.
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  w <- NULL
  out <- withCallingHandlers(
    paste(
      capture.output(print(table_regression(
        fit,
        show_columns = c("b", "ci", "rhat", "ess_bulk", "ess_tail")
      ))),
      collapse = "\n"
    ),
    warning = function(ww) {
      w <<- conditionMessage(ww)
      invokeRestart("muffleWarning")
    }
  )
  expect_match(out, "R-hat", fixed = TRUE)
  expect_match(out, "ESS (bulk)", fixed = TRUE)
  expect_match(out, "Sampler diagnostics:", fixed = TRUE)
  expect_match(out, "min ESS", fixed = TRUE)
  expect_match(w, "sampler problems")
  # Values are the summarise_draws diagnostics, ESS as integers.
  sm <- posterior::summarise_draws(
    posterior::as_draws_array(fit),
    "rhat",
    "ess_bulk",
    "ess_tail"
  )
  expect_match(
    out,
    format(as.integer(round(sm$ess_bulk[sm$variable == "wt"]))),
    fixed = TRUE
  )
})

# Phase 3 matrix – rd-core:bayes-diagnostics-guard (clean-fit half)
test_that("a clean Bayesian fit adds neither guard footer nor warning", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  # Well-sampled easy posterior: 2 chains x 1000 iter -> 1000 retained
  # draws, R-hat ~ 1.00, ESS >> 400, no divergences.
  fit <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    family = gaussian(),
    iter = 1000,
    chains = 2,
    refresh = 0,
    seed = 1234
  ))
  # Guard thresholds are genuinely passed (not silently skipped)
  sm <- posterior::summarise_draws(
    posterior::as_draws_array(fit),
    "rhat",
    "ess_bulk",
    "ess_tail"
  )
  expect_true(all(sm$rhat < 1.01))
  expect_true(all(c(sm$ess_bulk, sm$ess_tail) >= 400))
  out <- NULL
  expect_no_warning(
    out <- paste(
      capture.output(print(table_regression(fit))),
      collapse = "\n"
    ),
    class = "spicy_bayes_diagnostics"
  )
  expect_false(grepl("Sampler diagnostics:", out, fixed = TRUE))
})


# ---- 2026-07 expert-audit lot ----------------------------------------------

test_that("the Bayesian coefs schema is defined once (CI-runnable)", {
  # The factor-predictor crash: .stan_reference_rows() emitted 15
  # columns while .stan_coefs() emitted 18, and the rbind() stopped
  # every stanreg/brmsfit with a factor covariate. Guard the schema
  # without needing a Stan fit.
  empty <- spicy:::.empty_coefs_frame_with_pd(TRUE)
  expect_identical(names(empty), spicy:::.stan_coefs_schema)
  expect_true(all(
    c("pd", "rhat", "ess_bulk", "ess_tail") %in% spicy:::.stan_coefs_schema
  ))
})


test_that("uppercase IC tokens raise the 0.13 migration error (CI-runnable)", {
  fit <- lm(mpg ~ wt, mtcars)
  expect_error(
    table_regression(fit, show_fit_stats = c("nobs", "AIC")),
    "switched the information criteria to lowercase",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_fit_stats = c("BIC", "AICc")),
    class = "spicy_invalid_input"
  )
})


test_that("ci_method = 'hdi' is refused for frequentist fits (CI-runnable)", {
  expect_error(
    table_regression(lm(mpg ~ wt, mtcars), ci_method = "hdi"),
    "defined only for Bayesian fits",
    class = "spicy_invalid_input"
  )
})


test_that("a factor predictor tabulates: schema, MAD SD, reference row", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  fit <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + cyl_f,
    data = d,
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 42
  ))
  fr <- as_regression_frame(fit)
  expect_identical(names(fr$coefs), spicy:::.stan_coefs_schema)
  # Reference row present, diagnostics structurally NA.
  ref <- fr$coefs[fr$coefs$is_ref, ]
  expect_identical(nrow(ref), 1L)
  expect_true(is.na(ref$rhat) && is.na(ref$ess_bulk) && is.na(ref$pd))
  # SE = posterior MAD SD (ROS ch. 5; rstanarm print), not the SD.
  drm <- posterior::as_draws_matrix(fit)
  expect_equal(
    fr$coefs$std_error[fr$coefs$term == "wt"],
    unname(stats::mad(drm[, "wt"])),
    tolerance = 1e-10
  )
  expect_equal(
    fr$coefs$estimate[fr$coefs$term == "wt"],
    unname(stats::median(drm[, "wt"])),
    tolerance = 1e-10
  )
  # End-to-end render (was the crash) + footer label.
  out <- paste(
    capture.output(print(suppressWarnings(
      table_regression(fit)
    ))),
    collapse = "\n"
  )
  expect_match(out, "(ref.)", fixed = TRUE)
  expect_match(out, "posterior MAD SD", fixed = TRUE)
})


test_that("ci_method = 'hdi' computes the Kruschke HDI, header included", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  drm <- posterior::as_draws_matrix(fit)
  fr <- as_regression_frame(fit, ci_method = "hdi")
  expect_identical(fr$info$ci_method, "posterior_hdi")
  oracle <- spicy:::.hdi_interval(as.numeric(drm[, "wt"]), 0.95)
  i <- fr$coefs$term == "wt"
  expect_equal(fr$coefs$ci_lower[i], oracle[1], tolerance = 1e-10)
  expect_equal(fr$coefs$ci_upper[i], oracle[2], tolerance = 1e-10)
  out <- paste(
    capture.output(print(suppressWarnings(
      table_regression(fit, ci_method = "hdi")
    ))),
    collapse = "\n"
  )
  expect_match(out, "95% HDI", fixed = TRUE)
  # HDI is not transformation-invariant: under exponentiate the
  # interval is recomputed on the exponentiated draws.
  fr_exp <- suppressWarnings(as_regression_frame(
    fit,
    ci_method = "hdi",
    exponentiate = TRUE
  ))
  oracle_exp <- spicy:::.hdi_interval(exp(as.numeric(drm[, "wt"])), 0.95)
  expect_equal(fr_exp$coefs$ci_lower[i], oracle_exp[1], tolerance = 1e-10)
  expect_equal(fr_exp$coefs$ci_upper[i], oracle_exp[2], tolerance = 1e-10)
  # ... and differs from exp of the link-scale HDI bounds.
  expect_false(isTRUE(all.equal(oracle_exp, exp(oracle))))
  # profile / boot_percentile are refused with the Bayesian pointer.
  expect_error(
    table_regression(fit, ci_method = "profile"),
    "not defined for Bayesian fits",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, ci_method = "boot_percentile"),
    class = "spicy_invalid_input"
  )
})


test_that("exponentiate is draws-native: SE = MAD SD of exp(draws)", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  drm <- posterior::as_draws_matrix(fit)
  fr <- suppressWarnings(as_regression_frame(fit, exponentiate = TRUE))
  expect_true(isTRUE(fr$info$extras$exp_applied))
  i <- fr$coefs$term == "wt"
  expect_equal(
    fr$coefs$std_error[i],
    unname(stats::mad(exp(drm[, "wt"]))),
    tolerance = 1e-10
  )
  # Estimate and ETI bounds are exp() of the link-scale values.
  expect_equal(
    fr$coefs$estimate[i],
    exp(unname(stats::median(drm[, "wt"]))),
    tolerance = 1e-10
  )
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(
      fit,
      exponentiate = TRUE,
      show_columns = c("b", "se", "ci")
    )))),
    collapse = "\n"
  )
  expect_match(out, "posterior MAD SD of the exponentiated draws", fixed = TRUE)
  expect_false(grepl("delta method", out, fixed = TRUE))
})


test_that("non-MCMC algorithms are refused with a refit hint", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  fit_vb <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    algorithm = "meanfield",
    refresh = 0,
    seed = 1
  ))
  expect_error(
    table_regression(fit_vb),
    "meanfield",
    class = "spicy_unsupported"
  )
})


test_that("robust vcov on a Bayesian fit gets the principled refusal", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  expect_error(
    table_regression(fit, vcov = "HC3"),
    "no sandwich analog",
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = ~cyl),
    "no sandwich analog",
    class = "spicy_unsupported_vcov"
  )
})


test_that("mixed table: pd dashes, r2_bayes fills per model, CrI footer", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(
      list(G = gf, B = fit),
      show_columns = c("b", "ci", "p", "pd")
    )))),
    collapse = "\n"
  )
  # pd allowed with >= 1 Bayesian model; the disclosure line names the
  # Bayesian model's interval; r2_bayes joins the default fit stats.
  expect_match(out, "probability of direction", fixed = TRUE)
  expect_match(out, "equal-tailed posterior credible interval", fixed = TRUE)
  expect_match(out, "R² (Bayes)", fixed = TRUE)
  # Bayesian-only fit stats stay refused when NO model is Bayesian ...
  expect_error(
    table_regression(gf, show_fit_stats = c("nobs", "r2_bayes")),
    class = "spicy_invalid_input"
  )
  # ... and per-parameter diagnostics stay all-Bayesian with the
  # guard pointer.
  expect_error(
    table_regression(list(G = gf, B = fit), show_columns = c("b", "rhat")),
    "every model is Bayesian",
    class = "spicy_invalid_input"
  )
})


test_that("Pareto-k and p_waic diagnostics are surfaced, not silenced", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  skip_if_not_installed("loo")
  skip_if_not_installed("lme4")
  utils::data(sleepstudy, package = "lme4", envir = environment())
  # stan_glmer, not stan_lmer: stan_lmer() rewrites its call to
  # stan_glmer() and evaluates it in the CALLER's environment, which
  # fails when rstanarm is not attached (namespace-qualified calls).
  fit <- suppressWarnings(rstanarm::stan_glmer(
    Reaction ~ Days + (Days | Subject),
    data = sleepstudy,
    iter = 1000,
    chains = 2,
    refresh = 0,
    seed = 11
  ))
  w_classes <- list()
  w_msgs <- character(0)
  out <- withCallingHandlers(
    paste(
      capture.output(print(table_regression(
        fit,
        show_fit_stats = c("nobs", "elpd_loo", "waic")
      ))),
      collapse = "\n"
    ),
    warning = function(w) {
      w_classes[[length(w_classes) + 1L]] <<- class(w)
      w_msgs <<- c(w_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  # This seeded fit has known-bad Pareto k and p_waic observations:
  # the footer discloses both, alongside both standard errors.
  expect_match(out, nb("SE(ELPD) = "), fixed = TRUE)
  expect_match(out, nb("SE(WAIC) = "), fixed = TRUE)
  expect_match(out, "PSIS-LOO unreliable for", fixed = TRUE)
  expect_match(out, nb("p_waic > 0.4"), fixed = TRUE)
  # The remedies are for the analyst: in the warnings, not the note.
  expect_true(any(grepl("loo::loo_moment_match()", w_msgs, fixed = TRUE)))
  expect_true(any(grepl("show_fit_stats = \"elpd_loo\"", w_msgs, fixed = TRUE)))
  expect_no_match(out, "loo_moment_match", fixed = TRUE)
  # Every guard warning carries the nested class pair, so
  # spicy_bayes_diagnostics mutes selectively while spicy_caveat
  # handlers still catch it.
  expect_true(length(w_classes) > 0L)
  for (cls in w_classes) {
    if ("spicy_bayes_diagnostics" %in% cls) {
      expect_true("spicy_caveat" %in% cls)
      expect_true("spicy_warning" %in% cls)
    }
  }
  expect_true(any(vapply(
    w_classes,
    function(cls) {
      "spicy_bayes_diagnostics" %in% cls
    },
    logical(1)
  )))
})


# ---- 2026-07 pre-commit review round 2 --------------------------------------

test_that("brms family spellings map to the shared exp machinery (CI-runnable)", {
  expect_true(spicy:::.exp_gate_allowed("bernoulli", "cloglog"))
  expect_identical(spicy:::spicy_glm_exp_header("bernoulli", "logit"), "OR")
  expect_identical(spicy:::spicy_glm_exp_header("bernoulli", "cloglog"), "HR")
  expect_identical(spicy:::spicy_glm_exp_header("bernoulli", "log"), "RR")
  expect_identical(spicy:::spicy_glm_exp_header("negbinomial", "log"), "IRR")
  expect_identical(spicy:::spicy_glm_exp_header("geometric", "log"), "IRR")
  expect_identical(spicy:::spicy_glm_exp_header("gamma", "log"), "MR")
})


test_that("Bayesian titles are link-aware (CI-runnable)", {
  expect_identical(
    spicy:::.stan_family_title(list(family = "binomial", link = "probit")),
    "probit"
  )
  expect_identical(
    spicy:::.stan_family_title(list(family = "bernoulli", link = "logit")),
    "logistic"
  )
  expect_identical(
    spicy:::.stan_family_title(list(family = "binomial", link = "cloglog")),
    "complementary log-log"
  )
})


test_that("loo tokens without the loo package are refused upfront (CI-runnable)", {
  fake_bayes <- structure(list(), class = c("stanreg", "glm", "lm"))
  testthat::local_mocked_bindings(
    spicy_pkg_available = function(pkg) !identical(pkg, "loo"),
    .package = "spicy"
  )
  expect_error(
    spicy:::validate_class_appropriate_tokens(
      list(fake_bayes),
      character(0),
      c("nobs", "elpd_loo")
    ),
    "requires the 'loo' package",
    class = "spicy_missing_pkg"
  )
  # r2_bayes does not need loo and still passes this gate.
  expect_no_error(
    spicy:::validate_class_appropriate_tokens(
      list(fake_bayes),
      character(0),
      c("nobs", "r2_bayes")
    )
  )
})


test_that("a brms design is read by insight 1.8.0 or later", {
  skip_on_cran()
  skip_if_not_installed("insight")
  # A brmsfit whose recovered design matrix lacks the column of an
  # interaction: insight 1.7.0 left it out, 1.8.0 rebuilds it (measured
  # 2026-12-17 on a refitted model, dev/decisions/2026-12-17-refus.md).
  # The floor of insight is 1.8.0: an older one is refused at the door,
  # with both versions, before the design is read.
  fake <- structure(list(), class = "brmsfit")
  mm <- cbind("(Intercept)" = 1, x = c(0.1, 0.4, 0.9))
  local_mocked_bindings(
    get_modelmatrix = function(x, ...) mm,
    .package = "insight"
  )
  local_mocked_bindings(.brms_factor_design_cols = function(fit, mm) integer(0))
  insight_at <- function(v) {
    function(pkg) {
      if (identical(pkg, "insight")) {
        as.package_version(v)
      } else {
        as.package_version(getNamespaceVersion(pkg))
      }
    }
  }
  call <- function() {
    spicy:::.stan_beta_scale_factors(
      fake,
      c("(Intercept)", "x", "x:z"),
      "posthoc"
    )
  }
  local_mocked_bindings(spicy_pkg_version = insight_at("1.7.0"))
  err <- expect_error(call(), class = "spicy_outdated_pkg")
  expect_match(
    conditionMessage(err),
    paste0(
      "Standardized coefficients for a brmsfit requires insight >= 1.8.0; ",
      "1.7.0 is installed."
    ),
    fixed = TRUE
  )
  # At the floor, a column that is still missing is refused for itself.
  local_mocked_bindings(spicy_pkg_version = insight_at("1.8.0"))
  err <- expect_error(call(), class = "spicy_unsupported_standardized")
  expect_match(conditionMessage(err), "does not carry column", fixed = TRUE)
  expect_no_match(conditionMessage(err), "insight 1.8.0", fixed = TRUE)
})


test_that("ci_method = 'hdi' reaches the random-effects block", {
  fit <- .tiny_stan_glmer()
  dr <- posterior::as_draws_matrix(fit)
  sd_draws <- sqrt(pmax(
    as.numeric(dr[, "Sigma[region:(Intercept),(Intercept)]"]),
    0
  ))
  h <- spicy:::.hdi_interval(sd_draws, 0.95)
  fr_hdi <- as_regression_frame(fit, ci_method = "hdi")
  vc <- fr_hdi$info$random_effects$variance_components
  i <- which(vc$group == "region")[1L]
  # Storage contract: bounds squared onto the variance scale; the
  # display sqrt-transforms back, so the rendered SD interval is the
  # HDI of the sigma draws exactly.
  expect_equal(vc$ci_lower[i], h[1]^2, tolerance = 1e-10)
  expect_equal(vc$ci_upper[i], h[2]^2, tolerance = 1e-10)
  # ... and differs from the equal-tailed default.
  fr_eti <- as_regression_frame(fit)
  vce <- fr_eti$info$random_effects$variance_components
  expect_false(isTRUE(all.equal(vc$ci_lower[i], vce$ci_lower[i])))
})


test_that("nested grouping factors keep their variance rows (stanreg)", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  set.seed(9)
  d <- data.frame(
    g1 = factor(rep(letters[1:4], each = 12)),
    g2 = factor(rep(1:3, times = 16)),
    x = rnorm(48)
  )
  d$y <- rnorm(48) + as.numeric(d$g1)
  # stan_glmer, not stan_lmer (see the Pareto-k test note).
  fit <- suppressWarnings(rstanarm::stan_glmer(
    y ~ x + (1 | g1 / g2),
    data = d,
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 9
  ))
  re <- suppressWarnings(
    spicy:::.stan_random_effects(fit, "stanreg", 0.95)
  )
  groups <- unique(re$variance_components$group)
  # lme4 names the nested factor "g2:g1": both components must be
  # present (the first-colon parser silently dropped "g2:g1").
  expect_true("g2:g1" %in% groups)
  expect_true("g1" %in% groups)
})


test_that("mixed-table loo note keeps its Model prefix", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("loo")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(
      list(G = gf, B = fit),
      show_fit_stats = c("nobs", "elpd_loo")
    )))),
    collapse = "\n"
  )
  # Named models: the loo attribution cites the spanner label.
  expect_match(out, "B: predictive accuracy by PSIS-LOO", fixed = TRUE)
})


test_that("a Bayesian probit is titled probit, not logistic", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(link = "probit"),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 2
  ))
  out <- paste(
    capture.output(print(suppressWarnings(
      table_regression(fit)
    ))),
    collapse = "\n"
  )
  expect_match(out, "Bayesian probit regression", fixed = TRUE)
  expect_false(grepl("Bayesian logistic regression", out, fixed = TRUE))
  expect_no_match(out, "\\((glmmTMB|nlme|rms|mlogit|stanreg|brmsfit)\\)")
})


test_that("structured outputs carry the CrI / HDI interval label", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  st <- as_structured(suppressWarnings(table_regression(
    fit,
    show_columns = c("b", "ci")
  )))
  labs <- vapply(st$ci_pairs, function(p) p$label, character(1))
  expect_true(all(labs == "95% CrI"))
  st_h <- as_structured(suppressWarnings(table_regression(
    fit,
    show_columns = c("b", "ci"),
    ci_method = "hdi"
  )))
  labs_h <- vapply(st_h$ci_pairs, function(p) p$label, character(1))
  expect_true(all(labs_h == "95% HDI"))
})


test_that("the Bayesian footer and interval header follow the language", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("loo")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  withr::local_options(spicy.language = "fr")
  w <- character(0)
  tbl <- withCallingHandlers(
    table_regression(fit, show_fit_stats = c("nobs", "elpd_loo", "waic")),
    warning = function(ww) {
      w <<- c(w, conditionMessage(ww))
      invokeRestart("muffleWarning")
    }
  )
  # The general note is one paragraph: its sentences are found in it.
  note <- attr(tbl, "note")
  expect_match(
    note,
    paste0(
      "Erreurs standards\u00A0: MAD SD a posteriori (\u00E9cart absolu ",
      "m\u00E9dian mis \u00E0 l'\u00E9chelle)."
    ),
    fixed = TRUE
  )
  expect_match(
    note,
    nb("Performance pr\u00E9dictive par PSIS-LOO / WAIC\u00A0; ES(ELPD) = "),
    fixed = TRUE
  )
  # 1 chain x 400 iterations: the ESS guard fires, as in the English
  # guard test above: its two sentences, up to the reference.
  conv <- regmatches(
    note,
    gregexpr(
      paste0(
        "Diagnostics de l'\u00E9chantillonneur\u00A0: .*?",
        "\\(Vehtari et al\\. 2021\\)\\."
      ),
      note,
      perl = TRUE
    )
  )[[1L]]
  expect_length(conv, 1L)
  expect_match(conv, nb("ESS min. = [0-9]+ \\(cible > 400\\)"))
  expect_match(conv, "(Vehtari et al. 2021).", fixed = TRUE)
  # The condition stays English; the note it accompanies does not.
  expect_true(any(grepl(
    "shows sampler problems -- Sampler diagnostics: ",
    w,
    fixed = TRUE
  )))
  # The credible interval reads "ICr" (decision 53); its name stays English.
  expect_identical(
    vapply(as_structured(tbl)$ci_pairs, `[[`, character(1), "label"),
    "ICr \u00E0 95\u00A0%"
  )
  expect_true("95% CrI" %in% names(tbl))
  expect_true(all(
    c("95% CrI LL", "95% CrI UL") %in% names(as.data.frame(tbl))
  ))
  # The model is named in French, in the title and in the first sentence
  # of the note -- the method only, never the engine that sampled it.
  expect_identical(
    attr(tbl, "title"),
    "R\u00e9gression logistique bay\u00e9sienne\u00a0: am"
  )
  expect_true(startsWith(
    note,
    "Note. R\u00e9gression logistique bay\u00e9sienne."
  ))
  expect_no_match(
    attr(tbl, "title"),
    "\\((glmmTMB|nlme|rms|mlogit|stanreg|brmsfit)\\)"
  )
})


# ---- MCSE column (Bayesian Workflow sec. 11.6) ------------------------------

test_that("the mcse column matches posterior::mcse_median, exp included", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  dr <- posterior::as_draws_array(fit)
  fr <- as_regression_frame(fit)
  i <- fr$coefs$term == "wt"
  oracle <- posterior::mcse_median(
    posterior::subset_draws(dr, variable = "wt")
  )
  expect_equal(fr$coefs$mcse[i], unname(oracle), tolerance = 1e-10)
  # Under exponentiate the MCSE is recomputed on the exp draws (the
  # median MCSE is not transformation-invariant).
  fr_exp <- suppressWarnings(as_regression_frame(fit, exponentiate = TRUE))
  oracle_exp <- posterior::mcse_median(
    exp(posterior::subset_draws(dr, variable = "wt"))
  )
  expect_equal(fr_exp$coefs$mcse[i], unname(oracle_exp), tolerance = 1e-10)
  expect_false(isTRUE(all.equal(fr$coefs$mcse[i], fr_exp$coefs$mcse[i])))
  # Rendering: MCSE header + the footer abbreviation key.
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(
      fit,
      show_columns = c("b", "ci", "mcse")
    )))),
    collapse = "\n"
  )
  expect_match(out, "MCSE", fixed = TRUE)
  expect_match(
    out,
    nb("MCSE = Monte Carlo standard error of the posterior median"),
    fixed = TRUE
  )
  # All-Bayesian only, same gate as rhat/ess.
  expect_error(
    table_regression(
      stats::lm(mpg ~ wt, mtcars),
      show_columns = c("b", "mcse")
    ),
    class = "spicy_invalid_input"
  )
})


# ---- Draws-native Bayesian AME (finding M2 resolved) ------------------------

test_that("Bayesian AME summarizes the avg_slopes draws exactly", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  skip_if_not_installed("marginaleffects")
  # marginaleffects' stanreg prediction path needs collapse (absent
  # from bare CI libraries, hence Suggests).
  skip_if_not_installed("collapse")
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt + cyl_f,
    data = d,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  s <- suppressWarnings(marginaleffects::avg_slopes(fit, conf_level = 0.95))
  pdr <- marginaleffects::posterior_draws(s)
  dw <- pdr$draw[pdr$term == "wt"]
  fr <- suppressWarnings(as_regression_frame(
    fit,
    show_columns = c("b", "ame", "ame_se", "ame_ci")
  ))
  a <- fr$coefs[fr$coefs$estimate_type == "ame" & fr$coefs$term == "wt", ]
  expect_equal(a$estimate, stats::median(dw), tolerance = 1e-10)
  expect_equal(a$std_error, stats::mad(dw), tolerance = 1e-10)
  expect_equal(
    a$ci_lower,
    unname(stats::quantile(dw, 0.025)),
    tolerance = 1e-10
  )
  expect_equal(
    a$ci_upper,
    unname(stats::quantile(dw, 0.975)),
    tolerance = 1e-10
  )
  # No test, no p, no df: the cells dash like the p column.
  expect_true(is.na(a$statistic) && is.na(a$p_value))
  expect_true(is.na(a$test_type) && is.na(a$df))
  # Factor contrasts ride through (one AME row per non-reference level).
  a6 <- fr$coefs[
    fr$coefs$estimate_type == "ame" &
      fr$coefs$term == "cyl_f6",
  ]
  d6 <- pdr$draw[pdr$contrast == "6 - 4"]
  expect_equal(a6$estimate, stats::median(d6), tolerance = 1e-10)
  # HDI flavor: recomputed on the AME draws, distinct from the ETI.
  fr_h <- suppressWarnings(as_regression_frame(
    fit,
    ci_method = "hdi",
    show_columns = c("b", "ame", "ame_ci")
  ))
  ah <- fr_h$coefs[
    fr_h$coefs$estimate_type == "ame" &
      fr_h$coefs$term == "wt",
  ]
  hh <- spicy:::.hdi_interval(dw, 0.95)
  expect_equal(c(ah$ci_lower, ah$ci_upper), hh, tolerance = 1e-10)
  expect_false(isTRUE(all.equal(ah$ci_lower, a$ci_lower)))
})


test_that("Bayesian AME gates: ame_p refused all-Bayes, dashes mixed", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("collapse")
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt,
    data = mtcars,
    family = binomial(),
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  expect_error(
    table_regression(fit, show_columns = c("b", "ame", "ame_p")),
    class = "spicy_invalid_input"
  )
  # all_ame expands without ame_p for an all-Bayesian table.
  out <- paste(
    capture.output(print(suppressWarnings(
      table_regression(fit, show_columns = "all_ame")
    ))),
    collapse = "\n"
  )
  expect_match(out, "AME", fixed = TRUE)
  expect_match(out, nb("AME = average marginal effect"), fixed = TRUE)
  # Mixed table: shared ame_p column, dash on the Bayesian side.
  gf <- glm(am ~ wt, data = mtcars, family = binomial)
  outm <- paste(
    capture.output(print(suppressWarnings(table_regression(
      list(G = gf, B = fit),
      show_columns = c("b", "ame", "ame_p")
    )))),
    collapse = "\n"
  )
  expect_match(outm, "AME", fixed = TRUE)
})


# ---- Draws-native standardized betas (posthoc / basic / smart) --------------

test_that("Bayesian beta is an exact affine rescale (effectsize oracle)", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  skip_if_not_installed("effectsize")
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  d$am_b <- d$am
  fit <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + am_b + cyl_f,
    data = d,
    iter = 600,
    chains = 1,
    refresh = 0,
    seed = 1
  ))
  fr <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "posthoc",
    show_columns = c("b", "beta")
  ))
  bt <- fr$coefs[fr$coefs$estimate_type == "beta" & !fr$coefs$is_ref, ]
  es <- as.data.frame(suppressWarnings(
    effectsize::standardize_parameters(fit, method = "posthoc")
  ))
  es_col <- if ("Std_Median" %in% names(es)) {
    "Std_Median"
  } else {
    "Std_Coefficient"
  }
  for (tm in c("wt", "am_b", "cyl_f6", "cyl_f8")) {
    expect_equal(
      bt$estimate[bt$term == tm],
      es[[es_col]][es$Parameter == tm],
      tolerance = 1e-6,
      info = tm
    )
  }
  # Same affine map on the same draws: MAD SD and CrI scale by the
  # identical ratio (pinned against the frame's own B rows).
  bB <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  r_wt <- stats::sd(d$wt) / stats::sd(d$mpg)
  i <- bt$term == "wt"
  j <- bB$term == "wt"
  expect_equal(bt$estimate[i], bB$estimate[j] * r_wt, tolerance = 1e-10)
  expect_equal(bt$std_error[i], bB$std_error[j] * r_wt, tolerance = 1e-10)
  expect_equal(bt$ci_lower[i], bB$ci_lower[j] * r_wt, tolerance = 1e-10)
  # Factor dummies stay UNSCALED under posthoc (1/sd(y)) -- the one
  # flavor where the factor routing differs from the column-SD rule.
  # Regression guard: stanreg carries no $xlevels, so factor detection
  # must go through the .getXlevels rebuild (2026-07 review finding).
  expect_equal(
    bt$estimate[bt$term == "cyl_f6"],
    bB$estimate[bB$term == "cyl_f6"] / stats::sd(d$mpg),
    tolerance = 1e-10
  )
  # Intercept beta is NA; diagnostics stay B-only; no test/p on beta.
  expect_true(is.na(fr$coefs$estimate[
    fr$coefs$estimate_type == "beta" &
      fr$coefs$term == "(Intercept)"
  ]))
  expect_true(all(is.na(bt$p_value)) && all(is.na(bt$statistic)))
  expect_true(all(is.na(bt$mcse)) && all(is.na(bt$rhat)))
  # Beta reference placeholder mirrors the B one (en-dash parity).
  ref_beta <- fr$coefs[
    fr$coefs$estimate_type == "beta" &
      (fr$coefs$is_ref %in% TRUE),
  ]
  expect_identical(nrow(ref_beta), 1L)
  # basic: factor dummies scaled by their column SD too.
  fr_b <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "basic",
    show_columns = c("b", "beta")
  ))
  bt_b <- fr_b$coefs[
    fr_b$coefs$estimate_type == "beta" &
      !fr_b$coefs$is_ref,
  ]
  es_b <- as.data.frame(suppressWarnings(
    effectsize::standardize_parameters(fit, method = "basic")
  ))
  expect_equal(
    bt_b$estimate[bt_b$term == "cyl_f6"],
    es_b[[es_col]][es_b$Parameter == "cyl_f6"],
    tolerance = 1e-6
  )
  # smart: continuous x 2sd, binary numerics and dummies raw (all
  # over sd(y)) -- pinned algebraically (effectsize's two_sd variant
  # 2-SD-scales binary NUMERIC predictors, where Gelman leaves them
  # raw; it agrees on continuous predictors and factor dummies).
  fr_s <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "smart",
    show_columns = c("b", "beta")
  ))
  bt_s <- fr_s$coefs[
    fr_s$coefs$estimate_type == "beta" &
      !fr_s$coefs$is_ref,
  ]
  bB_s <- fr_s$coefs[
    fr_s$coefs$estimate_type == "B" &
      !fr_s$coefs$is_ref,
  ]
  sdy <- stats::sd(d$mpg)
  expect_equal(
    bt_s$estimate[bt_s$term == "wt"],
    bB_s$estimate[bB_s$term == "wt"] * 2 * stats::sd(d$wt) / sdy,
    tolerance = 1e-10
  )
  expect_equal(
    bt_s$estimate[bt_s$term == "am_b"],
    bB_s$estimate[bB_s$term == "am_b"] / sdy,
    tolerance = 1e-10
  )
  expect_equal(
    bt_s$estimate[bt_s$term == "cyl_f6"],
    bB_s$estimate[bB_s$term == "cyl_f6"] / sdy,
    tolerance = 1e-10
  )
  # Inline factor() terms are detected too: the xlevels rebuild is
  # keyed by term label (stats::.getXlevels), not by data column.
  fit_i <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ factor(cyl),
    data = d,
    iter = 400,
    chains = 1,
    refresh = 0,
    seed = 4
  ))
  fr_i <- suppressWarnings(as_regression_frame(
    fit_i,
    standardized = "posthoc",
    show_columns = c("b", "beta")
  ))
  bt_i <- fr_i$coefs[
    fr_i$coefs$estimate_type == "beta" &
      !fr_i$coefs$is_ref,
  ]
  bB_i <- fr_i$coefs[
    fr_i$coefs$estimate_type == "B" &
      !fr_i$coefs$is_ref,
  ]
  expect_equal(
    bt_i$estimate[bt_i$term == "factor(cyl)6"],
    bB_i$estimate[bB_i$term == "factor(cyl)6"] / sdy,
    tolerance = 1e-10
  )
})


test_that("Bayesian beta: glm convention, exp/HDI interplay, refusals", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  fit <- suppressWarnings(rstanarm::stan_glm(
    am ~ wt + cyl_f,
    data = d,
    family = binomial(),
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 2
  ))
  # Non-Gaussian: x-only standardization on the link scale (the
  # frequentist glm convention, sd_y_div = 1).
  fr <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "posthoc",
    show_columns = c("b", "beta")
  ))
  bt <- fr$coefs[fr$coefs$estimate_type == "beta" & !fr$coefs$is_ref, ]
  bB <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  expect_equal(
    bt$estimate[bt$term == "wt"],
    bB$estimate[bB$term == "wt"] * stats::sd(d$wt),
    tolerance = 1e-10
  )
  # Beta stays on the LINK scale under exponentiate.
  fr_e <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "posthoc",
    exponentiate = TRUE,
    show_columns = c("b", "beta")
  ))
  bt_e <- fr_e$coefs[
    fr_e$coefs$estimate_type == "beta" &
      !fr_e$coefs$is_ref,
  ]
  expect_equal(
    bt_e$estimate[bt_e$term == "wt"],
    bt$estimate[bt$term == "wt"],
    tolerance = 1e-10
  )
  # The table heads them so, and tidy() says that they are not exponentiated.
  tab <- suppressWarnings(table_regression(
    fit,
    standardized = "posthoc",
    exponentiate = TRUE,
    show_columns = c("b", "beta")
  ))
  expect_true(all(c("OR", "\u03b2") %in% names(as.data.frame(tab))))
  td <- broom::tidy(tab)
  expect_true(any(td$estimate_type == "beta"))
  expect_false(any(td$exponentiated[td$estimate_type == "beta"]))
  # HDI bounds scale by the same ratio (affine maps preserve the HDI).
  fr_h <- suppressWarnings(as_regression_frame(
    fit,
    standardized = "posthoc",
    ci_method = "hdi",
    show_columns = c("b", "beta")
  ))
  bt_h <- fr_h$coefs[
    fr_h$coefs$estimate_type == "beta" &
      !fr_h$coefs$is_ref,
  ]
  bB_h <- fr_h$coefs[
    fr_h$coefs$estimate_type == "B" &
      !fr_h$coefs$is_ref,
  ]
  expect_equal(
    bt_h$ci_lower[bt_h$term == "wt"],
    bB_h$ci_lower[bB_h$term == "wt"] * stats::sd(d$wt),
    tolerance = 1e-10
  )
  # refit / pseudo refused with the Bayesian rationale.
  expect_error(
    table_regression(fit, standardized = "refit"),
    "re-run the MCMC sampler",
    class = "spicy_unsupported_standardized"
  )
  expect_error(
    table_regression(fit, standardized = "pseudo"),
    "varies per posterior draw",
    class = "spicy_unsupported_standardized"
  )
  # Mixed lm + stan: shared beta column renders for both engines.
  lm1 <- lm(mpg ~ wt + cyl_f, data = d)
  fg <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + cyl_f,
    data = d,
    iter = 500,
    chains = 1,
    refresh = 0,
    seed = 3
  ))
  out <- paste(
    capture.output(print(suppressWarnings(table_regression(
      list(F = lm1, B = fg),
      standardized = "posthoc",
      show_columns = c("b", "beta")
    )))),
    collapse = "\n"
  )
  expect_match(out, "standardized coefficient", fixed = TRUE)
})


test_that("diagnostic columns keep their conventions in every engine", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  set.seed(1)
  f <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    chains = 2,
    iter = 1000,
    refresh = 0
  ))
  cols <- c("b", "pd", "rhat", "mcse", "ess_bulk")
  out_c <- capture.output(print(suppressWarnings(
    table_regression(f, show_columns = cols)
  )))
  wt_c <- grep("^ wt", out_c, value = TRUE)
  # pd: p-column style (3 decimals, APA leading-zero drop) -- its
  # information lives between .95 and 1, where 2 decimals are blind.
  expect_match(wt_c, "(^|\\s)(1\\.000|\\.[0-9]{3})(\\s|$)")
  # R-hat: 3 decimals (the 1.01 convergence target needs them).
  expect_match(wt_c, "1\\.[0-9]{3}")
  # Rich engines must render the SAME strings: no 2-decimal R-hat,
  # no "959.60" ESS, no fixed-decimal MCSE (2026-07 review of the
  # structured precision map). Every diagnostic token of the console
  # row must appear verbatim in the tinytable output.
  skip_if_not_installed("tinytable")
  # tinytable's print shows in the viewer when interactive; the
  # console assertions above already ran, only this capture needs the
  # non-interactive session.
  skip_if(interactive(), "console print needs a non-interactive session")
  tt <- suppressWarnings(table_regression(
    f,
    show_columns = cols,
    output = "tinytable"
  ))
  out_t <- paste(capture.output(print(tt)), collapse = "\n")
  toks <- strsplit(sub(".*│", "", wt_c), "\\s+")[[1]]
  toks <- toks[nzchar(toks)]
  for (tk in toks) {
    expect_match(out_t, tk, fixed = TRUE)
  }
})


test_that("brmsfit refuses standardized upfront (no design metadata)", {
  skip_if_not_installed("brms")
  # The gate fires before any draws work, so a class-only mock keeps
  # this on CI (no local Stan fixture needed). It also fires BEFORE
  # the shared refit / pseudo gate, whose hint would otherwise
  # recommend the algebraic flavors this class refuses.
  mock <- structure(list(algorithm = "sampling"), class = "brmsfit")
  for (std in c("posthoc", "basic", "smart", "refit", "pseudo")) {
    expect_error(
      as_regression_frame(mock, standardized = std),
      "not available for `brmsfit`",
      class = "spicy_unsupported_standardized"
    )
  }
})


test_that("the brms beta scope predicate reads formulas, not draws", {
  skip_if_not_installed("brms")
  # Formula-level scoping is CI-runnable: no sampling involved.
  mk <- function(f) {
    structure(
      list(
        algorithm = "sampling",
        formula = brms::bf(f),
        data = data.frame(y = 1, x = 1, g = 1)
      ),
      class = "brmsfit"
    )
  }
  expect_identical(spicy:::.brms_beta_scope(mk(y ~ x)), "ok")
  expect_identical(spicy:::.brms_beta_scope(mk(y ~ x + (1 | g))), "multilevel")
  expect_identical(spicy:::.brms_beta_scope(mk(y ~ mo(x))), "special")
  expect_identical(spicy:::.brms_beta_scope(mk(y ~ s(x))), "special")
  m2 <- structure(
    list(algorithm = "sampling", formula = brms::bf(y ~ x, sigma ~ x)),
    class = "brmsfit"
  )
  expect_identical(spicy:::.brms_beta_scope(m2), "distributional")
  # A bare class-only mock reaches "unrecoverable" cleanly -- the CI
  # refusal tests depend on this never erroring internally.
  expect_identical(
    spicy:::.brms_beta_scope(
      structure(list(algorithm = "sampling"), class = "brmsfit")
    ),
    "unrecoverable"
  )
})


test_that("brms factor design columns and their algebra need no fit", {
  skip_if_not_installed("brms")
  # .brms_factor_design_cols() reads the formula / data pair and the
  # design matrix's assign attribute, so its rule -- and the scale
  # factors it feeds -- are CI-testable without sampling.
  set.seed(1)
  d <- data.frame(
    y = stats::rnorm(12),
    x = stats::rnorm(12),
    g = factor(rep(c("a", "b", "c"), 4)),
    cyl = rep(c(4, 6, 8), 4)
  )
  mk <- function(f) {
    structure(
      list(algorithm = "sampling", formula = brms::bf(f), data = d),
      class = "brmsfit"
    )
  }
  design <- function(fit) {
    tt <- stats::delete.response(stats::terms(stats::formula(fit)$formula))
    stats::model.matrix(tt, data = stats::model.frame(tt, data = d))
  }
  # A pre-made factor: both treatment dummies are factor columns.
  fit_g <- mk(y ~ x + g)
  mm_g <- design(fit_g)
  expect_identical(
    colnames(mm_g)[spicy:::.brms_factor_design_cols(fit_g, mm_g)],
    c("gb", "gc")
  )
  # An inline factor() term is materialized by the model frame, so its
  # dummies are caught too -- brms carries no $xlevels to consult.
  fit_i <- mk(y ~ x + factor(cyl))
  mm_i <- design(fit_i)
  expect_identical(
    colnames(mm_i)[spicy:::.brms_factor_design_cols(fit_i, mm_i)],
    c("factor(cyl)6", "factor(cyl)8")
  )
  # Interaction columns are not pure factor main effects.
  fit_x <- mk(y ~ x * g)
  mm_x <- design(fit_x)
  expect_identical(
    colnames(mm_x)[spicy:::.brms_factor_design_cols(fit_x, mm_x)],
    c("gb", "gc")
  )
  # A design with no factor at all.
  fit_n <- mk(y ~ x)
  expect_identical(
    spicy:::.brms_factor_design_cols(fit_n, design(fit_n)),
    integer(0)
  )
  # The algebra those columns feed: the continuous input is sd-scaled,
  # the dummies are left raw under the "posthoc" convention.
  sf <- spicy:::.algebraic_scale_factors(
    mm_i,
    spicy:::.brms_factor_design_cols(fit_i, mm_i),
    factor_treatment = "unscaled",
    input_scaling = "sd",
    sd_y_div = stats::sd(d$y)
  )
  expect_equal(
    unname(sf[["x"]]),
    stats::sd(d$x) / stats::sd(d$y),
    tolerance = 1e-12
  )
  expect_equal(
    unname(sf[["factor(cyl)6"]]),
    1 / stats::sd(d$y),
    tolerance = 1e-12
  )
})


test_that("brmsfit algebraic betas: engine-invariant, oracle-exact", {
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  skip_if_not_installed("insight")
  skip_if_not_installed("effectsize")
  d <- lme4::sleepstudy
  d$grp <- factor(rep(c("a", "b", "c"), 60))
  set.seed(1)
  bf_fit <- suppressWarnings(brms::brm(
    Reaction ~ Days + grp,
    data = d,
    chains = 1,
    iter = 600,
    refresh = 0,
    silent = 2,
    backend = "rstan"
  ))
  fr <- suppressWarnings(as_regression_frame(
    bf_fit,
    standardized = "posthoc",
    show_columns = c("b", "beta")
  ))
  bt <- fr$coefs[fr$coefs$estimate_type == "beta" & !fr$coefs$is_ref, ]
  bB <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  sdy <- stats::sd(d$Reaction)
  # Algebra pins: continuous sd-scaled, factor dummy unscaled.
  expect_equal(
    bt$estimate[bt$term == "Days"],
    bB$estimate[bB$term == "Days"] * stats::sd(d$Days) / sdy,
    tolerance = 1e-10
  )
  expect_equal(
    bt$estimate[bt$term == "grpb"],
    bB$estimate[bB$term == "grpb"] / sdy,
    tolerance = 1e-10
  )
  expect_true(fr$info$supports$standardise_algebraic)
  # effectsize is the oracle for "basic" (its brms "posthoc" leaves
  # continuous draws unscaled -- inconsistent with its own stanreg
  # posthoc on the identical model; upstream report drafted in
  # dev/upstream/parameters-standardize-posthoc-brmsfit.md).
  fr_b <- suppressWarnings(as_regression_frame(
    bf_fit,
    standardized = "basic",
    show_columns = c("b", "beta")
  ))
  bt_b <- fr_b$coefs[
    fr_b$coefs$estimate_type == "beta" &
      !fr_b$coefs$is_ref,
  ]
  es <- as.data.frame(suppressWarnings(
    effectsize::standardize_parameters(bf_fit, method = "basic")
  ))
  es <- es[es$Component == "conditional", ]
  esc <- if ("Std_Median" %in% names(es)) {
    "Std_Median"
  } else {
    "Std_Coefficient"
  }
  for (tm in c("Days", "grpb", "grpc")) {
    expect_equal(
      bt_b$estimate[bt_b$term == tm],
      es[[esc]][es$Parameter == paste0("b_", tm)],
      tolerance = 1e-6,
      info = tm
    )
  }
  # Engine invariance: the same model through rstanarm carries the
  # SAME scale factor (beta / B ratio), sampling noise aside.
  set.seed(1)
  sf_fit <- suppressWarnings(rstanarm::stan_glm(
    Reaction ~ Days + grp,
    data = d,
    chains = 1,
    iter = 600,
    refresh = 0
  ))
  fr_s <- suppressWarnings(as_regression_frame(
    sf_fit,
    standardized = "posthoc",
    show_columns = c("b", "beta")
  ))
  bts <- fr_s$coefs[
    fr_s$coefs$estimate_type == "beta" &
      !fr_s$coefs$is_ref,
  ]
  bBs <- fr_s$coefs[
    fr_s$coefs$estimate_type == "B" &
      !fr_s$coefs$is_ref,
  ]
  expect_equal(
    bt$estimate[bt$term == "Days"] /
      bB$estimate[bB$term == "Days"],
    bts$estimate[bts$term == "Days"] /
      bBs$estimate[bBs$term == "Days"],
    tolerance = 1e-10
  )
  # The two design-recovery refusals of the brms beta path, exercised
  # on this in-scope fixture: both fire only after the design matrix
  # has been rebuilt, so a class-only mock cannot reach them (it stops
  # at the earlier "could not be recovered" gate).
  # A coefficient the recovered design matrix does not carry refuses
  # instead of silently en-dashing the whole beta column.
  expect_error(
    spicy:::.stan_beta_scale_factors(
      bf_fit,
      c("(Intercept)", "Days", "zzz"),
      "posthoc"
    ),
    "does not carry column",
    class = "spicy_unsupported_standardized"
  )
  # A gaussian fit whose response is not numeric refuses instead of
  # falling back to sd_y_div = 1, which would inflate every beta by
  # sd(y) (the 2026-07-19 review finding).
  bf_chr <- bf_fit
  bf_chr$data$Reaction <- as.character(seq_len(nrow(bf_chr$data)))
  expect_error(
    suppressWarnings(as_regression_frame(bf_chr, standardized = "posthoc")),
    "numeric response",
    class = "spicy_unsupported_standardized"
  )
})


test_that("brmsfit out-of-scope fits refuse standardized with the reason", {
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("posterior")
  d <- lme4::sleepstudy
  set.seed(2)
  fm <- suppressWarnings(brms::brm(
    Reaction ~ Days + (1 | Subject),
    data = d,
    chains = 1,
    iter = 400,
    refresh = 0,
    silent = 2,
    backend = "rstan"
  ))
  expect_error(
    as_regression_frame(fm, standardized = "posthoc"),
    "multilevel",
    class = "spicy_unsupported_standardized"
  )
  # refit hits the scope gate FIRST (no two-step dead end via the
  # shared hint recommending flavors this fit refuses).
  expect_error(
    as_regression_frame(fm, standardized = "refit"),
    "multilevel",
    class = "spicy_unsupported_standardized"
  )
  fr <- suppressWarnings(as_regression_frame(fm))
  expect_false(isTRUE(fr$info$supports$standardise_algebraic))
})


test_that("multilevel and non-GLM stanreg fits refuse standardized", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit_m <- suppressWarnings(rstanarm::stan_glmer(
    mpg ~ wt + (1 | gear),
    data = mtcars,
    iter = 300,
    chains = 1,
    refresh = 0,
    seed = 5
  ))
  for (std in c("posthoc", "refit")) {
    # refit included on purpose: the scope gate must fire before the
    # shared refit hint, which recommends flavors this fit refuses.
    expect_error(
      as_regression_frame(fit_m, standardized = std),
      "multilevel",
      class = "spicy_unsupported_standardized"
    )
  }
  # standardized = "none" still renders (scope gate is beta-only).
  fr <- suppressWarnings(as_regression_frame(fit_m))
  expect_false(isTRUE(fr$info$supports$standardise_algebraic))
  fit_p <- suppressWarnings(rstanarm::stan_polr(
    factor(cyl) ~ wt,
    data = mtcars,
    prior = rstanarm::R2(0.3, what = "mean"),
    iter = 300,
    chains = 1,
    refresh = 0,
    seed = 6
  ))
  expect_error(
    as_regression_frame(fit_p, standardized = "posthoc"),
    "subclass `polr`",
    class = "spicy_unsupported_standardized"
  )
})


# Phase 3 matrix – vignettes-news:bayes-diagnostics-guard (clean half)
# and vignettes-news:bayes-tidy-na-p (lot T4)

test_that("a converged fit prints no diagnostics footer and fires no guard warning", {
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("posterior")
  fit <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    iter = 1000,
    chains = 2,
    refresh = 0,
    seed = 123
  ))
  warned <- FALSE
  tbl <- withCallingHandlers(
    table_regression(fit),
    spicy_bayes_diagnostics = function(w) {
      warned <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  expect_false(warned)
  out <- paste(capture.output(print(tbl)), collapse = "\n")
  expect_false(grepl("Sampler diagnostics", out, fixed = TRUE))

  # tidy() on the same table: estimate = posterior median, std.error =
  # MAD SD, credible bounds; p.value, statistic, and df are all NA.
  skip_if_not_installed("broom")
  td <- broom::tidy(tbl)
  expect_true(all(is.na(td$p.value)))
  expect_true(all(is.na(td$statistic)))
  expect_true(all(is.na(td$df)))
  dr <- as.matrix(fit)
  expect_equal(
    td$estimate[td$term == "wt"],
    median(dr[, "wt"]),
    tolerance = 1e-10
  )
  expect_equal(
    td$std.error[td$term == "wt"],
    stats::mad(dr[, "wt"]),
    tolerance = 1e-10
  )
  expect_equal(
    td$conf.low[td$term == "wt"],
    unname(stats::quantile(dr[, "wt"], 0.025)),
    tolerance = 1e-10
  )
})
