# RMST-difference and risk-difference columns for coxph fits
# (survival phase lot 2; spec dev/survival_estimands_spec.md): native
# g-computation + bootstrap SEs.
#
# Oracle provenance (constants pinned 2026-07-10, lung data with
# status recoded 0/1, complete cases on time/status/age/sex,
# coxph(Surv(time, status01) ~ age + sex)):
#   * dRMST(365) Female - Male = 38.44068
#     == adjustedCurves 0.11.4 adjusted_rmst(method = "direct") on
#     the same fit (286.4828 - 248.0422);
#   * dRisk(365) Female - Male = -0.1825651
#     == riskRegression 2026.3.11 ate(fit, treatment = "sex",
#     times = 365) g-formula difference (-0.18257).
# survRM2 is deliberately NOT an oracle: it estimates per-arm
# Kaplan-Meier RMST, a different (unconstrained) estimand from the
# model-standardized one.

.est_lung <- function() {
  d <- survival::lung
  d$sex <- factor(d$sex, levels = c(1, 2), labels = c("Male", "Female"))
  d[stats::complete.cases(d[, c("time", "status", "age", "sex")]), ]
}


test_that("point estimates match the pinned g-computation oracles", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  pts <- spicy:::.coxph_estimand_points(
    fit,
    spicy:::.coxph_estimand_data(fit),
    want_rmst = TRUE,
    want_risk = TRUE,
    tau = 365,
    at_time = 365
  )
  expect_equal(pts$rmst[pts$term == "sexFemale"], 38.44068, tolerance = 1e-6)
  expect_equal(pts$risk[pts$term == "sexFemale"], -0.1825651, tolerance = 1e-6)

  # Independent in-test recomputation of the whole pipeline (baseline
  # hazard + counterfactual linear predictors + step integral), for
  # every contrast including the continuous +1-unit one.
  bh <- survival::basehaz(fit, centered = FALSE)
  std_curve <- function(newdata) {
    elp <- exp(stats::predict(
      fit,
      newdata = newdata,
      type = "lp",
      reference = "zero"
    ))
    vapply(bh$hazard, function(h) mean(exp(-h * elp)), numeric(1))
  }
  rmst_of <- function(s) {
    keep <- bh$time <= 365
    sum(diff(c(0, bh$time[keep], 365)) * c(1, s[keep]))
  }
  d_m <- d
  d_m$sex <- factor("Male", levels = levels(d$sex))
  d_f <- d
  d_f$sex <- factor("Female", levels = levels(d$sex))
  expect_equal(
    pts$rmst[pts$term == "sexFemale"],
    rmst_of(std_curve(d_f)) - rmst_of(std_curve(d_m)),
    tolerance = 1e-10
  )
  d_p <- d
  d_p$age <- d$age + 1
  expect_equal(
    pts$rmst[pts$term == "age"],
    rmst_of(std_curve(d_p)) - rmst_of(std_curve(d)),
    tolerance = 1e-10
  )
  s_f <- std_curve(d_f)
  s_m <- std_curve(d_m)
  at <- function(s) s[findInterval(365, bh$time)]
  expect_equal(
    pts$risk[pts$term == "sexFemale"],
    (1 - at(s_f)) - (1 - at(s_m)),
    tolerance = 1e-10
  )
})


test_that("truncating the baseline grid at the horizon changes nothing", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  dat <- spicy:::.coxph_estimand_data(fit)

  # The engine as it stood before the grid was cut at max(tau, at_time):
  # the whole baseline grid, every point evaluated, the ones past the
  # horizon discarded by .step_rmst() / .step_surv_at() afterwards.
  # Rebuilt from the same helpers, so the comparison is the truncation
  # and nothing else -- and it is `identical()`, not a tolerance: a
  # point beyond the horizon cannot enter either reader, so removing it
  # is exact by construction.
  untruncated <- function(tau, at_time) {
    bl <- spicy:::.coxph_baseline(fit)
    curve_stats <- function(newdata) {
      s <- spicy:::.coxph_standardized_survival(fit, newdata, bl$H0, bl$s_idx)
      c(
        rmst = spicy:::.step_rmst(bl$times, s, tau),
        risk = 1 - spicy:::.step_surv_at(bl$times, s, at_time)
      )
    }
    spicy:::.estimand_contrast_rows(dat, c("age", "sex"), curve_stats)
  }
  shipped <- function(tau, at_time) {
    got <- spicy:::.coxph_estimand_points(
      fit,
      dat,
      want_rmst = TRUE,
      want_risk = TRUE,
      tau = tau,
      at_time = at_time
    )
    attr(got, "skipped_terms") <- NULL
    got
  }

  # (a) the horizon the fixtures use: most of the grid survives.
  expect_identical(shipped(365, 365), untruncated(365, 365))
  # (b) a low horizon: about a quarter of the grid survives.
  q1 <- unname(stats::quantile(d$time, 0.25))
  expect_identical(shipped(q1, q1), untruncated(q1, q1))
  # (c) at_time beyond tau -- the cut is at the MAX of the two, so a
  # landmark past the RMST horizon still reads the right step.
  expect_identical(shipped(200, 700), untruncated(200, 700))
  # (d) the horizon sitting exactly ON a grid point: the cut is `<=`,
  # so that point is kept and the landmark still reads it. (`<` would
  # drop it and .step_surv_at() would fall back to the previous step --
  # invisible on the RMST integral, whose last width is then 0, and
  # visible only here.)
  on_grid <- spicy:::.coxph_baseline(fit)$times[50L]
  expect_identical(shipped(on_grid, on_grid), untruncated(on_grid, on_grid))
  # (e) both horizons before the first event time: the grid empties and
  # the standardized curve is 1 throughout.
  t1 <- min(spicy:::.coxph_baseline(fit)$times)
  expect_identical(shipped(t1 / 2, t1 / 2), untruncated(t1 / 2, t1 / 2))
  expect_true(all(shipped(t1 / 2, t1 / 2)$rmst == 0))

  # Only rmst is asked for: at_time is NULL and must not enter max().
  bl <- spicy:::.coxph_baseline(fit)
  only_rmst <- spicy:::.coxph_estimand_points(
    fit,
    dat,
    want_rmst = TRUE,
    want_risk = FALSE,
    tau = 200,
    at_time = NULL
  )
  expect_identical(only_rmst$rmst, shipped(200, 700)$rmst)
  expect_true(all(is.na(only_rmst$risk)))
  # ... and symmetrically, tau = NULL with only the landmark asked for.
  only_risk <- spicy:::.coxph_estimand_points(
    fit,
    dat,
    want_rmst = FALSE,
    want_risk = TRUE,
    tau = NULL,
    at_time = 700
  )
  expect_identical(only_risk$risk, shipped(200, 700)$risk)
  expect_true(all(is.na(only_risk$rmst)))
})


test_that("the estimand rows' df parameter is inert at its Inf default", {
  skip_if_not_installed("survival")
  # (a) the arithmetic. The whole parameterization rests on qt/pt at
  # df = Inf being qnorm/pnorm to the last bit -- true, but arithmetic
  # rather than a documented guarantee, so it is pinned rather than
  # assumed. Nine coverage levels x eleven statistics, `identical()`.
  cls <- c(0.5, 0.6, 0.68, 0.75, 0.8, 0.9, 0.95, 0.99, 0.999)
  for (cl in cls) {
    expect_identical(
      stats::qt(1 - (1 - cl) / 2, df = Inf),
      stats::qnorm(0.5 + cl / 2)
    )
  }
  for (s in c(0, 1e-8, 0.001, 0.5, 1, 1.644854, 1.959964, 2.5, 3.5, 7, 40)) {
    expect_identical(
      2 * stats::pt(abs(s), df = Inf, lower.tail = FALSE),
      2 * stats::pnorm(-abs(s))
    )
  }

  # (b) the rows themselves, at the default: the normal-approximation
  # bootstrap layering, recomputed from estimate and std_error.
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  set.seed(11)
  res <- spicy:::.coxph_estimand_rows(
    fit,
    model_id = "M1",
    outcome = NA_character_,
    show_columns = c("rmst", "risk_diff"),
    tau = 365,
    at_time = 365,
    ci_level = 0.9,
    boot_n = 25
  )
  r <- res$rows[!res$rows$is_ref, ]
  z <- stats::qnorm(0.5 + 0.9 / 2)
  expect_identical(r$ci_lower, r$estimate - z * r$std_error)
  expect_identical(r$ci_upper, r$estimate + z * r$std_error)
  expect_identical(r$p_value, 2 * stats::pnorm(-abs(r$statistic)))
  expect_identical(r$df, rep(Inf, nrow(r)))
  expect_identical(unique(r$test_type), "z")
})


test_that("a finite df turns the estimand rows into a Wald-t", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  hooks <- list(
    gates_fn = spicy:::.coxph_estimand_gates,
    data_fn = spicy:::.coxph_estimand_data,
    points_fn = spicy:::.coxph_estimand_points,
    refit_fn = function(fit, dboot) {
      spicy:::.coxph_refit_on(stats::formula(fit), dboot)
    }
  )
  # Without the rows of the reference levels, which have no test.
  tested <- function(rows) rows[!rows$is_ref, ]
  run <- function(df) {
    set.seed(11)
    out <- do.call(
      spicy:::.survival_estimand_rows,
      c(
        list(
          fit = fit,
          model_id = "M1",
          show_columns = c("rmst", "risk_diff"),
          tau = 365,
          at_time = 365,
          ci_level = 0.9,
          boot_n = 25,
          df = df
        ),
        hooks
      )
    )
    tested(out$rows)
  }
  inf_rows <- run(Inf)
  t_rows <- run(12)

  # The point estimates and the bootstrap SEs are the same draw; only
  # the reference distribution moves.
  expect_identical(t_rows$estimate, inf_rows$estimate)
  expect_identical(t_rows$std_error, inf_rows$std_error)
  expect_identical(unique(t_rows$test_type), "t")
  expect_identical(t_rows$df, rep(12, nrow(t_rows)))
  crit <- stats::qt(1 - (1 - 0.9) / 2, df = 12)
  expect_identical(t_rows$ci_lower, t_rows$estimate - crit * t_rows$std_error)
  expect_identical(
    t_rows$p_value,
    2 * stats::pt(abs(t_rows$statistic), df = 12, lower.tail = FALSE)
  )
  # A t at 12 df is wider and less significant than the normal.
  expect_true(all(
    t_rows$ci_upper - t_rows$ci_lower >
      inf_rows$ci_upper -
        inf_rows$ci_lower
  ))
  expect_true(all(t_rows$p_value > inf_rows$p_value))

  # And the default is the Inf branch: the harness called through the
  # coxph entry point lands on the same rows.
  set.seed(11)
  via_coxph <- .coxph_estimand_rows(
    fit,
    model_id = "M1",
    outcome = NA_character_,
    show_columns = c("rmst", "risk_diff"),
    tau = 365,
    at_time = 365,
    ci_level = 0.9,
    boot_n = 25
  )$rows
  expect_identical(tested(via_coxph), inf_rows)
})


test_that("the standardization population can be weighted, and NULL is not", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  bl <- spicy:::.coxph_baseline(fit)

  # NULL takes the expression it always took: the plain mean over
  # subjects, recomputed here from predict() alone.
  elp <- exp(stats::predict(fit, newdata = d, type = "lp", reference = "zero"))
  expect_identical(
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL),
    vapply(bl$H0[, 1L], function(h) mean(exp(-h * elp)), numeric(1))
  )
  expect_identical(
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL, w = NULL),
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL)
  )

  # Weighted: integer weights are subject duplication, so the weighted
  # average over `d` must equal the unweighted average over the data
  # `d` expands to. That is the property a design weight has to have,
  # and it is not the formula restated.
  set.seed(4)
  w <- sample(1:4, nrow(d), replace = TRUE)
  expanded <- d[rep(seq_len(nrow(d)), w), , drop = FALSE]
  expect_equal(
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL, w = w),
    spicy:::.coxph_standardized_survival(fit, expanded, bl$H0, NULL),
    tolerance = 1e-12
  )
  # Constant weights are the unweighted average.
  expect_equal(
    spicy:::.coxph_standardized_survival(
      fit,
      d,
      bl$H0,
      NULL,
      w = rep(2, nrow(d))
    ),
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL),
    tolerance = 1e-12
  )
  # A weight that concentrates on one subject gives that subject's own
  # curve, not the sample's.
  one <- c(1, rep(0, nrow(d) - 1L))
  expect_equal(
    spicy:::.coxph_standardized_survival(fit, d, bl$H0, NULL, w = one),
    exp(-bl$H0[, 1L] * elp[[1L]]),
    tolerance = 1e-12
  )
})


test_that("the bootstrap refit carries weights through the same environment", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  f <- survival::Surv(time, status) ~ age + sex
  fit <- survival::coxph(f, data = d)

  # NULL: the call the engine has always built, with no `weights` in
  # it, and a basehaz() that resolves.
  plain <- spicy:::.coxph_refit_on(f, d)
  expect_identical(names(plain$call), c("", "formula", "data"))
  expect_identical(plain$call$data, quote(.spicy_boot_data.))
  expect_identical(unname(stats::coef(plain)), unname(stats::coef(fit)))
  expect_s3_class(survival::basehaz(plain, centered = FALSE), "data.frame")

  # Weighted: the weights are a SECOND slot in the same environment.
  # Replacing the formula's environment is the mechanism, so a weights
  # vector left in the caller's frame is invisible to coxph's own
  # model.frame(), which evaluates the extra arguments there -- see the
  # counter-witness at the end of this test.
  set.seed(5)
  w <- stats::runif(nrow(d), 0.5, 2)
  wt <- spicy:::.coxph_refit_on(f, d, wboot = w)
  expect_identical(names(wt$call), c("", "formula", "data", "weights"))
  expect_identical(wt$call$weights, quote(.spicy_boot_w.))
  ref <- survival::coxph(f, data = d, weights = w)
  expect_equal(
    unname(stats::coef(wt)),
    unname(stats::coef(ref)),
    tolerance = 1e-12
  )
  # The point of the environment: the baseline runs on the replicate.
  bh <- survival::basehaz(wt, centered = FALSE)
  expect_s3_class(bh, "data.frame")
  expect_equal(
    bh$hazard,
    survival::basehaz(ref, centered = FALSE)$hazard,
    tolerance = 1e-12
  )
  # ... and it is a different fit from the unweighted one.
  expect_false(isTRUE(all.equal(
    unname(stats::coef(wt)),
    unname(stats::coef(plain))
  )))

  # The counter-witness: the same refit with the weights left in the
  # caller's frame instead of the environment slot. coxph() evaluates
  # its extra arguments in `environment(formula)`, which the helper has
  # just replaced, so the vector is not found -- at the fit step, not
  # at the baseline step.
  local_weights_refit <- function(f, dboot) {
    env <- new.env(parent = environment(f))
    env$.spicy_boot_data. <- dboot
    wv <- stats::runif(nrow(dboot), 0.5, 2)
    f2 <- f
    environment(f2) <- env
    eval(
      substitute(
        survival::coxph(FF, data = .spicy_boot_data., weights = wv),
        list(FF = f2)
      ),
      env
    )
  }
  expect_error(local_weights_refit(f, d), "wv")
})


test_that("the step-function integral and landmark reader are exact", {
  # S = 1 on [0,2), 0.8 on [2,5), 0.5 on [5,9), 0.2 from 9.
  times <- c(2, 5, 9)
  surv <- c(0.8, 0.5, 0.2)
  expect_equal(
    spicy:::.step_rmst(times, surv, 10),
    2 * 1 + 3 * 0.8 + 4 * 0.5 + 1 * 0.2
  )
  expect_equal(spicy:::.step_rmst(times, surv, 4), 2 * 1 + 2 * 0.8)
  # tau before the first event: survival is still 1 throughout.
  expect_equal(spicy:::.step_rmst(times, surv, 1.5), 1.5)
  expect_identical(spicy:::.step_surv_at(times, surv, 1), 1)
  expect_equal(spicy:::.step_surv_at(times, surv, 5), 0.5)
  expect_equal(spicy:::.step_surv_at(times, surv, 100), 0.2)
})


test_that("the full table renders estimand columns with inference", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  set.seed(7)
  tr <- table_regression(
    fit,
    show_columns = c(
      "b",
      "rmst",
      "rmst_ci",
      "rmst_p",
      "risk_diff",
      "risk_diff_ci"
    ),
    tau = 365,
    at_time = 365,
    boot_n = 40
  )
  out <- paste(capture.output(print(tr)), collapse = "\n")
  expect_match(out, "dRMST (365)", fixed = TRUE)
  expect_match(out, "dRisk (365)", fixed = TRUE)
  expect_match(out, "restricted mean survival time over [0, 365]", fixed = TRUE)
  expect_match(out, "cumulative incidence at 365", fixed = TRUE)
  expect_match(out, "g-computation", fixed = TRUE)
  expect_match(out, "bootstrap", fixed = TRUE)

  td <- broom::tidy(tr)
  r <- td[td$estimate_type == "rmst" & td$term == "sexFemale", ]
  expect_equal(r$estimate, 38.44068, tolerance = 1e-6)
  expect_true(is.finite(r$std.error) && r$std.error > 0)
  expect_lt(r$conf.low, r$estimate)
  expect_gt(r$conf.high, r$estimate)
  expect_true(r$p.value >= 0 && r$p.value <= 1)
  rd <- td[td$estimate_type == "risk_diff" & td$term == "sexFemale", ]
  expect_equal(rd$estimate, -0.1825651, tolerance = 1e-6)

  # Bootstrap reproducibility under the same seed.
  set.seed(7)
  tr2 <- table_regression(
    fit,
    show_columns = c(
      "b",
      "rmst",
      "rmst_ci",
      "rmst_p",
      "risk_diff",
      "risk_diff_ci"
    ),
    tau = 365,
    at_time = 365,
    boot_n = 40
  )
  td2 <- broom::tidy(tr2)
  expect_equal(td$std.error, td2$std.error, tolerance = 1e-12)
})


test_that("tau = 'minmax' resolves to the smallest per-group maximum", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  set.seed(1)
  tr <- table_regression(
    fit,
    show_columns = c("b", "rmst"),
    tau = "minmax",
    boot_n = 30
  )
  expected <- min(tapply(d$time, d$sex, max))
  out <- paste(capture.output(print(tr)), collapse = "\n")
  expect_match(out, sprintf("dRMST (%s)", format(expected)), fixed = TRUE)
  expect_match(out, sprintf("[0, %s]", format(expected)), fixed = TRUE)
})


test_that("horizons are explicit, mandatory, and refused when unused", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "risk_diff")),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "p"), tau = 365),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "p"), at_time = 365),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = -1),
    class = "spicy_invalid_input"
  )
})


test_that("structural gates: class, start-stop, uv screen", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  expect_error(
    table_regression(
      stats::lm(mpg ~ wt, data = mtcars),
      show_columns = c("b", "rmst"),
      tau = 5
    ),
    class = "spicy_invalid_input"
  )
  # Stratified fits are SUPPORTED since the strata lot -- the gate must
  # pass; full coverage lives in test-survival_estimands_strata.R.
  fit_str <- survival::coxph(
    survival::Surv(time, status) ~ age + survival::strata(sex),
    data = d
  )
  expect_silent(spicy:::.coxph_estimand_gates(fit_str, "M1"))
  d3 <- data.frame(
    t1 = c(0, 0, 2, 3, 0, 1),
    t2 = c(2, 3, 5, 8, 4, 6),
    ev = c(0, 1, 1, 0, 1, 0),
    x = rnorm(6)
  )
  fit_cp <- suppressWarnings(
    survival::coxph(survival::Surv(t1, t2, ev) ~ x, data = d3)
  )
  expect_error(
    table_regression(fit_cp, show_columns = c("b", "rmst"), tau = 5),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_uv(
      d,
      outcome = Surv(time, status),
      predictors = c(age, sex),
      method = "coxph",
      show_columns = c("n", "b", "rmst")
    ),
    class = "spicy_invalid_input"
  )
})


# Phase 3 matrix – vignettes-news:cox-ame-refused (estimand-gate half)
# (lot T4)

test_that("a bootstrap that mostly fails raises spicy_resampling_failed", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  testthat::local_mocked_bindings(
    .coxph_refit_on = function(...) stop("boom"),
    .package = "spicy"
  )
  set.seed(2)
  expect_error(
    table_regression(
      fit,
      show_columns = c("b", "rmst"),
      tau = 365,
      boot_n = 10
    ),
    class = "spicy_resampling_failed"
  )
})


# ============================================================================
# Phase 3 matrix – rd-uv-estimands:estimand-token-families-accepted
# ============================================================================

test_that("the eight estimand tokens render in token order; variants error", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  # The three never-exercised tokens (rmst_se, risk_diff_se,
  # risk_diff_p), interleaved across families: the display order is
  # the token order, with naked SE / p sub-column headers.
  set.seed(13)
  tr <- table_regression(
    fit,
    show_columns = c("risk_diff_se", "rmst", "rmst_se", "risk_diff_p"),
    tau = 365,
    at_time = 365,
    boot_n = 25
  )
  expect_identical(names(tr), c("Variable", "SE", "dRMST (365)", "SE.2", "p"))
  s <- as_structured(tr)
  toks <- vapply(s$col_meta, function(m) m$token, character(1))
  expect_identical(
    unname(toks),
    c("risk_diff_se", "rmst", "rmst_se", "risk_diff_p")
  )
  # All eight tokens together: each family renders its anchor + SE +
  # CI + p, and the SE columns are the bootstrap SDs backing the CIs.
  set.seed(13)
  tr8 <- table_regression(
    fit,
    show_columns = c(
      "rmst",
      "rmst_se",
      "rmst_ci",
      "rmst_p",
      "risk_diff",
      "risk_diff_se",
      "risk_diff_ci",
      "risk_diff_p"
    ),
    tau = 365,
    at_time = 365,
    boot_n = 25
  )
  expect_true(all(c("dRMST (365)", "dRisk (365)") %in% names(tr8)))
  td <- broom::tidy(tr8)
  z <- stats::qnorm(0.975)
  r <- td[td$estimate_type == "rmst" & td$term == "sexFemale", ]
  expect_equal(r$conf.high - r$conf.low, 2 * z * r$std.error, tolerance = 1e-10)
  rd <- td[td$estimate_type == "risk_diff" & td$term == "sexFemale", ]
  expect_equal(
    rd$conf.high - rd$conf.low,
    2 * z * rd$std.error,
    tolerance = 1e-10
  )
  expect_true(rd$p.value >= 0 && rd$p.value <= 1)
  # Unknown variants of the estimand families are refused.
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst_foo"), tau = 365),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "risk_diff_cl"), at_time = 365),
    class = "spicy_invalid_input"
  )
})

test_that("the shown horizon takes the decimal mark, the column key the point", {
  # Decision 15 of 2026-12-18: the header a reader sees writes the
  # horizon with the mark of the table, as the note does ("[0 ; 365,25]");
  # the column key (as.data.frame(), output = "data.frame", the
  # structured body) keeps the point and is the English one.
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  run <- function(lang, mark, ...) {
    withr::local_options(spicy.language = lang)
    set.seed(11)
    table_regression(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 365.25,
      at_time = 182.5,
      boot_n = 15,
      decimal_mark = mark,
      ...
    )
  }
  keys <- c("dRMST (365.25)", "dRisk (182.5)")
  shown <- c("dRMST (365,25)", "dRisque (182,5)")
  en <- run("en", ".")
  fr <- run("fr", ",")
  # The console header, and the English default unchanged.
  expect_true(all(vapply(
    keys,
    function(k) any(grepl(k, capture.output(print(en)), fixed = TRUE)),
    logical(1)
  )))
  out_fr <- capture.output(print(fr))
  expect_true(all(vapply(
    shown,
    function(k) any(grepl(k, out_fr, fixed = TRUE)),
    logical(1)
  )))
  expect_false(any(grepl("365.25", out_fr, fixed = TRUE)))
  # The machine outputs keep the English key.
  expect_identical(names(fr), names(en))
  expect_true(all(keys %in% names(fr)))
  expect_identical(names(as.data.frame(fr)), names(as.data.frame(en)))
  expect_identical(
    names(run("fr", ",", output = "data.frame")),
    names(run("en", ".", output = "data.frame"))
  )
  s <- as_structured(fr)
  expect_true(all(keys %in% names(s$body)))
  shown_meta <- vapply(s$col_meta, function(m) m$display_label, character(1))
  expect_true(all(shown %in% shown_meta))
  expect_true(all(keys %in% names(s$col_meta)))
  skip_if_not_installed("gt")
  g <- run("fr", ",", output = "gt")
  # Without an interval pair the labels sit in one-column spanners.
  gt_text <- c(
    unlist(g[["_boxhead"]]$column_label),
    unlist(g[["_spanners"]]$spanner_label)
  )
  expect_true(all(shown %in% gt_text))
  expect_false(any(keys %in% gt_text))
  skip_if_not_installed("tinytable")
  expect_true(all(shown %in% names(run("fr", ",", output = "tinytable")@data)))
  skip_if_not_installed("flextable", "0.9.10")
  ch <- flextable::information_data_chunk(run("fr", ",", output = "flextable"))
  expect_true(all(shown %in% ch$txt[ch$.part == "header"]))
  skip_if_not_installed("openxlsx2")
  xl <- withr::local_tempfile(fileext = ".xlsx")
  run("fr", ",", output = "excel", excel_path = xl)
  cells <- unlist(openxlsx2::read_xlsx(xl, col_names = FALSE))
  expect_true(all(shown %in% cells))
  expect_false(any(keys %in% cells))
})

test_that("transformed terms get no orphan estimand row; note + caveat fire", {
  # Spec dev/registre_rendu_estimands_spec.md (phase 4, option a): the
  # g-computation contrast is defined per RAW variable, so I(age/10)
  # used to spawn an orphan `age` row with a +1-YEAR contrast next to a
  # per-decade coefficient. Transformed-only variables are now skipped,
  # the footer discloses them, and an all-transformed fit warns.
  skip_if_not_installed("survival")
  lung2 <- na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "ph.ecog"
  )])
  lung2$sex <- factor(lung2$sex, labels = c("Male", "Female"))
  fit <- survival::coxph(
    survival::Surv(time, status) ~ I(age / 10) + sex + ph.ecog,
    data = lung2
  )
  set.seed(7)
  out <- table_regression(
    fit,
    show_columns = c("b", "rmst"),
    tau = 365,
    exponentiate = TRUE,
    boot_n = 20
  )
  df <- structure(out, class = "data.frame")
  expect_false(any(trimws(df$Variable) == "age"))
  expect_true(any(trimws(df$Variable) == "I(age/10)"))
  expect_match(
    paste(attr(out, "note"), collapse = " "),
    "Transformed terms (I(age/10))",
    fixed = TRUE
  )
  # Untransformed predictors keep their estimand rows.
  s <- as_structured(out)
  expect_true("dRMST (365)" %in% names(s$body))
  expect_false(all(is.na(s$body[["dRMST (365)"]])))
  # All-transformed fit: classed caveat, no estimand rows, no crash.
  fit2 <- survival::coxph(
    survival::Surv(time, status) ~ I(age / 10),
    data = lung2
  )
  set.seed(7)
  expect_warning(
    table_regression(
      fit2,
      show_columns = c("b", "rmst"),
      tau = 365,
      boot_n = 20
    ),
    class = "spicy_caveat"
  )
})


# The contrast of the level `to` with the level `from` of `sex`, by hand:
# the baseline hazard of each stratum from the event times, the weights and
# the linear predictors (Efron or Breslow), then the curves averaged.
est_by_hand <- function(fit, d, design, horizon, w, off, stratum, ties) {
  b <- stats::coef(fit)
  lp <- function(x) drop(design(x) %*% b) + off
  risk <- w * exp(lp(d))
  times <- sort(unique(d$time[d$status == 2 & d$time <= horizon]))
  cumhaz <- vapply(
    seq_along(levels(stratum)),
    function(k) {
      here <- as.integer(stratum) == k
      cumsum(vapply(
        times,
        function(s) {
          dead <- here & d$time == s & d$status == 2
          n <- sum(dead)
          part <- if (ties == "efron") (seq_len(n) - 1) / n else rep(0, n)
          at_risk <- sum(risk[here & d$time >= s])
          sum(mean(w[dead]) / (at_risk - part * sum(risk[dead])))
        },
        numeric(1)
      ))
    },
    numeric(length(times))
  )
  at_level <- function(level) {
    x <- d
    x$sex <- factor(rep(level, nrow(d)), levels = levels(d$sex))
    s <- exp(-t(cumhaz[, as.integer(stratum)]) * exp(lp(x)))
    s <- colSums(w * s) / sum(w)
    c(
      rmst = sum(diff(c(0, times, horizon)) * c(1, s)),
      risk = 1 - s[[length(s)]]
    )
  }
  at_level("f") - at_level("m")
}

test_that("an interaction without a main effect has the columns, equal to a hand computation", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung[!is.na(survival::lung$ph.ecog), ]
  d$sex <- factor(d$sex, labels = c("m", "f"))
  d$st <- factor(pmin(d$ph.ecog, 2))
  d$w <- rep(c(0.5, 2, 1.5), length.out = nrow(d))
  Surv <- survival::Surv
  strata <- survival::strata
  coxph <- survival::coxph
  one <- rep(1, nrow(d))
  whole <- factor(one)
  f <- Surv(time, status) ~ age + age:sex
  x <- function(rhs) {
    function(d) stats::model.matrix(rhs, d)[, -1L, drop = FALSE]
  }
  cases <- list(
    plain = list(coxph(f, d)),
    weighted = list(coxph(f, d, weights = w), w = d$w),
    breslow = list(coxph(f, d, ties = "breslow"), ties = "breslow"),
    strata = list(coxph(update(f, . ~ . + strata(st)), d), stratum = d$st),
    offset = list(
      coxph(update(f, . ~ . + offset(ph.ecog / 10)), d),
      off = d$ph.ecog / 10
    ),
    other = list(
      coxph(Surv(time, status) ~ sex + age:sex, d),
      design = x(~ sex + age:sex)
    ),
    neither = list(
      coxph(Surv(time, status) ~ age:sex, d),
      design = x(~ age:sex)
    )
  )
  for (nm in names(cases)) {
    fit <- cases[[nm]][[1L]]
    got <- .coxph_estimand_points(
      fit,
      .coxph_estimand_data(fit),
      TRUE,
      TRUE,
      365,
      365
    )
    got <- got[got$term == "sexf", ]
    expect_identical(nrow(got), 1L, info = nm)
    args <- utils::modifyList(
      list(
        fit = fit,
        d = d,
        design = x(~ age + age:sex),
        horizon = 365,
        w = one,
        off = 0,
        stratum = whole,
        ties = "efron"
      ),
      cases[[nm]][-1L]
    )
    expect_equal(
      c(rmst = got$rmst, risk = got$risk),
      do.call(est_by_hand, args),
      tolerance = 1e-8,
      info = nm
    )
  }
  # The table: the variable without a main effect has its rows.
  set.seed(1)
  fr <- as_regression_frame(
    cases$plain[[1L]],
    show_columns = c("b", "rmst"),
    tau = 365,
    boot_n = 5
  )
  rows <- fr$coefs[fr$coefs$estimate_type == "rmst", ]
  expect_setequal(rows$term, c("age", "sexm", "sexf"))
  expect_true(all(rows$std_error[!rows$is_ref] > 0))
  expect_length(fr$info$extras$survival_estimands$skipped_terms, 0L)
})

test_that("the coding set on a factor changes neither the curves nor the warnings", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung[!is.na(survival::lung$ph.ecog), ]
  d$ecog <- factor(pmin(d$ph.ecog, 2), labels = c("a", "b", "c"))
  d$g <- rep(1:38, length.out = nrow(d))
  coded <- d
  stats::contrasts(coded$ecog) <- "contr.sum"
  Surv <- survival::Surv
  strata <- survival::strata
  formulas <- list(
    plain = Surv(time, status) ~ age + ecog,
    # survival codes this design by the option, not by the fit (3.8.13).
    strata = Surv(time, status) ~ age + ecog + strata(sex)
  )
  frame <- function(fit) {
    set.seed(1)
    fr <- as_regression_frame(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 365,
      at_time = 365,
      boot_n = 4
    )
    fr$coefs[fr$coefs$estimate_type != "B", ]
  }
  numbers <- c("estimate", "std_error")
  for (nm in names(formulas)) {
    f <- formulas[[nm]]
    fit <- survival::coxph(f, coded)
    expect_identical(fit$contrasts$ecog, "contr.sum")
    got <- expect_no_warning(frame(fit))
    want <- frame(survival::coxph(f, d))
    expect_gt(nrow(want), 6L)
    expect_equal(got[numbers], want[numbers], tolerance = 1e-6, info = nm)
    # The cluster-robust variance reads the same design.
    tab <- expect_no_warning(as_regression_frame(
      fit,
      vcov = "CR0",
      cluster = d$g
    ))
    own <- survival::coxph(f, coded, cluster = g)
    expect_equal(
      tab$coefs$std_error,
      unname(sqrt(diag(stats::vcov(own)))),
      tolerance = 1e-6,
      info = nm
    )
    expect_no_warning(
      table_regression(fit, vcov = "CR0", cluster = d$g)
    )
  }
  # Set by the option when the model was fitted, and no longer.
  by_option <- withr::with_options(
    list(contrasts = c("contr.sum", "contr.poly")),
    survival::coxph(formulas$strata, d)
  )
  expect_equal(
    frame(by_option)$estimate,
    frame(survival::coxph(formulas$strata, d))$estimate,
    tolerance = 1e-6
  )
  weibull <- survival::survreg(formulas$plain, coded)
  got <- expect_no_warning(frame(weibull))
  want <- frame(survival::survreg(formulas$plain, d))
  expect_equal(got[numbers], want[numbers], tolerance = 1e-5)
  expect_no_warning(table_regression(weibull))
})

test_that("the level an estimand is contrasted against has its row", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung[!is.na(survival::lung$ph.ecog), ]
  d$ecog <- factor(pmin(d$ph.ecog, 2), labels = c("a", "b", "c"))
  d$ranked <- factor(d$ecog, ordered = TRUE)
  d$arm <- ifelse(d$sex == 1, "m", "f")
  Surv <- survival::Surv
  fits <- list(
    ecog = survival::coxph(Surv(time, status) ~ age + ecog, d),
    # Coefficients that are not differences from a level.
    ranked = survival::coxph(Surv(time, status) ~ age + ranked, d),
    sums = withr::with_options(
      list(contrasts = c("contr.sum", "contr.poly")),
      survival::coxph(Surv(time, status) ~ age + ecog, d)
    )
  )
  first <- c(ecog = "a", ranked = "a", sums = "a")
  if (requireNamespace("flexsurv", quietly = TRUE)) {
    # A covariate of an ancillary parameter only: a factor, a character.
    fits$ecog2 <- flexsurv::flexsurvreg(
      Surv(time, status) ~ age,
      anc = list(shape = ~ecog),
      data = d,
      dist = "weibull"
    )
    fits$arm <- flexsurv::flexsurvreg(
      Surv(time, status) ~ age,
      anc = list(shape = ~arm),
      data = d,
      dist = "weibull"
    )
    first <- c(first, ecog2 = "a", arm = "f")
  }
  for (nm in names(fits)) {
    set.seed(1)
    fr <- as_regression_frame(
      fits[[nm]],
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 365,
      at_time = 365,
      boot_n = 3
    )
    rows <- fr$coefs[fr$coefs$estimate_type != "B", ]
    refs <- rows[rows$is_ref, ]
    expect_identical(refs$estimate_type, c("rmst", "risk_diff"), info = nm)
    expect_identical(unique(refs$label), first[[nm]], info = nm)
    expect_true(all(is.na(refs$estimate)), info = nm)
    # The factor and the numeric covariate have their contrasts beside it.
    expect_gt(sum(!rows$is_ref), 3L)
    expect_false(anyNA(rows$estimate[!rows$is_ref]), info = nm)
  }
  set.seed(1)
  tab <- table_regression(
    fits$ranked,
    show_columns = c("b", "rmst"),
    tau = 365,
    boot_n = 3
  )
  shown <- grep(
    "a (ref.)",
    capture.output(print(tab)),
    fixed = TRUE,
    value = TRUE
  )
  expect_length(shown, 1L)
  expect_match(shown, "\u2013", fixed = TRUE)
})

# The estimand rows are rbind()ed onto coefs BEFORE new_regression_frame()
# runs (regression_frame_survival.R), so "rmst" / "risk_diff" are frame
# estimate_type values like any other -- and the schema validator's
# allowed_types vocabulary has to know them. It did not, so a coxph frame
# carrying estimands failed its own schema check.
test_that("a frame carrying estimand rows passes the schema validator", {
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  set.seed(4)
  fr <- spicy:::as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 365,
    at_time = 365,
    boot_n = 15
  )
  expect_true(all(c("rmst", "risk_diff") %in% fr$coefs$estimate_type))
  expect_true(spicy:::validate_regression_frame(fr))
})


# ---- Weighted fits ---------------------------------------------------------
# A weighted fit standardizes with its weights and refits each bootstrap
# replicate with them. Oracles: the same rows replicated `fw` times give
# the same point estimates under Breslow ties (Efron ties spread the
# replicated tied events differently), and a weighted mean of the
# per-subject curves by hand on the weighted fit.

.est_mgus <- function() {
  d <- survival::mgus2
  d <- d[stats::complete.cases(d[, c("futime", "death", "sex", "age")]), ]
  d$fw <- ifelse(d$sex == "F" & d$age > 70, 5L, 1L)
  d
}

.est_points <- function(fit) {
  out <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 120,
    at_time = 60,
    boot_n = 4L,
    output = "long"
  ))
  out <- out[out$term == "sexM" & out$estimate_type != "B", ]
  stats::setNames(out$estimate, out$estimate_type)
}

test_that("a weighted coxph fit standardizes and refits with its weights", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_mgus()
  fit <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = d,
    weights = fw
  )
  # By hand: the weighted mean of the per-subject curves.
  bh <- survival::basehaz(fit, centered = FALSE)
  curve <- function(lv) {
    nd <- d
    nd$sex <- factor(lv, levels = levels(d$sex))
    elp <- exp(stats::predict(
      fit,
      newdata = nd,
      type = "lp",
      reference = "zero"
    ))
    vapply(bh$hazard, function(h) sum(d$fw * exp(-h * elp)) / sum(d$fw), 1)
  }
  rmst <- function(s) {
    k <- bh$time <= 120
    sum(diff(c(0, bh$time[k], 120)) * c(1, s[k]))
  }
  risk <- function(s) 1 - s[findInterval(60, bh$time)]
  sm <- curve("M")
  sf <- curve("F")
  got <- .est_points(fit)
  expect_equal(got[["rmst"]], rmst(sm) - rmst(sf), tolerance = 1e-10)
  expect_equal(got[["risk_diff"]], risk(sm) - risk(sf), tolerance = 1e-10)

  # Replicated rows under Breslow ties: the same points.
  rep_rows <- d[rep(seq_len(nrow(d)), d$fw), ]
  wb <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = d,
    weights = fw,
    ties = "breslow"
  )
  rb <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = rep_rows,
    ties = "breslow"
  )
  expect_equal(.est_points(wb), .est_points(rb), tolerance = 1e-10)

  # Stratified: the same equality.
  d$old <- factor(d$age > 65)
  rep_rows <- d[rep(seq_len(nrow(d)), d$fw), ]
  ws <- survival::coxph(
    survival::Surv(futime, death) ~ sex + strata(old),
    data = d,
    weights = fw,
    ties = "breslow"
  )
  rs <- survival::coxph(
    survival::Surv(futime, death) ~ sex + strata(old),
    data = rep_rows,
    ties = "breslow"
  )
  expect_equal(.est_points(ws), .est_points(rs), tolerance = 1e-10)
})

test_that("a missing weight takes its row out of the estimand data", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_mgus()
  d$wna <- d$fw
  d$wna[1:5] <- NA
  fit <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = d,
    weights = wna
  )
  dd <- d[-(1:5), ]
  ref <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = dd,
    weights = fw
  )
  expect_equal(.est_points(fit), .est_points(ref), tolerance = 1e-10)
  rec <- spicy:::.coxph_estimand_data(fit)
  expect_identical(nrow(rec), nrow(dd))
  expect_identical(rec[[".spicy_estimand_w."]], as.numeric(dd$fw))
  # An unweighted fit gets no weights column.
  plain <- survival::coxph(survival::Surv(futime, death) ~ sex, data = d)
  expect_false(
    ".spicy_estimand_w." %in% names(spicy:::.coxph_estimand_data(plain))
  )
})

test_that("weights that cannot be recovered are refused", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_mgus()
  wv <- d$fw
  fit <- survival::coxph(
    survival::Surv(futime, death) ~ sex,
    data = d,
    weights = wv
  )
  rm(wv)
  expect_error(
    spicy:::.coxph_estimand_data(fit),
    class = "spicy_invalid_input"
  )
})

test_that("the bootstrap refit keeps the ties method of the fit", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_lung()
  f <- survival::Surv(time, status) ~ age + sex
  br <- spicy:::.coxph_refit_on(f, d, ties = "breslow")
  expect_identical(br$method, "breslow")
  expect_equal(
    unname(stats::coef(br)),
    unname(stats::coef(survival::coxph(f, data = d, ties = "breslow"))),
    tolerance = 1e-12
  )
})

test_that("a weighted survreg fit standardizes with its weights", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_mgus()
  d <- d[d$futime > 0, ]
  wf <- survival::survreg(
    survival::Surv(futime, death) ~ sex + age,
    data = d,
    weights = fw
  )
  rf <- survival::survreg(
    survival::Surv(futime, death) ~ sex + age,
    data = d[rep(seq_len(nrow(d)), d$fw), ]
  )
  expect_equal(.est_points(wf), .est_points(rf), tolerance = 1e-6)
  # The refit carries the weight of each resampled row.
  rec <- spicy:::.survreg_estimand_data(wf)
  re <- spicy:::.survreg_refit_on(wf, rec)
  expect_equal(stats::coef(re), stats::coef(wf), tolerance = 1e-10)
})


# ---- What a bootstrap replicate draws ---------------------------------------
# Clusters when the inference of the table is grouped, the subjects of
# integer weights under the model variance, rows otherwise
# (.estimand_boot_mode()).

.est_small <- function(n = 240L) {
  d <- .est_mgus()
  d <- d[d$futime > 0, ][seq_len(n), ]
  d$cl <- rep(seq_len(n / 4L), length.out = n)
  d
}

.est_boot_rows <- function(fit, ..., seed = 5L, boot_n = 5L) {
  set.seed(seed)
  out <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 120,
    at_time = 60,
    boot_n = boot_n,
    output = "long",
    ...
  ))
  out[out$estimate_type %in% c("rmst", "risk_diff"), ]
}

test_that("the mode follows the inference of the table", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  set.seed(3)
  d$rw <- stats::runif(nrow(d), 0.5, 2)
  d$w1 <- 1
  f <- survival::Surv(futime, death) ~ sex + age
  mode <- function(fit, vcov = "model", cluster = NULL) {
    est <- if (inherits(fit, "survreg")) {
      spicy:::.survreg_estimand_data(fit)
    } else {
      spicy:::.coxph_estimand_data(fit)
    }
    spicy:::.estimand_boot_mode(fit, est, vcov, cluster)$mode
  }
  expect_identical(mode(survival::coxph(f, data = d)), "rows")
  expect_identical(mode(survival::coxph(f, data = d, weights = fw)), "subjects")
  expect_identical(
    mode(survival::survreg(f, data = d, weights = fw)),
    "subjects"
  )
  expect_identical(mode(survival::coxph(f, data = d, weights = w1)), "rows")
  # Non-integer weights: coxph() turns robust, survreg() keeps the model
  # variance; both draw rows.
  expect_identical(mode(survival::coxph(f, data = d, weights = rw)), "rows")
  expect_identical(mode(survival::survreg(f, data = d, weights = rw)), "rows")
  expect_identical(
    mode(survival::coxph(f, data = d, weights = fw, robust = TRUE)),
    "rows"
  )
  # Grouped inference: the table's cluster, or the fit's own.
  wf <- survival::coxph(f, data = d, weights = fw)
  expect_identical(mode(wf, vcov = "CR0", cluster = d$cl), "clusters")
  expect_identical(
    mode(survival::coxph(
      survival::Surv(futime, death) ~ sex + age + cluster(cl),
      data = d
    )),
    "clusters"
  )
  expect_identical(
    mode(survival::survreg(f, data = d, cluster = cl)),
    "clusters"
  )
})

test_that("the subject draw: counts sum to sum(w), a weight of 0 is never drawn", {
  skip_on_cran()
  d <- data.frame(x = 1:4, .spicy_estimand_w. = c(3, 0, 1, 6))
  set.seed(1)
  counts <- t(vapply(
    seq_len(4000L),
    function(i) {
      r <- spicy:::.estimand_draw_subjects(d)
      out <- numeric(4)
      out[r$x] <- r[[".spicy_estimand_w."]]
      out
    },
    numeric(4)
  ))
  expect_true(all(rowSums(counts) == 10))
  expect_true(all(counts[, 2] == 0))
  # The mean count of a row is its weight (sd of the mean below 0.03).
  expect_equal(colMeans(counts), d[[".spicy_estimand_w."]], tolerance = 0.1)
})

test_that("a replicate under frequency weights is the replicated rows' replicate", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  fit <- survival::coxph(
    survival::Surv(futime, death) ~ sex + age,
    data = d,
    weights = fw,
    ties = "breslow"
  )
  est <- spicy:::.coxph_estimand_data(fit)
  set.seed(11)
  dboot <- spicy:::.estimand_draw_subjects(est)
  w <- dboot[[".spicy_estimand_w."]]
  wide <- dboot[rep(seq_len(nrow(dboot)), w), ]
  wide[[".spicy_estimand_w."]] <- NULL
  rw <- spicy:::.coxph_refit_on(stats::formula(fit), dboot, w, ties = "breslow")
  rr <- spicy:::.coxph_refit_on(stats::formula(fit), wide, ties = "breslow")
  expect_equal(
    unname(stats::coef(rw)),
    unname(stats::coef(rr)),
    tolerance = 1e-10
  )
  pts <- function(m, dat) {
    spicy:::.coxph_estimand_points(m, dat, TRUE, TRUE, 120, 60)
  }
  expect_equal(pts(rw, dboot)$rmst, pts(rr, wide)$rmst, tolerance = 1e-10)
  expect_equal(pts(rw, dboot)$risk, pts(rr, wide)$risk, tolerance = 1e-10)
})

test_that("the bootstrap SE equals the one recomputed by hand, by subjects and by clusters", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  f <- survival::Surv(futime, death) ~ sex + age
  by_hand <- function(fit, draw) {
    est <- spicy:::.coxph_estimand_data(fit)
    set.seed(5)
    reps <- t(vapply(
      seq_len(5L),
      function(b) {
        dd <- draw(est)
        w <- dd[[".spicy_estimand_w."]]
        m <- spicy:::.coxph_refit_on(f, dd, w, ties = fit$method)
        p <- spicy:::.coxph_estimand_points(m, dd, TRUE, TRUE, 120, 60)
        c(p$rmst[p$term == "sexM"], p$risk[p$term == "sexM"])
      },
      numeric(2)
    ))
    apply(reps, 2L, stats::sd)
  }
  se_of <- function(rows) {
    c(
      rows$std.error[rows$term == "sexM" & rows$estimate_type == "rmst"],
      rows$std.error[rows$term == "sexM" & rows$estimate_type == "risk_diff"]
    )
  }
  wf <- survival::coxph(f, data = d, weights = fw)
  subjects <- function(est) {
    w <- est[[".spicy_estimand_w."]]
    cnt <- as.vector(stats::rmultinom(1L, sum(w), w))
    out <- est[cnt > 0, ]
    out[[".spicy_estimand_w."]] <- cnt[cnt > 0]
    out
  }
  expect_equal(
    se_of(.est_boot_rows(wf)),
    by_hand(wf, subjects),
    tolerance = 1e-10
  )
  uf <- survival::coxph(f, data = d)
  groups <- split(seq_len(nrow(d)), factor(d$cl, levels = unique(d$cl)))
  clusters <- function(est) {
    g <- sample.int(length(groups), length(groups), replace = TRUE)
    est[unlist(groups[g], use.names = FALSE), ]
  }
  expect_equal(
    se_of(.est_boot_rows(uf, vcov = "CR0", cluster = d$cl)),
    by_hand(uf, clusters),
    tolerance = 1e-10
  )
})

test_that("clusters of duplicated rows give the row bootstrap of the original rows", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small(120L)
  d$id <- seq_len(nrow(d))
  dup <- rbind(d, d)
  f <- survival::Surv(futime, death) ~ sex + age
  one <- .est_boot_rows(survival::coxph(f, data = d, ties = "breslow"))
  two <- .est_boot_rows(
    survival::coxph(f, data = dup, ties = "breslow"),
    vcov = "CR0",
    cluster = dup$id
  )
  expect_equal(two$estimate, one$estimate, tolerance = 1e-8)
  expect_equal(two$std.error, one$std.error, tolerance = 1e-8)
})

test_that("weights all 1 bootstrap as the fit without weights", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  d$w1 <- 1
  f <- survival::Surv(futime, death) ~ sex + age
  a <- .est_boot_rows(survival::coxph(f, data = d, weights = w1))
  b <- .est_boot_rows(survival::coxph(f, data = d))
  expect_identical(a$estimate, b$estimate)
  expect_identical(a$std.error, b$std.error)
})

test_that("rows the fit dropped: clusters and subjects are drawn on the rows it kept", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  d$age[c(3, 50, 51, 120, 200)] <- NA
  f <- survival::Surv(futime, death) ~ sex + age
  se_of <- function(rows) {
    c(
      rows$std.error[rows$term == "sexM" & rows$estimate_type == "rmst"],
      rows$std.error[rows$term == "sexM" & rows$estimate_type == "risk_diff"]
    )
  }
  by_hand <- function(fit, draw) {
    est <- spicy:::.coxph_estimand_data(fit)
    set.seed(5)
    reps <- t(vapply(
      seq_len(5L),
      function(b) {
        dd <- draw(est)
        m <- spicy:::.coxph_refit_on(
          f,
          dd,
          dd[[".spicy_estimand_w."]],
          ties = fit$method
        )
        p <- spicy:::.coxph_estimand_points(m, dd, TRUE, TRUE, 120, 60)
        c(p$rmst[p$term == "sexM"], p$risk[p$term == "sexM"])
      },
      numeric(2)
    ))
    apply(reps, 2L, stats::sd)
  }
  uf <- survival::coxph(f, data = d)
  kept <- d[stats::complete.cases(d[, c("futime", "death", "sex", "age")]), ]
  groups <- split(
    seq_len(nrow(kept)),
    factor(kept$cl, levels = unique(kept$cl))
  )
  hand_cl <- by_hand(uf, function(est) {
    g <- sample.int(length(groups), length(groups), replace = TRUE)
    est[unlist(groups[g], use.names = FALSE), ]
  })
  # The cluster as a column name and as a formula.
  expect_equal(
    se_of(.est_boot_rows(uf, vcov = "CR0", cluster = "cl")),
    hand_cl,
    tolerance = 1e-10
  )
  expect_equal(
    se_of(.est_boot_rows(uf, vcov = "CR0", cluster = ~cl)),
    hand_cl,
    tolerance = 1e-10
  )
  wf <- survival::coxph(f, data = d, weights = fw)
  expect_equal(
    se_of(.est_boot_rows(wf)),
    by_hand(wf, function(est) {
      w <- est[[".spicy_estimand_w."]]
      cnt <- as.vector(stats::rmultinom(1L, sum(w), w))
      out <- est[cnt > 0, ]
      out[[".spicy_estimand_w."]] <- cnt[cnt > 0]
      out
    }),
    tolerance = 1e-10
  )
})

test_that("a fit with `subset` gets the columns of the fit on the filtered data", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- tibble::as_tibble(.est_small())
  d$age[c(3L, 50L)] <- NA
  min_age <- 50
  f <- survival::Surv(futime, death) ~ sex + age
  sub <- survival::coxph(f, data = d, subset = age > min_age)
  pre <- survival::coxph(f, data = d[!is.na(d$age) & d$age > min_age, ])
  a <- .est_boot_rows(sub)
  b <- .est_boot_rows(pre)
  expect_gt(nrow(a), 0L)
  expect_equal(a$estimate, b$estimate, tolerance = 1e-10)
  expect_equal(a$std.error, b$std.error, tolerance = 1e-10)
  # Clusters of a robust `vcov`, read on the rows the fit kept.
  expect_equal(
    .est_boot_rows(sub, vcov = "CR0", cluster = "cl")$std.error,
    .est_boot_rows(pre, vcov = "CR0", cluster = "cl")$std.error,
    tolerance = 1e-10
  )
  # Fitted inside a function, the subset on a variable of that function.
  local_fit <- (function(dl) {
    lo <- 50
    survival::coxph(
      survival::Surv(futime, death) ~ sex + age,
      data = dl,
      subset = age > lo
    )
  })(d)
  expect_equal(
    .est_boot_rows(local_fit)$estimate,
    b$estimate,
    tolerance = 1e-10
  )
})

test_that("a `subset` the recovery cannot reproduce is refused with what to do", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  f <- survival::Surv(futime, death) ~ sex + age
  keep <- d$age > 50
  fit <- survival::coxph(f, data = d, subset = keep)
  d <- d[-1L, ]
  err <- expect_error(
    spicy:::.coxph_estimand_data(fit),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "without `subset =`", fixed = TRUE)
  # Without `subset`, the advice is to refit.
  fit2 <- survival::coxph(f, data = d)
  d <- d[-1L, ]
  err <- expect_error(
    spicy:::.coxph_estimand_data(fit2),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "Refit the model", fixed = TRUE)
})

test_that("a `subset` whose variable is out of reach is refused with what to do", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_small()
  env <- new.env()
  env$lo <- 50
  fits <- local(
    list(
      survival::coxph(
        survival::Surv(futime, death) ~ sex + age,
        data = d,
        subset = age > lo
      ),
      survival::survreg(
        survival::Surv(futime, death) ~ sex + age,
        data = d,
        subset = age > lo
      )
    ),
    envir = env
  )
  rm("lo", envir = env)
  for (fit in fits) {
    err <- expect_error(
      table_regression(
        fit,
        show_columns = c("b", "rmst"),
        tau = 120,
        boot_n = 5L
      ),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), "without `subset =`", fixed = TRUE)
  }
})

# ---- the adjusted p-values of the estimands, in the note -------------------

test_that("each estimand's adjusted p-values have their sentence", {
  skip_on_cran()
  note <- function(m, est, show_columns, ...) {
    spicy:::.p_adjust_note_text(
      "holm",
      m,
      show_columns = show_columns,
      estimands = est,
      ...
    )
  }
  rmst <- list(rmst = list(m = 2L, ref = NULL))
  # Beside the coefficients' p-values of the same size, one sentence
  # covers both and names the families, as for the AME.
  expect_identical(
    note(2L, rmst, c("b", "p", "rmst", "rmst_p")),
    "P-values adjusted for 2 tests in each family (coefficients and dRMST; Holm method)."
  )
  # Alone, the estimand's sentence replaces the coefficients'.
  expect_identical(
    note(2L, rmst, c("b", "rmst", "rmst_p")),
    "dRMST p-values adjusted for 2 tests (Holm method)."
  )
  # Beside `p_adj`, whose sentence names the coefficients' column, and
  # when the sizes differ.
  expect_match(
    note(2L, rmst, c("b", "p", "p_adj", "rmst", "rmst_p")),
    "p: unadjusted p-values of the coefficients. dRMST p-values adjusted for 2 tests (Holm method).",
    fixed = TRUE
  )
  both <- list(
    rmst = list(m = c(2L, 1L), ref = NULL),
    risk_diff = list(m = 1L, ref = NULL)
  )
  expect_identical(
    note(c(2L, 2L), both, c("b", "p", "rmst", "rmst_p", "risk_diff_p")),
    paste(
      "Coefficients: p-values adjusted within each model for 2 tests (Holm method).",
      "dRMST p-values adjusted within each model (Holm method), for 2 and 1",
      "tests respectively.",
      "dRisk p-values adjusted for 1 test (Holm method)."
    )
  )
  named <- list(rmst = list(m = c(2L, 3L), ref = c("A", "C")))
  expect_identical(
    note(c(2L, 1L, 3L), named, c("b", "rmst", "rmst_p")),
    "dRMST p-values adjusted within each model for 2 and 3 tests (A and C, Holm method)."
  )
  # A renamed p column opens its sentence.
  expect_identical(
    note(2L, rmst, c("b", "rmst", "rmst_p"), labels = c(rmst_p = "p (RMST)")),
    "p (RMST): dRMST p-values adjusted for 2 tests (Holm method)."
  )
  # A renamed estimand column is named by its label, which the note
  # defines in place of "dRMST".
  expect_identical(
    note(
      2L,
      rmst,
      c("b", "rmst", "rmst_p"),
      labels = c(rmst = "Diff. RMST", rmst_p = "p (RMST)")
    ),
    "p (RMST): Diff. RMST p-values adjusted for 2 tests (Holm method)."
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    note(2L, rmst, c("b", "rmst", "rmst_p")),
    nb("Valeurs p des dRMST ajustées pour 2 tests (méthode de Holm).")
  )
})

test_that("the note of a Cox table says the estimands' adjustment", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .est_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  fit_sex <- survival::coxph(survival::Surv(time, status) ~ sex, data = d)
  set.seed(11)
  tr <- table_regression(
    fit,
    show_columns = c("b", "rmst", "rmst_p", "risk_diff", "risk_diff_p"),
    tau = 365,
    at_time = 365,
    boot_n = 40,
    p_adjust = "holm"
  )
  txt <- attr(tr, "note")
  expect_match(
    txt,
    "P-values adjusted for 2 tests in each family (dRMST and dRisk; Holm method).",
    fixed = TRUE
  )
  expect_false(grepl("(coefficients and", txt, fixed = TRUE))
  # Under `column_labels`, each sentence names the estimand by the label
  # the note defines.
  set.seed(11)
  lab <- attr(
    table_regression(
      fit,
      show_columns = c("b", "rmst", "rmst_p", "risk_diff", "risk_diff_p"),
      tau = 365,
      at_time = 365,
      boot_n = 40,
      p_adjust = "holm",
      column_labels = c(rmst = "Diff RMST", risk_diff = "Diff risk")
    ),
    "note"
  )
  expect_match(
    lab,
    "P-values adjusted for 2 tests in each family (Diff RMST and Diff risk; Holm method).",
    fixed = TRUE
  )
  expect_match(lab, "Diff RMST\u00A0=\u00A0difference", fixed = TRUE)
  expect_no_match(lab, "dRMST", fixed = TRUE)
  # The sentence counts the family that was adjusted.
  td <- broom::tidy(tr)
  r <- td[td$estimate_type == "rmst" & !is.na(td$p.value), ]
  expect_identical(nrow(r), 2L)
  expect_equal(r$p.value, stats::p.adjust(r$p_unadjusted, method = "holm"))

  # A stack of the two models words the family per model, once.
  panel <- function(f) {
    table_regression(
      f,
      show_columns = c("b", "rmst", "rmst_p"),
      tau = 365,
      boot_n = 40,
      p_adjust = "holm"
    )
  }
  s <- table_stack(A = panel(fit), B = panel(fit_sex))
  expect_match(
    attr(s, "note"),
    "dRMST p-values adjusted within each model (Holm method), for 2 and 1 tests respectively.",
    fixed = TRUE
  )
})
