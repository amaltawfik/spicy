# Coverage top-up for R/glm_compute.R.
#
# Targets the residual uncovered branches in the glm computation
# backbone that the Phase 3 suite (test-regression_glm.R) does not
# exercise: the Nagelkerke upper-bound guard for log-likelihoods > 0
# (continuous families), the Tjur non-binary / single-class guards,
# the frame-schema exponentiate no-ops, and the partial-chi2 NULL
# return for an invalid term. Defensive fallbacks that a valid fit
# cannot reach are marked `# nocov` in the source instead.

# ---- Nagelkerke: upper-bound <= 0 guard (L219) ----------------------------

test_that("a Gamma glm has a deviance R2 and no McFadden or Nagelkerke R2", {
  # A low-variance Gamma(log) glm has a density > 1, so logLik > 0 for
  # both the full and the intercept-only model: Nagelkerke's bound
  # 1 - exp(ll_null * 2 / n) is negative and McFadden's ratio is that of
  # two positive numbers. Neither is computed for a continuous family;
  # the deviance R2 is.
  set.seed(11)
  d <- data.frame(y = rgamma(40, shape = 50, rate = 50), x = rnorm(40))
  fit <- suppressWarnings(glm(y ~ x, data = d, family = Gamma(link = "log")))
  ll_null <- spicy:::compute_intercept_only_loglik_glm(fit)
  # Oracle for the null log-likelihood: an independent intercept-only
  # refit of the same response / family (what the helper reconstructs).
  null_fit <- suppressWarnings(
    glm(y ~ 1, data = d, family = Gamma(link = "log"))
  )
  expect_equal(ll_null, as.numeric(stats::logLik(null_fit)), tolerance = 1e-8)
  expect_gt(ll_null, 0)
  expect_identical(spicy:::compute_pseudo_r2_nagelkerke(fit), NA_real_)
  expect_identical(spicy:::compute_pseudo_r2_mcfadden(fit), NA_real_)
  expect_equal(
    spicy:::compute_r2_deviance(fit),
    1 - deviance(fit) / deviance(null_fit),
    tolerance = 1e-10
  )
})

test_that("the null log-likelihood is NA when the fit's data are gone", {
  # A glm fitted with model = FALSE rebuilds its model frame from its
  # data, here removed after the fit: no null model can be refitted.
  make <- function() {
    dd <- data.frame(y = c(0, 1, 0, 1, 1, 0, 1, 0), x = 1:8)
    glm(y ~ x, family = binomial, data = dd, model = FALSE)
  }
  fit <- make()
  rm("dd", envir = environment(formula(fit)))
  expect_error(stats::model.frame(fit))
  expect_identical(spicy:::compute_intercept_only_loglik_glm(fit), NA_real_)
  expect_identical(spicy:::compute_pseudo_r2_mcfadden(fit), NA_real_)
})

test_that("a constant response or an unknown family has no R2", {
  d <- data.frame(y = rep(2, 10), x = 1:10)
  fit <- suppressWarnings(glm(y ~ x, data = d, family = Gamma(link = "log")))
  expect_identical(spicy:::compute_r2_deviance(fit), NA_real_)
  # A family none of the R2 measures names.
  fam <- stats::gaussian()
  fam$family <- "my_family"
  odd <- glm(mpg ~ wt, data = mtcars, family = fam)
  expect_identical(spicy:::.glm_r2_kind(odd), "other")
  expect_identical(
    unlist(spicy:::compute_pseudo_r2_glm(odd)),
    c(
      mcfadden = NA_real_,
      nagelkerke = NA_real_,
      tjur = NA_real_,
      r2_deviance = NA_real_
    )
  )
  expect_identical(spicy:::.glm_default_r2_kind(odd), character(0))
})


# ---- Tjur: non-binary and single-class guards (L272, L277) ----------------

test_that("compute_pseudo_r2_tjur: a proportion response weights the means by its trials", {
  # Each row holds w trials with a share p of successes: the successes
  # weigh w * p in the mean of the successes, the failures w * (1 - p).
  d <- data.frame(
    p = c(0.2, 0.5, 0.7, 0.3, 0.9, 0.1),
    x = 1:6,
    w = c(10, 12, 8, 9, 11, 7)
  )
  fit <- suppressWarnings(glm(p ~ x, data = d, family = binomial, weights = w))
  pi_hat <- fitted(fit)
  expect_equal(
    spicy:::compute_pseudo_r2_tjur(fit),
    weighted.mean(pi_hat, d$w * d$p) - weighted.mean(pi_hat, d$w * (1 - d$p)),
    tolerance = 1e-12
  )
})

test_that("compute_pseudo_r2_tjur: a cbind() response weights the means by its counts", {
  d <- data.frame(s = c(2, 5, 7, 3, 1), n = c(10, 12, 15, 8, 9), x = 1:5)
  fit <- suppressWarnings(glm(cbind(s, n - s) ~ x, data = d, family = binomial))
  pi_hat <- fitted(fit)
  expect_equal(
    spicy:::compute_pseudo_r2_tjur(fit),
    weighted.mean(pi_hat, d$s) - weighted.mean(pi_hat, d$n - d$s),
    tolerance = 1e-12
  )
})

test_that("compute_pseudo_r2_tjur: NA when one outcome class is empty (m0 = NaN)", {
  # All-ones response: y is in {0, 1} (passes L272) but there are no
  # y == 0 observations, so mean(pi | y = 0) is NaN and the
  # discrimination coefficient is undefined -> NA (L277).
  d <- data.frame(y = c(1, 1, 1, 1, 1), x = 1:5)
  fit <- suppressWarnings(glm(y ~ x, data = d, family = binomial))
  y <- stats::model.response(stats::model.frame(fit))
  expect_true(all(y %in% c(0, 1)))
  expect_identical(spicy:::compute_pseudo_r2_tjur(fit), NA_real_)
})


# ---- apply_exponentiate_to_frame_coefs: frame-schema no-ops (L332, L337) ---

test_that("apply_exponentiate_to_frame_coefs: NULL and 0-row inputs pass through", {
  expect_null(spicy:::apply_exponentiate_to_frame_coefs(NULL))
  empty <- data.frame(
    estimate_type = character(0),
    is_ref = logical(0),
    estimate = numeric(0),
    std_error = numeric(0),
    ci_lower = numeric(0),
    ci_upper = numeric(0)
  )
  out <- spicy:::apply_exponentiate_to_frame_coefs(empty)
  expect_equal(nrow(out), 0L)
  # The 0-row early exit returns the frame untouched (same object).
  expect_identical(out, empty)
})

test_that("apply_exponentiate_to_frame_coefs: no eligible rows -> unchanged", {
  # AME rows are never exponentiated (already on the response scale),
  # so a frame with only AME rows has no eligible rows and returns
  # untouched (L337).
  df_ame <- data.frame(
    estimate_type = c("ame", "ame"),
    is_ref = c(FALSE, FALSE),
    estimate = c(0.1, 0.2),
    std_error = c(0.01, 0.02),
    ci_lower = c(0.05, 0.10),
    ci_upper = c(0.15, 0.30)
  )
  out <- spicy:::apply_exponentiate_to_frame_coefs(df_ame)
  expect_identical(out$estimate, df_ame$estimate)
  expect_identical(out$std_error, df_ame$std_error)
  # Full pass-through: every column of the frame is untouched.
  expect_identical(out, df_ame)
})

test_that("apply_exponentiate_to_frame_coefs: B rows exponentiate with delta-method SE", {
  # Positive control: confirms the helper actually transforms eligible
  # B rows (exp on estimate + CI, delta-method SE), so the L337 "no
  # eligible rows" no-op above is a genuine early exit.
  # Delta method: SE(g(B)) ~ |g'(B)| * SE(B); for g = exp,
  # d/dB exp(B) = exp(B), so SE(exp(B)) = exp(B) * SE(B) where SE(B)
  # is the link-scale (log-odds) standard error.
  df_b <- data.frame(
    estimate_type = c("B", "B"),
    is_ref = c(FALSE, FALSE),
    estimate = c(0.5, -0.3),
    std_error = c(0.1, 0.2),
    ci_lower = c(0.3, -0.5),
    ci_upper = c(0.7, -0.1)
  )
  out <- spicy:::apply_exponentiate_to_frame_coefs(df_b)
  expect_equal(out$estimate, exp(c(0.5, -0.3)), tolerance = 1e-12)
  expect_equal(out$ci_lower, exp(c(0.3, -0.5)), tolerance = 1e-12)
  expect_equal(out$ci_upper, exp(c(0.7, -0.1)), tolerance = 1e-12)
  expect_equal(
    out$std_error,
    exp(c(0.5, -0.3)) * c(0.1, 0.2),
    tolerance = 1e-12
  )
})


# ---- compute_partial_chi2_for_term: invalid term -> NULL (L380) -----------

test_that("compute_partial_chi2_for_term: NULL for a term not in the model", {
  # An invalid scope makes drop1() error; the tryCatch yields d1 = NULL
  # and the is.null(d1) guard returns NULL (L380) so the caller can
  # en-dash the cell instead of crashing.
  fit <- glm(am ~ mpg + wt, data = mtcars, family = binomial)
  expect_null(spicy:::compute_partial_chi2_for_term(fit, "not_a_real_term"))

  # Positive control pinned to the drop1(test = "LRT") oracle: a valid
  # term returns exactly the stats::drop1 chi-square, df, and p-value.
  d1 <- suppressWarnings(
    stats::drop1(fit, scope = stats::reformulate("wt"), test = "LRT")
  )
  res_wt <- spicy:::compute_partial_chi2_for_term(fit, "wt")
  expect_equal(res_wt$chi2, d1[["LRT"]][2L], tolerance = 1e-12)
  expect_identical(res_wt$df, as.integer(d1[["Df"]][2L]))
  expect_equal(res_wt$p_value, d1[["Pr(>Chi)"]][2L], tolerance = 1e-12)
})


# ---- CR* Satterthwaite normal-approx fallback (non-finite df) --------------

test_that("compute_coef_inference (glm path): CR2 with non-finite Satterthwaite df falls back to z critical value", {
  # The CR* Satterthwaite branch computes a t critical value when
  # df_Satt is finite and positive, and otherwise falls back to the
  # normal-approximation (z) critical value qnorm(1 - alpha/2).
  #
  # clubSandwich::coef_test() does NOT always return a finite, positive
  # df_Satt for a converged cluster-robust glm: a between-cluster
  # (within-cluster-constant) predictor under complete separation yields
  # a degenerate Satterthwaite projection and df_Satt = NaN. The spicy
  # upstream vcov validation never rejects such a fit, so a user fitting
  # glm(y ~ cluster_level_trt, family = binomial) with vcov = "CR2"
  # reaches the else-branch.
  #
  # Deterministic reproduction (no RNG): y == trt exactly, with trt
  # constant within each cluster -> complete separation by a
  # between-cluster predictor. This makes df_Satt = NaN.
  skip_if_not_installed("clubSandwich")

  cluster <- rep(1:4, each = 6)
  trt <- c(0, 0, 1, 1)[cluster]
  d <- data.frame(y = trt, trt = trt, cluster = cluster)
  fit <- suppressWarnings(glm(y ~ trt, data = d, family = binomial))
  vc <- clubSandwich::vcovCR(fit, cluster = d$cluster, type = "CR2")

  # Precondition: clubSandwich returns a non-finite Satterthwaite df for
  # the between-cluster 'trt' coefficient on this separated fit.
  ct <- clubSandwich::coef_test(
    fit,
    vcov = vc,
    cluster = d$cluster,
    test = "Satterthwaite"
  )
  expect_false(is.finite(ct$df_Satt[2L]))

  res <- spicy:::compute_coef_inference(
    fit = fit,
    coef_idx = 2L,
    vc = vc,
    vcov_type = "CR2",
    cluster = d$cluster,
    ci_level = 0.95,
    test = "z"
  )

  # The interval, the p-value and the label all take the normal
  # distribution, and the df are Inf.
  expect_identical(res$test_type, "z")
  expect_identical(res$df, Inf)

  # Estimate / SE / statistic are carried straight through from the
  # coef(fit) + clubSandwich::coef_test oracles for the 'trt' row; p is
  # the normal one.
  expect_equal(res$estimate, unname(stats::coef(fit)[2L]), tolerance = 1e-12)
  expect_equal(res$se, unname(ct$SE[2L]), tolerance = 1e-12)
  expect_equal(res$statistic, unname(ct$tstat[2L]), tolerance = 1e-12)
  expect_equal(
    res$p.value,
    2 * stats::pnorm(-abs(unname(ct$tstat[2L]))),
    tolerance = 1e-12
  )

  # The CI bounds are FINITE. This is a strict proof that the qnorm
  # (else) branch executed rather than qt: qt(1 - alpha/2, df = NaN)
  # returns NaN, so the qt branch would yield crit = NaN and hence
  # ci = estimate +/- NaN * SE = NaN (since NaN * 0 = NaN even when
  # SE = 0). A finite CI can only arise from the finite z critical
  # value qnorm(0.975) = 1.959964..., i.e. line 131.
  expect_true(is.finite(res$ci_lower))
  expect_true(is.finite(res$ci_upper))

  # Under complete separation the cluster-robust SE collapses to 0, so
  # the half-width crit * SE is 0 and the CI is a point at the estimate.
  # The point is that crit itself is the finite z value: confirm by
  # reconstructing the CI with the z critical value.
  crit_z <- stats::qnorm(0.975)
  expect_equal(res$ci_lower, res$estimate - crit_z * res$se, tolerance = 1e-12)
  expect_equal(res$ci_upper, res$estimate + crit_z * res$se, tolerance = 1e-12)
  # Same bounds pinned fully externally -- coef(fit) for the log-odds
  # estimate and the clubSandwich SE oracle -- so the CI is anchored end
  # to end, not just to res's own components.
  expect_equal(
    res$ci_lower,
    unname(stats::coef(fit)[2L]) - crit_z * unname(ct$SE[2L]),
    tolerance = 1e-10
  )
  expect_equal(
    res$ci_upper,
    unname(stats::coef(fit)[2L]) + crit_z * unname(ct$SE[2L]),
    tolerance = 1e-10
  )
})

test_that("compute_coef_inference: non-finite Satterthwaite df with a nonzero SE give a z row", {
  # The fit above has a zero SE. Here coef_test() is made to return
  # non-finite df on a fit whose SE are not zero, so the p-value and the
  # interval can be checked against the normal distribution.
  skip_if_not_installed("clubSandwich")
  set.seed(3)
  d <- data.frame(g = rep(1:10, each = 6), x = rnorm(60))
  d$y <- 1 + 0.4 * d$x + rnorm(10)[d$g] + rnorm(60)
  fit <- lm(y ~ x, d)
  vc <- clubSandwich::vcovCR(fit, type = "CR2", cluster = d$g)
  ct_real <- clubSandwich::coef_test(
    fit,
    vcov = vc,
    cluster = d$g,
    test = "Satterthwaite"
  )
  local_mocked_bindings(
    coef_test = function(...) {
      out <- ct_real
      out$df_Satt <- c(NaN, Inf)
      out$p_Satt <- c(0.5, 0.5)
      out
    },
    .package = "clubSandwich"
  )
  for (i in 1:2) {
    r <- spicy:::compute_coef_inference(
      fit,
      i,
      vc,
      "CR2",
      cluster = d$g,
      ci_level = 0.95
    )
    stat <- ct_real$tstat[i]
    se <- ct_real$SE[i]
    expect_identical(r$test_type, "z")
    expect_identical(r$df, Inf)
    expect_equal(r$p.value, 2 * stats::pnorm(-abs(stat)))
    expect_equal(r$ci_upper, unname(coef(fit)[i]) + stats::qnorm(0.975) * se)
  }
})


# ---- .glm_stored_response(): stored-y conversion for refits ---------------

test_that(".glm_stored_response converts a 2-column binomial matrix", {
  y <- cbind(s = c(1, 0, 3), f = c(4, 0, 2))

  # No weights resolved: the post-initialize weights ARE the totals.
  cv <- spicy:::.glm_stored_response(y, binomial())
  expect_identical(cv$y, c(0.2, 0, 0.6)) # total-0 row -> y = 0 (add1.glm)
  expect_identical(cv$wt, c(5, 0, 5))

  # Weights passed (already post-initialize): kept untouched.
  cv_w <- spicy:::.glm_stored_response(y, binomial(), wt = c(10, 0, 10))
  expect_identical(cv_w$y, c(0.2, 0, 0.6))
  expect_identical(cv_w$wt, c(10, 0, 10))

  # quasibinomial shares the multiplying initialize -> converted too.
  cv_q <- spicy:::.glm_stored_response(y, quasibinomial())
  expect_identical(cv_q$y, c(0.2, 0, 0.6))
})

test_that(".glm_stored_response passes everything else through untouched", {
  # Vector response: no-op, weights kept as passed (NULL included).
  yv <- c(0, 1, 1)
  cv <- spicy:::.glm_stored_response(yv, binomial(), wt = c(2, 2, 2))
  expect_identical(cv$y, yv)
  expect_identical(cv$wt, c(2, 2, 2))
  expect_null(spicy:::.glm_stored_response(yv, binomial())$wt)

  # Non-binomial family: a matrix is not the grouped-binomial encoding.
  ym <- cbind(c(1, 2), c(3, 4))
  cv_p <- spicy:::.glm_stored_response(ym, poisson())
  expect_identical(cv_p$y, ym)

  # Wrong width: one- and three-column matrices pass through.
  expect_identical(
    spicy:::.glm_stored_response(ym[, 1L, drop = FALSE], binomial())$y,
    ym[, 1L, drop = FALSE]
  )
  expect_identical(
    spicy:::.glm_stored_response(cbind(ym, 5:6), binomial())$y,
    cbind(ym, 5:6)
  )
})


# ---- A refit of a term that fails: a warning, and an empty cell -----------

test_that("a glm term whose refit fails says why its cell is empty", {
  skip_on_cran()
  set.seed(24)
  d <- data.frame(
    x = stats::runif(200),
    g = factor(sample(letters[1:3], 200, TRUE))
  )
  d$y <- stats::rbinom(200, 1, exp(-3 + 2.8 * d$x))
  # A log link needs starting values: the model has them, the refit without
  # a term does not.
  fit <- stats::glm(
    y ~ x + g,
    stats::binomial("log"),
    d,
    start = c(-3, 2.6, 0, 0)
  )
  expect_true(fit$converged)
  expect_warning(
    tab <- table_regression(
      fit,
      show_columns = c("b", "partial_chi2"),
      output = "long"
    ),
    "partial chi-squared of `g` .* the refit without it failed",
    class = "spicy_undefined_stat"
  )
  tab <- as.data.frame(tab)
  chi2 <- tab[tab$estimate_type %in% "partial_chi2", ]
  expect_true("x" %in% chi2$term)
  expect_false(any(grepl("^g", chi2$term)))

  # The partial F of a fit whose dispersion is estimated, by the same path:
  # a Gaussian log link refuses the default start when y is not positive.
  d$z <- exp(1 + d$x) + stats::rnorm(200, 0, 2)
  expect_true(any(d$z <= 0))
  fit_f <- stats::glm(
    z ~ x + g,
    stats::gaussian("log"),
    d,
    start = c(1, 1, 0, 0)
  )
  warned <- capture_warnings(
    table_regression(fit_f, show_columns = c("b", "partial_f"))
  )
  expect_match(warned, "partial F of `x` .* failed", all = FALSE)
  expect_match(warned, "partial F of `g` .* failed", all = FALSE)
})
