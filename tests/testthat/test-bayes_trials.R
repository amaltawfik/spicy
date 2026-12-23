# The trials of a grouped Bayesian binomial fit (2026-12-23): a grouped fit
# gives the beta, the AME and the R2 of its 0/1 rows. rstanarm keeps a
# two-column response, brms takes `trials()`.

.bt_data <- function() {
  data.frame(
    age = rep(c(20, 30, 40, 50, 60, 70), 2),
    smoke = factor(rep(c("no", "yes"), each = 6)),
    n = c(40, 30, 25, 15, 8, 5, 12, 20, 30, 22, 10, 4),
    s = c(2, 6, 5, 4, 4, 3, 2, 5, 11, 10, 6, 3),
    k = c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3)
  )
}

.bt_rows <- function(d) d[rep(seq_len(nrow(d)), d$n), ]

test_that("the trials of an rstanarm fit are the row sums of its response", {
  skip_on_cran()
  d <- .bt_data()
  fit <- structure(
    list(y = cbind(d$s, d$n - d$s), prior.weights = numeric(0)),
    class = c("stanreg", "glm", "lm")
  )
  bw <- .bayes_fit_weights(fit)
  expect_equal(bw, list(lik = NULL, trials = d$n, w = d$n))
  expect_true(.reg_trials_weights(fit, bw$w))
  aw <- .bayes_ame_weights(fit)
  expect_equal(aw, list(wts = d$n, gap_wts = d$n, per_trial = 1))
  # A 0/1 response has none, and its weights are not trials.
  fit$y <- rep(0:1, 6)
  fit$prior.weights <- d$k
  bw <- .bayes_fit_weights(fit)
  expect_equal(bw, list(lik = d$k, trials = NULL, w = d$k))
  expect_false(.reg_trials_weights(fit, bw$w))
})

test_that("the trials of a brms fit are those of trials(), times its weights", {
  skip_on_cran()
  skip_if_not_installed("brms")
  d <- .bt_data()
  # `empty = TRUE`: the fit without its draws, nothing is compiled.
  empty <- function(formula, family) {
    suppressMessages(brms::brm(
      formula,
      data = d,
      family = family,
      empty = TRUE
    ))
  }
  fit <- empty(s | trials(n) ~ age, stats::binomial())
  expect_equal(.bayes_fit_weights(fit), list(lik = NULL, trials = d$n, w = d$n))
  expect_true(.reg_trials_weights(fit, d$n))
  # The slopes are those of a number of successes.
  aw <- .bayes_ame_weights(fit)
  expect_equal(aw$wts, rep(1, 12))
  expect_equal(aw$gap_wts, d$n)
  expect_equal(aw$per_trial, 12 / sum(d$n))
  fit <- empty(s | trials(n) + weights(k) ~ age, stats::binomial())
  expect_equal(
    .bayes_fit_weights(fit),
    list(lik = d$k, trials = d$n, w = d$n * d$k)
  )
  aw <- .bayes_ame_weights(fit)
  expect_equal(aw$wts, d$k)
  expect_equal(aw$per_trial, sum(d$k) / sum(d$k * d$n))
  fit <- empty(s ~ age, stats::gaussian())
  expect_equal(
    .bayes_fit_weights(fit),
    list(lik = NULL, trials = NULL, w = NULL)
  )
  expect_null(.bayes_ame_weights(fit)$wts)
})

test_that("a grouped rstanarm fit gives the numbers of its 0/1 rows", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("marginaleffects")
  d <- .bt_data()
  fit <- .stan_cached_fit(
    "stanreg_grouped_trials",
    .STAN_CACHE_PKGS_RSTANARM,
    function() {
      rstanarm::stan_glm(
        cbind(s, n - s) ~ age + smoke,
        data = d,
        family = stats::binomial(),
        seed = 23,
        chains = 1,
        iter = 1000,
        refresh = 0
      )
    }
  )
  rows <- .bt_rows(d)
  fr <- suppressWarnings(as_regression_frame(
    fit,
    show_columns = c("b", "ame"),
    standardized = "posthoc"
  ))
  co <- fr$coefs
  b <- co$estimate[co$estimate_type == "B" & co$term == "age"]
  beta <- co$estimate[co$estimate_type == "beta" & co$term == "age"]
  expect_equal(beta, b * stats::sd(rows$age), tolerance = 1e-10)
  # The same draws, on the 0/1 rows.
  draws <- marginaleffects::posterior_draws(
    marginaleffects::avg_slopes(fit, newdata = rows),
    "DxP"
  )
  expect_equal(
    unname(co$estimate[co$estimate_type == "ame" & !is.na(co$estimate)]),
    unname(apply(draws, 2L, stats::median)),
    tolerance = 1e-8
  )
  p <- rstanarm::posterior_epred(fit, newdata = rows)
  v <- apply(p, 1L, stats::var)
  expect_equal(
    fr$info$fit_stats$r2_bayes,
    stats::median(v / (v + rowMeans(p * (1 - p)))),
    tolerance = 1e-10
  )
})

test_that("the AME of a brms fit with trials() is an effect on the probability", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("marginaleffects")
  d <- .bt_data()
  fit <- .stan_cached_fit(
    "brms_grouped_trials",
    .STAN_CACHE_PKGS_BRMS,
    function() {
      brms::brm(
        s | trials(n) ~ age + smoke,
        data = d,
        family = stats::binomial(),
        seed = 23,
        chains = 1,
        iter = 1000,
        refresh = 0,
        silent = 2,
        backend = "rstan"
      )
    }
  )
  # One trial per row: the expected response is the probability.
  rows <- transform(.bt_rows(d), n = 1)
  for (type in c("slope", "sd")) {
    ame <- .compute_bayes_ame_table(fit, 0.95, ame_type = type)
    ref <- if (type == "slope") {
      marginaleffects::avg_slopes(fit, newdata = rows)
    } else {
      gap <- stats::sd(rows$age)
      marginaleffects::avg_comparisons(
        fit,
        newdata = rows,
        variables = list(
          age = function(x) data.frame(lo = x, hi = x + gap),
          smoke = "reference"
        )
      )
    }
    draws <- marginaleffects::posterior_draws(ref, "DxP")
    expect_equal(
      ame$estimate,
      unname(apply(draws, 2L, stats::median)),
      tolerance = 1e-8
    )
  }
  p <- brms::posterior_epred(fit, newdata = rows)
  v <- apply(p, 1L, stats::var)
  fr <- suppressWarnings(as_regression_frame(fit))
  expect_equal(
    fr$info$fit_stats$r2_bayes,
    stats::median(v / (v + rowMeans(p * (1 - p)))),
    tolerance = 1e-10
  )
})
