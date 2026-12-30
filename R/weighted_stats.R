# Weighted descriptive statistics -- decision 17 (2026-08-15).
#
# CONVENTION: frequency-expansion. For integer weights every statistic
# below is EXACTLY the unweighted statistic of the expanded data
# rep(x, w); with all weights 1 every statistic collapses to its
# unweighted sibling byte for byte. Triangulated 2026-08-15 against
# Hmisc::wtd.* (defaults), matrixStats::weightedVar/Sd,
# DescTools::Quantile and PSPP 2.0 (dev/weights_continuous_spec.md):
#   mean = sum(w x) / sum(w)                (every tool agrees)
#   var  = sum(w (x - mean)^2) / (sum(w) - 1)
#   quantiles: type-7 positions on the cumulative-weight scale
#     (the Hmisc::wtd.quantile(type = "quantile") algorithm).
# With `rescale = TRUE` the weights are normalized to sum to n first,
# which makes the SD algebraically equal to Stata's [aweight] /
# survey::svyvar() value -- the sampling-weights reading, through the
# same `rescale` grammar the categorical family already has.
#
# Rows with NA or ZERO weight are excluded up front by the caller (a
# zero weight means zero copies; min/max must not see such a row).

# Per-variable weight vector for table_continuous(): NULL when the
# table is unweighted; otherwise the raw weights, optionally rescaled
# (`rescale = TRUE`) so the weights of the variable's SURVIVING rows
# (x observed, weight observed and positive) sum to their count --
# the normalization freq() and cross_tab() apply, over the whole
# variable and never per group (a per-group rescale would destroy the
# relative weights across groups).
.prep_variable_weights <- function(x, w, rescale) {
  if (is.null(w)) {
    return(NULL)
  }
  if (isTRUE(rescale)) {
    ok <- !is.na(x) & !is.na(w) & w > 0
    w[ok] <- w[ok] * sum(ok) / sum(w[ok])
  }
  w
}

# Mean. Assumes w already cleaned (no NA, no zero). A constant vector
# has its value for mean, exactly: `sum(w * x) / sum(w)` can miss it by
# one unit in the last place (0.1 three times under weights 1 gives
# 0.10000000000000002), and the deviations `.wtd_sd()` squares would
# then be a rounding residue instead of 0.
.wtd_mean <- function(x, w) {
  if (length(x) > 0L && isTRUE(all(x == x[[1L]]))) {
    return(as.numeric(x[[1L]]))
  }
  sum(w * x) / sum(w)
}

# SD, frequency denominator sum(w) - 1. NA when sum(w) <= 1 (the
# expanded sample has fewer than two observations). Exactly 0 for a
# constant vector, through the exact mean above: the SMD kernels tell a
# group that does not vary by `variance == 0`.
.wtd_sd <- function(x, w) {
  big_w <- sum(w)
  if (big_w <= 1) {
    return(NA_real_)
  }
  sqrt(sum(w * (x - .wtd_mean(x, w))^2) / (big_w - 1))
}

# Weighted mean and SD of a variable of a weighted regression fit: the
# SDs of its standardized coefficients, the means and SDs of its
# standardized refit and the one-SD step of its AME (decision of
# 2026-12-18). `x` and `w` are aligned; rows of weight 0 are dropped.
# General rule: the weights are brought to the number n of rows of
# positive weight and the denominator is n - 1 (`.wtd_sd()` after the
# `rescale = TRUE` normalization, lm.beta, Stata's aweights), so that the
# result does not depend on the scale of the weights. `trials = TRUE`
# (.reg_trials_weights()): the weights are numbers of trials and the
# denominator is sum(w) - 1, the moments of one row per trial.
.reg_wmoments <- function(x, w, trials = FALSE) {
  keep <- w > 0
  x <- x[keep]
  w <- w[keep]
  if (!trials) {
    w <- w * length(w) / sum(w)
  }
  c(mean = .wtd_mean(x, w), sd = .wtd_sd(x, w))
}

# Are the prior weights `w` of `fit` numbers of trials? Only for a
# binomial or quasi-binomial family whose weights are all whole numbers:
# R defines them so, and the prior weights of a cbind() response already
# hold the trials. Non-integer binomial weights, every other family and the
# equations of a selection model, whose weights are those of its likelihood,
# follow the general rule of .reg_wmoments().
.reg_trials_weights <- function(fit, w) {
  if (inherits(fit, "spicy_selection_equation")) {
    return(FALSE)
  }
  # The weights of a Bayesian fit weight the likelihood; its trials are
  # those of .bayes_fit_weights().
  if (inherits(fit, c("brmsfit", "stanreg"))) {
    return(
      !is.null(.bayes_fit_weights(fit)$trials) &&
        all(is.finite(w)) &&
        all(w == round(w))
    )
  }
  fam <- if (inherits(fit, "spicy_vglm")) {
    # "binomialff"
    sub("ff$", "", fit$s4@family@vfamily)
  } else {
    tryCatch(stats::family(fit)$family, error = function(e) NULL)
  }
  is.character(fam) &&
    fam[1L] %in% c("binomial", "quasibinomial") &&
    all(is.finite(w)) &&
    all(w == round(w))
}

# The weights of a Bayesian fit, one per row of its design: `lik`, those of
# the likelihood, `trials`, the numbers of trials of a grouped binomial fit,
# and `w`, their product; NULL for those it does not have. brms takes the
# trials in trials(); rstanarm keeps a two-column response, also for a
# proportion fitted with its trials as `weights`.
.bayes_fit_weights <- function(fit) {
  if (inherits(fit, "stanreg")) {
    lik <- stats::weights(fit)
    trials <- if (is.matrix(fit$y) && ncol(fit$y) == 2L) rowSums(fit$y)
  } else {
    terms <- brms::brmsterms(fit$formula)$adforms
    lik <- if (!is.null(terms$weights)) brms::standata(fit)$weights
    trials <- if (!is.null(terms$trials)) brms::standata(fit)$trials
  }
  num <- function(x) if (length(x)) as.numeric(x)
  lik <- num(lik)
  trials <- num(trials)
  list(
    lik = lik,
    trials = trials,
    w = if (is.null(trials)) lik else trials * (lik %||% 1)
  )
}

# Quantiles, type-7 positions on the cumulative-weight scale -- the
# Hmisc::wtd.quantile(type = "quantile") algorithm, transcribed so the
# pinned oracles are reproduced digit for digit. Ties are collapsed by
# summing their weights; the position 1 + (W - 1) p is looked up in
# the cumulative weights as a right-continuous step (approx method
# "constant", f = 1) and blended linearly.
.wtd_quantile7 <- function(x, w, probs) {
  ord <- order(x)
  x <- x[ord]
  w <- w[ord]
  if (anyDuplicated(x)) {
    grp <- match(x, unique(x))
    w <- as.numeric(vapply(split(w, grp), sum, numeric(1)))
    x <- unique(x)
  }
  big_w <- sum(w)
  pos <- 1 + (big_w - 1) * probs
  low <- pmax(floor(pos), 1)
  high <- pmin(low + 1, big_w)
  frac <- pos %% 1
  vals <- stats::approx(
    cumsum(w),
    x,
    xout = c(low, high),
    method = "constant",
    f = 1,
    rule = 2
  )$y
  k <- length(probs)
  (1 - frac) * vals[seq_len(k)] + frac * vals[-seq_len(k)]
}
