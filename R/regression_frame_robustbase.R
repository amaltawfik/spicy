# ---------------------------------------------------------------------------
# as_regression_frame() methods for robustbase: lmrob() and glmrob().
#
#   * lmrob  -- MM-, S- and SMDM-estimators of the linear model (Yohai
#               1987; Koller & Stahel 2011). Class "lmrob" alone. Its
#               summary() tests on t with n - p df, and reports the robust
#               R-squared of Renaud & Victoria-Feser (2010).
#   * glmrob -- robust GLM: the quasi-likelihood M-estimator of Cantoni &
#               Ronchetti (2001) ("Mqle"), Bianco-Yohai ("BY", "WBY") and
#               the MT estimator ("MT"). Class c("glmrob", "glm"): it
#               inherits "glm" but has no deviance, likelihood or residual
#               df, so it needs a frame of its own. z tests, as summary().
#
# Read, never refitted: the S step of lmrob draws random subsamples, so a
# refit (standardized "refit", bootstrap, jackknife) would give other
# numbers. The variance is the fit's own (vcov(), the `cov` of the fit).
# dev/decisions/2026-12-17-robustbase.md holds the decisions.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `lmrob` fits (robustbase::lmrob()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.lmrob <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_robustbase_available()
  .lmrob_refuse_unestimated(fit)

  coefs <- .lmrob_coefs(fit, ci_level = ci_level)
  # AME rows when requested: avg_slopes() on the fit's own variance,
  # tested on the df of the coefficient rows (t, n - p).
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov
  )
  info <- .lmrob_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method
  )
  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `glmrob` fits (robustbase::glmrob()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.glmrob <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_robustbase_available()
  if (any(.AME_COLUMN_TOKENS %in% show_columns) && !.glmrob_has_fitted(fit)) {
    spicy_abort(
      c(
        sprintf(
          "AME columns are not available for a `glmrob` fit with `method = \"%s\"`.",
          fit$method
        ),
        "i" = paste0(
          "The Bianco-Yohai fit keeps no fitted values and has no ",
          "`predict()` method, so its marginal effects cannot be computed."
        ),
        "i" = paste0(
          "Fit the model with `method = \"Mqle\"` to report the AME, or ",
          "drop the AME columns."
        )
      ),
      class = "spicy_unsupported"
    )
  }

  coefs <- .glmrob_coefs(fit, ci_level = ci_level)
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov
  )
  info <- .glmrob_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method
  )
  new_regression_frame(coefs, info, fit)
}


# The classes of robust M-estimation: no likelihood, no residual sum of
# squares, so no nested comparison and no statistic of a likelihood.
.ROBUST_M_CLASSES <- c("rlm", "lmrob", "glmrob")

.check_robustbase_available <- function() {
  .spicy_require("robustbase", "A robustbase fit")
}

# TRUE for the glmrob methods that keep fitted values (Mqle, MT): the
# Bianco-Yohai fits (BY, WBY) keep neither fitted values nor a prediction,
# and marginaleffects fails on them.
.glmrob_has_fitted <- function(fit) {
  fit$method %in% c("Mqle", "MT")
}

# A non-converged lmrob carries zero coefficients and NA standard errors
# (summary.lmrob() blanks them): a table of zeros and dashes is not a
# result, so it is refused, where the rule of ADR 2026-12-12 prints the
# estimates of a non-converged fit with a note.
.lmrob_refuse_unestimated <- function(fit) {
  # An aliased coefficient (NA) has an NA row in vcov() of a converged
  # fit: only the estimated coefficients are read.
  V <- tryCatch(as.matrix(stats::vcov(fit)), error = function(e) NULL)
  est <- !is.na(stats::coef(fit))
  if (!is.null(V) && all(is.finite(diag(V)[est]))) {
    return(invisible(NULL))
  }
  flag <- " (`fit$converged` is FALSE)"
  if (!isFALSE(fit$converged)) {
    flag <- "" # nocov -- missing SEs come with converged = FALSE in robustbase
  }
  spicy_abort(
    c(
      "This `lmrob` fit has no standard errors.",
      "i" = paste0(
        "robustbase leaves the standard errors of a fit that did not ",
        "converge missing",
        flag,
        ", and its coefficients are not estimates."
      ),
      "i" = "Raise `max.it` in `control = lmrob.control()` and refit."
    ),
    class = "spicy_unsupported"
  )
}


# ---- lmrob helpers ---------------------------------------------------------

# The rows of a robustbase fit, read from summary(): its estimates,
# standard errors, statistics and p-values, and the intervals on the same
# distribution (t on `df` for lmrob, the normal for glmrob, df = Inf). An
# aliased coefficient keeps its row with an NA estimate.
.robustbase_rows <- function(fit, sm, ci_level, df) {
  cf <- stats::coef(fit)
  nm <- names(cf)
  est <- unname(cf)
  # summary() leaves an aliased coefficient out: its row reads NA.
  row <- match(nm, rownames(sm))
  se <- unname(sm[row, 2L])
  stat <- unname(sm[row, 3L])
  p_value <- unname(sm[row, 4L])
  crit <- if (is.finite(df)) {
    stats::qt(0.5 + ci_level / 2, df = df)
  } else {
    stats::qnorm(0.5 + ci_level / 2)
  }

  factor_meta <- detect_factor_term_meta(fit)
  ft <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_term %||% NA_character_,
    character(1)
  )
  lvl <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_level %||% NA_character_,
    character(1)
  )
  pos <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_level_pos %||% NA_integer_,
    integer(1)
  )

  coefs <- data.frame(
    term = nm,
    parent_var = ifelse(is.na(ft), nm, ft),
    label = ifelse(is.na(lvl), nm, lvl),
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, length(nm)),
    estimate_type = rep("B", length(nm)),
    estimate = est,
    std_error = se,
    df = rep(as.numeric(df), length(nm)),
    statistic = stat,
    p_value = p_value,
    ci_lower = est - crit * se,
    ci_upper = est + crit * se,
    test_type = rep(if (is.finite(df)) "t" else "z", length(nm)),
    stringsAsFactors = FALSE
  )
  ref_rows <- .MASS_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}

# lmrob: t on n - p, the test of summary.lmrob().
.lmrob_coefs <- function(fit, ci_level) {
  sm <- summary(fit)$coefficients
  .robustbase_rows(fit, sm, ci_level, df = as.numeric(fit$df.residual))
}

# The threshold of the outliers, read from the fit as summary.lmrob()
# reads it: `control$eps.outlier`, a number or a function of nobs(fit)
# (lmrob.control()'s default, function(nobs) 0.1 / nobs, robustbase
# 0.99-7). A fit without it (none is known) takes the default.
.lmrob_outlier_eps <- function(fit) {
  eps <- fit$control$eps.outlier
  n <- stats::nobs(fit)
  if (is.function(eps)) {
    eps <- eps(n)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps)) {
    eps <- 0.1 / n # nocov -- lmrob.control() always stores one
  }
  as.numeric(eps)
}

# The outliers by the rule print.summary.lmrob() reports them by: a
# robustness weight whose absolute value is below the threshold of the
# fit; the observations of prior weight 0 are not counted, and those the
# na.action dropped carry no robustness weight.
.lmrob_n_outliers <- function(fit) {
  rw <- fit$rweights
  if (is.null(rw)) {
    return(NA_integer_) # nocov -- every lmrob fit carries rweights
  }
  if (!is.null(fit$weights)) {
    rw <- rw[fit$weights != 0]
  }
  as.integer(sum(abs(rw) < .lmrob_outlier_eps(fit)))
}

# The threshold the label of the outliers row prints (fit_stat_label()):
# NA when the fit keeps the rule of lmrob.control(), function(nobs)
# 0.1 / nobs, which the label names as such; the value otherwise. The
# rule is read in the control of the fit (the body of its function), not
# in a comparison of two computed numbers.
.lmrob_outlier_eps_label <- function(fit) {
  eps <- fit$control$eps.outlier
  default <- robustbase::lmrob.control()$eps.outlier
  if (
    is.null(eps) ||
      (is.function(eps) &&
        is.function(default) &&
        identical(body(eps), body(default)) &&
        identical(names(formals(eps)), names(formals(default))))
  ) {
    return(NA_real_)
  }
  .lmrob_outlier_eps(fit)
}

.lmrob_info <- function(fit, vcov_kind, vcov_label, ci_level, ci_method) {
  dv <- .fit_dv(fit)
  sm <- summary(fit)
  ctrl <- fit$control
  method <- ctrl$method %||% NA_character_
  w <- fit$weights
  weighted <- !is.null(w) && length(unique(w)) > 1L

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_robust = as.numeric(sm$r.squared %||% NA_real_),
    adj_r2_robust = as.numeric(sm$adj.r.squared %||% NA_real_),
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    sigma = as.numeric(fit$scale %||% NA_real_),
    n_outliers = .lmrob_n_outliers(fit),
    n_outliers_eps = .lmrob_outlier_eps_label(fit),
    nobs = as.integer(stats::nobs(fit))
  )

  list(
    class = "lmrob",
    family = list(family = "gaussian", link = "identity"),
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = if (weighted) "case" else "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% .lmrob_vcov_label(ctrl),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = .robustbase_supports(ame = TRUE, exponentiate = FALSE),
    extras = list(
      cluster_name = NULL,
      use_ame_satterthwaite = FALSE,
      has_singular = FALSE,
      singular_terms = character(0),
      weighted_n = if (weighted) sum(w) else NA_real_,
      title_prefix = .lmrob_title_prefix(method),
      exp_applied = FALSE,
      exp_header = NA_character_,
      psi_function = ctrl$psi %||% NA_character_,
      robust_estimator = .lmrob_estimator(ctrl),
      scale = as.numeric(fit$scale %||% NA_real_)
    )
  )
}

# What a robustbase frame supports. M-estimation minimizes a bounded loss,
# not a likelihood and not a residual sum of squares: no nested
# likelihood-ratio or F test, no partial effect size, no classical
# R-squared, and no refit for standardized coefficients (the S step of
# lmrob is random).
.robustbase_supports <- function(ame, exponentiate) {
  list(
    ame = ame,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = FALSE,
    exponentiate = exponentiate,
    standardise_refit = FALSE
  )
}

# The title names the estimator of the chain (`control$method`): "S"
# alone is an S-estimator; a chain that starts with an S estimate and ends
# with an M step ("SM", printed "MM", "SMD", "SMDM", and "MM") is an
# MM-estimator (Yohai 1987); any other chain ends with an M step.
.lmrob_title_prefix <- function(method) {
  if (identical(method, "S")) {
    "Robust linear regression (S-estimator)"
  } else if (is.character(method) && grepl("^(S|MM)", method)) {
    "Robust linear regression (MM-estimator)"
  } else {
    "Robust linear regression (M-estimator)"
  }
}

# The label of the variance the fit carries: `control$cov`, the
# asymptotic covariance of an MM estimate (.vcov.avar1, the default of
# lmrob()) or the corrected covariance of Koller & Stahel (2011)
# (.vcov.w, the default of the KS settings and of the S-estimator).
.lmrob_vcov_label <- function(ctrl) {
  cov <- ctrl$cov
  if (identical(ctrl$method, "S")) {
    return(spicy_str("note_vcov_classical_s"))
  }
  key <- if (identical(cov, ".vcov.avar1")) {
    "note_vcov_classical_mm_avar"
  } else if (identical(cov, ".vcov.w")) {
    "note_vcov_classical_mm_ks"
  } else {
    "note_vcov_classical_mm" # nocov -- lmrob.control() takes no other `cov`
  }
  spicy_str(key)
}

# The estimator the note describes: the psi function, the Gaussian
# efficiency and the breakdown point. The efficiency is said only for the
# default tuning constant of the psi function, where it is 95%
# (robustbase's lmrob.efficiency(), not exported, returns 0.95 for each of
# them); the breakdown point is `control$bb` for a chain that starts with
# an S estimate. An S-estimator has no efficiency to state at 50%
# breakdown, and its psi is the chi of the S scale.
.lmrob_estimator <- function(ctrl) {
  psi <- ctrl$psi %||% NA_character_
  is_s <- identical(ctrl$method, "S")
  starts_s <- is.character(ctrl$method) && grepl("^(S|MM)", ctrl$method)
  default_tuning <- !is_s &&
    !is.na(psi) &&
    isTRUE(tryCatch(
      isTRUE(all.equal(
        as.numeric(ctrl$tuning.psi),
        as.numeric(robustbase::.Mpsi.tuning.default(psi))
      )),
      error = function(e) FALSE
    ))
  list(
    psi = psi,
    efficiency = if (default_tuning) 0.95 else NA_real_,
    breakdown = if (starts_s) as.numeric(ctrl$bb %||% NA_real_) else NA_real_,
    tuning = NA_real_,
    x_weights = FALSE
  )
}


# ---- glmrob helpers --------------------------------------------------------

# glmrob: z tests, as summary.glmrob().
.glmrob_coefs <- function(fit, ci_level) {
  sm <- summary(fit)$coefficients
  .robustbase_rows(fit, sm, ci_level, df = Inf)
}

.glmrob_info <- function(fit, vcov_kind, vcov_label, ci_level, ci_method) {
  fam <- .glmrob_family(fit)
  dv <- .fit_dv(fit)
  w <- fit$prior.weights
  weighted <- !is.null(w) && length(unique(w)) > 1L
  method <- fit$method %||% NA_character_

  # No deviance, likelihood, AIC or residual df exists for a robust GLM:
  # n alone. sigma stays NA (the glm default would read 1).
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = as.integer(stats::nobs(fit))
  )

  list(
    class = "glmrob",
    family = list(family = fam$family, link = fam$link),
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = if (weighted) "case" else "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% .glmrob_vcov_label(method),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = .robustbase_supports(
      ame = .glmrob_has_fitted(fit),
      exponentiate = !identical(fam$link, "identity")
    ),
    extras = list(
      cluster_name = NULL,
      use_ame_satterthwaite = FALSE,
      has_singular = FALSE,
      singular_terms = character(0),
      weighted_n = if (weighted) sum(w) else NA_real_,
      title_prefix = paste0(
        "Robust ",
        lowercase_first(
          spicy_glm_title_prefix(fam$family, fam$link),
          lang = "en"
        )
      ),
      exp_applied = FALSE,
      exp_header = NA_character_,
      glmrob_method = method,
      robust_estimator = .glmrob_estimator(fit)
    )
  )
}

# The family of a glmrob fit. A Bianco-Yohai fit (BY, WBY) keeps none: the
# method fits the logistic model alone (glmrob() refuses another family
# for it).
.glmrob_family <- function(fit) {
  fit$family %||% stats::binomial()
}

# The weight of each row of a glmrob fit, as weights() of the same glm: its
# prior weight times its trials. `ni` holds the product, whether the trials
# come from `cbind(s, f)` or are the `weights` of a proportion. The MT and
# Bianco-Yohai fits keep no `ni`, and their rows have no trials.
.glmrob_weights <- function(fit) {
  fit[["ni"]] %||% fit$prior.weights
}

# The label of the variance: that of the estimator of each method.
.glmrob_vcov_label <- function(method) {
  spicy_str(switch(
    method,
    Mqle = "note_vcov_classical_rql",
    BY = ,
    WBY = "note_vcov_classical_by",
    MT = "note_vcov_classical_mt",
    "note_vcov_classical_m" # nocov -- glmrob() has no other method
  ))
}

# The estimator of a Mqle fit: Huber's psi with its tuning constant
# (`tcc`, 1.345 by default), and whether the observations are also
# weighted in the space of the covariates (`weights.on.x` other than
# "none", which makes `w.x` vary). The other methods name their estimator
# in the label of their variance.
.glmrob_estimator <- function(fit) {
  if (!identical(fit$method, "Mqle")) {
    return(NULL)
  }
  wx <- fit$w.x
  list(
    psi = "huber",
    efficiency = NA_real_,
    breakdown = NA_real_,
    tuning = as.numeric(fit$tcc %||% NA_real_),
    x_weights = !is.null(wx) && length(unique(wx)) > 1L
  )
}
