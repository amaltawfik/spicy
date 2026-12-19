# ---------------------------------------------------------------------------
# Phase 6d: as_regression_frame() methods for MASS additions.
#
# Two model classes (beyond polr which is covered in Phase 5b):
#   * negbin  -- MASS::glm.nb() (negative-binomial GLM via ML estimation
#                of theta). Inherits from "glm" / "lm"; the existing
#                .glm method would dispatch on it via fallback but
#                without surfacing the negbin-specific title or theta.
#   * rlm     -- MASS::rlm() M-estimator robust regression. Inherits
#                from "lm" but does NOT carry p-values, DF, or logLik
#                in summary(); requires bespoke Wald-z asymptotic
#                inference + special supports flags.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `negbin` fits (MASS::glm.nb()).
#'
#' Delegates to as_regression_frame.glm() for the heavy lifting, then
#' overlays the negbin-specific title prefix, family-name normalization,
#' and theta dispersion parameter.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.negbin <- function(
  fit,
  vcov = "classical",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = "wald",
  ...,
  model_id = "M1"
) {
  .check_MASS_available()

  # Delegate to the glm method for the bulk of the work.
  frame <- as_regression_frame.glm(
    fit,
    vcov = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    ...
  )

  # Overlay negbin-specific bits.
  frame$info$class <- "negbin"
  frame$info$family$family <- "negbin"
  frame$info$extras$title_prefix <- "Negative-binomial regression"
  frame$info$extras$theta <- as.numeric(fit$theta %||% NA_real_)
  frame$info$extras$se_theta <- as.numeric(fit$SE.theta %||% NA_real_)
  # Dispersion as fit-stat rows: theta (MASS/R convention, a default row;
  # V = mu + mu^2/theta) and its reciprocal alpha (the Stata
  # `nbreg` convention). Smaller theta / larger alpha = stronger
  # overdispersion; Poisson is the theta -> Inf limit.
  frame$info$fit_stats$theta <- as.numeric(fit$theta %||% NA_real_)
  frame$info$fit_stats$alpha <- if (
    is.numeric(fit$theta) &&
      is.finite(fit$theta) &&
      fit$theta > 0
  ) {
    1 / as.numeric(fit$theta)
  } else {
    NA_real_ # nocov
  }
  # No sigma row: the glm path reads 1 from the fixed dispersion of the
  # family object, but a negative binomial's dispersion is the theta row,
  # and "sigma 1.00" above "theta 1.79" would contradict it.
  frame$info$fit_stats$sigma <- NA_real_

  attr(frame, "fit") <- fit
  # The MUTATION boundary: everything above rewrote a frame the glm
  # constructor had already validated, so re-check the state that
  # actually leaves this method.
  validate_regression_frame(frame)
  frame
}


#' `as_regression_frame()` method for `rlm` fits (MASS::rlm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.rlm <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_MASS_available()
  .rlm_refuse_weights(fit)

  coefs <- .rlm_coefs(fit, ci_level = ci_level)
  # AME rows when requested: avg_slopes() on the fit's own variance
  # (vcov.rlm), z like the coefficient rows.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov
  )
  info <- .rlm_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )

  new_regression_frame(coefs, info, fit)
}


# ---- rlm helpers ---------------------------------------------------------

# Weights (dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md).
# rlm keeps `wt.method` in its call only, and summary.rlm() reads it
# there by `object$call$wt.method == "case"`: a method passed by a
# variable or abbreviated ("c") is taken for "inv.var", and a fit by case
# weights gets the standard errors of the other method (0.3 % apart on
# MASS::Boston with weights 1 to 3, where the method written in the call
# gives those of the same rows repeated; 2 % on MASS::birthwt with rows
# of weight 0; MASS 7.3-66). What the variable held when the model was
# fitted cannot be read afterwards: a weighted fit is tabulated when its
# call writes the method in full, or leaves the default.
# Rows of prior weight 0: under "inv.var" (the default) rlm.default()
# multiplies x and y by sqrt(weights). A row of weight 0 becomes a row of
# zeros that stays in the fit, with a residual of 0, and the scale (MAD
# or Huber's proposal 2, n - p) is taken over every row. Coefficients
# 15 % apart from the fit without them on MASS::birthwt with 12 such
# rows. Under "case" the weights multiply the IWLS weights and these rows
# carry none: the table is that of the fit without them.
# The formula interface stores weights of 1 when none was given. Under
# unit weights the two methods are the same fit with the same standard
# errors (gaps of 0 measured), and nothing is refused.
.rlm_refuse_weights <- function(fit) {
  w <- fit$weights
  if (is.null(w) || all(w == 1)) {
    return(invisible(NULL))
  }
  method <- fit$call$wt.method
  if (
    !is.null(method) &&
      !identical(method, "case") &&
      !identical(method, "inv.var")
  ) {
    spicy_abort(
      c(
        "A weighted `rlm` fit must write its `wt.method` in the call, in full.",
        "x" = paste0(
          "`summary.rlm()` reads the method in the call: passed by a ",
          "variable or abbreviated, it is taken for `\"inv.var\"`, and a ",
          "fit by case weights gets the standard errors of the other method."
        ),
        "i" = paste0(
          "Write `wt.method = \"case\"` or `wt.method = \"inv.var\"` in ",
          "the call."
        )
      ),
      class = "spicy_unsupported"
    )
  }
  if (identical(method, "case")) {
    return(invisible(NULL))
  }
  .refuse_zero_weights(
    .zw_count(w),
    "An `rlm` fit with zero weights is not supported.",
    .zw_engine_cause(
      "under `wt.method = \"inv.var\"` its scale is taken over every row"
    )
  )
}

# Build the coefs tibble for an rlm fit. MASS::rlm does not compute
# p-values; we derive Wald-z asymptotic inference. df.residual(rlm)
# is NA, so we report df = Inf and use the normal CI.
.rlm_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit)
  V <- as.matrix(stats::vcov(fit))
  est <- unname(cf)
  se <- sqrt(diag(V))
  nm <- names(cf)

  stat <- est / se
  p_value <- 2 * stats::pnorm(-abs(stat))
  df <- rep(Inf, length(est))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  ci_lower <- est - z_crit * se
  ci_upper <- est + z_crit * se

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

  parent_var <- ifelse(is.na(ft), nm, ft)
  label <- ifelse(is.na(lvl), nm, lvl)

  coefs <- data.frame(
    term = nm,
    parent_var = parent_var,
    label = label,
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, length(nm)),
    estimate_type = rep("B", length(nm)),
    estimate = est,
    std_error = se,
    df = as.numeric(df),
    statistic = stat,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    test_type = rep("z", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .MASS_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Reference-row synthesis (shared between negbin / rlm, though negbin
# uses the glm method's own reference-row path).
.MASS_reference_rows <- function(fit) {
  fts <- detect_factor_terms(fit)
  if (length(fts) == 0L) {
    return(.empty_coefs_frame())
  }
  rows <- list()
  for (ft in fts) {
    if (!isTRUE(ft$reference_dropped)) {
      next
    }
    ref_lvl <- ft$reference_level
    term_name <- paste0(ft$factor_term, ref_lvl)
    ref_pos <- match(ref_lvl, ft$levels) %||% NA_integer_
    rows[[length(rows) + 1L]] <- data.frame(
      term = term_name,
      parent_var = ft$factor_term,
      label = ref_lvl,
      factor_level_pos = as.integer(ref_pos),
      is_ref = TRUE,
      estimate_type = "B",
      estimate = NA_real_,
      std_error = NA_real_,
      df = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      test_type = NA_character_,
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0L) {
    return(.empty_coefs_frame())
  }
  do.call(rbind, rows)
}


.rlm_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  fam <- list(family = "gaussian", link = "identity")
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # An M-estimator minimizes a bounded loss, not a likelihood: no AIC, BIC
  # or log-likelihood, as for lmrob() and glmrob(). stats::AIC() answers
  # only because the class inherits "lm" (logLik.lm(), the Gaussian
  # likelihood of the residuals at estimates that do not maximize it).
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    sigma = tryCatch(as.numeric(fit$s), error = function(e) NA_real_),
    nobs = as.integer(stats::nobs(fit))
  )

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    # M-estimation minimizes a bounded loss, not a likelihood and not a
    # residual sum of squares: there is no likelihood-ratio test and no
    # partial F to build a nested comparison from. anova.rlm returns a
    # table with the F and Pr(>F) cells deliberately EMPTY, and
    # summary()$r.squared is a logical NA. The flag said TRUE anyway, so
    # `nested = TRUE` on an rlm hierarchy rendered a table with no change
    # rows at all and no word about why (register n. 244(c)).
    nested_lrt = FALSE,
    exponentiate = FALSE,
    standardise_refit = FALSE
  )

  psi_label <- .rlm_psi_label(fit)

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    # `method = "MM"` starts from an S estimate and ends with an M step of
    # Tukey's bisquare: an MM-estimator (Yohai 1987), as lmrob() names it.
    title_prefix = if (identical(.rlm_method(fit), "MM")) {
      "Robust linear regression (MM-estimator)"
    } else {
      "Robust linear regression (M-estimator)"
    },
    exp_applied = FALSE,
    exp_header = NA_character_,
    psi_function = psi_label,
    # The psi function, named in the note as for lmrob().
    robust_estimator = if (!is.na(psi_label)) {
      list(psi = tolower(psi_label), x_weights = FALSE)
    },
    scale = as.numeric(fit$s %||% NA_real_)
  )

  list(
    class = "rlm",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_m"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# The `method` of an rlm fit, "M" (the default) or "MM", as its call gives
# it; a method passed through a variable reads as the default.
.rlm_method <- function(fit) {
  m <- fit$call$method
  if (is.character(m) && length(m) == 1L) m else "M"
}

# Friendly label for the psi (weight) function on an rlm fit. MASS
# defaults to Huber; alternative options are bisquare and hampel.
# Identify by identity comparison against MASS's exported psi.* functions.
.rlm_psi_label <- function(fit) {
  psi <- fit$psi
  if (is.null(psi) || !is.function(psi)) {
    return(NA_character_)
  }
  if (!spicy_pkg_available("MASS")) {
    return(NA_character_) # nocov
  }
  if (identical(psi, MASS::psi.huber)) {
    return("Huber")
  }
  if (identical(psi, MASS::psi.bisquare)) {
    return("Bisquare")
  }
  if (identical(psi, MASS::psi.hampel)) {
    return("Hampel")
  }
  NA_character_
}
