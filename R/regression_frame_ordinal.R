# ---------------------------------------------------------------------------
# Phase 5b: as_regression_frame() methods for ordinal regression.
#
# Two model classes:
#   * polr    -- MASS proportional odds (cumulative link). One block of
#                predictor coefficients (PO assumption: shared across
#                cumulative comparisons) + (k - 1) ordered thresholds.
#                summary(fit) DOES NOT compute p-values (only Value /
#                Std. Error / t value); we derive Wald-z p-values.
#   * clm     -- ordinal::clm cumulative link (PO by default; supports
#                partial-PO + scale effects, but we surface only the
#                location-shift effects in the coefs table for now).
#                summary(fit)$coefficients carries z + Pr(>|z|) natively.
#
# Both classes:
#   * No (Intercept) row in coefs -- the (k - 1) ordered thresholds
#     replace it. Thresholds are stashed in info$extras$thresholds
#     (a data.frame with columns term, estimate, std_error, statistic,
#     p_value) so a future renderer can emit them as a separate block.
#   * Wald z-asymptotic inference (test_type = "z", df = Inf).
#   * outcome_level stays NA for the PO coefs -- by the PO assumption
#     each effect is shared across all cumulative comparisons. The
#     k response levels are stashed in info$extras$response_levels.
#   * Family hardcoded `list(family = "cumulative", link = <link>)`
#     where link is "logit" / "probit" / "cloglog" / "loglog" /
#     "cauchit" depending on the engine slot (polr: fit$method,
#     clm: fit$link).
#   * Exponentiation (supports$exponentiate = TRUE) gives odds ratios
#     for the logit link and hazard ratios for cloglog. The cloglog HR
#     is exp(-B): the cumulative parametrization
#     cloglog P(Y <= j) = zeta_j - xB places the grouped-event hazard
#     on -B (Prentice & Gloeckler 1978), so the central
#     .apply_exp_to_frame() negates before exponentiating.
# ---------------------------------------------------------------------------

# The number of observations of an ordinal fit, as an integer. Its nobs()
# is the sum of its weights: under weights scaled to mean 1 that sum can
# fall short of the number of rows by a rounding error, and as.integer()
# alone would count one row less.
.nobs_rounded <- function(fit) {
  as.integer(round(stats::nobs(fit)))
}

#' `as_regression_frame()` method for `polr` fits (MASS::polr()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.polr <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_MASS_available()
  .refuse_no_model_frame(fit)
  # A fit made without `Hess = TRUE` leaves with the Hessian evaluated on
  # the model frame it keeps: every vcov() below reads that matrix.
  fit <- .polr_with_hessian(fit)

  # Profile CIs are model-based (confint.polr); a robust vcov takes precedence
  # -- its Wald-robust CIs overwrite them below -- so only profile under a
  # model-based vcov.
  eff_ci_method <- if (.is_model_vcov(vcov)) {
    ci_method %||% "wald"
  } else {
    "wald"
  }
  coefs <- .polr_coefs(fit, ci_level = ci_level, ci_method = eff_ci_method)
  failed <- isTRUE(attr(coefs, "profile_failed"))
  # The robust matrix, computed once when the term tests read it too.
  vc <- .partial_chi2_vcov(fit, vcov, cluster, show_columns)
  # CR* -> sandwich::vcovCL cluster sandwich (Wald z); a no-op for the default.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    vc = vc
  )
  # The term-level chi-square (regression_partial.R).
  pc <- .attach_partial_chi2_ml(coefs, fit, show_columns, vc, model_id)
  coefs <- pc$coefs
  # Per-category AME on P(Y = k): avg_slopes() returns one row per
  # (predictor, category), rendered as per-category blocks.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  info <- .polr_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  info <- .record_profile_failure(info, failed)
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_
    )
    # The Thresholds block follows the same estimator: its SE / z / p /
    # CI come from the same full vcovCL matrix as the slopes, so the
    # footer's "cluster-robust" claim covers every rendered row.
    info$extras$thresholds <- .reweight_thresholds_robust(
      info$extras$thresholds,
      fit,
      vcov,
      cluster
    )
  }
  info$extras$partial_chi2_test <- pc$test

  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `clm` fits (ordinal::clm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.clm <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_ordinal_available()
  .refuse_no_model_frame(fit)

  # Partial-proportional-odds clm fits (nominal = ~ ...) ARE supported: the
  # non-proportional terms render as a labeled "Non-proportional effects" block
  # (one coefficient per cut-point). But robust / cluster SEs are NOT available
  # for them -- `ordinal` provides no estimating functions (estfun) for the
  # nominal part, so `sandwich` / `clubSandwich` cannot build the sandwich.
  # Refuse a robust `vcov` cleanly (classical is available) rather than erroring
  # deep inside sandwich.
  is_ppo <- !is.null(fit$nom.terms)
  if (is_ppo && !.is_model_vcov(vcov)) {
    spicy_abort(
      c(
        sprintf(
          paste0(
            "A robust `vcov` (\"%s\") is not available for a ",
            "partial-proportional-odds `clm` fit (`nominal = ~ ...`)."
          ),
          vcov
        ),
        "i" = paste0(
          "`sandwich` / `clubSandwich` have no estimating functions ",
          "for the non-proportional (nominal) terms. Use the default ",
          "model-based SEs, or drop `nominal` for a proportional-odds ",
          "fit."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }

  # Profile CIs are model-based (confint.clm); a robust vcov takes precedence,
  # so only profile under a model-based vcov.
  eff_ci_method <- if (.is_model_vcov(vcov)) {
    ci_method %||% "wald"
  } else {
    "wald"
  }
  coefs <- .clm_coefs(fit, ci_level = ci_level, ci_method = eff_ci_method)
  failed <- isTRUE(attr(coefs, "profile_failed"))
  # CR* -> sandwich::vcovCL cluster sandwich (Wald z); a no-op for the default.
  # coef(clm) orders thresholds before slopes; only the slope rows live in
  # coefs, and `match` selects their (offset) positions in the full vcovCL.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z"
  )
  # Per-category AME on P(Y = k): one row per (predictor, category).
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  info <- .clm_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  info <- .record_profile_failure(info, failed)
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_
    )
    # Thresholds follow the same estimator (see the polr method): PPO
    # fits never reach here (scale / nominal components are gated to
    # classical), so thr$term always matches the vcovCL rownames.
    info$extras$thresholds <- .reweight_thresholds_robust(
      info$extras$thresholds,
      fit,
      vcov,
      cluster
    )
  }

  new_regression_frame(coefs, info, fit)
}


# ordinal's clmm() swaps the cloglog and loglog links on its
# single-random-intercept path only (runehaubo/ordinal#76): one bar term
# whose left side is 1, without `clmm.control(useMatrix = TRUE)`
# (`use.ssr` in ordinal::clmm()). Every other random structure goes
# through the general Laplace code, which fits the link it is asked for.
# Measured on ordinal 2026.7.26 against glmmTMB's ordinal cloglog family
# on ordinal::wine.
.clmm_ssr_path <- function(fit) {
  length(fit$ST) == 1L &&
    identical(rownames(as.matrix(fit$ST[[1L]])), "(Intercept)") &&
    !isTRUE(fit$control$useMatrix)
}

# Whether the installed ordinal swaps the two links, detected once per
# session rather than read from its version: when the links are swapped,
# the general-path cloglog fit (useMatrix = TRUE) has the logLik of the
# single-intercept LOGLOG fit, not of the single-intercept cloglog fit.
# One general-path fit (about 2.5 s on ordinal::wine) and two fast
# single-intercept fits, the first time only.
# NA when the detection fails, so callers can decline rather than guess.
.clmm_link_swap_cache <- new.env(parent = emptyenv())

.clmm_links_swapped <- function() {
  if (!exists("swapped", envir = .clmm_link_swap_cache, inherits = FALSE)) {
    .clmm_link_swap_cache$swapped <- tryCatch(
      {
        wine <- ordinal::wine
        ll <- function(link, use_matrix) {
          fit <- ordinal::clmm(
            rating ~ temp + (1 | judge),
            data = wine,
            link = link,
            control = ordinal::clmm.control(useMatrix = use_matrix)
          )
          as.numeric(stats::logLik(fit))
        }
        gen <- ll("cloglog", TRUE)
        abs(gen - ll("loglog", FALSE)) < abs(gen - ll("cloglog", FALSE))
      },
      error = function(e) NA
    )
  }
  .clmm_link_swap_cache$swapped
}

# The link a clmm fit actually estimated: the link of its call, except
# cloglog and loglog on the swapping path. NA when that cannot be told.
.clmm_fitted_link <- function(fit) {
  link <- fit$link
  if (!link %in% c("cloglog", "loglog") || !.clmm_ssr_path(fit)) {
    return(link)
  }
  swapped <- .clmm_links_swapped()
  if (is.na(swapped)) {
    return(NA_character_)
  }
  if (swapped) {
    switch(link, cloglog = "loglog", loglog = "cloglog")
  } else {
    link
  }
}


#' `as_regression_frame()` method for `clmm` fits (ordinal::clmm()).
#'
#' The clm frame plus the random part: location coefficients as rows, the
#' cut-points in `info$extras$thresholds`, the variance components in
#' `info$random_effects`. Wald z inference throughout (confint.clmm has no
#' profile route), no robust vcov (`ordinal` ships no estimating functions
#' for clmm) and no AME (`marginaleffects` does not support the class).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.clmm <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  exponentiate = FALSE,
  model_id = "M1",
  ...
) {
  .check_ordinal_available()
  .refuse_no_model_frame(fit)
  # The clm rule reads exp(-B) of a cumulative cloglog as a hazard ratio.
  # Not for a clmm fit on the single-random-intercept path, where the
  # cloglog and loglog links are swapped (.clmm_fitted_link()): there the
  # coefficients of a "cloglog" fit are not log hazard ratios, and the
  # ratio is refused rather than mislabeled. The title names the link the
  # call asked for without claiming proportional hazards, and the null of
  # the random-effects LR test is refitted with the link clmm actually
  # fitted (.null_lrt_clmm()).
  if (
    isTRUE(exponentiate) &&
      identical(fit$link, "cloglog") &&
      !identical(.clmm_fitted_link(fit), "cloglog")
  ) {
    spicy_abort(
      c(
        paste0(
          "`exponentiate = TRUE` is not available for a `clmm` fit with ",
          "the cloglog link."
        ),
        "i" = paste0(
          "With a single random intercept, `ordinal::clmm()` fits the ",
          "loglog link when asked for cloglog, so exp(-B) is not a hazard ",
          "ratio."
        ),
        "i" = paste0(
          "`glmmTMB::glmmTMB(family = glmmTMB::ordinal(\"cloglog\"))` fits ",
          "the cumulative cloglog model, or report the link-scale ",
          "coefficients."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  # The public gate refuses a robust vcov for clmm up front; this guard
  # covers a direct call, which would otherwise print model-based SEs
  # under a robust label.
  if (!.is_model_vcov(vcov)) {
    spicy_abort(
      sprintf("`vcov = \"%s\"` is not available for `clmm` models.", vcov),
      class = "spicy_unsupported_vcov"
    )
  }
  # summary.clmm carries z + p for the location rows, as summary.clm does,
  # so the clm builder reads them unchanged (Wald only).
  coefs <- .clm_coefs(fit, ci_level = ci_level, ci_method = "wald")
  info <- .clmm_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    model_id = model_id
  )
  new_regression_frame(coefs, info, fit)
}


# ---- Availability guards --------------------------------------------------

.check_MASS_available <- function() {
  .spicy_require("MASS", "A polr fit")
}

.check_ordinal_available <- function() {
  .spicy_require("ordinal", "A clm fit")
}


# ---- polr helpers ---------------------------------------------------------

# An ordinal fit made with `model = FALSE` keeps no model frame. MASS reads
# the data named in the call again for the standard errors (without `Hess =
# TRUE`), the null model of the pseudo-R2 of another data set was shown as
# its own, and the AME rows of a factor carried its name without a level.
.refuse_no_model_frame <- function(fit) {
  if (!is.null(fit[["model"]])) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf("This `%s` fit keeps no model frame.", class(fit)[1L]),
      "x" = paste0(
        "Its table would read the data named in the call again, which may ",
        "have changed since the fit."
      ),
      "i" = "Fit the model with `model = TRUE`, the default."
    ),
    class = "spicy_unsupported"
  )
}

# A polr fitted without `Hess = TRUE` keeps no Hessian, and vcov() of
# MASS then refits the model on the data named in the call, read again
# where vcov() is called. Rows dropped or a variable recoded since the
# fit give the standard errors of another model, with no warning (off by
# 45 % and by 50 % on the two cases replayed on 2026-12-19). A fit made
# inside a function, one read from a file in a session without its data
# and one that dropped an aliased column stop on an R error.
#
# The Hessian is evaluated here instead, once, on the model frame the fit
# keeps: polr() is called on the response, the design matrix, the weights
# and the offset of that frame, started at the estimates and stopped
# before its first iteration (`maxit = 0`), so it returns the Hessian at
# the estimates of the fit. The fit leaves with that Hessian: the
# cut-points, the sandwich and the AME then read the same matrix, and
# MASS refits nothing.
#
# Measured on 23 fits (five links, weights, zero weights, a subset, an
# offset, interactions, contrasts, missing rows, an aliased column): the
# standard errors are those of the same model fitted with `Hess = TRUE`
# within 3e-14, where the refit of MASS moves them by up to 9e-6.
.polr_with_hessian <- function(fit) {
  if (!is.null(fit[["Hessian"]])) {
    return(fit)
  }
  at <- tryCatch(
    .polr_at_estimates(fit, fit[["model"]]),
    error = function(e) e
  )
  why <- if (inherits(at, "error")) {
    conditionMessage(at)
  } else if (!.polr_same_deviance(at$deviance, fit$deviance)) {
    "The deviance at the estimates is not that of the fit."
  }
  if (!is.null(why)) {
    spicy_abort(
      c(
        "The Hessian of this `polr` fit cannot be computed on its model frame.",
        "x" = why,
        "i" = paste0(
          "A fit made with `Hess = TRUE` keeps its Hessian, and is read as ",
          "it is."
        )
      ),
      class = "spicy_unsupported"
    )
  }
  H <- at$Hessian
  nm <- c(names(fit$coefficients), names(fit$zeta))
  dimnames(H) <- list(nm, nm)
  fit$Hessian <- H
  fit
}

# The polr of a fit evaluated at its estimates on its model frame `mf`.
# The design matrix is built as polr() built it and keeps the columns of
# the coefficients, which leaves out a column polr() dropped as aliased.
.polr_at_estimates <- function(fit, mf) {
  X <- stats::model.matrix(fit$terms, mf, fit$contrasts)
  X <- X[, names(fit$coefficients), drop = FALSE]
  y <- stats::model.response(mf)
  w <- stats::model.weights(mf) %||% 1
  off <- stats::model.offset(mf) %||% 0
  d <- data.frame(y = y, w = w, off = off)
  f <- if (ncol(X) > 0L) {
    d$X <- X
    y ~ X + offset(off)
  } else {
    y ~ offset(off)
  }
  MASS::polr(
    f,
    data = d,
    weights = w,
    start = c(fit$coefficients, fit$zeta),
    Hess = TRUE,
    method = fit$method,
    control = list(maxit = 0)
  )
}

# TRUE when the deviance at the estimates on the model frame is that of
# the fit. Both are the same function at the same point, and their gap was
# exactly 0 on the 23 fits of 2026-12-19: a relative gap over 1e-8 says
# the frame is no longer the data of the fit.
.polr_same_deviance <- function(at, fitted) {
  isTRUE(abs(at - fitted) <= 1e-8 * max(1, abs(fitted)))
}

# Build the coefs tibble for a polr fit. Predictor coefs only --
# thresholds (fit$zeta) go into info$extras$thresholds.
.polr_coefs <- function(fit, ci_level, ci_method = "wald") {
  cf <- stats::coef(fit) # excludes thresholds by construction
  V_full <- as.matrix(stats::vcov(fit))
  # Subset vcov to predictor coefs only.
  V <- V_full[names(cf), names(cf), drop = FALSE]
  est <- unname(cf)
  se <- sqrt(diag(V))
  nm <- names(cf)

  # polr ships t-values but NO p-values. The MLE is asymptotic, so the
  # canonical Wald is z = est / se with p = 2 * pnorm(-abs(z)).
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

  # as.character(): ifelse() returns its TEST vector, untouched, when the
  # test is empty -- so with no predictor coefficients at all these two
  # come back logical(0), not character(0), and the frame's `parent_var`
  # and `label` columns silently change type. An ordinal fit is exactly
  # where that happens: `y ~ 1` is a legal model whose coef() holds the
  # cut-points only, so `nm` is empty and every column below is
  # zero-length.
  parent_var <- as.character(ifelse(is.na(ft), nm, ft))
  label <- as.character(ifelse(is.na(lvl), nm, lvl))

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

  ref_rows <- .ordinal_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  nonprop <- .ordinal_nonprop_rows(fit, ci_level)
  # polr fits never carry alpha.mat, so .ordinal_nonprop_rows() is always
  # NULL here; the branch is kept for structural symmetry with .clm_coefs
  # (where partial-PO clm fits do reach it).
  if (!is.null(nonprop)) {
    coefs <- .rbind_union(coefs, nonprop) # nocov
  }
  .ordinal_maybe_profile_ci(coefs, fit, ci_level, ci_method)
}


# When ci_method == "profile", replace the Wald predictor CIs with profile-
# likelihood CIs from confint(fit). The point estimate / SE / statistic /
# p-value stay Wald -- profile is a CI-only refinement, matching the glm path
# and MASS::confint.glm / parameters::ci(method = "profile"). confint.polr /
# confint.clm cover the location coefficients only, not the cut-points (the
# thresholds stay Wald). Robust to confint()'s single-predictor vector shape;
# all-or-nothing, with a spicy_fallback warning + Wald CIs if profiling fails,
# which the attribute `profile_failed` records.
# Called only under a model-based vcov (a robust vcov takes precedence, so the
# caller passes ci_method = "wald" then).
.ordinal_maybe_profile_ci <- function(coefs, fit, ci_level, ci_method) {
  if (!identical(ci_method, "profile")) {
    return(coefs)
  }
  prow <- which(!coefs$is_ref & !is.na(coefs$estimate))
  if (length(prow) == 0L) {
    return(coefs)
  }

  pci <- tryCatch(
    suppressMessages(suppressWarnings(stats::confint(fit, level = ci_level))),
    error = function(e) NULL
  )
  # confint() returns a named length-2 vector when there is a single predictor.
  if (!is.null(pci) && !is.matrix(pci)) {
    pci <- if (length(pci) == 2L && length(prow) == 1L) {
      matrix(pci, nrow = 1L, dimnames = list(coefs$term[prow], NULL))
    } else {
      NULL
    }
  }
  if (is.null(pci) || !is.matrix(pci) || ncol(pci) != 2L) {
    spicy_warn(
      c(
        "Profile-likelihood CI computation failed; falling back to Wald CI.",
        "i" = paste0(
          "Profile CIs use confint.polr / confint.clm; verify the ",
          "fit converged cleanly."
        )
      ),
      class = "spicy_fallback"
    )
    return(structure(coefs, profile_failed = TRUE))
  }
  # Per row: profile the coefficients confint() returns (the PO / location
  # terms), and LEAVE Wald for any it does not -- notably the non-proportional
  # (nominal) terms of a partial-PO clm, which confint.clm does not profile.
  idx <- match(coefs$term[prow], rownames(pci))
  hit <- !is.na(idx)
  if (!any(hit)) {
    spicy_warn(
      c(
        "Profile-likelihood CI computation failed; falling back to Wald CI.",
        "i" = paste0(
          "Profile CIs use confint.polr / confint.clm; verify the ",
          "fit converged cleanly."
        )
      ),
      class = "spicy_fallback"
    )
    return(structure(coefs, profile_failed = TRUE))
  }
  coefs$ci_lower[prow[hit]] <- pci[idx[hit], 1L]
  coefs$ci_upper[prow[hit]] <- pci[idx[hit], 2L]
  coefs
}


# The intervals of a model whose profile failed are Wald: `ci_method` says
# it, and `profile_failed` has the note say it, the call having asked for
# profile intervals.
.record_profile_failure <- function(info, failed) {
  if (failed) {
    info$ci_method <- "wald"
    info$extras$profile_failed <- TRUE
  }
  info
}

# Build the info list for a polr fit. Thresholds (fit$zeta) go into
# info$extras$thresholds as a data.frame with Wald-z inference.
.polr_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  link <- fit$method %||% "logistic"
  link_short <- .polr_link_short(link)
  fam <- list(family = "cumulative", link = link_short)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  pr2 <- .ordinal_pseudo_r2(fit)
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    pseudo_r2_mcfadden = pr2$mcfadden,
    pseudo_r2_nagelkerke = pr2$nagelkerke,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ),
    sigma = NA_real_,
    nobs = .nobs_rounded(fit)
  )

  supports <- list(
    ame = TRUE,
    # The term-level chi-square (`partial_chi2`, regression_partial.R).
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE, # OR for logit link; ratio for others
    standardise_refit = FALSE
  )

  thresholds <- .polr_thresholds(fit)

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = .ordinal_title_prefix(link),
    exp_applied = FALSE,
    exp_header = NA_character_,
    response_levels = as.character(fit$lev %||% character(0)),
    thresholds = thresholds
  )

  list(
    class = "polr",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = .nobs_rounded(fit),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Extract the (k - 1) ordered thresholds from a polr fit as a data.frame
# with Wald-z inference. The threshold variances live in vcov(fit)
# under names matching fit$zeta.
# Under a cluster-robust vcov the slope rows are reweighted from the
# sandwich::vcovCL matrix; the (k - 1) cut-point rows must follow --
# the SAME full-model matrix carries their rows/columns (polr: zeta
# after the slopes; clm: alpha before them), and leaving them on the
# classical vcov would print model-based SEs under a footer declaring
# the whole table cluster-robust (a partial mislabel). The z / p / CI
# of the rendered Thresholds block all flow from this df's std_error,
# so reweighting here propagates everywhere.
.reweight_thresholds_robust <- function(thr, fit, vcov_type, cluster) {
  if (is.null(thr) || !is.data.frame(thr) || nrow(thr) == 0L) {
    return(thr) # nocov
  }
  vc <- tryCatch(
    compute_model_vcov(fit, type = vcov_type, cluster = cluster),
    error = function(e) NULL # nocov
  )
  if (is.null(vc)) {
    return(thr) # nocov
  }
  vc <- as.matrix(vc)
  idx <- match(thr$term, rownames(vc))
  if (anyNA(idx)) {
    return(thr) # nocov
  }
  thr$std_error <- unname(sqrt(diag(vc)[idx]))
  # Same law as the frame the thresholds arrived in: recomputing the p in
  # `pnorm` here would put a normal p on a row whose interval is a t.
  df <- thr$df %||% rep(Inf, nrow(thr))
  thr$statistic <- thr$estimate / thr$std_error
  thr$p_value <- 2 * stats::pt(-abs(thr$statistic), df = df)
  thr
}


# The cut-points of a cumulative-link fit, with the reference
# distribution of the block carried IN the frame.
#
# `df` / `test` default to the asymptotic normal every maximum-likelihood
# cumulative-link fit uses, so polr and clm are byte-identical
# (`2 * pt(-|t|, Inf)` IS `2 * pnorm(-|t|)`). A design-weighted fit passes
# its own residual degrees of freedom, and then the statistic, the p and
# the interval of a threshold row all come from that one distribution --
# the whole point of parameterizing here rather than at the row-building
# step, which only ever computed the interval.
.polr_thresholds <- function(fit, df = Inf, test = "z") {
  zeta <- fit$zeta %||% numeric(0)
  # nocov: polr requires >= 3 response levels, so zeta always has >= 2
  # thresholds; an empty zeta is structurally impossible for a valid fit.
  if (length(zeta) == 0L) {
    return(data.frame())
  }
  V <- as.matrix(stats::vcov(fit))
  zeta_names <- names(zeta)
  # zeta names are present in vcov rownames for polr.
  se <- sqrt(diag(V)[zeta_names])
  .threshold_frame(
    term = zeta_names,
    estimate = unname(zeta),
    std_error = unname(se),
    df = df,
    test = test
  )
}


# One threshold frame, one reference distribution. `statistic` and
# `p_value` are derived here so no caller can compute them under a law
# the interval does not share.
.threshold_frame <- function(term, estimate, std_error, df, test) {
  stat <- estimate / std_error
  data.frame(
    term = term,
    estimate = estimate,
    std_error = std_error,
    statistic = stat,
    p_value = 2 * stats::pt(-abs(stat), df = df),
    df = rep(as.numeric(df), length(term)),
    test_type = rep(test, length(term)),
    stringsAsFactors = FALSE
  )
}


.polr_link_short <- function(method) {
  switch(
    method,
    logistic = "logit",
    probit = "probit",
    cloglog = "cloglog",
    loglog = "loglog",
    cauchit = "cauchit",
    method # nocov: polr$method is always one of the 5 links above
  )
}

# The title of a cumulative-link model, one source for polr, clm, clmm,
# svyolr and stan_polr, so they read alike: the link spelled out (polr
# calls the logit "logistic"; a flexible clm link, Aranda-Ordaz or
# log-gamma, is already a name), "mixed-effects" when the model has
# random effects, and the restriction the link implies in parentheses
# (.ordinal_assumption_label()).
.ordinal_title_prefix <- function(link, common = TRUE, mixed = FALSE) {
  words <- switch(
    link,
    logistic = ,
    logit = "logit",
    probit = "probit",
    cloglog = "complementary log-log",
    loglog = "log-log",
    cauchit = "cauchit",
    link
  )
  paste0(
    "Cumulative ",
    words,
    if (mixed) " mixed-effects",
    " regression (",
    .ordinal_assumption_label(link, common = common),
    ")"
  )
}


# The shared-slopes restriction is named by its link: "proportional
# odds" only exists under logit; the cloglog cumulative model is the
# proportional-hazards (grouped survival) model (McCullagh 1980); for
# the other links the link-neutral name is the parallel-slopes
# assumption (Long 1997's parallel regression). Titling a probit fit
# "proportional odds" would name a quantity the model does not have.
# `common`: for each effect, whether it is the same at every cut-point. An
# effect freed by clm's `nominal =` or VGAM's `parallel =` is not: the
# restriction is partial when some are freed, absent when all are (Agresti
# 2010, p. 77-79).
.ordinal_assumption_label <- function(link, common = TRUE) {
  base <- switch(
    link,
    logistic = ,
    logit = "proportional odds",
    cloglog = "proportional hazards",
    "parallel slopes"
  )
  if (all(common)) {
    base
  } else if (any(common)) {
    paste("partial", base)
  } else {
    paste0("non-", base)
  }
}


# ---- clm helpers ----------------------------------------------------------

# Build the coefs tibble for a clm fit. Predictor coefs (fit$beta) only.
# Thresholds (fit$alpha) go into info$extras$thresholds.
.clm_coefs <- function(fit, ci_level, ci_method = "wald") {
  beta <- fit$beta
  if (is.null(beta) || length(beta) == 0L) {
    # Every predictor can be in `nominal =`: its effects are then all there is.
    return(.ordinal_nonprop_rows(fit, ci_level) %||% .empty_coefs_frame())
  }
  V_full <- as.matrix(stats::vcov(fit))
  nm <- names(beta)
  # An aliased predictor (rank-deficient design, `fit$aliased`) keeps
  # its NA coefficient in `fit$beta` but is DROPPED from `vcov()`, so
  # indexing the matrix by `names(beta)` is an out-of-bounds error.
  # Rebuild the full-size matrix with NA in the aliased entries: the
  # row then renders as undefined, like the lm / glm families.
  keep <- intersect(nm, rownames(V_full))
  V <- matrix(
    NA_real_,
    length(nm),
    length(nm),
    dimnames = list(nm, nm)
  )
  V[keep, keep] <- V_full[keep, keep, drop = FALSE]
  est <- unname(beta)
  se <- sqrt(diag(V))

  # summary(clm)$coefficients carries Estimate, Std. Error, z value,
  # Pr(>|z|). The predictor rows are the ones whose name matches beta.
  sm <- tryCatch(summary(fit)$coefficients, error = function(e) NULL)
  if (
    !is.null(sm) &&
      all(c("z value", "Pr(>|z|)") %in% colnames(sm)) &&
      all(nm %in% rownames(sm))
  ) {
    stat <- unname(sm[nm, "z value"])
    p_value <- unname(sm[nm, "Pr(>|z|)"])
  } else {
    stat <- est / se # nocov
    p_value <- 2 * stats::pnorm(-abs(stat)) # nocov
  }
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

  # as.character(): ifelse() returns its TEST vector, untouched, when the
  # test is empty -- so with no predictor coefficients at all these two
  # come back logical(0), not character(0), and the frame's `parent_var`
  # and `label` columns silently change type. An ordinal fit is exactly
  # where that happens: `y ~ 1` is a legal model whose coef() holds the
  # cut-points only, so `nm` is empty and every column below is
  # zero-length.
  parent_var <- as.character(ifelse(is.na(ft), nm, ft))
  label <- as.character(ifelse(is.na(lvl), nm, lvl))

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

  ref_rows <- .ordinal_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  nonprop <- .ordinal_nonprop_rows(fit, ci_level)
  if (!is.null(nonprop)) {
    coefs <- .rbind_union(coefs, nonprop)
  }
  .ordinal_maybe_profile_ci(coefs, fit, ci_level, ci_method)
}


# Scale (dispersion) coefficient rows for a heteroskedastic clm fit
# (`scale = ~`). `fit$zeta` holds one coefficient per scale term; they act on
# LOG(sigma) of the latent variable, so exp(zeta) is a ratio of latent standard
# deviations -- NOT an odds ratio. They render as their own "Scale effects"
# block; the footer states the scale. Returns NULL for location-only clm fits.
# The class guard is load-bearing, not defensive: MASS::polr stores its
# THRESHOLDS in `fit$zeta` (a name collision with clm, whose thresholds are
# `alpha`), so reading `zeta` off a polr fit would fabricate a scale block
# out of the cut-points. Without this block a `scale = ~` fit rendered as if
# the scale part did not exist -- an estimated component silently missing
# from the table.
.clm_scale_rows <- function(fit, ci_level) {
  if (!inherits(fit, "clm")) {
    return(NULL)
  }
  zeta <- fit$zeta
  if (is.null(zeta) || length(zeta) == 0L) {
    return(NULL)
  }
  sm <- tryCatch(summary(fit)$coefficients, error = function(e) NULL)
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  # summary.clm stacks thresholds, location, then scale rows: the scale block
  # is the LAST length(zeta) rows (its names repeat the location ones).
  sm_scale <- if (!is.null(sm) && nrow(sm) >= length(zeta)) {
    sm[seq.int(nrow(sm) - length(zeta) + 1L, nrow(sm)), , drop = FALSE]
  } else {
    NULL # nocov
  }
  out <- list()
  for (i in seq_along(zeta)) {
    est <- unname(zeta[i])
    if (!is.null(sm_scale) && "Std. Error" %in% colnames(sm_scale)) {
      se <- unname(sm_scale[i, "Std. Error"])
      stat <- unname(sm_scale[i, "z value"])
      p <- unname(sm_scale[i, "Pr(>|z|)"])
    } else {
      # nocov start -- summary.clm always reports Std. Error for the
      # scale block (sm_scale is NULL only via the unreachable arm above)
      se <- NA_real_
      stat <- NA_real_
      p <- NA_real_
      # nocov end
    }
    out[[length(out) + 1L]] <- data.frame(
      term = paste0("scale_", names(zeta)[i]),
      parent_var = .REG_BLOCK_SCALE,
      label = names(zeta)[i],
      factor_level_pos = i,
      is_ref = FALSE,
      estimate_type = "B",
      estimate = est,
      std_error = se,
      df = Inf,
      statistic = stat,
      p_value = p,
      ci_lower = est - z_crit * se,
      ci_upper = est + z_crit * se,
      test_type = "z",
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}


# Non-proportional (nominal) coefficient rows for a partial-proportional-odds
# clm fit (`nominal = ~`). `fit$alpha.mat` is a [term x cut-point] matrix; its
# "(Intercept)" row is the baseline thresholds (handled by .clm_thresholds), and
# every other row is a predictor with a SEPARATE coefficient per cut-point. Each
# such coefficient becomes a "B" row in a "Non-proportional effects" block,
# named `<cut>.<term>` (matching summary / vcov), with Wald inference
# (confint.clm does not profile the nominal terms). clm fits
# link(P(Y <= j)) = theta_j - x'beta + u'tau_j; the rows show gamma_j = -tau_j,
# the sign of the other coefficients, so that a positive one makes the
# categories above the cut-point more likely. These rows exponentiate
# normally (an OR per cut-point). Returns NULL for PO / scale clm and for polr
# (no `alpha.mat`) -- so it is a safe no-op on the shared coef-builder path.
.ordinal_nonprop_rows <- function(fit, ci_level) {
  am <- fit$alpha.mat
  if (is.null(am)) {
    return(NULL)
  }
  nom_terms <- setdiff(rownames(am), "(Intercept)")
  if (length(nom_terms) == 0L) {
    return(NULL)
  }
  cuts <- colnames(am)
  sm <- tryCatch(summary(fit)$coefficients, error = function(e) NULL)
  have_sm <- !is.null(sm) &&
    all(c("Std. Error", "z value", "Pr(>|z|)") %in% colnames(sm))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  out <- list()
  pos <- 0L
  for (t in nom_terms) {
    for (cut in cuts) {
      cname <- paste0(cut, ".", t)
      est <- -unname(am[t, cut])
      if (have_sm && cname %in% rownames(sm)) {
        se <- unname(sm[cname, "Std. Error"])
        stat <- -unname(sm[cname, "z value"])
        p <- unname(sm[cname, "Pr(>|z|)"])
      } else {
        # nocov start -- summary.clm names nominal rows `<cut>.<term>`
        # exactly, so the lookup always succeeds on a partial-PO fit
        se <- NA_real_
        stat <- NA_real_
        p <- NA_real_
        # nocov end
      }
      pos <- pos + 1L
      out[[length(out) + 1L]] <- data.frame(
        term = cname,
        parent_var = .REG_BLOCK_NPO,
        label = paste0(t, " @ ", .prettify_threshold_label(cut)),
        factor_level_pos = pos,
        is_ref = FALSE,
        estimate_type = "B",
        estimate = est,
        std_error = se,
        df = Inf,
        statistic = stat,
        p_value = p,
        ci_lower = est - z_crit * se,
        ci_upper = est + z_crit * se,
        test_type = "z",
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, out)
}


# Build the info list for a clm fit. Thresholds (fit$alpha) go into
# info$extras$thresholds.
.clm_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  link <- fit$link %||% "logit"
  fam <- list(family = "cumulative", link = link)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  pr2 <- .ordinal_pseudo_r2(fit)
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    pseudo_r2_mcfadden = pr2$mcfadden,
    pseudo_r2_nagelkerke = pr2$nagelkerke,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ),
    sigma = NA_real_,
    nobs = .nobs_rounded(fit)
  )

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE,
    standardise_refit = FALSE
  )

  thresholds <- .clm_thresholds(fit)
  scale_effects <- .clm_scale_rows(fit, ci_level)

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = .ordinal_title_prefix(
      link,
      # `nominal = ~1` frees the thresholds, no effect. An effect given in
      # both formulas is freed, and NA in `beta`.
      common = rep(
        c(TRUE, FALSE),
        c(
          sum(!is.na(fit$beta)),
          sum(rownames(fit$alpha.mat) != "(Intercept)")
        )
      )
    ),
    exp_applied = FALSE,
    exp_header = NA_character_,
    response_levels = as.character(fit$y.levels %||% character(0)),
    thresholds = thresholds,
    # Thresholds built from fewer parameters ("symmetric", "symmetric2",
    # "equidistant"): an effect on a spacing does not move them all one way.
    structured_thresholds = !identical(fit$threshold, "flexible"),
    # Scale (dispersion) coefficients of a `scale = ~` clm. Stashed here --
    # like the thresholds -- so the orchestrator materializes them AFTER
    # exponentiation and p_adjust: they act on log(sigma) of the latent
    # variable, so exp(zeta) is a ratio of latent SDs, never an odds ratio.
    scale_effects = scale_effects
  )

  list(
    class = "clm",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = .nobs_rounded(fit),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Extract the cumulative thresholds (fit$alpha) from a clm fit. clm's
# summary tags threshold rows with names like "1|2", "2|3", ... and
# carries Wald z + p natively.
.clm_thresholds <- function(fit) {
  alpha <- fit$alpha %||% numeric(0)
  # nocov: clm always estimates >= 1 cumulative threshold (k - 1 for k
  # response levels, k >= 2), so an empty alpha is impossible for a fit.
  if (length(alpha) == 0L) {
    return(data.frame())
  }
  # PPO (nominal = ~): alpha is expanded to "<cut>.<term>"; the baseline
  # thresholds are the ".(Intercept)" entries (the nominal effects are rendered
  # as coefficient rows by .ordinal_nonprop_rows). Restrict to those, and
  # relabel the display term to the bare cut-point.
  if (!is.null(fit$alpha.mat)) {
    alpha <- alpha[grepl("\\.\\(Intercept\\)$", names(alpha))]
    display <- sub("\\.\\(Intercept\\)$", "", names(alpha))
  } else {
    display <- names(alpha)
  }
  alpha_names <- names(alpha) # full names for summary / vcov indexing
  sm <- tryCatch(summary(fit)$coefficients, error = function(e) NULL)
  if (
    !is.null(sm) &&
      all(alpha_names %in% rownames(sm)) &&
      all(c("Std. Error", "z value", "Pr(>|z|)") %in% colnames(sm))
  ) {
    se <- unname(sm[alpha_names, "Std. Error"])
    stat <- unname(sm[alpha_names, "z value"])
    p_value <- unname(sm[alpha_names, "Pr(>|z|)"])
  } else {
    # nocov start
    V <- as.matrix(stats::vcov(fit))
    se <- sqrt(diag(V)[alpha_names])
    stat <- unname(alpha) / unname(se)
    p_value <- 2 * stats::pnorm(-abs(stat))
  } # nocov end
  data.frame(
    term = display,
    estimate = unname(alpha),
    std_error = se,
    statistic = stat,
    p_value = p_value,
    df = rep(Inf, length(display)),
    test_type = rep("z", length(display)),
    stringsAsFactors = FALSE
  )
}


# Promote the stashed thresholds (info$extras$thresholds) into coefs rows for a
# subordinate "Thresholds" block. Called by the table_regression() orchestrator
# (NOT by the frame methods) AFTER exponentiate + p_adjust, so the cut-points
# are never exponentiated and are not part of the p-adjust family. The rows
# reuse estimate_type = "B" and parent_var = "Thresholds" so the existing
# factor-group renderer emits a labeled block under a "Thresholds" header; the
# is_threshold marker lets the footer suppress its compact one-line fallback.
# CIs are Wald (`est +/- z * SE`): polr/clm do not profile threshold CIs, and
# this matches the Wald CIs spicy uses for these classes' predictor rows.
.append_threshold_rows <- function(coefs, thr, ci_level) {
  if (is.null(thr) || !is.data.frame(thr) || nrow(thr) == 0L) {
    return(coefs)
  }
  if (is.null(coefs$is_threshold)) {
    # rep(), not the scalar: `y ~ 1` is a legal ordinal model whose coefs
    # frame has NO rows -- the cut-points below are its entire content --
    # and assigning a length-1 value into a zero-row data.frame is an
    # error, not a recycle.
    coefs$is_threshold <- rep(FALSE, nrow(coefs))
  }
  # The reference distribution travels WITH the thresholds: the
  # statistic and the p were computed upstream under it, and the interval
  # must not be built under another. `qt(p, Inf)` is `qnorm(p)` to the
  # bit, so polr / clm are unchanged.
  df <- thr$df %||% rep(Inf, nrow(thr))
  test <- thr$test_type %||% rep("z", nrow(thr))
  crit <- stats::qt(0.5 + ci_level / 2, df = df)
  new <- data.frame(
    term = thr$term,
    parent_var = .REG_BLOCK_THRESH,
    label = .prettify_threshold_label(thr$term),
    factor_level_pos = seq_len(nrow(thr)),
    is_ref = FALSE,
    estimate_type = "B",
    estimate = thr$estimate,
    std_error = thr$std_error,
    df = df,
    statistic = thr$statistic,
    p_value = thr$p_value,
    ci_lower = thr$estimate - crit * thr$std_error,
    ci_upper = thr$estimate + crit * thr$std_error,
    test_type = test,
    outcome_level = NA_character_,
    is_threshold = TRUE,
    stringsAsFactors = FALSE
  )
  # Pooled over imputed data sets, the cut-points carry the same numbers.
  for (col in intersect(.MI_ROW_STATS, names(thr))) {
    new[[col]] <- thr[[col]]
  }
  .rbind_union(coefs, new)
}


# "Poor|Fair" -> "Poor | Fair": spaces around the cumulative bar for display.
.prettify_threshold_label <- function(term) {
  gsub("|", " | ", term, fixed = TRUE)
}


# McFadden + Nagelkerke pseudo-R^2 for a cumulative-link fit (polr / clm). The
# glm compute_pseudo_r2_*() helpers are glm-only (they guard on
# inherits(fit, "glm") and refit with stats::glm), so the ordinal path derives
# them here from the closed-form null log-likelihood (see .ordinal_null_loglik).
# Cross-validated to performance::r2_mcfadden() / r2_nagelkerke() to ~1e-6.
.ordinal_pseudo_r2 <- function(fit) {
  na <- list(mcfadden = NA_real_, nagelkerke = NA_real_)
  ll_full <- tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
    NA_real_
  })
  ll_null <- .ordinal_null_loglik(fit)
  n <- tryCatch(as.numeric(stats::nobs(fit)), error = function(e) NA_real_)
  if (
    !is.finite(ll_full) ||
      !is.finite(ll_null) ||
      ll_null == 0 ||
      !is.finite(n) ||
      n <= 0
  ) {
    return(na)
  }
  # A fit with no predictors IS its own null model, so both pseudo-R^2
  # are exactly 0. The optimizer does not know that: it stops a few
  # 1e-15 short of the null log-likelihood, the ratio comes out at
  # -1.5e-14, and an intercept-only ordinal table rendered "R^2
  # (McFadden)  -0.00" -- a negative R^2, which cannot happen for a
  # nested null. Settle it at the cause (the two log-likelihoods being
  # the same number) rather than clamping the ratio afterwards, so a
  # genuinely negative value, which would mean the fit did not
  # converge, stays visible.
  if (abs(ll_full - ll_null) <= 1e-8 * max(1, abs(ll_null))) {
    return(list(mcfadden = 0, nagelkerke = 0))
  }
  mcfadden <- 1 - ll_full / ll_null
  cox_snell <- 1 - exp((ll_null - ll_full) * 2 / n)
  upper <- 1 - exp(ll_null * 2 / n)
  nagelkerke <- if (is.finite(upper) && upper > 0) {
    cox_snell / upper
  } else {
    NA_real_
  }
  list(mcfadden = mcfadden, nagelkerke = nagelkerke)
}


# Log-likelihood of the intercept-only ("null") categorical model, in CLOSED
# FORM. An intercept-only cumulative-link OR baseline-category-logit model
# reproduces the marginal category frequencies exactly (its K-1 free parameters
# fit the K-1 free probabilities), so its log-likelihood is the multinomial
# log-likelihood of those proportions: ll0 = sum_k W_k * log(W_k / W), where W_k
# is the (possibly weighted) total in category k and W = sum(W_k). This is
# link-independent -- hence shared by polr / clm (cumulative links) and
# nnet::multinom (baseline-category logit) -- and avoids stats::update()'s
# data-scoping fragility: update re-evaluates the fit's `data =` expression in
# the caller's frame, which silently fails (-> NA pseudo-R^2) when
# table_regression() runs inside another function or the data symbol is out of
# scope. Cross-validated to logLik(update(fit, . ~ 1)) to ~1e-12 (unweighted
# and weighted).
.ordinal_null_loglik <- function(fit) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(mf)) {
    return(NA_real_)
  }
  y <- tryCatch(stats::model.response(mf), error = function(e) NULL)
  if (is.null(y) || length(y) == 0L) {
    return(NA_real_)
  }
  w <- tryCatch(stats::model.weights(mf), error = function(e) NULL)
  # nnet::multinom keeps its case weights on the fit object, NOT in the
  # model frame (polr / clm put them there). Reading only the model frame
  # would silently return the UNWEIGHTED null log-likelihood -- and hence
  # a wrong pseudo-R^2 -- for every weighted multinom fit.
  if (is.null(w) && inherits(fit, "multinom")) {
    w_fit <- fit$weights
    if (is.numeric(w_fit) && length(w_fit) == length(y)) w <- w_fit
  }
  if (is.null(w)) {
    w <- rep(1, length(y))
  }
  # With an offset the null model is the cut-points plus the offset, as
  # glm's null deviance is the intercept plus the offset
  # (compute_intercept_only_loglik_glm()) and as rms::lrm() reports it.
  # The marginal frequencies no longer maximize it: the fit's engine
  # refits it on the evaluated response, weights and offset. So for a clm
  # whose cut-points are constrained ("equidistant", "symmetric"): its
  # null keeps that structure, which the frequencies need not fit.
  off <- tryCatch(stats::model.offset(mf), error = function(e) NULL)
  constrained <- inherits(fit, "clm") &&
    !identical(fit$threshold %||% "flexible", "flexible")
  if (inherits(fit, c("polr", "clm")) && (any(off != 0) || constrained)) {
    return(.ordinal_null_loglik_refit(fit, y, w, off %||% 0))
  }
  Wk <- tapply(w, y, sum)
  Wk <- Wk[is.finite(Wk) & Wk > 0]
  W <- sum(Wk)
  if (!is.finite(W) || W <= 0) {
    return(NA_real_)
  }
  sum(Wk * log(Wk / W))
}


# Log-likelihood of the null model of a polr or clm fit with an offset or
# constrained cut-points: the cut-points alone, under the fit's link and
# threshold structure, the offset kept, refitted on a fresh data frame
# (see .ordinal_null_loglik() for the data-scoping trap of update()). A
# clm's scale and nominal parts are left out, as in the closed form.
.ordinal_null_loglik_refit <- function(fit, y, w, off) {
  d <- data.frame(y = y, w = w, off = off)
  null_fit <- tryCatch(
    suppressWarnings(
      if (inherits(fit, "polr")) {
        MASS::polr(y ~ offset(off), data = d, weights = w, method = fit$method)
      } else {
        ordinal::clm(
          y ~ offset(off),
          data = d,
          weights = w,
          link = fit$link,
          threshold = fit$threshold
        )
      }
    ),
    error = function(e) NULL
  )
  if (is.null(null_fit)) {
    # nocov start: the cut-points alone are fitted wherever the model with
    # its predictors was; the guard is defensive only.
    return(NA_real_)
    # nocov end
  }
  as.numeric(stats::logLik(null_fit))
}


# ---- clmm helpers ---------------------------------------------------------

# Build the info list for a clmm fit: the clm info (thresholds, link, the
# exponentiate gate) with the mixed-model parts in place of the
# pseudo-R^2: groups, variance components, the chi-bar-squared LR test
# against the clm without random effects.
.clmm_info <- function(fit, vcov_kind, vcov_label, ci_level, model_id) {
  dv <- .fit_dv(fit)
  link <- fit$link %||% "logit"
  ng <- fit$dims$nlev.gf
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_marginal = NA_real_,
    r2_conditional = NA_real_,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = -2 * as.numeric(stats::logLik(fit)),
    sigma = NA_real_,
    nobs = .nobs_rounded(fit)
  )
  list(
    class = "clmm",
    family = list(family = "cumulative", link = link),
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = .nobs_rounded(fit),
    n_groups = stats::setNames(as.integer(ng), names(ng)),
    weights_kind = "none",
    random_effects = .clmm_random_effects(fit, ci_level),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = "wald",
    # nested_lrt = FALSE: anova.clmm cannot evaluate the models when it is
    # called from inside table_regression() ("Unable to evaluate models",
    # 2026-10-09), so `nested = TRUE` is refused up front rather than
    # after the frames are built.
    supports = list(
      ame = FALSE,
      nested_lrt = FALSE,
      exponentiate = TRUE
    ),
    extras = list(
      has_singular = .clmm_is_singular(fit),
      # The title names the link the call asked for. A cloglog title
      # claims proportional hazards, as clm's and glmmTMB's do, only
      # when clmm fitted that link: on the single-random-intercept
      # path the cloglog and loglog links are swapped (see
      # .clmm_fitted_link(), runehaubo/ordinal#76).
      title_prefix = if (
        identical(link, "cloglog") &&
          !identical(.clmm_fitted_link(fit), "cloglog")
      ) {
        "Cumulative complementary log-log mixed-effects regression"
      } else {
        .ordinal_title_prefix(link, mixed = TRUE)
      },
      response_levels = as.character(fit$y.levels %||% character(0)),
      thresholds = .clm_thresholds(fit)
    )
  )
}


# Boundary fit, on the glmmTMB criterion for a family without a residual
# scale (.glmmTMB_is_singular): det(V) < 1e-5 for a random-effect
# covariance block, so a correlation at +/-1 counts as well as a
# variance at 0.
.clmm_is_singular <- function(fit, tolerance = 1e-5) {
  vc <- ordinal::VarCorr(fit)
  any(vapply(
    vc,
    function(v) isTRUE(det(as.matrix(v)) < tolerance),
    logical(1)
  ))
}


# Variance components of a clmm fit, in the schema the glmmTMB frame
# builds (one SD row per term, one correlation row per pair, SE and CI on
# the variance scale).
#
# Uncertainty: vcov.clmm carries one "ST<k>" row per random-effect
# parameter (on wine its variance 0.12429 matches glmmTMB's for
# theta = log(SD), 0.12433). The Wald interval is SD * exp(+/- z *
# SE(log SD)), the interval glmmTMB's confint(method = "Wald") gives,
# and the SE and the variance-scale CI are derived from it exactly as
# .glmmTMB_attach_wald_se_ci() does -- the same random part renders alike
# on both engines. The map from
# "ST<k>" to a block is only certain when every block is a scalar
# random intercept and the Hessian kept every ST parameter (clmm drops
# the ones it cannot estimate, e.g. at a boundary); otherwise, and on a
# boundary fit, the SE and CI stay NA, as on the other engines.
.clmm_random_effects <- function(fit, ci_level = 0.95) {
  vc <- ordinal::VarCorr(fit)
  rows <- list()
  for (group in names(vc)) {
    g_vc <- as.matrix(vc[[group]])
    sds <- attr(vc[[group]], "stddev")
    terms <- colnames(g_vc)
    for (i in seq_along(terms)) {
      rows[[length(rows) + 1L]] <- data.frame(
        group = group,
        term = terms[i],
        variance = unname(g_vc[i, i]),
        sd = unname(sds[i]),
        corr = NA_real_,
        is_correlation = FALSE,
        stringsAsFactors = FALSE
      )
    }
    cor_m <- attr(vc[[group]], "correlation")
    if (length(terms) > 1L && !is.null(cor_m)) {
      for (j in seq_len(length(terms) - 1L)) {
        for (k in seq.int(j + 1L, length(terms))) {
          rows[[length(rows) + 1L]] <- data.frame(
            group = group,
            term = paste(terms[j], terms[k], sep = ", "),
            variance = NA_real_,
            sd = NA_real_,
            corr = unname(cor_m[k, j]),
            is_correlation = TRUE,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  }
  vc_df <- do.call(rbind, rows)
  vc_df$std_error <- NA_real_
  vc_df$ci_lower <- NA_real_
  vc_df$ci_upper <- NA_real_
  vc_df$ci_method <- NA_character_

  V <- tryCatch(as.matrix(stats::vcov(fit)), error = function(e) NULL)
  st <- paste0("ST", seq_along(vc))
  scalar <- all(vapply(vc, function(v) nrow(as.matrix(v)) == 1L, logical(1)))
  if (
    scalar &&
      !.clmm_is_singular(fit) &&
      !is.null(V) &&
      all(st %in% rownames(V))
  ) {
    z <- stats::qnorm(0.5 + ci_level / 2)
    sd_est <- vc_df$sd
    # The scale of the ST parameters is not fixed: clmm optimizes log(SD)
    # for a single random term and the SD itself for several (measured
    # 2026-10-09: wine's one judge term holds log(1.131) in optRes$par, a
    # crossed fit holds 0.516 and 0.637). Read it off the optimum, and
    # carry a raw-scale SE to the log scale by the delta method
    # (SE(log SD) = SE(SD) / SD), so the interval is glmmTMB's in both.
    st_par <- unname(utils::tail(fit$optRes$par, length(st)))
    se_st <- unname(sqrt(diag(V)[st]))
    se_log <- if (isTRUE(all.equal(st_par, log(sd_est)))) {
      se_st
    } else if (isTRUE(all.equal(st_par, sd_est))) {
      se_st / sd_est
    } else {
      NA_real_ # nocov -- clmm stores one of the two scales
    }
    sd_lower <- sd_est * exp(-z * se_log)
    sd_upper <- sd_est * exp(z * se_log)
    # Delta method on log(SD): SE(SD^2) = 2 * SD^2 * SE(log SD).
    vc_df$std_error <- 2 * sd_est^2 * se_log
    vc_df$ci_lower <- sd_lower^2
    vc_df$ci_upper <- sd_upper^2
    vc_df$ci_method <- "wald"
  }

  list(
    variance_components = vc_df,
    icc = NA_real_,
    icc_omitted = NA_character_,
    method = "ML",
    null_lrt = .compute_null_model_lrt(fit)
  )
}


# ---- Shared reference-row helper -----------------------------------------

# Reference-row synthesis shared by polr and clm. The PO assumption
# means the same factor reference applies to every cumulative
# comparison, so only one ref row per factor (not one per cumulative
# threshold).
.ordinal_reference_rows <- function(fit) {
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
