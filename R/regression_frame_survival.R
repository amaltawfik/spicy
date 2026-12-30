# ---------------------------------------------------------------------------
# Phase 5a: as_regression_frame() methods for survival fits.
#
# Two model classes:
#   * coxph    -- Cox proportional hazards (semi-parametric, partial
#                 likelihood). No intercept (baseline hazard absorbs it);
#                 inference Wald z-asymptotic.
#   * survreg  -- parametric accelerated failure time (Weibull, lognormal,
#                 exponential, gaussian, logistic, loglogistic, t). Has
#                 an intercept + a scale (or shape) parameter that
#                 should NOT appear in the coefs table.
#
# Per-class quirks:
#   * coxph has no intercept -- the coefs table omits the (Intercept)
#     row entirely.
#   * coxph::nobs(fit) returns the NUMBER OF EVENTS, not the number of
#     subjects. n_obs uses fit$n (total subjects); fit$nevent is stashed
#     in info$extras$n_events.
#   * stats::family(fit) errors for both classes -- survival uses
#     dist (survreg) / partial likelihood (coxph), not a family object.
#     family is hardcoded:
#       coxph    -> list(family = "cox",   link = "log")
#       survreg  -> list(family = fit$dist, link = "log" | "identity")
#   * DV display name: deparse1(formula(fit)[[2]]) returns the full
#     LHS expression "Surv(time, status)" (not just "time").
#   * survreg::summary(fit)$table includes a Log(scale) row; we exclude
#     it from coefs (it is a nuisance parameter) and stash fit$scale in
#     info$extras$scale_parameter for downstream consumers (NA when
#     strata() give one scale per stratum).
#   * fit$xlevels is NULL for coxph even when factors are present; the
#     generic .spicy_get_xlevels() fallback (terms + model.frame) works.
#
# Title prefix:
#   coxph                    -> "Cox proportional hazards regression"
#   survreg dist=weibull     -> "Weibull AFT regression"
#   survreg dist=lognormal   -> "Log-normal AFT regression"
#   survreg dist=exponential -> "Exponential AFT regression"
#   survreg dist=gaussian    -> "Censored regression (Gaussian)" (T itself)
#   etc.
#
# Subclasses that do NOT belong here: survey::svycoxph() inherits "coxph"
# and would dispatch to the method below, but it is a design-weighted fit
# with no likelihood -- no AIC, no BIC, no logLik, no Cox-Snell R2 -- and
# its own method lives in R/regression_frame_svycoxph.R. rms::cph() also
# inherits "coxph" and has its own method in R/regression_frame_rms.R.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `coxph` fits.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.coxph <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  model_id = "M1",
  exponentiate = FALSE,
  show_columns = c("b", "se", "ci", "p"),
  tau = NULL,
  at_time = NULL,
  boot_n = 1000L,
  ...
) {
  .check_survival_available()
  .refuse_inherited_subclass(fit)
  fit <- .keep_fit_contrasts(fit)

  coefs <- .coxph_coefs(fit, ci_level = ci_level)
  # The robust matrix, computed once when the term tests read it too.
  vc <- .partial_chi2_vcov(fit, vcov, cluster, show_columns)
  # CR* -> Lin-Wei grouped-dfbeta robust SE (Wald z); a no-op for the default.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    vc = vc
  )
  # RMST / risk-difference estimand rows (g-computation + bootstrap;
  # R/regression_survival_estimands.R). NULL when no estimand token is
  # requested.
  estimands <- .coxph_estimand_rows(
    fit,
    model_id = model_id,
    outcome = NA_character_,
    show_columns = show_columns,
    tau = tau,
    at_time = at_time,
    ci_level = ci_level,
    boot_n = boot_n,
    vcov = vcov,
    cluster = cluster
  )
  coefs <- .estimand_bind(coefs, estimands, fit)
  info <- .coxph_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_,
      estimator = "Lin-Wei"
    )
  }

  if (!is.null(estimands)) {
    info$extras$survival_estimands <- list(
      tau = estimands$tau,
      at_time = estimands$at_time,
      boot_n = estimands$boot_n,
      boot_valid = estimands$boot_valid,
      stratified = isTRUE(estimands$stratified),
      skipped_terms = estimands$skipped_terms
    )
  }

  ex <- .apply_exp_to_survival_frame(coefs, info, exponentiate)
  pc <- .attach_partial_chi2_ml(ex$coefs, fit, show_columns, vc, model_id)
  ex$info$extras$partial_chi2_test <- pc$test
  frame <- new_regression_frame(pc$coefs, ex$info, fit)
  # Outcome event counts ("n_events" column): the Surv status column
  # is the per-row event indicator for RIGHT-censored single-record
  # data (2-column Surv). Counting-process / start-stop responses
  # (3 columns) have no single per-subject indicator -- left
  # untouched, the orchestrator gate errors.
  if ("n_events" %in% show_columns) {
    y <- tryCatch(
      stats::model.response(stats::model.frame(fit)),
      error = function(e) NULL
    )
    if (inherits(y, "Surv") && ncol(y) == 2L) {
      frame <- .attach_event_counts(frame, fit, ev = as.integer(y[, 2L]))
    }
  }
  frame
}


#' `as_regression_frame()` method for `survreg` fits.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.survreg <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  exponentiate = FALSE,
  tau = NULL,
  at_time = NULL,
  boot_n = 1000L,
  ...
) {
  .check_survival_available()
  .refuse_inherited_subclass(fit)
  fit <- .keep_fit_contrasts(fit)

  coefs <- .survreg_coefs(fit, ci_level = ci_level)
  # The robust matrix, computed once when the term tests read it too.
  vc <- .partial_chi2_vcov(fit, vcov, cluster, show_columns)
  # CR* -> the cluster sandwich (Wald z); a no-op for the default.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    vc = vc
  )
  # AME on the median survival time (.survreg_ame_fit()).
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  # RMST / risk-difference estimand rows (parametric g-computation +
  # bootstrap; R/regression_survival_estimands.R). NULL when no
  # estimand token is requested.
  estimands <- .survreg_estimand_rows(
    fit,
    model_id = model_id,
    outcome = NA_character_,
    show_columns = show_columns,
    tau = tau,
    at_time = at_time,
    ci_level = ci_level,
    boot_n = boot_n,
    vcov = vcov,
    cluster = cluster
  )
  coefs <- .estimand_bind(coefs, estimands, fit)
  info <- .survreg_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_
    )
  }

  if (!is.null(estimands)) {
    info$extras$survival_estimands <- list(
      tau = estimands$tau,
      at_time = estimands$at_time,
      boot_n = estimands$boot_n,
      boot_valid = estimands$boot_valid,
      stratified = FALSE,
      skipped_terms = estimands$skipped_terms
    )
  }

  ex <- .apply_exp_to_survival_frame(coefs, info, exponentiate)
  pc <- .attach_partial_chi2_ml(ex$coefs, fit, show_columns, vc, model_id)
  ex$info$extras$partial_chi2_test <- pc$test
  new_regression_frame(pc$coefs, ex$info, fit)
}


# ---- Internal helpers -----------------------------------------------------

# Apply exp() to a survival frame's B rows when exponentiate = TRUE.
# Survival fits (coxph) have NO stats::family() method, so this reads the
# link from the frame's own info$family / info$supports (set by
# .coxph_info / .survreg_info) rather than stats::family(fit) the way
# .apply_exp_to_mixed_frame() does. Header: Cox -> "HR" (hazard ratio);
# log-scale survreg dists -> "TR" (time ratio). When the link is identity
# (gaussian / logistic / extreme / t survreg) supports$exponentiate is
# FALSE and the coefs pass through unchanged.
.apply_exp_to_survival_frame <- function(coefs, info, exponentiate) {
  out <- .apply_exp_to_frame(coefs, info, exponentiate)
  # Log-scale survreg dists (weibull / exponential / lognormal / loglogistic)
  # carry family != cox, so spicy_glm_exp_header() falls through to "exp(B)";
  # relabel as a time ratio. Cox is already mapped to "HR".
  if (
    isTRUE(out$info$extras$exp_applied) &&
      identical(out$info$extras$exp_header, spicy_str("header_exp_generic"))
  ) {
    out$info$extras$exp_header <- spicy_str("header_exp_tr")
  }
  out
}

.check_survival_available <- function() {
  .spicy_require("survival", "A survival fit")
}


# Build the coefs tibble for a coxph fit. Wald z-asymptotic; no intercept.
.coxph_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit)
  # A null model (`~ 1`, or strata() alone) has no coefficient, and
  # vcov.coxph() fails on it ("attempt to set an attribute on NULL").
  if (length(cf) == 0L) {
    cf <- stats::setNames(numeric(0), character(0))
    V <- matrix(numeric(0), 0L, 0L)
  } else {
    V <- as.matrix(stats::vcov(fit))
  }
  est <- unname(cf)
  se <- sqrt(diag(V))
  nm <- names(cf)

  sm <- summary(fit)$coefficients
  if (!is.null(sm) && all(c("z", "Pr(>|z|)") %in% colnames(sm))) {
    stat <- unname(sm[nm, "z"])
    p_value <- unname(sm[nm, "Pr(>|z|)"])
  } else {
    # Reached by a zero-coefficient fit, e.g. coxph(Surv(time, status) ~ 1):
    # summary.coxph returns $coefficients = NULL, so the guard above is FALSE.
    # nm is character(0), so est/se are numeric(0) and this runs cleanly.
    stat <- est / se
    p_value <- 2 * stats::pnorm(-abs(stat))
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

  ref_rows <- .survival_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Build the coefs tibble for a survreg fit. Excludes the Log(scale)
# nuisance row from summary(fit)$table.
.survreg_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit) # excludes Log(scale) by construction
  V_full <- as.matrix(stats::vcov(fit))
  # Subset vcov to drop the Log(scale) row/column.
  keep <- intersect(names(cf), rownames(V_full))
  V <- V_full[keep, keep, drop = FALSE]

  est <- unname(cf[keep])
  se <- sqrt(diag(V))
  nm <- keep

  # summary.tobit() stops on an aliased coefficient (its overall test
  # calls car::linearHypothesis()): the Wald z is then computed here.
  sm <- tryCatch(summary(fit)$table, error = function(e) NULL)
  # survreg uses asymptotic Wald-z (column header is "z" / "p").
  if (!is.null(sm) && all(c("z", "p") %in% colnames(sm))) {
    stat <- unname(sm[nm, "z"])
    p_value <- unname(sm[nm, "p"])
  } else {
    stat <- est / se
    p_value <- 2 * stats::pnorm(-abs(stat))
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

  ref_rows <- .survival_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Reference-row synthesis shared by coxph and survreg.
.survival_reference_rows <- function(fit) {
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


# Build the info list for a coxph fit.
.coxph_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  # DV display name: the full LHS expression "Surv(time, status)".
  dv <- tryCatch(.fit_dv(fit), error = function(e) {
    # nocov: .fit_dv() reads the formula this fallback reads.
    all.vars(stats::formula(fit))[1L] # nocov
  })

  fam <- list(family = "cox", link = "log")

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  sm <- tryCatch(summary(fit), error = function(e) NULL)
  concordance <- sm$concordance

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = as.integer(fit$n %||% stats::nobs(fit)),
    # Field convention (EpiRHandbook survival ch.; Stata stcox): a Cox
    # table reports n AND the number of events.
    n_events = as.integer(fit$nevent %||% NA_integer_),
    # Harrell's C, the `concordance` row (the footer keeps it with its
    # standard error when the row is not shown).
    concordance = if (!is.null(concordance)) {
      unname(concordance["C"])
    } else {
      NA_real_
    },
    # Its standard error, for glance() (`std.error.concordance`).
    concordance_se = if (!is.null(concordance)) {
      unname(concordance["se(C)"])
    } else {
      NA_real_
    }
  )

  supports <- list(
    # AME is undefined for Cox PH: avg_slopes() effects are on an ambiguous
    # survival/hazard scale and marginaleffects' default delta-method SEs
    # ignore baseline-hazard uncertainty (anti-conservative). The canonical
    # Cox effect measure is the hazard ratio (exponentiate).
    ame = FALSE,
    # The term-level chi-square (`partial_chi2`, regression_partial.R);
    # no variance-explained partial.
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE, # hazard ratios are the canonical report
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = "Cox proportional hazards regression",
    # A null model (`~ 1`, strata() alone): read by the empty-table guard
    # of table_regression().
    no_coefficients = length(stats::coef(fit)) == 0L,
    exp_applied = FALSE,
    exp_header = NA_character_,
    n_events = as.integer(fit$nevent %||% NA_integer_),
    concordance = if (!is.null(concordance)) {
      list(c = unname(concordance["C"]), se = unname(concordance["se(C)"]))
    } else {
      NULL
    }
  )

  list(
    class = "coxph",
    family = fam,
    dv = dv,
    dv_label = dv,
    n_obs = as.integer(fit$n %||% stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||%
      .survival_own_vcov_label(fit, "Lin-Wei") %||%
      spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# A coxph or survreg fit whose factors have another coding than the one
# model.matrix() gives them now (contrasts set on the factor, or by an
# option changed since), with the model frame of the fit in its place,
# coded as the fit was. survival keeps no frame and evaluates it again at
# each use, without the contrasts of the factors: a warning each time, and
# in model.matrix() of a coxph with strata() or cluster() the coding of the
# option instead of the one in `fit$contrasts` (survival 3.8.13), so that
# its residuals and its baseline hazard are of another model.
.keep_fit_contrasts <- function(fit) {
  if (
    !inherits(fit, c("coxph", "survreg")) ||
      inherits(fit, c("svycoxph", "svysurvreg")) ||
      length(fit$contrasts) == 0L
  ) {
    return(fit)
  }
  usual <- getOption("contrasts")
  classes <- attr(stats::terms(fit), "dataClasses")
  own <- Filter(
    function(v) {
      kind <- if (identical(classes[[v]], "ordered")) 2L else 1L
      !identical(fit$contrasts[[v]], usual[[kind]])
    },
    names(fit$contrasts)
  )
  if (length(own) == 0L) {
    return(fit)
  }
  mf <- tryCatch(
    .without_contrasts_dropped(stats::model.frame(fit)),
    error = function(e) NULL
  )
  for (v in own) {
    if (is.factor(mf[[v]])) {
      stats::contrasts(mf[[v]]) <- fit$contrasts[[v]]
    }
  }
  fit$model <- mf
  fit
}


# The label of the robust variance a coxph or survreg fit carries itself
# (`robust = TRUE`, `cluster = `, a `cluster()` term, or a coxph `id`
# under `robust = TRUE`): vcov() and the coefficient rows report it in
# place of the model's, which survival keeps in fit$naive.var. NULL for
# a fit that kept the model's. The sandwich is named as for an rms fit
# passed through robcov(): Lin-Wei for a Cox model, Huber for a
# parametric one; both are CR0, without small-sample factor.
.survival_own_vcov_label <- function(fit, estimator) {
  if (is.null(fit$naive.var)) {
    return(NULL)
  }
  cl <- .survival_own_cluster_expr(fit)
  if (is.null(cl)) {
    return(spicy_fmt("note_vcov_robust_plain", estimator))
  }
  .robust_vcov_label("CR0", .own_cluster_name(cl), estimator)
}

# The name of the clusters written `cl` in the call of a fit: the variable,
# or the expression as it is written (`paste(g)`). NA for NULL, for a call
# that holds the values themselves (do.call()), and for the `..1` of a
# function that passed its dots on.
.own_cluster_name <- function(cl) {
  if (!is.language(cl) || grepl("^\\.\\.[0-9]+$", deparse1(cl))) {
    return(NA_character_)
  }
  nm <- extract_arg_column_name(cl)
  if (is.na(nm)) deparse1(cl) else nm
}

# The clusters of a coxph or survreg fit's own robust variance, as its call
# wrote them: `cluster = `, a cluster() term, or a coxph `id`. NULL
# without. Read by the label above and by the bootstrap of the survival
# estimands (.estimand_cluster()).
.survival_own_cluster_expr <- function(fit) {
  fit$call$cluster %||%
    .cluster_term_expr(tryCatch(
      stats::formula(fit),
      error = function(e) NULL
    )) %||%
    fit$call$id
}

# The argument of the cluster() term of the formula `e`; NULL without one.
.cluster_term_expr <- function(e) {
  if (!is.call(e)) {
    return(NULL)
  }
  head <- e[[1L]]
  named <- identical(head, quote(cluster)) ||
    identical(head, quote(survival::cluster))
  if (named && length(e) == 2L) {
    return(e[[2L]])
  }
  for (a in .call_args(e)) {
    if (!is.null(r <- .cluster_term_expr(a))) return(r)
  }
  NULL
}


# Build the info list for a survreg fit.
.survreg_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- tryCatch(.fit_dv(fit), error = function(e) {
    # nocov: .fit_dv() reads the formula this fallback reads.
    all.vars(stats::formula(fit))[1L] # nocov
  })

  # Family-link convention for survreg: report the distribution name
  # as `family`. Link is "log" for a distribution fitted on log T (the
  # AFT model log T = X'beta + sigma W: weibull / exponential / rayleigh
  # / lognormal / loglogistic, whose survival::survreg.distributions
  # entry carries a `trans`), "identity" for one that models T itself
  # (gaussian / logistic / extreme / t, which carry none).
  surv_dist <- .survreg_dist(fit)
  dist <- surv_dist$name
  link <- if (surv_dist$raw_time) "identity" else "log"
  fam <- list(family = dist, link = link)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # The scale sigma of the error term: of log T = X'beta + sigma W for a
  # log-time distribution (the AFT error scale), of T itself for the
  # others. strata() give each stratum its own scale: there is then no single
  # value, and the sigma row and the footer's scale stay blank.
  aft_scale <- if (.survreg_single_scale(fit)) {
    as.numeric(fit$scale)
  } else {
    NA_real_
  }

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = NA_real_,
    sigma = aft_scale,
    nobs = as.integer(stats::nobs(fit))
  )

  # Exponentiating gives time ratios (TR = exp(coef)) for the log-time
  # dists. For the dists that model T itself (gaussian / logistic /
  # extreme / t), exp(coef) is not a time ratio and exponentiation is not
  # meaningful.
  exp_ok <- !surv_dist$raw_time

  supports <- list(
    ame = TRUE,
    # The term-level chi-square (`partial_chi2`, regression_partial.R).
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = exp_ok,
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = .survreg_title_prefix(dist, surv_dist$raw_time),
    exp_applied = FALSE,
    exp_header = NA_character_,
    scale_parameter = aft_scale,
    distribution = dist
  )

  list(
    class = "survreg",
    family = fam,
    dv = dv,
    dv_label = dv,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||%
      .survival_own_vcov_label(fit, "Huber") %||%
      spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# The distribution of a survreg fit: the name of its
# survival::survreg.distributions entry, and whether it models T itself
# (an entry without `trans`: gaussian, logistic, extreme, t) rather than
# log T. `fit$dist` holds that name, or the list passed as `dist`: an
# entry of the table, named by its `name` field ("Extreme value"), or a
# distribution of the user's own, which keeps the name it was given. The
# list's own `trans` decides the scale.
.survreg_dist <- function(fit) {
  d <- fit$dist %||% "weibull"
  if (is.character(d)) {
    entry <- survival::survreg.distributions[[d]]
    return(list(name = d, raw_time = is.null(entry$trans)))
  }
  table <- survival::survreg.distributions
  hit <- match(d$name, vapply(table, function(e) e$name, character(1)))
  list(
    name = if (is.na(hit)) d$name else names(table)[hit],
    raw_time = is.null(d$trans)
  )
}


# The title of a survreg fit. A distribution fitted on log T is the AFT
# model of that distribution ("Weibull AFT regression"). One that models
# T itself is a censored regression of T, named by its distribution
# ("Censored regression (extreme value)"): its coefficients are
# differences in time, not log time ratios. A distribution of the user's
# own is named as they named it.
.survreg_title_prefix <- function(dist, raw_time) {
  if (!raw_time) {
    return(paste0(.survreg_dist_title(dist), " AFT regression"))
  }
  word <- switch(
    dist,
    gaussian = "Gaussian",
    logistic = "logistic",
    extreme = "extreme value",
    `t` = "Student t",
    dist
  )
  paste0("Censored regression (", word, ")")
}


# Title-case distribution label for survreg's title prefix.
.survreg_dist_title <- function(dist) {
  # Delegates to the shared distribution-name table (single source,
  # regression_titlefooter.R) -- this used to be a second, diverging
  # copy.
  .surv_title_dist(dist)
}


# ---- The AME: on the median survival time ---------------------------------

# predict() of a survreg fit gives exp(lp) for a log-time distribution: the
# median of a log-normal or a log-logistic, but the 63rd percentile of a
# Weibull, which is neither its mean nor its median. The AME is taken on the
# median of every distribution, which depends on the scale of the fit
# (lp + q * scale, q the median of the standard distribution, then the
# inverse transform). The fit marginaleffects differentiates therefore has
# the class below: its predictions are medians, and the logarithm of its
# scale, one per stratum, is a parameter beside the coefficients.
.SURVREG_AME_CLASS <- "spicy_survreg_ame"

# The fit the AME of a survreg fit are taken on, an AER::tobit() fit included:
# the median of its latent outcome is the linear predictor for the gaussian,
# logistic and t distributions.
.survreg_ame_fit <- function(fit) {
  # predict() of a survreg fit is NA with an aliased coefficient.
  fit$coefficients[is.na(fit$coefficients)] <- 0
  # The model frame, which survival does not keep: its row names find the
  # rows of the fit in its data when insight leaves some out (the missing
  # upper bound of an interval), and predict() reads its strata.
  if (is.null(fit$model)) {
    fit$model <- tryCatch(
      .without_contrasts_dropped(stats::model.frame(fit)),
      error = function(e) NULL
    )
  }
  class(fit) <- c(.SURVREG_AME_CLASS, class(fit))
  fit
}

# The variance of the parameters of `fit` (.survreg_ame_fit()), scale
# included, under their names: `V`, a robust matrix, which sandwich returns
# without names, or that of the fit. insight leaves the scale out of the one
# of a tobit.
.survreg_ame_vcov <- function(fit, V) {
  own <- stats::vcov(fit)
  if (is.null(V)) {
    return(own)
  }
  dimnames(V) <- dimnames(own)
  V
}

# The predictors of a stratified survreg fit, without those that only
# strata() holds; NULL for any other fit, or when none is left.
.survreg_ame_variables <- function(fit) {
  if (
    inherits(fit, "survreg") &&
      !is.null(attr(fit$terms, "specials")$strata)
  ) {
    vars <- .formula_vars(fit, .ame_formulas(fit))$rest
    if (length(vars) > 0L) vars
  }
}

# The AME table of a stratified survreg fit with the contrasts emptied that
# take some observations to a combination of `strata(sexf, ecog)` absent from
# the data: it has no scale, hence no median, and marginaleffects leaves these
# observations out of the average without a word. A number of strata() is the
# case of .ame_step_for().
.survreg_ame_empty_strata <- function(ame_table, fit, data) {
  vars <- .survreg_ame_variables(fit)
  if (is.null(vars)) {
    return(ame_table)
  }
  calls <- as.list(attr(fit$terms, "variables"))[-1L]
  calls <- calls[attr(fit$terms, "specials")$strata]
  stratum <- function(d) {
    cells <- lapply(calls, function(e) {
      e[[1L]] <- quote(survival::strata)
      as.character(eval(e, d, environment(fit$terms)))
    })
    do.call(paste, c(cells, sep = "\r"))
  }
  seen <- stratum(data)
  for (v in intersect(vars, unlist(lapply(calls, all.vars)))) {
    x <- as.character(data[[v]])
    # The observations without a stratum, by level of `v`.
    out <- vapply(
      stats::setNames(nm = unique(x)),
      function(l) {
        data[[v]] <- data[[v]][rep(match(l, x), length(x))]
        !stratum(data) %in% seen
      },
      logical(length(x))
    )
    pair <- expand.grid(
      hi = unique(x),
      lo = unique(x),
      stringsAsFactors = FALSE
    )
    pair$row <- match(
      paste(v, pair$hi, "-", pair$lo),
      paste(ame_table$term, ame_table$contrast)
    )
    pair <- pair[!is.na(pair$row), ]
    k <- colSums(out[, pair$hi, drop = FALSE] | out[, pair$lo, drop = FALSE])
    if (!any(k > 0)) {
      next
    }
    lost <- pair[k > 0, ]
    .warn_ame_empty_strata(
      v,
      if (nrow(lost) < nrow(pair)) lost$hi,
      max(k),
      length(x)
    )
    if (!is.null(.ame_state$undefined)) {
      .ame_state$undefined <- union(.ame_state$undefined, "stratum")
    }
    ame_table <- .ame_empty(as.data.frame(ame_table), lost$row)
  }
  ame_table
}

# `levels`: those of the predictor `v` without an AME, when the others have
# one. `k` of the `n` observations have no stratum at one of them.
.warn_ame_empty_strata <- function(v, levels, k, n) {
  spicy_warn(
    c(
      sprintf(
        paste0(
          "No AME for `%s`%s: moved to one of the levels compared, %d of the ",
          "%d observations are in a stratum absent from the data, where the ",
          "median is not defined."
        ),
        v,
        if (length(levels) > 0L) {
          sprintf(" (%s)", paste(levels, collapse = ", "))
        } else {
          ""
        },
        k,
        n
      ),
      "i" = sprintf(
        paste0(
          "Take `%s` out of `strata()`, or merge classes of the other ",
          "variables there, and refit the model."
        ),
        v
      ),
      "i" = "The AME cells are left empty."
    ),
    class = "spicy_undefined_stat"
  )
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_survreg_ame <- function(model, ...) {
  nm <- rownames(stats::vcov(model))
  b <- model$coefficients
  # A fixed scale (`scale = 1`, an exponential) is no parameter.
  if (length(nm) > length(b)) {
    b <- c(b, log(model$scale))
  }
  stats::setNames(b, nm)
}

#' @exportS3Method marginaleffects::set_coef
#' @noRd
set_coef.spicy_survreg_ame <- function(model, coefs, ...) {
  b <- get_coef.spicy_survreg_ame(model)
  b[names(coefs)] <- coefs
  p <- seq_along(model$coefficients)
  model$coefficients[] <- b[p]
  if (length(b) > length(p)) {
    model$scale[] <- exp(b[-p])
  }
  model
}

# The median of each row: that of the fit without `newdata`. predict() leaves
# the offset out of a prediction on new data (.survreg_lp()): it is taken out
# of the terms and added here.
#' @exportS3Method stats::predict
#' @noRd
predict.spicy_survreg_ame <- function(object, newdata = NULL, ...) {
  class(object) <- setdiff(class(object), .SURVREG_AME_CLASS)
  median_at <- function(...) {
    stats::predict(object, ..., type = "uquantile", p = 0.5)
  }
  if (is.null(newdata)) {
    q <- median_at()
  } else {
    offset <- .survreg_offset(object, newdata)
    attr(object$terms, "offset") <- NULL
    q <- median_at(newdata = newdata) + offset
  }
  dist <- object$dist
  if (is.character(dist)) {
    dist <- survival::survreg.distributions[[dist]]
  }
  if (is.null(dist$itrans)) q else dist$itrans(q)
}


# A survreg fit with one scale: strata() give each stratum its own.
.survreg_single_scale <- function(fit) {
  length(fit$scale) == 1L
}
