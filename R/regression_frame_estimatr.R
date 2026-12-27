# ---------------------------------------------------------------------------
# Phase 6a: as_regression_frame() methods for estimatr fits.
#
# Two model classes:
#   * lm_robust  -- linear regression with robust SE (HC0/HC1/HC2/HC3/
#                   classical/stata) or cluster-robust SE (CR0/CR2/stata).
#                   Wald-t inference with engine-supplied DF.
#   * iv_robust  -- IV (2SLS) regression with the same SE families.
#
# Both classes carry inference ready-made, and tidy(fit) returns it:
#   estimate, std.error, statistic, p.value, conf.low, conf.high, df.
# We read these directly -- byte-equivalent to the engine's report.
#
# estimatr does NOT define AIC / BIC / logLik (the robust SEs are not
# MLE-derived), so fit_stats reports NA for those. r.squared /
# adj.r.squared come from fit$r.squared / fit$adj.r.squared.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `lm_robust` fits (estimatr::lm_robust()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.lm_robust <- function(
  fit,
  vcov = "robust",
  vcov_label = NULL,
  cluster = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_estimatr_available()
  .estimatr_frame(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    cluster = cluster,
    ci_level = ci_level,
    ci_method = ci_method,
    show_columns = show_columns,
    model_id = model_id,
    is_iv = FALSE
  )
}


#' `as_regression_frame()` method for `iv_robust` fits (estimatr::iv_robust()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.iv_robust <- function(
  fit,
  vcov = "robust",
  vcov_label = NULL,
  cluster = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_estimatr_available()
  .estimatr_frame(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    cluster = cluster,
    ci_level = ci_level,
    ci_method = ci_method,
    show_columns = show_columns,
    model_id = model_id,
    is_iv = TRUE
  )
}


# ---- Internal helpers -----------------------------------------------------

.check_estimatr_available <- function() {
  .spicy_require("estimatr", "An estimatr fit")
}


# Shared frame builder for lm_robust + iv_robust. The schema-level fields
# differ only in `info$class` and `info$extras$title_prefix`.
.estimatr_frame <- function(
  fit,
  vcov_kind,
  vcov_label,
  cluster,
  ci_level,
  ci_method,
  show_columns,
  model_id,
  is_iv
) {
  .refuse_factor_response(fit)
  coefs <- .estimatr_coefs(fit, ci_level = ci_level)
  .estimatr_leverage_warning(fit)
  # AME rows when requested (finding M2): response-scale avg_slopes(); a
  # robust vcov is recomputed inside and honored.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov_kind,
    cluster = cluster
  )
  info <- .estimatr_info(
    fit,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    is_iv = is_iv
  )
  new_regression_frame(coefs, info, fit)
}


# The standard errors an observation of leverage 1 spoils in an estimatr
# fit, said in the words of an lm under `vcov = "HC*"` (R/vcov.R). HC0
# and HC1 give one that is too small, HC2 and HC3 none. estimatr warns
# under HC2 and HC3 when the model is fitted (2.1.0), and never under HC0
# and HC1. The leverages are read with hatvalues(), which has a method for
# these fits from estimatr 2.1.0: before it, HC0 and HC1 stay silent. An
# absorbed fixed effect shows no standard error to warn about.
.estimatr_leverage_warning <- function(fit) {
  type <- fit$se_type
  if (type %in% c("HC0", "HC1") && !isTRUE(fit$fes)) {
    one <- .leverage_one(fit)
    if (length(one) > 0L) .warn_leverage_one_small(one, type)
  } else if (type %in% c("HC2", "HC3")) {
    lost <- !is.na(stats::coef(fit)) & !is.finite(fit$std.error)
    if (!any(lost)) {
      return(invisible())
    }
    one <- .leverage_one(fit)
    spicy_warn(
      c(
        sprintf(
          "The %s standard error of %s is not defined and shows a dash.",
          type,
          paste0("`", names(stats::coef(fit))[lost], "`", collapse = ", ")
        ),
        "x" = if (length(one) > 0L) {
          .leverage_one_msg(
            one,
            sprintf(": %s divides the residuals by a power of 1 - h", type)
          )
        },
        "i" = paste0(
          "Refit without the term that fits an observation exactly, or ",
          "with `se_type = \"classical\"`."
        )
      ),
      class = "spicy_caveat"
    )
  }
  invisible()
}


# Build the coefs tibble for an estimatr fit. Reads the Wald-t inference
# from tidy(fit), the table summary(fit) prints. summary() itself is not
# called: under estimatr 2.1.0 it fails on a `se_type = "none"` fit.
.estimatr_coefs <- function(fit, ci_level) {
  # A model without a predictor (`y ~ 1`) has no coefficient row: the
  # empty frame of the schema, read by the empty-table guard of
  # table_regression() through `extras$no_coefficients`.
  if (length(stats::coef(fit)) == 0L) {
    return(.empty_coefs_frame())
  }
  cf <- stats::coef(fit)
  est <- unname(cf)
  nm <- names(cf)
  td <- as.data.frame(estimatr::tidy(fit))
  td <- td[match(nm, td[["term"]]), , drop = FALSE]

  se <- td[["std.error"]]
  stat <- td[["statistic"]]
  p_value <- td[["p.value"]]
  df <- td[["df"]]

  # estimatr reports the CI at the engine's `alpha` (default 0.05 ->
  # 95%). When the caller asks for a different ci_level we rebuild the
  # CI from est / se / df.
  engine_ci_level <- 1 - (fit$alpha %||% 0.05)
  if (isTRUE(all.equal(engine_ci_level, ci_level))) {
    ci_lower <- td[["conf.low"]]
    ci_upper <- td[["conf.high"]]
  } else {
    t_crit <- stats::qt(0.5 + ci_level / 2, df = df)
    ci_lower <- est - t_crit * se
    ci_upper <- est + t_crit * se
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
    test_type = rep("t", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .estimatr_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Reference-row synthesis. The lm fallback works here -- detect_factor_terms()
# routes through the generic .spicy_get_xlevels() + .spicy_fixed_coef_names()
# accessors which both work on lm_robust / iv_robust without a class branch.
.estimatr_reference_rows <- function(fit) {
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


# Build the info list for an estimatr fit.
.estimatr_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  is_iv
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  fam <- list(family = "gaussian", link = "identity")

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # Absorbed fixed effects (`fixed_effects = ~ f`): estimatr flags them
  # with `fes` and lists one character vector of levels per factor in
  # `felevels`. `fit$fixed_effects` is unreliable, so never read it.
  felevels <- if (isTRUE(fit$fes)) fit$felevels else NULL
  fixef_sizes <- if (length(felevels) > 0L) lengths(felevels) else integer(0)
  n_groups <- if (length(fixef_sizes) > 0L) {
    stats::setNames(as.integer(fixef_sizes), names(fixef_sizes))
  } else {
    NULL
  }

  # estimatr does not define AIC/BIC/logLik (robust SE are not MLE).
  # r.squared / adj.r.squared are computed by the engine.
  fit_stats <- list(
    r_squared = as.numeric(fit$r.squared %||% NA_real_),
    adj_r_squared = as.numeric(fit$adj.r.squared %||% NA_real_),
    # proj_r.squared is the FE-partialled R-squared, estimatr's twin of
    # fixest's "wr2"; the nested slot is the shared within_r2 route.
    pseudo_r2 = if (length(fixef_sizes) > 0L && !is.null(fit$proj_r.squared)) {
      list(within_r2 = as.numeric(fit$proj_r.squared))
    } else {
      NULL
    },
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    # Computed here and not read from sigma(), which has a method for
    # these fits from estimatr 2.1.0 only: the residual standard error of
    # lm(), sqrt(res_var) (weighted residuals for a weighted fit, the
    # residuals of the structural equation for an IV fit).
    sigma = .estimatr_sigma(fit),
    nobs = as.integer(stats::nobs(fit))
  )

  se_type <- fit$se_type %||% "robust"
  clustered <- isTRUE(fit$clustered)
  default_label <- .estimatr_vcov_label(
    se_type,
    is_iv = is_iv,
    weighted = isTRUE(fit$weighted),
    cluster_name = if (is.name(fit$call$clusters)) {
      as.character(fit$call$clusters)
    }
  )

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = !is_iv, # IV r2 is non-standard; skip the classical flag
    nested_lrt = FALSE, # no logLik
    exponentiate = FALSE,
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = if (isTRUE(fit$weighted)) {
      sum(stats::weights(fit))
    } else {
      NA_real_
    },
    title_prefix = .estimatr_title_prefix(
      se_type,
      is_iv,
      has_fe = length(fixef_sizes) > 0L
    ),
    # A model without a predictor (`y ~ 1` with absorbed fixed effects):
    # read by the empty-table guard of table_regression().
    no_coefficients = length(stats::coef(fit)) == 0L,
    exp_applied = FALSE,
    exp_header = NA_character_,
    se_type = se_type,
    clustered = clustered
  )
  # Left absent without absorbed fixed effects, so a plain fit stays a
  # blank cell in a mixed table instead of a "No".
  if (length(fixef_sizes) > 0L) {
    extras$fixef_sizes <- fixef_sizes
    extras$fixef_intercept <- names(felevels)
  }

  list(
    class = if (is_iv) "iv_robust" else "lm_robust",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = n_groups,
    # Match the base-lm convention (.weights_kind_from_fit): non-constant
    # regression weights are "case", not "frequency" (lm_robust does not
    # treat them as observation counts).
    weights_kind = .weights_kind_from_fit(fit),
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% default_label,
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Model-type note. The SE family belongs in it: a "none" fit reports no
# uncertainty at all and a "classical" one is not robust, so neither may
# announce robust SE. Absorbed fixed effects (`fixed_effects = ~ f`) add
# the qualifier of a fixest fit, as in "IV regression (2SLS, fixed
# effects)".
.estimatr_title_prefix <- function(se_type, is_iv, has_fe = FALSE) {
  kind <- switch(
    se_type,
    "none" = "no SE computed",
    "classical" = "classical SE",
    "robust SE"
  )
  paste0(
    if (is_iv) "IV regression (" else "Linear regression (",
    kind,
    if (has_fe) ", fixed effects",
    ")"
  )
}


# Map estimatr's se_type slot to a vcov_label, in the table language and
# under the names the lm and glm fits use for the same estimators. The
# cluster-robust labels name the cluster variable when the call names it
# (`clusters = state`), not when it passes an expression. se_type =
# "stata" is Stata's vce(cluster), the CR1S of `vcov = "CR1S"` (same
# SEs, same t(G - 1)), and takes its label: estimatr stores an
# unclustered "stata" fit as "HC1".
.estimatr_vcov_label <- function(
  se_type,
  is_iv = FALSE,
  weighted = FALSE,
  cluster_name = NULL
) {
  named <- length(cluster_name) == 1L && nzchar(cluster_name)
  if (identical(se_type, "stata")) {
    return(spicy_fmt(
      "note_vcov_cr1s",
      if (named) {
        spicy_fmt("note_vcov_cluster_named", cluster_name)
      } else {
        spicy_str("note_vcov_cluster_vector")
      }
    ))
  }
  if (identical(se_type, "classical")) {
    return(spicy_str(
      if (is_iv) {
        "note_vcov_classical_2sls"
      } else if (weighted) {
        "note_vcov_classical_wls"
      } else {
        "note_vcov_classical_lm"
      }
    ))
  }
  if (identical(se_type, "none")) {
    return(spicy_str("note_vcov_none_plain"))
  }
  if (se_type %in% c("CR0", "CR2")) {
    label <- spicy_fmt("note_vcov_cr_bare", se_type)
    if (named) {
      label <- paste0(label, spicy_fmt("note_vcov_cluster_by", cluster_name))
    }
    return(label)
  }
  spicy_fmt("note_vcov_hc", se_type)
}


# The residual standard error of an estimatr fit: sqrt(res_var), which
# estimatr stores for every `se_type` but "none". Such a fit keeps its
# residuals, and an unweighted one gives sqrt(RSS / df.residual), the
# same quantity; a weighted one without res_var has no weights to weigh
# them by, and gives NA.
.estimatr_sigma <- function(fit) {
  rv <- fit$res_var
  if (is.numeric(rv) && length(rv) == 1L) {
    return(sqrt(as.numeric(rv)))
  }
  r <- fit$residuals
  if (is.numeric(r) && !isTRUE(fit$weighted) && isTRUE(fit$df.residual > 0)) {
    return(sqrt(sum(r^2) / fit$df.residual))
  }
  NA_real_
}
