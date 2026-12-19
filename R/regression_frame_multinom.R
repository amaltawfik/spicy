# ---------------------------------------------------------------------------
# Phase 5b: as_regression_frame() method for nnet::multinom.
#
# Multinomial logit fits (nnet::multinom) have fundamentally different
# coefficient organization from every other class spicy supports:
#
#   * stats::coef(fit) returns a MATRIX with one row per non-reference
#     outcome level and one column per predictor (incl. Intercept).
#   * stats::vcov(fit) is a flat matrix using "<outcome>:<term>" row /
#     column names that index every parameter in the model.
#   * summary(fit)$standard.errors carries the SEs in the same
#     matrix-shape as coef.
#   * nnet does NOT compute p-values; we derive Wald-z asymptotic
#     inference from est / se.
#   * nobs(multinom) is NOT defined; total observations live at
#     summary(fit)$n.
#   * fit$lev holds ALL response levels including the reference;
#     fit$lev[1L] is the reference outcome.
#
# Schema-wise, this is the first class that exercises the optional
# coefs$outcome_level column (per dev/design_as_regression_frame.md
# section 3). One coefs row per (outcome, predictor) combination;
# outcome_level holds the outcome name (one of fit$lev[-1L]). The
# reference outcome appears nowhere in coefs -- it is reported via
# info$extras$reference_outcome.
#
# Reference-row synthesis for factor predictors: one ref row per
# (outcome, factor) -- each outcome block carries its own ref row so
# the renderer can present a stand-alone block per outcome without
# cross-outcome lookups.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `multinom` fits (nnet::multinom()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.multinom <- function(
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
  .check_nnet_available()
  .refuse_multinom_summ(fit)

  # HC* is undefined for multinom: a multi-equation model has no
  # working residuals or hatvalues, so sandwich::meatHC() errors
  # ("cannot match dimension of model.matrix and estfun"). The
  # orchestrator gate already refuses HC*; guard here too so a direct
  # frame call gets the same classed refusal instead of the raw
  # sandwich error.
  if (startsWith(vcov %||% "model", "HC")) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` is not available for `multinom` models.",
          vcov
        ),
        "i" = paste0(
          "A multi-equation model has no working residuals ",
          "or hat values, so `sandwich::vcovHC()` is not ",
          "defined for it. Use the cluster-robust ",
          "`vcov = \"CR1\"` with `cluster`, or the ",
          "model-based default."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }

  coefs <- .multinom_coefs(fit, ci_level = ci_level)
  # CR* -> sandwich::vcovCL cluster sandwich (Wald z), unlocked by
  # sandwich 3.1-2's estfun.multinom(); a no-op for the default.
  # The robust matrix is keyed "<outcome>:<term>" for a >= 3-category
  # response, but PLAIN "<term>" for a binary one (nnet collapses
  # coef() to a vector; the estimate order still matches the vcov
  # order, so compute_coef_inference()'s positional fallback aligns
  # them). coefs$term carries the DISPLAY prefix "<outcome>: <term>"
  # (with a space), hence the explicit term_keys mapping.
  cfm <- stats::coef(fit)
  b_sel <- coefs$estimate_type == "B" & !(coefs$is_ref %in% TRUE)
  bare_term <- substring(coefs$term, nchar(coefs$outcome_level %||% "") + 3L)
  if (is.matrix(cfm)) {
    flat_est <- as.vector(t(cfm))
    names(flat_est) <- paste0(
      rep(rownames(cfm), each = ncol(cfm)),
      ":",
      colnames(cfm)
    )
    keys <- ifelse(
      b_sel,
      paste0(coefs$outcome_level, ":", bare_term),
      NA_character_
    )
  } else {
    flat_est <- cfm
    keys <- ifelse(b_sel, bare_term, NA_character_)
  }
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    estimates = flat_est,
    term_keys = keys
  )
  # Per-outcome AME on P(Y = k): avg_slopes() returns one row per
  # (predictor, outcome), aligned with the per-outcome B blocks. The
  # AME layer recomputes the same CR* matrix and hands it to
  # avg_slopes(), so AME uncertainty honors the requested estimator.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  info <- .multinom_info(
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

  new_regression_frame(coefs, info, fit)
}


# ---- Internal helpers -----------------------------------------------------

.check_nnet_available <- function() {
  .spicy_require("nnet", "A multinom fit")
}


# A multinom fit with `summ` 1, 2 or 3 groups the identical rows of its
# data before fitting, the counts as weights: summary() of nnet (7.3-21)
# then fails on it ("subscript out of bounds"), and so did the table
# (in 0.14.1 too). `summ = 0`, the default, is the fit on the rows. The
# value is read in the call; a value the call cannot give back is told
# by the rows, fewer fitted than in the data. Run by table_regression()
# before any argument is resolved (.refuse_out_of_scope_model()), where a
# `cluster` of the observations would otherwise be refused first, on its
# length, and by the frame method.
.refuse_multinom_summ <- function(fit, call = rlang::caller_env()) {
  cl <- fit$call
  if (!is.call(cl) || is.null(cl[["summ", exact = TRUE]])) {
    return(invisible(NULL))
  }
  summ <- tryCatch(
    eval(cl[["summ", exact = TRUE]], environment(stats::formula(fit))),
    error = function(e) NULL
  )
  grouped <- if (is.numeric(summ) && length(summ) == 1L) {
    summ != 0
  } else {
    n_data <- tryCatch(nrow(stats::model.frame(fit)), error = function(e) NA)
    !isTRUE(n_data == nrow(fit$fitted.values))
  }
  if (!grouped) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A `multinom` fit with `summ` other than 0 is not supported.",
      "x" = sprintf(
        paste0(
          "`summ` grouped the identical rows of the data into %d rows ",
          "weighted by their counts, and `summary()` of nnet fails on such ",
          "a fit."
        ),
        nrow(fit$fitted.values)
      ),
      "i" = "Refit without `summ`: the estimates are the same."
    ),
    class = "spicy_unsupported",
    call = call
  )
}


# Build the coefs tibble for a multinom fit. One block per non-reference
# outcome. nnet's coef matrix has dim = (n_outcomes - 1) x (n_predictors + 1).
# When the response is binary, nnet collapses the matrix to a flat named
# vector -- we handle both shapes.
.multinom_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit)
  se_mat <- summary(fit)$standard.errors

  # Normalize to matrix form (n_outcomes-1) x (n_predictors).
  if (is.matrix(cf)) {
    coef_mat <- cf
    se_full <- as.matrix(se_mat)
  } else {
    # Binary multinom: coef returns a flat named numeric vector. Promote
    # to a 1-row matrix with the lone non-reference outcome as the row.
    non_ref <- (fit$lev %||% character(0))
    non_ref <- non_ref[non_ref != fit$lev[1L]]
    # nocov: a binary multinom keeps its two levels in `lev`, and its
    # standard errors as a vector: the second arm of each line below is
    # not reached.
    rn <- if (length(non_ref) == 1L) non_ref else "outcome" # nocov
    coef_mat <- matrix(cf, nrow = 1L, dimnames = list(rn, names(cf)))
    se_vec <- if (is.null(dim(se_mat))) se_mat else se_mat[1L, ] # nocov
    se_full <- matrix(se_vec, nrow = 1L, dimnames = list(rn, names(se_vec)))
  }

  # Shared factor-meta for predictor names (column names of coef_mat).
  factor_meta <- detect_factor_term_meta(fit)
  pred_names <- colnames(coef_mat)
  ft_vec <- vapply(
    pred_names,
    function(n) factor_meta[[n]]$factor_term %||% NA_character_,
    character(1)
  )
  lvl_vec <- vapply(
    pred_names,
    function(n) factor_meta[[n]]$factor_level %||% NA_character_,
    character(1)
  )
  pos_vec <- vapply(
    pred_names,
    function(n) factor_meta[[n]]$factor_level_pos %||% NA_integer_,
    integer(1)
  )
  parent_var_vec <- ifelse(is.na(ft_vec), pred_names, ft_vec)
  label_vec <- ifelse(is.na(lvl_vec), pred_names, lvl_vec)

  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  out_blocks <- list()

  for (out in rownames(coef_mat)) {
    est <- unname(coef_mat[out, ])
    se <- unname(se_full[out, pred_names])
    stat <- est / se
    p_value <- 2 * stats::pnorm(-abs(stat))
    ci_lower <- est - z_crit * se
    ci_upper <- est + z_crit * se
    # Phase 7c4: prefix the term with the outcome so it uniquely
    # identifies each (outcome, predictor) pair. The downstream body
    # builder uses `term` as the per-model pivot key; without the
    # prefix, all 2-outcome rows for "(Intercept)" would collapse to
    # a single rendered row. The displayed `label` carries the same
    # prefix so the rendered text shows e.g.
    # "versicolor: (Intercept)" / "virginica: (Intercept)" under the
    # predictor section header.
    block <- data.frame(
      term = paste0(out, ": ", pred_names),
      parent_var = parent_var_vec,
      label = paste0(out, ": ", label_vec),
      factor_level_pos = as.integer(pos_vec),
      is_ref = rep(FALSE, length(pred_names)),
      estimate_type = rep("B", length(pred_names)),
      estimate = est,
      std_error = se,
      df = rep(Inf, length(pred_names)),
      statistic = stat,
      p_value = p_value,
      ci_lower = ci_lower,
      ci_upper = ci_upper,
      test_type = rep("z", length(pred_names)),
      outcome_level = rep(out, length(pred_names)),
      # The prefixed "<outcome>: (Intercept)" rows are the model's
      # intercepts: `show_intercept` and `keep` / `drop` treat them so.
      is_intercept = pred_names == "(Intercept)",
      stringsAsFactors = FALSE
    )
    ref_rows <- .multinom_reference_rows(fit, outcome = out)
    if (nrow(ref_rows) > 0L) {
      block <- rbind(block, ref_rows)
    }
    out_blocks[[length(out_blocks) + 1L]] <- block
  }

  do.call(rbind, out_blocks)
}


# One reference row per (outcome, factor predictor). Mirrors the merMod /
# lm reference-row builder but takes an outcome argument so the row
# carries its block's outcome_level.
.multinom_reference_rows <- function(fit, outcome) {
  fts <- detect_factor_terms(fit)
  if (length(fts) == 0L) {
    return(.empty_multinom_block())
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
      term = paste0(outcome, ": ", term_name),
      parent_var = ft$factor_term,
      label = paste0(outcome, ": ", ref_lvl),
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
      outcome_level = outcome,
      is_intercept = FALSE,
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0L) {
    return(.empty_multinom_block())
  }
  do.call(rbind, rows)
}


# Empty multinom block carrying the outcome_level column so rbind() with
# the populated blocks does not error on missing columns.
.empty_multinom_block <- function() {
  out <- .empty_coefs_frame()
  out$outcome_level <- character(0)
  out$is_intercept <- logical(0)
  out
}


# Build the info list for a multinom fit.
.multinom_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  fam <- list(family = "multinomial", link = "logit")

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # nnet's nobs accessor is not registered. summary(fit)$n returns the
  # neural-network LAYER SIZES (e.g. c(2, 0, 3) for a 2-input / 0-hidden
  # / 3-output network), NOT the sample size. The sample count lives on
  # fit$fitted.values (one row per observation), less the rows of prior
  # weight 0, which are not observations.
  pos <- .positive_weight_rows(fit$weights)
  n_obs <- as.integer(
    if (is.null(pos)) nrow(fit$fitted.values) else sum(pos)
  )

  # Pseudo-R^2 against the intercept-only baseline-category logit. Its
  # log-likelihood has the same closed form as the ordinal null model's
  # (both reproduce the marginal category frequencies exactly), so the
  # helper is shared -- see .ordinal_null_loglik(). nnet::multinom has
  # no nobs() method, so n comes from the fitted-values row count.
  pr2 <- .multinom_pseudo_r2(fit, n_obs)

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = list(
      mcfadden = pr2$mcfadden,
      nagelkerke = pr2$nagelkerke,
      tjur = NA_real_
    ),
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
    nobs = n_obs
  )

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE,
    standardise_refit = FALSE
  )

  ref_outcome <- if (!is.null(fit$lev) && length(fit$lev) > 0L) {
    fit$lev[1L]
  } else {
    NA_character_
  }

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = "Multinomial logistic regression",
    exp_applied = FALSE,
    exp_header = NA_character_,
    response_levels = as.character(fit$lev %||% character(0)),
    reference_outcome = ref_outcome
  )

  list(
    class = "multinom",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = n_obs,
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


# McFadden and Nagelkerke pseudo-R^2 for a baseline-category logit fit.
# The null model is intercept-only, whose log-likelihood is the closed-form
# multinomial log-likelihood of the marginal category frequencies (shared
# with the ordinal path; see .ordinal_null_loglik()). n is the sum of the
# case weights (the number of rows without weights), as for polr, clm and
# the glm path, so a fit weighted by counts gives the values of its
# expanded data: nnet keeps the weights on fit$weights.
.multinom_pseudo_r2 <- function(fit, n_obs) {
  ll_full <- tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
    NA_real_
  }) # nocov
  n <- sum(fit$weights %||% n_obs)
  .lr_pseudo_r2(ll_full, .ordinal_null_loglik(fit), as.numeric(n))
}
