# ---------------------------------------------------------------------------
# as_regression_frame() method for mmrm::mmrm() fits (mixed models for
# repeated measures).
#
# An MMRM is a marginal linear model: the mean is X b and the rows of one
# subject share a parametric covariance (unstructured, Toeplitz, AR(1),
# compound symmetry, spatial, ...), with no random effects. It sits beside
# nlme::gls() in the "Mixed effects" family.
#
# Extraction strategy:
#   * coefficient rows from summary(fit)$coefficients: the estimate, the
#     SE, the df and the p-value of the method the fit was asked for
#     (`method =`: Satterthwaite, Kenward-Roger, Residual, Between-Within;
#     `vcov =`: Asymptotic, Kenward-Roger(-Linear), Empirical*). spicy
#     reads that choice and never recomputes it (registry cell "classical
#     (the fit's own)", as for geeglm and fixest): the KR matrices are made
#     at fit time. spicy's `vcov` tokens and `cluster` are refused with the
#     mmrm refit that gives the same estimator. mmrm >= 0.3.16, the first
#     whose vcov() returns the matrix of the fit (before, always the
#     asymptotic one, which would have mislabeled the SE).
#   * the Empirical estimators are the cluster-robust sandwiches by
#     subject: Empirical = CR0, Empirical-Bias-Reduced = CR2,
#     Empirical-Jackknife = CR3 (checked against clubSandwich on the
#     equivalent gls, dev/decisions/2026-12-17-mmrm.md), and the note names
#     them so.
#   * mmrm has no nobs() method and its sigma() falls to sigma.default(),
#     a number without meaning for a structured covariance: the counts
#     come from mmrm::component(), sigma is never shown.
#   * information criteria: AIC(logLik(fit)) and BIC(logLik(fit)), whose
#     parameter count is that of the likelihood (the covariance parameters
#     under REML, the covariance and mean parameters under ML, as
#     anova.mmrm() counts them); AIC(fit) of mmrm counts the covariance
#     parameters only, also under ML. AICc is mmrm's own,
#     AIC(fit, corrected = TRUE).
#   * the covariance structure is model-defining: the note names it in
#     words, with its number of parameters, REML or ML and the subject
#     variable. Its parameters are not rows of the table.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `mmrm` fits (mmrm::mmrm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.mmrm <- function(
  fit,
  vcov = "classical",
  vcov_label = NULL,
  cluster = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  standardized = "none",
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_mmrm_available()
  # The public validator refuses these first; the guards cover a direct
  # frame call (the geeglm precedent).
  if (!.is_model_vcov(vcov)) {
    .mmrm_refuse_vcov(vcov)
  }
  if (!is.null(cluster)) {
    .mmrm_refuse_cluster()
  }
  if (!identical(standardized %||% "none", "none")) {
    .mmrm_refuse_standardized(standardized)
  }

  coefs <- .mmrm_coefs(fit, ci_level = ci_level)
  # The term-level Wald chi-square under the fit's own variance
  # (`.term_wald_test()`, car's Type II convention or Type III).
  pc <- .attach_partial_chi2_ml(
    coefs,
    fit,
    show_columns,
    vcov_matrix = .mmrm_vcov(fit),
    model_id = model_id
  )
  coefs <- pc$coefs
  # avg_slopes() reads vcov(fit), the matrix of the fit.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = "classical",
    cluster = NULL
  )
  info <- .mmrm_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  info$extras$partial_chi2_test <- pc$test
  # Read at once: the AME took the df of their contrasts (the note says
  # no "smallest df").
  info$extras$ame_contrast_df <- isTRUE(attr(coefs, "ame_contrast_df"))
  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` refusal for a bare `mmrm_tmb` fit.
#'
#' `mmrm::fit_mmrm()` returns the low-level fit, without the class `mmrm`
#' nor its `summary()` (no df, no tests).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.mmrm_tmb <- function(fit, ...) {
  spicy_abort(
    c(
      "A low-level `mmrm::fit_mmrm()` fit is not supported by `table_regression()`.",
      "i" = paste0(
        "It carries neither the degrees of freedom nor the tests of the ",
        "model."
      ),
      "i" = "Fit the model with `mmrm::mmrm()`, which is supported."
    ),
    class = "spicy_unsupported"
  )
}


# ---- Internal helpers -----------------------------------------------------

.check_mmrm_available <- function() {
  .spicy_require("mmrm", "An mmrm fit")
}

# The variance of the coefficients, as the fit computed it. An aliased
# coefficient has an NA row and column: the estimated coefficients only.
.mmrm_vcov <- function(fit) {
  b <- stats::coef(fit)
  V <- as.matrix(stats::vcov(fit))
  keep <- names(b)[!is.na(b)]
  V[keep, keep, drop = FALSE]
}

# The refit that gives each estimator of `vcov` with mmrm, for the
# refusal: the matrix is computed when the model is fitted.
.mmrm_vcov_refit <- function(vt) {
  if (identical(vt, "CR0")) {
    return("`mmrm(..., vcov = \"Empirical\")` gives CR0")
  }
  if (identical(vt, "CR2")) {
    return("`mmrm(..., vcov = \"Empirical-Bias-Reduced\")` gives CR2")
  }
  if (identical(vt, "CR3")) {
    return("`mmrm(..., vcov = \"Empirical-Jackknife\")` gives CR3")
  }
  paste0(
    "`mmrm(..., vcov = \"Empirical\")`, `\"Empirical-Bias-Reduced\"` or ",
    "`\"Empirical-Jackknife\"` give the CR0, CR2 or CR3 sandwich by subject"
  )
}

# Classed refusal of spicy's `vcov` tokens on an mmrm fit. `call` is the
# function the user called, so that the error names it.
.mmrm_refuse_vcov <- function(vt, call = rlang::caller_env()) {
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` is not available for `mmrm` models.", vt),
      "i" = paste0(
        "The variance of an mmrm fit is chosen when the model is fitted, ",
        "and the table shows the one the fit carries."
      ),
      "i" = paste0(
        "Refit the model: ",
        if (!identical(vt, .KR_VCOV)) paste0(.mmrm_vcov_refit(vt), "; "),
        "`method = \"Kenward-Roger\"` gives the Kenward-Roger ",
        "adjustment."
      )
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# Classed refusal of `cluster` on an mmrm fit: the clusters are the
# subjects of the covariance term.
.mmrm_refuse_cluster <- function(
  model_index = NULL,
  call = rlang::caller_env()
) {
  lead <- "`cluster` is not used for `mmrm` models."
  if (!is.null(model_index)) {
    lead <- spicy_fmt("note_model_prefix", model_index, lead)
  }
  spicy_abort(
    c(
      lead,
      "i" = paste0(
        "The clusters of an mmrm fit are the subjects of its covariance ",
        "term, `us(visit | subject)`."
      ),
      "i" = paste0(
        "For a sandwich by subject, refit with ",
        "`mmrm(..., vcov = \"Empirical\")`."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# Classed refusal of `standardized` on an mmrm fit.
.mmrm_refuse_standardized <- function(standardized) {
  spicy_abort(
    c(
      sprintf(
        "`standardized = \"%s\"` is not available for `mmrm` models.",
        standardized
      ),
      "i" = paste0(
        "The response of a repeated-measures model has one SD per visit ",
        "and no single scale to standardize on."
      ),
      "i" = paste0(
        "Standardize the predictors before fitting to compare effect ",
        "magnitudes."
      )
    ),
    class = "spicy_unsupported_standardized"
  )
}

# The coefficient rows, from summary(): the SE, df and p-value of the
# method of the fit. An aliased coefficient keeps its row with an NA
# estimate (the rank note of `.unestimated_coefs()`).
.mmrm_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit)
  nm <- names(cf)
  tab <- summary(fit)$coefficients
  pick <- function(col) unname(tab[nm, col])
  est <- unname(cf)
  se <- pick("Std. Error")
  df <- as.numeric(pick("df"))
  t_crit <- stats::qt(0.5 + ci_level / 2, df = df)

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
    df = df,
    statistic = pick("t value"),
    p_value = pick("Pr(>|t|)"),
    ci_lower = est - t_crit * se,
    ci_upper = est + t_crit * se,
    test_type = rep("t", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .nlme_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}

# The counts of an mmrm fit: rows used, subjects. mmrm has no nobs().
.mmrm_n_obs <- function(fit) {
  as.integer(mmrm::component(fit, "n_obs"))
}
.mmrm_n_subjects <- function(fit) {
  as.integer(mmrm::component(fit, "n_subjects"))
}

# The fit statistics. AIC and BIC from the log-likelihood, whose `df`
# attribute counts the covariance parameters under REML and adds the mean
# parameters under ML, and whose `nobs` is the number of subjects (BIC on
# log subjects, the SAS convention). Under REML they equal AIC(fit) and
# BIC(fit) of mmrm.
.mmrm_fit_stats <- function(fit) {
  ll <- stats::logLik(fit)
  list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_marginal = NA_real_,
    r2_conditional = NA_real_,
    aic = stats::AIC(ll),
    bic = stats::BIC(ll),
    aicc = stats::AIC(fit, corrected = TRUE),
    log_lik = as.numeric(ll),
    deviance = stats::deviance(fit),
    sigma = NA_real_,
    nobs = .mmrm_n_obs(fit)
  )
}

# The label of the variance the fit carries.
.mmrm_vcov_label <- function(fit) {
  subj <- fit$formula_parts$subject_var
  switch(
    fit$vcov %||% "Asymptotic",
    "Asymptotic" = spicy_str("note_vcov_classical_model"),
    "Kenward-Roger" = spicy_str("note_vcov_kenward_roger"),
    "Kenward-Roger-Linear" = spicy_str("note_vcov_kenward_roger_linear"),
    "Empirical" = .robust_vcov_label("CR0", subj),
    "Empirical-Bias-Reduced" = .robust_vcov_label("CR2", subj),
    "Empirical-Jackknife" = .robust_vcov_label("CR3", subj),
    fit$vcov # nocov -- mmrm 0.3.19 offers the six above
  )
}

# TRUE when the variance of the fit is a sandwich by subject.
.mmrm_is_empirical <- function(fit) {
  startsWith(fit$vcov %||% "", "Empirical")
}

# The covariance structure of the fit, for the note: its type, the number
# of its parameters, the estimation, the subject and the group variable.
.mmrm_cov_info <- function(fit) {
  fp <- fit$formula_parts
  list(
    type = fp$cov_type,
    n_theta = length(fit$theta_est),
    reml = isTRUE(fit$reml),
    subject = fp$subject_var,
    group = fp$group_var
  )
}

# The response label: mmrm keeps the data it was given, labels included,
# in fit$data.
.extract_dv_label_mmrm <- function(fit, dv) {
  lab <- attr(fit$data[[dv]], "label")
  if (is.character(lab) && length(lab) == 1L && nzchar(lab)) lab else dv
}

# Build the info list of an mmrm fit.
.mmrm_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  subj <- fit$formula_parts$subject_var
  wk <- .weights_kind_from_fit(fit)

  supports <- list(
    ame = TRUE,
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = FALSE,
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    # mmrm keeps an aliased coefficient as NA, which .unestimated_coefs()
    # reads; no random part can be singular.
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = "Mixed model for repeated measures",
    exp_applied = FALSE,
    exp_header = NA_character_,
    mmrm_method = fit$method %||% "Satterthwaite",
    mmrm_vcov = fit$vcov %||% "Asymptotic",
    mmrm_cov = .mmrm_cov_info(fit)
  )

  list(
    class = "mmrm",
    family = list(family = "gaussian", link = "identity"),
    dv = dv,
    dv_label = .extract_dv_label_mmrm(fit, dv),
    n_obs = .mmrm_n_obs(fit),
    n_groups = stats::setNames(.mmrm_n_subjects(fit), subj),
    weights_kind = wk,
    random_effects = empty_random_effects(),
    fit_stats = .mmrm_fit_stats(fit),
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% .mmrm_vcov_label(fit),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = supports,
    extras = extras
  )
}

# The checks of `nested = TRUE` over a hierarchy that holds an mmrm fit,
# before any frame is built:
#   * mmrm fits are compared with mmrm fits only: the likelihood of
#     another class counts its parameters otherwise (nlme counts the
#     fixed effects under REML, mmrm does not);
#   * no fit carries an Empirical variance: the likelihood-ratio test
#     would ignore the sandwich the coefficient rows show;
#   * the fits use the same rows. anova.mmrm() compares the columns of
#     the data given to each fit, not the rows each one used (mmrm
#     0.3.19), so two fits that dropped different rows for a missing
#     covariate were compared;
#   * fits by REML must share their fixed effects (check_nested_reml_pair()).
.mmrm_check_nested <- function(models, call = rlang::caller_env()) {
  is_mmrm <- vapply(models, inherits, logical(1), "mmrm")
  if (!all(is_mmrm)) {
    spicy_abort(
      c(
        "`nested = TRUE` cannot mix an `mmrm` fit with other model classes.",
        "i" = paste0(
          "The likelihood of another class counts its parameters ",
          "otherwise: the change test would take the wrong df."
        ),
        "i" = "Compare mmrm fits with mmrm fits, or use `nested = FALSE`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  emp <- vapply(models, .mmrm_is_empirical, logical(1))
  if (any(emp)) {
    spicy_abort(
      c(
        sprintf(
          "`nested = TRUE` is not available for an mmrm fit with an Empirical `vcov` (%s).",
          .fmt_and(sprintf("Model %d", which(emp)))
        ),
        "i" = paste0(
          "The likelihood-ratio test of two fits rests on the model-based ",
          "variance and ignores the sandwich their coefficient rows show."
        ),
        "i" = paste0(
          "Refit the models without `vcov = \"Empirical\"` to compare ",
          "them, or use `nested = FALSE`."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  rows <- lapply(models, function(m) sort(rownames(stats::model.frame(m))))
  for (k in seq_len(length(models) - 1L)) {
    a <- rows[[k]]
    b <- rows[[k + 1L]]
    # Different counts are refused by the general check, which gives them.
    if (length(a) == length(b) && !identical(a, b)) {
      spicy_abort(
        c(
          sprintf(
            "`nested = TRUE`: Models %d and %d use different rows of the data.",
            k,
            k + 1L
          ),
          "i" = paste0(
            "Each drops the rows with a missing value on its own ",
            "variables, and two likelihoods of different rows cannot be ",
            "compared."
          ),
          "i" = paste0(
            "Refit every model on the rows they all use: drop the rows ",
            "with a missing value on any variable of the largest model, ",
            "then fit each model on that data."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    check_nested_reml_pair(models[[k]], models[[k + 1L]])
  }
  invisible(NULL)
}
