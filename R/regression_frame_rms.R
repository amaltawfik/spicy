# ---------------------------------------------------------------------------
# Phase 6g: as_regression_frame() methods for rms (Harrell's Regression
# Modeling Strategies package).
#
# Four model classes:
#   * ols  -- rms::ols() linear regression. class = c("ols", "rms", "lm")
#   * lrm  -- rms::lrm() binary / ordinal logistic. class = c("lrm",
#             "rms", "glm")
#   * cph  -- rms::cph() Cox proportional hazards. class = c("cph",
#             "rms", "coxph")
#   * Glm  -- rms::Glm() general GLM wrapper. class = c("Glm", "rms",
#             "glm", "lm")
#
# All four inherit from a standard base class. The base methods could
# theoretically dispatch via fallback, but they error on rms fits
# because rms's S3 methods for stats::vcov / summary require a
# datadist() setup that the bare-fit-only path lacks. We therefore
# write dedicated methods that pull directly from rms-specific slots:
#   - stats::coef(fit)  -- works on all four (returns named vector with
#                          "Intercept" + "varname=level" factor syntax)
#   - fit$var           -- the raw variance-covariance matrix
#   - fit$stats         -- the R^2 / Brier / Dxy / C / etc. summary
#   - fit$df.residual   -- residual DF (ols only)
#
# Factor coefficient naming: rms uses `varname=level` (e.g. `am=manual`)
# rather than the lm convention `amanual`. The factor metadata is
# parsed via regex `^(\w[\w.]*)=(.+)$` so we don't need to consult
# xlevels. The coefs table names the row in the lm convention, the key
# on which the rows of a table align (a glm, polr or coxph fit of the
# same predictor, and the AME rows); the rms name stays the key of the
# coefficient vector and of its variance (.rms_term_keys()).
#
# Intercept naming: rms uses "Intercept" (no parentheses). We rename
# it to "(Intercept)" in the coefs table for schema consistency with
# every other class spicy supports.
#
# Ordinal lrm (more than two outcome levels, fit$non.slopes > 1): the
# (k - 1) intercepts "y>=j" are the cut-points of a proportional-odds
# model. They leave the coefficient rows for info$extras$thresholds, in
# the convention of the polr Thresholds block (.lrm_thresholds()), and
# the frame's family is "cumulative", as polr's is.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `ols` fits (rms::ols()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.ols <- function(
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
  .check_rms_available()
  .refuse_rms_rank(fit)
  .refuse_rms_zero_weights(fit)

  coefs <- .rms_coefs(fit, ci_level = ci_level, is_glm = FALSE)
  # CR* -> rms::robcov() cluster sandwich. ols keeps Wald t with df.residual
  # (the rms convention); a no-op for the default. estimates carries the
  # intercept renamed to "(Intercept)" so the rows align by name. One
  # sandwich serves the coefficient rows and the AME.
  vc <- .rms_frame_vcov(fit, vcov, cluster)
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "t",
    estimates = .rms_coef_named(fit),
    term_keys = .rms_term_keys(coefs, fit),
    vc = vc
  )
  # AME rows when requested (finding M2): response-scale avg_slopes(),
  # under the robust vcov when one was requested.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster,
    vcov_matrix = .rms_ame_vcov(vc, fit)
  )
  info <- .rms_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    rms_class = "ols"
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_,
      estimator = "Huber"
    )
  }

  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `lrm` fits (rms::lrm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.lrm <- function(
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
  .check_rms_available()
  .refuse_rms_rank(fit)
  .refuse_rms_zero_weights(fit)
  # rms::lrm.fit() returns class "lrm" without terms or formula (and rms
  # >= 8.2-0 sends intercept-only models there): nothing names the outcome
  # or the predictors, so refuse before any slot is read.
  if (is.null(fit$terms)) {
    spicy_abort(
      c(
        "This `lrm` fit has no model formula: it comes from `rms::lrm.fit()`.",
        "i" = "Refit with `rms::lrm(y ~ x, data = ...)`."
      ),
      class = "spicy_unsupported"
    )
  }

  coefs <- .rms_coefs(fit, ci_level = ci_level, is_glm = TRUE)
  # CR* -> rms::robcov() cluster sandwich (Wald z); a no-op for the default.
  # One sandwich serves the slope rows, the AME and the cut-points.
  vc <- .rms_frame_vcov(fit, vcov, cluster)
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    estimates = .rms_coef_named(fit),
    term_keys = .rms_term_keys(coefs, fit),
    vc = vc
  )
  # AME rows when requested (finding M2): response-scale avg_slopes(),
  # under the robust vcov when one was requested.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster,
    vcov_matrix = .rms_ame_vcov(vc, fit)
  )
  info <- .rms_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    rms_class = "lrm"
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_,
      estimator = "Huber"
    )
  }
  # An ordinal lrm's cut-points, under the estimator of the slope rows;
  # NULL for a binary lrm, whose frame stays as it was.
  thresholds <- .lrm_thresholds(fit, vc)
  if (!is.null(thresholds)) {
    info$extras$thresholds <- thresholds
    info$extras$response_levels <- .lrm_levels(fit)
  }

  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `cph` fits (rms::cph()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.cph <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  tau = NULL,
  at_time = NULL,
  boot_n = 1000L,
  ...
) {
  .check_rms_available()
  .refuse_rms_rank(fit)

  coefs <- .rms_coefs(fit, ci_level = ci_level, is_glm = TRUE)
  # CR* -> rms::robcov() == the Lin-Wei grouped-dfbeta sandwich (= coxph
  # cluster=); Wald z. No intercept row, so no rename needed. No-op by default.
  vc <- .rms_frame_vcov(fit, vcov, cluster)
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    estimates = .rms_coef_named(fit),
    term_keys = .rms_term_keys(coefs, fit),
    vc = vc
  )
  # RMST / risk-difference rows, by the coxph engine on the coxph() of the
  # same call (.cph_estimand_twin()); NULL when none is requested.
  estimands <- .cph_estimand_rows(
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
  if (.cph_strat_left_out(fit)) {
    spicy_warn(
      c(
        "`cph()` left `rms::strat()` out of the fit: the model is not stratified.",
        "i" = .CPH_STRAT_HINT
      ),
      class = "spicy_caveat"
    )
  }
  info <- .rms_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    rms_class = "cph"
  )
  if (!is.null(estimands)) {
    info$extras$survival_estimands <- .estimand_extras(estimands)
  }
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_,
      estimator = "Lin-Wei"
    )
  }

  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `Glm` fits (rms::Glm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.Glm <- function(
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
  .check_rms_available()

  # The AME say it themselves, in the same words.
  if (.rms_offset_left_out(fit) && !any(.AME_COLUMN_TOKENS %in% show_columns)) {
    spicy_warn(
      c(
        "`Glm()` left its `offset` argument out of the fit.",
        "i" = "Write the offset in the formula, `+ offset(...)`, and refit."
      ),
      class = "spicy_caveat"
    )
  }
  coefs <- .rms_coefs(fit, ci_level = ci_level, is_glm = TRUE)
  # CR* -> rms::robcov() cluster sandwich (Wald z); a no-op for the default.
  # One sandwich serves the coefficient rows and the AME.
  vc <- .rms_frame_vcov(fit, vcov, cluster)
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    estimates = .rms_coef_named(fit),
    term_keys = .rms_term_keys(coefs, fit),
    vc = vc
  )
  # AME rows when requested (finding M2): response-scale avg_slopes(),
  # under the robust vcov when one was requested. marginaleffects has no
  # rms::Glm support (rms's predict.Glm rejects the glm-style
  # type = "response"), but a Glm object carries the full stats::glm
  # components, so demoting the class hands avg_slopes() the native glm
  # path -- same fit, same coefficients, same model-based vcov
  # (oracle-checked against stats::glm on the same data). The robust
  # matrix is rms's, formed on the Glm: the demoted fit has no cluster
  # sandwich of its own.
  fit_for_ame <- .rms_as_glm(fit)
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit_for_ame,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster,
    vcov_matrix = .rms_ame_vcov(vc, fit)
  )
  info <- .rms_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    rms_class = "Glm"
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_,
      estimator = "Huber"
    )
  }

  new_regression_frame(coefs, info, fit)
}


# ---- Internal helpers -----------------------------------------------------

# An ols or lrm fit with rows of prior weight 0. Its estimates are
# those of the fit without these rows, but rms counts them: n, the
# statistics of `fit$stats` (Model L.R. of ols, g, gr, gp), the BIC and
# the cluster sandwich of robcov() are those of a larger sample (ols
# Model L.R. 7.016 against 6.719, lrm BIC 451.73 against 451.60 on
# MASS::birthwt with 8 such rows, 2026-12-17). Refused, with the remedy.
# cph refuses these weights itself. A Glm is tabulated: it is the glm
# it also is, and only its n and its BIC counted these rows (753
# against 747, BIC 975.695 against 975.663 on carData::Mroz with 6 such
# rows); both are read over the rows of positive weight (.rms_nobs(),
# .rms_fit_stats()).
.refuse_rms_zero_weights <- function(fit) {
  n0 <- sum((fit$prior.weights %||% fit$weights) == 0, na.rm = TRUE)
  if (n0 == 0L) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "An `%s` fit with zero weights is not supported.",
        class(fit)[1L]
      ),
      "x" = sprintf(
        paste0(
          "%d row(s) have a prior weight of 0, and n, the statistics ",
          "of the model and the robust variance of the fit count them."
        ),
        n0
      ),
      "i" = paste0(
        "Drop the rows of weight 0 from the data and refit: the ",
        "estimates are the same."
      )
    ),
    class = "spicy_unsupported"
  )
}


# A fit on a predictor that is a combination of the others, or a constant.
# lrm() and cph() return an object that holds `fail = TRUE` alone, as after any
# failure, but an ordinal lrm() can pass the check of rms, as the rounding
# goes. A Glm() has the estimates of its glm, and is tabulated.
.refuse_rms_rank <- function(fit) {
  fn <- class(fit)[1L]
  failed <- isTRUE(fit[["fail"]])
  # bootcov() leaves an lrm without the variance of the model.
  known <- !.rms_has_own_vcov(fit) || !is.null(.rms_model_vcov(fit))
  if (!failed && !(known && inherits(fit, c("ols", "lrm")))) {
    return(invisible(NULL))
  }
  V <- if (!failed) .rms_whole_vcov(fit)
  if (is.null(V)) {
    spicy_abort(
      c(
        if (failed) {
          sprintf(
            "This `%s` fit has no estimates: `rms::%s()` could not fit the model.",
            fn,
            fn
          )
        } else {
          sprintf(
            "This `%s` fit has no standard errors: its information matrix is singular.",
            fn
          )
        },
        "i" = paste0(
          "A constant predictor, or one that is a combination of the others, ",
          "is one cause: leave it out and refit."
        )
      ),
      class = "spicy_unsupported"
    )
  }
  b <- stats::coef(fit)
  gone <- names(b)[is.na(b)]
  constant <- character()
  slopes <- seq_len(ncol(V)) > fit[["non.slopes"]]
  # A constant is a combination of the intercept alone: with an indicator per
  # category, each is one of the intercept and of the others.
  if (length(gone) == 0L && !.is_singular_vcov(V, slopes)) {
    constant <- names(b)[slopes][.constant_slopes(V, slopes)]
    if (length(constant) == 0L) {
      return(invisible(NULL))
    }
    gone <- constant
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "The standard errors of this `%s` fit are wrong: %s, and ",
          "`rms::%s()` computes them with it."
        ),
        fn,
        if (length(constant) > 0L) {
          sprintf("`%s` is constant or nearly so", constant[1L])
        } else {
          "a predictor is constant or a combination of the others"
        },
        fn
      ),
      "i" = sprintf(
        "Leave %s out of the formula and refit.",
        if (length(gone) > 0L) paste0("`", gone, "`", collapse = ", ") else "it"
      )
    ),
    class = "spicy_unsupported"
  )
}

# The model variance of an ols or lrm fit, NULL when rms cannot invert the
# information matrix. Not that of robcov() or bootcov(), singular with few
# clusters or resamples.
.rms_whole_vcov <- function(fit) {
  .rms_model_vcov(fit) %||%
    tryCatch(as.matrix(stats::vcov(fit)), error = function(e) NULL)
}

# TRUE when `V` is the variance of a design where one of the `slopes` is a
# combination of the others. As the rounding goes, ols() then drops a column as
# lm() does, or gives slopes of 1e13, and lrm() one solution among others: the
# variance is that of the whole design (rms 8.3.0). It has a negative diagonal,
# or the smallest eigenvalue of its correlations is 0 to the rounding: 2e-15 at
# most over 3 to 61 slopes, where two predictors apart by one part in a million
# leave 4e-13 and an outcome that a predictor separates 7e-7.
.is_singular_vcov <- function(V, slopes = rep(TRUE, ncol(V))) {
  v <- diag(V)
  # 0 for a fit without residuals, NaN for one without residual df.
  if (!isTRUE(all(v != 0))) {
    return(FALSE)
  }
  if (any(v < 0)) {
    return(TRUE)
  }
  r <- stats::cov2cor(V)[slopes, slopes, drop = FALSE]
  ncol(r) > 1L && min(eigen(r, TRUE, only.values = TRUE)$values) < 4e-14
}

# Which of the `slopes` are those of a constant: ols() keeps it beside the
# intercept, with estimates of 1e12, and an ordinal lrm() can. Their
# correlation with the intercept is 1 to the rounding: 3e-16 off for ols(),
# 2e-15 for lrm(). A predictor whose mean is m times its standard deviation
# leaves about 1 / (2 m^2), the bound for m of 3.5 million. lrm() fits none
# beyond 1 million.
.constant_slopes <- function(V, slopes) {
  r <- abs(suppressWarnings(stats::cov2cor(V)))[!slopes, slopes, drop = FALSE]
  which(apply(r > 1 - 4e-14, 2L, any))
}


.check_rms_available <- function() {
  .spicy_require("rms", "An rms fit")
}


# Build the coefs tibble for an rms fit. Reads from fit$var (vcov) +
# stats::coef(fit). Renames "Intercept" -> "(Intercept)" and parses
# "varname=level" factor encoding into parent_var + label.
.rms_coefs <- function(fit, ci_level, is_glm) {
  cf <- stats::coef(fit)
  # stats::vcov dispatches to rms::vcov.rms which works without
  # datadist (fit$var is only populated on ols; lrm/cph need vcov()).
  V <- as.matrix(stats::vcov(fit))
  est <- unname(cf)
  se <- sqrt(diag(V))
  nm_raw <- names(cf)

  # Normalize the intercept name for cross-class schema consistency.
  nm <- ifelse(nm_raw == "Intercept", "(Intercept)", nm_raw)

  # cph has no intercept (baseline hazard absorbs it); drop the row
  # if rms reports one (defensive -- usually it doesn't).
  if (inherits(fit, "cph") && "(Intercept)" %in% nm) {
    # nocov start
    keep <- nm != "(Intercept)"
    est <- est[keep]
    se <- se[keep]
    nm <- nm[keep]
    nm_raw <- nm_raw[keep]
    # nocov end
  }

  # An ordinal lrm's intercepts are its cut-points: the Thresholds block
  # reports them (.lrm_thresholds()). Dropped before the factor parsing
  # below, which would read "y>=4" as level "4" of a factor "y>".
  cuts <- .lrm_cut_names(fit)
  if (length(cuts) > 0L) {
    keep <- !nm_raw %in% cuts
    est <- est[keep]
    se <- se[keep]
    nm <- nm[keep]
    nm_raw <- nm_raw[keep]
  }

  # Inference: ols uses Wald-t with df.residual; lrm / cph / Glm use
  # Wald z-asymptotic.
  if (is_glm) {
    stat <- est / se
    p_value <- 2 * stats::pnorm(-abs(stat))
    df <- rep(Inf, length(est))
    z_crit <- stats::qnorm(0.5 + ci_level / 2)
    ci_lower <- est - z_crit * se
    ci_upper <- est + z_crit * se
    test_type_col <- rep("z", length(est))
  } else {
    dfr <- tryCatch(
      fit$df.residual %||% stats::df.residual(fit),
      error = function(e) Inf
    )
    # Defensive: a genuine rms::ols() fit always carries a finite
    # df.residual, so this NULL/non-finite fallback is never reached.
    if (is.null(dfr) || !is.finite(dfr)) {
      dfr <- Inf # nocov
    }
    stat <- est / se
    p_value <- 2 * stats::pt(-abs(stat), df = dfr)
    df <- rep(as.numeric(dfr), length(est))
    t_crit <- stats::qt(0.5 + ci_level / 2, df = dfr)
    ci_lower <- est - t_crit * se
    ci_upper <- est + t_crit * se
    test_type_col <- rep("t", length(est))
  }

  # Factor-meta from rms's "varname=level" naming convention; a logical
  # predictor is the factor FALSE / TRUE of lm's design matrix.
  lgl <- .rms_logical_vars(fit)
  codings <- .rms_codings(fit)
  factor_meta <- .rms_factor_meta(fit, nm_raw, lgl, codings)
  ft <- vapply(
    nm_raw,
    function(n) factor_meta[[n]]$factor_term %||% NA_character_,
    character(1)
  )
  lvl <- vapply(
    nm_raw,
    function(n) factor_meta[[n]]$factor_level %||% NA_character_,
    character(1)
  )
  pos <- vapply(
    nm_raw,
    function(n) factor_meta[[n]]$factor_level_pos %||% NA_integer_,
    integer(1)
  )

  # Each row takes the lm spelling of its term: "smokeyes" for rms's
  # "smoke=yes" (see the header). A row that is no factor level (a
  # numeric predictor, an interaction) is its own parent, as in lm.
  nm <- .rms_row_terms(nm_raw, lgl, .rms_transformed_terms(fit))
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
    test_type = test_type_col,
    stringsAsFactors = FALSE
  )

  ref_rows <- .rms_reference_rows(fit, factor_meta, lgl, codings)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Parse rms's "varname=level" factor encoding into a list keyed by
# the raw coef name. For non-factor terms (e.g. "Intercept", "wt") and
# interactions ("wt * cyl=6", a flat row as in lm) the corresponding list
# entry has NA factor_term. A logical predictor `lgl` is level TRUE of
# the factor FALSE / TRUE.
# A contrast (`codings`, `.rms_codings()`) is named by its coefficient.
.rms_factor_meta <- function(
  fit,
  nm_raw,
  lgl = character(0),
  codings = .rms_codings(fit)
) {
  out <- list()
  for (nm in nm_raw) {
    if (nm %in% lgl) {
      out[[nm]] <- list(
        factor_term = nm,
        factor_level = "TRUE",
        factor_level_pos = 2L
      )
      next
    }
    if (
      nm == "Intercept" ||
        !grepl("=", nm, fixed = TRUE) ||
        grepl(" * ", nm, fixed = TRUE)
    ) {
      out[[nm]] <- list(
        factor_term = NA_character_,
        factor_level = NA_character_,
        factor_level_pos = NA_integer_
      )
      next
    }
    parts <- strsplit(nm, "=", fixed = TRUE)[[1L]]
    var_name <- parts[1L]
    lvl_name <- paste(parts[-1L], collapse = "=") # rejoin in case of "=" in level
    # Determine the level position by looking up the original factor in
    # fit$Design$values if available, else fall back to position by
    # ordering of coef-names sharing the same prefix.
    levels_vec <- .rms_factor_levels(fit, var_name)
    pos <- match(lvl_name, levels_vec, nomatch = NA_integer_)
    cd <- codings[[var_name]]
    j <- match(lvl_name, cd$suffix)
    if (!is.na(j)) {
      lvl_name <- cd$level[[j]]
      pos <- cd$pos[[j]]
    }
    out[[nm]] <- list(
      factor_term = var_name,
      factor_level = lvl_name,
      factor_level_pos = as.integer(pos)
    )
  }
  # The columns of a matrix form a block under the term, as in lm.
  columns <- .rms_matrix_columns(fit)
  for (i in which(nzchar(columns$suffix) & columns$name %in% nm_raw)) {
    out[[columns$name[i]]] <- list(
      factor_term = columns$term[i],
      factor_level = columns$suffix[i],
      factor_level_pos = columns$pos[i]
    )
  }
  # So do those of a spline or polynomial of rms (rcs(), pol(), lsp()), as
  # those of poly() and ns() do in lm. Each keeps the name rms gives it
  # ("x", "x'", "x''", "x^2").
  ex <- .rms_expanded_rows(fit)
  for (tl in intersect(names(ex), names(fit$assign))) {
    cols <- ex[[tl]]
    for (j in seq_along(cols)) {
      if (cols[[j]] %in% nm_raw) {
        out[[cols[[j]]]] <- list(
          factor_term = tl,
          factor_level = cols[[j]],
          factor_level_pos = j
        )
      }
    }
  }
  out
}


# Return the levels of a factor predictor named `var_name`, by name
# (.level_names()). rms stores the factor levels in
# fit$Design$parms$<var_name> (a character vector) for categorical
# predictors.
.rms_factor_levels <- function(fit, var_name) {
  parms <- fit$Design$parms[[var_name]]
  if (is.character(parms) && length(parms) > 0L) {
    return(.level_names(parms))
  }
  values <- fit$Design$values[[var_name]]
  if (is.character(values) || is.factor(values)) {
    # Defensive: rms always populates Design$parms for categorical
    # predictors, so the parms branch above always returns first for a
    # real factor; this Design$values fallback never fires on a genuine fit.
    return(as.character(values)) # nocov
  }
  character(0)
}


# The coding of the factors of an rms fit, by variable, with the option in
# force at the fit in the attribute "option". rms names a coefficient by a
# level ("g=1") and predicts as under `contr.treatment` whatever the coding
# (rms 8.3.0): a sum-coded factor with the levels 0, 1, 2 is fitted, its
# columns g1 and g2 taken for these levels. The fit keeps no contrasts; its
# coding is the one whose design gives its linear predictors back, or, once
# the data are gone, the one of the design a fit with `x = TRUE` holds. NULL
# when none does.
.rms_contrast_specs <- function(fit) {
  D <- fit$Design
  mf <- if (any(D$assume %in% "category")) .rms_model_frame(fit)
  lp <- as.numeric(stats::na.omit(fit$linear.predictors))
  if (!is.data.frame(mf) || length(lp) != nrow(mf)) {
    return(.rms_design_specs(fit))
  }
  off <- stats::model.offset(mf) %||% 0
  b <- stats::coef(fit)
  b <- b[seq(to = length(b), length.out = length(D$mmcolnames))]
  # A coefficient left out of the fit has no part in them.
  b[is.na(b)] <- 0
  now <- getOption("contrasts")
  for (coding in unique(c(
    "contr.treatment",
    now[[1L]],
    "contr.sum",
    "contr.helmert"
  ))) {
    old <- options(contrasts = c(coding, now[[2L]]))
    X <- tryCatch(
      stats::model.matrix(stats::terms(fit), mf),
      error = function(e) NULL,
      finally = options(old)
    )
    cols <- D$mmcolnames
    if (!all(cols %in% colnames(X))) {
      cols <- attr(cols, "alt")
    }
    if (is.null(cols) || !all(cols %in% colnames(X))) {
      next
    }
    gap <- lp - drop(X[, cols, drop = FALSE] %*% b)
    # Up to a constant: the intercepts, or the mean a cph takes off.
    same <- vapply(
      list(gap, gap - off),
      function(g) diff(range(g)) <= 1e-7 * (1 + max(abs(lp))),
      logical(1)
    )
    if (any(same)) {
      specs <- attr(X, "contrasts")
      # rms names `catg(k)` by its variable.
      names(specs) <- vapply(
        names(specs),
        function(v) all.vars(str2lang(v))[1L],
        character(1)
      )
      return(structure(specs, option = coding))
    }
  }
  .rms_design_specs(fit)
}

# The coding whose rows are those of the columns "g=1", "g=2" of `fit$x`. On
# two levels, those of `contr.sum` and `contr.helmert` are the same, of
# opposite signs: the option in force goes first.
.rms_design_specs <- function(fit) {
  D <- fit$Design
  vars <- D$name[D$assume %in% "category"]
  if (!is.matrix(fit$x) || length(vars) == 0L) {
    return(NULL)
  }
  rows <- function(m) sort(unique(apply(unname(m), 1L, paste, collapse = " ")))
  now <- getOption("contrasts")[[1L]]
  known <- c("contr.treatment", "contr.sum", "contr.helmert")
  for (coding in union(intersect(now, known), known)) {
    same <- vapply(
      vars,
      function(v) {
        lvls <- D$parms[[v]]
        cols <- match(paste0(v, "=", lvls[-1L]), colnames(fit$x))
        m <- do.call(coding, list(length(lvls)))
        !anyNA(cols) && identical(rows(fit$x[, cols, drop = FALSE]), rows(m))
      },
      NA
    )
    if (all(same)) {
      specs <- stats::setNames(rep(list(coding), length(vars)), vars)
      return(structure(specs, option = coding))
    }
  }
  NULL
}

# The codings of the factors of an rms fit (`.spicy_factor_codings()`).
.rms_codings <- function(fit) {
  specs <- .rms_contrast_specs(fit)
  xlevels <- lapply(names(specs), function(v) .rms_factor_levels(fit, v))
  names(xlevels) <- names(specs)
  .spicy_factor_codings(
    xlevels,
    specs,
    .rms_row_terms(names(stats::coef(fit)))
  )
}

# The factors of an rms fit whose coefficients are contrasts.
.rms_contrast_factors <- function(codings) {
  names(Filter(function(cd) is.na(cd$reference), codings))
}


# Synthesize reference rows for factor predictors. For each factor
# variable that appears in factor_meta, find its reference level (the
# one not represented in coefs) and add a row: FALSE for a logical `lgl`.
# None for a contrast.
.rms_reference_rows <- function(
  fit,
  factor_meta,
  lgl = character(0),
  codings = .rms_codings(fit)
) {
  factor_terms_present <- unique(unlist(lapply(
    factor_meta,
    `[[`,
    "factor_term"
  )))
  factor_terms_present <- setdiff(
    factor_terms_present[!is.na(factor_terms_present)],
    .rms_contrast_factors(codings)
  )
  if (length(factor_terms_present) == 0L) {
    return(.empty_coefs_frame())
  }

  rows <- list()
  for (var_name in factor_terms_present) {
    levels_vec <- if (var_name %in% lgl) {
      c("FALSE", "TRUE")
    } else {
      .rms_factor_levels(fit, var_name)
    }
    if (length(levels_vec) < 2L) {
      next
    }
    coefs_levels <- vapply(
      factor_meta,
      function(m) {
        if (identical(m$factor_term, var_name)) {
          m$factor_level
        } else {
          NA_character_
        }
      },
      character(1)
    )
    coefs_levels <- coefs_levels[!is.na(coefs_levels)]
    ref_levels <- setdiff(levels_vec, coefs_levels)
    if (length(ref_levels) == 0L) {
      next
    }
    ref_lvl <- ref_levels[1L]
    term_name <- .rms_row_terms(paste0(var_name, "=", ref_lvl))
    ref_pos <- match(ref_lvl, levels_vec) %||% NA_integer_
    rows[[length(rows) + 1L]] <- data.frame(
      term = term_name,
      parent_var = var_name,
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


# Build the info list for an rms fit.
.rms_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  rms_class
) {
  # DV: for cph the LHS is "Surv(time, status)"; otherwise just the
  # response variable name.
  dv <- if (rms_class == "cph") {
    tryCatch(.fit_dv(fit), error = function(e) {
      # nocov: .fit_dv() reads the formula this fallback reads.
      all.vars(stats::formula(fit))[1L] # nocov
    })
  } else {
    .fit_dv(fit)
  }
  dv_label <- if (rms_class == "cph") dv else .extract_dv_label(fit, dv)

  fam <- .rms_family_info(fit, rms_class)
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  fit_stats <- .rms_fit_stats(fit, rms_class)

  # supports flags vary by class.
  exp_ok <- rms_class %in%
    c("lrm", "cph") ||
    (rms_class == "Glm" && !identical(fam$link, "identity"))
  classical_r2_ok <- rms_class == "ols"

  supports <- list(
    # AME is undefined for Cox PH (cph): hazard-scale effects with
    # unreliable SEs; report hazard ratios (exponentiate) instead.
    ame = rms_class != "cph",
    partial_effect_size = FALSE,
    classical_r2 = classical_r2_ok,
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
    title_prefix = .rms_title_prefix(
      rms_class,
      fam,
      n_intercepts = fit$non.slopes %||% 1L
    ),
    exp_applied = FALSE,
    exp_header = NA_character_,
    # nocov: ols, lrm, Glm and cph fits all keep `stats`, so the NULL arm
    # is not reached.
    rms_stats = if (!is.null(fit$stats)) as.list(fit$stats) else NULL, # nocov
    penalty = .rms_penalty(fit),
    # Phase 7c2: for cph, expose events count alongside the subject
    # count for the survival footer block. Mirrors survival::coxph
    # info$extras$n_events.
    n_events = if (
      rms_class == "cph" &&
        !is.null(fit$stats) &&
        "Events" %in% names(fit$stats)
    ) {
      as.integer(fit$stats[["Events"]])
    } else {
      NA_integer_
    }
  )

  list(
    class = rms_class,
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(.rms_nobs(fit, rms_class)),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||%
      .rms_own_vcov_label(fit, rms_class) %||%
      (if (rms_class == "ols") {
        spicy_str("note_vcov_classical_lm")
      } else {
        spicy_str("note_vcov_classical_glm")
      }),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# TRUE for a fit passed through rms::robcov() or rms::bootcov(), whose
# variance replaces the one of the fit. robcov() keeps that one in
# fit$orig.var; bootcov() copies fit$var there, which an lrm or a Glm
# does not hold (their variance comes from the information matrix, which
# bootcov() drops), but always stores the number of resamples that
# converged in fit$B. `[[` and not `$`, which would match "B" partially.
.rms_vcov_replaced <- function(fit) {
  !is.null(fit[["orig.var"]]) || !is.null(fit[["B"]])
}

# TRUE for a fit whose vcov() is not the model's: one of those, or a cph()
# with a cluster() term, which carries the Lin-Wei sandwich of
# coxph(cluster = ) and keeps the model's variance in fit$naive.var.
.rms_has_own_vcov <- function(fit) {
  .rms_vcov_replaced(fit) || !is.null(fit[["naive.var"]])
}

# The model's variance of such a fit; NULL after bootcov() on an lrm or a
# Glm. After robcov() or bootcov() on a cph() with a cluster() term,
# fit$orig.var is the sandwich of that term.
.rms_model_vcov <- function(fit) {
  fit[["naive.var"]] %||% fit[["orig.var"]]
}


# The label of the variance a fit carries itself; NULL for a fit that kept
# the model's. robcov() and bootcov() store the cluster in fit$clusterInfo
# (NULL when each observation is its own). The sandwich is named as
# `vcov = "CR0"` names it on the same class.
.rms_own_vcov_label <- function(fit, rms_class) {
  if (!.rms_has_own_vcov(fit)) {
    return(NULL)
  }
  if (!.rms_vcov_replaced(fit)) {
    nm <- .own_cluster_name(.rms_cluster_term_expr(fit))
    return(.robust_vcov_label("CR0", nm, "Lin-Wei"))
  }
  cl <- fit$clusterInfo$name
  if (!is.null(cl)) {
    # robcov() deparses its argument: "d$id" is named "id", as the
    # `cluster` of table_regression() is.
    cl <- tryCatch(.own_cluster_name(str2lang(cl)), error = function(e) cl)
  }
  if (!is.null(fit[["B"]])) {
    reps <- spicy_fmt("note_vcov_bootstrap_reps", as.integer(fit[["B"]]))
    if (is.null(cl)) {
      return(spicy_fmt("note_vcov_bootstrap", reps))
    }
    return(spicy_fmt("note_vcov_bootstrap_cluster", reps, cl))
  }
  # robcov(method = "efron") exists for ols only and the fit does not
  # keep the method, so an ols names the sandwich without its author.
  est <- switch(rms_class, cph = "Lin-Wei", ols = "sandwich", "Huber")
  if (is.null(cl)) {
    return(spicy_fmt("note_vcov_robust_plain", est))
  }
  spicy_fmt("note_vcov_cr", est, spicy_fmt("note_vcov_cluster_named", cl))
}


# The clusters of an rms fit with a cluster() term, as written. rms takes the
# term out of the formula and the terms of the fit: only the call has it, as
# the formula or as a name for one. NULL without one, and when that name now
# holds the formula of another model, or nothing.
.rms_cluster_term_expr <- function(fit) {
  own <- stats::formula(fit)
  f <- tryCatch(
    eval(fit$call$formula, environment(own)),
    error = function(e) NULL
  )
  cl <- .cluster_term_expr(f)
  if (setequal(all.vars(f), c(all.vars(own), all.vars(cl)))) cl
}


.rms_family_info <- function(fit, rms_class) {
  switch(
    rms_class,
    ols = list(family = "gaussian", link = "identity"),
    # An ordinal lrm is named as polr names the same model, so the rules
    # keyed on the family treat the two engines alike.
    lrm = list(
      family = if (length(.lrm_cut_names(fit)) > 0L) {
        "cumulative"
      } else {
        "binomial"
      },
      link = "logit"
    ),
    cph = list(family = "cox", link = "log"),
    Glm = {
      fam <- tryCatch(stats::family(fit), error = function(e) NULL)
      if (!is.null(fam)) {
        list(family = fam$family, link = fam$link)
      } else {
        # Defensive: stats::family() always returns the stored family for a
        # genuine rms::Glm() fit, so this gaussian fallback is never reached.
        list(family = "gaussian", link = "identity") # nocov
      }
    }
  )
}


# A Glm is titled as the glm frame titles its family and link (a probit
# Glm is not a logistic regression).
.rms_title_prefix <- function(rms_class, fam, n_intercepts = 1L) {
  switch(
    rms_class,
    ols = "Linear regression",
    # An lrm with several intercepts (rms's "y>=j" cut-points) is the
    # proportional-odds model of an ordinal outcome.
    lrm = if (isTRUE(n_intercepts > 1L)) {
      .ordinal_title_prefix("logit")
    } else {
      "Logistic regression"
    },
    cph = "Cox proportional hazards regression",
    Glm = spicy_glm_title_prefix(fam$family, fam$link)
  )
}


# The intercepts of an ordinal lrm, rms's cut-points "y>=j" (the first
# fit$non.slopes coefficients); none for a binary lrm, whose single
# intercept stays a coefficient row, and for the other rms classes.
.lrm_cut_names <- function(fit) {
  # The class first: `$` errors on the S4 fits the AME path also sees.
  if (!inherits(fit, "lrm") || !isTRUE((fit$non.slopes %||% 1L) > 1L)) {
    return(character(0))
  }
  names(stats::coef(fit))[seq_len(fit$non.slopes)]
}


# The outcome levels of an lrm, in increasing order. fit$yunique exists
# from rms 6.9-0; every version names the outcome frequencies fit$freq
# by them.
.lrm_levels <- function(fit) {
  as.character(fit$yunique %||% names(fit$freq))
}

# Tjur's R^2 of a binary lrm, as its glm twin computes it: the event is
# the higher level (rms models P(Y >= y[2])), the probabilities those of
# its linear predictors plus its offset, which rms leaves out of them, the
# means weighted by its weights. The response is fit$y under `y = TRUE`,
# else the model frame's, which re-reads the data as glm's does; NA when
# the data are not there, and for an ordinal lrm.
.lrm_tjur <- function(fit) {
  lev <- .lrm_levels(fit)
  lp <- fit$linear.predictors
  if (length(lev) != 2L || is.null(lp)) {
    return(NA_real_)
  }
  has_offset <- !is.null(attr(stats::terms(fit), "offset"))
  mf <- if (is.null(fit$y) || has_offset) {
    tryCatch(stats::model.frame(fit), error = function(e) NULL)
  }
  y <- fit$y %||% if (!is.null(mf)) stats::model.response(mf)
  off <- if (has_offset && !is.null(mf)) stats::model.offset(mf)
  if (is.null(y) || length(y) != length(lp) || (has_offset && is.null(off))) {
    return(NA_real_)
  }
  w <- fit$weights %||% rep(1, length(lp))
  p <- stats::plogis(lp + (off %||% 0))
  .tjur_d(as.numeric(as.character(y) == lev[2L]), w, p)
}


# The term of the row of each rms coefficient name, in lm's spelling:
# "(Intercept)" for "Intercept", "smokeyes" for "smoke=yes" (the first
# "=" dropped), "youngTRUE" for a logical `lgl` "young" (rms keeps it
# as it is, lm names its level TRUE), and "wt:smokeyes" for the
# interaction "wt * smoke=yes" (each part so spelled, joined by ":"). A
# level spelled "" keeps rms's name, "f=": in lm's spelling it would be
# its factor's own name. The rows of a table align on these terms, and
# `labels` names them (.reg_label_keys()).
#
# `trans` maps the rms name of a transformed term to its label in the
# formula, "bili" to "log(bili)" (.rms_transformed_terms()): the row of
# log(bili) reads "log(bili)", as in lm, and so does each part of an
# interaction that names it ("log(bili):sexm"). The column of a matrix goes
# the same way, "xs[1]" to "xs".
.rms_row_terms <- function(nm, lgl = character(0), trans = character(0)) {
  nm <- .rms_normalise_names(nm)
  parts <- strsplit(nm, " * ", fixed = TRUE)
  unname(vapply(
    parts,
    function(p) {
      p <- ifelse(
        grepl("=.", p),
        sub("=", "", p, fixed = TRUE),
        ifelse(
          p %in% lgl,
          paste0(p, "TRUE"),
          ifelse(p %in% names(trans), unname(trans[p]), p)
        )
      )
      paste(p, collapse = ":")
    },
    character(1)
  ))
}


# The rows of each spline or polynomial of rms (rcs(), pol(), lsp()),
# one per column as rms names them ("x", "x'", "x''"), keyed by the term
# label ("rcs(x, 4)") and by its variable ("x"). The columns form a block
# under the term (.rms_factor_meta()), which a label given to either
# heads (.reg_variable_labels()). A list, empty when the fit has no such
# term.
.rms_expanded_rows <- function(fit) {
  D <- fit$Design
  cn <- names(stats::coef(fit))
  out <- list()
  for (tl in names(fit$assign)) {
    v <- tryCatch(all.vars(str2lang(tl)), error = function(e) NULL)
    if (
      length(v) != 1L ||
        !isTRUE(
          D$assume[match(v, D$name)] %in%
            c("rcspline", "polynomial", "lspline")
        )
    ) {
      next
    }
    out[[tl]] <- cn[fit$assign[[tl]]]
    out[[v]] <- out[[tl]]
  }
  out
}


# The terms rms names by their variable although the formula transforms
# it: rms::Design() names a term by the variable inside its call, "bili"
# for log(bili) and "age" for I(age^2), and keeps the formula's spelling
# of each column in fit$Design$mmcolnames, parallel to the coefficient
# names fit$Design$colnames. A named vector, rms name -> label, for the
# terms rms takes as they are (assume "asis") whose label is a call on
# that one variable, and for the columns of a matrix. The transformations of
# rms itself (rcs, pol, lsp, scored, catg, strat) keep rms's names, "age",
# "age'", "age''".
.rms_transformed_terms <- function(fit) {
  D <- fit$Design
  cn <- D$colnames
  mm <- D$mmcolnames
  if (is.null(cn) || length(cn) != length(mm)) {
    return(character(0))
  }
  asis <- cn %in% D$name[D$assume %in% "asis"] & cn != mm
  out <- character(0)
  for (i in which(asis)) {
    v <- tryCatch(all.vars(str2lang(mm[i])), error = function(e) NULL)
    if (identical(v, cn[i])) {
      out[[cn[i]]] <- mm[i]
    }
  }
  columns <- .rms_matrix_columns(fit)
  # The name of a column can be that of a variable of the model.
  columns <- columns[!columns$name %in% cn[duplicated(cn)], ]
  out[columns$name] <- paste0(columns$term, columns$suffix)
  out
}

# The coefficients of the matrices among the terms of an rms fit, a row each:
#   * `name`, the one rms gives it: the name of the column, or "M[1]";
#   * `term`, the matrix as the formula writes it, `M` for `matrx(M)`;
#   * `suffix`, what lm() adds to the term: the name of the column or its
#     number, nothing for the only column of a scale();
#   * `pos`, its place in the matrix.
.rms_matrix_columns <- function(fit) {
  D <- fit$Design
  # A strat() term has no coefficient, and no place in `fit$assign`.
  kept <- D$assume != "strata"
  i <- which(D$assume[kept] == "matrix")
  out <- lapply(i, function(k) {
    v <- D$name[kept][k]
    name <- names(stats::coef(fit))[fit$assign[[k]]]
    pos <- seq_along(name)
    term <- names(fit$assign)[k]
    data.frame(
      name = name,
      term = if (startsWith(term, "matrx(")) v else term,
      suffix = if (length(name) == 1L) {
        ""
      } else {
        ifelse(name == paste0(v, "[", pos, "]"), as.character(pos), name)
      },
      pos = pos
    )
  })
  do.call(rbind, out)
}


# The logical predictors of an rms fit, read off its model frame.
.rms_logical_vars <- function(fit) {
  mf <- .rms_model_frame(fit)
  if (!is.data.frame(mf)) {
    return(character(0))
  }
  names(mf)[vapply(mf, is.logical, logical(1))]
}


# The model frame of an rms fit. A cph that dropped rows keeps its
# na.action as a list of class "delete" (counts per variable), which
# survival's model.frame.coxph negates as row positions: the call fails,
# and the logical predictors of such a fit lost their header ("lg" in
# place of "lg: FALSE (ref.) / TRUE", 2026-12-17). The frame is then
# rebuilt without the na.action and cut to its complete rows, the rows
# rms kept. NULL when no frame is found.
.rms_model_frame <- function(fit) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.data.frame(mf) || !inherits(fit$na.action, "delete")) {
    return(mf)
  }
  fit$na.action <- NULL
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (!is.data.frame(mf)) {
    return(NULL) # nocov -- the same call without the na.action
  }
  mf[stats::complete.cases(mf), , drop = FALSE]
}


# The rms name of each coefs row, the key of stats::coef() and of the
# variance matrix: "smoke=yes" where the term reads "smokeyes", matched
# through .rms_row_terms(). A row no coefficient spells (a reference
# level) keeps its term.
.rms_term_keys <- function(coefs, fit) {
  raw <- names(stats::coef(fit))
  rows <- .rms_row_terms(
    raw,
    .rms_logical_vars(fit),
    .rms_transformed_terms(fit)
  )
  key <- .rms_normalise_names(raw)[match(coefs$term, rows)]
  ifelse(is.na(key), coefs$term, key)
}


# The robust variance of an rms fit (CR0, rms::robcov()), formed once for
# the coefficient rows, the AME and the cut-points; NULL under the
# model-based default.
.rms_frame_vcov <- function(fit, vcov, cluster) {
  .rms_warn_cluster_term(fit, model_vcov = .is_model_vcov(vcov))
  if (.is_model_vcov(vcov)) {
    .rms_warn_own_vcov(fit)
    return(NULL)
  }
  compute_model_vcov(fit, type = vcov, cluster = cluster)
}


# rms::robcov() leaves the prior weights out of the scores of an ols, an lrm
# and a cph, and rms::bootcov() out of the refits of every class. The scores
# of a Glm with an estimated dispersion are divided by the sum of their
# squares over that of the weights, not by the dispersion of its variance
# (rms 8.3.0). On a cph() with a cluster() term, robcov() builds its
# sandwich on the one of that term. The variance such a fit carries is
# shown as it is, with a warning.
.rms_warn_own_vcov <- function(fit) {
  if (!.rms_vcov_replaced(fit)) {
    return(invisible(NULL))
  }
  glm <- inherits(fit, "Glm")
  boot <- !is.null(fit[["B"]])
  weighted <- any((if (glm) fit$prior.weights else fit$weights) != 1)
  known <- glm &&
    grepl("^(poisson|binomial|Negative Binomial)", fit$family$family)
  what <- if (weighted && (boot || !glm)) {
    "leaves the weights out"
  } else if (glm && !boot && !known) {
    "takes two different values for its dispersion"
  } else if (!boot && !is.null(fit[["naive.var"]])) {
    "starts from the robust variance of its `cluster()` term"
  } else {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "The variance `rms::%s()` gave this `%s` fit %s.",
        if (boot) "bootcov" else "robcov",
        class(fit)[1L],
        what
      ),
      "i" = "The standard errors shown are the ones the fit carries.",
      "i" = if (boot) {
        paste0(
          "To count the weights, give the fit as it was before `bootcov()`, ",
          "with `vcov = \"CR0\"` and `cluster`."
        )
      } else if (glm) {
        "`vcov = \"CR0\"` with `cluster` gives the variance of the same `glm()`."
      } else if (!weighted) {
        "`vcov = \"CR0\"` with `cluster` starts from the variance of the model."
      } else {
        "`vcov = \"CR0\"` with `cluster` counts the weights."
      }
    ),
    class = "spicy_caveat"
  )
}

# TRUE for a Glm() given an `offset` argument, which it evaluates and leaves
# out of the fit (rms 8.3.0): the offset it kept is that of its formula.
.rms_offset_left_out <- function(fit) {
  if (!inherits(fit, "Glm") || is.null(fit$call$offset)) {
    return(FALSE)
  }
  kept <- stats::model.offset(fit$model) %||% 0
  isTRUE(all.equal(as.numeric(fit$offset), as.numeric(kept)))
}


# rms reads the clusters of a cph() in a term named `cluster` (rms 8.3.0).
# Written with the prefix of a package, `rms::cluster(g)`, the term is a
# covariate of any rms fit. An ols and an lrm leave `cluster(g)` out, and
# group nothing by it: said when no `cluster` is given with `vcov`.
.rms_warn_cluster_term <- function(fit, model_vcov) {
  fn <- class(fit)[1L]
  covariate <- grep(
    "^(rms|survival)::cluster\\(",
    attr(stats::terms(fit), "term.labels"),
    value = TRUE
  )
  said <- if (length(covariate) > 0L) {
    sprintf(
      "`%s()` took `%s` for a covariate: the variance is not grouped by it.",
      fn,
      covariate[1L]
    )
  } else if (model_vcov && fn != "cph" && !.rms_vcov_replaced(fit)) {
    cl <- .rms_cluster_term_expr(fit)
    if (!is.null(cl)) {
      sprintf(
        "`%s()` left `cluster(%s)` out of the fit: the variance is not grouped by it.",
        fn,
        deparse1(cl)
      )
    }
  }
  if (is.null(said)) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      said,
      "i" = if (fn == "cph") {
        "Load rms, write `cluster()` without its prefix, and refit."
      } else {
        paste0(
          "Refit without the term, with `x = TRUE, y = TRUE`, and give ",
          "`vcov = \"CR0\"` with `cluster`."
        )
      }
    ),
    class = "spicy_caveat"
  )
}


# TRUE for a cph() whose only strata are written with the prefix of the
# package, `rms::strat(g)`: cph() finds the term by the name `strat` (rms
# 8.3.0). The design of the fit declares strata, which the likelihood
# leaves out, with the log-likelihood and coefficients of the model without
# the term.
.cph_strat_left_out <- function(fit) {
  "strata" %in% fit$Design$assume && is.null(fit[["strata"]])
}

.CPH_STRAT_HINT <- "Load rms, write `strat()` without its prefix, and refit."


# That matrix under rms's own names ("Intercept", where the coefs table
# reads "(Intercept)"): avg_slopes() refuses a vcov whose names are not
# those of stats::coef(fit).
.rms_ame_vcov <- function(vc, fit) {
  if (is.null(vc)) {
    return(NULL)
  }
  b <- stats::coef(fit)
  dimnames(vc) <- rep(list(names(b)[!is.na(b)]), 2L)
  vc
}


# A Glm as the stats::glm it also is, for what rms does not serve as glm
# does: marginaleffects has no Glm method, and rms's logLik() is
# -deviance / 2, the log-likelihood of a 0/1 outcome only.
#
# rms keeps the knots of rcs() in `fit$Design$parms`, not in the terms,
# which carry no predvars: predict.glm() on new data placed the knots
# again on those data, and the AME of an rcs() term was taken on another
# basis than the fit's. The twin's terms get the predvars stats would
# have written, each rcs() call given its fitted knots.
.rms_as_glm <- function(fit) {
  # glm() keeps the coding of its factors, Glm() does not.
  specs <- .rms_contrast_specs(fit)
  if (length(specs) > 0L) {
    fit$contrasts <- specs
  }
  class(fit) <- setdiff(class(fit), c("Glm", "rms"))
  tt <- fit$terms
  parms <- fit$Design$parms
  if (!is.null(tt) && is.null(attr(tt, "predvars")) && length(parms)) {
    vars <- attr(tt, "variables")
    for (i in seq_along(vars)[-1L]) {
      vars[[i]] <- .rms_knots_call(vars[[i]], parms)
    }
    attr(tt, "predvars") <- vars
    fit$terms <- tt
  }
  fit
}


# An rcs() call of an rms formula given the knots of the fit, `parms` its
# `Design$parms`; any other call as it is.
.rms_knots_call <- function(v, parms) {
  fun <- if (is.call(v)) paste(deparse(v[[1L]]), collapse = "")
  if (!isTRUE(fun %in% c("rcs", "rms::rcs")) || length(v) < 2L) {
    return(v)
  }
  knots <- parms[[paste(deparse(v[[2L]]), collapse = "")]]
  if (is.numeric(knots) && length(knots) >= 3L) {
    v <- as.call(list(quote(rms::rcs), v[[2L]], knots))
  }
  v
}


# The cut-points of an ordinal lrm, in the convention of the Thresholds
# block of polr, clm, clmm, svyolr and glmmTMB's ordinal family. With
# y[1] < ... < y[k] the outcome levels (.lrm_levels()), rms models the
# upper tail and the others the lower one:
#   lrm:  logit P(Y >= y[j+1]) = alpha_j + x'beta   intercept "y>=y[j+1]"
#   polr: logit P(Y <= y[j])   = zeta_j - x'eta     threshold "y[j]|y[j+1]"
# P(Y <= y[j]) = 1 - P(Y >= y[j+1]) and logit(1 - p) = -logit(p), so the
# slopes agree (beta = eta) and zeta_j = -alpha_j. The block shows zeta_j
# under the polr name, so it reads the same whatever the engine: the
# increasing cut-points of the latent scale that the note glosses (rms's
# intercepts are those cut-points negated), and an lrm set beside a polr
# fit of the same data fills the same Thresholds rows. The sign flip
# keeps the SE and the p-value and reverses the statistic. Under a
# robust `vcov` the SE come from the sandwich of the slope rows, passed
# as `vc`. NULL for a fit without cut-points (a binary lrm).
.lrm_thresholds <- function(fit, vc = NULL) {
  cuts <- .lrm_cut_names(fit)
  if (length(cuts) == 0L) {
    return(NULL)
  }
  V <- as.matrix(vc %||% stats::vcov(fit))
  lev <- .lrm_levels(fit)
  j <- seq_along(cuts)
  .threshold_frame(
    term = paste0(lev[j], "|", lev[j + 1L]),
    estimate = -unname(stats::coef(fit)[cuts]),
    std_error = unname(sqrt(diag(V)[cuts])),
    df = Inf,
    test = "z"
  )
}


# The AME of an ordinal lrm on the probability of each outcome category,
# the scale of polr's. marginaleffects predicts an lrm on rms's "fitted"
# scale, the upper tails t[j] = P(Y >= y[j+1]) (groups "y>=Fair", ...),
# and has no type for the category probabilities. Those are differences
# of tails, P(Y = y[j]) = t[j-1] - t[j] with t[0] = 1 and t[k] = 0, and
# an AME is linear in the predictions: the category AME are the same
# differences of the tail AME (L), and their SE the delta method on the
# Jacobian of avg_slopes() (J) and the variance of the coefficients (V),
# sqrt(diag(L J V J' L')). A tail without a derivative (.ame_along_axes())
# leaves its two categories without SE. NULL when the table is not on the tail
# scale.
.lrm_category_ame <- function(ame_table, fit, vc, ci_level) {
  cuts <- .lrm_cut_names(fit)
  grp <- as.character(ame_table$group %||% rep(NA, nrow(ame_table)))
  if (!all(grp %in% cuts)) {
    return(NULL)
  }
  lev <- .lrm_levels(fit)
  k <- length(lev)
  # One block per predictor contrast; D maps its k - 1 tails to the k
  # categories.
  block <- paste(ame_table$term, ame_table$contrast, sep = "\r")
  first <- match(unique(block), block)
  D <- rbind(0, diag(k - 1L)) - rbind(diag(k - 1L), 0)
  L <- matrix(0, length(first) * k, nrow(ame_table))
  for (b in seq_along(first)) {
    rows <- which(block == block[first[b]])
    tails <- rows[match(cuts, grp[rows])]
    if (anyNA(tails)) {
      return(NULL)
    }
    L[(b - 1L) * k + seq_len(k), tails] <- D
  }
  J <- .ame_jacobian(ame_table)
  V <- as.matrix(vc %||% stats::vcov(fit))
  V <- V[colnames(J), colnames(J), drop = FALSE]
  none <- is.na(rowSums(J))
  J[none, ] <- 0
  LJ <- L %*% J
  est <- drop(L %*% ame_table$estimate)
  se <- sqrt(rowSums((LJ %*% V) * LJ))
  se[rowSums(L[, none, drop = FALSE] != 0) > 0] <- NA
  crit <- stats::qnorm(1 - (1 - ci_level) / 2)
  data.frame(
    term = rep(ame_table$term[first], each = k),
    contrast = rep(ame_table$contrast[first], each = k),
    group = rep(lev, times = length(first)),
    estimate = est,
    std.error = se,
    statistic = est / se,
    p.value = 2 * stats::pnorm(-abs(est / se)),
    conf.low = est - crit * se,
    conf.high = est + crit * se,
    stringsAsFactors = FALSE
  )
}


# The penalty of an ols or lrm fitted with `penalty =`, as rms stores it
# and print() shows it under "Penalty factors": one factor per kind of
# term, c(simple, nonlinear, interaction, nonlinear.interaction). rms
# keeps a penalty matrix only for a penalty above zero. NULL for a fit by
# maximum likelihood (or least squares).
.rms_penalty <- function(fit) {
  pen <- unlist(fit[["penalty"]])
  if (is.null(fit$penalty.matrix) || !is.numeric(pen) || !any(pen > 0)) {
    return(NULL)
  }
  pen
}


# logLik() of an lrm, NULL when it fails. For a penalized fit rms
# returns the penalized log-likelihood (fit$deviance ends with it), with
# the effective d.f. plus the intercepts as its "df": the AIC then
# adds the penalty term to the deviance, although the effective d.f.
# already count the shrinkage. Harrell (RMS, 2nd ed., eq. 9.65)
# and pentrace() judge a penalized fit on the likelihood-ratio chi-square
# "ignoring the penalty function", fit$stats["Model L.R."]: the value
# becomes the log-likelihood without the penalty term at the penalized
# estimates, -(null deviance - Model L.R.) / 2, and the df and nobs are
# kept (dev/decisions/2026-11-19-rms-penalized-fit-statistics.md).
.lrm_loglik <- function(fit, dev_null) {
  ll <- tryCatch(stats::logLik(fit), error = function(e) NULL)
  lr <- unname(fit$stats["Model L.R."])
  if (is.null(ll) || is.null(.rms_penalty(fit)) || !isTRUE(is.finite(lr))) {
    return(ll)
  }
  out <- -(dev_null - lr) / 2
  attributes(out) <- attributes(ll)
  out
}


# nobs for rms fits. fit$stats carries the sample count under "Obs"
# (lrm / cph) or "n" (ols). A Glm keeps neither: its rows are counted
# as nobs() counts those of a glm, without the rows of prior weight 0.
.rms_nobs <- function(fit, rms_class) {
  st <- fit$stats
  if (!is.null(st)) {
    if ("Obs" %in% names(st)) {
      return(as.integer(st[["Obs"]]))
    }
    if ("n" %in% names(st)) return(as.integer(st[["n"]]))
  }
  if (!is.null(fit$residuals)) {
    pos <- .positive_weight_rows(fit$prior.weights)
    return(if (is.null(pos)) length(fit$residuals) else sum(pos))
  }
  NA_integer_ # nocov
}


# Fit-stats from fit$stats (the rms summary slot). Class-dependent.
.rms_fit_stats <- function(fit, rms_class) {
  st <- fit$stats %||% numeric(0)
  if (rms_class == "ols") {
    list(
      r_squared = as.numeric(st["R2"] %||% NA_real_),
      adj_r_squared = NA_real_,
      pseudo_r2 = NULL,
      aic = tryCatch(stats::AIC(fit), error = function(e) NA_real_),
      bic = tryCatch(stats::BIC(fit), error = function(e) NA_real_),
      log_lik = tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
        NA_real_
      }),
      # The residual sum of squares of lm: rms serves no deviance() for
      # ols, and the fit is the lm its class also names.
      deviance = tryCatch(
        stats::deviance(structure(fit, class = "lm")),
        error = function(e) NA_real_
      ),
      sigma = as.numeric(st["Sigma"] %||% NA_real_),
      nobs = as.integer(st["n"] %||% NA_integer_)
    )
  } else if (rms_class == "lrm") {
    # The tokens of glm and polr: rms's R2 is Nagelkerke's, and
    # fit$deviance ends with -2 log L of the null model (the intercepts,
    # and the offset when there is one) and of the fitted model, which
    # give McFadden's R2 and the residual deviance of glm and polr.
    dev <- c(NA_real_, NA_real_, fit$deviance)
    dev_null <- dev[[length(dev) - 1L]]
    ll <- .lrm_loglik(fit, dev_null)
    dev_fit <- if (is.null(ll)) {
      # Defensive: logLik() of rms reads fit$stats and fit$deviance,
      # which every lrm fit carries.
      dev[[length(dev)]] # nocov
    } else {
      -2 * as.numeric(ll)
    }
    # rms's R2 takes n as the sum of the weights, as polr and the glm
    # twin do (`compute_pseudo_r2_glm()`), so a weighted lrm gives the
    # values of its expanded data.
    nagelkerke <- as.numeric(st["R2"] %||% NA_real_)
    list(
      r_squared = NA_real_,
      adj_r_squared = NA_real_,
      pseudo_r2 = list(
        nagelkerke = nagelkerke,
        c_index = as.numeric(st["C"] %||% NA_real_),
        brier = as.numeric(st["Brier"] %||% NA_real_)
      ),
      pseudo_r2_mcfadden = 1 - dev_fit / dev_null,
      pseudo_r2_nagelkerke = nagelkerke,
      pseudo_r2_tjur = .lrm_tjur(fit),
      aic = if (is.null(ll)) NA_real_ else stats::AIC(ll),
      bic = if (is.null(ll)) NA_real_ else stats::BIC(ll),
      log_lik = if (is.null(ll)) NA_real_ else as.numeric(ll),
      deviance = dev_fit,
      sigma = NA_real_,
      nobs = as.integer(st["Obs"] %||% NA_integer_)
    )
  } else if (rms_class == "cph") {
    # BIC penalizes by the number of events, as survival does for coxph
    # (nobs.coxph()); rms's logLik() carries the number of subjects.
    ll <- tryCatch(stats::logLik(fit), error = function(e) NULL)
    if (!is.null(ll)) {
      attr(ll, "nobs") <- as.numeric(st["Events"] %||% NA_real_)
    }
    list(
      r_squared = NA_real_,
      adj_r_squared = NA_real_,
      pseudo_r2 = list(
        nagelkerke = as.numeric(st["R2"] %||% NA_real_),
        dxy = as.numeric(st["Dxy"] %||% NA_real_)
      ),
      aic = tryCatch(stats::AIC(fit), error = function(e) NA_real_),
      bic = if (is.null(ll)) NA_real_ else stats::BIC(ll),
      log_lik = if (is.null(ll)) NA_real_ else as.numeric(ll),
      deviance = NA_real_,
      sigma = NA_real_,
      nobs = as.integer(st["Obs"] %||% NA_integer_),
      # Cox convention: n AND number of events as fit-stat rows, as for
      # coxph. No concordance, in the rows or the footer: on a stratified
      # cph, survival::concordance() and (Dxy + 1) / 2 both differ from
      # the C of the coxph twin (the cph cell of .REG_FIT_STATS).
      n_events = as.integer(st["Events"] %||% NA_integer_)
    )
  } else {
    # Glm: the pseudo-R2, AIC, BIC and log-likelihood of its glm twin,
    # computed on the glm it also is (rms's logLik() is -deviance / 2).
    # n and the BIC leave out the rows of prior weight 0, as for a glm.
    fit_glm <- .rms_as_glm(fit)
    pr2 <- compute_pseudo_r2_glm(fit_glm)
    n_fit <- .rms_nobs(fit, rms_class)
    has_zero <- !is.null(.positive_weight_rows(fit$prior.weights))
    list(
      r_squared = NA_real_,
      adj_r_squared = NA_real_,
      pseudo_r2 = NULL,
      pseudo_r2_mcfadden = pr2$mcfadden,
      pseudo_r2_nagelkerke = pr2$nagelkerke,
      pseudo_r2_tjur = pr2$tjur,
      r2_deviance = pr2$r2_deviance,
      aic = tryCatch(stats::AIC(fit_glm), error = function(e) NA_real_),
      bic = tryCatch(
        .bic_on_n(fit_glm, if (has_zero) n_fit),
        error = function(e) NA_real_
      ),
      log_lik = tryCatch(
        as.numeric(stats::logLik(fit_glm)),
        error = function(e) {
          NA_real_
        }
      ),
      deviance = tryCatch(
        suppressWarnings(stats::deviance(fit)),
        error = function(e) NA_real_
      ),
      sigma = NA_real_,
      nobs = as.integer(n_fit)
    )
  }
}
