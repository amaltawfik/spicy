# ---------------------------------------------------------------------------
# as_regression_frame() method for mclogit::mblogit() fits without random
# effects (decision of 2026-12-18, point 9;
# dev/decisions/2026-12-18-mblogit-mlogit-pondere.md).
#
# Without random effects mblogit() fits the baseline-category multinomial
# logit of nnet::multinom() by IWLS: same estimates, standard errors,
# log-likelihood and AIC (checked on carData::Womenlf and MASS::housing,
# tests/testthat/test-mblogit.R). Its table is the multinom table: one
# block of rows per non-reference category in the frame, categories in
# columns on display, the same tokens and notes. What differs is where
# the object keeps things:
#
#   * fit$coefmat is the matrix of coef(multinom) (rows = non-reference
#     categories, columns = terms); coef() and vcov() are flat, named
#     "<category>~<term>" and ordered term-major.
#   * the categories are the rows of fit$D (the response levels, or the
#     columns of a matrix of counts), the reference the one row of zeros:
#     after mclogit::rebase() it is no longer the first level. Their names
#     are in every field above (.mblogit_named()).
#   * the class inherits "lm": the shared factor helpers read the names of
#     coef(), which carry the category, so they are given a stand-in whose
#     coefficients are named by term (.mblogit_term_shim()).
#   * AIC(), BIC() and deviance() of a fit to a matrix of counts are taken
#     on the deviance against the saturated model, not on -2 logLik; the
#     table takes them on the log-likelihood, as for multinom.
#
# The random-effect classes (mmblogit) and mclogit() are refused by name
# before the frame (.inherited_subclass_reason()). A fit with an estimated
# dispersion is refused here.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `mblogit` fits (mclogit::mblogit()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.mblogit <- function(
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
  # An mmblogit fit (random effects) dispatches here: refused by name.
  .refuse_inherited_subclass(fit)
  .spicy_require("mclogit", "An mblogit fit")
  .mblogit_refuse_unsupported(fit)
  fit <- .mblogit_named(fit)
  .mblogit_warn_offset(fit)
  coefs <- .mblogit_coefs(fit, ci_level = ci_level)
  # HC0, CR0 and CR1 from the scores (.mblogit_estfun()), under the names
  # of coef(); the AME take the same matrix.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    term_keys = sub(": ", "~", coefs$term, fixed = TRUE)
  )
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    .mblogit_for_ame(fit),
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  info <- .mblogit_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(vcov, cluster_name %||% NA_character_)
  }
  frame <- new_regression_frame(coefs, info, fit)
  # mblogit() warns "algorithm did not converge" and keeps fit$converged,
  # FALSE when its IWLS reaches `maxit`. The note and the warning of the
  # other classes (regression_convergence.R), disclosed here.
  if (isFALSE(fit$converged)) {
    problems <- list(.conv_problem("iterations"))
    frame$info$extras$convergence_note <- .convergence_note(problems)
    .warn_nonconvergence(
      problems,
      frame$info$dv,
      remedy = "Raise `maxit` in `control = mclogit.control()`."
    )
  }
  frame
}


# ---- Internal helpers -----------------------------------------------------

# A fit with an estimated dispersion (`dispersion =`, any value but FALSE)
# is a quasi-likelihood fit: its standard errors are scaled by phi, and its
# log-likelihood, AIC and pseudo-R-squared are not those of a likelihood.
# No other implementation gives the same table to check it against.
.mblogit_refuse_unsupported <- function(fit, call = rlang::caller_env()) {
  phi <- fit$phi %||% 1
  if (isTRUE(is.finite(phi) && abs(phi - 1) > 0)) {
    spicy_abort(
      c(
        "An `mblogit` fit with an estimated dispersion is not supported.",
        "x" = sprintf(
          paste0(
            "Its dispersion is %s: the variance of the estimates is scaled ",
            "by it, and the log-likelihood, the AIC and the pseudo-R-squared ",
            "are not those of a likelihood."
          ),
          format(signif(phi, 4L))
        ),
        "i" = "Refit without `dispersion` to get the table of the model."
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

# mblogit() counts its `offset` argument, and leaves the offset() terms of its
# formula out of the fit without a word (mclogit 0.9.15).
.mblogit_warn_offset <- function(fit) {
  if (length(attr(fit$terms, "offset")) > 0L) {
    spicy_warn(
      c(
        "`mblogit()` left the `offset()` of its formula out of the fit.",
        "i" = paste0(
          "Give it as the `offset` argument, a matrix with one column per ",
          "category but the reference, and refit."
        )
      ),
      class = "spicy_caveat"
    )
  }
}

# The fit its AME is taken on, with the offset it was fitted with. On new data
# its predict() counts the offset() terms too, and reads the `offset` argument
# in the call again: a matrix has no row for those marginaleffects adds to the
# data, one per level of a factor. Its columns are put in the data instead.
.mblogit_for_ame <- function(fit) {
  fit <- .map_terms(fit, function(tt) {
    attr(tt, "offset") <- NULL
    tt
  })
  off <- fit$offset
  # set_modeldata() came with marginaleffects 1.0.0.
  if (is.null(off) || utils::packageVersion("marginaleffects") < "1.0.0") {
    return(fit)
  }
  data <- .ame_model_data(fit)
  at <- match(rownames(data), rownames(fit$model))
  # The data are not found, or the offset is kept by group of identical rows.
  if (
    is.null(data) ||
      isTRUE(attr(data, "spicy_from_frame")) ||
      anyNA(at) ||
      nrow(off) != nrow(fit$model)
  ) {
    return(fit)
  }
  columns <- paste0(".spicy_offset", seq_len(ncol(off)))
  data[columns] <- as.data.frame(off[at, , drop = FALSE])
  fit$call$offset <- as.call(lapply(c("cbind", columns), as.name))
  marginaleffects::set_modeldata(fit, data)
}

# The categories of the response, in their order, and the reference: the
# rows of fit$D, whose one row of zeros is the reference category.
.mblogit_categories <- function(fit) {
  lev <- .category_names(rownames(fit$D))
  list(levels = lev, reference = lev[rowSums(abs(fit$D)) == 0])
}

# The fit under the names of these categories, in the fields that hold them.
.mblogit_named <- function(fit) {
  lev <- .mblogit_categories(fit)$levels
  other <- lev[max.col(t(fit$D), "first")]
  dimnames(fit$D) <- list(lev, other)
  rownames(fit$coefmat) <- other
  own <- outer(other, colnames(fit$coefmat), paste, sep = "~")
  names(fit$coefficients) <- own
  dimnames(fit$information.matrix) <- list(own, own)
  fit
}

# A stand-in for the factor helpers of the lm path (detect_factor_terms(),
# detect_factor_term_meta()): the terms, levels, contrasts and model frame
# of the fit, with coefficients named by term (the columns of coefmat).
.mblogit_term_shim <- function(fit) {
  cm <- fit$coefmat
  structure(
    list(
      coefficients = stats::setNames(cm[1L, ], colnames(cm)),
      terms = fit$terms,
      xlevels = fit$xlevels,
      contrasts = fit$contrasts,
      model = fit$model,
      call = fit$call
    ),
    class = "lm"
  )
}

# The coefs of an mblogit fit: the rows of .multinom_coefs(), one block per
# non-reference category, with its reference rows. Standard errors from
# .fit_vcov(), keyed "<category>~<term>".
.mblogit_coefs <- function(fit, ci_level) {
  cm <- fit$coefmat
  se_all <- sqrt(diag(.fit_vcov(fit)))
  shim <- .mblogit_term_shim(fit)
  factor_meta <- detect_factor_term_meta(shim)
  pred_names <- colnames(cm)
  meta <- function(field, empty) {
    vapply(
      pred_names,
      function(n) factor_meta[[n]][[field]] %||% empty,
      empty,
      USE.NAMES = FALSE
    )
  }
  ft_vec <- meta("factor_term", NA_character_)
  lvl_vec <- meta("factor_level", NA_character_)
  pos_vec <- meta("factor_level_pos", NA_integer_)
  parent_var_vec <- ifelse(is.na(ft_vec), pred_names, ft_vec)
  label_vec <- ifelse(is.na(lvl_vec), pred_names, lvl_vec)
  z_crit <- stats::qnorm(0.5 + ci_level / 2)

  blocks <- lapply(rownames(cm), function(out) {
    est <- unname(cm[out, ])
    se <- unname(se_all[paste0(out, "~", pred_names)])
    stat <- est / se
    block <- data.frame(
      term = paste0(out, ": ", pred_names),
      parent_var = parent_var_vec,
      label = paste0(out, ": ", label_vec),
      factor_level_pos = as.integer(pos_vec),
      is_ref = FALSE,
      estimate_type = "B",
      estimate = est,
      std_error = se,
      df = Inf,
      statistic = stat,
      p_value = 2 * stats::pnorm(-abs(stat)),
      ci_lower = est - z_crit * se,
      ci_upper = est + z_crit * se,
      test_type = "z",
      outcome_level = out,
      is_intercept = pred_names == "(Intercept)",
      stringsAsFactors = FALSE
    )
    rbind(block, .multinom_reference_rows(shim, outcome = out))
  })
  out <- do.call(rbind, blocks)
  rownames(out) <- NULL
  out
}

# The multinomial counts of the fit, one row per row of its data and one
# column per category, in the order of the rows of fit$D: the indicator of the
# category for a factor response, the counts of a matrix response, times the
# prior weights.
.mblogit_counts <- function(fit) {
  y <- stats::model.response(fit$model)
  w <- stats::model.weights(fit$model)
  Y <- if (is.matrix(y)) {
    unname(y)
  } else {
    y <- as.factor(y)
    lev <- .mblogit_categories(fit)$levels
    outer(.category_names(levels(y))[y], lev, "==") * 1
  }
  if (!is.null(w)) {
    Y <- Y * w
  }
  Y
}

# The scores of the fit, one row per row of its data, under the names of
# coef(): (y_ij - n_i p_ij) x_i, y the weighted counts and n_i their sum.
# fit$D gives the linear predictor of each category, whatever the reference.
.mblogit_estfun <- function(fit) {
  X <- stats::model.matrix(fit$terms, fit$model, fit$contrasts)
  Y <- .mblogit_counts(fit)
  eta <- X %*% t(fit$D %*% fit$coefmat)
  if (!is.null(fit$offset)) {
    if (nrow(fit$offset) != nrow(eta)) {
      stop("the offset has one row per group of identical rows")
    }
    eta <- eta + fit$offset
  }
  P <- exp(eta - apply(eta, 1L, max))
  res <- (Y - rowSums(Y) * P / rowSums(P)) %*% fit$D
  ef <- do.call(cbind, lapply(seq_len(ncol(X)), function(k) res * X[, k]))
  colnames(ef) <- names(fit$coefficients)
  ef
}

# The log-likelihood of the intercepts alone. They reproduce the marginal
# frequencies of the categories. With an offset, which the null model keeps as
# that of a multinom does, they are refitted (.multinom_null_loglik_refit()).
.mblogit_null_loglik <- function(Y, off) {
  if (is.null(off)) {
    tot <- colSums(Y)
    tot <- tot[tot > 0]
    return(sum(tot * log(tot / sum(tot))))
  }
  n <- rowSums(Y)
  if (nrow(off) != length(n)) {
    return(NA_real_)
  }
  on <- n > 0
  p <- Y[on, , drop = FALSE] / n[on]
  .multinom_null_loglik_refit(p, n[on], off[on, , drop = FALSE], FALSE)
}

# The info list of an mblogit fit: that of .multinom_info(), from the
# fields of an mblogit object.
.mblogit_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  cats <- .mblogit_categories(fit)
  Y <- .mblogit_counts(fit)
  # n: the rows of the data with a positive weight, as for multinom (a row
  # of a matrix response is one observation). The likelihood counts every
  # unit: the sum of the weights, or of the counts.
  n_obs <- as.integer(sum(rowSums(Y) > 0))
  n_units <- sum(Y)
  ll <- stats::logLik(fit)
  ll_val <- as.numeric(ll)
  k <- attr(ll, "df")
  ll_null <- .mblogit_null_loglik(Y, fit$offset)
  pr2 <- .lr_pseudo_r2(ll_val, ll_null, n_units)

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
    aic = -2 * ll_val + 2 * k,
    bic = -2 * ll_val + log(n_units) * k,
    log_lik = ll_val,
    deviance = -2 * ll_val,
    sigma = NA_real_,
    nobs = n_obs
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = "Multinomial logistic regression",
    exp_applied = FALSE,
    exp_header = NA_character_,
    response_levels = cats$levels,
    reference_outcome = cats$reference
  )

  list(
    class = "mblogit",
    family = list(family = "multinomial", link = "logit"),
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = n_obs,
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = list(
      ame = TRUE,
      partial_effect_size = FALSE,
      classical_r2 = FALSE,
      nested_lrt = TRUE,
      exponentiate = TRUE,
      standardise_refit = FALSE
    ),
    extras = extras
  )
}
