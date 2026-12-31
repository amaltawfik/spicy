# ---------------------------------------------------------------------------
# Phase 5b: as_regression_frame() method for nnet::multinom.
#
# Multinomial logit fits (nnet::multinom) have fundamentally different
# coefficient organization from every other class spicy supports:
#
#   * stats::coef(fit) returns a MATRIX with one row per non-reference
#     outcome level and one column per predictor (incl. Intercept).
#   * The variance is a flat matrix using "<outcome>:<term>" row /
#     column names that index every parameter in the model. It is that
#     of .multinom_vcov(), not of vcov() or summary(), which depend on
#     the units of the predictors (R/vcov_fit.R).
#   * nnet does NOT compute p-values; we derive Wald-z asymptotic
#     inference from est / se.
#   * nobs(multinom) is NOT defined; total observations live at
#     summary(fit)$n.
#   * fit$lev holds ALL response levels including the reference;
#     fit$lev[1L] is the reference outcome. A fit on a matrix (counts,
#     or the candidate classes of `censored = TRUE`) has no `lev`: its
#     categories are the columns, named on fit$lab (.multinom_levels()).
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
  .refuse_multinom_design(fit, vcov)
  # coef() and the variance take the names of the categories there.
  if (!is.null(fit[["lab"]])) {
    fit$lab <- .multinom_levels(fit)
  }

  coefs <- .multinom_coefs(fit, ci_level = ci_level)
  # HC0 -> the scores (.score_rows()); CR0, CR1 -> the cluster sandwich
  # (Wald z), from sandwich 3.1-2's estfun.multinom(); a no-op for the
  # default.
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
  coef_mat <- stats::coef(fit)

  # Normalize to matrix form (n_outcomes-1) x (n_predictors).
  if (!is.matrix(coef_mat)) {
    # Binary multinom: coef returns a flat named numeric vector. Promote
    # to a 1-row matrix.
    coef_mat <- t(coef_mat)
  }
  rownames(coef_mat) <- .multinom_levels(fit)[-1L]
  # The variance follows the coefficients of each outcome in turn.
  se_full <- matrix(
    sqrt(diag(.fit_vcov(fit))),
    nrow = nrow(coef_mat),
    byrow = TRUE,
    dimnames = dimnames(coef_mat)
  )
  coef_mat[, !.multinom_estimated(fit)] <- NA_real_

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


# Which columns of its design a multinom could estimate. nnet drops none: the
# coefficient of a column that is 0 on every row of positive weight, a level no
# row holds or an empty cell of an interaction, stays at the 0 it starts from,
# with a variance of 0. A fit that keeps its Hessian needs no data: it is 0
# there, and also where every probability is 0 or 1, beside a coefficient that
# moved.
.multinom_estimated <- function(fit) {
  H <- fit[["Hessian"]]
  if (is.null(H)) {
    X <- stats::model.matrix(fit)
    return(colSums(X[as.vector(fit$weights) > 0, , drop = FALSE] != 0) > 0)
  }
  touched <- diag(H) > 0 | .multinom_coef_vector(fit) != 0
  rowSums(matrix(touched, length(fit$vcoefnames))) > 0
}


# A fit whose rank and count of parameters are those of its rows of positive
# prior weight: nnet takes them from every row. Another model as it is.
.multinom_on_held_rows <- function(fit) {
  pos <- if (inherits(fit, "multinom")) .positive_weight_rows(fit$weights)
  if (is.null(pos)) {
    return(fit)
  }
  rank <- qr(stats::model.matrix(fit)[pos, , drop = FALSE])$rank
  fit$edf <- fit$edf * rank / fit$rank
  fit$rank <- rank
  fit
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

  # A row of prior weight 0 is not an observation.
  n_obs <- as.integer(.spicy_nobs(fit))
  fit <- .multinom_on_held_rows(fit)

  # Pseudo-R^2 against the intercept-only baseline-category logit
  # (.multinom_null_loglik()). nnet::multinom has no nobs() method, so n
  # comes from the fitted-values row count.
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

  response_levels <- .multinom_levels(fit)
  ref_outcome <- if (length(response_levels) > 0L) {
    response_levels[1L]
  } else {
    NA_character_ # nocov -- nnet names the categories of every fit
  }

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    rank_kept = fit$rank < sum(.multinom_estimated(fit)),
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = "Multinomial logistic regression",
    exp_applied = FALSE,
    exp_header = NA_character_,
    response_levels = response_levels,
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


# The response categories of a multinom fit, the reference first. A fit on
# a factor keeps them on `lev`. A fit on a matrix (counts, or the candidate
# classes of `censored = TRUE`) has no `lev`: its categories are the
# columns of the matrix, kept on `lab` by their names, by their rank when
# the matrix has none, and the first column is the reference.
.multinom_levels <- function(fit) {
  .category_names(fit[["lev"]] %||% fit[["lab"]])
}

# The predictions of a multinom or mblogit fit, one group of rows per category,
# under the names of its table. marginaleffects (1.0.0) names them after
# predict(), which gives no name to the columns of a matrix of counts that has
# none: it then averages the slopes over the categories, and they sum to 0. Of
# two categories, predict() of nnet is the vector of the second one, which
# marginaleffects names after the outcome in the data: "yes" when the levels
# are "yes" and "no", as in `relevel(f, "yes")`, and `z > 0` has one category
# per row. A category that is no level of that outcome loses its name.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_multinom <- function(model, newdata, ...) {
  lev <- .outcome_levels(model)
  type <- if (inherits(model, "mblogit")) "response" else "probs"
  p <- stats::predict(model, newdata = newdata, type = type)
  n <- nrow(newdata)
  if (length(p) == n) {
    lev <- lev[2L]
  }
  data.frame(
    rowid = rep(newdata[["rowid"]] %||% seq_len(n), length(lev)),
    group = factor(rep(lev, each = n), levels = lev),
    estimate = as.vector(p)
  )
}


# McFadden and Nagelkerke pseudo-R^2 for a baseline-category logit fit,
# against the intercepts alone (.multinom_null_loglik()). n is the sum of
# the case weights (the number of rows without weights), as for polr, clm
# and the glm path, so a fit weighted by counts gives the values of its
# expanded data: nnet keeps the weights on fit$weights, times the row
# totals for a matrix of counts.
.multinom_pseudo_r2 <- function(fit, n_obs) {
  ll_full <- tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
    NA_real_
  }) # nocov
  n <- sum(fit$weights %||% n_obs)
  .lr_pseudo_r2(ll_full, .multinom_null_loglik(fit), as.numeric(n))
}


# The response nnet fitted, read on the fit: the share of each category in
# a row (the indicator of the category of a factor, the shares of a row of
# counts, the candidate classes of a censored fit), one column per
# category. A factor of two categories keeps one column, the second.
.multinom_fitted_response <- function(fit) {
  y <- as.matrix(fit$residuals + fit$fitted.values)
  if (ncol(y) == 1L) {
    y <- cbind(1 - y, y)
  }
  y
}


# Log-likelihood of the null model of a multinom fit: the intercepts alone.
# The response and the weights are read on the fit
# (.multinom_fitted_response(), `weights`, which nnet multiplies by the
# row totals of a matrix of counts), so the data of the call are not read
# again. Without an offset the null model reproduces the weighted share
# of each category, and its log-likelihood is the closed form
# sum_k W_k log(W_k / W): for a factor, the marginal frequencies of the
# ordinal path (.ordinal_null_loglik()); for a matrix of counts, the
# column totals, the log-likelihood of the fit being that of one row per
# unit counted. Two fits are refitted (.multinom_null_loglik_refit()).
#   * An offset. The null model keeps it, as glm's null deviance and the
#     ordinal path do, and the shares no longer maximize it. The offset is
#     the one thing read in the data, on rows checked against the fit
#     (.multinom_design_state()).
#   * `censored = TRUE`. A row names the candidate classes of a case, and
#     the likelihood of the intercepts alone has no closed form.
# Read on the model frame by .ordinal_null_loglik(), a matrix went through
# tapply() as a vector of categories and gave a null log-likelihood of no
# meaning (McFadden -5.95 on MASS::housing, 0.045 on the same counts as
# weights), and an offset was left out of the null (0.105 for the 0.078 of
# the glm of the same binary model; measured 2026-12-19, nnet 7.3-21).
.multinom_null_loglik <- function(fit) {
  y <- .multinom_fitted_response(fit)
  w <- as.numeric(fit[["weights"]])
  has_offset <- length(attr(fit$terms, "offset")) > 0L
  censored <- isTRUE(fit[["censored"]])
  if (!has_offset && !censored) {
    tot <- colSums(y * w)
    tot <- tot[is.finite(tot) & tot > 0]
    return(sum(tot * log(tot / sum(tot))))
  }
  off <- NULL
  if (has_offset) {
    if (!identical(.multinom_design_state(fit), "ok")) {
      return(NA_real_)
    }
    off <- stats::model.offset(stats::model.frame(fit))
  }
  .multinom_null_loglik_refit(y, w, off, censored)
}


# The intercepts alone, with the offset when the fit has one, refitted by
# nnet on a fresh data frame (see .ordinal_null_loglik() for the
# data-scoping trap of update()). `y` holds one column per category
# (.multinom_fitted_response()). A factor of two categories was fitted
# with one output and an offset of one column, and is refitted so.
.multinom_null_loglik_refit <- function(y, w, off, censored) {
  d <- data.frame(w = w)
  d$y <- if (!is.null(off) && NCOL(off) == 1L) factor(y[, 2L] > 0.5) else y
  form <- y ~ 1
  if (!is.null(off)) {
    d$off <- off
    form <- y ~ 1 + offset(off)
  }
  null_fit <- tryCatch(
    suppressWarnings(nnet::multinom(
      form,
      data = d,
      weights = w,
      censored = censored,
      trace = FALSE
    )),
    error = function(e) NULL
  )
  if (is.null(null_fit)) {
    # nocov start: the intercepts alone are fitted wherever the model with
    # its predictors was; the guard is defensive only.
    return(NA_real_)
    # nocov end
  }
  as.numeric(stats::logLik(null_fit))
}


# ---- The design matrix nnet rebuilds ---------------------------------------
#
# A multinom fit keeps neither its design matrix nor, unless it was made
# with `Hess = TRUE`, its Hessian. summary() and vcov() compute the
# Hessian when they are called, on stats::model.matrix(fit): the data
# named in the call, read again, coded with the contrasts the data carry
# or the default ones. sandwich builds its scores on the same matrix. Two
# fits get a matrix that is not theirs, without a word (measured
# 2026-12-19, nnet 7.3-21, sandwich 3.1-3, marginaleffects 1.0.0):
#   * data changed since the fit: sorted on a predictor, the standard
#     errors moved by up to 20 %; rows dropped, nnet raised no error;
#   * a fit made with the `contrasts` argument: the matrix is rebuilt with
#     the default contrasts, and a sum-coded factor of two levels got the
#     standard error of its treatment coding, twice its own (0.132 for
#     0.066 on MASS::housing). The standard error of the AME doubled too,
#     and vcovCL() gave a third value.
# `Hess = TRUE` at the fit gives the right classical standard errors and
# AME in both cases, not the scores of sandwich. Contrasts set on the
# factors of the data (`contrasts(d$f) <-`) give the right matrix
# everywhere.
#
# The test: the probabilities of the fit recomputed on that matrix, with
# the offset of the same frame, are those the fit kept. "ok" when they
# are; "contrasts" when they are with the contrasts of the fit and not
# with those nnet takes; "changed" otherwise, the reason of an unreadable
# frame carried as an attribute.
.multinom_design_state <- function(fit) {
  gap <- function(contrasts) {
    tryCatch(
      {
        mf <- stats::model.frame(fit)
        z <- if (is.null(contrasts)) {
          stats::model.matrix(fit)
        } else {
          stats::model.matrix(fit$terms, mf, contrasts.arg = contrasts)
        }
        p <- .multinom_probs_on(fit, z, stats::model.offset(mf))
        kept <- as.matrix(fit$fitted.values)
        if (!identical(dim(p), dim(kept))) Inf else max(abs(p - kept))
      },
      error = function(e) e
    )
  }
  # Probabilities recomputed in R against those of nnet's C code on the
  # same matrix: gaps of 1e-13 or less measured. Other rows or another
  # coding move them by 1e-2 and more.
  tol <- 1e-6
  g <- gap(NULL)
  if (!inherits(g, "error") && is.finite(g) && g <= tol) {
    return("ok")
  }
  if (!inherits(g, "error") && length(fit$contrasts)) {
    gc <- gap(fit$contrasts)
    if (!inherits(gc, "error") && is.finite(gc) && gc <= tol) {
      return("contrasts")
    }
  }
  structure(
    "changed",
    reason = if (inherits(g, "error")) conditionMessage(g)
  )
}

# The probabilities of a multinom fit on the design matrix `z` and the
# offset `off`: one column per category, one column (the second category)
# for a factor of two.
.multinom_probs_on <- function(fit, z, off) {
  cf <- stats::coef(fit)
  if (!is.matrix(cf)) {
    eta <- drop(z %*% cf)
    if (!is.null(off)) {
      eta <- eta + drop(off)
    }
    return(matrix(stats::plogis(eta), ncol = 1L))
  }
  eta <- cbind(0, z %*% t(cf))
  if (!is.null(off)) {
    eta <- eta + off
  }
  p <- exp(eta - apply(eta, 1L, max))
  p / rowSums(p)
}

# The refusal of a multinom fit whose standard errors nnet would compute
# on a design matrix that is not that of the fit
# (.multinom_design_state()). A fit that keeps its Hessian is read as it
# is, and needs the matrix for a cluster-robust variance only, whose
# scores sandwich builds on it. That of a censored fit is not the right one
# (.multinom_vcov()). nnet stops on `Hess = TRUE` with an
# offset (7.3-21), so that remedy is not offered to a fit with one. Run
# by table_regression() before any argument is resolved
# (.refuse_out_of_scope_model()) and by the frame method, which knows
# the variance asked for.
.refuse_multinom_design <- function(fit, vcov = "model") {
  robust <- !.is_model_vcov(vcov %||% "model")
  hessian <- !robust && !isTRUE(fit[["censored"]])
  if (!is.null(fit[["Hessian"]]) && hessian) {
    return(invisible(NULL))
  }
  state <- .multinom_design_state(fit)
  if (identical(c(state), "ok")) {
    return(invisible(NULL))
  }
  has_offset <- length(attr(fit$terms, "offset")) > 0L
  keeps <- if (hessian && !has_offset) {
    c(
      "i" = paste0(
        "A fit made with `Hess = TRUE` keeps its Hessian, and is read as ",
        "it is."
      )
    )
  }
  if (identical(c(state), "contrasts")) {
    spicy_abort(
      c(
        "This `multinom` fit uses other contrasts than the session default.",
        "x" = if (robust) {
          paste0(
            "The robust variance is built on a design matrix ",
            "rebuilt with the default contrasts: it would not match the ",
            "coefficients."
          )
        } else {
          paste0(
            "nnet computes the Hessian on a design matrix rebuilt with ",
            "the default contrasts: the standard errors would not match ",
            "the coefficients."
          )
        },
        "i" = paste0(
          "Set the same contrasts with `options(contrasts = )` before ",
          "calling, or set them on the factors of the data ",
          "(`contrasts(data$f) <- \"contr.sum\"`) and refit without the ",
          "`contrasts` argument."
        ),
        keeps
      ),
      class = "spicy_unsupported"
    )
  }
  reason <- attr(state, "reason")
  if (!is.null(reason)) {
    spicy_abort(
      c(
        "The data of this `multinom` fit cannot be read again.",
        "x" = paste0(
          "nnet computes the standard errors on the data named in the ",
          "call, read again, and reading them failed: ",
          reason
        ),
        "i" = paste0(
          "The data frame was probably removed or renamed after the model ",
          "was fitted, or the model was fitted inside a function with a ",
          "formula written outside it: the data are looked up where the ",
          "formula was written."
        ),
        "i" = paste0(
          "Refit the model with the formula written in the call of ",
          "`multinom()`, or build the table while its data are in place."
        ),
        keeps
      ),
      class = "spicy_invalid_input"
    )
  }
  spicy_abort(
    c(
      paste0(
        "The data of this `multinom` fit, read again, are not those it ",
        "was fitted on."
      ),
      "x" = paste0(
        "nnet computes the standard errors on the data named in the call, ",
        "read again: they would be those of other rows."
      ),
      "i" = .hint_data_modified(),
      keeps
    ),
    class = "spicy_invalid_input"
  )
}
