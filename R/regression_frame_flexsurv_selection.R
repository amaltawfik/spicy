# ---------------------------------------------------------------------------
# Phase 6i: as_regression_frame() methods for flexsurv + sampleSelection.
#
# Two model classes:
#   * flexsurv::flexsurvreg -- flexible parametric survival regression
#     (Weibull, lognormal, Gompertz, Gamma, exponential, llogis,
#     gengamma, genf, Royston-Parmar splines). The fit object carries
#     a single $coefficients vector that includes both regression
#     coefs and distribution shape/scale parameters; the inference
#     table fit$res has CIs but no z / p columns (we derive them).
#   * sampleSelection::selection -- Heckman two-stage / ML selection
#     model. Two equations: a selection (probit) model + an outcome
#     (continuous) model. The frame puts both blocks in `coefs` with
#     outcome_level marking which equation each row belongs to.
# ---------------------------------------------------------------------------

# ============================================================================
# flexsurv::flexsurvreg
# ============================================================================

#' `as_regression_frame()` method for `flexsurvreg` fits (flexsurv::flexsurvreg()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.flexsurvreg <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  exponentiate = FALSE,
  show_columns = character(0),
  model_id = "M1",
  tau = NULL,
  at_time = NULL,
  boot_n = 1000L,
  ...
) {
  .check_flexsurv_available()

  # Covariates on ancillary parameters (anc = list(shape = ~x, ...)) act
  # on the ancillary parameter's own scale -- identity for e.g. the
  # Gompertz shape -- so exponentiating them alongside the location
  # coefficients would print meaningless "ratios" (a 1.00 [1.00, 1.00]
  # row). Refuse rather than mislabel (G1 policy).
  if (isTRUE(exponentiate) && .flexsurv_has_anc_covariates(fit)) {
    spicy_abort(
      c(
        paste0(
          "`exponentiate = TRUE` is not available for `flexsurvreg` ",
          "fits with covariates on ancillary parameters (`anc =`)."
        ),
        "i" = paste0(
          "Ancillary coefficients act on their own parameter ",
          "scales; exponentiating them would mislabel the ",
          "estimates."
        ),
        "i" = "Drop `exponentiate = TRUE` to report link-scale coefficients."
      ),
      class = "spicy_invalid_input"
    )
  }

  coefs <- .flexsurv_coefs(fit, ci_level = ci_level)
  # RMST / risk-difference rows (R/regression_survival_estimands.R), NULL
  # when none is requested.
  estimands <- .flexsurv_estimand_rows(
    fit,
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n
  )
  coefs <- .estimand_bind(coefs, estimands, .flexsurv_estimand_view(fit))
  info <- .flexsurv_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  if (!is.null(estimands)) {
    info$extras$survival_estimands <- .estimand_extras(estimands)
  }

  new_regression_frame(coefs, info, fit)
}


.check_flexsurv_available <- function() {
  .spicy_require("flexsurv", "A flexsurvreg fit")
}


# Build the coefs tibble for a flexsurvreg fit. fit$res has the estimates;
# we extract the regression-coef rows (excluding the distribution
# shape/scale aux parameters which are listed first). Their standard errors
# are those of .flexsurv_vcov(): flexsurv's own depend on the units of the
# predictors (R/vcov_fit.R).
.flexsurv_coefs <- function(fit, ci_level) {
  res <- fit$res
  if (is.null(res)) {
    return(.empty_coefs_frame()) # nocov
  }

  all_names <- rownames(res)
  # The auxiliary distribution parameters (shape, scale, rate, ...) are
  # listed first in fit$res; the regression-coef rows come after them
  # and match the names of the predictors in fit$covpars.
  aux_names <- fit$dlist$pars %||% character(0)
  cov_names <- setdiff(all_names, aux_names)
  if (length(cov_names) == 0L) {
    # No covariates -- intercept-only fit; coefs is empty by convention.
    return(.empty_coefs_frame())
  }

  est <- unname(res[cov_names, "est"])
  se <- unname(sqrt(diag(.fit_vcov(fit))[cov_names]))
  stat <- est / se
  p_value <- 2 * stats::pnorm(-abs(stat))
  df <- rep(Inf, length(est))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  ci_lower <- est - z_crit * se
  ci_upper <- est + z_crit * se

  factor_meta <- detect_factor_term_meta(fit)
  ft <- vapply(
    cov_names,
    function(n) factor_meta[[n]]$factor_term %||% NA_character_,
    character(1)
  )
  lvl <- vapply(
    cov_names,
    function(n) factor_meta[[n]]$factor_level %||% NA_character_,
    character(1)
  )
  pos <- vapply(
    cov_names,
    function(n) factor_meta[[n]]$factor_level_pos %||% NA_integer_,
    integer(1)
  )

  parent_var <- ifelse(is.na(ft), cov_names, ft)
  label <- ifelse(is.na(lvl), cov_names, lvl)

  coefs <- data.frame(
    term = cov_names,
    parent_var = parent_var,
    label = label,
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, length(cov_names)),
    estimate_type = rep("B", length(cov_names)),
    estimate = est,
    std_error = se,
    df = as.numeric(df),
    statistic = stat,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    test_type = rep("z", length(cov_names)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .flexsurv_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


.flexsurv_reference_rows <- function(fit) {
  # detect_factor_terms() reaches flexsurvreg via the model-frame terms
  # branch of .spicy_get_terms() / .spicy_get_xlevels() -- factor
  # predictors group under their parent variable with a reference row,
  # like every other engine.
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


# TRUE when covariates model an ANCILLARY parameter (anc = list(...)):
# fit$mx maps each distribution parameter to its covariate columns; any
# non-location entry with columns means anc covariates are present.
.flexsurv_has_anc_covariates <- function(fit) {
  mx <- fit$mx %||% list()
  if (length(mx) == 0L) {
    return(FALSE)
  }
  loc <- fit$dlist$location %||% character(0)
  anc <- mx[setdiff(names(mx), loc)]
  any(vapply(anc, length, integer(1)) > 0L)
}


# The scale of the location of a flexsurvspline() fit.
.flexsurv_spline_scale <- function(fit) {
  fit$aux$scale %||% fit$scale %||% "hazard"
}


# Scale of the LOCATION parameter, for the G1 exponentiate gate. Every
# built-in parametric dist places its location on a log scale (exp(B) is
# what .flexsurv_exp_key() says). flexsurvspline depends on its
# `scale`: "hazard" and "odds" locations are log-cumulative-hazard /
# log-cumulative-odds (exp(B) is a ratio), but "normal" is a
# probit-like scale whose exp(B) has no estimand -- returning "probit"
# routes it into the existing G1 hard error.
.flexsurv_location_link <- function(fit, dist_clean) {
  if (grepl("^survspline", dist_clean)) {
    # nocov start: the default arm is unreachable, flexsurvspline() refusing
    # any other scale; the three scales are tested.
    return(switch(
      .flexsurv_spline_scale(fit),
      hazard = "log",
      odds = "log",
      normal = "probit",
      "log"
    ))
    # nocov end
  }
  "log"
}


# What exp(B) is under the distribution of a flexsurvreg fit, as the key of
# its header. The covariates move the location of the distribution: they
# stretch the survival time (a time ratio), or multiply the hazard or the odds
# of the event at every time (a hazard ratio, an odds ratio). Those of a gamma
# act on its rate, which divides the time and has no constant hazard ratio:
# the note says it. Nothing is known of a distribution of the user.
.flexsurv_exp_key <- function(fit, dist) {
  if (grepl("^survspline", dist)) {
    dist <- .flexsurv_spline_scale(fit)
  }
  switch(
    dist,
    weibull = ,
    lnorm = ,
    llogis = ,
    gengamma = ,
    gengamma.orig = ,
    genf = ,
    genf.orig = "header_exp_tr",
    exp = ,
    weibullPH = ,
    gompertz = ,
    hazard = "header_exp_hr",
    odds = "header_exp_or",
    "header_exp_generic"
  )
}


.flexsurv_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  # The formula the fit holds: formula() evaluates the one of the call,
  # out of reach when a function built it.
  dv <- .fit_dv(fit, fit$all.formulae[[fit$dlist$location]])
  dv_label <- dv

  dist <- fit$dlist$name %||% "weibull"
  # flexsurv suffixes some dist names with ".quiet"; strip for display.
  dist_clean <- sub("\\.quiet$", "", dist)
  # The location link feeds the G1 exponentiate gate: hardcoding "log"
  # let flexsurvspline(scale = "normal") -- a probit-like location scale
  # whose exp(B) has no estimand -- through the gate unchallenged.
  fam <- list(
    family = dist_clean,
    link = .flexsurv_location_link(fit, dist_clean)
  )

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = tryCatch(stats::AIC(fit), error = function(e) NA_real_),
    bic = tryCatch(stats::BIC(fit), error = function(e) NA_real_),
    log_lik = tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
      NA_real_
    }),
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = as.integer(stats::nobs(fit) %||% fit$N %||% NA_integer_)
  )

  supports <- list(
    # The mean survival time of a parametric model extrapolates beyond the
    # follow-up and can be infinite (log-logistic, shape <= 1), so its AME
    # is refused; the RMST and risk differences stand in its place.
    ame = FALSE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE, # .flexsurv_exp_key()
    standardise_refit = FALSE
  )

  # Stash auxiliary distribution parameters (shape/scale/rate) in extras.
  aux_names <- fit$dlist$pars %||% character(0)
  aux_coefs <- if (length(aux_names) > 0L && !is.null(fit$res)) {
    stats::setNames(fit$res[aux_names, "est"], aux_names)
  } else {
    NULL
  }

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = .flexsurv_title_prefix(dist_clean),
    # A model without a covariate: read by the empty-table guard of
    # table_regression().
    no_coefficients = isTRUE(fit$ncovs == 0L),
    exp_applied = FALSE,
    exp_header = NA_character_,
    exp_key = .flexsurv_exp_key(fit, dist_clean),
    exp_rate_ratio = dist_clean == "gamma",
    distribution = dist_clean,
    aux_parameters = aux_coefs
  )

  list(
    class = "flexsurvreg",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit) %||% fit$N %||% NA_integer_),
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


# The title of a flexsurvreg fit. flexsurvspline() models the log
# cumulative hazard (or odds) with a spline: the Royston-Parmar model,
# which no distribution names.
.flexsurv_title_prefix <- function(dist) {
  if (grepl("^survspline", dist)) {
    return("Royston-Parmar spline survival regression")
  }
  paste0(.flexsurv_dist_title(dist), " parametric survival regression")
}


# The distribution's name in the title: the shared table of the
# parametric survival models (.surv_title_dist(), which the footer's
# "Distribution:" reads too), so the title and the note name it alike.
.flexsurv_dist_title <- function(dist) {
  .surv_title_dist(dist)
}


# ============================================================================
# sampleSelection::selection
# ============================================================================

#' `as_regression_frame()` method for `selection` fits (sampleSelection::selection()).
#'
#' Heckman selection model with TWO components: a selection (probit) part
#' and an outcome (linear) part. The frame puts both blocks in coefs with
#' outcome_level marking which equation each row belongs to. Auxiliary
#' parameters sigma + rho are stashed in info$extras.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.selection <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  model_id = "M1",
  show_columns = character(0),
  ...
) {
  .check_sampleSelection_available()
  .refuse_inherited_subclass(fit)
  .selection_refuse_factor_outcome(fit)
  .selection_refuse_ignored_weights(fit)
  .selection_refuse_zero_weights(fit)
  .selection_refuse_two_step_without_lm(fit)
  .selection_refuse_instruments(fit)
  .selection_warn_factor_outcome(fit)
  .selection_warn_ignored_subset(fit)
  .selection_warn_offset(fit)
  coding <- .selection_contrasts(fit)
  if (!is.null(coding)) {
    old <- options(contrasts = coding$option)
    on.exit(options(old), add = TRUE)
    # Where the notes and the rows of a table look for them, as in an lm.
    fit$contrasts <- coding$factors
    fit$xlevels <- coding$levels
  }
  fit <- .selection_fill_names(fit)
  # summary() reads the variance there.
  at <- if (!is.null(fit$vcovAll)) {
    "vcovAll"
  } else if (identical(fit$method, "ml")) {
    "varcovar"
  } else {
    "vcov"
  }
  fit[[at]] <- .fit_vcov(fit)

  # summary() once: on a fit that did not converge each call raises its
  # own "NaNs produced".
  sm <- summary(fit)
  # A coefficient held by `fixed` is not estimated: it has no standard error
  # and no test. summary() gives it 0 for both.
  if (any(fit$fixed)) {
    sm$estimate[fit$fixed, -1L] <- NA_real_
  }
  # Rows of weight 0 in a fit by maximum likelihood: the t-tests on the
  # df of the rows of positive weight (.selection_df()).
  if (!is.null(.selection_zero_weights(fit))) {
    sm$estimate <- .selection_p_on_df(sm$estimate, .selection_df(fit))
  }
  coefs <- .selection_coefs(fit, ci_level = ci_level, sm = sm)
  info <- .selection_info(
    fit,
    sm = sm,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  if (info$supports$ame) {
    coefs <- .selection_attach_ame(coefs, fit, ci_level, show_columns)
  }

  new_regression_frame(coefs, info, fit)
}


# Rows of prior weight 0 (dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md,
# section 7, and dev/decisions/2026-12-18-selection-logistf-subset.md).
# A fit by maximum likelihood gives the estimates of the fit without these
# rows, to the tolerance of the optimizer (4.9e-6 relative at the
# defaults, 3e-13 with tight tolerances, log-likelihood equal, on
# MASS::birthwt with 12 such rows; sampleSelection 1.2.16), but its
# counts take every row: nObs (n), N1 (the outcomes observed) and the
# residual df nObs - k of the t-tests, and with them the BIC. The frame
# takes them on the rows of positive weight (.selection_zero_weights()).
# A two-step fit counts these rows in its estimates too (0.6 % apart):
# refused, with the remedy. A two-step fit keeps its weights (`weights`).
.selection_refuse_zero_weights <- function(fit) {
  if (is.null(fit$call$weights) || !identical(fit$method, "2step")) {
    return(invisible(NULL))
  }
  .refuse_zero_weights(
    .zw_count(fit$weights),
    "A two-step `selection` fit with zero weights is not supported.",
    .zw_engine_cause("its n takes every row")
  )
}


# The rows of prior weight 0 of a fit by maximum likelihood, and the
# outcomes observed on the others. NULL for a two-step fit and when no
# row of the fit weighs 0; otherwise list(n0 = rows of weight 0, n1 =
# outcomes observed on the rows of positive weight).
#
# Read in the data first (.selection_fit_rows()): the weights the user
# gave and the selection indicator, on the rows of the fit. The weights
# cover every row of the data, those a missing value drops included:
# counted there, a row of weight 0 with a missing value would be taken
# off twice (measured, 13 against 12). The weights come from the fit and
# the selection indicator from the data of today: data sorted after the
# fit keep nObs and N1 and would pair them wrong (measured, n1 67 for
# 70). .selection_rows_aligned() checks them row by row against the zeros
# the gradient is built with; when it fails, the gradient is read.
#
# Otherwise from the gradient by observation (`gradientObs`, one row per
# row of the fit): a fit started elsewhere (`start =`, no weights kept),
# a fit whose data can no longer be read, or changed since, or whose
# call has a `subset`. tobit2fit() starts the gradient as zeros and
# writes each row as its weight times its score: a row of weight 0 stays
# exactly 0, and the outcome columns of an unselected row are never
# written. A row of positive weight reads 0 only when a density
# underflows (phi(z) is 0 for |z| > 38.6), and a selected row of a
# binary outcome then reads as unselected. Two invariants catch it: the
# rows read as weight 0 do not outnumber the zeros of the weights the fit
# keeps, and the outcomes the rows of weight 0 take off do not outnumber
# them. When either fails, the fit is refused, never counted wrong.
.selection_zero_weights <- function(fit) {
  g <- fit$gradientObs
  if (
    is.null(fit$call$weights) ||
      identical(fit$method, "2step") ||
      !is.matrix(g)
  ) {
    return(NULL)
  }
  rs <- rowSums(abs(g))
  io <- fit$param$index$betaO
  rows <- .selection_fit_rows(fit)
  if (.selection_rows_aligned(rows, g, rs, io)) {
    zero <- rows$w == 0
    if (!any(zero)) {
      return(NULL)
    }
    return(list(n0 = sum(zero), n1 = sum(rows$ys == 1L & !zero)))
  }
  pos <- is.na(rs) | rs != 0
  if (all(pos)) {
    return(NULL)
  }
  n0 <- sum(!pos)
  n1 <- sum(rowSums(abs(g[pos, io, drop = FALSE])) != 0)
  w <- fit$twoStep$weights
  n1_all <- as.numeric(fit$param$N1 %||% NA_real_)
  bad <- if (!is.null(w) && n0 > .zw_count(w)) {
    sprintf(
      "%d row(s) have a gradient of 0 where the weights hold %d zero(s)",
      n0,
      .zw_count(w)
    )
  } else if (isTRUE(n1_all - n1 > n0)) {
    sprintf(
      "%s outcome(s) observed would be taken off for %d row(s) of weight 0",
      format(n1_all - n1),
      n0
    )
  }
  if (!is.null(bad)) {
    .refuse_zero_weights(
      n0,
      "A `selection` fit with zero weights is not supported.",
      paste0(
        "its counts on the rows of positive weight cannot be read from ",
        "its gradient: ",
        bad
      )
    )
  }
  list(n0 = n0, n1 = n1)
}


# Whether the rows read in the data are those of the fit, checked on the
# zeros the gradient is built with (no comparison of computed numbers):
# one row per row of the gradient, a gradient of 0 on every row of weight
# 0, and outcome columns of 0 on every unselected row. Each holds on the
# fit whatever underflows (a row of positive weight may read 0, a row of
# weight 0 or an unselected row never reads otherwise); data sorted or
# changed after the fit break them.
.selection_rows_aligned <- function(rows, g, rs, io) {
  if (is.null(rows) || nrow(g) != length(rows$w)) {
    return(FALSE)
  }
  ro <- rowSums(abs(g[, io, drop = FALSE]))
  isTRUE(all(rs[rows$w == 0] == 0)) &&
    isTRUE(all(ro[rows$ys == 0L] == 0))
}


# The weights and the selection indicator of the rows of a fit by maximum
# likelihood, read in the data of its call as selection() reads them:
# both model frames with their missing values kept, a row dropped when
# its selection response or a selection regressor is missing or
# infinite, when a selected row misses its outcome or an outcome
# regressor, or when its weight is missing (sampleSelection 1.2.16). The
# weights are those of the two-step start the fit keeps, never an
# expression of the call evaluated again. list(ys, w) on the rows of the
# fit, kept only when they give back its nObs and N1; NULL otherwise (no
# two-step start, data out of reach, a `subset`, data changed).
.selection_fit_rows <- function(fit) {
  w <- fit$twoStep$weights
  ts <- fit$termsS
  to <- fit$termsO
  if (
    is.null(w) ||
      !inherits(ts, "terms") ||
      !inherits(to, "terms") ||
      !is.null(fit$call[["subset"]])
  ) {
    return(NULL)
  }
  tryCatch(
    {
      data <- eval(fit$call$data, environment(ts))
      mfs <- stats::model.frame(ts, data, na.action = stats::na.pass)
      mfo <- stats::model.frame(to, data, na.action = stats::na.pass)
      ys <- stats::model.response(mfs)
      ys <- as.integer(ys == utils::tail(levels(as.factor(ys)), 1L))
      yo <- stats::model.response(mfo)
      xs <- stats::model.matrix(ts, mfs)
      xo <- stats::model.matrix(to, mfo)
      sel <- !is.na(ys) & ys == 1L
      bad <- is.na(ys) |
        rowSums(!is.finite(xs)) > 0 |
        (sel & (is.na(yo) | rowSums(!is.finite(xo)) > 0)) |
        is.na(w)
      ok <- length(w) == length(bad) &&
        sum(!bad) == fit$param$nObs &&
        sum(ys[!bad]) == fit$param$N1
      if (ok) list(ys = ys[!bad], w = w[!bad])
    },
    error = function(e) NULL,
    warning = function(w) NULL
  )
}


# summary()'s t-tests on another df: the same t, its p on `df`, as
# coefTable() computes it (two-sided t).
.selection_p_on_df <- function(est_mat, df) {
  t <- est_mat[, "t value"]
  est_mat[, "Pr(>|t|)"] <- 2 * stats::pt(abs(t), df, lower.tail = FALSE)
  est_mat
}


# selection() drops the weights of every model but tobit-2, with a
# warning of its own at the fit ("argument 'weights' is ignored in
# type-treatment models", sampleSelection 1.2.16): a weighted treatReg()
# fit is the fit without weights (estimates equal, measured), which the
# note would call weighted. Refused.
.selection_refuse_ignored_weights <- function(fit) {
  if (
    is.null(fit$call$weights) ||
      identical(as.character(fit$tobitType), "2")
  ) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A weighted treatment-effects `selection` fit is not supported.",
      "x" = paste0(
        "Its fitting function ignores `weights`: the fit is that of the ",
        "model without weights."
      ),
      "i" = "Refit the model without `weights`."
    ),
    class = "spicy_unsupported"
  )
}


# A fit by maximum likelihood takes a factor with two levels as a binary
# outcome, and tobit2Bfit() (sampleSelection 1.2.16) compares it with 0 and
# 1: a selected row of any other level enters no term of the likelihood.
# With the levels "1" and "2" the "2" are left out, with "no" and "yes"
# every selected row (a fit given `start =`). Refused. The rows left out
# are read in the gradient by observation, where they are 0, as are those
# of weight 0: the data may have changed since the fit.
.selection_refuse_factor_outcome <- function(fit) {
  if (
    !identical(fit$outcomeVar, "binary") ||
      !attr(fit$termsO, "dataClasses")[[1L]] %in% c("factor", "ordered")
  ) {
    return(invisible(NULL))
  }
  # A fit given `start =` keeps no weights.
  w <- fit$twoStep$weights %||%
    tryCatch(
      eval(fit$call$weights, environment(fit$termsS)),
      error = function(e) NULL
    )
  if (sum(rowSums(abs(fit$gradientObs)) == 0, na.rm = TRUE) <= .zw_count(w)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      paste0(
        "The outcome of this `selection` fit is a factor whose levels are ",
        "not 0 and 1."
      ),
      "x" = paste0(
        "The likelihood compares the levels with 0 and 1 and leaves out ",
        "the others."
      ),
      "i" = "Refit the model with a logical outcome, such as `y == \"yes\"`."
    ),
    class = "spicy_unsupported"
  )
}


# A two-step fit is a linear model of its outcome, and heckit2fit()
# (sampleSelection 1.2.16) reads a factor as the numbers its labels hold;
# a label that is no number is a missing value, and its row is dropped.
# With the labels "0" and "1" it is the fit of the 0/1 variable. The model
# frame is the one the fitting function worked on.
.selection_warn_factor_outcome <- function(fit) {
  if (!identical(fit$method, "2step")) {
    return(invisible(NULL))
  }
  mf <- get0("mfO", environment(fit$lm$terms), inherits = FALSE)
  lev <- levels(stats::model.response(mf))
  if (all(lev %in% c("0", "1"))) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      "The outcome of this two-step `selection` fit is a factor.",
      "i" = paste0(
        "The model was fitted on the numbers its labels hold: the ",
        "coefficients are in units of those numbers."
      ),
      "i" = if (anyNA(suppressWarnings(as.numeric(lev)))) {
        "The rows whose label is not a number were left out."
      },
      "i" = paste0(
        "For a factor with two levels, refit with a logical outcome by ",
        "maximum likelihood (`method = \"ml\"`)."
      )
    ),
    class = "spicy_caveat"
  )
}


# summary() of a two-step fit reads the second-step regression the fit
# keeps in `lm` (its R-squared): without it, summary() stops on an error
# of its own. The case is that of an object whose `lm` was removed after
# the fit, which heckit() always returns.
.selection_refuse_two_step_without_lm <- function(fit) {
  if (!identical(fit$method, "2step") || !is.null(fit$lm)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "This two-step `selection` fit has no `lm` component.",
      "x" = paste0(
        "Its summary reads the second-step regression kept in `lm`, which ",
        "was removed from the object."
      ),
      "i" = "Refit the model and keep the object as it is returned."
    ),
    class = "spicy_unsupported"
  )
}


# With instruments (`inst`), the second step of heckit2fit() is a two-stage
# least-squares fit of systemfit(), kept in `lm`, and heckitVcov() is given
# its regressors where the variance of the estimator takes their fitted
# values from the instruments (sampleSelection 1.2.16): on Mroz87 the
# standard error of an instrumented `educ` is 0.081, for 0.200 by the same
# formula on the fitted values and 0.19 by a bootstrap of both steps.
# Refused: no table prints standard errors known to be too small.
.selection_refuse_instruments <- function(fit) {
  if (!inherits(fit$lm, "systemfit")) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A two-step `selection` fit with instruments (`inst`) is not supported.",
      "x" = paste0(
        "Its fitting function computes the standard errors of the outcome ",
        "equation on the regressors and not on their fitted values from the ",
        "instruments: they are too small."
      ),
      "i" = paste0(
        "Compute the standard errors by a bootstrap of both steps, or refit ",
        "the model without `inst`."
      )
    ),
    class = "spicy_unsupported"
  )
}


# A two-step fit ignores `subset` (sampleSelection 1.2.16: selection()
# does not pass it to heckit2fit(), which takes no such argument): the
# rows it used are those of its probit, named by the row names of the
# data (.warn_ignored_subset()). A fit by maximum likelihood applies it.
.selection_warn_ignored_subset <- function(fit) {
  if (!identical(fit$method, "2step") || is.null(fit$call[["subset"]])) {
    return(invisible(NULL))
  }
  trms <- .selection_equation_terms(fit, "selection")
  used <- tryCatch(
    rownames(stats::model.matrix(fit$probit)),
    error = function(e) NULL
  )
  .warn_ignored_subset(
    fit,
    title = "This two-step `selection` fit did not apply its `subset`.",
    used = used,
    n_used = fit$param$nObs,
    env = if (!is.null(trms)) environment(trms)
  )
}


# selection() and treatReg() evaluate the offset() terms of the two equations
# and leave them out of the fit without a word (sampleSelection 1.2.16).
.selection_warn_offset <- function(fit) {
  has <- function(eq) {
    !is.null(attr(.selection_equation_terms(fit, eq), "offset"))
  }
  if (has("selection") || has("outcome")) {
    spicy_warn(
      c(
        "This `selection` fit did not apply its offset.",
        "i" = paste0(
          "Enter it as a predictor whose coefficient is held at 1, with the ",
          "arguments `start` and `fixed`, and refit by maximum likelihood."
        )
      ),
      class = "spicy_caveat"
    )
  }
}


# A fit by maximum likelihood names its coefficients after `start`, which
# selection() names itself only when it has no name at all: with
# `start = c(coef(probit), coef(ols), 1, 0)` the last two are "". The blank
# names are those of the design of each equation and of the error terms.
.selection_fill_names <- function(fit) {
  nm <- names(fit$estimate)
  if (is.null(nm) || all(nzchar(nm))) {
    return(fit)
  }
  index <- fit$param$index
  own <- nm
  own[index$errTerms] <- names(index$errTerms)
  for (eq in c("selection", "outcome")) {
    i <- index[[c(selection = "betaS", outcome = "betaO")[[eq]]]]
    own[i] <- names(.selection_design(fit, eq, nm[i])$coefficients) %||% nm[i]
  }
  nm <- ifelse(nzchar(nm), nm, own)
  if (!all(nzchar(nm))) {
    spicy_abort(
      c(
        "Some coefficients of this `selection` fit have no name.",
        "x" = "It takes them from `start`, which names only some of its values.",
        "i" = "Refit the model with a name for every value of `start`, or none."
      ),
      class = "spicy_unsupported"
    )
  }
  names(fit$estimate) <- nm
  fit
}


.check_sampleSelection_available <- function() {
  .spicy_require("sampleSelection", "A selection fit")
}


# Build the coefs tibble for a Heckman selection fit. summary(fit)$estimate
# returns one big matrix with rows for selection model + outcome model
# + sigma + rho. We split into the two equations and stash sigma + rho
# in extras.
.selection_coefs <- function(fit, ci_level, sm) {
  est_mat <- sm$estimate
  if (is.null(est_mat) || nrow(est_mat) == 0L) {
    return(.empty_coefs_frame()) # nocov
  }

  # Identify which rows belong to selection vs outcome vs aux parameters.
  # sigma and rho are aux; everything else is split by counting model
  # parameters.
  n_sel <- length(fit$param$index$betaS) %||% NA_integer_
  n_out <- length(fit$param$index$betaO) %||% NA_integer_

  if (is.na(n_sel) || is.na(n_out)) {
    # Defensive fallback: treat everything as one block.
    n_sel <- nrow(est_mat) - 2L # nocov
    n_out <- 0L # nocov
  }

  selection_idx <- seq_len(n_sel)
  outcome_idx <- seq_len(n_out) + n_sel
  # summary() tests every row against a t on the residual df of the fit
  # (coefTable(est, se, param$df)), in ML and in two-step alike; the
  # intervals use the same distribution. A coefficient held by `fixed` has
  # none.
  df <- rep(.selection_df(fit), nrow(est_mat))
  df[fit$fixed] <- NA

  blocks <- list()
  if (length(selection_idx) > 0L) {
    blocks[[length(blocks) + 1L]] <- .selection_block(
      est_mat[selection_idx, , drop = FALSE],
      outcome_label = "selection",
      ci_level = ci_level,
      df = df[selection_idx],
      design = .selection_design(
        fit,
        "selection",
        rownames(est_mat)[selection_idx]
      )
    )
  }
  if (length(outcome_idx) > 0L) {
    blocks[[length(blocks) + 1L]] <- .selection_block(
      est_mat[outcome_idx, , drop = FALSE],
      outcome_label = "outcome",
      ci_level = ci_level,
      df = df[outcome_idx],
      design = .selection_design(fit, "outcome", rownames(est_mat)[outcome_idx])
    )
  }
  if (length(blocks) == 0L) {
    return(.empty_coefs_frame()) # nocov
  }
  do.call(rbind, blocks)
}


# The residual df summary() tests against: nObs - number of parameters,
# on the rows of positive weight (.selection_zero_weights()).
.selection_df <- function(fit) {
  as.numeric(fit$param$df %||% Inf) -
    (.selection_zero_weights(fit)$n0 %||% 0)
}


# The design of one equation, shaped as the parts of an lm() that the
# factor helpers read (terms, xlevels, coefficients, model, contrasts), so
# that its factor and logical predictors take a header, their levels and a
# reference row. A fit by maximum likelihood keeps the terms of each
# equation (termsS, termsO), and its data are found in the environment of
# its formula; treatReg() keeps the model frame of each equation (mfs,
# mfo), its call naming the data of its own frame. A two-step fit keeps
# its formulas in the call only, and the model frame of each equation in
# the frame of heckit(), the environment of the terms of its second-step
# lm() (mfS, mfO), as does the two-step start of a fit by maximum
# likelihood whose data are gone. Else the data are those the AME guard finds
# (.ame_model_data()). Kept only when the design rebuilt from them gives
# back the coefficient names of the equation exactly, the blank ones aside
# (.selection_fill_names()); NULL otherwise, and the rows keep their
# coefficient names.
.selection_design <- function(fit, eq, cf_names) {
  trms <- .selection_equation_terms(fit, eq)
  if (is.null(trms)) {
    return(NULL)
  }
  sources <- list(
    function() fit[[c(selection = "mfs", outcome = "mfo")[[eq]]]],
    function() eval(fit$call$data, environment(trms)),
    function() {
      get(
        c(selection = "mfS", outcome = "mfO")[[eq]],
        envir = environment((fit$twoStep %||% fit)$lm$terms),
        inherits = FALSE
      )
    },
    function() .ame_model_data(fit)
  )
  for (src in sources) {
    design <- tryCatch(
      {
        mf <- src()
        # A model frame is taken as it is; data are framed by the terms.
        if (is.null(attr(mf, "terms"))) {
          mf <- stats::model.frame(trms, data = mf)
        }
        mm <- stats::model.matrix(trms, mf)
        blank <- !nzchar(cf_names)
        if (
          ncol(mm) != length(cf_names) ||
            !identical(colnames(mm)[!blank], cf_names[!blank])
        ) {
          stop("no match")
        }
        cf_names <- colnames(mm)
        xlev <- stats::.getXlevels(trms, mf)
        lgl <- names(mf)[vapply(mf, is.logical, logical(1))]
        for (v in intersect(lgl, attr(trms, "term.labels"))) {
          xlev[[v]] <- c("FALSE", "TRUE")
        }
        list(
          terms = trms,
          xlevels = xlev,
          coefficients = stats::setNames(numeric(length(cf_names)), cf_names),
          model = mf,
          contrasts = attr(mm, "contrasts")
        )
      },
      error = function(e) NULL
    )
    if (!is.null(design)) {
      return(design)
    }
  }
  NULL
}


# The terms of one equation ("selection" or "outcome"); NULL when the fit
# keeps none. A fit by maximum likelihood keeps them (termsS, termsO). A
# two-step fit keeps them in the frame of heckit(), the environment of
# the terms of its second-step lm() (mtS, mtO): its call holds a formula
# only when the formula was written in the call, and a symbol when it was
# passed as an object (`selection(fs, fo, method = "2step")`), which
# titled the table "outcome". A formula written in the call is the last
# resort; a symbol of the call is never evaluated.
.selection_equation_terms <- function(fit, eq) {
  trms <- fit[[c(selection = "termsS", outcome = "termsO")[[eq]]]]
  if (!is.null(trms)) {
    return(trms)
  }
  env <- tryCatch(environment(fit$lm$terms), error = function(e) NULL)
  if (is.environment(env)) {
    trms <- get0(
      c(selection = "mtS", outcome = "mtO")[[eq]],
      envir = env,
      inherits = FALSE
    )
    if (inherits(trms, "terms")) {
      return(trms)
    }
  }
  f <- fit$call[[eq]]
  if (!is.call(f) || !identical(f[[1L]], as.name("~"))) {
    return(NULL)
  }
  tryCatch(stats::terms(stats::as.formula(f)), error = function(e) NULL)
}


# Helper: build a coefs block from a slice of summary$estimate. The test
# is summary()'s own t on `df`, one per coefficient, NA for one without a
# test, and the interval uses the same t. With the design of the equation
# (.selection_design()), a factor level is named by its level under the
# header of its factor, and the factor has its reference row, as in a
# multinomial model.
.selection_block <- function(mat, outcome_label, ci_level, df, design = NULL) {
  nm <- rownames(mat)
  parent <- nm
  lvl <- nm
  pos <- rep(NA_integer_, length(nm))
  if (!is.null(design)) {
    meta <- detect_factor_term_meta(design)[nm]
    has <- !vapply(meta, is.null, logical(1))
    parent[has] <- vapply(meta[has], `[[`, "", "factor_term")
    lvl[has] <- vapply(meta[has], `[[`, "", "factor_level")
    pos[has] <- vapply(
      meta[has],
      function(m) as.integer(m$factor_level_pos),
      1L
    )
  }
  est <- unname(mat[, "Estimate"])
  se <- unname(mat[, "Std. Error"])
  stat <- unname(mat[, "t value"])
  p_value <- unname(mat[, "Pr(>|t|)"])
  t_crit <- stats::qt(0.5 + ci_level / 2, df)
  ci_lower <- est - t_crit * se
  ci_upper <- est + t_crit * se

  # Phase 7c5: prefix the term + label with the block name ("selection"
  # or "outcome") so the body renders each row distinctly. Without the
  # prefix, the (Intercept) from the selection equation and the
  # (Intercept) from the outcome equation collide on `term` and the
  # body builder collapses them into a single row. parent_var stays
  # bare (the predictor, or the factor of a level) so the body groups
  # predictor-by-predictor; the indented label
  # carries the block prefix (visual: "selection: (Intercept)" /
  # "outcome: (Intercept)" under an "(Intercept):" section header).
  out <- data.frame(
    term = paste0(outcome_label, ": ", nm),
    parent_var = parent,
    label = paste0(outcome_label, ": ", lvl),
    factor_level_pos = pos,
    is_ref = rep(FALSE, length(nm)),
    estimate_type = rep("B", length(nm)),
    estimate = est,
    std_error = se,
    df = as.numeric(df),
    statistic = stat,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    test_type = ifelse(is.na(df), NA_character_, "t"),
    outcome_level = rep(outcome_label, length(nm)),
    # The prefixed "selection: (Intercept)" and "outcome: (Intercept)"
    # rows are the intercepts of the two equations: `show_intercept` and
    # `keep` / `drop` treat them so.
    is_intercept = nm == "(Intercept)",
    stringsAsFactors = FALSE
  )
  if (is.null(design)) {
    return(out)
  }
  rbind(out, .multinom_reference_rows(design, outcome = outcome_label))
}


.selection_info <- function(
  fit,
  sm,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  # Heckman has two response variables (selection indicator + outcome).
  # We surface the outcome variable name as the primary DV, read off the
  # terms of the outcome equation (`fit$outcome` is a vector of indices),
  # which a two-step fit keeps elsewhere (.selection_equation_terms()).
  out_formula <- .selection_equation_terms(fit, "outcome")
  dv <- if (!is.null(out_formula)) {
    tryCatch(.fit_dv(fit, out_formula), error = function(e) "outcome")
  } else {
    "outcome"
  }
  dv_label <- dv

  fam <- list(family = "heckman", link = "identity")
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # n, the outcomes observed and the BIC on the rows of positive weight
  # (.selection_zero_weights()).
  zw <- .selection_zero_weights(fit)
  n_obs <- as.integer(tryCatch(stats::nobs(fit), error = function(e) {
    NA_integer_
  })) -
    as.integer(zw$n0 %||% 0L)

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = tryCatch(stats::AIC(fit), error = function(e) NA_real_),
    bic = tryCatch(
      .bic_on_n(fit, if (!is.null(zw)) n_obs),
      error = function(e) NA_real_
    ),
    log_lik = tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
      NA_real_
    }),
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = n_obs
  )

  # Why the fit has no AME, NULL when it has.
  no_ame <- .selection_ame_refused(fit)
  supports <- list(
    ame = is.null(no_ame),
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = FALSE,
    standardise_refit = FALSE
  )

  # sigma + rho from summary$estimate (last two rows by convention).
  est_mat <- sm$estimate
  sigma_val <- tryCatch(
    unname(est_mat["sigma", "Estimate"]),
    error = function(e) NA_real_
  )
  rho_val <- tryCatch(unname(est_mat["rho", "Estimate"]), error = function(e) {
    NA_real_
  })

  method_label <- switch(
    fit$method %||% "ml",
    "ml" = "Maximum likelihood",
    "2step" = "Heckman two-step",
    # nocov: selection() has no other method that returns a fit
    # (`method = "model.frame"` returns the data).
    fit$method %||% "ml" # nocov
  )

  is_ml <- identical(fit$method %||% "ml", "ml")
  # The outcome of a tobit-2 model is observed for the selected cases only
  # (summary(): "753 observations (325 censored and 428 observed)"); a
  # treatment-effects model observes it for every case.
  n_outcome_observed <- if (identical(as.character(fit$tobitType), "2")) {
    as.numeric(zw$n1 %||% fit$param$N1 %||% NA_real_)
  } else {
    NA_real_
  }

  extras <- list(
    cluster_name = NULL,
    ame_refused = no_ame,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    # The model summary() announces: the treatment-effects model of
    # treatReg() ("Tobit treatment model"), or a tobit-2 sample-selection
    # model, "with binary outcome" when the outcome equation is a probit.
    # Literals, so the title bridge test reads every branch.
    title_prefix = if (identical(as.character(fit$tobitType), "treatment")) {
      "Treatment-effects model"
    } else if (identical(fit$outcomeVar, "binary")) {
      "Heckman selection model (binary outcome)"
    } else {
      "Heckman selection model"
    },
    exp_applied = FALSE,
    exp_header = NA_character_,
    selection_sigma = as.numeric(sigma_val),
    selection_rho = as.numeric(rho_val),
    estimation_method = method_label,
    selection_two_step = !is_ml,
    selection_df = .selection_df(fit),
    n_outcome_observed = n_outcome_observed,
    # A binary outcome: the outcome equation is a probit, which the note
    # says.
    selection_binary_outcome = identical(fit$outcomeVar, "binary"),
    # The "Error terms" block, appended by table_regression() after
    # exponentiate and p_adjust (as the Scale effects of a clm).
    error_terms = .selection_error_rows(est_mat, fit, ci_level)
  )

  list(
    class = "selection",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = n_obs,
    n_groups = NULL,
    weights_kind = .selection_weights_kind(fit),
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    # The standard errors under the names of the other classes: a fit by
    # maximum likelihood (selection(), treatReg()) takes the inverse of
    # the negative Hessian of maxLik(), as betareg or polr do; a two-step
    # fit (heckit()) Heckman's corrected covariance (heckitVcov()), whose
    # parenthesis names the method, as "classical (2SLS)" does.
    vcov_label = vcov_label %||%
      spicy_str(
        if (is_ml) "note_vcov_classical_glm" else "note_vcov_classical_two_step"
      ),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# The kind of the weights, by the rule of an lm (.weights_kind_from_fit()):
# weights that vary are case weights, constant ones are none. A two-step
# fit keeps its weights, a fit by maximum likelihood those of its
# two-step start. A fit started elsewhere (`start =`) keeps none: its
# call says it is weighted, and its weights are taken to vary.
.selection_weights_kind <- function(fit) {
  if (is.null(fit$call$weights)) {
    return("none")
  }
  w <- fit$weights %||% fit$twoStep$weights
  if (!is.null(w) && length(unique(w[!is.na(w)])) <= 1L) {
    return("none")
  }
  "case"
}


# The rows of the "Error terms" block, read from summary(fit)$estimate at
# the indices sampleSelection gives them (param$index$errTerms):
#   * ML: sigma and rho (rho alone for a binary outcome, whose error
#     variance is fixed at 1). sigma has no test (sigma = 0 is not a
#     hypothesis anyone tests): its p and statistic are left empty.
#   * two-step: invMillsRatio, a coefficient of the outcome equation with
#     its own test, then sigma and rho, which summary() reports without a
#     standard error.
# Tests and intervals use summary()'s t on the residual df, like the rows
# of the two equations. NULL when the fit reports no error term.
.selection_error_rows <- function(est_mat, fit, ci_level) {
  idx <- fit$param$index$errTerms
  if (is.null(idx) || length(idx) == 0L || is.null(est_mat)) {
    return(NULL) # nocov
  }
  mat <- est_mat[idx, , drop = FALSE]
  nm <- rownames(mat)
  # An infinite standard error is none (.unestimated_coefs()).
  no_se <- is.infinite(mat[, "Std. Error"])
  mat[no_se, c("Std. Error", "t value", "Pr(>|t|)")] <- NA_real_
  est <- unname(mat[, "Estimate"])
  se <- unname(mat[, "Std. Error"])
  stat <- unname(mat[, "t value"])
  p <- unname(mat[, "Pr(>|t|)"])
  # A row without a test (sigma; sigma and rho of a two-step fit, which
  # have no standard error) has no test type and no df either.
  untested <- nm == "sigma" | is.na(stat)
  stat[untested] <- NA_real_
  p[untested] <- NA_real_
  df <- .selection_df(fit)
  t_crit <- stats::qt(0.5 + ci_level / 2, df)
  data.frame(
    term = paste0(.REG_BLOCK_ERROR, "::", nm),
    parent_var = .REG_BLOCK_ERROR,
    label = .selection_error_label(nm),
    factor_level_pos = seq_along(nm),
    is_ref = FALSE,
    estimate_type = "B",
    estimate = est,
    std_error = se,
    df = ifelse(untested, NA_real_, df),
    statistic = stat,
    p_value = p,
    ci_lower = est - t_crit * se,
    ci_upper = est + t_crit * se,
    test_type = ifelse(untested, NA_character_, "t"),
    stringsAsFactors = FALSE
  )
}


# Row labels of the error terms: the symbol first, as the rows of the
# random-effects block write it, then what it estimates.
.selection_error_label <- function(nm) {
  sym <- c(
    sigma = spicy_str("symbol_sigma"),
    rho = spicy_str("symbol_rho"),
    invMillsRatio = spicy_str("symbol_lambda")
  )
  word <- c(
    sigma = spicy_str("label_error_sigma"),
    rho = spicy_str("label_error_rho"),
    invMillsRatio = spicy_str("label_error_lambda")
  )
  unname(ifelse(
    nm %in% names(sym),
    sprintf("%s (%s)", sym[nm], word[nm]),
    nm
  ))
}


# "Outcome observed for 428 of 753.": the cases of the outcome equation,
# beside the n row that counts every case, then, for a binary outcome,
# "Outcome equation: probit.".
build_selection_outcome_n_footer_block_from_frames <- function(
  frames,
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  idx <- integer(0)
  texts <- character(0)
  for (i in seq_along(frames)) {
    n1 <- frames[[i]]$info$extras$n_outcome_observed
    n <- frames[[i]]$info$n_obs
    if (!isTRUE(is.finite(n1)) || !isTRUE(is.finite(n))) {
      next
    }
    idx <- c(idx, i)
    texts <- c(
      texts,
      paste(
        c(
          spicy_fmt(
            "note_outcome_observed",
            .fmt_count(n1, decimal_mark = decimal_mark),
            .fmt_count(n, decimal_mark = decimal_mark)
          ),
          if (isTRUE(frames[[i]]$info$extras$selection_binary_outcome)) {
            spicy_str("note_outcome_equation_probit")
          }
        ),
        collapse = " "
      )
    )
  }
  .selection_note_lines(frames, idx, texts)
}


# "Error terms: sigma, ...; rho, ...": the definitions of the rows the
# block shows, and in a two-step fit why sigma and rho have no standard
# error. Gated on the rows present in the table, so `keep`, `drop` and
# `show_components = FALSE` remove the sentence with the rows.
build_selection_error_terms_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  shown <- character(0)
  two_step_aux <- FALSE
  for (f in frames) {
    cf <- f$coefs
    if (is.null(cf$parent_var)) {
      # parent_var is a required column of every validated frame.
      next # nocov
    }
    # The rows left by `keep` / `drop` (recorded by table_regression()),
    # else every row of the block.
    nm <- f$info$extras$error_terms_shown %||%
      sub(
        paste0("^", .REG_BLOCK_ERROR, "::"),
        "",
        cf$term[cf$parent_var %in% .REG_BLOCK_ERROR]
      )
    if (!any(cf$parent_var %in% .REG_BLOCK_ERROR)) {
      nm <- character(0)
    }
    shown <- union(shown, nm)
    if (isTRUE(f$info$extras$selection_two_step)) {
      two_step_aux <- two_step_aux || any(c("sigma", "rho") %in% nm)
    }
  }
  if (length(shown) == 0L) {
    return(NULL)
  }
  sigma <- spicy_str("symbol_sigma")
  rho <- spicy_str("symbol_rho")
  defs <- c(
    invMillsRatio = spicy_fmt(
      "note_error_lambda_def",
      spicy_str("symbol_lambda"),
      paste0(rho, sigma)
    ),
    sigma = spicy_fmt("note_error_sigma_def", sigma),
    rho = spicy_fmt("note_error_rho_def", rho)
  )
  out <- spicy_fmt(
    "note_error_terms_gloss",
    spicy_str("label_block_error_terms"),
    # Definitions joined as those of the abbreviations are.
    paste(
      defs[intersect(names(defs), shown)],
      collapse = spicy_str("note_abbrev_sep")
    )
  )
  if (two_step_aux) {
    out <- paste(out, spicy_fmt("note_error_two_step", sigma, rho))
  }
  out
}


# One sentence when every model of the table says the same, one line per
# model (named as the other per-model lines) otherwise.
.selection_note_lines <- function(frames, idx, texts) {
  if (length(idx) == 0L) {
    return(NULL)
  }
  if (
    length(frames) == 1L ||
      (length(unique(texts)) == 1L && length(idx) == length(frames))
  ) {
    return(texts[1L])
  }
  paste(
    vapply(
      seq_along(idx),
      function(j) .model_line(frames, idx[j], texts[j]),
      character(1)
    ),
    collapse = "\n"
  )
}
