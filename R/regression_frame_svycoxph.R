# ---------------------------------------------------------------------------
# as_regression_frame() methods for survey::svycoxph() fits and their
# replicate-weight sibling svrepcoxph.
#
# A design-based Cox table is not a coxph table with a different vcov:
# the coefficients come from a design-weighted partial likelihood, the
# variance from the design, and there is no likelihood -- so no AIC, no
# BIC, no logLik, no Cox-Snell R2. The canonical omnibus test is
# survey::regTermTest(), not the three likelihood-ratio tests a coxph
# footer reports. Hence siblings of the coxph extractors rather than a
# detour through them, for three reasons that are all measurable:
#
#   * .coxph_info() calls stats::AIC(), BIC() and logLik() bare. On this
#     class AIC() stops with "No AIC for survey models" (and on
#     svrepcoxph with .NotYetImplemented), while logLik() SUCCEEDS on
#     svrepcoxph and returns NA (df = 3). Three engines, three answers,
#     none of them an information criterion.
#   * survey's summary.svycoxph is
#       function(object, ...) { print(object$survey.design, ...); NextMethod() }
#     -- it PRINTS the design on every call, including when only one
#     field is read (`summary(fit)$rsq` prints before returning
#     numeric(0)). The coxph path calls it twice. Nothing below calls it
#     at all: every quantity is read off the fit.
#   * deviance() returns -184.90 on the linearized engine and 0 on the
#     replicate one (survey's deviance.svycoxph reads `object$ll`, which
#     the replicate engine never sets, and falls through to `else 0`).
#     A zero is more dangerous than a negative: it looks like a result.
#
# Degrees of freedom: survey writes them under degf.resid on one engine
# and degf.residual on the other; `.design_model_df()` reads both with
# `[[`, because `degf.resid` is a unique PREFIX of `degf.residual` and
# `$` silently partial-matches. Inference is Wald-t at that value
# (decision 30), so the p-values are recomputed rather than read from
# summary(), whose column is a z.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `svycoxph` fits.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.svycoxph <- function(
  fit,
  vcov = "survey-Taylor",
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
  .check_survey_available()
  df <- .design_model_df(fit)
  coefs <- .svycoxph_coefs(fit, ci_level = ci_level, df = df)
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "t"
  )
  # RMST / risk-difference rows, NULL when none is requested.
  estimands <- .svycoxph_estimand_rows(
    fit,
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n
  )
  coefs <- .estimand_bind(coefs, estimands, fit)
  info <- .svycoxph_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    df = df
  )
  if (!is.null(estimands)) {
    info$extras$survival_estimands <- .estimand_extras(estimands)
  }

  ex <- .apply_exp_to_survival_frame(coefs, info, exponentiate)
  frame <- new_regression_frame(ex$coefs, ex$info, fit)
  # Observed event counts per level ("n_events" column), the unweighted
  # robustness figure the field convention asks for beside a weighted
  # estimate. Right-censored single-record responses only: a
  # counting-process response has no per-subject indicator.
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


# ---- Internal helpers -----------------------------------------------------

# Absolute survival estimands (RMST difference, risk difference) under a
# sampling design. The estimates are those of a coxph with the weights of
# the design: the g-computation runs on that coxph, because survey has no
# survfit() method for a svycoxph. The bootstrap of a coxph draws rows and
# ignores the strata and clusters of the design (a contrast between
# clusters had half its standard error in a simulation of 2026-12-28), so
# the variance is the design's own replication: the replicate weights the
# design has, or the jackknife of the primary sampling units of
# survey::as.svrepdesign(), one refit per unit and `boot_n` of them at
# most. The rescaled bootstrap is not offered beyond: with 200 replicates
# of 300 units, the intervals of a continuous covariate covered 92 % in
# the simulation where the jackknife was within 93-97 %. Tests on t, at
# survey::degf().
.svycoxph_estimand_rows <- function(
  fit,
  model_id,
  show_columns,
  tau,
  at_time,
  ci_level,
  boot_n
) {
  if (!any(.ESTIMAND_TOKENS %in% show_columns)) {
    return(NULL)
  }
  des <- .svycoxph_estimand_design(fit, model_id)
  # One row of `data` per row of the fit, with the weights the fit used.
  data <- des$variables
  w <- as.numeric(fit$weights %||% rep(1, nrow(data)))
  data[[.ESTIMAND_W]] <- w
  refit <- function(fit, d) {
    .coxph_refit_on(
      stats::formula(fit),
      d,
      d[[.ESTIMAND_W]],
      ties = fit$method
    )
  }
  twin <- tryCatch(
    .keep_fit_contrasts(refit(fit, data)),
    error = function(e) e
  )
  # The linear predictors, up to the constant they are centered by, and not
  # the coefficients: those go by the coding of the factors, which an option
  # changed since the fit gives the twin otherwise.
  centered <- function(f) f$linear.predictors - mean(f$linear.predictors)
  same <- !inherits(twin, "error") &&
    isTRUE(all.equal(
      unname(centered(twin)),
      unname(centered(fit)),
      tolerance = 1e-6
    ))
  if (!same) {
    .estimand_abort_rows(paste0(
      "The Cox model of the rows of the design does not have the ",
      "linear predictors of the fit."
    ))
  }
  .survival_estimand_rows(
    twin,
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n,
    df = survey::degf(des),
    gates_fn = .coxph_estimand_gates,
    data_fn = function(fit) .drop_contrasts(data),
    points_fn = .coxph_estimand_points,
    refit_fn = refit,
    replicates_fn = function() {
      .svycoxph_replicates(fit, w, boot_n, model_id)
    }
  )
}

# The design on the rows of the fit, or the refusal of one whose variance
# has no replication here.
.svycoxph_estimand_design <- function(fit, model_id) {
  des <- fit$survey.design
  if (inherits(des, c("twophase", "twophase2", "pps"))) {
    .svycoxph_abort_estimands(
      model_id,
      if (inherits(des, "pps")) {
        "a design with unequal probabilities given by `pps`"
      } else {
        "a two-phase design"
      },
      "survey has no replicate weights for such a design."
    )
  }
  if (!inherits(des, "svyrep.design") && !is.null(des$postStrata)) {
    .svycoxph_abort_estimands(
      model_id,
      "a calibrated or post-stratified design",
      paste0(
        "Replicate weights must be calibrated themselves: build the ",
        "replicate design first, calibrate it, and refit."
      )
    )
  }
  n <- .design_fit_n_obs(fit)
  out <- .design_analytic(fit, n)
  if (is.null(out) || !identical(nrow(out$variables), n)) {
    .estimand_abort_rows("The rows of the design are not those of the fit.")
  }
  out
}

.svycoxph_abort_estimands <- function(model_id, what, why) {
  spicy_abort(
    c(
      sprintf(
        "RMST / risk-difference columns are not available for a `svycoxph` fit on %s%s.",
        what,
        .estimand_model_suffix(model_id)
      ),
      "i" = why
    ),
    class = "spicy_unsupported"
  )
}

# The replicate weights of the design of a fit, on the scale of the weights
# `w` of the fit, with what the variance of a replicated estimate needs.
# The design is replicated before the rows with a missing value are
# dropped, so that a primary sampling unit without a complete row still
# counts as one.
.svycoxph_replicates <- function(fit, w, boot_n, model_id) {
  des <- fit$survey.design
  keep <- if (nrow(des) == length(w)) {
    seq_along(w)
  } else {
    -as.integer(stats::na.action(fit))
  }
  if (!inherits(des, "svyrep.design")) {
    n_psu <- length(unique(des$cluster[[1L]]))
    if (n_psu > boot_n) {
      .svycoxph_abort_estimands(
        model_id,
        sprintf(
          "a design with %d primary sampling units, more than `boot_n` (%d)",
          n_psu,
          as.integer(boot_n)
        ),
        sprintf(
          paste0(
            "Their variance refits the model without each unit in turn: ",
            "set `boot_n = %d` or more, or fit the model on a replicate ",
            "design (`survey::as.svrepdesign()`)."
          ),
          n_psu
        )
      )
    }
    des <- tryCatch(
      survey::as.svrepdesign(des),
      error = function(e) {
        .svycoxph_abort_estimands(
          model_id,
          "a design that cannot be replicated",
          conditionMessage(e)
        )
      }
    )
  }
  ratio <- stats::weights(des, "analysis") / stats::weights(des, "sampling")
  list(
    weights = as.matrix(ratio)[keep, , drop = FALSE] * w,
    type = des$type,
    bootstrap = grepl("bootstrap", des$type %||% ""),
    scale = des$scale,
    rscales = des$rscales,
    mse = des$mse
  )
}


# Build the coefs tibble for a svycoxph / svrepcoxph fit. No intercept
# (the baseline hazard absorbs it), Wald-t at the design's residual
# degrees of freedom.
.svycoxph_coefs <- function(fit, ci_level, df) {
  # A model without a predictor (`y ~ 1`) has no coefficient row: the
  # empty frame of the schema, read by the empty-table guard of
  # table_regression() through `extras$no_coefficients`.
  if (length(stats::coef(fit)) == 0L) {
    return(.empty_coefs_frame())
  }
  est <- stats::coef(fit)
  nm <- names(est)
  # stats::vcov(fit) IS the design-based ("robust se") matrix -- the
  # column summary() labels `robust se`, not `se(coef)`. Read here rather
  # than from summary(), which prints the design as a side effect and
  # whose p-value column is a z.
  se <- unname(sqrt(diag(as.matrix(stats::vcov(fit)))))
  est <- unname(est)

  stat <- est / se
  p_value <- 2 * stats::pt(-abs(stat), df = df)
  crit <- stats::qt(0.5 + ci_level / 2, df = df)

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
    df = rep(df, length(nm)),
    statistic = stat,
    p_value = p_value,
    ci_lower = est - crit * se,
    ci_upper = est + crit * se,
    test_type = rep("t", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .survival_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Build the info list for a svycoxph / svrepcoxph fit.
.svycoxph_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  df
) {
  dv <- tryCatch(.fit_dv(fit), error = function(e) {
    all.vars(stats::formula(fit))[1L] # nocov
  })

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # fit$n is the subject count; nobs() would be the number of EVENTS.
  n_obs <- .design_fit_n_obs(fit)
  n_events <- as.integer(fit$nevent %||% NA_integer_)

  # Every likelihood-derived statistic is absent, and the two survey does
  # compute are not usable: deviance() is a likelihood-ratio statistic
  # with the sign inverted on one engine and a bare 0 on the other, and
  # logLik() returns NA (df = 3) on the replicate engine while erroring
  # on the linearized one. They are posted as NA in the FRAME, not merely
  # left out of the default token set, so an explicit `show_fit_stats`
  # cannot republish them.
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = n_obs,
    weighted_nobs = .design_weighted_n(fit, n_obs),
    n_events = n_events,
    # Harrell's C, the `concordance` row (also in the footer, below).
    concordance = .svycoxph_concordance(fit)$c %||% NA_real_,
    # Its standard error, for glance() (`std.error.concordance`).
    concordance_se = .svycoxph_concordance(fit)$se %||% NA_real_
  )

  # AME is refused on the same ground as for a plain Cox fit: a
  # proportional-hazards model has no natural response scale to average a
  # marginal effect on. (marginaleffects also recurses without end on
  # this class, which is a separate matter -- the refusal stands even
  # once that is fixed.) The RMST and risk differences replace it, as for
  # coxph; see .svycoxph_estimand_rows().
  supports <- list(
    ame = FALSE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = FALSE,
    exponentiate = TRUE,
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = fit_stats$weighted_nobs,
    title_prefix = "Survey-weighted Cox proportional hazards regression",
    # A model without a predictor: read by the empty-table guard of
    # table_regression().
    no_coefficients = length(stats::coef(fit)) == 0L,
    exp_applied = FALSE,
    exp_header = NA_character_,
    n_events = n_events,
    # Read off the fit, never through summary(): survey's method prints
    # the design on every access.
    concordance = .svycoxph_concordance(fit),
    # Footer disclosure: the sampling scheme, read off the ANALYTIC
    # design, and the degrees of freedom the table's own tests use.
    design_meta = .design_meta_or_null(.design_analytic(fit, n_obs)),
    design_degf_resid = df
  )

  list(
    class = "svycoxph",
    family = list(family = "cox", link = "log"),
    dv = dv,
    dv_label = dv,
    n_obs = n_obs,
    n_groups = NULL,
    weights_kind = "sampling",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% .design_vcov_label(fit),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Harrell's C and its standard error, from the fit's own `concordance`
# component (named entries "concordance" and "std"). Both engines carry
# it; summary() would give the same two numbers and print the design on
# the way.
.svycoxph_concordance <- function(fit) {
  cc <- fit$concordance
  if (is.null(cc) || !is.numeric(cc) || is.null(names(cc))) {
    return(NULL) # nocov
  }
  # `[[` on a named ATOMIC vector whose name is absent throws
  # "subscript out of bounds"; it does not return NULL, so `%||%` has
  # nothing to substitute and cannot intercept it. The `is.null(names())`
  # test above only covers a vector with no names at all -- a vector
  # named but missing one of the two entries would have reached
  # as_regression_frame() as an exception. Each name is asked for by
  # membership instead.
  pick <- function(nm) {
    if (nm %in% names(cc)) unname(cc[[nm]]) else NA_real_
  }
  c_stat <- pick("concordance")
  if (!is.finite(c_stat)) {
    return(NULL)
  }
  se <- pick("std")
  list(c = c_stat, se = if (is.finite(se)) se else NA_real_)
}
