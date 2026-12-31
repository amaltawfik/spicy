# ---------------------------------------------------------------------------
# as_regression_frame.lm() / .glm() methods.
#
# Strangler-fig wrappers around the extract_lm_phase1() pipeline, which is
# now reached ONLY through them: these methods are the live path, and
# extract_lm_phase1() is their extraction engine rather than a parallel
# pipeline production code can route through (see .legacy_to_frame()
# below, and the orchestrator, which builds frames and nothing else).
#
# Design: dev/design_as_regression_frame.md (single source of truth).
# Q2 settled: this generic stays internal throughout the 0.x cycle. The
# methods carry @export only to register the S3method() dispatch entry;
# the method names are NOT user-visible.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `lm` fits.
#'
#' Thin wrapper around `extract_lm_phase1()` that reshapes the legacy
#' long-format extractor output into the standardized `{coefs, info}`
#' frame documented in `dev/design_as_regression_frame.md`.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.lm <- function(
  fit,
  vcov = "classical",
  vcov_label = NULL,
  cluster = NULL,
  boot_n = 1000L,
  ci_level = 0.95,
  ci_method = "wald",
  standardized = "none",
  exponentiate = FALSE,
  show_columns = c("b", "se", "ci", "p"),
  show_fit_stats = c("nobs", "r2", "adj_r2"),
  use_ame_satterthwaite = FALSE,
  cluster_name = NULL,
  model_id = "M1",
  ...
) {
  .refuse_inherited_subclass(fit)
  .refuse_factor_response(fit)
  .require_lm_model_frame(fit)
  # Profile CIs are model-based likelihood quantities (MASS::confint.glm);
  # a robust / resampling vcov takes precedence -- its Wald CIs are used --
  # so only profile under a model-based vcov. Mirrors the polr / clm
  # precedent; previously the profile override applied for ANY vcov_type,
  # silently displaying classical profile CIs next to robust SEs. The
  # orchestrator warns once per table; resolving here keeps
  # info$ci_method truthful (the CI footer and as_structured() consumers
  # see the EFFECTIVE method).
  if (identical(ci_method, "profile") && !.is_model_vcov(vcov)) {
    ci_method <- "wald"
  }

  # `glm` inherits from `lm`, so this method serves both. The reshape
  # picks up class-specific bits (family, supports) by branching on
  # inherits(fit, "glm") below.
  legacy <- extract_lm_phase1(
    fit = fit,
    model_id = model_id,
    vcov_type = vcov,
    cluster = cluster,
    boot_n = boot_n,
    ci_level = ci_level,
    ci_method = ci_method,
    standardized = standardized,
    exponentiate = exponentiate,
    show_columns = show_columns,
    show_fit_stats = show_fit_stats,
    use_ame_satterthwaite = use_ame_satterthwaite,
    cluster_name = cluster_name
  )
  frame <- .legacy_to_frame(
    legacy,
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method
  )
  frame$info$vcov_matrix <- legacy$vcov_matrix
  frame$info <- .record_profile_failure(frame$info, legacy$profile_failed)
  # The Wald F of a robust variance is tested on the df of the coefficients.
  frame <- .align_wald_f_rows(frame, model_id)
  # Outcome event counts (binomial fits; no-op otherwise -- the
  # orchestrator gate errors on frames left without event data).
  if ("n_events" %in% show_columns) {
    frame <- .attach_event_counts(frame, fit)
  }
  frame
}

#' `as_regression_frame()` method for `glm` fits.
#'
#' `glm` inherits from `lm`, so dispatch would normally land on `.lm()`.
#' We register a dedicated method anyway: this makes the support matrix
#' explicit in `methods("as_regression_frame")`, and lets future
#' divergence (e.g. when glm-specific options accumulate) happen without
#' surprise dispatch rewiring.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.glm <- function(fit, ...) {
  as_regression_frame.lm(fit, ...)
}

# A linear model of a factor: lm() only warns, and fits the integer codes
# without residuals; estimatr fits the labels when they are numbers only.
.refuse_factor_response <- function(fit, call = rlang::caller_env()) {
  cls <- class(fit)[1L]
  empty <- cls %in% c("lm_robust", "iv_robust") && all(is.na(fit$coefficients))
  y <- if (cls == "lm" || empty) attr(fit$terms, "dataClasses")[1L]
  if (any(y %in% c("factor", "ordered"))) {
    spicy_abort(
      c(
        sprintf("The response of this `%s` model is a factor.", cls),
        "x" = if (empty) {
          sprintf("`%s()` estimated no coefficient from its labels.", cls)
        } else {
          "`lm()` fitted it on the integer codes of its levels: no standard error, test, or R-squared is defined."
        },
        "i" = if (empty) {
          "Code a factor with two levels 0/1 for a linear probability model."
        } else {
          "For a factor with two levels, fit `glm(family = binomial)`. For more levels, fit `MASS::polr()` or `nnet::multinom()`."
        }
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
}

# The other linear models that fit a factor on its codes, with standard
# errors. glmmTMB counts from 0: two levels are a linear probability model.
.warn_factor_codes <- function(fit) {
  cls <- class(fit)[1L]
  if (cls %in% c("ols", "gls", "rq", "lmrob", "mmrm", "glmmTMB")) {
    y <- tryCatch(stats::model.frame(fit)[[1L]], error = function(e) NULL)
    kind <- c(class(y), attr(fit$terms, "dataClasses")[1L])
    read <- cls == "glmmTMB" &&
      (nlevels(y) == 2L || grepl("nomial|ordinal", stats::family(fit)$family))
    if (any(kind %in% c("factor", "ordered")) && !read) {
      spicy_warn(
        c(
          sprintf("The response of this `%s` model is a factor.", cls),
          "i" = "The model was fitted on the integer codes of its levels: the coefficients are in units of those codes.",
          "i" = "For a factor with two levels, fit a linear model of a 0/1 variable or `glm(family = binomial)`. For more levels, fit `MASS::polr()` or `nnet::multinom()`."
        ),
        class = "spicy_caveat"
      )
    }
  }
}

# A fit without its model frame (`lm(..., model = FALSE)`) rebuilds it
# from the data its call names: data that no longer exists, or that no
# longer gives the fit back, is refused here, with what to do, instead of
# the base error of model.frame().
.require_lm_model_frame <- function(fit, call = rlang::caller_env()) {
  if (!is.null(fit$model)) {
    return(invisible(NULL))
  }
  ok <- tryCatch(
    {
      stats::model.frame(fit)
      TRUE
    },
    error = function(e) conditionMessage(e)
  )
  if (isTRUE(ok) && .lm_frame_gives_fit(fit)) {
    return(invisible(NULL))
  }
  data_name <- .call_data_text(stats::getCall(fit))
  spicy_abort(
    c(
      sprintf(
        if (isTRUE(ok)) {
          "The `%s` model has no model frame, and its data `%s` are no longer those it was fitted on."
        } else {
          "The `%s` model has no model frame, and its data `%s` cannot be read."
        },
        class(fit)[1L],
        data_name
      ),
      "x" = if (!isTRUE(ok)) ok,
      "i" = paste0(
        "Refit it with its model frame (`model = TRUE`, the default), or ",
        "keep its data where the model was fitted."
      )
    ),
    class = "spicy_invalid_data",
    call = call
  )
}


# An lm made with `model = FALSE`, with the model frame R rebuilds from its
# data when these give the fit back. Rebuilt once: each time, R warns that a
# factor of the data loses the contrasts set on it, which the design takes
# from the fit. .require_lm_model_frame() refuses the other data.
.lm_with_frame <- function(fit) {
  if (!identical(class(fit), "lm") || !is.null(fit$model)) {
    return(fit)
  }
  own <- fit
  own$model <- tryCatch(
    .without_contrasts_dropped(stats::model.frame(fit)),
    error = function(e) NULL
  )
  if (.lm_frame_gives_fit(own)) own else fit
}


# Does the model frame an lm or a glm rebuilds hold the response and the
# predictors of the fit? Both sides are divided by the size of what they are
# made of: all.equal() compares absolute differences below its tolerance, and
# would take any data for those of a variable of small values.
.lm_frame_gives_fit <- function(fit) {
  same <- function(a, b, size) {
    size <- mean(size)
    isTRUE(all.equal(
      as.numeric(a) / size,
      as.numeric(b) / size,
      tolerance = 1e-6
    ))
  }
  tryCatch(
    {
      mf <- stats::model.frame(fit)
      b <- stats::coef(fit)
      b <- b[!is.na(b)]
      X <- stats::model.matrix(fit)[, names(b), drop = FALSE]
      off <- stats::model.offset(mf) %||% 0
      eta <- X %*% b + off
      y <- stats::model.response(mf)
      # The terms, and the response for an lm, whose fitted values are rounded
      # at its size: those of a centered response can all be about 0.
      size <- abs(X) %*% abs(b) + abs(off)
      if (!inherits(fit, "glm") && is.numeric(y)) {
        size <- size + abs(y)
      }
      # For a numeric response alone: the residuals lm() gives a factor are
      # a factor.
      held <- function() {
        if (inherits(fit, "glm")) {
          fit$y %||% y
        } else {
          fit$fitted.values + fit$residuals
        }
      }
      same(eta, fit$linear.predictors %||% fit$fitted.values, size) &&
        (!is.numeric(y) || is.matrix(y) || same(y, held(), abs(y)))
    },
    error = function(e) TRUE
  )
}


# ---- Reshape: legacy extractor output -> standardized frame ---------------

# Takes the list returned by extract_lm_phase1() plus the original fit
# object and returns a list(coefs = <tibble>, info = <list>) carrying the
# two required attributes (spicy_frame_version, fit). The schema is
# documented in dev/design_as_regression_frame.md sections 3-4.
#
# The reshape preserves every legacy field; renamed columns map to the
# documented schema names, and unmapped legacy fields stay accessible via
# the existing accessor code (info$fit_stats is permissive on additional
# fields). Sub-step 4 will trim what is genuinely unused once downstream
# consumers all read from the frame.
.legacy_to_frame <- function(
  legacy,
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method
) {
  coefs <- .reshape_coefs(legacy$coefs)
  info <- .build_info(
    legacy,
    fit,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method
  )

  new_regression_frame(coefs, info, fit)
}


# Internal: reshape the legacy long-format coefs data.frame into the
# standardized coefs tibble.
#
# Legacy columns and their schema targets:
#   model_id        -> dropped (renderer concern, not part of frame)
#   outcome         -> dropped (lives in info$dv)
#   term            -> term
#   estimate_type   -> estimate_type (already "B" / "beta" / "ame")
#   estimate        -> estimate
#   se              -> std_error (renamed)
#   ci_low          -> ci_lower  (renamed)
#   ci_high         -> ci_upper  (renamed)
#   statistic       -> statistic
#   df              -> df
#   df_residual     -> df_residual (the second df of an F)
#   p_value         -> p_value
#   test_type       -> dropped (not in schema; legacy footer concern)
#   is_singular     -> dropped (legacy renderer marker)
#   is_intercept    -> dropped (derivable: term == "(Intercept)")
#   is_reference    -> is_ref   (renamed)
#   factor_term     -> parent_var (fallback to term when NA)
#   factor_level    -> label      (fallback to term when NA)
#   factor_level_pos -> factor_level_pos
.reshape_coefs <- function(legacy_coefs) {
  # Empty fit edge case (no coefficients): return a zero-row data.frame
  # with the required schema columns. Validator catches missing columns,
  # not empty data.
  if (nrow(legacy_coefs) == 0L) {
    return(.empty_coefs_frame())
  }

  parent_var <- ifelse(
    is.na(legacy_coefs$factor_term),
    legacy_coefs$term,
    legacy_coefs$factor_term
  )
  label <- ifelse(
    is.na(legacy_coefs$factor_level),
    legacy_coefs$term,
    legacy_coefs$factor_level
  )

  out <- data.frame(
    term = legacy_coefs$term,
    parent_var = parent_var,
    label = label,
    factor_level_pos = as.integer(legacy_coefs$factor_level_pos),
    is_ref = as.logical(legacy_coefs$is_reference),
    estimate_type = legacy_coefs$estimate_type,
    estimate = as.numeric(legacy_coefs$estimate),
    std_error = as.numeric(legacy_coefs$se),
    df = as.numeric(legacy_coefs$df),
    df_residual = as.numeric(legacy_coefs$df_residual),
    statistic = as.numeric(legacy_coefs$statistic),
    p_value = as.numeric(legacy_coefs$p_value),
    ci_lower = as.numeric(legacy_coefs$ci_low),
    ci_upper = as.numeric(legacy_coefs$ci_high),
    # Per-row test_type: "t" for lm, "t" or "z" for glm as its summary()
    # reports, on the B, beta and AME rows; NA for reference, singular
    # and partial rows. Read by broom::tidy.spicy_regression_table and
    # downstream consumers; preserved as a string column.
    test_type = as.character(legacy_coefs$test_type),
    stringsAsFactors = FALSE
  )
  # The model term of a term-level test row (extract_partial_effect_rows()).
  out$model_term <- legacy_coefs[["model_term"]]
  # m1: an aliased (perfectly collinear) predictor has an NA coefficient and an
  # en-dashed B row, but its AME comes back as a finite 0 -- a misleading
  # "0.00". Mirror the B-row NA so the AME cell en-dashes identically (the
  # frame path does the same in .attach_ame_to_frame_coefs()).
  aliased <- .aliased_coef_terms(out)
  if (length(aliased)) {
    hit <- out$estimate_type == "ame" & out$term %in% aliased
    if (any(hit)) {
      for (col in c(
        "estimate",
        "std_error",
        "ci_lower",
        "ci_upper",
        "statistic",
        "p_value"
      )) {
        out[[col]][hit] <- NA_real_
      }
    }
  }
  out
}


# Internal: zero-row coefs frame with the schema columns. Used for fits
# with no coefficients (degenerate but valid input).
.empty_coefs_frame <- function() {
  data.frame(
    term = character(0),
    parent_var = character(0),
    label = character(0),
    factor_level_pos = integer(0),
    is_ref = logical(0),
    estimate_type = character(0),
    estimate = numeric(0),
    std_error = numeric(0),
    df = numeric(0),
    statistic = numeric(0),
    p_value = numeric(0),
    ci_lower = numeric(0),
    ci_upper = numeric(0),
    test_type = character(0),
    stringsAsFactors = FALSE
  )
}


# Internal: build the info list from the legacy extractor output + fit.
#
# Captures every field the downstream renderers (title, footer, body) read
# from the legacy extract list. Schema-level fields go into `info` proper
# (class, family, dv, n_obs, weights_kind, vcov_*, ci_*, supports,
# fit_stats); class-specific oddities that the FOOTER reads case-by-case
# go into `info$extras` per Q5 (cluster_name, exp_applied, exp_header,
# use_ame_satterthwaite, singular_terms, weighted_n, title_prefix). This
# keeps the schema minimal while preserving every byte the footer
# renderer needs. The frame is now what the renderers read: the legacy
# extract shape and its `.frame_to_legacy_extract()` adapter are gone.
.build_info <- function(
  legacy,
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method
) {
  is_glm <- inherits(fit, "glm")
  family <- .family_info(fit)
  weights_kind <- .weights_kind_from_fit(fit)
  supports <- if (is_glm) .glm_supports() else .lm_supports()

  # Build fit_stats list from the legacy single-row data.frame. The legacy
  # frame ships about 18 fields (nobs, r2, adj_r2, aic, AICc, BIC, sigma,
  # rmse, omega2, f2, pseudo_r2_*, deviance, df_residual, weighted_nobs).
  # The validator requires only `nobs`; the rest are additive and survive
  # the schema unchanged, and the renderers read them by those same keys.
  fit_stats <- as.list(legacy$fit_stats)
  fit_stats$model_id <- NULL # bookkeeping, not data
  fit_stats$outcome <- NULL # lives in info$dv

  # Provide the design-doc-documented schema field names AS aliases on
  # top of the legacy names. Sub-step 4 will pick one canonical naming
  # once downstream consumers migrate; for now, ship both so the renderer
  # can keep reading legacy keys while new tests can target the schema
  # keys.
  if (!is.null(fit_stats$r2)) {
    fit_stats$r_squared <- fit_stats$r2
  }
  if (!is.null(fit_stats$adj_r2)) {
    fit_stats$adj_r_squared <- fit_stats$adj_r2
  }
  if (!is.null(fit_stats$AIC)) {
    fit_stats$aic <- fit_stats$AIC
  }
  if (!is.null(fit_stats$BIC)) {
    fit_stats$bic <- fit_stats$BIC
  }
  # log_lik is not in the legacy fit_stats; derive directly from the fit.
  fit_stats$log_lik <- as.numeric(stats::logLik(fit))

  # pseudo_r2 schema field collapses the three legacy pseudo-R^2 values
  # into a single list keyed by method. NULL for lm.
  fit_stats$pseudo_r2 <- if (is_glm) {
    list(
      mcfadden = fit_stats$pseudo_r2_mcfadden,
      nagelkerke = fit_stats$pseudo_r2_nagelkerke,
      tjur = fit_stats$pseudo_r2_tjur
    )
  } else {
    NULL
  }

  # Extras vocabulary (sub-step 3): every field the legacy extract carried
  # that the footer / title renderer reads case-by-case. Documented here
  # so future per-class methods (lmer, glmer, svyglm, ...) know which
  # extras keys to populate for parity with the existing renderers.
  extras <- list(
    cluster_name = legacy$cluster_name,
    use_ame_satterthwaite = isTRUE(legacy$use_ame_satterthwaite),
    has_singular = isTRUE(legacy$has_singular),
    singular_terms = legacy$singular_terms %||% character(0),
    weighted_n = legacy$weighted_n %||% NA_real_,
    # extract_lm_phase1() always sets it: "Linear regression" or the glm
    # title of the family (spicy_glm_title_prefix(), never NULL).
    title_prefix = legacy$title_prefix,
    exp_applied = isTRUE(legacy$exp_applied),
    exp_header = legacy$exp_header %||% NA_character_,
    boot_n_valid = legacy$boot_n_valid %||% NA_integer_,
    standardized_used = legacy$standardized_used %||% NA_character_,
    standardized_outcome = legacy$standardized_outcome %||% NA,
    partial_chi2_test = legacy$partial_chi2_test,
    partial_f_test = legacy$partial_f_test
  )

  list(
    class = class(fit)[1],
    family = family,
    dv = legacy$outcome,
    dv_label = legacy$outcome_label,
    n_obs = as.integer(legacy$nobs),
    n_groups = NULL,
    weights_kind = weights_kind,
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||%
      .vcov_label_from_kind(vcov_kind, is_glm, extras),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Helper: legacy `fit_stats` is a single-row data.frame. The frame stores
# it as a list. Round-trip: rebuild the data.frame structure by selecting
# only the legacy-named scalar fields (drop the schema aliases and the
# pseudo_r2 nested list we added in `.build_info()`).
.compact_fit_stats_for_legacy <- function(
  fs,
  model_id,
  outcome,
  icc = NA_real_,
  n_groups = NULL
) {
  # Order matches the original `extract_fit_stats()` return, with the
  # nested-LRT change tokens appended at the end (Phase 0c C3:
  # attach_nested_stats_to_frames() injects these into fs BEFORE
  # compaction, so they are carried through to the legacy-shaped
  # fit-stats data.frame that align_frames() hands the body builder).
  # The schema since Phase 1 uses new field names (r_squared,
  # adj_r_squared, log_lik, ...) but this function normalizes BOTH
  # legacy (`r2`, `adj_r2`, ...) and new-schema field names to the
  # single legacy shape the body builder consumes.
  out <- list(
    model_id = model_id,
    outcome = outcome,
    nobs = .scalar_or_na(fs[["nobs"]]),
    n_events = .scalar_or_na(fs[["n_events"]]),
    weighted_nobs = .scalar_or_na(fs[["weighted_nobs"]]),
    r2 = .scalar_or_na(fs[["r2"]] %||% fs[["r_squared"]]),
    adj_r2 = .scalar_or_na(fs[["adj_r2"]] %||% fs[["adj_r_squared"]]),
    omega2 = .scalar_or_na(fs[["omega2"]]),
    # The robust R-squared pair of an lmrob fit (summary.lmrob()).
    r2_robust = .scalar_or_na(fs[["r2_robust"]]),
    adj_r2_robust = .scalar_or_na(fs[["adj_r2_robust"]]),
    pseudo_r2_mcfadden = .scalar_or_na(fs[["pseudo_r2_mcfadden"]]),
    theta = .scalar_or_na(fs[["theta"]]),
    alpha = .scalar_or_na(fs[["alpha"]]),
    delta = .scalar_or_na(fs[["delta"]]),
    phi = .scalar_or_na(fs[["phi"]]),
    nu = .scalar_or_na(fs[["nu"]]),
    r2_bayes = .scalar_or_na(fs[["r2_bayes"]]),
    elpd_loo = .scalar_or_na(fs[["elpd_loo"]]),
    looic = .scalar_or_na(fs[["looic"]]),
    waic = .scalar_or_na(fs[["waic"]]),
    # GEE (geepack::geeglm): quasi-likelihood information criteria,
    # scale (dispersion) parameter, largest cluster.
    qic = .scalar_or_na(fs[["qic"]]),
    qicu = .scalar_or_na(fs[["qicu"]]),
    scale = .scalar_or_na(fs[["scale"]]),
    max_cluster_size = .scalar_or_na(fs[["max_cluster_size"]]),
    pseudo_r2_nagelkerke = .scalar_or_na(fs[["pseudo_r2_nagelkerke"]]),
    pseudo_r2_tjur = .scalar_or_na(fs[["pseudo_r2_tjur"]]),
    pseudo_r2_ferrari = .scalar_or_na(fs[["pseudo_r2_ferrari"]]),
    r2_deviance = .scalar_or_na(fs[["r2_deviance"]]),
    # fixest within (FE-partialled) R-squared, stashed in the
    # pseudo_r2 nested list by .fixest_fit_stats().
    within_r2 = .scalar_or_na(
      fs[["within_r2"]] %||%
        fs[["pseudo_r2"]][["within_r2"]]
    ),
    # plm: Stata's between and overall R-squared of a panel model.
    between_r2 = .scalar_or_na(fs[["between_r2"]]),
    overall_r2 = .scalar_or_na(fs[["overall_r2"]]),
    r2_marginal = .scalar_or_na(fs[["r2_marginal"]]),
    r2_conditional = .scalar_or_na(fs[["r2_conditional"]]),
    # Mixed-effects group structure. icc is a numeric scalar rendered
    # as a fit-stat row. n_groups stays in the legacy schema as a
    # placeholder column only: both fit-stat builders render one
    # "Groups (<factor>)" row per grouping factor from the RAW per-model
    # counts in aligned$n_groups_by_model (frame field
    # info$n_groups), never from this compacted shape.
    icc = .scalar_or_na(icc),
    n_groups = NA_character_,
    sigma = .scalar_or_na(fs[["sigma"]]),
    # The outliers of an lmrob fit, by the rule of its summary().
    n_outliers = .scalar_or_na(fs[["n_outliers"]]),
    # Its threshold when not the default 0.1 / n: no row, read by the
    # label of the outliers row only (fit_stat_label()).
    n_outliers_eps = .scalar_or_na(fs[["n_outliers_eps"]]),
    rmse = .scalar_or_na(fs[["rmse"]]),
    f2 = .scalar_or_na(fs[["f2"]]),
    aic = .scalar_or_na(fs[["AIC"]] %||% fs[["aic"]]),
    # Exact lookups throughout: `fs$aicc` matched `aicc_change` on a
    # frame without an AICc and printed the change in the AICc row.
    aicc = .scalar_or_na(
      fs[["AICc"]] %||%
        fs[["aicc"]] %||%
        .aicc_from_ic(
          .scalar_or_na(fs[["aic"]]),
          .scalar_or_na(fs[["bic"]]),
          .scalar_or_na(fs[["log_lik"]]),
          .scalar_or_na(fs[["nobs"]])
        )
    ),
    bic = .scalar_or_na(fs[["BIC"]] %||% fs[["bic"]]),
    deviance = .scalar_or_na(fs[["deviance"]]),
    # stats::logLik() of the fit, the likelihood the AIC row comes from.
    log_lik = .scalar_or_na(fs[["log_lik"]]),
    # Harrell's C of a Cox fit (coxph, svycoxph).
    concordance = .scalar_or_na(fs[["concordance"]]),
    # Its standard error: no row, read by glance() only.
    concordance_se = .scalar_or_na(fs[["concordance_se"]]),
    # survey::svyglm only: the effective number of parameters of the
    # design. NA everywhere else, so the row is dropped unless a design
    # glm is in the table AND the token was asked for.
    eff_p = .scalar_or_na(fs[["eff_p"]]),
    df_residual = .scalar_or_na(fs[["df_residual"]])
  )
  # Nested-LRT change tokens (present only when attach_nested_stats_*
  # ran for this model). Included only when present in `fs` -- this
  # mirrors the legacy extract_fit_stats() shape, which omitted the
  # change columns when nested = FALSE and added them post-hoc when the
  # nested-stats attach ran.
  change_keys <- c(
    "r2_change",
    "adj_r2_change",
    "f_change",
    "f2_change",
    "lrt_change",
    "aic_change",
    "aicc_change",
    "bic_change",
    "deviance_change",
    "p_change",
    # The df of the classical change test, printed after its statistic.
    "change_df1",
    "change_df2",
    # The Wald change test under a non-classical vcov, present only when
    # at least one pair of the hierarchy used it.
    "wald_f_change",
    "wald_chi2_change",
    "wald_df1",
    "wald_df2"
  )
  for (k in change_keys) {
    if (!is.null(fs[[k]])) out[[k]] <- fs[[k]]
  }
  out
}


# Coerce a fit-stats slot to a length-1 numeric scalar. Returns NA_real_
# when the input is NULL, empty (length 0), or non-numeric. Returns
# the first element when length > 1 (defensive; shouldn't happen in
# well-formed schemas but protects the as.data.frame() row-build from
# crashing with "different number of rows"). Used by
# .compact_fit_stats_for_legacy() to normalize the per-class
# variations (e.g. stats::sigma() of an lm_robust fit returned
# numeric(0) before estimatr 2.1.0).
# AICc (Hurvich & Tsai 1989) from the AIC, BIC and log-likelihood a frame
# reports, with the parameters the AIC counts, k = (AIC + 2 logLik) / 2,
# and the n the BIC counts, log n = (BIC + 2 logLik) / k: the count of
# `attr(logLik(fit), "df")` and `stats::nobs()` that the AICc of lm() and
# glm() uses, and that of the twin for a fixest model. `n` serves when the
# BIC is missing. NA when the correction is undefined (n <= k + 1).
.aicc_from_ic <- function(aic, bic, log_lik, n = NA_real_) {
  k <- (aic + 2 * log_lik) / 2
  if (!isTRUE(is.finite(k) && k > 0)) {
    return(NA_real_)
  }
  if (isTRUE(is.finite(bic))) {
    n <- exp((bic + 2 * log_lik) / k)
  }
  if (!isTRUE(n - k - 1 > 0)) {
    return(NA_real_)
  }
  aic + 2 * k * (k + 1) / (n - k - 1)
}

.scalar_or_na <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_real_)
  }
  if (!is.numeric(x) && !is.logical(x)) {
    return(NA_real_)
  }
  as.numeric(x[1L])
}


# ---- Per-class helpers ----------------------------------------------------

# Returns list(family = chr, link = chr) for a fit. For lm we hard-code
# gaussian / identity; for glm we read from fit$family.
.family_info <- function(fit) {
  if (inherits(fit, "glm")) {
    fam <- stats::family(fit)
    list(family = fam$family, link = fam$link)
  } else {
    list(family = "gaussian", link = "identity")
  }
}


# Returns a `weights_kind` value from the design-doc-documented vocabulary
# c("none", "frequency", "sampling", "case") based on whether the fit has
# non-trivial weights.
#
# lm/glm cannot distinguish frequency vs. sampling vs. case weights without
# user metadata, so we default to "case" -- the most common research
# convention (analytic weights in Stata). This is a conservative choice:
# the renderer's variance estimator description will not mis-claim a
# probability-sample interpretation.
.weights_kind_from_fit <- function(fit) {
  w <- tryCatch(stats::weights(fit), error = function(e) NULL)
  if (is.null(w) || length(w) == 0L || length(unique(w)) == 1L) {
    "none"
  } else {
    "case"
  }
}


# The footer label of the variance estimator of an lm / glm fit, in the
# language in force: the derivation of `format_vcov_label_from_frame()`
# for those two classes, through the same registry keys, so that a class
# the lm / glm frame serves under its own name (`MASS::glm.nb()`, whose
# footer reads this label) reads as a glm does, in every language.
# `extras` carries the cluster name and the valid bootstrap replicates
# the label names. An unknown kind falls back to its own name.
.vcov_label_from_kind <- function(vcov_kind, is_glm = FALSE, extras = list()) {
  format_vcov_label_from_frame(list(
    info = list(
      class = if (is_glm) "glm" else "lm",
      vcov_kind = vcov_kind,
      extras = extras
    )
  ))
}


# Capability flags for an `lm` fit. See dev/design_as_regression_frame.md
# section 4 for the schema and section 6 for the per-class rationale.
.lm_supports <- function() {
  list(
    ame = TRUE, # via marginaleffects::avg_slopes()
    partial_effect_size = TRUE, # partial f^2 / eta^2 / omega^2 with NCF CIs
    classical_r2 = TRUE, # R^2 / adj-R^2 well defined for lm
    nested_lrt = TRUE, # nested model comparisons via anova()
    exponentiate = FALSE, # identity link -- nothing to exponentiate
    standardise_refit = TRUE # z-scored refit is class-agnostic for lm
  )
}


# Capability flags for a `glm` fit. partial_effect_size = TRUE for the
# partial chi-square family; classical_r2 is FALSE (use pseudo_r2 instead);
# exponentiate is TRUE because non-identity links produce OR / RR / IRR.
.glm_supports <- function() {
  list(
    ame = TRUE,
    partial_effect_size = TRUE, # partial chi^2 (regression_partial.R)
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE,
    standardise_refit = TRUE
  )
}


# ---- Outcome event counts (show_columns "n_events") ------------------------

# 0/1 event indicator from a binary regression response, or NULL when
# the response is not an ungrouped binary outcome (grouped cbind()
# matrices and proportion responses are refused by the orchestrator
# gate with a clear error). glm convention: for a 2-level factor the
# SECOND level is the event.
.binary_event_indicator <- function(y) {
  if (is.logical(y)) {
    return(as.integer(y))
  }
  if (is.factor(y) && nlevels(y) == 2L) {
    return(as.integer(y == levels(y)[2L]))
  }
  if (is.numeric(y) && is.null(dim(y)) && all(y %in% c(0, 1))) {
    return(as.integer(y))
  }
  NULL
}


# Attach per-row outcome event counts to a frame (show_columns
# "n_events"). Factor-level rows -- reference row included -- carry
# the events and row count OF THAT LEVEL in the fit's own estimation
# sample (STROBE item 16: the data behind the measures of association, per
# category); continuous, intercept, and polynomial-contrast rows
# carry the model totals (gtsummary add_nevent convention). Default
# path derives the 0/1 indicator from a binomial glm response; other
# builders (coxph: the Surv status column) pass `ev` directly. Fits
# without a per-row indicator are left untouched; the
# table_regression() gate then errors.
.attach_event_counts <- function(frame, fit, ev = NULL) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(mf)) {
    return(frame) # nocov
  }
  if (is.null(ev)) {
    fam <- tryCatch(stats::family(fit)$family, error = function(e) "")
    if (!fam %in% c("binomial", "quasibinomial")) {
      return(frame)
    }
    ev <- .binary_event_indicator(stats::model.response(mf))
  }
  if (is.null(ev) || length(ev) != nrow(mf)) {
    return(frame)
  }
  # A row of prior weight 0 is no part of a glm's estimation sample
  # (nobs() leaves it out): it leaves the counts too.
  if (inherits(fit, "glm")) {
    pw <- stats::model.weights(mf)
    if (!is.null(pw) && length(pw) == length(ev)) {
      ev <- ev[pw > 0]
      mf <- mf[pw > 0, , drop = FALSE]
    }
  }
  cf <- frame$coefs
  events <- rep(sum(ev), nrow(cf))
  n_vec <- rep(length(ev), nrow(cf))
  # A non-syntactic factor is keyed backticked, its model-frame column
  # bare.
  names(mf) <- .reg_tick_as_terms(names(mf), fit)
  for (k in seq_len(nrow(cf))) {
    pv <- cf$parent_var[k]
    lv <- cf$label[k]
    if (
      !identical(pv, cf$term[k]) &&
        pv %in% names(mf) &&
        (is.factor(mf[[pv]]) || is.character(mf[[pv]]))
    ) {
      sel <- .level_names(mf[[pv]]) == lv
      if (any(sel)) {
        events[k] <- sum(ev[sel])
        n_vec[k] <- sum(sel)
      }
    }
  }
  cf$events <- events
  cf$events_n <- n_vec
  frame$coefs <- cf
  # The MUTATION boundary. This is the only place five of the frame
  # builders (geeglm, glmmTMB, merMod, coxph, svycoxph) touch their frame
  # after new_regression_frame() returned, so the constructor's check saw
  # a state this one has since replaced. The early returns above hand back
  # the frame untouched and need no re-check.
  validate_regression_frame(frame)
  frame
}
