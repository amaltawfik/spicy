# Per-model long-format extractor for table_regression().
#
# Architecture per dev/table_regression_design.md Section 2 layer 1.
# A single internal function `extract_lm_phase1()` with class-aware
# branches serves lm and glm, since the two paths share most of the
# scaffolding -- only the per-coef inference, fit-stats family, and
# a few transforms differ.
#
# The function name retains the historical `_phase1` suffix for
# call-site compatibility; functionally it covers both lm (Phase 1)
# and glm (Phase 3, including all 5 standardize methods, AME +
# CR2 + Satterthwaite, partial_chi2, exponentiate, profile CI).
# It is reached only through as_regression_frame.lm() / .glm()
# (regression_frame_lm.R); every other class, merMod included, has
# its own method of the S3 generic as_regression_frame()
# (regression_frame.R).
#
# Returns a list with two main components:
#   * `coefs`     -- long-format data.frame, one row per
#                   (term, estimate_type) combination
#   * `fit_stats` -- single-row data.frame with model-level statistics
#                   selected via `show_fit_stats`
# Plus metadata fields consumed by the multi-model alignment,
# rendering, and footer-generation layers.

# ---- Weights: is this fit weighted at all? --------------------------------
#
# The rule is "the fit carries SUPPLIED weights": non-NULL, and not all
# 1. `stats::weights()` returns the PRIOR weights of a glm, which are a
# vector of ones on an unweighted fit -- never NULL -- so a `!is.null()`
# test called every glm weighted and reported its observed count wearing
# the name of a population. On an unweighted `lm()` it returns NULL, so
# `!is.null()` already answered that case correctly.
#
# The rule is deliberately NOT "constant weights are no weights". That
# one is right for the variance label (`.weights_kind_from_fit()`: a
# constant factor does not change the fit) and wrong for a count -- a
# binomial glm weighted by a constant number of trials has a real
# weighted total, and losing it would be losing a true number. The pscl
# frame already applies this same non-NULL-and-not-all-1 rule to the
# same field.
.has_real_weights <- function(weights) {
  !is.null(weights) &&
    length(weights) > 0L &&
    any(weights != 1, na.rm = TRUE)
}

.weighted_n_or_na <- function(weights) {
  # `as.numeric()`, not `sum()` alone: a glm weighted by an integer
  # vector of trials sums to an integer, and the column is documented as
  # a double.
  if (.has_real_weights(weights)) as.numeric(sum(weights)) else NA_real_
}

# ---- Weights of 0 ----------------------------------------------------------
#
# A row of prior weight 0 stays in the model frame without being an
# observation: nobs() of lm and glm leaves it out, and the table of such
# a fit is that of the same model refitted without these rows
# (dev/decisions/2026-12-17-lignes-poids-nuls-effectifs.md).

# The rows of positive weight, a logical vector over `w`; NULL when no
# weight is 0, so that a fit without such rows takes the engine's values
# unchanged.
.positive_weight_rows <- function(w) {
  if (is.null(w) || !any(w == 0, na.rm = TRUE)) {
    return(NULL)
  }
  !is.na(w) & w != 0
}

# The refusal of a fit with rows of prior weight 0 whose table spicy
# cannot make that of the model refitted without them (class
# spicy_unsupported). `n0` rows of weight 0 (no-op at 0), `title` the
# first line, `cause` what counts these rows, after "<n0> <unit>, and ",
# `remedy` the line that says what to do. The fits whose engine counts
# these rows in its estimates take .zw_remedy_refit: dropping the rows
# and refitting gives other estimates, the model's.
.refuse_zero_weights <- function(
  n0,
  title,
  cause,
  remedy = .zw_remedy_refit,
  unit = "row(s) have a prior weight of 0"
) {
  if (n0 == 0L) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(title, "x" = sprintf("%d %s, and %s.", n0, unit, cause), "i" = remedy),
    class = "spicy_unsupported"
  )
}

.zw_remedy_refit <- "Drop the rows of weight 0 from the data and refit the model."

# The cause of a refusal whose engine counts the rows of weight 0 in its
# estimates: `why` says how, in a few words.
.zw_engine_cause <- function(why) {
  paste0(
    "the fit counts them: ",
    why,
    ", and its estimates are not those of the model without these rows"
  )
}

# The number of rows of prior weight 0 in `w`.
.zw_count <- function(w) sum(w == 0, na.rm = TRUE)

# BIC = -2 logLik + df log(n), with `n` the count the table shows.
# stats::BIC() takes the "nobs" attribute of logLik(), which counts the
# rows of weight 0 for glm (stats:::logLik.glm, up to R 4.6: the
# R-devel of December 2026 leaves them out), negbin
# (MASS:::logLik.negbin) and lme4 (nrow of the model frame), where nobs()
# and the AICc do not. With `n` NULL (no weight of 0), or equal to that
# attribute, the value is stats::BIC()'s, on either version of R.
.bic_on_n <- function(fit, n = NULL) {
  if (is.null(n)) {
    return(stats::BIC(fit))
  }
  ll <- stats::logLik(fit)
  if (isTRUE(attr(ll, "nobs") == n)) {
    return(stats::BIC(fit))
  }
  -2 * as.numeric(ll) + attr(ll, "df") * log(n)
}

# The levels of each grouping factor of a mixed fit that hold a row of
# positive weight: lme4::ngrps() and the summary() of glmmTMB count every
# level of the model frame, a group whose rows all weigh 0 included.
.groups_on_rows <- function(flist, pos) {
  vapply(flist, function(f) length(unique(f[pos])), integer(1))
}

# ---- A `subset` the fitting function ignored ------------------------------
#
# logistf(), flic(), flac() and the two-step fits of sampleSelection
# ignore the `subset` of their call: the fit uses every row
# (dev/decisions/2026-12-18-selection-logistf-subset.md).

# The rows of the data of the call of `fit` and those its `subset` keeps:
# the data and the subset evaluated again where the fit evaluated them
# (`env`, the environment of its formula), the subset read as
# model.frame() reads it (a logical vector, a missing value dropping its
# row, or row indices). list(rows = row names of the data, kept =
# logical, logical = whether the subset is a logical vector); NULL when
# the data or the subset cannot be evaluated again or do not have the
# shape the fit saw. Without `data`, the rows are those of a logical
# subset, named 1 to n as in the model frame.
.subset_rows <- function(fit, env) {
  cl <- fit$call
  s <- cl[["subset"]]
  # A formula or terms object always carries an environment: only an
  # object whose formula was stripped of it gets here.
  if (!is.environment(env)) {
    return(NULL) # nocov
  }
  data <- NULL
  if (!is.null(cl$data)) {
    data <- tryCatch(eval(cl$data, env), error = function(e) NULL)
    if (!is.data.frame(data)) {
      return(NULL)
    }
  }
  keep <- tryCatch(eval(s, data, env), error = function(e) NULL)
  n <- if (is.null(data)) length(keep) else nrow(data)
  kept <- if (is.logical(keep) && length(keep) == n) {
    keep & !is.na(keep)
  } else if (is.numeric(keep) && !is.null(data)) {
    tryCatch(
      seq_len(n) %in% seq_len(n)[keep],
      error = function(e) NULL,
      warning = function(w) NULL
    )
  }
  if (is.null(kept)) {
    return(NULL)
  }
  list(
    rows = if (is.null(data)) as.character(seq_len(n)) else rownames(data),
    kept = kept,
    logical = is.logical(keep)
  )
}


# The warning of a fit whose fitting function ignored the `subset` of its
# call (class spicy_ignored_subset, under spicy_caveat: the table reports
# the fit the object holds), once per model, the frame being built once.
# The function ignored `subset` in every case. The one case without a
# warning is the one where the subset, evaluated again, provably drops no
# row of the fit: it keeps every row, or it drops only rows the fit did
# not use (a missing value), read off `used`, the row names of the rows
# of the fit. When the data or the subset can no longer be read, or the
# rows of the fit are no longer rows of the data (changed since the fit),
# the warning says what stays true without them: the fit was made
# without regard to `subset`. Without `used` (no model frame kept),
# `n_used` says at least how many dropped rows the fit holds. The remedy,
# tried: the model fitted on the data filtered first, without `subset`.
.warn_ignored_subset <- function(fit, title, used, n_used, env) {
  cl <- fit$call
  s <- deparse1(cl[["subset"]])
  sr <- .subset_rows(fit, env)
  read <- !is.null(sr) && (is.null(used) || all(used %in% sr$rows))
  if (read) {
    n_in <- if (is.null(used)) {
      n_used - sum(sr$kept)
    } else {
      sum(used %in% sr$rows[!sr$kept])
    }
    if (all(sr$kept) || (!is.null(used) && n_in == 0L)) {
      return(invisible(NULL))
    }
  }
  cause <- if (read && isTRUE(n_in > 0L)) {
    sprintf(
      paste0(
        "Its fitting function ignores `subset`: the fit uses %s%d row(s) ",
        "that `subset = %s` drops (n = %d)."
      ),
      if (is.null(used)) "at least " else "",
      as.integer(n_in),
      s,
      as.integer(n_used)
    )
  } else {
    sprintf(
      paste0(
        "Its fitting function ignores `subset`: the fit was made on the ",
        "rows of its data without regard to `subset = %s` (n = %d)."
      ),
      s,
      as.integer(n_used)
    )
  }
  named <- .call_data_text(cl)
  remedy <- if (is.null(cl$data)) {
    "Fit the model on the rows `subset` keeps, without `subset`."
  } else if (read) {
    sprintf(
      "Filter the data before fitting, without `subset`: `data = %s`.",
      if (sr$logical) {
        sprintf("subset(%s, %s)", named, s)
      } else {
        sprintf("%s[%s, ]", named, s)
      }
    )
  } else {
    "Filter the data before fitting, without `subset`."
  }
  spicy_warn(
    c(title, "x" = cause, "i" = remedy),
    class = c("spicy_ignored_subset", "spicy_caveat")
  )
  invisible(NULL)
}


# ---- Public-internal entry point ------------------------------------------

extract_lm_phase1 <- function(
  fit,
  model_id,
  vcov_type = "classical",
  cluster = NULL,
  boot_n = 1000L,
  ci_level = 0.95,
  ci_method = "wald",
  standardized = "none",
  exponentiate = FALSE,
  show_columns = c("b", "se", "ci", "p"),
  show_fit_stats = c("nobs", "r2", "adj_r2"),
  use_ame_satterthwaite = FALSE,
  cluster_name = NULL
) {
  outcome <- .fit_dv(fit)
  # The outcome's `label` attribute, set by `labelled::var_label()` /
  # haven import / SPSS labels, else the variable name. The table shows
  # it only when `labels` reads the attributes (decision 54,
  # `.reg_variable_labels()`).
  outcome_label <- tryCatch(
    {
      mr <- stats::model.response(stats::model.frame(fit))
      lab <- attr(mr, "label")
      if (is.character(lab) && length(lab) == 1L && nzchar(lab)) {
        lab
      } else {
        outcome
      }
    },
    error = function(e) outcome
  )
  weights <- stats::weights(fit)

  # ---- vcov computation (reuse R/lm_compute.R) ----------------------------
  vc <- compute_model_vcov(
    fit,
    type = vcov_type,
    cluster = cluster,
    weights = weights,
    boot_n = boot_n
  )

  # ---- Per-coefficient B inference ----------------------------------------
  coefs_B <- build_b_rows(
    fit = fit,
    vc = vc,
    vcov_type = vcov_type,
    cluster = cluster,
    ci_level = ci_level,
    model_id = model_id,
    outcome = outcome,
    ci_method = ci_method
  )

  # ---- Reference-level placeholder rows (Q5 en-dash) ----------------------
  beta_requested <- !identical(standardized, "none")
  ref_rows <- build_reference_rows(
    fit = fit,
    model_id = model_id,
    outcome = outcome,
    beta_requested = beta_requested
  )
  coefs_long <- rbind(coefs_B, ref_rows)

  # ---- Standardized beta rows (Step 4) ---------------------------------------
  standardized_used <- NA_character_
  standardized_outcome <- NA
  if (!identical(standardized, "none")) {
    beta_rows <- extract_beta_rows(
      fit = fit,
      standardized = standardized,
      vcov_type = vcov_type,
      cluster = cluster,
      ci_level = ci_level,
      weights = weights,
      boot_n = boot_n,
      model_id = model_id,
      outcome = outcome
    )
    standardized_used <- attr(beta_rows, "used_method") %||% standardized
    standardized_outcome <- attr(beta_rows, "standardized_outcome")
    # The test of a beta is that of its coefficient.
    b_test <- coefs_B$test_type[match(beta_rows$term, coefs_B$term)]
    beta_rows$test_type[!is.na(beta_rows$statistic)] <-
      b_test[!is.na(beta_rows$statistic)]
    coefs_long <- rbind(coefs_long, beta_rows)
  }

  # ---- Exponentiate B / beta rows for response-scale display --------------
  # Only meaningful for glm with non-identity link. The transform is
  # applied here so AME / partial rows (which follow) are unaffected
  # -- AME is already on response scale by construction.
  is_glm <- inherits(fit, "glm")
  family_info <- if (is_glm) spicy_glm_family_info(fit) else NULL
  exp_applied <- isTRUE(exponentiate) &&
    is_glm &&
    !identical(family_info$link, "identity")
  if (exp_applied) {
    # Link gate (G1): probit / cauchit / inverse / ... hard error.
    .assert_exp_link_ok(
      family_info$family,
      family_info$link,
      model_id = model_id
    )
    coefs_long <- apply_exponentiate_to_coefs(coefs_long)
  }

  # ---- AME rows (Step 5) --------------------------------------------------
  # Trigger the AME extraction if ANY token of the AME family is in
  # show_columns. Previously this was gated on `"ame"` only, which
  # silently dropped the AME extraction when the user asked for just
  # `ame_ci` / `ame_p` / `ame_se` (a legitimate compact-table choice):
  # the columns appeared in the header (col_spec validates them) but
  # were empty. After `expand_show_columns()`, the group token
  # `"all_ame"` is already expanded to the atomic set, so we only need
  # to check the atomic tokens here.
  # The note names Satterthwaite for this model only when its AME rows
  # took those df (extract_ame_rows() marks them).
  ame_satt_used <- FALSE
  if (any(.AME_COLUMN_TOKENS %in% show_columns)) {
    ame_rows <- extract_ame_rows(
      fit = fit,
      vc = vc,
      vcov_type = vcov_type,
      cluster = cluster,
      ci_level = ci_level,
      use_ame_satterthwaite = use_ame_satterthwaite,
      model_id = model_id,
      outcome = outcome
    )
    ame_satt_used <- isTRUE(attr(ame_rows, "ame_satterthwaite"))
    if (nrow(ame_rows) > 0L) {
      own <- which(is.na(ame_rows$factor_term))
      ame_rows <- .ame_on_coef_rows(ame_rows, own, fit, coefs_long)
      coefs_long <- rbind(
        coefs_long,
        .ame_contrast_references(ame_rows, fit)
      )
    }
  }

  # ---- Partial effect-size rows (Step 6 + Phase 3 Step 3) ----------------
  # Under a robust variance the term-level tests are its Wald tests; so
  # are they for a bias-reduced fit, which has no likelihood ratio
  # (R/regression_frame_brglm2.R).
  partial_wald <- !.is_model_vcov(vcov_type) || .is_bias_reduced(fit)
  # The term-level test the fit carries.
  partial_test <- if (!inherits(fit, "glm")) {
    "partial_f"
  } else if (suppressWarnings(has_estimated_dispersion(fit))) {
    "partial_f"
  } else {
    "partial_chi2"
  }
  if (any(.PARTIAL_ES_TOKENS %in% show_columns)) {
    partial_rows <- extract_partial_effect_rows(
      fit = fit,
      ci_level = ci_level,
      show_columns = show_columns,
      model_id = model_id,
      outcome = outcome,
      vcov_matrix = if (partial_wald) vc
    )
    if (nrow(partial_rows) > 0L) {
      coefs_long$model_term <- rep(NA_character_, nrow(coefs_long))
      coefs_long <- rbind(coefs_long, partial_rows)
    }
  }

  # ---- Model-level fit statistics -----------------------------------------
  fit_stats <- extract_fit_stats(
    fit = fit,
    show_fit_stats = show_fit_stats,
    weights = weights,
    model_id = model_id,
    outcome = outcome
  )

  # ---- Singular detection (Q22) -------------------------------------------
  cf <- stats::coef(fit)
  is_singular_vec <- is.na(cf)
  has_singular <- any(is_singular_vec)

  # ---- Return structure ---------------------------------------------------
  # `family_info` was computed earlier (before the exponentiate
  # branch). For lm it stayed NULL and we attach a placeholder
  # title_prefix.
  list(
    model_id = model_id,
    outcome = outcome,
    outcome_label = outcome_label,
    coefs = coefs_long,
    fit_stats = fit_stats,
    vcov_type = vcov_type,
    cluster_name = cluster_name,
    use_ame_satterthwaite = ame_satt_used,
    has_singular = has_singular,
    singular_terms = if (has_singular) {
      names(cf)[is_singular_vec]
    } else {
      character(0)
    },
    weighted_n = .weighted_n_or_na(weights),
    nobs = stats::nobs(fit),
    is_glm = is_glm,
    title_prefix = if (!is.null(family_info)) {
      family_info$title_prefix
    } else {
      "Linear regression"
    },
    exp_applied = exp_applied,
    exp_header = if (!is.null(family_info)) {
      family_info$exp_header
    } else {
      NA_character_
    },
    # Valid bootstrap replicate count (attr set by
    # compute_resample_vcov_bootstrap); the footer reports it -- Stata's
    # bootstrap header reports completed replications, not requested ones.
    boot_n_valid = attr(vc, "boot_n_valid") %||% NA_integer_,
    # The matrix the coefficient rows were computed from. The nested
    # Wald change test reads it back, so a bootstrap is drawn once and
    # the block test and the coefficients agree to the last digit.
    vcov_matrix = vc,
    # The test of the partial chi-square rows, which the note names, for
    # a fit that carries them (a glm whose dispersion is fixed), even
    # when every cell is empty.
    partial_chi2_test = if (partial_test == "partial_chi2") {
      if (partial_wald) "wald" else "lrt"
    },
    # And of the partial F rows (an lm, a glm whose dispersion is
    # estimated): the Wald F of the robust variance, whose denominator df
    # follow the coefficient tests (.align_wald_f_rows()).
    partial_f_test = if (partial_test == "partial_f") {
      if (partial_wald) "wald" else "classical"
    },
    # Standardization method ACTUALLY applied ("posthoc" after a refit
    # fallback), and whether it standardizes the outcome; the footer
    # discloses both.
    standardized_used = standardized_used,
    standardized_outcome = standardized_outcome,
    profile_failed = isTRUE(attr(coefs_B, "profile_failed"))
  )
}


# ---- Per-coefficient B-row builder ----------------------------------------

# The Wald test of a glm is the one summary() reports, read from the name
# of its statistic column: "t value" (t on df.residual) when the
# dispersion is estimated (gaussian, Gamma, inverse.gaussian, quasi-*),
# "z value" when the family fixes it (binomial, poisson; summary.negbin()
# for MASS::glm.nb()). Same rule as the fixest frame.
.glm_wald_test <- function(fit) {
  # Only the name of the test is read: R's warning on the dispersion of a
  # fit with rows of zero weight is given once by the table, not here.
  sm <- .muffle_zero_weight_dispersion(summary(fit))
  if ("t value" %in% colnames(stats::coef(sm))) "t" else "z"
}

# Degrees of freedom of that test for the glm rows built outside
# compute_coef_inference() (AME, algebraic beta): df.residual under t,
# Inf under z and under a resampling matrix, whose rows are always z.
.glm_wald_df <- function(fit, vcov_type) {
  df <- stats::df.residual(fit)
  t_test <- identical(.glm_wald_test(fit), "t") &&
    !vcov_type %in% c("bootstrap", "jackknife")
  if (t_test && is.finite(df) && df > 0) df else Inf
}

# Builds one row per fitted coefficient with estimate_type = "B".
# Singular coefs (NA in coef(fit)) get NA-shaped rows with
# is_singular = TRUE; the renderer turns these into en-dashes (Q22).
build_b_rows <- function(
  fit,
  vc,
  vcov_type,
  cluster,
  ci_level,
  model_id,
  outcome,
  ci_method = "wald"
) {
  cf <- stats::coef(fit)
  coef_names <- names(cf)
  is_singular_vec <- is.na(cf)

  # Factor structure for the term column (so the renderer can build
  # grouped factor headers under group_factor_levels = TRUE without
  # having to re-introspect the model).
  factor_meta <- detect_factor_term_meta(fit)

  # Profile-likelihood CI for glm (Phase 3 Step 6). One profile run
  # at the model level returns CI bounds for ALL coefs as a matrix
  # (k x 2); we then override per-coef inf$ci_lower / inf$ci_upper.
  # The estimate / SE / statistic / p-value all stay Wald (profile is
  # a CI-only refinement; matches the convention of MASS::confint.glm,
  # Stata `nlcom, profile`, parameters::ci(method = "profile")).
  profile_ci <- NULL
  profile_failed <- FALSE
  if (identical(ci_method, "profile") && inherits(fit, "glm")) {
    profile_ci <- tryCatch(
      suppressMessages(suppressWarnings(
        stats::confint(fit, level = ci_level)
      )),
      error = function(e) NULL
    )
    if (
      is.null(profile_ci) || !is.matrix(profile_ci) || ncol(profile_ci) != 2L
    ) {
      spicy_warn(
        c(
          paste0(
            "Profile-likelihood CI computation failed; falling back ",
            "to Wald CI for this model."
          ),
          "i" = paste0(
            "Profile CI requires `MASS::confint.glm()`; verify that ",
            "MASS is installed and the fit converged cleanly."
          )
        ),
        class = "spicy_fallback"
      )
      profile_ci <- NULL
      profile_failed <- TRUE
    }
  }

  wald_test <- if (inherits(fit, "glm")) .glm_wald_test(fit) else "t"
  cr_test <- .cr_coef_test(fit, vc, vcov_type, cluster)

  rows <- lapply(seq_along(cf), function(i) {
    nm <- coef_names[i]
    fmeta <- factor_meta[[nm]] # NULL if not a factor contrast

    if (is_singular_vec[i]) {
      build_one_b_row(
        nm = nm,
        model_id = model_id,
        outcome = outcome,
        estimate = NA_real_,
        se = NA_real_,
        ci_low = NA_real_,
        ci_high = NA_real_,
        statistic = NA_real_,
        df = NA_real_,
        p_value = NA_real_,
        test_type = NA_character_,
        is_singular = TRUE,
        is_intercept = (nm == "(Intercept)"),
        is_reference = FALSE,
        factor_term = fmeta$factor_term %||% NA_character_,
        factor_level = fmeta$factor_level %||% NA_character_,
        factor_level_pos = fmeta$factor_level_pos %||% NA_integer_
      )
    } else {
      # lm uses t with df.residual (or Satterthwaite df under CR*); glm
      # uses the test summary() reports (.glm_wald_test()).
      inf <- compute_coef_inference(
        fit = fit,
        coef_idx = i,
        vc = vc,
        vcov_type = vcov_type,
        cluster = cluster,
        ci_level = ci_level,
        test = wald_test,
        ci_method = ci_method,
        cr_test = cr_test
      )
      ci_low_i <- inf$ci_lower
      ci_high_i <- inf$ci_upper
      if (!is.null(profile_ci) && nm %in% rownames(profile_ci)) {
        ci_low_i <- profile_ci[nm, 1L]
        ci_high_i <- profile_ci[nm, 2L]
      }
      build_one_b_row(
        nm = nm,
        model_id = model_id,
        outcome = outcome,
        estimate = inf$estimate,
        se = inf$se,
        ci_low = ci_low_i,
        ci_high = ci_high_i,
        statistic = inf$statistic,
        df = inf$df,
        p_value = inf$p.value,
        test_type = inf$test_type,
        is_singular = FALSE,
        is_intercept = (nm == "(Intercept)"),
        is_reference = FALSE,
        factor_term = fmeta$factor_term %||% NA_character_,
        factor_level = fmeta$factor_level %||% NA_character_,
        factor_level_pos = fmeta$factor_level_pos %||% NA_integer_
      )
    }
  })
  out <- do.call(rbind, rows)
  attr(out, "profile_failed") <- if (profile_failed) TRUE
  out
}

# Helper to build a single coefs row with all the standard columns.
# Centralized so all row builders (B, beta, AME, partial_*) use the
# same column structure -- required by `rbind()` upstream. `df_residual`
# is the second degree of freedom of an F (the partial rows of an lm,
# the partial F of a glm); NA
# elsewhere.
build_one_b_row <- function(
  nm,
  model_id,
  outcome,
  estimate,
  se,
  ci_low,
  ci_high,
  statistic,
  df,
  p_value,
  test_type,
  is_singular,
  is_intercept,
  is_reference,
  factor_term,
  factor_level,
  factor_level_pos = NA_integer_,
  estimate_type = "B",
  df_residual = NA_real_
) {
  data.frame(
    model_id = model_id,
    outcome = outcome,
    term = nm,
    estimate_type = estimate_type,
    estimate = estimate,
    se = se,
    ci_low = ci_low,
    ci_high = ci_high,
    statistic = statistic,
    df = df,
    df_residual = as.double(df_residual),
    p_value = p_value,
    test_type = test_type,
    is_singular = is_singular,
    is_intercept = is_intercept,
    is_reference = is_reference,
    factor_term = factor_term,
    factor_level = factor_level,
    factor_level_pos = as.integer(factor_level_pos),
    stringsAsFactors = FALSE
  )
}


# ---- Reference-level placeholder rows (Q5) --------------------------------

# For each factor predictor whose reference level was actually
# dropped (i.e., the standard contr.treatment encoding), emit one
# placeholder row with is_reference = TRUE and NA stat values. The
# renderer turns these into en-dashed cells under
# `reference_style = "row"`.
#
# In a no-intercept formula like `y ~ 0 + cyl`, R fits ALL k levels
# of the first factor as real coefficients -- `detect_factor_terms()`
# flags `reference_dropped = FALSE` for these and we skip them here.
build_reference_rows <- function(
  fit,
  model_id,
  outcome,
  beta_requested = FALSE
) {
  rows <- list()
  for (ft in detect_factor_terms(fit)) {
    if (!isTRUE(ft$reference_dropped)) {
      next
    }
    ref_lvl <- ft$reference_level
    term_name <- paste0(ft$factor_term, ref_lvl)
    # Reference row's position = position of `ref_lvl` in the factor's
    # `levels()`. With the standard contr.treatment convention this is 1
    # (R picks the first level as reference), but compute explicitly to
    # remain robust under user-overridden contrasts.
    ref_pos <- match(ref_lvl, ft$levels) %||% NA_integer_

    # The reference of the AME follows their rows
    # (.ame_contrast_references()).
    for (et in c("B", if (isTRUE(beta_requested)) "beta")) {
      rows[[length(rows) + 1L]] <- build_one_b_row(
        nm = term_name,
        model_id = model_id,
        outcome = outcome,
        estimate = NA_real_,
        se = NA_real_,
        ci_low = NA_real_,
        ci_high = NA_real_,
        statistic = NA_real_,
        df = NA_real_,
        p_value = NA_real_,
        test_type = NA_character_,
        is_singular = FALSE,
        is_intercept = FALSE,
        is_reference = TRUE,
        factor_term = ft$factor_term,
        factor_level = ref_lvl,
        factor_level_pos = ref_pos,
        estimate_type = et
      )
    }
  }
  if (length(rows) == 0L) {
    return(empty_coefs_long())
  }
  do.call(rbind, rows)
}


# ---- Factor introspection -------------------------------------------------

# For each factor predictor in the model, return:
#   factor_term         -- the variable name (e.g., "sex")
#   reference_level     -- under default contr.treatment, this is the
#                         first level. NA when no level was dropped
#                         (no-intercept formulas of the form
#                         `y ~ 0 + f` fit ALL k levels and the
#                         "reference" concept does not apply).
#   reference_dropped   -- TRUE when the first level was actually
#                         dropped (its dummy is absent from
#                         `coef(fit)`); FALSE when it was fitted
#                         (no-intercept case).
#   levels              -- full level vector (in factor order)
detect_factor_terms <- function(fit) {
  trms <- attr(.spicy_get_terms(fit), "term.labels")
  xlevels <- .spicy_get_xlevels(fit)
  if (is.null(xlevels) || length(xlevels) == 0L) {
    return(list())
  }
  cf_names <- .spicy_column_names(fit, .spicy_fixed_coef_names(fit), xlevels)
  codings <- .spicy_codings(fit, xlevels, cf_names)
  whole <- inherits(fit, "fixest") &&
    attr(.spicy_get_terms(fit), "intercept") == 0L

  out <- list()
  for (var in names(xlevels)) {
    # Only main-effect factor terms. Interaction terms (containing ":")
    # use these factors but get their own coef rows by R's coding;
    # we don't emit reference rows for them.
    if (!(var %in% trms)) {
      next
    }
    lvls <- xlevels[[var]]
    # The contrast matrix names the reference, whichever level it is, or
    # says that the coefficients are contrasts without one.
    cd <- codings[[var]]
    poly <- intersect(cd$suffix, poly_suffix_names(length(lvls)))
    # Without a constant, a level that no row holds is not the reference of
    # the others, which all have their coefficient (fixest).
    held <- if (whole) .held_levels(fit, var)
    unheld <- if (length(held) > 0L) setdiff(lvls, held)
    if (
      !is.null(cd) &&
        !cd$reference %in% unheld &&
        any(paste0(var, cd$suffix) %in% cf_names)
    ) {
      out[[length(out) + 1L]] <- list(
        factor_term = var,
        reference_level = cd$reference,
        reference_dropped = !is.na(cd$reference),
        contrast_type = if (!is.na(cd$reference)) {
          "treatment"
        } else if (length(poly) > 0L) {
          "polynomial"
        } else {
          "contrast"
        },
        levels = lvls,
        poly_suffixes = if (is.na(cd$reference)) poly else character(0)
      )
      next
    }
    # Without a coding: a factor with a coefficient per level, or a fit whose
    # contrasts are not found. By the names then: at least one coef must
    # follow the canonical `<var><level>` pattern.
    candidate_level_coefs <- paste0(var, lvls)
    is_treatment <- any(candidate_level_coefs %in% cf_names)
    if (is_treatment) {
      # The first level, else the one without a coefficient: a gls keeps no
      # coding of a logical, `sFALSE` under `contr.SAS`. The "g1", "g2" of
      # `contr.sum()` are not those of the levels 1, 2, 3.
      without <- which(!candidate_level_coefs %in% cf_names)
      if (!1L %in% without) {
        numbered <- identical(lvls, as.character(seq_along(lvls)))
        without <- if (length(without) == 1L && !numbered) without
      }
      if (length(without) == 1L && lvls[without] %in% unheld) {
        without <- NULL
      }
      dropped <- length(without) > 0L
      out[[length(out) + 1L]] <- list(
        factor_term = var,
        reference_level = if (dropped) lvls[without[1L]] else NA_character_,
        reference_dropped = dropped,
        contrast_type = "treatment",
        levels = lvls,
        poly_suffixes = character(0)
      )
      next
    }
    # Polynomial-contrast detection (R's default for `ordered()`,
    # `contr.poly`): names like `<var>.L`, `<var>.Q`, `<var>.C`,
    # `<var>^4`, `<var>^5`, ... Each coef represents an orthogonal
    # polynomial trend across the ordered levels, NOT a per-level
    # contrast against a reference. There is no reference row.
    poly_names <- poly_suffix_names(length(lvls))
    poly_coefs <- paste0(var, poly_names)
    found <- intersect(poly_coefs, cf_names)
    if (length(found)) {
      suffixes <- substring(found, nchar(var) + 1L)
      out[[length(out) + 1L]] <- list(
        factor_term = var,
        reference_level = NA_character_,
        reference_dropped = FALSE,
        contrast_type = "polynomial",
        levels = lvls,
        poly_suffixes = suffixes
      )
      next
    }
  }
  out
}

# The orthogonal-polynomial suffix names R appends to a factor of
# length k when `contr.poly` is in effect: `.L` (k=2), `.L .Q`
# (k=3), `.L .Q .C` (k=4), then `^4 ^5 ...` for k >= 5. Returns
# the first k-1 suffixes (one fewer than the number of levels --
# the same df budget as treatment contrasts).
poly_suffix_names <- function(k) {
  if (k < 2L) {
    return(character(0))
  }
  base <- c(".L", ".Q", ".C")
  n_contrasts <- k - 1L
  if (n_contrasts <= 3L) {
    return(base[seq_len(n_contrasts)])
  }
  c(base, paste0("^", seq.int(4L, n_contrasts)))
}

# The coefficient names `cf_names` as model.matrix() names their columns,
# for the matchers above and below. Only a brms fit writes them otherwise
# (.brms_coef_names()): a name that a level or a polynomial trend of a
# factor gives there is given back as that factor and that level.
.spicy_column_names <- function(fit, cf_names, xlevels) {
  if (!inherits(fit, "brmsfit")) {
    return(cf_names)
  }
  columns <- unlist(lapply(names(xlevels), function(v) {
    paste0(v, c(xlevels[[v]], poly_suffix_names(length(xlevels[[v]]))))
  }))
  at <- match(cf_names, .brms_coef_names(columns))
  ifelse(is.na(at), cf_names, columns[at])
}

# Inverse map: for each *coefficient name* in coef(fit), is it a
# factor contrast? If yes, return list(factor_term, factor_level).
# Returns a named list keyed by coef name; entries are NULL for
# non-factor coefficients (intercept, numeric predictors,
# interactions, transforms).
detect_factor_term_meta <- function(fit) {
  cf_names <- .spicy_fixed_coef_names(fit)
  xlevels <- .spicy_get_xlevels(fit)
  out <- vector("list", length(cf_names))
  names(out) <- cf_names
  if (!is.null(xlevels) && length(xlevels) > 0L) {
    columns <- .spicy_column_names(fit, cf_names, xlevels)
    codings <- .spicy_codings(fit, xlevels, columns)
    for (i in seq_along(cf_names)) {
      out[[cf_names[[i]]]] <- match_coef_to_factor(
        columns[[i]],
        xlevels,
        codings
      )
    }
  }
  # The columns of a term that has several (poly(), ns(), bs(), a matrix)
  # form a block as a factor's levels do: the term heads it, each column
  # is a row named by the suffix R gives it ("1", "2"), in column order.
  # There is no reference row.
  mt <- .spicy_matrix_terms(fit, cf_names)
  for (tl in names(mt)) {
    for (j in seq_along(mt[[tl]])) {
      cn <- paste0(tl, mt[[tl]][[j]])
      if (cn %in% cf_names && is.null(out[[cn]])) {
        out[[cn]] <- list(
          factor_term = tl,
          factor_level = mt[[tl]][[j]],
          factor_level_pos = j
        )
      }
    }
  }
  out
}

# The terms of `fit` whose model-frame column is a matrix of two columns
# or more (poly(), splines::ns(), splines::bs(), a matrix predictor), and
# whose coefficients are named term label + column name, as
# model.matrix() names them: a named list, term label -> column names.
# Interactions are left out (their rows stay flat). The model frame is
# read only when some term opens two coefficient names or more.
.spicy_matrix_terms <- function(fit, cf_names = .spicy_fixed_coef_names(fit)) {
  # No named coefficient (a null model): no block.
  if (!is.character(cf_names) || length(cf_names) == 0L) {
    return(list())
  }
  tt <- tryCatch(.spicy_get_terms(fit), error = function(e) NULL)
  tl <- attr(tt, "term.labels")
  # An interaction is a term of order 2 or more, never a label holding a
  # colon: `splines::ns(x, 3)` is a main effect.
  ord <- attr(tt, "order")
  tl <- if (length(ord) == length(tl)) {
    tl[ord == 1L]
  } else {
    # nocov: every terms object read here carries its "order".
    tl[!grepl(":", tl, fixed = TRUE)] # nocov
  }
  opens <- vapply(
    tl,
    function(t) sum(startsWith(cf_names, t) & cf_names != t) >= 2L,
    logical(1)
  )
  tl <- tl[opens]
  if (length(tl) == 0L) {
    return(list())
  }
  mf <- if (inherits(fit, "fixest")) {
    # Without a model frame: the terms are read on the data of the fit.
    d <- .fixest_model_data(fit, "original")
    if (!is.null(d)) sapply(tl, .term_values, d, fit, simplify = FALSE)
  } else {
    tryCatch(.fit_model_frame(fit), error = function(e) NULL)
  }
  if (is.null(mf)) {
    return(list())
  }
  out <- list()
  for (t in tl) {
    col <- mf[[t]] %||% mf[[.reg_untick(t)]]
    if (!is.matrix(col) || ncol(col) < 2L) {
      next
    }
    suffix <- .spicy_column_suffixes(col)
    if (sum(paste0(t, suffix) %in% cf_names) >= 2L) {
      out[[t]] <- suffix
    }
  }
  out
}

# What model.matrix() adds to the label of a term for each column of its
# matrix `x`.
.spicy_column_suffixes <- function(x) {
  .level_names(colnames(x) %||% as.character(seq_len(ncol(x))))
}

# The levels `x` as the coefficients and the table name them. A factor may
# hold its missing values as a level, NA (`addNA(g)`, `factor(g, exclude =
# NULL)`): its coefficient is "gNA", its row "NA". The data and predict()
# take the level as it is, NA.
.level_names <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "NA"
  x
}

# The values of `x`, NA among them when it is one of its levels.
.level_values <- function(x) {
  lv <- unique(as.character(x))
  if (anyNA(levels(x))) lv else lv[!is.na(lv)]
}

# A factor with a level called "NA" (Namibia) beside the level NA: their two
# coefficients have one name, and the table would show one row, with an AME
# averaged over both. Asked of a fit the table refuses for another reason too:
# the warnings of its model frame are left to the frame method.
.refuse_two_na <- function(fit, call = rlang::caller_env()) {
  held <- suppressWarnings(tryCatch(
    if (inherits(fit, "nls")) {
      lapply(.nls_used_data(fit), levels)
    } else {
      .spicy_data_xlevels(fit)
    },
    error = function(e) NULL
  ))
  both <- names(Filter(function(lv) anyNA(lv) && "NA" %in% lv, held))
  if (length(both) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "`%s` has a level named \"NA\", and its missing values are another level.",
          gsub("`", "", both[1L])
        ),
        "x" = "The two coefficients have the same name, and the table cannot tell them apart.",
        "i" = "Rename one of the two levels in the data and refit the model."
      ),
      class = "spicy_invalid_data",
      call = call
    )
  }
}


# The contrast specification of each factor of a fit, by variable: what
# the fit stores (`fit$contrasts`, a matrix or a function name; a clm keeps
# those of its scale part apart, a pscl, betareg or ivreg fit one list per
# part), else the `contrasts` attribute of its model matrix. That of a logistf
# is rebuilt from its model frame. NULL when none is found.
.spicy_contrast_specs <- function(fit) {
  if (inherits(fit, "rms")) {
    return(.rms_contrast_specs(fit))
  }
  specs <- if (inherits(fit, "flexsurvreg")) {
    fit$all.contrasts[[fit$dlist$location]]
  } else if (inherits(fit, "clmm")) {
    tryCatch(.clmm_contrasts(fit), error = function(e) NULL)
  } else {
    tryCatch(c(fit$contrasts, fit$S.contrasts), error = function(e) NULL)
  }
  if (any(vapply(specs, is.list, NA))) {
    specs <- unlist(unname(specs), recursive = FALSE)
    specs <- specs[!duplicated(names(specs))]
  }
  if (is.null(specs)) {
    X <- function() {
      if (inherits(fit, c("logistf", "flic", "flac"))) {
        d <- .logistf_design(fit)
        if (!isTRUE(d$coding_lost)) d$X
      } else {
        .under_fit_contrasts(fit, stats::model.matrix(fit))
      }
    }
    # The model frame is rebuilt, by each reader of the codings of a table.
    specs <- .engine_warnings_once(
      tryCatch(attr(X(), "contrasts"), error = function(e) NULL)
    )
    if (inherits(fit, "glmmTMB")) {
      specs <- c(specs, .glmmTMB_component_contrasts(fit, names(specs)))
    }
  }
  # The design of a fixest fit with fixed effects keeps no contrasts.
  if (is.null(specs) && inherits(fit, "fixest")) {
    specs <- .fixest_term_contrasts(
      fit,
      .fixest_model_data(fit, "original"),
      fit$spicy_contrasts %||% getOption("contrasts")
    )
  }
  # Nor does brms, whose data keep those set on a factor.
  if (is.null(specs) && inherits(fit, "brmsfit")) {
    # nocov start
    specs <- Filter(length, lapply(fit$data, attr, "contrasts", exact = TRUE))
    # nocov end
  }
  # Under the names of `.spicy_get_xlevels()`, `my f` with its backticks.
  if (length(specs) > 0L && !is.null(names(specs))) {
    names(specs) <- .reg_tick_as_terms(names(specs), fit)
  }
  specs
}

# The contrasts of the terms of a fixest fit on its data: those set on a
# factor there, or in the formula, `C(g, "contr.sum")`, else those of the
# option `usual`, when it is given.
.fixest_term_contrasts <- function(fit, data, usual = NULL) {
  if (is.null(data)) {
    return(NULL)
  }
  terms <- rownames(attr(stats::terms(fit), "factors"))
  specs <- lapply(stats::setNames(nm = terms), function(term) {
    x <- .term_values(term, data, fit)
    attr(x, "contrasts", exact = TRUE) %||%
      if (is.factor(x) || is.character(x) || is.logical(x)) {
        usual[[1L + is.ordered(x)]]
      }
  })
  if (any(lengths(specs) > 0L)) Filter(length, specs)
}

# The contrast matrix of one factor from its specification: a matrix as
# stored, or the function a name gives, applied to the levels (or to
# their number). NULL when no matrix comes out.
.spicy_contrast_matrix <- function(spec, lvls) {
  if (is.matrix(spec)) {
    return(spec)
  }
  if (!is.character(spec) || length(spec) != 1L) {
    return(NULL)
  }
  fn <- tryCatch(match.fun(spec), error = function(e) NULL)
  if (is.null(fn)) {
    return(NULL)
  }
  tryCatch(fn(lvls), error = function(e) {
    tryCatch(fn(length(lvls)), error = function(e2) NULL)
  })
}

# What the columns of a contrast matrix `m` measure, when each of them is
# one level against the same reference: the rows of `reference` and of the
# `level` of each column. Read off the inverse of the coding, whose rows
# give each coefficient as a combination of the levels, so that
# `contr.treatment(k, base = j)`, `contr.SAS` and a centered treatment
# coding answer alike. NULL for contrasts: sum, Helmert, successive
# differences, polynomials, or a matrix without an inverse.
.coding_levels <- function(m) {
  measured <- tryCatch(
    solve(cbind(1, m))[-1L, , drop = FALSE],
    error = function(e) NULL
  )
  if (length(measured) == 0L) {
    return(NULL)
  }
  level <- apply(measured, 1L, which.max)
  reference <- unique(apply(measured, 1L, which.min))
  of <- diag(ncol(measured))
  if (
    length(reference) != 1L ||
      !isTRUE(all.equal(
        measured,
        of[level, , drop = FALSE] - of[rep(reference, length(level)), ],
        check.attributes = FALSE
      ))
  ) {
    return(NULL)
  }
  list(reference = reference, level = level)
}

# The rows of a sum-to-zero coding, read as those of `.coding_levels()`:
# each column of `m` is 1 on a level of its own, -1 on the one level they
# share (`left_out`) and 0 elsewhere, `contr.sum()` whatever its columns are
# named. The coefficient is that level against the mean of the levels.
.sum_coding_levels <- function(m) {
  of <- diag(nrow(m))
  level <- apply(m, 2L, which.max)
  left_out <- setdiff(seq_len(nrow(m)), level)
  if (
    ncol(m) != nrow(m) - 1L ||
      length(left_out) != 1L ||
      !isTRUE(all.equal(
        m,
        of[, level, drop = FALSE] - of[, rep(left_out, length(level))],
        check.attributes = FALSE
      ))
  ) {
    return(NULL)
  }
  list(left_out = left_out, level = level)
}

# The coding of each factor of `xlevels` whose specification is in `specs`,
# for the coefficients `cf_names`. By variable:
#   * `reference`: the level the coefficients are measured against, or NA
#     when they are contrasts;
#   * `left_out`: under a sum-to-zero coding, the level without a
#     coefficient, NA under any other. The coefficients then have no
#     reference, and each is that of a level all the same;
#   * `suffix`: the names of the columns, which R appends to the variable
#     to name the coefficients: their number when the matrix has none;
#   * `level`: what the row of each coefficient is named in its block. The
#     level it is for, or the suffix of a contrast. When a level bears the
#     name of a contrast (the first column of `contr.helmert(3)`, "1", for the
#     levels "0", "1", "2"), the whole name of the coefficient, "g1";
#   * `pos`: the rank of the level, or of the contrast;
#   * `name`: the name of the coding, NA for a matrix, `contr.helmert()`
#     excepted;
#   * `matrix`: the contrast matrix, its rows named by the levels.
# A factor with a coefficient per level (no intercept) is left out.
.spicy_factor_codings <- function(xlevels, specs, cf_names) {
  out <- list()
  for (var in intersect(names(specs), names(xlevels))) {
    lvls <- .level_names(xlevels[[var]])
    m <- .spicy_contrast_matrix(specs[[var]], lvls)
    if (
      !is.matrix(m) || ncol(m) == 0L || all(paste0(var, lvls) %in% cf_names)
    ) {
      next
    }
    suffix <- .spicy_column_suffixes(m)
    is <- NULL
    if (nrow(m) == length(lvls)) {
      is <- .coding_levels(m) %||% .sum_coding_levels(m)
      rownames(m) <- lvls
    }
    # plm drops the column of one level: the others all have theirs.
    if (
      identical(suffix, lvls[is$level]) &&
        any(paste0(var, lvls[is$reference]) %in% cf_names)
    ) {
      next
    }
    out[[var]] <- list(
      reference = lvls[is$reference %||% NA_integer_],
      left_out = lvls[is$left_out %||% NA_integer_],
      suffix = suffix,
      level = if (!is.null(is)) {
        lvls[is$level]
      } else if (any(suffix %in% lvls)) {
        paste0(var, suffix)
      } else {
        suffix
      },
      pos = if (is.null(is)) seq_along(suffix) else is$level,
      name = .contrast_coding_name(specs[[var]], m),
      matrix = m
    )
  }
  out
}

# The name a contrast specification is given by, or that of the matrix `m`
# of `contr.helmert()`, which `C(g, contr.helmert)` leaves; else NA.
.contrast_coding_name <- function(spec, m) {
  if (is.character(spec)) {
    return(spec)
  }
  helmert <- stats::contr.helmert(nrow(m))
  same <- isTRUE(all.equal(m, helmert, check.attributes = FALSE))
  if (same) "contr.helmert" else NA_character_
}

# The codings of the factors of a fit (`.spicy_factor_codings()`), or of
# those of a screen.
.spicy_codings <- function(
  fit,
  xlevels = .spicy_get_xlevels(fit),
  cf_names = .spicy_column_names(fit, .spicy_fixed_coef_names(fit), xlevels)
) {
  if (inherits(fit, "rms")) {
    return(.rms_codings(fit))
  }
  if (inherits(fit, "spicy_screen")) {
    out <- unlist(lapply(.screen_fits(fit), .spicy_codings), recursive = FALSE)
    return(out[!duplicated(names(out))])
  }
  specs <- tryCatch(.spicy_contrast_specs(fit), error = function(e) NULL)
  .spicy_factor_codings(xlevels, specs, cf_names)
}

# The codings of the factors of a fit or of a screen, those of the
# components of a model included.
.reg_fit_codings <- function(fit) {
  codings <- lapply(.screen_fits(fit), function(f) {
    tryCatch(.spicy_codings(f, .reg_fit_levels(f)), error = function(e) NULL)
  })
  out <- unlist(codings, recursive = FALSE)
  out[!duplicated(names(out))]
}

# The factors of a fit under a sum-to-zero coding: by variable, the level
# without a coefficient.
.sum_left_out <- function(fit) {
  out <- unlist(lapply(.reg_fit_codings(fit), `[[`, "left_out"))
  out[!is.na(out)]
}

# Those whose coefficients are contrasts, polynomials excepted: by variable,
# the name of the coding, or NA.
.contrast_coding_names <- function(fit) {
  unlist(lapply(
    Filter(
      function(cd) {
        is.na(cd$reference) &&
          is.na(cd$left_out) &&
          !all(.is_poly_suffix(cd$suffix))
      },
      .reg_fit_codings(fit)
    ),
    `[[`,
    "name"
  ))
}

# The fits of a screen of univariable models or of outcomes, unnamed, or the
# one fit.
.screen_fits <- function(fit) {
  if (inherits(fit, "spicy_screen")) unname(fit$fits) else list(fit)
}


# ---- Polymorphic accessors for fit metadata -------------------------------

# Return the xlevels list for a fitted model, extended with logical
# predictors. A logical enters the design matrix exactly like a
# two-level factor (single dummy `<var>TRUE`, reference level FALSE)
# but never appears in a fit's xlevels; appending it here (levels
# "FALSE" / "TRUE") gives logical predictors the same grouped header /
# indent / reference-row layout as character and factor predictors
# (the `factor_layout` documentation covers all three).
#
# A non-syntactic variable is keyed backticked (`` `statut pro` ``), as
# its term label and its coefficient names write it: the model frame
# and `fit$xlevels` write it bare, and a factor so named was never
# matched to its coefficients. The levels are named as the coefficients
# name them (.level_names()); .spicy_data_xlevels() gives them as the data
# hold them.
.spicy_get_xlevels <- function(fit) {
  xlev <- .spicy_data_xlevels(fit)
  if (is.null(xlev)) NULL else lapply(xlev, .level_names)
}

.spicy_data_xlevels <- function(fit) {
  xlev <- .augment_xlevels_with_logicals(fit, .spicy_get_xlevels_base(fit))
  if (length(xlev) > 0L) {
    names(xlev) <- .reg_tick_as_terms(names(xlev), fit)
  }
  xlev
}

# A variable name as a term label writes it: backticked when it is not
# syntactic. A name already backticked is kept.
.reg_tick_names <- function(x) {
  vapply(
    x,
    function(v) {
      if (is.na(v) || !nzchar(v) || grepl("^`.*`$", v)) {
        return(v)
      }
      deparse(as.name(v), backtick = TRUE)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Names of model-frame columns as the terms of `fit` write them: a name
# that is a term (or a piece of an interaction) as it stands is kept
# (`factor(cyl)`, `I(x > 0)`); one that is a term once backticked takes
# the backticks.
.reg_tick_as_terms <- function(x, fit) {
  tt <- tryCatch(.spicy_get_terms(fit), error = function(e) NULL)
  tl <- attr(tt, "term.labels")
  # The variables of the terms, as the terms write them: the row names of
  # the factors matrix, never the ":"-pieces of a label (`` `a:b` `` is
  # one variable).
  fac <- attr(tt, "factors")
  pieces <- if (is.matrix(fac) && !is.null(rownames(fac))) {
    unique(c(tl, rownames(fac)))
  } else {
    unique(unlist(strsplit(as.character(tl), ":", fixed = TRUE)))
  }
  ticked <- .reg_tick_names(x)
  ifelse(!x %in% pieces & ticked %in% pieces, ticked, x)
}

.augment_xlevels_with_logicals <- function(fit, xlev) {
  tt <- tryCatch(.spicy_get_terms(fit), error = function(e) NULL)
  trms <- attr(tt, "term.labels")
  if (is.null(trms) || length(trms) == 0L) {
    return(xlev)
  }
  d <- tryCatch(
    {
      if (inherits(fit, c("lme", "gls"))) {
        .nlme_get_data(fit)
      } else if (inherits(fit, c("brmsfit", "stanreg"))) {
        fit$data
      } else if (inherits(fit, "fixest")) {
        # model.frame() is empty for fixest; only the column types
        # are read here, so the original data does.
        .fixest_model_data(fit, sample = "original")
      } else if (inherits(fit, "rms")) {
        .rms_model_frame(fit)
      } else {
        stats::model.frame(fit)
      }
    },
    error = function(e) NULL
  )
  if (!is.data.frame(d) || ncol(d) == 0L) {
    return(xlev)
  }
  main_trms <- trms[attr(tt, "order") == 1L]
  lgl_vars <- names(d)[
    names(d) %in% main_trms | .reg_tick_names(names(d)) %in% main_trms
  ]
  lgl_vars <- lgl_vars[vapply(
    lgl_vars,
    function(v) is.logical(d[[v]]),
    logical(1)
  )]
  if (length(lgl_vars) == 0L) {
    return(xlev)
  }
  xlev <- xlev %||% list()
  for (v in lgl_vars) {
    if (is.null(xlev[[v]])) {
      xlev[[v]] <- c("FALSE", "TRUE")
    }
  }
  xlev
}

# `out`, the levels found so far, completed by the predictors that are
# factor or character columns of `d` under the name the terms give them:
# a character variable, `factor(g)` written in the formula.
.spicy_term_levels <- function(out, fit, d) {
  tt <- .spicy_get_terms(fit)
  vars <- rownames(attr(tt, "factors"))
  if (isTRUE(attr(tt, "response") == 1L)) {
    vars <- vars[-1L]
  }
  for (v in setdiff(intersect(vars, names(d)), names(out))) {
    if (is.factor(d[[v]]) || is.character(d[[v]])) {
      out[[v]] <- levels(as.factor(d[[v]]))
    }
  }
  out
}

# Base xlevels accessor. S3 models (lm, glm) expose xlevels directly at
# `fit$xlevels`. S4 models (lmerMod, glmerMod from lme4) do not; we
# reconstruct it from the model frame via `stats::.getXlevels()`.
# Bayesian fits (brmsfit, stanreg) need a class-specific path because
# `formula(fit)` may return a wrapper (brmsformula) and
# `model.frame(fit)` may not be implemented. Returns NULL if no factor
# predictor exists or the helpers fail.
.spicy_get_xlevels_base <- function(fit) {
  # Fast path: S3 fits store xlevels as a named list attribute.
  xlev <- tryCatch(fit$xlevels, error = function(e) NULL)
  if (!is.null(xlev)) {
    return(xlev)
  }
  # brmsfit: extract from fit$data (the original modeling data frame
  # stored by brms) using the formula's RHS to identify which columns
  # the model used. This avoids the brmsformula / model.frame
  # discrepancies that bite the generic path.
  if (inherits(fit, "brmsfit")) {
    return(tryCatch(
      {
        f <- stats::formula(fit)
        if (inherits(f, "brmsformula")) {
          f <- f$formula
        }
        d <- fit$data
        if (is.null(d)) {
          return(NULL)
        }
        rhs_vars <- intersect(all.vars(f[-2L]), names(d))
        out <- list()
        for (v in rhs_vars) {
          col <- d[[v]]
          if (is.factor(col)) out[[v]] <- levels(col)
        }
        # brms keeps `factor(g)` as a column of its data.
        out <- .spicy_term_levels(out, fit, d)
        if (length(out) == 0L) NULL else out
      },
      error = function(e) NULL
    ))
  }
  # stanreg: rstanarm stores the model frame at fit$data; same pattern
  # as brmsfit. Falls through to the generic path if missing.
  if (inherits(fit, "stanreg") && !is.null(fit$data)) {
    return(tryCatch(
      {
        f <- stats::formula(fit)
        d <- fit$data
        rhs_vars <- intersect(all.vars(f[-2L]), names(d))
        out <- list()
        for (v in rhs_vars) {
          col <- d[[v]]
          if (is.factor(col)) out[[v]] <- levels(col)
        }
        # stan_glmer() keeps no levels: its model frame has `factor(g)`.
        out <- .spicy_term_levels(
          out,
          fit,
          tryCatch(stats::model.frame(fit), error = function(e) NULL)
        )
        if (length(out) == 0L) NULL else out
      },
      error = function(e) NULL
    ))
  }
  # fixest: stats::model.frame(fit) returns an empty list. The data of
  # its call stand for it, as long as they are those of the fit.
  if (inherits(fit, "fixest")) {
    return(tryCatch(
      {
        d <- .fixest_model_data(fit, "original")
        if (is.null(d)) {
          return(NULL)
        }
        # .getXlevels() reads a model frame, whose columns are the
        # variables as written ("factor(Month)"): each is evaluated in
        # the data, one by one, so an i() term (a matrix, or an error
        # when fixest is not attached) is left out, not the whole list.
        tt <- stats::terms(fit)
        vars <- as.list(attr(tt, "variables"))[-1L]
        if (attr(tt, "response") > 0L) {
          vars <- vars[-attr(tt, "response")]
        }
        names(vars) <- vapply(vars, deparse1, "")
        mf <- lapply(vars, function(v) {
          tryCatch(eval(v, d, environment(tt)), error = function(e) {
            # nocov: the variables evaluated here are those feols() has
            # just evaluated, i() included (found from fixest's own
            # environment even when fixest is detached).
            NULL # nocov
          })
        })
        mf <- Filter(function(x) is.factor(x) || is.character(x), mf)
        if (length(mf) == 0L) {
          NULL
        } else {
          lapply(mf, function(x) levels(as.factor(x)))
        }
      },
      error = function(e) NULL
    ))
  }
  # flexsurvreg: no terms() method on the fit itself, but its
  # model.frame carries the terms attribute -- without this branch the
  # generic path failed and factor predictors rendered as raw contrast
  # names ("sexFemale") with no grouping and no reference row.
  if (inherits(fit, "flexsurvreg")) {
    return(tryCatch(
      {
        mf <- stats::model.frame(fit)
        trms <- attr(mf, "terms") %||% stats::terms(mf)
        stats::.getXlevels(trms, mf)
      },
      error = function(e) NULL
    ))
  }
  # flic() and flac(): the terms of their model frame (.spicy_get_terms()).
  if (inherits(fit, c("flic", "flac"))) {
    return(tryCatch(
      stats::.getXlevels(.spicy_get_terms(fit), fit$model),
      error = function(e) NULL
    ))
  }
  # nlme lme / gls: stats::model.frame(fit) returns reStruct / corStruct
  # objects (not the data frame). Use .nlme_get_data(), which rebuilds
  # the modeling data frame from fit$call, NULL when it cannot.
  if (inherits(fit, c("lme", "gls"))) {
    return(tryCatch(
      {
        d <- .nlme_get_data(fit)
        if (is.null(d)) {
          return(.nlme_factor_levels(fit))
        }
        tt <- stats::delete.response(stats::terms(fit))
        stats::.getXlevels(tt, stats::model.frame(tt, d))
      },
      # `relevel(g, "b")` on data whose level "b" took another name.
      error = function(e) .nlme_factor_levels(fit)
    ))
  }
  # Generic path (S4 merMod, others): reconstruct from terms + model frame.
  tryCatch(
    {
      stats::.getXlevels(.spicy_get_terms(fit), stats::model.frame(fit))
    },
    error = function(e) NULL
  )
}


# The levels of the factors of an lme or gls, which it keeps with their
# contrasts; not those of a character variable.
.nlme_factor_levels <- function(fit) {
  Filter(length, lapply(fit$contrasts, rownames))
}

# The levels of the categorical terms of a fit, read in the fit, which `d`,
# the data found for it, may no longer have. A fixest fit, or an lme or gls for
# a character or a logical variable, holds the names of its coefficients only:
# they have the order of the levels, and the reference is the one level of the
# data they do not name. Those of an interaction, which can name every level,
# are read for a term without coefficients of its own. `strata(g)` has no
# coefficient at all.
.levels_held <- function(fit, d) {
  if (inherits(fit, "rms")) {
    return(fit$Design$parms)
  }
  if (!inherits(fit, c("lme", "gls", "fixest"))) {
    held <- .spicy_data_xlevels(fit)
    return(held[!.is_survival_special(names(held))])
  }
  held <- .nlme_factor_levels(fit)
  dropped <- .fixest_left_out(fit)
  cf <- fit$coefficients
  cf <- c(names(if (is.list(cf)) cf$fixed else cf), dropped)
  # Cut at the ":" of an interaction: a level or a name, then in backticks,
  # may hold one.
  cut <- "(?<!:):(?!:)(?=([^`]*`[^`]*`)*[^`]*$)"
  parts <- unlist(strsplit(cf, cut, perl = TRUE))
  tt <- stats::terms(fit)
  vars <- rownames(attr(tt, "factors"))
  in_data <- if (inherits(fit, "fixest")) .spicy_data_xlevels(fit)
  codings <- if (!is.null(in_data)) .spicy_codings(fit, in_data)
  for (term in setdiff(vars, names(held))) {
    x <- .term_values(term, d, fit)
    if (!is.factor(x) && !is.character(x) && !is.logical(x)) {
      next
    }
    lv <- .level_values(x)
    cd <- codings[[term]]
    columns <- sprintf("%s%s", term, cd$suffix)
    known <- c(columns, paste0(term, lv))
    of_term <- intersect(if (any(known %in% cf)) cf else parts, known)
    # The order of the data, when it gives these coefficients, in their order.
    # The "g1" of `contr.sum()` is not that of the level "1". Without a
    # constant, the levels but the first are all of them when no row holds it.
    if (
      !is.null(cd) &&
        (attr(tt, "intercept") == 1L ||
          all(cd$reference %in% .level_names(lv))) &&
        identical(setdiff(of_term, dropped), setdiff(columns, dropped))
    ) {
      held[[term]] <- in_data[[term]]
      next
    }
    # The coefficients of a polynomial name no level.
    if (is.ordered(x) && paste0(term, ".L") %in% c(cf, parts)) {
      held[[term]] <- lv
      next
    }
    named <- lv[order(match(paste0(term, lv), of_term), na.last = NA)]
    # A column for each level, that of a reference no row holds left aside:
    # the level fixest drops is the reference.
    if (length(named) == length(lv)) {
      named <- named[!paste0(term, named) %in% dropped]
    }
    if (length(named) > 0L && length(lv) - length(named) < 2L) {
      ref <- setdiff(lv, named)
      # `contr.SAS()` takes the last level. A fixest fit keeps no coding, and
      # its data, when their levels were reordered since, give none: predict()
      # of fixest codes by the option in force.
      coding <- cd$name %||%
        if (inherits(fit, "fixest")) {
          getOption("contrasts")[[1L + is.ordered(x)]]
        }
      last <- .spicy_contrast_matrix(coding, lv)
      last <- if (!is.null(last)) .coding_levels(last)$reference
      held[[term]] <- if (identical(last, length(lv))) {
        c(named, ref)
      } else {
        c(ref, named)
      }
    }
  }
  held
}

# The categories of a factor response, named by it: those an ordinal or a
# multinomial fit lists, or those of the model frame.
.response_levels <- function(fit) {
  held <- if (!isS4(fit)) fit[["lev"]] %||% fit[["y.levels"]]
  held <- held %||% levels(stats::model.response(stats::model.frame(fit)))
  if (length(held) > 0L) {
    stats::setNames(list(held), deparse1(stats::formula(fit)[[2L]]))
  }
}

# The names of the `n` categories of an outcome, `x` as the fit holds them. A
# category without a name takes its rank: nnet and mclogit name so the columns
# of a matrix of counts that has no column names, VGAM gives them none (NULL),
# and all three leave empty the name of a column beside named ones, that of
# `m - s` in `cbind(m - s, s)`.
.category_names <- function(x, n = length(x)) {
  x <- .level_names(x %||% character(n))
  bare <- which(!nzchar(x))
  x[bare] <- as.character(bare)
  x
}

# Two categories of one name (.category_names()): two columns of a matrix of
# counts named alike, or one named "2" beside the second one, without a name.
# Read by that name, both would have the coefficients of the first, and the
# mean of the two AME.
.refuse_twin_categories <- function(fit, call = rlang::caller_env()) {
  fit <- .as_vglm_view(fit)
  lev <- if (inherits(fit, c("multinom", "mblogit", "spicy_vglm"))) {
    .outcome_levels(fit)
  }
  twin <- lev[duplicated(lev)]
  if (length(twin) == 0L) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf("Two categories of the outcome are named \"%s\".", twin[1L]),
      "x" = paste0(
        "A category takes the name of its column or of its level, its rank ",
        "when it has none, and the table cannot tell these two apart."
      ),
      "i" = paste0(
        "Give each category its own name, as in `cbind(no = m - s, yes = s)`, ",
        "and refit the model."
      )
    ),
    class = "spicy_unsupported",
    call = call
  )
}

# The categories of the outcome of a fit, in its order, under the names its
# AME carry. NULL for an outcome without categories, and for a Bayesian fit,
# which keeps no response apart: its AME come in the order of its draws.
.outcome_levels <- function(fit) {
  if (inherits(fit, "spicy_vglm")) {
    .vglm_levels(fit)
  } else if (inherits(fit, "mblogit")) {
    .mblogit_categories(fit)$levels
  } else if (inherits(fit, "multinom")) {
    .multinom_levels(fit)
  } else if (inherits(fit, "rms")) {
    .lrm_levels(fit)
  } else {
    held <- tryCatch(.response_levels(fit), error = function(e) NULL)
    unlist(held, use.names = FALSE)
  }
}

# Where the names of the call of a fit are found.
.fit_env <- function(fit) {
  env <- if (inherits(fit, "fixest")) fit$call_env else .ame_formula_env(fit)
  env %||% globalenv()
}

# A term, as its label writes it, on the data `d`; the column of that name
# when it is not code (`statut pro`). NULL when there is none.
.term_values <- function(term, d, fit) {
  suppressWarnings(tryCatch(
    eval(str2lang(term), d, .fit_env(fit)),
    error = function(e) d[[term]]
  ))
}

# The variable of the data `d` whose values a term keeps, whatever it does
# to their order: `g` itself, `factor(g)`, `relevel(g, "b")`, `fct_rev(g)`.
# `named`: or a number, or a labelled vector, whose values the term names one
# for one, `haven::as_factor(q)`, `factor(k, labels = )`. NA for a term of
# several variables, or that recodes one (`cut()`, `fct_collapse()`).
.term_variable <- function(term, d, fit, named = FALSE) {
  v <- intersect(.ame_row_vars(term), names(d))
  if (length(v) != 1L) {
    return(intersect(term, names(d))[1L])
  }
  x <- .term_values(term, d, fit)
  own <- d[[v]]
  same <- identical(as.character(x), as.character(own)) ||
    named &&
      .is_coded(own) &&
      !is.logical(x) &&
      .one_to_one(as.character(x), as.character(own))
  if (same) v else NA_character_
}

# A number or a labelled vector: a term may name its values.
.is_coded <- function(x) {
  is.numeric(x) || is.character(x) && !is.null(attr(x, "labels", exact = TRUE))
}

# Has each value of `x`, the missing ones apart, a value of `y` of its own,
# and the other way round?
.one_to_one <- function(x, y) {
  y <- y[!is.na(x)]
  x <- x[!is.na(x)]
  length(x) > 0L && identical(match(x, x), match(y, y))
}

# Are the values `x` on the levels `held`? A level more or less, not one that
# took another name.
.levels_known <- function(x, held) {
  now <- .level_values(x)
  all(now %in% held) || all(held %in% now)
}

# `fit` whose predictions read the variable `v` in place of a term that puts
# it on other levels or codes it itself. predict() of an lme, a plm, a
# logistf or an mblogit evaluates the term again without the levels of the
# fit: `fct_rev(g)` reverses a `g` already reversed, `fct_infreq(g)` counts
# the levels of other data. That of a gam wants the function of
# `C(g, contr.sum)` in the data. The model frame keeps the name of the term.
# The terms stand where predict() of each class reads them. The variable
# takes the contrasts `coding`, when there are some, or the order `levels`.
.reading_variable <- function(fit, term, v, coding = NULL, levels = NULL) {
  read <- function(tt) {
    at <- match(term, vapply(attr(tt, "variables"), deparse1, ""))
    if (!is.na(at)) {
      vars <- attr(tt, "predvars") %||% attr(tt, "variables")
      v <- as.name(v)
      vars[[at]] <- if (!is.null(coding)) {
        call("C", v, coding)
      } else if (!is.null(levels)) {
        call("factor", v, levels, exclude = NULL)
      } else {
        v
      }
      attr(tt, "predvars") <- vars
    }
    tt
  }
  if (inherits(fit, "plm")) {
    fit$formula <- read(stats::terms(fit))
  } else if (inherits(fit, c("logistf", "flic", "flac"))) {
    attr(fit$model, "terms") <- read(attr(fit$model, "terms"))
  } else if (!isS4(fit)) {
    parts <- intersect(c("terms", "pterms"), names(fit))
    fit[parts] <- lapply(fit[parts], read)
    if (!is.null(fit$pred.formula)) {
      # The names predict.gam() requires.
      coding <- .ame_coding_names(str2lang(term))
      vars <- setdiff(all.vars(fit$pred.formula), coding)
      fit$pred.formula <- stats::reformulate(sprintf("`%s`", vars))
    }
  }
  fit
}

# `expr` without the warning model.frame() gives for a term that sets its
# contrasts, `C(g, base = 2)`: the design takes those the fit keeps.
.without_contrasts_dropped <- function(expr) {
  said <- gettext("contrasts dropped from factor %s", domain = "R-stats")
  withCallingHandlers(expr, warning = function(w) {
    if (startsWith(conditionMessage(w), sub("%s.*", "", said))) {
      invokeRestart("muffleWarning")
    }
  })
}

# Do two fits, each on its data, predict the same?
.same_predictions <- function(fit1, d1, fit2, d2) {
  at <- function(fit, d) {
    if (inherits(fit, "spicy_vglm")) {
      return(.vglm_ame_predict(.vglm_ame_envelope(fit), d))
    }
    # nocov start
    if (inherits(fit, "brmsfit")) {
      return(brms::posterior_epred(fit, newdata = d))
    }
    if (inherits(fit, "stanreg")) {
      return(rstanarm::posterior_epred(fit, newdata = d))
    }
    # nocov end (Stan fits are tested locally)
    # predict() of a svyglm makes its terms again from the formula.
    if (inherits(fit, "svyglm")) {
      class(fit) <- setdiff(class(fit), c("svrepglm", "svyglm"))
    }
    stats::predict(fit, newdata = d)
  }
  tryCatch(
    suppressWarnings(isTRUE(all.equal(at(fit1, d1), at(fit2, d2)))),
    error = function(e) FALSE
  )
}

# The terms of a fit that hold the levels of one variable of the data `d`. By
# term, the variable, the `levels` of the term, the `reference` of its
# coefficients, or the first level a row of `d` holds when none is `coded`, and
# the contrast `matrix`, whose rows are named (.level_names()).
.term_references <- function(fit, d) {
  held <- tryCatch(.levels_held(fit, d), error = function(e) NULL)
  held <- Filter(is.character, held)
  codings <- .spicy_codings(fit, held)
  out <- lapply(stats::setNames(nm = names(held)), function(term) {
    lv <- held[[term]]
    cd <- codings[[term]]
    ref <- match(cd$reference, .level_names(lv))
    held <- which(lv %in% .level_values(.term_values(term, d, fit)))
    list(
      variable = .term_variable(term, d, fit, named = TRUE),
      levels = lv,
      reference = lv[c(stats::na.omit(ref), held, 1L)[1L]],
      coded = length(ref) > 0L && !is.na(ref),
      matrix = cd$matrix
    )
  })
  Filter(function(x) !is.na(x$variable), out)
}

# Those of .term_references() that compare the levels of their variable with
# another one than its first in `d`, or hold it on levels of their own, when
# no other term holds it: `relevel(g, "b")`, or `g` under `contr.SAS`. By
# term, the variable, the `levels` of the term, and the `values` of the
# variable with the reference of the coefficients as first level, which is
# what marginaleffects compares with. A term that reads the order of the
# levels otherwise is left out: .ame_on_reference() has the last word.
.terms_on_own_levels <- function(fit, d) {
  terms <- .term_references(fit, d)
  variables <- vapply(terms, `[[`, "", "variable")
  out <- list()
  for (term in names(terms)) {
    v <- terms[[term]]$variable
    lv <- terms[[term]]$levels
    ref <- terms[[term]]$reference
    first <- ref %in% lv[1L]
    if (sum(variables == v) > 1L) {
      next
    }
    x <- .term_values(term, d, fit)
    held <- intersect(lv, .level_values(x))
    coded <- terms[[term]]$coded
    contrasts <- !coded && !is.null(terms[[term]]$matrix)
    # `g` itself, unless its levels are in another order in `d`, or contrasts
    # would give an AME to a level no row holds.
    now <- intersect(.spicy_cat_levels(as.factor(x)), lv)
    if (
      (first || !lv[1L] %in% held) &&
        v == gsub("`", "", term) &&
        (length(now) == 0L || now[1L] %in% ref) &&
        (!contrasts || all(now %in% held))
    ) {
      next
    }
    # A logical has no other order: .ame_on_reference() turns its AME round.
    if (is.logical(x) || !.levels_known(x, lv)) {
      next
    }
    if (contrasts || !(coded || first)) {
      lv <- held
    }
    x <- factor(x, union(ref, lv), exclude = NULL, ordered = is.ordered(x))
    # predict() of glmmTMB reads the contrasts set on the data.
    if (!first && !is.null(attr(d[[v]], "contrasts"))) {
      attr(x, "contrasts") <- .rows_of_levels(terms[[term]]$matrix, levels(x))
    }
    # `fct_rev(g)` takes other levels from a variable put on its own,
    # `factor(k, 1:2, c("a", "b"))` other values, and `k:x` or `strata(k)`
    # beside `factor(k)` reads it otherwise. The predictions tell, and alone
    # do for `factor(k, labels = )`, which a fit may hold on the levels of its
    # data (.freeze_labels()).
    moved <- d
    moved[[v]] <- x
    own <- list(variable = v, values = x, levels = terms[[term]]$levels)
    again <- .term_values(term, moved, fit)
    by_rank <- tryCatch(
      .labels_by_rank(str2lang(term)),
      error = function(e) FALSE
    )
    if (
      (first &&
        !by_rank &&
        .read_in_term_only(fit, v, term) &&
        identical(levels(again), lv) &&
        identical(as.character(again), as.character(x))) ||
        .same_predictions(fit, d, .reading_own(fit, term, own, d, fit), moved)
    ) {
      out[[term]] <- own
    }
  }
  out
}

# The other terms of .term_references() that hold a number or a labelled
# vector, `own` being those on levels of their own: its values are compared as
# the data have them, and take their names from the term. A model that cannot
# read them in place of the term is one case (lme4, glmmTMB, fixest, svyglm),
# `factor(k, labels = )` beside `k:x` another.
.terms_of_codes <- function(fit, d, own) {
  terms <- .term_references(fit, d)
  terms <- terms[setdiff(names(terms), names(own))]
  Filter(function(x) .is_coded(d[[x$variable]]), terms)
}

# Do the formulas of `fit` read the variable `v` in the term `term` alone?
.read_in_term_only <- function(fit, v, term) {
  only <- function(e) {
    !v %in% all.vars(e) ||
      deparse1(e) == term ||
      is.call(e) && all(vapply(.call_args(e), only, NA))
  }
  all(vapply(.ame_held(fit), only, NA))
}

# The rows of a contrast matrix for the levels `lv`, by position: a level may
# be named "".
.rows_of_levels <- function(m, lv) {
  m[match(.level_names(lv), rownames(m)), , drop = FALSE]
}

# A model and its data with each term on levels of its own put in the data
# as the variable it holds (.terms_on_own_levels()), and read there. `fit`
# is the model out of its envelope.
.on_own_levels <- function(model, data, fit = model) {
  held <- .terms_on_own_levels(fit, data)
  # predict() of a plm or a logistf codes a factor as the data do, where the
  # AME puts it at one level without its contrasts.
  coded <- if (.codes_as_data(fit)) {
    frame <- fit$model[intersect(names(fit$model), names(data))]
    names(Filter(length, lapply(frame, attr, "contrasts", exact = TRUE)))
  }
  for (v in setdiff(coded, names(held))) {
    own <- attr(fit$model[[v]], "contrasts", exact = TRUE)
    model <- .reading_variable(model, v, v, own)
  }
  values <- data
  for (term in names(held)) {
    model <- .reading_own(model, term, held[[term]], values, fit)
    data[[held[[term]]$variable]] <- held[[term]]$values
  }
  list(
    fit = model,
    data = data,
    moved = length(held) > 0L || length(coded) > 0L
  )
}

.codes_as_data <- function(fit) {
  inherits(fit, c("plm", "logistf", "flic", "flac"))
}

# `model` reading the term `own` (.terms_on_own_levels()) off its variable,
# with the contrasts the term has on the data `d`, or in the model frame, in
# the order of the levels of the variable.
.reading_own <- function(model, term, own, d, fit) {
  bare <- gsub("`", "", term) == own$variable
  if (bare && inherits(fit, "mblogit")) {
    # Its predict() gives the contrasts of the fit to the levels in order.
    return(.reading_variable(model, term, own$variable, NULL, own$levels))
  }
  if (bare && !.codes_as_data(fit)) {
    return(model)
  }
  coding <- if (bare) {
    attr(fit$model[[own$variable]], "contrasts", exact = TRUE)
  } else {
    attr(.term_values(term, d, fit), "contrasts", exact = TRUE)
  }
  if (!is.null(coding)) {
    coding <- .spicy_contrast_matrix(coding, own$levels)
    rownames(coding) <- .level_names(own$levels)
    coding <- .rows_of_levels(coding, levels(own$values))
  }
  .reading_variable(model, term, own$variable, coding)
}

# The data of a call as it names them, those .fit_on_own_levels() puts in
# their place included.
.call_data_text <- function(cl) {
  data <- cl$data %||% quote(data)
  deparse1(attr(data, "spicy_expr") %||% data)
}

# The data of a fit (.reg_call_data()), or its variables in the workspace for
# a call without `data`. NULL when there is none.
.fit_data <- function(fit) {
  d <- suppressWarnings(tryCatch(
    .reg_call_data(fit) %||%
      if (is.null(stats::getCall(fit)$data) && !.is_design_fit(fit)) {
        .cluster_data_with(fit, NULL, global = TRUE)
      },
    error = function(e) NULL
  ))
  if (is.data.frame(d)) d
}

# `fit` with the data of its call on the levels of the fit. A factor
# reordered since moved the reference of what is computed on these data
# (AME, refits), not that of the coefficients. A renamed level is left, and
# so is the call when no level moved.
.fit_on_own_levels <- function(fit) {
  quiet <- function(e) suppressWarnings(tryCatch(e, error = function(e) NULL))
  own <- .as_vglm_view(fit)
  # The levels of a fixest fit are read on its data as they stand: whether
  # they are those of the fit is asked once its levels are back.
  if (inherits(own, "fixest")) {
    own$spicy_data_changed <- FALSE
  }
  cl <- quiet(stats::getCall(fit))
  # A design holds its data itself, out of reach of a change.
  d <- if (is.call(cl) && !.is_design_fit(fit)) .fit_data(own)
  held <- if (!is.null(d)) {
    c(quiet(.levels_held(own, d)), quiet(.response_levels(own)))
  }
  tt <- quiet(stats::terms(own))
  cf <- as.character(names(quiet(stats::coef(fit))))
  for (term in names(held)) {
    v <- .term_variable(term, d, own)
    x <- if (!is.na(v)) d[[v]]
    if (!(is.factor(x) || is.character(x)) || !.levels_known(x, held[[term]])) {
      next
    }
    lv <- union(held[[term]], .level_values(x))
    # Terms of plm and ivreg have no classes, their coefficients tell.
    ord <- "ordered" %in%
      attr(tt, "dataClasses")[term] ||
      any(endsWith(cf, paste0(term, ".L")))
    # The variable as it is, on the levels of the term, or on these
    # reversed (`fct_rev(g)`): the first that gives the term its levels.
    as_fitted <- function(x) {
      nd <- d
      nd[[v]] <- x
      y <- .term_values(term, nd, own)
      identical(levels(as.factor(y)), lv) && is.ordered(y) == ord
    }
    moved <- lapply(list(lv, rev(lv)), function(l) {
      factor(x, l, exclude = NULL, ordered = ord)
    })
    if (as_fitted(x) || is.null(x <- Find(as_fitted, moved))) {
      next
    }
    attr(x, "label") <- attr(d[[v]], "label", exact = TRUE)
    d[[v]] <- x
    attr(d, "spicy_expr") <- attr(cl$data, "spicy_expr") %||%
      cl$data %||%
      quote(data)
    if (isS4(fit)) fit@call$data <- d else fit$call$data <- d
  }
  fit
}

# A `lean = TRUE` fixest fit with the environment of its call, which it does
# not keep: fixest looks for its data in its own namespace, where `d`, `l`
# and `f` are functions, and predict() fails.
.fixest_with_env <- function(fit) {
  if (inherits(fit, "fixest")) {
    fit$call_env <- fit$call_env %||% environment(fit$fml)
  }
  fit
}

# An lme4 or plm fit whose formula has a `.`, with the terms written out:
# both keep the formula as typed, and terms(), predict() and the refits fail
# on it or read it on other data, where the `.` can take the weights
# ("(weights)") or the grouping factor as a predictor. A plm formula in two
# parts is left as it is. The fit keeps its design matrix, whose columns
# take the names they have under the formula written out
# (.dot_written_out()).
.fit_without_dot <- function(fit) {
  mer <- inherits(fit, "merMod")
  if (!mer && !inherits(fit, "plm")) {
    return(fit)
  }
  f <- if (mer) {
    stats::formula(fit, fixed.only = TRUE)
  } else {
    stats::formula(fit)
  }
  if (!"." %in% all.names(f) || (!mer && "|" %in% all.names(f))) {
    return(fit)
  }
  mf <- stats::model.frame(fit)
  # The terms as the engine read them (`dot` is for plm). R warns of a
  # variable taken out (`. - id`) that a plm frame does not have.
  tt <- suppressWarnings(stats::terms(f, data = mf, dot = "previous"))
  X <- if (mer) lme4::getME(fit, "X")
  coded <- if (mer) attr(X, "contrasts") else fit$contrasts
  design <- stats::model.matrix(tt, mf, contrasts.arg = coded)
  kept <- if (mer) {
    !seq_len(ncol(design)) %in% attr(X, "col.dropped")
  } else {
    colnames(design) %in% names(stats::coef(fit))
  }
  new <- .dot_written_out(tt, mf, design, kept, coded)
  out <- new$formula
  if (!mer) {
    rename <- function(x) {
      colnames(new$design)[new$place][match(x, colnames(design)[kept])]
    }
    names(fit$coefficients) <- rename(names(fit$coefficients))
    dimnames(fit$vcov) <- lapply(dimnames(fit$vcov), rename)
    fit$call$formula <- out
    fit$formula <- attr(fit$model, "formula") <- .as_plm_formula(out)
    return(fit)
  }
  # What a prediction evaluates, and the columns of the frame that hold it.
  at <- attr(fit@frame, "terms")
  written <- stats::terms(out)
  attr(at, "predvars.fixed") <- .own_predvars(written, at)
  attr(at, "varnames.fixed") <- unique(names(.terms_variables(written)))
  attr(fit@frame, "terms") <- at
  re <- stats::formula(fit, random.only = TRUE)[[3L]]
  out[[3L]] <- call("+", out[[3L]], re)
  attr(fit@frame, "formula") <- out
  fit@call$formula <- out
  if (identical(new$design, design)) {
    return(fit)
  }
  .rename_design(fit, new$design, new$place)
}

# The variables of a terms object, or what a prediction evaluates in their
# place (`read = "predvars"`), named as the columns of a model frame.
.terms_variables <- function(tt, read = "variables") {
  columns <- vapply(as.list(attr(tt, "variables"))[-1L], deparse1, "")
  stats::setNames(as.list(attr(tt, read))[-1L], columns)
}

# What a prediction evaluates for the variables of the terms `tt`: what the
# terms `own` of the model frame have for the column of that name, a call
# also where `tt` has the column itself (`` `log(x)` ``), which no data have.
.own_predvars <- function(tt, own) {
  known <- .terms_variables(own, "predvars")
  used <- .terms_variables(tt)
  held <- names(used) %in% names(known)
  used[held] <- known[names(used)[held]]
  as.call(c(quote(list), unname(used)))
}

# The formula, without its `.`, of the terms `tt` that an engine read on the
# model frame `mf`; its design matrix (`design`), and the column there of
# each coefficient of the fit (`place`).
#
# A function of a variable written beside the `.`, `poly(x, 2)`, is a
# column of that frame too: the `design` of the fit has it as that column,
# named in backticks, and as the call. The formula has it once, as the call,
# which is how one writes it without a `.`. A term whose columns would then
# be others keeps the two: a factor is coded by all its levels beside a
# function that is no term of its own (`. + g:I(x^2)`), and the product of
# the two is a term (`(.) * log(x)`). The formula is the first that gives
# the columns `kept` of the design, those with a coefficient, in their
# order: at worst the terms of the fit, all of them, on its own variables.
.dot_written_out <- function(tt, mf, design, kept, coded) {
  vars <- .terms_variables(tt)
  name <- names(vars)
  typed <- attr(mf, "terms")
  own <- .terms_variables(typed)
  own <- own[-c(attr(typed, "response"), attr(typed, "offset"))]
  called <- name %in% names(own)[vapply(own, is.call, NA)]
  text <- function(v) unname(vapply(v, deparse1, "", backtick = TRUE))
  once <- ifelse(called, name, text(vars))
  twice <- ifelse(called & duplicated(name), .reg_tick_names(name), once)
  # The variables (rows) of each term (columns).
  used <- function(tt, n) matrix(attr(tt, "factors") > 0, n)
  own_used <- used(tt, length(vars))
  term <- attr(design, "assign")
  # A term without a coefficient is left out when it reads a column the data
  # do not have, the weights or an offset.
  written <- seq_len(ncol(own_used)) %in%
    term[kept] |
    colSums(own_used[!name %in% names(own), , drop = FALSE]) == 0
  rank <- function(x) stats::ave(seq_along(x), x, FUN = seq_along)
  key <- function(parts) vapply(parts, function(p) toString(sort(p)), "")
  apart <- logical(ncol(own_used))
  repeat {
    parts <- lapply(seq_along(apart), function(j) {
      (if (apart[j]) twice else once)[own_used[, j]]
    })
    # R writes an interaction in the order the formula first names its
    # variables: that of the fit, given ahead when its terms have another.
    named <- unlist(parts[written])
    at <- which(own_used[, written, drop = FALSE], arr.ind = TRUE)[, "row"]
    ahead <- unique(named[order(at)])
    ahead <- if (!identical(ahead, unique(named))) {
      sprintf("(%1$s) - (%1$s)", paste(ahead, collapse = " + "))
    }
    parts <- lapply(parts, unique)
    out <- stats::reformulate(
      c(
        "1",
        ahead,
        unique(vapply(parts[written], paste, "", collapse = ":")),
        once[attr(tt, "offset")]
      ),
      vars[[1L]],
      attr(tt, "intercept") == 1L,
      environment(tt)
    )
    new_tt <- stats::terms(out)
    here <- text(.terms_variables(new_tt))
    # A coding is under the name of its column, made unique for the second
    # one of a function.
    from <- (match(here, c(once, twice)) - 1L) %% length(name) + 1L
    new_coded <- stats::setNames(
      as.list(coded)[make.unique(name)[from]],
      make.unique(name[from])
    )
    new <- stats::model.matrix(
      new_tt,
      mf,
      contrasts.arg = Filter(length, new_coded)
    )
    # A column stands at the same rank of the same term.
    new_used <- used(new_tt, length(here))
    new_parts <- lapply(seq_len(ncol(new_used)), function(j) {
      here[new_used[, j]]
    })
    to <- c(0L, match(key(parts), key(new_parts)))[term + 1L]
    place <- match(
      paste(to, rank(term)),
      paste(attr(new, "assign"), rank(attr(new, "assign")))
    )
    given <- vapply(
      which(kept),
      function(j) {
        !is.na(place[j]) &&
          isTRUE(all.equal(
            design[, j],
            new[, place[j]],
            check.attributes = FALSE
          ))
      },
      NA
    )
    in_order <- all(given) && !is.unsorted(place[kept], strictly = TRUE)
    if (in_order || all(apart, written)) {
      return(list(formula = out, design = new, place = place[kept]))
    }
    other <- unique(term[kept][!given])
    if (all(apart[other])) {
      apart[] <- written[] <- TRUE
    }
    apart[other] <- TRUE
  }
}

# A merMod fit whose design matrix takes the names of the columns `place`
# of `design`, which has the same values there, with the terms, the
# contrasts and the dropped columns of `design`, which predict() reads.
.rename_design <- function(fit, design, place) {
  X <- fit@pp$X
  colnames(X) <- colnames(design)[place]
  attr(X, "assign") <- attr(design, "assign")[place]
  attr(X, "contrasts") <- attr(design, "contrasts")
  dropped <- setdiff(seq_len(ncol(design)), place)
  attr(X, "col.dropped") <- if (length(dropped)) {
    stats::setNames(dropped, colnames(design)[dropped])
  }
  if (inherits(fit, "lmerModLmerTest")) {
    dimnames(fit@vcov_beta) <- rep(list(colnames(X)), 2L)
  }
  .with_pp(fit, X = X)
}

# A merMod fit with other values for fields of its `pp` slot, which are
# read-only: the slot is made again as its copy() method does.
.with_pp <- function(fit, ...) {
  fields <- setdiff(names(lme4::merPredD$fields()), "Ptr")
  pp <- mget(fields, envir = as.environment(fit@pp$copy()))
  pp <- utils::modifyList(pp, list(...))
  fit@pp <- do.call(lme4::merPredD$new, c(pp, n = nrow(pp$V)))
  fit
}

# A merMod fit in the units of the data. Under `autoscale = TRUE`, which
# lme4 (2.0 on) advises for a predictor in large units, the model is fitted on
# centered and scaled predictors, and the fit keeps in them its design, its
# coefficients and its second derivatives. fixef() and vcov() bring their
# results back, the first not for a single predictor (lme4 2.1.0). What reads
# the fit itself does not: the marginal AME, the predictions marginaleffects
# makes at other coefficients, the df of lmerTest, the variance of pbkrtest.
.merMod_in_data_units <- function(fit) {
  X <- if (inherits(fit, "merMod")) fit@pp$X
  size <- attr(X, "scaled:scale")
  if (is.null(size)) {
    return(fit)
  }
  center <- attr(X, "scaled:center")
  one <- colnames(X) == "(Intercept)"
  if (!is.null(center) && !any(one)) {
    spicy_abort(
      c(
        "This `lme4` fit has no intercept and centered predictors.",
        "x" = "Under `autoscale = TRUE`, its model is not that of its formula.",
        "i" = "Refit it without `autoscale`."
      ),
      class = "spicy_unsupported"
    )
  }
  # The design of the data is X %*% A, and its coefficients solve(A, beta).
  i <- if (is.null(names(size))) {
    which(!one)
  } else {
    match(names(size), colnames(X))
  }
  p <- ncol(X)
  A <- diag(p)
  A[cbind(i, i)] <- size
  A[one, i] <- center %||% 0
  kept <- attributes(X)
  X <- X %*% A
  attributes(X) <- kept[!names(kept) %in% c("scaled:scale", "scaled:center")]
  fit <- .with_pp(
    fit,
    X = X,
    beta0 = solve(A, fit@pp$beta0),
    delb = solve(A, fit@pp$delb)
  )
  fit@beta <- solve(A, fit@beta)
  # The likelihood by REML depends on the units of the design.
  cmp <- c("ldRX2", "REML")
  fit@devcomp$cmp[cmp] <- fit@devcomp$cmp[cmp] + 2 * sum(log(size))
  H <- fit@optinfo$derivs$Hessian
  m <- length(fit@theta)
  if (is.matrix(H) && nrow(H) == m + p) {
    B <- diag(m + p)
    B[m + seq_len(p), m + seq_len(p)] <- A
    fit@optinfo$derivs$Hessian <- crossprod(B, H %*% B)
  }
  if (inherits(fit, "lmerModLmerTest")) {
    fit@vcov_beta <- .merMod_vcov(fit)
    fit@Jac_list <- lapply(fit@Jac_list, function(J) {
      solve(A, t(solve(A, J)))
    })
  }
  fit
}

# What the `.` of the formula of a lme4, plm or lme fit takes as a predictor
# beside those of the data: it is read on the model frame, which also holds
# the weights, the offset and, under its own name, a transformed response
# (`log(y)`). Named by the column, which no data has. Empty when no
# coefficient is of such a column, alone or in an interaction. The other
# engines read the `.` on the data, less the variables of the response.
.dot_takes <- function(fit) {
  if (!inherits(fit, c("merMod", "plm", "lme"))) {
    return(character())
  }
  # The columns the coefficients are named after, those of the frame in
  # backticks (`` z:`(weights)` ``).
  cf <- .spicy_fixed_coef_names(fit)
  vars <- unlist(regmatches(cf, gregexpr("`[^`]+`|[^:`]+", cf)))
  vars <- gsub("`", "", vars, fixed = TRUE)
  response <- structure(stats::formula(fit), class = "formula")[[2L]]
  y <- deparse1(response)
  offsets <- unique(grep("^offset[(]", vars, value = TRUE))
  cl <- stats::getCall(fit)
  argument <- function(what) {
    given <- cl[[what]]
    paste0(
      "the ",
      what,
      if (is.language(given)) sprintf(" `%s`", deparse1(given))
    )
  }
  taken <- c(
    if (is.call(response)) {
      stats::setNames(sprintf("the response `%s`", y), y)
    },
    "(weights)" = argument("weights"),
    # plm names that column as a variable of the data could be.
    if (!is.null(cl[["offset"]])) {
      stats::setNames(
        argument("offset"),
        if (inherits(fit, "plm")) "offset" else "(offset)"
      )
    },
    stats::setNames(
      sub("^offset[(](.*)[)]$", "the offset `\\1`", offsets),
      offsets
    )
  )
  taken[names(taken) %in% vars]
}

# Said once per model, whatever its columns.
.warn_dot_takes <- function(fit) {
  taken <- .dot_takes(fit)
  if (length(taken)) {
    one <- length(taken) == 1L
    spicy_warn(
      c(
        sprintf(
          "In this `%s` model, the `.` of the formula takes %s as %s.",
          .fit_class(fit),
          .fmt_and(taken),
          if (one) "a predictor" else "predictors"
        ),
        "i" = sprintf(
          "To leave %s out, write the other predictors in the formula and refit.",
          if (one) "it" else "them"
        )
      ),
      class = "spicy_caveat"
    )
  }
}

# Why such a fit has no AME and no refit on z-scored data. NULL for the
# others.
.dot_no_data <- function(fit) {
  taken <- names(.dot_takes(fit))
  if (length(taken)) {
    one <- length(taken) == 1L
    sprintf(
      "the data have no %s %s, %s of the model",
      if (one) "variable" else "variables",
      .fmt_and(sprintf("`%s`", taken)),
      if (one) "a predictor" else "predictors"
    )
  }
}


# Return the terms object for a fitted model. Falls back to a class-
# specific path for brmsfit (formula(fit) returns a brmsformula wrapper
# whose $formula slot is the actual formula) and for any S4 fit where
# stats::terms() raises on the fit directly.
.spicy_get_terms <- function(fit) {
  # flic() and flac() fits have no terms() method: terms.default()
  # returns their `terms` element, the names of the coefficients. Their
  # model frame carries the terms, which terms.logistf() reads.
  if (inherits(fit, c("flic", "flac"))) {
    return(attr(fit$model, "terms", exact = TRUE))
  }
  # Try the generic path first (lm, glm, merMod, svyglm, stanreg).
  trms <- tryCatch(stats::terms(fit), error = function(e) NULL)
  if (!is.null(trms)) {
    return(trms)
  }
  # brmsfit-specific path: unwrap the brmsformula.
  if (inherits(fit, "brmsfit")) {
    f <- tryCatch(stats::formula(fit), error = function(e) NULL)
    if (inherits(f, "brmsformula")) {
      f <- f$formula
    }
    if (!is.null(f)) {
      return(tryCatch(stats::terms(f), error = function(e) NULL))
    }
  }
  # flexsurvreg: terms() raises "no terms component nor attribute" on
  # the fit, but its model.frame carries the terms attribute. Without
  # this, detect_factor_terms() returned an empty list and factor
  # predictors lost their reference rows.
  if (inherits(fit, "flexsurvreg")) {
    return(tryCatch(
      {
        mf <- stats::model.frame(fit)
        attr(mf, "terms") %||% stats::terms(mf)
      },
      error = function(e) NULL
    ))
  }
  # A selection model: the term labels of its two equations, which
  # `labels` keys a factor header by, as for any other model.
  if (inherits(fit, "selection")) {
    tl <- unlist(lapply(c("selection", "outcome"), function(eq) {
      attr(.selection_equation_terms(fit, eq), "term.labels")
    }))
    return(tryCatch(
      stats::terms(stats::reformulate(unique(tl))),
      error = function(e) NULL
    ))
  }
  # Reachable for any non-brmsfit whose stats::terms(fit) errors:
  # trms stays NULL, the class branches are skipped, and execution
  # falls through to here.
  NULL
}


# Return the names of the FIXED-effect coefficients for a fitted model.
# Returns the human-readable names (no `b_` prefix for brms; `(Intercept)`
# in parentheses by lm convention) so downstream consumers like
# detect_factor_term_meta() can match coefficient names against the
# corresponding factor variable.
#   * lm / glm: names(coef(fit)), those dropped as aliased among them, which
#     the other classes below are asked for.
#   * merMod (lme4): names(lme4::fixef(fit)) -- coef(merMod) returns
#     BLUPs which we never want in the coefficient table.
#   * brmsfit: posterior::variables(as_draws_array(fit)) filtered to
#     `b_*`, with the prefix stripped and `b_Intercept` rewritten to
#     `(Intercept)`.
#   * stanreg: names(fit$coefficients) which already match lm/glm
#     convention.
.spicy_fixed_coef_names <- function(fit) {
  # One name per design column, not one per equation ("x:1", "x:2").
  if (inherits(fit, "spicy_vglm")) {
    return(fit$columns)
  }
  if (inherits(fit, "spicy_screen")) {
    # A bundle of fits: the union over the underlying fits, and the
    # outcomes of a table of outcomes, which name its rows.
    return(unique(c(
      unlist(lapply(fit$fits, .spicy_fixed_coef_names)),
      fit$outcomes
    )))
  }
  if (inherits(fit, "merMod")) {
    return(names(lme4::fixef(fit, add.dropped = TRUE)))
  }
  if (inherits(fit, "svyglm")) {
    return(names(fit$coefficients))
  }
  if (inherits(fit, "glmmTMB")) {
    # glmmTMB::fixef() returns a structured list with $cond/$zi/$disp
    # named numeric vectors. The frame's `coefs` table covers the
    # conditional component only; zi/disp coefficients live in
    # info$extras for advanced consumers.
    return(names(glmmTMB::fixef(fit)$cond))
  }
  if (inherits(fit, "lme")) {
    # nlme::fixef() returns a flat named numeric vector. coef(lme)
    # returns per-group random-effect-augmented coefficients, NOT the
    # fixed effects, so the generic path is wrong here.
    return(names(nlme::fixef(fit)))
  }
  if (inherits(fit, "multinom")) {
    # nnet::multinom stores coef as a matrix with one row per non-
    # reference outcome and columns = predictor names (incl. Intercept),
    # or as one vector named by them for an outcome of two categories.
    b <- stats::coef(fit)
    return(if (is.matrix(b)) colnames(b) else names(b))
  }
  if (inherits(fit, "mblogit")) {
    # The same, where coef() gives one name per equation, "B~x".
    return(colnames(fit$coefmat))
  }
  if (inherits(fit, "clm")) {
    # ordinal::clm: coef(fit) returns thresholds AND predictors mixed
    # together (1|2, 2|3, ..., tempwarm, contactyes). fit$beta is the
    # predictor coefficients only.
    return(names(fit$beta))
  }
  if (inherits(fit, c("polr", "svyolr", "clmm"))) {
    return(names(.cumulative_slopes(fit)))
  }
  if (inherits(fit, c("hurdle", "zeroinfl"))) {
    # pscl::hurdle / zeroinfl: stats::coef(fit) returns names prefixed
    # with "count_" / "zero_". The unprefixed count-component names
    # are what live in the frame's coefs table; surface those for
    # factor-meta matching.
    return(names(stats::coef(fit, model = "count")))
  }
  if (inherits(fit, "brmsfit") && spicy_pkg_available("posterior")) {
    draws_vars <- posterior::variables(posterior::as_draws_array(fit))
    b_names <- grep("^b_", draws_vars, value = TRUE)
    return(ifelse(
      b_names == "b_Intercept",
      "(Intercept)",
      sub("^b_", "", b_names)
    ))
  }
  if (inherits(fit, "stanreg") && !is.null(fit$coefficients)) {
    return(names(fit$coefficients))
  }
  names(stats::coef(fit))
}

# For a given coef name, find which factor it belongs to (if any) and
# which level / contrast suffix. Naming under `contr.treatment` is
# `<var><level>` (no separator); under `contr.poly` (R's default for
# `ordered()`) it's `<var>.L`, `<var>.Q`, `<var>.C`, `<var>^4`, ...
# For poly contrasts `factor_level` holds the suffix (e.g. ".L") --
# the renderer treats it as the sub-row label under the factor group
# header.
match_coef_to_factor <- function(
  coef_name,
  xlevels,
  codings = NULL
) {
  if (coef_name == "(Intercept)") {
    return(NULL)
  }
  # No textual guard against interaction terms: a level may legitimately
  # contain ":" (e.g. "Part-time: 50-89%"), so a name test would strand
  # such main effects outside their factor block. The matching loop below
  # decides instead -- a coef equal to `paste0(var, level)` IS a main
  # effect whatever characters the level holds, and an interaction name
  # ("x:gb", "gb:x") never equals one, so it falls through to NULL.

  # Try the longest factor name first so that when one factor's name is a
  # prefix of another (e.g. `f` and `foo`), a coef like `fooC` matches the
  # more specific `foo` before `f` -- otherwise, if the leftover suffix
  # ("ooC") happened to be a level of the shorter factor, the coef would be
  # mis-tagged to `f`.
  for (var in names(xlevels)[order(-nchar(names(xlevels)))]) {
    if (!startsWith(coef_name, var)) {
      next
    }
    suffix <- substring(coef_name, nchar(var) + 1L)
    lvls <- xlevels[[var]]
    # The coding first (`.spicy_factor_codings()`): the column "1" of
    # `contr.treatment(3, base = 2)` is the level A, that of `contr.helmert(3)`
    # is no level, whatever the names of the levels.
    cd <- codings[[var]]
    j <- match(suffix, cd$suffix)
    if (!is.na(j)) {
      return(list(
        factor_term = var,
        factor_level = cd$level[[j]],
        factor_level_pos = cd$pos[[j]]
      ))
    }
    # Treatment-contrast match: suffix equals one of the actual levels.
    # Carry the level's position in the original `levels()` vector so the
    # renderer can sort rows by factor-level order rather than alphabetical
    # order on the level string (important for factors whose level order
    # is not alphabetical, e.g. `factor(grp, levels = c("low","med","high"))`
    # alphabetizes as (high, low, med)).
    if (suffix %in% lvls) {
      return(list(
        factor_term = var,
        factor_level = suffix,
        factor_level_pos = match(suffix, lvls)
      ))
    }
    # Polynomial-contrast match: suffix is one of the poly names R
    # generates for a k-level factor under `contr.poly`. Position is
    # the polynomial degree (.L=1, .Q=2, .C=3, ^k=k) so rows render
    # as linear -> quadratic -> cubic -> ...
    poly_names <- poly_suffix_names(length(lvls))
    if (suffix %in% poly_names) {
      return(list(
        factor_term = var,
        factor_level = suffix,
        factor_level_pos = poly_suffix_degree(suffix)
      ))
    }
  }
  NULL
}

# TRUE where `x` is a polynomial-contrast suffix (".L", "^4"), FALSE on NA:
# a factor level may start with a "." too (".5").
.is_poly_suffix <- function(x) {
  grepl("^(\\.[LQC]|\\^[0-9]+)$", x)
}

# Map a polynomial-contrast suffix (".L", ".Q", ".C", "^4", ...) to its
# polynomial degree (1, 2, 3, 4, ...). Used by `match_coef_to_factor` to
# attach a sortable position to poly-coded coefficient rows.
poly_suffix_degree <- function(suffix) {
  if (identical(suffix, ".L")) {
    return(1L)
  }
  if (identical(suffix, ".Q")) {
    return(2L)
  }
  if (identical(suffix, ".C")) {
    return(3L)
  }
  if (startsWith(suffix, "^")) {
    n <- suppressWarnings(as.integer(substring(suffix, 2L)))
    if (!is.na(n)) return(n)
  }
  NA_integer_
}


# ---- Fit-statistics extraction --------------------------------------------

# Compute ALL model-level fit statistics for one fit. Returns a
# single-row data.frame with the model_id + outcome + one numeric
# column per statistic; the wide schema is constant across models
# (downstream bind_rows works without column-mismatch issues) and the
# selection requested via `show_fit_stats` happens at rendering, not
# here -- which is also what lets per-fit consumers (the univariable
# screen's r2 column) read a statistic the user did not request as a
# row.
extract_fit_stats <- function(fit, show_fit_stats, weights, model_id, outcome) {
  sm <- summary(fit)
  is_glm <- inherits(fit, "glm")

  # Variance-explained stats (lm only). For glm, R^2 / Adj. R^2 /
  # omega^2 / f^2 are not defined and stay NA -- pseudo_r2_* tokens
  # cover the equivalent reporting need.
  if (is_glm) {
    r2 <- NA_real_
    adj_r2 <- NA_real_
    omega2 <- NA_real_
    f2 <- NA_real_
  } else {
    r2 <- unname(sm$r.squared)
    adj_r2 <- unname(sm$adj.r.squared)
    df_resid_lm <- stats::df.residual(fit)
    df_effect <- length(stats::coef(fit)) - 1L
    omega2 <- compute_lm_omega2(fit, df_effect, df_resid_lm)
    f2 <- if (is.na(r2) || r2 >= 1) NA_real_ else r2 / (1 - r2)
  }

  # Pseudo-R^2 family and deviance R^2 (glm only; NA for lm), from one
  # intercept-only refit.
  pr2 <- compute_pseudo_r2_glm(fit)
  pseudo_r2_mcfadden <- pr2$mcfadden
  pseudo_r2_nagelkerke <- pr2$nagelkerke
  pseudo_r2_tjur <- pr2$tjur

  # Residual scale. For glm, `summary(fit)$sigma` does not exist; the
  # row is the square root of the dispersion estimate (sm$dispersion is
  # a variance: sigma^2 for gaussian), so a gaussian glm reads as lm
  # and a Gamma glm gives sqrt(phi), stats::sigma()'s value. For
  # families with a fixed dispersion (binomial / poisson), this is 1.
  sigma <- if (is_glm) {
    sqrt(unname(sm$dispersion %||% NA_real_))
  } else {
    unname(sm$sigma)
  }

  # RMSE -- sqrt mean squared residual. Defined for all glm
  # families on the response scale via residuals(fit, type =
  # "response"). For lm, residuals(fit) is already on the
  # response scale, so the formulae coincide.
  resid_response <- if (is_glm) {
    stats::residuals(fit, type = "response")
  } else {
    stats::residuals(fit)
  }
  # Over the rows nobs() counts: a row of weight 0 is not one.
  pos <- .positive_weight_rows(stats::weights(fit))
  if (!is.null(pos)) {
    resid_response <- resid_response[pos]
  }
  rmse <- sqrt(sum(resid_response^2) / stats::nobs(fit))
  # Under prior weights other than 1, the weighted mean of the squared
  # residuals, sqrt(sum(w e^2) / sum(w)), without a df correction: it does
  # not depend on the scale of the weights, and integer weights give the
  # RMSE of the rows repeated. A binomial fit whose weights are trials
  # (.reg_trials_weights()) and whose successes y w are whole numbers takes
  # it over the trials, so that a grouped fit (cbind() or proportions with
  # their trials) gives the RMSE of its 0/1 rows: a row of s successes in w
  # trials at fitted probability p adds s (1 - p)^2 + (w - s) p^2 =
  # w ((y - p)^2 + y (1 - y)). A continuous proportion keeps the residuals
  # alone. The response is the fitted value plus the residual, fit$y being
  # NULL under glm(y = FALSE).
  w_fit <- stats::weights(fit)
  if (!is.null(w_fit) && !all(w_fit[w_fit > 0] == 1)) {
    sq <- resid_response^2
    w_pos <- if (is.null(pos)) w_fit else w_fit[pos]
    if (is_glm && .reg_trials_weights(fit, w_pos)) {
      mu <- stats::fitted(fit)
      y_pos <- (if (is.null(pos)) mu else mu[pos]) + resid_response
      succ <- y_pos * w_pos
      if (all(abs(succ - round(succ)) < 1e-6)) {
        sq <- sq + y_pos * (1 - y_pos)
      }
    }
    rmse <- sqrt(sum(w_pos * sq) / sum(w_pos))
  }

  # Information criteria -- defined for both lm and glm.
  AIC_v <- stats::AIC(fit)
  BIC_v <- .bic_on_n(fit, if (!is.null(pos)) stats::nobs(fit))
  # AICc -- Hurvich & Tsai (1989). k = number of ESTIMATED parameters,
  # taken directly from the model's log-likelihood degrees of freedom
  # (`attr(logLik(fit), "df")`). This is exactly the count `MuMIn::AICc`
  # uses, and it gets the dispersion right per family:
  #   * lm and dispersion-ESTIMATED glm (gaussian/Gamma/inverse.gaussian/
  #     quasi-*): df = length(coef) + 1 (the residual variance/dispersion
  #     is a fitted parameter), and
  #   * fixed-dispersion glm (binomial/poisson): df = length(coef) (the
  #     dispersion is fixed at 1, NOT estimated).
  # The previous unconditional `length(coef) + 1` over-counted k by one
  # for binomial/poisson fits, inflating their AICc relative to MuMIn.
  k <- as.integer(attr(stats::logLik(fit), "df"))
  if (length(k) != 1L || is.na(k)) {
    k <- length(stats::coef(fit)) + 1L
  }
  n <- stats::nobs(fit)
  AICc_v <- if (n - k - 1L > 0L) {
    AIC_v + (2 * k * (k + 1L)) / (n - k - 1L)
  } else {
    NA_real_
  }
  deviance_v <- stats::deviance(fit)
  df_resid <- stats::df.residual(fit)

  # Counts.
  #
  # `!is.null(weights)` is not the test. `stats::weights()` returns the
  # PRIOR weights of a glm, a vector of ones on an unweighted fit --
  # never NULL -- so the sum was `n`, and "Weighted n" printed the
  # observed count as if it were a population. In a table that also
  # holds a design fit, where the row is queued for every model, it
  # read as `6194 | 200`: the second number literally true and entirely
  # misleading. On an unweighted `lm()` the same call returns NULL, so
  # that half was already `NA`. `.has_real_weights()` asks for supplied
  # weights (non-NULL and not all 1); an unweighted fit has no weighted
  # count, and the row drops itself when no model in the table has one.
  nobs_v <- stats::nobs(fit)
  weighted_nobs_v <- .weighted_n_or_na(weights)

  data.frame(
    model_id = model_id,
    outcome = outcome,
    nobs = nobs_v,
    weighted_nobs = weighted_nobs_v,
    r2 = r2,
    adj_r2 = adj_r2,
    omega2 = omega2,
    pseudo_r2_mcfadden = pseudo_r2_mcfadden,
    pseudo_r2_nagelkerke = pseudo_r2_nagelkerke,
    pseudo_r2_tjur = pseudo_r2_tjur,
    r2_deviance = pr2$r2_deviance,
    sigma = sigma,
    rmse = rmse,
    f2 = f2,
    AIC = AIC_v,
    AICc = AICc_v,
    BIC = BIC_v,
    deviance = deviance_v,
    df_residual = df_resid,
    stringsAsFactors = FALSE
  )
}


# ---- Helpers --------------------------------------------------------------

# Empty long-format frame with the canonical column structure. Used
# when a model has no factor predictors -> no reference rows to add.
empty_coefs_long <- function() {
  data.frame(
    model_id = character(0),
    outcome = character(0),
    term = character(0),
    estimate_type = character(0),
    estimate = numeric(0),
    se = numeric(0),
    ci_low = numeric(0),
    ci_high = numeric(0),
    statistic = numeric(0),
    df = numeric(0),
    df_residual = numeric(0),
    p_value = numeric(0),
    test_type = character(0),
    partial_type = character(0),
    is_singular = logical(0),
    is_intercept = logical(0),
    is_reference = logical(0),
    factor_term = character(0),
    factor_level = character(0),
    factor_level_pos = integer(0),
    stringsAsFactors = FALSE
  )
}
