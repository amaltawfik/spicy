# ---------------------------------------------------------------------------
# Phase 3: as_regression_frame() methods for Bayesian fits.
#
# Two model classes:
#   * stanreg   (rstanarm output; subclasses lm / glm via inheritance)
#   * brmsfit   (brms output; single class)
#
# Per Q1 settled in dev/design_as_regression_frame.md sections 9 + 13.1
# (Bayesian Analysis Reporting Guidelines, Kruschke 2021):
#
#   * `coefs$p_value` stays NA_real_ for Bayesian frames -- the BARG
#     explicitly declines to endorse p-value equivalents.
#   * A new `coefs$pd` column is populated with the posterior probability
#     of direction (range [0.5, 1]).
#   * Default rendered table shows estimate + 95% credible interval
#     only (pd is opt-in via show_columns).
#   * info$ci_method = "posterior_quantile" (ETI) so the renderer
#     relabels "95% CI" -> "95% CrI" in the column header.
#
# Extraction uses the `posterior` package's universal draws API:
# `as_draws_array(fit)` works for BOTH stanreg and brmsfit since
# rstanarm 2.21+ and brms 2.20+. The Bayesian helpers below operate
# on a draws_array directly, so the per-class methods only differ in
# how they identify the FIXED-effect parameter names.
#
# Design doc section 6 + section 12.4 (minimum dependency versions:
# rstanarm >= 2.21, brms >= 2.20, posterior >= 1.5).
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `stanreg` fits (rstanarm).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.stanreg <- function(
  fit,
  vcov = "posterior",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  exponentiate = FALSE,
  standardized = "none",
  model_id = "M1",
  show_columns = character(0),
  show_fit_stats = NULL,
  ...
) {
  .check_posterior_available()
  .check_rstanarm_available()
  .check_stan_sampling_algorithm(fit, "stanreg")
  # Scope refusal must run BEFORE the shared refit / pseudo gate:
  # that gate's hint recommends the algebraic flavors, which an
  # out-of-scope fit would then refuse -- a two-step dead end.
  if (!identical(standardized, "none")) {
    .stan_refuse_out_of_scope_beta(fit)
  }
  .stan_check_standardized(standardized)
  .stan_refuse_ordinal(fit)

  fam <- .stan_family(fit)
  use_hdi <- identical(ci_method, "hdi")
  # Draws-native exponentiation (self-applied, like the merMod /
  # survival frames): with the draws at hand, summarizing exp(draws)
  # is exact, so the delta approximation has no business here. (Its
  # direction of error depends on the summary: vs the posterior SD it
  # understates severalfold for wide posteriors; vs the robust MAD SD
  # spicy displays -- which discounts the heavy right tail -- it
  # typically OVERSTATES. Checked by simulation, 2026-08-06.) Same
  # link gate as .apply_exp_to_frame(), which then no-ops on
  # exp_applied = TRUE.
  exp_self <- isTRUE(exponentiate) && !identical(fam$link, "identity")
  if (exp_self) {
    .assert_exp_link_ok(fam$family, fam$link, model_id = model_id)
  }

  # rstanarm uses raw coefficient names (no `b_` prefix). `fit$coefficients`
  # is the fixed-effect coefficient summary; its names define the
  # population-level fixed effects that go into the coefs table.
  # For stan_glmer / stan_lmer fits it ALSO contains one `b[...]` entry
  # per group-level deviation (one per school, per region, ...): those
  # are not population-level coefficients and rendered as a flood of
  # flat rows -- they are excluded here, and the random structure is
  # summarized by the Random effects block below (finding c).
  coef_names <- names(fit$coefficients)
  coef_names <- coef_names[!grepl("^b\\[", coef_names)]

  coefs <- .stan_coefs(
    fit,
    coef_names,
    ci_level = ci_level,
    brms_b_prefix = FALSE,
    hdi = use_hdi,
    exponentiate = exp_self,
    standardized = standardized
  )
  beta_extras <- attr(coefs, "beta_extras")
  coefs <- .stan_attach_ame(coefs, fit, ci_level, show_columns, hdi = use_hdi)
  info <- .stan_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    class_name = "stanreg",
    random_effects = .stan_random_effects(
      fit,
      "stanreg",
      ci_level,
      hdi = use_hdi
    ),
    n_groups = .stan_n_groups(fit, "stanreg"),
    show_fit_stats = show_fit_stats,
    hdi = use_hdi,
    exp_applied = exp_self
  )
  info$extras <- c(info$extras, beta_extras)

  new_regression_frame(coefs, info, fit)
}


#' `as_regression_frame()` method for `brmsfit` fits (brms).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.brmsfit <- function(
  fit,
  vcov = "posterior",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  exponentiate = FALSE,
  standardized = "none",
  model_id = "M1",
  show_columns = character(0),
  show_fit_stats = NULL,
  ...
) {
  .check_posterior_available()
  .check_brms_available()
  .check_stan_sampling_algorithm(fit, "brmsfit")
  # Scope refusal BEFORE the shared refit / pseudo gate, whose hint
  # recommends the algebraic flavors an out-of-scope fit then refuses
  # (a two-step dead end). In-scope brmsfit fits (fixed-effects,
  # standard formula) get the same draws-native affine rescale as
  # stanreg, with the design matrix recovered through insight.
  if (!identical(standardized, "none")) {
    .brms_refuse_out_of_scope_beta(fit)
  }
  .stan_check_standardized(standardized)
  .brms_refuse_ordinal(fit)

  fam <- .stan_family(fit)
  use_hdi <- identical(ci_method, "hdi")
  exp_self <- isTRUE(exponentiate) && !identical(fam$link, "identity")
  if (exp_self) {
    .assert_exp_link_ok(fam$family, fam$link, model_id = model_id)
  }

  # brms prefixes fixed-effect parameters with `b_`. Extract the
  # `b_*` names from the draws variable list (excluding random effects
  # `r_*`, hyperparameters `sd_*` / `cor_*` / `sigma`, prior-stat
  # variables, and posterior-predictive helpers).
  draws_vars <- posterior::variables(posterior::as_draws_array(fit))
  b_names <- grep("^b_", draws_vars, value = TRUE)

  # Strip the `b_` prefix. `b_Intercept` -> "(Intercept)" by APA / lm
  # convention so the renderer treats the intercept row consistently
  # with lm / glm / lmer.
  coef_names <- ifelse(
    b_names == "b_Intercept",
    "(Intercept)",
    sub("^b_", "", b_names)
  )
  # Track the original draws-side name on each row so .stan_coefs() can
  # look the draws back up reliably (the rename happens after the
  # extraction so the order is preserved).

  coefs <- .stan_coefs(
    fit,
    coef_names,
    ci_level = ci_level,
    brms_b_prefix = TRUE,
    draws_var_map = setNames(b_names, coef_names),
    hdi = use_hdi,
    exponentiate = exp_self,
    standardized = standardized
  )
  beta_extras <- attr(coefs, "beta_extras")
  coefs <- .stan_attach_ame(coefs, fit, ci_level, show_columns, hdi = use_hdi)
  info <- .stan_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    class_name = "brmsfit",
    random_effects = .stan_random_effects(
      fit,
      "brmsfit",
      ci_level,
      hdi = use_hdi
    ),
    n_groups = .stan_n_groups(fit, "brmsfit"),
    show_fit_stats = show_fit_stats,
    hdi = use_hdi,
    exp_applied = exp_self
  )
  info$extras <- c(info$extras, beta_extras)

  new_regression_frame(coefs, info, fit)
}


# ---- Internal helpers -----------------------------------------------------

.check_posterior_available <- function() {
  .spicy_require("posterior", "A Bayesian fit")
}

.check_rstanarm_available <- function() {
  .spicy_require("rstanarm", "A stanreg fit")
}

.check_brms_available <- function() {
  .spicy_require("brms", "A brmsfit")
}

# Standardized-coefficient gate for Bayesian fits. The algebraic
# flavors are EXACT on draws (an affine map commutes with the median,
# the MAD SD, the equal-tailed quantiles and the HDI), so posthoc /
# basic / smart pass through; "refit" would re-run the MCMC sampler
# inside a table call and "pseudo" needs Var(eta-hat), which varies
# per draw (deferred) -- both refuse with the actionable alternative.
.stan_check_standardized <- function(standardized) {
  std <- standardized %||% "none"
  if (std %in% c("none", "posthoc", "basic", "smart")) {
    return(invisible(NULL))
  }
  msg <- if (identical(std, "refit")) {
    paste0(
      "\"refit\" would re-run the MCMC sampler on z-scored data ",
      "inside a table call (minutes per model)."
    )
  } else {
    paste0(
      "\"pseudo\" needs the latent variance Var(eta-hat), which ",
      "varies per posterior draw; its draws-native version is ",
      "planned."
    )
  }
  spicy_abort(
    c(
      sprintf(
        "`standardized = \"%s\"` is not available for Bayesian fits.",
        std
      ),
      "i" = msg,
      "i" = paste0(
        "Use \"posthoc\", \"basic\" or \"smart\" (exact ",
        "affine rescales of the posterior draws), or ",
        "standardize predictors before fitting (Gelman, ",
        "Hill & Vehtari 2020, ch. 12)."
      )
    ),
    class = "spicy_unsupported_standardized"
  )
}


# Scope of the validated algebraic-beta surface: fixed-effects
# lm / glm - style stanreg fits only.
#   * Multilevel fits (stan_glmer / stan_lmer / stan_nlmer /
#     stan_gamm4) are OUT: a standardized beta needs an explicit
#     sd(Y) decomposition choice (within / between / marginal) that
#     the frequentist mixed engines resolve by refitting on z-scored
#     data -- impossible here without re-running the sampler. NOTE:
#     stan_glmer subclasses glm AND lm, so mixedness must be tested
#     via lmerMod / $glmod / $jam, never via the glm class alone.
#   * Non-GLM subclasses (stan_polr, stan_betareg, stan_clogit) are
#     OUT: no validated standardized-beta convention exists for these
#     families and their frequentist analogs are refused too. NOTE:
#     stan_betareg carries a genuine family() object, so family shape
#     alone cannot exclude it either.
.stan_beta_scope <- function(fit) {
  if (inherits(fit, "lmerMod") || !is.null(fit$glmod) || !is.null(fit$jam)) {
    return("mixed")
  }
  if (!(inherits(fit, "glm") || inherits(fit, "lm"))) {
    return("other")
  }
  "ok"
}


.stan_refuse_out_of_scope_beta <- function(fit) {
  scope <- .stan_beta_scope(fit)
  if (identical(scope, "ok")) {
    return(invisible(NULL))
  }
  hint <- paste0(
    "Standardize predictors before fitting (Gelman, ",
    "Hill & Vehtari 2020, ch. 12) to report betas."
  )
  if (identical(scope, "mixed")) {
    spicy_abort(
      c(
        "`standardized` is not available for multilevel stanreg fits.",
        "i" = paste0(
          "A standardized beta needs an explicit sd(Y) ",
          "decomposition (within / between / marginal); ",
          "the frequentist mixed engines make that choice ",
          "by refitting on z-scored data, which would ",
          "re-run the MCMC sampler here."
        ),
        "i" = hint
      ),
      class = "spicy_unsupported_standardized"
    )
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "`standardized` is not available for this ",
          "stanreg fit (subclass `%s`)."
        ),
        if (length(class(fit)) > 1L) class(fit)[2L] else "unknown"
      ),
      "i" = paste0(
        "The algebraic rescale is validated for ",
        "`stan_glm` / `stan_lm`-style fits; this model ",
        "family has no standardized-beta convention and ",
        "its frequentist analog is refused too."
      ),
      "i" = hint
    ),
    class = "spicy_unsupported_standardized"
  )
}


# Scope of the brmsfit algebraic-beta surface: fixed-effects fits with
# a standard single formula, whose design matrix insight can rebuild.
# Everything is tryCatch / NULL-safe: the CI tests probe the refusal
# path with a bare class-only mock, which must reach "unrecoverable",
# never an internal error. Returns "ok" or a reason string.
.brms_beta_scope <- function(fit) {
  f <- tryCatch(stats::formula(fit), error = function(e) NULL)
  if (is.null(f)) {
    return("unrecoverable")
  }
  if (inherits(f, "mvbrmsformula")) {
    return("multivariate")
  }
  # Distributional parameters beyond the default mean part.
  if (
    length(f$pforms %||% list()) > 0L ||
      length(f$pfix %||% list()) > 0L
  ) {
    return("distributional")
  }
  ff <- f$formula
  if (!inherits(ff, "formula")) {
    return("unrecoverable") # nocov
  }
  # Group-level terms (bars). reformulas is the lme4-family parser
  # spicy already Suggests.
  bars <- tryCatch(reformulas::findbars(ff), error = function(e) NULL)
  if (length(bars) > 0L) {
    return("multilevel")
  }
  # Special terms whose design columns are not fixed-effect columns.
  rhs <- paste(deparse(ff[[3L]]), collapse = " ")
  if (grepl("\\b(mo|me|mi|s|t2|gp)\\(", rhs)) {
    return("special")
  }
  if (is.null(fit$data)) {
    return("unrecoverable")
  }
  "ok"
}


.brms_refuse_out_of_scope_beta <- function(fit) {
  scope <- .brms_beta_scope(fit)
  if (identical(scope, "ok")) {
    return(invisible(NULL))
  }
  why <- switch(
    scope,
    multilevel = paste0(
      "a multilevel fit needs an explicit sd(Y) ",
      "decomposition (within / between / ",
      "marginal) that no field convention ",
      "settles"
    ),
    distributional = paste0(
      "distributional parameter formulas have ",
      "no single design matrix to rescale ",
      "against"
    ),
    multivariate = "multivariate formulas have one design per response",
    special = paste0(
      "special terms (mo() / me() / mi() / s() / ",
      "t2() / gp()) do not reduce to rescalable ",
      "fixed-effect columns"
    ),
    paste0(
      "the fixed-effect design matrix could not be recovered ",
      "from this fit"
    )
  )
  spicy_abort(
    c(
      sprintf(
        "`standardized` is not available for `brmsfit` fits like this one (%s).",
        scope
      ),
      "i" = paste0("Reason: ", why, "."),
      "i" = paste0(
        "Standardize predictors before fitting (Gelman, ",
        "Hill & Vehtari 2020, ch. 12) to report betas."
      )
    ),
    class = "spicy_unsupported_standardized"
  )
}


# Factor-derived design columns for a brmsfit: the
# detect_factor_design_cols() rule (pure factor main effects), sourced
# from the brms formula / data pair -- model.frame(tt, data) also
# materializes inline factor() columns, so those are caught too.
.brms_factor_design_cols <- function(fit, mm) {
  tt <- stats::delete.response(stats::terms(stats::formula(fit)$formula))
  mf <- stats::model.frame(tt, data = fit$data)
  xlev <- stats::.getXlevels(tt, mf)
  if (length(xlev) == 0L) {
    return(integer(0))
  }
  assign_vec <- attr(mm, "assign")
  term_labels <- attr(tt, "term.labels")
  out <- integer(0)
  for (i in seq_along(assign_vec)) {
    ti <- assign_vec[i]
    if (ti == 0L) {
      next
    }
    if (term_labels[ti] %in% names(xlev)) out <- c(out, i)
  }
  out
}


# Per-coefficient algebraic scale factors for the Bayesian beta rows,
# via the same single-source helper as the lm / glm engines
# (.algebraic_scale_factors), mapped onto the frame's coefficient
# order by design-column name. Gaussian fits divide by sd(y) (the lm
# convention); every other family standardizes predictors only on the
# link scale (the glm convention, sd_y_div = 1).
.stan_beta_scale_factors <- function(fit, coef_names, method) {
  is_brms <- inherits(fit, "brmsfit")
  if (is_brms) {
    # brms exposes neither model.matrix() nor $xlevels; insight
    # rebuilds the fixed-effects design WITH the "assign" attribute
    # (probed 2026-07-21, dev/brmsfit_beta_spec.md). Factor metadata
    # comes from the formula / data pair. Before insight 1.8.0 the
    # matrix left out the columns of an interaction or a transformed
    # term (measured 2026-12-17): the floor of insight is 1.8.0.
    .spicy_require(
      "insight",
      "Standardized coefficients for a brmsfit",
      info = "insight recovers the design matrix of the fit."
    )
    mm <- tryCatch(insight::get_modelmatrix(fit), error = function(e) NULL)
    factor_cols <- tryCatch(
      .brms_factor_design_cols(fit, mm),
      error = function(e) NULL
    )
  } else {
    mm <- tryCatch(stats::model.matrix(fit), error = function(e) NULL)
    factor_cols <- tryCatch(
      detect_factor_design_cols(fit),
      error = function(e) NULL
    )
  }
  if (is.null(mm) || is.null(colnames(mm)) || is.null(factor_cols)) {
    # nocov start
    spicy_abort(
      c(
        paste0(
          "Standardized coefficients need the fit's design ",
          "matrix and factor metadata, which could not be ",
          "recovered from this Bayesian fit."
        ),
        "i" = paste0(
          "Standardize predictors before fitting (Gelman, ",
          "Hill & Vehtari 2020, ch. 12) to report betas."
        )
      ),
      class = "spicy_unsupported_standardized"
    ) # nocov end
  }
  # brmsfit only: every non-intercept coefficient must map onto a
  # design column by name -- an unmatched name would silently en-dash
  # the whole beta column (the stanreg NA policy exists for aliased
  # terms, a different situation).
  if (is_brms) {
    unmatched <- setdiff(setdiff(coef_names, "(Intercept)"), colnames(mm))
    if (length(unmatched) > 0L) {
      spicy_abort(
        c(
          paste0(
            "Standardized coefficients: the recovered brms ",
            "design matrix does not carry column(s) ",
            paste(.quote_val(unmatched), collapse = ", "),
            "."
          ),
          "i" = paste0(
            "Standardize predictors before fitting ",
            "(Gelman, Hill & Vehtari 2020, ch. 12) to ",
            "report betas."
          )
        ),
        class = "spicy_unsupported_standardized"
      )
    }
  }
  # A row of prior weight 0 is not an observation: the SDs are taken on
  # the other rows. The weights are those of the fit, row for row with
  # its design, times its trials.
  w <- .bayes_fit_weights(fit)$w
  rows <- .positive_weight_rows(as.numeric(w))
  if (!is.null(rows)) {
    if (length(rows) != nrow(mm)) {
      # nocov start (the weights of a fit are one per row of its design)
      spicy_abort(
        paste0(
          "Standardized coefficients: the prior weights of the fit do ",
          "not match the rows of its design matrix."
        ),
        class = "spicy_unsupported_standardized"
      )
      # nocov end
    }
    mm <- mm[rows, , drop = FALSE]
  }
  # Under weights, the weighted SDs of .std_weights(), as for lm and glm.
  sw <- .std_weights(fit, w)
  if (!is.null(sw) && !is.null(rows)) {
    sw$w <- sw$w[rows]
  }
  fam <- .stan_family(fit)
  sd_y_div <- if (identical(fam$family, "gaussian")) {
    y <- if (is_brms) {
      # model.frame(brmsfit) is the raw data frame with no terms
      # attribute, so model.response() cannot work; read the response
      # by name. A silent sd_y_div = 1 here would inflate every
      # gaussian beta by sd(y) (2026-07-19 review finding) -- refuse
      # instead when the response cannot be recovered.
      # The variables of the response side, without those of its
      # addition terms: insight::find_response() also names the
      # variable of `| weights(w)`.
      dv <- tryCatch(
        all.vars(brms::brmsterms(fit$formula)$respform),
        error = function(e) NULL
      )
      if (is.character(dv) && length(dv) == 1L && dv %in% names(fit$data)) {
        fit$data[[dv]]
      } else {
        NULL # nocov
      }
    } else {
      tryCatch(
        stats::model.response(stats::model.frame(fit)),
        error = function(e) NULL
      )
    }
    if (!is.numeric(y)) {
      spicy_abort(
        c(
          paste0(
            "Standardized coefficients for a Gaussian Bayesian ",
            "fit need the numeric response to compute sd(y), ",
            "which could not be recovered."
          ),
          "i" = paste0(
            "Standardize predictors before fitting ",
            "(Gelman, Hill & Vehtari 2020, ch. 12) to ",
            "report betas."
          )
        ),
        class = "spicy_unsupported_standardized"
      )
    }
    if (!is.null(rows)) {
      y <- y[rows]
    }
    .sd_std(y, sw)
  } else {
    1
  }
  sf_all <- .algebraic_scale_factors(
    mm,
    factor_cols,
    factor_treatment = if (identical(method, "basic")) {
      "scale"
    } else {
      "unscaled"
    },
    input_scaling = if (identical(method, "smart")) {
      "gelman"
    } else {
      "sd"
    },
    sd_y_div = sd_y_div,
    sw = sw
  )
  # NA for any frame coefficient without a matching design column
  # (renders as an en-dash, mirroring aliased terms).
  unname(sf_all[coef_names])
}


# Attach draws-native AME rows (finding M2 resolved): posterior
# median / MAD SD / ETI-or-HDI of the avg_slopes() draws, computed by
# .compute_bayes_ame_table() through the shared attach path. The
# shared row-builder stamps test_type = "z" and df = Inf (the
# frequentist Wald convention); a posterior has neither, so those are
# blanked here -- statistic and p_value are already NA and the
# renderer dashes their cells.
.stan_attach_ame <- function(coefs, fit, ci_level, show_columns, hdi) {
  n_before <- nrow(coefs)
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = "model",
    hdi = hdi
  )
  if (nrow(coefs) > n_before) {
    ame_i <- coefs$estimate_type == "ame"
    coefs$test_type[ame_i] <- NA_character_
    coefs$df[ame_i] <- NA_real_
  }
  coefs
}


# The draws of the Bayesian R2 of a grouped binomial fit, on its 0/1
# trials: the variance of the fitted probabilities over the variance plus
# the mean of p (1 - p), the definition of rstanarm and brms for a 0/1
# outcome. Their R2 of a grouped fit is that of the numbers of successes,
# n p, whose variance is also that of n: a model without predictors has
# one well above 0.
.bayes_r2_trials <- function(fit, trials) {
  p <- if (inherits(fit, "brmsfit")) {
    sweep(brms::posterior_epred(fit), 2L, trials, "/")
  } else {
    rstanarm::posterior_epred(fit)
  }
  p <- p[, trials > 0, drop = FALSE]
  n <- trials[trials > 0]
  mean_p <- as.vector(p %*% n) / sum(n)
  var_p <- as.vector((p - mean_p)^2 %*% n) / (sum(n) - 1)
  var_p / (var_p + as.vector((p * (1 - p)) %*% n) / sum(n))
}


# An ordinal rstanarm::stan_polr() fit (more than two outcome levels,
# where rstanarm keeps the link as a bare string instead of a family)
# is outside the Bayesian scope, the lm / glm-style models: it would be
# read as a gaussian model, without its cut-points, and its defaults
# would fail on the ordinal fit statistics. A binary stan_polr carries a
# binomial family and is a glm-style model, so it stays in.
.stan_refuse_ordinal <- function(fit) {
  if (!(inherits(fit, "polr") && is.character(fit$family))) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "Ordinal `rstanarm::stan_polr()` models are not supported.",
      "i" = paste0(
        "Bayesian models are tabulated for linear and generalized linear ",
        "families; an ordinal outcome is supported for `MASS::polr()` and ",
        "`ordinal::clm()` fits."
      )
    ),
    class = "spicy_unsupported"
  )
}


# A brms fit of an ordinal family (cumulative, sratio, cratio, acat) or of
# a family with one linear predictor per category (categorical,
# multinomial, and the compositional dirichlet, dirichlet2 and
# logistic_normal) is outside the Bayesian scope too: read as a
# regression, its cut-points (or the coefficients of every category, in
# one column) printed as plain coefficients, exponentiated as odds ratios,
# beside a Bayesian R2 that treats the categories as numbers.
.brms_refuse_ordinal <- function(fit) {
  fam <- fit$family
  family <- if (is.list(fam)) fam$family else NULL
  ordinal <- c("cumulative", "sratio", "cratio", "acat")
  compositional <- c("dirichlet", "dirichlet2", "logistic_normal")
  if (
    !is.character(family) ||
      length(family) != 1L ||
      !family %in% c(ordinal, "categorical", "multinomial", compositional)
  ) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "%s `brms` models (family `%s`) are not supported.",
        if (family %in% ordinal) {
          "Ordinal"
        } else if (family %in% compositional) {
          "Compositional"
        } else if (identical(family, "multinomial")) {
          "Multinomial"
        } else {
          "Categorical"
        },
        family
      ),
      # A compositional outcome has no frequentist counterpart to point
      # to: the hint stops at the Bayesian scope.
      "i" = paste0(
        "Bayesian models are tabulated for linear and generalized linear ",
        if (family %in% compositional) {
          "families."
        } else {
          paste0(
            "families; an ordinal outcome is supported for `MASS::polr()` ",
            "and `ordinal::clm()` fits, a categorical one for ",
            "`nnet::multinom()` fits."
          )
        }
      )
    ),
    class = "spicy_unsupported"
  )
}


# Variational / optimizing fits (algorithm = "meanfield", "fullrank",
# "optimizing", "laplace", ...) are legitimate stanreg / brmsfit
# objects but carry an APPROXIMATE posterior: the draws extractor
# errors deep inside rstanarm with an internal message, and the
# MCMC convergence guard would vacuously pass on VB draws. Refuse
# upfront with an actionable hint; genuine VB support (approximate-
# posterior disclosure, k-hat diagnostics) is deliberate future work.
.check_stan_sampling_algorithm <- function(fit, class_name) {
  algo <- tryCatch(fit$algorithm, error = function(e) NULL)
  if (is.null(algo) || identical(algo, "sampling")) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "table_regression() summarizes MCMC posteriors; this ",
          "%s fit used `algorithm = \"%s\"`."
        ),
        class_name,
        algo
      ),
      "i" = paste0(
        "Refit with `algorithm = \"sampling\"` (MCMC) to ",
        "tabulate it."
      )
    ),
    class = "spicy_unsupported"
  )
}

# Column schema for the Bayesian coefs table, defined ONCE. The main
# builder (.stan_coefs), the reference-row synthesizer
# (.stan_reference_rows) and the empty-frame fallback must all emit
# exactly these columns in exactly this order or the rbind() that
# joins them stops the whole table (the factor-predictor crash the
# 2026-07 expert audit caught).
.stan_coefs_schema <- c(
  "term",
  "parent_var",
  "label",
  "factor_level_pos",
  "is_ref",
  "estimate_type",
  "estimate",
  "std_error",
  "df",
  "statistic",
  "p_value",
  "pd",
  "rhat",
  "ess_bulk",
  "ess_tail",
  "mcse",
  "ci_lower",
  "ci_upper",
  "test_type"
)

# Shortest interval containing `level` of the draws -- the highest-
# density interval of a unimodal posterior. Kruschke (2015, DBDA2e)
# HDIofMCMC: among all windows of ceiling(level * n) consecutive
# sorted draws, take the narrowest (same algorithm as bayestestR).
.hdi_interval <- function(x, level) {
  x <- sort.int(as.numeric(x))
  n <- length(x)
  k <- ceiling(level * n)
  if (k >= n) {
    return(c(x[1L], x[n])) # nocov
  }
  widths <- x[(k + 1L):n] - x[seq_len(n - k)]
  i <- which.min(widths)
  c(x[i], x[i + k])
}


# Build the coefs tibble for a Bayesian fit.
#
# Inputs:
#   fit               -- the original fit (stanreg or brmsfit), used for
#                        factor metadata via the polymorphic accessors
#                        and reference-row synthesis.
#   coef_names        -- the human-readable coefficient names (with
#                        "(Intercept)" instead of brms's "b_Intercept",
#                        and no `b_` prefix on the other rows).
#   ci_level          -- equal-tailed credible interval level
#                        (default 0.95).
#   brms_b_prefix     -- TRUE for brmsfit, FALSE for stanreg. Used to
#                        translate human-readable coef names back to
#                        the draws-side variable names for lookup.
#   draws_var_map     -- named character; names = human coef names,
#                        values = draws-side variable names. Required
#                        when brms_b_prefix = TRUE.
#
# Per Q1: p_value stays NA_real_; pd is populated; ci_method
# is "posterior_quantile" (ETI) so the renderer relabels "95% CI"
# -> "95% CrI" in the column header ("95% HDI" under hdi = TRUE).
#
# Summary conventions (ROS ch. 5; rstanarm print): B = posterior
# median, SE = posterior MAD SD -- the scaled median absolute
# deviation (stats::mad, default constant 1.4826), equal to the
# posterior SD for a normal posterior and robust to skew otherwise.
.stan_coefs <- function(
  fit,
  coef_names,
  ci_level,
  brms_b_prefix = FALSE,
  draws_var_map = NULL,
  hdi = FALSE,
  exponentiate = FALSE,
  standardized = "none"
) {
  draws <- posterior::as_draws_array(fit)

  # Map human-readable name -> draws-side variable name.
  draws_names <- if (brms_b_prefix) {
    if (is.null(draws_var_map)) {
      spicy_abort(
        "Internal: brmsfit path requires draws_var_map.",
        class = "spicy_internal"
      )
    }
    unname(draws_var_map[coef_names])
  } else {
    coef_names
  }

  # Subset draws to the fixed-effect parameters in the canonical order.
  b_draws <- posterior::subset_draws(draws, variable = draws_names)

  # Rank-based sampler diagnostics (Vehtari et al. 2021). R-hat and
  # the bulk / tail ESS are rank-normalized, so they are invariant
  # under the strictly monotone exp() transform applied further down:
  # computing them once on the link scale is exact for both scales.
  diag_sm <- posterior::summarise_draws(
    b_draws,
    "rhat",
    "ess_bulk",
    "ess_tail"
  )

  # All point / dispersion / interval summaries come from the pooled
  # draws matrix (chains collapsed, in draws_names column order).
  drm <- posterior::as_draws_matrix(b_draws)

  # pd = max(P(theta > 0), P(theta < 0)), from the LINK-scale draws
  # (after exp() every draw is positive and pd would degenerate to 1).
  pd_vec <- vapply(
    seq_along(draws_names),
    function(i) {
      d <- drm[, i]
      if (length(d) == 0L) {
        return(NA_real_) # nocov
      }
      p_pos <- mean(d > 0)
      p_neg <- mean(d < 0)
      max(p_pos, p_neg)
    },
    numeric(1)
  )

  lo_pr <- (1 - ci_level) / 2
  hi_pr <- 1 - lo_pr
  est <- apply(drm, 2, stats::median)
  se <- apply(drm, 2, stats::mad)
  ci_mat <- apply(drm, 2, function(x) {
    if (isTRUE(hdi)) {
      .hdi_interval(x, ci_level)
    } else {
      unname(stats::quantile(x, probs = c(lo_pr, hi_pr), names = FALSE))
    }
  })
  ci_lower <- ci_mat[1L, ]
  ci_upper <- ci_mat[2L, ]

  # MCSE of the DISPLAYED point estimate -- the Monte Carlo standard
  # error of the posterior median (Vehtari et al. 2021; Bayesian
  # Workflow sec. 11.6 makes it the criterion for how many digits a
  # table may honestly show). Computed per chain-aware draws; under
  # exponentiate it is recomputed on the exponentiated draws below
  # (the median MCSE is not transformation-invariant).
  mcse_vec <- tryCatch(
    vapply(
      seq_along(draws_names),
      function(i) {
        posterior::mcse_median(posterior::subset_draws(
          b_draws,
          variable = draws_names[i]
        ))
      },
      numeric(1)
    ),
    error = function(e) rep(NA_real_, length(draws_names)) # nocov
  )

  # Link-scale copies for the beta rows: standardization is an affine
  # map of the LINK-scale draws, so it must scale these values even
  # when the B rows are exponentiated below (beta is never
  # exponentiated -- the shared column contract).
  link_est <- est
  link_se <- se
  link_lo <- ci_lower
  link_hi <- ci_upper

  if (isTRUE(exponentiate)) {
    # Draws-native exponentiation. exp() commutes with the median and
    # the equal-tailed quantile bounds (strictly monotone), so those
    # are transformed directly; the HDI is NOT transformation-
    # invariant and is recomputed on the exponentiated draws; the
    # MAD SD is computed on the exponentiated draws -- exact, where
    # the delta ratio (exp(B) x SE) is only a narrow-posterior
    # approximation (vs the posterior SD it understates severalfold
    # for wide posteriors; vs the displayed MAD SD, which discounts
    # the heavy right tail, it typically overstates).
    drm_exp <- exp(drm)
    est <- exp(est)
    se <- apply(drm_exp, 2, stats::mad)
    if (isTRUE(hdi)) {
      ci_mat <- apply(drm_exp, 2, .hdi_interval, level = ci_level)
      ci_lower <- ci_mat[1L, ]
      ci_upper <- ci_mat[2L, ]
    } else {
      ci_lower <- exp(ci_lower)
      ci_upper <- exp(ci_upper)
    }
    mcse_vec <- tryCatch(
      vapply(
        seq_along(draws_names),
        function(i) {
          posterior::mcse_median(exp(posterior::subset_draws(
            b_draws,
            variable = draws_names[i]
          )))
        },
        numeric(1)
      ),
      error = function(e) rep(NA_real_, length(draws_names)) # nocov
    )
  }

  # Factor metadata: only meaningful when the fit has a model frame
  # (stanreg always; brmsfit via brms::standata or formula parsing).
  # We try the polymorphic accessor first; if it fails (some Bayesian
  # fits do not carry xlevels), we degrade gracefully and treat every
  # predictor as non-factor (parent_var = label = term).
  factor_meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) {
    NULL
  })
  if (is.null(factor_meta)) {
    factor_meta <- setNames(replicate(length(coef_names), NULL), coef_names)
  }
  ft <- vapply(
    coef_names,
    function(n) {
      factor_meta[[n]]$factor_term %||% NA_character_
    },
    character(1)
  )
  lvl <- vapply(
    coef_names,
    function(n) {
      factor_meta[[n]]$factor_level %||% NA_character_
    },
    character(1)
  )
  pos <- vapply(
    coef_names,
    function(n) {
      factor_meta[[n]]$factor_level_pos %||% NA_integer_
    },
    integer(1)
  )

  parent_var <- ifelse(is.na(ft), coef_names, ft)
  label <- ifelse(is.na(lvl), coef_names, lvl)

  coefs <- data.frame(
    term = coef_names,
    parent_var = parent_var,
    label = label,
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, length(coef_names)),
    estimate_type = rep("B", length(coef_names)),
    estimate = est,
    std_error = se,
    df = rep(NA_real_, length(coef_names)),
    statistic = rep(NA_real_, length(coef_names)),
    p_value = rep(NA_real_, length(coef_names)),
    pd = pd_vec,
    rhat = as.numeric(diag_sm$rhat),
    ess_bulk = as.numeric(diag_sm$ess_bulk),
    ess_tail = as.numeric(diag_sm$ess_tail),
    mcse = as.numeric(mcse_vec),
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    test_type = rep(NA_character_, length(coef_names)),
    stringsAsFactors = FALSE
  )
  coefs <- coefs[, .stan_coefs_schema]

  # Reference-level rows mirror the lm / glm / merMod / svyglm pattern.
  ref_rows <- .stan_reference_rows(fit, has_pd = TRUE)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }

  # Standardized beta rows: an EXACT affine rescale of the link-scale
  # draws summaries -- median, MAD SD, and both interval flavors all
  # commute with beta = b x factor (factors are positive SD ratios),
  # so no draws are re-summarized. The intercept's beta is mechanical
  # and set NA (house convention); diagnostics stay on the B rows.
  std <- standardized %||% "none"
  if (std %in% c("posthoc", "basic", "smart")) {
    sf <- .stan_beta_scale_factors(fit, coef_names, std)
    beta_est <- link_est * sf
    beta_se <- link_se * sf
    beta_lo <- link_lo * sf
    beta_hi <- link_hi * sf
    if (identical(coef_names[1L], "(Intercept)")) {
      beta_est[1L] <- NA_real_
      beta_se[1L] <- NA_real_
      beta_lo[1L] <- NA_real_
      beta_hi[1L] <- NA_real_
    }
    beta_rows <- data.frame(
      term = coef_names,
      parent_var = parent_var,
      label = label,
      factor_level_pos = as.integer(pos),
      is_ref = rep(FALSE, length(coef_names)),
      estimate_type = rep("beta", length(coef_names)),
      estimate = beta_est,
      std_error = beta_se,
      df = rep(NA_real_, length(coef_names)),
      statistic = rep(NA_real_, length(coef_names)),
      p_value = rep(NA_real_, length(coef_names)),
      pd = rep(NA_real_, length(coef_names)),
      rhat = rep(NA_real_, length(coef_names)),
      ess_bulk = rep(NA_real_, length(coef_names)),
      ess_tail = rep(NA_real_, length(coef_names)),
      mcse = rep(NA_real_, length(coef_names)),
      ci_lower = beta_lo,
      ci_upper = beta_hi,
      test_type = rep(NA_character_, length(coef_names)),
      stringsAsFactors = FALSE
    )[, .stan_coefs_schema]
    # Beta reference placeholders mirror the B ones (en-dash parity
    # on the reference line under the beta columns).
    if (nrow(ref_rows) > 0L) {
      beta_ref <- ref_rows
      beta_ref$estimate_type <- "beta"
      beta_rows <- rbind(beta_rows, beta_ref)
    }
    coefs <- rbind(coefs, beta_rows)
    # What the note says of the betas: `.stan_beta_scale_factors()` divides
    # by SD(Y) for this family only.
    attr(coefs, "beta_extras") <- list(
      standardized_used = std,
      standardized_outcome = identical(
        .stan_family(fit)$family,
        "gaussian"
      )
    )
  }

  coefs
}


# Reference rows for treatment-coded factor predictors. Shares the
# pattern with the frequentist methods but adds the `pd` column to
# match the Bayesian coefs schema.
.stan_reference_rows <- function(fit, has_pd) {
  fts <- tryCatch(detect_factor_terms(fit), error = function(e) list())
  if (length(fts) == 0L) {
    return(.empty_coefs_frame_with_pd(has_pd))
  }
  rows <- list()
  for (ft in fts) {
    if (!isTRUE(ft$reference_dropped)) {
      next
    }
    ref_lvl <- ft$reference_level
    term_name <- paste0(ft$factor_term, ref_lvl)
    # Named as the coefficients of the other levels are.
    if (inherits(fit, "brmsfit")) {
      term_name <- .brms_coef_names(term_name)
    }
    ref_pos <- match(ref_lvl, ft$levels) %||% NA_integer_
    row <- data.frame(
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
    if (has_pd) {
      # A reference level has no sampled parameter: pd and the
      # sampler diagnostics are structurally NA, not zero.
      row$pd <- NA_real_
      row$rhat <- NA_real_
      row$ess_bulk <- NA_real_
      row$ess_tail <- NA_real_
      row$mcse <- NA_real_
    }
    # Reorder to the shared schema so the rbind() with the main
    # coefs table cannot drift (the factor-predictor crash).
    row <- row[, .stan_coefs_schema]
    rows[[length(rows) + 1L]] <- row
  }
  if (length(rows) == 0L) {
    return(.empty_coefs_frame_with_pd(has_pd))
  }
  do.call(rbind, rows)
}

.empty_coefs_frame_with_pd <- function(has_pd) {
  base <- .empty_coefs_frame()
  if (isTRUE(has_pd)) {
    base$pd <- numeric(0)
    base$rhat <- numeric(0)
    base$ess_bulk <- numeric(0)
    base$ess_tail <- numeric(0)
    base$mcse <- numeric(0)
    base <- base[, .stan_coefs_schema]
  }
  base
}


# Build the info list for a Bayesian fit.
.stan_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  class_name,
  random_effects = NULL,
  n_groups = NULL,
  show_fit_stats = NULL,
  hdi = FALSE,
  exp_applied = FALSE
) {
  fam <- .stan_family(fit)
  dv <- .stan_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  # The Bayesian interval IS a posterior summary, whatever ci_method
  # the orchestrator's frequentist default carried: say so
  # unconditionally, truthfully -- this also drives the "95% CrI"
  # (equal-tailed, the default) or "95% HDI" column header.
  ci_method <- if (isTRUE(hdi)) "posterior_hdi" else "posterior_quantile"

  # Bayesian fit statistics, per the field consensus (BDA3 ch. 7:
  # elpd is THE generic predictive-accuracy measure; Gelman et al.
  # 2019: the Bayesian R^2 as the descriptive analog; Bayes factors
  # deliberately absent -- BDA3 sec. 7.4 recommends against them for
  # this use). r2_bayes is cheap (~0.4 s) and part of the Bayesian
  # DEFAULT; the loo pair (~2 s, PSIS-LOO) computes only on request.
  want <- function(tok) !is.null(show_fit_stats) && tok %in% show_fit_stats
  r2_bayes <- if (is.null(show_fit_stats) || want("r2_bayes")) {
    tryCatch(
      {
        trials <- .bayes_fit_weights(fit)$trials
        dr <- if (
          !is.null(trials) &&
            .stan_family(fit)$family %in% c("binomial", "beta_binomial")
        ) {
          .bayes_r2_trials(fit, trials)
        } else if (identical(class_name, "stanreg")) {
          rstanarm::bayes_R2(fit)
        } else {
          as.numeric(brms::bayes_R2(fit, summary = FALSE))
        }
        stats::median(dr)
      },
      error = function(e) NA_real_
    )
  } else {
    NA_real_
  }
  loo_pair <- if (want("elpd_loo") || want("looic")) {
    tryCatch(
      {
        # The loo warning is suppressed because spicy owns the
        # messaging -- but the Pareto-k diagnostics that decide whether
        # PSIS-LOO is even reliable are HARVESTED, not silenced: high-k
        # fits get a footer caveat + classed warning below. The
        # reliability threshold is the sample-size-specific
        # min(1 - 1/log10(S), 0.7) of Vehtari et al. (2024) -- the same
        # bound loo's own print uses, so the table never contradicts a
        # user's loo(fit) output (equals 0.7 for S >= ~2200 draws,
        # stricter for shorter chains).
        l <- suppressWarnings(loo::loo(fit))
        k <- l$diagnostics$pareto_k
        s_draws <- tryCatch(
          as.integer(attr(l, "dims")[1L]),
          error = function(e) NA_integer_
        )
        k_thr <- if (is.finite(s_draws) && s_draws > 10L) {
          min(1 - 1 / log10(s_draws), 0.7)
        } else {
          0.7 # nocov
        }
        list(
          elpd = unname(l$estimates["elpd_loo", "Estimate"]),
          looic = unname(l$estimates["looic", "Estimate"]),
          elpd_se = unname(l$estimates["elpd_loo", "SE"]),
          n_bad_k = sum(k > k_thr, na.rm = TRUE),
          n_k = length(k),
          k_thr = k_thr
        )
      },
      error = function(e) {
        # A failed computation must never degrade to a silently absent
        # row (pre-1.0 policy): say what failed and what is missing.
        spicy_warn(
          sprintf(
            paste0(
              "PSIS-LOO failed for outcome %s (%s); the ",
              "requested ELPD / LOOIC rows are omitted."
            ),
            dv,
            conditionMessage(e)
          ),
          class = c("spicy_bayes_diagnostics", "spicy_caveat")
        )
        list(
          elpd = NA_real_,
          looic = NA_real_,
          elpd_se = NA_real_,
          n_bad_k = NA_integer_,
          n_k = NA_integer_,
          k_thr = NA_real_
        )
      }
    )
  } else {
    list(
      elpd = NA_real_,
      looic = NA_real_,
      elpd_se = NA_real_,
      n_bad_k = NA_integer_,
      n_k = NA_integer_,
      k_thr = NA_real_
    )
  }
  waic_pair <- if (want("waic")) {
    tryCatch(
      {
        # Same policy for WAIC: loo::waic()'s p_waic > 0.4 warning is
        # muted but its substance is surfaced (footer + classed
        # warning), and the SE travels with the estimate -- an
        # information criterion without its SE cannot support a
        # comparison judgment (Vehtari et al. 2017).
        w <- suppressWarnings(loo::waic(fit))
        list(
          waic = unname(w$estimates["waic", "Estimate"]),
          waic_se = unname(w$estimates["waic", "SE"]),
          n_bad_p = sum(w$pointwise[, "p_waic"] > 0.4, na.rm = TRUE)
        )
      },
      error = function(e) {
        spicy_warn(
          sprintf(
            paste0(
              "WAIC failed for outcome %s (%s); the requested ",
              "WAIC row is omitted."
            ),
            dv,
            conditionMessage(e)
          ),
          class = c("spicy_bayes_diagnostics", "spicy_caveat")
        )
        list(waic = NA_real_, waic_se = NA_real_, n_bad_p = NA_integer_)
      }
    )
  } else {
    list(waic = NA_real_, waic_se = NA_real_, n_bad_p = NA_integer_)
  }

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_bayes = r2_bayes,
    elpd_loo = loo_pair$elpd,
    looic = loo_pair$looic,
    waic = waic_pair$waic,
    aic = NA_real_,
    bic = NA_real_,
    # A posterior has no maximized log-likelihood: logLik() of a brmsfit
    # is the draws x observations matrix of pointwise log densities, and
    # a stanreg reaches logLik.glm(). NA, like the AIC, and never computed.
    log_lik = NA_real_,
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = as.integer(tryCatch(stats::nobs(fit), error = function(e) {
      NA_integer_
    }))
  )

  supports <- list(
    # Draws-native AME (finding M2 resolved): posterior median +
    # MAD SD + ETI-or-HDI of the avg_slopes() draws; no z / p (the
    # ame_p cells dash, mirroring the B-row p policy).
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = FALSE,
    exponentiate = !identical(fam$link, "identity"),
    standardise_refit = FALSE, # refit would re-run the sampler.
    # The algebraic flavors (posthoc / basic / smart) are exact affine
    # rescales of the draws (.stan_beta_scale_factors), scoped per
    # class: fixed-effects lm / glm-style stanreg fits
    # (.stan_beta_scope), and fixed-effects standard-formula brmsfit
    # fits whose design insight can rebuild (.brms_beta_scope).
    # Out-of-scope fits are refused by the method gates upfront.
    standardise_algebraic = if (identical(class_name, "stanreg")) {
      identical(.stan_beta_scope(fit), "ok")
    } else {
      identical(
        tryCatch(.brms_beta_scope(fit), error = function(e) "unrecoverable"),
        "ok"
      )
    }
  )

  title_prefix <- .stan_title_prefix(fit, fam)

  # Reference-table guard: a posterior whose sampler misbehaved must
  # not print silently. Thresholds per Vehtari et al. (2021): R-hat
  # below 1.01 and bulk / tail ESS above 400; any divergent
  # transition is flagged (Stan guidance). Checked over EVERY sampled
  # parameter, not only the displayed coefficients. Clean fits add no
  # footer line -- the publication table stays lean.
  conv <- .stan_convergence_diagnostics(fit, class_name)
  conv_note <- .stan_convergence_text(conv, ".")
  # Only a FAILED guard is warned about. A note that merely discloses
  # an unavailable divergence count is information, not a defect --
  # the same distinction the note itself draws. The warning quotes the
  # English sentence whatever `spicy.language`: a condition stays
  # English, the note it accompanies follows the language.
  if (isTRUE(.stan_convergence_failed(conv))) {
    spicy_warn(
      paste0(
        "Bayesian fit (outcome: ",
        dv,
        ") shows sampler problems -- ",
        .stan_convergence_text(conv, ".", translated = FALSE)
      ),
      class = c("spicy_bayes_diagnostics", "spicy_caveat")
    )
  }

  # Footer note for the predictive-accuracy rows: the estimate's SE
  # always travels with it (Vehtari et al. 2017), and reliability
  # caveats (Pareto k for PSIS-LOO, p_waic for WAIC) are appended --
  # never silenced -- with a classed warning scripts can catch.
  loo_diag <- list(
    has_elpd = is.finite(loo_pair$elpd),
    elpd_se = loo_pair$elpd_se,
    has_waic = is.finite(waic_pair$waic),
    waic_se = waic_pair$waic_se,
    n_bad_k = loo_pair$n_bad_k,
    n_k = loo_pair$n_k,
    k_thr = loo_pair$k_thr,
    n_bad_p = waic_pair$n_bad_p
  )
  # The table note states these caveats for the reader; the remedies
  # are for the analyst and live here only (Bayesian Workflow ch. 24:
  # moment matching first, then refitting the flagged folds, then
  # K-fold CV).
  if (isTRUE(loo_pair$n_bad_k > 0L)) {
    spicy_warn(
      c(
        sprintf(
          paste0(
            "PSIS-LOO diagnostics (outcome: %s): %d of %d ",
            "observations with Pareto k > %.2f -- the requested ",
            "ELPD / LOOIC values and SE(ELPD) are unreliable."
          ),
          dv,
          loo_pair$n_bad_k,
          loo_pair$n_k,
          loo_pair$k_thr
        ),
        "i" = paste0(
          "Consider `loo::loo_moment_match()`, refitting the flagged ",
          "folds (`k_threshold = 0.7`), or K-fold cross-validation."
        )
      ),
      class = c("spicy_bayes_diagnostics", "spicy_caveat")
    )
  }
  if (isTRUE(waic_pair$n_bad_p > 0L)) {
    spicy_warn(
      c(
        sprintf(
          paste0(
            "WAIC diagnostics (outcome: %s): p_waic > 0.4 for %d ",
            "observation(s) -- the requested WAIC value is ",
            "unreliable."
          ),
          dv,
          waic_pair$n_bad_p
        ),
        "i" = "Prefer PSIS-LOO (`show_fit_stats = \"elpd_loo\"`)."
      ),
      class = c("spicy_bayes_diagnostics", "spicy_caveat")
    )
  }

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = title_prefix,
    exp_applied = isTRUE(exp_applied),
    exp_header = if (isTRUE(exp_applied)) {
      spicy_glm_exp_header(fam$family, fam$link)
    } else {
      NA_character_
    },
    posterior_engine = class_name,
    # Both Bayesian notes travel twice: as the sentence this build
    # produced at a point (the fallback for any consumer that reads
    # the string), and as the NUMBERS behind it, so the footer can
    # replay the same producer under the table's decimal mark. See
    # `.marked_stan_note()`.
    stan_loo = loo_diag,
    loo_note = .stan_loo_text(loo_diag, "."),
    stan_convergence = conv,
    convergence_note = conv_note
  )

  list(
    class = class_name,
    family = list(family = fam$family, link = fam$link),
    dv = dv,
    dv_label = dv_label,
    n_obs = fit_stats$nobs,
    n_groups = n_groups,
    weights_kind = "none",
    random_effects = random_effects %||% empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    # The SE column is the posterior MAD SD (ROS ch. 5; rstanarm's
    # print), not a covariance-matrix quantity: say exactly that.
    vcov_label = vcov_label %||% spicy_str("note_vcov_stan_mad_sd"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Family info for stanreg / brmsfit. Both store the family in `fit$family`
# with `$family` and `$link` fields (or compatible).
.stan_family <- function(fit) {
  fam <- fit$family
  if (is.list(fam) && !is.null(fam$family) && !is.null(fam$link)) {
    return(list(family = fam$family, link = fam$link))
  }
  # brms can wrap the family in a `brmsfamily` object with the same
  # accessor pattern; fall back to gaussian / identity if absent. An
  # rstanarm::stan_polr() fit with more than two outcome levels reaches
  # this fallback: it keeps its link as a bare string (`fit$method`),
  # which .stan_title_prefix() reads for the title.
  list(family = "gaussian", link = "identity")
}


# Response variable name extraction. brms's `formula(fit)` returns a
# brmsformula whose `$formula` slot is the actual formula.
.stan_dv <- function(fit) {
  f <- tryCatch(stats::formula(fit), error = function(e) NULL)
  if (is.null(f)) {
    return(NA_character_) # nocov
  }
  if (inherits(f, "brmsformula")) {
    f <- f$formula
    # brms writes its addition terms on the left (`y | weights(w) ~ x`).
    if (
      length(f) == 3L &&
        is.call(f[[2L]]) &&
        identical(f[[2L]][[1L]], as.name("|"))
    ) {
      f[[2L]] <- f[[2L]][[2L]]
    }
  }
  .fit_dv(fit, f)
}


# The title of a Bayesian fit, "Bayesian <family> regression", the
# family named in words. rstanarm::stan_polr() with more than two outcome
# levels keeps its link as a bare string (`fit$family`, `fit$method`:
# "logistic", "probit", ...), which .stan_family() cannot read: it is
# titled as the cumulative-link model it is, by the ordinal source.
.stan_title_prefix <- function(fit, fam) {
  name <- .stan_family_title(fam)
  if (is.null(name)) {
    return("Bayesian regression")
  }
  paste0("Bayesian ", name, " regression")
}


# The family in the title's words, NULL for a family it does not know.
# Named by the family, never by the link alone: an identity link is
# "linear" only for the gaussian family (a brms lognormal or student
# model has one too). A glm family reads as the glm frame titles it
# (spicy_glm_title_prefix(): link-aware for binomial, a probit fit is
# not a logistic regression); brms spells the single-trial binomial
# "bernoulli" and the Gamma family "gamma". The other families are the
# ones rstanarm and brms fit that spicy tabulates (none is refused):
# rstanarm's stan_glm.nb() and brms name the negative binomial
# "neg_binomial_2" / "negbinomial", and stan_betareg() and brms's
# Beta() the beta family "beta".
.stan_family_title <- function(fam) {
  family <- switch(
    fam$family,
    bernoulli = "binomial",
    gamma = "Gamma",
    fam$family
  )
  glm_prefix <- spicy_glm_title_prefix(family, fam$link)
  if (!identical(glm_prefix, "Regression")) {
    return(sub(" regression$", "", lowercase_first(glm_prefix)))
  }
  switch(
    family,
    neg_binomial_2 = ,
    negbinomial = "negative-binomial",
    beta = "beta",
    student = "Student-t",
    skew_normal = "skew-normal",
    lognormal = "log-normal",
    weibull = "Weibull",
    exponential = "exponential",
    geometric = "geometric",
    beta_binomial = "beta-binomial",
    zero_inflated_poisson = "zero-inflated Poisson",
    zero_inflated_negbinomial = "zero-inflated negative-binomial",
    hurdle_poisson = "Poisson hurdle",
    hurdle_negbinomial = "negative-binomial hurdle",
    NULL
  )
}


# ---- Random effects for Bayesian multilevel fits ---------------------------

# Posterior summary of the group-level (co)variance parameters, shaped
# like .merMod_random_effects()'s value so the shared Random-effects
# block renderer applies unchanged. All quantities are computed from
# the posterior draws on the SD / correlation scale directly (median,
# posterior SD, equal-tailed CrI) -- no delta method, no Hessian.
# method = "MCMC" feeds the footer's estimator label; null_lrt stays
# NULL (there is no likelihood-ratio test for a posterior), so no
# chi-bar-squared line is printed.
.stan_random_effects <- function(
  fit,
  class_name,
  ci_level = 0.95,
  hdi = FALSE
) {
  draws <- tryCatch(posterior::as_draws_matrix(fit), error = function(e) NULL)
  if (is.null(draws)) {
    return(empty_random_effects()) # nocov
  }
  vars <- colnames(draws)
  lo <- (1 - ci_level) / 2
  hi <- 1 - lo

  summ <- function(x) {
    # Same summary pair as the coefficient rows: posterior median +
    # posterior MAD SD (ROS ch. 5), so the "Std. errors:" footer
    # describes every displayed SE. The interval follows ci_method
    # like the coefficient rows -- variance-component posteriors are
    # right-skewed, exactly where the HDI and the equal-tailed
    # interval diverge most, so rendering ETI bounds under a
    # "95% HDI" header would mislabel them. Computed on the SD /
    # correlation scale: exact for the default re_scale = "sd" (the
    # variance-scale storage squares and the display sqrt-transforms
    # back); under re_scale = "variance" the displayed bounds are the
    # squared SD-scale HDI (the HDI is not transformation-invariant).
    est <- unname(stats::quantile(x, 0.5))
    ci <- if (isTRUE(hdi)) {
      .hdi_interval(x, ci_level)
    } else {
      unname(stats::quantile(x, c(lo, hi)))
    }
    list(est = est, se = stats::mad(x), lo = ci[1], hi = ci[2])
  }
  rows <- list()
  add_row <- function(group, term, sd_draws = NULL, corr_draws = NULL) {
    if (!is.null(sd_draws)) {
      # CONTRACT: the display layer stores uncertainty on the VARIANCE
      # scale and sqrt-transforms for the SD display
      # (.re_components_on_scale). Summaries are computed on the SD
      # scale FIRST and then squared for storage, so the displayed SD
      # estimate and CrI are exactly the posterior median and
      # quantiles of sigma (with an even draw count, median(x^2) and
      # median(x)^2 differ by the interpolation step); the SE crosses
      # back by the delta method like the merMod path.
      s <- summ(sd_draws)
      rows[[length(rows) + 1L]] <<- data.frame(
        group = group,
        term = term,
        variance = s$est^2,
        sd = s$est,
        corr = NA_real_,
        is_correlation = FALSE,
        std_error = 2 * s$est * s$se,
        ci_lower = s$lo^2,
        ci_upper = s$hi^2,
        stringsAsFactors = FALSE
      )
    } else {
      s <- summ(corr_draws)
      rows[[length(rows) + 1L]] <<- data.frame(
        group = group,
        term = term,
        variance = NA_real_,
        sd = NA_real_,
        corr = s$est,
        is_correlation = TRUE,
        std_error = s$se,
        ci_lower = s$lo,
        ci_upper = s$hi,
        stringsAsFactors = FALSE
      )
    }
  }

  if (identical(class_name, "stanreg")) {
    # rstanarm: "Sigma[group:term1,term2]" on the (co)variance scale.
    sig <- grep("^Sigma\\[", vars, value = TRUE)
    if (length(sig) == 0L) {
      return(empty_random_effects())
    }
    inside <- sub("^Sigma\\[(.*)\\]$", "\\1", sig)
    # The group name itself can contain colons (nested / interaction
    # factors: (1 | g1/g2) names the factor "g1:g2"), so splitting on
    # the FIRST colon would mis-parse the entry and silently drop the
    # variance row. Strip the group prefix by LONGEST match against
    # the model's known grouping factors ("g1:g2" beats its parent
    # "g1"), falling back to the first-colon split if the lookup
    # fails.
    # The tryCatch is belt-and-braces: `$` on a stanreg list cannot
    # error -- an absent slot gives NULL, which `names()` takes -- so
    # the handler body is unreachable and marked as such.
    flist <- tryCatch(
      fit$glmod$reTrms$flist,
      error = function(e) NULL # nocov
    )
    grp_names <- names(flist)
    grp_names <- unique(grp_names[order(nchar(grp_names), decreasing = TRUE)])
    grp <- character(length(inside))
    pair <- character(length(inside))
    for (j in seq_along(inside)) {
      hit <- grp_names[startsWith(inside[j], paste0(grp_names, ":"))][1L]
      if (length(hit) == 0L || is.na(hit)) {
        hit <- sub(":.*$", "", inside[j]) # nocov
      }
      grp[j] <- hit
      pair[j] <- substring(inside[j], nchar(hit) + 2L)
    }
    t1 <- sub(",.*$", "", pair)
    t2 <- sub("^.*,", "", pair)
    # Diagonals first (variances -> SD rows), then correlations.
    for (i in which(t1 == t2)) {
      v <- pmax(draws[, sig[i]], 0)
      add_row(grp[i], t1[i], sd_draws = sqrt(v))
    }
    for (i in which(t1 != t2)) {
      v1 <- paste0("Sigma[", grp[i], ":", t1[i], ",", t1[i], "]")
      v2 <- paste0("Sigma[", grp[i], ":", t2[i], ",", t2[i], "]")
      if (!v1 %in% vars || !v2 %in% vars) {
        next # nocov
      }
      denom <- sqrt(pmax(draws[, v1], 0) * pmax(draws[, v2], 0))
      ok <- denom > 0
      if (!any(ok)) {
        next # nocov
      }
      add_row(
        grp[i],
        paste0(t1[i], " \u00d7 ", t2[i]),
        corr_draws = (draws[, sig[i]] / denom)[ok]
      )
    }
  } else {
    # brms: "sd_<group>__<term>" (SD scale), "cor_<group>__<t1>__<t2>".
    sds <- grep("^sd_", vars, value = TRUE)
    if (length(sds) == 0L) {
      return(empty_random_effects())
    }
    for (v in sds) {
      inside <- sub("^sd_", "", v)
      grp <- sub("__.*$", "", inside)
      term <- sub("^[^_]*(_[^_]*)*?__", "", inside)
      term <- sub(paste0("^", grp, "__"), "", inside)
      if (identical(term, "Intercept")) {
        term <- "(Intercept)"
      }
      add_row(grp, term, sd_draws = draws[, v])
    }
    for (v in grep("^cor_", vars, value = TRUE)) {
      inside <- sub("^cor_", "", v)
      grp <- sub("__.*$", "", inside)
      rest <- sub(paste0("^", grp, "__"), "", inside)
      t1 <- sub("__.*$", "", rest)
      t2 <- sub("^[^_]*(_[^_]*)*?__", "", rest)
      t2 <- sub(paste0("^", t1, "__"), "", rest)
      lab <- function(x) if (identical(x, "Intercept")) "(Intercept)" else x
      add_row(
        grp,
        paste0(lab(t1), " \u00d7 ", lab(t2)),
        corr_draws = draws[, v]
      )
    }
  }

  # Residual SD for gaussian fits: the "sigma" draws.
  fam <- .stan_family(fit)
  if (identical(fam$family, "gaussian") && "sigma" %in% vars) {
    add_row("Residual", "", sd_draws = draws[, "sigma"])
  }

  if (length(rows) == 0L) {
    return(empty_random_effects()) # nocov
  }
  vc_df <- do.call(rbind, rows)
  list(
    variance_components = vc_df,
    icc = NA_real_,
    # No ICC is attempted on this path at all, so there is no omission
    # for the footer to explain (see .merMod_icc_omitted_reason).
    icc_omitted = NA_character_,
    method = "MCMC",
    null_lrt = NULL
  )
}


# Named group-size vector (schema shape: NULL | named int vector), the
# same object lme4::ngrps() hands the merMod builder and the one
# glmmTMB, nlme, fixest and geepack all publish. Both branches used to
# wrap it in a list; the renderer reads it through names() and [[ ]] and
# could not tell, but the schema and every sibling builder said vector,
# so a Bayesian frame was the one that did not fit its own contract.
.stan_n_groups <- function(fit, class_name) {
  if (identical(class_name, "brmsfit")) {
    # brms::ngrps() returns the named level counts directly and
    # handles interaction groupings like "g1:g2" -- model.frame(fit)
    # has no such column, so indexing it by the ngrps names would
    # error and silently drop the N-groups row for EVERY factor.
    ng <- tryCatch(brms::ngrps(fit), error = function(e) NULL)
    if (is.null(ng) || length(ng) == 0L) {
      return(NULL)
    }
    return(stats::setNames(
      as.integer(unlist(ng, use.names = FALSE)),
      names(ng)
    ))
  }
  ng <- tryCatch(fit$glmod$reTrms$flist, error = function(e) NULL)
  if (is.null(ng) || length(ng) == 0L) {
    return(NULL)
  }
  vapply(ng, function(f) length(unique(as.character(f))), integer(1))
}


# Global sampler-diagnostics check for the convergence guard. Returns
# the flagged diagnostics as NUMBERS -- the sentence is
# `.stan_convergence_text()`'s job, and the classed warning
# (spicy_bayes_diagnostics, nested under spicy_caveat, so scripts can
# mute this guard selectively while generic spicy_caveat handlers keep
# catching it) is raised by the caller from that sentence. NULL when
# the posterior cannot be summarized at all. When the divergence count
# cannot be extracted the table is NOT presented as diagnostics-clean:
# `div_unavailable` makes the note disclose the gap instead (and no
# warning is raised, since nothing was found wrong).
.stan_convergence_diagnostics <- function(fit, class_name) {
  draws <- tryCatch(posterior::as_draws_array(fit), error = function(e) NULL)
  if (is.null(draws)) {
    return(NULL) # nocov
  }
  # suppressWarnings: on very short chains summarise_draws emits raw
  # base "ESS capped" warnings that duplicate what the guard itself
  # reports and would leak through spicy's classed-warning handlers.
  sm <- tryCatch(
    suppressWarnings(
      posterior::summarise_draws(draws, "rhat", "ess_bulk", "ess_tail")
    ),
    error = function(e) NULL
  )
  if (is.null(sm)) {
    return(NULL) # nocov
  }
  max_rhat <- suppressWarnings(max(sm$rhat, na.rm = TRUE))
  min_ess <- suppressWarnings(min(c(sm$ess_bulk, sm$ess_tail), na.rm = TRUE))
  # ESS bar: 100 per chain (Vehtari et al. 2021 recommend rank-plot
  # diagnostics with ESS > 100 x n_chains), floored at the 4-chain
  # default of 400 so fewer chains never weaken the guard.
  n_chains <- tryCatch(posterior::nchains(draws), error = function(e) 4L) # nocov
  ess_bar <- max(400L, 100L * as.integer(n_chains))

  # Divergent transitions: rstan's extractor for both engines (a
  # brmsfit's $fit is a stanfit under the rstan backend), with
  # brms::nuts_params as the cmdstanr-backend fallback. rstan is in
  # Suggests; an unguarded call would be a CRAN WARNING.
  sf <- if (identical(class_name, "stanreg")) fit$stanfit else fit$fit
  n_div <- NA_integer_
  if (spicy_pkg_available("rstan")) {
    n_div <- tryCatch(
      as.integer(rstan::get_num_divergent(sf)),
      error = function(e) NA_integer_
    )
  }
  if (
    is.na(n_div) &&
      identical(class_name, "brmsfit") &&
      spicy_pkg_available("brms")
  ) {
    # nocov start
    n_div <- tryCatch(
      {
        np <- brms::nuts_params(fit, pars = "divergent__")
        as.integer(sum(np$Value, na.rm = TRUE))
      },
      error = function(e) NA_integer_
    )
  } # nocov end

  # E-BFMI < 0.2: the energy diagnostic for incomplete posterior
  # exploration (Betancourt 2017; Stan reference). Unavailable (NULL)
  # is distinct from clean -- it simply cannot flag.
  bfmi <- if (spicy_pkg_available("rstan")) {
    tryCatch(rstan::get_bfmi(sf), error = function(e) NULL)
  } else {
    NULL # nocov
  }

  # Only the FLAGGED quantities are kept: a field that is NA means the
  # guard it belongs to passed (or could not run), so the text producer
  # below needs no thresholds of its own.
  list(
    rhat = if (is.finite(max_rhat) && max_rhat >= 1.01) {
      max_rhat
    } else {
      NA_real_
    },
    ess = if (is.finite(min_ess) && min_ess < ess_bar) {
      as.integer(round(min_ess))
    } else {
      NA_integer_
    },
    ess_bar = as.integer(ess_bar),
    n_div = if (!is.na(n_div) && n_div > 0L) as.integer(n_div) else NA_integer_,
    bfmi = if (
      !is.null(bfmi) && length(bfmi) > 0L && any(bfmi < 0.2, na.rm = TRUE)
    ) {
      min(bfmi, na.rm = TRUE)
    } else {
      NA_real_
    },
    div_unavailable = is.na(n_div)
  )
}


# TRUE when at least one sampler guard actually FAILED, as opposed to
# a diagnostics set that is merely incomplete. What decides whether the
# build raises its classed warning.
.stan_convergence_failed <- function(d) {
  if (!is.list(d)) {
    return(FALSE)
  }
  # `.stan_has_diag()` rather than bare `!is.na()`: a slot a foreign
  # frame omitted yields logical(0) under `||` and the predicate would
  # answer NA -- an answer-shaped non-answer.
  .stan_has_diag(d$rhat) ||
    .stan_has_diag(d$ess) ||
    .stan_has_diag(d$n_div) ||
    .stan_has_diag(d$bfmi)
}

# A diagnostics field is PRESENT when it is a length-one non-NA
# number. Anything else -- absent from the list, NULL, logical(0), a
# vector -- reads as "not flagged": the producers below must render a
# partial or foreign slot, never abort on it (the render layer falls
# back to the frame's baked sentence on an error, but a producer that
# can answer should answer).
.stan_has_diag <- function(v) {
  is.numeric(v) && length(v) == 1L && !is.na(v)
}


# The sampler-diagnostics sentence, under one decimal mark. Called
# twice: at build with a point (the string the frame stores), and again
# at render with the table's mark (`.marked_stan_note()`), which is why
# every number here is routed through `.footer_num()` rather than
# `sprintf("%.Nf")` -- under a point the two are byte-identical.
# `translated = TRUE` words it through `spicy_str()` and so follows
# `spicy.language`; FALSE reads the registry's English defaults, for
# the classed warning the build raises (the split
# `.convergence_problem_text()` makes).
.stan_convergence_text <- function(d, decimal_mark = ".", translated = TRUE) {
  if (!is.list(d)) {
    return(NULL)
  }
  # Schema refusal, deliberately an ERROR: a slot missing any of the
  # six fields is a foreign or future-schema frame, and the render
  # layer's contract (`.marked_stan_note()`) is to fall back to the
  # frame's baked sentence on an error -- and only on an error. A
  # WELL-FORMED slot that is merely quiet returns NULL below and
  # silences the note; the two outcomes must never blur.
  required <- c("rhat", "ess", "ess_bar", "n_div", "bfmi", "div_unavailable")
  if (!all(required %in% names(d))) {
    stop("stan_convergence slot does not carry the six diagnostic fields")
  }
  # The TARGETS are rendered numbers too. A sentence that read "max
  # R-hat = 1,034 (target < 1.01)" would carry two decimal marks four
  # words apart; the star legend settled the same question the same way
  # ("*** p < 0,001").
  lookup <- function(key) {
    if (translated) spicy_str(key) else unname(.spicy_strings[[key]])
  }
  problems <- character(0)
  if (.stan_has_diag(d$rhat)) {
    problems <- c(
      problems,
      sprintf(
        lookup("note_stan_problem_rhat"),
        .footer_num(d$rhat, 3L, decimal_mark),
        .footer_num(1.01, 2L, decimal_mark)
      )
    )
  }
  if (.stan_has_diag(d$ess) && .stan_has_diag(d$ess_bar)) {
    problems <- c(
      problems,
      sprintf(lookup("note_stan_problem_ess"), d$ess, d$ess_bar)
    )
  }
  if (.stan_has_diag(d$n_div)) {
    problems <- c(
      problems,
      sprintf(
        lookup(
          if (d$n_div > 1L) {
            "note_stan_problem_divergent_many"
          } else {
            "note_stan_problem_divergent_one"
          }
        ),
        d$n_div
      )
    )
  }
  if (.stan_has_diag(d$bfmi)) {
    problems <- c(
      problems,
      sprintf(
        lookup("note_stan_problem_bfmi"),
        .footer_num(d$bfmi, 2L, decimal_mark),
        .footer_num(0.2, 1L, decimal_mark)
      )
    )
  }

  unavailable <- if (isTRUE(d$div_unavailable)) {
    lookup("note_stan_divergent_unavailable")
  } else {
    character(0)
  }

  if (length(problems) == 0L) {
    if (length(unavailable) == 0L) {
      return(NULL)
    }
    # Partial diagnostics are disclosed, not warned about: R-hat /
    # ESS pass, but the reader must know the check was incomplete.
    return(sprintf(lookup("note_stan_convergence_partial"), unavailable))
  }
  sprintf(
    lookup("note_stan_convergence_problems"),
    paste(
      c(problems, unavailable),
      collapse = lookup("note_stan_problems_sep")
    )
  )
}


# The predictive-accuracy sentence and its reliability caveats, under
# one decimal mark. Same two-call contract as the sibling above.
#
# The Pareto-k and p_waic thresholds are quoted back to the reader as
# prose, so they follow the mark like the targets in the sibling
# sentence. The note carries no R code: the remedies are for the
# analyst and live in the warnings of .stan_info().
.stan_loo_text <- function(d, decimal_mark = ".") {
  if (!is.list(d)) {
    return(NULL)
  }
  # Same schema refusal as the convergence sibling: error on a foreign
  # slot so the render layer falls back to the baked sentence.
  if (!all(c("has_elpd", "has_waic") %in% names(d))) {
    stop("stan_loo slot does not carry its accuracy fields")
  }
  acc_parts <- character(0)
  if (isTRUE(d$has_elpd)) {
    acc_parts <- c(
      acc_parts,
      spicy_fmt("note_loo_se_elpd", .footer_num(d$elpd_se, 1L, decimal_mark))
    )
  }
  if (isTRUE(d$has_waic)) {
    acc_parts <- c(
      acc_parts,
      spicy_fmt("note_loo_se_waic", .footer_num(d$waic_se, 1L, decimal_mark))
    )
  }
  bits <- character(0)
  if (length(acc_parts) > 0L) {
    method_lbl <- if (isTRUE(d$has_elpd) && isTRUE(d$has_waic)) {
      "PSIS-LOO / WAIC"
    } else if (isTRUE(d$has_elpd)) {
      "PSIS-LOO"
    } else {
      "WAIC"
    }
    bits <- c(
      bits,
      spicy_fmt(
        "note_loo_accuracy",
        method_lbl,
        paste(acc_parts, collapse = spicy_str("note_loo_sep"))
      )
    )
  }
  if (isTRUE(d$n_bad_k > 0L)) {
    # The fact only: the remediation ladder is in the warning that
    # fires with it (the spicy_bayes_diagnostics warning of .stan_info()).
    bits <- c(
      bits,
      spicy_fmt(
        "note_loo_pareto_k",
        d$n_bad_k,
        d$n_k,
        .footer_num(d$k_thr, 2L, decimal_mark)
      )
    )
  }
  if (isTRUE(d$n_bad_p > 0L)) {
    bits <- c(
      bits,
      spicy_fmt(
        "note_loo_waic_unreliable",
        d$n_bad_p,
        .footer_num(0.4, 1L, decimal_mark)
      )
    )
  }
  if (length(bits) == 0L) {
    return(NULL)
  }
  paste(bits, collapse = " ")
}
