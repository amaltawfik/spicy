# ---------------------------------------------------------------------------
# Phase 4a: as_regression_frame() method for glmmTMB fits.
#
# glmmTMB is a Template Model Builder-based engine that fits a wide
# class of (generalized) linear mixed models. Single class dispatch:
# `class(fit) == "glmmTMB"`. The frame covers the CONDITIONAL component
# (the "main" linear predictor) only; zero-inflation and dispersion
# fixed-effect coefficients are stored in `info$extras$zi_coefs` /
# `info$extras$disp_coefs` for downstream consumers that surface them.
#
# Key API differences vs lme4 (Phase 1):
#   * glmmTMB::fixef(fit) returns a structured list ($cond / $zi / $disp)
#     of named numeric vectors, not a flat named vector.
#   * vcov(fit) returns a list of matrices indexed the same way; only
#     $cond is needed for the coefs table.
#   * summary(fit)$coefficients is a list with $cond / $zi / $disp; each
#     element is a Wald z-asymptotic matrix (Estimate / Std. Error /
#     z value / Pr(>|z|)). spicy reports Wald z uniformly, including for
#     Gaussian fits; the Satterthwaite and Kenward-Roger df of glmmTMB
#     >= 1.1.13 (summary(ddf = ), experimental) are not used.
#   * glmmTMB::VarCorr(fit) returns a list with one top-level slot per
#     component ($cond, $zi). Each slot is a list of per-group vcov
#     matrices in the same shape as lme4's VarCorr -- diag() gives
#     variances; attr(., "stddev") gives the SDs.
#
# Design doc section 6 (Phase 4 row in section 14) -- minimum dependency
# version: glmmTMB >= 1.1.7.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `glmmTMB` fits.
#'
#' Reads conditional-model fixed effects via `glmmTMB::fixef(fit)$cond`,
#' Wald vcov via `vcov(fit)$cond`, and Wald z-asymptotic inference via
#' `summary(fit)$coefficients$cond`. Random-effect variance components
#' come from `glmmTMB::VarCorr(fit)$cond`. Zero-inflation and dispersion
#' fixed-effect estimates (when present) are stashed in
#' `info$extras$zi_coefs` / `info$extras$disp_coefs`.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.glmmTMB <- function(fit, ...) {
  # Each design glmmTMB builds again says which aliased columns it drops, as
  # the fit did and as the note of the table does.
  withCallingHandlers(.glmmTMB_frame(fit, ...), message = function(m) {
    if (startsWith(conditionMessage(m), "dropping columns from rank-def")) {
      invokeRestart("muffleMessage")
    }
  })
}

.glmmTMB_frame <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  standardized = "none",
  exponentiate = FALSE,
  model_id = "M1",
  ...
) {
  .check_glmmTMB_available()
  .refuse_glmmTMB_no_re_matrix(fit)

  # The ordinal family has no average-marginal-effects backend:
  # marginaleffects answers on the expected category index (a mean of the
  # codes 1..k), not per category, and leaves some SEs NA. The AME tokens
  # never reach it; supports$ame = FALSE lets the orchestrator refuse or
  # en-dash them. Nor has a REML fit: glmmTMB integrates its fixed
  # effects out with the random effects, so marginaleffects, which
  # perturbs the parameters it optimizes, leaves them unchanged and the
  # SE comes out near zero (marginaleffects 1.0.0).
  is_ordinal <- .glmmTMB_is_ordinal(fit)
  ame_columns <- if (is_ordinal || is_reml_glmmTMB_fit(fit)) {
    setdiff(show_columns, .AME_COLUMN_TOKENS)
  } else {
    show_columns
  }
  if (is_ordinal) {
    # The refit z-scores the outcome, and an ordinal outcome has no scale
    # to standardize: the clm / clmm refusal, said for this family.
    if (!identical(standardized, "none")) {
      spicy_abort(
        c(
          sprintf(
            paste0(
              "`standardized = \"%s\"` is not available for a `glmmTMB` ",
              "fit with the ordinal family."
            ),
            standardized
          ),
          "i" = paste0(
            "An ordinal outcome has no scale to standardize, as for ",
            "`ordinal::clm()` and `ordinal::clmm()` fits."
          )
        ),
        class = "spicy_unsupported_standardized"
      )
    }
  }

  # The NaN-warning mute applies to the NON-CONVERGED path only. On such
  # a fit summary.glmmTMB and the Wald extractors raise anonymous "NaNs
  # produced" warnings that restate, in the session locale, what the
  # classed convergence caveat says precisely. The verdict is two pure
  # field reads, so it can be taken here, before the build, without
  # raising anything; a converged fit runs entirely unwrapped and can
  # never have a warning swallowed -- the user-data paths inside (AME,
  # standardization, the null-LRT refit) keep their own voice. The
  # classed warning itself, raised inside .glmmTMB_info(), passes
  # through either way.
  .mute_nan_warnings(.is_nonconverged(fit), {
    coefs <- .glmmTMB_coefs(fit, ci_level = ci_level)
    # CR0 / CR1: glmmTMB's own cluster sandwich (R/vcov_glmmTMB.R), CR1
    # scaled by G/(G-1), computed ONCE -- every cluster retapes the TMB
    # object -- and shared by the coefficient rows, the joint tests of the
    # terms, the component blocks, the AME and the nested Wald test (the
    # standardized refit gets its own). Without a `cluster`, the cluster is
    # the top-level grouping factor, and the footer names it.
    vc <- NULL
    if (!.is_model_vcov(vcov)) {
      vc <- compute_model_vcov(fit, type = vcov, cluster = cluster)
      if (is.null(cluster)) {
        cluster_name <- .glmmTMB_cluster(fit)$name
      }
    }
    coefs <- .apply_robust_vcov_to_coefs(
      coefs,
      fit,
      vcov,
      # The matrix is built: the cluster would only reach clubSandwich's
      # Satterthwaite route, which has no glmmTMB method. Wald z.
      NULL,
      ci_level,
      test = "z",
      estimates = glmmTMB::fixef(fit)$cond,
      vc = vc
    )
    coefs <- .attach_ame_to_frame_coefs(
      coefs,
      fit,
      ci_level,
      ame_columns,
      vcov_type = vcov,
      cluster = cluster,
      vcov_matrix = vc
    )
    coefs <- .attach_partial_chi2_to_frame_coefs(
      coefs,
      fit,
      show_columns,
      vcov_matrix = vc,
      model_id = model_id
    )
    coefs <- .attach_beta_to_frame_coefs(
      coefs,
      fit,
      standardized,
      ci_level,
      vcov_type = vcov,
      cluster = cluster
    )
    info <- .glmmTMB_info(
      fit,
      vcov_kind = vcov,
      vcov_label = vcov_label,
      ci_level = ci_level,
      ci_method = ci_method,
      model_id = model_id,
      vc = vc
    )
    info$extras <- c(info$extras, attr(coefs, "beta_extras"))
    if (!.is_model_vcov(vcov)) {
      info$vcov_label <- .robust_vcov_label(
        vcov,
        cluster_name %||% NA_character_
      )
      info$vcov_matrix <- vc
    }
    # Phase 7c16: exp() on the B / beta rows for non-identity links. The
    # ordinal family reads its info$family ("cumulative"), so the link gate,
    # the OR / HR header and the exp(-B) of a cloglog are the clm ones.
    out <- if (is_ordinal) {
      .apply_exp_to_frame(coefs, info, exponentiate)
    } else {
      .apply_exp_to_mixed_frame(coefs, info, fit, exponentiate)
    }

    frame <- new_regression_frame(out$coefs, out$info, fit)
    # Outcome event counts ("n_events" column): binomial glmmTMB fits
    # only; the helper self-gates on the family.
    if ("n_events" %in% show_columns) {
      frame <- .attach_event_counts(frame, fit)
    }
    frame
  })
}


# ---- Internal helpers -----------------------------------------------------

.check_glmmTMB_available <- function() {
  .spicy_require("glmmTMB", "A glmmTMB fit")
}


# Build the coefs tibble for a glmmTMB fit. Wald z-asymptotic uniformly.
.glmmTMB_coefs <- function(fit, ci_level) {
  fixef <- glmmTMB::fixef(fit)$cond
  V <- .fit_vcov(fit)[names(fixef), names(fixef), drop = FALSE]
  # Ordinal family: the cut-points identify the location, so glmmTMB
  # fixes the conditional intercept at 0 (mapped out, NA variance) and
  # summary() drops it. Indexing the summary by it was the "subscript out
  # of bounds" crash; the cut-points render as the Thresholds block.
  if (.glmmTMB_is_ordinal(fit)) {
    keep <- !(names(fixef) == "(Intercept)" & is.na(diag(V)))
    fixef <- fixef[keep]
    V <- V[keep, keep, drop = FALSE]
  }
  est <- unname(fixef)
  se <- sqrt(diag(V))
  nm <- names(fixef)

  # The z and p of summary(), whose standard errors are those of vcov().
  stat <- est / se
  p_value <- 2 * stats::pnorm(-abs(stat))
  df <- rep(Inf, length(est))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  ci_lower <- est - z_crit * se
  ci_upper <- est + z_crit * se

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

  # as.character(): an intercept-only ordinal fit has no row left, and
  # ifelse() on a zero-length logical returns a logical.
  parent_var <- as.character(ifelse(is.na(ft), nm, ft))
  label <- as.character(ifelse(is.na(lvl), nm, lvl))

  coefs <- data.frame(
    term = as.character(nm),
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
    test_type = rep("z", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .glmmTMB_reference_rows(fit, est_template = est)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }

  coefs
}


# Synthesize per-factor reference rows mirroring the merMod / lm path.
.glmmTMB_reference_rows <- function(fit, est_template) {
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


# Build the info list for a glmmTMB fit. `vc` is the cluster sandwich
# (CR0 or CR1) of every fixed parameter (NULL under the model-based
# default); the component blocks read their rows of it.
.glmmTMB_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  vc = NULL
) {
  fam <- .glmmTMB_family_info(fit)
  is_gaussian_identity <- identical(fam$family, "gaussian") &&
    identical(fam$link, "identity")
  is_ordinal <- identical(fam$family, "ordinal")

  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  # A fit that stopped before converging holds its starting values, not
  # estimates: no fit-statistic derived from it means anything. AIC/BIC
  # already come back NA (logLik is NA on a non-converged glmmTMB), and
  # so render blank. The pseudo-R2 / ICC do NOT -- they are computed from
  # the same starting values and would otherwise print a confident number
  # for a model that never fitted. Suppress them under the same
  # criterion (decision 37). The criterion is read ONCE, here: the
  # verdict, the note and the classed spicy_nonconvergence warning are
  # three uses of one answer, so they cannot drift -- and the warning is
  # raised at this emission site rather than as a side effect of asking
  # the note what it says.
  problems <- .glmmTMB_convergence_problems(fit)
  nonconverged <- length(problems) > 0L
  convergence_note <- .convergence_note(problems)
  if (nonconverged) {
    .warn_nonconvergence(
      problems,
      dv,
      hint = paste0(
        " See `help(\"diagnose\", package = \"glmmTMB\")` and ",
        "`vignette(\"troubleshooting\", package = \"glmmTMB\")`."
      ),
      remedy = .convergence_remedy(fit)
    )
  }

  # A row of prior weight 0 is not an observation: n, the groups and the
  # BIC count the rows of positive weight (nobs() and summary() count
  # every row of the model frame).
  pos <- .positive_weight_rows(fit$frame[["(weights)"]])
  cond_ng <- .groups_on_rows(fit$modelInfo$reTrms$cond$flist, pos %||% TRUE)
  n_obs <- if (is.null(pos)) stats::nobs(fit) else sum(pos)
  n_groups <- if (length(cond_ng) > 0L) {
    setNames(as.integer(cond_ng), names(cond_ng))
  } else {
    # A fit without a conditional random effect.
    NULL
  }

  re <- .glmmTMB_random_effects(
    fit,
    is_gaussian_identity = is_gaussian_identity,
    is_ordinal = is_ordinal,
    ci_level = ci_level
  )
  # ICC is a fit-statistic derived from the variance components; blank it
  # on a non-converged fit (the sigma rows themselves still print -- they
  # are what the object holds, and the note says what they are worth).
  if (nonconverged) {
    re$icc <- NA_real_
  }

  disp <- .glmmTMB_dispersion_stats(fit, fam)
  log_lik <- as.numeric(stats::logLik(fit))
  # No R^2 for the ordinal family, as for clmm: the two engines of a
  # cumulative-link mixed model report the same fit statistics.
  r2_ns <- if (nonconverged || is_ordinal) {
    list(marginal = NA_real_, conditional = NA_real_)
  } else {
    .nakagawa_r2_shown(fit, pos)
  }
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_marginal = r2_ns$marginal,
    r2_conditional = r2_ns$conditional,
    aic = stats::AIC(fit),
    bic = .bic_on_n(fit, if (!is.null(pos)) n_obs),
    log_lik = log_lik,
    deviance = tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ),
    sigma = disp$sigma,
    theta = disp$theta,
    alpha = disp$alpha,
    delta = disp$delta,
    phi = disp$phi,
    nobs = as.integer(n_obs)
  )

  # Wald z uniformly: the experimental Satterthwaite / Kenward-Roger df
  # of glmmTMB >= 1.1.13 are not used. Default ci_method = "wald".
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # exponentiate makes sense for non-identity links (logit / log / probit
  # / cloglog / inverse) where the user typically wants OR / IRR.
  exp_ok <- !identical(fam$link, "identity")

  # partial_effect_size = TRUE: the builder calls
  # .attach_partial_chi2_to_frame_coefs(), so `partial_chi2` rows are
  # real here -- the Wald chi-square analog, not the least-squares
  # variance partition (classical_r2 stays FALSE). Read by
  # table_regression()'s capability guard, decision 41.
  supports <- list(
    ame = !is_ordinal && !is_reml_glmmTMB_fit(fit),
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = exp_ok,
    standardise_refit = TRUE
  )

  # Zero-inflation / dispersion components ship as fully-inferenced component
  # blocks the orchestrator promotes to labeled subordinate row blocks (see
  # dev/component_blocks_spec.md). The zi link is ALWAYS logit (verified:
  # plogis(X zi-coefs) == predict(type = "zprob")); the dispersion model is on
  # the log scale and is never exponentiated (parameters precedent).
  ff_all <- glmmTMB::fixef(fit)
  has_zi <- length(ff_all$zi) > 0L
  component_blocks <- list()
  if (has_zi) {
    # A hurdle model's zi part is the zero hurdle: in glmmTMB it models
    # Pr(y = 0), every zero, not a structural excess of zeros -- the
    # opposite event of pscl's zero hurdle, hence a block of its own.
    is_hurdle <- .glmmTMB_is_hurdle(fam, has_zi)
    component_blocks[[length(component_blocks) + 1L]] <-
      .glmmTMB_component_block(
        fit,
        component = "zi",
        label = .glmmTMB_component_label(fit, "zi"),
        link = "logit",
        exp_ok = TRUE,
        gloss = if (is_hurdle) {
          spicy_fmt(
            # The zero of a continuous response (hurdle-Gamma, log-normal
            # or beta) is a value.
            if (fam$family %in% .GLMMTMB_HURDLE_CONTINUOUS) {
              "note_component_gloss_hurdle_zero_continuous"
            } else {
              "note_component_gloss_hurdle_zero"
            },
            spicy_str("label_block_zero_hurdle_zero")
          )
        } else {
          spicy_fmt(
            "note_component_gloss_zero_inflation",
            spicy_str("label_block_zero_inflation")
          )
        },
        ci_level = ci_level,
        vc = vc
      )
  }
  # The Dispersion block appears only when the user MODELED dispersion:
  # fixef()$disp is non-empty for any family with a free dispersion parameter
  # even at the default `dispformula = ~ 1` (a bare log-dispersion intercept,
  # not a model worth a block). An offset alone, `~ offset(v)`, is a model
  # too: the dispersion then varies from row to row.
  if (!.glmmTMB_constant_dispersion(fit) && length(ff_all$disp) > 0L) {
    # The dispersion parameter of beta_family() is the precision phi
    # (Var = mu (1 - mu) / (1 + phi)): its model is betareg's precision
    # sub-model, and takes the same block.
    is_beta <- identical(fam$family, "beta")
    component_blocks[[length(component_blocks) + 1L]] <-
      .glmmTMB_component_block(
        fit,
        component = "disp",
        label = .glmmTMB_component_label(fit, "disp"),
        link = "log",
        exp_ok = FALSE,
        gloss = if (is_beta) {
          .precision_gloss("log")
        } else {
          spicy_fmt(
            "note_component_gloss_dispersion",
            spicy_str("label_block_dispersion")
          )
        },
        ci_level = ci_level,
        vc = vc
      )
  }
  component_blocks <- Filter(Negate(is.null), component_blocks)

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    # Boundary fit (see .glmmTMB_is_singular): drives the footer note and
    # the orchestrator's build-time caveat, exactly as lme4::isSingular()
    # does for merMod. singular_terms stays empty: the diagnostic is
    # model-level, not per-coefficient.
    has_singular = .glmmTMB_is_singular(fit),
    singular_terms = character(0),
    # Non-converged fit (see .convergence_note): NULL, and so
    # invisible, for a clean fit. Same extras slot -- and the same footer
    # builder -- as the Bayesian sampler-diagnostics note. Computed once
    # above (the warning is raised there); reused here.
    convergence_note = convergence_note,
    weighted_n = NA_real_,
    title_prefix = .glmmTMB_title_prefix(
      fam,
      has_zi,
      mixed = .glmmTMB_has_re(fit)
    ),
    exp_applied = FALSE,
    exp_header = NA_character_,
    component_blocks = component_blocks,
    has_zi = has_zi
  )
  if (is_ordinal) {
    extras$thresholds <- .glmmTMB_ordinal_thresholds(fit)
    extras$response_levels <- as.character(fit$modelInfo$ord_levels)
  }

  list(
    class = "glmmTMB",
    # The ordinal family is a cumulative-link model: named as clm / clmm
    # name it, so every family-keyed rule (exponentiate gate and header,
    # threshold footer) treats the three engines alike.
    family = list(
      family = if (is_ordinal) "cumulative" else fam$family,
      link = fam$link
    ),
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(n_obs),
    n_groups = n_groups,
    weights_kind = "none",
    random_effects = re,
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_glm"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


.glmmTMB_family_info <- function(fit) {
  fam <- stats::family(fit)
  list(family = fam$family, link = fam$link)
}


# The dispersion fit statistics. glmmTMB's sigma() is the residual SD
# only for gaussian (and 1/sqrt(shape) for Gamma, the analog of a Gamma
# glm's sigma); for the other families it is the family's own dispersion
# parameter (?glmmTMB::sigma.glmmTMB), never a residual scale. So:
#   * sigma: gaussian and Gamma; poisson, truncated_poisson and binomial
#     keep their fixed 1, as glm and glmer report it; tweedie gives the
#     square root of its phi (Var = phi * mu^p, the GLM dispersion), the
#     glm rule; blank for every other family;
#   * theta / alpha = 1/theta: nbinom2 and truncated_nbinom2, where
#     sigma() is the NB2 theta (V = mu(1 + mu/theta)), the glm.nb row;
#   * delta: nbinom1 and truncated_nbinom1, where sigma() is the NB1
#     dispersion (V = mu(1 + delta)), Stata's nbreg, dispersion(constant);
#   * phi: beta, betabinomial and ordbeta, where sigma() is the betareg
#     precision (the help page gives the last two beta's parameterization).
# A modeled dispersion (dispformula with covariates) is not one number:
# every cell stays blank, as betareg's phi does.
.glmmTMB_dispersion_stats <- function(fit, fam) {
  out <- list(
    sigma = NA_real_,
    theta = NA_real_,
    alpha = NA_real_,
    delta = NA_real_,
    phi = NA_real_
  )
  if (!.glmmTMB_constant_dispersion(fit)) {
    return(out)
  }
  s <- tryCatch(as.numeric(stats::sigma(fit)), error = function(e) NA_real_)
  if (length(s) != 1L || !is.finite(s)) {
    # nocov: sigma() of a constant-dispersion fit is one finite number,
    # 1 for the families without a dispersion.
    return(out) # nocov
  }
  # The families whose sigma() is the sigma row itself.
  sigma_families <- c(
    "gaussian",
    "Gamma",
    "poisson",
    "truncated_poisson",
    "binomial"
  )
  if (fam$family %in% sigma_families) {
    out$sigma <- s
  } else if (identical(fam$family, "tweedie")) {
    out$sigma <- sqrt(s)
  } else if (fam$family %in% c("nbinom2", "truncated_nbinom2")) {
    out$theta <- s
    out$alpha <- 1 / s
  } else if (fam$family %in% c("nbinom1", "truncated_nbinom1")) {
    out$delta <- s
  } else if (fam$family %in% c("beta", "betabinomial", "ordbeta")) {
    out$phi <- s
  }
  out
}

# The block that holds the rows of a component of a glmmTMB fit: "zi" or
# "disp". The zero part of a hurdle model has its own, and the dispersion of
# beta_family() is the precision phi.
.glmmTMB_component_label <- function(fit, component) {
  fam <- .glmmTMB_family_info(fit)
  if (component == "disp") {
    if (identical(fam$family, "beta")) .REG_BLOCK_PREC else .REG_BLOCK_DISP
  } else if (.glmmTMB_is_hurdle(fam, TRUE)) {
    .REG_BLOCK_HURDLE_ZERO
  } else {
    .REG_BLOCK_ZI
  }
}

# TRUE when the dispersion is a single parameter: dispformula `~ 1` (or a
# family with no dispersion at all).
.glmmTMB_constant_dispersion <- function(fit) {
  disp_form <- tryCatch(
    stats::formula(fit, component = "disp"),
    error = function(e) NULL
  )
  is.null(disp_form) || length(all.vars(disp_form)) == 0L
}


.glmmTMB_is_ordinal <- function(fit) {
  identical(stats::family(fit)$family, "ordinal")
}


# The cut-points of an ordinal glmmTMB fit. glmmTMB does not estimate
# them directly: the optimizer works on `psi` (fit$fit$par, names
# "psi"), an unconstrained softmax parametrization that keeps them
# ordered, and glmmTMB:::family_params() maps psi to the cut-points
# while glmmTMB:::ordinal_thresholds() carries the delta-method SE
# through that map. summary(fit)$thresholds is the published face of
# both (Estimate, Std. Error, z value, rows "1|2", "2|3", ...), read here;
# vcov(fit, full = TRUE) labels its psi rows "1|2", ... but holds the
# variances of psi, not of the cut-points, and must not be read for them.
# summary() gives no p-value: the Wald p is computed under the normal
# law the rows' statistic and interval share.
.glmmTMB_ordinal_thresholds <- function(fit) {
  th <- summary(fit)$thresholds
  .threshold_frame(
    term = rownames(th),
    estimate = unname(th[, "Estimate"]),
    std_error = unname(th[, "Std. Error"]),
    df = Inf,
    test = "z"
  )
}


# Build one component block (zi / disp) for a glmmTMB fit: a standardized
# `component block` (label / link / exp_ok / gloss / coefs) the orchestrator
# promotes to a labeled subordinate rows block. Full Wald inference from the
# coefficients of the component and the variance of the fit (.fit_vcov()) --
# no refit. Under CR0 / CR1 the
# SEs come from the "zi~" / "disp~" rows of the same sandwich as the conditional
# rows (`vc`), so one estimator covers the whole table, as for the pscl
# two-part fits. Terms are the coefficient names of the component;
# .append_component_rows() keys them by block for the table.
.glmmTMB_component_block <- function(
  fit,
  component,
  label,
  link,
  exp_ok,
  gloss,
  ci_level,
  vc = NULL
) {
  # Not from summary(), which leaves out a dispersion part whose only
  # coefficient is its intercept, `~ offset(v)` included.
  est <- glmmTMB::fixef(fit)[[component]]
  nm <- names(est)
  est <- unname(est)
  v <- diag(vc %||% .fit_vcov(fit))
  se <- unname(sqrt(v[paste0(component, "~", nm)]))
  stat <- est / se
  p <- 2 * stats::pnorm(-abs(stat))
  z <- stats::qnorm(0.5 + ci_level / 2)

  # Factor metadata for this component: variables come from the component's
  # own formula; factor levels from the (shared) model frame.
  mf <- as.list(stats::model.frame(fit))
  cat <- Filter(function(x) is.factor(x) || is.character(x), mf)
  xlev <- .reg_component_xlev(
    lapply(cat, function(x) levels(as.factor(x))),
    nm,
    stats::formula(fit, component = component),
    vapply(mf, stats::.MFclass, character(1))
  )
  rows <- .reg_component_table(
    nm,
    xlev,
    attr(stats::model.matrix(fit, component = component), "contrasts"),
    mf,
    estimate = est,
    std_error = se,
    statistic = stat,
    p_value = p,
    ci_lower = est - z * se,
    ci_upper = est + z * se
  )

  list(label = label, link = link, exp_ok = exp_ok, gloss = gloss, coefs = rows)
}


# The contrasts of the factors that only the zero-inflation or the dispersion
# part has, `known` those of the conditional part.
.glmmTMB_component_contrasts <- function(fit, known) {
  specs <- unlist(
    lapply(c("zi", "disp"), function(part) {
      attr(stats::model.matrix(fit, component = part), "contrasts")
    }),
    recursive = FALSE
  )
  specs[!duplicated(names(specs)) & !names(specs) %in% known]
}


# Title-case family label for the footer prefix. Mirrors the merMod
# convention. A two-part model reads as pscl names it, "Negative-binomial
# hurdle regression" and "Zero-inflated Poisson regression", so the same
# model fitted by both engines has one title; with random effects,
# "mixed-effects" takes the place of "regression" in the same words. A fit
# without any random-effect term (`mixed = FALSE`) takes the fixed-effects
# title of its family.
.glmmTMB_title_prefix <- function(fam, has_zi, mixed = TRUE) {
  design <- if (mixed) " mixed-effects regression" else " regression"
  if (.glmmTMB_is_hurdle(fam, has_zi)) {
    count_fam <- fam
    count_fam$family <- sub("^truncated_", "", fam$family)
    return(paste0(.glmmTMB_family_label(count_fam), " hurdle", design))
  }
  is_gaussian_identity <- identical(fam$family, "gaussian") &&
    identical(fam$link, "identity")
  base <- if (is_gaussian_identity) {
    paste0("Linear", design)
  } else if (identical(fam$family, "ordinal")) {
    # The ordinal title of clm, with random effects: "Cumulative
    # complementary log-log mixed-effects regression (proportional
    # hazards)". Unlike clmm's, glmmTMB's cloglog is the clm cloglog,
    # so its title keeps the assumption.
    .ordinal_title_prefix(fam$link, mixed = mixed)
  } else {
    paste0(.glmmTMB_family_label(fam), design)
  }
  if (has_zi) paste0("Zero-inflated ", lowercase_first(base)) else base
}

# TRUE when the fit has a random-effect term in any of its formulas
# (conditional, zero-inflation or dispersion): a random intercept in the
# zi formula alone still makes a mixed model.
.glmmTMB_has_re <- function(fit) {
  any(vapply(
    fit$modelInfo$reTrms,
    function(r) length(r$cnms) > 0L,
    logical(1)
  ))
}


# The reader's name of a glmmTMB family, shared by the title and by the
# null model of the random-effects LR test, so the two read alike.
# nbinom1 (variance linear in the mean) is marked "(NB1)"; nbinom2 is
# the standard negative binomial (Stata's nbreg default, MASS::glm.nb,
# lme4::glmer.nb) and stays unmarked. A family absent from the table
# keeps its glmmTMB name, capitalized.
.GLMMTMB_FAMILY_LABELS <- c(
  poisson = "Poisson",
  Gamma = "Gamma",
  inverse.gaussian = "Inverse-Gaussian",
  nbinom1 = "Negative-binomial (NB1)",
  nbinom2 = "Negative-binomial",
  # V = mu(1 + phi + mu/psi): the NB1 and NB2 variance terms together.
  nbinom12 = "Negative-binomial (NB1-NB2)",
  tweedie = "Tweedie",
  # glmmTMB::beta_family() names its family "beta"; t_family() "t".
  beta = "Beta",
  betabinomial = "Beta-binomial",
  ordbeta = "Ordered beta",
  compois = "Conway-Maxwell-Poisson",
  combinomial = "Conway-Maxwell-binomial",
  genpois = "Generalized Poisson",
  bell = "Bell",
  # Spelled as the survreg and flexsurv titles spell them.
  lognormal = "Log-normal",
  t = "Student-t",
  skewnormal = "Skew-normal",
  truncated_poisson = "Zero-truncated Poisson",
  truncated_nbinom1 = "Zero-truncated negative-binomial (NB1)",
  truncated_nbinom2 = "Zero-truncated negative-binomial",
  truncated_compois = "Zero-truncated Conway-Maxwell-Poisson",
  truncated_genpois = "Zero-truncated generalized Poisson"
)

# A zero-truncated family with a zero-inflation formula is a hurdle model
# in glmmTMB: the conditional part is the count of the positives, and the
# model is named after the untruncated count family: "Poisson hurdle
# regression". So is a continuous family without zeros -- Gamma (glmmTMB's
# ziGamma, its documented hurdle-Gamma, ?glmmTMB::ziGamma), lognormal and
# beta_family: their density puts no mass at zero, so the zi part models
# every zero. Measured on glmmTMB 1.1.15: with `ziformula = ~1`, the zi
# intercept of each equals qlogis(mean(y == 0)), as it does not for the
# gaussian, t or skewnormal families, whose density is positive at zero.
.GLMMTMB_HURDLE_CONTINUOUS <- c("Gamma", "lognormal", "beta")

.glmmTMB_is_hurdle <- function(fam, has_zi) {
  isTRUE(has_zi) &&
    (startsWith(fam$family, "truncated_") ||
      fam$family %in% .GLMMTMB_HURDLE_CONTINUOUS)
}

.glmmTMB_family_label <- function(fam) {
  # Binomial labels are LINK-aware: a probit glmmTMB is NOT a logistic
  # regression.
  if (identical(fam$family, "binomial")) {
    return(switch(
      fam$link,
      "logit" = "Logistic",
      "probit" = "Probit",
      "cloglog" = "Complementary log-log",
      "log" = "Log-binomial",
      "Binomial"
    ))
  }
  label <- unname(.GLMMTMB_FAMILY_LABELS[fam$family])
  if (is.na(label)) {
    paste0(toupper(substr(fam$family, 1L, 1L)), substring(fam$family, 2L))
  } else {
    label
  }
}


# Boundary ("singular") fit: a random-effect covariance block has
# collapsed onto the edge of the parameter space -- a variance at 0, or a
# correlation at +/-1. glmmTMB ships no isSingular() of its own (unlike
# lme4, which the merMod frame calls).
#
# Each covariance block V is read on the scale of the model's own residual
# dispersion, V / sigma^2 (.re_block_singular()), and for standardized
# predictors, in ALL the components (cond / zi / disp): a collapsed
# grouping factor in the zero-inflation model is as much a boundary
# estimate as one in the conditional model, and both render in the same
# table. The residual variance is not a random-effect block and is excluded
# (it is not in VarCorr's per-component lists).
#
# DIVERGENCE FROM performance::check_singularity.glmmTMB(), deliberate.
# That function applies det(V) < 1e-5 to V on the ABSOLUTE variance
# scale, which makes its verdict depend on the units of the response and
# on the number of random terms: Reaction ~ Days + (Days | Subject) on
# sleepstudy is not singular, the same fit on Reaction / 1000 is declared
# singular, and a fit whose variance really has collapsed stops being
# detected once the response is scaled up. Dividing by sigma^2 is the
# parameterization lme4::isSingular() itself works in, so the three mixed
# engines answer the same question and the answer survives a change of
# units. Cross-checking with performance() will therefore disagree on
# Gaussian fits whose sigma is far from 1.
#
# The divisor is sigma^2 only where sigma IS the residual scale of the
# linear predictor: VarCorr marks that per component with useSc / sc.
# glmmTMB's sigma() also returns the dispersion parameter of nbinom1 /
# nbinom2 / Gamma / beta fits, which is not a scale for the random
# effects (useSc is FALSE there, and the variance is already unitless on
# the link scale), and it returns NA when dispersion is modeled -- both
# fall back to 1, i.e. to the absolute scale.
.glmmTMB_is_singular <- function(fit, tolerance = 1e-5) {
  vc <- tryCatch(glmmTMB::VarCorr(fit), error = function(e) NULL)
  if (is.null(vc)) {
    return(FALSE) # nocov  (VarCorr() does not error for a valid fit)
  }
  any(vapply(
    c("cond", "zi", "disp"),
    function(cmp) {
      blocks <- vc[[cmp]]
      if (length(blocks) == 0L) {
        return(FALSE)
      }
      scale2 <- .glmmTMB_re_scale2(blocks)
      any(mapply(
        function(v, Z) {
          # The effects share one variance, their correlations come from
          # distances or from a given matrix, or a reduced rank was asked
          # for: a variance alone can collapse.
          code <- names(attr(v, "blockCode"))
          given <- isTRUE(
            code %in%
              c("homdiag", "ou", "exp", "gau", "mat", "propto", "equalto", "rr")
          )
          independent <- isTRUE(code %in% c("diag", "homdiag"))
          v <- .re_standardized(as.matrix(v), Z, independent) / scale2
          .re_block_singular(if (given) max(diag(v)) else v, tolerance)
        },
        blocks,
        .glmmTMB_re_designs(fit, cmp)
      ))
    },
    logical(1)
  ))
}

# .re_designs() for the terms of a component: Z runs over the terms, the
# levels of each, then the columns of the term.
.glmmTMB_re_designs <- function(fit, cmp) {
  part <- if (cmp == "cond") "" else cmp
  data <- fit$obj$env$data
  Z <- data[[paste0("Z", part)]]
  terms <- data[[paste0("terms", part)]]
  k <- vapply(terms, function(t) as.numeric(t$blockSize), numeric(1))
  n <- vapply(terms, function(t) as.numeric(t$blockReps), numeric(1))
  column <- rep(cumsum(k) - k, k * n) + sequence(rep(k, n))
  .re_designs(Z@i + 1L, column[Z@j + 1L], Z@x, k)
}


# The squared scale a component's random-effect covariance is measured
# against: sigma^2 when VarCorr says the component has a residual scale
# (useSc, Gaussian-like families), 1 otherwise -- including the modeled
# dispersion case, where sc is NA because no single residual scale
# exists.
.glmmTMB_re_scale2 <- function(blocks) {
  sc <- attr(blocks, "sc")
  use_sc <- isTRUE(attr(blocks, "useSc")) &&
    length(sc) == 1L &&
    isTRUE(is.finite(sc)) &&
    isTRUE(sc > 0)
  if (use_sc) sc^2 else 1
}


# Non-convergence disclosure. Returns the footer note -- and raises a
# classed warning (spicy_nonconvergence, nested under spicy_caveat, so
# generic caveat handlers still catch it while scripts can mute this
# guard selectively) -- when the engine says the fit did not converge;
# NULL, and therefore silent, otherwise.
#
# The criterion is glmmTMB's OWN. finalizeTMB() -- the last step of
# glmmTMB() -- has three "Model convergence problem" warning sites, of
# which two fire under the default conv_check = "warning"; the third
# (eigval_check, on extreme eigenvalues of cov.fixed) sits in the else
# branch of a test the default never takes, so it is unreachable unless
# the user turns conv_check off. The two reachable states both survive
# on the returned object:
#   * fit$fit$convergence != 0: the optimizer's return code, with its
#     own diagnosis in fit$fit$message;
#   * isFALSE(fit$sdr$pdHess): a non-positive-definite Hessian. This is
#     the POST-rescue verdict -- finalizeTMB() first retries the Hessian
#     through numDeriv::jacobian() and writes pdHess back to TRUE when
#     that one is positive definite -- so reading the stored flag agrees
#     with the warning the user saw at fit time, not with a fresh
#     sdreport().
# summary.glmmTMB() keys on neither, which is why a non-converged fit
# otherwise prints its starting values in full and in silence.
# fit$sdr is NULL under se = FALSE: there is then no Hessian to be
# non-positive-definite, and only the return code applies.
#
# glmmTMBControl(conv_check = "skip") mutes the FIT-time warning but
# leaves both flags standing. The note is a statement about the numbers
# printed in THIS table, not a replay of the fit-time diagnostic, so it
# is not gated on that control.
#
# The criterion itself lives in .glmmTMB_convergence_problems() -- two
# pure field reads, no side effect -- so the callers that need only the
# VERDICT (the fit-statistic gate, the NaN-mute gate) can ask without
# raising the warning, and cannot drift from what the note reports.
#
# It returns RECORDS, not sentences: a `kind` naming which flag fired,
# and the datum that flag carries. Two of the three kinds used to be
# spicy prose written at this line -- "non-positive-definite Hessian
# matrix" and "optimizer returned code %s" -- which then traveled into
# the footer through the data hole of `note_nonconvergence`, against the
# rule that every string a table shows lives in the registry. Records
# put the words back where they belong AND keep the two audiences apart:
# the footer reads them through the registry and follows
# `spicy.language`, the warning reads the English defaults and does not,
# because a condition is read by developers and quoted in bug reports
# (dev/i18n_string_census.md section 6). The engine's own message is
# DATA either way and passes through verbatim.
#
# This is the glmmTMB branch of the shared detector,
# .convergence_problems() (R/regression_convergence.R), which builds the
# note and raises the warning for every class.
.glmmTMB_convergence_problems <- function(fit) {
  problems <- list()

  code <- fit$fit$convergence
  if (length(code) == 1L && !is.na(code) && !identical(as.numeric(code), 0)) {
    msg <- fit$fit$message
    ok_msg <- is.character(msg) && length(msg) == 1L && nzchar(msg)
    problems <- c(
      problems,
      list(
        # nlminb() (the default optimizer) ends its message with the PORT
        # return code, from stats:::port_msg(): "iteration limit reached
        # without convergence (10)" when iter.max is reached, "function
        # evaluation limit reached without convergence (9)" when
        # eval.max is. Those two are worded by spicy; any other message
        # is the engine's diagnosis and passes verbatim.
        if (ok_msg && grepl("without convergence (10)", msg, fixed = TRUE)) {
          list(kind = "iterations", value = NULL)
        } else if (
          ok_msg && grepl("without convergence (9)", msg, fixed = TRUE)
        ) {
          list(kind = "evaluations", value = NULL)
        } else if (ok_msg) {
          list(kind = "engine_message", value = msg)
        } else {
          list(kind = "code", value = as.character(code)) # nocov
        }
      )
    )
  }

  pd_hess <- fit$sdr$pdHess
  if (length(pd_hess) == 1L && isFALSE(pd_hess)) {
    problems <- c(problems, list(list(kind = "hessian", value = NULL)))
  }

  problems
}


# Extract conditional-component random-effects metadata.
.glmmTMB_random_effects <- function(
  fit,
  is_gaussian_identity,
  is_ordinal,
  ci_level = 0.95
) {
  # glmmTMB estimates by ML by default; REML is opt-in via the REML
  # argument. The method label feeds the footer's "(REML)" / "(ML)"
  # clarification.
  method <- if (isTRUE(fit$modelInfo$REML)) "REML" else "ML"
  vc_all <- tryCatch(glmmTMB::VarCorr(fit), error = function(e) NULL)
  vc <- vc_all$cond
  if (is.null(vc)) {
    return(utils::modifyList(empty_random_effects(), list(method = method))) # nocov
  }

  rows <- list()
  for (group in names(vc)) {
    g_vc <- vc[[group]]
    variances <- diag(g_vc)
    sds <- attr(g_vc, "stddev")
    if (is.null(sds)) {
      sds <- sqrt(variances) # nocov
    }
    nms <- if (!is.null(names(variances)) && length(names(variances))) {
      names(variances)
    } else {
      paste0("term", seq_along(variances)) # nocov
    }
    for (i in seq_along(variances)) {
      rows[[length(rows) + 1L]] <- data.frame(
        group = group,
        term = nms[i],
        variance = unname(variances[i]),
        sd = unname(sds[i]),
        corr = NA_real_,
        stringsAsFactors = FALSE
      )
    }
  }

  # A "Residual" row for Gaussian-identity fits only, those that have a
  # residual variance. The distribution variance another family needs for
  # its ICC is not a parameter of the model: .merMod_icc() computes it.
  # Neither is one of a modelled dispersion, whose sigma() is NA, that of an
  # offset of 0, or numeric(0).
  if (is_gaussian_identity && !.glmmTMB_no_residual(fit)) {
    sigma_val <- if (.glmmTMB_constant_dispersion(fit)) stats::sigma(fit)
    if (length(sigma_val) == 1L && is.finite(sigma_val)) {
      rows[[length(rows) + 1L]] <- data.frame(
        group = "Residual",
        term = "",
        variance = sigma_val^2,
        sd = sigma_val,
        corr = NA_real_,
        stringsAsFactors = FALSE
      )
    }
  }

  # nocov: a fit with random effects has one variance row at least, so the
  # data.frame() arm is not reached.
  vc_df <- if (length(rows) > 0L) do.call(rbind, rows) else data.frame() # nocov

  # The ICC of the same model fitted by lmer() or glmer(), left out for the
  # same reason. It reads the effects one by one, before a structured block
  # takes the rows of its parameters. None for the ordinal family, as for
  # clmm().
  factors <- names(fit$modelInfo$reTrms$cond$cnms)
  effects <- .re_factor_names(vc_df, names(vc), factors)
  icc <- if (is_ordinal) NA_real_ else .merMod_icc(effects, fit = fit)

  blocks <- .glmmTMB_re_blocks(fit, names(vc))
  structured <- Filter(function(b) b$structured, blocks)
  keys <- vapply(structured, function(b) b$key, character(1))
  vc_df <- vc_df[!vc_df$group %in% keys, , drop = FALSE]

  # Phase 7c7b: append correlation rows. glmmTMB's confint output
  # exposes them under rownames like "Cor.Days.(Intercept)|Subject".
  vc_df <- .glmmTMB_append_correlation_rows(vc_df, fit)

  # Phase 7c7a: extend with Wald SE + 95% CI on the variance scale.
  # glmmTMB's confint(method = "Wald") returns intervals on the SD
  # scale; we square to convert to variance scale and take the SE by
  # the delta method on log(sd).
  vc_df <- .glmmTMB_attach_wald_se_ci(vc_df, fit, ci_level = ci_level)

  # A structured block has the rows of its parameters.
  vc_df <- .re_put_blocks(
    vc_df,
    .glmmTMB_structured_rows(fit, structured, vc, ci_level),
    names(vc)
  )

  # Last, so every row above carries its final values: put each grouping
  # factor's rows back together (see .merMod_order_blocks). The
  # correlation rows are appended in one lump above, which is right for a
  # one-factor fit and wrong the moment there are two -- the same defect
  # eb367bb7 fixed in lme4 and 80802197 in nlme, fixed here by the same
  # helper so one structure renders row-for-row alike on all three
  # engines. `names(vc)` is glmmTMB's own VarCorr order; nothing moves in
  # a one-factor fit.
  structures <- .re_structures(blocks, vc_df, names(vc), factors)
  vc_df <- .re_factor_names(vc_df, names(vc), factors)
  vc_df <- .merMod_order_blocks(vc_df, unique(vc_df$group))

  null_lrt <- .compute_null_model_lrt(fit)
  list(
    variance_components = vc_df,
    icc = icc,
    icc_omitted = if (is_ordinal) {
      NA_character_
    } else {
      .merMod_icc_omitted_reason(effects, icc)
    },
    method = method,
    null_lrt = null_lrt,
    structures = structures
  )
}


# The blocks of the conditional random effects (see .re_block()), named by
# `keys` in VarCorr(). `theta` holds the parameters glmmTMB estimates for the
# block and `free` the place of each among the estimated ones, NA for one
# `map` holds. `map` can also make a structure homogeneous: cs() with one
# standard deviation for all its effects is homcs(). `rank`: that of rr().
# `scaled`: a propto() matrix whose diagonal varies, so that its parameter
# is a scale and not the standard deviation of the effects. `silent`: a
# structure the note leaves out, that of `(x || g)`, which glmmTMB fits as
# diag(x | g) and lme4 as two independent bars.
.glmmTMB_re_blocks <- function(fit, keys) {
  rs <- fit$modelInfo$reStruc$condReStruc
  cnms <- fit$modelInfo$reTrms$cond$cnms
  theta <- glmmTMB::getME(fit, "theta")
  map <- fit$obj$env$map$theta
  free <- if (is.null(map)) seq_along(theta) else as.integer(map)
  size <- vapply(rs, function(s) as.integer(s$blockNumTheta), integer(1))
  twin <- c(diag = "homdiag", cs = "homcs", hetar1 = "ar1", toep = "homtoep")
  lapply(seq_along(rs), function(k) {
    j <- seq_len(size[k]) + sum(size[seq_len(k - 1L)])
    n <- length(cnms[[k]])
    type <- names(rs[[k]]$blockCode)
    sds <- free[j[seq_len(n)]]
    if (type %in% names(twin) && !anyNA(sds) && length(unique(sds)) == 1L) {
      type <- twin[[type]]
    }
    bar <- str2lang(names(rs)[k])
    b <- .re_block(keys[k], type, cnms[[k]], bar)
    b$theta <- theta[j]
    b$free <- free[j]
    if (type == "rr") {
      # n * d - d (d - 1) / 2 loadings for n effects and a rank d.
      d <- seq_len(n)
      b$rank <- which(n * d - choose(d, 2) == size[k])
    }
    # The log standard deviations of the given matrix, equal or not to four
    # digits.
    b$scaled <- type == "propto" && diff(range(b$theta[seq_len(n)])) > 1e-4
    b$silent <- .re_is_double_bar(stats::formula(fit), bar)
    b
  })
}

# Whether the formula writes the bar `x | g` as `(x || g)`. A nested group,
# `(x || a/b)`, gives a bar for each of its levels.
.re_is_double_bar <- function(f, bar) {
  any(vapply(
    .re_terms_of(f),
    function(e) {
      e <- e[[2L]]
      identical(e[[1L]], quote(`||`)) &&
        identical(e[[2L]], bar[[2L]]) &&
        all(all.vars(bar[[3L]]) %in% all.vars(e[[3L]]))
    },
    logical(1)
  ))
}


# With `full_cor = FALSE`, glmmTMB does not keep the covariance matrix of
# most terms, `(1 | g)` among them: VarCorr() has none, or a single number
# that is no variance. The rows, the R2, the ICC and the check of a singular
# fit read it.
.refuse_glmmTMB_no_re_matrix <- function(fit) {
  vc <- glmmTMB::VarCorr(fit)
  whole <- vapply(
    c("cond", "zi", "disp"),
    function(cmp) {
      n <- lengths(fit$modelInfo$reTrms[[cmp]]$cnms)
      dims <- lapply(seq_along(n), function(k) dim(vc[[cmp]][[k]]))
      identical(dims, lapply(unname(n), rep, 2L))
    },
    logical(1)
  )
  if (!all(whole)) {
    spicy_abort(
      c(
        "This `glmmTMB` fit is not supported.",
        "x" = paste0(
          "It was made with `glmmTMBControl(full_cor = FALSE)`, which leaves ",
          "out the covariance matrix of its random effects."
        ),
        "i" = "Refit the model with `full_cor = TRUE`, the default."
      ),
      class = "spicy_unsupported"
    )
  }
}


# The rows of the structured blocks, one data frame per block. The SE is the
# delta-method one and the interval the Wald one, on the scale glmmTMB
# estimates each parameter on: the scale and the covariance behind the
# intervals of the unstructured blocks. They are read off the parameters by
# position: confint(parm = "theta_") counts the parameters of a structured
# block and labels them with its first effects. NA without a Hessian
# (`se = FALSE`) and at the boundary, where the singular note says why.
.glmmTMB_structured_rows <- function(fit, blocks, vc, ci_level = 0.95) {
  if (length(blocks) == 0L) {
    return(list())
  }
  V <- fit$sdr$cov.fixed
  own <- rownames(V) == "theta"
  V <- if (is.null(V) || .glmmTMB_is_singular(fit)) {
    n <- max(0L, unlist(lapply(blocks, `[[`, "free")), na.rm = TRUE)
    matrix(NA_real_, n, n)
  } else {
    V[own, own, drop = FALSE]
  }
  z <- stats::qnorm(0.5 + ci_level / 2)
  .re_structured_rows(blocks, vc, function(b, rows) {
    .glmmTMB_blank_degenerate_vc(.glmmTMB_block_values(b, rows, V, z))
  })
}

.glmmTMB_block_values <- function(b, rows, V, z) {
  n <- length(b$effects)
  k <- length(b$theta)
  se <- suppressWarnings(sqrt(diag(V)))[b$free]
  n_sd <- sum(.re_row_kind(rows) == "sd")
  # The log of the standard deviations and its SE.
  if (b$type == "rr") {
    sds <- .glmmTMB_loading_sd(b, V)
    u <- log(sds$sd)
    s <- sds$se / sds$sd
  } else if (b$type == "propto") {
    # The last parameter is the log of the factor of the given matrix.
    u <- b$theta[k] / 2 + if (b$scaled) 0 else b$theta[1L]
    s <- se[k] / 2
  } else {
    u <- b$theta[seq_len(n_sd)]
    s <- se[seq_len(n_sd)]
  }
  # The other parameters, the last of the block. The rate of ou() is the
  # inverse of a range.
  j <- k - rev(seq_len(nrow(rows) - n_sd)) + 1L
  v <- if (b$type == "ou") -b$theta[j] else b$theta[j]
  a <- 1 / (n - 1)
  link <- switch(
    b$type,
    cs = ,
    homcs = list(
      inv = function(t) (1 + a) * stats::plogis(t) - a,
      slope = function(t) (1 + a) * stats::dlogis(t)
    ),
    ar1 = ,
    hetar1 = ,
    toep = ,
    homtoep = list(
      inv = function(t) t / sqrt(1 + t^2),
      slope = function(t) (1 + t^2)^(-3 / 2)
    ),
    list(inv = exp, slope = exp)
  )
  .re_block_values(
    rows,
    est = c(exp(u), link$inv(v)),
    se = c(exp(u) * s, link$slope(v) * se[j]),
    lower = c(exp(u - z * s), link$inv(v - z * se[j])),
    upper = c(exp(u + z * s), link$inv(v + z * se[j]))
  )
}

# The standard deviations of the effects of a reduced-rank block and their
# SE: the norms of the rows of its loadings, a lower triangular matrix whose
# diagonal comes first in theta, then the rest of it column by column.
.glmmTMB_loading_sd <- function(b, V) {
  n <- length(b$effects)
  at <- matrix(0L, n, b$rank)
  diag(at) <- seq_len(b$rank)
  at[lower.tri(at)] <- seq_along(b$theta)[-seq_len(b$rank)]
  out <- list(sd = numeric(n), se = numeric(n))
  for (i in seq_len(n)) {
    j <- at[i, at[i, ] > 0L]
    l <- b$theta[j]
    out$sd[i] <- sqrt(sum(l^2))
    var_l <- drop(l %*% V[b$free[j], b$free[j], drop = FALSE] %*% l)
    out$se[i] <- suppressWarnings(sqrt(var_l)) / out$sd[i]
  }
  out
}


# Phase 7c7b: append correlation rows from glmmTMB's confint output.
# Rows like "Cor.Days.(Intercept)|Subject" become correlation rows
# tagged with `is_correlation = TRUE`, for the blocks `vc_df` has.
.glmmTMB_append_correlation_rows <- function(vc_df, fit) {
  if (!"is_correlation" %in% colnames(vc_df)) {
    vc_df$is_correlation <- rep(FALSE, nrow(vc_df))
  }
  if (all(vc_df$group == "Residual")) {
    return(vc_df)
  }
  ci_sd <- tryCatch(
    # suppressWarnings on the merMod precedent (.merMod_attach_profile_ci):
    # on a degenerate Hessian glmmTMB's confint takes the square root of a
    # negative variance and warns "NaNs produced". The NaN itself is
    # handled -- .glmmTMB_blank_degenerate_vc() drops the row -- and the
    # fit's real problem is reported by its own convergence warning.
    suppressWarnings(.glmmTMB_theta_confint(fit)),
    error = function(e) NULL
  )
  if (is.null(ci_sd) || nrow(ci_sd) == 0L) {
    return(vc_df)
  }
  ci_sd <- as.matrix(ci_sd)
  cor_rows <- grep("^Cor\\.", rownames(ci_sd), value = TRUE)
  cor_rows <- cor_rows[sub("^.*\\|", "", cor_rows) %in% vc_df$group]
  if (length(cor_rows) == 0L) {
    return(vc_df)
  }

  rows_extra <- list()
  for (rn in cor_rows) {
    # Format: "Cor.<term1>.<term2>|<group>"
    # Parse: extract everything between "Cor." and "|", which becomes "<t1>.<t2>"
    bare <- sub("^Cor\\.", "", rn)
    parts <- strsplit(bare, "\\|", fixed = FALSE)[[1L]]
    pair <- parts[1L]
    group <- parts[2L]
    # Normalize the pair to lme4's canonical "<t1>, <t2>" (terms in their
    # VarCorr order) so identical random structures ALIGN across engines in a
    # multi-model table (lme4 stores "(Intercept), Days"; the raw glmmTMB
    # rowname is "Days.(Intercept)"). The "." separator is ambiguous when a
    # term name itself contains a dot, so split by matching both sides
    # against the group's KNOWN variance-row terms instead of blind regex.
    known <- vc_df$term[
      vc_df$group == group &
        !(vc_df$is_correlation %in% TRUE)
    ]
    dots <- gregexpr(".", pair, fixed = TRUE)[[1L]]
    for (pos in dots) {
      lhs <- substr(pair, 1L, pos - 1L)
      rhs <- substr(pair, pos + 1L, nchar(pair))
      if (lhs %in% known && rhs %in% known) {
        ord <- c(lhs, rhs)[order(match(c(lhs, rhs), known))]
        pair <- paste(ord, collapse = ", ")
        break
      }
    }
    rows_extra[[length(rows_extra) + 1L]] <- data.frame(
      group = group,
      term = pair,
      variance = NA_real_,
      sd = NA_real_,
      corr = ci_sd[rn, "Estimate"],
      is_correlation = TRUE,
      stringsAsFactors = FALSE
    )
  }
  extra_df <- do.call(rbind, rows_extra)
  is_resid <- vc_df$group == "Residual"
  rbind(
    vc_df[!is_resid, , drop = FALSE],
    extra_df,
    vc_df[is_resid, , drop = FALSE]
  )
}


# Attach Wald SE + CI (at ci_level) on variance scale via glmmTMB's
# native confint(method = "Wald"). The confint returns CIs on the SD
# scale, which we square to obtain variance-scale CIs; the SE comes
# from the delta method on the log scale glmmTMB estimates on
# (SE(sd) = sd * SE(log sd), SE(sd^2) = 2 * sd * SE(sd)).
.glmmTMB_attach_wald_se_ci <- function(vc_df, fit, ci_level = 0.95) {
  na_block <- function(df) {
    df$std_error <- rep(NA_real_, nrow(df))
    df$ci_lower <- rep(NA_real_, nrow(df))
    df$ci_upper <- rep(NA_real_, nrow(df))
    df$ci_method <- rep(NA_character_, nrow(df))
    df
  }
  if (nrow(vc_df) == 0L) {
    return(na_block(vc_df))
  }
  if (!spicy_pkg_available("glmmTMB")) {
    return(na_block(vc_df)) # nocov
  }
  # Boundary fit: the Wald machinery still answers, with a degenerate
  # [0, Inf] interval and an infinite SE (the information matrix is
  # singular there). Suppress both, on the merMod precedent -- the
  # singular footer states the omission.
  if (.glmmTMB_is_singular(fit)) {
    return(na_block(vc_df))
  }

  # The residual has a row of its own below, without a random effect left
  # to estimate too (`map`, a given matrix).
  if (any(vc_df$group != "Residual")) {
    ci_sd <- tryCatch(
      # suppressWarnings: see the sibling call in
      # .glmmTMB_append_correlation_rows().
      suppressWarnings(.glmmTMB_theta_confint(fit, level = ci_level)),
      error = function(e) NULL
    )
    if (is.null(ci_sd)) {
      return(na_block(vc_df))
    }
  }

  vc_df <- na_block(vc_df)

  # confint rownames look like:
  #   "Std.Dev.(Intercept)|Subject"  (variance term in group)
  #   "Cor.Days.(Intercept)|Subject" (correlation -- not in vc_df rows)
  # We need to match rownames to vc_df rows where group != "Residual"
  # and term matches the parenthesized content. z at the SAME level as
  # the confint call: the SE is read off the interval (.re_delta_se).
  z <- stats::qnorm(0.5 + ci_level / 2)
  is_corr <- if ("is_correlation" %in% colnames(vc_df)) {
    vc_df$is_correlation %in% TRUE
  } else {
    rep(FALSE, nrow(vc_df)) # nocov
  }
  for (i in seq_len(nrow(vc_df))) {
    g <- vc_df$group[i]
    t <- vc_df$term[i]

    if (isTRUE(is_corr[i])) {
      # Correlation row: confint exposes "Cor.<t2>.<t1>|<g>" with CI on rho
      # in (-1, 1), back-transformed from theta. vc_df stores the pair in
      # the canonical "<t1>, <t2>" form (engine-aligned, see the appender):
      # find the two terms among those of the block, since a name may hold
      # ", " as that of poly(x, 2) does, and match BOTH orders exactly.
      own <- vc_df$term[vc_df$group == g & !is_corr]
      two <- expand.grid(a = own, b = own, stringsAsFactors = FALSE)
      two <- two[paste(two$a, two$b, sep = ", ") == t, ]
      cands <- paste0("Cor.", c(two$a, two$b), ".", c(two$b, two$a), "|", g)
      idx <- which(rownames(ci_sd) %in% cands)
      if (length(idx) != 1L) {
        next # nocov
      }
      cor_lower <- ci_sd[idx, 1L]
      cor_upper <- ci_sd[idx, 2L]
      # Wald on glmmTMB's theta = rho / sqrt(1 - rho^2) in a two-term
      # block: delta method there (see .re_delta_se for larger blocks).
      vc_df$std_error[i] <- .re_delta_se(
        ci_sd[idx, "Estimate"],
        cor_lower,
        cor_upper,
        z,
        scale = "theta"
      )
      vc_df$ci_lower[i] <- cor_lower
      vc_df$ci_upper[i] <- cor_upper
      vc_df$ci_method[i] <- "wald"
      next
    }

    if (identical(g, "Residual")) {
      # The residual SD is the dispersion parameter of a Gaussian fit:
      # confint(parm = "sigma") gives its Wald interval, on the log scale
      # glmmTMB estimates it on.
      sig_ci <- tryCatch(
        suppressWarnings(stats::confint(
          fit,
          parm = "sigma",
          method = "Wald",
          level = ci_level
        )),
        error = function(e) NULL
      )
      if (is.null(sig_ci) || nrow(sig_ci) != 1L || ncol(sig_ci) < 3L) {
        next # nocov
      }
      sd_est <- sig_ci[1L, 3L]
      sd_lower <- sig_ci[1L, 1L]
      sd_upper <- sig_ci[1L, 2L]
    } else {
      idx <- which(rownames(ci_sd) == paste0("Std.Dev.", t, "|", g))
      if (length(idx) != 1L) {
        next # a standard deviation `map` holds
      }
      sd_est <- ci_sd[idx, "Estimate"]
      sd_lower <- ci_sd[idx, 1L]
      sd_upper <- ci_sd[idx, 2L]
    }
    # Wald on log(sd), glmmTMB's parameter: SE(sd) = sd * SE(log sd),
    # and SE(sd^2) = 2 * sd * SE(sd).
    se_sd <- .re_delta_se(sd_est, sd_lower, sd_upper, z, scale = "log")
    vc_df$std_error[i] <- 2 * sd_est * se_sd
    # Variance-scale CI from squaring SD-scale CI (monotonic for sd>=0)
    vc_df$ci_lower[i] <- max(0, sd_lower)^2
    vc_df$ci_upper[i] <- sd_upper^2
    vc_df$ci_method[i] <- "wald"
  }
  .glmmTMB_blank_degenerate_vc(vc_df)
}


# glmmTMB's Wald table of the conditional random effects ("Std.Dev.<term>|
# <group>", "Cor.<t1>.<t2>|<group>"), taken from its full table, whose
# prefix "cond." is there or not. `parm = "theta_"` picks rows of that table
# by the position of the parameters (glmmTMB 1.1.15.2): on an ordinal fit it
# returns the first cut-point, "1|2", and beside a structured block, which
# has fewer parameters than rows, the interval of another row.
.glmmTMB_theta_confint <- function(fit, level = 0.95) {
  ci <- as.matrix(stats::confint(fit, method = "Wald", level = level))
  rownames(ci) <- sub("^cond\\.", "", rownames(ci))
  ci[grepl("^(Std\\.Dev|Cor)\\.", rownames(ci)), , drop = FALSE]
}


# Second line of defense, independent of the singular flag: a Wald
# quantity that came back non-finite says nothing and must not reach the
# table. It happens without singularity -- a fit stopped before
# convergence keeps its starting values, whose information matrix is
# meaningless, and confint() then returns NaN (glmmTMB) or an open
# [0, Inf] bound. Blanking the row renders it as the undefined glyph,
# like any other unavailable cell, instead of printing NaN or Inf.
#
# What this does NOT catch is a finite but absurd interval (an SE many
# orders of magnitude above its estimate). No threshold separates those
# from legitimate ones without an arbitrary constant, so they stay the
# business of the boundary flag -- which now detects them at any scale
# of the response (see .glmmTMB_is_singular).
.glmmTMB_blank_degenerate_vc <- function(vc_df) {
  bad <- !is.finite(vc_df$std_error) |
    !is.finite(vc_df$ci_lower) |
    !is.finite(vc_df$ci_upper)
  if (any(bad)) {
    vc_df$std_error[bad] <- NA_real_
    vc_df$ci_lower[bad] <- NA_real_
    vc_df$ci_upper[bad] <- NA_real_
    vc_df$ci_method[bad] <- NA_character_
  }
  vc_df
}
