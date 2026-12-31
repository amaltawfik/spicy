# ---------------------------------------------------------------------------
# Phase 4b: as_regression_frame() methods for nlme fits.
#
# Two model classes:
#   * lme  -- linear mixed-effects (nlme::lme()). Gaussian-identity
#             implicit (no family slot). Wald-t with per-coefficient
#             DF from summary(fit)$tTable[, "DF"] (containment-style).
#   * gls  -- generalized least squares (nlme::gls()). No random effects;
#             supports correlation / variance structures. Wald-t with
#             df = nobs(fit) - length(coef(fit)).
#
# Per-class quirks (versus lme4):
#   * fixef() returns a flat named numeric vector (no $cond / $zi).
#   * stats::model.frame(fit) is BROKEN -- returns the random-effects /
#     correlation structure object, not the data. Polymorphic accessor
#     .spicy_get_xlevels() uses nlme::getData() instead.
#   * stats::family(fit) errors -- nlme is Gaussian-only.
#   * stats::df.residual(fit) is NULL -- inference DF lives in summary
#     or is derived from nobs - p.
#   * For lme, nlme::VarCorr(fit) returns a CHARACTER matrix (class
#     "VarCorr.lme") with columns "Variance" / "StdDev"; values must
#     be parsed via as.numeric().
#   * For lme, summary(fit)$ngrps is NULL; primary grouping factor
#     count comes from fit$dims$ngrps[[1]] (first slot; the trailing
#     "X" / "y" slots are fixed-effect / response dummies).
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `lme` fits (nlme::lme()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.lme <- function(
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
  .check_nlme_available()
  .refuse_inherited_subclass(fit)

  coefs <- .lme_coefs(fit, ci_level = ci_level)
  # One matrix for the coefficient rows and the joint tests of the terms.
  vc <- NULL
  if (!.is_model_vcov(vcov)) {
    vc <- compute_model_vcov(fit, type = vcov, cluster = cluster)
  }
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "t",
    estimates = nlme::fixef(fit),
    vc = vc
  )
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  # Read at once: the AME took the df of their contrasts (the note says
  # no "smallest df").
  ame_contrast <- isTRUE(attr(coefs, "ame_contrast_df"))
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
  info <- .lme_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    show_columns = show_columns
  )
  info$extras$ame_contrast_df <- ame_contrast
  info$extras <- c(info$extras, attr(coefs, "beta_extras"))
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(vcov, cluster_name %||% NA_character_)
  }
  # Phase 7c16: exp() on the B / beta rows for non-identity links.
  # nlme::lme is Gaussian-identity by spec, so this is currently a
  # no-op -- kept for parity with the other mixed paths.
  out <- .apply_exp_to_mixed_frame(coefs, info, fit, exponentiate)

  new_regression_frame(out$coefs, out$info, fit)
}


#' `as_regression_frame()` method for `gls` fits (nlme::gls()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.gls <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_nlme_available()
  .refuse_inherited_subclass(fit)

  coefs <- .gls_coefs(fit, ci_level = ci_level)
  # AME rows when requested: the registry advertises supports$ame for
  # gls, and avg_slopes() reads the fit's own vcov (the correlation /
  # variance structure is baked into it). Without this attach the AME
  # column rendered silently empty (show_columns was swallowed by
  # `...`).
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = NULL
  )
  info <- .gls_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )

  new_regression_frame(coefs, info, fit)
}


# ---- Internal helpers -----------------------------------------------------

.check_nlme_available <- function() {
  .spicy_require("nlme", "An nlme fit")
}


# Build the coefs tibble for an lme fit. Wald-t with per-coefficient DF
# pulled from summary(fit)$tTable.
.lme_coefs <- function(fit, ci_level) {
  fixef <- nlme::fixef(fit)
  if (length(fixef) == 0L) {
    return(.empty_coefs_frame())
  }
  V <- as.matrix(stats::vcov(fit))
  est <- unname(fixef)
  se <- sqrt(diag(V))
  nm <- names(fixef)

  tT <- summary(fit)$tTable
  df <- unname(tT[nm, "DF"])
  stat <- unname(tT[nm, "t-value"])
  p_value <- unname(tT[nm, "p-value"])
  t_crit <- stats::qt(0.5 + ci_level / 2, df = df)
  ci_lower <- est - t_crit * se
  ci_upper <- est + t_crit * se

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
    test_type = rep("t", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .nlme_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Build the coefs tibble for a gls fit. Wald-t with df = nobs - p.
.gls_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit)
  V <- as.matrix(stats::vcov(fit))
  est <- unname(cf)
  se <- sqrt(diag(V))
  nm <- names(cf)
  df_val <- as.numeric(stats::nobs(fit) - length(cf))

  tT <- summary(fit)$tTable
  stat <- unname(tT[nm, "t-value"])
  p_value <- unname(tT[nm, "p-value"])
  df <- rep(df_val, length(est))
  t_crit <- stats::qt(0.5 + ci_level / 2, df = df_val)
  ci_lower <- est - t_crit * se
  ci_upper <- est + t_crit * se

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
    df = df,
    statistic = stat,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    test_type = rep("t", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .nlme_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Reference-row synthesis shared by lme and gls. Mirrors the lm / merMod
# path but uses the polymorphic accessors (which route lme/gls through
# nlme::getData()).
.nlme_reference_rows <- function(fit) {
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


# Build the info list for an lme fit.
.lme_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  show_columns = character(0)
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label_nlme(fit, dv)

  # Group counts, one entry per grouping factor. fit$dims$ngrps is a
  # named integer vector holding the grouping factors first, then the
  # "X" / "y" fixed-effect / response dummies -- so the leading
  # length(reStruct) slots are the real ones. It runs INNERMOST-first,
  # while VarCorr and intervals() (and therefore the variance-component
  # rows) run OUTERMOST-first: reverse it so the "n_groups" token renders
  # its "Groups (<factor>)" rows in the same order as the block above them.
  # Reading only ngrps[1] reported the innermost level and silently
  # dropped every outer one from a nested fit. The rows are labeled the
  # way the variance-component block above them is (.lme_group_labels),
  # so "Groups (Side:Dog) 20" says what the 20 units are -- Dog-by-Side
  # combinations -- and matches what an lmer of the same structure calls
  # them.
  # ngrps is already innermost-first, which is the order the block above
  # them now uses (.lme_order_blocks), so the leading slots are taken
  # as-is.
  ng <- fit$dims$ngrps
  labels <- .lme_group_labels(fit)
  n_re_levels <- length(labels)
  n_groups <- if (n_re_levels > 0L && length(ng) >= n_re_levels) {
    keep <- seq_len(n_re_levels)
    setNames(as.integer(ng[keep]), unname(labels[names(ng)[keep]]))
  } else {
    NULL # nocov  (lme fits always carry >= 1 grouping factor)
  }

  # The random-effect rows are those of a table with the "b" column.
  re_se <- .lme_exact_apvar(
    fit,
    shown = !.re_rows_hidden() &&
      (length(show_columns) == 0L || "b" %in% show_columns)
  )
  fit$apVar <- re_se$apVar
  re <- .lme_random_effects(fit, ci_level = ci_level)
  fit_stats <- .nlme_fit_stats(fit)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # partial_effect_size = TRUE: as_regression_frame.lme() calls
  # .attach_partial_chi2_to_frame_coefs(), so `partial_chi2` rows are
  # real here. as_regression_frame.gls() does NOT, and .gls_info()
  # below keeps the flag FALSE -- the two declarations differ because
  # the two builders differ. Read by table_regression()'s capability
  # guard, decision 41.
  supports <- list(
    ame = TRUE,
    partial_effect_size = TRUE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = FALSE,
    standardise_refit = TRUE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    # Boundary fit (see .lme_is_singular): drives the footer note and the
    # orchestrator's build-time caveat, exactly as lme4::isSingular()
    # does for merMod. singular_terms stays empty: the diagnostic is
    # model-level, not per-coefficient.
    has_singular = .lme_is_singular(fit),
    singular_terms = character(0),
    # nlme's approximate covariance matrix of the variance parameters is
    # not positive definite: the block has no SE and no CI, and a footer
    # note says why (.lme_apvar_not_pd).
    re_apvar_not_pd = .lme_apvar_not_pd(fit),
    # That matrix is imprecise and could not be computed again:
    # table_regression() warns once per table (.lme_exact_apvar()).
    re_se_imprecise = re_se$imprecise,
    # Data that .nlme_get_data() cannot find: table_regression() warns
    # once per table of what it leaves out.
    data_not_found = is.null(.nlme_get_data(fit)),
    weighted_n = NA_real_,
    title_prefix = "Linear mixed-effects regression",
    exp_applied = FALSE,
    exp_header = NA_character_
  )

  list(
    class = "lme",
    family = list(family = "gaussian", link = "identity"),
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = n_groups,
    weights_kind = "none",
    random_effects = re,
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% spicy_str("note_vcov_classical_model"),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Build the info list for a gls fit. No random effects; correlation
# structure label is surfaced in vcov_label.
.gls_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label_nlme(fit, dv)

  fit_stats <- .nlme_fit_stats(fit)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = FALSE,
    standardise_refit = FALSE
  )

  corr_label <- .gls_corstruct_label(fit)
  default_vcov_label <- if (is.null(corr_label)) {
    spicy_str("note_vcov_classical_model")
  } else {
    spicy_fmt(
      "note_vcov_classical_model_corr",
      .gls_corstruct_words(corr_label)
    )
  }

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    # gls has no random-effect structure to collapse, and nlme::gls()
    # refuses a rank-deficient design outright, so neither singular
    # regime can arise: the flag is a constant here, not a stub.
    has_singular = FALSE,
    singular_terms = character(0),
    data_not_found = is.null(.nlme_get_data(fit)),
    weighted_n = NA_real_,
    title_prefix = "Generalized least squares",
    exp_applied = FALSE,
    exp_header = NA_character_,
    correlation_structure = corr_label
  )

  list(
    class = "gls",
    family = list(family = "gaussian", link = "identity"),
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% default_vcov_label,
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Fit-stats common to lme and gls. r_squared / adj_r_squared are NA
# (classical R^2 not defined for these models); pseudo_r2 is NULL.
.nlme_fit_stats <- function(fit) {
  # An lme fit has the marginal and conditional R^2 of Nakagawa
  # (.nakagawa_r2()). A gls fit has no random effect: NA for both.
  r2_ns <- if (inherits(fit, "lme")) {
    .nakagawa_r2_shown(fit)
  } else {
    list(marginal = NA_real_, conditional = NA_real_)
  }
  list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = NULL,
    r2_marginal = r2_ns$marginal,
    r2_conditional = r2_ns$conditional,
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    log_lik = as.numeric(stats::logLik(fit)),
    deviance = tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ),
    sigma = tryCatch(stats::sigma(fit), error = function(e) NA_real_),
    nobs = as.integer(stats::nobs(fit))
  )
}


# Boundary ("singular") fit: a random-effect covariance block has
# collapsed onto the edge of the parameter space -- a variance at 0, or a
# correlation at +/-1. nlme ships no isSingular() of its own (unlike
# lme4, which the merMod frame calls).
#
# The criterion is the glmmTMB frame's (.re_block_singular()), on the same
# relative scale and for standardized predictors. nlme hands the scale over
# ready-made -- fit$modelStruct$reStruct IS the covariance relative to
# sigma^2, which is also lme4's parameterization, so the blocks are read as
# they come. Multiplying them back by sigma^2 (what nlme::getVarCov() does
# to report absolute variances) is exactly the step that must NOT be taken
# here.
#
# One block per nesting level, or by element of a pdBlocked() one, residual
# excluded by construction (reStruct holds the random effects only). In a
# pdIdent() block, the one variance can collapse.
#
# DIVERGENCE FROM performance::check_singularity.lme(), deliberate. Since
# performance 0.19.0 that method walks the reStruct blocks as we do, so
# it no longer errors on nested fits and its verdict no longer moves with
# the units of the response (before 0.19.0 it read
# diag(nlme::getVarCov(fit)), absolute variances, one level only). One
# difference remains: it tests the diagonal, so a random-effect
# correlation pinned at +/-1 with healthy variances is not singular for
# lme while it is for lmer -- performance's own merMod and glmmTMB
# methods use det(). Our verdict tracks lme4::isSingular(), which is what
# the table note promises the reader.
#
# nlme optimizes on the log-Cholesky scale, where an exact zero variance
# sits at -Inf: a collapsed component lands NEAR 0, never on it, and the
# tolerance is what turns "near" into a verdict. Non-finite variances read
# as not singular; a fit that stopped before converging is a separate
# diagnostic, carried by the engine's own warning -- and its variance
# components lose their SE and CI through .lme_blank_degenerate_vc(), not
# through this flag.
.lme_is_singular <- function(fit, tolerance = 1e-5) {
  blocks <- lapply(fit$modelStruct$reStruct, function(x) {
    if (inherits(x, "pdBlocked")) unclass(x) else list(x)
  })
  blocks <- do.call(c, blocks)
  any(mapply(
    function(x, Z) {
      one <- inherits(x, "pdIdent")
      v <- .re_standardized(as.matrix(x), Z, one || inherits(x, "pdDiag"))
      .re_block_singular(if (one) max(diag(v)) else v, tolerance)
    },
    blocks,
    .lme_re_designs(fit, vapply(blocks, function(x) ncol(as.matrix(x)), 1L))
  ))
}

# .re_designs() by block, on the data of the fit; none when they are gone.
.lme_re_designs <- function(fit, k) {
  data <- .nlme_get_data(fit)
  Z <- if (!is.null(data)) {
    tryCatch(
      stats::model.matrix(fit$modelStruct$reStruct, data),
      error = function(e) NULL
    )
  }
  if (is.null(Z)) {
    return(lapply(k, function(k) NULL))
  }
  at <- which(Z != 0, arr.ind = TRUE)
  .re_designs(at[, 1L], at[, 2L], Z[at], k)
}


# How each grouping level of an lme fit is LABELED in the table, keyed
# by the bare name nlme uses internally. Returns a named character
# vector, outermost level first: c(Dog = "Dog", Side = "Side:Dog").
#
# nlme and lme4 name the same nested block differently. `~ 1 | Dog/Side`
# and `(1 | Dog/Side)` fit the same two levels, but nlme calls the inner
# one "Side" while lme4 expands the slash into `(1|Dog) + (1|Dog:Side)`
# and calls it "Side:Dog" -- verified against lme4::VarCorr(), which is
# what the merMod frame reads. Three levels give "half:Side:Dog",
# "Side:Dog", "Dog": each level is joined to its ancestors with ":",
# innermost component first.
#
# Adopting lme4's spelling is not cosmetic. The RE rows are keyed
# `re::<group>::<term>`, so a table holding the same nested model fitted
# by both engines rendered THREE sigma rows and three N rows with holes
# instead of two aligned ones. It is also the more honest label: nlme's
# bare "Side" has 20 units on Pixel, which are Dog-by-Side combinations,
# not 20 sides -- nlme's own summary writes it "Side %in% Dog".
#
# The nesting order comes from the FITTED object, not from the call:
# lme() normalizes `random = list(Dog = ~day, Side = ~1)` to the same
# `~ Dog/Side` structure as the slash form, and both leave
# modelStruct$reStruct ordered innermost-first. lme has no crossed
# regime -- every level below the outermost is nested in the ones above
# it -- so composing every non-outermost level is always right.
.lme_group_labels <- function(fit) {
  raw <- rev(names(fit$modelStruct$reStruct))
  if (length(raw) == 0L) {
    return(setNames(character(0), character(0))) # nocov  (lme has >= 1)
  }
  setNames(
    vapply(
      seq_along(raw),
      function(k) paste(rev(raw[seq_len(k)]), collapse = ":"),
      character(1)
    ),
    raw
  )
}


# Row order of the variance-component block. nlme's VarCorr lists nested
# blocks outermost-first (Dog, then Side); lme4 lists them innermost-first
# (Side:Dog, then Dog). .lme_group_labels() already adopts lme4's spelling,
# so adopt its order too: the RE block of one structure is then row-for-row
# identical across the two engines rather than merely key-compatible, and a
# multi-model table's row order stops depending on which model the user
# listed first. Stable within a block, and the residual always closes it.
#
# Only NESTED fits move. A single-level fit has one block and comes back
# untouched -- the sort is stable and every non-residual row shares one
# rank.
.lme_order_blocks <- function(vc_df, labels) {
  if (nrow(vc_df) == 0L) {
    return(vc_df) # nocov
  }
  rank_of <- rev(unname(labels)) # innermost level first
  rank <- match(vc_df$group, rank_of)
  # Residual (and anything unrecognized) closes the block.
  rank[is.na(rank)] <- length(rank_of) + 1L
  ord <- order(rank, seq_len(nrow(vc_df)))
  # A frame nothing moves in comes back untouched, rownames included:
  # the reorder must be invisible -- to the byte -- wherever it has
  # nothing to do. The merMod twin (.merMod_order_blocks) already holds
  # this; the asymmetry was noticed at review and is closed here.
  if (identical(ord, seq_len(nrow(vc_df)))) {
    return(vc_df)
  }
  out <- vc_df[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}


# Extract random-effects metadata from an lme fit. nlme::VarCorr.lme()
# returns a CHARACTER matrix with columns "Variance" / "StdDev" and
# rows labeled with the random-effect term names + "Residual".
.lme_random_effects <- function(fit, ci_level = 0.95) {
  # nlme::lme exposes the estimator via fit$method: "REML" (default)
  # or "ML". Feeds the footer's "(REML)" / "(ML)" clarification.
  method <- if (
    !is.null(fit$method) &&
      fit$method %in% c("REML", "ML")
  ) {
    fit$method
  } else {
    NA_character_
  }
  vc <- tryCatch(nlme::VarCorr(fit), error = function(e) NULL)
  # nocov start  (VarCorr() does not error for a valid lme fit)
  if (is.null(vc)) {
    return(utils::modifyList(empty_random_effects(), list(method = method)))
  }
  # nocov end
  raw <- unclass(vc)
  rn <- rownames(raw)
  variances <- suppressWarnings(as.numeric(raw[, "Variance"]))
  sds <- suppressWarnings(as.numeric(raw[, "StdDev"]))

  # Which grouping factor each row belongs to. VarCorr.lme() flattens
  # EVERY level of a nested fit into one character matrix and marks each
  # block with a "<group> =" header row -- the pdMat class sits in the
  # Variance cell, so the header does not parse as a number and is
  # skipped. Walking those headers is the only in-band record of the
  # block a row belongs to. A single-level fit carries no header at all
  # (its group name lives in attr(vc, "title")), and there
  # fit$dims$ngrps[1] IS the grouping factor.
  #
  # ngrps alone is not that record: it runs INNERMOST-first, the reverse
  # of VarCorr's block order. Reading only its first name labeled every
  # block with the innermost group -- on `random = ~ 1 | Dog/Side` both
  # levels printed as "Side", which also sent both intervals() lookups
  # below into the same reStruct block, so the two levels shared one SE
  # and one CI, and the renderer (which keys RE rows on group + term)
  # collapsed them into a single row.
  #
  # The header gives nlme's BARE name for the level ("Side"), which is
  # not what the level is: nlme's own summary prints it "Side %in% Dog",
  # and its 20 units are Dog-by-Side combinations, not 20 sides. It is
  # also not what lme4 calls the same block -- see .lme_group_labels().
  labels <- .lme_group_labels(fit)
  default_group <- labels[[1L]] %||% names(fit$dims$ngrps)[1L]
  current_group <- default_group
  rows <- list()
  for (i in seq_along(rn)) {
    if (is.na(variances[i])) {
      # Sub-header line. When it is a block header ("<group> =") it names
      # the group of every row until the next header; anything else that
      # fails to parse is simply skipped, as before.
      if (grepl("[[:space:]]=$", rn[i])) {
        hdr <- sub("[[:space:]]*=$", "", rn[i])
        # nocov: .lme_group_labels() names every level VarCorr() heads,
        # so the `hdr` arm is not reached.
        current_group <- if (hdr %in% names(labels)) labels[[hdr]] else hdr # nocov
      }
      next
    }
    grp <- if (identical(rn[i], "Residual")) "Residual" else current_group
    rows[[length(rows) + 1L]] <- data.frame(
      group = grp,
      term = if (identical(rn[i], "Residual")) "" else rn[i],
      variance = variances[i],
      sd = sds[i],
      corr = NA_real_,
      stringsAsFactors = FALSE
    )
  }
  # nocov: an lme has one variance row at least (its residual), so the
  # data.frame() arm is not reached.
  vc_df <- if (length(rows) > 0L) do.call(rbind, rows) else data.frame() # nocov

  # `raw_of` maps the displayed (lme4-style) label back to nlme's bare
  # name, which is how the levels of the fit are keyed.
  raw_of <- setNames(names(labels), unname(labels))
  pairs <- .lme_re_pairs(fit)
  vc_df <- .lme_append_correlation_rows(vc_df, pairs, raw_of)

  # Phase 7c7a: extend with Wald SE + CI (at ci_level) via
  # nlme::intervals(). intervals() returns CIs on the SD scale (the
  # natural log-SD parametrization backtransformed); we square to
  # convert to variance scale, and take the SE by the delta method on
  # the log scale (SE(sd) = sd * SE(log sd), SE(sd^2) = 2*sd*SE(sd)).
  vc_df <- .lme_attach_wald_se_ci(
    vc_df,
    fit,
    ci_level = ci_level,
    raw_of = raw_of,
    pairs = pairs
  )

  # Last, so every row above carries its final values: put the blocks in
  # lme4's order (see .lme_order_blocks).
  vc_df <- .lme_order_blocks(vc_df, labels)

  icc <- .merMod_icc(vc_df, fit = fit) # reuse: same variance-ratio rule
  null_lrt <- .compute_null_model_lrt(fit)
  list(
    variance_components = vc_df,
    icc = icc,
    icc_omitted = .merMod_icc_omitted_reason(vc_df, icc),
    method = method,
    null_lrt = null_lrt
  )
}


# The rows of `vc_df` with those of the correlations of each level, before
# the residual. `pairs`: those of .lme_re_pairs(). `raw_of`: nlme's bare name
# of each level, named by its label (see .lme_group_labels), outermost first.
.lme_append_correlation_rows <- function(vc_df, pairs, raw_of) {
  vc_df$is_correlation <- rep(FALSE, nrow(vc_df))
  rows <- lapply(names(raw_of), function(label) {
    p <- pairs[[raw_of[[label]]]]
    if (is.null(p)) {
      return(NULL)
    }
    data.frame(
      group = label,
      term = p$term,
      variance = NA_real_,
      sd = NA_real_,
      corr = p$corr,
      is_correlation = TRUE,
      stringsAsFactors = FALSE
    )
  })
  is_resid <- vc_df$group == "Residual"
  rbind(
    vc_df[!is_resid, , drop = FALSE],
    do.call(rbind, rows),
    vc_df[is_resid, , drop = FALSE]
  )
}


# The correlations of the random effects of each level of an lme fit, under
# nlme's bare name of the level: one row per pair of effects that a block
# correlates, in the order of VarCorr(), NULL for a level without any. `term`
# is the pair, "(Intercept), age", as the lme4 frame writes it, so that the
# same random part aligns across engines; `row`, the name nlme gives its row
# in intervals(), "cor((Intercept),age)"; `corr`, the correlation. The names
# are put together from those of the effects and never taken apart: an
# effect can hold a comma, "poly(age, 2)1".
#
# The correlations come from the fit, not from intervals(), which stops
# whenever fit$apVar is not a matrix, has no "cor(" row under
# lmeControl(natural = FALSE), and one "corr." row for a pdCompSymm block,
# whose correlation is that of all its pairs. A pdSymm block (pdLogChol
# included), alone or inside a pdBlocked one, is read through
# nlme::pdNatural(), the conversion nlme:::intervals.lme() applies: its
# coefficients are the standard deviations, then the correlations. The
# blocks hold the covariance relative to sigma^2, so only the correlations
# are on their final scale.
.lme_re_pairs <- function(fit) {
  of_block <- function(b) {
    effects <- nlme::Names(b)
    n <- length(effects)
    if (n < 2L) {
      return(NULL)
    }
    if (inherits(b, "pdSymm")) {
      b <- nlme::pdNatural(b)
    }
    corr <- if (inherits(b, "pdNatural")) {
      utils::tail(stats::coef(b, unconstrained = FALSE), -n)
    } else if (inherits(b, "pdCompSymm")) {
      rep(stats::coef(b, unconstrained = FALSE)[["corr."]], choose(n, 2L))
    } else {
      return(NULL)
    }
    pair <- utils::combn(effects, 2L)
    data.frame(
      term = paste(pair[1L, ], pair[2L, ], sep = ", "),
      row = sprintf("cor(%s,%s)", pair[1L, ], pair[2L, ]),
      corr = unname(corr),
      stringsAsFactors = FALSE
    )
  }
  lapply(fit$modelStruct$reStruct, function(b) {
    if (inherits(b, "pdBlocked")) {
      do.call(rbind, lapply(b, of_block))
    } else {
      of_block(b)
    }
  })
}


# Whether the SE and CI of the variance components are missing because
# nlme's approximate covariance matrix of the variance parameters is not
# positive definite. fit$apVar is a matrix when nlme computed it, and a
# character string otherwise (nlme:::lmeApVar, lme.formula):
#   * "Non-positive definite approximate variance-covariance": the
#     finite-difference Hessian is not negative definite. TRUE here.
#   * "Approximate variance-covariance matrix not available": the user
#     asked for lmeControl(apVar = FALSE). FALSE: a choice, not a defect.
# intervals() refuses both strings, so the block has no SE and no CI in
# either case. A boundary fit keeps its own note (.lme_is_singular), which
# already says why the SE and CI are omitted.
.lme_apvar_not_pd <- function(fit) {
  av <- fit$apVar
  is.character(av) &&
    length(av) == 1L &&
    startsWith(av, "Non-positive definite") &&
    !.lme_is_singular(fit)
}


# The covariance matrix of the variance parameters (fit$apVar), precise enough
# for the SE and the intervals nlme::intervals() reads off it.
#
# nlme::lme() differentiates its log-likelihood by finite differences, with a
# step of `.relStep` (6e-6) times each parameter. The step of a parameter close
# to zero on its scale (the log of a standard deviation near 1, the transform
# of a correlation near 0) is so short that the rounding of the log-likelihood
# takes over, the more so the larger the data. On 10,000 rows, the SE of a
# correlation came out at 0.028 for 0.144 with lmer(), or the matrix was not
# positive definite. A longer step has another error, proportional to it: the
# cross derivatives of nlme::fdHess() are one-sided. With varPower(), a step of
# 1e-4 gives a residual SE 3.9 % too small, 1e-3 one 26 % too small.
#
# The matrix of nlme is kept when its step is the default one and its rounding
# predicted within .LME_APVAR_ROUNDING. Otherwise the model is fitted again
# twice, at the steps .LME_APVAR_STEPS, and the information matrix is
# extrapolated to a step of zero: within 0.08 % of numDeriv::hessian() of the
# dense log-likelihood on eleven models.
#
# `shown`: FALSE for a table without the rows that read the matrix. Returns
# the matrix, or the string of nlme, and whether the matrix is imprecise and
# could not be computed again.
.lme_exact_apvar <- function(fit, shown = TRUE) {
  kept <- function(imprecise) {
    list(apVar = fit$apVar, imprecise = imprecise)
  }
  not_pd <- "Non-positive definite"
  # lmeControl(apVar = FALSE) is a choice, and a boundary fit has no SE.
  off <- is.character(fit$apVar) && !startsWith(fit$apVar, not_pd)
  if (!shown || off || .lme_is_singular(fit)) {
    return(kept(FALSE))
  }
  default <- nlme::lmeControl()
  env <- environment(fit$terms)
  given <- tryCatch(eval(fit$call$control, env), error = function(e) NULL)
  control <- default
  control[names(given)] <- given
  steps <- c(".relStep", "minAbsParApVar")
  if (
    is.matrix(fit$apVar) &&
      identical(control[steps], default[steps]) &&
      .lme_apvar_rounding(fit, default) <= .LME_APVAR_ROUNDING
  ) {
    return(kept(FALSE))
  }
  control$minAbsParApVar <- default$minAbsParApVar
  # The matrix of the standard deviations and correlations, those of the rows,
  # whatever the control holds: its variable can have changed since the fit.
  control[c("apVar", "natural")] <- TRUE
  again <- list()
  for (step in .LME_APVAR_STEPS) {
    control$.relStep <- step
    v <- .lme_refit_apvar(fit, control, env)
    if (is.null(v)) {
      return(kept(is.matrix(fit$apVar)))
    }
    if (!is.matrix(v)) {
      return(list(apVar = v, imprecise = FALSE))
    }
    again <- c(again, list(v))
  }
  # On the scale of the SE of the first matrix: the parameters of a variance
  # function can have SE of very different sizes.
  se <- sqrt(diag(again[[1L]]))
  info <- lapply(again, function(v) solve(v / tcrossprod(se)))
  slope <- (info[[2L]] - info[[1L]]) / diff(.LME_APVAR_STEPS)
  info <- info[[1L]] - slope * .LME_APVAR_STEPS[[1L]]
  if (any(eigen(info, symmetric = TRUE, only.values = TRUE)$values <= 0)) {
    return(list(apVar = not_pd, imprecise = FALSE))
  }
  # The attributes intervals() reads: `Pars` and `natural`.
  out <- again[[1L]]
  out[] <- solve(info) * tcrossprod(se)
  list(apVar = out, imprecise = FALSE)
}

# The largest rounding .lme_exact_apvar() leaves in a matrix of nlme, as a part
# of an SE. On 160 simulated fits, the SE kept under 0.2 % are within 0.6 % of
# those of the matrix computed again, and those kept under 1 % within 4 %.
.LME_APVAR_ROUNDING <- 0.002

# The values of `.relStep` of the two fits .lme_exact_apvar() extrapolates from.
.LME_APVAR_STEPS <- c(3e-4, 1e-3)

# The error the rounding of the log-likelihood puts in the SE of the variance
# parameters, as a part of each SE: half that of the second derivative
# (1 / SE^2), itself the rounding of the log-likelihood over the squared step.
# The largest one.
.lme_apvar_rounding <- function(fit, control) {
  pars <- attr(fit$apVar, "Pars")
  step <- pmax(abs(pars), control$minAbsParApVar) * control$.relStep
  rounding <- .Machine$double.eps * abs(as.numeric(fit$logLik))
  max(diag(fit$apVar) * rounding / step^2) / 2
}

# The `apVar` of the model fitted again under `control`. NULL when its data are
# not found, when the fit fails, or when it is not the same model: the data can
# have changed where .nlme_get_data() does not look. A log-likelihood within
# 1e-4 leaves the parameters within 0.015 of an SE. The fit is deterministic:
# both differences were 0 on 160 fits.
.lme_refit_apvar <- function(fit, control, env) {
  data <- .nlme_get_data(fit)
  if (is.null(data)) {
    return(NULL)
  }
  call <- fit$call
  call[[1L]] <- quote(nlme::lme)
  call$data <- data
  # .nlme_get_data() has already applied `subset`.
  call$subset <- NULL
  call$control <- control
  again <- tryCatch(
    suppressWarnings(suppressMessages(eval(call, env))),
    error = function(e) NULL
  )
  pars <- function(f) {
    unname(c(nlme::fixef(f), stats::coef(f$modelStruct), f$sigma))
  }
  same <- !is.null(again) &&
    isTRUE(abs(again$logLik - fit$logLik) <= 1e-4) &&
    isTRUE(all.equal(pars(again), pars(fit), tolerance = 1e-4))
  if (same) again$apVar
}


# Attach Wald SE + CI (at ci_level) on variance scale via
# nlme::intervals(). `raw_of` maps the displayed group label back to
# nlme's bare name, which is how intervals()$reStruct is keyed (see
# .lme_group_labels). The correlation rows of a level are those of `pairs`
# (.lme_re_pairs()), in the same order.
.lme_attach_wald_se_ci <- function(
  vc_df,
  fit,
  ci_level = 0.95,
  raw_of = NULL,
  pairs = .lme_re_pairs(fit)
) {
  bare <- function(g) {
    if (!is.null(raw_of) && g %in% names(raw_of)) unname(raw_of[[g]]) else g
  }
  # nocov start  (only invoked from the defensive guards below)
  na_block <- function(df) {
    df$std_error <- NA_real_
    df$ci_lower <- NA_real_
    df$ci_upper <- NA_real_
    df$ci_method <- NA_character_
    df
  }
  # nocov end
  if (nrow(vc_df) == 0L) {
    return(na_block(vc_df)) # nocov
  }
  # Boundary fit: this guard does real work. nlme::intervals() does not
  # consistently refuse one -- it errors ("Non-positive definite
  # approximate variance-covariance") on some boundary fits and returns a
  # degenerate [0, Inf] on others, which would reach the table as an
  # interval. Suppress on the flag instead, the merMod precedent, so the
  # singular footer's claim holds by construction rather than by luck.
  if (.lme_is_singular(fit)) {
    return(na_block(vc_df))
  }

  ci_obj <- tryCatch(
    nlme::intervals(fit, level = ci_level, which = "var-cov"),
    error = function(e) NULL
  )
  if (is.null(ci_obj)) {
    return(na_block(vc_df))
  }

  vc_df$std_error <- NA_real_
  vc_df$ci_lower <- NA_real_
  vc_df$ci_upper <- NA_real_
  vc_df$ci_method <- NA_character_

  # z at the SAME level as the intervals() call: the SE is read off the
  # interval (see .re_delta_se), so the two must stay coupled.
  z <- stats::qnorm(0.5 + ci_level / 2)
  is_corr <- if ("is_correlation" %in% colnames(vc_df)) {
    vc_df$is_correlation %in% TRUE
  } else {
    rep(FALSE, nrow(vc_df))
  }
  cor_row <- rep(NA_character_, nrow(vc_df))
  for (g in unique(vc_df$group[is_corr])) {
    cor_row[is_corr & vc_df$group == g] <- pairs[[bare(g)]]$row
  }
  for (i in seq_len(nrow(vc_df))) {
    g <- vc_df$group[i]
    t <- vc_df$term[i]

    if (isTRUE(is_corr[i])) {
      # A Wald interval on atanh(rho), back-transformed to rho.
      group_ci <- ci_obj$reStruct[[bare(g)]]
      if (is.null(group_ci)) {
        next # nocov
      }
      row_idx <- match(cor_row[i], rownames(group_ci))
      if (is.na(row_idx)) {
        # No "cor(" row: a pdCompSymm block (its one "corr." row), or
        # lmeControl(natural = FALSE), whose rows are covariances on a
        # scale the delta method here does not know: the cells stay empty.
        blk <- fit$modelStruct$reStruct[[bare(g)]]
        if (inherits(blk, "pdCompSymm") && "corr." %in% rownames(group_ci)) {
          r <- group_ci["corr.", ]
          se <- .lme_cs_corr_se(
            r[["est."]],
            r[["lower"]],
            r[["upper"]],
            z,
            length(nlme::Names(blk))
          )
          if (!is.na(se)) {
            vc_df$std_error[i] <- se
            vc_df$ci_lower[i] <- r[["lower"]]
            vc_df$ci_upper[i] <- r[["upper"]]
            vc_df$ci_method[i] <- "wald"
          }
        }
        next
      }
      cor_lower <- group_ci[row_idx, "lower"]
      cor_upper <- group_ci[row_idx, "upper"]
      # nlme's interval is Wald on atanh(rho): delta method there.
      vc_df$std_error[i] <- .re_delta_se(
        group_ci[row_idx, "est."],
        cor_lower,
        cor_upper,
        z,
        scale = "atanh"
      )
      vc_df$ci_lower[i] <- cor_lower
      vc_df$ci_upper[i] <- cor_upper
      vc_df$ci_method[i] <- "wald"
      next
    }

    if (identical(g, "Residual")) {
      sigma_ci <- ci_obj$sigma
      if (is.null(sigma_ci) || length(sigma_ci) != 3L) {
        next # nocov
      }
      sd_est <- unname(sigma_ci["est."])
      sd_lower <- unname(sigma_ci["lower"])
      sd_upper <- unname(sigma_ci["upper"])
    } else {
      group_ci <- ci_obj$reStruct[[bare(g)]]
      if (is.null(group_ci)) {
        next # nocov
      }
      target <- paste0("sd(", t, ")")
      # A pdCompSymm block has one standard deviation, shared by its
      # terms: intervals() names its row "std. dev", a Wald interval on
      # log(sd) from fit$apVar, as for the "sd(" rows.
      if (
        !target %in% rownames(group_ci) &&
          inherits(fit$modelStruct$reStruct[[bare(g)]], "pdCompSymm")
      ) {
        target <- "std. dev"
      }
      row_idx <- match(target, rownames(group_ci))
      if (is.na(row_idx)) {
        next # nocov
      }
      sd_est <- group_ci[row_idx, "est."]
      sd_lower <- group_ci[row_idx, "lower"]
      sd_upper <- group_ci[row_idx, "upper"]
    }
    # nlme's interval is Wald on log(sd): SE(sd) = sd * SE(log sd), and
    # SE(sd^2) = 2 * sd * SE(sd).
    se_sd <- .re_delta_se(sd_est, sd_lower, sd_upper, z, scale = "log")
    vc_df$std_error[i] <- 2 * sd_est * se_sd
    vc_df$ci_lower[i] <- max(0, sd_lower)^2
    vc_df$ci_upper[i] <- sd_upper^2
    vc_df$ci_method[i] <- "wald"
  }
  .lme_blank_degenerate_vc(vc_df)
}


# SE of the correlation of a pdCompSymm block of n terms, read off the
# interval nlme gives for it. nlme estimates that correlation on the scale
# g(r) = log((r + 1/(n - 1)) / (1 - r)) (pdConstruct.pdCompSymm) and its
# interval is Wald there: the SE is the delta method on g when the
# interval is centred on g(est), as .re_delta_se() checks for its scales.
# NA otherwise, so the row shows no SE and no CI rather than a guess.
.lme_cs_corr_se <- function(est, lower, upper, z, n) {
  g <- function(r) suppressWarnings(log((r + 1 / (n - 1)) / (1 - r)))
  gl <- g(lower)
  gu <- g(upper)
  ge <- g(est)
  centred <- all(is.finite(c(gl, gu, ge))) &&
    gu > gl &&
    abs((gl + gu) / 2 - ge) <= 1e-6 * (gu - gl)
  if (!centred) {
    return(NA_real_)
  }
  (gu - gl) / (2 * z) / (1 / (est + 1 / (n - 1)) + 1 / (1 - est))
}


# Second line of defense, independent of the singular flag: a Wald
# quantity that came back non-finite says nothing and must not reach the
# table. nlme::intervals() returns an open [0, Inf] bound on a component
# it cannot bound, which squares to an infinite variance-scale CI.
# Blanking the row renders it as the undefined glyph, like any other
# unavailable cell. Twin of .glmmTMB_blank_degenerate_vc(); the same
# limitation applies (a finite but absurd interval is the boundary
# flag's business, not this guard's).
.lme_blank_degenerate_vc <- function(vc_df) {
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


# Inspect the correlation structure on a gls fit. Returns a short
# label like "corCompSymm" or NULL if no structure was specified.
.gls_corstruct_label <- function(fit) {
  cs <- fit$modelStruct$corStruct
  if (is.null(cs)) {
    return(NULL)
  }
  class(cs)[1L]
}

# The words a note gives a correlation class of nlme: the method, never
# the class name, with the keys of the mmrm structures. A class nlme does
# not ship (a user's corStruct) keeps its name, an identifier.
.gls_corstruct_words <- function(cls) {
  key <- switch(
    cls,
    corSymm = ,
    corNatural = "note_gee_structure_unstructured",
    corCompSymm = "note_cov_structure_cs",
    corAR1 = "note_cov_structure_ar1",
    corCAR1 = "note_cov_structure_car1",
    corARMA = "note_cov_structure_arma",
    corExp = "note_cov_structure_sp_exp",
    corGaus = "note_cov_structure_sp_gau",
    corLin = "note_cov_structure_lin",
    corRatio = "note_cov_structure_ratio",
    corSpher = "note_cov_structure_spher",
    NULL
  )
  if (is.null(key)) cls else spicy_str(key)
}


# The rows of an lme or gls, in the order of the fit. NULL when the data
# cannot be found. Every reader of the data of an lme or gls goes through
# it (coefficient rows, R2, re_test, partial tests, AME, standardization,
# the cluster-robust check).
#
# The rows are read in the fit, never recomputed: an lme keeps the names
# of the rows it used in rownames(fit$fitted), a gls in names(fit$fitted),
# whatever `subset`, `na.action` or `keep.data`. nlme::getData() is not
# used: it drops the positions of `na.action` from the whole data and only
# then applies `subset`, while those positions count in the frame `subset`
# has already restricted, so it returns rows the model did not use (nlme
# 3.1-173), and with na.exclude it drops nothing.
.nlme_get_data <- function(fit) {
  used <- if (inherits(fit, "lme")) rownames(fit$fitted) else names(fit$fitted)
  if (is.null(used)) {
    return(NULL) # nocov (nlme fits always name their fitted values)
  }
  for (cand in .nlme_call_data(fit)) {
    idx <- match(used, rownames(cand$data))
    if (anyNA(idx)) {
      next
    }
    # A fit on every row of its data, in their order, reads the data as
    # they are, with their attributes.
    rows <- if (identical(idx, seq_len(nrow(cand$data)))) {
      cand$data
    } else {
      cand$data[idx, , drop = FALSE]
    }
    # Indexing drops the label of a plain column: give it back.
    for (nm in names(rows)) {
      lab <- attr(cand$data[[nm]], "label", exact = TRUE)
      if (!is.null(lab) && is.null(attr(rows[[nm]], "label", exact = TRUE))) {
        attr(rows[[nm]], "label") <- lab
      }
    }
    if (cand$kept || .nlme_rows_match_fit(fit, rows)) {
      return(rows)
    }
  }
  NULL
}

# The model frame of a fit, whose columns name the rows of a table. For an lme
# or a gls, stats::model.frame() returns the variance structures of the fit
# (`formula$model` reads its `modelStruct`): theirs is built from their data,
# with the variables of the random terms. NULL when the data are not found.
.fit_model_frame <- function(fit) {
  if (!inherits(fit, c("lme", "gls"))) {
    return(stats::model.frame(fit))
  }
  data <- .nlme_get_data(fit)
  if (is.null(data)) {
    return(NULL)
  }
  random <- fit$modelStruct$reStruct
  parts <- c(
    list(stats::terms(fit)),
    if (!is.null(random)) unlist(list(stats::formula(random)))
  )
  columns <- lapply(parts, function(f) as.list(stats::model.frame(f, data)))
  columns <- unlist(unname(columns), recursive = FALSE)
  columns[!duplicated(names(columns))]
}

# The candidates for the data of the call of an lme or gls, in this order:
# the copy an lme keeps (keep.data = TRUE), `data` evaluated in the
# environment of the formula (where the fit was made, inside a function
# too), then from nlme's namespace and the search path, as
# nlme::getData() does. Without `data`, the variables themselves. A variable
# of the formulas kept outside the data, which nlme evaluates from its
# namespace on, is read with them (.ame_add_outside()). A list of
# list(data, kept).
.nlme_call_data <- function(fit) {
  out <- list()
  if (is.data.frame(fit$data)) {
    out[[1L]] <- list(data = fit$data, kept = TRUE)
  }
  expr <- fit$call$data
  if (is.null(expr)) {
    # `gls(y ~ x)`: the variables of the workspace.
    d <- .cluster_data_with(fit, names(fit$groups), global = TRUE)
    if (is.data.frame(d)) {
      out[[length(out) + 1L]] <- list(data = d, kept = FALSE)
    }
    return(out)
  }
  # A call with `data = data` finds utils::data() from the namespace.
  for (env in list(environment(fit$terms), asNamespace("nlme"))) {
    if (is.null(env)) {
      next # nocov (nlme fits always carry their terms)
    }
    d <- tryCatch(eval(expr, env), error = function(e) NULL)
    if (is.data.frame(d)) {
      out[[length(out) + 1L]] <- list(data = d, kept = FALSE)
    }
  }
  lapply(out, function(cand) {
    cand$data <- .ame_add_outside(cand$data, fit, asNamespace("nlme"))
    cand
  })
}

# Are the rows of an evaluated candidate those of the fit? The response
# evaluated on them must equal the response the fit holds (fitted plus
# residuals), and the fixed part predicted on them must equal the fitted
# values at level 0 (a predictor changed since the fit). A covariate read
# only by the variance function or the correlation is not checked.
.nlme_rows_match_fit <- function(fit, rows) {
  if (inherits(fit, "lme")) {
    y_fit <- fit$fitted[, 1L] + fit$residuals[, 1L]
    fixed_fit <- fit$fitted[, 1L]
  } else {
    y_fit <- as.numeric(fit$fitted) + as.numeric(fit$residuals)
    fixed_fit <- as.numeric(fit$fitted)
  }
  form <- stats::formula(fit)
  y <- tryCatch(
    eval(form[[2L]], rows, environment(form)),
    error = function(e) NULL
  )
  # gls() has no residuals of a factor, and keeps its contrasts, of which
  # predict() warns: the predictions alone decide.
  coded <- is.factor(y) && all(is.na(y_fit))
  if (coded) {
    y <- y_fit <- as.numeric(y)
    fit$contrasts[[deparse1(form[[2L]])]] <- NULL
  }
  if (
    !(is.numeric(y) || is.logical(y)) ||
      !isTRUE(all.equal(
        as.numeric(y),
        as.numeric(y_fit),
        tolerance = 1e-8,
        check.attributes = FALSE
      ))
  ) {
    return(FALSE)
  }
  pred <- tryCatch(
    .without_contrasts_dropped(
      if (inherits(fit, "lme")) {
        stats::predict(fit, newdata = rows, level = 0)
      } else {
        stats::predict(fit, newdata = rows)
      }
    ),
    error = function(e) NULL
  )
  # A prediction that cannot be computed keeps the rows when every
  # variable of the formula is still one of their columns: their names
  # and their response already match the fit. A variable that is gone is
  # data that changed.
  if (is.null(pred)) {
    return(!coded && all(all.vars(form) %in% names(rows)))
  }
  isTRUE(all.equal(
    as.numeric(pred),
    as.numeric(fixed_fit),
    tolerance = 1e-6,
    check.attributes = FALSE
  ))
}


# DV label extractor for nlme fits. stats::model.frame() is broken
# for lme / gls (returns reStruct / corStruct), so we go through
# nlme::getData() to find the response column.
.extract_dv_label_nlme <- function(fit, dv) {
  tryCatch(
    {
      d <- .nlme_get_data(fit)
      if (is.null(d) || !(dv %in% names(d))) {
        return(dv)
      }
      lab <- attr(d[[dv]], "label")
      if (is.character(lab) && length(lab) == 1L && nzchar(lab)) lab else dv
    },
    error = function(e) dv
  )
}
