# ---------------------------------------------------------------------------
# Phase 6b: as_regression_frame() method for fixest fits.
#
# fixest::feols (OLS), feglm (general family), fepois, femlm, fenegbin,
# ... all share class "fixest" -- the family slot disambiguates them.
#
# Key quirks vs lm/glm:
#   * NO (Intercept) row in coef when fixed effects absorb it; the
#     fixed-effect grouping sizes are stashed in info$extras$fixef_sizes
#     and info$n_groups. A fit without fixed effects keeps its intercept.
#   * stats::model.frame(fit) returns an empty list. Polymorphic
#     accessor .spicy_get_xlevels() routes through
#     eval(fit$call$data, envir = fit$call_env) instead.
#   * stats::family(fit) errors for feols (OLS-only); for feglm /
#     fepois it returns the family object.
#   * Inference comes from summary(fit)$coeftable. For OLS the columns
#     are "Estimate / Std. Error / t value / Pr(>|t|)" (Wald-t on
#     degrees_freedom(fit, "t")). For GLM-like fits the columns are
#     "z value / Pr(>|z|)" (Wald z-asymptotic), except the families whose
#     dispersion fixest estimates (gaussian, Gamma, quasi-*), which
#     report t.
#   * attr(coeftable, "vcov_type") carries a human label like "IID",
#     "Clustered (Month)", "Newey-West", etc. -- surfaced directly in
#     info$vcov_label.
#   * fitstat(fit, type = c("r2", "ar2", "wr2")) gives the standard /
#     adjusted / within R^2. Default for OLS includes within R^2 which
#     is the FE-partialled-out variant.
# ---------------------------------------------------------------------------

# A fixest model with fixed effects only (`y ~ 1 | f`) has no coefficient,
# so no row to show (and vcov() is NULL): refuse it as table_regression()
# refuses any model with no row to show. Called before the frames are
# built, so the message names the model as the other refusals do
# ("Model 2", or the name the user gave it, even "M2").
.refuse_fixest_fe_only <- function(models, panel = NULL) {
  fe_only <- vapply(
    models,
    function(m) inherits(m, "fixest") && length(stats::coef(m)) == 0L,
    logical(1)
  )
  if (!any(fe_only)) {
    return(invisible(NULL))
  }
  # A panel of a stacked table is gathered with the others by its driver.
  msg <- function(it) {
    nm <- it$names
    c(
      sprintf(
        "%s %s no rows to show: %s fixed effects only.",
        paste(nm, collapse = ", "),
        if (length(nm) > 1L) "have" else "has",
        if (length(nm) > 1L) "they have" else "it has"
      ),
      "i" = paste0(
        "fixest absorbs fixed effects instead of reporting them as ",
        "coefficients."
      ),
      "i" = "Add a predictor before the `|` of the formula."
    )
  }
  items <- list(names = .model_display_names(models, panel)[fe_only])
  spicy_abort(
    msg(items),
    class = "spicy_empty_table",
    spicy_gather = .reg_gather(panel, "fe_only", items, msg)
  )
}

# femlm(), fenegbin() and feNmlm() take no weights. Called with `weights`,
# fixest (0.14.2) warns that it is not one of their arguments, fits the
# model without them and keeps them in the fit, so the note read "Weights:
# w." over estimates that no weight entered (measured 2026-12-19:
# coefficients equal to those of the fit without weights, gap 0, for the
# four families of femlm(), for fenegbin() and for feNmlm()). A lean fit
# drops the weights and keeps them in its call. Run by table_regression()
# before any argument is resolved (.refuse_out_of_scope_model()) and by the
# frame method.
.fixest_refuse_ignored_weights <- function(fit) {
  if (!identical(fit$method_type, "feNmlm")) {
    return(invisible(NULL))
  }
  if (is.null(fit$call[["weights"]]) && is.null(fit[["weights"]])) {
    return(invisible(NULL))
  }
  fun <- as.character(fit$method %||% "femlm")[1L]
  fam <- as.character(fit$family %||% "")[1L]
  remedy <- if (identical(fun, "feNmlm")) {
    "Refit without `weights`: fixest has no weighted version of this estimator."
  } else {
    sprintf(
      "Fit the weighted model with %s, which takes `weights`, or refit without `weights`.",
      switch(
        fam,
        negbin = if (length(fit$fixef_vars) > 0L) {
          "`MASS::glm.nb()` and the fixed effects as factors"
        } else {
          "`MASS::glm.nb()`"
        },
        logit = "`fixest::feglm()` and `family = \"binomial\"`",
        gaussian = "`fixest::feols()`",
        "`fixest::fepois()`"
      )
    )
  }
  spicy_abort(
    c(
      sprintf(
        "A `fixest::%s()` fit called with `weights` is not supported by `table_regression()`.",
        fun
      ),
      "x" = sprintf(
        paste0(
          "`%s()` ignores `weights`: fixest warns at the fit, and the ",
          "estimates are those of the model without weights."
        ),
        fun
      ),
      "i" = remedy
    ),
    class = "spicy_unsupported"
  )
}


#' `as_regression_frame()` method for `fixest` fits.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.fixest <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_fixest_available()
  .fixest_refuse_ignored_weights(fit)

  # Family disambiguation. feglm / fepois store fit$family as a glm-family
  # *list* (gaussian / binomial / poisson / Gamma / ...). femlm and
  # fenegbin instead store a character string: "poisson", "logit",
  # "gaussian" or "negbin" (fenegbin is "negbin", with the dispersion
  # theta in fit$theta). Every one of these is a maximum-likelihood fit
  # with no classical R^2, and the femlm / fenegbin coeftable reports
  # asymptotic Wald z ("z value" / "Pr(>|z|)", df = Inf) for all four
  # strings -- so they share the GLM-like processing path. feols (OLS) is
  # the only remaining case: fit$family is NULL and inference is Wald-t.
  is_glm <- is.character(fit$family) || is.list(fit$family)
  coefs <- .fixest_coefs(fit, ci_level = ci_level, is_glm = is_glm)
  # AME rows when requested (finding M2): response-scale avg_slopes().
  # `vcov` is always the fit's own estimator here -- the variance comes
  # from fixest's own vcov interface (whatever summary(fit)$coeftable
  # reports; "IID" unless the user asked for something else at
  # estimation or in summary()), and spicy's HC* / CR* / resampling
  # tokens are refused up front by .robust_vcov_support(), which grants
  # fixest "classical" only. A GLM with fixed effects has no AME (see
  # .fixest_ame_ok()), so none is attempted. The AME rows take the
  # distribution of the B rows (.ame_reference_df()): t on fixest's
  # degrees of freedom when fixest reports t, z otherwise.
  if (.fixest_ame_ok(fit, is_glm)) {
    coefs <- .attach_ame_to_frame_coefs(
      coefs,
      fit,
      ci_level,
      show_columns,
      vcov_type = vcov,
      cluster = cluster
    )
    coefs <- .fixest_align_ame_rows(coefs, fit)
  }
  coefs <- .fixest_display_terms(coefs, fit)
  info <- .fixest_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    is_glm = is_glm
  )

  new_regression_frame(coefs, info, fit)
}


# ---- Internal helpers -----------------------------------------------------

# The rows take the names lm(), ivreg() and iv_robust() give the same
# terms, so that the fits align in one table and `labels`, `keep` and
# `drop` take the variable's name. fixest names the second-stage
# coefficient of an endogenous regressor "fit_<x>" (etable() prints
# "<x>") and writes `I(x^2)` as `I(I(x^2))`. A variable that is really
# called "fit_x" keeps its name: only fit$iv_endo_names_fit is renamed.
.fixest_display_terms <- function(coefs, fit) {
  own_label <- coefs$label == coefs$term
  coefs$term <- .fixest_row_terms(coefs$term, fit)
  coefs$parent_var <- .fixest_row_terms(coefs$parent_var, fit)
  coefs$label[own_label] <- coefs$term[own_label]
  coefs
}

# The row name of each fixest coefficient name `x` (see above), also the
# key `labels` reads (.reg_coef_keys_of()).
.fixest_row_terms <- function(x, fit) {
  if (.fixest_is_iv_second_stage(fit)) {
    i <- match(x, as.character(fit[["iv_endo_names_fit"]]))
    x[!is.na(i)] <- as.character(fit[["iv_endo_names"]])[i[!is.na(i)]]
  }
  ii <- !is.na(x) & grepl("I(I(", x, fixed = TRUE)
  x[ii] <- vapply(x[ii], .unwrap_double_I, character(1), USE.NAMES = FALSE)
  # A level of a plain i() factor, "Month::6", is named as lm names it,
  # "factor(Month)6" (.fixest_i_factors()).
  fac <- .fixest_i_factors(fit)
  for (f in names(fac)) {
    hit <- !is.na(x) & x %in% paste0(f, "::", fac[[f]]$levels)
    x[hit] <- paste0(fac[[f]]$key, substring(x[hit], nchar(f) + 3L))
  }
  x
}

# The variables of the terms of a fit that hold a call of `i()`.
.fixest_i_vars <- function(fit) {
  tt <- tryCatch(stats::terms(fit), error = function(e) NULL)
  calls <- as.list(attr(tt, "variables"))[-1L]
  unlist(lapply(Filter(function(e) .call_is(e, "i"), calls), all.vars))
}

# The plain i() factors of a fit, which the table shows as lm shows a
# factor: `i(x)` or `i(x, ref = <one level>)`, a term of its own. A
# numeric x is keyed `factor(x)`, the name lm gives it, so that the two
# fill one block; a factor, character or logical x by its name. Left
# out, their rows kept as fixest names them ("x::a"): an interaction
# (`i(x, z)`, `i(x, i.z)`, `i(x):z`), several references, `keep`,
# `drop` or `bin`, `sunab()`, a variable two i() terms enter. A list by
# variable: the key, the term label, the levels, the reference (NA
# without one, `0 + i(x)`).
.fixest_i_factors <- function(fit) {
  info <- fit[["model_matrix_info"]]
  if (length(info) == 0L || isTRUE(fit[["is_sunab"]])) {
    return(list())
  }
  tl <- tryCatch(
    attr(stats::terms(fit), "term.labels"),
    error = function(e) NULL
  )
  vars <- terms <- character(0)
  for (t in tl[startsWith(tl, "i(")]) {
    e <- tryCatch(str2lang(t), error = function(e) NULL)
    if (!is.call(e) || !identical(e[[1L]], as.name("i"))) {
      next
    }
    a <- as.list(e)[-1L]
    nms <- names(a) %||% rep("", length(a))
    pos <- which(!nzchar(nms))
    if (
      length(pos) == 1L &&
        all(nms[nzchar(nms)] %in% "ref") &&
        is.name(a[[pos]])
    ) {
      vars <- c(vars, as.character(a[[pos]]))
      terms <- c(terms, t)
    }
  }
  once <- !vars %in% vars[duplicated(vars)]
  vars <- vars[once]
  terms <- terms[once]
  out <- list()
  for (m in info) {
    f <- m[["f_name"]]
    if (
      !is.character(f) ||
        !f %in% vars ||
        isTRUE(m[["is_inter_num"]]) ||
        isTRUE(m[["is_inter_fact"]]) ||
        length(m[["ref"]]) > 1L
    ) {
      next
    }
    out[[f]] <- list(
      key = if (isTRUE(m[["is_num"]])) {
        paste0("factor(", f, ")")
      } else {
        .reg_tick_names(f)
      },
      term = terms[[match(f, vars)]],
      levels = .level_names(m[["items"]]),
      ref = if (length(m[["ref"]]) == 1L) {
        .level_names(m[["ref"]])
      } else {
        NA_character_
      }
    )
  }
  out
}

# "I(I(x^2))" -> "I(x^2)", inside an interaction too; a name that does
# not parse is kept.
.unwrap_double_I <- function(name) {
  unwrap <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    is_I <- function(z) is.call(z) && identical(z[[1L]], as.name("I"))
    if (is_I(e) && length(e) == 2L && is_I(e[[2L]])) {
      return(unwrap(e[[2L]]))
    }
    for (k in seq_along(e)[-1L]) {
      e[[k]] <- unwrap(e[[k]])
    }
    e
  }
  tryCatch(deparse1(unwrap(str2lang(name))), error = function(e) name)
}

.check_fixest_available <- function() {
  .spicy_require("fixest", "A fixest fit")
}


# Build the coefs tibble. Reads inference from summary(fit)$coeftable.
.fixest_coefs <- function(fit, ci_level, is_glm) {
  cf <- stats::coef(fit)
  est <- unname(cf)
  nm <- names(cf)
  V <- as.matrix(stats::vcov(fit))
  se <- sqrt(diag(V))[nm]

  sm <- summary(fit)$coeftable
  # fixest reports a t statistic for OLS and for the GLM families whose
  # dispersion it estimates (gaussian, Gamma, quasi-*), a z statistic
  # otherwise: follow the column it reports, as summary.glm() is followed.
  if (is_glm && "z value" %in% colnames(sm)) {
    # GLM-like fixest: Wald z-asymptotic.
    stat <- unname(sm[nm, "z value"])
    p_value <- unname(sm[nm, "Pr(>|z|)"])
    df <- rep(Inf, length(est))
    z_crit <- stats::qnorm(0.5 + ci_level / 2)
    ci_lower <- est - z_crit * se
    ci_upper <- est + z_crit * se
    test_type_col <- rep("z", length(est))
  } else {
    # OLS, or a GLM family with an estimated dispersion: Wald-t on the
    # degrees of freedom of fixest's own p-values and confint(). They
    # equal df.residual under iid errors and are far fewer under
    # clustered ones (by default the number of clusters minus one), so
    # the interval must take them from fixest too.
    stat <- unname(sm[nm, "t value"])
    p_value <- unname(sm[nm, "Pr(>|t|)"])
    dfr <- fixest::degrees_freedom(fit, "t")
    # nocov: defensive; degrees_freedom() is NA only when fixest could not
    # compute the variance, whose standard errors are then NA too.
    if (is.null(dfr) || !is.finite(dfr)) {
      dfr <- Inf # nocov
    }
    df <- rep(as.numeric(dfr), length(est))
    t_crit <- stats::qt(0.5 + ci_level / 2, df = dfr)
    ci_lower <- est - t_crit * se
    ci_upper <- est + t_crit * se
    test_type_col <- rep("t", length(est))
  }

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
    test_type = test_type_col,
    stringsAsFactors = FALSE
  )

  ref_rows <- .fixest_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  # A plain i() factor (.fixest_i_factors()): its levels in the factor's
  # block, its reference a row of its own, as lm shows a factor. The
  # terms keep fixest's names here ("Month::6"), which the AME rows are
  # matched on (.fixest_align_ame_rows()); .fixest_display_terms() gives
  # them lm's.
  fac <- .fixest_i_factors(fit)
  for (f in names(fac)) {
    lv <- fac[[f]]$levels
    hit <- coefs$term %in% paste0(f, "::", lv)
    if (!any(hit)) {
      next
    }
    coefs$parent_var[hit] <- fac[[f]]$key
    coefs$label[hit] <- substring(coefs$term[hit], nchar(f) + 3L)
    coefs$factor_level_pos[hit] <- match(coefs$label[hit], lv)
    ref <- fac[[f]]$ref
    if (!is.na(ref)) {
      coefs <- rbind(
        coefs,
        data.frame(
          term = paste0(f, "::", ref),
          parent_var = fac[[f]]$key,
          label = ref,
          factor_level_pos = match(ref, lv),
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
      )
    }
  }
  coefs
}


# Reference-row synthesis. detect_factor_terms() routes through the
# polymorphic .spicy_get_xlevels() which has a fixest branch (sourced
# from fit$call$data via fit$call_env), so factor predictors are seen.
.fixest_reference_rows <- function(fit) {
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


# Family-info resolver. Three cases:
#   * feols (OLS): fit$family is NULL -> gaussian / identity.
#   * feglm / fepois: fit$family is a glm-family *list* carrying
#     $family ("binomial", "poisson", "Gamma", ...) and $link.
#   * femlm / fenegbin: fit$family is a character string with a fixed
#     link, named here as glm names it, so the glm title and
#     exponentiate rules apply: "poisson" (log), "logit" (the binomial
#     logit), "gaussian" (identity), "negbin" (theta in fit$theta; log,
#     MASS::glm.nb()'s convention in as_regression_frame.negbin()).
.fixest_family_info <- function(fit, is_glm) {
  if (!is_glm) {
    return(list(family = "gaussian", link = "identity"))
  }
  if (is.list(fit$family)) {
    return(list(family = fit$family$family, link = fit$family$link))
  }
  switch(
    fit$family[[1L]],
    poisson = list(family = "poisson", link = "log"),
    logit = list(family = "binomial", link = "logit"),
    gaussian = list(family = "gaussian", link = "identity"),
    list(family = "negbin", link = "log")
  )
}


# Grouping factors whose INTERCEPT is genuinely absorbed. fixef_sizes /
# fixef_vars include slope-only factors too (probed fixest 0.14.2:
# y ~ x | Origin[[Year]] + Product lists Origin although no Origin
# intercept is absorbed), so a Yes/No disclosure keyed on them would
# lie. fixef_terms disambiguates: NULL means no varying slopes (every
# fixef_vars entry is an intercept); otherwise its BARE entries are the
# absorbed intercepts and the `var[[slope]]` entries are slopes.
.fixest_intercept_fixefs <- function(fit) {
  fv <- fit$fixef_vars
  if (is.null(fv) || length(fv) == 0L) {
    return(character(0))
  }
  ft <- fit$fixef_terms
  if (is.null(ft)) {
    return(fv)
  }
  intersect(fv, ft[!grepl("[[", ft, fixed = TRUE)])
}


# The variables with a slope in each group of a fixed effect, `| id[x]`, which
# the fit writes `id[[x]]`.
.fixest_slope_vars <- function(fit) {
  slopes <- grep("[[", fit$fixef_terms, fixed = TRUE, value = TRUE)
  slopes <- sub("^.*?\\[\\[(.*)\\]\\]$", "\\1", slopes, perl = TRUE)
  unlist(lapply(slopes, function(x) all.vars(str2lang(x))))
}


# Build the info list for a fixest fit.
.fixest_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  is_glm
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  fam <- .fixest_family_info(fit, is_glm = is_glm)

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  fit_stats <- .fixest_fit_stats(fit, is_glm = is_glm)

  # vcov label comes from attr(summary$coeftable, "vcov_type"):
  # "IID" / "Clustered (Month)" / "Newey-West" / "Conley" / etc.
  vt <- attr(summary(fit)$coeftable, "vcov_type") %||% "IID"
  default_label <- .fixest_vcov_label(
    vt,
    classical = .fixest_classical_key(fit, is_glm)
  )

  fixef_sizes <- fit$fixef_sizes %||% integer(0)
  n_groups <- if (length(fixef_sizes) > 0L) {
    setNames(as.integer(fixef_sizes), names(fixef_sizes))
  } else {
    NULL
  }

  exp_ok <- is_glm && !identical(fam$link, "identity")

  supports <- list(
    ame = .fixest_ame_ok(fit, is_glm),
    partial_effect_size = FALSE,
    classical_r2 = !is_glm && !.fixest_is_iv_second_stage(fit),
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
    title_prefix = .fixest_title_prefix(
      fam,
      is_glm,
      has_fe = .fixest_has_fe(fit),
      is_iv = .fixest_is_iv_second_stage(fit)
    ),
    exp_applied = FALSE,
    exp_header = NA_character_,
    fixef_sizes = fixef_sizes,
    # Factors with a genuinely absorbed intercept (slope-only factors
    # excluded) -- drives the "Fixed effects" Yes/No disclosure block.
    fixef_intercept = .fixest_intercept_fixefs(fit),
    vcov_type = vt,
    data_not_found = .fixest_factors_unread(fit),
    # fenegbin dispersion: theta is stored as a length-1 (named ".theta")
    # numeric on the fit; NA for non-negbin families. Mirrors the
    # extras$theta surfaced by as_regression_frame.negbin() (MASS path).
    theta = if (identical(fam$family, "negbin")) {
      as.numeric(fit$theta %||% NA_real_)
    } else {
      NA_real_
    }
  )

  list(
    class = "fixest",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = n_groups,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = vcov_kind,
    vcov_label = vcov_label %||% default_label,
    ci_level = as.numeric(ci_level),
    ci_method = ci_method,
    supports = supports,
    extras = extras
  )
}


# Fit-stats for fixest. OLS gets classical R^2 + within R^2 (the FE-
# partialled variant) via fitstat(); a GLM-like fit gets the R^2 of the
# same glm() (.fixest_pr2()): McFadden's for a binomial, Poisson or
# negative binomial fit, the deviance R^2 for a continuous family. A
# negative binomial also gets its theta and alpha = 1/theta, the rows of
# MASS::glm.nb().
.fixest_fit_stats <- function(fit, is_glm) {
  r2 <- if (!is_glm) {
    tryCatch(
      fixest::fitstat(
        fit,
        type = c("r2", "ar2", "wr2"),
        verbose = FALSE,
        simplify = FALSE
      ),
      error = function(e) NULL
    )
  } else {
    NULL
  }
  if (!is_glm && .fixest_is_iv_second_stage(fit)) {
    # The R-squared of ivreg and iv_robust: 1 - RSS/TSS on the
    # structural residuals y - Xb (fit$ssr, weighted), where fitstat()
    # uses the second-stage residuals; adjusted as fixest adjusts it,
    # which is summary.ivreg()'s (n - 1) / (n - k) without fixed
    # effects. The within R-squared has no structural version: NA.
    n <- stats::nobs(fit)
    k0 <- length(fit$fixef_vars) > 0L ||
      "(Intercept)" %in% names(fit$coefficients)
    rr <- fit$ssr / fit$ssr_null
    r2 <- list(
      r2 = 1 - rr,
      ar2 = 1 - rr * (n - k0) / (n - fit$nparams),
      wr2 = NA_real_
    )
  }
  continuous <- is_glm && identical(.glm_r2_kind(fit), "continuous")
  pr2 <- if (is_glm && !continuous) .fixest_pr2(fit) else NA_real_
  sigma_val <- tryCatch(stats::sigma(fit), error = function(e) NA_real_)
  # femlm / fenegbin store the family as a string, feglm / fepois as a
  # glm family object, feols not at all.
  fam_name <- if (is.list(fit$family)) fit$family$family else fit$family
  if (is_glm) {
    sigma_val <- .fixest_glm_sigma(fit, fam_name, sigma_val)
  }
  theta <- if (identical(fam_name, "negbin")) {
    as.numeric(fit$theta %||% NA_real_)
  } else {
    NA_real_
  }
  ll <- .fixest_twin_loglik(fit)
  list(
    r_squared = as.numeric(r2$r2 %||% NA_real_),
    adj_r_squared = as.numeric(r2$ar2 %||% NA_real_),
    pseudo_r2_mcfadden = pr2,
    r2_deviance = if (continuous) .fixest_r2_deviance(fit) else NA_real_,
    pseudo_r2 = if (!is_glm && !is.null(r2$wr2)) {
      list(within_r2 = as.numeric(r2$wr2))
    } else if (is_glm && is.finite(pr2)) {
      list(mcfadden = pr2)
    } else {
      NULL
    },
    aic = -2 * ll + 2 * attr(ll, "df"),
    bic = -2 * ll + log(stats::nobs(fit)) * attr(ll, "df"),
    log_lik = as.numeric(ll),
    deviance = tryCatch(
      suppressWarnings(stats::deviance(fit)),
      error = function(e) NA_real_
    ),
    sigma = sigma_val,
    theta = theta,
    alpha = 1 / theta,
    nobs = as.integer(stats::nobs(fit))
  )
}

# McFadden's R-squared of a GLM-like fixest fit, 1 - ll / ll0. Without
# weights and without an offset it is fixest's own "pr2". With either,
# the null log-likelihood of fixest 0.14.2 is not that of the model with
# the constant alone (measured 2026-12-19 on MASS::birthwt, against the
# same glm): it leaves the offset out (a Poisson model with an exposure:
# -0.08 for 0.03), it does not weight the log-factorial term of a Poisson
# fit (-0.09 for 0.03), and it takes the weights of a binomial fit as
# they are where the log-likelihood rounds them (0.18 for 0.03 when the
# weights are not integers). A Poisson, binomial or negative binomial fit
# then takes the null model of the glm path (compute_pseudo_r2_glm()):
# the constant alone, on the response, the weights and the offset of the
# fit, with the Bernoulli log-likelihood of a binomial fit on its weights.
# These need the fitted values, which a lean fit does not keep: it has no
# value, fixest's own being the wrong one. A quasi family has no value in
# fixest either.
.fixest_pr2 <- function(fit) {
  fam <- fit$family
  kind <- if (is.list(fam)) fam$family else fam
  weighted <- !is.null(fit$call[["weights"]]) || !is.null(fit[["weights"]])
  has_offset <- !is.null(fit$call[["offset"]]) || !is.null(fit[["offset"]])
  if (
    !(weighted || has_offset) ||
      !isTRUE(kind %in% c("poisson", "binomial", "logit", "negbin"))
  ) {
    return(tryCatch(
      as.numeric(fixest::fitstat(fit, "pr2", simplify = TRUE)),
      error = function(e) NA_real_
    ))
  }
  parts <- .fixest_response_parts(fit)
  if (is.null(parts)) {
    return(NA_real_)
  }
  mu <- parts$mu
  y <- parts$y
  w <- parts$w
  if (identical(kind, "negbin")) {
    ll0 <- .fixest_negbin_null_loglik(y, parts$off, fit$theta)
    return(1 - as.numeric(stats::logLik(fit)) / ll0)
  }
  glm_fam <- if (is.list(fam)) {
    fam
  } else if (identical(kind, "poisson")) {
    stats::poisson()
  } else {
    stats::binomial()
  }
  mu0 <- .fixest_null_fitted(parts, glm_fam)
  ll <- if (identical(glm_fam$family, "poisson")) {
    function(m) sum(w * (y * log(m) - m - lgamma(y + 1)))
  } else {
    function(m) .bernoulli_loglik(y, w, m)
  }
  1 - ll(mu) / ll(mu0)
}

# The family of a fixest GLM under the name of the glm() family: femlm()
# and fenegbin() store a word of their own. NULL for feols().
.fixest_family_name <- function(fit) {
  fam <- if (is.list(fit$family)) fit$family$family else fit$family
  if (is.null(fam)) {
    return(NULL)
  }
  switch(fam, logit = "binomial", negbin = "Negative Binomial()", fam)
}

# The deviance R-squared of a fixest GLM of a continuous family (Gaussian,
# Gamma, inverse Gaussian), 1 - D / D0: the value of the same glm().
# McFadden's, which fixest gives for these families too, is built on the
# log-likelihood of a density and changes with the unit of y (Cameron &
# Windmeijer 1997, p. 333).
.fixest_r2_deviance <- function(fit) {
  parts <- .fixest_response_parts(fit)
  if (is.null(parts)) {
    return(NA_real_)
  }
  # femlm() stores its Gaussian family as a string.
  fam <- if (is.list(fit$family)) fit$family else stats::gaussian()
  dev <- function(m) sum(fam$dev.resids(parts$y, m, parts$w))
  .r2_deviance(dev(parts$mu), dev(.fixest_null_fitted(parts, fam)))
}

# The response, the fitted values, the weights and the offset of a fixest
# fit, one per row. NULL when the fit does not keep them (`lean = TRUE`).
.fixest_response_parts <- function(fit) {
  weighted <- !is.null(fit$call[["weights"]]) || !is.null(fit[["weights"]])
  has_offset <- !is.null(fit$call[["offset"]]) || !is.null(fit[["offset"]])
  mu <- fit$fitted.values
  w <- if (weighted) fit[["weights"]] else 1
  off <- if (has_offset) fit[["offset"]] else 0
  if (is.null(mu) || is.null(w) || is.null(off)) {
    return(NULL)
  }
  n <- length(mu)
  list(
    y = mu + stats::residuals(fit, type = "response"),
    mu = mu,
    w = rep_len(w, n),
    off = rep_len(off, n)
  )
}

# The fitted values of the constant alone: the weighted mean without an
# offset, whatever the link.
.fixest_null_fitted <- function(parts, family) {
  n <- length(parts$y)
  if (all(parts$off == 0)) {
    return(rep_len(sum(parts$w * parts$y) / sum(parts$w), n))
  }
  suppressWarnings(stats::glm.fit(
    matrix(1, n, 1L),
    parts$y,
    weights = parts$w,
    offset = parts$off,
    family = family
  ))$fitted.values
}

# The null model of a negative binomial fit with an offset: the constant
# and the offset, theta re-estimated, as for a MASS::glm.nb() fit
# (.negbin_null_loglik()). fixest takes no weights for this model.
.fixest_negbin_null_loglik <- function(y, off, theta) {
  if (!spicy_pkg_available("MASS")) {
    return(NA_real_) # nocov: MASS ships with every R installation
  }
  tryCatch(
    {
      d <- data.frame(y = y, off = off)
      null <- suppressWarnings(MASS::glm.nb(
        y ~ 1 + offset(off),
        data = d,
        init.theta = theta
      ))
      as.numeric(stats::logLik(null))
    },
    # nocov start -- the fit of a constant on the counts of a model that
    # converged.
    error = function(e) NA_real_
    # nocov end
  )
}


# TRUE when the fit has an average marginal effect: feols (but an IV fit
# without exogenous regressor, .fixest_iv_without_exogenous()), or a GLM
# (feglm, fepois, femlm, fenegbin) without fixed effects. marginaleffects
# refuses a GLM with fixed effects, whatever its family, the gaussian
# included: it "cannot take into account the uncertainty in fixed-effects
# parameters", which fixest does not estimate (checked with
# marginaleffects 1.0.0 on fepois, feglm, femlm and fenegbin). Declaring
# it lets table_regression() refuse the request with a reason instead of
# a column of dashes. A `lean = TRUE` fit with fixed effects is refused
# too: marginaleffects cannot predict from it (marginaleffects 1.0.0).
.fixest_ame_ok <- function(fit, is_glm) {
  (length(fit$fixef_vars) == 0L || (!is_glm && !isTRUE(fit$lean))) &&
    !.fixest_iv_without_exogenous(fit)
}

# TRUE for the second stage of an IV fit with no exogenous regressor
# (`y ~ 1 | x ~ z`, with or without fixed effects). fixest's predict()
# then leaves the endogenous regressors out of a prediction on new data,
# so marginaleffects finds a slope of 0 for each; with an exogenous
# regressor it predicts from the second-stage coefficients of both
# (checked with fixest 0.14.2).
.fixest_iv_without_exogenous <- function(fit) {
  .fixest_is_iv_second_stage(fit) &&
    length(all.vars(stats::formula(fit, type = "linear")[[3L]])) == 0L
}

# TRUE for the frame of a `lean = TRUE` feols fit with fixed effects,
# so the AME refusal can name the remedy. A GLM with fixed effects is
# refused whatever `lean`, so `lean = FALSE` is no remedy for it.
.fixest_lean_fe <- function(frame) {
  fit <- attr(frame, "fit")
  inherits(fit, "fixest") &&
    isTRUE(fit$lean) &&
    length(fit$fixef_vars) > 0L &&
    !(is.character(fit$family) || is.list(fit$family))
}


# The AME rows of a fixest fit, set on its B rows. The shared builder
# reads the data, where a logical or a factor is a level row ("long",
# "TRUE"), while a B row may keep the coefficient's name ("longTRUE":
# a factor beside i(), whose formula has no xlevels): each AME row takes
# the parent, label and level position of the B row of its term, so a
# coefficient never prints twice. The second stage of an IV fit names
# an endogenous regressor "fit_<x>" where the AME names <x>. fixest
# drops a collinear coefficient (.fixest_left_out()) where lm keeps an
# NA, so the AME marginaleffects computes for it (a 0) is dropped too.
.fixest_align_ame_rows <- function(coefs, fit) {
  # marginaleffects can report the response of an IV fit whose
  # endogenous regressor is transformed (`log(x)`) as a regressor, with
  # a slope of 0: it is not one.
  coefs <- coefs[
    !(coefs$estimate_type == "ame" &
      coefs$term %in% all.vars(fit[["fml"]][[2L]])),
    ,
    drop = FALSE
  ]
  is_ame <- coefs$estimate_type == "ame"
  is_b <- coefs$estimate_type == "B"
  endo_fit <- as.character(fit[["iv_endo_names_fit"]])[
    match(coefs$term, fit[["iv_endo_names"]])
  ]
  hit <- is_ame & endo_fit %in% coefs$term[is_b]
  coefs$term[hit] <- endo_fit[hit]
  # i() names a coefficient "<x>::<level>": the AME row of that level,
  # contrasted with the same reference (.fixest_ame_newdata()), goes on
  # it. An AME row of an i() variable left without a coefficient row
  # (a second reference level, or the slope of a numeric variable that
  # i() enters as categories) has no reference the reader can see: it
  # is dropped, with a warning.
  key <- paste0(coefs$parent_var, "::", coefs$label)
  hit <- is_ame & !coefs$term %in% coefs$term[is_b] & key %in% coefs$term
  coefs$term[hit] <- key[hit]
  # marginaleffects names a transformed variable by the variable
  # (`rincome` for `log(rincome)`, `Month` with a level for
  # `factor(Month)6`): its AME goes on the one coefficient that
  # transforms that variable alone, as lm() places it.
  b_terms <- coefs$term[is_b]
  b_one <- b_terms[!grepl(":", gsub("`[^`]*`", "", b_terms), fixed = TRUE)]
  for (i in which(is_ame & !coefs$term %in% b_terms)) {
    v <- coefs$parent_var[i]
    lvl <- if (isTRUE(coefs$label[i] != v)) coefs$label[i] else ""
    pre <- b_one[endsWith(b_one, lvl)]
    pre <- substr(pre, 1L, nchar(pre) - nchar(lvl))
    one <- vapply(
      pre,
      function(p) {
        grepl(paste0("(", .reg_tick_names(v), ")"), p, fixed = TRUE) &&
          identical(
            tryCatch(all.vars(str2lang(p)), error = function(e) NULL),
            v
          )
      },
      logical(1)
    )
    if (sum(one) == 1L) {
      coefs$term[i] <- paste0(pre[one], lvl)
    }
  }
  collin <- .fixest_left_out(fit)
  # Every factor of a coefficient "<x>::<a>:<z>::<b>" is an i() variable.
  i_names <- function(x) {
    unique(unlist(regmatches(x, gregexpr("[^:]+(?=::)", x, perl = TRUE))))
  }
  i_vars <- i_names(b_terms)
  # A coefficient that fixest drops for collinearity, an i() one too
  # (named "<x>::<level>"), takes its AME with it.
  collin_vars <- setdiff(i_names(collin), i_vars)
  dropped <- is_ame &
    ((coefs$term %in% collin) |
      (key %in% collin) |
      (coefs$parent_var %in% collin_vars))
  # A variable with a slope in each group of a fixed effect has no AME: these
  # slopes are absorbed, and its standard error would leave their uncertainty
  # out. It is named when a term of the model reads it too.
  slopes <- .fixest_slope_vars(fit)
  absorbed <- is_ame &
    vapply(coefs$parent_var, function(v) any(.ame_row_vars(v) %in% slopes), NA)
  terms <- c(b_terms, coefs$parent_var[is_b])
  read <- intersect(slopes, unlist(lapply(terms, .ame_row_vars)))
  if (any(absorbed) && length(read) > 0L) {
    spicy_warn(
      c(
        sprintf(
          paste0(
            "No AME for %s%s: the model absorbs a slope in each group of a ",
            "fixed effect, and the standard error of an AME would leave out ",
            "the uncertainty of these slopes."
          ),
          .fmt_and(paste0("`", read, "`")),
          .ame_where()
        ),
        "i" = "The AME cells are left empty."
      ),
      class = "spicy_undefined_stat"
    )
  }
  dropped <- dropped | absorbed
  orphan <- is_ame &
    !dropped &
    coefs$parent_var %in% i_vars &
    !coefs$term %in% b_terms
  # A level absent from the estimation sample (an unused factor level,
  # which marginaleffects still contrasts) is dropped without a word, as is
  # the reference, which has no AME.
  d <- if (any(orphan)) .fixest_model_data(fit)
  absent <- orphan &
    coefs$label != coefs$parent_var &
    coefs$parent_var %in% names(d)
  for (i in which(absent)) {
    absent[i] <- !coefs$label[i] %in% as.character(d[[coefs$parent_var[i]]])
  }
  warn <- orphan & !absent & !(coefs$is_ref %in% TRUE)
  if (any(warn)) {
    what <- ifelse(
      coefs$label == coefs$parent_var,
      paste0("`", coefs$parent_var, "`"),
      paste0("`", coefs$parent_var, "` (level ", coefs$label, ")")
    )
    # A variable that i() enters only in an interaction (`i(g, x)`,
    # `i(f1, i.f2)`) has no row of its own, whatever its level.
    main <- i_names(b_terms[!grepl("::[^:]+:", b_terms)])
    inter <- warn & !coefs$parent_var %in% main
    # A numeric variable i() makes categories of: marginaleffects takes it
    # as a number, and the slope it returns has no row.
    num <- warn & !inter & coefs$parent_var %in% names(d)
    for (i in which(num)) {
      num[i] <- is.numeric(d[[coefs$parent_var[i]]])
    }
    spicy_warn(
      c(
        paste0(
          "No AME shown",
          .ame_where(),
          " for ",
          paste(unique(what[warn]), collapse = ", "),
          ": no coefficient of the table matches it."
        ),
        "i" = if (any(inter)) {
          paste0(
            "`i()` enters ",
            paste0("`", unique(coefs$parent_var[inter]), "`", collapse = ", "),
            " only in an interaction, which has no row for its AME. ",
            "Enter a variable as a factor outside `i()` to see its AME."
          )
        },
        "i" = if (any(warn & !inter & !num)) {
          paste0(
            "`i()` enters it as categories: its AME is shown on the rows ",
            "of its coefficients, against their reference, and nowhere ",
            "else."
          )
        },
        "i" = if (any(num)) {
          paste0(
            "`i()` makes categories of ",
            paste0("`", unique(coefs$parent_var[num]), "`", collapse = ", "),
            ", a numeric variable, which the AME takes as a number. ",
            "Make it a factor in the data to see the AME of each category."
          )
        }
      ),
      class = "spicy_undefined_stat"
    )
  }
  m <- match(coefs$term, b_terms)
  hit <- is_ame & !is.na(m)
  for (col in c("parent_var", "label", "factor_level_pos")) {
    coefs[[col]][hit] <- coefs[[col]][is_b][m[hit]]
  }
  coefs[!dropped & !orphan, , drop = FALSE]
}


# The data on which marginaleffects computes the AME of a fit whose i()
# factors take a reference other than their first level (`i(x, ref =
# "H")`). marginaleffects contrasts a factor with its first level, the
# coefficients with the level i() leaves out: making that level the
# first one in the estimation sample gives the AME the reference of the
# coefficients, and leaves every prediction unchanged (i() codes the
# levels by value). NULL when no factor needs it, or when the sample
# cannot be read. A level that fixest drops for collinearity has a
# coefficient, if a dropped one: it is not the reference.
.fixest_ame_newdata <- function(fit) {
  b <- grep(
    "^[^:]+::[^:]+$",
    c(names(stats::coef(fit)), as.character(fit[["collin.var"]])),
    value = TRUE
  )
  d <- if (length(b) > 0L) .fixest_model_data(fit)
  if (!is.data.frame(d) || nrow(d) != stats::nobs(fit)) {
    return(NULL)
  }
  changed <- FALSE
  for (v in intersect(unique(sub("::.*$", "", b)), names(d))) {
    if (!is.factor(d[[v]]) && !is.character(d[[v]])) {
      next
    }
    lv <- .spicy_cat_levels(d[[v]])
    lv <- lv[lv %in% d[[v]]]
    held <- sub("^.*::", "", b[startsWith(b, paste0(v, "::"))])
    ref <- lv[!.level_names(lv) %in% held]
    if (length(ref) == 1L && !ref %in% lv[1L]) {
      d[[v]] <- factor(d[[v]], levels = union(ref, lv), exclude = NULL)
      changed <- TRUE
    }
  }
  if (changed) d
}


# TRUE for the second stage of an IV fit, the model an IV feols reports.
# Its first stage (`summary(fit, stage = 1)`, iv_stage 1) is the OLS of
# the endogenous regressor on the instruments.
.fixest_is_iv_second_stage <- function(fit) {
  isTRUE(fit$is_iv) && !isTRUE(fit$iv_stage == 1)
}

# The endogenous regressors of a second stage, as the model writes them.
.fixest_endogenous <- function(fit) {
  if (inherits(fit, "fixest") && .fixest_is_iv_second_stage(fit)) {
    attr(stats::terms(fit$iv_endo_fml), "term.labels")
  }
}

# TRUE when one of the two fits instruments a regressor of the other.
.fixest_instrumented_apart <- function(a, b) {
  any(.fixest_endogenous(a) %in% names(stats::coef(b))) ||
    any(.fixest_endogenous(b) %in% names(stats::coef(a)))
}

# TRUE for an instrumental-variable fit of any class.
.is_iv_fit <- function(fit) {
  inherits(fit, c("ivreg", "iv_robust")) ||
    (inherits(fit, "plm") && .plm_is_iv(fit)) ||
    (inherits(fit, "fixest") && .fixest_is_iv_second_stage(fit))
}

# TRUE for a fixest fit with fixed effects.
.fixest_has_fe <- function(fit) {
  length(fit$fixef_vars) > 0L
}

# The columns of its design that a fixest fit left out as collinear. An
# instrument that is a regressor of the model too, `z` in
# `y ~ z | x ~ v * z`, is among those fixest names, and has a coefficient.
.fixest_left_out <- function(fit) {
  setdiff(as.character(fit[["collin.var"]]), names(fit$coefficients))
}


# The data of a fixest fit: its estimation sample, or the original data
# when the fit no longer records which rows it used (`lean = TRUE`,
# where fixest_data()'s estimation sample errors). `sample = "original"`
# reads the original data directly, for a caller that needs only the
# column types: subsetting a large panel to its sample copies it. NULL
# when the data cannot be found, or are no longer those of the fit
# (.fixest_data_changed()): their factors may have other levels.
.fixest_model_data <- function(fit, sample = c("estimation", "original")) {
  d <- .fixest_call_data(fit)
  if (is.null(d) || .fixest_data_changed(fit)) {
    return(NULL)
  }
  if (identical(match.arg(sample), "estimation")) {
    used <- tryCatch(
      fixest::fixest_data(fit, sample = "estimation"),
      error = function(e) NULL
    )
    if (is.data.frame(used)) {
      d <- used
    }
  }
  d
}

# The data found under the name in the call of a fixest fit, NULL for none.
# fixest looks the data of a lean fit up from its own namespace, where `d`,
# `l` and `f` are functions: the call's data is then evaluated here.
.fixest_call_data <- function(fit) {
  d <- tryCatch(
    fixest::fixest_data(fit, sample = "original"),
    error = function(e) NULL
  )
  if (!is.data.frame(d)) {
    d <- tryCatch(
      eval(fit$call$data, envir = fit$call_env %||% globalenv()),
      error = function(e) NULL
    )
  }
  if (is.data.frame(d)) d
}

# Whether the data of a fixest fit are no longer those it was fitted on:
# another number of rows, or a stage of the fit that they do not give back
# (.fixest_stage_changed()). The second stage of an IV fit is fitted on other
# values than the data, its first stages on theirs. FALSE without data.
.fixest_data_changed <- function(fit) {
  if (!is.null(fit$spicy_data_changed)) {
    return(fit$spicy_data_changed)
  }
  fit <- .fixest_with_env(fit)
  data <- .fixest_call_data(fit)
  if (is.null(data)) {
    return(FALSE)
  }
  n <- as.integer(fit$nobs_origin)
  if (length(n) == 1L && nrow(data) != n) {
    return(TRUE)
  }
  stages <- if (.fixest_is_iv_second_stage(fit)) {
    lapply(fit$iv_first_stage, utils::modifyList, fit[c("call", "call_env")])
  } else {
    list(fit)
  }
  any(vapply(stages, .fixest_stage_changed, NA, data))
}

# A fixest fit with what every reader of its data asks: whether they changed
# (`spicy_data_changed`), and the option `contrasts` it was made under
# (`spicy_contrasts`). fixest keeps no trace of the option, nor of the levels
# of a factor, and codes the data by the option in force each time it reads
# them: the fit is the first of these readings that gives it back, under each
# option on the levels of the fit, then on the factors as they stand (nothing
# says that a factor was ordered when its option names its levels). That of
# `contr.SAS` is the default on other levels. A `lean = TRUE` fit with fixed
# effects is compared on the names of its coefficients. When they are numbers,
# those of `contr.sum`, of `contr.helmert` or of levels, they do not tell the
# option: the data must give them as they stand, under the one in force.
.fixest_on_data <- function(fit) {
  fit$spicy_data_changed <- NULL
  usual <- getOption("contrasts")
  codings <- union(
    usual[[1L]],
    c("contr.treatment", "contr.sum", "contr.helmert")
  )
  under <- function(coding) {
    fit$spicy_contrasts <- replace(usual, 1L, coding)
    fit
  }
  gives_back <- function(fit) {
    !.under_fit_contrasts(fit, .fixest_data_changed(fit))
  }
  by_name <- isTRUE(fit$lean) && .fixest_has_fe(fit)
  if (by_name && gives_back(under("contr.sum"))) {
    codings <- Filter(function(x) gives_back(under(x)), usual[[1L]])
  }
  for (made in lapply(codings, under)) {
    for (on_levels in c(.fit_on_own_levels, identity)) {
      read <- .under_fit_contrasts(made, on_levels(made))
      if (gives_back(read)) {
        read$spicy_data_changed <- FALSE
        return(read)
      }
    }
  }
  fit$spicy_contrasts <- usual
  fit$spicy_data_changed <- TRUE
  fit
}

# `expr` under the option `contrasts` a fixest fit was made under.
.under_fit_contrasts <- function(fit, expr) {
  if (inherits(fit, "fixest") && !is.null(fit$spicy_contrasts)) {
    old <- options(contrasts = fit$spicy_contrasts)
    on.exit(options(old), add = TRUE)
  }
  expr
}

# Do the data give back the coefficients of a fit, or of a first stage, and its
# fitted values? A fit made with `lean = TRUE` keeps its sum of squared
# residuals alone, which also tells of the response, the endogenous regressor
# of a first stage. With fixed effects, which such a fit does not keep, the
# names of the coefficients are all that can be compared. A design that fixest
# cannot build again because of its i() says nothing of the data.
.fixest_stage_changed <- function(fit, data) {
  mu <- .fixest_predictions(fit)
  if (is.null(mu)) {
    return(length(stats::coef(fit)) > 0L && !.fixest_i_lost(fit))
  }
  if (!isTRUE(fit$lean) && !isTRUE(fit$is_iv)) {
    return(!.ame_same_values(mu, fit$fitted.values))
  }
  if (isTRUE(fit$lean) && .fixest_has_fe(fit)) {
    return(FALSE)
  }
  ssr <- tryCatch(
    {
      y <- as.numeric(stats::model.matrix(fit, type = "lhs"))
      sum((.fixest_weights(fit, data) %||% 1) * (y - mu)^2)
    },
    error = function(e) NULL
  )
  !is.null(ssr) && !isTRUE(all.equal(ssr, fit[["ssr"]], tolerance = 1e-6))
}

# The design fixest makes of the data of a fit, NULL when it stops. It takes
# the contrasts set on the factors, which predict() drops from the data it is
# given (fixest 0.14.2). The one of a second stage has the observed regressors,
# as predict() has.
.fixest_design <- function(fit) {
  first <- isTRUE(fit$is_iv) && !.fixest_is_iv_second_stage(fit)
  tryCatch(
    suppressWarnings(stats::model.matrix(
      fit,
      type = if (first) "iv.rhs1" else "rhs",
      collin.rm = FALSE
    )),
    error = function(e) NULL
  )
}

# Whether fixest cannot build this design for want of i(): beside a factor, it
# looks for i() from the global environment (0.14.2), where it is only when
# fixest is attached.
.fixest_i_lost <- function(fit) {
  called <- unlist(lapply(fit$fml_all, function(f) {
    setdiff(all.names(f), all.vars(f))
  }))
  if (!"i" %in% called || exists("i", globalenv(), mode = "function")) {
    return(FALSE)
  }
  is.null(.fixest_design(fit))
}

# The predictions of a fixest fit on its design, one per row it used. The
# parameters of the non-linear part of feNmlm() are coefficients out of the
# design, and those shown for sunab() are averages of its columns. A
# `lean = TRUE` fit leaves out its fixed effects, which it does not keep. NULL
# when the data no longer give the rows or the coefficients of the fit.
.fixest_predictions <- function(fit) {
  X <- .fixest_design(fit)
  b <- stats::coef(fit, agg = FALSE)
  if (.fixest_is_iv_second_stage(fit)) {
    names(b) <- sub("^fit_", "", names(b))
  }
  apart <- 0
  if (!is.null(fit$NL.fml)) {
    data <- .fixest_call_data(fit)
    apart <- tryCatch(
      eval(fit$NL.fml[[2L]], c(data, as.list(b))),
      error = function(e) NULL
    )
    apart <- Reduce(`[`, fit$obs_selection, apart)
    b <- b[!names(b) %in% setdiff(all.vars(fit$NL.fml), names(data))]
  }
  kept <- setdiff(colnames(X), .fixest_left_out(fit))
  read <- !is.null(X) && !is.null(apart)
  if (!read || !setequal(kept, names(b)) || nrow(X) != fit$nobs) {
    return(NULL)
  }
  eta <- drop(X[, names(b), drop = FALSE] %*% b) +
    apart +
    (fit$sumFE %||% 0) +
    (fit$offset %||% 0)
  # A family of feglm(), or the name of one of femlm().
  as.matrix(unname(
    if (is.list(fit$family)) {
      fit$family$linkinv(eta)
    } else {
      switch(
        fit$family %||% "gaussian",
        gaussian = eta,
        logit = stats::plogis(eta),
        exp(eta)
      )
    }
  ))
}

# The weights of a fixest fit, one per row it used. A `lean = TRUE` fit does
# not keep them. NULL without weights.
.fixest_weights <- function(fit, data = .fixest_call_data(fit)) {
  w <- fit$weights
  if (is.null(w) && isTRUE(fit$lean)) {
    w <- Reduce(`[`, fit$obs_selection, .fixest_call_weights(fit, data))
  }
  w
}

# The `weights` of the call of a fixest fit, a formula or a vector: one per row
# of its data, NULL for none.
.fixest_call_weights <- function(fit, data) {
  w <- eval(fit$call$weights, .fit_env(fit))
  if (inherits(w, "formula")) {
    w <- eval(w[[2L]], data, .fit_env(fit))
  }
  if (!is.null(w)) rep_len(w, fit$nobs_origin)
}

# The rows a fixest fit left out for a missing value, or an infinite one,
# `log(0)`. fixest leaves out those of weight 0 as well, and records them all
# together: the data tell them apart. A row of weight 0 where a term of the
# model is missing counts, as in the na.action() of lm(). NA when nothing tells:
# observations left out with a fixed effect, the other samples of a `split`,
# data or weights that are gone or have changed.
.fixest_rows_missing <- function(fit) {
  sel <- fit$obs_selection
  sampled <- any(c("split", "fsplit") %in% names(fit$call)) &&
    length(sel) > sum(names(sel) %in% c("subset", "obsRemoved"))
  if (!is.null(fit$fixef_removed) || sampled) {
    return(NA_real_)
  }
  rows <- seq_len(fit$nobs_origin)
  used <- Reduce(`[`, sel, rows)
  asked <- if (is.null(sel$subset)) rows else rows[sel$subset]
  gone <- asked[!asked %in% used]
  if (length(gone) == 0L || is.null(fit$call$weights)) {
    return(length(gone))
  }
  data <- .fixest_model_data(fit, "original")
  if (is.null(data)) {
    return(NA_real_)
  }
  tryCatch(
    {
      w <- .fixest_call_weights(fit, data)
      if (!is.null(fit$weights) && !.ame_same_values(w[used], fit$weights)) {
        return(NA_real_)
      }
      none <- gone[w[gone] %in% 0]
      if (length(none) == 0L) {
        return(length(gone))
      }
      terms <- stats::model.matrix(
        fit,
        type = c(
          "lhs",
          "rhs",
          if (.fixest_has_fe(fit)) "fixef",
          if (isTRUE(fit$is_iv)) "iv.inst"
        ),
        sample = "original",
        collin.rm = FALSE
      )
      length(gone) - sum(stats::complete.cases(terms[none, , drop = FALSE]))
    },
    error = function(e) NA_real_
  )
}


# Are the data of a fixest fit gone while it has coefficients that are not
# whole terms, those of a factor? Only the data tell its reference level.
.fixest_factors_unread <- function(fit) {
  terms <- c("(Intercept)", labels(stats::terms(fit)))
  cf <- setdiff(names(stats::coef(fit)), terms)
  # An i() term names its levels, a basis has none.
  !all(grepl("::|\\b(poly|ns|bs)\\(", cf)) &&
    is.null(.fixest_model_data(fit, "original"))
}


# The feglm families whose dispersion is estimated, and counted.
.FIXEST_DISP_FAMS <- c("gaussian", "Gamma", "inverse.gaussian")

# The quasi-likelihood families: a dispersion, no likelihood.
.FIXEST_QUASI_FAMS <- c("quasipoisson", "quasibinomial", "quasi")

# The log-likelihood of a fixest fit and, as its "df", the parameters it
# counts, as the lm() or glm() twin of the model counts them; the fixed
# effects stay counted as fixest counts them (`fit$nparams`). fixest's
# own AIC() leaves out the residual variance of a feols, and the
# log-likelihood of a feglm whose dispersion is estimated (Gaussian,
# Gamma, inverse Gaussian) is not the one glm() reports: both are
# computed here as logLik.lm() and logLik.glm() compute them. A Gaussian
# femlm is the ML fit of the same model and counts its variance too. An
# IV feols has none: two-stage least squares maximizes no likelihood, and
# fixest's is that of the structural residuals. The Poisson and binomial
# fits keep fixest's; a fenegbin counts its theta, as MASS::glm.nb()
# does. A lean fit whose weights are gone, or a lean
# Gamma or inverse-Gaussian feglm, has no log-likelihood; a lean
# Gaussian one is computed from its deviance.
.fixest_twin_loglik <- function(fit) {
  fam_name <- if (is.list(fit$family)) fit$family$family else fit$family
  k <- fit$nparams
  out <- function(ll, df) structure(as.numeric(ll), df = df)
  weighted <- !is.null(fit$call[["weights"]])
  w <- fit$weights %||% if (!weighted) 1
  is_ols <- identical(fit$method_type, "feols")
  if (is_ols) {
    if (is.null(w) || .fixest_is_iv_second_stage(fit)) {
      return(out(NA_real_, k + 1))
    }
    n <- stats::nobs(fit)
    w <- rep_len(w, n)
    ll <- 0.5 *
      (sum(log(w)) - n * (log(2 * pi) + 1 - log(n) + log(fit$ssr)))
    return(out(ll, k + 1))
  }
  if (is.list(fit$family) && isTRUE(fam_name %in% .FIXEST_DISP_FAMS)) {
    if (is.null(w)) {
      return(out(NA_real_, k + 1))
    }
    if (identical(fam_name, "gaussian")) {
      # glm()'s Gaussian log-likelihood needs n, the deviance and the
      # weights only, which a lean fit keeps.
      n <- stats::nobs(fit)
      w <- rep_len(w, n)
      dev <- fit$deviance
      ll <- 0.5 * (sum(log(w)) - n * (log(2 * pi * dev / n) + 1))
      return(out(ll, k + 1))
    }
    mu <- fit$fitted.values
    if (is.null(mu)) {
      return(out(NA_real_, k + 1))
    }
    y <- mu + stats::residuals(fit, type = "response")
    aic <- fit$family$aic(
      y,
      rep(1, length(y)),
      mu,
      rep_len(w, length(y)),
      stats::deviance(fit)
    )
    return(out(1 - aic / 2, k + 1))
  }
  ll <- tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
    NA_real_
  })
  # A Gaussian femlm counts its variance, a fenegbin its theta, as
  # glm() and MASS::glm.nb() count them.
  out(ll, k + isTRUE(fam_name %in% c("gaussian", "negbin")))
}


# The sigma row of a maximum-likelihood fixest fit, by the glm rule: the
# square root of the dispersion, 1 when the family fixes it. feglm /
# fepois store glm's own dispersion in fit$dispersion (1 for poisson and
# binomial, the Pearson estimate otherwise); femlm stores none, so its
# poisson and logit take the fixed 1 and its gaussian the sigma() of the
# fit, the same square root. Blank for the negative binomial, whose
# dispersion is the theta row. fixest's own sigma() is the square root of
# the deviance over the residual degrees of freedom: the glm sigma for
# the gaussian family only, so the other families do not use it.
.fixest_glm_sigma <- function(fit, fam_name, sigma_fit) {
  if (identical(fam_name, "negbin")) {
    return(NA_real_)
  }
  disp <- fit$dispersion
  if (is.numeric(disp) && length(disp) == 1L && is.finite(disp)) {
    return(sqrt(as.numeric(disp)))
  }
  if (isTRUE(fam_name %in% c("poisson", "logit"))) {
    return(1)
  }
  if (identical(fam_name, "gaussian")) {
    return(as.numeric(sigma_fit))
  }
  NA_real_
}


# Title prefix: the glm title of the family and link -- so a probit
# feglm is not titled logistic, and no title carries R's family code
# ("Quasipoisson") -- plus "(fixed effects)" when the fit has any. A fit
# without them is titled as lm and glm title the same model, and an IV
# feols as ivreg titles two-stage least squares, the qualifier inside
# its parentheses.
.fixest_title_prefix <- function(fam, is_glm, has_fe, is_iv = FALSE) {
  if (is_iv) {
    return(
      if (has_fe) {
        "IV regression (2SLS, fixed effects)"
      } else {
        "IV regression (2SLS)"
      }
    )
  }
  base <- if (!is_glm) {
    "Linear regression"
  } else if (identical(fam$family, "negbin")) {
    "Negative-binomial regression"
  } else {
    spicy_glm_title_prefix(fam$family, fam$link)
  }
  if (has_fe) paste0(base, " (fixed effects)") else base
}


# The key of the model-based default of a fixest fit, named as the other
# engines name the same estimator: least squares, instrumented or weighted,
# or the information matrix of a fepois / feglm / fenegbin fit.
.fixest_classical_key <- function(fit, is_glm) {
  if (is_glm) {
    return("note_vcov_classical_glm")
  }
  if (.fixest_is_iv_second_stage(fit)) {
    return("note_vcov_classical_2sls")
  }
  if (!is.null(fit$weights)) {
    return("note_vcov_classical_wls")
  }
  "note_vcov_classical_lm"
}

# vcov_label normalizer. fixest's "vcov_type" attribute already carries
# a near-renderer-ready label, in English: "IID" becomes the classical
# label of the other engines (`classical`, the key of the estimator), and
# the labels of fixest's built-in estimators go through the registry so
# that they follow the table language and the names the other engines
# use ("cluster-robust, clusters by id & period"). Their variables, lag
# and cutoff are kept as fixest gives them ("Newey-West (L=2)",
# "Conley (100km)"). Any other label -- a function passed as `vcov`,
# which fixest names by its call -- stays verbatim.
# A cluster on combined fixed effects (`~id^period`) is named by an
# internal fixest call, "combine_fixef_keep_names(id, period)": it is
# written back as the user wrote it, "id^period".
.fixest_vcov_label <- function(vt, classical = "note_vcov_classical_lm") {
  if (identical(vt, "IID")) {
    return(spicy_str(classical))
  }
  m <- gregexpr("combine_fixef_keep_names\\([^()]*\\)", vt)
  regmatches(vt, m) <- lapply(regmatches(vt, m), function(s) {
    gsub(", ", "^", substr(s, 26L, nchar(s) - 1L), fixed = TRUE)
  })
  if (identical(vt, "Heteroskedasticity-robust")) {
    return(spicy_str("note_vcov_fixest_hetero"))
  }
  if (identical(vt, "Custom")) {
    return(spicy_str("note_vcov_fixest_custom"))
  }
  part <- function(re) regmatches(vt, regexec(re, vt))[[1L]]
  p <- part("^Clustered \\((.+)\\)$")
  if (length(p)) {
    return(spicy_fmt("note_vcov_fixest_cluster", p[2L]))
  }
  p <- part("^(Newey-West|Driscoll-Kraay) \\(L=([0-9]+)\\)$")
  if (length(p)) {
    return(spicy_fmt("note_vcov_fixest_lag", p[2L], p[3L]))
  }
  p <- part("^Conley \\(([0-9.]+)(km|mi)\\)$")
  if (length(p)) {
    return(spicy_fmt("note_vcov_fixest_conley", p[2L], p[3L]))
  }
  vt
}
