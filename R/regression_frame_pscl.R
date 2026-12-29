# ---------------------------------------------------------------------------
# Phase 6c: as_regression_frame() methods for pscl fits.
#
# Two model classes:
#   * hurdle   -- two-part hurdle model: a zero-or-not binary part +
#                 a positive-count part (truncated Poisson / negbin /
#                 geometric).
#   * zeroinfl -- zero-inflated count model: a count part (Poisson /
#                 negbin / geometric) + a structural-zero inflation
#                 part (binary).
#
# Both classes carry TWO components: $count (the conditional count
# regression) and $zero (the binary / censored-count part). The frame's
# coefs table covers the COUNT component; the zero component ships as a
# fully-inferenced component block (info$extras$component_blocks) that the
# orchestrator promotes to a labeled subordinate block of table rows --
# "Zero-inflation" (zeroinfl: models P(structural zero)) or "Zero hurdle,
# Pr(y > 0)" (hurdle: models P(y > 0); verified numerically equal to
# glm(I(y > 0) ~ ...) for the binomial/logit case). See
# dev/component_blocks_spec.md.
#
# Per-class quirks vs glm:
#   * stats::coef(fit) returns a flat vector with "count_" / "zero_"
#     prefixes. We use coef(fit, model = "count") to get the
#     unprefixed count-component coefficients.
#   * summary(fit)$coefficients is a LIST with $count / $zero
#     matrices (Estimate / Std. Error / z value / Pr(>|z|)).
#   * stats::nobs(fit) is NOT defined; fit$n carries the sample size.
#   * fit$dist is a list $count + $zero for hurdle (e.g. "poisson" /
#     "binomial"); for zeroinfl it's a scalar (count dist) plus
#     fit$link (the zero-inflation link).
#   * The vcov subset to the count component has names equal to
#     coef(fit, model = "count").
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `hurdle` fits (pscl::hurdle()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.hurdle <- function(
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
  .check_pscl_available()
  .pscl_refuse_no_frame(fit)
  .pscl_frame(
    fit,
    vcov,
    vcov_label,
    cluster,
    cluster_name,
    ci_level,
    ci_method,
    show_columns,
    model_id,
    is_hurdle = TRUE
  )
}


#' `as_regression_frame()` method for `zeroinfl` fits (pscl::zeroinfl()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.zeroinfl <- function(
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
  .check_pscl_available()
  .pscl_refuse_no_frame(fit)
  .zeroinfl_refuse_weighted_negbin(fit)
  .pscl_frame(
    fit,
    vcov,
    vcov_label,
    cluster,
    cluster_name,
    ci_level,
    ci_method,
    show_columns,
    model_id,
    is_hurdle = FALSE
  )
}


# Weights other than 1 (dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md).
# The gradient that zeroinfl() hands to optim() for a negative binomial
# count part sums the term of theta over every row without the weights
# (gradNegBin(), pscl 1.5.9), where the log-likelihood weights it: BFGS
# stops where that gradient is null, which is not the maximum of the
# weighted likelihood. Measured on pscl::bioChemists with integer weights
# 1 to 3, against the same rows repeated: coefficients 4.3 % apart,
# standard errors 2.2 %, theta 2.708 against 2.663, log-likelihood
# -3137.107 against -3137.091; a glmmTMB nbinom2 fit with the same
# weights agrees with the repeated rows. A row of weight 0 counts the
# same way (estimates 1e-3 apart from the fit without these rows, from
# the same starting values, on MASS::birthwt with 12 such rows). The
# Poisson and geometric parts, and every hurdle fit, weight their
# gradient and are tabulated (1e-8 from the repeated rows).
.zeroinfl_refuse_weighted_negbin <- function(fit) {
  w <- fit$weights
  if (!identical(fit$dist, "negbin") || is.null(w) || all(w == 1)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A weighted negative binomial `zeroinfl` fit is not supported.",
      "x" = paste0(
        "The gradient of its theta sums every row without the weights: ",
        "the fit does not stop at the maximum of its weighted likelihood."
      ),
      "i" = paste0(
        "Fit the model with `glmmTMB()` (`ziformula`, `family = nbinom2`), ",
        "which weights its likelihood."
      )
    ),
    class = "spicy_unsupported"
  )
}


# A fit made with `model = FALSE` keeps no model frame. summary() of pscl
# computes the residuals, which predict() cannot form without that frame
# ("predicted probabilities cannot be computed with missing newdata", pscl
# 1.5.9), so every table stopped on those words, the classical variance
# included (0.14.1 and the base of 2026-12-18). The same model refitted
# with its frame is tabulated.
.pscl_refuse_no_frame <- function(fit) {
  if (is.data.frame(fit[["model"]])) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "This `%s` fit keeps no model frame (`model = FALSE`).",
        class(fit)[1L]
      ),
      "x" = paste0(
        "Its summary needs the residuals, which cannot be computed ",
        "without the frame."
      ),
      "i" = "Refit the model with `model = TRUE`, the default."
    ),
    class = "spicy_unsupported"
  )
}

# Shared body of the two pscl frame methods.
.pscl_frame <- function(
  fit,
  vcov,
  vcov_label,
  cluster,
  cluster_name,
  ci_level,
  ci_method,
  show_columns,
  model_id,
  is_hurdle
) {
  coefs <- .pscl_coefs(fit, ci_level = ci_level)
  # CR* -> sandwich::vcovCL cluster sandwich (Wald z); a no-op for the default.
  # estfun/bread cover BOTH components; the coefs (count) rows are re-inferred
  # here, the zero-component block rows inside .pscl_component_block().
  # pscl coef(fit) names are "count_"/"zero_"-prefixed while the coefs terms
  # are bare count names: pass a de-prefixed estimates vector so term matching
  # lands on the right positions of the full vcovCL matrix.
  cf_full <- stats::coef(fit)
  names(cf_full) <- sub("^count_", "", names(cf_full))
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    estimates = cf_full
  )
  # Combined-response AME (avg_slopes default): the marginal effect on E[Y]
  # through BOTH components; attaches to the main (count) rows.
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster
  )
  info <- .pscl_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id,
    is_hurdle = is_hurdle,
    vcov_type = vcov,
    cluster = cluster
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

.check_pscl_available <- function() {
  .spicy_require("pscl", "A pscl fit")
}


# Build the coefs tibble for a hurdle / zeroinfl fit. Reads the count
# component from coef(fit, model = "count"). Wald z-asymptotic.
.pscl_coefs <- function(fit, ci_level) {
  cf <- stats::coef(fit, model = "count")
  est <- unname(cf)
  nm <- names(cf)

  # vcov(fit) has "count_<term>" / "zero_<term>" names; subset to the
  # count block.
  V_full <- as.matrix(stats::vcov(fit))
  prefixed <- paste0("count_", nm)
  V <- V_full[prefixed, prefixed, drop = FALSE]
  se <- sqrt(diag(V))

  # summary(fit)$coefficients$count carries z + Pr(>|z|) directly.
  smc <- summary(fit)$coefficients$count
  if (!is.null(smc) && all(c("z value", "Pr(>|z|)") %in% colnames(smc))) {
    stat <- unname(smc[nm, "z value"])
    p_value <- unname(smc[nm, "Pr(>|z|)"])
  } else {
    stat <- est / se # nocov
    p_value <- 2 * stats::pnorm(-abs(stat)) # nocov
  }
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
    test_type = rep("z", length(nm)),
    stringsAsFactors = FALSE
  )

  ref_rows <- .pscl_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


# Reference-row synthesis. detect_factor_terms() uses the generic
# .spicy_get_xlevels() (which falls through to terms + model.frame
# for hurdle / zeroinfl).
.pscl_reference_rows <- function(fit) {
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


# Build the info list for a hurdle / zeroinfl fit.
.pscl_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id,
  is_hurdle,
  vcov_type = "model",
  cluster = NULL
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  # Family is determined by the count distribution.
  count_dist <- if (is_hurdle) {
    fit$dist$count %||% "poisson"
  } else {
    fit$dist %||% "poisson"
  }
  zero_dist <- if (is_hurdle) fit$dist$zero %||% "binomial" else "binomial"
  fam <- list(family = count_dist, link = "log")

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
    nobs = as.integer(fit$n %||% NA_integer_)
  )
  # A negative-binomial count part: its NB2 theta and alpha = 1/theta,
  # the rows of glmmTMB's nbinom2 (truncated_nbinom2 for a hurdle) with a
  # ziformula, which fits the same model.
  if (.pscl_count_is_negbin(fit)) {
    theta <- .pscl_count_theta(fit)
    fit_stats$theta <- theta
    fit_stats$alpha <- 1 / theta
  }

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE, # IRR (count component is log link)
    standardise_refit = FALSE
  )

  # The zero component ships as a fully-inferenced component block that the
  # orchestrator promotes to a labeled subordinate rows block (see
  # dev/component_blocks_spec.md).
  #
  # zero_link: only meaningful when the zero part is a binomial GLM. A hurdle
  # with a count-type zero.dist (poisson / negbin / geometric right-censored)
  # has NO link concept on fit$link (it is NULL) -- its zero part lives on the
  # log scale and must never be labeled "logit".
  zero_link <- if (identical(zero_dist, "binomial")) {
    fit$link %||% "logit"
  } else {
    NA_character_
  }
  component_blocks <- list(
    .pscl_component_block(
      fit,
      is_hurdle,
      zero_dist,
      zero_link,
      ci_level,
      vcov_type = vcov_type,
      cluster = cluster
    )
  )
  component_blocks <- Filter(Negate(is.null), component_blocks)

  title_prefix <- .pscl_title_prefix(count_dist, is_hurdle)

  # pscl stores case weights on fit$weights (all-1 when unset).
  wts <- fit$weights
  has_weights <- !is.null(wts) && length(wts) > 0L && any(wts != 1)

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = if (has_weights) sum(wts) else NA_real_,
    title_prefix = title_prefix,
    exp_applied = FALSE,
    exp_header = NA_character_,
    has_zi = TRUE,
    component_blocks = component_blocks,
    zero_dist = zero_dist,
    zero_link = zero_link
  )

  list(
    class = if (is_hurdle) "hurdle" else "zeroinfl",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(fit$n %||% NA_integer_),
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


# TRUE when the count part of a pscl fit is negative binomial: its theta
# is the NB2 dispersion of the counts (V = mu + mu^2/theta). The zero
# part of a hurdle can be negbin too, with a theta of its own, which
# belongs to the zero hurdle and is not the count dispersion.
.pscl_count_is_negbin <- function(fit) {
  dist <- if (inherits(fit, "hurdle")) fit$dist$count else fit$dist
  identical(dist, "negbin")
}

# The theta of the negative-binomial count part: a number for zeroinfl,
# the "count" element for a hurdle (whose fit$theta also holds a
# "zero" element when the zero hurdle is negbin).
.pscl_count_theta <- function(fit) {
  theta <- if (inherits(fit, "hurdle")) fit$theta[["count"]] else fit$theta
  as.numeric(theta)
}


# The title of a hurdle or zero-inflated model, named by its count
# distribution: "Poisson hurdle regression", "Zero-inflated Poisson
# regression".
.pscl_title_prefix <- function(count_dist, is_hurdle) {
  dist <- .pscl_dist_title(count_dist)
  if (is_hurdle) {
    return(paste0(dist, " hurdle regression"))
  }
  paste0("Zero-inflated ", lowercase_first(dist), " regression")
}


# Title-case distribution label for the count component.
.pscl_dist_title <- function(dist) {
  switch(
    dist,
    poisson = "Poisson",
    geometric = "Geometric",
    negbin = "Negative-binomial",
    paste0(toupper(substr(dist, 1L, 1L)), substring(dist, 2L))
  )
}


# Build the zero-component block for a hurdle / zeroinfl fit: a standardized
# `component block` (label / link / exp_ok / gloss / coefs) the orchestrator
# promotes to a labeled subordinate rows block. Full Wald inference straight
# from summary(fit)$coefficients$zero -- no refit. Under a CR* request the SEs
# come from the zero_* rows of the same whole-model sandwich::vcovCL matrix
# (estfun covers both components), so the whole table shares one estimator.
#
# The labels are per-SEMANTICS (dev/component_blocks_spec.md D1): zeroinfl
# models P(structural zero) -> "Zero-inflation"; hurdle models P(y > 0) ->
# "Zero hurdle, Pr(y > 0)" (verified numerically == glm(I(y > 0) ~ .) for
# binomial/logit). glmmTMB's hurdle models the opposite event, Pr(y = 0),
# in a block of its own.
.pscl_component_block <- function(
  fit,
  is_hurdle,
  zero_dist,
  zero_link,
  ci_level,
  vcov_type = "model",
  cluster = NULL
) {
  smz <- summary(fit)$coefficients$zero
  if (is.null(smz) || nrow(smz) == 0L) {
    return(NULL) # nocov
  }

  nm <- rownames(smz)
  est <- unname(smz[, "Estimate"])
  se <- unname(smz[, "Std. Error"])
  # Robust: re-infer from the zero_* block of the whole-model cluster sandwich.
  if (!.is_model_vcov(vcov_type)) {
    vc_full <- compute_model_vcov(fit, type = vcov_type, cluster = cluster)
    pref <- paste0("zero_", nm)
    if (all(pref %in% rownames(vc_full))) {
      se <- sqrt(diag(as.matrix(vc_full))[pref])
    }
  }
  stat <- est / se
  p <- 2 * stats::pnorm(-abs(stat))
  z <- stats::qnorm(0.5 + ci_level / 2)

  # Factor metadata for the ZERO component: its terms live on
  # fit$terms$zero; fit$levels carries the xlevels union of both components.
  xlev <- .reg_component_xlev(
    fit$levels,
    nm,
    stats::delete.response(fit$terms$zero),
    attr(fit$terms$full, "dataClasses")
  )
  label_chr <- if (is_hurdle) .REG_BLOCK_HURDLE else .REG_BLOCK_ZI
  # Terms are the coefficient names of the zero part, without pscl's
  # "zero_" prefix: .append_component_rows() keys them by block, so a
  # glmmTMB zero-inflation part with the same term shares the row.
  rows <- .reg_component_table(
    nm,
    xlev,
    fit$contrasts$zero,
    fit$model,
    estimate = est,
    std_error = se,
    statistic = stat,
    p_value = p,
    ci_lower = est - z * se,
    ci_upper = est + z * se
  )

  # "Log-odds" names the logit link only: under any other zero link
  # (probit, cloglog, cauchit, log) the gloss names the link instead.
  is_logit <- identical(zero_link, "logit")
  gloss <- if (is_hurdle) {
    if (!identical(zero_dist, "binomial")) {
      spicy_fmt(
        "note_component_gloss_hurdle_censored",
        spicy_str("label_block_zero_hurdle"),
        .pscl_zero_dist_word(zero_dist)
      )
    } else if (is_logit) {
      spicy_fmt(
        "note_component_gloss_hurdle_binomial",
        spicy_str("label_block_zero_hurdle")
      )
    } else {
      spicy_fmt(
        "note_component_gloss_hurdle_binomial_link",
        spicy_str("label_block_zero_hurdle"),
        zero_link
      )
    }
  } else if (is_logit) {
    spicy_fmt(
      "note_component_gloss_zero_inflation",
      spicy_str("label_block_zero_inflation")
    )
  } else {
    spicy_fmt(
      "note_component_gloss_zero_inflation_link",
      spicy_str("label_block_zero_inflation"),
      zero_link
    )
  }

  list(
    label = label_chr,
    link = zero_link,
    exp_ok = identical(zero_link, "logit"),
    gloss = gloss,
    coefs = rows
  )
}


# The distribution of a count-type hurdle zero part in words, in the table
# language, never pscl's code ("negbin"). A code pscl adds later prints as
# it is.
.pscl_zero_dist_word <- function(dist) {
  switch(
    dist,
    poisson = spicy_str("note_component_dist_poisson"),
    negbin = spicy_str("note_component_dist_negbin"),
    geometric = spicy_str("note_component_dist_geometric"),
    dist
  )
}


# The levels of the factors of a component, among those of the fit
# (`xlev`): the variables of its formula `form`, `factor(g)` as `g`, and
# those its `classes` give as logical, which no fit keeps levels of. Named
# as its coefficients `nm` name them: a non-syntactic variable takes its
# backticks, a term such as `factor(g)` stays as it is.
.reg_component_xlev <- function(xlev, nm, form, classes) {
  vars <- vapply(
    as.list(attr(stats::terms(form), "variables"))[-1L],
    deparse1,
    character(1)
  )
  xlev <- xlev[names(xlev) %in% vars]
  lgl <- vars[classes[vars] %in% "logical"]
  xlev[lgl] <- rep(list(c("FALSE", "TRUE")), length(lgl))
  ticked <- .reg_tick_names(names(xlev))
  hit <- vapply(ticked, function(v) any(startsWith(nm, v)), logical(1))
  names(xlev)[hit] <- ticked[hit]
  xlev
}


# The rows of a component, one per coefficient `nm` with its values `...`,
# and one per reference level of its factors (`xlev`), whose contrasts are
# in `specs`, independent of the main part. A level reads "g: b", a contrast
# "g: .L", and a column of a term that has several, in the model frame `mf`,
# "poly(x, 2): 1", with an ASCII colon in every
# language: the label is also the row's level, which inline() and tidy()
# address, and an identifier never follows the table language.
.reg_component_table <- function(nm, xlev, specs, mf, ...) {
  label <- nm
  pos <- rep(NA_integer_, length(nm))
  codings <- .spicy_factor_codings(xlev, specs, nm)
  contrasts <- names(Filter(function(cd) is.na(cd$reference), codings))
  for (i in seq_along(nm)) {
    meta <- match_coef_to_factor(nm[i], xlev, codings)
    if (!is.null(meta)) {
      label[i] <- paste0(meta$factor_term, ": ", meta$factor_level)
      pos[i] <- as.integer(meta$factor_level_pos %||% NA_integer_)
    }
  }
  for (tl in names(Filter(function(x) NCOL(x) > 1L, as.list(mf)))) {
    suffix <- .spicy_column_suffixes(mf[[tl]])
    j <- match(nm, paste0(tl, suffix))
    if (sum(!is.na(j)) > 1L) {
      label[!is.na(j)] <- paste0(tl, ": ", suffix[j[!is.na(j)]])
      pos[!is.na(j)] <- j[!is.na(j)]
    }
  }
  rows <- data.frame(
    term = nm,
    label = label,
    factor_level_pos = pos,
    is_ref = rep(FALSE, length(nm)),
    ...,
    stringsAsFactors = FALSE
  )
  for (v in setdiff(names(xlev), contrasts)) {
    lvls <- xlev[[v]]
    ref <- which(!paste0(v, lvls) %in% nm)
    if (any(paste0(v, codings[[v]]$suffix) %in% nm)) {
      ref <- match(codings[[v]]$reference, lvls)
    }
    # No level is a coefficient under another coding (`poly()`, `C()`).
    if (length(ref) == 0L || length(ref) == length(lvls)) {
      next
    }
    row <- rows[1L, ]
    row[names(list(...))] <- NA_real_
    row$term <- paste0(v, lvls[ref[1L]])
    row$label <- paste0(v, ": ", lvls[ref[1L]])
    row$factor_level_pos <- ref[1L]
    row$is_ref <- TRUE
    rows <- rbind(rows, row)
  }
  .order_component_rows(rows)
}


# Display order for a component block's rows: intercept first, then each
# factor's rows contiguous with the reference level in its natural `levels()`
# position, then remaining numeric terms. The appender re-keys
# factor_level_pos to this sequence and the align layer preserves it
# (block groups sort by position only).
.order_component_rows <- function(rows) {
  ft_of <- function(lbl) {
    hit <- regmatches(lbl, regexpr("^.+?(?=: )", lbl, perl = TRUE))
    if (length(hit)) hit else NA_character_
  }
  fts <- vapply(rows$label, ft_of, character(1), USE.NAMES = FALSE)
  fct_order <- unique(fts[!is.na(fts)])
  key1 <- ifelse(
    rows$label == "(Intercept)",
    0L,
    ifelse(is.na(fts), length(fct_order) + 1L, match(fts, fct_order))
  )
  key2 <- ifelse(is.na(rows$factor_level_pos), 0L, rows$factor_level_pos)
  rows[order(key1, key2), , drop = FALSE]
}
