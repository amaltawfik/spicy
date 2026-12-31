# ---------------------------------------------------------------------------
# Phase 6h: as_regression_frame() methods for mlogit + betareg.
#
# Two model classes:
#   * mlogit::mlogit -- discrete-choice multinomial logit. Different
#     dispatch family than nnet::multinom (Phase 5b): mlogit uses
#     alternative-specific intercepts and alternative-invariant
#     predictors via `<term>:<alt>` naming. Coef extraction is direct
#     (summary(fit)$CoefTable carries Estimate / SE / z / Pr(>|z|));
#     .mlogit_name_coefs() names the coefficients from the formula, and
#     .mlogit_coefs() groups the rows into the two-segment layout
#     ("All alternatives", then one section per alternative). The nested,
#     heteroscedastic, mixed and probit models of the same function
#     (.mlogit_kind()) have parameters besides, which .mlogit_aux_rows()
#     sets apart.
#   * betareg::betareg -- beta regression for response in (0, 1).
#     Two components: mean (the regression coefs) + precision (φ).
#     Mirroring the pscl / glmmTMB convention, the frame's coefs
#     table covers the MEAN component; the precision parameter is
#     stashed in info$extras$precision_phi.
# ---------------------------------------------------------------------------

# ============================================================================
# mlogit::mlogit
# ============================================================================

#' `as_regression_frame()` method for `mlogit` fits (mlogit::mlogit()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.mlogit <- function(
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
  .check_mlogit_available()
  .refuse_mlogit_zero_weights(fit)
  named <- .mlogit_name_coefs(fit)
  fit <- named$fit

  # HC* is NUMERICALLY WRONG for mlogit via sandwich::vcovHC (see
  # .robust_vcov_support): the meat is scaled by nobs() long-format rows
  # while estfun() has one row per choice situation, deflating SEs by
  # ~sqrt(J), and HC1-HC5 silently equal HC0 (no hatvalues method). The
  # orchestrator gate already refuses HC*; guard here too so a direct
  # frame call cannot produce silently wrong numbers.
  if (startsWith(vcov %||% "model", "HC")) {
    spicy_abort(
      c(
        sprintf("`vcov = \"%s\"` is not available for `mlogit` models.", vcov),
        "i" = paste0(
          "`sandwich::vcovHC()` mis-scales the sandwich for ",
          "mlogit's per-choice-situation scores. Use a ",
          "cluster-robust `vcov = \"CR0\"` or `\"CR1\"` with one ",
          "cluster value per choice situation, or the model-based default."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }

  coefs <- .mlogit_coefs(fit, named$alt, ci_level = ci_level)
  # CR* -> sandwich::vcovCL cluster sandwich, sized off the per-choice-
  # situation estfun rows (matches sandwich::sandwich()). Wald z throughout
  # (mlogit is ML-estimated); a no-op for the default. The AME take the
  # same matrix.
  vc <- if (!.is_model_vcov(vcov)) {
    compute_model_vcov(fit, type = vcov, cluster = cluster)
  }
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z",
    vc = vc
  )
  kind <- .mlogit_kind(fit)
  aux <- .mlogit_aux_rows(coefs, fit)
  coefs <- coefs[!coefs$term %in% .mlogit_aux_terms(fit), , drop = FALSE]
  info <- .mlogit_info(
    fit,
    kind,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    model_id = model_id
  )
  # Reference (base) alternative: the one alternative of the choice
  # set that carries no alternative-specific coefficients (Stata's
  # "base alternative"). NA when it cannot be identified (e.g. a
  # generic-only model has no alternative-specific rows at all) --
  # the footer note is then omitted rather than guessed.
  alts_present <- unique(coefs$outcome_level[!is.na(coefs$outcome_level)])
  ref_alt <- setdiff(names(fit$freq), alts_present)
  info$extras$reference_alternative <-
    if (length(ref_alt) == 1L) ref_alt else NA_character_
  info$extras$choice_alternatives <- as.character(names(fit$freq))
  # Appended by table_regression() after exponentiate and p_adjust, as the
  # error terms of a selection model.
  info$extras$error_terms <- aux
  info$extras$mlogit_aux <- .mlogit_aux_facts(fit)
  # The average marginal effects (R/regression_ame_mlogit.R).
  coefs <- .mlogit_attach_ame(
    coefs,
    fit,
    vc %||% stats::vcov(fit),
    ci_level,
    show_columns
  )
  info$extras$ame_numeric <- attr(coefs, "ame_numeric")
  info$extras$ame_own <- attr(coefs, "ame_own")
  if (!.is_model_vcov(vcov)) {
    info$vcov_label <- .robust_vcov_label(
      vcov,
      cluster_name %||% NA_character_
    )
  }

  new_regression_frame(coefs, info, fit)
}


.check_mlogit_available <- function() {
  .spicy_require("mlogit", "An mlogit fit")
}

# A cluster column read in the data of an mlogit fit (resolve_cluster()),
# put on its scores: one value per choice situation, in the order of the
# situations of the fit. The data are long, one row per situation and
# alternative, so the column gave one value per row (4728 for 1182
# situations of mlogit::Fishing) and the call was refused on its length.
# The rows are matched by their index (choice situation, alternative),
# the variables of the model checked on them as for the other classes
# (.cluster_rows_mismatch()), and the column must be constant within each
# situation. Returned unchanged when the data hold no index (data given
# in the wide shape to mlogit(), one row per situation already).
.mlogit_cluster_per_situation <- function(vec, df, fit, what, call) {
  idx_fit <- fit$model[["idx"]]
  if (!is.data.frame(idx_fit) || length(vec) != nrow(df)) {
    return(vec) # nocov (an mlogit frame always carries its index)
  }
  # Columns one by one: `[` on the long data keeps their index column.
  cols_of <- function(d, cols, rows = NULL) {
    stats::setNames(
      lapply(cols, function(v) if (is.null(rows)) d[[v]] else d[[v]][rows]),
      cols
    )
  }
  idx_df <- df[["idx"]]
  if (!is.data.frame(idx_df)) {
    .mlogit_check_wide_rows(df, fit, what, call)
    return(vec)
  }
  pos <- match(.mlogit_row_key(idx_fit), .mlogit_row_key(idx_df))
  changed <- if (anyNA(pos)) {
    "idx"
  } else {
    cols <- setdiff(
      intersect(names(fit$model), names(df)),
      c("idx", "probabilities", "linpred")
    )
    .cluster_rows_mismatch(cols_of(fit$model, cols), cols_of(df, cols, pos))
  }
  .abort_cluster_rows_changed(list(changed = changed), what, call)
  vec <- vec[pos]
  chid <- idx_fit[[1L]]
  first <- !duplicated(chid)
  per <- vec[first]
  shown <- as.character(vec)
  ref <- as.character(per)[match(chid, chid[first])]
  vary <- is.na(shown) != is.na(ref) |
    (!is.na(shown) & !is.na(ref) & shown != ref)
  if (any(vary)) {
    n_vary <- length(unique(chid[vary]))
    spicy_abort(
      c(
        sprintf(
          "%s varies within %d choice situation(s) of the `mlogit` fit.",
          what,
          n_vary
        ),
        "x" = paste0(
          "The cluster-robust variance of an mlogit fit sums its scores ",
          "by choice situation: each situation belongs to one cluster."
        ),
        "i" = paste0(
          "Cluster by a variable that is constant within each choice ",
          "situation (the decision maker, the household), or give ",
          "`cluster` as a vector with one value per choice situation."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (is.factor(per)) droplevels(per) else per
}

# The rows of the long data of an mlogit fit, by their index `ix`: a choice
# situation, the first column, and an alternative, the first column of the
# second dimension (`ids`). The index of a panel holds the individual between
# the two.
.mlogit_alt_column <- function(ix) {
  c(which(attr(ix, "ids") == 2L), 2L)[1L]
}
.mlogit_row_key <- function(ix) {
  paste(ix[[1L]], ix[[.mlogit_alt_column(ix)]], sep = "\r")
}

# The long data of an mlogit fit, the columns of their index (the choice
# situation, the individual of a panel, the alternative) readable by name
# beside the others: `cluster = ~id` names the individual of a panel,
# which dfidx keeps in the index and not among the columns. Data without
# an index (the wide shape) are returned as they are.
.mlogit_with_index <- function(d) {
  ix <- d[["idx"]]
  if (!is.data.frame(ix)) {
    return(d)
  }
  cols <- setdiff(names(d), "idx")
  out <- lapply(stats::setNames(cols, cols), function(v) d[[v]])
  for (v in setdiff(names(ix), cols)) {
    out[[v]] <- ix[[v]]
  }
  out$idx <- ix
  structure(out, class = "data.frame", row.names = .set_row_names(nrow(ix)))
}

# Data given to mlogit() in the wide shape: one row per choice situation,
# in the order of the situations of the fit, and the column is taken as
# it is. The rows are checked by the response, the alternative chosen in
# each situation, against the choices the fit kept.
.mlogit_check_wide_rows <- function(df, fit, what, call) {
  resp <- tryCatch(
    deparse1(stats::formula(fit)[[2L]]),
    error = function(e) NA_character_
  )
  y <- fit$model[[resp]]
  idx_fit <- fit$model[["idx"]]
  chid <- idx_fit[[1L]]
  if (
    is.na(resp) ||
      !is.logical(y) ||
      is.null(df[[resp]]) ||
      nrow(df) != length(unique(chid))
  ) {
    # Situations dropped by the fit: the length check refuses the column.
    return(invisible(NULL))
  }
  chosen <- as.character(idx_fit[[2L]])[y]
  chosen <- chosen[order(match(chid[y], unique(chid)))]
  if (!identical(chosen, as.character(df[[resp]]))) {
    .abort_cluster_rows_changed(list(changed = resp), what, call)
  }
  invisible(NULL)
}

# An mlogit fit with choice situations of weight 0 is refused. mlogit()
# (2.0-0) divides the weights by their mean over every choice situation,
# those of weight 0 included (R/mlogit.R, line 412), so the log-likelihood
# is that of the fit without them times N / (N - n0); and the Hessian of
# lnl.slogit() is not weighted (R/lnl.mlogit.R, lines 26-27), so these
# situations count fully in the variance of the estimates. The estimates
# are those of the fit without them; n, the log-likelihood, AIC, BIC and
# the standard errors are not, and no known factor gives them back
# (dev/decisions/2026-12-17-lignes-poids-nuls-r2-mlogit.md). A choice
# situation weighs the smallest weight of its rows, as in mlogit().
.refuse_mlogit_zero_weights <- function(fit, call = rlang::caller_env()) {
  w <- tryCatch(fit$model[["(weights)"]], error = function(e) NULL)
  if (is.null(w) || !any(w == 0, na.rm = TRUE)) {
    return(invisible(NULL))
  }
  # The first column of the index of the model frame is the choice
  # situation.
  chid <- fit$model[["idx"]][[1L]]
  n0 <- sum(tapply(w, chid, min, na.rm = TRUE) == 0)
  spicy_abort(
    c(
      "An `mlogit` fit with zero weights is not supported.",
      "x" = sprintf(
        paste0(
          "%d choice situation(s) have a weight of 0, and n, the ",
          "log-likelihood, the AIC, the BIC and the standard errors of the ",
          "fit count them."
        ),
        n0
      ),
      "i" = paste0(
        "Drop the choice situations of weight 0 from the data and refit: ",
        "the estimates are the same."
      )
    ),
    class = "spicy_unsupported",
    call = call
  )
}


# The note of a weighted mlogit fit (decision of 2026-12-18, point 8;
# dev/decisions/2026-12-18-mblogit-mlogit-pondere.md). mlogit() (2.0-0)
# divides the weights by their mean (R/mlogit.R, line 412), so weights that
# count cases do not count them; and its Hessian is not weighted
# (R/lnl.mlogit.R, lines 26-27), so when the weights vary the standard
# errors are not those of the weighted log-likelihood (1 % apart on
# mlogit::Fishing, weights 1 to 3). The first sentence for any weight other
# than 1, the second when the weights vary. NULL otherwise.
.mlogit_weights_note <- function(fit) {
  w <- .fit_prior_weights(fit)
  if (is.null(w) || all(w == 1, na.rm = TRUE)) {
    return(NULL)
  }
  c(
    spicy_str("note_choice_weights_rescaled"),
    if (length(unique(w)) > 1L) spicy_str("note_choice_weights_unweighted_info")
  )
}


# Name the coefficients of an mlogit fit after the columns of its design.
#
# mlogit's own names (2.0-0, model.matrix.dfidx_mlogit()) keep two pieces
# of each column name. An interaction of two variables of the chooser,
# `| x * z`, is named "x:boat" like the main effect of `x`, and
# `price:inc:catch` is named "price:inc". The names are rebuilt here from
# the formula ("x:z:boat"), and put on every part of the fit read by name
# (stats::vcov(), summary(), the scores of the cluster-robust variance).
#
# Returns the renamed fit and `alt`, named by coefficient: the alternative
# a coefficient belongs to, NA for one shared by every alternative. The
# parameters that follow the covariates (the "iv:" of a nest, the "chol."
# and "sd." of a random coefficient) keep their name, and are no coefficient
# of an alternative (.mlogit_aux_rows()).
.mlogit_name_coefs <- function(fit, call = rlang::caller_env()) {
  native <- names(fit$coefficients)
  is_cov <- seq_along(native) <= fit$npar[["covariates"]]
  # The frame of a fit whose contrasts changed since gives other columns:
  # mlogit's names are kept, and read by the alternative they end with.
  cols <- tryCatch(.mlogit_design_columns(fit), error = function(e) NULL)
  if (!identical(cols$native, native[is_cov])) {
    cols <- .mlogit_parse_names(native[is_cov], names(fit$freq))
  }
  alt <- c(cols$alt, rep(NA_character_, sum(!is_cov)))
  names(alt) <- c(cols$name, native[!is_cov])
  if (anyDuplicated(names(alt)) > 0L) {
    spicy_abort(
      c(
        "Several coefficients of this `mlogit` fit have the same name.",
        "x" = paste0(
          "mlogit names an interaction after one of its variables, and the ",
          "terms could not be told apart from the formula."
        ),
        "i" = paste0(
          "Set `options(contrasts = )` as it was when the model was fitted, ",
          "or compute the product as a column of the data and refit."
        )
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  names(fit$coefficients) <- names(alt)
  if (!is.null(fit$hessian)) {
    dimnames(fit$hessian) <- list(names(alt), names(alt))
  }
  colnames(fit$gradient) <- names(alt)
  list(fit = fit, alt = alt)
}


# The columns of the design of an mlogit fit, in the order of its
# coefficients: the name mlogit gives them, the full name, and the
# alternative (NA for a column shared by all). The formula is assembled and
# the columns of the reference dropped as in model.matrix.dfidx_mlogit().
# `d`: the columns of the model frame; `X`: the design on them.
.mlogit_design_columns <- function(fit, d = .mlogit_with_index(fit$model)) {
  ix <- fit$model[["idx"]]
  alt <- names(ix)[.mlogit_alt_column(ix)]
  lev <- levels(ix[[alt]])
  dummy <- paste0(alt, lev)
  # The columns are read as they are, "log(price)" included.
  attr(d, "terms") <- fit$terms

  parts <- lapply(
    seq_len(min(length(fit$formula)[2L], 3L)),
    function(k) stats::terms(stats::formula(fit$formula, lhs = 0, rhs = k))
  )
  labs <- lapply(parts, attr, "term.labels")
  by_alt <- unlist(labs[-1L])
  full <- stats::reformulate(
    c(alt, labs[[1L]], if (length(by_alt)) paste0(by_alt, ":", alt)),
    intercept = FALSE
  )
  X <- stats::model.matrix(full, d)
  raw <- colnames(X)
  intercept <- attr(parts[[min(length(parts), 2L)]], "intercept") == 1L
  drop <- if (intercept) dummy[1L] else dummy
  if (length(parts) > 1L && length(labs[[2L]])) {
    own <- stats::model.matrix(stats::reformulate(labs[[2L]]), d)
    drop <- c(drop, paste0(dummy[1L], ":", colnames(own)[-1L]))
  }
  X <- X[, !raw %in% drop, drop = FALSE]
  raw <- colnames(X)
  raw[raw %in% dummy] <- paste0(raw[raw %in% dummy], ":(Intercept)")

  native <- vapply(
    strsplit(raw, ":", fixed = TRUE),
    function(x) {
      x <- x[seq_len(min(length(x), 2L))]
      paste(if (x[1L] %in% dummy) rev(x) else x, collapse = ":")
    },
    character(1)
  )
  name <- raw
  level <- rep(NA_character_, length(raw))
  for (i in seq_along(lev)) {
    native <- gsub(dummy[i], lev[i], native)
    on <- startsWith(raw, paste0(dummy[i], ":"))
    level[on] <- lev[i]
    name[on] <- paste0(substring(raw[on], nchar(dummy[i]) + 2L), ":", lev[i])
  }
  list(native = native, name = name, alt = level, X = X)
}


# The same read from mlogit's names alone: a name ending with ":" and an
# alternative is the coefficient of that alternative.
.mlogit_parse_names <- function(native, alternatives) {
  alt <- rep(NA_character_, length(native))
  for (a in alternatives) {
    alt[endsWith(native, paste0(":", a))] <- a
  }
  list(native = native, name = native, alt = alt)
}


# Build the coefs tibble for mlogit. Reads from summary(fit)$CoefTable
# which carries Estimate / Std. Error / z-value / Pr(>|z|). `fit` and `alt`
# come from .mlogit_name_coefs(), which gives each coefficient its own
# name: "(Intercept):boat" and "income:boat" belong to an alternative,
# "price" is shared by all.
.mlogit_coefs <- function(fit, alt, ci_level) {
  cf <- stats::coef(fit)
  est <- unname(cf)
  nm <- names(cf)
  V <- as.matrix(stats::vcov(fit))
  se <- sqrt(diag(V))[nm]

  sm <- summary(fit)$CoefTable
  if (!is.null(sm) && all(c("z-value", "Pr(>|z|)") %in% colnames(sm))) {
    stat <- unname(sm[nm, "z-value"])
    p_value <- unname(sm[nm, "Pr(>|z|)"])
  } else {
    stat <- est / se # nocov
    p_value <- 2 * stats::pnorm(-abs(stat)) # nocov
  }
  df <- rep(Inf, length(est))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  ci_lower <- est - z_crit * se
  ci_upper <- est + z_crit * se

  # Two-segment publication layout (Stata asclogit presentation,
  # user-validated 2026-07-04; dev/mlogit_two_segment_spec.md): a
  # row's GROUP is its alternative, not its predictor. The generic
  # (alternative-invariant) coefficients -- the model's centerpiece,
  # shared across alternatives -- form a leading "All alternatives"
  # section; each alternative then gets its own labeled section (ASC +
  # case-specific covariates) with bare row labels, so the reader scans
  # within an alternative. Terms keep the "<term>:<alt>" names, which
  # tidy() and keep / drop read.
  alt <- unname(alt[nm])
  parent_var <- ifelse(is.na(alt), .REG_SECTION_ALT_INVARIANT, alt)
  label <- ifelse(
    is.na(alt),
    nm,
    substring(nm, 1L, nchar(nm) - nchar(alt) - 1L)
  )

  out <- data.frame(
    term = nm,
    parent_var = parent_var,
    label = label,
    factor_level_pos = rep(NA_integer_, length(nm)),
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
    outcome_level = alt,
    stringsAsFactors = FALSE
  )
  # Segment order: generic block first, then one section per
  # alternative in the model's own alternative order; rows keep their
  # original relative order within each section (ASCs before
  # case-specific covariates, as mlogit emits them).
  alt_order <- unique(alt[!is.na(alt)])
  out <- out[
    order(!is.na(alt), match(alt, alt_order), seq_along(nm)),
    ,
    drop = FALSE
  ]
  rownames(out) <- NULL
  out
}


# The model mlogit() fitted, read in the fit: "multinomial", "nested",
# "paired" (`nests = "pcl"`: the nests are the pairs of alternatives),
# "heteroscedastic" (`heterosc = TRUE`, one scale per alternative), "scaled"
# (a fourth part of the formula, the scale of the errors by the variables of
# the chooser), "mixed" (`rpar`) or "probit".
.mlogit_kind <- function(fit) {
  if (!is.null(fit[["rpar"]])) {
    return("mixed")
  }
  if (is.list(fit[["nests"]])) {
    pairs <- utils::combn(names(fit$freq), 2L, paste, collapse = ".")
    return(if (setequal(names(fit$nests), pairs)) "paired" else "nested")
  }
  # One covariance matrix of the errors per alternative.
  if (is.list(fit[["omega"]])) {
    return("probit")
  }
  aux <- .mlogit_aux_terms(fit)
  if (length(aux) == 0L) {
    "multinomial"
  } else if (all(startsWith(aux, "sig."))) {
    "scaled"
  } else {
    "heteroscedastic"
  }
}

# The parameters of an mlogit fit that are no coefficient of its design, by
# name: the coefficients of the inclusive values ("iv"), the scales of the
# errors ("sp.", "sig."), the covariance of the errors of a probit
# ("boat.charter"), the spread and the covariance of random coefficients
# ("sd.", "chol."). mlogit() puts them after the covariates.
.mlogit_aux_terms <- function(fit) {
  names(fit$coefficients)[-seq_len(fit$npar[["covariates"]])]
}

# Their rows, taken from those of all the coefficients, `coefs`, with the
# standard errors the table shows. They have no test: 0 is no hypothesis for
# an inclusive value or a scale, whose neutral value is 1, and it is on the
# boundary for a standard deviation. NULL without any.
.mlogit_aux_rows <- function(coefs, fit) {
  rows <- coefs[coefs$term %in% .mlogit_aux_terms(fit), , drop = FALSE]
  if (nrow(rows) == 0L) {
    return(NULL)
  }
  random <- .mlogit_kind(fit) == "mixed" & !startsWith(rows$term, "sig.")
  rows$parent_var <- ifelse(random, .REG_BLOCK_RCOEF, .REG_BLOCK_ERROR)
  rows$label <- rows$term
  rows$term <- paste0(rows$parent_var, "::", rows$term)
  rows$outcome_level <- NA_character_
  rows$test_type <- NA_character_
  rows[c("df", "statistic", "p_value")] <- NA_real_
  rows
}

# What the note says of them (build_mlogit_aux_footer_block_from_frames()):
# the model, the alternative the others are compared with, the law of each
# random coefficient, and the parameters the call held at a value, which
# have no row. NULL for a multinomial logit.
.mlogit_aux_facts <- function(fit) {
  kind <- .mlogit_kind(fit)
  if (kind == "multinomial") {
    return(NULL)
  }
  b <- fit$coefficients
  held <- intersect(
    names(b)[attr(b, "fixed") %in% TRUE],
    .mlogit_aux_terms(fit)
  )
  list(
    kind = kind,
    reference = names(fit$freq)[1L],
    laws = .mlogit_random_laws(fit),
    held = c(b)[held]
  )
}

# The key of the name of each law of `rpar`.
.MLOGIT_LAW_KEYS <- c(
  n = "label_random_law_normal",
  ln = "label_random_law_lognormal",
  cn = "label_random_law_censored",
  u = "label_random_law_uniform",
  t = "label_random_law_triangular",
  zbu = "label_random_law_uniform_zero",
  zbt = "label_random_law_triangular_zero"
)

# The law of each random coefficient, c(price = "n"), under the name mlogit
# gives it, as its "sd." row. Under `correlation`, mlogit() draws the
# coefficients from a joint normal law, whatever their `rpar` but "ln" and
# "cn".
.mlogit_random_laws <- function(fit) {
  if (is.null(fit[["rpar"]])) {
    return(NULL)
  }
  laws <- vapply(fit$rpar, `[[`, character(1), "dist")
  joint <- colnames(attr(fit$rpar, "covariance"))
  laws[names(laws) %in% joint & !laws %in% c("ln", "cn")] <- "n"
  laws
}

# Why exp(B) is no odds ratio, for the refusal of `exponentiate = TRUE`
# (.assert_exp_link_ok()): the name of the model and the reason. NULL for a
# multinomial logit, for a probit, which its link refuses, and for a mixed
# logit whose B are the means of the random coefficients.
.mlogit_exp_refused <- function(fit, kind) {
  no_ratio <- ": a coefficient has no single odds ratio."
  nest <- paste0(
    "The odds ratio between two alternatives depends on their nests and on ",
    "the values of the predictors",
    no_ratio
  )
  scale <- paste0(
    "The scale of the errors depends on the choice situation, and the odds ",
    "ratio with it",
    no_ratio
  )
  laws <- .mlogit_random_laws(fit)
  laws <- laws[laws %in% c("ln", "cn")]
  switch(
    kind,
    nested = list(model = "a nested logit", why = nest),
    paired = list(model = "a paired combinatorial logit", why = nest),
    heteroscedastic = list(
      model = "a heteroscedastic logit",
      why = paste0(
        "The odds ratio between two alternatives depends on the scales of ",
        "their errors and on the values of the predictors",
        no_ratio
      )
    ),
    scaled = list(model = "a heteroscedastic logit", why = scale),
    mixed = if (any(startsWith(.mlogit_aux_terms(fit), "sig."))) {
      list(model = "a mixed logit with a scale of the errors", why = scale)
    } else if (length(laws) > 0L) {
      list(
        model = "this mixed logit",
        why = paste(
          collapse = " ",
          ifelse(
            laws == "ln",
            sprintf(
              paste0(
                "The coefficient of `%s` is log-normal: B is the mean of its ",
                "logarithm, and exp(B) its median, not an odds ratio."
              ),
              names(laws)
            ),
            sprintf(
              paste0(
                "The coefficient of `%s` is normal, censored at 0: B is its ",
                "mean before the censoring, and exp(B) is not an odds ratio."
              ),
              names(laws)
            )
          )
        )
      )
    }
  )
}

# The definitions of the rows of an mlogit fit that are no coefficient of a
# predictor: "Error terms: iv, coefficient of the inclusive value of a nest
# ...", "Random coefficients: price (normal); sd, ...". Those of the rows the
# table shows, and the law of the random coefficients in any case: B is its
# mean. One line per model when they differ.
build_mlogit_aux_footer_block_from_frames <- function(
  frames,
  decimal_mark = "."
) {
  texts <- vapply(
    frames,
    function(f) .mlogit_aux_note(f, decimal_mark),
    character(1)
  )
  has <- which(nzchar(texts))
  .selection_note_lines(frames, has, unname(texts[has]))
}

.mlogit_aux_note <- function(f, decimal_mark) {
  facts <- f$info$extras$mlogit_aux
  if (is.null(facts)) {
    return("")
  }
  # The rows left by `keep` / `drop` (recorded by table_regression()).
  aux <- f$coefs$parent_var %in% .REG_BLOCKS_AUX
  shown <- if (any(aux)) {
    f$info$extras$error_terms_shown %||% .reg_aux_names(f$coefs$term[aux])
  }
  has <- function(prefix) any(startsWith(as.character(shown), prefix))
  held <- if (length(shown) > 0L && length(facts$held) > 0L) {
    spicy_fmt(
      "note_aux_held",
      names(facts$held),
      format_number(facts$held, decimal_mark = decimal_mark)
    )
  }
  error <- c(
    if (facts$kind == "probit" && length(shown) > 0L) {
      spicy_fmt("note_error_probit_def", facts$reference)
    },
    if (facts$kind %in% c("nested", "paired") && has("iv")) {
      spicy_str("note_error_iv_def")
    },
    if (facts$kind == "heteroscedastic" && has("sp.")) {
      spicy_fmt("note_error_sp_def", facts$reference)
    },
    if (has("sig.")) spicy_str("note_error_sig_def")
  )
  laws <- facts$laws
  random <- if (length(laws) > 0L) {
    c(
      paste0(
        names(laws),
        " (",
        vapply(.MLOGIT_LAW_KEYS[laws], spicy_str, character(1)),
        ")",
        collapse = spicy_str("note_list_sep_comma")
      ),
      if (has("sd.")) spicy_str("note_random_sd_def"),
      if (has("chol.")) spicy_str("note_random_chol_def")
    )
  }
  gloss <- function(block, defs) {
    if (length(defs) > 0L) {
      spicy_fmt(
        "note_error_terms_gloss",
        .reg_block_label(block),
        paste(defs, collapse = spicy_str("note_abbrev_sep"))
      )
    }
  }
  paste(
    c(
      gloss(.REG_BLOCK_ERROR, c(error, if (is.null(random)) held)),
      gloss(.REG_BLOCK_RCOEF, c(random, if (!is.null(random)) held)),
      if (length(laws) > 0L && isTRUE(f$info$extras$exp_applied)) {
        spicy_fmt("note_random_exp", f$info$extras$exp_header)
      }
    ),
    collapse = " "
  )
}


.mlogit_info <- function(
  fit,
  kind,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- dv # mlogit's model.frame is non-standard; skip lookup.

  fam <- list(
    family = "multinomial",
    link = if (kind == "probit") "probit" else "logit"
  )
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # n = the number of CHOICE SITUATIONS (one multinomial observation per
  # chooser), NOT stats::nobs(fit), which counts the long-format rows
  # (n x J alternatives) and overstates the sample. fit$probabilities has
  # one row per choice situation; estfun() and the cluster-length check
  # (.expected_cluster_length) already use the same convention. Stata
  # asclogit calls this "Number of cases".
  n_choice <- if (!is.null(fit$probabilities)) {
    as.integer(nrow(fit$probabilities))
  } else {
    as.integer(stats::nobs(fit)) # nocov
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
    nobs = n_choice
  )

  no_ame <- .mlogit_ame_refused(fit)
  supports <- list(
    # The multinomial logit alone (.mlogit_ame_refused()).
    ame = is.null(no_ame),
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = TRUE,
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = NA_real_,
    title_prefix = switch(
      kind,
      multinomial = "Discrete-choice multinomial logit",
      nested = "Discrete-choice nested logit",
      paired = "Discrete-choice paired combinatorial logit",
      heteroscedastic = ,
      scaled = "Discrete-choice heteroscedastic logit",
      mixed = "Discrete-choice mixed logit",
      probit = "Discrete-choice multinomial probit"
    ),
    exp_applied = FALSE,
    exp_header = NA_character_,
    exp_refused = .mlogit_exp_refused(fit, kind),
    ame_refused = no_ame,
    # Read by build_panel_footer_block_from_frames(), the note of the rows
    # of any model that sets it.
    panel_note = .mlogit_weights_note(fit)
  )

  list(
    class = "mlogit",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = n_choice,
    n_groups = NULL,
    # One weight per choice situation (.fit_prior_weights()); weights that
    # do not vary are none, as for an lm (.weights_kind_from_fit()).
    weights_kind = if (length(unique(.fit_prior_weights(fit))) > 1L) {
      "case"
    } else {
      "none"
    },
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


# ============================================================================
# betareg::betareg
# ============================================================================

# The family of an extended-support beta regression (Kosmidis & Zeileis 2026).
# exp(B) is named so under its logit link, and not OR: mu / (1 - mu) is the
# odds of a location of the latent variable, not of the outcome.
.BETAREG_EXTENDED <- "extended-support beta"

# Whether `fit` is one: `dist = "xbetax"`, which betareg() takes when the
# response holds 0 or 1, or `dist = "xbeta"`. Its submodels are those of a
# latent beta variable between -u and 1 + u, observed as 0 below 0 and as 1
# above 1. The exceedance u is exponential of mean nu ("xbetax") or is nu
# itself ("xbeta"). betareg estimates nu, or takes it from the call.
.betareg_is_extended <- function(fit) {
  inherits(fit, "betareg") && !(fit[["dist"]] %||% "beta") %in% "beta"
}

# One component of a betareg fit: the element `part` ("mean", "precision",
# "nu") of its `what`, the "coefficients", "terms", "levels", "contrasts",
# "link" or "offset" of the fit, or the coefficient tables of its "summary".
# An extended-support fit names the first two "mu" and "phi" in all of them.
# The default residuals of its summary() are drawn at random, which would move
# the generator of the session: those of type "response" are not.
.betareg_part <- function(fit, what, part) {
  x <- if (what == "summary") {
    summary(fit, type = "response")$coefficients
  } else {
    fit[[what]]
  }
  x[[part]] %||% x[[switch(part, mean = "mu", precision = "phi", part)]]
}

#' `as_regression_frame()` method for `betareg` fits (betareg::betareg()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.betareg <- function(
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
  .check_betareg_available()

  coefs <- .betareg_coefs(fit, ci_level = ci_level)
  # CR* -> the cluster sandwich of sandwich::vcovCL(), formed in R/vcov.R for
  # an extended support (Wald z); a no-op for the default.
  # The precision (phi) parameter lives in info$extras, not coefs, so only the
  # mean-component rows are reweighted -- the full vcovCL covers both blocks but
  # the mean coefs occupy its leading positions, which is what `match` selects.
  coefs <- .apply_robust_vcov_to_coefs(
    coefs,
    fit,
    vcov,
    cluster,
    ci_level,
    test = "z"
  )
  # AME on the expected outcome (marginaleffects::avg_slopes): the mean of a
  # beta fit, a function of every parameter of an extended-support one
  # (.betareg_ame_fit()).
  extended <- .betareg_is_extended(fit)
  if (extended) {
    old <- options(
      marginaleffects_model_classes = unique(c(
        getOption("marginaleffects_model_classes"),
        .BETAREG_AME_CLASS
      ))
    )
    on.exit(options(old), add = TRUE)
  }
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    if (extended) .betareg_ame_fit(fit) else fit,
    ci_level,
    show_columns,
    vcov_type = vcov,
    cluster = cluster,
    vcov_matrix = if (!extended) {
      NULL
    } else if (.is_model_vcov(vcov)) {
      stats::vcov(fit, phi = TRUE)
    } else {
      compute_model_vcov(fit, type = vcov, cluster = cluster)
    }
  )
  info <- .betareg_info(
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

  # The precision sub-model (`y ~ x | z`) as a component block, on the
  # rail of the pscl / glmmTMB components (dev/component_blocks_spec.md).
  info$extras$component_blocks <- Filter(
    Negate(is.null),
    list(
      .betareg_precision_block(
        fit,
        ci_level,
        vcov_type = vcov,
        cluster = cluster
      )
    )
  )

  new_regression_frame(coefs, info, fit)
}


# ---- The AME and the scores of an extended-support fit --------------------

# The AME are on the expected outcome, its values of 0 and 1 included, which
# predict() gives and which depends on the precision and on nu too. predict()
# reads the element `nu` of the fit, and marginaleffects moves the coefficient
# log(nu) alone: its standard errors left out the uncertainty of nu (betareg
# 3.2-6, marginaleffects 1.0.0). The fit it differentiates therefore has the
# class below, and its variance is that of all the parameters, `phi = FALSE`
# or not.
.BETAREG_AME_CLASS <- "spicy_betareg_ame"

.betareg_ame_fit <- function(fit) {
  if (fit$dist == "xbetax") {
    .spicy_require("statmod", "The AME of an extended-support beta regression")
  }
  class(fit) <- c(.BETAREG_AME_CLASS, class(fit))
  fit
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_betareg_ame <- function(model, ...) {
  stats::setNames(
    unlist(model$coefficients),
    rownames(stats::vcov(model, phi = TRUE))
  )
}

#' @exportS3Method marginaleffects::set_coef
#' @noRd
set_coef.spicy_betareg_ame <- function(model, coefs, ...) {
  b <- get_coef.spicy_betareg_ame(model)
  b[names(coefs)] <- coefs
  model$coefficients <- utils::relist(unname(b), model$coefficients)
  if (!is.null(model$coefficients$nu)) {
    model$nu <- exp(as.numeric(model$coefficients$nu))
  }
  model
}

# A predictor of the precision alone has an AME as well. marginaleffects takes
# the variables of a "scale" formula, and not those of a "precision" one.
#' @exportS3Method insight::find_formula
#' @noRd
find_formula.spicy_betareg_ame <- function(x, ...) {
  parts <- NextMethod()
  names(parts)[names(parts) == "precision"] <- "scale"
  parts
}

# The expected outcome of each row, as predict() of betareg gives it at 2 ms
# a row, when an AME asks for tens of predictions of the data. With B a beta
# variable of mean mu and precision phi, the latent variable is
# (1 + 2 u) B - u, and E(Y) = P(B > hi) + E((1 + 2 u) B - u; lo < B < hi),
# where lo and hi are the values of B that give 0 and 1. An xbetax fit
# averages it over u, exponential of mean nu, on the points of its
# Gauss-Laguerre quadrature.
#' @exportS3Method stats::predict
#' @noRd
predict.spicy_betareg_ame <- function(object, newdata = NULL, ...) {
  class(object) <- setdiff(class(object), .BETAREG_AME_CLASS)
  at <- stats::predict(object, newdata, type = "parameters")
  quad <- object$control$quad
  if (object$dist == "xbeta") {
    quad <- cbind(1, 1)
  } else if (length(quad) == 1L) {
    quad <- do.call(cbind, statmod::gauss.quad(quad, "laguerre"))
  }
  u <- rep(quad[, 1L], each = nrow(at)) * at$nu
  lo <- u / (1 + 2 * u)
  hi <- (1 + u) / (1 + 2 * u)
  a <- at$mu * at$phi
  b <- (1 - at$mu) * at$phi
  mean_at <- stats::pbeta(hi, a, b, lower.tail = FALSE) +
    (1 + 2 * u) *
      at$mu *
      (stats::pbeta(hi, a + 1, b) - stats::pbeta(lo, a + 1, b)) -
    u * (stats::pbeta(hi, a, b) - stats::pbeta(lo, a, b))
  stats::setNames(
    drop(matrix(mean_at, nrow(at)) %*% quad[, 2L]),
    rownames(at)
  )
}

# The scores of an extended-support fit, in the order of
# vcov(fit, phi = TRUE), weights counted: sandwich::estfun() has none ("not
# yet implemented", betareg 3.2-6).
.betareg_estfun <- function(fit) {
  u <- .rowwise_scores(.betareg_rows(fit), fit$loglik)
  colnames(u) <- rownames(stats::vcov(fit, phi = TRUE))
  u
}


# TRUE when the precision is one number: no covariate and no offset in the
# precision part of the formula.
.betareg_constant_precision <- function(fit) {
  tt <- .betareg_part(fit, "terms", "precision")
  is.null(tt) || length(all.vars(stats::delete.response(tt))) == 0L
}


# The precision sub-model of a betareg fit as a component block (label /
# link / exp_ok / gloss / coefs), which the orchestrator promotes to a
# labeled `Precision` block of rows. NULL for a constant precision (`y ~ x`
# or `y ~ x | 1`): its single phi stays the `phi` fit-statistic token.
# Wald inference straight from the precision table of summary(fit); under
# CR0 or CR1 the SEs come from the "(phi)_" rows of the same whole-model
# matrix as the mean rows. Never exponentiated: the block is on the scale of
# the precision link (log by default), the rule of the glmmTMB Dispersion
# block.
.betareg_precision_block <- function(
  fit,
  ci_level,
  vcov_type = "model",
  cluster = NULL
) {
  if (.betareg_constant_precision(fit)) {
    return(NULL)
  }
  smp <- .betareg_part(fit, "summary", "precision")
  if (is.null(smp) || nrow(smp) == 0L) {
    return(NULL) # nocov
  }
  nm <- rownames(smp)
  est <- unname(smp[, "Estimate"])
  se <- unname(smp[, "Std. Error"])
  if (!.is_model_vcov(vcov_type)) {
    # `phi = FALSE` leaves the precision out of vcov() and of its sandwich.
    fit$phi <- TRUE
    vc_full <- compute_model_vcov(fit, type = vcov_type, cluster = cluster)
    se <- unname(sqrt(diag(as.matrix(vc_full))[paste0("(phi)_", nm)]))
  }
  stat <- est / se
  p <- 2 * stats::pnorm(-abs(stat))
  z <- stats::qnorm(0.5 + ci_level / 2)

  xlev <- .reg_component_xlev(
    .betareg_part(fit, "levels", "precision"),
    nm,
    stats::delete.response(.betareg_part(fit, "terms", "precision")),
    attr(fit$terms$full, "dataClasses")
  )
  rows <- .reg_component_table(
    nm,
    xlev,
    .betareg_part(fit, "contrasts", "precision"),
    fit$model,
    estimate = est,
    std_error = se,
    statistic = stat,
    p_value = p,
    ci_lower = est - z * se,
    ci_upper = est + z * se
  )

  link <- .betareg_part(fit, "link", "precision")$name %||% "log"
  list(
    label = .REG_BLOCK_PREC,
    link = link,
    exp_ok = FALSE,
    gloss = .precision_gloss(link),
    coefs = rows
  )
}


# The note of a Precision block: the scale of its link, in the table
# language ("Precision component: log scale."). An unknown link prints
# its own name.
.precision_gloss <- function(link) {
  word <- switch(
    link,
    log = spicy_str("note_component_scale_log"),
    identity = spicy_str("note_component_scale_identity"),
    sqrt = spicy_str("note_component_scale_sqrt"),
    link
  )
  spicy_fmt(
    "note_component_gloss_precision",
    spicy_str("label_block_precision"),
    word
  )
}


.check_betareg_available <- function() {
  .spicy_require("betareg", "A betareg fit")
}


# Build the coefs tibble for betareg. The mean-component coefs come from
# the mean table of summary(fit) (matrix with Estimate / Std. Error /
# z value / Pr(>|z|)). The precision (phi) parameter is stashed in extras.
.betareg_coefs <- function(fit, ci_level) {
  smm <- .betareg_part(fit, "summary", "mean")
  if (is.null(smm) || nrow(smm) == 0L) {
    return(.empty_coefs_frame()) # nocov
  }
  nm <- rownames(smm)
  est <- unname(smm[, "Estimate"])
  se <- unname(smm[, "Std. Error"])
  stat <- unname(smm[, "z value"])
  p_value <- unname(smm[, "Pr(>|z|)"])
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

  ref_rows <- .betareg_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  coefs
}


.betareg_reference_rows <- function(fit) {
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


# The title of a beta regression, of an extended-support one when `extended`,
# names its mean link when it is not the default logit, as a glm or a GAM
# title names a probit link ("Probit regression", "Probit GAM"). "Log-link"
# spells out the log link, which a bare "Log beta regression" would read as a
# log-transformed response.
.betareg_title_prefix <- function(link, extended = FALSE) {
  name <- if (extended) {
    "extended-support beta regression"
  } else {
    "beta regression"
  }
  switch(
    link,
    probit = paste("Probit", name),
    cloglog = paste("Complementary log-log", name),
    loglog = paste("Log-log", name),
    cauchit = paste("Cauchit", name),
    log = paste("Log-link", name),
    capitalize_first(name)
  )
}


.betareg_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  model_id
) {
  dv <- .fit_dv(fit)
  dv_label <- .extract_dv_label(fit, dv)

  link_name <- .betareg_part(fit, "link", "mean")$name %||% "logit"
  extended <- .betareg_is_extended(fit)
  fam <- list(
    family = if (extended) .BETAREG_EXTENDED else "beta",
    link = link_name
  )

  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # Precision (phi) and dispersion-component coefs. The single
  # dispersion phi only exists for constant precision (y ~ x); with a
  # precision sub-model (y ~ x | z, y ~ x | offset(z)) there is no scalar phi --
  # precision_coefs carries the full breakdown. Keep precision_phi a
  # true scalar (NA when precision varies) to match its documented
  # contract.
  smp <- .betareg_part(fit, "summary", "precision")
  precision_coefs <- if (!is.null(smp)) smp[, "Estimate", drop = TRUE]
  precision_phi <- if (
    .betareg_constant_precision(fit) && length(precision_coefs) == 1L
  ) {
    # The constant-precision coefficient is reported on the precision
    # LINK scale: identity for a one-part formula, but log for ANY
    # two-part formula (including the intercept-only `y ~ x | 1`), or
    # whatever link.phi the user set. Back-transform with the fit's
    # own inverse link -- exact, since the constant-phi ML estimate
    # is invariant under reparameterization.
    inv <- .betareg_part(fit, "link", "precision")$linkinv
    if (is.function(inv)) {
      as.numeric(inv(as.numeric(precision_coefs)))
    } else {
      as.numeric(precision_coefs) # nocov
    }
  } else {
    NA_real_
  }

  # The exceedance of an extended-support fit: a row when betareg estimated
  # it, a sentence of the note when the call gave it.
  nu_estimated <- !is.null(.betareg_part(fit, "coefficients", "nu"))

  # Case weights (`weights =`), read as a glm's are: betareg stores them
  # on fit$weights, all 1 when unset.
  wts <- tryCatch(stats::weights(fit), error = function(e) NULL)

  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    weighted_nobs = .weighted_n_or_na(wts),
    pseudo_r2 = if (!is.null(fit$pseudo.r.squared)) {
      list(pseudo = as.numeric(fit$pseudo.r.squared))
    } else {
      NULL
    },
    aic = tryCatch(stats::AIC(fit), error = function(e) NA_real_),
    bic = tryCatch(stats::BIC(fit), error = function(e) NA_real_),
    log_lik = tryCatch(as.numeric(stats::logLik(fit)), error = function(e) {
      NA_real_
    }),
    deviance = NA_real_,
    sigma = NA_real_,
    nobs = as.integer(stats::nobs(fit)),
    # Opt-in token: Ferrari & Cribari-Neto's pseudo-R^2, NA when betareg
    # gives none (an extended-support fit).
    pseudo_r2_ferrari = as.numeric(fit$pseudo.r.squared %||% NA_real_),
    # A default row at constant precision; the validator refuses "phi" for
    # variable-precision fits, so a rendered phi is always the scalar.
    phi = precision_phi,
    nu = if (nu_estimated) as.numeric(fit$nu) else NA_real_
  )

  supports <- list(
    ame = TRUE,
    partial_effect_size = FALSE,
    classical_r2 = FALSE,
    nested_lrt = TRUE,
    exponentiate = !identical(link_name, "identity"),
    standardise_refit = FALSE
  )

  extras <- list(
    cluster_name = NULL,
    use_ame_satterthwaite = FALSE,
    has_singular = FALSE,
    singular_terms = character(0),
    weighted_n = .weighted_n_or_na(wts),
    title_prefix = .betareg_title_prefix(link_name, extended),
    exp_applied = FALSE,
    exp_header = NA_character_,
    precision_phi = precision_phi,
    precision_coefs = precision_coefs,
    nu_given = if (extended && !nu_estimated) as.numeric(fit$nu)
  )

  list(
    class = "betareg",
    family = fam,
    dv = dv,
    dv_label = dv_label,
    n_obs = as.integer(stats::nobs(fit)),
    n_groups = NULL,
    weights_kind = .weights_kind_from_fit(fit),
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
