# broom integration for table_regression() -- Step 12.
#
# Per dev/table_regression_design.md Q8 / Q17 / Q18 / Q20:
#
#   tidy()   -- long format, broom-canonical column names; one row per
#              (model_id, term, estimate_type) triplet across all models.
#              Drops reference-row placeholders (NA estimates).
#
#   glance() -- one row per (model_id, outcome) with model-level
#              statistics. Numeric `df.residual` (Satterthwaite-safe).
#
#   as.data.frame() / as_tibble() -- the displayed table with its
#              numbers (= `output = "data.frame"`), read off the typed
#              view; the note is its one attribute.
#
# Conventions:
#   * snake_case spicy tokens (`r2`, `adj_r2`, `p_value`, `ci_low`,
#     `ci_high`, `se`, `df_residual`) -> broom canonical
#     (`r.squared`, `adj.r.squared`, `p.value`, `conf.low`,
#     `conf.high`, `std.error`, `df.residual`).
#   * `df.residual` is kept numeric, not integer, to preserve
#     Satterthwaite-corrected df under cluster-robust vcov
#     (Pustejovsky & Tipton 2018).

#' Tidy / glance methods for `spicy_regression_table`
#'
#' Standard [broom::tidy()] / [broom::glance()] interfaces for an
#' object returned by [table_regression()]. They re-shape the
#' underlying long-format data into the two canonical broom views
#' so the table can be consumed by any downstream tidyverse-stats
#' pipeline.
#'
#' `tidy()` returns one row per `(model_id, term, estimate_type,
#' outcome_level)` combination, with `estimate_type` in
#' `c("B", "beta", "ame", "vc", "edf", "partial_f2", "partial_eta2",
#' "partial_omega2", "partial_chi2", "partial_f", "vif")`; the two term-level
#' tests carry their term's df in `df` and their test in `test_type`
#' (`"X2"`, `"F"`). `"vif"` rows are the variance inflation factor of the
#' term, with the number of its coefficients in `df`. `"vc"` rows are the variance components of a mixed
#' model. `"edf"` rows are the smooth terms of a GAM: `estimate` is the
#' effective degrees of freedom, `df` the reference df of mgcv's
#' approximate test, `statistic` and `p.value` that test, and
#' `test_type` `"X2"` or `"F"` as `summary.gam()` reports it (all three
#' `NA` under a robust `vcov`).
#' `df.residual` holds the residual df, the second df of the test, on the
#' rows whose test is an F (the partial F and the effect sizes built on
#' it), and is `NA` except on those rows. `partial_type` names the
#' hypothesis of the partial rows' test, `"II"` or `"III"` (the
#' `partial_type` of [table_regression()]), and is `NA` on every other row.
#' `outcome_level` names the response category of per-category rows
#' (ordinal / multinomial average marginal effects) and is `NA` for
#' single-outcome models. `exponentiated` is `TRUE` on the rows whose
#' `estimate`, `std.error` and interval are exponentiated (`exponentiate =
#' TRUE` on a model with a log or logit link: odds, rate, hazard ratios),
#' `FALSE` on every other row, so that a table mixing scales says which is
#' which. Under `p_adjust`, `p.value` is adjusted and `p_unadjusted`,
#' after it, holds the p-value before the adjustment; without
#' `p_adjust` the column is absent. Reference-row placeholders (factor reference
#' levels) and singular coefficients (NA estimates) are dropped. Columns:
#' `model_id, outcome, outcome_level, term, estimate_type, estimate,
#' std.error, conf.low, conf.high, statistic, df, df.residual, p.value,
#' p_unadjusted (under `p_adjust`), test_type, is_intercept, factor_term, factor_level, partial_type,
#' exponentiated`.
#'
#' `glance()` returns one row per `(model_id, outcome)` with
#' model-level statistics. Columns: `model_id, outcome, nobs,
#' weighted_nobs, r.squared, adj.r.squared, omega2, sigma, rmse,
#' f2, AIC, AICc, BIC, deviance, df.residual` (numeric,
#' Satterthwaite-safe), `logLik, concordance, std.error.concordance`.
#' `logLik` is the value of [stats::logLik()], the number of the
#' `log_lik` row of [table_regression()], and `NA` for a model without a
#' likelihood (quasi families, survey designs, GEE, Bayesian fits).
#' `concordance` is Harrell's C of a `survival::coxph()` or
#' `survey::svycoxph()` model and `std.error.concordance` its standard
#' error, as in the note of the table; both are `NA` for other models.
#' Then come the other statistics a fit-statistic row can show, `NA`
#' where the model has none: `nevent` (`"n_events"`),
#' `r.squared.robust`, `adj.r.squared.robust`, `pseudo.r.squared.mcfadden`, `pseudo.r.squared.nagelkerke`,
#' `pseudo.r.squared.tjur`, `pseudo.r.squared.ferrari`,
#' `r.squared.deviance`, `within.r.squared`, `between.r.squared`,
#' `overall.r.squared`, `r.squared.marginal`,
#' `r.squared.conditional`, `r.squared.bayes`, `icc`, `theta`, `alpha`,
#' `delta`, `phi`, `nu`, `scale`, `max.cluster.size`, `n.outliers`, `QIC`, `QICu`, `eff.p`,
#' `elpd_loo`, `looic` and `waic`. A model with grouping factors (random
#' effects, absorbed fixed effects, GEE clusters) adds one column
#' `n.groups.<factor>` per factor, the count of its `"Groups"` row. A
#' table with `nested = TRUE` adds, on the row of each model compared
#' with the one before it, the change statistics it prints:
#' `r.squared.change`, `adj.r.squared.change`, `F.change`, `df1.change`,
#' `df2.change`, `f2.change`, `chisq.change`, `p.value.change`,
#' `AIC.change`, `AICc.change`, `BIC.change`, `deviance.change`, and the
#' Wald test under a robust `vcov` (`wald.F.change`, `wald.chisq.change`,
#' `wald.df1.change`, `wald.df2.change`), each only when the table has
#' it. Where broom names the same statistic, the column takes broom's
#' name (`nevent`, `within.r.squared`, `max.cluster.size`).
#'
#' A table with a model fitted on multiply imputed data has three more
#' columns in `tidy()`, `NA` on the rows of the other models: `riv` (the
#' relative increase in variance due to the missing data), `lambda` (its
#' share of the total variance) and `fmi` (the fraction of missing
#' information). `glance()` then has `nimp`, the number of imputed data
#' sets.
#'
#' @param x A `spicy_regression_table` returned by
#'   [table_regression()].
#' @param ... Currently ignored. Present for compatibility with the
#'   [broom::tidy()] / [broom::glance()] generics.
#'
#' @return A `tbl_df`. `tidy()` is an error on a table cut after it
#'   was built (`tbl[1:3, ]`): call it on the whole table.
#'
#' @seealso [as.data.frame.spicy_regression_table()] for the wide
#'   raw view.
#'
#' @name tidy.spicy_regression_table
#' @keywords internal
NULL

#' @rdname tidy.spicy_regression_table
#' @exportS3Method broom::tidy
tidy.spicy_regression_table <- function(x, ...) {
  .reg_refuse_cut(x, "tidy")
  long <- attr(x, "spicy_long")
  if (is.null(long) || nrow(long) == 0L) {
    return(maybe_as_tibble(empty_tidy_long()))
  }
  # Drop reference-row placeholders -- they have no estimable values.
  long <- long[!long$is_reference, , drop = FALSE]
  # Drop rows whose primary estimate is NA (singular coefs / partial
  # rows for intercept-only or singular models). A test without an
  # estimate stays (the nonlinear part of a pspline() term).
  long <- long[!is.na(long$estimate) | !is.na(long$p_value), , drop = FALSE]

  # Per-category rows (ordinal / multinomial AME) are otherwise
  # INDISTINGUISHABLE in the long frame: four `age` AME rows share the same
  # term and estimate_type, and nothing names the response category they
  # belong to. Carry `outcome_level` so the frame is self-describing (NA for
  # single-outcome models).
  outcome_level <- if (!is.null(long$outcome_level)) {
    as.character(long$outcome_level)
  } else {
    rep(NA_character_, nrow(long))
  }
  # The second df of an F; NA as well for a frame without it.
  df_residual <- if (!is.null(long$df_residual)) {
    as.numeric(long$df_residual)
  } else {
    rep(NA_real_, nrow(long))
  }
  # The hypothesis of a partial row's test; NA elsewhere.
  partial_type <- if (!is.null(long$partial_type)) {
    as.character(long$partial_type)
  } else {
    rep(NA_character_, nrow(long))
  }
  out <- data.frame(
    model_id = long$model_id,
    outcome = long$outcome,
    outcome_level = outcome_level,
    term = long$term,
    estimate_type = long$estimate_type,
    estimate = long$estimate,
    std.error = long$se,
    conf.low = long$ci_low,
    conf.high = long$ci_high,
    statistic = long$statistic,
    df = long$df,
    df.residual = df_residual,
    p.value = long$p_value,
    p_unadjusted = .reg_p_unadjusted(long),
    test_type = long$test_type,
    is_intercept = long$is_intercept,
    factor_term = long$factor_term,
    factor_level = long$factor_level,
    partial_type = partial_type,
    exponentiated = .reg_long_exponentiated(long),
    stringsAsFactors = FALSE
  )
  # Under `p_adjust` only, as in the descriptive tables.
  if (is.null(long$p_unadjusted)) {
    out$p_unadjusted <- NULL
  }
  # With a model fitted on imputed data only.
  for (nm in intersect(.MI_ROW_STATS, names(long))) {
    out[[nm]] <- long[[nm]]
  }
  rownames(out) <- NULL
  maybe_as_tibble(out)
}

#' @rdname tidy.spicy_regression_table
#' @exportS3Method broom::glance
glance.spicy_regression_table <- function(x, ...) {
  fs <- attr(x, "spicy_fit_stats")
  if (is.null(fs)) {
    .reg_refuse_cut(x, "glance")
  }
  if (is.null(fs) || nrow(fs) == 0L) {
    return(maybe_as_tibble(empty_glance()))
  }
  # A column the fit statistics do not carry (a table built before it
  # existed) is NA.
  col <- function(nm) {
    if (nm %in% names(fs)) as.numeric(fs[[nm]]) else rep(NA_real_, nrow(fs))
  }
  out <- data.frame(
    model_id = fs$model_id,
    outcome = fs$outcome,
    nobs = as.integer(fs$nobs),
    weighted_nobs = fs$weighted_nobs,
    r.squared = fs$r2,
    adj.r.squared = fs$adj_r2,
    omega2 = fs$omega2,
    sigma = fs$sigma,
    rmse = fs$rmse,
    f2 = fs$f2,
    # broom's glance() convention keeps the UPPERCASE column names;
    # the source columns follow the lowercase 0.13 token schema.
    AIC = fs$aic,
    AICc = fs$aicc,
    BIC = fs$bic,
    deviance = fs$deviance,
    # df.residual kept numeric -- see file header.
    df.residual = as.numeric(fs$df_residual),
    # Appended after the columns of 0.14, under broom's names: the
    # log-likelihood of the `log_lik` row (NA for a model without one),
    # and Harrell's C of a Cox model with its standard error.
    logLik = col("log_lik"),
    concordance = col("concordance"),
    std.error.concordance = col("concordance_se"),
    stringsAsFactors = FALSE
  )
  # Appended after the columns of 0.14.1: every other statistic a row of
  # the table can show (.GLANCE_MORE_COLS), then the groups of each
  # grouping factor, then the change statistics of a nested table.
  for (nm in names(.GLANCE_MORE_COLS)) {
    out[[nm]] <- col(.GLANCE_MORE_COLS[[nm]])
  }
  for (nm in grep("^n_groups[.]", names(fs), value = TRUE)) {
    out[[sub("^n_groups[.]", "n.groups.", nm)]] <- as.numeric(fs[[nm]])
  }
  for (nm in intersect(names(.GLANCE_CHANGE_COLS), names(fs))) {
    out[[.GLANCE_CHANGE_COLS[[nm]]]] <- as.numeric(fs[[nm]])
  }
  if (!is.null(fs$nimp)) {
    out$nimp <- as.integer(fs$nimp)
  }
  rownames(out) <- NULL
  maybe_as_tibble(out)
}

# The glance() columns of the fit statistics after those of 0.14.1, in
# the order of the vocabulary of `show_fit_stats`, named as broom names
# them where broom has one statistic for the name (`nevent` of
# glance.coxph(), `within.r.squared` of glance.fixest(),
# `max.cluster.size` of glance.geeglm()). broom's `pseudo.r.squared` is
# McFadden's for fixest and Ferrari's for betareg: each pseudo-R2 has its
# own column here, the name followed by its author.
.GLANCE_MORE_COLS <- c(
  nevent = "n_events",
  r.squared.robust = "r2_robust",
  adj.r.squared.robust = "adj_r2_robust",
  pseudo.r.squared.mcfadden = "pseudo_r2_mcfadden",
  pseudo.r.squared.nagelkerke = "pseudo_r2_nagelkerke",
  pseudo.r.squared.tjur = "pseudo_r2_tjur",
  pseudo.r.squared.ferrari = "pseudo_r2_ferrari",
  r.squared.deviance = "r2_deviance",
  within.r.squared = "within_r2",
  between.r.squared = "between_r2",
  overall.r.squared = "overall_r2",
  r.squared.marginal = "r2_marginal",
  r.squared.conditional = "r2_conditional",
  r.squared.bayes = "r2_bayes",
  icc = "icc",
  theta = "theta",
  alpha = "alpha",
  delta = "delta",
  phi = "phi",
  nu = "nu",
  scale = "scale",
  max.cluster.size = "max_cluster_size",
  n.outliers = "n_outliers",
  QIC = "qic",
  QICu = "qicu",
  eff.p = "eff_p",
  elpd_loo = "elpd_loo",
  looic = "looic",
  waic = "waic"
)

# The change statistics of a nested table (`nested = TRUE`), on the row
# of the model they compare with the one before; absent otherwise.
.GLANCE_CHANGE_COLS <- c(
  r2_change = "r.squared.change",
  adj_r2_change = "adj.r.squared.change",
  f_change = "F.change",
  change_df1 = "df1.change",
  change_df2 = "df2.change",
  wald_f_change = "wald.F.change",
  wald_chi2_change = "wald.chisq.change",
  wald_df1 = "wald.df1.change",
  wald_df2 = "wald.df2.change",
  f2_change = "f2.change",
  lrt_change = "chisq.change",
  p_change = "p.value.change",
  aic_change = "AIC.change",
  aicc_change = "AICc.change",
  bic_change = "BIC.change",
  deviance_change = "deviance.change"
)


# ---- as.data.frame / as_tibble -------------------------------------------

#' Convert a `spicy_regression_table` to a plain data.frame / tibble
#'
#' `as.data.frame()` returns the table [table_regression()] displays,
#' with its numbers: exactly what `output = "data.frame"` returns. One
#' row per printed row (the coefficients, the header and the levels of
#' each factor, the reference levels, the fit statistics), with the key
#' columns `variable` (the variable of the row: the term of a
#' coefficient, the factor of a level, the token of a fit statistic such
#' as `"nobs"` or `"r2"`), `label` (the label displayed for that
#' variable, or the text of a fit-statistic row), `level` (the level of a
#' factor row, or the outcome category of a multinomial row) and
#' `.row_role` (`"coef"`, `"factor_header"`, `"level"`,
#' `"reference"`, `"fit_stat"`, ..., the roles of [as_structured()]),
#' then the printed columns under their names, numeric: the interval of
#' a coefficient is split into its two bounds (`"95% CI LL"`,
#' `"95% CI UL"`), a fit statistic sits in the first column of its
#' model, and a cell of events over a total (`n_events`) keeps the
#' events in its column and the total beside it (`"<column>: total"`). With
#' several models each column name starts with the model's label. The
#' note, as printed, is kept in `attr(, "note")`. `as_tibble()` returns
#' the same table as a tibble.
#'
#' `level` holds the level as the model names it, never the text the row
#' displays. An interaction that a factor enters, or that has several
#' rows (`poly(hp, 2):wt`), has the term as `variable` (`"hp:cyl"`) and
#' the coefficient name as `level` (`"hp:cyl8"`), under
#' `factor_layout = "flat"` too, where it has no header row; an
#' interaction of numeric variables (`"hp:wt"`) has the coefficient name
#' as `variable` and no `level`. The coefficient name of a row is so its
#' `level` in an interaction, its `variable` on a coefficient row, and its
#' `variable` followed by its `level` (`"cyl8"`) on a level row of a
#' factor under the default contrasts.
#'
#' For one row per coefficient with the broom names, use
#' `output = "long"` or [tidy.spicy_regression_table()].
#'
#' @param x A `spicy_regression_table` returned by
#'   [table_regression()].
#' @param row.names,optional Standard `as.data.frame()` arguments
#'   (currently ignored: the table's row layout is preserved).
#' @param ... Currently ignored.
#'
#' @return A plain `data.frame` (for `as.data.frame()`) or a
#'   `tbl_df` (for `as_tibble()`), identical to the
#'   `output = "data.frame"` of the same call.
#'
#' @seealso [tidy.spicy_regression_table()],
#'   [glance.spicy_regression_table()] for broom-canonical long
#'   views.
#'
#' @name as.data.frame.spicy_regression_table
#' @keywords internal
NULL

#' @rdname as.data.frame.spicy_regression_table
#' @exportS3Method base::as.data.frame
as.data.frame.spicy_regression_table <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  .reg_refuse_cut(x, "as.data.frame")
  .regression_data_frame(x)
}

#' @rdname as.data.frame.spicy_regression_table
#' @exportS3Method tibble::as_tibble
as_tibble.spicy_regression_table <- function(x, ...) {
  .reg_refuse_cut(x, "as_tibble")
  # tibble is a hard dependency (Imports), so no availability guard
  # is needed here -- `tibble::as_tibble()` resolves at install time.
  tibble::as_tibble(.regression_data_frame(x), ...)
}


# ---- Helpers -------------------------------------------------------------

# Have rows or columns been taken out of a regression table, or its rows
# reordered? `x[i, ]` and head() keep the number of a row as its name;
# `x[, j]` drops the typed view. dplyr::arrange() numbers the rows anew: the
# same labels are then in another order.
.reg_is_cut <- function(x) {
  body <- attr(x, "structured", exact = TRUE)$body
  if (
    !identical(as.character(row.names(x)), as.character(seq_len(NROW(body))))
  ) {
    return(TRUE)
  }
  labels <- as.character(body[[1L]])
  length(labels) > 0L &&
    !identical(x[[1L]], labels) &&
    identical(sort(x[[1L]]), sort(labels))
}

# `x` with its rules before the rows they opened, for the console: a rule
# whose rows are gone moves to the next row kept. Rows a verb numbered anew
# are found by their labels, in their order; a table in another order has
# no blocks to separate.
.reg_cut_rules <- function(x) {
  labels <- as.character(attr(x, "structured", exact = TRUE)$body[[1L]])
  if (length(labels) == 0L || !.reg_is_cut(x)) {
    return(x)
  }
  kept <- match(row.names(x), seq_along(labels))
  if (!identical(labels[kept], x[[1L]])) {
    kept <- Reduce(
      function(at, label) at + match(label, labels[seq_along(labels) > at]),
      x[[1L]],
      accumulate = TRUE,
      0L
    )[-1L]
  }
  in_order <- isFALSE(is.unsorted(kept))
  for (a in c("group_sep_rows", "section_sep_rows")) {
    at <- vapply(
      as.integer(attr(x, a, exact = TRUE)),
      function(s) match(TRUE, kept >= s),
      integer(1)
    )
    attr(x, a) <- unique(at[in_order & at %in% seq_len(nrow(x))[-1L]])
  }
  x
}

# Such a table prints what it has, but the attributes the methods read
# describe the whole one: `fun` would contradict what is shown, and stops.
.reg_refuse_cut <- function(x, fun, call = rlang::caller_env()) {
  if (.reg_is_cut(x)) {
    spicy_abort(
      c(
        sprintf("`%s()` needs the whole regression table.", fun),
        "x" = "Rows or columns of this table were removed or reordered after it was built.",
        "i" = sprintf("Call `%s()` on the table as it was built.", fun),
        "i" = "The `keep`, `drop`, `order` and `show_columns` arguments choose its rows and columns."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
}

# The displayed table as a data frame (decision 5 of the ADR of
# 2026-10-20), read off the typed view the engines render: numbers where
# the console prints strings, the interval already in two bounds, the
# rendering attributes left behind (`col_spec`, `structured`, ...: the
# data frames of the family carry the note alone).
#
# The label of a row's variable is the one the table displays: the
# `labels` entry of the term (or of the factor), or the block name of a
# subordinate block (thresholds, random effects), or the term itself.
.regression_data_frame <- function(x) {
  st <- as_structured(x)
  body <- st$body
  term_labels <- attr(x, "var_labels", exact = TRUE)
  vars <- unique(body[[".variable"]][!is.na(body[[".variable"]])])
  labels <- vapply(
    vars,
    function(v) {
      if (!is.null(term_labels) && v %in% names(term_labels)) {
        term_labels[[v]]
      } else {
        .reg_untick(.reg_block_label(v))
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
  names(labels) <- vars
  df <- .table_data_frame(
    st,
    labels,
    key = "level",
    parts = .regression_df_parts(st, attr(x, "spicy_long", exact = TRUE)),
    note = attr(x, "note", exact = TRUE)
  )
  # An interval of `ci_layout = "joined"` is one column of text, named as
  # in the console ("95% CI"), in the place of its two bounds: the cell
  # the table prints, NA where it prints none.
  df <- .regression_df_joined(df, st, x)
  # So is a cell that holds its estimate's SE or interval, named after
  # its header ("B [95% CI]"): its SE and its bounds leave the frame.
  df <- .regression_df_inline(df, st, x)
  # The bounds of an interval are named after the interval and the bound,
  # "95% CI LL", as in every other table of the family. The typed view
  # keeps its own sub-column grammar ("95% CI: LL"), part of the
  # `as_structured()` contract.
  for (nm in intersect(names(st$col_meta), names(df))) {
    role <- st$col_meta[[nm]]$ci_role
    suffix <- paste0(": ", role)
    if (
      length(role) == 1L &&
        role %in% c(.REG_CI_ROLE_LL, .REG_CI_ROLE_UL) &&
        endsWith(nm, suffix)
    ) {
      names(df)[names(df) == nm] <- paste(
        substr(nm, 1L, nchar(nm) - nchar(suffix)),
        role
      )
    }
  }
  # The text of `add_rows` is NA in the frame (its numbers are values):
  # the rows as given are here.
  attr(df, "add_rows") <- attr(x, "spicy_add_rows", exact = TRUE)
  df
}

# The intervals of `ci_layout = "joined"` in the data frame `df` read off
# the typed view `st` of table `x`: one text column each, in the place of
# the two bounds, with the cells the engines print
# (`.reg_ci_joined_cells()`). The bounds are formatted under the style the
# table was built with, `as.data.frame()` being callable after the call.
.regression_df_joined <- function(df, st, x) {
  joined <- Filter(function(p) identical(p$layout, "joined"), st$ci_pairs)
  if (length(joined) == 0L) {
    return(df)
  }
  pushed <- .style_restore(x)
  on.exit(.style_end(pushed), add = TRUE)
  shown <- names(.struct_display_body(st$body))
  for (p in joined) {
    ll <- shown[[p$cols[[1L]]]]
    ul <- shown[[p$cols[[2L]]]]
    status <- paste0(
      .struct_cell_status(st, ll),
      .struct_cell_status(st, ul)
    )
    cells <- .reg_ci_joined_cells(
      st$body,
      ll,
      ul,
      st$col_meta,
      status,
      p,
      st$format_spec$decimal_mark
    )
    df <- .insert_cols_after(df, stats::setNames(list(cells), p$name), ll)
    df[c(ll, ul)] <- NULL
  }
  df
}

# The cells that hold their estimate's SE or interval (`ci_layout` /
# `se_layout = "inline"`) in the data frame `df` read off the typed view
# `st` of table `x`: the estimate's column becomes text, the cells the
# engines print ("0.52 (0.11) [0.30, 0.74]", a fit statistic's number),
# NA where they print none or a dash, and takes the name of the cell; its
# SE and bounds leave the frame. Under "below", the estimate's column keeps
# its name and becomes text likewise, its rows below holding the SE
# between parentheses and the interval.
.regression_df_inline <- function(df, st, x) {
  # The rows below an estimate (`se_layout` / `ci_layout = "below"`) keep
  # its variable and level, with no label; their `.row_role` tells them
  # from the rows of the estimates.
  below_rows <- st$body[[".row_role"]] %in% .REG_BELOW_ROLES
  df$label[below_rows] <- ""
  anchors <- Filter(
    function(nm) {
      !is.null(st$col_meta[[nm]]$in_cell) || !is.null(st$col_meta[[nm]]$below)
    },
    intersect(names(st$col_meta), names(df))
  )
  if (length(anchors) == 0L) {
    return(df)
  }
  pushed <- .style_restore(x)
  on.exit(.style_end(pushed), add = TRUE)
  v <- .reg_engine_view(st)
  txt <- .format_structured_to_string_body(v)
  for (nm in anchors) {
    m <- st$col_meta[[nm]]
    cells <- txt[[nm]]
    cells[!nzchar(cells) | nzchar(.struct_cell_status(v, nm))] <- NA_character_
    df[[nm]] <- cells
    if (!is.null(m$in_cell)) {
      names(df)[names(df) == nm] <- m$in_cell$name
    }
    df[intersect(
      c(m$in_cell$se, m$in_cell$ci, m$below$se, m$below$ci),
      names(df)
    )] <- NULL
  }
  df
}

# The cells of the typed view that print two numbers: the `n_events`
# column holds the events and displays "events/total". Its total travels
# beside it as `"<column>: total"`, the sub-column grammar of the typed view
# ("95% CI: LL"). Read off the long frame -- the model of the column, the
# term (or the factor and its level) of the row -- never parsed back from
# the displayed string.
.regression_df_parts <- function(st, long) {
  body <- st$body
  parts <- list()
  if (is.null(long) || nrow(long) == 0L) {
    return(parts)
  }
  for (nm in .struct_value_cols(body)) {
    meta <- st$col_meta[[nm]]
    if (!identical(meta$token, "n_events")) {
      next
    }
    total <- rep(NA_real_, nrow(body))
    sub <- long[long$model_id == meta$model_id, , drop = FALSE]
    for (i in which(!is.na(body[[nm]]))) {
      v <- body[[".variable"]][[i]]
      lvl <- body[[".level"]][[i]]
      hit <- if (!is.na(lvl)) {
        which(sub$factor_term %in% v & sub$factor_level %in% lvl)
      } else {
        which(sub$term %in% v)
      }
      if (length(hit)) {
        total[[i]] <- as.numeric(sub$events_n[hit[[1L]]])
      }
    }
    parts[[nm]] <- stats::setNames(list(total), paste0(nm, ": total"))
  }
  parts
}

maybe_as_tibble <- function(df) {
  # tibble is a hard dependency (Imports); the `maybe_` prefix is
  # historical and kept for call-site readability -- the function
  # always returns a tbl_df.
  tibble::as_tibble(df)
}

empty_tidy_long <- function() {
  data.frame(
    model_id = character(0),
    outcome = character(0),
    outcome_level = character(0),
    term = character(0),
    estimate_type = character(0),
    estimate = numeric(0),
    std.error = numeric(0),
    conf.low = numeric(0),
    conf.high = numeric(0),
    statistic = numeric(0),
    df = numeric(0),
    df.residual = numeric(0),
    p.value = numeric(0),
    test_type = character(0),
    is_intercept = logical(0),
    factor_term = character(0),
    factor_level = character(0),
    partial_type = character(0),
    exponentiated = logical(0),
    stringsAsFactors = FALSE
  )
}

# The `exponentiated` column of tidy() and of the long output: TRUE on the
# rows whose estimate and interval are exponentiated, FALSE elsewhere, and
# on every row of a long frame that does not carry it.
.reg_long_exponentiated <- function(long) {
  if (is.null(long$exponentiated)) {
    return(rep(FALSE, nrow(long)))
  }
  long$exponentiated %in% TRUE
}

empty_glance <- function() {
  out <- data.frame(
    model_id = character(0),
    outcome = character(0),
    nobs = integer(0),
    weighted_nobs = numeric(0),
    r.squared = numeric(0),
    adj.r.squared = numeric(0),
    omega2 = numeric(0),
    sigma = numeric(0),
    rmse = numeric(0),
    f2 = numeric(0),
    AIC = numeric(0),
    AICc = numeric(0),
    BIC = numeric(0),
    deviance = numeric(0),
    df.residual = numeric(0),
    logLik = numeric(0),
    concordance = numeric(0),
    std.error.concordance = numeric(0),
    stringsAsFactors = FALSE
  )
  for (nm in names(.GLANCE_MORE_COLS)) {
    out[[nm]] <- numeric(0)
  }
  out
}
