# Bivariate-layout rendering for table_continuous_lm() (one outcome x one
# predictor): build raw / display data frames and export to all 8 output
# formats.

# ---- frozen column keys ----------------------------------------------------
# The column NAME is a contract: it is what `output = "data.frame"`
# publishes, what the flextable `col_keys` / gt column ids / the gt CSS
# selector address, and what `as_structured()` indexes `col_meta` by. It
# is frozen English and is NEVER read from the registry. The header a
# reader sees is a separate layer (see `.lm_column_spec()`).
.LM_KEY_VARIABLE <- "Variable"
.LM_KEY_B <- "B"
.LM_KEY_P <- "p"
.LM_KEY_N <- "n"
.LM_KEY_WEIGHTED_N <- "Weighted n"
# The two snake_case columns of the raw frame: they have no display twin
# and never reach a header. Their names are the LONG output's names,
# derived from the frozen `es_ci` token (decision 26): one quantity, one
# name, in both raw shapes. The snake_case itself stays the documented
# signal "raw column without a displayed mirror".
.LM_KEY_ES_CI_LL <- "es_ci_lower"
.LM_KEY_ES_CI_UL <- "es_ci_upper"
# The bare bound keys the exporters use: `rename_ci_cols_lm()` turns
# "95% CI LL" into "LL" because the engines carry the coverage in the
# spanner above the pair.
.LM_KEY_CI_LL <- "LL"
.LM_KEY_CI_UL <- "UL"
# The interval word INSIDE a column key ("95% CI LL"). Deliberately not
# the header key `header_ci_label_confidence`: a translated header must
# never move a public column name. The two are pinned equal in English
# by test-i18n.R.
.LM_KEY_CI <- "CI"
# The glyph the marginal-mean keys open with ("M (Female)"), which also
# keys the label of the spanner over those columns, then the key of the
# contrast column: the increment glyph alone, as its header reads since
# the order of the subtraction moved to the note.
.LM_KEY_MEAN <- "M"
.LM_KEY_DELTA <- "\u0394"
# The frozen glyph of each global test, keyed by `test_type`. The KEY
# table of `.lm_test_render()`.
.LM_TEST_GLYPHS <- c(
  z = "z",
  chi2 = "\u03C7\u00B2",
  t = "t",
  F = "F"
)

# The coverage percentage as it enters a frozen column key ("95%"). Four
# sites built this string independently (both frames, the exporter, the
# typed view); they now share one.
.lm_ci_pct <- function(ci_level) paste0(.ci_pct_str(ci_level), "%")

# The two interval-bound column keys ("95% CI LL" / "95% CI UL").
.lm_key_ci_ll <- function(ci_pct) {
  paste0(ci_pct, " ", .LM_KEY_CI, " ", .LM_KEY_CI_LL)
}
.lm_key_ci_ul <- function(ci_pct) {
  paste0(ci_pct, " ", .LM_KEY_CI, " ", .LM_KEY_CI_UL)
}

# The column key of one `by` level's marginal mean ("M (Female)"). The
# level is DATA; it travels in `col_meta$level` so a consumer never
# parses the key back. The key spells the two levels of the header, the
# spanner and the head, in one name, as the bounds of an interval do
# ("95% CI LL"): a data frame has one row of names. Vectorized over
# `level`.
.lm_key_emmean <- function(level) {
  paste0(.LM_KEY_MEAN, " (", level, ")")
}

# The columns the count / p-value alignment rule right-aligns. One rule,
# two engines (tinytable's default arm and Excel), compared KEY against
# key -- the same convention `table_continuous()` applies.
.lm_right_cols <- function(col_keys) {
  which(col_keys %in% c(.LM_KEY_N, .LM_KEY_WEIGHTED_N, .LM_KEY_P))
}

# The gt spanner ids of a set of columns, NAMED by their column key.
# Generated from the frozen KEYS, never from the labels, and read from
# this one vector by both the site that creates the spanners and the
# site that styles one, so an id can never be typed out a second time
# and drift.
#
# `make.names()` is lossy -- "M (a b)" and "M (a.b)" both become
# "M..a.b.", and so do "M (R²)" and "M (R³)" -- and gt aborts on a
# duplicate spanner id, taking the whole table down. `make.unique()`
# breaks the tie; it leaves a set with no collision exactly as it was.
#
# `make.unique()` cannot save a set whose KEYS already repeat: the two
# entries would then share a name, `span_ids[[key]]` would return the
# same id twice, and gt's duplicate-id abort would be back. The keys are
# built from `by` levels, which are unique factor levels, so this cannot
# happen today -- but the caller reads the result BY NAME, and a name
# that resolves to two things is the failure this helper exists to
# prevent. Refuse here rather than let gt refuse the table.
.lm_spanner_ids <- function(keys) {
  if (anyDuplicated(keys)) {
    spicy_abort(
      sprintf(
        "Spanner keys must be unique; %s repeats.",
        .quote_val(keys[anyDuplicated(keys)])
      ),
      class = "spicy_internal_invariant"
    )
  }
  stats::setNames(
    make.unique(paste0("spn_", make.names(keys)), sep = "_"),
    keys
  )
}

# ---- the label layer -------------------------------------------------------
# The twin of every key builder above. Same shape, same punctuation, the
# words read from the registry. Resolved in a function BODY, never in a
# top-level constant: a constant would read the registry once at build
# time and no translation could ever move it.

# The interval HEADER a reader sees ("95% CI"). Same template the
# regression, categorical and continuous families use, so the coverage /
# word order is translatable in one move.
#
# The percentage comes from `.ci_pct_display()`, the display twin of
# the `.ci_pct_str()` the column key uses -- key and header cannot
# disagree about the coverage they announce, and the header's decimal
# point follows `decimal_mark` (decision 27) while the key's stays a
# period.
.lm_ci_label <- function(ci_level, decimal_mark = ".") {
  spicy_fmt(
    "header_ci_spanner",
    .ci_pct_display(ci_level, decimal_mark),
    spicy_str("header_ci_label_confidence")
  )
}

# The headers of a categorical `by` are decked (APA 7, section 7.12): the
# mean glyph (`header_mean`) spans the marginal-mean columns, each headed
# by its level alone, DATA; the contrast is headed by the increment glyph
# alone (`symbol_delta`), and the note states the order of its
# subtraction (`.tclm_delta_note()`). A level that wraps then wraps in its
# own column, where "M (level)" and "Delta (B - A)" made every one of
# these columns as wide as its whole header.

# The glyph table of `.lm_test_render()`'s label twin.
.lm_test_glyph_labels <- function() {
  c(
    z = spicy_str("symbol_z"),
    chi2 = spicy_str("symbol_chi_sq"),
    t = spicy_str("symbol_t"),
    F = spicy_str("symbol_f")
  )
}

# The header of the test statistic. One format body with
# `get_test_header_lm()`, two glyph tables.
.lm_test_label <- function(block, show_statistic = TRUE, exact = TRUE) {
  .lm_test_render(
    .lm_test_parts(block, show_statistic, exact),
    .lm_test_glyph_labels()
  )
}

# The header of the goodness-of-fit column. An unknown token passes
# through unchanged, exactly as its key twin does.
.lm_r2_label <- function(r2_type = "r2") {
  switch(
    r2_type,
    r2 = spicy_str("symbol_r2"),
    adj_r2 = spicy_str("header_lm_adj_r2"),
    r2_type
  )
}

# The header of the effect-size column, same pass-through default.
.lm_es_label <- function(effect_size = "f2") {
  switch(
    effect_size,
    f2 = spicy_str("symbol_f2_partial"),
    cohens_d = spicy_str("symbol_cohens_d"),
    hedges_g = spicy_str("symbol_hedges_g"),
    omega2 = spicy_str("symbol_omega_sq_partial"),
    effect_size
  )
}

# ---- the column spec -------------------------------------------------------
# The ordered columns of one bivariate linear-model table: one entry per
# column, carrying the frozen KEY, the LABEL a reader sees and the
# semantic TOKEN. Built ONCE per table and read by the raw frame, the
# display frame, the typed view and the six exporters, so no consumer
# re-derives a column name: the four header generators used to be called
# 3, 4, 5 and 5 times per table, and the marginal-mean key was retyped
# at five sites.
#
# `raw_only` marks the two effect-size interval columns: they exist in
# `output = "data.frame"` and nowhere else, so they never reach a header.
# `contrast = "none"` leaves out the contrast of a two-level `by` and its
# interval, which would otherwise be columns with no value. A mean
# carries `spanner_label`, the glyph its level is headed under, and the
# contrast `contrast`, its two levels in the order of the subtraction.
.lm_column_spec <- function(
  x,
  ci_level = 0.95,
  show_statistic = TRUE,
  show_p_value = TRUE,
  show_n = TRUE,
  show_weighted_n = FALSE,
  effect_size = "none",
  effect_size_ci = FALSE,
  r2_type = "r2",
  ci = TRUE,
  decimal_mark = ".",
  contrast = attr(x, "contrast", exact = TRUE) %||% "auto"
) {
  vars <- unique(x$variable)
  first_block <- x[x$variable == vars[1], , drop = FALSE]
  by_type <- unique(first_block$predictor_type)[1]
  ci_pct <- .lm_ci_pct(ci_level)
  ci_hdr <- .lm_ci_label(ci_level, decimal_mark)
  include_es <- !identical(effect_size, "none")
  include_r2 <- !identical(r2_type, "none")

  spec <- list()
  add <- function(key, label, token, ...) {
    spec[[length(spec) + 1L]] <<- c(
      list(key = key, label = label, token = token),
      list(...)
    )
  }
  add(.LM_KEY_VARIABLE, spicy_str("header_variable"), "variable")

  add_bounds <- function() {
    ll_key <- .lm_key_ci_ll(ci_pct)
    ul_key <- .lm_key_ci_ul(ci_pct)
    ll_lab <- spicy_str("header_ci_ll")
    ul_lab <- spicy_str("header_ci_ul")
    add(
      ll_key,
      spicy_fmt("header_ci_bound", ci_hdr, ll_lab),
      "ci",
      ci_role = .LM_KEY_CI_LL,
      short_label = ll_lab,
      ci_pair = ul_key,
      ci_label = ci_hdr
    )
    add(
      ul_key,
      spicy_fmt("header_ci_bound", ci_hdr, ul_lab),
      "ci",
      ci_role = .LM_KEY_CI_UL,
      short_label = ul_lab,
      ci_pair = ll_key,
      ci_label = ci_hdr
    )
  }

  if (identical(by_type, "categorical")) {
    # Each mean is headed by its level, under `spanner_label`, with its n
    # under `spicy_style(sample_size = "header")` (`attr(, "header_n")`).
    mean_hdr <- .style_header("header_mean")
    header_n <- attr(x, "header_n", exact = TRUE)
    for (lev in first_block$level) {
      add(
        .lm_key_emmean(lev),
        .sample_size_header_label(lev, lev, header_n),
        "emmean",
        level = lev,
        # The header of the typed view, which carries no n, as in the
        # categorical tables.
        typed_label = lev,
        spanner_label = mean_hdr
      )
    }
    if (nrow(first_block) == 2L && !identical(contrast, "none")) {
      # `contrast`: the two levels in the order the subtraction reads,
      # which the note states (`.tclm_delta_note()`).
      add(
        .LM_KEY_DELTA,
        spicy_str("symbol_delta"),
        "delta",
        contrast = c(first_block$level[2L], first_block$level[1L])
      )
      if (isTRUE(ci)) {
        add_bounds()
      }
    }
  } else {
    add(.LM_KEY_B, spicy_str("header_b"), "b")
    if (isTRUE(ci)) {
      add_bounds()
    }
  }

  test_key <- get_test_header_lm(x, show_statistic, exact = TRUE)
  if (!is.null(test_key)) {
    add(
      test_key,
      .lm_test_label(x, show_statistic, exact = TRUE),
      "statistic"
    )
  }
  if (show_p_value) {
    add(.LM_KEY_P, spicy_str("header_p"), "p")
  }
  if (include_r2) {
    add(format_r2_header_lm(r2_type), .lm_r2_label(r2_type), "r2")
  }
  if (include_es) {
    # With its interval the cell reads "0.14 [0.02, 0.25]": the header
    # states the level ("d [95% CI]"), as the headers of the contrast's
    # bounds do. The KEY stays the measure's: in `output = "data.frame"`
    # the column holds the estimate alone, its bounds beside it.
    es_label <- .lm_es_label(effect_size)
    if (isTRUE(effect_size_ci)) {
      es_label <- spicy_fmt("header_estimate_ci", es_label, ci_hdr)
    }
    add(
      format_effect_size_header_lm(effect_size),
      es_label,
      "es",
      effect_size = effect_size
    )
    if (isTRUE(effect_size_ci)) {
      # No display twin: an internal identifier published in the wide
      # contract. Its own key IS its label -- there is no header to
      # translate.
      add(.LM_KEY_ES_CI_LL, .LM_KEY_ES_CI_LL, "es_ci", raw_only = TRUE)
      add(.LM_KEY_ES_CI_UL, .LM_KEY_ES_CI_UL, "es_ci", raw_only = TRUE)
    }
  }
  if (show_n) {
    add(.LM_KEY_N, spicy_str("header_n_lower"), "n")
  }
  if (show_weighted_n) {
    add(.LM_KEY_WEIGHTED_N, spicy_str("header_weighted_n"), "weighted_n")
  }
  spec
}

# The frozen keys of a spec, in column order.
.lm_spec_keys <- function(spec) {
  vapply(spec, function(e) e$key, character(1))
}

# The headers of a spec as one vector NAMED by frozen key -- the carrier
# every engine reads, since `col_meta` reaches only the default output.
# Each interval bound appears twice: under its full key and under the
# short key `rename_ci_cols_lm()` leaves behind. The spanner over the
# marginal means comes under the key of its glyph, `.LM_KEY_MEAN`.
.lm_spec_labels <- function(spec) {
  labels <- vapply(spec, function(e) e$label, character(1))
  names(labels) <- .lm_spec_keys(spec)
  for (e in spec) {
    if (!is.null(e$ci_role)) {
      labels[[e$ci_role]] <- e$short_label
    }
    if (!is.null(e$spanner_label)) {
      labels[[.LM_KEY_MEAN]] <- e$spanner_label
    }
  }
  labels
}

# The keys of the marginal-mean columns, the columns the mean's spanner
# covers, in column order (empty for a numeric `by`).
.lm_spec_mean_keys <- function(spec) {
  is_mean <- vapply(spec, function(e) identical(e$token, "emmean"), logical(1))
  .lm_spec_keys(spec)[is_mean]
}

# The key of the single column carrying `token`, or NULL when the table
# has none.
.lm_spec_key <- function(spec, token) {
  for (e in spec) {
    if (identical(e$token, token)) {
      return(e$key)
    }
  }
  NULL
}

# Resolve frozen column keys to the headers a reader sees. An unknown
# key returns itself, and `NULL` labels are the identity: the exporter
# is also reached with hand-built frames carrying columns no spec can
# produce. The result has the length of its input by construction, so
# no consumer needs a shape guard.
.lm_labels <- function(col_keys, labels = NULL) {
  if (is.null(labels)) {
    return(col_keys)
  }
  out <- unname(labels[col_keys])
  miss <- is.na(out)
  out[miss] <- col_keys[miss]
  out
}

build_wide_raw_continuous_lm <- function(
  x,
  show_statistic = TRUE,
  show_p_value = TRUE,
  show_n = TRUE,
  show_weighted_n = FALSE,
  effect_size = "none",
  effect_size_ci = FALSE,
  r2_type = "r2",
  ci = TRUE,
  ci_level = 0.95,
  spec = NULL
) {
  vars <- unique(x$variable)
  first_block <- x[x$variable == vars[1], , drop = FALSE]
  by_type <- unique(first_block$predictor_type)[1]
  ci_pct <- .lm_ci_pct(ci_level)
  ci_ll_name <- .lm_key_ci_ll(ci_pct)
  ci_ul_name <- .lm_key_ci_ul(ci_pct)
  include_es <- !identical(effect_size, "none")
  include_es_ci <- include_es && isTRUE(effect_size_ci)
  include_r2 <- !identical(r2_type, "none")
  # `spec` is normally computed once by `table_continuous_lm()` and
  # shared with the display frame, the typed view and the exporters;
  # absent, it is derived here from the very same arguments.
  spec <- spec %||%
    .lm_column_spec(
      x,
      ci_level = ci_level,
      show_statistic = show_statistic,
      show_p_value = show_p_value,
      show_n = show_n,
      show_weighted_n = show_weighted_n,
      effect_size = effect_size,
      effect_size_ci = effect_size_ci,
      r2_type = r2_type,
      ci = ci
    )
  test_header <- .lm_spec_key(spec, "statistic")
  r2_header <- .lm_spec_key(spec, "r2")
  es_header <- .lm_spec_key(spec, "es")
  delta_name <- .lm_spec_key(spec, "delta")

  out <- data.frame(
    Variable = vapply(
      vars,
      function(v) x$label[match(v, x$variable)],
      character(1)
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  # The column set and its ORDER come from the spec, so the raw frame,
  # the display frame and the typed view cannot disagree about either.
  for (ent in spec) {
    if (identical(ent$key, .LM_KEY_VARIABLE)) {
      next
    }
    out[[ent$key]] <- if (identical(ent$token, "n")) NA_integer_ else NA_real_
  }

  for (i in seq_along(vars)) {
    block <- x[x$variable == vars[i], , drop = FALSE]
    test_row <- get_test_row_index_lm(block)

    if (identical(by_type, "categorical")) {
      for (j in seq_len(nrow(block))) {
        # `[<-` on an absent name ADDS a column. The level comes from
        # THIS block while the columns were created from `first_block`,
        # so the two must agree -- they do, because `by_levels` is
        # captured before the per-outcome complete-case filtering.
        out[i, .lm_key_emmean(block$level[j])] <- block$emmean[j]
      }
      # No contrast column under `contrast = "none"`: nothing to fill.
      if (nrow(block) == 2L && !is.null(delta_name)) {
        out[[delta_name]][i] <- block$estimate[test_row]
        if (isTRUE(ci)) {
          out[[ci_ll_name]][i] <- block$estimate_ci_lower[test_row]
          out[[ci_ul_name]][i] <- block$estimate_ci_upper[test_row]
        }
      }
    } else {
      out[[.LM_KEY_B]][i] <- block$estimate[1]
      if (isTRUE(ci)) {
        out[[ci_ll_name]][i] <- block$estimate_ci_lower[1]
        out[[ci_ul_name]][i] <- block$estimate_ci_upper[1]
      }
    }

    if (!is.null(test_header)) {
      out[[test_header]][i] <- block$statistic[test_row]
    }
    if (show_p_value) {
      out[[.LM_KEY_P]][i] <- block$p.value[test_row]
    }
    if (include_r2) {
      out[[r2_header]][i] <- get_r2_value_lm(block, r2_type)
    }
    if (include_es) {
      out[[es_header]][i] <- block$es_value[1]
      if (include_es_ci) {
        out[[.LM_KEY_ES_CI_LL]][i] <- block$es_ci_lower[1]
        out[[.LM_KEY_ES_CI_UL]][i] <- block$es_ci_upper[1]
      }
    }
    if (show_n) {
      out[[.LM_KEY_N]][i] <- block$n[1]
    }
    if (show_weighted_n) {
      out[[.LM_KEY_WEIGHTED_N]][i] <- block$weighted_n[1]
    }
  }

  out
}

build_wide_display_df_continuous_lm <- function(
  x,
  digits = 2L,
  decimal_mark = ".",
  ci_level = 0.95,
  show_statistic = TRUE,
  show_p_value = TRUE,
  show_n = TRUE,
  show_weighted_n = FALSE,
  effect_size = "none",
  effect_size_ci = FALSE,
  r2_type = "r2",
  ci = TRUE,
  fit_digits = 2L,
  effect_size_digits = 2L,
  p_digits = 3L,
  spec = NULL,
  digits_by_var = NULL
) {
  vars <- unique(x$variable)
  by_type <- unique(x[x$variable == vars[1], , drop = FALSE]$predictor_type)[1]
  ci_pct <- .lm_ci_pct(ci_level)
  ci_ll_name <- .lm_key_ci_ll(ci_pct)
  ci_ul_name <- .lm_key_ci_ul(ci_pct)
  include_es <- !identical(effect_size, "none")
  include_es_ci <- include_es && isTRUE(effect_size_ci)
  include_r2 <- !identical(r2_type, "none")
  # See the raw builder: one spec per table, computed upstream when
  # there is one.
  spec <- spec %||%
    .lm_column_spec(
      x,
      ci_level = ci_level,
      show_statistic = show_statistic,
      show_p_value = show_p_value,
      show_n = show_n,
      show_weighted_n = show_weighted_n,
      effect_size = effect_size,
      effect_size_ci = effect_size_ci,
      r2_type = r2_type,
      ci = ci,
      decimal_mark = decimal_mark
    )
  test_header <- .lm_spec_key(spec, "statistic")
  r2_header <- .lm_spec_key(spec, "r2")
  es_header <- .lm_spec_key(spec, "es")
  delta_name <- .lm_spec_key(spec, "delta")

  out <- data.frame(
    Variable = vapply(
      vars,
      function(v) x$label[match(v, x$variable)],
      character(1)
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  # Same spec, same order as the raw frame, minus the two raw-only
  # effect-size bounds, which have no displayed twin.
  for (ent in spec) {
    if (identical(ent$key, .LM_KEY_VARIABLE) || isTRUE(ent$raw_only)) {
      next
    }
    out[[ent$key]] <- ""
  }

  # The levels in which each outcome has no data (`table_continuous_lm()`
  # stores them): their mean, and the contrast that involves one, show
  # the undefined mark rather than a blank -- the cell applies, there is
  # no observation to fill it. Under `contrast = "none"` the contrast
  # column is empty on every row, and stays so.
  no_data_levels <- attr(x, "no_data_levels", exact = TRUE)
  mark <- spicy_str("cell_undefined")
  contrast_shown <- !identical(attr(x, "contrast", exact = TRUE), "none")

  for (i in seq_along(vars)) {
    block <- x[x$variable == vars[i], , drop = FALSE]
    test_row <- get_test_row_index_lm(block)
    no_data <- block$level %in% no_data_levels[[vars[i]]]
    # The decimals of the numbers on the outcome's scale: its own under a
    # named `digits`. The test statistic and the weighted n keep the
    # table's.
    d_var <- if (is.null(digits_by_var)) digits else digits_by_var[[vars[i]]]
    if (identical(by_type, "categorical")) {
      for (j in seq_len(nrow(block))) {
        # See the raw builder: `[<-` on an absent name would ADD a
        # column, so this block's levels must match `first_block`'s.
        out[i, .lm_key_emmean(block$level[j])] <- if (no_data[j]) {
          mark
        } else {
          format_number(block$emmean[j], d_var, decimal_mark)
        }
      }
      # See the raw builder: no contrast column, nothing to fill.
      if (nrow(block) == 2L && !is.null(delta_name)) {
        out[[delta_name]][i] <- format_number(
          block$estimate[test_row],
          d_var,
          decimal_mark
        )
        if (isTRUE(ci)) {
          out[[ci_ll_name]][i] <- format_number(
            block$estimate_ci_lower[test_row],
            d_var,
            decimal_mark,
            signed_zero = TRUE
          )
          out[[ci_ul_name]][i] <- format_number(
            block$estimate_ci_upper[test_row],
            d_var,
            decimal_mark,
            signed_zero = TRUE
          )
        }
        if (any(no_data) && contrast_shown) {
          out[[delta_name]][i] <- mark
          if (isTRUE(ci)) {
            out[[ci_ll_name]][i] <- mark
            out[[ci_ul_name]][i] <- mark
          }
        }
      }
    } else {
      out[[.LM_KEY_B]][i] <- format_number(
        block$estimate[1],
        d_var,
        decimal_mark
      )
      if (isTRUE(ci)) {
        out[[ci_ll_name]][i] <- format_number(
          block$estimate_ci_lower[1],
          d_var,
          decimal_mark,
          signed_zero = TRUE
        )
        out[[ci_ul_name]][i] <- format_number(
          block$estimate_ci_upper[1],
          d_var,
          decimal_mark,
          signed_zero = TRUE
        )
      }
    }

    if (!is.null(test_header)) {
      out[[test_header]][i] <- format_number(
        block$statistic[test_row],
        digits,
        decimal_mark
      )
    }
    if (show_p_value) {
      out[[.LM_KEY_P]][i] <- format_p_value(
        block$p.value[test_row],
        decimal_mark,
        digits = p_digits
      )
    }
    if (include_es) {
      es_str <- format_number(
        block$es_value[1],
        effect_size_digits,
        decimal_mark
      )
      if (include_es_ci) {
        es_lo <- format_number(
          block$es_ci_lower[1],
          effect_size_digits,
          decimal_mark,
          signed_zero = TRUE
        )
        es_hi <- format_number(
          block$es_ci_upper[1],
          effect_size_digits,
          decimal_mark,
          signed_zero = TRUE
        )
        if (nzchar(es_str) && nzchar(es_lo) && nzchar(es_hi)) {
          sep <- .ci_sep_between(
            ci_bracket_separator(decimal_mark),
            es_lo,
            es_hi
          )
          br <- .style_ci_brackets()
          es_str <- paste0(es_str, " ", br[[1L]], es_lo, sep, es_hi, br[[2L]])
        }
      }
      out[[es_header]][i] <- es_str
    }
    if (include_r2) {
      out[[r2_header]][i] <- format_number(
        get_r2_value_lm(block, r2_type),
        fit_digits,
        decimal_mark
      )
    }
    if (show_n) {
      out[[.LM_KEY_N]][i] <- .fmt_count(block$n[1])
    }
    if (show_weighted_n) {
      out[[.LM_KEY_WEIGHTED_N]][i] <- .fmt_count(
        block$weighted_n[1],
        digits,
        decimal_mark
      )
    }
  }

  # Every cell of an outcome's row applies to it, so a cell with no value
  # is undefined, never a blank: a model that could not be fit, a
  # saturated fit, an outcome with no variance, a non-finite effect size.
  for (nm in setdiff(names(out), .LM_KEY_VARIABLE)) {
    out[[nm]][!nzchar(out[[nm]])] <- mark
  }
  out
}

export_continuous_lm_table <- function(
  display_df,
  output,
  ci_level,
  align = "decimal",
  decimal_mark = ".",
  excel_path,
  excel_sheet,
  excel_append = FALSE,
  clipboard_delim,
  word_path,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  note = NULL,
  title = NULL,
  labels = NULL,
  mean_keys = NULL,
  # The typed view of the same rows: the full-precision values of the
  # number cells of the Excel sheet (`.xl_body()`).
  structured = NULL,
  call = rlang::caller_env()
) {
  # The file is checked before any engine runs, and the errors name the
  # table function the user called.
  if (identical(output, "excel")) {
    .check_output_path(excel_path, output, call = call)
    validate_logical_scalar(excel_append, "excel_append", call = call)
  }
  if (identical(output, "word")) {
    .check_output_path(word_path, output, call = call)
    validate_logical_scalar(word_append, "word_append", call = call)
  }
  ci_pct <- .lm_ci_pct(ci_level)
  ci_ll <- .lm_key_ci_ll(ci_pct)
  ci_ul <- .lm_key_ci_ul(ci_pct)
  # The headers, keyed by frozen column key. `col_meta$display_label`
  # cannot serve here: the typed view is built only for the default
  # output, and this function receives the display frame alone. NULL
  # (a frame nobody's spec produced) is the identity.
  lab <- function(keys) .lm_labels(keys, labels)
  ci_spanner_label <- .lm_ci_label(ci_level, decimal_mark)
  # Membership, not a flag from upstream: the exporter is also reached
  # with a hand-built frame that carries no interval at all.
  has_ci <- all(c(ci_ll, ci_ul) %in% names(display_df))
  # The marginal means (`.lm_spec_mean_keys()`) sit under the mean's
  # spanner, each headed by its level, the way the bounds sit under the
  # interval's. Either spanner sets the header on two rows; a column
  # under none is headed on the first, its cell of the second blank. A
  # glyph emptied through `options(spicy.labels)` sets no spanner: the
  # levels then head their means as any other column.
  mean_spanner_label <- lab(.LM_KEY_MEAN)
  mean_keys <- if (nzchar(mean_spanner_label)) {
    intersect(mean_keys, names(display_df))
  }
  has_mean <- length(mean_keys) > 0L
  decked <- has_ci || has_mean

  # For engines without native decimal alignment (flextable, word),
  # pre-pad numeric cells with leading/trailing spaces so decimal
  # points line up vertically. gt and tinytable have native
  # decimal alignment and are handled with their own API. Excel keeps
  # the engine-default alignment (proportional fonts make cell-string
  # padding unreliable; native decimal alignment in Excel would
  # require writing raw numbers + a number format).
  use_decimal <- identical(align, "decimal")
  # gt and tinytable join the padding engines. Their native
  # decimal primitives (`gt::cols_align_decimal()`,
  # `tinytable::style_tt(align = "d")`) do not produce visually
  # centered decimal alignment:
  #   * gt renders as right-anchored with the decimal point at
  #     a column-internal right boundary;
  #   * tinytable centers each cell on its OWN value, ignoring
  #     other cells -- so decimals do not coincide across rows.
  # Same single-font decimal-anchored convention as
  # table_regression() (regression_dispatch.R:639-661 for gt and
  # the tinytable handler nearby): pad cells to uniform width
  # upstream, center them downstream, decimals coincide because
  # every cell has the same character width on each side of the
  # dot.
  # The clipboard is deliberately absent from the padding engines:
  # its payload is parsed, not read at a fixed width, and the U+2007
  # pad character is not whitespace to a parser (a padded number
  # pastes as text beside an unpadded number).
  needs_padding_engine <- output %in%
    c("flextable", "word", "gt", "tinytable")
  # The padding then becomes phantoms of the characters it stands for,
  # as in a panel of `table_stack()` (`.desc_cell_marks()`,
  # R/cells_rich.R): each engine writes them in its markup, flextable as
  # figure spaces, Word on a decimal tab stop. The groups of cells serve
  # the Word tab stops only, and stay off the frame the engines read.
  cell_groups <- NULL
  if (use_decimal && needs_padding_engine) {
    # Pad with U+2007 FIGURE SPACE so the padding survives HTML
    # whitespace collapsing and markdown-table cell-edge trimming.
    # Same convention as `.pad_for_decimal_align()` in
    # `table_regression()`.
    numeric_cols <- setdiff(seq_along(display_df), 1L)
    for (j in numeric_cols) {
      display_df[[j]] <- decimal_align_strings(
        display_df[[j]],
        decimal_mark = decimal_mark,
        pad_char = "\u2007"
      )
    }
    display_df <- .desc_cell_marks(display_df, numeric_cols)
    cell_groups <- attr(display_df, "spicy_cell_groups")
    attr(display_df, "spicy_cell_groups") <- NULL
  }

  if (identical(output, "tinytable")) {
    .spicy_require("tinytable", "`output = \"tinytable\"`", call = call)
    old_tt_opt <- getOption("tinytable_print_output")
    options(tinytable_print_output = "html")
    on.exit(options(tinytable_print_output = old_tt_opt), add = TRUE)

    display_df <- rename_ci_cols_lm(display_df, ci_ll, ci_ul)
    col_keys <- names(display_df)
    nc <- length(col_keys)
    ll_pos <- if (has_ci) which(col_keys == .LM_KEY_CI_LL) else integer(0)
    ul_pos <- if (has_ci) which(col_keys == .LM_KEY_CI_UL) else integer(0)
    mean_pos <- which(col_keys %in% mean_keys)

    # The labels are the column names, at the bottom of the header (a
    # label of one line sits on the line of the means and of LL / UL);
    # the spanner row above carries the mean and CI spanners only.
    sub_labels <- lab(col_keys)
    if (decked && has_ci) {
      sub_labels[ll_pos] <- lab(.LM_KEY_CI_LL)
      sub_labels[ul_pos] <- lab(.LM_KEY_CI_UL)
    }
    colnames(display_df) <- sub_labels
    top_i <- if (decked) -1 else 0

    # `tinytable::group_tt(j = )` wants the printed spanner text as the
    # NAME of the list, so a name here IS an index: two columns whose
    # headers read the same would merge and one would vanish from the
    # header. Inherent to the upstream API, not a choice made here.
    gspec <- list()
    if (has_mean) {
      gspec[[mean_spanner_label]] <- mean_pos
    }
    if (has_ci) {
      gspec[[ci_spanner_label]] <- c(ll_pos, ul_pos)
    }

    # The note is set for each output, HTML included, by the finalizer
    # of `.spicy_tt_bare()` (R/tt_theme.R).
    tt <- tinytable::tt(
      display_df,
      # Same title the console prints ("Continuous outcomes by <x>"),
      # like the captions of the other tinytable descriptive families.
      caption = if (!is.null(title) && nzchar(title)) title else NULL,
      notes = if (!is.null(note) && nzchar(note)) note else NULL
    )
    if (decked) {
      tt <- tinytable::group_tt(tt, j = gspec)
    }
    tt <- .spicy_tt_bare(tt, decimal_mark = decimal_mark)
    # User data reaches the cells (level labels, variable labels):
    # escape it, like every other engine of the family does.
    tt <- .spicy_tt_escape(tt)
    # The phantoms of the cells, after the escape and the minus sign.
    tt <- .spicy_tt_add_cell_marks(tt)
    tt <- tinytable::style_tt(tt, j = 1, align = "l")
    if (ncol(display_df) > 1L) {
      numeric_j <- setdiff(seq_len(nc), 1L)
      if (use_decimal && length(numeric_j) > 0L) {
        # Cells were pre-padded upstream; centering uniform-width
        # strings places the decimal points at the same horizontal
        # position. Same tinytable strategy as table_regression()
        # (uses align = "c" with pre-padding rather than align = "d"
        # which centers each cell on its own value independently).
        tt <- tinytable::style_tt(tt, j = numeric_j, align = "c")
      } else if (identical(align, "center") && length(numeric_j) > 0L) {
        tt <- tinytable::style_tt(tt, j = numeric_j, align = "c")
      } else if (identical(align, "right") && length(numeric_j) > 0L) {
        for (rj in numeric_j) {
          tt <- tinytable::style_tt(tt, j = rj, align = "r")
        }
      } else {
        right_j <- .lm_right_cols(col_keys)
        center_j <- setdiff(seq_len(nc), c(1L, right_j))
        if (length(center_j) > 0L) {
          tt <- tinytable::style_tt(tt, j = center_j, align = "c")
        }
        if (length(right_j) > 0L) {
          for (rj in right_j) {
            tt <- tinytable::style_tt(tt, j = rj, align = "r")
          }
        }
      }
      spanner_center_j <- setdiff(seq_len(nc), 1L)
      if (length(spanner_center_j) > 0L) {
        tt <- tinytable::style_tt(
          tt,
          i = top_i,
          j = spanner_center_j,
          align = "c"
        )
      }
      tt <- tinytable::style_tt(tt, i = top_i, j = 1L, align = "l")
      tt <- tinytable::style_tt(
        tt,
        i = top_i,
        j = seq_len(nc),
        line = "t",
        line_width = 0.06
      )
      # A rule under each spanner, over its columns only.
      for (span_j in list(mean_pos, c(ll_pos, ul_pos))) {
        if (length(span_j) > 0L) {
          tt <- tinytable::style_tt(
            tt,
            i = -1,
            j = span_j,
            line = "b",
            line_width = 0.06
          )
        }
      }
      tt <- tinytable::style_tt(
        tt,
        i = 0,
        j = seq_len(nc),
        line = "b",
        line_width = 0.06
      )
      tt <- tinytable::style_tt(
        tt,
        i = nrow(display_df),
        j = seq_len(nc),
        line = "b",
        line_width = 0.06
      )
      p_j <- which(col_keys == .LM_KEY_P)
      if (length(p_j) == 1L) {
        tt <- tinytable::style_tt(
          tt,
          j = p_j,
          html_css = "white-space: nowrap;"
        )
      }
    }

    return(.spicy_tt_file(tt, file, call = call))
  }

  if (identical(output, "gt")) {
    .spicy_require("gt", "`output = \"gt\"`", call = call)

    display_df <- rename_ci_cols_lm(display_df, ci_ll, ci_ul)
    col_keys <- names(display_df)
    # The keys of the marginal-mean and delta columns are built from
    # `by` levels, i.e. user data, and gt writes a column id RAW into
    # the `headers="..."` attribute of every body cell. `.gt_safe_ids()`
    # is the identity on an ordinary key; `lab()` and `span_ids` keep
    # reading the KEY, so nothing a reader sees moves.
    gt_ids <- .gt_safe_ids(col_keys)
    names(display_df) <- unname(gt_ids)
    tbl <- .spicy_gt(display_df)
    tbl <- .spicy_gt_cell_marks(tbl, decimal_mark)

    # The columns under a spanner, headed on the second row: the means,
    # then the bounds of the interval.
    spanned <- c(
      mean_keys,
      if (has_ci) intersect(c(.LM_KEY_CI_LL, .LM_KEY_CI_UL), col_keys)
    )
    # The labels are the column labels, at the bottom of the header: a
    # label of one line sits on the line of the means and of LL / UL.
    label_list <- stats::setNames(as.list(lab(col_keys)), unname(gt_ids))
    for (key in spanned) {
      label_list[[gt_ids[[key]]]] <- lab(key)
    }
    tbl <- gt::cols_label(tbl, .list = label_list)

    single_cols <- setdiff(col_keys, c(.LM_KEY_CI_LL, .LM_KEY_CI_UL, mean_keys))
    # The ids are DOM state that `cells_column_spanners()` addresses
    # below: generated from the frozen KEYS, never from the labels, and
    # generated ONCE so the two sites cannot disagree. The interval
    # spanner is in the same vector under `.LM_KEY_CI`: left without an
    # id, gt derives one from the LABEL, so a translated table or a
    # fractional `ci_level` would move the id ("95% CI" -> "97.5% CI").
    # The mean's spanner is there under `.LM_KEY_MEAN`, for the same
    # reason. The other two descriptive families already name every
    # spanner.
    span_ids <- .lm_spanner_ids(c(single_cols, .LM_KEY_CI, .LM_KEY_MEAN))
    if (has_mean) {
      tbl <- gt::tab_spanner(
        tbl,
        label = mean_spanner_label,
        columns = unname(gt_ids[mean_keys]),
        id = span_ids[[.LM_KEY_MEAN]]
      )
    }
    if (has_ci) {
      tbl <- gt::tab_spanner(
        tbl,
        label = ci_spanner_label,
        columns = unname(gt_ids[c(.LM_KEY_CI_LL, .LM_KEY_CI_UL)]),
        id = span_ids[[.LM_KEY_CI]]
      )
    }

    tbl <- gt::cols_align(
      tbl,
      align = "left",
      columns = gt_ids[[.LM_KEY_VARIABLE]]
    )
    numeric_cols <- unname(gt_ids[setdiff(col_keys, .LM_KEY_VARIABLE)])
    if (use_decimal && length(numeric_cols) > 0L) {
      # Cells were pre-padded with figure-spaces upstream; centering
      # uniform-width strings places the decimal points at the same
      # horizontal position. Same gt strategy as table_regression().
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "center") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "right") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "right", columns = numeric_cols)
    }

    rule <- gt::cell_borders(
      sides = "bottom",
      color = "currentColor",
      weight = gt::px(1)
    )
    rule_top <- gt::cell_borders(
      sides = "top",
      color = "currentColor",
      weight = gt::px(1)
    )
    tbl <- gt::tab_options(
      tbl,
      table.border.top.width = gt::px(0),
      table.border.bottom.width = gt::px(0),
      table_body.border.top.width = gt::px(0),
      table_body.border.bottom.width = gt::px(0),
      table_body.hlines.color = "transparent",
      column_labels.border.top.width = gt::px(0),
      column_labels.border.bottom.width = gt::px(0),
      column_labels.border.lr.color = "transparent"
    )
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = if (decked) {
        gt::cells_column_spanners()
      } else {
        gt::cells_column_labels()
      }
    )
    if (decked) {
      tbl <- gt::tab_style(
        tbl,
        style = rule_top,
        locations = gt::cells_column_labels(
          columns = unname(gt_ids[spanned])
        )
      )
    }
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_column_labels()
    )
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_body(rows = nrow(display_df))
    )
    tbl <- gt::tab_style(
      tbl,
      style = gt::cell_text(align = "left"),
      locations = gt::cells_column_labels(
        columns = gt_ids[[.LM_KEY_VARIABLE]]
      )
    )
    non_variable_cols <- unname(gt_ids[setdiff(col_keys, .LM_KEY_VARIABLE)])
    if (length(non_variable_cols) > 0L) {
      tbl <- gt::tab_style(
        tbl,
        style = gt::cell_text(align = "center"),
        locations = gt::cells_column_labels(columns = non_variable_cols)
      )
    }

    # Interpolated into a CSS attribute selector: the ids come from the
    # frozen keys, never from a display label, and a mean's key holds its
    # level, user data, escaped as the other families escape theirs.
    ci_css_sel <- if (decked) {
      paste(
        vapply(
          unname(gt_ids[spanned]),
          function(id) {
            sprintf(
              '.gt_table thead tr:last-child th[id="%s"]',
              .css_escape_string(id)
            )
          },
          character(1)
        ),
        collapse = ",\n"
      )
    } else {
      ""
    }
    apa_css <- paste(
      ".gt_table thead tr:first-child {",
      "  border-top: 1px solid currentColor !important;",
      "}",
      ".gt_table thead tr.gt_spanner_row {",
      "  border-bottom-style: none !important;",
      "}",
      ".gt_table thead th, .gt_table thead td {",
      "  background-color: transparent !important;",
      "}",
      if (decked) paste0(ci_css_sel, " {") else "",
      if (decked) "  border-top: 1px solid currentColor !important;" else "",
      if (decked) "}" else "",
      ".gt_table thead tr:last-child {",
      "  border-bottom: 1px solid currentColor !important;",
      "}",
      ".gt_table tbody tr:last-child {",
      "  border-bottom: 1px solid currentColor !important;",
      "}",
      ".gt_table tbody tr {",
      "  border-top-style: none !important;",
      "  border-bottom-style: none !important;",
      "}",
      ".gt_table .gt_col_heading, .gt_table .gt_spanner {",
      "  white-space: nowrap !important;",
      "}",
      ".gt_table .gt_row .gt_right, .gt_table .gt_row .gt_center {",
      "  white-space: nowrap !important;",
      "}",
      sep = "\n"
    )
    tbl <- gt::opt_css(tbl, css = apa_css)

    # The same title the five other engines print.
    tbl <- .spicy_gt_apa_title(tbl, title)

    # The note rides on the gt object as a native source note, so
    # `gtsave()`, `as_latex()`, `as_rtf()` and `as_word()` keep it --
    # stashed alone, it reached none of them -- and as the `spicy_gt`
    # tag, whose HTML display path moves it into a `<div>` outside the
    # table. Same helper as the descriptive families.
    return(.spicy_gt_attach_note(tbl, note, decimal_mark = decimal_mark))
  }

  if (output %in% c("flextable", "word")) {
    what <- sprintf("`output = \"%s\"`", output)
    .spicy_require("flextable", what, call = call)
    # Both outputs set the note with officer::fp_text_lite(), which came
    # with officer 0.4.0: the only call of the package that needs it, so
    # the floor is set here and not in DESCRIPTION.
    .spicy_require("officer", what, min = "0.4.0", call = call)

    display_df <- rename_ci_cols_lm(display_df, ci_ll, ci_ul)
    col_keys <- names(display_df)
    hdrs <- build_header_rows_lm(col_keys, ci_spanner_label, labels, mean_keys)
    map <- data.frame(
      col_keys = col_keys,
      top = hdrs$top,
      bottom = hdrs$bottom,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    # No spanner: one header row, no empty second row under it.
    if (!decked) {
      map$bottom <- NULL
    }

    # The minus sign of the style in force, in the cells after the label
    # column and in the numbers of the note (`.apply_minus_sign()`).
    display_df <- .apply_minus_sign(display_df, decimal_mark = decimal_mark)
    # The phantoms as figure spaces in the table, the cells with their
    # marks kept for the Word tab stops (`.spicy_ft_cell_marks()`,
    # R/cells_rich.R).
    marked <- display_df
    attr(marked, "spicy_cell_groups") <- cell_groups
    display_df[] <- lapply(display_df, .cell_marks_flat)
    # A raw note is printed as typed: flextable has no markup.
    note_signed <- .note_plain(.apply_minus_sign(
      note,
      where = "note",
      decimal_mark = decimal_mark
    ))
    ft <- flextable::flextable(display_df)
    ft <- .spicy_ft_cell_marks(ft, marked, decimal_mark)
    ft <- flextable::set_header_df(ft, mapping = map, key = "col_keys")
    # ADJACENT header cells carrying the same non-empty TEXT are merged:
    # the geometry of the CI spanner is born of a string equality, not
    # of the pairing the caller already knows. Two neighboring columns
    # whose headers read alike would merge into a phantom spanner. The
    # empty cells stay apart (`merge_h()` merged them).
    ft <- .ft_merge_header_spanners(ft, map[names(map) != "col_keys"])

    bd <- spicy_fp_border(color = "black", width = 1)
    ci_j <- which(col_keys %in% c(.LM_KEY_CI_LL, .LM_KEY_CI_UL))
    mean_j <- which(col_keys %in% mean_keys)
    left_j <- 1L
    numeric_j <- setdiff(seq_along(col_keys), left_j)

    ft <- flextable::align(ft, j = left_j, part = "header", align = "left")
    ft <- flextable::align(ft, j = left_j, part = "body", align = "left")

    if (use_decimal && length(numeric_j) > 0L) {
      # Cells are pre-padded for decimal alignment; CENTER the
      # padded strings in the default body font (no monospace
      # override). Same single-font policy as table_regression()
      # (regression_dispatch.R:1345): with uniform-precision columns
      # the cells have the same character width, so centering still
      # LOOKS decimal-aligned in any font with tabular figures
      # (Calibri's default in Word tables). Trade strict decimal
      # alignment for a single-font, visually consistent table.
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "header",
        align = "center"
      )
      ft <- flextable::align(ft, j = numeric_j, part = "body", align = "center")
    } else if (identical(align, "center") && length(numeric_j) > 0L) {
      ft <- flextable::align(ft, j = numeric_j, part = "all", align = "center")
    } else if (identical(align, "right") && length(numeric_j) > 0L) {
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "header",
        align = "center"
      )
      ft <- flextable::align(ft, j = numeric_j, part = "body", align = "right")
    }

    ft <- flextable::hline_top(ft, part = "header", border = bd)
    # A rule under each spanner, over its columns only.
    if (decked) {
      ft <- flextable::hline(
        ft,
        i = 1,
        j = c(mean_j, if (has_ci) ci_j),
        part = "header",
        border = bd
      )
    }
    ft <- flextable::hline_bottom(ft, part = "header", border = bd)
    ft <- flextable::hline_bottom(ft, part = "body", border = bd)
    if (.LM_KEY_P %in% col_keys) {
      p_j <- which(col_keys == .LM_KEY_P)
      ft <- flextable::compose(
        ft,
        j = p_j,
        part = "body",
        value = flextable::as_paragraph(
          flextable::as_chunk(display_df[[p_j]])
        )
      )
    }
    ft <- flextable::autofit(ft)

    if (!is.null(note_signed) && nzchar(note_signed)) {
      # APA Manual 7 Section 7.14: general notes form a SINGLE
      # paragraph ("*Note.* ...") that wraps naturally within the
      # table width. Collapse embedded newlines (source-side line
      # breaks meant for ASCII rendering) into spaces, then emit one
      # footer line whose leading "Note." chunk is italicized and the
      # remainder is in regular type. Same mechanism as
      # table_regression()'s output_flextable; `fp_text_lite()` (only
      # the italic flag set) keeps the footer in the table's default
      # font -- this builder, unlike table_regression()'s, does not
      # force a font, so hard-coding one here would make the note
      # clash with the body.
      note_one_line <- gsub("\n", " ", note_signed, fixed = TRUE)
      note_split <- .note_prefix_split(note_one_line)
      if (!is.null(note_split)) {
        note_para <- flextable::as_paragraph(
          flextable::as_chunk(
            note_split$marker,
            props = officer::fp_text_lite(italic = TRUE)
          ),
          flextable::as_chunk(note_split$rest)
        )
      } else {
        note_para <- flextable::as_paragraph(
          flextable::as_chunk(note_one_line)
        )
      }
      ft <- flextable::add_footer_lines(ft, top = FALSE, values = note_para)
    }
    ft <- .spicy_ft_paginate(ft)

    if (identical(output, "word")) {
      # The footer added above flows into the docx via the flextable
      # object, mirroring table_regression()'s word output (which
      # keeps the in-table footer for docx fidelity). The title the
      # console prints becomes the Word caption -- for a by-table it
      # names the grouping variable, which nothing else in the
      # document states. Word aligns the cells on its decimal tab stops.
      ft <- .spicy_ft_word_tabs(ft)
      ft <- .spicy_ft_word_caption(ft, title)
      return(.spicy_save_docx(
        ft,
        word_path,
        word_template,
        word_append,
        call = call
      ))
    }

    # Tag with the shared `spicy_flextable` sub-class + stash the raw
    # note so `print.spicy_flextable` / `knit_print.spicy_flextable`
    # (regression_dispatch.R) strip the rendered `<tfoot>` and
    # re-inject the note as a `<div>` outside the table in HTML
    # contexts.
    if (!is.null(note) && nzchar(note)) {
      attr(ft, "spicy_note") <- .note_plain(note)
      attr(ft, "spicy_note_lead") <- .note_lead() # see .note_lead_keys()
    }
    # Same title the console prints -- for a by-table it names the
    # grouping variable, which nothing else in the table states.
    ft <- .spicy_ft_html_caption(.spicy_ft_html_frame(ft), title)
    class(ft) <- c("spicy_flextable", class(ft))
    return(ft)
  }

  if (identical(output, "excel")) {
    .spicy_require("openxlsx2", "`output = \"excel\"`", call = call)

    keys <- names(display_df)
    display_df <- rename_ci_cols_lm(display_df, ci_ll, ci_ul)
    col_keys <- names(display_df)
    nc <- length(col_keys)
    hdrs <- build_header_rows_lm(col_keys, ci_spanner_label, labels, mean_keys)
    ci_j <- which(col_keys %in% c(.LM_KEY_CI_LL, .LM_KEY_CI_UL))
    # The column ranges of the spanners: the means, the interval.
    span_js <- Filter(
      length,
      list(which(col_keys %in% mean_keys), if (has_ci) ci_j)
    )

    xl <- .spicy_excel_workbook(
      excel_path,
      excel_sheet,
      excel_append,
      call = call
    )
    wb <- xl$wb
    excel_sheet <- xl$sheet
    # Same title the console prints -- for a by-table it names the
    # grouping variable, which nothing else in the sheet states.
    if (!is.null(title) && nzchar(title)) {
      wb <- .spicy_xl_add_data(wb, x = title, start_row = 1)
    }
    # Without a spanner, one header row: the "bottom" row is the top one.
    top_header_row <- 3L
    bot_header_row <- top_header_row + as.integer(decked)
    first_body_row <- bot_header_row + 1L
    wb <- .spicy_xl_add_data(
      wb,
      x = as.data.frame(t(hdrs$top), stringsAsFactors = FALSE),
      start_row = top_header_row,
      col_names = FALSE
    )
    if (decked) {
      wb <- .spicy_xl_add_data(
        wb,
        x = as.data.frame(t(hdrs$bottom), stringsAsFactors = FALSE),
        start_row = bot_header_row,
        col_names = FALSE
      )
    }
    # An NA or "" cell is not written, so it is empty in Excel (see
    # .spicy_xl_add_data()).
    wb <- .spicy_xl_add_data(
      wb,
      x = display_df,
      start_row = first_body_row,
      col_names = FALSE,
      row_names = FALSE
    )
    for (span_j in span_js) {
      wb <- openxlsx2::wb_merge_cells(
        wb,
        dims = openxlsx2::wb_dims(rows = top_header_row, cols = span_j)
      )
    }
    last_row <- bot_header_row + nrow(display_df)

    left_cols <- 1L
    right_cols <- .lm_right_cols(col_keys)
    center_cols <- setdiff(seq_len(nc), c(left_cols, right_cols))
    header_rows <- top_header_row:bot_header_row
    body_rows <- if (last_row >= first_body_row) {
      first_body_row:last_row
    } else {
      integer(0)
    }

    wb <- openxlsx2::wb_add_cell_style(
      wb,
      dims = openxlsx2::wb_dims(
        rows = top_header_row:last_row,
        cols = left_cols
      ),
      horizontal = "left"
    )
    if (length(center_cols) > 0L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = header_rows, cols = center_cols),
        horizontal = "center",
        vertical = "center"
      )
      if (length(body_rows) > 0L) {
        wb <- openxlsx2::wb_add_cell_style(
          wb,
          dims = openxlsx2::wb_dims(rows = body_rows, cols = center_cols),
          horizontal = "center",
          vertical = "center"
        )
      }
    }
    if (length(right_cols) > 0L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = header_rows, cols = right_cols),
        horizontal = "center",
        vertical = "center"
      )
    }
    if (length(right_cols) > 0L && length(body_rows) > 0L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = body_rows, cols = right_cols),
        horizontal = "right"
      )
    }

    # APA borders. IMPORTANT: openxlsx2::wb_add_border() has formal
    # defaults `left_border = right_border = top_border =
    # bottom_border = "thin"`, so an explicit `top_border = "thin"`
    # call paints all four sides unless the others are set to NULL.
    # Pass NULL on every unused side to draw only the intended rule.
    # A single header row takes both rules in one call.
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = top_header_row, cols = 1:nc),
      top_border = "thin",
      bottom_border = if (decked) NULL else "thin",
      left_border = NULL,
      right_border = NULL
    )
    if (decked) {
      for (span_j in span_js) {
        wb <- openxlsx2::wb_add_border(
          wb,
          dims = openxlsx2::wb_dims(rows = top_header_row, cols = span_j),
          bottom_border = "thin",
          top_border = NULL,
          left_border = NULL,
          right_border = NULL
        )
      }
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = bot_header_row, cols = 1:nc),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }
    if (nrow(display_df) > 0) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = last_row, cols = 1:nc),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }
    wb <- .xl_body(
      wb,
      display_df,
      keys,
      structured,
      first_body_row,
      1L,
      decimal_mark
    )
    # Note below the table (one worksheet row per note line), same
    # placement as table_regression()'s output_excel.
    wb <- .spicy_xl_add_note(wb, note = note, start_row = last_row + 2L)
    wb <- .spicy_xl_set_widths(
      wb,
      sheet = excel_sheet,
      cells = .spicy_xl_cells(
        display_df,
        headers = list(hdrs$top, hdrs$bottom)
      )
    )
    wb <- .xl_ignore_text_numbers(wb, excel_sheet)
    if (.spicy_writes()) {
      openxlsx2::wb_save(wb, excel_path, overwrite = TRUE)
    }
    return(invisible(excel_path))
  }

  if (identical(output, "clipboard")) {
    .spicy_clip_preflight()

    display_df <- rename_ci_cols_lm(display_df, ci_ll, ci_ul)
    col_keys <- names(display_df)
    hdrs <- build_header_rows_lm(col_keys, ci_spanner_label, labels, mean_keys)
    # The sub-label row carries the heads under the spanners, the levels
    # of the means and the LL / UL of the CI pair; with no spanner it is
    # empty and is dropped rather than pasted as a blank line (same rule
    # as `clipboard_payload()`). Asked of the STRUCTURE, not of the
    # emptiness of a rendered label: the sub-row is non-empty exactly
    # where a spanner is.
    clip_mat <- if (decked) {
      rbind(hdrs$top, hdrs$bottom, as.matrix(display_df))
    } else {
      rbind(hdrs$top, as.matrix(display_df))
    }
    # Same title (it names the predictor) and same note the console
    # prints, from the same helpers.
    if (.spicy_writes()) {
      clipr::write_clip(.clipboard_payload_desc(
        clip_mat,
        clipboard_delim,
        title = title,
        note = note
      ))
    }
    spicy_inform("Linear-model table copied to clipboard.")
    return(invisible(display_df))
  }

  spicy_abort("Unknown output format.", class = "spicy_invalid_input")
}

# The engines carry the coverage in the spanner above the pair, so the
# two bound columns take the bare keys. KEY to KEY: freezing the short
# names is what keeps the flextable `col_keys`, the gt column ids and
# the `th[id="%s"]` CSS selector out of reach of a translated header.
rename_ci_cols_lm <- function(display_df, ci_ll, ci_ul) {
  hit_ll <- names(display_df) == ci_ll
  hit_ul <- names(display_df) == ci_ul
  # The two bounds are born and die together -- one `isTRUE(ci)` guards
  # both -- and both names come from one `ci_level`. Half a rename means
  # the frame and the coverage disagree, which every consumer below
  # would then read through `has_ci` as if nothing were wrong. A bug
  # here is never a user input; same doctrine as the closed column set
  # of `.build_continuous_lm_structured()`.
  if (any(hit_ll) != any(hit_ul)) {
    spicy_abort(
      "Internal: only one confidence-interval bound was renamed.",
      class = "spicy_internal_invariant"
    )
  }
  names(display_df)[hit_ll] <- .LM_KEY_CI_LL
  names(display_df)[hit_ul] <- .LM_KEY_CI_UL
  display_df
}

# The two printed header rows of the flextable / Word, Excel and
# clipboard routes -- the only place those three read a header from, and
# the place the Excel column WIDTHS are measured on. `top` used to be
# `col_keys` verbatim: this is the seam between key and text. A spanner
# is repeated over each of its columns, which flextable merges by their
# equal text and Excel by their range; the heads under it take the
# bottom row.
build_header_rows_lm <- function(
  col_keys,
  ci_spanner_label,
  labels = NULL,
  mean_keys = NULL
) {
  nc <- length(col_keys)
  top <- .lm_labels(col_keys, labels)
  bottom <- rep("", nc)
  is_mean <- col_keys %in% mean_keys
  bottom[is_mean] <- top[is_mean]
  top[is_mean] <- .lm_labels(.LM_KEY_MEAN, labels)
  is_ci <- col_keys %in% c(.LM_KEY_CI_LL, .LM_KEY_CI_UL)
  top[is_ci] <- ci_spanner_label
  bottom[col_keys == .LM_KEY_CI_LL] <- .lm_labels(.LM_KEY_CI_LL, labels)
  bottom[col_keys == .LM_KEY_CI_UL] <- .lm_labels(.LM_KEY_CI_UL, labels)
  # With a spanner, the label of every other column is on the bottom
  # row, the top row blank over it: a label of one line sits at the
  # bottom of the header, as in a panel of `table_stack()`.
  lone <- !is_mean & !is_ci
  if (any(is_mean | is_ci)) {
    bottom[lone] <- top[lone]
    top[lone] <- ""
  }
  list(top = top, bottom = bottom)
}

get_test_row_index_lm <- function(block) {
  if (identical(unique(block$predictor_type)[1], "continuous")) {
    return(1L)
  }
  if (nrow(block) == 2L && any(!is.na(block$estimate))) {
    return(which(!is.na(block$estimate))[1])
  }
  1L
}

# Which test the wide table shows, and the degrees of freedom it
# carries. Pure extraction: not one character of the header is decided
# here, so `.lm_test_render()` can format the same parts twice.
#
# Choose the displayed test. For numeric or binary categorical
# predictors, the user-relevant test is the single-coefficient contrast
# (`"t"` or asymptotic `"z"`). For k > 2 categorical predictors, it is
# the multi-coefficient global Wald (`"F"` or asymptotic `"chi2"`). When
# both kinds appear in the block (binary categorical: row 1 has `"F"`,
# row 2 has `"t"`), the single-coef one wins because that is the row the
# wide table actually shows.
.lm_test_parts <- function(block, show_statistic = TRUE, exact = TRUE) {
  if (!isTRUE(show_statistic)) {
    return(NULL)
  }
  test_types <- unique(stats::na.omit(block$test_type))
  if (length(test_types) == 0L) {
    return(NULL)
  }
  single_coef <- intersect(test_types, c("t", "z"))
  multi_coef <- intersect(test_types, c("F", "chi2"))
  chosen <- if (length(single_coef) > 0L) single_coef[1] else multi_coef[1]
  if (length(chosen) == 0L || is.na(chosen)) {
    # An unrecognized test type becomes its own header, verbatim: an API
    # token turned into a visible header. Kept, not fixed here.
    return(list(kind = NA_character_, verbatim = test_types[1]))
  }
  rows_for_chosen <- which(block$test_type == chosen)
  # The df travel even when NOT FINITE. `format_df()` renders an
  # infinite Satterthwaite df as "", which is the whole reason an exact
  # t header can collapse to "t()"; dropping non-finite values here
  # would silently turn that into "t" -- and in BOTH twins at once, so
  # no key/label equality test could ever see it.
  list(
    kind = chosen,
    exact = isTRUE(exact),
    df1 = unique(stats::na.omit(block$df1[rows_for_chosen])),
    df2 = unique(stats::na.omit(block$df2[rows_for_chosen]))
  )
}

# One format body, one glyph table per layer. The parentheses, the
# ", " of the F header and the `formatC(digits = 1)` of a fractional df
# are shared by the frozen key and the displayed header, so the two can
# never drift apart in anything but the glyph itself.
.lm_test_render <- function(parts, glyphs) {
  if (is.null(parts)) {
    return(NULL)
  }
  if (is.na(parts$kind)) {
    return(parts$verbatim)
  }

  # df1 is always integer (number of constraints). df2 may be a
  # fractional Satterthwaite df under cluster-robust inference;
  # show as integer when whole, with a single decimal otherwise
  # (e.g. `t(45.3)` instead of `t(45)`). Asymptotic methods (z,
  # chi2) carry no df2 in the displayed header.
  format_df <- function(d) {
    d <- unname(d)
    if (!is.finite(d)) {
      return("")
    }
    if (abs(d - round(d)) < .Machine$double.eps^0.5) {
      return(as.character(as.integer(round(d))))
    }
    formatC(d, format = "f", digits = 1L, decimal.mark = ".")
  }

  glyph <- glyphs[[parts$kind]]
  if (identical(parts$kind, "z")) {
    return(glyph)
  }
  if (identical(parts$kind, "chi2")) {
    if (parts$exact && length(parts$df1) == 1L) {
      return(paste0(glyph, "(", format_df(parts$df1), ")"))
    }
    return(glyph)
  }
  if (identical(parts$kind, "t")) {
    if (parts$exact && length(parts$df2) == 1L) {
      return(paste0(glyph, "(", format_df(parts$df2), ")"))
    }
    return(glyph)
  }
  # "F": the only kind left, and the only one taking both df.
  if (parts$exact && length(parts$df1) == 1L && length(parts$df2) == 1L) {
    return(
      paste0(
        glyph,
        "(",
        format_df(parts$df1),
        ", ",
        format_df(parts$df2),
        ")"
      )
    )
  }
  glyph
}

# The frozen column KEY of the test statistic.
get_test_header_lm <- function(block, show_statistic = TRUE, exact = TRUE) {
  .lm_test_render(
    .lm_test_parts(block, show_statistic, exact),
    .LM_TEST_GLYPHS
  )
}

format_effect_size_header_lm <- function(effect_size = "f2") {
  switch(
    effect_size,
    f2 = "f\u00B2",
    cohens_d = "d",
    hedges_g = "g",
    omega2 = "\u03C9\u00B2",
    effect_size
  )
}

format_r2_header_lm <- function(r2_type = "r2") {
  switch(
    r2_type,
    r2 = "R\u00B2",
    adj_r2 = "Adj. R\u00B2",
    r2_type
  )
}

get_r2_value_lm <- function(block, r2_type = "r2") {
  switch(
    r2_type,
    r2 = block$r2[1],
    adj_r2 = block$adj_r2[1],
    NA_real_
  )
}
