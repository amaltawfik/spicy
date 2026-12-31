# Rendering layer for table_regression() \u2013 Layer 3.
#
# Per dev/table_regression_design.md Layer 3:
#   "Pivot wide on (term, statistic) \u2192 m1, m2, m3...
#    Apply show_columns, digits, decimal alignment, APA formatting."
#
# Takes an aligned long table (output of align_frames()) plus
# user-facing display knobs and returns a character data.frame
# ready for the output-dispatch layer (Step 11). Each row is one
# displayed line in the final table:
#   * factor header rows (when group_factor_levels = TRUE)
#   * coefficient rows (one per term, indented under their factor)
#   * reference rows (en-dashed when reference_style = "row")
#
# The column structure is:
#   Variable | <Model 1 token1> | <Model 1 token2> | ... | <Model k token_n>
#
# For a single model, sub-column headers are bare ("B", "SE", "95% CI",
# "p"); for multi-model, headers are prefixed with the model label.
#
# Token \u2192 (estimate_type, fields) mapping:
#   B           \u2192 ("B", "estimate")
#   SE          \u2192 ("B", "se")
#   CI          \u2192 ("B", c("ci_low", "ci_high"))     -> "[lo, hi]"
#   t           \u2192 ("B", "statistic")
#   p           \u2192 ("B", "p_value")
#   beta        \u2192 ("beta", "estimate")
#   AME         \u2192 ("AME", c("estimate","ci_low","ci_high"))
#   AME_p       \u2192 ("AME", "p_value")
#   AME_SE      \u2192 ("AME", "se")
#   partial_f2  \u2192 ("partial_f2", c("estimate","ci_low","ci_high"))
#   partial_eta2\u2192 ("partial_eta2", ...)
#   partial_omega2\u2192 ("partial_omega2", ...)

# One outcome (bare response-variable name) per model_id, read from
# the aligned fit stats with a coefs fallback. Shared by the
# spanner-lift decision and the Outcome body row below -- the two
# used to carry near-identical inline copies of this lookup.
.aligned_model_outcomes <- function(aligned, model_ids) {
  vapply(
    model_ids,
    function(m_id) {
      fs <- aligned$fit_stats_aligned
      out <- fs$outcome[fs$model_id == m_id][1]
      if (length(out) == 0L || is.na(out)) {
        cf <- aligned$coefs_aligned
        cf_m <- cf[cf$model_id == m_id, , drop = FALSE]
        if (nrow(cf_m) > 0L) cf_m$outcome[1] else NA_character_
      } else {
        out
      }
    },
    character(1)
  )
}


# ---- Public-internal entry point -----------------------------------------

render_regression_table <- function(
  aligned,
  show_columns = c("b", "se", "ci", "p"),
  show_fit_stats = c("nobs", "r2", "adj_r2"),
  model_labels = NULL,
  model_keys = NULL,
  reference_label = spicy_str("label_ref"),
  reference_style = c("row", "annotation", "footer", "none"),
  factor_layout = c("grouped", "flat"),
  stars = FALSE,
  ci_level = 0.95,
  ci_label_key = "header_ci_label_confidence",
  digits = 2L,
  p_digits = 3L,
  effect_size_digits = 2L,
  fit_digits = 2L,
  ic_digits = 1L,
  decimal_mark = ".",
  align = c("decimal", "center", "right"),
  labels = NULL,
  outcome_labels = NULL,
  title = NULL,
  note = NULL,
  re_columns = c("est", "se", "ci"),
  fit_only = FALSE,
  column_labels = NULL,
  add_rows = NULL,
  ci_layout = "split",
  se_layout = "column",
  call = rlang::caller_env()
) {
  align <- match.arg(align)
  reference_style <- match.arg(reference_style)
  factor_layout <- match.arg(factor_layout)
  # Internal boolean used by the long-existing build_*_row code paths;
  # the public API switched to an enum but the renderer's logic still
  # branches on a TRUE/FALSE "is this grouped?" check.
  group_factor_levels <- identical(factor_layout, "grouped")

  # `fit_only` (`show_columns = "none"`): no coefficient row and one
  # column per model, headed by the model's label, holding its fit
  # statistics. `aligned` then carries no coefficient row at all.
  coefs <- aligned$coefs_aligned
  if (!fit_only && (is.null(coefs) || nrow(coefs) == 0L)) {
    return(empty_render_table())
  }

  # Use the canonical model_id order from `aligned` (input order from
  # the user). `unique(coefs$model_id)` would return the post-sort
  # alphabetical order, which de-aligns label_map / exp_headers / etc.
  # Falls back to unique() for older callers that don't supply
  # `aligned$model_ids`.
  model_ids <- aligned$model_ids %||% unique(coefs$model_id)
  n_models <- length(model_ids)

  # Two vectors per model, both from align_frames():
  #   * `model_outcomes`        \u2013 variable name from formula(fit)[[2]],
  #                               used for the identical-DV decision
  #   * `model_outcome_labels`  \u2013 the outcome as the table names it:
  #                               its name, or the label `labels` gives
  #                               it (decision 54, `.reg_variable_labels()`)
  # The display falls back to the name.
  model_outcomes <- .aligned_model_outcomes(aligned, model_ids)
  model_outcome_labels <- if (
    !is.null(aligned$outcome_labels_auto) &&
      length(aligned$outcome_labels_auto) == length(model_ids)
  ) {
    unname(aligned$outcome_labels_auto)
  } else {
    model_outcomes
  }

  # Smart default \u2013 when the user did NOT supply any spanner-label
  # source (neither `model_labels` nor `names(models)`), AND no
  # explicit Outcome-row override (`outcome_labels = NULL`), AND the
  # models have all-distinct response variables, lift each model's
  # outcome into the column-group spanner instead of the generic
  # "Model 1, 2, ..." auto-fill. The would-be "Outcome" body row is
  # then redundant and is suppressed. Matches the modelsummary / Stata
  # `estout` convention for comparison tables across outcomes.
  #
  # Falls back to "Model 1, ..." (and keeps the Outcome row) when:
  #   * DVs are not all distinct (duplicates would yield an
  #     ambiguous spanner like "mpg / mpg / hp");
  #   * DVs are identical (no extra information to show \u2013 DV is in
  #     the title);
  #   * the user supplied `outcome_labels = c(...)` (explicit row
  #     labels \u2013 left as a row override, since `model_labels` is the
  #     dedicated spanner knob);
  #   * `outcome_labels = FALSE` (user explicitly suppressed DV
  #     display entirely).
  labels_from_outcomes <- FALSE
  if (is.null(model_labels) && n_models >= 2L && is.null(outcome_labels)) {
    if (
      length(unique(model_outcomes)) == n_models &&
        all(!is.na(model_outcomes)) &&
        all(nzchar(model_outcomes))
    ) {
      # The spanner names each outcome as the title does: its name by
      # default, its label under `labels = TRUE`. Two outcomes that
      # share a label would head two groups alike, so their names
      # tell them apart instead.
      model_labels <- if (anyDuplicated(model_outcome_labels) > 0L) {
        model_outcomes
      } else {
        model_outcome_labels
      }
      labels_from_outcomes <- TRUE
    }
  }
  # `model_keys`: the labels the column NAMES carry ("Model 1: B"), the
  # labels of the spanners wherever the user gave them, but the English
  # default where the registry names a model: the spanner and the notes
  # follow the language, a column name stays what user code indexes.
  if (is.null(model_labels)) {
    # A fit-only table heads its one column with the model even when it
    # is alone: there is no coefficient header to stand in for it.
    model_labels <- if (n_models == 1L && !fit_only) {
      ""
    } else {
      spicy_fmt("label_model_name", seq_len(n_models))
    }
    model_keys <- if (n_models == 1L && !fit_only) {
      ""
    } else {
      .spicy_fmt_en("label_model_name", seq_len(n_models))
    }
  }
  model_keys <- model_keys %||% model_labels
  if (length(model_labels) != n_models) {
    spicy_abort(
      sprintf(
        "`model_labels` length (%d) must equal number of models (%d).",
        length(model_labels),
        n_models
      ),
      class = "spicy_invalid_input"
    )
  }
  label_map <- setNames(model_labels, model_ids)
  stars_map <- resolve_stars_thresholds(stars)

  # Per-category AME (ordinal / multinomial): collect each model's outcome
  # categories (in appearance order = response-factor order) so the AME tokens
  # expand into one column per category. Empty for single-outcome models
  # (binary glm, lm, mixed, ...) -> AME stays a single column. Data-driven:
  # the renderer never switches on the model class, only on whether the frame
  # carries per-category AME rows.
  ame_cats_by_model <- setNames(
    lapply(model_ids, function(m) {
      if (!"outcome_level" %in% names(coefs)) {
        return(character(0))
      }
      mb <- coefs[coefs$model_id == m, , drop = FALSE]
      # Multinomial: the COEFFICIENTS are already per-outcome (B rows carry an
      # outcome_level), so the AME aligns to those rows and is NOT pivoted into
      # category columns. Only single-block coefficients (ordinal) trigger the
      # per-category column pivot.
      if (any(mb$estimate_type == "B" & !is.na(mb$outcome_level))) {
        return(character(0))
      }
      ame <- mb[mb$estimate_type == "ame" & !is.na(mb$outcome_level), ]
      # An mlogit fit whose coefficients are shared by the alternatives: its
      # AME rows are already named after them ("price:boat").
      if (all(endsWith(ame$term, paste0(":", ame$outcome_level)))) {
        return(character(0))
      }
      unique(ame$outcome_level)
    }),
    model_ids
  )

  # Per-model N availability: the "n" column renders only for models
  # whose frame carries per-row N data (univariable-screen bundles).
  # The reference layouts (gtsummary tbl_merge, EpiRHandbook) have no
  # N column on the multivariable side -- its single n is a fit-stat
  # row -- so an all-empty N column is dropped per model group.
  models_with_n <- model_ids[vapply(
    model_ids,
    function(m) {
      "n_obs" %in% names(coefs) && any(!is.na(coefs$n_obs[coefs$model_id == m]))
    },
    logical(1)
  )]

  # Same rule for the per-fit R^2 columns: a model whose frame carries
  # no per-row variance explained (any single fit) drops them for its
  # group -- its R^2 is a model-level statistic and belongs to the
  # fit-statistics rows (`show_fit_stats`), not to a column repeated
  # down the coefficients.
  models_with_r2 <- model_ids[vapply(
    model_ids,
    function(m) {
      rows <- coefs$model_id == m
      any(vapply(
        c("r2", "adj_r2"),
        function(f) f %in% names(coefs) && any(!is.na(coefs[[f]][rows])),
        logical(1)
      ))
    },
    logical(1)
  )]

  col_spec <- if (fit_only) {
    .reg_fit_only_col_spec(model_ids, label_map, model_keys)
  } else {
    build_column_spec(
      show_columns,
      model_ids,
      label_map,
      key_map = setNames(model_keys, model_ids),
      ci_level = ci_level,
      ci_label_key = ci_label_key,
      model_exp_headers = aligned$exp_headers_auto,
      models_with_exp_beta = aligned$models_with_exp_beta,
      model_stat_headers = aligned$stat_headers_auto,
      ame_categories = ame_cats_by_model,
      models_with_n = models_with_n,
      models_with_r2 = models_with_r2,
      estimand_horizons = aligned$estimand_horizons,
      decimal_mark = decimal_mark,
      column_labels = column_labels,
      model_term_tests = .reg_model_term_tests(coefs, model_ids)
    )
  }
  .reg_check_column_label_clash(col_spec, call = call)

  # One render row per unique term (in canonical order).
  term_meta <- .reg_term_meta(coefs, aligned$b_shown %||% TRUE)
  term_meta$outcome_prefix <- .reg_term_outcome_prefix(term_meta$term, coefs)

  # An intercept with no value in any displayed column of any model (a
  # table of AME columns alone) leaves the display, typed view included,
  # as do the columns of a term whose AME heads them (`.reg_key_rows()`):
  # the AME then stands on a row of its own, named after the term. So do the
  # constants of the alternatives of an mlogit fit and the coefficients they
  # share, whose AME are in the sections of the alternatives.
  # tidy() and the long output keep its row. A table it would empty keeps it.
  # One call for this pass and the loop below. It reads `coefs` when
  # called, so the loop sees the rows this pass leaves.
  body_row <- function(rt) {
    build_body_row(
      rt,
      coefs,
      col_spec,
      model_ids,
      label_map,
      show_columns,
      reference_label = reference_label,
      reference_style = reference_style,
      group_factor_levels = group_factor_levels,
      stars_map = stars_map,
      digits = digits,
      p_digits = p_digits,
      effect_size_digits = effect_size_digits,
      fit_digits = fit_digits,
      decimal_mark = decimal_mark,
      labels = labels,
      re_columns = re_columns,
      summed = aligned$summed
    )
  }
  block <- term_meta$factor_term
  no_ame <- block %in%
    c(aligned$ame_heads, .REG_SECTION_ALT_INVARIANT) |
    term_meta$term == paste0("(Intercept):", block)
  icpt <- which(term_meta$is_intercept %in% TRUE | no_ame)
  blank <- vapply(
    icpt,
    function(i) {
      v <- unlist(body_row(term_meta[i, , drop = FALSE])[-1L])
      all(is.na(v) | !nzchar(trimws(v)))
    },
    logical(1)
  )
  drop_terms <- term_meta$term[icpt[blank]]
  if (length(drop_terms) && !all(term_meta$term %in% drop_terms)) {
    coefs <- coefs[!coefs$term %in% drop_terms, , drop = FALSE]
    aligned$coefs_aligned <- coefs
    term_meta <- term_meta[!term_meta$term %in% drop_terms, , drop = FALSE]
  }

  rows <- list()
  # Body-row index of the header of each subordinate block (ordinal
  # cut-points, random effects, components) so every engine can rule it off
  # from the rows above -- exposed via the section_sep_rows attr, which the
  # console and the rich writers union with group_sep_rows. integer(0) = no
  # such block.
  thr_sep <- integer(0)
  current_factor <- NA_character_
  # The factors that have already received the
  # ` [vs <ref_level>]` annotation in flat layout. Used instead of
  # the previous "first row of factor group" heuristic so the
  # annotation lands on the FIRST row that is actually a contrast
  # vs the reference (treatment-coded level dummy or AME contrast),
  # never on a polynomial-trend row (.L / .Q / .C / ^k) which has
  # no per-level reference semantics.
  annotation_lifted_for <- character(0)
  # The rows of each factor under its header, whose term-level cells the
  # header carries (.reg_term_level_blocks()).
  term_blocks <- list()
  for (i in seq_len(nrow(term_meta))) {
    rt <- term_meta[i, , drop = FALSE]
    # The AME of a variable entered through a term of several columns is
    # keyed as that term (`.reg_key_rows()`): its row is the header of
    # the term's block, which follows it.
    if (.reg_ame_heads_block(term_meta, i, aligned, group_factor_levels)) {
      new_row <- body_row(rt)
      new_row$Variable <- .reg_factor_header_text(rt$term, labels)
      rows[[length(rows) + 1L]] <- new_row
      term_blocks[[length(term_blocks) + 1L]] <- list(
        header = length(rows),
        rows = integer(0),
        levels = integer(0)
      )
      current_factor <- rt$term
      next
    }
    # Insert factor header row at the start of each factor group
    if (
      isTRUE(group_factor_levels) &&
        !is.na(rt$factor_term) &&
        !identical(rt$factor_term, current_factor)
    ) {
      # Rule off each subordinate block (ordinal `Thresholds`, partial-PO
      # `Non-proportional effects`) from the rows above, mirroring the
      # coefficients / fit-stats divide.
      if (.reg_is_block(rt$factor_term)) {
        thr_sep <- c(thr_sep, length(rows) + 1L)
      }
      rows[[length(rows) + 1L]] <- build_factor_header_row(
        rt$factor_term,
        col_spec,
        labels,
        reference_style = reference_style,
        ref_level = .reg_header_refs(aligned$factor_refs, rt, labels)
      )
      if (!.reg_is_block(rt$factor_term)) {
        term_blocks[[length(term_blocks) + 1L]] <- list(
          header = length(rows),
          rows = integer(0),
          levels = integer(0)
        )
      }
      current_factor <- rt$factor_term
    }
    if (is.na(rt$factor_term)) {
      current_factor <- NA_character_
    }

    new_row <- body_row(rt)
    # `reference_style = "annotation"` in flat layout: attach
    # ` [vs <ref_level>]` to the FIRST contrast-vs-reference row of
    # each factor. Subsequent rows of the same factor inherit the
    # same reference -- repeating the annotation would just be
    # noise. The grouped layout already gets `[ref: <level>]` in
    # the factor header above (via build_factor_header_row).
    #
    # Skip polynomial-trend rows (factor_level == ".L" / ".Q" /
    # ".C" / "^k"): they are orthogonal trends, NOT comparisons
    # against a baseline level, so a `[vs Lower secondary]` tag on
    # them would mislead the reader. The annotation will fall
    # through to the next non-poly row of the same factor (the
    # first level-named row when AME columns are requested).
    if (
      identical(reference_style, "annotation") &&
        !isTRUE(group_factor_levels) &&
        !isTRUE(rt$is_reference) &&
        !.is_poly_suffix(rt$factor_level)
    ) {
      ref <- .reg_flat_ref(aligned$factor_refs, rt, labels)
      if (!is.na(ref) && !names(ref) %in% annotation_lifted_for) {
        new_row$Variable <- spicy_fmt(
          "label_vs_annotation",
          new_row$Variable,
          ref
        )
        annotation_lifted_for <- c(annotation_lifted_for, names(ref))
      }
    }
    rows[[length(rows) + 1L]] <- new_row
    nb <- length(term_blocks)
    if (
      nb > 0L &&
        isTRUE(group_factor_levels) &&
        !is.na(rt$factor_term) &&
        !.reg_is_block(rt$factor_term) &&
        identical(rt$factor_term, current_factor)
    ) {
      term_blocks[[nb]]$rows <- c(term_blocks[[nb]]$rows, length(rows))
      if (!isTRUE(rt$is_reference)) {
        term_blocks[[nb]]$levels <- c(term_blocks[[nb]]$levels, length(rows))
      }
    }
  }

  body <- if (length(rows)) {
    do.call(rbind, rows)
  } else {
    # A fit-only table: the header of the columns, then its fit
    # statistics alone.
    .cells_row(
      stats::setNames(
        rep(list(character(0)), length(col_spec) + 1L),
        c(.REG_KEY_VARIABLE, vapply(col_spec, `[[`, character(1), "col_name"))
      )
    )
  }
  sep <- ci_bracket_separator(decimal_mark)
  for (col in intersect(.reg_ci_col_names(col_spec), names(body))) {
    body[[col]] <- .ci_sep_column(body[[col]], sep)
  }

  body <- .reg_lift_term_cells(
    body,
    term_blocks,
    .reg_term_level_cols(col_spec),
    is_empty = function(v) is.na(v) | !nzchar(trimws(v))
  )

  # `ci_layout` / `se_layout = "below"`: under a row that shows an
  # estimate with its SE or interval, a row for the SE, then one for the
  # interval, in the estimate's column (`.reg_below_char_insert()`). Read
  # once the term-level cells sit on their header, so that the rows follow
  # the cells.
  below_groups <- if (!fit_only) {
    .reg_inline_groups(col_spec, ci_layout, se_layout, layout = "below")
  }
  below_rows <- integer(0)
  if (length(below_groups)) {
    ins <- .reg_below_char_insert(body, below_groups, decimal_mark, align)
    body <- ins$body
    thr_sep <- ins$at[thr_sep]
    below_rows <- setdiff(seq_len(nrow(body)), ins$at)
  }

  # Prepend outcome row when applicable (Q11b \u2013 multi-DV display).
  # The row prints the explicit `outcome_labels` only.
  #
  # When the outcomes were lifted into the spanner labels above, the
  # body Outcome row would just repeat the spanner. Suppress it.
  effective_outcome_labels <- if (isTRUE(labels_from_outcomes)) {
    FALSE
  } else {
    outcome_labels
  }
  outcome_row <- build_outcome_row(
    outcome_labels = effective_outcome_labels,
    model_ids = model_ids,
    label_map = label_map,
    col_spec = col_spec
  )
  if (!is.null(outcome_row)) {
    body <- rbind(outcome_row, body)
    if (length(thr_sep)) {
      thr_sep <- thr_sep + 1L
    }
    below_rows <- below_rows + 1L
  }

  # Append fit-stats rows below the body (one per requested token).
  # group_sep_rows attr tells the printer where the body ends and the
  # fit-stats footer begins. Already-prepended outcome row is part of
  # the body so its index is folded in via nrow(body).
  # The rows of `add_rows` open that block, above the fit statistics, and
  # form it alone when the body shows none.
  fit_stats <- aligned$fit_stats_aligned
  group_sep <- integer(0)
  fit_rows <- list()
  if (
    length(show_fit_stats) > 0L && !is.null(fit_stats) && nrow(fit_stats) > 0L
  ) {
    fit_rows <- build_fit_stats_rows(
      fit_stats,
      show_fit_stats,
      model_ids,
      label_map,
      col_spec = col_spec,
      digits = digits,
      fit_digits = fit_digits,
      ic_digits = ic_digits,
      p_digits = p_digits,
      decimal_mark = decimal_mark,
      n_groups_by_model = aligned$n_groups_by_model,
      fixef_by_model = aligned$fixef_by_model,
      blank_models = aligned$blank_fit_stats_models,
      labels = labels
    )
  }
  fit_rows <- c(build_added_rows(add_rows, model_ids, col_spec), fit_rows)
  # The rows of that block, whose text cells stay out of the alignment of
  # the numbers (`.reg_align_with_text()`).
  bottom_rows <- nrow(body) + seq_along(fit_rows)
  if (length(fit_rows) > 0L) {
    # No rule above the fit statistics of a fit-only table, unless the
    # Outcome row of `outcome_labels` is: nothing else is above them.
    if (!fit_only || nrow(body) > 0L) {
      group_sep <- nrow(body) + 1L
    }
    body <- rbind(body, do.call(rbind, fit_rows))
  }

  # `ci_layout` / `se_layout = "inline"`: the SE and the interval join the
  # cell of their estimate. The typed view keeps their columns
  # (`col_spec`, unchanged), the console body and its spec lose them.
  inline_groups <- if (!fit_only) {
    .reg_inline_groups(col_spec, ci_layout, se_layout)
  }

  # ---- Structured (typed) view -------------------------------------------
  # Engines (Excel, gt, tinytable, flextable, clipboard) consume this
  # directly instead of re-parsing the character body. The character
  # body above is the primary return value (display representation:
  # stars suffixes, en-dash for reference rows, "[L, U]" bracketed CI,
  # APA-padded p-values). Programmatic access to raw numerics + per-cell
  # markers is via `attr(body, "structured")` (or the user-facing
  # accessor `as_structured()`, exported separately).
  structured <- build_structured_body(
    aligned = aligned,
    show_columns = show_columns,
    show_fit_stats = show_fit_stats,
    reference_style = reference_style,
    factor_layout = factor_layout,
    ci_level = ci_level,
    digits = digits,
    p_digits = p_digits,
    effect_size_digits = effect_size_digits,
    fit_digits = fit_digits,
    ic_digits = ic_digits,
    decimal_mark = decimal_mark,
    reference_label = reference_label,
    outcome_labels = outcome_labels,
    labels_from_outcomes = labels_from_outcomes,
    model_ids = model_ids,
    label_map = label_map,
    col_spec = col_spec,
    labels = labels,
    ci_label = spicy_str(ci_label_key),
    model_outcomes = model_outcomes,
    model_outcome_labels = model_outcome_labels,
    stars_map = stars_map,
    re_columns = re_columns,
    fit_only = fit_only,
    add_rows = add_rows,
    ci_layout = ci_layout,
    inline_groups = inline_groups,
    below_groups = below_groups
  )
  # The aligners take the significance marker of each cell from it: the
  # typed view holds the rows of the console body, one for one.
  star_markers <- structured$stars$markers %||% list()

  # Apply decimal alignment to numeric cells (default). CI-bracket
  # cells (`"[LL, UL]"`) get the dedicated `align_ci_strings()`
  # helper, which decimal-aligns LL and UL independently inside
  # the brackets, so `[`, the LL `.`, the separator, the UL `.`,
  # and `]` all sit in fixed horizontal positions across rows.
  # Single-value numeric cells use the standard
  # `decimal_align_strings()`. Other modes are passed through to
  # the print engine via the `align` attribute and applied at
  # output-dispatch time.
  # The Outcome row is text that the console prints across the columns of
  # each model: it takes no part in the alignment of the numbers.
  if (identical(align, "decimal")) {
    body <- .reg_align_char_body(
      body,
      .reg_ci_col_names(col_spec),
      decimal_mark,
      rows = setdiff(seq_len(nrow(body)), seq_len(!is.null(outcome_row))),
      text_rows = bottom_rows,
      split_rows = below_rows,
      stars = star_markers
    )
  }
  shown <- .reg_inline_char_body(
    body,
    col_spec,
    inline_groups,
    decimal_mark,
    rows = setdiff(seq_len(nrow(body)), seq_len(!is.null(outcome_row))),
    text_rows = bottom_rows,
    align = align,
    split_rows = below_rows,
    stars = star_markers
  )
  # The SE and interval columns of "below" leave the body likewise.
  shown <- .reg_below_drop_cols(shown$body, shown$col_spec, below_groups)
  body <- shown$body

  attr(body, "title") <- title
  attr(body, "note") <- note
  attr(body, "col_spec") <- shown$col_spec
  attr(body, "group_sep_rows") <- group_sep
  attr(body, "section_sep_rows") <- thr_sep
  attr(body, "align") <- align
  attr(body, "decimal_mark") <- decimal_mark
  # A fit-only table heads each column with its model: no group to span.
  attr(body, "spanners") <- if (!fit_only) {
    build_model_spanners(body, shown$col_spec, label_map)
  }
  attr(body, "spicy_plot") <- attr(structured, "plot", exact = TRUE)
  attr(structured, "plot") <- NULL
  attr(body, "structured") <- structured

  body
}

# The columns of a fit-only table (`show_columns = "none"`): one per
# model, token "value", headed by the model's label. The name is the
# label the column names carry (`model_keys`, English defaults), which a
# model or an outcome named like a key column of the typed body or of
# `as.data.frame()` ("level", "label", ...) would overwrite: it then
# takes the `.2` suffix of `make_unique_col_name()`, its header unchanged.
.reg_fit_only_col_spec <- function(model_ids, label_map, model_keys) {
  keys <- c(
    .REG_KEY_VARIABLE,
    .STRUCT_META_COLS,
    "variable",
    "label",
    "level"
  )
  out <- lapply(keys, function(k) list(col_name = k))
  for (i in seq_along(model_ids)) {
    out[[length(out) + 1L]] <- list(
      col_name = make_unique_col_name(out, model_keys[[i]]),
      display_label = label_map[[model_ids[[i]]]],
      token = "value",
      model_id = model_ids[[i]],
      estimate_type = NA_character_,
      fields = character(0),
      outcome_level = NA_character_
    )
  }
  out[-seq_along(keys)]
}


# The bracketed-interval columns of a display body: the col_spec entries
# whose fields are c("ci_low", "ci_high").
.reg_ci_col_names <- function(col_spec) {
  ci_cols <- vapply(
    col_spec,
    function(cs) {
      identical(cs$fields, c("ci_low", "ci_high"))
    },
    logical(1)
  )
  vapply(col_spec[ci_cols], `[[`, character(1), "col_name")
}

# ---- ci_layout / se_layout = "inline" --------------------------------------

# The tokens of a standard error, which `se_layout` sets out.
.REG_SE_TOKENS <- c("se", "ame_se", "rmst_se", "risk_diff_se")

# The statistics that `ci_layout = "inline"` and `se_layout = "inline"`
# set in the cell of their estimate: for each estimate column (B, beta,
# AME, RMST, risk difference, partial effect size), the SE and the
# interval of the same model, estimate and outcome category. A statistic
# whose estimate the table does not show keeps a column of its own. One
# entry per estimate that takes a statistic: the columns (`anchor`, `se`,
# `ci`, NULL when absent), the header of the cell (`label`): the
# estimate's, then the SE's between parentheses and the interval's between
# the brackets of the style, "B (SE) [95% CI]", each as the table heads it
# (`column_labels` included), the category of a per-category column
# after them; and its column name (`name`), composed alike from the
# English headers, the model's label before it. With `layout = "below"`,
# the statistics set on rows of their own under their estimate, by the
# same rule (the header and the name are then not used).
.reg_inline_groups <- function(
  col_spec,
  ci_layout,
  se_layout,
  layout = "inline"
) {
  se_on <- identical(se_layout, layout)
  ci_on <- identical(ci_layout, layout)
  if ((!se_on && !ci_on) || length(col_spec) == 0L) {
    return(list())
  }
  key <- vapply(
    col_spec,
    function(cs) {
      paste(
        cs$model_id,
        paste(cs$estimate_type, collapse = "+"),
        cs$outcome_level %||% NA_character_,
        sep = "\r"
      )
    },
    character(1)
  )
  has <- function(i, f) identical(col_spec[[i]]$fields, f)
  first <- function(idx) if (length(idx)) idx[[1L]]
  br <- .style_ci_brackets()
  compose <- function(est, se, ci, level, fmt) {
    if (!is.null(se)) {
      est <- fmt("header_inline_se", est, se)
    }
    if (!is.null(ci)) {
      est <- fmt("header_inline_ci", est, br[[1L]], ci, br[[2L]])
    }
    if (!is.na(level)) {
      est <- fmt("header_ame_by_category", est, level)
    }
    est
  }
  names_cs <- vapply(col_spec, `[[`, character(1), "col_name")
  out <- list()
  for (a in seq_along(col_spec)) {
    if (!has(a, "estimate")) {
      next
    }
    same <- which(key == key[[a]])
    se <- if (se_on) first(same[vapply(same, has, logical(1), "se")])
    ci <- if (ci_on) {
      first(same[vapply(same, has, logical(1), c("ci_low", "ci_high"))])
    }
    if (is.null(se) && is.null(ci)) {
      next
    }
    lab <- function(i, f) if (!is.null(i)) col_spec[[i]][[f]]
    anchor <- col_spec[[a]]
    level <- anchor$outcome_level %||% NA_character_
    name <- compose(
      anchor$stat_name %||% anchor$col_name,
      lab(se, "stat_name"),
      lab(ci, "stat_name"),
      level,
      .spicy_fmt_en
    )
    if (nzchar(anchor$model_key %||% "")) {
      name <- .spicy_fmt_en("header_model_prefixed", anchor$model_key, name)
    }
    # A name taken by another column of the table takes the suffix of
    # `make_unique_col_name()`.
    if (name %in% names_cs[-c(a, se, ci)]) {
      name <- make_unique_col_name(col_spec, name) # nocov
    }
    out[[length(out) + 1L]] <- list(
      anchor = anchor$col_name,
      se = lab(se, "col_name"),
      ci = lab(ci, "col_name"),
      label = compose(
        anchor$stat_label %||% anchor$display_label,
        lab(se, "stat_label"),
        lab(ci, "stat_label"),
        level,
        spicy_fmt
      ),
      name = name
    )
  }
  out
}

# A statistic that `ci_layout` / `se_layout = "inline"` would set in the
# cell of its estimate, or `"below"` under it, in a table that does not
# show that estimate,
# keeps a column of its own, an interval joined: said once per table,
# naming the columns. `struct` is the typed view of the table.
.reg_warn_inline_orphans <- function(struct, ci_layout, se_layout, panel) {
  meta <- struct$col_meta
  taken <- unlist(lapply(meta, function(m) c(m$in_cell$se, m$below$se)))
  set_out <- c("inline", "below")
  se <- character(0)
  if (se_layout %in% set_out) {
    se <- names(Filter(
      function(m) isTRUE(m$token %in% .REG_SE_TOKENS),
      meta
    ))
    se <- setdiff(se, taken)
  }
  ci <- character(0)
  if (ci_layout %in% set_out) {
    ci <- unlist(lapply(struct$ci_pairs, function(p) {
      if (identical(p$layout, "joined")) p$name
    }))
  }
  se_cols <- unique(vapply(
    se,
    function(nm) meta[[nm]]$display_label %||% nm,
    character(1)
  ))
  ci_cols <- unique(vapply(
    struct$ci_pairs[vapply(
      struct$ci_pairs,
      function(p) {
        isTRUE(p$name %in% ci)
      },
      logical(1)
    )],
    function(p) p$label %||% p$name,
    character(1)
  ))
  if (length(se_cols) + length(ci_cols) == 0L) {
    return(invisible(NULL))
  }
  # One sentence per value of the arguments, with its verb: a statistic
  # joins the cell of its estimate ("inline") or stands under it
  # ("below").
  say <- function(args, cols, layout) {
    sprintf(
      "%s: the table shows no estimate for %s to %s.",
      paste(args, collapse = " and "),
      paste0("`", cols, "`", collapse = ", "),
      if (identical(layout, "inline")) "join" else "stand under"
    )
  }
  said <- if (
    length(se_cols) && length(ci_cols) && identical(se_layout, ci_layout)
  ) {
    say(
      c(
        sprintf("`se_layout = \"%s\"`", se_layout),
        sprintf("`ci_layout = \"%s\"`", ci_layout)
      ),
      c(se_cols, ci_cols),
      se_layout
    )
  } else {
    c(
      if (length(se_cols)) {
        say(sprintf("`se_layout = \"%s\"`", se_layout), se_cols, se_layout)
      },
      if (length(ci_cols)) {
        say(sprintf("`ci_layout = \"%s\"`", ci_layout), ci_cols, ci_layout)
      }
    )
  }
  spicy_warn(
    c(
      paste(said, collapse = " "),
      "i" = if (length(ci)) {
        paste(
          "Each keeps a column of its own; an interval prints in one cell,",
          "as under `ci_layout = \"joined\"`."
        )
      } else {
        "Each keeps a column of its own."
      }
    ),
    class = "spicy_ignored_arg",
    spicy_gather = .reg_gather(panel, "inline_orphans", every = TRUE)
  )
}

# The cells of `.reg_inline_groups()` in the console's character body:
# the estimate, then its SE between parentheses, then its interval
# (`.reg_inline_compose()`). `rows` are the rows aligned (the Outcome row
# is not), `text_rows` those whose text stays out of the alignment of the
# numbers. The SE and interval columns leave the body and `col_spec`,
# whose estimate takes the header of the cell. The parts of each cell,
# unaligned, stay on the body (`spicy_inline_parts`), for a stacked table
# to align them across its panels. `stars` as in `.reg_align_char_body()`.
.reg_inline_char_body <- function(
  body,
  col_spec,
  groups,
  decimal_mark,
  rows,
  text_rows = integer(0),
  align = "decimal",
  split_rows = integer(0),
  stars = list()
) {
  if (length(groups) == 0L) {
    return(list(body = body, col_spec = col_spec))
  }
  dash <- spicy_str("cell_undefined")
  names_cs <- vapply(col_spec, `[[`, character(1), "col_name")
  drop <- character(0)
  parts <- list()
  for (g in groups) {
    p <- list(est = trimws(body[[g$anchor]]))
    if (!is.null(g$se)) {
      p$se <- trimws(body[[g$se]])
      drop <- c(drop, g$se)
    }
    if (!is.null(g$ci)) {
      p$ci <- trimws(body[[g$ci]])
      drop <- c(drop, g$ci)
    }
    text <- rows %in% text_rows & .reg_is_text_cell(p$est[rows])
    mk <- .reg_star_rows(
      stars,
      g$anchor,
      nrow(body),
      rows,
      logical(length(rows))
    )
    body[[g$anchor]][rows] <- .reg_inline_compose(
      p$est[rows],
      p$se[rows],
      p$ci[rows],
      decimal_mark,
      text = text,
      align = align,
      split = rows %in% split_rows,
      stars = mk
    )
    parts[[g$anchor]] <- p
    at <- match(g$anchor, names_cs)
    col_spec[[at]]$display_label <- g$label
    col_spec[[at]]$inline <- TRUE
  }
  keep <- !names_cs %in% drop
  body <- body[, !names(body) %in% drop, drop = FALSE]
  attr(body, "spicy_inline_parts") <- parts
  list(body = body, col_spec = col_spec[keep])
}

# One column of cells that hold their estimate's SE or interval, from the
# parts, unaligned: `est` the estimates (and the other cells of the
# column, a fit statistic, a dash), `se` the SEs between parentheses and
# `ci` the intervals, NULL when the cell has none; `text` marks the text
# cells of the rows below the coefficients. Under `align = "decimal"`,
# each part is aligned among the cells of the column (the estimates and
# the SEs on their decimal mark, the intervals on their brackets), so the
# parts line up down the column, and the parts follow the estimates, not
# the widest cell of the column (a change test with its df, "12.38 (1,
# 29)"): the room the cells with parts share on the right of their
# estimates is taken off. Otherwise the parts are set one after the
# other, and the engine places the cell. A reference level keeps its dash
# alone.
.reg_inline_compose <- function(
  est,
  se,
  ci,
  decimal_mark,
  text,
  align,
  split = NULL,
  stars = NULL
) {
  dash <- spicy_str("cell_undefined")
  ref <- est == dash
  dec <- identical(align, "decimal")
  pad_right <- function(v) {
    w <- safe_glyph_width(v)
    w[!nzchar(v)] <- 0L
    paste0(v, strrep(" ", max(0L, w) - w))
  }
  if (dec) {
    # The statistics below their estimate (`split`) set their units
    # under the estimate's when they have no decimal mark; `stars`, the
    # marker of each estimate, counts after its units.
    split <- if (any(split)) split[!text]
    stars <- if (!is.null(stars)) stars[!text]
    est <- .reg_align_with_text(
      est,
      text,
      function(v) {
        decimal_align_strings(
          v,
          decimal_mark = decimal_mark,
          df_suffix = TRUE,
          split_number = split,
          stars = stars
        )
      },
      decimal_mark = decimal_mark
    )
  }
  tail <- character(length(est))
  on <- logical(length(est))
  for (k in c("se", "ci")) {
    v <- list(se = se, ci = ci)[[k]]
    if (is.null(v)) {
      next
    }
    # A part reduced to a dash (an undefined SE or interval of a variance
    # component) is not printed after a number: its place stays blank, so
    # that no dash reads as a range between the estimate and the interval.
    v[ref | v == dash] <- ""
    on <- on | nzchar(v)
    # An SE goes between parentheses, aligned inside them on the left; the
    # padding on its right (a wider SE in scientific notation) goes after
    # the closing parenthesis.
    num <- identical(k, "se") & nzchar(v)
    if (dec) {
      v <- if (identical(k, "ci")) {
        align_ci_strings(v, decimal_mark = decimal_mark)
      } else {
        v <- decimal_align_strings(v, decimal_mark = decimal_mark)
        core <- sub(" +$", "", v)
        pad <- strrep(" ", nchar(v) - nchar(core))
        ifelse(num, paste0("(", core, ")", pad), paste0(" ", v, " "))
      }
      tail <- paste(tail, pad_right(v))
    } else {
      v[num] <- paste0("(", v[num], ")")
      tail <- ifelse(nzchar(v), paste(tail, v), tail)
    }
  }
  if (any(on)) {
    if (dec) {
      spare <- nchar(est[on]) - nchar(sub("\\s+$", "", est[on]))
      est[on] <- substr(est[on], 1L, nchar(est[on]) - min(spare))
    }
    est[on] <- paste0(est[on], tail[on])
  }
  if (dec) pad_right(est) else est
}

# ---- ci_layout / se_layout = "below" ---------------------------------------

# The roles of the rows `se_layout` / `ci_layout = "below"` set under an
# estimate, its SE then its interval.
.REG_BELOW_ROLES <- c("below_se", "below_ci")

# The statistics a row sets on rows of their own below it: "se" when one
# of the estimates of `groups` (`.reg_inline_groups(layout = "below")`)
# shows its SE on the row, then "ci" when one shows its interval. A cell
# blank or holding a dash (a reference level, an undefined statistic)
# shows none: a factor header, a reference level and a row of a model
# without the term open no row. `has(col)` says whether the cell of column
# `col` (a column of the `col_spec`) holds a number.
.reg_below_kinds <- function(groups, has) {
  out <- character(0)
  for (k in c("se", "ci")) {
    on <- vapply(
      groups,
      function(g) !is.null(g[[k]]) && has(g$anchor) && has(g[[k]]),
      logical(1)
    )
    if (any(on)) {
      out <- c(out, k)
    }
  }
  out
}

# The rows of `.reg_below_kinds()` in the console's character body, the
# rows of the terms (before the Outcome row and the fit statistics): each
# row below an estimate holds in the estimate's column its SE between
# parentheses or its interval, blank where that model shows none, and
# nothing else. Under `align = "decimal"` the intervals are aligned among
# themselves on their brackets; the column is aligned afterwards as one
# column of numbers, so that the decimal mark of a statistic falls under
# that of its estimate, its parenthesis or bracket outside. `at` is the
# new index of each row of `body`.
.reg_below_char_insert <- function(body, groups, decimal_mark, align) {
  dash <- spicy_str("cell_undefined")
  num_at <- function(v) {
    v <- trimws(as.character(v))
    !is.na(v) & nzchar(v) & v != dash
  }
  kinds <- lapply(seq_len(nrow(body)), function(i) {
    .reg_below_kinds(groups, function(col) num_at(body[[col]][[i]]))
  })
  n_below <- lengths(kinds)
  if (!any(n_below > 0L)) {
    return(list(body = body, at = seq_len(nrow(body))))
  }
  src <- rep(seq_len(nrow(body)), 1L + n_below)
  kind <- unlist(lapply(kinds, function(k) c("", k)))
  out <- body[src, , drop = FALSE]
  rownames(out) <- NULL
  below <- nzchar(kind)
  for (nm in names(out)) {
    out[[nm]][below] <- ""
  }
  for (g in groups) {
    for (k in c("se", "ci")) {
      col <- g[[k]]
      rows <- which(kind == k)
      if (is.null(col) || length(rows) == 0L) {
        next
      }
      v <- trimws(as.character(body[[col]][src[rows]]))
      num <- num_at(v)
      v[!num] <- ""
      if (identical(k, "se")) {
        v[num] <- paste0("(", v[num], ")")
      } else if (any(num) && identical(align, "decimal")) {
        v[num] <- trimws(align_ci_strings(v[num], decimal_mark = decimal_mark))
      }
      out[[g$anchor]][rows] <- v
    }
  }
  list(body = out, at = which(!below))
}

# The display body and its `col_spec` without the SE and interval columns
# of `groups` (`.reg_inline_groups(layout = "below")`), set under their
# estimates; the parts of the composed cells stay on the body.
.reg_below_drop_cols <- function(body, col_spec, groups) {
  drop <- unlist(lapply(groups, function(g) c(g$se, g$ci)))
  if (length(drop) == 0L) {
    return(list(body = body, col_spec = col_spec))
  }
  parts <- attr(body, "spicy_inline_parts", exact = TRUE)
  names_cs <- vapply(col_spec, `[[`, character(1), "col_name")
  body <- body[, !names(body) %in% drop, drop = FALSE]
  attr(body, "spicy_inline_parts") <- parts
  list(body = body, col_spec = col_spec[!names_cs %in% drop])
}

# The intervals of the rows below their estimates in a column of a
# stacked console body, aligned again among themselves on their brackets
# across the panels (`is_ci`: the rows of role "below_ci"), before the
# column is aligned as one.
.reg_below_ci_realign <- function(v, is_ci, decimal_mark) {
  at <- which(is_ci & !is.na(v) & nzchar(trimws(v)))
  if (length(at)) {
    v[at] <- trimws(align_ci_strings(
      trimws(v[at]),
      decimal_mark = decimal_mark
    ))
  }
  v
}

# The sign around a statistic, as the note words it, from its two
# delimiters: parentheses, brackets, braces, else the two signs named.
.reg_sign_phrase <- function(signs) {
  key <- switch(
    paste(signs, collapse = ""),
    "()" = "note_sign_parentheses",
    "[]" = "note_sign_brackets",
    "{}" = "note_sign_braces",
    NA_character_
  )
  if (is.na(key)) {
    spicy_fmt("note_sign_other", signs[[1L]], signs[[2L]])
  } else {
    spicy_str(key)
  }
}

# The sentence of `se_layout` / `ci_layout = "below"`: the statistics set
# under their estimate, named as the table heads them, and the sign that
# holds them: "Standard errors in parentheses. 95% CIs in brackets." When
# both are in the same sign, the sentence gives the order of their rows:
# "Standard errors, then 95% CIs, in parentheses." Read from the groups
# the table set (`col_meta$below` of the typed view `struct`), so a
# statistic is named only when a row below holds it: an SE left in its
# column, its estimate not shown, is not. An SE under its default header
# is named "Standard errors", one the user relabeled (`column_labels =
# c(se = "Robust SE")`) by its header as typed; an interval under its
# default header (`ci_text`, "95% CI", "90% CrI") is named in the plural,
# a relabeled one as typed.
build_below_footer_block <- function(struct, ci_text, column_labels = NULL) {
  meta <- struct$col_meta
  groups <- Filter(Negate(is.null), lapply(meta, `[[`, "below"))
  if (length(groups) == 0L) {
    return(NULL)
  }
  # The names of the statistics of the columns `cols`: the default one,
  # or the headers the user gave to their tokens.
  named <- function(cols, default) {
    if (length(cols) == 0L) {
      return(NULL)
    }
    tk <- unique(vapply(
      cols,
      function(nm) meta[[nm]]$token %||% NA_character_,
      character(1)
    ))
    lab <- vapply(
      tk,
      function(t) {
        if (isTRUE(t %in% names(column_labels))) {
          column_labels[[t]]
        } else {
          NA_character_
        }
      },
      character(1)
    )
    .join_note_vars(unique(ifelse(is.na(lab), default, lab)))
  }
  # A statistic no row below holds (every estimate dropped or hidden) is
  # not named.
  role <- struct$body[[".row_role"]]
  with_se <- Filter(function(g) !is.null(g$se), groups)[
    any(role == "below_se")
  ]
  with_ci <- Filter(function(g) !is.null(g$ci), groups)[
    any(role == "below_ci")
  ]
  se_txt <- named(
    unlist(lapply(with_se, `[[`, "se")),
    spicy_str("note_below_se_name")
  )
  ci_txt <- named(
    unlist(lapply(with_ci, function(g) g$ci[[1L]])),
    spicy_fmt("note_below_ci_plural", ci_text)
  )
  se_signs <- if (length(with_se)) with_se[[1L]]$se_brackets
  ci_signs <- if (length(with_ci)) with_ci[[1L]]$brackets
  if (!is.null(se_txt) && !is.null(ci_txt) && identical(se_signs, ci_signs)) {
    return(spicy_fmt(
      "note_below_both",
      se_txt,
      ci_txt,
      .reg_sign_phrase(se_signs)
    ))
  }
  c(
    if (!is.null(se_txt)) {
      spicy_fmt("note_below_one", se_txt, .reg_sign_phrase(se_signs))
    },
    if (!is.null(ci_txt)) {
      spicy_fmt("note_below_one", ci_txt, .reg_sign_phrase(ci_signs))
    }
  )
}

# For each row of a typed body whose roles are `role`, the row its
# statistics belong to: itself, or for a row of `.REG_BELOW_ROLES` the
# last row above it that is not one.
.reg_below_parent <- function(role) {
  idx <- seq_along(role)
  idx[role %in% .REG_BELOW_ROLES] <- 0L
  as.integer(cummax(idx))
}

# Decimal alignment of the value cells of a display body, column by
# column: `align_ci_strings()` for the bracketed interval columns
# (`ci_col_names`), which aligns the two bounds inside the brackets,
# `decimal_align_strings()` for the others. `rows` are the rows aligned
# together: every row of a table; the rows of a stacked table but its
# header rows, so that its panels align as one column. `stars` holds the
# significance markers of the typed view (`struct$stars$markers`), by
# column, one per row of the body.
.reg_align_char_body <- function(
  body,
  ci_col_names,
  decimal_mark,
  rows = seq_len(nrow(body)),
  text_rows = integer(0),
  split_rows = integer(0),
  stars = list()
) {
  for (col in setdiff(names(body), .REG_KEY_VARIABLE)) {
    vals <- body[[col]][rows]
    text <- rows %in% text_rows & .reg_is_text_cell(vals)
    # The statistics below their estimate (`split_rows`) set their units
    # under the estimate's when they have no decimal mark.
    split <- rows %in% split_rows
    split <- if (any(split)) split[!text]
    # The significance marker of each cell (`stars`, by column, one per
    # row of the body).
    mk <- .reg_star_rows(stars, col, nrow(body), rows, text)
    body[[col]][rows] <- .reg_align_with_text(
      vals,
      text,
      function(v) {
        if (col %in% ci_col_names) {
          align_ci_strings(v, decimal_mark = decimal_mark)
        } else {
          decimal_align_strings(
            v,
            decimal_mark = decimal_mark,
            df_suffix = TRUE,
            split_number = split,
            stars = mk
          )
        }
      },
      decimal_mark = decimal_mark
    )
  }
  body
}

# The markers of column `col` in `stars` (by column, one per row of a body
# of `n` rows), for the cells aligned: those of `rows` but the text cells
# (`text`). NULL when the column has none.
.reg_star_rows <- function(stars, col, n, rows, text) {
  mk <- stars[[col]]
  if (length(mk) != n) {
    return(NULL)
  }
  mk[rows][!text]
}

# The text of the rows below the coefficients -- a row of `add_rows`, the
# "Yes" / "No" of the fixed-effects block -- in a column of numbers, in
# the console. A number of those rows ("12", "0.50") is aligned as the
# others are; a text takes no part in that alignment, so it never widens
# the column unless it is longer than the numbers. It is centered on the
# decimal mark, as published tables center "Yes" (fixest's `etable()`,
# siunitx S columns), by the placement `decimal_align_strings()` gives a
# placeholder; in a column of integers it is set flush right with them.
# A text longer than the numbers widens the column: it fills the cell,
# and the block of numbers is centered under it. `text` marks the text
# cells, `align` aligns the others, `decimal_mark` is the mark.
.reg_align_with_text <- function(values, text, align, decimal_mark = ".") {
  if (!any(text)) {
    return(align(values))
  }
  out <- values
  out[!text] <- align(values[!text])
  num <- out[!text]
  num <- num[nzchar(trimws(num))]
  num_w <- max(0L, if (length(num)) safe_glyph_width(num))
  g <- safe_glyph_width(values[text])
  width <- max(num_w, g)
  # The column of the decimal mark in the aligned numbers.
  pos <- regexpr(decimal_mark, num, fixed = TRUE)
  mark <- if (any(pos > 0L)) max(pos[pos > 0L]) else NA_integer_
  shift <- (width - num_w) %/% 2L
  sp <- function(n) strrep(" ", n)
  filled <- !text & nzchar(trimws(out))
  out[filled] <- paste0(sp(shift), out[filled], sp(width - num_w - shift))
  out[text] <- vapply(
    seq_along(g),
    function(i) {
      left <- if (g[[i]] > num_w) {
        (width - g[[i]]) %/% 2L
      } else if (is.na(mark)) {
        shift + num_w - g[[i]]
      } else {
        l <- mark - 1L - (g[[i]] - 1L) %/% 2L
        if (l < 0L || l + g[[i]] > num_w) {
          l <- (num_w - g[[i]]) %/% 2L
        }
        shift + l
      }
      paste0(sp(left), values[text][[i]], sp(width - g[[i]] - left))
    },
    character(1)
  )
  out
}

# The rows of a typed body below the coefficients: the rows of
# `add_rows`, the fit statistics and the fixed-effects block.
.reg_bottom_rows <- function(sbody) {
  which(
    sbody[[".row_role"]] %in%
      c("added", "fit_stat") |
      sbody[[".variable"]] %in% "fixed_effects"
  )
}

# A cell holding text, not a number nor the dash of an undefined value:
# no digit-led number with its marks, sign, "<" bound or df suffix.
.reg_is_text_cell <- function(x) {
  x <- trimws(gsub("\u2007", " ", as.character(x), fixed = TRUE))
  core <- sub(" \\([^()]*\\)$", "", x)
  nzchar(x) &
    !is.na(x) &
    x != spicy_str("cell_undefined") &
    !grepl("^[<>]?[-+\u2212]?[0-9.,]+([ \u00A0\u202F\u2009'][0-9]+)*%?$", core)
}


# ---- Multi-model column spanners -----------------------------------------

# The column groups of a multi-model table, keyed on `model_id` and
# built by POSITION. A model owns the columns whose model_id it is; the
# label is only ever written on top, once the range is fixed. Two models
# can therefore never end up sharing a range, whatever their labels say.
#
# This is the shared body of the two spanner builders -- the char body's
# (below) and the typed view's (`.build_structured_spanners()`). They
# used to carry a loop each, keyed on the LABEL, and disagreed the
# moment two labels coincided: one assigned `out[[label]]` twice and
# kept the last model, the other unioned both models into one
# non-contiguous set. `validate_resolved_model_labels()` now makes that
# input unreachable; this makes the divergence unrepresentable.
#
# `model_id_at_col`: one entry per OUTPUT column, in output order,
# naming the model that column belongs to -- NA for the columns that
# belong to none (the leading "Variable" column, and anything the
# caller could not place). The returned indices index that vector, so
# each caller passes the shape its own consumer reads.
#
# Result order is column order, which is model order: gt numbers its
# spanner ids `model_span_<k>` and flextable keys `model<k>` off this
# position.
.model_spanner_ranges <- function(model_id_at_col, label_map) {
  placed <- !is.na(model_id_at_col)
  out <- list()
  labs <- character(0)
  for (m_id in unique(model_id_at_col[placed])) {
    lbl <- label_map[[m_id]]
    if (!nzchar(lbl)) {
      next
    }
    idx <- which(placed & model_id_at_col == m_id)
    # Spanners must be contiguous; build_column_spec emits columns in
    # model order so this holds by construction. Defensive check kept
    # so a future reordering surfaces loudly rather than handing an
    # engine a set it will improvise over.
    if (any(diff(idx) != 1L)) {
      next
    }
    out[[length(out) + 1L]] <- as.integer(idx)
    labs <- c(labs, lbl)
  }
  names(out) <- labs
  out
}

# Compute the column-group spanner spec consumed by the print method
# and the rich-output dispatchers. Returns NULL when there is nothing
# to span (single model, or all model labels empty).
#
# Output: a named list `label -> integer body-column indices`. Indices
# point into `body` (so they include the leading "Variable" column at
# position 1, which is excluded from every spanner).
build_model_spanners <- function(body, col_spec, label_map) {
  # nocov start - defensive: empty col_spec is rejected upstream by
  # validate_show_columns(); a single-model label_map is handled by
  # the `<= 1` distinct-label early return below.
  if (length(col_spec) == 0L) {
    return(NULL)
  }
  # nocov end
  labels <- unique(unname(label_map))
  if (length(labels) <= 1L) {
    return(NULL)
  }
  if (!any(nzchar(labels))) {
    return(NULL) # nocov - single-model has labels = ""; multi-model always has nzchar names via auto-fill
  }

  # One model_id per body column, in body order: the spec's columns
  # placed where the body actually put them, everything else (the
  # "Variable" column, any spec column the body dropped) left NA.
  spec_names <- vapply(col_spec, `[[`, character(1), "col_name")
  spec_model <- vapply(col_spec, `[[`, character(1), "model_id")
  pos <- match(spec_names, names(body))
  model_id_at_col <- rep(NA_character_, ncol(body))
  model_id_at_col[pos[!is.na(pos)]] <- spec_model[!is.na(pos)]

  out <- .model_spanner_ranges(model_id_at_col, label_map)
  if (!length(out)) NULL else out
}


# The term-level tests each model carries, by model id: "partial_f",
# "partial_chi2", both (a table of outcomes, whose models share one
# column), or NA for a model with no term-test row.
.reg_model_term_tests <- function(coefs, model_ids) {
  out <- lapply(model_ids, function(m) {
    tests <- .partial_p_tests(coefs[coefs$model_id == m, , drop = FALSE])
    if (length(tests)) tests else NA_character_
  })
  setNames(out, model_ids)
}

# ---- Column spec ---------------------------------------------------------

# For each requested token build a column descriptor:
#   list(col_name, display_label, token, model_id, estimate_type, fields,
#        outcome_level)
# `model_ids`     : vector of model IDs (long format keys)
# `label_map`     : named character vector mapping model_id \u2192 label
# `key_map`       : the same for the column NAMES (`model_keys` of
#                   render_regression_table(), English defaults)
#
# `col_name` is the column's programmatic name -- what `as.data.frame()`
# publishes, the key of `col_meta`, the stem of the typed sub-columns
# ("95% CI: LL") -- and is worded from the English registry in every
# language. `display_label` is the header a reader sees and follows
# `options(spicy.language)`. One builder, run twice with two resolvers
# and nothing else different, so both runs list the same columns in the
# same order. `.spicy_str_en()` keeps the user's `options(spicy.labels)`
# live, so an English table is byte-identical. The name keeps the point
# in its coverage percentage ("97.5% CI") whatever `decimal_mark`; the
# header follows the mark ("97,5% CI").
build_column_spec <- function(
  show_columns,
  model_ids,
  label_map,
  ...,
  decimal_mark = ".",
  key_map = label_map
) {
  shown <- .column_spec_pass(
    show_columns,
    model_ids,
    label_map,
    ...,
    decimal_mark = decimal_mark,
    lab = spicy_str,
    lab_fmt = spicy_fmt
  )
  named <- .column_spec_pass(
    show_columns,
    model_ids,
    key_map,
    ...,
    decimal_mark = ".",
    lab = .spicy_str_en,
    lab_fmt = .spicy_fmt_en
  )
  # An AME column shown without the `ame` column names the AME in its
  # header ("AME p"); the column key stays the bare one ("p.2").
  bare_ame <- !("ame" %in% show_columns)
  for (i in seq_along(shown)) {
    shown[[i]]$col_name <- named[[i]]$col_name
    # The same in English, for the name of a cell of several statistics.
    shown[[i]]$stat_name <- named[[i]]$stat_label
    shown[[i]]$model_key <- named[[i]]$model_label
    if (
      bare_ame &&
        identical(shown[[i]]$estimate_type, "ame") &&
        !isTRUE(shown[[i]]$user_label)
    ) {
      shown[[i]]$display_label <- spicy_fmt(
        "header_ame_qualified",
        spicy_str("header_ame"),
        shown[[i]]$display_label
      )
      # The interval spanner of the rich engines (regression_structured.R).
      if (length(shown[[i]]$fields) == 2L) {
        shown[[i]]$ci_label <- shown[[i]]$display_label
      }
    }
  }
  shown
}

.column_spec_pass <- function(
  show_columns,
  model_ids,
  label_map,
  ci_level = 0.95,
  ci_label_key = "header_ci_label_confidence",
  model_exp_headers = NULL,
  models_with_exp_beta = NULL,
  model_stat_headers = NULL,
  ame_categories = NULL,
  models_with_n = NULL,
  models_with_r2 = NULL,
  estimand_horizons = NULL,
  decimal_mark = ".",
  column_labels = NULL,
  model_term_tests = NULL,
  lab,
  lab_fmt
) {
  # NULL (direct/legacy callers): keep the "n" column for every model.
  if (is.null(models_with_n)) {
    models_with_n <- model_ids
  }
  if (is.null(models_with_r2)) {
    models_with_r2 <- model_ids
  }
  if (is.null(estimand_horizons)) {
    estimand_horizons <- list()
  }
  # The term-level tests of each model, "partial_f" or "partial_chi2"
  # (`.reg_model_term_tests()`). A model without one heads its empty
  # `partial_p` column as the first model that has one does.
  term_tests <- lapply(setNames(model_ids, model_ids), function(m) {
    model_term_tests[[m]] %||% NA_character_
  })
  no_test <- is.na(vapply(term_tests, `[[`, character(1), 1L))
  term_tests[no_test] <- c(term_tests[!no_test], "partial_f")[1L]
  # The coverage percentage follows `decimal_mark` (decision 27) in the
  # header; build_column_spec() runs the name pass with the point.
  ci_pct <- .ci_pct_display(ci_level, decimal_mark)
  if (is.null(model_exp_headers)) {
    model_exp_headers <- setNames(
      rep(NA_character_, length(model_ids)),
      model_ids
    )
  }
  if (is.null(model_stat_headers)) {
    model_stat_headers <- setNames(
      rep(NA_character_, length(model_ids)),
      model_ids
    )
  }
  ci_hdr <- lab_fmt("header_ci_spanner", ci_pct, lab(ci_label_key))
  base <- list(
    # B-coefficient family \u2013 atomic, one cell = one component.
    # Per-row N: the fit sample size of each univariable model, on its
    # predictor's row or the header of its factor
    # (.reg_lift_term_cells()). Models without
    # per-row N data (n_obs all NA) drop the column for their group
    # (models_with_n): their single n is a fit-stat row instead.
    n = list(
      estimate_type = "B",
      fields = "n_obs",
      header_short = lab("header_n_lower")
    ),
    # Outcome event counts "events/total" per factor level (reference row
    # included), model totals on continuous rows. Binomial outcomes
    # only -- the orchestrator gate errors otherwise.
    n_events = list(
      estimate_type = "B",
      fields = c("events", "events_n"),
      header_short = lab("header_events_n")
    ),
    b = list(
      estimate_type = "B",
      fields = "estimate",
      header_short = lab("header_b")
    ),
    se = list(
      estimate_type = "B",
      fields = "se",
      header_short = lab("header_se")
    ),
    ci = list(
      estimate_type = "B",
      fields = c("ci_low", "ci_high"),
      header_short = ci_hdr
    ),
    t = list(
      estimate_type = "B",
      fields = "statistic",
      header_short = lab("symbol_t")
    ),
    # Beside `p_adj`, `p` shows the p-value before `p_adjust`.
    p = list(
      estimate_type = "B",
      fields = if ("p_adj" %in% show_columns) "p_unadjusted" else "p_value",
      header_short = lab("header_p")
    ),
    p_adj = list(
      estimate_type = "B",
      fields = "p_value",
      header_short = lab("header_p_adj")
    ),
    # The df of each coefficient's test, the `df` of tidy(): blank under
    # a z test (`format_cell_value()`).
    df = list(
      estimate_type = "B",
      fields = "df",
      header_short = lab("header_df")
    ),
    # The fraction of missing information of a pooled model.
    fmi = list(
      estimate_type = "B",
      fields = "fmi",
      header_short = lab("header_fmi")
    ),
    # Probability of direction (Bayesian fits): share of posterior
    # draws on the dominant side of zero, range [0.5, 1].
    pd = list(
      estimate_type = "B",
      fields = "pd",
      header_short = lab("header_pd")
    ),
    # Per-parameter sampler diagnostics (BARG steps 2.B / 2.C:
    # convergence and resolution for every parameter).
    rhat = list(
      estimate_type = "B",
      fields = "rhat",
      header_short = lab("header_rhat")
    ),
    ess_bulk = list(
      estimate_type = "B",
      fields = "ess_bulk",
      header_short = lab("header_ess_bulk")
    ),
    ess_tail = list(
      estimate_type = "B",
      fields = "ess_tail",
      header_short = lab("header_ess_tail")
    ),
    # MCSE of the displayed posterior median (Bayesian Workflow
    # sec. 11.6: the criterion for how many digits are honest).
    mcse = list(
      estimate_type = "B",
      fields = "mcse",
      header_short = lab("header_mcse")
    ),
    beta = list(
      estimate_type = "beta",
      fields = "estimate",
      header_short = lab("symbol_beta")
    ),
    # AME family \u2013 split (was bundled "value [CI]" in <= 0.11).
    # Convention: only the estimate column itself ("AME") carries the
    # estimate-type label; SE / CI / p sub-columns are LEFT NAKED
    # ("SE", "95% CI", "p"). Adjacency to the "AME" anchor disambiguates
    # them from the corresponding columns in a parallel B-block. This
    # matches Stata's `margins`, gtsummary, modelsummary, APA tables,
    # and standard regression-table reporting convention. The trade-off
    # is that user-specified `show_columns` orderings that interleave
    # the two blocks (e.g. requesting `c("B", "p_ame", "SE_b")`) become
    # the user's responsibility -- the structured body schema
    # guarantees canonical intra-block order
    # (estimate -> SE -> 95% CI -> p) for the standard column groups
    # (`all_b`, `all_ame`).
    # Survival estimands: the anchor headers carry the horizon
    # (`estimand_horizons`), the sub-columns stay naked like AME's.
    #
    # The horizon is written with `.estimand_horizon_str()` and the mark
    # of the pass: the header a reader sees follows `decimal_mark`, as
    # the note does ("dRMST (365,25)" over "[0 ; 365,25]", decision 15 of
    # 2026-12-18), while the name pass of build_column_spec() runs with
    # the point, so the column key ("dRMST (365.25)" in `as.data.frame()`,
    # `output = "data.frame"`, the structured `body`, `col_meta`) keeps
    # `.ci_pct_str()`'s doctrine.
    rmst = list(
      estimate_type = "rmst",
      fields = "estimate",
      header_short = if (!is.null(estimand_horizons$tau)) {
        lab_fmt(
          "header_rmst",
          .estimand_horizon_str(estimand_horizons$tau, decimal_mark)
        )
      } else {
        lab("header_rmst_no_horizon") # nocov
      }
    ),
    rmst_se = list(
      estimate_type = "rmst",
      fields = "se",
      header_short = lab("header_se")
    ),
    rmst_ci = list(
      estimate_type = "rmst",
      fields = c("ci_low", "ci_high"),
      header_short = ci_hdr
    ),
    rmst_p = list(
      estimate_type = "rmst",
      fields = "p_value",
      header_short = lab("header_p")
    ),
    risk_diff = list(
      estimate_type = "risk_diff",
      fields = "estimate",
      header_short = if (!is.null(estimand_horizons$at_time)) {
        lab_fmt(
          "header_risk_diff",
          .estimand_horizon_str(estimand_horizons$at_time, decimal_mark)
        )
      } else {
        lab("header_risk_diff_no_horizon") # nocov
      }
    ),
    risk_diff_se = list(
      estimate_type = "risk_diff",
      fields = "se",
      header_short = lab("header_se")
    ),
    risk_diff_ci = list(
      estimate_type = "risk_diff",
      fields = c("ci_low", "ci_high"),
      header_short = ci_hdr
    ),
    risk_diff_p = list(
      estimate_type = "risk_diff",
      fields = "p_value",
      header_short = lab("header_p")
    ),
    ame = list(
      estimate_type = "ame",
      fields = "estimate",
      header_short = lab("header_ame")
    ),
    ame_se = list(
      estimate_type = "ame",
      fields = "se",
      header_short = lab("header_se")
    ),
    ame_ci = list(
      estimate_type = "ame",
      fields = c("ci_low", "ci_high"),
      header_short = ci_hdr
    ),
    ame_p = list(
      estimate_type = "ame",
      fields = "p_value",
      header_short = lab("header_p")
    ),
    ame_df = list(
      estimate_type = "ame",
      fields = "df",
      header_short = lab("header_df")
    ),
    # Model-level variance explained, per fit. Populated by the
    # univariable screen (one fit per predictor block), where the
    # question "how much of the outcome does this predictor explain on
    # its own" has one answer per block; dropped for models whose R^2
    # is a single model-level number (fit-statistics rows instead). The
    # keys are the ones `fit_stat_label()` reads for those rows.
    r2 = list(
      estimate_type = "B",
      fields = "r2",
      header_short = lab("symbol_r2")
    ),
    adj_r2 = list(
      estimate_type = "B",
      fields = "adj_r2",
      header_short = lab("fitstat_adj_r2")
    ),
    # Partial-variance-explained \u2013 split (was bundled too).
    partial_f2 = list(
      estimate_type = "partial_f2",
      fields = "estimate",
      header_short = lab("symbol_f2_partial")
    ),
    partial_f2_ci = list(
      estimate_type = "partial_f2",
      fields = c("ci_low", "ci_high"),
      header_short = lab_fmt(
        "header_with_ci_suffix",
        lab("symbol_f2_partial"),
        ci_hdr
      )
    ),
    partial_eta2 = list(
      estimate_type = "partial_eta2",
      fields = "estimate",
      header_short = lab("symbol_eta_sq_partial")
    ),
    partial_eta2_ci = list(
      estimate_type = "partial_eta2",
      fields = c("ci_low", "ci_high"),
      header_short = lab_fmt(
        "header_with_ci_suffix",
        lab("symbol_eta_sq_partial"),
        ci_hdr
      )
    ),
    partial_omega2 = list(
      estimate_type = "partial_omega2",
      fields = "estimate",
      header_short = lab("symbol_omega_sq_partial")
    ),
    partial_omega2_ci = list(
      estimate_type = "partial_omega2",
      fields = c("ci_low", "ci_high"),
      header_short = lab_fmt(
        "header_with_ci_suffix",
        lab("symbol_omega_sq_partial"),
        ci_hdr
      )
    ),
    # Partial chi-square (glm) \u2013 kept BUNDLED as "value (df)".
    # That's the universal reporting convention "chi2(df) = value".
    partial_chi2 = list(
      estimate_type = "partial_chi2",
      fields = c("estimate", "df"),
      header_short = lab("symbol_chi_sq")
    ),
    # Its twin for an lm and a glm whose dispersion is estimated: the
    # partial F, bundled with both of its df, "value (q, df)", as Stata
    # prints F(q, df) and SAS its Num DF and Den DF.
    partial_f = list(
      estimate_type = "partial_f",
      fields = c("estimate", "df", "df_residual"),
      header_short = lab("symbol_f")
    ),
    # The p-value of the term-level test, on the rows of whichever test
    # the fit carries. Its header names that test, per model
    # (`model_term_tests`, below), so that it never reads as the p of a
    # coefficient.
    partial_p = list(
      estimate_type = .TERM_TEST_TYPES,
      fields = "p_value",
      header_short = lab("header_p")
    ),
    # The variance inflation factor of the term (R/regression_vif.R).
    vif = list(
      estimate_type = "vif",
      fields = "estimate",
      header_short = lab("header_vif")
    )
  )

  out <- list()
  for (m_id in model_ids) {
    m_lbl <- label_map[[m_id]]
    exp_hdr <- model_exp_headers[[m_id]]
    stat_hdr <- model_stat_headers[[m_id]]
    for (tk in show_columns) {
      desc <- base[[tk]]
      if (is.null(desc)) {
        next
      }
      # All-empty per-model N column: drop it for this model group
      # (see the models_with_n comment at the call site).
      if (identical(tk, "n") && !(m_id %in% models_with_n)) {
        next
      }
      # Same treatment for the per-fit R^2 columns (see models_with_r2).
      if (tk %in% c("r2", "adj_r2") && !(m_id %in% models_with_r2)) {
        next
      }
      # Per-model B-header rebrand under exponentiate (Step 2 / glm).
      # Per-model statistic header: the "t" token displays the model's
      # actual reference distribution ("z" for z-asymptotic classes).
      header_short <- if (
        identical(tk, "b") &&
          !is.na(exp_hdr) &&
          nzchar(exp_hdr)
      ) {
        exp_hdr
      } else if (identical(tk, "beta") && m_id %in% models_with_exp_beta) {
        lab("header_exp_beta")
      } else if (
        identical(tk, "t") &&
          !is.na(stat_hdr) &&
          nzchar(stat_hdr)
      ) {
        stat_hdr
      } else if (identical(tk, "partial_p")) {
        # "p (F)" or "p (chi2)"; "p adj. (F)" beside `p_adj`, as below.
        .partial_p_header(term_tests[[m_id]], show_columns, lab, lab_fmt)
      } else if (
        tk %in% c("ame_p", "rmst_p", "risk_diff_p") && "p_adj" %in% show_columns
      ) {
        # Beside `p_adj`, every column of adjusted p-values says so.
        lab("header_p_adj")
      } else {
        desc$header_short
      }
      # `column_labels`: the user's header, as typed, in every model.
      user_label <- if (tk %in% names(column_labels)) {
        column_labels[[tk]]
      }
      if (!is.null(user_label)) {
        header_short <- user_label
      }

      # Per-category AME pivot: when this model carries per-category AME rows
      # (ordinal / multinomial), an AME-family token expands into ONE column
      # per outcome category (predictors stay rows, categories become columns
      # -- the field-standard matrix layout). Each column is tagged with its
      # `outcome_level` so build_body_row() pulls the right cell. Single-outcome
      # models (cats empty) keep the original single AME column.
      cats <- if (identical(desc$estimate_type, "ame")) {
        ame_categories[[m_id]] %||% character(0)
      } else {
        character(0)
      }
      col_variants <- if (length(cats) > 0L) {
        lapply(cats, function(ct) {
          list(
            hs = lab_fmt("header_ame_by_category", header_short, ct),
            outcome_level = ct
          )
        })
      } else {
        list(list(hs = header_short, outcome_level = NA_character_))
      }

      for (cv in col_variants) {
        header <- if (nzchar(m_lbl)) {
          lab_fmt("header_model_prefixed", m_lbl, cv$hs)
        } else {
          cv$hs
        }
        out[[length(out) + 1L]] <- list(
          col_name = make_unique_col_name(out, header),
          # `display_label` is the bare header text BEFORE dedup
          # suffix (`.2`, `.3` ...). It's what engines should show in
          # spanner labels; `col_name` is the internal data-frame key
          # and may end in `.N` when the same `header_short` (e.g.
          # "SE", "p") is requested across two blocks (B + AME). The
          # multi-model `Model X: ` prefix is also dropped -- the
          # prefix is reattached separately by the model-spanner row.
          display_label = cv$hs,
          token = tk,
          model_id = m_id,
          estimate_type = desc$estimate_type,
          fields = desc$fields,
          outcome_level = cv$outcome_level,
          # The header of the statistic alone, before its category, and
          # the label of its model, from which `.reg_inline_groups()`
          # composes the header of a cell that holds several statistics.
          # An interval's is the interval's, "95% CI", whatever its column
          # says ("f2 95% CI").
          stat_label = if (
            is.null(user_label) &&
              identical(desc$fields, c("ci_low", "ci_high"))
          ) {
            ci_hdr
          } else {
            header_short
          },
          model_label = m_lbl
        )
        if (!is.null(user_label)) {
          out[[length(out)]]$user_label <- TRUE
          # A relabeled interval heads its group with the user's text;
          # its bounds keep "LL" and "UL".
          if (identical(desc$fields, c("ci_low", "ci_high"))) {
            out[[length(out)]]$ci_label <- cv$hs
          }
        }
      }
    }
  }
  out
}

# Two columns of one model under one header, one of them named by
# `column_labels`, would read alike: refused, naming both tokens. The
# headers spicy gives alone may repeat ("p" over the B and the AME
# p-values), the place of the column telling them apart.
.reg_check_column_label_clash <- function(
  col_spec,
  call = rlang::caller_env()
) {
  user <- vapply(col_spec, function(cs) isTRUE(cs$user_label), logical(1))
  if (!any(user)) {
    return(invisible(NULL))
  }
  key <- vapply(
    col_spec,
    function(cs) paste(cs$model_id, cs$outcome_level %||% NA, sep = "\r"),
    character(1)
  )
  lab <- vapply(col_spec, `[[`, character(1), "display_label")
  tok <- vapply(col_spec, `[[`, character(1), "token")
  for (i in which(user)) {
    j <- which(key == key[[i]] & lab == lab[[i]] & seq_along(lab) != i)
    if (length(j)) {
      pair <- sort(unique(c(tok[[i]], tok[j])))
      spicy_abort(
        c(
          sprintf(
            "`column_labels` gives the columns %s the same header, %s.",
            paste0("`", pair, "`", collapse = " and "),
            .quote_val(lab[[i]])
          ),
          "i" = "Give each column a header of its own."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  invisible(NULL)
}

make_unique_col_name <- function(spec_so_far, candidate) {
  used <- vapply(spec_so_far, `[[`, character(1), "col_name")
  if (!candidate %in% used) {
    return(candidate)
  }
  k <- 2L
  repeat {
    new_name <- paste0(candidate, ".", k)
    if (!new_name %in% used) {
      return(new_name)
    }
    k <- k + 1L
  }
}


# ---- Body row builder ----------------------------------------------------

# One row of the character body from its cells, named by column. Not
# `as.data.frame()`: it passes the names through a call, which translates
# them to the native encoding, and a column named with a Greek letter
# (beta, partial eta-squared, chi-square) warned "unable to translate"
# in a locale that is not UTF-8.
.cells_row <- function(cells) list2DF(cells)

build_body_row <- function(
  term_row,
  coefs,
  col_spec,
  model_ids,
  label_map,
  show_columns,
  reference_label,
  reference_style,
  group_factor_levels,
  stars_map,
  digits,
  p_digits,
  effect_size_digits,
  fit_digits = 2L,
  decimal_mark,
  labels,
  re_columns = c("est", "se", "ci"),
  summed = NULL
) {
  cells <- list(
    Variable = format_term_label(
      term_row,
      reference_label,
      reference_style,
      group_factor_levels,
      labels
    )
  )

  for (cs in col_spec) {
    # Random-effect variance rows (estimate_type = "vc") render in the primary
    # B (estimate / SE / CI) columns: a variance component is not a coefficient
    # (kept as its own token so exp / standardize skip it) but it displays on
    # the same estimate/SE/CI axis. Alias "vc" to the "B" column here, and
    # the edf of a GAM's smooth term ("edf"), which the block caption names.
    et_match <- if (identical(cs$estimate_type, "B")) {
      c("B", "vc", "edf")
    } else {
      cs$estimate_type
    }
    long_row <- coefs[
      coefs$model_id == cs$model_id &
        coefs$term == term_row$term &
        coefs$estimate_type %in% et_match &
        (!identical(cs$token, "partial_p") | .partial_p_rows(coefs)),
      ,
      drop = FALSE
    ]
    # Per-category AME columns are tagged with an `outcome_level`; narrow to
    # that category so each column pulls its own cell. A NULL/NA tag (B columns,
    # single-outcome AME) leaves the match untouched.
    if (
      !is.null(cs$outcome_level) &&
        !is.na(cs$outcome_level) &&
        "outcome_level" %in% names(long_row) &&
        nrow(long_row) > 0L
    ) {
      long_row <- long_row[
        long_row$outcome_level %in% cs$outcome_level,
        ,
        drop = FALSE
      ]
    }
    # When the row's term does NOT exist in this model's coefs,
    # leave the cell BLANK -- regardless of whether the term is a
    # reference level for some other model. Previously the en-dash
    # was applied globally on `term_row$is_reference`, which produced
    # an inconsistent multi-model display: a factor missing from a
    # given model showed en-dashes on its reference row but blanks
    # on its non-reference rows. The convention now matches
    # modelsummary / gtsummary / parameters / Stata `esttab`: when
    # the factor is absent from a model, ALL its rows (ref + non-ref)
    # are blank in that model's columns.
    if (nrow(long_row) == 0L) {
      cells[[cs$col_name]] <- ""
      next
    }
    # Per-model reference check. The factor IS in this model and
    # this row is its reference level here -- en-dash conveys
    # "reference, no estimate by design". Event counts are exempt:
    # they are DATA about the level, not an estimate, and the
    # reference category's events/total is exactly what STROBE item 16
    # asks readers to see (gtsummary's add_nevent shows it too).
    if (
      isTRUE(long_row$is_reference[1L]) &&
        !identical(cs$token, "n_events")
    ) {
      # A row the models disagree on is unmarked; this model's cell says
      # the level is its reference (`.reg_term_meta()`).
      mark <- .reg_ref_cell_mark(cs, reference_label, term_row, summed)
      cells[[cs$col_name]] <- if (is.na(mark)) {
        spicy_str("cell_undefined")
      } else {
        mark
      }
      next
    }
    # Variance-component cells no number expresses (see
    # `.vc_cell_undefined()`): the deselected `re_columns`, the t/z a
    # variance component has none of, and the SE / CI / estimate that is
    # simply not computable for this component. The SAME predicate feeds
    # build_structured_body(), so the character body and the typed body
    # can no longer disagree about where the dash goes.
    if (.vc_cell_undefined(long_row, cs, re_columns)) {
      cells[[cs$col_name]] <- spicy_str("cell_undefined")
      next
    }
    cells[[cs$col_name]] <- format_cell_value(
      long_row,
      cs,
      stars_map = stars_map,
      digits = digits,
      p_digits = p_digits,
      effect_size_digits = effect_size_digits,
      fit_digits = fit_digits,
      decimal_mark = decimal_mark,
      show_columns = show_columns
    )
  }

  .cells_row(cells)
}


# ---- Undefined variance-component cells (shared predicate) ---------------

# Fields whose console rendering of an NA is a BLANK, not an en-dash: an
# NA there means "same fit as the block's first row", "this diagnostic
# does not apply", or "there is no count for this row" -- never "the
# number exists but could not be computed". Kept beside the branches of
# format_cell_value() that implement them.
.blank_on_na_fields <- function() {
  c(
    "n_obs",
    "r2",
    "adj_r2",
    "fmi",
    "pd",
    "ess_bulk",
    "ess_tail",
    "rhat",
    "mcse",
    "events",
    "events_n"
  )
}

# TRUE when the console renders an en-dash on a variance-component cell
# because the statistic APPLIES to the row but no number expresses it.
# Two causes, both display-relevant and neither visible in the typed
# value alone:
#
#   * the user deselected the column for random effects (`re_columns`),
#     or asked for a t/z a variance component has none of -- the value
#     may well exist, and stays in the typed body and in
#     `broom::tidy()`;
#   * the value is not computable for this component (profile / Wald SE
#     unavailable, CI bounds missing).
#
# Shared by build_body_row() (character body) and
# build_structured_body() (typed body): the console used to draw the
# dash while every structured-driven engine left the cell blank, because
# each side owned its own copy of the rule.
.vc_cell_undefined <- function(
  long_row,
  cs,
  re_columns = c("est", "se", "ci")
) {
  # The smooth-term row of a GAM: its chi-square or F has no place under
  # a t / z header, so the statistic cell is undefined (the value stays in
  # `tidy()`). Its other cells follow the generic NA rule.
  # The df column follows the t column: no t, no df.
  if (identical(long_row$estimate_type[1L], "edf")) {
    return(cs$token %in% c("t", "df"))
  }
  # An empty match yields NA here, which is not "vc": a cell whose term
  # is absent from the model is blank, never a dash.
  if (!identical(long_row$estimate_type[1L], "vc")) {
    return(FALSE)
  }
  tk <- cs$token
  if (tk %in% c("t", "df")) {
    return(TRUE)
  }
  if (identical(tk, "se") && !"se" %in% re_columns) {
    return(TRUE)
  }
  if (identical(tk, "ci") && !"ci" %in% re_columns) {
    return(TRUE)
  }
  flds <- cs$fields
  if (identical(flds, c("ci_low", "ci_high"))) {
    return(is.na(long_row$ci_low[1L]) || is.na(long_row$ci_high[1L]))
  }
  fld <- flds[1L]
  fld %in%
    names(long_row) &&
    !fld %in% .blank_on_na_fields() &&
    is.na(long_row[[fld]][1L])
}


# ---- Cell formatter ------------------------------------------------------

# The degrees of freedom a test cell prints after its statistic: " (2)"
# for a chi-square, " (2, 28)" for an F, "" without df. A whole df prints
# as an integer, without a thousands separator; a fractional one (the HTZ
# denominator of a CR2 Wald F, the Df of a gam) with one decimal in the
# table's mark, " (2, 2.6)", " (2, 2,6)" in French -- the rule of the
# df of table_continuous_lm()'s test header (`format_df()` inside
# `.lm_test_render()`), with the mark of table_continuous()'s F(d1, d2).
# The partial chi-square and partial F cells, the change-test rows and
# the literal of their Excel number format share it.
.format_df_suffix <- function(df, decimal_mark = ".") {
  if (length(df) == 0L) {
    return("")
  }
  txt <- vapply(df, .format_df_number, character(1), decimal_mark)
  paste0(" (", paste(txt, collapse = ", "), ")")
}

# One df as `.format_df_suffix()` prints it: "28", "6.8" ("6,8").
.format_df_number <- function(d, decimal_mark = ".") {
  if (isTRUE(abs(d - round(d)) < 1e-8)) {
    return(as.character(as.integer(round(d))))
  }
  chartr(
    ".",
    decimal_mark,
    formatC(d, format = "f", digits = 1L, decimal.mark = ".")
  )
}

format_cell_value <- function(
  long_row,
  cs,
  stars_map,
  digits,
  p_digits,
  effect_size_digits,
  fit_digits = 2L,
  decimal_mark,
  show_columns
) {
  tk <- cs$token
  # The term-level tests (partial F, partial chi-square) are test
  # statistics: `digits`, as t, z and the change rows of the footer.
  is_es <- tk %in% .PARTIAL_VARIANCE_ES_TOKENS
  digits_to_use <- if (is_es) {
    effect_size_digits
  } else if (tk %in% c("r2", "adj_r2")) {
    # Same knob as the R^2 fit-statistics ROW of the multivariable
    # model beside it (`fit_digits`, default 2): one statistic, one
    # precision, whichever layout it lands in.
    fit_digits
  } else {
    digits
  }

  # Compact "value (df)" rendering for partial_chi2 (Phase 3 Step 3) \u2013
  # the `car::Anova` display convention. Df sits in parens to
  # disambiguate factor terms (k-1 df) from numeric terms (1 df)
  # without burning an extra column. The partial F adds its residual
  # df, "value (q, df)". A whole df prints as an integer, a non-integer
  # one with one decimal (`.format_df_suffix()`).
  if (
    length(cs$fields) >= 2L &&
      identical(cs$fields[1:2], c("estimate", "df"))
  ) {
    est <- long_row$estimate[1]
    if (is.na(est)) {
      return(spicy_str("cell_undefined"))
    }
    df_val <- vapply(
      cs$fields[-1L],
      function(f) as.numeric(long_row[[f]][1]),
      numeric(1)
    )
    df_val <- df_val[!is.na(df_val)]
    val_str <- format_number(est, digits_to_use, decimal_mark)
    return(paste0(val_str, .format_df_suffix(df_val, decimal_mark)))
  }

  # Outcome event counts: "events/total" (STROBE item 16 / NEJM
  # "no. of events/total no." style). Both integers; blank (not
  # en-dash) when the frame carries no event data for the row.
  if (
    length(cs$fields) == 2L &&
      identical(cs$fields, c("events", "events_n"))
  ) {
    ev <- long_row$events[1]
    nn <- long_row$events_n[1]
    if (is.na(ev) || is.na(nn)) {
      return("")
    }
    return(paste0(.fmt_count(ev), "/", .fmt_count(nn)))
  }

  # CI-only rendering: "[lo, hi]" -- shared by `ci`, `ame_ci`,
  # `partial_f2_ci`, `partial_eta2_ci`, `partial_omega2_ci`.
  if (
    length(cs$fields) == 2L &&
      identical(cs$fields, c("ci_low", "ci_high"))
  ) {
    lo <- long_row$ci_low[1]
    hi <- long_row$ci_high[1]
    if (is.na(lo) || is.na(hi)) {
      return(spicy_str("cell_undefined"))
    }
    ci_sep <- .ci_sep_between(ci_bracket_separator(decimal_mark), lo, hi)
    ci_brackets <- .style_ci_brackets()
    # A bound keeps the sign of a zero: it says which side of zero.
    return(paste0(
      ci_brackets[[1L]],
      format_number(lo, digits_to_use, decimal_mark, signed_zero = TRUE),
      ci_sep,
      format_number(hi, digits_to_use, decimal_mark, signed_zero = TRUE),
      ci_brackets[[2L]]
    ))
  }

  # Single-field cells
  field <- cs$fields
  val <- long_row[[field]][1]
  # A long frame built without the raw p-value reads the p-value itself.
  if (identical(field, "p_unadjusted") && is.null(val)) {
    # `p_adj` requires a method, and under one every frame carries
    # `p_unadjusted` (apply_p_adjust_to_frame_coefs()).
    val <- long_row$p_value[1] # nocov
  }
  # A row outside the adjusted family (an intercept, a cut-point) has no
  # adjusted p-value: its `p_adj` cell is blank.
  if (identical(tk, "p_adj") && isFALSE(long_row$p_in_family[1])) {
    return("")
  }
  # Per-row N: integer, and BLANK (not en-dash) when absent -- an NA
  # here means "same fit as the block first row", not "no value
  # exists for this cell".
  # Sampler-diagnostic fields: ESS renders as an integer (a sample
  # size), R-hat with 3 decimals (the 1.01 target needs them).
  # pd is a posterior probability: p-column style (p_digits decimals,
  # and the p column's leading-zero rule -- dropped under a point, kept
  # under a comma, unless a style says otherwise) -- its information
  # lives between .95 and 1, where the generic 2-decimal cell is blind
  # (".998" vs "1.00").
  if (field == "pd") {
    val <- long_row[[field]][1]
    if (!is.finite(val)) {
      return("")
    }
    out <- formatC(
      val,
      format = "f",
      digits = p_digits,
      decimal.mark = decimal_mark
    )
    return(.strip_leading_zero(
      out,
      decimal_mark,
      .style_bounded_leading_zero(decimal_mark)
    ))
  }
  if (field %in% c("ess_bulk", "ess_tail")) {
    val <- long_row[[field]][1]
    if (!is.finite(val)) {
      return("")
    }
    return(.fmt_count(round(val)))
  }
  if (field == "rhat") {
    val <- long_row[[field]][1]
    if (!is.finite(val)) {
      return("")
    }
    return(formatC(val, format = "f", digits = 3, decimal.mark = decimal_mark))
  }
  # MCSE spans orders of magnitude across coefficient scales (a
  # log-odds MCSE ~0.01, a reaction-time one ~1.5), so a fixed
  # decimal count misleads: render 2 significant digits, plain
  # notation.
  if (field == "mcse") {
    val <- long_row[[field]][1]
    if (!is.finite(val)) {
      return("")
    }
    # Two significant digits with trailing zeros kept ("0.10", not
    # "0.1"), plain notation; strip the bare trailing point that
    # flag = "#" leaves on integer-valued output.
    out <- sub(
      "\\.$",
      "",
      formatC(val, digits = 2, format = "g", flag = "#", decimal.mark = ".")
    )
    if (!identical(decimal_mark, ".")) {
      out <- sub(".", decimal_mark, out, fixed = TRUE) # nocov
    }
    return(out)
  }
  # In a table without a pooled model (a panel of a stack), no such column.
  if (field == "fmi" && !isTRUE(is.finite(long_row[["fmi"]][1L]))) {
    return("")
  }
  if (field == "n_obs") {
    return(.fmt_count(val))
  }
  # The df of the row's test: blank under a z test (Inf) or none.
  if (tk %in% c("df", "ame_df")) {
    if (!isTRUE(is.finite(val))) {
      return("")
    }
    return(.format_df_number(val, decimal_mark))
  }
  # Per-fit R^2: like the N cell, an NA means "same fit as the block's
  # first row", not "no value exists" -- blank, never an en-dash.
  if (field %in% c("r2", "adj_r2")) {
    if (is.na(val)) {
      return("")
    }
    return(format_number(val, digits_to_use, decimal_mark))
  }
  if (is.na(val)) {
    return(spicy_str("cell_undefined"))
  }

  if (field %in% c("p_value", "p_unadjusted")) {
    out <- format_p_value(val, decimal_mark = decimal_mark, digits = p_digits)
    # Stars belong on the estimate, never on the p column itself.
    return(out)
  }

  out <- format_number(val, digits_to_use, decimal_mark)

  # Stars suffix the displayed estimate. The token determines whose
  # p-value to use:
  #   * `b`    -> stars on B (always when B is shown). B is the
  #               raw coefficient on which the test is performed;
  #               this matches the dominant convention in published
  #               regression tables from SPSS, Stata (esttab) and
  #               SAS user workflows, and in the R ecosystem
  #               (modelsummary, gtsummary, parameters all star B
  #               by default).
  #   * `beta` -> stars on beta ONLY when B is not also shown. The
  #               standardized coefficient is a deterministic
  #               rescaling of B; its p-value is identical to B's
  #               (test statistic is invariant under linear
  #               rescaling). Adding stars on both B and beta cells
  #               of the same coefficient row is redundant; the
  #               convention is to anchor the significance signal
  #               on the raw coefficient and leave beta as the
  #               magnitude-comparison column without stars.
  #   * `ame`  -> stars on AME (uses AME's p_value via the upstream
  #               estimate_type filter). Stars on AME convey
  #               significance of the marginal effect -- the
  #               user-substantive quantity for `glm` and any model
  #               with interactions (Mood 2010; Long & Freese 2014
  #               sec 5.3).
  #
  # Stars are independent of whether the corresponding p column is
  # displayed in `show_columns`; their purpose is precisely to
  # convey significance compactly without spending a column on the
  # p-value.
  apply_stars <- !is.null(stars_map) &&
    ((tk == "b") ||
      (tk == "beta" && !"b" %in% show_columns) ||
      (tk == "ame"))
  # Never star a variance-component row: its optional p (re_test) is a
  # model-comparison chi-bar-squared test, not a coefficient test, and no
  # convention stars the random part. Nor an edf: it is no effect, and the
  # p of its smooth term has its own column.
  if (long_row$estimate_type[1L] %in% c("vc", "edf")) {
    apply_stars <- FALSE
  }
  if (apply_stars) {
    p_val <- long_row$p_value[1]
    out <- paste0(out, format_stars(p_val, stars_map))
  }
  out
}


# ---- Term label formatter ------------------------------------------------

# The outcome category a term is named after, as a multinomial model names
# its terms beside other models ("Tertiary: age", of `outcome_level`
# "Tertiary"); NA for any other term, an ordinal per-category AME
# included (its term is the predictor's, "age").
.reg_term_outcome_prefix <- function(terms, coefs) {
  vapply(
    terms,
    function(t) {
      ol <- unique(coefs$outcome_level[coefs$term %in% t])
      ol <- ol[!is.na(ol)]
      if (length(ol) == 1L && startsWith(t, paste0(ol, ": "))) {
        ol
      } else {
        NA_character_
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}

format_term_label <- function(
  term_row,
  reference_label,
  reference_style,
  group_factor_levels,
  labels
) {
  term <- term_row$term

  # A multinomial intercept ("Student: (Intercept)", grouped under
  # "(Intercept):") keeps its outcome-prefixed label.
  if (isTRUE(term_row$is_intercept) && is.na(term_row$factor_term)) {
    return(resolve_label("(Intercept)", labels))
  }
  if (isTRUE(term_row$is_reference)) {
    # A suffix that opens on punctuation attaches to the level with no
    # space: `reference_label = ", ref."` gives "T0 (2018), ref.".
    ref_sep <- if (grepl("^[,;:]", reference_label)) "" else " "
    lvl <- term_row$factor_level
    if (is.na(lvl) || !nzchar(lvl)) {
      lvl <- term
    }
    if (isTRUE(group_factor_levels)) {
      # Grouped: factor header carries var name \u2192 indent + bare level.
      # Label lookup tries the coef-style key (e.g. "cyl4") first so
      # users can relabel individual reference rows; falls back to
      # the bare factor_level string.
      lbl <- resolve_label(term, labels)
      if (identical(lbl, term)) {
        lbl <- .reg_component_level_display(lvl, term_row$factor_term, term)
      }
      return(paste0("  ", lbl, ref_sep, reference_label))
    }
    # Flat: no factor header \u2192 render as <var><level> (matching the
    # coef-name convention used for non-reference dummies). A row of a
    # component or of a linear predictor is named as its other levels, and
    # so is one of an outcome category ("b: sexMen").
    ft <- term_row$factor_term
    if (!is.na(term_row$outcome_prefix %||% NA_character_)) {
      lbl <- .reg_untick(resolve_label(term, labels))
      return(paste0(lbl, ref_sep, reference_label))
    }
    if (startsWith(term, .reg_block_prefix(ft))) {
      lvl <- .reg_component_level_display(lvl, ft, term, grouped = FALSE)
      lbl <- resolve_label(term, labels)
      if (identical(lbl, term)) {
        lbl <- paste0(.reg_flat_prefix(ft), lvl)
      }
      return(paste0(lbl, ref_sep, reference_label))
    }
    flat_key <- if (!is.na(ft) && nzchar(ft)) paste0(ft, lvl) else lvl
    flat_lbl <- resolve_label(flat_key, labels)
    if (identical(flat_lbl, flat_key) && !is.na(ft) && nzchar(ft)) {
      flat_lbl <- paste0(.reg_untick(ft), lvl)
    }
    return(paste0(flat_lbl, ref_sep, reference_label))
  }
  # Subordinate-block rows (ordinal thresholds, PPO non-proportional
  # effects, random-effect variance components) always render their display
  # label, even in the flat layout: their `term` is an internal key (e.g.
  # "re::Subject::Days") or a bare cut-point, not a coefficient name.
  # `labels` renames one under the name `keep` and `drop` know it by
  # (`.reg_filter_terms()`: "s(age)", "rho", "Precision::persons").
  if (.reg_is_block(term_row$factor_term)) {
    key <- .reg_filter_terms(term_row)
    if (key %in% names(labels)) {
      return(paste0(
        if (isTRUE(group_factor_levels)) "  " else "",
        labels[[key]]
      ))
    }
    lvl <- term_row$factor_level
    if (is.na(lvl) || !nzchar(lvl)) {
      lvl <- term
    }
    lvl <- .reg_component_level_display(
      lvl,
      term_row$factor_term,
      term,
      grouped = isTRUE(group_factor_levels)
    )
    pre <- if (isTRUE(group_factor_levels)) {
      "  "
    } else {
      .reg_flat_prefix(term_row$factor_term)
    }
    return(paste0(pre, .reg_untick(lvl)))
  }
  if (!is.na(term_row$factor_term) && isTRUE(group_factor_levels)) {
    lvl <- term_row$factor_level
    # A multinomial row under the header of its term ("age:",
    # "(Intercept):") is named by its outcome category alone; a factor
    # level keeps "category: level", which tells the levels apart.
    # `labels` cannot name such a row: "Student: age" is no term label
    # or coefficient name of the fit (`.reg_variable_labels()`).
    ol <- term_row$outcome_prefix %||% NA_character_
    if ((is.na(lvl) || !nzchar(lvl)) && !is.na(ol)) {
      return(paste0("  ", .reg_equation_display(ol)))
    }
    if (is.na(lvl) || !nzchar(lvl)) {
      lvl <- term
    }
    # Coef-style key first ("cyl6" \u2192 "6 cylinders"); otherwise the
    # bare factor level.
    lbl <- resolve_label(term, labels)
    if (identical(lbl, term)) {
      lbl <- .reg_component_level_display(lvl, term_row$factor_term, term)
    }
    return(paste0("  ", lbl))
  }
  lbl <- resolve_label(term, labels)
  if (identical(lbl, term) && !isTRUE(term_row$is_reference)) {
    lbl <- .reg_untick(term)
  }
  # Flat, a selection-model row keeps its equation in front ("selection:
  # age"), in the table language as under the grouped header.
  ol <- term_row$outcome_prefix %||% NA_character_
  if (identical(lbl, term) && !is.na(ol)) {
    lbl <- paste0(.reg_equation_prefix(ol), substring(term, nchar(ol) + 3L))
  }
  lbl
}

# The equation of a selection-model row under the header of its term,
# "selection" or "outcome", in the table language. Display only: the term
# keeps its prefix ("selection: educ") for keep, drop and tidy(). Any
# other prefix is a multinomial category, data shown as is; one literally
# named "selection" or "outcome" would be translated too, the prefix being
# a string, as the block identities are (`.reg_is_block()`).
.reg_equation_display <- function(ol) {
  key <- c(
    selection = "label_equation_selection",
    outcome = "label_equation_outcome"
  )[ol]
  if (is.na(key)) ol else spicy_str(key)
}

# What it is before the name of a row in a flat table: "selection: ".
.reg_equation_prefix <- function(ol) {
  disp <- .reg_equation_display(ol)
  if (identical(disp, ol)) {
    return(paste0(ol, ": "))
  }
  paste0(spicy_fmt("label_block_header", disp), " ")
}

# The level of a row of a component or of a linear predictor ("mined: no",
# of the term "Zero-inflation::minedno") is an identifier, the same in
# every language, which inline() and tidy() address. Its display takes
# the colon of the table language, as the factor header of the main
# block does ("mined\u00a0: no" in French): display only. A flat table
# writes the name of the coefficient, "minedno", as in its main block. The
# backticks of a non-syntactic variable are dropped, as in that block. A
# level of an i() factor of fixest ("f::a: b") is what follows "::".
.reg_component_level_display <- function(lvl, block, term, grouped = TRUE) {
  pre <- .reg_block_prefix(block)
  name <- substring(term, nchar(pre) + 1L)
  if (!startsWith(term, pre)) {
    # A contrast named by its whole coefficient (.spicy_factor_codings()),
    # or a coefficient of mlogit, shared by the alternatives ("price") or
    # under one of them ("income" of "income:boat").
    in_section <- term %in% c(lvl, paste0(lvl, ":", block))
    whole <- in_section || startsWith(lvl, block) %in% TRUE
    return(if (whole) .reg_untick(lvl) else lvl)
  }
  if (!grouped || lvl == name) {
    return(.reg_untick(name))
  }
  sub(": ", .reg_level_sep(), .reg_untick(lvl), fixed = TRUE)
}

# What names the part of the model a row belongs to in a flat table, which
# has no header: "Zero-inflation: " before a row of a component, a coefficient
# or a random effect, or of the scale effects, whose names are those of the
# main block, "loglink(sd)::" before one of a linear predictor. The rows of
# the other blocks ("lo | mi", "\u03C3 id x", "s(x)") are read without.
.reg_flat_prefix <- function(block) {
  if (!.reg_is_block(block)) {
    return(paste0(block, "::"))
  }
  if (block %in% .REG_BLOCKS_RE_PART) {
    block <- names(.REG_BLOCKS_RE_PART)[match(block, .REG_BLOCKS_RE_PART)]
  }
  read_alone <- c(
    .REG_BLOCK_SMOOTH,
    .REG_BLOCKS_AUX,
    .REG_BLOCK_NPO,
    .REG_BLOCK_THRESH,
    .REG_BLOCK_RE
  )
  if (block %in% read_alone) {
    return("")
  }
  paste0(.reg_block_label(block), .reg_level_sep())
}

# What stands between a variable and its level: ": ", in the table
# language.
.reg_level_sep <- function() {
  paste0(spicy_fmt("label_block_header", ""), " ")
}

# The labels of the rows by the key of the row: `labels` names a
# coefficient as its model does, and the aligner may have keyed its row
# otherwise (`.reg_key_rows()`). The row that then bears that name, a level
# of a factor whose coefficients are other contrasts, is not that
# coefficient and keeps its own. A level is named by its own name too, "ga",
# where no coefficient bears it. A `flat` table has no header to tell the
# contrast "g1" from the level "1" of `g`: the levels read "g: 1" there.
.reg_labels_on_rows <- function(labels, aligned, flat = FALSE) {
  keys <- aligned$coef_terms
  ca <- aligned$coefs_aligned
  named <- keys[keys$name %in% names(labels), , drop = FALSE]
  shown <- labels
  if (NROW(named) > 0L) {
    own <- !ca$is_reference & !ca$estimate_type %in% .CONTRAST_TYPES
    own <- ca$term[own & .reg_coef_terms(ca, keys) == ca$term]
    on_key <- stats::setNames(labels[named$name], named$key)
    shown <- labels[!names(labels) %in% setdiff(named$name, own)]
    shown <- c(shown, on_key[!names(on_key) %in% names(shown)])
  }
  if (!flat) {
    return(shown)
  }
  f <- ca$factor_term
  # The contrast "g1" reads by its name; a level may be named so too.
  whole <- ca$term %in%
    keys$key[!keys$of_coef] &
    ca$factor_level == .reg_coef_terms(ca, keys)
  whole <- whole %in% TRUE
  text <- .reg_untick(ca$factor_level)
  level <- f %in% f[whole] & !whole
  text[level] <- paste0(.reg_untick(f), .reg_level_sep(), text)[level]
  own <- stats::setNames(text, ca$term)[which(whole | level)]
  own <- own[!duplicated(names(own)) & !names(own) %in% names(shown)]
  c(shown, own)
}

# Look up a user-provided label for a term name; fall back to the
# raw term string when no override is given.
resolve_label <- function(term, labels) {
  if (!is.null(labels) && term %in% names(labels)) {
    return(labels[[term]])
  }
  term
}

# A term as the table shows it: the backticks R puts around a
# non-syntactic variable name (`` `revenu mensuel (CHF)` ``,
# `` log(`a b`) ``, `` `a b`:gu ``) are dropped. A backticked piece whose
# content is syntactic is no name R quoted (a level `` `v` `` in
# `` g`v` ``) and is kept. Display only: the term stays the identifier.
.reg_untick <- function(x) {
  vapply(
    x,
    function(s) {
      if (is.na(s) || !grepl("`", s, fixed = TRUE)) {
        return(s)
      }
      m <- gregexpr("`[^`]+`", s)
      regmatches(s, m) <- lapply(regmatches(s, m), function(q) {
        inner <- substr(q, 2L, nchar(q) - 1L)
        ifelse(make.names(inner) != inner, inner, q)
      })
      s
    },
    character(1),
    USE.NAMES = FALSE
  )
}


# ---- Variable labels (decision 54) ----------------------------------------

# How a regression table names its variables under `labels`: the contract
# of the descriptive tables (`resolve_variable_labels()`) applied to the
# outcomes and the terms of the fits. This is the one place where
# `labels` meets the fits, called once by table_regression() after the
# frames are built. It returns
#   * `outcomes`: the display of each frame's outcome, which the title and
#     the outcome-headed column groups print (stored as `info$dv_display`);
#   * `terms`: the named vector the renderer looks every row up in
#     (`format_term_label()`, `.reg_factor_header_text()`), or NULL.
# On the name base (`FALSE`, or a plain named vector with the option
# unset) both carry the user's entries alone, as before the contract. On
# the attribute base, a variable that enters a model as itself -- the
# outcome, a numeric term, the variable of a factor header -- shows its
# `label` attribute (`.reg_model_var_labels()`; for the outcome, the frame
# builder's reading, `info$dv_label`, comes first). A factor level or a
# transformed term (`log(income)`, `poly(age, 2)`) is not a variable and
# keeps its name, even where the model frame copied the attribute onto the
# transformed column, as `log()` does. An interaction is named from its
# parts, after this map (`.reg_interaction_labels()`). The user's
# entries win. A key that is no term label, coefficient name or outcome
# is ignored, so one vector can serve every table of a project, and the
# block headers the package sets (Random effects, Thresholds, ...) stay
# out of its reach.
.reg_variable_labels <- function(labels, models, frames, grouped = TRUE) {
  attr_base <- .labels_attr_base(labels)
  user <- if (is.character(labels)) unclass(labels) else character(0)
  # A non-syntactic variable is named bare or backticked, as for the
  # attribute labels below.
  user <- .reg_ticked(user)
  # One map per model (frames and models are parallel), read only on the
  # attribute base.
  maps <- if (attr_base) {
    Map(
      function(fit, frame) {
        .reg_model_var_labels(fit, .reg_group_parts(.reg_group_names(frame)))
      },
      models,
      frames
    )
  }
  outcomes <- vapply(
    seq_along(frames),
    function(i) {
      info <- frames[[i]]$info
      dv <- info$dv
      var <- .reg_bare_var(dv)
      hit <- intersect(c(dv, var), names(user))
      if (length(hit) > 0L) {
        return(user[[hit[1L]]])
      }
      if (attr_base && !is.na(var)) {
        # A builder that found no label stores the name itself.
        if (.is_var_label(info$dv_label) && !identical(info$dv_label, dv)) {
          return(info$dv_label)
        }
        if (var %in% names(maps[[i]])) {
          return(maps[[i]][[var]])
        }
      }
      dv
    },
    character(1)
  )
  attrs <- if (attr_base) {
    .reg_ticked(.reg_union_labels(maps))
  } else {
    character(0)
  }
  terms <- c(user, attrs[setdiff(names(attrs), names(user))])
  # In a component, a label given to the variable of poly(hp, 2) names it,
  # as it heads its block in the main part.
  heads <- unlist(lapply(unname(frames), .reg_component_heads))
  heads <- heads[heads %in% names(user) & !names(heads) %in% names(user)]
  sub <- .reg_subordinate_labels(
    frames,
    c(terms, stats::setNames(user[heads], names(heads))),
    grouped
  )
  if (length(terms) > 0L) {
    terms <- terms[
      names(terms) %in%
        c(.reg_label_keys(models), .reg_frame_label_keys(frames))
    ]
  }
  terms <- c(terms, sub[!names(sub) %in% names(terms)])
  # An interaction keyed by its term label ("age:wc") labels its row
  # ("age:wcyes") when it names one row; the coefficient name, when given
  # too, wins. One that names several rows has warned. Grouped, a term
  # that heads a block (a factor enters it) names its header instead.
  inter <- .reg_interaction_rows(models, names(user))
  if (isTRUE(grouped)) {
    inter <- inter[!names(inter) %in% .reg_interaction_block_terms(models)]
  }
  for (k in names(inter)) {
    row <- inter[[k]]
    if (length(row) == 1L && !row %in% names(user)) {
      terms[row] <- user[[k]]
    }
  }
  # A row given per outcome category ("b: sexMen") takes the label of its
  # coefficient, "sexMen", behind the category.
  for (f in frames) {
    bare <- .reg_bare_outcome_rows(f$coefs, "term")$term
    i <- which(bare != f$coefs$term & bare %in% names(terms))
    pre <- vapply(f$coefs$outcome_level[i], .reg_equation_prefix, "")
    terms[f$coefs$term[i]] <- paste0(pre, terms[bare[i]])
  }
  # A term with several columns is a block: poly(hp, 2) and
  # ns(hp, df = 3), and the splines and polynomials of rms (rcs(), pol(),
  # lsp()). A label given to its variable heads the block, unless the
  # term is labeled too. rms names the first column after the variable
  # ("hp", "hp'", "hp''"): that row keeps its name, unless another model
  # has a row of its own by that name. The AME of the variable is not
  # such a row: it heads the block (`.reg_key_rows()`).
  heads <- .reg_matrix_term_vars(models)
  plain <- unlist(lapply(frames, function(f) {
    cf <- f$coefs
    cf$term[which(
      cf$parent_var == cf$term & !cf$estimate_type %in% .CONTRAST_TYPES
    )]
  }))
  for (v in intersect(names(heads), names(user))) {
    for (tl in setdiff(heads[[v]], names(user))) {
      terms[[tl]] <- user[[v]]
    }
    # A matrix of the data is the term itself.
    if (!v %in% c(plain, heads[[v]])) {
      terms <- terms[names(terms) != v]
    }
  }
  # A level or a term keyed as brms names it ("dose2P", "IxE2") labels the
  # row it shares with a model of another class ("dose2+", "I(x^2)",
  # `.reg_key_rows()`), as does a row of an interaction
  # (`.reg_interaction_blocks()`).
  if (any(vapply(models, inherits, NA, "brmsfit"))) {
    levs <- lapply(frames, function(f) f$coefs$term)
    levs <- setdiff(unlist(levs), names(user))
    levs <- levs[.brms_coef_names(levs) %in% names(user)]
    terms[levs] <- user[.brms_coef_names(levs)]
  }
  # The term label of a plain i() factor of fixest ("i(Month)") names its
  # header, which is keyed as lm keys the factor (.fixest_i_factors()).
  for (fit in models[vapply(models, inherits, logical(1), "fixest")]) {
    for (f in .fixest_i_factors(fit)) {
      if (f$term %in% names(user) && !f$key %in% names(user)) {
        terms[[f$key]] <- user[[f$term]]
      }
    }
  }
  list(outcomes = outcomes, terms = if (length(terms) > 0L) terms)
}

# The rows that name their variable away from the main block, with their
# coefficient name and variable: those of a component or a linear predictor
# ("Zero-inflation::gb", shown "g: b").
.reg_component_rows <- function(frame) {
  cf <- frame$coefs[c("term", "parent_var", "label")]
  pre <- .reg_block_prefix(cf$parent_var)
  cf$name <- substring(cf$term, nchar(pre) + 1L)
  cf <- cf[startsWith(cf$term, pre), ]
  cf$var <- sub(": .*$", "", cf$label)
  cf
}

# The terms with several columns those rows and the phrases belong to, named,
# with the variable of each: c("poly(x, 2)" = "x"). A term on several
# variables is left out, as in the main block (`.reg_matrix_term_vars()`).
.reg_component_heads <- function(frame) {
  p <- .reg_phrase_rows(frame)
  tl <- unique(c(
    .reg_component_rows(frame)$var,
    .reg_name_vars(unlist(p$rows$parts), p$lev)
  ))
  if (length(tl) == 0L) {
    return(NULL)
  }
  mf <- tryCatch(
    as.list(.fit_model_frame(attr(frame, "fit"))),
    error = function(e) NULL
  )
  tl <- tl[vapply(tl, function(t) NCOL(mf[[t]]) > 1L, NA)]
  vars <- lapply(stats::setNames(nm = tl), function(t) all.vars(str2lang(t)))
  unlist(vars[lengths(vars) == 1L])
}

# The rows whose label is a phrase around coefficient names: the
# non-proportional effects ("gb @ lo | mi"), the random
# effects ("\u03C3 id x", whose head names the grouping factor, `group`),
# the smooth terms ("s(x):gb", "\u03C3 s(x)" for glmmTMB), the coefficients
# of an alternative of mlogit ("income", of "income:boat"). `at`: where
# the names start in the label, `name` the names, cut in `parts` at the
# marks `cuts`. `lev`: the levels of the variables of the fit.
.reg_phrase_rows <- function(frame) {
  cf <- frame$coefs[c("term", "parent_var", "label")]
  block <- cf$parent_var
  re <- .reg_is_re_block(block)
  smooth <- block %in% .REG_BLOCK_SMOOTH
  alt <- cf$term == paste0(cf$label, ":", block)
  cf$name <- sub(" @ .*$", "", cf$label)
  key <- .re_key_parts(cf$term[re])
  # A smooth of glmmTMB is its group: "s(x)".
  smooth[re] <- !nzchar(key$term) & key$group != "Residual"
  own <- smooth[re]
  cf$name[re] <- ifelse(own, key$group, key$term)
  # After the glyph and the group, in parentheses for a pair of effects.
  start <- regexpr(" ", cf$label[re], fixed = TRUE) +
    ifelse(own, 0L, nchar(key$group) + 1L)
  pair <- substring(cf$label[re], start + 1L) == paste0("(", key$term, ")")
  cf$at <- rep(0L, nrow(cf))
  cf$at[re] <- start + pair
  cf$alt <- alt
  cf$smooth <- smooth
  cf <- cf[
    (re | smooth | alt | block %in% .REG_BLOCK_NPO) &
      substring(cf$label, cf$at + 1L, cf$at + nchar(cf$name)) == cf$name,
  ]
  lev <- if (nrow(cf) > 0L) .reg_fit_columns(attr(frame, "fit"))
  # A ":" in a level would be read as an interaction.
  mark <- if (any(grepl(":", unlist(lev), fixed = TRUE))) "$^" else ":"
  re <- .reg_is_re_block(cf$parent_var)
  cut <- gregexpr(mark, cf$name)
  cut[re] <- gregexpr(paste0(", |", mark), cf$name[re])
  cut[cf$smooth] <- gregexpr("^[^(]+\\(|,|\\)(:|$)", cf$name[cf$smooth])
  cf$cuts <- regmatches(cf$name, cut)
  cf$parts <- regmatches(cf$name, cut, invert = TRUE)
  list(rows = cf, lev = lev)
}

# The levels of the variables of a fit: those it keeps, then those of its
# model frame.
.reg_fit_levels <- function(fit) {
  lev <- tryCatch(.spicy_get_xlevels(fit), error = function(e) NULL)
  if (inherits(fit, "clm")) {
    lev <- c(lev, fit$nom.xlevels, fit$S.xlevels)
    lev <- lev[!duplicated(names(lev))]
  }
  mf <- tryCatch(.fit_model_frame(fit), error = function(e) NULL)
  cat <- Filter(function(x) is.factor(x) || is.character(x), as.list(mf))
  lev <- c(
    lev,
    lapply(cat[setdiff(names(cat), names(lev))], function(x) {
      levels(as.factor(x))
    })
  )
  lapply(lev, .level_names)
}

# The same with the columns of its terms that have several, "1" and "2" of
# poly(x, 2).
.reg_fit_columns <- function(fit) {
  mf <- tryCatch(as.list(.fit_model_frame(fit)), error = function(e) NULL)
  cols <- lapply(Filter(function(x) NCOL(x) > 1L, mf), .spicy_column_suffixes)
  c(.reg_fit_levels(fit), cols)
}

# The variable of each coefficient name, itself for a numeric one.
.reg_name_vars <- function(names, lev) {
  out <- names
  for (v in names(lev)) {
    k <- length(lev[[v]])
    cols <- c(lev[[v]], seq_len(k), poly_suffix_names(k))
    out[names %in% paste0(v, cols)] <- v
  }
  out
}

# A grouping factor as the table shows it, in the random effects, the
# "Groups (id)" rows and the fixed effects: its label, or those of the
# factors a nested or combined one crosses ("school:class", "id^year").
.reg_group_label <- function(group, labels) {
  if (group %in% names(labels)) {
    return(labels[[group]])
  }
  parts <- .reg_group_parts(group)
  if (!any(parts %in% names(labels))) {
    return(.reg_untick(group))
  }
  shown <- vapply(parts, .reg_factor_display, character(1), labels = labels)
  regmatches(group, gregexpr(.REG_GROUP_SEP, group), invert = TRUE) <-
    list(shown)
  group
}

# " & " joins the clusters of a two-way fixest variance.
.REG_GROUP_SEP <- "[:^]| & "

.reg_group_parts <- function(group) {
  unlist(strsplit(as.character(group), .REG_GROUP_SEP))
}

# The names of the grouping factors of a model, those its groups are
# counted by and those of the fixed effects it absorbs, and of the
# variables its notes name.
.reg_group_names <- function(frame) {
  noted <- character(0)
  .reg_map_note_vars(frame, function(v) {
    noted <<- c(noted, v)
    v
  })
  unique(c(
    names(frame$info$n_groups),
    frame$info$extras$fixef_intercept,
    noted
  ))
}

# `show()` applied to each variable the notes of a frame name: the
# clusters, the weights and the offset, the subjects of an mmrm fit, the
# strata and clusters of a design, the coefficients a logistf fit gives no
# interval, those a panel model drops, the random effects of a table of
# outcomes and those with a structured covariance. The one place that knows
# where they are held: read for their names (above), written for their
# labels (the note). `coef()` is applied to the names of coefficients.
.reg_map_note_vars <- function(frame, show, coef = show) {
  info <- frame$info
  x <- info$extras
  named <- function(v) {
    if (length(v) == 1L && !is.na(v) && nzchar(v)) show(v) else v
  }
  each <- function(v, name = show) {
    if (length(v)) vapply(v, name, character(1), USE.NAMES = FALSE) else v
  }
  # An expression, `log(t)`, is no variable: it stays as the call wrote it.
  column <- function(v) {
    v <- strsplit(v, " + ", fixed = TRUE)[[1L]]
    bare <- !is.na(.reg_bare_var(v))
    v[bare] <- each(v[bare])
    paste(v, collapse = " + ")
  }
  # The clusters end the label of the standard errors, in every estimator.
  by <- spicy_fmt("note_vcov_cluster_named", "")
  at <- regexpr(by, info$vcov_label %||% "", fixed = TRUE)
  if (isTRUE(at > 0L)) {
    end <- at + nchar(by) - 1L
    info$vcov_label <- paste0(
      substr(info$vcov_label, 1L, end),
      named(substring(info$vcov_label, end + 1L))
    )
  }
  x$cluster_name <- named(x$cluster_name)
  for (k in c("subject", "group")) {
    x$mmrm_cov[[k]] <- named(x$mmrm_cov[[k]])
  }
  for (k in c("strata_name", "psu_name")) {
    x$design_meta[[k]] <- named(x$design_meta[[k]])
  }
  for (k in c("wald_terms", "none_terms")) {
    x$logistf_inference[[k]] <- each(x$logistf_inference[[k]], coef)
  }
  dropped <- each(x$panel_vars$dropped, coef)
  x$panel_vars <- lapply(x$panel_vars, each)
  x$panel_vars$dropped <- dropped
  x$outcomes_groups <- lapply(x$outcomes_groups, each)
  x$outcomes_vars <- each(x$outcomes_vars)
  for (k in seq_along(info$random_effects$structures)) {
    s <- info$random_effects$structures[[k]]
    s$group <- named(s$group)
    s$vars <- each(s$vars, coef)
    info$random_effects$structures[[k]] <- s
  }
  # The models of a table of outcomes, one by one.
  fit <- attr(frame, "fit")
  if (!is.null(x$outcome_infos)) {
    x$outcome_infos <- Map(
      function(info, fit) {
        .reg_map_note_vars(structure(list(info = info), fit = fit), show)$info
      },
      x$outcome_infos,
      unname(fit$fits)
    )
  }
  components <- names(.reg_interaction_component_blocks())
  noted <- c(
    list(weights = .reg_weights_text(fit), offset = .reg_offset_text(fit)),
    stats::setNames(
      lapply(components, .reg_component_offset_text, fit = fit),
      paste0(components, "_offset")
    )
  )
  for (k in names(noted)) {
    txt <- noted[[k]]
    if (!is.na(txt) && nzchar(txt)) {
      info[[paste0(k, "_note")]] <- column(txt)
    }
  }
  info$extras <- x
  frame$info <- info
  frame
}

# The names `labels` can give these rows. The variables of an interaction
# of a component are read off its terms.
.reg_subordinate_keys <- function(frame) {
  r <- .reg_component_rows(frame)
  p <- .reg_phrase_rows(frame)
  parts <- unlist(p$rows$parts)
  alt <- p$rows[p$rows$alt, ]
  comps <- tryCatch(
    .reg_interaction_component_parts(attr(frame, "fit")),
    error = function(e) NULL
  )
  crossed <- lapply(unlist(unname(comps), recursive = FALSE), function(q) {
    lapply(q$parts, `[`, c("var", "key"))
  })
  groups <- .reg_group_names(frame)
  c(
    r$term,
    r$name,
    r$var,
    parts,
    .reg_name_vars(parts, p$lev),
    p$rows$name[p$rows$smooth],
    alt$term,
    alt$name,
    crossed,
    .reg_component_heads(frame),
    groups,
    .reg_group_parts(groups)
  )
}

# A coefficient outside the block of its variable, whose level it names:
# "Group: Beta"; without a label of the variable, "gb" as in the main block
# or, in a component under its header, "g: b" (`split`).
.reg_level_text <- function(name, var, labels, split = FALSE) {
  has <- function(k) k %in% names(labels)
  shown <- function(k, other) ifelse(has(k), labels[k], other)
  level <- shown(name, substring(name, nchar(var) + 1L))
  ifelse(
    var != name & (has(var) | split),
    paste0(shown(var, .reg_untick(var)), .reg_level_sep(), level),
    shown(name, .reg_untick(name))
  )
}

# A coefficient of `fit` as a sentence of the note names it: its label, else
# that of its variable with its level, "Group: b", else its name.
.reg_coef_label <- function(name, labels, fit) {
  lev <- .reg_fit_columns(fit)
  # A ":" in a level would be read as an interaction.
  cut <- if (any(grepl(":", unlist(lev), fixed = TRUE))) "$" else ":"
  parts <- strsplit(name, cut)[[1L]]
  var <- .reg_name_vars(parts, lev)
  if (length(parts) > 1L && name %in% names(labels)) {
    return(labels[[name]])
  }
  if (!any(c(parts, var) %in% names(labels))) {
    return(.reg_untick(name))
  }
  paste(
    .reg_level_text(parts, var, labels),
    collapse = spicy_str("label_interaction_sep")
  )
}

# Their labels: that of the variable, then that of the coefficient.
.reg_subordinate_labels <- function(frames, labels, grouped) {
  has <- function(k) k %in% names(labels)
  text <- function(name, var, split) .reg_level_text(name, var, labels, split)
  one <- function(frame) {
    r <- .reg_component_rows(frame)
    r <- r[has(r$name) | has(r$var), ]
    # A flat table has no header to name the component.
    pre <- function(block) {
      if (grouped) "" else vapply(block, .reg_flat_prefix, character(1))
    }
    out <- paste0(pre(r$parent_var), text(r$name, r$var, grouped))
    p <- .reg_phrase_rows(frame)
    phrase <- vapply(
      seq_len(nrow(p$rows)),
      function(i) {
        x <- p$rows[i, ]
        part <- x$parts[[1L]]
        var <- .reg_name_vars(part, p$lev)
        # The grouping factor stands in the head: "\u03C3 id ".
        head <- substr(x$label, 1L, x$at)
        if (.reg_is_re_block(x$parent_var)) {
          g <- .re_key_parts(x$term)$group
          g <- paste0(" ", c(g, .reg_group_label(g, labels)), " ")
          head <- sub(g[1L], g[2L], head, fixed = TRUE)
        }
        crossed <- (x$alt || x$parent_var %in% .REG_BLOCK_NPO) &&
          length(part) > 1L
        whole <- (x$alt || x$smooth) && has(x$name)
        if (
          !any(whole, has(part), has(var)) &&
            head == substr(x$label, 1L, x$at) &&
            !crossed
        ) {
          return(NA_character_)
        }
        cuts <- sub(":", spicy_str("label_interaction_sep"), x$cuts[[1L]])
        names <- if (whole) {
          labels[[x$name]]
        } else {
          paste0(text(part, var, FALSE), c(cuts, ""), collapse = "")
        }
        paste0(
          if (!x$alt) pre(x$parent_var),
          head,
          names,
          substring(x$label, x$at + nchar(x$name) + 1L),
          if (x$alt && !grouped) paste0(":", x$parent_var)
        )
      },
      character(1)
    )
    c(
      stats::setNames(out, r$term),
      stats::setNames(phrase, p$rows$term)[!is.na(phrase)]
    )
  }
  unlist(lapply(unname(frames), one))
}

# The label each frame's outcome takes in the title, `note_labels`: the
# one it gives the outcome, keyed as `labels` keys it (the outcome as the
# model names it, or its bare variable), else the outcome's display
# (`var_labs$outcomes`, from `.reg_variable_labels()`). The title is the
# one sentence of a regression table that names a variable through
# `labels`, so it is the one `note_labels` reaches. A note label that
# another variable of the table shows -- another outcome, or a term of
# the rows -- is refused (`.check_note_label_collisions()`).
.reg_outcome_notes <- function(
  frames,
  var_labs,
  models,
  note_labels,
  call = rlang::caller_env()
) {
  shown <- var_labs$outcomes
  if (!length(note_labels)) {
    return(shown)
  }
  given <- unclass(note_labels)
  dvs <- vapply(
    frames,
    function(f) f$info$dv %||% NA_character_,
    character(1)
  )
  keys <- vapply(
    dvs,
    function(dv) {
      hit <- intersect(c(dv, .reg_bare_var(dv)), names(given))
      if (length(hit)) hit[[1L]] else dv
    },
    character(1),
    USE.NAMES = FALSE
  )
  notes <- ifelse(keys %in% names(given), unname(given[keys]), shown)
  # Each outcome once, then the terms of the rows, as they show.
  once <- !is.na(dvs) & !duplicated(dvs)
  terms <- unique(unlist(lapply(models, function(fit) {
    tryCatch(
      attr(.spicy_get_terms(fit), "term.labels"),
      error = function(e) character(0)
    )
  })))
  terms <- setdiff(terms, c(dvs, keys))
  term_shown <- terms
  relabeled <- terms %in% names(var_labs$terms)
  term_shown[relabeled] <- unname(var_labs$terms[terms[relabeled]])
  # Only the outcomes take a note label; one given to a term is ignored.
  .check_note_label_collisions(
    c(keys[once], terms),
    c(shown[once], term_shown),
    c(notes[once], term_shown),
    given[names(given) %in% keys],
    call = call
  )
  notes
}

# The `label` attribute of each variable of one fit, named by variable.
# Read off the model frame first. A variable whose label the model frame
# lacks is then looked up in the data the fit was given: through the
# `data` of the fit's call, then through `insight::get_data()` when insight
# is installed. The call first: insight evaluates it in the workspace, where
# another object can have the name of the data of a fit made inside a
# function. model.frame() rebuilds a factor from its
# levels and drops its attributes (coxph, survreg), and some classes keep
# no model frame a label can be read off (nlme, fixest, geepack). Silent
# throughout: a variable no source labels keeps its name. `groups`: the
# grouping factors of the fit, which its model frame may not hold.
.reg_model_var_labels <- function(fit, groups = character(0)) {
  if (inherits(fit, "spicy_screen")) {
    return(.reg_union_labels(lapply(
      fit$fits,
      .reg_model_var_labels,
      groups = groups
    )))
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.data.frame(mf)) {
    found <- .reg_data_var_labels(mf)
    vars <- .reg_bare_var(c(names(mf), groups))
    wanted <- setdiff(vars[!is.na(vars)], names(found))
    if (length(wanted) == 0L) {
      return(found)
    }
  } else {
    # No model frame: every labelled variable of the data, which the
    # key filter of `.reg_variable_labels()` narrows to the terms.
    found <- character(0)
    wanted <- NULL
  }
  for (fit_data in list(.reg_call_data, .reg_insight_data)) {
    dat <- fit_data(fit)
    if (is.null(dat)) {
      next
    }
    more <- .reg_data_var_labels(dat)
    if (!is.null(wanted)) {
      more <- more[names(more) %in% wanted]
      wanted <- setdiff(wanted, names(more))
    }
    found <- c(found, more[setdiff(names(more), names(found))])
    done <- if (is.null(wanted)) {
      length(more) > 0L && all(groups %in% names(found))
    } else {
      length(wanted) == 0L
    }
    if (done) {
      break
    }
  }
  found
}

# The usable `label` attributes of the columns of a data frame that are
# variables (`.reg_bare_var()`), named by variable.
.reg_data_var_labels <- function(df) {
  vars <- .reg_bare_var(names(df))
  labs <- vapply(
    df,
    function(col) {
      lab <- attr(col, "label", exact = TRUE)
      if (.is_var_label(lab)) lab else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  keep <- !is.na(vars) & !is.na(labs)
  stats::setNames(labs[keep], vars[keep])
}

# The data of a fit as insight recovers it (insight is in Suggests), or
# NULL.
.reg_insight_data <- function(fit) {
  if (!.spicy_optional("insight", "Reading the variable labels in the data")) {
    return(NULL)
  }
  dat <- tryCatch(
    insight::get_data(fit, verbose = FALSE),
    error = function(e) NULL
  )
  if (is.data.frame(dat)) dat
}

# The `data` of a fit's call, evaluated where its formula was written, that
# of its design for a survey fit, or NULL.
.reg_call_data <- function(fit) {
  if (.is_design_fit(fit)) {
    return(fit$survey.design$variables)
  }
  # A fixest fit keeps the environment of its call beside it, a
  # sampleSelection fit on the terms of its equations, a gam nowhere.
  envs <- list(
    if (inherits(fit, "gam")) .gam_data_env(fit),
    if (inherits(fit, "fixest")) fit$call_env,
    tryCatch(environment(stats::formula(fit)), error = function(e) NULL),
    if (inherits(fit, "selection")) environment(fit$termsS)
  )
  for (env in Filter(is.environment, envs)) {
    dat <- tryCatch(
      eval(stats::getCall(fit)$data, env),
      error = function(e) NULL
    )
    if (is.data.frame(dat)) {
      return(dat)
    }
  }
  NULL
}

# Labels from several maps, the first map first.
.reg_union_labels <- function(maps) {
  out <- unlist(unname(maps))
  if (length(out) == 0L) {
    return(character(0))
  }
  out[!duplicated(names(out))]
}

# A non-syntactic variable keyed twice: bare, as model frames and data
# write it, and backticked, as its term and coefficient names do
# (`` `age years` ``).
.reg_ticked <- function(labs) {
  if (length(labs) == 0L) {
    return(labs)
  }
  ticked <- vapply(
    names(labs),
    function(v) deparse(as.name(v), backtick = TRUE),
    character(1),
    USE.NAMES = FALSE
  )
  c(labs, stats::setNames(labs, ticked)[ticked != names(labs)])
}

# The variable a model-frame column name or a deparsed outcome names, or
# NA when it is an expression: `log(income)`, `poly(age, 2)`, `I(age^2)`,
# `cbind(s, f)`, `Surv(time, status)`, `(weights)`. A name that does not
# parse is a variable too, and so is one R would write otherwise, `Weight
# (kg)`: model.frame() writes a non-syntactic one without its backticks.
.reg_bare_var <- function(x) {
  vapply(
    x,
    function(s) {
      if (is.na(s) || !nzchar(s)) {
        return(NA_character_)
      }
      e <- tryCatch(str2lang(s), error = function(err) NULL)
      if (is.name(e)) {
        as.character(e)
      } else if (is.null(e) || deparse1(e) != s) {
        s
      } else {
        NA_character_
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}


# ---- Outcome row (Q11b) --------------------------------------------------

# Smart auto + explicit + suppress logic per Q11b. (The "are DVs
# identical?" / auto-label smart-default now lives in
# render_regression_table(); this builder only emits the explicit row.)
#
# `outcome_labels` \u2013 user-supplied: NULL (auto), FALSE (suppress),
#                    or a character vector of length n_models
#                    (explicit override).
#
# Returns a single-row data.frame to prepend to the body, or NULL
# when the outcome row should not be displayed.
build_outcome_row <- function(outcome_labels, model_ids, label_map, col_spec) {
  n_models <- length(model_ids)

  if (isFALSE(outcome_labels)) {
    return(NULL) # suppress entirely
  }
  # NULL: no row. table_regression() resolves the default row (models
  # with different outcomes the headers do not name, the panels of a
  # stacked table) into labels before the call; a single model shows the
  # row only for labels given, its outcome being in the title.
  if (is.null(outcome_labels)) {
    return(NULL)
  }

  # Place each outcome label in the FIRST sub-column of its model
  # (mirrors the fit-stats footer convention).
  first_col_per_model <- vapply(
    model_ids,
    function(m_id) {
      for (cs in col_spec) {
        if (identical(cs$model_id, m_id)) return(cs$col_name)
      }
      NA_character_
    },
    character(1)
  )
  names(first_col_per_model) <- model_ids
  all_data_cols <- vapply(col_spec, `[[`, character(1), "col_name")

  cells <- list(Variable = spicy_str("row_outcome"))
  for (col in all_data_cols) {
    cells[[col]] <- ""
  }
  for (i in seq_along(model_ids)) {
    target_col <- first_col_per_model[[model_ids[i]]]
    if (is.na(target_col)) {
      next
    }
    cells[[target_col]] <- outcome_labels[i]
  }
  .cells_row(cells)
}

# The Outcome row added to a table already built, the row
# `outcome_labels` gives it at the build: the panels of a stack
# (`.stack_outcome_rows()`, `layout = "stacked"`). `label` names the
# outcome of each model; a table of one model laid out by outcome
# category (multinomial) carries it once, in its first column. Every row
# moves down one, in the display body and in the typed view alike.
.reg_add_outcome_row <- function(tbl, label) {
  col_spec <- attr(tbl, "col_spec", exact = TRUE)
  ids <- unique(unlist(lapply(col_spec, `[[`, "model_id")))
  labs <- if (length(attr(tbl, "model_ids", exact = TRUE)) == 1L) {
    c(label, rep("", length(ids) - 1L))
  } else {
    rep(label, length(ids))
  }
  out <- rbind(
    build_outcome_row(labs, ids, NULL, col_spec),
    structure(tbl, class = "data.frame")
  )
  keep <- setdiff(names(attributes(tbl)), c("names", "row.names"))
  attributes(out)[keep] <- attributes(tbl)[keep]
  for (a in c("group_sep_rows", "section_sep_rows")) {
    attr(out, a) <- as.integer(attr(tbl, a, exact = TRUE)) + 1L
  }
  # The parts of the cells that hold their estimate's SE or interval follow
  # the rows.
  if (!is.null(attr(tbl, "spicy_inline_parts", exact = TRUE))) {
    attr(out, "spicy_inline_parts") <- lapply(
      attr(tbl, "spicy_inline_parts", exact = TRUE),
      function(p) lapply(p, function(v) c("", v))
    )
  }
  st <- attr(tbl, "structured", exact = TRUE)
  # A table of fit statistics alone rules them off from the row.
  if (all(st$body$.row_role == "fit_stat")) {
    attr(out, "group_sep_rows") <- 2L
  }
  row <- st$body[1L, , drop = FALSE]
  row[.struct_value_cols(row)] <- NA_real_
  row[[.REG_KEY_VARIABLE]] <- spicy_str("row_outcome")
  row[c(".variable", ".level")] <- NA_character_
  row$.row_role <- "outcome"
  row$.indent <- 0L
  st$body <- rbind(row, st$body)
  rownames(st$body) <- NULL
  # The label in the first column of each model that is not a bound.
  firsts <- character(0)
  for (nm in .struct_value_cols(st$body)) {
    m <- st$col_meta[[nm]]
    if (is.null(m$ci_role) && !m$model_id %in% names(firsts)) {
      firsts[[m$model_id]] <- nm
    }
  }
  st$outcome_labels_by_col <- stats::setNames(labs, firsts[ids])
  st$cell_status <- lapply(st$cell_status, function(x) c("", x))
  if (!is.null(st$stars)) {
    st$stars$markers <- lapply(st$stars$markers, function(x) c("", x))
  }
  st$col_meta <- lapply(st$col_meta, function(m) {
    for (f in intersect(names(m), c("display_cells", "p_unadjusted"))) {
      m[[f]] <- c(NA, m[[f]])
    }
    for (i in seq_along(m$fit_stat_overrides)) {
      m$fit_stat_overrides[[i]]$row <- m$fit_stat_overrides[[i]]$row + 1L
    }
    m
  })
  attr(out, "structured") <- st
  out
}


# ---- Rows of `add_rows` --------------------------------------------------

# The rows `add_rows` gives, as the table prints them: the label of each
# row and its cell under each model, one column per model of the table
# (`model_ids`). `owner[k]` is the model of the call that model k shows:
# a multinomial laid out by category, or a selection model beside another
# class, shows one model in several column groups, and its cell goes to
# the first. Text is kept as typed; NA or blank text is an empty cell. The
# numbers of a row are formatted alike: counts, with the thousands
# separator of the style, when every number of the row is whole, else
# `digits` decimals (`.reg_add_rows_whole()`). `values` holds the numbers
# (NA elsewhere) and `whole` the rule of each row, for the typed view.
.reg_add_rows_cells <- function(
  add_rows,
  owner,
  digits,
  decimal_mark
) {
  if (is.null(add_rows)) {
    return(NULL)
  }
  whole <- .reg_add_rows_whole(add_rows)
  num <- function(x) {
    if (is.numeric(x)) as.double(x) else rep(NA_real_, length(x))
  }
  fmt <- function(x) {
    out <- if (is.numeric(x)) {
      ifelse(
        whole,
        .fmt_count(x, decimal_mark = decimal_mark),
        format_fixed(x, digits, decimal_mark)
      )
    } else {
      as.character(x)
    }
    out[is.na(x) | !nzchar(trimws(out))] <- ""
    out
  }
  by_model <- lapply(add_rows[-1L], fmt)
  val_model <- lapply(add_rows[-1L], num)
  first <- !duplicated(owner)
  cells <- matrix("", nrow = nrow(add_rows), ncol = length(owner))
  values <- matrix(NA_real_, nrow = nrow(add_rows), ncol = length(owner))
  for (k in which(first)) {
    cells[, k] <- by_model[[owner[[k]]]]
    values[, k] <- val_model[[owner[[k]]]]
  }
  # A row without a cell is a label the caller wants, a subheading such
  # as "Fixed effects" above "Region" and "Year": it stays.
  list(
    labels = as.character(add_rows[[1L]]),
    cells = cells,
    values = values,
    whole = whole,
    digits = digits
  )
}

# Whether the numbers of each row of `add_rows` are all whole (a row with
# no number reads TRUE). A panel of a stacked table keeps the rule of the
# whole table, which it receives as the attribute `whole`
# (`.reg_add_rows_panel()`).
.reg_add_rows_whole <- function(add_rows) {
  given <- attr(add_rows, "whole", exact = TRUE)
  if (!is.null(given)) {
    return(given)
  }
  vapply(
    seq_len(nrow(add_rows)),
    function(i) {
      v <- as.double(unlist(
        lapply(add_rows[-1L], function(x) if (is.numeric(x)) x[[i]]),
        use.names = FALSE
      ))
      v <- v[!is.na(v)]
      all(v == round(v))
    },
    logical(1)
  )
}

# The rows of `add_rows` that panel `k` of a stacked table keeps: a row
# with a cell for this model, or with no cell for any model (a subheading).
# A row filled for other models only stays with their panels. NULL when no
# row is left. Empty is NA or blank text.
.reg_add_rows_panel <- function(add_rows, k) {
  filled <- vapply(
    add_rows[-1L],
    function(x) !is.na(x) & nzchar(trimws(as.character(x))),
    logical(nrow(add_rows))
  )
  filled <- matrix(filled, nrow = nrow(add_rows))
  keep <- filled[, k] | rowSums(filled) == 0L
  if (!any(keep)) {
    return(NULL)
  }
  whole <- .reg_add_rows_whole(add_rows)
  out <- add_rows[keep, c(1L, k + 1L), drop = FALSE]
  # The numbers of a row are formatted by the rule of the whole row.
  attr(out, "whole") <- whole[keep]
  out
}

# The rows of `add_rows` in the character body: the label, then each
# model's cell in its first column, as a fit statistic sits.
build_added_rows <- function(add_rows, model_ids, col_spec) {
  if (is.null(add_rows) || length(col_spec) == 0L) {
    return(list())
  }
  all_data_cols <- vapply(col_spec, `[[`, character(1), "col_name")
  first_col <- vapply(
    model_ids,
    function(m_id) {
      for (cs in col_spec) {
        if (identical(cs$model_id, m_id)) return(cs$col_name)
      }
      NA_character_
    },
    character(1)
  )
  lapply(seq_along(add_rows$labels), function(i) {
    cells <- list(Variable = add_rows$labels[[i]])
    for (col in all_data_cols) {
      cells[[col]] <- ""
    }
    for (k in seq_along(model_ids)) {
      if (!is.na(first_col[[k]])) {
        cells[[first_col[[k]]]] <- add_rows$cells[i, k]
      }
    }
    .cells_row(cells)
  })
}


# ---- Fit-stats footer rows -----------------------------------------------

# Append one row per show_fit_stats token. The fit-stat value goes
# into the FIRST sub-column of each model (the "B" column under the
# default show_columns layout); the other sub-columns are blank,
# matching modelsummary / gtsummary convention. group_sep_rows attr
# on the parent table marks the divider so the print method draws a
# horizontal rule between the body and the fit-stats block.
build_fit_stats_rows <- function(
  fit_stats,
  show_fit_stats,
  model_ids,
  label_map,
  col_spec,
  digits,
  fit_digits,
  ic_digits,
  decimal_mark,
  p_digits = 3L,
  n_groups_by_model = NULL,
  fixef_by_model = NULL,
  blank_models = NULL,
  labels = NULL
) {
  if (length(show_fit_stats) == 0L || length(col_spec) == 0L) {
    return(list())
  }

  # First sub-column per model (where the fit-stat value will land)
  first_col_per_model <- vapply(
    model_ids,
    function(m_id) {
      for (cs in col_spec) {
        if (identical(cs$model_id, m_id)) return(cs$col_name)
      }
      NA_character_
    },
    character(1)
  )
  names(first_col_per_model) <- model_ids
  all_data_cols <- vapply(col_spec, `[[`, character(1), "col_name")

  blank_cells <- function(lab) {
    cells <- list(Variable = lab)
    for (col in all_data_cols) {
      cells[[col]] <- ""
    }
    cells
  }
  push_row <- function(rows, cells) {
    rows[[length(rows) + 1L]] <- .cells_row(cells)
    rows
  }

  rows <- list()
  for (tk in show_fit_stats) {
    # "fixed_effects" is a one-token-to-many-rows disclosure BLOCK,
    # not a fit_stats column: grouped header + one Yes/No row per
    # absorbed factor (etable / esttab text standard; blank cell =
    # non-fixest model, where the concept is undefined). Handled
    # BEFORE the schema guard below. Dropped entirely when no model
    # absorbs anything (etable prints no section either).
    if (identical(tk, "fixed_effects")) {
      fe <- .fixed_effects_cells(fixef_by_model, model_ids)
      if (is.null(fe)) {
        next
      }
      rows <- push_row(rows, blank_cells(.reg_fe_block_header()))
      for (fct in fe$factors) {
        cells <- blank_cells(paste0("  ", .reg_group_label(fct, labels)))
        for (m_id in model_ids) {
          target_col <- first_col_per_model[[m_id]]
          if (is.na(target_col)) {
            next
          }
          cells[[target_col]] <- .reg_fe_cell_label(fe$cells[fct, m_id])
        }
        rows <- push_row(rows, cells)
      }
      next
    }
    # `n_groups` renders one "Groups (<factor>)" row PER grouping factor
    # (union across models, first-appearance order) -- fixest absorbed
    # factors and crossed / nested random effects alike. The single
    # shared-factor table keeps its "Groups (Subject) | 18"
    # look as the union-of-one special case.
    if (identical(tk, "n_groups")) {
      ngl_all <- n_groups_by_model %||% list()
      fct_union <- character(0)
      for (m_id in model_ids) {
        ng <- ngl_all[[m_id]]
        if (!is.null(ng) && length(ng) > 0L) {
          fct_union <- union(fct_union, names(ng))
        }
      }
      if (length(fct_union) == 0L) {
        next
      }
      for (fct in fct_union) {
        cells <- blank_cells(
          spicy_fmt("fitstat_n_groups", .reg_group_label(fct, labels))
        )
        for (m_id in model_ids) {
          target_col <- first_col_per_model[[m_id]]
          if (is.na(target_col)) {
            next
          }
          ng <- ngl_all[[m_id]]
          if (!is.null(ng) && fct %in% names(ng)) {
            cells[[target_col]] <- .fmt_count(ng[[fct]])
          }
        }
        rows <- push_row(rows, cells)
      }
      next
    }
    if (!tk %in% names(fit_stats)) {
      next
    } # token absent from fit_stats schema
    # A fit-stat row where NO model has a value informs nobody: drop
    # it instead of rendering an empty row. Historically this skip was
    # limited to the mixed-only structure stats (icc / n_groups) and
    # n_events; generalized 2026-07-09 for the univariable-screen
    # frames, whose model-level stats are all NA by construction --
    # any class-appropriate token still shows because at least one
    # model carries a value.
    if (all(is.na(fit_stats[[tk]]))) {
      next
    }
    cells <- blank_cells(fit_stat_label(tk, fit_stats, decimal_mark))
    for (m_id in model_ids) {
      # Display-blank models (multinom category pseudo-columns, the
      # univariable-screen bundle): their NA means "value printed
      # elsewhere by design", so the cell stays empty, not en-dashed.
      if (m_id %in% blank_models) {
        next
      }
      target_col <- first_col_per_model[[m_id]]
      if (is.na(target_col)) {
        next
      }
      sub <- fit_stats[fit_stats$model_id == m_id, , drop = FALSE]
      if (nrow(sub) == 0L) {
        next
      }
      val <- sub[[tk]][1]
      # A change test carries its df, "7.29 (1, 28)" (`.NESTED_TEST_DF`).
      cells[[target_col]] <- paste0(
        format_fit_stat_value(
          tk,
          val,
          digits = digits,
          fit_digits = fit_digits,
          ic_digits = ic_digits,
          p_digits = p_digits,
          decimal_mark = decimal_mark
        ),
        if (is.na(val)) {
          ""
        } else {
          .format_df_suffix(.nested_test_df(tk, sub), decimal_mark)
        }
      )
    }
    rows <- push_row(rows, cells)
  }
  rows
}


# The two presence TOKENS of the fixed-effects disclosure. Frozen: the
# typed body re-reads them to encode 1 / 0, so they are a wire format
# between the two bodies, not text. `.reg_fe_cell_label()` below is what
# a reader sees.
.REG_FE_YES <- "Yes"
.REG_FE_NO <- "No"

# Caption of the fixed-effects disclosure block, for both bodies. The
# block renders with the `factor_header` role, so it takes the same
# punctuation template as every other block header.
.reg_fe_block_header <- function() {
  spicy_fmt("label_block_header", spicy_str("label_block_fixed_effects"))
}

# The displayed cell for one presence token. The empty token (a
# non-fixest model, where the concept is undefined) passes through
# untouched, so a blank cell stays blank.
#
# This is the ONE place either body turns a token into text. Translating
# `.fixed_effects_cells()` instead would look right and break the typed
# body in silence: its encoder matches on the token, would fall to its
# NA default, and every FE cell in all six rich engines would come out
# empty without a single condition raised.
.reg_fe_cell_label <- function(tok) {
  if (identical(tok, .REG_FE_YES)) {
    return(spicy_str("cell_yes"))
  }
  if (identical(tok, .REG_FE_NO)) {
    return(spicy_str("cell_no"))
  }
  tok
}

# Union of absorbed-intercept factors across models (first-appearance
# order over the model order) and the per-model presence cells:
# "Yes" (absorbed), "No" (fixest model without this factor -- incl. a
# no-FE feols in a mixed-FE table), "" (non-fixest model: concept
# undefined, like a blank R-squared cell for a glm column). NULL when
# the union is empty. fixef_by_model carries character(0) for a no-FE
# fixest fit and NULL for non-fixest models -- that distinction drives
# No vs blank.
#
# The cells are TOKENS, never captions: `build_structured_fit_stats_rows()`
# reads them back to encode 1 / 0 for the typed body.
.fixed_effects_cells <- function(fixef_by_model, model_ids) {
  fl <- fixef_by_model %||% list()
  fe_union <- character(0)
  for (m_id in model_ids) {
    fv <- fl[[m_id]]
    if (!is.null(fv) && length(fv) > 0L) fe_union <- union(fe_union, fv)
  }
  if (length(fe_union) == 0L) {
    return(NULL)
  }
  cells <- matrix(
    "",
    nrow = length(fe_union),
    ncol = length(model_ids),
    dimnames = list(fe_union, model_ids)
  )
  for (m_id in model_ids) {
    fv <- fl[[m_id]]
    if (is.null(fv)) {
      next
    }
    cells[, m_id] <- ifelse(fe_union %in% fv, .REG_FE_YES, .REG_FE_NO)
  }
  list(factors = fe_union, cells = cells)
}

# Display label for each show_fit_stats token. Greek symbols and
# typographic conventions per APA / modelsummary. `fit_stats` (the rows
# of the models the label heads) and `decimal_mark` serve the outliers
# row alone, whose label names the threshold of its fits.
fit_stat_label <- function(token, fit_stats = NULL, decimal_mark = ".") {
  # A change token displays the Delta prefix over its base label, so the
  # two can never disagree.
  change_label <- function(base) spicy_fmt("fitstat_change_prefix", base)
  switch(
    token,
    nobs = spicy_str("header_n_lower"),
    n_events = spicy_str("fitstat_n_events"),
    weighted_nobs = spicy_str("label_weighted_n"),
    r2 = spicy_str("symbol_r2"),
    adj_r2 = spicy_str("fitstat_adj_r2"),
    omega2 = spicy_str("symbol_omega_sq_global"),
    r2_robust = spicy_fmt("fitstat_r2_qualified", spicy_str("label_r2_robust")),
    adj_r2_robust = spicy_fmt(
      "fitstat_adj_r2_qualified",
      spicy_str("label_r2_robust")
    ),
    pseudo_r2_mcfadden = spicy_fmt("fitstat_pseudo_r2", "McFadden"),
    pseudo_r2_nagelkerke = spicy_fmt("fitstat_pseudo_r2", "Nagelkerke"),
    pseudo_r2_tjur = spicy_fmt("fitstat_pseudo_r2", "Tjur"),
    pseudo_r2_ferrari = spicy_fmt(
      "fitstat_pseudo_r2",
      "Ferrari & Cribari-Neto"
    ),
    r2_deviance = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_deviance")
    ),
    theta = spicy_str("fitstat_theta"),
    alpha = spicy_str("fitstat_alpha"),
    delta = spicy_str("fitstat_delta"),
    within_r2 = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_within")
    ),
    between_r2 = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_between")
    ),
    overall_r2 = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_overall")
    ),
    phi = spicy_str("fitstat_phi"),
    nu = spicy_str("fitstat_nu"),
    qic = spicy_str("fitstat_qic"),
    qicu = spicy_str("fitstat_qicu"),
    scale = spicy_str("fitstat_scale"),
    max_cluster_size = spicy_str("fitstat_max_cluster_size"),
    r2_bayes = spicy_fmt("fitstat_pseudo_r2", "Bayes"),
    elpd_loo = spicy_str("fitstat_elpd_loo"),
    looic = spicy_str("fitstat_looic"),
    waic = spicy_str("fitstat_waic"),
    r2_marginal = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_marginal")
    ),
    r2_conditional = spicy_fmt(
      "fitstat_r2_qualified",
      spicy_str("label_r2_conditional")
    ),
    icc = spicy_str("fitstat_icc"),
    # (no n_groups entry: the token expands to per-factor
    # "Groups (<factor>)" rows inside both fit-stat builders and never
    # reaches this label map)
    sigma = spicy_str("symbol_sigma_hat"),
    n_outliers = .n_outliers_label(fit_stats, decimal_mark),
    rmse = spicy_str("fitstat_rmse"),
    f2 = spicy_str("symbol_f2_global"),
    aic = spicy_str("fitstat_aic"),
    aicc = spicy_str("fitstat_aicc"),
    bic = spicy_str("fitstat_bic"),
    deviance = spicy_str("fitstat_deviance"),
    log_lik = spicy_str("fitstat_log_lik"),
    concordance = spicy_str("fitstat_concordance"),
    eff_p = spicy_str("fitstat_eff_p"),
    # Nested-comparison change tokens (APA Table 7.15)
    r2_change = change_label(spicy_str("symbol_r2")),
    adj_r2_change = change_label(spicy_str("fitstat_adj_r2")),
    f_change = spicy_str("fitstat_f_change"),
    f2_change = change_label(spicy_str("symbol_f2_global")),
    lrt_change = change_label(spicy_str("symbol_chi_sq")),
    wald_f_change = spicy_str("fitstat_wald_f_change"),
    wald_chi2_change = spicy_str("fitstat_wald_chi2_change"),
    aic_change = change_label(spicy_str("fitstat_aic")),
    aicc_change = change_label(spicy_str("fitstat_aicc")),
    bic_change = change_label(spicy_str("fitstat_bic")),
    deviance_change = change_label(spicy_str("fitstat_deviance")),
    p_change = spicy_str("fitstat_p_change"),
    token
  )
}

# The label of the outliers row (lmrob): the rule its fits count by. The
# default 0.1 / n (an NA threshold) is named as such; a threshold every
# model of the row prints the same, with three significant digits at
# most under the table's decimal mark, is printed; models of different
# rules take a label without a number. The rules are compared as printed,
# never as computed numbers.
.n_outliers_label <- function(fit_stats, decimal_mark = ".") {
  dm <- decimal_mark %||% "."
  default_rule <- paste0(
    formatC(0.1, format = "fg", digits = 1L, decimal.mark = dm),
    "/n"
  )
  eps <- as.numeric(fit_stats[["n_outliers_eps"]])
  counted <- fit_stats[["n_outliers"]]
  if (length(eps) && !is.null(counted)) {
    eps <- eps[!is.na(counted)]
  }
  rules <- unique(vapply(
    eps,
    function(e) {
      if (is.na(e)) {
        return(default_rule)
      }
      trimws(formatC(
        signif(e, 3L),
        format = "fg",
        digits = 3L,
        decimal.mark = dm
      ))
    },
    character(1)
  ))
  if (length(rules) == 0L) {
    rules <- default_rule
  }
  if (length(rules) > 1L) {
    return(spicy_str("fitstat_n_outliers_mixed"))
  }
  spicy_fmt("fitstat_n_outliers", rules)
}

# Per-token precision bucket per the design Q digits decision matrix:
#   nobs / weighted_nobs       \u2192 integer (0 decimals)
#   r2 / adj_r2 / omega2 / f2  \u2192 fit_digits
#   sigma / rmse               \u2192 fit_digits
#   AIC / AICc / BIC           \u2192 ic_digits
#   deviance                   \u2192 ic_digits
format_fit_stat_value <- function(
  token,
  val,
  digits,
  fit_digits,
  ic_digits,
  p_digits = 3L,
  decimal_mark = "."
) {
  # NA renders an en-dash: for change tokens that is typically the
  # first model's column (no previous to compare to); for absolute fit
  # stats it marks a stat not defined for that model's class in a
  # mixed table (e.g. R\u00b2 on a glm column), per the documented
  # "en-dashes per cell" contract of `show_fit_stats`.
  if (is.null(val) || is.na(val)) {
    # Structural per-class counts keep the blank convention of the
    # n_groups / fixed_effects block family: an em-dashed "Events"
    # would read as a missing value on a class where the count is
    # simply not a concept (documented Cox-only row).
    if (identical(token, "n_events")) {
      return("")
    }
    return(spicy_str("cell_undefined"))
  }
  # p-value of the change-test: APA-style p formatting.
  if (identical(token, "p_change")) {
    return(format_p_value(val, decimal_mark = decimal_mark, digits = p_digits))
  }
  if (token %in% .COUNT_FIT_TOKENS) {
    return(.fmt_count(val, decimal_mark = decimal_mark))
  }
  prec <- switch(
    token,
    # nocov start -- the counts are returned by .fmt_count() above
    nobs = 0L,
    n_events = 0L,
    weighted_nobs = 0L,
    # nocov end
    r2 = fit_digits,
    adj_r2 = fit_digits,
    omega2 = fit_digits,
    r2_robust = fit_digits,
    adj_r2_robust = fit_digits,
    n_outliers = 0L, # nocov -- a count, returned above
    pseudo_r2_mcfadden = fit_digits,
    theta = fit_digits,
    alpha = fit_digits,
    delta = fit_digits,
    within_r2 = fit_digits,
    between_r2 = fit_digits,
    overall_r2 = fit_digits,
    phi = fit_digits,
    nu = fit_digits,
    scale = fit_digits,
    max_cluster_size = 0L, # nocov -- a count, returned above
    r2_bayes = fit_digits,
    elpd_loo = ic_digits,
    looic = ic_digits,
    waic = ic_digits,
    qic = ic_digits,
    qicu = ic_digits,
    pseudo_r2_nagelkerke = fit_digits,
    pseudo_r2_tjur = fit_digits,
    pseudo_r2_ferrari = fit_digits,
    r2_deviance = fit_digits,
    r2_marginal = fit_digits,
    r2_conditional = fit_digits,
    icc = fit_digits,
    sigma = fit_digits,
    rmse = fit_digits,
    f2 = fit_digits,
    aic = ic_digits,
    aicc = ic_digits,
    bic = ic_digits,
    # Phase 7c22 (item b): deviance is on the same likelihood scale as
    # AIC / BIC / AICc (large values, IC family). The default
    # `ic_digits = 1L` matches Stata `estat ic` and SAS PROC LOGISTIC
    # convention; the previous `digits` (= 2L by default) over-
    # specified the precision for values typically in the hundreds.
    deviance = ic_digits,
    # The log-likelihood is on the scale of the AIC it gives.
    log_lik = ic_digits,
    concordance = fit_digits,
    # Change tokens: precision matches the absolute version
    r2_change = fit_digits,
    adj_r2_change = fit_digits,
    f2_change = fit_digits,
    f_change = digits,
    lrt_change = digits,
    wald_f_change = digits,
    wald_chi2_change = digits,
    aic_change = ic_digits,
    aicc_change = ic_digits,
    bic_change = ic_digits,
    deviance_change = ic_digits,
    digits
  )
  if (token %in% .NESTED_SIGNED_TOKENS) {
    # A difference between adjacent models (.NESTED_SIGNED_TOKENS) shows
    # its sign: "+0.07", "-9.4", an exact zero unsigned. Test statistics,
    # the deviance drop and p (change) stay unsigned. The token set is
    # shared with `.cell_to_string()` and the Excel number format, so
    # every output signs the same rows.
    return(format_signed(val, prec, decimal_mark))
  }
  format_fixed(val, prec, decimal_mark)
}

# A fit statistic or a count in fixed notation at every size.
# `format_number()` turns to scientific notation from 1e7 on, which suits
# a coefficient such as an exponentiated intercept, but a national
# survey's weighted n of 255345910 then printed "3e+08", and an AIC over
# 1e7 lost its decimals. Below 1e7 this prints what `format_number()`
# prints. Shared by the console and the string engines (`.cell_to_string()`).
format_fixed <- function(x, digits, decimal_mark = ".") {
  out <- .unsign_zero(
    formatC(x, format = "f", digits = digits, decimal.mark = ".")
  )
  if (!identical(decimal_mark, ".")) {
    out <- chartr(".", decimal_mark, out)
  }
  .group_digits(out)
}


# ---- Factor header row ---------------------------------------------------

# THE producer of a factor / block header's Variable cell.
#
# Two bodies print this string: the character body the console renders
# (build_factor_header_row(), just below) and the typed body the six rich
# engines read (regression_structured.R).
# They used to build it independently -- the comment on the second one
# said "Mirrors build_factor_header_row()'s Variable cell content", which
# is the whole problem: a mirror is a copy that nothing keeps true. They
# agree by construction now.
#
# Resolution order, the package-wide rule for a display label: a user
# override for this key, then the registry, then the key itself. The
# `%` in a user label or in a reference level is safe -- both travel as
# sprintf ARGUMENTS, never as the template.
.reg_factor_header_text <- function(
  factor_term,
  labels,
  reference_style = "row",
  ref_level = NA_character_
) {
  header <- spicy_fmt(
    "label_block_header",
    .reg_factor_display(factor_term, labels)
  )
  # Q5 \u2013 annotation mode bakes "[ref: <level>]" into the factor
  # header so the reference level remains readable even though the
  # ref ROW was dropped during alignment.
  if (
    identical(reference_style, "annotation") &&
      !is.na(ref_level) &&
      nzchar(ref_level)
  ) {
    return(spicy_fmt(
      "label_ref_annotation",
      header,
      ref_level
    ))
  }
  header
}

# A variable or a block as its header names it, without the colon.
.reg_factor_display <- function(factor_term, labels) {
  if (factor_term %in% names(labels)) {
    return(labels[[factor_term]])
  }
  .reg_untick(.reg_block_label(factor_term))
}

# A reference level as the table writes it outside its row (the
# annotation of the header, the reference note): the label `labels` gives
# the name its coefficient would have ("cyl4"), as the row takes it
# (`format_term_label()`), else the level. In a component the variable
# comes with it, "mined: no", without the name of the block that a flat
# row repeats.
.reg_ref_level_label <- function(
  factor_term,
  level,
  labels,
  term = paste0(factor_term, level)
) {
  key <- intersect(c(term, paste0(factor_term, level)), names(labels))
  if (length(key) == 0L) {
    return(.reg_component_level_display(level, factor_term, term))
  }
  pre <- .reg_flat_prefix(factor_term)
  lab <- labels[[key[1L]]]
  if (startsWith(lab, pre)) substring(lab, nchar(pre) + 1L) else lab
}

# The references the header above row `rt` names, NA without one: that of
# its factor, or those of the factors of its component. `refs`: the
# `factor_refs` of the aligned table.
.reg_header_refs <- function(refs, rt, labels) {
  refs <- refs[refs$factor_term %in% rt$factor_term, ]
  if (NROW(refs) == 0L) {
    return(NA_character_)
  }
  paste(
    mapply(
      .reg_ref_level_label,
      refs$factor_term,
      refs$factor_level,
      term = refs$term,
      MoreArgs = list(labels = labels)
    ),
    collapse = spicy_str("note_reference_categories_sep")
  )
}

# The reference of the factor the flat row `rt` is a level of, named by
# that factor; NA for any other row. The row names its variable: the
# reference is the level alone, in a component too.
.reg_flat_ref <- function(refs, rt, labels) {
  fct <- .reg_row_factor(rt$factor_term, rt$factor_level, rt$term)
  i <- match(fct, refs$factor)
  if (is.na(i)) {
    return(NA_character_)
  }
  ref <- .reg_ref_level_label(
    refs$factor_term[i],
    refs$factor_level[i],
    labels,
    refs$term[i]
  )
  var <- sub("^.*::", "", fct)
  pre <- paste0(.reg_factor_display(var, labels), .reg_level_sep())
  if (fct != rt$factor_term && startsWith(ref, pre)) {
    ref <- substring(ref, nchar(pre) + 1L)
  }
  stats::setNames(ref, fct)
}

# The columns whose value belongs to a term as a whole, not to one of its
# rows: the term-level tests, partial effect sizes and VIF of
# table_regression(), and the N and R-squared of each univariable model of
# table_regression_uv(). Under the header of a factor ("cyl:") they are
# shown once, on the header, and the level rows leave the cell empty; a
# term of one row, or the flat layout, keeps them on its row. Display
# only: tidy(), glance() and output = "long" keep them on every row.
.REG_TERM_LEVEL_TOKENS <- c(.PARTIAL_ES_TOKENS, "vif", "n", "r2", "adj_r2")

.reg_term_level_cols <- function(col_spec) {
  tk <- vapply(col_spec, function(cs) cs$token %||% NA_character_, "")
  vapply(col_spec, `[[`, character(1), "col_name")[
    tk %in% .REG_TERM_LEVEL_TOKENS
  ]
}

# Moves the term-level cells of each block onto its header row: the first
# filled cell of a level row (they all carry the same value, or the first
# alone, as N does), then empties the cells of every row of the block.
# `blocks`: list(header, rows, levels) of body row indices. Shared by
# the console body (strings) and the structured body (numbers), whose
# emptied cells drop their entries in the side tables of their row
# (`clear(row, col)`). A lifted value has none to move: the display and
# star tables hold other tokens, and the status table only empty cells.
.reg_lift_term_cells <- function(
  body,
  blocks,
  cols,
  is_empty,
  clear = NULL
) {
  if (length(blocks) == 0L || length(cols) == 0L) {
    return(body)
  }
  for (b in blocks) {
    for (cn in cols) {
      v <- body[[cn]]
      src <- b$levels[!is_empty(v[b$levels])]
      if (length(src) == 0L) {
        next
      }
      body[[cn]][b$header] <- v[src[1L]]
      body[[cn]][b$rows] <- if (is.character(v)) "" else NA
      if (!is.null(clear)) {
        for (r in b$rows) {
          clear(r, cn)
        }
      }
    }
  }
  body
}

# Whether row `i` of `term_meta` is the AME that heads the block below it
# (`.reg_key_rows()`): a plain row keyed as the term of the next row's
# block. The grouped layout only; in the flat one it is the row above the
# term's columns.
.reg_ame_heads_block <- function(term_meta, i, aligned, grouped) {
  isTRUE(grouped) &&
    is.na(term_meta$factor_term[[i]]) &&
    term_meta$term[[i]] %in% aligned$ame_heads &&
    i < nrow(term_meta) &&
    identical(term_meta$factor_term[[i + 1L]], term_meta$term[[i]])
}

build_factor_header_row <- function(
  factor_term,
  col_spec,
  labels,
  reference_style = "row",
  ref_level = NA_character_
) {
  header <- .reg_factor_header_text(
    factor_term,
    labels,
    reference_style,
    ref_level
  )
  cells <- list(Variable = header)
  for (cs in col_spec) {
    cells[[cs$col_name]] <- ""
  }
  .cells_row(cells)
}


# ---- Stars (Q12) ---------------------------------------------------------

# Resolve stars argument to a named numeric vector (or NULL when off).
# Sorted strictest first \u2192 applied with cumulative "lowest threshold met"
# semantics in format_stars().
resolve_stars_thresholds <- function(stars) {
  if (isFALSE(stars) || is.null(stars)) {
    return(NULL)
  }
  if (isTRUE(stars)) {
    return(stats::setNames(
      c(0.001, 0.01, 0.05),
      c(
        spicy_str("symbol_star_001"),
        spicy_str("symbol_star_01"),
        spicy_str("symbol_star_05")
      )
    ))
  }
  if (!is.numeric(stars) || is.null(names(stars))) {
    return(NULL)
  }
  stars[order(stars)]
}

format_stars <- function(p, stars_map) {
  if (is.null(stars_map) || is.na(p)) {
    return("")
  }
  for (sym in names(stars_map)) {
    if (p < stars_map[[sym]]) return(sym)
  }
  ""
}


# ---- Empty render fallback -----------------------------------------------

empty_render_table <- function() {
  out <- data.frame(Variable = character(0), stringsAsFactors = FALSE)
  attr(out, "title") <- NULL
  attr(out, "note") <- NULL
  attr(out, "col_spec") <- list()
  out
}
