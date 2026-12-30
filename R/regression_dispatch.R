# Output dispatch for table_regression() -- Step 11.
#
# Each output engine opens with `.spicy_require()` (R/abort.R), the
# package's one guard for a suggested package and its version, whose
# messages its own tests cover.
#
# Per dev/table_regression_design.md `output` arg: routes the rendered
# character data.frame to one of nine destinations:
#
#   default     -- printable spicy_regression_table (data.frame subclass);
#                 print() delegates to spicy_print_table().
#   data.frame  -- the displayed table with its numbers: as.data.frame()
#                 of the default object
#   long        -- broom-style long tibble (one row per
#                 model_id x term x estimate_type)
#   tinytable   -- tinytable::tt() wrapper
#   gt          -- gt::gt() wrapper
#   flextable   -- flextable::flextable() wrapper
#   excel       -- openxlsx2 workbook saved by wb_save(); returns
#                 invisible(excel_path), as the descriptive tables do
#   clipboard   -- clipr::write_clip() side-effect; returns
#                 invisible(rendered)
#   word        -- flextable + officer save_as_docx; returns
#                 invisible(word_path)
#
# File-path outputs validate the path upstream (regression_validate.R
# Phase F).

dispatch_regression_output <- function(
  rendered,
  aligned,
  output = "default",
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  labels = NULL
) {
  output <- match.arg(
    output,
    c(
      "default",
      "data.frame",
      "long",
      "tinytable",
      "gt",
      "flextable",
      "excel",
      "clipboard",
      "word"
    )
  )

  switch(
    output,
    default = output_default(rendered, aligned, labels),
    data.frame = as.data.frame(output_default(rendered, aligned, labels)),
    long = output_long(aligned, note = attr(rendered, "note", exact = TRUE)),
    tinytable = .spicy_tt_file(output_tinytable(rendered), file),
    gt = output_gt(rendered),
    flextable = output_flextable(rendered),
    excel = output_excel(rendered, excel_path, excel_sheet, excel_append),
    clipboard = output_clipboard(rendered, clipboard_delim),
    word = output_word(rendered, word_path, word_template, word_append),
    # nocov start -- defensive: match.arg() above forbids any other
    # value, so this branch is unreachable in practice.
    spicy_abort(
      sprintf("Unknown output \"%s\".", output),
      class = "spicy_invalid_input"
    )
    # nocov end
  )
}

# ---- default: printable spicy_regression_table ---------------------------

# Provenance attributes promised by the \value section: the model ids
# in table order, and each model's outcome variable (lifted from the
# per-row values carried in the aligned long frame).
.regression_provenance <- function(aligned) {
  cf <- aligned$coefs_aligned
  model_ids <- aligned$model_ids %||% unique(cf$model_id)
  outcome <- vapply(
    model_ids,
    function(m) {
      o <- if (!is.null(cf) && "outcome" %in% names(cf)) {
        cf$outcome[cf$model_id == m]
      } else {
        character(0)
      }
      o <- o[!is.na(o)]
      # A model without a coefficient row (a fit-only table, every row
      # selected away) names its outcome in its fit statistics.
      fs <- aligned$fit_stats_aligned
      if (length(o) == 0L && !is.null(fs) && "outcome" %in% names(fs)) {
        o <- fs$outcome[fs$model_id == m & !is.na(fs$outcome)]
      }
      if (length(o) > 0L) o[1L] else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  # A table of outcomes (the one table whose fit statistics come one row
  # per outcome, .reg_block_fit_stats()) has no one outcome: its rows
  # name theirs.
  if (!is.null(aligned$fit_stats_data)) {
    outcome[] <- NA_character_
  }
  list(model_ids = model_ids, outcome = outcome)
}

# The aligned coefficients as the machine outputs give them: each row
# under the name its model gives it (`.reg_coef_terms()`).
.reg_long_coef_terms <- function(aligned) {
  long <- aligned$coefs_aligned
  if (!is.null(long)) {
    long$term <- .reg_coef_terms(long, aligned$coef_terms, by_type = TRUE)
  }
  long
}

# The fit statistics with the groups of each grouping factor, one column
# `n_groups.<factor>` per factor (the counts of the "Groups (<factor>)"
# rows), for glance(); NA for a model without that factor.
.fit_stats_with_groups <- function(fs, n_groups_by_model) {
  if (is.null(fs) || !length(n_groups_by_model) || is.null(fs$model_id)) {
    return(fs)
  }
  facs <- unique(unlist(lapply(n_groups_by_model, names)))
  for (g in facs) {
    fs[[paste0("n_groups.", g)]] <- vapply(
      as.character(fs$model_id),
      function(m) {
        n <- n_groups_by_model[[m]]
        if (g %in% names(n)) as.numeric(n[[g]]) else NA_real_
      },
      numeric(1),
      USE.NAMES = FALSE
    )
  }
  fs
}

# Carries the analytic data as attributes so broom methods (tidy,
# glance) can read them without re-running the pipeline, and the label
# of each term (`labels`, the renderer's map) for the `label` column of
# `as.data.frame()`.
output_default <- function(rendered, aligned, labels = NULL) {
  attr(rendered, "spicy_long") <- .reg_long_coef_terms(aligned)
  attr(rendered, "spicy_fit_stats") <- .fit_stats_with_groups(
    aligned$fit_stats_data %||% aligned$fit_stats_aligned,
    aligned$n_groups_by_model
  )
  prov <- .regression_provenance(aligned)
  attr(rendered, "model_ids") <- prov$model_ids
  attr(rendered, "outcome") <- prov$outcome
  attr(rendered, "var_labels") <- labels
  # The note as printed, a raw note (`I()`) as typed.
  attr(rendered, "note") <- .note_plain(attr(rendered, "note", exact = TRUE))
  # This family bakes its display strings at build time, so the style
  # never had to survive the call -- until `inline()` re-formatted the
  # same body from the typed contract to cite one cell. The levers with
  # no formal (`p_bands`, `p_sigfig`, `ci_sep`, ...) ride along like the
  # other formatting attributes; with no style the stamp is a no-op.
  rendered <- .style_stamp(rendered)
  # The language the table was built in: `table_stack()` refuses to stack
  # tables of two languages, and renders a stack in theirs.
  attr(rendered, "language") <- .spicy_language_code()
  class(rendered) <- c("spicy_regression_table", "spicy_table", "data.frame")
  rendered
}

# ---- long: broom-style long format ---------------------------------------

# Returns the aligned long extract with broom-canonical column names,
# as the long-format tibble (`tbl_df`) documented in the \value
# section, with the note as printed (the attribute every data frame of
# the family carries). Columns:
#   model_id, term, estimate_type, estimate, std.error, conf.low,
#   conf.high, statistic, df, df.residual, p.value, p_unadjusted (under
#   `p_adjust`), test_type, nobs,
#   r.squared, adj.r.squared, ..., is_singular, is_intercept,
#   is_reference, factor_term, factor_level, ..., partial_type
output_long <- function(aligned, note = NULL) {
  long <- .reg_long_coef_terms(aligned)
  if (is.null(long)) {
    long <- empty_coefs_aligned()
  }
  # broom's names (decision 1 of the ADR of 2026-10-20), the sample size
  # and the fit of a row's own fit included, under the names glance()
  # gives them: a univariable screen fills them per predictor; a single
  # model leaves them NA here, its values are glance()'s. The residual df
  # of an F row is its own test's, filled on every model.
  long <- .rename_cols(
    long,
    c(
      se = "std.error",
      ci_low = "conf.low",
      ci_high = "conf.high",
      df_residual = "df.residual",
      p_value = "p.value",
      n_obs = "nobs",
      r2 = "r.squared",
      adj_r2 = "adj.r.squared"
    )
  )
  long$order_idx <- NULL
  long$p_in_family <- NULL
  # The hypothesis of the partial rows' test, then whether the estimate is
  # exponentiated, last, as in tidy().
  long$exponentiated <- .reg_long_exponentiated(long)
  last <- c("partial_type", "exponentiated")
  long <- long[c(setdiff(names(long), last), last)]
  out <- maybe_as_tibble(long)
  attr(out, "note") <- .note_plain(note)
  out
}

# ---- spanner helpers (shared by rich-output dispatchers) -----------------

# Strip the "Label: " prefix from spanner-covered column names. Rich
# outputs that draw their own spanner row (gt, flextable, tinytable,
# excel, word) display the model label above the sub-columns, so the
# in-column prefix would be redundant.
#
# The pattern is escaped by `.escape_regex()`, the package's one such
# helper. The local copy this used to call was the same character class
# minus the backslash, so a model label containing one produced a
# pattern that quietly matched nothing.
.strip_spanner_prefix <- function(body, spanners) {
  for (lbl in names(spanners)) {
    idx <- spanners[[lbl]]
    prefix <- paste0(lbl, ": ")
    pat <- paste0("^", .escape_regex(prefix))
    names(body)[idx] <- sub(pat, "", names(body)[idx])
  }
  body
}

# (Removed in v0.13: `.detect_level_rows` / `.trim_level_indent`.
# Their job is now performed at the renderer level: build_structured_body()
# records the indent depth of each row in `body$.indent`, so engines no
# longer need to re-parse the Variable column's whitespace prefix.)

# Parse a bracketed CI cell ("[lo, hi]" or "[lo; hi]" -- the separator
# adapts to `decimal_mark`) into its lo / hi components.
#
# Robust against:
#   * empty / whitespace-only cells  -> returns (\"\", \"\")
#   * en-dash or other non-bracket scalar  -> duplicates value to both
#     so reference-level rows and unavailable cells render uniformly
#     across the new LL / UL columns;
#   * pre-padding inserted by align_ci_strings() (leading / inner /
#     trailing whitespace) -- trimmed in the returned components.
# Build the two-row column-header structure used by `excel`,
# `clipboard`, and `flextable`. Mirrors the table_continuous_lm
# convention: the "top" header row carries the per-column labels
# (B, SE, p, ...) plus a `ci_label` (e.g., "95% CI") repeated over
# each LL / UL pair so it can be merged in rich engines; the
# "bottom" header row carries the LL / UL sub-labels only over the
# CI pairs, empty elsewhere.
#
# When `spanners` is non-null, the per-column labels are stripped
# of their multi-model "Label: " prefix (the Model spanner sits in
# its own row above the column-labels row in rich outputs).
.build_label_rows <- function(
  body,
  ci_spanners,
  spanners = NULL,
  col_meta = NULL,
  stub = spicy_str("header_variable")
) {
  n <- ncol(body)
  # Prefer `col_meta$display_label` per column when available: it
  # already strips both the "Model X: " prefix and the dedup `.N`
  # suffix that R's data.frame contract appends when two blocks of
  # `show_columns` share a label (e.g. "95% CI" / "95% CI.2").
  # Falls back to the legacy strip-prefix-only path when col_meta
  # isn't supplied (older callers / non-table_regression body).
  top <- if (!is.null(col_meta)) {
    vapply(
      names(body),
      function(nm) {
        .lookup_display_label(nm, col_meta, stub)
      },
      character(1)
    )
  } else if (!is.null(spanners) && length(spanners) > 0L) {
    stripped <- .strip_spanner_prefix(body, spanners)
    names(stripped)
  } else {
    names(body)
  }
  for (cs in ci_spanners) {
    if (length(cs$cols) >= 1L) {
      top[cs$cols] <- cs$label
    }
  }
  bot <- rep("", n)
  for (cs in ci_spanners) {
    if (length(cs$cols) >= 2L) {
      bot[cs$cols[1L]] <- spicy_str("header_ci_ll")
      bot[cs$cols[2L]] <- spicy_str("header_ci_ul")
    }
  }
  list(top = top, bottom = bot)
}

# Resolve the display label for a body (char-format) column name.
# Direct match on `col_meta[[nm]]` handles single-field tokens (B,
# SE, p, AME, t, β, partial_chi2, partial_f, ...). CI tokens are split LL/UL in
# `col_meta` but merged into one `"95% CI"` / `"95% CI.2"` cell in
# the char body — the direct lookup misses, so we fall back to the
# `: LL` variant which carries the same `display_label` ("95% CI").
.lookup_display_label <- function(
  nm,
  col_meta,
  stub = spicy_str("header_variable")
) {
  m <- col_meta[[nm]]
  if (!is.null(m)) {
    # A cell that holds its estimate's SE or interval is headed by both.
    return(m$in_cell$label %||% m$display_label %||% nm)
  }
  m_ll <- col_meta[[.reg_ci_sub_name(nm, .REG_CI_ROLE_LL)]]
  if (!is.null(m_ll)) {
    return(m_ll$display_label %||% nm)
  }
  # The label column is the one body column with no `col_meta` entry:
  # it carries no statistic, so nothing ever wrote one for it. Its
  # header comes from the registry, not from its key -- without this
  # the console, the Excel sheet and the clipboard would each print
  # the frozen key while every other engine printed the label.
  if (identical(nm, .REG_KEY_VARIABLE)) {
    return(stub)
  }
  nm
}

# Warn when `fit_stats_layout = "merged"` is ignored by gt, which
# merges no cells of the body: `gt::tab_spanner()` spans column
# labels. The user passed a non-default value, so a classed warning
# closes the loop rather than letting the table render in
# `"first_col"` mode without explanation. tinytable, flextable, excel
# and word honor the layout (tinytable in HTML, LaTeX and Typst; its
# markdown grid keeps the value in the first column of the model).
.warn_merged_layout_ignored <- function(rendered, engine) {
  fit_stats_layout <- attr(rendered, "fit_stats_layout") %||% "first_col"
  if (!identical(fit_stats_layout, "merged")) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "`fit_stats_layout = \"merged\"` is not supported by `output = \"%s\"`.",
        engine
      ),
      "i" = "Falling back to `\"first_col\"` layout for the fit-stat rows.",
      "i" = "For merged fit-stat cells, use `output = \"tinytable\"`, `\"flextable\"`, `\"excel\"`, or `\"word\"`."
    ),
    class = "spicy_ignored_arg"
  )
}

# Compute the cell ranges to merge for each fit-stat row when
# `fit_stats_layout = "merged"`. For each fit-stat row (i.e., body
# rows from `group_sep` to `nrow(body)`), each model's range of
# numeric sub-columns is merged into a single wide cell containing
# the fit-stat value. The value is written into the first sub-
# column of the model (the rendered body's layout); the merge
# extends that cell visually across the model's remaining sub-
# columns.
#
# Returns:
#   list of merge specs. Each spec is list(row, cols) where:
#     - row is the body row index (1-based) of the fit-stat row;
#     - cols is the integer vector of body column indices (with
#       Variable at 1) covered by the model's sub-columns.
#   For single-model output (no `spanners`), every fit-stat row is
#   merged across all data columns. For multi-model output, each
#   fit-stat row produces ONE merge spec per model.
.fit_stat_merge_ranges <- function(body, spanners, group_sep) {
  n_rows <- nrow(body)
  n_cols <- ncol(body)
  if (
    length(group_sep) == 0L ||
      group_sep[1L] < 2L ||
      group_sep[1L] > n_rows ||
      n_cols < 2L
  ) {
    return(list())
  }
  fit_rows <- seq.int(group_sep[1L], n_rows)
  # Each model's column range. Without spanners, the single "model"
  # covers cols 2..n_cols.
  model_ranges <- if (is.null(spanners) || length(spanners) == 0L) {
    list(2:n_cols)
  } else {
    unname(spanners)
  }
  specs <- list()
  for (row in fit_rows) {
    for (cols in model_ranges) {
      if (length(cols) >= 2L) {
        specs[[length(specs) + 1L]] <- list(row = row, cols = cols)
      }
    }
  }
  specs
}

# The fit cells an engine merges: the ranges a stacked table carries
# (`fit_merge_specs`, its "merged" panels only), else every fit row of
# a table in `fit_stats_layout = "merged"`, else none. Read before the
# decimal padding, which aligns these cells among themselves.
.reg_fit_merge_specs <- function(rendered, body, spanners) {
  specs <- attr(rendered, "fit_merge_specs")
  if (
    is.null(specs) && identical(attr(rendered, "fit_stats_layout"), "merged")
  ) {
    group_sep <- as.integer(attr(rendered, "group_sep_rows") %||% integer(0))
    specs <- .fit_stat_merge_ranges(body, spanners, group_sep)
  }
  specs %||% list()
}

# The note of the outputs that head the bounds of an interval "LL" and
# "UL" in columns of their own (tinytable, gt, flextable, Word, Excel,
# the clipboard), which defines them; the console prints "[LL, UL]" in
# one cell and keeps `attr(, "note")`.
.reg_bounds_note <- function(rendered) {
  attr(rendered, "spicy_bounds_note", exact = TRUE) %||%
    attr(rendered, "note", exact = TRUE)
}

# ---- tinytable -----------------------------------------------------------

output_tinytable <- function(rendered) {
  .spicy_require("tinytable", "Output `\"tinytable\"`")
  title <- attr(rendered, "title")
  note <- .reg_bounds_note(rendered)
  # Every rule the console draws between blocks: the coefficients /
  # fit-stats divide (`group_sep_rows`) AND the rule that opens a
  # subordinate block -- ordinal `Thresholds:`, mixed-model
  # `Random effects:` (`section_sep_rows`).
  group_sep <- sort(unique(c(
    as.integer(attr(rendered, "group_sep_rows") %||% integer(0)),
    as.integer(attr(rendered, "section_sep_rows") %||% integer(0))
  )))

  # ---- Read structured (typed) body, derive padded display strings ----
  # tinytable's native HTML `align = "d"` does NOT decimal-align: it
  # falls back to `text-align: center` with a uniform per-column
  # precision. To get true decimal alignment we mirror the flextable /
  # table_continuous_lm convention: pre-format each cell to its final
  # display string (en-dash for reference rows, "<.001" for
  # below-threshold p-cells, decimal-formatted numerics elsewhere) via
  # `.format_structured_to_string_body()`, then pad with figure-spaces
  # (U+2007, digit-width) via `.pad_for_decimal_align()` so every cell
  # in a column has the same character width on each side of the
  # decimal mark. Center-aligning the now-uniform-width cells produces
  # visually exact decimal alignment in any font whose figure-space
  # matches digit width (true for all common serif / sans / monospace
  # web fonts).
  struct <- .reg_engine_view(attr(rendered, "structured"))
  body <- .format_structured_to_string_body(struct)
  # The fit cells merged below are padded among themselves, per model.
  fit_specs <- .reg_fit_merge_specs(rendered, body, struct$spanners)
  # The padding as phantoms, written in each output's markup when the
  # table is built for it (`.spicy_tt_cell_marks()`, R/cells_rich.R).
  body <- .stack_stub_keep(
    .pad_for_decimal_align(body, struct, skip = fit_specs, phantom = TRUE),
    body,
    rendered
  )
  # The groups serve the Word tab stops of flextable only.
  attr(body, "spicy_cell_groups") <- NULL
  spanners <- struct$spanners
  ci_spanners <- struct$ci_pairs
  level_rows <- .struct_indent_rows(struct)
  has_model_spanner <- !is.null(spanners) && length(spanners) > 0L
  has_ci_spanner <- length(ci_spanners) > 0L

  # Strip "Model X: " prefix from structured col names for multi-model
  # display (the model spanner above carries the prefix), then rename
  # "95% CI: LL" / "95% CI: UL" sub-cols to their bare role for the
  # column-labels row. Keep the PRE-strip col names so `col_meta`
  # lookups (which key on the original prefixed names) still resolve
  # after `strip_spanner_prefix` rewrites `body`'s colnames.
  struct_col_names_orig <- names(.struct_display_body(struct$body))
  if (has_model_spanner) {
    body <- .strip_spanner_prefix(body, spanners)
  }
  for (cs in ci_spanners) {
    if (length(cs$cols) >= 2L) {
      names(body)[cs$cols[1L]] <- spicy_str("header_ci_ll")
      names(body)[cs$cols[2L]] <- spicy_str("header_ci_ul")
    }
  }
  ci_cols_set <- unlist(lapply(ci_spanners, function(cs) cs$cols))
  body_names_orig <- names(body)

  # Factor-level rows carry the console's two-space indent in the
  # Variable cell, and the engine indents them again below
  # (`indent = 1` + `padding-left`). One indentation is the design;
  # two is an artifact of reading a display string as data. The
  # engine's own indent is the one that survives every backend, so
  # the cell text is cleaned here.
  if (length(level_rows) > 0L) {
    body[[1L]][level_rows] <- sub("^[ \t]+", "", body[[1L]][level_rows])
  }

  # Header labels. Every per-column label sits in the column-labels row,
  # the lowest row of the header, as in a stacked table: a label of one
  # line is set at the bottom of the header, on the line of "LL" / "UL".
  #   * WITH a CI pair -- a spanner row above carries the "95% CI" label
  #     over its LL / UL pair, blank over the other columns. Rows, top to
  #     bottom: Model spanner (multi-model only) | CI spanner | labels.
  #   * WITHOUT a CI pair -- no spanner row. Rows: Model spanner
  #     (multi-model only) | B SE p.
  # The rule arithmetic below reads `has_ci_spanner` for the rows that
  # exist. (CI columns were already renamed to LL / UL above.)
  col_label <- function(j) {
    # Column 1 is the label column: no `col_meta` entry, header from
    # the registry. Both callers below reach it -- the no-spanner
    # branch as a column label, the spanner branch as a 1-wide group.
    if (j == 1L) {
      return(.reg_stub_header(struct))
    }
    # Look up `col_meta` by the ORIGINAL prefixed col name (e.g.
    # "Step 1: p.2") because `col_meta` is keyed on the structured
    # col names, NOT on the post-strip body colnames. Use the
    # `display_label` (e.g. "p") -- this is what was set at the bare
    # `header_short` level, stripped of both the model prefix and any
    # dedup `.N` suffix.
    struct$col_meta[[struct_col_names_orig[j]]]$display_label %||%
      body_names_orig[j]
  }
  for (j in seq_along(body_names_orig)) {
    if (!(j %in% ci_cols_set)) {
      names(body)[j] <- col_label(j)
    }
  }
  n_cols <- ncol(body)
  tt <- tinytable::tt(
    body,
    # No title, no caption: an empty one is written "Table 1:" in Typst.
    caption = if (!is.null(title) && nzchar(title)) title,
    notes = if (!is.null(note)) note else NULL
  )
  gspec <- list()
  for (cs in ci_spanners) {
    gspec[[length(gspec) + 1L]] <- cs$cols
    names(gspec)[length(gspec)] <- cs$label
  }
  # tinytable's `group_tt(j = list)` accesses entries via
  # `idx[[name]]` during sanitization, so when the named list has
  # duplicate names (e.g. multiple "95% CI" / "B" / "p" / etc. when
  # `show_columns` requests overlapping blocks OR when multi-model
  # repeats per-col labels across models), only the FIRST entry per
  # name reaches the rendered header. Workaround: append zero-width
  # spaces (U+200B) to every duplicate occurrence to make names
  # internally unique while keeping the rendered label identical.
  # Each successive duplicate gets one extra ZWSP. The ZWSPs are
  # stripped from the rendered `table_string` by the finalize
  # callback below.
  if (length(gspec) > 0L) {
    seen <- character(0)
    new_names <- names(gspec)
    for (k in seq_along(new_names)) {
      nm <- new_names[k]
      n_prev <- sum(seen == nm)
      if (n_prev > 0L) {
        new_names[k] <- paste0(nm, strrep("\u200B", n_prev))
      }
      seen <- c(seen, nm)
    }
    names(gspec) <- new_names
    tt <- tinytable::group_tt(tt, j = gspec)
  }
  # Multi-model: stack the Model spanner row on TOP of the per-col
  # spanner row added above. tinytable's `group_tt(j = spanners)`
  # accepts a named list `model_label = col_range` directly when
  # labels are unique -- and they are, because
  # `validate_resolved_model_labels()` refuses a table whose models
  # would share one. A named list does NOT deduplicate: it silently
  # keeps the first entry per name, which is exactly the collapse that
  # guard exists to prevent, so no ZWSP workaround is owed here.
  if (has_model_spanner) {
    tt <- tinytable::group_tt(tt, j = spanners)
  }

  # Mirror the table_continuous_lm pipeline exactly:
  #   1. theme_empty() to clear default cell padding / line styling.
  #   2. format_tt(escape = TRUE) to HTML-escape special characters in
  #      body cells -- in particular, the "<" in below-threshold
  #      tokens like "<.001" would otherwise be parsed as the start of
  #      an HTML tag by the browser. Skipped for LaTeX / typst output
  #      (those backends do their own escaping).
  #      The note is deliberately EXCLUDED (tinytable's "all" minus
  #      "notes"): tinytable writes it inside Typst's text([...]) and
  #      LaTeX's note{}={...}, and its escaper cannot tell the text from
  #      that wrapper. The finalizer of .spicy_tt_bare() escapes the note
  #      for each output instead (R/tt_theme.R). Cell escaping still
  #      applies, so real CI brackets stay protected.
  #   3. alignment ("l" on Variable, "c" on numeric cols -- pre-padded
  #      via .pad_for_decimal_align so center-aligning yields true
  #      decimal alignment in any digit-width-figure-space font).
  #   4. spanner-row centering.
  #   5. APA borders LAST.
  tt <- .spicy_tt_bare(tt, decimal_mark = struct$format_spec$decimal_mark)
  tt <- .spicy_tt_escape(tt)
  # The phantoms and superscripts of the cells, after the minus sign.
  tt@lazy_prepare <- c(tt@lazy_prepare, list(.spicy_tt_cell_marks))

  tt <- tinytable::style_tt(tt, j = 1L, align = "l")
  if (n_cols >= 2L) {
    tt <- tinytable::style_tt(tt, j = 2:n_cols, align = "c")
  }
  # The header rows of a stacked table: the label of a span (an interval,
  # a column group) merged over its columns and centered, as in the
  # header of the table. The markdown grid keeps it in its first cell,
  # flush left (`.spicy_tt_merge()`).
  for (hs in attr(rendered, "header_spans") %||% list()) {
    tt <- .spicy_tt_merge(tt, hs$row, hs$cols)
    tt <- tinytable::style_tt(
      tt,
      i = hs$row,
      j = hs$cols[[1L]],
      align = "l",
      output = "markdown"
    )
  }
  # The Outcome row: each label merged over the columns of its model,
  # centered, as the console prints it. In the markdown grid, the label
  # stays in the first column of its model (`.spicy_tt_merge()`).
  for (sp in .reg_outcome_spans(rendered)) {
    tt <- .spicy_tt_merge(tt, sp$row, sp$cols)
  }
  # fit_stats_layout = "merged": each fit value merged over the columns
  # of its model, centered. The markdown grid keeps it in the first
  # column of the model.
  for (sp in fit_specs) {
    tt <- .spicy_tt_merge(tt, sp$row, sp$cols)
  }
  # Header rows: Variable column left, the rest centered.
  tt <- tinytable::style_tt(tt, i = 0L, j = 1L, align = "l")
  if (n_cols >= 2L) {
    tt <- tinytable::style_tt(tt, i = 0L, j = 2:n_cols, align = "c")
  }
  # Spanner rows. The per-col + CI spanner row exists only when a CI
  # pair does (see the header-labels block above), so the Model row
  # sits one step higher in that case and directly above the column
  # labels otherwise.
  ci_i <- -1L # per-col + CI spanner row
  model_i <- if (has_ci_spanner) -2L else -1L
  if (has_ci_spanner) {
    tt <- tinytable::style_tt(tt, i = ci_i, j = seq_len(n_cols), align = "c")
    tt <- tinytable::style_tt(tt, i = ci_i, j = 1L, align = "l")
  }
  if (has_model_spanner) {
    tt <- tinytable::style_tt(tt, i = model_i, j = seq_len(n_cols), align = "c")
    tt <- tinytable::style_tt(tt, i = model_i, j = 1L, align = "l")
  }
  # The groups of a descriptive panel, left as in its table.
  tt <- .stack_stub_align(tt, rendered, "tinytable")

  # APA borders applied last (table_continuous_lm convention).
  # Top rule above the outermost header row.
  top_i <- if (has_model_spanner) {
    model_i
  } else if (has_ci_spanner) {
    ci_i
  } else {
    0L
  }
  tt <- tinytable::style_tt(
    tt,
    i = top_i,
    j = seq_len(n_cols),
    line = "t",
    line_width = 0.06
  )
  # Mid-rule under each model spanner (only over spanned columns).
  if (has_model_spanner) {
    # `line_trim = "lr"` shortens the under-rule by a small amount on
    # each side (booktabs `\cmidrule(lr){...}` convention), so two
    # adjacent model spanners don't have their rules touching at the
    # column boundary -- the small gap is the visual separator
    # between models. Mirrors the console renderer where the
    # cross-column join character already breaks the rule visually.
    for (lbl in names(spanners)) {
      tt <- tinytable::style_tt(
        tt,
        i = model_i,
        j = spanners[[lbl]],
        line = "b",
        line_width = 0.06,
        line_trim = "lr"
      )
    }
  }
  # Mid-rule under each CI spanner (only over LL/UL pairs).
  if (has_ci_spanner) {
    for (cs in ci_spanners) {
      tt <- tinytable::style_tt(
        tt,
        i = ci_i,
        j = cs$cols,
        line = "b",
        line_width = 0.06
      )
    }
  }
  # Sub-rule under column labels.
  tt <- tinytable::style_tt(
    tt,
    i = 0L,
    j = seq_len(n_cols),
    line = "b",
    line_width = 0.06
  )
  for (sep in group_sep) {
    if (sep >= 2L && sep <= nrow(body)) {
      tt <- tinytable::style_tt(
        tt,
        i = sep - 1L,
        j = seq_len(n_cols),
        line = "b",
        line_width = 0.03,
        line_color = "#cccccc"
      )
    }
  }
  # The header rows of a stacked table: a rule under each column group
  # and interval label, as under those of the header.
  for (hr in attr(rendered, "header_rules") %||% list()) {
    tt <- tinytable::style_tt(
      tt,
      i = hr$row,
      j = hr$cols,
      line = "b",
      line_width = 0.06,
      line_trim = if (identical(hr$kind, "spanner")) "lr" else NULL
    )
  }
  if (nrow(body) > 0L) {
    tt <- tinytable::style_tt(
      tt,
      i = nrow(body),
      j = seq_len(n_cols),
      line = "b",
      line_width = 0.06
    )
  }

  # Factor-level rows: indent the Variable cell.
  if (length(level_rows) > 0L) {
    tt <- .spicy_tt_level_indent(tt, level_rows)
  }

  # The note is set in the `<tfoot>` by the finalizer of `.spicy_tt_bare()`
  # (`.spicy_tt_note_tfoot()`, R/tt_theme.R), as in every family. This
  # finalizer strips the U+200B disambiguator added to duplicate spanner
  # labels, so the rendered output is the same however many CIs (or
  # other identically-labeled spanners) were requested; see the
  # "tinytable's `group_tt(j = list)`..." comment above.
  # The letters that mark significance, in superscript in the legend of
  # the note as in the cells.
  # (Word: in the note, before tinytable writes its XML.)
  letters <- .cell_letter_marks(struct)
  tt@lazy_prepare <- c(
    tt@lazy_prepare,
    list(structure(
      function(x) {
        x@notes <- .spicy_map_notes(x@notes, function(n) {
          .cell_legend_sup(n, letters, "docx")
        })
        x
      },
      output = "docx"
    ))
  )
  tt <- tinytable::style_tt(tt, finalize = function(x) {
    # U+200B (zero-width space); intToUtf8() keeps this source ASCII.
    zwsp <- intToUtf8(0x200B)
    if (grepl(zwsp, x@table_string, fixed = TRUE)) {
      x@table_string <- gsub(zwsp, "", x@table_string, fixed = TRUE)
    }
    if (!identical(x@output, "docx")) {
      x@table_string <- .cell_legend_sup(x@table_string, letters, x@output)
    }
    x
  })

  tt
}

# ---- gt ------------------------------------------------------------------

output_gt <- function(rendered) {
  .spicy_require("gt", "Output `\"gt\"`")
  # `fit_stats_layout = "merged"` is NOT honored for gt
  # (`tab_spanner()` covers columns, not body rows; see
  # .warn_merged_layout_ignored).
  .warn_merged_layout_ignored(rendered, "gt")

  title <- attr(rendered, "title")
  note <- .reg_bounds_note(rendered)
  group_sep <- attr(rendered, "group_sep_rows")

  # ---- Read structured (typed) body, derive padded display strings ----
  # gt's native `cols_align_decimal()` does NOT cleanly decimal-align
  # cells produced by `fmt(fns = drop_leading_zero)` (the APA p-style
  # formatter): the output is treated as an opaque character string
  # that gt's aligner mis-parses, producing artifacts like `. 213` (a
  # space between dot and digits). The same machinery handles
  # `fmt_number()` output fine, but mixing the two in one column breaks
  # alignment.
  #
  # Solution: mirror the flextable / tinytable path -- pre-format every
  # body cell to its final display string via
  # `.format_structured_to_string_body()` (en-dash for reference rows,
  # "<.001" for below-threshold p-values, decimal-formatted numerics
  # elsewhere), then pad with figure-spaces via
  # `.pad_for_decimal_align()` so every cell in a column has the same
  # width on each side of the decimal mark. gt receives an already-
  # padded character data.frame; we then skip `fmt_*`, `text_transform`
  # and `cols_align_decimal` entirely. Figure-space (U+2007) is
  # digit-width in every common web font, so the visual alignment is
  # exact when the cells are center-aligned by their fixed width.
  struct <- .reg_engine_view(attr(rendered, "structured"))
  body <- .format_structured_to_string_body(struct)
  # The padding as phantoms, written for each output gt renders by the
  # formatter of `.spicy_gt_cell_marks()` (R/cells_rich.R).
  body <- .stack_stub_keep(
    .pad_for_decimal_align(body, struct, phantom = TRUE),
    body,
    rendered
  )
  # The groups serve the Word tab stops of flextable only.
  attr(body, "spicy_cell_groups") <- NULL
  spanners <- struct$spanners
  ci_spanners <- struct$ci_pairs
  level_rows <- .struct_indent_rows(struct)
  section_sep <- attr(rendered, "section_sep_rows")

  # The Outcome row of models side by side: gt merges no body cells, so a
  # label left in the body widens the first column of its model. It goes
  # up into the header instead, as a spanner over the columns of its
  # model, between the per-column spanners and the model spanners; the
  # row's own label ("Outcome") heads column 1 at that level. A stacked
  # table keeps its Outcome rows in the body: they open its panels.
  outcome_spanners <- list()
  outcome_stub <- NULL
  orow <- .struct_outcome_row(struct)
  if (
    length(orow) == 1L &&
      is.null(attr(rendered, "outcome_spans", exact = TRUE)) &&
      is.null(attr(rendered, "header_spans", exact = TRUE))
  ) {
    ranges <- if (length(spanners)) {
      spanners
    } else {
      list(seq_along(body)[-1L])
    }
    lab <- struct$outcome_labels_by_col
    lab <- lab[nzchar(lab)]
    for (r in ranges) {
      l <- lab[names(lab) %in% names(body)[r]]
      if (length(l)) {
        outcome_spanners[[length(outcome_spanners) + 1L]] <-
          list(label = unname(l[[1L]]), cols = r)
      }
    }
    if (length(outcome_spanners)) {
      outcome_stub <- body[[1L]][orow]
      body <- body[-orow, , drop = FALSE]
      rownames(body) <- NULL
      drop_orow <- function(i) {
        i <- as.integer(i %||% integer(0))
        i <- i[i != orow]
        i - (i > orow)
      }
      level_rows <- drop_orow(level_rows)
      group_sep <- drop_orow(group_sep)
      section_sep <- drop_orow(section_sep)
    }
  }

  has_model_spanner <- !is.null(spanners) && length(spanners) > 0L
  has_ci_spanner <- length(ci_spanners) > 0L
  has_outcome_spanner <- length(outcome_spanners) > 0L
  orig_names <- names(body)
  n_cols <- ncol(body)
  n_rows <- nrow(body)

  # A multi-model column key opens with the model NAME the caller chose
  # ("Step 1: B"), which is user data, and gt writes a column id RAW
  # into the `headers="..."` attribute of every body cell -- a double
  # quote there closes the attribute early and the rest of the name is
  # re-parsed as bare attributes. `.gt_safe_ids()` is the identity on an
  # ordinary name. `orig_names` stays the KEY: `col_meta` is indexed by
  # it, and it is what `as.data.frame()` publishes.
  gt_ids <- .gt_safe_ids(orig_names)
  gt_names <- unname(gt_ids)
  names(body) <- gt_names
  # Factor-level rows: the label opens with the indent, which every
  # output of gt keeps (`.spicy_gt_level_label()`).
  body[[1L]][level_rows] <- .spicy_gt_level_label(body[[1L]][level_rows])

  # gt 1.4.0 gives every cell of a spanner row above the lowest the styles
  # of all the spanners of that row, so the label over column 1 is set
  # flush left by a rule of the table's own.
  tbl <- .spicy_gt(
    body,
    css = if (has_outcome_spanner) {
      "th#outcome_span_stub { text-align: left !important; }"
    }
  )
  tbl <- .spicy_gt_cell_marks(tbl, struct$format_spec$decimal_mark)

  # Header structure: each column carries a one-column spanner (the
  # label itself without a CI pair, a blank with one) and the "95% CI"
  # 2-wide spanner sits next to them over "LL" / "UL". With a CI pair
  # the labels (B, SE, p, ...) are the column labels, at the bottom of
  # the header; without one, the spanner row is lifted into the column
  # labels for Typst (`.spicy_gt_typst_labels()`).
  ci_cols_set <- unlist(lapply(ci_spanners, function(cs) cs$cols))
  label_list <- stats::setNames(as.list(rep("", n_cols)), gt_names)
  for (cs in ci_spanners) {
    if (length(cs$cols) >= 2L) {
      label_list[[gt_names[cs$cols[1L]]]] <- spicy_str("header_ci_ll")
      label_list[[gt_names[cs$cols[2L]]]] <- spicy_str("header_ci_ul")
    }
  }
  # With a CI pair the header has two rows, and a label of one line sits
  # in the lower one, on the line of "LL" / "UL", as in a stacked table:
  # the column labels of the other columns carry it, their one-column
  # spanners below are left blank.
  if (has_ci_spanner) {
    for (j in setdiff(seq_len(n_cols), ci_cols_set)) {
      label_list[[gt_names[j]]] <- if (j == 1L) {
        .reg_stub_header(struct)
      } else {
        struct$col_meta[[orig_names[j]]]$display_label %||% ""
      }
    }
  }
  tbl <- gt::cols_label(tbl, .list = label_list)

  # Build per-column "spanner-as-label" entries for every non-CI
  # numeric column. Each spanner is 1-wide and uses the column's
  # bare label (stripped of any "Model X: " prefix when present).
  # Col 1 ("Variable") also goes here so its label sits in the
  # spanner row, mirroring the flextable / tinytable convention.
  # nocov start -- legacy fallback: build_col_spec() always populates
  # `col_meta$display_label`, so the `strip_prefix(orig_names[j])` else
  # arm below (and this helper's body) is never reached through
  # table_regression(). Kept for structured bodies predating
  # `display_label`.
  strip_prefix <- function(nm) {
    if (has_model_spanner) {
      for (lbl in names(spanners)) {
        prefix <- paste0(lbl, ": ")
        if (startsWith(nm, prefix)) {
          return(substring(nm, nchar(prefix) + 1L))
        }
      }
    }
    nm
  }
  # nocov end
  # The id of column 1's spanner, captured where it is MADE. A
  # `tab_style()` two hundred lines below has to address that spanner to
  # flush its caption left, and used to rebuild the id from
  # `orig_names[1L]`. That worked only while the caption and the key
  # were the same string: the moment column 1's label comes from the
  # registry the two derivations part, and
  # `gt::cells_column_spanners()` aborts on an id no spanner carries --
  # taking `output = "gt"` down with it. `for` does not open a scope in
  # R, so a plain `<-` writes this frame's binding.
  col1_span_id <- NA_character_
  for (j in seq_along(orig_names)) {
    if (j %in% ci_cols_set) {
      next
    } # CI cols get their own spanner
    # Use `col_meta$display_label` for the spanner text (bare,
    # no Model prefix, no dedup `.N` suffix). Falls back to the
    # legacy `strip_prefix` path for structured bodies without
    # `display_label`.
    lbl <- struct$col_meta[[orig_names[j]]]$display_label
    bare <- if (has_ci_spanner) {
      # The label is in the column labels (above): a blank spanner.
      intToUtf8(0xA0L)
    } else if (j == 1L) {
      .reg_stub_header(struct)
    } else if (identical(lbl, "")) {
      # A column a stacked table leaves unlabeled at the top: an empty
      # label would print the column key.
      "\u00a0"
    } else if (!is.null(lbl) && nzchar(lbl)) {
      lbl
    } else {
      strip_prefix(orig_names[j]) # nocov -- legacy: display_label always set
    }
    span_id <- paste0("col_span_", j, "_", make.names(bare))
    if (j == 1L) {
      col1_span_id <- span_id
    }
    tbl <- gt::tab_spanner(
      tbl,
      label = bare,
      columns = gt_names[j],
      id = span_id
    )
  }
  # CI 2-wide spanner ("95% CI") over each LL/UL pair.
  if (has_ci_spanner) {
    for (cs in ci_spanners) {
      tbl <- gt::tab_spanner(
        tbl,
        label = cs$label,
        columns = gt_names[cs$cols],
        id = paste0("ci_span_", paste(cs$cols, collapse = "_"))
      )
    }
  }
  # The Outcome level, over the per-column spanners. Ids by position, as
  # the model spanners below; column 1 carries the row's label.
  outcome_span_ids <- character(0)
  if (has_outcome_spanner) {
    for (k in seq_along(outcome_spanners)) {
      tbl <- gt::tab_spanner(
        tbl,
        label = outcome_spanners[[k]]$label,
        columns = gt_names[outcome_spanners[[k]]$cols],
        id = paste0("outcome_span_", k)
      )
    }
    tbl <- gt::tab_spanner(
      tbl,
      label = outcome_stub,
      columns = gt_names[1L],
      id = "outcome_span_stub"
    )
    outcome_span_ids <- c(
      paste0("outcome_span_", seq_along(outcome_spanners)),
      "outcome_span_stub"
    )
  }
  # Outer Model spanner level (multi-model only). The id uses the spanner's
  # POSITION, not make.names(label): distinct labels like "Step 1" and
  # "Step.1" collapse to the same make.names() string, and gt hard-errors on
  # a duplicated spanner id (finding m2). The label still displays verbatim.
  if (has_model_spanner) {
    for (k in seq_along(spanners)) {
      lbl <- names(spanners)[k]
      cols_in_span <- gt_names[spanners[[k]]]
      tbl <- gt::tab_spanner(
        tbl,
        label = lbl,
        columns = cols_in_span,
        id = paste0("model_span_", k)
      )
    }
  }

  # APA borders + clean default styling. tab_options() suppresses
  # gt's default outer / body hlines so only the explicit APA rules
  # remain (top above the spanner / column-labels row, bottom under
  # the last body row, hair rule between coefs and fit-stats).
  # Use the same explicit hex (`#333333`, matching gt's body
  # `.gt_table { color: #333333 }`) on all three horizontal rules
  # (outer top, mid CI bracket, header-body bottom) so they read
  # as a matched typographic set. `currentColor` resolves the same
  # way for cells inside the table but isn't honored uniformly by
  # the renderer in some viewer / quarto contexts -- the explicit
  # hex sidesteps that.
  rule <- gt::cell_borders(
    sides = "bottom",
    color = "#333333",
    weight = gt::px(1)
  )
  rule_top <- gt::cell_borders(
    sides = "top",
    color = "#333333",
    weight = gt::px(1)
  )
  rule_light <- gt::cell_borders(
    sides = "bottom",
    color = "#cccccc",
    weight = gt::px(1)
  )
  tbl <- gt::tab_options(
    tbl,
    table.border.top.width = gt::px(0),
    table.border.bottom.width = gt::px(0),
    table_body.border.top.width = gt::px(0),
    table_body.border.bottom.width = gt::px(0),
    table_body.hlines.color = "transparent",
    # `column_labels.border.top` applies to BOTH `.gt_col_headings`
    # rows in gt's HTML (spanner row + column-labels row), so it
    # would draw a continuous line between them in addition to the
    # outer top rule. We instead disable it here and add the outer
    # top rule via an explicit `tab_style(..., cells_column_spanners)`
    # call below, which targets the spanner row alone.
    column_labels.border.top.width = gt::px(0),
    column_labels.border.lr.color = "transparent",
    # Header-body bottom rule: match the outer top rule (1px #333333)
    # so both horizontal rules read as a matched pair. Setting this
    # via tab_options writes the value into gt's `.gt_col_headings`
    # CSS rule (applies to BOTH header rows -- the spanner row is
    # zeroed out by `.spicy_gt_header_css()` so only
    # the column-labels row keeps the rule). This avoids relying on
    # cell-level CSS injection that may not win the border-collapse
    # tiebreaker against the body cells' default transparent
    # `border-top`.
    column_labels.border.bottom.width = gt::px(1),
    column_labels.border.bottom.color = "#333333",
    # APA title: match the body's font size so caption / title /
    # note / body all read in the same typographic register
    # (the gt default `gt_title { font-size: 125% }` makes the
    # caption visibly larger than the body).
    heading.title.font.size = "100%",
    heading.title.font.weight = "normal"
  )
  # Outer top rule above the top-most header row only. In
  # multi-model mode, gt builds TWO spanner levels (model_span_*
  # over the per-model col-ranges, col_span_* over each numeric
  # column). `cells_column_spanners(spanners = everything())`
  # would draw `rule_top` on BOTH levels -- the top edge of the
  # model row (correct outer rule) AND the top edge of the per-col
  # row (extra line above "Variable"). Restrict to the outermost
  # level via explicit spanner IDs.
  if (has_model_spanner) {
    model_span_ids <- paste0("model_span_", seq_along(spanners))
    # Top rule above the Model row.
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_spanners(spanners = model_span_ids)
    )
    # NOTE: we DON'T apply `rule` (bottom border) here via
    # `cells_column_spanners`: gt expands the styling to ALL `<th>`
    # cells in the same spanner row -- including the empty col 1
    # above "Variable" -- producing an unwanted hairline. Instead
    # the line under each Model spanner is drawn by a CSS rule of
    # `.spicy_gt_header_css()` that targets only `th[id^="model_span_"]`.
  } else if (has_outcome_spanner) {
    # Single model with its Outcome level: that level is the outermost.
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_spanners(spanners = outcome_span_ids)
    )
  } else {
    # Single-model: the col_span_*'s ARE the outermost level.
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_spanners(spanners = gt::everything())
    )
  }
  # Mid-rule under the per-col + CI spanner row: APA convention is to
  # draw this rule ONLY beneath the CI bracket (separates "95% CI"
  # from its "LL" / "UL" sub-labels), not beneath the 1-wide B / SE /
  # p / Variable spanners. We apply `rule_top` only to the LL / UL
  # column-labels cells (= bottom side of the spanner row above
  # them).
  if (length(ci_cols_set) > 0L) {
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_labels(
        columns = gt_names[ci_cols_set]
      )
    )
  }
  # Header-body bottom rule: apply at the cell level on ALL
  # column-labels cells (an *inline* style, the highest-specificity
  # CSS tier) so it deterministically wins the border-collapse
  # tiebreaker against the body cells' default
  # `.gt_row { border-top: 1px solid transparent }`. Belt + braces
  # with the `column_labels.border.bottom.*` `tab_options` set
  # above.
  tbl <- gt::tab_style(
    tbl,
    style = rule,
    locations = gt::cells_column_labels(columns = gt::everything())
  )
  if (n_rows > 0L) {
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_body(rows = n_rows)
    )
  }
  # A light rule above every block the console rules off: the
  # coefficients / fit-stats divide (`group_sep_rows`) and the opening of
  # a subordinate block -- `Thresholds:`, `Random effects:`, ... --
  # (`section_sep_rows`), as the other engines draw them.
  rule_rows <- sort(unique(c(
    as.integer(group_sep %||% integer(0)),
    as.integer(section_sep %||% integer(0))
  )))
  rule_rows <- rule_rows[rule_rows >= 2L & rule_rows <= n_rows]
  if (length(rule_rows)) {
    tbl <- gt::tab_style(
      tbl,
      style = rule_light,
      locations = gt::cells_body(rows = rule_rows - 1L)
    )
  }

  # Column-label alignment + per-column body alignment. The
  # "Variable" header is LEFT-aligned to match its left-aligned
  # body (modern data-viz convention: header alignment follows
  # body alignment for left-text columns); numeric column labels
  # stay centered above their decimal-aligned columns.
  tbl <- gt::tab_style(
    tbl,
    style = gt::cell_text(align = "left", weight = "normal"),
    locations = gt::cells_column_labels(columns = gt_names[1L])
  )
  if (n_cols >= 2L) {
    tbl <- gt::tab_style(
      tbl,
      style = gt::cell_text(align = "center", weight = "normal"),
      locations = gt::cells_column_labels(columns = gt_names[-1L])
    )
  }
  # Center all spanner-row labels (B / SE / 95% CI / p / Model X),
  # then override the Variable spanner (col 1) to be flush-left so
  # the "Variable" caption aligns with the left-aligned body of
  # the same column.
  tbl <- gt::tab_style(
    tbl,
    style = gt::cell_text(align = "center", weight = "normal"),
    locations = gt::cells_column_spanners(spanners = gt::everything())
  )
  tbl <- gt::tab_style(
    tbl,
    style = gt::cell_text(align = "left", weight = "normal"),
    locations = gt::cells_column_spanners(
      spanners = c(col1_span_id, "outcome_span_stub"[has_outcome_spanner])
    )
  )
  # Belt-and-braces CI bracket: in addition to the inline
  # `border-top: 1px #333333` applied to the LL / UL column-labels
  # cells via `rule_top` above, also stamp an inline
  # `border-bottom: 1px #333333` on the CI spanner cell itself.
  # Some renderers don't always honor the LL/UL top vs the empty
  # spanner-cell bottom tie in border-collapse priority -- having
  # both sides of the shared edge marked guarantees the line.
  if (has_ci_spanner) {
    for (cs in ci_spanners) {
      tbl <- gt::tab_style(
        tbl,
        style = rule,
        locations = gt::cells_column_spanners(
          spanners = paste0("ci_span_", paste(cs$cols, collapse = "_"))
        )
      )
    }
  }
  tbl <- gt::cols_align(tbl, align = "left", columns = gt_names[1L])
  if (n_cols >= 2L) {
    # Numeric body columns are already character-padded (via
    # `.format_structured_to_string_body()` + `.pad_for_decimal_align()`
    # above) so every cell in a column has the same character width on
    # each side of the decimal mark. Center-aligning them lines up the
    # decimal points exactly -- no per-cell `fmt_number()` /
    # `cols_align_decimal()` needed (and avoids gt's alignment bug
    # with `fmt(fns = ...)` output that displayed APA p-values as
    # `. 213`).
    tbl <- gt::cols_align(tbl, align = "center", columns = gt_names[-1L])
  }
  tbl <- .stack_stub_align(tbl, rendered, "gt")
  # The header rows of a stacked table: gt merges no body cells, so the
  # label of a span (an interval, a column group) opens its first cell,
  # with a rule under its columns as under the spanners of the header.
  for (hs in attr(rendered, "header_spans") %||% list()) {
    tbl <- gt::tab_style(
      tbl,
      style = gt::cell_text(align = "left"),
      locations = gt::cells_body(
        columns = gt_names[hs$cols[[1L]]],
        rows = hs$row
      )
    )
  }
  for (hr in attr(rendered, "header_rules") %||% list()) {
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_body(columns = gt_names[hr$cols], rows = hr$row)
    )
  }

  # The APA title layout lives in `.spicy_gt_apa_title()` (one recipe
  # for every family that draws a gt table).
  tbl <- .spicy_gt_apa_title(tbl, title)
  # The note goes on the gt object as its native source notes, so every
  # route to a rendered table prints it: `gt::gtsave()`,
  # `gt::as_raw_html()`, `as_latex()`, `as_word()`, `print()`,
  # `knit_print()`. In HTML, the rules `.spicy_gt()` set keep it out of
  # the width of the table. `attr(tbl, "spicy_note")` keeps it for the
  # knit to a non-HTML target of a table that lost its source notes
  # (`knit_print.spicy_gt()`).
  # Its numbers take the minus sign of the style in force, as the cells.
  note <- .apply_minus_sign(
    note,
    where = "note",
    decimal_mark = struct$format_spec$decimal_mark
  )
  if (!is.null(note) && nzchar(note)) {
    # The letters that mark significance in superscript in its legend.
    tbl <- .spicy_gt_add_source_notes_sup(tbl, note, .cell_letter_marks(struct))
    attr(tbl, "spicy_note") <- note
    # The lead-in the note was built with, for the display methods, which
    # run after this call (`.note_lead_keys()`, R/i18n.R).
    attr(tbl, "spicy_note_lead") <- .note_lead()
  }
  tbl <- .spicy_gt_minus_attr(
    tbl,
    decimal_mark = struct$format_spec$decimal_mark
  )
  class(tbl) <- c("spicy_gt", class(tbl))
  tbl
}

# The LaTeX a gt table knits into a PDF, brought in line with its HTML
# design (`.spicy_gt_header_css()`). Three edits of the string gt
# writes, none of which gt's API (1.4.0) offers:
#
# * The rule under a one-column spanner. spicy lifts the label of every
#   column without a spanner of its own (Variable, B, SE, p) into a
#   one-column spanner, so that it sits in the top header row, and gt
#   draws `\cmidrule(lr){k-k}` under every spanner; the HTML display
#   hides those rules. They are dropped from the lowest spanner row, the
#   one those labels sit in. The rules under a real spanner -- "95% CI"
#   over LL and UL, a group over its n and %, and any model spanner in
#   the row above -- stay. With `outcome_level`, the rules under the
#   Outcome spanners of a regression table (the row of rules above that
#   lowest one) go too.
# * The title. gt writes it as `\caption*{}`, which the caption package
#   gt loads centers; APA sets a title flush left, as the HTML does. A
#   `\captionsetup` local to the table sets it flush left.
# * The width. gt sets the table in a `tabular*` of the line width, its
#   columns spread by `\extracolsep{\fill}`, so a table whose columns
#   need more than the line ran off the page (12 to 103pt). The table is
#   measured at its natural width first: wider than the line, it is set
#   at that width and scaled down to the line (graphicx's `\resizebox`,
#   the device of the tinytable output); otherwise it is set exactly as
#   gt wrote it. The body is written once per branch, and TeX skips the
#   branch it does not take.
#
# * The row of column labels. The labels of a table whose columns all
#   sit under a spanner of their own live in the spanners, and gt still
#   writes its row of column labels, every cell empty: a blank line of
#   about 14pt above `\midrule`. That row goes when every cell of it is
#   empty; the LL and UL of a CI keep it.
# * The left edge of the first column. Its preamble opens with `@{...}`,
#   which drops the `\tabcolsep` before the column, but gt writes a
#   header label of that column (a spanner) as `\multicolumn{1}{l}`,
#   whose own preamble keeps it: the label sat 6pt right of the labels
#   under it. The header cell takes `@{}l`.
#
# A string gt wrote differently (longtable, a set `table.width`) keeps
# the parts that do not match.
.spicy_gt_latex_layout <- function(s, outcome_level = FALSE) {
  lines <- strsplit(s, "\n", fixed = TRUE)[[1L]]
  rule_one <- "\\\\cmidrule\\(lr\\)\\{([0-9]+)-([0-9]+)\\}"
  mid <- grep("^\\\\midrule", lines)[1L]
  if (!is.na(mid) && mid > 1L && .spicy_latex_row_empty(lines[[mid - 1L]])) {
    lines <- lines[-(mid - 1L)]
    mid <- mid - 1L
  }
  flush <- any(grepl("^\\\\begin\\{(tabular\\*?|longtable)\\}.*\\{@\\{", lines))
  if (flush && !is.na(mid) && mid > 1L) {
    head <- seq_len(mid - 1L)
    lines[head] <- sub(
      "^\\\\multicolumn\\{1\\}\\{l\\}",
      "\\\\multicolumn{1}{@{}l}",
      lines[head]
    )
  }
  if (!is.na(mid) && mid > 1L) {
    rows <- grep(
      paste0("^\\s*(", rule_one, "\\s*)+$"),
      lines[seq_len(mid - 1L)]
    )
    if (length(rows) > 0L) {
      k <- rows[[length(rows)]]
      rules <- regmatches(lines[k], gregexpr(rule_one, lines[k]))[[1L]]
      single <- sub(rule_one, "\\1", rules) == sub(rule_one, "\\2", rules)
      # The Outcome level, just above: the model rules already group
      # those columns, and the HTML draws none under it.
      drop <- if (outcome_level && length(rows) > 1L) {
        rows[[length(rows) - 1L]]
      }
      if (all(single)) {
        drop <- c(drop, k)
      } else {
        lines[k] <- paste(rules[!single], collapse = " ")
      }
      if (length(drop)) {
        lines <- lines[-drop]
      }
    }
  }
  if (any(grepl("\\caption*{", lines, fixed = TRUE))) {
    at <- grep("^\\\\begin\\{table\\}", lines)[1L]
    if (!is.na(at)) {
      lines <- append(
        lines,
        "\\captionsetup{justification=raggedright,singlelinecheck=false}",
        after = at
      )
    }
  }
  # The note, in the minipage gt sets under the table: flush left and
  # without hyphenation, as in the tinytable output (`.SPICY_LATEX_RAGGED`).
  # Justified, it stretched its spaces across the width of the table.
  for (at in rev(grep(
    "^\\\\begin\\{minipage\\}\\{\\\\linewidth\\}\\s*$",
    lines
  ))) {
    lines <- append(lines, .SPICY_LATEX_RAGGED, after = at)
  }
  open <- "^\\\\begin\\{tabular\\*\\}\\{\\\\linewidth\\}\\{@\\{\\\\extracolsep\\{\\\\fill\\}\\}(.*)\\}\\s*$"
  b <- grep(open, lines)
  e <- grep("^\\\\end\\{tabular\\*\\}", lines)
  if (length(b) == 1L && length(e) == 1L && e > b + 1L) {
    spec <- sub(open, "\\1", lines[b])
    body <- lines[(b + 1L):(e - 1L)]
    # The line end after the scaled box is the space gt leaves after its
    # `tabular*`: the break before the note's minipage.
    fit <- c(
      sprintf("\\setbox0\\hbox{\\begin{tabular}{@{}%s}", spec),
      body,
      "\\end{tabular}}%",
      "\\ifdim\\wd0>\\linewidth\\noindent\\resizebox{\\linewidth}{!}{\\box0}",
      "\\else",
      lines[b:e],
      "\\fi"
    )
    lines <- c(
      lines[seq_len(b - 1L)],
      fit,
      if (e < length(lines)) lines[(e + 1L):length(lines)]
    )
  }
  paste(lines, collapse = "\n")
}

# The header of a gt table knitted to Typst. Quarto writes the table from
# the HTML gt writes, and a row of empty column labels becomes a row of
# empty cells, 12pt of insets high (Quarto writes no padding into Typst):
# a blank line above the rule under the header. spicy lifts the label of
# every column without a spanner of its own into a one-column spanner
# (`output_gt()`); when every column has one and no column label is left
# under them, the labels go back to the column labels, which carry the
# rule, and a label at the top of the header takes the top rule its
# spanner carried. `.spicy_gt_latex_layout()` drops the same row in LaTeX.
#
# It reads gt's internal tables `_boxhead` and `_spanners`, as gt 1.4.0
# writes them. The edit is cosmetic: a table of another shape, or a call
# of gt that fails or warns, gives the table back as it came, blank row
# included.
.spicy_gt_typst_labels <- function(x) {
  out <- tryCatch(
    .spicy_gt_typst_relabel(x),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (inherits(out, "gt_tbl")) out else x
}

# The rule under each model spanner of a gt table knitted to Typst. gt
# draws it on a `<span class="gt_column_spanner">` inside the cell, and
# spicy insets it in HTML (`.spicy_gt_header_css()`); Quarto writes the
# Typst table from the inline styles of the cells, not from that class,
# and the rule was lost. An inline bottom border of the model spanners,
# the 1px #333333 of the other rules, becomes a stroke of the cell. It
# runs the width of the group: the rules of adjacent models meet, as in
# the flextable output. A call of gt that fails or warns gives the table
# back as it came.
.spicy_gt_typst_spanner_rules <- function(x) {
  ids <- grep("^model_span_", x[["_spanners"]]$spanner_id, value = TRUE)
  if (length(ids) == 0L) {
    return(x)
  }
  out <- tryCatch(
    gt::tab_style(
      x,
      style = gt::cell_borders(
        sides = "bottom",
        color = "#333333",
        weight = gt::px(1)
      ),
      locations = gt::cells_column_spanners(spanners = ids)
    ),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (inherits(out, "gt_tbl")) out else x
}

# The widths of the columns of a gt table knitted to Typst. gt writes the
# label of a spanner in a `<div>`, and pandoc's HTML reader gives every
# column of a table with a block in a cell the same share of the line:
# a regression table of seven columns had seven of 14.29%, and
# "(Intercept)" was hyphenated while the numbers had room. Left to
# Typst (`auto`), the columns are sized on their content, but the note
# and the title, which span the table, widen its last column. Each
# column gets a share of the line in proportion to its widest text
# (cells, column label, or the label of a spanner over it alone, where
# spicy lifts "Variable"), as tinytable's natural widths are; the shares
# still sum to the line. A column of text counts the insets of its cells
# (two characters), inside which it wraps; a column of figures is
# centered and does not wrap (the spaces of a cell with a label,
# "g = 0.02", do not break: `.cell_marks_qmd_typst()`), and may spread
# into its insets. A
# table wider than the line, a descriptive table with an effect size,
# then shares its lack among the figures, which keep their place, and
# not among the labels, which were hyphenated ("Fe-male"). A call of gt
# that fails or warns gives the table back as it came.
.spicy_gt_typst_widths <- function(x) {
  out <- tryCatch(
    {
      bh <- x[["_boxhead"]]
      vars <- bh$var[bh$type %in% c("default", "stub")]
      sp <- x[["_spanners"]]
      text <- function(v) {
        lab <- as.character(bh$column_label[[match(v, bh$var)]])
        own <- vapply(sp$vars, identical, NA, v)
        c(as.character(x[["_data"]][[v]]), lab, unlist(sp$spanner_label[own]))
      }
      widest <- function(v) {
        max(1, nchar(.cell_marks_flat(text(v)), "width"), na.rm = TRUE)
      }
      text_col <- bh$column_align[match(vars, bh$var)] %in% "left"
      w <- vapply(vars, widest, 1) + 2 * text_col
      share <- sprintf("%.2f%%", 100 * w / sum(w))
      gt::cols_width(
        x,
        .list = lapply(seq_along(vars), function(j) {
          rlang::new_formula(rlang::sym(vars[[j]]), share[[j]])
        })
      )
    },
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (inherits(out, "gt_tbl")) out else x
}

.spicy_gt_typst_relabel <- function(x) {
  bh <- x[["_boxhead"]]
  sp <- x[["_spanners"]]
  if (
    !is.data.frame(bh) ||
      !all(c("var", "type", "column_label") %in% names(bh)) ||
      !is.data.frame(sp) ||
      !all(
        c("spanner_id", "spanner_label", "spanner_level", "vars") %in%
          names(sp)
      )
  ) {
    return(x)
  }
  vars <- bh$var[bh$type %in% c("default", "stub")]
  labels <- vapply(
    bh$column_label[match(vars, bh$var)],
    function(l) paste(as.character(l), collapse = ""),
    character(1)
  )
  low <- sp[sp$spanner_level == 1L, , drop = FALSE]
  if (
    any(nzchar(trimws(labels))) ||
      nrow(low) == 0L ||
      any(lengths(low$vars) != 1L) ||
      !setequal(unlist(low$vars), vars)
  ) {
    return(x)
  }
  x <- gt::cols_label(
    x,
    .list = stats::setNames(low$spanner_label, unlist(low$vars))
  )
  x <- gt::rm_spanners(x, spanners = low$spanner_id)
  top <- setdiff(vars, unlist(x[["_spanners"]]$vars))
  if (length(top)) {
    x <- gt::tab_style(
      x,
      style = gt::cell_borders(
        sides = "top",
        color = "#333333",
        weight = gt::px(1)
      ),
      locations = gt::cells_column_labels(columns = tidyselect::all_of(top))
    )
  }
  x
}

# A row of a LaTeX table with nothing in any cell: once the wrappers gt
# puts around a header label (`\multicolumn{1}{c}{...}`, `\mdseries`) and
# the braces are gone, only the cell separators and the line end remain.
.spicy_latex_row_empty <- function(line) {
  if (!grepl("\\\\\\s*$", line)) {
    return(FALSE)
  }
  rest <- gsub("\\\\multicolumn\\{[0-9]+\\}\\{[^}]*\\}", "", line)
  rest <- gsub("\\\\mdseries|[{}&]|\\\\\\\\\\s*$", "", rest)
  !nzchar(trimws(rest))
}

# The minus sign in the body of the LaTeX gt writes, its rows between
# `\midrule` and `\bottomrule`, in the cells after the label columns, as
# in the tinytable output (`.spicy_tt_minus()`); `minus` is the
# `spicy_minus_sign` attribute of the table (`.spicy_gt_minus_attr()`).
# gt writes the hyphen of a cell as it is, and an escaped `\&` of a label
# is not a cell boundary. Before `.spicy_latex_unicode()`, which sets the
# sign in math mode. A table built with `"ascii"`, or with no attribute,
# is left as gt wrote it.
.spicy_gt_latex_minus <- function(s, minus) {
  if (!identical(minus$sign, "typographic")) {
    return(s)
  }
  lines <- strsplit(s, "\n", fixed = TRUE)[[1L]]
  from <- grep("^\\\\midrule", lines)[1L]
  to <- grep("^\\\\bottomrule", lines)
  to <- to[!is.na(from) & to > from][1L]
  if (is.na(to)) {
    return(s)
  }
  for (i in seq_len(to - from - 1L) + from) {
    amp <- gregexpr("(?<!\\\\)&", lines[i], perl = TRUE)[[1L]]
    if (length(amp) < minus$stub || amp[[1L]] < 0L) {
      next
    }
    at <- amp[[minus$stub]]
    lines[i] <- paste0(
      substring(lines[i], 1L, at),
      .spicy_gt_phantom_minus(.spicy_minus_sign(
        substring(lines[i], at + 1L),
        "latex",
        minus$decimal_mark
      ))
    )
  }
  paste(lines, collapse = "\n")
}


# The hyphens of the phantoms gt writes in LaTeX (`\phantom{}`, from the
# cells of `.spicy_gt_cell_marks()`) as minus signs: a phantom holds the
# characters of the other cells, whose hyphens took the sign.
.spicy_gt_phantom_minus <- function(x) {
  m <- gregexpr("\\\\phantom\\{[^{}]*\\}", x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(p) {
    gsub("-", intToUtf8(0x2212), p, fixed = TRUE)
  })
  x
}

#' @exportS3Method knitr::knit_print spicy_gt
knit_print.spicy_gt <- function(x, ...) {
  note <- attr(x, "spicy_note")
  lead <- attr(x, "spicy_note_lead") %||% .note_lead()
  minus <- attr(x, "spicy_minus_sign")
  class(x) <- setdiff(class(x), "spicy_gt")
  # Non-HTML knit targets (Quarto / R Markdown -> docx, pptx, pdf):
  # pandoc DROPS raw HTML, so the as_raw_html path below rendered an
  # empty document (dev/quarto_word_rendering_spec.md). Both families
  # now carry the note as a native source note -- regression via
  # `output_gt()`, the descriptive ones via `.spicy_gt_attach_note()` --
  # so the guard below finds one and nothing is added twice. It stays
  # as the safety net for a gt object that reached here without one.
  # Outside a knit (pandoc target NULL) keep the historical HTML path.
  pandoc_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  if (!is.null(pandoc_to) && !isTRUE(knitr::is_html_output())) {
    has_source_note <- length(x[["_source_notes"]]) > 0L
    if (!is.null(note) && nzchar(note) && !has_source_note) {
      x <- .spicy_gt_add_source_notes(x, note, lead)
    }
    # gt writes HTML for a target it has no writer for (Typst): Quarto
    # reads that HTML to write the table, and dropped a table that opts
    # out of its processing (`.spicy_gt()`).
    x <- gt::tab_options(x, quarto.disable_processing = FALSE)
    if (identical(pandoc_to, "typst")) {
      x <- .spicy_gt_typst_spanner_rules(.spicy_gt_typst_labels(x))
      x <- .spicy_gt_typst_widths(x)
    }
    latex <- isTRUE(knitr::is_latex_output())
    if (latex) {
      # The title at the size of the table, as in HTML: gt's LaTeX writer
      # reads a relative size against 16pt, not against the 12pt it sets
      # the table in, and so set the title of a table at 16 or 20pt.
      # "default" is gt's own value for "the size of the table". Its
      # alignment is set by `.spicy_gt_latex_layout()` below.
      x <- gt::tab_options(x, heading.title.font.size = "default")
    }
    out <- knitr::knit_print(x, ...)
    # LaTeX: gt writes the characters spicy puts in a table as they are.
    # pdflatex refused the figure space of the decimal alignment, and the
    # default font of xelatex and lualatex has no lowercase Greek: they
    # are mapped as in the tinytable output. The knit metadata (gt's
    # LaTeX packages) is kept.
    if (latex) {
      out[] <- .spicy_gt_latex_minus(out, minus)
      out[] <- .spicy_latex_unicode(out)
      # The note goes through markdown, where `.spicy_gt_note_md()`
      # escapes the apostrophe so it prints as typed; gt's LaTeX writer
      # then sets an escaped apostrophe as the straight
      # `\textquotesingle{}`. A bare `'` is LaTeX's typographic
      # apostrophe, the one the tinytable and flextable outputs print.
      out[] <- gsub("\\textquotesingle{}", "'", out, fixed = TRUE)
      out[] <- .spicy_gt_latex_layout(
        out,
        outcome_level = "outcome_span_stub" %in%
          x[["_spanners"]][["spanner_id"]]
      )
      # The scaling box is graphicx's, which gt does not load itself: it
      # joins gt's packages in the document's preamble.
      if (
        grepl("\\resizebox", out, fixed = TRUE) &&
          requireNamespace("rmarkdown", quietly = TRUE)
      ) {
        attr(out, "knit_meta") <- c(
          attr(out, "knit_meta"),
          list(rmarkdown::latex_dependency("graphicx"))
        )
      }
    }
    return(out)
  }
  h_str <- as.character(gt::as_raw_html(x, inline_css = FALSE))
  # A raw HTML block: pandoc read bare HTML as markdown, and in an R
  # Markdown `html_document` it turned the style sheet of the table into
  # paragraphs of text (its rules, the note's among them, were lost).
  knitr::raw_html(h_str)
}

# ---- flextable -----------------------------------------------------------

output_flextable <- function(rendered) {
  .spicy_require("flextable", "Output `\"flextable\"`")
  # ---- Read structured (typed) body, derive display strings ------------
  # Flextable's native formatters (colformat_double, set_formatter)
  # don't compose cleanly with per-cell precision + APA p-style +
  # below-threshold overrides + reference-row en-dash. We pre-format
  # the structured body to a CHAR body via .format_structured_to_string_body()
  # then apply figure-space decimal-alignment padding via
  # `.pad_for_decimal_align()` (flextable has no native decimal-align
  # primitive, so we emulate gt's `cols_align_decimal()` manually).
  struct <- .reg_engine_view(attr(rendered, "structured"))
  body <- .format_structured_to_string_body(struct)
  # The fit cells merged below are padded among themselves, per model.
  fit_specs <- .reg_fit_merge_specs(rendered, body, struct$spanners)
  body <- .stack_stub_keep(
    .pad_for_decimal_align(body, struct, skip = fit_specs, phantom = TRUE),
    body,
    rendered
  )
  # The minus sign of the style in force, in the cells after the label
  # column and in the numbers of the note (`.apply_minus_sign()`).
  body <- .apply_minus_sign(
    body,
    decimal_mark = struct$format_spec$decimal_mark
  )
  # The phantoms as figure spaces in the table, the cells with their marks
  # kept for the superscripts and the Word tab stops
  # (`.spicy_ft_cell_marks()`, R/cells_rich.R).
  marked <- body
  body[] <- lapply(body, .cell_marks_flat)
  attr(body, "spicy_cell_groups") <- NULL
  spanners <- struct$spanners
  ci_spanners <- struct$ci_pairs
  level_rows <- .struct_indent_rows(struct)
  # `group_sep` keeps the RAW attribute: its first element is where
  # the fit-stats block starts, which `.fit_stat_merge_ranges()` reads
  # below. `rule_rows` is every rule the console draws between blocks
  # -- the coefficients / fit-stats divide AND the rule that opens a
  # subordinate block (ordinal `Thresholds:`, mixed-model
  # `Random effects:`, carried by `section_sep_rows`).
  group_sep <- as.integer(attr(rendered, "group_sep_rows") %||% integer(0))
  rule_rows <- sort(unique(c(
    group_sep,
    as.integer(attr(rendered, "section_sep_rows") %||% integer(0))
  )))

  has_model_spanner <- !is.null(spanners) && length(spanners) > 0L
  has_ci_spanner <- length(ci_spanners) > 0L

  # Factor-level rows carry the console's two-space indent in the
  # Variable cell, and the engine indents them again below
  # (`padding.left = 20`). One indentation is the design; two is an
  # artifact of reading a display string as data -- and Word keeps
  # literal spaces, so the .docx showed both. The engine's own indent
  # is the one that survives every backend, so the cell text is
  # cleaned here (same rule as `output_tinytable()`).
  if (length(level_rows) > 0L) {
    body[[1L]][level_rows] <- sub("^[ \t]+", "", body[[1L]][level_rows])
  }

  orig_names <- names(body)
  n_cols <- ncol(body)
  # No font is set here: the table, its caption and its note take the
  # font and the size of `flextable::set_flextable_defaults()`, as the
  # descriptive tables do.
  ft <- flextable::flextable(body)
  ft <- .spicy_ft_cell_marks(ft, marked, struct$format_spec$decimal_mark)

  # ---- Header structure (matches gt / tinytable convention) -------------
  # The per-column label ("B", "SE", "p") sits in the column-labels row,
  # the lowest row of the header, as in a stacked table:
  #
  #   * WITH a CI pair -- a spanner row above carries the 2-wide
  #     "95% CI" label over its LL / UL pair, blank elsewhere. Rows, top
  #     to bottom: Model spanner (multi-model only) | CI spanner |
  #     Variable B SE LL UL p.
  #   * WITHOUT a CI pair -- Rows: Model spanner (multi-model only) |
  #     Variable B SE p.
  #
  # The rule arithmetic below reads `has_ci_spanner` for the rows that
  # exist -- same rule as `output_tinytable()`.
  ci_col_set <- if (has_ci_spanner) {
    unlist(lapply(ci_spanners, function(cs) cs$cols))
  } else {
    integer(0)
  }

  # Helper to strip the "Model X: " prefix from a structured col name.
  # nocov start -- legacy fallback: build_col_spec() always populates
  # `col_meta$display_label`, so the `strip_model_prefix(orig_names[j])`
  # else arm further below (and this helper's body) is never reached
  # through table_regression(). Kept for bodies predating display_label.
  strip_model_prefix <- function(name) {
    if (!has_model_spanner) {
      return(name)
    }
    for (lbl in names(spanners)) {
      prefix <- paste0(lbl, ": ")
      if (startsWith(name, prefix)) {
        return(substring(name, nchar(prefix) + 1L))
      }
    }
    name
  }
  # nocov end

  # Bare per-column label ("B", "SE", "p"): `col_meta$display_label`
  # (no Model prefix, no dedup `.N` suffix) when available, with the
  # legacy `strip_model_prefix()` path as a fallback so structured
  # bodies that pre-date `display_label` still render.
  # An empty label stays empty: a column a stacked table leaves
  # unlabeled at the top.
  col_label <- function(j) {
    lbl <- struct$col_meta[[orig_names[j]]]$display_label
    if (!is.null(lbl)) {
      lbl
    } else {
      strip_model_prefix(orig_names[j]) # nocov -- display_label always set
    }
  }

  # Column-labels row (bottom-most header row): the labels of the
  # columns, and the bare "LL" / "UL" under a CI pair. A label of one line
  # sits on the line of "LL" / "UL", at the bottom of the header, as in a
  # stacked table; the spanner row built below carries only the CI label.
  display_labels <- as.list(orig_names)
  names(display_labels) <- orig_names
  display_labels[[orig_names[1L]]] <- .reg_stub_header(struct)
  for (j in seq_len(n_cols)) {
    if (j == 1L) {
      next
    }
    if (!(j %in% ci_col_set)) {
      display_labels[[orig_names[j]]] <- col_label(j)
    } else {
      for (cs in ci_spanners) {
        if (identical(cs$cols[1L], j)) {
          display_labels[[orig_names[j]]] <- spicy_str("header_ci_ll")
          break
        }
        if (identical(cs$cols[2L], j)) {
          display_labels[[orig_names[j]]] <- spicy_str("header_ci_ul")
          break
        }
      }
    }
  }
  ft <- do.call(flextable::set_header_labels, c(list(x = ft), display_labels))

  # Helper: compress contiguous cells into spanning ones (per-col
  # labels -> add_header_row(values, colwidths)). A run continues only
  # while BOTH the label and the run KEY are unchanged; the key names
  # the block a column belongs to (its model, its CI pair). Without
  # it, two neighboring models that display the same label merged
  # into ONE header cell straddling the model spanner above -- "B" and
  # "B" became a single 2-wide "B", and two distinct CI pairs a single
  # 4-wide "95% CI". The console and the other engines print one label
  # per model.
  build_run_spec <- function(label_at_col, key_at_col) {
    n <- length(label_at_col)
    values <- character(0)
    widths <- integer(0)
    i <- 1L
    while (i <= n) {
      lbl <- label_at_col[i]
      key <- key_at_col[i]
      j <- i
      while (
        j < n && label_at_col[j + 1L] == lbl && key_at_col[j + 1L] == key
      ) {
        j <- j + 1L
      }
      values <- c(values, lbl)
      widths <- c(widths, j - i + 1L)
      i <- j + 1L
    }
    list(values = values, colwidths = widths)
  }

  if (has_ci_spanner) {
    # CI spanner row: the CI label ("95% CI") on each LL/UL pair, blank
    # over the other columns, whose labels sit in the row below. Only a
    # CI pair may span: every other column keys on its own index.
    sub_label_at_col <- character(n_cols)
    sub_key_at_col <- paste0("col", seq_len(n_cols))
    for (j in seq_len(n_cols)) {
      if (j %in% ci_col_set) {
        for (k in seq_along(ci_spanners)) {
          if (j %in% ci_spanners[[k]]$cols) {
            sub_label_at_col[j] <- ci_spanners[[k]]$label
            sub_key_at_col[j] <- paste0("ci", k)
            break
          }
        }
      }
    }
    rs <- build_run_spec(sub_label_at_col, sub_key_at_col)
    ft <- flextable::add_header_row(
      ft,
      top = TRUE,
      values = rs$values,
      colwidths = rs$colwidths
    )
  }

  if (has_model_spanner) {
    model_labels_at_col <- rep("", n_cols)
    model_key_at_col <- rep("gap", n_cols)
    for (k in seq_along(spanners)) {
      model_labels_at_col[spanners[[k]]] <- names(spanners)[k]
      model_key_at_col[spanners[[k]]] <- paste0("model", k)
    }
    rs <- build_run_spec(model_labels_at_col, model_key_at_col)
    ft <- flextable::add_header_row(
      ft,
      top = TRUE,
      values = rs$values,
      colwidths = rs$colwidths
    )
  }

  # APA borders. The header has up to 3 rows -- model spanner row (1,
  # multi-model only), per-col + CI spanner row (CI tables only),
  # column-labels row -- and the last one is always the column-labels
  # row, the target of `hline_bottom(part = "header")`.
  bd <- spicy_fp_border(color = "black", width = 1)
  bd_light <- spicy_fp_border(color = "#cccccc", width = 0.5)
  ft <- flextable::hline_top(ft, part = "header", border = bd)
  bd_none <- spicy_fp_border(color = "white", width = 0)
  if (has_model_spanner) {
    # First clear flextable's default 1.5pt gray bottom across the
    # WHOLE model spanner row (col 1 -- the empty cell above
    # "Variable" -- otherwise inherits that gray hairline and shows
    # an extra line right above the "Variable" label). Then draw
    # the black 1pt mid-rule under each model spanner col-range.
    ft <- flextable::hline(
      ft,
      i = 1L,
      j = seq_len(n_cols),
      part = "header",
      border = bd_none
    )
    for (k in seq_along(spanners)) {
      ft <- flextable::hline(
        ft,
        i = 1L,
        j = spanners[[k]],
        part = "header",
        border = bd
      )
    }
  }
  # Bottom border of the per-col + CI spanner row (that row exists
  # only when a CI pair does). First clear flextable's default gray
  # 1.5pt border across the whole row, THEN draw the black 1pt rule
  # only under CI spanner pair(s). Without the clearing pass, the
  # default gray bleeds across the row and overshoots the CI bracket
  # visually.
  if (has_ci_spanner) {
    sub_row_idx <- if (has_model_spanner) 2L else 1L
    ft <- flextable::hline(
      ft,
      i = sub_row_idx,
      j = seq_len(n_cols),
      part = "header",
      border = bd_none
    )
    for (cs in ci_spanners) {
      ft <- flextable::hline(
        ft,
        i = sub_row_idx,
        j = cs$cols,
        part = "header",
        border = bd
      )
    }
  }
  ft <- flextable::hline_bottom(ft, part = "header", border = bd)
  # Every rule the console draws between blocks, not only the first.
  for (sep in rule_rows) {
    if (sep >= 2L && sep <= nrow(body)) {
      ft <- flextable::hline(
        ft,
        i = sep - 1L,
        part = "body",
        border = bd_light
      )
    }
  }
  # The header rows of a stacked table: a rule under each column group
  # and interval label, as under those of the header.
  for (hr in attr(rendered, "header_rules") %||% list()) {
    ft <- flextable::hline(
      ft,
      i = hr$row,
      j = hr$cols,
      part = "body",
      border = bd
    )
  }
  if (nrow(body) > 0L) {
    ft <- flextable::hline_bottom(ft, part = "body", border = bd)
  }

  # Alignment + font (single font across the table).
  #
  # flextable has no native decimal-alignment primitive and the default
  # body font (Arial, Calibri) has PROPORTIONAL digits in Word / DOCX -- "1"
  # is narrower than "0", so right-aligning a numeric column does NOT
  # decimal-align across rows. Two paths:
  #   (a) Monospace font (Consolas) on numeric body cells: gives true
  #       decimal alignment via uniform character width, but mixes
  #       TWO fonts in the table (the text font for Variable + header, Consolas
  #       for numeric body) -- visually distracting.
  #   (b) CENTER numeric cells in the default font: keeps a single
  #       font everywhere, sacrifices strict decimal alignment. For
  #       columns with uniform precision (the common case after CI is
  #       split into LL/UL columns of consistent decimals), centering
  #       still LOOKS decimal-aligned because every cell has the same
  #       character width.
  # We pick (b): single font wins on readability + APA convention. Users
  # who need true decimal alignment in DOCX should export via Excel
  # (native numerics + numfmt) or PDF (via tinytable / siunitx).
  ft <- flextable::align(ft, part = "header", align = "center")
  ft <- flextable::align(ft, j = 1L, part = "header", align = "left")
  ft <- flextable::align(ft, j = 1L, part = "body", align = "left")
  if (n_cols >= 2L) {
    numeric_j <- 2:n_cols
    ft <- flextable::align(ft, j = numeric_j, part = "body", align = "center")
  }
  ft <- .stack_stub_align(ft, rendered, "flextable")
  # Factor-level row indentation.
  if (length(level_rows) > 0L) {
    ft <- flextable::padding(
      ft,
      i = level_rows,
      j = 1L,
      part = "body",
      padding.left = .SPICY_FT_LEVEL_PAD
    )
  }

  # fit_stats_layout = "merged": merge each model's numeric sub-
  # columns into one wide centered cell per fit-stat row (Stata
  # esttab / Econometrica convention). A stacked table carries its own
  # ranges (`fit_merge_specs`): the fit rows of its "merged" panels only.
  # `fit_specs` was computed above, before the padding.
  for (sp in fit_specs) {
    ft <- flextable::merge_at(ft, i = sp$row, j = sp$cols, part = "body")
    ft <- flextable::align(
      ft,
      i = sp$row,
      j = sp$cols,
      part = "body",
      align = "center"
    )
  }
  # The header rows of a stacked table: the label of a span (an interval,
  # a column group) merged over its columns.
  for (hs in attr(rendered, "header_spans") %||% list()) {
    ft <- flextable::merge_at(ft, i = hs$row, j = hs$cols, part = "body")
    ft <- flextable::align(
      ft,
      i = hs$row,
      j = hs$cols,
      part = "body",
      align = "center"
    )
  }
  # The Outcome row: each label merged over the columns of its model,
  # centered, as the console prints it.
  for (sp in .reg_outcome_spans(rendered)) {
    ft <- flextable::merge_at(ft, i = sp$row, j = sp$cols, part = "body")
    ft <- flextable::align(
      ft,
      i = sp$row,
      j = sp$cols,
      part = "body",
      align = "center"
    )
  }

  # Content-driven widths. `autofit()` sizes the columns to their
  # content and `layout = "fixed"` writes them in the column grid of
  # the .docx, as the descriptive families do. Under `layout =
  # "autofit"` flextable writes no grid, and LibreOffice then rebuilds
  # the columns from the first row: a spanner such as "95% CI" lands
  # on its first column only (dev/todo_from_ncs_2026-11-02.md, point 3).
  ft <- flextable::autofit(ft)
  ft <- flextable::set_table_properties(ft, layout = "fixed")
  ft <- .spicy_ft_html_frame(ft)

  title <- attr(rendered, "title")
  # A raw note is printed as typed: flextable has no markup.
  note <- .note_plain(.apply_minus_sign(
    .reg_bounds_note(rendered),
    where = "note",
    decimal_mark = struct$format_spec$decimal_mark
  ))
  # APA Manual 7 Sections 7.10-7.11 (pp. 200-201): the caption is flush-left
  # (italic-styled by Word's "Table Caption" style at the OOXML level
  # when rendered into docx). Same helper as the descriptive
  # families, in the font of the flextable defaults.
  ft <- .spicy_ft_html_caption(ft, title)
  if (!is.null(note) && nzchar(note)) {
    # APA Manual 7 Section 7.14: the general note is a SINGLE paragraph
    # ("*Note.* ...") that wraps naturally within the table width, its
    # leading "Note." chunk italicized and the remainder in regular
    # type; the legend of the stars, the next line of the note
    # (`.note_lines()`), is a footer line of its own. `as_i()` sets the
    # italic only: font and size are those of the footer, the flextable
    # defaults.
    note_lines <- .note_lines(note)
    note_split <- .note_prefix_split(note_lines[[1L]])
    if (!is.null(note_split)) {
      para <- flextable::as_paragraph(
        flextable::as_i(note_split$marker),
        note_split$rest
      )
    } else {
      para <- note_lines[[1L]]
    }
    ft <- flextable::add_footer_lines(ft, top = FALSE, values = para)
    # The letters that mark significance in superscript in the legend,
    # in the font of the footer (the flextable defaults).
    letters <- .cell_letter_marks(struct)
    for (line in note_lines[-1L]) {
      ft <- flextable::add_footer_lines(
        ft,
        top = FALSE,
        values = .spicy_ft_sup_paragraph(
          .cell_legend_sup(line, letters, "marks")
        )
      )
    }
  }
  # Word: header and note kept with the body, each block's heading with
  # its first row.
  ft <- .reg_ft_keep_headings(.spicy_ft_paginate(ft), rendered)

  # Tag with a sub-class + stash the raw note. The custom
  # `print.spicy_flextable` / `knit_print.spicy_flextable` methods
  # use this attr to post-process the rendered HTML: strip the
  # rendered `<tfoot>` and re-inject the note as a `<div>` outside
  # the table (as `output_gt` does, to keep the colspan footer from
  # widening the table). The Word / docx path
  # (`output_word`) ignores these methods and uses
  # `body_add_flextable()` on the underlying flextable, so the
  # in-table footer is preserved for docx fidelity.
  if (!is.null(note) && nzchar(note)) {
    attr(ft, "spicy_note") <- note
    # The lead-in the note was built with, for the display methods, which
    # run after this call (`.note_lead_keys()`, R/i18n.R).
    attr(ft, "spicy_note_lead") <- .note_lead()
    # The letters that mark significance, for the superscripts of the
    # legend the display methods write in HTML.
    attr(ft, "spicy_letters") <- .cell_letter_marks(struct)
  }
  class(ft) <- c("spicy_flextable", class(ft))
  ft
}

# Strip the rendered `<tfoot>...</tfoot>` from a flextable's HTML
# (single `<tfoot>` always present after `add_footer_lines`) and
# inject `note` (HTML-escaped, with the leading "Note." italicized)
# as a `<div>` immediately after `</table>`, wrapped in an
# inline-block so the note inherits the table's content width
# without contributing to it. `letters`, the markers of the table made
# of letters, are set in superscript in the legend, as in the cells.
.spicy_ft_html_postprocess <- function(
  html_str,
  note,
  lead = .note_lead(),
  letters = character(0)
) {
  if (is.null(note) || !nzchar(note)) {
    return(html_str)
  }
  # Escaped, with the lead-in in <em> (APA Manual 7 Section 7.14), and the
  # legend of the stars on a line of its own.
  note_html <- .cell_legend_sup(
    .spicy_note_html(.note_lines(note), lead),
    letters,
    "html"
  )
  # The note takes the font and the size of the cells, those of the
  # flextable defaults; without them the div falls back to the page's.
  defaults <- flextable::get_flextable_defaults()
  note_div <- paste0(
    "<div class=\"spicy-ft-note\" style=\"",
    "width: min-content; min-width: 100%; box-sizing: border-box; ",
    "padding: 0.5rem 0.5rem 0.2rem 0.5rem; ",
    sprintf(
      "font-family: '%s'; font-size: %spt; line-height: 1.25; ",
      gsub("['\"<>]", "", defaults$font.family),
      format(defaults$font.size)
    ),
    "text-align: left;\">",
    note_html,
    "</div>"
  )
  open_outer <- paste0(
    "<div class=\"spicy-ft-outer\" ",
    "style=\"text-align: center;\">"
  )
  open_inner <- paste0(
    "<div class=\"spicy-ft-wrap\" style=\"",
    "display: inline-block; max-width: 100%; ",
    "text-align: left; vertical-align: top;\">"
  )
  close_both <- "</div></div>"
  # flextable's HTML emits inline borders on individual `<td>` /
  # `<th>` cells (border-bottom on row N, border-top on row N+1) and
  # the browser's default `border-collapse: separate` renders them
  # as two stacked 1pt lines instead of merging them. APA / classic
  # publication style expects a single hairline. Inject
  # `border-collapse: collapse` scoped to our wrapper -- adjacent
  # same-style borders collapse into one, and zero-width "empty"
  # borders are subsumed by their neighbors. Scoped via
  # `.spicy-ft-outer table` so we don't leak across other tables on
  # the same page.
  # Booktabs-style trimmed rules under each Model spanner cell:
  # short the rule on each side so adjacent Model spanners don't
  # have their under-rules touching at the column boundary. The
  # rule is drawn via a `::after` pseudo-element. With
  # `border-collapse: collapse`, the rule between the Model row
  # and the per-col row is contributed by BOTH sides -- the Model
  # row cells' `border-bottom` AND the per-col row cells'
  # `border-top` (both set to `1pt solid black` by flextable's
  # default classes). Killing either alone leaves the other in
  # place, so we neutralize both via `!important`, then add the
  # trimmed pseudo-rule on the Model spanner cells only.
  # In a single-model table WITH a CI pair the per-col row is the
  # first thead row, so the CI-spanner cell (`colspan="2"`) takes the
  # same treatment: its bracket rule is redrawn trimmed by the
  # pseudo-element instead of running edge to edge.
  #
  # Every `tr:first-child` rule is qualified with `:not(:last-child)`:
  # a table whose header is a SINGLE row (no model spanner, no CI
  # pair) has its first thead row as the last one too, and its
  # bottom border is the APA rule under the column labels -- the one
  # line the table cannot do without. Unqualified, the selector
  # erased it.
  border_collapse_css <- paste0(
    "<style>",
    ".spicy-ft-outer table { border-collapse: collapse; }",
    ".spicy-ft-outer thead tr:first-child:not(:last-child) th { ",
    "border-bottom: 0 none !important; }",
    ".spicy-ft-outer thead tr:nth-child(2) th { ",
    "border-top: 0 none !important; }",
    ".spicy-ft-outer thead tr:first-child:not(:last-child) ",
    "th[colspan]:not([colspan=\"1\"]) { position: relative; }",
    ".spicy-ft-outer thead tr:first-child:not(:last-child) ",
    "th[colspan]:not([colspan=\"1\"])::after { ",
    "content: \"\"; position: absolute; left: 0.5em; right: 0.5em; ",
    "bottom: 0; border-bottom: 1pt solid black; }",
    "</style>"
  )
  html_str <- sub("<tfoot>.*?</tfoot>", "", html_str, perl = TRUE)
  html_str <- sub(
    "<table ",
    paste0(open_outer, open_inner, border_collapse_css, "<table "),
    html_str,
    fixed = TRUE
  )
  html_str <- sub(
    "</table>",
    paste0("</table>", note_div, close_both),
    html_str,
    fixed = TRUE
  )
  html_str
}

#' Print method for spicy-tagged flextables
#'
#' @description
#' Prints a `spicy_flextable` object, the [flextable::flextable()]
#' returned by `output = "flextable"`, tagged so the table note keeps
#' its styling in interactive HTML display. Every flextable verb works
#' on the tagged object directly; printing delegates to flextable's
#' own rendering ([as_flextable.spicy_flextable()] returns the
#' untagged object).
#'
#' @param x A `spicy_flextable` object.
#' @param ... Additional arguments (currently ignored).
#'
#' @return Invisibly returns `NULL` (HTML display path) or the result
#'   of flextable's own print method.
#'
#' @seealso [table_regression()], [as_flextable.spicy_flextable()]
#' @keywords internal
#' @exportS3Method print spicy_flextable
print.spicy_flextable <- function(x, ...) {
  note <- attr(x, "spicy_note")
  # The lead-in the note was built with; an object without it is read with
  # the default of the session.
  lead <- attr(x, "spicy_note_lead") %||% .note_lead()
  class(x) <- setdiff(class(x), "spicy_flextable")
  if (
    interactive() &&
      !isTRUE(getOption("knitr.in.progress")) &&
      requireNamespace("htmltools", quietly = TRUE)
  ) {
    h <- flextable::htmltools_value(x = x)
    h_str <- as.character(h)
    h_str <- .spicy_ft_html_postprocess(
      h_str,
      note,
      lead,
      attr(x, "spicy_letters") %||% character(0)
    )
    # Keep flextable's style sheet, which as.character() drops.
    page <- htmltools::attachDependencies(
      htmltools::HTML(h_str),
      htmltools::findDependencies(h)
    )
    print(htmltools::browsable(page))
    return(invisible(NULL))
  }
  NextMethod()
}

#' Convert a spicy flextable output to a plain flextable
#'
#' `table_regression()` and `table_continuous_lm()` return their
#' `output = "flextable"` tables with a lightweight `spicy_flextable`
#' class tag whose only job is HTML note styling. Every flextable
#' verb already works on the tagged object; this method returns the
#' clean underlying [flextable::flextable()] (the note is already
#' part of its footer) for workflows that want the untagged object
#' (e.g. custom knit hooks, `flextable::save_as_docx()` pipelines, or
#' composition with other flextable tooling), mirroring
#' `gtsummary::as_flex_table()`.
#'
#' Rendering in Quarto / R Markdown does NOT require this conversion:
#' the `knit_print` method auto-detects the output format and
#' delegates to flextable's native rendering for non-HTML targets
#' (Word, PowerPoint, PDF).
#'
#' @param x A `spicy_flextable` object.
#' @param ... Unused; for generic consistency.
#' @return A `flextable` object.
#' @usage \method{as_flextable}{spicy_flextable}(x, ...)
#' @exportS3Method flextable::as_flextable spicy_flextable
as_flextable.spicy_flextable <- function(x, ...) {
  class(x) <- setdiff(class(x), "spicy_flextable")
  x
}

#' @exportS3Method knitr::knit_print spicy_flextable
knit_print.spicy_flextable <- function(x, ...) {
  note <- attr(x, "spicy_note")
  lead <- attr(x, "spicy_note_lead") %||% .note_lead()
  class(x) <- setdiff(class(x), "spicy_flextable")
  # Non-HTML knit targets (Quarto / R Markdown -> docx, pptx, pdf):
  # pandoc DROPS raw HTML, so the htmltools path below rendered an
  # empty document -- reported from a real Quarto -> Word workflow
  # (dev/quarto_word_rendering_spec.md). The flextable already
  # carries the note natively in its footer (<tfoot> added at build
  # time); the HTML post-processing below merely RELOCATES that
  # footer outside the table for viewport-width cosmetics, which
  # only matters in HTML. Delegate to flextable's own format-aware
  # knit_print for every other KNOWN target -- outside a knit
  # (pandoc target NULL, e.g. direct calls) keep the historical HTML
  # path, matching what the engines themselves do.
  pandoc_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  quarto <- !is.null(knitr::opts_knit$get("quarto.version"))
  # Quarto: the title of the table is its caption when the block has no
  # `tbl-cap`, and `tbl-cap` replaces it when it has one
  # (`.spicy_quarto_tbl_cap()`, R/flextable_helpers.R).
  caption <- if (quarto && !.spicy_quarto_tbl_cap()) {
    .spicy_ft_caption_text(x)
  }
  if (!is.null(pandoc_to) && !isTRUE(knitr::is_html_output())) {
    # Plain delegation: pandoc includes the raw {=openxml} block
    # verbatim, xmlns declarations included (verified with jgm on
    # pandoc#11772 -- an earlier "fix" here stripped the namespaces
    # on the false premise that pandoc dropped such blocks; the
    # measurement was counting the literal string "<w:tbl>" and
    # missing "<w:tbl xmlns...>". Do not mutate the fragment.)
    # Word: the cells on its decimal tab stops (`.spicy_ft_word_tabs()`).
    if (identical(pandoc_to, "docx")) {
      x <- .spicy_ft_word_tabs(x)
    }
    out <- knitr::knit_print(x, ...)
    # LaTeX: flextable writes the characters spicy puts in a table as
    # they are, and pdflatex stopped on the figure space of the decimal
    # alignment. They are mapped as in the gt and tinytable outputs; the
    # knit metadata (flextable's LaTeX packages) is kept.
    latex <- isTRUE(knitr::is_latex_output())
    if (latex) {
      # The minus sign in the font of the cell, at the width of a digit:
      # the decimal alignment counts it as one figure space
      # (`\hphantom{0}`). The math minus of `.spicy_latex_unicode()` came
      # from the math font, wider than a digit (7.78 against 5 pt at
      # 10 pt), and beside the Arial of flextable it read as a dash.
      out[] <- gsub(
        intToUtf8(0x2212),
        .SPICY_LATEX_FIGURE_MINUS,
        out,
        fixed = TRUE
      )
      out[] <- .spicy_latex_unicode(out)
      # The scaling box is graphicx's, which flextable does not load: it
      # joins flextable's packages in the preamble, as for gt. So does
      # textcomp: `\textminus` is in the LaTeX kernel since 2020 only.
      if (
        grepl("\\resizebox", out, fixed = TRUE) &&
          requireNamespace("rmarkdown", quietly = TRUE)
      ) {
        attr(out, "knit_meta") <- c(
          attr(out, "knit_meta"),
          list(
            rmarkdown::latex_dependency("graphicx"),
            rmarkdown::latex_dependency("textcomp")
          )
        )
      }
    }
    to <- if (latex) {
      "latex"
    } else if (grepl("docx", pandoc_to)) {
      "docx"
    } else {
      pandoc_to
    }
    if (!is.null(caption) && to %in% c("docx", "typst", "latex")) {
      out[] <- paste0(.spicy_ft_quarto_caption(caption, to), out)
    }
    if (quarto && identical(to, "docx") && .spicy_quarto_tbl_float()) {
      out[] <- paste0(out, .SPICY_OPENXML_CELL_END)
    }
    return(out)
  }
  if (quarto && .spicy_quarto_tbl_cap()) {
    x$caption$value <- NULL
  }
  h <- flextable::htmltools_value(x = x)
  h_str <- as.character(h)
  h_str <- .spicy_ft_html_postprocess(
    h_str,
    note,
    lead,
    attr(x, "spicy_letters") %||% character(0)
  )
  # as.character() drops flextable's own HTML dependency (tabwid.css):
  # pass it on, or the page's CSS sizes the cells (40 px type on a
  # revealjs slide, the table running off it).
  knitr::asis_output(h_str, meta = htmltools::findDependencies(h))
}

# ---- excel ---------------------------------------------------------------

output_excel <- function(
  rendered,
  excel_path,
  excel_sheet,
  excel_append = FALSE
) {
  # Decision 16: NULL resolves to the registry sheet name.
  if (is.null(excel_sheet)) {
    excel_sheet <- .excel_default_sheet("excel_sheet_regression")
  }
  .spicy_require("openxlsx2", "Output `\"excel\"`")
  if (is.null(excel_path) || !nzchar(excel_path)) {
    # Reachable guard. validate_output_resources() refuses a NULL or
    # empty path, a wrong extension and a missing directory before any
    # table is built (`.check_output_path()`), so only a direct caller
    # of output_excel() / dispatch_regression_output() that passes
    # excel_path = "" (e.g. paste0(dir, "/", fname) with an unset fname)
    # reaches this abort, via the !nzchar() half of the guard.
    spicy_abort(
      "`excel_path` must be supplied for output = \"excel\".",
      class = "spicy_invalid_input"
    )
  }
  # ---- Read structured (typed) body via render_regression_table() -------
  # The renderer builds a parallel structured view (numeric body, CI
  # pre-split into LL/UL, per-cell precision + p-style + threshold
  # in col_meta, reference/fit-stat row markers). Engines consume it
  # directly -- no string parsing. A term-level test is one column there,
  # its df in each cell's format (`.reg_engine_view()`).
  struct <- .reg_engine_view(attr(rendered, "structured"))
  # Value columns only: the dot-prefixed identity columns are metadata
  # about each row, not cells of the table a reader opens.
  body <- .struct_display_body(struct$body) # numeric body
  spanners <- struct$spanners # model-level spanners
  ci_spanners <- struct$ci_pairs # CI pairs (LL/UL)
  col_meta <- struct$col_meta # per-col format spec
  format_spec <- struct$format_spec
  level_rows <- .struct_indent_rows(struct)
  outcome_row <- .struct_outcome_row(struct)
  title <- attr(rendered, "title")
  note <- .reg_bounds_note(rendered)
  group_sep <- attr(rendered, "group_sep_rows")
  # Every rule the console draws between blocks: the coefficients /
  # fit-stats divide (`group_sep_rows`) AND the rule that opens a
  # subordinate block -- ordinal `Thresholds:`, mixed-model
  # `Random effects:`, and the other component blocks -- carried by
  # `section_sep_rows`. Excel was the last engine drawing only the
  # first of them.
  rule_rows <- sort(unique(c(
    as.integer(group_sep %||% integer(0)),
    as.integer(attr(rendered, "section_sep_rows") %||% integer(0))
  )))

  n_cols <- ncol(body)
  has_model_spanner <- !is.null(spanners) && length(spanners) > 0L
  has_ci_spanner <- length(ci_spanners) > 0L

  xl <- .spicy_excel_workbook(excel_path, excel_sheet, excel_append)
  wb <- xl$wb
  excel_sheet <- xl$sheet

  start_row <- 1L
  if (!is.null(title) && nzchar(title)) {
    wb <- .spicy_xl_add_data(
      wb,
      sheet = excel_sheet,
      x = title,
      start_row = start_row
    )
    start_row <- start_row + 2L
  }

  # Write header rows. Layout (from top):
  #   * model spanner row (optional, when multi-model)
  #   * CI spanner row    (optional, when any CI column present)
  #   * sub-column header row (Variable, B, SE, LL, UL, p, ...)
  current_row <- start_row
  model_row_excel <- NA_integer_

  write_spanner_row <- function(wb, label_at_col, row) {
    df <- as.data.frame(
      as.list(label_at_col),
      stringsAsFactors = FALSE,
      col.names = paste0("V", seq_along(label_at_col))
    )
    names(df) <- names(body)
    .spicy_xl_add_data(
      wb,
      sheet = excel_sheet,
      x = df,
      start_row = row,
      col_names = FALSE
    )
  }

  if (has_model_spanner) {
    model_row_excel <- current_row
    model_labels_at_col <- rep("", n_cols)
    for (lbl in names(spanners)) {
      model_labels_at_col[spanners[[lbl]]] <- lbl
    }
    wb <- write_spanner_row(wb, model_labels_at_col, model_row_excel)
    for (lbl in names(spanners)) {
      idx <- spanners[[lbl]]
      if (length(idx) >= 2L) {
        wb <- openxlsx2::wb_merge_cells(
          wb,
          sheet = excel_sheet,
          dims = openxlsx2::wb_dims(rows = model_row_excel, cols = idx)
        )
      }
    }
    current_row <- current_row + 1L
  }

  # Header rows (table_continuous_lm convention): two rows --
  # "top" carries the per-column labels with "95% CI" replacing
  # the LL/UL slots (merged); "bottom" carries the LL/UL
  # sub-labels only over CI pairs. Single-model: header_top +
  # (optional) header_bottom. Multi-model: model spanner row
  # (already written) + header_top + header_bottom.
  header_top_excel <- current_row
  hdr <- .build_label_rows(
    body,
    ci_spanners,
    spanners,
    col_meta = struct$col_meta,
    stub = .reg_stub_header(struct)
  )
  wb <- write_spanner_row(wb, hdr$top, header_top_excel)
  # Merge "95% CI" across each LL+UL pair on the top header row.
  if (has_ci_spanner) {
    for (cs in ci_spanners) {
      if (length(cs$cols) >= 2L) {
        wb <- openxlsx2::wb_merge_cells(
          wb,
          sheet = excel_sheet,
          dims = openxlsx2::wb_dims(rows = header_top_excel, cols = cs$cols)
        )
      }
    }
  }
  current_row <- current_row + 1L

  header_bottom_excel <- NA_integer_
  if (has_ci_spanner) {
    header_bottom_excel <- current_row
    wb <- write_spanner_row(wb, hdr$bottom, header_bottom_excel)
    current_row <- current_row + 1L
  }

  # `header_row_excel` aliases the LAST header row -- borders apply
  # the column-labels sub-rule there.
  header_row_excel <- if (!is.na(header_bottom_excel)) {
    header_bottom_excel
  } else {
    header_top_excel
  }

  body_first_row <- current_row
  # A factor level (and the absorbed factors of the "Fixed effects:"
  # block) is indented ONCE, by the engine: the Excel `indent` cell
  # style set below carries the offset, so the label text goes in
  # unpadded -- the console's leading spaces would indent it twice.
  if (length(level_rows) > 0L) {
    body[[1L]][level_rows] <- sub("^\\s+", "", body[[1L]][level_rows])
  }
  # A level of a descriptive panel opens with the no-break spaces its
  # table writes alone in a sheet (`indent_text_excel_clipboard`): it
  # keeps them, and the cell style would indent it a second time.
  xl_level_rows <- level_rows[
    !(startsWith(body[[1L]][level_rows], intToUtf8(0xA0L)) %in% TRUE)
  ]
  # An NA or "" cell is not written, so it is empty in Excel (see
  # .spicy_xl_add_data()). Below we overwrite reference-row and
  # below-threshold cells with text overrides (the `cell_undefined`
  # glyph / "<.001").
  wb <- .spicy_xl_add_data(
    wb,
    sheet = excel_sheet,
    x = body,
    start_row = body_first_row,
    col_names = FALSE
  )
  body_end_row <- body_first_row + nrow(body) - 1L

  # Display string of every body cell, from the formatter the console,
  # the clipboard and flextable already share
  # (`.format_structured_to_string_body()` -> `.cell_to_string()`).
  # Excel keeps a REAL number wherever a number plus a number format
  # renders what the console renders; the cells a number cannot
  # express are overwritten with this text (see `text_rows` below), so
  # the sheet can never word a cell differently from the console.
  txt_body <- .format_structured_to_string_body(struct)
  txt_body[[1L]] <- body[[1L]] # row labels as written (single indent)

  # ---- Per-cell number format (using col_meta from structured body) ------
  # `wb_add_data(x = body)` above wrote real numerics directly (NA
  # cells become empty). This loop:
  #   * applies the per-column number format (".00" / "#.000" / "0"
  #     / etc.) so Excel renders each cell at the requested precision,
  #   * overwrites with text the cells no number can express (composite
  #     counts, starred estimates, Yes/No, en-dash, "<.001", ...).
  # No string parsing -- precision / p_style / threshold come from
  # the structured body's col_meta, populated by render_regression_table().
  if (nrow(body) > 0L && n_cols >= 2L) {
    body_rows_idx <- seq.int(body_first_row, body_end_row)
    for (j in 2:n_cols) {
      col_name <- names(body)[j]
      meta <- col_meta[[col_name]]
      # nocov start -- defensive: render_regression_table() emits a
      # col_meta entry for every numeric body column, so a lookup miss
      # cannot occur through table_regression().
      if (is.null(meta)) {
        next
      }
      # nocov end

      # The format of each cell, where the view records one per cell (a
      # stacked table: each cell keeps its panel's), else the column's.
      row_fmt <- meta$row_fmt
      if (!is.null(row_fmt)) {
        cell_fmt <- vapply(
          seq_len(nrow(body)),
          function(i) {
            f <- if (i <= length(row_fmt)) row_fmt[[i]]
            if (is.null(f)) {
              NA_character_
            } else {
              .excel_numfmt(
                f$precision,
                f$p_style,
                signed = isTRUE(f$fit_stat %in% .NESTED_SIGNED_TOKENS),
                suffix = f$suffix,
                group = .excel_regression_group(meta$token, f$fit_stat)
              )
            }
          },
          character(1)
        )
        # One call per run of consecutive rows that share a format.
        applied_fmt <- cell_fmt
        runs <- rle(cell_fmt)
        ends <- cumsum(runs$lengths)
        for (r in which(!is.na(runs$values))) {
          run_rows <- seq.int(ends[[r]] - runs$lengths[[r]] + 1L, ends[[r]])
          wb <- openxlsx2::wb_add_numfmt(
            wb,
            sheet = excel_sheet,
            dims = openxlsx2::wb_dims(
              rows = body_first_row + run_rows - 1L,
              cols = j
            ),
            numfmt = runs$values[[r]]
          )
        }
      } else {
        # Default per-column numfmt
        default_fmt <- .excel_numfmt(
          meta$precision,
          meta$p_style,
          group = .excel_regression_group(meta$token)
        )
        applied_fmt <- rep(default_fmt, nrow(body))
        wb <- openxlsx2::wb_add_numfmt(
          wb,
          sheet = excel_sheet,
          dims = openxlsx2::wb_dims(rows = body_rows_idx, cols = j),
          numfmt = default_fmt
        )
        # Per-row precision overrides (fit-stat rows: e.g. "n" integer;
        # the signed format of a nested-comparison difference)
        if (!is.null(meta$fit_stat_overrides)) {
          for (ov in meta$fit_stat_overrides) {
            ov_fmt <- .excel_numfmt(
              ov$precision %||% meta$precision,
              ov$p_style,
              signed = isTRUE(ov$fit_stat %in% .NESTED_SIGNED_TOKENS),
              suffix = ov$suffix,
              group = .excel_regression_group(meta$token, ov$fit_stat)
            )
            excel_row <- body_first_row + ov$row - 1L
            applied_fmt[ov$row] <- ov_fmt
            wb <- openxlsx2::wb_add_numfmt(
              wb,
              sheet = excel_sheet,
              dims = openxlsx2::wb_dims(rows = excel_row, cols = j),
              numfmt = ov_fmt
            )
          }
        }
      }

      # ---- Text overrides ------------------------------------------------
      # `text_rows` flags the body rows of this column that are text
      # whatever they print: a label, a mark, a composite. The others go
      # through `.xl_col()` below. The strings themselves always come
      # from `txt_body` -- one formatter for every engine.
      col_vals <- body[[j]]
      text_rows <- logical(nrow(body))

      # (2) Composite cells (`display_cells`, the "events/total" counts): no
      #     single number expresses them. They exist on reference rows
      #     too -- a reference level HAS events. A change test or a
      #     term-level test and its df ("12.38 (1, 29)", "18.08 (1, 28)")
      #     are one number with a literal in its format (`suffix`,
      #     applied above): they stay numbers.
      disp_col <- meta[["display_cells"]]
      if (!is.null(disp_col)) {
        composite <- !is.na(disp_col)
        for (i in which(composite)) {
          f <- .resolve_cell_fmt(meta, i)
          if (length(f$suffix) == 1L && nzchar(f$suffix)) {
            composite[[i]] <- FALSE
          }
        }
        text_rows[composite] <- TRUE
      }
      # (3) Significance markers: "64.63***" is not a number. Only the
      #     marked cells convert; the rest of the column keeps its
      #     numbers, and the explicit right-alignment below keeps the
      #     column visually uniform.
      star_col <- struct$stars$markers[[col_name]]
      if (!is.null(star_col)) {
        text_rows[nzchar(star_col)] <- TRUE
      }
      # (4) The Yes/No of the fixed-effects disclosure block
      #     (numeric-encoded 1/0 in the typed body -- a bare "1" in a
      #     coefficient column would read like an estimate).
      if (!is.null(row_fmt)) {
        for (i in seq_len(min(nrow(body), length(row_fmt)))) {
          if (identical(row_fmt[[i]]$fit_stat %||% "", "fixed_effects")) {
            text_rows[i] <- TRUE
          }
        }
      } else if (!is.null(meta$fit_stat_overrides)) {
        for (ov in meta$fit_stat_overrides) {
          if (identical(ov$fit_stat %||% "", "fixed_effects")) {
            text_rows[ov$row] <- TRUE
          }
        }
      }
      # (5) Outcome row (multi-DV): a label, not a value.
      if (
        length(outcome_row) == 1L &&
          col_name %in% names(struct$outcome_labels_by_col)
      ) {
        text_rows[outcome_row] <- TRUE
      }
      # (6) Cells the contract marks: the en-dash of a reference level
      #     (in this block, in this model) and of a statistic that
      #     applies but is not computable -- an unavailable variance-
      #     component SE, a fit statistic undefined for one model's
      #     class in a mixed table. Cells with no status keep their
      #     number; an absent cell has a blank display and writes
      #     nothing.
      status_col <- .struct_cell_status(struct, col_name)
      text_rows[nzchar(status_col)] <- TRUE
      # (7) Below-threshold p-values ("<.001"). A fit-statistic row
      #     takes its own floor (p_change) or none (a negative Delta AIC
      #     in a `p` column is a number), as `.resolve_cell_fmt()` does;
      #     the cells of a stacked table take their panel's.
      if (!is.null(row_fmt)) {
        thr <- vapply(
          seq_len(nrow(body)),
          function(i) {
            f <- if (i <= length(row_fmt)) row_fmt[[i]]
            f$threshold %||% NA_real_
          },
          numeric(1)
        )
      } else {
        thr <- rep(meta$threshold %||% NA_real_, nrow(body))
        for (ov in meta$fit_stat_overrides) {
          thr[ov$row] <- ov$threshold %||% NA_real_
        }
      }
      text_rows[!is.na(col_vals) & !is.na(thr) & col_vals < thr] <- TRUE

      txt_col <- txt_body[[j]]
      # Every other cell is the number Excel shows as the console does,
      # under the format of its cell or the one its text shows (a p-value
      # `p_bands` shortens), the value shown when the typed one would
      # round otherwise; or the console's text ("3.40e+07"). The decimal
      # mark is the reader's (`.xl_col()`).
      cell_spec <- lapply(seq_len(nrow(body)), function(i) {
        f <- .resolve_cell_fmt(meta, i)
        signed <- isTRUE(f$fit_stat %in% .NESTED_SIGNED_TOKENS)
        .xl_spec(f$precision, !identical(f$p_style, "apa"), signed, f$suffix)
      })
      wb <- .xl_col(
        wb,
        ifelse(text_rows, NA, txt_col),
        col_vals,
        cell_spec,
        c(body_first_row, j),
        format_spec$decimal_mark,
        text_too = TRUE,
        old = col_vals,
        old_fmt = applied_fmt
      )
      # A blank display leaves the cell as written above (an NA numeric
      # is already an empty cell).
      for (i in which(text_rows & nzchar(txt_col))) {
        wb <- .spicy_xl_add_data(
          wb,
          sheet = excel_sheet,
          x = txt_col[i],
          start_row = body_first_row + i - 1L,
          start_col = j
        )
      }
    }
  }

  # ---- APA borders -------------------------------------------------------
  # Five rules, mirroring table_continuous / table_continuous_lm:
  #   1. Top rule above the first header row (spanner or sub-header).
  #   2. Spanner mid-rule beneath each spanned range (when spanners
  #      exist) -- structural twin of the CI mid-rule in continuous.
  #   3. Sub-rule below the sub-header row.
  #   4. Hair rule above each block boundary the console rules off:
  #      the coefficients / fit-stats divide (group_sep_rows) and the
  #      opening of a subordinate block -- `Thresholds:`,
  #      `Random effects:`, ... (section_sep_rows). Each value is the
  #      body index of the block's first row; -2L shifts to the Excel
  #      row above it.
  #   5. Bottom rule below the final body row.
  #
  # IMPORTANT: openxlsx2::wb_add_border() has formal defaults
  # `left_border = right_border = top_border = bottom_border = "thin"`,
  # so an explicit `top_border = "thin"` call paints all four sides
  # unless the others are set to NULL. We pass NULL on every
  # unused side to draw only the intended rule.
  draw_rule <- function(
    wb,
    rows,
    cols,
    top = NULL,
    bottom = NULL,
    weight = "thin"
  ) {
    openxlsx2::wb_add_border(
      wb,
      sheet = excel_sheet,
      dims = openxlsx2::wb_dims(rows = rows, cols = cols),
      top_border = if (isTRUE(top)) weight else NULL,
      bottom_border = if (isTRUE(bottom)) weight else NULL,
      left_border = NULL,
      right_border = NULL
    )
  }
  # Choose the top-of-header row: model spanner if present,
  # otherwise the column-labels (top) row.
  top_rule_row <- if (has_model_spanner) {
    model_row_excel
  } else {
    header_top_excel
  }
  # Belt + braces: draw the top rule BOTH as top-border on the
  # header row AND as bottom-border on the row above. Excel
  # rendering of borders on merged cells (the Model spanner or
  # the "95% CI" merge) can drop the top border on cells inside
  # the merge; the duplicate draw on the unmerged row above
  # guarantees the rule appears continuous across the full row.
  wb <- draw_rule(wb, rows = top_rule_row, cols = seq_len(n_cols), top = TRUE)
  if (top_rule_row > 1L) {
    wb <- draw_rule(
      wb,
      rows = top_rule_row - 1L,
      cols = seq_len(n_cols),
      bottom = TRUE
    )
  }
  # Mid-rule under each model spanner span. Drawn ONLY over the
  # spanner cells (cols 2..n of the model); the Variable column
  # stays without a bottom rule on the model spanner row.
  if (has_model_spanner) {
    for (lbl in names(spanners)) {
      wb <- draw_rule(
        wb,
        rows = model_row_excel,
        cols = spanners[[lbl]],
        bottom = TRUE
      )
    }
  }
  # Mid-rule under each "95% CI" merged cell on the top header
  # row (over LL/UL pairs only; matches the table_continuous /
  # table_continuous_lm CI mid-rule convention). Drawn on the
  # BOTTOM of header_top AND the TOP of header_bottom for the
  # CI cols -- belt + braces so the visual rule survives the
  # merge under any Excel renderer.
  if (has_ci_spanner) {
    for (cs in ci_spanners) {
      wb <- draw_rule(
        wb,
        rows = header_top_excel,
        cols = cs$cols,
        bottom = TRUE
      )
      if (!is.na(header_bottom_excel)) {
        wb <- draw_rule(
          wb,
          rows = header_bottom_excel,
          cols = cs$cols,
          top = TRUE
        )
      }
    }
  }
  # Sub-rule under the last header row (column-labels row, or the
  # LL/UL sub-row when present).
  wb <- draw_rule(
    wb,
    rows = header_row_excel,
    cols = seq_len(n_cols),
    bottom = TRUE
  )
  # Hair rule above each block boundary.
  for (sep in rule_rows) {
    if (sep >= 2L && sep <= nrow(body)) {
      wb <- draw_rule(
        wb,
        rows = body_first_row + sep - 2L,
        cols = seq_len(n_cols),
        bottom = TRUE,
        weight = "hair"
      )
    }
  }
  # The header rows of a stacked table: a rule under each column group
  # and interval label, as under those of the header. Drawn on its own
  # row only: a border drawn on the row below would replace the borders
  # that row already has.
  for (hr in attr(rendered, "header_rules") %||% list()) {
    wb <- draw_rule(
      wb,
      rows = body_first_row + hr$row - 1L,
      cols = hr$cols,
      bottom = TRUE
    )
  }
  # Bottom rule under last body row.
  if (nrow(body) > 0L) {
    wb <- draw_rule(
      wb,
      rows = body_end_row,
      cols = seq_len(n_cols),
      bottom = TRUE
    )
  }

  # ---- Alignment (default Calibri font, no custom override) ---------------
  # Body numeric columns (B / SE / LL / UL / p) are RIGHT-aligned so
  # the rightmost digit anchors against the cell edge. Each column
  # carries uniform decimal precision (2 dp for B/SE/LL/UL, 3 dp for
  # p), and Calibri renders 0-9 with tabular (fixed) width, so
  # right-alignment yields visual decimal alignment without a
  # monospaced font or pre-padded strings.
  #
  # Centering numeric cells -- the table_continuous convention --
  # decimal-aligns only when every value in a column has the same
  # *character width*. In regression tables negative and positive
  # values coexist (e.g. B = "-3.19" alongside "0.84"), so centering
  # places the decimal point at different horizontal positions per
  # row. Right-align is the standard convention for numerics in
  # tables (gt's cols_align_decimal(), tinytable's align = "d",
  # flextable's table_continuous_lm decimal mode all converge on it
  # via different paths).
  #
  # Headers: spanner rows ("95% CI", model spanner) stay centered so
  # the merged label sits over its column group. Column-label row
  # (B / SE / LL / UL / p) is centered over the right-aligned body --
  # the same centered-header / right-aligned-body pattern used in
  # table_continuous_lm for n / p columns.
  if (n_cols >= 1L) {
    header_rows <- c(model_row_excel, header_top_excel, header_bottom_excel)
    header_rows <- header_rows[!is.na(header_rows)]
    if (n_cols >= 2L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        sheet = excel_sheet,
        dims = openxlsx2::wb_dims(rows = header_rows, cols = 2:n_cols),
        horizontal = "center",
        vertical = "center"
      )
    }
    wb <- openxlsx2::wb_add_cell_style(
      wb,
      sheet = excel_sheet,
      dims = openxlsx2::wb_dims(rows = header_rows, cols = 1L),
      horizontal = "left",
      vertical = "center"
    )
    if (nrow(body) > 0L) {
      body_rows <- seq.int(body_first_row, body_end_row)
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        sheet = excel_sheet,
        dims = openxlsx2::wb_dims(rows = body_rows, cols = 1L),
        horizontal = "left"
      )
      # Factor-level rows in the Variable column: add Excel
      # `indent` so the rendered cell carries the visual indent
      # consistent with the other rich-output engines.
      if (length(xl_level_rows) > 0L) {
        level_excel_rows <- body_first_row + xl_level_rows - 1L
        wb <- openxlsx2::wb_add_cell_style(
          wb,
          sheet = excel_sheet,
          dims = openxlsx2::wb_dims(rows = level_excel_rows, cols = 1L),
          horizontal = "left",
          indent = "1"
        )
      }
      if (n_cols >= 2L) {
        wb <- openxlsx2::wb_add_cell_style(
          wb,
          sheet = excel_sheet,
          dims = openxlsx2::wb_dims(rows = body_rows, cols = 2:n_cols),
          horizontal = "right",
          vertical = "center"
        )
        # The header rows of a stacked table are centered, as the header.
        header_body_rows <- as.integer(
          attr(rendered, "header_rows") %||% integer(0)
        )
        if (length(header_body_rows)) {
          wb <- openxlsx2::wb_add_cell_style(
            wb,
            sheet = excel_sheet,
            dims = openxlsx2::wb_dims(
              rows = body_first_row + header_body_rows - 1L,
              cols = 2:n_cols
            ),
            horizontal = "center",
            vertical = "center"
          )
        }
      }
    }
  }
  # The cells of descriptive panels, as their tables write them.
  wb <- .stack_desc_excel_cells(wb, excel_sheet, rendered, body_first_row)

  # fit_stats_layout = "merged": for each fit-stat row, merge the
  # numeric sub-columns of every model into a single wide cell
  # containing the fit-stat value. The value lives in the first
  # sub-column (rendered body layout); the merge extends it across
  # the remaining sub-columns of the model. The merged cell is
  # centered so the value sits visually under the model spanner. A
  # stacked table carries its own ranges (`fit_merge_specs`).
  fit_stats_layout <- attr(rendered, "fit_stats_layout") %||% "first_col"
  specs <- attr(rendered, "fit_merge_specs")
  if (is.null(specs) && identical(fit_stats_layout, "merged")) {
    specs <- .fit_stat_merge_ranges(body, spanners, group_sep)
  }
  for (sp in specs) {
    excel_row <- body_first_row + sp$row - 1L
    wb <- openxlsx2::wb_merge_cells(
      wb,
      sheet = excel_sheet,
      dims = openxlsx2::wb_dims(rows = excel_row, cols = sp$cols)
    )
    wb <- openxlsx2::wb_add_cell_style(
      wb,
      sheet = excel_sheet,
      dims = openxlsx2::wb_dims(rows = excel_row, cols = sp$cols),
      horizontal = "center"
    )
  }
  # The header rows of a stacked table: the label of a span (an interval,
  # a column group) merged over its columns.
  for (hs in attr(rendered, "header_spans") %||% list()) {
    wb <- openxlsx2::wb_merge_cells(
      wb,
      sheet = excel_sheet,
      dims = openxlsx2::wb_dims(
        rows = body_first_row + hs$row - 1L,
        cols = hs$cols
      )
    )
  }
  # The Outcome row: each label merged over the columns of its model,
  # centered, as the console prints it. As the model names, it counts in
  # no column: its columns widen together when it is wider than them.
  outcome_spans <- .reg_outcome_spans(rendered)
  width_body <- txt_body
  label_spans <- lapply(names(spanners), function(lbl) {
    list(cols = spanners[[lbl]], text = lbl)
  })
  for (sp in outcome_spans) {
    label_spans[[length(label_spans) + 1L]] <- list(
      cols = sp$cols,
      text = txt_body[[sp$cols[[1L]]]][[sp$row]]
    )
    dims <- openxlsx2::wb_dims(
      rows = body_first_row + sp$row - 1L,
      cols = sp$cols
    )
    wb$merge_cells(sheet = excel_sheet, dims = dims)
    wb$add_cell_style(sheet = excel_sheet, dims = dims, horizontal = "center")
    width_body[sp$row, sp$cols[[1L]]] <- ""
  }

  wb <- .spicy_xl_add_note(
    wb,
    note = note,
    start_row = body_end_row + 2L,
    sheet = excel_sheet
  )

  # Column widths from the text each column carries (header labels +
  # the display strings), so the row labels are readable on open.
  wb <- .spicy_xl_set_widths(
    wb,
    sheet = excel_sheet,
    cells = .spicy_xl_cells(width_body, headers = list(hdr$top, hdr$bottom)),
    spans = label_spans
  )

  # Text on purpose ("(8.07)", "1.56e+08", a model named "(1)"): Excel is
  # told not to flag it as numbers stored as text.
  wb <- .xl_ignore_text_numbers(wb, excel_sheet)
  if (.spicy_writes()) {
    openxlsx2::wb_save(wb, file = excel_path, overwrite = TRUE)
  }
  # The path of the file, invisibly: the contract of every file output of
  # the family (decision 8 of the ADR of 2026-10-20).
  invisible(excel_path)
}

# ---- clipboard -----------------------------------------------------------

# nocov start -- clipboard side effect requires a system clipboard
# AND the optional `clipr` package. Exercised on user machines but
# unreachable on headless CI runners; the validator (Phase F) and
# the orchestrator's clipr / clipr_available checks short-circuit
# before reaching this function in test environments.
output_clipboard <- function(rendered, clipboard_delim) {
  .spicy_require("clipr", "Output `\"clipboard\"`")
  if (!clipr::clipr_available()) {
    # nocov start -- system clipboard is environment-dependent and
    # typically unavailable on headless CI runners; we test the
    # branch behaviorally elsewhere via mocking.
    spicy_abort(
      c(
        "System clipboard is not available.",
        "i" = "On Linux, install xclip or xsel."
      ),
      class = "spicy_unsupported"
    )
    # nocov end
  }
  # nocov start -- write_clip side effect cannot run on headless CI.
  txt <- clipboard_payload(rendered, clipboard_delim)
  if (.spicy_writes()) {
    clipr::write_clip(txt)
  }
  invisible(rendered)
  # nocov end
}
# nocov end -- closes the output_clipboard CI-unreachable block; the
# pure clipboard_payload() builder below is NOT suppressed (it is
# reachable on any user machine and directly unit-tested).

# Build the delimited payload mirroring the Excel layout: title row,
# spanner row, header, body, note rows. Cells are joined with
# `clipboard_delim` (a tab by default) by the shared clipboard
# helpers, which also escape any cell that would break the grid and
# keep the cells free of the decimal-alignment padding: the body is
# derived from the structured contract, so it carries the display
# strings only and a paste into a spreadsheet types every column at
# once. Horizontal rules are NOT injected: delimited text cannot
# encode a single continuous line, and rule rows displayed as
# delimiter-separated dash segments produce a visually broken result.
# The same layout serves table_categorical(), table_continuous() and
# table_continuous_lm(). Kept separate from output_clipboard() so the
# layout is testable without exercising the clipboard side-effect.
clipboard_payload <- function(rendered, clipboard_delim) {
  # Source from the structured (typed) body, then derive display strings
  # via the shared formatter. CI is already split into LL / UL columns
  # in the structured body -- no string parsing required.
  struct <- .reg_engine_view(attr(rendered, "structured"))
  body <- .format_structured_to_string_body(struct)
  title <- attr(rendered, "title")
  note <- .reg_bounds_note(rendered)
  spanners <- struct$spanners
  ci_spanners <- struct$ci_pairs
  n_cols <- ncol(body)
  has_model_spanner <- !is.null(spanners) && length(spanners) > 0L
  has_ci_spanner <- length(ci_spanners) > 0L

  rows <- list()
  add_row <- function(r) {
    rows[[length(rows) + 1L]] <<- as.character(r)
  }
  add_text_rows <- function(text) {
    for (r in .spicy_clip_text_rows(text, n_cols)) {
      add_row(r)
    }
  }

  add_text_rows(title)

  stripped <- if (has_model_spanner) {
    .strip_spanner_prefix(body, spanners)
  } else {
    body
  }
  # The header rows of a stacked table: the label of a span repeated in
  # every cell of it, as the spanner rows of the header are.
  for (hs in attr(rendered, "header_spans") %||% list()) {
    for (j in hs$cols[-1L]) {
      stripped[[j]][[hs$row]] <- stripped[[hs$cols[[1L]]]][[hs$row]]
    }
  }

  if (has_model_spanner) {
    # Top header row: model spanner labels repeated across each
    # spanned column. The label appears in every column of the
    # span (rather than once + empty siblings) so the user can
    # merge after paste in Excel / Word with a single selection.
    spanner_row <- rep("", n_cols)
    for (lbl in names(spanners)) {
      spanner_row[spanners[[lbl]]] <- lbl
    }
    add_row(spanner_row)
  }

  # Column-labels row with "95% CI" replacing the LL / UL slots
  # (repeated across the pair so the user can merge after paste).
  # Bottom row with the LL / UL sub-labels appears below if any
  # CI column exists. Matches the table_continuous_lm clipboard
  # convention exactly.
  hdr <- .build_label_rows(
    body,
    ci_spanners,
    spanners,
    col_meta = struct$col_meta,
    stub = .reg_stub_header(struct)
  )
  add_row(hdr$top)
  if (has_ci_spanner) {
    add_row(hdr$bottom)
  }

  for (r in .spicy_clip_rows(stripped)) {
    add_row(r)
  }

  add_text_rows(note)

  .spicy_clip_payload(rows, clipboard_delim)
}

# ---- word ----------------------------------------------------------------

output_word <- function(
  rendered,
  word_path,
  word_template = NULL,
  word_append = FALSE
) {
  # The floor of flextable is that of DESCRIPTION (.SPICY_MIN_VERSIONS).
  .spicy_require("flextable", "Output `\"word\"`")
  .spicy_require("officer", "Output `\"word\"`")
  if (is.null(word_path) || !nzchar(word_path)) {
    # Reachable guard (see the output_excel() excel_path comment).
    # validate_output_resources() refuses a NULL or empty path before any
    # table is built; only a direct caller passing word_path = "" reaches
    # this abort, via the !nzchar() half of the guard.
    spicy_abort(
      "`word_path` must be supplied for output = \"word\".",
      class = "spicy_invalid_input"
    )
  }
  # The cells on Word's decimal tab stops (`.spicy_ft_word_tabs()`).
  ft <- .spicy_ft_word_tabs(output_flextable(rendered))

  # --- APA auto-numbered caption (overrides the plain caption set by
  # output_flextable). Shared with the descriptive families through
  # `.spicy_ft_word_caption()`.
  ft <- .spicy_ft_word_caption(ft, attr(rendered, "title"))

  # --- Save via officer: `split = FALSE` keeps each row on one page,
  # whether the user supplied a custom template or not. The header and
  # the note keep with the body through the keep-with-next that
  # `output_flextable()` set (`.spicy_ft_paginate()`), and flextable keeps
  # the caption with the table. The table keeps the alignment of the
  # flextable defaults (`table_align`, centered unless changed), which its
  # caption follows.
  doc <- .spicy_word_doc(word_template, word_path, word_append)
  doc <- flextable::body_add_flextable(
    doc,
    value = ft,
    split = FALSE
  )
  if (.spicy_writes()) {
    print(doc, target = word_path)
  }
  invisible(word_path)
}

# ---- as_structured() accessor --------------------------------------------

# The nine table classes that carry a structured view, mapped to the
# function that builds each: `as_structured()` names the builder of a
# table without a view, `table_stack()` the builder of a table that
# cannot be a panel yet.
.STRUCTURED_TABLE_BUILDERS <- c(
  spicy_regression_table = "table_regression()",
  spicy_categorical_table = "table_categorical()",
  spicy_continuous_table = "table_continuous()",
  spicy_continuous_lm_table = "table_continuous_lm()",
  spicy_outcome_table = "table_outcome()",
  spicy_continuous_svy_table = "table_continuous_svy()",
  spicy_categorical_svy_table = "table_categorical_svy()",
  spicy_multiresponse_table = "table_multiresponse()",
  spicy_battery_table = "table_battery()",
  spicy_battery_svy_table = "table_battery_svy()",
  spicy_outcome_svy_table = "table_outcome_svy()"
)

#' Extract the typed (structured) view of a spicy table
#'
#' spicy's tables return a *display* representation by default: a
#' character `data.frame` with stars suffixes, en-dash for reference
#' rows, bracketed `"[L, U]"` confidence intervals, and APA padding on
#' p-values. This accessor returns the *typed* view that the output
#' engines (Excel, gt, tinytable, flextable, clipboard) consume
#' internally: a fully numeric body with CI pre-split into `LL` / `UL`
#' columns, NAs for non-applicable / reference cells, plus per-cell
#' markers and a format specification.
#'
#' This is the right entry point for users who want to:
#'
#' * **Filter coefficients programmatically**, e.g.
#'   `as_structured(tbl)$body[which(as_structured(tbl)$body$p < 0.05), ]`
#'   (`which()` drops the structurally empty rows, factor headers and
#'   reference levels, whose `p` is `NA`; a bare logical index
#'   would keep them as all-`NA` rows).
#' * **Aggregate raw values across rows**, e.g.
#'   `mean(as_structured(tbl)$body[["B"]], na.rm = TRUE)`.
#' * **Build a custom downstream renderer** that consumes the same
#'   structured contract as spicy's built-in engines.
#'
#' @param x A spicy table built with `output = "default"`:
#'   [table_regression()], [table_categorical()], [table_continuous()],
#'   [table_continuous_lm()], [table_outcome()], [table_multiresponse()],
#'   [table_battery()] or the survey twins [table_categorical_svy()],
#'   [table_continuous_svy()] and [table_battery_svy()]. All return the
#'   same schema. A stacked
#'   table of [table_stack()] is accepted too.
#'
#' @return A list with the structured view (see
#'   `r spicy:::.sec_link("Schema")`).
#'   For a stacked table of [table_stack()], a list of such
#'   views, one per panel, named by the labels of the panels: each is the
#'   view of the table stacked in that panel.
#'
#' @section Schema:
#' `r spicy:::.sec_anchor("Schema")`
#'
#' * `version`: integer contract version (see
#'   `r spicy:::.sec_link("Versioning")` below).
#' * `body`: `data.frame` with a `Variable` character column, one or
#'   more numeric value columns, and four dot-prefixed *identity*
#'   columns at the end. Confidence intervals are split into a lower and
#'   an upper column, named as each family names them: `"95% CI: LL"` /
#'   `"95% CI: UL"` in a regression table (prefixed with the model label
#'   in multi-model output), `"95% CI LL"` / `"95% CI UL"` in
#'   [table_continuous()], [table_continuous_lm()], [table_outcome()] and
#'   [table_continuous_svy()], `"CI lower"` / `"CI upper"` for the
#'   association measure of [table_categorical()], and
#'   `"<group> % CI lower"` / `"<group> % CI upper"` in
#'   [table_categorical_svy()]. A cell with
#'   no value (reference level, term absent from a model, factor
#'   header) is `NA`.
#' * `body$.variable`: source variable of the row: the factor name on
#'   a factor header / level / reference row, the interaction term
#'   (`"hp:cyl"`) on the header and rows of an interaction a factor
#'   enters or of several rows (an interaction block), the term
#'   otherwise, and the fit-statistic token (`"nobs"`, `"r2"`,
#'   `"fixed_effects"`, ...) on a fit-statistic row.
#' * `body$.level`: the factor level as the model names it (or the
#'   coefficient name, on a row of an interaction block, `"hp:cyl8"`, and
#'   in a section of an `mlogit` model, `"price"`,
#'   or the absorbed factor of a fixed-effects block, or the grouping
#'   factor of a `"Groups (...)"` row, or the outcome category of a
#'   multinomial model's row under the header of its term); `NA`
#'   outside a factor.
#' * `body$.row_role`: what the row *is*: `"coef"`, `"factor_header"`,
#'   `"level"`, `"reference"`, `"fit_stat"`, `"outcome"`, `"vc"`
#'   (variance component), `"added"` (a row of `add_rows`, whose cells
#'   are text, in `display_cells`), `"below_se"` and `"below_ci"` (the
#'   row under an estimate that prints its SE or interval, under
#'   `se_layout` / `ci_layout = "below"`: the identity of the estimate's
#'   row, an empty label, `NA` cells) in a regression table,
#'   plus `"summary"` (a row summarizing one variable), `"group"` (a
#'   row keyed by one level of `by`), `"missing"` (a row keyed by
#'   the *missing* value), `"none"` (the respondents who chose no
#'   item of a multiple-response question) and `"total"` (the Total row
#'   of [table_categorical()] under `total_row = TRUE`) in the
#'   descriptive ones. The
#'   role is the key a consumer matches on: `"(Missing)"` is a display
#'   label (translatable, and relabeled through `options(spicy.labels)`),
#'   and the role survives both.
#' * `body$.indent`: display indent depth of the label (`0` or `1`).
#'   Renderers indent `.indent > 0` rows; the label text itself is
#'   already indented in the character body only.
#' * `cell_status`: per-**cell** semantics, keyed by column name, one
#'   character vector as long as `body` per column that needs one:
#'   `"reference"` (reference level, *in this estimate block and this
#'   model*), `"undefined"` (the statistic applies to the row but no
#'   number expresses it: an unavailable variance-component standard
#'   error, a fit statistic undefined for one model's class), `""`
#'   otherwise. Both marked statuses display as an en-dash. A cell
#'   whose value is `NA` with no status is *absent* and displays
#'   blank. Columns with no marked cell are omitted.
#' * `outcome_labels_by_col`: for the outcome row (explicit
#'   `outcome_labels`, one model included, or models with different
#'   outcomes that the column headers do not name; under
#'   `layout = "stacked"`, the view of each panel carries its own), the
#'   display label keyed by each model's first structured column name.
#' * `col_meta`: per-column metadata keyed by structured column
#'   name (token, model_id, precision, p-style, below-threshold,
#'   CI pair / role / label). The cells of some columns cannot be
#'   reconstructed from one number: the `"events/total"` counts of
#'   `show_columns = "n_events"`, a change test with its degrees of
#'   freedom (`"12.38 (1, 29)"`, the statistic in `body`), a partial
#'   chi-square or partial F with its degrees of freedom (`"4.52 (2)"`,
#'   `"18.08 (1, 28)"`, the statistic in its column and the df in the
#'   columns `"<column>: df"` and `"<column>: residual df"`, which the
#'   rich outputs do not print). Such a column also carries
#'   `display_cells`, a character vector as long as `body` holding the
#'   display string of each cell (`NA` where the number formats
#'   normally). A renderer must prefer it over the numeric value. The df
#'   columns of a term-level test carry `is_df = TRUE` in `col_meta`, so
#'   a renderer that prints `display_cells` can leave them out. Under
#'   `se_layout = "inline"` or `ci_layout = "inline"` in
#'   [table_regression()], the column of an estimate whose cell holds its
#'   SE or interval carries `in_cell`: `label` (the header of the cell,
#'   `"B (SE) [95% CI]"`), `name` (its column name in `data.frame`), `se`
#'   and `ci` (the column of the SE and the two bound columns, `NULL`
#'   when the cell takes none), `se_brackets`, `brackets` and `sep` (the
#'   delimiters). Those columns stay numbers in `body`. Under
#'   `se_layout = "below"` or `ci_layout = "below"`, the column of an
#'   estimate whose rows below print its SE or interval carries `below`:
#'   `se`, `ci`, `se_brackets`, `brackets` and `sep`, as in `in_cell`;
#'   the rows below hold `NA`.
#' * `stars`: `NULL` unless `stars` was requested, otherwise a list
#'   with `thresholds` (symbol to p cutoff) and `markers` (per-cell
#'   marker strings, keyed by column name, `""` where a cell takes
#'   none).
#' * `spanners`: named list mapping a grouping label to its column
#'   indices in `body`: the model labels of a multi-model regression
#'   table, the `by` levels of a categorical one (each spanning its
#'   `n` / `%` pair).
#' * `ci_pairs`: list of `(label, cols)` entries describing each
#'   CI pair in `body`. Under `ci_layout = "joined"` in
#'   [table_regression()], an entry also carries `layout` (`"joined"`),
#'   `name` (the one column the rendered outputs print, `"95% CI"`),
#'   `brackets` and `sep` (the delimiters of the style); its two bounds
#'   stay numbers in `body`. Under `ci_layout = "inline"`, `layout` is
#'   `"inline"` and `anchor` names the column of the estimate whose cell
#'   holds the interval (its `in_cell` in `col_meta`); an interval whose
#'   estimate the table does not show is `"joined"`. Under `ci_layout =
#'   "below"`, `layout` is `"below"` and `anchor` names the estimate's
#'   column (its `below` in `col_meta`).
#' * `format_spec`: global format defaults (decimal mark, digits,
#'   p-style, CI level, etc.).
#'
#' @section Descriptive tables:
#' The descriptive tables return the same schema; only the `col_meta`
#' tokens and the row roles they emit differ. [table_outcome()] has the
#' columns of [table_continuous()] and the rows of [table_categorical()]:
#' a `"summary"` row for the whole sample, then a `"factor_header"` row
#' per grouping and its `"level"` (or `"missing"`) rows. The survey twins
#' follow the table they twin, [table_categorical_svy()] with the
#' interval of each percentage (token `"prop_ci"`) and no association
#' measure.
#'
#' * [table_categorical()]: one `"factor_header"` row per variable
#'   then one `"level"` (or `"missing"`) row per category, and under
#'   `total_row = TRUE` the `"total"` row that closes each block, exactly
#'   as the console lays them out. Tokens: `"n"`, `"pct"`, `"p"`,
#'   `"assoc"` (the association measure), `"assoc_ci"` (its bounds)
#'   and `"smd"` (the standardized mean difference, when
#'   `smd = TRUE`). In a `by` table each group owns an `n` / `%` pair with
#'   its own spanner, and the margin column is flagged
#'   `col_meta$<col>$total`, never matched on the label `"Total"`.
#' * [table_continuous()]: one `"summary"` row per variable, or one
#'   `"group"` row per level of `by` (`"missing"` for the missing-`by`
#'   group), with the level in `.level`. Tokens are the
#'   `show_columns` vocabulary itself (`"m"`, `"sd"`, `"med"`,
#'   `"iqr"`, `"med_iqr"`, `"q1"`, `"q3"`, `"min"`, `"max"`, `"ci"`,
#'   `"med_ci"`, `"n"`, `"weighted_n"`) plus `"statistic"`, `"p"`,
#'   `"es"` and `"smd"` for the group comparison. The last four are
#'   `col_meta` tokens without being `show_columns` values, because
#'   they belong to a comparison BETWEEN groups rather than to any one
#'   group. A statistic another variable displays is
#'   *absent* (`NA`, no status); one that applies but has no value is
#'   `"undefined"`.
#' * [table_continuous_lm()]: one `"summary"` row per outcome.
#'   Tokens: `"emmean"` (a marginal mean; the column says which level
#'   in `col_meta$<col>$level`, also its `display_label`: the table heads
#'   each mean by its level under the mean symbol, which the column
#'   carries in `col_meta$<col>$spanner_label`, `""` when it is emptied;
#'   `spanners` stays empty, the symbol heading a statistic and not a
#'   group of `by`), `"delta"` (the
#'   contrast), `"b"` (a numeric predictor's slope), `"ci"`,
#'   `"statistic"`, `"p"`, `"r2"`, `"es"`, `"n"`, `"weighted_n"`.
#' * [table_multiresponse()]: one `"summary"` row per item, then the
#'   rows of `none_row`: a `"none"` row (`.variable == "none"`) for the
#'   respondents of the base with no item chosen and a `"missing"` row
#'   (`.variable == "no_data"`) for those with no data for the question,
#'   then one `"fit_stat"` row (`.variable == "nobs"`) holding the
#'   respondents of each group. Tokens: `"n"`, `"pct"` (percentage of
#'   cases), `"pct_responses"` (percentage of responses), `"statistic"`
#'   and `"p"`. Each group owns its columns under its own spanner, and the
#'   margin is flagged `col_meta$<col>$total`.
#' * [table_battery()]: one `"summary"` row per item. Tokens: `"pct"`
#'   (a row percentage: `col_meta$<col>$level` names the level it shows,
#'   `missing` flags the column of missing answers, and `top` the summary
#'   column, with the levels it adds up in `top_levels`), `"n"` (the base of
#'   the row) and `"p"`. Under `by`, each group owns its columns under its
#'   own spanner. [table_battery_svy()] has the same view, its `"n"` the
#'   observed count.
#'
#' Cells the console builds from more than one number (a
#' `"Mdn [Q1, Q3]"`, a test gloss, an effect size with its interval)
#' keep their numeric anchor in `body` and their exact printed string
#' in `col_meta$<col>$display_cells`. So does a cell of a variable that a
#' named `digits` gives decimals other than the column's `precision`,
#' which stays the table's `digits`. `stars` is always `NULL`:
#' descriptive tables carry no significance markers.
#'
#' Under `p_adjust`, the p-value column holds the adjusted values and its
#' `col_meta` adds `p_adjust` (the method), `p_adjust_m` (the number of
#' tests adjusted together) and `p_unadjusted` (the raw p-value of each
#' cell, as long as `body`). In [table_regression()] that column is the
#' `"p"` of each model, or its `"p_adj"` when the table shows it beside
#' the raw `"p"`, and `p_adjust_m` counts the tests of that model. In
#' [table_categorical()],
#' [table_multiresponse()] and [table_battery()], the p-value column's
#' `col_meta` also carries
#' `test_type`, the test of each cell, as long as `body`
#' (`"chi_squared"`, `"n1_chi_squared"`, `"fisher_exact"`,
#' `"fisher_midp"`, `"fisher_exact_mc"`, `NA` where the cell holds no
#' p-value).
#'
#' @section Versioning:
#' `r spicy:::.sec_anchor("Versioning")`
#' `version` says which contract an object carries. Version `3` moved
#' row identity out of index vectors and into the body itself:
#'
#' * `reference_rows` and `reference_models_by_row` become
#'   `cell_status`, which marks the reference cell instead of the whole
#'   row: the row-scoped flag was blanking estimate blocks that have
#'   no per-level reference at all.
#' * `factor_header_rows` becomes `.row_role == "factor_header"`.
#' * `fit_stat_rows` becomes `.row_role == "fit_stat"`.
#' * `level_rows` becomes `.indent > 0`.
#' * `outcome_row` becomes `.row_role == "outcome"`.
#'
#' Index vectors are the structure that corrupts as soon as two bodies
#' are stacked or merged, so they were removed rather than kept
#' alongside. An object carrying an older contract (or none) is
#' refused with the correspondence above; rebuild it with the function
#' that produced it. An object carrying a *newer* contract than the
#' spicy reading it is refused as well.
#'
#' Version `3` also opened the accessor to the descriptive families,
#' which had no typed view before: `.row_role` gained `"summary"`,
#' `"group"` and `"missing"`, then `"none"` with [table_multiresponse()]
#' and `"total"` with the `total_row` of [table_categorical()].
#' The vocabulary is extended by addition: an existing role never
#' changes meaning.
#'
#' Version `4` renames one component: in the `format_spec` of
#' [table_categorical()], the number of decimals of the association
#' measure and the SMD is `effect_size_digits`, the key of the other
#' tables, where it was `v_digits` (the argument was renamed alike). An
#' object carrying version `3` is refused as an older contract.
#'
#' Version `5` adds the role `"added"`, the rows `add_rows` gives
#' [table_regression()]: their cells hold `NA`, and their text in
#' `display_cells`. A reader of version `4` would take them for absent
#' cells, so an object carrying version `4` is refused. The same version
#' adds the roles `"below_se"` and `"below_ci"` (`se_layout` /
#' `ci_layout = "below"`): their cells hold `NA`, the statistics being
#' printed from the row above, as `col_meta$below` says.
#'
#' @seealso [table_regression()], [table_categorical()],
#'   [table_continuous()], [table_continuous_lm()] for the
#'   user-facing entry points.
#'
#' @examples
#' fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
#' tbl <- table_regression(fit)
#' s <- as_structured(tbl)
#' s$body                               # raw numeric body
#' s$body[which(s$body$p < 0.05), ]     # filter significant rows
#' # which() drops the structural NA rows (headers, reference levels)
#' s$body$.row_role                     # what each row is
#' s$body[s$body$.variable == "wt", ]   # address a row by its variable
#' s$col_meta$B                         # column metadata for B
#'
#' # The same schema on a descriptive table.
#' ct <- table_categorical(mtcars, c(cyl, gear), by = am)
#' sc <- as_structured(ct)
#' sc$body[, c("Variable", ".variable", ".level", ".row_role")]
#' sc$spanners                          # one per `by` group
#'
#' @export
as_structured <- function(x) {
  # The table classes that carry a structured view, mapped to the
  # function that builds one (`.STRUCTURED_TABLE_BUILDERS`): named in the
  # error, so a user who passed the wrong object is told what to call.
  # A stack is its panels: the view of each, by addition to the schema.
  if (inherits(x, "spicy_stack_table")) {
    return(lapply(attr(x, "panels", exact = TRUE), as_structured))
  }
  builders <- .STRUCTURED_TABLE_BUILDERS
  # spicy release that gave each family its structured view -- a table
  # pickled by an older one carries no attribute at all.
  since <- c(
    spicy_regression_table = "0.12.0",
    spicy_categorical_table = "0.13.0",
    spicy_continuous_table = "0.13.0",
    spicy_continuous_lm_table = "0.13.0",
    spicy_outcome_table = "0.13.0",
    spicy_continuous_svy_table = "0.13.0",
    spicy_categorical_svy_table = "0.13.0",
    spicy_multiresponse_table = "0.14.0",
    spicy_battery_table = "0.15.0",
    spicy_battery_svy_table = "0.15.0",
    spicy_outcome_svy_table = "0.15.0"
  )
  family <- names(builders)[names(builders) %in% class(x)]
  if (length(family) == 0L) {
    spicy_abort(
      c(
        "`as_structured()` expects a spicy table object.",
        "i" = sprintf(
          "Supported: %s.",
          paste(paste0("`", names(builders), "`"), collapse = ", ")
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  s <- attr(x, "structured")
  if (is.null(s)) {
    spicy_abort(
      c(
        "`x` has no structured view attached.",
        "i" = sprintf(
          "Was it built by `%s` (>= %s)?",
          builders[[family[[1L]]]],
          since[[family[[1L]]]]
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (identical(family[[1L]], "spicy_regression_table")) {
    .reg_refuse_cut(x, "as_structured")
  }
  # Version guard, both ways. A NEWER view may carry semantics this
  # spicy does not know. An OLDER one is no longer readable: v3 moved
  # row identity out of the index vectors into the body, so reading a
  # v2 view with v3 code would silently see no reference rows, no
  # fit-stat rows and no indent -- a wrong table rather than a missing
  # feature.
  current <- .spicy_structured_version()
  v <- s$version
  if (!is.numeric(v) || length(v) != 1L || is.na(v)) {
    v <- 1L
  }
  if (v > current) {
    spicy_abort(
      c(
        sprintf(
          "`x` carries structured contract v%d; this spicy reads v%d.",
          as.integer(v),
          current
        ),
        "i" = "Update spicy, or rebuild the table with this version."
      ),
      class = "spicy_invalid_input"
    )
  }
  if (v < current) {
    # One line per contract change the object predates.
    changes <- c(
      if (v < 3L) {
        paste(
          "v3 replaced the row-index components: `reference_rows` and",
          "`reference_models_by_row` by `cell_status`,",
          "`factor_header_rows` / `fit_stat_rows` / `outcome_row` by",
          "`body$.row_role`, `level_rows` by `body$.indent`."
        )
      },
      if (v < 4L) {
        paste(
          "v4 renamed `format_spec$v_digits` of a categorical table",
          "`format_spec$effect_size_digits`, as in the other tables."
        )
      },
      if (v < 5L) {
        paste(
          "v5 added the row role \"added\" (the rows of `add_rows`),",
          "whose cells hold NA and their text in `display_cells`."
        )
      }
    )
    spicy_abort(
      c(
        sprintf(
          "`x` carries structured contract v%d; this spicy reads v%d.",
          as.integer(v),
          current
        ),
        stats::setNames(changes, rep("i", length(changes))),
        "i" = sprintf(
          "Rebuild the table with `%s`.",
          builders[[family[[1L]]]]
        )
      ),
      class = "spicy_structured_version"
    )
  }
  s
}


# ---- print method --------------------------------------------------------

#' Print method for regression tables
#'
#' @description
#' Formats and prints a `spicy_regression_table` object as a styled
#' ASCII table: title banner, spanner row for multi-model tables,
#' decimal-aligned body with factor grouping and reference rows,
#' fit-statistics block, and footer note.
#'
#' @param x A `data.frame` of class `"spicy_regression_table"` as
#'   returned by [table_regression()] with `output = "default"`.
#' @param ... Passed to [spicy_print_table()] (e.g. `padding`, which
#'   overrides the padding the table was built with).
#'
#' @return Invisibly returns `x`.
#'
#' @seealso [table_regression()], [spicy_print_table()]
#' @keywords internal
#' @export
print.spicy_regression_table <- function(x, ...) {
  # In the language the table was built in (`.language_pin()`).
  lang_old <- .language_pin(x)
  on.exit(.language_unpin(lang_old), add = TRUE)
  # A table whose rows were cut draws its rules where its rows now are.
  x <- .reg_cut_rules(x)
  # Build a parallel `display_labels` vector that overrides the body's
  # `colnames()` for the PRINTED header text only. The data.frame
  # itself keeps its deduplicated, model-prefixed column names so the
  # caller (`output = "data.frame"`, `as_structured()`) sees the
  # unambiguous programmatic names. The display vector lifts the bare label
  # (`display_label` field stored on each `col_meta` entry by
  # `build_col_spec()`) — already stripped of both the dedup `.N`
  # suffix AND the `"Model X: "` prefix — so the console shows
  # `B | 95% CI | p | AME | 95% CI | p` rather than
  # `B | 95% CI | p | AME | 95% CI.2 | p.2`.
  struct <- attr(x, "structured")
  display_labels <- if (!is.null(struct) && !is.null(struct$col_meta)) {
    vapply(
      names(x),
      function(nm) {
        .lookup_display_label(nm, struct$col_meta, .reg_stub_header(struct))
      },
      character(1)
    )
  } else {
    names(x)
  }
  # First element of the RAW group_sep_rows attr = the fit-stats
  # boundary (rule drawn before that row). Passing it lets the panel
  # splitter drop blank n / AIC stub rows from continuation panels
  # (single-model tables split by width, e.g. the multinomial
  # columns layout at narrow console widths).
  fit_stats_start <- {
    raw_gs <- as.integer(attr(x, "group_sep_rows") %||% integer(0))
    if (length(raw_gs)) raw_gs[1L] else NULL
  }
  # A model label wider than its columns widens them when the panel still
  # fits the console, and is truncated otherwise (`whole_spanners =
  # "fit"`): the split into panels is the one of the truncated labels.
  dots <- list(...)
  dots$whole_spanners <- dots$whole_spanners %||% "fit"
  # The Outcome row names each model across its columns, as a column
  # group does, and widens none of them on its own.
  shown <- x
  orow <- if (!is.null(struct)) .struct_outcome_row(struct)
  bs <- if (length(orow) == 1L && !.reg_is_cut(x)) {
    .outcome_row_spanner(x, orow)
  }
  if (!is.null(bs)) {
    for (j in unlist(bs$spans)) {
      shown[[j]][[orow]] <- ""
    }
    dots$body_spanners <- list(bs)
  }
  do.call(
    .print_regression_like,
    c(
      list(
        shown,
        display_labels = display_labels,
        fit_stats_start = fit_stats_start
      ),
      dots
    )
  )
  invisible(x)
}

# The Outcome row at `row` of a regression table as the console draws it
# (`body_spanners` of build_ascii_table()): the label of each model over
# the columns of the model, all the columns of a table of one model, with
# no rule under it. NULL when the table has no column group to span.
.outcome_row_spanner <- function(tbl, row) {
  spans <- if (length(attr(tbl, "model_ids", exact = TRUE)) == 1L) {
    list(model = seq_len(ncol(tbl))[-1L])
  } else {
    attr(tbl, "spanners", exact = TRUE)
  }
  if (!length(spans)) {
    return(NULL)
  }
  spans <- lapply(spans, as.integer)
  text <- vapply(spans, function(s) trimws(tbl[[min(s)]][[row]]), "")
  text[is.na(text)] <- ""
  list(row = row, spans = spans, text = text, rule = FALSE)
}

# The console of a regression table and of a stacked table
# (`print.spicy_stack_table()`), from the attributes they share: the rules
# between blocks, the alignment, the column groups, the padding. The
# caller passes the header text of each column and the first fit-statistic
# row, which only a single table has.
.print_regression_like <- function(x, display_labels, fit_stats_start, ...) {
  # Every rule the console draws between blocks: the coefficients /
  # fit-stats divide (`group_sep_rows`) and the rule that opens a
  # subordinate block (`section_sep_rows`), as every rich engine draws
  # them.
  group_sep <- sort(unique(c(
    as.integer(attr(x, "group_sep_rows") %||% integer(0)),
    as.integer(attr(x, "section_sep_rows") %||% integer(0))
  )))
  align <- attr(x, "align") %||% "decimal"

  # The printed cells are the object's own columns. Not `as.data.frame()`,
  # whose method returns the table with its numbers (`output =
  # "data.frame"`), not the strings the console shows.
  body <- x
  class(body) <- "data.frame"
  data_col_idx <- setdiff(seq_along(body), 1L)
  align_center_cols <- if (identical(align, "center")) {
    data_col_idx
  } else {
    integer(0)
  }
  # "decimal" alignment was pre-applied in the renderer (cells are
  # already padded). "right" / "auto" delegate to the print engine
  # defaults. "center" forces center alignment of data columns.
  # `center_headers = TRUE` is the publication convention for
  # coefficient tables: numeric / CI columns get their data right- or
  # decimal-aligned, but the column LABEL ("B", "SE", "95% CI", "p")
  # sits centered above the column content. Matches the look of
  # Stata regress / parameters::model_parameters / modelsummary.
  # Use the call-site `padding` stashed by table_regression() (in
  # the `"padding"` attribute) unless the user overrides via `...`.
  dot_args <- list(...)
  if (is.null(dot_args$padding)) {
    dot_args$padding <- attr(x, "padding") %||% 2L
  }
  # A regression table has no totals row: without this, the printer's
  # fallback would rule off as a total any row whose label holds the
  # word "Total" (a coefficient labeled "Total horsepower").
  if (!"total_row_idx" %in% names(dot_args)) {
    dot_args$total_row_idx <- integer(0)
  }
  # A stack of descriptive tables has no estimate for a column to name.
  qualify <- dot_args$qualify_companions %||% TRUE
  dot_args$qualify_companions <- NULL
  do.call(
    spicy_print_table,
    c(
      list(
        body,
        title = attr(x, "title"),
        note = attr(x, "note"),
        group_sep_rows = group_sep,
        align_center_cols = align_center_cols,
        center_headers = TRUE,
        spanners = attr(x, "spanners"),
        display_labels = display_labels,
        fit_stats_start = fit_stats_start,
        # The one layout where `SE` / `p` / an interval really is the
        # companion of the estimate column on its left, so an orphaned
        # one can name its carrier ("95% CI (B)").
        qualify_companions = qualify
      ),
      dot_args
    )
  )
  invisible(x)
}
