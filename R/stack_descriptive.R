# The descriptive tables as panels of `table_stack()`.
#
# A descriptive table keeps its numbers and re-formats them when it is
# printed; a regression table keeps its cells formatted. The stack lays
# its panels out as regression tables (R/stack_render.R), so each
# descriptive panel is handed to it as an ADAPTER: a frame of the cells
# its console prints, row for row with a typed view whose every cell
# prints, in the rich engines, the string the table prints alone. The
# adapter is built from the table as its print method reads it (its
# display frame, its header, its rules), never from the data again.
#
# Two contracts serve any descriptive family, today the four of
# `.STACK_DESC_FAMILIES`:
#
#   * `.desc_note_parts()` and `.desc_note_record()`: the parts the note
#     of the table is composed of, recorded when it is built, which the
#     stack merges kind by kind (`.stack_note()`), as it merges the notes
#     of regression tables. The note is never split back into sentences.
#   * `.stack_desc_spec()`: the cells, the stub, the header and the rules
#     of the table, as its console prints them. A family that opens to the
#     stack adds its branch there and records its note parts.

# The families whose tables can be panels, beside the regression tables.
.STACK_DESC_FAMILIES <- c(
  "spicy_categorical_table",
  "spicy_categorical_svy_table",
  "spicy_continuous_table",
  "spicy_continuous_svy_table"
)

# The descriptive family of `x` among `.STACK_DESC_FAMILIES`, or NULL.
.stack_desc_family <- function(x) {
  hit <- intersect(.STACK_DESC_FAMILIES, class(x))
  if (length(hit)) hit[[1L]]
}

# ---- The parts of a note ----------------------------------------------------

# The parts of the note of a descriptive table: the arguments of
# `.compose_note()`, each kind a vector of sentences, the abbreviations as
# the items their block is written from, and the adjustment of the
# p-values (`p_adjust`, the `info` of `.desc_apply_p_adjust()`), whose
# sentence is one of `inference`. `.compose_note_parts()` composes the
# note from them, byte for byte the note composed directly.
.desc_note_parts <- function(
  what = NULL,
  missing = NULL,
  inference = NULL,
  definitions = NULL,
  abbreviation_items = NULL,
  add = NULL,
  source = NULL,
  p_adjust = NULL
) {
  list(
    what = what,
    missing = missing,
    inference = inference,
    definitions = definitions,
    abbreviation_items = abbreviation_items,
    add = add,
    source = source,
    p_adjust = if (!is.null(p_adjust) && p_adjust$m > 0L) {
      list(
        method = p_adjust$method,
        m = as.integer(p_adjust$m),
        text = .desc_p_adjust_note(p_adjust),
        # The family of `p_adjust_tables()` when it spans several tables.
        family = if (isTRUE(p_adjust$family$tables > 1L)) p_adjust$family
      )
    }
  )
}

# Records on the table `x` what `table_stack()` merges its note from, as
# `table_regression()` records it: the parts, the note the call typed
# (with its `note_add`), whether the call removed the note, and the
# language the table was built in. The name must not open with "note":
# `attr(x, "note")` matches partially.
.desc_note_record <- function(x, parts, note = NULL, note_add = NULL) {
  attr(x, "spicy_note_parts") <- c(
    parts,
    list(
      typed = if (is.character(note)) {
        paste(c(note[nzchar(note)], note_add), collapse = " ")
      },
      suppressed = isFALSE(note)
    )
  )
  attr(x, "language") <- .spicy_language_code()
  # The rows the table was built with: rows taken out afterwards
  # (`x[-1, ]`) leave the typed view whole, and the stack refuses a table
  # whose rows no longer run with it, as it refuses a regression table.
  attr(x, "spicy_n_rows") <- nrow(x)
  x
}

# The sample-size sentence of each panel that names its groups (`parts`,
# their `size_groups`) under a style that heads the groups with their n
# (`spicy_style(sample_size = "header")`): when a panel of the stack heads
# its columns with exactly those groups and n (`attr(, "header_n")`), the
# panel says "N = 1200." as that table does, the n being in the header. A
# panel whose groups count otherwise keeps them: they are news.
.stack_size_in_header <- function(parts, tables) {
  shown <- Filter(
    length,
    lapply(tables, attr, which = "header_n", exact = TRUE)
  )
  for (k in seq_along(parts)) {
    sg <- parts[[k]]$size_groups
    if (is.null(sg$full) || identical(sg$full, sg$short)) {
      next
    }
    same <- vapply(
      shown,
      function(h) {
        all(names(sg$groups) %in% names(h)) &&
          all(h[names(sg$groups)] == sg$groups)
      },
      logical(1)
    )
    if (any(same)) {
      parts[[k]]$what[parts[[k]]$what == sg$full] <- sg$short
    }
  }
  parts
}

# ---- The panel as its console prints it --------------------------------------

# What the console of a descriptive table prints, read from the table as
# its print method reads it: `cells`, the display frame before its decimal
# alignment; `stub`, the number of label columns (two when a continuous
# table names its groups in a column); `labels` and `spanners`, its
# header (the label of each column, and the groups over their columns);
# `sep_rows`, the rows a rule opens. The style of the table must be in
# force.
.stack_desc_spec <- function(x) {
  s <- attr(x, "structured", exact = TRUE)
  family <- .stack_desc_family(x)
  stub <- 1L
  if (identical(family, "spicy_categorical_table")) {
    cells <- attr(x, "display_df", exact = TRUE)
    hdr <- .categorical_console_header(x, cells)
    sep <- c(.categorical_sep_rows_typed(s), .categorical_total_rows_typed(s))
  } else if (identical(family, "spicy_categorical_svy_table")) {
    cells <- .cat_svy_display_df(x)
    layout <- .cat_svy_header_layout(x)
    labels <- layout$labels(names(cells))
    labels[[1L]] <- spicy_str("header_variable")
    hdr <- ascii_group_header(labels, layout$spanners(names(cells)))
    sep <- .struct_block_sep_rows(list(body = .cat_svy_body_geometry(x)))
  } else {
    cells <- .continuous_display_frame(x)
    ci_level <- attr(x, "ci_level", exact = TRUE) %||% 0.95
    dm <- attr(x, "decimal_mark", exact = TRUE) %||% "."
    es_ci <- isTRUE(attr(x, "show_effect_size_ci", exact = TRUE))
    hdr <- .continuous_console_header(
      cells,
      .continuous_labels(names(cells), ci_level, dm, es_ci = es_ci),
      ci_level,
      dm,
      es_ci = es_ci
    )
    # A table with `by` names the group of each row in a column of its
    # own, and rules off each variable; a one-way table draws no rule.
    if (!is.null(attr(x, "group_var", exact = TRUE))) {
      stub <- 2L
      sep <- .struct_run_sep_rows(s$body$.variable)
    } else {
      sep <- integer(0)
    }
  }
  cells <- as.data.frame(cells, stringsAsFactors = FALSE, check.names = FALSE)
  cells[] <- lapply(cells, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  list(
    cells = cells,
    stub = stub,
    labels = hdr$labels %||% names(cells),
    spanners = hdr$spanners,
    sep_rows = sort(unique(as.integer(sep)))
  )
}

# The adapter of a descriptive table: the frame of the cells its console
# prints, decimal-aligned as it aligns them, with the attributes the
# stack reads from a panel (R/stack_render.R), and a typed view with one
# column per printed column. Each cell of that view prints the string the
# table prints: its number, formatted by the rich engines, when the
# number formats to that string, and the string itself
# (`display_cells`) otherwise -- a label of a group, a merged interval,
# an effect size with its symbol. So every engine shows the cells of the
# table, and the sheet keeps a number wherever its number says it.
#
# With `export = TRUE`, the adapter is that of the cells the table writes
# to a sheet or the clipboard (`.stack_desc_export_cells()`), which differ
# from those it prints: the interval of an association measure in bound
# columns, the levels under a stronger indent.
.stack_desc_adapter <- function(x, export = FALSE) {
  pushed <- .style_restore(x)
  on.exit(.style_end(pushed), add = TRUE)
  spec <- .stack_desc_spec(x)
  s <- attr(x, "structured", exact = TRUE)
  if (export) {
    spec <- .stack_desc_export_cells(x, spec, s)
  }
  cells <- spec$cells
  n <- nrow(cells)
  dm <- attr(x, "decimal_mark", exact = TRUE) %||% "."
  keys <- make.unique(c(.REG_KEY_VARIABLE, names(cells)[-1L]))
  typed_cols <- .struct_value_cols(s$body)
  body <- list()
  body[[.REG_KEY_VARIABLE]] <- cells[[1L]]
  col_meta <- list()
  cell_status <- list()
  for (j in seq_along(cells)[-1L]) {
    key <- keys[[j]]
    src <- names(cells)[[j]]
    typed <- src %in% typed_cols
    num <- if (typed) as.numeric(s$body[[src]]) else rep(NA_real_, n)
    # A column the typed view has not (the groups of a continuous table)
    # holds text: no number, a precision for the writers that ask one.
    meta <- if (typed) s$col_meta[[src]] else list(token = "label")
    meta$precision <- meta$precision %||% 0L
    meta$display_cells <- NULL
    meta$row_fmt <- NULL
    meta$fit_stat_overrides <- NULL
    meta$display_label <- spec$labels[[j]]
    status <- if (typed) s$cell_status[[src]]
    status <- status %||% rep("", n)
    shown <- cells[[j]]
    auto <- vapply(
      seq_len(n),
      function(i) {
        .cell_to_string(
          num[[i]],
          i,
          meta,
          status = status[[i]],
          decimal_mark = dm
        )
      },
      character(1)
    )
    disp <- ifelse(auto == shown, NA_character_, shown)
    if (any(!is.na(disp))) {
      meta$display_cells <- disp
    }
    body[[key]] <- num
    col_meta[[key]] <- meta
    if (any(nzchar(status))) {
      cell_status[[key]] <- status
    }
  }
  for (m in .STRUCT_META_COLS) {
    body[[m]] <- s$body[[m]]
  }
  body <- as.data.frame(body, stringsAsFactors = FALSE, check.names = FALSE)
  body[[".indent"]] <- as.integer(body[[".indent"]])
  struct <- list(
    version = .spicy_structured_version(),
    body = body,
    stars = NULL,
    cell_status = cell_status,
    outcome_labels_by_col = character(0),
    col_meta = col_meta,
    spanners = spec$spanners %||% list(),
    ci_pairs = list(),
    format_spec = s$format_spec
  )
  # The cells of the console, aligned as the table aligns them: the
  # numbers on their decimal mark, the label columns as they are.
  shown <- cells
  names(shown) <- keys
  align <- attr(x, "align", exact = TRUE) %||% "decimal"
  if (identical(align, "decimal")) {
    for (j in setdiff(seq_along(shown), seq_len(spec$stub))) {
      shown[[j]] <- decimal_align_strings(shown[[j]], decimal_mark = dm)
    }
  }
  for (a in c("language", "spicy_note_parts", "style_fmt", "title")) {
    attr(shown, a) <- attr(x, a, exact = TRUE)
  }
  attr(shown, "structured") <- struct
  attr(shown, "spanners") <- spec$spanners
  attr(shown, "group_sep_rows") <- spec$sep_rows
  attr(shown, "align") <- align
  attr(shown, "decimal_mark") <- dm
  attr(shown, "padding") <- 2L
  attr(shown, "spicy_stub_cols") <- seq_len(spec$stub)
  attr(shown, "spicy_xl_halign") <- .stack_desc_xl_halign(
    x,
    names(cells),
    spec$stub,
    align
  )
  # The columns whose empty cells keep the format of the column:
  # `table_categorical()` formats its counts and percentages over the
  # whole body, every other column cell by cell.
  attr(shown, "spicy_xl_ranged") <- if (
    identical(.stack_desc_family(x), "spicy_categorical_table")
  ) {
    vapply(
      names(cells),
      function(k) isTRUE(s$col_meta[[k]]$token %in% c("n", "pct")),
      logical(1),
      USE.NAMES = FALSE
    )
  } else {
    logical(length(cells))
  }
  shown
}

# The horizontal alignment of each column of a descriptive table in its
# own sheet, by the rule of its writer: `table_categorical()` puts the
# label column left and the others right (centered under `align =
# "center"`); `export_desc_table()`, the writer of the other families,
# puts the label columns left and, under `align = "decimal"`, the counts
# and the p-value right and the rest centered
# (`.continuous_right_cols()`).
.stack_desc_xl_halign <- function(x, keys, stub, align) {
  out <- rep("left", length(keys))
  num <- setdiff(seq_along(keys), seq_len(stub))
  if (identical(.stack_desc_family(x), "spicy_categorical_table")) {
    out[num] <- if (identical(align, "center")) "center" else "right"
  } else if (identical(align, "decimal")) {
    out[num] <- "center"
    out[intersect(num, .continuous_right_cols(keys))] <- "right"
  } else {
    out[num] <- align
  }
  out
}

# Excel, after the writer of the stack: each cell of a descriptive panel
# takes the alignment its table gives it alone, and a cell that holds no
# number (empty, or text) the General format, as the table leaves it.
# `body_first_row` is the sheet row of the first row of the body.
.stack_desc_excel_cells <- function(wb, sheet, rendered, body_first_row) {
  for (p in attr(rendered, "spicy_xl_panels", exact = TRUE)) {
    rows <- body_first_row + p$rows - 1L
    w <- length(p$halign)
    for (a in unique(p$halign)) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        sheet = sheet,
        dims = openxlsx2::wb_dims(rows = rows, cols = which(p$halign == a)),
        horizontal = a
      )
    }
    if (w < 2L) {
      # Unreachable: a descriptive panel always has its label column and
      # at least one statistic column (`show_columns` cannot be empty).
      next # nocov
    }
    cells <- openxlsx2::wb_to_df(
      wb,
      sheet = sheet,
      dims = openxlsx2::wb_dims(rows = rows, cols = seq_len(w)),
      col_names = FALSE,
      keep_attributes = TRUE,
      skip_empty_rows = FALSE,
      skip_empty_cols = FALSE
    )
    tt <- as.matrix(attr(cells, "tt"))
    for (j in 2:w) {
      general <- if (isTRUE(p$ranged[[j]])) {
        which(!is.na(tt[, j]) & tt[, j] != 1)
      } else {
        which(is.na(tt[, j]) | tt[, j] != 1)
      }
      for (r in split(general, cumsum(c(1L, diff(general) != 1L)))) {
        if (length(r)) {
          wb <- openxlsx2::wb_add_numfmt(
            wb,
            sheet = sheet,
            dims = openxlsx2::wb_dims(rows = rows[r], cols = j),
            numfmt = 0
          )
        }
      }
    }
  }
  wb
}

# The cells a descriptive table writes to a sheet or the clipboard, from
# the cells `spec` it prints: an association measure printed with its
# interval ("0.01 [0.00, 0.07]") is written as three columns, the measure
# and its bounds, as the table writes them alone; and the levels of a
# variable take the stronger indent of those outputs
# (`indent_text_excel_clipboard`, six no-break spaces), which a sheet
# keeps where it trims spaces.
.stack_desc_export_cells <- function(x, spec, s) {
  cells <- spec$cells
  labels <- spec$labels
  dm <- attr(x, "decimal_mark", exact = TRUE) %||% "."
  bounds <- c(.CAT_KEY_CI_LL, .CAT_KEY_CI_UL)
  typed_cols <- .struct_value_cols(s$body)
  if (
    .stack_desc_family(x) == "spicy_categorical_table" &&
      all(bounds %in% typed_cols)
  ) {
    measure <- typed_cols[[match(bounds[[1L]], typed_cols) - 1L]]
    at <- match(measure, names(cells))
    if (!is.na(at)) {
      n <- nrow(cells)
      status <- s$cell_status
      shown <- lapply(c(measure, bounds), function(key) {
        meta <- s$col_meta[[key]]
        st <- status[[key]] %||% rep("", n)
        vapply(
          seq_len(n),
          function(i) {
            .cell_to_string(
              as.numeric(s$body[[key]][[i]]),
              i,
              meta,
              status = st[[i]],
              decimal_mark = dm
            )
          },
          character(1)
        )
      })
      names(shown) <- c(measure, bounds)
      keep <- seq_along(cells)
      cells <- c(
        cells[keep[keep < at]],
        shown,
        cells[keep[keep > at]]
      )
      cells <- as.data.frame(
        cells,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      labels <- c(
        labels[keep[keep < at]],
        labels[[at]],
        vapply(bounds, function(b) s$col_meta[[b]]$display_label, ""),
        labels[keep[keep > at]]
      )
      # The column groups after the measure move by the two bounds.
      spec$spanners <- lapply(spec$spanners, function(idx) {
        idx <- as.integer(idx)
        ifelse(idx > at, idx + 2L, idx)
      })
    }
  }
  # The levels, under the stronger indent of the sheet and the clipboard.
  base <- attr(x, "indent_text", exact = TRUE) %||% "  "
  rows <- .struct_indent_rows(s)
  rows <- rows[startsWith(cells[[1L]][rows], base)]
  cells[[1L]] <- make_stronger_indent(
    cells[[1L]],
    base,
    strrep(intToUtf8(0xA0L), 6L),
    rows
  )
  spec$cells <- cells
  spec$labels <- labels
  spec
}

# The panels as the stack lays them out: a descriptive table by its
# adapter, a regression table as it is. `export`: the adapters of the
# cells written to a sheet or the clipboard.
.stack_layout_panels <- function(tables, export = FALSE) {
  lapply(tables, function(t) {
    if (is.null(.stack_desc_family(t))) {
      t
    } else {
      .stack_desc_adapter(t, export = export)
    }
  })
}

# The label columns every panel has (`spicy_stub_cols`): the label column,
# and the column of the groups when every panel has one at that place.
.stack_stub_cols <- function(panels) {
  Reduce(
    intersect,
    lapply(panels, function(p) attr(p, "spicy_stub_cols", exact = TRUE) %||% 1L)
  )
}

# The cells of the label columns beyond the first (the groups of a
# continuous table), left-aligned in the rich engines as the table alone
# aligns them: per panel, the rows of its own header and of its body.
.stack_stub_cells <- function(tables, start, n_hdr, panel_rows) {
  out <- list()
  for (k in seq_along(tables)) {
    stub <- attr(tables[[k]], "spicy_stub_cols", exact = TRUE) %||% 1L
    if (length(stub) > 1L) {
      out[[length(out) + 1L]] <- list(
        rows = c(start[[k]] + seq_len(n_hdr[[k]]), panel_rows[[k]]),
        cols = as.integer(stub[-1L])
      )
    }
  }
  out
}

# The cells of those columns as formatted, before the padding that lines
# up the decimals of a column: a group label is text, which the table
# alone writes unpadded.
.stack_stub_keep <- function(padded, plain, rendered) {
  for (sc in attr(rendered, "spicy_stub_cells", exact = TRUE)) {
    for (j in sc$cols) {
      padded[[j]][sc$rows] <- plain[[j]][sc$rows]
    }
  }
  padded
}

# Left-aligns those cells in the object of a rich engine. A column every
# panel holds as a label column is left-aligned whole, its header
# included, as the table alone does it (`spicy_stub_cols`); otherwise
# only the cells of the panels that hold it.
.stack_stub_align <- function(obj, rendered, engine) {
  cells <- attr(rendered, "spicy_stub_cells", exact = TRUE)
  if (!length(cells)) {
    return(obj)
  }
  whole <- as.integer(attr(rendered, "spicy_stub_cols", exact = TRUE))[-1L]
  if (identical(engine, "tinytable")) {
    for (sc in cells) {
      obj <- tinytable::style_tt(obj, i = sc$rows, j = sc$cols, align = "l")
    }
    if (length(whole)) {
      obj <- tinytable::style_tt(obj, i = 0L, j = whole, align = "l")
    }
  } else if (identical(engine, "gt")) {
    ids <- names(obj[["_data"]])
    if (length(whole)) {
      obj <- gt::cols_align(obj, align = "left", columns = ids[whole])
    } else {
      for (sc in cells) {
        obj <- gt::tab_style(
          obj,
          style = gt::cell_text(align = "left"),
          locations = gt::cells_body(columns = ids[sc$cols], rows = sc$rows)
        )
      }
    }
  } else if (identical(engine, "flextable")) {
    for (sc in cells) {
      obj <- flextable::align(
        obj,
        i = sc$rows,
        j = sc$cols,
        part = "body",
        align = "left"
      )
    }
    if (length(whole)) {
      obj <- flextable::align(obj, j = whole, part = "header", align = "left")
    }
  }
  obj
}

# ---- Checks -------------------------------------------------------------------

# A descriptive table that can be a panel: rows to show, and the record of
# what the merge needs (its typed view, the parts of its note, its
# language), which a table built by an older spicy lacks. `k` is its
# place among the tables.
.stack_check_desc_panel <- function(x, k, family, call = rlang::caller_env()) {
  if (nrow(x) == 0L) {
    spicy_abort(
      sprintf("Table %d has no rows to show.", k),
      class = "spicy_empty_table",
      call = call
    )
  }
  if (
    is.null(attr(x, "structured", exact = TRUE)) ||
      is.null(attr(x, "spicy_note_parts", exact = TRUE)) ||
      is.null(attr(x, "language", exact = TRUE)) ||
      is.null(attr(x, "spicy_n_rows", exact = TRUE))
  ) {
    spicy_abort(
      c(
        sprintf(
          "Table %d was built by an older spicy, which records too little to stack it.",
          k
        ),
        "i" = sprintf(
          "Rebuild it with `%s`.",
          .STRUCTURED_TABLE_BUILDERS[[family]]
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  # Rows taken out of (or added to) the table after it was built: the
  # message of a regression table, the advice of its family.
  if (!identical(nrow(x), attr(x, "spicy_n_rows", exact = TRUE))) {
    spicy_abort(
      c(
        sprintf("Table %d was modified after it was built.", k),
        "i" = sprintf(
          "Rebuild it with `%s`, choosing its variables with `select`.",
          .STRUCTURED_TABLE_BUILDERS[[family]]
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(NULL)
}

# One kind of table per stack: regression tables, or descriptive tables.
# A descriptive panel under a regression panel would share no column and
# no sentence of its note with it.
.stack_check_kinds <- function(tables, call = rlang::caller_env()) {
  desc <- vapply(tables, function(t) !is.null(.stack_desc_family(t)), NA)
  if (!any(desc) || all(desc)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "Table %d is a descriptive table and table %d a regression table: a stack holds tables of one kind.",
        which(desc)[[1L]],
        which(!desc)[[1L]]
      ),
      "i" = "Stack the descriptive tables together and the regression tables together."
    ),
    class = "spicy_stack_mismatch",
    call = call
  )
}

# ---- The note -----------------------------------------------------------------

# The adjustment of the p-values of descriptive panels, its family each
# panel: when every panel that brings its own sentences adjusted its
# p-values by one method, the sentence of each ("Adjusted for 2 tests
# (Holm method).", whose subject is the test sentence before it) is
# replaced by one sentence for the stack, which says that each panel is a
# family ("P-values adjusted within each panel for 2 tests (Holm
# method)."). Otherwise each panel keeps its own sentence, which the merge
# opens with the labels of its panels. `auto` flags the panels whose note
# is built from its parts.
.stack_desc_p_adjust <- function(parts, auto) {
  adj <- lapply(parts, function(p) p$p_adjust)
  has <- auto & !vapply(adj, is.null, logical(1))
  # A panel adjusted with other tables by `p_adjust_tables()` is no family
  # of its own: its sentence says the family that spans the tables,
  # "P-values adjusted for 5 tests across 2 tables (Holm method).", once
  # for the panels of the same family.
  fam <- has & !vapply(adj, function(a) is.null(a$family), logical(1))
  for (j in which(fam)) {
    inf <- parts[[j]]$inference
    parts[[j]]$inference[inf %in% adj[[j]]$text] <- .p_family_sentence(
      "note_p_adjusted_family",
      adj[[j]]$family,
      adj[[j]]$method
    )
  }
  has <- has & !fam
  method <- unique(vapply(adj[has], function(a) a$method, character(1)))
  if (any(fam) || sum(has) < 2L || !all(has[auto]) || length(method) != 1L) {
    # Each panel keeps its sentence, behind its label. Alone, the table
    # opens it after the sentence of its test ("Adjusted for 2 tests"),
    # which the label now separates from it: it takes its subject, in the
    # words of the regression tables ("P-values adjusted for 2 tests").
    for (j in which(has)) {
      inf <- parts[[j]]$inference
      parts[[j]]$inference[inf %in% adj[[j]]$text] <- .p_adjust_sentence(
        adj[[j]]$method,
        adj[[j]]$m
      )
    }
    return(parts)
  }
  whole <- .stack_p_adjust_sentence(
    method,
    vapply(adj[has], function(a) a$m, integer(1))
  )
  for (j in which(has)) {
    inf <- parts[[j]]$inference
    parts[[j]]$inference[inf %in% adj[[j]]$text] <- whole
  }
  parts
}

# The sentence of an adjustment within each panel, `m` the size of the
# family of each panel, in the order of the panels.
.stack_p_adjust_sentence <- function(method, m) {
  method_name <- .p_adjust_method_name(method)
  if (all(m == 1L)) {
    return(spicy_fmt("note_p_adjusted_per_panel_one", method_name))
  }
  if (length(unique(m)) == 1L) {
    return(spicy_fmt(
      "note_p_adjusted_per_panel",
      as.character(m[[1L]]),
      method_name
    ))
  }
  spicy_fmt(
    "note_p_adjusted_per_panel_unequal",
    method_name,
    .join_and(as.character(m))
  )
}

# ---- Machine outputs ----------------------------------------------------------

# The `output = "long"` frame of a descriptive table, from the object the
# call returned: the compute frame in the vocabulary of its family, as the
# same call with `output = "long"` returns it, its note aside.
.stack_desc_long <- function(x) {
  family <- .stack_desc_family(x)
  s <- attr(x, "structured", exact = TRUE)
  out <- switch(
    family,
    spicy_categorical_table = {
      long <- attr(x, "long_data", exact = TRUE)
      if (is.null(attr(x, "group_var", exact = TRUE))) {
        long
      } else {
        measure <- names(s$col_meta)[vapply(
          s$col_meta,
          function(m) identical(m$token, "assoc"),
          logical(1)
        )]
        .categorical_publish_long(
          long,
          measure_col = if (length(measure)) measure[[1L]],
          assoc_ci = .CAT_KEY_CI_LL %in% names(x)
        )
      }
    },
    spicy_categorical_svy_table = .cat_svy_publish_long(x),
    {
      # The group of the missing `by` values, by its role in the typed
      # view.
      missing <- s$body$.level[s$body$.row_role %in% "missing"]
      frame <- as.data.frame(
        stats::setNames(as.list(x), names(x)),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      .continuous_publish_long(
        frame,
        if (length(missing)) missing[[1L]] else NA_character_,
        effect_size = identical(family, "spicy_continuous_table")
      )
    }
  )
  attributes(out) <- attributes(out)[c("names", "row.names", "class")]
  out
}

# The `fun` method ("tidy", "glance") of a panel: the method of its
# family for a descriptive table, the regression method otherwise (a
# regression table, or the rows of models side by side that
# `.stack_machine()` hands over without a class).
.stack_panel_method <- function(fun) {
  function(p) {
    family <- .stack_desc_family(p)
    f <- get(
      paste0(fun, ".", family %||% "spicy_regression_table"),
      mode = "function"
    )
    f(p)
  }
}
