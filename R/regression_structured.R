# Structured (typed) view of the regression body.
#
# Layer 3.5: produces a numeric body that parallels the character body
# returned by render_regression_table(). Engines (Excel, gt, tinytable,
# flextable) consume this structured view directly instead of re-
# parsing the character body. This eliminates the duplicated
# string-to-numeric round-trip and gives each engine clean access to
# raw values + per-cell markers + format spec.
#
# The structured body is attached to render_regression_table()'s
# return value as `attr(body, "structured")`. The character body
# (primary return) is unchanged for backward compatibility with
# print() / clipboard / current test snapshots.
#
# The DESCRIPTIVE families (table_categorical / table_continuous /
# table_continuous_lm) attach the same view under the same attribute,
# built by R/tables_structured.R. The schema below is normative for
# them too; only the `token` vocabulary and the set of row roles a
# family emits differ.
#
# Schema:
#
#   structured = list(
#     version = integer(),          # contract version (see
#                                   #   .spicy_structured_version()).
#     body = data.frame(...),       # numeric body, CI pre-split (LL/UL),
#                                   #   followed by the four dot-prefixed
#                                   #   IDENTITY columns (v3):
#                                   #  .variable chr source variable, or
#                                   #                the fit-stat token
#                                   #  .level    chr factor level, or
#                                   #                the category of a
#                                   #                multinomial row (NA
#                                   #                outside a factor)
#                                   #  .row_role chr "coef" |
#                                   #                "factor_header" |
#                                   #                "level" |
#                                   #                "reference" |
#                                   #                "fit_stat" |
#                                   #                "outcome" | "vc" |
#                                   #                "added" (a row of
#                                   #                `add_rows`, v5) |
#                                   #                "below_se" |
#                                   #                "below_ci" (the SE
#                                   #                or interval under
#                                   #                an estimate, v5) |
#                                   #                "summary" | "group" |
#                                   #                "missing" | "none" |
#                                   #                "total" (the last
#                                   #                five are emitted by
#                                   #                the descriptive
#                                   #                families)
#                                   #  .indent   int display indent (0/1)
#                                   #
#                                   # The identity of a row is DATA, filled
#                                   # at construction from the long frame
#                                   # (factor_term / factor_level / term /
#                                   # estimate_type / is_reference), never
#                                   # re-parsed from the displayed string.
#                                   # They sit AFTER the value columns so
#                                   # `body[[1L]]` is still `Variable` and
#                                   # every column index in `spanners` /
#                                   # `ci_pairs` keeps pointing at the same
#                                   # value column. Use
#                                   # `.struct_value_cols()` to iterate the
#                                   # value columns only.
#
#     cell_status = list(           # per-CELL semantics, keyed by
#                                   #   structured col name, one character
#                                   #   vector of nrow(body) per column
#                                   #   that needs one:
#                                   #     ""          nothing special
#                                   #     "reference" reference level of a
#                                   #                 factor IN THIS BLOCK
#                                   #                 (display en-dash)
#                                   #     "undefined" the statistic applies
#                                   #                 to the row but no
#                                   #                 number expresses it
#                                   #                 (display en-dash)
#                                   #   A cell with no status whose value
#                                   #   is NA is ABSENT (display blank).
#                                   #   Columns with no marked cell are
#                                   #   left out entirely.
#
#     col_meta = list(              # per-column metadata, keyed by
#                                   # structured body col name
#       <col_name> = list(
#         token = "b" | "se" | "ci_low" | "ci_high" | "p" | "stat" |
#                 "df" | "beta" | "ame" | "partial_f2" |
#                 "partial_eta2" | "partial_omega2" | "partial_chi2" |
#                 "partial_f" | "ame_se" | "ame_p" | "fit_stat_<key>",
#         model_id = chr,
#         precision = int,          # decimals (0L for nobs, etc.)
#         p_style = NULL | "apa",   # APA = drop leading zero
#         threshold = NULL | num,   # for p columns, "<X" display
#                                   # below this value
#         ci_pair = NULL | chr,     # for ci_low/ci_high: the paired
#                                   # col name (so engines can rebuild
#                                   # the "[L, U]" spanner)
#         ci_role = NULL | "LL" | "UL",
#         ci_label = NULL | chr,    # e.g., "95% CI" for spanner
#         fit_stat = NULL | chr,    # for fit-stat cols, the token
#                                   # ("nobs", "r2", etc.)
#         value_range = NULL | num(2), # bounds a `p_style = "apa"`
#                                   # column is validated against;
#                                   # default c(0, 1). Signed
#                                   # association measures declare
#                                   # c(-1, 1).
#         level = NULL | chr,       # descriptive: the `by` level a
#                                   # per-level column reports.
#         group = NULL | chr,       # descriptive: the `by` group a
#                                   # per-group column belongs to.
#         total = NULL | TRUE,      # descriptive: the column belongs
#                                   # to the MARGIN group. A flag, not
#                                   # a label match: "Total" is a
#                                   # display string, and its key can
#                                   # be "Total_1".
#         display_cells = NULL | chr  # per-cell display override, len
#                                   # nrow(body), NA where the numeric
#                                   # value formats normally. Carries
#                                   # composite cells no single number
#                                   # can express -- today the
#                                   # "events/total" counts of the
#                                   # `n_events` token, a change test
#                                   # with its df, "12.38 (1, 29)", a
#                                   # partial chi-square or partial F
#                                   # with its df, "18.08 (1, 28)" --
#                                   # and, in the
#                                   # continuous tables, the cells of a
#                                   # variable a named `digits` gives
#                                   # decimals other than `precision`.
#                                   # Any engine that renders strings
#                                   # MUST prefer it.
#         p_adjust = NULL | chr,    # token "p" under `p_adjust` (in a
#         p_adjust_m = NULL | int,  # regression, "p_adj" when shown;
#                                   # m per model): the method, the number
#         p_unadjusted = NULL | num # of tests adjusted together, and
#                                   # the raw p of each cell (len
#                                   # nrow(body)); the cells hold the
#                                   # adjusted values.
#         test_type = NULL | chr    # categorical / multiresponse, token
#                                   # "p": the test of each cell (len
#                                   # nrow(body), NA where the cell holds
#                                   # no p): "chi_squared",
#                                   # "n1_chi_squared", "fisher_exact",
#                                   # "fisher_midp", "fisher_exact_mc".
#         in_cell = NULL | list(    # regression, an estimate whose cell
#           label, name,            # holds its SE or interval
#           se = NULL | chr,        # (`se_layout`, `ci_layout =
#           ci = NULL | chr(2),     # "inline"`): the header and name of
#           se_brackets, brackets,  # the cell, the columns it takes
#           sep                     # (which stay numbers here) and the
#         )                         # delimiters of the style.
#         below = NULL | list(      # regression, an estimate whose SE or
#           se = NULL | chr,        # interval the rows below it print
#           ci = NULL | chr(2),     # (`se_layout`, `ci_layout =
#           se_brackets, brackets,  # "below"`): the columns (numbers
#           sep                     # here) and the delimiters.
#         )
#       ),
#       ...
#     ),
#
#     stars = NULL | list(          # significance markers (NULL when
#                                   #   `stars = FALSE`)
#       thresholds = c("***" = .001, ...),  # symbol -> p cutoff
#       markers = list(<col_name> = chr)    # per-cell marker, "" where
#                                           #   none, only for the
#                                           #   p-bearing columns that
#                                           #   carry stars
#     ),
#
#     spanners = list(              # model-level groupings on
#                                   #   structured columns (multi-model)
#       <model_label> = integer()
#     ),
#     ci_pairs = list(              # CI pairs in structured cols
#       list(label = "95% CI", cols = c(ll_idx, ul_idx)),
#       ...                         # under `ci_layout = "joined"`, also
#                                   # layout = "joined", name = the one
#                                   # column the engines lay out ("95%
#                                   # CI", the console's), brackets =
#                                   # chr(2) and sep = chr(1) of the
#                                   # style. The bounds stay numbers.
#                                   # Under `ci_layout = "inline"`,
#                                   # layout = "inline" and anchor = the
#                                   # estimate's column, whose cell
#                                   # holds the interval (its `in_cell`).
#                                   # Under "below", layout = "below"
#                                   # and anchor = the estimate's column
#                                   # (its `below`).
#     ),
#
#     format_spec = list(           # global format defaults
#       decimal_mark = "." | ",",
#       digits = int,
#       p_digits = int,
#       effect_size_digits = int,
#       fit_digits = int,
#       ic_digits = int,
#       p_style = "apa" | "standard",
#       p_threshold = num,          # 10^(-p_digits)
#       ci_level = num
#     )
#   )
#

# Version of the structured contract produced by this spicy.
#   1: initial typed view (implicit -- views built before the field
#      existed carry no `version` at all).
#   2: `col_meta$display_cells` per-cell overrides, `stars`, the fixest
#      "Fixed effects:" block registered in `factor_header_rows` /
#      `level_rows`.
#   3: row identity moves from index vectors into body COLUMNS
#      (`.variable`, `.level`, `.row_role`, `.indent`) and cell
#      semantics into `cell_status`. The five v2 index vectors
#      (`reference_rows`, `factor_header_rows`, `fit_stat_rows`,
#      `level_rows`, `outcome_row`) and `reference_models_by_row` are
#      REMOVED, not derived: row indices are the structure that
#      corrupts as soon as two bodies are stacked or merged, and the
#      per-row reference flag was overwriting cells of estimate blocks
#      that have no per-level reference at all. A v2 object is refused
#      by `as_structured()` rather than read as if it were a v3.
#   4: `format_spec$v_digits` of the categorical view is renamed
#      `effect_size_digits`, the key every other family already used
#      (`v_digits` became `effect_size_digits` in table_categorical(),
#      spicy 0.14.0). A renamed component is a contract change, as the
#      removed index vectors of v3 were: a v3 object is refused.
#   5: the row role "added", the rows `add_rows` gives a regression
#      table: their cells hold NA and their text in `display_cells`. A
#      reader of v4 would take those cells for absent: a v4 object is
#      refused. The roles "below_se" and "below_ci" (`se_layout` /
#      `ci_layout = "below"`) enter the same version: rows whose cells
#      hold NA, the statistics printed from the row above.
.spicy_structured_version <- function() 5L

# The dot-prefixed identity columns of the v3 body, in emission order.
# They are appended AFTER the value columns so every existing column
# index (spanners, ci_pairs, engine loops) keeps its meaning.
.STRUCT_META_COLS <- c(".variable", ".level", ".row_role", ".indent")

# The label column's KEY. It is a rendering contract -- the flextable
# `col_key`, the gt column id, the `col_meta` index, the first column of
# every `as_structured()` body -- and it is the only value column key
# that carries no `col_meta` entry, because it holds no statistic. Its
# HEADER is `header_variable`, resolved at render time.
#
# Every table class shares the string. Four file sets name it for
# themselves (this one, `.CAT_KEY_VARIABLE`, `.CON_KEY_VARIABLE`,
# `.LM_KEY_VARIABLE`), and the survey twins, `table_outcome()` and
# `table_multiresponse()` reuse one of them; the two `.struct_*` helpers
# just below serve every class, and read this one.
.REG_KEY_VARIABLE <- "Variable"

# The header of the label column, for every engine: the key of the
# registry the structured body names in `stub_label` ("row_outcome" for a
# table of outcomes, whose rows are its outcomes), else
# `header_variable`. Resolved at render time, as the other headers.
.reg_stub_header <- function(struct) {
  spicy_str(struct$stub_label %||% "header_variable")
}

# The two interval bounds. `.REG_CI_ROLE_*` is the `col_meta$ci_role`
# TOKEN -- read back by `as_structured()`'s pair builder and by
# `inline()` to find the two halves of an interval -- and it doubles as
# the suffix of the sub-column NAME that `.reg_ci_sub_name()` builds
# ("95% CI: LL"), which is part of the `as_structured()` contract.
# Neither is ever translated; the bound a reader sees comes from
# `header_ci_ll` / `header_ci_ul`.
.REG_CI_ROLE_LL <- "LL"
.REG_CI_ROLE_UL <- "UL"

# Sub-column name of one interval bound in the typed body. FROZEN: user
# code indexes `col_meta` and the string body by it, and the char-body
# reader reconstructs it to find the interval's shared display label.
.reg_ci_sub_name <- function(col_name, role) {
  paste0(col_name, ": ", role)
}

# Sub-column names of the df of a term-level test in the typed body: the
# term's ("F: df"), then the residual df of an F ("F: residual df").
# FROZEN, as the interval bounds are: user code indexes the body by them,
# and `.reg_engine_view()` finds the df of a statistic column by them.
.reg_df_sub_names <- function(col_name) {
  paste0(col_name, c(": df", ": residual df"))
}

# The statistic columns of the term-level tests (partial chi-square,
# partial F) of a typed view: the columns whose df columns follow them.
.reg_test_stat_cols <- function(col_meta) {
  nm <- names(col_meta)
  df_cols <- nm[vapply(col_meta, function(m) isTRUE(m$is_df), logical(1))]
  nm[vapply(nm, function(k) .reg_df_sub_names(k)[[1L]] %in% df_cols, TRUE)]
}

# The df of the term-level test in column `nm` of a typed body, on row
# `i`: the term's, then the residual df of an F, the missing ones left
# out (a chi-square has no residual df).
.reg_test_df <- function(body, nm, i) {
  cols <- intersect(.reg_df_sub_names(nm), names(body))
  df <- vapply(cols, function(k) body[[k]][[i]], numeric(1))
  unname(df[!is.na(df)])
}

# The row roles a v3 body may carry. Regression roles first, then the
# five the descriptive tables add (R/tables_structured.R). The
# vocabulary is EXTENDED, never re-worded: a role says what a row IS,
# so it is the key a consumer matches on -- never the displayed label,
# which is a display string ("(Missing)", translatable, relabeled
# through `options(spicy.labels)`) and can change without the row
# changing.
#   summary  a row that summarizes one variable with no sub-key (a
#            continuous variable, a modeled outcome).
#   group    a row keyed by one level of the `by` variable.
#   missing  a row keyed by the MISSING value -- the "(Missing)"
#            category of a categorical table, the missing-`by` group
#            of a continuous one. Takes precedence over `level` /
#            `group`: what the row is, is the missing key.
#   none     the respondents of the base of a multiple-response table
#            who chose no item.
#   total    the Total row that closes a block of a categorical table
#            under `total_row = TRUE`, its label the margin's.
#   header   a row of column headers inside the body of a stacked table
#            (R/stack_render.R), the header of a panel. Never present in
#            the view of a table, which `as_structured()` returns.
#   added    a row `add_rows` gives a regression table, above its fit
#            statistics: its cells are text, in `display_cells` (v5).
#   below_se, below_ci
#            a row under an estimate, for its SE or its interval
#            (`se_layout` / `ci_layout = "below"`): the identity of the
#            estimate's row, an empty label, NA cells; the estimate's
#            `col_meta` names the columns it prints (`below`, v5).
.STRUCT_ROW_ROLES <- c(
  "coef",
  "factor_header",
  "level",
  "reference",
  "fit_stat",
  "outcome",
  "vc",
  "summary",
  "group",
  "missing",
  "none",
  "total",
  "header",
  "added",
  "below_se",
  "below_ci"
)

# Value (displayable) columns of a structured body: everything but the
# `Variable` label and the dot-prefixed identity columns. Every consumer
# that iterates "the numeric columns" goes through this, so adding an
# identity column never has to be reflected in a loop bound again.
.struct_value_cols <- function(body) {
  setdiff(names(body), c(.REG_KEY_VARIABLE, .STRUCT_META_COLS))
}

# The body as engines lay it out: the label column plus the value
# columns, identity columns dropped.
.struct_display_body <- function(body) {
  body[, c(.REG_KEY_VARIABLE, .struct_value_cols(body)), drop = FALSE]
}

# The rows whose label is displayed indented (factor levels, the rows of
# a subordinate block, the absorbed factors of a fixed-effects
# disclosure) are those of .struct_indent_rows() (R/tables_structured.R),
# shared with the descriptive tables.

# Row index of the optional multi-DV outcome row (integer(0) if none).
# Replaces the v2 `outcome_row` component.
.struct_outcome_row <- function(struct) {
  role <- struct$body[[".row_role"]]
  if (is.null(role)) {
    return(integer(0)) # nocov -- v3 bodies always carry the column
  }
  which(role == "outcome")
}

# The cells of the Outcome row that the rich engines merge, in the columns
# of the engine view (`.reg_engine_view()`): for each model, from the
# column of its label to its last column (every column of a table of one
# model), as the console spans them. A stacked table carries those of its
# panels (`outcome_spans`, R/stack_render.R).
.reg_outcome_spans <- function(rendered) {
  stacked <- attr(rendered, "outcome_spans", exact = TRUE)
  if (!is.null(stacked)) {
    return(stacked)
  }
  struct <- .reg_engine_view(attr(rendered, "structured", exact = TRUE))
  row <- .struct_outcome_row(struct)
  if (length(row) != 1L) {
    return(list())
  }
  cols <- names(.struct_display_body(struct$body))
  # The engines get a table before its `model_ids` are set: there a table
  # of one model is the one without model spanners.
  ids <- attr(rendered, "model_ids", exact = TRUE)
  one <- if (is.null(ids)) !length(struct$spanners) else length(ids) == 1L
  ranges <- if (one) {
    list(seq_along(cols)[-1L])
  } else {
    struct$spanners
  }
  lab <- struct$outcome_labels_by_col
  at <- match(names(lab)[nzchar(lab)], cols)
  out <- list()
  for (r in ranges) {
    first <- at[at %in% r]
    if (length(first) && max(r) > first[[1L]]) {
      out[[length(out) + 1L]] <- list(row = row, cols = first[[1L]]:max(r))
    }
  }
  out
}

# Per-cell status of column `col_name` (character vector of nrow(body),
# "" where the cell carries no special semantics).
.struct_cell_status <- function(struct, col_name) {
  st <- struct$cell_status[[col_name]]
  if (is.null(st)) {
    return(rep("", nrow(struct$body)))
  }
  st
}

# Turn a per-row map of named cell overrides into per-column vectors of
# length `n_rows`. Columns with no override anywhere are dropped, so the
# contract stays free of empty vectors.
.collect_cell_overrides <- function(by_row, col_names, n_rows, empty) {
  touched <- unique(unlist(lapply(by_row, names), use.names = FALSE))
  touched <- intersect(col_names, touched)
  if (length(touched) == 0L) {
    return(list())
  }
  out <- list()
  for (col_name in touched) {
    vec <- rep(empty, n_rows)
    for (row_key in names(by_row)) {
      vals <- by_row[[row_key]]
      if (col_name %in% names(vals)) {
        vec[as.integer(row_key)] <- vals[[col_name]]
      }
    }
    out[[col_name]] <- vec
  }
  out
}

# Record `p_adjust` in the typed view as the descriptive tables do
# (`.struct_attach_p_adjust()`): on the `col_meta` of each column that
# holds the adjusted p-values -- `p`, or `p_adj` when the table shows it
# beside the raw `p` -- the method (`p_adjust`), the number of tests its
# model adjusted together (`p_adjust_m`, from `m_by_model`, named by
# model id) and the raw p-value of each body row (`p_unadjusted`, NA
# where the cell holds none). The raw values are read from `coefs`, the
# aligned coefficients the body was built from, by model and term.
.reg_struct_attach_p_adjust <- function(
  structured,
  coefs,
  method,
  m_by_model,
  show_columns
) {
  if (identical(method, "none") || is.null(structured)) {
    # The caller adjusts only under a method, and the typed view is
    # always built.
    return(structured) # nocov
  }
  target <- if ("p_adj" %in% show_columns) "p_adj" else "p"
  body <- structured$body
  for (nm in names(structured$col_meta)) {
    meta <- structured$col_meta[[nm]]
    if (!identical(meta$token, target)) {
      next
    }
    rows <- coefs[
      coefs$model_id %in%
        meta$model_id &
        coefs$estimate_type %in% c("B", "edf"),
      ,
      drop = FALSE
    ]
    # A body row is keyed by its variable, and a factor level by its
    # factor and level, as the body names them.
    lvl <- rows$factor_level %||% rep(NA_character_, nrow(rows))
    ft <- rows$factor_term %||% rep(NA_character_, nrow(rows))
    key <- ifelse(
      is.na(lvl) | is.na(ft),
      rows$term,
      paste(ft, lvl, sep = "\r")
    )
    raw_of <- stats::setNames(
      # Under a method every frame carries `p_unadjusted`.
      if (is.null(rows$p_unadjusted)) rows$p_value else rows$p_unadjusted, # nocov
      key
    )
    body_key <- ifelse(
      is.na(body[[".level"]]),
      body[[".variable"]],
      paste(body[[".variable"]], body[[".level"]], sep = "\r")
    )
    raw <- rep(NA_real_, nrow(body))
    hit <- !is.na(body[[nm]]) & body_key %in% names(raw_of)
    raw[hit] <- unname(raw_of[body_key[hit]])
    m <- unname(m_by_model[meta$model_id])
    structured$col_meta[[nm]]$p_adjust <- method
    structured$col_meta[[nm]]$p_adjust_m <- if (length(m) == 1L) {
      as.integer(m)
    } else {
      NA_integer_
    }
    structured$col_meta[[nm]]$p_unadjusted <- raw
  }
  structured
}

# The rows of `se_layout` / `ci_layout = "below"` in a typed view under
# construction (`body`, `cell_status`, `stars`, `col_meta`): under each
# row that shows an estimate of `groups` with its SE or interval
# (`.reg_below_kinds()`, the console's rule), a row of role "below_se",
# then one of role "below_ci", with the identity and the indent of the
# row above, so that a filter on the term keeps them, an empty label and
# NA cells: the numbers stay on the row of the estimate, and the engines
# print them below it (`.reg_engine_view()`). The per-row components
# follow: the statuses and stars of the new rows are empty, their display
# cells NA, and the fit-statistic overrides point at their rows' new
# index.
.struct_insert_below <- function(struct, groups) {
  body <- struct$body
  n <- nrow(body)
  role <- body[[".row_role"]]
  status_of <- function(col) struct$cell_status[[col]] %||% rep("", n)
  has <- function(col, i) {
    cols <- if (col %in% names(body)) {
      col
    } else {
      .reg_ci_sub_name(col, c(.REG_CI_ROLE_LL, .REG_CI_ROLE_UL))
    }
    all(vapply(
      cols,
      function(k) {
        k %in%
          names(body) &&
          !is.na(body[[k]][[i]]) &&
          !nzchar(status_of(k)[[i]])
      },
      logical(1)
    ))
  }
  kinds <- lapply(seq_len(n), function(i) {
    if (role[[i]] %in% c("fit_stat", "added", "outcome", "header")) {
      return(character(0))
    }
    .reg_below_kinds(groups, function(col) has(col, i))
  })
  n_below <- lengths(kinds)
  if (!any(n_below > 0L)) {
    return(struct)
  }
  src <- rep(seq_len(n), 1L + n_below)
  kind <- unlist(lapply(kinds, function(k) c("", k)))
  below <- nzchar(kind)
  at <- which(!below)
  out <- body[src, , drop = FALSE]
  rownames(out) <- NULL
  for (nm in .struct_value_cols(out)) {
    out[[nm]][below] <- NA
  }
  out[[.REG_KEY_VARIABLE]][below] <- ""
  out[[".row_role"]][below] <- paste0("below_", kind[below])
  expand <- function(v, fill) {
    v <- v[src]
    v[below] <- fill
    v
  }
  struct$body <- out
  struct$cell_status <- lapply(struct$cell_status, expand, fill = "")
  if (!is.null(struct$stars)) {
    struct$stars$markers <- lapply(struct$stars$markers, expand, fill = "")
  }
  for (nm in names(struct$col_meta)) {
    m <- struct$col_meta[[nm]]
    if (!is.null(m$display_cells)) {
      m$display_cells <- expand(m$display_cells, NA_character_)
    }
    if (!is.null(m$row_fmt)) {
      m$row_fmt <- expand(m$row_fmt, list(NULL))
    }
    if (length(m$fit_stat_overrides)) {
      m$fit_stat_overrides <- lapply(m$fit_stat_overrides, function(ov) {
        ov$row <- at[[ov$row]]
        ov
      })
    }
    struct$col_meta[[nm]] <- m
  }
  struct
}

# The typed view `struct` without the rows of `se_layout` / `ci_layout =
# "below"`, its per-row components cut alike (the cell statuses, the
# stars, and in each column's meta its display cells, row formats, raw
# p-values, tests and the rows of its fit-statistic overrides): one row
# per term again, for the readers that address a row by its term
# (`inline()`).
.struct_drop_below <- function(struct) {
  role <- struct$body[[".row_role"]]
  drop <- role %in% .REG_BELOW_ROLES
  if (!any(drop)) {
    return(struct)
  }
  keep <- which(!drop)
  new_at <- cumsum(!drop)
  struct$body <- struct$body[keep, , drop = FALSE]
  rownames(struct$body) <- NULL
  # Every per-row component is built on the rows of the body: the
  # fallback of another length is defensive.
  cut <- function(v) if (length(v) == length(role)) v[keep] else v # nocov
  struct$cell_status <- lapply(struct$cell_status, cut)
  if (!is.null(struct$stars)) {
    struct$stars$markers <- lapply(struct$stars$markers, cut)
  }
  for (nm in names(struct$col_meta)) {
    m <- struct$col_meta[[nm]]
    for (f in c("display_cells", "row_fmt", "p_unadjusted", "test_type")) {
      if (!is.null(m[[f]])) {
        m[[f]] <- cut(m[[f]])
      }
    }
    if (length(m$fit_stat_overrides)) {
      m$fit_stat_overrides <- lapply(m$fit_stat_overrides, function(ov) {
        ov$row <- new_at[[ov$row]]
        ov
      })
    }
    m$below <- NULL
    struct$col_meta[[nm]] <- m
  }
  struct
}

build_structured_body <- function(
  aligned,
  show_columns,
  show_fit_stats,
  reference_style,
  factor_layout,
  ci_level,
  digits,
  p_digits,
  effect_size_digits,
  fit_digits,
  ic_digits,
  decimal_mark,
  reference_label,
  outcome_labels,
  labels_from_outcomes,
  model_ids,
  label_map,
  col_spec,
  labels = NULL,
  model_outcomes = NULL,
  model_outcome_labels = NULL,
  ci_label = spicy_str("header_ci_label_confidence"),
  stars_map = NULL,
  re_columns = c("est", "se", "ci"),
  fit_only = FALSE,
  add_rows = NULL,
  ci_layout = "split",
  inline_groups = list(),
  below_groups = list()
) {
  group_factor_levels <- identical(factor_layout, "grouped")
  coefs <- aligned$coefs_aligned

  # ---- Resolve per-col_spec structured-column expansion ------------------
  # For each col_spec entry, decide how many numeric cols it produces:
  #   * single field tokens (b/se/t/p/beta/ame/ame_se/ame_p/partial_*):
  #       1 col, name = col_spec$col_name
  #   * ci tokens (fields = c("ci_low","ci_high")):
  #       2 cols, names = "<col_name>: LL" and "<col_name>: UL"
  #       (or just "LL"/"UL" if user-friendly; we use the full prefix
  #       to keep multi-model disambiguation)
  #   * partial_chi2 (fields = c("estimate","df")):
  #       2 cols, names = "<col_name>" (est) and "<col_name>: df"
  #   * partial_f (fields = c("estimate","df","df_residual")): the same
  #       2 cols, then "<col_name>: residual df"
  #     The statistic column displays the console's cell, "18.08 (1, 28)"
  #     (`display_cells`); the rich engines drop the df columns
  #     (`.reg_engine_view()`), which serve the machine outputs.
  # ci_label mirrors the console header: "CI" for frequentist tables,
  # "CrI" / "HDI" for all-Bayesian ones -- the rich engines (gt /
  # flextable / tinytable / Excel) display this string as the interval
  # spanner, so hardcoding "CI" here would contradict the console and
  # the documented relabel.
  # Display text: the coverage percentage follows `decimal_mark`
  # (decision 27), as in the console header it mirrors.
  ci_pct <- .ci_pct_display(ci_level, decimal_mark)
  # The same template the console header uses: one producer of "95% CI"
  # for the seven engines that display it as an interval spanner.
  ci_label_str <- spicy_fmt("header_ci_spanner", ci_pct, ci_label)

  expanded <- list() # list of (struct_col_name, source_field, meta)
  for (cs in col_spec) {
    if (
      length(cs$fields) == 2L &&
        identical(cs$fields, c("ci_low", "ci_high"))
    ) {
      ll_name <- .reg_ci_sub_name(cs$col_name, .REG_CI_ROLE_LL)
      ul_name <- .reg_ci_sub_name(cs$col_name, .REG_CI_ROLE_UL)
      expanded[[length(expanded) + 1L]] <- list(
        name = ll_name,
        source = "ci_low",
        cs = cs,
        ci_role = .REG_CI_ROLE_LL,
        ci_pair = ul_name,
        ci_label = cs$ci_label %||% ci_label_str
      )
      expanded[[length(expanded) + 1L]] <- list(
        name = ul_name,
        source = "ci_high",
        cs = cs,
        ci_role = .REG_CI_ROLE_UL,
        ci_pair = ll_name,
        ci_label = cs$ci_label %||% ci_label_str
      )
    } else if (
      length(cs$fields) >= 2L &&
        identical(cs$fields[1:2], c("estimate", "df"))
    ) {
      # partial_chi2 / partial_f: keep estimate + df (and the residual
      # df of the F) as separate numeric cols.
      est_name <- cs$col_name
      df_names <- .reg_df_sub_names(cs$col_name)
      expanded[[length(expanded) + 1L]] <- list(
        name = est_name,
        source = "estimate",
        cs = cs
      )
      expanded[[length(expanded) + 1L]] <- list(
        name = df_names[[1L]],
        source = "df",
        cs = cs,
        is_df = TRUE
      )
      if ("df_residual" %in% cs$fields) {
        expanded[[length(expanded) + 1L]] <- list(
          name = df_names[[2L]],
          source = "df_residual",
          cs = cs,
          is_df = TRUE
        )
      }
    } else {
      # Single field.
      expanded[[length(expanded) + 1L]] <- list(
        name = cs$col_name,
        source = cs$fields[1L],
        cs = cs
      )
    }
  }
  struct_col_names <- vapply(expanded, `[[`, character(1), "name")

  # ---- Build col_meta keyed by structured col name -----------------------
  col_meta <- list()
  for (e in expanded) {
    cs <- e$cs
    token <- cs$token
    # A p-value column is any column whose SOURCE FIELD is the p-value,
    # whichever estimate block it belongs to: B, AME, or a survival
    # estimand (`rmst_p`, `risk_diff_p`). The console decides the same
    # way (`format_cell_value()` branches on `field == "p_value"`), so
    # keying on the field rather than on a list of token names keeps a
    # newly added p column from silently rendering as a generic
    # 2-decimal number -- which turned a p of .00098 into "0.00".
    is_p_col <- e$source %in% c("p_value", "p_unadjusted")
    # Precision selection mirrors format_cell_value() / format_fit_stat_value()
    prec <- if (token %in% .PARTIAL_VARIANCE_ES_TOKENS) {
      effect_size_digits
    } else if (is_p_col) {
      p_digits
    } else if (identical(token, "pd")) {
      # Posterior probability: p-column style (see the console
      # renderer) -- the generic 2-decimal cell is blind exactly
      # where pd lives (.95 to 1).
      p_digits
    } else if (token %in% c("r2", "adj_r2")) {
      # Per-fit variance explained: same precision as the fit-statistics
      # R^2 row it can also appear as (`fit_digits`).
      fit_digits
    } else if (token %in% c("n", "n_events", "df", "ame_df")) {
      # Counts, not estimates: `digits` governs the estimation columns
      # only, so N stays "364" and never "364.00" / "364.000". The
      # console renderer already formats n_obs / events as integers. A
      # fractional df takes one decimal in its cell's `row_fmt`.
      0L
    } else if (token %in% c("ess_bulk", "ess_tail")) {
      0L # effective SAMPLE SIZES: integers, never "959.60"
    } else if (identical(token, "rhat")) {
      3L # the 1.01 convergence target needs them
    } else {
      digits
    }
    # The df columns of partial_chi2 / partial_f are integer-valued.
    if (isTRUE(e$is_df)) {
      prec <- 0L
    }

    # The leading-zero policy of bounded columns is spicy's APA drop
    # by default; a journal style may pin it to "standard".
    p_style <- if (is_p_col) {
      .style_p_style_token(decimal_mark)
    } else if (identical(token, "pd")) {
      # A probability, not a p-value: the AMA rule of "jama" keeps its zero.
      .style_bounded_style_token(decimal_mark)
    } else {
      NULL
    }
    threshold <- if (is_p_col) .style_p_floor(p_digits) else NULL

    col_meta[[e$name]] <- list(
      token = token,
      model_id = cs$model_id,
      source_field = e$source,
      precision = as.integer(prec),
      p_style = p_style,
      threshold = threshold,
      # MCSE spans orders of magnitude across coefficient scales: the
      # string-driven engines render 2 SIGNIFICANT digits (the console
      # convention), not a fixed decimal count.
      # (Stan tests are local.)
      signif = if (identical(token, "mcse")) 2L else NULL, # nocov
      ci_role = e$ci_role,
      ci_pair = e$ci_pair,
      ci_label = e$ci_label,
      is_df = isTRUE(e$is_df),
      # Bare display label for engines (e.g. "SE", "p", "AME"),
      # stripped of the dedup `.N` suffix and of any "Model X: "
      # prefix that's carried separately by `model_id`. A df column
      # carries its statistic's: no engine displays it, the statistic's
      # cell printing the df.
      display_label = cs$display_label %||% cs$col_name
    )
  }

  # ---- Build body rows --------------------------------------------------
  # Same iteration order as render_regression_table:
  #   1. outcome row (optional)
  #   2. for each term: optional factor header + coef row
  #   3. fit-stat rows
  empty_row <- .cells_row(
    c(
      list(Variable = NA_character_),
      stats::setNames(
        rep(list(NA_real_), length(struct_col_names)),
        struct_col_names
      )
    )
  )

  rows <- list()
  # Per-row display overrides, star markers and cell statuses, keyed by
  # structured col name. Collected row by row (the builders below know
  # the source long-format cells); assembled into per-column vectors
  # once the row count is final.
  display_by_row <- list()
  stars_by_row <- list()
  status_by_row <- list()
  # Row IDENTITY, filled here from the long frame. `push_row()` is the
  # single place a row enters the body, so a row can never reach the
  # contract without saying what it is.
  meta_variable <- character(0)
  meta_level <- character(0)
  meta_role <- character(0)
  meta_indent <- integer(0)
  # The term of the row, for the plot of the table (`.reg_plot_data()`).
  meta_term <- character(0)
  push_row <- function(
    row,
    variable,
    level,
    role,
    indent = 0L,
    term = NA_character_
  ) {
    rows[[length(rows) + 1L]] <<- row
    # Coerce explicitly: a `factor_term` / `factor_level` that reached
    # the frame as a factor would otherwise land as its integer code.
    meta_variable[[length(meta_variable) + 1L]] <<- as.character(variable)
    meta_level[[length(meta_level) + 1L]] <<- as.character(level)
    meta_role[[length(meta_role) + 1L]] <<- role
    meta_indent[[length(meta_indent) + 1L]] <<- as.integer(indent)
    meta_term[[length(meta_term) + 1L]] <<- as.character(term)
    length(rows)
  }

  # --- Outcome row (multi-DV, when applicable) ---
  # Mirrors build_outcome_row(); for the structured body we just put
  # the outcome LABEL in the corresponding first sub-column of each
  # model (and Variable = "Outcome").
  outcome_row <- .build_structured_outcome_row(
    model_outcomes = model_outcomes,
    model_outcome_labels = model_outcome_labels,
    outcome_labels = if (isTRUE(labels_from_outcomes)) {
      FALSE
    } else {
      outcome_labels
    },
    model_ids = model_ids,
    label_map = label_map,
    col_spec = col_spec,
    expanded = expanded,
    empty_row = empty_row
  )
  outcome_labels_by_col <- character(0)
  if (!is.null(outcome_row)) {
    push_row(
      outcome_row$row,
      variable = NA_character_,
      level = NA_character_,
      role = "outcome"
    )
    outcome_labels_by_col <- outcome_row$labels_by_col
  }

  # --- Body rows (per term) ---
  term_meta <- .reg_term_meta(coefs)
  term_meta$outcome_prefix <- .reg_term_outcome_prefix(term_meta$term, coefs)

  ref_level_map <- aligned$factor_ref_levels %||%
    stats::setNames(character(0), character(0))

  current_factor <- NA_character_
  # The factor blocks whose term-level cells their header carries (the
  # console's rule, .reg_lift_term_cells()).
  term_blocks <- list()
  for (i in seq_len(nrow(term_meta))) {
    rt <- term_meta[i, , drop = FALSE]

    # The AME that heads the block of its term is the block's header
    # (the console's rule, `.reg_ame_heads_block()`).
    if (.reg_ame_heads_block(term_meta, i, aligned, group_factor_levels)) {
      built <- .build_structured_body_row(
        rt,
        coefs,
        col_spec,
        expanded,
        reference_label = reference_label,
        reference_style = reference_style,
        group_factor_levels = group_factor_levels,
        labels = labels,
        empty_row = empty_row,
        stars_map = stars_map,
        show_columns = show_columns,
        re_columns = re_columns
      )
      hdr <- built$row
      hdr$Variable <- .resolve_factor_header_label(
        rt$term,
        reference_style,
        ref_level_map,
        labels
      )
      display_by_row[[as.character(length(rows) + 1L)]] <- built$display
      stars_by_row[[as.character(length(rows) + 1L)]] <- built$stars
      status_by_row[[as.character(length(rows) + 1L)]] <- built$status
      h <- push_row(
        hdr,
        variable = rt$term,
        level = NA_character_,
        role = "factor_header",
        term = rt$term
      )
      term_blocks[[length(term_blocks) + 1L]] <- list(
        header = h,
        rows = integer(0),
        levels = integer(0)
      )
      current_factor <- rt$term
      next
    }

    if (
      isTRUE(group_factor_levels) &&
        !is.na(rt$factor_term) &&
        !identical(rt$factor_term, current_factor)
    ) {
      # Factor header row: Variable = factor label, all numerics NA.
      header_label <- .resolve_factor_header_label(
        rt$factor_term,
        reference_style,
        ref_level_map,
        labels
      )
      hdr <- empty_row
      hdr$Variable <- header_label
      h <- push_row(
        hdr,
        variable = rt$factor_term,
        level = NA_character_,
        role = "factor_header"
      )
      if (!.reg_is_block(rt$factor_term)) {
        term_blocks[[length(term_blocks) + 1L]] <- list(
          header = h,
          rows = integer(0),
          levels = integer(0)
        )
      }
      current_factor <- rt$factor_term
    }
    new_factor_row <- !is.na(rt$factor_term) &&
      !identical(rt$factor_term, current_factor)
    if (is.na(rt$factor_term)) {
      current_factor <- NA_character_
    }

    built <- .build_structured_body_row(
      rt,
      coefs,
      col_spec,
      expanded,
      reference_label = reference_label,
      reference_style = reference_style,
      group_factor_levels = group_factor_levels,
      labels = labels,
      empty_row = empty_row,
      stars_map = stars_map,
      show_columns = show_columns,
      re_columns = re_columns
    )
    new_row <- built$row
    display_by_row[[as.character(length(rows) + 1L)]] <- built$display
    stars_by_row[[as.character(length(rows) + 1L)]] <- built$stars
    status_by_row[[as.character(length(rows) + 1L)]] <- built$status
    # Annotation injection for flat layout (same logic as renderer)
    if (
      identical(reference_style, "annotation") &&
        !isTRUE(group_factor_levels) &&
        isTRUE(new_factor_row) &&
        rt$factor_term %in% names(ref_level_map)
    ) {
      ref_lvl_flat <- ref_level_map[[rt$factor_term]]
      if (!is.na(ref_lvl_flat) && nzchar(ref_lvl_flat)) {
        new_row$Variable <- spicy_fmt(
          "label_vs_annotation",
          new_row$Variable,
          ref_lvl_flat
        )
        current_factor <- rt$factor_term
      }
    }
    # A multinomial row under the header of its term is a level of it:
    # its outcome category.
    no_level <- is.na(rt$factor_level) || !nzchar(rt$factor_level)
    r <- push_row(
      new_row,
      variable = if (is.na(rt$factor_term)) rt$term else rt$factor_term,
      level = if (no_level && !is.na(rt$outcome_prefix)) {
        rt$outcome_prefix
      } else if (no_level && .reg_is_block(rt$factor_term)) {
        # A block row whose label is its term (the smooth term "s(age)"):
        # the term names the row.
        rt$term
      } else {
        rt$factor_level
      },
      role = .struct_term_role(
        rt,
        unique(coefs$estimate_type[coefs$term == rt$term])
      ),
      # Indent depth read off the SAME branches format_term_label()
      # uses to decide whether to prefix two spaces, instead of
      # grepping the rendered label back for leading whitespace (which
      # a user-supplied label starting with a space would defeat).
      indent = if (
        isTRUE(group_factor_levels) &&
          !(isTRUE(rt$is_intercept) && is.na(rt$factor_term)) &&
          (isTRUE(rt$is_reference) || !is.na(rt$factor_term))
      ) {
        1L
      } else {
        0L
      },
      term = rt$term
    )
    nb <- length(term_blocks)
    if (
      nb > 0L &&
        isTRUE(group_factor_levels) &&
        !is.na(rt$factor_term) &&
        !.reg_is_block(rt$factor_term) &&
        identical(rt$factor_term, current_factor)
    ) {
      term_blocks[[nb]]$rows <- c(term_blocks[[nb]]$rows, r)
      if (!isTRUE(rt$is_reference)) {
        term_blocks[[nb]]$levels <- c(term_blocks[[nb]]$levels, r)
      }
    }
  }

  # --- Rows of `add_rows` ---
  # Above the fit statistics, as in the console. A number is a value, with
  # the format of its row (`.reg_add_rows_cells()`: a count, or `digits`
  # decimals), recorded as a fit statistic's is; text the caller typed,
  # which no number stands for, is NA with its text in `display_cells`.
  if (!is.null(add_rows)) {
    first_col <- stats::setNames(
      rep(NA_character_, length(model_ids)),
      model_ids
    )
    for (e in expanded) {
      if (is.na(first_col[[e$cs$model_id]]) && is.null(e$ci_role)) {
        first_col[[e$cs$model_id]] <- e$name
      }
    }
    for (i in seq_along(add_rows$labels)) {
      row <- empty_row
      row$Variable <- add_rows$labels[[i]]
      vals <- add_rows$values[i, ]
      is_num <- !is.na(first_col) & !is.na(vals)
      for (k in which(is_num)) {
        row[[first_col[[k]]]] <- vals[[k]]
      }
      row_idx <- push_row(
        row,
        variable = NA_character_,
        level = NA_character_,
        role = "added"
      )
      for (k in which(is_num)) {
        col_meta[[first_col[[k]]]]$fit_stat_overrides <- c(
          col_meta[[first_col[[k]]]]$fit_stat_overrides %||% list(),
          list(list(
            row = row_idx,
            precision = if (add_rows$whole[[i]]) 0L else add_rows$digits,
            fit_stat = if (add_rows$whole[[i]]) "added_count" else "added"
          ))
        )
      }
      disp <- add_rows$cells[i, ]
      names(disp) <- first_col
      disp <- disp[!is.na(names(disp)) & nzchar(disp) & !is_num]
      if (length(disp) > 0L) {
        display_by_row[[as.character(row_idx)]] <- disp
      }
    }
  }

  # --- Fit-stat rows ---
  fit_stats <- aligned$fit_stats_aligned
  if (
    length(show_fit_stats) > 0L && !is.null(fit_stats) && nrow(fit_stats) > 0L
  ) {
    fit_rows <- .build_structured_fit_stat_rows(
      fit_stats,
      show_fit_stats,
      model_ids,
      col_spec,
      expanded,
      empty_row = empty_row,
      digits = digits,
      fit_digits = fit_digits,
      ic_digits = ic_digits,
      p_digits = p_digits,
      decimal_mark = decimal_mark,
      n_groups_by_model = aligned$n_groups_by_model,
      fixef_by_model = aligned$fixef_by_model,
      blank_models = aligned$blank_fit_stats_models
    )
    for (fr in fit_rows) {
      # Block-shaped disclosures (today: the fixest "Fixed effects:"
      # block) carry the same row geometry as a factor group in the
      # coefficients: a header row with no cells, then one indented row
      # per absorbed factor. `.build_structured_fit_stat_rows()` names
      # the role and the indent; recording them here is what lets every
      # engine draw the block the way the console does.
      row_idx <- push_row(
        fr$row,
        variable = fr$variable,
        level = fr$level %||% NA_character_,
        role = fr$role %||% "fit_stat",
        indent = fr$indent %||% 0L
      )
      if (length(fr$status) > 0L) {
        status_by_row[[as.character(row_idx)]] <- fr$status
      }
      if (length(fr$display) > 0L) {
        display_by_row[[as.character(row_idx)]] <- fr$display
      }
      # Extend col_meta with per-fit-stat token annotation for the
      # column where the value lives. Precision and (for p_change) APA
      # style come from .build_structured_fit_stat_rows()'s per-token
      # logic.
      for (col_name in names(fr$col_overrides)) {
        ov <- fr$col_overrides[[col_name]]
        # We store the fit-stat-specific metadata in a per-row override
        # map (col_meta is COLUMN-level; per-row precision differences
        # are recorded by the structured body's row index + col_meta
        # union). For simplicity here we stash via a side-list.
        ov$row <- row_idx
        col_meta[[col_name]]$fit_stat_overrides <- c(
          col_meta[[col_name]]$fit_stat_overrides %||% list(),
          list(ov)
        )
      }
    }
  }

  if (length(rows) == 0L) {
    body_df <- empty_row[-1L, , drop = FALSE] # zero-row data.frame
  } else {
    body_df <- do.call(rbind, rows)
    rownames(body_df) <- NULL
  }
  # The term-level cells of a factor on its header row; the rows they
  # leave drop their side-table entries for these cells.
  lift_cols <- struct_col_names[vapply(
    struct_col_names,
    function(nm) isTRUE(col_meta[[nm]]$token %in% .REG_TERM_LEVEL_TOKENS),
    logical(1)
  )]
  side <- c("display_by_row", "stars_by_row", "status_by_row")
  body_df <- .reg_lift_term_cells(
    body_df,
    term_blocks,
    lift_cols,
    is_empty = is.na,
    clear = function(r, cn) {
      for (s in side) {
        tab <- get(s)
        key <- as.character(r)
        if (cn %in% names(tab[[key]])) {
          tab[[key]] <- tab[[key]][setdiff(names(tab[[key]]), cn)]
          assign(s, tab, inherits = TRUE)
        }
      }
    }
  )
  # ---- Row identity columns (v3) ---------------------------------------
  # Appended AFTER the value columns: `body[[1L]]` stays `Variable` and
  # every column index already published (`spanners`, `ci_pairs`) keeps
  # pointing at the same value column.
  body_df[[".variable"]] <- as.character(meta_variable)
  body_df[[".level"]] <- as.character(meta_level)
  body_df[[".row_role"]] <- as.character(meta_role)
  body_df[[".indent"]] <- as.integer(meta_indent)
  # The labels of the plot, before `.struct_insert_below()` adds rows.
  row_labels <- body_df[[.REG_KEY_VARIABLE]]

  # ---- Per-cell display overrides + star markers ------------------------
  # Both are column-shaped vectors over the final body: `display` lands
  # in each column's `col_meta` entry (it is a property of that column's
  # cells), the star markers in the top-level `stars` component (they
  # belong to a display option, not to the column's type).
  n_body_rows <- nrow(body_df)
  display_cols <- .collect_cell_overrides(
    display_by_row,
    struct_col_names,
    n_body_rows,
    empty = NA_character_
  )
  for (col_name in names(display_cols)) {
    col_meta[[col_name]][["display_cells"]] <- display_cols[[col_name]]
  }
  star_cols <- .collect_cell_overrides(
    stars_by_row,
    struct_col_names,
    n_body_rows,
    empty = ""
  )
  # Present whenever stars were requested, even when no cell qualified:
  # the footer legend documents the cutoffs either way, and a consumer
  # reading `NULL` there would conclude the table has no star
  # convention at all.
  stars <- if (is.null(stars_map)) {
    NULL
  } else {
    list(thresholds = stars_map, markers = star_cols)
  }
  # Per-cell semantics (v3). Scoped to the CELL, never to the row: a
  # reference level is a reference only in the estimate blocks that have
  # one, so the AME reference of an ordered factor no longer blanks the
  # polynomial-contrast B / p cells of the same row.
  cell_status <- .collect_cell_overrides(
    status_by_row,
    struct_col_names,
    n_body_rows,
    empty = ""
  )

  # ---- The df column: one decimal for a fractional df --------------------
  # The console prints a whole df without decimals and a fractional one
  # (Satterthwaite) with one (`.format_df_number()`): each fractional
  # coefficient cell records its precision in `row_fmt`, which every
  # engine reads first (`.resolve_cell_fmt()`), Excel included.
  for (nm in names(col_meta)) {
    if (!isTRUE(col_meta[[nm]]$token %in% c("df", "ame_df"))) {
      next
    }
    v <- body_df[[nm]]
    frac <- body_df[[".row_role"]] %in%
      c("coef", "level") &
      !is.na(v) &
      abs(v - round(v)) >= 1e-8
    if (!any(frac)) {
      next
    }
    m <- col_meta[[nm]]
    col_meta[[nm]]$row_fmt <- lapply(seq_len(n_body_rows), function(i) {
      f <- .resolve_cell_fmt(m, i)
      if (frac[[i]]) {
        f$precision <- 1L
      }
      f
    })
  }

  # ---- Term-level tests: the console's cell -----------------------------
  # A partial chi-square or partial F prints its df after the statistic,
  # "18.08 (1, 28)", "4.52 (2)", in every output that prints the cell. The
  # body keeps the three numbers (the statistic and its df columns, for
  # the machine outputs); the string goes to `display_cells`, as for a
  # change test. A cell with a status (a reference level, an undefined
  # test) or without a test keeps its own display.
  for (nm in .reg_test_stat_cols(col_meta)) {
    disp <- col_meta[[nm]][["display_cells"]] %||%
      rep(NA_character_, n_body_rows)
    status <- cell_status[[nm]] %||% rep("", n_body_rows)
    for (i in seq_len(n_body_rows)) {
      df <- .reg_test_df(body_df, nm, i)
      if (
        is.na(body_df[[nm]][[i]]) ||
          nzchar(status[[i]]) ||
          !is.na(disp[[i]]) ||
          length(df) == 0L
      ) {
        next
      }
      disp[[i]] <- paste0(
        .cell_to_string(
          body_df[[nm]][[i]],
          i,
          col_meta[[nm]],
          decimal_mark = decimal_mark
        ),
        .format_df_suffix(df, decimal_mark)
      )
    }
    if (any(!is.na(disp))) {
      col_meta[[nm]][["display_cells"]] <- disp
    }
  }

  # ---- Rows below the estimates ------------------------------------------
  # `ci_layout` / `se_layout = "below"`: the console's rows, by the same
  # rule (`.reg_below_kinds()`), read off the numbers and their statuses.
  if (length(below_groups)) {
    ins <- .struct_insert_below(
      list(
        body = body_df,
        cell_status = cell_status,
        stars = stars,
        col_meta = col_meta
      ),
      below_groups
    )
    body_df <- ins$body
    cell_status <- ins$cell_status
    stars <- ins$stars
    col_meta <- ins$col_meta
  }

  # ---- Spanners on structured columns -----------------------------------
  # The char body's spanners map "label -> integer body col indices
  # (excluding Variable)". For the structured body we map the same
  # labels to structured col indices.
  # A fit-only table heads each column with its model: no spanner.
  spanners <- if (!fit_only) {
    .build_structured_spanners(struct_col_names, expanded, label_map)
  }

  # ---- CI pairs ---------------------------------------------------------
  # Under `ci_layout` other than "split", each pair says how the engines
  # set it out (`.reg_engine_view()`): `layout`, the column it becomes
  # (`name`, the column of the console) and the delimiters of the style
  # in force, kept here because the engines may draw the table after the
  # call (`table_stack()`). The bounds stay numbers in this view.
  # Under "inline", a pair in the cell of its estimate says so
  # (`layout = "inline"`, the estimate's column in `anchor`); one whose
  # estimate the table does not show is joined.
  # Under "below", `layout = "below"`, the estimate's column in `anchor`,
  # whose rows below hold the interval (its `below`).
  in_cell_ci <- stats::setNames(
    vapply(inline_groups, function(g) g$anchor, character(1)),
    vapply(inline_groups, function(g) g$ci %||% "", character(1))
  )
  below_ci <- stats::setNames(
    vapply(below_groups, function(g) g$anchor, character(1)),
    vapply(below_groups, function(g) g$ci %||% "", character(1))
  )
  ci_pairs <- list()
  for (e in expanded) {
    if (identical(e$ci_role, .REG_CI_ROLE_LL)) {
      ll_idx <- match(e$name, struct_col_names) + 1L # +1 for Variable
      ul_idx <- match(e$ci_pair, struct_col_names) + 1L
      pair <- list(
        label = e$ci_label,
        cols = c(ll_idx, ul_idx)
      )
      if (!identical(ci_layout, "split")) {
        anchor <- in_cell_ci[e$cs$col_name]
        pair$layout <- if (is.na(anchor)) "joined" else "inline"
        if (is.na(anchor)) {
          anchor <- below_ci[e$cs$col_name]
          if (!is.na(anchor)) pair$layout <- "below"
        }
        pair$name <- e$cs$col_name
        pair$brackets <- .style_ci_brackets()
        pair$sep <- ci_bracket_separator(decimal_mark)
        if (!is.na(anchor)) {
          pair$anchor <- unname(anchor)
        }
      }
      ci_pairs[[length(ci_pairs) + 1L]] <- pair
    }
  }

  # ---- Statistics in the cell of their estimate --------------------------
  # `ci_layout` / `se_layout = "inline"` (`.reg_inline_groups()`): the
  # estimate's meta says which columns its cell takes (`in_cell`: `se`,
  # the two bounds `ci`), its header and its name, and the delimiters of
  # the style in force. The columns stay numbers in this view.
  for (g in inline_groups) {
    if (!g$anchor %in% names(col_meta)) {
      next # nocov
    }
    col_meta[[g$anchor]]$in_cell <- list(
      label = g$label,
      name = g$name,
      se = g$se,
      ci = if (!is.null(g$ci)) {
        c(
          .reg_ci_sub_name(g$ci, .REG_CI_ROLE_LL),
          .reg_ci_sub_name(g$ci, .REG_CI_ROLE_UL)
        )
      },
      se_brackets = c("(", ")"),
      brackets = .style_ci_brackets(),
      sep = ci_bracket_separator(decimal_mark)
    )
  }
  # `ci_layout` / `se_layout = "below"`: the estimate's meta says which
  # columns its rows below print (`below`: `se`, the two bounds `ci`), with
  # the delimiters of the style in force. The columns stay numbers here,
  # and the rows below hold NA.
  for (g in below_groups) {
    if (!g$anchor %in% names(col_meta)) {
      next # nocov
    }
    col_meta[[g$anchor]]$below <- list(
      se = g$se,
      ci = if (!is.null(g$ci)) {
        c(
          .reg_ci_sub_name(g$ci, .REG_CI_ROLE_LL),
          .reg_ci_sub_name(g$ci, .REG_CI_ROLE_UL)
        )
      },
      se_brackets = c("(", ")"),
      brackets = .style_ci_brackets(),
      sep = ci_bracket_separator(decimal_mark)
    )
  }

  # ---- Format spec ------------------------------------------------------
  format_spec <- list(
    decimal_mark = decimal_mark,
    digits = as.integer(digits),
    p_digits = as.integer(p_digits),
    effect_size_digits = as.integer(effect_size_digits),
    fit_digits = as.integer(fit_digits),
    ic_digits = as.integer(ic_digits),
    p_style = .style_p_style_token(decimal_mark),
    p_threshold = .style_p_floor(p_digits),
    ci_level = ci_level
  )

  structured <- list(
    version = .spicy_structured_version(),
    body = body_df,
    stars = stars,
    cell_status = cell_status,
    outcome_labels_by_col = outcome_labels_by_col,
    col_meta = col_meta,
    spanners = spanners,
    ci_pairs = ci_pairs,
    format_spec = format_spec
  )
  .validate_structured(structured)
  # For the renderer, which moves it to the table: no part of the view.
  on_term <- meta_role == "factor_header" | !is.na(meta_term)
  attr(structured, "plot") <- .reg_plot_data(
    coefs,
    col_spec,
    label_map,
    rows = data.frame(
      label = row_labels[on_term],
      term = meta_term[on_term],
      indent = as.integer(meta_indent)[on_term],
      header = meta_role[on_term] == "factor_header",
      variable = meta_variable[on_term],
      level = meta_level[on_term],
      # Not counting the Outcome row, which can be added after the build.
      at = which(on_term[meta_role != "outcome"]),
      stringsAsFactors = FALSE
    ),
    ci_label = ci_label_str,
    ci_sep = ci_bracket_separator(decimal_mark)
  )
  structured
}


# ---- Invariant validation (Niveau B) ------------------------------------
#
# Sanity-check the structured body BEFORE handing it to engines. Catches
# typing / range / pairing errors early (single source of failure: the
# renderer) instead of letting them propagate as silent display bugs
# in downstream outputs.
#
# Validates:
#   * Variable column is character.
#   * Every value column is numeric (or all-NA, which coerces
#     to logical -- we accept that as the empty / placeholder case).
#   * The identity columns are present, correctly typed, and carry
#     only known row roles.
#   * For each p-column (token "p" / "ame_p" / "p_change" with
#     `p_style = "apa"`): values are in [0, 1] (or NA).
#   * For each CI pair (`ci_pairs[[k]]`): `LL <= UL` (or both NA),
#     row-by-row.
#   * `precision` per col is a non-negative integer.
#   * `format_spec$decimal_mark` is "." or ",".
#
# Violations emit a single concise warning (not an error) so the
# table still renders -- this lets users see the output AND see the
# diagnostic. The renderer's caller (table_regression()) is the
# right layer to escalate to an error if desired.
.validate_structured <- function(struct) {
  body <- struct$body
  problems <- character(0)
  n_rows <- nrow(body)
  value_cols <- .struct_value_cols(body)

  if (!is.character(body[[1L]])) {
    problems <- c(problems, "Variable column is not character.")
  }
  for (col_name in value_cols) {
    col <- body[[col_name]]
    if (!is.numeric(col) && !all(is.na(col))) {
      problems <- c(
        problems,
        sprintf("Column %s is not numeric.", col_name)
      )
    }
  }

  # Identity columns: present, right type, known roles. A body that
  # loses them stops being addressable by (variable, level) -- the one
  # property v3 exists to guarantee.
  missing_meta <- setdiff(.STRUCT_META_COLS, names(body))
  if (length(missing_meta) > 0L) {
    problems <- c(
      problems,
      sprintf(
        "Identity column(s) missing: %s.",
        paste(missing_meta, collapse = ", ")
      )
    )
  } else {
    if (!is.character(body[[".row_role"]])) {
      problems <- c(problems, "`.row_role` is not character.")
    } else {
      unknown <- setdiff(unique(body[[".row_role"]]), .STRUCT_ROW_ROLES)
      if (length(unknown) > 0L) {
        problems <- c(
          problems,
          sprintf("Unknown row role(s): %s.", paste(unknown, collapse = ", "))
        )
      }
    }
    if (!is.integer(body[[".indent"]])) {
      problems <- c(problems, "`.indent` is not an integer vector.")
    }
  }

  # Per-cell statuses are column-shaped, like the display overrides and
  # the star markers: a short vector would silently drop cell semantics
  # in every engine.
  for (col_name in names(struct$cell_status)) {
    st <- struct$cell_status[[col_name]]
    if (!is.character(st) || length(st) != n_rows) {
      problems <- c(
        problems,
        sprintf(
          "Column %s: `cell_status` must be a character vector of length %d.",
          col_name,
          n_rows
        )
      )
    } else {
      bad_st <- setdiff(unique(st), c("", "reference", "undefined"))
      if (length(bad_st) > 0L) {
        problems <- c(
          problems,
          sprintf(
            "Column %s: unknown cell status(es): %s.",
            col_name,
            paste(bad_st, collapse = ", ")
          )
        )
      }
    }
  }

  # Bounded-value range. `p_style = "apa"` marks the columns that drop
  # the leading zero, which are exactly the bounded ones: p-values and
  # posterior probabilities in [0, 1], and (descriptive tables) the
  # association measures, signed in [-1, 1] for the ordinal family.
  # A column may therefore declare its own `value_range`; the default
  # is the [0, 1] of a probability.
  # Skip fit-stat cells: when the user reorders or
  # restricts `show_columns` (e.g. asks for just `c("p")`), the
  # fit-stat values (n / R² / AIC ...) are written to the FIRST
  # numeric column of the per-model block, which may happen to be
  # the `p` column. Those values aren't p-values -- they belong to a
  # fit-stat row, or (block-shaped disclosures) to a cell carrying a
  # `fit_stat` override. Validate only the coefficient cells.
  role <- body[[".row_role"]] %||% rep("coef", n_rows)
  fit_rows <- which(role == "fit_stat")
  for (col_name in value_cols) {
    meta <- struct$col_meta[[col_name]]
    if (is.null(meta)) {
      next
    }
    if (!is.null(meta$p_style)) {
      vals <- body[[col_name]]
      if (is.numeric(vals)) {
        ov_rows <- vapply(
          meta$fit_stat_overrides %||% list(),
          function(ov) as.integer(ov$row),
          integer(1)
        )
        coef_idx <- setdiff(seq_along(vals), c(fit_rows, ov_rows))
        coef_vals <- vals[coef_idx]
        declared <- meta$value_range
        rng <- declared %||% c(0, 1)
        bad <- !is.na(coef_vals) & (coef_vals < rng[1L] | coef_vals > rng[2L])
        if (any(bad)) {
          problems <- c(
            problems,
            if (is.null(declared)) {
              sprintf(
                "Column %s: %d p-value(s) outside [0, 1].",
                col_name,
                sum(bad)
              )
            } else {
              sprintf(
                "Column %s: %d value(s) outside [%s, %s].",
                col_name,
                sum(bad),
                format(rng[1L]),
                format(rng[2L])
              )
            }
          )
        }
      }
    }
  }

  # CI pair invariants
  for (cs in struct$ci_pairs) {
    if (length(cs$cols) == 2L) {
      ll_col <- names(body)[cs$cols[1L]]
      ul_col <- names(body)[cs$cols[2L]]
      ll <- body[[ll_col]]
      ul <- body[[ul_col]]
      if (is.numeric(ll) && is.numeric(ul)) {
        bad <- !is.na(ll) & !is.na(ul) & ll > ul
        if (any(bad)) {
          problems <- c(
            problems,
            sprintf(
              "CI pair %s / %s: %d row(s) have LL > UL.",
              ll_col,
              ul_col,
              sum(bad)
            )
          )
        }
      }
    }
  }

  # Precision per col
  for (col_name in names(struct$col_meta)) {
    prec <- struct$col_meta[[col_name]]$precision
    if (!is.null(prec) && (!is.numeric(prec) || prec < 0L)) {
      problems <- c(
        problems,
        sprintf(
          "Column %s: precision must be a non-negative integer (got %s).",
          col_name,
          paste(prec, collapse = " ")
        )
      )
    }
  }

  # Per-cell display overrides and star markers are column-shaped: a
  # vector shorter than the body would silently drop cells in every
  # string-driven engine.
  for (col_name in names(struct$col_meta)) {
    disp <- struct$col_meta[[col_name]][["display_cells"]]
    if (!is.null(disp) && (!is.character(disp) || length(disp) != n_rows)) {
      problems <- c(
        problems,
        sprintf(
          "Column %s: `display_cells` must be a character vector of %d.",
          col_name,
          n_rows
        )
      )
    }
  }
  for (col_name in names(struct$stars$markers)) {
    mk <- struct$stars$markers[[col_name]]
    if (!is.character(mk) || length(mk) != n_rows) {
      problems <- c(
        problems,
        sprintf(
          "Column %s: star markers must be a character vector of length %d.",
          col_name,
          n_rows
        )
      )
    }
  }

  # decimal_mark
  dm <- struct$format_spec$decimal_mark
  # Any single character: "." and "," are the usual pair, but a journal
  # style may ask for another mark (The Lancet's midline dot, U+00B7).
  if (
    !(is.character(dm) && length(dm) == 1L && !is.na(dm) && nchar(dm) == 1L)
  ) {
    problems <- c(
      problems,
      sprintf("decimal_mark must be a single character (got '%s').", dm)
    )
  }

  if (length(problems) > 0L) {
    spicy_warn(
      paste0(
        "Structured regression body failed invariant checks:\n  - ",
        paste(problems, collapse = "\n  - ")
      ),
      class = "spicy_internal_invariant"
    )
  }
  invisible(struct)
}


# ---- Row role ------------------------------------------------------------

# The display role of a coefficient row, read off the long frame. A
# reference level is announced as such first (it is what a reader sees
# and what a renderer styles); a variance component next (its cells are
# not coefficients and never take stars); then any row that belongs to a
# factor / subordinate block; then a plain coefficient.
.struct_term_role <- function(rt, estimate_types) {
  if (isTRUE(rt$is_reference)) {
    return("reference")
  }
  if ("vc" %in% estimate_types) {
    return("vc")
  }
  if (!is.na(rt$factor_term)) {
    return("level")
  }
  "coef"
}


# ---- Body row builder (structured) ---------------------------------------

.build_structured_body_row <- function(
  rt,
  coefs,
  col_spec,
  expanded,
  reference_label,
  reference_style,
  group_factor_levels,
  labels,
  empty_row,
  stars_map = NULL,
  show_columns = character(0),
  re_columns = c("est", "se", "ci")
) {
  # Variable label: identical to char body's format_term_label().
  row <- empty_row
  row$Variable <- format_term_label(
    rt,
    reference_label,
    reference_style,
    group_factor_levels,
    labels
  )
  display <- character(0)
  stars <- character(0)
  status <- character(0)

  for (e in expanded) {
    cs <- e$cs
    # Outcome event counts are a COMPOSITE cell ("events/total"): the typed
    # body carries the numerator, the display override carries the
    # string the console prints. Reference levels keep theirs -- the
    # counts are data about the level, not an estimate (STROBE item 16),
    # exactly as build_body_row() exempts the token from the en-dash.
    is_events <- identical(cs$fields, c("events", "events_n"))
    # Random-effect variance rows (estimate_type = "vc") display on the B
    # (estimate / SE / CI) axis: alias "vc" to the "B" column here, mirroring
    # the char body's build_body_row(), and the edf of a smooth term too.
    et_match <- if (identical(cs$estimate_type, "B")) {
      c("B", "vc", "edf")
    } else {
      cs$estimate_type
    }
    long_row <- coefs[
      coefs$model_id == cs$model_id &
        coefs$term == rt$term &
        coefs$estimate_type %in% et_match &
        (!identical(cs$token, "partial_p") | .partial_p_rows(coefs)),
      ,
      drop = FALSE
    ]
    # Per-category AME columns are tagged with an `outcome_level`;
    # narrow to that category so each column pulls its own cell -- the
    # same filter build_body_row() applies. Without it every category
    # column of an ordinal / multinomial AME received the FIRST
    # category's number. A NULL/NA tag (B columns, single-outcome AME)
    # leaves the match untouched.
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
    if (nrow(long_row) == 0L) {
      next
    } # term ABSENT from this model / block: cell stays NA, renders blank
    # Reference check, per CELL and per model, exactly as
    # build_body_row() does it for the character body. Scoping it to the
    # row instead (what v2 did) put an en-dash on estimate blocks that
    # have no per-level reference at all: an ordered factor shows AME
    # contrasts against a baseline level while its B / p cells hold
    # polynomial trends, and those were being blanked out.
    if (isTRUE(long_row$is_reference[1L]) && !identical(cs$token, "n_events")) {
      # A row the models disagree on is unmarked: this model's estimate
      # cell carries the mark, its other cells stay blank, as in
      # build_body_row().
      mark <- if (isTRUE(rt$is_reference)) {
        NA_character_
      } else {
        .reg_ref_cell_mark(cs, reference_label)
      }
      if (is.na(mark)) {
        status[[e$name]] <- "reference"
      } else if (nzchar(mark) && identical(e$source, "estimate")) {
        status[[e$name]] <- "reference"
        display[[e$name]] <- mark
      }
      next
    }
    if (is_events) {
      ev <- long_row$events[1L]
      nn <- long_row$events_n[1L]
      if (!is.na(ev) && !is.na(nn)) {
        row[[e$name]] <- as.numeric(ev)
        display[[e$name]] <- paste0(
          format(as.integer(ev)),
          "/",
          format(as.integer(nn))
        )
      }
      next
    }
    val <- long_row[[e$source]][1L]
    # A long frame built without the raw p-value reads the p-value itself.
    if (identical(e$source, "p_unadjusted") && is.null(val)) {
      # `p_adj` requires a method, under which every frame carries
      # `p_unadjusted`.
      val <- long_row$p_value[1L] # nocov
    }
    if (!is.null(val) && length(val) == 1L) {
      row[[e$name]] <- as.numeric(val)
    }
    # Outside the adjusted family, the `p_adj` cell is blank (build_body_row()).
    if (isTRUE(cs$token == "p_adj") && isFALSE(long_row$p_in_family[1L])) {
      row[[e$name]] <- NA_real_
      next
    }
    # Variance-component cells the console en-dashes: the statistic
    # applies to the row but no number expresses it -- either because it
    # is not computable for that component, or because `re_columns`
    # deselected it (a DISPLAY choice; the value stays in the typed body
    # and in `broom::tidy()`). The predicate is shared with
    # build_body_row(), so the character body and the typed body cannot
    # word the same cell differently again.
    if (.vc_cell_undefined(long_row, cs, re_columns)) {
      status[[e$name]] <- "undefined"
      next
    }
    # The df of a z test (Inf) or of no test: absent, blank.
    if (isTRUE(cs$token %in% c("df", "ame_df"))) {
      if (!isTRUE(is.finite(row[[e$name]]))) {
        row[[e$name]] <- NA_real_
      }
      next
    }
    # Generalized NA-with-term-present (decision 12, 2026-08-14). The
    # console's generic NA branch (format_cell_value()) prints an
    # en-dash for any NA that survives the field-specific blanks:
    # "the statistic applies to this row, no number expresses it" --
    # an aliased coefficient in a rank-deficient fit, an extractor
    # with no SE for a term. Mirror that branch exactly: the fields
    # the console deliberately BLANKS on NA are exempt
    # (.blank_on_na_fields, kept beside the console branches), and
    # every other NA-with-term-present cell is marked undefined, so a
    # Word or Excel table says what the console says instead of a
    # blank that reads as "nothing to report".
    if (
      is.na(row[[e$name]]) &&
        !e$source %in% .blank_on_na_fields()
    ) {
      status[[e$name]] <- "undefined"
      next
    }
    # Star marker for this cell, under exactly the conditions
    # format_cell_value() applies one: the B column always, beta only
    # when B is not displayed beside it, AME on its own p-value -- and
    # never on a variance component, whose optional p is a
    # model-comparison test. NA estimates carry no marker (the cell
    # renders as an en-dash).
    if (
      !is.null(stars_map) &&
        !is.na(row[[e$name]]) &&
        identical(e$source, "estimate") &&
        (identical(cs$token, "b") ||
          identical(cs$token, "ame") ||
          (identical(cs$token, "beta") && !"b" %in% show_columns)) &&
        !long_row$estimate_type[1L] %in% c("vc", "edf")
    ) {
      marker <- format_stars(long_row$p_value[1L], stars_map)
      if (nzchar(marker)) {
        stars[[e$name]] <- marker
      }
    }
  }
  list(row = row, display = display, stars = stars, status = status)
}


# ---- Fit-stat rows (structured) ------------------------------------------

.build_structured_fit_stat_rows <- function(
  fit_stats,
  show_fit_stats,
  model_ids,
  col_spec,
  expanded,
  empty_row,
  digits,
  fit_digits,
  ic_digits,
  p_digits,
  decimal_mark = ".",
  n_groups_by_model = NULL,
  fixef_by_model = NULL,
  blank_models = NULL
) {
  # Each fit-stat row puts the value in the FIRST structured sub-column
  # of each model (i.e., the col_name of the first col_spec entry per
  # model, which in the structured expansion is the FIRST expanded
  # entry for that model). For CI tokens the first entry is the LL
  # column; we re-route fit-stat values to the *estimate* (first non-
  # CI) entry per model so the value lands on the natural display
  # column, matching the char body's behavior.
  first_struct_col_per_model <- stats::setNames(
    rep(NA_character_, length(model_ids)),
    model_ids
  )
  for (e in expanded) {
    m_id <- e$cs$model_id
    if (is.na(first_struct_col_per_model[[m_id]])) {
      # Skip CI sub-columns: pick the first non-ci col_spec entry.
      if (is.null(e$ci_role)) {
        first_struct_col_per_model[[m_id]] <- e$name
      }
    }
  }

  rows <- list()
  for (tk in show_fit_stats) {
    # Fixed-effects disclosure block, numeric-typed for the structured
    # body: one row per absorbed factor labeled "FE: <factor>"
    # (modelsummary's get_gof convention), cells 1 (absorbed) / 0
    # (fixest model without this factor) / NA (non-fixest model). The
    # char console body carries the grouped Yes/No block instead.
    if (identical(tk, "fixed_effects")) {
      fe <- .fixed_effects_cells(fixef_by_model, model_ids)
      if (is.null(fe)) {
        next
      }
      # Block header row, mirroring the console body: a grouped
      # "Fixed effects:" gloss above the absorbed factors, whose own
      # rows carry the factor name bare (indented like any factor
      # level). The internal "FE: <factor>" key never reaches a reader.
      hdr <- empty_row
      hdr$Variable <- .reg_fe_block_header()
      rows[[length(rows) + 1L]] <- list(
        row = hdr,
        col_overrides = list(),
        variable = tk,
        level = NA_character_,
        role = "factor_header",
        indent = 0L
      )
      for (fct in fe$factors) {
        row <- empty_row
        row$Variable <- paste0("  ", fct)
        col_overrides <- list()
        for (m_id in model_ids) {
          target_col <- first_struct_col_per_model[[m_id]]
          if (is.na(target_col)) {
            next
          }
          cell <- fe$cells[fct, m_id]
          # Token against token, never against a caption: this is what
          # makes translating the disclosure safe.
          row[[target_col]] <- if (identical(cell, .REG_FE_YES)) {
            1
          } else if (identical(cell, .REG_FE_NO)) {
            0
          } else {
            NA_real_
          }
          col_overrides[[target_col]] <- list(
            fit_stat = tk,
            precision = 0L,
            p_style = NULL,
            threshold = NULL
          )
        }
        rows[[length(rows) + 1L]] <- list(
          row = row,
          col_overrides = col_overrides,
          variable = tk,
          level = fct,
          role = "level",
          indent = 1L
        )
      }
      next
    }
    # n_groups: one numeric "Groups (<factor>)" row per grouping factor
    # (union across models), mirroring the console renderer.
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
        row <- empty_row
        row$Variable <- spicy_fmt("fitstat_n_groups", fct)
        col_overrides <- list()
        for (m_id in model_ids) {
          target_col <- first_struct_col_per_model[[m_id]]
          if (is.na(target_col)) {
            next
          }
          ng <- ngl_all[[m_id]]
          row[[target_col]] <- if (!is.null(ng) && fct %in% names(ng)) {
            as.numeric(ng[[fct]])
          } else {
            NA_real_
          }
          col_overrides[[target_col]] <- list(
            fit_stat = tk,
            precision = 0L,
            p_style = NULL,
            threshold = NULL
          )
        }
        rows[[length(rows) + 1L]] <- list(
          row = row,
          col_overrides = col_overrides,
          variable = tk,
          level = fct,
          role = "fit_stat",
          indent = 0L
        )
      }
      next
    }
    if (!tk %in% names(fit_stats)) {
      next
    }
    # Drop the row when NO model carries a value, exactly as
    # build_fit_stats_rows() does for the console. Restricting the skip
    # to `icc` left the univariable screen -- whose model-level stats
    # are all NA by construction -- emitting empty `n` / `AIC` rows in
    # every structured-driven engine.
    if (all(is.na(fit_stats[[tk]]))) {
      next
    }
    row <- empty_row
    row$Variable <- fit_stat_label(tk, fit_stats, decimal_mark)
    col_overrides <- list()
    status <- character(0)
    display <- character(0)

    # Per-token precision: same logic as format_fit_stat_value()
    prec <- .fit_stat_precision(
      tk,
      digits = digits,
      fit_digits = fit_digits,
      ic_digits = ic_digits,
      p_digits = p_digits
    )
    p_style <- if (identical(tk, "p_change")) {
      .style_p_style_token(decimal_mark)
    } else {
      NULL
    }
    threshold <- if (identical(tk, "p_change")) {
      .style_p_floor(p_digits)
    } else {
      NULL
    }

    for (m_id in model_ids) {
      # Display-blank models (multinom category pseudo-columns, the
      # univariable-screen bundle): leave the cell NA WITHOUT a
      # fit-stat override, so the string formatter renders the blank
      # instead of the mixed-table en-dash.
      if (m_id %in% blank_models) {
        next
      }
      target_col <- first_struct_col_per_model[[m_id]]
      if (is.na(target_col)) {
        next
      }
      sub <- fit_stats[fit_stats$model_id == m_id, , drop = FALSE]
      if (nrow(sub) == 0L) {
        next
      }
      val <- sub[[tk]][1L]
      # nocov start: nrow(sub) >= 1 is guaranteed by the guard above, so
      # sub[[tk]][1L] is always a scalar (NA at worst), never NULL.
      if (is.null(val)) {
        val <- NA_real_
      }
      # nocov end
      row[[target_col]] <- as.numeric(val)
      # A change test prints its df after the statistic, "7.29 (1, 28)".
      df <- if (is.na(val)) NULL else .nested_test_df(tk, sub)
      suffix <- if (length(df) > 0L) .format_df_suffix(df, decimal_mark)

      col_overrides[[target_col]] <- list(
        fit_stat = tk,
        precision = as.integer(prec),
        p_style = p_style,
        threshold = threshold,
        # The df text after the statistic: the literal of the Excel
        # number format, so the cell stays a number there.
        suffix = suffix
      )
      # A fit statistic that is not defined for this model's class in a
      # mixed table: the console prints an en-dash, so the cell is
      # UNDEFINED, not absent. Emitting the status here (rather than
      # re-deriving it in the string formatter) keeps one source of
      # truth for the dash. The two block-shaped disclosures keep their
      # own console convention (blank) and are handled above; the
      # per-level `n_events` counts likewise.
      if (is.na(val) && !tk %in% c("fixed_effects", "n_groups", "n_events")) {
        status[[target_col]] <- "undefined"
      }
      # The cell keeps its number; the composite string, the console's
      # own, goes to `display_cells`.
      if (!is.null(suffix)) {
        display[[target_col]] <- paste0(
          format_fit_stat_value(
            tk,
            val,
            digits = digits,
            fit_digits = fit_digits,
            ic_digits = ic_digits,
            p_digits = p_digits,
            decimal_mark = decimal_mark
          ),
          suffix
        )
      }
    }
    rows[[length(rows) + 1L]] <- list(
      row = row,
      col_overrides = col_overrides,
      status = status,
      display = display,
      variable = tk,
      level = NA_character_,
      role = "fit_stat",
      indent = 0L
    )
  }
  rows
}

# The fit-statistic rows that are counts: written by `.fmt_count()`, the
# thousands separator of `spicy_style(big_mark = )` included.
.COUNT_FIT_TOKENS <- c(
  "nobs",
  "weighted_nobs",
  "n_groups",
  "n_events",
  "max_cluster_size",
  "n_outliers"
)

.fit_stat_precision <- function(
  token,
  digits,
  fit_digits,
  ic_digits,
  p_digits
) {
  # n_events included: the console path (format_fit_stat_value) has
  # always formatted it as an integer, but this structured-path bucket
  # missed it, so rich outputs rendered "165.00" (caught in the GEE
  # pass, 2026-07).
  is_int <- token %in% .COUNT_FIT_TOKENS
  is_fit <- token %in%
    c(
      "r2",
      "adj_r2",
      "omega2",
      "r2_robust",
      "adj_r2_robust",
      "f2",
      "sigma",
      "rmse",
      "pseudo_r2_mcfadden",
      "pseudo_r2_nagelkerke",
      "pseudo_r2_tjur",
      "pseudo_r2_ferrari",
      "r2_deviance",
      "theta",
      "alpha",
      "delta",
      "phi",
      "scale",
      "within_r2",
      "between_r2",
      "overall_r2",
      "r2_bayes",
      "r2_marginal",
      "r2_conditional",
      "icc",
      "concordance",
      "r2_change",
      "adj_r2_change",
      "f2_change"
    )
  # The test statistics (f_change, wald_f_change, lrt_change,
  # wald_chi2_change) take `digits`, and deviance sits with the
  # information criteria, as in format_fit_stat_value(): the two
  # buckets used to differ, so a rich output printed "9.12" where the
  # console printed "9.1".
  is_ic <- token %in%
    c(
      "aic",
      "aicc",
      "bic",
      "deviance",
      "log_lik",
      "elpd_loo",
      "looic",
      "waic",
      "qic",
      "qicu",
      "aic_change",
      "aicc_change",
      "bic_change",
      "deviance_change"
    )
  is_p <- identical(token, "p_change")
  if (is_int) {
    return(0L)
  }
  if (is_p) {
    return(as.integer(p_digits))
  }
  if (is_fit) {
    return(as.integer(fit_digits))
  }
  if (is_ic) {
    return(as.integer(ic_digits))
  }
  as.integer(digits)
}


# ---- Outcome row (structured) --------------------------------------------

# Mirrors build_outcome_row() (char body): the Outcome row appears when
# `outcome_labels` holds labels (given, or resolved by table_regression()).
# The typed body stays numeric: the row is all-NA, and the label
# TEXT lives in the returned `labels_by_col` map (keyed by the first non-CI
# structured column of each model). String-producing layers -- the shared
# string-body formatter and the Excel writer -- overlay the text, so every
# engine shows the same row print() shows (finding B-structured-outcome).
.build_structured_outcome_row <- function(
  model_outcomes,
  model_outcome_labels,
  outcome_labels,
  model_ids,
  label_map,
  col_spec,
  expanded,
  empty_row
) {
  # Same suppression logic as build_outcome_row().
  if (isFALSE(outcome_labels) || is.null(outcome_labels)) {
    return(NULL)
  }
  if (!is.character(outcome_labels)) {
    return(NULL) # nocov
  }

  # First non-CI structured sub-column of each model.
  first_col_per_model <- stats::setNames(
    rep(NA_character_, length(model_ids)),
    model_ids
  )
  for (e in expanded) {
    m_id <- e$cs$model_id
    if (is.na(first_col_per_model[[m_id]]) && is.null(e$ci_role)) {
      first_col_per_model[[m_id]] <- e$name
    }
  }

  labels_by_col <- character(0)
  for (i in seq_along(model_ids)) {
    target <- first_col_per_model[[model_ids[i]]]
    if (is.na(target)) {
      next # nocov
    }
    labels_by_col[[target]] <- outcome_labels[i]
  }
  if (length(labels_by_col) == 0L) {
    return(NULL) # nocov
  }

  row <- empty_row
  row$Variable <- spicy_str("row_outcome")
  list(row = row, labels_by_col = labels_by_col)
}


# ---- Factor header label resolution --------------------------------------

.resolve_factor_header_label <- function(
  factor_term,
  reference_style,
  ref_level_map,
  labels
) {
  # The typed body's arm of `.reg_factor_header_text()`. Only the lookup
  # differs: the renderer receives the resolved level (NA when the map has
  # no entry, assigned where it walks the term meta), this one holds the
  # map and resolves it here.
  ref_level <- if (factor_term %in% names(ref_level_map)) {
    ref_level_map[[factor_term]]
  } else {
    NA_character_
  }
  .reg_factor_header_text(factor_term, labels, reference_style, ref_level)
}


# ---- Spanner builder (structured) ----------------------------------------

# ---- Engine helpers (shared by output_excel / output_gt / ...) ----------

# Excel `numfmt` code from precision + p_style.
#   precision = 0L   -> "0" (integer display)
#   precision = N    -> "0.<N zeros>" (e.g., "0.00")
#   p_style = "apa"  -> "#.<N zeros>" so leading-zero "0" is dropped
#                       on the displayed value (".005" not "0.005")
#   signed = TRUE    -> "+0.00;-0.00;0.00": the explicit sign of a
#                       nested-comparison difference (.NESTED_SIGNED_TOKENS),
#                       an exact zero unsigned
#   suffix = " (1, 29)" -> '0.00" (1, 29)"': a literal after the number,
#                       the df of a change test, so the cell keeps its
#                       value and displays what the console prints
# `decimal_mark` is irrelevant: Excel format codes always use "."
# internally; the rendered separator follows the cell's locale.
#   group = TRUE     -> "#,##0.00": a number under `spicy_style(big_mark = )`,
#                       its integer part grouped by Excel in the separator
#                       of its own locale (see `.excel_count_group()`);
#                       combines with `signed` and `suffix`, never with a
#                       p-value
.excel_numfmt <- function(
  precision,
  p_style,
  signed = FALSE,
  suffix = NULL,
  group = FALSE
) {
  if (length(suffix) == 1L && nzchar(suffix)) {
    sections <- strsplit(
      .excel_numfmt(precision, p_style, signed, group = group),
      ";"
    )[[1L]]
    return(paste0(sections, "\"", suffix, "\"", collapse = ";"))
  }
  if (isTRUE(signed)) {
    fmt <- .excel_numfmt(precision, NULL, group = group)
    return(paste0("+", fmt, ";-", fmt, ";", fmt))
  }
  precision <- as.integer(precision)
  if (is.na(precision) || precision < 0L) {
    precision <- 0L
  }
  # A p-value is never grouped: it is below 1.
  int <- if (isTRUE(group) && !identical(p_style, "apa")) "#,##0" else "0"
  if (precision == 0L) {
    return(int)
  }
  zeros <- strrep("0", precision)
  if (identical(p_style, "apa")) {
    return(paste0("#.", zeros))
  }
  paste0(int, ".", zeros)
}

# Whether a number's Excel cell groups its digits: only under
# `spicy_style(big_mark = )`, and never for a degree of freedom. The
# cell stays a number; Excel writes the separator of its own locale,
# not the character of the style.
.excel_count_group <- function(is_count = TRUE) {
  isTRUE(is_count) && !is.null(.style_big_mark())
}

# The same question for a cell of a regression table: every number but a
# degree of freedom and a p-value, the body column's token deciding,
# else the fit-statistic row's.
.excel_regression_group <- function(token, fit_stat = NULL) {
  .excel_count_group(
    if (is.null(fit_stat)) {
      !isTRUE(
        token %in%
          c(
            "df",
            "ame_df",
            "p",
            "p_adj",
            "ame_p",
            "partial_p",
            "rmst_p",
            "risk_diff_p"
          )
      )
    } else {
      !isTRUE(fit_stat %in% "p_change")
    }
  )
}

# Below-threshold display text used in p-columns when |p| < threshold.
# Example: threshold = 0.001 -> "<.001" (US) or "<0,001" (EU).
#
# `p_style` is the COLUMN's own token, frozen when the table was built.
# It has to be, and not a fresh question to the style layer: the cells
# above and below the floor belong to one column and cannot disagree
# about the leading zero, and the column's token is the only thing that
# survives being handed to an engine. With no token (a caller that has
# none), the style and the mark answer as they do everywhere else.
.below_threshold_text <- function(
  threshold,
  decimal_mark = ".",
  p_style = NULL
) {
  if (is.null(threshold) || !is.finite(threshold) || threshold <= 0) {
    return(NULL)
  }
  keep_zero <- if (is.null(p_style)) {
    .style_p_leading_zero(decimal_mark)
  } else {
    identical(p_style, "standard")
  }
  paste0(
    "<",
    .strip_leading_zero(
      .format_p_floor(threshold, decimal_mark),
      decimal_mark,
      keep_zero
    )
  )
}

# Render a single cell of the structured body to its display string,
# applying precision, APA p-style (drop leading zero), the en-dash of a
# reference / undefined cell, and below-threshold "<.001" overrides.
# Used by engines that drive their formatters via pre-formatted strings
# (flextable, tinytable, Excel, clipboard, console-from-structured).
#
# `status` is the cell's own semantics (`cell_status`, v3): "reference"
# and "undefined" both display the en-dash, "" defers to the value --
# and an NA value with no status is an ABSENT cell, which displays
# blank. The caller passes the cell's status, never a row index: a cell
# is what it is regardless of where its row sits.
.cell_to_string <- function(
  val,
  row_idx,
  col_meta_entry,
  status = "",
  decimal_mark = ".",
  star = ""
) {
  # Per-cell display override (composite cells: the "events/total" counts).
  # It outranks every rule below, including the en-dash -- the override
  # exists precisely because no single number expresses the cell.
  disp <- col_meta_entry[["display_cells"]]
  if (!is.null(disp) && length(disp) >= row_idx && !is.na(disp[[row_idx]])) {
    return(disp[[row_idx]])
  }
  # "reference": no estimate by design, in THIS block and THIS model.
  # "undefined": the statistic applies but no number expresses it (the
  # SE of a variance component, a fit statistic undefined for this
  # model's class in a mixed table).
  if (nzchar(status)) {
    return(spicy_str("cell_undefined"))
  }
  cfmt <- .resolve_cell_fmt(col_meta_entry, row_idx)
  if (is.na(val)) {
    # Absent: the term / statistic does not exist for this cell.
    return("")
  }
  # Fixed-effects disclosure cells are numeric-encoded in the
  # structured body (1 = absorbed, 0 = not, NA = non-fixest model) but
  # every string-driven engine (tinytable, flextable / Word, Excel,
  # console-from-structured) must DISPLAY the etable / esttab text
  # standard -- a raw "1" would read like a coefficient.
  if (identical(cfmt$fit_stat, "fixed_effects")) {
    return(.reg_fe_cell_label(if (val >= 0.5) .REG_FE_YES else .REG_FE_NO))
  }
  # Significant-digits columns (MCSE): mirror the console renderer's
  # formatC g-style -- a fixed decimal count misleads across
  # coefficient scales.
  if (!is.null(cfmt$signif)) {
    out <- sub(
      "\\.$",
      "",
      formatC(
        val,
        digits = as.integer(cfmt$signif),
        format = "g",
        flag = "#",
        decimal.mark = "."
      )
    )
    if (!identical(decimal_mark, ".")) {
      out <- sub(".", decimal_mark, out, fixed = TRUE) # nocov
    }
    return(out)
  }
  if (!is.null(cfmt$threshold) && is.finite(val) && val < cfmt$threshold) {
    return(.below_threshold_text(cfmt$threshold, decimal_mark, cfmt$p_style))
  }
  # A p-value's decimal count can depend on its own size: a theme's
  # `p_bands` ("three decimals below .01, two otherwise") or its
  # `p_sigfig` (The Lancet's two significant figures capped at four
  # decimals). `format_p_value()` -- the console's formatter -- asks
  # `.style_p_decimals()` that question; this path used to take the
  # column's flat precision instead, so every string-driven surface
  # (tinytable, gt, flextable, Excel, clipboard, `inline()`) printed a
  # Lancet p as `0.1634` where the console printed `0.16`. A p column
  # is the one that carries a floor: `pd` shares `p_style` but is a
  # posterior probability, not a p-value, and takes no bands.
  precision <- cfmt$precision
  if (!is.null(cfmt$threshold)) {
    precision <- .style_p_decimals(val, precision)
  }
  # A fit-statistic row is a count by its own token, as in the console:
  # an AIC in the Events/total column keeps its decimals.
  is_count <- if (is.null(cfmt$fit_stat)) {
    isTRUE(col_meta_entry$token %in% c("n", "n_events"))
  } else {
    # "added_count": a row of `add_rows` whose numbers are all whole.
    isTRUE(cfmt$fit_stat %in% c(.COUNT_FIT_TOKENS, "added_count"))
  }
  # A nested-comparison difference (Delta R^2, Delta AIC, ...) carries
  # its sign, as in the console: the token set is the shared one.
  # A degree of freedom never takes the thousands separator.
  is_df <- is.null(cfmt$fit_stat) &&
    (isTRUE(col_meta_entry$token %in% c("df", "ame_df")) ||
      isTRUE(col_meta_entry$is_df))
  s <- if (isTRUE(cfmt$fit_stat %in% .NESTED_SIGNED_TOKENS)) {
    format_signed(val, precision, decimal_mark)
  } else if (is_df) {
    formatC(val, format = "f", digits = precision, decimal.mark = decimal_mark)
  } else if (is_count) {
    .fmt_count(val, precision, decimal_mark)
  } else if (
    !is.null(cfmt$fit_stat) ||
      isTRUE(col_meta_entry$token %in% c("n", "n_events"))
  ) {
    # Fit statistics and counts never turn scientific (format_fixed()).
    format_fixed(val, precision, decimal_mark)
  } else {
    # An interval bound keeps the sign of a zero, as in the console.
    format_number(
      val,
      precision,
      decimal_mark,
      signed_zero = isTRUE(cfmt$bound)
    )
  }
  if (identical(cfmt$p_style, "apa")) {
    s <- sub("^0(?=[\\.,])", "", s, perl = TRUE)
    s <- sub("^-0(?=[\\.,])", "-", s, perl = TRUE)
  }
  # Significance stars suffix the displayed estimate, exactly as the
  # console renderer does -- the footer legend documents markers that
  # must exist in the body.
  if (nzchar(star)) {
    s <- paste0(s, star)
  }
  s
}

# Pad each cell of a (display) CHAR body with figure-spaces (U+2007)
# so every cell in a numeric column has the same width on both sides
# of the decimal mark. With center-aligned (or right-aligned) padded
# cells of uniform width, decimal points line up vertically -- the
# manual equivalent of gt's `cols_align_decimal()` and tinytable's
# `style_tt(align = "d")` for engines that lack a native decimal-align
# primitive (flextable).
#
# Padding rules (per numeric column, applied across rows):
#   * cells WITH a decimal mark: pad LHS to max_LHS with leading
#     figure-spaces; pad RHS to max_RHS with trailing figure-spaces.
#   * cells WITHOUT a decimal mark (e.g. integer "32"): pad LHS, then
#     insert a regular space at the decimal column position, then pad
#     trailing figure-spaces to mimic the missing RHS digits' width.
#   * en-dash, blank, and other non-numeric tokens: left as-is (they
#     will center-align in the column without a decimal anchor).
#
# `decimal_mark` is read from the structured format spec ("." or ",").
#
# `skip` lists the cells an engine merges (`fit_stats_layout =
# "merged"`, specs of `.reg_fit_merge_specs()`): they are left out of
# their column, so the column aligns on its coefficients alone. The
# merged cells of one model (one block of consecutive fit rows under the
# same first column: a stacked table gives one per panel and model) are
# padded among themselves by the same rules, so that, centered, their
# decimal marks line up under the model.
#
# `phantom = TRUE` (the rich engines) turns each padding character into
# a phantom of the character it stands for, and the letters that mark
# significance into superscripts (`.reg_phantom_body()`,
# R/cells_rich.R): the cells come back with the marks each engine writes
# in its markup. FALSE keeps the figure spaces.
.pad_for_decimal_align <- function(
  body,
  struct,
  skip = list(),
  phantom = FALSE
) {
  decimal_mark <- struct$format_spec$decimal_mark
  # The groups of cells padded together, for the phantoms.
  pad_rows <- vector("list", ncol(body))
  pad_stars <- vector("list", ncol(body))
  # The header rows of a stacked table hold column labels, and the
  # Outcome row the label of each model, not numbers: neither measured
  # nor padded, as in the console.
  header <- logical(nrow(body))
  if (length(struct$body[[".row_role"]]) == nrow(body)) {
    header <- struct$body[[".row_role"]] %in% c("header", "outcome")
  }
  merged <- matrix(FALSE, nrow(body), ncol(body))
  for (sp in skip) {
    merged[sp$row, sp$cols] <- TRUE
  }

  # The text of the rows below the coefficients ("Yes", a row of
  # `add_rows`) is neither measured nor padded: the engine centers it in
  # its column, as the console centers it (`.reg_align_with_text()`).
  bottom <- logical(nrow(body))
  if (length(struct$body[[".row_role"]]) == nrow(body)) {
    bottom[.reg_bottom_rows(struct$body)] <- TRUE
  }
  for (j in seq_along(body)) {
    if (j == 1L) {
      next
    } # Variable column stays as-is
    ignore <- header | merged[, j] | (bottom & .reg_is_text_cell(body[[j]]))
    # An interval in one cell (`ci_layout = "joined"`) aligns its brackets
    # and both bounds, as in the console (`align_ci_strings()`), among the
    # joined cells of its column; the other cells pad as numbers.
    meta <- struct$col_meta[[names(body)[[j]]]]
    fmts <- if (!is.null(meta$ci_joined) || !is.null(meta$row_fmt)) {
      lapply(seq_len(nrow(body)), function(i) .resolve_cell_fmt(meta, i))
    } else {
      vector("list", nrow(body))
    }
    # A cell that sets statistics after its estimate (`parts` of its
    # format, `ci_layout` / `se_layout = "inline"`): each part is aligned
    # among the cells of its column -- the estimates with the other
    # numbers of the column, on their decimal mark, the SEs on theirs,
    # the intervals on their brackets -- and the parts are put back
    # together, a missing part as figure spaces of its width.
    # A stack whose panels are laid out differently (`pad_groups`, one
    # group of rows per panel, R/stack_render.R) pads these cells panel by
    # panel, as the console keeps the alignment of each panel: aligned
    # together, the parts of the narrower panel would take blanks inside
    # their delimiters.
    groups <- struct$pad_groups %||% list(seq_len(nrow(body)))
    # The interval on a row below its estimate (`below` of its format,
    # `ci_layout = "below"`) is first aligned on its brackets among the
    # intervals of its column; then it pads with the column's numbers, on
    # the decimal mark of its lower bound, its bracket outside. An SE below
    # pads alike, its parenthesis outside.
    below_ci <- vapply(
      fmts,
      function(f) identical(f$below$kind, "ci"),
      logical(1)
    ) &
      !ignore &
      !is.na(body[[j]]) &
      nzchar(body[[j]])
    for (g in groups) {
      at <- g[below_ci[g]]
      if (length(at) == 0L) {
        next
      }
      d <- fmts[[at[[1L]]]]$below
      body[[j]][at] <- align_ci_strings(
        body[[j]][at],
        decimal_mark = decimal_mark,
        pad_char = intToUtf8(0x2007L),
        brackets = d$brackets,
        sep = d$sep
      )
    }
    # A statistic below its estimate with no decimal mark (`digits = 0`)
    # sets its units under the estimate's (`split`).
    below <- vapply(fmts, function(f) !is.null(f$below), logical(1))
    split <- if (any(below)) below
    # The significance marker of each cell, which the padding takes off
    # an integer as it is (`.star_marked()`).
    stars <- struct$stars$markers[[names(body)[[j]]]]
    if (length(stars) != nrow(body)) {
      stars <- NULL
    }
    parts <- lapply(fmts, function(f) f$parts)
    inl <- !vapply(parts, is.null, logical(1)) & !ignore
    pad_rows[[j]] <- lapply(
      if (any(inl)) groups else list(seq_len(nrow(body))),
      function(g) g[!ignore[g]]
    )
    pad_stars[j] <- list(stars)
    if (any(inl)) {
      for (g in groups) {
        body[[j]][g] <- .pad_inline_cells(
          body[[j]][g],
          parts[g],
          inl[g],
          ignore[g],
          decimal_mark,
          split = split[g],
          stars = stars[g]
        )
      }
      next
    }
    delims <- lapply(fmts, function(f) f$joined)
    joined <- !vapply(delims, is.null, logical(1)) &
      !ignore &
      !is.na(body[[j]]) &
      nzchar(body[[j]])
    for (g in groups) {
      at <- g[joined[g]]
      if (length(at) == 0L) {
        next
      }
      d <- delims[[at[[1L]]]]
      body[[j]][at] <- align_ci_strings(
        body[[j]][at],
        decimal_mark = decimal_mark,
        pad_char = intToUtf8(0x2007L), # figure space, as below
        brackets = d$brackets,
        sep = d$sep
      )
    }
    body[[j]] <- .pad_decimal_cells(
      body[[j]],
      ignore | joined,
      decimal_mark,
      split = split,
      stars = stars
    )
  }

  # The merged cells, one group per model and block of fit rows. The
  # value sits in the first column of the span.
  if (length(skip) > 0L) {
    first <- vapply(skip, function(sp) as.integer(sp$cols[[1L]]), integer(1))
    rows <- vapply(skip, function(sp) as.integer(sp$row), integer(1))
    for (j in unique(first)) {
      r <- sort(unique(rows[first == j]))
      for (g in split(r, cumsum(c(1L, diff(r) != 1L)))) {
        body[[j]][g] <- .pad_decimal_cells(
          body[[j]][g],
          header[g] | .reg_is_text_cell(body[[j]][g]),
          decimal_mark
        )
        pad_rows[[j]] <- c(
          pad_rows[[j]],
          list(g[!(header[g] | .reg_is_text_cell(body[[j]][g]))])
        )
      }
    }
  }
  if (phantom) {
    body <- .reg_phantom_body(body, pad_rows, pad_stars)
  }
  body
}

# The padding of a column whose cells `inl` hold their estimate's SE or
# interval, the parts of each in `parts` (`.reg_engine_view()`): the
# estimates are padded with the column's other cells, the SEs among
# themselves, the intervals by `align_ci_strings()`; a cell without a part
# takes figure spaces of its width, so the parts line up down the column.
.pad_inline_cells <- function(
  col_vals,
  parts,
  inl,
  ignore,
  decimal_mark,
  split = NULL,
  stars = NULL
) {
  fig <- "\u2007"
  n <- length(col_vals)
  est <- col_vals
  est[inl] <- vapply(parts[inl], `[[`, character(1), "est")
  est <- .pad_decimal_cells(
    est,
    ignore,
    decimal_mark,
    split = split,
    stars = stars
  )
  # The parts follow the estimates, not the widest cell of the column (a
  # change test with its df): the room the cells with parts share on the
  # right of their estimates is taken off.
  spare <- nchar(est[inl]) - nchar(sub(paste0(fig, "+$"), "", est[inl]))
  est[inl] <- substr(est[inl], 1L, nchar(est[inl]) - min(spare))
  tail <- character(n)
  for (k in c("se", "ci")) {
    got <- inl & !vapply(parts, function(p) is.null(p[[k]]), logical(1))
    if (!any(got)) {
      next
    }
    v <- character(n)
    v[got] <- vapply(parts[got], `[[`, character(1), k)
    on <- got & nzchar(v)
    if (identical(k, "ci") && any(on)) {
      d <- parts[[which(got)[[1L]]]]
      v[on] <- align_ci_strings(
        v[on],
        decimal_mark = decimal_mark,
        pad_char = fig,
        brackets = d$brackets,
        sep = d$sep
      )
    } else if (any(on)) {
      # An SE is aligned inside its parentheses on the left; the padding
      # on its right (a wider SE in scientific notation) goes after the
      # closing parenthesis.
      d <- parts[[which(got)[[1L]]]]$se_brackets %||% c("(", ")")
      v[on] <- .pad_decimal_cells(v[on], logical(sum(on)), decimal_mark)
      core <- sub(paste0(fig, "+$"), "", v[on])
      v[on] <- paste0(
        d[[1L]],
        core,
        d[[2L]],
        strrep(fig, nchar(v[on]) - nchar(core))
      )
    }
    w <- max(0L, nchar(v[on]))
    v[!on] <- strrep(fig, w)
    tail <- paste0(tail, fig, v)
  }
  filled <- !ignore & !is.na(col_vals) & nzchar(col_vals)
  out <- est[filled]
  out[inl[filled]] <- paste0(out[inl[filled]], tail[filled & inl])
  # One width for every cell, so that an engine centering them keeps the
  # parts in line.
  w <- nchar(out)
  col_vals[filled] <- paste0(out, strrep(fig, max(0L, w) - w))
  col_vals
}

# Pad one group of cells (a column, or the merged fit cells of a model)
# by the rules above; `ignore` marks the cells left as they are. `split`
# marks the statistics set under their estimate (`se_layout` / `ci_layout
# = "below"`): one with no decimal mark, "(36)" or "[-204, -58]", ends its
# integer part with its first number, and the sign after it takes the
# place of the mark (`decimal_align_strings(split_number = )`). NULL (the
# default) splits no cell. `stars` is the significance marker of each cell
# ("" for none, `struct$stars$markers`), NULL when there is none: an
# integer with its marker puts the marker after its units
# (`.star_marked()`).
.pad_decimal_cells <- function(
  col_vals,
  ignore,
  decimal_mark,
  split = NULL,
  stars = NULL
) {
  fig_space <- "\u2007" # U+2007 figure space (digit-width)
  # The undefined / reference glyph, from the registry: the padder has
  # to recognize the very mark the cell formatter wrote (Chicago /
  # NEJM / JAMA tabular "not applicable").
  na_dash <- spicy_str("cell_undefined")
  starred <- .star_marked(
    sub(" \\([^()]*\\)$", "", col_vals),
    stars,
    decimal_mark
  )
  # Compute per-cell LHS / RHS widths for decimal-bearing cells.
  lhs <- character(length(col_vals))
  rhs <- character(length(col_vals))
  for (i in seq_along(col_vals)) {
    v <- col_vals[i]
    if (is.na(v) || !nzchar(v) || identical(v, na_dash) || ignore[i]) {
      next
    }
    # A test cell carries its df after the number, "12 (1, 29)": the
    # mark is looked for before them, and they go to the right-hand
    # part, their space in the place of the mark.
    core <- sub(" \\([^()]*\\)$", "", v)
    pos <- regexpr(decimal_mark, core, fixed = TRUE)
    if (pos < 0L && .pad_split_cell(v, split[i])) {
      core <- regmatches(v, regexpr(paste0("^[^0-9]*", .int_run()), v))
      lhs[i] <- core
      rhs[i] <- substring(v, nchar(core) + 2L)
    } else if (starred[i]) {
      # An integer with its stars: the stars after the units.
      lhs[i] <- substr(core, 1L, nchar(core) - nchar(stars[i]))
      rhs[i] <- substring(v, nchar(lhs[i]) + 2L)
    } else if (pos < 0L) {
      # No decimal mark -- integer-only or special token.
      lhs[i] <- core
      rhs[i] <- substring(v, nchar(core) + 2L)
    } else {
      lhs[i] <- substring(v, 1L, pos - 1L)
      rhs[i] <- substring(v, pos + 1L)
    }
  }
  # Max widths only consider cells that actually have either side --
  # blank cells contribute nothing and stay un-padded.
  max_lhs <- max(0L, nchar(lhs))
  max_rhs <- max(0L, nchar(rhs))
  if (max_lhs == 0L && max_rhs == 0L) {
    return(col_vals)
  }
  # The thousands separators of a count (`spicy_style(big_mark = )`) are
  # counted apart from the digits: a shorter cell takes a space of their
  # width for each one it lacks. All zero by default.
  marks <- .big_marks_in(lhs, decimal_mark)
  mark_pad <- .big_mark_pad(fig_space)
  max_marks <- max(0L, marks)
  max_lhs <- max(0L, nchar(lhs) - marks)
  pad_marks <- function(i) strrep(mark_pad, max_marks - marks[i])

  for (i in seq_along(col_vals)) {
    v <- col_vals[i]
    if (is.na(v) || !nzchar(v) || ignore[i]) {
      next
    }
    # Phase 7c24 (item g): en-dash cells (factor reference rows /
    # "not applicable" placeholders) used to skip the padding
    # entirely, so gt centered them in the column instead of
    # aligning to the decimal-mark anchor used by the numeric
    # cells. Treat the en-dash as a 1-glyph "integer" token: pad
    # LHS to (max_lhs - 1) figure-spaces, the dash itself takes
    # the units position, a digit-width space stands in for the
    # decimal mark, and the RHS is padded to max_rhs figure-spaces.
    # The dash now sits visually at the units column, aligned with
    # the leftmost digit of the longest numeric value -- the
    # publication-grade decimal alignment Stata / SAS use for
    # missing cells.
    if (identical(v, na_dash)) {
      pad_lhs <- paste0(
        strrep(fig_space, max(0L, max_lhs - 1L)),
        strrep(mark_pad, max_marks)
      )
      pad_rhs <- strrep(fig_space, max_rhs)
      col_vals[i] <- paste0(pad_lhs, na_dash, fig_space, pad_rhs)
      next
    }
    pos <- regexpr(decimal_mark, sub(" \\([^()]*\\)$", "", v), fixed = TRUE)
    pad_lhs <- paste0(
      strrep(fig_space, max_lhs - (nchar(lhs[i]) - marks[i])),
      pad_marks(i)
    )
    pad_rhs <- strrep(fig_space, max_rhs - nchar(rhs[i]))
    if (pos < 0L && (.pad_split_cell(v, split[i]) || starred[i])) {
      # A split cell, or an integer with its stars: the sign after its
      # first number in the place of the mark.
      slot <- substr(v, nchar(lhs[i]) + 1L, nchar(lhs[i]) + 1L)
      col_vals[i] <- paste0(pad_lhs, lhs[i], slot, rhs[i], pad_rhs)
    } else if (pos < 0L) {
      # Integer-only cell: pad LHS, then place a digit-width space
      # at the implicit decimal column, then the df if any, then
      # trailing figure-spaces to fill the (absent) RHS digits.
      col_vals[i] <- paste0(pad_lhs, lhs[i], fig_space, rhs[i], pad_rhs)
    } else {
      col_vals[i] <- paste0(pad_lhs, lhs[i], decimal_mark, rhs[i], pad_rhs)
    }
  }
  col_vals
}

# A statistic below its estimate (`split`) with a number in it.
.pad_split_cell <- function(v, split) isTRUE(split) && grepl("[0-9]", v)

# Derive a fully-formatted CHAR body (data.frame) from the structured
# typed body. Used by engines (flextable) whose native APIs are too
# coarse for per-cell precision / APA p / below-threshold overrides,
# and by console / clipboard derivers. The Variable column is preserved
# verbatim; each numeric column is replaced by its display strings.
.format_structured_to_string_body <- function(struct) {
  # Identity columns are metadata, not cells: the string body is what a
  # reader sees, so it carries `Variable` plus the value columns only.
  out <- .struct_display_body(struct$body)
  decimal_mark <- struct$format_spec$decimal_mark
  n_rows <- nrow(out)
  outcome_row <- .struct_outcome_row(struct)
  for (j in seq_along(out)) {
    col_name <- names(out)[j]
    if (j == 1L) {
      next
    } # Variable column stays as-is
    meta <- struct$col_meta[[col_name]]
    col_vals <- out[[j]]
    star_col <- struct$stars$markers[[col_name]]
    status_col <- .struct_cell_status(struct, col_name)
    formatted <- character(n_rows)
    for (i in seq_len(n_rows)) {
      formatted[i] <- .cell_to_string(
        col_vals[i],
        i,
        meta,
        status = status_col[i],
        decimal_mark = decimal_mark,
        star = if (is.null(star_col)) "" else star_col[i]
      )
    }
    # Outcome row (multi-DV): the label text lives in metadata (the typed
    # body stays numeric); overlay it on the model's first sub-column.
    if (
      length(outcome_row) == 1L &&
        col_name %in% names(struct$outcome_labels_by_col)
    ) {
      formatted[outcome_row] <- struct$outcome_labels_by_col[[col_name]]
    }
    out[[j]] <- formatted
  }
  out
}

# The view the rich engines lay out (tinytable, gt, flextable and Word,
# Excel, the clipboard, the panels of a stacked table): a term-level test
# is ONE column, the console's, whose cells print the statistic with its
# df ("18.08 (1, 28)", its `display_cells`). The df columns, kept in the
# typed view for the machine outputs, are dropped, the spanners and the
# interval pairs re-indexed. Each cell of the statistic records its df
# text as the `suffix` of its format (`row_fmt`, read first by
# `.resolve_cell_fmt()`): Excel keeps the number and prints the df
# through its number format, 0.00" (1, 28)", as for a change test.
#
# An interval pair of `ci_layout = "joined"` is ONE column too, named as
# in the console ("95% CI"), headed by the label of its interval and with
# no pair left: its cells are text, "[0.98, 1.54]" in `display_cells`
# (`.reg_ci_joined_cells()`), the dash of a reference or undefined cell
# in `cell_status`, and its values NA. `ci_joined` marks the column with
# the delimiters of its cells, for the decimal padding
# (`.pad_for_decimal_align()`).
.reg_engine_view <- function(struct) {
  meta <- struct$col_meta
  stat_cols <- .reg_test_stat_cols(meta)
  joined <- Filter(function(p) identical(p$layout, "joined"), struct$ci_pairs)
  in_cell <- Filter(function(nm) !is.null(meta[[nm]]$in_cell), names(meta))
  below <- Filter(function(nm) !is.null(meta[[nm]]$below), names(meta))
  if (
    length(stat_cols) == 0L &&
      length(joined) == 0L &&
      length(in_cell) == 0L &&
      length(below) == 0L
  ) {
    return(struct)
  }
  body <- struct$body
  decimal_mark <- struct$format_spec$decimal_mark
  drop <- character(0)
  shown <- names(.struct_display_body(body))
  for (p in joined) {
    ll <- shown[[p$cols[[1L]]]]
    ul <- shown[[p$cols[[2L]]]]
    st_ll <- .struct_cell_status(struct, ll)
    st_ul <- .struct_cell_status(struct, ul)
    status <- ifelse(nzchar(st_ll), st_ll, st_ul)
    cells <- .reg_ci_joined_cells(body, ll, ul, meta, status, p, decimal_mark)
    m <- meta[[ll]]
    m$ci_role <- NULL
    m$ci_pair <- NULL
    m$ci_joined <- list(brackets = p$brackets, sep = p$sep)
    m$display_cells <- if (any(!is.na(cells))) cells
    names(body)[names(body) == ll] <- p$name
    body[[p$name]] <- rep(NA_real_, nrow(body))
    meta[[p$name]] <- m
    meta[[ll]] <- NULL
    struct$cell_status[c(ll, ul)] <- NULL
    if (any(nzchar(status))) {
      struct$cell_status[[p$name]] <- status
    }
    drop <- c(drop, ul)
  }
  # The statistics set on rows of their own below their estimate (`below`
  # of the estimate's meta, `ci_layout` / `se_layout = "below"`): on each
  # row of role "below_se" or "below_ci", the cell of the estimate's column
  # prints the SE between parentheses or the interval of the row above it,
  # in `display_cells`, blank where that model has none or no number
  # expresses it. Its format records its kind and delimiters (`below` of
  # `row_fmt`), on which the padding aligns. The SE and the bounds leave
  # the view.
  role <- body[[".row_role"]]
  parent <- .reg_below_parent(role)
  for (nm in below) {
    g <- meta[[nm]]$below
    m <- meta[[nm]]
    m$below <- NULL
    n <- nrow(body)
    disp <- m$display_cells %||% rep(NA_character_, n)
    m$row_fmt <- lapply(seq_len(n), function(i) .resolve_cell_fmt(m, i))
    if (!is.null(g$se)) {
      st <- .struct_cell_status(struct, g$se)
      for (i in which(role == "below_se")) {
        p <- parent[[i]]
        v <- body[[g$se]][[p]]
        if (!is.na(v) && !nzchar(st[[p]]) && !is.na(body[[nm]][[p]])) {
          disp[[i]] <- paste0(
            g$se_brackets[[1L]],
            .cell_to_string(v, p, meta[[g$se]], decimal_mark = decimal_mark),
            g$se_brackets[[2L]]
          )
        }
        m$row_fmt[[i]]$below <- list(kind = "se")
      }
      drop <- c(drop, g$se)
    }
    if (!is.null(g$ci)) {
      st_lo <- .struct_cell_status(struct, g$ci[[1L]])
      st_ci <- ifelse(
        nzchar(st_lo),
        st_lo,
        .struct_cell_status(struct, g$ci[[2L]])
      )
      cells <- .reg_ci_joined_cells(
        body,
        g$ci[[1L]],
        g$ci[[2L]],
        meta,
        st_ci,
        g,
        decimal_mark
      )
      for (i in which(role == "below_ci")) {
        p <- parent[[i]]
        if (!is.na(body[[nm]][[p]])) {
          disp[[i]] <- cells[[p]]
        }
        m$row_fmt[[i]]$below <- list(
          kind = "ci",
          brackets = g$brackets,
          sep = g$sep
        )
      }
      drop <- c(drop, g$ci)
    }
    m$display_cells <- if (any(!is.na(disp))) disp
    meta[[nm]] <- m
  }
  # The statistics set in the cell of their estimate (`in_cell` of the
  # estimate's meta, `ci_layout` / `se_layout = "inline"`): the cell
  # prints the estimate (its stars after it), its SE between parentheses,
  # then its interval, in `display_cells`. Each such row records its parts
  # in its format (`parts` of `row_fmt`), which the padding aligns one by
  # one. A reference level keeps its dash alone, a row with no statistic
  # (a fit statistic) its own cell. The SE and the bounds leave the view.
  for (nm in in_cell) {
    g <- meta[[nm]]$in_cell
    m <- meta[[nm]]
    m$in_cell <- NULL
    n <- nrow(body)
    status <- .struct_cell_status(struct, nm)
    star <- struct$stars$markers[[nm]] %||% rep("", n)
    cell <- function(col, i, st = "", sr = "") {
      .cell_to_string(body[[col]][[i]], i, meta[[col]], st, decimal_mark, sr)
    }
    est <- vapply(
      seq_len(n),
      function(i) cell(nm, i, status[[i]], star[[i]]),
      character(1)
    )
    se <- se_bare <- ci <- character(n)
    if (!is.null(g$se)) {
      st_se <- .struct_cell_status(struct, g$se)
      se <- vapply(seq_len(n), function(i) cell(g$se, i, st_se[[i]]), "")
      se_bare <- se
      num <- !is.na(body[[g$se]]) & !nzchar(st_se)
      se[num] <- paste0(g$se_brackets[[1L]], se[num], g$se_brackets[[2L]])
      drop <- c(drop, g$se)
    }
    if (!is.null(g$ci)) {
      st_lo <- .struct_cell_status(struct, g$ci[[1L]])
      st_ci <- ifelse(
        nzchar(st_lo),
        st_lo,
        .struct_cell_status(struct, g$ci[[2L]])
      )
      cells <- .reg_ci_joined_cells(
        body,
        g$ci[[1L]],
        g$ci[[2L]],
        meta,
        st_ci,
        g,
        decimal_mark
      )
      ci <- ifelse(is.na(cells), "", cells)
      drop <- c(drop, g$ci)
    }
    # A cell whose estimate is a dash (a reference level, an aliased
    # coefficient) keeps its dash alone. After a number, a part reduced to
    # a dash (an undefined SE or interval) is not printed: its place stays
    # blank in the padding, as in the console (`.reg_inline_compose()`).
    ref <- nzchar(status)
    undefined <- se_bare == spicy_str("cell_undefined")
    se[ref | undefined] <- ""
    se_bare[ref | undefined] <- ""
    ci[ref] <- ""
    disp <- m$display_cells %||% rep(NA_character_, n)
    m$row_fmt <- lapply(seq_len(n), function(i) .resolve_cell_fmt(m, i))
    for (i in which(nzchar(se) | nzchar(ci))) {
      p <- c(est[[i]], se[[i]], ci[[i]])
      disp[[i]] <- paste(p[nzchar(p)], collapse = " ")
      # The SE without its parentheses, which the padding puts back
      # around the aligned number.
      m$row_fmt[[i]]$parts <- list(
        est = est[[i]],
        se = if (!is.null(g$se)) se_bare[[i]],
        ci = if (!is.null(g$ci)) ci[[i]],
        se_brackets = g$se_brackets,
        brackets = g$brackets,
        sep = g$sep
      )
    }
    m$display_cells <- if (any(!is.na(disp))) disp
    m$display_label <- g$label
    meta[[nm]] <- m
  }
  struct$ci_pairs <- Filter(
    function(p) !isTRUE(p$layout %in% c("joined", "inline", "below")),
    struct$ci_pairs
  )
  for (nm in stat_cols) {
    m <- meta[[nm]]
    disp <- m[["display_cells"]]
    m$row_fmt <- lapply(seq_len(nrow(body)), function(i) {
      f <- .resolve_cell_fmt(m, i)
      if (length(disp) >= i && !is.na(disp[[i]]) && is.null(f$suffix)) {
        df <- .reg_test_df(body, nm, i)
        if (length(df) > 0L) {
          f$suffix <- .format_df_suffix(df, decimal_mark)
        }
      }
      f
    })
    meta[[nm]] <- m
    drop <- c(drop, intersect(.reg_df_sub_names(nm), names(body)))
  }
  # The spanners and the interval pairs index the columns of the body as
  # the engines lay it out (`.struct_display_body()`, label column = 1),
  # whatever the place of the identity columns: the new index of each of
  # those columns, NA for a dropped one.
  keep <- !names(.struct_display_body(body)) %in% drop
  at <- cumsum(keep)
  at[!keep] <- NA_integer_
  reindex <- function(idx) {
    idx <- at[as.integer(idx)]
    as.integer(idx[!is.na(idx)])
  }
  struct$body <- body[, !names(body) %in% drop, drop = FALSE]
  struct$col_meta <- meta[!names(meta) %in% drop]
  struct$cell_status <- struct$cell_status[
    !names(struct$cell_status) %in% drop
  ]
  if (!is.null(struct$stars)) {
    struct$stars$markers <- struct$stars$markers[
      !names(struct$stars$markers) %in% drop
    ]
  }
  if (length(struct$spanners) > 0L) {
    struct$spanners <- lapply(struct$spanners, reindex)
  }
  struct$ci_pairs <- lapply(struct$ci_pairs, function(p) {
    p$cols <- reindex(p$cols)
    p
  })
  struct
}

# The cells of an interval in one column (`ci_layout = "joined"`), as the
# console prints them: each bound formatted as in its own column (its
# precision, the sign of a zero), between the brackets and around the
# separator the pair carries. NA where the row has no interval to print:
# a blank cell, or the dash of `status` (a reference level, an undefined
# bound).
.reg_ci_joined_cells <- function(
  body,
  ll,
  ul,
  meta,
  status,
  pair,
  decimal_mark
) {
  lo <- body[[ll]]
  hi <- body[[ul]]
  out <- rep(NA_character_, nrow(body))
  sep <- .ci_sep_between(pair$sep, lo, hi)
  for (i in which(!is.na(lo) & !is.na(hi) & !nzchar(status))) {
    out[[i]] <- paste0(
      pair$brackets[[1L]],
      .cell_to_string(lo[[i]], i, meta[[ll]], decimal_mark = decimal_mark),
      sep,
      .cell_to_string(hi[[i]], i, meta[[ul]], decimal_mark = decimal_mark),
      pair$brackets[[2L]]
    )
  }
  out
}


# Resolve the per-cell precision + p_style for column `col_name` at body
# row index `row_idx`, honoring any fit_stat_overrides recorded by
# build_structured_body() (fit-stat rows can carry per-row precision
# that differs from the column default, e.g. integer "n" in the same
# column as 2-dp coefficients). A stacked table records the format of
# each cell, its panel's, in `row_fmt` (R/stack_render.R): it wins. So
# does the engine view of a term-level test (`.reg_engine_view()`),
# whose cells each carry the df text of their test.
.resolve_cell_fmt <- function(col_meta_entry, row_idx) {
  row_fmt <- col_meta_entry$row_fmt
  if (length(row_fmt) >= row_idx && !is.null(row_fmt[[row_idx]])) {
    return(row_fmt[[row_idx]])
  }
  prec <- col_meta_entry$precision
  p_style <- col_meta_entry$p_style
  threshold <- col_meta_entry$threshold
  fit_stat <- NULL
  suffix <- NULL
  if (!is.null(col_meta_entry$fit_stat_overrides)) {
    for (ov in col_meta_entry$fit_stat_overrides) {
      if (identical(ov$row, row_idx)) {
        prec <- ov$precision %||% prec
        # Every override is a fit-statistic row, whose p style and floor
        # are its own (NULL but for p_change): falling back to the
        # column's would print a negative Delta AIC as "<.001" and strip
        # the leading zero of an R^2 when the table shows only `p`.
        p_style <- ov$p_style
        threshold <- ov$threshold
        fit_stat <- ov$fit_stat %||% NULL
        suffix <- ov$suffix
        break
      }
    }
  }
  list(
    precision = prec,
    p_style = p_style,
    threshold = threshold,
    fit_stat = fit_stat,
    signif = col_meta_entry$signif,
    # The df text of a change test, the literal of its Excel format.
    suffix = suffix,
    # An interval bound, which keeps the sign of a zero. Per row, because
    # a stacked table puts the cells of several panels in one column.
    bound = !is.null(col_meta_entry$ci_role),
    # An interval in one cell (`ci_layout = "joined"`): the delimiters of
    # the cell, which the padding aligns on, NULL elsewhere. Per row, for
    # the same reason.
    joined = col_meta_entry$ci_joined
  )
}

.build_structured_spanners <- function(struct_col_names, expanded, label_map) {
  if (is.null(label_map) || !any(nzchar(label_map))) {
    return(NULL)
  }
  labels <- unique(unname(label_map))
  if (length(labels) <= 1L) {
    return(NULL)
  }
  # nocov start: unreachable defensive twin of the `label_map` guard above --
  # passing `any(nzchar(label_map))` means `labels` (its unique values)
  # retains at least one non-empty string, so this can never be TRUE.
  if (!any(nzchar(labels))) {
    return(NULL)
  }
  # nocov end

  # One model_id per structured column, in column order, behind a
  # leading NA for the Variable column the indices count.
  model_id_at_col <- c(
    NA_character_,
    vapply(expanded, function(e) e$cs$model_id, character(1))
  )
  out <- .model_spanner_ranges(model_id_at_col, label_map)
  # nocov start: every label in `labels` comes from a model that is also
  # in `expanded`, so each label matches at least its own model and `out`
  # can never be empty here for a consistent label_map. Defensive guard.
  if (length(out) == 0L) {
    return(NULL)
  }
  # nocov end
  out
}
