# -- Internal helpers for per-row association measure -------------------------

# The name of an association measure, as the note of a table of mixed
# measures gives it ("Phi: smoking. Cramer's V: education."), and as the
# header of a measure without a symbol shows it (`.assoc_symbol_key()`).
.assoc_label <- function(measure) {
  switch(
    measure,
    cramer_v = spicy_str("stat_cramer_v"),
    phi = spicy_str("stat_phi"),
    tau_b = spicy_str("stat_tau_b"),
    tau_c = spicy_str("stat_tau_c"),
    gamma = spicy_str("stat_gamma"),
    somers_d = spicy_str("stat_somers_d"),
    lambda = spicy_str("stat_lambda"),
    measure
  )
}

# Frozen twin of the header: the COLUMN NAME a measure gives the
# displayed table (`output = "data.frame"`, the typed view), its symbol
# when it has one, as the difference column of `table_continuous_lm()` is
# named by its header, its name otherwise. Typed here rather than read
# from the registry -- the programmatic contract never follows the
# display language (decision 13), and a symbol is the same in every
# language. The two must agree at the English default; nothing but the
# pin in test-i18n.R can catch a drift.
.assoc_key <- function(measure) {
  switch(
    measure,
    cramer_v = "V",
    phi = "\u03C6",
    tau_b = "\u03C4b",
    tau_c = "Stuart's Tau-c",
    gamma = "\u03B3",
    somers_d = "Somers' D",
    lambda = "Lambda",
    measure
  )
}

# The registry key of the symbol that heads the measure column when every
# variable carries the same measure (decision of 2026-10-24), as
# `table_continuous_lm()` heads its column with d or g. NULL for a measure
# without one, whose name heads the column.
.assoc_symbol_key <- function(measure) {
  switch(
    measure,
    cramer_v = "header_assoc_cramer_v",
    phi = "header_assoc_phi",
    tau_b = "header_assoc_tau_b",
    gamma = "header_assoc_gamma",
    NULL
  )
}

# Every measure key `.assoc_label()` knows, in the order the registry
# lists them. Used to build the defensive note-parsing pattern below from
# the labels themselves, so the pattern can never fall behind them.
.assoc_measure_keys <- c(
  "cramer_v",
  "phi",
  "gamma",
  "tau_b",
  "tau_c",
  "somers_d",
  "lambda"
)

# -- Frozen column keys of the categorical family -----------------------------
#
# The public column name, the `col_meta` index, the value of `long$group`
# and the `total_group` attribute are one frozen English contract that
# user code indexes into (decision 13). These constants name it once so a
# read path can compare key against key instead of re-typing the string.
# The displayed HEADER is a separate layer, resolved from the registry
# into `col_meta$display_label`; the two never share a literal.
#
# `$Variable` / `$p` accessors are left as they are: `$` on a data.frame
# is unmistakably a column access, and spelling it `[[.CAT_KEY_P]]` would
# cost more in noise than it buys in intent.
.CAT_KEY_VARIABLE <- "Variable"
.CAT_KEY_P <- "p"
.CAT_MARGIN_KEY <- "Total"
.CAT_KEY_CI_LL <- "CI lower"
.CAT_KEY_CI_UL <- "CI upper"
.CAT_KEY_EFFECT_SIZE <- "Effect size"
# The standardized-mean-difference column. A NEW KIND of key for this
# family: `.CAT_KEY_EFFECT_SIZE` above is not a fixed column name (the
# measure column is named after the measure when a single one is used,
# and only collapses to the generic name on mixed measures), so "SMD" is
# the first effect column here with a name that never moves -- and it
# sits right beside one that does. Its header is `header_smd`, the ONE
# registry key shared with `.CON_KEY_SMD` of the continuous family.
.CAT_KEY_SMD <- "SMD"

# The `<group> n` / `<group> %` key pair. `paste0()`, not `sprintf()`:
# these compose a KEY, so the composition rule must not change with the
# display language -- and `paste0()` recycles a zero-length group vector
# to `" n"` where `sprintf()` would drop it.
.cat_key_n <- function(g) paste0(g, " n")
.cat_key_pct <- function(g) paste0(g, " %")

# Display labels for the same pair. Here the registry decides: these are
# HEADERS, not keys. `sprintf("%s %s", g, "n")` is `paste0(g, " n")`
# character for character at the English default, and a "%" inside a
# group name is safe because it travels as an argument, not a template.
.cat_label_n <- function(g) {
  spicy_fmt("header_group_qualified", g, spicy_str("header_n_lower"))
}

.cat_label_pct <- function(g) {
  spicy_fmt("header_group_qualified", g, spicy_str("header_percent_symbol"))
}

# Display label of a group column. Group levels are DATA and travel
# verbatim; the margin is the one member of `group_levels` that is a word
# of ours, whatever its key (see `.cat_margin_key()`): a level displayed
# with the margin's label is refused before any header is built, so the
# margin never needs another word to stand apart.
#
# One resolver for every engine: split it and the margin would translate
# in some outputs and not in others. `sizes`, the `header_n` of a table
# built under `spicy_style(sample_size = "header")`, adds the n of the
# group to its header ("Female (n = 620)"); the typed view and the machine
# outputs pass none.
.cat_group_label <- function(g, margin_key = NULL, sizes = NULL) {
  label <- if (
    length(margin_key) == 1L &&
      !is.na(margin_key) &&
      identical(g, margin_key)
  ) {
    spicy_str("header_margin_total")
  } else {
    g
  }
  .sample_size_header_label(label, g, sizes)
}

# The KEY of the margin column of `table_categorical()`, its survey twin
# and `table_multiresponse()`, and the refusal of a margin whose label one
# of the group columns displays.
#
# `shown` are the group columns the table displays: the levels of `by`,
# and the column of missing values when there is one (`missing_label`).
# With `check`, a margin labeled like one of them is refused
# (`.abort_label_collision()`): the reader could not tell the two columns
# apart, and a numbered suffix on either would be an artifact.
#
# The key is another matter. It names the columns of the machine outputs
# ("Total n") and is frozen English, so a level "Total" displayed beside a
# margin relabeled through `options(spicy.labels)` still holds the key
# "Total": the margin then takes the first free "Total_<i>", the repair
# `make.unique()` makes on names, displayed under the margin's label and
# recorded where the outputs name it (`total_group`, `margin_key`). The
# repair runs without `check` too, so that a key never matches a group
# the reading code would mistake for the margin.
.cat_margin_key <- function(
  shown,
  by_name,
  check = TRUE,
  missing_label = NA_character_,
  call = rlang::caller_env()
) {
  if (check) {
    label <- spicy_str("header_margin_total")
    if (identical(label, missing_label)) {
      spicy_abort(
        c(
          sprintf(
            "The column spicy adds for the missing values of `%s` and the margin column have the same label, %s.",
            by_name,
            .quote_val(label)
          ),
          "i" = "Give one of them another label: `options(spicy.labels = list(header_margin_total = \"All\"))`."
        ),
        class = c("spicy_label_collision", "spicy_invalid_input"),
        call = call
      )
    }
    if (label %in% shown) {
      .abort_label_collision(
        label,
        by_name,
        "level",
        "the margin column spicy adds",
        "column",
        "header_margin_total",
        "All",
        call = call
      )
    }
  }
  key <- .CAT_MARGIN_KEY
  idx <- 1L
  while (key %in% shown) {
    key <- paste0(.CAT_MARGIN_KEY, "_", idx)
    idx <- idx + 1L
  }
  key
}

# The row of missing values of one variable, before it is appended
# (`.add_missing_level()`): refused when the variable displays a level
# with its label (`.abort_label_collision()`), an observed level or a
# declared one that `factor_levels = "all"` displays with no observation.
# Otherwise a declared level with that label and no observation is not
# displayed, so it is dropped: the two cannot share one factor.
# `levels_keep` names levels by their label and cannot tell the two rows
# apart, so it does not lift the refusal.
.cat_missing_row_guard <- function(
  x,
  missing_label,
  var,
  factor_levels = "observed",
  call = rlang::caller_env()
) {
  if (!missing_label %in% levels(x)) {
    return(x)
  }
  if (
    any(x == missing_label, na.rm = TRUE) || identical(factor_levels, "all")
  ) {
    .abort_label_collision(
      missing_label,
      var,
      "level",
      "the row spicy adds for missing values",
      "row",
      "row_missing_level",
      "(Not stated)",
      call = call
    )
  }
  factor(
    x,
    levels = setdiff(levels(x), missing_label),
    ordered = is.ordered(x)
  )
}

# The Total row of `total_row = TRUE` closes the block of `var` under the
# label of the margin (`header_margin_total`): a row the variable displays
# with that label, among `levels`, is refused, as a level of `by` beside
# the margin column is (`.cat_margin_key()`).
.cat_total_row_guard <- function(
  levels,
  var,
  label,
  call = rlang::caller_env()
) {
  if (label %in% levels) {
    .abort_label_collision(
      label,
      var,
      "level",
      "the Total row spicy adds",
      "row",
      "header_margin_total",
      "All",
      call = call
    )
  }
  invisible(NULL)
}

# The rows of a block, in display order, from its rows `sv` of the compute
# frame: the levels `keep` keeps (all of them when it is NULL), then the
# Total row, flagged in `.total_row`, which `levels_keep` does not filter:
# it is not a level.
.cat_block_levels <- function(sv, keep = NULL) {
  tot <- unique(sv$level[sv$.total_row %in% TRUE])
  lv <- setdiff(unique(sv$level), tot)
  if (!is.null(keep)) {
    lv <- intersect(keep, lv)
  }
  c(lv, tot)
}

# A percentage on the observed values (`percent_base = "valid"`): `n` of
# the `base` observed values of a column that holds `all` rows. A column
# with no observed value has no base: an empty one (no row at all) keeps
# the 0 of the empty columns of "total", and one that holds only missing
# values gets NA, the undefined cell.
.cat_valid_pct <- function(n, base, all) {
  if (base > 0) {
    100 * n / base
  } else if (all > 0) {
    NA_real_
  } else {
    0
  }
}

# The columns a select-less call tabulates, among `select_names` (the
# `everything()` default, its role and design columns left out): the
# categorical ones, factor, character, logical and labelled. A number, a
# date or a list column is left to an explicit `select`. Shared by
# `table_categorical()` and `table_categorical_svy()`, so the two take the
# same columns of the same data.
.cat_default_select <- function(select_names, data) {
  select_names[vapply(
    select_names,
    function(nm) {
      col <- data[[nm]]
      is.factor(col) ||
        is.character(col) ||
        is.logical(col) ||
        labelled::is.labelled(col)
    },
    logical(1)
  )]
}

# The rows a missing weight removes are said in the note, as in every
# table that takes `weights` (`build_missing_note()`), and not by a
# warning: this muffles the one each internal `cross_tab()` / `freq()`
# call would raise (three per variable under `by`). Their only
# `spicy_dropped_na` warning is that one.
.quiet_weights_na <- function(expr) {
  withCallingHandlers(
    expr,
    spicy_dropped_na = function(w) invokeRestart("muffleWarning")
  )
}

# Coerce a column selected for tabulation to the factor that flows
# through freq() / cross_tab() untouched. The factor is built BEFORE
# tabulation so the declared level order survives end-to-end: the
# pre-0.13.0 as.character() round-trip under `drop_na = FALSE` let
# cross_tab() re-sort the levels alphabetically, silently corrupting
# every order-sensitive association measure (tau-b, tau-c, gamma,
# Somers' d) and stripping haven value labels down to raw codes.
# * factors (ordered or not) pass through verbatim, a level NA under its
#   name (`.name_na_level()`);
# * labelled vectors use the same conversion as freq():
#   "[code] label" levels, in the order of the `labels` attribute when
#   every observed value carries a label, by ascending code otherwise
#   (`labelled::to_factor()`'s own rule; the groups of a labelled `by`
#   follow it too, `.group_display()`);
# * anything else becomes a factor in the family's order of the groups
#   (`.group_levels()`): sorted in the C locale, as `freq()` and
#   `cross_tab()` order it.
.tab_factor <- function(x) {
  if (is.factor(x)) {
    return(.name_na_level(x))
  }
  if (labelled::is.labelled(x)) {
    return(labelled::to_factor(x, levels = "prefixed", nolabel_to_na = FALSE))
  }
  factor(x, levels = .group_levels(x))
}

# The cells of a group in which a variable has no data hold no number,
# so the numeric body of the sheet leaves them empty: the mark the
# console prints there is written over them, before the cells are styled.
# `display` is the character body the console prints, `cols` the
# positions of its count and percentage columns, and `first_row` the
# sheet row of its first line.
.cat_xl_mark_undefined <- function(wb, display, cols, first_row) {
  mark <- spicy_str("cell_undefined")
  for (j in cols) {
    for (i in which(!is.na(display[[j]]) & display[[j]] == mark)) {
      wb <- openxlsx2::wb_add_data(
        wb,
        x = mark,
        start_col = j,
        start_row = first_row + i - 1L
      )
    }
  }
  wb
}

# The light rules inside the body of the sheet, the console's: above the
# header row of each variable block but the first (the separators every
# other engine draws, as `table_continuous()`'s sheet does) and above each
# Total row of `total_row = TRUE`. One rule for both, the "hair" bottom
# border on the row above, the family's rule inside a body. `rows` are the
# positions of those rows in the body, whose first line is the sheet row
# `first_row`; the row above one is never the last row, so the closing
# rule stays untouched.
.cat_xl_rules_above <- function(wb, rows, first_row, nc) {
  for (r in first_row + rows - 2L) {
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = r, cols = seq_len(nc)),
      bottom_border = "hair",
      top_border = NULL,
      left_border = NULL,
      right_border = NULL
    )
  }
  wb
}

# Append the "(Missing)" display level -- always LAST -- and recode the
# NA observations to it, without leaving factor territory.
.add_missing_level <- function(f, missing_label) {
  f <- factor(
    f,
    levels = c(levels(f), missing_label),
    ordered = is.ordered(f)
  )
  f[is.na(f)] <- missing_label
  f
}

# Loud guard for `levels_keep`: when the supplied levels match nothing
# for a selected variable, that variable would silently vanish from
# the table. The mismatch is systematic for labelled columns, whose
# internal level strings are the "[code] label" display form -- never
# the bare label text a user naturally supplies. Warn with the exact
# strings that WOULD match; the caller then skips the variable
# (partial matches keep their usual intersect semantics).
.warn_levels_keep_no_match <- function(var_name, available) {
  available <- available[!is.na(available)]
  listed <- if (length(available) == 0L) {
    "(none)"
  } else {
    shown <- utils::head(available, 10L)
    out <- paste0("\"", shown, "\"", collapse = ", ")
    if (length(available) > length(shown)) {
      out <- paste0(out, ", ...")
    }
    out
  }
  spicy_warn(
    paste0(
      "`levels_keep` matches no levels of `",
      var_name,
      "`; the variable is dropped from the table. Available levels: ",
      listed,
      "."
    ),
    class = "spicy_no_selection"
  )
}

# `levels_keep` resolved to one character vector per variable (NULL for a
# variable it does not filter), or NULL when it filters none. Shared by
# `table_categorical()` and `table_categorical_svy()`: a vector applies to
# every variable, a named list to the variables it names, each name a
# variable of the table. `per_variable` records which form was given.
.cat_levels_keep_spec <- function(
  levels_keep,
  select_names,
  call = rlang::caller_env()
) {
  if (is.null(levels_keep)) {
    return(NULL)
  }
  if (is.atomic(levels_keep)) {
    out <- stats::setNames(
      rep(list(as.character(levels_keep)), length(select_names)),
      select_names
    )
    attr(out, "per_variable") <- FALSE
    return(out)
  }
  if (!is.list(levels_keep) || is.null(names(levels_keep))) {
    spicy_abort(
      c(
        "`levels_keep` must be a character vector or a NAMED list.",
        "i" = "A character vector applies to every variable; a named list applies per variable."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  unknown <- setdiff(names(levels_keep), select_names)
  if (length(unknown) > 0L) {
    spicy_abort(
      sprintf(
        "`levels_keep` names variable(s) absent from the table: %s.",
        paste(.quote_val(unknown), collapse = ", ")
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  out <- stats::setNames(vector("list", length(select_names)), select_names)
  for (nm in names(levels_keep)) {
    out[[nm]] <- as.character(levels_keep[[nm]])
  }
  attr(out, "per_variable") <- TRUE
  out
}

# The levels `levels_keep` names for one variable must be levels it
# displays (`available`).
.cat_check_kept_levels <- function(
  keep,
  available,
  var,
  call = rlang::caller_env()
) {
  unknown <- setdiff(keep, available)
  if (length(unknown) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "`levels_keep` names level(s) absent from `%s`: %s.",
          var,
          paste(.quote_val(unknown), collapse = ", ")
        ),
        "i" = sprintf(
          "Levels: %s.",
          paste(.quote_val(available), collapse = ", ")
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(keep)
}

# The levels one variable displays under `levels_keep` (its entry `keep`
# in the resolved spec), in the order `levels_keep` gives them. The
# vector form keeps the levels the variable has, and the caller drops the
# variable, with a warning, when it has none of them. The list form names
# the variable, so a level it does not have (`levels`) is an error, as in
# `table_categorical_svy()`.
.cat_kept_levels <- function(
  spec,
  var,
  levels,
  available = levels,
  call = rlang::caller_env()
) {
  keep <- spec[[var]]
  if (isTRUE(attr(spec, "per_variable"))) {
    .cat_check_kept_levels(keep, levels, var, call = call)
  }
  intersect(keep, available)
}

# The declared levels of the factor `x` with no observation, split into
# those the table shows (`shown`: all of them under `factor_levels =
# "all"`, else those `keep`, the variable's `levels_keep` entry, names)
# and those it leaves out (`hidden`). A row with a missing weight is not
# an observation: `freq()` and `cross_tab()` remove it before counting.
# The shown ones are display rows: they enter no base and no test.
.cat_empty_levels <- function(x, w, factor_levels, keep = NULL) {
  if (!is.null(w)) {
    x <- x[!is.na(w)]
  }
  empty <- setdiff(levels(x), as.character(x))
  shown <- if (identical(factor_levels, "all")) {
    empty
  } else {
    intersect(empty, keep)
  }
  list(shown = shown, hidden = setdiff(empty, shown))
}

# The counts glance() reports for one variable, whatever `levels_keep`
# shows: its rows in the table (`nobs`, the base of the percentages under
# `percent_base = "total"`) and those with an observed value (`nobs_valid`,
# the base under "valid"), a row whose weight is missing or zero left out,
# the rule of the N of the note (`.weighted_rows_in()`). `missing` is the
# label of the row of missing values, NULL without one; `den` the two
# weighted denominators of the percentages, NULL without `weights`.
.cat_glance_counts <- function(x, w, missing, den) {
  rows <- .weighted_rows_in(w, length(x)) & !is.na(x)
  c(
    nobs = sum(rows),
    nobs_valid = sum(rows & !as.character(x) %in% missing),
    weighted_nobs = if (is.null(den)) NA_real_ else den[[1L]],
    weighted_nobs_valid = if (is.null(den)) NA_real_ else den[[2L]]
  )
}

# Resolve the user-supplied `assoc_measure` into a named character vector
# of length(select_names): one resolved measure per row variable. Accepts
# four input shapes:
#
#   * `"none"`              -> rep("none", N)
#   * single string         -> rep(string, N) (uniform application)
#   * named character vec   -> per-row override; unnamed positions or
#                              missing names fall back to "auto"
#   * unnamed character vec -> positional pair-up with `select_names`
#
# Then resolves each remaining `"auto"` entry based on the variable type:
# 2x2 -> phi ; both ordered -> tau_b ; otherwise cramer_v.
#
# The strict per-row validation (e.g. phi requires a 2x2 table) lives
# here so the user gets a clear, early error instead of a silent NA in
# the cell.
#
# `user_na` must be the same flag the tabulation uses: haven's
# `is.na()` treats declared-missing codes as NA, so counting levels on
# the raw column under `user_na = FALSE` would see fewer levels than
# the table actually has -- the dispatch then picks/validates a
# measure (e.g. phi on a "2x2") that the real 3x2 table refuses
# (audit phase 2, finding 31).
.resolve_assoc_measures <- function(
  assoc_measure,
  select_names,
  data,
  by_name,
  user_na = TRUE,
  call = rlang::caller_env()
) {
  valid <- c(
    "auto",
    "none",
    "cramer_v",
    "phi",
    "tau_b",
    "tau_c",
    "gamma",
    "somers_d",
    "lambda"
  )

  n <- length(select_names)
  per_row <- character(n)
  names(per_row) <- select_names

  if (is.null(assoc_measure)) {
    assoc_measure <- "auto"
  }
  if (!is.character(assoc_measure)) {
    spicy_abort(
      "`assoc_measure` must be a character string or named/unnamed character vector.",
      class = "spicy_invalid_input",
      call = call
    )
  }

  has_names <- !is.null(names(assoc_measure)) &&
    any(nzchar(names(assoc_measure)))

  if (length(assoc_measure) == 1L && !has_names) {
    if (!assoc_measure %in% valid) {
      spicy_abort(
        sprintf(
          "`assoc_measure = \"%s\"` is not one of: %s.",
          assoc_measure,
          paste(.quote_val(valid), collapse = ", ")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    per_row[] <- assoc_measure
  } else if (has_names) {
    bad_names <- setdiff(
      names(assoc_measure)[nzchar(names(assoc_measure))],
      select_names
    )
    if (length(bad_names) > 0L) {
      spicy_abort(
        sprintf(
          "`assoc_measure` keys not found in `select`: %s.",
          paste(.quote_val(bad_names), collapse = ", ")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    bad_vals <- setdiff(unique(assoc_measure), valid)
    if (length(bad_vals) > 0L) {
      spicy_abort(
        sprintf(
          "`assoc_measure` value(s) not recognized: %s.",
          paste(.quote_val(bad_vals), collapse = ", ")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    per_row[] <- "auto" # default fallback for unnamed variables
    keyed <- assoc_measure[nzchar(names(assoc_measure))]
    per_row[names(keyed)] <- as.character(keyed)
  } else {
    # Unnamed vector, positional pair-up
    if (length(assoc_measure) != n) {
      spicy_abort(
        sprintf(
          "Unnamed `assoc_measure` has length %d but `select` chose %d variable%s. Either pass a named vector keyed by variable name, or match the lengths.",
          length(assoc_measure),
          n,
          if (n > 1L) "s" else ""
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    bad_vals <- setdiff(unique(assoc_measure), valid)
    if (length(bad_vals) > 0L) {
      spicy_abort(
        sprintf(
          "`assoc_measure` value(s) not recognized: %s.",
          paste(.quote_val(bad_vals), collapse = ", ")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    per_row[] <- as.character(assoc_measure)
  }

  # Resolve each remaining "auto" based on the variable / by-variable
  # type. Level counts must mirror the tabulation's `user_na` regime
  # (see the roxygen comment above).
  .count_levels <- function(v) {
    v <- if (isTRUE(user_na)) .user_na_to_na(v) else .user_na_zap(v)
    length(unique(v[!is.na(v)]))
  }
  by_var <- data[[by_name]]
  by_n_levels <- .count_levels(by_var)
  by_ordered <- is.ordered(by_var)

  for (i in seq_along(per_row)) {
    if (per_row[i] != "auto") {
      next
    }
    var <- data[[select_names[i]]]
    var_n_levels <- .count_levels(var)
    var_ordered <- is.ordered(var)
    per_row[i] <- if (var_n_levels == 2L && by_n_levels == 2L) {
      "phi"
    } else if (var_ordered && by_ordered) {
      "tau_b"
    } else {
      "cramer_v"
    }
  }

  # Strict applicability check: phi only on 2x2.
  for (i in seq_along(per_row)) {
    if (per_row[i] != "phi") {
      next
    }
    var <- data[[select_names[i]]]
    var_n_levels <- .count_levels(var)
    if (var_n_levels != 2L || by_n_levels != 2L) {
      spicy_abort(
        sprintf(
          "`assoc_measure[\"%s\"] = \"phi\"` requires a 2x2 table, but `%s` x `by` is %dx%d.",
          select_names[i],
          select_names[i],
          var_n_levels,
          by_n_levels
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
  }

  per_row
}

# Build the sentences listing which measure was used for which variable
# when the rows of a `table_categorical()` table use more than one
# association measure (the column then takes the generic header), one
# sentence per measure. A variable with no value at all (`no_value`: no
# data in any group, nothing compared, left out by `levels_keep`) has no
# measure, and is not named. It carries no "Note." prefix: the note opens
# with it once, in `.categorical_note()`, whatever sentence comes first.
# One measure for every variable that shows one needs no sentence: the
# header shows it, and the abbreviations of the note define its symbol.
#
# Example output:
#   "Cramer's V: smoking, education. Kendall's Tau-b: self_rated_health."
.assoc_note_apa <- function(
  per_row_measures,
  labels,
  no_value = character(0),
  collapse = TRUE
) {
  shown <- per_row_measures[per_row_measures != "none"]
  named <- shown[!names(shown) %in% no_value]
  if (length(unique(unname(named))) <= 1L) {
    return(NULL)
  }
  parts <- vapply(
    unique(unname(named)),
    function(m) {
      vars <- names(named)[named == m]
      lab <- labels[match(vars, names(per_row_measures))]
      spicy_fmt(
        "note_assoc_measure_item",
        .assoc_label(m),
        .join_note_vars(lab)
      )
    },
    character(1)
  )
  # `collapse = FALSE`: one sentence per measure, which a stack labels one
  # by one (`.stack_note()`).
  if (collapse) paste(parts, collapse = " ") else unname(parts)
}

# -- Internal helpers for the per-variable test ------------------------------
#
# `test` chooses, per variable, between Pearson's chi-squared test and
# Fisher's exact test (decision of 2026-10-18), and for a 2 x 2 table the
# Fisher mid-p test or Campbell's N-1 chi-squared (its complement, the
# same day). The helpers below are shared with `table_multiresponse()`,
# whose item tests follow the same rule.

# The frozen test keys of the data frames (`test_type`), never a display
# string: the note words them through the registry. `chi_squared` is the
# value `glance()` has published since 0.13.0.
.CAT_TEST_CHISQ <- "chi_squared"
.CAT_TEST_N1 <- "n1_chi_squared"
.CAT_TEST_FISHER <- "fisher_exact"
.CAT_TEST_MIDP <- "fisher_midp"
.CAT_TEST_FISHER_MC <- "fisher_exact_mc"
# The order a note names them in, whatever the order of the variables.
.CAT_TEST_KEYS <- c(
  .CAT_TEST_CHISQ,
  .CAT_TEST_N1,
  .CAT_TEST_FISHER,
  .CAT_TEST_MIDP,
  .CAT_TEST_FISHER_MC
)

# The contingency table a variable is tested on: its observed levels by the
# observed groups, weighted, with the empty rows and columns dropped. It is
# the table `cross_tab()` hands `chisq.test()`, built the same way (rows
# with a missing weight out, `rescale` applied on the complete cases, empty
# margins pruned), so the expected counts the rule reads and the table the
# exact test conditions on are those of the chi-squared test.
.cat_test_table <- function(x, g, w = NULL, rescale = FALSE) {
  ok <- !is.na(x) & !is.na(g)
  if (!is.null(w)) {
    ok <- ok & !is.na(w)
  }
  ww <- if (is.null(w)) rep(1, sum(ok)) else w[ok]
  if (isTRUE(rescale) && !is.null(w) && sum(ww) > 0) {
    ww <- ww * length(ww) / sum(ww)
  }
  tab <- tapply(ww, list(x[ok], g[ok]), sum, default = 0)
  tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
}

# The test a table takes. `"auto"` is the rule of gtsummary's `add_p()` for
# a categorical variable (`.add_p_tbl_summary_default_test()`,
# R/assign_tests.R, lines 330-357 of gtsummary 2.6.1): the chi-squared test
# when every expected count is at least 5, Fisher's exact test otherwise.
# Two differences, both at the edge of the rule: the expected counts are
# read on the table the test runs on (a declared level nobody holds, which
# gtsummary's `table()` keeps as an empty row, has no expected count to be
# small), and they are `chisq.test()`'s own, `outer(sr, sc) / n`.
# `"midp"` and `"n1"` are tests of a 2 x 2 table: any other table follows
# `"auto"`. `"n1"` is the rule of Campbell (2007): the N-1
# chi-squared when every expected count is at least 1, Fisher's exact test
# otherwise.
.cat_resolve_test <- function(tab, test) {
  if (test %in% c("midp", "n1") && !all(dim(tab) == 2L)) {
    test <- "auto"
  }
  if (test %in% c("chisq", "fisher", "midp")) {
    return(test)
  }
  expected <- outer(rowSums(tab), colSums(tab)) / sum(tab)
  if (identical(test, "n1")) {
    return(if (all(expected >= 1)) "n1" else "fisher")
  }
  if (all(expected >= 5)) "chisq" else "fisher"
}

# Fisher's exact test conditions on counts: a weighted table with
# fractional cells has none to condition on.
.cat_is_count_table <- function(tab) {
  all(abs(tab - round(tab)) <= 1e-7)
}

# Fisher's exact test of an r x c table (the Freeman-Halton extension past
# 2 x 2), from `stats::fisher.test()` and its default workspace. When the
# network algorithm cannot enumerate the table in it -- FEXACT runs out on
# large sparse tables, with a message that depends on the locale -- the
# p-value is the Monte Carlo estimate of the same test over `B` tables
# drawn with the observed margins, and the key says so. That estimate draws
# from the session's RNG.
.cat_fisher_p <- function(tab, B) {
  tab <- round(tab)
  exact <- tryCatch(stats::fisher.test(tab)$p.value, error = function(e) NULL)
  if (!is.null(exact)) {
    return(list(p = exact, type = .CAT_TEST_FISHER))
  }
  list(
    p = stats::fisher.test(tab, simulate.p.value = TRUE, B = B)$p.value,
    type = .CAT_TEST_FISHER_MC
  )
}

# Fisher's mid-p test of a 2 x 2 table, two-sided as Fagerland, Lydersen
# and Laake (2017, Eq. 1.12 p. 28, section 4.4.6 p. 97) and Lydersen,
# Fagerland and Laake (2009, Eq. 12 p. 1165) define it: the tables with
# the observed margins are ordered by their hypergeometric probability,
# and the p-value sums the probabilities of the tables less probable than
# the observed one plus half those of the tables as probable, the observed
# one included. Ties are read with the relative tolerance of
# `stats::fisher.test()`, without which a table and its mirror image can
# part company.
.cat_midp_p <- function(tab) {
  tab <- round(tab)
  m <- sum(tab[, 1L])
  n <- sum(tab[, 2L])
  k <- sum(tab[1L, ])
  support <- max(0, k - n):min(k, m)
  d <- stats::dhyper(support, m, n, k)
  d_obs <- d[support == tab[1L, 1L]]
  rel_err <- 1 + 1e-7
  less <- d < d_obs / rel_err
  tie <- !less & d <= d_obs * rel_err
  sum(d[less]) + 0.5 * sum(d[tie])
}

# The N-1 chi-squared of a 2 x 2 table (Campbell 2007, test 3):
# Pearson's statistic, with no continuity correction, times (N - 1) / N,
# referred to a chi-squared with 1 degree of freedom. It equals the
# Mantel-Haenszel statistic of a single 2 x 2 table.
.cat_n1_test <- function(tab) {
  n <- sum(tab)
  x2 <- n *
    (tab[1L, 1L] * tab[2L, 2L] - tab[1L, 2L] * tab[2L, 1L])^2 /
    prod(rowSums(tab), colSums(tab))
  statistic <- x2 * (n - 1) / n
  list(
    statistic = statistic,
    p = stats::pchisq(statistic, df = 1, lower.tail = FALSE)
  )
}

# The exact tests condition on counts, which a weighted table with
# fractional cells does not hold. The test the call asked for by name
# stops; one a rule chose (`"auto"`, Campbell's rule of `"n1"`) gives way
# to the chi-squared it would otherwise take, with a warning. Returns the
# test kept. `var` names the variable (or the item of `table_battery()`);
# `svy_twin` adds the design twin to the way out, for a table that has
# one. Shared by `table_categorical()` and `table_battery()`.
.cat_exact_fallback <- function(
  kind,
  test,
  tab,
  var,
  svy_twin = TRUE,
  call = rlang::caller_env()
) {
  if (identical(kind, test)) {
    spicy_abort(
      c(
        sprintf(
          "`test = \"%s\"` needs counts: the weighted table of `%s` has cells that are not whole numbers.",
          test,
          var
        ),
        "i" = if (svy_twin) {
          "Use `test = \"chisq\"` or `\"auto\"`, frequency weights in whole numbers, or `table_categorical_svy()` for survey weights."
        } else {
          "Use `test = \"chisq\"` or `\"auto\"`, or frequency weights in whole numbers."
        }
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  n1_rule <- identical(test, "n1") && all(dim(tab) == 2L)
  spicy_warn(
    c(
      sprintf(
        if (n1_rule) {
          "`%s` keeps the N-1 chi-squared test although an expected count is below 1: Fisher's exact test needs counts, and its weighted table has cells that are not whole numbers."
        } else {
          "`%s` keeps the chi-squared test although an expected count is below 5: Fisher's exact test needs counts, and its weighted table has cells that are not whole numbers."
        },
        var
      ),
      "i" = if (svy_twin) {
        "Frequency weights in whole numbers give the exact test; `table_categorical_svy()` gives the design-based test for survey weights."
      } else {
        "Frequency weights in whole numbers give the exact test."
      }
    ),
    class = "spicy_fallback"
  )
  if (n1_rule) "n1" else "chisq"
}

# The test `.cat_resolve_test()` chose, when it is not the Pearson
# chi-squared (which `cross_tab()` computes): its p-value, its key, and
# the statistic and degrees of freedom of a chi-squared (NA for an exact
# test). A table with an empty row or column is uninformative (Lydersen
# et al. 2009, p. 1162): no test, as for the chi-squared.
.cat_run_test <- function(tab, kind, B) {
  if (any(rowSums(tab) == 0) || any(colSums(tab) == 0)) {
    return(list(
      p = NA_real_,
      chi2 = NA_real_,
      df = NA_real_,
      type = NA_character_
    ))
  }
  if (identical(kind, "n1")) {
    n1 <- .cat_n1_test(tab)
    return(list(p = n1$p, chi2 = n1$statistic, df = 1, type = .CAT_TEST_N1))
  }
  if (identical(kind, "midp")) {
    return(list(
      p = .cat_midp_p(tab),
      chi2 = NA_real_,
      df = NA_real_,
      type = .CAT_TEST_MIDP
    ))
  }
  fisher <- .cat_fisher_p(tab, B)
  list(p = fisher$p, chi2 = NA_real_, df = NA_real_, type = fisher$type)
}

# The name a note gives a test key. A simulated chi-squared keeps the
# historical " (simulated)" of `cross_tab()`; the Monte Carlo exact test
# names its replicates. Inside a list of tests (`in_list`), where the
# variables follow in parentheses, those two qualifiers take a comma
# instead, so no item reads "test (simulated) (sex)".
.cat_test_label <- function(
  type,
  simulated = FALSE,
  B = NULL,
  in_list = FALSE
) {
  if (identical(type, .CAT_TEST_CHISQ)) {
    if (!simulated) {
      return(spicy_str("test_pearson_chisq"))
    }
    if (in_list) {
      return(spicy_str("test_pearson_chisq_simulated_in_list"))
    }
    return(paste0(
      spicy_str("test_pearson_chisq"),
      spicy_str("note_chisq_simulated")
    ))
  }
  if (identical(type, .CAT_TEST_N1)) {
    return(spicy_str("test_n1_chisq"))
  }
  if (identical(type, .CAT_TEST_FISHER)) {
    return(spicy_str("test_fisher_exact"))
  }
  if (identical(type, .CAT_TEST_MIDP)) {
    return(spicy_str("test_fisher_midp"))
  }
  spicy_fmt(
    if (in_list) "test_fisher_mc_in_list" else "test_fisher_mc",
    as.character(B)
  )
}

# The tests behind a set of p-values, worded for a note on the model of
# `table_continuous()`: the test's name alone when one test covers every
# row, or each test followed by the rows it covers, "Pearson chi-squared
# test (sex, education); Fisher exact test (smoking)". `types` holds the
# test keys (NA where nothing was tested), `labels` the row names the
# table prints. `single` says which of the two forms came out; NULL when
# nothing was tested.
.cat_test_phrase <- function(types, labels, simulated = FALSE, B = NULL) {
  ran <- !is.na(types)
  if (!any(ran)) {
    return(NULL)
  }
  # Locals, not the formals rebound: `labels` is a display formal, which
  # the shadowing lint forbids reassigning.
  tested <- types[ran]
  rows <- labels[ran]
  used <- intersect(.CAT_TEST_KEYS, tested)
  if (length(used) == 1L) {
    return(list(
      single = TRUE,
      text = .cat_test_label(used, simulated, B)
    ))
  }
  items <- vapply(
    used,
    function(k) {
      spicy_fmt(
        "note_group_comparison_item",
        .cat_test_label(k, simulated, B, in_list = TRUE),
        .join_note_vars(rows[tested == k])
      )
    },
    character(1)
  )
  list(
    single = FALSE,
    text = paste(items, collapse = spicy_str("note_group_comparison_sep"))
  )
}


#' Categorical summary table
#'
#' @description
#' Builds a publication-ready frequency or cross-tabulation table for one
#' or many categorical variables selected with tidyselect syntax.
#'
#' With `by`, produces grouped cross-tabulation summaries (using
#' [cross_tab()] internally) with a *p*-value per variable, from Pearson's
#' chi-squared test or Fisher's exact test (see `r spicy:::.arg_link("test")`),
#' and optional association measures.
#' Without `by`, produces one-way frequency-style summaries.
#'
#' Multiple output formats are available via `output`: a printed ASCII
#' table (`"default"`), a numeric `data.frame` (`"data.frame"`, the
#' displayed table, or `"long"`, one row per variable, level and group),
#' or publication-ready tables (`"tinytable"`, `"gt"`, `"flextable"`,
#' `"excel"`, `"clipboard"`, `"word"`).
#'
#' @param data A data frame.
#' @param select Columns to include as row variables. Supports tidyselect
#'   syntax and character vectors of column names. When omitted,
#'   defaults to every eligible categorical column in `data`: factor,
#'   character, logical, and labelled (`haven` / `labelled`) columns,
#'   excluding the `by` column, matching the select-less defaults of
#'   [table_continuous()] and [table_continuous_lm()]. An explicit
#'   `select` is taken verbatim (numeric columns included), so
#'   numeric-coded categorical variables can still be tabulated by
#'   naming them. The `by` and `weights` columns are not part of the
#'   selection: `everything()` and the other helpers skip them, and
#'   naming one in `select`, or giving its position, is an error. A name
#'   that is not a column of `data` is an error (class
#'   `spicy_missing_column`), and so is a selection with no column to
#'   tabulate. The levels of a variable are its rows, in the order `by`
#'   gives its groups (see `r spicy:::.arg_link("by")`), a labelled variable's
#'   included.
#' @param by `r spicy:::.arg_anchor("by")`
#'   Optional grouping column used for columns/groups. Accepts an
#'   unquoted column name or a single character column name. Factor
#'   levels keep their declared order, which is the way to choose another
#'   order; any other `by` is sorted, as in [freq()] and [cross_tab()]:
#'   text in the C locale (capitals before lower case, the same on every
#'   machine), `FALSE` before `TRUE`, numbers ascending, whatever the
#'   order of the rows. The column of missing values comes last. A haven
#'   labelled `by` names its groups by their value labels, as the rows of
#'   a labelled variable name its levels (`"[1] Women"`), in the order of
#'   its `labels` attribute when every observed value carries a label and
#'   by ascending code otherwise; a value label no observation holds adds
#'   no group, and declared missing values follow `user_na` as usual. The
#'   rule of the whole family.
#' @param labels `r spicy:::.arg_anchor("labels")`
#'   How each variable is named in the table: in the rows,
#'   in the title, and in the notes. Four forms:
#'   * `labels = FALSE` shows the column name.
#'   * `labels = TRUE` shows the column's `label` attribute (as set by
#'     `haven`, `labelled`, or [label_from_names()]) when it is present,
#'     not `NA`, and not empty, and the column name otherwise.
#'   * `labels = c(bmi = "Body mass index")`, a named character vector,
#'     gives the columns it names these labels. Every other column
#'     follows `options(spicy.var_labels)`: its name when the option is
#'     unset or `FALSE`, its `label` attribute when it is `TRUE`.
#'   * `labels = var_labels(bmi = "BMI (kg/m2)")` gives the columns it
#'     names these labels, and every other column its `label` attribute,
#'     whatever the option says. `var_labels()` alone is `labels = TRUE`.
#'
#'   A name that matches no column of the table warns (class
#'   `spicy_unknown_name`) and is left out, so one vector can still serve
#'   every table of a project. The default reads
#'   `options(spicy.var_labels)`, and a `TRUE` or `FALSE` typed in the
#'   call wins over it. Any other value, `NULL` included, is an error. A
#'   variable label documents the data file; a published table carries
#'   the wording you set here. `note_labels` gives a variable a shorter
#'   label in the title and the notes.
#' @param note_labels The label a variable takes where the table names it
#'   in a sentence, in the title and in the notes, in place of the one
#'   `labels` gives it: a named character vector,
#'   `note_labels = c(sex = "sex at birth")`, or a [var_labels()] object,
#'   which reads as one. `labels` can then name a row with a whole
#'   question while the note says "Missing values removed: 2 for sex
#'   at birth.". The rows, the column headers and the spanners keep the labels
#'   of `labels`, and so do the title and the notes for a variable
#'   `note_labels` does not name. A name that matches no column warns and
#'   is left out, as in `labels`, and `NULL` (the default) renames nothing.
#'   A note label
#'   that another variable of the table shows is an error (class
#'   `spicy_label_collision`): choose another one, or relabel the other
#'   variable.
#' @param levels_keep Levels to keep, in the order to display them. If
#'   `NULL` (the default), all the levels `factor_levels` displays are
#'   kept. A declared level with no observation that it names is shown
#'   with a count of 0, whatever `factor_levels` says. Entries must
#'   match the level strings the table displays (for labelled columns
#'   these are the `"[code] label"` strings, not the bare label text).
#'   Two forms, as in [table_categorical_svy()]:
#'   * a character vector applies to every variable: each keeps the
#'     levels it has, and a variable with none of them is dropped from
#'     the table with a classed warning (`spicy_no_selection`) listing
#'     its level strings;
#'   * a named list applies per variable
#'     (`levels_keep = list(smoking = "Yes")`): each name must be a
#'     variable of the table, each level one the variable declares or
#'     displays (an error otherwise), and the variables it does not name
#'     keep all their levels.
#' @param factor_levels Character. Controls how factor and labelled values
#'   are displayed in the table, as in [freq()]. `"observed"` (the
#'   default; matches Stata's `tab` and SPSS `FREQUENCIES`, which both
#'   list only values present in the data) shows only levels present in
#'   the data. `"all"` keeps every declared level, including unused ones,
#'   which appear with `n = 0` (in every column under `by`). A character
#'   or logical column declares no level. The rows of unused levels are
#'   displayed only: they change no percentage of the other rows and no
#'   test or association measure.
#' @param include_total Logical. If `TRUE` (the default), includes a `Total` group
#'   when available. A level of `by` displayed with the label of that
#'   margin is then an error (class `spicy_label_collision`): rename the
#'   level, or give the margin another label with
#'   `options(spicy.labels = list(header_margin_total = "All"))`.
#' @param total_row Logical. If `TRUE`, closes the block of each variable
#'   with a `Total` row under its levels (after the `"(Missing)"` row when
#'   there is one): the count of the variable in each group column and in
#'   the `Total` column, the `"(Missing)"` row included, and its
#'   percentage, 100 in every column under `percent = "column"` and, under
#'   `percent = "row"`, the share of each group in the variable's total,
#'   the base rate the row percentages are compared with (on the observed
#'   values under the default `percent_base`). Without `by`, the row holds
#'   the count of the variable and 100. A thin rule sets the row apart, in
#'   the console and in the rendered outputs. The row never enters the
#'   test, the association measure or the SMD. It takes the label of the
#'   margin, so a level displayed with that label is then an error (class
#'   `spicy_label_collision`), as beside the `Total` column. `FALSE` (the
#'   default) adds no row: the note gives the sample size.
#' @param drop_na `r spicy:::.arg_anchor("drop_na")`
#'   Logical. The rule of the family: a table that counts
#'   shows the missing values by default, as a frequency table reports
#'   how many answers are missing; a table that computes a statistic
#'   removes them by default and counts them in the note (see
#'   [table_continuous()]). This table counts, so `FALSE` (the default)
#'   displays the missing values as a dedicated `"(Missing)"` level (and,
#'   under `by`, a `"(Missing)"` group column), the field convention for
#'   descriptive tables (gtsummary's "Unknown" row, janitor's `NA` row;
#'   see the Epidemiologist R Handbook, Descriptive tables). Under the
#'   default `percent_base = "valid"`, the row shows their count and no
#'   percentage: the percentages are on the observed values, and the Total
#'   row of row percentages too. A level
#'   displayed beside that row or column with its label is an error
#'   (class `spicy_label_collision`): rename the level, or give the row
#'   another label with
#'   `options(spicy.labels = list(row_missing_level = "(Not stated)"))`.
#'   If `TRUE`, rows with `NA` in the tabulated variable (and in `by`,
#'   when supplied) are removed BEFORE each cross-tabulation, and the
#'   removal is disclosed in a table note, `by` last ("Missing values
#'   removed: 25 for smoking, 40 for sex.") rather than silent: a missing `by`
#'   takes the row out of every variable of the table, a missing value
#'   only out of its own variable. A `by` that no observation holds is
#'   then an error (class `spicy_invalid_data`).
#' @param weights Optional weights. Either `NULL` (the default), a numeric vector
#'   of length `nrow(data)`, or a single column in `data` supplied as an
#'   unquoted name or a character string. Rows with an `NA` weight leave
#'   the table, and the note says how many. The note names the column by
#'   the label `labels` or `note_labels` gives it.
#' @param rescale Logical. If `FALSE`, weights are used as-is.
#'   If `TRUE`, rescales weights so total weighted N matches raw N.
#'   Passed to `spicy::cross_tab()`. The default reads
#'   `options(spicy.rescale)`, `FALSE` when it is unset, matching
#'   [cross_tab()].
#' @param correct `r spicy:::.arg_anchor("correct")`
#'   Logical. If `FALSE` (the default), no continuity correction is
#'   applied. If `TRUE`, applies Yates correction in 2x2 chi-squared contexts.
#'   Passed to `spicy::cross_tab()`. A variable tested by Fisher's exact
#'   test, its mid-p version, or the N-1 chi-squared (see
#'   `r spicy:::.arg_link("test")`) takes no correction.
#' @param simulate_p `r spicy:::.arg_anchor("simulate_p")`
#'   Logical. If `FALSE` (the default), uses asymptotic p-values.
#'   If `TRUE`, uses Monte Carlo simulation. Passed to `spicy::cross_tab()`.
#'   Applies to the Pearson chi-squared test only (see
#'   `r spicy:::.arg_link("test")`).
#' @param simulate_B Integer. Number of Monte Carlo replicates when
#'   `simulate_p = TRUE`, and for the Monte Carlo version of Fisher's exact
#'   test (see `r spicy:::.arg_link("test")`). Defaults to `2000`.
#' @param test `r spicy:::.arg_anchor("test")`
#'   Character. The test of each variable when `by` is used.
#'   One of `"auto"` (default), `"chisq"`, `"fisher"`, `"midp"`, or
#'   `"n1"`.
#'   - `"auto"`: Pearson's chi-squared test when every expected count of
#'     the variable's table is at least 5, Fisher's exact test otherwise,
#'     the rule of gtsummary's `add_p()`. The choice is made per variable,
#'     and the note names the test of each.
#'   - `"chisq"`: Pearson's chi-squared test for every variable, the
#'     behavior before 0.14.0.
#'   - `"fisher"`: Fisher's exact test for every variable.
#'   - `"midp"`: the Fisher mid-p test for a 2x2 table.
#'   - `"n1"`: the N-1 chi-squared test for a 2x2 table whose expected
#'     counts are all at least 1, Fisher's exact test for one with a
#'     smaller count (Campbell's rule).
#'
#'   Under `"midp"` and `"n1"`, a variable whose table is not 2x2 follows
#'   `"auto"`. `correct` and `simulate_p` apply to the Pearson chi-squared
#'   test only. When the exact enumeration of a large sparse table fails,
#'   Fisher's p-value is its Monte Carlo estimate over `simulate_B`
#'   tables, and the note says so; call [set.seed()] first to reproduce
#'   it. See `r spicy:::.sec_link("Tests")`.
#'   Ignored when `by` is not used or when
#'   `p_value = FALSE`.
#' @param p_value Logical or `NULL`. If `TRUE` and `by` is used, adds
#'   the *p*-value column of the test chosen by `test`. When `NULL` (the
#'   default), the *p*-value is shown automatically whenever `by` is
#'   supplied, and hidden otherwise. Pass `p_value = FALSE` to remove
#'   the test from every output: the `p` column, and the `test_type`,
#'   `statistic`, `df` and `p.value` columns of `"long"`; `test`,
#'   `correct` and `simulate_p` are then ignored, with a warning. The
#'   association measure keeps its own switch, so
#'   `p_value = FALSE, assoc_measure = "none"` gives a purely
#'   descriptive table. Ignored when `by` is not used.
#' @param p_adjust Multiple-comparison adjustment of the `p` column,
#'   applied to the family of every test in the table (one p-value per
#'   variable). One of `"none"` (default), `"holm"`, `"hochberg"`,
#'   `"hommel"`, `"bonferroni"`, `"BH"` / `"fdr"`, or `"BY"`, as in
#'   [table_regression()]; delegated to [stats::p.adjust()]. Needs
#'   `by` and the `p` column. See
#'   `r spicy:::.sec_link("Multiple-comparison adjustment")`.
#' @param percent `r spicy:::.arg_anchor("percent")`
#'   The direction of the percentages under `by`, as in
#'   [cross_tab()]: `"column"` (the default), the distribution of each
#'   group over the levels of the variable, summing to 100 down each
#'   group; or `"row"`, the share of each level falling in each group,
#'   summing to 100 across the groups, so that the `Total` column shows
#'   100 on every level row. Unique abbreviations are accepted (`"c"`,
#'   `"r"`). Only the displayed shares change: the counts, the test, the
#'   association measure and the SMD are the same in both directions.
#'   The note says the direction in both cases ("Percentages are column
#'   percentages.", "Percentages are row percentages."). Without `by`,
#'   each variable has one distribution to show, and `percent = "row"` is
#'   ignored with a warning (class `spicy_ignored_arg`).
#' @param percent_base `r spicy:::.arg_anchor("percent_base")`
#'   The base of the percentages of a variable whose
#'   missing values the `"(Missing)"` row shows (`drop_na = FALSE`).
#'   `"valid"` (the default) computes them on the observed values of the
#'   variable, as gtsummary does: the levels sum to 100, and the
#'   `"(Missing)"` row shows its count and no percentage (a blank cell,
#'   `NA` in the data frames). `"total"` computes them on every row, the
#'   `"(Missing)"` row included, as SPSS does and as this function did
#'   before 0.14.0. Under `by`, the base is the observed values of each
#'   column, the `Total` column and the column of missing `by` values
#'   included. Row percentages keep each row as its base, the `"(Missing)"`
#'   row included, which keeps its row percentages; the Total row of
#'   `total_row = TRUE` gives the share of each group on the observed
#'   values under `"valid"`. The test, the association measure and the
#'   SMD run on the observed values whatever the base. Without missing
#'   values to show (`drop_na = TRUE`, or a variable with none) the two
#'   bases give the same percentages. Unique abbreviations are accepted
#'   (`"v"`, `"t"`).
#' @param percent_digits Number of digits for percentages in report outputs.
#'   Defaults to `1`. A whole number: a fraction is an error, as for
#'   every `*_digits` argument.
#' @param p_digits `r spicy:::.arg_anchor("p_digits")`
#'   Integer >= 1. Number of decimal places used to
#'   render *p*-values in the `p` column (default: `3`, the APA
#'   Publication Manual standard). Both the displayed precision and
#'   the small-*p* threshold derive from this argument: `p_digits = 3`
#'   prints `.045` and `<.001`; `p_digits = 4` prints `.0451` and
#'   `<.0001`. Leading zeros are always stripped, following APA
#'   convention.
#' @param effect_size_digits Number of digits for the association measure,
#'   its confidence interval and the SMD, as for the effect sizes of the
#'   other table functions. Defaults to `2`.
#' @param assoc_measure `r spicy:::.arg_anchor("assoc_measure")`
#'   Which association measure to report alongside the
#'   *p*-value. Accepts four input shapes:
#'
#'   * `"none"`: drop the column entirely.
#'   * `"auto"` (the default): pick a measure per row variable based
#'     on the variable type: a 2x2 table (binary row variable
#'     vs. binary `by`) uses **`phi`**, a pair of ordered factors uses
#'     **`tau_b`**, every other case uses **`cramer_v`**.
#'   * a single string from
#'     `c("cramer_v", "phi", "gamma", "tau_b", "tau_c", "somers_d", "lambda")`:
#'     applied uniformly to every row variable.
#'   * a character vector with one entry per row variable. Both
#'     **named** (`c(smoking = "phi", health = "tau_b")`, recommended;
#'     unnamed variables fall back to `"auto"`) and **unnamed**
#'     positional (`c("phi", "tau_b", "auto")`, paired up with
#'     `select`) are accepted. Named is more robust to reordering of
#'     `select`.
#'
#'   When a single measure is used for every row, its symbol heads the
#'   column and names it in the data frames, as the effect size of
#'   [table_continuous_lm()] is headed: \eqn{V}{V} (`cramer_v`),
#'   \eqn{\phi}{phi} (`phi`), \eqn{\tau_b}{tau-b} (`tau_b`) or
#'   \eqn{\gamma}{gamma} (`gamma`), the three others keeping their name
#'   (`"Lambda"`). The note defines the symbol as it defines any
#'   abbreviation, under the `abbreviations` rule of [spicy_style()]:
#'   "V = Cram&eacute;r's V" by default, the Greek letters only under `"all"` and
#'   in the `"jama"` and `"lancet"` themes. When multiple measures are used
#'   (typically with `"auto"` on a heterogeneous `select`), the header
#'   collapses to `"Effect size"` and the table note names the measure
#'   used for each variable.
#'
#'   `phi` requires a 2x2 table; if explicitly requested for a
#'   non-2x2 variable, an error is raised so the user can choose
#'   another measure or fall back to `"auto"`.
#' @param assoc_ci Passed to [cross_tab()]. If `TRUE`, includes the
#'   95\% confidence interval of the association measure. In the console
#'   and in rendered formats (`"gt"`, `"tinytable"`, `"flextable"`,
#'   `"word"`), the CI is shown inline (e.g., `.14 [.08, .19]`) under a
#'   header that states its level (`V [95% CI]`). In the `"data.frame"`,
#'   `"excel"` and `"clipboard"` outputs, two extra columns headed
#'   `95% CI LL` / `95% CI UL` are added, the level stated as the other
#'   tables state it; in the long output (`"long"`) the bounds fill
#'   `es_ci_lower` / `es_ci_upper`. The note defines `LL` and `UL` in the
#'   `"excel"` and `"clipboard"` outputs only, whose headers show them.
#'   Defaults to `FALSE`.
#' @param smd Logical. If `TRUE`, adds an `SMD` column holding the
#'   standardized mean difference between the two groups of `by`,
#'   the balance diagnostic of the Table 1 literature. Requires
#'   exactly two groups; the value sits on the variable row beside
#'   `p`, never on a level row. Signed for a two-category variable
#'   (group 1 minus group 2 on the second category), unsigned for
#'   three or more, where it is a distance. The table note states the
#'   direction. [table_continuous_lm()] reports its difference and its
#'   d the other way round, second level minus first, as a linear
#'   model does. No confidence interval
#'   and no p-value, by design. Rounded with `effect_size_digits`. See the
#'   `r spicy:::.sec_link("Standardized mean difference")`
#'   section below. Defaults to
#'   `FALSE`.
#' @param decimal_mark The decimal mark, a single character: `"."` (the
#'   default) or `","` in most styles; the Lancet style of
#'   [spicy_style()] uses the middle dot. In the Excel sheet, a cell of one
#'   number shows the decimal separator of the reader's Excel
#'   (`r spicy:::.sec_link("Excel output", "spicy-package")`
#'   in [spicy-package]).
#' @param align `r spicy:::.arg_anchor("align")`
#'   Horizontal alignment of numeric columns in the
#'   printed ASCII table and in the `tinytable`, `gt`, `flextable`,
#'   `word`, and `clipboard` outputs. The first column (`Variable`)
#'   is always left-aligned. One of:
#'   - `"decimal"` (default): align numeric columns on the decimal mark, the
#'     standard scientific-publication convention used by SPSS, SAS, and
#'     LaTeX `siunitx`. Numeric cells are padded to one width with the
#'     decimal mark at the same place, then centered. The console pads with
#'     figure spaces (U+2007, digit-width). `gt` and `tinytable` (HTML,
#'     LaTeX, Typst) pad with an invisible copy of the missing characters,
#'     outside parentheses and brackets, so the marks line up in any font;
#'     `flextable` pads with figure spaces; `word` sets each column on a
#'     decimal tab stop, a cell of several statistics flush left. The rule is
#'     that of [table_regression()] and of the panels of [table_stack()]. The
#'     `clipboard` output is delimited text meant to be parsed rather than
#'     read at a fixed width, so its cells travel unpadded (a padded number
#'     pastes as text next to an unpadded number).
#'   - `"center"`: center-align all numeric columns.
#'   - `"right"`: right-align all numeric columns.
#'
#'   In the `excel` output, `"center"` centers the numeric columns and
#'   `"right"` is the same rendering as the default: cell-string padding
#'   does not align decimals under a proportional font, so `"decimal"`
#'   right-aligns instead, which combined with the per-column `numfmt`
#'   already produces dot-aligned columns. Same default and same three
#'   values as [table_continuous()] / [table_continuous_lm()], whose
#'   workbooks resolve `"decimal"` differently: `table_continuous()`
#'   right-aligns only the counts and the *p*-value there, and
#'   `table_continuous_lm()` applies that convention at every `align`.
#' @param note The note under the table. `NULL` (the default) builds it:
#'   the general note, one paragraph opened by the lead-in of the style
#'   ("Note." by default, none under the `jama` and `lancet` themes; see
#'   `r spicy:::.arg_link("note_label", "spicy_style")` in [spicy_style()]),
#'   then, in a [table_regression()] with
#'   `stars`, the legend of the stars on a line of its own. A single string
#'   replaces the general note, the sentences the table writes about its
#'   data included. It is printed as typed, line breaks (`"\n"`) included,
#'   after the lead-in of the style, which a string opening with a lead-in
#'   of its own does not repeat (`note = "Note. Data weighted."`), and the
#'   legend of the stars stays below it. `""` keeps that legend alone, and
#'   no note at all without stars. `FALSE` removes the note from every
#'   output, the legend included.
#'
#'   A string in `I()` is markup of the output, passed to it unescaped:
#'   Typst for a tinytable rendered in Typst, LaTeX in LaTeX, HTML in
#'   HTML, markdown for gt and in the markdown of tinytable
#'   (`note = I("Weighted data.#super[a]")`). The lead-in is still the
#'   style's. The console, the data frames, `attr(x, "note")`, Excel, the
#'   clipboard, flextable and Word have no markup and print it as typed.
#'   `note_add` and `note_source` accept `I()` the same way, for their
#'   own sentences only: the rest of the note is escaped as usual.
#' @param note_add Sentences to add to the note: a character vector of one
#'   or more strings, each printed as typed (no period is added) and joined
#'   to the note by a space. They follow the sentences the table writes and
#'   stand before the definitions of the abbreviations, in every output and
#'   in `attr(x, "note")`. Where the style sets the abbreviations on a line
#'   of their own, they close the general note. With a string in `note`,
#'   they follow it, so a wrapper can add a house sentence to every table
#'   while one table replaces its note. An `NA` or an empty string is an
#'   error, and so is `note_add` with `note = FALSE`, which leaves no note
#'   to add to. The source of the data goes in `note_source`.
#' @param note_source The source of the data, or the credit line of a
#'   table taken from another work: a character vector of one or more
#'   strings, each printed as typed (`"Source: Swiss Health Survey 2022."`),
#'   with no word added before it and no period after it. It closes the
#'   general note, after the definitions of the abbreviations and before
#'   the legend of the stars, in every output and in `attr(x, "note")`.
#'   With a string in `note`, it follows that string and the sentences of
#'   `note_add`. `spicy_style(source_place = "last")` sets it on a line of
#'   its own instead, the last of the note. An `NA` or an empty string is
#'   an error, and so is `note_source` with `note = FALSE`.
#' @param output `r spicy:::.arg_anchor("output")`
#'   Output format. One of:
#'   - `"default"` (an ASCII table object, printed when the call is bare)
#'   - `"data.frame"` (the displayed table, numeric)
#'   - `"long"` (a long numeric `data.frame`)
#'   - `"tinytable"` (requires `tinytable`)
#'   - `"gt"` (requires `gt`)
#'   - `"flextable"` (requires `flextable`)
#'   - `"excel"` (requires `openxlsx2`)
#'   - `"clipboard"` (requires `clipr`)
#'   - `"word"` (requires `flextable` and `officer`)
#'
#'   gt's Word output does not keep the layout of the table: for a
#'   `.docx`, use `"word"`, or `"flextable"` in a document knitted to Word.
#' @param indent_text Prefix used for modality labels in report table building.
#'   Defaults to `"  "` (two spaces).
#' @param indent_text_excel_clipboard Stronger indentation used in Excel and
#'   clipboard exports. Defaults to six non-breaking spaces.
#' @param add_multilevel_header Logical. If `TRUE` (the default), merges top
#'   headers in Excel export. Only consulted for `output = "excel"` on a
#'   grouped table (`by` supplied): typed with another `output`, it is
#'   ignored with a warning (class `spicy_ignored_arg`), like the other
#'   arguments of one output (`excel_path`, `excel_sheet`,
#'   `clipboard_delim`, `word_path`, ...), and a one-way table, which has
#'   a single header row to begin with, does not use it.
#' @param blank_na_wide Logical. If `FALSE` (the default), `NA` values are kept
#'   as-is in `output = "data.frame"`. If `TRUE`, the empty cells of its
#'   statistic columns become empty strings (the columns become text).
#' @param excel_path Path for `output = "excel"`, ending in `".xlsx"`, in
#'   a directory that exists. Defaults to `NULL`. A file already at that
#'   path is replaced, unless `excel_append = TRUE`.
#' @param excel_sheet Sheet name for Excel export. `NULL` (the
#'   default) uses `"Categorical"`. A name Excel does not accept (empty or
#'   blank, longer than 31 characters, holding one of \code{[ ] : * ? /}, a
#'   backslash or a control character such as a tab, starting or ending
#'   with an apostrophe, or `"History"`) is an error.
#' @param excel_append Logical. `FALSE` (the default) writes a new
#'   workbook, replacing any file at `excel_path`. `TRUE` adds the table
#'   to the workbook at `excel_path`, on a new sheet after the others.
#'   Tables of different functions can share one workbook this way. If no
#'   file exists yet, it is created.
#'
#'   The workbook is read and written back by openxlsx2. The sheets
#'   already there keep their content: cells, formulas, styles, column
#'   widths, merged cells, data validation, conditional formatting,
#'   images, charts and pivot tables. The file itself is rewritten, as
#'   openxlsx2 writes it, and what openxlsx2 does not read is not
#'   guaranteed to survive.
#'
#'   When the workbook already has a sheet of that name (compared without
#'   regard to case, as Excel does), the new sheet takes the suffix
#'   `" (2)"`, `" (3)"`, and so on, as Excel names a copied sheet; the
#'   name is shortened first so that it stays within 31 characters. For
#'   the default name this is silent; a name given in `excel_sheet` is
#'   renamed with a warning (class `spicy_renamed_sheet`) that names the
#'   sheet written. A file open in Excel cannot be written: close it
#'   first.
#' @param clipboard_delim Delimiter for clipboard text export. Defaults
#'   to `"\t"`. A cell holding the delimiter itself, a double quote or
#'   a line break is quoted RFC 4180-style, so the grid survives
#'   whatever delimiter you choose.
#' @param word_path File path for `output = "word"`, ending in `".docx"`,
#'   in a directory that exists. Defaults to
#'   `NULL`. Before 0.13.0, supplying it with `output = "flextable"`
#'   also wrote a `.docx` as a side effect; it is now used exclusively
#'   by `output = "word"` (the contract shared with the rest of the
#'   table family) and is ignored, with a warning, under any other
#'   `output`.
#' @param word_template Optional path to a custom .docx file used as the
#'   template for `output = "word"`. The template's header, footer,
#'   page size, margins, and named styles ("Table Caption" in
#'   particular) are honored; the table is appended to the template
#'   body. Useful for institutional templates with pre-set headers
#'   ("APA Style", "Manuscript Submission Template", etc.). Default
#'   `NULL` (uses flextable's stock template).
#'
#'   **Customizing the caption appearance:** the table caption is
#'   tagged with the Word named style `"Table Caption"`. The visual
#'   rendering (italic / bold / color / font) follows whatever that
#'   style is set to in the docx template. The stock Word template
#'   renders `"Table Caption"` in italic, the type of the APA table
#'   title (APA Manual 7 section 7.11, p. 201), where the APA puts the
#'   bold table number on its own line above it (section 7.10,
#'   p. 200). For a different appearance (Nature-style
#'   bold non-italic, APA-strict 2-line bold-number / italic-title,
#'   etc.), edit the `"Table Caption"` style in a docx template and
#'   pass it via `word_template = "your_template.docx"`. Style-based
#'   delegation keeps the rendered caption consistent with the
#'   surrounding document and lets editorial conventions (Nature,
#'   APA-strict, journal-specific) be applied without modifying the
#'   call site.
#' @param word_append Logical. `FALSE` (the default) writes a new
#'   document, replacing any file at `word_path`. `TRUE` adds the table
#'   at the end of the file at `word_path`, on a new page, with its
#'   numbered caption and its note; the tables already there are left
#'   unchanged, and the caption numbers run on. Tables of different
#'   functions can share one file this way. If no file exists yet, it
#'   is created. `word_template` is read only when the file is created:
#'   given with `word_append = TRUE` for an existing file, it is ignored
#'   with a warning. A file open in Word cannot be written: close it
#'   first. Adding to an existing file needs officer 0.7.7 or later:
#'   earlier versions drop headers and footers of a document they reopen.
#' @param file Optional path of a file to write the table to, rendered by
#'   tinytable, as `output = "tinytable"` builds it. The extension, in any
#'   case, sets the format: `".html"` (a web page that holds the style
#'   sheet and the script of tinytable, so that it opens offline), `".tex"`
#'   (LaTeX), `".typ"` (Typst) or `".md"` (the Pandoc Markdown the table
#'   gives in a knitted document: characters escaped, the minus sign, the
#'   lead-in of the note in italics). A file already there is replaced.
#'   The function then returns the path invisibly. `file` goes with
#'   `output = "default"` or `"tinytable"`; a `.docx` or `.xlsx` file is
#'   written by `output = "word"` or `"excel"`. For another format of
#'   tinytable, build the table with `output = "tinytable"` and pass it to
#'   `tinytable::save_tt()`. Default `NULL` (no file).
#' @param user_na Logical. If `TRUE` (the default), declared missing
#'   values in the row variables and in `by` are treated as missing:
#'   they join the `"(Missing)"` level under `drop_na = FALSE`, and
#'   under `drop_na = TRUE` they are removed with a dedicated
#'   disclosure line (`Declared missing values removed: ...`). If
#'   `FALSE`, the declared codes stay valid categories. See the
#'   `r spicy:::.sec_link("Declared missing values", "freq")`
#'   section of [freq()].
#'
#' @param style A journal style: a theme name (`"jama"`, `"nejm"`,
#'   `"lancet"`, `"annals"`, `"apa"`, `"aer"`), a
#'   [spicy_style()] object, or `NULL` (the default). A style only
#'   changes DEFAULTS: any argument you pass explicitly wins over it.
#'   Set `options(spicy.style = )` for document-wide scope. A theme
#'   covers numeric formatting, the word that opens the note and the
#'   abbreviations the note defines, not full editorial conformity;
#'   `?spicy_style` lists the exact rules each one encodes and the
#'   official document they come from. An unknown name is an error.
#' @param v_digits Defunct. Renamed `effect_size_digits` in spicy 0.14.0,
#'   as in the other table functions; supplying `v_digits` is an error
#'   (class `spicy_defunct`).
#'
#' @inheritSection freq Declared missing values
#'
#' @return Depends on `output`:
#' \itemize{
#'   \item `"default"`: a `data.frame` of class
#'     `"spicy_categorical_table"` carrying the rendering metadata as
#'     attributes. Its columns are internal and can change without
#'     notice: read the numbers from `"data.frame"`, `"long"`,
#'     [broom::tidy()], [broom::glance()] or [as_structured()]. The object
#'     is returned visibly, so a bare `table_categorical(...)` call
#'     auto-prints the styled ASCII table at the console while
#'     `t <- table_categorical(...)` stays silent (print `t` to display
#'     the table).
#'   \item `"data.frame"`: the displayed table with its numbers, what
#'     [as.data.frame()][as.data.frame.spicy_categorical_table] of the
#'     default object returns: one row per printed row (the header row
#'     of each variable, which carries its *p*-value and its association
#'     measure, then one row per level). The key columns are `variable`
#'     (the column name), `label` (the label the rows display for it,
#'     see `r spicy:::.arg_link("labels")`), `level` and `.row_role`
#'     (`"factor_header"`,
#'     `"level"`, `"missing"` for the row of missing values the table
#'     adds, or `"total"` for the Total row of `total_row = TRUE`), then
#'     one column per displayed column, the name of a column of a group
#'     joining the group printed above it to the header printed under
#'     it: one pair `<group> n` / `<group> %` per group level (plus
#'     `Total` when `include_total = TRUE`), `p` (absent with
#'     `p_value = FALSE`), the
#'     association measure (named by its header: the symbol of the
#'     measure, `V`, its name for a measure without one, or `Effect size`
#'     when the row variables do not share one), its bounds `95% CI LL` /
#'     `95% CI UL` with `assoc_ci = TRUE`, and `SMD` with `smd = TRUE`.
#'     When `by = NULL`, these columns are `n` and `%`.
#'   \item `"long"`: a long `data.frame`, one row per variable, level and
#'     group, with columns `variable`, `label`, `level`, `.row_role` (the
#'     role of `level`: `"level"`, `"missing"` for the row of missing
#'     values, or `"total"` for the Total row of `total_row = TRUE`), then,
#'     when `by` is used, `group`, `.group_role` (the role
#'     of `group`: `"group"`, `"missing"` for the column of missing `by`
#'     values, or `"total"` for the margin) and `total` (`TRUE` on the
#'     rows of the margin and of the Total row), then `n`, `pct` (the
#'     percentage the table
#'     displays, in the direction of `percent`),
#'     then, with `by`, the test of the variable unless
#'     `p_value = FALSE`: `test_type` (`"chi_squared"` for Pearson's,
#'     `"n1_chi_squared"` for the N-1 chi-squared, `"fisher_exact"`,
#'     `"fisher_midp"` for the Fisher mid-p test, or `"fisher_exact_mc"`
#'     for the Monte Carlo estimate of Fisher's exact test), `statistic`
#'     and `df` (the chi-squared, Pearson's or the N-1, `NA` for a
#'     variable tested by an exact test), `p.value` (and `p_unadjusted`
#'     under `p_adjust`); and the association measure, whichever measure
#'     it is: `es_type` names it per row (`"cramer_v"`, `"phi"`, ...),
#'     `es_value` holds it, `es_ci_lower` / `es_ci_upper` its interval
#'     (`NA` unless `assoc_ci = TRUE`), and `smd_type` (`"binary"` or
#'     `"multinomial"`, the kernel the value came from) / `smd_value` the
#'     standardized mean difference. The measure and SMD columns are
#'     there whether or not they were requested, `NA` when not, so the
#'     schema does not move with an argument. The statistics of a
#'     variable sit on every row of its block.
#'   \item `"tinytable"`: a `tinytable` object.
#'   \item `"gt"`: a `gt_tbl` object.
#'   \item `"flextable"`: a `flextable` object.
#'   \item `"excel"` / `"word"`: writes to disk and returns the file
#'     path invisibly.
#'   \item `"clipboard"`: copies the table and returns the copied text
#'     invisibly.
#' }
#'
#' The note opens with the sample size, "N = 159." or, with `by`,
#' "N = 159: Women (n = 80), Men (n = 79).": the rows of the data the table
#' describes, and those of each group column in column order, the column
#' of missing `by` values included, so that the n add up to N. A row
#' missing `by` under `drop_na = TRUE` and a row with a missing weight
#' leave the table and are not counted; the note says how many. Under
#' `weights` the cells hold weighted counts and N counts rows: "N = 60
#' (unweighted).", a row of zero weight left out, as [stats::nobs()]
#' leaves it out of a weighted fit. One N per table, the missing values of
#' a variable in its `"(Missing)"` row or in the note. With `by`, the direction of the
#' percentages follows, then the weights. Their base takes no sentence:
#' the table shows it (see `r spicy:::.arg_link("percent_base")`).
#' `spicy_style(sample_size = "header")` moves the n of the groups into
#' the headers of their columns, "Women (n = 80)", the Total column headed
#' by N, and leaves "N = 159." in the note; `sample_size = "none"` leaves
#' the sentence out (see [spicy_style()]).
#'
#' The note, the `drop_na = TRUE` disclosure included, travels with the
#' table on every route, not just the console: `"default"` prints it
#' under the ASCII table, `"tinytable"` / `"gt"` / `"flextable"` /
#' `"word"` carry it as a table note, `"excel"` writes it below the body,
#' and the default object and the data frames of `"data.frame"` /
#' `"long"` keep the whole note as printed, its lead-in included, in
#' `attr(x, "note")` (`NULL` when there is nothing to say), so a pipeline
#' that renders the numbers itself can still state what left the table.
#' The default object also keeps the title the console prints, in
#' `attr(x, "title")`.
#' The same three objects record the direction of their percentages in
#' `attr(x, "percent")`: `"column"` or `"row"` (see
#' `r spicy:::.arg_link("percent")`), and
#' `"column"` for a table without `by`; and their base in
#' `attr(x, "percent_base")`, `"valid"` or `"total"`. The percentage
#' columns of `"data.frame"`, `pct` in `"long"` and the `proportion` of
#' [broom::tidy()] hold the shares the table displays, in that direction
#' and on that base: `NA` on the `"(Missing)"` row under `"valid"`.
#' On the `"tinytable"` route the note is set one size down;
#' `options(spicy.note_style)` governs that (see [table_regression()]).
#'
#' The Excel sheet carries the same title the console prints on its
#' first row; the table itself starts on row 3.
#'
#' @details
#' # Tests
#'
#' `r spicy:::.sec_anchor("Tests")`
#' When `by` is used, each selected variable is cross-tabulated
#' against the grouping variable with [cross_tab()] and tested on the
#' complete cases of its observed levels, a `"(Missing)"` level and a
#' declared level nobody holds left out: one *p*-value per variable,
#' in the `p` column. A table left with a single row or column (a
#' variable observed at one level, or in one group) is uninformative and
#' gets no test and no association measure, whatever `test` and
#' `assoc_measure` say: its `p` and measure cells show an en dash, the
#' undefined cell, and the note names no measure for it. A blank cell
#' only means a statistic that was not requested or does not apply.
#'
#' The chi-squared approximation is unreliable when expected counts are
#' small. Under `test = "auto"`, the default, a variable takes Pearson's
#' chi-squared test ([stats::chisq.test()]) when every expected count of
#' its table is at least 5, and Fisher's exact test
#' ([stats::fisher.test()]) otherwise: the rule gtsummary's `add_p()`
#' applies, with the same p-values. Fisher's exact test of a table
#' larger than 2x2 is the Freeman-Halton extension. When its exact
#' enumeration fails, which happens on large sparse tables, the
#' p-value is its Monte Carlo estimate over `simulate_B` tables drawn
#' with the observed margins: it is random, so call [set.seed()] first
#' to reproduce it. `test = "chisq"` tests every variable by the
#' chi-squared, the behavior before 0.14.0, and `test = "fisher"` every
#' variable by the exact test.
#'
#' Fisher's exact test is conservative: its actual level is often well
#' below the nominal one, at a cost in power. `test = "midp"` gives a 2x2
#' table (a two-level variable by two groups) the Fisher mid-p test, as
#' Fagerland, Lydersen and Laake (2017, equation 1.12, p. 28, and section
#' 4.4.6, p. 97) and Lydersen, Fagerland and Laake (2009, equation 12,
#' p. 1165) define it: the tables with the observed margins are ordered
#' by their hypergeometric probability, and the *p*-value adds the
#' probabilities of the tables less probable than the observed one to
#' half the probabilities of the tables as probable, the observed one
#' included, ties being read within the relative tolerance of
#' [stats::fisher.test()]. The mid-p test can exceed the nominal level,
#' usually by little, and Fagerland, Lydersen and Laake (2017, p. 175)
#' recommend it for all sample sizes. A variable whose table is not 2x2
#' follows `"auto"`, and the note names the test of each variable. The
#' central variant, twice the smaller one-sided mid-p (the `exact2x2` and
#' `epitools` packages; Agresti, 2019, p. 49), coincides with this one
#' when the row totals or the column totals are equal, except that it
#' gives 1 for the most probable table; it differs otherwise and is not
#' computed.
#'
#' `test = "n1"` applies the rule of Campbell (2007) to a 2x2
#' table. When every expected count is at least 1, the table takes the
#' N-1 chi-squared test: Pearson's statistic, with no continuity
#' correction, multiplied by (N - 1)/N and referred to a chi-squared
#' distribution with 1 degree of freedom, which is the Mantel-Haenszel
#' statistic of a single 2x2 table; `statistic` and `df` hold that
#' statistic in the long output.
#' Otherwise it takes Fisher's exact test, two-sided by Irwin's rule as
#' [stats::fisher.test()] computes it. Campbell found the N-1 test close
#' to its nominal level under that restriction, not without it. A
#' variable whose table is not 2x2 follows `"auto"`, and the note names
#' the test of each variable.
#'
#' The note names the test behind the *p*-values, "P-values: Pearson
#' chi-squared test (sex, education); Fisher exact test (smoking).", or
#' the one test when it covers them all, "P-value:" when the table shows
#' a single *p*-value. `test_type` in the long output gives the test of
#' each variable. See `r spicy:::.arg_link("correct")` /
#' `r spicy:::.arg_link("simulate_p")` to switch on Yates' continuity correction
#' or Monte Carlo
#' *p*-values for the chi-squared test, and see
#' `r spicy:::.arg_link("assoc_measure")` for
#' the per-row dispatch table used by `"auto"` (2x2 -> Phi, both ordered
#' -> Kendall's Tau-b, otherwise Cram&eacute;r's V). Without `by`, the table
#' reports the marginal frequency distribution of each variable with no
#' inferential statistics.
#'
#' The exact tests condition on counts. Under `weights`, they run on the
#' weighted table when its cells are whole numbers (frequency weights);
#' otherwise a variable that a rule sends to Fisher's exact test keeps
#' the chi-squared test, Pearson's under `test = "auto"` and the N-1
#' under Campbell's rule, with a warning (`spicy_fallback`), and
#' `test = "fisher"`, or `test = "midp"` on a 2x2 table, is an error. For
#' survey weights, [table_categorical_svy()] gives the design-based test.
#'
#' The test and the measure are two decisions with two arguments:
#' `p_value = FALSE` removes the test, `assoc_measure = "none"` the
#' measure. Together they give a purely descriptive table, which keeps
#' the group columns and their headers; `smd` stays available.
#'
#' For model-based comparisons (cluster-robust SE, weighted contrasts,
#' fitted means) on continuous outcomes, see [table_continuous_lm()].
#' For descriptive (empirical) comparisons on continuous outcomes, see
#' [table_continuous()].
#'
#' # Groups with no data
#'
#' A variable with no observed value in a group of `by` that holds rows,
#' typically a question not asked in that group, has no data there, which
#' is not a missing answer. Its cells in that group show an en dash
#' (`NA` in the data frames, in [tidy()][tidy.spicy_categorical_table]
#' and in [as_structured()]), and its rows there are left out of
#' everything computed for that variable: the missing values the note
#' counts, the `Total` column, the `"(Missing)"` row, the test, the
#' association measure and the SMD. A variable left with fewer than two
#' groups with data is not compared: its `p` and measure cells show the
#' dash, and the note names no test and no measure for it. The note
#' says "No data for X in G.", in one sentence for the variables with no
#' data in the same groups ("No data for X and Y in G."). Without `by`, a
#' variable with no observed value at all keeps its declared levels (its
#' one row when it declares none) with the dash, and the note says "No
#' data for X." The column of missing `by` values is never named as such
#' a group: it shows the dash, as the groups do, only for a variable with
#' no observed value at all. A declared level of `by` that holds no row
#' keeps its zero column.
#'
#' # Multiple-comparison adjustment
#'
#' `r spicy:::.sec_anchor("Multiple-comparison adjustment")`
#' The p-values of a descriptive table describe: they test no
#' prespecified hypothesis. STROBE (explanation of item 14) advises
#' against significance tests in descriptive tables, hence the default
#' `p_adjust = "none"`.
#'
#' When a journal or a protocol asks for adjusted p-values anyway,
#' `p_adjust` applies [stats::p.adjust()] to the family of every test in
#' the table: one p-value per variable (one per block in
#' [table_outcome()]), never the rows of one variable, which share one
#' test. `"holm"` suits a confirmatory set of comparisons, `"BH"` a
#' screening one; [table_regression()] lists the methods. A test that
#' returned no p-value stays out of the family.
#'
#' The adjustment runs before any formatting, so the `p` column and its
#' `<.001` threshold show the adjusted values, and the table note gives
#' the number of tests and the method. The raw p-values stay in the
#' object: a `p_unadjusted` column next to the p-value column of the
#' returned data frames, and `col_meta$p$p_unadjusted` (with the method
#' in `p_adjust` and the family size in `p_adjust_m`) in
#' [as_structured()]. Without `by`, or with `p_value = FALSE`, the table
#' shows no p-value to adjust, and a `p_adjust` other than `"none"` is an
#' error. A family that spans several tables is adjusted by
#' [p_adjust_tables()].
#'
#' # Standardized mean difference
#'
#' `r spicy:::.sec_anchor("Standardized mean difference")`
#' `smd = TRUE` adds an `SMD` column with the balance diagnostic of
#' the Table 1 literature, on the variable row beside `p`. For a
#' two-category variable it is the Bernoulli form,
#'
#' \deqn{\mathrm{SMD} = \frac{p_1 - p_2}{\sqrt{(p_1(1-p_1) +
#' p_2(1-p_2)) / 2}}}
#'
#' with \eqn{p} the proportion of the SECOND category, **signed**,
#' group 1 minus group 2 in the order the table displays them. Note
#' the denominator: the Bernoulli variance \eqn{p(1-p)} at *n*, not
#' `var()` at \eqn{n-1}, which would be 19% off on a small table.
#'
#' "Second category" is the order the table shows, which is worth
#' knowing for a **logical** variable: spicy displays `TRUE` then
#' `FALSE`, so the sign is taken on `FALSE`, where `tableone` and
#' `cobalt` coerce with `factor()` (`FALSE`, `TRUE`) and take it on
#' `TRUE`, the same magnitude with the opposite sign. Convert to a
#' factor with the level order you want if the direction matters.
#'
#' For three or more categories it is the multivariate form of Yang
#' and Dalton (2012, SAS Global Forum 335-2012),
#'
#' \deqn{\mathrm{SMD} = \sqrt{T' S^{-} T}}
#'
#' with \eqn{T} the difference of the two profiles of proportions
#' (first category dropped) and \eqn{S} the mean of their multinomial
#' covariance matrices. This is a Mahalanobis distance: it is
#' **unsigned**, it is **not bounded by 1**, and \eqn{S^{-}} is a
#' pseudo-inverse, because a declared-but-unobserved category makes
#' \eqn{S} singular and `solve()` would abort where the
#' pseudo-inverse returns exactly the value that category's absence
#' implies. Which kernel a row took is published as `smd_type` in the
#' `"long"` output, and the unsigned reading is stated in the table
#' note whenever a variable has more than two categories. The
#' `MASS` package is needed for this arm only.
#'
#' Two profiles with **no category in common** have an infinite
#' standardized distance. The pseudo-inverse would quietly publish a
#' finite number there, so the cell is an en-dash and a classed
#' warning says why. The same applies when each group is constant on
#' a different category, where the naive route publishes `0`, that is,
#' "perfectly balanced" for the most imbalanced variable possible.
#'
#' Conventions shared with [table_continuous()]: exactly two groups
#' (three or more are refused, not averaged over pairs); complete
#' cases on the observed groups, so a `drop_na = FALSE` "(Missing)"
#' level is displayed and never enters the diagnostic; no confidence
#' interval and no p-value, by design. Under `weights` the profiles
#' are the weighted proportions, which makes this column agree with
#' both the frequency and the survey-design readings: a profile of
#' proportions is invariant to a global rescaling of the weights, so
#' `rescale` cannot move it. (Only the continuous arm has a
#' convention to choose there.)
#'
#' The `SMD` cell keeps its leading zero where the association cell
#' drops it: the APA strip belongs to a bounded measure, and this one
#' is not bounded. The two columns therefore print `0.45` and `.45`
#' side by side, on purpose.
#'
#' A balance table usually shows no test: `p_value = FALSE` removes the
#' `p` column here as it does in [table_continuous()], so a table mixing
#' continuous and categorical variables can drop both. [inline()]
#' quotes the cell from the variable row (`inline(tbl, smoking,
#' column = "smd")`).
#'
#' # Display conventions
#'
#' Decimal alignment, *p*-value formatting, and required suggested
#' packages per output engine are documented under
#' `r spicy:::.arg_link("align")`,
#' `r spicy:::.arg_link("p_digits")`, and `r spicy:::.arg_link("output")`
#' respectively.
#'
#' Counts are displayed as integers: weighted counts are rounded
#' (ties half to even, the R convention) at display time only, in
#' cells and margins alike, the SPSS Crosstabs convention. Cells
#' and margins are rounded independently, so small display
#' discrepancies are possible (e.g. two cells of exactly 0.5 each
#' display as `0` while their `Total` of 1.0 displays as `1`). The
#' machine outputs (`"data.frame"`, `"long"`) carry the exact
#' weighted counts and full-precision percentages.
#'
#' @references
#' Agresti, A. (2019). *An Introduction to Categorical Data Analysis* (3rd
#' ed.). Wiley.
#'
#' American Psychological Association. (2020). *Publication manual of the
#' American Psychological Association* (7th ed.).
#' \doi{10.1037/0000165-000}
#'
#' Campbell, I. (2007). Chi-squared and Fisher-Irwin tests of two-by-two
#' tables with small sample recommendations. *Statistics in Medicine*,
#' 26(19), 3661-3675. \doi{10.1002/sim.2832}
#'
#' Fagerland, M. W., Lydersen, S., & Laake, P. (2017). *Statistical
#' Analysis of Contingency Tables*. Chapman and Hall/CRC.
#' \doi{10.1201/9781315374116}
#'
#' Lydersen, S., Fagerland, M. W., & Laake, P. (2009). Recommended tests
#' for association in 2 x 2 tables. *Statistics in Medicine*, 28(7),
#' 1159-1175. \doi{10.1002/sim.3531}
#'
#' Vandenbroucke, J. P., von Elm, E., Altman, D. G., Gøtzsche, P. C.,
#' Mulrow, C. D., Pocock, S. J., Poole, C., Schlesselman, J. J., &
#' Egger, M. (2007). Strengthening the reporting of observational studies
#' in epidemiology (STROBE): Explanation and elaboration. *PLoS
#' Medicine*, 4(10), e297. \doi{10.1371/journal.pmed.0040297}
#'
#' @family spicy tables
#' @seealso [table_continuous()] for empirical comparisons on
#'   continuous outcomes; [table_continuous_lm()] for the model-based
#'   companion (heteroskedasticity-consistent / cluster-robust /
#'   bootstrap / jackknife SE, fitted means, weighted contrasts);
#'   [cross_tab()] for two-way cross-tabulations; [freq()] for
#'   one-way frequency tables.
#'
#' @examples
#' # --- Basic usage ---------------------------------------------------------
#'
#' # Default: ASCII console table grouped by sex.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = sex
#' )
#'
#' # One-way frequency-style table (no `by`).
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity)
#' )
#'
#' # Purely descriptive grouped table: no test, no association measure.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = sex,
#'   p_value = FALSE,
#'   assoc_measure = "none"
#' )
#'
#' # A small sample: `smoking` has an expected count below 5 and takes
#' # Fisher's exact test; the note names the test of each variable.
#' table_categorical(
#'   sochealth[1:40, ],
#'   select = c(smoking, physical_activity),
#'   by = sex
#' )
#'
#' # Pretty labels keyed by column name.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = education,
#'   labels = c(
#'     smoking           = "Current smoker",
#'     physical_activity = "Physical activity"
#'   )
#' )
#'
#' # Survey weights with rescaling.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = education,
#'   weights = "weight",
#'   rescale = TRUE
#' )
#'
#' # Confidence interval for the association measure.
#' table_categorical(
#'   sochealth,
#'   select = smoking,
#'   by = education,
#'   assoc_ci = TRUE
#' )
#'
#' # --- Per-variable association measure ----------------------------------
#'
#' # Default (`assoc_measure = "auto"`): one measure per row variable based on
#' # the variable type (2x2 -> Phi, both ordered factors -> Kendall's Tau-b,
#' # otherwise Cramer's V). When the chosen measures differ across rows, the
#' # column header collapses to `"Effect size"` and the note names the
#' # measure used for each variable.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, education),
#'   by = sex
#' )
#'
#' # Force a uniform measure across all row variables: its symbol, V,
#' # heads the column, and the note defines it.
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, education),
#'   by = sex,
#'   assoc_measure = "cramer_v"
#' )
#'
#' # Per-variable override (recommended named form).
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, education, self_rated_health),
#'   by = sex,
#'   assoc_measure = c(
#'     smoking           = "phi",        # binary x binary
#'     education         = "cramer_v",   # multi-category nominal
#'     self_rated_health = "tau_b"       # ordinal x binary, Tau-b
#'   )
#' )
#'
#' # --- Output formats -----------------------------------------------------
#'
#' # The rendered outputs below all wrap the same call:
#' #   table_categorical(sochealth,
#' #                     select = c(smoking, physical_activity),
#' #                     by = sex)
#' # only `output` changes. Assign each result to a variable -- some
#' # engines auto-print as a console-friendly text fallback inside
#' # the `?` help viewer.
#'
#' # Wide data.frame (one row per modality).
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = sex,
#'   output = "data.frame"
#' )
#'
#' # Long data.frame (one row per (modality x group)).
#' table_categorical(
#'   sochealth,
#'   select = c(smoking, physical_activity),
#'   by = sex,
#'   output = "long"
#' )
#'
#' \donttest{
#' # Rendered HTML / docx objects -- best viewed inside a
#' # Quarto / R Markdown document or a pkgdown article.
#' if (requireNamespace("tinytable", quietly = TRUE)) {
#'   tt <- table_categorical(
#'     sochealth, select = c(smoking, physical_activity), by = sex,
#'     output = "tinytable"
#'   )
#' }
#' if (requireNamespace("gt", quietly = TRUE)) {
#'   tbl <- table_categorical(
#'     sochealth, select = c(smoking, physical_activity), by = sex,
#'     output = "gt"
#'   )
#' }
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   ft <- table_categorical(
#'     sochealth, select = c(smoking, physical_activity), by = sex,
#'     output = "flextable"
#'   )
#' }
#'
#' # Excel and Word: write to a temporary file.
#' if (requireNamespace("openxlsx2", quietly = TRUE)) {
#'   tmp <- tempfile(fileext = ".xlsx")
#'   table_categorical(
#'     sochealth, select = c(smoking, physical_activity), by = sex,
#'     output = "excel", excel_path = tmp
#'   )
#'   unlink(tmp)
#' }
#' if (
#'   requireNamespace("flextable", quietly = TRUE) &&
#'     requireNamespace("officer", quietly = TRUE)
#' ) {
#'   tmp <- tempfile(fileext = ".docx")
#'   table_categorical(
#'     sochealth, select = c(smoking, physical_activity), by = sex,
#'     output = "word", word_path = tmp
#'   )
#'   unlink(tmp)
#' }
#' }
#'
#' \dontrun{
#' # Clipboard: writes to the system clipboard.
#' table_categorical(
#'   sochealth, select = c(smoking, physical_activity), by = sex,
#'   output = "clipboard"
#' )
#' }
#'
#' @inheritSection freq Rounding
#' @export
table_categorical <- function(
  data,
  select = tidyselect::everything(),
  by = NULL,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  levels_keep = NULL,
  factor_levels = c("observed", "all"),
  include_total = TRUE,
  total_row = FALSE,
  drop_na = FALSE,
  weights = NULL,
  rescale = getOption("spicy.rescale", FALSE),
  correct = FALSE,
  simulate_p = FALSE,
  simulate_B = 2000,
  test = c("auto", "chisq", "fisher", "midp", "n1"),
  p_value = NULL,
  p_adjust = "none",
  percent = c("column", "row"),
  percent_base = c("valid", "total"),
  percent_digits = 1,
  p_digits = 3,
  effect_size_digits = 2,
  assoc_measure = "auto",
  assoc_ci = FALSE,
  smd = FALSE,
  decimal_mark = ".",
  align = c("decimal", "center", "right"),
  note = NULL,
  note_add = NULL,
  note_source = NULL,
  output = c(
    "default",
    "data.frame",
    "long",
    "tinytable",
    "gt",
    "flextable",
    "excel",
    "clipboard",
    "word"
  ),
  indent_text = "  ",
  indent_text_excel_clipboard = strrep("\u00A0", 6),
  add_multilevel_header = TRUE,
  blank_na_wide = FALSE,
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  user_na = TRUE,
  style = NULL,
  v_digits
) {
  .p_family_enter(parent.frame())
  # Migration guard first, so an old `v_digits =` call gets the new name
  # before any other validation can fire.
  if (!missing(v_digits)) {
    .abort_renamed_arg(
      "table_categorical",
      "v_digits",
      "effect_size_digits",
      deparse1(substitute(v_digits))
    )
  }
  select_missing <- missing(select)
  # A journal / locale style only moves DEFAULTS (see `?spicy_style`).
  .style_pushed <- .style_begin(style, match.call(), environment())
  on.exit(.style_end(.style_pushed), add = TRUE)
  output <- spicy_match_arg(output)
  output <- .output_for_file(file, output)
  .check_output_files(
    output,
    excel_path = excel_path,
    excel_sheet = excel_sheet,
    excel_append = excel_append,
    word_path = word_path,
    word_append = word_append
  )
  # Decision 16: NULL resolves to the family's registry sheet name,
  # keeping the usage line of the Rd clean of a display string.
  if (is.null(excel_sheet)) {
    excel_sheet <- .excel_default_sheet("excel_sheet_categorical")
  }
  align <- spicy_match_arg(align)
  test <- spicy_match_arg(test)
  percent <- spicy_match_arg(percent)
  percent_base <- spicy_match_arg(percent_base)
  factor_levels <- match_varlist_factor_levels(factor_levels)

  .check_data_frame(data, "table_categorical")
  .check_labels_arg(labels)
  .check_note_labels_arg(note_labels)
  .check_note_args(note, note_add, note_source)
  note <- .note_raw_arg(note)
  note_add <- .note_raw_arg(note_add)
  note_source <- .note_raw_arg(note_source)
  by_quo <- rlang::enquo(by)
  has_group <- !rlang::quo_is_null(by_quo)
  by_name <- NULL
  if (has_group) {
    by_name <- resolve_single_column_selection(by_quo, data, "by")
  }
  # `p_value`: the switch of the chi-squared test, as in the siblings.
  # NULL shows it whenever `by` is supplied; FALSE removes `p`, `Chi2`
  # and `df` from every output (decision of 2026-10-17, issue #9).
  if (
    !is.null(p_value) &&
      (!is.logical(p_value) || length(p_value) != 1L || is.na(p_value))
  ) {
    spicy_abort(
      "`p_value` must be TRUE, FALSE, or NULL.",
      class = "spicy_invalid_input"
    )
  }
  .check_desc_p_adjust(p_adjust, has_group, p_value)
  p_value_explicit <- !is.null(p_value)
  if (!p_value_explicit) {
    p_value <- has_group
  }
  if (p_value && !has_group) {
    if (p_value_explicit) {
      spicy_warn(
        "`p_value` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    p_value <- FALSE
  }
  # Validated HERE rather than beside the other logicals below: the
  # refusal of a `by`-less `smd` reads it a few lines from now, and a
  # non-logical value must not reach `&&` first.
  validate_logical_scalar(smd, "smd")
  validate_logical_scalar(assoc_ci, "assoc_ci")
  if (smd && !has_group) {
    spicy_warn(
      "`smd` is ignored when `by` is not used: a standardized mean difference compares two groups.",
      class = "spicy_ignored_arg"
    )
  }
  do_smd <- smd && has_group

  # The weights column, by name (NULL for a vector of weights): a role of
  # the selection below, and the name the note's weights sentence gives.
  weights_name <- detect_weights_column_name(rlang::enquo(weights), data)
  # The `by` and weights columns are outside the selection: `everything()`
  # and the other helpers skip them, and pointing at one in `select`, by
  # name or by position, is an error (a variable crossed with itself, or
  # the weights tabulated).
  select_names <- .resolve_selection_without(
    rlang::enquo(select),
    data,
    roles = c(by = by_name, weights = weights_name)
  )
  if (!select_missing && length(select_names) == 0L) {
    .abort_empty_selection("select")
  }
  # Select-less call: restrict the `everything()` default to eligible
  # categorical columns (factor, character, logical, labelled) -- the
  # categorical mirror of the numeric auto-restriction in the continuous
  # companions. An explicit `select` is taken verbatim so numeric-coded
  # categorical variables can still be tabulated by naming them.
  if (select_missing) {
    select_names <- .cat_default_select(select_names, data)
    if (length(select_names) == 0L) {
      .abort_empty_selection("select", "categorical")
    }
  }
  # bit64::integer64 columns tabulate as raw denormal doubles
  # ("9.88e-324" levels) unless the bit64 namespace happens to be
  # loaded; the select-less default already excludes them via the
  # eligibility filter above, so this fires only for explicitly
  # named columns and `by`.
  .check_integer64_columns(
    data,
    c(select_names, by_name),
    "table_categorical"
  )
  # A name of `labels` or `note_labels` that is no variable of the table
  # warns, and is left out.
  .warn_unknown_label_names(
    c(select_names, by_name, weights_name),
    labels,
    note_labels
  )
  weights_note <- .weights_note_label(weights_name, data, labels, note_labels)
  # The "by" title names the grouping variable under the same `labels`
  # as the rows (see `resolve_variable_labels()`), as table_continuous()
  # does. Resolved first: `labels` then becomes the rows' labels.
  by_label <- if (is.null(by_name)) {
    NULL
  } else {
    resolve_variable_labels(data, by_name, labels)
  }
  labels <- resolve_variable_labels(data, select_names, labels)
  # The labels of the apparatus: the title and every sentence of the note
  # name a variable as `note_labels` names it, else as the rows do.
  note_labs <- .note_labels_of(select_names, labels, note_labels)
  by_note <- if (!is.null(by_name)) {
    .note_labels_of(by_name, by_label, note_labels)
  }
  .check_note_label_collisions(
    c(select_names, by_name),
    c(labels, by_label),
    c(note_labs, by_note),
    note_labels
  )
  # `levels_keep` as one entry per variable: a vector applies to all of
  # them, a named list to the variables it names.
  levels_keep <- .cat_levels_keep_spec(levels_keep, select_names)
  # The rows are keyed by column name, which no two variables share; two
  # may show the same label. The wide frames show the label in place of
  # the key; the long frames publish both, as `table_continuous()` does:
  # `variable` the column name, `label` beside it the label displayed.
  label_of_key <- function(key) labels[match(key, select_names)]
  with_label <- function(df) {
    nm <- names(df)
    at <- match("variable", nm)
    df$label <- label_of_key(df$variable)
    df[c(nm[seq_len(at)], "label", nm[-seq_len(at)])]
  }
  # The fixed keys of the rows a long frame carries (O10 of the coherence
  # audit), each beside the key column it describes: `.row_role` is the
  # role of `level` ("missing" on the row of missing values the table
  # adds, "total" on the Total row of `total_row = TRUE`, "level"
  # elsewhere), `.group_role` the role of `group` ("missing" on the column
  # of missing `by` values, "total" on the margin, "group" elsewhere), and
  # `total` flags the margin and the Total row. The KEY, never the label:
  # a translated "(Missing)" still reads as "missing", and a level of
  # another variable that happens to read the same as "level" -- the rule
  # of the typed view. The Total row is the `.total_row` flag of the
  # compute frame, which leaves the frame here. `missing_vars`,
  # `missing_group`, `missing_label` and `margin_key` are read when the
  # frame is built.
  with_keys <- function(df) {
    total_row_cells <- if (is.null(df[[".total_row"]])) {
      # Unreachable: every compute frame is built with `.total_row`, an
      # empty one included (`logical(0)`).
      rep(FALSE, nrow(df)) # nocov
    } else {
      df[[".total_row"]] %in% TRUE
    }
    df[[".total_row"]] <- NULL
    role <- ifelse(
      total_row_cells,
      "total",
      ifelse(
        df$variable %in% missing_vars & df$level == missing_label,
        "missing",
        "level"
      )
    )
    df <- .insert_cols_after(df, list(.row_role = role), "level")
    if (!"group" %in% names(df)) {
      return(df)
    }
    margin <- if (isTRUE(include_total)) {
      df$group == margin_key
    } else {
      rep(FALSE, nrow(df))
    }
    group_role <- ifelse(
      margin,
      "total",
      ifelse(missing_group & df$group == missing_label, "missing", "group")
    )
    .insert_cols_after(
      df,
      list(.group_role = group_role, total = margin | total_row_cells),
      "group"
    )
  }

  validate_logical_scalar(include_total, "include_total")
  validate_logical_scalar(total_row, "total_row")
  validate_logical_scalar(drop_na, "drop_na")
  validate_logical_scalar(user_na, "user_na")
  # Declared missing values (see the "Declared missing values" section
  # of ?freq): with `user_na = TRUE` declared codes become regular NA
  # up front, so they join the "(Missing)" level under drop_na = FALSE
  # and the disclosed removal under drop_na = TRUE; with `user_na =
  # FALSE` the declaration is dropped and the codes stay categories.
  resolve_user_na <- function(v) {
    if (isTRUE(user_na)) .user_na_to_na(v) else .user_na_zap(v)
  }
  # Truthfulness ledger for drop_na = TRUE: per-variable NA counts (and
  # the by-variable's, in grouped tables) removed before tabulation,
  # split between regular NA and declared missing values.
  # Surfaced as a "Missing values removed: ..." table note -- dropping
  # is an analyst choice that the READER must be able to see.
  na_dropped <- integer(0)
  user_na_dropped <- integer(0)
  by_na_dropped <- 0L
  # The groups of `by` in which a variable has no data: rows there, and
  # not one observed value -- typically a question not asked in that
  # group. That is not a missing answer. The variable's cells in such a
  # group are NA in the compute frame and show `cell_undefined` on every
  # route, and its rows there leave everything computed for it: the
  # missing-value counts, the margin, the `(Missing)` row, the test, the
  # association measure and the SMD. Named by variable, the groups in
  # table order. Without `by`, `no_data_vars` lists the variables with
  # no observed value at all.
  no_data_groups <- list()
  no_data_vars <- character(0)
  # The missing-data sentences of the note, (b) of `.compose_note()`:
  # what drop_na = TRUE removed, then the groups with no data. NULL when
  # there is nothing to say. Read lazily at assembly time, after the
  # tabulation loops have filled the ledger.
  # `collapse = FALSE` gives the sentences apart, the parts of the note
  # `table_stack()` merges.
  build_missing_note <- function(collapse = TRUE) {
    # Each variable is named by its label in the apparatus (`note_labs`
    # above), and `by` closes the list.
    label_of <- stats::setNames(note_labs, select_names)
    na_dropped <- .with_group_counts(
      .label_counts(na_dropped, label_of),
      by_note,
      by_na_dropped
    )
    user_na_dropped <- .label_counts(user_na_dropped, label_of)
    parts <- character(0)
    if (drop_na && length(na_dropped)) {
      parts <- c(
        parts,
        paste0(
          spicy_str("note_missing_removed"),
          .join_note_vars(
            spicy_fmt("note_missing_item", names(na_dropped), na_dropped)
          ),
          "."
        )
      )
    }
    if (drop_na && length(user_na_dropped)) {
      parts <- c(
        parts,
        paste0(
          spicy_str("note_declared_missing_removed"),
          .join_note_vars(
            spicy_fmt(
              "note_missing_item",
              names(user_na_dropped),
              user_na_dropped
            )
          ),
          "."
        )
      )
    }
    # The rows a missing weight removed, whatever `drop_na`: the
    # tabulation leaves them out. Said here, as every table that takes
    # `weights` says it, and not by a warning.
    n_na_weights <- if (is.null(weights_vec)) 0L else sum(is.na(weights_vec))
    if (n_na_weights > 0L) {
      parts <- c(
        parts,
        spicy_fmt(
          "note_rows_missing_weights",
          weights_note %||% spicy_str("note_weights_fallback"),
          n_na_weights
        )
      )
    }
    # One sentence per set of groups, the variables in the order of
    # `select`.
    no_data <- if (has_group) {
      shown <- intersect(select_names, names(no_data_groups))
      if (length(shown)) {
        .no_data_sentences(unname(label_of[shown]), no_data_groups[shown])
      }
    } else if (length(no_data_vars)) {
      .no_data_sentences(unname(label_of[no_data_vars]))
    }
    parts <- c(parts, no_data)
    if (!collapse) {
      return(parts)
    }
    if (length(parts)) paste(parts, collapse = " ") else NULL
  }
  # The sample size, the first sentence of the note (decision of
  # 2026-10-28, dev/decisions/2026-10-28-note-effectif.md): the rows of the
  # data the table describes, less those a missing or zero weight takes out
  # of the table (counted as `nobs()` counts a weighted fit), and under
  # `by` the rows of each group column, in column order
  # and under the label its spanner shows, the column of missing `by`
  # values included, so that the n add up to N. Under `drop_na = TRUE` a
  # row missing `by` leaves every variable and is not in N (the
  # missing-values sentence counts it). One N per table: a variable's own
  # missing values are in its `(Missing)` row or in that sentence. Rows,
  # never weights, so a weighted table says N is unweighted. `size_groups`,
  # `missing_group` and `g_fac` are read when the note is built.
  # The rows of each group column, named by its key: the n of the
  # sentence, and of the headers under `spicy_style(sample_size =
  # "header")` (`.sample_size_header_n()`).
  size_group_counts <- function() {
    rows_in <- .weighted_rows_in(weights_vec, nrow(data))
    g_chr <- as.character(g_fac)
    n_groups <- vapply(
      size_groups,
      function(lev) {
        at <- if (missing_group && identical(lev, missing_label)) {
          is.na(g_chr)
        } else {
          !is.na(g_chr) & g_chr == lev
        }
        sum(rows_in & at)
      },
      integer(1)
    )
    stats::setNames(n_groups, size_groups)
  }
  build_size_note <- function() {
    weighted <- !is.null(weights_vec)
    if (!has_group) {
      rows_in <- .weighted_rows_in(weights_vec, nrow(data))
      return(.sample_size_sentence(sum(rows_in), weighted = weighted))
    }
    .sample_size_sentence(
      groups = size_group_counts(),
      weighted = weighted,
      in_header = TRUE
    )
  }
  # What the numbers are, (a) of `.compose_note()`, in this order: the
  # sample size; under `by`, the direction of the percentages, column or
  # row (decision of 2026-10-28: one table of a report that says it and
  # the next that does not leave the reader to add up the cells); then the
  # weights, in the words of `table_continuous()` (decision 17). The base
  # of the percentages takes no sentence: the table shows it, the levels
  # summing to 100 and the `(Missing)` row with a count and no percentage.
  build_what_note <- function(collapse = TRUE) {
    parts <- c(
      build_size_note(),
      if (has_group) {
        spicy_str(
          if (identical(percent, "row")) {
            "note_percent_row"
          } else {
            "note_percent_column"
          }
        )
      },
      if (!is.null(weights_vec)) {
        spicy_fmt(
          "note_weighted_by",
          weights_note %||% spicy_str("note_weights_fallback")
        )
      }
    )
    if (!collapse) {
      return(parts)
    }
    paste(parts, collapse = " ")
  }
  validate_logical_scalar(rescale, "rescale")
  validate_logical_scalar(correct, "correct")
  validate_logical_scalar(simulate_p, "simulate_p")
  if (
    !is.numeric(simulate_B) ||
      length(simulate_B) != 1 ||
      is.na(simulate_B) ||
      simulate_B < 1
  ) {
    spicy_abort(
      "`simulate_B` must be a positive integer.",
      class = "spicy_invalid_input"
    )
  }
  simulate_B <- as.integer(simulate_B)
  validate_logical_scalar(add_multilevel_header, "add_multilevel_header")
  validate_logical_scalar(blank_na_wide, "blank_na_wide")
  validate_decimal_mark(decimal_mark)
  percent_digits <- validate_digit_arg(percent_digits, "percent_digits")
  effect_size_digits <- validate_digit_arg(
    effect_size_digits,
    "effect_size_digits"
  )
  # `p_digits` has a stricter floor than the other digits arguments:
  # a 0-decimal p-value is meaningless, and `format_p_value()` would
  # silently fall back to 3 decimals. Same classed check as
  # table_continuous() / table_continuous_lm() / cross_tab().
  p_digits <- validate_digit_arg(p_digits, "p_digits", min = 1L)
  # An argument of one route only (`word_path` is a save path for
  # `output = "word"`, ...) typed with another `output` reaches nothing:
  # the family's warning says so, once the arguments are valid.
  .warn_ignored_output_args(output, names(match.call()))

  if (!has_group) {
    if (!include_total) {
      spicy_warn(
        "`include_total` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (correct) {
      spicy_warn(
        "`correct` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (simulate_p) {
      spicy_warn(
        "`simulate_p` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (!identical(test, "auto")) {
      spicy_warn(
        "`test` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (identical(percent, "row")) {
      spicy_warn(
        "`percent` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (!isTRUE(all(as.character(assoc_measure) == "auto"))) {
      spicy_warn(
        "`assoc_measure` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    if (assoc_ci) {
      spicy_warn(
        "`assoc_ci` is ignored when `by` is not used.",
        class = "spicy_ignored_arg"
      )
    }
    include_total <- TRUE
    # The one direction a one-way table has: each variable's distribution.
    percent <- "column"
  }
  # Yates' correction and the Monte Carlo p-value change the chi-squared
  # test and nothing else (the association measures are computed apart),
  # so without the test they have nothing to change. Switched off for the
  # internal calls too: a simulation would draw from the session's RNG
  # for a p-value nobody sees.
  if (has_group && !p_value) {
    if (correct) {
      spicy_warn(
        "`correct` is ignored when `p_value = FALSE`.",
        class = "spicy_ignored_arg"
      )
    }
    if (simulate_p) {
      spicy_warn(
        "`simulate_p` is ignored when `p_value = FALSE`.",
        class = "spicy_ignored_arg"
      )
    }
    if (!identical(test, "auto")) {
      spicy_warn(
        "`test` is ignored when `p_value = FALSE`.",
        class = "spicy_ignored_arg"
      )
    }
    correct <- FALSE
    simulate_p <- FALSE
  }
  # The exact test has neither a continuity correction nor a simulated
  # chi-squared to take: under `test = "fisher"` the two switches reach
  # no variable. Yates' correction belongs to the Pearson chi-squared of a
  # 2 x 2 table, which `"midp"` and `"n1"` give a test of their own, so it
  # reaches no variable under them either. Otherwise the switches reach
  # the variables the Pearson chi-squared tests, decided per variable
  # below.
  if (has_group && p_value && test %in% c("fisher", "midp", "n1")) {
    if (correct) {
      spicy_warn(
        sprintf("`correct` is ignored when `test = \"%s\"`.", test),
        class = "spicy_ignored_arg"
      )
    }
    correct <- FALSE
  }
  if (has_group && p_value && identical(test, "fisher")) {
    if (simulate_p) {
      spicy_warn(
        "`simulate_p` is ignored when `test = \"fisher\"`.",
        class = "spicy_ignored_arg"
      )
    }
    simulate_p <- FALSE
  }

  weights_quo <- rlang::enquo(weights)
  weights_vec <- resolve_weights_argument(weights_quo, data, "weights")
  # Checked here, so the error names this function rather than the
  # `cross_tab()` / `freq()` the tabulation calls: the values those two
  # accept (NA allowed, an all-zero vector too).
  .check_weights_values(weights_vec, require_positive = FALSE)

  # Without weights there is nothing to rescale: a `rescale = TRUE` typed
  # in the call warns, one read from `options(spicy.rescale)` does not.
  if (isTRUE(rescale) && is.null(weights_vec)) {
    if (!missing(rescale)) {
      .warn_ignored("rescale", "when `weights` is not supplied")
    }
    rescale <- FALSE
  }

  # The label of the row (and, under `by`, the column) of missing values.
  # A variable that displays a level with this label beside that row is
  # refused where the row is appended (`.cat_missing_row_guard()`), and so
  # is a `by` beside that column, so the label is never renamed. The rows
  # of missing values are those of the variables in `missing_vars`, which
  # the typed view reads: a level with this label in a variable without
  # missing values is a level.
  missing_label <- spicy_str("row_missing_level")
  missing_vars <- character(0)
  # Whether `by` has a column of missing values (set where it is added).
  missing_group <- FALSE
  # The variables whose row of missing values stands outside the base of
  # their column percentages (`percent_base = "valid"`): its percentage
  # cells are blank on every route, the cell of a quantity that does not
  # apply, and NA in the machine outputs. Set in the tabulation loops.
  blank_pct_vars <- character(0)
  # The label of the Total row of `total_row = TRUE`: the margin's, the
  # word a categorical table puts over its count margin. The row itself is
  # flagged in the compute frame (`.total_row`), never matched on it.
  total_label <- spicy_str("header_margin_total")

  # `measure_key` is the measure the caller ASKED this row for, as a key
  # ("cramer_v", ..., or "none"). It rides through in `measure` so the
  # long output can publish it per row: reading it back off the
  # cross_tab() object would mean recognizing a display label.
  parse_stats <- function(ct_obj, measure_key = NA_character_) {
    # Read numeric attributes set by cross_tab()
    p_val <- attr(ct_obj, "p_value")
    v_val <- attr(ct_obj, "assoc_value")
    chi2_val <- attr(ct_obj, "chi2")
    df_val <- attr(ct_obj, "df")
    ar <- attr(ct_obj, "assoc_result")
    ci_lo <- if (!is.null(ar)) ar[["ci_lower"]] else NA_real_
    ci_hi <- if (!is.null(ar)) ar[["ci_upper"]] else NA_real_

    if (!is.null(p_val) && !is.null(v_val)) {
      # Numeric path: leave the small-p threshold to `format_p_value()`
      # via `p_digits`. Setting `p_op = "<"` here based on a hardcoded
      # 0.001 threshold would force `fmt_p()` to render `"<.0001"` for
      # any `p < 0.001`, even when `p_digits = 4` and the true value
      # (e.g. 0.000108) is *greater* than the displayed-precision
      # threshold (1e-4). The `<` override is reserved for the
      # note-parsing fallback path below where the actual p-value is
      # only available as the literal string "p < threshold".
      return(list(
        p = p_val,
        p_op = "=",
        v = v_val,
        measure = measure_key,
        chi2 = chi2_val %||% NA_real_,
        df = df_val %||% NA_real_,
        ci_lower = ci_lo,
        ci_upper = ci_hi
      ))
    }

    # Fallback: parse note text
    note_txt <- attr(ct_obj, "note")
    txt <- paste(note_txt %||% "", collapse = " ")

    pm <- regmatches(
      txt,
      regexec("p\\s*([<=>])\\s*([0-9.]+(?:e[-+]?\\d+)?)", txt, perl = TRUE)
    )[[1]]
    # The regex never matches here (see the nocov block below), so `pm[2]`
    # is never read.
    p_op <- if (length(pm) >= 2) pm[2] else NA_character_ # nocov
    p_val <- if (length(pm) >= 3) {
      # nocov start: this fallback only fires when cross_tab() skipped its
      # stats block (degenerate table), and that block is the sole writer
      # of "p = ..." note text -- the regex can never match here. Same
      # reasoning as fmt_p()'s `op = "<"` arm below. Defensive.
      suppressWarnings(as.numeric(pm[3]))
      # nocov end
    } else {
      NA_real_
    }

    # Try to match any "Measure = value" pattern. The alternation is built
    # from the labels themselves, never re-typed: a hardcoded copy would
    # silently stop matching the day a measure is renamed or translated.
    measure_alt <- paste(
      vapply(
        .assoc_measure_keys,
        function(k) .escape_regex(.assoc_label(k)),
        character(1)
      ),
      collapse = "|"
    )
    vm <- regmatches(
      txt,
      regexec(
        paste0("(?:", measure_alt, ")\\s*=\\s*([0-9.eE+-]+)"),
        txt,
        perl = TRUE
      )
    )[[1]]
    v_val <- if (length(vm) >= 2) {
      # nocov start: unreachable for the same reason as the p-value arm
      # above -- measure text is only written together with the numeric
      # attrs that make parse_stats() take the numeric path. Defensive.
      suppressWarnings(as.numeric(vm[2]))
      # nocov end
    } else {
      NA_real_
    }

    list(
      p = p_val,
      p_op = p_op,
      v = v_val,
      measure = measure_key,
      chi2 = NA_real_,
      df = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_
    )
  }

  # The mark of a cell whose statistic applies but has no value: the
  # count and the percentage of a group in which the variable has no data
  # (`no_data_groups`), and an SMD that cannot be estimated.
  undefined_cell <- spicy_str("cell_undefined")
  # What a percentage cell with no number shows: blank on the row of
  # missing values of a variable in `blank_pct_vars`, a row outside the
  # base, which is not applicable rather than not computable; the mark
  # elsewhere. A count with no number (a group with no data) keeps the
  # mark on that row too.
  pct_na_cell <- function(var, lv, n) {
    if (var %in% blank_pct_vars && identical(lv, missing_label) && !is.na(n)) {
      ""
    } else {
      undefined_cell
    }
  }

  # `decimal.mark` pinned on every `formatC()` of this file that can
  # write one -- the exception is `fmt_n()` below, whose `digits = 0`
  # produces no decimal mark at all. The substitution below is the ONLY
  # authority on the mark, and `formatC()` would otherwise read
  # `options(OutDec)` and slip a session comma past a table that asked
  # for a point.
  fmt_num <- function(x, digits = 1, na = "") {
    out <- ifelse(
      is.na(x),
      na,
      formatC(x, format = "f", digits = digits, decimal.mark = ".")
    )
    if (decimal_mark != ".") {
      out <- sub("\\.", decimal_mark, out)
    }
    .group_digits(out)
  }

  # Counts DISPLAY as integers -- weighted counts included (rounded
  # ties half to even, matching round()), in cells and margins alike:
  # the SPSS Crosstabs convention. Cells and margins are rounded
  # independently, so a displayed Total may differ slightly from the
  # sum of the displayed cells (SPSS behaves the same way). The
  # machine outputs keep the exact fractional counts; rounding
  # happens here, at display time only.
  fmt_n <- function(x, na = "") .fmt_count(x, na = na)

  # `fmt_p` defers to the shared `format_p_value()` helper so the
  # `table_*()` functions print *p*-values identically: `p_digits`
  # drives both the displayed precision AND the small-*p* threshold
  # (`p_digits = 3` -> `<.001`, `p_digits = 4` -> `<.0001`, etc.),
  # leading zeros are stripped, and the configured `decimal_mark` is
  # honored. The `op` argument carries the comparison operator
  # parsed from `cross_tab()`'s note text in the rare fallback path
  # where the numeric p-value is unavailable: `op = "<"` means the
  # underlying note literally said "p < threshold", so we honor the
  # request and render the small-p form regardless of the numeric
  # placeholder.
  # A missing p never reaches it: `fmt_stat()` in the report-wide frame
  # shows the undefined mark instead.
  fmt_p <- function(p, op = NA_character_) {
    if (!is.na(op) && identical(op, "<")) {
      # nocov start: `op = "<"` only arrives from parse_stats()'s note-text
      # fallback, which fires solely when cross_tab() omits the numeric
      # `p_value` attr (single-level table). In that degenerate case the
      # note is NULL too, so the regex never yields `p_op = "<"`. Defensive.
      return(paste0("<", decimal_mark, strrep("0", p_digits - 1L), "1"))
      # nocov end
    }
    format_p_value(p, decimal_mark, digits = p_digits)
  }

  # `signed_zero = TRUE` for a bound of its interval, which keeps the
  # sign of a zero (`.unsign_zero()`).
  fmt_v <- function(v, signed_zero = FALSE) {
    if (is.na(v)) {
      return("")
    }
    s <- formatC(
      v,
      format = "f",
      digits = effect_size_digits,
      decimal.mark = "."
    )
    if (!signed_zero) {
      s <- .unsign_zero(s)
    }
    # The association measure is bounded, so it follows the same
    # leading-zero policy as a p-value: dropped under a decimal point,
    # kept under a comma mark or under a style that says so
    # (`p_style = "standard"`, or the AMA rule of "jama",
    # `.style_bounded_leading_zero()`).
    s <- .strip_leading_zero(s, ".", .style_bounded_leading_zero(decimal_mark))
    if (decimal_mark != ".") {
      s <- sub("\\.", decimal_mark, s)
    }
    s
  }

  # The SMD takes the same precision as the association measure and
  # NOT its leading-zero policy: that policy exists because a bounded
  # measure can never reach 1, and the SMD of a variable with three or
  # more categories is a Mahalanobis distance with no upper bound
  # (1.11 and 2.45 on the pinned fixtures). Stripping the zero would
  # also make the printed cell disagree with the typed view, which
  # carries `p_style = NULL` for exactly this reason.
  #
  # An en-dash, not an empty cell, when the value is NA: the diagnostic
  # APPLIES to the row and cannot be estimated (decision 23), unlike
  # the level rows below it, which are structurally blank.
  fmt_smd <- function(v) {
    if (is.na(v)) {
      return(undefined_cell)
    }
    s <- .unsign_zero(formatC(
      v,
      format = "f",
      digits = effect_size_digits,
      decimal.mark = "."
    ))
    if (decimal_mark != ".") {
      s <- sub("\\.", decimal_mark, s)
    }
    s
  }

  # Pre-pad numeric (i.e. non-Variable) columns of a display data
  # frame with figure-spaces (U+2007, digit-width) so the decimal
  # mark falls at the same horizontal position across each column.
  # Used by every body-rendering engine (`gt`, `tinytable`,
  # `flextable`, `word`, ASCII print) so the rendered
  # output is homogeneous: centering uniform-width strings stacks the
  # decimal points vertically. Same strategy as `table_regression()`
  # and `table_continuous_lm()`. The first column is the variable /
  # level label and is left untouched. No-op unless
  # `align == "decimal"`.
  #
  # `marks = TRUE` (the rich engines: tinytable, gt, flextable, Word)
  # turns the padding into phantoms of the characters it stands for
  # (`.desc_cell_marks()`, R/cells_rich.R), as a panel of a stacked table
  # pads the same cells; the groups of the Word tab stops are in the
  # attribute `spicy_cell_groups`.
  pad_decimal_cols <- function(df, marks = FALSE) {
    if (!identical(align, "decimal") || ncol(df) < 2L) {
      return(df)
    }
    for (j in seq_along(df)[-1]) {
      df[[j]] <- decimal_align_strings(
        df[[j]],
        decimal_mark = decimal_mark,
        pad_char = "\u2007"
      )
    }
    if (marks) {
      df <- .desc_cell_marks(df, seq_along(df)[-1])
    }
    df
  }

  if (!has_group) {
    rows <- list()
    rr <- 1L
    all_level_order <- character(0)
    glance_counts <- list()

    for (i in seq_along(select_names)) {
      x_raw <- data[[select_names[i]]]
      # Factor built BEFORE tabulation (see .tab_factor): declared
      # level order and haven value labels survive end-to-end; the
      # data never round-trips through as.character().
      x <- .tab_factor(resolve_user_na(x_raw))
      w <- weights_vec

      var_level_order <- levels(x)

      # No observed value at all: the variable has no data, which is not
      # a missing answer (see `no_data_groups`). It keeps the row shape
      # of a variable -- its declared levels, or its one row when it
      # declares none (level NA) -- with NA counts, and its rows are not
      # counted as missing values.
      if (length(x) > 0L && all(is.na(x))) {
        keep_i <- levels_keep[[select_names[i]]]
        lv_use <- if (is.null(keep_i)) {
          var_level_order
        } else {
          .cat_kept_levels(levels_keep, select_names[i], var_level_order)
        }
        if (!is.null(keep_i) && length(lv_use) == 0L) {
          .warn_levels_keep_no_match(select_names[i], var_level_order)
          next
        }
        no_data_vars <- c(no_data_vars, select_names[i])
        if (total_row) {
          .cat_total_row_guard(lv_use, select_names[i], total_label)
        }
        # The Total row closes the declared levels, with no count either;
        # a variable that declares none is its one row.
        has_total <- total_row && length(lv_use) > 0L
        if (length(lv_use) == 0L) {
          lv_use <- NA_character_
        }
        shown <- c(lv_use, if (has_total) total_label)
        for (k in seq_along(shown)) {
          rows[[rr]] <- data.frame(
            variable = select_names[i],
            level = shown[[k]],
            .lvrank = k,
            n = NA_real_,
            pct = NA_real_,
            .total_row = k > length(lv_use),
            stringsAsFactors = FALSE,
            check.names = FALSE
          )
          rr <- rr + 1L
        }
        next
      }

      keep <- if (drop_na) !is.na(x) else rep(TRUE, length(x))
      if (drop_na && sum(!keep) > 0L) {
        # Counted among the rows of the N of the note: a row out of the
        # table for its weight already left it.
        in_size <- .weighted_rows_in(w, length(x))
        n_user <- if (user_na) sum(.user_na_mask(x_raw) & in_size) else 0L
        n_sys <- sum(!keep & in_size) - n_user
        if (n_sys > 0L) {
          na_dropped[[select_names[i]]] <- n_sys
        }
        if (n_user > 0L) {
          user_na_dropped[[select_names[i]]] <- n_user
        }
      }
      x <- x[keep]
      if (!is.null(w)) {
        w <- w[keep]
      }
      if (!length(x)) {
        # Unreachable: `data` has at least one row (`.check_data_frame()`),
        # a variable with no observed value left above, and `keep` drops
        # only missing values, so an observed value stays.
        next # nocov
      }
      x_has_na <- !drop_na && anyNA(x)
      if (x_has_na) {
        x <- .cat_missing_row_guard(
          x,
          missing_label,
          select_names[i],
          factor_levels
        )
        x <- .add_missing_level(x, missing_label)
        missing_vars <- c(missing_vars, select_names[i])
      }

      # Every declared level comes back from `freq()`, and those with no
      # observation stay only when the table shows them.
      ft <- if (is.null(w)) {
        spicy::freq(
          x,
          factor_levels = "all",
          rescale = rescale,
          valid = FALSE,
          output = "data.frame"
        )
      } else {
        .quiet_weights_na(spicy::freq(
          x,
          weights = w,
          factor_levels = "all",
          rescale = rescale,
          valid = FALSE,
          output = "data.frame"
        ))
      }
      keep_i <- levels_keep[[select_names[i]]]
      empty_i <- .cat_empty_levels(x, w, factor_levels, keep_i)
      vals <- as.character(ft$value)
      raw_levels <- vals[!is.na(vals) & !vals %in% empty_i$hidden]
      # The base of the percentages (`percent_base`). Under "total", every
      # row, as `freq()` gives it; under "valid", the observed values of
      # the variable, those of the levels `levels_keep` hides included,
      # and the row of missing values keeps its count with no percentage
      # (`blank_pct_vars`). The Total row below reads 100 under both.
      pct_lv <- 100 * suppressWarnings(as.numeric(ft$prop))
      valid_base <- x_has_na && identical(percent_base, "valid")
      if (valid_base) {
        n_lv <- suppressWarnings(as.numeric(ft$n))
        is_miss <- !is.na(vals) & vals == missing_label
        pct_lv <- ifelse(
          is_miss,
          NA_real_,
          100 * n_lv / sum(n_lv[!is.na(vals) & !is_miss])
        )
      }

      lv_use <- if (is.null(keep_i)) {
        # The row of missing values goes last, and only a variable that
        # has one: elsewhere a level with its label keeps its own place.
        ml <- if (x_has_na) missing_label else character(0)
        known <- intersect(setdiff(var_level_order, ml), raw_levels)
        extra <- setdiff(raw_levels, c(var_level_order, ml))
        missing_end <- intersect(raw_levels, ml)
        c(known, extra, missing_end)
      } else {
        .cat_kept_levels(
          levels_keep,
          select_names[i],
          union(levels(x), raw_levels),
          available = raw_levels
        )
      }
      if (!is.null(keep_i) && length(lv_use) == 0L) {
        .warn_levels_keep_no_match(select_names[i], raw_levels)
        next
      }
      if (total_row) {
        .cat_total_row_guard(lv_use, select_names[i], total_label)
      }
      all_level_order <- c(all_level_order, lv_use)
      # The bases of the percentages above, every level counted.
      miss_lv <- if (x_has_na) missing_label
      n_den <- suppressWarnings(as.numeric(ft$n))
      in_den <- !is.na(vals)
      glance_counts[[select_names[i]]] <- .cat_glance_counts(
        x,
        w,
        miss_lv,
        if (!is.null(w)) {
          c(sum(n_den[in_den]), sum(n_den[in_den & !vals %in% miss_lv]))
        }
      )
      if (valid_base) {
        blank_pct_vars <- c(blank_pct_vars, select_names[i])
      }

      for (lv in lv_use) {
        idx <- match(lv, vals)
        if (is.na(idx)) {
          next # nocov: lv_use is built from raw_levels (a subset of `vals`), so match() is never NA here. Defensive.
        }
        rows[[rr]] <- data.frame(
          variable = select_names[i],
          level = lv,
          # Per-variable display rank: the global level factor used to
          # impose the FIRST variable's ordering on every later one,
          # hoisting "(Missing)" to the head of subsequent blocks and
          # reordering homonymous levels (field report,
          # dev/bug_missing_order_multivar.md).
          .lvrank = match(lv, lv_use),
          n = suppressWarnings(as.numeric(ft$n[idx])),
          pct = pct_lv[idx],
          .total_row = FALSE,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
        rr <- rr + 1L
      }
      # The Total row: every level of the variable, those `levels_keep`
      # hides included, as in the percentages above it.
      if (total_row) {
        n_all <- sum(suppressWarnings(as.numeric(ft$n[!is.na(vals)])))
        rows[[rr]] <- data.frame(
          variable = select_names[i],
          level = total_label,
          .lvrank = length(lv_use) + 1L,
          n = n_all,
          pct = 100 * (n_all > 0),
          .total_row = TRUE,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
        rr <- rr + 1L
      }
    }

    if (length(rows) == 0) {
      long_raw <- data.frame(
        variable = character(0),
        level = character(0),
        n = numeric(0),
        pct = numeric(0),
        .total_row = logical(0),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    } else {
      long_raw <- do.call(rbind, rows)
    }

    if (nrow(long_raw) > 0) {
      long_raw$variable <- factor(long_raw$variable, levels = select_names)
      # Sort on the per-variable rank captured at build time -- each
      # variable keeps its own level order (the one `levels_keep` gives
      # it, when it names its levels), "(Missing)" stays last in every
      # block.
      long_raw <- long_raw[
        order(long_raw$variable, long_raw$.lvrank, method = "radix"),
        ,
        drop = FALSE
      ]
      long_raw$.lvrank <- NULL
      long_raw$variable <- as.character(long_raw$variable)
      long_raw$level <- as.character(long_raw$level)
      rownames(long_raw) <- NULL
    }

    if (output == "long") {
      long_raw <- with_keys(with_label(long_raw))
      # Every data frame carries the note as print() shows it, and the
      # direction and the base of its percentages.
      attr(long_raw, "note") <- .note_plain(.table_note(
        .categorical_note(
          build_what_note(),
          build_missing_note(),
          add = note_add,
          source = note_source
        ),
        note,
        note_add,
        note_source = note_source
      ))
      attr(long_raw, "percent") <- percent
      attr(long_raw, "percent_base") <- percent_base
      return(long_raw)
    }

    wide_raw <- data.frame(
      Variable = label_of_key(long_raw$variable),
      Level = long_raw$level,
      n = long_raw$n,
      check.names = FALSE
    )
    wide_raw[["%"]] <- long_raw$pct

    report_cols <- c(.CAT_KEY_VARIABLE, "n", "%")
    # The header each output route prints, indexed BY the frozen column
    # name: every engine below looks its labels up with
    # `report_labels[names(df)]` instead of re-typing them, so the
    # console, the three rendering engines, the sheet and the clipboard
    # can never disagree about a header.
    report_labels <- setNames(
      c(
        spicy_str("header_variable"),
        spicy_str("header_n_lower"),
        spicy_str("header_percent_symbol")
      ),
      report_cols
    )
    make_report_wide_oneway <- function(mode = c("char", "excel")) {
      mode <- match.arg(mode)

      if (nrow(long_raw) == 0) {
        if (mode == "char") {
          return(as.data.frame(
            setNames(
              replicate(length(report_cols), character(0), simplify = FALSE),
              report_cols
            ),
            check.names = FALSE
          ))
        }
        out <- as.data.frame(
          setNames(
            replicate(length(report_cols), numeric(0), simplify = FALSE),
            report_cols
          ),
          check.names = FALSE
        )
        out$Variable <- character(0)
        return(out[, report_cols, drop = FALSE])
      }

      out <- list()
      z <- 1L
      for (k in seq_along(labels)) {
        lab <- labels[[k]]
        sv <- long_raw[long_raw$variable == select_names[[k]], , drop = FALSE]
        if (nrow(sv) == 0) {
          next
        }
        # A variable with no data and no level to show: its one row
        # carries the undefined cells itself.
        no_level <- all(is.na(sv$level))

        keep_k <- levels_keep[[select_names[[k]]]]
        lv_use <- if (no_level) {
          character(0)
        } else {
          .cat_block_levels(sv, keep_k)
        }

        if (mode == "char") {
          r0 <- as.list(setNames(rep("", length(report_cols)), report_cols))
          if (no_level) {
            r0$n <- undefined_cell
            r0[["%"]] <- undefined_cell
          }
        } else {
          r0 <- as.list(setNames(rep(NA, length(report_cols)), report_cols))
        }
        r0$Variable <- lab
        out[[z]] <- as.data.frame(
          r0,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
        z <- z + 1L

        for (lv in lv_use) {
          sl <- sv[sv$level == lv, , drop = FALSE]
          if (mode == "char") {
            r1 <- as.list(setNames(rep("", length(report_cols)), report_cols))
            # A count with no number is a variable with no data.
            r1$n <- fmt_n(sl$n[1], na = undefined_cell)
            r1[["%"]] <- fmt_num(
              sl$pct[1],
              percent_digits,
              na = pct_na_cell(select_names[[k]], lv, sl$n[1])
            )
          } else {
            r1 <- as.list(setNames(rep(NA, length(report_cols)), report_cols))
            r1$n <- sl$n[1]
            r1[["%"]] <- sl$pct[1]
          }
          r1$Variable <- paste0(indent_text, lv)
          out[[z]] <- as.data.frame(
            r1,
            stringsAsFactors = FALSE,
            check.names = FALSE
          )
          z <- z + 1L
        }
      }

      do.call(rbind, out)
    }

    report_wide_char <- make_report_wide_oneway("char")
    report_wide_excel <- make_report_wide_oneway("excel")

    # Read the ledger once, here: every output route below must carry
    # the same disclosure, not print() alone. `oneway_note` is that
    # disclosure as the note every route prints, print() included,
    # assembled (and opened with "Note.") by `.categorical_note()`.
    what_note <- build_what_note()
    missing_note <- build_missing_note()
    # The same note in its parts, sentence by sentence, for `table_stack()`.
    note_parts <- .desc_note_parts(
      what = build_what_note(collapse = FALSE),
      missing = build_missing_note(collapse = FALSE),
      add = note_add,
      source = note_source
    )
    oneway_note <- .table_note(
      .categorical_note(
        what_note,
        missing_note,
        add = note_add,
        source = note_source
      ),
      note,
      note_add,
      note_source = note_source
    )

    # Typed view of the SAME rows the display frames hold, built from
    # the compute frame, never parsed back from a label string. Every
    # output route below reads the block geometry (which rows open a
    # variable block, which rows are levels) from its `.row_role`
    # column, so a label that happens to start with `indent_text`
    # cannot be mistaken for a level row.
    structured <- .build_categorical_structured(
      long_raw = long_raw,
      select_names = select_names,
      labels = labels,
      levels_keep = levels_keep,
      missing_label = missing_label,
      missing_vars = missing_vars,
      blank_pct_vars = blank_pct_vars,
      indent_text = indent_text,
      percent_digits = percent_digits,
      p_digits = p_digits,
      effect_size_digits = effect_size_digits,
      decimal_mark = decimal_mark
    )

    if (output %in% c("default", "data.frame")) {
      out <- wide_raw
      attr(out, "display_df") <- report_wide_char
      attr(out, "group_var") <- NULL
      # The title the console prints, from the helper every engine uses.
      attr(out, "title") <- .categorical_title(NULL)
      # The whole note, as print() shows it, and the part that says what
      # the numbers are.
      attr(out, "note") <- .note_plain(oneway_note)
      attr(out, "what_note") <- what_note
      attr(out, "indent_text") <- indent_text
      attr(out, "align") <- align
      attr(out, "decimal_mark") <- decimal_mark
      attr(out, "percent") <- percent
      attr(out, "percent_base") <- percent_base
      # The long frame of `output = "long"`, for tidy() and glance().
      attr(out, "long_data") <- with_keys(with_label(long_raw))
      # The counts of each variable, for glance().
      attr(out, "glance_counts") <- do.call(rbind, glance_counts)
      attr(out, "structured") <- structured
      out <- .desc_note_record(out, note_parts, note, note_add)
      # See `.style_stamp()`: the style levers with no argument have to
      # outlive this call, because `inline()` re-formats the typed body
      # to cite a cell.
      out <- .style_stamp(out)
      class(out) <- c("spicy_categorical_table", "spicy_table", "data.frame")
      # `output = "data.frame"` is the displayed table with its numbers,
      # read off the object the call would print, so it is
      # `as.data.frame()` of that object by construction.
      if (output == "data.frame") {
        return(.categorical_blank_na(as.data.frame(out), blank_na_wide))
      }
      # Return VISIBLY and let standard auto-print dispatch to
      # print.spicy_categorical_table(): a bare table_categorical(...)
      # call still displays the table, while `t <- table_categorical(...)`
      # is silent (the freq() / cross_tab() model).
      return(out)
    }

    if (output == "tinytable") {
      .spicy_require("tinytable", "`output = \"tinytable\"`")
      old_tt_opt <- getOption("tinytable_print_output")
      options(tinytable_print_output = "html")
      on.exit(options(tinytable_print_output = old_tt_opt), add = TRUE)

      dat_tt <- report_wide_char
      # Pre-pad numeric cells so centering stacks the decimal points
      # vertically (same strategy as table_regression() /
      # table_continuous_lm()). The native tinytable
      # `style_tt(align = "d")` centers each cell on its own value
      # rather than on the decimal mark, which is inconsistent with
      # the rendering used by the other engines.
      dat_tt <- pad_decimal_cols(dat_tt, marks = TRUE)
      attr(dat_tt, "spicy_cell_groups") <- NULL
      mod_rows <- .categorical_level_rows_typed(structured)
      # Rule above the first row of each variable block (the console
      # draws the same dashed separator between blocks).
      var_sep_rows <- .categorical_sep_rows_typed(structured)
      if (length(mod_rows)) {
        dat_tt[[1]][mod_rows] <- substring(
          dat_tt[[1]][mod_rows],
          nchar(indent_text) + 1L
        )
      }
      # "Variable" is what the console and the `by =` branch put over
      # the row labels; a blank corner made the engine disagree with
      # itself depending on whether `by` was supplied.
      names(dat_tt) <- unname(report_labels[names(dat_tt)])

      tt <- tinytable::tt(
        dat_tt,
        caption = .categorical_title(NULL),
        notes = oneway_note
      )
      tt <- .spicy_tt_bare(tt, decimal_mark = decimal_mark)
      # User data reaches the cells (level labels, variable labels):
      # escape it, like every other engine of the family does.
      tt <- .spicy_tt_escape(tt)
      # The phantoms of the padding, in the markup of the output.
      tt <- .spicy_tt_add_cell_marks(tt)
      tt <- tinytable::style_tt(tt, j = 1, align = "l")
      tt_align <- switch(
        align,
        decimal = "c",
        center = "c",
        right = "r",
        "r" # nocov: `align` is matched against its three values on entry
      )
      tt <- tinytable::style_tt(
        tt,
        j = 2:ncol(dat_tt),
        align = tt_align
      )
      tt <- tinytable::style_tt(tt, i = 0, j = 2:ncol(dat_tt), align = "c")
      if (length(mod_rows)) {
        tt <- .spicy_tt_level_indent(tt, mod_rows)
      }
      tt <- tinytable::style_tt(
        tt,
        i = 0,
        j = seq_len(ncol(dat_tt)),
        line = "t",
        line_width = 0.06
      )
      tt <- tinytable::style_tt(
        tt,
        i = 0,
        j = seq_len(ncol(dat_tt)),
        line = "b",
        line_width = 0.06
      )
      tt <- tinytable::style_tt(
        tt,
        i = nrow(dat_tt),
        j = seq_len(ncol(dat_tt)),
        line = "b",
        line_width = 0.06
      )
      # Light separators between variable blocks (same rule
      # table_continuous() draws).
      for (sr in var_sep_rows) {
        tt <- tinytable::style_tt(
          tt,
          i = sr - 1L,
          j = seq_len(ncol(dat_tt)),
          line = "b",
          line_width = 0.03
        )
      }
      # A thin rule above each Total row (`total_row = TRUE`), as the
      # console draws one.
      for (tr in .categorical_total_rows_typed(structured)) {
        tt <- tinytable::style_tt(
          tt,
          i = tr - 1L,
          j = seq_len(ncol(dat_tt)),
          line = "b",
          line_width = 0.03
        )
      }
      return(.spicy_tt_file(tt, file))
    }

    if (output == "gt") {
      .spicy_require("gt", "`output = \"gt\"`")
      dat_gt <- report_wide_char
      # Pre-pad numeric cells so centering stacks the decimal points
      # vertically (same strategy as table_regression() /
      # table_continuous_lm()). gt's native `cols_align_decimal()`
      # renders visually right-aligned, which is inconsistent with
      # the rendering used by the other engines.
      dat_gt <- pad_decimal_cols(dat_gt, marks = TRUE)
      attr(dat_gt, "spicy_cell_groups") <- NULL
      mod_rows <- .categorical_level_rows_typed(structured)
      # Same light rule the console and the other engines draw between
      # variable blocks, from the same typed geometry.
      var_sep_rows <- .categorical_sep_rows_typed(structured)
      if (length(mod_rows)) {
        dat_gt[[1]][mod_rows] <- .spicy_gt_level_label(substring(
          dat_gt[[1]][mod_rows],
          nchar(indent_text) + 1L
        ))
      }
      names(dat_gt) <- c(.CAT_KEY_VARIABLE, "n", "pct")
      tbl <- .spicy_gt(dat_gt)
      # The phantoms of the padding, written for each output gt renders.
      tbl <- .spicy_gt_cell_marks(tbl, decimal_mark)
      # "Variable", not a blanked corner: the console, tinytable and
      # flextable all label the first column, and gt was the last
      # dissenter (lot B incident).
      # `names(dat_gt)` above are gt's machine ids and stay literal; only
      # the labels come from the registry.
      tbl <- gt::cols_label(
        tbl,
        Variable = report_labels[[.CAT_KEY_VARIABLE]],
        n = report_labels[["n"]],
        pct = report_labels[["%"]]
      )
      tbl <- gt::cols_align(tbl, align = "left", columns = .CAT_KEY_VARIABLE)
      if (identical(align, "decimal")) {
        tbl <- gt::cols_align(tbl, align = "center", columns = c("n", "pct"))
      } else if (identical(align, "center")) {
        tbl <- gt::cols_align(tbl, align = "center", columns = c("n", "pct"))
      } else {
        tbl <- gt::cols_align(tbl, align = "right", columns = c("n", "pct"))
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
        locations = gt::cells_column_labels()
      )
      tbl <- gt::tab_style(
        tbl,
        style = rule,
        locations = gt::cells_column_labels()
      )
      tbl <- gt::tab_style(
        tbl,
        style = rule,
        locations = gt::cells_body(rows = nrow(dat_gt))
      )
      # Light separators between variable blocks (console / tinytable /
      # flextable parity; same style as table_continuous()'s gt branch).
      light_rule <- gt::cell_borders(
        sides = "bottom",
        color = "#cccccc",
        weight = gt::px(0.5)
      )
      for (sr in var_sep_rows) {
        tbl <- gt::tab_style(
          tbl,
          style = light_rule,
          locations = gt::cells_body(rows = sr - 1L)
        )
      }
      # A thin rule above each Total row (`total_row = TRUE`), as the
      # console draws one.
      total_rule <- gt::cell_borders(
        sides = "bottom",
        color = "currentColor",
        weight = gt::px(0.5)
      )
      for (tr in .categorical_total_rows_typed(structured)) {
        tbl <- gt::tab_style(
          tbl,
          style = total_rule,
          locations = gt::cells_body(rows = tr - 1L)
        )
      }
      # The same title the five other engines print.
      tbl <- .spicy_gt_apa_title(tbl, .categorical_title(NULL))
      return(.spicy_gt_attach_note(
        tbl,
        oneway_note,
        decimal_mark = decimal_mark
      ))
    }

    build_flextable_oneway <- function(df) {
      .spicy_require(
        "flextable",
        sprintf("`output = \"%s\"`", output),
        call = rlang::caller_env()
      )
      df <- pad_decimal_cols(df, marks = TRUE)
      groups <- attr(df, "spicy_cell_groups")
      # Level rows carry the console's indent inside the label cell
      # and the engine indents them again below (`padding.left`). One
      # indentation is the design; two is an artifact of reading a
      # display string as data -- and Word keeps the literal spaces.
      # Keep the engine's indent, which survives every backend, and
      # hand the cell the bare level name (same rule as the gt and
      # tinytable branches).
      id_mod <- .categorical_level_rows_typed(structured)
      # Same light rule the console and tinytable draw between variable
      # blocks, from the same typed geometry.
      var_sep_rows <- .categorical_sep_rows_typed(structured)
      if (length(id_mod)) {
        df[[1L]][id_mod] <- substring(
          df[[1L]][id_mod],
          nchar(indent_text) + 1L
        )
      }
      df <- .apply_minus_sign(df, decimal_mark = decimal_mark)
      # The phantoms as figure spaces in the table, the cells with their
      # marks kept for the Word tab stops (`.spicy_ft_cell_marks()`).
      marked <- df
      attr(marked, "spicy_cell_groups") <- groups
      df[] <- lapply(df, .cell_marks_flat)
      attr(df, "spicy_cell_groups") <- NULL
      ft <- flextable::flextable(df)
      ft <- .spicy_ft_cell_marks(ft, marked, decimal_mark)
      map <- data.frame(
        col_keys = names(df),
        label = unname(report_labels[names(df)]),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      ft <- flextable::set_header_df(ft, mapping = map, key = "col_keys")
      bd <- spicy_fp_border(color = "black", width = 1)
      ft <- flextable::align(ft, j = 1, part = "all", align = "left")
      # Numeric column alignment honors `align`. For "decimal" the
      # cells were pre-padded above; right-aligning the padded strings
      # preserves the dot-aligned column. Use a monospace font in the
      # body so character widths match. For "center" / "right",
      # apply the literal alignment.
      num_j <- 2:ncol(df)
      if (identical(align, "decimal") && length(num_j) > 0L) {
        # Single-font policy (matches table_regression()):
        # cells were pre-padded above for uniform width; centering
        # in the default body font produces approximate decimal
        # alignment without forcing a monospace override.
        ft <- flextable::align(
          ft,
          j = num_j,
          part = "header",
          align = "center"
        )
        ft <- flextable::align(
          ft,
          j = num_j,
          part = "body",
          align = "center"
        )
      } else if (identical(align, "center") && length(num_j) > 0L) {
        ft <- flextable::align(ft, j = num_j, part = "all", align = "center")
      } else {
        ft <- flextable::align(ft, j = num_j, part = "all", align = "right")
      }
      ft <- flextable::hline_top(ft, part = "header", border = bd)
      ft <- flextable::hline_bottom(ft, part = "header", border = bd)
      ft <- flextable::hline_bottom(ft, part = "body", border = bd)
      # Light separators between variable blocks (console / tinytable /
      # table_continuous() flextable parity).
      bd_light <- spicy_fp_border(color = "#cccccc", width = 0.5)
      for (sr in var_sep_rows) {
        ft <- flextable::hline(
          ft,
          i = sr - 1L,
          part = "body",
          border = bd_light
        )
      }
      # A thin rule above each Total row (`total_row = TRUE`), as the
      # console draws one.
      bd_total <- spicy_fp_border(color = "black", width = 0.5)
      for (tr in .categorical_total_rows_typed(structured)) {
        ft <- flextable::hline(
          ft,
          i = tr - 1L,
          part = "body",
          border = bd_total
        )
      }
      if (length(id_mod)) {
        ft <- flextable::padding(
          ft,
          i = id_mod,
          j = 1,
          part = "body",
          padding.left = .SPICY_FT_LEVEL_PAD
        )
      }
      ft <- flextable::autofit(ft)
      ft <- .spicy_ft_attach_note(ft, oneway_note)
      class(ft) <- c("spicy_flextable", class(ft))
      ft
    }

    if (output == "flextable") {
      # Same title the console prints, from the same helper: a table
      # that names itself on screen names itself in HTML too.
      return(.spicy_ft_html_caption(
        .spicy_ft_html_frame(build_flextable_oneway(report_wide_char)),
        .categorical_title(NULL)
      ))
    }

    if (output == "word") {
      .check_output_path(word_path, output)
      validate_logical_scalar(word_append, "word_append")
      # The cells on the decimal tab stops of Word (`.spicy_ft_word_tabs()`).
      ft <- .spicy_ft_word_tabs(build_flextable_oneway(report_wide_char))
      # Same title the console prints, from the same helper: a table
      # that names itself on screen names itself in the document too.
      ft <- .spicy_ft_word_caption(ft, .categorical_title(NULL))
      return(.spicy_save_docx(ft, word_path, word_template, word_append))
    }

    # Clipboard text is NOT decimal-padded: the padding character of
    # the fixed-width renderers (U+2007) is not whitespace to a
    # parser, so a padded number pastes as text while its unpadded
    # sibling pastes as a number. Alignment is the console's job; the
    # payload's job is to arrive intact.
    clip_body <- report_wide_char
    clip_body$Variable <- make_stronger_indent(
      clip_body$Variable,
      indent_text,
      indent_text_excel_clipboard,
      .categorical_level_rows_typed(structured)
    )
    # The payload's header row is a HEADER, like every other route's:
    # it reads the labels, not the frame's frozen names.
    clip_mat <- rbind(
      matrix(unname(report_labels[names(clip_body)]), nrow = 1),
      as.matrix(clip_body)
    )

    if (output == "excel") {
      .check_output_path(excel_path, output)
      validate_logical_scalar(excel_append, "excel_append")
      .spicy_require("openxlsx2", "`output = \"excel\"`")

      body_xl <- report_wide_excel
      body_xl$Variable <- make_stronger_indent(
        body_xl$Variable,
        indent_text,
        indent_text_excel_clipboard,
        .categorical_level_rows_typed(structured)
      )

      xl <- .spicy_excel_workbook(excel_path, excel_sheet, excel_append)
      wb <- xl$wb
      excel_sheet <- xl$sheet
      # Same title the console prints, from the same helper, on the
      # first row; the table starts two rows below (the layout
      # `table_regression()`'s Excel export already uses).
      xl_title <- .categorical_title(NULL)
      wb <- .spicy_xl_add_data(wb, x = xl_title, start_row = 1)
      header_row <- 3L
      # The empty cells of a variable-header row are not written at all
      # (see .spicy_xl_add_data()): written as "#N/A", they would sit in
      # the middle of the counts and any SUM over the column would
      # inherit the error.
      # `col_names = TRUE` writes `names(x)` as the sheet's header row,
      # so the frame handed to the writer carries the LABELS -- the
      # `by` branch already writes its two header rows from the display
      # vectors, and this route used to write the keys instead.
      xl_header <- unname(report_labels[names(body_xl)])
      wb <- .spicy_xl_add_data(
        wb,
        x = setNames(body_xl, xl_header),
        start_row = header_row,
        col_names = TRUE,
        row_names = FALSE
      )
      wb <- .cat_xl_mark_undefined(wb, report_wide_char, 2:3, header_row + 1L)

      nc <- ncol(body_xl)
      first_body_row <- header_row + 1L
      last_row <- header_row + nrow(body_xl)
      pct_fmt <- paste0("0.", paste(rep("0", percent_digits), collapse = ""))

      # Header borders (top + bottom on the column-labels row).
      # IMPORTANT: openxlsx2::wb_add_border() defaults every side to
      # "thin", so left/right must be explicitly NULL to avoid painting
      # vertical rules on every header cell.
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = header_row, cols = 1:nc),
        top_border = "thin",
        bottom_border = "thin",
        left_border = NULL,
        right_border = NULL
      )
      if (nrow(body_xl) > 0) {
        # Body alignment. The Variable column is always left-aligned;
        # numeric columns honor `align`. For "decimal", Excel
        # already aligns decimal points implicitly via right-alignment
        # combined with a uniform numfmt (every cell of the column
        # shares the same number of decimal places), so the visual
        # result matches the dot-aligned column in print / gt /
        # tinytable.
        num_horiz <- if (identical(align, "center")) "center" else "right"
        wb <- openxlsx2::wb_add_cell_style(
          wb,
          dims = openxlsx2::wb_dims(rows = first_body_row:last_row, cols = 1),
          horizontal = "left"
        )
        wb <- openxlsx2::wb_add_cell_style(
          wb,
          dims = openxlsx2::wb_dims(
            rows = first_body_row:last_row,
            cols = 2:nc
          ),
          horizontal = num_horiz
        )
        # Number formats: integers (col 2), percentages (col 3)
        wb <- openxlsx2::wb_add_numfmt(
          wb,
          dims = openxlsx2::wb_dims(rows = first_body_row:last_row, cols = 2),
          numfmt = .excel_numfmt(0L, NULL, group = .excel_count_group())
        )
        wb <- openxlsx2::wb_add_numfmt(
          wb,
          dims = openxlsx2::wb_dims(rows = first_body_row:last_row, cols = 3),
          numfmt = pct_fmt
        )
        # Bottom border on last row
        wb <- openxlsx2::wb_add_border(
          wb,
          dims = openxlsx2::wb_dims(rows = last_row, cols = 1:nc),
          bottom_border = "thin",
          top_border = NULL,
          left_border = NULL,
          right_border = NULL
        )
        wb <- .cat_xl_rules_above(
          wb,
          c(
            .categorical_sep_rows_typed(structured),
            .categorical_total_rows_typed(structured)
          ),
          first_body_row,
          nc
        )
      }

      wb <- .xl_body(
        wb,
        report_wide_char,
        names(report_wide_char),
        structured,
        first_body_row,
        1L,
        decimal_mark,
        old_df = body_xl
      )
      # Disclosure note (what left the table) two rows below the body,
      # one worksheet row per line -- the placement the regression
      # export uses. Same text the console prints.
      wb <- .spicy_xl_add_note(
        wb,
        note = oneway_note,
        start_row = last_row + 2L
      )
      # Widths from the DISPLAY strings (the char body), not from the
      # raw numerics the sheet stores: "5.16949152542373" is a stored
      # value, "5.2" is what the cell shows.
      width_df <- report_wide_char
      width_df$Variable <- body_xl$Variable
      wb <- .spicy_xl_set_widths(
        wb,
        sheet = excel_sheet,
        cells = .spicy_xl_cells(width_df, headers = list(xl_header))
      )
      wb <- .xl_ignore_text_numbers(wb, excel_sheet)

      if (.spicy_writes()) {
        openxlsx2::wb_save(wb, excel_path, overwrite = TRUE)
      }
      return(invisible(excel_path))
    }

    if (output == "clipboard") {
      .spicy_clip_preflight()
      # Same title and same disclosure note the console prints, from
      # the same helpers: a table that names itself on screen names
      # itself once pasted too.
      txt <- .clipboard_payload_desc(
        clip_mat,
        clipboard_delim,
        title = .categorical_title(NULL),
        note = oneway_note
      )
      if (.spicy_writes()) {
        clipr::write_clip(txt)
      }
      spicy_inform("Categorical table copied to clipboard.")
      return(invisible(txt))
    }
  }

  # A labelled `by` names its groups by their value labels, as the rows
  # of a labelled variable name its levels (`.group_display()`).
  g0 <- .group_display(resolve_user_na(data[[by_name]]))
  .check_grouping_named(g0, sprintf("`by` (`%s`)", by_name))
  # A `by` no observation holds leaves no group once its missing values
  # are removed, whatever levels a factor declares: refused, as across
  # the family.
  if (drop_na) {
    .check_grouping_observed(g0, sprintf("`by` (`%s`)", by_name))
  }
  # Resolve `assoc_measure` to a named character vector, one entry per
  # row variable (validates input shape, fills "auto" via the per-row
  # rule, errors on phi-on-non-2x2). The downstream loop reads from
  # this vector instead of the raw user input so each row gets its own
  # measure.
  assoc_measures_per_row <- .resolve_assoc_measures(
    assoc_measure,
    select_names = select_names,
    data = data,
    by_name = by_name,
    user_na = user_na
  )
  show_assoc <- any(assoc_measures_per_row != "none")
  if (!show_assoc) {
    assoc_ci <- FALSE
  }
  # The family's order of the groups (`.group_levels()`): a factor keeps
  # its levels, any other `by` is sorted in the C locale.
  group_levels <- .group_levels(g0)
  # The REAL groups of the table, captured here and used by the SMD --
  # BEFORE the "(Missing)" level is appended below and BEFORE the margin
  # key joins the vector. Both would otherwise inflate the count and
  # refuse a legitimate two-group table (`include_total = TRUE` is the
  # default, so the naive count is off by one on EVERY grouped table),
  # and a `setdiff()` by name would be defeated by a user level
  # homonymous with the margin's key once it is relabeled (see
  # `.cat_margin_key()`).
  real_group_levels <- group_levels
  if (do_smd && length(real_group_levels) != 2L) {
    spicy_abort(
      c(
        sprintf(
          "`smd = TRUE` requires exactly two groups in `by` (found %d).",
          length(real_group_levels)
        ),
        "i" = "The standardized mean difference is a two-group balance diagnostic (Austin 2009); there is no published reading of an average over pairs.",
        # See the continuous twin: the count is of DECLARED levels, so
        # the hint has to name `droplevels()` as well as filtering.
        "i" = "Compare two groups at a time: filter `by` to a pair of levels, and `droplevels()` if a declared level is now empty."
      ),
      class = "spicy_not_implemented"
    )
  }
  # Pin the group-level ORDER on a factor built once, here, so the
  # internal cross_tab() calls can never re-sort it (the pre-0.13.0
  # as.character() round-trip alphabetized ordered `by` factors and
  # corrupted the ordinal association measures). Naming keeps the
  # family convention for `by`: factor levels and character values
  # verbatim, the value labels of a labelled vector ("[code] label").
  g_fac <- if (is.factor(g0)) {
    g0
  } else {
    factor(as.character(g0), levels = group_levels)
  }
  # The column of missing values of `by`. Every level of `by` is displayed,
  # a declared one nobody holds included (a zero column), so one with the
  # label of that column is refused.
  if (!drop_na && any(is.na(g0))) {
    if (missing_label %in% group_levels) {
      .abort_label_collision(
        missing_label,
        by_name,
        "level",
        "the column spicy adds for missing values",
        "column",
        "row_missing_level",
        "(Not stated)"
      )
    }
    group_levels <- c(group_levels, missing_label)
    missing_group <- TRUE
  }
  # A group is always left to tabulate here: data with no rows is refused
  # by `.check_data_frame()`, and a `by` every observation misses is
  # refused above under `drop_na = TRUE` and is the "(Missing)" group
  # under `drop_na = FALSE`. Without a group the columns, keyed
  # `paste0(<level>, " n")`, would be the phantom pair " n" / " %" (R
  # recycles the zero-length side to ""), which every rendering engine
  # refused with an error naming something else.
  #
  # Internal KEY for the margin column, never a label: it is a value of
  # `long$group`, the prefix of a public column name ("Total n") and the
  # `total_group` attribute, and every site that recognizes the margin --
  # the wide and report fills, the typed view's `total` flag, tidy() and
  # glance() -- compares it against another key, never against a rendered
  # header. A level of `by` displayed with the margin's label is refused
  # (`.cat_margin_key()`); the key is "Total" unless a level holds it, as
  # under a margin relabeled through `options(spicy.labels)`. (Before
  # 0.13.0 the margin silently vanished and the user's "Total" group posed
  # as it.)
  margin_key <- .cat_margin_key(
    group_levels,
    by_name,
    check = include_total,
    missing_label = if (!drop_na && any(is.na(g0))) missing_label
  )
  # The group columns the sample-size sentence names, the margin aside.
  size_groups <- group_levels
  if (include_total) {
    group_levels <- c(group_levels, margin_key)
  }
  # The margin key names a COLUMN only when the margin is displayed;
  # otherwise it is a disambiguation artifact with no header to label.
  margin_col_key <- if (include_total) margin_key else NULL
  # The internal cross_tab() calls rename their own margin when `g` has a
  # level "Total" (the margin then relabeled here), with a warning that
  # names a column this table never shows: muffled as noise.
  quiet_margin <- function(expr) {
    .quiet_weights_na(withCallingHandlers(
      expr,
      spicy_renamed_column = function(w) invokeRestart("muffleWarning")
    ))
  }

  # ---------------- LONG RAW ----------------
  rows <- list()
  rr <- 1L
  measure_col <- NULL
  all_level_order <- character(0)
  glance_counts <- list()
  # The test key of each variable shown (NA where none ran), and whether
  # Yates' correction reached it; read by the note after the loop.
  test_types <- character(0)
  yates_used <- logical(0)
  # The variables with no value at all (no data in any group), whose
  # association measure the note does not name (`.assoc_note_apa()`), and
  # those with values but nothing to compare (see the loop).
  no_value_vars <- character(0)
  untested_vars <- character(0)

  # One row of the compute frame: one variable, level and group. `st`
  # holds the statistics of the variable (`parse_stats()`), which every
  # row of its block carries, the Total row of `total_row = TRUE`
  # (`total`) included.
  cat_row <- function(
    var,
    lv,
    rank,
    gr,
    n,
    pct,
    test_type,
    st,
    smd_val,
    smd_kind,
    total = FALSE
  ) {
    row_df <- data.frame(
      variable = var,
      level = lv,
      # Per-variable display rank (see the no-by branch): keeps each
      # block's own level order under the global sort.
      .lvrank = rank,
      group = gr,
      n = n,
      pct = pct,
      .total_row = total,
      test_type = test_type,
      chi2 = st$chi2 %||% NA_real_,
      df = st$df %||% NA_real_,
      p = st$p,
      p_op = st$p_op,
      ci_lower = st$ci_lower,
      ci_upper = st$ci_upper,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    if (show_assoc) {
      # Defer the rename `.assoc` -> measure_col to post-loop, where we
      # know whether all rows used the same measure (uniform column
      # header) or a mix (collapsed to the generic name).
      row_df$.assoc <- st$v
      # The measure this row actually carries. A row whose variable
      # asked for none has a value but no type.
      row_df$.assoc_type <- if (identical(st$measure, "none")) {
        NA_character_
      } else {
        st$measure
      }
    }
    if (do_smd) {
      row_df$.smd <- smd_val
      # Which kernel produced it -- and therefore whether it is signed.
      # `"binary"` is signed (group 1 minus group 2 on the second
      # level); `"multinomial"` is a distance and never is.
      row_df$.smd_type <- smd_kind
    }
    row_df
  }

  for (i in seq_along(select_names)) {
    x_raw <- data[[select_names[i]]]
    # Factor built BEFORE tabulation (see .tab_factor): declared level
    # order and haven value labels survive end-to-end, so cross_tab()
    # computes the ordinal association measures on the table in the
    # declared ordinal order. The data never round-trips through
    # as.character().
    x <- .tab_factor(resolve_user_na(x_raw))
    g <- g_fac
    w <- weights_vec

    # Original level order, BEFORE the "(Missing)" level is appended.
    var_level_order <- levels(x)

    # The groups in which this variable has no data (`no_data_groups`).
    # Their rows leave the variable here, before anything is counted, so
    # the missing-value counts, the margin, the `(Missing)` row, the test
    # and the association measure read the groups that have data; the
    # cells of those groups are NA below.
    nd_i <- .no_data_groups(x, g, real_group_levels)
    nd_rows <- !is.na(g) & as.character(g) %in% nd_i
    # The missing values removed are counted among the rows of the N of
    # the note (`size_group_counts()`): a row missing `by`, or out of the
    # table for its weight, already left it and is not counted again.
    in_size <- .weighted_rows_in(w, length(x)) & !is.na(g)
    n_user <- if (user_na) {
      sum(.user_na_mask(x_raw) & !nd_rows & in_size)
    } else {
      0L
    }
    if (any(nd_rows)) {
      x <- x[!nd_rows]
      g <- g[!nd_rows]
      in_size <- in_size[!nd_rows]
      if (!is.null(w)) {
        w <- w[!nd_rows]
      }
    }
    # With fewer than two groups that have data, nothing is compared.
    data_groups <- intersect(
      real_group_levels,
      as.character(g[!is.na(x) & !is.na(g)])
    )
    few_groups <- length(nd_i) > 0L && length(data_groups) < 2L

    keep <- rep(TRUE, length(x))
    if (drop_na) {
      keep <- !is.na(x) & !is.na(g)
      nd_x <- sum(is.na(x) & in_size) - n_user
      if (nd_x > 0L) {
        na_dropped[[select_names[i]]] <- nd_x
      }
      if (n_user > 0L) {
        user_na_dropped[[select_names[i]]] <- n_user
      }
      by_na_dropped <- max(by_na_dropped, sum(is.na(g)))
    }

    x <- x[keep]
    g <- g[keep]
    if (!is.null(w)) {
      w <- w[keep]
    }
    this_measure <- assoc_measures_per_row[[select_names[i]]]
    # Only rows of the missing values of `by` left, none observed: no
    # group has data, and those rows leave too.
    if (length(nd_i) && all(is.na(x))) {
      x <- x[0L]
      g <- g[0L]
      w <- w[0L]
    }
    if (!length(x)) {
      if (!length(nd_i)) {
        # Unreachable: `x` is empty only when every group that holds rows
        # has no observed value, and those groups are `nd_i`. With no
        # group holding rows, `by` has no observed level, which is refused
        # under `drop_na = TRUE`; under `drop_na = FALSE` no row leaves.
        next # nocov
      }
      # No data in any group that holds rows: the variable keeps its row
      # shape -- its declared levels, or its one row (level NA) when it
      # declares none -- with no count in those groups, in the column of
      # the missing values of `by` and in the margin, an empty group
      # keeping its zero, and nothing tested.
      keep_i <- levels_keep[[select_names[i]]]
      lv_use <- if (is.null(keep_i)) {
        var_level_order
      } else {
        .cat_kept_levels(levels_keep, select_names[i], var_level_order)
      }
      if (!is.null(keep_i) && length(lv_use) == 0L) {
        .warn_levels_keep_no_match(select_names[i], var_level_order)
        # Dropped from the table: the note names no measure of it.
        no_value_vars <- c(no_value_vars, select_names[i])
        next
      }
      if (total_row) {
        .cat_total_row_guard(lv_use, select_names[i], total_label)
      }
      # The Total row closes the declared levels, with the cells of a
      # level; a variable that declares none is its one row.
      has_total <- total_row && length(lv_use) > 0L
      if (length(lv_use) == 0L) {
        lv_use <- NA_character_
      }
      no_data_groups[[select_names[i]]] <- nd_i
      no_value_vars <- c(no_value_vars, select_names[i])
      test_types[[select_names[i]]] <- NA_character_
      yates_used[[select_names[i]]] <- FALSE
      st_none <- list(
        p = NA_real_,
        p_op = NA_character_,
        v = NA_real_,
        measure = this_measure,
        chi2 = NA_real_,
        df = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_
      )
      shown <- c(lv_use, if (has_total) total_label)
      for (k in seq_along(shown)) {
        for (gr in group_levels) {
          void <- gr %in%
            nd_i ||
            identical(gr, margin_key) ||
            (missing_group && identical(gr, missing_label))
          rows[[rr]] <- cat_row(
            select_names[i],
            shown[[k]],
            k,
            gr,
            n = if (void) NA_real_ else 0,
            pct = if (void) NA_real_ else 0,
            test_type = NA_character_,
            st = st_none,
            smd_val = NA_real_,
            smd_kind = if (length(var_level_order)) {
              .smd_categorical_type(length(var_level_order))
            } else {
              NA_character_
            },
            total = k > length(lv_use)
          )
          rr <- rr + 1L
        }
      }
      next
    }
    if (!drop_na) {
      x_has_na <- anyNA(x)
      g_has_na <- anyNA(g)
      if (x_has_na) {
        x <- .cat_missing_row_guard(
          x,
          missing_label,
          select_names[i],
          factor_levels
        )
        x <- .add_missing_level(x, missing_label)
        missing_vars <- c(missing_vars, select_names[i])
      }
      if (g_has_na) {
        g <- .add_missing_level(g, missing_label)
      }
    } else {
      x_has_na <- FALSE
      g_has_na <- FALSE
    }

    # Association statistics are computed on the OBSERVED cells only:
    # the "(Missing)" display level never enters the test (the
    # gtsummary / SPSS convention -- show the missing, test the
    # observed). When a "(Missing)" level is present, the displayed
    # counts / percents keep it while the statistics come from a
    # separate complete-case pass.
    has_missing_level <- !drop_na && (x_has_na || g_has_na)
    # Full precision end-to-end: `digits = 15` makes cross_tab()'s
    # cell rounding a no-op (round(x, 15) is the identity within
    # double precision), so the machine outputs carry the exact
    # values and rounding happens once, at display time. Statistics
    # come only from the call that actually feeds them
    # (`include_stats` is FALSE on the others), so disclosures such
    # as the ignored-Yates warning fire once, with the dimensions of
    # the table actually tested. The counts come first: their call
    # validates the weights before the test reads them.
    ct_n <- quiet_margin(spicy::cross_tab(
      x,
      g,
      weights = w,
      rescale = rescale,
      digits = 15L,
      include_stats = FALSE
    ))
    # The test of this variable (`test`), read on the table it runs on:
    # the complete cases of the observed levels, as the statistics below.
    # Decided before the chi-squared is computed, so that `correct` and
    # `simulate_p` reach only a variable the chi-squared tests -- a Yates
    # warning about a table the exact test reads, or Monte Carlo draws for
    # a chi-squared nobody sees, would be noise.
    # Each side drops its OWN row or column of missing values, and only
    # when it has one: a level with that label on the other side is a
    # level and is tested.
    cc <- rep(TRUE, length(x))
    if (x_has_na) {
      cc <- cc & x != missing_label
    }
    if (g_has_na) {
      cc <- cc & g != missing_label
    }
    test_kind <- NA_character_
    test_tab <- .cat_test_table(
      x[cc],
      g[cc],
      if (is.null(w)) NULL else w[cc],
      rescale
    )
    # Fewer than two observed levels (a constant variable) or two groups
    # with data: nothing is compared, the test nor the measure, whatever
    # the call asked. Their cells are undefined, and the note names no
    # measure for the variable.
    if (few_groups || !all(dim(test_tab) > 1L)) {
      untested_vars <- c(untested_vars, select_names[i])
    }
    if (p_value) {
      if (all(dim(test_tab) > 1L)) {
        test_kind <- .cat_resolve_test(test_tab, test)
      }
      # The exact tests condition on counts. The test the call asked for
      # by name stops; one a rule chose (`"auto"`, Campbell's rule of
      # `"n1"`) gives way to the chi-squared it would otherwise take.
      if (
        test_kind %in% c("fisher", "midp") && !.cat_is_count_table(test_tab)
      ) {
        test_kind <- .cat_exact_fallback(
          test_kind,
          test,
          test_tab,
          select_names[i]
        )
      }
    }
    chi_correct <- correct && identical(test_kind, "chisq")
    chi_simulate <- simulate_p && identical(test_kind, "chisq")
    # The percentages in the direction of `percent`. The statistics read
    # from this call come from the table of counts, whatever the direction.
    ct_pct <- quiet_margin(spicy::cross_tab(
      x,
      g,
      percent = percent,
      weights = w,
      rescale = rescale,
      correct = chi_correct,
      simulate_p = chi_simulate,
      simulate_B = simulate_B,
      digits = 15L,
      include_stats = !has_missing_level,
      assoc_measure = this_measure,
      assoc_ci = assoc_ci
    ))
    st <- if (has_missing_level) {
      ct_stats <- quiet_margin(spicy::cross_tab(
        x[cc],
        g[cc],
        percent = "c",
        weights = if (!is.null(w)) w[cc] else NULL,
        rescale = rescale,
        correct = chi_correct,
        simulate_p = chi_simulate,
        simulate_B = simulate_B,
        assoc_measure = this_measure,
        assoc_ci = assoc_ci
      ))
      parse_stats(ct_stats, this_measure)
    } else {
      parse_stats(ct_pct, this_measure)
    }
    # Fisher's exact test, its mid-p version, or the N-1 chi-squared
    # replaces the Pearson p-value; the association measure, computed on
    # the same table, stays. An exact test has no chi-squared statistic
    # and no degrees of freedom; the N-1 row carries its own.
    test_type <- NA_character_
    if (test_kind %in% c("fisher", "midp", "n1")) {
      res <- .cat_run_test(test_tab, test_kind, simulate_B)
      st$p <- res$p
      st$p_op <- "="
      st$chi2 <- res$chi2
      st$df <- res$df
      test_type <- res$type
    } else if (identical(test_kind, "chisq") && !is.na(st$p)) {
      test_type <- .CAT_TEST_CHISQ
    }
    # Fewer than two groups with data, or a constant variable: no test and
    # no association measure, whatever was computed on the one group or
    # level left. Their cells show the undefined mark, and the note names
    # no test and no measure for this variable.
    if (few_groups || !all(dim(test_tab) > 1L)) {
      st[c("p", "v", "chi2", "df", "ci_lower", "ci_upper")] <- NA_real_
      test_type <- NA_character_
    }

    # --- standardized mean difference ---
    # Complete cases on the OBSERVED groups and the observed levels,
    # the same restriction the association statistics take above: a
    # "(Missing)" display level is shown and never tested. The profiles
    # are built here from `x` / `g` / `w` directly and NEVER from
    # `cross_tab()`, whose last column is the margin.
    #
    # `rescale` does not enter: a profile of proportions is invariant to
    # a global rescaling of the weights, and the Bernoulli and
    # multinomial variances are functions of the proportions alone. The
    # weighted categorical SMD therefore matches the survey-design
    # convention as well as the frequency one -- the two only part
    # company on the continuous arm.
    smd_val <- NA_real_
    smd_kind <- NA_character_
    # A group with no data leaves the two-group SMD undefined, which is
    # not the infinite distance warned about below: NA, in silence.
    if (do_smd && any(real_group_levels %in% nd_i)) {
      smd_kind <- .smd_categorical_type(length(var_level_order))
    } else if (do_smd) {
      cc <- !is.na(x) & !is.na(g)
      if (x_has_na) {
        cc <- cc & x != missing_label
      }
      if (g_has_na) {
        cc <- cc & g != missing_label
      }
      if (!is.null(w)) {
        cc <- cc & !is.na(w) & w > 0
      }
      # The kernel follows the DECLARED level count, not the observed
      # one: a three-level factor with an empty level is a three-level
      # factor, and its SMD is an unsigned distance whether or not the
      # sample happened to fill every level. Signedness must not depend
      # on the draw.
      smd_kind <- .smd_categorical_type(length(var_level_order))
      profiles <- lapply(real_group_levels, function(lev) {
        idx <- which(cc & as.character(g) == lev)
        .smd_props_base(
          x[idx],
          var_level_order,
          if (is.null(w)) NULL else w[idx]
        )
      })
      est <- if (identical(smd_kind, "binary")) {
        # P(second level), the `propTables[, -1]` convention.
        lapply(profiles, function(p) p[[2L]])
      } else {
        profiles
      }
      smd_raw <- .smd_pair_dispatch(est[[1L]], est[[2L]], smd_kind)
      reason <- .smd_undefined_reason(smd_raw)
      if (!is.null(reason)) {
        spicy_warn(
          sprintf(
            if (identical(reason, "constant_levels")) {
              "The standardized mean difference is undefined for `%s`: each group is constant on a different category, so the standardized distance is infinite. Its cell is NA."
            } else {
              "The standardized mean difference is undefined for `%s`: the two groups have no overlapping categories, so the standardized distance is infinite. Its cell is NA."
            },
            select_names[i]
          ),
          class = "spicy_undefined_stat"
        )
      }
      smd_val <- as.numeric(smd_raw)
    }

    # The console cross_tab object is read structurally: column 1 is
    # the row identifier and the LAST column is the margin (either may
    # have been auto-renamed on collision with a user level), and the
    # margin row sits at the attribute-flagged index. Positions and
    # attributes, never reserved names, so user levels literally named
    # "Values", "Total", or "N" survive intact.
    groups_present <- names(ct_n)[-c(1L, ncol(ct_n))]
    # A `by` level declared but never observed is a real group with
    # zero observations: keep it so the wide and long outputs agree on
    # an explicit zero column (0 n, 0.0 %) instead of NA cells in wide
    # and a missing group in long (audit phase 2, finding 29).
    groups_use <- intersect(
      group_levels,
      c(groups_present, margin_key, levels(g_fac))
    )

    vals_n <- as.character(ct_n[[1L]])
    vals_p <- as.character(ct_pct[[1L]])

    margin_rows_n <- attr(ct_n, "total_row_idx")
    raw_levels <- unique(vals_n[setdiff(seq_along(vals_n), margin_rows_n)])
    keep_i <- levels_keep[[select_names[i]]]
    # `cross_tab()` counts the observed levels; a declared level with no
    # observation that the table shows is a row of zeros (see the loop).
    empty_shown <- setdiff(
      .cat_empty_levels(x, w, factor_levels, keep_i)$shown,
      raw_levels
    )
    raw_levels <- c(raw_levels, empty_shown)
    lv_use <- if (is.null(keep_i)) {
      # Reorder to match original factor/occurrence order, the row of
      # missing values last in the variable that has one (see the no-by
      # branch).
      ml <- if (x_has_na) missing_label else character(0)
      known <- intersect(setdiff(var_level_order, ml), raw_levels)
      extra <- setdiff(raw_levels, c(var_level_order, ml))
      missing_end <- intersect(raw_levels, ml)
      c(known, extra, missing_end)
    } else {
      .cat_kept_levels(
        levels_keep,
        select_names[i],
        union(levels(x), raw_levels),
        available = c(vals_n, empty_shown)
      )
    }
    if (!is.null(keep_i) && length(lv_use) == 0L) {
      .warn_levels_keep_no_match(select_names[i], raw_levels)
      no_value_vars <- c(no_value_vars, select_names[i])
      next
    }
    if (total_row) {
      .cat_total_row_guard(lv_use, select_names[i], total_label)
    }
    all_level_order <- c(all_level_order, lv_use)
    # For the note: the test of each variable the table shows, and
    # whether Yates' correction reached it (cross_tab() applies it to a
    # tested 2 x 2 table only).
    test_types[[select_names[i]]] <- test_type
    yates_used[[select_names[i]]] <- chi_correct &&
      !is.na(test_type) &&
      all(dim(test_tab) == 2L)
    if (length(nd_i)) {
      no_data_groups[[select_names[i]]] <- nd_i
    }
    # The base of the percentages (`percent_base`). Under "total", every
    # row, as `cross_tab()` gives them. Under "valid", the observed values
    # of the variable in each column, those of the levels `levels_keep`
    # hides included: the row of missing values keeps its count with no
    # percentage (`blank_pct_vars`), and the Total row keeps 100. Row
    # percentages keep each row as its base, that row included, so only
    # the shares of the Total row move. `col_count()` reads a row of the
    # count table in one column, `obs_count()` the observed values of the
    # column: its total less its row of missing values.
    valid_base <- x_has_na && identical(percent_base, "valid")
    miss_at <- if (x_has_na) match(missing_label, vals_n) else NA_integer_
    col_count <- function(gr, at) {
      v <- if (is.na(at)) {
        0
      } else if (identical(gr, margin_key)) {
        ct_n[at, ncol(ct_n)]
      } else if (gr %in% groups_present) {
        ct_n[at, gr]
      } else {
        0
      }
      suppressWarnings(as.numeric(v))
    }
    obs_count <- function(gr) {
      col_count(gr, margin_rows_n) - col_count(gr, miss_at)
    }
    # The bases of the margin, every level counted, for glance().
    glance_counts[[select_names[i]]] <- .cat_glance_counts(
      x,
      w,
      if (x_has_na) missing_label,
      if (!is.null(w)) {
        c(col_count(margin_key, margin_rows_n), obs_count(margin_key))
      }
    )
    if (valid_base && identical(percent, "column")) {
      blank_pct_vars <- c(blank_pct_vars, select_names[i])
    }

    for (lv in lv_use) {
      # A declared level with no observation (`empty_shown`) has no row in
      # `cross_tab()`: 0 and 0 % in every column, those of a group with
      # no data aside. It is never looked up, as its label may be that of
      # the margin row.
      empty_lv <- lv %in% empty_shown
      in_n <- if (empty_lv) NA_integer_ else match(lv, vals_n)
      in_p <- if (empty_lv) NA_integer_ else match(lv, vals_p)
      if (!empty_lv && (is.na(in_n) || is.na(in_p))) {
        next # nocov: lv_use is derived from vals_n, and ct_n / ct_pct share the same x,g so they expose identical levels; neither match() is NA. Defensive.
      }

      for (gr in groups_use) {
        # The margin is read positionally (last column): its name may
        # have been auto-renamed by cross_tab() when a `by` level is
        # literally called "Total". User groups are looked up by name
        # among the INTERIOR columns only (`groups_present`): cross_tab
        # renames its margin on an OBSERVED collision, so a
        # declared-but-unobserved level named "Total" leaves the margin
        # column literally called "Total" -- a whole-table name lookup
        # would hand the margin counts to that zero-observation group.
        n_val <- if (empty_lv) {
          0
        } else if (identical(gr, margin_key)) {
          ct_n[in_n, ncol(ct_n)]
        } else if (gr %in% groups_present) {
          ct_n[in_n, gr]
        } else {
          # Declared-but-unobserved group: zero count, zero percent.
          0
        }
        pct_val <- if (empty_lv) {
          0
        } else if (identical(gr, margin_key)) {
          # Under row percentages the margin is the row over itself: the
          # 100 cross_tab() prints, which its sum of shares reaches only up
          # to the last bit of a double, and 0 on a row that holds nothing,
          # as there.
          if (identical(percent, "row")) {
            100 * (n_val > 0)
          } else {
            ct_pct[in_p, ncol(ct_pct)]
          }
        } else if (gr %in% groups_present) {
          ct_pct[in_p, gr]
        } else {
          0
        }
        if (valid_base && identical(percent, "column")) {
          pct_val <- if (identical(lv, missing_label)) {
            NA_real_
          } else {
            .cat_valid_pct(
              suppressWarnings(as.numeric(n_val)),
              obs_count(gr),
              col_count(gr, margin_rows_n)
            )
          }
        }
        # A group in which the variable has no data has no count: NA,
        # which every route shows as `cell_undefined`.
        if (gr %in% nd_i) {
          n_val <- NA_real_
          pct_val <- NA_real_
        }
        rows[[rr]] <- cat_row(
          select_names[i],
          lv,
          match(lv, lv_use),
          gr,
          n = suppressWarnings(as.numeric(n_val)),
          pct = suppressWarnings(as.numeric(pct_val)),
          test_type = test_type,
          st = st,
          smd_val = smd_val,
          smd_kind = smd_kind
        )
        rr <- rr + 1L
      }
    }
    # The Total row: the counts of cross_tab()'s own total row (every level,
    # those `levels_keep` hides and the row of missing values included), and
    # their percentage. Under column percentages, the 100 of each column;
    # under row percentages, the share of each group in the variable's
    # total, the base rate the rows above are read against, on the observed
    # values under `percent_base = "valid"`. It is built after the
    # statistics and enters none of them.
    if (total_row) {
      n_all <- suppressWarnings(as.numeric(ct_n[margin_rows_n, ncol(ct_n)]))
      for (gr in groups_use) {
        n_val <- if (identical(gr, margin_key)) {
          n_all
        } else if (gr %in% groups_present) {
          suppressWarnings(as.numeric(ct_n[margin_rows_n, gr]))
        } else {
          0
        }
        closes_column <- identical(gr, margin_key) ||
          identical(percent, "column")
        pct_val <- if (valid_base && closes_column) {
          .cat_valid_pct(obs_count(gr), obs_count(gr), n_val)
        } else if (valid_base) {
          .cat_valid_pct(obs_count(gr), obs_count(margin_key), n_all)
        } else if (closes_column) {
          100 * (n_val > 0)
        } else if (n_all > 0) {
          100 * n_val / n_all
        } else {
          0
        }
        if (gr %in% nd_i) {
          n_val <- NA_real_
          pct_val <- NA_real_
        }
        rows[[rr]] <- cat_row(
          select_names[i],
          total_label,
          length(lv_use) + 1L,
          gr,
          n = n_val,
          pct = pct_val,
          test_type = test_type,
          st = st,
          smd_val = smd_val,
          smd_kind = smd_kind,
          total = TRUE
        )
        rr <- rr + 1L
      }
    }
  }

  # Collapse the per-variable measure vector into the column name
  # the wide outputs will use, the header the column shows:
  #   * one measure used everywhere -> its symbol, or its name without one
  #   * mixed measures              -> the generic effect-size name
  # Row-level `.assoc` cells are then renamed once, below. The measures
  # are those the column shows: a variable left out of the table
  # (`levels_keep` matching none of its levels) or left without a value
  # (no data, nothing to compare) shows none, as the note names none for
  # it (`.assoc_note_apa()`), so one measure left heads the column with
  # its own symbol. With none left, the rule of mixed measures stays.
  shown_measures <- assoc_measures_per_row[
    assoc_measures_per_row != "none" &
      !names(assoc_measures_per_row) %in% c(no_value_vars, untested_vars)
  ]
  if (!length(shown_measures)) {
    shown_measures <- assoc_measures_per_row[assoc_measures_per_row != "none"]
  }
  unique_shown <- unique(unname(shown_measures))
  measure_col <- if (length(unique_shown) == 1L) {
    .assoc_key(unique_shown)
  } else if (length(unique_shown) > 1L) {
    .CAT_KEY_EFFECT_SIZE
  } else {
    # show_assoc is FALSE in this branch; placeholder name. Still a
    # frozen key, or it would drift from its twin.
    .assoc_key("cramer_v")
  }
  # The one measure every variable carries, when a symbol heads its
  # column: a concept of the abbreviations of the note as well.
  measure_symbol <- if (
    show_assoc &&
      length(unique_shown) == 1L &&
      !is.null(.assoc_symbol_key(unique_shown))
  ) {
    unique_shown
  }
  # The word printed OVER that column. The name above is frozen; this
  # follows the registry: the symbol of the one measure every variable
  # carries ("V"), or its name when it has no symbol ("Lambda"), and the
  # generic header over mixed measures. In English the two are the same.
  measure_label <- if (!is.null(measure_symbol)) {
    spicy_str(.assoc_symbol_key(measure_symbol))
  } else if (length(unique_shown) == 1L) {
    .assoc_label(unique_shown)
  } else if (length(unique_shown) > 1L) {
    spicy_str("header_effect_size")
  } else {
    .assoc_label("cramer_v")
  }
  # The abbreviations of the headers, where the rule in force puts them,
  # in the order a reader meets them: the symbol of the measure, defined
  # as any symbol is (V under the default rule, the Greek letters under
  # "all", jama and lancet), the interval of the measure, then the SMD.
  # The interval is the measure's cell ("V [95% CI]") in the console and
  # the rendered tables, whose note defines CI alone, and two columns
  # headed "95% CI LL" and "95% CI UL" in the sheet and the clipboard,
  # whose note defines the bounds too (`bounds = TRUE`). The data frames
  # carry the note print() shows: their column names are keys, English
  # in every language, not headers to define.
  abbrev_items_of <- function(bounds) {
    c(
      if (!is.null(measure_symbol)) list(measure_symbol),
      if (show_assoc && assoc_ci) {
        as.list(if (bounds) .abbrev_ci_bounds() else "ci")
      },
      if (do_smd) list("smd")
    )
  }
  abbrev_of <- function(bounds) .note_abbreviations(abbrev_items_of(bounds))
  abbrev_note <- abbrev_of(FALSE)
  # The definitions of the note, (d) of `.compose_note()`: which measure
  # each variable carries, then the direction of the SMD. The multivariate
  # sentence appears only when at least one variable has more than two
  # levels -- it explains an unsigned column, and there is nothing to
  # explain when every column is signed.
  definitions_note <- .assoc_note_apa(
    assoc_measures_per_row,
    note_labs,
    no_value = c(no_value_vars, untested_vars),
    collapse = FALSE
  )
  if (do_smd) {
    definitions_note <- c(
      definitions_note,
      build_smd_note(TRUE, real_group_levels, decimal_mark)
    )
    if (
      any(vapply(
        select_names,
        function(v) {
          nlevels(.tab_factor(resolve_user_na(data[[v]]))) > 2L
        },
        logical(1)
      ))
    ) {
      definitions_note <- c(
        definitions_note,
        spicy_fmt("note_gloss_smd_multinomial", spicy_str("header_smd"))
      )
    }
  }

  if (length(rows) == 0) {
    long_raw <- data.frame(
      variable = character(0),
      level = character(0),
      group = character(0),
      n = numeric(0),
      pct = numeric(0),
      .total_row = logical(0),
      test_type = character(0),
      p = numeric(0),
      p_op = character(0),
      .assoc = numeric(0),
      .assoc_type = character(0),
      ci_lower = numeric(0),
      ci_upper = numeric(0),
      .smd = numeric(0),
      .smd_type = character(0),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  } else {
    long_raw <- do.call(rbind, rows)
  }
  if (show_assoc) {
    names(long_raw)[names(long_raw) == ".assoc"] <- measure_col
  } else {
    long_raw$.assoc <- NULL
    long_raw$.assoc_type <- NULL
  }
  if (!do_smd) {
    # This family DROPS an unrequested optional column rather than
    # carrying it as NA -- the rule it already applies to `.assoc`, and
    # the opposite of the continuous frame's. Each frame keeps the
    # precedent of its own family.
    long_raw$.smd <- NULL
    long_raw$.smd_type <- NULL
  }

  if (nrow(long_raw) > 0) {
    long_raw$variable <- factor(long_raw$variable, levels = select_names)
    # Per-variable rank (see the no-by branch): each block keeps its own
    # level order (the one `levels_keep` gives it, when it names its
    # levels), "(Missing)" stays last per variable.
    long_raw$group <- factor(long_raw$group, levels = group_levels)
    long_raw <- long_raw[
      order(
        long_raw$variable,
        long_raw$.lvrank,
        long_raw$group,
        method = "radix"
      ),
      ,
      drop = FALSE
    ]
    long_raw$.lvrank <- NULL
    long_raw$variable <- as.character(long_raw$variable)
    long_raw$level <- as.character(long_raw$level)
    long_raw$group <- as.character(long_raw$group)
    rownames(long_raw) <- NULL
  }

  # `p_adjust`: one test per variable, every row of a variable carrying
  # it. Adjusted here, before the wide, display and typed frames read
  # `p`; the sentence joins the statistics note, which every route
  # prints. The raw p-values are keyed by the variable NAME, the key of
  # the rows and of the typed view's `.variable`.
  # The inference of the note, (c) of `.compose_note()`: the test behind
  # each p-value (decision of 2026-10-18), one sentence naming the test of
  # every variable, then the adjustment, whose subject is that sentence's
  # lead (decision of 2026-10-28), then Yates' correction where it reached
  # one.
  test_sentence <- NULL
  yates_sentence <- NULL
  if (p_value) {
    phrase <- .cat_test_phrase(
      test_types,
      note_labs[match(names(test_types), select_names)],
      simulated = simulate_p,
      B = simulate_B
    )
    if (!is.null(phrase)) {
      test_sentence <- .p_values_test_sentence(
        phrase$text,
        .n_p_shown(long_raw$p, long_raw$variable)
      )
    }
    if (any(yates_used)) {
      yates_sentence <- spicy_str("note_yates_applied")
    }
  }
  adj <- .desc_apply_p_adjust(long_raw, "p", long_raw$variable, p_adjust)
  long_raw <- adj$df
  p_adjust_info <- adj$info
  inference_note <- c(
    test_sentence,
    .desc_p_adjust_note(p_adjust_info),
    yates_sentence
  )
  # The statistics part of the note, (c) then (d): the `assoc_note`
  # attribute, NULL when empty.
  stat_sentences <- c(inference_note, definitions_note)
  stat_sentences <- stat_sentences[nzchar(stat_sentences)]
  assoc_note_text <- if (length(stat_sentences)) {
    paste(stat_sentences, collapse = " ")
  }
  # `p_value = FALSE`: the test leaves the compute frame here, before any
  # route reads it. The long output, the wide frame, the display frames
  # and the typed view are all built from this frame.
  long_raw <- .desc_drop_test_block(
    long_raw,
    p_value,
    p_col = .CAT_KEY_P,
    stat_cols = c("test_type", "chi2", "df", "p_op")
  )

  if (output == "long") {
    # The machine-readable frame, in the vocabulary of the family: the
    # measure column has a STABLE name whatever measure it holds, and the
    # measure each row carries travels beside it as a key.
    out <- .categorical_publish_long(
      with_keys(with_label(long_raw)),
      measure_col = if (show_assoc) measure_col,
      assoc_ci = show_assoc && assoc_ci
    )
    # Every data frame carries the note as print() shows it, and the
    # direction and the base of its percentages.
    attr(out, "note") <- .note_plain(.table_note(
      .categorical_note(
        build_what_note(),
        build_missing_note(),
        assoc_note_text,
        abbrev_note,
        add = note_add,
        source = note_source
      ),
      note,
      note_add,
      note_source = note_source
    ))
    attr(out, "percent") <- percent
    attr(out, "percent_base") <- percent_base
    return(out)
  }
  # Only the long output publishes the per-row measure and SMD keys; the
  # display and export routes below read the measure column by name.
  # `glance()` reads them too, from the `long_data` the default object
  # carries, so they are kept aside for that copy.
  assoc_type_rows <- long_raw$.assoc_type
  smd_type_rows <- long_raw$.smd_type
  long_raw$.assoc_type <- NULL
  long_raw$.smd_type <- NULL

  # ---------------- WIDE RAW ----------------
  make_wide_raw <- function(ldf) {
    cols <- c(
      .CAT_KEY_VARIABLE,
      "Level",
      as.vector(rbind(.cat_key_n(group_levels), .cat_key_pct(group_levels))),
      if (p_value) c("test_type", "Chi2", "df", .CAT_KEY_P),
      if (!is.null(p_adjust_info)) "p_unadjusted"
    )
    if (show_assoc) {
      cols <- c(cols, measure_col)
    }
    if (show_assoc && assoc_ci) {
      cols <- c(cols, .CAT_KEY_CI_LL, .CAT_KEY_CI_UL)
    }
    if (do_smd) {
      # This frame carries DISPLAY names ("Cramer's V", never
      # `effect_size`), so the SMD enters it under its frozen key.
      cols <- c(cols, .CAT_KEY_SMD)
    }
    if (nrow(ldf) == 0) {
      return(as.data.frame(
        setNames(replicate(length(cols), character(0), simplify = FALSE), cols),
        check.names = FALSE
      ))
    }

    key <- unique(ldf[, c("variable", "level"), drop = FALSE])
    out <- vector("list", nrow(key))

    for (k in seq_len(nrow(key))) {
      sv <- ldf[
        ldf$variable == key$variable[k] & ldf$level == key$level[k],
        ,
        drop = FALSE
      ]
      r <- as.list(setNames(rep(NA, length(cols)), cols))
      r$Variable <- label_of_key(key$variable[k])
      r$Level <- key$level[k]

      for (gr in group_levels) {
        s <- sv[sv$group == gr, , drop = FALSE]
        r[[.cat_key_n(gr)]] <- if (nrow(s)) s$n[1] else NA_real_
        r[[.cat_key_pct(gr)]] <- if (nrow(s)) s$pct[1] else NA_real_
      }

      if (p_value) {
        r$test_type <- if (nrow(sv)) sv$test_type[1] else NA_character_
        r$Chi2 <- if (nrow(sv)) sv$chi2[1] else NA_real_
        r$df <- if (nrow(sv)) sv$df[1] else NA_real_
        r$p <- if (nrow(sv)) sv$p[1] else NA_real_
      }
      if (!is.null(p_adjust_info)) {
        r$p_unadjusted <- if (nrow(sv)) sv$p_unadjusted[1] else NA_real_
      }
      if (show_assoc) {
        r[[measure_col]] <- if (nrow(sv)) sv[[measure_col]][1] else NA_real_
      }
      if (show_assoc && assoc_ci) {
        r[[.CAT_KEY_CI_LL]] <- if (nrow(sv)) sv$ci_lower[1] else NA_real_
        r[[.CAT_KEY_CI_UL]] <- if (nrow(sv)) sv$ci_upper[1] else NA_real_
      }
      if (do_smd) {
        r[[.CAT_KEY_SMD]] <- if (nrow(sv)) sv$.smd[1] else NA_real_
      }

      out[[k]] <- as.data.frame(
        r,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }

    do.call(rbind, out)
  }

  wide_raw <- make_wide_raw(long_raw)
  # Read the ledger once, here: every output route below must carry the
  # same disclosure, not print() alone. `table_note` is the whole note
  # every route prints, print() included, assembled from its four parts
  # by `.categorical_note()`; `table_note_bounds` is the same note for
  # the routes that print the bounds of `assoc_ci` in columns.
  what_note <- build_what_note()
  missing_note <- build_missing_note()
  # The same note in its parts, sentence by sentence, for `table_stack()`:
  # the statistics part of `assoc_note_text`, (c) then (d), in its two
  # kinds, the abbreviations of the console and the rendered tables.
  note_parts <- .desc_note_parts(
    what = build_what_note(collapse = FALSE),
    missing = build_missing_note(collapse = FALSE),
    inference = inference_note,
    definitions = definitions_note,
    abbreviation_items = abbrev_items_of(FALSE),
    add = note_add,
    source = note_source,
    p_adjust = p_adjust_info
  )
  note_with <- function(abbreviations) {
    .table_note(
      .categorical_note(
        what_note,
        missing_note,
        assoc_note_text,
        abbreviations,
        add = note_add,
        source = note_source
      ),
      note,
      note_add,
      note_source = note_source
    )
  }
  table_note <- note_with(abbrev_note)
  table_note_bounds <- note_with(abbrev_of(TRUE))

  # ---------------- REPORT WIDE ----------------
  report_cols <- c(
    .CAT_KEY_VARIABLE,
    as.vector(rbind(.cat_key_n(group_levels), .cat_key_pct(group_levels))),
    if (p_value) .CAT_KEY_P
  )
  if (show_assoc) {
    report_cols <- c(report_cols, measure_col)
  }
  if (show_assoc && assoc_ci) {
    report_cols <- c(report_cols, .CAT_KEY_CI_LL, .CAT_KEY_CI_UL)
  }
  if (do_smd) {
    report_cols <- c(report_cols, .CAT_KEY_SMD)
  }
  # How many trailing columns are statistics rather than counts, once the
  # CI bounds have been merged into the measure cell, which every rendered
  # engine does before laying out. Every engine below indexes its last
  # columns from the right (the p column, the measure, the SMD), so the
  # arithmetic is done ONCE here: a tinytable `stat_j` that forgot a
  # column would format the wrong cells, silently.
  n_stat_cols_merged <- as.integer(p_value) +
    as.integer(show_assoc) +
    as.integer(do_smd)

  # Group headers, resolved once: user levels are data, the margin is
  # the single entry that carries a word of ours. Under
  # `spicy_style(sample_size = "header")` each carries its n.
  header_n <- if (has_group) {
    .sample_size_header_n(size_group_counts(), margin_col_key)
  }
  group_labels <- vapply(
    group_levels,
    .cat_group_label,
    character(1),
    margin_key = margin_col_key,
    sizes = header_n,
    USE.NAMES = FALSE
  )
  make_report_wide <- function(ldf, mode = c("char", "excel")) {
    mode <- match.arg(mode)

    if (nrow(ldf) == 0) {
      if (mode == "char") {
        return(as.data.frame(
          setNames(
            replicate(length(report_cols), character(0), simplify = FALSE),
            report_cols
          ),
          check.names = FALSE
        ))
      } else {
        out <- as.data.frame(
          setNames(
            replicate(length(report_cols), numeric(0), simplify = FALSE),
            report_cols
          ),
          check.names = FALSE
        )
        out$Variable <- character(0)
        if (p_value) {
          out$p <- character(0)
        }
        return(out[, report_cols, drop = FALSE])
      }
    }

    out <- list()
    z <- 1L
    # The count and percentage cells of one row, `sl` its rows of the
    # compute frame: a count with no number is a group in which the
    # variable has no data, shown as `cell_undefined`, and a percentage
    # with none shows what `pct_na_cell()` says.
    fill_groups <- function(r, sl) {
      for (gr in group_levels) {
        sx <- sl[sl$group == gr, , drop = FALSE]
        n_val <- if (nrow(sx)) sx$n[1] else NA_real_
        p_val <- if (nrow(sx)) sx$pct[1] else NA_real_
        if (mode == "char") {
          r[[.cat_key_n(gr)]] <- fmt_n(n_val, na = undefined_cell)
          r[[.cat_key_pct(gr)]] <- fmt_num(
            p_val,
            percent_digits,
            na = pct_na_cell(sl$variable[1], sl$level[1], n_val)
          )
        } else {
          r[[.cat_key_n(gr)]] <- n_val
          r[[.cat_key_pct(gr)]] <- p_val
        }
      }
      r
    }

    for (k in seq_along(labels)) {
      lab <- labels[[k]]
      sv <- ldf[ldf$variable == select_names[[k]], , drop = FALSE]
      if (nrow(sv) == 0) {
        next
      }
      # A variable with no data and no level to show: its one row
      # carries the cells of the groups itself.
      no_level <- all(is.na(sv$level))

      keep_k <- levels_keep[[select_names[[k]]]]
      lv_use <- if (no_level) {
        character(0)
      } else {
        .cat_block_levels(sv, keep_k)
      }

      # variable row
      if (mode == "char") {
        r0 <- as.list(setNames(rep("", length(report_cols)), report_cols))
      } else {
        r0 <- as.list(setNames(rep(NA, length(report_cols)), report_cols))
      }
      if (no_level) {
        r0 <- fill_groups(r0, sv)
      }
      r0$Variable <- lab
      # A comparison that cannot run (no data in a group, a constant
      # variable) or a statistic with no value shows the undefined mark
      # on the variable row, as the SMD beside it: the cell applies. A
      # blank is a cell that does not: a measure this variable asked
      # none of, the level rows below.
      measure_asked <- !identical(
        assoc_measures_per_row[[select_names[[k]]]],
        "none"
      )
      fmt_stat <- function(v, fmt, asked = TRUE) {
        if (asked && is.na(v)) undefined_cell else fmt(v)
      }
      if (p_value) {
        r0$p <- fmt_stat(sv$p[1], function(p) fmt_p(p, sv$p_op[1]))
      }
      if (show_assoc) {
        r0[[measure_col]] <- fmt_stat(
          sv[[measure_col]][1],
          fmt_v,
          measure_asked
        )
      }
      if (do_smd) {
        # The variable row carries it, like `p` and the association
        # measure: it is a statistic of the variable, not of a level.
        r0[[.CAT_KEY_SMD]] <- fmt_smd(sv$.smd[1])
      }
      if (show_assoc && assoc_ci) {
        if (mode == "char") {
          # A bound keeps the sign of a zero.
          fmt_bound <- function(v) fmt_v(v, signed_zero = TRUE)
          r0[[.CAT_KEY_CI_LL]] <- fmt_stat(
            sv$ci_lower[1],
            fmt_bound,
            measure_asked
          )
          r0[[.CAT_KEY_CI_UL]] <- fmt_stat(
            sv$ci_upper[1],
            fmt_bound,
            measure_asked
          )
        } else {
          r0[[.CAT_KEY_CI_LL]] <- sv$ci_lower[1]
          r0[[.CAT_KEY_CI_UL]] <- sv$ci_upper[1]
        }
      }
      out[[z]] <- as.data.frame(
        r0,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      z <- z + 1L

      # modality rows
      for (lv in lv_use) {
        sl <- sv[sv$level == lv, , drop = FALSE]
        if (mode == "char") {
          r1 <- as.list(setNames(rep("", length(report_cols)), report_cols))
        } else {
          r1 <- as.list(setNames(rep(NA, length(report_cols)), report_cols))
        }
        r1$Variable <- paste0(indent_text, lv)
        r1 <- fill_groups(r1, sl)

        if (p_value) {
          r1$p <- ""
        }
        if (show_assoc) {
          r1[[measure_col]] <- ""
        }
        if (do_smd) {
          # Written explicitly rather than inherited from the
          # `rep("", ...)` initialization above: a level row carries no
          # SMD by CONTRACT, not by accident of construction.
          r1[[.CAT_KEY_SMD]] <- ""
        }
        out[[z]] <- as.data.frame(
          r1,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
        z <- z + 1L
      }
    }

    do.call(rbind, out)
  }

  report_wide_char <- make_report_wide(long_raw, mode = "char")
  report_wide_excel <- make_report_wide(long_raw, mode = "excel")

  # Typed view of the SAME rows the display frames hold (see the
  # one-way branch above). The group columns carry their spanner; the
  # margin is flagged rather than matched by label. Every output route
  # below reads its block geometry from the `.row_role` column.
  structured <- .build_categorical_structured(
    long_raw = long_raw,
    select_names = select_names,
    labels = labels,
    levels_keep = levels_keep,
    missing_label = missing_label,
    missing_vars = missing_vars,
    blank_pct_vars = blank_pct_vars,
    indent_text = indent_text,
    percent_digits = percent_digits,
    p_digits = p_digits,
    effect_size_digits = effect_size_digits,
    decimal_mark = decimal_mark,
    group_levels = group_levels,
    margin_key = margin_col_key,
    measure_col = measure_col,
    measure_label = measure_label,
    show_p = p_value,
    show_assoc = show_assoc,
    assoc_ci = assoc_ci,
    show_smd = do_smd,
    assoc_none = names(assoc_measures_per_row)[assoc_measures_per_row == "none"]
  )
  structured <- .struct_attach_p_adjust(structured, p_adjust_info)
  if (p_value) {
    structured <- .struct_attach_test_type(structured, test_types)
  }

  # The console and the rendered formats: the interval of the association
  # measure in the measure's cell (".52 [.31, .68]"), its bound columns
  # dropped, as every table of the family shows the interval of an effect
  # size.
  merge_ci_inline <- function(df) {
    if (!show_assoc || !assoc_ci || !(.CAT_KEY_CI_LL %in% names(df))) {
      return(df)
    }
    # A measure or a bound that is undefined keeps its mark alone: no
    # interval is pasted beside it.
    has_val <- nzchar(df[[measure_col]]) &
      df[[measure_col]] != undefined_cell &
      nzchar(df[[.CAT_KEY_CI_LL]]) &
      df[[.CAT_KEY_CI_LL]] != undefined_cell
    # Same disambiguation rule as every other family: under a comma
    # decimal mark the bound separator becomes "; " (this site used to
    # hardcode ", ", printing `0,45 [0,31, 0,59]` -- the ambiguity
    # ci_bracket_separator() exists to avoid). A style may still
    # replace it.
    ci_sep <- .ci_sep_between(
      ci_bracket_separator(decimal_mark),
      df[[.CAT_KEY_CI_LL]][has_val],
      df[[.CAT_KEY_CI_UL]][has_val]
    )
    br <- .style_ci_brackets()
    df[[measure_col]][has_val] <- paste0(
      df[[measure_col]][has_val],
      " ",
      br[[1L]],
      df[[.CAT_KEY_CI_LL]][has_val],
      ci_sep,
      df[[.CAT_KEY_CI_UL]][has_val],
      br[[2L]]
    )
    df[[.CAT_KEY_CI_LL]] <- NULL
    df[[.CAT_KEY_CI_UL]] <- NULL
    df
  }
  # The header over that merged cell states the level of its interval
  # ("V [95% CI]"), as the bound headers of the typed view do ("95% CI
  # LL"): the interval label is theirs. The sheet and the clipboard keep
  # the bounds in columns of their own, numbers, under the measure's bare
  # header.
  measure_label_merged <- measure_label
  if (show_assoc && assoc_ci) {
    assoc_ci_label <- structured$col_meta[[.CAT_KEY_CI_LL]]$ci_label
    if (!is.null(assoc_ci_label)) {
      measure_label_merged <- spicy_fmt(
        "header_estimate_ci",
        measure_label,
        assoc_ci_label
      )
    }
  }

  if (output %in% c("default", "data.frame")) {
    out <- wide_raw
    # The console shows the interval as the rich engines do.
    attr(out, "display_df") <- merge_ci_inline(report_wide_char)
    # The title the console prints, from the helper every engine uses.
    attr(out, "title") <- .categorical_title(by_note)
    # The whole note, as print() shows it; `what_note`, `assoc_note` and
    # `abbrev_note` stay three of its parts, unprefixed.
    attr(out, "note") <- .note_plain(table_note)
    attr(out, "what_note") <- what_note
    attr(out, "group_var") <- by_name
    # The label the title gives `by`, which print() words in the language
    # of the moment: its label in the apparatus.
    attr(out, "group_label") <- by_note
    attr(out, "indent_text") <- indent_text
    attr(out, "align") <- align
    attr(out, "decimal_mark") <- decimal_mark
    # The direction and the base of the percentages (`percent`,
    # `percent_base`), which the data frames of `output = "data.frame"` and
    # `"long"` carry too.
    attr(out, "percent") <- percent
    attr(out, "percent_base") <- percent_base
    # The compute frame of `output = "long"`, under its internal names,
    # for tidy() and glance(), with the measure and SMD keys of each row
    # (`.assoc_type`, `.smd_type`), which glance() reports per variable.
    long_data <- with_keys(with_label(long_raw))
    if (show_assoc) {
      long_data$.assoc_type <- assoc_type_rows
    }
    if (do_smd) {
      long_data$.smd_type <- smd_type_rows
    }
    attr(out, "long_data") <- long_data
    # The counts of each variable, for glance().
    attr(out, "glance_counts") <- do.call(rbind, glance_counts)
    attr(out, "assoc_note") <- assoc_note_text
    attr(out, "abbrev_note") <- abbrev_note
    attr(out, "structured") <- structured
    out <- .desc_note_record(out, note_parts, note, note_add)
    # The n print() heads each group with, under `spicy_style(sample_size
    # = "header")`.
    attr(out, "header_n") <- header_n
    if (include_total) {
      # The internal key of the margin group in `long_data` ("Total", or
      # the first free "Total_<i>" when a `by` level holds that key beside
      # a relabeled margin; see `.cat_margin_key()`). Read by tidy() /
      # glance() to drop the margin without ever mistaking a user group
      # named "Total" for it.
      attr(out, "total_group") <- margin_key
    }
    # See `.style_stamp()`: the style levers with no argument have to
    # outlive this call, because `inline()` re-formats the typed body to
    # cite a cell.
    out <- .style_stamp(out)
    class(out) <- c("spicy_categorical_table", "spicy_table", "data.frame")
    # `output = "data.frame"` is `as.data.frame()` of the object the call
    # would print (see the one-way branch).
    if (output == "data.frame") {
      return(.categorical_blank_na(as.data.frame(out), blank_na_wide))
    }
    # Return VISIBLY and let standard auto-print dispatch to
    # print.spicy_categorical_table(): a bare table_categorical(...) call
    # still displays the table, while `t <- table_categorical(...)` is
    # silent (the freq() / cross_tab() model).
    return(out)
  }

  # Headers (base: without CI; used by rendered formats). Pure DISPLAY:
  # the column keys travel separately (flextable takes
  # `col_keys = names(df)`, the sheet and the clipboard write these rows
  # verbatim), so these three vectors carry labels only.
  top_header_span <- c(
    spicy_str("header_variable"),
    rep(group_labels, each = 2),
    if (p_value) spicy_str("header_p")
  )
  top_header_flat <- c(
    spicy_str("header_variable"),
    as.vector(rbind(group_labels, rep("", length(group_labels)))),
    if (p_value) spicy_str("header_p")
  )
  bot_header <- c(
    "",
    rep(
      c(spicy_str("header_n_lower"), spicy_str("header_percent_symbol")),
      times = length(group_levels)
    ),
    if (p_value) ""
  )
  if (show_assoc) {
    # `top_header_span` heads the merged cell of flextable and Word;
    # `top_header_flat` the bound columns of the sheet and the clipboard.
    top_header_span <- c(top_header_span, measure_label_merged)
    top_header_flat <- c(top_header_flat, measure_label)
    bot_header <- c(bot_header, "")
  }
  smd_label <- spicy_str("header_smd")
  if (do_smd) {
    top_header_span <- c(top_header_span, smd_label)
    top_header_flat <- c(top_header_flat, smd_label)
    bot_header <- c(bot_header, "")
  }
  grp_j <- 2:(1 + 2 * length(group_levels))

  # ---------------- tinytable ----------------
  if (output == "tinytable") {
    .spicy_require("tinytable", "`output = \"tinytable\"`")

    old_tt_opt <- getOption("tinytable_print_output")
    options(tinytable_print_output = "html") # RStudio Viewer
    on.exit(options(tinytable_print_output = old_tt_opt), add = TRUE)

    dat_tt <- merge_ci_inline(report_wide_char)
    # Pre-pad numeric cells so centering stacks the decimal points
    # vertically (same strategy as table_regression() /
    # table_continuous_lm()). The native tinytable
    # `style_tt(align = "d")` centers each cell on its own value
    # rather than on the decimal mark, which is inconsistent with
    # the rendering used by the other engines.
    dat_tt <- pad_decimal_cols(dat_tt, marks = TRUE)
    attr(dat_tt, "spicy_cell_groups") <- NULL

    mod_rows <- .categorical_level_rows_typed(structured)
    # Rule above the first row of each variable block (the console
    # draws the same dashed separator between blocks).
    var_sep_rows <- .categorical_sep_rows_typed(structured)
    if (length(mod_rows)) {
      dat_tt[[1]][mod_rows] <- substring(
        dat_tt[[1]][mod_rows],
        nchar(indent_text) + 1L
      )
    }

    # The labels of one line ("Variable", "n", "%", "p", the measure, the
    # SMD) sit in the column-labels row, the lowest of the header, as in
    # a panel of a stacked table; the spanner row above carries the
    # groups only.
    colnames(dat_tt) <- c(
      spicy_str("header_variable"),
      rep(
        c(spicy_str("header_n_lower"), spicy_str("header_percent_symbol")),
        times = length(group_levels)
      ),
      if (p_value) spicy_str("header_p"),
      if (show_assoc) measure_label_merged,
      if (do_smd) smd_label
    )

    # Spanners. A `group_tt()` spec is indexed BY its label, so two equal
    # labels would silently merge into one entry and drop a column from
    # the header -- already reachable with two homonymous `by` levels.
    gspec <- setNames(
      lapply(seq_along(group_levels), function(i) c(2 * i, 2 * i + 1)),
      group_labels
    )

    tt <- tinytable::tt(
      dat_tt,
      caption = .categorical_title(by_note),
      # The association-measure gloss belongs to the rendered table as
      # much as to the console: it names which measure each row
      # carries.
      notes = table_note
    )
    tt <- tinytable::group_tt(tt, j = gspec)
    tt <- .spicy_tt_bare(tt, decimal_mark = decimal_mark)
    # User data reaches the cells (level labels, variable labels):
    # escape it, like every other engine of the family does.
    tt <- .spicy_tt_escape(tt)
    # The phantoms of the padding, in the markup of the output.
    tt <- .spicy_tt_add_cell_marks(tt)

    # Alignment. Honor the `align` argument: "decimal" centers
    # uniform-width pre-padded strings (same strategy as
    # table_regression() / table_continuous_lm()); "center" / "right"
    # apply literal alignment.
    tt <- tinytable::style_tt(tt, j = 1, align = "l")
    data_j <- 2:(1 + 2 * length(group_levels))
    # `seq_len()`, not `a:b`: with `p_value = FALSE, assoc_measure =
    # "none"` no statistic column is left, and `(n + 1):n` counts down
    # to a column past the table, which tinytable refuses.
    stat_j <- ncol(dat_tt) - n_stat_cols_merged + seq_len(n_stat_cols_merged)
    tt_align <- switch(
      align,
      decimal = "c",
      center = "c",
      right = "r",
      "r" # nocov: `align` is matched against its three values on entry
    )
    tt <- tinytable::style_tt(tt, j = c(data_j, stat_j), align = tt_align)
    # Center n/% labels (row 0 = column labels row)
    tt <- tinytable::style_tt(tt, i = 0, j = data_j, align = "c")
    # Center spanner labels (row -1 = spanner row)
    tt <- tinytable::style_tt(tt, i = -1, j = 2:ncol(dat_tt), align = "c")
    if (length(mod_rows)) {
      tt <- .spicy_tt_level_indent(tt, mod_rows)
    }
    # In Typst, each variable's label spans the columns of the groups;
    # its p, measure and SMD keep their own (`.spicy_tt_span_label()`).
    tt <- .spicy_tt_span_label(
      tt,
      which(structured$body$.row_role == "factor_header"),
      ncol(dat_tt) - n_stat_cols_merged
    )

    # Lines
    grp_j <- 2:(1 + 2 * length(group_levels))

    # Top of table
    tt <- tinytable::style_tt(
      tt,
      i = -1,
      j = seq_len(ncol(dat_tt)),
      line = "t",
      line_width = 0.06
    )
    # Intermediate line under spanner: group columns only
    tt <- tinytable::style_tt(
      tt,
      i = -1,
      j = grp_j,
      line = "b",
      line_width = 0.06
    )
    # Line under n/% header: full width
    tt <- tinytable::style_tt(
      tt,
      i = 0,
      j = seq_len(ncol(dat_tt)),
      line = "b",
      line_width = 0.06
    )
    # Bottom closing line
    tt <- tinytable::style_tt(
      tt,
      i = nrow(dat_tt),
      j = seq_len(ncol(dat_tt)),
      line = "b",
      line_width = 0.06
    )
    # Light separators between variable blocks (same rule
    # table_continuous() draws).
    for (sr in var_sep_rows) {
      tt <- tinytable::style_tt(
        tt,
        i = sr - 1L,
        j = seq_len(ncol(dat_tt)),
        line = "b",
        line_width = 0.03
      )
    }
    # A thin rule above each Total row (`total_row = TRUE`), as the
    # console draws one.
    for (tr in .categorical_total_rows_typed(structured)) {
      tt <- tinytable::style_tt(
        tt,
        i = tr - 1L,
        j = seq_len(ncol(dat_tt)),
        line = "b",
        line_width = 0.03
      )
    }
    # Prevent p-value and measure columns from wrapping
    if (length(stat_j)) {
      tt <- tinytable::style_tt(
        tt,
        j = stat_j,
        html_css = "white-space: nowrap;"
      )
    }

    return(.spicy_tt_file(tt, file))
  }

  # ---------------- gt ----------------
  if (output == "gt") {
    .spicy_require("gt", "`output = \"gt\"`")

    dat_gt <- merge_ci_inline(report_wide_char)
    # Pre-pad numeric cells so centering stacks the decimal points
    # vertically (same strategy as table_regression() /
    # table_continuous_lm()). gt's native `cols_align_decimal()`
    # renders visually right-aligned, which is inconsistent with
    # the rendering used by the other engines.
    dat_gt <- pad_decimal_cols(dat_gt, marks = TRUE)
    attr(dat_gt, "spicy_cell_groups") <- NULL

    # Same light rule the console and the other engines draw between
    # variable blocks, from the same typed geometry.
    var_sep_rows <- .categorical_sep_rows_typed(structured)
    # Indent modality rows as gt indents a level row everywhere
    # (`.spicy_gt_level_label()`).
    mod_rows <- .categorical_level_rows_typed(structured)
    if (length(mod_rows)) {
      dat_gt[[1]][mod_rows] <- .spicy_gt_level_label(substring(
        dat_gt[[1]][mod_rows],
        nchar(indent_text) + 1L
      ))
    }

    # Rename n/% columns to unique names for gt, then relabel
    col_ids <- character(ncol(dat_gt))
    col_ids[1] <- .CAT_KEY_VARIABLE
    for (gi in seq_along(group_levels)) {
      col_ids[2 * gi] <- paste0(group_levels[gi], "_n")
      col_ids[2 * gi + 1] <- paste0(group_levels[gi], "_pct")
    }
    if (p_value) {
      col_ids[ncol(dat_gt) - n_stat_cols_merged + 1L] <- .CAT_KEY_P
    }
    if (show_assoc) {
      col_ids[ncol(dat_gt) - as.integer(do_smd)] <- "assoc_col"
    }
    if (do_smd) {
      col_ids[ncol(dat_gt)] <- "smd_col"
    }
    # The group ids above carry `by` levels, i.e. user data, and gt
    # writes a column id RAW into the `headers="..."` attribute of every
    # body cell (and it lands in the `th[id="%s"]` selector below).
    # `.gt_safe_ids()` is the identity on an ordinary level; the two
    # derived vectors are read wherever a group column is addressed, so
    # the ids can never be typed out a second time and drift.
    col_ids <- unname(.gt_safe_ids(col_ids))
    grp_id_n <- col_ids[2L * seq_along(group_levels)]
    grp_id_pct <- col_ids[2L * seq_along(group_levels) + 1L]
    names(dat_gt) <- col_ids

    tbl <- .spicy_gt(dat_gt)
    # The phantoms of the padding, written for each output gt renders.
    tbl <- .spicy_gt_cell_marks(tbl, decimal_mark)

    # Column labels: n / % under each group, and the labels of one line
    # ("Variable", "p", the measure, the SMD) in the same row, the lowest
    # of the header, as in a panel of a stacked table.
    label_list <- list()
    label_list[[.CAT_KEY_VARIABLE]] <- spicy_str("header_variable")
    for (gi in seq_along(group_levels)) {
      label_list[[grp_id_n[gi]]] <- spicy_str("header_n_lower")
      label_list[[grp_id_pct[gi]]] <- spicy_str("header_percent_symbol")
    }
    if (p_value) {
      label_list[[.CAT_KEY_P]] <- spicy_str("header_p")
    }
    if (show_assoc) {
      label_list[["assoc_col"]] <- measure_label_merged
    }
    if (do_smd) {
      label_list[["smd_col"]] <- smd_label
    }
    tbl <- gt::cols_label(tbl, .list = label_list)

    # Spanners: group names over n/% pairs; over Variable / p / V / SMD a
    # blank one-column spanner (a no-break space), so that the spanner
    # row and its top rule reach every column. `columns =` addresses the
    # machine ids built above; only `label =` takes a header.
    blank <- intToUtf8(0xA0L)
    tbl <- gt::tab_spanner(
      tbl,
      label = blank,
      columns = .CAT_KEY_VARIABLE,
      id = "spn_variable"
    )
    for (gi in seq_along(group_levels)) {
      tbl <- gt::tab_spanner(
        tbl,
        label = group_labels[gi],
        columns = c(grp_id_n[gi], grp_id_pct[gi]),
        # gt >= 1.4.0 writes an `id` on the spanner `<th>`, derived from
        # the label when none is given, after collapsing whitespace to
        # "-": two `by` levels "A B" and "A-B" then share one DOM id. The
        # machine id of the n column is already unique on that form
        # (`.gt_safe_ids()`), so the spanner borrows it.
        id = paste0("spn_", grp_id_n[gi])
      )
    }
    if (p_value) {
      tbl <- gt::tab_spanner(
        tbl,
        label = blank,
        columns = .CAT_KEY_P,
        id = "spn_p"
      )
    }
    if (show_assoc) {
      tbl <- gt::tab_spanner(
        tbl,
        label = blank,
        columns = "assoc_col",
        id = "spn_v"
      )
    }
    if (do_smd) {
      tbl <- gt::tab_spanner(
        tbl,
        label = blank,
        columns = "smd_col",
        id = "spn_smd"
      )
    }

    # Alignment. The Variable column is always left-aligned; numeric
    # columns honor the `align` argument: "decimal" centers
    # uniform-width pre-padded strings (same strategy as
    # table_regression() / table_continuous_lm()); "center" / "right"
    # use gt::cols_align() literally.
    tbl <- gt::cols_align(tbl, align = "left", columns = .CAT_KEY_VARIABLE)
    grp_cols <- as.vector(rbind(grp_id_n, grp_id_pct))
    right_cols <- if (p_value) .CAT_KEY_P else character(0)
    if (show_assoc) {
      right_cols <- c(right_cols, "assoc_col")
    }
    if (do_smd) {
      right_cols <- c(right_cols, "smd_col")
    }
    numeric_cols <- c(grp_cols, right_cols)
    if (identical(align, "decimal") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "center") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "right") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "right", columns = numeric_cols)
    }
    # Left-align the Variable spanner label
    tbl <- gt::tab_style(
      tbl,
      style = gt::cell_text(align = "left"),
      locations = gt::cells_column_spanners(spanners = "spn_variable")
    )

    # APA-style borders ------------------------------------------------
    # gt emits "border-bottom-style: hidden" on the spanner <tr>,
    # which wins in border-collapse:collapse and blocks tab_style().
    # We use opt_css(!important) for full control, plus tab_style()
    # so inline-CSS renderers (as_raw_html) also get the rules.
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

    # 1) Silence every default border.  Setting width to 0 is
    #    critical: gt defaults to 2px, and in border-collapse the
    #    wider border wins regardless of color.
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

    # 2) tab_style rules (work in inline-CSS renderers)
    # Rule 1: top of spanners (full width)
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_spanners()
    )
    # Rule 2: intermediate line below spanners (group columns only)
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = gt::cells_column_labels(columns = grp_cols)
    )
    # Rule 3: below column labels (full width)
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_column_labels()
    )
    # Rule 4: bottom of last body row
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_body(rows = nrow(dat_gt))
    )
    # Light separators between variable blocks (console / tinytable /
    # flextable parity; same style as table_continuous()'s gt branch).
    light_rule <- gt::cell_borders(
      sides = "bottom",
      color = "#cccccc",
      weight = gt::px(0.5)
    )
    for (sr in var_sep_rows) {
      tbl <- gt::tab_style(
        tbl,
        style = light_rule,
        locations = gt::cells_body(rows = sr - 1L)
      )
    }
    # A thin rule above each Total row (`total_row = TRUE`), as the
    # console draws one.
    total_rule <- gt::cell_borders(
      sides = "bottom",
      color = "currentColor",
      weight = gt::px(0.5)
    )
    for (tr in .categorical_total_rows_typed(structured)) {
      tbl <- gt::tab_style(
        tbl,
        style = total_rule,
        locations = gt::cells_body(rows = tr - 1L)
      )
    }

    # 3) opt_css rules (override gt's hidden borders in normal
    #    renderers: RStudio viewer, Quarto, pkgdown)
    # Build CSS selector for group-column <th> elements. These ids carry
    # the `by` level labels, i.e. user data. `.gt_safe_ids()` above has
    # already taken the quote and the backslash out of them; the
    # `.css_escape_string()` here is the second line of that defense,
    # kept because this selector is one edit away from an id that never
    # passed through the sanitizer.
    grp_css_sel <- paste(
      vapply(
        grp_cols,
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
      # Intermediate line: only group columns
      paste0(grp_css_sel, " {"),
      "  border-top: 1px solid currentColor !important;",
      "}",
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
      sep = "\n"
    )
    tbl <- gt::opt_css(tbl, css = apa_css)

    # The same title the five other engines print.
    tbl <- .spicy_gt_apa_title(tbl, .categorical_title(by_note))

    # The note, as the five other routes print it.
    return(.spicy_gt_attach_note(tbl, table_note, decimal_mark = decimal_mark))
  }

  # ---------------- flextable / word ----------------
  build_flextable <- function(df) {
    .spicy_require(
      "flextable",
      sprintf("`output = \"%s\"`", output),
      call = rlang::caller_env()
    )
    df <- pad_decimal_cols(df, marks = TRUE)
    groups <- attr(df, "spicy_cell_groups")
    # Level rows carry the console's indent inside the label cell and
    # the engine indents them again below (`padding.left`). One
    # indentation is the design; two is an artifact of reading a
    # display string as data -- and Word keeps the literal spaces.
    # Keep the engine's indent, which survives every backend, and hand
    # the cell the bare level name (same rule as the gt and tinytable
    # branches).
    id_mod <- .categorical_level_rows_typed(structured)
    # Same light rule the console and tinytable draw between variable
    # blocks, from the same typed geometry.
    var_sep_rows <- .categorical_sep_rows_typed(structured)
    if (length(id_mod)) {
      df[[1L]][id_mod] <- substring(df[[1L]][id_mod], nchar(indent_text) + 1L)
    }
    df <- .apply_minus_sign(df, decimal_mark = decimal_mark)
    # The phantoms as figure spaces in the table, the cells with their
    # marks kept for the Word tab stops (`.spicy_ft_cell_marks()`).
    marked <- df
    attr(marked, "spicy_cell_groups") <- groups
    df[] <- lapply(df, .cell_marks_flat)
    attr(df, "spicy_cell_groups") <- NULL
    ft <- flextable::flextable(df)
    ft <- .spicy_ft_cell_marks(ft, marked, decimal_mark)

    # The labels of one line sit in the bottom row of the header, as in a
    # panel of a stacked table; the top row carries the groups only.
    alone <- !nzchar(bot_header)
    ft_top <- top_header_span
    ft_bot <- bot_header
    ft_bot[alone] <- top_header_span[alone]
    ft_top[alone] <- ""
    map <- data.frame(
      col_keys = names(df),
      top = ft_top,
      bottom = ft_bot,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    ft <- flextable::set_header_df(ft, mapping = map, key = "col_keys")
    ft <- .ft_merge_header_spanners(ft, list(ft_top, ft_bot))

    bd <- spicy_fp_border(color = "black", width = 1)

    ft <- flextable::align(ft, j = 1, part = "all", align = "left")
    # Numeric column alignment honors `align`. For "decimal", cells
    # were pre-padded above by `pad_decimal_cols()`; CENTER the
    # padded strings in the default body font (single-font policy
    # matching table_regression()). For "center" / "right", apply
    # the literal alignment.
    num_j <- 2:ncol(df)
    if (identical(align, "decimal") && length(num_j) > 0L) {
      ft <- flextable::align(
        ft,
        j = num_j,
        part = "body",
        align = "center"
      )
    } else if (identical(align, "center") && length(num_j) > 0L) {
      ft <- flextable::align(
        ft,
        j = num_j,
        part = "body",
        align = "center"
      )
    } else {
      ft <- flextable::align(
        ft,
        j = num_j,
        part = "body",
        align = "right"
      )
    }
    # Center n/% labels and spanner labels in header
    ft <- flextable::align(ft, j = grp_j, part = "header", align = "center")
    # Right-align p and association measure in header (`seq_len()`: the
    # range is empty when no statistic column is left, see tinytable).
    stat_j <- ncol(df) - n_stat_cols_merged + seq_len(n_stat_cols_merged)
    if (length(stat_j)) {
      ft <- flextable::align(ft, j = stat_j, part = "header", align = "right")
    }

    ft <- flextable::hline_top(ft, part = "header", border = bd)
    ft <- flextable::hline(ft, i = 1, j = grp_j, part = "header", border = bd)
    ft <- flextable::hline_bottom(ft, part = "header", border = bd)
    ft <- flextable::hline_bottom(ft, part = "body", border = bd)
    # Light separators between variable blocks (console / tinytable /
    # table_continuous() flextable parity).
    bd_light <- spicy_fp_border(color = "#cccccc", width = 0.5)
    for (sr in var_sep_rows) {
      ft <- flextable::hline(ft, i = sr - 1L, part = "body", border = bd_light)
    }
    # A thin rule above each Total row (`total_row = TRUE`), as the
    # console draws one.
    bd_total <- spicy_fp_border(color = "black", width = 0.5)
    for (tr in .categorical_total_rows_typed(structured)) {
      ft <- flextable::hline(ft, i = tr - 1L, part = "body", border = bd_total)
    }

    if (length(id_mod)) {
      ft <- flextable::padding(
        ft,
        i = id_mod,
        j = 1,
        part = "body",
        padding.left = .SPICY_FT_LEVEL_PAD
      )
    }

    ft <- flextable::autofit(ft)
    # The association-measure gloss belongs to the rendered table as
    # much as to the console: it names which measure each row carries.
    # Same note as the console printer.
    ft <- .spicy_ft_attach_note(ft, table_note)
    class(ft) <- c("spicy_flextable", class(ft))
    ft
  }

  if (output == "flextable") {
    # Same title the console prints, from the same helper -- for a
    # by-table it names the grouping variable, which nothing else in
    # the rendered table states.
    return(.spicy_ft_html_caption(
      .spicy_ft_html_frame(build_flextable(merge_ci_inline(report_wide_char))),
      .categorical_title(by_note)
    ))
  }

  if (output == "word") {
    .check_output_path(word_path, output)
    validate_logical_scalar(word_append, "word_append")
    # The cells on the decimal tab stops of Word (`.spicy_ft_word_tabs()`).
    ft <- .spicy_ft_word_tabs(build_flextable(merge_ci_inline(
      report_wide_char
    )))
    ft <- .spicy_ft_word_caption(ft, .categorical_title(by_note))
    return(.spicy_save_docx(ft, word_path, word_template, word_append))
  }

  # Extend headers with CI columns for data/export formats. The headers
  # are those of the typed view, which states the level of the interval
  # ("95% CI LL"), the console's.
  if (assoc_ci) {
    ci_headers <- c(
      structured$col_meta[[.CAT_KEY_CI_LL]]$display_label,
      structured$col_meta[[.CAT_KEY_CI_UL]]$display_label
    )
    # INSERTED before the SMD header, not appended after it: the CI
    # bounds sit between the measure and the SMD in `report_cols`, so
    # appending would print "SMD" over a CI column and a bound header
    # over the SMD -- headers and body silently out of step. With no
    # SMD column the split is at the end and this is the old append.
    cut_at <- length(top_header_flat) - as.integer(do_smd)
    top_header_flat_ex <- c(
      top_header_flat[seq_len(cut_at)],
      ci_headers,
      top_header_flat[-seq_len(cut_at)]
    )
    bot_header_ex <- c(
      bot_header[seq_len(cut_at)],
      "",
      "",
      bot_header[-seq_len(cut_at)]
    )
  } else {
    top_header_flat_ex <- top_header_flat
    bot_header_ex <- bot_header
  }

  # ---------------- clipboard matrix ----------------
  # Plain text, cell for cell: no decimal padding (the U+2007 pad
  # character of the fixed-width renderers is not whitespace to a
  # parser, so padded numbers paste as text beside unpadded numbers)
  # and no Excel text formulas (`="..."` shows up verbatim in the
  # two other documented paste targets). The p / association / CI
  # cells travel as the strings the console prints.
  clip_body <- report_wide_char
  clip_body$Variable <- make_stronger_indent(
    clip_body$Variable,
    indent_text,
    indent_text_excel_clipboard,
    .categorical_level_rows_typed(structured)
  )

  clip_mat <- rbind(top_header_flat_ex, bot_header_ex, as.matrix(clip_body))

  # ---------------- excel ----------------
  if (output == "excel") {
    .check_output_path(excel_path, output)
    validate_logical_scalar(excel_append, "excel_append")
    .spicy_require("openxlsx2", "`output = \"excel\"`")

    xl <- .spicy_excel_workbook(excel_path, excel_sheet, excel_append)
    wb <- xl$wb
    excel_sheet <- xl$sheet

    # Same title the console prints (it names the grouping variable,
    # which nothing else in the sheet states), then the two header
    # rows two lines below.
    wb <- .spicy_xl_add_data(
      wb,
      x = .categorical_title(by_note),
      start_row = 1
    )
    top_header_row <- 3L
    bot_header_row <- top_header_row + 1L
    first_body_row <- bot_header_row + 1L

    wb <- .spicy_xl_add_data(
      wb,
      x = as.data.frame(t(top_header_flat_ex), stringsAsFactors = FALSE),
      start_row = top_header_row,
      col_names = FALSE
    )
    wb <- .spicy_xl_add_data(
      wb,
      x = as.data.frame(t(bot_header_ex), stringsAsFactors = FALSE),
      start_row = bot_header_row,
      col_names = FALSE
    )

    body_xl <- report_wide_excel
    body_xl$Variable <- make_stronger_indent(
      body_xl$Variable,
      indent_text,
      indent_text_excel_clipboard,
      .categorical_level_rows_typed(structured)
    )
    if (p_value) {
      body_xl$p <- report_wide_char$p
    }
    if (show_assoc) {
      body_xl[[measure_col]] <- report_wide_char[[measure_col]]
    }
    if (show_assoc && assoc_ci) {
      body_xl[[.CAT_KEY_CI_LL]] <- report_wide_char[[.CAT_KEY_CI_LL]]
      body_xl[[.CAT_KEY_CI_UL]] <- report_wide_char[[.CAT_KEY_CI_UL]]
    }
    if (do_smd) {
      body_xl[[.CAT_KEY_SMD]] <- report_wide_char[[.CAT_KEY_SMD]]
    }

    # The empty cells of a variable-header row are not written at all
    # (see .spicy_xl_add_data()): written as "#N/A", they would sit in
    # the middle of the counts and any SUM over the column would
    # inherit the error.
    wb <- .spicy_xl_add_data(
      wb,
      x = body_xl,
      start_row = first_body_row,
      col_names = FALSE,
      row_names = FALSE
    )
    wb <- .cat_xl_mark_undefined(wb, report_wide_char, grp_j, first_body_row)

    nc <- ncol(body_xl)
    last_row <- bot_header_row + nrow(body_xl)
    pct_fmt <- paste0("0.", paste(rep("0", percent_digits), collapse = ""))

    if (add_multilevel_header) {
      for (i in seq_along(group_levels)) {
        c1 <- 2 + (i - 1) * 2
        wb <- openxlsx2::wb_merge_cells(
          wb,
          dims = openxlsx2::wb_dims(rows = top_header_row, cols = c1:(c1 + 1))
        )
      }
    }

    # Header alignment (center, vertically centered)
    wb <- openxlsx2::wb_add_cell_style(
      wb,
      dims = openxlsx2::wb_dims(
        rows = top_header_row:bot_header_row,
        cols = 1:nc
      ),
      horizontal = "center",
      vertical = "center"
    )
    if (nrow(body_xl) > 0) {
      # Body alignment. The Variable column is always left-aligned;
      # numeric columns honor `align`. For "decimal", Excel already
      # aligns decimal points implicitly via right-alignment combined
      # with a uniform numfmt, so the visual result matches the
      # dot-aligned column in print / gt / tinytable.
      num_horiz <- if (identical(align, "center")) "center" else "right"
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = first_body_row:last_row, cols = 1),
        horizontal = "left"
      )
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = first_body_row:last_row, cols = 2:nc),
        horizontal = num_horiz
      )
    }

    # APA borders. IMPORTANT: openxlsx2::wb_add_border() defaults
    # every side to "thin"; explicit NULLs on the unused sides
    # prevent vertical / spurious rules from being painted on
    # every styled cell.
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = top_header_row, cols = 1:nc),
      top_border = "thin",
      bottom_border = NULL,
      left_border = NULL,
      right_border = NULL
    )
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = top_header_row, cols = grp_j),
      bottom_border = "thin",
      top_border = NULL,
      left_border = NULL,
      right_border = NULL
    )
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = bot_header_row, cols = 1:nc),
      bottom_border = "thin",
      top_border = NULL,
      left_border = NULL,
      right_border = NULL
    )
    if (nrow(body_xl) > 0) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = last_row, cols = 1:nc),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
      wb <- .cat_xl_rules_above(
        wb,
        c(
          .categorical_sep_rows_typed(structured),
          .categorical_total_rows_typed(structured)
        ),
        first_body_row,
        nc
      )
    }

    # Number formats for n / % columns
    n_cols <- seq(2, 1 + 2 * length(group_levels), by = 2)
    p_cols <- n_cols + 1

    if (nrow(body_xl) > 0) {
      wb <- openxlsx2::wb_add_numfmt(
        wb,
        dims = openxlsx2::wb_dims(
          rows = first_body_row:last_row,
          cols = n_cols
        ),
        numfmt = .excel_numfmt(0L, NULL, group = .excel_count_group())
      )
      wb <- openxlsx2::wb_add_numfmt(
        wb,
        dims = openxlsx2::wb_dims(
          rows = first_body_row:last_row,
          cols = p_cols
        ),
        numfmt = pct_fmt
      )
    }

    # Every one-number cell a number, the p-value, the measure and its
    # bounds included (`.xl_body()`).
    wb <- .xl_body(
      wb,
      report_wide_char,
      names(report_wide_char),
      structured,
      first_body_row,
      1L,
      decimal_mark,
      old_df = body_xl
    )
    # The note below the table -- the same text, in the same order, as
    # the console footer, with the definitions of the bound columns.
    wb <- .spicy_xl_add_note(
      wb,
      note = table_note_bounds,
      start_row = last_row + 2L
    )
    # Widths from the DISPLAY strings (the char body), not from the
    # raw numerics the sheet stores.
    width_df <- report_wide_char
    width_df$Variable <- body_xl$Variable
    wb <- .spicy_xl_set_widths(
      wb,
      sheet = excel_sheet,
      cells = .spicy_xl_cells(
        width_df,
        headers = list(top_header_flat_ex, bot_header_ex)
      )
    )
    wb <- .xl_ignore_text_numbers(wb, excel_sheet)

    if (.spicy_writes()) {
      openxlsx2::wb_save(wb, excel_path, overwrite = TRUE)
    }
    return(invisible(excel_path))
  }

  # ---------------- clipboard ----------------
  if (output == "clipboard") {
    .spicy_clip_preflight()
    # Same title (it names the grouping variable, which nothing else
    # in the payload states) and same disclosure notes -- what left
    # the table, then which association measure each row carries --
    # as the console, from the same helpers, with the definitions of the
    # bound columns.
    txt <- .clipboard_payload_desc(
      clip_mat,
      clipboard_delim,
      title = .categorical_title(by_note),
      note = table_note_bounds
    )
    if (.spicy_writes()) {
      clipr::write_clip(txt)
    }
    spicy_inform("Categorical table copied to clipboard.")
    return(invisible(txt))
  }
}
