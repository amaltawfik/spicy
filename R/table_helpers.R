# Internal formatting helpers shared across the three `table_*()`
# helpers (`table_continuous()`, `table_continuous_lm()`,
# `table_categorical()`) and their print methods. Kept purely
# string-based so they round-trip arbitrary formatted values
# (`"<.001"`, `"f^2 = 0.18 [0.07, 0.30]"`, integers vs. decimals
# mixed in the same column, etc.) without ever converting to numeric.
#
# Naming convention:
#   * `format_number()`  -> raw numeric -> formatted string
#   * `format_p_value()` -> APA-style p-value with leading-zero strip
#   * `decimal_align_strings()` -> dot-aligned column padding
#   * `ci_bracket_separator()` -> "[LL, UL]" vs "[LL; UL]" choice
#
# These were originally suffixed `_lm` because they lived inside
# `R/table_continuous_lm.R`; once `table_continuous()` and
# `table_categorical()` started reusing them, the suffix became
# misleading. Moved here for clarity.

# Internal: resolve display labels for a set of columns. One contract
# for the descriptive family (`table_categorical()`, `table_continuous()`,
# `table_continuous_lm()`, `table_outcome()` and the two survey twins),
# wherever a variable is named for the reader: rows, the `by` title, every
# mention in the notes. `labels` has passed `.check_labels_arg()`:
#   * FALSE: the column name;
#   * TRUE: the column's `label` attribute (haven, labelled,
#     `label_from_names()`) when it is a non-empty string, else the name;
#   * a named character vector: the named columns take these labels, the
#     others follow the base of `options(spicy.var_labels)` (names when
#     unset);
#   * a `var_labels()` object: the same, on the attribute base whatever
#     the option says (`var_labels()` alone is TRUE).
# Names that match no column are ignored, so one vector can serve every
# table of a project; each table function warns about them first
# (`.warn_unknown_label_names()`). A variable label documents the data
# file; a published table carries the wording the user sets, hence the column
# name by default. Returns an unnamed character vector parallel to `cols`.
# The regression tables apply the same contract to their outcomes and
# terms (`.reg_variable_labels()`).
resolve_variable_labels <- function(data, cols, labels) {
  use_attr <- .labels_attr_base(labels)
  vapply(
    cols,
    function(nm) {
      if (is.character(labels) && nm %in% names(labels)) {
        return(labels[[nm]])
      }
      if (!use_attr) {
        return(nm)
      }
      lab <- attr(data[[nm]], "label", exact = TRUE)
      if (.is_var_label(lab)) lab else nm
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

# Internal: TRUE when `labels` names the variables it leaves out by
# their `label` attribute rather than by their names: `TRUE`, a
# `var_labels()` object whatever the option says, a plain named vector
# when `options(spicy.var_labels)` is TRUE. `labels` has passed
# `.check_labels_arg()`.
.labels_attr_base <- function(labels) {
  if (inherits(labels, "spicy_var_labels")) {
    TRUE
  } else if (is.character(labels)) {
    .var_labels_option()
  } else {
    isTRUE(labels)
  }
}

# Internal: is `lab` a `label` attribute a table can show? Absent, empty,
# or MISSING all fall back to the name. `NA` is a real value of the
# attribute in a partly-labelled import, and `nzchar(NA)` is TRUE, so it
# used to travel into the table's stub as the string "NA".
.is_var_label <- function(lab) {
  is.character(lab) && length(lab) == 1L && !is.na(lab) && nzchar(lab)
}

# Internal: the one validator of `labels`, called at the top of each
# descriptive and regression entry point (and by `var_labels()`) so that
# the error is the same everywhere. TRUE, FALSE and a `var_labels()`
# object typed in the call win over the option, which is therefore
# checked only when it is read: as the argument's default (an invalid
# option arrives here as `labels`, `identical()` catching one that is a
# `var_labels()` object) and as the base of a plain named vector.
.check_labels_arg <- function(labels, call = rlang::caller_env()) {
  logical_form <- isTRUE(labels) || isFALSE(labels)
  explicit <- logical_form || inherits(labels, "spicy_var_labels")
  if (!explicit || identical(labels, getOption("spicy.var_labels"))) {
    .var_labels_option(call)
  }
  if (logical_form) {
    return(invisible(labels))
  }
  nms <- names(labels)
  if (
    is.character(labels) && !is.null(nms) && !anyNA(nms) && all(nzchar(nms))
  ) {
    return(invisible(labels))
  }
  spicy_abort(
    c(
      "`labels` must be TRUE, FALSE, a named character vector, or `var_labels()`.",
      "x" = if (is.character(labels)) {
        "Unnamed (positional) `labels` vectors are no longer accepted."
      } else if (is.null(labels)) {
        "`labels = NULL` is no longer accepted."
      },
      "i" = .LABELS_ARG_HINT,
      "i" = "Name the values by column: `labels = c(smoking = \"Current smoker\")`.",
      "i" = "`var_labels(smoking = \"Current smoker\")` keeps the `label` attribute of the other columns."
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# Internal: `options(spicy.var_labels)`, the default of `labels` and the
# base of its named form. Unset (or NULL) reads FALSE; anything but TRUE
# or FALSE is the error of `.check_labels_arg()`, naming the option.
.var_labels_option <- function(call = rlang::caller_env()) {
  opt <- getOption("spicy.var_labels", FALSE)
  if (!isTRUE(opt) && !isFALSE(opt)) {
    spicy_abort(
      c(
        "`options(spicy.var_labels)` must be TRUE or FALSE.",
        "i" = .LABELS_ARG_HINT
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  isTRUE(opt)
}

.LABELS_ARG_HINT <- "`TRUE` shows each column's `label` attribute, `FALSE` its name."

# Internal: the one validator of `note_labels`, called beside the one of
# `labels` in each table function so that the error is the same
# everywhere. `note_labels` takes the form `labels` takes for a vector of
# labels: a named character vector, a `var_labels()` object reading as
# one. `NULL` leaves every variable the label `labels` gives it, so
# `TRUE`, `FALSE` and the option have nothing to say here. A label is a
# string, never NA, which a note would print as "NA".
.check_note_labels_arg <- function(note_labels, call = rlang::caller_env()) {
  if (is.null(note_labels)) {
    return(invisible(NULL))
  }
  nms <- names(note_labels)
  named <- is.character(note_labels) &&
    !is.null(nms) &&
    !anyNA(nms) &&
    all(nzchar(nms))
  if (named && !anyNA(note_labels)) {
    return(invisible(note_labels))
  }
  spicy_abort(
    c(
      "`note_labels` must be NULL or a named character vector.",
      "x" = if (named) {
        "Every label must be a string, not NA."
      } else if (is.character(note_labels)) {
        "Every label must be named by its column."
      },
      "i" = "Name the labels by column: `note_labels = c(sex = \"sex at birth\")`.",
      "i" = "A variable it does not name keeps the label `labels` gives it."
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# Internal: the one policy for a name that matches nothing in the table,
# in the arguments named by variable: `labels`, `note_labels`, the named
# `digits`, the named list of `show_columns` (decision 14 of
# dev/decisions/2026-10-20-family-coherence.md). A classed warning,
# `spicy_unknown_name`, names the argument and the names, and the call
# goes on without them: one vector can still serve every table of a
# project, and a typo no longer passes in silence. `given` are the names
# the argument holds, `known` what they can name in this table. A name
# given twice is the error of each argument's own validator. `hint`, a
# last line, lists the names a regression table builds from its models,
# which the reader does not type and may not know.
.warn_unknown_names <- function(arg, given, known, hint = NULL) {
  unknown <- unique(setdiff(given, known))
  if (!length(unknown)) {
    return(invisible(character(0)))
  }
  one <- length(unknown) == 1L
  spicy_warn(
    c(
      sprintf(
        "`%s` has %s that %s nothing in the table: %s.",
        arg,
        if (one) "a name" else sprintf("%d names", length(unknown)),
        if (one) "matches" else "match",
        paste(.quote_val(unknown), collapse = ", ")
      ),
      "i" = paste(
        if (one) "It is ignored." else "They are ignored.",
        "Check the spelling, or wrap the call in `suppressWarnings()` when one vector serves several tables."
      ),
      if (!is.null(hint)) c("i" = hint)
    ),
    class = "spicy_unknown_name"
  )
  invisible(unknown)
}

# Internal: `labels` and `note_labels` checked against `cols`, what they
# can name in the table (`.warn_unknown_names()`): the variables of a
# descriptive table, the outcomes, terms and coefficients of a regression
# table. TRUE and FALSE name nothing.
.warn_unknown_label_names <- function(cols, labels, note_labels, hint = NULL) {
  if (is.character(labels)) {
    .warn_unknown_names("labels", names(labels), cols, hint)
  }
  if (length(note_labels)) {
    .warn_unknown_names("note_labels", names(note_labels), cols, hint)
  }
  invisible(NULL)
}

# Internal: the label each column of `cols` takes in the apparatus of a
# table, the sentences of its note and its title: the one `note_labels`
# gives it, else `shown`, the one `labels` gives it (parallel to `cols`).
# A name that matches no column is left out, after the warning of
# `.warn_unknown_label_names()`.
.note_labels_of <- function(cols, shown, note_labels) {
  out <- unname(shown)
  if (length(note_labels) && length(cols)) {
    given <- unclass(note_labels)
    hit <- cols %in% names(given)
    out[hit] <- unname(given[cols[hit]])
  }
  out
}

# Internal: how the note names the weights column, or the cluster column,
# under the same labels as the variables of the table. NULL when it is no
# column.
.weights_note_label <- function(weights_name, data, labels, note_labels) {
  if (is.null(weights_name)) {
    return(NULL)
  }
  shown <- resolve_variable_labels(data, weights_name, labels)
  .note_labels_of(weights_name, shown, note_labels)
}

# Internal: refuse a note label another variable of the table shows,
# under the policy of the labels a table generates (ADR
# dev/decisions/2026-10-20-generated-label-collisions.md): a note naming
# two variables alike, or a title naming a variable by the label another
# one shows in the rows, cannot be read. `cols` are the variables of the
# table, `shown` the label each displays (`labels`), `noted` the label
# each takes in the apparatus (`.note_labels_of()`). Only a label
# `note_labels` gives is checked: two variables `labels` names alike keep
# that label, as they always have.
.check_note_label_collisions <- function(
  cols,
  shown,
  noted,
  note_labels,
  call = rlang::caller_env()
) {
  if (!length(note_labels)) {
    return(invisible(NULL))
  }
  for (i in which(cols %in% names(note_labels))) {
    others <- setdiff(seq_along(cols), i)
    in_rows <- others[shown[others] == noted[[i]]]
    in_notes <- others[noted[others] == noted[[i]]]
    clash <- c(in_rows, in_notes)
    if (!length(clash)) {
      next
    }
    w <- clash[[1L]]
    spicy_abort(
      c(
        sprintf(
          "The note label %s of `%s` is also the label of `%s`.",
          .quote_val(noted[[i]]),
          cols[[i]],
          cols[[w]]
        ),
        "i" = sprintf(
          "Choose another label for `%s` in `note_labels`, or another label for `%s` in `%s`.",
          cols[[i]],
          cols[[w]],
          if (w %in% in_rows) "labels" else "note_labels"
        )
      ),
      class = c("spicy_label_collision", "spicy_invalid_input"),
      call = call
    )
  }
  invisible(NULL)
}

# Internal: a missing-values ledger (counts named by column) re-keyed by
# the label each variable shows in the table's rows, so that the
# "Missing values removed: ..." note names a row the reader can find.
# `labels` is named by column; a column without an entry keeps its name.
.label_counts <- function(counts, labels) {
  if (length(counts) == 0L) {
    return(counts)
  }
  shown <- unname(labels[names(counts)])
  keep <- is.na(shown)
  shown[keep] <- names(counts)[keep]
  names(counts) <- shown
  counts
}

# Internal: the counts of the grouping variables appended to a
# missing-values ledger, after the variables, so that the note lists
# every variable that lost values in one sentence ("Missing values
# removed: 3 for score, 2 for sex.").`labels` names each grouping variable
# as the table names it, and is read only when a count is positive; a
# count of 0 drops its entry. By position: two blocks of
# `table_outcome()` may share a label.
.with_group_counts <- function(counts, labels, n) {
  keep <- n > 0L
  if (!any(keep)) {
    return(counts)
  }
  c(counts, stats::setNames(n[keep], labels[keep]))
}

# Internal: join the variable names or labels that a note lists, as in
# "Missing values removed: 2 for sex, 1 for education." or "Pearson
# chi-squared test (sex, education)". The items take a comma unless one
# of them contains a comma ("Internet, websites or apps"): the items of
# that list then take a semicolon, so the reader can still tell where
# each one ends (Chicago Manual of Style 6.60). Both separators come from
# the registry, which gives the French semicolon its no-break space.
# `str = .spicy_str_en` keeps them English, for a sentence that stays so.
.join_note_vars <- function(items, str = spicy_str) {
  key <- if (any(grepl(",", items, fixed = TRUE))) {
    "note_list_sep_semicolon"
  } else {
    "note_list_sep_comma"
  }
  paste(items, collapse = str(key))
}

# Internal: the sample-size sentence, the first sentence of the general
# note of `table_categorical()`, `table_continuous()`, `table_outcome()`
# and `table_continuous_lm()` (dev/decisions/2026-10-28-note-effectif.md,
# decision (c) for the last three): "N = 159." or, with `groups`, "N =
# 159: Women (n = 80), Men (n = 79).". `n` is the number of rows the table
# describes; `groups`, the rows of each group named by the label the
# table shows it under, in table order, N then being their sum. Rows,
# never weights: under `weighted` the sentence says N is unweighted.
# Integers, written as the counts of the tables, with no thousands
# separator. Each table counts its own rows; this helper only words them.
#
# The place of the sample size (`spicy_style(sample_size = )`) is read
# here: NULL under "none"; under "header", a table whose group headers
# carry their n (`in_header = TRUE`, see `.sample_size_header_n()`) keeps
# "N = 159." without the list of groups. A table whose groups are rows
# passes no `in_header` and keeps the list.
.sample_size_sentence <- function(
  n = NULL,
  groups = NULL,
  weighted = FALSE,
  in_header = FALSE
) {
  place <- .sample_size_place()
  if (identical(place, "none")) {
    return(NULL)
  }
  fmt <- .fmt_sample_size
  if (!is.null(groups) && isTRUE(in_header) && identical(place, "header")) {
    n <- sum(groups)
    groups <- NULL
  }
  if (is.null(groups)) {
    return(spicy_fmt(
      if (weighted) "note_sample_size_unweighted" else "note_sample_size",
      fmt(n)
    ))
  }
  spicy_fmt(
    if (weighted) {
      "note_sample_size_groups_unweighted"
    } else {
      "note_sample_size_groups"
    },
    fmt(sum(groups)),
    .join_note_vars(spicy_fmt(
      "note_sample_size_group_item",
      names(groups),
      fmt(unname(groups))
    ))
  )
}

# Internal: a count of the sample-size sentence or of a header.
.fmt_sample_size <- function(x) .fmt_count(x)

# Internal: THE formatter of a count -- a frequency, a cell of a
# cross-tabulation, an n, a weighted count, a number of events or of
# groups, the N of a note or a header. Fixed notation at every size:
# `format_number()` turns to scientific notation from 1e7 on, and a
# weighted national count of 250000000 printed "2e+08". `digits` is 0
# for a count; a weighted count shown with decimals passes its own. The
# integer part takes the thousands separator of
# `spicy_style(big_mark = )`, none by default. NA gives `na`. Degrees of
# freedom, estimates and fit statistics other than counts never come
# here.
.fmt_count <- function(x, digits = 0L, decimal_mark = ".", na = "") {
  out <- rep(na, length(x))
  ok <- !is.na(x)
  if (any(ok)) {
    out[ok] <- formatC(
      as.double(x[ok]),
      format = "f",
      digits = digits,
      decimal.mark = decimal_mark,
      big.mark = .style_big_mark() %||% ""
    )
  }
  out
}

# Internal: the number of thousands separators in each cell that is a
# number written by `.fmt_count()` with one ("1,234,567" holds two), 0
# elsewhere -- an interval "[0.1, 0.2]" or a label holds none. The
# decimal padders count them apart from the digits, so a shorter count
# is padded with a space of the separator's width where it has none.
.big_marks_in <- function(x, decimal_mark = ".") {
  out <- integer(length(x))
  bm <- .style_big_mark()
  if (is.null(bm)) {
    return(out)
  }
  for (i in which(!is.na(x) & grepl(bm, x, fixed = TRUE))) {
    int <- strsplit(sub("^[+-]", "", x[[i]]), decimal_mark, fixed = TRUE)
    parts <- strsplit(int[[1L]][1L], bm, fixed = TRUE)[[1L]]
    if (
      length(parts) > 1L &&
        grepl("^[0-9]{1,3}$", parts[1L]) &&
        all(grepl("^[0-9]{3}$", parts[-1L]))
    ) {
      out[[i]] <- length(parts) - 1L
    }
  }
  out
}

# Internal: the padding that stands in for a missing thousands
# separator. A monospace pad (the console's space) is the pad itself; a
# figure-space pad takes the separator when it is a space of its own
# (narrow no-break, thin, no-break, plain), else the punctuation space
# U+2008, as wide as a comma or a point.
.big_mark_pad <- function(pad_char) {
  bm <- .style_big_mark()
  if (is.null(bm) || identical(pad_char, " ")) {
    return(pad_char)
  }
  spaces <- intToUtf8(c(0x202FL, 0x2009L, 0x00A0L, 0x0020L), multiple = TRUE)
  if (bm %in% spaces) bm else intToUtf8(0x2008L)
}

# Internal: where the tables put the sample size, the lever
# `spicy_style(sample_size = )`: "note" (the default), "header" or "none".
.sample_size_place <- function() {
  .style_fmt()$sample_size %||% "note"
}

# Internal: the n of each group a table heads its columns with under
# `spicy_style(sample_size = "header")`, or NULL. `groups` holds the rows
# of each group as the sample-size sentence counts them, named by the
# key of the group; `margin`, the key of a Total column, which heads the
# whole N. NULL under the other places, and for a table with no groups.
# The table stores the result (`attr(, "header_n")`) so that a print
# outside the call heads its columns the same way.
.sample_size_header_n <- function(groups, margin = NULL) {
  if (!identical(.sample_size_place(), "header") || !length(groups)) {
    return(NULL)
  }
  out <- as.integer(round(groups))
  names(out) <- names(groups)
  if (length(margin) == 1L && !is.na(margin)) {
    out <- c(out, stats::setNames(as.integer(round(sum(groups))), margin))
  }
  out
}

# Internal: the header of a group column under
# `spicy_style(sample_size = "header")`, "Female (n = 620)", in the words
# of the group of the sample-size sentence. `sizes` is the `header_n` of
# the table, named by group key and matched by position, since a level of
# `by` can be the empty string; a key it does not hold, or no `sizes`,
# leaves the label as it is. The spaces of "(n = 620)" are no-break
# spaces: a narrow column wraps the header between the label and its n,
# never inside the n ("Central (n" over "= 245)" in Typst).
.sample_size_header_label <- function(label, key, sizes = NULL) {
  if (is.null(sizes)) {
    return(label)
  }
  i <- match(key, names(sizes))
  if (is.na(i)) {
    return(label)
  }
  n <- spicy_fmt(
    "note_sample_size_group_item",
    "",
    .fmt_sample_size(sizes[[i]])
  )
  lead <- sub("^(\\s*).*$", "\\1", n)
  rest <- gsub(" ", "\u00A0", substring(n, nchar(lead) + 1L), fixed = TRUE)
  paste0(label, lead, rest)
}

# Internal: the rows a weighted table keeps, for the sample-size sentence:
# those with a weight that is not missing and not zero, as `nobs()` counts
# the rows of a weighted fit. A zero weight carries no copy of its row, so
# the row is in no statistic and in no n. Every row without weights.
.weighted_rows_in <- function(w, n_rows) {
  if (is.null(w)) {
    return(rep(TRUE, n_rows))
  }
  !is.na(w) & w > 0
}

# Internal: the rows of each group of a table, for the sample-size
# sentence (`.sample_size_sentence()`), named by group. `g` is the group
# of each row as the table shows it (NA for a row in no group), `levels`
# the groups in table order, a declared level nobody holds included (it
# counts 0), and `rows` the rows the table keeps (FALSE for a row a
# missing weight takes out of it).
.group_row_counts <- function(g, levels, rows = rep(TRUE, length(g))) {
  g <- as.character(g)
  levels <- as.character(levels)
  stats::setNames(
    vapply(
      levels,
      function(lev) sum(rows & !is.na(g) & g == lev),
      integer(1),
      USE.NAMES = FALSE
    ),
    levels
  )
}

# Internal: format a single numeric (or vector) with `formatC()` and
# the configured decimal mark. NA -> "" so blank cells render
# cleanly. Vectorized by recursion -- the per-element branch is the
# common case in the print methods.
#
# Auto-switch to scientific notation when the magnitude is too
# extreme for a fixed-decimal display to be readable:
#   * |x| >= 1e+7         : scientific (e.g., exp(intercept) for a
#                           sparse logistic regression can hit 1e+11+;
#                           even moderate log-odds like 12 gives ~1.6e+5
#                           which fits, but exp(20) = 4.85e+8 needs sci)
#   * |x| <  1e-4 (and !=0): scientific (e.g., very small probabilities
#                           or near-zero ORs after exp())
# Below those thresholds the conventional fixed-decimal rendering
# preserves table readability and decimal alignment. Matches the
# convention used by parameters / modelsummary / Stata, which all
# auto-switch around the same magnitudes.
#
# A value that shows as zero at the precision asked shows no sign
# (`.unsign_zero()`): -0.002 at two decimals is "0.00". An interval bound
# keeps it (`signed_zero = TRUE`), because there the sign says on which
# side of zero the bound falls.
format_number <- function(
  x,
  digits = 2L,
  decimal_mark = ".",
  signed_zero = FALSE
) {
  if (length(x) > 1L) {
    return(vapply(
      x,
      format_number,
      character(1),
      digits = digits,
      decimal_mark = decimal_mark,
      signed_zero = signed_zero
    ))
  }
  if (is.na(x)) {
    return("")
  }
  abs_x <- abs(x)
  # Switch to scientific notation only for HUGE values (>= 1e+7) where
  # fixed-decimal would produce unreadable 10+ digit integers. For
  # small values, the requested `digits` is the user's precision
  # contract: if a value rounds to "0.00" at digits = 2, it should
  # display as "0.00" (not "1.63e-03") -- this matches Stata's
  # behavior and is the only way to keep decimal-alignment stable
  # in standard cases. Users who want sub-precision values visible
  # can request more `digits`.
  use_scientific <- is.finite(x) && x != 0 && abs_x >= 1e+7
  # `decimal.mark` pinned: `formatC()` reads `options(OutDec)`
  # otherwise, and a session set to `OutDec = ","` then beat a typed
  # `decimal_mark = "."` -- the substitution below is a no-op under a
  # point, so the comma survived all the way to the cell, and the
  # leading-zero strip (which looks for the mark it was told) stopped
  # firing with it. This function is the package's MAIN producer of a
  # rendered number, and the one every family's cells go through; a
  # handful of local producers (the `table_categorical` /
  # `table_continuous` formatters, the significant-digit columns, the
  # `assoc` prints, `format_signed()`) pin `decimal.mark` the same way
  # for the same reason. Wherever it is written, the mark is the
  # argument's, never the session's.
  if (use_scientific) {
    # `formatC(format = "e")` gives "1.75e+11" with `digits` mantissa
    # decimals. Honor the user's `digits` (2 by default).
    out <- formatC(x, digits = digits, format = "e", decimal.mark = ".")
  } else {
    out <- formatC(x, digits = digits, format = "f", decimal.mark = ".")
  }
  if (!signed_zero) {
    out <- .unsign_zero(out)
  }
  if (!identical(decimal_mark, ".")) {
    out <- chartr(".", decimal_mark, out)
  }
  if (!use_scientific) {
    out <- .group_digits(out)
  }
  out
}

# Internal: the thousands separator of `spicy_style(big_mark = )` put
# into a rendered number whose integer part has four digits or more,
# "10283.5" giving "10,283.5"; the decimals are never grouped. Called on
# the text a formatter has finished, its decimal mark in place, so that
# a separator can be the point of a comma table. The formatters of a
# displayed number end here, except those of the degrees of freedom, the
# p-values, and the codes and positions of `code_book()` and
# `varlist()`; a year is grouped when it is a statistic (the maximum of a
# variable of years), never when it is a label. NULL by default: the
# text comes back as it was.
.group_digits <- function(s) {
  bm <- .style_big_mark()
  if (is.null(bm) || !length(s)) {
    return(s)
  }
  rx <- "^([-+\u2212]?)([0-9]{4,})(.*)$"
  hit <- !is.na(s) & grepl(rx, s, perl = TRUE)
  if (!any(hit)) {
    return(s)
  }
  int <- sub(rx, "\\2", s[hit], perl = TRUE)
  int <- gsub(
    "(?<=[0-9])(?=(?:[0-9]{3})+$)",
    gsub("\\", "\\\\", bm, fixed = TRUE),
    int,
    perl = TRUE
  )
  s[hit] <- paste0(
    sub(rx, "\\1", s[hit], perl = TRUE),
    int,
    sub(rx, "\\3", s[hit], perl = TRUE)
  )
  s
}

# Internal: the minus sign of a number whose every displayed digit is
# zero, taken off ("-0.00" becomes "0.00", "-.00" becomes ".00"). The
# one rule of every cell formatter of the package: no cell shows a
# signed zero, except an interval bound, whose caller does not call this.
# Read on the ASCII text a formatter writes, before any minus becomes
# U+2212; the decimal mark may already be in place.
.unsign_zero <- function(s) {
  zero <- !is.na(s) & grepl("^-[^1-9]*0[^1-9]*$", s)
  s[zero] <- substring(s[zero], 2L)
  s
}

# The sprintf() twin, for the FOOTER SENTENCES that migrated off
# literal sprintf("%.Nf") forms. Their contract is byte-identity with
# the form they replaced, at every magnitude and for every input --
# and format_number() breaks it twice: it switches to scientific at
# abs(x) >= 1e+7 (a flexsurvreg scale on a seconds axis is a real
# case: "scale = 61060822.37" must not become "scale = 6.11e+07"),
# and it renders NA as "" (a footer must say "shape = NA", never a
# dangling "shape = ,"). Fixed decimals always, non-finites spelled
# the way sprintf spelled them, the mark pinned like everywhere else.
.footer_num <- function(x, digits = 2L, decimal_mark = ".") {
  out <- formatC(x, digits = digits, format = "f", decimal.mark = decimal_mark)
  # `formatC()` pads a non-finite to `" NA"`; sprintf printed `"NA"`.
  bad <- !is.finite(x)
  if (any(bad)) {
    out[bad] <- trimws(out[bad])
  }
  .group_digits(out)
}

# Internal: the shared *p*-value formatter. `digits` controls both
# the displayed precision AND the small-`p` threshold: with
# `digits = 3` the rendering is `.045` for ordinary p and `<.001`
# below threshold; `digits = 4` gives `.0451` and `<.0001`. The
# configured `decimal_mark` is honored, and it also decides the
# leading zero: dropped under a point (the APA form spicy defaults
# to), kept under a comma (`0,045`, the only form the SI brochure
# admits). NA -> "".
#
# A journal style (`R/spicy_style.R`) may override three of those
# choices for the duration of a table call: how many decimals this
# p-value gets (banded, or by significant figures), where the "<"
# floor sits, and whether the leading zero is kept. With no style
# active every hook returns the value computed here, so the output
# is byte-identical to the pre-style formatter.
#
# `leading_zero` settles the third question outright for a caller that
# wants no part of either rule -- `cross_tab()`, whose only typographic
# lever is `decimal_mark`, states its own guarantee here. `NULL` (the
# default) asks the style and then the mark, which is what every other
# caller does.
format_p_value <- function(
  p,
  decimal_mark = ".",
  digits = 3L,
  leading_zero = NULL
) {
  if (is.na(p)) {
    return("")
  }
  digits <- as.integer(digits)
  if (!is.finite(digits) || digits < 1L) {
    digits <- 3L
  }
  threshold <- .style_p_floor(digits)
  keep_zero <- if (is.null(leading_zero)) {
    .style_p_leading_zero(decimal_mark)
  } else {
    isTRUE(leading_zero)
  }
  if (p < threshold) {
    # "<.001" for digits=3, "<.0001" for digits=4, "<.01" for digits=2
    return(paste0(
      "<",
      .strip_leading_zero(
        .format_p_floor(threshold, decimal_mark),
        decimal_mark,
        keep_zero
      )
    ))
  }
  out <- format_number(p, .style_p_decimals(p, digits), decimal_mark)
  .strip_leading_zero(out, decimal_mark, keep_zero)
}

# Internal: render the "<" floor of a p-value at exactly the precision
# the floor itself has -- 0.001 -> "0.001", 0.0001 -> "0.0001",
# 0.05 -> "0.05" -- so a style-set floor is never shown rounded.
.format_p_floor <- function(threshold, decimal_mark) {
  nd <- 0L
  while (nd < 15L && !isTRUE(all.equal(round(threshold, nd), threshold))) {
    nd <- nd + 1L
  }
  format_number(threshold, nd, decimal_mark)
}

# Internal: put a plain rendered number under the table's decimal
# mark. For the quantities that reach a note through `sprintf("%s")`
# rather than `format_number()` -- a `round()`ed value whose English
# rendering is `as.character()`'s and must not move by a byte. Under
# `"."` this IS `as.character()`.
.mark_decimal <- function(x, decimal_mark) {
  out <- as.character(x)
  # `as.character()` on a double reads `options(OutDec)` too, so a
  # session set to "," handed back "2,84" for a note that asked for a
  # point. Normalize to the dot this function is written against; under
  # the default OutDec the substitution never fires and this IS
  # `as.character()`, to the byte.
  od <- getOption("OutDec", ".")
  if (is.character(od) && length(od) == 1L && nchar(od) == 1L && od != ".") {
    out <- chartr(od, ".", out)
  }
  if (identical(decimal_mark, ".")) {
    return(out)
  }
  chartr(".", decimal_mark, out)
}

# Internal: drop the leading zero of a decimal fraction ("0.03" ->
# ".03", "-0.03" -> "-.03") unless `keep` says to keep it. Works with
# any single-character decimal mark.
.strip_leading_zero <- function(x, decimal_mark, keep = FALSE) {
  if (isTRUE(keep)) {
    return(x)
  }
  dm <- gsub("([.^$*+?()\\[\\]{}|\\\\])", "\\\\\\1", decimal_mark, perl = TRUE)
  sub(paste0("^(-?)0(?=", dm, ")"), "\\1", x, perl = TRUE)
}

# Internal: decimal-point alignment for a vector of formatted numeric
# strings. Pads each value with leading and trailing spaces so that
# the (first) decimal mark falls at the same horizontal position
# across the column. This is the standard scientific-publication
# convention (SPSS, SAS, LaTeX siunitx, gt::cols_align_decimal()).
#
# Algorithm:
#   * For each non-blank value, locate the first occurrence of
#     `decimal_mark` and split into (chars-before, chars-after).
#   * Values with no decimal mark (integers) are treated as having an
#     implicit dot at the end and contribute their full width to the
#     "before" max and 0 to the "after" max.
#   * Pad each value so that all values share the same total width
#     and their dots line up vertically.
#   * Blank / NA cells are returned as a string of spaces of that
#     same total width, so the column stays clean when rendered.
#
# The function is purely string-based and never converts to numeric,
# Internal: safe display-width measurement for table padding.
# `nchar(x, type = "width")` returns NA on locales without
# `EastAsianWidth.txt` resolution (e.g., raw POSIX or some
# Windows non-UTF-8 setups); we fall back to `nchar(x)` (byte/
# character count) so downstream `strrep()` never receives a
# non-finite repeat count.
safe_glyph_width <- function(x) {
  w <- nchar(x, type = "width")
  if (any(is.na(w)) || any(w < 1L)) {
    bad <- is.na(w) | w < 1L
    w[bad] <- nchar(x[bad])
  }
  w
}


# The units of an integer, as a regular expression: its digits, with the
# thousands separator of the style in force between groups of three
# ("14,691", "14 691"; `.style_big_mark()`), and no separator without
# one, so that "[58,106]" is two numbers.
.int_run <- function() {
  bm <- .style_big_mark()
  if (is.null(bm) || !nzchar(bm)) {
    return("[0-9]+")
  }
  paste0("[0-9]+(", .escape_regex(bm), "[0-9]{3})*")
}

# The cells that end with their significance marker and hold no decimal
# mark: an integer with its stars, "147***" or "-130a" (`digits = 0` with
# `stars`). `stars` is the marker of each cell (`struct$stars$markers`,
# "" for none), NULL when the table has none. The console
# (`decimal_align_strings()`) and the engines (`.pad_decimal_cells()`)
# read these cells alike: the marker counts after the units, as the
# decimals of a number, so that its units fall under those of the other
# cells, whatever the marker (signs, letters, a digit).
.star_marked <- function(x, stars, decimal_mark = ".") {
  if (is.null(stars)) {
    return(logical(length(x)))
  }
  stars[is.na(stars)] <- ""
  out <- !is.na(x) &
    nzchar(stars) &
    endsWith(x, stars) &
    nchar(x) > nchar(stars) &
    !grepl(decimal_mark, x, fixed = TRUE)
  out & !is.na(out)
}

# so it is robust to formats like "<.001", "f^2 = 0.18 [0.07, 0.30]",
# and any decimal_mark.
#
# Non-decimal cells (en-dash, "NA", "N/A", etc.) are positioned so
# the glyph centers on the decimal-mark column. For a single-char
# glyph this lines the en-dash up exactly with the `.` of the other
# rows. APA Manual 7 Section 7.13 (pp. 202-203) puts a dash in a cell
# whose data were not obtained ("insert a dash in that cell"); centering
# it on the decimal mark follows Stata `esttab`, `modelsummary`, and
# Hochuli typography guidelines. Multi-char placeholders are centered around the
# decimal-mark position with bias-left for even widths.
decimal_align_strings <- function(
  values,
  decimal_mark = ".",
  pad_char = " ",
  df_suffix = FALSE,
  split_number = NULL,
  stars = NULL
) {
  if (length(values) == 0L) {
    return(character(0))
  }
  values <- as.character(values)
  values[is.na(values)] <- ""

  is_blank <- !nzchar(trimws(values))
  if (all(is_blank)) {
    return(values)
  }

  # `pad_char` controls the padding character used to make every
  # string in a column share the same width with the decimal mark at
  # the same internal position. Defaults to ASCII space U+0020 for
  # ASCII / clipboard / data.frame output (`trimws()` strips it
  # naturally). HTML / Word renderers (`gt`, `tinytable`,
  # `flextable`, `word`) should pass `"\u2007"` (FIGURE SPACE,
  # digit-width): HTML collapses runs of ASCII space and markdown
  # table cells strip leading / trailing ASCII whitespace, which
  # silently undoes the padding; U+2007 is preserved by both HTML
  # and markdown parsers and is the same convention used by
  # `.pad_for_decimal_align()` in `table_regression()`.

  # `df_suffix` (the regression tables): a test cell carries its df after
  # the number, "12 (1, 29)". The mark is looked for before them, and
  # they count on the right, their space in the place of the mark.
  core <- if (isTRUE(df_suffix)) sub(" \\([^()]*\\)$", "", values) else values
  # An integer with its stars in a regression table ("147***", `digits =
  # 0`): the stars count after the units, as the decimals of a number do.
  # `stars` (the regression tables) gives the marker of each cell, which
  # comes off as it is (`.star_marked()`); without it no cell is starred.
  starred <- .star_marked(core, stars, decimal_mark)
  core[starred] <- substr(
    core[starred],
    1L,
    nchar(core[starred]) - nchar(stars[starred])
  )
  # `split_number` (the statistics set under their estimate, `se_layout` /
  # `ci_layout = "below"`): a marked cell with no decimal mark, "(36)" or
  # "[-204, -58]", ends its integer part with its first number, and the
  # sign after it takes the place of the mark, so that its units fall
  # under those of the estimate. NULL (the default) splits no cell.
  split <- logical(length(values))
  if (!is.null(split_number)) {
    split <- split_number &
      !grepl(decimal_mark, values, fixed = TRUE) &
      grepl("[0-9]", values)
    m <- regexpr(paste0("^[^0-9]*", .int_run()), values[split])
    core[split] <- regmatches(values[split], m)
  }
  sfx <- nchar(values) - nchar(core)
  dot_pos <- regexpr(decimal_mark, core, fixed = TRUE)
  has_dot <- dot_pos != -1L

  before <- ifelse(
    is_blank,
    NA_integer_,
    ifelse(has_dot, dot_pos - 1L, nchar(core))
  )
  # The thousands separators of the counts (`spicy_style(big_mark = )`)
  # are counted apart from the digits: a shorter count is padded with a
  # space of their width where it has none. All zero by default.
  marks <- .big_marks_in(core, decimal_mark)
  mark_pad <- .big_mark_pad(pad_char)
  max_marks <- max(marks[!is_blank], 0L)
  before <- before - marks
  pad_left <- function(i) {
    paste0(
      strrep(pad_char, max_before - before[i]),
      strrep(mark_pad, max_marks - marks[i])
    )
  }
  after <- ifelse(
    is_blank,
    NA_integer_,
    ifelse(has_dot, nchar(values) - dot_pos, pmax(sfx - 1L, 0L))
  )

  max_before <- max(before, na.rm = TRUE)
  max_after <- max(after, na.rm = TRUE)
  total_width <- max_before + ifelse(max_after > 0L, 1L + max_after, 0L)

  vapply(
    seq_along(values),
    function(i) {
      if (is_blank[i]) {
        return(paste0(
          strrep(pad_char, total_width),
          strrep(mark_pad, max_marks)
        ))
      }
      v <- values[i]
      if (has_dot[i]) {
        pad_r <- strrep(pad_char, max_after - after[i])
        return(paste0(pad_left(i), v, pad_r))
      }
      if (max_after == 0L) {
        # Pure integer column (no decimals anywhere) -- left-pad to
        # right-align the value, no decimal mark to align against. A split
        # cell ("(36)") or a one-sign marker ("82a") puts its last sign
        # past the units; the others take a space there.
        past <- split | starred
        if (any(past)) {
          return(paste0(
            pad_left(i),
            v,
            strrep(pad_char, max(0L, max(sfx[past]) - sfx[i]))
          ))
        }
        return(paste0(pad_left(i), v))
      }
      # Non-decimal cell in a column that has decimals elsewhere.
      # Two sub-cases:
      #   (a) Integer-like value (e.g., "32" for sample size, "-5"
      #       for a negative count) -- right-align with the
      #       integer parts of the decimal rows so its rightmost
      #       digit lines up with their last integer digit.
      #   (b) Non-numeric placeholder (en-dash, "NA", "N/A") --
      #       center the glyph on the decimal-mark column
      #       position so it visually replaces the `.` of the
      #       absent value. Stata esttab / modelsummary convention
      #       (APA Manual 7 Section 7.13 gives the dash itself).
      if (
        grepl("^-?[0-9]+$", core[i]) || marks[i] > 0L || split[i] || starred[i]
      ) {
        pad_r <- strrep(pad_char, 1L + max_after - sfx[i])
        return(paste0(pad_left(i), v, pad_r))
      }
      g <- safe_glyph_width(v)
      pad_l <- max(0L, max_before - (g - 1L) %/% 2L)
      pad_r <- max(0L, max_after - (g %/% 2L))
      paste0(
        strrep(pad_char, pad_l),
        strrep(mark_pad, max_marks),
        v,
        strrep(pad_char, pad_r)
      )
    },
    character(1)
  )
}

# Internal: list-separator inside the bracketed effect-size CI
# notation used to display `[LL, UL]` bounds. When `decimal_mark =
# ","`, the values themselves contain commas (`"0,18"`) and a comma
# list-separator would be ambiguous (`"0,18 [0,07, 0,30]"`); the
# European convention is to switch to a semicolon in that case
# (`"0,18 [0,07; 0,30]"`).
ci_bracket_separator <- function(decimal_mark) {
  .style_ci_sep(if (identical(decimal_mark, ",")) "; " else ", ")
}

# Internal: the separator to set between bounds `...` (numbers or formatted
# strings, one interval or a column of them): the word the style in force
# gives in place of its en dash when one of them is negative, else `sep`.
.ci_sep_between <- function(sep, ...) {
  word <- attr(sep, "negative", exact = TRUE)
  if (!is.null(word) && any(grepl("^\\s*[-\u2212]", c(...)))) word else sep
}

# Internal: the formatted intervals `v` of a column under one separator:
# the word, once a cell has it.
.ci_sep_column <- function(v, sep) {
  word <- attr(sep, "negative", exact = TRUE)
  if (!is.null(word) && any(grepl(word, v, fixed = TRUE))) {
    num <- grepl("[0-9]", v)
    v[num] <- sub(sep, word, v[num], fixed = TRUE)
  }
  v
}

# Internal: the coverage percentage of an interval, as it enters both
# the frozen column key ("95% CI LL") and the header a reader sees
# ("95% CI"). One producer for the five families that display one.
#
# `round()` -- what the two descriptive families used -- turned
# `ci_level = 0.975` into "98%": a 97.5% interval labeled 98%, in the
# spanner, in the column names of the `data.frame` output, and in the
# note. %g prints the percentage exactly and still drops trailing
# zeros, so every level that HAS an exact integer percentage keeps it:
# 0.9 -> "90", 0.95 -> "95", 0.99 -> "99". It also absorbs the binary
# representation (`0.29 * 100` is 28.999999999999996, not 29).
#
# "fg" rather than "g": the same fixed notation with the same
# significant-digit rule, minus %g's switch to scientific for a very
# small number. `ci_level` is validated only as `0 < x < 1`, so
# `ci_level = 1e-6` reached %g's threshold and wrote "1e-04" -- a
# percentage no consumer can parse, and one the pattern that recognizes
# a companion header cannot match. This form is unconditionally digits
# with at most one decimal point, which is what that pattern is built
# for. Identical to "g" on every level above 1e-6 (swept: 21014 levels,
# 4 differ, all of them the scientific ones).
.ci_pct_str <- function(level) {
  # decimal.mark pinned: formatC honors options(OutDec) otherwise,
  # and this is the FROZEN-KEY producer -- a user's OutDec must never
  # leak into a column name (.ci_pct_display() owns the reader-facing
  # mark).
  formatC(level * 100, format = "fg", decimal.mark = ".")
}

# Internal: the coverage percentage as a READER sees it -- in a header,
# a spanner, a note -- with its decimal point following `decimal_mark`
# (decision 27): "97.5% CI" over cells reading "49,38" becomes
# "97,5% CI", and the Lancet midline dot carries through
# ("97[U+00B7]5%").
# The percentage is a number in a label, so the reader who asked for a
# mark gets it there too. Only the DISPLAY layer reads this producer:
# the frozen column keys ("97.5% CI LL") keep `.ci_pct_str()`'s period,
# like every other programmatic name. `.ci_pct_str()` writes at most
# one decimal point (fixed "fg", no scientific branch), so one fixed
# substitution is exact, and every level with an integer percentage is
# byte-identical under any mark.
.ci_pct_display <- function(level, decimal_mark = ".") {
  out <- .ci_pct_str(level)
  if (identical(decimal_mark, ".")) {
    return(out)
  }
  sub(".", decimal_mark, out, fixed = TRUE)
}

# Internal: decimal-align the LL and UL inside a column of
# bracketed CI strings (`"[LL, UL]"`). The default
# `decimal_align_strings()` aligns on the FIRST decimal point it
# finds, which puts the `[` and `]` at different horizontal
# positions across rows -- visually messy. This helper aligns the
# brackets at fixed positions AND decimal-aligns LL across rows
# AND decimal-aligns UL across rows, yielding tables where the
# left bracket, the LL decimal point, the comma separator, the UL
# decimal point, and the right bracket all sit in fixed columns.
#
# Inputs are the formatted cell strings (already a vector of
# `"[LL, UL]"` or blank / en-dash strings). NA / blank / en-dash
# cells pass through and are padded to the same total width as
# the aligned CI cells so the column stays rectangular.
#
# `brackets` and `sep` are the delimiters of the cells: those of the style
# in force by default, those a cell was built with when the caller knows
# them (an interval of `ci_layout = "joined"`, `.pad_for_decimal_align()`).
align_ci_strings <- function(
  values,
  decimal_mark = ".",
  pad_char = " ",
  brackets = .style_ci_brackets(),
  sep = ci_bracket_separator(decimal_mark)
) {
  if (length(values) == 0L) {
    return(character(0))
  }
  values <- as.character(values)
  values[is.na(values)] <- ""
  # Build regexes that escape regex metacharacters in `sep` and in the
  # bracket pair. The only non-trivial cases here are "," and "; "
  # (literal text); escape defensively because a style may set either
  # the separator or the brackets to anything.
  esc <- function(s) gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", s, perl = TRUE)
  open_re <- esc(brackets[[1L]])
  close_re <- esc(brackets[[2L]])
  is_ci <- grepl(paste0("^", open_re), values) &
    grepl(paste0(close_re, "\\s*$"), values)
  word <- attr(sep, "negative", exact = TRUE)
  sep_re <- if (is.null(word)) {
    esc(sep)
  } else {
    paste0("(?:", esc(sep), "|", esc(word), ")")
  }
  pattern <- paste0(
    "^",
    open_re,
    "\\s*(.*?)\\s*",
    sep_re,
    "\\s*(.*?)\\s*",
    close_re,
    "\\s*$"
  )
  parts <- regmatches(values, regexec(pattern, values, perl = TRUE))

  lls <- rep(NA_character_, length(values))
  uls <- rep(NA_character_, length(values))
  for (i in seq_along(values)) {
    if (is_ci[i] && length(parts[[i]]) == 3L) {
      lls[i] <- parts[[i]][2L]
      uls[i] <- parts[[i]][3L]
    }
  }

  # One separator for the column.
  sep <- .ci_sep_between(sep, lls, uls)
  aligned_lls <- decimal_align_strings(lls, decimal_mark, pad_char)
  aligned_uls <- decimal_align_strings(uls, decimal_mark, pad_char)

  # The padding a bound gets on its RIGHT (a bound of another row is
  # wider after its decimal mark: an exponent, "2.61e+07") moves past
  # the separator and past the closing bracket, so the bracket follows
  # the last digit, "[0.29, 0.37]    ". The cell keeps its width and
  # the decimal marks stay aligned; only the left padding, the one an
  # ordinary wider bound causes ("10.50" over " 0.37"), sits inside.
  tail_re <- paste0("(", esc(pad_char), ")+$")
  ll_core <- sub(tail_re, "", aligned_lls)
  ul_core <- sub(tail_re, "", aligned_uls)
  ci_cells <- paste0(
    brackets[[1L]],
    ll_core,
    sep,
    strrep(pad_char, nchar(aligned_lls) - nchar(ll_core)),
    ul_core,
    brackets[[2L]],
    strrep(pad_char, nchar(aligned_uls) - nchar(ul_core))
  )
  # `ci_cells` is never empty: `values` is not (early return above), and
  # paste0() with the one-sign brackets returns one cell at least.
  ci_width <- if (length(ci_cells)) max(nchar(ci_cells)) else 0L # nocov

  # `pad_char` is the same character passed to decimal_align_strings()
  # for the LL / UL slots, so blank / en-dash placeholder cells share
  # the same padding character and the column stays rectangular under
  # the HTML / markdown / ASCII contracts of the chosen engine.
  out <- character(length(values))
  for (i in seq_along(values)) {
    if (is_ci[i] && length(parts[[i]]) == 3L) {
      out[i] <- ci_cells[i]
    } else {
      raw <- trimws(values[i])
      if (!nzchar(raw)) {
        out[i] <- strrep(pad_char, ci_width)
      } else {
        # Center single-glyph fallback (the undefined-cell en dash)
        # within the CI column width so reference / blank rows stay
        # rectangular and visually anchored. `safe_glyph_width()`
        # falls back to byte length when the locale cannot resolve
        # display width.
        glyph_w <- safe_glyph_width(raw)
        side <- max(0L, (ci_width - glyph_w) %/% 2L)
        right <- max(0L, ci_width - glyph_w - side)
        out[i] <- paste0(strrep(pad_char, side), raw, strrep(pad_char, right))
      }
    }
  }
  out
}

# Internal: deepen the indentation of the rows a block table indents,
# for the two engines that have no indent style of their own.
#
# Excel and the clipboard render a plain string, so their indentation
# IS the label: the base prefix the console uses is swapped for a
# wider one. `rows` are the rows to indent, read from the typed roles
# of the structured view -- never sniffed back from the prefix, so a
# variable label that happens to start with `base_indent` keeps its
# label.
#
# That argument is load-bearing in the other direction too:
# `substring()` strips `nchar(base_indent)` leading characters from
# every row it is handed, so handing it a row that carries no prefix
# eats the row's own first letters.
#
# Shared by `table_categorical()` and `table_outcome()`; it captures
# nothing beyond its four arguments.
make_stronger_indent <- function(x, base_indent, strong_indent, rows) {
  if (length(rows)) {
    suffix <- substring(x[rows], nchar(base_indent) + 1L)
    x[rows] <- paste0(strong_indent, suffix)
  }
  x
}


# ---- p_adjust in the descriptive tables -----------------------------------
#
# `table_categorical()`, `table_continuous()`, `table_outcome()` and the
# two survey twins take the `p_adjust` of `table_regression()`: same
# methods, same validation, same footer sentence. The family is every
# test of the table -- one p-value per variable, one per block in
# `table_outcome()` -- and never the rows of one variable, which share
# one test. The adjustment runs on the compute frame, before any row is
# filtered or any p-value formatted, so "<.001" reads the adjusted value.

# Validation and the two refusals: an adjustment the table could not
# show. Without a group there is no test; with `p_value = FALSE` the
# adjusted column is not printed, and a footer announcing it would
# describe numbers the reader cannot see.
.check_desc_p_adjust <- function(
  p_adjust,
  has_group = TRUE,
  p_value = NULL,
  call = rlang::caller_env()
) {
  validate_p_adjust(p_adjust, call = call)
  if (identical(p_adjust, "none")) {
    return(invisible(NULL))
  }
  # Inside `p_adjust_tables()`, which wrote `p_adjust`, the refusal says
  # that the table shows no p-value (`.p_family_eval()`).
  class <- c(
    if (.p_family_served()) "spicy_p_adjust_tables_no_p",
    "spicy_invalid_input"
  )
  if (!has_group) {
    spicy_abort(
      c(
        "`p_adjust` needs `by`: without a grouping variable the table runs no test.",
        "i" = "Add `by`, or drop `p_adjust`."
      ),
      class = class,
      call = call
    )
  }
  if (isFALSE(p_value)) {
    spicy_abort(
      c(
        "`p_adjust` adjusts the p-value column, which `p_value = FALSE` removes.",
        "i" = "Set `p_value = TRUE`, or drop `p_adjust`."
      ),
      class = class,
      call = call
    )
  }
  invisible(NULL)
}

# ---- shared argument checks of the table family ---------------------------

# The file a table writes for `output = "excel"` or `output = "word"`: a
# single non-empty string with the extension of that format, in a
# directory that exists. Refused before any work, as `code_book()` refuses
# its `output` path, so a wrong extension is never written anyway under a
# warning of the writing engine.
.check_output_path <- function(path, output, call = rlang::caller_env()) {
  spec <- switch(
    output,
    excel = list(arg = "excel_path", ext = "xlsx"),
    word = list(arg = "word_path", ext = "docx")
  )
  example <- sprintf("`%s = \"results/table.%s\"`", spec$arg, spec$ext)
  if (is.null(path) || identical(path, "")) {
    spicy_abort(
      c(
        sprintf("`output = \"%s\"` requires `%s`.", output, spec$arg),
        "i" = sprintf("Pass a file path: %s.", example)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(trimws(path))
  ) {
    spicy_abort(
      c(
        sprintf("`%s` must be a single file path.", spec$arg),
        "i" = sprintf("For example %s.", example)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (!identical(tolower(tools::file_ext(path)), spec$ext)) {
    spicy_abort(
      c(
        sprintf(
          "`%s` must be a path ending in \".%s\".",
          spec$arg,
          spec$ext
        ),
        "x" = paste0("Got ", .quote_val(path), ".")
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (!dir.exists(dirname(path))) {
    spicy_abort(
      paste0(
        "The directory of `",
        spec$arg,
        "` does not exist: ",
        .quote_val(dirname(path)),
        "."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (dir.exists(path)) {
    spicy_abort(
      paste0(
        "`",
        spec$arg,
        "` names a directory, not a file: ",
        .quote_val(path),
        "."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(path)
}

# The file arguments of the output chosen, checked when a table function
# starts, before any work, so that a wrong one is refused in no time
# rather than after the table is computed: the path
# (`.check_output_path()`), `excel_append` or `word_append`, a sheet name
# typed (`NULL` resolves later to the default name, which is valid), and
# a file already there that cannot be written (`.check_file_writable()`).
# The regression tables reach it through `validate_output_resources()`,
# the descriptive tables call it next to `.output_for_file()`, which
# checks `file`. The writers check the sheet and the file again.
.check_output_files <- function(
  output,
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  word_path = NULL,
  word_append = FALSE,
  call = rlang::caller_env()
) {
  if (identical(output, "excel")) {
    .check_output_path(excel_path, output, call = call)
    validate_logical_scalar(excel_append, "excel_append", call = call)
    if (!is.null(excel_sheet)) {
      .check_excel_sheet(as.vector(excel_sheet), call = call)
    }
    .check_file_writable(excel_path, call = call)
  }
  if (identical(output, "word")) {
    .check_output_path(word_path, output, call = call)
    validate_logical_scalar(word_append, "word_append", call = call)
    .check_file_writable(word_path, call = call)
  }
  invisible(NULL)
}

# ---- file: the table written by the tinytable engine ------------------------

# The extensions `file` writes, and the tinytable format of each.
.FILE_FORMATS <- c(
  html = "html",
  tex = "latex",
  typ = "typst",
  md = "markdown"
)

# The `output` a table function builds: "tinytable" when `file` is given,
# `output` itself otherwise. `file` writes the tinytable rendering, so it
# goes with `output = "default"` or `"tinytable"` only; the file is
# checked here, before any work, as `.check_output_path()` checks
# `excel_path` and `word_path`.
.output_for_file <- function(file, output, call = rlang::caller_env()) {
  if (is.null(file)) {
    return(output)
  }
  if (!output %in% c("default", "tinytable")) {
    spicy_abort(
      c(
        paste(
          "`file` writes the table rendered by tinytable: it is used with",
          "`output = \"default\"` or `output = \"tinytable\"`."
        ),
        "x" = sprintf("Got `output = \"%s\"`.", output),
        "i" = "Drop `file`, or drop `output`."
      ),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  .check_output_file(file, call = call)
  "tinytable"
}

# `file`: a single path ending in one of the four extensions of
# `.FILE_FORMATS` (case ignored), in a directory that exists. A Word or
# Excel file is refused with the route that writes it, any other
# extension with the four and the tinytable function that writes the
# rest.
.check_output_file <- function(file, call = rlang::caller_env()) {
  if (
    !is.character(file) ||
      length(file) != 1L ||
      is.na(file) ||
      !nzchar(trimws(file))
  ) {
    spicy_abort(
      c(
        "`file` must be a single file path.",
        "i" = "For example `file = \"results/table.html\"`."
      ),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  ext <- tolower(tools::file_ext(file))
  route <- switch(
    ext,
    docx = c("word", "word_path"),
    xlsx = c("excel", "excel_path")
  )
  if (!is.null(route)) {
    spicy_abort(
      c(
        sprintf("`file` does not write a .%s file.", ext),
        "i" = sprintf(
          "Use `output = \"%s\"` with `%s = %s`.",
          route[[1L]],
          route[[2L]],
          .quote_val(file)
        )
      ),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  if (!ext %in% names(.FILE_FORMATS)) {
    spicy_abort(
      c(
        "`file` must be a path ending in \".html\", \".tex\", \".typ\" or \".md\".",
        "x" = paste0("Got ", .quote_val(file), "."),
        "i" = paste(
          "For another format of tinytable, build the table with",
          "`output = \"tinytable\"` and pass it to `tinytable::save_tt()`."
        )
      ),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  if (!dir.exists(dirname(file))) {
    spicy_abort(
      paste0(
        "The directory of `file` does not exist: ",
        .quote_val(dirname(file)),
        "."
      ),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  if (dir.exists(file)) {
    spicy_abort(
      paste0("`file` names a directory, not a file: ", .quote_val(file), "."),
      class = c("spicy_invalid_file", "spicy_invalid_input"),
      call = call
    )
  }
  .check_file_writable(file, call = call)
  invisible(file)
}

# The tinytable `tt`, or, given `file`, `tt` written there and the path
# returned invisibly, as `output = "word"` and `"excel"` return theirs. A
# file already there is replaced, as those routes replace theirs, and one
# that cannot be written is refused first (`.check_file_writable()`). The
# `.tex` and `.typ` files hold what `tinytable::save_tt()` writes for
# `tt`, the `.html` file what it writes for the portable page
# (`theme_html(portable = TRUE)`); the `.md` file holds the markdown of a
# document (`.spicy_md_for_pandoc()`), not the grid the console prints.
.spicy_tt_file <- function(tt, file = NULL, call = rlang::caller_env()) {
  if (is.null(file)) {
    return(tt)
  }
  .check_file_writable(file, call = call)
  if (identical(.FILE_FORMATS[[tolower(tools::file_ext(file))]], "markdown")) {
    # The value found on entry is given back on exit, error or not.
    old <- .spicy_tt_state$md_document
    .spicy_tt_state$md_document <- TRUE
    on.exit(.spicy_tt_state$md_document <- old, add = TRUE)
  }
  if (identical(tolower(tools::file_ext(file)), "html")) {
    # A page that opens offline: tinytable otherwise loads its script and
    # style sheet from a CDN, at an address not tied to a version. The
    # portable mode puts both in the file (base64enc is needed only for
    # images, which these tables do not hold).
    tt <- tinytable::theme_html(tt, portable = TRUE)
  }
  if (.spicy_writes()) {
    tinytable::save_tt(tt, output = file, overwrite = TRUE)
  }
  invisible(file)
}

# `effect_size` names a measure. The logical it once also took is
# refused with the replacement: `TRUE` and `FALSE` used to be read as
# "auto" and "none" by two of the three tables that have the argument.
# `measures` names what replaces `TRUE` in the calling table.
.check_effect_size_not_logical <- function(
  effect_size,
  measures,
  call = rlang::caller_env()
) {
  if (!is.logical(effect_size)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A logical `effect_size` is defunct: the argument names a measure.",
      "i" = sprintf(
        "Replace `effect_size = TRUE` with %s, and `effect_size = FALSE` with `effect_size = \"none\"`.",
        measures
      )
    ),
    class = c("spicy_defunct", "spicy_invalid_input"),
    call = call
  )
}

# The order of the groups a column forms (decision 4 of the ADR of
# 2026-10-20), one rule for every table that groups -- by `by`, by the
# groupings of `table_outcome()` -- and for the rows of a categorical
# variable: a factor keeps its levels, the way to choose another order;
# any other column is sorted, text in the C locale (`method = "radix"`:
# capitals before lower case, accented letters after `z`, the same on every
# machine), `FALSE` before `TRUE`, numbers and the codes of a labelled
# vector without value labels ascending (one with value labels is named
# and ordered by `.group_display()`, as its rows by `.tab_factor()`).
# This is the order of `freq()` and `cross_tab()`, and it
# depends neither on the order of the rows nor on the locale. Missing
# values form no level here: the caller appends the missing group last
# when it shows one. Returns the levels as a character vector.
.group_levels <- function(x) {
  if (is.factor(x)) {
    return(levels(x))
  }
  vals <- x[!is.na(x)]
  if (inherits(vals, "haven_labelled")) {
    vals <- unclass(vals)
    attributes(vals) <- NULL
  }
  vals <- unique(vals)
  if (length(vals) < 2L) {
    return(as.character(vals))
  }
  as.character(sort(vals, method = "radix"))
}

# A factor whose missing values are a level (`addNA()`, `factor(exclude =
# NULL)`, `forcats::fct_na_value_to_level()`), with that level called "NA",
# as freq() shows these rows: the analyst made them a category, and a level
# NA is lost by `factor(levels = )` or a comparison. The first free "NA_<i>"
# when another level is called "NA". Any other column as it is.
.name_na_level <- function(x) {
  lv <- levels(x)
  if (!is.factor(x) || !anyNA(lv)) {
    return(x)
  }
  free <- c("NA", paste0("NA_", seq_along(lv)))
  levels(x)[is.na(lv)] <- setdiff(free, lv)[1L]
  x
}

# The groups of a grouping column as the table shows them: a haven
# labelled column with value labels -- an SPSS or Stata import -- names
# and orders its groups as the rows of a labelled variable name and order
# its levels (`.tab_factor()`, one rule for both): "[code] label", in the
# order of the `labels` attribute when every observed value carries a
# label, by ascending code otherwise. A value label no observation holds
# adds no group. Any other column is returned as it is, and so is a
# labelled one without value labels. The caller has applied `user_na`
# first (`resolve_user_na()`), so a declared missing code is NA here, or
# an ordinary value under `user_na = FALSE`.
.group_display <- function(x) {
  x <- .name_na_level(x)
  if (
    !labelled::is.labelled(x) ||
      length(attr(x, "labels", exact = TRUE)) == 0L
  ) {
    return(x)
  }
  out <- droplevels(.tab_factor(x))
  # The variable label names the grouping variable in the title.
  attr(out, "label") <- attr(x, "label", exact = TRUE)
  out
}

# The one rule for an argument with no effect (V12 of the coherence audit
# of 2026-10-20): an argument the caller TYPED whose request the table
# cannot honor warns, class `spicy_ignored_arg`, one warning per argument,
# so that the arguments named are those typed and the message of one
# argument reads the same in every function. `args` are their names,
# `when` the condition that voids them ("when `by` is not used").
.warn_ignored <- function(args, when, ...) {
  for (arg in args) {
    spicy_warn(
      sprintf("`%s` is ignored %s.", arg, when),
      class = "spicy_ignored_arg",
      ...
    )
  }
  invisible(NULL)
}

# Why `drop_na = FALSE` reaches nothing in a continuous table without
# `by`: one wording for `table_continuous()` and `table_continuous_svy()`.
.drop_na_ignored_reason <- function() {
  paste(
    "when `by` is not used: a continuous summary has no \"(Missing)\"",
    "display row. NAs are always excluded from each variable's statistics",
    "and disclosed in the table note"
  )
}

# The arguments of the table functions that act on one route only, and
# the `output` values they serve. Typed with another `output`, they reach
# nothing and say so (`.warn_ignored_output_args()`).
.OUTPUT_SCOPED_ARGS <- list(
  excel_path = "excel",
  excel_sheet = "excel",
  excel_append = "excel",
  add_multilevel_header = "excel",
  indent_text_excel_clipboard = c("excel", "clipboard"),
  clipboard_delim = "clipboard",
  word_path = "word",
  word_template = "word",
  word_append = "word",
  blank_na_wide = "data.frame"
)

# `typed` is the set of arguments the caller typed: the names of the
# table function's `match.call()`.
.warn_ignored_output_args <- function(output, typed) {
  # `file` sets the tinytable route (`.output_for_file()`): the warning
  # names what the call typed.
  when <- if ("file" %in% typed && identical(output, "tinytable")) {
    "when `file` is given"
  } else {
    sprintf("when `output = \"%s\"`", output)
  }
  for (arg in intersect(names(.OUTPUT_SCOPED_ARGS), typed)) {
    serves <- .OUTPUT_SCOPED_ARGS[[arg]]
    if (!output %in% serves) {
      .warn_ignored(
        arg,
        sprintf(
          "%s: it applies to %s",
          when,
          paste0("`output = \"", serves, "\"`", collapse = " and ")
        )
      )
    }
  }
  invisible(NULL)
}

# `effect_size` values renamed in 0.14.0 so that a measure has one
# spelling across the family (decision 2 of the ADR of 2026-10-20): a
# squared measure ends in `2` (`eta2`, `epsilon2`, as the regression
# tokens `partial_eta2` and the fit statistic `omega2`), an estimator named
# after its author carries the name (`cohens_d`, `hedges_g`). The old value
# is refused with the new one, as the logical above; no alias. `renamed`
# maps each old value to its new spelling.
.check_effect_size_renamed <- function(
  effect_size,
  renamed,
  call = rlang::caller_env()
) {
  if (
    !is.character(effect_size) ||
      length(effect_size) != 1L ||
      is.na(effect_size) ||
      !effect_size %in% names(renamed)
  ) {
    return(invisible(NULL))
  }
  new <- renamed[[effect_size]]
  spicy_abort(
    c(
      sprintf(
        "`effect_size = \"%s\"` is defunct: the measure is spelled `\"%s\"`.",
        effect_size,
        new
      ),
      "i" = sprintf(
        "Replace `effect_size = \"%s\"` with `effect_size = \"%s\"`.",
        effect_size,
        new
      )
    ),
    class = c("spicy_defunct", "spicy_invalid_input"),
    call = call
  )
}

# The values `.check_effect_size_renamed()` refuses, by table: the
# descriptive pair (`table_continuous()`, `table_outcome()`) and
# `table_continuous_lm()`.
.ES_RENAMED_DESC <- c(eta_sq = "eta2", epsilon_sq = "epsilon2")
.ES_RENAMED_LM <- c(d = "cohens_d", g = "hedges_g")

# A formal renamed before 1.0 survives as a default-less formal at the END
# of the signature, so that a call still typing the old name gets the new
# one instead of R's bare "unused argument" error: the device of
# `abort_styled_defunct()` (R/cross_tab.R) and `abort_outcome_by_renamed()`
# (R/table_outcome.R). No alias: the old name never reaches the code.
# `value` is the expression the caller typed, deparsed.
.abort_renamed_arg <- function(
  fn,
  old,
  new,
  value,
  call = rlang::caller_env()
) {
  spicy_abort(
    c(
      sprintf("`%s` was renamed `%s` in `%s()`.", old, new, fn),
      "i" = sprintf(
        "Replace `%s = %s` with `%s = %s`.",
        old,
        value,
        new,
        value
      )
    ),
    class = c("spicy_defunct", "spicy_invalid_input"),
    call = call
  )
}

# A grouping column no observation holds leaves no group to describe:
# refused when the missing values are removed (`drop_na = TRUE`), as in
# table_continuous_lm(). Under `drop_na = FALSE` they form the one
# "(Missing)" group, and nothing is refused. `what` names the column as
# the message gives it ("`by` (`grp`)"); `drop_na_hint` points at that
# group in the tables that can show it.
.check_grouping_observed <- function(
  x,
  what,
  drop_na_hint = TRUE,
  call = rlang::caller_env()
) {
  if (length(x) == 0L || !all(is.na(x))) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf("%s has no observed non-missing level.", what),
      "i" = if (drop_na_hint) {
        "Check the grouping column, or show its missing values as a group with `drop_na = FALSE`."
      } else {
        "Check the grouping column."
      }
    ),
    class = "spicy_invalid_data",
    call = call
  )
}

# A `by` with a level that is the empty string. A group is named over its
# columns or beside its rows and in the note, and the empty string names
# nothing: the table printed a column with no header, a note "N = 1200:
# (n = 620)", and the categorical and survey tables lost the counts of
# that group or failed, their groups being looked up by name. Refused, as
# `table_battery(levels = )` refuses an empty level; the levels of a
# variable are rows, which `freq()` and `table_categorical()` show as they
# are. A factor's declared levels count, since a declared level is shown.
# `named` says where the level is named, for the hint.
.check_grouping_named <- function(
  x,
  what,
  named = "A group is named in the header and in the note",
  call = rlang::caller_env()
) {
  # `%in%`: a level may be NA (`addNA()`).
  if (!"" %in% .group_levels(x)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf("%s has a level that is the empty string.", what),
      "i" = sprintf(
        "%s: recode the empty string to `NA` or to a label.",
        named
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# The `verbose` message of the continuous tables, one wording for the
# three of them.
.inform_ignored_non_numeric <- function(fn, ignored) {
  if (length(ignored) == 0L) {
    return(invisible(NULL))
  }
  spicy_inform(
    sprintf(
      "%s(): Ignored non-numeric columns: %s.",
      fn,
      paste(ignored, collapse = ", ")
    )
  )
}

# Adjust the p-value column `col` of a compute frame. `key` names the
# test each row reports (the variable, or the block), NA on a row that
# reports none; rows sharing a key share one test, so each test enters
# the family once, and a test that returned no p-value stays out of it.
# The raw column is kept right after the adjusted one, as
# `p_unadjusted`; the frame's other attributes are kept.
#
# Returns the frame and `info` (method, family size `m`, raw p-values
# named by key), or `info = NULL` when nothing is adjusted.
.desc_apply_p_adjust <- function(df, col, key, method) {
  if (identical(method, "none")) {
    return(list(df = df, info = NULL))
  }
  p <- df[[col]]
  first <- !is.na(key) & !is.na(p) & !duplicated(key)
  raw <- stats::setNames(p[first], key[first])
  # Within the table, or over the tables of `p_adjust_tables()`, whose
  # main family the tests of a descriptive table join.
  adjusted <- .p_family_adjust(raw, "B", method)
  hit <- !is.na(key) & !is.na(p)
  df[[col]][hit] <- unname(adjusted)[match(key[hit], names(raw))]

  kept <- attributes(df)
  df[["p_unadjusted"]] <- p
  nm <- names(df)
  pos <- match(col, nm)
  df <- df[c(
    nm[seq_len(pos)],
    "p_unadjusted",
    nm[-c(seq_len(pos), length(nm))]
  )]
  for (a in setdiff(names(kept), c("names", "row.names"))) {
    attr(df, a) <- kept[[a]]
  }
  info <- list(method = method, m = length(raw), raw = raw)
  # The family of `p_adjust_tables()`, which the note gives instead.
  if (length(raw) > 0L) {
    info$family <- .p_family_current()$families[["B"]]
  }
  list(df = df, info = info)
}

# The raw p-values beside the adjusted ones in a glance() frame: under
# `p_adjust`, `p_unadjusted` right after `p.value`, as in the long output.
# Without an adjustment (`raw` NULL or all NA), the frame is unchanged.
.glance_p_unadjusted <- function(result, raw) {
  if (is.null(raw) || all(is.na(raw))) {
    return(result)
  }
  at <- seq_len(match("p.value", names(result)))
  data.frame(
    result[at],
    p_unadjusted = unname(raw),
    result[-at],
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# The sentence that names the test behind the p column of a table
# (decision of 2026-10-24): "P-values: Welch t-test.", in the singular
# when the table shows one p-value. `text` is the test, or each test with
# the rows it covers; `n_p` is the number of p-values the table shows
# (`.n_p_shown()`). A table that shows none, only the statistic or the
# effect size of its test, names it as the group comparison.
.p_values_test_sentence <- function(text, n_p) {
  key <- if (n_p == 0L) {
    "note_group_comparison"
  } else if (n_p == 1L) {
    "note_p_values_test_one"
  } else {
    "note_p_values_test"
  }
  spicy_fmt(key, text)
}

# The number of p-values a table shows: one per variable (or block, or
# outcome) whose `p` is not NA, the rows of one variable sharing it or
# leaving it NA. `by` names the variable of each row. A variable without
# a test, or with no p-value, shows none.
.n_p_shown <- function(p, by) {
  if (!length(p)) {
    return(0L)
  }
  shown <- tapply(!is.na(p), factor(by, levels = unique(by)), any)
  sum(shown, na.rm = TRUE)
}

# The adjustment sentence of the descriptive tables, "Adjusted for 3
# tests (Holm method).", right after the sentence that names the test,
# whose lead ("P-values:", "Item p-values:") is its subject (decision of
# 2026-10-28, dev/decisions/2026-09-18-p-adjust-hors-table-regression.md).
# A family of one test has its own key, so no language needs a plural
# rule. NULL when no test was adjusted.
.desc_p_adjust_note <- function(info) {
  if (is.null(info) || info$m == 0L) {
    return(NULL)
  }
  # The family of `p_adjust_tables()`: its size and the tables it spans.
  # The participle agrees with the p-values the table shows, as below. A
  # family that no other table enters reads as the table's own.
  if (!is.null(info$family) && info$family$tables > 1L) {
    return(.p_family_sentence(
      if (info$m == 1L) {
        "note_p_adjusted_desc_family_one"
      } else {
        "note_p_adjusted_desc_family"
      },
      info$family,
      info$method
    ))
  }
  method_name <- .p_adjust_method_name(info$method)
  if (info$m == 1L) {
    return(spicy_fmt("note_p_adjusted_desc_one", method_name))
  }
  spicy_fmt("note_p_adjusted_desc", as.character(info$m), method_name)
}

# The methods of `stats::p.adjust()` by the names a reader knows.
.p_adjust_method_name <- function(method) {
  switch(
    method,
    holm = spicy_str("note_p_adjust_method_holm"),
    hochberg = spicy_str("note_p_adjust_method_hochberg"),
    hommel = spicy_str("note_p_adjust_method_hommel"),
    bonferroni = spicy_str("note_p_adjust_method_bonferroni"),
    BH = ,
    fdr = spicy_str("note_p_adjust_method_bh"),
    BY = spicy_str("note_p_adjust_method_by")
  )
}

# The p_adjust sentence of the regression tables, "P-values adjusted for
# 5 tests (Holm method).", worded for the reader of the table rather than
# for the R call: no "P-values:" lead precedes it there, so it keeps its
# subject. `m` is the family size, one per model in a regression table:
# several models are adjusted within each model, and when their counts
# differ the sentence gives them in the order of the models, "2 and 1
# tests respectively". A family of one test has its own keys, so no
# language needs a plural rule. `kind` words the sentence of another
# family than the coefficients' (`"ame"`, `"rmst"`, `"risk_diff"`), for a
# table that shows its p-values beside the coefficients' when the two
# families differ in size.
.p_adjust_sentence <- function(method, m, kind = NULL) {
  method_name <- .p_adjust_method_name(method)
  key <- .P_ADJUST_SENTENCE_KEYS[[kind %||% "coef"]]
  one <- all(m == 1L)
  if (length(m) == 1L) {
    if (one) {
      return(spicy_fmt(key[["one"]], method_name))
    }
    return(spicy_fmt(key[["many"]], as.character(m), method_name))
  }
  if (one) {
    return(spicy_fmt(key[["per_model_one"]], method_name))
  }
  if (length(unique(m)) == 1L) {
    return(spicy_fmt(key[["per_model"]], as.character(m[[1L]]), method_name))
  }
  spicy_fmt(key[["unequal"]], method_name, .join_and(as.character(m)))
}

# The keys of `.p_adjust_sentence()` by family, spelled out: the sentence
# of one model's family (`many`, `one`), of each model's (`per_model`,
# `per_model_one`, `unequal`), of the models that have one (`named`, used
# by `.p_adjust_note_text()`), and of a family over the tables of
# `p_adjust_tables()` (`family`, `.p_family_sentence()`).
.P_ADJUST_SENTENCE_KEYS <- list(
  coef = c(
    one = "note_p_adjusted_one",
    many = "note_p_adjusted",
    per_model_one = "note_p_adjusted_per_model_one",
    per_model = "note_p_adjusted_per_model",
    unequal = "note_p_adjusted_per_model_unequal",
    named = "note_p_adjusted_per_named_model",
    family = "note_p_adjusted_family"
  ),
  ame = c(
    one = "note_p_adjusted_ame_one",
    many = "note_p_adjusted_ame",
    per_model_one = "note_p_adjusted_ame_per_model_one",
    per_model = "note_p_adjusted_ame_per_model",
    unequal = "note_p_adjusted_ame_per_model_unequal",
    named = "note_p_adjusted_ame_per_named_model",
    family = "note_p_adjusted_ame_family"
  ),
  rmst = c(
    one = "note_p_adjusted_rmst_one",
    many = "note_p_adjusted_rmst",
    per_model_one = "note_p_adjusted_rmst_per_model_one",
    per_model = "note_p_adjusted_rmst_per_model",
    unequal = "note_p_adjusted_rmst_per_model_unequal",
    named = "note_p_adjusted_rmst_per_named_model",
    family = "note_p_adjusted_rmst_family"
  ),
  risk_diff = c(
    one = "note_p_adjusted_risk_diff_one",
    many = "note_p_adjusted_risk_diff",
    per_model_one = "note_p_adjusted_risk_diff_per_model_one",
    per_model = "note_p_adjusted_risk_diff_per_model",
    unequal = "note_p_adjusted_risk_diff_per_model_unequal",
    named = "note_p_adjusted_risk_diff_per_named_model",
    family = "note_p_adjusted_risk_diff_family"
  )
)

# A list of items joined with the conjunction of the language: "2 and 1",
# "2, 1, and 3" in English, "2 et 1", "2, 1 et 3" in French. A single
# item is returned as it is. When an item holds a comma of its own
# ("Internet, websites or apps"), a list of three or more separates its
# items with semicolons, as `.join_note_vars()` does, so that the reader
# still sees where each one ends: "a, b; c; and d" in English, "a, b ; c
# et d" in French. Two items need no separator besides the conjunction.
.join_and <- function(items) {
  n <- length(items)
  if (n < 2L) {
    return(as.character(items))
  }
  if (n == 2L) {
    return(paste(items, collapse = spicy_str("note_list_and_pair")))
  }
  semicolon <- any(grepl(",", items, fixed = TRUE))
  paste0(
    paste(
      items[-n],
      collapse = spicy_str(
        if (semicolon) "note_list_sep_semicolon" else "note_list_sep_comma"
      )
    ),
    spicy_str(
      if (semicolon) "note_list_and_last_semicolon" else "note_list_and_last"
    ),
    items[[n]]
  )
}

# ---- The abbreviations of a note ---------------------------------------------
#
# The ADR of 2026-10-20 (dev/decisions/2026-10-20-note-abbreviations.md,
# its sources in dev/journal_styles_sources.md, section 5 ter). A note
# defines the abbreviations and symbols its table displays -- in its
# headers, its spanners and the labels of its stub (the fit-statistic and
# random-effect rows of a regression) -- under the rule of the style in
# force: the APA Publication Manual (7th ed.) for the default and the
# "apa" theme -- "nejm", "annals" and "aer" state no rule and inherit it
# -- the AMA Manual of Style (11th ed.) for "jama", the practice of The
# Lancet for "lancet". The symbols inside the cells and the words of the
# note's own sentences (ANOVA, OLS, GEE, REML) are not collected: the first
# are values, the second prose. `spicy_style(abbreviations = )` moves the
# rule: "all" defines every abbreviation shown, "none" keeps only the
# disambiguations.
#
# What a definition says (the principle of 2026-10-24 in the ADR): it
# identifies the quantity by its standard name, in one expression, the
# author included when the name carries one (Cohen's d, Hedges's g), and
# never explains what the quantity measures or how to read it, which
# belongs to the text. A disambiguation is a definition kept under every
# rule because the symbol alone is ambiguous (partial eta squared, a
# design-based SE, pd, MCSE): it still only names the quantity.
#
# The registry is keyed by CONCEPT, never by the string a header shows,
# which changes with the language. Each entry names the registry key of
# the symbol as the table displays it, the key of its expansion, and the
# rules that leave it undefined. Every exemption is a sentence of a source:
#
#   apa     the symbols that represent statistics (section 6.44, whose list
#           -- M, SD, F, t, df, p, N, n, OR, r -- is an "e.g.": Mdn, which
#           Table 6.5 lists as the median, and Hedges's g are read as two
#           more of them; section 7.15 adds SE), the symbols composed of
#           Greek letters (sections 6.44 and 7.15), and the symbols the
#           sample tables leave undefined (B, beta, R2 and Delta-R2 in the
#           regression table, p. 219; Cohen's d in the t-test table,
#           p. 214). AIC and BIC are named among the abbreviations to
#           define (section 6.44);
#   jama    SD, SE, SEM and CI ("no need to expand", section 13.11), and
#           the entries of section 19.6 that do not carry "expand at first
#           mention" (d, Delta, n, N, P, R2, sigma, rho, ...), B and M among
#           them: 19.6 writes the sample regression coefficient b and the
#           mean x-bar;
#   lancet  n, N, p, SD, SE, IQR and CI, which the model tables of the
#           2025 formatting guidelines and 35 published tables leave
#           undefined.
#
# n, N and p have no entry, and neither have the test statistics (t, z, F,
# W, H): no style and no journal observed defines them, so no rule does,
# "all" included. The chi-squared has an entry only for the disambiguations
# of table_regression() that name its test (decision 3). Neither has
# the percent sign, which APA 7.15 lets every table use undefined. Four
# fit-statistic rows define themselves in their label and are not
# collected: "theta (dispersion)", "alpha (= 1/theta)", "delta (NB1
# dispersion)", "phi (precision)".
#
# Per entry:
#   symbol     the key of the displayed symbol (a header key);
#   term       the key of the expansion; NULL for a test statistic, which
#              only a disambiguation ever defines;
#   exempt     the rules that leave the concept undefined;
#   word       an abbreviated word (Min, Max), defined under "all" only
#              (decision 4: JAMA Network Open expands "No." in none of its
#              tables);
#   disambiguates  the symbol alone is ambiguous (decision 3), so the
#              definition is kept under every rule.
.abbrev_registry <- function() {
  e <- function(symbol, term, exempt = character(0), word = FALSE) {
    list(
      symbol = symbol,
      term = term,
      exempt = exempt,
      word = word,
      disambiguates = FALSE
    )
  }
  disambiguation <- function(symbol, term) {
    out <- e(symbol, term)
    out$disambiguates <- TRUE
    out
  }
  list(
    mean = e("header_mean", "abbrev_mean", c("apa", "jama")),
    sd = e("header_sd", "abbrev_sd", c("apa", "jama", "lancet")),
    se = e("header_se", "abbrev_se", c("apa", "jama", "lancet")),
    median = e("header_median", "abbrev_median", "apa"),
    iqr = e("header_iqr", "abbrev_iqr", "lancet"),
    q1 = e("header_q1", "abbrev_q1"),
    q3 = e("header_q3", "abbrev_q3"),
    min = e("header_min", "abbrev_min", word = TRUE),
    max = e("header_max", "abbrev_max", word = TRUE),
    ci = e("header_ci_label_confidence", "abbrev_ci", c("jama", "lancet")),
    cri = e("header_ci_label_credible", "abbrev_cri"),
    hdi = e("header_ci_label_hdi", "abbrev_hdi"),
    ll = e("header_ci_ll", "abbrev_ll"),
    ul = e("header_ci_ul", "abbrev_ul"),
    b = e("header_b", "abbrev_b", c("apa", "jama")),
    beta = e("symbol_beta", "abbrev_beta", "apa"),
    or = e("header_exp_or", "abbrev_or", "apa"),
    irr = e("header_exp_irr", "abbrev_irr"),
    hr = e("header_exp_hr", "abbrev_hr"),
    rr = e("header_exp_rr", "abbrev_rr"),
    mr = e("header_exp_mr", "abbrev_mr"),
    tr = e("header_exp_tr", "abbrev_tr"),
    exp_b = e("header_exp_generic", "abbrev_exp_b"),
    chi2 = e("symbol_chi_sq", NULL),
    # The likelihood-ratio chi-square of each row of a logistf fit, defined
    # by its caller under every rule beside the partial chi-square.
    chi2_lr = e("symbol_chi_sq_lr", NULL),
    f = e("symbol_f", NULL),
    change = e("symbol_delta", "abbrev_change", c("apa", "jama")),
    r2 = e("symbol_r2", "abbrev_r2", c("apa", "jama")),
    # Its symbol is the row label, the author's name included.
    pseudo_r2 = e("symbol_r2", "abbrev_pseudo_r2", c("apa", "jama")),
    adj_r2 = e("header_lm_adj_r2", "abbrev_adj_r2", c("apa", "jama")),
    d = e("symbol_cohens_d", "abbrev_d", c("apa", "jama")),
    g = e("symbol_hedges_g", "abbrev_g", "apa"),
    f2 = e("symbol_f2_partial", "abbrev_f2"),
    eta2 = e("symbol_eta_sq_partial", "abbrev_eta2", "apa"),
    omega2 = e("symbol_omega_sq_partial", "abbrev_omega2", "apa"),
    es = e("header_effect_size_short", "abbrev_es"),
    # The symbol over the association measure of table_categorical() when
    # every variable carries it. V is expanded by the name the measure has
    # in the note and in assoc_measures() (`stat_cramer_v`); phi, tau-b and
    # gamma by keys of their own, in the sentence case of a definition (the
    # `stat_*` names are headers and row labels, in title case, and
    # `stat_phi` names the letter). The Greek letters are the APA's to leave
    # undefined (sections 6.44 and 7.15).
    cramer_v = e("header_assoc_cramer_v", "stat_cramer_v"),
    phi = e("header_assoc_phi", "abbrev_phi", "apa"),
    tau_b = e("header_assoc_tau_b", "abbrev_tau_b", "apa"),
    gamma = e("header_assoc_gamma", "abbrev_gamma", "apa"),
    smd = e("header_smd", "abbrev_smd"),
    ame = e("header_ame", "abbrev_ame"),
    rhat = e("header_rhat", "abbrev_rhat"),
    ess = e("note_abbrev_symbol_ess", "abbrev_ess"),
    # The stub of a regression table: its fit statistics, then the rows
    # of its random-effects block.
    aic = e("fitstat_aic", "abbrev_aic"),
    aicc = e("fitstat_aicc", "abbrev_aicc"),
    bic = e("fitstat_bic", "abbrev_bic"),
    icc = e("fitstat_icc", "abbrev_icc"),
    rmse = e("fitstat_rmse", "abbrev_rmse"),
    qic = e("fitstat_qic", "abbrev_qic"),
    qicu = e("fitstat_qicu", "abbrev_qicu"),
    elpd = e("note_abbrev_symbol_elpd", "abbrev_elpd"),
    loo = e("note_abbrev_symbol_loo", "abbrev_loo"),
    looic = e("fitstat_looic", "abbrev_looic"),
    waic = e("fitstat_waic", "abbrev_waic"),
    sigma_hat = e("symbol_sigma_hat", "abbrev_sigma_hat", c("apa", "jama")),
    sigma = e("symbol_sigma", "abbrev_sigma", c("apa", "jama")),
    sigma2 = e("symbol_sigma_sq", "abbrev_sigma2", c("apa", "jama")),
    rho = e("symbol_rho", "abbrev_rho", c("apa", "jama")),
    deff = e("header_deff", "abbrev_deff"),
    vif = e("header_vif", "abbrev_vif"),
    fmi = disambiguation("header_fmi", "abbrev_fmi"),
    pd = disambiguation("header_pd", "abbrev_pd"),
    mcse = disambiguation("header_mcse", "abbrev_mcse")
  )
}

# One item of `.note_abbreviations()` the caller words itself: `term`, a
# disambiguation (decision 3: partial eta squared, the width Q3 - Q1 of
# the IQR, the method of a standardized beta), kept under every rule and,
# like every definition, naming the quantity without explaining it;
# `symbol`, the symbol the header shows when it is not the registry's key
# (the adjusted R2 row label of a regression).
.abbr <- function(id, term = NULL, symbol = NULL) {
  list(id = id, term = term, symbol = symbol)
}

# The abbreviation rule of the style in force: "jama", "lancet", or "apa"
# for every other style and for none. `.style_begin()` records the rule of
# a named theme in the call-scoped context, and the descriptive families
# keep it in their `style_fmt` attribute with the rest.
.abbrev_rule <- function() {
  .style_fmt()$abbrev_rule %||% "apa"
}

# The definitions of the abbreviations a table displays, as its note
# writes them under the style in force, or NULL when there is none to
# give.
#
#   items  the concepts the headers, the spanners and the stub of the table
#          show, in the order a reader meets them, from the top left, left
#          to right and top to bottom (APA Publication Manual 7, section
#          7.15): ids of `.abbrev_registry()`, or `.abbr()` items. A
#          concept met twice under one symbol is defined once. The
#          difference of `table_continuous_lm()` is not among them: the
#          sentence that gives its order ("Delta = B - A.",
#          `note_lm_delta`) identifies it under every rule.
#
# What is defined (decision 2): under the rule of the theme, every concept
# it does not exempt and no abbreviated word; under "all", every concept;
# under "none", none -- and under every rule the disambiguations. A
# symbol written out in the language of the table (the French "Taille
# d'effet") needs no definition and gets none.
#
# How (decision 2): APA in the order of appearance, "X = term" pairs
# joined by `note_abbrev_sep` and closed by a period, at the end of the
# general note (section 7.14); JAMA one line, first, "Abbreviations: X,
# term; Y, term.", alphabetical (AMA Manual of Style 11, section 4.1.4.10);
# The Lancet one "X=term." sentence each, alphabetical, at the end of the
# general note. Alphabetical is the order of the symbols in lower case,
# compared byte by byte, so it is the same on every machine.
# `.compose_note()` puts the block in its place.
.note_abbreviations <- function(items) {
  rule <- .abbrev_rule()
  lever <- .style_fmt()$abbreviations
  reg <- .abbrev_registry()
  id <- character(0)
  sym <- character(0)
  term <- character(0)
  disambiguated <- logical(0)
  for (it in items) {
    if (is.character(it)) {
      it <- .abbr(it)
    }
    entry <- reg[[it$id]]
    if (is.null(entry)) {
      stop("Unknown abbreviation concept: ", it$id, call. = FALSE) # nocov
    }
    disambiguates <- !is.null(it$term) || isTRUE(entry$disambiguates)
    # A test statistic has no simple definition under any rule.
    if (!disambiguates && is.null(entry$term)) {
      next
    }
    keep <- disambiguates ||
      identical(lever, "all") ||
      (is.null(lever) && !entry$word && !rule %in% entry$exempt)
    if (!keep) {
      next
    }
    s <- it$symbol %||% .style_header(entry$symbol)
    t <- it$term %||% spicy_str(entry$term)
    # Defined once per symbol: "R2 (McFadden)" and "R2 (Nagelkerke)" are
    # two rows of one concept.
    if (
      identical(tolower(s), tolower(t)) ||
        any(id == it$id & term == t & sym == s)
    ) {
      next
    }
    id <- c(id, it$id)
    sym <- c(sym, s)
    term <- c(term, t)
    disambiguated <- c(disambiguated, disambiguates)
  }
  # A disambiguation replaces the bare definition of its concept.
  bare <- !disambiguated & id %in% id[disambiguated]
  sym <- sym[!bare]
  term <- term[!bare]
  if (!length(sym)) {
    return(NULL)
  }
  if (!identical(rule, "apa")) {
    o <- order(tolower(sym), method = "radix")
    sym <- sym[o]
    term <- term[o]
  }
  switch(
    rule,
    jama = spicy_fmt(
      if (length(sym) == 1L) {
        "note_abbrev_lead_one"
      } else {
        "note_abbrev_lead_many"
      },
      paste(
        spicy_fmt("note_abbrev_pair_jama", sym, term),
        collapse = spicy_str("note_abbrev_sep")
      )
    ),
    lancet = paste(
      spicy_fmt("note_abbrev_pair_lancet", sym, term),
      collapse = " "
    ),
    paste0(
      paste(
        spicy_fmt("note_abbrev_pair", sym, term),
        collapse = spicy_str("note_abbrev_sep")
      ),
      "."
    )
  )
}

# The items of `.note_abbreviations()` whose symbol the table shows:
# somewhere in `text`, the cells, headers and sentences of its note
# (`.reg_shown_text()`). A symbol is found as the item spells it, or as
# its registry symbol: a qualified symbol ("F (Model 2)") names a column
# headed "F". With `bounds`, for the outputs that head the bounds of an
# interval "LL" and "UL", the bounds are kept with the interval they
# bound.
.abbrev_items_shown <- function(items, text, bounds = FALSE) {
  if (!length(items)) {
    return(items)
  }
  text <- paste(text[!is.na(text)], collapse = "\n")
  reg <- .abbrev_registry()
  item_of <- function(it) if (is.character(it)) .abbr(it) else it
  found <- function(it) {
    entry <- reg[[it$id]]
    if (is.null(entry)) {
      return(TRUE) # nocov
    }
    cand <- c(it$symbol, .style_header(entry$symbol))
    cand <- unique(c(cand, sub("[[:space:]]*[(].*$", "", cand)))
    cand <- cand[!is.na(cand) & nzchar(cand)]
    any(vapply(cand, grepl, logical(1), x = text, fixed = TRUE))
  }
  ids <- vapply(items, function(it) item_of(it)$id, character(1))
  keep <- vapply(items, function(it) found(item_of(it)), logical(1))
  # The bounds head the sub-columns of the interval, which the console
  # writes at print time: they follow the interval they split. A
  # relabeled interval (`column_labels`) is out of the list, and its
  # bounds stay.
  if (bounds) {
    is_int <- ids %in% c("ci", "cri", "hdi")
    keep[ids %in% c("ll", "ul")] <- !any(is_int) || any(keep & is_int)
  }
  items[keep]
}

# The concepts of the interval headers of the descriptive families: the
# interval ("95% CI") and the bound each column shows ("LL", "UL"), in
# the order they read.
.abbrev_ci_bounds <- function() c("ci", "ll", "ul")


# ---- The note under a table --------------------------------------------------
#
# Every table of the family closes on one note, laid out as the APA
# Publication Manual (7th ed., section 7.14) lays out a table note: the
# GENERAL note, one paragraph opened by the lead-in ("Note."), its
# sentences joined by a space, then the PROBABILITY note (the legend of
# the significance stars) on a line of its own, last. The general note
# gives its sentences in four kinds, always in this order, whatever the
# language and whatever the options:
#
#   (a) `what`: what the numbers are -- the weights, the survey design,
#       the model, the base of the percentages;
#   (b) `missing`: the missing data -- the values and the rows removed,
#       the groups with no data;
#   (c) `inference`: the comparisons and the inference -- the test of
#       each variable, the p-value adjustment, the standard errors, the
#       degrees of freedom;
#   (d) `definitions`: the glosses of the columns and of the blocks, the
#       method sentences.
#
# `abbreviations`, the block `.note_abbreviations()` writes, closes the
# general note (APA section 7.14: the explanations of abbreviations come at
# the end of the general note), or opens the note on a line of its own
# under the rule of "jama" (AMA Manual of Style 11, section 4.1.4.10).
# `add`, the sentences of `note_add`, follow the four kinds and stand
# before the abbreviations: APA section 7.14 puts the explanations of
# abbreviations at the end of the general note, and its sample tables
# (7.13, 7.19, 7.21) give the explanatory sentences first. Under "jama",
# where the abbreviations open the note on a line of their own, `add`
# closes the general note. `source`, the sentences of `note_source`
# (the source of the data, the credit line of a table taken from another
# work), is the last sentence of the general note: after the
# abbreviations, after `add` under "jama". Under the `source_place` lever
# of the style set to "last" (`spicy_style()`), the source leaves the
# general note for a line of its own, the last of the note: the source
# line at the bottom of a table of the official statistics (UNECE, *Making
# Data Meaningful*, part 2, 2009, p. 18). `specific`, the specific notes
# (APA section 7.14: each on a new line below the general note, before the
# probability note), are lines the caller has written whole: the note of
# each panel of a stack (`.stack_note()`). The probability note stays the
# last line, before the source on its own line.
#
# Each builder hands every kind its sentences in their own order (NULL
# and empty strings drop), so the order of a note is written here once
# and no option can move one kind before another. NULL when there is
# nothing to say, so a table with nothing to disclose prints no bare
# "Note.". The lead-in is the one of the style in force
# (`.note_with_prefix()`). The sentences of the table pass through
# `.note_end_marks()` here, the one exit every builder shares; those of
# `add` and `source` are printed as typed.
.compose_note <- function(
  what = NULL,
  missing = NULL,
  inference = NULL,
  definitions = NULL,
  abbreviations = NULL,
  probability = NULL,
  add = NULL,
  source = NULL,
  specific = NULL
) {
  keep <- function(x) {
    x <- unlist(x, use.names = FALSE)
    x[!is.na(x) & nzchar(x)]
  }
  first_line <- identical(.abbrev_rule(), "jama")
  source_line <- .note_source_line(keep(source))
  # The marks of a sentence end are mended in each run of the table's
  # sentences: the body, then the block of the abbreviations. A run ends
  # where a sentence ends, so mending the two apart gives the bytes of
  # mending them together.
  # The table's own sentences lose any mark of a raw segment (a label
  # from the data may hold one): only `add` and `source` carry raw text.
  mend <- function(x) {
    x <- .note_plain(keep(x))
    if (length(x)) .note_end_marks(paste(x, collapse = " "))
  }
  general <- c(
    mend(list(what, missing, inference, definitions)),
    keep(add),
    if (!first_line) mend(abbreviations),
    if (is.null(source_line)) keep(source)
  )
  lines <- c(
    if (first_line) .note_plain(keep(abbreviations)),
    if (length(general)) paste(general, collapse = " "),
    keep(specific),
    .note_plain(keep(probability))
  )
  .note_close_source(lines, source_line)
}

# The source of a note on a line of its own, when the style in force asks
# for it (`spicy_style(source_place = "last")`): its sentences joined by a
# space, or NULL when they stay in the general note (the default, APA
# section 7.14) or there is none.
.note_source_line <- function(source) {
  if (!length(source) || !identical(.style_fmt()$source_place, "last")) {
    return(NULL)
  }
  paste(source, collapse = " ")
}

# The note from its `lines` under the lead-in in force, then the source
# on its own line (`.note_source_line()`), which takes no lead-in: a note
# that holds nothing else is the source line alone. NULL when there is
# nothing at all.
.note_close_source <- function(lines, source_line = NULL) {
  if (!length(lines)) {
    return(source_line)
  }
  paste(
    c(.note_with_prefix(paste(lines, collapse = "\n")), source_line),
    collapse = "\n"
  )
}

# The note composed from its parts, as a regression table records them
# (`build_regression_footer_from_frames(parts = TRUE)`): the arguments of
# `.compose_note()`, the type sentence and the standard errors sentence
# apart (they open the first and the third kind), the abbreviations as
# the items their block is written from. The same note, byte for byte,
# as composing it directly.
.compose_note_parts <- function(p) {
  .compose_note(
    what = c(p$type, p$what),
    missing = p$missing,
    inference = c(p$vcov, p$inference),
    definitions = p$definitions,
    abbreviations = .note_abbreviations(p$abbreviation_items),
    probability = p$probability,
    add = p$add,
    source = p$source
  )
}

# A sentence of a note that ends on a label with a closing mark of its
# own -- a question, an exclamation, an abbreviation -- would close twice:
# "Phi: Do you smoke?." The mark of the label closes the sentence: "?."
# becomes "?", "!." becomes "!", ".." becomes ".", wherever a sentence
# ends (before a space or at the end of the text). An ellipsis keeps its
# three points, and the no-break space French puts before "?", "!" and
# ":" stays where it is.
.note_end_marks <- function(text) {
  text <- gsub("([?!])\\.(?=\\s|$)", "\\1", text, perl = TRUE)
  gsub("(?<!\\.)\\.\\.(?=\\s|$)", ".", text, perl = TRUE)
}

# The `note`, `note_add` and `note_source` arguments of the table
# functions, checked at the top of each so that the errors are the same
# everywhere. `note` is the caption contract of `table_regression()`
# (`validate_caption_arg()`): NULL builds the note, FALSE removes it, a
# string replaces it. `note_add` and `note_source` hold sentences for the
# note, one check for both: NULL, or a character vector with no NA and no
# empty string. With `note = FALSE` there is no note to add them to.
.check_note_args <- function(
  note,
  note_add,
  note_source = NULL,
  call = rlang::caller_env()
) {
  validate_caption_arg(note, "note", call = call)
  examples <- c(
    note_add = "Respondents aged 25 to 64.",
    note_source = "Source: Swiss Health Survey 2022."
  )
  given <- list(note_add = note_add, note_source = note_source)
  for (arg in names(given)) {
    x <- given[[arg]]
    if (is.null(x)) {
      next
    }
    if (!is.character(x) || length(x) == 0L || anyNA(x) || !all(nzchar(x))) {
      spicy_abort(
        c(
          sprintf(
            "`%s` must be a character vector of one or more sentences, with no `NA` and no empty string.",
            arg
          ),
          "i" = sprintf("For example `%s = \"%s\"`.", arg, examples[[arg]])
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    if (isFALSE(note)) {
      spicy_abort(
        c(
          sprintf(
            "`%s` cannot be used with `note = FALSE`: there is no note to add to.",
            arg
          ),
          "i" = "Drop `note = FALSE` to add the sentences to the note the table builds, or give the whole note as a string in `note`."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  invisible(NULL)
}

# A raw segment of a note: text the user gave in `I()` (`note`,
# `note_add`, `note_source`), markup of the output engine (Typst, LaTeX,
# HTML, markdown). It travels inside the composed note between two
# characters of the private use area, so the note stays one string from
# its builder to the engines. The engines with markup pass the text
# between them as it is, escaping only the rest (`.note_raw_apply()`);
# every other exit (the console, the data frame, `attr(, "note")`,
# Excel, the clipboard, flextable and Word) prints the text as typed,
# the two characters removed (`.note_plain()`).
.NOTE_RAW_OPEN <- intToUtf8(0xE000)
.NOTE_RAW_CLOSE <- intToUtf8(0xE001)

.note_raw_mark <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  x <- as.vector(x)
  hit <- !is.na(x) & nzchar(x)
  x[hit] <- paste0(.NOTE_RAW_OPEN, x[hit], .NOTE_RAW_CLOSE)
  x
}

# A note argument (`note`, `note_add`, `note_source`) as the table carries
# it, read after `.check_note_args()` the way `match.arg()` is read:
# `note_add <- .note_raw_arg(note_add)`. The marks are removed from any
# text received, so a mark in a note is always one of ours; a value in
# `I()` is then marked raw. Idempotent: a value already read (no longer
# in `I()`, each string one marked segment) comes back as it went in, so
# a table that reads its arguments and hands them to another table
# function (the stacked layout) keeps them raw.
.note_raw_arg <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  if (inherits(x, "AsIs")) {
    return(.note_raw_mark(.note_plain(as.vector(x))))
  }
  one <- paste0(
    "^",
    .NOTE_RAW_OPEN,
    "[^",
    .NOTE_RAW_OPEN,
    .NOTE_RAW_CLOSE,
    "]*",
    .NOTE_RAW_CLOSE,
    "$"
  )
  if (all(is.na(x) | !nzchar(x) | grepl(one, x, perl = TRUE))) {
    return(x)
  }
  .note_plain(x)
}

# `f` (an escape, the minus sign) applied to the text outside the raw
# segments of `x`, the segments and their marks kept.
.note_raw_apply <- function(x, f) {
  if (!is.character(x)) {
    return(x)
  }
  rx <- paste0(.NOTE_RAW_OPEN, "[^", .NOTE_RAW_CLOSE, "]*", .NOTE_RAW_CLOSE)
  vapply(
    x,
    function(s) {
      if (is.na(s) || !grepl(.NOTE_RAW_OPEN, s, fixed = TRUE)) {
        return(f(s))
      }
      m <- gregexpr(rx, s, perl = TRUE)
      raw <- regmatches(s, m)[[1L]]
      out <- vapply(regmatches(s, m, invert = TRUE)[[1L]], f, "")
      paste(c(rbind(out, c(raw, ""))), collapse = "")
    },
    character(1),
    USE.NAMES = FALSE
  )
}

.note_plain <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  x[] <- gsub(.NOTE_RAW_OPEN, "", x, fixed = TRUE)
  x[] <- gsub(.NOTE_RAW_CLOSE, "", x, fixed = TRUE)
  x
}

# The note a table prints, from the one it built (`built`, which already
# holds the sentences of `note_add`, before the abbreviations, and those
# of `note_source`, last, see `.compose_note()`) and the two
# arguments (decision of 2026-10-24, point 15 of
# dev/decisions/2026-10-23-sorties-publiables-fr.md).
#   * `note = FALSE`: no note at all, the legend of the stars included --
#     the explicit request to print nothing.
#   * A string replaces the general note. It is printed as typed, after the
#     lead-in of the style in force ("Note." by default, nothing under
#     jama and lancet), unless it opens with a lead-in of its own, and the
#     sentences of `note_add`, then those of `note_source`, follow it. The
#     legend of the stars,
#     `probability`, is no part of the general note: it keeps its line
#     below. `""` leaves that line alone, and no note without it.
#   * NULL: the note the table built.
.table_note <- function(
  built,
  note = NULL,
  note_add = NULL,
  note_source = NULL,
  probability = NULL
) {
  if (isFALSE(note)) {
    return(NULL)
  }
  if (!is.character(note)) {
    return(built)
  }
  source_line <- .note_source_line(note_source)
  general <- paste(
    c(note[nzchar(note)], note_add, if (is.null(source_line)) note_source),
    collapse = " "
  )
  if (nzchar(general) && !.note_opens_with_lead(general)) {
    general <- paste0(.note_prefix_text(), general)
  }
  lines <- c(general, probability, source_line)
  lines <- lines[!is.na(lines) & nzchar(lines)]
  if (!length(lines)) {
    return(NULL)
  }
  paste(lines, collapse = "\n")
}

# Does a typed note open with a lead-in of its own? Any lead-in of the
# registry counts ("Note." and "Note:", "Note :" in French), so that a
# user who typed one, whatever the style in force, does not read it twice.
# Compared without their spaces: a no-break space typed as an ordinary
# one still counts.
.note_opens_with_lead <- function(text) {
  leads <- c(
    spicy_str("note_prefix_emphasis"),
    spicy_str("note_prefix_colon_emphasis")
  )
  squash <- function(x) {
    for (sp in c(" ", "\t", intToUtf8(c(0xA0, 0x202F), multiple = TRUE))) {
      x <- gsub(sp, "", x, fixed = TRUE)
    }
    x
  }
  leads <- squash(leads[nzchar(leads)])
  any(startsWith(squash(.note_plain(text)), leads))
}

# The lines of a note, each a paragraph of its own in every rendering
# engine (a footer line, a source note, a line break): the general note
# opened by the lead-in, then the probability note -- or the lines of a
# note the user typed. The engines never run them into one paragraph, as
# they did while a note put one sentence per line; the spaces around a
# line break go.
.note_lines <- function(note) {
  lines <- strsplit(note, "[ \t]*\n[ \t]*")[[1L]]
  lines[nzchar(lines)]
}

# The groups in which a variable has no data: among `groups`, the real
# groups of `by` (never its column of missing values), those that hold
# at least one row and no observed value of `x`. Such a group is not a
# missing answer (typically, the question was not asked there): the
# table shows `cell_undefined` in its cells, leaves its rows out of the
# missing-value count, of the margin and of the comparison, and says so
# in the note (`.no_data_sentences()`). `x` is the variable with its
# missing values as NA (declared missing values included under
# `user_na = TRUE`), `g` the grouping column, compared as text.
.no_data_groups <- function(x, g, groups) {
  g <- as.character(g)
  observed <- !is.na(x)
  groups <- as.character(groups)
  hit <- vapply(
    groups,
    function(lv) {
      rows <- !is.na(g) & g == lv
      any(rows) && !any(observed[rows])
    },
    logical(1)
  )
  groups[hit]
}

# The no-data sentences of a note, the variables in the order of `labels`
# (the labels the rows display). For a table with `by`, `groups[[i]]`
# holds the groups in which variable i has no observed value (a variable
# with none is not mentioned), and the note gives one sentence per set of
# groups, in the order the variables first meet it: "No data for X in
# G.", the variables with no data in the same groups joined by
# `.join_and()` ("No data for X, Y, and Z in G."), as are the groups of a
# variable with no data in several ("in G1 and G2"). For a table without
# `by` (`groups = NULL`), the variables in `labels` have no observed
# value at all, and one sentence names them: "No data for X and Y."
.no_data_sentences <- function(labels, groups = NULL) {
  if (is.null(groups)) {
    if (!length(labels)) {
      return(character(0))
    }
    return(spicy_fmt("note_no_data", .join_and(labels)))
  }
  hit <- lengths(groups) > 0L
  labs <- labels[hit]
  sets <- lapply(groups[hit], as.character)
  set <- match(sets, unique(sets))
  vapply(
    unique(set),
    function(k) {
      spicy_fmt(
        "note_no_data_in",
        .join_and(labs[set == k]),
        .join_and(sets[[match(k, set)]])
      )
    },
    character(1)
  )
}

# Record the adjustment in the typed view, on the `col_meta` of the
# p-value column: the method (`p_adjust`), the family size
# (`p_adjust_m`) and the raw p-value of each cell (`p_unadjusted`, as
# long as `body`, NA where the cell is). Raw values are looked up by
# `.variable`, the key of the test.
.struct_attach_p_adjust <- function(structured, info) {
  if (is.null(info) || is.null(structured)) {
    return(structured)
  }
  body <- structured$body
  for (nm in names(structured$col_meta)) {
    if (!identical(structured$col_meta[[nm]]$token, "p")) {
      next
    }
    raw <- rep(NA_real_, nrow(body))
    hit <- !is.na(body[[nm]])
    raw[hit] <- unname(info$raw[body[[".variable"]][hit]])
    structured$col_meta[[nm]]$p_adjust <- info$method
    structured$col_meta[[nm]]$p_adjust_m <- info$family$m %||% info$m
    structured$col_meta[[nm]]$p_unadjusted <- raw
  }
  structured
}

# Record which test produced each p-value, on the same `col_meta`:
# `test_type`, as long as `body`, the test key of the cell's variable
# (`.CAT_TEST_KEYS`: `"chi_squared"`, `"fisher_exact"`, ...) where the
# cell holds a p-value, NA elsewhere. `types` is named by `.variable`, the key
# of the test, as the raw p-values above. Called only for a table that
# shows its p-values.
.struct_attach_test_type <- function(structured, types) {
  body <- structured$body
  for (nm in names(structured$col_meta)) {
    if (!identical(structured$col_meta[[nm]]$token, "p")) {
      next
    }
    tt <- rep(NA_character_, nrow(body))
    hit <- !is.na(body[[nm]])
    tt[hit] <- unname(types[body[[".variable"]][hit]])
    structured$col_meta[[nm]]$test_type <- tt
  }
  structured
}

# The test block of a compute frame (decision of 2026-10-17, issue #9):
# the p-value column is kept only with `p_value`, and the rest of the
# test (its type, statistic and degrees of freedom) only when the test
# ran, for the p-value, the statistic or an effect size. Absent, not NA:
# a frame carries no p-value its table does not report, and no column
# for a test that did not run. Columns are removed one by one, so the
# frame keeps its other attributes.
.desc_drop_test_block <- function(
  df,
  p_value,
  test_ran = p_value,
  p_col = "p.value",
  stat_cols = c("test_type", "statistic", "df1", "df2")
) {
  drop <- if (isTRUE(p_value)) character(0) else p_col
  if (!isTRUE(test_ran)) {
    drop <- c(drop, stat_cols)
  }
  for (nm in intersect(drop, names(df))) {
    df[[nm]] <- NULL
  }
  df
}


# ---- The machine outputs of the family -------------------------------------

# Decision 1 of the ADR of 2026-10-20 (dev/decisions/2026-10-20-family-
# coherence.md): `output = "long"`, tidy() and glance() speak one
# vocabulary -- broom's name wherever broom defines one, one snake_case
# name per concept otherwise. The compute frames keep their internal
# names, which the print methods, the typed views and `inline()` read;
# each family renames at its boundary, column by column, through this
# helper. `?spicy` ("broom output shape") lists the vocabulary and
# `test-family-parity.R` holds every published frame to it.
.rename_cols <- function(df, map) {
  nm <- names(df)
  hit <- nm %in% names(map)
  nm[hit] <- unname(map[nm[hit]])
  names(df) <- nm
  df
}

# Insert `cols` (a named list of equal-length vectors) into `df` right
# after the column `after` (at the end when `after` is absent), keeping
# the attributes of `df`.
.insert_cols_after <- function(df, cols, after) {
  if (length(cols) == 0L) {
    return(df)
  }
  kept <- attributes(df)
  nm <- names(df)
  pos <- match(after, nm)
  if (is.na(pos)) {
    pos <- length(nm)
  }
  for (k in names(cols)) {
    df[[k]] <- cols[[k]]
  }
  df <- df[c(nm[seq_len(pos)], names(cols), nm[-seq_len(pos)])]
  for (a in setdiff(names(kept), c("names", "row.names"))) {
    attr(df, a) <- kept[[a]]
  }
  df
}

# The `output = "data.frame"` frame of every table of the family
# (decision 5 of the same ADR): the DISPLAYED table, one row per printed
# row, the printed columns under their frozen keys with a number wherever
# a cell holds one, and the key columns in front -- `variable` (the
# column of `select` the row describes, or the token of a row the table
# generates), `label` (the label the table displays for that column, or
# the text of a generated row), the level or the group of the row, and
# `.row_role` where the table generates rows.
#
# Built from the typed view every table attaches (`as_structured()`), so
# the data frame, the console and the rendered engines read one body, and
# `as.data.frame(x)` is this same function on the same view -- which is
# what makes it identical to `output = "data.frame"`.
#
#   st        the structured view
#   labels    the displayed label of each variable, named by its key
#   key       "level" or "group": the name the `.level` identity column
#             takes in the frame; NULL when the rows carry none
#   row_role  keep `.row_role`
#   parts     the cells that combine several numbers: a named list, one
#             entry per such column of the body, each a named list of
#             numeric vectors (one value per row) inserted right after it
#   drop      columns of the body the frame leaves out
#   note      the note, as printed
.table_data_frame <- function(
  st,
  labels,
  key = "level",
  row_role = TRUE,
  parts = list(),
  drop = character(0),
  note = NULL
) {
  body <- st$body
  role <- body[[".row_role"]]
  variable <- body[[".variable"]]
  label <- unname(labels[variable])
  # A row the table generates names no column of `select` -- the base
  # of a multiple-response table, a fit statistic, the outcome row of a
  # multi-outcome regression: its label is the text it displays. The
  # role decides, not a failed lookup, so an item named like a fit
  # statistic keeps its own label.
  generated <- role %in% c("fit_stat", "none", "outcome") | is.na(label)
  label[generated] <- trimws(body[[.REG_KEY_VARIABLE]][generated])
  out <- data.frame(
    variable = variable,
    label = label,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (!is.null(key)) {
    out[[key]] <- body[[".level"]]
  }
  if (isTRUE(row_role)) {
    out[[".row_role"]] <- role
  }
  for (nm in setdiff(.struct_value_cols(body), drop)) {
    out[[nm]] <- body[[nm]]
    for (p in names(parts[[nm]])) {
      out[[p]] <- parts[[nm]][[p]]
    }
  }
  rownames(out) <- NULL
  attr(out, "note") <- .note_plain(note)
  out
}

# The parts of the composite cells of the continuous family (decision 5):
# a cell that prints several numbers keeps the first in its own column
# and the others in the columns named after them in the long output. The
# test statistic ("t(1184.50) = -2.38") carries its degrees of freedom,
# the effect size its interval when the table prints one, and the
# "Mdn [Q1, Q3]" cell its two quartiles.
#
# `frame` is the compute frame, one row per body row, read with its
# INTERNAL names (`df1`, `df2`); `es_ci` says whether the effect-size cell
# prints its interval.
.continuous_df_parts <- function(st, frame, es_ci = FALSE) {
  cols <- .struct_value_cols(st$body)
  pick <- function(field) {
    v <- frame[[field]]
    if (is.null(v)) rep(NA_real_, nrow(st$body)) else as.numeric(v)
  }
  # A part sits on the rows that print its cell, and is NA where the cell
  # is blank -- the continuation rows of a group block, a level row of an
  # outcome table.
  on_cell <- function(col, v) {
    v[is.na(st$body[[col]])] <- NA_real_
    v
  }
  parts <- list()
  for (nm in cols) {
    tok <- st$col_meta[[nm]]$token
    if (identical(nm, .CON_KEY_TEST)) {
      parts[[nm]] <- list(
        df = on_cell(nm, pick("df1")),
        df.residual = on_cell(nm, pick("df2"))
      )
    } else if (identical(nm, .CON_KEY_ES)) {
      if (isTRUE(es_ci)) {
        parts[[nm]] <- list(
          es_ci_lower = on_cell(nm, pick("es_ci_lower")),
          es_ci_upper = on_cell(nm, pick("es_ci_upper"))
        )
      }
    } else if (identical(tok, "med_iqr")) {
      parts[[nm]] <- list(
        q1 = on_cell(nm, pick("q1")),
        q3 = on_cell(nm, pick("q3"))
      )
    }
  }
  parts
}

# A tidy() / glance() result: a tibble without row names (tibble is in
# Imports, so the plain-data.frame fallback only guards a dependency that
# would move to Suggests).
.as_broom_tbl <- function(df) {
  rownames(df) <- NULL
  if (requireNamespace("tibble", quietly = TRUE)) {
    return(tibble::as_tibble(df))
  }
  df # nocov
}

# The spanners of a flextable header: neighboring cells of one header row
# (`rows`, one label vector per row, top first) that carry the same
# non-empty label are merged, as a group label over its n and % columns or
# "95% CI" over its two limits. `flextable::merge_h()` merges the empty
# cells too, the ones under the stub and the statistics columns among
# them. Shared by the flextable and Word routes of `table_categorical()`,
# `table_continuous()` and `table_continuous_lm()`.
.ft_merge_header_spanners <- function(ft, rows) {
  for (i in seq_along(rows)) {
    r <- rle(as.character(rows[[i]]))
    ends <- cumsum(r$lengths)
    for (k in which(r$lengths > 1L & !is.na(r$values) & nzchar(r$values))) {
      ft <- flextable::merge_at(
        ft,
        i = i,
        j = (ends[[k]] - r$lengths[[k]] + 1L):ends[[k]],
        part = "header"
      )
    }
  }
  ft
}
