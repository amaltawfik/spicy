#' Cross-tabulation
#'
#' @description
#' Computes a two-way cross-tabulation with optional weights, grouping
#' (including combinations of multiple variables via `interaction()`),
#' row / column percentages, and inferential statistics (Chi-squared
#' test with an APA-style association measure).
#'
#' Both `x` and `y` are required; for one-way frequency tables, use
#' [freq()].
#'
#' @param data A data frame. Alternatively, a vector when using the
#'   vector-based interface. A survey design is refused (class
#'   `spicy_wrong_regime`): [table_categorical_svy()], for the designs it
#'   takes, tabulates a variable by another under the design. A plain list
#'   or a matrix is refused
#'   (class `spicy_invalid_data`): convert it with `as.data.frame()` or
#'   pass its variables as vectors.
#' @param x Row variable (unquoted).
#' @param y Column variable (unquoted). Required; the `NULL` default
#'   in the signature is a placeholder and triggers an error if left
#'   unset (use [freq()] for one-way tables). A level that is the empty
#'   string heads no column and is refused: recode it to `NA` or to a
#'   label. A level of `x` that is the empty string is a row like any
#'   other.
#' @param by Optional grouping variable or expression. Can be a single variable
#'   or a combination of multiple variables (e.g. `interaction(vs, am)`).
#'   A row with a missing `by` belongs to no group and leaves every table,
#'   where a missing `x` or `y` leaves only its own; each note lists `by`
#'   with that count after `x` and `y` ("Missing values removed: 2 for x,
#'   3 for region."). A level that is the empty string names no table
#'   and is refused.
#' @param weights Optional numeric weights. A logical vector is also
#'   accepted and coerced to 1/0 (include / exclude). Inside a function,
#'   `{{ w }}` passes on the column its argument `w` names.
#' @param rescale Logical. If `FALSE` (the default), weights are used as-is.
#'   If `TRUE`, rescales weights so total weighted N matches raw N.
#' @param percent One of `"none"` (the default), `"column"`, or `"row"`.
#'   Unique abbreviations are accepted (e.g. `"n"`, `"c"`, `"r"`).
#' @param include_stats Logical. If `TRUE` (the default), computes Chi-squared
#'   and an association measure (see `r spicy:::.arg_link("assoc_measure")`).
#' @param assoc_measure `r spicy:::.arg_anchor("assoc_measure")`
#'   Character. Which association measure to report.
#'   `"auto"` (default) selects Kendall's Tau-b when both variables are
#'   ordered factors and Cram&eacute;r's V otherwise. Other choices:
#'   `"cramer_v"`, `"phi"`, `"gamma"`, `"tau_b"`, `"tau_c"`,
#'   `"somers_d"`, `"lambda"`, `"none"`.
#' @param assoc_ci Logical. If `TRUE`, includes the 95 percent confidence
#'   interval of the association measure in the note. Defaults to `FALSE`.
#' @param correct Logical. If `FALSE` (the default), no continuity correction is
#'   applied. If `TRUE`, applies Yates correction (only for 2x2 tables).
#' @param simulate_p Logical. If `FALSE` (the default), uses asymptotic p-values.
#'   If `TRUE`, uses Monte Carlo simulation.
#' @param simulate_B Integer. Number of replicates for Monte Carlo simulation.
#'   Defaults to `2000`.
#' @param digits Number of decimals for cell values: a single
#'   non-negative integer. Defaults to `NULL`, which is resolved to
#'   `1` when `percent != "none"` and `0` when `percent = "none"`
#'   (counts are integers unless fractional weights are used; raise
#'   `digits` to display fractional weighted counts exactly). Same
#'   role as `digits` in [freq()], which formats percentages only and
#'   therefore uses a fixed default of `1`. Displayed values round
#'   ties half to even (the R / IEC 60559 convention, shared with
#'   Stata), so an exact tie like 6.25 prints as `6.2` where SPSS
#'   would print `6.3`.
#' @param output Output format. `"default"` (the default) returns a
#'   `spicy_cross_table` object (for formatted printing);
#'   `"data.frame"` returns a plain `data.frame`. The values match the
#'   `output` argument of the `table_*()` family; the rendered engines
#'   that family also accepts (`"tinytable"`, `"gt"`, `"flextable"`,
#'   ...) are not available in `cross_tab()`.
#' @param styled Defunct. `styled = TRUE` is now `output = "default"`
#'   (the default) and `styled = FALSE` is now `output = "data.frame"`;
#'   supplying `styled` is an error.
#' @param show_n Logical. If `TRUE` (the default), adds marginal n totals when
#'   `percent != "none"`.
#' @param decimal_mark Character used as the decimal mark in printed
#'   numeric values (cells, chi-squared, association estimate, CI
#'   bounds, p-value, table note). Either `"."` or `","`. The default
#'   follows the language: `options(spicy.language = "fr")` gives the
#'   comma here and in [freq()], exactly as it does in the reporting
#'   `table_*()` family. An argument you type wins, so
#'   `decimal_mark = "."` under a French language gives French words
#'   and a decimal point. Under a comma the p-value keeps its leading
#'   zero (`p = 0,659`), the form French typography requires. The
#'   resolved mark is frozen on the object when it is built, like every
#'   other formatting argument: a table built under a French language
#'   still prints its commas when it is printed later with the language
#'   option cleared.
#' @param p_digits Integer number of decimals used to format the
#'   p-value (and to determine the small-`p` threshold below which
#'   `< .001` notation is used). Defaults to `3` (the APA standard);
#'   matches the `p_digits` argument of the `table_*()` family.
#' @param user_na Logical. If `TRUE` (the default), declared missing
#'   values in `x`, `y`, or `by` are treated as missing: they are
#'   excluded from the table and its statistics like `NA`, and the
#'   exclusion is disclosed in the table note, under `Declared missing
#'   values removed: ...` for `x` and `y`. Those of `by` are counted
#'   with its other missing values, under `Missing values removed:
#'   ...`. If `FALSE`, the declared codes tabulate as categories (and,
#'   in `by`, define groups). See the
#'   `r spicy:::.sec_link("Declared missing values", "freq")` section
#'   of [freq()].
#'
#' @inheritSection freq Declared missing values
#'
#' @return
#' Depends on `output` and `by`:
#' \itemize{
#'   \item `output = "default"`, no `by`: a `spicy_cross_table` object
#'     (a `data.frame` carrying rendering metadata as attributes:
#'     `title`, `digits`, `decimal_mark`, `n_row_idx`, `n_col_name`,
#'     and the inferential block when `include_stats = TRUE`).
#'     Printing dispatches to [print.spicy_cross_table()].
#'   \item `output = "default"`, `by` supplied: a
#'     `spicy_cross_table_list`, i.e. a named list of
#'     `spicy_cross_table` objects (one element per group level, named
#'     by that level). Printing dispatches to
#'     [print.spicy_cross_table_list()] which renders each table in
#'     turn separated by a blank line.
#'   \item `output = "data.frame"`: the same payload returned as a
#'     plain `data.frame` (or named list of `data.frame`s with `by`),
#'     stripped of the `spicy_*` classes and of every metadata
#'     attribute (`title`, `note`, `n_total`, `chi2`, `p_value`,
#'     `assoc_*`, ...). For programmatic access to the statistics,
#'     read the attributes of the default object, e.g.
#'     `attr(cross_tab(...), "p_value")`.
#' }
#'
#' Cell columns are the levels of `y`; rows are the levels of `x`.
#' When `percent != "none"`, the `n` column (or `n` row) is added
#' according to `show_n`. When `include_stats = TRUE`, the result
#' carries a Chi-squared row (statistic, df, *p*) and an
#' association-measure row (estimate, optional CI via `assoc_ci`).
#'
#' @section Global Options:
#'
#' The function recognizes the following global options that modify its default behavior:
#'
#' * **`options(spicy.percent = "column")`**
#'   Sets the default percentage mode for all calls to `cross_tab()`.
#'   Valid values are `"none"`, `"row"`, and `"column"`.
#'   Equivalent to setting `percent = "column"` (or another choice) in each call.
#'
#' * **`options(spicy.simulate_p = TRUE)`**
#'   Enables Monte Carlo simulation for all Chi-squared tests by default.
#'   Equivalent to setting `simulate_p = TRUE` in every call.
#'
#' * **`options(spicy.rescale = TRUE)`**
#'   Automatically rescales weights so that total weighted N equals the raw N.
#'   Equivalent to setting `rescale = TRUE` in each call.
#'   Also read by [freq()], so one option governs both tabulators.
#'
#' These options are convenient for users who wish to enforce consistent
#' behavior across multiple calls: `spicy.percent` and `spicy.simulate_p`
#' apply to `cross_tab()`, and `spicy.rescale` applies to both
#' `cross_tab()` and `freq()`.
#' They can be disabled or reset by setting them to `NULL`:
#' `options(spicy.percent = NULL, spicy.simulate_p = NULL, spicy.rescale = NULL)`.
#'
#' Example:
#' ```r
#' options(spicy.simulate_p = TRUE, spicy.rescale = TRUE)
#' cross_tab(sochealth, smoking, education, weights = weight)
#' ```
#' @examples
#' # Basic crosstab
#' cross_tab(sochealth, smoking, education)
#'
#' # Column percentages
#' cross_tab(sochealth, smoking, education, percent = "column")
#'
#' # Weighted (rescaled)
#' cross_tab(sochealth, smoking, education, weights = weight, rescale = TRUE)
#'
#' # Grouped by sex
#' cross_tab(sochealth, smoking, education, by = sex)
#'
#' # Grouped by combination of variables
#' cross_tab(sochealth, smoking, education, by = interaction(sex, age_group))
#'
#' # Ordinal variables: auto-selects Kendall's Tau-b
#' cross_tab(sochealth, education, self_rated_health)
#'
#' # 2x2 table with Yates correction
#' cross_tab(sochealth, smoking, physical_activity, correct = TRUE)
#'
#' # APA-style p-value precision and European decimal mark
#' cross_tab(sochealth, smoking, education, decimal_mark = ",", p_digits = 4)
#'
#' @inheritSection freq Rounding
#' @export
cross_tab <- function(
  data,
  x,
  y = NULL,
  by = NULL,
  weights = NULL,
  rescale = FALSE,
  percent = c("none", "column", "row"),
  include_stats = TRUE,
  assoc_measure = c(
    "auto",
    "cramer_v",
    "phi",
    "gamma",
    "tau_b",
    "tau_c",
    "somers_d",
    "lambda",
    "none"
  ),
  assoc_ci = FALSE,
  correct = FALSE,
  simulate_p = FALSE,
  simulate_B = 2000,
  digits = NULL,
  output = c("default", "data.frame"),
  show_n = TRUE,
  decimal_mark = ".",
  p_digits = 3L,
  user_na = TRUE,
  styled
) {
  # Migration guard first, so old `styled =` calls get the actionable
  # replacement message before any other validation can fire.
  if (!missing(styled)) {
    abort_styled_defunct("cross_tab")
  }
  output <- match_tabulation_output(output, "cross_tab")
  # Internal shorthand: TRUE when the classed console object (margins,
  # metadata attributes, print method) is requested.
  console_output <- output == "default"

  if (missing(data)) {
    spicy_abort(
      "You must provide a dataset or a vector for `data`.",
      class = "spicy_invalid_input"
    )
  }
  .check_not_design(data, "cross_tab", expects = "a data.frame or a vector")
  .check_not_list(data, refuse_matrix = TRUE)

  # The language's typographic locale supplies the DEFAULT decimal
  # mark, the same way it does in `freq()`: an argument you type > the
  # locale > `"."`. The validation below then applies to the resolved
  # value, unchanged.
  if (missing(decimal_mark)) {
    loc <- .style_locale_defaults()
    if (!is.null(loc$decimal_mark)) {
      decimal_mark <- loc$decimal_mark
    }
  }

  if (
    !is.character(decimal_mark) ||
      length(decimal_mark) != 1L ||
      !decimal_mark %in% c(".", ",")
  ) {
    spicy_abort(
      "`decimal_mark` must be either `\".\"` or `\",\"`.",
      class = "spicy_invalid_input"
    )
  }
  p_digits <- as.integer(p_digits)
  if (length(p_digits) != 1L || is.na(p_digits) || p_digits < 1L) {
    spicy_abort(
      "`p_digits` must be a positive integer.",
      class = "spicy_invalid_input"
    )
  }
  validate_varlist_logical(user_na, "user_na")
  if (
    !is.numeric(simulate_B) ||
      length(simulate_B) != 1L ||
      !is.finite(simulate_B) ||
      simulate_B < 1L
  ) {
    spicy_abort(
      "`simulate_B` must be a positive integer.",
      class = "spicy_invalid_input"
    )
  }
  simulate_B <- as.integer(simulate_B)

  # `NULL` keeps the context-dependent default (resolved below once
  # `percent` is known); anything else must be a single non-negative
  # integer, matching freq() and the table_*() family.
  if (!is.null(digits)) {
    if (
      !is.numeric(digits) ||
        length(digits) != 1L ||
        !is.finite(digits) ||
        digits < 0 ||
        digits != as.integer(digits)
    ) {
      spicy_abort(
        "`digits` must be `NULL` or a single non-negative integer.",
        class = "spicy_invalid_input"
      )
    }
    digits <- as.integer(digits)
  }

  call_x <- substitute(x)
  call_y <- substitute(y)
  call_data <- substitute(data)
  call_by <- substitute(by)
  call_weights <- substitute(weights)
  .check_embraced_weights(rlang::enquo(weights), call_weights)

  is_vector_input <- !is.data.frame(data) &&
    is.null(dim(data)) &&
    (is.atomic(data) || is.factor(data))

  if (is.data.frame(data)) {
    if (missing(x)) {
      spicy_abort(
        "You must specify at least one variable name for `x` (e.g., cross_tab(data, x, y)).",
        class = "spicy_invalid_input"
      )
    }
    if (missing(y) || identical(call_y, quote(NULL))) {
      spicy_abort(
        "You must specify a `y` variable (e.g., cross_tab(data, x, y)).",
        class = "spicy_invalid_input"
      )
    }
    # A column is named unquoted. A string evaluates to itself, a constant
    # that the table would tabulate as one category, in silence.
    for (arg in c("x", "y", "by")) {
      e <- switch(arg, x = call_x, y = call_y, by = call_by)
      if (is.character(e)) {
        spicy_abort(
          c(
            sprintf(
              "`%s` must name a column of `data` unquoted, not the string %s.",
              arg,
              .quote_val(e[[1L]])
            ),
            "i" = sprintf(
              "Write the column without quotes: `%s = %s`.",
              arg,
              deparse1(as.name(e[[1L]]), backtick = TRUE)
            )
          ),
          class = "spicy_invalid_input"
        )
      }
    }
  }

  if (is_vector_input) {
    if (missing(x) || identical(call_x, quote(NULL))) {
      spicy_abort(
        "When using vector input, you must provide both x and y vectors of the same length (e.g., cross_tab(data$x, data$y)).",
        class = "spicy_invalid_input"
      )
    }
    if (length(data) != length(x)) {
      spicy_abort(
        "Vectors `x` and `y` must have the same length.",
        class = "spicy_invalid_data"
      )
    }
    # In vector mode the first two arguments already are the row and
    # column variables, so a third positional argument would be
    # dropped. Warn instead of silently ignoring it. `call_y` is the
    # unevaluated expression: the promise is never forced here.
    if (!(missing(y) || identical(call_y, quote(NULL)))) {
      spicy_warn(
        sprintf(
          "In vector mode, cross_tab(x_vector, y_vector, ...): the third argument `y` (%s) is ignored. The first two arguments are already the row and column variables.",
          rlang::as_label(call_y)
        ),
        class = "spicy_ignored_arg"
      )
    }
  }

  # Global options
  if (missing(simulate_p)) {
    simulate_p <- getOption("spicy.simulate_p", FALSE)
  }
  if (missing(rescale)) {
    rescale <- getOption("spicy.rescale", FALSE)
  }
  if (missing(percent)) {
    percent <- getOption("spicy.percent", "none")
  }

  percent <- spicy_match_arg(percent)
  assoc_measure <- spicy_match_arg(assoc_measure)
  if (is.null(digits)) {
    digits <- if (percent == "none") 0 else 1
  }

  # Capture original expressions to retrieve variable names.
  # Structural inspection only: symbols, `$` / `[[` / `[` column
  # references, and a recursive scan of call arguments (so
  # `factor(df$x)` yields "x"). When no name can be derived (inline
  # literal vectors like `factor(c("g1", "g2"))`), `get_var_name()`
  # falls back to a NEUTRAL placeholder ("x", "y", "by")
  # instead of deparsing: the previous terminal deparse could pluck a
  # DATA VALUE out of the expression and present it as the variable
  # name in titles and footers.
  find_var_name <- function(expr) {
    if (is.symbol(expr)) {
      nm <- as.character(expr)
      # An empty symbol is skipped before the recursion below, and no
      # other expression gives one.
      return(if (nzchar(nm)) nm else NULL) # nocov
    }

    if (is.call(expr)) {
      fn <- expr[[1]]

      if (identical(fn, as.name("$")) && length(expr) >= 3) {
        return(as.character(expr[[3]]))
      }

      if (identical(fn, as.name("[[")) && length(expr) >= 3) {
        idx <- expr[[3]]
        if (is.character(idx)) {
          return(idx)
        }
        if (is.symbol(idx)) {
          return(as.character(idx))
        }
      }

      # `df[, "col"]` / `df["col"]`: the last argument names the
      # column when it is a string literal.
      if (identical(fn, as.name("[")) && length(expr) >= 3) {
        idx <- expr[[length(expr)]]
        if (is.character(idx) && length(idx) == 1L) {
          return(idx)
        }
      }

      # The empty argument of `df[, 1]` is skipped: bound to the loop
      # variable, it would make `arg` a missing argument.
      args <- Filter(
        function(a) !identical(a, quote(expr = )),
        as.list(expr)[-1]
      )
      if (length(args) > 0) {
        for (arg in rev(args)) {
          nm <- find_var_name(arg)
          if (!is.null(nm) && nzchar(nm)) {
            return(nm)
          }
        }
      }
    }

    NULL
  }

  get_var_name <- function(expr, fallback = "x") {
    find_var_name(expr) %||% fallback
  }

  # The name of `by`: the factors of interaction() joined by " x ", each
  # read off the call (a comma inside one of them separates nothing).
  parse_by_name <- function(expr, vectors) {
    if (is.call(expr) && identical(expr[[1L]], as.name("interaction"))) {
      parts <- as.list(expr)[-1L]
      parts <- parts[!rlang::names2(parts) %in% c("drop", "sep", "lex.order")]
      parts <- vapply(parts, .reg_call_expr_text, character(1))
      paste(parts, collapse = " x ")
    } else if (vectors) {
      get_var_name(expr, "by")
    } else {
      gsub(".*\\$", "", gsub("\\s+", "", rlang::expr_text(expr)))
    }
  }

  make_levels <- function(v) {
    vals <- unique(v[!is.na(v)])
    # Short-circuit when there are fewer than two distinct values:
    # the result is already in sorted order and `sort()` would be a
    # no-op.
    if (length(vals) <= 1L) {
      return(vals)
    }
    tryCatch(sort(vals, method = "radix"), error = function(e) vals)
  }

  # Return `base` if it is not in `taken`; otherwise the first
  # `paste0(base, "_", i)` (i = 1, 2, ...) that is unused. Used to
  # pick a non-conflicting name for the internal "Total" / "n"
  # margin columns when the user's y-variable has a level whose
  # name happens to match one of those defaults.
  make_unique_col_name <- function(base, taken) {
    if (!base %in% taken) {
      return(base)
    }
    for (i in seq_len(99L)) {
      candidate <- paste0(base, "_", i)
      if (!candidate %in% taken) {
        return(candidate)
      }
    }
    # Defensive fallback: with 99 numbered suffixes already taken,
    # something pathological is going on; produce a guaranteed-unique
    # name from the system clock and move on.
    paste0(base, "_", as.integer(Sys.time())) # nocov
  }

  # Call mode detection
  is_vector_mode <- is_vector_input

  if (is_vector_mode) {
    # Vector mode : cross_tab(df$x, df$y, ...)
    x_vals <- data
    y_vals <- x # 2nd argument becomes y

    # Weight
    if (!is.null(weights)) {
      # Logical weights coerce naturally to 1/0 -- a common shorthand
      # for "include / exclude" weighting. Matches freq().
      if (is.logical(weights)) {
        weights <- as.numeric(weights)
      }
      if (!is.numeric(weights)) {
        spicy_abort(
          "When using vector input, `weights` must be a numeric or logical vector.",
          class = "spicy_invalid_input"
        )
      }
      if (length(weights) != length(x_vals)) {
        spicy_abort(
          "`weights` must have the same length as `x` and `y` in vector mode.",
          class = "spicy_invalid_data"
        )
      }
      w_vals <- weights
    } else {
      w_vals <- rep(1, length(x_vals))
    }

    # Management of by
    if (!is.null(by)) {
      by_vals <- by
      if (length(by_vals) != length(x_vals)) {
        spicy_abort(
          "`by` must be the same length as `x` when using vector input.",
          class = "spicy_invalid_data"
        )
      }
    } else {
      by_vals <- rep(NA, length(x_vals))
    }

    # Building a complete data.frame
    data <- data.frame(
      x_tmp = x_vals,
      y_tmp = y_vals,
      by_tmp = by_vals,
      w_tmp = w_vals,
      stringsAsFactors = FALSE
    )

    # Create quosures for the rest of the code
    x_expr <- rlang::new_quosure(rlang::sym("x_tmp"))
    y_expr <- rlang::new_quosure(rlang::sym("y_tmp"))
    by_expr <- if (all(is.na(by_vals))) {
      rlang::quo(NULL)
    } else {
      rlang::new_quosure(rlang::sym("by_tmp"))
    }
    w_expr <- rlang::new_quosure(rlang::sym("w_tmp"))

    x_name <- get_var_name(call_data, "x")
    y_name <- get_var_name(call_x, "y")

    if (!missing(by) && !identical(call_by, quote(NULL))) {
      by_name <- parse_by_name(call_by, vectors = TRUE)
    } else {
      by_name <- NULL
    }
  } else {
    x_expr <- rlang::enquo(x)
    y_expr <- rlang::enquo(y)
    by_expr <- rlang::enquo(by)
    w_expr <- rlang::enquo(weights)

    x_name <- tryCatch(rlang::as_name(x_expr), error = function(e) {
      get_var_name(rlang::get_expr(x_expr), "x")
    })
    y_name <- tryCatch(rlang::as_name(y_expr), error = function(e) {
      get_var_name(rlang::get_expr(y_expr), "y")
    })

    if (!rlang::quo_is_null(by_expr)) {
      by_name <- parse_by_name(rlang::quo_squash(by_expr), vectors = FALSE)
    } else {
      by_name <- NULL
    }
  }

  if (!rlang::quo_is_null(w_expr)) {
    w <- rlang::eval_tidy(w_expr, data)
    # integer64 weights would pass the is.numeric() guard below and
    # then be bit-reinterpreted by xtabs() into denormal garbage;
    # reject them before the numeric check. Matches freq().
    .check_integer64(w, "`weights`")
    # Logical weights coerce naturally to 1/0 -- a common shorthand
    # for "include / exclude" weighting. Matches freq().
    if (is.logical(w)) {
      w <- as.numeric(w)
    }
    if (!is.numeric(w)) {
      spicy_abort(
        "`weights` must be a numeric or logical vector.",
        class = "spicy_invalid_input"
      )
    }
    if (length(w) != nrow(data)) {
      spicy_abort(
        "`weights` must have the same length as the number of rows.",
        class = "spicy_invalid_data"
      )
    }
    if (any(!is.finite(w[!is.na(w)]))) {
      spicy_abort(
        "`weights` must contain only finite numeric values.",
        class = "spicy_invalid_input"
      )
    }
    if (any(w < 0, na.rm = TRUE)) {
      spicy_abort(
        "`weights` must be non-negative.",
        class = "spicy_invalid_input"
      )
    }
    if (anyNA(w)) {
      n_na <- sum(is.na(w))
      spicy_warn(
        sprintf(
          "%d NA value%s in `weights`; those observations are excluded from the table and from rescaling.",
          n_na,
          if (n_na > 1L) "s" else ""
        ),
        class = "spicy_dropped_na"
      )
      # Drop NA-weighted rows up front so they never reach `xtabs()` or
      # `complete.cases()` (where they would otherwise inflate
      # `n_complete` during rescale).
      keep <- !is.na(w)
      data <- data[keep, , drop = FALSE]
      w <- w[keep]
    }
  } else {
    w <- rep(1, nrow(data))
  }

  if (rescale && rlang::quo_is_null(w_expr)) {
    spicy_warn(
      "`rescale = TRUE` has no effect since no weights provided.",
      class = "spicy_ignored_arg"
    )
  }

  # The weights ride the data under a name none of its columns holds,
  # so that they never overwrite a variable of the table.
  w_col <- .unused_column_name("..spicy_w", names(data))
  data[[w_col]] <- w

  # Declared missing values (see the "Declared missing values" section
  # of ?freq): with `user_na = TRUE` declared codes become regular NA
  # (so they are excluded from levels, cells, and statistics exactly
  # like NA and disclosed in the note below); with `user_na = FALSE`
  # the declaration is dropped and the codes tabulate as categories.
  resolve_user_na <- function(v) {
    if (isTRUE(user_na)) .user_na_to_na(v) else .user_na_zap(v)
  }

  # Explicit NA levels (addNA(), factor(exclude = NULL),
  # forcats::fct_na_value_to_level()) are declared categories: the
  # analyst chose to tabulate missing as a level. Rename the NA level
  # to the literal "NA" label (the display freq() uses for the same
  # rows) so factor(levels = ...) and xtabs() keep those observations
  # as a table category instead of silently dropping them. If a
  # genuine "NA" string level already exists (pathological), pick the
  # first free "NA_<i>" so no two levels collide.
  promote_na_level <- function(v) {
    if (!is.factor(v)) {
      return(v)
    }
    lv <- levels(v)
    if (!anyNA(lv)) {
      return(v)
    }
    label <- "NA"
    i <- 0L
    while (label %in% lv) {
      i <- i + 1L
      label <- paste0("NA_", i)
    }
    lv[is.na(lv)] <- label
    levels(v) <- lv
    v
  }

  x_all_raw <- rlang::eval_tidy(x_expr, data)
  y_all_raw <- rlang::eval_tidy(y_expr, data)
  # bit64::integer64 passes is.numeric() but its payload is raw int64
  # bit patterns: make_levels() / xtabs() would silently tabulate
  # garbage. Reject loudly with the conversion named.
  .check_integer64(x_all_raw, "`x`")
  .check_integer64(y_all_raw, "`y`")
  full_x_levels <- make_levels(promote_na_level(resolve_user_na(x_all_raw)))
  full_y_levels <- make_levels(promote_na_level(resolve_user_na(y_all_raw)))
  # A level of `y` heads its column, and the empty string heads nothing:
  # the table printed "V1" over it and left its margin cell empty. Refused,
  # as the family refuses it in a `by`. A level of `x` is a row, shown as
  # it is.
  .check_grouping_named(
    as.character(full_y_levels),
    sprintf("`y` (`%s`)", y_name),
    named = "A level of `y` heads its column"
  )

  make_named_row <- function(template_df, values) {
    row <- as.list(rep(NA, ncol(template_df)))
    names(row) <- names(template_df)

    nm <- names(values)
    for (i in seq_along(values)) {
      key <- nm[[i]]
      if (nzchar(key) && key %in% names(row)) {
        row[[key]] <- values[[i]]
      }
    }

    out <- as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
    rownames(out) <- NULL
    out
  }

  append_rows <- function(df, rows) {
    if (inherits(rows, "data.frame")) {
      rows <- list(rows)
    }
    rows <- rows[!vapply(rows, is.null, logical(1))]
    out <- do.call(rbind, c(list(df), rows))
    rownames(out) <- NULL
    out
  }

  # Rows lost before grouping because `by` is NA (split() drops them
  # from every group). Filled in the by-branch below; read lazily by
  # compute_ctab() when it assembles each table's disclosure note.
  n_by_dropped <- 0L

  compute_ctab <- function(df, group_label = NULL) {
    x_val_raw <- rlang::eval_tidy(x_expr, df)
    y_val_raw <- rlang::eval_tidy(y_expr, df)
    # Declared-missing masks BEFORE the user_na transform (needed for
    # the disclosure note); all-FALSE when user_na = FALSE, where the
    # declared codes stay in the table as categories.
    mask_x <- if (user_na) {
      .user_na_mask(x_val_raw)
    } else {
      logical(length(x_val_raw))
    }
    mask_y <- if (user_na) {
      .user_na_mask(y_val_raw)
    } else {
      logical(length(y_val_raw))
    }
    x_val <- promote_na_level(resolve_user_na(x_val_raw))
    y_val <- promote_na_level(resolve_user_na(y_val_raw))
    w_val <- df[[w_col]]

    df_sub <- data.frame(
      x_val = factor(x_val, levels = full_x_levels),
      y_val = factor(y_val, levels = full_y_levels),
      w_val = w_val,
      stringsAsFactors = FALSE
    )

    # Rescale weights on complete cases only (NA rows are dropped by xtabs)
    if (rescale && !rlang::quo_is_null(w_expr)) {
      complete <- complete.cases(df_sub[, c("x_val", "y_val", "w_val")])
      n_complete <- sum(complete)
      w_sum_complete <- sum(df_sub$w_val[complete], na.rm = TRUE)
      if (!is.finite(w_sum_complete) || w_sum_complete <= 0) {
        spicy_abort(
          "`rescale = TRUE` requires a strictly positive sum of weights.",
          class = "spicy_invalid_input"
        )
      }
      df_sub$w_val <- df_sub$w_val * n_complete / w_sum_complete
    }

    tab_full <- stats::xtabs(w_val ~ x_val + y_val, data = df_sub)

    total_n <- sum(tab_full, na.rm = TRUE)

    tab_perc <- switch(
      percent,
      "row" = prop.table(tab_full, 1) * 100,
      "column" = prop.table(tab_full, 2) * 100,
      "none" = tab_full
    )
    tab_perc[is.nan(tab_perc)] <- 0

    df_out <- as.data.frame.matrix(
      round(tab_perc, digits),
      stringsAsFactors = FALSE
    )

    # Resolve unique internal column names BEFORE prepending the
    # row-identifier or appending margin columns. Three names are
    # spicy-internal: "Values" (the row-identifier column, always
    # added), "Total" (the margin column, added to the console object
    # only), and "n" (the sample-size column, added to the console
    # object only when percent = "row" and show_n = TRUE). When a
    # y-variable level already occupies one of those names (e.g.
    # "n" from a y/n answer coding, "Total" from a literal "Total"
    # category, "Values" from an unusual but possible y-level), the
    # default name would silently overwrite the user's column or
    # the row-identifier label. spicy auto-picks the first
    # non-colliding alternative (`"Values_1"`, `"Total_1"`,
    # `"n_1"`, then `_2`, `_3`, ...) so the user's data column is
    # preserved intact and the function still produces a usable
    # table. A single `spicy_renamed_column` warning at the end
    # lists every rename that happened so the user can revert by
    # renaming the conflicting level upstream.
    y_level_cols <- names(df_out)
    identifier_col <- make_unique_col_name("Values", y_level_cols)
    total_col <- make_unique_col_name(
      "Total",
      c(y_level_cols, identifier_col)
    )
    # The count of cases is lowercase n, the label of the catalog.
    n_label <- spicy_str("header_n_lower")
    n_col <- if (console_output && percent == "row" && show_n) {
      make_unique_col_name(
        n_label,
        c(y_level_cols, identifier_col, total_col)
      )
    } else {
      n_label
    }

    df_out <- data.frame(
      stats::setNames(list(rownames(df_out)), identifier_col),
      df_out,
      row.names = NULL,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    renamed <- character()
    if (identifier_col != "Values") {
      renamed <- c(
        renamed,
        sprintf("\"Values\" (row identifier) -> \"%s\"", identifier_col)
      )
    }
    if (console_output && total_col != "Total") {
      renamed <- c(
        renamed,
        sprintf("\"Total\" (margin) -> \"%s\"", total_col)
      )
    }
    if (
      console_output &&
        percent == "row" &&
        show_n &&
        n_col != n_label
    ) {
      renamed <- c(
        renamed,
        sprintf("\"%s\" (sample size) -> \"%s\"", n_label, n_col)
      )
    }
    if (length(renamed) > 0L) {
      spicy_warn(
        c(
          sprintf(
            "y-variable level(s) collide with cross_tab() reserved column name(s); auto-renamed: %s.",
            paste(renamed, collapse = "; ")
          ),
          "i" = "Rename the conflicting y-level(s) (e.g. `factor(y, levels = c(\"Yes\", \"No\"))` instead of `c(\"y\", \"n\")`) to restore the default labels."
        ),
        class = "spicy_renamed_column"
      )
    }

    if (console_output) {
      if (percent == "column") {
        total_values <- colSums(tab_perc, na.rm = TRUE)
        n_values <- colSums(tab_full, na.rm = TRUE)

        df_out[[total_col]] <- round(
          rowSums(tab_full, na.rm = TRUE) / sum(tab_full) * 100,
          digits
        )

        total_row <- make_named_row(
          df_out,
          c(
            stats::setNames(list("Total"), identifier_col),
            as.list(round(total_values, digits)),
            stats::setNames(list(100), total_col)
          )
        )
        n_row <- if (show_n) {
          make_named_row(
            df_out,
            c(
              stats::setNames(list(n_label), identifier_col),
              as.list(round(n_values, 0)),
              stats::setNames(list(sum(tab_full)), total_col)
            )
          )
        } else {
          NULL
        }

        df_out <- append_rows(df_out, list(total_row, n_row))
      } else if (percent == "row") {
        df_out[[total_col]] <- round(rowSums(tab_perc, na.rm = TRUE), digits)
        if (show_n) {
          df_out[[n_col]] <- as.numeric(rowSums(tab_full, na.rm = TRUE))
        }

        col_tot <- colSums(tab_full, na.rm = TRUE)
        col_perc <- round(col_tot / sum(col_tot) * 100, digits)
        names(col_perc) <- names(col_tot)

        total_values <- c(
          stats::setNames(list("Total"), identifier_col),
          as.list(col_perc),
          stats::setNames(list(100), total_col)
        )
        if (show_n) {
          total_values <- c(
            total_values,
            stats::setNames(list(sum(tab_full)), n_col)
          )
        }
        total_row <- make_named_row(df_out, total_values)

        df_out <- append_rows(df_out, total_row)
      } else {
        # Margins come from the UNROUNDED weighted table and are
        # rounded once at display time (round-of-sum). Summing the
        # already-rounded cells instead (sum-of-rounds, the previous
        # behavior) printed fractional-weight margins that
        # contradicted both the true totals and the N row the percent
        # tables derive from the same data.
        df_out[[total_col]] <- as.numeric(rowSums(tab_full, na.rm = TRUE))
        grand_total <- make_named_row(
          df_out,
          c(
            stats::setNames(list("Total"), identifier_col),
            as.list(colSums(tab_full, na.rm = TRUE)),
            stats::setNames(list(sum(tab_full)), total_col)
          )
        )
        df_out <- append_rows(df_out, grand_total)
      }
    }

    note <- NULL
    tab_stats <- tab_full
    tab_stats <- tab_stats[
      rowSums(tab_stats) > 0,
      colSums(tab_stats) > 0,
      drop = FALSE
    ]
    pruned <- !identical(dim(tab_stats), dim(tab_full))
    if (include_stats && all(dim(tab_stats) > 1)) {
      # Yates correction only meaningful for 2x2 tables
      correct_used <- isTRUE(correct) && all(dim(tab_stats) == c(2, 2))
      if (isTRUE(correct) && !correct_used) {
        spicy_warn(
          sprintf(
            "`correct = TRUE` ignored: Yates continuity correction only applies to 2x2 tables (this %dx%d table is not).",
            nrow(tab_stats),
            ncol(tab_stats)
          ),
          class = "spicy_ignored_arg"
        )
      }
      chi <- suppressWarnings(stats::chisq.test(
        tab_stats,
        correct = correct_used,
        simulate.p.value = simulate_p,
        B = simulate_B
      ))

      chi2 <- as.numeric(chi$statistic)
      df_ <- as.numeric(chi$parameter)
      pval <- as.numeric(chi$p.value)

      # Resolve association measure
      assoc_choice <- assoc_measure
      if (assoc_choice == "auto") {
        both_ordered <- is.ordered(x_val) && is.ordered(y_val)
        assoc_choice <- if (both_ordered) "tau_b" else "cramer_v"
      }

      # Compute association measure
      assoc_result <- NULL
      assoc_name <- NULL
      if (assoc_choice != "none") {
        # One registry key per measure: this note, the
        # `table_categorical()` column header and the `assoc_measures()`
        # row label must name the same statistic the same way.
        assoc_labels <- c(
          cramer_v = spicy_str("stat_cramer_v"),
          phi = spicy_str("stat_phi"),
          gamma = spicy_str("stat_gamma"),
          tau_b = spicy_str("stat_tau_b"),
          tau_c = spicy_str("stat_tau_c"),
          somers_d = spicy_str("stat_somers_d"),
          lambda = spicy_str("stat_lambda")
        )
        # No `suppressWarnings()` blanket here: the measures emit only
        # classed spicy warnings (chisq.test noise is already muffled
        # inside them), and those must reach the caller -- same policy
        # as `assoc_measures()`. Classed spicy errors are the
        # measures' documented contract (e.g. `phi()` refuses a
        # non-2x2 table) and must surface too: swallowing them used to
        # leave a silent all-NA association column (audit phase 2,
        # finding 31; pre-1.0 doctrine prefers a hard error over a
        # silent NA). Only unclassed errors degrade to "no
        # association line".
        assoc_out <- tryCatch(
          switch(
            assoc_choice,
            cramer_v = cramer_v(tab_stats, detail = TRUE),
            phi = phi(tab_stats, detail = TRUE),
            gamma = gamma_gk(tab_stats, detail = TRUE),
            tau_b = kendall_tau_b(tab_stats, detail = TRUE),
            tau_c = kendall_tau_c(tab_stats, detail = TRUE),
            somers_d = somers_d(tab_stats, "symmetric", detail = TRUE),
            lambda = lambda_gk(tab_stats, "symmetric", detail = TRUE)
          ),
          error = function(e) {
            if (inherits(e, "spicy_error")) {
              stop(e)
            }
            NULL
          }
        )
        if (!is.null(assoc_out)) {
          assoc_result <- assoc_out
          assoc_name <- assoc_labels[[assoc_choice]]
        }
      }

      estimate <- if (!is.null(assoc_result)) {
        assoc_result[["estimate"]]
      } else {
        NA_real_
      }

      # Reuse the shared formatting helpers from `R/table_helpers.R` so
      # that `cross_tab()` matches the APA-style p-value notation
      # (`<.001`, no leading zero), the configured `decimal_mark` and
      # the locale-aware CI bracket separator used by `table_*()`.
      p_formatted <- format_p_value(
        pval,
        decimal_mark = decimal_mark,
        digits = p_digits,
        # Under a comma the leading zero stays: `p = ,659` is a form
        # the SI brochure forbids (BIPM, 9th edition, section 5.4.4),
        # and the reporting families never write it because a French
        # locale carries `p_style = "standard"` with the mark. The
        # pair has no style layer to carry it, so the MARK does --
        # whether it comes from the language or from the argument.
        # Under a point nothing moves: `.659` is the APA default.
        leading_zero = if (identical(decimal_mark, ",")) TRUE else NULL
      )
      p_str <- if (substring(p_formatted, 1L, 1L) == "<") {
        # The template writes the "<" and its spacing ("p < .001").
        spicy_fmt("note_p_prefix_lt", substring(p_formatted, 2L))
      } else {
        spicy_fmt("note_p_prefix_eq", p_formatted) # "p = .045"
      }

      chi2_str <- if (is.nan(chi2) || is.na(chi2)) {
        "NA" # nocov
      } else {
        format_number(chi2, digits = 1L, decimal_mark = decimal_mark)
      }
      note <- paste0(
        spicy_fmt("test_chisq", df_, chi2_str, p_str),
        if (simulate_p) spicy_str("note_chisq_simulated")
      )

      if (!is.null(assoc_name) && !is.na(estimate)) {
        est_str <- format_number(
          estimate,
          digits = 2L,
          decimal_mark = decimal_mark
        )
        assoc_line <- spicy_fmt("note_kv_pair", assoc_name, est_str)
        if (isTRUE(assoc_ci) && !is.null(assoc_result)) {
          ci_lo <- assoc_result[["ci_lower"]]
          ci_hi <- assoc_result[["ci_upper"]]
          if (!is.na(ci_lo) && !is.na(ci_hi)) {
            assoc_line <- paste0(
              assoc_line,
              spicy_str("note_assoc_ci"),
              format_number(
                ci_lo,
                digits = 2L,
                decimal_mark = decimal_mark,
                signed_zero = TRUE
              ),
              .ci_sep_between(
                ci_bracket_separator(decimal_mark),
                ci_lo,
                ci_hi
              ),
              format_number(
                ci_hi,
                digits = 2L,
                decimal_mark = decimal_mark,
                signed_zero = TRUE
              ),
              "]"
            )
          }
        }
        note <- paste0(note, "\n", assoc_line)
      }

      if (isTRUE(correct_used)) {
        note <- paste0(note, "\n", spicy_str("note_yates_applied"))
      }
      if (pruned) {
        note <- paste0(
          note,
          "\n",
          spicy_fmt(
            "note_stats_subtable",
            nrow(tab_stats),
            ncol(tab_stats)
          )
        )
      }

      # Store numeric attributes
      attr(df_out, "chi2") <- chi2
      attr(df_out, "df") <- df_
      attr(df_out, "p_value") <- pval
      attr(df_out, "assoc_measure") <- assoc_name
      attr(df_out, "assoc_value") <- estimate
      attr(df_out, "assoc_result") <- assoc_result

      expected <- chi$expected
      small5 <- sum(expected < 5, na.rm = TRUE)
      small1 <- sum(expected < 1, na.rm = TRUE)
      prop5 <- small5 / length(expected)
      if ((prop5 > 0.20 || small1 > 0) && !simulate_p) {
        # The note's own numbers follow the mark too: a table whose
        # cells read "66,7" cannot say "66.7" one line below. They
        # reach `sprintf("%s")` as `round()`ed doubles, so
        # `.mark_decimal()` renders them exactly as `as.character()`
        # did -- under a point the note does not move by a byte.
        min_exp <- .mark_decimal(
          round(min(expected, na.rm = TRUE), 2),
          decimal_mark
        )
        note <- paste0(
          note,
          "\n",
          spicy_str("note_warning_prefix"),
          spicy_fmt(
            "note_expected_lt5",
            small5,
            if (small5 > 1) "s" else "",
            .mark_decimal(round(prop5 * 100, 1), decimal_mark)
          ),
          if (small1 > 0) {
            paste0(
              " ",
              spicy_fmt(
                "note_expected_lt1",
                small1,
                if (small1 > 1) "s" else ""
              )
            )
          },
          spicy_fmt("note_min_expected", min_exp),
          spicy_fmt(
            "note_expected_advice",
            "`simulate_p = TRUE`",
            "`options(spicy.simulate_p = TRUE)`"
          )
        )
      }
    }

    perc_label <- switch(
      percent,
      "row" = spicy_str("title_percent_row"),
      "column" = spicy_str("title_percent_column"),
      "none" = spicy_str("title_percent_none")
    )
    title <- spicy_fmt(
      "title_crosstab",
      x_name,
      # `y` is required and its name falls back on "y": never NULL.
      if (!is.null(y_name)) spicy_fmt("title_crosstab_by", y_name) else "", # nocov
      perc_label
    )
    if (!is.null(group_label)) {
      title <- spicy_fmt("title_crosstab_group", title, by_name, group_label)
    }

    # Add weighting information to the note when applicable
    if (!rlang::quo_is_null(w_expr) && !isTRUE(all(w == 1))) {
      # The rule of the regression note: `d$w` reads `w`, an expression as
      # written, so that `w * 2` is not said to be `w`. Values put in the
      # call by do.call() have no name.
      w_call <- if (is_vector_mode) call_weights else rlang::quo_squash(w_expr)
      w_name <- .reg_call_expr_text(w_call)
      w_text <- if (is.na(w_name)) {
        spicy_str("note_weight_applied")
      } else {
        spicy_fmt("note_weight", w_name)
      }
      if (isTRUE(rescale)) {
        w_text <- paste0(w_text, spicy_str("note_weight_rescaled"))
      }

      # Append to the existing note or create a new one
      if (is.null(note) || note == "") {
        note <- w_text
      } else {
        note <- paste0(note, "\n", w_text)
      }
    }

    # NA disclosure: xtabs() silently excludes rows where x or y is NA.
    # Report the per-variable counts in the table note (same wording as
    # table_categorical()'s "Missing values removed" convention), naming
    # only the variables that actually lost observations. Regular NA
    # and declared missing values get separate lines so the reader can
    # tell metadata-driven exclusions from plain missingness.
    sys_na_x <- is.na(x_val) & !mask_x
    sys_na_y <- is.na(y_val) & !mask_y
    n_na_x <- sum(sys_na_x)
    n_na_y <- sum(sys_na_y)
    na_parts <- character(0)
    if (n_na_x > 0L) {
      na_parts <- c(na_parts, spicy_fmt("note_missing_item", x_name, n_na_x))
    }
    if (n_na_y > 0L) {
      na_parts <- c(na_parts, spicy_fmt("note_missing_item", y_name, n_na_y))
    }
    # The rows a missing `by` removed from every table close the list.
    if (n_by_dropped > 0L) {
      na_parts <- c(
        na_parts,
        spicy_fmt("note_missing_item", by_name, n_by_dropped)
      )
    }
    if (length(na_parts) > 0L) {
      # With NAs on BOTH variables the per-variable counts overlap
      # (a row missing both is counted in each), so a reader summing
      # them overstates the loss. Disclose the deduplicated row count
      # once -- the SPSS Case Processing Summary convention. With a
      # single affected variable, values = rows and the suffix would
      # be noise. The rows of a missing `by` add to that count: split()
      # took them out before `x` and `y` were counted here, so they
      # never overlap with theirs.
      na_suffix <- ""
      if (n_na_x > 0L && n_na_y > 0L) {
        n_rows_na <- sum(sys_na_x | sys_na_y) + n_by_dropped
        na_suffix <- spicy_fmt("note_missing_rows_total", n_rows_na)
      }
      na_text <- paste0(
        spicy_str("note_missing_removed"),
        .join_note_vars(na_parts),
        na_suffix,
        "."
      )
      if (is.null(note) || note == "") {
        note <- na_text
      } else {
        note <- paste0(note, "\n", na_text)
      }
    }
    # Declared-missing disclosure (user_na = TRUE): same grammar as the
    # regular-NA line, one shared wording across the tabulators.
    n_user_x <- sum(mask_x)
    n_user_y <- sum(mask_y)
    user_parts <- character(0)
    if (n_user_x > 0L) {
      user_parts <- c(
        user_parts,
        spicy_fmt("note_missing_item", x_name, n_user_x)
      )
    }
    if (n_user_y > 0L) {
      user_parts <- c(
        user_parts,
        spicy_fmt("note_missing_item", y_name, n_user_y)
      )
    }
    if (length(user_parts) > 0L) {
      user_suffix <- ""
      if (n_user_x > 0L && n_user_y > 0L) {
        user_suffix <- spicy_fmt(
          "note_missing_rows_total",
          sum(mask_x | mask_y)
        )
      }
      user_text <- paste0(
        spicy_str("note_declared_missing_removed"),
        .join_note_vars(user_parts),
        user_suffix,
        "."
      )
      if (is.null(note) || note == "") {
        note <- user_text
      } else {
        note <- paste0(note, "\n", user_text)
      }
    }

    attr(df_out, "title") <- title
    attr(df_out, "note") <- note
    attr(df_out, "n_total") <- total_n
    attr(df_out, "digits") <- digits
    attr(df_out, "decimal_mark") <- decimal_mark
    attr(df_out, "language") <- .spicy_language_code()
    attr(df_out, "p_digits") <- p_digits
    # The percentage mode drives the default number of decimals in
    # `print.spicy_cross_table()`. Carried as a KEY, never re-read from the
    # title text: a title is a display string and may be translated (or may
    # legitimately contain a "%" coming from a variable name).
    attr(df_out, "percent_mode") <- percent
    # Mark the n row / n column position robustly (string-matching on
    # `Values == "n"` would collide with a user-level literally named
    # "n", e.g. y/n factors).
    attr(df_out, "n_row_idx") <- if (
      console_output && percent == "column" && show_n
    ) {
      nrow(df_out)
    } else {
      NA_integer_
    }
    attr(df_out, "n_col_name") <- if (
      console_output && percent == "row" && show_n
    ) {
      n_col
    } else {
      NA_character_
    }
    # Tell `spicy_print_table()` exactly where the Total row sits so it
    # does not have to grep the formatted text (and therefore never
    # mis-fires when a user category is literally named "Total").
    attr(df_out, "total_row_idx") <- if (console_output) {
      n_row_added <- console_output && percent == "column" && show_n
      total_idx <- nrow(df_out) - as.integer(n_row_added)
      if (total_idx >= 1L) total_idx else NULL # nocov
    } else {
      NULL
    }

    num_cols <- vapply(df_out, is.numeric, logical(1))
    if (any(num_cols)) {
      df_out[num_cols] <- lapply(df_out[num_cols], function(col) {
        col[is.nan(col)] <- NA_real_
        col
      })
    }
    df_out
  }

  if (!rlang::quo_is_null(by_expr)) {
    # Declared-missing group values follow the same `user_na` contract
    # as x and y: with the default they are missing (no group is
    # formed, rows counted in the removal note); with user_na = FALSE
    # they define groups like any other value.
    by_vals <- resolve_user_na(rlang::eval_tidy(by_expr, data))
    # A group named by the empty string is named nowhere: split() lost its
    # rows without a word. Refused, as the family refuses it.
    .check_grouping_named(
      as.character(by_vals),
      sprintf("`by` (`%s`)", by_name),
      named = "A level of `by` names its table in the title"
    )
    # split() drops NA-by rows from every group; disclose the loss in
    # each table's note (read by compute_ctab through its closure).
    n_by_dropped <- sum(is.na(by_vals))

    if (is.factor(by_vals)) {
      f <- droplevels(by_vals)
    } else {
      unique_vals_by <- unique(by_vals)
      unique_levels <- if (length(unique_vals_by) > 1L) {
        sort(unique_vals_by, na.last = TRUE, method = "radix")
      } else {
        unique_vals_by
      }
      f <- factor(by_vals, levels = unique_levels)
    }

    split_data <- split(data, f, drop = TRUE)[levels(f)]
    split_data <- split_data[!vapply(split_data, is.null, logical(1))]

    level_names <- names(split_data)
    tables <- Map(
      function(df, lvl) compute_ctab(df, lvl),
      split_data,
      level_names
    )
    names(tables) <- level_names

    if (console_output) {
      tables <- lapply(tables, function(tt) {
        class(tt) <- c("spicy_cross_table", "spicy_table", class(tt))
        tt
      })
      class(tables) <- c("spicy_cross_table_list", class(tables))
    } else {
      tables <- lapply(tables, strip_spicy_table_attrs)
    }
    return(tables)
  } else {
    out <- compute_ctab(data)
  }

  if (console_output) {
    class(out) <- c("spicy_cross_table", "spicy_table", class(out))
    out
  } else {
    strip_spicy_table_attrs(out)
  }
}


# Internal: return `df` as a genuinely plain data.frame -- the
# `output = "data.frame"` contract. Drops every spicy metadata
# attribute (title, note, n_total, chi2, p_value, assoc_*, ...) the
# same way freq()'s plain branch never attaches them. Programmatic
# access to the statistics goes through the attributes of the default
# console object.
strip_spicy_table_attrs <- function(df) {
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  keep <- c("names", "row.names", "class")
  for (a in setdiff(names(attributes(out)), keep)) {
    attr(out, a) <- NULL
  }
  out
}


# Internal: classed validation for the `output` argument shared by
# freq() and cross_tab(). The two tabulators support the console
# object ("default") and the plain-data.frame payload ("data.frame"),
# named after the same values in the table_*() family so a single
# `output` vocabulary covers the whole package. The rendered-engine
# values the table_*() family also accepts (tinytable, gt, flextable,
# ...) are recognized here only to produce a more specific error;
# they may be wired up later but are refused today.
match_tabulation_output <- function(output, fn_name) {
  choices <- c("default", "data.frame")

  # The unevaluated signature default (the full choices vector)
  # resolves to its first element, exactly like match.arg().
  if (identical(output, choices)) {
    return(choices[[1L]])
  }
  if (
    is.character(output) &&
      length(output) == 1L &&
      !is.na(output) &&
      output %in% choices
  ) {
    return(output)
  }

  engine_values <- c(
    "long",
    "tinytable",
    "gt",
    "flextable",
    "excel",
    "clipboard",
    "word"
  )
  engine_hint <- if (
    is.character(output) &&
      length(output) == 1L &&
      !is.na(output) &&
      output %in% engine_values
  ) {
    c(
      "i" = sprintf(
        "output = \"%s\" is only available in the table_*() functions (e.g. table_categorical()).",
        output
      )
    )
  } else {
    NULL
  }

  spicy_abort(
    c(
      sprintf(
        "`output` must be \"default\" or \"data.frame\" in `%s()`.",
        fn_name
      ),
      "i" = "\"default\" returns the console table object (prints as ASCII).",
      "i" = "\"data.frame\" returns a plain data.frame.",
      engine_hint
    ),
    class = "spicy_invalid_input"
  )
}


# Internal: hard migration error for the removed `styled` argument of
# freq() and cross_tab() (replaced by `output` in spicy 0.13.0).
# `styled` survives as a default-less formal in both signatures purely
# so that old `styled =` calls land here and get the actionable
# replacement message instead of R's bare "unused argument" error.
abort_styled_defunct <- function(fn_name) {
  spicy_abort(
    c(
      sprintf(
        "The `styled` argument of `%s()` is defunct: use `output` instead.",
        fn_name
      ),
      "i" = "Replace `styled = TRUE` with `output = \"default\"` (the default).",
      "i" = "Replace `styled = FALSE` with `output = \"data.frame\"`."
    ),
    class = c("spicy_defunct", "spicy_invalid_input")
  )
}


#' Internal print method for lists of cross-tab tables
#'
#' @description
#' Prints each element of a `spicy_cross_table_list` object on its own,
#' inserting a blank line between tables.
#'
#' @name print.spicy_cross_table_list
#'
#' @param x A `spicy_cross_table_list` object.
#' @param ... Additional arguments passed to individual print methods.
#'
#' @return Invisibly returns `x`.
#'
#' @keywords internal
#' @export
print.spicy_cross_table_list <- function(x, ...) {
  n <- length(x)
  for (i in seq_len(n)) {
    print(x[[i]], ...)
    if (i < n) cat("\n")
  }
  invisible(x)
}


#' @title Print method for spicy_cross_table objects
#' @description
#' Prints a formatted SPSS-like crosstable created by [cross_tab()].
#'
#' @param x A `spicy_cross_table` object.
#' @param digits Optional integer; number of decimal places to display
#'   for cell values. Defaults to the value stored in the object.
#' @param decimal_mark Optional character (`"."` or `","`) used as the
#'   decimal mark. Defaults to the value stored in the object.
#' @param ... Additional arguments passed to internal formatting functions.
#'
#' @return Invisibly returns `x`.
#'
#' @keywords internal
#' @export
print.spicy_cross_table <- function(
  x,
  digits = NULL,
  decimal_mark = NULL,
  ...
) {
  # In the language the table was built in (`.language_pin()`).
  lang_old <- .language_pin(x)
  on.exit(.language_unpin(lang_old), add = TRUE)
  if (!is.null(digits)) {
    if (
      !is.numeric(digits) ||
        length(digits) != 1L ||
        !is.finite(digits) ||
        digits < 0 ||
        digits != as.integer(digits)
    ) {
      spicy_abort(
        "`digits` must be a single non-negative integer.",
        class = "spicy_invalid_input"
      )
    }
    digits <- as.integer(digits)
  }
  title <- attr(x, "title")
  digits_attr <- attr(x, "digits")
  decimal_mark_attr <- attr(x, "decimal_mark")
  percent_mode <- attr(x, "percent_mode")

  if (is.null(digits)) {
    digits <- if (!is.null(digits_attr)) {
      digits_attr
    } else if (!is.null(percent_mode)) {
      # Percentages get one decimal, raw counts none. Read from the KEY
      # `cross_tab()` stored, not from a "%" in the displayed title.
      if (identical(percent_mode, "none")) 0 else 1
    } else if (grepl("%", title)) {
      # Objects rebuilt from the plain-data.frame payload have no
      # `percent_mode`; they keep the historical text probe.
      1
    } else {
      0
    }
  }
  if (is.null(decimal_mark)) {
    decimal_mark <- if (!is.null(decimal_mark_attr)) decimal_mark_attr else "."
  }

  df_display <- x

  # Robust N row / N column markers (set by `cross_tab()`).
  n_row_idx <- attr(x, "n_row_idx")
  is_n_row <- if (
    !is.null(n_row_idx) && length(n_row_idx) == 1L && !is.na(n_row_idx)
  ) {
    seq_len(nrow(df_display)) == as.integer(n_row_idx)
  } else {
    rep(FALSE, nrow(df_display))
  }
  n_col_name <- attr(x, "n_col_name")
  has_n_col <- !is.null(n_col_name) &&
    length(n_col_name) == 1L &&
    !is.na(n_col_name) &&
    n_col_name %in% names(df_display)

  df_display[] <- Map(
    function(col, name) {
      if (is.numeric(col)) {
        formatted <- if (has_n_col && name == n_col_name) {
          # N column: always integers
          .fmt_count(col, decimal_mark = decimal_mark)
        } else if (identical(percent_mode, "none")) {
          # A table of counts: every cell is one.
          .fmt_count(col, digits = digits, decimal_mark = decimal_mark)
        } else if (any(is_n_row)) {
          # N row: integers for that row, decimals elsewhere
          ifelse(
            is_n_row,
            .fmt_count(col, decimal_mark = decimal_mark),
            format_number(col, digits = digits, decimal_mark = decimal_mark)
          )
        } else {
          format_number(col, digits = digits, decimal_mark = decimal_mark)
        }
        ifelse(is.na(col), NA, formatted)
      } else {
        col
      }
    },
    df_display,
    names(df_display)
  )

  # The row-identifier column keeps the key "Values" as its name; the
  # header the reader sees is the label, as in freq(). A y-level that
  # already holds the label keeps the key, so no two headers print alike.
  values_label <- spicy_str("label_values")
  if (
    identical(names(df_display)[1L], "Values") &&
      !values_label %in% names(df_display)[-1L]
  ) {
    names(df_display)[1L] <- values_label
  }

  spicy_print_table(
    df_display,
    padding = 2L,
    first_column_line = TRUE,
    row_total_line = TRUE,
    bottom_line = FALSE,
    ...
  )

  invisible(x)
}
