#' Generate a comprehensive summary of the variables
#'
#' @description
#' `varlist()` lists the variables of a data frame and extracts
#' essential metadata: variable names, labels, summary values,
#' classes, number of distinct values, number of valid (non-missing)
#' observations, and number of missing values. Tidyselect-style
#' selectors can be supplied to pick or reorder columns dynamically.
#'
#' @details
#' In an interactive session (RStudio, Positron, ...), the summary
#' opens in the Viewer pane with a contextual title like
#' `vl: sochealth`. If the data frame has been transformed or
#' subsetted, the title is suffixed with `*` (e.g. `vl: sochealth*`);
#' anonymous or ambiguous calls fall back to `vl: <data>`. Pass
#' `tbl = TRUE` to return a tibble instead.
#'
#' The default `factor_levels = "observed"` mirrors what is actually
#' in the data; [code_book()] defaults to `"all"` to document the
#' declared schema. See `r spicy:::.arg_link("factor_levels")` to override
#' either default.
#'
#' @aliases vl
#'
#' @param x A data frame, or a transformation of one.
#' @param ... Optional tidyselect-style column selectors (e.g.
#'   `starts_with("var")`, `where(is.numeric)`, etc.). Columns can be selected
#'   or reordered, but renaming selections is not supported.
#'
#' @param values Logical. If `FALSE` (the default), displays a compact summary
#'   of the variable's values. For numeric, character, date/time, labelled, and
#'   factor variables, all unique non-missing values are shown when there are
#'   at most four; otherwise the first three values, an ellipsis (`...`), and
#'   the last value are shown. Values are sorted when appropriate (e.g.,
#'   numeric, character, date).
#'   For factors, `factor_levels` controls whether observed or all declared
#'   levels are shown; level order is preserved.
#'   For labelled variables, prefixed labels are displayed via
#'   `labelled::to_factor(levels = "prefixed")`.
#'   If `TRUE`, all unique non-missing values are displayed.
#' @param tbl Logical. If `FALSE` (the default), opens the summary in the Viewer
#'   if the session is interactive. If `TRUE`, returns a tibble.
#' @param include_na Logical. If `TRUE`, unique missing value markers
#'   (`<NA>`, `<NaN>`) are explicitly appended at the end of the `Values`
#'   summary when present in the variable. This applies to all variable types.
#'   Literal strings `"NA"`, `"NaN"`, and `""` are quoted to distinguish them
#'   from missing markers. If `FALSE` (the default), missing values are omitted
#'   from `Values` but still counted in the `NAs` column.
#' @param factor_levels `r spicy:::.arg_anchor("factor_levels")`
#'   Character. Controls how factor values are displayed
#'   in `Values`. `"observed"` (the default; [code_book()] uses `"all"`)
#'   shows only levels present in the data, preserving factor level order.
#'   `"all"` shows all declared levels, including unused levels. An
#'   explicit `NA` level (e.g. from [addNA()]) is displayed as `<NA>`
#'   among the declared levels.
#' @param user_na Logical. If `TRUE` (the default), declared missing
#'   values count as missing in `N_valid`, `NAs`, and `N_distinct`
#'   (all three columns share one missing definition). If `FALSE`,
#'   they count as valid. Either way, the declared codes remain listed
#'   in `Values` (with their value labels when declared): a codebook
#'   documents the full coding scheme. See the
#'   `r spicy:::.sec_link("Declared missing values", "freq")`
#'   section of [freq()].
#'
#' @inheritSection freq Declared missing values
#'
#' @returns
#' A tibble with one row per selected variable, containing the following
#' columns:
#' - `Variable`: variable names
#' - `Label`: variable labels (if available via the `label` attribute)
#' - `Values`: a summary of the variable's values, depending on the `values`
#'   and `include_na` arguments. If `values = FALSE`, a compact summary is
#'   shown: all unique values when there are at most four, otherwise
#'   3 + ... + last. If `values = TRUE`, all unique non-missing values are
#'   displayed. For labelled variables, **prefixed labels** are displayed using
#'   `labelled::to_factor(levels = "prefixed")`.
#'   For factors, levels are displayed according to `factor_levels`.
#'   Matrix and array columns are summarized by their dimensions.
#'   `difftime` values are annotated with their units, e.g.
#'   `1.5, 2.5 (hours)`.
#'   Missing value markers (`<NA>`, `<NaN>`) are optionally appended at the
#'   end (controlled via `include_na`). Literal strings `"NA"`, `"NaN"`, and
#'   `""` are quoted to distinguish them from missing markers.
#' - `Class`: the class of each variable (possibly multiple, e.g.
#'   `"labelled", "numeric"`)
#' - `N_distinct`: number of distinct non-missing values
#' - `N_valid`: number of non-missing observations
#' - `NAs`: number of missing observations
#'
#' For matrix and array columns, observations are counted per **row**:
#' a row is treated as missing if any of its cells is `NA`. `N_valid`
#' / `NAs` therefore count complete vs. incomplete rows, not
#' individual cells.
#'
#' With `tbl = FALSE` (the default) the tibble is sent to the
#' Viewer (interactive) or surfaced via a message (non-interactive)
#' and the function returns invisibly `NULL`. Set `tbl = TRUE` to
#' return the tibble directly for downstream use.
#'
#' @family variable inspection
#' @export
#'
#' @examples
#' varlist(sochealth, tbl = TRUE)
#' sochealth |> varlist(tbl = TRUE)
#' varlist(sochealth, where(is.numeric), values = TRUE, tbl = TRUE)
#' varlist(
#'   sochealth,
#'   starts_with("bmi"),
#'   values = TRUE,
#'   include_na = TRUE,
#'   tbl = TRUE
#' )
#'
#' df <- data.frame(
#'   group = factor(c("A", "B", NA), levels = c("A", "B", "C"))
#' )
#' varlist(
#'   df,
#'   values = TRUE,
#'   include_na = TRUE,
#'   factor_levels = "all",
#'   tbl = TRUE
#' )
#'
varlist <- function(
  x,
  ...,
  values = FALSE,
  tbl = FALSE,
  include_na = FALSE,
  factor_levels = c("observed", "all"),
  user_na = TRUE
) {
  varlist_impl(
    x = x,
    ...,
    values = values,
    tbl = tbl,
    include_na = include_na,
    factor_levels = factor_levels,
    user_na = user_na,
    raw_expr = substitute(x)
  )
}


# `fn` and `call` name the function the user called in the errors:
# varlist(), or code_book(), which reads its counts from here.
varlist_impl <- function(
  x,
  ...,
  values = FALSE,
  tbl = FALSE,
  include_na = FALSE,
  factor_levels = c("observed", "all"),
  user_na = TRUE,
  summaries = TRUE,
  raw_expr = substitute(x),
  fn = "varlist()",
  call = rlang::caller_env()
) {
  if (!is.data.frame(x)) {
    spicy_abort(
      "varlist() only works with named data frames or transformations of them.",
      class = "spicy_invalid_data",
      call = call
    )
  }

  validate_varlist_names(x, call = call)
  validate_varlist_logical(values, "values", call = call)
  validate_varlist_logical(tbl, "tbl", call = call)
  validate_varlist_logical(include_na, "include_na", call = call)
  validate_varlist_logical(user_na, "user_na", call = call)
  factor_levels <- match_varlist_factor_levels(factor_levels, call = call)

  selectors <- if (missing(...)) {
    # Qualify `everything()` so that R CMD check's static analysis sees
    # the source -- no NOTE about an undefined global. Functionally
    # identical: `tidyselect::eval_select` evaluates the captured
    # expression in the tidyselect data mask either way.
    tidyselect::eval_select(
      rlang::expr(tidyselect::everything()),
      data = x,
      error_call = call
    )
  } else {
    tidyselect::eval_select(rlang::expr(c(...)), data = x, error_call = call)
  }
  validate_varlist_selectors(selectors, x, fn = fn, call = call)

  if (length(selectors) == 0) {
    spicy_warn("No columns selected.", class = "spicy_no_selection")
    res <- tibble::tibble(
      Variable = character(),
      Label = character(),
      Values = character(),
      Class = character(),
      N_distinct = integer(),
      N_valid = integer(),
      NAs = integer()
    )

    if (tbl) {
      return(res)
    }

    if (interactive()) {
      # nocov start
      tryCatch(
        tibble::view(res, title = spicy_str("title_varlist_empty")),
        error = function(e) {
          message("tibble::view() failed: ", e$message)
          message("Displaying result in console instead:")
          print(res)
        }
      ) # nocov end
    } else {
      message("No columns selected. Use `tbl = TRUE` to return result.")
    }

    return(invisible(NULL))
  }

  # As a data frame: the `[` of an sf object keeps its geometry column.
  x <- as.data.frame(x)[selectors]

  # `USE.NAMES = FALSE` everywhere: the variable names already live in
  # the `Variable` column, and stray names attributes on the other
  # columns would change `identical()` / snapshot comparison semantics
  # depending on which column is compared.
  res <- list(
    Variable = names(x),
    Label = vapply(
      x,
      function(col) {
        lbl <- attributes(col)[["label"]]

        if (is.null(lbl)) {
          NA_character_
        } else {
          as.character(lbl)
        }
      },
      character(1),
      USE.NAMES = FALSE
    ),
    Class = vapply(
      x,
      function(col) paste(class(col), collapse = ", "),
      character(1),
      USE.NAMES = FALSE
    ),
    N_distinct = vapply(
      x,
      varlist_n_distinct,
      integer(1),
      user_na = user_na,
      USE.NAMES = FALSE
    ),
    N_valid = vapply(
      x,
      varlist_n_valid,
      integer(1),
      user_na = user_na,
      USE.NAMES = FALSE
    ),
    NAs = vapply(
      x,
      varlist_n_missing,
      integer(1),
      user_na = user_na,
      USE.NAMES = FALSE
    )
  )

  # `summaries = FALSE` leaves the column empty: code_book() does not keep
  # it, and it is most of the time on a large file.
  res$Values <- if (summaries) {
    vapply(
      seq_along(x),
      function(i) {
        summarize_varlist_column(
          col = x[[i]],
          name = names(x)[[i]],
          values = values,
          include_na = include_na,
          factor_levels = factor_levels
        )
      },
      character(1)
    )
  } else {
    rep(NA_character_, length(x))
  }

  res <- tibble::as_tibble(res[c(
    "Variable",
    "Label",
    "Values",
    "Class",
    "N_distinct",
    "N_valid",
    "NAs"
  )])

  if (tbl) {
    return(res)
  } else if (interactive()) {
    # nocov start
    title_txt <- varlist_title(expr = raw_expr, selectors_used = !missing(...))

    tryCatch(
      tibble::view(res, title = title_txt),
      error = function(e) {
        message("tibble::view() failed: ", e$message)
        message("Displaying result in console instead:")
        print(res)
      }
    ) # nocov end
  } else {
    message("Non-interactive session: use `tbl = TRUE` to return a tibble.")
  }

  invisible(NULL)
}


#' Alias for `varlist()`
#'
#' `vl()` is a convenient shorthand for `varlist()` that offers identical
#' functionality with a shorter name.
#'
#' @rdname varlist
#'
#' @export
#'
#' @examples
#' vl(sochealth, tbl = TRUE)
#' sochealth |> vl(tbl = TRUE)
#' vl(sochealth, starts_with("bmi"), tbl = TRUE)
#' vl(sochealth, where(is.numeric), values = TRUE, tbl = TRUE)
vl <- function(
  x,
  ...,
  values = FALSE,
  tbl = FALSE,
  include_na = FALSE,
  factor_levels = c("observed", "all"),
  user_na = TRUE
) {
  varlist_impl(
    x = x,
    ...,
    values = values,
    tbl = tbl,
    include_na = include_na,
    factor_levels = factor_levels,
    user_na = user_na,
    raw_expr = substitute(x)
  )
}
