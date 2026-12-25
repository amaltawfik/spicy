#' Row means with an optional minimum-valid-values rule
#'
#' Computes row-wise means across selected numeric columns of a
#' `data.frame` or `matrix`. Missing values are handled per row via
#' `min_valid` (an integer count or proportion of non-`NA` values
#' required); rows that fail the rule return `NA`, and rows with no
#' valid values at all return `NA` even when `min_valid = 0`.
#' Non-numeric columns are dropped silently (set `verbose = TRUE` to
#' see which).
#' Designed to flow inside `dplyr::mutate()`: when called without
#' an explicit `data` argument, the current data context is used.
#'
#' @param data A `data.frame` or `matrix`. Optional inside
#'   `dplyr::mutate()`, where the current grouping/data context is
#'   used automatically. A survey design is refused (class
#'   `spicy_wrong_regime`): compute the score on its data,
#'   `design$variables`, and add it to the design with `update()`. The
#'   error message gives the call for a two-phase design, and says so
#'   when a design keeps no data to compute the score on.
#' @param select Columns to include. If `regex = FALSE`, use tidyselect syntax (default: `tidyselect::everything()`).
#' If `regex = TRUE`, provide a regular expression pattern (character string).
#' @param exclude Columns to exclude (default: `NULL`).
#' @param min_valid Minimum number of valid (non-`NA`) values required
#'   per row. Accepts:
#'   * `NULL` (the default): every selected column must be valid.
#'   * a proportion in `(0, 1)`: `round(ncol(x) * min_valid)` valid
#'     columns required (e.g. `min_valid = 0.5` requires at least
#'     half of the selected columns to be non-`NA`).
#'   * a non-negative integer count up to the number of selected
#'     numeric columns.
#'
#'   Non-integer values `>= 1` (e.g. `1.5`) and counts greater than
#'   `ncol(x)` raise an actionable error.
#'
#'   Rows with zero valid values always return `NA`, even when
#'   `min_valid = 0`: an empty row-wise summary is undefined, so the
#'   raw `rowMeans()` / `rowSums()` identities (`NaN` / `0`) are never
#'   returned.
#' @param digits Optional non-negative integer giving the number of
#'   decimal places to round the result to. Defaults to `NULL` (no
#'   rounding).
#' @param regex Logical. If `FALSE` (the default), uses tidyselect helpers.
#'   If `TRUE`, the `select` argument is treated as a regular expression.
#' @param verbose Logical. If `FALSE` (the default), messages are suppressed.
#'   If `TRUE`, prints a message about non-numeric columns excluded.
#' @param user_na Logical. If `TRUE` (the default), declared missing
#'   values count as missing, both in the computed summary and in the
#'   `min_valid` valid-count gate. If `FALSE`, the declared codes are
#'   treated as ordinary numbers. See the
#'   `r spicy:::.sec_link("Declared missing values", "freq")`
#'   section of [freq()].
#'
#' @inheritSection freq Declared missing values
#'
#' @return A numeric vector of row-wise means.
#'
#' @examples
#' library(dplyr)
#'
#' # Create a simple numeric data frame
#' df <- tibble(
#'   var1 = c(10, NA, 30, 40, 50),
#'   var2 = c(5, NA, 15, NA, 25),
#'   var3 = c(NA, 30, 20, 50, 10)
#' )
#'
#' # Compute row-wise mean (all values must be valid by default)
#' mean_n(df)
#'
#' # Require at least 2 valid (non-NA) values per row
#' mean_n(df, min_valid = 2)
#'
#' # Require at least 50% valid (non-NA) values per row
#' mean_n(df, min_valid = 0.5)
#'
#' # Round the result to 1 decimal
#' mean_n(df, digits = 1)
#'
#' # Select specific columns
#' mean_n(df, select = c(var1, var2))
#'
#' # Select specific columns using a pipe
#' df |>
#'   select(var1, var2) |>
#'   mean_n()
#'
#' # Exclude a column
#' mean_n(df, exclude = "var3")
#'
#' # Select columns ending with "1"
#' mean_n(df, select = ends_with("1"))
#'
#' # Use with native pipe
#' df |> mean_n(select = starts_with("var"))
#'
#' # Use inside dplyr::mutate()
#' df |> mutate(mean_score = mean_n(min_valid = 2))
#'
#' # Select columns directly inside mutate()
#' df |> mutate(mean_score = mean_n(select = c(var1, var2), min_valid = 1))
#'
#' # Select columns before mutate
#' df |>
#'   select(var1, var2) |>
#'   mutate(mean_score = mean_n(min_valid = 1))
#'
#' # Show verbose processing info
#' df |> mutate(mean_score = mean_n(min_valid = 2, digits = 1, verbose = TRUE))
#'
#' # Add character and grouping columns
#' df_mixed <- mutate(df,
#'   name = letters[1:5],
#'   group = c("A", "A", "B", "B", "A")
#' )
#' df_mixed
#'
#' # Non-numeric columns are ignored
#' mean_n(df_mixed)
#'
#' # Use within mutate() on mixed data
#' df_mixed |> mutate(mean_score = mean_n(select = starts_with("var")))
#'
#' # Use everything() but exclude non-numeric columns manually
#' mean_n(df_mixed, select = everything(), exclude = "group")
#'
#' # Select columns using regex
#' mean_n(df_mixed, select = "^var", regex = TRUE)
#' mean_n(df_mixed, select = "ar", regex = TRUE)
#'
#' # Apply to a subset of rows (first 3)
#' df_mixed[1:3, ] |> mean_n(select = starts_with("var"))
#'
#' # Store the result in a new column
#' df_mixed$mean_score <- mean_n(df_mixed, select = starts_with("var"))
#' df_mixed
#'
#' # With a numeric matrix
#' mat <- matrix(c(1, 2, NA, 4, 5, NA, 7, 8, 9), nrow = 3, byrow = TRUE)
#' mat
#' mat |> mean_n(min_valid = 2)
#'
#' @family row-wise summaries
#' @export
mean_n <- function(
  data = NULL,
  select = tidyselect::everything(),
  exclude = NULL,
  min_valid = NULL,
  digits = NULL,
  regex = FALSE,
  verbose = FALSE,
  user_na = TRUE
) {
  .row_apply_n(
    data = data,
    select_quo = rlang::enquo(select),
    select_was_missing = missing(select),
    exclude = exclude,
    min_valid = min_valid,
    digits = digits,
    regex = regex,
    verbose = verbose,
    fn = rowMeans,
    fn_label = "mean_n",
    user_na = user_na
  )
}
