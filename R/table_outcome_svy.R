# table_outcome_svy(): the design twin of table_outcome().
#
# The same table -- one continuous outcome described across the levels of
# several `select` variables, one block per variable, the `Overall` row
# above them, a test per block on its header row -- with every estimate
# delegated to survey, through the helpers of `table_continuous_svy()`:
#
#   cells  `.svy_var_stats()` on each domain, cut by `[` so that it keeps
#          its strata, clusters and fpc: `svymean()` (mean, SE, design
#          effect), `confint(df = degf)`, `svyvar()`, `svyquantile()`.
#   test   `.svy_group_test()` per block, on the observed levels:
#          `svyttest()`, `regTermTest(svyglm())` or `svyranktest()`.
#
# The geometry, the display frame, the typed view, the outputs and the
# note are those of `table_outcome()`, from its helpers.

#' Describe one continuous outcome across several groupings, from a survey design
#'
#' @description
#' The design twin of [table_outcome()]: one continuous outcome summarized
#' across the levels of several categorical variables, one block of rows
#' per variable, computed from a `survey::svydesign()` or
#' `survey::as.svrepdesign()` object instead of a data frame.
#'
#' Every statistic is survey's, as in [table_continuous_svy()]:
#' `survey::svymean()` gives the mean, its standard error and its design
#' effect, `survey::svyvar()` the standard deviation,
#' `survey::svyquantile()` the quantiles, and `survey::svyttest()`,
#' `survey::regTermTest()` or `survey::svyranktest()` the comparison of
#' each block. Every interval and every test is referred to the design
#' degrees of freedom.
#'
#' The rows, the `Overall` row, the columns and the outputs are those of
#' [table_outcome()].
#'
#' @details
#' # Estimation
#'
#' Each level of a block is a domain, cut from the design with `[`, which
#' keeps its strata, clusters and finite population corrections: the
#' statistics of that level are those [table_continuous_svy()] gives for
#' the outcome with that variable as `by`, the degrees of freedom of each
#' domain included. The `Overall` row is the whole design, the row
#' `table_continuous_svy(design, select = <outcome>)` gives. `n` is the
#' observed count of the domain, the rows with a value and a non-zero
#' weight, and `"weighted_n"` the estimated population.
#'
#' Under `drop_na = FALSE` (the default, as in [table_outcome()]) the
#' missing values of a `select` variable form a `(Missing)` domain, with
#' its own degrees of freedom, left out of the comparison. A declared
#' level that no observation holds keeps its row, as in [table_outcome()]:
#' survey is not called on it, its cells show a dash and its `n` is 0. A
#' level where the outcome has no observed value has no data: its cells
#' show a dash, *n* included, and the note says so.
#'
#' A cell that survey cannot estimate, most often because a stratum holds
#' a single primary sampling unit under its default
#' `options(survey.lonely.psu = "fail")`, shows a dash: the function warns
#' once, quoting survey's messages (class `spicy_svy_estimation_failed`),
#' and the note says what the dash means. A domain reduced to one primary
#' sampling unit has no degrees of freedom: its standard error and its
#' interval show a dash.
#'
#' # Blocks and the group comparison
#'
#' Each block is a separate comparison of the outcome across the levels of
#' its variable, on the whole design, and nothing in the table adjusts one
#' block for another. With two observed levels the comparison is
#' `survey::svyttest()`, with three or more `survey::regTermTest()` on
#' `survey::svyglm()`, and under `test = "nonparametric"`
#' `survey::svyranktest()`. Under a design the Welch / Student
#' distinction does not exist, so `test = "student"` warns and behaves like
#' `"welch"`. A block whose outcome has no variance, or is constant within
#' each level, is not compared, with a warning (class
#' `spicy_undefined_stat`); nor is a block whose complete cases include
#' negatively weighted rows, with a warning (class
#' `spicy_negative_weights_no_test`). Its test cells show a dash and the
#' other blocks are unaffected. The note names the comparison of each
#' block, and gives its degrees of freedom when no row carries them.
#'
#' # Quantiles
#'
#' `qrule = "math"`, the default of [table_continuous_svy()], estimates
#' `inf{x : F(x) >= p}`, the quantile of the population. `qrule =
#' "spicy"` is the type-7 interpolation of [table_outcome()], `"school"`
#' the rule of Hyndman and Fan's type 2; any rule `survey::svyquantile()`
#' accepts, a function included, is handed to it. The note names the rule.
#'
#' # The table note
#'
#' It opens with the size of the sample, observed and weighted ("N = 183
#' (weighted 6194)."), then the design and its degrees of freedom, as in
#' [table_continuous_svy()]; then what [table_outcome()] says: what left
#' the analytic sample, which comparison ran in each block, that no block
#' is adjusted for another, what the columns and the `Overall` row are.
#'
#' # What is absent
#'
#' `data`, `weights` and `rescale` (the weighting is the design),
#' `effect_size` (no established design-based variance, as in
#' [table_continuous_svy()]), the `"med_ci"` token (the exact interval of
#' the sibling inverts a sign test on independent observations) and the
#' defunct `by`.
#'
#' # Stability
#'
#' This function is **experimental**, since 0.15.0, in the sense `?spicy`
#' defines. The numbers are survey's and do not move with it.
#'
#' @param design A survey design: `survey::svydesign()` or
#'   `survey::as.svrepdesign()`. Two-phase, pps, database-backed and
#'   multiframe designs are refused with a classed error.
#' @param select The grouping characteristics, as in [table_outcome()]: a
#'   tidyselect expression or a character vector of column names of the
#'   design's variables, one block per variable. The outcome and the
#'   design's own columns (its sampling weights, replicate weights, cluster
#'   identifiers and finite population corrections) are not part of the
#'   selection: a selection helper skips them, and naming one is an error.
#'   Strata stay variables.
#' @param test Group comparison of every block: `"welch"` (default),
#'   `"student"` (warns; identical under a design) or `"nonparametric"`.
#' @param show_columns Statistics to display, as a character vector of the
#'   tokens of [table_continuous_svy()]: those of [table_continuous()],
#'   plus `"se"` (the design-based standard error of the mean) and
#'   `"deff"` (the design effect, which requires `deff = TRUE`); `"med_ci"`
#'   is refused. `NULL` (the default) shows the mean, SD, min, max, the
#'   mean CI (see `r spicy:::.arg_link("ci")`) and `n` (see
#'   `r spicy:::.arg_link("show_n")`).
#' @param excel_sheet Sheet name for `output = "excel"`. `NULL` (the
#'   default) uses `"Outcome"`.
#' @inheritParams table_outcome
#' @inheritParams table_continuous_svy
#'
#' @return `r spicy:::.sec_anchor("Value")`
#'   Depends on `output`, as in [table_outcome()]:
#' \itemize{
#'   \item `"default"`: a `spicy_outcome_svy_table` (a `data.frame`
#'     subclass, with the parent class `"spicy_table"`), printed when the
#'     call is bare.
#'   \item `"data.frame"`: the displayed table with its numbers, one row
#'     per printed row, as in [table_outcome()].
#'   \item `"long"`: the compute frame, one row per printed row with every
#'     statistic: `variable`, `label`, `level`, `.row_role`, `mean`, `sd`,
#'     `se`, `min`, `max`, `ci_lower`, `ci_upper`, `median`, `q1`, `q3`,
#'     `iqr`, `med_ci_lower`, `med_ci_upper` (always `NA`), `n` (observed),
#'     `weighted_n` (the estimated population), `deff`, `degf` (the degrees
#'     of freedom of the domain), and the test of each block on its header
#'     row: `test_type` (`"design_t"` or `"design_f"`), `statistic`, `df`,
#'     `df.residual`, `p.value` and, under `p_adjust`, `p_unadjusted`.
#'   \item `"tinytable"`, `"gt"`, `"flextable"`: the rendered table.
#'   \item `"excel"` / `"word"`: writes the file and returns its path
#'     invisibly.
#'   \item `"clipboard"`: copies the table and returns the display
#'     `data.frame` invisibly.
#' }
#'
#' The default object and the two data frames carry the whole note as
#' printed in `attr(x, "note")`, and the default object its title in
#' `attr(x, "title")`.
#'
#' @references
#' American Psychological Association. (2020). *Publication manual of the
#' American Psychological Association* (7th ed.).
#' \doi{10.1037/0000165-000}
#'
#' Lumley, T. (2004). Analysis of complex survey samples. *Journal of
#' Statistical Software*, 9(8), 1-19. \doi{10.18637/jss.v009.i08}
#'
#' Lumley, T. (2010). *Complex surveys: A guide to analysis using R*.
#' Wiley. \doi{10.1002/9780470580066}
#'
#' @seealso [table_outcome()] for the data-frame sibling,
#'   [table_continuous_svy()] for several outcomes across one grouping.
#' @inheritSection freq Rounding
#' @export
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE) && utils::packageVersion("survey") >= "4.5"
#' data(api, package = "survey")
#' dclus1 <- survey::svydesign(
#'   id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc
#' )
#' table_outcome_svy(dclus1, api00, select = c(stype, sch.wide))
#' table_outcome_svy(
#'   dclus1,
#'   api00,
#'   select = stype,
#'   show_columns = c("m", "se", "ci", "n"),
#'   statistic = TRUE
#' )
table_outcome_svy <- function(
  design,
  outcome,
  select,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  overall = TRUE,
  drop_na = FALSE,
  deff = FALSE,
  qrule = "math",
  df = NULL,
  test = c("welch", "student", "nonparametric"),
  p_value = NULL,
  p_adjust = "none",
  statistic = FALSE,
  show_n = TRUE,
  show_columns = NULL,
  ci = TRUE,
  ci_level = 0.95,
  digits = 2,
  p_digits = 3,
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
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  user_na = TRUE,
  style = NULL
) {
  .p_family_enter(parent.frame())
  .style_pushed <- .style_begin(style, match.call(), environment())
  on.exit(.style_end(.style_pushed), add = TRUE)

  .require_survey("table_outcome_svy")
  # The design gates first: a data frame handed to a `_svy` function is the
  # first thing wrong with the call.
  cfg <- .svy_validate_common(
    design = design,
    fn = "table_outcome_svy",
    plain_fn = "table_outcome",
    ci_level = ci_level,
    p_digits = p_digits,
    decimal_mark = decimal_mark,
    labels = labels,
    deff = deff,
    df = df,
    excel_sheet = excel_sheet,
    excel_key = "excel_sheet_outcome"
  )
  if (missing(outcome)) {
    spicy_abort(
      c(
        "`outcome` is required: table_outcome_svy() describes one variable.",
        "i" = "Name the continuous variable to describe, e.g. `table_outcome_svy(design, api00, select = c(stype, sch.wide))`."
      ),
      class = "spicy_invalid_input"
    )
  }
  if (missing(select)) {
    spicy_abort(
      c(
        "`select` is required: table_outcome_svy() has no rows without it.",
        "i" = "Name the characteristics to describe the outcome across, e.g. `select = c(stype, sch.wide)`."
      ),
      class = "spicy_invalid_input"
    )
  }
  excel_sheet <- cfg$excel_sheet
  p_digits <- cfg$p_digits
  df_user <- cfg$df
  digits <- validate_digit_arg(digits, "digits")
  .check_note_labels_arg(note_labels)
  .check_note_args(note, note_add, note_source)
  note <- .note_raw_arg(note)
  note_add <- .note_raw_arg(note_add)
  note_source <- .note_raw_arg(note_source)
  for (.lname in c(
    "overall",
    "drop_na",
    "statistic",
    "show_n",
    "ci",
    "user_na"
  )) {
    validate_logical_scalar(get(.lname), .lname)
  }
  if (
    !is.null(p_value) &&
      (!is.logical(p_value) || length(p_value) != 1L || is.na(p_value))
  ) {
    spicy_abort(
      "`p_value` must be TRUE, FALSE, or NULL.",
      class = "spicy_invalid_input"
    )
  }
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
  align <- spicy_match_arg(align)
  .warn_ignored_output_args(output, names(match.call()))
  test_explicit <- !missing(test)
  show_n_explicit <- !missing(show_n)
  ci_explicit <- !missing(ci)
  test <- spicy_match_arg(test)
  if (identical(test, "student")) {
    spicy_warn(
      c(
        "`test = \"student\"` has no design-based meaning: under a design the variance is the design's, so there is no Welch / Student distinction.",
        "i" = "Proceeding as `test = \"welch\"` (the design-based t-test)."
      ),
      class = "spicy_ignored_arg"
    )
    test <- "welch"
  }
  .svy_check_qrule(qrule)

  # --- the outcome and the groupings -----------------------------------------
  vars <- design$variables
  outcome_names <- resolve_multi_column_selection(
    rlang::enquo(outcome),
    vars,
    "outcome",
    where = "`design`"
  )
  if (length(outcome_names) != 1L) {
    spicy_abort(
      c(
        sprintf(
          "`outcome` must select exactly one column (it selected %d).",
          length(outcome_names)
        ),
        "i" = "Several continuous variables across one grouping is the other shape: `table_continuous_svy(select = , by = )`."
      ),
      class = "spicy_invalid_input"
    )
  }
  outcome_name <- outcome_names[[1L]]
  select_names <- .resolve_selection_without(
    rlang::enquo(select),
    vars,
    roles = c(outcome = outcome_name),
    where = "`design`",
    design_columns = .design_columns(design),
    # The hint names a call that runs: `table_outcome()` needs an outcome.
    plain_fn = "table_continuous"
  )
  if (length(select_names) == 0L) {
    .abort_empty_selection(
      "select",
      hint = "`select = where(is.factor)` selects the categorical columns."
    )
  }
  .check_integer64_columns(
    vars,
    c(outcome_name, select_names),
    "table_outcome_svy"
  )
  if (!is.numeric(vars[[outcome_name]])) {
    spicy_abort(
      c(
        "A categorical outcome is not supported yet.",
        "i" = "Describe a categorical variable with `table_categorical_svy()`."
      ),
      class = "spicy_not_implemented"
    )
  }

  # --- labels, before any value is recoded --------------------------------------
  .warn_unknown_label_names(
    c(outcome_name, select_names),
    labels,
    note_labels
  )
  all_labels <- resolve_variable_labels(
    vars,
    c(outcome_name, select_names),
    labels
  )
  names(all_labels) <- c(outcome_name, select_names)
  outcome_label <- all_labels[[outcome_name]]
  all_notes <- stats::setNames(
    .note_labels_of(names(all_labels), all_labels, note_labels),
    names(all_labels)
  )
  outcome_note <- all_notes[[outcome_name]]
  .check_note_label_collisions(
    names(all_labels),
    unname(all_labels),
    unname(all_notes),
    note_labels
  )
  if (overall) {
    hit <- match(spicy_str("row_overall"), all_labels[select_names])
    if (!is.na(hit)) {
      .abort_label_collision(
        spicy_str("row_overall"),
        select_names[[hit]],
        "label",
        "the row spicy adds for the whole sample",
        "row",
        "row_overall",
        "Whole sample"
      )
    }
  }

  # --- declared missing values: the VALUES, never the rows ----------------------
  # As in `table_continuous_svy()`: a declared code becomes NA, which every
  # `na.rm = TRUE` delegation leaves out; the design is untouched.
  declared <- if (user_na) .user_na_mask(vars[[outcome_name]]) else FALSE
  for (nm in c(outcome_name, select_names)) {
    v <- if (user_na) .user_na_to_na(vars[[nm]]) else .user_na_zap(vars[[nm]])
    design$variables[[nm]] <- if (nm == outcome_name) v else .group_display(v)
  }
  vars <- design$variables
  x <- vars[[outcome_name]]
  w <- .design_weights(design)
  # The rows of the sample: a row at weight zero is one `[` kept on a
  # calibrated design, not an observation.
  live <- !is.na(w) & w != 0
  for (nm in select_names) {
    g <- vars[[nm]]
    if (drop_na) {
      .check_grouping_observed(g[live], sprintf("`select` (`%s`)", nm))
    }
    k <- length(unique(stats::na.omit(as.character(g[live]))))
    if (k > .OUTCOME_CARDINALITY_WARN) {
      spicy_warn(
        c(
          sprintf("`%s` has %d levels; is it a categorical variable?", nm, k),
          "i" = "`select = where(is.factor)` selects the categorical columns."
        ),
        class = "spicy_caveat"
      )
    }
  }

  # --- what the table shows and what it tests ------------------------------------
  .check_desc_p_adjust(p_adjust, TRUE, p_value)
  p_value <- if (is.null(p_value)) TRUE else p_value
  do_test <- p_value || statistic
  if (test_explicit && !do_test) {
    .warn_ignored("test", "when `p_value` and `statistic` are both turned off")
  }
  if (is.list(show_columns)) {
    spicy_abort(
      c(
        "`show_columns` must be a character vector here.",
        "i" = "There is one outcome, so a per-variable list names nothing. Use `table_continuous_svy()` for a table of several outcomes."
      ),
      class = "spicy_invalid_input"
    )
  }
  tokens <- .svy_resolve_tokens(
    show_columns,
    order_continuous_svy_tokens(c(
      "m",
      "sd",
      "min",
      "max",
      if (isTRUE(ci)) "ci",
      if (isTRUE(show_n)) "n"
    )),
    deff_on = !isFALSE(deff)
  )
  if (!is.null(show_columns)) {
    if (show_n_explicit && !identical(isTRUE(show_n), "n" %in% tokens)) {
      spicy_warn(
        "`show_n` is ignored: `show_columns` decides whether the `n` column is shown (add or drop the \"n\" token).",
        class = "spicy_ignored_arg"
      )
    }
    if (ci_explicit && !identical(isTRUE(ci), "ci" %in% tokens)) {
      spicy_warn(
        "`ci` is ignored: `show_columns` decides whether the mean confidence interval is shown (add or drop the \"ci\" token).",
        class = "spicy_ignored_arg"
      )
    }
  }
  show_n <- "n" %in% tokens
  ci <- "ci" %in% tokens
  # The table tests what it shows, as `table_outcome()` does.
  median_only <- any(.continuous_median_tokens %in% tokens) &&
    !("m" %in% tokens)
  if (!test_explicit && median_only) {
    test <- "nonparametric"
  } else if (test_explicit && median_only && do_test) {
    spicy_warn(
      c(
        sprintf(
          "`test = \"%s\"` is applied to an outcome displaying a median without a mean.",
          test
        ),
        "i" = "Drop `test` to use the rank-based test, or add \"m\" to `show_columns`."
      ),
      class = "spicy_caveat"
    )
  }

  # --- compute ----------------------------------------------------------------
  meta <- .design_meta(design)
  svy_warns <- .svy_warning_log()
  svy_log <- .svy_failure_log(function(fn) .svy_fn_shown(fn, tokens))
  logged <- function(expr) {
    withCallingHandlers(
      expr,
      spicy_svy_estimation_failed = svy_log$record,
      warning = svy_warns$record
    )
  }
  # The degrees of freedom each interval was referred to, and those each
  # domain carries: the design line reads the second.
  degf_used <- numeric(0)
  degf_dom_used <- numeric(0)
  stats_of <- function(dom, dom_df) {
    dfj <- df_user %||% dom_df
    degf_used <<- c(degf_used, dfj)
    degf_dom_used <<- c(degf_dom_used, dom_df)
    cbind(
      logged(.svy_var_stats(
        dom,
        outcome_name,
        ci_level,
        dfj,
        deff,
        qrule,
        degf_dom = dom_df
      )),
      degf = dfj
    )
  }
  # The cells of a row survey is not asked for: a declared level no
  # observation holds, and the header row of a block. `.svy_var_stats()`
  # on an outcome with no value returns before any call to survey.
  void <- design
  void$variables[[outcome_name]] <- NA_real_
  blank <- cbind(
    .svy_var_stats(void, outcome_name, ci_level, NA_real_),
    degf = NA_real_
  )
  no_test <- .svy_test_row(
    NA_character_,
    NA_real_,
    NA_real_,
    NA_real_,
    NA_real_
  )
  row_of <- function(variable, label, level, role, desc, test_row = no_test) {
    cbind(
      data.frame(
        variable = variable,
        label = label,
        level = level,
        .row_role = role,
        stringsAsFactors = FALSE
      ),
      desc,
      test_row
    )
  }

  rows <- list()
  if (overall) {
    rows[[1L]] <- row_of(
      outcome_name,
      outcome_label,
      NA_character_,
      "summary",
      stats_of(design, meta$degf)
    )
  }
  n_sel <- length(select_names)
  test_labels <- stats::setNames(rep(NA_character_, n_sel), select_names)
  test_ddf <- stats::setNames(rep(NA_real_, n_sel), select_names)
  n_groups <- stats::setNames(rep(NA_integer_, n_sel), select_names)
  missing_labels <- stats::setNames(rep(NA_character_, n_sel), select_names)
  select_na_dropped <- stats::setNames(rep(0L, n_sel), select_names)
  nodata_levels <- stats::setNames(rep(list(character(0)), n_sel), select_names)
  n_test_attempted <- 0L
  n_test_refused <- 0L
  for (nm in select_names) {
    g <- vars[[nm]]
    # The levels of `table_outcome()`, read on the rows of the sample: a
    # declared level no observation holds keeps its row (decision 4 of
    # the plan), unlike the domains of `table_continuous_svy()`.
    geom <- .outcome_by_levels(g[live], drop_na, nm)
    missing_labels[[nm]] <- geom$missing_label
    if (drop_na) {
      select_na_dropped[[nm]] <- sum(is.na(g) & !is.na(x) & live)
    }
    nodata_levels[[nm]] <- .no_data_groups(
      x[live],
      g[live],
      geom$levels[!geom$levels %in% geom$missing_label]
    )
    test_row <- no_test
    if (do_test) {
      tr <- logged(.svy_group_test(design, outcome_name, nm, test, block = nm))
      n_test_attempted <- n_test_attempted + 1L
      n_test_refused <- n_test_refused + isTRUE(tr$refused)
      test_row <- tr$row
      if (!is.na(tr$label)) {
        test_labels[[nm]] <- tr$label
        test_ddf[[nm]] <- tr$ddf
        n_groups[[nm]] <- tr$k
      }
    }
    header <- blank
    header$n <- NA_integer_
    rows[[length(rows) + 1L]] <- row_of(
      nm,
      all_labels[[nm]],
      NA_character_,
      "factor_header",
      header,
      test_row
    )
    vals <- as.character(g)
    vals[is.na(vals)] <- geom$missing_label
    for (lv in geom$levels) {
      in_lv <- !is.na(vals) & vals == lv
      desc <- if (any(in_lv & live)) {
        dom <- .design_subset(design, in_lv)
        stats_of(dom, .design_degf(dom))
      } else {
        blank
      }
      if (lv %in% nodata_levels[[nm]]) {
        desc$n <- NA_integer_
      }
      rows[[length(rows) + 1L]] <- row_of(
        nm,
        all_labels[[nm]],
        lv,
        if (identical(lv, geom$missing_label)) "missing" else "level",
        desc
      )
    }
  }
  result <- do.call(rbind, rows)
  rownames(result) <- NULL

  # The outcome's missing values, counted on the rows of the sample, less
  # those of a level where the outcome has no data, as in
  # `table_outcome()`.
  n_user_na <- sum(declared & live)
  n_outcome_na <- sum(is.na(x) & live) - n_user_na
  nodata_rows <- logical(length(x))
  for (nm in select_names) {
    g <- vars[[nm]]
    nodata_rows <- nodata_rows |
      (!is.na(g) & as.character(g) %in% nodata_levels[[nm]])
  }
  nodata_rows <- nodata_rows & live
  n_declared <- sum(declared & nodata_rows)
  n_user_na <- n_user_na - n_declared
  n_outcome_na <- n_outcome_na - (sum(nodata_rows) - n_declared)
  nodata_shown <- unique(unlist(nodata_levels, use.names = FALSE))

  adj <- .desc_apply_p_adjust(
    result,
    "p.value",
    ifelse(result$.row_role == "factor_header", result$variable, NA),
    p_adjust
  )
  result <- adj$df
  p_adjust_info <- adj$info
  result <- .desc_drop_test_block(result, p_value, do_test)

  # --- the note -------------------------------------------------------------------
  test_refused <- .design_refusal_regime(n_test_refused, n_test_attempted)
  svy_failures <- svy_log$failures()
  lines <- .design_note_lines(meta, degf_range = range(degf_dom_used))
  if (!is.null(df_user)) {
    lines[[3L]] <- spicy_fmt("note_design_df_supplied", as.integer(df_user))
  }
  show_comparison <- do_test && any(!is.na(test_labels))
  table_note <- .outcome_note(
    sample_size = .design_n_note(
      meta$n_obs,
      meta$sum_weights,
      digits = 0L,
      decimal_mark = decimal_mark
    ),
    outcome_name = outcome_name,
    outcome_label = outcome_note,
    n_outcome_na = n_outcome_na,
    n_user_na = n_user_na,
    select_na_dropped = .label_counts(select_na_dropped, all_notes),
    weights_name = NULL,
    n_na_weights = 0L,
    weighted = FALSE,
    tokens = tokens,
    result = result,
    ci_level = ci_level,
    decimal_mark = decimal_mark,
    test_used = test_labels,
    n_groups = n_groups,
    var_labels = all_notes[select_names],
    show_comparison = show_comparison,
    overall = overall,
    p_adjust_info = p_adjust_info,
    no_data = if (length(nodata_shown)) {
      .no_data_sentences(outcome_note, list(nodata_shown))
    },
    add = note_add,
    source = note_source,
    svy = list(
      what = c(
        lines[[1L]],
        .design_negative_weights_note(
          .design_negative_weights(design),
          meta$n_obs,
          test_refused = test_refused
        ),
        .svy_failure_note(svy_failures),
        if (any(c("med", "med_iqr", "q1", "q3", "iqr") %in% tokens)) {
          spicy_fmt("note_quantile_rule", .svy_qrule_label(qrule))
        },
        if (identical(deff, "replace")) spicy_str("note_deff_replace")
      ),
      inference = lines[2:3],
      test_labels = test_labels,
      test_df = .svy_test_df_note(
        test_ddf,
        degf_used,
        all_notes[select_names]
      )
    )
  )
  table_note <- .table_note(
    table_note,
    note,
    note_add,
    note_source = note_source
  )
  svy_warns$resignal()
  .warn_negative_weights_no_test(test_refused)
  .warn_svy_failures(svy_failures)

  if (identical(output, "long")) {
    out <- .rename_cols(
      as.data.frame(unclass(result), stringsAsFactors = FALSE),
      c(df1 = "df", df2 = "df.residual")
    )
    rownames(out) <- NULL
    attr(out, "note") <- .note_plain(table_note)
    return(out)
  }

  attr(result, "ci_level") <- ci_level
  attr(result, "digits") <- digits
  attr(result, "effect_size_digits") <- digits
  attr(result, "p_digits") <- p_digits
  attr(result, "decimal_mark") <- decimal_mark
  result <- .style_stamp(result)
  attr(result, "align") <- align
  attr(result, "outcome") <- outcome_name
  attr(result, "outcome_label") <- outcome_note
  attr(result, "select") <- select_names
  attr(result, "show_columns") <- tokens
  attr(result, "show_p") <- p_value
  attr(result, "show_statistic") <- statistic
  attr(result, "show_effect_size") <- FALSE
  attr(result, "show_effect_size_ci") <- FALSE
  attr(result, "show_n") <- show_n
  attr(result, "show_ci") <- ci
  attr(result, "overall") <- overall
  attr(result, "indent_text") <- indent_text
  attr(result, "indent_text_excel_clipboard") <- indent_text_excel_clipboard
  attr(result, "note") <- .note_plain(table_note)
  attr(result, "title") <- .outcome_title(outcome_note)
  attr(result, "missing_labels") <- missing_labels
  attr(result, "design_meta") <- meta
  class(result) <- c("spicy_outcome_svy_table", "spicy_table", "data.frame")

  display_df <- .outcome_display_df(
    result,
    tokens = tokens,
    digits = digits,
    effect_size_digits = digits,
    p_digits = p_digits,
    decimal_mark = decimal_mark,
    ci_level = ci_level,
    show_statistic = statistic,
    show_p = p_value,
    show_effect_size = FALSE,
    show_effect_size_ci = FALSE,
    indent_text = indent_text
  )
  structured <- .build_outcome_structured(
    result = result,
    display_df = display_df,
    tokens = tokens,
    digits = digits,
    effect_size_digits = digits,
    p_digits = p_digits,
    decimal_mark = decimal_mark,
    ci_level = ci_level
  )

  if (!output %in% c("default", "data.frame")) {
    geom <- list(body = .outcome_body_geometry(result))
    return(export_desc_table(
      display_df,
      output = output,
      ci_level = ci_level,
      stub_keys = .CON_KEY_VARIABLE,
      align = align,
      decimal_mark = decimal_mark,
      show_n = show_n,
      sep_rows = .struct_block_sep_rows(geom),
      indent_rows = .struct_indent_rows(geom),
      span_rows = which(geom$body$.row_role == "factor_header"),
      span_cols = sum(!names(display_df) %in% c(.CON_KEY_TEST, .CON_KEY_P)),
      indent_text = indent_text,
      indent_text_excel_clipboard = indent_text_excel_clipboard,
      title = .outcome_title(outcome_note),
      excel_path = excel_path,
      excel_sheet = excel_sheet,
      excel_append = excel_append,
      clipboard_delim = clipboard_delim,
      word_path = word_path,
      word_template = word_template,
      word_append = word_append,
      file = file,
      note = table_note,
      structured = structured
    ))
  }

  attr(result, "display_df") <- display_df
  attr(result, "structured") <- .struct_attach_p_adjust(
    structured,
    p_adjust_info
  )
  if (identical(output, "data.frame")) {
    return(as.data.frame(result))
  }
  result
}
