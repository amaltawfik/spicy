# The coefficient plot of a regression table: autoplot() and plot() on the
# default output of table_regression(), table_regression_uv() and
# table_regression_outcomes().
#
# The plot reads the table, never the models. build_structured_body(), the
# producer of every row the engines print, hands over what the plot draws
# (`.reg_plot_data()`), kept in the attribute "spicy_plot": the rows with
# their labels, in the order of the table, and the estimates of each column
# with the interval of the long output. The interval is there whether the
# table prints it or not, and so are the texts of the axes, in the language
# and with the decimal mark of the table.

# The estimates a plot can draw, by the token of their column. All have 0
# for null value, 1 once exponentiated.
.REG_PLOT_TOKENS <- c("b", "beta", "ame", "rmst", "risk_diff")

# The colors of the models: near-black, then five of Okabe and Ito, each
# lighter than the one before, so that they differ in gray levels too. Six
# colors and five filled shapes, both in turn: 30 series stay apart.
.REG_PLOT_COLORS <- c(
  "#1F2328",
  "#0072B2",
  "#CC7A00",
  "#009E73",
  "#CC79A7",
  "#56B4E9"
)
.REG_PLOT_SHAPES <- 21:25

# The text, the text of the reference levels, and the rule between two
# variables.
.REG_PLOT_INK <- "#1F2328"
.REG_PLOT_SOFT <- "#5F6770"
.REG_PLOT_RULE <- "#D5D9DD"

# The height of a row, in the size of the text.
.REG_PLOT_LINE <- 1.62

# What the plot of a table draws. `rows`: every row of the coefficients,
# headers included, with the term of the display alignment it prints (NA
# for a header). `estimates`: one row per term and estimate column. The
# rows of a subordinate block (thresholds, random effects, smooth terms,
# the zero part of a two-part model) are no coefficients of the mean model
# and stay out, but for the effects of an ordinal model that differ by
# threshold: those are effects of its predictors. `columns`: the
# statistics the table shows, by the key of their column, for the values
# beside the plot. NULL without an estimate column.
.reg_plot_data <- function(
  coefs,
  col_spec,
  label_map,
  rows,
  ci_label,
  ci_sep = ", "
) {
  specs <- Filter(function(cs) cs$token %in% .REG_PLOT_TOKENS, col_spec)
  if (length(specs) == 0L || is.null(coefs)) {
    return(NULL)
  }
  coefs <- coefs[
    !.reg_is_block(coefs$factor_term) | coefs$factor_term %in% .REG_BLOCK_NPO,
    ,
    drop = FALSE
  ]
  est <- lapply(specs, function(cs) {
    level <- cs$outcome_level %||% NA_character_
    d <- coefs[
      coefs$model_id == cs$model_id & coefs$estimate_type == cs$estimate_type,
      ,
      drop = FALSE
    ]
    if (!is.na(level)) {
      d <- d[d$outcome_level %in% level, , drop = FALSE]
    }
    n <- nrow(d)
    # A single model has no label. The columns of a per-category AME are
    # told apart by the category, their measure is the AME.
    parts <- c(label_map[[cs$model_id]], level)
    parts <- parts[!is.na(parts) & nzchar(parts)]
    data.frame(
      row = match(d$term, rows$term),
      token = rep(cs$token, n),
      series = rep(
        if (length(parts) == 2L) {
          spicy_fmt("header_model_prefixed", parts[[1L]], parts[[2L]])
        } else {
          c(parts, "")[[1L]]
        },
        n
      ),
      model_id = rep(cs$model_id, n),
      level = rep(level, n),
      measure = rep(
        if (is.na(level)) cs$display_label else spicy_str("header_ame"),
        n
      ),
      outcome = as.character(d$outcome),
      estimate = d$estimate,
      conf.low = d$ci_low,
      conf.high = d$ci_high,
      reference = d$is_reference %in% TRUE,
      # A constant alone in its group of rows, which `show_intercept` leaves
      # in the table, is one too.
      intercept = d$is_intercept %in% TRUE | d$factor_level %in% "(Intercept)",
      ratio = .reg_long_exponentiated(d),
      stringsAsFactors = FALSE
    )
  })
  est <- do.call(rbind, est)
  est <- est[!is.na(est$row), , drop = FALSE]
  if (nrow(est) == 0L) {
    return(NULL)
  }
  est$measure <- .reg_plot_row_measures(est, rows$variable[est$row])
  columns <- do.call(
    rbind,
    lapply(col_spec, function(cs) {
      data.frame(
        key = cs$col_name,
        token = cs$token,
        label = cs$display_label,
        model_id = cs$model_id,
        level = cs$outcome_level %||% NA_character_,
        type = cs$estimate_type %||% NA_character_,
        ci = identical(cs$fields, c("ci_low", "ci_high")),
        stringsAsFactors = FALSE
      )
    })
  )
  .reg_plot_texts(
    list(
      rows = rows,
      estimates = est,
      stacked = FALSE,
      columns = columns,
      # The interval as the table prints it, and the head of its labels.
      pair = list(brackets = .style_ci_brackets(), sep = ci_sep),
      stub = spicy_str("header_variable")
    ),
    ci_label
  )
}

# The measure of each row. Under one header, an exponentiated table can hold
# rows that are not: a linear predictor of a vglm fit on the identity link, a
# linear model beside a logistic one. They are headed "B", the others
# "exp(B)". Reference levels follow their variable (`group`).
.reg_plot_row_measures <- function(est, group) {
  out <- est$measure
  key <- paste(est$model_id, est$token, group, sep = "\r")
  plain <- !est$ratio & !est$reference & !is.na(est$estimate)
  plain <- key %in% key[plain]
  own <- spicy_str("header_b")
  own <- ifelse(est$token == "beta", spicy_str("symbol_beta"), own)
  ratio <- sprintf("exp(%s)", own)
  both <- out %in% out[est$ratio] & out %in% out[plain]
  apart <- ifelse(both & !plain & out == own, ratio, out)
  ifelse(plain & (both | out == ratio), own, apart)
}

# The texts of the axis and of the panels, worded when the table is.
.reg_plot_texts <- function(x, ci_label) {
  est <- x$estimates
  x$ci_label <- ci_label
  est$axis <- vapply(
    est$measure,
    function(m) spicy_fmt("header_estimate_ci", m, ci_label),
    character(1),
    USE.NAMES = FALSE
  )
  # A panel per model, "Model 2: OR"; per measure in a table of outcomes.
  est$panel <- if (x$stacked) {
    est$measure
  } else {
    unname(mapply(
      function(s, m) spicy_fmt("header_model_prefixed", s, m),
      est$series,
      est$measure
    ))
  }
  x$axis_mixed <- spicy_fmt(
    "header_estimate_ci",
    spicy_str("header_estimate"),
    ci_label
  )
  x$estimates <- est
  x
}

# The rows of a table of outcomes are its outcomes. On different scales, its
# one column is headed "Estimate": the measure is then the outcome's own.
.reg_plot_outcome_measures <- function(x, frames) {
  ob <- do.call(
    rbind,
    lapply(frames, function(f) {
      f$info$extras$outcome_blocks[
        c("outcome", "measure", "mixed_scale", "display")
      ]
    })
  )
  if (is.null(x)) {
    return(NULL)
  }
  x$stub <- spicy_str("row_outcome")
  if (!any(ob$mixed_scale)) {
    return(x)
  }
  own <- ob$measure[match(x$estimates$outcome, ob$outcome)]
  is_b <- x$estimates$token == "b"
  x$estimates$measure[is_b] <- own[is_b]
  # The header of its block names the measure of an outcome: its label does
  # not repeat it, "smoking (OR)".
  for (k in seq_len(nrow(ob))) {
    own <- x$rows$variable == ob$outcome[[k]]
    x$rows$label[own] <- sub(
      spicy_fmt("label_outcome_measure", ob$display[[k]], ob$measure[[k]]),
      ob$display[[k]],
      x$rows$label[own],
      fixed = TRUE
    )
  }
  x$stacked <- TRUE
  .reg_plot_texts(x, x$ci_label)
}

#' Plot the coefficients of a regression table
#'
#' `autoplot()` turns the table returned by [table_regression()],
#' [table_regression_uv()] or [table_regression_outcomes()] into a
#' coefficient plot: a point and its confidence interval per coefficient, in
#' the order and with the labels of the table, set out as the table is. It
#' returns a ggplot and draws nothing. `plot()` draws it.
#'
#' The plot is read from the table, not from the models. The arguments of
#' the table (`keep`, `order`, `labels`, `vcov`, `ci_level`, `exponentiate`)
#' therefore hold for the plot, and the numbers are those of
#' `output = "long"`. The interval is drawn even when the table does not
#' print it.
#'
#' Exponentiated coefficients (odds, rate, risk or hazard ratios) are on a
#' logarithmic axis with a line at 1; every other estimate is on a linear
#' axis with a line at 0. The header or the title of the axis names the
#' measure as the table heads it, and the level of the interval. An interval
#' with an infinite bound, or cut by `xlim`, ends with an arrow.
#'
#' Models with the same measure are drawn one under the other on each row,
#' told apart by color, lightness and shape; the header has the symbol of
#' each model before its name. Models with different measures (the
#' coefficients of a linear model beside odds ratios) have one panel each,
#' with their own axis. The outcomes of [table_regression_outcomes()] have
#' one block of rows per measure. So does a `VGAM::vglm()` fit whose linear
#' predictors are not all exponentiated.
#'
#' Only the coefficients of the mean model are drawn. The thresholds of an
#' ordinal model, the random effects, the smooth terms, the zero or
#' dispersion part of a model with several parts and the fit statistics stay
#' in the table.
#'
#' The effects of an ordinal model that differ by threshold are drawn, one
#' row per threshold, under `Non-proportional effects` as in the table. In
#' an `ordinal::clm()` fit they are effects on the thresholds, with the
#' opposite sign: a positive one makes the lower categories more likely,
#' where a positive coefficient of the other predictors makes the higher
#' ones more likely.
#'
#' @section Size and look:
#' `r spicy:::.sec_anchor("Size and look")`
#' The columns of text are as wide as their text and the plot takes the
#' rest, so that a narrow figure leaves it little room. The attribute
#' `"spicy_size"` of the result suggests a `width` and a `height` in inches,
#' for [ggplot2::ggsave()] or the options of a chunk.
#'
#' An interval narrower than its point is hidden behind it. `values = TRUE`
#' prints its limits.
#'
#' Save a PDF with [grDevices::cairo_pdf()], as in
#' `ggsave("plot.pdf", p, device = cairo_pdf)`: it embeds the fonts, whereas
#' `pdf()` can replace, with a warning, characters such as the dash of the
#' reference levels or a Greek letter.
#'
#' The result is a ggplot. `labs()` sets the titles, that of the axis
#' included. `scale_colour_manual()` and `scale_shape_manual()` change the
#' estimates and the symbols of the header. `theme()` changes the titles and
#' the ticks. `theme(geom = element_geom(family = ))` gives the font of the
#' labels and of the values. These are drawn inside the figure: they are not
#' the text of an axis, and `theme(axis.text.y = )` does not reach them. The
#' axis is set by `xlim` and `breaks`, not by `scale_x_continuous()` or
#' `coord_cartesian()`. A complete theme such as `theme_bw()` replaces the
#' layout of the plot: it frames the panels and covers the rules between the
#' variables. Change single settings with `theme()`.
#'
#' The colors of the models are a near-black, then those of Okabe and Ito,
#' which color-blind readers can tell apart.
#'
#' @param object,x A regression table, the default output of
#'   [table_regression()], [table_regression_uv()] or
#'   [table_regression_outcomes()]. The other outputs (`"data.frame"`,
#'   `"long"`, `"tinytable"`, `"gt"`, `"flextable"`) and stacked tables have
#'   no plot: ask for it on the default output, before or beside them.
#' @param ... For `plot()`, passed to `autoplot()`. `autoplot()` takes no
#'   other argument.
#' @param estimate The estimate to draw, among those the table shows:
#'   `"b"` (coefficients), `"beta"` (standardized coefficients), `"ame"`
#'   (average marginal effects), `"rmst"` or `"risk_diff"` (differences in
#'   restricted mean survival time or in risk). By default, the first of them
#'   in the columns of the table.
#' @param intercept Draw the intercept, or those of a model with several
#'   linear predictors? `FALSE` by default: its scale is rarely that of the
#'   other coefficients. `TRUE` needs a table that shows it
#'   (`show_intercept = TRUE`).
#' @param reference Draw the reference level of each factor, as a hollow
#'   point at the null value? `TRUE` by default. A table without rows for
#'   the reference levels (`reference_style`) has none to draw.
#' @param values Print the numbers beside the plot? `FALSE` (default),
#'   `TRUE` for every column the table shows, or some of them, by their
#'   names in `show_columns` and in the order wanted: `c("b", "ci")`. The
#'   numbers are those of the table, with its `digits`. An estimate and its
#'   interval share a column.
#' @param layout `"stacked"` (default) sets the levels of a factor under its
#'   name, `"columns"` in a column beside it.
#' @param models `"dodge"` (default) draws the models on the same rows,
#'   `"panels"` in a panel each. Models with different measures always have
#'   a panel each.
#' @param xlim Two numbers, the ends of the axis, in the unit it shows: odds
#'   ratios, not their logarithm. They contain the value of no effect. An
#'   interval that goes beyond them ends with an arrow. By default, the axis
#'   holds every interval.
#' @param breaks The ticks of the axis, in the unit it shows. Neither
#'   `breaks` nor `xlim` applies to panels with different measures.
#' @param plot_width The share of the width of the figure the plot takes,
#'   between 0 and 1. The labels have what is left. By default, the plot
#'   takes what the text leaves (see `r spicy:::.sec_link("Size and look")`).
#' @param font_size Size of the text, in points, from 6 to 24. The points and
#'   the lines follow it.
#' @param colors One color, or one per model, in the order of the table or
#'   named by model. With one color, the shapes tell the models apart.
#'
#' @return `autoplot()` returns a ggplot object, with a suggested size in
#'   its attribute `"spicy_size"`. `plot()` returns it invisibly, after
#'   drawing it.
#'
#' @seealso [table_regression()]
#'
#' @examplesIf rlang::is_installed("ggplot2", version = "4.0.0")
#' fit <- lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
#' plot(table_regression(fit))
#'
#' # Beside another output: the plot takes the table of the default one
#' numbers <- table_regression(fit, output = "data.frame")
#' plot(table_regression(fit))
#'
#' # Odds ratios on a logarithmic axis
#' logit <- glm(smoking ~ age + sex + physical_activity,
#'   data = sochealth, family = binomial
#' )
#' odds <- table_regression(logit,
#'   exponentiate = TRUE,
#'   show_columns = c("b", "ci", "p")
#' )
#' plot(odds)
#'
#' # The numbers of the table beside the plot
#' plot(odds, values = TRUE)
#' plot(odds, values = c("b", "ci"), layout = "columns")
#'
#' # Two models, on the same rows or in a panel each
#' library(ggplot2)
#' small <- lm(wellbeing_score ~ age + sex, data = sochealth)
#' both <- table_regression(list(Crude = small, Adjusted = fit))
#' plot(both, models = "panels")
#' p <- autoplot(both) + labs(title = "Well-being score")
#' p
#'
#' # The size the figure needs, in inches
#' attr(p, "spicy_size")
#'
#' @name plot.spicy_regression_table
NULL

#' @rdname plot.spicy_regression_table
#' @exportS3Method ggplot2::autoplot
autoplot.spicy_regression_table <- function(
  object,
  ...,
  estimate = NULL,
  intercept = FALSE,
  reference = TRUE,
  values = FALSE,
  layout = c("stacked", "columns"),
  models = c("dodge", "panels"),
  xlim = NULL,
  breaks = NULL,
  plot_width = NULL,
  font_size = 9,
  colors = NULL
) {
  .spicy_require("ggplot2", "The plot of a regression table")
  .reg_refuse_cut(object, "autoplot")
  if (...length() > 0L) {
    spicy_abort(
      c(
        "`autoplot()` of a regression table takes no other argument.",
        "i" = "Its arguments are in `?plot.spicy_regression_table`. Add the titles, scales and themes of ggplot2 to its result."
      ),
      class = "spicy_invalid_input"
    )
  }
  for (arg in c("intercept", "reference")) {
    val <- get(arg)
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      spicy_abort(
        sprintf("`%s` must be `TRUE` or `FALSE`.", arg),
        class = "spicy_invalid_input"
      )
    }
  }
  layout <- spicy_match_arg(layout)
  models <- spicy_match_arg(models)
  x <- attr(object, "spicy_plot", exact = TRUE)
  struct <- attr(object, "structured", exact = TRUE)
  if (is.null(x)) {
    has_column <- any(vapply(
      struct$col_meta,
      function(m) isTRUE(m$token %in% .REG_PLOT_TOKENS),
      logical(1)
    ))
    spicy_abort(
      if (has_column) {
        c(
          "The table has no coefficient to plot.",
          "i" = "Its thresholds, random effects and other parts stay in the table."
        )
      } else {
        c(
          "The table has no estimate to plot.",
          "i" = "Build it with an estimate in `show_columns`: \"b\", \"beta\" or \"ame\"."
        )
      },
      class = "spicy_invalid_input"
    )
  }
  shown <- unique(x$estimates$token)
  estimate <- estimate %||% shown[[1L]]
  if (
    !is.character(estimate) || length(estimate) != 1L || !estimate %in% shown
  ) {
    spicy_abort(
      c(
        "`estimate` must name one estimate the table shows.",
        "i" = sprintf(
          "This table shows %s; add another to its `show_columns`.",
          .fmt_and(paste0("\"", shown, "\""))
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  d <- .reg_plot_rows(x, estimate, intercept, reference)
  .reg_plot_build(
    d,
    x,
    struct,
    list(
      values = values,
      layout = layout,
      models = models,
      xlim = xlim,
      breaks = breaks,
      plot_width = plot_width,
      font_size = font_size,
      colors = colors
    ),
    attr(object, "decimal_mark", exact = TRUE) %||% "."
  )
}

#' @rdname plot.spicy_regression_table
#' @exportS3Method base::plot
plot.spicy_regression_table <- function(x, ...) {
  p <- autoplot.spicy_regression_table(x, ...)
  print(p)
  invisible(p)
}

# The other outputs of the regression functions: refused by a message that
# names the output to call the method on.
.reg_plot_refuse <- function(object, ...) {
  what <- if (inherits(object, "spicy_stack_table")) {
    "a stacked table"
  } else {
    "a rendered table"
  }
  spicy_abort(
    c(
      sprintf("`plot()` and `autoplot()` do not take %s.", what),
      "i" = "Call them on the default output of `table_regression()`, with its models side by side."
    ),
    class = "spicy_unsupported",
    call = NULL
  )
}

#' @exportS3Method ggplot2::autoplot spicy_stack_table
autoplot.spicy_stack_table <- .reg_plot_refuse

# The first argument of the generic is `x`.
#' @exportS3Method base::plot spicy_stack_table
plot.spicy_stack_table <- function(x, ...) {
  .reg_plot_refuse(x, ...)
}

#' @exportS3Method ggplot2::autoplot spicy_gt
autoplot.spicy_gt <- .reg_plot_refuse

#' @exportS3Method ggplot2::autoplot spicy_flextable
autoplot.spicy_flextable <- .reg_plot_refuse

# The rows and the estimates to draw. A row stays when one series has the
# estimate asked for, or its reference; a header stays when one of its rows
# does.
.reg_plot_rows <- function(x, estimate, intercept, reference) {
  est <- x$estimates[x$estimates$token == estimate, , drop = FALSE]
  if (!intercept) {
    est <- est[!est$intercept, , drop = FALSE]
  } else if (!any(est$intercept)) {
    spicy_abort(
      c(
        "The table has no intercept to plot.",
        "i" = if (any(x$estimates$intercept)) {
          sprintf("The estimate \"%s\" has none; \"b\" does.", estimate)
        } else {
          "Build the table with `show_intercept = TRUE`, if the model has one."
        }
      ),
      class = "spicy_invalid_input",
      call = rlang::caller_env()
    )
  }
  if (!reference) {
    est <- est[!est$reference, , drop = FALSE]
  }
  drawn <- !est$reference
  if (!any(drawn & !is.na(est$estimate))) {
    spicy_abort(
      c(
        "The table has no coefficient to plot.",
        "i" = "Its intercept is drawn with `intercept = TRUE`."
      ),
      class = "spicy_invalid_input",
      call = rlang::caller_env()
    )
  }
  if (all(is.na(est$conf.low[drawn]) & is.na(est$conf.high[drawn]))) {
    spicy_abort(
      "The coefficients of the table have no confidence interval to plot.",
      class = "spicy_invalid_input",
      call = rlang::caller_env()
    )
  }
  # One scale per measure: a reference row carries no scale of its own.
  est$ratio <- est$measure %in% est$measure[est$ratio]
  rows <- x$rows
  keep <- seq_len(nrow(rows)) %in% est$row
  for (i in rev(which(rows$header & !keep))) {
    below <- which(seq_len(nrow(rows)) > i & rows$indent == 0L)
    last <- c(below, nrow(rows) + 1L)[[1L]] - 1L
    keep[[i]] <- any(keep[seq_len(last)[-seq_len(i)]])
  }
  list(estimates = est, rows = rows, keep = which(keep))
}

# The arguments of the look, checked. `ratio`: is each axis of the plot one
# of ratios? `mixed`: do its axes differ in their measure?
.reg_plot_check_look <- function(o, series, ratio, mixed) {
  call <- rlang::caller_env(2L)
  refuse <- function(...) {
    spicy_abort(c(...), class = "spicy_invalid_input", call = call)
  }
  number <- function(v) is.numeric(v) && length(v) > 0L && all(is.finite(v))
  for (arg in c("xlim", "breaks")) {
    v <- o[[arg]]
    if (is.null(v)) {
      next
    }
    if (!number(v) || (arg == "xlim" && (length(v) != 2L || v[1] >= v[2]))) {
      refuse(sprintf(
        "`%s` must be %s.",
        arg,
        if (arg == "xlim") {
          "two increasing numbers"
        } else {
          "a numeric vector, without missing values"
        }
      ))
    }
    if (mixed) {
      refuse(
        sprintf("`%s` needs estimates on one scale.", arg),
        "i" = "The panels of this plot have different measures, each with its own axis."
      )
    }
    if (ratio && any(v <= 0)) {
      refuse(sprintf(
        "`%s` must be positive: the axis is one of ratios.",
        arg
      ))
    }
  }
  null <- if (ratio) 1 else 0
  if (!is.null(o$xlim) && (o$xlim[1] > null || o$xlim[2] < null)) {
    refuse(sprintf("`xlim` must contain %d, the value of no effect.", null))
  }
  pw <- o$plot_width
  if (!is.null(pw) && !(number(pw) && length(pw) == 1L && pw > 0 && pw < 1)) {
    refuse("`plot_width` must be a single number between 0 and 1.")
  }
  fs <- o$font_size
  if (!(number(fs) && length(fs) == 1L && fs >= 6 && fs <= 24)) {
    refuse("`font_size` must be a single number of points, from 6 to 24.")
  }
  if (!is.null(o$colors)) {
    ok <- is.character(o$colors) &&
      !anyNA(o$colors) &&
      length(o$colors) %in% c(1L, length(series)) &&
      (is.null(names(o$colors)) || setequal(names(o$colors), series)) &&
      !inherits(try(grDevices::col2rgb(o$colors), silent = TRUE), "try-error")
    if (!ok) {
      refuse(sprintf(
        "`colors` must be one color, or one for each of the %d models, in their order or under their names.",
        length(series)
      ))
    }
  }
}

# The statistics to print beside the plot, as `values` asks for them: a list
# of columns per series of `est`, each with the cells of the rows `at` of the
# typed body. An estimate and its interval are two columns under one label,
# which keeps the estimates aligned.
.reg_plot_values <- function(x, est, at, struct, values) {
  shown <- x$columns
  if (isFALSE(values)) {
    return(rep(list(list()), length(unique(est$series))))
  }
  if (!isTRUE(values)) {
    if (!is.character(values) || !length(values) || anyNA(values)) {
      spicy_abort(
        "`values` must be `TRUE`, `FALSE` or names of `show_columns`.",
        class = "spicy_invalid_input",
        call = rlang::caller_env(2L)
      )
    }
    absent <- setdiff(values, shown$token)
    if (length(absent) > 0L) {
      spicy_abort(
        c(
          sprintf(
            "`values` asks for %s, which the table does not show.",
            .fmt_and(paste0("\"", absent, "\""))
          ),
          "i" = sprintf(
            "This table shows %s; add another to its `show_columns`.",
            .fmt_and(paste0("\"", unique(shown$token), "\""))
          )
        ),
        class = "spicy_invalid_input",
        call = rlang::caller_env(2L)
      )
    }
    shown <- shown[shown$token %in% values, , drop = FALSE]
    shown <- shown[order(match(shown$token, values)), , drop = FALSE]
  }
  text <- .format_structured_to_string_body(struct)
  # The rows are numbered without the Outcome row and without those of a
  # statistic below its estimate.
  role <- struct$body[[".row_role"]]
  at <- which(!role %in% c("outcome", .REG_BELOW_ROLES))[at]
  cells <- function(k) {
    key <- shown$key[[k]]
    if (!shown$ci[[k]]) {
      return(text[[key]][at])
    }
    b <- c(
      .reg_ci_sub_name(key, .REG_CI_ROLE_LL),
      .reg_ci_sub_name(key, .REG_CI_ROLE_UL)
    )
    st <- .struct_cell_status(struct, b[[1L]])
    st <- ifelse(nzchar(st), st, .struct_cell_status(struct, b[[2L]]))
    out <- .reg_ci_joined_cells(
      struct$body,
      b[[1L]],
      b[[2L]],
      struct$col_meta,
      st,
      x$pair,
      struct$format_spec$decimal_mark
    )
    ifelse(is.na(out), text[[b[[1L]]]], out)[at]
  }
  same <- function(a, b) (is.na(a) & is.na(b)) | a %in% b
  series <- est[!duplicated(est$series), , drop = FALSE]
  lapply(seq_len(nrow(series)), function(s) {
    level <- series$level[[s]]
    # The columns of an average marginal effect per category: those of the
    # category the series is.
    own <- which(
      shown$model_id == series$model_id[[s]] &
        (if (is.na(level)) TRUE else shown$level %in% level)
    )
    out <- list()
    done <- integer(0)
    for (k in own) {
      if (k %in% done) {
        next
      }
      kin <- own[
        same(shown$type[own], shown$type[[k]]) &
          same(shown$level[own], shown$level[[k]])
      ]
      # The label without the category, which heads the columns.
      label <- function(j) {
        if (is.na(level)) {
          return(shown$label[[j]])
        }
        sub(paste0(" ", level), "", shown$label[[j]], fixed = TRUE)
      }
      value <- kin[shown$token[kin] %in% .REG_PLOT_TOKENS]
      ci <- kin[shown$ci[kin]]
      pair <- length(value) == 1L && length(ci) == 1L && k %in% c(value, ci)
      drawn <- shown$token[[k]] == series$token[[s]] ||
        (pair && shown$token[[value]] == series$token[[s]])
      if (pair) {
        out <- c(
          out,
          list(
            list(
              cells = cells(value),
              pair = TRUE,
              first = TRUE,
              drawn = drawn
            ),
            list(
              cells = cells(ci),
              label = spicy_fmt("header_estimate_ci", label(value), label(ci)),
              pair = TRUE,
              first = FALSE,
              drawn = drawn
            )
          )
        )
        done <- c(done, value, ci)
      } else {
        out <- c(
          out,
          list(list(
            cells = cells(k),
            label = label(k),
            pair = FALSE,
            first = FALSE,
            drawn = drawn
          ))
        )
      }
    }
    out
  })
}

# A label on lines of at most `width` characters.
.reg_plot_wrap <- function(text, width) {
  vapply(
    text,
    function(s) paste(strwrap(s, width + 1L), collapse = "\n"),
    character(1),
    USE.NAMES = FALSE
  )
}

.reg_plot_n_lines <- function(text) {
  lengths(regmatches(text, gregexpr("\n", text, fixed = TRUE))) + 1L
}

# Where each row stands. `y` is its middle, counted down from the rule under
# the header in rows of text, `name_y` that of its label, `sep` the rule
# above it (NA without one). A row is as high as its label and as the
# estimates side by side on it (`n_est`). One set of heights per block, the
# rows of one axis.
.reg_plot_lay_rows <- function(rows, n_est, columns) {
  n <- nrow(rows)
  # The height of each line of a label after its first.
  more <- 0.74 * (.reg_plot_n_lines(rows$text) - 1)
  h <- pmax(1 + more, 0.5 * n_est + ifelse(n_est > 1L, 0.3, 0))
  below <- rep(0, n)
  first <- !duplicated(rows$block)
  # With the variables in a column of their own, the header of a factor
  # stands on the line of its first level.
  rows$up <- columns & rows$header & n_est == 0L
  if (columns) {
    for (k in which(rows$up)) {
      last <- c(which(rows$start & seq_len(n) > k), n + 1L)[[1L]] - 1L
      below[[last]] <- max(0, h[[k]] - sum(h[(k + 1L):last]))
      h[[k]] <- 0
    }
  }
  gap <- ifelse(first, 0.2, ifelse(rows$start, 0.45, 0))
  bottom <- stats::ave(gap + h + below, rows$block, FUN = cumsum)
  rows$y <- bottom - below - h / 2
  rows$name_y <- rows$y
  k <- which(rows$up)
  rows$name_y[k] <- rows$y[k + 1L] + more[k] / 2
  rows$sep <- ifelse(
    rows$start & !first,
    bottom - below - h - gap / 2,
    NA_real_
  )
  # The foot of the block, where its axis is.
  rows$foot <- stats::ave(bottom, rows$block, FUN = max) + 0.25
  rows
}

# The ticks and the limits of an axis, from the numbers drawn on it, on the
# scale of the axis: the decimal logarithm of a ratio.
.reg_plot_axis <- function(v, ratio, breaks = NULL, xlim = NULL) {
  to <- if (ratio) log10 else identity
  rg <- range(c(v[is.finite(v)], 0))
  if (diff(rg) < 1e-8) {
    rg <- if (ratio) log10(c(0.5, 2)) else c(-1, 1)
  }
  if (!is.null(xlim)) {
    rg <- to(xlim)
  }
  at <- if (!is.null(breaks)) {
    sort(unique(to(breaks)))
  } else if (ratio) {
    log10(.reg_plot_ratio_breaks(10^rg[[1L]], 10^rg[[2L]]))
  } else {
    pretty(rg, 4)
  }
  if (!is.null(xlim)) {
    at <- at[at >= rg[[1L]] - 1e-8 & at <= rg[[2L]] + 1e-8]
  } else if (is.null(breaks)) {
    # No axis much longer than what it shows.
    near <- (if (ratio) 0.15 else 0.06) * diff(rg)
    at <- at[at >= rg[[1L]] - near & at <= rg[[2L]] + near]
  }
  if (is.null(xlim)) {
    rg <- range(rg, at)
  }
  # ggplot2 leaves out the labels that would overlap (`check.overlap`), the
  # first and the last of the vector being the last it leaves out: the value
  # of no effect comes first.
  at <- c(at[abs(at) < 1e-8], at[abs(at) >= 1e-8])
  list(limits = rg, breaks = at)
}

# The ticks of an axis of ratios: 0.5 and 2 at the same distance of 1.
.reg_plot_ratio_breaks <- function(lo, hi) {
  doublings <- log2(hi / lo)
  if (doublings < 5.5) {
    b <- 2^(round(log2(lo)):round(log2(hi)))
    if (length(b) >= 3L) {
      return(b)
    }
    b <- pretty(c(lo, hi), 4)
    return(b[b > 0])
  }
  k <- floor(log10(lo)):ceiling(log10(hi))
  if (length(k) <= 4L) {
    return(sort(c(10^k, 3 * 10^k)))
  }
  10^k[k %% ceiling((length(k) - 1L) / 6) == 0]
}

# The widths of the columns of text, in points: that of the longest cell, and
# the space (`gap`) that parts it from its neighbor. A label of `heads` wider
# than the columns it stands over widens the first of them; a `symbol` comes
# before it. `measure` gives the width of texts in points.
.reg_plot_widths <- function(cols, heads, size, measure) {
  out <- vapply(
    cols,
    function(col) measure(col$text, col$bold) + col$gap * size,
    numeric(1)
  )
  for (h in heads) {
    j <- h$over[[1L]]
    room <- sum(out[h$over]) - cols[[j]]$gap * size
    need <- measure(h$text, TRUE) + h$symbol * size
    out[[j]] <- out[[j]] + max(0, need - room)
  }
  out
}

# The width of the widest of some texts on the device that draws them, in
# the font of the plot.
.reg_plot_measure <- function(size, family) {
  function(text, bold) {
    # A place per text: grid draws, and measures, one text per place.
    g <- grid::textGrob(
      text,
      x = rep(grid::unit(0.5, "npc"), length(text)),
      gp = grid::gpar(
        fontsize = size,
        fontfamily = family,
        fontface = ifelse(bold, "bold", "plain")
      )
    )
    grid::convertWidth(grid::grobWidth(g), "pt", valueOnly = TRUE)
  }
}

# The names of the models in the header, each after the symbol of its
# estimates: a layer, so that the scales of the plot reach the symbols. In a
# row over the plot (`mode = "row"`), or over the columns of the model:
# right-aligned, or centered on them.
.reg_plot_key <- function(data, mode, size, span = NULL) {
  .data <- rlang::.data
  key <- ggplot2::ggproto(
    "GeomRegressionKey",
    ggplot2::Geom,
    required_aes = c("y", "label"),
    default_aes = ggplot2::aes(
      colour = "black",
      shape = 21,
      family = ggplot2::from_theme(!!rlang::sym("family"))
    ),
    draw_key = ggplot2::draw_key_blank,
    extra_params = c("na.rm", "mode", "size", "span"),
    draw_panel = function(data, panel_params, coord, mode, size, span) {
      data$x <- 0
      y <- coord$transform(data, panel_params)$y
      gp <- function(...) {
        grid::gpar(
          fontsize = size,
          fontface = "bold",
          fontfamily = data$family[[1L]],
          ...
        )
      }
      measure <- .reg_plot_measure(size, data$family[[1L]])
      w <- vapply(data$label, measure, numeric(1), bold = TRUE)
      em <- size * 1.05
      # `x`: the left end of each name, in points from the middle of the
      # plot or from the right end of the columns.
      if (mode == "row") {
        x <- after <- numeric(length(w))
        for (l in unique(data$y)) {
          i <- which(data$y == l)
          ends <- cumsum(w[i] + em + size * c(rep(1.1, length(i) - 1L), 0))
          total <- ends[[length(i)]]
          before <- c(0, ends[-length(i)]) + em
          x[i] <- before - total / 2
          after[i] <- total - before
        }
        # Centered on the plot, but never beyond its right end.
        at <- grid::unit.pmin(
          grid::unit(0.5, "npc") + grid::unit(x, "pt"),
          grid::unit(1, "npc") - grid::unit(after, "pt")
        )
      } else {
        # `span()`: the points the columns of the model take.
        x <- if (mode == "center") -(span(measure) + w - em) / 2 else -w
        at <- grid::unit(1, "npc") + grid::unit(x, "pt")
      }
      fill <- data$colour
      edge <- ifelse(data$shape %in% 21:25, "white", fill)
      grid::grobTree(
        grid::pointsGrob(
          at - grid::unit(0.62 * size, "pt"),
          grid::unit(y, "npc"),
          pch = data$shape,
          size = grid::unit(0.72 * size, "pt"),
          gp = grid::gpar(col = edge, fill = fill, lwd = 0.5)
        ),
        grid::textGrob(
          data$label,
          at,
          grid::unit(y, "npc"),
          hjust = 0,
          gp = gp(col = .REG_PLOT_INK, lineheight = 1.2)
        )
      )
    }
  )
  ggplot2::layer(
    geom = key,
    stat = "identity",
    position = "identity",
    data = data,
    mapping = ggplot2::aes(
      y = .data$y,
      label = .data$label,
      colour = .data$model,
      shape = .data$model
    ),
    params = list(mode = mode, size = size, span = span),
    inherit.aes = FALSE,
    show.legend = FALSE
  )
}

# The rows to draw, with what decides of their look: `name`, the row of a
# variable and not of a level; `start`, the first row of a variable; `ref`,
# a reference level; `block`, the axis it is drawn on.
.reg_plot_label_rows <- function(d, est, columns) {
  rows <- d$rows[d$keep, , drop = FALSE]
  rows$i <- d$keep
  # A header is in the block of its first level.
  rows$block <- est$block[match(rows$i, est$row)]
  for (k in rev(which(is.na(rows$block)))) {
    rows$block[[k]] <- rows$block[[k + 1L]]
  }
  rows$name <- rows$header | (rows$indent == 0L & is.na(rows$level))
  before <- c(NA, rows$variable[-nrow(rows)])
  rows$start <- rows$name |
    (rows$indent == 0L & !(rows$variable == before) %in% TRUE)
  rows$ref <- rows$i %in% est$row[est$reference]
  text <- trimws(rows$label)
  # The weight of the text marks a variable: no colon after it.
  text[rows$header] <- sub(
    "[ \u00A0]*:($| \\[)",
    "\\1",
    text[rows$header]
  )
  rows$text <- .reg_plot_wrap(text, if (columns) 26 else 34)
  rows
}

# The ggplot of the rows and estimates `.reg_plot_rows()` keeps: a table
# whose columns are the panels of a facet, one of labels, one or more of
# estimates, those of the values. `o` holds the arguments of the look.
.reg_plot_build <- function(d, x, struct, o, decimal_mark) {
  est <- d$estimates
  series <- unique(est$series)
  n <- length(series)
  split <- length(unique(est$measure)) > 1L
  # Outcomes or rows of a model on different scales: a block of rows per
  # measure, with its header and its axis. Models: a panel each.
  several <- function(by) {
    any(tapply(est$measure, by, function(m) length(unique(m))) > 1L)
  }
  stacked <- split && (x$stacked || several(est$series))
  if (stacked && several(est$row)) {
    spicy_abort(
      c(
        "The models of the table have too many scales for one plot.",
        "i" = "One has rows on different scales, and the scale of a row differs between others. Plot them from separate tables."
      ),
      class = "spicy_unsupported",
      call = rlang::caller_env()
    )
  }
  panels <- n > 1L && (o$models == "panels" || (split && !stacked))
  columns <- o$layout == "columns"
  size <- o$font_size
  k <- size / 9
  .reg_plot_check_look(o, series, any(est$ratio), split)
  est$s <- match(est$series, series)
  est$block <- if (stacked) match(est$measure, unique(est$measure)) else 1L
  est$plot <- if (panels) est$s else rep(1L, nrow(est))
  blocks <- seq_len(max(est$block))
  plots <- seq_len(max(est$plot))
  est$model <- factor(est$series, levels = series)

  # ---- Rows and their estimates -------------------------------------------
  rows <- .reg_plot_label_rows(d, est, columns)
  drawn <- !est$reference & !is.na(est$estimate)
  n_est <- vapply(rows$i, function(i) sum(est$row[drawn] == i), integer(1))
  rows <- .reg_plot_lay_rows(
    rows,
    if (panels) pmin(n_est, 1L) else n_est,
    columns
  )
  est$y <- rows$y[match(est$row, rows$i)]
  dodged <- drawn & !panels
  # The models of a row one under the other, the first on top.
  est$y[dodged] <- est$y[dodged] +
    0.5 *
      (stats::ave(est$s[dodged], est$row[dodged], FUN = rank) -
        (n_est[match(est$row[dodged], rows$i)] + 1) / 2)

  # ---- Axes ---------------------------------------------------------------
  to_axis <- function(v) {
    ifelse(est$ratio, suppressWarnings(log10(v)), v)
  }
  est$x <- ifelse(est$reference, 0, to_axis(est$estimate))
  est$low <- to_axis(est$conf.low)
  est$high <- to_axis(est$conf.high)
  axes <- list()
  est$from <- est$to <- NA_real_
  for (b in blocks) {
    for (p in plots) {
      # Panels of one measure have one axis.
      on <- est$block == b & (stacked | !split | est$plot == p)
      axis <- .reg_plot_axis(
        c(est$x[on], est$low[on], est$high[on]),
        any(est$ratio[on]),
        o$breaks,
        o$xlim
      )
      axis$ratio <- any(est$ratio[on])
      at <- est$block == b & est$plot == p
      est$from[at] <- axis$limits[[1L]]
      est$to[at] <- axis$limits[[2L]]
      axes[[.reg_plot_panel(b, paste0("plot", p))]] <- axis
    }
  }
  # An interval cut by the end of the axis is drawn up to it, and an arrow
  # says that it goes on. An estimate beyond the axis is not drawn.
  cut_low <- drawn & (est$low < est$from - 1e-8) %in% TRUE
  cut_high <- drawn & (est$high > est$to + 1e-8) %in% TRUE
  est$x[(est$x < est$from - 1e-8 | est$x > est$to + 1e-8) %in% TRUE] <- NA
  stub <- 0.03 * (est$to - est$from)
  arrows <- rbind(
    data.frame(
      est[cut_low, ],
      xend = est$from[cut_low],
      xstart = (est$from + stub)[cut_low]
    ),
    data.frame(
      est[cut_high, ],
      xend = est$to[cut_high],
      xstart = (est$to - stub)[cut_high]
    )
  )
  est$low <- pmin(pmax(est$low, est$from), est$to)
  est$high <- pmin(pmax(est$high, est$from), est$to)

  # ---- Values -------------------------------------------------------------
  cells <- .reg_plot_values(x, est, rows$at, struct, o$values)
  dash <- spicy_str("cell_undefined")
  up <- which(rows$up)
  for (s in seq_along(cells)) {
    dashed <- rep(FALSE, nrow(rows))
    for (j in seq_along(cells[[s]])) {
      v <- cells[[s]][[j]]$cells
      # One dash per model on the row of a reference level.
      dashes <- rows$ref & v == dash
      v[dashes & (dashed | cells[[s]][[j]]$first)] <- ""
      dashed <- dashed | v == dash
      # The test of a factor stands on its header, which has no line of its
      # own when the variables have their column.
      v[up + 1L] <- ifelse(nzchar(v[up + 1L]), v[up + 1L], v[up])
      v[up] <- ""
      cells[[s]][[j]]$cells <- v
    }
  }
  beside <- lengths(cells) > 0L
  # The names of the models stand over their columns, and the labels of the
  # columns under them. A model whose only column is the estimate drawn
  # needs no label: the title of the axis has it.
  over <- n > 1L && !panels && any(beside)
  labeled <- !over ||
    stacked ||
    !all(vapply(
      cells[beside],
      function(g) length(g) == 1L + g[[1L]]$pair && g[[1L]]$drawn,
      logical(1)
    ))

  # The measure of a block stands over its plot unless its values have it,
  # and the names of several models one line above.
  titled <- any(vapply(
    unlist(cells, recursive = FALSE),
    function(col) col$pair && col$drawn,
    logical(1)
  ))
  raised <- (stacked && n > 1L && !titled) * 1.05

  # ---- Columns of the figure ----------------------------------------------
  # The labels of the levels: under their variable, or in their own column.
  own <- columns & rows$indent > 0L
  label <- ifelse(
    columns | rows$indent == 0L,
    rows$text,
    paste0("   ", gsub("\n", "\n   ", rows$text, fixed = TRUE))
  )
  cols <- list(
    name = list(
      text = c(x$stub, label[!own]),
      bold = c(TRUE, rows$name[!own]),
      gap = 1
    )
  )
  if (columns) {
    cols$level <- list(text = c("", label[own]), bold = FALSE, gap = 1)
  }
  value_id <- lapply(seq_len(n), function(s) {
    sprintf("value%d_%d", s, seq_along(cells[[s]]))
  })
  for (p in plots) {
    cols[[paste0("plot", p)]] <- list(text = "", bold = FALSE, gap = 0)
    for (s in if (panels) p else seq_len(n)) {
      for (j in seq_along(cells[[s]])) {
        # An interval is close to its estimate.
        near <- cells[[s]][[j]]$pair && !cells[[s]][[j]]$first
        cols[[value_id[[s]][[j]]]] <- list(
          text = cells[[s]][[j]]$cells,
          bold = FALSE,
          gap = if (near) 0.35 else 1.5
        )
      }
    }
  }
  ids <- names(cols)

  # ---- Header -------------------------------------------------------------
  # Counted down from the rule under it, as the rows are.
  line <- -0.55
  names_text <- .reg_plot_wrap(
    (if (stacked || !split || !panels) est$series else est$panel)[
      match(series, est$series)
    ],
    if (panels) max(12, 48 %/% n) else 22
  )
  n_lines <- .reg_plot_n_lines(names_text)
  in_row <- if (n > 1L && !panels) which(!beside) else integer(0)
  row_line <- .reg_plot_fill_lines(nchar(series[in_row]) + 3L, 46L)
  extra <- max(
    if (panels) 0.74 * (n_lines - 1) + raised,
    if (over) 0.74 * (n_lines[beside] - 1) + labeled * 1.05,
    row_line - 1 + raised,
    0
  )
  top <- -1.15 - extra
  names_y <- line -
    (if (panels) raised else (over && labeled) * 1.05) -
    0.74 * (n_lines - 1) / 2

  text <- list()
  add <- function(b, col, y, label, x = 0, bold = FALSE) {
    n <- length(label)
    if (n == 0L) {
      return(NULL)
    }
    text[[length(text) + 1L]] <<- data.frame(
      panel = rep_len(.reg_plot_panel(b, col), n),
      x = rep_len(x, n),
      y = rep_len(y, n),
      label = label,
      hjust = rep_len(x, n),
      face = rep_len(ifelse(bold, "bold", "plain"), n),
      colour = .REG_PLOT_INK
    )
  }
  heads <- list()
  spans <- list()
  add_head <- function(label, to, symbol = 0) {
    heads[[length(heads) + 1L]] <<- list(
      text = label,
      over = match(to, ids),
      symbol = symbol
    )
  }
  for (b in blocks) {
    here <- rows$block == b
    at <- which(here & !own)
    add(b, "name", line, x$stub, bold = TRUE)
    add(b, "name", rows$name_y[at], label[at], bold = rows$name[at])
    at <- which(here & own)
    add(b, "level", rows$y[at], label[at])
    # The measure of the rows of a block, or of those of a model.
    own_text <- function(s, what) {
      est[[what]][est$block == b & (stacked | est$s == s)][1L]
    }
    for (s in seq_len(n)) {
      for (j in seq_along(cells[[s]])) {
        col <- cells[[s]][[j]]
        id <- value_id[[s]][[j]]
        add(b, id, rows$y[here], col$cells[here], x = 1)
        if (labeled && !col$first) {
          head <- if (col$drawn) {
            own_text(s, if (col$pair) "axis" else "measure")
          } else {
            col$label
          }
          add(b, id, line, head, x = 1, bold = TRUE)
          add_head(head, value_id[[s]][seq(j - col$pair, j)])
        }
      }
    }
    if (panels) {
      add(b, paste0("plot", plots), names_y, names_text, x = 0.5, bold = TRUE)
    }
    if (!titled && (n == 1L || stacked)) {
      label_b <- rep(own_text(1L, "axis"), length(plots))
      add(b, paste0("plot", plots), line, label_b, x = 0.5, bold = TRUE)
    }
  }
  text <- do.call(rbind, text)
  text <- text[!is.na(text$label) & nzchar(text$label), , drop = FALSE]
  # "p" is a symbol, set in italics.
  text$face[text$y == line & text$label == "p"] <- "bold.italic"
  soft <- rows[rows$ref, , drop = FALSE]
  text$colour[
    paste(text$panel, text$y) %in%
      paste(
        .reg_plot_panel(soft$block, if (columns) "level" else "name"),
        soft$y
      ) |
      text$label == dash
  ] <- .REG_PLOT_SOFT

  key <- list()
  if (length(in_row) > 0L) {
    key <- list(.reg_plot_key(
      data.frame(
        panel = rep(.reg_plot_panel(blocks, "plot1"), each = length(in_row)),
        y = rep(-(line - raised - (max(row_line) - row_line)), length(blocks)),
        label = rep(series[in_row], length(blocks)),
        model = factor(rep(series[in_row], length(blocks)), levels = series)
      ),
      "row",
      size
    ))
  }
  for (s in if (over) which(beside)) {
    id <- value_id[[s]]
    if (labeled) {
      spans[[length(spans) + 1L]] <- range(match(id, ids))
    }
    add_head(names_text[[s]], id, symbol = 1.1)
  }
  gap <- vapply(cols, `[[`, numeric(1), "gap")
  for (s in if (over) which(beside)) {
    key <- c(
      key,
      list(local({
        to <- match(value_id[[s]], ids)
        .reg_plot_key(
          data.frame(
            panel = .reg_plot_panel(blocks, value_id[[s]][[length(to)]]),
            y = -names_y[[s]],
            label = names_text[[s]],
            model = factor(series[[s]], levels = series)
          ),
          if (labeled && length(to) > 1L) "center" else "right",
          size,
          span = function(measure) {
            sum(.reg_plot_widths(cols, heads, size, measure)[to]) -
              gap[[to[[1L]]]] * size
          }
        )
      }))
    )
  }

  # ---- Layers -------------------------------------------------------------
  frame <- function(z, col) {
    z$panel <- .reg_plot_panel(z$block, col)
    z
  }
  panel_levels <- as.vector(outer(ids, blocks, function(i, b) {
    .reg_plot_panel(b, i)
  }))
  up_axis <- function(z) {
    z$panel <- factor(z$panel, levels = panel_levels)
    z$y <- -z$y
    z
  }
  foot <- rows$foot[match(blocks, rows$block)]
  est <- up_axis(frame(est, paste0("plot", est$plot)))
  arrows <- up_axis(frame(arrows, paste0("plot", arrows$plot)))
  text <- up_axis(text)
  key <- lapply(key, function(l) {
    l$data$panel <- factor(l$data$panel, levels = panel_levels)
    l
  })
  # The middle of a plot is that of its axis.
  mid <- vapply(axes, function(a) mean(a$limits), numeric(1))
  i <- match(as.character(text$panel), names(axes))
  text$x[!is.na(i)] <- mid[i[!is.na(i)]]
  null <- data.frame(
    panel = factor(names(axes), levels = panel_levels),
    x = 0,
    y = 0,
    yend = -foot[rep(blocks, each = length(plots))]
  )
  refs <- est[est$reference, , drop = FALSE]
  refs <- refs[!duplicated(refs[c("panel", "row")]), , drop = FALSE]
  one_look <- n == 1L || panels
  colors <- if (!is.null(o$colors)) {
    if (setequal(names(o$colors), series)) {
      o$colors <- o$colors[series]
    }
    rep_len(unname(o$colors), n)
  } else if (one_look) {
    rep(.REG_PLOT_INK, n)
  } else {
    rep_len(.REG_PLOT_COLORS, n)
  }
  shapes <- if (one_look) rep(21L, n) else rep_len(.REG_PLOT_SHAPES, n)
  title <- if (n == 1L) {
    NULL
  } else if (split) {
    x$axis_mixed
  } else {
    est$axis[[1L]]
  }

  scales <- lapply(panel_levels, function(id) {
    axis <- axes[[id]]
    if (is.null(axis)) {
      return(ggplot2::scale_x_continuous(
        breaks = NULL,
        limits = c(0, 1),
        expand = ggplot2::expansion(0)
      ))
    }
    shown <- if (axis$ratio) 10^axis$breaks else axis$breaks
    ggplot2::scale_x_continuous(
      breaks = axis$breaks,
      # The spaces keep apart the labels ggplot2 finds do not overlap.
      labels = paste0(" ", .reg_plot_axis_labels(shown, decimal_mark), " "),
      limits = axis$limits,
      expand = ggplot2::expansion(if (panels) 0.12 else 0.05),
      guide = ggplot2::guide_axis(check.overlap = TRUE)
    )
  })
  y_scales <- lapply(rep(foot, each = length(ids)), function(h) {
    ggplot2::scale_y_continuous(
      breaks = NULL,
      limits = c(-h, -top),
      expand = ggplot2::expansion(0)
    )
  })
  # Names set over panels stand side by side.
  names_width <- function(measure) {
    if (panels) length(plots) * (measure(names_text, TRUE) + 0.5 * size) else 0
  }
  facet <- .reg_plot_facet(
    ids,
    list(x = scales, y = y_scales),
    heights = foot - top,
    rules = lapply(blocks, function(b) {
      list(
        sep = 1 -
          (stats::na.omit(rows$sep[rows$block == b]) - top) / (foot[[b]] - top),
        head = 1 + top / (foot[[b]] - top),
        span = 1 + (top + 1.08) / (foot[[b]] - top)
      )
    }),
    widths = function(measure) .reg_plot_widths(cols, heads, size, measure),
    names_width = names_width,
    # The rule under the name of a model starts at its first column.
    spans = lapply(spans, function(s) {
      list(cols = s, from = gap[[s[[1L]]]] * size)
    }),
    plot_width = o$plot_width,
    size = size
  )

  .data <- rlang::.data
  p <- ggplot2::ggplot(est, ggplot2::aes(colour = .data$model)) +
    facet +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$x, xend = .data$x, y = .data$y, yend = .data$yend),
      data = null,
      inherit.aes = FALSE,
      colour = "grey55",
      linewidth = 0.4 * k
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = .data$low,
        xend = .data$high,
        y = .data$y,
        yend = .data$y
      ),
      data = est[drawn, , drop = FALSE],
      linewidth = 0.6 * k,
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    # `after_scale()`: the points are filled with the color of their model,
    # whatever scale the user adds. A shape without a fill keeps its color.
    ggplot2::geom_point(
      ggplot2::aes(
        x = .data$x,
        y = .data$y,
        shape = .data$model,
        fill = ggplot2::after_scale(.data$colour),
        colour = ggplot2::stage(
          .data$model,
          after_scale = ifelse(.data$shape %in% 21:25, "white", .data$colour)
        )
      ),
      data = est[drawn, , drop = FALSE],
      size = (if (one_look && !any(beside)) 2.2 else 1.7) * k,
      stroke = 0.25 * k,
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$x, y = .data$y),
      data = refs,
      inherit.aes = FALSE,
      shape = 21,
      colour = .REG_PLOT_SOFT,
      fill = "white",
      size = 1.6 * k,
      stroke = 0.5 * k
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = .data$x,
        y = .data$y,
        label = .data$label,
        hjust = .data$hjust,
        fontface = .data$face,
        colour = I(.data$colour)
      ),
      data = text,
      inherit.aes = FALSE,
      size = size / ggplot2::.pt,
      show.legend = FALSE
    ) +
    key +
    (if (nrow(arrows) > 0L) {
      ggplot2::geom_segment(
        ggplot2::aes(
          x = .data$xstart,
          xend = .data$xend,
          y = .data$y,
          yend = .data$y
        ),
        data = arrows,
        linewidth = 0.6 * k,
        arrow = grid::arrow(
          angle = 25,
          length = grid::unit(0.5 * size, "pt")
        ),
        na.rm = TRUE,
        show.legend = FALSE
      )
    }) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(colors, series),
      guide = "none"
    ) +
    ggplot2::scale_shape_manual(
      values = stats::setNames(shapes, series),
      guide = "none"
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = title, y = NULL) +
    ggplot2::theme_void(base_size = size) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        size = ggplot2::rel(0.9),
        colour = .REG_PLOT_SOFT,
        margin = ggplot2::margin(t = 0.25 * size)
      ),
      axis.ticks.x = ggplot2::element_line(
        colour = .REG_PLOT_SOFT,
        linewidth = 0.3 * k
      ),
      axis.ticks.length.x = grid::unit(0.3 * size, "pt"),
      axis.title.x = ggplot2::element_text(
        colour = .REG_PLOT_INK,
        margin = ggplot2::margin(t = 0.4 * size)
      ),
      plot.title = ggplot2::element_text(
        face = "bold",
        margin = ggplot2::margin(b = 0.6 * size)
      ),
      plot.subtitle = ggplot2::element_text(
        margin = ggplot2::margin(b = 0.6 * size)
      ),
      plot.caption = ggplot2::element_text(
        hjust = 0,
        margin = ggplot2::margin(t = 0.6 * size)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
  # The average width of a character, no device being open.
  about <- function(text, bold) {
    longest <- max(nchar(unlist(strsplit(text, "\n", fixed = TRUE))), 0L)
    0.52 * size * longest
  }
  attr(p, "spicy_size") <- .reg_plot_size(
    .reg_plot_widths(cols, heads, size, about),
    names_width(about),
    rows = sum(foot - top),
    blocks = length(blocks),
    plots = length(plots),
    title = !is.null(title),
    o
  )
  p
}

# The name of a panel: a column of the figure in a block of rows.
.reg_plot_panel <- function(block, col) paste(block, col, recycle0 = TRUE)

# The line of each of some labels set side by side, on lines of `width`
# characters.
.reg_plot_fill_lines <- function(n_char, width) {
  out <- integer(length(n_char))
  line <- 1L
  used <- 0L
  for (i in seq_along(n_char)) {
    if (used > 0L && used + n_char[[i]] > width) {
      line <- line + 1L
      used <- 0L
    }
    used <- used + n_char[[i]]
    out[[i]] <- line
  }
  out
}

# The columns of text take their width first: say it when the figure is too
# narrow for them (`text`), the names of the panels (`names`) and `need`
# points of plot, or for the share `plot_width` leaves them. `values`: numbers
# are printed.
.reg_plot_check_room <- function(text, names, need, plot_width, values) {
  figure <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  wanted <- if (is.null(plot_width)) {
    text + max(names, need)
  } else {
    max(text / (1 - plot_width), names / plot_width)
  }
  if (figure < wanted) {
    remedies <- c(
      "a smaller `font_size`",
      if (values) "fewer `values`",
      if (!is.null(plot_width) && text > figure * (1 - plot_width)) {
        "a smaller `plot_width`"
      },
      if (names > need) "shorter names for the models"
    )
    spicy_warn(
      c(
        sprintf(
          "The figure is %.1f inches wide: its text does not fit beside the plot.",
          figure / 72.27
        ),
        "i" = sprintf(
          "Make it at least %.1f inches wide (the attribute \"spicy_size\" of the plot suggests a size), or choose %s.",
          ceiling(10 * wanted / 72.27) / 10,
          paste(remedies, collapse = " or ")
        )
      ),
      class = "spicy_caveat"
    )
  }
}

# The size a figure needs for its rows to stand as those of a table and its
# text beside the plot, in inches.
.reg_plot_size <- function(text, names, rows, blocks, plots, title, o) {
  size <- o$font_size
  text <- sum(text)
  width <- if (is.null(o$plot_width)) {
    text + max(names, size * (if (plots == 1L) 20 else 12 * plots))
  } else {
    max(text / (1 - o$plot_width), names / o$plot_width)
  }
  height <- size * (.REG_PLOT_LINE * rows + 1.8 * blocks + 1.7 * title)
  # The margins, 4 points on each side.
  round(c(width = width + 8, height = height + 8) / 72 + 0.05, 1)
}

# The panels as the columns of a table: each with its scales, the columns of
# text as wide as their text, the plots taking the rest, and the rules of the
# table drawn across them. `rules` are heights in a block, from 0 to 1.
.reg_plot_facet <- function(
  ids,
  scales,
  heights,
  rules,
  widths,
  names_width,
  spans,
  plot_width,
  size
) {
  .data <- rlang::.data
  base <- ggplot2::facet_wrap(
    ggplot2::vars(.data$panel),
    ncol = length(ids),
    scales = "free",
    drop = FALSE
  )
  k <- size / 9
  plots <- grepl("^plot", ids)
  panel_cells <- function(table) {
    table$layout[grepl("^panel", table$layout$name), , drop = FALSE]
  }
  # A grob over the columns `l` to `r` of a gtable, under a name of its own.
  add <- function(table, grob, t, l, r, z) {
    table$grobs[[length(table$grobs) + 1L]] <- grob
    at <- table$layout[1L, , drop = FALSE]
    at[c("t", "b", "l", "r", "z", "clip", "name")] <-
      list(t, t, l, r, z, "off", paste0("rule-", length(table$grobs)))
    table$layout <- rbind(table$layout, at)
    table
  }
  rule <- function(y, colour, lwd, from = 0) {
    grid::segmentsGrob(
      x0 = grid::unit(from, "pt"),
      y0 = y,
      y1 = y,
      gp = grid::gpar(col = colour, lwd = lwd * k, lineend = "butt")
    )
  }
  ggplot2::ggproto(
    NULL,
    base,
    init_scales = function(layout, x_scale = NULL, y_scale = NULL, params) {
      # A copy each: a plot can be built more than once.
      out <- list()
      if (!is.null(x_scale)) {
        out$x <- lapply(scales$x, function(s) s$clone())
      }
      if (!is.null(y_scale)) {
        out$y <- lapply(scales$y, function(s) s$clone())
      }
      out
    },
    # The header is part of the panels.
    attach_strips = function(table, layout, params, theme) table,
    draw_panels = function(
      self,
      panels,
      layout,
      x_scales = NULL,
      y_scales = NULL,
      ranges = NULL,
      coord,
      data = NULL,
      theme,
      params
    ) {
      theme <- theme +
        ggplot2::theme(
          panel.spacing.x = grid::unit(0, "pt"),
          panel.spacing.y = grid::unit(1.2 * size, "pt")
        )
      table <- ggplot2::ggproto_parent(base, self)$draw_panels(
        panels = panels,
        layout = layout,
        x_scales = x_scales,
        y_scales = y_scales,
        ranges = ranges,
        coord = coord,
        data = data,
        theme = theme,
        params = params
      )
      cells <- panel_cells(table)
      left <- sort(unique(cells$l))
      top <- max(table$layout$z) + 1
      for (b in seq_along(rules)) {
        r <- rules[[b]]
        t <- sort(unique(cells$t))[[b]]
        if (length(r$sep) > 0L) {
          sep <- rule(r$sep, .REG_PLOT_RULE, 0.7)
          table <- add(table, sep, t, min(left), max(left), 0)
        }
        ends <- rule(c(0, r$head, 1), .REG_PLOT_INK, c(1.2, 0.8, 1.2))
        table <- add(table, ends, t, min(left), max(left), top)
        for (s in spans) {
          under <- rule(r$span, .REG_PLOT_INK, 0.6, s$from)
          l <- left[s$cols]
          table <- add(table, under, t, l[[1L]], l[[2L]], top)
        }
      }
      table
    },
    set_panel_size = function(table, theme) {
      cells <- panel_cells(table)
      family <- ggplot2::calc_element("geom", theme)$family
      measure <- .reg_plot_measure(size, family)
      text <- widths(measure)
      .reg_plot_check_room(
        sum(text[!plots]),
        names_width(measure),
        6 * size * sum(plots),
        plot_width,
        values = any(grepl("^value", ids))
      )
      w <- grid::unit(text, "pt")
      if (is.null(plot_width)) {
        w[plots] <- grid::unit(1, "null")
      } else {
        # The labels take what the plot leaves.
        w[plots] <- grid::unit(plot_width / sum(plots), "npc")
        w[[1L]] <- grid::unit(1, "null")
      }
      table$widths[sort(unique(cells$l))] <- w
      table$heights[sort(unique(cells$t))] <- grid::unit(heights, "null")
      table
    },
    # The title of the axis is under the plots, not under the whole table.
    draw_labels = function(self, panels, ...) {
      left <- sort(unique(panel_cells(panels)$l))
      table <- ggplot2::ggproto_parent(base, self)$draw_labels(panels, ...)
      moved <- min(panel_cells(table)$l) - min(left)
      under <- grepl("^xlab", table$layout$name)
      table$layout$l[under] <- min(left[plots]) + moved
      table$layout$r[under] <- max(left[plots]) + moved
      table
    }
  )
}

# The ticks of the horizontal axis: each number as short as it can be, with
# the decimal mark of the table.
.reg_plot_axis_labels <- function(b, decimal_mark) {
  out <- rep(NA_character_, length(b))
  ok <- is.finite(b)
  out[ok] <- vapply(
    signif(b[ok], 6),
    function(v) format(v, scientific = abs(v) >= 1e6, digits = 6),
    character(1)
  )
  sub(".", decimal_mark, out, fixed = TRUE)
}
