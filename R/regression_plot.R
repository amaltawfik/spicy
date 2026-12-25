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

# Okabe-Ito without its yellow, which has no contrast on white. Seven
# colors and five filled shapes, both in turn: 35 series stay apart.
.REG_PLOT_COLORS <- c(
  "#0072B2",
  "#D55E00",
  "#009E73",
  "#CC79A7",
  "#E69F00",
  "#56B4E9",
  "#000000"
)
.REG_PLOT_SHAPES <- 21:25

# What the plot of a table draws. `rows`: every row of the coefficients,
# headers included, with the term of the display alignment it prints (NA
# for a header). `estimates`: one row per term and estimate column. The
# rows of a subordinate block (thresholds, random effects, smooth terms,
# the zero part of a two-part model) are no coefficients of the mean model
# and stay out. NULL without an estimate column.
.reg_plot_data <- function(coefs, col_spec, label_map, rows, ci_label) {
  specs <- Filter(function(cs) cs$token %in% .REG_PLOT_TOKENS, col_spec)
  if (length(specs) == 0L || is.null(coefs)) {
    return(NULL)
  }
  coefs <- coefs[!.reg_is_block(coefs$factor_term), , drop = FALSE]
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
      measure = rep(
        if (is.na(level)) cs$display_label else spicy_str("header_ame"),
        n
      ),
      outcome = as.character(d$outcome),
      estimate = d$estimate,
      conf.low = d$ci_low,
      conf.high = d$ci_high,
      reference = d$is_reference %in% TRUE,
      intercept = d$is_intercept %in% TRUE,
      ratio = .reg_long_exponentiated(d),
      stringsAsFactors = FALSE
    )
  })
  est <- do.call(rbind, est)
  est <- est[!is.na(est$row), , drop = FALSE]
  if (nrow(est) == 0L) {
    return(NULL)
  }
  .reg_plot_texts(
    list(rows = rows, estimates = est, stacked = FALSE),
    ci_label
  )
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

# A table of outcomes on different scales heads its one column "Estimate";
# the measure is then the outcome's own.
.reg_plot_outcome_measures <- function(x, frames) {
  ob <- do.call(
    rbind,
    lapply(frames, function(f) {
      f$info$extras$outcome_blocks[c("outcome", "measure", "mixed_scale")]
    })
  )
  if (is.null(x) || !any(ob$mixed_scale)) {
    return(x)
  }
  own <- ob$measure[match(x$estimates$outcome, ob$outcome)]
  is_b <- x$estimates$token == "b"
  x$estimates$measure[is_b] <- own[is_b]
  x$stacked <- TRUE
  .reg_plot_texts(x, x$ci_label)
}

#' Plot the coefficients of a regression table
#'
#' `autoplot()` turns the table returned by [table_regression()],
#' [table_regression_uv()] or [table_regression_outcomes()] into a
#' coefficient plot: a point and its confidence interval per coefficient, in
#' the order and with the labels of the table. It returns a ggplot and draws
#' nothing. `plot()` draws it.
#'
#' The plot is read from the table, not from the models. The arguments of
#' the table (`keep`, `order`, `labels`, `vcov`, `ci_level`, `exponentiate`)
#' therefore hold for the plot, and the numbers are those of
#' `output = "long"`. The interval is drawn even when the table does not
#' print it.
#'
#' Exponentiated coefficients (odds, rate, risk or hazard ratios) are on a
#' logarithmic axis with a line at 1; every other estimate is on a linear
#' axis with a line at 0. The axis is titled with the measure as the table
#' heads it, and the level of the interval.
#'
#' Models with the same measure are drawn side by side on each row, told
#' apart by color and shape. Models with different measures (the
#' coefficients of a linear model beside odds ratios) have one panel each,
#' with their own axis. So do the outcomes of [table_regression_outcomes()],
#' one panel per measure.
#'
#' Only the coefficients of the mean model are drawn. The thresholds of an
#' ordinal model, the random effects, the smooth terms, the zero or
#' dispersion part of a model with several parts and the fit statistics stay
#' in the table.
#'
#' The colors are those of Okabe and Ito, which color-blind readers can tell
#' apart. Nothing about the look is an argument: add ggplot2 layers, scales
#' and themes to the result.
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
#' @param intercept Draw the intercept? `FALSE` by default: its scale is
#'   rarely that of the other coefficients.
#' @param reference Draw the reference level of each factor, as a hollow
#'   point at the null value? `TRUE` by default. A table without rows for
#'   the reference levels (`reference_style`) has none to draw.
#'
#' @return `autoplot()` returns a ggplot object. `plot()` returns it
#'   invisibly, after drawing it.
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
#' plot(table_regression(logit, exponentiate = TRUE), reference = FALSE)
#'
#' # Two models, and a ggplot2 layer on top
#' library(ggplot2)
#' small <- lm(wellbeing_score ~ age + sex, data = sochealth)
#' autoplot(table_regression(list(Crude = small, Adjusted = fit))) +
#'   labs(title = "Well-being score")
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
  reference = TRUE
) {
  .spicy_require("ggplot2", "The plot of a regression table")
  .reg_refuse_cut(object, "autoplot")
  if (...length() > 0L) {
    spicy_abort(
      c(
        "`autoplot()` of a regression table only takes `estimate`, `intercept` and `reference`.",
        "i" = "Add ggplot2 layers, scales and themes to its result to change its look."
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
  x <- attr(object, "spicy_plot", exact = TRUE)
  if (is.null(x)) {
    spicy_abort(
      c(
        "The table has no estimate to plot.",
        "i" = "Build it with an estimate in `show_columns`: \"b\", \"beta\" or \"ame\"."
      ),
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

# The ggplot of the rows and estimates `.reg_plot_rows()` keeps. The rows
# are laid out as those of the table: a line for the header of a factor,
# its levels indented under it.
.reg_plot_build <- function(d, x, decimal_mark) {
  est <- d$estimates
  labels <- paste0(
    strrep(" ", 4L * d$rows$indent[d$keep]),
    trimws(d$rows$label[d$keep])
  )
  names(labels) <- d$keep
  # The first row of the table at the top of the axis.
  row_factor <- function(i) factor(i, levels = rev(names(labels)))

  series <- unique(est$series)
  panels <- unique(est$panel)
  split <- length(unique(est$measure)) > 1L
  # In one panel per model, the strip names the model.
  one_color <- length(series) == 1L || (split && !x$stacked)

  est$model <- factor(est$series, levels = series)
  est$panel <- factor(est$panel, levels = panels)
  est$term <- row_factor(est$row)
  null <- ifelse(est$ratio, 1, 0)
  est$estimate[est$reference] <- null[est$reference]
  rows <- data.frame(term = row_factor(d$keep))
  lines <- unique(data.frame(panel = est$panel, null = null))

  ratio <- est$ratio[match(panels, est$panel)]
  if (split) {
    # The scale of a panel is its own (`.reg_plot_facet()`), and ggplot2
    # transforms the data by the scale of the plot: the values of a ratio
    # are put on the logarithmic scale here.
    to_log <- function(v, r) ifelse(r, log10(ifelse(r, v, 1)), v)
    est$estimate <- to_log(est$estimate, est$ratio)
    est$conf.low <- to_log(est$conf.low, est$ratio)
    est$conf.high <- to_log(est$conf.high, est$ratio)
    lines$null <- 0
  }
  if (split && x$stacked) {
    # Each outcome has its rows in the panel of its measure, its header in
    # that of its levels.
    at <- match(d$keep, est$row)
    for (i in rev(which(is.na(at)))) {
      at[[i]] <- at[[i + 1L]]
    }
    rows$panel <- est$panel[at]
  }

  axis_labels <- function(b) .reg_plot_axis_labels(b, decimal_mark)
  scale_ratio <- ggplot2::scale_x_log10(labels = axis_labels)
  scale_linear <- ggplot2::scale_x_continuous(labels = axis_labels)
  # Every series keeps its place in a row, whether or not the others have an
  # estimate there: the first one on top.
  n <- if (one_color) 1L else length(series)
  step <- min(0.28, 0.7 / n)
  est$offset <- if (n == 1L) 0 else step * ((n + 1) / 2 - as.integer(est$model))
  dodge <- ggplot2::position_nudge()
  colors <- if (one_color) {
    rep("grey20", length(series))
  } else {
    rep_len(.REG_PLOT_COLORS, length(series))
  }
  shapes <- if (one_color) {
    rep(21L, length(series))
  } else {
    rep_len(.REG_PLOT_SHAPES, length(series))
  }
  guide <- if (one_color) "none" else "legend"

  .data <- rlang::.data
  p <- ggplot2::ggplot(
    est,
    ggplot2::aes(
      x = .data$estimate,
      y = .data$term,
      colour = .data$model,
      shape = .data$model
    )
  ) +
    ggplot2::geom_blank(
      ggplot2::aes(y = .data$term),
      data = rows,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_vline(
      ggplot2::aes(xintercept = .data$null),
      data = lines,
      colour = "grey60",
      linewidth = 0.4
    ) +
    ggplot2::geom_linerange(
      ggplot2::aes(
        xmin = .data$conf.low,
        xmax = .data$conf.high,
        nudge_y = .data$offset
      ),
      position = dodge,
      orientation = "y",
      linewidth = 0.6,
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    # `after_scale()`: the points are filled with the color of their model,
    # whatever scale the user adds.
    ggplot2::geom_point(
      ggplot2::aes(
        nudge_y = .data$offset,
        fill = ggplot2::after_scale(.data$colour)
      ),
      data = est[!est$reference, , drop = FALSE],
      position = dodge,
      size = 2.2,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(nudge_y = .data$offset),
      data = est[est$reference, , drop = FALSE],
      position = dodge,
      size = 2.2,
      fill = "white",
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(name = NULL, values = colors, guide = guide) +
    ggplot2::scale_shape_manual(name = NULL, values = shapes, guide = guide) +
    ggplot2::scale_y_discrete(labels = labels) +
    (if (!split && all(ratio)) scale_ratio else scale_linear) +
    ggplot2::labs(x = if (split) x$axis_mixed else est$axis[[1L]], y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(hjust = 0, colour = "grey20"),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.spacing = ggplot2::unit(1.2, "lines"),
      strip.text = ggplot2::element_text(hjust = 0, colour = "grey20"),
      legend.position = "bottom"
    )
  if (split) {
    p <- p +
      .reg_plot_facet(
        x$stacked,
        lapply(ratio, function(r) if (r) scale_ratio else scale_linear)
      )
  }
  p
}

# One panel per scale, each with its own horizontal axis (`scales`, one per
# panel): side by side for models, which share their rows, one under the
# other for outcomes, which do not.
.reg_plot_facet <- function(stacked, scales) {
  .data <- rlang::.data
  base <- if (stacked) {
    ggplot2::facet_wrap(
      ggplot2::vars(.data$panel),
      ncol = 1L,
      scales = "free",
      space = "free_y"
    )
  } else {
    ggplot2::facet_wrap(
      ggplot2::vars(.data$panel),
      nrow = 1L,
      scales = "free_x"
    )
  }
  ggplot2::ggproto(
    NULL,
    base,
    init_scales = function(layout, x_scale = NULL, y_scale = NULL, params) {
      out <- base$init_scales(layout, x_scale, y_scale, params)
      if (!is.null(x_scale)) {
        out$x <- lapply(scales, function(s) s$clone())
      }
      out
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
