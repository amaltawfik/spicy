# The coefficient plot of a regression table: autoplot() and plot().

plot_data <- function() {
  d <- sochealth
  d$education <- factor(d$education, ordered = FALSE)
  d
}

plot_logit <- function(d = plot_data()) {
  glm(smoking ~ sex + age + education, data = d, family = binomial)
}

# The layers of a plot by what they draw: their order is the code's.
LINE <- 1L
BARS <- 2L
POINTS <- 3L
REFS <- 4L
TEXT <- 5L

# The columns of the figure, by the panel each is.
plot_columns <- function(p) {
  sub("^[0-9]+ ", "", levels(p$data$panel))
}

plot_text <- function(p, column = NULL, block = 1L) {
  d <- p$layers[[TEXT]]$data
  if (!is.null(column)) {
    d <- d[as.character(d$panel) == paste(block, column), ]
  }
  d[order(-d$y), ]
}

# The labels of the rows from top to bottom, without the header.
plot_rows <- function(p, block = 1L) {
  out <- plot_text(p, "name", block)
  out$label[out$y < 0]
}

# The numbers drawn, in the order of the table and then of the models.
drawn <- function(p) {
  bars <- ggplot2::layer_data(p, BARS)
  out <- data.frame(
    panel = as.integer(bars$PANEL),
    y = as.numeric(bars$y),
    low = bars$x,
    high = bars$xend
  )
  out <- out[!is.na(out$low), ]
  out[order(out$panel, -out$y), ]
}

# The horizontal scale of a column of the figure, and its ticks as read.
plot_axis <- function(p, column = "plot1", block = 1L) {
  i <- match(paste(block, column), levels(p$data$panel))
  ggplot2::ggplot_build(p)$layout$panel_params[[i]]$x
}

plot_ticks <- function(p, column = "plot1", block = 1L) {
  x <- plot_axis(p, column, block)
  trimws(x$get_labels())[order(x$get_breaks())]
}

test_that("the plot draws the numbers of the table, in its order", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- lm(wellbeing_score ~ age * sex + education, data = plot_data())
  tab <- table_regression(fit, vcov = "HC3", ci_level = 0.9)
  long <- table_regression(
    fit,
    vcov = "HC3",
    ci_level = 0.9,
    output = "long"
  )
  long <- long[!long$is_intercept & !long$is_reference, ]
  expect_gt(nrow(long), 0L)

  p <- ggplot2::autoplot(tab)
  expect_true(ggplot2::is_ggplot(p))
  d <- drawn(p)
  expect_equal(d$low, long$conf.low, tolerance = 1e-10)
  expect_equal(d$high, long$conf.high, tolerance = 1e-10)
  pts <- ggplot2::layer_data(p, POINTS)
  expect_equal(
    pts$x[order(-pts$y)],
    long$estimate,
    tolerance = 1e-10,
    ignore_attr = TRUE
  )

  # Every row of the table, header and levels, without the intercept: no
  # colon after a variable, its levels indented.
  expect_identical(
    plot_rows(p),
    c(
      "age",
      "sex",
      "   Female (ref.)",
      "   Male",
      "education",
      "   Lower secondary (ref.)",
      "   Upper secondary",
      "   Tertiary",
      "age \u00D7 sex",
      "   age \u00D7 Male"
    )
  )
  names <- plot_text(p, "name")
  expect_identical(names$label[[1L]], "Variable")
  expect_identical(
    names$face == "bold",
    !startsWith(names$label, "   ")
  )
  soft <- names$colour == .REG_PLOT_SOFT
  expect_identical(soft, grepl("(ref.)", names$label, fixed = TRUE))
  # An estimate is at the height of its label.
  expect_equal(d$y[[2L]], names$y[names$label == "   Male"])
  # One model: the header names the measure, the axis has no title.
  expect_identical(plot_text(p, "plot1")$label, "B [90% CI]")
  expect_null(p$labels$x)
  # Linear axis, line at 0, no legend.
  line <- ggplot2::layer_data(p, LINE)
  expect_equal(c(line$x, line$xend), c(0, 0))
  expect_identical(plot_ticks(p)[[1L]], "0")
  expect_identical(p$scales$get_scales("colour")$guide, "none")
})

test_that("ratios are on a logarithmic axis with a line at 1", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  p <- ggplot2::autoplot(table_regression(fit, exponentiate = TRUE))
  long <- table_regression(fit, exponentiate = TRUE, output = "long")
  long <- long[!long$is_intercept & !long$is_reference, ]
  expect_gt(nrow(long), 0L)
  expect_equal(10^drawn(p)$low, long$conf.low, tolerance = 1e-10)
  expect_equal(10^drawn(p)$high, long$conf.high, tolerance = 1e-10)
  expect_equal(ggplot2::layer_data(p, LINE)$x, 0)
  # 0.5 and 2 are at the same distance of 1, the first of the ticks: it is
  # the last label ggplot2 leaves out.
  expect_equal(plot_axis(p)$get_breaks()[[1L]], 0)
  expect_identical(plot_ticks(p), c("0.25", "0.5", "1"))
  expect_identical(plot_text(p, "plot1")$label, "OR [95% CI]")
  # A reference level is a hollow point at the null, without interval.
  ref <- ggplot2::layer_data(p, REFS)
  expect_identical(nrow(ref), 2L)
  expect_equal(ref$x, c(0, 0))
  expect_true(all(ref$fill == "white"))
  expect_false(any(ggplot2::layer_data(p, POINTS)$fill == "white"))
})

test_that("the ticks of ratios follow the length of the axis", {
  skip_on_cran()
  expect_equal(.reg_plot_ratio_breaks(0.35, 2.5), c(0.25, 0.5, 1, 2))
  close <- .reg_plot_ratio_breaks(0.88, 1.12)
  expect_gte(length(close), 3L)
  expect_true(any(abs(close - 1) < 1e-8))
  expect_equal(
    .reg_plot_ratio_breaks(0.2, 40),
    c(0.1, 0.3, 1, 3, 10, 30, 100, 300)
  )
  long <- log10(.reg_plot_ratio_breaks(1e-9, 1e9))
  expect_true(0 %in% long)
  expect_lte(length(long), 8L)
  # An axis is no longer than it needs, and one estimate at the null has
  # one.
  expect_equal(
    range(10^.reg_plot_axis(log10(c(0.25, 40)), TRUE)$breaks),
    c(0.3, 30)
  )
  expect_equal(.reg_plot_axis(0, FALSE)$limits, c(-1, 1))
  expect_equal(10^.reg_plot_axis(0, TRUE)$limits, c(0.5, 2))
})

test_that("`reference` and `intercept` choose the rows", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("marginaleffects")
  tab <- table_regression(plot_logit())
  p <- ggplot2::autoplot(tab, reference = FALSE)
  expect_identical(
    trimws(plot_rows(p)),
    c("sex", "Male", "age", "education", "Upper secondary", "Tertiary")
  )
  expect_identical(nrow(p$layers[[REFS]]$data), 0L)
  p <- ggplot2::autoplot(tab, intercept = TRUE)
  expect_identical(plot_rows(p)[[1L]], "(Intercept)")
  # An intercept the table does not show is refused, not left out.
  expect_error(
    ggplot2::autoplot(
      table_regression(plot_logit(), show_intercept = FALSE),
      intercept = TRUE
    ),
    "show_intercept = TRUE",
    class = "spicy_invalid_input"
  )
  expect_error(
    ggplot2::autoplot(
      table_regression(plot_logit(), show_columns = c("b", "ame")),
      estimate = "ame",
      intercept = TRUE
    ),
    "\"ame\" has none",
    class = "spicy_invalid_input"
  )

  # A table without reference rows has none to draw.
  p <- ggplot2::autoplot(
    table_regression(plot_logit(), reference_style = "annotation")
  )
  expect_identical(plot_rows(p)[[1L]], "sex [ref: Female]")
  expect_identical(nrow(p$layers[[REFS]]$data), 0L)
})

test_that("the rows follow keep, order, labels and the layout of the table", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  p <- ggplot2::autoplot(table_regression(
    fit,
    keep = c("sex", "age"),
    order = c("age", "sex"),
    labels = c(age = "Age (years)", sex = "Sex")
  ))
  expect_identical(
    trimws(plot_rows(p)),
    c("Age (years)", "Sex", "Female (ref.)", "Male")
  )
  # The rows of a factor without a header: its levels are no variables.
  flat <- table_regression(fit, keep = "sex", factor_layout = "flat")
  for (l in c("stacked", "columns")) {
    p <- ggplot2::autoplot(flat, layout = l)
    expect_identical(plot_rows(p), c("sexFemale (ref.)", "sexMale"))
    expect_identical(plot_text(p, "name")$face, c("bold", "plain", "plain"))
  }
  # The rows of an interval set below its estimate add none to the plot, and
  # shift none of its values.
  tab <- table_regression(
    fit,
    keep = "sex",
    show_columns = c("b", "ci"),
    ci_layout = "below"
  )
  p <- ggplot2::autoplot(tab, values = TRUE)
  expect_identical(trimws(plot_rows(p)), c("sex", "Female (ref.)", "Male"))
  own <- broom::tidy(tab, conf.int = TRUE)
  own <- own[own$term == "sexMale", ]
  expect_identical(nrow(own), 1L)
  expect_identical(
    plot_text(p, "value1_1")$label,
    formatC(own$estimate, format = "f", digits = 2)
  )
  # Nor does the Outcome row, given at the build or added to the table.
  bare <- table_regression(fit, keep = "sex")
  values <- function(tab) {
    plot_text(ggplot2::autoplot(tab, values = TRUE), "value1_1")$label
  }
  expect_identical(values(bare), values(tab))
  for (tab in list(
    table_regression(fit, keep = "sex", outcome_labels = "Score"),
    .reg_add_outcome_row(bare, "Score")
  )) {
    expect_identical(tab$Variable[[1L]], "Outcome")
    expect_identical(values(tab), values(bare))
  }
})

test_that("`estimate` draws another estimate the table shows", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("marginaleffects")
  fit <- lm(wellbeing_score ~ age + sex, data = plot_data())
  args <- list(
    fit,
    standardized = "refit",
    show_columns = c("beta", "ame", "b")
  )
  tab <- do.call(table_regression, args)
  long <- do.call(table_regression, c(args, output = "long"))
  long <- long[!long$is_intercept & !long$is_reference, ]
  for (e in c("beta", "ame", "b")) {
    # The interval is drawn though the table does not print it.
    own <- long[long$estimate_type == if (e == "b") "B" else e, ]
    expect_identical(nrow(own), 2L)
    p <- ggplot2::autoplot(tab, estimate = e)
    expect_equal(drawn(p)$low, own$conf.low, tolerance = 1e-10)
    expect_equal(drawn(p)$high, own$conf.high, tolerance = 1e-10)
  }
  # By default, the first column of the table.
  expect_identical(
    plot_text(ggplot2::autoplot(tab), "plot1")$label,
    "\u03B2 [95% CI]"
  )
  expect_identical(
    plot_text(ggplot2::autoplot(tab, estimate = "ame"), "plot1")$label,
    "AME [95% CI]"
  )
})

test_that("models with one measure share the rows and head the plot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  m1 <- lm(wellbeing_score ~ sex, data = d)
  m2 <- lm(wellbeing_score ~ sex + age, data = d)
  tab <- table_regression(list(Crude = m1, Adjusted = m2))
  p <- ggplot2::autoplot(tab)
  expect_identical(levels(p$data$model), c("Crude", "Adjusted"))
  expect_identical(p$labels$x, "B [95% CI]")
  pts <- ggplot2::layer_data(p, POINTS)
  expect_identical(nrow(pts), 3L)
  male <- pts[order(-pts$y), ][1:2, ]
  # The first model on top, its own color and shape, filled with its color
  # and parted from its interval by a white edge.
  expect_identical(male$fill, .REG_PLOT_COLORS[1:2])
  expect_identical(male$colour, c("white", "white"))
  expect_equal(male$x[[1L]], coef(m1)[["sexMale"]], tolerance = 1e-10)
  expect_false(male$shape[[1L]] == male$shape[[2L]])
  # On both sides of the label of the row.
  label <- plot_text(p, "name")
  expect_equal(mean(male$y), label$y[label$label == "   Male"])
  # The interval is at the height of its point.
  expect_equal(sort(drawn(p)$y), sort(as.numeric(pts$y)), tolerance = 1e-10)
  # One hollow point for the reference level, not one per model.
  expect_identical(nrow(ggplot2::layer_data(p, REFS)), 1L)

  # The header names the models after their symbols, on which the scales of
  # the user act as on the points. A shape without a fill keeps its color.
  key <- ggplot2::layer_data(p, 6L)
  expect_identical(key$label, c("Crude", "Adjusted"))
  expect_identical(key$colour, .REG_PLOT_COLORS[1:2])
  p2 <- suppressMessages(
    p +
      ggplot2::scale_colour_manual(
        values = c(Crude = "red", Adjusted = "blue")
      ) +
      ggplot2::scale_shape_manual(values = c(16, 17))
  )
  expect_setequal(ggplot2::layer_data(p2, POINTS)$fill, c("red", "blue"))
  expect_setequal(ggplot2::layer_data(p2, POINTS)$colour, c("red", "blue"))
  expect_identical(ggplot2::layer_data(p2, 6L)$colour, c("red", "blue"))
  expect_equal(ggplot2::layer_data(p2, 6L)$shape, c(16, 17))

  # Long names go to the next line.
  p <- ggplot2::autoplot(table_regression(
    list(m1, m2),
    model_labels = c("Sex alone, no adjustment", "Sex, adjusted for age")
  ))
  expect_equal(diff(ggplot2::layer_data(p, 6L)$y), -1)
})

test_that("`colors` paints the models", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  tab <- table_regression(list(
    A = lm(wellbeing_score ~ sex, data = d),
    B = lm(wellbeing_score ~ sex + age, data = d)
  ))
  fills <- function(...) {
    p <- ggplot2::autoplot(tab, ...)
    pts <- ggplot2::layer_data(p, POINTS)
    pts$fill[order(-pts$y)][1:2]
  }
  expect_identical(fills(colors = "black"), c("black", "black"))
  expect_identical(fills(colors = c("red", "blue")), c("red", "blue"))
  expect_identical(fills(colors = c(B = "red", A = "blue")), c("blue", "red"))
  for (bad in list(
    c("red", "blue", "green"),
    "no color",
    1,
    c(A = "red", C = "blue")
  )) {
    expect_error(
      ggplot2::autoplot(tab, colors = bad),
      "one for each of the 2 models",
      class = "spicy_invalid_input"
    )
  }
})

test_that("`models = \"panels\"` gives each model its panel, on one axis", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  tab <- table_regression(list(
    Crude = lm(wellbeing_score ~ sex, data = d),
    Adjusted = lm(wellbeing_score ~ sex + age, data = d)
  ))
  p <- ggplot2::autoplot(tab, models = "panels")
  expect_identical(plot_columns(p), c("name", "plot1", "plot2"))
  expect_identical(plot_text(p, "plot1")$label, "Crude")
  expect_identical(plot_text(p, "plot2")$label, "Adjusted")
  expect_identical(p$labels$x, "B [95% CI]")
  expect_identical(plot_ticks(p, "plot1"), plot_ticks(p, "plot2"))
  # One color and one shape, and a reference in each panel.
  pts <- ggplot2::layer_data(p, POINTS)
  expect_identical(unique(pts$fill), .REG_PLOT_INK)
  expect_identical(unique(pts$shape), 21L)
  expect_identical(nrow(ggplot2::layer_data(p, REFS)), 2L)
  # The values of a model are beside its panel.
  p <- ggplot2::autoplot(tab, models = "panels", values = c("p", "b"))
  expect_identical(
    plot_columns(p),
    c("name", "plot1", "value1_1", "value1_2", "plot2", "value2_1", "value2_2")
  )
  expect_identical(plot_text(p, "value2_1")$label[[1L]], "p")
})

test_that("models with different measures have a panel and an axis each", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  models <- list(
    Score = lm(wellbeing_score ~ sex + age, data = d),
    Smoking = glm(smoking ~ sex + age, data = d, family = binomial)
  )
  p <- ggplot2::autoplot(table_regression(models, exponentiate = TRUE))
  long <- table_regression(models, exponentiate = TRUE, output = "long")
  expect_identical(plot_text(p, "plot1")$label, "Score: B")
  expect_identical(plot_text(p, "plot2")$label, "Smoking: OR")
  expect_identical(p$labels$x, "Estimate [95% CI]")
  bars <- drawn(p)
  for (m in names(models)) {
    own <- long[
      long$model_id == m & !long$is_intercept & !long$is_reference,
    ]
    expect_identical(nrow(own), 2L)
    low <- bars$low[bars$panel == match(m, names(models)) + 1L]
    expect_equal(
      if (m == "Smoking") 10^low else low,
      own$conf.low,
      tolerance = 1e-10
    )
  }
  expect_equal(ggplot2::layer_data(p, LINE)$x, c(0, 0))
  # The ticks of the ratio panel are ratios.
  expect_true("1" %in% plot_ticks(p, "plot2"))
  expect_true("0" %in% plot_ticks(p, "plot1"))
})

test_that("`values` prints the cells of the table beside the plot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  tab <- table_regression(
    fit,
    exponentiate = TRUE,
    show_columns = c("b", "ci", "p"),
    digits = 3
  )
  num <- function(v) formatC(v, format = "f", digits = 3)
  own <- broom::tidy(fit, conf.int = FALSE)
  own <- own[own$term != "(Intercept)", ]
  long <- table_regression(fit, exponentiate = TRUE, output = "long")
  long <- long[!long$is_intercept & !long$is_reference, ]
  p <- ggplot2::autoplot(tab, values = TRUE)
  expect_identical(
    plot_columns(p),
    c("name", "plot1", "value1_1", "value1_2", "value1_3")
  )
  # The estimates, then their intervals, headed together. One dash for a
  # reference level.
  expect_identical(plot_text(p, "value1_1")$label, num(exp(own$estimate)))
  ci <- plot_text(p, "value1_2")
  expect_identical(ci$label[[1L]], "OR [95% CI]")
  expect_identical(
    ci$label[-1L],
    c(
      "\u2013",
      paste0("[", num(long$conf.low[1:2]), ", ", num(long$conf.high[1:2]), "]"),
      "\u2013",
      paste0("[", num(long$conf.low[3:4]), ", ", num(long$conf.high[3:4]), "]")
    )
  )
  prob <- plot_text(p, "value1_3")
  expect_identical(prob$label[[1L]], "p")
  expect_identical(prob$face[[1L]], "bold.italic")
  expect_identical(nrow(prob), 5L)
  # The header of the values has the measure: the plot needs no title.
  expect_identical(nrow(plot_text(p, "plot1")), 0L)
  # The cells are on the rows of their labels.
  expect_true(all(ci$y %in% plot_text(p, "name")$y))

  # Some columns, in the order asked for.
  p <- ggplot2::autoplot(tab, values = c("p", "b"))
  expect_identical(plot_text(p, "value1_1")$label[[1L]], "p")
  expect_identical(plot_text(p, "value1_2")$label[[1L]], "OR")
  expect_identical(plot_text(p, "plot1")$label, "OR [95% CI]")
  expect_error(
    ggplot2::autoplot(tab, values = c("b", "se")),
    "asks for \"se\", which the table does not show",
    class = "spicy_invalid_input"
  )
  for (bad in list(NA, 1, character(0))) {
    expect_error(
      ggplot2::autoplot(tab, values = bad),
      "`values` must be",
      class = "spicy_invalid_input"
    )
  }
})

test_that("`values` heads the columns of each model with its name", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  models <- list(
    Crude = lm(wellbeing_score ~ sex, data = d),
    Adjusted = lm(wellbeing_score ~ sex + age, data = d)
  )
  # The estimate drawn alone: the axis names it, the header the models.
  p <- ggplot2::autoplot(
    table_regression(models, show_columns = c("b", "ci")),
    values = TRUE
  )
  expect_identical(
    vapply(6:7, function(i) ggplot2::layer_data(p, i)$label, ""),
    names(models)
  )
  expect_false("B [95% CI]" %in% p$layers[[TEXT]]$data$label)
  expect_identical(p$labels$x, "B [95% CI]")
  # A model without the variable has no cell, not even a dash.
  expect_identical(nrow(plot_text(p, "value1_1")), 1L)
  expect_identical(nrow(plot_text(p, "value2_1")), 2L)

  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = 9)
  withr::defer(grDevices::dev.off())
  g <- ggplot2::ggplotGrob(p)
  # The rules between the variables and around the table, none under a name.
  expect_length(grep("^rule-", g$layout$name), 2L)

  # Several columns each: their labels under the name of the model.
  p <- ggplot2::autoplot(table_regression(models), values = TRUE)
  heads <- vapply(
    1:3,
    function(j) {
      plot_text(p, paste0("value2_", j))$label[[1L]]
    },
    ""
  )
  expect_identical(heads, c("B", "SE", "p"))
  head_y <- plot_text(p, "value2_1")$y[[1L]]
  expect_gt(ggplot2::layer_data(p, 6L)$y, head_y)
  g <- ggplot2::ggplotGrob(p)
  rules <- grep("^rule-", g$layout$name)
  # Between the variables, around the table, under each model.
  expect_length(rules, 4L)
  spans <- g$layout[rules[3:4], ]
  expect_true(all(spans$l < spans$r))
  cells <- g$layout[grepl("^panel", g$layout$name), ]
  widths <- as.character(g$widths[sort(cells$l)])
  expect_identical(grepl("null", widths), plot_columns(p) == "plot1")
  # The title of the axis is under the plot alone.
  title <- g$layout[g$layout$name == "xlab-b", ]
  expect_identical(c(title$l, title$r), rep(sort(cells$l)[[2L]], 2L))
})

test_that("`layout = \"columns\"` puts the variables beside their levels", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  tab <- table_regression(fit, show_columns = c("b", "partial_chi2"))
  p <- ggplot2::autoplot(tab, layout = "columns", values = TRUE)
  expect_identical(plot_columns(p)[1:2], c("name", "level"))
  names <- plot_text(p, "name")
  levels <- plot_text(p, "level")
  expect_identical(names$label, c("Variable", "sex", "age", "education"))
  expect_identical(
    levels$label,
    c(
      "Female (ref.)",
      "Male",
      "Lower secondary (ref.)",
      "Upper secondary",
      "Tertiary"
    )
  )
  # A variable is on the line of its first level, and so is its test.
  expect_equal(names$y[c(2L, 4L)], levels$y[c(1L, 3L)])
  expect_equal(plot_text(p, "value1_2")$y[-1L], names$y[-1L])
  expect_identical(levels$colour[[1L]], .REG_PLOT_SOFT)
  expect_identical(levels$colour[[2L]], .REG_PLOT_INK)
  # The figure is shorter than with the variables above their levels.
  tall <- attr(ggplot2::autoplot(tab), "spicy_size")
  expect_lt(attr(p, "spicy_size")[["height"]], tall[["height"]])
})

test_that("a long label takes several lines", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  long <- "Highest level of education completed at the time of the survey"
  tab <- table_regression(plot_logit(), labels = c(education = long))
  lines <- function(p) {
    names <- plot_text(p, "name")
    names[grepl("^Highest", names$label), ]
  }
  p <- ggplot2::autoplot(tab)
  one <- lines(p)
  expect_identical(gsub("\n", " ", one$label), long)
  expect_lte(max(nchar(strsplit(one$label, "\n")[[1L]])), 34L)
  # The rows below make room for it.
  short <- attr(ggplot2::autoplot(table_regression(plot_logit())), "spicy_size")
  expect_gt(attr(p, "spicy_size")[["height"]], short[["height"]])
  p <- ggplot2::autoplot(tab, layout = "columns")
  first <- plot_text(p, "level")
  first <- first$y[first$label == "Lower secondary (ref.)"]
  # Its first line is that of the first level.
  expect_lt(lines(p)$y, first)
})

test_that("`xlim` and `breaks` are in the unit of the axis", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  tab <- table_regression(plot_logit(), exponentiate = TRUE)
  p <- ggplot2::autoplot(tab, xlim = c(0.5, 1.2), breaks = c(0.5, 0.8, 1, 9))
  expect_identical(plot_ticks(p), c("0.5", "0.8", "1"))
  bars <- drawn(p)
  expect_equal(10^min(bars$low), 0.5)
  expect_equal(10^max(bars$high), 1.2)
  # An arrow per end cut, at the end of the axis.
  whole <- drawn(ggplot2::autoplot(tab))
  cut <- sum(whole$low < log10(0.5)) + sum(whole$high > log10(1.2))
  expect_gt(cut, 1L)
  arrows <- ggplot2::layer_data(p, 6L)
  expect_identical(nrow(arrows), cut)
  expect_true(all(round(10^arrows$xend, 8) %in% c(0.5, 1.2)))
  # An estimate beyond the axis is not drawn.
  pts <- ggplot2::layer_data(p, POINTS)
  expect_identical(sum(is.na(pts$x)), 1L)

  # Without `xlim`, the axis goes as far as the ticks asked for.
  p <- ggplot2::autoplot(tab, breaks = c(0.1, 1, 10))
  expect_identical(plot_ticks(p), c("0.1", "1", "10"))
  expect_length(p$layers, 5L)

  bad <- list(
    list(xlim = 1, "two increasing numbers"),
    list(xlim = c(2, 1), "two increasing numbers"),
    list(xlim = c(0, 2), "must be positive"),
    list(xlim = c(2, 3), "must contain 1"),
    list(breaks = "1", "numeric vector"),
    list(breaks = c(-1, 1), "must be positive"),
    list(plot_width = 1, "between 0 and 1"),
    list(font_size = 40, "from 6 to 24")
  )
  for (b in bad) {
    expect_error(
      do.call(ggplot2::autoplot, c(list(tab), b[1L])),
      b[[2L]],
      class = "spicy_invalid_input"
    )
  }
})

test_that("an infinite bound ends with an arrow", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  tab <- table_regression(plot_logit(), exponentiate = TRUE)
  x <- attr(tab, "spicy_plot")
  i <- which(!x$estimates$reference & !x$estimates$intercept)[[1L]]
  x$estimates$conf.high[[i]] <- Inf
  x$estimates$conf.low[[i]] <- 0
  attr(tab, "spicy_plot") <- x
  p <- ggplot2::autoplot(tab)
  expect_identical(nrow(ggplot2::layer_data(p, 6L)), 2L)
  expect_true(all(is.finite(unlist(drawn(p)))))
})

test_that("the size of the text, of the plot and of the figure", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  tab <- table_regression(plot_logit(), show_columns = c("b", "ci", "p"))
  p <- ggplot2::autoplot(tab, values = TRUE)
  size <- attr(p, "spicy_size")
  expect_named(size, c("width", "height"))
  # Kept by what is added to the plot.
  expect_identical(attr(p + ggplot2::labs(title = "A"), "spicy_size"), size)
  big <- ggplot2::autoplot(tab, values = TRUE, font_size = 18)
  expect_true(all(attr(big, "spicy_size") > size))
  expect_equal(
    ggplot2::layer_data(big, TEXT)$size[[1L]] * ggplot2::.pt,
    18
  )
  expect_equal(
    ggplot2::layer_data(big, POINTS)$size,
    2 * ggplot2::layer_data(p, POINTS)$size
  )
  half <- ggplot2::autoplot(tab, values = TRUE, plot_width = 0.5)
  expect_gt(attr(half, "spicy_size")[["width"]], 0)
  # A figure too narrow for its text says so.
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = 3)
  withr::defer(grDevices::dev.off())
  expect_warning(
    ggplot2::ggplotGrob(p),
    "The figure is 3.0 inches wide: its text does not fit",
    class = "spicy_caveat"
  )
  # So does one whose plot takes a share that cuts the text.
  expect_warning(
    g <- ggplot2::ggplotGrob(half),
    "fewer `values` or a smaller `plot_width`",
    class = "spicy_caveat"
  )
  cells <- g$layout[grepl("^panel", g$layout$name), ]
  widths <- as.character(g$widths[sort(cells$l)])
  expect_identical(widths[1:2], c("1null", "0.5npc"))
})

test_that("a figure of the width the warning asks for holds the text", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  fit <- lm(wellbeing_score ~ age + sex, data = d)
  names <- c("Unadjusted for anything", "Adjusted for tobacco use", "Fully")
  short <- table_regression(list(fit, fit, fit), show_columns = c("b", "ci"))
  long <- table_regression(
    stats::setNames(list(fit, fit, fit), names),
    show_columns = c("b", "ci")
  )
  plots <- list(
    values = ggplot2::autoplot(short, values = TRUE),
    share = ggplot2::autoplot(short, values = TRUE, plot_width = 0.4),
    # The names of the models would run into one another.
    names = ggplot2::autoplot(long, models = "panels"),
    both = ggplot2::autoplot(long, models = "panels", plot_width = 0.4)
  )
  draw <- function(p, width) {
    file <- withr::local_tempfile(fileext = ".pdf")
    grDevices::pdf(file, width = width)
    withr::defer(grDevices::dev.off())
    ggplot2::ggplotGrob(p)
  }
  for (nm in names(plots)) {
    warned <- expect_warning(draw(plots[[nm]], 3), class = "spicy_caveat")
    message <- conditionMessage(warned)
    expect_match(message, "font_size", fixed = TRUE)
    expect_identical(
      c(
        values = grepl("fewer `values`", message, fixed = TRUE),
        share = grepl("a smaller `plot_width`", message, fixed = TRUE),
        names = grepl("shorter names", message, fixed = TRUE)
      ),
      c(
        values = nm %in% c("values", "share"),
        share = nm == "share",
        names = nm %in% c("names", "both")
      )
    )
    asked <- sub(".*at least ([0-9.]+) inches.*", "\\1", message)
    expect_no_warning(draw(plots[[nm]], as.numeric(asked)))
    expect_no_warning(draw(plots[[nm]], attr(plots[[nm]], "spicy_size")[[1L]]))
  }
})

test_that("a whole theme leaves the plot readable", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  p <- ggplot2::autoplot(table_regression(list(
    A = lm(wellbeing_score ~ sex, data = d),
    B = lm(wellbeing_score ~ sex + age, data = d)
  ))) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Points")
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  withr::defer(grDevices::dev.off())
  g <- ggplot2::ggplotGrob(p)
  # No strip with the names of the panels, no legend.
  expect_false(any(grepl("^strip", g$layout$name)))
  legend <- g$grobs[grepl("^guide-box", g$layout$name)]
  expect_true(all(vapply(legend, inherits, NA, "zeroGrob")))
  expect_identical(p$labels$x, "Points")
})

test_that("univariable and outcomes tables have their plot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  tab <- table_regression_uv(
    d,
    outcome = wellbeing_score,
    predictors = c(sex, age)
  )
  p <- ggplot2::autoplot(tab, values = TRUE)
  expect_identical(levels(p$data$model), c("Univariable", "Multivariable"))
  # A reference level has a dash in both models, though the first column of
  # the univariable one is a count.
  dashes <- p$layers[[TEXT]]$data
  dashes <- dashes[dashes$label == "\u2013", ]
  expect_identical(nrow(dashes), 2L)

  tab <- table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, bmi),
    exposure = age
  )
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_rows(p), c("wellbeing_score", "bmi"))
  expect_identical(plot_text(p, "name")$label[[1L]], "Outcome")
  long <- broom::tidy(tab)
  expect_equal(drawn(p)$low, long$conf.low, tolerance = 1e-10)

  # Outcomes on different scales: a block of rows per measure, each with its
  # header and its axis.
  tab <- table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, smoking),
    exposure = sex,
    family = list(smoking = binomial()),
    exponentiate = TRUE
  )
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_text(p, "plot1", 1L)$label, "B [95% CI]")
  expect_identical(plot_text(p, "plot1", 2L)$label, "OR [95% CI]")
  expect_identical(
    trimws(plot_rows(p, 2L)),
    c("smoking", "Female (ref.)", "Male")
  )
  # The header has the measure; the table, whose column mixes them, has it
  # in the label of the outcome.
  expect_identical(plot_rows(p, 1L)[[1L]], "wellbeing_score")
  expect_true("smoking (OR):" %in% tab$Variable)
  expect_true("0" %in% plot_ticks(p, block = 1L))
  expect_true("1" %in% plot_ticks(p, block = 2L))
  expect_error(
    ggplot2::autoplot(tab, xlim = c(-1, 1)),
    "`xlim` needs estimates on one scale",
    class = "spicy_invalid_input"
  )
  # The values of a block are headed by its measure.
  p <- ggplot2::autoplot(tab, values = c("b", "ci"))
  heads <- vapply(
    1:2,
    function(b) {
      plot_text(p, "value1_2", b)$label[[1L]]
    },
    ""
  )
  expect_identical(heads, c("B [95% CI]", "OR [95% CI]"))
  # The label the user gives keeps its own parentheses.
  tab <- table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, smoking),
    exposure = age,
    family = list(smoking = binomial()),
    exponentiate = TRUE,
    labels = c(smoking = "Smoker (yes)")
  )
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_rows(p, 1L), "wellbeing_score")
  expect_identical(plot_rows(p, 2L), "Smoker (yes)")
})

# Two linear predictors, the mean on the identity link and log(sd): with
# `exponentiate = TRUE` the rows of the second only are ratios.
plot_two_scales <- function() {
  set.seed(3)
  d <- data.frame(
    x = rnorm(300),
    g = factor(sample(c("a", "b"), 300, TRUE)),
    z = rbinom(300, 1, 0.5)
  )
  d$y <- 0.4 * d$x - 0.1 * (d$g == "b") + rnorm(300)
  d
}

test_that("the rows of a vglm fit on two scales have a block each", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("VGAM")
  d <- plot_two_scales()
  fit <- VGAM::vglm(y ~ x + g, VGAM::uninormal(zero = NULL), data = d)
  tab <- table_regression(fit, exponentiate = TRUE)
  long <- broom::tidy(tab)
  long <- long[!grepl("Intercept", long$term) & !is.na(long$estimate), ]
  expect_identical(nrow(long), 4L)
  expect_true(any(long$estimate < 0))
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_text(p, "plot1", 1L)$label, "B [95% CI]")
  expect_identical(plot_text(p, "plot1", 2L)$label, "exp(B) [95% CI]")
  expect_identical(plot_rows(p, 1L)[[1L]], "mean")
  expect_identical(plot_rows(p, 2L)[[1L]], "loglink(sd)")
  # Every estimate of the table is drawn, on the scale of its block.
  on <- long$estimate
  on[long$exponentiated] <- log10(on[long$exponentiated])
  points <- ggplot2::layer_data(p, POINTS)
  points <- points[order(as.integer(points$PANEL), -points$y), ]
  expect_equal(points$x, on, tolerance = 1e-10)
  expect_true("0" %in% plot_ticks(p, block = 1L))
  expect_true("1" %in% plot_ticks(p, block = 2L))
  # Its column of values has the header of its block.
  p <- ggplot2::autoplot(tab, values = c("b", "p"))
  expect_identical(plot_text(p, "value1_1", 1L)$label[[1L]], "B")
  expect_identical(plot_text(p, "value1_1", 2L)$label[[1L]], "exp(B)")

  # The second predictor has a constant only: one block, unless it is drawn.
  fit <- VGAM::vglm(y ~ x + g, VGAM::uninormal(), data = d)
  tab <- table_regression(fit, exponentiate = TRUE)
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_columns(p), c("name", "plot1"))
  expect_identical(plot_text(p, "plot1")$label, "B [95% CI]")
  expect_true("0" %in% plot_ticks(p))
  p <- ggplot2::autoplot(tab, intercept = TRUE)
  expect_identical(plot_text(p, "plot1", 2L)$label, "exp(B) [95% CI]")
})

test_that("a fit on two scales beside another keeps a block per measure", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("VGAM")
  d <- plot_two_scales()
  two <- VGAM::vglm(y ~ x + g, VGAM::uninormal(zero = NULL), data = d)
  linear <- lm(y ~ x + g, data = d)
  logit <- glm(z ~ x + g, data = d, family = binomial)
  tab <- table_regression(
    list(LM = linear, VGLM = two),
    exponentiate = TRUE,
    show_columns = c("b", "ci", "p")
  )
  p <- ggplot2::autoplot(tab)
  # The names of the models stand above the measure of the block.
  expect_identical(plot_text(p, "plot1", 1L)$label, "B [95% CI]")
  expect_identical(plot_text(p, "plot1", 2L)$label, "exp(B) [95% CI]")
  key <- p$layers[[length(p$layers)]]$data
  expect_identical(as.character(key$label), rep(c("LM", "VGLM"), 2L))
  expect_true(all(key$y > plot_text(p, "plot1", 1L)$y))
  expect_false(anyNA(ggplot2::layer_data(p, POINTS)$x))
  expect_identical(nrow(ggplot2::layer_data(p, POINTS)), 6L)
  p <- ggplot2::autoplot(tab, models = "panels")
  expect_identical(plot_text(p, "plot1", 2L)$label, c("LM", "exp(B) [95% CI]"))
  expect_identical(
    plot_text(p, "plot2", 2L)$label,
    c("VGLM", "exp(B) [95% CI]")
  )
  p <- ggplot2::autoplot(tab, values = c("b", "ci"))
  expect_identical(plot_text(p, "value2_2", 1L)$label[[1L]], "B [95% CI]")
  expect_identical(nrow(plot_text(p, "plot1", 1L)), 0L)

  # No row can hold a coefficient and an odds ratio on one axis.
  expect_error(
    ggplot2::autoplot(table_regression(
      list(LM = linear, Logit = logit, VGLM = two),
      exponentiate = TRUE
    )),
    "too many scales for one plot",
    class = "spicy_unsupported"
  )
})

test_that("models on two scales under one header have a panel each", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_two_scales()
  fits <- list(
    LM = lm(y ~ x + g, data = d),
    Logit = glm(z ~ x + g, data = d, family = binomial)
  )
  panels <- function(tab, ...) {
    p <- ggplot2::autoplot(tab, ...)
    expect_false(anyNA(ggplot2::layer_data(p, POINTS)$x))
    c(plot_text(p, "plot1")$label, plot_text(p, "plot2")$label)
  }
  tab <- table_regression(
    fits,
    exponentiate = TRUE,
    column_labels = c(b = "Effect")
  )
  expect_identical(panels(tab), c("LM: B", "Logit: Effect"))
  tab <- table_regression(
    fits,
    exponentiate = TRUE,
    column_labels = c(b = "B")
  )
  expect_identical(panels(tab), c("LM: B", "Logit: exp(B)"))
  tab <- table_regression(
    fits,
    exponentiate = TRUE,
    standardized = "refit",
    show_columns = c("b", "beta")
  )
  expect_identical(
    panels(tab, estimate = "beta"),
    c("LM: \u03B2", "Logit: exp(\u03B2)")
  )
})

test_that("a per-category AME has one series per category", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  d <- plot_data()
  fit <- MASS::polr(education ~ sex + age, data = d, Hess = TRUE)
  tab <- table_regression(
    list(A = fit, B = update(fit, . ~ sex)),
    show_columns = c("b", "ame")
  )
  p <- ggplot2::autoplot(tab, estimate = "ame")
  expect_identical(
    levels(p$data$model)[1:2],
    c("A: Lower secondary", "A: Upper secondary")
  )
  expect_identical(p$labels$x, "AME [95% CI]")
  # The thresholds stay in the table.
  expect_identical(
    trimws(plot_rows(ggplot2::autoplot(tab))),
    c("sex", "Female (ref.)", "Male", "age")
  )
  # The values of a category, under its name: their labels do not repeat it.
  tab <- table_regression(fit, show_columns = c("ame", "ame_ci", "ame_p"))
  p <- ggplot2::autoplot(tab, values = TRUE)
  expect_length(plot_columns(p), 2L + 3L * 3L)
  expect_identical(plot_text(p, "value2_2")$label[[1L]], "AME [95% CI]")
  expect_identical(plot_text(p, "value2_3")$label[[1L]], "p")
  expect_match(plot_text(p, "value2_3")$label[[2L]], "^[.][0-9]{3}$")
})

test_that("only the coefficients of the mean model are drawn", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("pscl")
  skip_if_not_installed("lme4")
  data("bioChemists", package = "pscl", envir = environment())
  fit <- pscl::zeroinfl(art ~ fem + ment | fem, data = bioChemists)
  p <- ggplot2::autoplot(table_regression(fit))
  expect_identical(
    trimws(plot_rows(p)),
    c("fem", "Men (ref.)", "Women", "ment")
  )
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  p <- ggplot2::autoplot(table_regression(fit))
  expect_identical(plot_rows(p), "Days")
})

test_that("the texts are in the language of the table", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  withr::local_options(spicy.language = "fr")
  tab <- table_regression(
    plot_logit(),
    exponentiate = TRUE,
    decimal_mark = ","
  )
  withr::local_options(spicy.language = NULL)
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_text(p, "plot1")$label, "OR [IC \u00E0 95\u00A0%]")
  expect_true("0,5" %in% plot_ticks(p))
  # The colon of a French header has a space before it.
  expect_identical(plot_rows(p)[[1L]], "sex")
  expect_identical(
    .reg_plot_axis_labels(c(0.025, 1, NA, 2e6), "."),
    c("0.025", "1", NA, "2e+06")
  )
})

test_that("plot() draws the plot and returns it invisibly", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  tab <- table_regression(plot_logit())
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  res <- withVisible(plot(tab, reference = FALSE))
  grDevices::dev.off()
  expect_false(res$visible)
  expect_true(ggplot2::is_ggplot(res$value))
  expect_equal(
    ggplot2::layer_data(res$value, BARS),
    ggplot2::layer_data(ggplot2::autoplot(tab, reference = FALSE), BARS)
  )
})

test_that("a table without coefficient is refused for that reason", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("MASS")
  d <- plot_data()
  d$level <- factor(d$education, ordered = TRUE)
  # The thresholds alone, under a column of estimates.
  tab <- table_regression(MASS::polr(level ~ 1, data = d, Hess = TRUE))
  expect_true("B" %in% names(tab))
  for (int in c(FALSE, TRUE)) {
    expect_error(
      ggplot2::autoplot(tab, intercept = int),
      "The table has no coefficient to plot",
      class = "spicy_invalid_input"
    )
  }
})

test_that("what cannot be plotted is refused", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  tab <- table_regression(fit)
  expect_error(
    ggplot2::autoplot(tab, colour = "red"),
    "takes no other argument",
    class = "spicy_invalid_input"
  )
  expect_error(
    ggplot2::autoplot(tab, intercept = NA),
    "`intercept` must be `TRUE` or `FALSE`",
    class = "spicy_invalid_input"
  )
  expect_error(
    ggplot2::autoplot(tab, estimate = "ame"),
    "This table shows \"b\"",
    class = "spicy_invalid_input"
  )
  for (cols in c("none", "p")) {
    expect_error(
      ggplot2::autoplot(table_regression(fit, show_columns = cols)),
      "no estimate to plot",
      class = "spicy_invalid_input"
    )
  }
  # An estimate column no row fills.
  expect_null(.reg_plot_data(
    attr(tab, "spicy_long")[0L, ],
    list(list(token = "b", model_id = "M1", estimate_type = "B")),
    c(M1 = ""),
    data.frame(term = character(0)),
    "95% CI"
  ))
  expect_error(
    ggplot2::autoplot(table_regression(lm(bmi ~ 1, data = sochealth))),
    "no coefficient to plot",
    class = "spicy_invalid_input"
  )
  bare <- tab
  x <- attr(bare, "spicy_plot")
  x$estimates[c("conf.low", "conf.high")] <- NA_real_
  attr(bare, "spicy_plot") <- x
  expect_error(
    ggplot2::autoplot(bare),
    "no confidence interval to plot",
    class = "spicy_invalid_input"
  )
  stack <- table_regression(list(fit, fit), layout = "stacked")
  expect_error(plot(stack), "a stacked table", class = "spicy_unsupported")
  expect_error(
    ggplot2::autoplot(stack),
    "default output of `table_regression\\(\\)`",
    class = "spicy_unsupported"
  )
  # The rich outputs, by the class spicy gives them.
  for (cls in c("spicy_gt", "spicy_flextable")) {
    expect_error(
      ggplot2::autoplot(structure(list(), class = cls)),
      "a rendered table",
      class = "spicy_unsupported"
    )
  }
  local_mocked_bindings(spicy_pkg_available = function(pkg) FALSE)
  expect_error(plot(tab), "'ggplot2' package", class = "spicy_missing_pkg")
})

test_that("the effects that differ by threshold are drawn", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ordinal")
  data("wine", package = "ordinal", envir = environment())
  npo <- c(
    "Non-proportional effects",
    paste("contactyes @", c("1 | 2", "2 | 3", "3 | 4", "4 | 5"))
  )
  fit <- ordinal::clm(rating ~ temp, nominal = ~contact, data = wine)
  tab <- table_regression(fit, exponentiate = TRUE, show_columns = c("b", "ci"))
  p <- ggplot2::autoplot(tab, values = TRUE)
  # As in the table, without the thresholds.
  expect_identical(
    trimws(plot_rows(p)),
    c("temp", "cold (ref.)", "warm", npo)
  )
  long <- broom::tidy(tab, conf.int = TRUE)
  own <- long[grepl("contactyes", long$term, fixed = TRUE), ]
  expect_identical(nrow(own), 4L)
  expect_equal(10^drawn(p)$low[2:5], own$conf.low, tolerance = 1e-10)
  expect_equal(10^drawn(p)$high[2:5], own$conf.high, tolerance = 1e-10)
  expect_identical(
    plot_text(p, "value1_1")$label[2:5],
    formatC(own$estimate, format = "f", digits = 2)
  )
  # All the predictors in `nominal =`.
  fit <- ordinal::clm(rating ~ 1, nominal = ~contact, data = wine)
  p <- ggplot2::autoplot(table_regression(fit))
  expect_identical(trimws(plot_rows(p)), npo)
  expect_identical(nrow(drawn(p)), 4L)

  skip_if_not_installed("VGAM")
  fit <- VGAM::vglm(
    rating ~ contact,
    VGAM::cumulative(parallel = FALSE),
    data = wine
  )
  p <- ggplot2::autoplot(table_regression(fit))
  expect_identical(trimws(plot_rows(p)), npo)
  expect_identical(nrow(drawn(p)), 4L)
})

test_that("`intercept` holds for the constant of each group of rows", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("VGAM")
  set.seed(3)
  d <- data.frame(x = rnorm(200))
  d$y <- rgamma(200, shape = 2, rate = 2 / exp(0.5 + 0.4 * d$x))
  tab <- table_regression(VGAM::vglm(y ~ x, VGAM::gamma2(), data = d))
  expect_true("loglink(shape):" %in% tab$Variable)
  # A group left without a row has no header.
  p <- ggplot2::autoplot(tab)
  expect_identical(trimws(plot_rows(p)), c("loglink(mu)", "x"))
  p <- ggplot2::autoplot(tab, intercept = TRUE)
  expect_identical(
    trimws(plot_rows(p)),
    c("loglink(mu)", "(Intercept)", "x", "loglink(shape)", "(Intercept)")
  )

  # One constant per category, in columns or in groups of rows.
  skip_if_not_installed("nnet")
  fit <- nnet::multinom(education ~ age, data = plot_data(), trace = FALSE)
  tab <- table_regression(fit)
  expect_identical(plot_rows(ggplot2::autoplot(tab)), "age")
  p <- ggplot2::autoplot(tab, intercept = TRUE)
  expect_identical(plot_rows(p), c("(Intercept)", "age"))
  expect_identical(nrow(drawn(p)), 4L)
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  long <- mlogit::dfidx(Fishing, varying = 2:9, shape = "wide", choice = "mode")
  fit <- mlogit::mlogit(mode ~ price | income, data = long)
  p <- ggplot2::autoplot(table_regression(fit))
  expect_identical(
    trimws(plot_rows(p)),
    c(
      "Alternative-invariant",
      "price",
      "boat",
      "income",
      "charter",
      "income",
      "pier",
      "income"
    )
  )
})
