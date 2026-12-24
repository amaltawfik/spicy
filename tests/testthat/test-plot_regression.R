# The coefficient plot of a regression table: autoplot() and plot().

plot_data <- function() {
  d <- sochealth
  d$education <- factor(d$education, ordered = FALSE)
  d
}

plot_logit <- function(d = plot_data()) {
  glm(smoking ~ sex + age + education, data = d, family = binomial)
}

# The rows of the plot from top to bottom, as its axis labels them.
plot_rows <- function(p, panel = 1L) {
  y <- ggplot2::ggplot_build(p)$layout$panel_params[[panel]]$y
  rev(y$get_labels())
}

# The numbers drawn, in the order of the table and then of the models.
drawn <- function(p) {
  bars <- ggplot2::layer_data(p, 3L)
  out <- data.frame(
    panel = as.integer(bars$PANEL),
    y = as.numeric(bars$y),
    low = bars$xmin,
    high = bars$xmax
  )
  out <- out[!is.na(out$low), ]
  out[order(out$panel, -out$y), ]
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
  pts <- ggplot2::layer_data(p, 4L)
  expect_equal(
    pts$x[order(-pts$y)],
    long$estimate,
    tolerance = 1e-10,
    ignore_attr = TRUE
  )

  # Every row of the table, header and levels, without the intercept.
  expect_identical(
    trimws(plot_rows(p)),
    c(
      "age",
      "sex:",
      "Female (ref.)",
      "Male",
      "education:",
      "Lower secondary (ref.)",
      "Upper secondary",
      "Tertiary",
      "age \u00D7 sex:",
      "age \u00D7 Male"
    )
  )
  expect_match(plot_rows(p)[[4L]], "^ +Male$")
  expect_identical(p$labels$x, "B [90% CI]")
  # Linear axis, line at 0, no legend for one model.
  expect_equal(ggplot2::layer_data(p, 2L)$xintercept, 0)
  expect_identical(
    p$scales$get_scales("x")$get_transformation()$name,
    "identity"
  )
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
  expect_identical(p$scales$get_scales("x")$get_transformation()$name, "log-10")
  expect_equal(10^ggplot2::layer_data(p, 2L)$xintercept, 1)
  expect_identical(p$labels$x, "OR [95% CI]")
  # A reference level is a hollow point at the null, without interval.
  ref <- ggplot2::layer_data(p, 5L)
  expect_identical(nrow(ref), 2L)
  expect_equal(10^ref$x, c(1, 1))
  expect_true(all(ref$fill == "white"))
  expect_false(any(ggplot2::layer_data(p, 4L)$fill == "white"))
})

test_that("`reference` and `intercept` choose the rows", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  tab <- table_regression(plot_logit())
  p <- ggplot2::autoplot(tab, reference = FALSE)
  expect_identical(
    trimws(plot_rows(p)),
    c("sex:", "Male", "age", "education:", "Upper secondary", "Tertiary")
  )
  expect_identical(nrow(ggplot2::layer_data(p, 5L)), 0L)
  p <- ggplot2::autoplot(tab, intercept = TRUE)
  expect_identical(plot_rows(p)[[1L]], "(Intercept)")

  # A table without reference rows has none to draw.
  p <- ggplot2::autoplot(
    table_regression(plot_logit(), reference_style = "annotation")
  )
  expect_identical(plot_rows(p)[[1L]], "sex: [ref: Female]")
  expect_identical(nrow(ggplot2::layer_data(p, 5L)), 0L)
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
    c("Age (years)", "Sex:", "Female (ref.)", "Male")
  )
  p <- ggplot2::autoplot(
    table_regression(fit, keep = "sex", factor_layout = "flat")
  )
  expect_identical(plot_rows(p), c("sexFemale (ref.)", "sexMale"))
  # The rows of an interval set below its estimate add none to the plot.
  p <- ggplot2::autoplot(table_regression(
    fit,
    keep = "sex",
    show_columns = c("b", "ci"),
    ci_layout = "below"
  ))
  expect_identical(trimws(plot_rows(p)), c("sex:", "Female (ref.)", "Male"))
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
  expect_identical(ggplot2::autoplot(tab)$labels$x, "\u03B2 [95% CI]")
  expect_identical(
    ggplot2::autoplot(tab, estimate = "ame")$labels$x,
    "AME [95% CI]"
  )
})

test_that("models with one measure share the rows, with a legend", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  m1 <- lm(wellbeing_score ~ sex, data = d)
  m2 <- lm(wellbeing_score ~ sex + age, data = d)
  p <- ggplot2::autoplot(table_regression(list(Crude = m1, Adjusted = m2)))
  expect_identical(levels(p$data$model), c("Crude", "Adjusted"))
  expect_identical(p$scales$get_scales("colour")$guide, "legend")
  expect_identical(p$scales$get_scales("shape")$guide, "legend")
  pts <- ggplot2::layer_data(p, 4L)
  expect_identical(nrow(pts), 3L)
  male <- pts[round(pts$y) == round(max(pts$y)), ]
  expect_identical(nrow(male), 2L)
  # The first model on top, its own color and shape, filled with its color.
  first <- male[which.max(male$y), ]
  second <- male[which.min(male$y), ]
  expect_identical(first$colour, .REG_PLOT_COLORS[[1L]])
  expect_identical(second$colour, .REG_PLOT_COLORS[[2L]])
  expect_equal(first$x, unname(coef(m1)[["sexMale"]]), tolerance = 1e-10)
  expect_false(first$shape == second$shape)
  expect_identical(first$fill, first$colour)
  # The interval is at the height of its point.
  expect_equal(sort(drawn(p)$y), sort(as.numeric(pts$y)), tolerance = 1e-10)
  # A color scale added by the user reaches the fill too.
  p2 <- p +
    ggplot2::scale_colour_manual(values = c(Crude = "red", Adjusted = "blue"))
  expect_setequal(ggplot2::layer_data(p2, 4L)$fill, c("red", "blue"))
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
  built <- ggplot2::ggplot_build(p)
  expect_identical(
    as.character(built$layout$layout$panel),
    c("Score: B", "Smoking: OR")
  )
  expect_identical(p$labels$x, "Estimate [95% CI]")
  tr <- vapply(
    built$layout$panel_scales_x,
    function(s) s$get_transformation()$name,
    ""
  )
  expect_identical(tr, c("identity", "log-10"))
  bars <- drawn(p)
  for (m in names(models)) {
    own <- long[
      long$model_id == m & !long$is_intercept & !long$is_reference,
    ]
    expect_identical(nrow(own), 2L)
    low <- bars$low[bars$panel == match(m, names(models))]
    expect_equal(
      if (m == "Smoking") 10^low else low,
      own$conf.low,
      tolerance = 1e-10
    )
  }
  expect_equal(ggplot2::layer_data(p, 2L)$xintercept, c(0, 0))
  # The ticks of the ratio panel are ratios.
  ticks <- built$layout$panel_params[[2L]]$x$get_labels()
  expect_true("1" %in% ticks)
  expect_identical(p$scales$get_scales("colour")$guide, "none")
})

test_that("univariable and outcomes tables have their plot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- plot_data()
  p <- ggplot2::autoplot(
    table_regression_uv(d, outcome = wellbeing_score, predictors = c(sex, age))
  )
  expect_identical(levels(p$data$model), c("Univariable", "Multivariable"))

  tab <- table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, bmi),
    exposure = age
  )
  p <- ggplot2::autoplot(tab)
  expect_identical(plot_rows(p), c("wellbeing_score", "bmi"))
  long <- broom::tidy(tab)
  expect_equal(drawn(p)$low, long$conf.low, tolerance = 1e-10)

  # Outcomes on different scales: one panel per measure, one under the
  # other, each with its own rows.
  p <- ggplot2::autoplot(table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, smoking),
    exposure = sex,
    family = list(smoking = binomial()),
    exponentiate = TRUE
  ))
  built <- ggplot2::ggplot_build(p)
  expect_identical(as.character(built$layout$layout$panel), c("B", "OR"))
  expect_identical(built$layout$layout$ROW, 1:2)
  expect_identical(
    trimws(plot_rows(p, 2L)),
    c("smoking (OR):", "Female (ref.)", "Male")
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
    c("sex:", "Female (ref.)", "Male", "age")
  )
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
    c("fem:", "Men (ref.)", "Women", "ment")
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
  expect_identical(p$labels$x, "OR [IC \u00E0 95\u00A0%]")
  ticks <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x$get_labels()
  expect_true("0,5" %in% ticks)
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
    ggplot2::layer_data(res$value, 3L),
    ggplot2::layer_data(ggplot2::autoplot(tab, reference = FALSE), 3L)
  )
})

test_that("what cannot be plotted is refused", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  fit <- plot_logit()
  tab <- table_regression(fit)
  expect_error(
    ggplot2::autoplot(tab, colour = "red"),
    "only takes `estimate`",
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
