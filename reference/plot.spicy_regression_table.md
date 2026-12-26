# Plot the coefficients of a regression table

`autoplot()` turns the table returned by
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
or
[`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
into a coefficient plot: a point and its confidence interval per
coefficient, in the order and with the labels of the table, set out as
the table is. It returns a ggplot and draws nothing.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it.

## Usage

``` r
# S3 method for class 'spicy_regression_table'
autoplot(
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
)

# S3 method for class 'spicy_regression_table'
plot(x, ...)
```

## Arguments

- object, x:

  A regression table, the default output of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  or
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md).
  The other outputs (`"data.frame"`, `"long"`, `"tinytable"`, `"gt"`,
  `"flextable"`) and stacked tables have no plot: ask for it on the
  default output, before or beside them.

- ...:

  For [`plot()`](https://rdrr.io/r/graphics/plot.default.html), passed
  to
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  takes no other argument.

- estimate:

  The estimate to draw, among those the table shows: `"b"`
  (coefficients), `"beta"` (standardized coefficients), `"ame"` (average
  marginal effects), `"rmst"` or `"risk_diff"` (differences in
  restricted mean survival time or in risk). By default, the first of
  them in the columns of the table.

- intercept:

  Draw the intercept, or those of a model with several linear
  predictors? `FALSE` by default: its scale is rarely that of the other
  coefficients. `TRUE` needs a table that shows it
  (`show_intercept = TRUE`).

- reference:

  Draw the reference level of each factor, as a hollow point at the null
  value? `TRUE` by default. A table without rows for the reference
  levels (`reference_style`) has none to draw.

- values:

  Print the numbers beside the plot? `FALSE` (default), `TRUE` for every
  column the table shows, or some of them, by their names in
  `show_columns` and in the order wanted: `c("b", "ci")`. The numbers
  are those of the table, with its `digits`. An estimate and its
  interval share a column.

- layout:

  `"stacked"` (default) sets the levels of a factor under its name,
  `"columns"` in a column beside it.

- models:

  `"dodge"` (default) draws the models on the same rows, `"panels"` in a
  panel each. Models with different measures always have a panel each.

- xlim:

  Two numbers, the ends of the axis, in the unit it shows: odds ratios,
  not their logarithm. They contain the value of no effect. An interval
  that goes beyond them ends with an arrow. By default, the axis holds
  every interval.

- breaks:

  The ticks of the axis, in the unit it shows. Neither `breaks` nor
  `xlim` applies to panels with different measures.

- plot_width:

  The share of the width of the figure the plot takes, between 0 and 1.
  The labels have what is left. By default, the plot takes what the text
  leaves (see [Size and look](#sec-size-and-look)).

- font_size:

  Size of the text, in points, from 6 to 24. The points and the lines
  follow it.

- colors:

  One color, or one per model, in the order of the table or named by
  model. With one color, the shapes tell the models apart.

## Value

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
returns a ggplot object, with a suggested size in its attribute
`"spicy_size"`. [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
returns it invisibly, after drawing it.

## Details

The plot is read from the table, not from the models. The arguments of
the table (`keep`, `order`, `labels`, `vcov`, `ci_level`,
`exponentiate`) therefore hold for the plot, and the numbers are those
of `output = "long"`. The interval is drawn even when the table does not
print it.

Exponentiated coefficients (odds, rate, risk or hazard ratios) are on a
logarithmic axis with a line at 1; every other estimate is on a linear
axis with a line at 0. The header or the title of the axis names the
measure as the table heads it, and the level of the interval. An
interval with an infinite bound, or cut by `xlim`, ends with an arrow.

Models with the same measure are drawn one under the other on each row,
told apart by color, lightness and shape; the header has the symbol of
each model before its name. Models with different measures (the
coefficients of a linear model beside odds ratios) have one panel each,
with their own axis. The outcomes of
[`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
have one block of rows per measure. So does a
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) fit whose
linear predictors are not all exponentiated.

Only the coefficients of the mean model are drawn. The thresholds of an
ordinal model, the random effects, the smooth terms, the zero or
dispersion part of a model with several parts and the fit statistics
stay in the table.

The effects of an ordinal model that differ by threshold are drawn, one
row per threshold, under `Non-proportional effects` as in the table. In
an [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) fit they
are effects on the thresholds, with the opposite sign: a positive one
makes the lower categories more likely, where a positive coefficient of
the other predictors makes the higher ones more likely.

## Size and look

The columns of text are as wide as their text and the plot takes the
rest, so that a narrow figure leaves it little room. The attribute
`"spicy_size"` of the result suggests a `width` and a `height` in
inches, for
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
or the options of a chunk.

An interval narrower than its point is hidden behind it. `values = TRUE`
prints its limits.

Save a PDF with
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html), as
in `ggsave("plot.pdf", p, device = cairo_pdf)`: it embeds the fonts,
whereas [`pdf()`](https://rdrr.io/r/grDevices/pdf.html) can replace,
with a warning, characters such as the dash of the reference levels or a
Greek letter.

The result is a ggplot.
[`labs()`](https://ggplot2.tidyverse.org/reference/labs.html) sets the
titles, that of the axis included.
[`scale_colour_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
and
[`scale_shape_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
change the estimates and the symbols of the header.
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html) changes
the titles and the ticks. `theme(geom = element_geom(family = ))` gives
the font of the labels and of the values. These are drawn inside the
figure: they are not the text of an axis, and `theme(axis.text.y = )`
does not reach them. The axis is set by `xlim` and `breaks`, not by
[`scale_x_continuous()`](https://ggplot2.tidyverse.org/reference/scale_continuous.html)
or
[`coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html).
A complete theme such as
[`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
replaces the layout of the plot: it frames the panels and covers the
rules between the variables. Change single settings with
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html).

The colors of the models are a near-black, then those of Okabe and Ito,
which color-blind readers can tell apart.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)

## Examples

``` r
fit <- lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
plot(table_regression(fit))


# Beside another output: the plot takes the table of the default one
numbers <- table_regression(fit, output = "data.frame")
plot(table_regression(fit))


# Odds ratios on a logarithmic axis
logit <- glm(smoking ~ age + sex + physical_activity,
  data = sochealth, family = binomial
)
odds <- table_regression(logit,
  exponentiate = TRUE,
  show_columns = c("b", "ci", "p")
)
plot(odds)


# The numbers of the table beside the plot
plot(odds, values = TRUE)

plot(odds, values = c("b", "ci"), layout = "columns")


# Two models, on the same rows or in a panel each
library(ggplot2)
small <- lm(wellbeing_score ~ age + sex, data = sochealth)
both <- table_regression(list(Crude = small, Adjusted = fit))
plot(both, models = "panels")

p <- autoplot(both) + labs(title = "Well-being score")
p


# The size the figure needs, in inches
attr(p, "spicy_size")
#>  width height 
#>    3.8    2.6 
```
