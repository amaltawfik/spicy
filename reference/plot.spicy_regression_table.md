# Plot the coefficients of a regression table

`autoplot()` turns the table returned by
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
or
[`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
into a coefficient plot: a point and its confidence interval per
coefficient, in the order and with the labels of the table. It returns a
ggplot and draws nothing.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it.

## Usage

``` r
# S3 method for class 'spicy_regression_table'
autoplot(object, ..., estimate = NULL, intercept = FALSE, reference = TRUE)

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
  The other outputs (`"gt"`, `"data.frame"`, ...) and stacked tables
  have no plot.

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

  Draw the intercept? `FALSE` by default: its scale is rarely that of
  the other coefficients.

- reference:

  Draw the reference level of each factor, as a hollow point at the null
  value? `TRUE` by default. A table without rows for the reference
  levels (`reference_style`) has none to draw.

## Value

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
returns a ggplot object.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns it
invisibly, after drawing it.

## Details

The plot is read from the table, not from the models. The arguments of
the table (`keep`, `order`, `labels`, `vcov`, `ci_level`,
`exponentiate`) therefore hold for the plot, and the numbers are those
of `output = "long"`. The interval is drawn even when the table does not
print it.

Exponentiated coefficients (odds, rate, risk or hazard ratios) are on a
logarithmic axis with a line at 1; every other estimate is on a linear
axis with a line at 0. The axis is titled with the measure as the table
heads it, and the level of the interval.

Models with the same measure are drawn side by side on each row, told
apart by color and shape. Models with different measures (the
coefficients of a linear model beside odds ratios) have one panel each,
with their own axis. So do the outcomes of
[`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md),
one panel per measure.

Only the coefficients of the mean model are drawn. The thresholds of an
ordinal model, the random effects, the smooth terms, the zero or
dispersion part of a model with several parts and the fit statistics
stay in the table.

The colors are those of Okabe and Ito, which color-blind readers can
tell apart. Nothing about the look is an argument: add ggplot2 layers,
scales and themes to the result.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)

## Examples

``` r
fit <- lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
plot(table_regression(fit))


# Odds ratios on a logarithmic axis
logit <- glm(smoking ~ age + sex + physical_activity,
  data = sochealth, family = binomial
)
plot(table_regression(logit, exponentiate = TRUE), reference = FALSE)


# Two models, and a ggplot2 layer on top
library(ggplot2)
small <- lm(wellbeing_score ~ age + sex, data = sochealth)
autoplot(table_regression(list(Crude = small, Adjusted = fit))) +
  labs(title = "Well-being score")
```
