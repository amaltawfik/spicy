# Nonlinear least-squares models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the nonlinear least-squares fits of
[`stats::nls()`](https://rdrr.io/r/stats/nls.html). The rows are the
parameters of the formula, under the names it gives them.

## Usage

    table_regression(
      models,
      vcov = "classical",
      cluster = NULL,
      ci_method = c("wald", "profile", "boot_percentile", "hdi"),
      df = NULL,
      standardized = c("none", "refit", "posthoc", "basic", "smart", "pseudo"),
      exponentiate = FALSE,
      show_columns = NULL,
      show_fit_stats = NULL,
      nested = FALSE,
      ...  # the arguments of every class: see ?table_regression
    )

This family has no argument of its own. The other arguments are
documented in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the values they take for nonlinear models are listed below.

## Arguments

- `vcov`, `cluster`:

  `"classical"` only.

- `ci_method`:

  `"wald"` only.

- `df`:

  `Inf`, a number, `"residual"`.

- `standardized`:

  Refused.

- `exponentiate`:

  No effect, with a warning.

- `show_columns`:

  `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and `"p_adj"`, and beyond them:

  - *Coefficient*: `"df"`.

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
    `"ame_df"` (these 5: not the plinear algorithm).

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"aic"`. The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted. The test is the F test of the added parameters.

- `labels`:

  Keyed on the parameter names and, with the AME columns, on the
  variables of the formula.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | yes (no for the plinear algorithm) | \- | \- | classical |

AME: whether the average-marginal-effects columns are available (see
[Average marginal effects](#sec-average-marginal-effects)).
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same row is returned by
`subset(table_regression_models(), family == "Nonlinear")`.

## What the table shows

One row per parameter, tested by t on the residual degrees of freedom.
The note names the standard errors "classical (nonlinear least
squares)".

## Average marginal effects

The parameters are not the coefficients of predictors, so the AME have
rows of their own, below them: one per variable the formula reads, or
one per level of a factor, compared with its first level. A variable
that selects a parameter, `Vm[state]` or `(state == 2) * V2`, is
compared by level too, whether it is a factor or a whole number. A 0/1
number keeps one row, the difference between its two values. A variable
whose term has no parameter, `+ log(time)`, has no row. Inside a
function, `exp(a + b * x + log(time))`, such a variable has one, unless
[`offset()`](https://rdrr.io/r/stats/offset.html) marks it.

The slope of a nonlinear model changes along the curve, and the AME is
its mean over the values of the rows the fit used, under the weights of
the fit. It depends on the values the study chose, the doses of an
experiment for instance, and the note says so. The standard error comes
from the covariance of the parameters by the delta method, and the test
is a t test on the residual degrees of freedom.

The cells of every variable stay empty, with a warning, when:

- the formula reads a matrix by column or computes a statistic of the
  other rows (`x - mean(x)`, a cumulated sum): put the columns or the
  statistic in the data before the fit;

- the model no longer gives back its fitted values, because a function
  the formula calls was changed after the fit.

The cells of one variable stay empty, with a warning, when it takes a
single value, when it is a number that both selects a parameter and is
multiplied by one, or when the prediction jumps at a threshold of it,
`(x > 3) * b`.

The AME of an [`nls()`](https://rdrr.io/r/stats/nls.html) fit need
marginaleffects 1.0.0 or later.

## Fit statistics

By default the table shows `c("nobs", "aic")`. `"sigma"`, `"deviance"`,
`"aicc"`, `"bic"` and `"log_lik"` are given on request. An
[`nls()`](https://rdrr.io/r/stats/nls.html) fit has no R-squared row.

## What is refused, and why

- Every `vcov` other than `"classical"`.

- `"vif"`, `"partial_f"` and `standardized`: the parameters are not the
  coefficients of predictors.

- The AME columns of a fit with `algorithm = "plinear"`: its linear
  parameter is solved again from the others each time they move, and the
  standard error of the AME needs to move it on its own. Write it in the
  formula and refit with the default algorithm. The estimates are the
  same.

- The AME columns of a formula without a response, `~ y - a * x`: its
  right-hand side is a residual, not a prediction.

- The AME columns of a formula without a variable that has a parameter,
  `y ~ a + log(time)`.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families.

## Examples

``` r
fit <- nls(dist ~ a * speed^b, data = cars, start = list(a = 1, b = 1.5))
print(table_regression(fit, labels = c(a = "Scale", b = "Exponent")))
#> Nonlinear least squares regression: dist
#> 
#>  Variable │   B      SE      95% CI        p   
#> ──────────┼────────────────────────────────────
#>  Scale    │   0.59  0.34  [-0.09, 1.26]   .085 
#>  Exponent │   1.55  0.19  [ 1.16, 1.94]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n        │  50                                
#>  AIC      │ 417.1                              
#> 
#> Note. Nonlinear least squares regression. Std. errors: classical (nonlinear least squares). CI = confidence interval; AIC = Akaike information criterion.

# The average slope of the curve, and the difference between two groups.
if (requireNamespace("marginaleffects", quietly = TRUE)) {
  mm <- nls(
    rate ~ Vm[state] * conc / (K + conc),
    data = Puromycin,
    start = list(Vm = c(200, 160), K = 0.05)
  )
  print(table_regression(mm, show_columns = c("b", "ame", "ame_ci")))
}
#> Nonlinear least squares regression: rate
#> 
#>  Variable         │   B      AME         95% CI      
#> ──────────────────┼──────────────────────────────────
#>  Vm1              │ 208.63                           
#>  Vm2              │ 166.60                           
#>  K                │   0.06                           
#>  state:           │                                  
#>    treated (ref.) │            –           –         
#>    untreated      │         -27.99  [-36.74, -19.25] 
#>  conc             │         544.62  [525.67, 563.57] 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │  23                              
#>  AIC              │ 178.6                            
#> 
#> Note. Nonlinear least squares regression. Std. errors: classical (nonlinear least squares). AME of a continuous predictor: average slope (dY/dX). AME of a nonlinear model: average over the observed values of the predictors. It changes with these values. AME = average marginal effect; CI = confidence interval; AIC = Akaike information criterion.
```
