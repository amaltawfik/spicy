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
  *Coefficient*: `"df"`.

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"aic"`. The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted. The test is the F test of the added parameters.

- `labels`:

  Keyed on the parameter names alone, since the fit has no `terms`
  component.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | no | \- | \- | classical |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same row is returned by
`subset(table_regression_models(), family == "Nonlinear")`.

## What the table shows

One row per parameter, tested by t on the residual degrees of freedom.
The note names the standard errors "classical (nonlinear least
squares)".

## Fit statistics

By default the table shows `c("nobs", "aic")`. `"sigma"`, `"deviance"`,
`"aicc"`, `"bic"` and `"log_lik"` are given on request. An
[`nls()`](https://rdrr.io/r/stats/nls.html) fit has no R-squared row.

## What is refused, and why

- Every `vcov` other than `"classical"`.

- The AME columns, `"vif"`, `"partial_f"` and `standardized`: the
  parameters are not the coefficients of predictors.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families.

## Examples

``` r
fit <- nls(dist ~ a * speed^b, data = cars, start = list(a = 1, b = 1.5))
print(table_regression(fit, labels = c(a = "Scale", b = "Exponent")))
#> Non-linear least squares regression: dist
#> 
#>  Variable │   B      SE      95% CI        p   
#> ──────────┼────────────────────────────────────
#>  Scale    │   0.59  0.34  [-0.09, 1.26]   .085 
#>  Exponent │   1.55  0.19  [ 1.16, 1.94]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n        │  50                                
#>  AIC      │ 417.1                              
#> 
#> Note. Non-linear least squares regression. Std. errors: classical (nonlinear least squares). CI = confidence interval; AIC = Akaike information criterion.
```
