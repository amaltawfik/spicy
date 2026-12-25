# Quantile regression in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the quantile regressions of
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html). The
coefficients fill the rows. `vcov` chooses among the estimators of
quantreg, which are not the sandwiches of an
[`lm()`](https://rdrr.io/r/stats/lm.html).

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
the values they take for quantile regressions are listed below.

## Arguments

- `vcov`, `cluster`:

  `"classical"` (= nid), `"nid"`, `"iid"`, `"ker"`, `"rank"`,
  `"bootstrap"`. These are the estimators of quantreg. `cluster` goes
  with `"bootstrap"` only. See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"`, `"boot_percentile"` (vcov bootstrap).

- `df`:

  `Inf`, a number, `"residual"` (these 3: vcov other than rank),
  `"clusters"` (vcov by clusters). A `df` is refused under
  `vcov = "rank"`, which has no standard error to test.

- `standardized`:

  Refused.

- `exponentiate`:

  No effect, with a warning.

- `show_columns`:

  `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and `"p_adj"`, and beyond them:

  - *Coefficient*: `"df"` (vcov other than bootstrap or rank).

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`
    (these 4: vcov other than rank), `"ame_df"` (vcov other than
    bootstrap or rank).

  - *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"aic"`. The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted. See [Hierarchical
  comparison](#sec-hierarchical-comparison).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- | classical (= nid), nid, iid, ker, rank, bootstrap |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Quantile")`.

## What the table shows

One row per coefficient, with the standard errors of the `vcov`
requested. The title gives the quantile and the note names the
estimator.

## Standard errors, degrees of freedom and intervals

[`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html) has its own
estimator family, not the sandwich vocabulary:

- `"classical"` resolves to the heteroskedasticity-robust `"nid"`
  sandwich (Hendricks-Koenker, Hall-Sheather bandwidth), quantreg's own
  large-sample default and the analog of Stata's `vce(robust)`.

- `"iid"`: the Koenker-Bassett homoskedastic estimator, as Stata's
  `vce(iid)`.

- `"ker"`: the Powell kernel sandwich.

- `"rank"`: rank-score inversion, which gives intervals only: the SE, t
  and p cells render as dashes, and the AME columns, which need a
  variance matrix, are refused.

- `"bootstrap"`: quantreg's native `boot.rq` (`bsmethod = "xy"`). With
  `cluster =`, the wild gradient cluster bootstrap of Hagemann (2017),
  the route available for clustered data with `rq`. With very few
  clusters, its standard errors read against normal critical values
  reject too often (Hagemann 2017). A weighted `rq` fit refuses it: the
  resamplers do not carry the weights.

`cluster` with any other `rq` estimator is refused. The tests are t on
the residual df, and z under `"bootstrap"`.

## Hierarchical comparison

`nested = TRUE` gives a quantile hierarchy `c("f_change", "p_change")`,
the Wald-type test
[`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html)
reports, under `"nid"` and `"rank"`. Under `"iid"` and `"ker"` it is a
Wald F of the added coefficients, and under `"bootstrap"` a Wald
chi-square. See [Hierarchical (nested) model
comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

`rq` defaults to `c("nobs", "aic")`. Every token of the class is on
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## What is refused, and why

- `HC*`, since quantile regression has no working residuals or hat
  values (`"nid"` is the heteroskedasticity-robust estimator here, a
  sparsity-based quantile sandwich, not an HC variant).

- `CR*`, since there is no cluster-robust sandwich for it (use
  `"bootstrap"` with `cluster =`).

- `"jackknife"`, whose leave-one-out form is inconsistent for quantiles:
  the quantile objective is not differentiable, so dropping one
  observation can move the fit discontinuously.

- The term tests (`"partial_f"`, `"partial_chi2"`) and `standardized`.

## References

Hagemann, A. (2017). Cluster-robust bootstrap inference in quantile
regression models. *Journal of the American Statistical Association*,
112(517), 446-456.
[doi:10.1080/01621459.2016.1148610](https://doi.org/10.1080/01621459.2016.1148610)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families; the
[Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
article.

## Examples

``` r
if (requireNamespace("quantreg", quietly = TRUE)) {
  fit <- quantreg::rq(wellbeing_score ~ age + sex, tau = 0.5,
                      data = sochealth)
  print(table_regression(fit))

  # The homoskedastic estimator instead of the default "nid".
  print(table_regression(fit, vcov = "iid"))
}
#> Warning: Solution may be nonunique
#> Quantile regression (τ = 0.50): wellbeing_score
#> 
#>  Variable        │    B       SE       95% CI        p   
#> ─────────────────┼───────────────────────────────────────
#>  (Intercept)     │    65.63  1.98  [61.74, 69.52]  <.001 
#>  age             │     0.05  0.04  [-0.02,  0.12]   .187 
#>  sex:            │                                       
#>    Female (ref.) │      –     –          –          –    
#>    Male          │     3.96  1.09  [ 1.83,  6.09]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │  1200                                 
#>  AIC             │ 10082.1                               
#> 
#> Note. Quantile regression (τ = 0.50). Std. errors: quantile sandwich (nid, Hall-Sheather). CI = confidence interval; AIC = Akaike information criterion.
#> Quantile regression (τ = 0.50): wellbeing_score
#> 
#>  Variable        │    B       SE       95% CI        p   
#> ─────────────────┼───────────────────────────────────────
#>  (Intercept)     │    65.63  1.89  [61.93, 69.34]  <.001 
#>  age             │     0.05  0.04  [-0.02,  0.12]   .168 
#>  sex:            │                                       
#>    Female (ref.) │      –     –          –          –    
#>    Male          │     3.96  1.04  [ 1.92,  6.00]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │  1200                                 
#>  AIC             │ 10082.1                               
#> 
#> Note. Quantile regression (τ = 0.50). Std. errors: quantile (iid). CI = confidence interval; AIC = Akaike information criterion.
```
