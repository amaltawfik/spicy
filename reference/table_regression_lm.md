# Linear models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the least-squares models of
[`stats::lm()`](https://rdrr.io/r/stats/lm.html),
[`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) and
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
and the robust linear regressions of
[`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) and
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html).
The coefficients fill the rows, tested by t for `lm`, `lm_robust`,
`lmrob` and `ols` and by z for `rlm`. For `lm`, columns on request give
standardized coefficients, the F test of each term and partial effect
sizes. The models of [`stats::glm()`](https://rdrr.io/r/stats/glm.html)
and its relatives are on
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md).

Robust regression by M- and MM-estimation, which resists outlying
observations, is on this page. The robust standard errors of an `lm` fit
are the `vcov` argument, and those of an `lm_robust` fit are chosen at
the fit (see [Robust standard errors of
estimatr](#sec-robust-standard-errors-of-estimatr)). Other models have
their own pages: instrumental variables
([table_regression_iv](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md)),
quantile regression
([table_regression_quantile](https://amaltawfik.github.io/spicy/reference/table_regression_quantile.md)),
panel and fixed-effects models
([table_regression_panel](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md))
and tobit models
([table_regression_tobit](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md)).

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
the values they take for linear models are listed below.

## Arguments

- `vcov`, `cluster`:

  - `lm`: `"classical"`, `"HC0"` to `"HC5"`, `"CR0"` to `"CR3"`,
    `"CR1S"`, `"bootstrap"`, `"jackknife"`.

  - `lm_robust`: `"classical"` only (the fit's own).

  - `rlm`, `lmrob`: `"classical"` only.

  - `ols`: `"classical"`, `"CR0"`; `"classical"` only without x = TRUE,
    y = TRUE.

  `"classical"` alone is the variance of the fit. See [Standard errors,
  degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  - `lm`: `"wald"`, `"boot_percentile"` (vcov bootstrap).

  - `lm_robust`, `rlm`, `lmrob`, `ols`: `"wald"` only.

- `df`:

  - `lm`, `ols`: `Inf`, a number, `"residual"`, `"clusters"` (vcov by
    clusters).

  - `lm_robust`: `Inf`, a number, `"residual"`, `"clusters"` (fit by
    clusters).

  - `rlm`: `Inf`, a number.

  - `lmrob`: `Inf`, a number, `"residual"`.

- `standardized`:

  - `lm`: `"refit"`, `"posthoc"`, `"basic"`, `"smart"`.

  - `lm_robust`, `rlm`, `lmrob`, `ols`: refused.

  `"pseudo"` is refused (`spicy_invalid_input`): it rests on the link of
  a generalized linear model. See [Standardized
  coefficients](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-standardized-coefficients)
  in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

- `exponentiate`:

  No effect, with a warning. The coefficients are differences, not
  logarithms of a ratio. In a table that also holds a logit model,
  `TRUE` applies to the logit alone.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `lm`:

    - *Coefficient*: `"beta"`, `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"`.

    - *Test of each term*: `"partial_f"`, `"partial_p"`.

    - *Effect size of each term*: `"partial_f2"`, `"partial_f2_ci"`,
      `"partial_eta2"`, `"partial_eta2_ci"`, `"partial_omega2"`,
      `"partial_omega2_ci"`.

    - *Collinearity*: `"vif"`.

  - `lm_robust`, `lmrob`, `ols`:

    - *Coefficient*: `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"`.

    - *Collinearity*: `"vif"`.

  - `rlm`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default:

  - `lm`: `"nobs"`, `"r2"`, `"adj_r2"`.

  - `lm_robust`: `"fixed_effects"` (with fixed_effects =), `"nobs"`,
    `"r2"`, `"adj_r2"`.

  - `rlm`: `"nobs"`.

  - `lmrob`: `"nobs"`, `"r2_robust"`, `"adj_r2_robust"`.

  - `ols`: `"nobs"`, `"r2"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `lm`, `ols`: `TRUE` accepted.

  - `lm_robust`, `rlm`, `lmrob`: refused.

  See [Hierarchical comparison](#sec-hierarchical-comparison).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `lm` | [`stats::lm()`](https://rdrr.io/r/stats/lm.html) | yes | \- | \- | classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife |
| `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- | classical (the fit's own) |
| `rlm` | [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) | yes | \- | \- | classical |
| `lmrob` | [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html) | yes | \- | \- | classical |
| `ols` | [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) | yes | \- | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Linear")`.

## What the table shows

**Coefficient rows.** One row per coefficient, in the unit of the
outcome. A factor, a character or a logical predictor has a header row,
its reference level and one row per other level (see
[`factor_layout`](https://amaltawfik.github.io/spicy/reference/table_regression.html#par-factor_layout)
and
[`reference_style`](https://amaltawfik.github.io/spicy/reference/table_regression.html#par-reference_style)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)).
An ordered factor under R's default contrasts shows its polynomial
trends (`.L`, `.Q`), and the note says so.

**Term tests** (`lm`). `"partial_f"` tests each term as a whole, with
its p-value in `"partial_p"`. A factor has one test, on its header row.
`partial_type` chooses between the Type II and the Type III hypothesis.
The partial effect sizes `"partial_f2"`, `"partial_eta2"` and
`"partial_omega2"`, each with an interval, are built on the same
hypothesis.

**AME.** Available for every class of the family. With a predictor that
enters linearly and without interaction, the AME equals the coefficient.
The two differ with a polynomial or an interaction, where the AME gives
one effect per variable. An ordered factor has one AME per level against
the first, beside its trends.

**Collinearity.** `"vif"` gives the variance inflation factor of each
term, whatever `vcov`. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

The B and the AME of an `lm` share the same reference distribution:

- `"classical"` and `"HC0"` to `"HC5"`: t on the residual degrees of
  freedom.

- `"CR0"` to `"CR3"`: t with Satterthwaite-corrected df, for the B by
  [`clubSandwich::coef_test()`](http://jepusto.github.io/clubSandwich/reference/coef_test.md)
  (Pustejovsky & Tipton 2018). The AME is a linear contrast of the
  coefficients whatever the formula
  ([`poly()`](https://rdrr.io/r/stats/poly.html),
  [`I()`](https://rdrr.io/r/base/AsIs.html),
  [`log()`](https://rdrr.io/r/base/Log.html),
  [`splines::ns()`](https://rdrr.io/r/splines/ns.html) and interactions
  included), tested by
  [`clubSandwich::linear_contrast()`](http://jepusto.github.io/clubSandwich/reference/linear_contrast.md)
  with its own Satterthwaite df. The df differ from one row to the next:
  `show_columns = "df"` prints them in a column.

- `"CR1S"`: t on `G - 1` df, `G` the number of clusters.

- `"bootstrap"` and `"jackknife"`: z.

`df` replaces them, for the B and the AME rows alike. `rlm` is tested by
z, `lmrob` and `ols` by t on the residual df.

`"CR1S"` is the full Stata `regress, vce(cluster)` convention: the CR1S
small-sample scaling (equal to
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html)
with `type = "HC1"`) with `t(G - 1)` inference for the coefficients and
the AME alike. Use it to reproduce Stata tables; `"CR2"` (Bell &
McCaffrey 2002, Satterthwaite df) remains the recommended modern choice.
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) take it too (see
[table_regression_iv](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md)
and
[table_regression_panel](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md)).

## Hierarchical comparison

`nested = TRUE` adds the change in \\R^2\\, the F test of the added
terms and its p-value for a sequence of `lm` or `ols` fits. Under a
robust or resampled `vcov` the test is the Wald test of the added
coefficients on that matrix. A sequence that holds an `rlm`, an `lmrob`
or an `lm_robust` fit is refused. See [Hierarchical (nested) model
comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

By default `lm` shows `c("nobs", "r2", "adj_r2")`, `ols`
`c("nobs", "r2")`, `lm_robust` `c("nobs", "r2", "adj_r2")`, `lmrob`
`c("nobs", "r2_robust", "adj_r2_robust")` and `rlm` `"nobs"` alone. The
residual scale (`"sigma"`) is given on request for every class, the
information criteria and the log-likelihood for `lm` and `ols`. Every
token of each class is on
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## Robust standard errors of estimatr

An
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
fit is a least-squares fit that carries the variance it was computed
with, estimatr's `se_type =`, and spicy never overwrites it: the table
reports it unchanged. A `vcov` request other than `"classical"` is
refused. Set the estimator through estimatr instead, with `se_type =`
(and `clusters =`). The note names it as it names those of `lm`: the
classical `se_type` is "classical (OLS)" and a cluster variance is
"cluster-robust" with its clusters. The t tests use the degrees of
freedom the fit carries (`fit$df`), which `show_columns = "df"` prints
in a column. A fit with `clusters` takes `df = "clusters"`, `G - 1` on
its own clusters.

A fit built with `fixed_effects =` discloses its absorbed fixed effects
as a `Fixed effects:` block at the top of the fit statistics: one Yes /
No row per factor, blank for the models without the concept in a mixed
table. The block is on by default (`"fixed_effects"` in
`show_fit_stats`). Two tokens are given on request: `"within_r2"`, the
R-squared of the model with the fixed effects partialed out, and
`"n_groups"`, one `Groups (<factor>)` row per absorbed factor. Named in
the call, the three are refused when no model of the table absorbs fixed
effects.

## Robust regression

[`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) and
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
fit estimators that resist outlying observations. The title names the
estimator (M-, MM- or S-estimator) and the note names its psi function,
with the efficiency and the breakdown point of an `lmrob()` fit under
its default tuning constants. The standard errors are those the fit
carries: for `lmrob()` the asymptotic covariance of the MM estimate or
the corrected covariance of Koller & Stahel (2011), as `control$cov`
names it. The tests follow the software of each class: t on the residual
df for `lmrob()`, as its
[`summary()`](https://rdrr.io/r/base/summary.html), z for `rlm()`.

The robust \\R^2\\ and adjusted \\R^2\\ of an `lmrob()` fit are those of
Renaud & Victoria-Feser (2010), read from its
[`summary()`](https://rdrr.io/r/base/summary.html). The number of
observations whose robustness weight is below the threshold of the fit,
0.1 / n by default (`"n_outliers"`), is given on request. These
estimators minimize a bounded loss, not a likelihood: no AIC, BIC,
log-likelihood or deviance is shown for them, and a column of one of
them shows a dash beside a model that has one.

The first step of `lmrob()` draws random subsamples, so fit it after
[`set.seed()`](https://rdrr.io/r/base/Random.html); spicy never refits
it. `setting = "KS2014"` is the setting robustbase recommends for
routine use. An `lmrob()` fit without standard errors, which did not
converge, is refused.

[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html)
is on
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md).

## Linear models of rms

An [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) fit has the
layout of an `lm` table and gives the numbers of the
[`lm()`](https://rdrr.io/r/stats/lm.html) of the same model. Its terms
take the spelling of [`lm()`](https://rdrr.io/r/stats/lm.html), and a
spline (`rcs()`) is grouped under a header. It has no term tests, no
`standardized` and no `"adj_r2"`.

`"CR0"` comes from
[`rms::robcov()`](https://rdrr.io/pkg/rms/man/robcov.html), which needs
the fit's `x = TRUE, y = TRUE`: without them the fit takes `"classical"`
only. The prior weights, which `robcov()` leaves out, are counted. That
sandwich has no small-sample factor, so it is requested as `"CR0"`, and
the other `CR*` tokens are refused rather than mapped. The tests stay t
on the residual df. A fit already passed through `robcov()` or
`bootcov()` keeps its variance, which the note names. If the fit is
weighted, the variance that either gave leaves the weights out, and a
warning says so. After `robcov()` without clusters the note says
"sandwich" rather than "Huber", because an `ols` fit does not record
whether `robcov()` used Huber's or Efron's method.

A sequence that holds a fit estimated with `penalty =` is rendered side
by side, without change statistics and with a warning: the partial F is
not valid for penalized estimates.

## What is refused, and why

- For `lm_robust`: every `vcov` other than `"classical"`, since the
  variance is chosen at fit time, and the term tests, `standardized` and
  `nested = TRUE`.

- For `rlm` and `lmrob`: a robust or resampled `vcov`. The available
  sandwiches describe a least-squares fit or have not been validated for
  these estimators, and the bootstrap and the jackknife refit by least
  squares.

- For `rlm` and `lmrob`: the term tests, `standardized` and
  `nested = TRUE`. M-estimation partitions no sum of squares. Compare
  the [`lm()`](https://rdrr.io/r/stats/lm.html) fits if the hierarchy
  itself is the question.

- For `ols`: every `vcov` but `"classical"` and `"CR0"`, the term tests
  and `standardized`.

- `"partial_chi2"`: the term test of an `lm` is an F.

- An [`lm()`](https://rdrr.io/r/stats/lm.html) with a matrix response,
  and [`aov()`](https://rdrr.io/r/stats/aov.html) fits.

- An [`lm()`](https://rdrr.io/r/stats/lm.html) whose response is a
  factor, which has no standard errors, and an `lm_robust()` of a factor
  whose labels are not numbers, which has no coefficients. A logical or
  0/1 response is accepted: the model is a linear probability model.

## References

Bell, R.M. & McCaffrey, D.F. (2002). Bias reduction in standard errors
for linear regression with multi-stage samples. *Survey Methodology*,
28(2), 169-181.

Koller, M. & Stahel, W.A. (2011). Sharpening Wald-type inference in
robust regression for small samples. *Computational Statistics & Data
Analysis*, 55(8), 2504-2515.
[doi:10.1016/j.csda.2011.02.014](https://doi.org/10.1016/j.csda.2011.02.014)

Pustejovsky, J.E. & Tipton, E. (2018). Small-sample methods for
cluster-robust variance estimation and hypothesis testing in fixed
effects models. *Journal of Business & Economic Statistics*, 36(4),
672-683.
[doi:10.1080/07350015.2016.1247004](https://doi.org/10.1080/07350015.2016.1247004)

Renaud, O. & Victoria-Feser, M.-P. (2010). A robust coefficient of
determination for regression. *Journal of Statistical Planning and
Inference*, 140(7), 1852-1862.
[doi:10.1016/j.jspi.2010.01.008](https://doi.org/10.1016/j.jspi.2010.01.008)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md)
for generalized linear models;
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
for one predictor and many outcomes; the [Publication-ready regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression.html),
[Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
and [Regression tables for rms
fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.html)
articles.

## Examples

``` r
fit <- lm(wellbeing_score ~ age + smoking + region, data = sochealth)
print(table_regression(fit))
#> Linear regression: wellbeing_score
#> 
#>  Variable         │    B      SE       95% CI        p   
#> ──────────────────┼──────────────────────────────────────
#>  (Intercept)      │   66.75  1.84  [63.14, 70.37]  <.001 
#>  age              │    0.04  0.03  [-0.02,  0.10]   .161 
#>  smoking:         │                                      
#>    No (ref.)      │     –     –          –          –    
#>    Yes            │   -1.68  1.12  [-3.87,  0.52]   .134 
#>  region:          │                                      
#>    Central (ref.) │     –     –          –          –    
#>    East           │    1.01  1.65  [-2.22,  4.24]   .541 
#>    North          │    1.29  1.50  [-1.66,  4.23]   .391 
#>    Other          │    1.75  1.52  [-1.23,  4.72]   .249 
#>    South          │   -0.90  1.50  [-3.84,  2.04]   .549 
#>    West           │   -0.13  1.49  [-3.06,  2.79]   .929 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                                 
#>  R²               │    0.01                              
#>  Adj. R²          │    0.00                              
#> 
#> Note. Linear regression. Rows with missing values removed: 25. Std. errors: classical (OLS). CI = confidence interval.

# The F test and the VIF of each term, one per factor.
print(table_regression(fit,
                       show_columns = c("b", "partial_f", "partial_p", "vif")))
#> Linear regression: wellbeing_score
#> 
#>  Variable         │    B           F         p (F)  VIF  
#> ──────────────────┼──────────────────────────────────────
#>  (Intercept)      │   66.75                              
#>  age              │    0.04  1.97 (1, 1167)   .161  1.01 
#>  smoking:         │          2.25 (1, 1167)   .134  1.01 
#>    No (ref.)      │     –                                
#>    Yes            │   -1.68                              
#>  region:          │          0.80 (5, 1167)   .547  1.00 
#>    Central (ref.) │     –                                
#>    East           │    1.01                              
#>    North          │    1.29                              
#>    Other          │    1.75                              
#>    South          │   -0.90                              
#>    West           │   -0.13                              
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                                 
#>  R²               │    0.01                              
#>  Adj. R²          │    0.00                              
#> 
#> Note. Linear regression. Rows with missing values removed: 25. Std. errors: classical (OLS). VIF of a term with several coefficients: generalized variance inflation factor (Fox & Monette 1992) raised to the power 1/df, where df is the number of coefficients. F = partial F statistic (Type II); VIF = variance inflation factor.

# Heteroskedasticity-robust standard errors.
print(table_regression(fit, vcov = "HC3"))
#> Linear regression: wellbeing_score
#> 
#>  Variable         │    B      SE       95% CI        p   
#> ──────────────────┼──────────────────────────────────────
#>  (Intercept)      │   66.75  1.88  [63.06, 70.44]  <.001 
#>  age              │    0.04  0.03  [-0.02,  0.10]   .159 
#>  smoking:         │                                      
#>    No (ref.)      │     –     –          –          –    
#>    Yes            │   -1.68  1.13  [-3.90,  0.54]   .139 
#>  region:          │                                      
#>    Central (ref.) │     –     –          –          –    
#>    East           │    1.01  1.70  [-2.32,  4.34]   .552 
#>    North          │    1.29  1.54  [-1.73,  4.30]   .403 
#>    Other          │    1.75  1.50  [-1.20,  4.69]   .245 
#>    South          │   -0.90  1.50  [-3.85,  2.05]   .550 
#>    West           │   -0.13  1.48  [-3.04,  2.78]   .929 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                                 
#>  R²               │    0.01                              
#>  Adj. R²          │    0.00                              
#> 
#> Note. Linear regression. Rows with missing values removed: 25. Std. errors: heteroskedasticity-robust (HC3). CI = confidence interval.

# Least squares beside an M-estimator.
if (requireNamespace("MASS", quietly = TRUE)) {
  fit_m <- MASS::rlm(wellbeing_score ~ age + smoking + region,
                     data = sochealth)
  print(table_regression(list("Least squares" = fit, "M-estimator" = fit_m)))
}
#> Regression comparison: wellbeing_score
#> 
#>                        Least squares          M-estimator      
#>                     ────────────────────  ──────────────────── 
#>  Variable         │    B      SE     p       B      SE     p   
#> ──────────────────┼────────────────────────────────────────────
#>  (Intercept)      │   66.75  1.84  <.001    67.16  1.89  <.001 
#>  age              │    0.04  0.03   .161     0.04  0.03   .173 
#>  smoking:         │                                            
#>    No (ref.)      │     –     –     –         –     –     –    
#>    Yes            │   -1.68  1.12   .134    -1.74  1.15   .130 
#>  region:          │                                            
#>    Central (ref.) │     –     –     –         –     –     –    
#>    East           │    1.01  1.65   .541     1.13  1.69   .503 
#>    North          │    1.29  1.50   .391     1.49  1.54   .332 
#>    Other          │    1.75  1.52   .249     1.54  1.55   .323 
#>    South          │   -0.90  1.50   .549    -0.77  1.54   .616 
#>    West           │   -0.13  1.49   .929    -0.26  1.53   .867 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                  1175                 
#>  R²               │    0.01                   –                
#>  Adj. R²          │    0.00                   –                
#> 
#> Note. Least squares: linear regression; M-estimator: robust linear regression (M-estimator). Estimator: Huber psi. Rows with missing values removed: 25. Std. errors: Least squares: classical (OLS), M-estimator: classical (M-estimation).
```
