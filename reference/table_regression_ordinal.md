# Ordinal models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the cumulative-link models of
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) and
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html), and the
cumulative-link mixed models of
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html). The
predictor coefficients fill the rows, as proportional odds ratios under
`exponentiate = TRUE` with the logit link. The cut-points follow them as
a `Thresholds` block of rows, and the partial-proportional-odds terms of
a `clm` fit as a `Non-proportional effects` block. A `clmm` fit adds the
`Random effects` block of the mixed models, described in
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md),
as does
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
with `family = glmmTMB::ordinal()`, which follows the rules of this page
for its thresholds. The ordinal fits of
[`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) and
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) take the same
`Thresholds` block; the other arguments of an `lrm` fit are on
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md).
The ordinal families of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) have the same
table; their rules are on
[table_regression_vglm](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md).

## Usage

    table_regression(
      models,
      show_thresholds = TRUE,
      show_components = TRUE,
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

The other arguments are documented in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the values they take for ordinal models are listed below.

## Arguments

- `show_thresholds`:

  Logical. `TRUE` (default) displays the cut-points as a `Thresholds`
  block of rows below the predictors, carrying B, SE, CI and p like the
  predictor rows. `FALSE` collapses them to a one-line note instead.
  Thresholds are reported on the log-odds (B) scale and are never
  exponentiated. They follow the `polr` convention, link(P(Y \<= j)) =
  threshold - linear predictor: an
  [`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) fit, which models
  P(Y \>= j), shows its intercepts with the sign reversed, named `"3|4"`
  (displayed `"3 | 4"`) rather than `"y>=4"`. The rows are shown only
  when a coefficient column (`"b"` or `"beta"`) is in `show_columns`;
  otherwise the cut-points go to the note. Applies to `polr`, `clm`,
  `clmm`, `svyolr`, `glmmTMB` with the ordinal family, and
  [`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) with more than two
  outcome levels.

- `show_components`:

  Logical. `TRUE` (default) displays the `scale = ~` effects of a `clm`
  fit as a `Scale effects` block: the covariate effects on the log
  standard deviation of the latent response. They are never
  exponentiated: their exponential is a ratio of latent standard
  deviations, not an odds ratio. `FALSE` omits the block. The argument
  also governs the zero-inflation and hurdle blocks of the count models
  ([table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md)).

The arguments shared with other classes take these values for ordinal
models:

- `vcov`, `cluster`:

  - `polr`: `"classical"`, `"HC0"`, `"CR0"`, `"CR1"`.

  - `clm`: `"classical"`, `"HC0"`, `"CR0"`, `"CR1"`; `"classical"` only
    for the Aranda-Ordaz and log-gamma links.

  - `clmm`: `"classical"` only.

  See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  - `polr`, `clm`: `"wald"`, `"profile"`.

  - `clmm`: `"wald"` only.

  `"profile"` profiles the likelihood of the predictor coefficients, as
  `confint.polr()` and `confint.clm()` do. The thresholds, and the
  non-proportional and scale effects of a `clm` fit, stay Wald, as the
  note says. Only the bounds change: the estimate, SE, statistic and
  p-value remain Wald. A robust `vcov` takes precedence: its Wald
  intervals are used, with a warning. So are those of a `clm` with an
  Aranda-Ordaz or log-gamma link, which `confint.clm()` does not
  profile.

- `df`:

  - `polr`, `clm`: `Inf`, a number, `"residual"`, `"clusters"` (vcov by
    clusters).

  - `clmm`: `Inf`, a number.

- `standardized`:

  Refused. An ordinal outcome has no scale to standardize.

- `exponentiate`:

  `TRUE` gives OR (logit). Under the cloglog link, the displayed `HR` is
  `exp(-B)`, not `exp(B)`: the cumulative parametrization
  `cloglog P(Y <= j) = zeta_j - xB` places the hazard of the grouped
  event on `-B`, so `exp(B)` would be the reciprocal of the hazard
  ratio. The CI endpoints are negated and swapped accordingly, and the
  note states the convention. On a row of `nominal =`, `exp(-B)` is the
  ratio of the cumulative hazards up to the cut-point of the row. Other
  links (probit, cauchit, loglog, Aranda-Ordaz, log-gamma) refuse it. A
  `clmm` fit with the cloglog link and a single random intercept refuses
  it too: on the current `ordinal`, `clmm()` fits such a model with the
  loglog link, and the reverse.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `polr`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `clm`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Collinearity*: `"vif"`.

  - `clmm`: *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests. The
  AME tokens give one effect per category, for an ordinal
  [`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) too.

- `show_fit_stats`:

  The rows shown by default:

  - `polr`, `clm`: `"nobs"`, `"pseudo_r2_mcfadden"`, `"aic"`.

  - `clmm`: `"nobs"`, `"n_groups"`, `"aic"`, `"bic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `polr`, `clm`: `TRUE` accepted.

  - `clmm`: refused.

The values for `glmmTMB` fits with the ordinal family are on
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `polr` | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) | per category | OR (logit) | Thresholds | classical, HC0, CR0, CR1 |
| `clm` | [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | per category | OR (logit) | Thresholds; Non-proportional effects (nominal =); Scale effects (scale =) | classical, HC0, CR0, CR1 (classical only for the Aranda-Ordaz and log-gamma links) |
| `clmm` | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) | no | OR (logit) | Thresholds; Random effects | classical |

AME: whether the average-marginal-effects columns are available;
`per category` is the marginal effect on each probability \\P(Y = k)\\.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Ordinal")`.

## What the table shows

**Coefficient rows.** One row per predictor coefficient, on the log-odds
scale under the logit link. Under `exponentiate = TRUE` they are
proportional odds ratios (logit), or hazard ratios of the grouped event
under the cloglog link (see [`exponentiate`](#par-exponentiate) below).

**Thresholds.** The cut-points render as a `Thresholds` block, with B,
SE, CI and p like the predictor rows (`show_thresholds`). They are
reported on the log-odds scale and never exponentiated.

**Link parameter.** A `clm` with an Aranda-Ordaz or log-gamma link
estimates the parameter \\\lambda\\ of the link with the coefficients.
The note gives it, with its standard error. The AME and its standard
error count it too.

**Non-proportional effects.** The terms of a `clm` fit given in
`nominal =` render as a `Non-proportional effects` block, one
coefficient per cut-point. The title says partial proportional odds, or
non-proportional odds when every effect is in the block. The model reads
`logit P(Y <= j) = theta_j - x'beta - u'gamma_j`, with `u` the terms of
`nominal =`. The rows give `gamma_j`, the opposite of the nominal
coefficients of [`summary()`](https://rdrr.io/r/base/summary.html) and
[`coef()`](https://rdrr.io/r/stats/coef.html): like a positive
coefficient of the other predictors, a positive `gamma_j` makes the
categories above threshold `j` more likely. With
`threshold = "symmetric"`, `"symmetric2"` or `"equidistant"`, the rows
are the opposite of the effects on the threshold parameters: a positive
one lowers a threshold or narrows a spacing. The covariate effects of
`scale =` render as a `Scale effects` block (`show_components`).

**AME.** Per category: the marginal effect of the predictor on each
\\P(Y = k)\\, for `polr` and `clm` fits, an ordinal
[`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) and the ordinal
families of [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html).

**Fit statistics.** By default, `n`, McFadden's pseudo-R-squared and
`AIC`. See [R-squared of glm and categorical
models](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-r-squared-of-glm-and-categorical-models)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Standard errors, degrees of freedom and intervals

The coefficients and thresholds are tested by Wald z. The standard
errors of a `polr` fit come from the second derivatives of its
log-likelihood in closed form, as in `clm()`, and do not depend on the
units of the predictors. Those of
[`summary()`](https://rdrr.io/r/base/summary.html) do: they are wrong
for a predictor that takes large values, such as an income in francs.

`"HC0"` is the sandwich of the scores of the observations, without a
small-sample factor. `"CR0"` is the same sandwich with the scores summed
by cluster, and `"CR1"` scales it by \\G/(G-1)\\, `G` the number of
clusters. The thresholds take their uncertainty from the same matrix, as
do the scale and non-proportional rows of a `clm`. A `clm` with an
Aranda-Ordaz or log-gamma link, whose parameter is estimated with the
coefficients, takes `"classical"` only.

Hierarchical comparison (`nested = TRUE`). Nested `polr` or `clm` fits
are compared by likelihood-ratio test, `c("lrt_change", "p_change")`;
under `"HC0"`, `"CR0"` and `"CR1"` the change test is the Wald
chi-square of the added coefficients on the robust matrix. See
[Hierarchical (nested) model
comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

`polr`, `clm` and an ordinal
[`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) default to
`c("nobs", "pseudo_r2_mcfadden", "aic")`. `"nobs"` and the BIC follow
the engine's [`stats::nobs()`](https://rdrr.io/r/stats/nobs.html), which
for a weighted `polr` or `clm` fit is the sum of the weights. The
deviance R-squared is refused for ordinal models, where it equals
McFadden's. Cumulative-link mixed models show the fit statistics of the
mixed models (n, groups, AIC, BIC), without an R-squared; see
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md).

## Cumulative-link mixed models

[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) fits, and
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
fits with `family = glmmTMB::ordinal()`, keep the `Thresholds` block and
add the `Random effects` block described in
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md).
Their inference is Wald only: the AME columns, a robust `vcov`,
`ci_method = "profile"` and `standardized` are refused, as is
`nested = TRUE` for `clmm`. The random-effects likelihood-ratio test of
the note refits its null model with the link actually fitted.

## What is refused, and why

- `"HC1"` to `"HC5"`, `"CR2"` and `"CR3"`: HC1 scales HC0 by a factor
  defined for a model with one equation, and the others correct each
  residual by its leverage, which is not defined for a model with
  several linear predictors.

- `"CR1S"`, the scaling of a linear regression, `"bootstrap"` and
  `"jackknife"`.

- A robust `vcov` for the cumulative-link mixed models.

- `exponentiate = TRUE` under a link whose exponential is not a ratio,
  and in the cloglog cases above.

- `standardized`, for every class of this family.

- For the cumulative-link mixed models, the AME,
  `ci_method = "profile"`, and `nested = TRUE` for `clmm`.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md)
for the random-effects rows of `clmm` and of the ordinal family of
`glmmTMB`;
[table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md)
for [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html);
the [Ordinal regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.html)
article.

## Examples

``` r
if (requireNamespace("MASS", quietly = TRUE)) {
  fit <- MASS::polr(Sat ~ Infl + Type, weights = Freq,
                    data = MASS::housing, Hess = TRUE)
  print(table_regression(fit, exponentiate = TRUE))

  # Cut-points in the note instead of a block of rows.
  print(table_regression(fit, show_thresholds = FALSE))
}
#> Cumulative logit regression (proportional odds): Sat
#> 
#>  Variable        │   OR      SE       95% CI        p   
#> ─────────────────┼──────────────────────────────────────
#>  Infl:           │                                      
#>    Low (ref.)    │     –     –          –          –    
#>    Medium        │    1.73  0.18  [ 1.41,  2.12]  <.001 
#>    High          │    3.45  0.43  [ 2.69,  4.41]  <.001 
#>  Type:           │                                      
#>    Tower (ref.)  │     –     –          –          –    
#>    Apartment     │    0.59  0.07  [ 0.47,  0.75]  <.001 
#>    Atrium        │    0.75  0.11  [ 0.55,  1.01]   .059 
#>    Terrace       │    0.36  0.05  [ 0.27,  0.49]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Thresholds:     │                                      
#>    Low | Medium  │   -0.67  0.12  [-0.90, -0.45]  <.001 
#>    Medium | High │    0.51  0.12  [ 0.28,  0.73]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1681                                 
#>  R² (McFadden)   │    0.04                              
#>  AIC             │ 3507.5                               
#> 
#> Note. Cumulative logit regression (proportional odds). Weights: Freq. Coefficients exponentiated and displayed as OR; SE on the OR scale (delta method); CI bounds exponentiated (asymmetric). Std. errors: classical (Fisher information). Thresholds: latent-scale category cut-points (log-odds scale, not exponentiated). CI = confidence interval; AIC = Akaike information criterion.
#> Cumulative logit regression (proportional odds): Sat
#> 
#>  Variable       │    B      SE       95% CI        p   
#> ────────────────┼──────────────────────────────────────
#>  Infl:          │                                      
#>    Low (ref.)   │     –     –          –          –    
#>    Medium       │    0.55  0.10  [ 0.34,  0.75]  <.001 
#>    High         │    1.24  0.13  [ 0.99,  1.48]  <.001 
#>  Type:          │                                      
#>    Tower (ref.) │     –     –          –          –    
#>    Apartment    │   -0.52  0.12  [-0.75, -0.29]  <.001 
#>    Atrium       │   -0.29  0.15  [-0.59,  0.01]   .059 
#>    Terrace      │   -1.01  0.15  [-1.31, -0.72]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n              │ 1681                                 
#>  R² (McFadden)  │    0.04                              
#>  AIC            │ 3507.5                               
#> 
#> Note. Cumulative logit regression (proportional odds). Weights: Freq. Thresholds: Low|Medium = -0.67, Medium|High = 0.51. Std. errors: classical (Fisher information). CI = confidence interval; AIC = Akaike information criterion.
```
