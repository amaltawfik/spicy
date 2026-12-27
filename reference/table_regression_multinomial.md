# Multinomial models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the baseline-category logit models of
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) and
[`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html)
and the discrete-choice models of
[`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html). An
`mblogit` fit without random effects is the model of `multinom()`, and
its table has the same layout. A single `multinom` or `mblogit` fit sets
predictors as rows and one column group per non-reference outcome
category, so the effect of a predictor can be compared across equations
along its row. An `mlogit` fit renders per-alternative rows in two
segments: the alternative-invariant coefficients, then one section per
non-reference alternative. Under `exponentiate = TRUE` the three classes
give odds ratios against the reference outcome or alternative. The
`multinomial()` family of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) has the table
of `multinom()`; its rules are on
[table_regression_vglm](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md).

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
the values they take for multinomial models are listed below.

## Arguments

- `vcov`, `cluster`:

  - `multinom`: `"classical"`, `"HC0"`, `"CR1"`.

  - `mblogit`: `"classical"` only.

  - `mlogit`: `"classical"`, `"CR1"`.

  `cluster` has one entry per observation for `multinom` and one per
  choice situation for `mlogit`. See [Standard errors, degrees of
  freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  - `multinom`: `Inf`, a number, `"residual"`, `"clusters"` (vcov by
    clusters).

  - `mblogit`: `Inf`, a number.

  - `mlogit`: `Inf`, a number, `"clusters"` (vcov by clusters).

- `standardized`:

  Refused.

- `exponentiate`:

  `TRUE` gives OR. These are the odds ratios of each outcome against the
  reference outcome: the baseline-category logits are log-odds (Agresti
  2002; SAS prints "Odds Ratio Estimates" under its generalized-logit
  link; Stata's `mlogit, rrr` labels the same quantity a relative-risk
  ratio).

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `multinom`, `mblogit`: *Marginal effects*: `"ame"`, `"ame_se"`,
    `"ame_ci"`, `"ame_p"`.

  - `mlogit`: no other token.

  A `df` given as a number fills `"df"` where the tests are z tests. The
  AME tokens give one effect per outcome category. They are refused for
  `mlogit`: marginaleffects computes predictions but not slopes for its
  one-row-per-choice data structure.

- `show_fit_stats`:

  The rows shown by default:

  - `multinom`, `mblogit`: `"nobs"`, `"pseudo_r2_mcfadden"`, `"aic"`.

  - `mlogit`: `"nobs"`, `"aic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted. The test is the likelihood-ratio test, the convention
  of `anova.multinom()`, or a Wald test under a robust `vcov`.

- `outcome_labels`:

  For a single `multinom` or `mblogit` model, the labels of the category
  spanners: one per non-reference outcome category, unique, in model
  order. The AME-only group of the reference category, when shown, keeps
  its own name, and `FALSE` changes nothing, as there is no Outcome row
  to remove: the title names the outcome. In a stack, its panel takes an
  Outcome row by the rule of [Outcome
  row](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-outcome-row)
  in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  the label once, across its columns.

- `model_labels`:

  Refused for a single multinomial model: its column groups are outcome
  categories, relabeled by `outcome_labels`.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `multinom` | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) | per outcome | OR | per-outcome blocks | classical, HC0, CR1 |
| `mblogit` | [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html) | per outcome | OR | per-outcome blocks | classical |
| `mlogit` | [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) | no | OR | per-alternative rows | classical, CR1 |

AME: whether the average-marginal-effects columns are available;
`per outcome` is one effect per outcome category. Exponentiate: what
`exponentiate = TRUE` gives. Blocks: how the class lays out its
coefficient rows. vcov: the values of `vcov` the class accepts. The same
rows are returned by
`subset(table_regression_models(), family == "Multinomial")`.

## What the table shows

**A single `multinom` or `mblogit` model.** Predictors as rows, one
column group per non-reference outcome category (spanner = category
name). The note `Reference outcome: <level>.` names the base category
(Stata's "base outcome" line), and `outcome_labels` relabels the
spanners (e.g. `"Student vs Employed"`). The fit statistics print once,
under the first group. When per-category AMEs are requested, the
reference category appears as a last, AME-only group: its coefficient
cells are empty, since the reference has no equation, and its AMEs
complete the zero sum across categories. The default `show_columns`
compacts to B, SE and p as for several models; request atomic tokens to
restore the intervals.

**Several of these models, or `nested = TRUE`.** One row per (category,
predictor) pair: categories within models would need two spanner levels.
`tidy()` and `output = "long"` always return the long form
(`"<category>: <term>"` rows), whatever the display;
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
and `output = "data.frame"` follow the displayed table (one column set
per category), as they do for every other layout.

**An `mlogit` model.** Two segments, the presentation of Stata's
`asclogit`. The `Alternative-invariant` section holds the coefficients
of the alternative attributes, one row each, shared across alternatives.
Then one section per non-reference alternative collects its intercept
and its case-specific coefficients, each against the reference that the
note names (`Reference alternative: <level>.`). The `n` row counts
choice situations, not the rows of the long-format data.

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

The coefficients are tested by Wald z. For `multinom`, `"HC0"` is the
sandwich of the scores of the observations, without a small-sample
factor. Cluster-robust `"CR1"` comes from
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html):
the CR0 sandwich scaled by \\G/(G-1)\\, `G` the number of clusters. For
`multinom` both need sandwich \>= 3.1-2, which added its `estfun()`
method, and the AME columns follow them. Under `"HC0"` and `"CR1"`, a
nested hierarchy is tested by the Wald chi-square of the added
coefficients on the robust matrix.

## Fit statistics

A `multinom` or an `mblogit` fit defaults to
`c("nobs", "pseudo_r2_mcfadden", "aic")`, an `mlogit` fit to
`c("nobs", "aic")`, its `n` counting choice situations. See [R-squared
of glm and categorical
models](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-r-squared-of-glm-and-categorical-models)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## What is refused, and why

- `"HC1"` to `"HC5"` for `multinom`: HC1 scales HC0 by a factor defined
  for a model with one equation, and the others correct each residual by
  its leverage, which is not defined for a model with several linear
  predictors.

- `HC*` for `mlogit`:
  [`sandwich::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html)
  computes a result for it but mis-scales the meat for its per-chooser
  score structure.

- `"CR0"`, `"CR2"`, `"CR3"`, `"bootstrap"` and `"jackknife"`: `"CR1"` is
  the one cluster-robust estimator of `multinom` and `mlogit`.

- Every `vcov` other than `"classical"` for `mblogit`, for which
  sandwich has no estimating functions.
  [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) fits
  the same model and takes `"HC0"` and `"CR1"`.

- An `mblogit()` fit with random effects or with an estimated dispersion
  (`dispersion =`), and the conditional logit models of
  [`mclogit::mclogit()`](https://melff.github.io/mclogit/reference/mclogit.html).

- The AME columns for `mlogit` (see [`show_columns`](#par-show_columns)
  above).

- `model_labels` for a single `multinom` or `mblogit` model,
  `ci_method = "profile"` and `standardized`.

## References

Agresti, A. (2002). *Categorical data analysis* (2nd ed.). Wiley.
[doi:10.1002/0471249688](https://doi.org/10.1002/0471249688)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families; the
[Multinomial regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-multinomial.html)
article.

## Examples

``` r
if (requireNamespace("nnet", quietly = TRUE)) {
  fit <- nnet::multinom(employment_status ~ age + sex,
                        data = sochealth, trace = FALSE)
  print(table_regression(fit, exponentiate = TRUE))
}
#> Multinomial logistic regression: employment_status
#> 
#>                          Student            Unemployed          Inactive      
#>                    ────────────────────  ─────────────────  ───────────────── 
#>  Variable        │   OR      SE     p     OR    SE     p     OR    SE     p   
#> ─────────────────┼────────────────────────────────────────────────────────────
#>  (Intercept)     │    0.30  0.10  <.001  0.25  0.08  <.001  0.13  0.05  <.001 
#>  age             │    0.99  0.01   .091  1.00  0.01   .453  1.00  0.01   .731 
#>  sex:            │                                                            
#>    Female (ref.) │     –     –     –      –     –     –      –     –     –    
#>    Male          │    1.12  0.20   .545  1.24  0.21   .197  1.15  0.23   .465 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1200                                                       
#>  R² (McFadden)   │    0.00                                                    
#>  AIC             │ 2540.1                                                     
#> 
#> Note. Multinomial logistic regression. Coefficients exponentiated and displayed as OR; SE on the OR scale (delta method). The (Intercept) row estimates the baseline odds. Reference outcome: Employed. Std. errors: classical (Fisher information). AIC = Akaike information criterion.
```
