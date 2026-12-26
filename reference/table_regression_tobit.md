# Tobit and sample-selection models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the censored regressions of
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) and the
sample-selection models of
[`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
`heckit()` and `treatReg()`. A tobit has one row per coefficient. A
selection model shows its two equations as column groups, `Outcome` then
`Selection`, and the parameters of its errors in an `Error terms` block.
The `tobit()` family of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) is on
[table_regression_vglm](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md).

## Usage

    table_regression(
      models,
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
the values they take for these models are listed below.

## Arguments

- `show_components`:

  `FALSE` omits the `Error terms` block of a selection model.

- `vcov`, `cluster`:

  - `tobit`: `"classical"`, `"CR1"`.

  - `selection`: `"classical"` only.

  The variances of a `tobit` are those of a `survreg`. See [Standard
  errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  - `tobit`: `Inf`, a number, `"clusters"` (vcov by clusters).

  - `selection`: `Inf`, a number, `"residual"`.

  The error terms of a selection model keep their own test.

- `standardized`:

  Refused.

- `exponentiate`:

  No effect, with a warning.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `tobit`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `selection`:

    - *Coefficient*: `"df"`.

    - *Collinearity*: `"vif"` (maximum likelihood).

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default:

  - `tobit`: `"nobs"`, `"sigma"` (Gaussian), `"aic"`.

  - `selection`: `"nobs"`, `"aic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `tobit`: `TRUE` accepted.

  - `selection`: `TRUE` accepted (maximum likelihood).

  The test is the likelihood-ratio test, or a Wald test for `tobit`
  under `vcov = "CR1"`.

- `keep`, `drop`:

  The error terms are matched by their names in
  [`coef()`](https://rdrr.io/r/stats/coef.html): `"sigma"`, `"rho"`,
  `"invMillsRatio"`. In column groups the terms are matched without a
  prefix (`"educ"`), in rows with it (`"outcome: educ"`).

- `outcome_labels`:

  For a single selection model, the labels of its two equation groups,
  in their order (outcome, selection). Beside a model of another class,
  a selection model gives its label to its outcome group; its selection
  group shows the selection variable, named as any outcome by `labels`.

- `model_labels`:

  Refused for a single selection model: its column groups are equations,
  relabeled by `outcome_labels`.

- `labels`:

  A selection model is keyed on the term labels of its two equations
  (`"city"` for the header of a factor) and on its coefficient names
  (`"cityyes"`). Its interactions keep their coefficient names.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- | classical, CR1 |
| `selection` | [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html) | no | \- | Error terms | classical |

AME: whether the average-marginal-effects columns are available, and
what they estimate. Exponentiate: what `exponentiate = TRUE` gives.
Blocks: the labeled blocks of rows the class adds below its
coefficients. vcov: the values of `vcov` the class accepts. The same
rows are returned by
`subset(table_regression_models(), family == "Tobit, selection")`.

## What the table shows

**A `tobit` model.** One row per coefficient, with the standard errors
of the `vcov` requested. The note names the estimator. The AME is
computed on the latent (uncensored) outcome, whose mean is the linear
predictor, and the note says so.

`"partial_chi2"` gives the likelihood-ratio chi-square of each of its
terms, on request.

**A single selection model.** Its two equations are column groups,
`Outcome` then `Selection`, in the language of the table. A factor or a
logical predictor has a header, its levels and a reference row. The
`Error terms` block follows, then n and AIC, under the first group.

**A selection model beside a model of another class.** It keeps its two
groups, headed `<model>: Outcome` and `<model>: Selection`
(`Heckman: Outcome`), and its rows align by term with the other models
(an [`lm()`](https://rdrr.io/r/stats/lm.html) and the outcome equation
share the row of `educ`). Its `Error terms`, n and AIC sit under its
first group.

**A table of selection models only, or `nested = TRUE`.** Each variable
has its `selection` and `outcome` rows.

**Error terms.** \\\sigma\\ and \\\rho\\ for a maximum-likelihood fit
(\\\rho\\ alone for a binary outcome), the inverse Mills ratio
\\\lambda\\ followed by \\\sigma\\ and \\\rho\\ without standard errors
for a two-step fit.

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

**[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html).** A `tobit`
fit is a `survreg` model, and takes the same estimator: `"CR1"` from
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html),
the CR0 sandwich scaled by \\G/(G-1)\\, `G` the number of clusters.
Under `"CR1"`, a nested hierarchy is tested by the Wald chi-square of
the added coefficients on the robust matrix. The tests are z.

**Selection models.** Tests and intervals use the t distribution with
the residual df that [`summary()`](https://rdrr.io/r/base/summary.html)
uses. The note names the standard errors, "classical (Fisher
information)" for a maximum-likelihood fit and "classical (two-step)"
for a two-step fit, and the number of cases with an observed outcome.

## Fit statistics

`tobit` defaults to `c("nobs", "aic")`, with the scale `"sigma"` after
`n` for a Gaussian fit, and `selection` to `c("nobs", "aic")`. A
two-step fit has no likelihood and shows n alone.

## What is refused, and why

- For `tobit`: `HC*` and the `CR*` tokens other than `"CR1"`.

- For `tobit`: the RMST and risk-difference columns of `survreg`. A
  tobit models a censored response, not a time to event.

- For a selection model: every `vcov` other than `"classical"`, and the
  AME columns.

- `nested = TRUE` for a two-step fit, which has no likelihood, and for a
  selection model with a model of another class.

- A tobit-5 (switching regression) fit.

- `standardized`, `"partial_f"`, and for a selection model
  `"partial_chi2"`.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_survival](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md)
for `survreg`; the [Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
and [Additive, beta and selection regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
articles.
