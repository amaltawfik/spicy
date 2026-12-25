# Beta regression in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the beta regressions of
[`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
for an outcome between 0 and 1. The coefficients of the mean fill the
rows, on the scale of the mean link. A model of the precision
(`y ~ x | z`) follows them as a `Precision` block.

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
the values they take for beta regressions are listed below.

## Arguments

- `show_components`:

  `FALSE` omits the `Precision` block.

- `vcov`, `cluster`:

  `"classical"`, `"CR1"`. See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  `Inf`, a number, `"clusters"` (vcov by clusters).

- `standardized`:

  Refused.

- `exponentiate`:

  `TRUE` gives OR (mean link). OR is that of the logit mean link; the
  log link gives exp(B). The `Precision` block stays on the scale of its
  link. The probit and cloglog links are refused: their exponential is
  no ratio for a beta model.

- `show_columns`:

  `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and `"p_adj"`, and beyond them:

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

  - *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"phi"` (constant precision),
  `"aic"`. The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted. The test is the likelihood-ratio test, or a Wald test
  under `vcov = "CR1"`.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `betareg` | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) | yes | OR (mean link) | Precision (y ~ x \| z) | classical, CR1 |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same row is returned by
`subset(table_regression_models(), family == "Beta regression")`.

## What the table shows

**Coefficient rows.** One row per coefficient of the mean.

**Precision.** A constant precision is the `phi` row of the fit
statistics. The coefficients of a precision model are the rows of a
`Precision` block, on the scale of its link (log by default), and the
note names the scale.

**AME.** On the scale of the outcome: a change in the expected
proportion.

## Standard errors, degrees of freedom and intervals

The coefficients are tested by Wald z. `"CR1"` comes from
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html):
the CR0 sandwich scaled by \\G/(G-1)\\, `G` the number of clusters.
Under `"CR1"`, a nested hierarchy is tested by the Wald chi-square of
the added coefficients on the robust matrix.

## Fit statistics

By default the table shows `c("nobs", "aic")`, with `"phi"` after `n`
when the precision is constant. `"pseudo_r2_ferrari"`, the
pseudo-R-squared [`summary()`](https://rdrr.io/r/base/summary.html)
reports (Ferrari & Cribari-Neto 2004), is given on request. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## What is refused, and why

- `HC*`, and the `CR*` tokens other than `"CR1"`, rather than mapped to
  it.

- `df = "residual"`, `"partial_f"`, `"partial_chi2"` and `standardized`.

## References

Ferrari, S. & Cribari-Neto, F. (2004). Beta regression for modelling
rates and proportions. *Journal of Applied Statistics*, 31(7), 799-815.
[doi:10.1080/0266476042000214501](https://doi.org/10.1080/0266476042000214501)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md)
for the `beta_family()` of `glmmTMB`; the [Additive, beta and selection
regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
article.
