# Instrumental-variable models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the two-stage least-squares fits of
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html),
and the two-stage M- and MM-estimators of
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html).
The coefficients of the structural equation fill the rows, tested by t.
An `ivreg` fit takes the robust variances of `vcov`. An `iv_robust` fit
carries the variance it was computed with, and the table reports it
unchanged.

The instrumental-variable fits of
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
and [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) are on
[table_regression_panel](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md),
with the other fits of their class.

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
the values they take for instrumental-variable models are listed below.

## Arguments

- `vcov`, `cluster`:

  - `ivreg`: `"classical"`, `"HC0"` to `"HC5"`, `"CR0"` to `"CR3"`,
    `"CR1S"`; no HC2-HC5 for an AER::ivreg fit.

  - `rivreg`: `"classical"` only.

  - `iv_robust`: `"classical"` only (the fit's own).

  See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  - `ivreg`: `Inf`, a number, `"residual"`, `"clusters"` (vcov by
    clusters).

  - `rivreg`: `Inf`, a number, `"residual"`.

  - `iv_robust`: `Inf`, a number, `"residual"`, `"clusters"` (fit by
    clusters).

  `"clusters"` is `G - 1`, for `iv_robust` on the clusters of the fit.

- `standardized`:

  Refused.

- `exponentiate`:

  No effect, with a warning.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - *Coefficient*: `"df"`.

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
    `"ame_df"`.

  - *Collinearity*: `"vif"`.

- `show_fit_stats`:

  The rows shown by default:

  - `ivreg`, `rivreg`: `"nobs"`.

  - `iv_robust`: `"fixed_effects"` (with fixed_effects =), `"nobs"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  An `iv_robust` fit with `fixed_effects =` has the `"fixed_effects"`,
  `"within_r2"` and `"n_groups"` tokens. See [Fit
  statistics](#sec-fit-statistics).

- `nested`:

  Refused. See [What is refused, and why](#sec-what-is-refused-and-why).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `ivreg` | [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html), [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- | classical, HC0-HC5, CR0-CR3, CR1S (no HC2-HC5 for an AER::ivreg fit) |
| `rivreg` | `ivreg::ivreg(method = "M")`, `ivreg::ivreg(method = "MM")` | yes | \- | \- | classical |
| `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- | classical (the fit's own) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Instrumental variables")`.

## What the table shows

**Coefficient rows.** One row per coefficient, with the standard errors
an `iv_robust` fit carries or, for `ivreg`, those of the `vcov`
requested. The note names the estimator.

**[`ivreg::ivreg`](https://zeileis.github.io/ivreg/reference/ivreg.html)
and [`AER::ivreg`](https://rdrr.io/pkg/AER/man/ivreg.html).** The two
functions give the same estimates and a fit of the same class. The table
reads the package from the fit, and does not depend on which of the two
was loaded last. They part on a model with an `offset`, which AER leaves
out of its residuals: the classical standard errors are those of the
[`summary()`](https://rdrr.io/r/base/summary.html) of each. The robust
ones count the offset for both. With `method = "M"` or `"MM"`,
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
fits both stages by a robust regression (class `rivreg`), which the
title names. A formula without instruments is an ordinary regression,
and has the title of one. The diagnostic tests of
[`summary()`](https://rdrr.io/r/base/summary.html) (weak instruments,
Wu-Hausman, Sargan) are not in the table.

**Fixed effects.** An `iv_robust` fit built with `fixed_effects =`
discloses its absorbed fixed effects as a `Fixed effects:` block at the
top of the fit statistics: one Yes / No row per factor, blank for the
models without the concept in a mixed table. The block is on by default
(`"fixed_effects"` in `show_fit_stats`).

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

**[`ivreg::ivreg`](https://zeileis.github.io/ivreg/reference/ivreg.html),
[`AER::ivreg`](https://rdrr.io/pkg/AER/man/ivreg.html).** The sandwiches
of an `lm`: `"HC0"` and `"HC1"` from
[`sandwich::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html),
and with `cluster`, `"CR0"`-`"CR3"` from
[`clubSandwich::vcovCR()`](http://jepusto.github.io/clubSandwich/reference/vcovCR.md)
with Satterthwaite degrees of freedom, and `"CR1S"` with `t(G - 1)`. All
match
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
on the same model (`"CR1S"` its `se_type = "stata"`). A fit of
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
also takes `"HC2"` to `"HC5"`, with the leverage of the second stage:
`"HC2"` and `"HC3"` are those of `iv_robust()`.

`df` of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
sets the reference distribution of the tests. `df = Inf` gives the z
tests of Stata's `ivregress`, but not its standard errors: Stata's
variance has no small-sample factor, so they are those of `ivreg()`
times \\\sqrt{(N-k)/N}\\.

**`ivreg::ivreg(method = "M")`, `"MM"`.** The standard errors, the
residual degrees of freedom and the t tests of
[`summary()`](https://rdrr.io/r/base/summary.html), on a scale estimated
by the median absolute residual. No sandwich is available (see [What is
refused, and why](#sec-what-is-refused-and-why)).

**[`estimatr::iv_robust`](https://declaredesign.org/r/estimatr/reference/iv_robust.html).**
The fit carries the variance it was computed with, estimatr's
`se_type =`, and spicy never overwrites it. A `vcov` request other than
`"classical"` is refused; set the estimator through estimatr instead,
with `se_type =` (and `clusters =`). The note names it as it names those
of `lm`: the classical `se_type` is "classical (2SLS)" and a cluster
variance is "cluster-robust" with its clusters. The t tests use the
degrees of freedom the fit carries (`fit$df`), which
`show_columns = "df"` prints in a column.

## Fit statistics

`ivreg` defaults to `"nobs"` and `iv_robust` to `"nobs"`: the 2SLS
R-squared is not the classical one. Asked for, it is the R-squared of
`ivreg()`, on the structural residuals. `"sigma"` gives the residual
standard error on request, a robust scale for the M- and MM-estimators.

For an `iv_robust` fit with `fixed_effects =`, `"fixed_effects"` is on
by default, and two tokens are given on request: `"within_r2"`, the
R-squared of the model with the fixed effects partialed out, and
`"n_groups"`, one `Groups (<factor>)` row per absorbed factor. Named in
the call, the three are refused when no model of the table absorbs fixed
effects.

## What is refused, and why

- `"HC2"`-`"HC5"` for
  [`AER::ivreg`](https://rdrr.io/pkg/AER/man/ivreg.html): they weight
  each residual by a leverage, which two-stage least squares does not
  define uniquely.
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
  and
  [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  take it from the second stage,
  [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) from both
  (standard errors 0.1 to 6 percent apart on two examples). Refit with
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html).

- `"bootstrap"` and `"jackknife"` for `ivreg`: they refit an
  [`lm()`](https://rdrr.io/r/stats/lm.html).

- Every `vcov` other than `"classical"` for the M- and MM-estimators:
  the scores of the sandwich leave out the robustness weights of the
  fit.

- Every `vcov` other than `"classical"` for `iv_robust`: the variance is
  chosen at fit time (see [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals)).

- The term tests (`"partial_f"`, `"partial_chi2"`), `standardized` and
  `nested = TRUE`.

- An `iv_robust()` of a factor whose labels are not numbers: `estimatr`
  estimates no coefficient from it.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families; the
[Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
article.
