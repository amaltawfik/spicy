# Additive models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the generalized additive models of
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
[`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html). A `bam` fit is
read as a `gam` fit and follows the same rules. The parametric
coefficients fill the rows, and the smooth terms follow them as a
`Smooth terms (edf)` block.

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
the values they take for additive models are listed below.

## Arguments

- `vcov`, `cluster`:

  `"classical"`, `"CR0"`, `"CR1"`; `"classical"` only for an mgcv
  extended family other than nb. `"classical"` is the Bayesian posterior
  covariance mgcv reports. See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  `Inf`, a number, `"residual"`, `"clusters"` (vcov by clusters).
  `"residual"` is `n` less the effective degrees of freedom. The rows of
  the smooth terms keep their own test.

- `standardized`:

  Refused.

- `exponentiate`:

  `TRUE` gives OR / IRR (link).

- `show_columns`:

  `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and `"p_adj"`, and beyond them:

  - *Coefficient*: `"df"` (estimated dispersion).

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
    `"ame_df"` (estimated dispersion).

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"theta"` (nb()), `"phi"`
  (betar()), `"pseudo_r2_tjur"` (binomial logit, binary outcome),
  `"pseudo_r2_mcfadden"` (binomial, Poisson, negative binomial),
  `"r2_deviance"` (Gaussian, Gamma, Tweedie), `"aic"` (not quasi). The
  other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted (change rows empty when the effective df grow by less
  than 1). The test is the likelihood-ratio test, or a Wald test under a
  robust `vcov`. The note says that the likelihood-ratio test is
  approximate, on the difference in effective degrees of freedom.

- `keep`, `drop`:

  The smooth terms are predictors and are not exempt: they match by
  their mgcv label (`"s(age)"`, `"te(bmi,ped)"`), and `drop = "^s\\("`
  removes the `Smooth terms` block with its note.

- `p_adjust`:

  The tests of the smooth terms join the family of the coefficients.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `gam` | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) | yes | OR / IRR (link) | Smooth terms | classical, CR0, CR1 (classical only for an mgcv extended family other than nb) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
labeled blocks of rows the class adds below its coefficients. vcov: the
values of `vcov` the class accepts. The same row is returned by
`subset(table_regression_models(), family == "Additive")`.

## What the table shows

**Coefficient rows.** One row per parametric coefficient.

**Smooth terms.** They form a `Smooth terms (edf)` block below the
parametric coefficients, one row per term, labeled as `summary.gam()`
labels it (`s(age)`, `te(bmi,ped)`, `s(age):sexF`). The B column carries
the effective degrees of freedom and the p column the p-value of mgcv's
approximate test of the term. The SE, CI and statistic cells are dashed:
an edf has no standard error, and the chi-square or F of the test has no
place under a t or z header. `exponentiate` leaves the edf as it is, and
no star marks it. Under a robust `vcov` the p-value is dashed too, since
mgcv's test rests on its own covariance matrix, and the note says so.
`tidy()` and `output = "long"` carry the rows with
`estimate_type = "edf"`, the reference df in `df` and the test in
`statistic` and `p.value`.

**AME.** The AME columns give one effect for a variable that enters
through a smooth term, on a row of its own: the average slope of its
curve. That slope carries the bias of the smoothing, and its interval
covers less than its nominal level when the curve bends sharply for the
sample size.

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

The coefficients are tested by t on the residual df when the dispersion
is estimated (gaussian, Gamma) and by z when it is fixed (binomial,
Poisson).

`"CR0"` is the cluster sandwich, and `"CR1"` scales it by \\G/(G-1)\\,
`G` the number of clusters. spicy forms the sandwich itself, from the
GLM score and the penalized covariance of the fit, and lets
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html)
do only the clustering arithmetic: the sandwich methods for these fits
are wrong for a free dispersion, a non-canonical link and a non-Gaussian
`bam()`. The coefficients and the AME are then tested by z, and a nested
hierarchy by the Wald chi-square of the added coefficients. The place of
theta in the robust variance of an `nb()` GAM is described in [Standard
errors, degrees of freedom and
intervals](https://amaltawfik.github.io/spicy/reference/table_regression_glm.html#sec-standard-errors-degrees-of-freedom-and-intervals)
in
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md).

## Fit statistics

A GAM shows the \\R^2\\ rows of the
[`glm()`](https://rdrr.io/r/stats/glm.html) of its family and link,
computed by the same rules and with the same defaults: Tjur's then
McFadden's for a logit on a binary outcome, McFadden's for the other
binomial, Poisson and `nb()` GAMs, the deviance \\R^2\\ for the
continuous families. The likelihood is that of the fitted GAM, smooth
terms included, and a GAM without smooth terms gives the numbers of its
[`glm()`](https://rdrr.io/r/stats/glm.html). mgcv's other extended
families (`betar()`, `ocat()`, `scat()`, `ziP()`, `cox.ph()` and the
like) have no such row.

For the continuous families, `nb()` and `tw()`, `"r2_deviance"` is the
deviance explained of the
[`summary()`](https://rdrr.io/r/base/summary.html) of the fit, as a
proportion. Two exceptions follow the
[`glm()`](https://rdrr.io/r/stats/glm.html): a quasi-binomial GAM is
measured on its trials, and the null model of a `bam()` keeps its
offset, which the null deviance of its
[`summary()`](https://rdrr.io/r/base/summary.html) leaves out.

For `nb()`, the intercept-only model re-estimates theta, as for
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html). Under
mgcv's default REML, the theta of an `nb()` GAM is not the
maximum-likelihood one of `glm.nb()`: `method = "ML"` gives its numbers.

mgcv reports only an adjusted \\R^2\\: it is the `"adj_r2"` row of a
GAM, shown on request, in a table of GAMs or beside an
[`lm()`](https://rdrr.io/r/stats/lm.html). The `"r2"` row of a GAM is
dashed beside other models, and refused for a table of GAMs. The
measures are defined in [R-squared of glm and categorical
models](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-r-squared-of-glm-and-categorical-models)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## What is refused, and why

- `HC*`, and the `CR*` tokens other than `"CR0"` and `"CR1"`, rather
  than mapped to them.

- `"CR0"` and `"CR1"` for an extended family other than `nb()` (`betar`,
  `ocat`, `scat`, `tw`, ...), which has another score.

- A smooth term added under a robust `vcov` with `nested = TRUE`. A Wald
  test on penalized spline coefficients is not a test of the smooth
  term.

- `"vif"`: for smooth terms, use
  [`mgcv::concurvity()`](https://rdrr.io/pkg/mgcv/man/concurvity.html).

- `"partial_f"`, `"partial_chi2"` and `standardized`.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md)
for the generalized linear models; the [Additive, beta and selection
regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
article.
