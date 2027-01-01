# Vector generalized linear models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the models of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html), whatever their
family, and those of
[`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) whose smooth
terms are `sm.os()` or `sm.ps()`. A family has one linear predictor per
parameter: the mean and the standard deviation for `uninormal()`, the
probability of an extra zero and the mean for `zipoisson()`. The rows
are grouped by linear predictor. The families of a model that other
packages also fit (ordinal, multinomial, count, binomial, tobit) take
the table of that model.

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

The other arguments are documented in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the values they take for these models are listed below.

## Arguments

- `show_thresholds`:

  For the ordinal families. `TRUE` (default) shows the intercepts as a
  `Thresholds` block of rows, `FALSE` gives them in the note.

- `vcov`, `cluster`:

  - `vglm`: `"classical"`, `"HC0"`, `"CR0"`, `"CR1"`.

  - `pvgam`: `"classical"` only.

  See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  - `vglm`: `"wald"`, `"profile"`.

  - `pvgam`: `"wald"` only.

  `"profile"` refits the model along each coefficient.

- `df`:

  - `vglm`: `Inf`, a number, `"clusters"` (vcov by clusters).

  - `pvgam`: `Inf`, a number.

- `standardized`:

  Refused.

- `exponentiate`:

  - `vglm`: `TRUE` gives OR / IRR / HR (named family); exp(B) for a log
    or logit predictor.

  - `pvgam`: `TRUE` gives as for vglm.

  The families named in [Families with the table of their
  model](#sec-families-with-the-table-of-their-model) have the ratio of
  their model. For every other family, the coefficients of the linear
  predictors on a log or a logit scale are exponentiated under the
  header `exp(B)`, the others stay on their scale, and the note names
  them.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them: *Marginal effects*: `"ame"`, `"ame_se"`,
  `"ame_ci"`, `"ame_p"` (these 4: family with the table of its model). A
  `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default:

  - `vglm`: `"nobs"`, `"theta"` (negative binomial), `"phi"`
    (beta-binomial), `"sigma"` (tobit), `"pseudo_r2_mcfadden"` (named
    family, not tobit), `"aic"`.

  - `pvgam`: `"nobs"`, `"theta"` (negative binomial), `"phi"`
    (beta-binomial), `"sigma"` (tobit).

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `vglm`: `TRUE` accepted (family with a log-likelihood).

  - `pvgam`: refused.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `vglm` | [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) | yes (no for a family without the table of its model; per category for an ordinal or multinomial one) | OR / IRR / HR (named family); exp(B) for a log or logit predictor | Thresholds (ordinal family); Non-proportional effects (effects not parallel); one group of rows per linear predictor | classical, HC0, CR0, CR1 |
| `pvgam` | [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) | yes (no for a family without the table of its model; per category for an ordinal or multinomial one) | as for vglm | Smooth terms | classical |

AME: whether the average-marginal-effects columns are available (see
[Average marginal effects](#sec-average-marginal-effects)).
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds. vcov: the values of `vcov` the class
accepts. `pvgam` is the class of a `vgam()` fit with `sm.os()` or
`sm.ps()` terms. The same rows are returned by
`subset(table_regression_models(), family == "Vector generalized linear")`.

## What the table shows

**Groups of rows.** One group per linear predictor, headed by the name
VGAM gives it, `mean` or `loglink(sd)`. An effect common to all the
linear predictors (`parallel = TRUE`) is on one row, above the groups.
An effect that other constraints share between some of them has a group
of its own, headed by their names. A name of `labels` applies to its
variable in every group (`c(x = "Age")`), and `"loglink(sd)::x"` to one
row.

**A linear predictor with an intercept only.** Many families model their
second parameter by a constant. Its row, `(Intercept)`, is that constant
on the scale of the link; `show_intercept = FALSE` leaves it in place.

**Offsets.** VGAM adds an offset given as a vector to every linear
predictor. In a `negbinomial()` fit it enters \\\log(\theta)\\ as well
as the log of the mean: the size then varies with the offset, and the
`theta` row gives its value for an offset of 0. The offset of an
exposure, as in
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), is a
matrix with one column per predictor, `offset = cbind(log(time), 0)`.
The note names the predictors an offset enters, except for an ordinal or
a multinomial model whose predictors all receive it.

**Smooth terms.** The `sm.os()` and `sm.ps()` terms of a `vgam()` fit
are in a block of their own, one row per term and linear predictor, with
their effective degrees of freedom and their test.

## Families with the table of their model

**Ordinal** (`cumulative()`, `propodds()`, `acat()`, `cratio()`,
`sratio()`; see
[table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md)).
The predictors, a `Thresholds` block with the intercepts, and a
`Non-proportional effects` block with the effects that are not parallel.
The title of a `cumulative()` fit says partial proportional odds, or
non-proportional odds when every effect is in the block. The
coefficients keep the sign VGAM gives them. The note says which
probability they raise: \\P(Y \le j)\\ for `cumulative()` by default, so
that a positive coefficient goes towards the lower categories, the
opposite of [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) and
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html).
`reverse = TRUE` and `propodds()` give the sign of `polr()`.

**Multinomial** (`multinomial()`; see
[table_regression_multinomial](https://amaltawfik.github.io/spicy/reference/table_regression_multinomial.md)).
One column group per category. The reference is the last category unless
`refLevel` says otherwise, where
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) takes
the first; the note names it.

**Counts and binomial** (`poissonff()`, `negbinomial()`, `pospoisson()`,
`posnegbinomial()`, `binomialff()`, `betabinomial()`; see
[table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md)).
One row per coefficient of the mean. The size of a negative binomial is
the `theta` row of the fit statistics. The correlation \\\rho\\ of
`betabinomial()` is given as the precision \\\phi = 1/\rho - 1\\, the
`phi` row.

**Tobit** (`tobit()`; see
[table_regression_tobit](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md)).
One row per coefficient, and the standard deviation as the `sigma` row
of the fit statistics.

A family of this list whose second parameter depends on predictors, or
whose constraints share an effect between some equations only, has
groups of rows instead.

## Average marginal effects

The AME columns are computed for the families of [Families with the
table of their model](#sec-families-with-the-table-of-their-model),
whatever the `type.fitted` of the family:

- Ordinal and multinomial: the effect on the probability of each
  category, as for `polr()`, `clm()` and `multinom()`. The `reverse` of
  `cumulative()` and `acat()` and the `refLevel` of `multinomial()`
  change the coefficients and leave these effects as they are.

- `poissonff()` and `negbinomial()`: on the expected count.

- `binomialff()` and `betabinomial()`: on the probability of a success,
  each row of a `cbind(successes, failures)` outcome weighted by its
  number of trials.

- `pospoisson()` and `posnegbinomial()`: on the mean of the positive
  counts, \\E(Y \| Y \> 0)\\, and the note says so.

- `tobit()`: on the mean of the latent (uncensored) outcome, and the
  note says so.

Their standard errors rest on the covariance matrix of the coefficients:
that of the fit, from the expected information, or the robust one when
`vcov` asks for it (see [Standard errors, degrees of freedom and
intervals](#sec-standard-errors-degrees-of-freedom-and-intervals)).
Refused: every other family, whose fitted values are not always a mean
or a probability; a table grouped by linear predictor; a fit with
several responses, `xij` or `form2`.

The variable of an `sm.os()` or `sm.ps()` term has the average slope of
its curve, on a row of its own under the name of the variable. As for
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), the standard
error comes from the posterior covariance of the coefficients and takes
the estimated smoothing parameters as known. The slope carries the bias
of the smoothing, as it does for
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html): its interval
covers less than its nominal level when the curve bends sharply for the
sample size.

## Standard errors, degrees of freedom and intervals

The estimates, standard errors, Wald z and p-values are those of
[`summary()`](https://rdrr.io/r/base/summary.html). VGAM computes the
standard errors from the expected information, where `polr()`, `clm()`,
`glmmTMB()` and [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html)
use the observed information: for the same model the two differ, by up
to 3 percent on 400 observations. The families for which
[`summary()`](https://rdrr.io/r/base/summary.html) gives no p-value
(`laplace()`) have none in the table, with a warning.

**Robust and cluster-robust variance.** `vcov = "HC0"` is the sandwich
over the observations. `"CR0"` sums the scores by `cluster`, and `"CR1"`
multiplies it by \\G/(G-1)\\, `G` the number of clusters: Stata's
`vce(cluster)` for a model fitted by maximum likelihood. spicy computes
them from the scores of the family and from the observed information.
The standard errors are therefore those of
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html)
for the same model fitted by `polr()`, `clm()`, `multinom()` or
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html), and those of
[`glmmTMB::sandwich()`](https://rdrr.io/pkg/glmmTMB/man/sandwich.html)
for a negative binomial or a beta-binomial. The thresholds, the
parameters of the other linear predictors and the AME take theirs from
the same matrix.

The tests stay on z. A [`glm()`](https://rdrr.io/r/stats/glm.html) takes
a Satterthwaite t under `"CR1"`, so that a `poissonff()` or a
`binomialff()` fit has its standard errors under the canonical link, and
other p-values. `df = "clusters"` tests on t with \\G - 1\\ degrees of
freedom. A likelihood-ratio test does not hold under a robust variance:
with `nested = TRUE`, the change test is the Wald test of the
coefficients the larger model adds.

The robust variance is refused when it would not be one: for a family
whose likelihood is not regular (`laplace()`), for a fit whose scores do
not sum to 0, for a fit whose observed information is not positive
definite (a parameter the data do not identify), and for a fit made with
`y.arg = FALSE` or `x.arg = FALSE`.

## Fit statistics

By default the table shows `c("nobs", "aic")`, with `"theta"`, `"phi"`,
`"sigma"` and `"pseudo_r2_mcfadden"` after `"nobs"` for the families
that have them. The log-likelihood, AIC and BIC are those of VGAM. The
BIC of a weighted fit takes the number of rows as sample size.
McFadden's and Nagelkerke's pseudo-R-squared compare the fit with the
model of its intercepts, and are given for the families of [Families
with the table of their
model](#sec-families-with-the-table-of-their-model) except `tobit()`,
whose likelihood depends on the unit of the outcome. A grouped outcome
is read as its trials or its cases, so that both are those of the same
data with one row each, as for a
[`glm()`](https://rdrr.io/r/stats/glm.html). A fit made with
`y.arg = FALSE` takes the outcome in its data, and has neither when they
are gone or have changed. A `vgam()` fit with smooth terms has neither
AIC nor BIC: VGAM counts every coefficient of the basis as a parameter,
not the effective degrees of freedom. A `dirichlet()` fit has no
log-likelihood, AIC, BIC or likelihood-ratio test: the log-likelihood
VGAM returns for this family is wrong. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## What is refused, and why

- `"HC1"`, whose factor n / (n - k) is defined for a model with one
  equation; `"HC2"` to `"HC5"`, `"CR2"` and `"CR3"`, which need a
  leverage; `"CR1S"`, the scaling of a linear regression; the bootstrap
  and the jackknife. [`glm()`](https://rdrr.io/r/stats/glm.html) has
  them, `"CR1S"` aside, for the models of `poissonff()` and
  `binomialff()`.

- Every robust `vcov` of a `vgam()` fit with smooth terms: its scores
  are penalized and do not sum to 0.
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) has `"CR0"` and
  `"CR1"`.

- The AME columns for some fits (see [Average marginal
  effects](#sec-average-marginal-effects)).

- `standardized`, `"partial_f"`, `"partial_chi2"` and the variance
  inflation factors.

- `df = "residual"`: VGAM counts the residual degrees of freedom over
  the linear predictors, several per observation.

- Fits on multiply imputed data.

- `vgam()` with `s()` terms: VGAM gives the covariance of the linear
  part only, not that of the smooths, and
  [`summary()`](https://rdrr.io/r/base/summary.html) has no standard
  error for the coefficients. Use `sm.os()` or `sm.ps()`. A `vgam()` fit
  without a smooth term is the fit `vglm()` gives, and a smooth written
  with the `VGAM::` prefix is not read as one.

- `rrvglm()`: its coefficients are products of two estimated matrices,
  and [`summary()`](https://rdrr.io/r/base/summary.html) gives no
  standard error for each effect.

- `rcim()` and `grc()`, whose predictors are the rows and columns of a
  table of counts, and the ordinations of `cqo()` and `cao()`.

## References

Yee, T. W. (2015). *Vector Generalized Linear and Additive Models: With
an Implementation in R*. Springer.
[doi:10.1007/978-1-4939-2818-7](https://doi.org/10.1007/978-1-4939-2818-7)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_gam](https://amaltawfik.github.io/spicy/reference/table_regression_gam.md)
for the smooth terms of `mgcv`.
