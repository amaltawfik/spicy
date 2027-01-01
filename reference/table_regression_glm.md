# Generalized linear models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the models of [`stats::glm()`](https://rdrr.io/r/stats/glm.html)
with any family and link, the negative binomial models of
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), the
bias-reduced fits of `glm(method = brglm2::brglmFit)`, the Firth
logistic regressions of
[`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html)
with their `flic()` and `flac()` corrections, the robust fits of
[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html),
and the [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) and
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fits. The
coefficients fill the rows on the scale of the link, or as ratios under
`exponentiate = TRUE`. The AME columns give effects on the scale of the
response. Linear models, [`lm()`](https://rdrr.io/r/stats/lm.html) and
its relatives, are on
[table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md).

Robust regression by M-estimation, `glmrob()`, is on this page. The
robust standard errors of a `glm` or a `glm.nb` fit are the `vcov`
argument.
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
is on
[table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md).
Other models have their own pages: instrumental variables
([table_regression_iv](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md)),
quantile regression
([table_regression_quantile](https://amaltawfik.github.io/spicy/reference/table_regression_quantile.md)),
panel and fixed-effects models, the generalized linear models of
`fixest` included
([table_regression_panel](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md)),
tobit models
([table_regression_tobit](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md))
and the families of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html)
([table_regression_vglm](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md)).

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
the values they take for generalized linear models are listed below.

## Arguments

- `vcov`, `cluster`:

  - `glm`, `negbin`: `"classical"`, `"HC0"` to `"HC5"`, `"CR0"` to
    `"CR3"`, `"bootstrap"`, `"jackknife"`.

  - `brglmFit`, `logistf`, `flic`, `flac`, `glmrob`: `"classical"` only.

  - `Glm`, `lrm`: `"classical"`, `"CR0"`; `"classical"` only without x =
    TRUE, y = TRUE.

  `"classical"` alone is the variance of the fit. See [Standard errors,
  degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  - `glm`: `"wald"`, `"profile"`, `"boot_percentile"` (vcov bootstrap).

  - `negbin`: `"wald"`, `"boot_percentile"` (vcov bootstrap).

  - `brglmFit`, `logistf`, `flic`, `flac`, `glmrob`, `Glm`, `lrm`:
    `"wald"` only.

  `"profile"` gives the profile-likelihood intervals of a `glm`. A
  `logistf` fit shows the profile intervals it computed under `"wald"`
  too.

- `df`:

  - `glm`, `negbin`, `Glm`: `Inf`, a number, `"residual"`, `"clusters"`
    (vcov by clusters).

  - `brglmFit`: `Inf`, a number, `"residual"`.

  - `logistf`, `flic`, `flac`: refused (the tests are those of the fit,
    profile tests without df).

  - `glmrob`: `Inf`, a number.

  - `lrm`: `Inf`, a number, `"clusters"` (vcov by clusters).

- `standardized`:

  - `glm`, `brglmFit`: `"refit"`, `"posthoc"`, `"basic"`, `"smart"`,
    `"pseudo"` (binomial).

  - `negbin`: `"refit"`, `"posthoc"`, `"basic"`, `"smart"`.

  - `logistf`, `flic`, `flac`, `glmrob`, `Glm`, `lrm`: refused.

  The outcome of a model with the identity link that is Gaussian, or
  [`quasi()`](https://rdrr.io/r/stats/family.html) with a constant
  variance, is standardized, as that of the same
  [`lm()`](https://rdrr.io/r/stats/lm.html). The outcome of any other
  model is not, except under `"pseudo"`, which uses the latent outcome
  of a binomial model and gives no value for another family, with a
  warning. See [Standardized
  coefficients](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-standardized-coefficients)
  in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

- `exponentiate`:

  - `glm`, `brglmFit`: `TRUE` gives OR / IRR / RR / MR / HR (link).

  - `negbin`: `TRUE` gives IRR.

  - `logistf`, `flic`, `flac`, `lrm`: `TRUE` gives OR.

  - `glmrob`: `TRUE` gives OR / IRR / MR (link).

  - `Glm`: `TRUE` gives the ratio of the link.

  See [Exponentiated coefficients](#sec-exponentiated-coefficients).

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `glm`:

    - *Coefficient*: `"beta"`, `"df"` (estimated dispersion, or vcov CR0
      to CR3).

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"` (estimated dispersion, or vcov CR0 to CR3).

    - *Test of each term*: `"partial_f"` (estimated dispersion),
      `"partial_chi2"` (fixed dispersion), `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Sample*: `"n_events"` (binomial).

  - `negbin`:

    - *Coefficient*: `"beta"`, `"df"` (vcov CR0 to CR3).

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"` (vcov CR0 to CR3).

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `brglmFit`:

    - *Coefficient*: `"beta"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_f"` (estimated dispersion, maximum
      likelihood), `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Sample*: `"n_events"` (binomial).

  - `logistf`:

    - *Coefficient*: `"df"` (profile tests).

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `flic`, `flac`:

    - *Coefficient*: `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Collinearity*: `"vif"`.

  - `glmrob`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`
      (these 4: not the BY and WBY methods).

    - *Collinearity*: `"vif"`.

  - `Glm`, `lrm`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests.

- `show_fit_stats`:

  The rows shown by default:

  - `glm`: `"nobs"`, `"pseudo_r2_tjur"` (binomial logit, binary
    outcome), `"pseudo_r2_mcfadden"` (binomial, Poisson),
    `"r2_deviance"` (Gaussian, Gamma), `"aic"` (not quasi).

  - `negbin`: `"nobs"`, `"theta"`, `"pseudo_r2_mcfadden"`, `"aic"`.

  - `brglmFit`: `"nobs"`, `"pseudo_r2_tjur"` (binomial logit, binary
    outcome, maximum likelihood), `"pseudo_r2_mcfadden"` (binomial or
    Poisson, maximum likelihood), `"r2_deviance"` (Gaussian, Gamma,
    maximum likelihood), `"aic"` (maximum likelihood).

  - `logistf`, `flic`, `flac`, `glmrob`: `"nobs"`.

  - `Glm`: `"nobs"`, `"pseudo_r2_tjur"` (binomial logit, binary
    outcome), `"pseudo_r2_mcfadden"` (binomial, Poisson),
    `"r2_deviance"` (Gaussian, Gamma), `"aic"`.

  - `lrm`: `"nobs"`, `"pseudo_r2_tjur"` (binary outcome),
    `"pseudo_r2_mcfadden"`, `"aic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `glm`, `negbin`, `Glm`, `lrm`: `TRUE` accepted.

  - `brglmFit`: `TRUE` accepted (maximum likelihood).

  - `logistf`, `flic`, `flac`, `glmrob`: refused.

  The added terms are tested by a likelihood-ratio chi-square, or by an
  F when the dispersion is estimated, and by a Wald test under a robust
  `vcov`. See [Hierarchical (nested) model
  comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
  in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `glm` | [`stats::glm()`](https://rdrr.io/r/stats/glm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| `negbin` | [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) | yes | IRR | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| `brglmFit` | `stats::glm(method = brglm2::brglmFit)` | yes | OR / IRR / RR / MR / HR (link) | \- | classical |
| `logistf` | [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html) | yes | OR | \- | classical |
| `flic` | [`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html) | yes | OR | \- | classical |
| `flac` | [`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html) | yes | OR | \- | classical |
| `glmrob` | [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html) | yes (no for the BY and WBY methods) | OR / IRR / MR (link) | \- | classical |
| `Glm` | [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) | yes | link-dependent | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| `lrm` | [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | yes (per category for an ordinal outcome) | OR | Thresholds (ordinal outcome) | classical, CR0 (classical only without x = TRUE, y = TRUE) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
labeled blocks of rows the class adds below its coefficients. vcov: the
values of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Generalized linear")`.

## What the table shows

**Coefficient rows.** One row per coefficient, on the scale of the link:
log-odds for a logit, log of the mean for a log link. Factors have the
header, reference and level rows described in
[table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md).
The title names the model by its family, and by its link for a binomial
model ("Logistic regression", "Probit regression").

**AME.** On the scale of the response: a change in probability for a
binomial model, in the expected count for a count model, in the mean for
a continuous outcome. `exponentiate` leaves it as it is. See
[`ame_type`](https://amaltawfik.github.io/spicy/reference/table_regression.html#par-ame_type)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the quantity reported.

**Term tests.** A `glm` whose dispersion is fixed (binomial, Poisson)
and a `glm.nb` fit have `"partial_chi2"`, the likelihood-ratio
chi-square of each term. A `glm` whose dispersion is estimated
(gaussian, Gamma, inverse Gaussian, Tweedie and the quasi families) has
`"partial_f"` instead. Each is refused where the other applies. Under a
robust `vcov` both are Wald tests on that matrix. `"partial_p"` gives
the p-value, and a factor has one test, on its header row. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

**Collinearity.** `"vif"` gives the variance inflation factor of each
term, whatever `vcov`. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

**Events.** `"n_events"` shows the events and the total of each level
(`130/598`) for a binomial `glm`, bias-reduced or not.

**Fit statistics.** See [Fit statistics](#sec-fit-statistics) below.

## Exponentiated coefficients

Under `exponentiate = TRUE` the family and the link give the header:

|  |  |  |
|----|----|----|
| Family | Link | Header |
| binomial, quasi-binomial | logit | OR, odds ratio |
| binomial | log | RR, risk ratio |
| binomial | cloglog | HR, hazard ratio in grouped time |
| Poisson, quasi-Poisson, negative binomial | log | IRR, incidence rate ratio |
| Gamma | log | MR, ratio of means |
| other families | log | exp(B) |

A quasi-binomial model under the log or cloglog link is headed exp(B)
too. An identity link has nothing to exponentiate: the coefficients stay
as they are, with a warning. Any other link (probit, cauchit, sqrt, the
inverse link that is the default of
[`Gamma()`](https://rdrr.io/r/stats/family.html)) is refused, since the
exponential of its coefficients is no ratio. The note names what the
exponentiated intercept estimates, such as the baseline odds.

## Standard errors, degrees of freedom and intervals

The B and the AME of a `glm` or `glm.nb` fit share the same reference
distribution:

- `"classical"` and `"HC0"` to `"HC5"`: the test
  [`summary()`](https://rdrr.io/r/base/summary.html) of the model
  reports. It is z when the dispersion is fixed (binomial, Poisson,
  [`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html)), and t on
  the residual degrees of freedom when it is estimated (gaussian, Gamma,
  inverse Gaussian, Tweedie, `negative.binomial(theta)` and the quasi
  families).

- `"CR0"` to `"CR3"`: t with Satterthwaite-corrected df, for the B by
  [`clubSandwich::coef_test()`](http://jepusto.github.io/clubSandwich/reference/coef_test.md)
  (Pustejovsky & Tipton 2018). The AME is computed by marginaleffects
  under the same variance, and each row is the delta-method contrast of
  the coefficients (the Jacobian of the AME, from which marginaleffects
  computes the SE), tested by
  [`clubSandwich::linear_contrast()`](http://jepusto.github.io/clubSandwich/reference/linear_contrast.md)
  with its own Satterthwaite df, whatever the formula. A row whose df
  cannot be computed falls back to z, with a warning. The df differ from
  one row to the next: `show_columns = "df"` prints them in a column.

- `"bootstrap"` and `"jackknife"`: z.

`df` replaces them, for the B and the AME rows alike: `df = Inf` tests
the AME under `"CR1"` on z, as Stata's `margins` does after
`logistic, vce(cluster)`. The other classes are tested by z, except the
profile tests of `logistf` below.

`"CR1S"` is refused: Stata's ML commands use a different convention
(`G/(G-1)` scaling, z), so the label would not match Stata output here.
`vcov = "CR1", df = Inf` gives that convention.

For [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) and
`mgcv::gam(family = nb())`, the robust variance is that of the
generalized linear model: theta is held at its estimate and the bread is
the expected information, as for any
[`glm()`](https://rdrr.io/r/stats/glm.html). A `glmmTMB()` negative
binomial model takes the sandwich of all its parameters, dispersion
included, with the observed information. The two agree in large samples
when the mean is correctly specified, and can differ by a few percent in
a given sample. The bootstrap and the jackknife of a `glm.nb()` fit hold
theta at its full-sample estimate too. Stata's `nbreg, vce(bootstrap)`
re-estimates it per replicate, so the two conventions differ slightly.

For the marginal effects of a
[`glm()`](https://rdrr.io/r/stats/glm.html) under a clustered variance,
see [Marginal effects under a clustered
variance](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html#marginal-effects-under-a-clustered-variance)
in the article [Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html).

## Fit statistics

A `glm` shows by default n, the \\R^2\\ of its family and the AIC. That
\\R^2\\ is Tjur's and McFadden's for a logit on a binary outcome,
McFadden's for the other binomial models and for Poisson ones, and the
deviance \\R^2\\ for the continuous families. A binary
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fit has the rows of
the logit. A quasi family has no likelihood and shows n alone. A
`glm.nb` fit defaults to
`c("nobs", "theta", "pseudo_r2_mcfadden", "aic")`; its `"alpha"`, 1 /
theta, is given on request. The dispersion rows of the count models are
described in
[table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md).
Nagelkerke's \\R^2\\ is given on request for the models with McFadden's.
See [R-squared of glm and categorical
models](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-r-squared-of-glm-and-categorical-models)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
and
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md)
for every token of each class.

## Firth and bias-reduced regression

A [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html)
fit, and its `flic()` and `flac()` corrections, shows the tests the fit
computed: profile penalized likelihood p-values and intervals by
default, Wald with `pl = FALSE`, and no p or interval for the
coefficients `plconf` left out. The statistic column is then the
likelihood-ratio \\\chi^2\\ of each row on 1 df, headed "LR \\\chi^2\\",
and `z` when every row is Wald. `ci_level` must equal the level of the
fit (`1 - alpha`). The standard errors are those of the fit: the inverse
Fisher information of the data augmented by Firth's pseudo-observations
(Puhr et al. 2017, section 2), and of the augmented data of a `flac()`
fit. The slopes of a `flic()` fit, or of `logistf(flic = TRUE)`, are
those of the Firth fit, row for row. Its intercept has the standard
error of the information at the corrected predictions (Puhr et al. 2017,
section 2) and is tested by Wald on it: its standard error and p-value
differ from those [`summary()`](https://rdrr.io/r/base/summary.html) of
the fit prints. A `flic()` fit is refused when its mean predicted
probability is not the proportion observed, as with `flic()` and an
offset, or with `logistf(flic = TRUE)` and case weights (logistf
1.26.1). A FLIC or FLAC fit of a formula without an intercept is refused
too. `flac()` leaves an offset out of the fit it returns, and a warning
says so. `"partial_chi2"` is the penalized likelihood-ratio test of each
term
([`logistf::logistftest()`](https://rdrr.io/pkg/logistf/man/logistftest.html),
as [`drop1()`](https://rdrr.io/r/stats/add1.html)): Type II tests a term
in the model without its interactions, Type III with them kept, factors
coded to sum to zero. A `flic()` or `flac()` fit has no
`"partial_chi2"`. By default the fit statistics are `nobs` alone, since
the penalized log-likelihood is not a log-likelihood; Tjur's \\R^2\\ is
given on request. `nested`, `standardized = "refit"`, a robust `vcov`
and `df` are refused.

A `glm(method = brglm2::brglmFit)` fit is a glm whose title names the
estimator of its `type` (Firth's mean bias reduction is `"AS_mean"`).
The default `"AS_mixed"` is named mean bias reduction for a binomial or
Poisson family, whose dispersion is fixed: its estimates are those of
`"AS_mean"`. Unless `type = "ML"`, the fit statistics and tests that
rest on the likelihood are refused (AIC, BIC, McFadden's and
Nagelkerke's \\R^2\\, the deviance \\R^2\\, `nested`), Tjur's \\R^2\\ is
given on request, and `"partial_chi2"` is a Wald test. `"partial_f"` is
refused. With `type = "ML"`, the F tests of a family whose dispersion is
estimated (`"partial_f"`, `"f_change"`) are those of the same
[`glm()`](https://rdrr.io/r/stats/glm.html). Every coefficient is tested
by `z`. `standardized = "refit"` refits with the same `type`.

Under Firth's penalty the predicted probabilities are biased toward 0.5,
and so is the AME: the note says so. FLIC and FLAC correct them. A
`flic()` fit does not give the covariance of its intercept with its
slopes (Puhr et al. 2017, section 5): the standard errors of its AME
take the one of a maximum-likelihood logistic regression, at the
corrected predictions. The variance of the intercept that goes with it
follows from the one of the slopes of the Firth fit, and is not the
square of the standard error shown for the intercept. With about ten
events or fewer, the interval of the AME of a FLIC or FLAC fit contains
the true value less often than its level says: for a continuous
predictor, 89 to 92% of the time in simulations at the 95% level,
against 94% for the Firth fit. Firth (1993) and Heinze & Schemper (2002)
give the method.

## Robust regression

[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html)
fits an estimator that resists outlying observations. The title names
the model ("Robust Poisson regression") and the note names the psi
function and its tuning constant. The standard errors are those the fit
carries, and the tests are z. The table shows n alone below the
coefficients: the estimator minimizes a bounded loss, not a likelihood,
so no AIC, BIC, log-likelihood or deviance is shown for it, and its
column shows a dash beside a model that has one. A robust or resampled
`vcov`, the term tests, `standardized` and `nested` are refused, as are
the AME of a Bianco-Yohai fit (`method = "BY"` or `"WBY"`), which keeps
no fitted values. [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html)
and
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
are on
[table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md).

## Generalized linear models of rms

An [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) fit has the
layout of its [`glm()`](https://rdrr.io/r/stats/glm.html) twin, and an
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fit of a binary
outcome that of the logit. Their terms take the spelling of
[`glm()`](https://rdrr.io/r/stats/glm.html), and a spline (`rcs()`) is
grouped under a header. A `Glm` with an estimated dispersion keeps the z
test rms gives it, where its `glm` twin is tested on t. The two classes
have no term tests, no `standardized`, no `"n_events"` and no profile
intervals.

`"CR0"` comes from
[`rms::robcov()`](https://rdrr.io/pkg/rms/man/robcov.html), which needs
the fit's `x = TRUE, y = TRUE`: without them the fit takes `"classical"`
only. The prior weights of an `lrm`, which `robcov()` leaves out, are
counted. For a `Glm` with an estimated dispersion, `"CR0"` is that of
its `glm` twin, which `robcov()` alone does not give. That sandwich has
no small-sample factor, so it is requested as `"CR0"`, and the other
`CR*` tokens are refused rather than mapped. A fit already passed
through `robcov()` or `bootcov()` keeps its variance, which the note
names. A warning says what is wrong with that variance. `robcov()`
leaves out the weights of an `lrm`, `bootcov()` those of an `lrm` or a
`Glm`. For a `Glm` with an estimated dispersion, `robcov()` takes two
different values for it. A `Glm` whose offset was given as the `offset`
argument is fitted without it by rms, and a warning says so. A sequence
that holds an `lrm` fit estimated with `penalty =` is rendered side by
side, without change statistics and with a warning: the likelihood-ratio
test is not valid for penalized estimates.

An `lrm` fit with more than two outcome levels is a proportional-odds
model. Its `Thresholds` block and its AME per category are described on
[table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md).

## References

Firth, D. (1993). Bias reduction of maximum likelihood estimates.
*Biometrika*, 80(1), 27-38.
[doi:10.1093/biomet/80.1.27](https://doi.org/10.1093/biomet/80.1.27)

Heinze, G. & Schemper, M. (2002). A solution to the problem of
separation in logistic regression. *Statistics in Medicine*, 21(16),
2409-2419. [doi:10.1002/sim.1047](https://doi.org/10.1002/sim.1047)

Puhr, R., Heinze, G., Nold, M., Lusa, L. & Geroldinger, A. (2017).
Firth's logistic regression with rare events: Accurate effect estimates
and predictions? *Statistics in Medicine*, 36(14), 2302-2317.
[doi:10.1002/sim.7273](https://doi.org/10.1002/sim.7273)

Pustejovsky, J.E. & Tipton, E. (2018). Small-sample methods for
cluster-robust variance estimation and hypothesis testing in fixed
effects models. *Journal of Business & Economic Statistics*, 36(4),
672-683.
[doi:10.1080/07350015.2016.1247004](https://doi.org/10.1080/07350015.2016.1247004)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md)
for linear models;
[table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md)
for zero-inflated and hurdle models;
[table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md)
for [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html);
the [Publication-ready regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
and [Regression tables for rms
fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.html)
articles.

## Examples

``` r
fit <- glm(smoking ~ age + sex + region, family = binomial,
           data = sochealth)
print(table_regression(fit, exponentiate = TRUE))
#> Logistic regression: smoking
#> 
#>  Variable         │   OR      SE      95% CI       p   
#> ──────────────────┼────────────────────────────────────
#>  (Intercept)      │    0.23  0.07  [0.13, 0.40]  <.001 
#>  age              │    1.01  0.00  [1.00, 1.02]   .230 
#>  sex:             │                                    
#>    Female (ref.)  │     –     –         –         –    
#>    Male           │    0.95  0.14  [0.72, 1.26]   .741 
#>  region:          │                                    
#>    Central (ref.) │     –     –         –         –    
#>    East           │    0.64  0.18  [0.38, 1.10]   .108 
#>    North          │    0.81  0.19  [0.51, 1.28]   .364 
#>    Other          │    0.96  0.22  [0.61, 1.51]   .856 
#>    South          │    1.19  0.27  [0.76, 1.84]   .449 
#>    West           │    0.82  0.19  [0.52, 1.30]   .393 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                               
#>  R² (Tjur)        │    0.01                            
#>  R² (McFadden)    │    0.01                            
#>  AIC              │ 1222.2                             
#> 
#> Note. Logistic regression. Coefficients exponentiated and displayed as OR; SE on the OR scale (delta method); CI bounds exponentiated (asymmetric). The (Intercept) row estimates the baseline odds. Rows with missing values removed: 25. Std. errors: classical (Fisher information). CI = confidence interval; AIC = Akaike information criterion.

# The likelihood-ratio test and the VIF of each term.
print(table_regression(fit,
                       show_columns = c("b", "partial_chi2", "partial_p", "vif")))
#> Logistic regression: smoking
#> 
#>  Variable         │    B        χ²     p (χ²)  VIF  
#> ──────────────────┼─────────────────────────────────
#>  (Intercept)      │   -1.49                         
#>  age              │    0.01  1.45 (1)    .229  1.01 
#>  sex:             │          0.11 (1)    .741  1.00 
#>    Female (ref.)  │     –                           
#>    Male           │   -0.05                         
#>  region:          │          6.30 (5)    .278  1.00 
#>    Central (ref.) │     –                           
#>    East           │   -0.44                         
#>    North          │   -0.22                         
#>    Other          │   -0.04                         
#>    South          │    0.17                         
#>    West           │   -0.20                         
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                            
#>  R² (Tjur)        │    0.01                         
#>  R² (McFadden)    │    0.01                         
#>  AIC              │ 1222.2                          
#> 
#> Note. Logistic regression. Rows with missing values removed: 25. Std. errors: classical (Fisher information). VIF of a term with several coefficients: generalized variance inflation factor (Fox & Monette 1992) raised to the power 1/df, where df is the number of coefficients. χ² = partial likelihood-ratio chi-squared (Type II); VIF = variance inflation factor; AIC = Akaike information criterion.

# \donttest{
# Changes in probability beside the odds ratios.
if (requireNamespace("marginaleffects", quietly = TRUE)) {
  print(table_regression(fit, exponentiate = TRUE,
                         show_columns = c("b", "ci", "ame", "ame_ci")))
}
#> Logistic regression: smoking
#> 
#>  Variable         │   OR        95% CI      AME      95% CI     
#> ──────────────────┼─────────────────────────────────────────────
#>  (Intercept)      │    0.23  [0.13, 0.40]                       
#>  age              │    1.01  [1.00, 1.02]   0.00  [-0.00, 0.00] 
#>  sex:             │                                             
#>    Female (ref.)  │     –         –          –          –       
#>    Male           │    0.95  [0.72, 1.26]  -0.01  [-0.05, 0.04] 
#>  region:          │                                             
#>    Central (ref.) │     –         –          –          –       
#>    East           │    0.64  [0.38, 1.10]  -0.07  [-0.15, 0.01] 
#>    North          │    0.81  [0.51, 1.28]  -0.04  [-0.11, 0.04] 
#>    Other          │    0.96  [0.61, 1.51]  -0.01  [-0.09, 0.07] 
#>    South          │    1.19  [0.76, 1.84]   0.03  [-0.05, 0.11] 
#>    West           │    0.82  [0.52, 1.30]  -0.03  [-0.11, 0.04] 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                │ 1175                                        
#>  R² (Tjur)        │    0.01                                     
#>  R² (McFadden)    │    0.01                                     
#>  AIC              │ 1222.2                                      
#> 
#> Note. Logistic regression. Coefficients exponentiated and displayed as OR; CI bounds exponentiated. The (Intercept) row estimates the baseline odds. Rows with missing values removed: 25. Std. errors: classical (Fisher information). AME of a continuous predictor: average slope (dY/dX). CI = confidence interval; AME = average marginal effect; AIC = Akaike information criterion.
# }

# Rate ratios of a negative binomial model.
if (requireNamespace("MASS", quietly = TRUE)) {
  fit_nb <- MASS::glm.nb(Days ~ Sex + Age, data = MASS::quine)
  print(table_regression(fit_nb, exponentiate = TRUE))
}
#> Negative-binomial regression: Days
#> 
#>  Variable       │   IRR     SE      95% CI        p   
#> ────────────────┼─────────────────────────────────────
#>  (Intercept)    │   14.78  3.16  [9.73, 22.47]  <.001 
#>  Sex:           │                                     
#>    F (ref.)     │     –     –          –         –    
#>    M            │    1.01  0.17  [0.73,  1.40]   .959 
#>  Age:           │                                     
#>    F0 (ref.)    │     –     –          –         –    
#>    F1           │    0.75  0.18  [0.47,  1.21]   .241 
#>    F2           │    1.42  0.34  [0.88,  2.27]   .148 
#>    F3           │    1.32  0.33  [0.80,  2.17]   .272 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n              │  146                                
#>  θ (dispersion) │    1.15                             
#>  R² (McFadden)  │    0.01                             
#>  AIC            │ 1119.8                              
#> 
#> Note. Negative-binomial regression. Coefficients exponentiated and displayed as IRR; SE on the IRR scale (delta method); CI bounds exponentiated (asymmetric). The (Intercept) row estimates the baseline rate. Std. errors: classical (Fisher information). IRR = incidence rate ratio; CI = confidence interval; AIC = Akaike information criterion.
```
