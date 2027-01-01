# Survival models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the Cox models of
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) and
[`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html), the parametric
accelerated failure time models of
[`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
and the parametric models of
[`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html).
The coefficients fill the rows, as hazard ratios or time ratios under
`exponentiate = TRUE`. For every class, two families of columns give
absolute effects: the difference in restricted mean survival time (RMST)
over `[0, tau]` and the difference in cumulative incidence at `at_time`,
by g-computation from the fitted model. The Cox model of a survey
design,
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html), is
described in
[table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md).

## Usage

    table_regression(
      models,
      tau = NULL,
      at_time = NULL,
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
the values they take for survival models are listed below.

## Arguments

- `tau`:

  The RMST horizon: the `"rmst"` columns report the
  restricted-mean-survival-time difference over `[0, tau]`. A positive
  time on the scale of the outcome, or `"minmax"` for the smallest
  per-group maximum follow-up; the note gives the value used. No
  default: the horizon defines the estimand. Supplied while no RMST
  column is requested, it is an error.

- `at_time`:

  The landmark time of the `"risk_diff"` columns: the difference in
  cumulative incidence at `at_time`. A positive time on the scale of the
  outcome; no default. Supplied while no risk-difference column is
  requested, it is an error.

The arguments shared with other classes take these values for survival
models:

- `vcov`, `cluster`:

  - `coxph`: `"classical"`, `"CR0"`.

  - `survreg`: `"classical"`, `"CR0"`, `"CR1"`.

  - `cph`: `"classical"`, `"CR0"`; `"classical"` only without x = TRUE,
    y = TRUE.

  - `flexsurvreg`: `"classical"` only.

  See [Standard errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  - `coxph`, `survreg`, `cph`: `Inf`, a number, `"clusters"` (vcov by
    clusters).

  - `flexsurvreg`: `Inf`, a number.

- `standardized`:

  Refused. Standardized coefficients are not defined for these classes.

- `exponentiate`:

  - `coxph`, `cph`: `TRUE` gives HR.

  - `survreg`: `TRUE` gives TR (log-scale distributions).

  - `flexsurvreg`: `TRUE` gives TR / HR / OR (by distribution).

  An exponentiated intercept is no ratio, and the note says what it
  estimates.

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `coxph`:

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Sample*: `"n_events"` (right-censored without entry time).

    - *Survival estimands*: `"rmst"`, `"rmst_se"`, `"rmst_ci"`,
      `"rmst_p"`, `"risk_diff"`, `"risk_diff_se"`, `"risk_diff_ci"`,
      `"risk_diff_p"` (these 8: right-censored without entry time).

  - `survreg`:

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Survival estimands*: `"rmst"`, `"rmst_se"`, `"rmst_ci"`,
      `"rmst_p"`, `"risk_diff"`, `"risk_diff_se"`, `"risk_diff_ci"`,
      `"risk_diff_p"` (these 8: no strata).

  - `cph`, `flexsurvreg`:

    - *Collinearity*: `"vif"`.

    - *Survival estimands*: `"rmst"`, `"rmst_se"`, `"rmst_ci"`,
      `"rmst_p"`, `"risk_diff"`, `"risk_diff_se"`, `"risk_diff_ci"`,
      `"risk_diff_p"` (these 8: right-censored without entry time).

  A `df` given as a number fills `"df"` where the tests are z tests. The
  tokens of this family:

  - `"rmst"`, `"rmst_se"`, `"rmst_ci"`, `"rmst_p"`: the RMST difference
    over `[0, tau]`, its standard error, interval and p-value. They need
    `tau`.

  - `"risk_diff"`, `"risk_diff_se"`, `"risk_diff_ci"`, `"risk_diff_p"`:
    the difference in cumulative incidence at `at_time`. They need
    `at_time`.

  - `"n_events"`: the event counts as `events/total`, per factor level
    and as model totals on continuous rows.

- `show_fit_stats`:

  The rows shown by default:

  - `coxph`, `cph`: `"nobs"`, `"n_events"`, `"aic"`.

  - `survreg`, `flexsurvreg`: `"nobs"`, `"aic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  `"n_events"` belongs to the Cox models, `"concordance"` to `coxph`.
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  `TRUE` accepted.

- `boot_n`:

  The number of bootstrap replicates of the RMST and risk-difference
  columns, `1000L` by default.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `coxph` | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | RMST / risk diff | HR | \- | classical, CR0 |
| `survreg` | [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) | yes (median survival time) + RMST / risk diff | TR (log-scale distributions) | \- | classical, CR0, CR1 |
| `cph` | [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) | RMST / risk diff | HR | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| `flexsurvreg` | [`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html) | RMST / risk diff | TR / HR / OR (by distribution) | \- | classical |

AME: whether the average-marginal-effects columns are available; for
`coxph`, `cph` and `flexsurvreg`, the RMST and risk-difference columns
stand in their place. Exponentiate: what `exponentiate = TRUE` gives.
Blocks: the labeled blocks of rows the class adds below its
coefficients. vcov: the values of `vcov` the class accepts. The same
rows are returned by
`subset(table_regression_models(), family == "Survival")`.

The AME of a Cox model, `coxph` or `cph`, is refused: average marginal
effects on a proportional-hazards fit are on an ambiguous survival or
hazard scale, with unreliable standard errors. A `flexsurvreg` fit has
no AME either: the mean survival time of a parametric model extrapolates
beyond the follow-up, and can be infinite (a log-logistic with a shape
of 1 or less). The RMST stops at `tau`.

The AME of a `survreg` fit is described in [What the table
shows](#sec-what-the-table-shows).

## What the table shows

**Coefficient rows.** One row per coefficient, on the log-hazard scale
for a Cox model and on the scale of the survival time (its log for the
log-scale distributions) for `survreg`. Under `exponentiate = TRUE`, Cox
models give hazard ratios and the log-scale distributions of `survreg`
give time ratios. Identity-scale distributions are left untouched. What
a `flexsurvreg` fit gives depends on its distribution: time ratios for
`"weibull"`, `"lnorm"`, `"llogis"`, `"gengamma"`, `"gengamma.orig"`,
`"genf"` and `"genf.orig"`, hazard ratios for `"exp"`, `"weibullPH"` and
`"gompertz"`. The covariates of a `"gamma"` act on its rate: the column
is headed `exp(B)`, by which the survival time is divided, and the note
says so. `flexsurvspline()` gives hazard ratios under `scale = "hazard"`
and odds ratios under `scale = "odds"`, and `scale = "normal"` is
refused. A user-defined distribution is headed `exp(B)`. The parameters
of the distribution are given in the note.

**Average marginal effects of a `survreg` fit.** They are taken on the
predicted median survival time, in the unit of the outcome, and the note
says so. Stata's `margins` takes the same quantity by default after
`streg`. The median exists for every distribution, where the mean can be
infinite. With \\\eta\\ the linear predictor and \\\sigma\\ the scale,
it is \\\exp(\eta)\\ for a log-normal or a log-logistic distribution and
\\\exp(\eta) (\ln 2)^\sigma\\ for a Weibull, an exponential or a
Rayleigh one. `predict(type = "response")` gives \\\exp(\eta)\\ for all
of them, which for a Weibull is the 63rd percentile. A distribution of
the outcome itself (`"gaussian"`, `"logistic"`, `"t"`, `"extreme"`) has
its AME on the median of the latent (uncensored) outcome. The standard
errors use the delta method on the coefficients and the logarithm of the
scale, with the variance the table reports. With
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html), each
observation has the scale of its stratum. The AME of a factor that is
also the stratum (`sex + strata(sex)`) is its total effect on the
median, through the linear predictor and the scale. A variable that only
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html) holds has no
row. The median is not defined in a stratum the data do not have, and
the AME cells stay empty, with a warning, for a predictor whose change
leads there: a number in
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html), to be
written `factor(sex)` unless it is coded 0 and 1, and a level of `sex`
in `strata(sex, site)` when a site lacks it. An offset is counted.

**Absolute effects.** The RMST difference and the risk difference are
computed by g-computation (regression standardization): the survival
curve of every subject is predicted under each level of the predictor,
the other covariates kept as observed, the curves are averaged, and the
two standardized curves are integrated up to `tau` (RMST) or read at
`at_time` and complemented (risk). A variable has its rows also when
only an interaction has it (`sex` in `age + age:sex`). For a numeric
predictor, the difference is that of one more unit of the variable
itself, also when the formula transforms it (`log(age)`, `poly(age, 2)`,
`I(age - mean(age))`): it stands where the AME of such a term does. A
term that one more unit leaves without a value past its last break
(`cut(age, 3)`), or whose value depends on the other rows (`rank(age)`),
has none, and the note says so. The standard errors and intervals come
from a nonparametric bootstrap of `boot_n` replicates, and a weighted
fit averages the curves with its weights. What a replicate draws follows
the inference of the table. When it is grouped (a `cluster` with a
robust `vcov`, or the fit's own `cluster`), whole clusters are drawn
with all their rows. Otherwise, integer weights under the model variance
count subjects, and the subjects the rows stand for are drawn, as if the
rows were replicated. In every other case rows are drawn, each with its
weight: so for a
[`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) fit with
non-integer weights, the standard errors of the coefficients stay those
of the model while the bootstrap draws rows. Weights are never estimated
again, so the uncertainty of weights estimated beforehand (propensity
scores) is not counted. For `coxph`, the columns are defined for
right-censored single-record fits.
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html) is supported:
standardization keeps each subject's own stratum baseline, and the note
says so. A `cph` fit has the columns of the
[`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) of the same
call at its own coefficients, `strat()` read as
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html) and the knots
of `rcs()` held at those of the fit; `cph()` stops its iterations
earlier than [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
(`eps = 1e-4`), so the two may differ in the last digits. For `survreg`,
`flexsurvreg` and `flexsurvspline`, the curves of the fitted
distribution are standardized directly, covariates on ancillary
parameters (`anc`) included. A `flexsurvreg` fit is refitted for each
replicate from its call, which takes minutes for 1000 replicates of a
distribution with three parameters or more: lower `boot_n` while the
table is being prepared.

**Fit statistics.** By default, `n`, the number of events and `AIC` for
Cox fits; see [Fit statistics](#sec-fit-statistics) below.

## Standard errors, degrees of freedom and intervals

The coefficients are tested by Wald z. The standard errors of a
`flexsurvreg` fit do not depend on the units of the predictors. Those
the fit prints do: they are wrong for a predictor that takes large
values, such as an income in francs.

A robust `vcov` is the cluster sandwich of each class:

- `coxph`: `"CR0"`, the Lin-Wei grouped-dfbeta sandwich, the variance of
  `coxph(cluster = )`.

- `cph`: `"CR0"`, from
  [`rms::robcov()`](https://rdrr.io/pkg/rms/man/robcov.html), which
  needs the fit's `x = TRUE, y = TRUE`. The weights, which `robcov()`
  leaves out, are counted. A weighted fit already passed through
  `robcov()` or `bootcov()` keeps the variance without them, and a
  warning says so. A `cph` fit with a
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term
  already has this sandwich, which the default `vcov` reports and the
  note names. Load rms for it: `cph()` does not recognize `strat()` or
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) written
  with a prefix
  ([`rms::strat()`](https://rdrr.io/pkg/rms/man/rms.trans.html)), and a
  warning says so.

- `survreg`: `"CR0"`, the variance of
  `survreg(cluster = , robust = TRUE)`, and `"CR1"`, which scales it by
  \\G/(G-1)\\, `G` the number of clusters.

The Lin-Wei and `robcov()` sandwiches have no small-sample factor, hence
`"CR0"` alone; the other `CR*` tokens are refused rather than mapped.
For a censored `coxph` fit, `cluster` has one entry per subject.

Hierarchical comparison (`nested = TRUE`). Nested Cox fits, and nested
`survreg` fits, are compared by likelihood-ratio test,
`c("lrt_change", "p_change")`. Under `"CR0"` or, for `survreg`, `"CR1"`,
and for `survreg(robust = TRUE)`, the change test is the Wald chi-square
of the added coefficients on the robust matrix. A Cox model without a
coefficient (`~ 1`, or
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html) alone) can be
the first model of the hierarchy: its column shows the fit statistics,
and the next model its likelihood-ratio test against it. Alone, it is
refused, since it has no row to show. See [Hierarchical (nested) model
comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

Cox fits default to `c("nobs", "n_events", "aic")`: the number of events
is reported beside `n`. `survreg` and `flexsurvreg` fits default to
`c("nobs", "aic")`. On request:

- `"concordance"`: Harrell's C of a `coxph` fit, the value
  [`summary()`](https://rdrr.io/r/base/summary.html) reports. When the
  row is shown, the concordance leaves the note, which otherwise gives
  it with its standard error. `cph` fits have no concordance row or
  note.

- `"sigma"`: for `survreg`, the scale \\\sigma\\ of the model, blank
  when strata give one scale per stratum. When the row is shown, the
  scale leaves the note, which then names the distribution alone. Asked
  for in a table where every `survreg` fit is stratified, it is refused.
  See
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## Tied event times and the survival estimands

A Cox model has to decide what to do when several events share the same
time, and
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
decides with `ties = "efron"` by default. The absolute estimands do not
make a second decision: the baseline hazard behind the RMST-difference
and risk-difference columns follows the tie-handling convention of the
fit, as
[`survival::survfit()`](https://rdrr.io/pkg/survival/man/survfit.html)
and
[`survival::basehaz()`](https://rdrr.io/pkg/survival/man/basehaz.html)
do. A `ties = "breslow"` fit gives a Breslow baseline; the default Efron
fit gives an Efron baseline. The hazard-ratio column and the RMST column
thus come from the same likelihood. To change the convention, change the
fit.

The number of ties alone does not say whether the choice matters. What
governs it is the fraction of tied events within the risk set, together
with the effect size and the spread of the covariates: a large risk set
dilutes a tied block, a small one (fine strata, matched or nested
case-control designs) does not. A file with hundreds of tied days can be
insensitive to the convention while a small stratified one with a
handful of ties is not.

The approximations are all biased at finite sample size and agree
asymptotically. Efron's has a much smaller small-sample bias
(Hertz-Picciotto & Rockhill 1997), which makes it the default. Efron
(1977), after Peto, expected the choice to make little difference in
practice.

## What is refused, and why

- The AME columns for `coxph` and `cph` (see [Engines](#sec-engines)),
  and for `flexsurvreg`.

- The RMST and risk-difference columns for a `flexsurvreg` fit with
  background hazards (`bhazard`), whose curves are of relative survival,
  with right truncation (`rtrunc`) or with a user-defined distribution,
  for a `cph` fit with the variance of `robcov()`, `bootcov()` or
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html), which
  the bootstrap would not follow (give the fit without it, with
  `vcov = "CR0"` and `cluster`), for a `coxph` fit with time-transform
  `tt()` terms, for a stratified `survreg` fit, whose per-stratum scale
  parameters are not standardized (refit without
  [`strata()`](https://rdrr.io/pkg/survival/man/strata.html)), and for a
  `coxph` fit with a
  [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) term,
  whose random effect the estimand would ignore.

- The objects that inherit from `coxph` or `survreg` without being that
  model:
  [`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html)
  fits, multi-state `coxph` fits, `coxph` fits with a
  [`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html) or a
  non-sparse
  [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) term, and
  [`survey::svysurvreg()`](https://rdrr.io/pkg/survey/man/svysurvreg.html)
  fits.

- `"rmst"` columns without `tau`, and `"risk_diff"` columns without
  `at_time`.

- `HC*`, `"bootstrap"` and `"jackknife"` for every class, and the `CR*`
  tokens other than the one estimator of the class.

- `standardized` for every class of this family.

## References

Efron, B. (1977). The efficiency of Cox's likelihood function for
censored data. *Journal of the American Statistical Association*,
72(359), 557-565.

Hertz-Picciotto, I. & Rockhill, B. (1997). Validity and efficiency of
approximation methods for tied survival times in Cox regression.
*Biometrics*, 53(3), 1151-1156.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md)
for
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html);
the [Survival regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-survival.html)
article.

## Examples

``` r
# \donttest{
if (requireNamespace("survival", quietly = TRUE)) {
  library(survival)
  lung$sex <- factor(lung$sex, labels = c("Male", "Female"))
  fit <- coxph(Surv(time, status) ~ age + sex, data = lung)
  print(table_regression(fit, exponentiate = TRUE))

  # RMST difference over the first year, from 200 bootstrap replicates.
  set.seed(1)
  print(table_regression(fit, show_columns = c("b", "rmst", "rmst_ci"),
                         tau = 365, boot_n = 200))
}
#> Cox proportional hazards regression: Surv(time, status)
#> 
#>  Variable      │   HR      SE      95% CI       p   
#> ───────────────┼────────────────────────────────────
#>  age           │    1.02  0.01  [1.00, 1.04]   .065 
#>  sex:          │                                    
#>    Male (ref.) │     –     –         –         –    
#>    Female      │    0.60  0.10  [0.43, 0.83]   .002 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n             │  228                               
#>  Events        │  165                               
#>  AIC           │ 1489.7                             
#> 
#> Note. Cox proportional hazards regression. Concordance C = 0.60 (SE = 0.03). Coefficients exponentiated and displayed as HR; SE on the HR scale (delta method); CI bounds exponentiated (asymmetric). Std. errors: classical (Fisher information). HR = hazard ratio; CI = confidence interval; AIC = Akaike information criterion.
#> Cox proportional hazards regression: Surv(time, status)
#> 
#>  Variable      │    B     dRMST (365)      95% CI     
#> ───────────────┼──────────────────────────────────────
#>  age           │    0.02        -1.31  [-2.79,  0.17] 
#>  sex:          │                                      
#>    Male (ref.) │     –            –          –        
#>    Female      │   -0.51        38.44  [15.13, 61.75] 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n             │  228                                 
#>  Events        │  165                                 
#>  AIC           │ 1489.7                               
#> 
#> Note. Cox proportional hazards regression. Concordance C = 0.60 (SE = 0.03). Std. errors: classical (Fisher information). dRMST = difference in restricted mean survival time over [0, 365]; adjusted by g-computation from the fitted model, SEs by nonparametric bootstrap (200 replicates). CI = confidence interval; AIC = Akaike information criterion.
# }
```
