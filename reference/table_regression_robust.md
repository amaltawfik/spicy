# Robust, IV, quantile and panel models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the fits of
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
and
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html),
the instrumental-variable and censored models of
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html), the quantile
regressions of
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html), the
fixed-effects estimators of `fixest` (`feols()`, `feglm()`, `fepois()`,
`femlm()`, `fenegbin()`), and the linear panel models of
[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) (see *Panel models
(plm)*). The `estimatr` and `fixest` fits carry the variance they were
computed with, and the table reports it unchanged.
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) has an
estimator family of its own, chosen through `vcov`. Absorbed fixed
effects render as a `Fixed effects:` block at the top of the fit
statistics.

The estimators that resist outlying observations,
[`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html),
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
and
[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html),
are linear and generalized linear models: they are documented on
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Usage

    table_regression(
      models,
      vcov = "classical",
      cluster = NULL,
      show_fit_stats = NULL,
      ...  # the arguments of every class: see ?table_regression
    )

This family has no argument of its own. The other arguments are
documented in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the values they take for these models are listed below.

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- | classical (the fit's own) |
| `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- | classical (the fit's own) |
| `ivreg` | [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- | classical, HC0, HC1, CR0-CR3, CR1S |
| `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- | classical, CR1 |
| `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- | classical (= nid), nid, iid, ker, rank, bootstrap |
| `fixest` | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html) | yes (no for a GLM with fixed effects or an IV fit without exogenous regressor) | OR / IRR (link) | \- | classical (the fit's own) |
| `plm` | [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) | yes (no for an IV fit) | \- | Random effects (random-effects model) | classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Robust, IV, quantile, panel")`.

The AME is refused for a `fixest` GLM with fixed effects (`feglm()`,
`fepois()`, `femlm()`, `fenegbin()`, whatever the family):
marginaleffects, which computes it, cannot take into account the
uncertainty of the fixed effects. It is refused too for a `feols()` with
fixed effects fitted with `lean = TRUE`, which marginaleffects cannot
predict from (re-estimate it with `lean = FALSE`), and for an
instrumental-variables `feols()` without exogenous regressor
(`y ~ 1 | x ~ z`), whose endogenous regressors fixest's
[`predict()`](https://rdrr.io/r/stats/predict.html) leaves out of a
prediction on new data. Other `feols()` fits and a GLM without fixed
effects have it. The AME of a factor in `i()` sits on the rows of its
coefficients, against the reference `i()` gives them (`ref =`). A level
of a factor in `i()`, or a numeric variable that `i()` enters as
categories, with no coefficient row gets no AME, nor does a factor that
`i()` enters only in an interaction.

## What the table shows

**Coefficient rows.** One row per coefficient, with the standard errors
the fit carries (`estimatr`, `fixest`) or those of the `vcov` requested
(`rq`). The note names the estimator.

**Fixed effects.** `fixest` fits, and `estimatr` fits built with
`fixed_effects =`, disclose their absorbed fixed effects as a
`Fixed effects:` block at the top of the fit statistics: one Yes / No
row per factor, blank for the models without the concept in a mixed
table. Varying-slope-only factors (`Origin[[x]]`) absorb no intercept:
they read No when another model absorbs that factor, and add no row
otherwise. The block is on by default (`"fixed_effects"` in
`show_fit_stats`).

**Fit statistics.** See *Fit statistics* below.

## Values of the shared arguments

- `vcov`, `cluster`:

  `estimatr` and `fixest`: `"classical"` only, the variance the fit
  carries. `ivreg`: `"classical"`, `"HC0"`, `"HC1"`, `"CR0"`-`"CR3"` and
  `"CR1S"`. `tobit`: `"classical"` and `"CR1"`, as for `survreg`. `rq`:
  its own estimator family. `plm`: `"classical"`, `"CR0"`-`"CR3"` and
  `"CR1S"`, clustered on the individuals without `cluster`; see *Panel
  models (plm)*. See *Standard errors, degrees of freedom and
  intervals*.

- `show_fit_stats`:

  The defaults of each class, and the `"fixed_effects"`, `"within_r2"`
  and `"n_groups"` tokens; see *Fit statistics*.

- `exponentiate`:

  Odds or rate ratios for the GLM-family `fixest` fits, as the link
  says.

- `nested`:

  See *Standard errors, degrees of freedom and intervals*.

## Standard errors, degrees of freedom and intervals

**`estimatr` and `fixest`.** These fits carry the variance they were
computed with, estimatr's `se_type =` and whatever fixest's own `vcov`
interface produced, and spicy never overwrites it. A `vcov` request
other than `"classical"` is refused; set the estimator through the
fitting package instead: `se_type =` (with `clusters =`) for estimatr,
`vcov =` at estimation or in
[`summary()`](https://rdrr.io/r/base/summary.html) for fixest. The note
names their estimators as it names those of `lm`: fixest's "IID" and
estimatr's classical `se_type` are "classical (OLS)" ("(2SLS)" for an
instrumented fit, "(Fisher information)" for `fepois` and `feglm`), a
cluster variance is "cluster-robust" with its clusters, and Newey-West,
Driscoll-Kraay and Conley keep their names. With IID errors, fixest's
default small-sample correction
([`fixest::ssc()`](https://lrberge.github.io/fixest/reference/ssc.html))
multiplies the standard errors of a `feglm()` fit by sqrt((n - 1) / (n -
K)) over those of its [`glm()`](https://rdrr.io/r/stats/glm.html) twin
with the fixed effects as dummies (a `feols()` fit already matches
[`lm()`](https://rdrr.io/r/stats/lm.html)), and
`summary(fit, ssc = fixest::ssc(K.adj = FALSE))` gives the
[`glm()`](https://rdrr.io/r/stats/glm.html) values. Their t tests use
the degrees of freedom the fit carries (`fit$df` for estimatr,
`fixest::degrees_freedom(fit, "t")` for fixest), which
`show_columns = "df"` prints in a column.

**[`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html).** Its own
estimator family, not the sandwich vocabulary:

- `"classical"` resolves to the heteroskedasticity-robust `"nid"`
  sandwich (Hendricks-Koenker, Hall-Sheather bandwidth), quantreg's own
  large-sample default and the analog of Stata's `vce(robust)`.

- `"iid"`: the Koenker-Bassett homoskedastic estimator, as Stata's
  `vce(iid)`.

- `"ker"`: the Powell kernel sandwich.

- `"rank"`: rank-score inversion, which gives intervals only: the SE, t
  and p cells render as dashes, and the AME columns, which need a
  variance matrix, are refused.

- `"bootstrap"`: quantreg's native `boot.rq` (`bsmethod = "xy"`). With
  `cluster =`, the wild gradient cluster bootstrap of Hagemann (2017),
  the route available for clustered data with `rq`. With very few
  clusters, its standard errors read against normal critical values
  reject too often (Hagemann 2017). A weighted `rq` fit refuses it: the
  resamplers do not carry the weights.

`cluster` with any other `rq` estimator is refused.

**[`AER::ivreg`](https://rdrr.io/pkg/AER/man/ivreg.html).** The
sandwiches of an `lm`, where two engines agree on them: `"HC0"` and
`"HC1"` from
[`sandwich::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html),
and with `cluster`, `"CR0"`-`"CR3"` from
[`clubSandwich::vcovCR()`](http://jepusto.github.io/clubSandwich/reference/vcovCR.md)
with Satterthwaite degrees of freedom, and `"CR1S"` with `t(G - 1)`. All
match
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
on the same model (`"CR1S"` its `se_type = "stata"`). `"HC2"`-`"HC5"`
are refused: they weight each residual by a leverage, which two-stage
least squares does not define uniquely, and
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
use different hat values (standard errors about 0.1 to 0.3 percent
apart). `"bootstrap"` and `"jackknife"` are refused: they refit an
[`lm()`](https://rdrr.io/r/stats/lm.html). `df` of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
sets the reference distribution of the tests. `df = Inf` gives the z
tests of Stata's `ivregress`, but not its standard errors: Stata's
variance has no small-sample factor, so they are those of
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) times
\\\sqrt{(N-k)/N}\\. An estimatr fit with `clusters` takes
`df = "clusters"`, `G - 1` on its own clusters; `rlm` and `glmrob` take
`Inf` or a number only, `lmrob` also `"residual"`, and `rq` refuses `df`
under `vcov = "rank"`.

**[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html).** A `tobit`
fit is a `survreg` model, and takes the same estimator: `"CR1"` from
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html),
the CR0 sandwich scaled by \\G/(G-1)\\, `G` the number of clusters. The
other `CR*` tokens and `HC*` are refused. Under `"CR1"`, a nested
hierarchy is tested by the Wald chi-square of the added coefficients on
the robust matrix. The RMST and risk-difference columns of `survreg` are
refused for it: a tobit models a censored response, not a time to event.
Its AME is computed on the latent (uncensored) outcome, whose mean is
the linear predictor, and the note says so.

**Hierarchical comparison** (`nested = TRUE`). A quantile hierarchy gets
`c("f_change", "p_change")`, the Wald-type test
[`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html)
reports, under `"nid"` and `"rank"`; under `"iid"` and `"ker"` it is a
Wald F of the added coefficients, and under `"bootstrap"` a Wald
chi-square. A `fixest` hierarchy is compared by likelihood-ratio test; a
fit estimated with a non-iid vcov gets a Wald F when its coefficient
tests are t (`feols`, and `feglm` with a family whose dispersion is
estimated) and a Wald chi-square when they are z (`fepois`, `femlm`,
`fenegbin`, and `feglm` with the binomial or Poisson family). See
*Hierarchical (nested) model comparison* in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

`lm_robust` defaults to `c("nobs", "r2", "adj_r2")`, `iv_robust` to
`"nobs"` alone, and an IV
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
shows neither R-squared nor AIC: the 2SLS R-squared is not the classical
one. Asked for, it is the R-squared of `ivreg()`, on the structural
residuals. The AIC and BIC of a `fixest` model are those of its
[`lm()`](https://rdrr.io/r/stats/lm.html),
[`glm()`](https://rdrr.io/r/stats/glm.html) or
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) twin with
the fixed effects as dummies; see
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
A
[`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html)
fit shows its theta after `n`, and a Gaussian
[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html) fit its scale
`"sigma"`.

- `"fixed_effects"`: the `Fixed effects:` block, on by default.

- `"within_r2"`: the R-squared of the model with the fixed effects
  partialed out, a default for `feols` except an IV one, on request for
  `estimatr`. A `fixest` GLM reports the R-squared of the same
  [`glm()`](https://rdrr.io/r/stats/glm.html) instead: the deviance
  R-squared (`"r2_deviance"`) for a Gaussian, Gamma, inverse Gaussian or
  Tweedie family, McFadden's, fixest's `pr2`, for a Poisson, binomial or
  negative binomial one. A quasi family has none by default. A Poisson,
  binomial or negative binomial fit with weights or an offset shows the
  value of the same [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) model,
  whose null model keeps the weights and the offset: fixest's own null
  model does not. A fit made with `lean = TRUE` has no fitted values: it
  has no deviance R-squared, and no McFadden's with weights or an
  offset.

- `"n_groups"`: one `Groups (<factor>)` row per absorbed factor, on
  request.

Named in the call, `"fixed_effects"`, `"within_r2"` and `"n_groups"` are
refused when no model of the table absorbs fixed effects, a `fixest` fit
without `| fe` included. `"within_r2"` is refused too when no model of
the table has a value for it (an IV `feols()`, a GLM-family `fixest`
fit).

## Panel models (plm)

[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) fits with
`model = "pooling"`, `"within"` (individual, time or two-way effects),
`"random"` (`random.method` `"swar"`, the default, `"amemiya"`,
`"walhus"` or `"nerlove"`), `"fd"` and `"between"`, with or without
instruments in a two-part formula (`y ~ x | z`; `inst.method = "bvk"` or
`"baltagi"`).

- The tests are those of `summary.plm()`: t on the residual df for the
  least-squares estimators, z for a random-effects model and for any
  model with instruments.

- A within model has no constant, and its effects render in the
  `Fixed effects:` block, on the rows of a `fixest` column. A
  random-effects model shows its variance components in a
  `Random effects:` block, without standard errors (they are
  method-of-moments estimates), and the ICC, Stata's rho. The note names
  the method. Stata's default `xtreg, re` estimates the variance of the
  individual effects otherwise in an unbalanced panel: the two agree in
  a balanced panel only.

- `n` counts the observations, the between model included, and
  `"n_groups"` (a default) the individuals and periods of the effects.

- The R-squared of each model is the one Stata prints: that of the
  regression fitted for pooled, first-difference and between models,
  `"within_r2"` for a within model, `"overall_r2"` for a random-effects
  model. `"within_r2"`, `"between_r2"` and `"overall_r2"` are Stata's
  three R-squared of a within, random-effects or between model, and
  `"r2"` of a within model is that of the model with the fixed effects
  as dummies, as fixest's. A random-effects or instrumented model has no
  `"r2"`, a within model no `"adj_r2"`.

- `"CR0"` is the Arellano sandwich, `"CR1"` scales it by \\G/(G-1)\\,
  and `"CR1S"` by \\G/(G-1) \cdot (N-1)/(N-K)\\, `K` counted as Stata's
  `xtreg, fe vce(cluster)` and fixest's default count it: the constant
  Stata reports, and the effects not nested in the clusters. `"CR2"` and
  `"CR3"` are those of clubSandwich. The least-squares estimators test
  on `t(G - 1)` under `"CR1S"` and on Satterthwaite's df under the
  others. `cluster` takes the index variables, a variable the
  individuals are nested in, or a vector on the rows of the data.

- A regressor the transformation removes (constant within an individual
  for a within or first-difference model) is shown with a dash and named
  in the note, with a warning. A first-difference model on a panel with
  gaps in time is said to difference across the gaps.

- The AME uses the variance matrix of the table. Under `"CR0"` to
  `"CR3"` it is tested on the Satterthwaite df of its own contrast, as
  each coefficient is on its own. It is refused for a model with
  instruments.

- Weights (`weights =`): a pooled model is the weighted
  [`lm()`](https://rdrr.io/r/stats/lm.html), with its R-squared and
  adjusted R-squared. A within model is the weighted fixed-effects model
  when its weights do not vary within an individual (within a period for
  time effects, across the rows for two-way effects), with the R-squared
  and the within R-squared of the weighted model with the effects as
  dummies, fixest's `r2` and `wr2`. `"between_r2"` and `"overall_r2"`
  have no reference under weights and stay empty. The cluster-robust
  variances are the weighted ones: `"CR0"` to `"CR3"` and `"CR1S"` of a
  pooled model are those of the weighted
  [`lm()`](https://rdrr.io/r/stats/lm.html); a within model takes
  `"CR1S"` alone, fixest's (clubSandwich, which gives the Satterthwaite
  df of `"CR0"` and `"CR1"` and the adjustment of `"CR2"` and `"CR3"`,
  reads a panel model without its weights). The AME averages with the
  weights. Refused: rows of weight 0, which plm counts in n and in the
  residual df; a within model whose weights vary within its groups (plm
  removes the unweighted means: fit `fixest::feols(weights = )`);
  weighted between, first-difference and random-effects models.

Refused, each by name: `"HC0"`-`"HC5"` (the heteroskedasticity-robust
variance of a panel is the cluster-robust variance by individual; use
`"CR1S"`), `"bootstrap"` and `"jackknife"`, any robust variance of a
between model or of a model with random individual and time effects,
`"CR2"` and `"CR3"` and clusters other than the index for a model with
instruments, `"CR0"` to `"CR3"` for a weighted within model, clustering
on two variables, `re_test`, `re_ci = "profile"`, `standardized`,
`nested = TRUE`, the weighted fits above, Hausman-Taylor models,
[`plm::pldv()`](https://rdrr.io/pkg/plm/man/pldv.html), nested effects,
three-part formulas, and the other estimators of plm (`pgmm()`,
`pvcm()`, `pggls()`, `pcce()`, `pmg()`).

## What is refused, and why

- Every `vcov` other than `"classical"` for `estimatr` and `fixest`
  fits: the variance is chosen at fit time (see above).

- For `rq`: `HC*`, since quantile regression has no working residuals or
  hat values (`"nid"` is the heteroskedasticity-robust estimator here, a
  sparsity-based quantile sandwich, not an HC variant); `CR*`, since
  there is no cluster-robust sandwich for it (use `"bootstrap"` with
  `cluster =`); and `"jackknife"`, whose leave-one-out form is
  inconsistent for quantiles: the quantile objective is not
  differentiable, so dropping one observation can move the fit
  discontinuously.

- `nested = TRUE` across two `fixest` fits that absorbed different fixed
  effects. fixest counts every absorbed level as an estimated parameter,
  so a test across two `| fe` structures measures the change in the
  absorbed effects together with the change in the coefficients, and the
  two cannot be separated. Hold the `| fe` part fixed across the
  hierarchy.

- The AME of a `fixest` GLM with fixed effects, of a `feols()` with
  fixed effects fitted with `lean = TRUE`, and of an
  instrumental-variables `feols()` without exogenous regressor (see
  *Engines*).

- A `fixest` fit with fixed effects only: it has no coefficient row to
  show.

- A `femlm()`, `fenegbin()` or `feNmlm()` fit called with `weights`:
  these functions ignore them, and the estimates are those of the model
  without weights. `fepois()`, `feglm()` and `feols()` take weights.

## References

Hagemann, A. (2017). Cluster-robust bootstrap inference in quantile
regression models. *Journal of the American Statistical Association*,
112(517), 446-456.
[doi:10.1080/01621459.2016.1148610](https://doi.org/10.1080/01621459.2016.1148610)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families; the
[Robust, IV, quantile and panel regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
article.

## Examples

``` r
if (requireNamespace("quantreg", quietly = TRUE)) {
  fit <- quantreg::rq(wellbeing_score ~ age + sex, tau = 0.5,
                      data = sochealth)
  print(table_regression(fit))

  # The homoskedastic estimator instead of the default "nid".
  print(table_regression(fit, vcov = "iid"))
}
#> Warning: Solution may be nonunique
#> Quantile regression (τ = 0.50): wellbeing_score
#> 
#>  Variable        │    B       SE       95% CI        p   
#> ─────────────────┼───────────────────────────────────────
#>  (Intercept)     │    65.63  1.98  [61.74, 69.52]  <.001 
#>  age             │     0.05  0.04  [-0.02,  0.12]   .187 
#>  sex:            │                                       
#>    Female (ref.) │      –     –          –          –    
#>    Male          │     3.96  1.09  [ 1.83,  6.09]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │  1200                                 
#>  AIC             │ 10082.1                               
#> 
#> Note. Quantile regression (τ = 0.50). Std. errors: quantile sandwich (nid, Hall-Sheather). CI = confidence interval; AIC = Akaike information criterion.
#> Quantile regression (τ = 0.50): wellbeing_score
#> 
#>  Variable        │    B       SE       95% CI        p   
#> ─────────────────┼───────────────────────────────────────
#>  (Intercept)     │    65.63  1.89  [61.93, 69.34]  <.001 
#>  age             │     0.05  0.04  [-0.02,  0.12]   .168 
#>  sex:            │                                       
#>    Female (ref.) │      –     –          –          –    
#>    Male          │     3.96  1.04  [ 1.92,  6.00]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │  1200                                 
#>  AIC             │ 10082.1                               
#> 
#> Note. Quantile regression (τ = 0.50). Std. errors: quantile (iid). CI = confidence interval; AIC = Akaike information criterion.
```
