# Supported models of table_regression()

`table_regression_models()` returns the registry of model classes
supported by
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
one row per engine, with each class's family, average-marginal-effects
estimand, `exponentiate` semantics, labeled table blocks, accepted
`vcov` values and fit statistics. The same registry drives the table of
this page and those of the family pages, so the published list cannot
drift from the code.

This page is the overview: the table of every supported class, the rules
all classes share, and the page of each family, which gives its
arguments, the values the shared arguments take for it, and what it
refuses.

If a class is not listed: fit the model and call `table_regression(fit)`
anyway – unsupported classes error with a clear message naming the
supported set. Feature requests are welcome on the issue tracker.

A class listed here does not cover the objects that inherit from it
without being that model. These are refused by name: `clogit`,
multi-state `coxph`, `coxph` with a `pspline()` or a non-sparse
`frailty()` term, `svysurvreg`, `mlm` (an
[`lm()`](https://rdrr.io/r/stats/lm.html) with a matrix response),
`aov`, `nlme`, `gnls`, the `lme` and `gam` parts of a
[`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) fit, and the
[`rms::Rq()`](https://rdrr.io/pkg/rms/man/Rq.html) and
[`rms::Gls()`](https://rdrr.io/pkg/rms/man/Gls.html) wrappers.

## Usage

``` r
table_regression_models()
```

## Value

A data frame with one row per supported engine and columns `family`,
`class`, `engine`, `ame`, `exponentiate`, `blocks`, `vcov` (the values
of `vcov` the class accepts), `df` (the values of `df` the class
accepts, `none` with the reason otherwise), `ame_re` (the values of
`ame_re` the class takes for a fit with random effects, its default
first; `-` for a class without random effects), `fit_stats_default` (the
fit-statistic rows of a one-model table under the default
`show_fit_stats`, in their order) and `fit_stats` (the tokens of
`show_fit_stats` that give a row for one model; the change tokens, which
need `nested = TRUE`, are not listed). A parenthesis in a cell gives the
fits an item is limited to.

## Supported classes

|  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|
| Family | Class | Engine | AME | Exponentiate | Blocks | vcov |
| Linear and generalized linear | `lm` | [`stats::lm()`](https://rdrr.io/r/stats/lm.html) | yes | \- | \- | classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife |
| Linear and generalized linear | `glm` | [`stats::glm()`](https://rdrr.io/r/stats/glm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| Linear and generalized linear | `negbin` | [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) | yes | IRR | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| Linear and generalized linear | `brglmFit` | `stats::glm(method = brglm2::brglmFit)` | yes | OR / IRR / RR / MR (link) | \- | classical |
| Linear and generalized linear | `logistf` | [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html) | yes | OR | \- | classical |
| Linear and generalized linear | `flic` | [`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html) | no | OR | \- | classical |
| Linear and generalized linear | `flac` | [`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html) | yes | OR | \- | classical |
| Linear and generalized linear | `rlm` | [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) | yes | \- | \- | classical |
| Linear and generalized linear | `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | no | \- | \- | classical |
| Robust, IV, quantile, panel | `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- | classical (the fit's own) |
| Robust, IV, quantile, panel | `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- | classical (the fit's own) |
| Robust, IV, quantile, panel | `ivreg` | [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- | classical, HC0, HC1, CR0-CR3, CR1S |
| Robust, IV, quantile, panel | `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- | classical, CR1 |
| Robust, IV, quantile, panel | `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- | classical (= nid), nid, iid, ker, rank, bootstrap |
| Robust, IV, quantile, panel | `fixest` | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html) | yes (no for a GLM with fixed effects or an IV fit without exogenous regressor) | OR / IRR (link) | \- | classical (the fit's own) |
| Mixed effects | `lmerMod` | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) | yes | \- | Random effects | classical, CR0-CR3 |
| Mixed effects | `glmerMod` | [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) | yes | OR / IRR (link) | Random effects | classical |
| Mixed effects | `glmmTMB` | [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) | yes (no for the ordinal family or a REML fit) | link-dependent (IRR for count families, OR for ordinal logit) | Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family) | classical, CR0, CR1 (classical only for REML or the ordinal family) |
| Mixed effects | `lme` | [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) | yes | \- | Random effects | classical, CR0-CR3 (classical only with contrasts other than the session's) |
| Mixed effects | `gls` | [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) | yes | \- | \- | classical |
| Ordinal | `polr` | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) | per category | OR (logit) | Thresholds | classical, CR1 |
| Ordinal | `clm` | [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | per category | OR (logit) | Thresholds; Non-proportional effects (nominal =); Scale effects (scale =) | classical, CR1 (classical only with scale or nominal terms) |
| Ordinal | `clmm` | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) | no | OR (logit) | Thresholds; Random effects | classical |
| Categorical | `multinom` | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) | per outcome | OR | per-outcome blocks | classical, CR1 |
| Categorical | `mlogit` | [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) | no | OR | per-alternative rows | classical, CR1 |
| Counts, two-part | `zeroinfl` | [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero-inflation | classical, CR1 (classical only for a negative-binomial part) |
| Counts, two-part | `hurdle` | [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero hurdle | classical, CR1 (classical only for a negative-binomial part) |
| Survival | `coxph` | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | RMST / risk diff | HR | \- | classical, CR0 |
| Survival | `survreg` | [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) | yes + RMST / risk diff | TR (log-scale distributions) | \- | classical, CR1 |
| Survival | `cph` | [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) | no | HR | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Survival | `flexsurvreg` | [`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html) | no | TR / HR (dist) | distribution parameters | classical |
| Survey-weighted | `svyglm` | [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) | yes (design-based) | OR / IRR | \- | classical (design-based) |
| Survey-weighted | `svyolr` | [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) | per category (design-based) | OR (logit) | Thresholds | classical (design-based) |
| Survey-weighted | `svycoxph` | [`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) | no | HR | \- | classical (design-based) |
| Population-averaged (GEE) | `geeglm` | [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical (the fit's own) |
| Additive, proportions, selection | `gam` | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) | yes | OR / IRR (link) | Smooth terms | classical, CR1 (classical only for an mgcv extended family other than nb) |
| Additive, proportions, selection | `betareg` | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) | yes | OR (mean link) | Precision (y ~ x \| z) | classical, CR1 |
| Additive, proportions, selection | `selection` | [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html) | no | \- | Error terms | classical |
| rms | `ols` | [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) | yes | \- | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| rms | `lrm` | [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | yes (per category for an ordinal outcome) | OR | Thresholds (ordinal outcome) | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| rms | `Glm` | [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) | yes | link-dependent | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Bayesian | `stanreg` | [`rstanarm::stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html), [`rstanarm::stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html) | yes (draws) | link-dependent | Random effects (if multilevel) | classical (the posterior) |
| Bayesian | `brmsfit` | [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) | yes (draws) | link-dependent | Random effects (if multilevel) | classical (the posterior) |

AME: whether the average-marginal-effects columns are available, and
what they estimate (`per category` for ordinal models, `per outcome` for
multinomial models, `yes (draws)` for Bayesian fits). Exponentiate: what
`exponentiate = TRUE` gives. Blocks: the labeled blocks of rows the
class adds below its coefficients. vcov: the values of `vcov` the class
accepts; see *Robust SE availability by model class* in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Pages by model family

- [table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md):
  `lmer`, `glmer`, `glmmTMB`, `lme` and `gls` fits.

- [table_regression_survival](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md):
  `coxph`, `survreg`, `cph` and `flexsurvreg` fits.

- [table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md):
  `polr`, `clm` and `clmm` fits.

- [table_regression_categorical](https://amaltawfik.github.io/spicy/reference/table_regression_categorical.md):
  `multinom` and `mlogit` fits.

- [table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md):
  `zeroinfl` and `hurdle` fits, and the zero-inflation, hurdle and
  dispersion blocks of `glmmTMB`.

- [table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md):
  `svyglm`, `svyolr` and `svycoxph` fits.

- [table_regression_bayesian](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md):
  `stanreg` and `brmsfit` fits.

- [table_regression_robust](https://amaltawfik.github.io/spicy/reference/table_regression_robust.md):
  `lm_robust`, `iv_robust`, `ivreg`, `tobit`, `rq` and `fixest` fits.

The linear and generalized linear models are documented on
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
itself. GEE fits are described below. The additive, beta-regression,
sample-selection and `rms` fits follow the rules of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
and the table above. The tokens of `show_columns` and `show_fit_stats`,
and the fit statistics of each class, are on
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

A sample-selection fit
([`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
`heckit()`, `treatReg()`) alone shows its two equations as column
groups, `Outcome` then `Selection`. Beside a model of another class,
each selection fit shows the same two groups, headed `<model>: Outcome`
and `<model>: Selection`, and its rows align by term with the other
models (an [`lm()`](https://rdrr.io/r/stats/lm.html) and the outcome
equation share the row of `educ`); its `Error terms`, n and AIC sit
under its first group. In a table of selection fits only, or under
`nested = TRUE`, each variable has its `selection` and `outcome` rows. A
factor or a logical predictor has a header, its levels and a reference
row. The `Error terms` block follows: \\\sigma\\ and \\\rho\\ for a
maximum-likelihood fit (\\\rho\\ alone for a binary outcome), the
inverse Mills ratio \\\lambda\\ followed by \\\sigma\\ and \\\rho\\
without standard errors for a two-step fit. Tests and intervals use the
t distribution with the residual df that
[`summary()`](https://rdrr.io/r/base/summary.html) uses. The note names
the standard errors, "classical (Fisher information)" for a
maximum-likelihood fit and "classical (two-step)" for a two-step fit,
and the number of cases with an observed outcome. A tobit-5 (switching
regression) fit is refused.

## Shared semantics (all classes)

- A robust `vcov` request is honored through the class's backend, or
  refused with an error that names the supported set; the footer names
  the estimator applied.

- `exponentiate = TRUE` is link-gated: it produces a labeled ratio (OR /
  IRR / HR / RR / MR / TR) only where the link warrants one.
  Identity-link fits warn and are left untouched; non-ratio links
  (probit, cauchit, inverse, ...) are refused with an error.

- Class-specific structure renders as labeled subordinate blocks of rows
  in the same table, each explained by a footer line.

- Fit statistics default to the family's field standard
  (`show_fit_stats` overrides; class-inappropriate tokens are rejected
  with a pointer to the right ones).

- Everything is available programmatically:
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html),
  `glance()`,
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

## Population-averaged (GEE) models

[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) fits
are read on their own terms: the sandwich standard errors the fit
computed (its `std.err =` option, clustered on its `id =`) are the
displayed inference – GEE is robust by construction, so spicy's `HC*`
and `CR*` tokens, the resamplers and `cluster` are refused with a
pointer to the fit options. Coefficients are population-averaged
(marginal) effects; the footer discloses the working correlation
structure with its estimated alpha. Wald z inference; `exponentiate`
follows the usual link gates (OR / IRR / RR). Default fit statistics
report the cluster structure (n, `Groups (<id>)`, largest cluster); the
quasi-likelihood information criteria `"qic"` / `"qicu"` (Pan 2001) and
the `"scale"` (dispersion) parameter are opt-in – there is no
likelihood, so AIC, pseudo-R-squared, `nested = TRUE`, and
`standardized` are refused. See the [GEE regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-gee.html)
article, and the population-averaged section of the [Mixed-effects
regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html)
article for the contrast with subject-specific mixed models.

## References

Pan, W. (2001). Akaike's information criterion in generalized estimating
equations. *Biometrics*, 57(1), 120-125.
[doi:10.1111/j.0006-341X.2001.00120.x](https://doi.org/10.1111/j.0006-341X.2001.00120.x)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the family pages listed under *Pages by model family*;
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md)
for the tokens of `show_columns` and `show_fit_stats`; the [Supported
models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.html)
and [Publication-ready regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
articles.

## Examples

``` r
table_regression_models()
#>                              family       class
#> 1     Linear and generalized linear          lm
#> 2     Linear and generalized linear         glm
#> 3     Linear and generalized linear      negbin
#> 4     Linear and generalized linear    brglmFit
#> 5     Linear and generalized linear     logistf
#> 6     Linear and generalized linear        flic
#> 7     Linear and generalized linear        flac
#> 8     Linear and generalized linear         rlm
#> 9     Linear and generalized linear         nls
#> 10      Robust, IV, quantile, panel   lm_robust
#> 11      Robust, IV, quantile, panel   iv_robust
#> 12      Robust, IV, quantile, panel       ivreg
#> 13      Robust, IV, quantile, panel       tobit
#> 14      Robust, IV, quantile, panel          rq
#> 15      Robust, IV, quantile, panel      fixest
#> 16                    Mixed effects     lmerMod
#> 17                    Mixed effects    glmerMod
#> 18                    Mixed effects     glmmTMB
#> 19                    Mixed effects         lme
#> 20                    Mixed effects         gls
#> 21                          Ordinal        polr
#> 22                          Ordinal         clm
#> 23                          Ordinal        clmm
#> 24                      Categorical    multinom
#> 25                      Categorical      mlogit
#> 26                 Counts, two-part    zeroinfl
#> 27                 Counts, two-part      hurdle
#> 28                         Survival       coxph
#> 29                         Survival     survreg
#> 30                         Survival         cph
#> 31                         Survival flexsurvreg
#> 32                  Survey-weighted      svyglm
#> 33                  Survey-weighted      svyolr
#> 34                  Survey-weighted    svycoxph
#> 35        Population-averaged (GEE)      geeglm
#> 36 Additive, proportions, selection         gam
#> 37 Additive, proportions, selection     betareg
#> 38 Additive, proportions, selection   selection
#> 39                              rms         ols
#> 40                              rms         lrm
#> 41                              rms         Glm
#> 42                         Bayesian     stanreg
#> 43                         Bayesian     brmsfit
#>                                                                                     engine
#> 1                                                                              stats::lm()
#> 2                                                                             stats::glm()
#> 3                                                                           MASS::glm.nb()
#> 4                                                    stats::glm(method = brglm2::brglmFit)
#> 5                                                                       logistf::logistf()
#> 6                                                                          logistf::flic()
#> 7                                                                          logistf::flac()
#> 8                                                                              MASS::rlm()
#> 9                                                                             stats::nls()
#> 10                                                                   estimatr::lm_robust()
#> 11                                                                   estimatr::iv_robust()
#> 12                                                                            AER::ivreg()
#> 13                                                                            AER::tobit()
#> 14                                                                          quantreg::rq()
#> 15 fixest::feols(), fixest::feglm(), fixest::fepois(), fixest::femlm(), fixest::fenegbin()
#> 16                                                                            lme4::lmer()
#> 17                                                                           lme4::glmer()
#> 18                                                                      glmmTMB::glmmTMB()
#> 19                                                                             nlme::lme()
#> 20                                                                             nlme::gls()
#> 21                                                                            MASS::polr()
#> 22                                                                          ordinal::clm()
#> 23                                                                         ordinal::clmm()
#> 24                                                                        nnet::multinom()
#> 25                                                                        mlogit::mlogit()
#> 26                                                                        pscl::zeroinfl()
#> 27                                                                          pscl::hurdle()
#> 28                                                                       survival::coxph()
#> 29                                                                     survival::survreg()
#> 30                                                                              rms::cph()
#> 31                                                                 flexsurv::flexsurvreg()
#> 32                                                                        survey::svyglm()
#> 33                                                                        survey::svyolr()
#> 34                                                                      survey::svycoxph()
#> 35                                                                       geepack::geeglm()
#> 36                                                                mgcv::gam(), mgcv::bam()
#> 37                                                                      betareg::betareg()
#> 38    sampleSelection::selection(), sampleSelection::heckit(), sampleSelection::treatReg()
#> 39                                                                              rms::ols()
#> 40                                                                              rms::lrm()
#> 41                                                                              rms::Glm()
#> 42                                            rstanarm::stan_glm(), rstanarm::stan_glmer()
#> 43                                                                             brms::brm()
#>                                                                               ame
#> 1                                                                             yes
#> 2                                                                             yes
#> 3                                                                             yes
#> 4                                                                             yes
#> 5                                                                             yes
#> 6                                                                              no
#> 7                                                                             yes
#> 8                                                                             yes
#> 9                                                                              no
#> 10                                                                            yes
#> 11                                                                            yes
#> 12                                                                            yes
#> 13                                                           yes (latent outcome)
#> 14                                                                            yes
#> 15 yes (no for a GLM with fixed effects or an IV fit without exogenous regressor)
#> 16                                                                            yes
#> 17                                                                            yes
#> 18                                  yes (no for the ordinal family or a REML fit)
#> 19                                                                            yes
#> 20                                                                            yes
#> 21                                                                   per category
#> 22                                                                   per category
#> 23                                                                             no
#> 24                                                                    per outcome
#> 25                                                                             no
#> 26                                                        yes (combined response)
#> 27                                                        yes (combined response)
#> 28                                                               RMST / risk diff
#> 29                                                         yes + RMST / risk diff
#> 30                                                                             no
#> 31                                                                             no
#> 32                                                             yes (design-based)
#> 33                                                    per category (design-based)
#> 34                                                                             no
#> 35                                                                            yes
#> 36                                                                            yes
#> 37                                                                            yes
#> 38                                                                             no
#> 39                                                                            yes
#> 40                                      yes (per category for an ordinal outcome)
#> 41                                                                            yes
#> 42                                                                    yes (draws)
#> 43                                                                    yes (draws)
#>                                                     exponentiate
#> 1                                                              -
#> 2                                 OR / IRR / RR / MR / HR (link)
#> 3                                                            IRR
#> 4                                      OR / IRR / RR / MR (link)
#> 5                                                             OR
#> 6                                                             OR
#> 7                                                             OR
#> 8                                                              -
#> 9                                                              -
#> 10                                                             -
#> 11                                                             -
#> 12                                                             -
#> 13                                                             -
#> 14                                                             -
#> 15                                               OR / IRR (link)
#> 16                                                             -
#> 17                                               OR / IRR (link)
#> 18 link-dependent (IRR for count families, OR for ordinal logit)
#> 19                                                             -
#> 20                                                             -
#> 21                                                    OR (logit)
#> 22                                                    OR (logit)
#> 23                                                    OR (logit)
#> 24                                                            OR
#> 25                                                            OR
#> 26                            IRR (count) + OR (logit zero part)
#> 27                            IRR (count) + OR (logit zero part)
#> 28                                                            HR
#> 29                                  TR (log-scale distributions)
#> 30                                                            HR
#> 31                                                TR / HR (dist)
#> 32                                                      OR / IRR
#> 33                                                    OR (logit)
#> 34                                                            HR
#> 35                                OR / IRR / RR / MR / HR (link)
#> 36                                               OR / IRR (link)
#> 37                                                OR (mean link)
#> 38                                                             -
#> 39                                                             -
#> 40                                                            OR
#> 41                                                link-dependent
#> 42                                                link-dependent
#> 43                                                link-dependent
#>                                                                                                                                                                                                                              blocks
#> 1                                                                                                                                                                                                                                 -
#> 2                                                                                                                                                                                                                                 -
#> 3                                                                                                                                                                                                                                 -
#> 4                                                                                                                                                                                                                                 -
#> 5                                                                                                                                                                                                                                 -
#> 6                                                                                                                                                                                                                                 -
#> 7                                                                                                                                                                                                                                 -
#> 8                                                                                                                                                                                                                                 -
#> 9                                                                                                                                                                                                                                 -
#> 10                                                                                                                                                                                                                                -
#> 11                                                                                                                                                                                                                                -
#> 12                                                                                                                                                                                                                                -
#> 13                                                                                                                                                                                                                                -
#> 14                                                                                                                                                                                                                                -
#> 15                                                                                                                                                                                                                                -
#> 16                                                                                                                                                                                                                   Random effects
#> 17                                                                                                                                                                                                                   Random effects
#> 18 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 19                                                                                                                                                                                                                   Random effects
#> 20                                                                                                                                                                                                                                -
#> 21                                                                                                                                                                                                                       Thresholds
#> 22                                                                                                                                                        Thresholds; Non-proportional effects (nominal =); Scale effects (scale =)
#> 23                                                                                                                                                                                                       Thresholds; Random effects
#> 24                                                                                                                                                                                                               per-outcome blocks
#> 25                                                                                                                                                                                                             per-alternative rows
#> 26                                                                                                                                                                                                                   Zero-inflation
#> 27                                                                                                                                                                                                                      Zero hurdle
#> 28                                                                                                                                                                                                                                -
#> 29                                                                                                                                                                                                                                -
#> 30                                                                                                                                                                                                                                -
#> 31                                                                                                                                                                                                          distribution parameters
#> 32                                                                                                                                                                                                                                -
#> 33                                                                                                                                                                                                                       Thresholds
#> 34                                                                                                                                                                                                                                -
#> 35                                                                                                                                                                                                                                -
#> 36                                                                                                                                                                                                                     Smooth terms
#> 37                                                                                                                                                                                                            Precision (y ~ x | z)
#> 38                                                                                                                                                                                                                      Error terms
#> 39                                                                                                                                                                                                                                -
#> 40                                                                                                                                                                                                     Thresholds (ordinal outcome)
#> 41                                                                                                                                                                                                                                -
#> 42                                                                                                                                                                                                   Random effects (if multilevel)
#> 43                                                                                                                                                                                                   Random effects (if multilevel)
#>                                                                           vcov
#> 1                      classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife
#> 2                            classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 3                            classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 4                                                                    classical
#> 5                                                                    classical
#> 6                                                                    classical
#> 7                                                                    classical
#> 8                                                                    classical
#> 9                                                                    classical
#> 10                                                   classical (the fit's own)
#> 11                                                   classical (the fit's own)
#> 12                                          classical, HC0, HC1, CR0-CR3, CR1S
#> 13                                                              classical, CR1
#> 14                           classical (= nid), nid, iid, ker, rank, bootstrap
#> 15                                                   classical (the fit's own)
#> 16                                                          classical, CR0-CR3
#> 17                                                                   classical
#> 18         classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 19 classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 20                                                                   classical
#> 21                                                              classical, CR1
#> 22                 classical, CR1 (classical only with scale or nominal terms)
#> 23                                                                   classical
#> 24                                                              classical, CR1
#> 25                                                              classical, CR1
#> 26                classical, CR1 (classical only for a negative-binomial part)
#> 27                classical, CR1 (classical only for a negative-binomial part)
#> 28                                                              classical, CR0
#> 29                                                              classical, CR1
#> 30                  classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 31                                                                   classical
#> 32                                                    classical (design-based)
#> 33                                                    classical (design-based)
#> 34                                                    classical (design-based)
#> 35                                                   classical (the fit's own)
#> 36   classical, CR1 (classical only for an mgcv extended family other than nb)
#> 37                                                              classical, CR1
#> 38                                                                   classical
#> 39                  classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 40                  classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 41                  classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 42                                                   classical (the posterior)
#> 43                                                   classical (the posterior)
#>                                                                                                                         df
#> 1                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 2                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 3                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 4                                                                                                    Inf, number, residual
#> 5                                                          none (the tests are those of the fit, profile tests without df)
#> 6                                                          none (the tests are those of the fit, profile tests without df)
#> 7                                                          none (the tests are those of the fit, profile tests without df)
#> 8                                                                                                              Inf, number
#> 9                                                                                                    Inf, number, residual
#> 10                                                                       Inf, number, residual, clusters (fit by clusters)
#> 11                                                                       Inf, number, residual, clusters (fit by clusters)
#> 12                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 13                                                                                Inf, number, clusters (vcov by clusters)
#> 14 Inf (vcov other than rank), number (vcov other than rank), residual (vcov other than rank), clusters (vcov by clusters)
#> 15                                                                       Inf, number, residual, clusters (fit by clusters)
#> 16                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 17                                                                                                   Inf, number, residual
#> 18                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 19                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 20                                                                                                   Inf, number, residual
#> 21                                                                                Inf, number, clusters (vcov by clusters)
#> 22                                                                                Inf, number, clusters (vcov by clusters)
#> 23                                                                                                             Inf, number
#> 24                                                                                Inf, number, clusters (vcov by clusters)
#> 25                                                                                Inf, number, clusters (vcov by clusters)
#> 26                                                                                Inf, number, clusters (vcov by clusters)
#> 27                                                                                Inf, number, clusters (vcov by clusters)
#> 28                                                                                Inf, number, clusters (vcov by clusters)
#> 29                                                                                Inf, number, clusters (vcov by clusters)
#> 30                                                                                Inf, number, clusters (vcov by clusters)
#> 31                                                                                                             Inf, number
#> 32                                                                                                   Inf, number, residual
#> 33                                                                                                             Inf, number
#> 34                                                                                                             Inf, number
#> 35                                                                                 Inf, number, clusters (fit by clusters)
#> 36                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 37                                                                                Inf, number, clusters (vcov by clusters)
#> 38                                                                                                   Inf, number, residual
#> 39                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 40                                                                                Inf, number, clusters (vcov by clusters)
#> 41                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 42                                                                                     none (a posterior has no Wald test)
#> 43                                                                                     none (a posterior has no Wald test)
#>                                                                                  ame_re
#> 1                                                                                     -
#> 2                                                                                     -
#> 3                                                                                     -
#> 4                                                                                     -
#> 5                                                                                     -
#> 6                                                                                     -
#> 7                                                                                     -
#> 8                                                                                     -
#> 9                                                                                     -
#> 10                                                                                    -
#> 11                                                                                    -
#> 12                                                                                    -
#> 13                                                                                    -
#> 14                                                                                    -
#> 15                                                                                    -
#> 16                                                          marginal, conditional, zero
#> 17                                                          marginal, conditional, zero
#> 18 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 19                                                          marginal, conditional, zero
#> 20                                                                                    -
#> 21                                                                                    -
#> 22                                                                                    -
#> 23                                                                                    -
#> 24                                                                                    -
#> 25                                                                                    -
#> 26                                                                                    -
#> 27                                                                                    -
#> 28                                                                                    -
#> 29                                                                                    -
#> 30                                                                                    -
#> 31                                                                                    -
#> 32                                                                                    -
#> 33                                                                                    -
#> 34                                                                                    -
#> 35                                                                                    -
#> 36                                                                                    -
#> 37                                                                                    -
#> 38                                                                                    -
#> 39                                                                                    -
#> 40                                                                                    -
#> 41                                                                                    -
#> 42                                                                          conditional
#> 43                                                                          conditional
#>                                                                                                                                                                                                                                                                                                                                                              fit_stats_default
#> 1                                                                                                                                                                                                                                                                                                                                                             nobs, r2, adj_r2
#> 2                                                                                                                                                                                                                                nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic (not quasi)
#> 3                                                                                                                                                                                                                                                                                                                                         nobs, theta, pseudo_r2_mcfadden, aic
#> 4                                                                                                                                                         nobs, pseudo_r2_tjur (binomial logit, binary outcome, maximum likelihood), pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), r2_deviance (Gaussian, Gamma, maximum likelihood), aic (maximum likelihood)
#> 5                                                                                                                                                                                                                                                                                                                                                                         nobs
#> 6                                                                                                                                                                                                                                                                                                                                                                         nobs
#> 7                                                                                                                                                                                                                                                                                                                                                                         nobs
#> 8                                                                                                                                                                                                                                                                                                                                                                         nobs
#> 9                                                                                                                                                                                                                                                                                                                                                                    nobs, aic
#> 10                                                                                                                                                                                                                                                                                                                      fixed_effects (with fixed_effects =), nobs, r2, adj_r2
#> 11                                                                                                                                                                                                                                                                                                                                                                        nobs
#> 12                                                                                                                                                                                                                                                                                                                                                                        nobs
#> 13                                                                                                                                                                                                                                                                                                                                                 nobs, sigma (Gaussian), aic
#> 14                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 15                                                                                                                                                                                        fixed_effects (with fixed effects), nobs, theta (negative binomial), r2 (feols, not IV), within_r2 (feols with fixed effects, not IV), pseudo_r2_mcfadden (GLM family), aic (not IV)
#> 16                                                                                                                                                                                                                                                                                                                  nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 17                                                                                                                                                                                                                                                          nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 18 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 19                                                                                                                                                                                                                                                                                                                  nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 20                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 21                                                                                                                                                                                                                                                                                                                                               nobs, pseudo_r2_mcfadden, aic
#> 22                                                                                                                                                                                                                                                                                                                                               nobs, pseudo_r2_mcfadden, aic
#> 23                                                                                                                                                                                                                                                                                                                                                    nobs, n_groups, aic, bic
#> 24                                                                                                                                                                                                                                                                                                                                               nobs, pseudo_r2_mcfadden, aic
#> 25                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 26                                                                                                                                                                                                                                                                                                                                        nobs, theta (negative binomial), aic
#> 27                                                                                                                                                                                                                                                                                                                                        nobs, theta (negative binomial), aic
#> 28                                                                                                                                                                                                                                                                                                                                                         nobs, n_events, aic
#> 29                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 30                                                                                                                                                                                                                                                                                                                                                         nobs, n_events, aic
#> 31                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 32                                                                                                                                                                                                                                                                                                                                                    nobs, weighted_nobs, aic
#> 33                                                                                                                                                                                                                                                                                                                                                         nobs, weighted_nobs
#> 34                                                                                                                                                                                                                                                                                                                                               nobs, weighted_nobs, n_events
#> 35                                                                                                                                                                                                                                                                                                                                            nobs, n_groups, max_cluster_size
#> 36                                                                                                                                                                      nobs, theta (nb()), phi (betar()), pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma, Tweedie), aic (not quasi)
#> 37                                                                                                                                                                                                                                                                                                                                         nobs, phi (constant precision), aic
#> 38                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#> 39                                                                                                                                                                                                                                                                                                                                                                    nobs, r2
#> 40                                                                                                                                                                                                                                                                                                              nobs, pseudo_r2_tjur (binary outcome), pseudo_r2_mcfadden, aic
#> 41                                                                                                                                                                                                                                           nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic
#> 42                                                                                                                                                                                                                                                                                                                                                              nobs, r2_bayes
#> 43                                                                                                                                                                                                                                                                                                                                                              nobs, r2_bayes
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      fit_stats
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, weighted_nobs (weighted fit), r2, adj_r2, omega2, sigma, rmse, f2, aic, aicc, bic, deviance, log_lik
#> 2                                                                                                                                                                                                                                                                                                                                nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), sigma, rmse, aic (not quasi), aicc (not quasi), bic (not quasi), deviance, log_lik (not quasi)
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, r2_deviance, theta, alpha, rmse, aic, aicc, bic, deviance, log_lik
#> 4                                                                                                                                                                                                       nobs, pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), pseudo_r2_nagelkerke (binomial or Poisson, maximum likelihood), pseudo_r2_tjur (binomial), r2_deviance (not binomial, maximum likelihood), sigma, rmse, aic (maximum likelihood), aicc (maximum likelihood), bic (maximum likelihood), deviance (maximum likelihood), log_lik (maximum likelihood)
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_tjur
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_tjur
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_tjur
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, sigma, aic, aicc, bic, log_lik
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               nobs, sigma, aic, aicc, bic, deviance, log_lik
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2, adj_r2, fixed_effects (with fixed_effects =), within_r2 (with fixed_effects =), n_groups (with fixed_effects =), sigma
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2, adj_r2, sigma
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2, adj_r2, sigma
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, sigma, aic, aicc, bic, log_lik
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    nobs, aic, aicc, log_lik
#> 15                                                                                                                                                                                                                                                                          nobs, r2 (feols), adj_r2 (feols), pseudo_r2_mcfadden (GLM family), theta (negative binomial), alpha (negative binomial), fixed_effects (with fixed effects), within_r2 (feols with fixed effects), n_groups (with fixed effects), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 17                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 18 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, no dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, sigma, aic, aicc, bic, log_lik
#> 21                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, log_lik
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, n_groups, aic, aicc, bic, deviance, log_lik
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 25                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               nobs, aic, aicc, bic, log_lik
#> 26                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 27                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 28                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, n_events, aic, aicc, bic, log_lik, concordance
#> 29                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, sigma (no strata), aic, aicc, bic, log_lik
#> 30                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, n_events, aic, aicc, bic, log_lik
#> 31                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               nobs, aic, aicc, bic, log_lik
#> 32                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, weighted_nobs, aic, eff_p
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, weighted_nobs
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, weighted_nobs, n_events, concordance
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, qic, qicu, scale, max_cluster_size, n_groups
#> 36                                                                                                                                                                                                                                   nobs, adj_r2, pseudo_r2_mcfadden (binomial, Poisson, negative binomial), pseudo_r2_nagelkerke (binomial, Poisson, negative binomial), pseudo_r2_tjur (binomial), r2_deviance (nb() or tw() or a glm family other than binomial), theta (nb()), alpha (nb()), phi (betar()), sigma (glm family or tw()), aic, aicc, bic, deviance, log_lik
#> 37                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, pseudo_r2_ferrari, phi, aic, aicc, bic, log_lik
#> 38                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               nobs, aic, aicc, bic, log_lik
#> 39                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2, sigma, aic, aicc, bic, deviance, log_lik
#> 40                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, pseudo_r2_tjur (binary outcome), aic, aicc, bic, deviance, log_lik
#> 41                                                                                                                                                                                                                                                                                                                                                                                            nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), aic, aicc, bic, deviance, log_lik
#> 42                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, r2_bayes, elpd_loo, looic, waic
#> 43                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, r2_bayes, elpd_loo, looic, waic

# All engines of one family:
subset(table_regression_models(), family == "Mixed effects")
#>           family    class             engine
#> 16 Mixed effects  lmerMod       lme4::lmer()
#> 17 Mixed effects glmerMod      lme4::glmer()
#> 18 Mixed effects  glmmTMB glmmTMB::glmmTMB()
#> 19 Mixed effects      lme        nlme::lme()
#> 20 Mixed effects      gls        nlme::gls()
#>                                              ame
#> 16                                           yes
#> 17                                           yes
#> 18 yes (no for the ordinal family or a REML fit)
#> 19                                           yes
#> 20                                           yes
#>                                                     exponentiate
#> 16                                                             -
#> 17                                               OR / IRR (link)
#> 18 link-dependent (IRR for count families, OR for ordinal logit)
#> 19                                                             -
#> 20                                                             -
#>                                                                                                                                                                                                                              blocks
#> 16                                                                                                                                                                                                                   Random effects
#> 17                                                                                                                                                                                                                   Random effects
#> 18 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 19                                                                                                                                                                                                                   Random effects
#> 20                                                                                                                                                                                                                                -
#>                                                                           vcov
#> 16                                                          classical, CR0-CR3
#> 17                                                                   classical
#> 18         classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 19 classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 20                                                                   classical
#>                                                    df
#> 16 Inf, number, residual, clusters (vcov by clusters)
#> 17                              Inf, number, residual
#> 18 Inf, number, residual, clusters (vcov by clusters)
#> 19 Inf, number, residual, clusters (vcov by clusters)
#> 20                              Inf, number, residual
#>                                                                                  ame_re
#> 16                                                          marginal, conditional, zero
#> 17                                                          marginal, conditional, zero
#> 18 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 19                                                          marginal, conditional, zero
#> 20                                                                                    -
#>                                                                                                                                                                                                                                                                                                                                                              fit_stats_default
#> 16                                                                                                                                                                                                                                                                                                                  nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 17                                                                                                                                                                                                                                                          nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 18 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 19                                                                                                                                                                                                                                                                                                                  nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 20                                                                                                                                                                                                                                                                                                                                                                   nobs, aic
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      fit_stats
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 17                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 18 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, no dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, sigma, aic, aicc, bic, log_lik
```
