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
anyway. Unsupported classes error with a clear message naming the
supported set. Feature requests are welcome on the issue tracker.

A class listed here does not cover the objects that inherit from it
without being that model. These are refused by name: `clogit`,
multi-state `coxph`, `coxph` with a `pspline()` or a non-sparse
`frailty()` term, `svysurvreg`, `mlm` (an
[`lm()`](https://rdrr.io/r/stats/lm.html) with a matrix response),
`aov`, `nlme`, `gnls`, `glmmPQL`, `nlrob`, `gee::gee()`,
[`mclogit::mclogit()`](https://melff.github.io/mclogit/reference/mclogit.html)
and the random-effect fits of
[`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html)
and
[`mclogit::mclogit()`](https://melff.github.io/mclogit/reference/mclogit.html),
[`brglm2::brmultinom()`](https://rdrr.io/pkg/brglm2/man/brmultinom.html)
and [`brglm2::bracl()`](https://rdrr.io/pkg/brglm2/man/bracl.html),
[`brglm2::brnb()`](https://rdrr.io/pkg/brglm2/man/brnb.html) with a
bias-reducing `type`, the tobit-5 (switching regression) `selection`
fit, the `lme` and `gam` parts of a
[`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) fit, and the
[`rms::Rq()`](https://rdrr.io/pkg/rms/man/Rq.html),
[`rms::Gls()`](https://rdrr.io/pkg/rms/man/Gls.html) and
[`rms::psm()`](https://rdrr.io/pkg/rms/man/psm.html) wrappers. The
low-level
[`mmrm::fit_mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/fit_mmrm.html)
fit and the other estimators of plm (`pgmm`, `pvcm`, `pggls`, `pcce`,
`pmg`) are refused by name too. For some of them `fallback` builds the
table from the output of broom or parameters: see *Classes without a
table of their own* in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

A model fitted on multiply imputed data
([`with()`](https://rdrr.io/r/base/with.html) of mice or mitml) is
pooled when its fits are of one of these classes: `lm`, `glm`, `negbin`,
`polr`, `multinom`, `coxph`, `lmerMod`, `lmerModLmerTest`, `glmerMod`.
See *Models fitted on imputed data* in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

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
first; `-` for a class without random effects), `vif` (whether
`show_columns = "vif"` gives the class a variance inflation factor),
`fit_stats_default` (the fit-statistic rows of a one-model table under
the default `show_fit_stats`, in their order) and `fit_stats` (the
tokens of `show_fit_stats` that give a row for one model; the change
tokens, which need `nested = TRUE`, are not listed). A parenthesis in a
cell gives the fits an item is limited to.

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
| Linear and generalized linear | `lmrob` | [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html) | yes | \- | \- | classical |
| Linear and generalized linear | `glmrob` | [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html) | yes (no for the BY and WBY methods) | OR / IRR / MR (link) | \- | classical |
| Linear and generalized linear | `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | no | \- | \- | classical |
| Robust, IV, quantile, panel | `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- | classical (the fit's own) |
| Robust, IV, quantile, panel | `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- | classical (the fit's own) |
| Robust, IV, quantile, panel | `ivreg` | [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- | classical, HC0, HC1, CR0-CR3, CR1S |
| Robust, IV, quantile, panel | `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- | classical, CR1 |
| Robust, IV, quantile, panel | `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- | classical (= nid), nid, iid, ker, rank, bootstrap |
| Robust, IV, quantile, panel | `fixest` | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html) | yes (no for a GLM with fixed effects or an IV fit without exogenous regressor) | OR / IRR (link) | \- | classical (the fit's own) |
| Robust, IV, quantile, panel | `plm` | [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) | yes (no for an IV fit) | \- | Random effects (random-effects model) | classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit) |
| Mixed effects | `lmerMod` | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) | yes | \- | Random effects | classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance) |
| Mixed effects | `glmerMod` | [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) | yes | OR / IRR (link) | Random effects | classical |
| Mixed effects | `glmmTMB` | [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) | yes (no for the ordinal family or a REML fit) | link-dependent (IRR for count families, OR for ordinal logit) | Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family) | classical, CR0, CR1 (classical only for REML or the ordinal family) |
| Mixed effects | `lme` | [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) | yes | \- | Random effects | classical, CR0-CR3 (classical only with contrasts other than the session's) |
| Mixed effects | `gls` | [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) | yes | \- | \- | classical |
| Mixed effects | `mmrm` | [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html) | yes | \- | \- | classical (the fit's own) |
| Ordinal | `polr` | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) | per category | OR (logit) | Thresholds | classical, CR1 |
| Ordinal | `clm` | [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | per category | OR (logit) | Thresholds; Non-proportional effects (nominal =); Scale effects (scale =) | classical, CR1 (classical only with scale or nominal terms) |
| Ordinal | `clmm` | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) | no | OR (logit) | Thresholds; Random effects | classical |
| Categorical | `multinom` | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) | per outcome | OR | per-outcome blocks | classical, CR1 |
| Categorical | `mblogit` | [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html) | per outcome | OR | per-outcome blocks | classical |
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
  `lmer`, `glmer`, `glmmTMB`, `lme`, `gls` and `mmrm` fits.

- [table_regression_survival](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md):
  `coxph`, `survreg`, `cph` and `flexsurvreg` fits.

- [table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md):
  `polr`, `clm` and `clmm` fits.

- [table_regression_categorical](https://amaltawfik.github.io/spicy/reference/table_regression_categorical.md):
  `multinom`, `mblogit` and `mlogit` fits.

- [table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md):
  `zeroinfl` and `hurdle` fits, and the zero-inflation, hurdle and
  dispersion blocks of `glmmTMB`.

- [table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md):
  `svyglm`, `svyolr` and `svycoxph` fits.

- [table_regression_bayesian](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md):
  `stanreg` and `brmsfit` fits.

- [table_regression_robust](https://amaltawfik.github.io/spicy/reference/table_regression_robust.md):
  `lm_robust`, `iv_robust`, `ivreg`, `tobit`, `rq`, `fixest` and `plm`
  fits.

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
displayed inference. GEE is robust by construction, so spicy's `HC*` and
`CR*` tokens, the resamplers and `cluster` are refused with a pointer to
the fit options. Coefficients are population-averaged (marginal)
effects; the footer discloses the working correlation structure with its
estimated alpha. Wald z inference; `exponentiate` follows the usual link
gates (OR / IRR / RR). Default fit statistics report the cluster
structure (n, `Groups (<id>)`, largest cluster); the quasi-likelihood
information criteria `"qic"` / `"qicu"` (Pan 2001) and the `"scale"`
(dispersion) parameter are opt-in. There is no likelihood, so AIC,
pseudo-R-squared, `nested = TRUE`, and `standardized` are refused. See
the [GEE regression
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
#> 9     Linear and generalized linear       lmrob
#> 10    Linear and generalized linear      glmrob
#> 11    Linear and generalized linear         nls
#> 12      Robust, IV, quantile, panel   lm_robust
#> 13      Robust, IV, quantile, panel   iv_robust
#> 14      Robust, IV, quantile, panel       ivreg
#> 15      Robust, IV, quantile, panel       tobit
#> 16      Robust, IV, quantile, panel          rq
#> 17      Robust, IV, quantile, panel      fixest
#> 18      Robust, IV, quantile, panel         plm
#> 19                    Mixed effects     lmerMod
#> 20                    Mixed effects    glmerMod
#> 21                    Mixed effects     glmmTMB
#> 22                    Mixed effects         lme
#> 23                    Mixed effects         gls
#> 24                    Mixed effects        mmrm
#> 25                          Ordinal        polr
#> 26                          Ordinal         clm
#> 27                          Ordinal        clmm
#> 28                      Categorical    multinom
#> 29                      Categorical     mblogit
#> 30                      Categorical      mlogit
#> 31                 Counts, two-part    zeroinfl
#> 32                 Counts, two-part      hurdle
#> 33                         Survival       coxph
#> 34                         Survival     survreg
#> 35                         Survival         cph
#> 36                         Survival flexsurvreg
#> 37                  Survey-weighted      svyglm
#> 38                  Survey-weighted      svyolr
#> 39                  Survey-weighted    svycoxph
#> 40        Population-averaged (GEE)      geeglm
#> 41 Additive, proportions, selection         gam
#> 42 Additive, proportions, selection     betareg
#> 43 Additive, proportions, selection   selection
#> 44                              rms         ols
#> 45                              rms         lrm
#> 46                              rms         Glm
#> 47                         Bayesian     stanreg
#> 48                         Bayesian     brmsfit
#>                                                                                     engine
#> 1                                                                              stats::lm()
#> 2                                                                             stats::glm()
#> 3                                                                           MASS::glm.nb()
#> 4                                                    stats::glm(method = brglm2::brglmFit)
#> 5                                                                       logistf::logistf()
#> 6                                                                          logistf::flic()
#> 7                                                                          logistf::flac()
#> 8                                                                              MASS::rlm()
#> 9                                                                      robustbase::lmrob()
#> 10                                                                    robustbase::glmrob()
#> 11                                                                            stats::nls()
#> 12                                                                   estimatr::lm_robust()
#> 13                                                                   estimatr::iv_robust()
#> 14                                                                            AER::ivreg()
#> 15                                                                            AER::tobit()
#> 16                                                                          quantreg::rq()
#> 17 fixest::feols(), fixest::feglm(), fixest::fepois(), fixest::femlm(), fixest::fenegbin()
#> 18                                                                              plm::plm()
#> 19                                                                            lme4::lmer()
#> 20                                                                           lme4::glmer()
#> 21                                                                      glmmTMB::glmmTMB()
#> 22                                                                             nlme::lme()
#> 23                                                                             nlme::gls()
#> 24                                                                            mmrm::mmrm()
#> 25                                                                            MASS::polr()
#> 26                                                                          ordinal::clm()
#> 27                                                                         ordinal::clmm()
#> 28                                                                        nnet::multinom()
#> 29                                                                      mclogit::mblogit()
#> 30                                                                        mlogit::mlogit()
#> 31                                                                        pscl::zeroinfl()
#> 32                                                                          pscl::hurdle()
#> 33                                                                       survival::coxph()
#> 34                                                                     survival::survreg()
#> 35                                                                              rms::cph()
#> 36                                                                 flexsurv::flexsurvreg()
#> 37                                                                        survey::svyglm()
#> 38                                                                        survey::svyolr()
#> 39                                                                      survey::svycoxph()
#> 40                                                                       geepack::geeglm()
#> 41                                                                mgcv::gam(), mgcv::bam()
#> 42                                                                      betareg::betareg()
#> 43    sampleSelection::selection(), sampleSelection::heckit(), sampleSelection::treatReg()
#> 44                                                                              rms::ols()
#> 45                                                                              rms::lrm()
#> 46                                                                              rms::Glm()
#> 47                                            rstanarm::stan_glm(), rstanarm::stan_glmer()
#> 48                                                                             brms::brm()
#>                                                                               ame
#> 1                                                                             yes
#> 2                                                                             yes
#> 3                                                                             yes
#> 4                                                                             yes
#> 5                                                                             yes
#> 6                                                                              no
#> 7                                                                             yes
#> 8                                                                             yes
#> 9                                                                             yes
#> 10                                            yes (no for the BY and WBY methods)
#> 11                                                                             no
#> 12                                                                            yes
#> 13                                                                            yes
#> 14                                                                            yes
#> 15                                                           yes (latent outcome)
#> 16                                                                            yes
#> 17 yes (no for a GLM with fixed effects or an IV fit without exogenous regressor)
#> 18                                                         yes (no for an IV fit)
#> 19                                                                            yes
#> 20                                                                            yes
#> 21                                  yes (no for the ordinal family or a REML fit)
#> 22                                                                            yes
#> 23                                                                            yes
#> 24                                                                            yes
#> 25                                                                   per category
#> 26                                                                   per category
#> 27                                                                             no
#> 28                                                                    per outcome
#> 29                                                                    per outcome
#> 30                                                                             no
#> 31                                                        yes (combined response)
#> 32                                                        yes (combined response)
#> 33                                                               RMST / risk diff
#> 34                                                         yes + RMST / risk diff
#> 35                                                                             no
#> 36                                                                             no
#> 37                                                             yes (design-based)
#> 38                                                    per category (design-based)
#> 39                                                                             no
#> 40                                                                            yes
#> 41                                                                            yes
#> 42                                                                            yes
#> 43                                                                             no
#> 44                                                                            yes
#> 45                                      yes (per category for an ordinal outcome)
#> 46                                                                            yes
#> 47                                                                    yes (draws)
#> 48                                                                    yes (draws)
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
#> 10                                          OR / IRR / MR (link)
#> 11                                                             -
#> 12                                                             -
#> 13                                                             -
#> 14                                                             -
#> 15                                                             -
#> 16                                                             -
#> 17                                               OR / IRR (link)
#> 18                                                             -
#> 19                                                             -
#> 20                                               OR / IRR (link)
#> 21 link-dependent (IRR for count families, OR for ordinal logit)
#> 22                                                             -
#> 23                                                             -
#> 24                                                             -
#> 25                                                    OR (logit)
#> 26                                                    OR (logit)
#> 27                                                    OR (logit)
#> 28                                                            OR
#> 29                                                            OR
#> 30                                                            OR
#> 31                            IRR (count) + OR (logit zero part)
#> 32                            IRR (count) + OR (logit zero part)
#> 33                                                            HR
#> 34                                  TR (log-scale distributions)
#> 35                                                            HR
#> 36                                                TR / HR (dist)
#> 37                                                      OR / IRR
#> 38                                                    OR (logit)
#> 39                                                            HR
#> 40                                OR / IRR / RR / MR / HR (link)
#> 41                                               OR / IRR (link)
#> 42                                                OR (mean link)
#> 43                                                             -
#> 44                                                             -
#> 45                                                            OR
#> 46                                                link-dependent
#> 47                                                link-dependent
#> 48                                                link-dependent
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
#> 16                                                                                                                                                                                                                                -
#> 17                                                                                                                                                                                                                                -
#> 18                                                                                                                                                                                            Random effects (random-effects model)
#> 19                                                                                                                                                                                                                   Random effects
#> 20                                                                                                                                                                                                                   Random effects
#> 21 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 22                                                                                                                                                                                                                   Random effects
#> 23                                                                                                                                                                                                                                -
#> 24                                                                                                                                                                                                                                -
#> 25                                                                                                                                                                                                                       Thresholds
#> 26                                                                                                                                                        Thresholds; Non-proportional effects (nominal =); Scale effects (scale =)
#> 27                                                                                                                                                                                                       Thresholds; Random effects
#> 28                                                                                                                                                                                                               per-outcome blocks
#> 29                                                                                                                                                                                                               per-outcome blocks
#> 30                                                                                                                                                                                                             per-alternative rows
#> 31                                                                                                                                                                                                                   Zero-inflation
#> 32                                                                                                                                                                                                                      Zero hurdle
#> 33                                                                                                                                                                                                                                -
#> 34                                                                                                                                                                                                                                -
#> 35                                                                                                                                                                                                                                -
#> 36                                                                                                                                                                                                          distribution parameters
#> 37                                                                                                                                                                                                                                -
#> 38                                                                                                                                                                                                                       Thresholds
#> 39                                                                                                                                                                                                                                -
#> 40                                                                                                                                                                                                                                -
#> 41                                                                                                                                                                                                                     Smooth terms
#> 42                                                                                                                                                                                                            Precision (y ~ x | z)
#> 43                                                                                                                                                                                                                      Error terms
#> 44                                                                                                                                                                                                                                -
#> 45                                                                                                                                                                                                     Thresholds (ordinal outcome)
#> 46                                                                                                                                                                                                                                -
#> 47                                                                                                                                                                                                   Random effects (if multilevel)
#> 48                                                                                                                                                                                                   Random effects (if multilevel)
#>                                                                                                                                                                                                vcov
#> 1                                                                                                                                           classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife
#> 2                                                                                                                                                 classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 3                                                                                                                                                 classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 4                                                                                                                                                                                         classical
#> 5                                                                                                                                                                                         classical
#> 6                                                                                                                                                                                         classical
#> 7                                                                                                                                                                                         classical
#> 8                                                                                                                                                                                         classical
#> 9                                                                                                                                                                                         classical
#> 10                                                                                                                                                                                        classical
#> 11                                                                                                                                                                                        classical
#> 12                                                                                                                                                                        classical (the fit's own)
#> 13                                                                                                                                                                        classical (the fit's own)
#> 14                                                                                                                                                               classical, HC0, HC1, CR0-CR3, CR1S
#> 15                                                                                                                                                                                   classical, CR1
#> 16                                                                                                                                                classical (= nid), nid, iid, ker, rank, bootstrap
#> 17                                                                                                                                                                        classical (the fit's own)
#> 18 classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit)
#> 19                                                                               classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance)
#> 20                                                                                                                                                                                        classical
#> 21                                                                                                                              classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 22                                                                                                                      classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 23                                                                                                                                                                                        classical
#> 24                                                                                                                                                                        classical (the fit's own)
#> 25                                                                                                                                                                                   classical, CR1
#> 26                                                                                                                                      classical, CR1 (classical only with scale or nominal terms)
#> 27                                                                                                                                                                                        classical
#> 28                                                                                                                                                                                   classical, CR1
#> 29                                                                                                                                                                                        classical
#> 30                                                                                                                                                                                   classical, CR1
#> 31                                                                                                                                     classical, CR1 (classical only for a negative-binomial part)
#> 32                                                                                                                                     classical, CR1 (classical only for a negative-binomial part)
#> 33                                                                                                                                                                                   classical, CR0
#> 34                                                                                                                                                                                   classical, CR1
#> 35                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 36                                                                                                                                                                                        classical
#> 37                                                                                                                                                                         classical (design-based)
#> 38                                                                                                                                                                         classical (design-based)
#> 39                                                                                                                                                                         classical (design-based)
#> 40                                                                                                                                                                        classical (the fit's own)
#> 41                                                                                                                        classical, CR1 (classical only for an mgcv extended family other than nb)
#> 42                                                                                                                                                                                   classical, CR1
#> 43                                                                                                                                                                                        classical
#> 44                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 45                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 46                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 47                                                                                                                                                                        classical (the posterior)
#> 48                                                                                                                                                                        classical (the posterior)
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
#> 10                                                                                                             Inf, number
#> 11                                                                                                   Inf, number, residual
#> 12                                                                       Inf, number, residual, clusters (fit by clusters)
#> 13                                                                       Inf, number, residual, clusters (fit by clusters)
#> 14                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 15                                                                                Inf, number, clusters (vcov by clusters)
#> 16 Inf (vcov other than rank), number (vcov other than rank), residual (vcov other than rank), clusters (vcov by clusters)
#> 17                                                                       Inf, number, residual, clusters (fit by clusters)
#> 18                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 19                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 20                                                                                                   Inf, number, residual
#> 21                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 22                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 23                                                                                                   Inf, number, residual
#> 24                                                                       Inf, number, residual, clusters (fit by clusters)
#> 25                                                                                Inf, number, clusters (vcov by clusters)
#> 26                                                                                Inf, number, clusters (vcov by clusters)
#> 27                                                                                                             Inf, number
#> 28                                                                                Inf, number, clusters (vcov by clusters)
#> 29                                                                                                             Inf, number
#> 30                                                                                Inf, number, clusters (vcov by clusters)
#> 31                                                                                Inf, number, clusters (vcov by clusters)
#> 32                                                                                Inf, number, clusters (vcov by clusters)
#> 33                                                                                Inf, number, clusters (vcov by clusters)
#> 34                                                                                Inf, number, clusters (vcov by clusters)
#> 35                                                                                Inf, number, clusters (vcov by clusters)
#> 36                                                                                                             Inf, number
#> 37                                                                                                   Inf, number, residual
#> 38                                                                                                             Inf, number
#> 39                                                                                                             Inf, number
#> 40                                                                                 Inf, number, clusters (fit by clusters)
#> 41                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 42                                                                                Inf, number, clusters (vcov by clusters)
#> 43                                                                                                   Inf, number, residual
#> 44                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 45                                                                                Inf, number, clusters (vcov by clusters)
#> 46                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 47                                                                                     none (a posterior has no Wald test)
#> 48                                                                                     none (a posterior has no Wald test)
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
#> 16                                                                                    -
#> 17                                                                                    -
#> 18                                                                                    -
#> 19                                                          marginal, conditional, zero
#> 20                                                          marginal, conditional, zero
#> 21 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 22                                                          marginal, conditional, zero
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
#> 42                                                                                    -
#> 43                                                                                    -
#> 44                                                                                    -
#> 45                                                                                    -
#> 46                                                                                    -
#> 47                                                                          conditional
#> 48                                                                          conditional
#>      vif
#> 1   TRUE
#> 2   TRUE
#> 3   TRUE
#> 4   TRUE
#> 5   TRUE
#> 6   TRUE
#> 7   TRUE
#> 8   TRUE
#> 9   TRUE
#> 10  TRUE
#> 11 FALSE
#> 12  TRUE
#> 13  TRUE
#> 14  TRUE
#> 15  TRUE
#> 16  TRUE
#> 17  TRUE
#> 18  TRUE
#> 19  TRUE
#> 20  TRUE
#> 21  TRUE
#> 22  TRUE
#> 23  TRUE
#> 24  TRUE
#> 25  TRUE
#> 26  TRUE
#> 27  TRUE
#> 28 FALSE
#> 29 FALSE
#> 30 FALSE
#> 31  TRUE
#> 32  TRUE
#> 33  TRUE
#> 34  TRUE
#> 35  TRUE
#> 36  TRUE
#> 37 FALSE
#> 38 FALSE
#> 39 FALSE
#> 40  TRUE
#> 41 FALSE
#> 42  TRUE
#> 43  TRUE
#> 44  TRUE
#> 45  TRUE
#> 46  TRUE
#> 47 FALSE
#> 48 FALSE
#>                                                                                                                                                                                                                                                                                                                                                                                                            fit_stats_default
#> 1                                                                                                                                                                                                                                                                                                                                                                                                           nobs, r2, adj_r2
#> 2                                                                                                                                                                                                                                                                              nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic (not quasi)
#> 3                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta, pseudo_r2_mcfadden, aic
#> 4                                                                                                                                                                                                       nobs, pseudo_r2_tjur (binomial logit, binary outcome, maximum likelihood), pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), r2_deviance (Gaussian, Gamma, maximum likelihood), aic (maximum likelihood)
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 9                                                                                                                                                                                                                                                                                                                                                                                             nobs, r2_robust, adj_r2_robust
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 12                                                                                                                                                                                                                                                                                                                                                                    fixed_effects (with fixed_effects =), nobs, r2, adj_r2
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 15                                                                                                                                                                                                                                                                                                                                                                                               nobs, sigma (Gaussian), aic
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 17                                                                                                                                                                             fixed_effects (with fixed effects), nobs, theta (negative binomial), r2 (feols, not IV), within_r2 (feols with fixed effects, not IV), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma), aic (not IV)
#> 18                                                                                                                                                                                                              fixed_effects (within), nobs, n_groups, r2 (pooling, fd or between, not IV), adj_r2 (pooling, fd or between, not IV), within_r2 (within, not IV), overall_r2 (random, not IV), icc (random, one-way, not IV)
#> 19                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 20                                                                                                                                                                                                                                                                                                        nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 21 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 22                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 24                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#> 25                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 26                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 27                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#> 28                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 29                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 30                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 31                                                                                                                                                                                                                                                                                                                                                                                      nobs, theta (negative binomial), aic
#> 32                                                                                                                                                                                                                                                                                                                                                                                      nobs, theta (negative binomial), aic
#> 33                                                                                                                                                                                                                                                                                                                                                                                                       nobs, n_events, aic
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 35                                                                                                                                                                                                                                                                                                                                                                                                       nobs, n_events, aic
#> 36                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 37                                                                                                                                                                                                                                                                                                                                                                                                  nobs, weighted_nobs, aic
#> 38                                                                                                                                                                                                                                                                                                                                                                                                       nobs, weighted_nobs
#> 39                                                                                                                                                                                                                                                                                                                                                                                             nobs, weighted_nobs, n_events
#> 40                                                                                                                                                                                                                                                                                                                                                                                          nobs, n_groups, max_cluster_size
#> 41                                                                                                                                                                                                                    nobs, theta (nb()), phi (betar()), pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma, Tweedie), aic (not quasi)
#> 42                                                                                                                                                                                                                                                                                                                                                                                       nobs, phi (constant precision), aic
#> 43                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 44                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, r2
#> 45                                                                                                                                                                                                                                                                                                                                                            nobs, pseudo_r2_tjur (binary outcome), pseudo_r2_mcfadden, aic
#> 46                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic
#> 47                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_bayes
#> 48                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_bayes
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    fit_stats
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, weighted_nobs (weighted fit), r2, adj_r2, omega2, sigma, rmse, f2, aic, aicc, bic, deviance, log_lik
#> 2                                                                                                                                                                                                                                                                                                                                                                              nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), sigma, rmse, aic (not quasi), aicc (not quasi), bic (not quasi), deviance, log_lik (not quasi)
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, r2_deviance, theta, alpha, rmse, aic, aicc, bic, deviance, log_lik
#> 4                                                                                                                                                                                                                                                     nobs, pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), pseudo_r2_nagelkerke (binomial or Poisson, maximum likelihood), pseudo_r2_tjur (binomial), r2_deviance (not binomial, maximum likelihood), sigma, rmse, aic (maximum likelihood), aicc (maximum likelihood), bic (maximum likelihood), deviance (maximum likelihood), log_lik (maximum likelihood)
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, pseudo_r2_tjur
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, pseudo_r2_tjur
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, pseudo_r2_tjur
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, sigma
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_robust, adj_r2_robust, sigma, n_outliers
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, sigma, aic, aicc, bic, deviance, log_lik
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2, adj_r2, fixed_effects (with fixed_effects =), within_r2 (with fixed_effects =), n_groups (with fixed_effects =), sigma
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, r2, adj_r2, sigma
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, r2, adj_r2, sigma
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, aic, aicc, log_lik
#> 17                                                                                                                                                                                                                                                               nobs, r2 (feols), adj_r2 (feols), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma), theta (negative binomial), alpha (negative binomial), fixed_effects (with fixed effects), within_r2 (feols with fixed effects), n_groups (with fixed effects), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 18                                                                                                                                                                                                                                                                                                                       nobs, r2 (not random, not IV), adj_r2 (pooling, fd or between, not IV), fixed_effects (within), within_r2 (within or random or between, not IV), between_r2 (within or random or between, unweighted), overall_r2 (within or random or between, unweighted), n_groups, icc (random, one-way), sigma
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 21 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
#> 25                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 26                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, log_lik
#> 27                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
#> 28                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 29                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 30                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 31                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 32                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, n_events, aic, aicc, bic, log_lik, concordance
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, sigma (no strata), aic, aicc, bic, log_lik
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, n_events, aic, aicc, bic, log_lik
#> 36                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 37                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, weighted_nobs, aic, eff_p
#> 38                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, weighted_nobs
#> 39                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, weighted_nobs, n_events, concordance
#> 40                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, qic, qicu, scale, max_cluster_size, n_groups
#> 41                                                                                                                                                                                                                                                                                 nobs, adj_r2, pseudo_r2_mcfadden (binomial, Poisson, negative binomial), pseudo_r2_nagelkerke (binomial, Poisson, negative binomial), pseudo_r2_tjur (binomial), r2_deviance (nb() or tw() or a glm family other than binomial), theta (nb()), alpha (nb()), phi (betar()), sigma (glm family or tw()), aic, aicc, bic, deviance, log_lik
#> 42                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, pseudo_r2_ferrari, phi, aic, aicc, bic, log_lik
#> 43                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 44                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, r2, sigma, aic, aicc, bic, deviance, log_lik
#> 45                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, pseudo_r2_tjur (binary outcome), aic, aicc, bic, deviance, log_lik
#> 46                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), aic, aicc, bic, deviance, log_lik
#> 47                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2_bayes, elpd_loo, looic, waic
#> 48                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2_bayes, elpd_loo, looic, waic

# All engines of one family:
subset(table_regression_models(), family == "Mixed effects")
#>           family    class             engine
#> 19 Mixed effects  lmerMod       lme4::lmer()
#> 20 Mixed effects glmerMod      lme4::glmer()
#> 21 Mixed effects  glmmTMB glmmTMB::glmmTMB()
#> 22 Mixed effects      lme        nlme::lme()
#> 23 Mixed effects      gls        nlme::gls()
#> 24 Mixed effects     mmrm       mmrm::mmrm()
#>                                              ame
#> 19                                           yes
#> 20                                           yes
#> 21 yes (no for the ordinal family or a REML fit)
#> 22                                           yes
#> 23                                           yes
#> 24                                           yes
#>                                                     exponentiate
#> 19                                                             -
#> 20                                               OR / IRR (link)
#> 21 link-dependent (IRR for count families, OR for ordinal logit)
#> 22                                                             -
#> 23                                                             -
#> 24                                                             -
#>                                                                                                                                                                                                                              blocks
#> 19                                                                                                                                                                                                                   Random effects
#> 20                                                                                                                                                                                                                   Random effects
#> 21 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 22                                                                                                                                                                                                                   Random effects
#> 23                                                                                                                                                                                                                                -
#> 24                                                                                                                                                                                                                                -
#>                                                                                                                  vcov
#> 19 classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance)
#> 20                                                                                                          classical
#> 21                                                classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 22                                        classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 23                                                                                                          classical
#> 24                                                                                          classical (the fit's own)
#>                                                    df
#> 19 Inf, number, residual, clusters (vcov by clusters)
#> 20                              Inf, number, residual
#> 21 Inf, number, residual, clusters (vcov by clusters)
#> 22 Inf, number, residual, clusters (vcov by clusters)
#> 23                              Inf, number, residual
#> 24  Inf, number, residual, clusters (fit by clusters)
#>                                                                                  ame_re
#> 19                                                          marginal, conditional, zero
#> 20                                                          marginal, conditional, zero
#> 21 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 22                                                          marginal, conditional, zero
#> 23                                                                                    -
#> 24                                                                                    -
#>     vif
#> 19 TRUE
#> 20 TRUE
#> 21 TRUE
#> 22 TRUE
#> 23 TRUE
#> 24 TRUE
#>                                                                                                                                                                                                                                                                                                                                                                                                            fit_stats_default
#> 19                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 20                                                                                                                                                                                                                                                                                                        nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 21 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 22                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 24                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    fit_stats
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 21 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
```
