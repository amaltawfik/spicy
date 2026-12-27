# Supported models of table_regression()

`table_regression_models()` returns the registry of model classes
supported by
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
one row per engine, with each class's family, average-marginal-effects
estimand, `exponentiate` semantics, labeled table blocks, fit
statistics, and the values its models take for `vcov`, `ci_method`,
`df`, `standardized`, `show_columns` and `nested`. The same registry
drives the table of this page and, on the family pages (see [Pages by
model family](#sec-pages-by-model-family)), the tables and the values
under *Arguments*, so the published list cannot drift from the code.

This page is the overview: the table of every supported class, the rules
all classes share, and the page of each family (see [Pages by model
family](#sec-pages-by-model-family)), which gives its arguments, the
values the shared arguments take for it, and what it refuses.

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
table from the output of broom or parameters: see [Classes without a
table of their
own](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-classes-without-a-table-of-their-own)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

A model fitted on multiply imputed data
([`with()`](https://rdrr.io/r/base/with.html) of mice or mitml) is
pooled when its fits are of one of these classes: `lm`, `glm`, `negbin`,
`polr`, `clm`, `multinom`, `coxph`, `lmerMod`, `lmerModLmerTest`,
`glmerMod`. See [Models fitted on imputed
data](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-models-fitted-on-imputed-data)
in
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
`ci_method` (the values of `ci_method` the class accepts),
`standardized` (the methods of `standardized` it accepts, `"none"`
apart; `-` for a class that refuses them all), `nested` (`yes` when
`nested = TRUE` compares two fits of the class, `-` when it is refused),
`columns` (the tokens of `show_columns` it accepts beyond `"b"`, `"se"`
and `"ci"`, which every class has), `fit_stats_default` (the
fit-statistic rows of a one-model table under the default
`show_fit_stats`, in their order) and `fit_stats` (the tokens of
`show_fit_stats` that give a row for one model; the change tokens, which
need `nested = TRUE`, are not listed). A parenthesis in a cell gives the
fits an item is limited to.

Four tokens of `show_columns` are not in `columns`, because the table
decides them and not the class: `"fmi"` (models fitted on imputed data),
and `"n"`, `"r2"` and `"adj_r2"` (screens of
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)).
`"df"` and `"ame_df"` are listed where the class tests on t by default,
or under the `vcov` of the parenthesis: a `df` given as a number fills
them for every class that takes one.

## Supported classes

|  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|
| Family | Class | Engine | AME | Exponentiate | Blocks | vcov |
| Linear | `lm` | [`stats::lm()`](https://rdrr.io/r/stats/lm.html) | yes | \- | \- | classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife |
| Linear | `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- | classical (the fit's own) |
| Linear | `rlm` | [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) | yes | \- | \- | classical |
| Linear | `lmrob` | [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html) | yes | \- | \- | classical |
| Linear | `ols` | [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) | yes | \- | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Generalized linear | `glm` | [`stats::glm()`](https://rdrr.io/r/stats/glm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| Generalized linear | `negbin` | [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) | yes | IRR | \- | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
| Generalized linear | `brglmFit` | `stats::glm(method = brglm2::brglmFit)` | yes | OR / IRR / RR / MR / HR (link) | \- | classical |
| Generalized linear | `logistf` | [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html) | yes | OR | \- | classical |
| Generalized linear | `flic` | [`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html) | no | OR | \- | classical |
| Generalized linear | `flac` | [`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html) | yes | OR | \- | classical |
| Generalized linear | `glmrob` | [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html) | yes (no for the BY and WBY methods) | OR / IRR / MR (link) | \- | classical |
| Generalized linear | `Glm` | [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) | yes | link-dependent | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Generalized linear | `lrm` | [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | yes (per category for an ordinal outcome) | OR | Thresholds (ordinal outcome) | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Mixed effects | `lmerMod` | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) | yes | \- | Random effects | classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance) |
| Mixed effects | `glmerMod` | [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) | yes | OR / IRR (link) | Random effects | classical |
| Mixed effects | `glmmTMB` | [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) | yes (no for the ordinal family or a REML fit) | link-dependent (IRR for count families, OR for ordinal logit) | Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family) | classical, CR0, CR1 (classical only for REML or the ordinal family) |
| Mixed effects | `lme` | [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) | yes | \- | Random effects | classical, CR0-CR3 (classical only with contrasts other than the session's) |
| Mixed effects | `gls` | [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) | yes | \- | \- | classical |
| Mixed effects | `mmrm` | [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html) | yes | \- | \- | classical (the fit's own) |
| Population-averaged (GEE) | `geeglm` | [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical (the fit's own) |
| Ordinal | `polr` | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) | per category | OR (logit) | Thresholds | classical, CR1 |
| Ordinal | `clm` | [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | per category | OR (logit) | Thresholds; Non-proportional effects (nominal =); Scale effects (scale =) | classical, CR1 (classical only with scale or nominal terms) |
| Ordinal | `clmm` | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) | no | OR (logit) | Thresholds; Random effects | classical |
| Multinomial | `multinom` | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) | per outcome | OR | per-outcome blocks | classical, CR1 |
| Multinomial | `mblogit` | [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html) | per outcome | OR | per-outcome blocks | classical |
| Multinomial | `mlogit` | [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) | no | OR | per-alternative rows | classical, CR1 |
| Counts, two-part | `zeroinfl` | [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero-inflation | classical, CR1 (classical only for a negative-binomial part) |
| Counts, two-part | `hurdle` | [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero hurdle | classical, CR1 (classical only for a negative-binomial part) |
| Survival | `coxph` | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | RMST / risk diff | HR | \- | classical, CR0 |
| Survival | `survreg` | [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) | yes + RMST / risk diff | TR (log-scale distributions) | \- | classical, CR1 |
| Survival | `cph` | [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) | no | HR | \- | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Survival | `flexsurvreg` | [`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html) | no | TR / HR (dist) | distribution parameters | classical |
| Instrumental variables | `ivreg` | [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html), [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- | classical, HC0-HC5, CR0-CR3, CR1S (no HC2-HC5 for an AER::ivreg fit) |
| Instrumental variables | `rivreg` | `ivreg::ivreg(method = "M")`, `ivreg::ivreg(method = "MM")` | yes | \- | \- | classical |
| Instrumental variables | `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- | classical (the fit's own) |
| Quantile | `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- | classical (= nid), nid, iid, ker, rank, bootstrap |
| Panel, fixed effects | `fixest` | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html) | yes (no for a GLM with fixed effects or an IV fit without exogenous regressor) | OR / IRR (link) | \- | classical (the fit's own) |
| Panel, fixed effects | `plm` | [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) | yes (no for an IV fit) | \- | Random effects (random-effects model) | classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit) |
| Tobit, selection | `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- | classical, CR1 |
| Tobit, selection | `selection` | [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html) | no | \- | Error terms | classical |
| Additive | `gam` | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) | yes | OR / IRR (link) | Smooth terms | classical, CR1 (classical only for an mgcv extended family other than nb) |
| Beta regression | `betareg` | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) | yes | OR (mean link) | Precision (y ~ x \| z) | classical, CR1 |
| Vector generalized linear | `vglm` | [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) | yes (no for a family without the table of its model; per category for an ordinal or multinomial one) | OR / IRR / HR (named family); exp(B) for a log or logit predictor | Thresholds (ordinal family); Non-proportional effects (effects not parallel); one group of rows per linear predictor | classical |
| Vector generalized linear | `pvgam` | [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) | no | as for vglm | Smooth terms | classical |
| Nonlinear | `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | no | \- | \- | classical |
| Survey-weighted | `svyglm` | [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) | yes (design-based) | OR / IRR | \- | classical (design-based) |
| Survey-weighted | `svyolr` | [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) | per category (design-based) | OR (logit) | Thresholds | classical (design-based) |
| Survey-weighted | `svycoxph` | [`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) | no | HR | \- | classical (design-based) |
| Bayesian | `stanreg` | [`rstanarm::stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html), [`rstanarm::stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html) | yes (draws) | link-dependent | Random effects (if multilevel) | classical (the posterior) |
| Bayesian | `brmsfit` | [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) | yes (draws) | link-dependent | Random effects (if multilevel) | classical (the posterior) |

AME: whether the average-marginal-effects columns are available, and
what they estimate (`per category` for ordinal models, `per outcome` for
multinomial models, `yes (draws)` for Bayesian fits). Exponentiate: what
`exponentiate = TRUE` gives. Blocks: the labeled blocks of rows the
class adds below its coefficients. vcov: the values of `vcov` the class
accepts; see [Robust SE availability by model
class](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-robust-se-availability-by-model-class)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Pages by model family

- [table_regression_lm](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md):
  `lm`, `lm_robust`, `rlm`, `lmrob` and `ols` fits.

- [table_regression_glm](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md):
  `glm`, `negbin`, `brglmFit`, `logistf`, `flic`, `flac`, `glmrob`,
  `Glm` and `lrm` fits.

- [table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md):
  `lmerMod`, `glmerMod`, `glmmTMB`, `lme`, `gls` and `mmrm` fits.

- [table_regression_gee](https://amaltawfik.github.io/spicy/reference/table_regression_gee.md):
  `geeglm` fits.

- [table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md):
  `polr`, `clm` and `clmm` fits.

- [table_regression_multinomial](https://amaltawfik.github.io/spicy/reference/table_regression_multinomial.md):
  `multinom`, `mblogit` and `mlogit` fits.

- [table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md):
  `zeroinfl` and `hurdle` fits, and the zero-inflation, hurdle and
  dispersion blocks of `glmmTMB`.

- [table_regression_survival](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md):
  `coxph`, `survreg`, `cph` and `flexsurvreg` fits, and the RMST and
  risk-difference columns.

- [table_regression_iv](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md):
  `ivreg`, `rivreg` and `iv_robust` fits.

- [table_regression_quantile](https://amaltawfik.github.io/spicy/reference/table_regression_quantile.md):
  `rq` fits.

- [table_regression_panel](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md):
  `fixest` and `plm` fits.

- [table_regression_tobit](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md):
  `tobit` and `selection` fits.

- [table_regression_gam](https://amaltawfik.github.io/spicy/reference/table_regression_gam.md):
  `gam` fits.

- [table_regression_betareg](https://amaltawfik.github.io/spicy/reference/table_regression_betareg.md):
  `betareg` fits.

- [table_regression_vglm](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md):
  `vglm` and `pvgam` fits.

- [table_regression_nls](https://amaltawfik.github.io/spicy/reference/table_regression_nls.md):
  `nls` fits.

- [table_regression_survey](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md):
  `svyglm`, `svyolr` and `svycoxph` fits.

- [table_regression_bayesian](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md):
  `stanreg` and `brmsfit` fits.

The tokens of `show_columns` and `show_fit_stats`, and the fit
statistics of each class, are on
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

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

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the family pages listed under [Pages by model
family](#sec-pages-by-model-family);
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md)
for the tokens of `show_columns` and `show_fit_stats`; the [Supported
models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.html)
and [Publication-ready regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
articles.

## Examples

``` r
table_regression_models()
#>                       family       class
#> 1                     Linear          lm
#> 2                     Linear   lm_robust
#> 3                     Linear         rlm
#> 4                     Linear       lmrob
#> 5                     Linear         ols
#> 6         Generalized linear         glm
#> 7         Generalized linear      negbin
#> 8         Generalized linear    brglmFit
#> 9         Generalized linear     logistf
#> 10        Generalized linear        flic
#> 11        Generalized linear        flac
#> 12        Generalized linear      glmrob
#> 13        Generalized linear         Glm
#> 14        Generalized linear         lrm
#> 15             Mixed effects     lmerMod
#> 16             Mixed effects    glmerMod
#> 17             Mixed effects     glmmTMB
#> 18             Mixed effects         lme
#> 19             Mixed effects         gls
#> 20             Mixed effects        mmrm
#> 21 Population-averaged (GEE)      geeglm
#> 22                   Ordinal        polr
#> 23                   Ordinal         clm
#> 24                   Ordinal        clmm
#> 25               Multinomial    multinom
#> 26               Multinomial     mblogit
#> 27               Multinomial      mlogit
#> 28          Counts, two-part    zeroinfl
#> 29          Counts, two-part      hurdle
#> 30                  Survival       coxph
#> 31                  Survival     survreg
#> 32                  Survival         cph
#> 33                  Survival flexsurvreg
#> 34    Instrumental variables       ivreg
#> 35    Instrumental variables      rivreg
#> 36    Instrumental variables   iv_robust
#> 37                  Quantile          rq
#> 38      Panel, fixed effects      fixest
#> 39      Panel, fixed effects         plm
#> 40          Tobit, selection       tobit
#> 41          Tobit, selection   selection
#> 42                  Additive         gam
#> 43           Beta regression     betareg
#> 44 Vector generalized linear        vglm
#> 45 Vector generalized linear       pvgam
#> 46                 Nonlinear         nls
#> 47           Survey-weighted      svyglm
#> 48           Survey-weighted      svyolr
#> 49           Survey-weighted    svycoxph
#> 50                  Bayesian     stanreg
#> 51                  Bayesian     brmsfit
#>                                                                                     engine
#> 1                                                                              stats::lm()
#> 2                                                                    estimatr::lm_robust()
#> 3                                                                              MASS::rlm()
#> 4                                                                      robustbase::lmrob()
#> 5                                                                               rms::ols()
#> 6                                                                             stats::glm()
#> 7                                                                           MASS::glm.nb()
#> 8                                                    stats::glm(method = brglm2::brglmFit)
#> 9                                                                       logistf::logistf()
#> 10                                                                         logistf::flic()
#> 11                                                                         logistf::flac()
#> 12                                                                    robustbase::glmrob()
#> 13                                                                              rms::Glm()
#> 14                                                                              rms::lrm()
#> 15                                                                            lme4::lmer()
#> 16                                                                           lme4::glmer()
#> 17                                                                      glmmTMB::glmmTMB()
#> 18                                                                             nlme::lme()
#> 19                                                                             nlme::gls()
#> 20                                                                            mmrm::mmrm()
#> 21                                                                       geepack::geeglm()
#> 22                                                                            MASS::polr()
#> 23                                                                          ordinal::clm()
#> 24                                                                         ordinal::clmm()
#> 25                                                                        nnet::multinom()
#> 26                                                                      mclogit::mblogit()
#> 27                                                                        mlogit::mlogit()
#> 28                                                                        pscl::zeroinfl()
#> 29                                                                          pscl::hurdle()
#> 30                                                                       survival::coxph()
#> 31                                                                     survival::survreg()
#> 32                                                                              rms::cph()
#> 33                                                                 flexsurv::flexsurvreg()
#> 34                                                            ivreg::ivreg(), AER::ivreg()
#> 35                                 ivreg::ivreg(method = "M"), ivreg::ivreg(method = "MM")
#> 36                                                                   estimatr::iv_robust()
#> 37                                                                          quantreg::rq()
#> 38 fixest::feols(), fixest::feglm(), fixest::fepois(), fixest::femlm(), fixest::fenegbin()
#> 39                                                                              plm::plm()
#> 40                                                                            AER::tobit()
#> 41    sampleSelection::selection(), sampleSelection::heckit(), sampleSelection::treatReg()
#> 42                                                                mgcv::gam(), mgcv::bam()
#> 43                                                                      betareg::betareg()
#> 44                                                                            VGAM::vglm()
#> 45                                                                            VGAM::vgam()
#> 46                                                                            stats::nls()
#> 47                                                                        survey::svyglm()
#> 48                                                                        survey::svyolr()
#> 49                                                                      survey::svycoxph()
#> 50                                            rstanarm::stan_glm(), rstanarm::stan_glmer()
#> 51                                                                             brms::brm()
#>                                                                                                     ame
#> 1                                                                                                   yes
#> 2                                                                                                   yes
#> 3                                                                                                   yes
#> 4                                                                                                   yes
#> 5                                                                                                   yes
#> 6                                                                                                   yes
#> 7                                                                                                   yes
#> 8                                                                                                   yes
#> 9                                                                                                   yes
#> 10                                                                                                   no
#> 11                                                                                                  yes
#> 12                                                                  yes (no for the BY and WBY methods)
#> 13                                                                                                  yes
#> 14                                                            yes (per category for an ordinal outcome)
#> 15                                                                                                  yes
#> 16                                                                                                  yes
#> 17                                                        yes (no for the ordinal family or a REML fit)
#> 18                                                                                                  yes
#> 19                                                                                                  yes
#> 20                                                                                                  yes
#> 21                                                                                                  yes
#> 22                                                                                         per category
#> 23                                                                                         per category
#> 24                                                                                                   no
#> 25                                                                                          per outcome
#> 26                                                                                          per outcome
#> 27                                                                                                   no
#> 28                                                                              yes (combined response)
#> 29                                                                              yes (combined response)
#> 30                                                                                     RMST / risk diff
#> 31                                                                               yes + RMST / risk diff
#> 32                                                                                                   no
#> 33                                                                                                   no
#> 34                                                                                                  yes
#> 35                                                                                                  yes
#> 36                                                                                                  yes
#> 37                                                                                                  yes
#> 38                       yes (no for a GLM with fixed effects or an IV fit without exogenous regressor)
#> 39                                                                               yes (no for an IV fit)
#> 40                                                                                 yes (latent outcome)
#> 41                                                                                                   no
#> 42                                                                                                  yes
#> 43                                                                                                  yes
#> 44 yes (no for a family without the table of its model; per category for an ordinal or multinomial one)
#> 45                                                                                                   no
#> 46                                                                                                   no
#> 47                                                                                   yes (design-based)
#> 48                                                                          per category (design-based)
#> 49                                                                                                   no
#> 50                                                                                          yes (draws)
#> 51                                                                                          yes (draws)
#>                                                         exponentiate
#> 1                                                                  -
#> 2                                                                  -
#> 3                                                                  -
#> 4                                                                  -
#> 5                                                                  -
#> 6                                     OR / IRR / RR / MR / HR (link)
#> 7                                                                IRR
#> 8                                     OR / IRR / RR / MR / HR (link)
#> 9                                                                 OR
#> 10                                                                OR
#> 11                                                                OR
#> 12                                              OR / IRR / MR (link)
#> 13                                                    link-dependent
#> 14                                                                OR
#> 15                                                                 -
#> 16                                                   OR / IRR (link)
#> 17     link-dependent (IRR for count families, OR for ordinal logit)
#> 18                                                                 -
#> 19                                                                 -
#> 20                                                                 -
#> 21                                    OR / IRR / RR / MR / HR (link)
#> 22                                                        OR (logit)
#> 23                                                        OR (logit)
#> 24                                                        OR (logit)
#> 25                                                                OR
#> 26                                                                OR
#> 27                                                                OR
#> 28                                IRR (count) + OR (logit zero part)
#> 29                                IRR (count) + OR (logit zero part)
#> 30                                                                HR
#> 31                                      TR (log-scale distributions)
#> 32                                                                HR
#> 33                                                    TR / HR (dist)
#> 34                                                                 -
#> 35                                                                 -
#> 36                                                                 -
#> 37                                                                 -
#> 38                                                   OR / IRR (link)
#> 39                                                                 -
#> 40                                                                 -
#> 41                                                                 -
#> 42                                                   OR / IRR (link)
#> 43                                                    OR (mean link)
#> 44 OR / IRR / HR (named family); exp(B) for a log or logit predictor
#> 45                                                       as for vglm
#> 46                                                                 -
#> 47                                                          OR / IRR
#> 48                                                        OR (logit)
#> 49                                                                HR
#> 50                                                    link-dependent
#> 51                                                    link-dependent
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
#> 14                                                                                                                                                                                                     Thresholds (ordinal outcome)
#> 15                                                                                                                                                                                                                   Random effects
#> 16                                                                                                                                                                                                                   Random effects
#> 17 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 18                                                                                                                                                                                                                   Random effects
#> 19                                                                                                                                                                                                                                -
#> 20                                                                                                                                                                                                                                -
#> 21                                                                                                                                                                                                                                -
#> 22                                                                                                                                                                                                                       Thresholds
#> 23                                                                                                                                                        Thresholds; Non-proportional effects (nominal =); Scale effects (scale =)
#> 24                                                                                                                                                                                                       Thresholds; Random effects
#> 25                                                                                                                                                                                                               per-outcome blocks
#> 26                                                                                                                                                                                                               per-outcome blocks
#> 27                                                                                                                                                                                                             per-alternative rows
#> 28                                                                                                                                                                                                                   Zero-inflation
#> 29                                                                                                                                                                                                                      Zero hurdle
#> 30                                                                                                                                                                                                                                -
#> 31                                                                                                                                                                                                                                -
#> 32                                                                                                                                                                                                                                -
#> 33                                                                                                                                                                                                          distribution parameters
#> 34                                                                                                                                                                                                                                -
#> 35                                                                                                                                                                                                                                -
#> 36                                                                                                                                                                                                                                -
#> 37                                                                                                                                                                                                                                -
#> 38                                                                                                                                                                                                                                -
#> 39                                                                                                                                                                                            Random effects (random-effects model)
#> 40                                                                                                                                                                                                                                -
#> 41                                                                                                                                                                                                                      Error terms
#> 42                                                                                                                                                                                                                     Smooth terms
#> 43                                                                                                                                                                                                            Precision (y ~ x | z)
#> 44                                                                                                             Thresholds (ordinal family); Non-proportional effects (effects not parallel); one group of rows per linear predictor
#> 45                                                                                                                                                                                                                     Smooth terms
#> 46                                                                                                                                                                                                                                -
#> 47                                                                                                                                                                                                                                -
#> 48                                                                                                                                                                                                                       Thresholds
#> 49                                                                                                                                                                                                                                -
#> 50                                                                                                                                                                                                   Random effects (if multilevel)
#> 51                                                                                                                                                                                                   Random effects (if multilevel)
#>                                                                                                                                                                                                vcov
#> 1                                                                                                                                           classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife
#> 2                                                                                                                                                                         classical (the fit's own)
#> 3                                                                                                                                                                                         classical
#> 4                                                                                                                                                                                         classical
#> 5                                                                                                                                        classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 6                                                                                                                                                 classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 7                                                                                                                                                 classical, HC0-HC5, CR0-CR3, bootstrap, jackknife
#> 8                                                                                                                                                                                         classical
#> 9                                                                                                                                                                                         classical
#> 10                                                                                                                                                                                        classical
#> 11                                                                                                                                                                                        classical
#> 12                                                                                                                                                                                        classical
#> 13                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 14                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 15                                                                               classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance)
#> 16                                                                                                                                                                                        classical
#> 17                                                                                                                              classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 18                                                                                                                      classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 19                                                                                                                                                                                        classical
#> 20                                                                                                                                                                        classical (the fit's own)
#> 21                                                                                                                                                                        classical (the fit's own)
#> 22                                                                                                                                                                                   classical, CR1
#> 23                                                                                                                                      classical, CR1 (classical only with scale or nominal terms)
#> 24                                                                                                                                                                                        classical
#> 25                                                                                                                                                                                   classical, CR1
#> 26                                                                                                                                                                                        classical
#> 27                                                                                                                                                                                   classical, CR1
#> 28                                                                                                                                     classical, CR1 (classical only for a negative-binomial part)
#> 29                                                                                                                                     classical, CR1 (classical only for a negative-binomial part)
#> 30                                                                                                                                                                                   classical, CR0
#> 31                                                                                                                                                                                   classical, CR1
#> 32                                                                                                                                       classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 33                                                                                                                                                                                        classical
#> 34                                                                                                                             classical, HC0-HC5, CR0-CR3, CR1S (no HC2-HC5 for an AER::ivreg fit)
#> 35                                                                                                                                                                                        classical
#> 36                                                                                                                                                                        classical (the fit's own)
#> 37                                                                                                                                                classical (= nid), nid, iid, ker, rank, bootstrap
#> 38                                                                                                                                                                        classical (the fit's own)
#> 39 classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit)
#> 40                                                                                                                                                                                   classical, CR1
#> 41                                                                                                                                                                                        classical
#> 42                                                                                                                        classical, CR1 (classical only for an mgcv extended family other than nb)
#> 43                                                                                                                                                                                   classical, CR1
#> 44                                                                                                                                                                                        classical
#> 45                                                                                                                                                                                        classical
#> 46                                                                                                                                                                                        classical
#> 47                                                                                                                                                                         classical (design-based)
#> 48                                                                                                                                                                         classical (design-based)
#> 49                                                                                                                                                                         classical (design-based)
#> 50                                                                                                                                                                        classical (the posterior)
#> 51                                                                                                                                                                        classical (the posterior)
#>                                                                                                                         df
#> 1                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 2                                                                        Inf, number, residual, clusters (fit by clusters)
#> 3                                                                                                              Inf, number
#> 4                                                                                                    Inf, number, residual
#> 5                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 6                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 7                                                                       Inf, number, residual, clusters (vcov by clusters)
#> 8                                                                                                    Inf, number, residual
#> 9                                                          none (the tests are those of the fit, profile tests without df)
#> 10                                                         none (the tests are those of the fit, profile tests without df)
#> 11                                                         none (the tests are those of the fit, profile tests without df)
#> 12                                                                                                             Inf, number
#> 13                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 14                                                                                Inf, number, clusters (vcov by clusters)
#> 15                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 16                                                                                                   Inf, number, residual
#> 17                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 18                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 19                                                                                                   Inf, number, residual
#> 20                                                                       Inf, number, residual, clusters (fit by clusters)
#> 21                                                                                 Inf, number, clusters (fit by clusters)
#> 22                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 23                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 24                                                                                                             Inf, number
#> 25                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 26                                                                                                             Inf, number
#> 27                                                                                Inf, number, clusters (vcov by clusters)
#> 28                                                                                Inf, number, clusters (vcov by clusters)
#> 29                                                                                Inf, number, clusters (vcov by clusters)
#> 30                                                                                Inf, number, clusters (vcov by clusters)
#> 31                                                                                Inf, number, clusters (vcov by clusters)
#> 32                                                                                Inf, number, clusters (vcov by clusters)
#> 33                                                                                                             Inf, number
#> 34                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 35                                                                                                   Inf, number, residual
#> 36                                                                       Inf, number, residual, clusters (fit by clusters)
#> 37 Inf (vcov other than rank), number (vcov other than rank), residual (vcov other than rank), clusters (vcov by clusters)
#> 38                                                                       Inf, number, residual, clusters (fit by clusters)
#> 39                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 40                                                                                Inf, number, clusters (vcov by clusters)
#> 41                                                                                                   Inf, number, residual
#> 42                                                                      Inf, number, residual, clusters (vcov by clusters)
#> 43                                                                                Inf, number, clusters (vcov by clusters)
#> 44                                                                                                             Inf, number
#> 45                                                                                                             Inf, number
#> 46                                                                                                   Inf, number, residual
#> 47                                                                                                   Inf, number, residual
#> 48                                                                                                             Inf, number
#> 49                                                                                                             Inf, number
#> 50                                                                                     none (a posterior has no Wald test)
#> 51                                                                                     none (a posterior has no Wald test)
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
#> 15                                                          marginal, conditional, zero
#> 16                                                          marginal, conditional, zero
#> 17 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 18                                                          marginal, conditional, zero
#> 19                                                                                    -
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
#> 42                                                                                    -
#> 43                                                                                    -
#> 44                                                                                    -
#> 45                                                                                    -
#> 46                                                                                    -
#> 47                                                                                    -
#> 48                                                                                    -
#> 49                                                                                    -
#> 50                                                                          conditional
#> 51                                                                          conditional
#>      vif                                       ci_method
#> 1   TRUE          wald, boot_percentile (vcov bootstrap)
#> 2   TRUE                                            wald
#> 3   TRUE                                            wald
#> 4   TRUE                                            wald
#> 5   TRUE                                            wald
#> 6   TRUE wald, profile, boot_percentile (vcov bootstrap)
#> 7   TRUE          wald, boot_percentile (vcov bootstrap)
#> 8   TRUE                                            wald
#> 9   TRUE                                            wald
#> 10  TRUE                                            wald
#> 11  TRUE                                            wald
#> 12  TRUE                                            wald
#> 13  TRUE                                            wald
#> 14  TRUE                                            wald
#> 15  TRUE                                            wald
#> 16  TRUE                                            wald
#> 17  TRUE                                            wald
#> 18  TRUE                                            wald
#> 19  TRUE                                            wald
#> 20  TRUE                                            wald
#> 21  TRUE                                            wald
#> 22  TRUE                                   wald, profile
#> 23  TRUE                                   wald, profile
#> 24  TRUE                                            wald
#> 25 FALSE                                            wald
#> 26 FALSE                                            wald
#> 27 FALSE                                            wald
#> 28  TRUE                                            wald
#> 29  TRUE                                            wald
#> 30  TRUE                                            wald
#> 31  TRUE                                            wald
#> 32  TRUE                                            wald
#> 33  TRUE                                            wald
#> 34  TRUE                                            wald
#> 35  TRUE                                            wald
#> 36  TRUE                                            wald
#> 37  TRUE          wald, boot_percentile (vcov bootstrap)
#> 38  TRUE                                            wald
#> 39  TRUE                                            wald
#> 40  TRUE                                            wald
#> 41  TRUE                                            wald
#> 42 FALSE                                            wald
#> 43  TRUE                                            wald
#> 44 FALSE                                   wald, profile
#> 45 FALSE                                            wald
#> 46 FALSE                                            wald
#> 47 FALSE                                            wald
#> 48 FALSE                                            wald
#> 49 FALSE                                            wald
#> 50 FALSE                                       wald, hdi
#> 51 FALSE                                       wald, hdi
#>                                                                                                                                                                                                                                     standardized
#> 1                                                                                                                                                                                                                   refit, posthoc, basic, smart
#> 2                                                                                                                                                                                                                                              -
#> 3                                                                                                                                                                                                                                              -
#> 4                                                                                                                                                                                                                                              -
#> 5                                                                                                                                                                                                                                              -
#> 6                                                                                                                                                                                                refit, posthoc, basic, smart, pseudo (binomial)
#> 7                                                                                                                                                                                                                   refit, posthoc, basic, smart
#> 8                                                                                                                                                                                                refit, posthoc, basic, smart, pseudo (binomial)
#> 9                                                                                                                                                                                                                                              -
#> 10                                                                                                                                                                                                                                             -
#> 11                                                                                                                                                                                                                                             -
#> 12                                                                                                                                                                                                                                             -
#> 13                                                                                                                                                                                                                                             -
#> 14                                                                                                                                                                                                                                             -
#> 15                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 16                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 17 refit (not the ordinal family), posthoc (replaced by refit, not the ordinal family), basic (replaced by refit, not the ordinal family), smart (replaced by refit, not the ordinal family), pseudo (replaced by refit, not the ordinal family)
#> 18                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 19                                                                                                                                                                                                                                             -
#> 20                                                                                                                                                                                                                                             -
#> 21                                                                                                                                                                                                                                             -
#> 22                                                                                                                                                                                                                                             -
#> 23                                                                                                                                                                                                                                             -
#> 24                                                                                                                                                                                                                                             -
#> 25                                                                                                                                                                                                                                             -
#> 26                                                                                                                                                                                                                                             -
#> 27                                                                                                                                                                                                                                             -
#> 28                                                                                                                                                                                                                                             -
#> 29                                                                                                                                                                                                                                             -
#> 30                                                                                                                                                                                                                                             -
#> 31                                                                                                                                                                                                                                             -
#> 32                                                                                                                                                                                                                                             -
#> 33                                                                                                                                                                                                                                             -
#> 34                                                                                                                                                                                                                                             -
#> 35                                                                                                                                                                                                                                             -
#> 36                                                                                                                                                                                                                                             -
#> 37                                                                                                                                                                                                                                             -
#> 38                                                                                                                                                                                                                                             -
#> 39                                                                                                                                                                                                                                             -
#> 40                                                                                                                                                                                                                                             -
#> 41                                                                                                                                                                                                                                             -
#> 42                                                                                                                                                                                                                                             -
#> 43                                                                                                                                                                                                                                             -
#> 44                                                                                                                                                                                                                                             -
#> 45                                                                                                                                                                                                                                             -
#> 46                                                                                                                                                                                                                                             -
#> 47                                                                                                                                                                                                                                             -
#> 48                                                                                                                                                                                                                                             -
#> 49                                                                                                                                                                                                                                             -
#> 50                                                                                                                                                             posthoc (fixed-effects fit), basic (fixed-effects fit), smart (fixed-effects fit)
#> 51                                                                                                                                                             posthoc (fixed-effects fit), basic (fixed-effects fit), smart (fixed-effects fit)
#>                                                                              nested
#> 1                                                                               yes
#> 2                                                                                 -
#> 3                                                                                 -
#> 4                                                                                 -
#> 5                                                                               yes
#> 6                                                                               yes
#> 7                                                                               yes
#> 8                                                          yes (maximum likelihood)
#> 9                                                                                 -
#> 10                                                                                -
#> 11                                                                                -
#> 12                                                                                -
#> 13                                                                              yes
#> 14                                                                              yes
#> 15                                                                              yes
#> 16                                                                              yes
#> 17                              yes (maximum likelihood, or the same fixed effects)
#> 18                              yes (maximum likelihood, or the same fixed effects)
#> 19                              yes (maximum likelihood, or the same fixed effects)
#> 20 yes (model-based variance, by maximum likelihood or with the same fixed effects)
#> 21                                                                                -
#> 22                                                                              yes
#> 23                                                                              yes
#> 24                                                                                -
#> 25                                                                              yes
#> 26                                                                              yes
#> 27                                                                              yes
#> 28                                                                              yes
#> 29                                                                              yes
#> 30                                                                              yes
#> 31                                                                              yes
#> 32                                                                              yes
#> 33                                                                              yes
#> 34                                                                                -
#> 35                                                                                -
#> 36                                                                                -
#> 37                                                                              yes
#> 38                  yes (change rows empty for an IV fit without a robust variance)
#> 39                                                                                -
#> 40                                                                              yes
#> 41                                                         yes (maximum likelihood)
#> 42                yes (change rows empty when the effective df grow by less than 1)
#> 43                                                                              yes
#> 44                                               yes (family with a log-likelihood)
#> 45                                                                                -
#> 46                                                                              yes
#> 47                                                                                -
#> 48                                                                                -
#> 49                                                                                -
#> 50                                                                                -
#> 51                                                                                -
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                        columns
#> 1                                                                                                                                                                                                                                                                                            beta, t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, partial_f, partial_p, partial_f2, partial_f2_ci, partial_eta2, partial_eta2_ci, partial_omega2, partial_omega2_ci, vif
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                     t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                 t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                     t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                     t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 6                                                                                                                                                                                                                      beta, t, p, p_adj, df (estimated dispersion, or vcov CR0 to CR3), ame, ame_se, ame_ci, ame_p, ame_df (estimated dispersion, or vcov CR0 to CR3), partial_f (estimated dispersion), partial_chi2 (fixed dispersion), partial_p, vif, n_events (binomial)
#> 7                                                                                                                                                                                                                                                                                                                                                  beta, t, p, p_adj, df (vcov CR0 to CR3), ame, ame_se, ame_ci, ame_p, ame_df (vcov CR0 to CR3), partial_chi2, partial_p, vif
#> 8                                                                                                                                                                                                                                                                                                                       beta, t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_f (estimated dispersion, maximum likelihood), partial_chi2, partial_p, vif, n_events (binomial)
#> 9                                                                                                                                                                                                                                                                                                                                                                                    t, p, p_adj, df (profile tests), ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                        t, p, p_adj, df, vif
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                            t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, vif
#> 12                                                                                                                                                                                                                                                                                                            t, p, p_adj, ame (not the BY and WBY methods), ame_se (not the BY and WBY methods), ame_ci (not the BY and WBY methods), ame_p (not the BY and WBY methods), vif
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 15                                                                                                                                                                                                                                             beta, t, p, p_adj, df (lmerTest fit, or vcov CR0 to CR3 or kenward-roger), ame, ame_se, ame_ci, ame_p, ame_df (lmerTest fit, or vcov CR0 to CR3 or kenward-roger), partial_f (vcov kenward-roger), partial_chi2, partial_p, vif
#> 16                                                                                                                                                                                                                                                                                                                                                                            beta, t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif, n_events (binomial)
#> 17                                                                                                                                                                                       beta (not the ordinal family), t, p, p_adj, ame (not the ordinal family or a REML fit), ame_se (not the ordinal family or a REML fit), ame_ci (not the ordinal family or a REML fit), ame_p (not the ordinal family or a REML fit), partial_chi2, partial_p, vif, n_events (binomial)
#> 18                                                                                                                                                                                                                                                                                                                                                                                     beta, t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, partial_chi2, partial_p, vif
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                    t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 20                                                                                                                                                                                                                                                                                                                                                                                           t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, partial_chi2, partial_p, vif
#> 21                                                                                                                                                                                                                                                                                                                                                                                                           t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif, n_events (binomial)
#> 22                                                                                                                                                                                                                                                                                                                                                                                                       t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                            t, p, p_adj, vif
#> 25                                                                                                                                                                                                                                                                                                                                                                                                                                     t, p, p_adj, ame, ame_se, ame_ci, ame_p
#> 26                                                                                                                                                                                                                                                                                                                                                                                                                                     t, p, p_adj, ame, ame_se, ame_ci, ame_p
#> 27                                                                                                                                                                                                                                                                                                                                                                                                                                                                 t, p, p_adj
#> 28                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 29                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 30 t, p, p_adj, partial_chi2, partial_p, vif, n_events (right-censored without entry time), rmst (right-censored without entry time), rmst_se (right-censored without entry time), rmst_ci (right-censored without entry time), rmst_p (right-censored without entry time), risk_diff (right-censored without entry time), risk_diff_se (right-censored without entry time), risk_diff_ci (right-censored without entry time), risk_diff_p (right-censored without entry time)
#> 31                                                                                                                                                                                                                   t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif, rmst (no strata), rmst_se (no strata), rmst_ci (no strata), rmst_p (no strata), risk_diff (no strata), risk_diff_se (no strata), risk_diff_ci (no strata), risk_diff_p (no strata)
#> 32                                                                                                                                                                                                                                                                                                                                                                                                                                                            t, p, p_adj, vif
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                                                            t, p, p_adj, vif
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                    t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                    t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 36                                                                                                                                                                                                                                                                                                                                                                                                                    t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 37                                                                                                                                                                                                                                                t, p, p_adj, df (vcov other than bootstrap or rank), ame (vcov other than rank), ame_se (vcov other than rank), ame_ci (vcov other than rank), ame_p (vcov other than rank), ame_df (vcov other than bootstrap or rank), vif
#> 38                                                        t, p, p_adj, df (feols), ame (not a GLM with fixed effects, nor an IV fit without exogenous regressor), ame_se (not a GLM with fixed effects, nor an IV fit without exogenous regressor), ame_ci (not a GLM with fixed effects, nor an IV fit without exogenous regressor), ame_p (not a GLM with fixed effects, nor an IV fit without exogenous regressor), ame_df (feols, not IV without exogenous regressor), vif
#> 39                                                                                                                                                                                                                                                                                                                                      t, p, p_adj, df (not random, not IV), ame (not IV), ame_se (not IV), ame_ci (not IV), ame_p (not IV), ame_df (not random, not IV), vif
#> 40                                                                                                                                                                                                                                                                                                                                                                                                       t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif
#> 41                                                                                                                                                                                                                                                                                                                                                                                                                                   t, p, p_adj, df, vif (maximum likelihood)
#> 42                                                                                                                                                                                                                                                                                                                                                                           t, p, p_adj, df (estimated dispersion), ame, ame_se, ame_ci, ame_p, ame_df (estimated dispersion)
#> 43                                                                                                                                                                                                                                                                                                                                                                                                                                t, p, p_adj, ame, ame_se, ame_ci, ame_p, vif
#> 44                                                                                                                                                                                                                                                                                 t, p, p_adj, ame (family with the table of its model), ame_se (family with the table of its model), ame_ci (family with the table of its model), ame_p (family with the table of its model)
#> 45                                                                                                                                                                                                                                                                                                                                                                                                                                                                 t, p, p_adj
#> 46                                                                                                                                                                                                                                                                                                                                                                                                                                                             t, p, p_adj, df
#> 47                                                                                                                                                                                                                                                                                                                                                                                                                         t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df
#> 48                                                                                                                                                                                                                                                                                                                                                                                                                         t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df
#> 49                                                                                                                                                                                                                                                                                                                                                                                                                                                   t, p, p_adj, df, n_events
#> 50                                                                                                                                                                                                                                                                                                                                                                                           beta (fixed-effects fit), ame, ame_se, ame_ci, pd, rhat, ess_bulk, ess_tail, mcse
#> 51                                                                                                                                                                                                                                                                                                                                                                                           beta (fixed-effects fit), ame, ame_se, ame_ci, pd, rhat, ess_bulk, ess_tail, mcse
#>                                                                                                                                                                                                                                                                                                                                                                                                            fit_stats_default
#> 1                                                                                                                                                                                                                                                                                                                                                                                                           nobs, r2, adj_r2
#> 2                                                                                                                                                                                                                                                                                                                                                                     fixed_effects (with fixed_effects =), nobs, r2, adj_r2
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 4                                                                                                                                                                                                                                                                                                                                                                                             nobs, r2_robust, adj_r2_robust
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, r2
#> 6                                                                                                                                                                                                                                                                              nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic (not quasi)
#> 7                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta, pseudo_r2_mcfadden, aic
#> 8                                                                                                                                                                                                       nobs, pseudo_r2_tjur (binomial logit, binary outcome, maximum likelihood), pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), r2_deviance (Gaussian, Gamma, maximum likelihood), aic (maximum likelihood)
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                       nobs
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 13                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson), r2_deviance (Gaussian, Gamma), aic
#> 14                                                                                                                                                                                                                                                                                                                                                            nobs, pseudo_r2_tjur (binary outcome), pseudo_r2_mcfadden, aic
#> 15                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 16                                                                                                                                                                                                                                                                                                        nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 17 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 18                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 20                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#> 21                                                                                                                                                                                                                                                                                                                                                                                          nobs, n_groups, max_cluster_size
#> 22                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 23                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 24                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#> 25                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 26                                                                                                                                                                                                                                                                                                                                                                                             nobs, pseudo_r2_mcfadden, aic
#> 27                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 28                                                                                                                                                                                                                                                                                                                                                                                      nobs, theta (negative binomial), aic
#> 29                                                                                                                                                                                                                                                                                                                                                                                      nobs, theta (negative binomial), aic
#> 30                                                                                                                                                                                                                                                                                                                                                                                                       nobs, n_events, aic
#> 31                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 32                                                                                                                                                                                                                                                                                                                                                                                                       nobs, n_events, aic
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 36                                                                                                                                                                                                                                                                                                                                                                                fixed_effects (with fixed_effects =), nobs
#> 37                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 38                                                                                                                                                                             fixed_effects (with fixed effects), nobs, theta (negative binomial), r2 (feols, not IV), within_r2 (feols with fixed effects, not IV), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma), aic (not IV)
#> 39                                                                                                                                                                                                              fixed_effects (within), nobs, n_groups, r2 (pooling, fd or between, not IV), adj_r2 (pooling, fd or between, not IV), within_r2 (within, not IV), overall_r2 (random, not IV), icc (random, one-way, not IV)
#> 40                                                                                                                                                                                                                                                                                                                                                                                               nobs, sigma (Gaussian), aic
#> 41                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 42                                                                                                                                                                                                                    nobs, theta (nb()), phi (betar()), pseudo_r2_tjur (binomial logit, binary outcome), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma, Tweedie), aic (not quasi)
#> 43                                                                                                                                                                                                                                                                                                                                                                                       nobs, phi (constant precision), aic
#> 44                                                                                                                                                                                                                                                                                                    nobs, theta (negative binomial), phi (beta-binomial), sigma (tobit), pseudo_r2_mcfadden (named family, not tobit), aic
#> 45                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), phi (beta-binomial), sigma (tobit)
#> 46                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 47                                                                                                                                                                                                                                                                                                                                                                                                  nobs, weighted_nobs, aic
#> 48                                                                                                                                                                                                                                                                                                                                                                                                       nobs, weighted_nobs
#> 49                                                                                                                                                                                                                                                                                                                                                                                             nobs, weighted_nobs, n_events
#> 50                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_bayes
#> 51                                                                                                                                                                                                                                                                                                                                                                                                            nobs, r2_bayes
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    fit_stats
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, weighted_nobs (weighted fit), r2, adj_r2, omega2, sigma, rmse, f2, aic, aicc, bic, deviance, log_lik
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, r2, adj_r2, fixed_effects (with fixed_effects =), within_r2 (with fixed_effects =), n_groups (with fixed_effects =), sigma
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, sigma
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_robust, adj_r2_robust, sigma, n_outliers
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, r2, sigma, aic, aicc, bic, deviance, log_lik
#> 6                                                                                                                                                                                                                                                                                                                                                                              nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), sigma, rmse, aic (not quasi), aicc (not quasi), bic (not quasi), deviance, log_lik (not quasi)
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, r2_deviance, theta, alpha, rmse, aic, aicc, bic, deviance, log_lik
#> 8                                                                                                                                                                                                                                                     nobs, pseudo_r2_mcfadden (binomial or Poisson, maximum likelihood), pseudo_r2_nagelkerke (binomial or Poisson, maximum likelihood), pseudo_r2_tjur (binomial), r2_deviance (not binomial, maximum likelihood), sigma, rmse, aic (maximum likelihood), aicc (maximum likelihood), bic (maximum likelihood), deviance (maximum likelihood), log_lik (maximum likelihood)
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, pseudo_r2_tjur
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, pseudo_r2_tjur
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, pseudo_r2_tjur
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, pseudo_r2_mcfadden (binomial, Poisson), pseudo_r2_nagelkerke (binomial, Poisson), pseudo_r2_tjur (binomial), r2_deviance (not binomial), aic, aicc, bic, deviance, log_lik
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, pseudo_r2_tjur (binary outcome), aic, aicc, bic, deviance, log_lik
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 17 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
#> 21                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        nobs, qic, qicu, scale, max_cluster_size, n_groups
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, log_lik
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
#> 25                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 26                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, pseudo_r2_mcfadden, pseudo_r2_nagelkerke, aic, aicc, bic, deviance, log_lik
#> 27                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 28                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 29                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, theta (negative binomial), alpha (negative binomial), aic, aicc, bic, log_lik
#> 30                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, n_events, aic, aicc, bic, log_lik, concordance
#> 31                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, sigma (no strata), aic, aicc, bic, log_lik
#> 32                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, n_events, aic, aicc, bic, log_lik
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, r2, adj_r2, sigma
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   nobs, r2, adj_r2, sigma
#> 36                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2, adj_r2, fixed_effects (with fixed_effects =), within_r2 (with fixed_effects =), n_groups (with fixed_effects =), sigma
#> 37                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, aic, aicc, log_lik
#> 38                                                                                                                                                                                                                           nobs, r2 (feols), adj_r2 (feols), pseudo_r2_mcfadden (binomial, Poisson, negative binomial), r2_deviance (Gaussian, Gamma), theta (negative binomial), alpha (negative binomial), fixed_effects (with fixed effects), within_r2 (feols with fixed effects), n_groups (with fixed effects), sigma (not negative binomial), aic (not IV), aicc (not IV), bic (not IV), deviance, log_lik (not IV)
#> 39                                                                                                                                                                                                                                                                                                                       nobs, r2 (not random, not IV), adj_r2 (pooling, fd or between, not IV), fixed_effects (within), within_r2 (within or random or between, not IV), between_r2 (within or random or between, unweighted), overall_r2 (within or random or between, unweighted), n_groups, icc (random, one-way), sigma
#> 40                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 41                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             nobs, aic, aicc, bic, log_lik
#> 42                                                                                                                                                                                                                                                                                 nobs, adj_r2, pseudo_r2_mcfadden (binomial, Poisson, negative binomial), pseudo_r2_nagelkerke (binomial, Poisson, negative binomial), pseudo_r2_tjur (binomial), r2_deviance (nb() or tw() or a glm family other than binomial), theta (nb()), alpha (nb()), phi (betar()), sigma (glm family or tw()), aic, aicc, bic, deviance, log_lik
#> 43                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, pseudo_r2_ferrari, phi, aic, aicc, bic, log_lik
#> 44                                                                                                                                                                                                                                                                                                                                    nobs, weighted_nobs (weighted fit), pseudo_r2_mcfadden (named family, not tobit), pseudo_r2_nagelkerke (named family, not tobit), sigma (tobit), theta (negative binomial), alpha (negative binomial), phi (beta-binomial), aic, aicc, bic, deviance (family with a deviance), log_lik
#> 45                                                                                                                                                                                                                                                                                                                                                                                                                                                  nobs, weighted_nobs (weighted fit), sigma (tobit), theta (negative binomial), alpha (negative binomial), phi (beta-binomial), deviance (family with a deviance), log_lik
#> 46                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            nobs, sigma, aic, aicc, bic, deviance, log_lik
#> 47                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           nobs, weighted_nobs, aic, eff_p
#> 48                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       nobs, weighted_nobs
#> 49                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, weighted_nobs, n_events, concordance
#> 50                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2_bayes, elpd_loo, looic, waic
#> 51                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, r2_bayes, elpd_loo, looic, waic

# All engines of one family:
subset(table_regression_models(), family == "Mixed effects")
#>           family    class             engine
#> 15 Mixed effects  lmerMod       lme4::lmer()
#> 16 Mixed effects glmerMod      lme4::glmer()
#> 17 Mixed effects  glmmTMB glmmTMB::glmmTMB()
#> 18 Mixed effects      lme        nlme::lme()
#> 19 Mixed effects      gls        nlme::gls()
#> 20 Mixed effects     mmrm       mmrm::mmrm()
#>                                              ame
#> 15                                           yes
#> 16                                           yes
#> 17 yes (no for the ordinal family or a REML fit)
#> 18                                           yes
#> 19                                           yes
#> 20                                           yes
#>                                                     exponentiate
#> 15                                                             -
#> 16                                               OR / IRR (link)
#> 17 link-dependent (IRR for count families, OR for ordinal logit)
#> 18                                                             -
#> 19                                                             -
#> 20                                                             -
#>                                                                                                                                                                                                                              blocks
#> 15                                                                                                                                                                                                                   Random effects
#> 16                                                                                                                                                                                                                   Random effects
#> 17 Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family)
#> 18                                                                                                                                                                                                                   Random effects
#> 19                                                                                                                                                                                                                                -
#> 20                                                                                                                                                                                                                                -
#>                                                                                                                  vcov
#> 15 classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance)
#> 16                                                                                                          classical
#> 17                                                classical, CR0, CR1 (classical only for REML or the ordinal family)
#> 18                                        classical, CR0-CR3 (classical only with contrasts other than the session's)
#> 19                                                                                                          classical
#> 20                                                                                          classical (the fit's own)
#>                                                    df
#> 15 Inf, number, residual, clusters (vcov by clusters)
#> 16                              Inf, number, residual
#> 17 Inf, number, residual, clusters (vcov by clusters)
#> 18 Inf, number, residual, clusters (vcov by clusters)
#> 19                              Inf, number, residual
#> 20  Inf, number, residual, clusters (fit by clusters)
#>                                                                                  ame_re
#> 15                                                          marginal, conditional, zero
#> 16                                                          marginal, conditional, zero
#> 17 marginal (no zero-inflation, hurdle, truncated or ordered family), conditional, zero
#> 18                                                          marginal, conditional, zero
#> 19                                                                                    -
#> 20                                                                                    -
#>     vif ci_method
#> 15 TRUE      wald
#> 16 TRUE      wald
#> 17 TRUE      wald
#> 18 TRUE      wald
#> 19 TRUE      wald
#> 20 TRUE      wald
#>                                                                                                                                                                                                                                     standardized
#> 15                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 16                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 17 refit (not the ordinal family), posthoc (replaced by refit, not the ordinal family), basic (replaced by refit, not the ordinal family), smart (replaced by refit, not the ordinal family), pseudo (replaced by refit, not the ordinal family)
#> 18                                                                                                                          refit, posthoc (replaced by refit), basic (replaced by refit), smart (replaced by refit), pseudo (replaced by refit)
#> 19                                                                                                                                                                                                                                             -
#> 20                                                                                                                                                                                                                                             -
#>                                                                              nested
#> 15                                                                              yes
#> 16                                                                              yes
#> 17                              yes (maximum likelihood, or the same fixed effects)
#> 18                              yes (maximum likelihood, or the same fixed effects)
#> 19                              yes (maximum likelihood, or the same fixed effects)
#> 20 yes (model-based variance, by maximum likelihood or with the same fixed effects)
#>                                                                                                                                                                                                                                                                                  columns
#> 15                                                       beta, t, p, p_adj, df (lmerTest fit, or vcov CR0 to CR3 or kenward-roger), ame, ame_se, ame_ci, ame_p, ame_df (lmerTest fit, or vcov CR0 to CR3 or kenward-roger), partial_f (vcov kenward-roger), partial_chi2, partial_p, vif
#> 16                                                                                                                                                                                      beta, t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif, n_events (binomial)
#> 17 beta (not the ordinal family), t, p, p_adj, ame (not the ordinal family or a REML fit), ame_se (not the ordinal family or a REML fit), ame_ci (not the ordinal family or a REML fit), ame_p (not the ordinal family or a REML fit), partial_chi2, partial_p, vif, n_events (binomial)
#> 18                                                                                                                                                                                               beta, t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, partial_chi2, partial_p, vif
#> 19                                                                                                                                                                                                                              t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, vif
#> 20                                                                                                                                                                                                     t, p, p_adj, df, ame, ame_se, ame_ci, ame_p, ame_df, partial_chi2, partial_p, vif
#>                                                                                                                                                                                                                                                                                                                                                                                                            fit_stats_default
#> 15                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 16                                                                                                                                                                                                                                                                                                        nobs, n_groups, theta (negative binomial), icc (binomial or Poisson family), r2_marginal, r2_conditional, aic, bic
#> 17 nobs, n_groups, theta (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), aic, bic
#> 18                                                                                                                                                                                                                                                                                                                                                                nobs, n_groups, icc, r2_marginal, r2_conditional, aic, bic
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                 nobs, aic
#> 20                                                                                                                                                                                                                                                                                                                                                                                                  nobs, n_groups, aic, bic
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    fit_stats
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, deviance, log_lik
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                     nobs, theta (negative binomial), alpha (negative binomial), r2_marginal, r2_conditional, n_groups, icc (binomial or Poisson family), sigma (not negative binomial), aic, aicc, bic, deviance, log_lik
#> 17 nobs, theta (NB2 family, no dispersion formula), alpha (NB2 family, no dispersion formula), delta (NB1 family, no dispersion formula), phi (beta family, no dispersion formula), r2_marginal (no ordinal or beta family, zero-inflation or dispersion formula), r2_conditional (no ordinal, beta or truncated family, zero-inflation or dispersion formula), n_groups, icc (Gaussian, binomial or Poisson family, no zero-inflation or dispersion formula), sigma (Gaussian, Gamma, Poisson, binomial or Tweedie family, no dispersion formula), aic, aicc, bic, deviance (no ordinal, truncated or beta family), log_lik
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          nobs, r2_marginal, r2_conditional, n_groups, icc, sigma, aic, aicc, bic, log_lik
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      nobs, sigma, aic, aicc, bic, log_lik
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         nobs, n_groups, aic, aicc, bic, deviance, log_lik
```
