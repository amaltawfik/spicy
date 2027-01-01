# Supported models

``` r

library(spicy)
```

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
takes fitted model objects, never raw data plus a formula, and renders
them as publication-ready regression tables. For a supported class,
every number is validated against a field reference (the model’s own
[`summary()`](https://rdrr.io/r/base/summary.html), `sandwich`,
`clubSandwich`, `marginaleffects`, `effectsize`, `performance`, Stata or
SPSS conventions). A request the class cannot honor is **refused with a
classed error** that names what is available. A request that would
change nothing, such as `exponentiate = TRUE` on an identity link, only
warns.

This article is the map. Each family below links to a dedicated article
that walks through its behavior in depth.

## Choosing a model

Most readers arrive with another question: “I have this outcome. Which
model do I fit?” The table below answers it for the situations applied
work meets most often. It recommends and explains. The choice stays
yours: it depends on your design and your estimand, and spicy renders
whichever defensible model you fit.

| Your outcome | The situation | Reach for | Notes |
|----|----|----|----|
| Continuous | roughly symmetric errors, independent observations | [`lm()`](https://rdrr.io/r/stats/lm.html) | the default choice; `beta` for standardized effects |
| Continuous | positive and right-skewed | `glm(family = Gamma("log"))` | `exponentiate = TRUE` gives mean ratios (MR) |
| Continuous | censored at a bound (floor/ceiling) | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) |  |
| Continuous | outlying responses distort the fit | [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html) (`setting = "KS2014"`), or [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) | MM-estimation: the estimates themselves resist outliers; fit `lmrob()` after [`set.seed()`](https://rdrr.io/r/base/Random.html), its first step draws random subsamples |
| Binary or count | a few observations distort the fit | [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html) | robust quasi-likelihood; OR or IRR via `exponentiate` |
| Continuous | the median or another quantile is the estimand | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | one model per quantile; effects are quantile-specific |
| Binary | independent observations | `glm(family = binomial())` | OR via `exponentiate`; add `"ame"` for probability effects |
| Binary | overdispersed grouped binomial data | `glm(family = quasibinomial())` |  |
| Binary | separation, or few events | [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html) (or `flic()` / `flac()`), or `glm(method = brglm2::brglmFit)` | Firth’s penalized likelihood; profile penalized-likelihood tests for `logistf` |
| Ordered categories | a Likert scale, severity grades | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | thresholds render as a labeled block; AME per category; `clm()` also fits partial proportional odds |
| Ordered categories | clustered or repeated measures | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) or `glmmTMB::glmmTMB(family = glmmTMB::ordinal())` | thresholds and random effects as labeled blocks; Wald only, no AME |
| Unordered categories | 3+ nominal outcomes | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) or [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html) (without random effects); [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) for alternative-specific predictors | outcome categories render as column groups |
| Count | mean roughly equal to variance | `glm(family = poisson())` | IRR via `exponentiate`; rates via an [`offset()`](https://rdrr.io/r/stats/offset.html) |
| Count | variance well above the mean | [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) | models the overdispersion; `quasipoisson` merely widens the SEs |
| Count | more zeros than the count part explains | [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) / [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) | both components render as labeled blocks |
| Proportion, between 0 and 1 | rates, indices, shares | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) | an extended-support beta regression when some values are 0 or 1 |
| Any of the above | several parameters of the distribution depend on predictors, or a family no other engine has | [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) | one group of rows per linear predictor |
| Time-to-event | independent observations | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | HR, plus adjusted RMST and risk-difference columns |
| Time-to-event | a parametric survival-time model | [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) | time ratios (TR) via `exponentiate` |
| Any of the above | clustered or repeated measures | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) / [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) **or** [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) | *the distinction below matters* |
| Any of the above | many absorbed fixed effects (panel) | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html) / [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html) | the absorbed factors render as a Yes/No block |
| Continuous | a panel: fixed or random effects, first differences, between | [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) | the within effects render as a Yes/No block, random effects as variance components |
| Any of the above | a complex survey design | [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) | design-based SEs are the inference |
| Any of the above | smooth nonlinear terms | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) / [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) | smooth terms render as a labeled block (edf and test) |
| Any of the above | a Bayesian analysis | [`rstanarm::stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html) / [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) | posterior median, MAD SD, credible intervals, probability of direction on request |
| Any of the above | an endogenous predictor, an instrument | [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html) / [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) / [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) |  |

Three distinctions the table cannot compress:

**Clustered data: marginal or conditional?** For repeated or clustered
measurements, [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and
[`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) answer
*different questions*. A mixed model is *subject-specific*: its odds
ratio compares outcomes within the same cluster. GEE is
*population-averaged*: its odds ratio compares whole subpopulations,
which is usually the public-health question. Under a logit link the two
differ: the population-averaged OR is attenuated toward the null
relative to the subject-specific one. The choice follows from your
estimand. spicy renders both with their own correct inference
(boundary-corrected random-effect tests for the former, the native
sandwich SEs and working correlation for the latter).

**Binary outcomes: OR, RR, or a probability effect?** The odds ratio is
the default because the logit is; it is also routinely misread as a risk
ratio. When the RR is the estimand, fit the log link (`binomial("log")`)
and spicy labels the exponentiated coefficient RR. Log-binomial models
can fail to converge when the outcome is common. When what you need is
“how many percentage points does this predictor change the probability”,
add `show_columns = c("b", "ame")`. The average marginal effect is the
quantity most readers want, and it sidesteps both ratio debates. For
ordinal and multinomial models spicy gives it per outcome category.

**Survival: beyond the hazard ratio.** The HR is non-collapsible:
adjusting for a prognostic covariate changes it even without
confounding. When proportional hazards fail, the single reported HR is
an average whose weights depend on censoring and follow-up. spicy’s
`rmst` and `risk_diff` columns give covariate-adjusted differences in
restricted mean survival time (RMST) and in cumulative incidence, by
g-computation. A reader can act on these absolute, time-anchored
quantities. They are available for
[`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
[`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html),
[`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
`flexsurvreg()` and
[`svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) fits in a
single table, and for
[`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) in the
univariable screen of
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md).

And when you fit something the guide does not cover: if the class is
supported, the registry below renders it; if it is not, spicy refuses
with a classed error that lists the supported classes and points to
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
(see [*When a class is not supported*](#when-a-class-is-not-supported)).
It never dresses a model it does not understand as one it does:
`fallback` shows what a tidier returns for it, and says so.

## The registry

The table is generated from the same internal registry that the package
itself uses, so it cannot drift from the code. Call
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
to get it as a data frame. The data frame also holds the values of
`vcov` each class accepts (next section), the values of the arguments
`df`, `ci_method`, `standardized` and `nested` (columns of the same
names), the tokens of `show_columns` beyond the estimate, its standard
error and its interval (`columns`), what the AME of a mixed model does
with its random effects (`ame_re`), and the fit statistics shown by
default (`fit_stats_default`) and on request (`fit_stats`).

| Family | Class | Engine | AME | Exponentiate | Blocks |
|:---|:---|:---|:---|:---|:---|
| Linear | `lm` | [`stats::lm()`](https://rdrr.io/r/stats/lm.html) | yes | \- | \- |
|  | `lm_robust` | [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html) | yes | \- | \- |
|  | `rlm` | [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) | yes | \- | \- |
|  | `lmrob` | [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html) | yes | \- | \- |
|  | `ols` | [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) | yes | \- | \- |
| Generalized linear | `glm` | [`stats::glm()`](https://rdrr.io/r/stats/glm.html) | yes | OR / IRR / RR / MR / HR (link) | \- |
|  | `negbin` | [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) | yes | IRR | \- |
|  | `brglmFit` | `stats::glm(method = brglm2::brglmFit)` | yes | OR / IRR / RR / MR / HR (link) | \- |
|  | `logistf` | [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html) | yes | OR | \- |
|  | `flic` | [`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html) | yes | OR | \- |
|  | `flac` | [`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html) | yes | OR | \- |
|  | `glmrob` | [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html) | yes (no for the BY and WBY methods) | OR / IRR / MR (link) | \- |
|  | `Glm` | [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) | yes | link-dependent | \- |
|  | `lrm` | [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | yes (per category for an ordinal outcome) | OR | Thresholds (ordinal outcome) |
| Mixed effects | `lmerMod` | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) | yes | \- | Random effects |
|  | `glmerMod` | [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) | yes | OR / IRR (link) | Random effects |
|  | `glmmTMB` | [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) | yes (no for the ordinal family or a REML fit) | link-dependent (IRR for count families, OR for ordinal logit) | Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family); Random effects, zero-inflation (random terms of ziformula); Random effects, zero hurdle, Pr(y = 0) (random terms of ziformula); Random effects, dispersion (random terms of dispformula); Random effects, precision (random terms of dispformula) |
|  | `lme` | [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) | yes | \- | Random effects |
|  | `gls` | [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) | yes | \- | \- |
|  | `mmrm` | [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html) | yes | \- | \- |
| Population-averaged (GEE) | `geeglm` | [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) | yes | OR / IRR / RR / MR / HR (link) | \- |
| Ordinal | `polr` | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) | per category | OR (logit) | Thresholds |
|  | `clm` | [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) | per category | OR (logit) | Thresholds; Non-proportional effects (nominal =); Scale effects (scale =) |
|  | `clmm` | [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) | no | OR (logit) | Thresholds; Random effects |
| Multinomial | `multinom` | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) | per outcome | OR | per-outcome blocks |
|  | `mblogit` | [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html) | per outcome | OR | per-outcome blocks |
|  | `mlogit` | [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) | per alternative (no for a model other than the multinomial logit) | OR (no for a nested, a heteroscedastic or a probit model) | per-alternative rows; Error terms (nested, heteroscedastic or probit model); Random coefficients (mixed logit) |
| Counts, two-part | `zeroinfl` | [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero-inflation |
|  | `hurdle` | [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) | yes (combined response) | IRR (count) + OR (logit zero part) | Zero hurdle |
| Survival | `coxph` | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | RMST / risk diff | HR | \- |
|  | `survreg` | [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) | yes (median survival time) + RMST / risk diff | TR (log-scale distributions) | \- |
|  | `cph` | [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) | RMST / risk diff | HR | \- |
|  | `flexsurvreg` | [`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html) | RMST / risk diff | TR / HR / OR (by distribution) | \- |
| Instrumental variables | `ivreg` | [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html), [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) | yes | \- | \- |
|  | `rivreg` | `ivreg::ivreg(method = "M")`, `ivreg::ivreg(method = "MM")` | yes | \- | \- |
|  | `iv_robust` | [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) | yes | \- | \- |
| Quantile | `rq` | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) | yes | \- | \- |
| Panel, fixed effects | `fixest` | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html) | yes (no for a GLM with fixed effects or an IV fit without exogenous regressor) | OR / IRR (link) | \- |
|  | `plm` | [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) | yes (no for an IV fit) | \- | Random effects (random-effects model) |
| Tobit, selection | `tobit` | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) | yes (latent outcome) | \- | \- |
|  | `selection` | [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html) | yes (no for a treatment-effects model or an outcome in intervals) | \- | Error terms |
| Additive | `gam` | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) | yes | OR / IRR (link) | Smooth terms |
| Beta regression | `betareg` | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) | yes | OR (mean link); exp(B) for an extended support | Precision (y ~ x \| z) |
| Vector generalized linear | `vglm` | [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) | yes (no for a family without the table of its model; per category for an ordinal or multinomial one) | OR / IRR / HR (named family); exp(B) for a log or logit predictor | Thresholds (ordinal family); Non-proportional effects (effects not parallel); one group of rows per linear predictor |
|  | `pvgam` | [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) | yes (no for a family without the table of its model; per category for an ordinal or multinomial one) | as for vglm | Smooth terms |
| Nonlinear | `nls` | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) | yes (no for the plinear algorithm) | \- | \- |
| Survey-weighted | `svyglm` | [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) | yes (design-based) | OR / IRR | \- |
|  | `svyolr` | [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) | per category (design-based) | OR (logit) | Thresholds |
|  | `svycoxph` | [`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) | RMST / risk diff | HR | \- |
| Bayesian | `stanreg` | [`rstanarm::stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html), [`rstanarm::stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html) | yes (draws) | link-dependent | Random effects (if multilevel) |
|  | `brmsfit` | [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) | yes (draws) | link-dependent | Random effects (if multilevel) |

How to read the columns:

- **AME**: what `show_columns = c("b", "ame")` adds. `yes` is an average
  marginal effect on the response scale (a probability or rate effect
  for GLM families, the slope itself under identity). `per category`
  (ordinal, and the ordinal and multinomial families of
  [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html)) is the
  effect on each P(Y = k); `per outcome` (multinomial) is one effect per
  non-reference outcome.
  [`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)
  refuses AME, because the hazard scale has no marginal-probability
  effect. It provides covariate-adjusted `rmst` and `risk_diff` columns
  instead, as do [`rms::cph`](https://rdrr.io/pkg/rms/man/cph.html),
  [`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html) and
  `flexsurvreg`. `survreg` has both, with its AME on the median survival
  time. `yes (draws)` means the effect is computed per posterior draw
  and summarized as a posterior median with MAD SD and credible
  interval. Under every entry, the AME of a continuous predictor is the
  average slope by default; `ame_type = "unit"` or `"sd"` reports the
  average change for one unit or one standard deviation instead. A
  predictor that enters the model only through a threshold (`cut(x, 3)`,
  `x > 5`) has no average slope, and its AME cells stay empty.
- **Exponentiate**: the labeled ratio `exponentiate = TRUE` produces.
  The label follows the link: OR under logit, IRR for count log-links,
  RR for the binomial log link, MR (mean ratio) for Gamma log links, HR
  for proportional hazards and for the binomial cloglog link, TR (time
  ratio) for accelerated-failure-time models. Identity-link fits warn
  and stay untouched; links whose exponential is not a ratio (probit,
  cauchit, inverse) are refused. An exponentiated intercept is not a
  ratio either, and the note says what it estimates: the baseline odds,
  risk, rate or mean, the baseline cumulative hazard under a cloglog
  link, or a quantile of the survival time for an AFT model.
- **Blocks**: labeled subordinate row blocks rendered inside the same
  table, each explained by a footer line: random effects, thresholds,
  non-proportional and scale effects, zero-inflation and hurdle
  components, dispersion and precision submodels, smooth terms and error
  terms. A multinomial model renders its outcome categories as column
  groups.

## Cross-cutting arguments

The same arguments work across families, each through the family’s
field-standard backend. A class without one refuses with a clear
message.

**Robust and cluster-robust standard errors** (`vcov`, `cluster`). The
values of `vcov` each class accepts come from the same registry:

| Family | Class | vcov |
|:---|:---|:---|
| Linear | `lm` | classical, HC0-HC5, CR0-CR3, CR1S, bootstrap, jackknife |
|  | `lm_robust` | classical (the fit’s own) |
|  | `rlm` | classical |
|  | `lmrob` | classical |
|  | `ols` | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Generalized linear | `glm` | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
|  | `negbin` | classical, HC0-HC5, CR0-CR3, bootstrap, jackknife |
|  | `brglmFit` | classical |
|  | `logistf` | classical |
|  | `flic` | classical |
|  | `flac` | classical |
|  | `glmrob` | classical |
|  | `Glm` | classical, CR0 (classical only without x = TRUE, y = TRUE) |
|  | `lrm` | classical, CR0 (classical only without x = TRUE, y = TRUE) |
| Mixed effects | `lmerMod` | classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance) |
|  | `glmerMod` | classical |
|  | `glmmTMB` | classical, CR0, CR1 (classical only for REML or the ordinal family) |
|  | `lme` | classical, CR0-CR3 (classical only with contrasts other than the session’s) |
|  | `gls` | classical |
|  | `mmrm` | classical (the fit’s own) |
| Population-averaged (GEE) | `geeglm` | classical (the fit’s own) |
| Ordinal | `polr` | classical, HC0, CR0, CR1 |
|  | `clm` | classical, HC0, CR0, CR1 (classical only for the Aranda-Ordaz and log-gamma links) |
|  | `clmm` | classical |
| Multinomial | `multinom` | classical, HC0, CR0, CR1 |
|  | `mblogit` | classical, HC0, CR0, CR1 |
|  | `mlogit` | classical, CR0, CR1 |
| Counts, two-part | `zeroinfl` | classical, CR0, CR1 (classical only for a negative-binomial part) |
|  | `hurdle` | classical, CR0, CR1 (classical only for a negative-binomial part) |
| Survival | `coxph` | classical, CR0 |
|  | `survreg` | classical, CR0, CR1 |
|  | `cph` | classical, CR0 (classical only without x = TRUE, y = TRUE) |
|  | `flexsurvreg` | classical |
| Instrumental variables | `ivreg` | classical, HC0-HC5, CR0-CR3, CR1S (no HC2-HC5 for an AER::ivreg fit) |
|  | `rivreg` | classical |
|  | `iv_robust` | classical (the fit’s own) |
| Quantile | `rq` | classical (= nid), nid, iid, ker, rank, bootstrap |
| Panel, fixed effects | `fixest` | classical (the fit’s own) |
|  | `plm` | classical, CR0-CR3, CR1S (classical only for a between model or a model with random individual and time effects, no CR2 or CR3 for an IV fit, no CR0, CR1, CR2 or CR3 for a weighted within fit) |
| Tobit, selection | `tobit` | classical, CR0, CR1 |
|  | `selection` | classical |
| Additive | `gam` | classical, CR0, CR1 (classical only for an mgcv extended family other than nb) |
| Beta regression | `betareg` | classical, CR0, CR1 |
| Vector generalized linear | `vglm` | classical, HC0, CR0, CR1 |
|  | `pvgam` | classical |
| Nonlinear | `nls` | classical |
| Survey-weighted | `svyglm` | classical (design-based) |
|  | `svyolr` | classical (design-based) |
|  | `svycoxph` | classical (design-based) |
| Bayesian | `stanreg` | classical (the posterior) |
|  | `brmsfit` | classical (the posterior) |

A request the class cannot honor is refused with a classed error that
gives the reason and the estimators the class supports. The help page of
each family gives the backend of each estimator and the reason of each
refusal:
[linear](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md),
[generalized
linear](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md),
[mixed
effects](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md),
[GEE](https://amaltawfik.github.io/spicy/reference/table_regression_gee.md),
[ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md),
[multinomial](https://amaltawfik.github.io/spicy/reference/table_regression_multinomial.md),
[counts and
two-part](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md),
[survival](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md),
[instrumental
variables](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md),
[quantile](https://amaltawfik.github.io/spicy/reference/table_regression_quantile.md),
[panel and fixed
effects](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md),
[tobit and
selection](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md),
[additive](https://amaltawfik.github.io/spicy/reference/table_regression_gam.md),
[beta
regression](https://amaltawfik.github.io/spicy/reference/table_regression_betareg.md),
[vector generalized
linear](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md),
[nonlinear](https://amaltawfik.github.io/spicy/reference/table_regression_nls.md),
[survey
designs](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md)
and
[Bayesian](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md)
models.

Whatever the backend, the footer names the estimator actually applied,
and a robust vcov also flows into the AME uncertainty.

**Reference distribution of the tests** (`df`). `Inf` gives the normal
distribution, a number a t distribution on that many degrees of freedom,
`"residual"` the residual degrees of freedom, and `"clusters"` G - 1
under a cluster-robust `vcov`. The values each class takes are in the
`df` column of
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md),
and the note names the distribution used.

**Standardized coefficients** (`standardized`). Available for `lm`,
`glm` (including
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html) and `brglm2`
fits), the mixed engines (`lmer` / `glmer` / `glmmTMB` /
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html)), and fixed-effects
Bayesian fits (`stan_glm`-style models and standard-formula `brm()`
models), where `"posthoc"`, `"basic"` and `"smart"` are exact affine
rescales of the posterior draws. Other classes refuse: the Bayesian
refusals (multilevel fits, brms formulas with distributional or special
terms) hint to standardize predictors before fitting, and the
frequentist ones point to the AME columns instead.

**Confidence intervals** (`ci_method`).

- Wald everywhere by default;
- `"profile"` (profile likelihood) for `glm`, `polr` and `clm`;
- `"boot_percentile"` (with `vcov = "bootstrap"`) replaces the bounds
  with equal-tailed percentile intervals of the bootstrap replicates;
- `"hdi"` (highest-density interval) for Bayesian fits, which otherwise
  report equal-tailed credible intervals.

**Model comparison and multiplicity.** `nested = TRUE` compares nested
fits by the family’s change-test convention: Delta R-squared with the
partial F test for `lm`, an F test for a `glm` whose dispersion is
estimated (Gaussian, Gamma, inverse Gaussian, Tweedie, quasi), the
likelihood-ratio test for the other `glm` fits and for mixed, `multinom`
and Cox models, and `anova.rq`’s Wald-type F for quantile regressions
(all fits at one tau). Under a robust or cluster-robust `vcov`, each
added block is tested by a Wald test on that matrix instead: a Wald F
for `lm` and for a `glm` with an estimated dispersion, a Wald
chi-squared for the other `glm` fits and for `coxph`. `p_adjust` applies
a multiplicity correction across the coefficient p-values of each model,
the intercept excepted, rows hidden by `keep` or `drop` included. It is
refused for Bayesian tables, which carry no p-values at all.

## The families in brief

**Linear.** `lm`, the robust estimators
[`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html) and
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
(with its robust R² by default), which minimize a bounded loss and so
show no statistic of a likelihood,
[`rms::ols`](https://rdrr.io/pkg/rms/man/ols.html), and
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
whose variance is chosen at the fit and whose `"sigma"` token adds the
residual standard error. An
[`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
fit built with `fixed_effects =` renders its absorbed fixed effects as
the `Fixed effects:` block described under [*Panel, fixed
effects*](#panel-fixed-effects). Start with [*Publication-ready
regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression.md)
and [*Categorical
predictors*](https://amaltawfik.github.io/spicy/articles/categorical-predictors.md).

**Generalized linear.** `glm` (with profile CIs on request),
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html) (its `theta`
shown by default, `alpha` on request), the robust estimator
[`robustbase::glmrob`](https://rdrr.io/pkg/robustbase/man/glmrob.html),
which shows no statistic of a likelihood either, and two engines of
Firth’s penalized logistic regression:
[`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html)
with its `flic()` and `flac()` corrections, which keep the profile
penalized-likelihood tests of the fit, and the bias-reduced glm of
[`brglm2::brglmFit`](https://rdrr.io/pkg/brglm2/man/brglmFit.html),
titled by its `type`, without fit statistics of a likelihood it does not
maximize. The same two articles cover them.
[`rms::Glm`](https://rdrr.io/pkg/rms/man/Glm.html) and
[`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html) are here too. The rms
fits, `ols` included (`cph` is listed under Survival), come with their
restricted cubic splines, the variance of
[`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) and
[`bootcov()`](https://rdrr.io/pkg/rms/man/bootcov.html), and penalized
estimation. See [*Regression tables for rms
fits*](https://amaltawfik.github.io/spicy/articles/table-regression-rms.md).

**Mixed effects.** `lmer` (z for a
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) fit,
Satterthwaite t when the model is fitted by
[`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html),
Kenward-Roger standard errors and t under `vcov = "kenward-roger"`),
`glmer`, `glmmTMB` (with zero-inflation and dispersion blocks, and a
`Thresholds` block for the ordinal family),
[`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html),
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) and
[`nlme::gls`](https://rdrr.io/pkg/nlme/man/gls.html). Random effects
render as rows (SD, correlations, residual), deliberately without
per-row p-values. The footer carries the boundary-correct
chi-bar-squared test, and `re_test = "lrt"` / `"rlrt"` adds per-term
tests. Mixed models for repeated measures,
[`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html),
keep the degrees of freedom and the variance they were fitted with
(Satterthwaite or Kenward-Roger, asymptotic or empirical), and the
footer names the within-subject covariance structure and its number of
parameters. See [*Mixed-effects regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.md).

**Population-averaged (GEE).**
[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html):
marginal (population-averaged) coefficients with the fit’s own sandwich
SEs as the default inference, the working correlation structure
disclosed in the footer (with its estimated alpha), cluster-structure
fit statistics, and opt-in QIC / QICu. See [*GEE regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-gee.md)
for the full workflow; [*Mixed-effects regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.md)
contrasts GEE with subject-specific mixed models in a single table.

**Ordinal.** [`MASS::polr`](https://rdrr.io/pkg/MASS/man/polr.html) and
[`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html): proportional
odds ratios, a `Thresholds` block for the cut-points (log-odds scale,
never exponentiated), partial-proportional-odds terms as a
`Non-proportional effects` block, `scale =` terms as a `Scale effects`
block, and per-category AME. Cumulative-link mixed models,
[`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html) and
[`glmmTMB::glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) with
`family = glmmTMB::ordinal()`, add the `Random effects` block and keep
the `Thresholds` block; they are Wald only, without AME. See [*Ordinal
regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.md).

**Multinomial.**
[`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html) renders
outcome categories as columns with per-outcome AME, and so does
[`mclogit::mblogit`](https://melff.github.io/mclogit/reference/mblogit.html),
the same model, without random effects;
[`mlogit::mlogit`](https://rdrr.io/pkg/mlogit/man/mlogit.html) renders
per-alternative rows for discrete-choice designs, with one AME per
alternative. See [*Multinomial regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-multinomial.md).

**Counts and two-part.** Poisson and negative binomial through `glm` /
`glm.nb` / `glmmTMB`, plus
[`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
[`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) with their
zero components as labeled blocks and a combined-response AME. See
[*Count and two-part regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-counts.md).

**Survival.**
[`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html) and
[`rms::cph`](https://rdrr.io/pkg/rms/man/cph.html) (hazard ratios,
[`strata()`](https://rdrr.io/pkg/survival/man/strata.html) supported),
[`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html)
(time ratios) and
[`flexsurv::flexsurvreg`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html).
Absolute effects come as covariate-adjusted RMST and risk differences by
g-computation. The baseline hazard those estimands standardize for a Cox
fit follows its tie-handling convention, as
[`survfit()`](https://rdrr.io/pkg/survival/man/survfit.html) and
[`basehaz()`](https://rdrr.io/pkg/survival/man/basehaz.html) do. A
`ties = "breslow"` fit gives a Breslow baseline, the default Efron fit
an Efron one. The hazard-ratio column and the `rmst` column thus come
from the same likelihood. See [*Survival regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-survival.md).

**Instrumental variables.**
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
[`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html).
`"sigma"` adds the residual standard error. An
[`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
fit built with `fixed_effects =` renders them as the `Fixed effects:`
block described under [*Panel, fixed effects*](#panel-fixed-effects).
See [*Robust, IV, quantile and panel regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-robust.md).

**Quantile.**
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html), defaulting
to the heteroskedasticity-robust `nid` sandwich, quantreg’s own
large-sample default, with `iid`, `ker`, `rank` CIs and a native
clustered bootstrap as `vcov` options. See [*Robust, IV, quantile and
panel regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-robust.md).

**Panel, fixed effects.** The `fixest` estimators and
[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html). Absorbed fixed
effects (a `fixest` fit, a within `plm` fit, or an `estimatr` fit built
with `fixed_effects =`) render as a default-on `Fixed effects:` block,
one Yes / No row per factor, blank for models without the concept in a
mixed table. The opt-in `"n_groups"` token adds per-factor
`Groups (<factor>)` counts, and `"within_r2"` the within R-squared (a
`fixest` default). [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html)
fits the linear panel estimators (pooled, within, random effects, first
differences, between, with or without instruments): the table counts the
individuals and periods under `n`, reports the R-squared Stata prints
for each estimator, and clusters a cluster-robust variance on the
individuals by default. Pooled and within fits can be weighted, a within
fit when its weights do not vary within an individual (cluster-robust
variance: CR1S only for a weighted within fit). See [*Robust, IV,
quantile and panel regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-robust.md).

**Tobit, selection.**
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html), and
[`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
[`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html) and
[`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
(the outcome and selection equations as two column groups, `Outcome` and
`Selection`, and σ and ρ in an `Error terms` block, with the inverse
Mills ratio for a two-step
[`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
fit). See [*Robust, IV, quantile and panel regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-robust.md)
for the tobit and [*Additive, beta and selection regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-additive.md)
for the selection models.

**Additive.** [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) /
[`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html). A GAM shows the R²
rows of the [`glm()`](https://rdrr.io/r/stats/glm.html) of its family
and link, and its smooth terms as a block: the effective degrees of
freedom and the p-value of the approximate test of each term. See
[*Additive, beta and selection regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-additive.md).

**Beta regression.**
[`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html):
odds ratios on the logit mean link under `exponentiate`, a precision
submodel as a `Precision` block, a constant precision as the `phi` row,
shown by default. When some values are 0 or 1,
[`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) fits an
extended-support beta regression: its coefficients act on a latent
variable, and its exceedance is the `nu` row, shown by default too. See
[*Additive, beta and selection regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-additive.md).

**Vector generalized linear.**
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html), every family,
one group of rows per linear predictor. The ordinal, multinomial, count,
binomial and tobit families have the table of their model. The
coefficients keep the sign VGAM gives them, which for `cumulative()` is
by default the opposite of
[`polr()`](https://rdrr.io/pkg/MASS/man/polr.html); the note says which
categories a positive coefficient makes more likely. These families have
the AME columns, the others do not. `vcov` takes `"HC0"`, `"CR0"` and
`"CR1"`, computed from the scores and the observed information of the
family. Of [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html), the
fits with `sm.os()` or `sm.ps()` terms, under the classical variance
only.

**Nonlinear.** [`stats::nls`](https://rdrr.io/r/stats/nls.html),
nonlinear least squares. The rows are the parameters of the formula, and
the AME of its variables have rows of their own below them.

**Survey-weighted.**
[`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
[`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) and
[`svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html):
design-based inference, with the unweighted n and the sum of the design
weights (`Weighted n`) as default fit statistics. See [*Regression
tables for survey
designs*](https://amaltawfik.github.io/spicy/articles/table-regression-survey.md).

**Bayesian.** `rstanarm` and `brms` fits are summarized from their
posterior draws: posterior median, MAD SD, credible intervals,
draws-native exponentiation and AME, sampler diagnostics checked on
every fit (with opt-in `pd`, `rhat`, `ess_bulk` / `ess_tail` and `mcse`
columns). No p-values, by design. See [*Bayesian regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-bayesian.md).

## Imputed data

A model fitted on multiply imputed data sets gives one table of pooled
estimates. The object to pass is the one
[`with()`](https://rdrr.io/r/base/with.html) returns, from mice or
mitml:

``` r

imp <- mice::mice(mice::nhanes2, m = 5, seed = 1, print = FALSE)
fit_imp <- with(imp, lm(chl ~ age + bmi))
table_regression(fit_imp, show_columns = c("b", "se", "ci", "p", "fmi"))
#> Linear regression: chl
#> 
#>  Variable       │   B     SE         95% CI          p    FMI  
#> ────────────────┼──────────────────────────────────────────────
#>  (Intercept)    │ 20.53  59.78  [-116.92, 157.97]   .740  0.45 
#>  age:           │                                              
#>    20-39 (ref.) │   –      –            –           –      –   
#>    40-59        │ 44.62  21.37  [  -5.77,  95.01]   .075  0.51 
#>    60-99        │ 67.71  20.22  [  23.37, 112.05]   .006  0.31 
#>  bmi            │  5.49   2.01  [   0.97,  10.01]   .022  0.39 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n              │ 25                                           
#>  R²             │  0.48                                        
#>  Adj. R²        │  0.41                                        
#> 
#> Note. Linear regression. Estimates pooled over 5 imputed data sets (Rubin's rules). R²: standardization before pooling (van Ginkel 2020). Std. errors: classical (OLS). P-values and CIs: t distribution with Barnard-Rubin df. CI = confidence interval; FMI = fraction of missing information.
```

The classes pooled are those of
[`lm()`](https://rdrr.io/r/stats/lm.html),
[`glm()`](https://rdrr.io/r/stats/glm.html),
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html),
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
[`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html),
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html) and
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html). *Models
fitted on imputed data* in
[`?table_regression`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
gives the rules: the degrees of freedom, the test of a term, the R², and
what is refused.

## When a class is not supported

An unsupported class fails fast with a classed error
(`spicy_unsupported`):

``` r

fit <- loess(dist ~ speed, data = cars)
table_regression(fit)
#> Error in `table_regression()`:
#> ! Some `models` are not supported by `table_regression()`.
#> Position 1: `loess` – not a supported model class. If support would be useful, please open an issue: https://github.com/amaltawfik/spicy/issues
#> ℹ Supported model classes: lm, lm_robust, rlm, lmrob, ols, glm, negbin, brglmFit, logistf, flic, flac, glmrob, Glm, lrm, lmerMod, glmerMod, glmmTMB, lme, gls, mmrm, geeglm, polr, clm, clmm, multinom, mblogit, mlogit, zeroinfl, hurdle, coxph, survreg, cph, flexsurvreg, ivreg, rivreg, iv_robust, rq, fixest, plm, tobit, selection, gam, betareg, vglm, pvgam, nls, svyglm, svyolr, svycoxph, stanreg, brmsfit. `table_regression_models()` lists them with their engines.
#> ℹ `fallback = "broom"` or `fallback = "parameters"` builds the rows from what `broom::tidy()` or `parameters::model_parameters()` returns.
```

The last line of the error gives the way out. `fallback = "broom"` or
`fallback = "parameters"` builds the rows from what
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) or
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
returns for the fit, when one of them reads its class. When a single
tidier gives the numbers of the model’s
[`summary()`](https://rdrr.io/r/base/summary.html), the error names that
one:

``` r

fit_ar <- arima(lh, order = c(1, 0, 0))
table_regression(fit_ar, fallback = "parameters")
#> Regression
#> 
#>  Variable  │   B     SE      95% CI       p   
#> ───────────┼──────────────────────────────────
#>  ar1       │  0.57  0.12  [0.35, 0.80]  <.001 
#>  intercept │  2.41  0.15  [2.13, 2.70]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n         │ 48                               
#>  AIC       │ 64.8                             
#> 
#> Note. Regression. Estimates, standard errors, tests and intervals as returned by parameters::model_parameters(). CI = confidence interval; AIC = Akaike information criterion.
```

The table holds one coefficient per row, n and the AIC, and its note
names the function the numbers come from. spicy does not know how such a
model was fitted, so it refuses for it what needs that knowledge: a
robust variance, the AME, `standardized`, `nested = TRUE` and
`exponentiate`.

The same contract applies inside a family. A request a class cannot
honor, such as `HC3` for `multinom`, AME for `clmm`, `exponentiate` on a
probit link or `p_adjust` on a Bayesian table, is refused with the
reason and the supported alternative.

## Programmatic access

[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
returns the registry as a plain data frame, to filter, join or cite:

``` r

subset(table_regression_models(), family == "Survival")
#>      family       class                  engine                                           ame
#> 30 Survival       coxph       survival::coxph()                              RMST / risk diff
#> 31 Survival     survreg     survival::survreg() yes (median survival time) + RMST / risk diff
#> 32 Survival         cph              rms::cph()                              RMST / risk diff
#> 33 Survival flexsurvreg flexsurv::flexsurvreg()                              RMST / risk diff
#>                      exponentiate blocks                                                       vcov
#> 30                             HR      -                                             classical, CR0
#> 31   TR (log-scale distributions)      -                                        classical, CR0, CR1
#> 32                             HR      - classical, CR0 (classical only without x = TRUE, y = TRUE)
#> 33 TR / HR / OR (by distribution)      -                                                  classical
#>                                          df ame_re  vif ci_method standardized nested
#> 30 Inf, number, clusters (vcov by clusters)      - TRUE      wald            -    yes
#> 31 Inf, number, clusters (vcov by clusters)      - TRUE      wald            -    yes
#> 32 Inf, number, clusters (vcov by clusters)      - TRUE      wald            -    yes
#> 33                              Inf, number      - TRUE      wald            -    yes
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                        columns
#> 30 t, p, p_adj, partial_chi2, partial_p, vif, n_events (right-censored without entry time), rmst (right-censored without entry time), rmst_se (right-censored without entry time), rmst_ci (right-censored without entry time), rmst_p (right-censored without entry time), risk_diff (right-censored without entry time), risk_diff_se (right-censored without entry time), risk_diff_ci (right-censored without entry time), risk_diff_p (right-censored without entry time)
#> 31                                                                                                                                                                                                                   t, p, p_adj, ame, ame_se, ame_ci, ame_p, partial_chi2, partial_p, vif, rmst (no strata), rmst_se (no strata), rmst_ci (no strata), rmst_p (no strata), risk_diff (no strata), risk_diff_se (no strata), risk_diff_ci (no strata), risk_diff_p (no strata)
#> 32                                                                        t, p, p_adj, vif, rmst (right-censored without entry time), rmst_se (right-censored without entry time), rmst_ci (right-censored without entry time), rmst_p (right-censored without entry time), risk_diff (right-censored without entry time), risk_diff_se (right-censored without entry time), risk_diff_ci (right-censored without entry time), risk_diff_p (right-censored without entry time)
#> 33                                                                        t, p, p_adj, vif, rmst (right-censored without entry time), rmst_se (right-censored without entry time), rmst_ci (right-censored without entry time), rmst_p (right-censored without entry time), risk_diff (right-censored without entry time), risk_diff_se (right-censored without entry time), risk_diff_ci (right-censored without entry time), risk_diff_p (right-censored without entry time)
#>      fit_stats_default                                            fit_stats
#> 30 nobs, n_events, aic nobs, n_events, aic, aicc, bic, log_lik, concordance
#> 31           nobs, aic     nobs, sigma (no strata), aic, aicc, bic, log_lik
#> 32 nobs, n_events, aic              nobs, n_events, aic, aicc, bic, log_lik
#> 33           nobs, aic                        nobs, aic, aicc, bic, log_lik
```

Each family has its help page, listed on
[`?table_regression_models`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md):
[`?table_regression_lm`](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md),
[`?table_regression_glm`](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md),
[`?table_regression_mixed`](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md),
[`?table_regression_gee`](https://amaltawfik.github.io/spicy/reference/table_regression_gee.md),
[`?table_regression_ordinal`](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md),
[`?table_regression_multinomial`](https://amaltawfik.github.io/spicy/reference/table_regression_multinomial.md),
[`?table_regression_counts`](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md),
[`?table_regression_survival`](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md),
[`?table_regression_iv`](https://amaltawfik.github.io/spicy/reference/table_regression_iv.md),
[`?table_regression_quantile`](https://amaltawfik.github.io/spicy/reference/table_regression_quantile.md),
[`?table_regression_panel`](https://amaltawfik.github.io/spicy/reference/table_regression_panel.md),
[`?table_regression_tobit`](https://amaltawfik.github.io/spicy/reference/table_regression_tobit.md),
[`?table_regression_gam`](https://amaltawfik.github.io/spicy/reference/table_regression_gam.md),
[`?table_regression_betareg`](https://amaltawfik.github.io/spicy/reference/table_regression_betareg.md),
[`?table_regression_vglm`](https://amaltawfik.github.io/spicy/reference/table_regression_vglm.md),
[`?table_regression_nls`](https://amaltawfik.github.io/spicy/reference/table_regression_nls.md),
[`?table_regression_survey`](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md)
and
[`?table_regression_bayesian`](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md).
