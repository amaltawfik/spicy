# Changelog

## spicy (development version)

### Breaking changes

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses, with an error that names the class, the objects that inherit
  from a supported class without being that model:
  [`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html)
  fits, which were tabulated as a Cox model, multi-state `coxph` fits,
  `coxph` fits with a
  [`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html) or a
  non-sparse
  [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) term,
  which showed one row per spline basis or per cluster,
  [`survey::svysurvreg()`](https://rdrr.io/pkg/survey/man/svysurvreg.html)
  fits, whose design went unmentioned,
  [`nlme::nlme()`](https://rdrr.io/pkg/nlme/man/nlme.html) and
  [`nlme::gnls()`](https://rdrr.io/pkg/nlme/man/gnls.html) fits,
  tabulated as linear models, the `lme` part of an
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) fit, whose
  random-effect rows were the smooth terms of the GAM, and a tobit-5
  [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  fit, whose second outcome equation was left out. A `coxph` fit with a
  sparse [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html)
  term keeps its table but refuses the RMST and risk-difference columns,
  which would ignore the random effect.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses the AME columns in two cases where their value was wrong: a
  `glmmTMB()` model estimated by REML, whose AME standard error came out
  near zero, and an instrumental-variables
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model without an exogenous regressor (`y ~ 1 | x ~ z`), whose AME came
  out as 0. The error says what to do.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  no longer computes an AME on data that changed after the model was
  fitted (rows dropped, values recoded, data frame removed). The AME
  cells stay empty, with a warning that says why. The AME was averaged
  over the new data, without a word.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  computes the standard errors of the random-effect rows of
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models from the
  Hessian of the deviance, and no longer through merDeriv. Those of a
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model were wrong
  and are corrected: for the `cbpp` example of lme4, the standard
  deviation of the herd intercept has a standard error of 0.18, where
  the table gave 0.22. Those of an
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model move by less
  than 0.01% on the usual models, and by up to 2.4% in a model with
  several correlated random terms fitted by ML. The interval of a
  correlation is computed on the atanh scale and stays within -1 and 1.
  The option `spicy.re_se_max_n` is removed: the computation no longer
  needs a cap.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  tests an average marginal effect on the reference distribution of the
  coefficients it depends on. Where the coefficients share their degrees
  of freedom, the AME is tested on a t with them:
  [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html),
  [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), `estimatr`
  models, [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html)
  and a Gaussian [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html)
  tested it on z, so that an
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) model gave an AME
  p-value other than the one of the same
  [`lm()`](https://rdrr.io/r/stats/lm.html). Where the degrees of
  freedom go by coefficient
  ([`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), lmerTest, a
  clustered
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  under CR2), each AME takes the smallest among the coefficients of the
  terms that hold its variable, and the note says so. The p-values and
  intervals of these AME widen in small samples: on 24 observations, an
  interval went from \[-0.017, 0.611\] to \[-0.036, 0.630\]. Models
  tested on z do not change.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  tests the AME of a [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) model
  under a cluster-robust variance (`"CR0"` to `"CR3"`) on the
  Satterthwaite degrees of freedom of the effect itself, computed from
  its delta-method contrast, as it does for an
  [`lm()`](https://rdrr.io/r/stats/lm.html). It took the degrees of
  freedom of the coefficient of the same name, and tested on z the
  effects that have none: a predictor entered as `poly(x, 2)` or
  `ns(x, 3)`, the levels of an ordered factor. Estimates and standard
  errors do not change. On a logit with 40 clusters under `"CR2"`, an
  AME went from 7.6 to 6.8 degrees of freedom and its p-value from .173
  to .178. The note reads “AME inference: t distribution with
  Satterthwaite df (delta-method contrast).” Where the degrees of
  freedom cannot be computed, the effect is tested on z and a warning
  says so.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  tests the AME of an [`lm()`](https://rdrr.io/r/stats/lm.html) under
  `"CR1S"` on a t with G - 1 degrees of freedom, as its coefficients. It
  took the Satterthwaite degrees of freedom, so that a predictor had two
  p-values for one number: with 30 clusters, 23.1 degrees of freedom for
  the AME and 29 for the coefficient.

- The note of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names a standard-error estimator the same way for every class.
  “classical (Fisher information)” replaces “Wald asymptotic (z)” for
  the models fitted by likelihood, and “classical (model-based)”
  replaces “Wald (model-based)” for
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) and
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html).
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html),
  [`nls()`](https://rdrr.io/r/stats/nls.html), estimatr and fixest
  models say “classical (OLS)”, “classical (2SLS)”, “classical
  (nonlinear least squares)”, “heteroskedasticity-robust” and
  “cluster-robust”, as [`lm()`](https://rdrr.io/r/stats/lm.html) does. A
  label keeps the same lower-case form alone and after the name of a
  model, and the French note says what the English one says.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the sentence of the note that gives the reference distribution opens
  on what the table shows and names the distribution where it named the
  test: “P-values and CIs: t distribution with Satterthwaite df.” under
  a p column and an interval, “P-values: …” or “CIs: …” under one of the
  two, “Tests: …” under a t or df column alone. A table that shows none
  of them has no such sentence. It read “P-values: Satterthwaite t-test
  (lmerTest).” whatever the columns. The AME sentence reads “AME
  inference: t distribution with Satterthwaite df.” and is printed only
  when the table shows a p-value, an interval or the df of an AME. The
  `note_pvalues_*` keys of `spicy.labels` are gone: the
  `note_inference_*` keys hold the sentence and the `note_dist_*` keys
  the distribution.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names a transformed outcome as the formula writes it, for every model
  class and no longer for [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) only: the title, the
  Outcome row and the `outcome` column of
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) read
  `log(wage)`, `I(parttime == "yes")` or `cbind(succ, fail)` where they
  read `wage`, `parttime` or `succ`. A
  [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model is titled by its outcome variable instead of “outcome”. A
  namespace prefix is dropped: `survival::Surv(time, status)` reads
  `Surv(time, status)`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a sample-selection model alone
  ([`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html))
  shows its two equations as column groups, “Outcome” then “Selection”,
  with its error terms, n and AIC under the first, as a multinomial
  model alone shows its categories. Its default columns are B, SE and p:
  ask for the interval with `show_columns`. A factor or a logical
  predictor has a header, its levels and a reference row, where the
  table read `kidsTRUE`. `outcome_labels` renames the two groups. Beside
  a model of another class, a selection model shows the same two groups,
  “Heckman: Outcome” and “Heckman: Selection”, and its rows align with
  those of the other model, as in a table of least squares next to the
  corrected estimates. Two selection models side by side, and
  `nested = TRUE`, keep the equations in rows. In the tables with
  groups, `keep` and `drop` match the terms without their prefix
  (`"educ"`), and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  selects the equation with `model`, under its name in any language
  (`model = "outcome"`, `model = "Heckman: outcome"`), no longer with
  `level`. [`tidy()`](https://generics.r-lib.org/reference/tidy.html)
  and `output = "long"` keep the prefixed terms and fill `factor_term`
  and `factor_level`; the long output gains the reference rows.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names the rows of a fixest model as
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) name them:
  `education` for the endogenous regressor of an IV
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model, not fixest’s `fit_education`, and `I(x^2)` where fixest writes
  `I(I(x^2))`. The rows align with those of
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html),
  and `keep`, `drop` and `labels` take these names.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the block of the `dispformula` of a `glmmTMB` `beta_family()` model is
  labeled “Precision” instead of “Dispersion”, since that parameter is
  the precision, and its terms are keyed `"Precision::"` in
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"`. A
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) and a
  `glmmTMB()` fit of the same model share its rows.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a transformed term of an rms model reads as in the formula,
  `log(bili)` and not rms’s `bili`, like the same term of a
  [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model. This
  is the name of the row and the name `keep`, `drop` and `labels` take.
  The terms of [`rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html),
  [`pol()`](https://rdrr.io/pkg/rms/man/rms.trans.html) and
  [`lsp()`](https://rdrr.io/pkg/rms/man/rms.trans.html) keep rms’s names
  (`age`, `age'`).

- `table_regression(nested = TRUE)` compares two
  [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) models as their
  [`lm()`](https://rdrr.io/r/stats/lm.html) twins: the change in
  R-squared and the F test of the change, the F that
  [`anova()`](https://rdrr.io/r/stats/anova.html) reports, instead of a
  likelihood-ratio chi-square. `f_change` and `r2_change` are accepted
  for them. A hierarchy that holds an
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) or
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model fitted with
  `penalty =` is rendered without change statistics, with a warning:
  neither test is valid for penalized estimates.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  computes the fit statistics of a penalized
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model on the
  log-likelihood without the penalty term, with the effective degrees of
  freedom: the log-likelihood, deviance, AIC, AICc, BIC and McFadden’s
  R². The AIC then ranks a penalized and an unpenalized model as
  [`rms::pentrace()`](https://rdrr.io/pkg/rms/man/pentrace.html) does,
  where the table ranked them the other way. A note says which
  likelihood the rows use.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the random-effects rows follow one convention whatever the engine, so
  the same model fitted with
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) or `glmmTMB()` shows
  the same standard error and interval. The standard error of an `lme`,
  `glmmTMB` or `clmm` row is the delta-method one on the scale the
  engine estimates on, as for `lmer`: it was the half-width of the
  interval divided by z, about 2% larger on a well-estimated variance
  and more on a poorly estimated one. The Wald interval of an `lmer` or
  `glmer` standard deviation is symmetric on the log scale, as `lme` and
  `glmmTMB` build theirs, and is no longer clamped at 0. The residual
  row of a gaussian `glmmTMB` model gains its standard error and
  interval.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  test the terms of a [`glm()`](https://rdrr.io/r/stats/glm.html) whose
  dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie,
  `negative.binomial(theta)`, the quasi families) with the partial F
  test, in the new column `partial_f`: the deviance change over its
  degrees of freedom and over the dispersion
  [`summary()`](https://rdrr.io/r/base/summary.html) estimates, on the
  residual degrees of freedom, the F that
  `anova(reduced, full, test = "F")` and
  `car::Anova(type = 2, test.statistic = "F", error.estimate = "dispersion")`
  report. `partial_chi2` is refused for these models. It gave a
  likelihood-ratio chi-square scaled by the dispersion, and nothing for
  the quasi families, which are now tested. Binomial, Poisson and
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fits keep
  `partial_chi2`, unchanged. A table that mixes both kinds of model asks
  for both columns: asking for one alone is refused rather than leaving
  a model without its test.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  and
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
  test a [`glm()`](https://rdrr.io/r/stats/glm.html) whose dispersion is
  estimated (gaussian, Gamma, inverse Gaussian, Tweedie and the quasi
  families) as [`summary()`](https://rdrr.io/r/base/summary.html) tests
  it: a t statistic on the residual degrees of freedom instead of a z
  statistic. The p-values, the Wald confidence intervals, the statistic
  header, the standardized coefficients and the average marginal effects
  follow. With `nested = TRUE`, the change test of such a pair is the F
  test [`anova()`](https://rdrr.io/r/stats/anova.html) reports
  (`f_change`; `lrt_change` is refused), and under an `HC*` vcov a Wald
  F-change.
  [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
  fits of these families follow their
  [`glm()`](https://rdrr.io/r/stats/glm.html) twins. A hierarchy of
  Gaussian [`glm()`](https://rdrr.io/r/stats/glm.html) fits keeps
  `lrt_change`, the chi-square of the normal likelihood, as its
  [`lm()`](https://rdrr.io/r/stats/lm.html) twin does. Binomial, Poisson
  and [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fits
  keep their z test and likelihood-ratio test.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the dispersion or precision parameter a model estimates among
  its default fit statistics, after the counts: `theta` for a
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fit,
  `phi` for a
  [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html)
  fit with a constant precision and `sigma` for a Gaussian
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html). These rows
  were shown on request only. `alpha` stays on request, and a parameter
  fixed in the call has no row. To drop the row, give `show_fit_stats`
  without its token.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  in [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"`, the terms of the zero-inflation, zero-hurdle and
  dispersion rows are keyed by their block, so that the zero parts of a
  `pscl` and a `glmmTMB` fit of the same model share their rows:
  `"Zero-inflation::(Intercept)"` and `"Zero hurdle::ment"` instead of
  `"zero_(Intercept)"` and `"zero_ment"` (`pscl`),
  `"Zero-inflation::(Intercept)"` and `"Dispersion::(Intercept)"`
  instead of `"zi.(Intercept)"` and `"disp.(Intercept)"` (zero-inflated
  `glmmTMB` models). The zero part of a glmmTMB hurdle model (a
  zero-truncated family, `ziGamma()`, `lognormal()` or `beta_family()`
  with `ziformula`) is the block `"Zero hurdle, Pr(y = 0)"` in
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html); it was
  `"Zero-inflation"`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the terms of an rms model
  ([`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html),
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html)) are spelled as in
  [`lm()`](https://rdrr.io/r/stats/lm.html): `"cyl6"`, not rms’s
  `"cyl=6"`, `"age:sexmale"`, not `"age * sex=male"`, and a logical
  predictor is `"youngTRUE"` under a `FALSE (ref.)` row. This is the
  name of the row in
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  `output = "long"` and `factor_layout = "flat"`, and the name `keep`,
  `drop` and `labels` take. An rms term now shares its row with its AME
  and with the same term of an
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model in the
  table, and an interaction is a row of its own, no longer a level under
  its first factor.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the cut-points of an ordinal
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model are named
  and signed as those of
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) in
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"`: rms’s `"y>=4"` becomes `"3|4"`, with the sign
  reversed.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows a logical predictor of a fixest model as
  [`lm()`](https://rdrr.io/r/stats/lm.html) does (“FALSE (ref.)”, then
  “TRUE”) instead of one “xTRUE” row, and likewise a
  [`factor()`](https://rdrr.io/r/base/factor.html) term or a factor or
  character predictor beside a transformed term or
  [`i()`](https://lrberge.github.io/fixest/reference/i.html): a parent
  row, then one row per level, the reference first.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  no longer turns on the R-squared, within R-squared and AIC rows for an
  IV [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model, as for [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html):
  the 2SLS R-squared is not the classical one and 2SLS is not a
  likelihood fit. Asked for, or turned on by another model of the table,
  the R-squared is the one
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  report, computed on the structural residuals, and the within R-squared
  is blank. The first stage keeps its R-squared.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  adds “fixed effects” to the title of an
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  or
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  model with `fixed_effects`, as for fixest (“Linear regression (robust
  SE, fixed effects)”). Beside a fixest model with fixed effects, the
  table takes their common title (“Linear regression (fixed effects)
  comparison: y”).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses `vcov = "CR1"` for negative-binomial
  [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
  [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) models
  (`dist = "negbin"` or `zero.dist = "negbin"`), whose sandwich leaves
  out the score of theta and is not the full sandwich of the fit. When
  the count part is negative binomial, the error points to glmmTMB,
  whose sandwich includes theta and whose zero hurdle is binomial. When
  only the zero hurdle is negative binomial, it points to the default
  binomial zero hurdle. Poisson and geometric models keep `"CR1"`.

- `table_regression(nested = TRUE)` signs the same change rows in every
  output: differences between the current and the previous model (ΔR²,
  ΔAIC, ΔBIC, …) carry a `+` or `-` in gt, tinytable, flextable, Word,
  Excel, the clipboard and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  as in the console, and test statistics (F-change, χ², Wald) and the
  deviance drop are no longer signed in the console. Those outputs also
  print the F-change with `digits` and the Deviance row and its change
  with `ic_digits`, as the console does. The cell of a test carries its
  degrees of freedom: a χ² change printed `+204.01` reads `204.01 (4)`,
  an F-change `12.38 (1, 29)`. `output = "data.frame"` keeps the
  statistic alone.

- `table_regression(nested = TRUE)` refuses a model that has no more
  parameters than the one before it. Two models that were not nested
  (`y ~ x`, then `y ~ z`) showed a negative ΔR² and no test, and a
  hierarchy listed from the largest model to the smallest came out
  without change rows. A model that adds parameters but leaves out a
  term of the previous one is compared, with a warning: it may hold the
  term under another writing, `poly(x, 2)` after `x`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the term-level statistics of a factor once, on the header row of
  the factor. The test of the term (`"partial_chi2"`, `"partial_f"`) and
  its partial effect sizes were repeated on each level row, where they
  read as tests of the levels.
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  shows the N and the R² of a factor on its header row too, where they
  sat on the first level after the reference. The flat layout
  (`factor_layout = "flat"`),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` do not change, and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites these values by the variable alone as well as by the variable
  and a level.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gains `percent_base` and, like
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  estimates its percentages on the observed values by default: the
  `(Missing)` row shows its count and no percentage, interval or design
  effect. `percent_base = "total"` gives back the previous percentages.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  show a `show_columns` vector in the order it is written:
  `c("med", "q1", "q3", "m", "sd", "n")` puts the median first. A token
  written twice counts once instead of being an error. An interval
  written before its statistic (`"ci"` before `"m"`, `"med_ci"` before
  `"med"` or `"med_iqr"`) is an error. The per-variable list form keeps
  the canonical order.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  leave the rows of zero weight out of the sample size of the note, as
  [`nobs()`](https://rdrr.io/r/stats/nobs.html) does. So do the `n`
  column of
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and the `nobs` of its
  [`glance()`](https://generics.r-lib.org/reference/glance.html).
  Weighted statistics do not change.

- Every table with `by` refuses a level of `by` that is the empty
  string.
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  showed 0 for that group, and the survey tables failed.

- The `jama` and `lancet` themes put the size of each group in its
  column header, “Female (n = 620)”, as the journals’ model tables do,
  in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  under `by`. The note keeps the overall N.
  `spicy_style("jama", sample_size = "note")` gives back the previous
  table.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a `glmmTMB` beta, ordered beta or beta-binomial mixed model no longer
  reports the Nakagawa R2. The residual variance it relied on for these
  families is that of a log link, not of their logit link. The R2 of a
  beta model changed when the outcome was recoded 1 - y, and that of a
  beta-binomial model went to 1 as the overdispersion vanished instead
  of joining that of the binomial model.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  counts rows in `nobs` under `weights`, a row of zero weight left out;
  it gave the rounded sum of the weights. That weighted count is the new
  column `weighted_nobs`, which the
  [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  gains too. In
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  `weighted_nobs` sums the weights of each variable’s own rows, no
  longer those of the design. Both tables gain `nobs_valid` and
  `weighted_nobs_valid`, the rows with an observed value and their
  weights: the `(Missing)` row that `nobs` and `weighted_nobs` count is
  left out. `levels_keep` no longer changes these counts: they are the
  bases of the percentages, where `nobs` counted only the levels shown.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md):
  the sample size of the note leaves out the rows of zero weight, among
  them the rows [`subset()`](https://rdrr.io/r/base/subset.html) keeps
  on a calibrated or post-stratified design, as the `n` columns and
  [`survey::unwtd.count()`](https://rdrr.io/pkg/survey/man/svyby.html)
  do. Estimates do not change.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  refuses a level of `y` or of `by` that is the empty string. The column
  was headed `V1`, and the rows of such a `by` group were dropped
  without a word.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  on a survey fit count in the design line of the note only the primary
  sampling units that hold a row of non-zero weight, as
  [`survey::degf()`](https://rdrr.io/pkg/survey/man/svychisq.html) does.
  After [`subset()`](https://rdrr.io/r/base/subset.html) on a
  post-stratified design, the note said “15 PSU” for the 8 units left
  and 7 degrees of freedom.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the default R-squared rows follow the family of the model. A logit on
  a binary outcome, [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), shows Tjur’s
  R-squared, then McFadden’s. Probit and cloglog models, grouped
  binomial responses, Poisson, negative binomial,
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) and ordinal
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) models show
  McFadden’s alone. Nagelkerke’s R-squared leaves the defaults;
  `show_fit_stats = "pseudo_r2_nagelkerke"` still shows it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  computes the pseudo-R-squared of a binomial model on its trials, so
  the same data give the same values whatever their layout: a
  `cbind(successes, failures)` response, a proportion with the trials as
  `weights` and 0/1 rows weighted by counts now give the values of the
  expanded 0/1 rows. McFadden’s and Nagelkerke’s R-squared of such
  models change, Tjur’s is computed for them, and Tjur’s of a weighted
  model weights its means. The n of Nagelkerke’s R-squared is the sum of
  the weights, which also changes it for weighted Poisson, negative
  binomial, [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)
  and binary [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html)
  models.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  McFadden’s and Nagelkerke’s R-squared of a
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fit
  compare it with an intercept-only model that estimates its own theta,
  the null model of the likelihood-ratio test. They used the theta of
  the fitted model, which gave higher values. The deviance R-squared
  keeps that theta.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the gaussian, Gamma, inverse Gaussian and Tweedie families of
  [`glm()`](https://rdrr.io/r/stats/glm.html) show the deviance
  R-squared by default and refuse `pseudo_r2_mcfadden` and
  `pseudo_r2_nagelkerke`, whose values change with the unit of the
  outcome. A gaussian [`glm()`](https://rdrr.io/r/stats/glm.html) showed
  McFadden’s and Nagelkerke’s R-squared, not the R-squared of
  [`lm()`](https://rdrr.io/r/stats/lm.html).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model shows the
  R-squared rows of the [`glm()`](https://rdrr.io/r/stats/glm.html) of
  its family and link, computed the same way and with the same defaults:
  Tjur’s then McFadden’s for a logit on a binary outcome, McFadden’s for
  the other binomial, Poisson and
  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html) models, the
  deviance R-squared for the gaussian, Gamma, inverse Gaussian and
  Tweedie families. The default table of a GAM showed no R-squared, and
  `pseudo_r2_mcfadden`, `pseudo_r2_nagelkerke` and `pseudo_r2_tjur` gave
  no row.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the partial chi-square (`partial_chi2`) takes its decimals from
  `digits`, as the other test statistics of the table do, and no longer
  from `effect_size_digits`, which now sets the effect sizes alone.
  Nothing changes under the default digits. A table that sets
  `digits = 0` printed a model-change test as “9 (1)” and the partial
  test of the same model as “24.05 (1)”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses a cluster-robust variance (`vcov = "CR0"` to `"CR3"`) for an
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted
  with contrasts of its own: the `contrasts` argument, contrasts set on
  the data, or `options(contrasts = )` changed since the fit.
  clubSandwich, which computes the variance, rebuilds the design of such
  a model under the contrasts in force, and the table showed standard
  errors that belong to no coding of the model. Refit with the default
  contrasts, or set the same `options(contrasts = )` again.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  refuse a `show_fit_stats` token named in the call that no model of the
  table has a value for (`"icc"` without a mixed model, `"n_events"`
  without a Cox model, a change token such as `"r2_change"` without
  `nested = TRUE`), where the row used to be left out without a word.
  The error names the token. Beside a model that has the value, the cell
  of the others shows a dash, and a token of the default without a value
  is still left out.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"`,
  `"pseudo_r2_tjur"` and `"r2_deviance"` for a table of survey-design
  models, as it refuses `"deviance"`, `"bic"` and `"aicc"`: a
  design-based fit has no likelihood. The row was left out. Beside
  another model, the cell of the design model is a dash.

- No cell shows a signed zero: an estimate of -0.002 at two decimals
  prints `0.00`, where it printed `-0.00`, and a difference that rounds
  to zero prints `0.00` rather than `+0.00`. The bound of an interval
  keeps its sign, which tells on which side of zero the interval ends.

- `note_add` puts its sentences before the definitions of the
  abbreviations, where it put them after. Under a style that sets the
  abbreviations on a line of their own (`"jama"`), nothing changes. The
  source of the data goes in the new `note_source`.

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  heads the sample size of each model `n`, where it wrote `N`, and its
  note says “n varies by predictor”. The column of the data frame is
  named `"Univariable: n"`. `N` stays the size of the whole sample, in
  the note.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  heads the column of events over their total “Events/total”, where it
  read “Events/N”. The fit-statistic row of the events reads “Events”
  (“N events”) and that of the groups of a mixed model “Groups (site)”
  (“N (site)”). The columns of the data frame are named `"Events/total"`
  and `"Events/total: total"`. `N` and `n` now count cases only: `N` the
  whole sample, `n` a part of it.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  names its row or column of counts `n`, where it wrote `N`, and a table
  of counts is titled “(n)”. The data frame follows.

- The sentence “Missing values removed” of a note gives each count
  before its label, “Missing values removed: 22 for Height (cm), 3 for
  Sex.”, where it read “Height (cm) (22), Sex (3)”.

- Notes, titles and headers set a no-break space on each side of “=”,
  “\<” and “\>” between a symbol and its value (“N = 159”, “p \< .05”,
  “CI = confidence interval”), so that a line never breaks there. Code
  that searches a note for `"N = "` with plain spaces no longer finds
  it. LaTeX output writes the space as `~`.

### New features

- New
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md),
  experimental: one exposure across several outcomes. It fits one model
  per outcome, each with the same exposure and the same covariates, and
  shows the coefficients of the exposure in one table: one row per
  outcome for a numeric exposure, one block of levels per outcome for a
  factor. An outcome is fitted by
  [`lm()`](https://rdrr.io/r/stats/lm.html), or by
  [`glm()`](https://rdrr.io/r/stats/glm.html) with the family `family`
  gives it, so linear and logistic models can share a table. Under
  `exponentiate = TRUE` the column is then headed “Estimate” and each
  outcome names its measure (“smoking (OR)”, “bmi (B)”). The p-values
  are adjusted across the outcomes by default (`p_adjust = "holm"`). The
  note says that the models are fitted separately, names the covariates
  and gives the range of the sample sizes.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) give
  one row per outcome.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` of a regression table gain an `exponentiated`
  column, `TRUE` on the rows whose estimate is shown exponentiated.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `fallback`, for a model class that has no table of its own. Such
  a class is still refused by default, and the error now says how to
  proceed: `fallback = "broom"` or `fallback = "parameters"` builds the
  rows from what
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) or
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  returns, one coefficient per row, with n and the AIC when they can be
  read. The note names the function the numbers come from. A robust
  variance, `cluster`, the AME, `standardized`, `nested = TRUE` and
  `exponentiate` are refused for such a model, since the table does not
  know how it was fitted.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the smooth terms of an
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model in a “Smooth
  terms (edf)” block: one row per term, with its effective degrees of
  freedom in the B column and the p-value of its approximate test. A
  model made of smooth terms only showed its intercept alone. The rows
  follow `keep` and `drop`, and their tests count in `p_adjust`. In
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` they have `estimate_type = "edf"`, with the
  reference degrees of freedom in `df` and the test in `statistic` and
  `p.value`. Under a robust variance the test of the smooth terms is not
  computed, and the note says so. A nested comparison that includes a
  GAM says that its change test is approximate.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the precision submodel of a
  [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html)
  model (`y ~ x | z`) in a “Precision” block, on the scale of its link,
  which `show_components = FALSE` omits. The title names a mean link
  other than the logit (“Probit beta regression”), and a weighted model
  reports its weighted count (`"weighted_nobs"`,
  [`glance()`](https://generics.r-lib.org/reference/glance.html)).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the error terms of a sample-selection model
  ([`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html))
  in an “Error terms” block: σ and ρ with their standard error and
  interval, and the inverse Mills ratio of a two-step fit. `keep` and
  `drop` select these rows by coefficient name, and
  `show_components = FALSE` omits the block. The note names the standard
  errors, “classical (Fisher information)” for a maximum-likelihood fit
  and “classical (two-step)” for a two-step fit, and the number of
  observations whose outcome is observed. With a binary outcome, it says
  that the outcome equation is a probit.

- `keep` and `drop` of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  take the exact name of a term as it is written, parentheses included
  (`keep = "log(bili)"`, `drop = "I(age^2)"`), besides regular
  expressions. `labels` renames the rows of the blocks under the names
  `keep` knows (`"s(age)"`, `"Precision::persons"`, `"rho"`), and its
  warning lists the same terms as that of `keep`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  accepts `vcov = "HC0"`, `"HC1"`, `"CR0"` to `"CR3"` and `"CR1S"` for
  [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) models, with
  the standard errors and degrees of freedom that
  [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  reports. `"HC2"` to `"HC5"` stay refused, since the leverage of a 2SLS
  fit has more than one definition; the error points to
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_columns = "df"` shows the degrees of freedom of the t test of
  each coefficient: Satterthwaite under a `CR*` variance, containment
  for [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html), those of the
  design for [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html).
  The cell is empty under a z test, and the token is refused when no
  model of the table has a t test. `"ame_df"` does the same for the test
  of each average marginal effect.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `df`, the reference distribution of the Wald tests of a table:
  `Inf` for the normal distribution, a number for a t distribution with
  that many degrees of freedom, `"clusters"` for G - 1 under a variance
  computed by clusters, `"residual"` for the residual degrees of freedom
  of the model. A list gives one value per model. The standard errors do
  not change: the p-values and the intervals of the coefficients, of the
  standardized coefficients and of the AME are recomputed, and the note
  says that the distribution was set in `df`. It reproduces a table
  computed with other software or under another convention, such as a
  clustered logit tested on z.
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  and
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
  pass it on.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  every class with a Wald test takes `df = Inf` or a number, and the new
  `df` column of
  [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  lists the classes that take `"residual"` and `"clusters"`. A mixed
  model takes `n - rank(X)` for `"residual"`. A
  [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html), estimatr or
  fixest fit computed by clusters takes its own clusters for
  `"clusters"`. A model refuses with an error a value it does not take,
  and a Bayesian fit refuses `df`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under `"CR0"` to `"CR3"`, the Satterthwaite degrees of freedom that
  `df` replaces are not computed. For a logit of 20,000 rows in 2,000
  clusters, the table takes about 1 second, against 4.5 at the default.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites the degrees of freedom a table prints beside a partial test,
  with the tokens `partial_f_df_num`, `partial_f_df_den` and
  `partial_chi2_df`:
  `inline(tbl, sex, "Male", "F({partial_f_df_num}, {partial_f_df_den}) = {partial_f}")`
  gives “F(1, 1197) = 18.94”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_fit_stats = "pseudo_r2_ferrari"` shows on request the pseudo-R²
  of a [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html)
  model, the one [`summary()`](https://rdrr.io/r/base/summary.html)
  prints.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_fit_stats = "log_lik"` shows the log-likelihood of each model,
  the value of [`logLik()`](https://rdrr.io/r/stats/logLik.html) from
  which the AIC row is computed. A model without a likelihood shows a
  dash, and the token is refused when no model of the table has one.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_fit_stats = "concordance"` shows the concordance C of a
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html)
  model as a row, and takes it out of the note.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  warn when `re_scale`, `re_columns`, `re_test` or `re_ci` is set but no
  model of the table has random effects. These arguments were ignored
  silently.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of a
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  table gains `logLik` for each model, and `concordance` and
  `std.error.concordance` for a Cox model, under broom’s names. They are
  `NA` where the model has none.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `"adj_r2"`, mgcv’s adjusted R², is accepted for a table of GAMs.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and their survey twins gain `word_template`, the argument
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  has: the table is written into a copy of that Word document and takes
  its styles and its page setup.

- Every function that writes a Word file gains `word_append`. With
  `word_append = TRUE`, the table is added at the end of the file at
  `word_path`, on a new page, with its numbered caption and its note,
  and the tables already in the file are left as they were. Tables of
  different functions can share one file. The default, `FALSE`, still
  writes a new file.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `partial_type` for the per-term tests (`partial_f`,
  `partial_chi2`) and the partial effect sizes. `"II"` (default,
  unchanged) tests each term after the others and ignores the
  interactions that contain it. `"III"` tests each term with every other
  term in the model, interactions included: the model is recoded with
  sum-to-zero contrasts whatever contrasts it was fitted with, so the
  test does not depend on them. It covers
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) and the
  mixed models, and `2` and `3` are accepted. Under `"III"` a design
  with an empty cell is refused, as is a factor fitted with a contrast
  of fewer columns than its levels minus one. A factor in an interaction
  with a numeric covariate gives a warning: its test is taken where the
  covariate is 0. The note names the type of every partial statistic,
  “(Type II)” by default, and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and the
  long output gain a `partial_type` column.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `big_mark`, a thousands separator for every number of four
  digits or more that a table shows: counts, means, estimates, interval
  bounds, test and fit statistics, in the cells, the notes and the
  headers. `big_mark = ","` prints “7,846”, and `big_mark = "\u202f"`
  the thin space of French typography. It is off by default. Degrees of
  freedom, p-values and codes are not grouped, and in Excel a number
  stays a number, with a grouping format.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `sample_size`. `"note"` (default, unchanged) states the sample
  size at the head of the note. `"header"` puts the size of each group
  in its column header, “Female (n = 620)”, for
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  under `by`, and the note keeps the overall N. `"none"` leaves the
  sentence out of the note.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `punct_space`. `punct_space = "narrow"` puts a narrow no-break
  space before `:`, `;`, `!`, `?` and `%` and inside guillemets in the
  French strings of the package, where the default keeps a no-break
  space. The text you supply is not changed.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
  print the groups of `by` in the console as the rich outputs do: the
  label of each group sits over its columns, headed `n`, `%`, instead of
  `Female n`, `Female %`. A table split into panels breaks between
  groups, unless one group is wider than the console. The column names
  of [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  and the rendered outputs do not change.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `ame_type`. `"slope"` (default, unchanged) reports the average
  slope dY/dX of a continuous predictor, `"unit"` the average change in
  the prediction for a one-unit increase from the observed value, `"sd"`
  the same for an increase of one standard deviation. Factors, logicals
  and 0/1 predictors stay contrasts with their reference level. The note
  names the quantity, under the default too.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with `exponentiate = TRUE`: the note says what a displayed intercept
  estimates, since it is not a ratio: the baseline odds, risk, rate or
  mean, or a quantile of the survival time for
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html).
  Zero-inflation and hurdle blocks on a logit link name theirs. The
  sentence names the row by the label `labels` gives it.

- [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
  gain [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html)
  methods.

- [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  of
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  gives each mean column the header printed over the levels, in
  `col_meta$<col>$spanner_label`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `partial_f`, the Type II partial F test of each term, for
  [`lm()`](https://rdrr.io/r/stats/lm.html) (the F of
  `car::Anova(type = 2)`) and for a
  [`glm()`](https://rdrr.io/r/stats/glm.html) whose dispersion is
  estimated. The cell reads “F (df1, df2)”, the term and residual
  degrees of freedom.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and the
  long output carry them in `df` and `df.residual`. A gaussian
  [`glm()`](https://rdrr.io/r/stats/glm.html) and its
  [`lm()`](https://rdrr.io/r/stats/lm.html) twin print the same F.

- New
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  tabulates a battery of items rated on one scale (a Likert grid): one
  row per item, one column per level, row percentages and their base
  `n`. `levels` sets the scale and keeps the other answers out of the
  base, `top` adds a column summing some levels, `sort` orders the items
  (`"top-"`, `"name+"`, `"<level>-"`), and `drop_na = FALSE` adds a
  column of missing answers: their count beside the percentages of the
  answers by default, their percentage of every respondent under
  `percent_base = "total"`. With `by`, each group gets a block of
  columns and each item a chi-squared or Fisher’s exact test,
  Holm-adjusted by default. For a scale whose labels are too long for
  their columns, `level_headers = "codes"` heads each column with the
  code of its level and the note gives the key (“1 = Strongly disagree;
  2 = Disagree.”). A named vector sets the headers by hand.
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites its cells
  ([\#13](https://github.com/amaltawfik/spicy/issues/13)).

- New
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md),
  the survey-design twin of
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md):
  the same table from a
  [`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
  or replicate-weights design. The percentages are estimated under the
  design on each item’s respondents (`percent_base` as in
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)),
  `n` is their observed count and, with `by`, each item gets a
  design-based test (`chisq_statistic`, Rao-Scott by default),
  Holm-adjusted by default.
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  points a design to it. A cell the design cannot estimate shows a dash,
  with a warning and a note sentence, as in
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md).

- New
  [`table_outcome_svy()`](https://amaltawfik.github.io/spicy/reference/table_outcome_svy.md),
  the survey-design twin of
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  experimental: one continuous outcome summarized overall and within the
  levels of each grouping variable, from a
  [`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
  or replicate-weights design. Means, standard errors and intervals are
  estimated under the design, each level on its own degrees of freedom,
  `n` is the observed count, and each grouping variable gets a
  design-based test: a t-test for two levels, a Wald F test for three or
  more.
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  points a design to it.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gain `factor_levels`, as in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md):
  `"all"` shows the declared levels with no observation, at 0 in every
  column. These rows change no percentage of the other rows and no test
  ([\#12](https://github.com/amaltawfik/spicy/issues/12)).

- New
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md),
  experimental, stacks regression tables one under the other: each table
  becomes a panel opened by a row with its name (or its entry in
  `panel_labels`), under one column header when the panels share their
  columns and with its own header otherwise. The notes are merged as for
  the models side by side, a sentence that holds for some panels only
  opening with their names. When the panels have different outcomes that
  their labels do not name, a panel of one outcome opens on an “Outcome”
  row, as with `layout = "stacked"`; a table built with
  `outcome_labels = FALSE` takes none. In the console, a panel with its
  own header keeps the column widths of its table alone, as do the
  panels of `layout = "stacked"`. Tables built in different languages,
  with different decimal marks or alignments, or under styles that
  format a cell differently are refused.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `layout = "stacked"`: one panel per model, each with the columns
  of the model alone, its confidence interval included. Under
  `nested = TRUE` the change statistics of each model sit in its panel,
  labeled “vs” the model before it.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`glance()`](https://generics.r-lib.org/reference/glance.html) and
  `output = "long"` return the rows of the models side by side, with a
  leading `panel` column.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `show_columns = "none"`: the fit statistics of the models alone,
  one column per model, in the order of `show_fit_stats`, with the
  change rows of `nested = TRUE`. The arguments that act on coefficients
  only are ignored with a warning. Another warning flags an information
  criterion compared across models fitted to different samples or
  outcomes.
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  refuses the token.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  glmmTMB models take `vcov = "CR1"`, glmmTMB’s cluster sandwich scaled
  by G/(G - 1) for G clusters, as for the other likelihood classes. It
  covers the coefficients, the zero-inflation and dispersion blocks, the
  joint tests, the AME and the `nested = TRUE` Wald test, with Wald z as
  under `"CR0"`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_fit_stats = "delta"` shows the NB1 dispersion δ of glmmTMB
  `nbinom1` models (variance μ(1 + δ)). `"theta"` and `"alpha"` now also
  work for
  [`lme4::glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html),
  [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html),
  mgcv [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html), glmmTMB
  `nbinom2` models and negative-binomial
  [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
  [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) models
  (the theta of the count part), and `"phi"` for mgcv
  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html) and glmmTMB
  `beta_family()`, `betabinomial()` and `ordbeta()` models. These rows
  accept a table that also holds models without the parameter (Poisson
  next to negative binomial, NB1 next to NB2), whose cells stay blank. A
  theta or phi fixed in the call (`negative.binomial(theta)` in
  [`glm()`](https://rdrr.io/r/stats/glm.html), mgcv `nb(theta)` or
  `betar(theta)`) has no row. A negative-binomial
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) always
  shows its theta. `theta`, `delta` and `phi` are rows of the default
  table when a model estimates the parameter, and `alpha` is shown on
  request.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_fit_stats = "r2_deviance"` shows the deviance R-squared of a
  [`glm()`](https://rdrr.io/r/stats/glm.html), 1 - deviance / null
  deviance. It is the default R-squared of the gaussian, Gamma, inverse
  Gaussian and Tweedie families, the R-squared of
  [`lm()`](https://rdrr.io/r/stats/lm.html) for a gaussian model with
  the identity link, and is available for Poisson, negative binomial and
  quasi models.

- [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  gains two columns: `fit_stats_default`, the fit statistics a table
  shows by default for each class, and `fit_stats`, the tokens of
  `show_fit_stats` that give a row for it.

- Word (flextable), gt (HTML, Word and RTF) and tinytable HTML tables
  now write a negative number with the minus sign (U+2212), in the cells
  and in the numbers of the note, as Typst and LaTeX already did. The
  data frame, the console, Excel, the clipboard and markdown keep the
  hyphen, as does
  [`tinytable::save_tt()`](https://vincentarelbundock.github.io/tinytable/man/save_tt.html)
  to `.docx`, which writes markdown (use `output = "word"` for Word).
  `spicy_style(minus_sign = "ascii")` keeps it everywhere.

- French titles (`options(spicy.language = "fr")`) now cover every model
  that
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  accept, quantile regressions included (“Régression quantile (τ =
  0,50)”). The titles spell out “(risques proportionnels)”, “(doubles
  moindres carrés)” and “(t de Student)”, the univariable Cox title
  reads “Régression de Cox univariable à risques proportionnels”, the
  type note of several GAMs reads “GAM de Poisson.”, and a family the
  titles do not know keeps a French title (“Régression univariable et
  multivariable”). The survival note names the distribution in French
  (“Distribution : log-normale”) and the standard errors of `estimatr`
  and fixest models are translated (“robustes à l’hétéroscédasticité
  (HC2)”, “robustes aux grappes (id)”, “Newey-West (L = 2)”).

- Four new articles on the package site: robust standard errors with IV,
  panel, tobit and quantile models; generalized additive, beta and
  sample-selection models; rms fits; regression under a survey design.

- The table functions gain `note_source`, for the source of the data or
  the credit line of a table taken from another work:
  `note_source = "Source: Swiss Health Survey 2022."`. It is printed as
  typed and closes the general note, after the definitions of the
  abbreviations and before the legend of the stars.

- `note`, `note_add` and `note_source` accept a string in
  [`I()`](https://rdrr.io/r/base/AsIs.html): markup of the output,
  passed to it without escaping (Typst, LaTeX or HTML for a tinytable,
  markdown for gt), as in `note_add = I("Weighted data.#super[a]")`.
  Outputs without markup print it as typed.

### Improvements and bug fixes

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  under `vcov = "CR0"`, `"CR1"`, `"CR2"` or `"CR3"`: the Satterthwaite
  tests of the coefficients are computed once per model. They were
  computed again for every coefficient, so a table of ten coefficients
  did the work ten times. For a model of 5,000 rows in 500 clusters, the
  table takes about 1 second instead of 5 to 8. No number of the table
  changes.
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  gains the same for a categorical predictor of three levels or more.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a coefficient whose Satterthwaite degrees of freedom are not finite is
  tested on z. Its interval already was, its p-value and the test it
  reported were not.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the error for an invalid `vcov` lists `"CR1S"` among the valid values,
  and a formula (`vcov = ~g`) is pointed to
  `vcov = "CR2", cluster = ~g`.

- The console table no longer pads a confidence bound inside its bracket
  when a bound of another row is much wider: “\[0.29, 0.37 \]” is
  printed “\[0.29, 0.37\]”.

- In the Word document of a Quarto or R Markdown file, the factor levels
  of a `table_regression(output = "tinytable")` keep their indent.

- The sentence “Missing values removed” of a note counted, for a
  variable, rows that were already out of the table: a row with a
  missing `by`, with a missing or zero weight and, in
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  with a missing outcome. Each count now leaves those rows out. This
  concerns
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md).
  With covariates,
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  counts a row with several missing values once, so that N less the
  counts is the n of each model.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with models that take different reference levels of one factor printed
  the level twice, once as a reference and once with its coefficient.
  The table has one row per level, each model marks its own reference in
  its estimate cell, and the note names the models of each reference:
  “sex = Men (Model 1), Women (Model 2)”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gives a factor coded with
  [`contr.SAS()`](https://rdrr.io/r/stats/contrast.html) or
  `contr.treatment(base = )` its reference row, at its place among the
  levels, and the names of its levels. The table had no reference row,
  and a coding without names showed “g1” and “g3” for the levels. The
  AME of such a factor, which compares each level with the first, marks
  the first level as its reference.

- In a French note, a range of numbers takes the hyphen (“1163-1175”),
  not the en dash of English.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  defines CI as “confidence interval of the mean” when the interval of
  the mean is the only interval of the table.

- The summary column of
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  (“A + B”) no longer breaks its header after the “+”.

- The help pages of the table functions gain a section *Rounding*: a tie
  goes to the even digit, so that 6.25 prints as `6.2`.

- The article *Summary tables from a survey design* said that the normal
  interval of
  [`survey::svyby()`](https://rdrr.io/pkg/survey/man/svyby.html) is
  about 3% narrower than the interval of the tables on 14 degrees of
  freedom. The interval of the tables is 9% wider. Its section on
  regression is now a pointer to the new article.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `tau` passed with a
  [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) model and
  no survival column says that the quantile of the fit is set in
  [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the p-values and intervals of a sample-selection model use the t
  distribution on the residual degrees of freedom, as
  [`summary()`](https://rdrr.io/r/base/summary.html) does, and the note
  says so. The note called them z tests.

- `table_regression(nested = TRUE)` gives the likelihood-ratio test of
  two selection models fitted by maximum likelihood, where it stopped on
  an internal error. A two-step fit is refused with a message.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a selection model with a binary outcome and a
  [`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model have titles of their own, and `exponentiate = TRUE` on a
  selection model no longer mentions an identity link.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the standard errors of the average marginal effects of a
  [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model
  are now correct. They paired each coefficient with the variance of
  another and were several times too large or too small.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the average marginal effects of a
  [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) model
  with `ns()`, [`poly()`](https://rdrr.io/r/stats/poly.html),
  [`scale()`](https://rdrr.io/r/base/scale.html) or an offset are
  computed on the fitted basis and with the offset, and those of an
  [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with
  [`rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html) on the fitted
  knots. They were taken on a basis rebuilt from the data, or without
  the offset.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  leaves the AME cells of a survey or rms model empty, with a warning,
  when the model cannot reproduce its fitted values on new data, as an
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) or
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) model with `ns()` or
  [`poly()`](https://rdrr.io/r/stats/poly.html): rms rebuilds such a
  basis on the data it predicts from.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the average marginal effects of a
  [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) model. The
  columns were left empty.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under a `CR*` variance, the AME of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) keeps its Satterthwaite
  degrees of freedom whatever the formula
  ([`I()`](https://rdrr.io/r/base/AsIs.html),
  [`poly()`](https://rdrr.io/r/stats/poly.html),
  [`log()`](https://rdrr.io/r/base/Log.html), splines, interactions). A
  formula with a function call fell back to a z test while the note
  still named Satterthwaite. The note names it only for the models whose
  AME uses it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under a `CR*` variance, the p-values and intervals of the AME of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) asked without the `"ame"`
  column itself, as in `show_columns = c("b", "ame_p")`, used the
  residual degrees of freedom. They use the Satterthwaite degrees of
  freedom, as they do beside `"ame"`, and the note says so.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a note says that the AME of a tobit model is computed on the latent
  outcome.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a note says that the AME of a mixed model is conditional on the
  estimated random effects, held fixed in its standard errors. A linear
  model with random intercepts only has no such sentence: its AME does
  not depend on them.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  with a [`strata()`](https://rdrr.io/pkg/survival/man/strata.html) term
  no longer shows a row of 0 for each stratum, and the AME of an
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) model
  with `nominal =` covers the predictors with nominal effects, one per
  category.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  computes the AME of an [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model whose factor
  has a level without observations. It failed. Under a `CR*` variance,
  an [`lm()`](https://rdrr.io/r/stats/lm.html) whose data rows were
  renamed after the fit keeps the Satterthwaite degrees of freedom of
  its AME.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and the weighted counts of the descriptive tables print a count of 10
  million or more in full: “250000000” read “2e+08”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  prints counts and fit statistics in full from 1e7 on: a weighted n of
  255345910 read “3e+08”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a note says that the AIC of a survey-design model is the design-based
  AIC, and that it does not compare with the likelihood AIC of a model
  without a design in the same table.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the note names the weights and the offset of a model as its call wrote
  them (“Weights: w. Offset: log(t).”). Only a weighted
  [`lm()`](https://rdrr.io/r/stats/lm.html) said it was weighted. Equal
  weights add no sentence, and the weights of a survey design stay in
  the sentence of the design.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the refusal of `nested = TRUE` for a survey-design model points to
  [`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)
  and [`anova()`](https://rdrr.io/r/stats/anova.html). RMST and
  risk-difference columns asked of a class that has none are refused for
  the class before a horizon is asked for.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) model under
  `vcov = "CR0"` to `"CR3"`, and a clustered
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  or
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  model under `CR2`, say in the note that their p-values use
  Satterthwaite degrees of freedom.
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  says it too under `"CR0"` to `"CR3"`, and names its F test
  “approximate Hotelling’s T² F-test”. Under `CR0`, the note of a
  clustered
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  or
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  model gives the degrees of freedom of its t tests, the number of
  clusters minus one. A weighted
  [`lm()`](https://rdrr.io/r/stats/lm.html) is labeled “classical
  (WLS)”. A clustered
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  model and the cluster bootstrap of
  [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) name their cluster
  variable.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  in a table of several models, a sentence on p-values, on the design or
  on intervals that holds for some models only names them. The sentences
  on the type of the models and on their standard errors name together
  the models that say the same: “Std. errors: A, B, C: classical
  (model-based); D: classical (OLS)”. Models on the same survey design
  give their residual degrees of freedom in one sentence, and so do
  models tested on t distributions with different degrees of freedom.
  Model names are separated by a semicolon when one of them holds a
  comma.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a comparison of beta regressions, or of binomial
  [`glm()`](https://rdrr.io/r/stats/glm.html) models, with different
  links is titled “Beta regression comparison” or “Binomial regression
  comparison” instead of “Regression comparison”.

- A console table too wide for the console repeats the header of a block
  (“Fixed effects:”) in its second panel, where the rows of the block
  stood without it.

- A table too wide for the console no longer splits a group of columns
  between two panels: a regression table breaks between models.

- The errors of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  write a token as it is typed (`"aic"`), agree in number, point to the
  help page of the model family, and suggest only the statistics and
  columns the model accepts.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an error or a warning about `vcov` lists the values the model accepts,
  and no longer one it refuses. A `cluster` passed without a
  cluster-robust `vcov` to a model that has none, such as
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) or
  [`nls()`](https://rdrr.io/r/stats/nls.html), says so instead of
  suggesting `"CR0"` to `"CR3"`. A model that could take one under a
  condition gets the condition: “Its class also supports CR0 (classical
  only without x = TRUE, y = TRUE)” for an rms model. A survey-design
  model under `vcov = "CR1S"` is pointed to its design instead of to
  `"CR2"`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  leaves out a default column that no model of the table fills: a
  [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) model
  under `vcov = "rank"` showed an SE and a p column of dashes. Named in
  `show_columns`, the column stays. An AME column shown without the
  `"ame"` column is headed “AME p”, “AME SE”, “AME 95% CI” or “AME df”,
  where two columns read “p”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `show_columns = "n"`, `"r2"` or `"adj_r2"` on a table without a
  univariable screen is refused, and the error points to the fit
  statistic of the same quantity. These columns belong to
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  and were dropped without a word. The help of `excel_path` says that
  each call writes a new workbook.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `labels` names the reference level of a factor by the name its
  coefficient would have. With `Male` as the reference,
  `labels = c(sexMale = "Men")` gives the row “Men (ref.)”, the header
  “sex: \[ref: Men\]” under `reference_style = "annotation"` and “sex =
  Men” in the note under `"footer"`. The name was refused with a
  warning.

- `table_regression(nested = TRUE)` compares two instrumental-variables
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  models of the same outcome, which it took for models of different
  outcomes. A model without a predictor can open a hierarchy for
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  with fixed effects,
  [`svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) and
  `flexsurvreg()` models; alone it gets a plain error, where it stopped
  on an internal one.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `cluster` passed with a survey-design model is ignored with a warning,
  also when it names a variable of the design that is not in the model,
  which gave an unrelated error.

- `table_regression(re_test = "rlrt")` on an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model keeps its test
  when a column the model does not use has missing values. The test came
  out empty, without a word.

- A table with a β, η² or χ² column no longer warns “unable to
  translate” in a locale that is not UTF-8.

- The design line of a survey table reads “31 PSUs”, and “1 PSU” in the
  singular.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the note of an rms model passed through
  [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) or
  [`bootcov()`](https://rdrr.io/pkg/rms/man/bootcov.html) names that
  variance, where it said “Wald asymptotic”. For an
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) model it says
  “sandwich”, since the fit does not record whether
  [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) used Huber’s or
  Efron’s method. `vcov = "CR0"` on such a model starts again from the
  model-based variance instead of building a sandwich on a sandwich.
  Clusters given as `d$id` are named “id” in the note, as for the
  `cluster` argument.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model
  fitted with `cluster =`, a
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term,
  `robust = TRUE` or non-integer weights, and a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  fitted with `cluster =` or `robust = TRUE`, report the robust variance
  survival computed, and the note called it “classical (Fisher
  information)”. It now reads “cluster-robust (Lin-Wei), clusters by id”
  or “robust (Lin-Wei)” for a Cox model, and “(Huber)” for a parametric
  one, an [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) model
  included. The standard errors do not change. Under `nested = TRUE`,
  two such Cox models are compared by a Wald test on that variance,
  where the table stopped on an error of
  [`anova()`](https://rdrr.io/r/stats/anova.html).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under a robust `vcov`, `"f_change"` or `"lrt_change"` in
  `show_fit_stats` shows the Wald change row that takes its place. The
  request was refused as having no value.

- `table_regression(nested = TRUE)`: with three models or more, the note
  says that each change statistic compares a model with the previous
  one. `anova(m1, m2, m3)` tests each step on the residual variance of
  the largest model and gives another F.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with `p_adjust`: the test of a term (`"partial_f"`, `"partial_chi2"`)
  counts once in its family. It was counted once per row of the term, so
  the adjusted p-values that
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` give for these tests were too large for a factor of
  three levels or more, a [`poly()`](https://rdrr.io/r/stats/poly.html)
  or `ns()` term and an interaction with a factor. For
  `lm(mpg ~ factor(cyl) + wt + hp)` under Holm, the test of
  `factor(cyl)` had 0.19 where the three tests of the model give 0.13.
  The p-values of the coefficients do not change.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a coefficient the model could not estimate (an aliased column, a
  factor level without observations) has no standard error, p-value or
  interval, and the note says that the model is rank-deficient, for
  every class. A
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  showed “SE 0.00” beside the dash, and an
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) model stopped
  on an error. The RMST and risk-difference columns of a Cox model with
  such a coefficient are refused with its name, where they stopped on a
  bootstrap error.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md):
  a variable with a non-syntactic name (`revenu mensuel (CHF)`) is shown
  without the backticks R quotes it with, and a factor so named gets its
  header and its reference row. Its levels were printed as separate
  rows, its events/N counts were those of the whole model, and the
  univariable screen refused it. `labels` names such a variable with or
  without the backticks.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` keep R’s coefficient names.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a note says that an [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) or
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) model fitted with
  `penalty =` is penalized, and gives the penalty.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  beside another survival model, the concordance note of a Cox model
  names its model.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the notes on the standard errors and intervals of the random-effect
  rows appear only when the table shows those cells.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  when a random-effect row of an
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model has no
  standard error, a note gives the reason: an estimated dispersion
  parameter, a Hessian that is not positive definite, or a covariance
  structure the computation does not cover.

- `table_regression(re_ci = "profile")`: the note of an
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model fitted by
  REML says that the profile is that of the ML criterion, as lme4
  computes it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the correlation row of an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted under
  `lmeControl(natural = FALSE)` or with a `pdCompSymm` block, and the
  standard deviation of such a block has its standard error and
  interval.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses by name an [`lm()`](https://rdrr.io/r/stats/lm.html) fit with
  a matrix response (`mlm`), an
  [`aov()`](https://rdrr.io/r/stats/aov.html) fit, the `gam` part of an
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) fit and the
  [`rms::Rq()`](https://rdrr.io/pkg/rms/man/Rq.html) and
  [`rms::Gls()`](https://rdrr.io/pkg/rms/man/Gls.html) wrappers. They
  stopped on an internal error.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  in French, the `selection` and `outcome` rows of a sample-selection
  model are translated. Under `exponentiate = TRUE`, the note on the
  component blocks is a full sentence. In
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html), an
  error-term row without a test has `test_type` and `df` `NA`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  keeps the random-effect correlation row of an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model whose
  approximate covariance matrix of the variance parameters is not
  positive definite, and a note under the table says why the block has
  no standard error and no interval. The row was dropped without a word.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  renders an intercept-only `glmmTMB()` model of the `ordinal()` family,
  alone or as the first model of `nested = TRUE`. It stopped on an
  internal error.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses the RMST and risk-difference columns (`show_columns = "rmst"`,
  `"risk_diff"` and theirs) for an
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) model: a
  tobit models a censored response, not a time to event. They were
  computed as for a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  takes a [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model
  without a coefficient (`~ 1`, or
  [`strata()`](https://rdrr.io/pkg/survival/man/strata.html) alone) as
  the first model of a hierarchy: its column shows the fit statistics,
  and the next model its likelihood-ratio test against it. Alone, such a
  model is refused with a message that says why. Both stopped on a base
  R error.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a robust `vcov` with `cluster` on a survey-design,
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  `stanreg` or `brmsfit` model is refused with the reason of the class
  (the variance comes from the design or the posterior). An error about
  the cluster variable came first.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  when it refuses `partial_f2`, `partial_eta2` or `partial_omega2` for a
  mixed model, the error points at `"partial_chi2"` as a Wald chi-square
  test, which it is for these models. It called it a likelihood-ratio
  test.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  accepts `vcov = "CR1"` for
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) models, as
  for the [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  models they are: the cluster-robust standard errors of
  [`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html),
  and under `nested = TRUE` a Wald test of the added terms.

- Each family of models read by
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  has its own help page:
  [`?table_regression_mixed`](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md),
  [`?table_regression_survival`](https://amaltawfik.github.io/spicy/reference/table_regression_survival.md),
  [`?table_regression_ordinal`](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md),
  [`?table_regression_categorical`](https://amaltawfik.github.io/spicy/reference/table_regression_categorical.md),
  [`?table_regression_counts`](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md),
  [`?table_regression_survey`](https://amaltawfik.github.io/spicy/reference/table_regression_survey.md),
  [`?table_regression_bayesian`](https://amaltawfik.github.io/spicy/reference/table_regression_bayesian.md)
  and
  [`?table_regression_robust`](https://amaltawfik.github.io/spicy/reference/table_regression_robust.md).
  Each opens on the call with the arguments of the family, and gives the
  values the shared arguments take for it and what it refuses. The
  `vcov` values each class accepts are a column of
  [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md),
  shown on
  [`?table_regression`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and on each family page.

- The tokens of `show_columns` and `show_fit_stats` have their own help
  page,
  [`?table_regression_tokens`](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  It lists, for each model class, the fit statistics shown by default
  and those a token can request.
  [`?table_regression`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  is shorter by that section.

- The sources cited in the help pages and the articles were checked
  against the documents, and their sections, pages and quotations
  corrected where they were wrong. Each help page lists the references
  it cites.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  beside an [`lm()`](https://rdrr.io/r/stats/lm.html) model, the R² row
  of an [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) model is
  a dash. It showed mgcv’s adjusted R², the number of the adjusted R²
  row below it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the note of a Cox model whose concordance has no standard error
  follows `spicy.language` and `spicy.labels`, like the sentence with
  the standard error.

- In the rich outputs (tinytable, gt, flextable, Word, Excel, clipboard)
  a term-level test is one column, as in the console: “F” with “18.08
  (1, 28)”, “χ²” with “4.52 (2)”. They used to split it into columns
  that all carried the statistic’s header (“χ² \| χ²”). Excel keeps the
  statistic as a number with the degrees of freedom in its number format
  and writes no df column. `output = "data.frame"`,
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  and [`tidy()`](https://generics.r-lib.org/reference/tidy.html) keep
  the separate numeric columns.

- The survey-design tables say survey’s own warnings once. Under
  `options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)`,
  a stratum lonely within a domain made survey warn at every estimate,
  up to six times for one table. Each distinct warning is now raised
  once per table, with the number of times survey raised it. The warning
  that a cell could not be estimated (class
  `spicy_svy_estimation_failed`) carries the call of the table function,
  so its header names the table.

- The Excel sheets of
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  and
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  write each cell that shows one number as a number, at full precision,
  under a number format that shows the console’s text. These cells were
  text. The other cells (`<.001`, a test with its statistic, a dash)
  stay the console’s text. The rule is set out in the new section *Excel
  output* of
  [`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md).

- An Excel sheet holds a value half way between two displays as the
  console shows it. Excel rounds such a value otherwise than R: a
  percentage of 6.25 at one decimal, printed `6.2`, was a number that
  Excel showed as `6.3`. This concerned
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and the workbook of
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md).
  The bound of an interval printed `-0.00`, which Excel showed as
  `0.00`, keeps its minus.

- [`tinytable::save_tt()`](https://vincentarelbundock.github.io/tinytable/man/save_tt.html)
  writes the PNG of a
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  or
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  table. It wrote no file, with warnings and no error: the note sat
  outside the table that tinytable captures. In HTML the note of these
  tables now stays in the foot of the table, as in the other tinytable
  tables, 8 px closer to the bottom rule. Under
  `options(spicy.note_style = "none")` it takes the size tinytable gives
  a table foot.

- In HTML, a note longer than its table no longer stretches a tinytable
  table of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  or
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md).
  The table keeps the width of its body and the note wraps at that
  width, as it did for
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

- In Typst, a tinytable table with a note measures its columns as the
  table and the document style them. The cells were measured outside the
  table, at the size of the document, so a table resized with
  `tinytable::style_tt(fontsize = )` took the widths of a larger text. A
  table wider than the page no longer shrinks every column alike, which
  broke short headers after their first word and set number columns on
  top of each other. Each column keeps at least its longest word, the
  label column wraps first, up to three lines, and the other columns
  give way after it. A column that gives way keeps only the width its
  lines need, and the labels take the rest. A table that still does not
  fit hyphenates its headers and never sets a column narrower than its
  numbers. As a last resort it runs past the right margin.

- The note of a tinytable table follows a body resized with
  `tinytable::style_tt(fontsize = )`: it takes 0.9 of the size of the
  cells, in HTML, LaTeX and Typst. It kept 0.9 of the size of the
  document and came out larger than the body.

- In HTML, the note of a gt table no longer widens the table:
  [`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html) to HTML
  or PNG and
  [`gt::as_raw_html()`](https://gt.rstudio.com/reference/as_raw_html.html)
  stretched a table to the width of a long note. The note is now the
  source note of the table in every output and wraps at the width of the
  body, at 0.9 of the size of the table.
  [`gt::rm_source_notes()`](https://gt.rstudio.com/reference/rm_source_notes.html)
  also removes it from the HTML display, and
  `gt::tab_options(source_notes.padding = )` sets its padding.

- In an R Markdown `html_document`, a gt table keeps its style: Pandoc
  read the style sheet of the table as text, and the table lost the look
  gt gives it.

- [`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html) and
  [`gt::as_raw_html()`](https://gt.rstudio.com/reference/as_raw_html.html)
  draw the header of a gt table as the HTML display does. They
  underlined each column label in gray and kept the rules of gt’s
  default theme. The rules now belong to the table itself, so every HTML
  output carries them.

- In a Quarto HTML document or a revealjs deck, a gt table keeps the
  layout it has elsewhere. Quarto processed the table again: stripes,
  columns of equal width, and the whole width of a slide.

- gt tables: the label of the first column and the note start at the
  left edge of the labels of the body, in a PDF too, where the label sat
  6 pt to the right. A table knitted to LaTeX or to Typst loses the
  empty line between its column labels and the rule under them. Knitted
  to Typst, a table of several models draws the rule under the name of
  each model, which was missing, and the columns take a width in
  proportion to their content: they all had the same, and “(Intercept)”
  was hyphenated.

- gt tables: a note with two `$` (“Costs: \$5 to \$10.”) prints as
  typed. gt took the text between them for an equation.

- In HTML, a tinytable or flextable table wider than the page scrolls
  within its frame. In a reveal.js slide a tinytable table takes 16 px,
  as a gt table does, and no longer the size of the text of the slide.

- In LaTeX, the note of a tinytable table takes the line spacing of its
  own size. It kept the spacing of the text around it, too loose for a
  smaller note.

- In a Word document knitted with Quarto, a `"tinytable"` table prints
  its labels, levels, title and note as typed. Pandoc read them as
  markdown: `*t*` turned italic, a level `<none>` disappeared, and a
  label or a level that opens with a list marker (“1. Sex”, “- 18 or
  less”) lost it.

- `table_regression(re_test = "lrt")` tests the random effects of an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) or glmmTMB model
  fitted inside a function or through
  [`lapply()`](https://rdrr.io/r/base/lapply.html). The rows stayed
  empty, with a warning that the refit had failed.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gives a [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) model fitted
  inside a function, or an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted there
  with `keep.data = FALSE`, the same table as the model fitted outside
  it. The reference row of a factor, the conditional R², the test of the
  random effects in the note and the partial tests were missing. When
  the data of such a model can no longer be found, a warning now says
  what the table leaves out.

- `table_regression(show_columns = "partial_chi2")` tests an lme4 or
  glmmTMB model fitted with a user contrast of fewer columns than levels
  minus one. Its cells were empty.

- In the console, a label that holds a degree sign, or one of `©`, `®`,
  `™`, `№` and some other symbols, no longer shifts its row by one
  column. The cells were padded on a width that counted these characters
  as two columns, while the columns were measured on one. Every console
  table was concerned.

- spicy no longer imports stringr.

- `table_regression(fit_stats_layout = "merged")` merges the cells of
  the fit statistics in tinytable tables, in HTML, LaTeX and Typst. It
  fell back to `"first_col"` with a warning. The markdown output keeps
  `"first_col"`.

- Under `fit_stats_layout = "merged"`, the B column of a flextable or
  Word table aligns its coefficients alone, as the help says: a sample
  size with more digits no longer widens the column and shifts them. The
  merged values of a model are aligned on the decimal mark among
  themselves and centered as a block.

- The model-change rows of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  (F-change, Wald F-change, the LR χ² change, Wald χ² (change),
  “F-change vs Model k” in a stacked hierarchy) show their degrees of
  freedom in the cell, “12.38 (1, 29)” for an F and “9.12 (1)” for a
  chi-square, as the partial tests do. The rich outputs print the same
  cell, Excel keeps the number with a format that displays the df, and
  `output = "data.frame"` keeps the number. A non-integer df (a CR2
  denominator, a gam) prints with one decimal.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses the HC variances (`vcov = "HC0"` to `"HC5"`) for an
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) fitted with zero prior
  weights.
  [`sandwich::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html)
  counts those rows in n while the hat values skip them, so every HC
  standard error was off (HC0 by n_nonzero/n, HC2 to HC5 by more). The
  error says to drop the rows and refit.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the error for a robust, cluster-robust or resampled variance asked of
  an `rlm` fit says why it is not offered.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  and
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  say why a cell shows a dash. Under the default
  `options(survey.lonely.psu = "fail")`, a stratum with a single primary
  sampling unit stops survey, and the table showed dashes without a
  word. The call now warns once, quoting survey’s messages (class
  `spicy_svy_estimation_failed`), and the note says “A dash marks an
  estimate the design could not provide: a stratum has a single primary
  sampling unit.” Any other failure on a shown cell gets “A dash marks
  an estimate the design could not provide.”

- `table_categorical_svy(proportion_ci = TRUE)` under
  `ci_method = "logit"` or `"likelihood"` leaves the percentage CIs of a
  domain whose weights change sign blank, warns (class
  `spicy_negative_weights_no_ci`) naming the five methods that accept
  negative weights, and says so in the note. The CIs were dashes with no
  explanation.

- `table_categorical_svy(proportion_ci = TRUE, drop_na = TRUE)` gives
  the percentage CIs of a variable with missing values on a calibrated
  or post-stratified design. Every interval was a dash, under every
  `ci_method`.

- `table_regression(standardized = "refit")` on a
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fit tests
  the standardized coefficients at a dispersion of 1, as the fit itself
  is tested. Their standard errors were scaled by the Pearson dispersion
  of the refit, and their p-values could be far too small.

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md):
  in the Excel workbook, the mean, SD and median of a variable with no
  SD (a constant, a single value) take the decimals of its min and max,
  as in the PDF (`1.5`, not `1.50`). They had two.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  refuse a survey design with an error of class `spicy_wrong_regime`
  that points to
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  as the other plain tables do. A design used to stop them with an R
  error about a missing object, and `cross_tab(design, "x", "y")`
  returned a meaningless one-cell table. On a design the twins do not
  support (two-phase, without-replacement pps, database-backed,
  multiframe), the plain tables say so instead of pointing to a twin.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  refuse a plain list, and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  a matrix, with an error of class `spicy_invalid_data`. They stopped on
  an R error, or
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  returned a wrong table: `freq(list(c(1, 2, 2)))` counted one value,
  without a message.

- [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md) and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  refuse a survey design with an error of class `spicy_wrong_regime`
  that shows how to add the score to the design:
  `update(design, score = mean_n(design$variables, ...))`, or
  `update(design, score = mean_n(data.frame(x1, x2)))` for a two-phase
  design. A design used to stop them with an R error.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  writes the chi-squared statistic of its note with the symbol,
  `χ²(df) = …` (was `Chi-2(df) = …`).

- [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  labels the row of respondents who left the question blank “(No answer
  to the question)”, as its note says (was “(No data for the
  question)”).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names the ratio of an ordinal cloglog model “the grouped-time hazard
  ratio” in its note (was “proportional-hazards ratio”).

- Under the `jama` and `lancet` themes, a French table spells out
  “Moyenne” and “Médiane” as an English one spells out “Mean” and
  “Median”.

- Table notes name the statistical method, never the package that
  computes it: “Percentage CIs: Wilson score.” instead of “wilson
  (survey::svyciprop).”, “Quantiles: Hyndman-Fan type 1.” instead of
  `qrule = "math"`. The hint to refit a
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model with
  lmerTest is now a message, shown once per session, and the remedies
  for unreliable PSIS-LOO and WAIC values moved from the note to their
  warnings. Table titles no longer carry the engine either: “Linear
  mixed-effects regression” instead of “… (glmmTMB)”, likewise for nlme,
  rms, mlogit, rstanarm and brms models.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  glmmTMB titles name every family, e.g. “Negative-binomial (NB1)
  mixed-effects regression” for `nbinom1` or “Conway-Maxwell-Poisson
  mixed-effects regression” for `compois`, and name a two-part model in
  the words `pscl` uses: “Zero-inflated Poisson mixed-effects
  regression” and “Poisson hurdle mixed-effects regression” instead of
  “Poisson mixed-effects regression (glmmTMB) (zero-inflated)” and
  “Truncated_poisson mixed-effects regression (glmmTMB)
  (zero-inflated)”. A model with `ziformula` and a family without zeros
  (`ziGamma()`, `lognormal()`, `beta_family()`) is titled as a hurdle
  model (“Gamma hurdle regression”), and a model without any
  random-effect term takes the fixed-effects title of its family
  (“Poisson regression”). A `pscl` and a `glmmTMB` fit of the same model
  in one table share its title. The random-effects test names its null
  model as the title does instead of the engine’s family code, e.g.
  “negative-binomial regression (θ = 1.71)”, “zero-inflated Poisson
  regression” or “cumulative complementary log-log regression”; when the
  zero-inflation or dispersion formula has a random term, which the null
  keeps, the line gives the test without naming its null.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the zero part of a hurdle model is labeled by the event it models:
  “Zero hurdle, Pr(y \> 0)” for
  [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html), and
  “Zero hurdle, Pr(y = 0)” for a glmmTMB hurdle model. The glmmTMB zero
  part was shown as “Zero-inflation” and read as the log-odds of a
  structural (excess) zero; it is the log-odds of a zero. The `pscl`
  block keeps its name, `"Zero hurdle"`, in
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html). A
  zero-inflated and a hurdle model in one table show each zero part in
  its own block only (both were printed under both blocks), the
  zero-inflation parts of a `pscl` and a `glmmTMB` fit of the same model
  share their rows, and when models share a block but not its note line,
  as two [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html)
  fits with different `zero.dist` do, the note gives each model’s line
  instead of the first model’s alone. With `reference_style = "footer"`,
  the reference level of such a block is written after the block’s
  caption (“Zero hurdle, Pr(y \> 0): fem: Men”) instead of “Zero hurdle
  = fem: Men”, and the caption is translated in French. In French tables
  the component rows display the French colon (“mined : no”) as the main
  block does, and so does the reference line of the note; their names in
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  and [`tidy()`](https://generics.r-lib.org/reference/tidy.html) do not
  change with the language.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the random-effects test of an
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) model
  with the cloglog or loglog link and a single random intercept compared
  two models that are not nested, and printed a wrong chi-bar-squared
  and p-value: `clmm()` fits the loglog model there when asked for
  cloglog, and the reverse. The null model is now refitted with the link
  actually fitted. `exponentiate = TRUE` is refused only for such a fit:
  a cloglog `clmm()` with other random effects reports hazard ratios and
  is titled “(proportional hazards)”, as `clm()` is.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  titles name the model in words, never with an R code or a fitted
  number: “Negative-binomial GAM” instead of “Negative Binomial(1.597)
  GAM”, “Bayesian negative-binomial regression” instead of “Bayesian
  neg_binomial_2 regression”, “Log-normal AFT regression” for
  `dist = "loggaussian"`. They follow the family and the link: a probit
  GAM or [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model is
  no longer titled logistic, nor a survey Poisson model with an identity
  link “linear”, and an ordinal
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model is titled
  as the proportional-odds model it is. Ordinal titles spell the link
  out (“Cumulative complementary log-log regression (proportional
  hazards)”), pscl models read “Zero-inflated Poisson regression”,
  family names follow sentence case (“Bayesian gamma regression”), and
  the survival notes name the distribution the same way (“Distribution:
  Extreme value”). mgcv’s
  [`cox.ph()`](https://rdrr.io/pkg/mgcv/man/coxph.html),
  [`cnorm()`](https://rdrr.io/pkg/mgcv/man/cnorm.html),
  [`clog()`](https://rdrr.io/pkg/mgcv/man/clog.html),
  [`cpois()`](https://rdrr.io/pkg/mgcv/man/cpois.html),
  [`bcg()`](https://rdrr.io/pkg/mgcv/man/bcg.html) and
  [`gfam()`](https://rdrr.io/pkg/mgcv/man/gfam.html) GAMs are titled
  “Cox proportional hazards GAM”, “Censored normal GAM”, “Censored
  logistic GAM”, “Censored Poisson GAM”, “Censored Box-Cox normal GAM”
  and “Grouped-family GAM” instead of “Cox PH GAM”, “Cnorm(1.338) GAM”
  and the like; a family from outside mgcv keeps the name its author
  gave it (“Generalized additive model (GAM, myfam)”). The note of
  several GAMs or Heckman models of one type names the model once:
  “Poisson GAMs.”, “Heckman selection models.” instead of “Poisson GAM
  models.” and “… model models.”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  model with the extreme-value distribution models the time itself, as
  the Gaussian, logistic and t distributions do, so
  `exponentiate = TRUE` no longer turns its coefficients into time
  ratios, and the message says why. These four are titled “Censored
  regression (Gaussian)”, “(logistic)”, “(extreme value)” and “(Student
  t)” instead of “Gaussian AFT regression”, “Extreme AFT regression” and
  the like, and the note spells the distribution as the title does
  (“Distribution: Extreme value”, “Student t” instead of “Extreme”,
  “Student-t”). A distribution passed to
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) as a list
  no longer fails. The parameters of a flexsurv distribution keep two
  significant digits in the note (“rate = 0.00079” instead of “rate =
  0.00”).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  when the `sigma` row of a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model is
  shown, the note names the distribution alone instead of repeating the
  scale.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a `mgcv::gam(family = cox.ph())` model shows hazard ratios under
  `exponentiate = TRUE`, as
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
  does. It warned about an identity link and showed the coefficients.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a [`glm()`](https://rdrr.io/r/stats/glm.html) with the Tweedie family
  of `statmod` or `mgcv` is titled “Tweedie regression”, as
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  titles it, instead of “Regression”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an `estimatr` model
  ([`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html))
  with `clusters` and `se_type = "stata"` takes the label of
  `vcov = "CR1S"`, “cluster-robust (CR1S, Stata vce(cluster), t(G−1))”,
  instead of “Robust (Stata HC1)”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an `estimatr` model fitted with `se_type = "none"` gives its table
  under estimatr 2.1.0, where it failed with “non-numeric argument to
  mathematical function”. The `sigma` token of `show_fit_stats` stays
  refused for
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  models under every version of estimatr.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses with a clear error an mgcv model fitted from a list of
  formulas ([`gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html),
  [`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html),
  [`twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html),
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html), …). It failed with
  an internal error about the response name.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a fixest model without fixed effects is titled as
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) title the same model
  (“Linear regression”, “Poisson regression”), an IV
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model as [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) titles it
  (“IV regression (2SLS)”), and “(fixed effects)” appears only in the
  title of a model that has fixed effects. A table of pooled and
  fixed-effects models of one family takes the family’s title (“Linear
  regression comparison: y”), in French too, and its “Fixed effects”
  rows show which model absorbs which.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
  models with a Gaussian, Gamma or quasi family no longer fail, and
  their t tests are read as fixest reports them. fixest titles follow
  the link (“Probit regression (fixed effects)”) and no longer show R’s
  family code (“Quasipoisson”).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html)
  Poisson, logit and Gaussian models no longer fail with “subscript out
  of bounds”. They are read as the maximum-likelihood fits they are,
  with fixest’s z tests and a title that names their family.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  fixest models tested with t
  ([`feols()`](https://lrberge.github.io/fixest/reference/feols.html),
  and [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
  with a family whose dispersion is estimated: Gaussian, Gamma, inverse
  Gaussian or quasi) take the degrees of freedom of fixest’s own
  p-values for their confidence intervals, as
  [`confint()`](https://rdrr.io/r/stats/confint.html) does, and for
  their AME. Under clustered standard errors the intervals used the
  residual degrees of freedom and the AME the normal distribution, so
  both were too narrow and could disagree with the p-value.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of a fixest model sits on the row of its coefficient, as for
  [`lm()`](https://rdrr.io/r/stats/lm.html): on each level of a factor
  or logical, on the coefficient of a transformed variable (`log(x)`,
  `factor(x)`), on the endogenous regressor of an IV
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model, also for a model fitted with `lean = TRUE` without fixed
  effects. Only one contrast per factor used to appear, on a row of its
  own. The AME of a factor in
  [`i()`](https://lrberge.github.io/fixest/reference/i.html) is
  contrasted with the reference
  [`i()`](https://lrberge.github.io/fixest/reference/i.html) gives its
  coefficients; with `i(x, ref = )` it used to be contrasted with the
  first level of `x`, a reference the table did not show. A level that
  [`i()`](https://lrberge.github.io/fixest/reference/i.html) leaves
  without a coefficient row, and a factor that
  [`i()`](https://lrberge.github.io/fixest/reference/i.html) enters only
  in an interaction, get no AME, with a warning; a coefficient that
  fixest drops for collinearity, and the response of an IV model with a
  transformed endogenous regressor, no longer show an AME of 0.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of a weighted fixest model with rows dropped for missing
  values is weighted. It used to be unweighted.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses an AME on a fixest GLM with fixed effects
  ([`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html),
  [`fepois()`](https://lrberge.github.io/fixest/reference/feglm.html),
  [`femlm()`](https://lrberge.github.io/fixest/reference/femlm.html),
  [`fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html),
  whatever the family), as it does for the other models that have none:
  marginaleffects, which computes it, cannot take into account the
  uncertainty of the fixed effects. It refuses it too for a
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model with fixed effects fitted with `lean = TRUE`, which
  marginaleffects cannot predict from, and says to re-estimate it with
  `lean = FALSE`. It used to warn and leave the column empty. Other
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  models and a GLM without fixed effects keep their AME. When several
  models of a table are refused, the error names each one with its
  reason.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses a fixest model with fixed effects only (`y ~ 1 | f`), which
  has no coefficient to show, with an error that names the model as the
  list names it, in a stacked table too. It used to fail with a base R
  error.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names a cluster on combined fixed effects as it was written
  (“Clustered (id^period)”) instead of fixest’s internal function.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an ordinal [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model
  shows its cut-points in the “Thresholds” block, as
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) does, instead
  of as coefficients that `exponentiate = TRUE` turned into odds ratios.
  Its AME are effects on the probability of each outcome category, as
  for [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) (“AME
  Poor”, “AME Fair”, …); they were effects on the cumulative
  probabilities P(Y \>= j), under a note that said otherwise.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model reports
  the McFadden and Nagelkerke R² and the residual deviance, with the
  values [`glm()`](https://rdrr.io/r/stats/glm.html) and
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) give the same
  model, so its default fit rows are theirs. They used to be dashed
  beside a [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) fit, and absent
  when asked for in `show_fit_stats`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  an [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model reports
  the AIC, BIC, log-likelihood and McFadden and Nagelkerke R² of its
  [`glm()`](https://rdrr.io/r/stats/glm.html) twin. Its AIC and
  log-likelihood were wrong for every family but the binomial, its BIC
  was missing and its R² were dashed. The BIC of an
  [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) model counts the
  events, as for
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) (it
  counted the subjects), and an
  [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) model reports the
  residual sum of squares of [`lm()`](https://rdrr.io/r/stats/lm.html)
  as its deviance (it was dashed).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of an [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) or
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model with an
  offset include the offset. They were computed at offset 0, because the
  [`predict()`](https://rdrr.io/r/stats/predict.html) of these models
  leaves the offset out. An
  [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) model no longer
  shows an AME of 0 for its offset.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under `vcov = "CR0"`, the AME of a binary
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), an
  [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) and an
  [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model take the
  cluster-robust standard errors of the coefficients. The
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) and
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) AME fell back to the
  model-based ones with a warning, and a
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) table failed.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the null model of the pseudo-R² of a
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) model
  keeps the offset, as for [`glm()`](https://rdrr.io/r/stats/glm.html)
  and [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), and keeps
  the thresholds of a `clm()` fitted with `threshold = "equidistant"` or
  `"symmetric"`. It left the offset out and had flexible thresholds.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of an [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html)
  model are computed on the data it was fitted to (with marginaleffects
  1.0.0 or later). A model fitted inside a function took its AME over a
  global object of the same name as its data, when there was one.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  with `p_adjust`, the note of an ordinal model counts only the
  coefficients that were adjusted (it counted the cut-points, and the
  scale effects of a `clm()`, which are never adjusted), and with the
  AME p-values shown (`"ame_p"`) it counts the tests the AME p-values
  were adjusted for: one per category and predictor for an ordinal or
  multinomial model. It gave the number of coefficients. When some
  models of the table have no test of a family (no AME, or an
  intercept-only model), the note names the models it counts, in a
  stacked table too.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under `decimal_mark = ","`, the cut-points listed in the note
  (`show_thresholds = FALSE`) are separated by semicolons, which cannot
  be read as decimal commas.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  no longer shows an AME row for a variable that enters the model only
  through [`offset()`](https://rdrr.io/r/stats/offset.html)
  (`offset(log(exposure))`, for example): an offset has no fitted
  effect. The row showed the slope of the offset variable, with an SE
  and a p-value.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with a formula `cluster` (`cluster = ~id`) uses the rows the fit kept
  after `subset` and the removal of missing values. A fit with `subset`,
  and a [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) fit
  that had dropped rows with missing values, failed on the length of the
  cluster.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  models with different outcomes whose column headers do not name them
  (models named in the list or by `model_labels`, or an outcome that
  several of them share) get an “Outcome” row, as in the table of fit
  statistics alone. The outcomes appeared nowhere.
  `outcome_labels = FALSE` removes the row. The console prints each
  outcome across the columns of its model, without widening the first of
  them. Under `layout = "stacked"`, the row opens each panel whose label
  does not name the outcome, by the same rule, and `outcome_labels`
  labels or removes it;
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
  applies the rule to tables built separately.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with one model shows the “Outcome” row that
  `outcome_labels = "<label>"` asks for. The label was ignored without a
  message.

- `table_regression(output = "excel")` writes a p-value that `p_bands`
  or `p_sigfig` shortens under the format its text shows (`.02`), and a
  number printed in scientific notation as the console’s text
  (`3.40e+07`). The sheet showed the p-value with the three decimals of
  its column (`.023`) and the number in full.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  with `output = "excel"` write the numbers as numbers under any
  `decimal_mark`, a French table and the Lancet style included: they
  show the decimal separator of the reader’s Excel, and the mark stays
  in the text cells (`<0,001`). The whole body was text.

- `table_regression(output = "excel")` widens the columns of a model
  whose name is wider than them, by equal parts, just enough to show it.
  The name was cut.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  keeps the “Outcome” row out of the decimal alignment of the flextable,
  Word, gt and tinytable outputs. The label ended with figure spaces (a
  space before a parenthesis became one), and the numbers of its column
  were padded to its width, off center. flextable, Word, tinytable
  (HTML, LaTeX, Typst) and Excel merge each label over the columns of
  its model, centered, where it widened the first of them. In Excel, a
  label wider than those columns widens them together. gt, which merges
  no cells of the body, sets the labels of models side by side in a row
  of the header, each over the columns of its model. A stacked gt table
  keeps each label in the first column of its model.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  in French: a table of models of several families words its title and
  the sentence that names the type of each model in French (“Modèle 1 :
  régression linéaire ; Modèle 2 : régression logistique.”), as the rest
  of its note. Both were in English. A type without a French name keeps
  them in English.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a multinomial model or a Heckman selection model beside other models
  names each row under the header of a term by its outcome category (or
  equation) alone: “Upper secondary” under “age:”, where the row read
  “Upper secondary: age”. A factor level keeps its category (“Upper
  secondary: Male”).
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` keep the prefixed terms.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives
  the category in `level`, and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  reaches these rows by it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md):
  the note of the outputs that print the bounds of an interval in
  columns headed “LL” and “UL” (tinytable, gt, flextable, Word, Excel
  and the clipboard) defines them. The console, which prints the
  interval in one cell, and the data frames keep their note.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  shows the AIC and the effective number of parameters of a
  [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) fit
  outside the gaussian family when the survey package is not attached.
  Both rows were missing.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  show a declared level that `levels_keep` names when it has no
  observation, with a count of 0.
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  dropped it silently from a vector (the variable, with a warning, when
  it was the only level kept) and refused it in a named list;
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  refused it in both forms
  ([\#12](https://github.com/amaltawfik/spicy/issues/12)).

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  no longer merge the empty header cells of their Word and flextable
  outputs into one cell.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AIC and BIC of a fixest model are those of its
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) twin. A
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model counts its residual variance, a Gaussian, Gamma or
  inverse-Gaussian
  [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html) its
  dispersion and a
  [`fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html)
  its theta, which fixest’s own
  [`AIC()`](https://rdrr.io/r/stats/AIC.html) leaves out. With
  `nested = TRUE`, the likelihood-ratio test of two
  [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
  models is the test [`anova()`](https://rdrr.io/r/stats/anova.html)
  gives their [`glm()`](https://rdrr.io/r/stats/glm.html) twins, for a
  quasi-Poisson or quasi-binomial pair too.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  with `nested = TRUE`, the AICc row of a model without an AICc of its
  own (fixest, Cox, ordinal and other likelihood models) showed the
  change of AICc. It shows the AICc, and the change of AICc counts the
  parameters the AIC counts (it counted one too many for a
  [`glm()`](https://rdrr.io/r/stats/glm.html) without a dispersion).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with `nested = TRUE` compares Cox models by their observations and by
  their events, and its refusal says which count differs. A
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model beside
  its [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) twin on the
  same rows was refused, and two models that differed by their censored
  rows only reached [`anova()`](https://rdrr.io/r/stats/anova.html),
  which refused them in its own words.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `labels` keyed by the term of an interaction (`"age:wc"`) labels its
  row (`"age:wcyes"`) when the term has one row. A term with several
  rows warns and lists them, in a stacked table too.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `p_adjust` leaves out of the family the intercepts of a multinomial
  model and of a
  [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model, as it does other intercepts, and `show_intercept = FALSE`,
  `keep` and `drop` treat the intercepts of a
  [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model as they do the intercept of other models.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `vcov = "CR1"` for `survreg`, `gam`, `polr`, `clm`, `betareg`,
  `mlogit`, `multinom`, `zeroinfl` and `hurdle` models counts only the
  clusters present in the data. Unused levels of a factor `cluster`
  counted as clusters, which made the standard errors slightly too
  small.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `vcov = "CR0"` or `"CR1"` with a single cluster is an error for every
  class. The score of that one cluster is the score of the whole sample,
  so glmmTMB standard errors came out near 0 and the other likelihood
  classes failed with “non-conformable arrays”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the note of a
  [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) zero part
  with `zero.dist = "poisson"`, `"negbin"` or `"geometric"` names the
  distribution (“right-censored negative binomial”) instead of pscl’s
  code.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with `show_columns = "p"` no longer prints a negative fit statistic (a
  ΔAIC, a negative AIC) as `<.001`, or an R² without its leading zero,
  in gt, tinytable, flextable, Word, Excel, the clipboard and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md);
  `output = "excel"` writes a p (change) below the display floor as
  `<.001`, as the other outputs do.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the note on skipped variance-component SE and CI of large mixed models
  names the threshold instead of the internal option (“… not computed
  for n above 1000”).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the Word table (`output = "flextable"`) now uses a fixed layout with
  the column widths flextable computes, as the other table functions do,
  so that LibreOffice places the “95% CI” spanner over its two columns.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a `reference_label` that opens on `,`, `;` or `:` attaches to the
  level without a space, so `reference_label = ", ref."` gives
  `T0 (2018), ref.` instead of `T0 (2018) (ref.)`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gives a clear error for a model fitted with
  [`rms::lrm.fit()`](https://rdrr.io/pkg/rms/man/lrm.fit.html), which
  has no formula, and suggests refitting with
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html). It used to fail
  with “invalid formula”. It refuses an
  [`rms::psm()`](https://rdrr.io/pkg/rms/man/psm.html) model the same
  way, pointing to
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
  which it supports.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `labels` renames the intercept of an rms model, `"(Intercept)"`, and a
  name of `labels` or `note_labels` that matches nothing in the table
  warns with the list of the table’s terms.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the σ̂ of a [`glm()`](https://rdrr.io/r/stats/glm.html) is the square
  root of the dispersion, so a Gaussian glm shows the same residual
  standard deviation as [`lm()`](https://rdrr.io/r/stats/lm.html). It
  showed the dispersion itself (σ²).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a Gaussian [`glm()`](https://rdrr.io/r/stats/glm.html) with the
  identity link is titled “Linear regression”, as
  [`lm()`](https://rdrr.io/r/stats/lm.html) is, and one with another
  link “Gaussian regression” instead of “Regression”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  σ̂ is a residual scale only. It is blank for negative-binomial models
  whose theta has its own row (it showed 1 for
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`lme4::glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html) and
  mgcv’s [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html)) and for
  mgcv’s other extended families that fix the scale at 1, such as
  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html),
  [`scat()`](https://rdrr.io/pkg/mgcv/man/scat.html),
  [`ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) and
  [`ocat()`](https://rdrr.io/pkg/mgcv/man/ocat.html) (it showed 1);
  [`tw()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html) keeps the square
  root of its estimated scale. glmmTMB models no longer show their
  family’s dispersion parameter under it. For fixest GLMs it is the
  square root of the dispersion, as for
  [`glm()`](https://rdrr.io/r/stats/glm.html), instead of fixest’s
  [`sigma()`](https://rdrr.io/r/stats/sigma.html), the square root of
  the deviance over the residual degrees of freedom. A stratified
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  model, which has one scale per stratum, leaves it blank instead of
  showing the first stratum’s scale.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the τ of a quantile-regression title and note follows the table’s
  decimal mark, so `decimal_mark = ","` writes “τ = 0,50”, and keeps the
  decimals it needs, up to four (“τ = 0.975” instead of “τ = 0.97”); two
  models whose τ round to the same two decimals (0.12 and 0.125) are no
  longer reported as one model type.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses an ordinal
  [`rstanarm::stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html)
  model with a clear error, and brms models with an ordinal
  (`cumulative`, `sratio`, `cratio`, `acat`), `categorical`,
  `multinomial` or compositional (`dirichlet`, `dirichlet2`,
  `logistic_normal`) family. Their cut-points, or the coefficients of
  every category in one column, were shown as plain coefficients (as
  odds ratios under `exponentiate = TRUE`), next to a Bayesian R² that
  brms flags as invalid for these families, and
  [`stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html)
  failed on its default fit statistics.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  gt tables now rule off the “Thresholds”, “Random effects” and
  component blocks, as the console, tinytable, flextable and Excel
  already did.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the console no longer draws the rule of a total above a row whose
  label contains the word “Total”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  in the console, a model label wider than its columns widens them when
  the table still fits the console, instead of being cut (“Mode…” over a
  single column). A label that would not fit is still cut, with its
  ellipsis, and the table splits into panels as before.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a `keep`, `drop`, `show_intercept = FALSE` or
  `show_thresholds = FALSE` that leaves no coefficient row now stops
  with `spicy_empty_table`, naming the model and the setting, instead of
  returning a table with a header only.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a multinomial model placed beside other models now keeps its
  intercepts under `keep` or `drop` and hides them under
  `show_intercept = FALSE`, as the other models do. `keep` dropped them
  and `show_intercept = FALSE` kept them.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) now marks
  them in `is_intercept`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  a table of AME columns alone no longer shows an empty intercept row.
  The row shows when a displayed column has a value for it.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` keep it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  under `exponentiate = TRUE`, the note says that the coefficients are
  exponentiated only when the table shows their estimate, standard error
  or interval.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the standard-error note writes each model’s label in lower case after
  the model’s name (“Model 1: robust (HC1)”), as the other sentences of
  the note do. A label that opens with an acronym or a name keeps its
  capital (“HC1”, “Newey-West (L=1)”).

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  titles name the family as
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  does (“inverse-Gaussian” instead of “Inverse.gaussian”) and a Cox
  model “Cox proportional hazards regression”, as the other tables do.

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  accepts `show_fit_stats = "pseudo_r2_tjur"` on a logistic screen with
  `multivariable = FALSE`, which it refused, and no longer warns about
  object lengths when the multivariable model is shown.

- The AME column needs marginaleffects 0.29.0 or later.

- The console of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and of a one-way
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  prints “95% CI” over the bounds “LL” and “UL”, as the rich outputs do.
  Column names do not change.

- [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
  keep the statistic under the group when `top` and `show_n = FALSE`
  leave one column per group, in the console and in every rich output.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the AME of a `glmmTMB` binomial or beta-binomial model with a
  [`cbind()`](https://rdrr.io/r/base/cbind.html) response is weighted by
  the trials whatever the glmmTMB version. Before glmmTMB 1.1.15 it was
  unweighted.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gives every reason when it refuses the AME of fixest fits: a lean
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  with fixed effects beside a GLM with fixed effects names both, and a
  lean GLM with fixed effects is no longer told to re-estimate with
  `lean = FALSE`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  no longer prints the line “Random effect variances not available” in
  the console when it computes the R2 of a singular mixed model.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  explains why the percentage of the `(Missing)` row of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  is empty under `percent_base = "valid"`, and points to its count.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md):
  the range of design degrees of freedom in the note is written
  “(7–14)”.

- [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md):
  the group test of a subset of a calibrated or post-stratified design
  no longer passes on the warning of
  [`summary.glm()`](https://rdrr.io/r/stats/summary.glm.html) that
  observations of zero weight were left out of the dispersion. The test
  does not use that dispersion.

- A group label with wide characters or decomposed accents no longer
  shifts the labels that follow it in the console of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

- `table_categorical(assoc_ci = TRUE)` prints the interval of the
  association measure in the measure’s cell, `.52 [.21, .74]` under
  `V [95% CI]`, as the rendered tables do. The data frame, Excel and the
  clipboard keep the bounds in columns of their own. The note defines LL
  and UL only in Excel and the clipboard, whose headers show them. The
  rendered tables defined them too.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
  when `by` has missing values, a variable with no observed value keeps
  its levels, with a dash in every group and in the “(Missing)” column,
  as when `by` has none. With `rescale = TRUE`, the call stopped on an
  error about the sum of the weights, and without it the table showed
  only a “(Missing)” row.

- `table_categorical(output = "excel")` writes the p-value, the
  association measure, its bounds and the SMD as numbers, like the
  counts and percentages. They were text.

## spicy 0.14.1

CRAN release: 2026-11-01

- Three tests compare their floating-point results with a tolerance, so
  that they pass under an alternative BLAS such as MKL. No change to the
  code.

## spicy 0.14.0

CRAN release: 2026-10-31

This release adds
[`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
for “check all that apply” questions and makes
[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
a codebook you can deliver, as an object, an Excel workbook, or a PDF.
The descriptive tables share one contract for labels, p-values, notes,
and machine outputs, and come out ready to publish: decked heads, the
minus sign in Typst and LaTeX, decimals per variable, and notes you can
replace, extend, or relabel. Some numbers change:
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
computes its percentages on the observed values and picks its test per
variable. The tables show column names unless `labels = TRUE`, and their
machine outputs take the `broom` names.

### Breaking changes

#### Percentages and counts

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  computes its percentages on the observed values: the `(Missing)` row
  shows its count and no percentage. `percent_base = "total"` gives back
  the percentages of 0.13.0.

- A variable never observed in a group of `by` shows a dash there, not
  missing values, and the group leaves its `Total` and test: “No data
  for X in G.”, or “No data for X.” without `by`
  ([\#11](https://github.com/amaltawfik/spicy/issues/11)).

#### Tests and effect sizes

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  defaults to `test = "auto"`: chi-squared when all expected counts are
  5 or more or weighted counts are not whole (with a warning), else
  Fisher’s exact test; `"chisq"` restores 0.13.0.

- `effect_size` takes `"eta2"`, `"epsilon2"`, `"cohens_d"`, and
  `"hedges_g"`, as `es_type` does; the old values (`"eta_sq"`, `"d"`, …)
  and `TRUE` or `FALSE` (use `"auto"`, `"none"`) are errors.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  rename `v_digits` to `effect_size_digits` (`v_digits` is a
  `spicy_defunct` error), and a style’s value now reaches the
  association measure and the SMD.

#### Labels and names

- The descriptive tables show column names by default: `labels = TRUE`
  or `options(spicy.var_labels = TRUE)` reads the `label` attribute. The
  regression tables print as before but refuse `labels = NULL`.

- A labeled `by` heads its groups with their value labels
  (`[1] Women n`, not `1 n`) in every table, as do the levels of a
  labeled `select` in
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md).

- The descriptive tables refuse a level read as their `(Missing)` row or
  `Total` margin, and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  a variable shown as “Overall”: rename it, or relabel the row with
  `options(spicy.labels)`.

- An unknown name in `labels`, `note_labels`, a named `digits`, or a
  `show_columns` list warns (class `spicy_unknown_name`) and is left
  out, where some tables refused it.

#### Machine outputs

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) of
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  reports `proportion`, between 0 and 1, with its interval on that scale
  and in table order (it gave the percentage); its `"long"` output was
  its wide frame.

- The long outputs,
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html), and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) take
  the `broom` names (see
  [`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md)):
  `test_type`, `statistic`, `df`, `df.residual`, and `p.value` (were
  `statistic_type`, `chi2`, `df1`, `df2`, `p`).

- The effect size is `es_type`, `es_value`, `es_ci_lower`, and
  `es_ci_upper` (were `effect_size_type`, `effect_size`, `assoc_*`,
  `ci_lower`, `ci_upper`), and the SMD `smd_value` (`smd`).

- The sizes are `nobs`, `weighted_nobs`, and `weighted_n` (were
  `n_total`, `n_obs`, or `n`, `weighted.nobs`, `weighted.n`), and the
  fit `r.squared` and `adj.r.squared` (`r2`, `adj_r2`).

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) gives a
  mean or coefficient, its standard error, and its interval as
  `estimate`, `std.error`, `conf.low`, and `conf.high`; the long outputs
  keep `mean`, `se`, `ci_lower`, and `ci_upper`.

- `variable` holds the column name and `label` the label;
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) called
  `variable` `outcome` in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md).

- `output = "data.frame"` and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) give
  the printed table with its numbers: the keys (`variable`, `label`,
  `level`, `group`, `.row_role`), then the columns as printed
  (`95% CI LL`).

- That frame splits a cell of several numbers (`q1`, `q3`). It was the
  long frame in
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  its twin, and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  text in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  and levels in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  had no `label` column and gave the label in `outcome` and in the
  `variable` of `"long"`; the `Chi2` of its old data frame is the
  `statistic` of `"long"`.

- The long outputs of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  keep the effect-size and SMD columns, `NA`, when not requested;
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  drops its always-`NA` SMD columns.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  lists the variables in the order of `select` and gives each measure in
  `es_type` (`"phi"`, `"cramer_v"`);
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) keeps the
  `Total` margin (filter on `total`).

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  names `by` in the attributes `group_var` and `group_label`; a *t*,
  *z*, or chi-squared has its own `df` and an empty `df.residual`, and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) gives
  the test the table shows.

- Every table carries its whole note in `attr(x, "note")`, on the
  printed object and on the frames of `output = "data.frame"` and
  `"long"`; the `missing_note` attribute is now `note`.

- [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  reads contract version 4 and refuses a view built by an older spicy;
  the `format_spec` of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  says `effect_size_digits` (was `v_digits`).

#### Headers and columns

- The continuous tables name the median `Mdn` in headers and data frames
  (`Mdn [Q1, Q3]`, `Mdn 95% CI LL`; was `Med`), and print `Median` and
  `Mean` under `jama` and `lancet`: a script indexing `Med` must change.

- In French, the effect size of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  is headed `Taille d'effet` (was `ES`, which now heads the standard
  errors of the regression tables).

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  with a categorical `by` sets `M` over the group labels and heads the
  difference `Δ` in every output, the note giving its order
  (`Δ = B − A.`), where it printed `Δ (B - A)`.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  heads one association measure with its symbol (V, φ, τb, γ), also in
  its data frame, and its bounds `95% CI LL` and `95% CI UL`; the
  `header_ci_*` keys of `spicy.labels` are gone.

#### Order of groups and levels

- The tables sort a character `by` in the C locale (capitals first,
  alike on every machine), put `FALSE` first in a logical `by`, and sort
  a numeric one ascending, where they took the order of appearance.

- A labeled `by` follows its value labels, or its codes when one is
  unlabeled.
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  sorted text in the machine’s locale, which chose its reference group.

- The levels in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and its survey twin, the groupings of
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  and the values of a character variable in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  follow the same order.

#### `inline()`

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  selects a group of `by` with `model` in every table,
  `inline(tbl, bmi, model = "Female")` (`column = "emmean"` for a mean
  of
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md));
  `level` is a `spicy_defunct` error there.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites a statistic of the variable (*p*, test, effect size, SMD)
  without `model` (the categorical tables also take a group), and in
  French picks an unnamed model by `"Modèle 1"`, not `"Model 1"`.

#### Notes

- Every table note is one paragraph, opening with the lead-in of the
  style (“Note.” by default): the data, the missing values, the tests,
  the definitions. The stars legend follows on its own line
  ([\#11](https://github.com/amaltawfik/spicy/issues/11)).

- The descriptive notes open with the sample size, unweighted (“N = 159:
  Women (n = 80), Men (n = 79).”), name the test behind the p-values
  (“P-values:”, was “Group comparison:”), and flag weighting.

- By default, a note ends with the definitions of the abbreviations of
  its headers and fit rows (“AIC = Akaike information criterion”),
  leaving M, SD, SE, B, OR, *p*, and the like undefined.

- The `jama` and `lancet` themes use no lead-in word: `jama` lists the
  abbreviations first (“Abbreviations: HR, hazard ratio.”), `lancet` at
  the end (“HR=hazard ratio.”), neither defining SD, SE, or CI.

- The missing values of `by` are listed with the others (“Missing values
  removed: score (3), sex (2).”), and each association measure of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  gets a sentence (“Phi: smoking.”).

#### Input checks

- The tables refuse, with one error, a `by`, weights, or cluster column
  in `select`, the outcome among `predictors`, and the covariates in
  `select`, which they crossed, dropped, or described as variables.

- A position in `select` counts every column, `by` included; a position
  naming such a column is refused, and
  [`everything()`](https://tidyselect.r-lib.org/reference/everything.html)
  and the other helpers skip it, as the survey twins skip the columns of
  the design.

- A column not in the data is an error (class `spicy_missing_column`)
  that names it and the close name it may be a typo of; a name in a
  character `exclude` was ignored.

- The tables refuse data with no rows, a `by` that no observation holds
  under `drop_na = TRUE`, a `select` with no column of the right type,
  and, in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  a `NaN` weight.

- The tables refuse a fractional `digits` or `boot_n`, `p_digits = 0`,
  an output path not ending in `.xlsx` or `.docx` or in no existing
  directory, and unknown `...` arguments of
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md).

#### Regression tables

- `table_regression(nested = TRUE)` with a robust or cluster-robust
  `vcov` tests each added block with a Wald test on that matrix, so the
  change statistics differ; the classical tests are unchanged.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses a robust `vcov` for the extended `mgcv` families other than
  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html)
  ([`tw()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html),
  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html), …), whose score
  is not the GLM score.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  refuses a cluster-robust type a class does not compute: all but
  `"CR1"` for `survreg`, `gam`, `polr`, and the like, all but `"CR0"`
  for `coxph` and `rms`. The note says `CR1`, not `CL`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  return the file path, invisibly, with `output = "excel"` or `"word"`,
  and name an interval column with a point whatever `decimal_mark`
  (`97.5% CI LL`).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  words its `p_adjust` note for the reader (within each model), opens a
  Bayesian interval note with the model’s label, and prints a `note`
  string after the lead-in, above the stars legend.

#### Codebook and data

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  returns a `spicy_codebook` object, printed as the list of variables,
  instead of opening a `DT` widget; `output` writes the file, and
  `filename` and `include_na` are defunct.

- In
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md),
  `values` is a number of categories (default 100), an explicit `NA`
  level of a factor counts as missing, and `difftime` columns no longer
  list their values.

- `sochealth` gains a multiple-response question, five logical `info_*`
  items after `dentist_12m`: later columns move five places, and
  `table_categorical(sochealth)` tabulates 18 variables, not 13.

### New features

#### Multiple-response questions

- New
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  experimental, tabulates a “check all that apply” question: one row per
  item with its count and the percentage of respondents who chose it;
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites its cells
  ([\#10](https://github.com/amaltawfik/spicy/issues/10),
  [\#11](https://github.com/amaltawfik/spicy/issues/11)).

- [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  gives the percentages of respondents, of responses, or both
  (`percent`), a row for the base (“respondents who answered the
  question”) and one for those who chose no item.

- With `by`,
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  tests each item (Holm-adjusted by default) and runs a global test that
  allows for several answers per respondent, Rao-Scott corrected or
  bootstrapped.

#### Descriptive tables

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  and the survey twins gain `p_adjust`: the note adds “Adjusted for 3
  tests (Holm method).”, and the raw p-values stay as `p_unadjusted`.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  gains `p_value` ([\#9](https://github.com/amaltawfik/spicy/issues/9)):
  `FALSE` drops the test from every output but
  [`glance()`](https://generics.r-lib.org/reference/glance.html), which
  keeps its columns `NA`; with `assoc_measure = "none"` the table is
  purely descriptive.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  gains `percent = "row"`, whose percentages sum to 100 across the
  groups; under `by`, its note and that of its survey twin say which
  percentages they show.

- `table_categorical(total_row = TRUE)` closes each variable with a
  Total row, set apart by a thin rule, which under row percentages gives
  the base rate they are read against.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  gains `test = "fisher"` (Monte Carlo for large tables), and for 2x2
  tables `"midp"` (Fisher mid-p) and `"n1"` (Campbell’s N-1
  chi-squared); the long output gains `test_type`.

- In
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  `digits` takes a named vector: one value per variable for the numbers
  on its scale, the others at the default.

#### Labels, notes, and styles

- `labels` takes four forms in every table: `FALSE`, `TRUE`, a named
  vector (`c(bmi = "Body mass index")`), or the new
  [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md),
  which keeps the `label` attribute of the columns it does not name.

- Every table function takes `note`, whose string replaces the general
  note, and `note_add`, which adds sentences at its end; each keeps the
  title it prints in `attr(x, "title")`.

- Every table function gains `note_labels`, the label a variable takes
  in the title and the notes, so `labels` can keep a whole question in
  the rows: `note_labels = c(sex = "sex at birth")`.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `note_label`, the word opening a note (“Note.” by default,
  “Note:”, or `""`), and `abbreviations`, which abbreviations a note
  defines (the theme’s rule, `"all"`, or `"none"`).

#### Outputs and engines

- Typst and LaTeX output (LaTeX only for `gt`) and the PDF of
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  write a negative number with the minus sign (U+2212);
  `spicy_style(minus_sign = "ascii")` keeps the hyphen.

- The long output and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) mark added
  rows by keys (`.row_role`, `.group_role`, `total`),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) of a table
  taking `by` always has a `group` column, and every result inherits
  `spicy_table`.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  gains `weighted_n`, `median`, `q1`, and `q3`, and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  gains `smd_type` and `smd_value`.

#### Regression tables

- With `labels = TRUE`, the regression tables name the outcome, numeric
  terms, and factor headers by their `label` (“Linear regression: Body
  mass index”); levels and interactions keep their names.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports cumulative-link mixed models,
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) fits
  and
  [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
  fits of the ordinal family, with their thresholds and random effects.

- `table_regression(vcov = "CR0")` gives cluster-robust standard errors
  for `glmmTMB()` fits (`glmmTMB` \>= 1.1.15), clustered by default on
  the top grouping factor of the random effects.

#### Codebook

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  builds a codebook in three parts (`header`, `variables`, `values`),
  which `output` writes to Excel, Typst source, or a PDF (cover,
  variable sheets, index) through the Typst that Quarto bundles.

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains `subtitle`, `authors`, `notes` (with italics, bold, code, and
  links), `source`, `range`, `decimal_mark`, and PDF settings (`font`,
  `font_size`, `colors`, `paper`, …).

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  documents declared missing values (rows in `values`, a summary,
  `declared_codes`) and names each type in plain words, in English or
  French (categorical nominal, numeric, date, …).

#### French output

- Under `options(spicy.language = "fr")`, the regression and continuous
  tables write French headers (`ES`, `IC à 95 %` over `LI` and `LS`,
  `R² ajusté`, `Modèle 1`); column names stay English.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  writes `(réf.)` in French (`reference_label` defaults to the label of
  the language) and translates the reference footer; a label you supply
  is printed as typed.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  writes in French the standard-error line of every model class
  ([\#7](https://github.com/amaltawfik/spicy/issues/7)), the p-value
  line, the notes on adjustment, exponentiation, and standardization,
  and the Bayesian and GEE notes.

- In French,
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  translates its random-effects test and nested models
  (`modèles emboîtés`),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  its title, and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  write `ajusté sur`.

### Minor improvements and bug fixes

#### All tables

- The table functions warn (class `spicy_ignored_arg`) when a typed
  argument has no effect, such as `excel_path` without
  `output = "excel"` or `adjustment` without covariates.

- Errors name the function called, not a helper, word each argument
  check one way, and carry the classes listed in
  [`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md);
  a named `digits` where one number is expected is refused, with a hint.

- A column name given to a table function, or to the `select` of
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md),
  means that column even when an object of that name exists in the
  calling environment.

- The notes name a variable as the rows and title do (not by its column
  name), join a list with semicolons when a label holds a comma, and no
  longer double a label’s own “?” (“Do you smoke?.”).

- Labels that state a subtraction take the minus sign (Q3 − Q1, the SMD
  direction), a range in a note an en dash (12–30), the singular-fit
  note ±1, and Cramér’s V its accent in English.

- The console no longer draws a rule above a row whose label holds
  “Total” (“Total score”), and the Excel files leave an empty cell empty
  rather than holding an empty text.

#### Rendering

- The lead-in of a note is in italics in every output, and LaTeX output
  keeps the Greek letters and decimal alignment under all three engines,
  with Cohen’s f² in math.

- LaTeX output of `tinytable` compiles when a note holds `%` or `_`,
  centers each spanner over its columns, and scales a table wider than
  the text block down to it, note included.

- `output = "gt"` sets the title at the size of the table text (the
  descriptive tables used 125%), flush left in LaTeX, where a one-column
  header has no rule and a wide table is scaled down.

- Typst output prints the note as text (a URL or the stars legend broke
  it), keeps words whole (“Fe-male”), aligns wrapped level labels, and
  widens or spans columns under long labels
  ([\#11](https://github.com/amaltawfik/spicy/issues/11)).

#### `inline()`

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  gives one message for a column the table does not carry (“No column
  with token”p” in this table.”), and says how to select a group with
  `model` when a variable has no levels.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  matches a label exactly before it reads a fit statistic (a term “N”
  cited the number of observations), and refuses a `variable` that
  matches two rows, with an address for each.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites the `partial_chi2` of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  and refuses a
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  row of means without `column`, giving the address of a mean.

#### Categorical tables

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  titles a grouped table with the label of `by` (“Categorical table by
  Sex”), no longer fails when two variables share a label, and shows a
  column named twice in `select` once.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  reads a list in `levels_keep` per variable (`list(smoking = "Yes")`),
  as its survey twin does, and its
  [`glance()`](https://generics.r-lib.org/reference/glance.html) leaves
  the association interval `NA` unless `assoc_ci = TRUE`.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and its survey twin show a dash, not a blank, in the test and
  association cells of a variable they cannot compare, and name no
  association measure for it in the note.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  reports the rows a missing weight removed in its note, where it warned
  up to three times; it and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  no longer warn about `options(spicy.rescale)`.

- `table_categorical(output = "gt")` shows the note on the association
  measure and the SMD and gives each spanner its own id;
  `output = "excel"` draws the rule between variable blocks.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gives a percentage of 0 or 100 the exact binomial interval on its
  unweighted count, whatever `ci_method`, and says so, where it printed
  a zero-width interval or a dash.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  without `select` tabulates only categorical columns; its note counts a
  declared missing value once and no longer says it removed what its
  `(Missing)` row shows.

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  names its test only when one ran, in the note and
  [`glance()`](https://generics.r-lib.org/reference/glance.html), whose
  `nobs` counts the whole sample under `include_total = FALSE`; its note
  spells “chi-squared”.

- With `labels = TRUE`, the survey twins keep their labels when rows
  with a missing `by` are dropped, and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  heads the bounds of a proportion `95% CI LL` and `95% CI UL`.

#### Continuous tables

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  show a dash in a comparison cell they cannot compute; a blank cell
  only means one that does not apply.

- These tables draw no inference on a constant variable, nor a
  parametric one on groups each constant: the test, *p*, and effect size
  show a dash and warn (`spicy_undefined_stat`), not p = 1.000 or noise.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  no longer warns when `drop_na = TRUE` removes rows with a missing
  `by`, which the note counts; an effect size printed with its interval
  is headed `ES [95% CI]`.

- With `ci = FALSE`,
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  its survey twin, and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  render one header row, as do
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  without intervals and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  without `by`.

- With `p_value = FALSE`, `output = "long"` keeps no test column in
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  the survey twins, and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  (default `NULL`);
  [`glance()`](https://generics.r-lib.org/reference/glance.html) keeps
  them `NA`.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  fits no model to an outcome with no variance and shows a dash for what
  an exact fit leaves undefined, and no longer stops when a level of
  `by` has no complete observation.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  lists its covariates by label, keeps its note in
  [`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html), leaves
  out the contrast column under `contrast = "none"`, and accepts a
  bootstrap of 10 replicates.

- [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  compares a numeric `by` as groups (it tested a slope), compares an
  ordered `by` of two levels, gives each comparison its own degrees of
  freedom, and warns about `drop_na`.

- The note of
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  names its marginal row as relabeled, no longer names a test that
  failed, and says each block compares the outcome “without controlling
  for the other variables”.

#### Regression tables

- `table_regression(nested = TRUE)` divides the deviance difference by
  the dispersion for [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), and
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) fits that
  estimate one, and keeps the `mgcv` test when df round under one
  ([\#6](https://github.com/amaltawfik/spicy/issues/6)).

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  computes the cluster-robust standard errors of
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) fits itself:
  only a [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) with a
  canonical link and a fixed dispersion had them right.

- With a cluster-robust `vcov`,
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  uses that matrix for the joint tests (`partial_chi2`) and the
  standardized coefficients of `lmer` and `lme` fits, which were
  model-based.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  handles [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) fits with
  a Gamma, inverse-Gaussian, or non-identity gaussian family, and no
  longer fails on them or on
  [`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html) fits once
  `merDeriv` is loaded.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  titles a [`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html)
  fit “Negative-binomial mixed-effects regression”, gives the null theta
  two decimals, and calls a non-identity gaussian null “gaussian
  regression”.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  calls the `partial_chi2` of mixed fits a Wald test, labels the `mgcv`
  standard errors “Bayesian (mgcv posterior covariance)”, and words
  those of [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) as
  those of a glm.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  names the link of a non-logit zero part, speaks of the interval in the
  exponentiation note only when shown, writes the cloglog formula in
  math signs, and names the classes it supports.

#### Other functions

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  sets `<` apart in its note (`p < .001`), heads its corner `Valeurs` in
  French, and refuses a string where a column is expected
  (`cross_tab(df, "sex", smoking)` tabulated “sex”).

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  writes a large declared missing code as it is (`100000`, not `1e+05`),
  and
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  and
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  keep only the selected columns of an `sf` object.

## spicy 0.13.0

CRAN release: 2026-10-01

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
now covers more than thirty model classes and gains a univariable
screen, the summary tables get survey-design twins, six journal styles
and a French output arrive, and declared missing values are honored
package-wide. The walk-throughs live as articles at
<https://amaltawfik.github.io/spicy/>.

### Breaking changes

- Declared missing values (`na_values`, `na_range`, tagged NAs) now
  count as missing in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md),
  the `table_*()` family, the row-wise helpers, and
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  /
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md),
  so numbers change for labelled survey data. The tables disclose the
  exclusion in a note. `user_na = FALSE` restores the previous behavior.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md),
  [`vl()`](https://amaltawfik.github.io/spicy/reference/varlist.md), and
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  use one missing definition for `N_distinct`, `N_valid`, and `NAs` on
  labelled data.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  counts observations at an explicit `NA` factor level as a regular row
  or column.
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  excludes them from `n_valid` and the valid percent.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  replace `styled` with `output`. `styled = FALSE` becomes
  `output = "data.frame"`, and `styled` now errors with the replacement.

- `cross_tab(output = "data.frame")` returns a plain `data.frame`
  without metadata attributes. Read them from the default object, for
  example `attr(cross_tab(...), "p_value")`.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  defaults to `rescale = FALSE`, matching
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md).
  Use `rescale = TRUE` for the previous behavior.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  no longer print when their result is assigned.
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) drops
  its unused `...`, so unknown arguments error.

- `options(OutDec)` no longer changes spicy’s output. Every number
  follows `decimal_mark` alone, or the style or language in force.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  defaults to `drop_na = FALSE`, showing missing values as a
  `"(Missing)"` level. Its `labels` must be a named vector, and
  `p_digits` below 1 errors.

- `table_categorical(output = "long")` names the association column
  `effect_size` and adds `effect_size_type`. Replace
  `out[["Cramer's V"]]` with `out$effect_size`.

- `table_categorical(output = "flextable")` no longer writes a `.docx`
  when `word_path` is supplied. Use
  [`flextable::save_as_docx()`](https://davidgohel.github.io/flextable/reference/save_as_docx.html).

- `table_continuous_lm(output = "data.frame")` names the effect-size
  interval bounds `es_ci_lower` / `es_ci_upper`, like the `"long"`
  output.

- `standardized = "smart"` scales continuous inputs by 2 SD and leaves
  binary inputs unscaled. The rule was applied inverted since 0.12.0, so
  those betas change.

- `table_regression(exponentiate = TRUE)` errors on links whose
  exponentiated coefficient is not a ratio (probit, cauchit, inverse,
  sqrt).

- `keep` / `drop` no longer match the intercept row. `show_intercept`
  alone controls it.

- `align = "auto"` is removed. Use `"decimal"` (the default),
  `"center"`, or `"right"`.

- The `show_fit_stats` information criteria are lowercase tokens
  (`"aic"`, `"aicc"`, `"bic"`). `show_fit_stats = character(0)` errors.
  Use `FALSE` to suppress the block.

- With several models, `show_columns = "all_b"` / `"all_ame"` drop the
  CI columns. Request atomic tokens to keep them.

- A robust `vcov` that cannot be computed is now an error, and a
  `cluster` containing `NA` is refused. It used to warn and label the
  classical variance robust.

- `Weighted n` and
  [`glance()`](https://generics.r-lib.org/reference/glance.html)’s
  `weighted_nobs` are `NA` for an unweighted
  [`glm()`](https://rdrr.io/r/stats/glm.html). They used to repeat `n`.

- [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  describes each row in the body itself (`body$.row_role`,
  `body$.indent`, `cell_status`). The 0.12.0 row-index vectors are
  removed, `version` is `3`, and a view built by an older spicy is
  refused.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) labels AME
  rows `estimate_type = "ame"` (was `"AME"`).

- [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  warns and returns `NA` when the selection resolves to no usable
  column.
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md)
  and [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)
  with `min_valid = 0` return `NA` for rows with no valid values.

- [`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md)
  arguments use snake_case.
  [`build_ascii_table()`](https://amaltawfik.github.io/spicy/reference/build_ascii_table.md)
  is no longer exported. Use
  [`spicy_print_table()`](https://amaltawfik.github.io/spicy/reference/spicy_print_table.md).

- Association measures with `detail = TRUE` always include an `se`
  element. On degenerate tables,
  [`gamma_gk()`](https://amaltawfik.github.io/spicy/reference/gamma_gk.md),
  [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md),
  [`kendall_tau_c()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_c.md),
  and
  [`uncertainty_coef()`](https://amaltawfik.github.io/spicy/reference/uncertainty_coef.md)
  return `NA` with a classed warning instead of a spurious value.
  `conf_level` is validated everywhere.

- The package ships a single vignette, *Get started*. The walk-throughs
  live as articles on the package site, at the same URLs, and
  `vignette("<name>")` no longer finds them.

### New features

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports more than thirty model classes beyond `lm` / `glm`: mixed
  effects (`lmer`, `glmer`, `glmmTMB`, `lme`, `gls`), GEE, Bayesian
  ([`stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html),
  [`stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html),
  `brm()`), survival (`coxph`, `survreg`, `cph`, `flexsurvreg`), ordinal
  (`polr`, `clm`), multinomial (`multinom`, `mlogit`), two-part counts
  (`zeroinfl`, `hurdle`), `fixest`, `estimatr`, `ivreg`, `tobit`, `rq`,
  `rlm`, `glm.nb`, `nls`, `gam`, `betareg`, `selection`, `rms`, and the
  design-based `svyglm`, `svyolr`, and `svycoxph`.
  [`?table_regression_models`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  is the registry. A request a class cannot honor is refused with a
  classed error, never rendered as an empty column.

- Each family renders with its own conventions. Mixed models report
  their random effects as a block of rows with SE and CI, the ICC, and a
  boundary-correct test of the random part. Ordinal models report their
  thresholds. Two-part models report every component. `fixest` and
  `estimatr` fits disclose their absorbed fixed effects as a
  `Fixed effects:` block. Bayesian fits report posterior medians, MAD
  SD, and credible intervals, with no p-values and a sampler-diagnostics
  guard.

- New
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  summarize a `survey` design object, with every statistic computed by
  survey and the design degrees of freedom throughout. Design-based
  regressions ([`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html),
  [`svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html)) report
  both counts and name their variance estimator in the note.

- New
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  summarizes one continuous outcome across several categorical
  variables, one block per grouping, with the group comparison and an
  `Overall` row.

- New
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  builds univariable screening tables for `lm`, `glm`, and `coxph`
  outcomes, one fit per predictor merged beside the multivariable model,
  with a per-predictor `N` column.

- New
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  cites one table cell in Quarto or R Markdown text. The returned string
  is exactly the displayed cell, so a quoted number can never drift from
  the table.

- New `style` argument on the four table families, and
  `options(spicy.style = )` for a whole document: `"jama"`, `"nejm"`,
  `"lancet"`, `"annals"`, `"apa"`, and `"aer"`. A theme applies the
  rules its journal publishes, as defaults, so any argument you pass
  wins.
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  builds a style by hand or from a theme.

- `options(spicy.language = "fr")` prints table labels in French and
  brings French typography with it: a decimal comma and a leading zero
  on p-values (`0,003`). Machine outputs, column names, and messages
  stay in English. `options(spicy.labels = )` overrides one label at a
  time, and
  [`spicy_labels()`](https://amaltawfik.github.io/spicy/reference/spicy_labels.md)
  lists them.

- New `show_columns` families `"rmst"` and `"risk_diff"` for `coxph` and
  `survreg` fits: covariate-adjusted differences in restricted mean
  survival time and in cumulative incidence, by g-computation with
  bootstrap inference, in single tables and in the univariable screen.

- New `show_columns` token `"n_events"` shows event counts as `events/N`
  beside the estimates, for binomial outcomes and `coxph` fits.

- Heteroskedasticity- and cluster-robust `vcov` across the supported
  classes, with each class’s field-standard backend. `"CR1S"` reproduces
  Stata’s `regress, vce(cluster)` exactly. What no backend supports is
  refused, never approximated.

- `ci_method = "profile"` gives profile-likelihood CIs for `glm`,
  `polr`, and `clm`. `ci_method = "boot_percentile"` reports percentile
  CIs from the bootstrap replicates.

- `nested = TRUE` works across the new classes with the correct test for
  each, and refuses hierarchies that are not comparable.

- AME columns are available for many more classes, per outcome category
  for ordinal and multinomial models, and honor a robust `vcov`.
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
  gains `outcome_level` for those rows.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gain `smd = TRUE`, a standardized-mean-difference column, the balance
  diagnostic of a Table 1.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gains `weights` and `rescale`, under a documented convention that
  matches Stata’s `[aweight]` and
  [`survey::svyvar()`](https://rdrr.io/pkg/survey/man/surveysummary.html).
  Group tests are refused under weights.
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  is the tool for that.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gains `show_columns` with median tokens (`"med"`, `"q1"`, `"q3"`,
  `"iqr"`, `"med_iqr"`, `"med_ci"`), per variable via a named list. A
  variable shown as a median is tested as one.

- `select` is optional in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gains `drop_na = FALSE`.

- [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  reads the descriptive tables too, and carries everything the printed
  table shows, with a per-row identity (`.variable`, `.level`,
  `.row_role`) that survives stacking.

- Seven new articles on the package site: mixed-effects, GEE,
  multinomial, count and two-part, survival, ordinal regression tables,
  and categorical predictors.

### Minor improvements and bug fixes

The first eight fixes change numbers that 0.12.0 reported.

- [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md)
  reported wrong standard errors, confidence intervals, and p-values in
  every release from 0.6.0 through 0.12.0. Point estimates were correct.
  [`assoc_measures()`](https://amaltawfik.github.io/spicy/reference/assoc_measures.md)
  and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  were affected too.

- Binomial models fitted with a `cbind(successes, failures)` response
  were refitted with squared weights by every internal refit. Bootstrap
  and jackknife inference, the default McFadden and Nagelkerke R², and
  `standardized = "refit"` were wrong for them. Fits with a 0/1, factor,
  or proportion-plus-weights response were never affected.

- Average marginal effects use the fit’s prior weights, so AME values
  change for weighted fits.

- Partial effect sizes are true Type-II tests. In models with
  interactions, main effects no longer depend on the factor coding.

- `ci_method = "profile"` with a robust `vcov` defers to the `vcov` and
  warns.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  computes the ordinal association measures in declared level order
  under `drop_na = FALSE`.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  reports correct estimates when `by` is an ordered factor and correct
  `"balanced"` adjusted means with an ordered-factor covariate. It pins
  treatment contrasts, so `options(contrasts = )` no longer alters the
  results.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  computes weighted totals from the unrounded table.

- Under `decimal_mark = ","` every surface follows the mark. P-values
  keep their leading zero (`0,018`), and the star legend, the change
  statistics, and the association intervals read the comma.

- `nested = TRUE` no longer reports a negative chi-square with a p-value
  when the models are passed largest-first.

- [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md),
  [`phi()`](https://amaltawfik.github.io/spicy/reference/phi.md), and
  [`contingency_coef()`](https://amaltawfik.github.io/spicy/reference/contingency_coef.md)
  return `NA` with a classed warning on a zero margin, and
  `somers_d(direction = "symmetric")` returns `0` on equal concordant
  and discordant pairs.

- The `tau_c` measure is labeled `"Stuart's Tau-c"` everywhere.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) keeps
  its label footer when `NA`-weight rows are dropped, warns when
  distinct codes merge under one label, and sorts labelled variables by
  code under `sort = "name+"`.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  reports excluded missing values in the table note, accepts logical
  weights like
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md), and
  no longer swallows the warnings of its association measures.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  displays labelled columns as `"[code] label"` levels in every path,
  and keeps both the group and the margin when a `by` level is named
  `"Total"`. Its machine outputs carry full-precision values and the
  documented `Chi2` and `df` columns.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  resolve `by` data-first, like tidyselect. A `by` with no level to
  tabulate is refused.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  forms groups from a non-factor `by` in order of first appearance, and
  degrades per variable when a test fails on degenerate data.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  label an interval with its own coverage (`97.5% CI`, not `98% CI`).

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  discloses robust and resampling SEs in the note, treats a
  value-labelled `by` as categorical, and degrades cleanly on degenerate
  fits.

- `output = "gt"` tables keep their note when saved or printed
  non-interactively. gt and flextable outputs render in Quarto and R
  Markdown Word, PowerPoint, and PDF documents, where they silently
  disappeared. New `as_flextable()` returns the underlying flextable.

- `output = "gt"` escapes a `by` level or model name carrying a quote,
  an angle bracket, or a backslash.

- `stars = TRUE` marks the coefficients in every output, not just the
  console.

- A cell whose statistic applies but has no number shows the console’s
  en dash in every rich output, instead of a blank.

- A `table_categorical(by = )` table carries its association note to
  every output. The descriptive gt and tinytable outputs also draw the
  title and the rule between variable blocks.

- Factor levels are indented once, not twice, in the tinytable, Word,
  and Excel outputs.

- Tables without a confidence-interval column lose their empty header
  strip, multi-line notes keep one disclosure per line, and Typst output
  no longer forces a column gutter under grouped headers.

- Footer lines cite a model by its displayed label, not `Model 1`.

- `output = "excel"` writes the significance stars, blank cells instead
  of `#N/A`, honors `align`, and sizes its columns to the text.

- `output = "clipboard"` quotes cells that contain the delimiter, ships
  plain text instead of Excel formulas, and errors clearly on a system
  without a clipboard.

- Console layout survives `NA` cells, empty cells, and wide characters
  (CJK, emoji).

- `table_regression(m1, m2)` without
  [`list()`](https://rdrr.io/r/base/list.html) errors helpfully, and an
  `NA` or colliding model name no longer crashes the table.

- Factor rows follow [`levels()`](https://rdrr.io/r/base/levels.html)
  order instead of alphabetical, and factors fit with non-default
  contrasts (successive differences, sum-to-zero, Helmert) group under
  their parent variable.

- A factor level containing `:` (`"Part-time: 50-89%"`) stays inside its
  variable block. It used to be mistaken for an interaction term.

- The statistic column header follows each model’s reference
  distribution (`z` or `t`).

- Bootstrap, jackknife, and `standardized = "refit"` refits no longer
  leak the caller’s environment and work on
  [`factor()`](https://rdrr.io/r/base/factor.html) /
  [`log()`](https://rdrr.io/r/base/Log.html) /
  [`poly()`](https://rdrr.io/r/stats/poly.html) formulas.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  and
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  render `POSIXlt` columns and `difftime` units, and show an explicit
  `NA` factor level as `<NA>`.

- [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  resolves `select` and `exclude` through the same tidyselect path as
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md) /
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and errors clearly on an unusable `count` or `special`.

- The tabulating and summarizing functions reject
  [`bit64::integer64`](https://bit64.r-lib.org/reference/bit64-package.html)
  input with a classed error naming the fix.

- Error messages quote values the same way on every platform, and the
  enum arguments raise classed errors naming the valid values.

- [`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md)
  re-emits backend messages and warnings as real R conditions.

- An `estimatr` fit reports R² and adjusted R² by default like `lm`,
  discloses its absorbed fixed effects, and labels its model type after
  its `se_type`.

## spicy 0.12.0

CRAN release: 2026-05-19

### New features

- New
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  publication-ready coefficient summary for one or more fitted `lm` or
  `glm` models, side by side. APA Manual 7 formatting is the default.
  Highlights:

  - Robust variance: classical, HC, cluster-robust (CR) with
    Satterthwaite df, bootstrap, jackknife. Per-model `vcov` accepted
    for SE-comparison tables.
  - Standardization: `refit`, `posthoc`, `basic`, `smart`, `pseudo` (the
    last `glm` only).
  - Average marginal effects (AME) as separate columns; AME inference
    shares the coefficient’s variance estimator so B and AME are
    reported on the same inferential footing.
  - Partial effect sizes: f², η², ω² for `lm` (noncentral-F CIs);
    partial χ² for `glm`.
  - GLM response-scale reporting via `exponentiate = TRUE`, with
    family-appropriate labels (OR, IRR, HR, RR, MR, exp(B)) and optional
    profile-likelihood CIs (`ci_method = "profile"`).
  - Multiplicity correction via `p_adjust` (any
    [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
    method).
  - Hierarchical comparison via `nested = TRUE` (ΔR² / F-change for
    `lm`; LRT for `glm`).
  - Display controls: variable filtering, intercept and factor
    placement, reference-row styles, multi-model labels, stars, decimal
    mark, per-column digits.
  - Outputs: console, `data.frame`, long tibble, `gt`, `flextable`,
    `tinytable`, Excel, Word, clipboard.
    [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
    and
    [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
    methods supported.

  See
  [`?table_regression`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  and `vignette("table-regression")`.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  gains additive covariate adjustment via the new `covariates` argument.
  Two estimands for the per-group adjusted means: `"proportional"`
  (G-computation, default) and `"balanced"` (equal-weight synthetic
  grid). Under adjustment, `f²` and `ω²` become partial effect sizes;
  `d` and `g` raise an explanatory error. The auto-built footer
  documents the covariates and the estimand. See
  `vignette("table-continuous-lm")`.

- New exported
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  accessor returns a typed view of a
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  result for programmatic use: raw numerics, CI split into `LL` / `UL`
  columns, and a column-level format specification.

### Breaking changes

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  no longer silently truncates the export filename to 120 characters.
  Very long titles now surface a clear OS-level error. **Migration**:
  shorten the title or pass an explicit `filename =` argument.

### Bug fixes

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  no longer over-truncates a *p*-value in the interval
  `(10^-p_digits, 0.001)` when `p_digits >= 4`. Example: `p = 0.000108`
  now correctly prints as `".0001"` at `p_digits = 4` (was `"<.0001"`).
- `count_n(special = ...)` returns a length-`nrow(data)` zero vector
  when no usable column survives the list-column filter, matching the
  documented contract and the `count = ...` branch (was `numeric(0)`,
  which broke
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  pipelines).
- [`lambda_gk()`](https://amaltawfik.github.io/spicy/reference/lambda_gk.md)
  and
  [`goodman_kruskal_tau()`](https://amaltawfik.github.io/spicy/reference/goodman_kruskal_tau.md)
  emit `spicy_undefined_stat` and return a fully-`NA` result on rank-1
  contingency tables (constant predicted variable), matching the
  existing pattern in
  [`gamma_gk()`](https://amaltawfik.github.io/spicy/reference/gamma_gk.md),
  [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md),
  [`somers_d()`](https://amaltawfik.github.io/spicy/reference/somers_d.md),
  and
  [`yule_q()`](https://amaltawfik.github.io/spicy/reference/yule_q.md).
- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  no longer silently overwrites a user’s y-variable level named `"N"`,
  `"Total"` or `"Values"`. The conflicting reserved column is
  auto-renamed with a numbered suffix and a single
  `spicy_renamed_column` warning is emitted.
- [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
  on a `spicy_continuous_lm_table` keeps `df.residual` numeric, so
  Satterthwaite degrees of freedom from `vcov = "CR2"` / `"CR3"` are
  preserved verbatim instead of being truncated through
  [`as.integer()`](https://rdrr.io/r/base/integer.html).

### Minor improvements

- Console en-dash alignment: non-numeric placeholders (en-dash, “NA”)
  sit at the decimal-mark column instead of the integer- part column
  (APA Manual 7 §7.13). Integer cells in mixed- precision columns (`n`
  row alongside `R²`) keep their right- aligned placement.
- `R/` source is byte-pure ASCII
  ([`tools::showNonASCIIfile()`](https://rdrr.io/r/tools/showNonASCII.html)
  reports zero hits package-wide).
- [`openxlsx2::wb_add_border()`](https://janmarvin.github.io/openxlsx2/reference/wb_add_border.html)
  calls now pass `NULL` on unused sides, preventing the default `"thin"`
  from being applied to all four sides of a cell when only one rule is
  intended.

## spicy 0.11.0

CRAN release: 2026-05-04

### New features

#### `table_continuous_lm()`

- Cluster-robust SEs via `cluster` and four `vcov` choices
  (`"CR0"`–`"CR3"`), dispatched to `clubSandwich` with Satterthwaite df
  (`clubSandwich` in `Suggests`).
- `vcov = "bootstrap"` (nonparametric or cluster) and
  `vcov = "jackknife"` (leave-one-out / leave-one-cluster-out) variance
  estimators in pure base R, controlled by `boot_n`.
- Three new `effect_size` choices alongside `"f2"`: Cohen’s `"d"`,
  Hedges’ `"g"` (two-group only), Hays’ `"omega2"`. New `effect_size_ci`
  adds noncentral *t* / *F* CIs rendered inline as `0.18 [0.07, 0.30]`.
- `HC*` estimators delegate to
  [`sandwich::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html);
  rank-deficient fits return a clean rank-by-rank covariance.

#### Harmonization across the table family

- Shared reporting vocabulary (`decimal_mark`, `p_digits`, `align`,
  named-`labels`) now spans
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md),
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) and
  the three `table_*()` helpers, including APA-style p-value notation
  (`<.001` / `.045`, no leading zero).
- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)’s
  `assoc_measure` accepts a per-variable spec. When measures differ
  across rows the column collapses to `"Effect size"` and an APA-style
  `Note.` line documents the per-variable measure; `phi` on a non-2x2
  errors.
- All three `table_*()` functions gain
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
  [`tibble::as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html),
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
  methods (`broom` in `Suggests`).

### Quality and robustness

- **Classed conditions.** Errors and warnings now carry stable classes
  (`spicy_error` / `spicy_warning` plus 11 leaf classes documented in
  [`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md)),
  so downstream code can dispatch via
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) /
  [`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html)
  instead of matching message strings. `rlang (>= 1.1.0)` required.
- **Structured cli messages.** Multi-line errors and warnings (vcov
  fallbacks, bootstrap/jackknife failures, `padding` migration, `labels`
  length mismatch) render as cli bullets.
- **Locale-deterministic ordering.** Sorts in
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md),
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and `table_*()` use `method = "radix"`. Output is byte-stable across
  locales and platforms, matching Stata / SPSS guarantees.
- **Edge-case hardening.** A new length-guarded sort helper makes
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  /
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  /
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  / [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  survive zero-length or all-NA `Date` / `POSIXct` / `character` columns
  and factors with no observed levels.
- **Snapshot-locked rendering.** `tests/testthat/test-snapshots.R` pins
  the exact console output of every spicy print method, so any
  unintended formatting drift surfaces as a PR diff.
- **API stability contract.**
  [`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md)
  documents which exports are stable, stabilizing or internal. pkgdown
  reference groups exports via four `@family` tags.
- **Cross-software validation.** All 13 association measures agree with
  PSPP 2.0 (`CROSSTABS /STATISTICS=ALL`, 65 / 65 statistics on four
  datasets); Cohen’s *d* and Hedges’ *g* noncentral CIs are tested
  numerically against
  [`effectsize::cohens_d()`](https://easystats.github.io/effectsize/reference/cohens_d.html)
  /
  [`effectsize::hedges_g()`](https://easystats.github.io/effectsize/reference/cohens_d.html)
  (`tolerance = 1e-6`); point-estimate formulas and asymptotic standard
  errors follow `DescTools` (Signorell et al.).

### Improvements

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  warns when `correct = TRUE` is ignored on a non-2x2 sub-table, when
  `weights` contains `NA`, and notes statistics computed on a sub-table
  after empty rows / columns are pruned.
- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  validates `decimal_mark`, `p_digits` and `simulate_B` up front;
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  validates `decimal_mark` and tightens `digits` to a non-negative
  integer.
- A user category literally named `"N"` or `"Total"` is no longer
  mis-rendered as the totals row in
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md).
- `table_continuous_lm(output = "long")` returns `n`, `df1`, `df2` as
  integer columns; `predictor_label` preserved on the degenerate-model
  fallback path.
- [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md)
  / [`phi()`](https://amaltawfik.github.io/spicy/reference/phi.md) doc
  states the CI uses the Fisher z-transformation (point estimate and
  p-value identical to `DescTools` / SPSS).
- [`uncertainty_coef()`](https://amaltawfik.github.io/spicy/reference/uncertainty_coef.md)
  doc states entropy uses `0 log 0 = 0` (matching SPSS, PSPP, Stata,
  Cover & Thomas).

### Bug fixes

- [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md)
  raises actionable errors on duplicate or empty new column names; trims
  whitespace and preserves the input class.
- `table_continuous_lm(output = "data.frame")` names contrast CI columns
  from `ci_level` (was hardcoded to 95 %).
- The categorical-predictor global Wald *F* degrades to `NA` on a
  singular coefficient covariance submatrix.
- The degenerate-table branch of
  [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md),
  [`yule_q()`](https://amaltawfik.github.io/spicy/reference/yule_q.md),
  [`gamma_gk()`](https://amaltawfik.github.io/spicy/reference/gamma_gk.md),
  [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md)
  and
  [`somers_d()`](https://amaltawfik.github.io/spicy/reference/somers_d.md)
  respects `detail`: scalar `NA_real_` by default, fully shaped
  `spicy_assoc_detail` when `detail = TRUE`.
- [`uncertainty_coef()`](https://amaltawfik.github.io/spicy/reference/uncertainty_coef.md)
  returns a finite estimate (was `NaN`) when a marginal is zero.
- `somers_d(direction = "symmetric")` returns the harmonic mean of the
  two asymmetric values, matching SPSS / PSPP `CROSSTABS`.
- [`print.spicy_assoc_detail()`](https://amaltawfik.github.io/spicy/reference/print.spicy_assoc_detail.md)
  /
  [`print.spicy_assoc_table()`](https://amaltawfik.github.io/spicy/reference/print.spicy_assoc_table.md)
  use APA-strict `<.001` / `.045` notation, matching the rest of the
  package.
- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  /
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  honor `factor_levels = "all"` for `haven_labelled` columns:
  declared-but-unobserved labels appear in the `Values` summary.
- [`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md)
  rejects `row.names.as.col` vectors of length ≠ 1 and empty strings;
  accumulates all messages from
  [`clipr::write_clip()`](http://matthewlincoln.net/clipr/reference/write_clip.md)
  instead of overwriting.
- [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md) /
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)
  reject non-integer `min_valid >= 1` and `min_valid > ncol`; their
  `digits` requires a non-negative integer.

### Breaking changes

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  default to decimal-point alignment for numeric columns
  (`align = "decimal"`). Pass `align = "auto"` for the previous
  behavior.
- [`build_ascii_table()`](https://amaltawfik.github.io/spicy/reference/build_ascii_table.md)
  /
  [`spicy_print_table()`](https://amaltawfik.github.io/spicy/reference/spicy_print_table.md):
  `padding` switches from a string enum to a non-negative integer.
  Default `2L` (was `+5L`); printed tables are roughly 40 % narrower.
  **Migration**: `"compact" -> 0L`, `"normal" -> 2L`, `"wide" -> 4L`.
- `table_categorical(assoc_measure = "auto")` on a 2x2 table picks `phi`
  instead of `cramer_v`. Numeric value unchanged (\|phi\| = V on 2x2);
  only the column label changes.
- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) drops
  observations with `NA` weights (with a warning) instead of recoding
  them to zero. Aligns with
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md).
- `table_continuous_lm(output = "long")` returns `NA` in `es_type` /
  `es_value` when `effect_size = "none"` (was `"f2"`), and renames
  `sum_w` to `weighted_n`.

## spicy 0.10.0

CRAN release: 2026-04-27

### New features

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  now accepts tidyselect-style variable selectors through `...`,
  matching
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  and [`vl()`](https://amaltawfik.github.io/spicy/reference/varlist.md).

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains a `filename` argument for the base name of CSV, Excel, and PDF
  exports. When `NULL` (the default), the filename is derived from
  `title` and falls back to `"Codebook"` when needed. Filenames are
  sanitized to portable ASCII consistently across platforms.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now summarizes matrix and array columns by their dimensions, and
  counts valid, missing, and distinct observations by rows.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) gains
  a `factor_levels` argument that mirrors
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  and
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md).
  With `factor_levels = "all"`, declared-but-unobserved factor and
  labelled levels appear in the output with `n = 0`, matching SPSS
  `FREQUENCIES`; the default `"observed"` preserves the previous Stata
  `tab`-style behavior.

### Improvements

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now displays missing values as `<NA>` and `<NaN>` in the `Values`
  summary when `include_na = TRUE`, and quotes literal `"NA"`, `"NaN"`,
  and empty-string values so they cannot be confused with the missing
  markers.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now emits a column-named warning and marks the failing cell as
  `<error: ...>` when a column cannot be summarized, instead of silently
  writing `"Invalid or unsupported format"`. Remaining columns are
  unaffected.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  produces more precise Viewer titles for extraction, pipe, and literal
  `get("name")` expressions, while keeping ambiguous dynamic calls
  anonymous (`vl: <data>`).

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  now rejects partial-match names in `...` (e.g. `val = TRUE`,
  `tit = "x"`) that would otherwise be silently treated as tidyselect
  expressions, and surfaces
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  selection errors directly.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  resolves the `weights` argument via tidy-eval, so column references
  nested in compound expressions
  (e.g. `weights = if (use_w) col else NULL`) work as expected.
  Qualified expressions like `weights = df2$w` continue to take
  precedence over column lookup.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  validates `digits`, `sort`, `weights`, and the logical scalar
  arguments (`valid`, `cum`, `rescale`, `styled`) more strictly at the
  public boundary, with clearer error messages for non-finite values,
  `NA`, multi-element inputs, and non-numeric weight vectors.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  documents the interaction of `weights` containing `NA` with
  `rescale = TRUE` (Stata `pweight` semantics) and the dropping of
  unused factor / labelled levels (Stata `tab` semantics, with
  `code_book(factor_levels = "all")` as the schema-style alternative).

### Bug fixes

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now displays labelled values in the same prefixed-label order for
  compact and `values = TRUE` summaries; previously the compact summary
  used data order.

- `varlist(values = TRUE)` now deduplicates element types when
  summarizing list-columns. Previously `list(1L, 2L, "a")` produced
  `"List(3): character, integer, integer"`; now produces
  `"List(3): character, integer"`.

- `include_na = TRUE` now correctly appends `<NA>` markers for
  list-columns in both
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  modes; previously it had no effect on this column type.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now validates column names up front and gives clearer errors for
  missing, empty, `NA`, or duplicate names.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now errors clearly when tidyselect expressions try to rename columns;
  `...` is for selecting variables, not renaming.

- `freq(data, x, weights = NULL)` now correctly treats the explicit
  `NULL` as “no weighting” instead of emitting a misleading
  `"variable 'NULL' not found"` error. Parameterized patterns like
  `weights = if (use_w) wts else NULL` are now supported.

- [`print()`](https://rdrr.io/r/base/print.html) for `spicy_freq_table`
  no longer crashes when the `var_label` attribute is `NA_character_`,
  numeric, or multi-element; the `Label:` line is silently skipped for
  any value that is not a single non-empty string.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) no
  longer surfaces the name of the ignored `data` vector in the printed
  footer when both `data` and `x` are passed as vectors. The footer now
  consistently shows the analyzed vector’s name.

## spicy 0.9.0

CRAN release: 2026-04-20

### Breaking changes

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  now enables inferential output by default when `by` is supplied. With
  a grouping variable, the `p` column from `test` is shown automatically
  (previous default hid it). This aligns the two table helpers:
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  stays descriptive when `by` is absent, and reports the test *p*-value
  when `by` is supplied, matching
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)’s
  inferential default. To preserve the previous behavior, pass
  `p_value = FALSE` explicitly. `statistic` and `effect_size` remain
  `FALSE` by default and must still be enabled consciously.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now displays observed factor levels by default in `Values`, matching
  its role as a quick inspection of the current data. Use
  `factor_levels = "all"` to display unused factor levels as well, which
  was the previous default behavior and remains the default in
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md).

### Minor improvements

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains a `factor_levels` argument. It defaults to `"all"` so exported
  codebooks continue to document all declared factor levels, including
  unused levels; use `"observed"` to mirror
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  output.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  prints the `Freq.` column as integers regardless of `digits`, which
  continues to control percentage precision. This matches the convention
  of SPSS, Stata, and SAS `PROC FREQ` for weighted counts and keeps the
  two numeric concepts (discrete counts vs. continuous percentages)
  visually distinct.

- `freq(..., styled = FALSE)` now returns a genuinely plain `data.frame`
  with no `spicy_freq_table` rendering metadata clinging to it, so
  [`str()`](https://rdrr.io/r/utils/str.html),
  [`dput()`](https://rdrr.io/r/base/dput.html), and downstream
  programmatic use see only the tabulation columns. The metadata
  attributes (`digits`, `data_name`, `var_name`, `var_label`,
  `class_name`, `n_total`, `n_valid`, `weighted`, `rescaled`,
  `weight_var`) are now documented in `@return` and remain available on
  the invisibly returned `spicy_freq_table` object when `styled = TRUE`
  (the default).

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  documentation now clarifies why `p_value = TRUE` and `r2 = "r2"` are
  the defaults, and robust-variance fallback warnings are now more
  explicit when a model matrix is singular.

### Bug fixes

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  correctly resolves qualified weight expressions such as
  `weights = other$w` or `weights = other[["w"]]` even when the
  referenced column name also exists in `data`. Previously the bare-name
  fallback could silently pull the weight vector from the wrong data
  frame when column names collided.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) with
  `sort` and missing values now keeps the `NA` row at the end of the
  tabulation so the printed `Cum. Percent` and `Cum. Valid Percent`
  columns stay monotonic and match the Valid → Missing → Total display
  layout. Sorting previously could push the `NA` row between valid rows
  and make cumulative percentages appear to jump.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now preserves literal `"NA"` and empty-string values in the `Values`
  summary instead of removing them as if they were missing values.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now distinguishes actual `NA` values from `NaN` in the `Values`
  summary when `include_na = TRUE`.

- `varlist(values = TRUE)` now preserves factor level order in the
  `Values` summary, matching the default compact factor display.

- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  now validates `values`, `tbl`, and `include_na` up front and gives a
  clear error when one of them is not `TRUE` or `FALSE`.

## spicy 0.8.0

CRAN release: 2026-04-10

### New features

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  adds APA-style bivariate linear-model tables for continuous outcomes.
  It acts as the model-based companion to
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  for reporting fitted mean comparisons or slopes in an `lm` framework,
  with one predictor per model, model-based means for categorical
  predictors, optional case weights, classical or HC0-HC5 variance
  estimators, multiple output formats (ASCII, tinytable, gt, flextable,
  Excel, clipboard, and Word), `output = "data.frame"` for the wide raw
  table, `output = "long"` for the analytic long table, and configurable
  display of tests, confidence intervals, fit statistics, and effect
  sizes.

### Minor improvements

- Installed package vignettes now avoid embedding heavy HTML table and
  codebook widgets during CRAN builds, reducing package size while
  preserving rich pkgdown article rendering.

- Website and vignette coverage now includes
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  using the bundled `sochealth` data throughout and adding a dedicated
  article for model-based continuous summary tables.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  now support dedicated display precision for effect-size columns, and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  also supports separate precision for `R²` columns, so model fit and
  effect sizes can be formatted independently from descriptive values
  and test statistics.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  now keeps `n` as the unweighted analytic sample size in wide and
  rendered outputs, and can optionally add a separate `Weighted n`
  column reporting the sum of case weights.

## spicy 0.7.0

CRAN release: 2026-03-30

### New features

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  is a new helper for continuous summary tables. It computes descriptive
  statistics (mean, SD, min, max, confidence interval of the mean,
  and n) for numeric variables, with tidyselect column selection,
  optional grouping via `by`, and multiple output formats (ASCII,
  tinytable, gt, flextable, Excel, clipboard, and Word).

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gains `effect_size` and `effect_size_ci` arguments. When `by` is used,
  `effect_size = TRUE` adds an “ES” column with the appropriate measure
  (Hedges’ g, eta-squared, rank-biserial `r_rb`, or epsilon-squared)
  chosen automatically based on the test method and number of groups,
  and `effect_size_ci = TRUE` appends the confidence interval in
  brackets.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  gains a `test` argument (`"welch"`, `"student"`, or `"nonparametric"`)
  to choose the group-comparison method, along with independent
  `p_value` and `statistic` display toggles so users can request either
  or both outputs when `by` is used.

- ASCII console tables now split oversized outputs into stacked
  horizontal panels, repeating the left-most identifier columns so wide
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md),
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  prints stay readable in narrow consoles.

### Breaking changes

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  replaces `table_apa()` as the public helper for categorical summary
  tables. It uses `select` and `by`, supports grouped cross-tabulation
  or one-way frequency-style tables when `by = NULL`, and consolidates
  output formats under a single `output` argument. Migrate existing
  `table_apa()` calls to
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  use `output = "default"` for ASCII tables and `output = "data.frame"`
  for plain data frames, and replace former `output = "wide"` /
  `style = "report"` paths with the formatted output engines.

- Excel export now uses `openxlsx2` instead of `openxlsx` for a lighter
  dependency footprint (no Rcpp compilation required).

### Minor improvements

- Package citation metadata now uses the current package title and CRAN
  DOI, so `citation("spicy")` matches `DESCRIPTION` and points to the
  package DOI.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  now print shorter ASCII titles without appending the input data frame
  name, and no longer require `officer` for `output = "flextable"`
  alone; `officer` is now required only for Word export paths that
  actually write `.docx` files.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  now accepts tidyselect syntax in `exclude` in addition to character
  vectors, and no longer warns that `test` is ignored when it is still
  needed to compute effect sizes.

## spicy 0.6.0

CRAN release: 2026-03-23

### New features

- New family of association measure functions for contingency tables:
  [`assoc_measures()`](https://amaltawfik.github.io/spicy/reference/assoc_measures.md),
  [`contingency_coef()`](https://amaltawfik.github.io/spicy/reference/contingency_coef.md),
  [`gamma_gk()`](https://amaltawfik.github.io/spicy/reference/gamma_gk.md),
  [`goodman_kruskal_tau()`](https://amaltawfik.github.io/spicy/reference/goodman_kruskal_tau.md),
  [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md),
  [`kendall_tau_c()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_c.md),
  [`lambda_gk()`](https://amaltawfik.github.io/spicy/reference/lambda_gk.md),
  [`phi()`](https://amaltawfik.github.io/spicy/reference/phi.md),
  [`somers_d()`](https://amaltawfik.github.io/spicy/reference/somers_d.md),
  [`uncertainty_coef()`](https://amaltawfik.github.io/spicy/reference/uncertainty_coef.md),
  and
  [`yule_q()`](https://amaltawfik.github.io/spicy/reference/yule_q.md).
  Each returns a numeric scalar by default; pass `detail = TRUE` for a
  named vector with estimate, confidence interval, and p-value.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  gains `assoc_measure` and `assoc_ci` arguments. When both variables
  are ordered factors, it automatically selects Kendall’s Tau-b instead
  of Cramer’s V. The note format changes from `Chi-2: 18.0 (df = 4)` to
  `Chi-2(4) = 18.0`. Numeric attributes (`chi2`, `df`, `p_value`,
  `assoc_measure`, `assoc_value`, `assoc_result`) are now attached to
  the output data frame.

- `table_apa()` now dynamically labels the association measure column
  based on the measure used, instead of always showing “Cramer’s V”. New
  `assoc_measure` and `assoc_ci` arguments are passed through to
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md).

- `table_apa()` gains `output = "gt"` to produce a `gt_tbl` object with
  APA-style formatting, column spanners, and alignment.

- `table_apa()` now correctly centers spanner labels over their column
  pairs in `tinytable` and `flextable` output.

- All association measure functions and
  [`assoc_measures()`](https://amaltawfik.github.io/spicy/reference/assoc_measures.md)
  gain a `digits` argument (default 3) that controls the number of
  decimal places when printed. The p-value always uses 3 decimal places
  or `< 0.001`.

- `detail = TRUE` results now print with formatted output (aligned
  columns, fixed decimal places) via a new
  [`print.spicy_assoc_detail()`](https://amaltawfik.github.io/spicy/reference/print.spicy_assoc_detail.md)
  method.
  [`assoc_measures()`](https://amaltawfik.github.io/spicy/reference/assoc_measures.md)
  output uses a new
  [`print.spicy_assoc_table()`](https://amaltawfik.github.io/spicy/reference/print.spicy_assoc_table.md)
  method with the same formatting.

- New bundled dataset `sochealth`: a simulated social-health survey (n =
  1200, 24 variables) with variable labels, ordered factors, survey
  weights, and missing values. Includes four Likert-scaled life
  satisfaction items (`life_sat_health`, `life_sat_work`,
  `life_sat_relationships`, `life_sat_standard`) for demonstrating
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md).

### Bug fixes

- [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  now correctly counts `NA` values when `count = NA` and `strict = TRUE`
  are both used. List columns are now reported in verbose mode instead
  of causing silent errors.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  rescale logic now operates on complete cases only, so the weighted
  total N matches the unweighted N when missing values are present
  (consistent with Stata behavior).

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  uses true `NA` consistently (instead of the `"<NA>"` string) in both
  weighted and unweighted paths. `cum_valid_prop` is now correctly `NA`
  for missing rows. Invalid `digits` and `sort` values are rejected with
  clear error messages.

- [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md)
  and [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)
  now validate `min_valid` and `digits` arguments, rejecting
  non-numeric, negative, or multi-element values.

- [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  no longer trigger a tidyselect deprecation warning when `select`
  receives a character vector. Character vectors are now automatically
  wrapped with
  [`all_of()`](https://tidyselect.r-lib.org/reference/all_of.html).

- `table_apa()` now preserves the original factor level order in row
  variables instead of sorting alphabetically. When `drop_na = FALSE`,
  the `(Missing)` category is placed at the bottom of each variable’s
  levels. `percent_digits`, `p_digits`, and `v_digits` are now
  validated.

- `table_apa()` p-values no longer wrap across lines in `tinytable` HTML
  output.

### Breaking changes

- [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md)
  now accepts a `detail` argument. By default it returns a numeric
  scalar (as before). Pass `detail = TRUE` to get a 4-element named
  vector (`estimate`, `ci_lower`, `ci_upper`, `p_value`), or
  `detail = TRUE, conf_level = NULL` for a 2-element vector (`estimate`,
  `p_value`) without CI.

## spicy 0.5.0

CRAN release: 2026-03-14

### New features

- New `table_apa()` helper to build APA-ready cross-tab reports with
  multiple output formats (`wide`, `long`, `tinytable`, `flextable`,
  `excel`, `clipboard`, `word`).
- `table_apa()` exposes key
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  controls for weighting and inference (`weights`, `rescale`, `correct`,
  `simulate_p`, `simulate_B`) and now handles missing values explicitly
  when `drop_na = FALSE`.

### Bug fixes

- [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  no longer crashes when `special = "NaN"` is used with non-numeric
  columns. Passing `count = NA` now errors with a message directing to
  `special = "NA"`.
- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  fixes a spurious rescale warning for explicit all-ones weights and
  aligns the Cramer’s V formula with
  [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md).
- `table_apa()` no longer leaks global options on error. The
  `simulate_p` default is aligned to `FALSE`.
- [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  title generation no longer crashes on unrecognizable expressions.

### Minor improvements

- [`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md)
  parameter `message` renamed to `show_message`.
- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  dispatches printing correctly via S3.
- Removed unused `collapse` and `stringi` from `Imports`.

## spicy 0.4.2

CRAN release: 2026-03-06

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  hardening: improved vector-mode detection (including labelled
  vectors), stricter weight validation, safer rescaling, and clearer
  early errors (e.g., explicit `y = NULL`).
- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  statistics are now computed on non-empty margins in grouped tables,
  avoiding spurious `NA` results; internal core path refactored to
  remove `dplyr`/`tibble` from computation while preserving user-facing
  behavior.
- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) now
  errors clearly when `x` is missing for data.frame input and validates
  rescaling when weight sums are zero/non-finite.
- [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md),
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  and [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)
  regex mode is hardened (`regex = TRUE` now validates/defaults `select`
  safely).
- [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md)
  and [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)
  now return `NA` (with warning) when no numeric columns are selected.
- [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md)
  now validates input type (`data.frame`/tibble required).
- [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md)
  now returns `NA` with warning for degenerate tables.
- Dependency optimization: `DT` and `clipr` moved to `Suggests`;
  optional runtime checks added in
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  and
  [`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md).
- Tests expanded with regression coverage for all the above edge cases.

## spicy 0.4.1

CRAN release: 2025-12-21

- Fixed CRAN incoming check notes by removing non-standard top-level
  files.

## spicy 0.4.0

- Print methods have been fully redesigned to produce clean, aligned
  ASCII tables inspired by Stata’s layout. The new implementation
  improves formatting, adds optional color support, and provides more
  consistent handling of totals and column spacing.

- Output from
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  now benefits from the enhanced `print.spicy()` formatting, offering
  clearer, more readable summary tables.

- Documentation and internal tests were updated for clarity and
  consistency.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  gains an explicit `correct` argument to control the use of Yates’
  continuity correction for Chi-squared tests in 2x2 tables. The default
  behavior remains unchanged.

- The documentation of
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  was refined and harmonized, with a clearer high-level description,
  improved parameter wording, and expanded examples.

- Minor cosmetic improvements were made to
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  output: the title prefix now uses `vl:` instead of `VARLIST`, and the
  column name `Ndist_val` was renamed to `N_distinct` for improved
  readability and consistency.

- Minor cosmetic improvement: ASCII table output no longer includes a
  closing bottom rule by default.

## spicy 0.3.0

CRAN release: 2025-10-22

- New function
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md),
  which generates a comprehensive variable codebook that can be viewed
  interactively and exported to multiple formats (copy, print, CSV,
  Excel, PDF).

## spicy 0.2.1

CRAN release: 2025-10-04

- [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md)
  now correctly handles edge cases when the separator appears in the
  label or is missing.

## spicy 0.2.0

CRAN release: 2025-09-25

- New function
  [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md)
  to derive and assign variable labels from headers of the form
  `"name<sep>label"` (e.g. `"name. label"`). Especially useful for
  LimeSurvey CSV exports (*Export results* -\> *CSV* -\> *Headings:
  Question code & question text*), where the default separator is
  `". "`.

## spicy 0.1.0

CRAN release: 2025-05-05

### Initial release

- Introduces a collection of tools for variable inspection, descriptive
  summaries, and data exploration.
- Provides functions to:
  - Extract variable metadata and display compact summaries
    ([`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)).
  - Compute frequency tables
    ([`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)),
    cross-tabulations
    ([`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)),
    and Cramer’s V for categorical associations
    ([`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md)).
  - Generate descriptive statistics such as means
    ([`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md)),
    sums
    ([`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md)),
    and counts
    ([`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md))
    with automatic handling of missing data.
  - Copy data
    ([`copy_clipboard()`](https://amaltawfik.github.io/spicy/reference/copy_clipboard.md))
    directly to the clipboard for quick export.
