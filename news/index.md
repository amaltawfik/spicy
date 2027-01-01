# Changelog

## spicy 0.15.0

This release adds five functions:
[`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
and
[`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
for a battery of items rated on one scale,
[`table_outcome_svy()`](https://amaltawfik.github.io/spicy/reference/table_outcome_svy.md),
[`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
for one exposure across several outcomes, and
[`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
to stack tables as panels.
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
supports Firth logistic regression, the models of
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html), and models
fitted on multiply imputed data, and gains a coefficient plot, a VIF
column, and Kenward-Roger inference for
[`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) models. Word and
Excel outputs can add a table to an existing file. Some numbers change:
[`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
computes its percentages on the observed values, a
[`glm()`](https://rdrr.io/r/stats/glm.html) with an estimated dispersion
is tested on t, the default R-squared follows the family of the model,
average marginal effects (AME) are tested on the distribution of their
coefficients, and the AME of a generalized linear mixed model are
averaged over its random effects.

### Breaking changes

#### Descriptive tables

- [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  computes its percentages on the observed values, as
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  does: the `(Missing)` row shows its count alone.
  `percent_base = "total"` gives back those of 0.14.1.

- Rows of zero weight no longer count in the sample size of the note
  ([`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  the survey tables), in the `n` and `nobs` of
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  or in the PSU count of a survey note.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  counts rows in `nobs` under `weights`, and the sum of the weights is
  the new `weighted_nobs`. In
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  `weighted_nobs` sums the weights of the rows of each variable, no
  longer those of the design.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gains `nobs_valid` and `weighted_nobs_valid`, the counts without the
  `(Missing)` row.

- [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  show the columns of `show_columns` in the order written. An interval
  written before its statistic (`"ci"` before `"m"`) is an error.

- Every table with `by` refuses a level of `by` that is the empty
  string, and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  one of `y` too.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) of
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  has the `p_unadjusted` column only when the p-values are adjusted, as
  in the other tables. Under `p_adjust = "none"` or without `by`, the
  column was there and empty.

#### Regression tables: tests and standard errors

- A [`glm()`](https://rdrr.io/r/stats/glm.html) whose dispersion is
  estimated (gaussian, Gamma, inverse Gaussian, Tweedie, quasi) is
  tested on t with the residual degrees of freedom, not on z. P-values,
  intervals, and AME follow.

- With `nested = TRUE`, such models are compared by an F test
  (`f_change`), and `lrt_change` is refused outside the gaussian family.
  Their terms take the new `partial_f`, and `partial_chi2` is refused.

- Under a robust `vcov`, the `partial_chi2` of a
  [`glm()`](https://rdrr.io/r/stats/glm.html) is the Wald chi-square of
  that variance, where it stayed the likelihood-ratio test of the
  model-based fit. The note names the test of each model.

- The p-value and interval of an AME use the reference distribution of
  its coefficients: t for
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html),
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), estimatr,
  [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html), and Gaussian
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) models, not z. Where
  each coefficient has its own degrees of freedom, the AME takes those
  of its own contrast (lmerTest, mmrm, and
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html),
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), or `plm()` under
  `"CR0"` to `"CR3"`), or the smallest among its coefficients
  ([`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) under its own
  variance, estimatr).

- Under a cluster-robust `vcov`, the AME of a
  [`glm()`](https://rdrr.io/r/stats/glm.html) or
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) takes the
  Satterthwaite degrees of freedom of the effect itself, and the AME of
  an [`lm()`](https://rdrr.io/r/stats/lm.html) under `"CR1S"` takes G -
  1, as its coefficient.

- The AME of a generalized linear mixed model
  ([`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html),
  [`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html),
  `glmmTMB()` without a zero-inflation or hurdle part) is averaged over
  the distribution of its random effects, and its standard error
  includes the uncertainty of the variance parameters. It was
  conditional on the estimated random effects: the new
  `ame_re = "conditional"` gives that AME.

- The AME of a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model is
  computed on the predicted median survival time. It was computed on
  `predict(type = "response")`, which is another quantity in a Weibull,
  exponential, or Rayleigh model. The AME of a Weibull or exponential
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) model is that of
  the median of its latent outcome.

- The confidence intervals of a sample-selection model use t on the
  residual degrees of freedom, as its p-values did, not z.

- The same model fitted with
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or `glmmTMB()`
  shows the same standard errors and intervals in its random-effect
  rows. Those of an [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) fit
  no longer rest on an imprecise matrix: nlme computes it by finite
  differences, which fail for a correlation near 0 or a standard
  deviation near 1 in large data. On 10,000 rows, the standard error of
  a correlation read 0.028 for 0.144. The table fits the model again
  when the matrix is imprecise or not positive definite, and warns when
  it cannot.

- The random-effect standard errors of
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) were wrong and
  are corrected, the interval of a correlation stays within -1 and 1 for
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), and the option
  `spicy.re_se_max_n` is gone.

- The standard errors of
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html),
  `flexsurvreg()`,
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), `glmmTMB()`,
  and [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models no
  longer depend on the unit of a predictor. With an income in the
  thousands or a calendar year they were wrong or missing. For an
  income, a [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) showed
  half the right one and a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) under a
  third. For a calendar year, a
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) showed one hundreds
  of times too small. Those of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model were
  also several times too small when its predictors separate a category
  from the others, and too small for a fit made with `censored = TRUE`.
  The p-values, intervals, and AME follow.

- In a `glmmTMB()` model, the standard error and interval of the
  correlations of a term with three random effects or more, such as
  `(x1 + x2 | g)`, were wrong: an interval could leave out 0 where the
  right one holds it. The standard error is that of the same model
  fitted with [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html).

- The standard errors of a
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model on
  replicate weights are those of its own link. They were those of a
  logit for a probit, complementary log-log, or cauchit model, and 0
  when the data had a column named `w`.

- A [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model
  fitted with `method = "cloglog"` on a linearized design is titled a
  log-log regression, the model survey fits, and a warning says so. The
  table named another link, computed the AME under it, and gave a hazard
  ratio with `exponentiate = TRUE`, now refused.

- The test of the random effects in the note of a `glmmTMB()` model
  compares it with the model without random effects in any of its parts.
  The model without them kept those of the zero-inflation and dispersion
  formulas.

- `re_test = "lrt"` counts the covariance of a random slope with every
  other effect of its bar. Beside a factor of three levels or more, or a
  polynomial, the test had too few degrees of freedom and too small a
  p-value (3 df for 4 with `(x + f | g)`). With `diag(x | g)` in lme4,
  it counted a covariance that the model does not have (2 df for 1). A
  slope that an interaction of the bar contains is no longer tested, as
  in
  [`lmerTest::ranova()`](https://rdrr.io/pkg/lmerTest/man/ranova.html).

- A smooth term of a `glmmTMB()` model, `s(z)`, is tested against its
  unpenalized part, apart from the random effects. It was in both models
  of the test, which read a chi-squared of 0 with p = 1.

- The AME of a `glmmTMB()` model with a smooth term has a standard error
  that counts the uncertainty of the curve. It was up to seven times too
  large, for the smooth variable and, outside a linear model, for the
  others.

#### Regression tables: fit statistics

- The default R-squared follows the family: Tjur’s then McFadden’s for a
  binary logit, McFadden’s alone for other binomial and Poisson
  [`glm()`](https://rdrr.io/r/stats/glm.html) fits,
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html), and
  ordinal [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html). Nagelkerke’s
  is on request (`"pseudo_r2_nagelkerke"`).

- The gaussian, Gamma, inverse Gaussian, and Tweedie families of
  [`glm()`](https://rdrr.io/r/stats/glm.html) show the deviance
  R-squared and refuse McFadden’s and Nagelkerke’s, whose values change
  with the unit of the outcome.

- A [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model shows the
  R-squared rows of the [`glm()`](https://rdrr.io/r/stats/glm.html) of
  its family. Beside an [`lm()`](https://rdrr.io/r/stats/lm.html), its
  R² row showed the adjusted R².

- The pseudo-R-squared of a binomial model is computed on its trials: a
  [`cbind()`](https://rdrr.io/r/base/cbind.html) response, proportions
  with `weights`, and weighted 0/1 rows give the values of the expanded
  0/1 rows.

- The RMSE of a weighted [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), or
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) model is
  weighted, sqrt(sum(w e²) / sum(w)), and that of a grouped binomial
  model is the RMSE of its 0/1 rows.

- The Nakagawa R2 and the ICC of a binomial mixed model are computed on
  its trials in the same way. A
  [`cbind()`](https://rdrr.io/r/base/cbind.html) model gets an ICC row,
  and its R2 no longer depends on how the rows group the trials: 0.09
  and 0.19 for [`lme4::cbpp`](https://rdrr.io/pkg/lme4/man/cbpp.html),
  where it read 0.35 and 0.78.

- The Nakagawa R2 and the ICC of a weighted
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model, and of an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model with a variance
  function, take the residual variance of an average observation. They
  changed with the scale of the weights: with every weight multiplied by
  10, the marginal R2 of the same model went from 0.37 to 0.08. The
  weights of a Poisson or negative-binomial mixed model count its
  observations, and a weighted Gamma
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model shows no
  R2.

- A Gaussian, Gamma, or inverse Gaussian
  [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
  model shows the deviance R-squared of the same
  [`glm()`](https://rdrr.io/r/stats/glm.html), and refuses McFadden’s.

- A grouped binomial Bayesian model (`trials()` of brms, a two-column
  response of rstanarm) gives the standardized coefficients, the AME,
  and the Bayesian R-squared of its 0/1 rows. The AME of such a brms
  model was a number of successes, not a probability, and its R-squared
  counted the differences between the numbers of trials: 0.81 where the
  0/1 rows give 0.12.

- For [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), the null
  model of a pseudo-R-squared estimates its own theta, which lowers the
  values. For [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  `clm()`, and
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html), it keeps
  the offset, and the `"equidistant"` or `"symmetric"` thresholds of a
  `clm()`. Nagelkerke’s n is the sum of the weights.

- A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  fitted on a matrix of counts shows the pseudo-R-squared of the same
  counts given as weights, and its note names the reference outcome. Its
  McFadden R-squared was negative: -5.95 for
  [`MASS::housing`](https://rdrr.io/pkg/MASS/man/housing.html), where it
  is 0.04. A model fitted with `censored = TRUE` takes the null model of
  its candidate outcomes.

- The Nakagawa R2 is blank for the mixed models whose family gives no
  variance on the scale of the link: beta, ordered beta, beta-binomial,
  Conway-Maxwell and zero-inflated binomial, inverse Gaussian, a
  Gaussian with another link than the identity, a Gamma with another
  link than the log. So is the ICC of such a
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model. With
  `gaussian("log")`, the conditional R2 of one model went from 0.020 to
  0.0002 when the outcome was multiplied by 10.

- The Nakagawa R2 of a `glmmTMB()` model counts each random term once,
  as that of the same [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html)
  model. With a nested grouping, `(1 | g/b)`, a conditional R2 of 0.61
  read 0.08.

- A random effect with one level per row (overdispersion) counts in the
  total variance of the Nakagawa R2, no longer in the explained part. A
  conditional R2 read 0.74 for
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and 0.39 for
  `glmmTMB()`, and is 0.41 for both.

- The Nakagawa R2 of a Poisson or negative-binomial model with a random
  slope no longer moves with the origin of its variable: on one model it
  read 0.51, or 0.78 with 5 added to the variable, and is 0.53.

- The Nakagawa R2 of a `t_family()`, `nbinom1()`, `nbinom12()`, or
  zero-inflated `ziGamma()` model uses the variance of that family. The
  R2 of a t model changed with the unit of the outcome.

- An IV
  [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
  model shows no R-squared, within R-squared, or AIC row by default, as
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html).
  Asked for, its R-squared is that of
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) and its within
  R-squared is blank. Its AIC, AICc, BIC, and log-likelihood are blank
  too, with a warning: two-stage least squares maximizes no likelihood.

- The parameter a model estimates is a default fit statistic: `theta`
  for [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), `phi` for
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html), `sigma`
  for a Gaussian [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html).
  Give `show_fit_stats` without the token to drop the row.

- `nested = TRUE` compares two
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) models by an F test,
  like [`lm()`](https://rdrr.io/r/stats/lm.html). A penalized
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model computes its fit
  statistics without the penalty, and a hierarchy with one has no change
  statistics.

- A bias-reduced [`glm()`](https://rdrr.io/r/stats/glm.html)
  (`method = brglm2::brglmFit`, any `type` but `"ML"`) shows no fit
  statistic of a likelihood, which it does not maximize: its AIC and its
  McFadden and Nagelkerke R-squared rows are gone. Tjur’s R-squared is
  on request, and `nested = TRUE` is refused.

- An [`rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) model has no AIC
  or BIC, which it showed on request: an M-estimator maximizes no
  likelihood. The tokens are refused for it, and its cell stays empty
  beside other models.

- A row of zero weight is not an observation of the model, and the table
  is that of the model fitted without these rows. This changes n and the
  number of groups or clusters
  ([`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), glmmTMB,
  [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html), rms
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html),
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  by maximum likelihood), the RMSE of
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) fits, the BIC of
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), glmmTMB, and
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  fits, the adjusted R-squared of
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), and the Nakagawa
  R2 of [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and glmmTMB
  fits.

- The QIC and QICu of a
  [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) model are
  computed with its weights, and with the quasi-likelihood of its family
  for a Gamma model. They differ from
  [`geepack::QIC()`](https://rdrr.io/pkg/geepack/man/QIC.html) for a
  weighted or a Gamma model.

#### Regression tables: models and requests now refused

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  now refuses:

  - Fits it tabulated as another model:
    [`clogit()`](https://rdrr.io/pkg/survival/man/clogit.html),
    multi-state
    [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
    [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) with
    [`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html) or a
    non-sparse
    [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html),
    [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) with
    [`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html),
    [`svysurvreg()`](https://rdrr.io/pkg/survey/man/svysurvreg.html),
    [`nlme()`](https://rdrr.io/pkg/nlme/man/nlme.html),
    [`gnls()`](https://rdrr.io/pkg/nlme/man/gnls.html), the `lme` part
    of [`gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html), a tobit-5
    [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
    [`brglm2::bracl()`](https://rdrr.io/pkg/brglm2/man/bracl.html), a
    bias-reduced
    [`brglm2::brnb()`](https://rdrr.io/pkg/brglm2/man/brnb.html),
    [`MASS::glmmPQL()`](https://rdrr.io/pkg/MASS/man/glmmPQL.html),
    [`robustbase::nlrob()`](https://rdrr.io/pkg/robustbase/man/nlrob.html),
    `lm.beta::lm.beta()`, `lmPerm::lmp()`, `segmented::segmented()`,
    `brglm::brglm()`, `arm::bayesglm()`, `gnm::gnm()`, `gam::gam()`,
    `scam::scam()`, `mfp::mfp()`, and
    [`survey::svyivreg()`](https://rdrr.io/pkg/survey/man/svyivreg.html).
  - Any other model whose class comes before a supported class and that
    spicy has not checked: it was tabulated as that class. A class you
    added yourself is removed first:
    `class(fit) <- setdiff(class(fit), "myclass")`.
  - A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
    whose standard errors nnet computes on other data or other contrasts
    than those of the fit: data sorted or changed since the fit, or a
    `contrasts` argument. They were wrong without a message, twice too
    large for a sum-coded factor of two levels. A model fitted with
    `Hess = TRUE` keeps its own.
  - A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
    with two outcome categories of the same name, such as two columns of
    a matrix of counts named alike. The second block repeated the
    coefficients of the first.
  - An [`lm()`](https://rdrr.io/r/stats/lm.html) model whose response is
    a factor: [`lm()`](https://rdrr.io/r/stats/lm.html) fits it on the
    integer codes of the levels, and the table showed coefficients
    without standard errors. An
    [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
    or
    [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
    model that such a response leaves without coefficients is refused
    too.
  - brms models with an ordinal, categorical, multinomial, or
    compositional family.
  - `exponentiate = TRUE` for a nested, paired combinatorial,
    heteroscedastic, or probit
    [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model, and
    for a mixed logit with a log-normal or censored coefficient: exp(B)
    is no odds ratio there.
  - The AME of a REML `glmmTMB()` model, of an IV
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    model without an exogenous regressor, of a fixest GLM with fixed
    effects, and of
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    with fixed effects and `lean = TRUE`.
  - The default AME of a
    [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model fitted
    with `nAGQ = 0`, and of a `glmmTMB()` model with a `mat()`
    covariance: ask for `ame_re = "conditional"` or `"zero"`.
  - The RMST and risk difference of a
    [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) model and of a
    [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with
    a [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) term,
    and those of any model whose data were reordered or changed since
    the fit: a [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
    gave them from a baseline hazard that no longer matched its rows.
  - `vcov = "CR1"` for negative-binomial
    [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
    [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) models, a
    cluster-robust type for an
    [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model with
    contrasts of its own, and a single cluster.
  - `vcov = "HC2"` to `"HC5"` when an observation has a leverage of 1:
    these standard errors are not defined, and the cells showed dashes.
  - With rows of zero weight, a model whose estimates, statistics, or
    standard errors count these rows:
    [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html),
    [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
    [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
    [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html),
    [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
    [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
    [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html), a two-step
    [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
    [`rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) under
    `wt.method = "inv.var"`,
    [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) outside
    the independence correlation, and
    [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) outside the
    binomial and Poisson families (a Gamma or inverse Gaussian model
    passes while every group keeps a row of positive weight). Also the
    HC types for an [`lm()`](https://rdrr.io/r/stats/lm.html) or
    [`glm()`](https://rdrr.io/r/stats/glm.html), and a cluster-robust
    type for a [`glm()`](https://rdrr.io/r/stats/glm.html) or
    [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html). Drop these
    rows and refit.
  - A weighted negative-binomial
    [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
    [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), or
    [`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html) model,
    whose estimates are not those of the weighted model: fit it with
    `glmmTMB()`. A weighted
    [`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
    model, which ignores its weights. A weighted
    [`rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) model whose
    `wt.method` is abbreviated or passed by a variable: write it in full
    in the call.
  - A
    [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
    model fitted with instruments (`inst`): its standard errors leave
    out the instruments and are too small.
  - A token that no model can fill: `show_fit_stats = "icc"` without a
    mixed model, `"r2_change"` without `nested = TRUE`, a
    pseudo-R-squared for a survey-design model, `show_columns = "n"`,
    `"r2"`, or `"adj_r2"` outside
    [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md).
  - A `keep` or `drop` that leaves no coefficient row, and a
    `nested = TRUE` model with no more parameters than the one before.

- `nested = TRUE` no longer compares two models fitted on different
  data: other rows, another response, other weights, or other values of
  a variable they share. The change rows stay empty, with a warning that
  says what differs. Models with the same number of rows were compared
  whatever their rows. A model with rows of zero weight is not compared
  with the same model fitted without them: the warning says to drop
  these rows and refit.

- A predictor that enters the model only through a threshold, as in
  `I(x <= 120)`, `cut(x, 3)`, or
  [`findInterval()`](https://rdrr.io/r/base/findInterval.html), has no
  AME row under `ame_type = "slope"`: the prediction jumps there, and an
  average slope does not summarize a jump. A warning and the note name
  the predictor. One that also enters the model another way keeps an
  empty AME, with the same note and warning. A predictor with two values
  other than 0 and 1 follows the same rule: its AME was 0.
  `ame_type = "unit"` gives the effect of one more unit.

- The AME of a `dynlm()` model whose lags or differences (`L()`,
  [`d()`](https://lrberge.github.io/fixest/reference/l.html)) drop rows
  of the series are not computed: the effects would be averaged over
  rows the model did not use. The warning says to compute them as
  columns of the data and refit with
  [`lm()`](https://rdrr.io/r/stats/lm.html). A model with `trend()`,
  `season()`, or `harmon()` has none either.

#### Regression tables: rows and machine outputs

- A random-effect term with a structured covariance has one row per
  parameter, and the note names the structure: `ar1()`, `cs()`,
  [`diag()`](https://rdrr.io/r/base/diag.html), `toep()`, `ou()`, and
  the others of `glmmTMB()`, and those of
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html). An `ar1()` term
  over ten times had ten rows with the same standard deviation, a
  standard error on two of them, and no correlation. In a `glmmTMB()`
  model each row has its standard error and interval.

- The `family` column of
  [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  names each family after its model:

  - `"Linear and generalized linear"` is split into `"Linear"`,
    `"Generalized linear"`, and `"Nonlinear"`.
  - `"Categorical"` is now `"Multinomial"`.
  - `"Robust, IV, quantile, panel"` is split into
    `"Instrumental variables"`, `"Quantile"`, `"Panel, fixed effects"`,
    and `"Tobit, selection"`, and `lm_robust` is under `"Linear"`.
  - `"Additive, proportions, selection"` is split into `"Additive"` and
    `"Beta regression"`.
  - `"rms"` is gone: `ols` is under `"Linear"`, `Glm` and `lrm` under
    `"Generalized linear"`.

- A transformed outcome is named as the formula writes it, for every
  model class: the title, the “Outcome” row, and the `outcome` column of
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) read
  `log(wage)`, where they read `wage`.

- The terms of an rms model are spelled as in
  [`lm()`](https://rdrr.io/r/stats/lm.html): `"cyl6"`, not `"cyl=6"`,
  `"age:sexmale"`, not `"age * sex=male"`, `log(bili)`, not `bili`.
  `keep`, `drop`, `labels`, and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) take these
  names. A logical predictor gets a header and a reference row.

- A term of several columns
  ([`poly()`](https://rdrr.io/r/stats/poly.html),
  [`splines::ns()`](https://rdrr.io/r/splines/ns.html),
  [`splines::bs()`](https://rdrr.io/r/splines/bs.html), and the
  [`rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html),
  [`pol()`](https://rdrr.io/pkg/rms/man/rms.trans.html), and
  [`lsp()`](https://rdrr.io/pkg/rms/man/rms.trans.html) of rms) is shown
  as a factor is: a header, then one row per column. A label given to
  its variable or to the term names the header, which carries the test
  of the term and the AME of the variable.
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  reaches a column as a level: `inline(x, "poly(hp, 2)", "1")`.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) names that
  AME after the variable, `hp`, and `keep` and `drop` find it under that
  name or the name of the term. The AME of `bs(hp)` was named `bs(hp)`.

- Under [`contr.sum()`](https://rdrr.io/r/stats/contrast.html), the rows
  of a factor are named after its levels, and the coefficient and the
  AME of a level share a row. The coefficients sat on rows named `1` and
  `2`. The note says that each coefficient compares its level with the
  mean of the levels, and names the level that has none.

- Under Helmert, polynomial, or other contrasts, the AME of a factor
  come after its coefficients, with their reference row. That row was
  missing, or came before the trends of an ordered factor.

- An interaction row is named from its parts, joined by “×”: “hp ×
  manual”, or “Horsepower × manual” under `labels = TRUE`, where both
  read `hp:ammanual`. An interaction that a factor enters is shown as a
  factor is, even with one row: a header names the term and carries its
  test, then one row per coefficient. In
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) its
  `variable` is the term (`"hp:am"`) and its `level` the coefficient
  name. `keep`, `drop`, `order`,
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html), and
  `output = "long"` still take the coefficient names. The sign is the
  `label_interaction_sep` label of `options(spicy.labels)`.

- An ordinal [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model is
  read as [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) is: its
  cut-points sit in the “Thresholds” block, named and signed `"3|4"`,
  and its AME are effects on the probability of each category.

- The non-proportional effects of a `clm()` model (`nominal`) have the
  sign of its other coefficients: a positive one makes the higher
  categories more likely. They are the opposite of the coefficients of
  [`summary()`](https://rdrr.io/r/base/summary.html), their confidence
  bounds swap, and their odds ratios are the inverse of those of 0.14.1.
  Standard errors, p-values, thresholds, and marginal effects do not
  change.

- The rows of a fixest model are named as those of
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html): `education`, not
  `fit_education`, for the endogenous regressor of an IV model. A
  logical predictor gets its header and its reference row, as does a
  factor entered with
  [`i()`](https://lrberge.github.io/fixest/reference/i.html), whose rows
  are named `factor(Month)6`, not `Month::6`, and fill the block of
  `factor(Month)` in an [`lm()`](https://rdrr.io/r/stats/lm.html) beside
  it.

- In [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"`, the terms of the zero-inflation, hurdle,
  dispersion, and precision blocks are keyed by their block:
  `"Zero-inflation::(Intercept)"`, not `"zero_(Intercept)"`.

- The `dispformula` block of a glmmTMB beta model reads “Precision”, and
  the zero part of a hurdle model “Zero hurdle, Pr(y = 0)” for glmmTMB
  and “Zero hurdle, Pr(y \> 0)” for
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html).

- A sample-selection model
  ([`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html),
  [`treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html))
  shows its two equations as column groups, “Outcome” and “Selection”.
  Its factors and logical predictors get a header and a reference row,
  and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  selects the equation with `model`, not `level`. The title names the
  outcome variable, where it read `outcome`.

- The test of a term (`"partial_chi2"`) and its partial effect sizes are
  shown once, on the header row of a factor, as are the N and R² of
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md).
  The test takes its decimals from `digits`, and `effect_size_digits`
  sets the effect sizes alone.

- `N` is the whole sample and `n` a part of it:
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  heads its sample sizes `n` (data frame column `"Univariable: n"`), and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  names its counts `n`.

- “Events/N” reads “Events/total”, in data frame columns too, and the
  fit rows “N events” and “N (site)” read “Events” and “Groups (site)”.

- The change rows of `nested = TRUE` read alike in every output: a
  difference (ΔR², ΔAIC) has its sign and a test its degrees of freedom,
  `12.38 (1, 29)`. `output = "data.frame"` keeps the statistic alone.

- No cell shows a signed zero: -0.002 at two decimals prints `0.00`, not
  `-0.00`. The bound of an interval keeps its sign.

- [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  reads contract version 5, which adds the row roles `"added"`,
  `"below_se"`, and `"below_ci"`, and refuses a view built by an older
  spicy.

- A regression table whose rows were cut or reordered, with `[` as in
  `tbl[1:3, ]` or with
  [`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
  is refused by
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
  [`as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html),
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
  and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md).
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  answered for the whole table. Filter the output of
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) instead.

- The random effects of the zero-inflation, hurdle, and dispersion parts
  of a `glmmTMB()` model have a block each, “Random effects,
  zero-inflation”, with their standard errors, their tests, and their
  numbers of groups. The table left them out without a message. In
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) their terms
  are keyed by the part: `"re::Zero-inflation::site::(Intercept)"`.

- A smooth term of a `glmmTMB()` model has one row, the standard
  deviation of its penalized part, `σ s(z)`. The table showed a row for
  each of its columns, `σ dummy dummy1` to `σ dummy dummy8`, and a row
  “N (dummy)”.

- A nested, paired combinatorial, heteroscedastic, or mixed
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model, and a
  multinomial probit, are titled as what they are. Their other
  parameters (`iv`, `sp.*`, `sd.*`, `chol.*`, the covariance of a
  probit) have a block of their own, “Error terms” or “Random
  coefficients”, without a test, and the note defines them. They sat
  among the coefficients under the title of a multinomial logit, with a
  p-value against 0 and, under `exponentiate = TRUE`, an odds ratio:
  3.70e+07 for the `iv` of a nested logit.

#### Titles, notes, and headers

- Titles and notes name the statistical method, never the package that
  computes it, and titles spell the model by its family and link:
  “Linear mixed-effects regression” without “(glmmTMB)”,
  “Negative-binomial GAM”, “IV regression (2SLS)”. The hint to refit an
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model with lmerTest
  is a message, shown once per session.

- The note names a standard-error estimator the same way for every
  class: “classical (Fisher information)”, “classical (OLS)”,
  “cluster-robust”. “Wald asymptotic (z)” is gone, and a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html), or
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model fitted with
  clusters or `robust = TRUE` names its robust variance: “cluster-robust
  (Lin-Wei)”, “robust (Huber)”.

- The note of a [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) model
  names its correlation structure in words, “compound symmetry
  correlation”, where it gave the nlme class, `corCompSymm`.

- The note of an [`rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) model
  names its psi function, and the title of `rlm(method = "MM")` says
  “MM-estimator”, where it said “M-estimator”.

- The note of `standardized = "basic"` no longer names SPSS and Stata,
  nor that of `vcov = "CR1S"` Stata.

- The title of an [`nls()`](https://rdrr.io/r/stats/nls.html) model
  reads “Nonlinear least squares regression”, where it read “Non-linear
  least squares regression”.

- The coefficients that an
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model shares
  among its alternatives are headed “All alternatives”, in the table,
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  `output = "data.frame"`, and
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
  where they read “Alternative-invariant”.

- In French, the titles and the note of
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  say “univariée” and “univarié”, where they said “univariable”.

- The note names the weights and the offset of a model as its call wrote
  them (“Weights: w. Offset: log(t).”), and the part of the model an
  offset enters when it is another one than the mean: the
  zero-inflation, dispersion, or precision part, or the scale of a
  `clm()` model. It says what the intercept estimates under
  `exponentiate = TRUE` (the baseline odds, risk, rate, or mean), and
  what the AME of a mixed model does with its random effects.

- The note names the distribution behind the columns shown: “P-values
  and CIs: t distribution with Satterthwaite df.” The `note_pvalues_*`
  keys of `spicy.labels` become `note_inference_*` and `note_dist_*`.

- `note_add` puts its sentences before the definitions of the
  abbreviations. The source of the data goes in the new `note_source`.

- “Missing values removed” gives each count before its label, “22 for
  Height (cm), 3 for Sex.”, and no longer counts rows already out of the
  table (a missing `by`, a missing or zero weight).

- After the name of a model, a sentence of the note starts in lower
  case: “Crude: concordance C = 0.55 (SE = 0.03).” A proper name and an
  acronym keep their capital, as does a complete sentence in English.

- Notes, titles, and headers set a no-break space around “=”, “\<”, and
  “\>” (“N = 159”, “p \< .05”). Code that searches a note for `"N = "`
  with plain spaces no longer finds it.

- The `jama` and `lancet` themes put the size of each group in its
  column header, “Female (n = 620)”, in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  its survey twin, and
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md).
  The previous table comes back with
  `spicy_style("jama", sample_size = "note")`.

- The `jama` theme keeps the leading zero of association measures, of
  their confidence limits, and of the probability of direction. Only
  p-values drop it.

- A table prints in the language it was built in: title, headers, cells,
  and note. The descriptive tables,
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md), and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  used to print their title and headers in the language in force when
  they were printed.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  names its measure column after the measure when a single one is shown,
  “φ” for instance, where it read “Effect size”.

- When the p-values of several families are adjusted (coefficients, AME,
  RMST, risk difference), the note names the families in one sentence.

- The note of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  defines an abbreviation only when the table shows it.

- In French, a semicolon separates a statistic from the p-value or the
  interval that follows it, “χ²(1) = 0,2 ; p = 0,659”. The note and the
  header of the RMST and risk-difference columns write the horizon with
  the decimal mark, “dRMST (365,25)”. The column names of
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) keep
  the point.

#### Rich outputs

- The flextable and Word tables of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  take their font and size from
  [`flextable::set_flextable_defaults()`](https://davidgohel.github.io/flextable/reference/set_flextable_defaults.html),
  as the descriptive tables did. They were set in Calibri, with a
  smaller note.

- A Word table takes its alignment from
  `flextable::set_flextable_defaults(table_align = )`, centered by
  default, and its caption is aligned with it. The table was always
  centered and its caption flush left.

- In the rich outputs, the numbers of a column line up exactly on the
  decimal mark, in any font. gt and tinytable fill a shorter number with
  invisible characters set outside its parentheses and brackets, and
  Word uses a decimal tab stop. The descriptive tables follow the same
  rule.

- A column label of one line sits on the bottom row of a two-row header
  in every output, Excel and the clipboard included.

- Significance markers made of letters, as under
  `stars = c(a = 0.001, b = 0.01)`, are superscripts in gt, tinytable,
  flextable, and Word, in the cells and in the note.

#### Input checks

- `excel_sheet` must be a single string that Excel accepts as a sheet
  name. A number, a blank name, a name with a tab or a line break, and
  `"History"` are now errors, as is a name that an emoji takes past 31
  characters: Excel counts an emoji for two and does not open the
  workbook.

- A suggested package older than the version spicy requires is now an
  error of class `spicy_outdated_pkg`, which names the installed and the
  required versions. Such a version used to fail later, inside that
  package. An outdated survey raised `spicy_unsupported`.

- tinytable outputs need tinytable 0.17.0 or later. The flextable and
  Word outputs need flextable 0.9.10, and the Excel file of
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  needs openxlsx2 1.1. The AME column and the standardized coefficients
  of a brms model need insight 1.8.0.

- `cluster` given as a data frame is an error: give the column
  (`cluster = data$region`) or a formula (`cluster = ~region`). An
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) failed inside the variance
  computation, and a [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html)
  model took two columns as a two-way clustering, which was not
  documented.

- `cluster = ~a + b` is an error. It was read as the cells of the two
  variables, which `~a:b` says, where the same formula asks sandwich and
  fixest for a two-way clustering. A formula that names no variable,
  such as `cluster = ~ I(age > 30)`, is an error too.

### New features

#### New functions

These functions are experimental: their arguments and the shape of their
output may still change.

- New
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  tabulates a battery of items rated on one scale (a Likert grid): one
  row per item, one column per level, row percentages, and their base
  `n`. `top` sums some levels, `sort` orders the items, and `by` adds a
  test per item ([\#13](https://github.com/amaltawfik/spicy/issues/13)).

- New
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
  and
  [`table_outcome_svy()`](https://amaltawfik.github.io/spicy/reference/table_outcome_svy.md)
  are the survey-design twins of
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md).

- New
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md)
  fits one model per outcome with the same covariates and tabulates the
  coefficients of one exposure, with p-values adjusted across the
  outcomes (`p_adjust = "holm"`). `method = "coxph"` takes the outcomes
  as a named list of
  [`Surv()`](https://rdrr.io/pkg/survival/man/Surv.html) expressions,
  and `weights` names a column of case weights. `outcomes` also takes a
  named list of fitted models, of any class
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports: each row is the exposure row of its model, and the note says
  what each model is adjusted for or stratified by.

- New
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
  stacks tables as the panels of one table. Its note gives the sentences
  the panels share once, then one line per panel. The panels are
  regression tables, or the tables of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  and their survey twins for a descriptive “Table 1”. A stack holds one
  kind of table. A descriptive stack keeps the p-values adjusted within
  each panel and says so in the note.
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `layout = "stacked"`: one panel per model, each with its own
  columns.

- New
  [`p_adjust_tables()`](https://amaltawfik.github.io/spicy/reference/p_adjust_tables.md)
  adjusts the p-values of several tables as one family of tests. The
  tables are written as named calls,
  `p_adjust_tables(a = table_continuous(...), b = table_regression(...))`,
  and each comes back with its adjusted p-values and a note that gives
  the number of tests and of tables. Only the tables written in the call
  join the family: a table built inside an argument or a helper function
  keeps its own adjustment. Write the calls with the native pipe `|>`,
  since `%>%` hides the call and is refused.

#### Regression tables

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  pools a model fitted on multiply imputed data. Give it what
  [`with()`](https://rdrr.io/r/base/with.html) returns on the imputed
  data sets of mice or mitml. Estimates, robust standard errors, AME,
  and standardized coefficients are combined by Rubin’s rules, with
  Barnard-Rubin degrees of freedom. `"partial_f"` gives the pooled Wald
  test of each term, and `nested = TRUE` that of the coefficients each
  model adds. The R² of an [`lm()`](https://rdrr.io/r/stats/lm.html) is
  pooled after standardization in each data set, and a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model pools
  its RMST and risk differences. Pooled:
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  `mblogit()`, [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), and
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models, a `clm()`
  with its `nominal` and `scale` effects. The note says how many data
  sets were pooled.

- New [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  methods draw the coefficients of a regression table with their
  confidence intervals, laid out as the table: variables in bold, their
  levels under them, reference levels as hollow points, and ratios on a
  logarithmic axis. `values` prints the numbers of the table beside the
  plot. Several models are drawn on the same rows, told apart by color
  and shape, or in a panel each with `models = "panels"`. `estimate`
  chooses among the estimates of the table, and `layout`, `xlim`,
  `breaks`, `plot_width`, `font_size`, and `colors` set the look.
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  returns a ggplot. The methods take the tables of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md),
  and
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md),
  and need ggplot2 4.0.0 or later.

- `show_columns = "vif"` shows the variance inflation factor of each
  term. A term with several coefficients, such as a factor, has one
  value: its generalized variance inflation factor raised to the power
  1/df. The terms of an interaction have none.
  [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  gains a `vif` column that marks the classes of models with a VIF.

- `show_columns = "fmi"` shows the fraction of missing information of
  each coefficient of such a model.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) adds `riv`,
  `lambda`, and `fmi`, and
  [`glance()`](https://generics.r-lib.org/reference/glance.html) adds
  `nimp`.

- The table of a binomial or Poisson `glmmTMB()` model with one random
  intercept shows its ICC, as that of a
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model does.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `df`, the reference distribution of its Wald tests: `Inf` for
  the normal, a number of degrees of freedom, `"clusters"` for G - 1, or
  `"residual"`. The note names it.

- `show_fit_stats = "sigma"` covers
  [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html),
  and [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) models.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) of a
  regression table returns every fit statistic the table can show, one
  `n.groups.<factor>` column per grouping factor and, under
  `nested = TRUE`, the change statistics.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `ame_type`: the average slope of a continuous predictor
  (`"slope"`, default), or the average change in the prediction for one
  more unit (`"unit"`) or SD (`"sd"`).

- Three more classes of models have an AME:

  - [`nls()`](https://rdrr.io/r/stats/nls.html): that of the variables
    its formula reads, averaged over the rows of the fit. It needs
    marginaleffects 1.0.0 or later.
  - [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html): one per
    alternative, on the probability of choosing it. For a variable that
    takes a value for each alternative, it is the effect of that value
    on the probability of its own alternative.
  - [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
    and
    [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html):
    in the selection equation, on the probability of being observed. In
    the outcome equation, on the expected outcome of the whole
    population, observed or not.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `ame_re`, what the AME of a mixed model does with its random
  effects: averaged over their distribution (`"marginal"`), held at
  their estimates (`"conditional"`), or set to zero (`"zero"`). The note
  names the quantity.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `ci_layout` and `se_layout`. `ci_layout = "joined"` prints the
  interval in one cell, “\[0.98, 1.54\]”, in every output. `"inline"`
  puts it in the cell of its estimate, and `se_layout = "inline"` the
  standard error: “0.52 (0.11) \[0.30, 0.74\]” under “B (SE) \[95%
  CI\]”. `"below"` sets each on a row of its own under the estimate,
  “(0.11)” then “\[0.30, 0.74\]”, and the note names what the
  parentheses and the brackets hold. These cells are text.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  `output = "long"`, and
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  keep the numbers.

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  gains `weights`, a column of `data` passed to every model as its case
  weights. The note names it.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `fallback`, for a model class it has no table for: `"broom"` or
  `"parameters"` builds the rows from
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) or
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html).
  It also builds the classes refused by name whose tidier returns the
  numbers of their [`summary()`](https://rdrr.io/r/base/summary.html),
  such as [`clogit()`](https://rdrr.io/pkg/survival/man/clogit.html),
  `gamlss()`, [`nlme()`](https://rdrr.io/pkg/nlme/man/nlme.html) and
  `blmer()`; the error names the value to use.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports Firth logistic regression, fitted by
  [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html),
  `flic()`, or `flac()`. P-values and intervals are those of the fit, by
  profile penalized likelihood unless `pl = FALSE`, and the
  `"partial_chi2"` of a `logistf()` fit is the penalized
  likelihood-ratio test of each term. All three have an AME. A `subset`
  in the call, which logistf ignores, and an offset given to `flac()`,
  which leaves it out of the fit, raise a warning. `flic()` with an
  offset, `logistf(flic = TRUE)` with weights, and a `flic()` or
  `flac()` model without an intercept are refused, since logistf
  computes their intercept wrongly.

- The title and note of a [`glm()`](https://rdrr.io/r/stats/glm.html)
  fitted with `method = brglm2::brglmFit` name its bias reduction, and
  its `"partial_chi2"` is the Wald test of each term.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports mixed models for repeated measures, fitted by
  [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html).
  The table keeps the degrees of freedom and the variance the model was
  fitted with, Satterthwaite or Kenward-Roger, model-based or empirical.
  The note names the within-subject covariance structure and its number
  of parameters, and `nested = TRUE` compares models by likelihood
  ratio.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `vcov = "kenward-roger"` for
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) models fitted by
  REML: Kenward-Roger standard errors and degrees of freedom for the
  coefficients and the AME, computed by pbkrtest. `"partial_f"` and
  `nested = TRUE` then show the F test of the same method. Models fitted
  by ML, with prior weights, or with a structured covariance are
  refused.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports the linear panel models of
  [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html): pooled, fixed
  effects, random effects, first differences, and between, with
  instruments in a two-part formula. The cluster-robust variances
  cluster on the individual by default, and the note names a regressor
  the model dropped because it does not vary within an individual. A
  pooled model takes `weights`, as does a fixed-effects model whose
  weights do not vary within an individual. `show_fit_stats` gains
  `"between_r2"` and `"overall_r2"`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports the robust estimators
  [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
  and
  [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html).
  The note names the estimator, and `show_fit_stats` gains
  `"r2_robust"`, `"adj_r2_robust"`, and `"n_outliers"` for an `lmrob()`
  model.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports the instrumental-variable models of
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
  with the table of
  [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html). Its
  two-stage M- and MM-estimators (`method = "M"`, `"MM"`) have their own
  titles and take classical standard errors. The table of a fit no
  longer depends on which of the two packages was loaded last.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports the multinomial logit models of
  [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html)
  without random effects, with the table of
  [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html).
  `vcov` accepts `"HC0"` and `"CR1"`.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports the vector generalized linear models of
  [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html). The ordinal
  families (`cumulative()`, `propodds()`, `acat()`, `cratio()`,
  `sratio()`), `multinomial()`, the count and binomial families
  (`poissonff()`, `negbinomial()`, `pospoisson()`, `posnegbinomial()`,
  `binomialff()`, `betabinomial()`), and
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) take the table of
  their model. Any other family shows its rows grouped by linear
  predictor. The note of an ordinal model says which categories a
  positive coefficient makes more likely, `ci_method = "profile"` gives
  profile-likelihood intervals, and `nested = TRUE` compares models by
  likelihood ratio. A
  [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) model with
  `sm.os()` or `sm.ps()` terms is supported as well. The families with
  the table of their model have the AME, one per category for an ordinal
  or multinomial one, with or without smooth terms. `vcov` accepts
  `"HC0"`, `"CR0"`, and `"CR1"`. Standardized coefficients are refused.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `partial_type`: `"III"` tests each term with every other term in
  the model, interactions included. The default stays `"II"`, and the
  note names the type.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `order`, which reorders the coefficient rows inside each block
  by regular expressions, and `column_labels`, which renames the column
  headers by token.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gains `add_rows`: rows of text or numbers at the bottom of the table,
  above the fit statistics, one column per model. A row of whole numbers
  prints as counts, any other with `digits` decimals.

- `fit_stats_layout = "note"` moves the fit statistics out of the body,
  into one sentence per model at the head of the note: “N = 32, R² =
  0.83, AIC = 156.7.”

- `exponentiate` takes one value per model, matched by position or by
  the names of the models.

- `show_columns` gains `"partial_f"`, the partial F test of each term,
  `"df"` and `"ame_df"`, the degrees of freedom of each t test, and
  `"none"`, the fit statistics of the models alone.

- `show_columns` gains `"p_adj"`: under `p_adjust`, the adjusted
  p-values beside the raw ones.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` keep the raw value in `p_unadjusted`.

- `"partial_chi2"` covers
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html), and
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) models: the
  likelihood-ratio test of each term, or its Wald test under a robust
  variance or `partial_type = "III"`.

- The `"rmst"` and `"risk_diff"` columns cover
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html), `flexsurvreg()`,
  `flexsurvspline()`, and
  [`svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) models. A
  survey Cox model takes their standard errors from the replicate
  weights of its design.

- The `"rmst"` and `"risk_diff"` columns have a row for a transformed
  predictor, such as `log(x)`, `poly(x, 2)`, or `ns(x, 3)`: the
  difference for one more unit of the variable itself, on the row of its
  AME. `factor(x)` and a logical predictor get their rows too.

- Under a robust `vcov`, `"partial_f"` is the Wald F of that variance,
  on the degrees of freedom of the coefficient tests. Under `"CR0"` to
  `"CR3"` without `df`, it is the approximate Hotelling T² test (HTZ)
  with cluster-robust degrees of freedom.

- `show_columns` gains `"partial_p"`, the p-value of the test of each
  term, under a header that names the test: “p (F)” or “p (χ²)”. Under
  `p_adjust`, these p-values form a family of their own, in one table
  and across the tables of
  [`p_adjust_tables()`](https://amaltawfik.github.io/spicy/reference/p_adjust_tables.md),
  and the note says so. When the models of a table run two tests, the
  note defines the column once and names both.

- `show_fit_stats` gains `"log_lik"`, `"r2_deviance"`, `"concordance"`
  (Cox), `"pseudo_r2_ferrari"`
  ([`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html)), and
  `"delta"` (glmmTMB `nbinom1`). `"theta"`, `"alpha"`, and `"phi"` cover
  more classes.

- `vcov` accepts `"HC0"`, `"HC1"`, `"CR0"` to `"CR3"`, and `"CR1S"` for
  [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) models, `"HC2"` to
  `"HC5"` for those fitted by
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
  and `"CR1"` for glmmTMB and
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) models.

- `vcov` accepts `"HC0"` for
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`, and
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) models,
  weights and offset counted. A `clm()` model with `scale` or `nominal`
  terms, with `"symmetric"` or `"equidistant"` thresholds, or with the
  log-log link takes `"HC0"` and `"CR1"`, as does a log-log
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model. The refusal
  of `"HC1"` to `"HC5"` gives the reason.

- `vcov` accepts `"CR0"`, the cluster-robust variance without the
  small-sample factor of `"CR1"`, for
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  `mblogit()`, [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html),
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html),
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html),
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html), and
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) models.

- A [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model shows its
  smooth terms in a “Smooth terms (edf)” block, a
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) model its
  precision submodel (`y ~ x | z`) in a “Precision” block, and a
  sample-selection model its error terms (σ, ρ, the inverse Mills ratio)
  in an “Error terms” block.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  takes the extended-support beta regression that
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) fits when
  the outcome holds a 0 or a 1. The coefficients act on a latent
  outcome, as the note says, and the AME are on the observed one. The
  fit statistic `"nu"`, shown by default, is the exceedance parameter.
  `vcov` takes `"CR0"` and `"CR1"`.

- `keep` and `drop` take the exact name of a term, parentheses included
  (`keep = "log(bili)"`), besides regular expressions. `labels` renames
  the rows of the blocks (`"s(age)"`, `"rho"`).

- Models with different outcomes get an “Outcome” row when their column
  headers are spicy’s (“Model 1”, “Model 2”): unnamed models that share
  an outcome, or the unnamed slots of a partly named list. Labels given
  to every model head the columns as typed, without the row.
  `outcome_labels` forces the row or removes it.

- `reference_label` attaches without a space when it opens on `,`, `;`,
  or `:`: `", ref."` gives “T0 (2018), ref.”.

- [`glance()`](https://generics.r-lib.org/reference/glance.html) gains
  `logLik`, and `concordance` for a Cox model.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  `output = "long"` gain `exponentiated` and `partial_type`, and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  the degrees of freedom of a partial test.

- [`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
  gains the columns `vcov`, `ci_method`, `df`, `standardized`, `nested`,
  `columns`, `ame_re`, `fit_stats_default` and `fit_stats`: the values
  each class accepts for these arguments, the tokens of `show_columns`
  it takes, and the fit statistics it shows.

- Each family of models has its help page, named after the model
  ([`?table_regression_lm`](https://amaltawfik.github.io/spicy/reference/table_regression_lm.md),
  [`?table_regression_glm`](https://amaltawfik.github.io/spicy/reference/table_regression_glm.md),
  [`?table_regression_mixed`](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md),
  …). Each page lists, after its usage, the values its classes accept
  for the arguments that depend on the model. The tokens of
  `show_columns` and `show_fit_stats` have
  [`?table_regression_tokens`](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md),
  and the site has four new articles.

- In
  [`?table_regression`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  each argument gives its values as a list. The longer explanations are
  in sections of the page.

- The help pages and the articles link to the sections and the arguments
  they refer to. The links work on the website and in the HTML help of
  R.

#### Notes, styles, and outputs

- Every function that writes a Word file gains `word_append`: with
  `TRUE`, the table is added at the end of the file at `word_path`, on a
  new page. Tables of different functions can share one file. Adding to
  an existing file needs officer 0.7.7 or later.

- Every function that writes an Excel file gains `excel_append`: with
  `TRUE`, the table is added to the workbook at `excel_path`, on a new
  sheet. A sheet name already taken gets the suffix ” (2)“.

- Every function with a tinytable output gains `file`: the table is
  written to an `.html`, `.tex`, `.typ`, or `.md` file, by its
  extension. The `.html` page holds its style sheet and its script, and
  opens offline.

- The descriptive tables gain `word_template`: the table takes the
  styles and the page setup of a Word document.

- The table functions gain `note_source`, a source or credit line at the
  end of the note. `note`, `note_add`, and `note_source` accept a string
  in [`I()`](https://rdrr.io/r/base/AsIs.html), markup passed as it is
  to the output.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `source_place`: `"last"` sets the source of the data
  (`note_source`) on a line of its own at the end of the note.

- [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  gains `big_mark`, a thousands separator for the numbers of four digits
  or more (“7,846”); `sample_size`, which moves the sample size from the
  note to the column headers of the groups, or drops it; and
  `punct_space`, for the narrow no-break space of French.

- Word, gt, and tinytable HTML tables write a negative number with the
  minus sign (U+2212), as Typst and LaTeX did.
  `spicy_style(minus_sign = "ascii")` keeps the hyphen.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gain `factor_levels`: `"all"` shows the declared levels without
  observation, at 0, as `levels_keep` does for one it names
  ([\#12](https://github.com/amaltawfik/spicy/issues/12)).

- [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  gain `smd`, the standardized mean difference between the two groups of
  `by`, from the means, variances, and proportions of the design, and
  `effect_size_digits` for its decimals.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  gains `p_adjust`, which adjusts the p-values of the table as one
  family, one test per outcome.

- The console prints the label of each `by` group over its columns in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  its survey twin, and
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  and “95% CI” over “LL” and “UL” in the descriptive tables.

- French titles cover every model that
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  accepts, and the `jama` and `lancet` themes spell out “Moyenne” and
  “Médiane”.

#### Codebook

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains `data_files`, the data files the codebook describes: the header
  lists each with its format and its size. `checksum = TRUE` adds the
  SHA-256 checksum of each file.

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains `unweighted_note`: `FALSE` drops the sentence on unweighted
  counts, a string replaces it.

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains `id`, the column or columns that identify a row. A missing or
  repeated value is an error that names the rows, and the codebook names
  the identifier.

- In
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md),
  a note that starts with `"### "` is a heading.

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  gains `groups`, a named list of column selections. The variables
  follow the order of the groups, each group has its heading in the
  lists and in the PDF bookmarks, and `variables` and the Excel file
  gain a `group` column.

### Minor improvements and bug fixes

#### All tables

- spicy no longer imports stringr. The AME columns need marginaleffects
  0.29.0 or later.

- `style = "lancet"` writes “to” between the bounds of a column of
  intervals when a bound is negative, where the en dash ran into the
  minus sign.

- Counts and fit statistics of 10 million or more are printed in full,
  where “250000000” read “2e+08”.

- A console table wider than the console breaks between groups of
  columns or models and repeats the block headers in each panel. A group
  that does not fit alone breaks between its own groups first, and the
  two limits of a confidence interval stay together.

- A table with a β, η², or χ² column no longer warns “unable to
  translate” in a locale that is not UTF-8.

- The survey-design tables raise each warning of survey once per table
  and say why a cell shows a dash, in a warning (class
  `spicy_svy_estimation_failed`) and in the note.

- An Excel or Word file that is open in another program, or read-only,
  is refused with a message that says so. The descriptive tables check
  `excel_path` and `word_path` before they compute the table.

#### Rendering

- In Word, the header and the note of a table stay with its body across
  a page break, and the heading of a block stays with its first row.

- In French, the Word caption reads “Tableau 1 :”.

- In a Quarto document, an `output = "flextable"` table without
  `tbl-cap` shows its title above the table in Word, Typst, and PDF.

- In a Word document knitted with Quarto, a `"flextable"` table with a
  caption or a label no longer gives a file that Word refuses to open.

- A console table knitted to PDF draws its rules with ASCII characters,
  spells out the Greek letters, “\<=”, and “\>=” that the monospaced
  font lacks, and wraps its note at the width of the table.

- In LaTeX, the note of a tinytable or gt table is set flush left,
  without hyphenation.

- `output = "tinytable"` writes no caption for a table without a title,
  where it wrote an empty one.

- Excel sheets write each cell that shows one number as a number (the
  descriptive tables wrote text). A value half way between two displays
  is rounded as in the console: `6.2` for 6.25.

- In Excel, a cell of text that reads as a number, such as a model named
  “(1)” or a group named “2020”, no longer carries the “number stored as
  text” warning (openxlsx2 1.5 or later).

- In HTML, a long note no longer widens a tinytable or gt table, and a
  tinytable or flextable table wider than the page scrolls.

- A flextable table in an HTML page or a revealjs slide keeps
  flextable’s style sheet: its cells no longer take the font size and
  line height of the page, which ran a table off its slide.

- A flextable table knitted to PDF compiles with pdflatex, and sets a
  negative number with the minus sign of the table’s font, as wide as a
  digit.

- In Typst, a tinytable table wider than the page wraps its label column
  first and never sets a column narrower than its numbers. The note
  follows a body resized with `tinytable::style_tt(fontsize = )`.

- [`tinytable::save_tt()`](https://vincentarelbundock.github.io/tinytable/man/save_tt.html)
  now writes the PNG of a
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md),
  or
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  table.

- In a Word document knitted with Quarto, a `"tinytable"` table prints
  its labels and its note as typed, where Pandoc read them as markdown,
  and keeps the indent of its factor levels.

- tinytable 0.20.0 writes Word tables itself, in a knit to Word and with
  `tinytable::save_tt(x, "table.docx")`. A spicy table keeps in them the
  minus sign, the superscripts, the headers centered over their columns,
  and the smaller note with its italic “Note.”.

- gt tables keep their layout in a Quarto HTML document, a revealjs
  deck, and an R Markdown `html_document`, and under
  [`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html) and
  [`gt::as_raw_html()`](https://gt.rstudio.com/reference/as_raw_html.html).
  They rule off the blocks of a regression table.

- A gt table knitted to Typst indents its factor levels, and no longer
  breaks a cell such as “g = 0.02” or a short label of a wide
  descriptive table.

- The Word table of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  uses a fixed layout, so that LibreOffice places “95% CI” over its two
  columns.

- Under `digits = 0`, an estimate with its stars stays aligned with the
  others in the rich outputs. So does an estimate marked with letters,
  as under `stars = c(a = 0.001, b = 0.01)`, in every output.

- In the rich outputs of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  the test of a term is one column, “χ²” with “4.52 (2)”. With
  `show_columns = "p"`, a negative fit statistic no longer prints
  `<.001`.

#### Descriptive tables

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  no longer names in its note a variable that `levels_keep` leaves
  without any level.

- The survey tables find a weight column whose name is not syntactic.

- The note of a weighted descriptive table names the weights by the
  label that `labels` or `note_labels` gives their column.

- The note of
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  names the cluster column by the label that `labels` or `note_labels`
  gives it.

- [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  accepts `model = "All"` under a renamed margin, and its error lists
  the label the header shows.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  accepts columns taken by position, as in `cross_tab(d[, 2], d[, 1])`,
  where it stopped on a missing argument.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  refuse a plain list, and a survey design with a pointer to
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md).
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md)
  refuse a design and show how to add the score to it.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  writes `χ²(df) = …` in its note, where it wrote `Chi-2(df) = …`.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  keeps a variable named `..spicy_w`. Its values were replaced by the
  weights.

- [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  keeps its weights when a covariate is named `weights`. The covariate
  was taken for the weights.

- Under `p_adjust`,
  [`glance()`](https://generics.r-lib.org/reference/glance.html) of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  and their survey twins gains `p_unadjusted`, next to `p.value`.

- In the console, `table_categorical(assoc_ci = TRUE)` prints the
  interval in the cell of the measure: `.52 [.21, .74]`.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  keeps the levels of a variable with no observed value when `by` has
  missing values, with a dash in every group. The call stopped under
  `rescale = TRUE`.

- `table_categorical_svy(proportion_ci = TRUE)` gives the intervals of a
  variable with missing values on a calibrated or post-stratified
  design. They were all dashes.

- `table_continuous(weights = , smd = TRUE)` gives an SMD of 0 for two
  groups constant at the same value, and a dash with a warning when the
  two constants differ, as it does without weights. A rounding residue
  in the weighted SD gave numbers such as 1.15 or -1.7e+16.

- [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md)
  labels the respondents who left the question blank “(No answer to the
  question)”, as its note says.

- The `Weight:` line of
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  and [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  names the weights as the note of a regression table does: `w` for
  `d$w`, an expression as written, and “(applied)” for weights that have
  no name.
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  named `w * 2` `w`, and
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  stopped at printing on a long expression.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) takes
  `weights = {{ w }}` inside a function, as
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  does. The call failed. Both stop with a clear error when the caller of
  that function left `w` out.

- [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  names `by = interaction(...)` by its arguments when one of them holds
  a comma, such as `ifelse(y > 3, "hi", "lo")`. The title was cut at
  each comma.

- [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  take a long expression as a variable or as `by`.
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md)
  repeated its title on each line of the expression, and
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
  stopped when given vectors.

- [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
  show the group of missing values of a `by` made with
  [`addNA()`](https://rdrr.io/r/base/factor.html). Its cells were empty,
  and the test left the group out.

#### Codebook

- [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
  names its date row “Generated on”, where it said “Date”. The PDF and
  the Excel file carry “Codebook – title – subtitle” as the title in
  their properties.

- In French, the notes of the PDF take a no-break space before “%” and
  inside guillemets, and a narrow one before “;”, “!”, and “?”, typed or
  not.

#### Regression tables

- The random-effect LR test of a log-binomial or inverse-link
  `glmmTMB()` model is computed, where its row was dropped with a
  warning.

- A `glmmTMB()`, [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html), or
  `clmm()` model whose random term has many effects, as
  `ar1(time + 0 | id)` over 20 times, or a random slope on a predictor
  in large units, as an income, is no longer called a singular fit when
  its variances are not near 0. The table gave the warning and, for
  `glmmTMB()` and [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html), left
  out the standard errors of its variances.

- The coefficients of a `glmmTMB()` model keep their standard errors
  beside a variance estimated at 0. All were empty when a predictor was
  in large units.

- A beta regression fitted with `betareg.control(hessian = TRUE)` has
  its standard errors when a predictor is in large units, as an income.
  They were empty.

- [`mclogit::mclogit()`](https://melff.github.io/mclogit/reference/mclogit.html)
  models, and `mblogit()` models with random effects, are refused by
  name, where they stopped on an R error.

- The factors of a Bayesian model are shown as in the other models, with
  a header, the reference row, and the levels by their names:

  - brms: when a level holds a space or a sign, and for a character
    variable or a [`factor()`](https://rdrr.io/r/base/factor.html)
    written in the formula. The rows read `doselowdose`, without header
    or reference.
  - [`stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html):
    for a character variable or a
    [`factor()`](https://rdrr.io/r/base/factor.html) written in the
    formula. The levels came twice, without header.
  - A level whose name brms rewrites takes one row when a brms model
    sits beside a model of another class. It took two.

- A `labels` key for an interaction that matches no row warns, where it
  was ignored.

- Interactions with an rms
  [`rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html) spline or a
  fixest [`i()`](https://lrberge.github.io/fixest/reference/i.html) term
  are grouped under a header, as
  [`lm()`](https://rdrr.io/r/stats/lm.html) interactions are, and their
  `labels` key names it.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) keeps the
  engine’s term names.

- The notes no longer write a name between backticks, which LaTeX
  printed as an opening quote.

- A model that did not converge is disclosed for every class whose
  fitted object records it, among them
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html), `clm()`,
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html): a note under the
  table and a `spicy_nonconvergence` warning. Only `glmmTMB()` models
  had them. The warning names the control argument that raises the
  budget of the class, and the note says the fit statistics are computed
  at the stopping point. For `glmmTMB()`, it reads the optimizer’s codes
  9 and 10 as “function evaluation limit reached” and “iteration limit
  reached”.

- [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html),
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html),
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html), and
  `flexsurvreg()` can stop before the maximum of the likelihood and
  record that they converged, as with a calendar year among the
  predictors. The note and the warning then say how far from it the
  estimates may be, from 10% of a standard error, and the warning says
  to center the year. Nothing told of it: a Gompertz `flexsurvreg()`
  model gave -0.0015 (p = .98) for a year whose coefficient is -0.206 (p
  \< .001) once centered.

- The note gives the rows each model removed for a missing value: “Rows
  with missing values removed: 12.”

- In a table of several models, the levels of a factor keep their order
  when the first model lacks one of them.

- Under `vcov = "CR0"` to `"CR3"`, a table of ten coefficients on 5,000
  rows in 500 clusters takes about 1 second, where it took 5 to 8.

- The Nakagawa R2 of a mixed model is computed only when the table shows
  it: a table without its rows no longer refits the null model, which
  took minutes on some `glmmTMB()` fits. It no longer needs the
  performance package for any family.

- With `show_re = FALSE`, the table of an lme4 model no longer computes
  the standard errors of its random effects: on a million rows it takes
  about 1.5 seconds, where it took 12 to 15. The null model of the
  random-effects test is no longer fitted either.

- The likelihood-ratio test of the random effects of a
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model no longer
  takes a predictor named `w` for the weights of its null model.

- The likelihood-ratio test of the random effects is reported for a
  mixed model fitted with an offset, where the note left it out.

- For a [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model
  fitted with `offset =`, the null model of this test keeps the offset.
  The test compared the model with one fitted without the offset.

- Average marginal effects:

  - The AME of a predictor transformed in the formula, as `log(x)`,
    `sqrt(x)`, or `I(1 / x)`, is averaged over every observation of the
    model. The observations next to the edge of the domain were left out
    without a warning, and the AME of `log(x)` was wrong when the values
    of `x` span several orders of magnitude.
  - When the average slope of such a predictor does not exist, as for
    `sqrt(x)` with zeros among the values of `x`, its AME cells are
    empty, with a warning and a note. The table showed an average over
    the other observations.
  - A number that enters through `factor(k)` and through another term,
    as in `y ~ factor(k) + k:x`: the AME sit on the rows of its levels.
    They had two rows of their own, both named `k`.
  - The AME cells stay empty, with a warning, when the data changed
    after the fit (rows dropped, values recoded). The AME were averaged
    over the new data.
  - A factor of the data put in another order after the fit, with
    [`relevel()`](https://rdrr.io/r/stats/relevel.html) or
    `factor(levels = )`: the table reads the levels of the fit. The AME
    took the new first level for their reference without a word, as did
    the RMST and risk-difference columns, and a
    [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) or fixest model
    lost its reference row.
  - A factor put in another order in the formula, `relevel(g, "b")`,
    `factor(g, levels = )`, or `fct_rev(g)`: the AME sit on the rows of
    the term, against its reference. They sat on rows of their own,
    against the first level of the data, and those of
    `relevel(factor(g), "b")` took the wrong reference.
  - A factor whose coding has another reference than its first level
    ([`contr.SAS()`](https://rdrr.io/r/stats/contrast.html),
    `contr.treatment(base = 2)`): the AME are against the reference of
    the coefficients. They were against the first level.
  - A [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) or
    [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted
    without `data` gets its AME. The cells were empty.
  - A fixest model fitted with `lean = TRUE` on data named like a
    function, `d` for one, gets its AME. The cells were empty, with a
    warning.
  - The AME of a weighted fixest model fitted with `lean = TRUE` take
    its weights. They were averaged without them.
  - An instrumental-variables
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    model has the AME of a regressor that an instrument reads too, `z`
    in `y ~ z | x ~ v + v:z`. It was missing without a word. The
    response had a row of its own, at 0, when an instrument was computed
    (`rank(v)`).
  - With an endogenous regressor computed from the other rows,
    `I(x - mean(x)) ~ v`, the AME cells of
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    are empty, with a warning. The AME of `x` was halved.
  - A [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    model with
    [`i()`](https://lrberge.github.io/fixest/reference/i.html) among its
    instruments, another period in the response or in an instrument
    (`d(y) ~ x + z`), or fixed effects such as `l(id)` or
    `cut(z, quantile(z))` has its AME. The column was empty. With
    `l(x)`, `f(x)`, or `d(x)` among the regressors the cells are empty,
    and the warning gives the reason.
  - The variable of a varying slope of
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    (`| id[x]`) has no AME, nor do the variables of the fixed effects in
    `y ~ i(g, year) | g + year`: the standard errors left out the
    uncertainty of the fixed effects.
  - A fixest model fitted on a factor that carries its own contrasts:
    the AME cells are empty, with a warning that gives the reason. The
    AME of the factor read 0. One fitted under another `contrasts`
    option has the AME of its levels, which read 0 too.
  - A term computed on the data, such as `I(x - mean(x))`,
    `I(x / sd(x))`, or `log(x / mean(x))`: the AME are those of the
    model fitted on the column computed beforehand. The AME of `x` was
    halved and those of the other predictors were shifted, without a
    word.
  - `rank(x)` or `ave(x, g)` in the formula: the AME cells are empty,
    with a warning that names the term. With `cut(x, 3)` or
    `x > median(x)`, only the AME of `x` is empty. The table showed
    numbers that measured nothing, a 0 among them.
  - A predictor whose name is not syntactic, `` `my age` ``, has its AME
    on the row of its coefficient. The AME column of an
    [`lm()`](https://rdrr.io/r/stats/lm.html),
    [`glm()`](https://rdrr.io/r/stats/glm.html), or
    [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) model was
    empty, with a warning. Other models put the AME on rows of their
    own.
  - They also stay empty when the data of the model are no longer found
    and a predictor enters it only through a term such as `I(abs(x))` or
    `I(x == 1)`. The AME were computed on the values of the term. So was
    the AME of `x` in `y ~ x + I(x > 2)`, which is now empty too.
  - When the data of a fit are not all found again, the AME are computed
    on its model frame, with one warning per table that says so.
  - The AME of a
    [`stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html)
    or `brm()` model are averaged over the data stored in the fit. They
    ran over the object named in its call, which may have changed since.
  - The AME of a `dynlm()` model are matched to the rows of the series
    by position. Some were averaged over the wrong rows.
  - The AME of a `glmmTMB()` model whose formula holds a vector kept
    outside the data, as the `k` of `cut(x, breaks = k)`, are computed.
    They read 0.
  - A predictor whose own coefficient is not estimated while another of
    its terms is, as in `y ~ I(2 * x) + x`, gets a warning that says why
    its AME is empty.
  - A model whose formula reads a column out of a data frame, as
    `lm(d$y ~ d$x)`, has no AME, and the warning gives the reason. They
    were shown as 0.
  - A character predictor held in a term such as `I(g %in% c("a", "b"))`
    has one AME row per level.
  - A model fitted inside a function: the AME are averaged over the rows
    of the fit. Those of an
    [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html),
    [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html),
    [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
    [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html), or
    [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) model were
    averaged over a data frame of the same name found in the workspace,
    and those of an [`lm()`](https://rdrr.io/r/stats/lm.html),
    [`glm()`](https://rdrr.io/r/stats/glm.html), or
    [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model whose
    `subset` is a variable of the function, over every row of the data.
  - A model fitted without `data`, on variables of the workspace or
    inside [`with()`](https://rdrr.io/r/base/with.html), with a term
    such as `I(x^2)`: the AME were wrong, taken on the values of the
    term in place of those of the variable. They are computed on the
    variables, and left empty with a warning when these have changed
    since the fit.
  - A constant of the formula, such as `m` in `I(x - m)` or the knots of
    `ns(x, knots = k)`: the AME no longer come with a warning that it is
    not in the data.
  - A variable that enters the model only through
    [`offset()`](https://rdrr.io/r/stats/offset.html) no longer has an
    AME row. Nor does one whose term is taken out of the formula
    (`y ~ x + z - z`).
  - A model fitted with an `offset` argument kept outside the data, on a
    `subset` or with missing values: the AME take the offset of the rows
    of the fit. They took it from other rows and were wrong, for
    [`glm()`](https://rdrr.io/r/stats/glm.html),
    [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
    [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
    [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html), `glmrob()`,
    [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html), and
    [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) models.
  - A [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
    [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model with an
    `offset` argument and a link other than the identity, or a
    [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
    with an offset: the AME count the offset. They left it out and were
    wrong.
  - An [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with
    an `offset` argument has no AME, with a warning:
    [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) leaves that argument
    out of its fit.
  - A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
    with an offset has no AME, and the warning gives the reason. Asking
    for them could stop R.
  - A `glmmTMB()` or fixest model whose `offset` argument is a vector
    kept outside its data has no AME, and the warning says how to refit.
  - An [`lm()`](https://rdrr.io/r/stats/lm.html) or
    [`glm()`](https://rdrr.io/r/stats/glm.html) model with an aliased
    coefficient keeps the standard errors of its AME, as does a
    `glmmTMB()` model with random effects. They were empty.
  - An aliased predictor of a
    [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
    [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), or
    [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model has empty
    AME cells. It showed an AME of 0.
  - A [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
    [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), or
    [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model with
    an aliased predictor keeps the AME of its other predictors, as does
    a `glmmTMB()` model without random effects. They were empty.
  - [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html): the
    standard errors were several times too large or too small, and are
    corrected.
  - The AME use the fitted spline basis and offset of
    [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html), the fitted
    knots of [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), and the
    offset of [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
    [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), and
    [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html).
  - [`rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) shows its AME, as
    does an [`lm()`](https://rdrr.io/r/stats/lm.html),
    [`glm()`](https://rdrr.io/r/stats/glm.html),
    [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), or
    [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model whose
    factor has a level without observations, and `clm(nominal = )` those
    of its nominal predictors.
  - A factor with a level that no observation holds, under sum-to-zero
    or SAS contrasts, as an ordered factor, or in a model without
    intercept (`y ~ 0 + g`): the AME of its levels are measured against
    the first level with observations. In
    [`lm()`](https://rdrr.io/r/stats/lm.html),
    [`glm()`](https://rdrr.io/r/stats/glm.html), and
    [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
    models they were measured against the empty level and were wrong,
    and that level had an AME of its own. A
    [`feols()`](https://lrberge.github.io/fixest/reference/feols.html)
    model showed one AME row too many.
  - A [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) model
    fitted on a domain of a calibrated design has its AME, as does a
    [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model
    fitted on a domain that holds no observation of a level of a factor.
    The column was empty.
  - A predictor made by [`scale()`](https://rdrr.io/r/base/scale.html)
    in the data (`d$x <- scale(d$x)`) is a matrix of one column. A
    [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
    [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
    [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html),
    [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
    [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html), or
    [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
    model with such a predictor has its AME. The whole column was empty.
  - A model with a matrix among its predictors (`d$M <- cbind(a, b)`,
    then `y ~ M + g`) has the AME of each column of the matrix and of
    `g`. The whole column was empty. A matrix read by a function, as in
    `log(M)`, has no AME, with a warning and a note.
  - [`lm()`](https://rdrr.io/r/stats/lm.html) under a cluster-robust
    `vcov`: the Satterthwaite degrees of freedom hold whatever the
    formula ([`I()`](https://rdrr.io/r/base/AsIs.html),
    [`poly()`](https://rdrr.io/r/stats/poly.html), splines, a constant
    kept outside the data), and for `"ame_p"` or `"ame_ci"` shown
    without `"ame"`.
  - [`lm()`](https://rdrr.io/r/stats/lm.html) under `vcov = "CR2"` or
    `"CR3"`: a predictor found only in an interaction (`y ~ x:g`), a
    logical predictor, and a character predictor have their AME rows.
    They were missing.
  - [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
    [`ols()`](https://rdrr.io/pkg/rms/man/ols.html), and
    [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) under
    `vcov = "CR0"`: the AME take the cluster-robust standard errors of
    their coefficients, and a
    [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) or
    [`bootcov()`](https://rdrr.io/pkg/rms/man/bootcov.html) fit starts
    from its model-based variance.
  - glmmTMB binomial models with a
    [`cbind()`](https://rdrr.io/r/base/cbind.html) response: the AME are
    weighted by the trials whatever the glmmTMB version.
  - A weighted [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) or
    [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with missing
    values: the AME are weighted.
  - A model that has no AME leaves its AME cells empty with one warning
    per table, which gives the reason. A
    [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
    [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model left
    them empty without a message.
  - A model without a predictor, such as `y ~ 1`, has no AME, and the
    warning says so. It quoted an error of marginaleffects on an
    argument the table does not have, and for an
    [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model spoke of
    robust variances.
  - A date, a date-time, or a `difftime` predictor has its AME: per day,
    per second, and per unit of the `difftime`. The AME column was
    empty, and the row was missing under `vcov = "CR2"`.
  - A predictor that holds its number under another class, such as a
    `table`, a `yearmon`, a `yearqtr`, or a `units` column, has its AME.
    One such predictor emptied the whole AME column, with a warning, and
    a [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model
    lost its RMST and risk-difference rows for it without a message.
  - The AME of two variables that share a term, as in
    `I(log(x) - log(z))`, have a row each. The table showed the AME of
    one of them on the row of the term, and could leave out that of the
    other. The RMST column of a
    [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) or
    [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model had
    no row for either.
  - A number whose values the formula names, as in
    `factor(k, labels = c("a", "b", "c"))`, has its AME on the rows of
    these levels. The AME column was empty, or had one row `k`, with the
    AME of the second level alone.
  - A number that the formula reads as classes, as in
    `haven::as_factor(q)`, `ordered(k)`, or `cut(k, 3)`, has the AME of
    each class against the reference. The AME column was empty, or
    showed 0 without a standard error.
  - A level whose name holds ” - “, such as”Yes - daily”, has its AME on
    its row. The cell was empty.
  - A `clm()` model whose formula computes the outcome, as in
    `clm(cut(y, 3) ~ x)`, has its AME. The cells were empty.
  - A [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
    whose response is a `Surv` column of the data has its AME. A `Surv`,
    data frame, or `POSIXlt` column that the model does not read no
    longer empties the AME column.
  - A column of the data named `group`, `term`, `contrast`, `by`,
    `estimate`, `std.error`, `statistic`, `p.value`, or `conf.low` no
    longer empties the AME column, as did `group` in
    `lm(weight ~ group, PlantGrowth)`. Beside a column named
    `contrast_a`, each AME row came once per value of that column.
  - A predictor that names no column of the data, as `get("x")`, has no
    AME, and a warning says so. The cell was empty without a message.
  - An [`lm()`](https://rdrr.io/r/stats/lm.html) or
    [`glm()`](https://rdrr.io/r/stats/glm.html) model fitted on data of
    more than 100 columns has its AME without a warning about the number
    of columns.
  - The AME rows of variables without a coefficient of their own, such
    as `a` and `b` in `y ~ b:g + a:g`, follow the order of the formula.
    They were in alphabetical order.

- fixest models:

  - The AME sit on the rows of their coefficients, one per level of a
    factor, take the reference of `i(x, ref = )`, and keep the weights
    when rows were dropped for missing values.
  - [`feols()`](https://lrberge.github.io/fixest/reference/feols.html),
    and
    [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
    with an estimated dispersion, take the degrees of freedom of
    fixest’s own p-values for their intervals and AME. Under clustering
    both were too narrow.
  - The AIC and BIC are those of the
    [`lm()`](https://rdrr.io/r/stats/lm.html),
    [`glm()`](https://rdrr.io/r/stats/glm.html), or
    [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) twin, and
    `nested = TRUE` gives two
    [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
    models the likelihood-ratio test of their
    [`glm()`](https://rdrr.io/r/stats/glm.html) twins.
  - [`femlm()`](https://lrberge.github.io/fixest/reference/femlm.html)
    models, and
    [`feglm()`](https://lrberge.github.io/fixest/reference/feglm.html)
    models with a Gaussian, Gamma, or quasi family, no longer fail.
  - The AME of a model fitted with `subset`, or with rows of zero
    weight, are averaged over the rows of the fit. They ran over every
    row of the data.
  - The McFadden R-squared of a Poisson, binomial, or negative-binomial
    model with weights or an offset is that of its
    [`glm()`](https://rdrr.io/r/stats/glm.html) twin. Its null model
    left out the offset and the weights, and the value could be
    negative.
  - [`femlm()`](https://lrberge.github.io/fixest/reference/femlm.html)
    and
    [`fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html)
    models called with `weights` are refused: fixest ignores the
    weights. A weighted
    [`femlm()`](https://lrberge.github.io/fixest/reference/femlm.html)
    stopped on an R error.

- The fit statistics of [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), and
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) models are those of
  their [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), or
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) twins.

- With `p_adjust`, the test of a term counts once in its family, not
  once per row, and the intercepts of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) or
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model are left out of it. The adjusted p-values were too large.

- Under `p_adjust`, the note says “P-values adjusted” only when the
  table shows p-values or stars. When it shows only the p-values of the
  RMST or risk-difference column, the note names them: “dRMST p-values
  adjusted for 2 tests (Holm method).”

- The legend of the stars is printed only when the table shows a column
  the stars mark.

- `standardized = "refit"` on
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html) tests the
  standardized coefficients at a dispersion of 1. Their p-values could
  be too small.

- `standardized = "refit"` refits a
  [`glm()`](https://rdrr.io/r/stats/glm.html) fitted with
  `method = brglm2::brglmFit` by its own bias reduction. It refitted by
  maximum likelihood.

- `standardized = "refit"` keeps an offset given through the `offset`
  argument of [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html). The model was refitted
  without it, and the standardized coefficients were those of the model
  without offset.

- `standardized = "refit"` refits a mixed model fitted with `subset` on
  the rows the model used. A condition on a numeric variable of the
  model was applied a second time, to the standardized values: the
  coefficients came from the rows that passed it, without a warning.

- `standardized = "refit"` gives the standardized coefficients of a
  mixed model fitted with `weights`, an offset, or a `subset` on a
  variable outside the model. They were left out, with a warning about
  function calls in the formula. An
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) with an
  [`offset()`](https://rdrr.io/r/stats/offset.html) in its formula is
  refitted too, where it fell back to `"posthoc"`.

- `standardized = "refit"` keeps the random terms of a mixed model as
  they were fitted: in `(0 + x | g)` or `(x || g)`, the covariate is
  divided by its standard deviation without being centered. Centering it
  changed the model and its coefficients. The same goes for a function
  of a covariate, `(log(x) || g)`, and for the `ziformula` of a
  `glmmTMB()` model. With a `dispformula` without a constant, `~ 0 + x`,
  there are no standardized coefficients, and the warning says why.

- `standardized = "refit"` no longer refits a model with `x` beside
  `log(x)`, `sqrt(x)`, or `1 / x`. The function was computed on the
  z-scores, a logarithm on the rows above the mean alone. An
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) falls back to `"posthoc"`,
  and a mixed model has no standardized coefficients, with a warning.

- `standardized = "refit"` keeps the variance and correlation structure
  of an [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model. The
  covariate of
  [`varPower()`](https://rdrr.io/pkg/nlme/man/varPower.html),
  [`varConstPower()`](https://rdrr.io/pkg/nlme/man/varConstPower.html),
  [`varFixed()`](https://rdrr.io/pkg/nlme/man/varFixed.html), or
  [`corExp()`](https://rdrr.io/pkg/nlme/man/corExp.html) was
  standardized with the predictors, which changed the coefficients. The
  refit also works with `corAR1(form = ~ visit)` and a numeric `subset`,
  where it failed. A
  [`varPower()`](https://rdrr.io/pkg/nlme/man/varPower.html) without
  `form` is refused: its covariate is the fitted values.

- Standardized coefficients divide by the standard deviation of the
  outcome only for a model that is linear in it: a Gaussian or Student
  family with the identity link. Under another link or family, only the
  predictors are standardized. This changes the coefficients of:

  - a Gaussian
    [`stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html)
    or `brm()` model with a log or inverse link, which were divided by
    SD(Y);
  - a Student `brm()` or glmmTMB model with the identity link, which
    were not;
  - a Gaussian [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)
    model with a log link, whose refit was that of another model;
  - a Gaussian glmmTMB model with a log link, which had none.

- A [`glm()`](https://rdrr.io/r/stats/glm.html) with the identity link
  and `family = gaussian()`, or
  [`quasi()`](https://rdrr.io/r/stats/family.html) with a constant
  variance, has the standardized coefficients of the same
  [`lm()`](https://rdrr.io/r/stats/lm.html). Only its predictors were
  standardized.

- The standardized coefficients of a `brm()` model with a transformed
  outcome, as `log(y) ~ x`, use the standard deviation of the
  transformed outcome. They used that of `y`.

- The note says when the outcome is not standardized, for every
  `standardized` method. Under `"refit"` and `"posthoc"` it said that
  the outcome of a [`glm()`](https://rdrr.io/r/stats/glm.html) was
  standardized, and under `"basic"` and `"smart"` it did not say.

- The note defines the standardized coefficients by the method that
  computed them, where it named the one asked for: a mixed model is
  always refitted, and `"refit"` falls back on `"posthoc"` for a model
  that cannot be refitted. It defines none when no coefficient could be
  computed.

- The warning on the standardized coefficients of interactions and
  transformed terms describes the method that computed them, where it
  described the one asked for. A model without standardized coefficients
  no longer gets it.

- Standardized coefficients leave out the rows of zero weight. For every
  `standardized` method, the standard deviations of an
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), or rstanarm
  model are taken on the rows of positive weight, and the coefficients
  are those of the model fitted without these rows.

- The standardized coefficients of a weighted model use weighted
  standard deviations, for every `standardized` method, and `"refit"`
  weighted means. They were unweighted. The prior weights of a binomial
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), or glmmTMB model
  count trials, and a grouped model gives the standardized coefficients
  of its 0/1 rows.

- `standardized` works for a weighted Gaussian brms model
  (`y | weights(w)`). It was refused.

- Under a cluster-robust `vcov`, the standardized coefficients of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) (`"posthoc"`, `"basic"`,
  `"smart"`) are tested on the degrees of freedom of its coefficients.
  They were tested on the residual ones. Under bootstrap and jackknife,
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) gives them
  `df = Inf`.

- An [`lm()`](https://rdrr.io/r/stats/lm.html) without intercept keeps
  the standardized coefficient of its first predictor. The cell was
  empty.

- With an aliased predictor and a robust `vcov`, each standardized
  coefficient of an [`lm()`](https://rdrr.io/r/stats/lm.html) has its
  own standard error. They were shifted by one row.

- `table_regression_uv(method = "glm", ci_method = "profile")` gives
  profile-likelihood intervals. It was refused.

- The refusals of `ci_method = "profile"` and of the `"r2"` and
  `"adj_r2"` columns name the class of the model and propose only what
  that class takes.

- `vcov = "CR1"` counts only the clusters present in the data for
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html),
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html), and
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) models. The
  unused levels of a factor `cluster` made their standard errors
  slightly too small.

- The cluster-robust standard errors of a
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`,
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), or
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model with an
  offset count the offset. They left it out and were wrong.

- The cluster-robust standard errors of a
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`, or
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model hold
  beside a predictor that is not centered, such as a calendar year and
  its square. A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model
  was an error, and the standard errors of the other two were wrong.

- `vcov = "CR0"` counts the weights of an
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), or
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model, and gives a
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with an
  estimated dispersion the standard errors of the same
  [`glm()`](https://rdrr.io/r/stats/glm.html). Both were wrong.

- A `clm()` model fitted with `sign.location = "positive"` has the
  standard errors of its fit under `vcov = "CR1"`. They were wrong.

- A weighted [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), or
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model that went
  through [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) gets a
  warning: the variance it carries leaves the weights out, and
  `vcov = "CR0"` with `cluster` counts them. So does a weighted model
  that went through
  [`bootcov()`](https://rdrr.io/pkg/rms/man/bootcov.html).

- A [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with an
  estimated dispersion that went through
  [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html) gets a warning:
  `vcov = "CR0"` with `cluster` gives the standard errors of the same
  [`glm()`](https://rdrr.io/r/stats/glm.html).

- An [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with an
  `offset` argument gets a warning:
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) leaves that argument
  out of its fit.

- A [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model written with
  [`rms::strat()`](https://rdrr.io/pkg/rms/man/rms.trans.html) gets a
  warning: [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) leaves the
  prefixed term out of its fit, and the model is not stratified.

- A [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model with a
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term
  keeps the standard errors of its fit under `vcov = "CR0"`, and its
  `nested = TRUE` comparison is a Wald test on that variance, as for
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html). The standard
  errors were wrong and the comparison was a likelihood-ratio test.

- A [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model with a
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term that
  went through [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html)
  gets a warning: [`robcov()`](https://rdrr.io/pkg/rms/man/robcov.html)
  builds its sandwich on the robust variance of that term.

- A [`cph()`](https://rdrr.io/pkg/rms/man/cph.html),
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html), or
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) model whose
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term rms
  does not read as clusters gets a warning:
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) takes
  [`rms::cluster()`](https://rdrr.io/pkg/rms/man/cluster.html) for a
  covariate, and [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) and
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) leave the term out.

- An [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html), or
  [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) model whose
  response is a factor gets a warning: it was fitted on the integer
  codes of the levels. So do the `lmrob()` and `mmrm()` models, and a
  Gaussian `glmmTMB()` model for a factor of three levels or more. The
  table of such an [`rq()`](https://rdrr.io/pkg/quantreg/man/rq.html)
  model stopped with an error under `vcov = "iid"` and `"ker"`.

- `"sigma"` of a [`glm()`](https://rdrr.io/r/stats/glm.html) or a fixest
  GLM is the square root of the dispersion, not the dispersion. It is
  blank where a model has no residual scale:
  [`glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html), mgcv
  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html) and
  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html), glmmTMB
  negative-binomial and beta models, a stratified
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html).

- The random-effects test of a `clmm()` model with the cloglog or loglog
  link and a single random intercept is corrected.

- The random-effects test was missing from the note of an lme4, glmmTMB,
  or `clmm()` model with a transformed term (`log(x)`, `factor(x)`,
  `poly(x, 2)`) or an [`offset()`](https://rdrr.io/r/stats/offset.html)
  term, and from that of an
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model fitted by
  REML with an aliased predictor. With an `offset =` argument, the test
  ignored the offset and was wrong.

- The random-effects test in the note counts the parameters of the
  covariance structure: 2 degrees of freedom for `diag(x | g)`,
  `(x || g)` in `glmmTMB()`, and
  [`pdDiag()`](https://rdrr.io/pkg/nlme/man/pdDiag.html) in
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html), where it had 3, and
  2 for `ar1()` over five times, where it had 15.

- The two terms of `(x || g)` in
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), or of
  `(1 | g) + (0 + x | g)`, are shown under `g`. The second was named
  `g.1`, the note spoke of several grouping factors, and
  `re_test = "lrt"` left its p-value blank.

- `re_ci = "profile"` gives its interval to the second term of
  `(x || g)`, whose cells were empty. In a table of several mixed
  models, the rows of a grouping factor stay together.

- In an [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), or
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model, the
  correlation of two random effects keeps its standard error and
  interval when a name holds a comma: a slope written `poly(x, 2)` or
  `ns(x, 3)`, a level such as `"Bern, city"`. They were empty.

- A mixed model without a fixed coefficient, such as
  `lmer(y ~ 0 + (1 | g))`, shows its random effects. The table stopped
  with an error.

- An [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) model with a
  constant alone, `ivreg(y ~ 1 | 1)`, has its table. It stopped with an
  error.

- In a `glmmTMB()` model, the standard error and interval of a random
  effect are no longer left empty beside a term with a structured
  covariance, or when the name of the effect holds `^` or `+` (`I(x^2)`,
  a level `65+`) or, for a correlation, a comma. A correlation without a
  standard error, as in a fit made with `se = FALSE`, has its row.

- A `glmmTMB()` model fitted with `glmmTMBControl(full_cor = FALSE)` is
  refused with the reason. The table stopped on an R error or, for
  `ar1()`, showed a wrong standard deviation.

- A `glmmTMB()` model without a residual variance (`dispformula = ~0`)
  has no residual row, which read 0.00.

- An lme4 [`diag()`](https://rdrr.io/r/base/diag.html) structure no
  longer has a correlation row, which read

  0.  

- When the model without random effects cannot be fitted, the note
  leaves the random-effects test out and a warning says why.

- `re_test = "lrt"` tests a random slope without intercept,
  `(0 + x | g)`, when it is the only random term of the model. Its row
  was left empty, with a warning.

- `re_test = "lrt"` tests the random slope of a factor of two levels,
  and the only slope of `lme(random = ~ 0 + x | g)`. The first was left
  empty without a message. A factor of three levels or more has several
  standard deviations and no test: a warning says so.

- `re_test = "lrt"` tests each term of a bar without covariances,
  `(x || g)` or `diag(x | g)`, and the terms beside another covariance
  structure, such as `(1 | h) + ar1(t + 0 | g)`. Only the structured
  term is left without a test, with a warning. With `(f || g)`, `f` a
  factor, or with `ar1()` in a `glmmTMB()` model, the call could end the
  R session.

- `re_test = "lrt"` drops a conditional random term of a `glmmTMB()`
  model with `ziformula = ~ .` from the conditional part alone. The term
  also left the zero-inflation, and its statistic was that of the two
  terms.

- The test of random effects that explain nothing has a p-value of 1. A
  rounding difference between the two log-likelihoods could make it 0.5.

- A Gaussian `glmmTMB()` model with another link than the identity has
  its residual row, `σ (Residual)`, as the same
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model.

- `glmmTMB()` leaves two formulas out of the fit without a message: a
  `ziformula` with an offset and no coefficient, `~ 0 + offset(v)`, and
  the `dispformula` of a family without dispersion parameter, such as
  [`poisson()`](https://rdrr.io/r/stats/family.html). The table gives a
  warning.

- The verdict “singular fit” of a `glmmTMB()` model no longer depends on
  the unit of the response under a log or an inverse link, a dispersion
  formula, a `t_family()`, or a `skewnormal()`. With a response in
  thousands, a `gaussian("log")` model was called singular and lost the
  standard errors of its random effects.

- The note and the warning of a singular fit say that a correlation is
  at its limit. They said +1 or -1, which is not the limit of every
  structure.

- The random effects of `(poly(x, 2) | g)` in `glmmTMB()` are named
  `poly(x, 2)1` and `poly(x, 2)2`. They were named `1` and `2`.

- The table says why the note of a `glmmTMB()` model has no test of its
  random effects when the Hessian matrix of the model without them is
  not positive definite. The test was left out without a message.

- An lme4 model whose nested grouping, `(1 | school/class)`, is given by
  numeric columns no longer shows the warning “numerical expression has
  … elements”.

- The table of an lme4 model no longer shows warnings that come from
  merDeriv when that package is loaded in the session.

- An lme4 model fitted under `autoscale = TRUE` is read in the units of
  its data. With one predictor, its coefficient and its AME were on the
  scale of the centered and scaled predictor. With several, the standard
  errors of the AME were wrong.

- A Poisson or negative-binomial mixed model with an offset:

  - The ICC and the Nakagawa R-squared no longer depend on the unit of
    the exposure, as they did for
    [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) with an
    `offset` argument and for glmmTMB models.
  - The R-squared leaves the offset out of the variance of the fixed
    effects.

- The ICC and the Nakagawa R-squared of a Poisson or negative-binomial
  mixed model are computed on the rows of the model when a predictor has
  missing values. Their null model kept the rows the model had dropped.

- A mixed model whose only random term is a slope, `(0 + x | g)`, no
  longer gets an ICC, nor does a zero-inflated Gaussian `glmmTMB()`
  model.

- The ICC and the R-squared of a Poisson
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model fitted
  inside a function, with `family` held in a local variable, are
  computed. The ICC was missing and the conditional R-squared could read
  1.

- The ICC and the R-squared of a Poisson or negative-binomial
  `glmmTMB()` model fitted with starting values (`start =`) are
  computed. The ICC was missing and the conditional R-squared could read
  1.

- The RMST and risk-difference columns of a weighted
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model use
  its weights, in the standardized curves and in the bootstrap. They
  ignored them. Integer weights under the model variance are read as
  frequencies: a replicate draws the subjects they count.

- The RMST and risk-difference columns of a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  with an [`offset()`](https://rdrr.io/r/stats/offset.html) count the
  offset. The standardized curves left it out.

- The bootstrap of these columns draws whole clusters when the table has
  clustered standard errors, from `cluster` or from the clusters of the
  model. It drew rows.

- The bootstrap of these columns refits a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with
  its own method for ties. It used Efron’s.

- `"n_events"` leaves the rows of weight 0 out of the events and totals
  of a [`glm()`](https://rdrr.io/r/stats/glm.html), as `n` does.

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  gives a warning of the fitting function once per table, with the
  models that raised it.

- With `nested = TRUE`, the AICc row of fixest, Cox, and ordinal models
  shows the AICc, not its change, and ΔAICc no longer counts one
  parameter too many for a [`glm()`](https://rdrr.io/r/stats/glm.html)
  without a dispersion.

- With `nested = TRUE`, two
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), or glmmTMB
  models fitted on the same rows are compared when their calls write
  `data` or `subset` differently. Their change rows stayed empty without
  a warning. A comparison that fails now says why.

- With `nested = TRUE` under a robust `vcov`, a warning says when the
  Wald test of the added coefficients cannot be computed because their
  variance is singular, as with fewer clusters than added coefficients,
  or not finite. The statistic stayed empty without a message.

- With `nested = TRUE`, two
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) models that differ by
  one parametric term keep their change test. Their effective degrees of
  freedom grow by a little under 1, and the change rows were empty.

- With `nested = TRUE`, a pair without a change test gives a warning
  with the reason, such as effective degrees of freedom of a GAM that
  grow by less than 1. Its cells were empty without a message. A change
  row asked for in `show_fit_stats` that no pair can fill is refused
  with the same reason.

- With `nested = TRUE`, a pair of mixed,
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html), or
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) models whose
  larger model has the lower log-likelihood has no change test, and a
  warning says so. [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html),
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html), and
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) pairs showed
  the absolute value of the likelihood ratio with its p-value,
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and glmmTMB pairs a
  chi-square of 0 with p = 1. A ratio that is negative only by the
  precision of the optimizer counts as 0, for every class.

- `exponentiate = TRUE` shows hazard ratios for a
  `gam(family = cox.ph())` model and leaves the coefficients of a
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  with the extreme-value distribution as they are.

- `exponentiate = TRUE` heads the column of a `flexsurvreg()` model by
  what exp(B) is under its distribution: a time ratio (TR), a hazard
  ratio (HR), or an odds ratio (OR). The header was exp(B). A gamma
  model had MR, a mean ratio, where exp(B) divides the survival time:
  its header is exp(B), and the note says what it is.

- `exponentiate = TRUE` is accepted for a
  [`glm()`](https://rdrr.io/r/stats/glm.html) fitted with
  `statmod::tweedie(link.power = 0)`, which is a log link. It was
  refused.

- A coefficient the model could not estimate has no standard error,
  p-value, or interval, where a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model showed
  “SE 0.00”, and the note says that the model is rank-deficient.

- A non-syntactic name (`revenu mensuel (CHF)`) is shown without
  backticks, and such a factor gets its header and reference row, in the
  main block and in the components of a model.

- A variable whose name reads as code, such as `Age: years` or
  `Weight (kg)`, has its AME, and `keep` and `drop` find it. The AME
  column was empty, and `standardized = "posthoc"` warned of an
  interaction that the model does not have.

- A factor written in the formula of a model component (`factor(g)`,
  `cut(x, 3)`), a logical or a character variable there gets its header
  and reference row, as in the main block.

- A [`poly()`](https://rdrr.io/r/stats/poly.html) or `ns()` term in a
  model component is named after its term (`poly(x, 2): 1`) and takes
  `labels`. The rows of one factor stay together when a second model
  adds a variable.

- The scale effects of a `clm()` model get the reference row of their
  factors. An interaction in the scale or the non-proportional effects
  is written with “×” and takes `labels`, and so does a
  [`poly()`](https://rdrr.io/r/stats/poly.html) term of the
  non-proportional effects.

- Beside another model, a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model names
  a factor alone in its header, and `labels` reach the rows of every
  outcome category. With `factor_layout = "flat"` they reach its
  interactions too.

- A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  with two outcome categories shows its factors with their header and
  reference row. The table showed the names of the coefficients, as
  `raceblack`.

- The AME of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model whose
  outcome is computed in the formula sit on the right category, with the
  right sign. With `relevel(f, "yes")` on two categories, the table
  showed the AME of `"no"` as that of `"yes"`. With `z > 0`, or a
  category renamed by `factor(labels = )`, the AME column was empty.

- A [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  fitted on a matrix of counts without column names has the AME of each
  category. The table showed one AME of 0 per predictor.

- A column without a name in the matrix of counts of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model, as
  in `cbind(n - s, s)`, takes its rank as category name. The table
  stopped when the AME were asked for, and in every case when that
  column was not the first.

- A level of a factor that no observation of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  holds, and an empty cell of an interaction, have a dash, and the note
  says that the model is rank-deficient. The table showed a coefficient,
  a standard error, and an AME of 0. The test and the changes of AIC and
  BIC between nested
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) models
  leave out the rows of zero weight.

- The AME of a [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or
  `clm()` model whose formula renames the categories of its outcome, as
  `factor(k, labels = c("lo", "mid", "H"))` does, are computed. A
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model lost the
  column of the renamed category without a message. It had no AME when
  every category was renamed, and a `clm()` model had none in either
  case.

- With `y ~ . - w`, the AME of a `clm()`,
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html), or
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) model are
  those of its predictors. They came for `w` alone, at 0. An
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model with a `.`
  keeps its factor headers, reference rows, and labels, and has its AME,
  with a function of a variable beside the `.` too (`. + log(x)`). The
  AME column was empty.

- Models with different reference levels of one factor share one row per
  level, and the note names each reference. A factor coded with
  [`contr.SAS()`](https://rdrr.io/r/stats/contrast.html) or
  `contr.treatment(base = )` gets its reference row.

- The `(ref.)` mark sits on the level the coefficients are measured
  against. When no observation holds the first level of a factor, the
  mark stayed on that level.

- A weighted [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)
  model whose factor has a reference level held only by rows of zero
  weight: the coefficients measured from that level have no standard
  error, interval, or p-value, and the factor has no AME, with a warning
  and a note. The table showed them without a message. The AIC counts
  the parameters estimated on the rows of positive weight.

- A factor that holds its missing values as a level, as `addNA(g)` makes
  it, shows that level in its block, with its AME. The level was shown
  twice, in the block and on a row `gNA`, or had no AME. A factor with
  both that level and a level named `"NA"` is refused.

- A [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) or
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model whose data are
  gone keeps the reference rows of its factors. A fixest model does not
  keep their levels: a warning says that these rows are left out.

- `labels` names the reference level of a factor by the name its
  coefficient would have (`sexMale = "Men"`) and an interaction by its
  term (`"age:wc"`). A name that matches nothing warns.

- `labels` names a variable in every block of the table: the rows of a
  model component, such as the zero-inflation part, and its reference
  levels, the non-proportional effects of an ordinal model, the random
  slopes and their grouping factor, the coefficients of an
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model, the
  fixed effects a model absorbs, the `Groups` row of a GEE. It named the
  rows of the main block only. A variable or a factor level found only
  in an interaction no longer warns as unknown.

- With `factor_layout = "flat"`, the rows of a model component name
  their part and write their levels as the main block does
  (`Zero-inflation: femWomen`). They read as rows of the main block, and
  the name of a reference level ran into that of the component.

- `reference_style = "annotation"` names the reference level of every
  factor of a model component. It named that of the first one.

- The note of `reference_style = "footer"` names a factor by its label
  where the table does, and gives the reference of a factor of a
  multinomial model once. It gave the name of the variable, and repeated
  the reference for each outcome category.

- The note names the clusters, the offset, the variables of a survey
  design and an ordered factor by their labels, as the rows do. `labels`
  and `note_labels` no longer warn for a name that only the note shows.

- The note names the clusters when `cluster` is a formula or a column
  name held in a variable. It gave the name of that variable.

- The note says that the AME of a zero-truncated count model are
  computed on the mean of the positive counts.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) gives the
  standardized rows the `test_type` of their coefficient. It was `NA`.

- With `exponentiate = TRUE`, the column of the standardized
  coefficients is headed `exp(β)`. It holds exponentiated values and was
  headed `β`. The column of `output = "data.frame"` is renamed too, and
  the note of a table without a `B` column says `exp(β)`.

- A transformed term such as `I(x^2)` takes one row in a table of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) and a `brm()` model. Each
  model had its own row.

- A zero-inflated and a hurdle model in one table show each zero part in
  its own block, where both were printed under both.

- Fitted inside a function, a
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) model, or an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model with
  `keep.data = FALSE`, gives the same table as outside it. So do the AME
  of a [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) model
  (marginaleffects 1.0.0 or later), `re_test = "lrt"` for
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) and glmmTMB models,
  and the ICC of a [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)
  count model, whose row was left out.

- A model fitted with `na.action = na.exclude` gives the table of the
  same model fitted with `na.omit`. For such a fit, partial effect
  sizes, cluster-robust variances, the bootstrap, or the jackknife
  failed. The RMSE, omega-squared, the pseudo-R-squared rows of a
  [`glm()`](https://rdrr.io/r/stats/glm.html), and the deviance of a
  mixed model were left out, a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) under
  `vcov = "CR0"` showed dashes, and `standardized = "refit"` gave the
  post-hoc coefficients of a
  [`glm()`](https://rdrr.io/r/stats/glm.html).

- An [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model is read on
  the rows it used. Fitted with `subset` and missing values, or with
  `na.exclude`, its standardized coefficients came from other rows and
  the likelihood-ratio test of its random effects was empty. Fitted on
  data with missing values, it refused `vcov = "CR2"` with a `cluster`
  name for its length.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  no longer fails on `se_type = "none"` under estimatr 2.1.0, or on a
  formula `cluster` when the fit used `subset`, a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) dropped
  incomplete rows, or the model was fitted inside
  [`with()`](https://rdrr.io/r/base/with.html) with a constant kept
  outside the data.

- A `cluster` vector with one value per row of the data is matched to
  the rows the model kept when it dropped rows with missing values. It
  was refused for its length. A `cluster` column name also works for a
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model whose
  non-integer weights sum to its number of rows.

- A `cluster` given by a name or a formula is read on the rows of the
  model when the data were sorted after the fit. It was read by
  position, and the standard errors were wrong without a message. Data
  whose rows can no longer be matched to the model are refused, as is a
  model that kept neither its model frame nor its response.

- A `cluster` name works for an
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model, with
  one value per choice situation, and for a model whose `subset` repeats
  rows. Both were refused for the length of the column.

- An [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model with
  an interaction shows it on a row of its own, “x × z”. An interaction
  between individual-specific variables was missing from the table,
  `output = "long"` gave it the standard error and p-value of the main
  effect, and its cluster-robust standard errors were wrong. An
  interaction such as `price:income` opened a section named after one of
  its variables.

- The coefficients that an
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model shares
  among its alternatives have their name in the `level` column of
  `output = "data.frame"` and
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
  and
  [`inline()`](https://amaltawfik.github.io/spicy/reference/inline.md)
  reaches them. The column was empty for them.

- In the table of an
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model, a
  variable whose name has a space, such as `my income`, is shown without
  backticks.

- A
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model fitted by maximum likelihood on a factor outcome whose levels
  are not 0 and 1 is refused: sampleSelection compares the levels with 0
  and 1, and the table showed that fit without a word. A two-step fit of
  a factor outcome gets a warning.

- The note on polynomial trends is kept for the suffixes of
  [`contr.poly()`](https://rdrr.io/r/stats/contrast.html). An
  [`nls()`](https://rdrr.io/r/stats/nls.html) model fitted with
  `algorithm = "plinear"`, whose linear parameter is named `.lin`, got
  the note.

- The variable labels of a
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html) or
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted inside a
  function come from its own data. A data frame of the same name in the
  workspace gave its labels.

- A cluster-robust `vcov` for a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with
  `tt()` terms is refused with its cause and its remedy. It stopped on
  “subscript out of bounds”.

- With rows of zero weight, a cluster-robust type takes a `cluster`
  given by name or with one value per row of the data. It was refused
  for its length for [`lm()`](https://rdrr.io/r/stats/lm.html), and for
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html), and
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) under `"CR1"`.
  The CR1 variance of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model, the
  jackknife, and the bootstrap leave these rows out.

- `vcov = "CR1"` works for a weighted `clm()` model, and a
  cluster-robust type for an
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html), or
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model that dropped
  rows. They were refused.

- The bootstrap and the jackknife no longer warn that the cluster vector
  is ignored when it is used.

- A `clm()` model with `scale` or `nominal` terms that refuses a `vcov`
  gives the reason of that value. Every refusal named the missing
  sandwich estimator.

- A `clm()` model with every predictor in `nominal` shows its
  non-proportional effects. The table had no coefficient row.

- The title of a `clm()` model says non-proportional odds when every
  effect is in `nominal`, and proportional odds under `nominal = ~1`.
  Both said partial proportional odds.

- The note of a `clm()` model with `nominal` terms says how to read its
  non-proportional effects: a positive one makes the higher categories
  more likely or, with structured thresholds, lowers a threshold or
  narrows a spacing.

- `exponentiate = TRUE` is accepted for a cloglog `clm()` model with
  `nominal` terms. It was refused.

- Under `ci_method = "profile"`, the note of an ordinal model names the
  rows that keep a Wald interval: the thresholds, and the
  non-proportional and scale effects of a `clm()` model. When
  [`confint()`](https://rdrr.io/r/stats/confint.html) fails and the
  intervals fall back to Wald, the note says Wald.

- Under `re_ci = "profile"`, the note no longer announces profile
  intervals for the random effects when none could be computed.

- `re_ci = "profile"` leaves a
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model as it was.
  After the table,
  [`ranef()`](https://rdrr.io/pkg/nlme/man/random.effects.html) and the
  predictions of the model on new data had changed.

- A Poisson [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model
  whose outcome is an expression, such as `I(y + 1)`, is tabulated. The
  table stopped with an error.

- A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`, or
  `clmm()` model whose weights sum to its number of rows shows that
  number as its n. When the sum fell short by a rounding error, n was
  one less and a `cluster` vector of the right length was refused.

- The RMST and risk-difference columns work for a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  fitted with `subset =`, or that dropped rows for a missing
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) variable.
  They were refused.

- The RMST and risk-difference columns of a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with an
  interaction no longer warn that “the model contains interactions”.

- A `flexsurvreg()` model fitted inside a function, with its formula
  held in a variable, gets its table. It stopped with “object not
  found”.

- The RMST and risk-difference columns have their own reference row. An
  ordered factor, or a factor under
  [`contr.sum()`](https://rdrr.io/r/stats/contrast.html), had none, and
  the reference row of the other factors was blank under these columns.

- The RMST and risk-difference columns work for a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with an
  interaction whose main effect is absent (`y ~ age + age:sex`). They
  stopped with an error of survival. A
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  gets the row of the variable found only in the interaction.

- A [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) model with
  a [`strata()`](https://rdrr.io/pkg/survival/man/strata.html) or
  [`cluster()`](https://rdrr.io/pkg/survival/man/cluster.html) term
  whose factors are not in treatment coding, by
  [`contrasts()`](https://rdrr.io/r/stats/contrasts.html) or by the
  `contrasts` option at the fit, gets the RMST and risk-difference
  columns and the cluster-robust standard errors of its own coding. They
  were computed under another coding, with a “contrasts dropped from
  factor” warning at each replicate.

- The note of an estimatr model names its clusters, “clusters by g”, and
  a clustered fit with `se_type = "stata"` is named cluster-robust. It
  was named “Robust (Stata HC1)”.

- A [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) model whose
  design leaves no residual degrees of freedom is refused with the
  reason. It stopped with an internal error.

- A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model with
  frequency weights gets the cluster-robust variance of the expanded
  data, one row per observation, where the message named a wrong length
  of `cluster`. A `cluster` vector given with a
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html) model is
  ignored with a warning, as for the other survey-design fits.

- A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) model fitted
  without `Hess = TRUE` takes its standard errors on the model frame it
  keeps. They came from a refit on the data of the call, read again:
  rows dropped or a variable recoded since the fit changed them without
  a message, by 45 % in one case. A model fitted inside a function, read
  from a file or with an aliased predictor stopped on an R error.

- A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`, or
  `clmm()` model fitted with `model = FALSE` is refused: its data would
  be read again, and the AME rows of a factor did not name their level.

- An [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) model fitted with
  `model = FALSE` is refused when its data changed since the fit. Its
  AME were averaged over the new data.

- `vcov = "HC0"` and `"HC1"` warn in spicy’s words when an observation
  has a leverage of 1: the standard error of a term that only it defines
  is too small.

- [`lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  and
  [`iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html)
  models with an observation of leverage 1 warn in the same way: the
  standard error is not defined under HC2 and HC3, and too small under
  HC0 and HC1.

- The AME of a model whose matrix response is kept outside the data,
  such as a [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)
  model, are computed. The column was empty.

- The AME of an [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html),
  [`gls()`](https://rdrr.io/pkg/nlme/man/gls.html),
  [`tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) or
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  with a predictor kept outside the data are computed. The table left
  out the AME of that predictor, or every AME of the model.

- The AME of a predictor that enters the model through one transformed
  term, such as `log(x + 1)` or `I(x^2)`, sit on the row of that term,
  as for `log(x)`. The note says that they are per unit of the variable
  itself. The AME of a variable in a matrix term, such as
  `cbind(x1, x2)`, sit on the row of its column.

- A warning raised while the data of the model are read, such as
  “Invalid status value” for a
  [`Surv()`](https://rdrr.io/pkg/survival/man/Surv.html) outcome, comes
  once per table. It came several times.

- [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  names the column of a
  [`Surv()`](https://rdrr.io/pkg/survival/man/Surv.html) outcome that
  `data` does not have.

- `"partial_chi2"` no longer shows a huge or negative chi-squared for a
  term of a mixed model when the cluster-robust variance has too few
  clusters to test it. The cell is empty, with a warning.

- `"partial_chi2"` of a [`glm()`](https://rdrr.io/r/stats/glm.html)
  fitted with `method = brglm2::brglmFit` and `type = "ML"` is the
  likelihood-ratio test of each term. Its cells were empty. When the
  dispersion of such a model is estimated, `"partial_f"` and the F
  change test of `nested = TRUE` are those of the same
  [`glm()`](https://rdrr.io/r/stats/glm.html).

- The note of a [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)
  model whose fit stores no Hessian, as lme4 does from 10,000
  observations on, says that the standard errors take the random-effect
  variances as known.

- A model that converged with a negative variance gives one warning that
  names its coefficients, where R’s “NaNs produced” came alone.

- A [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), `clmm()`,
  [`svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), or
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model that drops
  an aliased coefficient shows it with a dash, and the note says that
  the model is rank-deficient, as for
  [`lm()`](https://rdrr.io/r/stats/lm.html). The table left it out.

- The note of a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html),
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), or
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) model on collinear
  predictors says that their estimates are one solution among others.
  These functions drop no coefficient, and the table did not say so.

- `"partial_chi2"` of a `glmmTMB()` model with an aliased coefficient is
  that of the model without it. The column was empty.

- `standardized = "refit"` scales a predictor that is only centered
  (`d$x <- scale(d$x, scale = FALSE)`) and each column of a matrix. They
  kept their own unit: the coefficient of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) read 0.05 where it is 0.38.

- The differences in RMST and in risk of a
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  move one column of a matrix at a time. A single row moved them all.

- An [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html),
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), or
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model shows a matrix
  as [`lm()`](https://rdrr.io/r/stats/lm.html) does: the row of
  `d$xs <- scale(d$x)` is `xs`, and the columns of `M` are under `M`.
  The rows were `xs[1]`, `a`, and `b`, and the AME of `xs` stood on a
  row of its own.

- An [`ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), or
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html) model on collinear
  predictors, or on a constant one, is refused with the reason.
  [`ols()`](https://rdrr.io/pkg/rms/man/ols.html) showed standard errors
  of 1e9 to 1e13, and most of the others stopped on an R error.

- A [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) model with an
  aliased coefficient has its standard errors under `vcov = "CR0"`. They
  were empty.

- The note of a `clm()` model with an Aranda-Ordaz or log-gamma link
  gives the parameter that the model estimates for the link. With
  `ci_method = "profile"`, the note and a warning say that the intervals
  are Wald ones, since
  [`confint()`](https://rdrr.io/r/stats/confint.html) does not profile
  these links. The note called them profile intervals.

- The note of a `clm()` or `clmm()` model with structured thresholds
  (`threshold = "equidistant"`) says that a threshold row can be a
  distance between cut-points. It called them all cut-points.

- A threshold row keeps the name of a category that holds a bar:
  `0 - 9 | 10|19`. The bar of the name was spaced like the separator
  (`0 - 9 | 10 | 19`) for
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html), `clm()`, `clmm()`,
  [`svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), and ordinal
  `glmmTMB()` models.

- An [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) model with
  an aliased coefficient shows it as dropped. The table stopped with an
  error.

- A `glmmTMB()` model with an aliased coefficient takes `vcov = "CR0"`.
  The table stopped with an error.

- A `glmmTMB()` model whose `map` holds a coefficient, or makes two of
  them equal:

  - The standard errors are those of their coefficients whatever the
    order of the labels of `map`. With `factor(c("c", "a", "b"))` they
    were exchanged between the coefficients, as they are in
    [`summary()`](https://rdrr.io/r/base/summary.html) of glmmTMB
    1.1.15.2.
  - Its AME are computed, and `vcov` takes `"CR0"` and `"CR1"`. The AME
    could be empty. An AME that depends on held coefficients alone has
    no standard error.
  - A held coefficient counts as an offset in the R-squared. The
    conditional R-squared could read 1.
  - The null model of the test of the random effects keeps what `map`
    holds. It freed these parameters, and the statistic was wrong.

- The test of the random effects of a `glmmTMB()` model that holds one
  of their variances, by `map` or `equalto()`, is left out: the model
  without random effects is not nested in it. So is the test of a
  Gaussian model with `dispformula = ~0`, whose chi-squared was above
  1e9.

- A Gaussian `glmmTMB()` model whose dispersion formula holds an offset
  has no residual SD, ICC, or R-squared. The table showed those of an
  offset of 0, and stopped with an error under
  `dispformula = ~ 0 + offset(z)`.

- The standardized coefficients of a mixed model that holds values in
  the units of its data, by `map`, `priors`, or `equalto()` in
  `glmmTMB()` or by `sigma` in
  [`lmeControl()`](https://rdrr.io/pkg/nlme/man/lmeControl.html), are
  those of the model fitted. The same values were held on the
  standardized data, which is another model: with `sigma = 1`, a z of
  22.8 read 5.4.

- A dispersion or precision part that holds an offset alone, as
  `dispformula = ~ offset(z)` in `glmmTMB()` or `y ~ x | offset(z)` in
  [`betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html), shows its
  block, with the intercept. The table showed nothing of it.

- A [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) model without a
  parametric term, as `gam(y ~ s(x) - 1)`, has the table of its smooth
  terms. It was refused.

- A model in which no coefficient is found is refused for that reason,
  and a refusal for hidden rows names the argument that hides them. The
  message said in every case that the rows had been switched off.

- The table of a `glmmTMB()` model with an aliased coefficient no longer
  repeats the message of `glmmTMB()` on the column it dropped.

- An [`ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html) model without
  instruments is titled a linear regression and has its AME. It was
  titled two-stage least squares, and its AME cells were empty.

- The console draws the rules of a table whose rows were cut, as
  `tbl[2:5, ]`, above the rows they opened. A rule could fall inside a
  block.

- A term whose `"partial_chi2"` or `"partial_f"` cannot be computed
  gives a warning: the [`glm()`](https://rdrr.io/r/stats/glm.html)
  without it fails to fit, or the other predictors of an
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) span its columns. Its cell
  was empty without a reason.

- In French, the risk-difference column of a Cox model is headed
  “dRisque”.

- The cluster-robust variance of a weighted
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  counts its weights. It ignored them: a standard error read 0.028 where
  the expanded data give 0.067.

- The cluster-robust variance (`vcov = "CR1"`) of a weighted
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html) model
  counts the weights in the score of its scale. Its standard errors were
  off by a few percent, and changed when every weight was doubled.

- A `cluster` column that is not in the model is read in the data of the
  call for an [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) model.
  It was refused as an unknown variable.

- A cluster-robust `vcov` for a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  fitted on a matrix of counts or for an
  [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html) model fitted with
  `keep.data = FALSE`, a
  [`multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) model
  fitted with `summ`, and a
  [`zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) or
  [`hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html) model fitted
  with `model = FALSE` are refused with the cause and the call to refit.
  They stopped on R errors.

- A two-step
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  or
  [`heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model called with `subset` raises a warning (`spicy_ignored_subset`):
  sampleSelection fits it on every row. The table gave no sign of it.

- A
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model fitted with a `start` that names only some of its values keeps a
  row for each coefficient. The rows of sigma and rho were merged into
  one, or the call stopped on an R error.

- A
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model whose information matrix is singular has no standard error,
  interval or p-value, and a warning says so. The table printed `Inf`
  and a p-value of 1.000.

- A coefficient that a
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model holds with `fixed` has no standard error or p-value. The table
  printed a standard error of 0.00 and p \< .001.

- A
  [`selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html)
  model called with an [`offset()`](https://rdrr.io/r/stats/offset.html)
  raises a warning: sampleSelection fits it without the offset. The
  table gave no sign of it.

- The note of a table that holds AME on response categories beside the
  AME of another model, as a
  [`polr()`](https://rdrr.io/pkg/MASS/man/polr.html) beside an
  [`lm()`](https://rdrr.io/r/stats/lm.html), defines AME as an average
  marginal effect. It called each of them an effect on a
  response-category probability.

- The note of a weighted
  [`mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html) model says
  that the weights are scaled to a mean of 1 and, when they vary, that
  the standard errors are approximate.

- R’s warning on the rows of zero weight of a quasi
  [`glm()`](https://rdrr.io/r/stats/glm.html) comes once per table. It
  came two to four times.

- [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  gives a clear error for `mlm`,
  [`aov()`](https://rdrr.io/r/stats/aov.html),
  [`Rq()`](https://rdrr.io/pkg/rms/man/Rq.html),
  [`Gls()`](https://rdrr.io/pkg/rms/man/Gls.html),
  [`psm()`](https://rdrr.io/pkg/rms/man/psm.html),
  [`lrm.fit()`](https://rdrr.io/pkg/rms/man/lrm.fit.html), and
  [`stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html)
  fits, mgcv models with a list of formulas, and a fixest model with
  fixed effects only.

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
