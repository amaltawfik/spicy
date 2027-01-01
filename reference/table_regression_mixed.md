# Mixed-effects models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the mixed-effects fits of
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) and
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), the generalized
least squares fits of
[`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) and the mixed
models for repeated measures of
[`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html).
The fixed effects fill the coefficient rows. The variance components
follow them as a `Random effects` block of rows, in the same columns.
The number of groups, the ICC and the marginal and conditional R-squared
of Nakagawa are fit-statistic rows, and the note gives the
likelihood-ratio test of the whole random part. Cumulative-link mixed
models ([`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html),
and `glmmTMB()` with `family = glmmTMB::ordinal()`) get the same block
of rows; their other rules are those of the ordinal models, in
[table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md).
A `gls` or `mmrm` fit has no random effects: the dependence within a
subject is carried by a correlation or covariance matrix, which the note
names in words with its number of parameters (`mmrm`).

## Usage

    table_regression(
      models,
      ame_re = NULL,
      show_re = TRUE,
      re_scale = c("sd", "variance"),
      re_columns = c("est", "se", "ci"),
      re_test = c("none", "lrt", "rlrt"),
      re_ci = c("wald", "profile"),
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
the values they take for mixed models are listed below.

## Arguments

These arguments act on the random-effects rows only. They have no effect
on fits without random effects.

- `show_re`:

  Logical. `TRUE` (default) renders the `Random effects` block for
  `lmer`, `glmer`, `glmmTMB`, `lme` and `clmm` fits. `FALSE` suppresses
  it. `re_test` and `re_ci = "profile"` need the block and are refused
  with `show_re = FALSE`.

- `re_scale`:

  `"sd"` (default) or `"variance"`. `"sd"` reports the standard
  deviation \\\sigma\\, in the units of the linear predictor (those of
  the outcome for a Gaussian model). `"variance"` reports \\\sigma^2\\,
  in squared units. The standard error is a delta-method one on the
  scale the engine estimates on, and \\SE(\sigma) = SE(\sigma^2) /
  (2\sigma)\\. For `lmer` and `glmer` it comes from the numerical
  Hessian of the deviance (the REML criterion for a REML fit) in the
  standard deviations and correlations, i.e. the observed information;
  for a `glmer` fit spicy uses the Hessian lme4 stores at the optimum
  when there is one. The prior weights of an `lmer` fit are taken into
  account. A negative-binomial `glmer`, a `glmer` family with a scale
  parameter and an lme4 covariance structure other than the unstructured
  one keep their rows without SE or CI, and a note under the table says
  why. So does a Hessian that is not positive definite. For `lme`,
  `glmmTMB` and `clmm` the engine estimates \\\log\sigma\\ and the SE is
  \\\sigma \\ SE(\log\sigma)\\. The Wald CI of every engine is built on
  \\\log\sigma\\, \\\sigma \exp(\pm z \\ SE(\log\sigma))\\, and squared
  for \\\sigma^2\\. It is the interval of
  [`nlme::intervals()`](https://rdrr.io/pkg/nlme/man/intervals.html) for
  `lme` and that of [`confint()`](https://rdrr.io/r/stats/confint.html)
  for `glmmTMB`. The residual row of a Gaussian `glmmTMB` fit has its SE
  and CI too. Correlation rows (\\\rho\\) have no unit and are
  unchanged, as are the range and the smoothness of a spatial
  covariance. The SE of a correlation comes from the same Hessian for
  `lmer` and `glmer`, and is a delta-method one for the other engines.
  The CI of every engine is the Wald interval on
  \\\mathrm{atanh}(\rho)\\, \\\tanh(\mathrm{atanh}(\rho) \pm z \\ SE /
  (1 - \rho^2))\\, which stays inside \\(-1, 1)\\. That of
  [`confint()`](https://rdrr.io/r/stats/confint.html) for a `glmmTMB`
  fit is another one: it is built on \\\rho / \sqrt{1 - \rho^2}\\, and
  in a block of three terms or more, where a correlation depends on
  several parameters, it moves them all at once. It does so for the
  standard deviations of an `rr()` block too. In a `glmmTMB` block with
  a structured covariance, every row has the delta-method SE and the
  Wald CI of its parameter on the scale glmmTMB estimates it on, the
  logarithm for a standard deviation, a range or a smoothness. nlme
  computes the covariance matrix behind the SE and the CI of an `lme`
  fit by finite differences, which are imprecise for a correlation near
  0 or a standard deviation near 1, above all in large data. When their
  predicted error exceeds 0.2 percent of an SE, when the matrix is not
  positive definite, or when the call sets `.relStep` or
  `minAbsParApVar`, the table fits the model again with two longer steps
  and extrapolates to a step of zero. Without the data of the fit, it
  shows what nlme computed, with a warning. A matrix that is still not
  positive definite leaves the SE and the CI empty, which a note under
  the table says.

- `re_columns`:

  Subset of `c("est", "se", "ci")`: the cells of the random-effects rows
  that are displayed (`"est"` is mandatory). Deselected cells render as
  an en dash on those rows only: `re_columns = "est"` for estimates
  alone, `c("est", "se")` for a journal that wants standard errors only.
  Display only:
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  keep the SE and CI.

- `re_test`:

  `"none"` (default), `"lrt"` or `"rlrt"`. A per-term test of the
  variance components, which fills the p column of the random-effects
  rows. Both are likelihood-ratio tests; a Wald test of a variance is
  refused (see [What is refused, and
  why](#sec-what-is-refused-and-why)).

  - `"lrt"`: likelihood-ratio test of each random term against the model
    refitted without it (its variance and its covariances with the other
    terms of its bar), referred to the chi-bar-squared mixture
    `0.5 chi2(q-1) + 0.5 chi2(q)` (Self & Liang 1987; Stram & Lee 1994).
    The reduction scheme is that of
    [`lmerTest::ranova()`](https://rdrr.io/pkg/lmerTest/man/ranova.html),
    and the mixture makes the p-value asymptotically exact instead of
    conservative. The intercept of a bar is tested only when it is the
    only term of the bar, and a slope only when no interaction of the
    bar contains it. In a bar without covariances, `(x || g)` or
    `diag(x | g)`, each term is tested. A `spicy_fallback` warning names
    a term that has no test: one with several standard deviations, such
    as a factor of three levels, or with another covariance structure,
    such as `ar1()`. Available for `lmer`, `glmer`, `glmmTMB`, and `lme`
    with a simple `random = ~ terms | group` structure.

  - `"rlrt"`: exact restricted likelihood-ratio test with a simulated
    finite-sample null
    ([`RLRsim::exactRLRT()`](https://rdrr.io/pkg/RLRsim/man/exactRLRT.html);
    Crainiceanu & Ruppert 2004). Defined only for a Gaussian `lmer` or
    `lme` fit with a single variance component; other fits are refused
    with a pointer to `"lrt"`.

  The statistic and its df stay out of the t/z column (they are on the
  chi-square scale) and are kept in
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
  (`test_type` `"chibar2"` or `"rlrt"`). The test of the whole block in
  the note is unchanged. Correlation and residual rows are never tested.
  Each random term costs one refit; a refit that fails leaves its row
  untested, with a `spicy_fallback` warning. For a term without a test,
  [`pbkrtest::PBmodcomp()`](https://rdrr.io/pkg/pbkrtest/man/pb__modcomp.html)
  gives a parametric-bootstrap test of the
  [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model against the
  model without the term (Halekoh & Højsgaard 2014), to report beside
  the table.

- `re_ci`:

  `"wald"` (default) or `"profile"`: the uncertainty of the
  random-effects rows of `lmer` and `glmer` fits.

  - `"wald"`: SE from the observed information (the Hessian of the
    deviance, see [`re_scale`](#par-re_scale)) and a Wald CI symmetric
    on the log of the standard deviation, which stays above 0, and on
    \\\mathrm{atanh}(\rho)\\ for a correlation. Wald can be optimistic
    near the boundary of a variance; `"profile"` respects it. A standard
    deviation close to 0 that the fit does not call singular has a large
    SE on the log scale, and its interval then runs from near 0 to an
    implausible upper bound (as in glmmTMB and nlme, whose intervals are
    Wald on the same scale): it says only that the data hardly inform
    the component. A profile interval, or a fit without the term,
    answers better. The Hessian takes a few dozen evaluations of the
    deviance: under a second for an `lmer` fit of 20,000 observations. A
    `glmer` fit above 10,000 observations has no Hessian stored by lme4,
    and its computation then takes about a quarter of the time of the
    fit.

  - `"profile"`: profile-likelihood intervals from
    `confint(fit, method = "profile")`, the route lme4 documents. They
    are asymmetric and respect the boundary at 0. No SE is shown, since
    a symmetric SE misdescribes the skewed sampling distribution of a
    variance. It takes much longer than `"wald"`: with lme4 2.1.0, from
    seconds for one random intercept to minutes for a term with several
    parameters, and more for `glmer`. lme4 profiles the ML deviance,
    also for a REML fit: the interval of a REML fit is that of its ML
    refit, and the note says so. The note names the method, and
    `re_scale = "variance"` shows the profile interval of the variance
    itself. A negative-binomial `glmer` and a term with a structured
    covariance, which have no Wald SE, get their profile intervals this
    way. lme4 does not profile a `glmer` whose scale is estimated
    (Gamma, inverse Gaussian): its rows keep no interval and a warning
    says so.

  `glmmTMB`, `lme` and `clmm` fits have Wald intervals (see
  [`re_scale`](#par-re_scale)) and refuse `"profile"`.

The arguments shared with other classes take these values for mixed
models:

- `vcov`, `cluster`:

  - `lmerMod`: `"classical"`, `"CR0"` to `"CR3"`, `"kenward-roger"`; no
    `"kenward-roger"` for a fit by ML, with weights or with a structured
    covariance.

  - `glmerMod`, `gls`: `"classical"` only.

  - `glmmTMB`: `"classical"`, `"CR0"`, `"CR1"`; `"classical"` only for
    REML or the ordinal family.

  - `lme`: `"classical"`, `"CR0"` to `"CR3"`; `"classical"` only with
    contrasts other than the session's.

  - `mmrm`: `"classical"` only (the fit's own).

  For `mmrm`, `"classical"` keeps the variance the fit was estimated
  with (its `vcov` argument) and takes no `cluster`. See [Standard
  errors, degrees of freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only. `"boot_percentile"` needs `vcov = "bootstrap"`, which
  mixed models refuse. The intervals of the random-effects rows are set
  by `re_ci`.

- `df`:

  - `lmerMod`, `glmmTMB`, `lme`: `Inf`, a number, `"residual"`,
    `"clusters"` (vcov by clusters).

  - `glmerMod`, `gls`: `Inf`, a number, `"residual"`.

  - `mmrm`: `Inf`, a number, `"residual"`, `"clusters"` (fit by
    clusters).

- `standardized`:

  - `lmerMod`, `glmerMod`, `lme`: `"refit"`, `"posthoc"`, `"basic"`,
    `"smart"`, `"pseudo"` (these 4: replaced by refit).

  - `glmmTMB`: `"refit"` (not the ordinal family), `"posthoc"`,
    `"basic"`, `"smart"`, `"pseudo"` (these 4: replaced by refit, not
    the ordinal family).

  - `gls`, `mmrm`: refused.

  `"refit"` refits the model on z-scored data with its random structure,
  the one approach that is well posed for a mixed model, since the
  marginal SD(y) has no unique decomposition across levels. The outcome
  is z-scored for a Gaussian or Student model with the identity link;
  under any other family or link only the predictors are. The methods it
  replaces come with a `spicy_fallback` warning. The \\\beta\\ rows take
  the reference distribution of their B rows, so B and \\\beta\\ carry
  the same p-value, and a robust `vcov` is applied to the refit too. The
  variables of the fixed and random formulas are z-scored on the rows of
  the model. In the random terms, a covariate is divided by its SD
  without being centered, so that `(0 + x | g)`, `(x || g)`,
  [`diag()`](https://rdrr.io/r/base/diag.html) or `pdDiag` stay the
  model that was fitted. For `lme`, the covariates of `weights` and
  `correlation` keep their raw values, and a variance function of the
  fitted values (`varPower()` without `form`) has no standardized refit.
  A formula with an inline transform (`log(x)`,
  [`poly()`](https://rdrr.io/r/stats/poly.html)) cannot be refitted: the
  \\\beta\\ rows are left out, with a warning; build the transformed
  column in `data` before fitting. The outcome of an ordinal `glmmTMB`
  fit has no scale, and the covariance of an `mmrm` fit would have to be
  estimated again on the z-scored data.

- `exponentiate`:

  - `lmerMod`, `lme`, `gls`, `mmrm`: no effect, with a warning.

  - `glmerMod`: `TRUE` gives OR / IRR (link).

  - `glmmTMB`: `TRUE` gives the ratio of the link (IRR for count
    families, OR for ordinal logit).

- `show_columns`:

  Every class of the page takes `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and
  `"p_adj"`. Beyond them:

  - `lmerMod`:

    - *Coefficient*: `"beta"`, `"df"` (lmerTest fit, or vcov CR0 to CR3
      or kenward-roger).

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"` (lmerTest fit, or vcov CR0 to CR3 or kenward-roger).

    - *Test of each term*: `"partial_f"` (vcov kenward-roger),
      `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `glmerMod`:

    - *Coefficient*: `"beta"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Sample*: `"n_events"` (binomial).

  - `glmmTMB`:

    - *Coefficient*: `"beta"` (not the ordinal family).

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`
      (these 4: not the ordinal family or a REML fit).

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

    - *Sample*: `"n_events"` (binomial).

  - `lme`:

    - *Coefficient*: `"beta"`, `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  - `gls`:

    - *Coefficient*: `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"`.

    - *Collinearity*: `"vif"`.

  - `mmrm`:

    - *Coefficient*: `"df"`.

    - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
      `"ame_df"`.

    - *Test of each term*: `"partial_chi2"`, `"partial_p"`.

    - *Collinearity*: `"vif"`.

  A `df` given as a number fills `"df"` where the tests are z tests.
  `"partial_chi2"` is the Wald chi-square of each term, Type II by
  default and Type III under `partial_type = "III"` (the type SAS PROC
  MIXED and `lmerTest` report; the two agree for a model without
  interactions). It follows the robust `vcov` when one is set. For an
  `mmrm` fit the Type II test follows the convention of
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html): a main
  effect is tested without the interactions that contain it. SAS
  computes its Type II otherwise, so the two differ for a main effect
  that enters an interaction; the Type III test reproduces the F of SAS
  PROC MIXED times its numerator df. `"partial_f"` is the Kenward-Roger
  F of each term. The variance-explained partials (`"partial_f2"`,
  `"partial_eta2"`, `"partial_omega2"`) are not defined. The AME cannot
  perturb the fixed effects of a `glmmTMB` fit by REML or with the
  ordinal family.

- `show_fit_stats`:

  The rows shown by default:

  - `lmerMod`, `lme`: `"nobs"`, `"n_groups"`, `"icc"`, `"r2_marginal"`,
    `"r2_conditional"`, `"aic"`, `"bic"`.

  - `glmerMod`: `"nobs"`, `"n_groups"`, `"theta"` (negative binomial),
    `"icc"` (binomial or Poisson family), `"r2_marginal"`,
    `"r2_conditional"`, `"aic"`, `"bic"`.

  - `glmmTMB`: `"nobs"`, `"n_groups"` (with a random effect), `"theta"`
    (NB2 family, no dispersion formula), `"delta"` (NB1 family, no
    dispersion formula), `"phi"` (beta family, no dispersion formula),
    `"icc"` (with a random effect in the conditional part, Gaussian,
    binomial or Poisson family, no zero-inflation or dispersion
    formula), `"r2_marginal"` (with a random effect in the conditional
    part, no ordinal or beta family, no variable in the dispersion
    formula, zero-inflation with a log link only), `"r2_conditional"`
    (with a random effect in the conditional part, no ordinal or beta
    family, no dispersion formula, zero-inflation with a log link only),
    `"aic"`, `"bic"`.

  - `gls`: `"nobs"`, `"aic"`.

  - `mmrm`: `"nobs"`, `"n_groups"`, `"aic"`, `"bic"`.

  The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  Four tokens belong to this family: `"n_groups"` (also used by GEE and
  `fixest` fits), `"icc"`, `"r2_marginal"` and `"r2_conditional"`. See
  [Fit statistics](#sec-fit-statistics).

- `nested`:

  - `lmerMod`, `glmerMod`: `TRUE` accepted.

  - `glmmTMB`, `lme`, `gls`: `TRUE` accepted (maximum likelihood, or the
    same fixed effects).

  - `mmrm`: `TRUE` accepted (model-based variance, by maximum likelihood
    or with the same fixed effects).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `lmerMod` | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) | yes | \- | Random effects | classical, CR0-CR3, kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance) |
| `glmerMod` | [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) | yes | OR / IRR (link) | Random effects | classical |
| `glmmTMB` | [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) | yes (no for the ordinal family or a REML fit) | link-dependent (IRR for count families, OR for ordinal logit) | Random effects; Zero-inflation (ziformula); Zero hurdle, Pr(y = 0) for a zero-truncated family, ziGamma, lognormal or beta_family; Dispersion (dispformula); Precision (dispformula of beta_family); Thresholds (ordinal family); Random effects, zero-inflation (random terms of ziformula); Random effects, zero hurdle, Pr(y = 0) (random terms of ziformula); Random effects, dispersion (random terms of dispformula); Random effects, precision (random terms of dispformula) | classical, CR0, CR1 (classical only for REML or the ordinal family) |
| `lme` | [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) | yes | \- | Random effects | classical, CR0-CR3 (classical only with contrasts other than the session's) |
| `gls` | [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) | yes | \- | \- | classical |
| `mmrm` | [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html) | yes | \- | \- | classical (the fit's own) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
blocks of rows the class adds below its coefficients. vcov: the values
of `vcov` the class accepts. The same rows are returned by
`subset(table_regression_models(), family == "Mixed effects")`.

## What the table shows

**Coefficient rows.** One row per fixed-effect coefficient, as for `lm`
and `glm`. Under `exponentiate = TRUE` a `glmer` or `glmmTMB` fit
follows the link rules of `glm`: odds ratios under the logit link, rate
ratios under the log link, an error for a link whose exponential is not
a ratio. The rows are conditional on a random effect of zero: an
exponentiated intercept is the baseline odds or rate of a group whose
random effect is zero, not the average over groups.

**Random-effects rows.** One row per standard deviation and per
correlation of each grouping factor, then the residual of a Gaussian
model, each with its estimate, SE and CI in the coefficient columns. The
rows of a `glmer` or `glmmTMB` fit are on the scale of the linear
predictor (log-odds, log-rate), except that of the residual, which is on
the scale of the outcome. The rows carry no p-value: a Wald test of a
variance is invalid at the boundary of its parameter space (Self & Liang
1987), and `re_test` adds a test that is valid there. The note gives the
estimation method (REML or ML) and the likelihood-ratio test of the
whole random part against the model without random effects, with its
boundary-corrected chi-bar-squared p-value (Self & Liang 1987; Stram &
Lee 1994). For an `lme` fit the null model keeps the residual variance
and correlation structure of the fit. A `glmmTMB` fit has no such test
when it holds a variance (`map`, `equalto()`) or has no residual
variance (`dispformula = ~0`). A `gls` or `mmrm` fit has no random
effects and no block. The note of an `mmrm` fit gives the within-subject
covariance instead: its structure, its number of parameters, the
estimation method and, for a grouped structure, the factor it is
estimated by. `glmmTMB` zero-inflation, hurdle and dispersion components
render as further blocks, described in
[table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md)
(`show_components`). Their random effects have a block each, after that
of the conditional part: `Random effects, zero-inflation`. The
likelihood-ratio test in the note compares the model with one that has
no random effects in any part. The ICC and the R-squared are those of
the conditional part.

**Structured covariances.** A random-effect term with a structured
covariance (those of `glmmTMB`; `ar1()`, `cs()` and
[`diag()`](https://rdrr.io/r/base/diag.html) in `lme4` 2.0 or later) has
one row per parameter of that covariance, and the note names the
structure:

- one standard deviation when it is common to all the effects, as in
  `ar1()`, one per effect otherwise;

- one correlation when a single parameter gives them all: that of any
  two effects for `cs()`, that of two successive ones for `ar1()`. A
  `toep()` has one per lag;

- the range, for a correlation that depends on a distance (`ou()`,
  [`exp()`](https://rdrr.io/r/base/Log.html), `gau()`, `mat()`), and the
  smoothness of `mat()`. The note gives the formula they enter.

A reduced-rank term (`rr()`) has the standard deviation of each effect
and no row for its loadings. A term whose matrix is given has the
standard deviation it leaves to estimate (`propto()`), or no row
(`equalto()`).

**Smooths.** A smooth `s(x)` of `glmmTMB` has one row, the standard
deviation of its penalized coefficients, named after the term. It is no
grouping factor: it has no `Groups` row and does not enter the ICC, and
its curve counts with the fixed effects in the R-squared. The note tests
whether that standard deviation is zero: a likelihood-ratio test of the
smooths against their unpenalized part, a straight line for the default
basis. The random effects stay in both models, and their own test keeps
the smooths in both. The two models have the same fixed effects, so the
test takes the criterion of the fit, ML or REML. Its reference
distribution, that of the test of a random effect, is conservative for a
smooth: the p-value tends to be too large (Crainiceanu & Ruppert 2004).
`re_test = "lrt"` tests each smooth on its own. A fit with a smooth has
no cluster-robust variance.

In [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) the
variance-component rows have `estimate_type = "vc"`, their terms are
prefixed `re::`, and the correlations carry a `::cor` suffix. The
parameter of a structured covariance is named after its term:
`re::id::visit::AR(1)::cor`, `re::id::visit::lag 2::cor`,
`re::site::position::range`. The random effects of a `glmmTMB`
zero-inflation, hurdle or dispersion component name it first,
`re::Zero-inflation::site::(Intercept)`, and `factor_term` has the name
of their block.

**Fit statistics.** By default, `n`, one `Groups (<group>)` row per
grouping factor (`"n_groups"`), the `ICC`, the marginal and conditional
R-squared, `AIC` and `BIC`; see [Fit statistics](#sec-fit-statistics)
below.

## Standard errors, degrees of freedom and intervals

The fixed effects are tested as each engine tests them:

- A fit of
  [`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html): t
  with Satterthwaite degrees of freedom.

- A plain [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) fit:
  Wald z. A message, once per session, suggests refitting with
  [`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html); the
  note names the method only.

- `glmer` and `glmmTMB`: Wald z.

- `lme`: t with the containment degrees of freedom of `nlme`, named in
  the note. `gls`: t on n minus the number of coefficients.

- `mmrm`: t with the degrees of freedom and the variance of the fit, as
  [`summary()`](https://rdrr.io/r/base/summary.html) prints them:
  Satterthwaite, Kenward-Roger, residual or between-within (its `method`
  argument), on the asymptotic, Kenward-Roger or empirical variance (its
  `vcov` argument). The note names both. The empirical variances are the
  `CR0`, `CR2` and `CR3` sandwiches by subject, and the note says so.

The standard errors of a `glmer` or `glmmTMB` fit do not depend on the
units of the predictors. Those of
[`summary()`](https://rdrr.io/r/base/summary.html) do: they can be wrong
for a predictor that takes large values, such as an income in francs or
a calendar year. A `lme4` fit made with `autoscale = TRUE` is read in
the units of the data, its REML criterion (`AIC`, `BIC`) included.

`show_columns = "df"` prints the degrees of freedom of each t test in a
column, blank for a z test. `df` of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
replaces these tests: `df = Inf` for z, a number for t on that many df,
`df = "residual"` for t on `n - rank(X)` (Stata's
`mixed, dfmethod(residual)`), and `df = "clusters"` for t on `G - 1`
under a `CR*` variance (without `cluster`, `G` is the number of groups
of a `glmmTMB` fit that has one grouping factor; with several, `cluster`
names the one to count), or under the empirical variance of an `mmrm`
fit (`G` subjects). An ordinal `clmm` fit takes `Inf` or a number only.
The variance components keep their own intervals and tests. The
confidence interval uses the same reference distribution as the test.
The AME rows take the variance matrix of the coefficient rows,
model-based or robust, and their reference distribution. Where the
coefficients are tested by z, so is the AME: a `glmer` or `glmmTMB` fit,
and an `lmer` fit without `lmerTest` under its model-based variance.
Elsewhere the AME is tested by t. The AME is a contrast of the
coefficients, the row of its Jacobian, and takes the df of that contrast
where the method gives one: the Satterthwaite df of `lmerTest` under the
variance of the fit, of a `CR0` to `CR3` variance, the Kenward-Roger df
under `vcov = "kenward-roger"`, and the df of the method of an `mmrm`
fit. In a linear model without interactions, the AME of a predictor or
of a factor level is its coefficient and has the test of its B row. An
`lme` under its own variance takes the smallest containment df among the
coefficients of the terms that contain the predictor, and the note
states that rule; a `gls` takes its residual df. If the df of a contrast
cannot be computed, the AME falls back to that smallest df, with a
warning.

For a mixed model with a non-identity link, the AME is by default the
population-averaged effect: each prediction is integrated over the
distribution of the random effects, and the standard errors carry the
uncertainty of the variance parameters. `ame_re` of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
gives instead the AME conditional on the estimated random effects of
each group (`"conditional"`, the default before spicy 0.15.0) or the AME
of a typical group, with the random effects at zero (`"zero"`). In a
linear mixed model the population-averaged AME is the AME at zero; with
random intercepts only, the three are equal. The note of the table names
the quantity.

The population-averaged effect (Zeger, Liang & Albert 1988, p. 1051) is
the quantity Stata's `margins` reports after `melogit`. It is the
default (`ame_re = "marginal"`) of the classes that compute it:
[`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html),
[`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), `lme()`, and
`glmmTMB()` without zero-inflation, hurdle, truncated or ordered family
and without a smooth. Any other `glmmTMB()` fit keeps the conditional
AME, as before; that of a fit with a smooth follows its curve, and its
standard error carries the uncertainty of the coefficients of the
smooth. For each observation the integral has one dimension, whatever
the random slopes and grouping factors, and is computed by Gauss-Hermite
quadrature. The delta-method standard errors carry the uncertainty of
the variance parameters as well as that of the fixed effects. Under
`"conditional"` the estimated random effects are held fixed in the
standard errors. Those of the zero-inflation of a `glmmTMB()` fit follow
the coefficients there.

The marginal AME suits questions about a population, such as the
difference between groups in the share with an outcome (Agresti 2019,
pp. 283-284); the conditional AME and the AME at zero describe the
change within a group, the subject-specific effect (Zeger, Liang &
Albert 1988, p. 1051). Both can be reported (Fitzmaurice, Laird & Ware
2011, p. 485). The marginal AME depends on the assumption that the
random effects are normal (Zeger, Liang & Albert 1988, p. 1054, give its
closed forms under the log and probit links).

The standard errors of the marginal AME need the Hessian of a
[`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) fit, which `lme4`
stores only below 10,000 observations: beyond, it is computed again, at
about the cost of a second fit, unless the model is fitted with
`control = glmerControl(calc.derivs = TRUE)`. Without that control, from
10,000 observations on, the standard errors of the coefficients, of the
conditional AME and of the AME at zero of a
[`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) fit come from an
approximation that takes the variance parameters as known, and they can
be a few percent smaller. The note says so.

Kenward-Roger inference. `vcov = "kenward-roger"` corrects the variance
of the fixed effects of an `lmer` fit for the estimation of the variance
parameters, and tests each coefficient by t on the denominator degrees
of freedom of the same method (Kenward & Roger 1997), computed by
pbkrtest (Halekoh & Højsgaard 2014). The estimates do not change. It
suits small samples and unbalanced designs. It is asked by `vcov` and
not by `df` because the standard errors change with the degrees of
freedom; a `df` set beside it replaces the distribution of the tests and
keeps the adjusted standard errors. `"partial_chi2"` is the Wald
chi-square of the adjusted variance, and `"partial_f"` the scaled F of
[`pbkrtest::KRmodcomp()`](https://rdrr.io/pkg/pbkrtest/man/kr__modcomp.html),
on the hypotheses of `partial_type`. `"partial_p"` is the p-value of
that F, also when both statistics are shown, and the one of the
chi-square when `"partial_chi2"` is shown alone. The fit must be by
REML, and nothing is refitted for you. A fit with prior weights or with
a structured covariance ([`diag()`](https://rdrr.io/r/base/diag.html),
`cs()`, `ar1()`) is refused, because pbkrtest would compute the values
of another model. This variance is not pooled over imputed data. The
computation inverts a matrix with one row and one column per
observation, so it can be slow: on 5,000 rows, less than a second with
one grouping factor and several minutes with two crossed ones.

Cluster-robust variance. `lmer` and `lme` fits take `"CR0"` to `"CR3"`
from
[`clubSandwich::vcovCR()`](http://jepusto.github.io/clubSandwich/reference/vcovCR.md),
with Satterthwaite degrees of freedom computed from the robust matrix.
An `lme` fitted with other contrasts than those of the session is
refused: clubSandwich rebuilds its design with the session contrasts, so
its variance would not match the coefficients. `glmmTMB` fits take
`"CR0"` and `"CR1"` from glmmTMB's own sandwich (glmmTMB \>= 1.1.15),
which covers the coefficients, the zero-inflation and dispersion blocks
and the AME. `"CR0"` is the sandwich as glmmTMB computes it, with one
score per cluster (the gradient of the marginal log-likelihood of the
cluster); `"CR1"` scales it by \\G/(G-1)\\, `G` the number of clusters.
Both use Wald z. Without `cluster`, the cluster is the top-level
grouping factor of the random effects. The estimator needs independent
clusters that contain the random effects, every group within one
cluster, so crossed random effects need a `cluster` that contains them
all. It keeps the standard errors valid when the random-effects
distribution or the conditional variance is misspecified, provided the
estimates stay consistent (Liang & Zeger 1986 for a misspecified
variance and correlation, Verbeke & Lesaffre 1997 for the random-effects
distribution). With few clusters it understates the variance, which the
factor of `"CR1"` offsets only in part: this class has no bias-reduced
correction (Cameron & Miller 2015).

The robust estimator covers the fixed effects: their coefficients, their
joint tests (`"partial_chi2"`), the standardized coefficients and the
AME. The variance components keep their model-based inference. glmmTMB's
sandwich takes one likelihood score per cluster over the fixed and
variance parameters, while the `CR*` estimators of `lmer` and `lme` come
from clubSandwich over the fixed effects alone: on the same model the
two agree as the clusters grow, but not exactly.

Hierarchical comparison (`nested = TRUE`). The default change rows are
`c("aic_change", "bic_change", "lrt_change", "p_change")` (Pinheiro &
Bates 2000, Section 2.4.1), from the engine's own two-model
[`anova()`](https://rdrr.io/r/stats/anova.html). Under `"CR0"` to
`"CR3"`, `lmer` and `lme` hierarchies use the HTZ test of
[`clubSandwich::Wald_test()`](http://jepusto.github.io/clubSandwich/reference/Wald_test.md);
under `"CR0"` and `"CR1"`, a `glmmTMB` hierarchy uses a Wald chi-square;
under `"kenward-roger"`, an `lmer` hierarchy uses the F of
[`pbkrtest::KRmodcomp()`](https://rdrr.io/pkg/pbkrtest/man/kr__modcomp.html).
See [Hierarchical (nested) model
comparison](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-hierarchical-nested-model-comparison)
in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

## Fit statistics

By default,
`c("nobs", "n_groups", "icc", "r2_marginal", "r2_conditional", "aic", "bic")`,
for `lmer`, `glmer`, `glmmTMB`, `lme` and `clmm` fits. A row of the
default that no model of the table fills is left out. A token named in
the call that no model fills is refused. A `gls` fit gets `n` and `AIC`.
An `mmrm` fit gets `n` (observations), `Groups (<subject>)`, `AIC` and
`BIC`; `"aicc"`, `"log_lik"` and `"deviance"` on request. Under REML its
AIC counts the covariance parameters only, as
[`AIC()`](https://rdrr.io/r/stats/AIC.html) of the fit. Under ML it
counts the coefficients too, as
[`anova()`](https://rdrr.io/r/stats/anova.html) of two `mmrm` fits does,
so that the AIC of the table is the one of the comparison.
[`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) counts the
coefficients under REML as well: on the same model, the AIC of an `mmrm`
fit by REML is lower than that of `gls` by twice the number of
coefficients. BIC follows the same rule, with the number of subjects as
its n. `"sigma"`, the R-squared tokens and `"icc"` are refused for
`mmrm`: there is no single residual variance, and no random effect.

- `"n_groups"`: one `Groups (<group>)` row per grouping factor.

- `"icc"`: the intraclass correlation of a model with one random
  intercept and no other random term: \\\sigma^2_u / (\sigma^2_u +
  \sigma^2_e)\\. For a binomial or Poisson fit the residual variance is
  the distribution variance of the link scale (the adjusted ICC of
  Nakagawa, Johnson & Schielzeth 2017): \\\pi^2/3\\ for the logit, 1 for
  the probit, \\\pi^2/6\\ for the cloglog, and \\\log(1 + 1/\lambda)\\
  for a Poisson log fit. \\\lambda\\ is the mean count of the
  intercept-only model, fitted without the offset of the model: the ICC
  of a model with an exposure does not depend on its unit, nor on
  whether the offset is written in the formula or given as the `offset`
  argument. The latent variance does not depend on the trials of a row:
  a binomial [`cbind()`](https://rdrr.io/r/base/cbind.html) response, or
  proportions with the trials as `weights`, has the ICC of the same
  model fitted to its expanded 0/1 rows. The rule is the same for
  `glmer` and `glmmTMB`. The other families, a Poisson with a
  square-root link, a Gaussian family with another link than the
  identity (its residual variance is not on the scale of the link), a
  zero-inflated fit, and a dispersion formula have no ICC. Under
  precision weights (see the R-squared below), the residual variance is
  the weighted mean of those of the rows. A model with random slopes, a
  lone slope `(0 + x | g)` included, has no ICC: its cell is empty. With
  several grouping factors there is no single ICC, and the note says so.

- `"r2_marginal"`, `"r2_conditional"`: the R-squared of Nakagawa &
  Schielzeth (2013), the variance explained by the fixed effects alone
  and by the fixed and random effects together. A
  [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
  fit without a random effect has neither. The total is the sum of three
  variances (Nakagawa, Johnson & Schielzeth 2017):

  - that of the fixed effects, \\X\beta\\, without the offset, which has
    no coefficient.

  - that of the random effects. With random slopes it is the mean over
    the observations (Johnson 2014). A term with one level per
    observation models overdispersion: it counts in the total and not in
    the explained part.

  - that of the distribution on the scale of the link: the residual
    variance of a Gaussian, skew-normal or t model, the latent variance
    of a binomial one, as for the ICC above, 1/4 for a Poisson model
    with a square-root link, and \\\log(1 + V(y) / E(y)^2)\\ for a count
    or positive family with a log link, truncated and zero-inflated ones
    included, at the mean of the intercept-only model fitted without the
    offset.

  For Gaussian, Bernoulli, Poisson, negative binomial (`nbinom2`) and
  Gamma models with random intercepts, without weights or an offset, the
  values are those of
  [`performance::r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.html).
  A binomial model is measured on its trials, as the pseudo-\\R^2\\ of a
  [`glm()`](https://rdrr.io/r/stats/glm.html): a
  [`cbind()`](https://rdrr.io/r/base/cbind.html) response, proportions
  with the trials as `weights`, and weighted 0/1 rows give the values of
  the expanded 0/1 rows. With other prior weights, the variances of the
  fixed and random effects are taken over the weighted rows. In
  `glmmTMB()` and a Poisson
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), a weight is a
  number of rows. In [`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  as in an `lme()` with a variance function, it is a precision: the
  residual variance is the weighted mean of those of the rows,
  \\\sigma^2_e / \bar{w}\\, so that the scale of the weights changes
  neither the R-squared nor the ICC. Empty where the distribution has no
  established variance on the scale of the link: the beta, ordered beta,
  beta-binomial, Conway-Maxwell binomial, zero-inflated binomial and
  inverse Gaussian families, a Gaussian family with another link than
  the identity, a Gamma with another link than the log. Empty too for
  `gls`, for a dispersion that depends on covariates, and for a weighted
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) of a family with
  a scale. Without a residual variance (`dispformula = ~ 0`), the
  conditional R-squared, 1 whatever the data, and `"sigma"` are left
  empty.

- `"theta"`, `"delta"`, `"phi"`: the dispersion of a negative-binomial
  family or the precision of a beta family, a row of the default table
  after the counts when the model estimates it.

- On request: `"deviance"`, `"log_lik"` (the restricted log-likelihood
  of a REML fit), `"sigma"` (see
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md)
  for its `glmmTMB` families), and `"alpha"` (= 1/theta).

- Refused when every model of the table is mixed: `"r2"`, `"adj_r2"`,
  `"omega2"`, `"f2"`, the pseudo-R-squared tokens and `"r2_deviance"`.
  They have no definition for a mixed model; the error points to
  `"r2_marginal"` and `"r2_conditional"`.

## What is refused, and why

- `HC*`, `"bootstrap"` and `"jackknife"` for every mixed engine: these
  estimators assume independent observations or refit `lm` and `glm`,
  and the random effects exist to model the dependence.

- `CR*` for `glmer` (clubSandwich has no working backend for it), and
  `"CR2"` and `"CR3"` for `glmmTMB` (its sandwich has one score per
  cluster, with no residuals and no hat values). A robust `vcov` for a
  `glmmTMB` fit by REML or with the ordinal family.

- A `glmmTMB` fit made with `glmmTMBControl(full_cor = FALSE)`, when
  that leaves out the covariance matrix of a random-effect term.

- For `mmrm`: a `vcov` other than `"classical"` and a `cluster`. The
  empirical variances are chosen when fitting, by
  `mmrm(..., vcov = "Empirical")` (`CR0`), `"Empirical-Bias-Reduced"`
  (`CR2`) or `"Empirical-Jackknife"` (`CR3`), and the error names the
  refit. Its subjects are its clusters.

- A Wald test of a variance component, on any engine: the null value 0
  lies on the boundary of the parameter space.

- `re_ci = "profile"` outside lme4, and `re_test = "rlrt"` outside a
  Gaussian fit with one variance component.

- Under `nested = TRUE`:

  - A REML pair whose fixed effects differ
    (`nlme::lme(method = "REML")`, `glmmTMB(REML = TRUE)`, `mmrm()`).
    The restricted likelihood depends on the fixed-effects design, so
    the likelihood-ratio test is not valid (Pinheiro & Bates 2000,
    Section 2.4.2). Refit both by maximum likelihood. A REML pair that
    differs only in its random structure stays valid.

  - An `mmrm` pair under an empirical variance, whose likelihood-ratio
    test would ignore the variance of the table, and an `mmrm` pair
    fitted on different rows.

  - Fits from different engines. No engine's
    [`anova()`](https://rdrr.io/r/stats/anova.html) accepts a fit of
    another; refit one with the other's engine.

  - The variance-explained change tokens (`"r2_change"`,
    `"adj_r2_change"`, `"f_change"`, `"f2_change"`). The comparison is a
    chi-square.

  `nested = FALSE` sets the models side by side instead.

## References

Agresti, A. (2019). *An introduction to categorical data analysis* (3rd
ed.). Wiley.

Cameron, A.C. & Miller, D.L. (2015). A practitioner's guide to
cluster-robust inference. *Journal of Human Resources*, 50(2), 317-372.

Crainiceanu, C.M. & Ruppert, D. (2004). Likelihood ratio tests in linear
mixed models with one variance component. *Journal of the Royal
Statistical Society B*, 66(1), 165-185.

Fitzmaurice, G.M., Laird, N.M. & Ware, J.H. (2011). *Applied
longitudinal analysis* (2nd ed.). Wiley.

Halekoh, U. & Højsgaard, S. (2014). A Kenward-Roger approximation and
parametric bootstrap methods for tests in linear mixed models: The R
package pbkrtest. *Journal of Statistical Software*, 59(9).
[doi:10.18637/jss.v059.i09](https://doi.org/10.18637/jss.v059.i09)

Johnson, P.C.D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to
random slopes models. *Methods in Ecology and Evolution*, 5(9), 944-946.
[doi:10.1111/2041-210X.12225](https://doi.org/10.1111/2041-210X.12225)

Kenward, M.G. & Roger, J.H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics*, 53(3),
983-997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

Liang, K.-Y. & Zeger, S.L. (1986). Longitudinal data analysis using
generalized linear models. *Biometrika*, 73(1), 13-22.

Nakagawa, S. & Schielzeth, H. (2013). A general and simple method for
obtaining R2 from generalized linear mixed-effects models. *Methods in
Ecology and Evolution*, 4(2), 133-142.

Nakagawa, S., Johnson, P.C.D. & Schielzeth, H. (2017). The coefficient
of determination R2 and intra-class correlation coefficient from
generalized linear mixed-effects models revisited and expanded. *Journal
of the Royal Society Interface*, 14(134), 20170213.
[doi:10.1098/rsif.2017.0213](https://doi.org/10.1098/rsif.2017.0213)

Pinheiro, J.C. & Bates, D.M. (2000). *Mixed-effects models in S and
S-PLUS*. Springer.

Self, S.G. & Liang, K.-Y. (1987). Asymptotic properties of maximum
likelihood estimators and likelihood ratio tests under nonstandard
conditions. *Journal of the American Statistical Association*, 82(398),
605-610.

Stram, D.O. & Lee, J.W. (1994). Variance components testing in the
longitudinal mixed effects model. *Biometrics*, 50(4), 1171-1177.

Verbeke, G. & Lesaffre, E. (1997). The effect of misspecifying the
random-effects distribution in linear mixed models for longitudinal
data. *Computational Statistics & Data Analysis*, 23(4), 541-556.

Zeger, S.L., Liang, K.-Y. & Albert, P.S. (1988). Models for longitudinal
data: A generalized estimating equation approach. *Biometrics*, 44(4),
1049-1060.

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_ordinal](https://amaltawfik.github.io/spicy/reference/table_regression_ordinal.md)
for the thresholds of `clmm` and of the ordinal family of `glmmTMB`;
[table_regression_counts](https://amaltawfik.github.io/spicy/reference/table_regression_counts.md)
for the zero-inflation, hurdle and dispersion blocks of `glmmTMB`; the
[Mixed-effects regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html)
article.

## Examples

``` r
# \donttest{
if (requireNamespace("lme4", quietly = TRUE)) {
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject),
                    data = lme4::sleepstudy)
  print(table_regression(fit))

  # Variances instead of standard deviations, estimates only.
  print(table_regression(fit, re_scale = "variance", re_columns = "est"))

  # Nested comparison, fitted by maximum likelihood.
  m1 <- lme4::lmer(Reaction ~ 1 + (1 | Subject),
                   data = lme4::sleepstudy, REML = FALSE)
  m2 <- lme4::lmer(Reaction ~ Days + (1 | Subject),
                   data = lme4::sleepstudy, REML = FALSE)
  print(table_regression(list(m1, m2), nested = TRUE))
}
#> P-values and CIs of the `lme4::lmer()` model use the normal distribution, a large-sample approximation.
#> ℹ For a t distribution with Satterthwaite df, which suits models with few groups, refit with `lmerTest::lmer()` (install lmerTest if needed).
#> This message is displayed once per session.
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      SE        95% CI         p   
#> ─────────────────────────────────┼────────────────────────────────────────
#>  (Intercept)                     │  251.41  6.82  [238.03, 264.78]  <.001 
#>  Days                            │   10.47  1.55  [  7.44,  13.50]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                 │                                        
#>    σ Subject (Intercept)         │   24.74  5.84  [ 15.58,  39.28]   –    
#>    σ Subject Days                │    5.92  1.25  [  3.92,   8.95]   –    
#>    ρ Subject ((Intercept), Days) │    0.07  0.33  [ -0.52,   0.61]   –    
#>    σ (Residual)                  │   25.59  1.51  [ 22.80,  28.72]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                               │  180                                   
#>  Groups (Subject)                │   18                                   
#>  R² (marginal)                   │    0.28                                
#>  R² (conditional)                │    0.80                                
#>  AIC                             │ 1755.6                                 
#>  BIC                             │ 1774.8                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: normal distribution, large-sample approximation. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      SE        95% CI         p   
#> ─────────────────────────────────┼────────────────────────────────────────
#>  (Intercept)                     │  251.41  6.82  [238.03, 264.78]  <.001 
#>  Days                            │   10.47  1.55  [  7.44,  13.50]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                 │                                        
#>    σ² Subject (Intercept)        │  612.10   –           –           –    
#>    σ² Subject Days               │   35.07   –           –           –    
#>    ρ Subject ((Intercept), Days) │    0.07   –           –           –    
#>    σ² (Residual)                 │  654.94   –           –           –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                               │  180                                   
#>  Groups (Subject)                │   18                                   
#>  R² (marginal)                   │    0.28                                
#>  R² (conditional)                │    0.80                                
#>  AIC                             │ 1755.6                                 
#>  BIC                             │ 1774.8                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: normal distribution, large-sample approximation. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
#> Hierarchical linear mixed-effects regression: Reaction
#> 
#>                                  Model 1                 Model 2          
#>                            ────────────────────  ──────────────────────── 
#>  Variable                │    B      SE     p         B        SE     p   
#> ─────────────────────────┼────────────────────────────────────────────────
#>  (Intercept)             │  298.51  8.79  <.001   251.41      9.51  <.001 
#>  Days                    │                         10.47      0.80  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                                
#>    σ Subject (Intercept) │   34.59  6.72   –       36.01      6.45   –    
#>    σ (Residual)          │   44.26  2.46   –       30.90      1.72   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                   180                     
#>  Groups (Subject)        │   18                    18                     
#>  ICC                     │    0.38                  0.58                  
#>  R² (marginal)           │    0.00                  0.29                  
#>  R² (conditional)        │    0.38                  0.70                  
#>  AIC                     │ 1916.5                1802.1                   
#>  BIC                     │ 1926.1                1814.9                   
#>  ΔAIC                    │     –                 -114.5                   
#>  ΔBIC                    │     –                 -111.3                   
#>  Δχ²                     │     –                  116.46 (1)              
#>  p (change)              │     –                    <.001                 
#> 
#> Note. Linear mixed-effects regression models. Std. errors: classical (model-based). P-values: normal distribution, large-sample approximation. Model 1: random effects (ML): LR test vs linear regression, χ̄²(1) = 50.51, p < .001. Model 2: random effects (ML): LR test vs linear regression, χ̄²(1) = 106.21, p < .001. ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
# }
```
