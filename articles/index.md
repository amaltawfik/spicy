# Articles

### Articles

- [Getting started with
  spicy](https://amaltawfik.github.io/spicy/articles/spicy.md):

  Get started with spicy for descriptive statistics, variable
  inspection, frequency tables, cross-tabulations, association measures,
  categorical and continuous summary tables, regression tables, and
  codebooks in R. A tidyverse-friendly alternative to SPSS and Stata for
  survey and labelled data workflows.

- [Explore variables and build
  codebooks](https://amaltawfik.github.io/spicy/articles/variable-exploration.md):

  Inspect variables and labels, and build a codebook in the console,
  Excel, or PDF, with varlist(), vl(), code_book(), and
  label_from_names(), for survey and labelled data in R.

- [Frequency tables and
  cross-tabulations](https://amaltawfik.github.io/spicy/articles/frequency-tables.md):

  Create frequency tables and cross-tabulations with chi-squared tests,
  effect sizes, and weighted counts in R using the spicy package. Covers
  sorting, percentages, grouping, and labelled data.

- [Cramér's V, Phi, and association
  measures](https://amaltawfik.github.io/spicy/articles/association-measures.md):

  Calculate Cramér’s V, Phi, Goodman-Kruskal Gamma, Kendall’s Tau-b,
  Somers’ D, and other effect sizes for contingency tables in R, with
  confidence intervals and p-values.

- [Categorical summary
  tables](https://amaltawfik.github.io/spicy/articles/table-categorical.md):

  Build categorical summary tables in R with table_categorical(),
  including grouped cross-tabulations, effect sizes, confidence
  intervals, and export to gt, tinytable, flextable, Excel, or Word —
  APA formatting by default, named journal styles (JAMA, NEJM, The
  Lancet, …) by argument.

- [Continuous summary
  tables](https://amaltawfik.github.io/spicy/articles/table-continuous.md):

  Build continuous summary tables in R with table_continuous(),
  including grouped descriptives, group-comparison tests, effect sizes,
  and export to console, gt, tinytable, flextable, Excel, or Word — APA
  formatting by default, named journal styles (JAMA, NEJM, The Lancet,
  …) by argument.

- [Model-based continuous summary
  tables](https://amaltawfik.github.io/spicy/articles/table-continuous-lm.md):

  Build model-based summary tables for continuous outcomes in R with
  table_continuous_lm(): estimated marginal means, robust /
  cluster-robust / bootstrap / jackknife standard errors, case weights,
  additive covariate adjustment (G-computation or equal-weight), four
  effect-size families (f2, Cohen’s d, Hedges’s g, Hays’s omega2) with
  noncentral CIs, and journal-styled output (APA by default; JAMA, NEJM,
  The Lancet, … by name) to console, gt, tinytable, flextable, Excel,
  Word, or clipboard.

- [One outcome across several
  groupings](https://amaltawfik.github.io/spicy/articles/table-outcome.md):

  Build the transposed summary table in R with table_outcome(): one
  continuous outcome described across the levels of several categorical
  variables, one block of rows per variable, a group comparison per
  block, and a marginal Overall row — with the same statistic vocabulary
  and the same output engines as table_continuous().

- [Multiple-response
  questions](https://amaltawfik.github.io/spicy/articles/table-multiresponse.md):

  Tabulate a “check all that apply” question in R with
  table_multiresponse(): one row per item, counts with percentages of
  respondents or of responses, a stated base, and, across groups, a
  chi-squared or Fisher’s exact test per item with a Holm adjustment and
  a global test with the second-order Rao-Scott correction, rendered by
  the same output engines as table_categorical().

- [Item
  batteries](https://amaltawfik.github.io/spicy/articles/table-battery.md):

  Tabulate a battery of survey items rated on one scale in R with
  table_battery(): one row per item, one column per level, row
  percentages with their base, a summary column for the top of the
  scale, and, across groups, a test per item with a Holm adjustment,
  rendered by the same output engines as table_categorical().

- [Summary tables from a survey
  design](https://amaltawfik.github.io/spicy/articles/survey-tables.md):

- [Publication-ready regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression.md):

  Regression tables for fitted models in R with journal-grade formatting
  (APA by default; JAMA, NEJM, The Lancet, Annals, or AER by name):
  classical, heteroskedasticity-consistent and cluster-robust variance,
  five standardization methods, partial effect sizes with noncentral-F
  CIs, average marginal effects, multiple-comparison adjustment,
  side-by-side and hierarchical layouts, and output to console, gt,
  tinytable, flextable, Excel, Word, or clipboard.

- [Supported
  models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.md):

  The model classes
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  supports, in one table: linear and generalized linear models, robust
  and IV estimators, mixed effects, ordinal and multinomial outcomes,
  two-part count models, survival models, survey-weighted and Bayesian
  fits – with each family’s marginal-effects estimand, exponentiate
  semantics and row blocks, plus the robust-variance backends and
  standardized-coefficient support each family takes.

- [The structured view: programmatic access to spicy
  tables](https://amaltawfik.github.io/spicy/articles/as-structured.md):

  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  exposes the typed representation behind every spicy table, from
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  to
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md)
  and the survey twins: a numeric body with per-row identity columns,
  per-column metadata, per-cell status, and the format specification.
  Filter rows programmatically, aggregate raw values, or build a custom
  renderer – against one schema for all of them.

- [Robust, IV, quantile and panel regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.md):

  Publication-ready tables in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  for heteroskedasticity- and cluster-robust standard errors,
  [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
  fixed-effects models with fixest, instrumental variables, tobit and
  quantile regression.

- [Mixed-effects regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.md):

  Publication-ready tables for mixed-effects (multilevel) regression in
  R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  the textbook model-building sequence on the High School & Beyond data
  (ICC, contextual effects, random slopes, cross-level interactions),
  random effects as table rows, the boundary-corrected chi-bar-squared
  test, opt-in per-term LRT / RLRT, Nakagawa R-squared, Satterthwaite
  inference, three-level and crossed designs, and the `lme4`, `glmmTMB`,
  `nlme`, and `ordinal` engines.

- [GEE regression tables (population-averaged
  models)](https://amaltawfik.github.io/spicy/articles/table-regression-gee.md):

  Publication-ready tables for generalized estimating equations in R
  with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  when the population-averaged estimand is the right one, coefficients
  with the fit’s own cluster-robust sandwich inference, the working
  correlation structure disclosed in the footer, QIC-based comparison of
  working correlations, jackknife variants for few clusters, odds ratios
  with event counts, and population-averaged marginal effects.

- [Count and two-part regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-counts.md):

  Publication-ready tables for count regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  Poisson and negative-binomial rate ratios, zero-inflated and hurdle
  models with their zero component as a labeled block, per-block
  exponentiation, combined average marginal effects, cluster-robust
  variance across both components, and zero-inflated mixed models with
  `glmmTMB`.

- [Survival regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-survival.md):

  Publication-ready tables for survival regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  Cox hazard ratios with events and concordance, cluster-robust
  (Lin-Wei) variance for multi-center data, hierarchical Cox comparisons
  by partial-likelihood ratio test, accelerated failure time models with
  time ratios, and the `survival`, `rms`, and `flexsurv` engines.

- [Ordinal regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.md):

  Publication-ready tables for ordinal (proportional-odds / cumulative
  logit) regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  shared slope coefficients and ordered thresholds, odds ratios,
  per-outcome-category average marginal effects laid out as a
  probability matrix, cluster-robust variance, the
  [`MASS::polr`](https://rdrr.io/pkg/MASS/man/polr.html) and
  [`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html) engines and
  their mixed counterparts, testing the proportional-odds assumption,
  and the partial proportional odds and scale relaxations.

- [Multinomial regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-multinomial.md):

  Publication-ready tables for multinomial logistic regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  outcome categories as columns, odds ratios (what Stata labels
  relative-risk ratios), per-category average marginal effects, changing
  the reference category, nested comparison by likelihood-ratio test,
  and the [`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html)
  engine plus the `mlogit` discrete-choice engine.

- [Additive, beta and selection regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.md):

  Publication-ready tables in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  for generalized additive models
  ([`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), `bam()`),
  beta regression
  ([`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html))
  and sample-selection models
  ([`sampleSelection::selection()`](https://r-forge.r-project.org/projects/sampleselection/reference/selection.html),
  `heckit()`, `treatReg()`): smooth terms with their effective degrees
  of freedom, the precision submodel, the error terms of a selection
  model, and what each note says.

- [Regression tables for rms
  fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.md):

  Publication-ready tables for models fitted with the rms package in R
  with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `lrm()`, `ols()`, `Glm()` and `cph()` fits, restricted cubic splines
  and how to test and read them, Nagelkerke’s R², robust and bootstrap
  variance, penalized estimation.

- [Regression tables for survey
  designs](https://amaltawfik.github.io/spicy/articles/table-regression-survey.md):

  Publication-ready tables for design-based regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
  `svyolr()` and `svycoxph()` fits with the variance and the degrees of
  freedom of the design, weights compared with a declared design, odds
  ratios and average marginal effects under the design, tests of a term,
  the design-based AIC, subpopulations and replicate weights.

- [Bayesian regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-bayesian.md):

  Publication-ready tables for Bayesian regression in R with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  posterior medians and credible intervals, the deliberate absence of
  p-values, convergence checks before reading, prior disclosure, random
  effects from the posterior draws, and the `rstanarm` and `brms`
  engines.

- [Categorical
  predictors](https://amaltawfik.github.io/spicy/articles/categorical-predictors.md):

  How categorical predictors enter a regression table and how to work
  with them: dummy coding and the reference level, joint
  (multiple-degree-of-freedom) tests of a factor, R’s polynomial
  contrasts for ordered factors, the scores-versus-dummies decision for
  ordinal predictors, successive-difference coding, and why continuous
  predictors should not be categorized.

- [Summary tables for
  reporting](https://amaltawfik.github.io/spicy/articles/summary-tables-reporting.md):

  Learn when to use each function of the spicy table family – from
  table_categorical() to table_regression(), including table_outcome()
  and the survey-design twins – how their shared arguments fit together,
  and which output format to choose for console, Quarto, Word, or Excel
  workflows.
