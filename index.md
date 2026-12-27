# spicy: frequency tables, cross-tabulations, summary and regression tables in R

spicy is an R package for publication-ready tables: frequency tables and
cross-tabulations, association measures, categorical and continuous
summary tables, regression tables for 48 model classes, and labelled
survey data workflows.

## Features

Every summary and regression table prints as readable text in the
console and exports to gt, tinytable, flextable, Excel, Word, or the
clipboard, following rigorous reporting conventions: APA by default,
with named journal styles. Around the tables, spicy provides the
survey-data tools that feed them: variable inspection, codebooks, label
extraction, and row-wise summaries.

- **Frequency tables** with
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md).
- **Cross-tabulations** with
  [`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md):
  percentages, weights, chi-squared tests, and effect sizes.
- **Association measures**:
  [`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.md),
  [`phi()`](https://amaltawfik.github.io/spicy/reference/phi.md),
  [`gamma_gk()`](https://amaltawfik.github.io/spicy/reference/gamma_gk.md),
  [`kendall_tau_b()`](https://amaltawfik.github.io/spicy/reference/kendall_tau_b.md),
  [`somers_d()`](https://amaltawfik.github.io/spicy/reference/somers_d.md)
  and 6 other coefficients;
  [`assoc_measures()`](https://amaltawfik.github.io/spicy/reference/assoc_measures.md)
  computes the full set at once.
- **Categorical and continuous summary tables** with
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  and
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  overall or by group.
- **Multiple-response tables** with
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md):
  “check all that apply” items read as one question, overall or by
  group, with a global test that allows for several answers per
  respondent. The function is experimental in this release.
- **Item batteries** with
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md):
  several items rated on one scale, one row per item and one column per
  level, with a test per item across groups. The function is
  experimental in this release.
- **Outcome-first summary tables** with
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):
  one continuous outcome described across several groupings, one block
  of rows per grouping variable, a group comparison per block, and a
  marginal `Overall` row. It is the transpose of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  with the same statistic vocabulary and output engines.
- **Design-based summary tables** with
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
  and
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  on a
  [`survey::svydesign`](https://rdrr.io/pkg/survey/man/svydesign.html)
  object: estimates, SEs and CIs from the `survey` package (Taylor
  linearization or replicate weights), design degrees of freedom,
  observed and weighted counts. They are the design twins of the two
  families above, with the same statistic vocabulary and output engines.
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)
  is the design twin of
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md):
  percentages estimated under the design and a design-based test per
  item.
  [`table_outcome_svy()`](https://amaltawfik.github.io/spicy/reference/table_outcome_svy.md)
  is the design twin of
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):
  one outcome across several groupings, with a design-based test per
  block.
- **Model-based continuous summary tables** with
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  for linear-model reporting: classical / HC\* / cluster-robust /
  bootstrap / jackknife variance, four effect-size families (f², Cohen’s
  d, Hedges’s g, Hays’s omega²) with noncentral CIs, additive covariate
  adjustment with G-computation (Stata `margins` style) or equal-weight
  (`emmeans` style) marginal means, and weighted comparisons.
- **Regression tables** with
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  for one or more fitted models side by side, across 48 model classes in
  17 families (see [*Supported models*](#supported-models) below):
  classical / heteroskedasticity-robust / cluster-robust / bootstrap /
  jackknife variance with each class’s field-standard backend,
  standardized coefficients, family-aware `exponentiate` (OR / IRR / HR
  / RR / MR, link-gated), Wald or profile-likelihood CIs, average
  marginal effects (per-category for ordinal and multinomial models),
  partial *f²* / *η²* / *ω²* / *χ²* effect sizes, variance inflation
  factors, class-aware fit statistics (pseudo-*R²*, Nakagawa marginal /
  conditional *R²*, ICC), hierarchical model comparisons with the
  correct nested test per class (a Wald test on the requested matrix
  under a robust or cluster-robust `vcov`), and multiple-comparison
  adjustment. Mixed models report their random effects as table rows
  with an optional boundary-correct per-term test, and `lmer` fits take
  Kenward-Roger inference; ordinal models report their thresholds, and
  cumulative-link mixed models
  ([`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html),
  `glmmTMB` with the ordinal family) both; zero-inflated and hurdle
  models report every model component. Survival models go beyond hazard
  ratios: adjusted restricted-mean-survival-time and risk differences by
  g-computation (`tau` / `at_time`), for `coxph` fits (stratified
  included) and `survreg` AFT fits, in single tables and in the
  univariable screen.
- **Univariable screening** with
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md):
  one-predictor-at-a-time models merged with the multivariable fit,
  per-predictor n and events, for `glm`, `lm`, and Cox outcomes.
- **One exposure, several outcomes** with
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md):
  one model per outcome, each with the same exposure and covariates, and
  p-values adjusted across the outcomes by default.
- **Coefficient plots** with
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  `autoplot()` on a regression table: the estimates and their confidence
  intervals, laid out as the table, with its numbers beside the plot on
  request.
- **Journal styles** with
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md):
  `style = "jama"`, `"nejm"`, `"lancet"`, `"annals"`, `"apa"`, or
  `"aer"` restyles any table, every rule sourced from each style’s
  published guidelines. For a French table,
  `options(spicy.language = "fr")` gives the words and the French
  typography together.
- **Variable inspection** with
  [`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
  and [`vl()`](https://amaltawfik.github.io/spicy/reference/varlist.md):
  names, labels, values, classes, distinct values (`N_distinct`), valid
  observations (`N_valid`), and missing data.
- **Codebooks** with
  [`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md):
  variables, values, and unweighted counts, printed in the console,
  written to Excel, or compiled to a PDF with a cover, notes
  (paragraphs, lists, italics, bold, code, links), one sheet per
  variable, and an index.
- **Label extraction** with
  [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md),
  including LimeSurvey-style headers.
- **Row-wise summaries** with
  [`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
  [`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md),
  and
  [`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md),
  with explicit control over missing values.

Works with `labelled`, `factor`, `ordered`, `Date`, `POSIXct`, and other
common variable types and honors **declared missing values** (haven’s
`na_values`/`na_range`, tagged NAs) across the descriptive functions,
with disclosure notes and a `user_na` escape hatch. For a full
introduction, see [Getting started with
spicy](https://amaltawfik.github.io/spicy/articles/spicy.html).

## What makes the tables dependable

- **One table, every output, verified.** The console rendering and the
  gt, tinytable, flextable, Word, Excel, and clipboard outputs are kept
  cell-for-cell identical by dedicated parity test batteries
  (significance stars, `events/total` counts, reference rows, block
  structure, captions, and disclosure notes included). What you publish
  is what you saw.
- **Numbers validated against reference implementations.** Estimates,
  standard errors, and association measures are pinned, to the digit,
  against independent software and packages (SPSS/PSPP conventions for
  contingency measures, Stata conventions for cluster-robust variance,
  [`survival::concordance()`](https://rdrr.io/pkg/survival/man/concordance.html),
  exact order-statistic confidence intervals for medians), and each
  convention is documented where the number is produced.
- **Disclosure by default.** Whatever affects the numbers is stated in
  the table’s own notes, on every output: removed missing values,
  estimation samples, standard-error types, test choices,
  multiple-comparison families.
- **A typed, versioned table contract.**
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
  returns the complete typed view of a regression or summary table
  (values, precisions, significance markers, row roles), with an
  explicit contract version, so custom renderers and downstream
  pipelines can detect changes instead of silently mis-reading them.
- **Hard errors over silent guesses.** Requests a model class cannot
  honor are refused with a classed, actionable error, never rendered as
  an empty column or a silently substituted statistic.

## Supported models

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
accepts a single fit or a list of fits from any of these classes, and
renders them with the conventions of each model family:

| Family | Engines |
|----|----|
| Linear | [`stats::lm()`](https://rdrr.io/r/stats/lm.html), [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html), [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html), [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html), [`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html) |
| Generalized linear | [`stats::glm()`](https://rdrr.io/r/stats/glm.html), [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html), `stats::glm(method = brglm2::brglmFit)`, [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html), [`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html), [`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html) (Firth logistic regression), [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html), [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (binomialff, betabinomial, poissonff and negbinomial families) |
| Mixed effects | [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html), [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html), [`mmrm::mmrm()`](https://openpharma.github.io/mmrm/latest-tag/reference/mmrm.html) |
| Population-averaged (GEE) | [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) (native sandwich SEs, working correlation disclosed) |
| Ordinal | [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html), [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) (incl. partial proportional odds), [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html), [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) (ordinal family), [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (cumulative, propodds, acat, cratio and sratio families) |
| Multinomial | [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html), [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html), [`mlogit::mlogit()`](https://rdrr.io/pkg/mlogit/man/mlogit.html), [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (multinomial family) |
| Counts, two-part | [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html), [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html), [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) (zero-inflation, hurdle and dispersion components), [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (zero-truncated, zero-inflated and hurdle families) |
| Survival | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html), [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html), [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html), [`flexsurv::flexsurvreg()`](https://chjackson.github.io/flexsurv/reference/flexsurvreg.html) |
| Instrumental variables | [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html), [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), `ivreg::ivreg(method = "M")`, `ivreg::ivreg(method = "MM")`, [`estimatr::iv_robust()`](https://declaredesign.org/r/estimatr/reference/iv_robust.html) |
| Quantile | [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) |
| Panel, fixed effects | [`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html), [`fixest::feglm()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::femlm()`](https://lrberge.github.io/fixest/reference/femlm.html), [`fixest::fenegbin()`](https://lrberge.github.io/fixest/reference/femlm.html), [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) |
| Tobit, selection | [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html), [`sampleSelection::selection()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::heckit()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`sampleSelection::treatReg()`](https://rdrr.io/pkg/sampleSelection/man/selection.html), [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (tobit family) |
| Additive | [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) |
| Beta regression | [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html) |
| Vector generalized linear | [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) (incl. partial proportional odds), [`VGAM::vgam()`](https://rdrr.io/pkg/VGAM/man/vgam.html) |
| Nonlinear | [`stats::nls()`](https://rdrr.io/r/stats/nls.html) |
| Survey-weighted | [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html), [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), [`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html) (design-based SEs) |
| Bayesian | [`rstanarm::stan_glm()`](https://mc-stan.org/rstanarm/reference/stan_glm.html), [`rstanarm::stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html), [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html) (posterior median, MAD SD, credible intervals, probability of direction on request) |

Class-specific structure renders as labeled blocks in the same table:
random effects (with SE and CI on each variance component, and an
optional boundary-correct per-term likelihood-ratio test), ordinal
thresholds, non-proportional effects, zero-inflation and dispersion
components. Robust variance requests use each class’s field-standard
backend and are refused with a clear message when no valid backend
exists.

Models fitted on multiply imputed data sets, the object
[`with()`](https://rdrr.io/r/base/with.html) returns from
[mice](https://CRAN.R-project.org/package=mice) or
[mitml](https://CRAN.R-project.org/package=mitml), are pooled into one
table by Rubin’s rules.

The full capability map (each family’s marginal-effects estimand,
`exponentiate` semantics, robust-variance backends and
standardized-coefficient support) is the [Supported
models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.html)
article;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
returns the same registry as a data frame.

## Installation

Install the current CRAN release, recommended for most users:

``` r

install.packages("spicy")
```

Install the latest [r-universe](https://amaltawfik.r-universe.dev/spicy)
build:

``` r

install.packages(
  "spicy",
  repos = c(
    "https://amaltawfik.r-universe.dev",
    "https://cloud.r-project.org"
  )
)
```

This installs `spicy` from r-universe when available; CRAN is included
only as a fallback for dependencies. The r-universe build may be newer
than the current CRAN release.

Install the development version from GitHub with `pak`:

``` r

# install.packages("pak")
pak::pak("amaltawfik/spicy")
```

Or with `remotes`:

``` r

# install.packages("remotes")
remotes::install_github("amaltawfik/spicy")
```

------------------------------------------------------------------------

## Quick tour

The examples below use the bundled `sochealth` dataset.

### Inspect variables

![varlist demo with labelled
data](https://raw.githubusercontent.com/amaltawfik/spicy/main/man/figures/animation_varlist.gif)

``` r

varlist(sochealth, tbl = TRUE)
#> # A tibble: 29 × 7
#>    Variable          Label                 Values Class N_distinct N_valid   NAs
#>    <chr>             <chr>                 <chr>  <chr>      <int>   <int> <int>
#>  1 sex               Sex                   Femal… fact…          2    1200     0
#>  2 age               Age (years)           25, 2… nume…         51    1200     0
#>  3 age_group         Age group             25-34… orde…          4    1200     0
#>  4 education         Highest education le… Lower… orde…          3    1200     0
#>  5 social_class      Subjective social cl… Lower… orde…          5    1200     0
#>  6 region            Region of residence   Centr… fact…          6    1200     0
#>  7 employment_status Employment status     Emplo… fact…          4    1200     0
#>  8 income_group      Household income gro… Low, … orde…          4    1182    18
#>  9 income            Monthly household in… 1000,… nume…       1052    1200     0
#> 10 smoking           Current smoker        No, Y… fact…          2    1175    25
#> # ℹ 19 more rows
```

### Codebooks

[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
documents a data frame: the list of variables in the console, an Excel
workbook, or a PDF with a cover, a page about the data, one sheet per
variable, and an index. The notes take paragraphs and list items, with
italics, bold, code, and links.

``` r

code_book(
  sochealth,
  title = "Social health survey",
  subtitle = "Simulated data shipped with spicy",
  authors = list(
    list(
      name = "Jane Doe",
      affiliation = "University of Somewhere",
      orcid = "0000-0002-1825-0097"
    ),
    list(name = "John Doe", affiliation = "Somewhere Institute of Public Health")
  ),
  notes = c(
    "Simulated data shipped with *spicy* (`?sochealth`): 1,200 respondents of a fictitious social health survey.",
    "- `weight` is the survey design weight: the counts of this codebook are **unweighted**."
  ),
  output = "sochealth_codebook.pdf"
)
```

![The cover of the PDF codebook: the word CODEBOOK in spaced capitals,
the title Social health survey, its subtitle, two authors with their
affiliations and an ORCID link, and the
date](https://amaltawfik.github.io/spicy/codebook/cover.png)

![The sheet of one variable in the PDF codebook: a band with its
position, name, and type, its label, the counts of valid, missing, and
distinct values, and the table of its values with n, percent, and valid
percent, the system missing row in
gray](https://amaltawfik.github.io/spicy/codebook/sheet.png)

The whole document: [the
PDF](https://amaltawfik.github.io/spicy/codebook/sochealth_codebook.pdf),
[the same in
French](https://amaltawfik.github.io/spicy/codebook/sochealth_codebook_fr.pdf),
and [the Excel
workbook](https://amaltawfik.github.io/spicy/codebook/sochealth_codebook.xlsx).
See [Explore variables and build
codebooks](https://amaltawfik.github.io/spicy/articles/variable-exploration.html)
for more on
[`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md),
[`vl()`](https://amaltawfik.github.io/spicy/reference/varlist.md), and
[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md).

### Frequency tables and cross-tabulations

``` r

freq(sochealth, income_group)
#> Frequency table: income_group
#> 
#>  Category   │ Values            Freq.    Percent    Valid Percent 
#> ────────────┼─────────────────────────────────────────────────────
#>  Valid      │ Low                 247       20.6             20.9 
#>             │ Lower middle        388       32.3             32.8 
#>             │ Upper middle        328       27.3             27.7 
#>             │ High                219       18.2             18.5 
#>  Missing    │ NA                   18        1.5                  
#> ────────────┼─────────────────────────────────────────────────────
#>  Total      │                    1200      100.0            100.0 
#> 
#> Label: Household income group
#> Class: ordered, factor
#> Data: sochealth

cross_tab(sochealth, smoking, education, percent = "col")
#> Crosstable: smoking x education (Column %)
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │              69.6               78.7        84.9 │    78.8 
#>  Yes      │              30.4               21.3        15.1 │    21.2 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │             100.0              100.0       100.0 │   100.0 
#>  n        │               257                527         391 │    1175 
#> 
#> χ²(2) = 21.6, p < .001
#> Cramér's V = 0.14
#> Missing values removed: 25 for smoking.
```

See [Frequency tables and
cross-tabulations](https://amaltawfik.github.io/spicy/articles/frequency-tables.html)
for [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md),
percentages, weights, and tests.

### Association measures

``` r

tbl <- xtabs(~ self_rated_health + education, data = sochealth)

# Quick scalar estimate
cramer_v(tbl)
#> [1] 0.1761697

# Detailed result with CI and p-value
cramer_v(tbl, detail = TRUE)
#> Estimate  SE  CI lower  CI upper      p
#>    0.176   –     0.120     0.231  <.001
```

See [Cramér’s V, Phi, and association
measures](https://amaltawfik.github.io/spicy/articles/association-measures.html)
for a guide on choosing the right measure.

### Summary tables

``` r

table_categorical(
  sochealth,
  select = c(smoking, physical_activity),
  labels = c(
    smoking           = "Current smoker",
    physical_activity = "Physical activity"
  )
)
#> Categorical table
#> 
#>  Variable            │   n      %    
#> ─────────────────────┼───────────────
#>  Current smoker      │               
#>    No                │  926    78.8  
#>    Yes               │  249    21.2  
#>    (Missing)         │   25          
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Physical activity   │               
#>    No                │  650    54.2  
#>    Yes               │  550    45.8  
#> 
#> Note. N = 1200.
```

``` r

table_categorical(
  sochealth,
  select = c(smoking, physical_activity),
  by = education,
  labels = c(
    smoking           = "Current smoker",
    physical_activity = "Physical activity"
  )
)
#> Categorical table by education
#> 
#>                      Lower secondary  Upper secondary  Tertiary     Total   
#>                      ───────────────  ───────────────  ─────────  ───────── 
#>  Variable          │   n        %       n        %      n    %     n    %   
#> ───────────────────┼────────────────────────────────────────────────────────
#>  Current smoker    │                                                        
#>    No              │  179     69.6     415     78.7    332  84.9  926  78.8 
#>    Yes             │   78     30.4     112     21.3     59  15.1  249  21.2 
#>    (Missing)       │    4               12               9         25       
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Physical activity │                                                        
#>    No              │  177     67.8     310     57.5    163  40.8  650  54.2 
#>    Yes             │   84     32.2     229     42.5    237  59.2  550  45.8 
#> 
#>  Variable          │   p     V  
#> ───────────────────┼────────────
#>  Current smoker    │ <.001  .14 
#>    No              │            
#>    Yes             │            
#>    (Missing)       │            
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌
#>  Physical activity │ <.001  .21 
#>    No              │            
#>    Yes             │            
#> 
#> Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539), Tertiary (n = 400). Percentages are column percentages. P-values: Pearson chi-squared test. V = Cramér's V.
```

``` r

table_continuous(
  sochealth,
  select = c(bmi, life_sat_health)
)
#> Descriptive statistics
#> 
#>                                                  95% CI          
#>                                               ────────────       
#>  Variable        │   M     SD    Min    Max    LL     UL     n   
#> ─────────────────┼───────────────────────────────────────────────
#>  bmi             │ 25.93  3.72  16.00  38.90  25.72  26.14  1188 
#>  life_sat_health │  3.55  1.25   1.00   5.00   3.48   3.62  1192 
#> 
#> Note. N = 1200. Missing values removed: 12 for bmi, 8 for life_sat_health. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.
```

``` r

table_continuous(
  sochealth,
  select = c(bmi, life_sat_health),
  by = education
)
#> Descriptive statistics by education
#> 
#>                                                                   95% CI    
#>                                                                ──────────── 
#>  Variable        │ Group              M     SD    Min    Max    LL     UL   
#> ─────────────────┼──────────────────────────────────────────────────────────
#>  bmi             │ Lower secondary  28.09  3.47  18.20  38.90  27.66  28.51 
#>                  │ Upper secondary  26.02  3.43  16.00  37.10  25.73  26.31 
#>                  │ Tertiary         24.39  3.52  16.00  33.00  24.04  24.74 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  life_sat_health │ Lower secondary   2.71  1.20   1.00   5.00   2.57   2.86 
#>                  │ Upper secondary   3.53  1.19   1.00   5.00   3.43   3.63 
#>                  │ Tertiary          4.11  1.04   1.00   5.00   4.01   4.21 
#> 
#>  Variable        │ Group             n     p   
#> ─────────────────┼─────────────────────────────
#>  bmi             │ Lower secondary  260  <.001 
#>                  │ Upper secondary  534        
#>                  │ Tertiary         394        
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  life_sat_health │ Lower secondary  259  <.001 
#>                  │ Upper secondary  534        
#>                  │ Tertiary         399        
#> 
#> Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539), Tertiary (n = 400). Missing values removed: 12 for bmi, 8 for life_sat_health. P-values: Welch one-way ANOVA. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.
```

``` r

table_continuous_lm(
  sochealth,
  select = c(wellbeing_score, bmi),
  by = sex,
  vcov = "HC3",
  output = "data.frame"
)
#>          variable           label M (Female) M (Male)         Δ  95% CI LL
#> 1 wellbeing_score wellbeing_score   67.16194 71.04879 3.8868576 2.12265210
#> 2             bmi             bmi   25.68506 26.19685 0.5117882 0.08904596
#>   95% CI UL            p          R²    n
#> 1 5.6510631 1.670572e-05 0.015475137 1200
#> 2 0.9345305 1.769614e-02 0.004728908 1188
```

``` r

fit <- lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
table_regression(fit)
#> Linear regression: wellbeing_score
#> 
#>  Variable        │    B      SE       95% CI        p   
#> ─────────────────┼──────────────────────────────────────
#>  (Intercept)     │   65.20  1.66  [61.95, 68.45]  <.001 
#>  age             │    0.05  0.03  [-0.01,  0.11]   .130 
#>  sex:            │                                      
#>    Female (ref.) │     –     –          –          –    
#>    Male          │    3.86  0.91  [ 2.08,  5.63]  <.001 
#>  smoking:        │                                      
#>    No (ref.)     │     –     –          –          –    
#>    Yes           │   -1.72  1.11  [-3.89,  0.45]   .121 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1175                                 
#>  R²              │    0.02                              
#>  Adj. R²         │    0.02                              
#> 
#> Note. Linear regression. Rows with missing values removed: 25. Std. errors: classical (OLS). CI = confidence interval.
```

Regression tables cover 48 model classes with the conventions of each
family. A mixed-effects fit, for example, reports its random effects as
rows (SD, correlation, residual, each with SE and CI), the ICC and group
sizes as fit statistics, and the likelihood-ratio test of the random
part with the boundary-correct chi-bar-squared p-value:

``` r

library(lme4)
fit_mixed <- lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
table_regression(fit_mixed)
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
```

See [Categorical summary
tables](https://amaltawfik.github.io/spicy/articles/table-categorical.html)
for categorical summaries, [Continuous summary
tables](https://amaltawfik.github.io/spicy/articles/table-continuous.html)
for continuous summaries and group comparisons, [Model-based continuous
summary
tables](https://amaltawfik.github.io/spicy/articles/table-continuous-lm.html)
for weighted or robust linear-model reporting, [Publication-ready
regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
for
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
across model families, and [Summary tables for
reporting](https://amaltawfik.github.io/spicy/articles/summary-tables-reporting.html)
for an overview of summary tables.

The same numbers can be laid out outcome-first: one outcome, several
groupings, one block per grouping.

``` r

table_outcome(
  sochealth,
  outcome = bmi,
  select = c(sex, smoking)
)
#> Descriptive statistics of bmi
#> 
#>                                              95% CI                
#>                                           ────────────             
#>  Variable    │   M     SD    Min    Max    LL     UL     n     p   
#> ─────────────┼─────────────────────────────────────────────────────
#>  Overall     │ 25.93  3.72  16.00  38.90  25.72  26.14  1188       
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  sex         │                                                .018 
#>    Female    │ 25.69  3.78  16.00  38.90  25.39  25.98   616       
#>    Male      │ 26.20  3.64  16.00  37.70  25.90  26.50   572       
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  smoking     │                                                .903 
#>    No        │ 25.96  3.76  16.00  38.90  25.72  26.21   915       
#>    Yes       │ 25.93  3.58  16.80  35.30  25.48  26.38   248       
#>    (Missing) │ 24.74  3.63  17.60  32.50  23.24  26.23    25       
#> 
#> Note. N = 1200. Missing values removed: 12 for bmi. P-values: Welch t-test. Each block compares bmi across the levels of one variable, without controlling for the other variables. Overall = the whole analytic sample. CI = confidence interval; LL = lower limit; UL = upper limit.
```

A “check all that apply” question gets a table of its own, one row per
item. In `sochealth`, five logical items record the sources of health
information a respondent used in the past 12 months. The article
[Multiple-response
questions](https://amaltawfik.github.io/spicy/articles/table-multiresponse.html)
explains the bases, the percentages and the tests.

``` r

table_multiresponse(
  sochealth,
  select = starts_with("info_"),
  by = sex
)
#> Multiple responses by sex
#> 
#>                          Female          Male           Total               
#>                       ─────────────  ─────────────  ──────────────          
#>  Variable           │   n      %       n      %       n       %        p    
#> ────────────────────┼───────────────────────────────────────────────────────
#>  info_doctor        │  377    62.9    344    60.9     721    61.9    1.000  
#>  info_pharmacist    │  137    22.9    119    21.1     256    22.0    1.000  
#>  info_internet      │  268    44.7    255    45.1     523    44.9    1.000  
#>  info_family        │  219    36.6    141    25.0     360    30.9    <.001  
#>  info_media         │   78    13.0     63    11.2     141    12.1    1.000  
#>  (No item chosen)   │   31     5.2     36     6.4      67     5.8     –     
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Base               │  599            565            1164                   
#> 
#> Note. Multiple answers possible: percentages can sum to more than 100%. Base: respondents who answered the question (excluded: 36 with no answer to the question). Item p-values: Pearson chi-squared test of each item by group. Adjusted for 5 tests (Holm method). Overall group comparison: Rao-Scott second-order corrected chi-squared test of multiple marginal independence, χ²(4.61) = 18.78, p = .002.
```

### Row-wise summaries

``` r

df <- data.frame(
  x1 = c(10, NA, 30, 40, 50),
  x2 = c(5, NA, 15, NA, 25),
  x3 = c(NA, 30, 20, 50, 10)
)

mean_n(df)
#> [1]       NA       NA 21.66667       NA 28.33333
sum_n(df, min_valid = 2)
#> [1] 15 NA 65 90 85
count_n(df, special = "NA")
#> [1] 1 2 0 1 0
```

See [Getting started with
spicy](https://amaltawfik.github.io/spicy/articles/spicy.html) for a
longer workflow using
[`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.md),
[`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.md), and
[`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.md).

### Label extraction

``` r

# LimeSurvey-style headers: "code. label"
df <- tibble::tibble(
  "age. Age of respondent" = c(25, 30),
  "score. Total score" = c(12, 14)
)
out <- label_from_names(df)
labelled::var_label(out)
#> $age
#> [1] "Age of respondent"
#> 
#> $score
#> [1] "Total score"
```

See [Explore variables and build
codebooks](https://amaltawfik.github.io/spicy/articles/variable-exploration.html)
for more on
[`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md),
[`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md),
and
[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md).

------------------------------------------------------------------------

## Documentation

Each workflow has a dedicated article on the package site:

- [Getting started with
  spicy](https://amaltawfik.github.io/spicy/articles/spicy.html)
- [Explore variables and build
  codebooks](https://amaltawfik.github.io/spicy/articles/variable-exploration.html)
- [Frequency tables and
  cross-tabulations](https://amaltawfik.github.io/spicy/articles/frequency-tables.html)
- [Cramér’s V, Phi, and association
  measures](https://amaltawfik.github.io/spicy/articles/association-measures.html)
- [Categorical summary
  tables](https://amaltawfik.github.io/spicy/articles/table-categorical.html)
- [Continuous summary
  tables](https://amaltawfik.github.io/spicy/articles/table-continuous.html)
- [Model-based continuous summary
  tables](https://amaltawfik.github.io/spicy/articles/table-continuous-lm.html)
- [One outcome across several
  groupings](https://amaltawfik.github.io/spicy/articles/table-outcome.html)
- [Multiple-response
  questions](https://amaltawfik.github.io/spicy/articles/table-multiresponse.html)
- [Item
  batteries](https://amaltawfik.github.io/spicy/articles/table-battery.html)
- [Summary tables from a survey
  design](https://amaltawfik.github.io/spicy/articles/survey-tables.html)
- [Publication-ready regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
- [Supported
  models](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.html)
- [The structured view: programmatic access to spicy
  tables](https://amaltawfik.github.io/spicy/articles/as-structured.html)
- [Robust, IV, quantile and panel regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
- [Mixed-effects regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html)
- [GEE regression tables (population-averaged
  models)](https://amaltawfik.github.io/spicy/articles/table-regression-gee.html)
- [Count and two-part regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-counts.html)
- [Survival regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-survival.html)
- [Ordinal regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.html)
- [Multinomial regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-multinomial.html)
- [Additive, beta and selection regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
- [Regression tables for rms
  fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.html)
- [Regression tables for survey
  designs](https://amaltawfik.github.io/spicy/articles/table-regression-survey.html)
- [Bayesian regression
  tables](https://amaltawfik.github.io/spicy/articles/table-regression-bayesian.html)
- [Categorical
  predictors](https://amaltawfik.github.io/spicy/articles/categorical-predictors.html)
- [Summary tables for
  reporting](https://amaltawfik.github.io/spicy/articles/summary-tables-reporting.html)

Key reference pages:
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.html),
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.html),
[`cramer_v()`](https://amaltawfik.github.io/spicy/reference/cramer_v.html),
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.html),
[`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.html),
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.html),
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.html),
[`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.html),
[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.html),
[`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.html),
[`mean_n()`](https://amaltawfik.github.io/spicy/reference/mean_n.html),
[`sum_n()`](https://amaltawfik.github.io/spicy/reference/sum_n.html),
and
[`count_n()`](https://amaltawfik.github.io/spicy/reference/count_n.html).
See the [full function
index](https://amaltawfik.github.io/spicy/reference/index.html) for
everything else.

------------------------------------------------------------------------

## Citation

To cite spicy in a publication or teaching material (this entry is
generated by `citation("spicy")` at build time and always refers to the
current CRAN release):

Tawfik A (2026). *spicy: Publication-Ready Tables for Descriptive
Statistics and Regression Models*. <doi:10.32614/CRAN.package.spicy>
<https://doi.org/10.32614/CRAN.package.spicy>. R package version 0.15.0,
<https://CRAN.R-project.org/package=spicy>.

``` R
@Manual{spicy,
  title = {spicy: Publication-Ready Tables for Descriptive Statistics and Regression Models},
  author = {Amal Tawfik},
  year = {2026},
  note = {R package version 0.15.0},
  url = {https://CRAN.R-project.org/package=spicy},
  doi = {10.32614/CRAN.package.spicy},
}
```

- Package DOI: <https://doi.org/10.32614/CRAN.package.spicy>.
- Source citation file:
  <https://github.com/amaltawfik/spicy/blob/main/inst/CITATION>

------------------------------------------------------------------------

## License

MIT. See
[`LICENSE`](https://github.com/amaltawfik/spicy/blob/main/LICENSE) for
details.
