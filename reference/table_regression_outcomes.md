# One exposure across several outcomes

Fits one model per outcome, each with the same exposure and the same
covariates, and shows the exposure's coefficients in one table: one row
per outcome for a numeric exposure, one block of rows per outcome for a
factor. The covariates enter every model and are named in the note, not
shown in the table. Each outcome is fitted by
[`stats::lm()`](https://rdrr.io/r/stats/lm.html),
[`stats::glm()`](https://rdrr.io/r/stats/glm.html) or
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html), as
`method` and `family` say. Models fitted beforehand, of any class
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
supports, are passed as a named list in `outcomes`: see [Models fitted
beforehand](#sec-models-fitted-beforehand).

## Usage

``` r
table_regression_outcomes(
  data,
  outcomes,
  exposure,
  covariates = NULL,
  method = c("lm", "glm", "coxph"),
  family = stats::binomial(),
  complete_cases = FALSE,
  p_adjust = "holm",
  show_columns = c("n", "b", "ci", "p"),
  show_intercept = FALSE,
  labels = getOption("spicy.var_labels", FALSE),
  title = NULL,
  ...,
  weights = NULL,
  note_labels = NULL,
  note = NULL,
  note_add = NULL,
  note_source = NULL
)
```

## Arguments

- data:

  A data frame. A survey design is refused with a pointer to the
  design-based route (class `spicy_wrong_regime`). Left out when
  `outcomes` is a list of fitted models.

- outcomes:

  The outcome columns, two at least (tidyselect, e.g.
  `c(bmi, wellbeing_score)` or `starts_with("life_sat")`). The exposure
  is not part of the selection:
  [`everything()`](https://tidyselect.r-lib.org/reference/everything.html)
  and the other helpers skip it, and naming it is an error. For
  `method = "coxph"`, a named list of `Surv()` expressions: see
  [Survival outcomes](#sec-survival-outcomes). Or a named list of fitted
  models: see [Models fitted beforehand](#sec-models-fitted-beforehand).

- exposure:

  The exposure column (unquoted name, tidyselect): numeric, logical, a
  factor or a character column. With fitted models, the name of a term
  of every model, unquoted or as a string.

- covariates:

  Covariate columns entered in every model (tidyselect), or `NULL`
  (default) for unadjusted models. The exposure and the outcomes are not
  part of the selection.

- method:

  The model fitted for every outcome: `"lm"` (default), `"glm"` or
  `"coxph"` (requires the `survival` package, and outcomes given as a
  named list of `Surv()`). Not combined with a list of families. See
  [Which model for which outcome](#sec-which-model-for-which-outcome).

- family:

  The family of the glm: one family for every outcome (default
  [`binomial()`](https://rdrr.io/r/stats/family.html), used when
  `method = "glm"`; typing a family alone selects
  [`glm()`](https://rdrr.io/r/stats/glm.html)), or a named list giving a
  family to some outcomes, the others fitted by
  [`lm()`](https://rdrr.io/r/stats/lm.html). See [Which model for which
  outcome](#sec-which-model-for-which-outcome).

- complete_cases:

  Logical, default `FALSE`. `TRUE` fits every model on the rows complete
  on all the outcomes, the exposure and the covariates. See [Sample
  sizes](#sec-sample-sizes).

- p_adjust:

  The adjustment of the p-values for multiple testing, across the
  exposure rows of all the models: `"holm"` (default), `"none"`, or any
  other method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). See
  [Multiplicity](#sec-multiplicity).

- show_columns:

  Passed to
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).
  Default `c("n", "b", "ci", "p")`; `"n"` is the sample size of each
  model. `"r2"` and `"adj_r2"` give each outcome's own model R-squared
  (linear models), next to its n. The AME columns and `"none"` are
  refused.

- show_intercept:

  Display the `(Intercept)` row of each model? Default `FALSE`. See
  [Intercepts](#sec-intercepts).

- labels:

  How the variables are named: an outcome in its row or at the head of
  its block, the exposure in the title and on its rows, a covariate in
  the note. The four forms of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `FALSE` (the column names), `TRUE` (each column's `label` attribute
  when it has one), a named character vector, or
  [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md).
  The names are the columns and the coefficient names (`"sexMale"` names
  the row of one level, in every block). The default reads
  `options(spicy.var_labels)`.

- title:

  Table title; `NULL` (default) names the model when every outcome has
  the same (`"Linear regression of each outcome on <exposure>"`,
  `"Logistic regression of each outcome on <exposure>"`,
  `"Cox proportional hazards regression of each outcome on <exposure>"`),
  else `"Regression of each outcome on <exposure>"`.

- ...:

  Passed to
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  (`exponentiate`, `vcov`, `cluster`, `ci_level`, `digits`, `output`,
  ...), each by its full name: an unknown or abbreviated name is an
  error. `nested`, `layout`, `keep`, `drop`, `order`,
  `factor_layout = "flat"`, `fit_stats_layout = "note"`, `add_rows`,
  `model_labels`, `outcome_labels` and `standardized` do not apply to a
  table of outcomes and are refused. `df` sets the distribution of the
  tests of every model; `df = "residual"` takes the residual df of each
  fit. `cluster` must be a single vector with one value per row of
  `data`; it is aligned to each model's own estimation sample. With a
  list of fitted models, it is a formula or a column name, read in each
  model's data.

- weights:

  Optional weights: one numeric column of `data`, unquoted, as a string,
  or as a string held in an object (`weights = w`, `weights = "w"`,
  `weights = all_of(wcol)`), given to every model. The column is not
  part of the `outcomes`, `exposure` or `covariates`. A vector that is
  no column of `data` is an error: add it to `data` first, since each
  model's call names the column. See [Weights](#sec-weights).

- note_labels:

  A named character vector giving the exposure (in the title), the
  covariates, the weights and the clusters (in the note) a label of
  their own. The outcomes are named in the rows and take none.

- note:

  The note under the table. `NULL` (the default) builds it: the general
  note, one paragraph opened by the lead-in of the style ("Note." by
  default, none under the `jama` and `lancet` themes; see
  [`note_label`](https://amaltawfik.github.io/spicy/reference/spicy_style.html#par-note_label)
  in
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)),
  then, in a
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  with `stars`, the legend of the stars on a line of its own. A single
  string replaces the general note, the sentences the table writes about
  its data included. It is printed as typed, line breaks (`"\n"`)
  included, after the lead-in of the style, which a string opening with
  a lead-in of its own does not repeat
  (`note = "Note. Data weighted."`), and the legend of the stars stays
  below it. `""` keeps that legend alone, and no note at all without
  stars. `FALSE` removes the note from every output, the legend
  included.

  A string in [`I()`](https://rdrr.io/r/base/AsIs.html) is markup of the
  output, passed to it unescaped: Typst for a tinytable rendered in
  Typst, LaTeX in LaTeX, HTML in HTML, markdown for gt and in the
  markdown of tinytable (`note = I("Weighted data.#super[a]")`). The
  lead-in is still the style's. The console, the data frames,
  `attr(x, "note")`, Excel, the clipboard, flextable and Word have no
  markup and print it as typed. `note_add` and `note_source` accept
  [`I()`](https://rdrr.io/r/base/AsIs.html) the same way, for their own
  sentences only: the rest of the note is escaped as usual.

- note_add:

  Sentences to add to the note: a character vector of one or more
  strings, each printed as typed (no period is added) and joined to the
  note by a space. They follow the sentences the table writes and stand
  before the definitions of the abbreviations, in every output and in
  `attr(x, "note")`. Where the style sets the abbreviations on a line of
  their own, they close the general note. With a string in `note`, they
  follow it, so a wrapper can add a house sentence to every table while
  one table replaces its note. An `NA` or an empty string is an error,
  and so is `note_add` with `note = FALSE`, which leaves no note to add
  to. The source of the data goes in `note_source`.

- note_source:

  The source of the data, or the credit line of a table taken from
  another work: a character vector of one or more strings, each printed
  as typed (`"Source: Swiss Health Survey 2022."`), with no word added
  before it and no period after it. It closes the general note, after
  the definitions of the abbreviations and before the legend of the
  stars, in every output and in `attr(x, "note")`. With a string in
  `note`, it follows that string and the sentences of `note_add`.
  `spicy_style(source_place = "last")` sets it on a line of its own
  instead, the last of the note. An `NA` or an empty string is an error,
  and so is `note_source` with `note = FALSE`.

## Value

See
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
(same output contract). The first column is headed "Outcome". `tidy()`
and `output = "long"` give one row per outcome and coefficient of the
exposure, named as R names the coefficient, with the outcome in the
`outcome` column and whether the estimate is exponentiated in
`exponentiated`. `glance()` gives one row per outcome, the fit
statistics of its model.

## Models fitted beforehand

`outcomes` also takes a named list of fitted models, one per outcome,
with `data` left out:
`table_regression_outcomes(outcomes = list(Death = m1, "Systolic BP" = m2), exposure = treatment)`.
The names label the rows. The models may mix classes (a linear model, a
logistic model, a Cox model, a mixed model, a survey-weighted model) and
be fitted on different data or subsets: the `n` column gives each
model's own. Each row is the exposure row of the
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
of its model, with the p-values adjusted across the outcomes.

`exposure` names a term of every model, a main effect entered as it is,
coded alike (the same levels and reference level): a model without it,
or with it transformed or in an interaction, is an error that names the
model. The other terms of each model are its covariates, named in the
note; models adjusted differently each say what they are adjusted for.
The note names the weights of each model, and a `cluster` formula
(`cluster = ~site`) is read in each model's data. `covariates`,
`method`, `family`, `weights` and `complete_cases` are refused, as each
model already carries them, and so are a model that gives the exposure
one row per level of its outcome (a multinomial model), random-effect
rows (`show_re = TRUE`) and Bayesian models beside frequentist ones. A
Bayesian table leaves out the p-value column by default.

## Which model for which outcome

The function does not guess a model from the type of an outcome: it fits
what `method` and `family` say.

|  |  |
|----|----|
| You type | Models |
| neither `method` nor `family` | every outcome by [`lm()`](https://rdrr.io/r/stats/lm.html) |
| `method = "glm"` | every outcome by [`glm()`](https://rdrr.io/r/stats/glm.html), `family = binomial()` |
| `family = poisson()` (one family) | every outcome by [`glm()`](https://rdrr.io/r/stats/glm.html) with that family |
| `family = list(smoking = binomial(), visits = poisson())` | the named outcomes by [`glm()`](https://rdrr.io/r/stats/glm.html), the others by [`lm()`](https://rdrr.io/r/stats/lm.html) |
| a list and `method` | an error: the list already says which outcomes are glm |
| `method = "coxph"`, `outcomes` a named list of `Surv()` | every outcome by `coxph()` |

A family is given in any form
[`stats::glm()`](https://rdrr.io/r/stats/glm.html) takes: the object,
its name or its constructor, in a list as alone. A name of the list that
is not an outcome is an error, and so is
[`gaussian()`](https://rdrr.io/r/stats/family.html) with the identity
link (leave that outcome out of the list: it is then fitted by
[`lm()`](https://rdrr.io/r/stats/lm.html)). A two-level outcome (a
factor, a logical, or 0/1) fitted by
[`lm()`](https://rdrr.io/r/stats/lm.html) is a linear probability model
of its second level, and a warning says so unless `method = "lm"` was
typed.

## Survival outcomes

With `method = "coxph"`, `outcomes` is a named list of `Surv()`
expressions, read as written and evaluated in `data` by each model:
`outcomes = list(Death = Surv(time, status), Relapse = Surv(rtime, rstatus))`.
The name of each element labels its rows, and each name is required,
once. Inside a function, build the list with
[`rlang::exprs()`](https://rlang.r-lib.org/reference/defusing-advanced.html)
and inject it: `outcomes = !!outs`. An element is checked as in the Cox
screen of
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md):
it must be a `Surv()` call that reads a column of `data`, and `family`
is refused. `n` is the number of rows each model uses: its subjects, or
its intervals for a `Surv(start, stop, event)` outcome, never a sum of
weights. An outcome without an event in those rows is an error, as is a
name of the list that is also the exposure or a covariate. `"n_events"`
adds the events per level of a factor exposure, and the RMST and
risk-difference columns work with a numeric `tau` or `at_time`, as in
the Cox screen. The Cox model gives hazard ratios with
`exponentiate = TRUE`.

## Scales

`exponentiate = TRUE` exponentiates the blocks of the glm with a log or
logit link (odds ratios, rate ratios) and leaves the linear models on
their scale. When every block has the same measure, the column is headed
by it ("B", "OR", "IRR"). When the measures differ, the column is headed
"Estimate" and each outcome names its own ("smoking (OR)", "bmi (B)");
the note says which models are exponentiated. `tidy()` and
`output = "long"` say it row by row in their `exponentiated` column.
`exponentiate` also takes one value per outcome, in the order of
`outcomes` or named after them:
`exponentiate = c(bmi = FALSE, smoking = TRUE)`. The `"t"` column is
refused when linear models and glm mix: it would hold a t for some rows
and a z for others.

## Sample sizes

By default each model is fit on its **own complete cases** (its outcome,
the exposure and the covariates), so n can vary across outcomes. The `n`
column shows each model's n on the row of its outcome, or on the header
of its block (the line that names the outcome) when the outcome has
several rows, and the note gives the range whenever the sample sizes
differ. The R-squared columns are placed the same way. Pass
`complete_cases = TRUE` to fit every model on the rows complete on all
the outcomes, the exposure and the covariates; the note then gives that
common N.

## Weights

`weights` names a numeric column of `data`, given to every model as its
`weights` argument, and the note names it ("Weights: w."). Each fitting
function reads the weights its own way:

- [`lm()`](https://rdrr.io/r/stats/lm.html) fits weighted least squares
  and reads them as precision weights: a row of weight 2 has half the
  residual variance.

- [`glm()`](https://rdrr.io/r/stats/glm.html) reads them as prior
  weights: the number of trials of a binomial outcome given as a
  proportion, otherwise frequency weights in the likelihood.

- `coxph()` reads integer weights as frequencies, and gives a robust
  (sandwich) variance as soon as one weight is not an integer.

None of these standard errors accounts for a sampling design. For survey
data, fit each model on the design
([`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html))
and pass the models to
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the `_svy` tables, such as
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
describe a design.

`n`, and the events and totals of `"n_events"`, count the rows a model
uses, never the sum of the weights. A missing weight takes its row out
of the models, and out of the common sample under
`complete_cases = TRUE`. A row of zero weight stays in the fit of
[`lm()`](https://rdrr.io/r/stats/lm.html) and
[`glm()`](https://rdrr.io/r/stats/glm.html) but is not counted in `n`,
as [`stats::nobs()`](https://rdrr.io/r/stats/nobs.html) does, nor in the
common N of the note. Under `method = "coxph"` a weight of 0 is an error
before any model is fitted, since `coxph()` refuses it: drop those rows
from `data` or give them a positive weight. A negative or infinite
weight is an error.

## Multiplicity

The p-values are adjusted by default (`p_adjust = "holm"`), across the
exposure rows of every model taken as one family: k tests for a numeric
exposure and k outcomes, k x (L - 1) for a factor of L levels. The
covariates and the intercepts are not part of the family. The note
counts the outcomes and the tests. `p_adjust = "none"` gives the
unadjusted p-values, and any method of
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) is
accepted. A term-level test (`"partial_f"`, `"partial_chi2"`) counts
once per outcome, in a family of its own.

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
leaves the coefficients of one model unadjusted by default, each testing
its own hypothesis. One exposure tested on several outcomes is the other
case its help names, the design with several endpoints, where the
adjustment is the convention: see [Multiple-comparison
adjustment](https://amaltawfik.github.io/spicy/reference/table_regression.html#sec-multiple-comparison-adjustment)
there.

## Intercepts

Hidden by default: each model has its own intercept, which says nothing
about the exposure. `show_intercept = TRUE` shows them, and the table
then gives each outcome a block of rows, headed by the outcome, opening
with its model's `(Intercept)` row.

## Refused

`nested`, `layout`, `keep`, `drop`, `order`, `factor_layout = "flat"`,
`fit_stats_layout = "note"`, `add_rows`, `model_labels`,
`outcome_labels`, `standardized`, the AME columns,
`show_columns = "none"` and a survey design are refused, each with what
to do instead; so are an exposure that is also an outcome or a
covariate, and a single outcome (use
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)).

## See also

[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
for one outcome and several candidate predictors,
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for models fitted beforehand.

## Examples

``` r
# A numeric exposure: one row per outcome.
table_regression_outcomes(
  sochealth,
  outcomes   = c(wellbeing_score, bmi, life_sat_health),
  exposure   = age,
  covariates = sex
)
#> Linear regression of each outcome on age
#> 
#>  Outcome         │  n     B       95% CI        p   
#> ─────────────────┼──────────────────────────────────
#>  wellbeing_score │ 1200  0.04  [-0.02, 0.10]   .327 
#>  bmi             │ 1188  0.04  [ 0.02, 0.05]  <.001 
#>  life_sat_health │ 1192  0.00  [-0.00, 0.01]   .647 
#> 
#> Note. Linear regression models. One model per outcome, fitted separately. Adjusted for sex. Each model is fit on its own complete cases; n varies by outcome (1188–1200). Std. errors: classical (OLS). P-values adjusted across the 3 outcomes for 3 tests (Holm method). CI = confidence interval.

# A factor exposure: one block of levels per outcome.
table_regression_outcomes(
  sochealth,
  outcomes   = c(wellbeing_score, bmi),
  exposure   = employment_status,
  covariates = c(age, sex),
  labels     = TRUE
)
#> Linear regression of each outcome on Employment status
#> 
#>  Outcome                        │  n      B        95% CI        p   
#> ────────────────────────────────┼────────────────────────────────────
#>  WHO-5 wellbeing index (0-100): │ 1200                               
#>    Employed (ref.)              │         –          –          –    
#>    Student                      │        0.99  [-1.78,  3.75]  1.000 
#>    Unemployed                   │       -3.82  [-6.37, -1.27]   .020 
#>    Inactive                     │        0.14  [-2.83,  3.11]  1.000 
#>  Body mass index:               │ 1188                               
#>    Employed (ref.)              │         –          –          –    
#>    Student                      │       -0.07  [-0.74,  0.59]  1.000 
#>    Unemployed                   │        0.14  [-0.48,  0.75]  1.000 
#>    Inactive                     │        0.16  [-0.55,  0.88]  1.000 
#> 
#> Note. Linear regression models. One model per outcome, fitted separately. Adjusted for Age (years) and Sex. Each model is fit on its own complete cases; n varies by outcome (1188–1200). Std. errors: classical (OLS). P-values adjusted across the 2 outcomes for 6 tests (Holm method). CI = confidence interval.

# A binary outcome in a logistic model, beside two linear ones: its
# odds ratio next to their coefficients.
table_regression_outcomes(
  sochealth,
  outcomes     = c(wellbeing_score, bmi, smoking),
  exposure     = age,
  covariates   = sex,
  family       = list(smoking = binomial()),
  exponentiate = TRUE
)
#> Regression of each outcome on age
#> 
#>  Outcome             │  n    Estimate     95% CI        p   
#> ─────────────────────┼──────────────────────────────────────
#>  wellbeing_score (B) │ 1200      0.04  [-0.02, 0.10]   .327 
#>  bmi (B)             │ 1188      0.04  [ 0.02, 0.05]  <.001 
#>  smoking (OR)        │ 1175      1.01  [ 1.00, 1.01]   .327 
#> 
#> Note. wellbeing_score, bmi: linear regression; smoking: logistic regression. One model per outcome, fitted separately. Adjusted for sex. smoking: coefficients exponentiated and displayed as OR; CI bounds exponentiated. Each model is fit on its own complete cases; n varies by outcome (1175–1200). Std. errors: wellbeing_score, bmi: classical (OLS); smoking: classical (Fisher information). P-values adjusted across the 3 outcomes for 3 tests (Holm method). CI = confidence interval.

# Models fitted beforehand, one per outcome.
fit_bmi <- lm(bmi ~ age + sex, data = sochealth)
fit_smk <- glm(smoking ~ age + sex, family = binomial, data = sochealth)
table_regression_outcomes(
  outcomes     = list(BMI = fit_bmi, Smoking = fit_smk),
  exposure     = age,
  exponentiate = TRUE
)
#> Regression of each outcome on age
#> 
#>  Outcome      │  n    Estimate     95% CI       p   
#> ──────────────┼─────────────────────────────────────
#>  BMI (B)      │ 1188      0.04  [0.02, 0.05]  <.001 
#>  Smoking (OR) │ 1175      1.01  [1.00, 1.01]   .294 
#> 
#> Note. BMI: linear regression; Smoking: logistic regression. One model per outcome, fitted separately. Adjusted for sex. Smoking: coefficients exponentiated and displayed as OR; CI bounds exponentiated. Each model is fit on its own sample; n varies by outcome (1175–1188). Std. errors: BMI: classical (OLS), Smoking: classical (Fisher information). P-values adjusted across the 2 outcomes for 2 tests (Holm method). CI = confidence interval.

# Two survival outcomes, named by the list: hazard ratios.
if (requireNamespace("survival", quietly = TRUE)) {
  table_regression_outcomes(
    survival::mgus2,
    outcomes     = list(Death = Surv(futime, death),
                        Progression = Surv(ptime, pstat)),
    exposure     = sex,
    covariates   = age,
    method       = "coxph",
    exponentiate = TRUE
  )
}
#> Cox proportional hazards regression of each outcome on sex
#> 
#>  Outcome      │  n     HR      95% CI       p   
#> ──────────────┼─────────────────────────────────
#>  Death:       │ 1384                            
#>    F (ref.)   │        –         –         –    
#>    M          │       1.43  [1.26, 1.63]  <.001 
#>  Progression: │ 1384                            
#>    F (ref.)   │        –         –         –    
#>    M          │       0.98  [0.67, 1.41]   .894 
#> 
#> Note. Cox proportional hazards regression models. One model per outcome, fitted separately. Adjusted for age. Coefficients exponentiated and displayed as HR; CI bounds exponentiated. Std. errors: classical (Fisher information). P-values adjusted across the 2 outcomes for 2 tests (Holm method). HR = hazard ratio; CI = confidence interval.
```
