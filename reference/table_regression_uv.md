# Univariable screening table (with optional multivariable merge)

Fits one model per candidate predictor (the *univariable screen*) and
renders them as a single table with one row block per predictor. With
`multivariable = TRUE` (default), the full model containing all
predictors is merged side by side under `"Univariable"` /
`"Multivariable"` column groups, the standard presentation of applied
epidemiology (Batra et al. 2021; the `gtsummary::tbl_uvregression()` +
`tbl_merge()` workflow of Sjoberg et al. 2021).

## Usage

``` r
table_regression_uv(
  data,
  outcome,
  predictors,
  method = c("lm", "glm", "coxph"),
  family = stats::binomial(),
  multivariable = TRUE,
  complete_cases = FALSE,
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
  design-based route (class `spicy_wrong_regime`).

- outcome:

  The outcome column (unquoted name, tidyselect). For
  `method = "coxph"`, a `Surv(time, status)` expression evaluated in
  `data` (the `tbl_uvregression` convention).

- predictors:

  Candidate predictor columns (tidyselect, e.g. `c(age, sex, education)`
  or `where(is.numeric)`). The outcome column(s) are not part of the
  selection:
  [`everything()`](https://tidyselect.r-lib.org/reference/everything.html)
  and the other helpers skip them, and naming one in `predictors`, or
  giving its position, is an error. A name that is not a column of
  `data` is an error (class `spicy_missing_column`).

- method:

  `"lm"` (default), `"glm"`, or `"coxph"` (requires the `survival`
  package; estimates render as HRs with `exponentiate = TRUE`).

- family:

  A [stats::family](https://rdrr.io/r/stats/family.html) for
  `method = "glm"`, in any of the three forms
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html) accepts: a family
  object ([`binomial()`](https://rdrr.io/r/stats/family.html)), its name
  (`"binomial"`), or the bare constructor (`binomial`). Default
  [`binomial()`](https://rdrr.io/r/stats/family.html), so
  `method = "glm"` alone is the logistic screen; supplying `family`
  without `method` selects the glm screen directly (a family can only
  mean that). Refused for `method = "coxph"`, and
  [`gaussian()`](https://rdrr.io/r/stats/family.html) with the identity
  link is refused too: use `method = "lm"` for the linear screen. With
  `method = "lm"`, any non-gaussian `family` is refused the same way
  (use `method = "glm"`), and a supplied
  [`gaussian()`](https://rdrr.io/r/stats/family.html) is ignored with a
  classed warning: the linear screen already fits it.

- multivariable:

  Logical, default `TRUE`: merge the full model (all predictors
  together) as a second column group.

- complete_cases:

  Logical, default `FALSE`. `TRUE` restricts ALL models to the rows
  complete on outcome + every predictor (common-sample comparison); the
  reduction is disclosed in the table note.

- show_columns:

  Passed to
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).
  Default `c("n", "b", "ci", "p")`, the `tbl_uvregression` column set;
  `"n"` is the per-predictor sample size. The multivariable group
  carries no `n` column (its single `n` is a fit-statistics row, as in
  the reference layouts). For binary outcomes, add `"n_events"` for
  outcome event counts as `events/total` per factor level (each column
  group counts on its own estimation sample). For `method = "lm"`, add
  `"r2"` (and/or `"adj_r2"`) for the share of outcome variance each
  predictor explains **on its own**. See [Variance
  explained](#sec-variance-explained) below. For `method = "coxph"`, the
  RMST / risk-difference families (`"rmst"`, `"risk_diff"`, ...) work
  with an explicit numeric `tau` / `at_time` shared by every column:
  each univariable fit runs its own `boot_n`-replicate bootstrap, and
  the multivariable group reports the covariate-adjusted estimand from
  the full fit. `tau = "minmax"` is refused (per-fit horizons would make
  the column incomparable across predictors).

- show_intercept:

  Display the `(Intercept)` rows? Default `FALSE`, the opposite of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)'s
  default, because each univariable fit carries its own nuisance
  intercept. See [Intercepts](#sec-intercepts).

- labels:

  How the variables are named: the outcome in the title, a numeric
  predictor in its row, and a factor in its header. The four forms of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):

  - `labels = FALSE` shows the column names.

  - `labels = TRUE` shows each column's `label` attribute (as set by
    `haven`, `labelled`, or
    [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md))
    when it is present, not `NA`, and not empty, and the column name
    otherwise. Factor levels keep their names.

  - `labels = c(age = "Age (years)", sexMale = "Men")`, a named
    character vector, gives the variables and rows it names these
    labels. Every other variable follows `options(spicy.var_labels)`:
    its name when the option is unset or `FALSE`, its `label` attribute
    when it is `TRUE`.

  - `labels = var_labels(age = "Age in years")` gives the variables and
    rows it names these labels, and every other variable its `label`
    attribute, whatever the option says.
    [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md)
    alone is `labels = TRUE`.

  The names are the outcome and predictor columns and the coefficient
  names (`"sexMale"` names the row of one level), as in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).
  A name that matches nothing warns and is left out. The default reads
  `options(spicy.var_labels)`, and a `TRUE` or `FALSE` typed in the call
  wins over it. Any other value, `NULL` included, is an error. A
  variable label documents the data file; a published table carries the
  wording you set here. `note_labels` gives the outcome a shorter label
  in the title, and the weights column one in the note.

- title:

  Table title; `NULL` (default) builds
  `"Univariable and multivariable <type> regression: <outcome>"`.

- ...:

  Passed to
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  (`exponentiate`, `vcov`, `cluster`, `p_adjust`, `digits`, `output`,
  ...), each by its full name: an unknown or abbreviated name is an
  error. `df` sets the distribution of the tests of every model;
  `df = "residual"` takes the residual df of each fit. `nested` and
  `layout` are not meaningful for a screen and are refused. `cluster`
  must be a single vector with one value per row of `data`; it is
  aligned to each fit's own estimation sample automatically.

- weights:

  Optional weights: one numeric column of `data`, unquoted, as a string,
  or as a string held in an object (`weights = w`, `weights = "w"`,
  `weights = all_of(wcol)`), given to every model. The column is not
  part of the `predictors` selection. A vector that is no column of
  `data` is an error: add it to `data` first, since each model's call
  names the column. See [Weights](#sec-weights).

- note_labels:

  The label a variable takes where the table names it in a sentence, in
  the title and in the notes, in place of the one `labels` gives it: a
  named character vector, `note_labels = c(sex = "sex at birth")`, or a
  [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md)
  object, which reads as one. `labels` can then name a row with a whole
  question while the note says "Missing values removed: 2 for sex at
  birth.". The rows, the column headers and the spanners keep the labels
  of `labels`, and so do the title and the notes for a variable
  `note_labels` does not name. A name that matches no column warns and
  is left out, as in `labels`, and `NULL` (the default) renames nothing.
  A note label that another variable of the table shows is an error
  (class `spicy_label_collision`): choose another one, or relabel the
  other variable.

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
(same output contract).

## Sample sizes

By default each univariable model is fit on its **own complete cases**,
so n varies across predictors. That is what the `n` column discloses
(shown on the predictor's row, or once on the header row of a factor),
and a table note states it whenever the sample sizes differ. The
multivariable model is fit on the complete cases of **all** its
variables (its `n` appears in the fit-statistics rows). Pass
`complete_cases = TRUE` to restrict every model (univariable and
multivariable) to the common complete-case sample.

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

- [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) reads integer
  weights as frequencies, and gives a robust (sandwich) variance as soon
  as one weight is not an integer.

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
before any model is fitted, since
[`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) refuses it:
drop those rows from `data` or give them a positive weight. A negative
or infinite weight is an error.

## Variance explained

`show_columns = c("n", "b", "ci", "p", "r2")` adds an \\R^2\\ column to
the screen (`method = "lm"`): each predictor block reports its **own**
model's \\R^2\\, on the row that carries `n`. It answers what a
coefficient and its interval cannot (how much of the outcome the
predictor accounts for) and often shows that a firmly established
association still explains a small share of the variance. Add `"adj_r2"`
for the adjusted form. On the multivariable side the \\R^2\\ is one
number for the whole model, so it stays in the fit-statistics rows
(where it is shown by default) instead of being repeated down a column.
Not available for `method = "glm"` or `"coxph"`: outside least squares
only competing pseudo-\\R^2\\ measures exist, and spicy asks you to name
the one you want (`show_fit_stats = "pseudo_r2_mcfadden"`).

## Multiplicity

`p_adjust` (passed through to
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md))
treats the whole univariable screen as ONE family (all screened
coefficients together); the multivariable model is its own family, as in
any multi-model table.

## Why the default screen is linear

The default `method = "lm"` fits the linear screen: R's canonical model
and, when the outcome is continuous, the estimand with the most direct
reading. If the outcome looks binary under this default, the screen
proceeds as a linear probability model and says so in a classed warning:
LPM coefficients are probability differences, comparable across models
and samples in a way that odds ratios are not (Mood, 2010), but the
model's built-in heteroskedasticity calls for `vcov = "HC3"`. A
two-level factor (or logical) outcome is coded 0/1 on its second level
(the glm convention) and the warning names the modeled probability; an
outcome with more observed levels is refused (a multinomial outcome has
no linear screen). The classical epidemiological screen is one argument
away: `method = "glm"` (with the default `family = binomial()`) gives
the logistic screen, and supplying any `family` selects the glm screen
directly.

## Intercepts

Hidden by default on both sides (each univariable fit has its own
nuisance intercept), matching `gtsummary::tbl_regression()`'s
`intercept = FALSE` default. Pass `show_intercept = TRUE` to display
them: each univariable block then opens with its own fit's `(Intercept)`
row, and the multivariable model shows its intercept as in any
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
table.

## References

Batra, N. et al. (Eds.) (2021). *The Epidemiologist R Handbook*,
Univariate and multivariable regression.
<https://epirhandbook.com/en/new_pages/regression.html>

Mood, C. (2010). Logistic regression: Why we cannot do what we think we
can do, and what we can do about it. *European Sociological Review*,
26(1), 67-82.
[doi:10.1093/esr/jcp006](https://doi.org/10.1093/esr/jcp006)

Sjoberg, D.D., Whiting, K., Curry, M., Lavery, J.A., & Larmarange, J.
(2021). Reproducible summary tables with the gtsummary package. *The R
Journal*, 13(1), 570-580.

## Examples

``` r
# \donttest{
table_regression_uv(
  sochealth,
  outcome    = smoking,
  predictors = c(age, sex, education),
  family     = binomial(),
  exponentiate = TRUE
)
#> Ordered factor(s) detected. Polynomial contrasts (the R default for `ordered()`) decompose the factor into orthogonal trend components: `.L` = linear, `.Q` = quadratic, `.C` = cubic, `^k` = degree k. Coefficients are trends across the ordered levels, NOT per-level effects against a reference.
#> ℹ To display per-level (treatment) effects, refit with `factor(x, ordered = FALSE)` or set `options(contrasts = c("contr.treatment", "contr.treatment"))`.
#> This message is displayed once per session.
#> Univariable and multivariable logistic regression: smoking
#> 
#>                              Univariable           
#>                    ─────────────────────────────── 
#>  Variable        │  n     OR      95% CI       p   
#> ─────────────────┼─────────────────────────────────
#>  age             │ 1175  1.01  [1.00, 1.01]   .292 
#>  sex:            │ 1175                            
#>    Female (ref.) │        –         –         –    
#>    Male          │       0.95  [0.72, 1.26]   .713 
#>  education:      │ 1175                            
#>    .L            │       0.53  [0.40, 0.70]  <.001 
#>    .Q            │       1.03  [0.81, 1.29]   .832 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │                                 
#>  R² (Tjur)       │                                 
#>  R² (McFadden)   │                                 
#>  AIC             │                                 
#> 
#>                           Multivariable         
#>                    ──────────────────────────── 
#>  Variable        │   OR        95% CI       p   
#> ─────────────────┼──────────────────────────────
#>  age             │    1.01  [1.00, 1.02]   .214 
#>  sex:            │                              
#>    Female (ref.) │     –         –         –    
#>    Male          │    0.96  [0.73, 1.28]   .800 
#>  education:      │                              
#>    .L            │    0.53  [0.40, 0.69]  <.001 
#>    .Q            │    1.02  [0.81, 1.29]   .852 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1175                         
#>  R² (Tjur)       │    0.02                      
#>  R² (McFadden)   │    0.02                      
#>  AIC             │ 1200.9                       
#> 
#> Note. Logistic regression models. Coefficients exponentiated and displayed as OR; CI bounds exponentiated. Multivariable: rows with missing values removed: 25. Std. errors: classical (Fisher information). Ordered factor education: polynomial trends (.L = linear, .Q = quadratic). CI = confidence interval; AIC = Akaike information criterion.

# Linear screen with the share of variance each predictor
# explains on its own (the multivariable model reports its own
# R-squared in the fit-statistics rows).
table_regression_uv(
  sochealth,
  outcome      = wellbeing_score,
  predictors   = c(age, sex, bmi),
  show_columns = c("n", "b", "ci", "p", "r2")
)
#> Univariable and multivariable linear regression: wellbeing_score
#> 
#>                                  Univariable                
#>                    ──────────────────────────────────────── 
#>  Variable        │  n      B        95% CI        p     R²  
#> ─────────────────┼──────────────────────────────────────────
#>  age             │ 1200   0.04  [-0.02,  0.10]   .177  0.00 
#>  sex:            │ 1200                                0.02 
#>    Female (ref.) │         –          –          –          
#>    Male          │        3.89  [ 2.13,  5.64]  <.001       
#>  bmi             │ 1188  -0.60  [-0.83, -0.36]  <.001  0.02 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │                                          
#>  R²              │                                          
#>  Adj. R²         │                                          
#> 
#>                            Multivariable          
#>                    ────────────────────────────── 
#>  Variable        │    B         95% CI        p   
#> ─────────────────┼────────────────────────────────
#>  age             │    0.07  [ 0.01,  0.13]   .023 
#>  sex:            │                                
#>    Female (ref.) │     –          –          –    
#>    Male          │    4.27  [ 2.52,  6.02]  <.001 
#>  bmi             │   -0.67  [-0.91, -0.44]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1188                           
#>  R²              │    0.04                        
#>  Adj. R²         │    0.04                        
#> 
#> Note. Linear regression models. Each univariable model is fit on its own complete cases; n varies by predictor (1188–1200). Multivariable: rows with missing values removed: 12. Std. errors: classical (OLS). CI = confidence interval.
# }
```
