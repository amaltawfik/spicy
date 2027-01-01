# Mixed-effects regression tables

``` r

library(spicy)
library(lmerTest)   # masks lme4::lmer() with the Satterthwaite-aware version
```

This article covers **mixed-effects (multilevel) regression**: models
for data with a grouping structure, such as repeated measurements nested
in subjects or respondents nested in regions. The companion article
[*Publication-ready regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression.md)
covers the shared mechanics (`vcov`, `ci_level`, output formats,
multi-model layouts, broom integration; the class-by-class map is
[*Supported
models*](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.md));
here we focus on what is *specific* to mixed fits, above all how the
**random effects** are reported.

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
supports these mixed engines:

- **[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html)**: linear
  mixed models. Load **`lmerTest`** before fitting to get Satterthwaite
  degrees of freedom; plain `lme4` fits fall back to a large-sample
  Wald-z (the footer says which you got). `vcov = "kenward-roger"` gives
  either fit the Kenward-Roger standard errors and degrees of freedom.
- **[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)**:
  generalized linear mixed models (Wald-z).
- **[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)**:
  a wider family space, plus zero-inflation and dispersion components.
- **[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html)**: the
  classical engine (containment-df t-tests).

An ordered outcome takes a cumulative-link mixed model:
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html), or
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
with `family = glmmTMB::ordinal()`. Both render the same *Random
effects* block below their thresholds (see [*Ordinal regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.md)),
with the model-based variance only: `vcov = "CR0"` or `"CR1"` and the
average marginal effects are refused for both.

The Bayesian mixed engines
([`stan_lmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html)
/
[`stan_glmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html),
`brm()` with grouping terms) render the same *Random effects* block from
their posterior draws (see [*Bayesian regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-bayesian.md)).

Two datasets carry the main narrative. The table anatomy is shown on
[`lme4::sleepstudy`](https://rdrr.io/pkg/lme4/man/sleepstudy.html):
reaction times of 18 subjects measured on 10 consecutive days of a
sleep-restriction study, the canonical case for a random intercept and
slope. The model-*building* sequence, from a naive OLS to cross-level
interactions, then runs on the High School & Beyond data of the
multilevel textbooks (7,185 pupils in 160 schools; the data ship with
`nlme`, but the models are
[`lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html) fits).

## The mixed model in one paragraph

A mixed model splits the coefficients in two. **Fixed effects** are the
population-level slopes you would report from any regression. **Random
effects** let selected coefficients vary across groups:
`(Days | Subject)` gives every subject their own intercept and their own
`Days` slope, drawn from a common distribution. What the model
*estimates* for the random part is not 18 pairs of coefficients but the
**variance components** of that distribution: how much subjects differ
at baseline, how much their slopes differ, and how the two go together.
A regression table therefore needs two kinds of rows, and that is
exactly what
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
prints.

## Basic table

``` r

fit <- lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
table_regression(fit)
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      SE        95% CI         p   
#> ─────────────────────────────────┼────────────────────────────────────────
#>  (Intercept)                     │  251.41  6.82  [237.01, 265.80]  <.001 
#>  Days                            │   10.47  1.55  [  7.21,  13.73]  <.001 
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
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Reading the table, top to bottom:

- **Fixed effects** first, as in any regression table. With `lmerTest`
  loaded, inference is a **t-test with Satterthwaite degrees of
  freedom**, the `lmerTest` default (Kuznetsova et al. 2017), offered by
  SAS PROC MIXED as `DDFM=SATTERTHWAITE`, and the method the
  small-sample comparison of Luke (2017) recommends when groups are few.
  The footer says so.
- The **`Random effects:`** block reports the variance components as
  rows, each with its own SE and CI: the between-subject SD of the
  intercept and of the `Days` slope (`σ`), their correlation (`ρ`), and
  the residual SD. The SD scale is the default because each SD is on the
  same scale as the coefficient it modifies (Gelman & Hill 2007): ms for
  the intercept, ms per day for the `Days` slope. Sleep deprivation adds
  about 10.5 ms per day on average (fixed `Days`), while individual
  slopes spread around that mean with an SD of about 5.9 ms per day.
- The p column of the random-effect rows shows a **dash, by design**
  (see the [next
  section](#why-the-variance-components-carry-no-p-value)).
- Below the rule: `n` (observations), **`Groups (Subject)`** (groups),
  and the **Nakagawa marginal / conditional R²**, the variance explained
  by the fixed effects alone versus fixed and random together (Nakagawa
  & Schielzeth 2013). The gap between the two (0.28 vs 0.80 here) is
  itself a summary of how much the grouping structure matters. AIC and
  BIC complete the block. Read them under the REML/ML rule explained in
  the model-building sequence below.
- The footer closes with the **likelihood-ratio test of the whole random
  part** against the same model without random effects, referred to a
  **chi-bar-squared** mixture distribution.

## Why the variance components carry no p-value

A variance cannot be negative, so the null hypothesis “this variance
component is zero” sits **on the boundary** of the parameter space.
There, the sampling distribution of a variance estimate is skewed and
truncated at zero, so the Wald z has no valid normal reference and its
p-value is unreliable. The likelihood-ratio test misbehaves too:
referred to a plain chi-squared, it is conservative at the boundary
(Self & Liang 1987), which is what motivates the corrected reference
below. Printing a Wald p next to each `σ` would look rigorous and be
meaningless. None of the dedicated mixed-model engines prints one by
default: `lme4`, `nlme`, Stata `mixed`, and MLwiN all decline; SAS PROC
MIXED offers a Wald Z only behind its `COVTEST` option, with documented
cautions.

What *is* valid is a **likelihood-ratio test with a boundary-corrected
reference**: a mixture of chi-squared distributions (chi-bar-squared;
Self & Liang 1987; Stram & Lee 1994), which for a single tested
component is a 50:50 mixture of adjacent degrees of freedom. The footer
reports such a test for the random part as a whole. Across several
parameters jointly the mixture weights depend on the model’s geometry,
so the footer falls back on a pragmatic halved chi-squared; Stata’s
`mixed` approaches the same case from the opposite side, printing the
chi-squared without halving, under the note “LR test is conservative and
provided only for reference” (Stata manual, *\[ME\] mixed*, Example 2).
The per-term tests below each constrain a single component and refer the
statistic to the 50:50 mixture itself. Here chi-bar-squared(3) = 150.04,
p \< .001: the random structure earns its place.

## From OLS to a multilevel model, step by step

The sections above dissect one fitted table. This one walks the
model-building path most multilevel analyses follow, the sequence
codified by Raudenbush & Bryk (2002) and taught across the multilevel
literature (Hox et al. 2018; Snijders & Bosker 2012; Bressoux 2010), on
the data those books made canonical: the High School & Beyond sample of
7,185 pupils in 160 U.S. schools, modeling mathematics achievement from
pupil socio-economic status (SES) and school sector. SES is a
standardized composite of parental education, occupation, and income
(sample SD 0.78, so a one-point difference is a large, roughly 1.3-SD
contrast). Each step adds one ingredient, and one table shows what it
changes.

Two derived predictors do a lot of work below: the school mean of SES,
and the pupil’s SES *centered within the school*. Keeping the two apart
is what lets a multilevel model estimate separate within- and
between-school effects (step 3):

``` r

data("MathAchieve", package = "nlme")
data("MathAchSchool", package = "nlme")
hsb <- merge(MathAchieve[, c("School", "SES", "MathAch")],
             MathAchSchool[, c("School", "Sector")], by = "School")
hsb$School  <- factor(hsb$School)
hsb$meanses <- ave(hsb$SES, hsb$School)   # school mean of SES
hsb$cses    <- hsb$SES - hsb$meanses      # SES centered within school
```

### Step 0: the regression you would have fitted anyway

``` r

ols <- lm(MathAch ~ SES, data = hsb)
table_regression(ols, show_columns = c("b", "se", "p"))
#> Linear regression: MathAch
#> 
#>  Variable    │    B      SE     p   
#> ─────────────┼──────────────────────
#>  (Intercept) │   12.75  0.08  <.001 
#>  SES         │    3.18  0.10  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n           │ 7185                 
#>  R²          │    0.13              
#>  Adj. R²     │    0.13              
#> 
#> Note. Linear regression. Std. errors: classical (OLS).
```

A one-point difference in SES is associated with 3.18 more achievement
points (SE 0.10; the same column returns in the step-2 comparison). The
price is one silent assumption: that 7,185 pupils are 7,185 independent
observations. They are not; pupils share schools, teachers, and
neighborhoods. The next steps make the grouping structure part of the
model.

### Step 1: the empty model

The multilevel analysis starts with a model containing *no predictors at
all*, only a school random intercept. Its job is a single number:

``` r

m_empty <- lmer(MathAch ~ 1 + (1 | School), data = hsb)
table_regression(m_empty)
#> Linear mixed-effects regression: MathAch
#> 
#>  Variable               │    B       SE       95% CI        p   
#> ────────────────────────┼───────────────────────────────────────
#>  (Intercept)            │    12.64  0.24  [12.15, 13.12]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:        │                                       
#>    σ School (Intercept) │     2.93  0.18  [ 2.60,  3.32]   –    
#>    σ (Residual)         │     6.26  0.05  [ 6.15,  6.36]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                      │  7185                                 
#>  Groups (School)        │   160                                 
#>  ICC                    │     0.18                              
#>  R² (marginal)          │     0.00                              
#>  R² (conditional)       │     0.18                              
#>  AIC                    │ 47122.8                               
#>  BIC                    │ 47143.4                               
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 986.12, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The **ICC of 0.18** is nothing but the two σ rows combined: 2.93² /
(2.93² + 6.26²) ≈ 0.18. Eighteen percent of the achievement variance
lies *between* schools: the variance partition that justifies everything
that follows (and matches the number Raudenbush & Bryk report for these
data). With 160 schools, the design sits comfortably above the roughly
50 groups Maas & Hox (2005) find necessary for reliable standard errors
and interval coverage of the variance components. The point estimates
themselves hold up with fewer.

### Step 2: a random intercept, next to the OLS

``` r

m_ri <- lmer(MathAch ~ SES + (1 | School), data = hsb)
table_regression(list(OLS = ols, Multilevel = m_ri),
                 show_columns = c("b", "se", "p"))
#> Regression comparison: MathAch
#> 
#>                                    OLS                Multilevel       
#>                           ─────────────────────  ───────────────────── 
#>  Variable               │    B       SE     p       B       SE     p   
#> ────────────────────────┼──────────────────────────────────────────────
#>  (Intercept)            │    12.75  0.08  <.001     12.66  0.19  <.001 
#>  SES                    │     3.18  0.10  <.001      2.39  0.11  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:        │                                              
#>    σ School (Intercept) │                            2.18  0.15   –    
#>    σ (Residual)         │                            6.09  0.05   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                      │  7185                   7185                 
#>  R²                     │     0.13                    –                
#>  Adj. R²                │     0.13                    –                
#>  Groups (School)        │                          160                 
#>  ICC                    │      –                     0.11              
#>  R² (marginal)          │      –                     0.08              
#>  R² (conditional)       │      –                     0.18              
#>  AIC                    │ 47103.9                46653.2               
#>  BIC                    │ 47124.6                46680.7               
#> 
#> Note. OLS: linear regression; Multilevel: linear mixed-effects regression. Std. errors: OLS: classical (OLS), Multilevel: classical (model-based). Multilevel: p-values: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 458.92, p < .001. ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Reading the two columns against each other, five things change:

- The **intercept SE more than doubles** (0.08 → 0.19). OLS treats 7,185
  pupils as independent evidence about school-shared quantities; the
  multilevel model counts the 160 schools it actually has. The OLS
  precision was borrowed, not earned.
- The **SES coefficient itself moves** (3.18 → 2.39): a raw SES slope
  mixes two sources of information (pupils compared within schools, and
  schools compared with schools), and the multilevel fit reweights them
  toward the within-school comparison. Step 3 separates the two
  outright.
- The **ICC row reads 0.11**, not step 1’s 0.18: it partitions the
  variance that SES leaves unexplained. It is a conditional version of
  the same quantity and does not contradict the first figure.
- The footer’s chi-bar-squared test (458.9 on 1 df) says the school
  effect is not optional.
- **One pair of rows not to read across:** the OLS AIC rests on the full
  ML likelihood, the mixed model’s on the REML likelihood, two different
  objectives without a common scale. The valid whole-model comparison is
  the chi-bar-squared test above; ML-refit information criteria are
  `nested = TRUE`’s job.
- And the **marginal R² (0.08) sits below the OLS R² (0.13)** not
  because the model fits worse, but because the fixed part now carries a
  smaller, within-school-weighted slope while the between-school
  variance moves to the random part, where the Nakagawa denominator
  still counts it.

### Step 3: the contextual split

A pupil’s SES and a school’s SES composition are different variables
with different effects, and entering raw `SES` estimates an
uninterpretable blend of the two. The standard decomposition enters the
within-school part and the school mean separately (Enders & Tofighi
2007; Snijders & Bosker 2012, §4.6):

``` r

m_wb <- lmer(MathAch ~ cses + meanses + (1 | School), data = hsb)
table_regression(m_wb, show_columns = c("b", "se", "p"))
#> Linear mixed-effects regression: MathAch
#> 
#>  Variable               │    B       SE     p   
#> ────────────────────────┼───────────────────────
#>  (Intercept)            │    12.68  0.15  <.001 
#>  cses                   │     2.19  0.11  <.001 
#>  meanses                │     5.87  0.36  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:        │                       
#>    σ School (Intercept) │     1.64  0.12   –    
#>    σ (Residual)         │     6.08  0.05   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                      │  7185                 
#>  Groups (School)        │   160                 
#>  ICC                    │     0.07              
#>  R² (marginal)          │     0.17              
#>  R² (conditional)       │     0.22              
#>  AIC                    │ 46578.6               
#>  BIC                    │ 46613.0               
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 265.12, p < .001. ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Within a school, a one-point difference in SES is associated with 2.19
more points of achievement (`cses`); *between* schools, a one-point
difference in composition is associated with 5.87 (`meanses`), more than
twice the individual effect. The **contextual effect** proper (what
better-off schoolmates add for the *same* pupil, over and above their
own SES) is the difference, 5.87 − 2.19 = 3.68 (Raudenbush & Bryk 2002).
To give it its own inference, refit with raw `SES` in place of `cses`,
an equivalent reparameterization of the same model, and the `meanses`
coefficient *is* the contextual effect: 3.68 (SE 0.38, p \< .001). The
OLS slope of 3.18 in step 0 was a weighted blend of the within and
between effects, answering neither question.

### Step 4: does the SES slope vary across schools?

So far every school shares one SES slope. Freeing it with
`(cses | School)` asks whether SES matters *more in some schools than
others*, and `re_test = "lrt"` attaches a p-value to the answer with a
boundary-corrected likelihood-ratio test: the model is refit without the
varying slope, and the REML deviance difference is referred to the
chi-bar-squared mixture (the mechanics, and which components are
testable at all, are dissected in *Testing individual components*
below):

``` r

m_rs <- lmer(MathAch ~ cses + meanses + (cses | School), data = hsb)
table_regression(m_rs, re_test = "lrt", show_columns = c("b", "p"))
#> Linear mixed-effects regression: MathAch
#> 
#>  Variable                       │    B        p   
#> ────────────────────────────────┼─────────────────
#>  (Intercept)                    │    12.68  <.001 
#>  cses                           │     2.19  <.001 
#>  meanses                        │     5.90  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                │                 
#>    σ School (Intercept)         │     1.64   –    
#>    σ School cses                │     0.83   .003 
#>    ρ School ((Intercept), cses) │    -0.19   –    
#>    σ (Residual)                 │     6.06   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                              │  7185           
#>  Groups (School)                │   160           
#>  R² (marginal)                  │     0.17        
#>  R² (conditional)               │     0.23        
#>  AIC                            │ 46571.7         
#>  BIC                            │ 46619.8         
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 276.05, p < .001. Random-effect p-values: LR test vs the reduced random structure, chi-bar-squared reference. AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The slope SD is 0.83 achievement points around the average slope of
2.19, and its test reads p = .003, solid evidence that the slope
genuinely varies across schools, so the random slope stays. Taking the
school slopes as roughly normal, 95% of them lie within 2.19 ± 1.96 ×
0.83 (about 0.6 to 3.8), the plausible value range of Raudenbush & Bryk
(2002): SES pays off in virtually every school, but six to seven times
more in the steepest than in the flattest. (The full anatomy of this
decision is dissected on `sleepstudy` in *Random intercept or random
slope?* below: what the side-by-side comparison does and does not test,
how the R² pair moves, what happens to the fixed SE.)

### Step 5: why do slopes differ? A cross-level interaction

A varying slope is a question, not an answer: what is it *about a
school* that flattens or steepens its SES gradient? Interacting the
pupil-level slope with a school-level predictor, a **cross-level
interaction**, is the multilevel move that answers it, here with school
sector:

``` r

m_cl <- lmer(MathAch ~ cses * Sector + meanses + (cses | School),
             data = hsb)
table_regression(m_cl, show_columns = c("b", "se", "p"))
#> Linear mixed-effects regression: MathAch
#> 
#>  Variable                       │    B       SE     p   
#> ────────────────────────────────┼───────────────────────
#>  (Intercept)                    │    12.12  0.20  <.001 
#>  cses                           │     2.79  0.16  <.001 
#>  Sector:                        │                       
#>    Public (ref.)                │      –     –     –    
#>    Catholic                     │     1.25  0.31  <.001 
#>  meanses                        │     5.25  0.37  <.001 
#>  cses × Sector:                 │                       
#>    cses × Catholic              │    -1.35  0.23  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                │                       
#>    σ School (Intercept)         │     1.54  0.12   –    
#>    σ School cses                │     0.52  0.22   –    
#>    ρ School ((Intercept), cses) │     0.24  0.28   –    
#>    σ (Residual)                 │     6.06  0.05   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                              │  7185                 
#>  Groups (School)                │   160                 
#>  R² (marginal)                  │     0.18              
#>  R² (conditional)               │     0.23              
#>  AIC                            │ 46532.5               
#>  BIC                            │ 46594.5               
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 221.24, p < .001. AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

In public schools the within-school SES slope is 2.79; in Catholic
schools it is 2.79 − 1.35 = 1.44, half as steep, while their intercept
sits 1.25 points higher (both conditional on school composition, since
`meanses` stays in the model). This is the classic finding of Raudenbush
& Bryk’s own analysis of these data: Catholic schooling weakens the link
between a pupil’s background and achievement. The interaction row’s p
tests the *difference* between the two slopes, not the Catholic slope
itself; 1.44 as printed carries no standard error. Refit with `Sector`
releveled (`relevel(hsb$Sector, "Catholic")`) and it becomes a first-row
coefficient with its own inference (1.44, SE 0.18). Note where the
answer lives: the interaction is a *fixed* effect, carried by its own
row and Satterthwaite p; the slope heterogeneity it accounts for shows
in the σ `cses` row shrinking from 0.83 to 0.52.

**The likelihood rule this sequence obeyed.**
[`lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html) estimates by REML
by default, and a REML likelihood is only comparable between models with
the *same fixed part*, which is why the random-structure decisions above
could read REML deviances and AICs directly (steps 3 and 4: 46,578.6 →
46,571.7). Comparing fixed parts requires ML: `nested = TRUE` performs
that refit for you, as `lme4::anova()` does, and a note under the table
says so. The footer’s `(REML)`/`(ML)` tag on the random-effects test
line always states which likelihood the fitted model, and hence that
test, used.

**Before reporting any of these tables.** The sequence above runs
estimation, testing, and interpretation; every textbook it follows puts
three checks before the reporting step. Confirm that the fit converged
without warnings and was not singular (see [*When the fit is
singular*](#when-the-fit-is-singular) below); inspect the level-1
residuals for pattern (`plot(fit)`); and check that the estimated random
effects look roughly normal, with no lone school driving the variance
([`qqnorm()`](https://rdrr.io/r/stats/qqnorm.html) on `ranef(fit)`). The
table reports what the model claims, not whether the model is adequate
(Snijders & Bosker 2012, ch. 10);
[`performance::check_model()`](https://easystats.github.io/performance/reference/check_model.html)
runs the battery in one call.

## Three levels, and crossed designs

Nothing above is limited to two levels. A third level enters through the
grouping formula, where `(1 | batch/cask)` reads “casks nested in
batches”, and the table gains one variance row and one group count per
level:

``` r

p3 <- lmer(strength ~ 1 + (1 | batch/cask), data = Pastes)
table_regression(p3, show_columns = c("b", "se"))
#> Linear mixed-effects regression: strength
#> 
#>  Variable                   │   B      SE  
#> ────────────────────────────┼──────────────
#>  (Intercept)                │  60.05  0.68 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:            │              
#>    σ cask:batch (Intercept) │   2.90  0.48 
#>    σ batch (Intercept)      │   1.29  0.91 
#>    σ (Residual)             │   0.82  0.11 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                          │  60          
#>  Groups (cask:batch)        │  30          
#>  Groups (batch)             │  10          
#>  R² (marginal)              │   0.00       
#>  R² (conditional)           │   0.94       
#>  AIC                        │ 255.0        
#>  BIC                        │ 263.4        
#> 
#> Note. Linear mixed-effects regression. ICC is not reported: several grouping factors define several ICCs. Std. errors: classical (model-based). Random effects (REML): LR test vs linear regression, χ̄²(2) = 63.19, p < .001. AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Both levels of nesting get their σ row, one `Groups (cask:batch)` /
`Groups (batch)` row counts each level, and the footer’s chi-bar-squared
test covers the random part jointly (2 df here); at n = 60, far below
the size cap, the Wald SE of the variance components is back, and the CI
with it, trimmed from this display by `show_columns`. Random slopes can
sit at any level (`(x | school) + (1 | class)` renders each block under
its grouping factor), and **crossed** (non-nested) structures such as
`(1 | plate) + (1 | sample)` flow through the same machinery: one block
per factor, no extra syntax.

## When the fit is singular

The boundary is not only a testing problem: estimates land *on* it. When
a variance component collapses onto zero, or a random-effect correlation
onto ±1 (`lme4` calls this a **singular fit**), the Wald SE and CI are
meaningless, so
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
omits them and says why in the footer. The same check runs on `glmmTMB`
and [`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) fits, whose
optimizers work on a log scale and therefore land *near* the boundary
rather than exactly on it:

``` r

# (the accompanying console warning is suppressed in this rendering)
set.seed(2026)
d <- data.frame(x = rnorm(120), g = factor(rep(1:12, each = 10)))
d$y <- 2 + 0.5 * d$x + rnorm(120)   # no group effect at all
sfit <- lmer(y ~ x + (1 | g), data = d)
table_regression(sfit)
#> Linear mixed-effects regression: y
#> 
#>  Variable          │   B      SE      95% CI       p   
#> ───────────────────┼───────────────────────────────────
#>  (Intercept)       │   2.15  0.09  [1.98, 2.32]  <.001 
#>  x                 │   0.51  0.09  [0.34, 0.68]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:   │                                   
#>    σ g (Intercept) │   0.00   –         –         –    
#>    σ (Residual)    │   0.96   –         –         –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                 │ 120                               
#>  Groups (g)        │  12                               
#>  ICC               │   0.00                            
#>  R² (marginal)     │   0.23                            
#>  R² (conditional)  │   0.23                            
#>  AIC               │ 342.0                             
#>  BIC               │ 353.1                             
#> 
#> Note. Linear mixed-effects regression. Singular fit: the random-effect structure is at or near the boundary of the parameter space (a variance of 0, or a correlation at its limit); the Wald SE and CI of the variance components are omitted. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 0.00, p = 1.000. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The chi-bar-squared test reads p = 1.000, the boundary case. The
likelihood-ratio statistic is exactly zero, and half of the
chi-bar-squared null distribution is a point mass *at* zero, so the
observed value carries no evidence whatever against the no-group-effect
null (Stata prints `Prob >= chibar2 = 1.0000` in the same situation).
The note states the fact for the table’s reader; the actionable advice
arrives as a console warning when the table is built: simplify the
random structure, or test the component with `re_test = "lrt"`, rather
than report a zero variance with invented uncertainty.

## Testing individual components: `re_test`

When a reviewer asks about one *specific* component (“do you really need
the random slope?”), request an opt-in per-term test. `re_test = "lrt"`
refits the model without each testable component and fills the p column
of its row with the boundary-corrected likelihood-ratio test. The
statistic is the one
[`lmerTest::ranova()`](https://rdrr.io/pkg/lmerTest/man/ranova.html)
computes (a REML deviance difference); `ranova` refers it to a plain χ²,
which is conservative at the boundary, so spicy applies the
chi-bar-squared mixture instead:

``` r

table_regression(fit, re_test = "lrt")
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      SE        95% CI         p   
#> ─────────────────────────────────┼────────────────────────────────────────
#>  (Intercept)                     │  251.41  6.82  [237.01, 265.80]  <.001 
#>  Days                            │   10.47  1.55  [  7.21,  13.73]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                 │                                        
#>    σ Subject (Intercept)         │   24.74  5.84  [ 15.58,  39.28]   –    
#>    σ Subject Days                │    5.92  1.25  [  3.92,   8.95]  <.001 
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
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. Random-effect p-values: LR test vs the reduced random structure, chi-bar-squared reference. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Only the `Days` slope row gains a p-value: following the marginality
rule of
[`lmerTest::ranova()`](https://rdrr.io/pkg/lmerTest/man/ranova.html), an
intercept is tested only when it stands alone on the left of the `|`, as
in `(1 | g)`, and a correlation is not removable on its own. The footer
names the test.

For a model with a **single** variance component (here the
random-intercept-only baseline, which returns in the comparison below),
`re_test = "rlrt"` instead uses the exact restricted likelihood-ratio
test of Crainiceanu & Ruppert (2004), with the null distribution
simulated by
[`RLRsim::exactRLRT()`](https://rdrr.io/pkg/RLRsim/man/exactRLRT.html).
This exact test is preferable in small samples, where the
chi-bar-squared approximation is at its weakest:

``` r

fit_ri <- lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
```

``` r

table_regression(fit_ri, re_test = "rlrt")
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                │    B      SE        95% CI         p   
#> ─────────────────────────┼────────────────────────────────────────
#>  (Intercept)             │  251.41  9.75  [231.23, 271.58]  <.001 
#>  Days                    │   10.47  0.80  [  8.88,  12.06]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                        
#>    σ Subject (Intercept) │   37.12  6.81  [ 25.91,  53.19]  <.001 
#>    σ (Residual)          │   30.99  1.73  [ 27.78,  34.57]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                                   
#>  Groups (Subject)        │   18                                   
#>  ICC                     │    0.59                                
#>  R² (marginal)           │    0.28                                
#>  R² (conditional)        │    0.70                                
#>  AIC                     │ 1794.5                                 
#>  BIC                     │ 1807.2                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 107.20, p < .001. Random-effect p-value: exact restricted LRT (simulated null distribution). CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

## The random-effects block on your terms

Three arguments control the block without touching the estimates.
`re_scale = "variance"` switches the rows from SD (`σ`) to variance
(`σ²`); `re_columns` restricts which quantities the variance-component
rows display (the SE and CI on a variance component are Wald quantities
and are themselves boundary-fragile, so dropping them is a defensible
editorial choice); `show_re = FALSE` removes the block and all
random-effects footer lines, leaving a fixed-effects-only table (the
per-factor `Groups (<factor>)` and R² fit-stat rows remain):

``` r

table_regression(fit, re_scale = "variance", re_columns = "est")
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      SE        95% CI         p   
#> ─────────────────────────────────┼────────────────────────────────────────
#>  (Intercept)                     │  251.41  6.82  [237.01, 265.80]  <.001 
#>  Days                            │   10.47  1.55  [  7.21,  13.73]  <.001 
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
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Where those SEs come from depends on the engine: `lmer` / `glmer` rows
use the numerical Hessian of the deviance in the standard deviations and
correlations (the cells fall back to NA when the fit is singular),
`glmmTMB` rows the covariance of its parameters, and
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) rows its
[`intervals()`](https://rdrr.io/pkg/nlme/man/intervals.html), read from
a covariance matrix that is computed again when that of nlme is
imprecise. Whatever the engine, the Wald interval of a correlation (`ρ`)
is built on atanh ρ and stays inside (−1, 1). Switching `re_scale`
transports SE and CI between the SD and variance scales by the delta
method (`SE(σ) = SE(σ²) / 2σ`), so the displayed values agree with
[`VarCorr()`](https://rdrr.io/pkg/nlme/man/VarCorr.html) on either scale
up to rounding.

Whatever the display,
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) always
carries the full set (estimate, SE, CI) for the variance-component rows:
display and data are decoupled.

## Random intercept or random slope? Models side by side

The HSB sequence above made this decision on real school data with one
`re_test` call; this section dissects its full anatomy on `sleepstudy`,
an example small enough that every quantity can be checked by hand.
Model comparison is where the row layout pays off: the variance
components align across columns like any coefficient, and each model
gets its own footer line.

``` r

table_regression(
  list("Intercept only" = fit_ri, "+ random slope" = fit),
  show_columns = c("b", "se", "p")
)
#> Linear mixed-effects regression comparison: Reaction
#> 
#>                                       Intercept only        + random slope    
#>                                    ────────────────────  ──────────────────── 
#>  Variable                        │    B      SE     p       B      SE     p   
#> ─────────────────────────────────┼────────────────────────────────────────────
#>  (Intercept)                     │  251.41  9.75  <.001   251.41  6.82  <.001 
#>  Days                            │   10.47  0.80  <.001    10.47  1.55  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                 │                                            
#>    σ Subject (Intercept)         │   37.12  6.81   –       24.74  5.84   –    
#>    σ Subject Days                │                          5.92  1.25   –    
#>    ρ Subject ((Intercept), Days) │                          0.07  0.33   –    
#>    σ (Residual)                  │   30.99  1.73   –       25.59  1.51   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                               │  180                   180                 
#>  Groups (Subject)                │   18                    18                 
#>  ICC                             │    0.59                   –                
#>  R² (marginal)                   │    0.28                  0.28              
#>  R² (conditional)                │    0.70                  0.80              
#>  AIC                             │ 1794.5                1755.6               
#>  BIC                             │ 1807.2                1774.8               
#> 
#> Note. Linear mixed-effects regression models. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Intercept only: random effects (REML): LR test vs linear regression, χ̄²(1) = 107.20, p < .001. + random slope: random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

**What is and is not being tested here.** Each footer’s chi-bar-squared
line answers one question only: *does this model need its random part at
all?* (the fit against a plain linear regression). Neither footer
compares the two columns to each other. That comparison (*does the slope
earn its place on top of the intercept?*) is the per-term test of
*Testing individual components* above: `re_test = "lrt"` on the slope
model refits exactly the intercept-only model of column 1 and refers the
REML deviance difference (42.8) to the 50:50 mixture of χ²(1) and χ²(2),
p ≈ 3 × 10⁻¹⁰, the textbook procedure for retaining a random slope
(Snijders & Bosker 2012, §6.2; Stram & Lee 1994). AIC and BIC agree
(1794.5 → 1755.6; 1807.2 → 1774.8). For hierarchies that grow the
*fixed* part instead, `nested = TRUE` adds chi-squared, AIC, and BIC
change rows: an ML-refit test with a plain χ² reference, appropriate
there but conservative for random-structure changes, which is why the
slope decision belongs to `re_test`.

**Reading the two R² rows without over-reading them.** The Nakagawa pair
is descriptive, and each member answers a different question. *Marginal*
R² is the share of variance explained by the fixed effects alone: it
reads 0.28 in both columns (0.280 versus 0.279 before rounding) because
the two models share a fixed part and the balanced design leaves the
numerator identical. The near-equality is a property of this fit, not a
theorem: the random-effect variances enter the denominator of the
marginal R², so it can shift when the random structure changes.
*Conditional* R² adds the random effects: it rises (0.70 → 0.80) because
individual slopes let each subject’s own trajectory absorb variance the
first model left in the residual. The trap: a conditional R² can hardly
go *down* when the random structure grows, so its increase is **not**
evidence that the slope is needed. It measures how much the grouping
structure explains, never whether a component earns its place. Selection
belongs to the boundary-corrected test and the information criteria; the
R² pair then describes the model you selected.

The denominator adds three variances: that of the fixed part, that of
the random part, and one that depends on the family and its link. The
last one is σ² for a Gaussian model. For a binomial model it is that of
the latent distribution: π²/3 for the logit, 1 for the probit, π²/6 for
the cloglog. For a family with a log link (Poisson, negative binomial,
Gamma, Tweedie) it is log(1 + Var(y) / E(y)²), at the mean of the model
without predictors (Nakagawa, Johnson & Schielzeth 2017). With random
slopes, the variance of the random part is its mean over the
observations (Johnson 2014). A random effect with one level per
observation, which models overdispersion, stays out of the numerator of
the conditional R². Some families have no such variance, and their R²
rows are left out: the beta, the beta-binomial, a Gaussian model with a
log link.

**The ICC row is an interpretation, not a test.** For the intercept-only
model it comes straight from the two σ rows above it: ICC = σ²(Subject)
/ (σ²(Subject) + σ²(Residual)) = 37.12² / (37.12² + 30.99²) ≈ 0.59. The
terms are squares because the block displays standard deviations
(`re_scale = "variance"` shows the variances directly). Read it two
equivalent ways: 59% of the variance remaining after the fixed effects
lies *between* subjects rather than within them, the variance partition
coefficient of the multilevel textbooks (Snijders & Bosker 2012, §3.3),
and, equivalently, two observations from the same subject are expected
to correlate at 0.59. It appears only for the intercept-only model: with
a random slope, the correlation between two observations from the same
subject depends on *when* they were taken, so a single ICC no longer
exists and none is printed.

One further detail repays attention: the fixed `Days` SE **nearly
doubles** (0.80 → 1.55). A model without the random slope overstates the
precision of the average slope by ignoring between-subject slope
variation (Schielzeth & Forstmeier 2009). This is the inferential stake
of the decision, visible in the table itself.

Whether to *test* the slope at all is its own debate. The design-driven
position includes every slope the design permits (Barr et al. 2013);
parsimony advocates prune components the data cannot support (Matuschek
et al. 2017); Gelman & Hill (2007) would rather estimate every component
and let partial pooling do the pruning: when a variance is near zero,
the group-level coefficients shrink almost entirely toward the common
one, and the model collapses to the simpler fit on its own. The table
serves all three positions: the components are always displayed with
their uncertainty, and the test stays opt-in.

## Within and between effects: the Mundlak decomposition

A level-1 coefficient from the models above answers a question nobody
asked. Regress well-being on BMI with a random intercept for region, and
the BMI coefficient blends two different associations: how people who
are *heavier than their region’s norm* differ from their neighbors (the
**within** effect), and how regions with a *higher average BMI* differ
from other regions (the **between** effect). Nothing forces those two to
be equal (they need not even share a sign), yet the naive model reports
their variance-weighted blend as if it were one number. Three
literatures rediscovered this independently: multilevel analysis as
*within- and between-group relations* (Snijders & Bosker 2012, §3.6,
whose Figure 3.4, five ascending within-group lines crossed by a steep
descending between-group line, is the picture to keep in mind),
econometrics as the *correlated random effects* device (Mundlak 1978),
and the French school of educational sociology as *l’analyse de
contexte* (Bressoux 2010, ch. 6). Gelman, Hill & Vehtari (2020, §21.4)
state the modern causal reading: including the group means of a level-1
predictor adjusts for group-level unobserved confounders, the very thing
a random intercept alone assumes away.

The construction takes two lines. The group mean, constant within each
region, enters as its own level-2 predictor, and the level-1 variable is
centered on it:

``` r

sh <- as.data.frame(sochealth)
sh$bmi_region <- ave(sh$bmi, sh$region, FUN = function(x) mean(x, na.rm = TRUE))
sh$bmi_within <- sh$bmi - sh$bmi_region

fit_naive <- lmer(
  wellbeing_score ~ bmi + age + (1 | region),
  data = sh
)
fit_wb <- lmer(
  wellbeing_score ~ bmi_within + bmi_region + age + (1 | region),
  data = sh
)
# (the accompanying singular-fit message is suppressed in this
# rendering; the footer below reports it, and the text explains why
# it is expected here)
```

``` r

table_regression(
  list("Naive" = fit_naive, "Within-between" = fit_wb),
  show_columns = c("b", "se", "p")
)
#> Linear mixed-effects regression comparison: wellbeing_score
#> 
#>                                  Naive             Within-between     
#>                           ────────────────────  ───────────────────── 
#>  Variable               │    B      SE     p       B      SE      p   
#> ────────────────────────┼─────────────────────────────────────────────
#>  (Intercept)            │   82.16  3.34  <.001   -65.88  71.46   .357 
#>  bmi                    │   -0.63  0.12  <.001                        
#>  age                    │    0.07  0.03   .030     0.07   0.03   .034 
#>  bmi_within             │                         -0.64   0.12  <.001 
#>  bmi_region             │                          5.08   2.76   .066 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:        │                                             
#>    σ region (Intercept) │    0.37  1.15   –        0.00    –     –    
#>    σ (Residual)         │   15.45  0.32   –       15.43    –     –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                      │ 1188                  1188                  
#>  Groups (region)        │    6                     6                  
#>  ICC                    │    0.00                  0.00               
#>  R² (marginal)          │    0.02                  0.03               
#>  R² (conditional)       │    0.02                  0.03               
#>  AIC                    │ 9890.8                9884.6                
#>  BIC                    │ 9916.2                9915.1                
#> 
#> Note. Linear mixed-effects regression models. Within-between: singular fit: the random-effect structure is at or near the boundary of the parameter space (a variance of 0, or a correlation at its limit); the Wald SE and CI of the variance components are omitted. Rows with missing values removed: 12. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Naive: random effects (REML): LR test vs linear regression, χ̄²(1) = 0.03, p = .431. Within-between: random effects (REML): LR test vs linear regression, χ̄²(1) = 0.00, p = 1.000. ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Reading the table:

- The naive coefficient (−0.63) is the blend. It is numerically close to
  the within effect here only because the within variance dominates; on
  other data the blend can sit anywhere between the two components, or
  outside either’s confidence interval.
- `bmi_within` (−0.64): a person one BMI point above *their own region’s
  average* scores 0.64 points lower on the WHO-5, the individual-level
  association, purged of regional composition.
- `bmi_region` (+5.08): regions whose *average* BMI is one point higher
  score five points *higher* on average, opposite in sign to the within
  effect. This is Snijders & Bosker’s figure in numbers: ascending
  within-lines, descending between-line. Whatever regional circumstance
  raises mean BMI here travels with higher reported well-being; the
  contextual association is not the personal one.
- Its p-value (.066) is honest about the evidence base: a between effect
  is estimated on the number of *groups*, not the number of people. Six
  regions carry it, and 1,188 respondents cannot help (Maas & Hox 2005).
  Treat the example as an illustration of the machinery, not as a
  finding about regions.

**The footer is part of the lesson.** The `Within-between` column’s
chi-bar-squared line reports p = 1.000 and the region variance sits at
the boundary: once `bmi_region` enters, nothing is left for the random
intercept to absorb. That is not a malfunction. Mundlak’s equation
`u_i = γ·x̄_i + a_i` does exactly what it claims, with the group means
soaking up the group-level heterogeneity (see [*When the fit is
singular*](#when-the-fit-is-singular) above for the general reading of
that footer).

**The raw parameterization, and its trap.** Mundlak’s original form
keeps the uncentered predictor and merely adds the mean:

``` r

fit_raw <- lmer(
  wellbeing_score ~ bmi + bmi_region + age + (1 | region),
  data = sh
)
round(fixef(fit_raw)[c("bmi", "bmi_region")], 3)
#>        bmi bmi_region 
#>     -0.643      5.721
```

The two parameterizations are the same model (same fit, same
likelihood), but the coefficients answer different questions. Here `bmi`
(−0.643) *is* the within effect, unchanged; the between effect is
**not** the `bmi_region` coefficient (5.721) but the *sum* −0.643 +
5.721 = 5.077, the value the centered form displays directly. The
`bmi_region` coefficient in the raw form is the *contextual effect*: the
between-minus-within difference, the quantity Bressoux’s tradition names
and tests. Both forms are legitimate; report whichever your
coefficients-as-displayed can be read without arithmetic, which is
usually the centered one.

Two closing notes. Mundlak’s classical result is that the within
coefficient of this specification equals the fixed-effects
(within-group) estimator, the correlated-random-effects bridge that
reconciles the econometric distrust of random effects with the
multilevel tradition (Mundlak 1978). And when the within effect itself
may vary across groups, the specification extends to a random slope on
the *centered* term. This is the “random effects within-between” model
of Bell & Jones (2015), which is this section’s construction plus the
[*Random intercept or random
slope?*](#random-intercept-or-random-slope-models-side-by-side) decision
above applied to `bmi_within`.

## Generalized linear mixed models

[`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) fits render
identically, with two family-driven changes: inference is **Wald-z** (no
Satterthwaite for GLMMs), and `exponentiate = TRUE` is link-gated
exactly as for `glm`, with odds ratios under logit, rate ratios under
log, and a hard error on links whose exponential has no meaning
(probit). The example is
[`lme4::cbpp`](https://rdrr.io/pkg/lme4/man/cbpp.html), herd-level
incidence of a cattle disease across four periods:

``` r

gfit <- glmer(
  cbind(incidence, size - incidence) ~ period + (1 | herd),
  data = cbpp, family = binomial()
)
table_regression(gfit, exponentiate = TRUE)
#> Logistic mixed-effects regression: cbind(incidence, size - incidence)
#> 
#>  Variable             │   OR     SE      95% CI       p   
#> ──────────────────────┼───────────────────────────────────
#>  (Intercept)          │   0.25  0.06  [0.16, 0.39]  <.001 
#>  period:              │                                   
#>    1 (ref.)           │    –     –         –         –    
#>    2                  │   0.37  0.11  [0.20, 0.68]   .001 
#>    3                  │   0.32  0.11  [0.17, 0.61]  <.001 
#>    4                  │   0.21  0.09  [0.09, 0.48]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:      │                                   
#>    σ herd (Intercept) │   0.64  0.18  [0.37, 1.11]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                    │  56                               
#>  Groups (herd)        │  15                               
#>  ICC                  │   0.11                            
#>  R² (marginal)        │   0.09                            
#>  R² (conditional)     │   0.19                            
#>  AIC                  │ 194.1                             
#>  BIC                  │ 204.2                             
#> 
#> Note. Logistic mixed-effects regression. Coefficients exponentiated and displayed as OR; SE on the OR scale (delta method); CI bounds exponentiated (asymmetric). The (Intercept) row estimates the baseline odds. Std. errors: classical (Fisher information). P-values and CIs: normal distribution, large-sample approximation. Random effects (ML): LR test vs logistic regression, χ̄²(1) = 14.01, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The random-effect row is now on the **log-odds scale** (the linear
predictor’s scale), not the outcome scale: σ = 0.64 means a herd one SD
above the average carries about e^0.64 ≈ 1.9 times the baseline *odds*
of infection, so between-herd variation in susceptibility is far from
negligible. Incidence falls across the trial: relative to period 1, the
odds of new infection are 0.37 (period 2), 0.32 (period 3), and 0.21
(period 4). The `(Intercept)` row, the baseline odds of the note, is
conditional like every row above it: the odds of infection in period 1,
0.25, for a herd whose random effect is zero, not the average odds over
herds. The footer’s chi-bar-squared test (14.01 on 1 df, p \< .001)
confirms the herd effect, and the Nakagawa R² pair carries over
unchanged.

The ICC row, 0.11, is the latent-scale ICC σ² / (σ² + π²/3). The formula
describes one Bernoulli trial, and a
[`cbind()`](https://rdrr.io/r/base/cbind.html) row holds several. The
variance of the latent logistic, π²/3, does not depend on the number of
trials (Nakagawa, Johnson & Schielzeth 2017, Table 2), so the ICC and
the two R² are computed on the trials: the table gives the values of the
same model fitted to the 842 expanded 0/1 rows of `cbpp`. The same
adjusted-ICC rule covers the other links (σ²_d = 1 under probit, π²/6
under cloglog) and Poisson log fits, where σ²_d = log(1 + 1/λ) with λ
taken from the null model. For a Bernoulli or a Poisson fit the printed
value matches the adjusted ICC of
[`performance::icc()`](https://easystats.github.io/performance/reference/icc.html)
to 10⁻⁶. The same models fitted by `glmmTMB()` follow the same rule.

## Average marginal effects

An odds ratio answers “by what factor do the odds change”; the question
a substantive reader more often asks is “by how many percentage points
does the probability change”. The `"ame"` / `"ame_se"` / `"ame_ci"` /
`"ame_p"` tokens of `show_columns` work for mixed-effects fits as for
`glm`, always on the **response scale**:

- `glmer` binomial: **probability scale** (percentage points), not
  log-odds;
- `glmer` / `glmmTMB` Poisson: **count scale** (units of the outcome),
  not log-rate;
- Gaussian fits (identity link): for additive terms the AME equals the
  `B` coefficient, so the column is filled but redundant. Under
  interactions or inline transforms it becomes the average total
  derivative and the two differ.

``` r

set.seed(1)
n <- 500
g <- factor(rep(1:25, length.out = n))
x <- rnorm(n)
cat <- factor(sample(c("A", "B", "C"), n, replace = TRUE))
y <- rbinom(n, 1, plogis(0.5 + 0.8 * x + (cat == "B") * 0.3 +
                           (cat == "C") * -0.5 + rnorm(25)[g]))
afit <- lme4::glmer(y ~ x + cat + (1 | g), family = binomial)
table_regression(afit, show_columns = c("b", "se", "p", "ame", "ame_p"))
#> Logistic mixed-effects regression: y
#> 
#>  Variable          │   B      SE     p     AME     p   
#> ───────────────────┼───────────────────────────────────
#>  (Intercept)       │   0.25  0.34   .471               
#>  x                 │   0.85  0.13  <.001   0.14  <.001 
#>  cat:              │                                   
#>    A (ref.)        │    –     –     –       –     –    
#>    B               │   0.46  0.29   .109   0.08   .108 
#>    C               │  -0.30  0.27   .267  -0.05   .268 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:   │                                   
#>    σ g (Intercept) │   1.40  0.27   –                  
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                 │ 500                               
#>  Groups (g)        │  25                               
#>  ICC               │   0.37                            
#>  R² (marginal)     │   0.14                            
#>  R² (conditional)  │   0.46                            
#>  AIC               │ 562.4                             
#>  BIC               │ 583.5                             
#> 
#> Note. Logistic mixed-effects regression. Std. errors: classical (Fisher information). P-values: normal distribution, large-sample approximation. Random effects (ML): LR test vs logistic regression, χ̄²(1) = 84.11, p < .001. AME of a continuous predictor: average slope (dY/dX). AME of a mixed model: averaged over the normal distribution of the random effects (Gauss-Hermite quadrature), with the variance parameters in the delta-method standard errors. AME = average marginal effect; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

For a mixed model with a non-identity link, the AME is by default the
population-averaged effect: each prediction is integrated over the
distribution of the random effects, and the standard errors carry the
uncertainty of the variance parameters. `ame_re = "conditional"` gives
instead the AME with the estimated random effects of each group, and
`ame_re = "zero"` the AME of a typical group, with the random effects at
zero. The note of the table names the quantity. In a linear mixed model
the population-averaged AME is the AME at zero, and with random
intercepts only the three are equal. A `glmmTMB` fit with a
zero-inflation, a hurdle, a truncated or ordered family, or a smooth
keeps the conditional AME (see
[`?table_regression_mixed`](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md)).

Factor predictors are handled level-by-level: AME rows align under the
same factor header (`cat: A (ref.) / B / C`), each level sharing a row
with its `B` coefficient. For a factor level the AME is the average
*discrete* change against the reference, not a derivative.

The AME rows take the variance matrix of the coefficient rows,
model-based by default, the cluster-robust one under a `CR*` `vcov`, and
their reference distribution. Where the coefficients are tested by z, so
is the AME: a `glmer` or `glmmTMB` fit, and an `lmer` fit without
`lmerTest`. Elsewhere the AME is tested by t, on the degrees of freedom
of its own contrast: the Satterthwaite df of `lmerTest` or of a `CR*`
variance, the Kenward-Roger df under `vcov = "kenward-roger"`. An
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) fit takes the
smallest containment df among the coefficients of the terms that contain
the predictor, and the note states that rule. In a linear model without
interactions, the AME of a predictor is its coefficient and has the test
of its B row.

## `glmmTMB`: beyond `lme4`

`glmmTMB` fits reach the same table through the same code path, and
bring two extra components. A zero-inflation (`ziformula =`) or
dispersion (`dispformula =`) component renders as its own labeled block
of rows, with a footer line stating what the component models and on
which scale. Random effects in one of these formulas have a block of
their own, `Random effects, zero-inflation` or
`Random effects, dispersion`. The example uses the `Salamanders` count
data. Sixty percent of these stream surveys count no salamanders, and
the zeros cluster in mined sites (84% zero, against 38% elsewhere): some
are ordinary sampling zeros, others sites that mining has rendered
uninhabitable. The `ziformula` models the probability of that structural
absence separately from abundance where salamanders can occur:

``` r

data("Salamanders", package = "glmmTMB")
zfit <- glmmTMB::glmmTMB(
  count ~ mined + (1 | site),
  ziformula = ~ mined,
  family = poisson(), data = Salamanders
)
table_regression(zfit, exponentiate = TRUE)
#> Zero-inflated Poisson mixed-effects regression: count
#> 
#>  Variable             │   IRR     SE      95% CI       p   
#> ──────────────────────┼────────────────────────────────────
#>  (Intercept)          │    1.09  0.25  [0.69, 1.72]   .706 
#>  mined:               │                                    
#>    yes (ref.)         │     –     –         –         –    
#>    no                 │    3.13  0.77  [1.93, 5.08]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Zero-inflation:      │                                    
#>    (Intercept)        │    3.12  0.73  [1.97, 4.95]  <.001 
#>    mined: yes (ref.)  │     –     –         –         –    
#>    mined: no          │    0.18  0.05  [0.11, 0.29]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:      │                                    
#>    σ site (Intercept) │    0.28  0.10  [0.14, 0.55]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                    │  644                               
#>  Groups (site)        │   23                               
#>  R² (marginal)        │    0.21                            
#>  R² (conditional)     │    0.27                            
#>  AIC                  │ 1908.5                             
#>  BIC                  │ 1930.8                             
#> 
#> Note. Zero-inflated Poisson mixed-effects regression. Coefficients exponentiated and displayed as IRR; SE on the IRR scale (delta method); CI bounds exponentiated (asymmetric). The (Intercept) row estimates the baseline rate. Std. errors: classical (Fisher information). P-values and CIs: normal distribution, large-sample approximation. Random effects (ML): LR test vs zero-inflated Poisson regression, χ̄²(1) = 19.46, p < .001. Zero-inflation component: log-odds of a structural (excess) zero. Coefficients exponentiated and displayed as odds ratios. The (Intercept) row estimates the baseline odds. IRR = incidence rate ratio; CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

Note the per-block exponentiation: the count coefficients become
**IRR**, while the logit zero-inflation coefficients become **odds
ratios of a structural zero**. Read one number from each: relative to
mined streams, unmined ones carry about three times the abundance (IRR
3.13) where salamanders occur at all, and about a fifth of the odds of
structural absence (OR 0.18). Component blocks are covered in depth in
[*Count and two-part regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-counts.md);
opt out with `show_components = FALSE`.

A random-effect term can also have a structured covariance. Left
unstructured, the ten days of `sleepstudy` would have 10 standard
deviations and 45 correlations. A first-order autoregressive structure
has two parameters: a standard deviation common to all the days, and the
correlation ρ between two successive days, days that are *k* apart being
correlated at ρ^(*k*). The table has one row for each, and the note
names the structure:

``` r

daily <- transform(sleepstudy, day = factor(Days))
afit <- glmmTMB::glmmTMB(
  Reaction ~ Days + ar1(0 + day | Subject), data = daily
)
table_regression(afit)
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                │    B      SE         95% CI         p   
#> ─────────────────────────┼─────────────────────────────────────────
#>  (Intercept)             │  253.85  11.07  [232.14, 275.55]  <.001 
#>  Days                    │   10.45   1.50  [  7.52,  13.38]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                         
#>    σ Subject day         │   46.08   5.62  [ 36.29,  58.52]   –    
#>    ρ Subject day (AR(1)) │    0.88   0.04  [  0.73,   0.93]   –    
#>    σ (Residual)          │   15.23   3.19  [ 10.11,  22.95]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                                    
#>  Groups (Subject)        │   18                                    
#>  R² (marginal)           │    0.28                                 
#>  R² (conditional)        │    0.93                                 
#>  AIC                     │ 1753.1                                  
#>  BIC                     │ 1769.0                                  
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (Fisher information). P-values and CIs: normal distribution, large-sample approximation. Random effects (ML): LR test vs linear regression, χ̄²(2) = 157.23, p < .001. Random-effect covariance (Subject day): first-order autoregressive. CI = confidence interval; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The deviations of a subject from the common trend are correlated at 0.88
from one day to the next. The help page
[`?table_regression_mixed`](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md)
lists the rows of the other structures. `lme4` fits `ar1()`, `cs()`, and
[`diag()`](https://rdrr.io/r/base/diag.html) terms too, from version
2.0: their rows are the same, without a standard error, and
`re_ci = "profile"` gives their intervals.

## `nlme::lme`

Beyond legacy code, [`lme()`](https://rdrr.io/pkg/nlme/man/lme.html)
remains the engine of choice when the residuals need structure `lme4`
cannot fit: heteroscedasticity across groups (`weights = varIdent()`) or
serial correlation within them (`correlation = corAR1()`). Such fits
flow through the same layout, and the footer’s boundary-corrected test
refits the null carrying the same residual structure. Its fixed-effect
inference is the **containment-df t-test** native to `nlme`, and the
footer says so:

``` r

lfit <- nlme::lme(Reaction ~ Days, random = ~ 1 | Subject,
                  data = sleepstudy)
table_regression(lfit)
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                │    B      SE        95% CI         p   
#> ─────────────────────────┼────────────────────────────────────────
#>  (Intercept)             │  251.41  9.75  [232.16, 270.65]  <.001 
#>  Days                    │   10.47  0.80  [  8.88,  12.06]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                        
#>    σ Subject (Intercept) │   37.12  6.81  [ 25.91,  53.19]   –    
#>    σ (Residual)          │   30.99  1.73  [ 27.78,  34.57]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                                   
#>  Groups (Subject)        │   18                                   
#>  ICC                     │    0.59                                
#>  R² (marginal)           │    0.28                                
#>  R² (conditional)        │    0.70                                
#>  AIC                     │ 1794.5                                 
#>  BIC                     │ 1807.2                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values and CIs: t distribution with containment df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 107.20, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

## Population-averaged alternatives: GEE

A mixed model answers a **subject-specific** (conditional) question:
what happens to *this* subject’s outcome when their predictor changes,
holding their random effect fixed. Generalized estimating equations
([`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html))
answer the **population-averaged** (marginal) question instead: how does
the *average* outcome in the population differ between groups that
differ in the predictor. This is the natural estimand for policy and
epidemiology. For a linear model the two coincide; on a logit link they
do not: the conditional odds ratio is farther from 1 than the marginal
one, and the gap grows with the between-subject variance. The full GEE
workflow (working-correlation choice via QIC, jackknife variants for few
clusters, event counts, population-averaged marginal effects, and why
spicy’s `vcov` / `cluster` arguments are refused for these fits) is
covered in the dedicated [*GEE regression
tables*](https://amaltawfik.github.io/spicy/articles/table-regression-gee.md)
article; here is the contrast itself, in one table:

``` r

data(respiratory, package = "geepack")
respiratory$outcome <- as.integer(respiratory$outcome)
respiratory$subject <- interaction(respiratory$center, respiratory$id)
# Placebo as the reference level, so the displayed row is the
# active-treatment odds ratio.
respiratory$treat <- relevel(respiratory$treat, ref = "P")

gee_fit  <- geepack::geeglm(
  outcome ~ treat + baseline, id = subject, data = respiratory,
  family = binomial, corstr = "exchangeable"
)
glmm_fit <- lme4::glmer(
  outcome ~ treat + baseline + (1 | subject), data = respiratory,
  family = binomial
)
table_regression(
  list("Population-averaged" = gee_fit, "Subject-specific" = glmm_fit),
  exponentiate = TRUE, show_columns = c("b", "ci", "p")
)
#> Regression comparison: outcome
#> 
#>                                Population-averaged             Subject-specific       
#>                            ────────────────────────────  ──────────────────────────── 
#>  Variable                │   OR       95% CI        p      OR       95% CI        p   
#> ─────────────────────────┼────────────────────────────────────────────────────────────
#>  (Intercept)             │   0.31  [0.17,  0.55]  <.001    0.14  [0.05,  0.34]  <.001 
#>  treat:                  │                                                            
#>    P (ref.)              │    –          –         –        –          –         –    
#>    A                     │   3.48  [1.83,  6.62]  <.001    7.80  [2.74, 22.22]  <.001 
#>  baseline                │   7.31  [3.89, 13.75]  <.001   26.61  [8.38, 84.51]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                                            
#>    σ subject (Intercept) │                                 1.98  [1.43,  2.74]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │ 444                           444                          
#>  Groups (subject)        │ 111                           111                          
#>  ICC                     │    –                            0.54                       
#>  R² (marginal)           │    –                            0.34                       
#>  R² (conditional)        │    –                            0.70                       
#>  AIC                     │    –                          447.7                        
#>  BIC                     │    –                          464.1                        
#>  Max cluster size        │   4                              –                         
#> 
#> Note. Population-averaged: population-averaged logistic regression (GEE); Subject-specific: logistic mixed-effects regression. GEE working correlation: exchangeable (alpha = 0.36). Coefficients exponentiated and displayed as OR; CI bounds exponentiated. The (Intercept) row estimates the baseline odds. Std. errors: Population-averaged: robust sandwich (GEE), clusters by subject; Subject-specific: classical (Fisher information). Subject-specific: p-values and CIs: normal distribution, large-sample approximation. Random effects (ML): LR test vs logistic regression, χ̄²(1) = 58.15, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The active-treatment odds ratio is the same effect asked two ways: the
marginal column compares treated and untreated *populations*; the
conditional column compares each subject with themselves, and is
accordingly farther from 1.

## Cluster-robust and other variance estimators

`lmer` and [`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) fits
honor the cluster-robust family (`"CR0"`–`"CR3"`) through
`clubSandwich`, with Satterthwaite small-sample degrees of freedom
computed from the robust covariance. The footer attributes them
accordingly. Reach for `CR*` when you suspect the random-effects
structure does not fully capture the within-group dependence:

``` r

table_regression(fit_ri, vcov = "CR2", cluster = ~Subject)
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                │    B      SE        95% CI         p   
#> ─────────────────────────┼────────────────────────────────────────
#>  (Intercept)             │  251.41  6.82  [237.01, 265.80]  <.001 
#>  Days                    │   10.47  1.55  [  7.21,  13.73]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                        
#>    σ Subject (Intercept) │   37.12  6.81  [ 25.91,  53.19]   –    
#>    σ (Residual)          │   30.99  1.73  [ 27.78,  34.57]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                                   
#>  Groups (Subject)        │   18                                   
#>  ICC                     │    0.59                                
#>  R² (marginal)           │    0.28                                
#>  R² (conditional)        │    0.70                                
#>  AIC                     │ 1794.5                                 
#>  BIC                     │ 1807.2                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: cluster-robust (CR2), clusters by Subject. P-values and CIs: t distribution with cluster-robust Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 107.20, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

`vcov = "kenward-roger"` gives the Kenward-Roger inference of an `lmer`
fit. The standard errors are corrected for the estimation of the
variance components, and each coefficient is tested on the degrees of
freedom of the same method (Kenward and Roger 1997), computed by
`pbkrtest`. The estimates do not change. Use it with few groups or an
unbalanced design, where the default standard errors are too small. The
fit must be by REML, the default of
[`lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html):

``` r

table_regression(fit_ri, vcov = "kenward-roger")
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                │    B      SE        95% CI         p   
#> ─────────────────────────┼────────────────────────────────────────
#>  (Intercept)             │  251.41  9.75  [231.23, 271.58]  <.001 
#>  Days                    │   10.47  0.80  [  8.88,  12.06]  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:         │                                        
#>    σ Subject (Intercept) │   37.12  6.81  [ 25.91,  53.19]   –    
#>    σ (Residual)          │   30.99  1.73  [ 27.78,  34.57]   –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                       │  180                                   
#>  Groups (Subject)        │   18                                   
#>  ICC                     │    0.59                                
#>  R² (marginal)           │    0.28                                
#>  R² (conditional)        │    0.70                                
#>  AIC                     │ 1794.5                                 
#>  BIC                     │ 1807.2                                 
#> 
#> Note. Linear mixed-effects regression. Std. errors: Kenward-Roger adjusted. P-values and CIs: t distribution with Kenward-Roger df. Random effects (REML): LR test vs linear regression, χ̄²(1) = 107.20, p < .001. CI = confidence interval; ICC = intraclass correlation coefficient; AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

With this variance, `"partial_f"` in `show_columns` and `nested = TRUE`
report the F test of the same method. The computation works on a matrix
with one row per observation, so it slows down on large data with
crossed grouping factors. A fit by maximum likelihood, with prior
weights or with a structured covariance is refused.

`glmmTMB` fits take `"CR0"` from glmmTMB’s own sandwich (glmmTMB \>=
1.1.15), or `"CR1"`, the same scaled by G/(G − 1) for G clusters,
clustered by default on the top-level grouping factor of the random
effects; the conditions under which it holds are listed in [*Supported
models*](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.md).

Requests that have no valid backend are refused with a clear error
rather than silently ignored: `HC*` (a single-level estimator whose
sandwich assumes independent observations, the very dependence the
random effects exist to model; use `CR*` instead), `CR*` on `glmer` (no
`clubSandwich` method), `"CR2"` and `"CR3"` on `glmmTMB` (its sandwich
has one score per cluster, with no residuals and no hat values), and the
resampling estimators.

## Standardized coefficients

Mixed fits support `standardized = "refit"`: the model is refit on
z-scored data (Cohen et al. 2003), for mixed models the only well-posed
approach, since the marginal SD(y) has no unique decomposition across
levels. The β rows inherit the same Satterthwaite reference distribution
as their unstandardized counterparts, so B and β carry one consistent p
per term:

``` r

table_regression(fit, standardized = "refit", show_columns = c("b", "beta", "p"))
#> Linear mixed-effects regression: Reaction
#> 
#>  Variable                        │    B      β      p   
#> ─────────────────────────────────┼──────────────────────
#>  (Intercept)                     │  251.41  0.00  <.001 
#>  Days                            │   10.47  0.54  <.001 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Random effects:                 │                      
#>    σ Subject (Intercept)         │   24.74         –    
#>    σ Subject Days                │    5.92         –    
#>    ρ Subject ((Intercept), Days) │    0.07         –    
#>    σ (Residual)                  │   25.59         –    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n                               │  180                 
#>  Groups (Subject)                │   18                 
#>  R² (marginal)                   │    0.28              
#>  R² (conditional)                │    0.80              
#>  AIC                             │ 1755.6               
#>  BIC                             │ 1774.8               
#> 
#> Note. Linear mixed-effects regression. Std. errors: classical (model-based). P-values: t distribution with Satterthwaite df. Random effects (REML): LR test vs linear regression, χ̄²(3) = 150.04, p < .001. β = standardized coefficient ("refit": outcome and numeric predictors z-scored, factor dummies on 0/1); AIC = Akaike information criterion; BIC = Bayesian information criterion.
```

The algebraic shortcuts (`"posthoc"`, `"basic"`, `"smart"`) are
therefore not defined for mixed models and fall back to `"refit"` with a
warning. Formulas with inline transforms (`log(x)`,
[`poly()`](https://rdrr.io/r/stats/poly.html)) decline the refit and
omit the β rows, with a warning; pre-compute the transformed column in
`data` for an exact refit.

## Output formats

Everything above used the default console output. The same table renders
as a raw data frame, a long broom-style tibble, or (with the
corresponding Suggests package) a rich `gt`, `flextable`, `tinytable`,
Excel, or Word table; the random-effects block carries through to every
format.

``` r

head(table_regression(fit, output = "data.frame"), 8)
#>         variable          label                         level     .row_role            B        SE
#> 1    (Intercept)    (Intercept)                          <NA>          coef 251.40510485 6.8245967
#> 2           Days           Days                          <NA>          coef  10.46728596 1.5457896
#> 3 Random effects Random effects                          <NA> factor_header           NA        NA
#> 4 Random effects Random effects         σ Subject (Intercept)            vc  24.74065799 5.8363107
#> 5 Random effects Random effects                σ Subject Days            vc   5.92213766 1.2480368
#> 6 Random effects Random effects ρ Subject ((Intercept), Days)            vc   0.06555124 0.3250254
#> 7 Random effects Random effects                  σ (Residual)            vc  25.59179572 1.5080091
#> 8           nobs              n                          <NA>      fit_stat 180.00000000        NA
#>     95% CI LL   95% CI UL            p
#> 1 237.0064468 265.8037629 1.171558e-17
#> 2   7.2059547  13.7286173 3.263824e-06
#> 3          NA          NA           NA
#> 4  15.5816399  39.2834233           NA
#> 5   3.9182802   8.9507929           NA
#> 6  -0.5183946   0.6078048           NA
#> 7  22.8004433  28.7248804           NA
#> 8          NA          NA           NA
```

``` r

pkgdown_dark_gt(table_regression(fit, output = "gt"))
```

[TABLE]

In [`broom::tidy()`](https://broom.tidymodels.org) the
variance-component rows are marked `estimate_type = "vc"` and their
terms are prefixed `re::` (correlations carry a `::cor` suffix, after
the name of the parameter for a structured covariance, as in
`re::Subject::day::AR(1)::cor`), so they filter cleanly:

``` r

td <- broom::tidy(table_regression(fit))
td[td$estimate_type == "vc", c("term", "estimate", "std.error", "conf.low", "conf.high")]
#> # A tibble: 4 × 5
#>   term                                estimate std.error conf.low conf.high
#>   <chr>                                  <dbl>     <dbl>    <dbl>     <dbl>
#> 1 re::Subject::(Intercept)             24.7        5.84    15.6      39.3  
#> 2 re::Subject::Days                     5.92       1.25     3.92      8.95 
#> 3 re::Subject::(Intercept), Days::cor   0.0656     0.325   -0.518     0.608
#> 4 re::Residual::                       25.6        1.51    22.8      28.7
```

## Where next

- [*Publication-ready regression
  tables*](https://amaltawfik.github.io/spicy/articles/table-regression.md):
  the shared mechanics (output formats, multi-model layouts, `p_adjust`,
  broom methods).
- [*Count and two-part regression
  tables*](https://amaltawfik.github.io/spicy/articles/table-regression-counts.md):
  zero-inflation and dispersion component blocks in depth.
- [*Bayesian regression
  tables*](https://amaltawfik.github.io/spicy/articles/table-regression-bayesian.md):
  the same *Random effects* block from posterior draws (`stan_glmer`,
  `brm`).
- [*Supported
  models*](https://amaltawfik.github.io/spicy/articles/table-regression-supported-models.md):
  the class-by-class capability map.

## References

- Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013). Random
  effects structure for confirmatory hypothesis testing: Keep it
  maximal. *Journal of Memory and Language*, 68(3), 255–278.
- Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting
  linear mixed-effects models using lme4. *Journal of Statistical
  Software*, 67(1).
- Bell, A., & Jones, K. (2015). Explaining fixed effects: Random effects
  modeling of time-series cross-sectional and panel data. *Political
  Science Research and Methods*, 3(1), 133–153.
- Bressoux, P. (2010). *Modélisation statistique appliquée aux sciences
  sociales* (2nd ed.). De Boeck.
- Cohen, J., Cohen, P., West, S. G., & Aiken, L. S. (2003). *Applied
  Multiple Regression/Correlation Analysis for the Behavioral Sciences*
  (3rd ed.). Lawrence Erlbaum.
- Crainiceanu, C. M., & Ruppert, D. (2004). Likelihood ratio tests in
  linear mixed models with one variance component. *Journal of the Royal
  Statistical Society, Series B*, 66(1), 165–185.
- Enders, C. K., & Tofighi, D. (2007). Centering predictor variables in
  cross-sectional multilevel models: A new look at an old issue.
  *Psychological Methods*, 12(2), 121–138.
- Gelman, A., & Hill, J. (2007). *Data Analysis Using Regression and
  Multilevel/Hierarchical Models*. Cambridge University Press.
- Gelman, A., Hill, J., & Vehtari, A. (2020). *Regression and Other
  Stories*. Cambridge University Press.
- Hox, J. J., Moerbeek, M., & van de Schoot, R. (2018). *Multilevel
  Analysis: Techniques and Applications* (3rd ed.). Routledge.
- Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth’s R²GLMM
  to random slopes models. *Methods in Ecology and Evolution*, 5(9),
  944–946.
- Kenward, M. G., & Roger, J. H. (1997). Small sample inference for
  fixed effects from restricted maximum likelihood. *Biometrics*, 53(3),
  983–997.
- Luke, S. G. (2017). Evaluating significance in linear mixed-effects
  models in R. *Behavior Research Methods*, 49(4), 1494-1502.
- Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017).
  lmerTest package: Tests in linear mixed effects models. *Journal of
  Statistical Software*, 82(13).
- Maas, C. J. M., & Hox, J. J. (2005). Sufficient sample sizes for
  multilevel modeling. *Methodology*, 1(3), 86–92.
- Matuschek, H., Kliegl, R., Vasishth, S., Baayen, H., & Bates, D.
  (2017). Balancing Type I error and power in linear mixed models.
  *Journal of Memory and Language*, 94, 305–315.
- Mundlak, Y. (1978). On the pooling of time series and cross section
  data. *Econometrica*, 46(1), 69–85.
- Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
  obtaining R² from generalized linear mixed-effects models. *Methods in
  Ecology and Evolution*, 4(2), 133–142.
- Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The
  coefficient of determination R² and intra-class correlation
  coefficient from generalized linear mixed-effects models revisited and
  expanded. *Journal of the Royal Society Interface*, 14(134),
  20170213. 
- Raudenbush, S. W., & Bryk, A. S. (2002). *Hierarchical Linear Models:
  Applications and Data Analysis Methods* (2nd ed.). Sage.
- Schielzeth, H., & Forstmeier, W. (2009). Conclusions beyond support:
  overconfident estimates in mixed models. *Behavioral Ecology*, 20(2),
  416–420.
- Self, S. G., & Liang, K.-Y. (1987). Asymptotic properties of maximum
  likelihood estimators and likelihood ratio tests under nonstandard
  conditions. *JASA*, 82(398), 605–610.
- Snijders, T. A. B., & Bosker, R. J. (2012). *Multilevel Analysis: An
  Introduction to Basic and Advanced Multilevel Modeling* (2nd ed.).
  Sage.
- Stram, D. O., & Lee, J. W. (1994). Variance components testing in the
  longitudinal mixed effects model. *Biometrics*, 50(4), 1171–1177.
