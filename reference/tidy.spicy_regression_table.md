# Tidy / glance methods for `spicy_regression_table`

Standard
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) /
[`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
interfaces for an object returned by
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).
They re-shape the underlying long-format data into the two canonical
broom views so the table can be consumed by any downstream
tidyverse-stats pipeline.

## Usage

``` r
# S3 method for class 'spicy_regression_table'
tidy(x, ...)

# S3 method for class 'spicy_regression_table'
glance(x, ...)
```

## Arguments

- x:

  A `spicy_regression_table` returned by
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).

- ...:

  Currently ignored. Present for compatibility with the
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) /
  [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
  generics.

## Value

A `tbl_df`. `tidy()` is an error on a table cut after it was built
(`tbl[1:3, ]`): call it on the whole table.

## Details

`tidy()` returns one row per
`(model_id, term, estimate_type, outcome_level)` combination, with
`estimate_type` in
`c("B", "beta", "ame", "vc", "edf", "partial_f2", "partial_eta2", "partial_omega2", "partial_chi2", "partial_f", "vif")`;
the two term-level tests carry their term's df in `df` and their test in
`test_type` (`"X2"`, `"F"`). `"vif"` rows are the variance inflation
factor of the term, with the number of its coefficients in `df`. `"vc"`
rows are the variance components of a mixed model. `"edf"` rows are the
smooth terms of a GAM: `estimate` is the effective degrees of freedom,
`df` the reference df of mgcv's approximate test, `statistic` and
`p.value` that test, and `test_type` `"X2"` or `"F"` as `summary.gam()`
reports it (all three `NA` under a robust `vcov`). `df.residual` holds
the residual df, the second df of the test, on the rows whose test is an
F (the partial F and the effect sizes built on it), and is `NA` except
on those rows. `partial_type` names the hypothesis of the partial rows'
test, `"II"` or `"III"` (the `partial_type` of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)),
and is `NA` on every other row. `outcome_level` names the response
category of per-category rows (ordinal / multinomial average marginal
effects) and is `NA` for single-outcome models. `exponentiated` is
`TRUE` on the rows whose `estimate`, `std.error` and interval are
exponentiated (`exponentiate = TRUE` on a model with a log or logit
link: odds, rate, hazard ratios), `FALSE` on every other row, so that a
table mixing scales says which is which. Under `p_adjust`, `p.value` is
adjusted and `p_unadjusted`, after it, holds the p-value before the
adjustment; without `p_adjust` the column is absent. Reference-row
placeholders (factor reference levels) and singular coefficients (NA
estimates) are dropped. Columns:
`model_id, outcome, outcome_level, term, estimate_type, estimate, std.error, conf.low, conf.high, statistic, df, df.residual, p.value, p_unadjusted (under `p_adjust`), test_type, is_intercept, factor_term, factor_level, partial_type, exponentiated`.

`glance()` returns one row per `(model_id, outcome)` with model-level
statistics. Columns:
`model_id, outcome, nobs, weighted_nobs, r.squared, adj.r.squared, omega2, sigma, rmse, f2, AIC, AICc, BIC, deviance, df.residual`
(numeric, Satterthwaite-safe),
`logLik, concordance, std.error.concordance`. `logLik` is the value of
[`stats::logLik()`](https://rdrr.io/r/stats/logLik.html), the number of
the `log_lik` row of
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
and `NA` for a model without a likelihood (quasi families, survey
designs, GEE, Bayesian fits). `concordance` is Harrell's C of a
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html)
model and `std.error.concordance` its standard error, as in the note of
the table; both are `NA` for other models. Then come the other
statistics a fit-statistic row can show, `NA` where the model has none:
`nevent` (`"n_events"`), `r.squared.robust`, `adj.r.squared.robust`,
`pseudo.r.squared.mcfadden`, `pseudo.r.squared.nagelkerke`,
`pseudo.r.squared.tjur`, `pseudo.r.squared.ferrari`,
`r.squared.deviance`, `within.r.squared`, `between.r.squared`,
`overall.r.squared`, `r.squared.marginal`, `r.squared.conditional`,
`r.squared.bayes`, `icc`, `theta`, `alpha`, `delta`, `phi`, `nu`,
`scale`, `max.cluster.size`, `n.outliers`, `QIC`, `QICu`, `eff.p`,
`elpd_loo`, `looic` and `waic`. A model with grouping factors (random
effects, absorbed fixed effects, GEE clusters) adds one column
`n.groups.<factor>` per factor, the count of its `"Groups"` row. A table
with `nested = TRUE` adds, on the row of each model compared with the
one before it, the change statistics it prints: `r.squared.change`,
`adj.r.squared.change`, `F.change`, `df1.change`, `df2.change`,
`f2.change`, `chisq.change`, `p.value.change`, `AIC.change`,
`AICc.change`, `BIC.change`, `deviance.change`, and the Wald test under
a robust `vcov` (`wald.F.change`, `wald.chisq.change`,
`wald.df1.change`, `wald.df2.change`), each only when the table has it.
Where broom names the same statistic, the column takes broom's name
(`nevent`, `within.r.squared`, `max.cluster.size`).

A table with a model fitted on multiply imputed data has three more
columns in `tidy()`, `NA` on the rows of the other models: `riv` (the
relative increase in variance due to the missing data), `lambda` (its
share of the total variance) and `fmi` (the fraction of missing
information). `glance()` then has `nimp`, the number of imputed data
sets.

## See also

[`as.data.frame.spicy_regression_table()`](https://amaltawfik.github.io/spicy/reference/as.data.frame.spicy_regression_table.md)
for the wide raw view.
