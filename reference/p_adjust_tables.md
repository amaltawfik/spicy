# Adjust p-values across several tables

Adjusts the p-values of several tables as one family of tests. Each
table function of spicy adjusts its own p-values with `p_adjust`; a
report that asks one question in six tables has one family that runs
through them, which `p_adjust_tables()` adjusts in one go.

## Usage

``` r
p_adjust_tables(..., method = "holm")
```

## Arguments

- ...:

  The calls that build the tables, each named:
  `t1 = table_categorical(...)`, `t2 = table_regression(...)`. The calls
  are captured, not evaluated: pass the call, not a table already built.
  Accepted:
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
  [`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md),
  [`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
  their survey twins
  ([`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  [`table_outcome_svy()`](https://amaltawfik.github.io/spicy/reference/table_outcome_svy.md),
  [`table_battery_svy()`](https://amaltawfik.github.io/spicy/reference/table_battery_svy.md)),
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
  and
  [`table_regression_outcomes()`](https://amaltawfik.github.io/spicy/reference/table_regression_outcomes.md).
  A call that sets `p_adjust` itself is refused: its own adjustment and
  the family's would contradict each other. The functions whose default
  adjusts (`p_adjust = "holm"`) take the family's instead. The calls can
  be prefixed
  ([`spicy::table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)),
  written with the native pipe `|>`, or injected with `!!!`. The pipe
  `%>%` hides the call and is refused. A table that the code of a call
  builds within it (in an argument, in a function of the user) keeps its
  own adjustment and stays out of the family.

- method:

  The adjustment: one of `"holm"` (default), `"hochberg"`, `"hommel"`,
  `"bonferroni"`, `"BH"` / `"fdr"` or `"BY"`, delegated to
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html).

## Value

A named list of the tables, in the order of the calls, each what its
call returns (for `output = "excel"`, `"word"` or `file`, the path of
the file written).
[`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
binds tables of one kind, descriptive or regression, not both: pass it
those of `res`, in the example `table_stack(!!!res["cars"])`.

## The family

A table enters the family with the p-values it shows, as its own
`p_adjust` adjusts them, type by type:

- the p-values of the tests of the descriptive tables (one per variable,
  or per block, or per outcome) and those of the coefficients of the
  regression tables (the `"p"` or `"p_adj"` columns) form the main
  family;

- the p-values of the AMEs (`"ame_p"`) form a family of their own over
  the regression tables, since they test the hypotheses of the
  coefficients again on another scale; so do the p-values of the dRMST
  (`"rmst_p"`) and of the dRisk (`"risk_diff_p"`) of the survival
  models, and those of the term-level tests (`"partial_p"`, the partial
  F and chi-square tests together, one test per term).

As within a table, a regression table's family holds every coefficient
of its models before `keep` and `drop` choose the rows, the intercepts,
the reference levels and the cut-points of an ordinal model left out. A
p-value the table does not show (`"ame"` without `"ame_p"`, the test of
a `"partial_f"` column without `"partial_p"`) stays out of the family,
and is adjusted within its table.

Each note says the family of the p-values its table shows: the number of
tests, the number of tables it spans and the method, "P-values adjusted
for 114 tests across 6 tables (Holm method).". A family that only one
table enters (the AMEs of the one table that shows them) is worded as
that table's own adjustment, "AME p-values adjusted for 4 tests (Holm
method).". The raw p-values stay where `p_adjust` keeps them:
`p_unadjusted` in the long outputs and in
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
whose `p_adjust_m` is the size of the whole family.

## How it works, and what it costs

Each call is evaluated twice. The first evaluation collects the raw
p-values of every table; the families are adjusted by
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html); the second
evaluation builds each table with its adjusted values, through the same
code as its own `p_adjust`, so the table, its note and every output are
those the function builds. A table therefore takes twice its time: fit
the models first and pass them to
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
rather than fitting them inside the call.

Nothing is written twice. A call with `output = "excel"`, `"word"` or
`"clipboard"`, or with `file`, writes its file once, at the second
evaluation; a warning or a message is given once.

A table that draws random numbers (the bootstrap of
`vcov = "bootstrap"`, of the survival estimands, a simulated p-value)
draws the same numbers at both evaluations: the state of the random
number generator is restored in between, and left where the calls made
one after the other would leave it. Set a seed with
[`set.seed()`](https://rdrr.io/r/base/Random.html) before the call, as
for one table. If the raw p-values of a table still differ between the
two evaluations (data read from a source that changes, a generator other
than R's), the call is an error rather than a family adjusted on numbers
the table does not show.

## Errors

Each refusal has its class, under `spicy_error` and, for the first six,
`spicy_invalid_input`:

- `spicy_p_adjust_tables_method`: `method` is not a method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html), or is
  `"none"`;

- `spicy_p_adjust_tables_names`: a table has no name, or two share one;

- `spicy_p_adjust_tables_too_few`: fewer than two tables;

- `spicy_p_adjust_tables_not_table`: an argument is not a call to one of
  the functions above;

- `spicy_p_adjust_tables_has_p_adjust`: a call sets `p_adjust`;

- `spicy_p_adjust_tables_no_p`: a table shows no p-value (no `by`,
  `p_value = FALSE`, no p column; a `"partial_f"` column without
  `"partial_p"` shows none);

- `spicy_p_adjust_tables_failed`: a call failed; the error it raised is
  the parent;

- `spicy_p_adjust_tables_mismatch`: the raw p-values of a table differ
  between the two evaluations;

- `spicy_p_adjust_tables_nested`: `p_adjust_tables()` was called while
  another call of it was building its tables.

## See also

The `p_adjust` argument of each table function, for a family within one
table;
[`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md)
to bind the tables.

## Examples

``` r
res <- p_adjust_tables(
  cars = table_continuous(mtcars, select = c(mpg, hp), by = am),
  fit = table_regression(lm(mpg ~ wt + qsec, data = mtcars))
)
res$fit
#> Linear regression: mpg
#> 
#>  Variable    │   B     SE       95% CI        p   
#> ─────────────┼────────────────────────────────────
#>  (Intercept) │ 19.75  5.25  [ 9.00, 30.49]  <.001 
#>  wt          │ -5.05  0.48  [-6.04, -4.06]  <.001 
#>  qsec        │  0.93  0.27  [ 0.39,  1.47]   .004 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n           │ 32                                 
#>  R²          │  0.83                              
#>  Adj. R²     │  0.81                              
#> 
#> Note. Linear regression. Std. errors: classical (OLS). P-values adjusted for 4 tests across 2 tables (Holm method). CI = confidence interval.
```
