# Cross-tabulation

Computes a two-way cross-tabulation with optional weights, grouping
(including combinations of multiple variables via
[`interaction()`](https://rdrr.io/r/base/interaction.html)), row /
column percentages, and inferential statistics (Chi-squared test with an
APA-style association measure).

Both `x` and `y` are required; for one-way frequency tables, use
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md).

## Usage

``` r
cross_tab(
  data,
  x,
  y = NULL,
  by = NULL,
  weights = NULL,
  rescale = FALSE,
  percent = c("none", "column", "row"),
  include_stats = TRUE,
  assoc_measure = c("auto", "cramer_v", "phi", "gamma", "tau_b", "tau_c", "somers_d",
    "lambda", "none"),
  assoc_ci = FALSE,
  correct = FALSE,
  simulate_p = FALSE,
  simulate_B = 2000,
  digits = NULL,
  output = c("default", "data.frame"),
  show_n = TRUE,
  decimal_mark = ".",
  p_digits = 3L,
  user_na = TRUE,
  styled
)
```

## Arguments

- data:

  A data frame. Alternatively, a vector when using the vector-based
  interface. A survey design is refused (class `spicy_wrong_regime`):
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md),
  for the designs it takes, tabulates a variable by another under the
  design. A plain list or a matrix is refused (class
  `spicy_invalid_data`): convert it with
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) or pass
  its variables as vectors.

- x:

  Row variable (unquoted).

- y:

  Column variable (unquoted). Required; the `NULL` default in the
  signature is a placeholder and triggers an error if left unset (use
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) for
  one-way tables). A level that is the empty string heads no column and
  is refused: recode it to `NA` or to a label. A level of `x` that is
  the empty string is a row like any other.

- by:

  Optional grouping variable or expression. Can be a single variable or
  a combination of multiple variables (e.g. `interaction(vs, am)`). A
  row with a missing `by` belongs to no group and leaves every table,
  where a missing `x` or `y` leaves only its own; each note lists `by`
  with that count after `x` and `y` ("Missing values removed: 2 for x, 3
  for region."). A level that is the empty string names no table and is
  refused.

- weights:

  Optional numeric weights. A logical vector is also accepted and
  coerced to 1/0 (include / exclude). Inside a function, `{{ w }}`
  passes on the column its argument `w` names.

- rescale:

  Logical. If `FALSE` (the default), weights are used as-is. If `TRUE`,
  rescales weights so total weighted N matches raw N.

- percent:

  One of `"none"` (the default), `"column"`, or `"row"`. Unique
  abbreviations are accepted (e.g. `"n"`, `"c"`, `"r"`).

- include_stats:

  Logical. If `TRUE` (the default), computes Chi-squared and an
  association measure (see [`assoc_measure`](#par-assoc_measure)).

- assoc_measure:

  Character. Which association measure to report. `"auto"` (default)
  selects Kendall's Tau-b when both variables are ordered factors and
  Cramér's V otherwise. Other choices: `"cramer_v"`, `"phi"`, `"gamma"`,
  `"tau_b"`, `"tau_c"`, `"somers_d"`, `"lambda"`, `"none"`.

- assoc_ci:

  Logical. If `TRUE`, includes the 95 percent confidence interval of the
  association measure in the note. Defaults to `FALSE`.

- correct:

  Logical. If `FALSE` (the default), no continuity correction is
  applied. If `TRUE`, applies Yates correction (only for 2x2 tables).

- simulate_p:

  Logical. If `FALSE` (the default), uses asymptotic p-values. If
  `TRUE`, uses Monte Carlo simulation.

- simulate_B:

  Integer. Number of replicates for Monte Carlo simulation. Defaults to
  `2000`.

- digits:

  Number of decimals for cell values: a single non-negative integer.
  Defaults to `NULL`, which is resolved to `1` when `percent != "none"`
  and `0` when `percent = "none"` (counts are integers unless fractional
  weights are used; raise `digits` to display fractional weighted counts
  exactly). Same role as `digits` in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  which formats percentages only and therefore uses a fixed default of
  `1`. Displayed values round ties half to even (the R / IEC 60559
  convention, shared with Stata), so an exact tie like 6.25 prints as
  `6.2` where SPSS would print `6.3`.

- output:

  Output format. `"default"` (the default) returns a `spicy_cross_table`
  object (for formatted printing); `"data.frame"` returns a plain
  `data.frame`. The values match the `output` argument of the
  `table_*()` family; the rendered engines that family also accepts
  (`"tinytable"`, `"gt"`, `"flextable"`, ...) are not available in
  `cross_tab()`.

- show_n:

  Logical. If `TRUE` (the default), adds marginal n totals when
  `percent != "none"`.

- decimal_mark:

  Character used as the decimal mark in printed numeric values (cells,
  chi-squared, association estimate, CI bounds, p-value, table note).
  Either `"."` or `","`. The default follows the language:
  `options(spicy.language = "fr")` gives the comma here and in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md),
  exactly as it does in the reporting `table_*()` family. An argument
  you type wins, so `decimal_mark = "."` under a French language gives
  French words and a decimal point. Under a comma the p-value keeps its
  leading zero (`p = 0,659`), the form French typography requires. The
  resolved mark is frozen on the object when it is built, like every
  other formatting argument: a table built under a French language still
  prints its commas when it is printed later with the language option
  cleared.

- p_digits:

  Integer number of decimals used to format the p-value (and to
  determine the small-`p` threshold below which `< .001` notation is
  used). Defaults to `3` (the APA standard); matches the `p_digits`
  argument of the `table_*()` family.

- user_na:

  Logical. If `TRUE` (the default), declared missing values in `x`, `y`,
  or `by` are treated as missing: they are excluded from the table and
  its statistics like `NA`, and the exclusion is disclosed in the table
  note, under `Declared missing values removed: ...` for `x` and `y`.
  Those of `by` are counted with its other missing values, under
  `Missing values removed: ...`. If `FALSE`, the declared codes tabulate
  as categories (and, in `by`, define groups). See the [Declared missing
  values](https://amaltawfik.github.io/spicy/reference/freq.html#sec-declared-missing-values)
  section of
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md).

- styled:

  Defunct. `styled = TRUE` is now `output = "default"` (the default) and
  `styled = FALSE` is now `output = "data.frame"`; supplying `styled` is
  an error.

## Value

Depends on `output` and `by`:

- `output = "default"`, no `by`: a `spicy_cross_table` object (a
  `data.frame` carrying rendering metadata as attributes: `title`,
  `digits`, `decimal_mark`, `n_row_idx`, `n_col_name`, and the
  inferential block when `include_stats = TRUE`). Printing dispatches to
  [`print.spicy_cross_table()`](https://amaltawfik.github.io/spicy/reference/print.spicy_cross_table.md).

- `output = "default"`, `by` supplied: a `spicy_cross_table_list`, i.e.
  a named list of `spicy_cross_table` objects (one element per group
  level, named by that level). Printing dispatches to
  [`print.spicy_cross_table_list()`](https://amaltawfik.github.io/spicy/reference/print.spicy_cross_table_list.md)
  which renders each table in turn separated by a blank line.

- `output = "data.frame"`: the same payload returned as a plain
  `data.frame` (or named list of `data.frame`s with `by`), stripped of
  the `spicy_*` classes and of every metadata attribute (`title`,
  `note`, `n_total`, `chi2`, `p_value`, `assoc_*`, ...). For
  programmatic access to the statistics, read the attributes of the
  default object, e.g. `attr(cross_tab(...), "p_value")`.

Cell columns are the levels of `y`; rows are the levels of `x`. When
`percent != "none"`, the `n` column (or `n` row) is added according to
`show_n`. When `include_stats = TRUE`, the result carries a Chi-squared
row (statistic, df, *p*) and an association-measure row (estimate,
optional CI via `assoc_ci`).

## Global Options

The function recognizes the following global options that modify its
default behavior:

- **`options(spicy.percent = "column")`** Sets the default percentage
  mode for all calls to `cross_tab()`. Valid values are `"none"`,
  `"row"`, and `"column"`. Equivalent to setting `percent = "column"`
  (or another choice) in each call.

- **`options(spicy.simulate_p = TRUE)`** Enables Monte Carlo simulation
  for all Chi-squared tests by default. Equivalent to setting
  `simulate_p = TRUE` in every call.

- **`options(spicy.rescale = TRUE)`** Automatically rescales weights so
  that total weighted N equals the raw N. Equivalent to setting
  `rescale = TRUE` in each call. Also read by
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md), so
  one option governs both tabulators.

These options are convenient for users who wish to enforce consistent
behavior across multiple calls: `spicy.percent` and `spicy.simulate_p`
apply to `cross_tab()`, and `spicy.rescale` applies to both
`cross_tab()` and
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md). They
can be disabled or reset by setting them to `NULL`:
`options(spicy.percent = NULL, spicy.simulate_p = NULL, spicy.rescale = NULL)`.

Example:

    options(spicy.simulate_p = TRUE, spicy.rescale = TRUE)
    cross_tab(sochealth, smoking, education, weights = weight)

## Declared missing values

Survey files imported with **haven** often carry *declared missing
values*: codes such as `8 = Don't know` or `9 = Refused` that the source
file marks as missing while keeping them distinct from a plain `NA`. Two
kinds of declaration exist: `na_values` / `na_range` metadata on
[`haven::labelled_spss()`](https://haven.tidyverse.org/reference/labelled_spss.html)
vectors, and tagged missing values created by
[`haven::tagged_na()`](https://haven.tidyverse.org/reference/tagged_na.html)
(the Stata `.a`, `.b`, ... convention).
[`haven::read_sav()`](https://haven.tidyverse.org/reference/read_spss.html)
keeps the `na_values` / `na_range` declaration only with
`user_na = TRUE`: its default turns the declared codes into `NA` on
import.

spicy honors the declaration by default (`user_na = TRUE`): declared
missing values are excluded from every statistic exactly like `NA`
(valid percentages, means, chi-squared tests, association measures,
row-wise summaries, and group definitions), but they are not erased from
display.
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) lists
each observed declared value as its own row of the Missing block, with
its value label; `cross_tab()`,
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
and
[`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
disclose the exclusion in the table note
(`Declared missing values removed: 2 for x.`);
[`varlist()`](https://amaltawfik.github.io/spicy/reference/varlist.md)
counts them as missing in `N_valid` / `NAs` / `N_distinct` while still
listing the declared codes in `Values`;
[`code_book()`](https://amaltawfik.github.io/spicy/reference/code_book.md)
counts them in `n_declared_missing` and flags them in its `values`
table.

Every function involved offers the same escape hatch: set
`user_na = FALSE` to ignore the declaration and treat the declared codes
as valid values (the behavior of spicy before 0.13.0). Tagged missing
values are genuine `NA`s either way; for them, `user_na = FALSE` only
collapses the per-tag breakdown back into the regular `NA` count.

## Rounding

A number is rounded once, from the value R holds, to the number of
decimals displayed. An exact tie goes to the even digit: 2.5 prints as
`2`, 6.25 as `6.2` and 0.125 as `0.12`. This is rule A of ISO 80000-1
(2022, Annex B), which the standard calls generally preferable. SPSS
rounds a tie away from zero and prints `3`, `6.3` and `.13`. Few decimal
numbers are ties, because most have no exact binary form: 2.675 is held
as 2.67499999999999982 and prints as `2.67` under either rule.

## Examples

``` r
# Basic crosstab
cross_tab(sochealth, smoking, education)
#> Crosstable: smoking x education (n)
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │               179                415         332 │     926 
#>  Yes      │                78                112          59 │     249 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │               257                527         391 │    1175 
#> 
#> χ²(2) = 21.6, p < .001
#> Cramér's V = 0.14
#> Missing values removed: 25 for smoking.

# Column percentages
cross_tab(sochealth, smoking, education, percent = "column")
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

# Weighted (rescaled)
cross_tab(sochealth, smoking, education, weights = weight, rescale = TRUE)
#> Crosstable: smoking x education (n)
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │               176                419         325 │     921 
#>  Yes      │                79                115          60 │     254 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │               256                534         386 │    1175 
#> 
#> χ²(2) = 21.4, p < .001
#> Cramér's V = 0.13
#> Weight: weight (rescaled)
#> Missing values removed: 25 for smoking.

# Grouped by sex
cross_tab(sochealth, smoking, education, by = sex)
#> Crosstable: smoking x education (n) | sex = Female
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                95                220         160 │     475 
#>  Yes      │                38                 62          31 │     131 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │               133                282         191 │     606 
#> 
#> χ²(2) = 7.1, p = .029
#> Cramér's V = 0.11
#> Missing values removed: 14 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex = Male
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                84                195         172 │     451 
#>  Yes      │                40                 50          28 │     118 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │               124                245         200 │     569 
#> 
#> χ²(2) = 15.6, p < .001
#> Cramér's V = 0.17
#> Missing values removed: 11 for smoking.

# Grouped by combination of variables
cross_tab(sochealth, smoking, education, by = interaction(sex, age_group))
#> Crosstable: smoking x education (n) | sex x age_group = Female.25-34
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                23                 49          29 │     101 
#>  Yes      │                 9                  9           7 │      25 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                32                 58          36 │     126 
#> 
#> χ²(2) = 2.1, p = .356
#> Cramér's V = 0.13
#> Missing values removed: 4 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Male.25-34
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                 9                 42          32 │      83 
#>  Yes      │                11                 11           4 │      26 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                20                 53          36 │     109 
#> 
#> χ²(2) = 14.2, p < .001
#> Cramér's V = 0.36
#> Missing values removed: 3 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Female.35-49
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                24                 73          48 │     145 
#>  Yes      │                10                 20           8 │      38 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                34                 93          56 │     183 
#> 
#> χ²(2) = 3.0, p = .223
#> Cramér's V = 0.13
#> Missing values removed: 7 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Male.35-49
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                33                 59          60 │     152 
#>  Yes      │                14                 17           7 │      38 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                47                 76          67 │     190 
#> 
#> χ²(2) = 6.9, p = .032
#> Cramér's V = 0.19
#> Missing values removed: 3 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Female.50-64
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                28                 63          45 │     136 
#>  Yes      │                 8                 16           6 │      30 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                36                 79          51 │     166 
#> 
#> χ²(2) = 2.0, p = .360
#> Cramér's V = 0.11
#> Missing values removed: 3 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Male.50-64
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                28                 58          42 │     128 
#>  Yes      │                 8                 13           5 │      26 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                36                 71          47 │     154 
#> 
#> χ²(2) = 2.1, p = .343
#> Cramér's V = 0.12
#> Missing values removed: 4 for smoking.
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Female.65-75
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                20                 35          38 │      93 
#>  Yes      │                11                 17          10 │      38 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                31                 52          48 │     131 
#> 
#> χ²(2) = 2.5, p = .282
#> Cramér's V = 0.14
#> 
#> Crosstable: smoking x education (n) | sex x age_group = Male.65-75
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │                14                 36          38 │      88 
#>  Yes      │                 7                  9          12 │      28 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │                21                 45          50 │     116 
#> 
#> χ²(2) = 1.4, p = .499
#> Cramér's V = 0.11
#> Missing values removed: 1 for smoking.

# Ordinal variables: auto-selects Kendall's Tau-b
cross_tab(sochealth, education, self_rated_health)
#> Crosstable: education x self_rated_health (n)
#> 
#>  Values            │   Poor    Fair    Good    Very good │   Total 
#> ───────────────────┼─────────────────────────────────────┼─────────
#>  Lower secondary   │     28      86     102           44 │     260 
#>  Upper secondary   │     28     118     263          118 │     527 
#>  Tertiary          │      5      62     193          133 │     393 
#> ───────────────────┼─────────────────────────────────────┼─────────
#>  Total             │     61     266     558          295 │    1180 
#> 
#> χ²(6) = 73.2, p < .001
#> Kendall's Tau-b = 0.20
#> Missing values removed: 20 for self_rated_health.

# 2x2 table with Yates correction
cross_tab(sochealth, smoking, physical_activity, correct = TRUE)
#> Crosstable: smoking x physical_activity (n)
#> 
#>  Values   │    No    Yes │   Total 
#> ──────────┼──────────────┼─────────
#>  No       │   505    421 │     926 
#>  Yes      │   134    115 │     249 
#> ──────────┼──────────────┼─────────
#>  Total    │   639    536 │    1175 
#> 
#> χ²(1) = 0.0, p = .896
#> Cramér's V = 0.01
#> Yates continuity correction applied.
#> Missing values removed: 25 for smoking.

# APA-style p-value precision and European decimal mark
cross_tab(sochealth, smoking, education, decimal_mark = ",", p_digits = 4)
#> Crosstable: smoking x education (n)
#> 
#>  Values   │   Lower secondary    Upper secondary    Tertiary │   Total 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  No       │               179                415         332 │     926 
#>  Yes      │                78                112          59 │     249 
#> ──────────┼──────────────────────────────────────────────────┼─────────
#>  Total    │               257                527         391 │    1175 
#> 
#> χ²(2) = 21,6, p < 0,0001
#> Cramér's V = 0,14
#> Missing values removed: 25 for smoking.
```
