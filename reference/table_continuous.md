# Continuous summary table

Computes descriptive statistics (mean, SD, min, max, confidence interval
of the mean, *n*) for one or many continuous variables selected with
tidyselect syntax.

With `by`, produces grouped summaries and reports a group-comparison
*p*-value by default (Welch test; change via `test`). Additional
inferential output is opt-in: test statistics (`statistic`) and effect
sizes (`effect_size` / `effect_size_ci`). Set `p_value = FALSE` to
suppress the *p*-value column. Without `by`, produces one-way
descriptive summaries.

Multiple output formats are available via `output`: a printed ASCII
table (`"default"`), a plain `data.frame` (`"data.frame"`, the displayed
table with its numbers, or `"long"`, every statistic of each variable
and group; see [Value](#sec-value)), or publication-ready tables
(`"tinytable"`, `"gt"`, `"flextable"`, `"excel"`, `"clipboard"`,
`"word"`).

This is the descriptive companion to
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md).
The two functions share their layout, alignment, and reporting precision
so descriptive and model-based analyses of the same data look uniform
side by side, with one exception, documented under `align`: only
`table_continuous()` carries `align` into the `excel` output. Use
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
when you need robust SE, weighted contrasts, fitted means, or covariate
adjustment.

## Usage

``` r
table_continuous(
  data,
  select = tidyselect::everything(),
  by = NULL,
  exclude = NULL,
  regex = FALSE,
  drop_na = TRUE,
  weights = NULL,
  rescale = getOption("spicy.rescale", FALSE),
  test = c("welch", "student", "nonparametric"),
  p_value = NULL,
  p_adjust = "none",
  statistic = FALSE,
  show_n = TRUE,
  show_columns = NULL,
  effect_size = c("none", "auto", "hedges_g", "eta2", "r_rb", "epsilon2"),
  effect_size_ci = FALSE,
  smd = FALSE,
  ci = TRUE,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  ci_level = 0.95,
  digits = 2,
  effect_size_digits = 2,
  p_digits = 3,
  decimal_mark = ".",
  align = c("decimal", "center", "right"),
  note = NULL,
  note_add = NULL,
  note_source = NULL,
  output = c("default", "data.frame", "long", "tinytable", "gt", "flextable", "excel",
    "clipboard", "word"),
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  verbose = FALSE,
  user_na = TRUE,
  style = NULL
)
```

## Arguments

- data:

  A `data.frame`.

- select:

  Columns to include. If `regex = FALSE`, use tidyselect syntax or a
  character vector of column names (default:
  [`tidyselect::everything()`](https://tidyselect.r-lib.org/reference/everything.html)).
  If `regex = TRUE`, provide a regular expression pattern (character
  string). The `by` and `weights` columns are not part of the selection:
  [`everything()`](https://tidyselect.r-lib.org/reference/everything.html)
  and the other helpers skip them, and naming one in `select`, or giving
  its position, is an error. A name that is not a column of `data` is an
  error (class `spicy_missing_column`), and so is a selection with no
  numeric column.

- by:

  Optional grouping column. Accepts an unquoted column name or a single
  character column name. Coerced to factor for grouping; non-numeric
  grouping columns (factor, character, logical) are supported as-is.
  Factor levels keep their declared order, which is the way to choose
  another order; any other `by` is sorted, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
  text in the C locale (capitals before lower case, the same on every
  machine), `FALSE` before `TRUE`, numbers ascending, whatever the order
  of the rows. The group of missing values comes last. A haven labelled
  `by` names its groups by their value labels, as the rows of a labelled
  variable of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  name its levels (`"[1] Women"`), in the order of its `labels`
  attribute when every observed value carries a label and by ascending
  code otherwise; declared missing values follow `user_na` as usual.

- exclude:

  Columns to exclude. Supports tidyselect syntax and character vectors
  of column names.

- regex:

  Logical. If `FALSE` (the default), uses tidyselect helpers. If `TRUE`,
  the `select` argument is treated as a regular expression.

- drop_na:

  Logical. Controls how missing values in the `by` column are handled,
  under the rule of the family: a table that counts shows the missing
  values by default (a frequency table reports how many answers are
  missing, as a `"(Missing)"` row and, under `by`, a `"(Missing)"`
  column:
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md));
  a table that computes removes them by default and counts them in the
  note. This table computes: a mean is computed on the observed values,
  so the `NA`s of each summarized variable are always excluded from that
  variable's statistics, and the exclusion is disclosed in a table note
  ("Missing values removed: ...") rather than silent. If `TRUE` (the
  default), rows with `NA` in `by` are removed from the grouped
  summaries and counted in the same note, `by` after the variables
  ("Missing values removed: 3 for age, 2 for sex."): a missing `by`
  takes the row out of the whole table, a missing value only out of its
  own variable's statistics. If `FALSE`, rows with `NA` in `by` form a
  dedicated `"(Missing)"` group, the field convention for descriptive
  tables (gtsummary's "Unknown" row; see the Epidemiologist R Handbook,
  Descriptive tables), while the group-comparison test and effect size
  are still computed on the observed groups only (show the missing, test
  the observed, matching
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md));
  a level of `by` displayed with the label of that group is an error, as
  there. Under `drop_na = TRUE`, a `by` that no observation holds is an
  error (class `spicy_invalid_data`). Ignored (with a warning) when `by`
  is not used.

- weights:

  Optional case weights: an unquoted column name, a character column
  name, or a numeric vector of length `nrow(data)`. Weights must be
  non-negative and finite; rows with `NA` or zero weight leave every
  statistic (including `Min` / `Max`) and `NA` weights are disclosed in
  the table note. The weighted formulas follow the frequency-expansion
  convention (see the [Weights](#sec-weights) section). The weighted
  table names its weights in the note ("Statistics weighted by ..."), by
  the label `labels` or `note_labels` gives their column. Group tests
  and effect sizes are not computed under weights: use
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  for weighted comparisons.

- rescale:

  Logical. If `TRUE`, weights are first normalized so that they sum to
  the number of observations used for each variable, the same `rescale`
  grammar as
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).
  This is the sampling-weights reading: results become invariant to the
  scale of the weights, and the weighted SD then equals Stata's
  `[aweight]` /
  [`survey::svyvar()`](https://rdrr.io/pkg/survey/man/surveysummary.html)
  value exactly. `FALSE` uses the weights as given (frequency reading).
  The default reads `options(spicy.rescale)`, `FALSE` when it is unset.

- test:

  Character. Statistical test to use when comparing groups. One of
  `"welch"` (default), `"student"`, or `"nonparametric"`.

  - `"welch"`: Welch *t*-test (2 groups) or Welch one-way ANOVA (3+
    groups). Does not assume equal variances.

  - `"student"`: Student *t*-test (2 groups) or classic one-way ANOVA
    (3+ groups). Assumes equal variances.

  - `"nonparametric"`: Wilcoxon rank-sum / Mann–Whitney *U* (2 groups)
    or Kruskal–Wallis *H* (3+ groups).

  Used whenever `by` is supplied (since `p_value` defaults to `TRUE` in
  that case) or when `statistic = TRUE` or an `effect_size` is
  requested. Ignored when `by` is not used, or when all three display
  toggles are turned off. A variable with no variance has no test,
  whichever is chosen, with a warning (class `spicy_undefined_stat`); so
  has a variable whose groups are each constant on their own value (a
  residual variance of zero) under `"welch"` and `"student"`, while the
  rank tests, which read the order of the values, run. Its test cells
  (test, p-value, effect size) show the undefined mark, as do those of
  any comparison that cannot run (too few observations in a group, a
  test that fails, a non-finite effect size).

- p_value:

  Logical or `NULL`. If `TRUE` and `by` is used, adds a *p*-value column
  from the test specified by `test`. When `NULL` (the default), the
  *p*-value is shown automatically whenever `by` is supplied, and hidden
  otherwise. Pass `p_value = FALSE` to suppress the column explicitly.
  Ignored when `by` is not used.

- p_adjust:

  Multiple-comparison adjustment of the *p*-value column, applied to the
  family of every test in the table (one *p*-value per variable). One of
  `"none"` (default), `"holm"`, `"hochberg"`, `"hommel"`,
  `"bonferroni"`, `"BH"` / `"fdr"`, or `"BY"`, as in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
  delegated to
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Needs
  `by` and the *p*-value column. See [Multiple-comparison
  adjustment](#sec-multiple-comparison-adjustment).

- statistic:

  Logical. If `TRUE` and `by` is used, the test statistic is shown in an
  additional column (e.g., `t(df) = ...`, `F(df1, df2) = ...`,
  `W = ...`, or `H(df) = ...`). Both `p_value` and `statistic` are
  independent; either or both can be enabled. Defaults to `FALSE`.
  Ignored when `by` is not used.

- show_n:

  Logical. If `TRUE`, includes an unweighted `n` column in the printed
  ASCII table and in every rendered output (`tinytable`, `gt`,
  `flextable`, `word`, `excel`, `clipboard`). Set to `FALSE` to drop the
  `n` column structurally from those outputs (no empty placeholder, no
  spanner). The `n` column is always present in `output = "long"` for
  downstream programmatic access. Defaults to `TRUE`. Ignored (with a
  warning) when `show_columns` is supplied.

- show_columns:

  Statistics to display, as a character vector of tokens or a named list
  of such vectors (one per variable). `NULL` (the default) keeps the
  historical display: mean, SD, min, max, the mean CI (see
  [`ci`](#par-ci)) and `n` (see [`show_n`](#par-show_n)). See the
  [Choosing the statistics](#sec-choosing-the-statistics) section for
  the token vocabulary, the per-variable form, and the test that follows
  a median.

- effect_size:

  Effect-size measure to include in the rendered outputs. One of:

  - `"none"` (default): no effect-size column.

  - `"auto"`: auto-select the canonical measure for the chosen `test`
    and group count: Hedges's *g* (parametric, 2 groups), eta squared
    (parametric, 3+ groups), rank-biserial *r* (nonparametric, 2
    groups), epsilon squared (nonparametric, 3+ groups).

  - `"hedges_g"`: Hedges's *g* (bias-corrected standardized mean
    difference, 2 groups, parametric). CI via the Hedges & Olkin normal
    approximation.

  - `"eta2"`: Eta squared (\\\eta^2\\, parametric ANOVA-style
    `SS_between / SS_total`). CI via inversion of the noncentral *F*
    distribution.

  - `"r_rb"`: Rank-biserial *r* from the Wilcoxon / Mann-Whitney
    statistic (2 groups, nonparametric). CI via Fisher *z*-transform.

  - `"epsilon2"`: Epsilon squared (\\\varepsilon^2\\) from the
    Kruskal-Wallis statistic (3+ groups, nonparametric). CI via
    percentile bootstrap (2 000 replicates).

  A squared measure ends in `2`, as in
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  and
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `"eta_sq"` and `"epsilon_sq"`, the spellings before 0.14.0, are an
  error (class `spicy_defunct`) that gives the new one. A logical value
  is an error of the same class: use `"auto"` for `TRUE` and `"none"`
  for `FALSE`. Explicit choices are validated against the active `test`
  and the number of groups; an incompatible request (e.g. `"eta2"` with
  two groups, or `"hedges_g"` with `test = "nonparametric"`) triggers an
  actionable error. Ignored when `by` is not used.

- effect_size_ci:

  Logical. If `TRUE`, appends the confidence interval of the effect size
  in brackets (e.g., `g = 0.45 [0.22, 0.68]`), under a header that
  states its level (`ES [95% CI]`). Implies a non-`"none"` effect size:
  if left at the default `effect_size = "none"`, the function warns and
  promotes `effect_size` to `"auto"` so the requested CI can be shown.
  Defaults to `FALSE`.

- smd:

  Logical. If `TRUE`, adds an `SMD` column holding the standardized mean
  difference between the two groups of `by`, the balance diagnostic of
  the Table 1 literature. Requires exactly two groups; signed, group 1
  minus group 2 in the order the table displays them, as the table note
  states;
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
  reports its difference and its d the other way round, second level
  minus first, as a linear model does. No confidence interval and no
  p-value, by design. It is independent of `p_value` and of
  `effect_size`: turning it on turns nothing else off. Rounded with
  `effect_size_digits`. See the [Standardized mean
  difference](#sec-standardized-mean-difference) section below. Defaults
  to `FALSE`.

- ci:

  Logical. If `TRUE`, includes the mean confidence interval columns
  (`<level>% CI LL` / `<level>% CI UL`) and their spanner in the printed
  ASCII table and in every rendered output (`tinytable`, `gt`,
  `flextable`, `word`, `excel`, `clipboard`). Set to `FALSE` to drop
  both columns and the CI spanner structurally from those outputs (no
  empty placeholders, no border lines under an empty header). The CI
  bounds are always present as `ci_lower` / `ci_upper` in
  `output = "long"` for downstream programmatic access. Defaults to
  `TRUE`. The CI level is taken from `ci_level`. Ignored (with a
  warning) when `show_columns` is supplied.

- labels:

  How each variable is named in the table: in the rows, in the title,
  and in the notes. Four forms:

  - `labels = FALSE` shows the column name.

  - `labels = TRUE` shows the column's `label` attribute (as set by
    `haven`, `labelled`, or
    [`label_from_names()`](https://amaltawfik.github.io/spicy/reference/label_from_names.md))
    when it is present, not `NA`, and not empty, and the column name
    otherwise.

  - `labels = c(bmi = "Body mass index")`, a named character vector,
    gives the columns it names these labels. Every other column follows
    `options(spicy.var_labels)`: its name when the option is unset or
    `FALSE`, its `label` attribute when it is `TRUE`.

  - `labels = var_labels(bmi = "BMI (kg/m2)")` gives the columns it
    names these labels, and every other column its `label` attribute,
    whatever the option says.
    [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md)
    alone is `labels = TRUE`.

  A name that matches no column of the table warns (class
  `spicy_unknown_name`) and is left out, so one vector can still serve
  every table of a project. The default reads
  `options(spicy.var_labels)`, and a `TRUE` or `FALSE` typed in the call
  wins over it. Any other value, `NULL` included, is an error. A
  variable label documents the data file; a published table carries the
  wording you set here. `note_labels` gives a variable a shorter label
  in the title and the notes.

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

- ci_level:

  Confidence level for the mean confidence interval (default: `0.95`): a
  number strictly between 0 and 1.

- digits:

  Number of decimal places of the statistics on each variable's own
  scale: the mean, SD, median, IQR, quartiles, minimum and maximum, and
  the confidence intervals of the mean and of the median. One
  non-negative whole number sets them for every variable (default: `2`),
  and the weighted *n* with them. A vector named by column, not by
  label, gives each variable it names its own,
  `digits = c(height = 0, bmi = 1)`; the other variables and the
  weighted *n* keep the default, the `digits` of a
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  in force included. A name that matches no variable warns and is left
  out, as in `labels`. A fraction is an error, as for every `*_digits`
  argument. The other numbers keep their own decimals: *p*-values
  (`p_digits`), effect sizes and the SMD (`effect_size_digits`), test
  statistics (two decimals) and counts (none).

- effect_size_digits:

  Number of decimal places for effect-size values in formatted displays
  (default: `2`).

- p_digits:

  Integer \>= 1. Number of decimal places used to render *p*-values in
  the `p` column (default: `3`, the APA Publication Manual standard).
  Both the displayed precision and the small-*p* threshold derive from
  this argument: `p_digits = 3` prints `.045` and `<.001`;
  `p_digits = 4` prints `.0451` and `<.0001`; `p_digits = 2` prints
  `.05` and `<.01`. Useful for genomics / GWAS contexts with very small
  *p*-values, or for journals using a coarser convention. Leading zeros
  are always stripped, following APA convention.

- decimal_mark:

  The decimal mark, a single character: `"."` (the default) or `","` in
  most styles; the Lancet style of
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  uses the middle dot. In the Excel sheet, a cell of one number shows
  the decimal separator of the reader's Excel ([Excel
  output](https://amaltawfik.github.io/spicy/reference/spicy-package.html#sec-excel-output)
  in
  [spicy-package](https://amaltawfik.github.io/spicy/reference/spicy-package.md)).

- align:

  Horizontal alignment of numeric columns in the printed ASCII table and
  in the `tinytable`, `gt`, `flextable`, `word`, `excel`, and
  `clipboard` outputs. The first column (`Variable`) and `Group` (when
  present) are always left-aligned. One of:

  - `"decimal"` (default): align numeric columns on the decimal mark,
    the standard scientific-publication convention used by SPSS, SAS,
    and LaTeX `siunitx`. Numeric cells are padded to one width with the
    decimal mark at the same place, then centered. The console pads with
    figure spaces (U+2007, digit-width). `gt` and `tinytable` (HTML,
    LaTeX, Typst) pad with an invisible copy of the missing characters,
    outside parentheses and brackets, so the marks line up in any font;
    `flextable` pads with figure spaces; `word` sets each column on a
    decimal tab stop, a cell of several statistics flush left. The rule
    is that of
    [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
    and of the panels of
    [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md).
    The `clipboard` output is delimited text meant to be parsed rather
    than read at a fixed width, so its cells travel unpadded (a padded
    number pastes as text next to an unpadded number).

  - `"center"`: center-align all numeric columns.

  - `"right"`: right-align all numeric columns.

  `"center"` and `"right"` reach the `excel` output too. `"decimal"`
  does not: Excel cells are written unpadded, because cell-string
  padding does not align decimals under a proportional font, so the
  workbook keeps the engine's own convention instead: counts and the
  *p*-value right-aligned, the other numeric columns centered. Same
  default and same three values as
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  whose `excel` output still uses that convention at every `align`.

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

- output:

  Output format. One of:

  - `"default"`: an ASCII table object, printed when the call is bare.

  - `"data.frame"`: the displayed table with its numbers, one row per
    printed row.

  - `"long"`: one row per `(variable x group)` (or one row per
    `variable` when `by` is not used), with every statistic the table
    computes.

  - `"tinytable"` (requires `tinytable`)

  - `"gt"` (requires `gt`)

  - `"flextable"` (requires `flextable`)

  - `"excel"` (requires `openxlsx2`)

  - `"clipboard"` (requires `clipr`)

  - `"word"` (requires `flextable` and `officer`)

  gt's Word output does not keep the layout of the table: for a `.docx`,
  use `"word"`, or `"flextable"` in a document knitted to Word.

- excel_path:

  File path for `output = "excel"`, ending in `".xlsx"`, in a directory
  that exists. A file already at that path is replaced, unless
  `excel_append = TRUE`.

- excel_sheet:

  Sheet name for `output = "excel"`. `NULL` (the default) uses
  `"Descriptives"`. A name Excel does not accept is an error, and
  `excel_append = TRUE` adds the sheet to an existing workbook (see
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)).

- excel_append:

  Logical. `FALSE` (the default) writes a new workbook, replacing any
  file at `excel_path`. `TRUE` adds the table to the workbook at
  `excel_path`, on a new sheet after the others. Tables of different
  functions can share one workbook this way. If no file exists yet, it
  is created.

  The workbook is read and written back by openxlsx2. The sheets already
  there keep their content: cells, formulas, styles, column widths,
  merged cells, data validation, conditional formatting, images, charts
  and pivot tables. The file itself is rewritten, as openxlsx2 writes
  it, and what openxlsx2 does not read is not guaranteed to survive.

  When the workbook already has a sheet of that name (compared without
  regard to case, as Excel does), the new sheet takes the suffix
  `" (2)"`, `" (3)"`, and so on, as Excel names a copied sheet; the name
  is shortened first so that it stays within 31 characters. For the
  default name this is silent; a name given in `excel_sheet` is renamed
  with a warning (class `spicy_renamed_sheet`) that names the sheet
  written. A file open in Excel cannot be written: close it first.

- clipboard_delim:

  Delimiter for `output = "clipboard"` (default: `"\t"`). A cell holding
  the delimiter itself, a double quote or a line break is quoted RFC
  4180-style, so the grid survives whatever delimiter you choose.

- word_path:

  File path for `output = "word"`, ending in `".docx"`, in a directory
  that exists.

- word_template:

  Optional path to a custom .docx file used as the template for
  `output = "word"`. The template's header, footer, page size, margins,
  and named styles ("Table Caption" in particular) are honored; the
  table is appended to the template body. Useful for institutional
  templates with pre-set headers ("APA Style", "Manuscript Submission
  Template", etc.). Default `NULL` (uses flextable's stock template).

  **Customizing the caption appearance:** the table caption is tagged
  with the Word named style `"Table Caption"`. The visual rendering
  (italic / bold / color / font) follows whatever that style is set to
  in the docx template. The stock Word template renders
  `"Table Caption"` in italic, the type of the APA table title (APA
  Manual 7 section 7.11, p. 201), where the APA puts the bold table
  number on its own line above it (section 7.10, p. 200). For a
  different appearance (Nature-style bold non-italic, APA-strict 2-line
  bold-number / italic-title, etc.), edit the `"Table Caption"` style in
  a docx template and pass it via
  `word_template = "your_template.docx"`. Style-based delegation keeps
  the rendered caption consistent with the surrounding document and lets
  editorial conventions (Nature, APA-strict, journal-specific) be
  applied without modifying the call site.

- word_append:

  Logical. `FALSE` (the default) writes a new document, replacing any
  file at `word_path`. `TRUE` adds the table at the end of the file at
  `word_path`, on a new page, with its numbered caption and its note;
  the tables already there are left unchanged, and the caption numbers
  run on. Tables of different functions can share one file this way. If
  no file exists yet, it is created. `word_template` is read only when
  the file is created: given with `word_append = TRUE` for an existing
  file, it is ignored with a warning. A file open in Word cannot be
  written: close it first. Adding to an existing file needs officer
  0.7.7 or later: earlier versions drop headers and footers of a
  document they reopen.

- file:

  Optional path of a file to write the table to, rendered by tinytable,
  as `output = "tinytable"` builds it. The extension, in any case, sets
  the format: `".html"` (a web page that holds the style sheet and the
  script of tinytable, so that it opens offline), `".tex"` (LaTeX),
  `".typ"` (Typst) or `".md"` (the Pandoc Markdown the table gives in a
  knitted document: characters escaped, the minus sign, the lead-in of
  the note in italics). A file already there is replaced. The function
  then returns the path invisibly. `file` goes with `output = "default"`
  or `"tinytable"`; a `.docx` or `.xlsx` file is written by
  `output = "word"` or `"excel"`. For another format of tinytable, build
  the table with `output = "tinytable"` and pass it to
  [`tinytable::save_tt()`](https://vincentarelbundock.github.io/tinytable/man/save_tt.html).
  Default `NULL` (no file).

- verbose:

  Logical. If `TRUE`, a message (class `spicy_info`) names the
  non-numeric columns left out (default: `FALSE`).

- user_na:

  Logical. If `TRUE` (the default), declared missing values never reach
  the numeric summaries: they are excluded like `NA` and disclosed in
  the table note (`Declared missing values removed: ...`);
  declared-missing `by` values form no group. If `FALSE`, the declared
  codes are summarized as ordinary numbers. See the [Declared missing
  values](https://amaltawfik.github.io/spicy/reference/freq.html#sec-declared-missing-values)
  section of
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md).

- style:

  A journal style: a theme name (`"jama"`, `"nejm"`, `"lancet"`,
  `"annals"`, `"apa"`, `"aer"`), a
  [`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  object, or `NULL` (the default). A style only changes DEFAULTS: any
  argument you pass explicitly wins over it. Set
  `options(spicy.style = )` for document-wide scope. A theme covers
  numeric formatting, the word that opens the note and the abbreviations
  the note defines, not full editorial conformity;
  [`?spicy_style`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
  lists the exact rules each one encodes and the official document they
  come from. An unknown name is an error.

## Value

Depends on `output`:

- `"default"`: a `data.frame` of class `"spicy_continuous_table"` /
  `"spicy_table"` carrying the rendering metadata as attributes. Its
  columns are internal and can change without notice: read the numbers
  from `"data.frame"`, `"long"`,
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
  or
  [`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md).
  The object is returned visibly, so a bare `table_continuous(...)` call
  auto-prints the styled ASCII table at the console while
  `t <- table_continuous(...)` stays silent (print `t` to display the
  table). The object can be re-coerced via
  [`as.data.frame.spicy_continuous_table()`](https://amaltawfik.github.io/spicy/reference/as.data.frame.spicy_continuous_table.md)
  or piped into
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) /
  [`broom::glance()`](https://generics.r-lib.org/reference/glance.html).

- `"data.frame"`: the displayed table with its numbers, what
  [as.data.frame()](https://amaltawfik.github.io/spicy/reference/as.data.frame.spicy_continuous_table.md)
  of the default object returns: one row per printed row, the key
  columns `variable` (the column name), `label` (the label displayed for
  it) and, with `by`, `group` and `.row_role` (`"group"`, or `"missing"`
  for the group of missing `by` values), then one column per displayed
  column, in the order of the table (`"M"`, `"SD"`, `"Min"`, `"Max"`,
  `"95% CI LL"` and `"95% CI UL"`, the bounds printed under `95% CI`,
  `"n"`, `"Test"`, `"p"`, `"ES"`, `"SMD"`, the columns `show_columns`
  asks for). A cell that prints several numbers keeps the first in its
  column and the others beside it under their names in the long output:
  `df` and `df.residual` after `"Test"`, `es_ci_lower` and `es_ci_upper`
  after `"ES"` when its interval is printed, `q1` and `q3` after
  `"Mdn [Q1, Q3]"`.

- `"long"`: a plain `data.frame` with one row per `(variable x group)`
  and columns `variable`, `label`, `group` and `.group_role` (the role
  of `group`: `"group"`, or `"missing"` for the group of missing `by`
  values) when `by` is used, `mean`, `sd`, `min`, `max`, `ci_lower`,
  `ci_upper`, `median`, `q1`, `q3`, `iqr`, `med_ci_lower`,
  `med_ci_upper`, `n`, `weighted_n`. Every statistic is computed
  whatever `show_columns` displays. When `by` is used, the comparison
  columns follow (populated on the first row of each variable block
  only):

  - `test_type`: test identifier (e.g., `"welch_t"`, `"welch_anova"`,
    `"student_t"`, `"anova"`, `"wilcoxon"`, `"kruskal"`), with
    `statistic`, `df` and `df.residual` (the degrees of freedom of a t
    statistic in `df`, those of an F statistic in `df` and
    `df.residual`, as
    [`broom::glance()`](https://generics.r-lib.org/reference/glance.html)
    names them), when the test ran (for `p_value`, `statistic` or an
    effect size).

  - `p.value`: with the *p*-value only, and `p_unadjusted` under
    `p_adjust`.

  - `es_type`: effect-size identifier (`"hedges_g"`, `"eta2"`, `"r_rb"`,
    or `"epsilon2"`), `es_value`, `es_ci_lower`, `es_ci_upper` (the
    effect size and its interval).

  - `smd_type`, `smd_value`: the standardized mean difference;
    `smd_type` names the kernel the value came from: `"continuous"`
    here.

  The effect-size and SMD columns are there whether or not they were
  requested, `NA` when not, so the schema a pipeline indexes into does
  not move with an argument (the `weighted_n` rule); the test columns
  follow `p_value`.

- `"tinytable"`: a `tinytable` object.

- `"gt"`: a `gt_tbl` object.

- `"flextable"`: a `flextable` object.

- `"excel"` / `"word"`: writes to disk and returns the file path
  invisibly.

- `"clipboard"`: copies the table and returns the display `data.frame`
  invisibly.

The note opens with the sample size, as in
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
"N = 159." or, with `by`, "N = 159: Women (n = 80), Men (n = 79).", the
rows the table describes and those of each group (the group of missing
`by` values included), a row missing `by` under `drop_na = TRUE` or a
weight left out, rows rather than weights under `weights` ("N = 60
(unweighted)."), a row of zero weight left out as it is left out of
every statistic, the complete cases of each variable in its n column.
`spicy_style(sample_size = "none")` leaves the sentence out; the groups
being rows, `sample_size = "header"` keeps it as it is (see
[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)).

The missing-value disclosure (values excluded from the summaries, and
rows removed for a missing `by` value under `drop_na = TRUE`) travels
with the table on every route, not just the console: `"default"` prints
it under the ASCII table, `"tinytable"` / `"gt"` / `"flextable"` /
`"word"` carry it as a table note, `"excel"` writes it below the body,
and the default object and the data frames of `"data.frame"` / `"long"`
keep the whole note as printed, its lead-in included, in
`attr(x, "note")` (`NULL` when there is nothing to say), so a pipeline
that renders the numbers itself can still state what left the table. The
default object also keeps the title it prints in `attr(x, "title")`. On
the `"tinytable"` route the note is set one size down;
`options(spicy.note_style)` governs that (see
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)).

The Excel sheet carries the same title the console prints on its first
row; the table itself starts on row 3.

## Choosing the statistics

`show_columns` selects which statistics the table displays. The tokens,
and the column each one produces:

|  |  |  |
|----|----|----|
| Token | Column | Statistic |
| `"m"` | `M` | mean |
| `"sd"` | `SD` | standard deviation |
| `"med"` | `Mdn` | median ([`stats::median()`](https://rdrr.io/r/stats/median.html)) |
| `"iqr"` | `IQR` | interquartile *width*, `Q3 - Q1` |
| `"med_iqr"` | `Mdn [Q1, Q3]` | median and the interquartile *interval*, in one compact column |
| `"q1"` / `"q3"` | `Q1` / `Q3` | first / third quartile |
| `"min"` / `"max"` | `Min` / `Max` | extremes |
| `"ci"` | `<level>% CI LL` / `UL` | *t* confidence interval of the mean |
| `"med_ci"` | `Mdn <level>% CI LL` / `UL` | exact confidence interval of the median |
| `"n"` | `n` | valid observations |
| `"weighted_n"` | `Weighted n` | sum of weights (requires `weights`) |

The column is the header the table prints. In `output = "data.frame"`,
[as.data.frame()](https://amaltawfik.github.io/spicy/reference/as.data.frame.spicy_continuous_table.md)
and
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md),
the columns are named by their keys, the same in every display language
and style: the default header in English (`M`; `Mdn`, `Mdn [Q1, Q3]`,
`Mdn <level>% CI LL` / `UL` for the median), where the `"jama"` and
`"lancet"` styles print `Mean` and `Median`. The note under the table
defines the abbreviations these headers show, as the style in force asks
(see
[`abbreviations`](https://amaltawfik.github.io/spicy/reference/spicy_style.html#par-abbreviations)
in
[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)).

Quartiles use
[`stats::quantile()`](https://rdrr.io/r/stats/quantile.html)'s default
type 7. `"iqr"` is the width (one number, the rank mirror of `SD`);
`"med_iqr"` shows the interval with its bounds.

A character vector is displayed in the order it is written, so
`c("med", "q1", "q3", "m", "sd", "n")` puts the median first. A token
written twice counts once, where it first appears. An interval comes
after the statistic it bounds, `"ci"` after `"m"` and `"med_ci"` after
`"med"` or `"med_iqr"`: written before it, it is an error. The
per-variable list form below has no written order common to all the
variables, so its columns follow the order of the table above, which is
also the order of the default display.

## Weights

With `weights`, every displayed statistic uses the
**frequency-expansion** convention: for integer weights each statistic
equals its unweighted version computed on the data with every row
repeated `w` times (`rep(x, w)`), exactly; with all weights equal to 1
every statistic equals its unweighted sibling. The formulas, with \\W =
\sum w_i\\:

- mean: \\\sum w_i x_i / W\\;

- SD: \\\sqrt{\sum w_i (x_i - \bar{x}\_w)^2 / (W - 1)}\\;

- quantiles: type-7 positions on the cumulative-weight scale (the
  [`Hmisc::wtd.quantile()`](https://rdrr.io/pkg/Hmisc/man/wtd.stats.html)
  default algorithm);

- CI of the mean: \\\bar{x}\_w \pm t\_{W-1} \\ s_w / \sqrt{W}\\;

- `n` counts the rows used; `"weighted_n"` reports \\W\\.

These are the conventions of
[`Hmisc::wtd.mean()`](https://rdrr.io/pkg/Hmisc/man/wtd.stats.html) /
`wtd.var()` / `wtd.quantile()` (defaults),
[`matrixStats::weightedSd()`](https://rdrr.io/pkg/matrixStats/man/weightedVar.html),
and `DescTools::Quantile()`, and, for integer weights, of Stata's
`[fweight]` and SPSS's `WEIGHT BY`. With `rescale = TRUE` the weights
are normalized to sum to the number of observations first, which makes
every result invariant to the scale of the weights and makes the SD
equal Stata's `[aweight]` /
[`survey::svyvar()`](https://rdrr.io/pkg/survey/man/surveysummary.html)
value, the reading appropriate for sampling weights. Weighted-quantile
conventions genuinely differ across software (Stata interpolates
nowhere, SAS refuses analytic-weighted quantiles, the survey package
offers twelve rules); spicy states its rule here rather than leaving it
implicit.

Two deliberate refusals: the `"med_ci"` token (an order-statistic
interval with no weighted version) and, under `by`, the group tests and
effect sizes. A *t*-test printed next to weighted descriptives would
silently be unweighted. Set `p_value = FALSE` for weighted descriptives
by group, or use
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
with `weights` for weighted comparisons. Note that
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)'s
residual SD answers a different question (model-based, precision-weight
convention) and is not expected to match the descriptive SD here.

A named list applies a different selection to each variable, with
`.default` covering the variables it does not name, as in the case of a
table where a skewed variable must be reported as a median while the
others keep the mean:

    show_columns = list(
      mvpa    = c("med_iqr", "n"),
      sitting = c("med_iqr", "n"),
      .default = c("m", "sd", "n")
    )

A name that is no variable of the table warns and is left out, as in
`labels`.

The table's columns are the union of the requested tokens; a cell of a
column the variable did not ask for is left blank (structurally empty,
not an en dash, which is reserved for an undefined statistic).

The table tests what it shows. A variable displaying a median without a
mean takes the rank-based test (Wilcoxon rank-sum for two groups,
Kruskal-Wallis beyond) and the rank effect size (rank-biserial *r*,
\\\varepsilon^2\\) when `effect_size` is `"auto"`. The switch is per
variable, so a mixed table carries a rank test on its median rows and
Welch on its mean rows, and the table note names which test each
variable carries. An explicit `test` is sovereign: it applies to every
variable, with a warning naming the ones displayed as medians.

`"med_ci"` is the exact order-statistic (sign-test) confidence interval:
the tightest interval \\\[x\_{(k)}, x\_{(n-k+1)}\]\\ whose binomial
coverage still reaches `ci_level`. It is distribution-free and
deterministic (no bootstrap, no seed), and its coverage is at least
nominal, the same convention as SAS `PROC UNIVARIATE` (`CIPCTLDF`) and
`DescTools::MedianCI(method = "exact")`. Below about six observations no
interval reaches the requested level; the cells then show an en dash
rather than a false interval.

`"ci"` is the confidence interval *of the mean*: requested without `"m"`
it is dropped with a warning pointing at `"med_ci"`, and `"med_ci"`
without a displayed median is dropped likewise. When `show_columns` is
supplied it decides the `n` and CI columns on its own, and a
contradictory `show_n` / `ci` is reported.

## Tests

The omnibus test is computed only when `by` is supplied and at least two
groups remain after dropping `NA`s, with every group contributing at
least two observations. Choice of test family is driven by `test` (see
[`test`](#par-test) for the full dispatch and the underlying `stats::`
functions called). Whenever the table shows *p*-values, its note names
the test behind them ("P-values: Welch t-test.", "P-value:" when the
table shows one), each variable beside its own test when they differ. A
test shown by its statistic alone (`p_value = FALSE, statistic = TRUE`)
is named as the group comparison ("Group comparison: Welch t-test.").

## No data in a group

A variable with no observed value in a group of `by` (every value
missing there, typically a question not asked in that group) has no data
in it, which is not a missing answer. Its cells in that group show an en
dash, *n* included (`NA` in `output = "long"` and the typed view), its
rows there are not counted in the missing values of the note, the
comparison and the effect size use the groups with data (with fewer than
two, there is no test and its cell is left blank), and the note says so
("No data for X and Y in G.", X and Y the labels of the variables with
no data in group G). Without `by`, a variable with no observed value at
all is shown the same way ("No data for X."). A declared level of `by`
that no row holds keeps its count of zero, and the group of missing `by`
values is never such a group.

For model-based contrasts (heteroskedasticity-consistent SE,
cluster-robust SE, weighted contrasts, fitted means, covariate
adjustment), use
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md).

## Effect sizes

See [`effect_size`](#par-effect_size) for the dispatch table (canonical
measure for each (`test`, `n_groups`) combination) and the validation
rules applied to explicit requests.

Confidence intervals (enabled with `effect_size_ci = TRUE`) use
noncentral *F* inversion for \\\eta^2\\, the Hedges-Olkin normal
approximation for *g*, the Fisher *z*-transform for *r*, and percentile
bootstrap (2,000 replicates) for \\\varepsilon^2\\. The bootstrap bounds
depend on the random number generator state: call
[`set.seed()`](https://rdrr.io/r/base/Random.html) before the table for
reproducible \\\varepsilon^2\\ intervals (the other three CIs are
closed-form and deterministic).

For Cohen's *d*, Hays's \\\omega^2\\, and Cohen's *f*\\^2\\ (derived
from a fitted, possibly weighted
[`lm()`](https://rdrr.io/r/stats/lm.html)), use the model-based
companion
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md).

## Standardized mean difference

`smd = TRUE` adds an `SMD` column with the balance diagnostic of the
Table 1 literature, in Austin's form (Austin 2009, *Stat Med*
28:3083-3107; Austin 2011, *Multivar Behav Res* 46:399-424):

\$\$\mathrm{SMD} = \frac{\bar{x}\_1 - \bar{x}\_2}{\sqrt{(s_1^2 + s_2^2)
/ 2}}\$\$

The denominator is the root **mean of the two group variances**, each at
\\n - 1\\, not the degrees-of-freedom pooled SD. At **equal** group
sizes those two denominators are the same, so the SMD is exactly Cohen's
*d*; at unequal sizes they part company (on a 4-versus-3 split the SMD
is \\-0.51\\ and *d* is \\-0.54\\).

`effect_size = "hedges_g"`, two columns to the left, is a third number:
*g* applies the small-sample correction *J* on top of *d*, so it
**never** equals the SMD. At equal group sizes the ratio \\g /
\mathrm{SMD}\\ is exactly *J* (0.80 at *n* = 3 per group, 0.96 at *n* =
10), approaching 1 only as the sample grows. Read each for what it is;
do not recompute one from the other. (The divergence is nameable
upstream: `cobalt::col_w_smd(s.d.denom = "pooled")` reproduces this
column, `s.d.denom = "hedges"` reproduces `hedges_g`.)

Conventions, all deliberate:

- **Signed**, group 1 minus group 2 in the order the table displays the
  groups: the two groups sit side by side, so a bare magnitude would
  make the reader re-derive a direction the row already gives.
  (`tableone` publishes the magnitude; `cobalt` and `arsenal` sign it
  the other way, guessing the second level as "treated".) The threshold
  in the table note is read on \\\|\mathrm{SMD}\|\\; the column keeps
  the sign. No conditional formatting: spicy never highlights a
  threshold.

- **No confidence interval and no p-value, ever.** The SMD is a
  descriptive diagnostic; attaching an interval to it reintroduces the
  test reasoning the balance literature asks the reader to drop. This is
  not a missing feature.

- **Exactly two groups.** A `by` with three or more is refused rather
  than averaged over pairs: an average has no published reading, and it
  can sit under the usual threshold while one pair sits well over it.

- **Complete cases on the observed groups.** A `drop_na = FALSE`
  "(Missing)" group is displayed and never enters the diagnostic,
  exactly as the test and the effect size behave.

- **Independent of `p_value`.** Turning the SMD on turns nothing else
  off. The balance-table idiom is `smd = TRUE, p_value = FALSE`; you
  have to write both.

Under `weights`, the means and variances are the weighted ones the `M`
and `SD` columns already display (the frequency convention of the
[Weights](#sec-weights) section), from the same producer, so the column
cannot contradict its neighbors. One consequence follows and is
intended: a frequency weight is a number of copies, so the weighted SMD
is **not invariant to the scale of the weights** (multiplying every
weight by ten moves it, as it moves the `SD` column). `rescale = TRUE`
normalizes the weights to sum to *n*, restores scale invariance, and is
the form to use for sampling weights in a data frame. On a survey
design,
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
gives the same column from the design's means and variances.

A cell is an en-dash when the diagnostic applies but cannot be
estimated: both groups constant at different values (an infinite
standardized distance, disclosed by a warning), or a group with too
little data to have a variance (silent: the `SD` cell beside it already
says so). Two groups constant at the *same* value are perfectly balanced
and print `0.00`.

## Display conventions

Decimal alignment, *p*-value formatting, and required suggested packages
per output engine are documented under [`align`](#par-align),
[`p_digits`](#par-p_digits), and [`output`](#par-output) respectively.

Non-numeric columns are silently dropped (set `verbose = TRUE` to see
which columns were excluded). When a constant column is passed, its
statistics are reported exactly: SD is `0.00` and the CI degenerates to
`[m, m]`. An en-dash cell appears only when a statistic is undefined
(fewer than two valid observations).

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
its value label;
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md),
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
and `table_continuous()` disclose the exclusion in the table note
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

## Multiple-comparison adjustment

The p-values of a descriptive table describe: they test no prespecified
hypothesis. STROBE (explanation of item 14) advises against significance
tests in descriptive tables, hence the default `p_adjust = "none"`.

When a journal or a protocol asks for adjusted p-values anyway,
`p_adjust` applies
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) to the
family of every test in the table: one p-value per variable (one per
block in
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)),
never the rows of one variable, which share one test. `"holm"` suits a
confirmatory set of comparisons, `"BH"` a screening one;
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
lists the methods. A test that returned no p-value stays out of the
family.

The adjustment runs before any formatting, so the `p` column and its
`<.001` threshold show the adjusted values, and the table note gives the
number of tests and the method. The raw p-values stay in the object: a
`p_unadjusted` column next to the p-value column of the returned data
frames, and `col_meta$p$p_unadjusted` (with the method in `p_adjust` and
the family size in `p_adjust_m`) in
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md).
Without `by`, or with `p_value = FALSE`, the table shows no p-value to
adjust, and a `p_adjust` other than `"none"` is an error. A family that
spans several tables is adjusted by
[`p_adjust_tables()`](https://amaltawfik.github.io/spicy/reference/p_adjust_tables.md).

## Rounding

A number is rounded once, from the value R holds, to the number of
decimals displayed. An exact tie goes to the even digit: 2.5 prints as
`2`, 6.25 as `6.2` and 0.125 as `0.12`. This is rule A of ISO 80000-1
(2022, Annex B), which the standard calls generally preferable. SPSS
rounds a tie away from zero and prints `3`, `6.3` and `.13`. Few decimal
numbers are ties, because most have no exact binary form: 2.675 is held
as 2.67499999999999982 and prints as `2.67` under either rule.

## References

American Psychological Association. (2020). *Publication manual of the
American Psychological Association* (7th ed.).
[doi:10.1037/0000165-000](https://doi.org/10.1037/0000165-000)

Austin, P. C. (2009). Balance diagnostics for comparing the distribution
of baseline covariates between treatment groups in propensity-score
matched samples. *Statistics in Medicine*, 28(25), 3083-3107.
[doi:10.1002/sim.3697](https://doi.org/10.1002/sim.3697)

Austin, P. C. (2011). An introduction to propensity score methods for
reducing the effects of confounding in observational studies.
*Multivariate Behavioral Research*, 46(3), 399-424.
[doi:10.1080/00273171.2011.568786](https://doi.org/10.1080/00273171.2011.568786)

Vandenbroucke, J. P., von Elm, E., Altman, D. G., Gøtzsche, P. C.,
Mulrow, C. D., Pocock, S. J., Poole, C., Schlesselman, J. J., & Egger,
M. (2007). Strengthening the reporting of observational studies in
epidemiology (STROBE): Explanation and elaboration. *PLoS Medicine*,
4(10), e297.
[doi:10.1371/journal.pmed.0040297](https://doi.org/10.1371/journal.pmed.0040297)

## See also

[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
for the transposed shape: ONE continuous outcome across the levels of
SEVERAL groupings, one block of rows per grouping. Several outcomes
across one grouping is this function; one outcome across one or more
groupings is that one;
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)
for the model-based companion (heteroskedasticity-consistent SE,
cluster-robust SE, weighted contrasts, fitted means);
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
for categorical variables;
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) for
one-way frequency tables;
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
for two-way cross-tabulations.

Other spicy tables:
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md)

## Examples

``` r
# --- Basic usage ---------------------------------------------------------

# Default: ASCII console table.
table_continuous(
  sochealth,
  select = c(bmi, wellbeing_score)
)
#> Descriptive statistics
#> 
#>                                                    95% CI          
#>                                                 ────────────       
#>  Variable        │   M     SD     Min    Max     LL     UL     n   
#> ─────────────────┼─────────────────────────────────────────────────
#>  bmi             │ 25.93   3.72  16.00   38.90  25.72  26.14  1188 
#>  wellbeing_score │ 69.04  15.62  18.70  100.00  68.16  69.93  1200 
#> 
#> Note. N = 1200. Missing values removed: 12 for bmi. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

# Grouped by education (Welch p-value added by default).
table_continuous(
  sochealth,
  select = c(bmi, wellbeing_score),
  by = education
)
#> Warning: The group-comparison test failed for `bmi` (a two-sided formula is required); its test columns are NA.
#> ℹ Other selected variables are unaffected. For near-constant data, `test = "nonparametric"` may still be defined, or set `p_value = FALSE`.
#> Warning: The group-comparison test failed for `wellbeing_score` (a two-sided formula is required); its test columns are NA.
#> ℹ Other selected variables are unaffected. For near-constant data, `test = "nonparametric"` may still be defined, or set `p_value = FALSE`.
#> Descriptive statistics by education
#> 
#>                                                                     95% CI    
#>                                                                  ──────────── 
#>  Variable        │ Group              M     SD     Min    Max     LL     UL   
#> ─────────────────┼────────────────────────────────────────────────────────────
#>  bmi             │ Lower secondary  28.09   3.47  18.20   38.90  27.66  28.51 
#>                  │ Upper secondary  26.02   3.43  16.00   37.10  25.73  26.31 
#>                  │ Tertiary         24.39   3.52  16.00   33.00  24.04  24.74 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  wellbeing_score │ Lower secondary  57.22  15.44  18.70   97.90  55.33  59.10 
#>                  │ Upper secondary  68.97  13.62  26.70  100.00  67.82  70.12 
#>                  │ Tertiary         76.85  13.23  40.40  100.00  75.55  78.15 
#> 
#>  Variable        │ Group             n   p 
#> ─────────────────┼─────────────────────────
#>  bmi             │ Lower secondary  260  – 
#>                  │ Upper secondary  534    
#>                  │ Tertiary         394    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  wellbeing_score │ Lower secondary  261  – 
#>                  │ Upper secondary  539    
#>                  │ Tertiary         400    
#> 
#> Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539), Tertiary (n = 400). Missing values removed: 12 for bmi. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

# Test statistic alongside the p-value.
table_continuous(
  sochealth,
  select = c(bmi, wellbeing_score),
  by = education,
  statistic = TRUE
)
#> Warning: The group-comparison test failed for `bmi` (a two-sided formula is required); its test columns are NA.
#> ℹ Other selected variables are unaffected. For near-constant data, `test = "nonparametric"` may still be defined, or set `p_value = FALSE`.
#> Warning: The group-comparison test failed for `wellbeing_score` (a two-sided formula is required); its test columns are NA.
#> ℹ Other selected variables are unaffected. For near-constant data, `test = "nonparametric"` may still be defined, or set `p_value = FALSE`.
#> Descriptive statistics by education
#> 
#>                                                                     95% CI    
#>                                                                  ──────────── 
#>  Variable        │ Group              M     SD     Min    Max     LL     UL   
#> ─────────────────┼────────────────────────────────────────────────────────────
#>  bmi             │ Lower secondary  28.09   3.47  18.20   38.90  27.66  28.51 
#>                  │ Upper secondary  26.02   3.43  16.00   37.10  25.73  26.31 
#>                  │ Tertiary         24.39   3.52  16.00   33.00  24.04  24.74 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  wellbeing_score │ Lower secondary  57.22  15.44  18.70   97.90  55.33  59.10 
#>                  │ Upper secondary  68.97  13.62  26.70  100.00  67.82  70.12 
#>                  │ Tertiary         76.85  13.23  40.40  100.00  75.55  78.15 
#> 
#>  Variable        │ Group             n   Test  p 
#> ─────────────────┼───────────────────────────────
#>  bmi             │ Lower secondary  260   –    – 
#>                  │ Upper secondary  534          
#>                  │ Tertiary         394          
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  wellbeing_score │ Lower secondary  261   –    – 
#>                  │ Upper secondary  539          
#>                  │ Tertiary         400          
#> 
#> Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539), Tertiary (n = 400). Missing values removed: 12 for bmi. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

# --- Choosing the statistics --------------------------------------------

# Median and interquartile range instead of mean and SD.
table_continuous(
  sochealth,
  select = c(bmi, wellbeing_score),
  show_columns = c("med_iqr", "n")
)
#> Descriptive statistics
#> 
#>  Variable          │      Mdn [Q1, Q3]         n    
#> ───────────────────┼────────────────────────────────
#>  bmi               │  25.90 [23.40, 28.60]    1188  
#>  wellbeing_score   │  70.25 [58.90, 79.23]    1200  
#> 
#> Note. N = 1200. Missing values removed: 12 for bmi. Q1 = first quartile; Q3 = third quartile.

# Median with its exact (order-statistic) confidence interval.
table_continuous(
  sochealth,
  select = bmi,
  show_columns = c("med", "iqr", "med_ci", "n")
)
#> Descriptive statistics
#> 
#>                                   Mdn 95% CI            
#>                                ────────────────         
#>  Variable   │   Mdn     IQR      LL       UL       n    
#> ────────────┼───────────────────────────────────────────
#>  bmi        │  25.90    5.20    25.70    26.20    1188  
#> 
#> Note. N = 1200. Missing values removed: 12 for bmi. Mdn 95% CI = exact order-statistic confidence interval for the median (coverage at least 95%). IQR = interquartile range (Q3 − Q1); CI = confidence interval; LL = lower limit; UL = upper limit.

# One selection per variable. A skewed variable that a scoring
# protocol requires in median and IQR (the IPAQ case) sits next to
# variables kept in mean and SD; each row is tested the way it is
# displayed, and the note says so.
table_continuous(
  sochealth,
  select = c(bmi, life_sat_health, wellbeing_score),
  by = sex,
  show_columns = list(
    life_sat_health = c("med_iqr", "n"),
    .default = c("m", "sd", "n")
  )
)
#> Descriptive statistics by sex
#> 
#>  Variable        │ Group     M     SD      Mdn [Q1, Q3]      n     p   
#> ─────────────────┼─────────────────────────────────────────────────────
#>  bmi             │ Female  25.69   3.78                     616   .018 
#>                  │ Male    26.20   3.64                     572        
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  life_sat_health │ Female                4.00 [3.00, 5.00]  616   .233 
#>                  │ Male                  4.00 [3.00, 5.00]  576        
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  wellbeing_score │ Female  67.16  14.80                     620  <.001 
#>                  │ Male    71.05  16.23                     580        
#> 
#> Note. N = 1200: Female (n = 620), Male (n = 580). Missing values removed: 12 for bmi, 8 for life_sat_health. P-values: Welch t-test (bmi, wellbeing_score); Wilcoxon rank-sum test (life_sat_health). Q1 = first quartile; Q3 = third quartile.

# --- Effect sizes -------------------------------------------------------

# Auto-selected effect size with confidence interval (Hedges's g for
# binary `by`, eta squared for k > 2).
table_continuous(
  sochealth,
  select = wellbeing_score,
  by = sex,
  effect_size = "auto",
  effect_size_ci = TRUE
)
#> Descriptive statistics by sex
#> 
#>                                                            95% CI         
#>                                                         ────────────      
#>  Variable        │ Group     M     SD     Min    Max     LL     UL     n  
#> ─────────────────┼────────────────────────────────────────────────────────
#>  wellbeing_score │ Female  67.16  14.80  19.60  100.00  65.99  68.33  620 
#>                  │ Male    71.05  16.23  18.70  100.00  69.73  72.37  580 
#> 
#>  Variable        │ Group     p          ES [95% CI]        
#> ─────────────────┼─────────────────────────────────────────
#>  wellbeing_score │ Female  <.001  g = -0.25 [-0.36, -0.14] 
#>                  │ Male                                    
#> 
#> Note. N = 1200: Female (n = 620), Male (n = 580). P-value: Welch t-test. CI = confidence interval; LL = lower limit; UL = upper limit; ES = effect size.

# Explicit effect-size measure.
table_continuous(
  sochealth,
  select = wellbeing_score,
  by = education,
  effect_size = "eta2",
  effect_size_ci = TRUE,
  effect_size_digits = 3
)
#> Warning: The group-comparison test failed for `wellbeing_score` (a two-sided formula is required); its test columns are NA.
#> ℹ Other selected variables are unaffected. For near-constant data, `test = "nonparametric"` may still be defined, or set `p_value = FALSE`.
#> Descriptive statistics by education
#> 
#>                                                                     95% CI    
#>                                                                  ──────────── 
#>  Variable        │ Group              M     SD     Min    Max     LL     UL   
#> ─────────────────┼────────────────────────────────────────────────────────────
#>  wellbeing_score │ Lower secondary  57.22  15.44  18.70   97.90  55.33  59.10 
#>                  │ Upper secondary  68.97  13.62  26.70  100.00  67.82  70.12 
#>                  │ Tertiary         76.85  13.23  40.40  100.00  75.55  78.15 
#> 
#>  Variable        │ Group             n   p         ES [95% CI]        
#> ─────────────────┼────────────────────────────────────────────────────
#>  wellbeing_score │ Lower secondary  261  –  η² = 0.208 [0.169, 0.246] 
#>                  │ Upper secondary  539                               
#>                  │ Tertiary         400                               
#> 
#> Note. N = 1200: Lower secondary (n = 261), Upper secondary (n = 539), Tertiary (n = 400). CI = confidence interval; LL = lower limit; UL = upper limit; ES = effect size.

# --- Selection helpers --------------------------------------------------

# Regex selection.
table_continuous(
  sochealth,
  select = "^life_sat",
  regex = TRUE
)
#> Descriptive statistics
#> 
#>                                                     95% CI         
#>                                                   ──────────       
#>  Variable               │  M     SD   Min   Max    LL    UL    n   
#> ────────────────────────┼──────────────────────────────────────────
#>  life_sat_health        │ 3.55  1.25  1.00  5.00  3.48  3.62  1192 
#>  life_sat_work          │ 3.38  1.18  1.00  5.00  3.31  3.45  1192 
#>  life_sat_relationships │ 3.72  1.10  1.00  5.00  3.66  3.79  1192 
#>  life_sat_standard      │ 3.40  1.16  1.00  5.00  3.33  3.46  1192 
#> 
#> Note. N = 1200. Missing values removed: 8 for life_sat_health, 8 for life_sat_work, 8 for life_sat_relationships, 8 for life_sat_standard. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

# Pretty labels keyed by column name.
table_continuous(
  sochealth,
  select = c(bmi, life_sat_health),
  labels = c(
    bmi = "Body mass index",
    life_sat_health = "Satisfaction with health"
  )
)
#> Descriptive statistics
#> 
#>                                                           95% CI          
#>                                                        ────────────       
#>  Variable                 │   M     SD    Min    Max    LL     UL     n   
#> ──────────────────────────┼───────────────────────────────────────────────
#>  Body mass index          │ 25.93  3.72  16.00  38.90  25.72  26.14  1188 
#>  Satisfaction with health │  3.55  1.25   1.00   5.00   3.48   3.62  1192 
#> 
#> Note. N = 1200. Missing values removed: 12 for Body mass index, 8 for Satisfaction with health. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

# --- Output formats -----------------------------------------------------

# The rendered outputs below all wrap the same call:
#   table_continuous(sochealth,
#                    select = c(bmi, wellbeing_score),
#                    by = sex)
# only `output` changes. Assign each result to a variable -- some
# engines auto-print as a console-friendly text fallback inside
# the `?` help viewer.

# Wide / long data.frame (synonyms): one row per (variable x group).
table_continuous(
  sochealth,
  select = c(bmi, wellbeing_score),
  by = sex,
  output = "data.frame"
)
#>          variable           label  group .row_role        M        SD  Min
#> 1             bmi             bmi Female     group 25.68506  3.781113 16.0
#> 2             bmi             bmi   Male     group 26.19685  3.638092 16.0
#> 3 wellbeing_score wellbeing_score Female     group 67.16194 14.798488 19.6
#> 4 wellbeing_score wellbeing_score   Male     group 71.04879 16.227304 18.7
#>     Max 95% CI LL 95% CI UL   n            p
#> 1  38.9  25.38588  25.98425 616 1.760093e-02
#> 2  37.7  25.89808  26.49563 572           NA
#> 3 100.0  65.99480  68.32907 620 1.647005e-05
#> 4 100.0  69.72540  72.37219 580           NA

# \donttest{
# Rendered HTML / docx objects -- best viewed inside a
# Quarto / R Markdown document or a pkgdown article.
if (requireNamespace("tinytable", quietly = TRUE)) {
  tt <- table_continuous(
    sochealth, select = c(bmi, wellbeing_score), by = sex,
    output = "tinytable"
  )
  # A sentence of the note in Typst markup, passed unescaped by `I()`:
  # the call of a footnote, set in superscript in a Typst document.
  tt <- table_continuous(
    sochealth, select = bmi,
    note_add = I("Self-reported weight.#super[a]"),
    output = "tinytable"
  )
  tinytable::save_tt(tt, output = "typst")
}
#> [1] "#show figure: set block(breakable: false)\n#figure( // start preamble figure\n  caption: text([Descriptive statistics]),\n  kind: table, // end preamble figure\n\nblock[ // start block\n  #set par(justify: false)\n\n  #let style-dict = (\n    // tinytable style-dict after\n    \"0_1\": 0, \"1_1\": 0, \"2_1\": 0, \"0_2\": 0, \"1_2\": 0, \"2_2\": 0, \"0_3\": 0, \"1_3\": 0, \"2_3\": 0, \"0_4\": 0, \"1_4\": 0, \"2_4\": 0, \"0_5\": 0, \"1_5\": 0, \"2_5\": 0, \"0_6\": 0, \"1_6\": 0, \"2_6\": 0, \"0_7\": 0, \"1_7\": 0, \"2_7\": 0, \"0_0\": 1, \"1_0\": 1, \"2_0\": 1\n  )\n\n  #let style-array = ( \n    // tinytable cell style after\n    (align: center,),\n    (align: left,),\n  )\n\n  // Helper function to get cell style\n  #let get-style(x, y) = {\n    let key = str(y) + \"_\" + str(x)\n    if key in style-dict { style-array.at(style-dict.at(key)) } else { none }\n  }\n\n  #show table.cell: it => {\n    if style-array.len() == 0 { return it }\n    \n    let style = get-style(it.x, it.y)\n    if style == none { return it }\n    \n    let tmp = it\n    if (\"fontsize\" in style) { tmp = text(size: style.fontsize, tmp) }\n    if (\"color\" in style) { tmp = text(fill: style.color, tmp) }\n    if (\"indent\" in style and it.body != []) { tmp = pad(left: style.indent, tmp) }\n    if (\"underline\" in style) { tmp = underline(tmp) }\n    if (\"italic\" in style) { tmp = emph(tmp) }\n    if (\"bold\" in style) { tmp = strong(tmp) }\n    if (\"mono\" in style) { tmp = math.mono(tmp) }\n    if (\"strikeout\" in style) { tmp = strike(tmp) }\n    if (\"smallcaps\" in style) { tmp = smallcaps(tmp) }\n    tmp\n  }\n\n  // tinytable align-figure before\n  #let tinytable-coldata = (\n    ([Variable], [bmi],),\n    ([M], [25.93],),\n    ([SD], [3.72],),\n    ([Min], [16.00],),\n    ([Max], [38.90],),\n    ([LL], [25.72],),\n    ([UL], [26.14],),\n    ([n], [1188],),\n  )\n\n  #context layout(size => {\n    // spicy: each column measured at its place in a table\n    let spicy_n = tinytable-coldata.len()\n    let spicy_inset = measure(table(columns: 1, stroke: none, table.cell(x: 0, y: 0, []))).width\n    let spicy_blank = measure(table(columns: spicy_n, stroke: none, ..range(spicy_n).map(spicy_x => table.cell(x: spicy_x, y: 0, [])))).width\n    let spicy_width(spicy_x, spicy_col, spicy_least) = {\n      let spicy_t = table(columns: spicy_n, stroke: none, ..spicy_col.enumerate().map(((spicy_k, spicy_cell)) => table.cell(x: spicy_x, y: spicy_k + 1, spicy_cell)))\n      measure(if spicy_least { show \" \": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_inset\n    }\n    let tinytable-naturals = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => spicy_width(spicy_x, spicy_col, false))\n    // spicy: a column-group label wider than its columns widens them\n    let spicy_spans = ((5, 6, 0, [95% CI]),)\n    let spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, spicy_least) = {\n      let spicy_span = spicy_to - spicy_from + 1\n      let spicy_t = table(columns: spicy_n, stroke: none, table.cell(x: spicy_from, y: spicy_row, colspan: spicy_span, spicy_label))\n      measure(if spicy_least { show \" \": linebreak(); spicy_t } else { spicy_t }).width - spicy_blank + spicy_span * spicy_inset\n    }\n    for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {\n      let spicy_span = spicy_to - spicy_from + 1\n      let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, false)\n      let spicy_have = tinytable-naturals.slice(spicy_from, spicy_to + 1).sum()\n      if spicy_need > spicy_have {\n        for k in range(spicy_from, spicy_to + 1) {\n          tinytable-naturals.at(k) += (spicy_need - spicy_have) / spicy_span\n        }\n      }\n    }\n    // spicy: a table wider than the space shrinks by the role of its columns\n    let spicy_hyphen = false\n    let spicy_wide = false\n    if tinytable-naturals.sum() > size.width {\n      let spicy_nat = tinytable-naturals\n      let spicy_floor = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) =>\n        calc.min(spicy_width(spicy_x, spicy_col, true), spicy_nat.at(spicy_x)))\n      for (spicy_from, spicy_to, spicy_row, spicy_label) in spicy_spans {\n        let spicy_span = spicy_to - spicy_from + 1\n        let spicy_need = spicy_span_width(spicy_from, spicy_to, spicy_row, spicy_label, true)\n        let spicy_have = spicy_floor.slice(spicy_from, spicy_to + 1).sum()\n        if spicy_need > spicy_have {\n          for k in range(spicy_from, spicy_to + 1) {\n            spicy_floor.at(k) = calc.min(spicy_nat.at(k), spicy_floor.at(k) + (spicy_need - spicy_have) / spicy_span)\n          }\n        }\n      }\n      let spicy_two = range(spicy_n).map(spicy_k => (spicy_nat.at(spicy_k) + spicy_floor.at(spicy_k)) / 2)\n      let spicy_three = range(spicy_n).map(spicy_k => (spicy_nat.at(spicy_k) + 2 * spicy_floor.at(spicy_k)) / 3)\n      let spicy_sum(spicy_cols, spicy_w) = spicy_cols.map(spicy_k => spicy_w.at(spicy_k)).sum(default: 0pt)\n      let spicy_fit(spicy_cols, spicy_target, spicy_low, spicy_high) = {\n        if spicy_sum(spicy_cols, spicy_high) <= spicy_target {\n          return spicy_cols.map(spicy_k => spicy_high.at(spicy_k))\n        }\n        let spicy_at(spicy_t) = spicy_cols.map(spicy_k =>\n          calc.max(spicy_low.at(spicy_k), calc.min(spicy_high.at(spicy_k), spicy_t)))\n        let spicy_lo = 0pt\n        let spicy_hi = calc.max(..spicy_cols.map(spicy_k => spicy_high.at(spicy_k)))\n        for _ in range(30) {\n          let spicy_mid = (spicy_lo + spicy_hi) / 2\n          if spicy_at(spicy_mid).sum() > spicy_target { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }\n        }\n        spicy_at(spicy_lo)\n      }\n      let spicy_stub = if 1 > 0 and 1 < spicy_n { 1 } else { 0 }\n      let spicy_s = range(0, spicy_stub)\n      let spicy_d = range(spicy_stub, spicy_n)\n      let spicy_room = size.width\n      let spicy_three_s = spicy_sum(spicy_s, spicy_three)\n      let spicy_two_s = spicy_sum(spicy_s, spicy_two)\n      let spicy_floor_s = spicy_sum(spicy_s, spicy_floor)\n      let spicy_nat_d = spicy_sum(spicy_d, spicy_nat)\n      let spicy_two_d = spicy_sum(spicy_d, spicy_two)\n      let spicy_floor_d = spicy_sum(spicy_d, spicy_floor)\n      if spicy_room - spicy_nat_d >= spicy_three_s {\n        tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_nat_d, spicy_three, spicy_nat) + spicy_d.map(spicy_k => spicy_nat.at(spicy_k))\n      } else if spicy_room - spicy_two_d >= spicy_three_s {\n        let spicy_data = spicy_d.map(spicy_k => spicy_nat.at(spicy_k))\n        let spicy_order = range(spicy_d.len()).sorted(key: spicy_i =>\n          spicy_two.at(spicy_d.at(spicy_i)) - spicy_nat.at(spicy_d.at(spicy_i)))\n        for spicy_i in spicy_order {\n          if spicy_room - spicy_data.sum(default: 0pt) >= spicy_three_s { break }\n          spicy_data.at(spicy_i) = spicy_two.at(spicy_d.at(spicy_i))\n        }\n        tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_data.sum(default: 0pt), spicy_three, spicy_nat) + spicy_data\n      } else if spicy_room - spicy_floor_d >= spicy_two_s {\n        tinytable-naturals = spicy_s.map(spicy_k => spicy_two.at(spicy_k)) + spicy_fit(spicy_d, spicy_room - spicy_two_s, spicy_floor, spicy_two)\n      } else if spicy_room - spicy_floor_d >= spicy_three_s {\n        let spicy_data = spicy_fit(spicy_d, spicy_room - spicy_three_s, spicy_floor, spicy_two)\n        tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_data.sum(default: 0pt), spicy_three, spicy_two) + spicy_data\n      } else if spicy_room - spicy_floor_d >= spicy_floor_s {\n        tinytable-naturals = spicy_fit(spicy_s, spicy_room - spicy_floor_d, spicy_floor, spicy_two) + spicy_d.map(spicy_k => spicy_floor.at(spicy_k))\n      } else {\n        // spicy: steps 6 and 7, no data column under the width of its cells\n        let spicy_hyph(spicy_c, spicy_w) = measure(width: spicy_w - spicy_inset, text(hyphenate: true, spicy_c)).width < spicy_w - spicy_inset - 0.01pt\n        let spicy_low = tinytable-coldata.enumerate().map(((spicy_x, spicy_col)) => {\n          let spicy_lo = spicy_inset\n          let spicy_hi = spicy_floor.at(spicy_x)\n          while spicy_hi - spicy_lo > 0.5pt {\n            let spicy_mid = (spicy_lo + spicy_hi) / 2\n            if spicy_hyph(spicy_col.first(), spicy_mid) { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }\n          }\n          calc.min(spicy_floor.at(spicy_x), calc.max(spicy_hi, spicy_width(spicy_x, ([],) + spicy_col.slice(1), false)))\n        })\n        spicy_hyphen = true\n        if spicy_room - spicy_sum(spicy_d, spicy_low) >= spicy_floor_s {\n          tinytable-naturals = spicy_s.map(spicy_k => spicy_floor.at(spicy_k)) + spicy_fit(spicy_d, spicy_room - spicy_floor_s, spicy_low, spicy_floor)\n        } else {\n          tinytable-naturals = spicy_s.map(spicy_k => spicy_floor.at(spicy_k)) + spicy_d.map(spicy_k => spicy_low.at(spicy_k))\n          size.width = tinytable-naturals.sum()\n          spicy_wide = true\n        }\n      }\n      // spicy: steps 2 to 4, each data column at its narrowest width for its lines\n      if spicy_room - spicy_nat_d < spicy_three_s and spicy_room - spicy_floor_d >= spicy_three_s {\n        let spicy_height(spicy_k, spicy_w) = measure(table(columns: range(spicy_k).map(_ => 0pt) + (spicy_w,), stroke: none, ..tinytable-coldata.at(spicy_k).enumerate().map(((spicy_i, spicy_cell)) => table.cell(x: spicy_k, y: spicy_i + 1, spicy_cell)))).height\n        let spicy_least(spicy_k, spicy_lo, spicy_hi, spicy_h) = {\n          if spicy_height(spicy_k, spicy_lo) <= spicy_h { return spicy_lo }\n          while spicy_hi - spicy_lo > 0.5pt {\n            let spicy_mid = (spicy_lo + spicy_hi) / 2\n            if spicy_height(spicy_k, spicy_mid) <= spicy_h { spicy_hi = spicy_mid } else { spicy_lo = spicy_mid }\n          }\n          spicy_hi\n        }\n        let spicy_next(spicy_k, spicy_w) = {\n          let spicy_h = spicy_height(spicy_k, spicy_w) - 1pt\n          if spicy_w < spicy_nat.at(spicy_k) and spicy_height(spicy_k, spicy_nat.at(spicy_k)) <= spicy_h { spicy_least(spicy_k, spicy_w, spicy_nat.at(spicy_k), spicy_h) }\n        }\n        let spicy_w = tinytable-naturals\n        for spicy_k in spicy_d.filter(spicy_k => spicy_floor.at(spicy_k) < spicy_w.at(spicy_k) and spicy_w.at(spicy_k) < spicy_nat.at(spicy_k)) {\n          spicy_w.at(spicy_k) = spicy_least(spicy_k, spicy_floor.at(spicy_k), spicy_w.at(spicy_k), spicy_height(spicy_k, spicy_w.at(spicy_k)))\n        }\n        spicy_w = spicy_fit(spicy_s, spicy_room - spicy_sum(spicy_d, spicy_w), spicy_w, spicy_nat) + spicy_d.map(spicy_k => spicy_w.at(spicy_k))\n        let spicy_gain = if spicy_sum(spicy_s, spicy_w) < spicy_sum(spicy_s, spicy_nat) { () } else { spicy_d.map(spicy_k => spicy_next(spicy_k, spicy_w.at(spicy_k))) }\n        while spicy_gain.len() > 0 {\n          let spicy_ok = range(spicy_d.len()).filter(spicy_i => spicy_gain.at(spicy_i) != none and spicy_gain.at(spicy_i) - spicy_w.at(spicy_d.at(spicy_i)) <= spicy_room - spicy_w.sum())\n          if spicy_ok.len() == 0 { break }\n          let spicy_i = spicy_ok.sorted(key: spicy_i => spicy_gain.at(spicy_i) - spicy_w.at(spicy_d.at(spicy_i))).first()\n          spicy_w.at(spicy_d.at(spicy_i)) = spicy_gain.at(spicy_i)\n          spicy_gain.at(spicy_i) = spicy_next(spicy_d.at(spicy_i), spicy_gain.at(spicy_i))\n        }\n        tinytable-naturals = spicy_w\n      }\n    }\n    show table.cell: it => if spicy_hyphen and it.y <= 1 { set text(hyphenate: true); it } else { it }\n    show: it => if spicy_wide { align(left, it) } else { it }\n    let tinytable-total = calc.min(tinytable-naturals.sum(), size.width)\n    block(width: tinytable-total)[\n\n  #table( // tinytable table start\n    columns: tinytable-naturals.map(w => w.pt() * 1fr),\n    stroke: none,\n    rows: auto,\n    align: (x, y) => {\n      let style = get-style(x, y)\n      if style != none and \"align\" in style { style.align } else { left }\n    },\n    fill: (x, y) => {\n      let style = get-style(x, y)\n      if style != none and \"background\" in style { style.background }\n    },\n table.hline(y: 1, start: 5, end: 7, stroke: 0.06em),\n table.hline(y: 2, start: 0, end: 8, stroke: 0.06em),\n table.hline(y: 3, start: 0, end: 8, stroke: 0.06em),\n table.hline(y: 0, start: 0, end: 8, stroke: 0.06em),\n    // tinytable lines before\n\n    // tinytable header start\n    table.header(\n      repeat: true,\n[ ], [ ], [ ], [ ], [ ], table.cell(colspan: 2, align: center)[95% CI], [ ],\n[Variable], [M], [SD], [Min], [Max], [LL], [UL], [n],\n    ),\n    // tinytable header end\n\n    // tinytable cell content after\n[bmi], [25.93], [3.72], [16.00], [38.90], [25.72], [26.14], [1188],\n\n    // tinytable footer after\n\n    table.footer(\n      repeat: false,\n      // tinytable notes after\n    table.cell(align: left, colspan: 8, text(size: 0.9em, [#emph[Note.] N \\= 1200. Missing values removed: 12 for bmi. Self-reported weight.#super[a] CI \\= confidence interval of the mean; LL \\= lower limit; UL \\= upper limit.])),\n    ),\n    \n\n  ) // end table\n\n  ]\n  })\n\n  // tinytable align-figure after\n\n] // end block\n) // end figure"
if (requireNamespace("gt", quietly = TRUE)) {
  tbl <- table_continuous(
    sochealth, select = c(bmi, wellbeing_score), by = sex,
    output = "gt"
  )
}
if (requireNamespace("flextable", quietly = TRUE)) {
  ft <- table_continuous(
    sochealth, select = c(bmi, wellbeing_score), by = sex,
    output = "flextable"
  )
}

# Excel and Word: write to a temporary file.
if (requireNamespace("openxlsx2", quietly = TRUE)) {
  tmp <- tempfile(fileext = ".xlsx")
  table_continuous(
    sochealth, select = c(bmi, wellbeing_score), by = sex,
    output = "excel", excel_path = tmp
  )
  unlink(tmp)
}
if (
  requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)
) {
  tmp <- tempfile(fileext = ".docx")
  table_continuous(
    sochealth, select = c(bmi, wellbeing_score), by = sex,
    output = "word", word_path = tmp
  )
  unlink(tmp)
}
# }

if (FALSE) { # \dontrun{
# Clipboard: writes to the system clipboard.
table_continuous(
  sochealth, select = c(bmi, wellbeing_score), by = sex,
  output = "clipboard"
)
} # }
```
