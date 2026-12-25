# Categorical summary table from a survey design

The design twin of
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
counts and estimated percentages of categorical variables computed from
a [`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
or
[`survey::as.svrepdesign()`](https://rdrr.io/pkg/survey/man/as.svrepdesign.html)
object instead of a data frame.

Every statistic is survey's.
[`survey::svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html)
estimates the percentages and their design effects,
[`survey::svyciprop()`](https://rdrr.io/pkg/survey/man/svyciprop.html)
their confidence intervals, and
[`survey::svychisq()`](https://rdrr.io/pkg/survey/man/svychisq.html)
tests the association, Rao-Scott corrected and referred to the design
degrees of freedom.

## Usage

``` r
table_categorical_svy(
  design,
  select = tidyselect::everything(),
  by = NULL,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  levels_keep = NULL,
  factor_levels = c("observed", "all"),
  include_total = TRUE,
  drop_na = FALSE,
  proportion_ci = FALSE,
  ci_method = c("logit", "likelihood", "asin", "beta", "mean", "xlogit", "wilson"),
  ci_level = 0.95,
  chisq_statistic = c("F", "Chisq", "Wald", "adjWald", "saddlepoint"),
  deff = FALSE,
  df = NULL,
  p_value = NULL,
  p_adjust = "none",
  smd = FALSE,
  percent_base = c("valid", "total"),
  percent_digits = 1,
  p_digits = 3,
  effect_size_digits = 2,
  decimal_mark = ".",
  align = c("decimal", "center", "right"),
  note = NULL,
  note_add = NULL,
  note_source = NULL,
  output = c("default", "data.frame", "long", "tinytable", "gt", "flextable", "excel",
    "clipboard", "word"),
  indent_text = "  ",
  indent_text_excel_clipboard = strrep(" ", 6),
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  user_na = TRUE,
  style = NULL
)
```

## Arguments

- design:

  A survey design:
  [`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
  or
  [`survey::as.svrepdesign()`](https://rdrr.io/pkg/survey/man/as.svrepdesign.html).

- select:

  Columns to tabulate, as a tidyselect expression on the design's
  variables. When omitted, every categorical column of the design
  (factor, character, logical, and labelled columns), as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md);
  an explicit `select` is taken verbatim, so a numeric-coded variable
  can still be tabulated by naming it. The design's own columns are not
  variables to describe: its sampling weights, replicate weights,
  cluster identifiers (every stage, unless each cluster of a one-stage
  design is a single observation) and finite population corrections.
  [`everything()`](https://tidyselect.r-lib.org/reference/everything.html)
  and the other selection helpers skip them, and naming one, or giving
  its position, is an error;
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  describes it from the data. Strata stay variables, since a
  stratification variable such as a region is often one of interest.
  These columns are read from the design object. A design made by
  [`survey::as.svrepdesign()`](https://rdrr.io/pkg/survey/man/as.svrepdesign.html)
  records none of them, and one made by
  [`survey::svrepdesign()`](https://rdrr.io/pkg/survey/man/svrepdesign.html)
  names its sampling weights only in its call, as a formula, until
  [`subset()`](https://rdrr.io/r/base/subset.html),
  [`update()`](https://rdrr.io/r/stats/update.html), `postStratify()`,
  `calibrate()`, `rake()` or `trimWeights()` replaces the call: leave
  such a column out with a negation (`select = !w`).

- by:

  A single grouping column: one column block per level, in the order of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  (a factor's levels, any other column sorted: text in the C locale,
  `FALSE` before `TRUE`, numbers ascending), the order the levels of
  each variable follow too.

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

- levels_keep:

  Levels to keep, as a character vector (all variables) or a named list
  (per variable). A declared level with no observation that it names is
  shown with a count of 0, whatever `factor_levels` says.

- factor_levels:

  Character. Controls how factor and labelled values are displayed in
  the table, as in
  [`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md).
  `"observed"` (the default; matches Stata's `tab` and SPSS
  `FREQUENCIES`, which both list only values present in the data) shows
  only levels present in the data. `"all"` keeps every declared level,
  including unused ones, which appear with `n = 0` and a percentage of 0
  (in every column under `by`). A character or logical column declares
  no level. The rows of unused levels are displayed only: they change no
  percentage of the other rows and no test, which runs on the observed
  levels. Under `proportion_ci = TRUE`, an unused level gets the exact
  interval of a percentage of 0, the one a group that does not observe a
  level gets.

- include_total:

  Add a `Total` column block with the whole design's percentages
  (default `TRUE`, only with `by`). A group displayed with the label of
  that block is an error, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).

- drop_na:

  Drop missing values. A table that counts shows them by default, the
  rule of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
  `FALSE` (the default) shows them as a `(Missing)` level, and a level
  displayed with that label beside them is an error, as there. Under the
  default `percent_base = "valid"`, that row shows their count and no
  percentage. Shown or dropped, they never enter the test: the p-value
  is computed on the complete cases either way, which is the convention
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
  applies. Dropped, they are counted in the note, `by` last: a missing
  `by` takes the observation out of every variable of the table, a
  missing value only out of its own variable. Under `drop_na = TRUE`, a
  `by` that no observation holds is an error (class
  `spicy_invalid_data`).

- proportion_ci:

  Add the confidence interval of each percentage.

- ci_method:

  Interval method passed to
  [`survey::svyciprop()`](https://rdrr.io/pkg/survey/man/svyciprop.html):
  `"logit"` (default), `"likelihood"`, `"asin"`, `"beta"`, `"mean"`,
  `"xlogit"` or `"wilson"`. `"logit"` and `"likelihood"` fit a logistic
  regression, which does not allow negative weights: where the weights
  of a domain change sign, as linear calibration can make them, its
  intervals are not reported, the note says so and the call warns
  (`spicy_negative_weights_no_ci`). The five other methods accept
  negative weights.

- ci_level:

  Confidence level of the intervals of `proportion_ci` (default `0.95`):
  a number strictly between 0 and 1.

- chisq_statistic:

  Statistic for
  [`survey::svychisq()`](https://rdrr.io/pkg/survey/man/svychisq.html):
  `"F"` (default), `"Chisq"`, `"Wald"`, `"adjWald"` or `"saddlepoint"`.
  `"saddlepoint"` is refused on a replicate-weights design: survey
  computes its p-value without the denominator degrees of freedom there,
  so it comes out too small.

- deff:

  Show the design effect of each percentage: `FALSE` (default), `TRUE`
  or `"replace"`.

- df:

  Degrees of freedom for the intervals. `NULL` (default) uses
  [`survey::degf()`](https://rdrr.io/pkg/survey/man/svychisq.html) on
  each domain. It does not reach the test:
  [`survey::svychisq()`](https://rdrr.io/pkg/survey/man/svychisq.html)
  has no `df` argument, so the Rao-Scott reference distribution keeps
  the design's own degrees of freedom and the note says so.

- p_value:

  Show the p-value column (defaults to `TRUE` with `by`). A variable
  whose complete cases include negatively weighted rows is not tested:
  the Rao-Scott correction is a function of the design variance, which
  is not defined when the weights change sign. Its percentages are still
  reported, the note says which tests were withheld, and the call warns
  (`spicy_negative_weights_no_test`).

- p_adjust:

  Multiple-comparison adjustment of the p-value column, applied to the
  family of every test in the table (one design-based p-value per
  variable; a withheld test stays out). One of `"none"` (default),
  `"holm"`, `"hochberg"`, `"hommel"`, `"bonferroni"`, `"BH"` / `"fdr"`,
  or `"BY"`, as in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
  delegated to
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Needs
  `by` and the p-value column. See [Multiple-comparison
  adjustment](#sec-multiple-comparison-adjustment).

- smd:

  Logical. If `TRUE`, adds an `SMD` column holding the standardized mean
  difference between the two groups of `by`, from the design's
  proportions, on the variable row beside `p`. Requires exactly two
  groups. Signed for a two-category variable (group 1 minus group 2 on
  the second category), unsigned for three or more; the table note
  states the direction. No confidence interval and no p-value. See
  [Standardized mean difference](#sec-standardized-mean-difference)
  below. Defaults to `FALSE`.

- percent_base:

  The base of the percentages of a variable whose missing values the
  `(Missing)` row shows (`drop_na = FALSE`), as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).
  `"valid"` (the default) estimates them on the domain of the observed
  values of the variable, as `survey::svymean(na.rm = TRUE)` does: the
  levels sum to 100, and the `(Missing)` row shows its count and no
  percentage, interval or design effect (blank cells, `NA` in the data
  frames and in
  [tidy()](https://amaltawfik.github.io/spicy/reference/tidy.spicy_categorical_svy_table.md)).
  The intervals keep the degrees of freedom of their block, as under
  `drop_na = TRUE`. `"total"` estimates them on every row, the
  `(Missing)` row included, as this function did up to 0.14.1. Under
  `by`, the base is the observed values of each domain, the `Total`
  block and the column of missing `by` values included. The test runs on
  the complete cases whatever the base. Without missing values to show
  (`drop_na = TRUE`, or a variable with none) the two bases give the
  same percentages. Unique abbreviations are accepted (`"v"`, `"t"`).

- percent_digits:

  Number of digits for percentages in report outputs. Defaults to `1`. A
  whole number: a fraction is an error, as for every `*_digits`
  argument.

- p_digits:

  Integer \>= 1. Number of decimal places used to render *p*-values in
  the `p` column (default: `3`, the APA Publication Manual standard).
  Both the displayed precision and the small-*p* threshold derive from
  this argument: `p_digits = 3` prints `.045` and `<.001`;
  `p_digits = 4` prints `.0451` and `<.0001`. Leading zeros are always
  stripped, following APA convention.

- effect_size_digits:

  Number of digits for the SMD, as for the effect sizes of the other
  table functions (this table has no association measure). Defaults to
  `2`.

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

  Horizontal alignment of the numeric columns: `"decimal"` (the
  default), `"center"` or `"right"`, as in
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  whose rendering engines this table shares, its Excel output included.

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

  One of `"default"`, `"data.frame"`, `"long"`, or a rendering engine:
  `"tinytable"`, `"gt"`, `"flextable"`, `"excel"`, `"clipboard"`,
  `"word"`. `"data.frame"` is the displayed table with its numbers,
  `"long"` one row per variable, level and group, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md);
  see [Value](#sec-value).

- indent_text:

  Prefix used for modality labels in report table building. Defaults to
  `" "` (two spaces).

- indent_text_excel_clipboard:

  Stronger indentation used in Excel and clipboard exports. Defaults to
  six non-breaking spaces.

- excel_path:

  Path for `output = "excel"`, ending in `".xlsx"`, in a directory that
  exists. Defaults to `NULL`. A file already at that path is replaced,
  unless `excel_append = TRUE`.

- excel_sheet:

  Sheet name for Excel export. `NULL` (the default) uses
  `"Categorical"`. A name Excel does not accept (empty or blank, longer
  than 31 characters, holding one of `[ ] : * ? /`, a backslash or a
  control character such as a tab, starting or ending with an
  apostrophe, or `"History"`) is an error.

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

  Delimiter for clipboard text export. Defaults to `"\t"`. A cell
  holding the delimiter itself, a double quote or a line break is quoted
  RFC 4180-style, so the grid survives whatever delimiter you choose.

- word_path:

  File path for `output = "word"`, ending in `".docx"`, in a directory
  that exists. Defaults to `NULL`.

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

- user_na:

  Logical. If `TRUE` (the default), declared missing values in the row
  variables and in `by` are treated as missing: they join the
  `"(Missing)"` level under `drop_na = FALSE`, and under
  `drop_na = TRUE` they are removed with a dedicated disclosure line
  (`Declared missing values removed: ...`). If `FALSE`, the declared
  codes stay valid categories. See the [Declared missing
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

- `"default"`: a `spicy_categorical_svy_table` (a `data.frame` subclass,
  with the parent class `"spicy_table"`), printed when the call is bare;
  its columns are the table's compute frame, internal and liable to
  change without notice, and the display frame and the typed view are
  attached.

- `"data.frame"`: the displayed table with its numbers, what
  [as.data.frame()](https://amaltawfik.github.io/spicy/reference/as.data.frame.spicy_categorical_svy_table.md)
  of the default object returns: one row per printed row (the header row
  of each variable, which carries its *p*-value, then its levels), the
  key columns `variable` (the column name), `label` (the label
  displayed), `level` and `.row_role` (`"factor_header"`, `"level"`, or
  `"missing"` on the row of missing values the table adds), then one
  column per displayed column, in their order, the name of a column of a
  block joining the block printed above it to the header printed under
  it: per block of `by` (and the `Total` margin) `<group> n`,
  `<group> %`, with `proportion_ci` the interval bounds
  `<group> 95% CI LL` and `<group> 95% CI UL` (the level of `ci_level`,
  as printed), with `deff` `<group> DEff`, then `p`, and last `SMD` with
  `smd = TRUE`. Without `by`, the columns of the one block are `n`, `%`,
  ...

- `"long"`: one row per variable, level and group, in the order of the
  table, with `variable`, `label`, `level`, `.row_role` (the role of
  `level`: `"level"`, or `"missing"`), with `by` `group`, `.group_role`
  (the role of `group`: `"group"`, `"missing"` for the column of missing
  `by` values, or `"total"`) and `total` (`TRUE` on the rows of the
  margin), then `n` (observed), `pct` (the estimated percentage),
  `ci_lower`, `ci_upper` (its interval, `NA` without `proportion_ci`),
  `deff` (`NA` without `deff`), and, with `by` and the *p*-value,
  `test_type` (the statistic of
  [`survey::svychisq()`](https://rdrr.io/pkg/survey/man/svychisq.html),
  `chisq_statistic`), `p.value` and, under `p_adjust`, `p_unadjusted`;
  with `by`, `smd_type` (`"binary"` or `"multinomial"`, the kernel the
  value came from) and `smd_value`, `NA` unless `smd = TRUE`, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).

- `"tinytable"`, `"gt"`, `"flextable"`: the rendered table.

- `"excel"` / `"word"`: writes the file and returns its path invisibly.

- `"clipboard"`: copies the table and returns the display `data.frame`
  invisibly.

The default object and the two data frames carry the whole note as
printed, its lead-in included, in `attr(x, "note")`, and the base of
their percentages in `attr(x, "percent_base")`, `"valid"` or `"total"`
(see [`percent_base`](#par-percent_base)). The default object also keeps
the title the console prints, in `attr(x, "title")`.
[tidy()](https://amaltawfik.github.io/spicy/reference/tidy.spicy_categorical_svy_table.md)
reports the proportions between 0 and 1.

## What the columns are

`n` is the *observed* count: the number of rows in the sample, not an
estimated population size. `%` is the estimated percentage *within* its
column: without `by` it is the distribution of the variable in the
population, with `by` the distribution inside that domain, on the
observed values of the variable unless `percent_base = "total"`. The
table note gives the sample size (the rows of non-zero weight, which the
`n` columns count, as
[`survey::unwtd.count()`](https://rdrr.io/pkg/survey/man/svyby.html)
does) and the estimated population together, because neither alone tells
the reader what they are looking at.
`spicy_style(sample_size = "header")` heads each domain with its
unweighted count as well, "E (n = 144)", the Total column with N, and
keeps that sentence; `sample_size = "none"` leaves it out (see
[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)).

`proportion_ci = TRUE` adds the interval of each percentage. `ci_method`
chooses among the seven
[`survey::svyciprop()`](https://rdrr.io/pkg/survey/man/svyciprop.html)
offers; the default `"logit"` is bounded inside 0 to 100, which the Wald
interval (`"mean"`) is not. The percentage itself always comes from
[`survey::svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html),
so it does not move when `ci_method` does.

A percentage of 0 or 100 has no design-based interval: its estimated
variance is zero. Whatever `ci_method`, such a cell gets the exact
binomial (Clopper-Pearson) interval on the unweighted count of its
column, with no degrees-of-freedom factor. This is the rule of Korn and
Graubard (1998, p. 194) for an estimate of 0, which the NCHS data
presentation standards for proportions apply to its complement as well
(Parker et al. 2017, pp. 2-3). The note says so when such a cell is
shown.

A cell that survey cannot estimate, most often because a stratum holds a
single primary sampling unit under its default
`options(survey.lonely.psu = "fail")`, shows a dash: the function warns
once, quoting survey's messages (class `spicy_svy_estimation_failed`),
and the note says what the dash means. A warning of survey's own, such
as the one on a stratum with a single primary sampling unit in a domain
under `options(survey.adjust.domain.lonely = TRUE)`, is said once per
table, with the number of times survey raised it.

## The test

`svychisq()` with `chisq_statistic = "F"` (the default) is the Pearson
chi-square with the Rao-Scott second-order correction, referred to
F(ndf, `survey::degf(design)`). It is survey's own default and the one
Stata's `svy: tabulate` reports. The design-based test has no exact
counterpart, so the switch to Fisher's exact test that `test` makes in
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
when an expected count is below 5 has no equivalent here.

It runs on the *complete cases* of the two variables, and on their
observed levels: a `(Missing)` row and a declared-but-unobserved level
are descriptive, and neither belongs to the null hypothesis. The p-value
is therefore the same whether `drop_na` shows those rows or removes
them, and the intervals beside it describe the same domain: the two
families test the same table.

`"Chisq"` shows the p-value only: survey adjusts the statistic in the
`"F"` branch and only the p-value in the `"Chisq"` one, so the statistic
there is not the one the p-value came from. `"Wald"`, `"adjWald"` and
`"saddlepoint"` are available; `"lincom"` and `"wls-score"` are refused,
the first because its integration is documented as failing in the far
tail (`?pchisqsum`), the second because it has no reporting convention
here.

## Groups with no data

As in
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
a variable with no observed value in a group of `by` that holds sampled
rows, typically a question not asked in that group, has no data there,
which is not a missing answer. Its cells in that group show an en dash
(`NA` in the data frames, in
[tidy()](https://amaltawfik.github.io/spicy/reference/tidy.spicy_categorical_svy_table.md)
and in
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)),
and its rows there are left out of everything computed for that
variable: the missing values the note counts, the `Total` block, the
`(Missing)` row and the test. A variable left with fewer than two groups
with data, or observed at one level, is not tested: its `p` cell shows
the dash, the undefined cell. The note says "No data for X in G.", in
one sentence for the variables with no data in the same groups ("No data
for X and Y in G."). Without `by`, a variable with no observed value at
all keeps its declared levels (its one row when it declares none) with
the dash, and the note says "No data for X."

## Standardized mean difference

`smd = TRUE` adds the `SMD` column of
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
on the variable row beside `p`: the Bernoulli form for two categories,
signed group 1 minus group 2 on the second category, and the
multivariate form of Yang and Dalton (2012) for three or more, an
unsigned distance. The proportions are the design's, \\\sum w 1\[x = l\]
/ \sum w\\ in each domain, the point estimate of
[`survey::svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html).
A profile of proportions does not depend on the scale of the weights, so
the value is the one `table_categorical(weights = )` gives with the same
weights, and the one of `tableone::svyCreateTableOne(smd = TRUE)`. The
strata and the clusters of the design do not change it.

The rules are those of
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md):
exactly two groups in `by`, the observed levels the table displays
(three or more are refused); complete cases, so a `(Missing)` row or
column is displayed and never enters the diagnostic; the kernel chosen
by the number of declared categories; a group with no data for the
variable leaves the cell undefined; two groups with no category in
common, or each constant on a different one, have an infinite
standardized distance, an undefined cell and a warning. No interval and
no p-value. The value is rounded with `effect_size_digits` and keeps its
leading zero.

## Stability

This function is **stabilizing** in the sense
[`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md)
defines: the names of its design-specific arguments may still be
tightened before 1.0, with a `NEWS.md` entry, but the behavior does not
change silently. It was experimental through 0.13; the shape of the
table has held across the cycle, so it now moves on the parent family's
clock rather than its own. The numbers themselves are survey's and do
not move with it.

## What is absent, and why

`weights` and `rescale` (the weighting *is* the design). `correct`
(Yates), `simulate_p` and `simulate_B`, which have no meaning once the
reference distribution is Rao-Scott's. `percent`, not yet: a row
percentage is estimated within its level, a domain of its own, so every
level of every variable would bring its own degrees of freedom,
intervals and design effects. And the association measures: Cramér's V,
phi, tau-b/c, gamma, Somers' D and lambda have no established
design-based variance, and the intervals
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
gives them assume simple random sampling. The design-based measure of
association here is the Rao-Scott test in the `p` column; for an effect
size, model it with `table_regression(survey::svyglm(...))`.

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

Korn, E. L., & Graubard, B. I. (1998). Confidence intervals for
proportions with small expected number of positive counts estimated from
survey data. *Survey Methodology*, 24(2), 193-201.

Lumley, T. (2004). Analysis of complex survey samples. *Journal of
Statistical Software*, 9(8), 1-19.
[doi:10.18637/jss.v009.i08](https://doi.org/10.18637/jss.v009.i08)

Lumley, T. (2010). *Complex surveys: A guide to analysis using R*.
Wiley.
[doi:10.1002/9780470580066](https://doi.org/10.1002/9780470580066)

Parker, J. D., Talih, M., Malec, D. J., et al. (2017). *National Center
for Health Statistics data presentation standards for proportions*.
Vital and Health Statistics, Series 2, No. 175.

Vandenbroucke, J. P., von Elm, E., Altman, D. G., Gøtzsche, P. C.,
Mulrow, C. D., Pocock, S. J., Poole, C., Schlesselman, J. J., & Egger,
M. (2007). Strengthening the reporting of observational studies in
epidemiology (STROBE): Explanation and elaboration. *PLoS Medicine*,
4(10), e297.
[doi:10.1371/journal.pmed.0040297](https://doi.org/10.1371/journal.pmed.0040297)

## See also

[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
for the data-frame sibling,
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
for continuous variables.

## Examples

``` r
data(api, package = "survey")
dclus1 <- survey::svydesign(
  id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc
)
table_categorical_svy(dclus1, select = c(stype, awards))
#> Categorical table
#> 
#>  Variable   │   n      %    
#> ────────────┼───────────────
#>  stype      │               
#>    E        │  144    78.7  
#>    H        │   14     7.7  
#>    M        │   25    13.7  
#> ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  awards     │               
#>    No       │   53    29.0  
#>    Yes      │  130    71.0  
#> 
#> Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; 14 degrees of freedom. Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. % = estimated percentage. n = observed (unweighted) count.
table_categorical_svy(dclus1, select = stype, by = sch.wide)
#> Categorical table by sch.wide
#> 
#>                    No            Yes           Total             
#>               ────────────  ─────────────  ─────────────         
#>  Variable   │  n      %       n      %       n      %       p    
#> ────────────┼────────────────────────────────────────────────────
#>  stype      │                                              .022  
#>    E        │  12    52.2    132    82.5    144    78.7          
#>    H        │   3    13.0     11     6.9     14     7.7          
#>    M        │   8    34.8     17    10.6     25    13.7          
#> 
#> Note. N = 183 (weighted 6194). Percentages are column percentages. Design: cluster (dnum), 15 PSUs, with finite population correction; degrees of freedom vary by group (9–14). Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. P-value: design-based Pearson chi-squared (Rao-Scott second-order correction). % = estimated percentage. n = observed (unweighted) count.
table_categorical_svy(
  dclus1,
  select = stype,
  proportion_ci = TRUE,
  deff = TRUE
)
#> Categorical table
#> 
#>                                  95% CI             
#>                              ──────────────         
#>  Variable   │   n      %       LL      UL     DEff  
#> ────────────┼───────────────────────────────────────
#>  stype      │                                       
#>    E        │  144    78.7    67.1    87.0    2.40  
#>    H        │   14     7.7     3.5    15.8    1.91  
#>    M        │   25    13.7     8.4    21.3    1.40  
#> 
#> Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; 14 degrees of freedom. Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. Percentage CIs: Wald on the logit scale (logistic regression). % = estimated percentage. n = observed (unweighted) count. CI = confidence interval; LL = lower limit; UL = upper limit; DEff = design effect.
```
