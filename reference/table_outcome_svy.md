# Describe one continuous outcome across several groupings, from a survey design

The design twin of
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):
one continuous outcome summarized across the levels of several
categorical variables, one block of rows per variable, computed from a
[`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)
or
[`survey::as.svrepdesign()`](https://rdrr.io/pkg/survey/man/as.svrepdesign.html)
object instead of a data frame.

Every statistic is survey's, as in
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md):
[`survey::svymean()`](https://rdrr.io/pkg/survey/man/surveysummary.html)
gives the mean, its standard error and its design effect,
[`survey::svyvar()`](https://rdrr.io/pkg/survey/man/surveysummary.html)
the standard deviation,
[`survey::svyquantile()`](https://rdrr.io/pkg/survey/man/svyquantile.html)
the quantiles, and
[`survey::svyttest()`](https://rdrr.io/pkg/survey/man/svyttest.html),
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)
or
[`survey::svyranktest()`](https://rdrr.io/pkg/survey/man/svyranktest.html)
the comparison of each block. Every interval and every test is referred
to the design degrees of freedom.

The rows, the `Overall` row, the columns and the outputs are those of
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md).

## Usage

``` r
table_outcome_svy(
  design,
  outcome,
  select,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  overall = TRUE,
  drop_na = FALSE,
  deff = FALSE,
  qrule = "math",
  df = NULL,
  test = c("welch", "student", "nonparametric"),
  p_value = NULL,
  p_adjust = "none",
  statistic = FALSE,
  show_n = TRUE,
  show_columns = NULL,
  ci = TRUE,
  ci_level = 0.95,
  digits = 2,
  p_digits = 3,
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
  Two-phase, pps, database-backed and multiframe designs are refused
  with a classed error.

- outcome:

  The continuous outcome, unquoted or as a string. Exactly one column.

- select:

  The grouping characteristics, as in
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):
  a tidyselect expression or a character vector of column names of the
  design's variables, one block per variable. The outcome and the
  design's own columns (its sampling weights, replicate weights, cluster
  identifiers and finite population corrections) are not part of the
  selection: a selection helper skips them, and naming one is an error.
  Strata stay variables.

- labels:

  How each variable is named in the table: in the rows, in the title,
  and in the notes. The outcome follows the same rule as the `select`
  variables. Four forms:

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

- overall:

  Show the marginal `Overall` row (default `TRUE`).

- drop_na:

  Drop rows with a missing `select` value from that block. The rule of
  the family: the categories a table counts keep their missing values as
  a row by default, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md);
  the values it computes on lose them, counted in the note, as in
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md).
  The blocks of this table are categories, so `FALSE` (the default)
  shows the missing values of a `select` variable as a `(Missing)`
  level, excluded from the comparison, and a level displayed with that
  label is an error, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md);
  the missing values of the outcome are always removed and counted in
  the note. `TRUE` removes those of a `select` variable from its block,
  and the note lists the variable after the outcome ("Missing values
  removed: 3 for age, 2 for sex."): a missing outcome takes the row out
  of every block, a missing `select` value only out of its own block.
  Under `drop_na = TRUE`, a grouping that no observation holds is an
  error (class `spicy_invalid_data`).

- deff:

  Show the design effect: `FALSE` (default), `TRUE` (against sampling
  without replacement) or `"replace"` (against sampling with
  replacement, ignoring the finite population correction).

- qrule:

  Quantile rule: `"math"` (default), `"spicy"`, or anything
  [`survey::svyquantile()`](https://rdrr.io/pkg/survey/man/svyquantile.html)
  accepts, including a function.

- df:

  Degrees of freedom for the intervals. `NULL` (default) uses
  [`survey::degf()`](https://rdrr.io/pkg/survey/man/svychisq.html) on
  each domain. It does not reach the group comparison:
  [`survey::svyttest()`](https://rdrr.io/pkg/survey/man/svyttest.html)
  and
  [`survey::svyranktest()`](https://rdrr.io/pkg/survey/man/svyranktest.html)
  have no `df` argument, so the test keeps the design's own degrees of
  freedom and the note says so.

- test:

  Group comparison of every block: `"welch"` (default), `"student"`
  (warns; identical under a design) or `"nonparametric"`.

- p_value:

  Show the p-value column: `TRUE`, `FALSE`, or `NULL` (the default),
  which shows it, every block being a comparison.

- p_adjust:

  Multiple-comparison adjustment of the p-value column, applied to the
  family of every test in the table (one p-value per block). One of
  `"none"` (default), `"holm"`, `"hochberg"`, `"hommel"`,
  `"bonferroni"`, `"BH"` / `"fdr"`, or `"BY"`, as in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
  delegated to
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Needs
  the p-value column. See [Multiple-comparison
  adjustment](https://amaltawfik.github.io/spicy/reference/table_outcome.html#sec-multiple-comparison-adjustment).

- statistic:

  Logical. If `TRUE`, the test statistic of each block is shown in an
  additional column, with or without the *p*-value: `p_value` and
  `statistic` are independent. Defaults to `FALSE`.

- show_n:

  Logical. If `TRUE`, includes an unweighted `n` column in the printed
  ASCII table and in every rendered output (`tinytable`, `gt`,
  `flextable`, `word`, `excel`, `clipboard`). Set to `FALSE` to drop the
  `n` column structurally from those outputs (no empty placeholder, no
  spanner). The `n` column is always present in `output = "long"` for
  downstream programmatic access. Defaults to `TRUE`. Ignored (with a
  warning) when `show_columns` is supplied.

- show_columns:

  Statistics to display, as a character vector of the tokens of
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md):
  those of
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  plus `"se"` (the design-based standard error of the mean) and `"deff"`
  (the design effect, which requires `deff = TRUE`); `"med_ci"` is
  refused. `NULL` (the default) shows the mean, SD, min, max, the mean
  CI (see [`ci`](#par-ci)) and `n` (see [`show_n`](#par-show_n)).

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

- ci_level:

  Confidence level for the mean confidence interval (default: `0.95`): a
  number strictly between 0 and 1.

- digits:

  Number of decimal places of the descriptive statistics (default: `2`).
  A whole number: a fraction is an error, as for every `*_digits`
  argument. Test statistics keep two decimals.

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

  One of `"default"`, `"data.frame"`, `"long"`, or a rendering engine:
  `"tinytable"`, `"gt"`, `"flextable"`, `"excel"`, `"clipboard"`,
  `"word"`. `"data.frame"` is the displayed table with its numbers,
  `"long"` the compute frame with every statistic, as in
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md);
  see [Value](#sec-value).

- indent_text:

  Prefix used for modality labels in report table building. Defaults to
  `" "` (two spaces).

- indent_text_excel_clipboard:

  Stronger indentation used in Excel and clipboard exports. Defaults to
  six non-breaking spaces.

- excel_path:

  File path for `output = "excel"`, ending in `".xlsx"`, in a directory
  that exists. A file already at that path is replaced, unless
  `excel_append = TRUE`.

- excel_sheet:

  Sheet name for `output = "excel"`. `NULL` (the default) uses
  `"Outcome"`.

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

- user_na:

  Logical. If `TRUE` (the default), declared missing values are treated
  as missing: those of the outcome leave its statistics and are
  disclosed in the table note (`Declared missing values removed: ...`),
  those of a `select` variable join its `(Missing)` level under
  `drop_na = FALSE`. If `FALSE`, the declared codes are ordinary values.
  See the [Declared missing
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

Depends on `output`, as in
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):

- `"default"`: a `spicy_outcome_svy_table` (a `data.frame` subclass,
  with the parent class `"spicy_table"`), printed when the call is bare.

- `"data.frame"`: the displayed table with its numbers, one row per
  printed row, as in
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md).

- `"long"`: the compute frame, one row per printed row with every
  statistic: `variable`, `label`, `level`, `.row_role`, `mean`, `sd`,
  `se`, `min`, `max`, `ci_lower`, `ci_upper`, `median`, `q1`, `q3`,
  `iqr`, `med_ci_lower`, `med_ci_upper` (always `NA`), `n` (observed),
  `weighted_n` (the estimated population), `deff`, `degf` (the degrees
  of freedom of the domain), and the test of each block on its header
  row: `test_type` (`"design_t"` or `"design_f"`), `statistic`, `df`,
  `df.residual`, `p.value` and, under `p_adjust`, `p_unadjusted`.

- `"tinytable"`, `"gt"`, `"flextable"`: the rendered table.

- `"excel"` / `"word"`: writes the file and returns its path invisibly.

- `"clipboard"`: copies the table and returns the display `data.frame`
  invisibly.

The default object and the two data frames carry the whole note as
printed in `attr(x, "note")`, and the default object its title in
`attr(x, "title")`.

## Estimation

Each level of a block is a domain, cut from the design with `[`, which
keeps its strata, clusters and finite population corrections: the
statistics of that level are those
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
gives for the outcome with that variable as `by`, the degrees of freedom
of each domain included. The `Overall` row is the whole design, the row
`table_continuous_svy(design, select = <outcome>)` gives. `n` is the
observed count of the domain, the rows with a value and a non-zero
weight, and `"weighted_n"` the estimated population.

Under `drop_na = FALSE` (the default, as in
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md))
the missing values of a `select` variable form a `(Missing)` domain,
with its own degrees of freedom, left out of the comparison. A declared
level that no observation holds keeps its row, as in
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md):
survey is not called on it, its cells show a dash and its `n` is 0. A
level where the outcome has no observed value has no data: its cells
show a dash, *n* included, and the note says so.

A cell that survey cannot estimate, most often because a stratum holds a
single primary sampling unit under its default
`options(survey.lonely.psu = "fail")`, shows a dash: the function warns
once, quoting survey's messages (class `spicy_svy_estimation_failed`),
and the note says what the dash means. A domain reduced to one primary
sampling unit has no degrees of freedom: its standard error and its
interval show a dash.

## Blocks and the group comparison

Each block is a separate comparison of the outcome across the levels of
its variable, on the whole design, and nothing in the table adjusts one
block for another. With two observed levels the comparison is
[`survey::svyttest()`](https://rdrr.io/pkg/survey/man/svyttest.html),
with three or more
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)
on [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html), and
under `test = "nonparametric"`
[`survey::svyranktest()`](https://rdrr.io/pkg/survey/man/svyranktest.html).
Under a design the Welch / Student distinction does not exist, so
`test = "student"` warns and behaves like `"welch"`. A block whose
outcome has no variance, or is constant within each level, is not
compared, with a warning (class `spicy_undefined_stat`); nor is a block
whose complete cases include negatively weighted rows, with a warning
(class `spicy_negative_weights_no_test`). Its test cells show a dash and
the other blocks are unaffected. The note names the comparison of each
block, and gives its degrees of freedom when no row carries them.

## Quantiles

`qrule = "math"`, the default of
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
estimates `inf{x : F(x) >= p}`, the quantile of the population.
`qrule = "spicy"` is the type-7 interpolation of
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
`"school"` the rule of Hyndman and Fan's type 2; any rule
[`survey::svyquantile()`](https://rdrr.io/pkg/survey/man/svyquantile.html)
accepts, a function included, is handed to it. The note names the rule.

## The table note

It opens with the size of the sample, observed and weighted ("N = 183
(weighted 6194)."), then the design and its degrees of freedom, as in
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md);
then what
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
says: what left the analytic sample, which comparison ran in each block,
that no block is adjusted for another, what the columns and the
`Overall` row are.

## What is absent

`data`, `weights` and `rescale` (the weighting is the design),
`effect_size` (no established design-based variance, as in
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)),
the `"med_ci"` token (the exact interval of the sibling inverts a sign
test on independent observations) and the defunct `by`.

## Stability

This function is **experimental**, since 0.15.0, in the sense
[`?spicy`](https://amaltawfik.github.io/spicy/reference/spicy-package.md)
defines. The numbers are survey's and do not move with it.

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

Lumley, T. (2004). Analysis of complex survey samples. *Journal of
Statistical Software*, 9(8), 1-19.
[doi:10.18637/jss.v009.i08](https://doi.org/10.18637/jss.v009.i08)

Lumley, T. (2010). *Complex surveys: A guide to analysis using R*.
Wiley.
[doi:10.1002/9780470580066](https://doi.org/10.1002/9780470580066)

## See also

[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
for the data-frame sibling,
[`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md)
for several outcomes across one grouping.

## Examples

``` r
data(api, package = "survey")
dclus1 <- survey::svydesign(
  id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc
)
table_outcome_svy(dclus1, api00, select = c(stype, sch.wide))
#> Descriptive statistics of api00
#> 
#>                                                 95% CI                
#>                                             ──────────────            
#>  Variable │   M       SD     Min     Max      LL      UL     n    p   
#> ──────────┼───────────────────────────────────────────────────────────
#>  Overall  │ 644.17  105.75  411.00  905.00  593.68  694.66  183       
#> ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  stype    │                                                      .314 
#>    E      │ 648.87  106.16  436.00  905.00  600.91  696.83  144       
#>    H      │ 618.57   96.74  443.00  724.00  528.67  708.48   14       
#>    M      │ 631.44  109.06  411.00  847.00  561.87  701.01   25       
#> ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  sch.wide │                                                      .055 
#>    No     │ 608.04   89.56  411.00  759.00  542.47  673.62   23       
#>    Yes    │ 649.36  107.12  436.00  905.00  599.12  699.61  160       
#> 
#> Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; degrees of freedom vary by group (7–14). Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. P-values: design-based Wald test (stype); design-based t-test (sch.wide). The group comparison uses 12 (stype) and 13 (sch.wide) degrees of freedom (observed groups only). Each block compares api00 across the levels of one variable, without controlling for the other variables. Overall = the whole analytic sample. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.
table_outcome_svy(
  dclus1,
  api00,
  select = stype,
  show_columns = c("m", "se", "ci", "n"),
  statistic = TRUE
)
#> Descriptive statistics of api00
#> 
#>                                95% CI                                 
#>                            ──────────────                             
#>  Variable │   M      SE      LL      UL     n        Test         p   
#> ──────────┼───────────────────────────────────────────────────────────
#>  Overall  │ 644.17  23.54  593.68  694.66  183                        
#> ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  stype    │                                     F(2, 12) = 1.28  .314 
#>    E      │ 648.87  22.36  600.91  696.83  144                        
#>    H      │ 618.57  38.02  528.67  708.48   14                        
#>    M      │ 631.44  31.61  561.87  701.01   25                        
#> 
#> Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; degrees of freedom vary by group (7–14). Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. P-value: design-based Wald test. The group comparison uses 12 degrees of freedom (observed groups only). Each block compares api00 across the levels of one variable, without controlling for the other variables. Overall = the whole analytic sample. SE = design-based standard error of the mean; CI = confidence interval of the mean; LL = lower limit; UL = upper limit.
```
