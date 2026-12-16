# Stack tables one under the other

`table_stack()` sets tables one under the other: regression tables, or
descriptive tables. Each table becomes a **panel**, opened by a row with
its label, and keeps its own columns, rows, fit statistics and number
formats: the cells of a panel have the content of the table passed, in
every engine, under the "Outcome" row that *Panels* describes when the
stack adds one. The panels share one column header when they have the
same columns, and each opens with its own header otherwise. Their notes
are merged into one.

Build each table with its own arguments (`vcov`, `cluster`,
`exponentiate`, `p_adjust`, `show_columns`, ...), then stack them: a
grid of models is
`table_stack(table_regression(list(m1, m2)), table_regression(list(m3, m4)))`.
For one panel per model of a list,
`table_regression(models, layout = "stacked")` is the shortcut. A
descriptive "Table 1" is a
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md)
and a
[`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
on the same `by`, stacked.

## Usage

``` r
table_stack(
  ...,
  panel_labels = NULL,
  title = NULL,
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
  file = NULL
)
```

## Arguments

- ...:

  Tables built with `output = "default"`, one per panel, in the order of
  the panels: tables of
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  or
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md),
  or tables of
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_categorical_svy()`](https://amaltawfik.github.io/spicy/reference/table_categorical_svy.md)
  and
  [`table_continuous_svy()`](https://amaltawfik.github.io/spicy/reference/table_continuous_svy.md),
  not both kinds in one stack. A name given here labels its panel:
  `table_stack(Women = t1, Men = t2)`. A list of tables is spliced with
  `!!!`: `table_stack(!!!tables)`.

- panel_labels:

  Character vector, one non-empty label per table, in the order of the
  tables, unnamed: the labels of the panels not named in `...` (a name
  given there takes precedence, with a warning). `NULL` (default) labels
  such a panel by the title you typed for its table, else by its outcome
  when the panels have different outcomes, else "Panel k". Two panels
  cannot share a label.

- title:

  Title of the stacked table. `NULL` (default) keeps the title of the
  tables when they all have the same one, and gives none otherwise;
  `FALSE` gives none; a string sets it.

- note:

  `NULL` (default) merges the notes of the panels; `FALSE` removes the
  note; a string replaces the general note, printed after the lead-in
  ("Note."), with the legend of the stars kept below it. In
  [`I()`](https://rdrr.io/r/base/AsIs.html), it is markup of the output,
  passed unescaped, as in
  [`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md).

- note_add:

  Sentences added to the general note, before the definitions of the
  abbreviations. [`I()`](https://rdrr.io/r/base/AsIs.html) as for
  `note`.

- note_source:

  The source of the data, the last sentence of the general note, after
  the source every panel gives (the source of one panel alone stays on
  the line of that panel), or on a line of its own under
  `spicy_style(source_place = "last")`.
  [`I()`](https://rdrr.io/r/base/AsIs.html) as for `note`.

- output:

  Output format, as in
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md):
  `"default"` (a printable data frame), `"data.frame"`, `"long"`,
  `"tinytable"`, `"gt"`, `"flextable"`, `"excel"`, `"clipboard"` or
  `"word"`.

- excel_path:

  File path for `output = "excel"`, ending in `".xlsx"`, in a directory
  that exists. Default `NULL` (required when `output = "excel"`). A file
  already at that path is replaced, unless `excel_append = TRUE`.

- excel_sheet:

  Sheet name when writing to Excel. `NULL` (the default) uses
  `"Regression"` for a stack of regression tables and `"Descriptives"`
  for a stack of descriptive tables. A name Excel does not accept is an
  error, and `excel_append = TRUE` adds the sheet to an existing
  workbook (see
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

  Field delimiter for `output = "clipboard"`. Default `"\t"`
  (tab-separated, pastes cleanly into Excel / Google Sheets / Word). The
  clipboard payload mirrors the Excel layout (title row, spanner row,
  header, body, footer note) but is plain text – horizontal rules, cell
  merging, decimal alignment and the monospace font cannot be encoded in
  delimited text and are therefore absent from the paste. A cell holding
  the delimiter itself (a label with a comma under
  `clipboard_delim = ","`, or any number under `decimal_mark = ","`), a
  double quote or a line break is quoted RFC 4180-style, so the grid
  survives whatever delimiter you choose.

  Paste behavior by target:

  - **Excel / Google Sheets:** numerics are auto-detected and
    right-aligned; text cells stay left-aligned. (P-values such as
    `.005` get re-parsed as `0.005` by Excel's auto-format – to preserve
    the APA leading-zero-dropped display, prefer `output = "excel"`.)

  - **Word:** the paste is converted to a Word table; all cells start
    left-aligned. Apply a Table Style (Insert \> Table \> Design) for
    APA-style borders, and set right-alignment on numeric columns
    (Layout \> Align Right). For a self-contained Word file with borders
    and alignment pre-applied, use `output = "word"` instead.

- word_path:

  File path for `output = "word"`, ending in `".docx"`, in a directory
  that exists. Default `NULL` (required when `output = "word"`). The
  Word table inherits the flextable styling (the font of
  [`flextable::set_flextable_defaults()`](https://davidgohel.github.io/flextable/reference/set_flextable_defaults.html),
  APA borders, decimal-aligned numerics) and adds Word-specific
  features: an auto-numbered caption ("Table 1: ...", "Table 2: ...")
  via Word's `SEQ` field so multiple
  [`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
  calls in one document number consecutively; a re-printed header row on
  each page break; row split prevention so a single coefficient row
  never wraps across two pages; and an APA-styled note line (`*Note.*`
  italic prefix per APA Manual 7 §7.14).

  **R Markdown / Quarto:** for embedded use, prefer
  `output = "flextable"` (returns the flextable object that knits to
  docx/HTML/PDF natively). `output = "word"` writes a standalone .docx
  file, suited to scripted exports rather than chunk-level rendering.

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

## Value

With `output = "default"`, a `spicy_stack_table` (classes
`c("spicy_stack_table", "spicy_table", "data.frame")`): the cells as
printed, one row per printed row, plus a blank row for the bounds of an
interval in a panel's header. Its attributes `panels` (the tables
stacked, named by their labels), `panel_rows` (the rows of each panel in
it, its label and header rows excluded), `title` and `note` are
documented; the others are internal.
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md)
returns the typed views of the panels, as a named list.

With `output = "data.frame"` (and from
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)), the
data frames of the panels bound by rows; with `output = "long"` (and
from [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
and
[`broom::glance()`](https://generics.r-lib.org/reference/glance.html)),
the same outputs of each panel's table, bound by rows. Each opens with a
`panel` column holding the label of the panel; the columns are the union
of the panels' and the note, as printed, is the `note` attribute. In a
stack of regression tables, a row is keyed by `panel`, `model_id` (the
model inside its panel), `term` and `estimate_type`. In a stack of
descriptive tables, the rows are those each table gives: its long output
and `tidy()` hold one row per variable, level and group (per variable
and group for a continuous table, its statistics in columns), `glance()`
one row per variable with its test and effect size, each under its
`panel`. With `table_regression(layout = "stacked")`, these three
outputs are those of the same models side by side, `panel` aside: one
row per `(model_id, term, estimate_type)`, `model_id` being the
identifier of the model in the list. With `"tinytable"`, `"gt"` or
`"flextable"`, the object of that package; with `"excel"` or `"word"`,
the path of the file, invisibly; with `"clipboard"`, the stacked table,
invisibly.

## Panels

A row with the label of the panel opens each panel ("Women:"), in the
typography of the block headers. The label of a panel is its name in
`...`, else its entry in `panel_labels`, else the title you typed for
its table (`title = "..."`), else its outcome when every panel has an
outcome of its own, else "Panel k". A title spicy built is not a label:
it describes the model ("Linear regression: bmi"), not the panel. The
rows of a panel follow, in the order of its table: coefficients, blocks
(thresholds, random effects, components), fit statistics.

When the panels have different outcomes and a panel is labeled "Panel
k", that panel opens on an "Outcome" row under its label row when it has
one outcome, by the rule of `outcome_labels` in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md).
A label you gave (in `...`, by `panel_labels` or by a title) takes no
row. A panel that has its own Outcome row keeps it, and a table built
with `outcome_labels = FALSE` takes none.

When every panel has the same column headers, one header heads the whole
table. Otherwise the header of the first panel heads it and each later
panel opens with its own header rows, below its label row: an
`exponentiate = TRUE` glm panel reads "OR" where an lm panel reads "B",
a multinomial panel keeps its outcome categories in columns, and the
panel of a selection model alone keeps its two equations in columns. A
panel narrower than the widest one leaves the extra columns blank. The
header of a panel has the rows of the header of its table: its column
groups, ruled under, its labels, and the bounds of its interval ("LL",
"UL"), which the console leaves out since it prints an interval in one
column.

In the console, panels under one header share the widths of its columns.
When they also have the same decimals, the decimals line up from one
panel to the next, only the padding of a cell changing; otherwise each
panel keeps the padding of its table. A panel that opens on its own
header takes the widths its columns need and the padding of its table,
as if printed alone: no panel widens a column of another. The label
column is common to the whole stack, so the labels line up, and the
rules run the width of the widest panel. When the console splits a wide
stack by width, each panel is cut in its own widths, a column group cut
by the split keeps its label over each part, and a continuation leaves
out the panels with no cell in it. The other engines write each cell as
its table does.

A table of
[`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md)
is a panel like any other, its univariable models and their own sample
sizes included.

## Notes

The notes are merged sentence by sentence. The type of each model and
its standard errors are worded as in a table of the models side by side:
"Linear regression models.", or "Women: linear regression; Men: logistic
regression." (in another language, a type without a translation gives
each panel its own sentence, as below), and "Std. errors: classical
(OLS)." or one estimator per panel. So is an adjustment of the p-values
("P-values adjusted within each model ..."). Any other sentence that
every panel carries is printed once, in the general note, with the
definitions of the abbreviations. The sentences of a panel that not
every panel carries follow, on a line of the panel opened by its label,
written once ("Women: rows with missing values removed: 18."), panel
after panel. The legend of the stars is printed once, and when panels
have different legends, each opens with the labels of its panels. A
panel built with `note = FALSE` contributes no sentence, and one built
with a typed `note` contributes that note, on its line.

The notes of descriptive panels merge the same way: a sentence every
panel carries ("N = 1200.") is printed once, the others go on the line
of their panel. Each table adjusts its p-values within its own family of
tests, and the stack says so: when every panel with p-values adjusted
them by one method, one sentence gives the method and the number of
tests in each panel ("P-values adjusted within each panel for 2 tests
(Holm method)."); otherwise each panel keeps its own sentence. No
adjustment spans the panels.

## Compatibility

The panels must be built in the same language
(`options(spicy.language)`), with the same `decimal_mark` and `align`,
and under styles that format a cell alike: the stacked table has one of
each. Two styles that print the same table are compatible (no style and
`style = "apa"`); a lever that differs (the decimals of a p-value, the
separator or brackets of an interval, the minus sign, the lead-in of the
note, the abbreviations) is not, nor is `p_digits` typed for one table
of a theme that sets its own p-values. Otherwise `table_stack()` stops
with `spicy_stack_mismatch`, naming what differs.

A stack holds tables of one kind: regression tables, or descriptive
tables of
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
[`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md)
and their survey twins, which can be mixed. Descriptive panels whose
`by` has other levels, or the same levels in another order, open with
their own header. The other descriptive tables
([`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md),
[`table_battery()`](https://amaltawfik.github.io/spicy/reference/table_battery.md),
[`table_multiresponse()`](https://amaltawfik.github.io/spicy/reference/table_multiresponse.md),
...) cannot be panels yet.

## Classed conditions

Errors carry `spicy_invalid_input` (no table, a `NULL` panel, an object
that is not a table built with `output = "default"`, a spicy object that
is not a table, such as a
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) or
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
result, a stack passed as a panel, a regression or descriptive table
whose rows were changed after it was built, invalid or duplicated
labels), `spicy_empty_table` (a table without rows),
`spicy_not_implemented` with `spicy_unsupported` (a table of a family
that cannot be a panel yet) and `spicy_stack_mismatch` with
`spicy_invalid_input` (panels of both kinds, or built in different
languages, with different decimal marks or alignments, or under styles
that format a cell differently). Warnings carry `spicy_ignored_arg` (an
entry of `panel_labels` overridden by a name in `...`).

## References

American Psychological Association. (2020). *Publication manual of the
American Psychological Association* (7th ed.).
[doi:10.1037/0000165-000](https://doi.org/10.1037/0000165-000)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
whose `layout = "stacked"` stacks one panel per model;
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md).

## Examples

``` r
women <- sochealth[sochealth$sex == "Female", ]
men <- sochealth[sochealth$sex == "Male", ]
table_stack(
  Women = table_regression(lm(bmi ~ age + smoking, data = women)),
  Men = table_regression(lm(bmi ~ age + smoking, data = men))
)
#> Linear regression: bmi
#> 
#>  Variable    │   B      SE       95% CI        p   
#> ─────────────┼─────────────────────────────────────
#>  Women:      │                                     
#>  (Intercept) │  24.04  0.53  [23.00, 25.09]  <.001 
#>  age         │   0.03  0.01  [ 0.01,  0.05]  <.001 
#>  smoking:    │                                     
#>    No (ref.) │    –     –          –          –    
#>    Yes       │  -0.18  0.37  [-0.90,  0.55]   .637 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n           │ 602                                 
#>  R²          │   0.02                              
#>  Adj. R²     │   0.02                              
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Men:        │                                     
#>  (Intercept) │  24.41  0.55  [23.33, 25.48]  <.001 
#>  age         │   0.04  0.01  [ 0.02,  0.06]  <.001 
#>  smoking:    │                                     
#>    No (ref.) │    –     –          –          –    
#>    Yes       │   0.07  0.38  [-0.67,  0.81]   .850 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n           │ 561                                 
#>  R²          │   0.02                              
#>  Adj. R²     │   0.02                              
#> 
#> Note. Linear regression models. Std. errors: classical (OLS). CI = confidence interval.
#> Women: rows with missing values removed: 18.
#> Men: rows with missing values removed: 19.

# Panels with their own columns: the second opens with its header.
fit_bmi <- lm(bmi ~ age + sex, data = sochealth)
fit_dentist <- glm(dentist_12m ~ age + sex, data = sochealth,
                   family = binomial)
table_stack(
  BMI = table_regression(fit_bmi),
  Dentist = table_regression(fit_dentist, exponentiate = TRUE)
)
#>  Variable        │    B      SE       95% CI        p   
#> ─────────────────┼──────────────────────────────────────
#>  BMI:            │                                      
#>  (Intercept)     │   23.95  0.39  [23.18, 24.71]  <.001 
#>  age             │    0.04  0.01  [ 0.02,  0.05]  <.001 
#>  sex:            │                                      
#>    Female (ref.) │     –     –          –          –    
#>    Male          │    0.52  0.21  [ 0.10,  0.94]   .015 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1188                                 
#>  R²              │    0.02                              
#>  Adj. R²         │    0.02                              
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Dentist:        │                                      
#>                  │   OR      SE      95% CI       p     
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  (Intercept)     │    1.56  0.36  [1.00, 2.44]   .052   
#>  age             │    1.01  0.00  [1.00, 1.02]   .044   
#>  sex:            │                                      
#>    Female (ref.) │     –     –         –         –      
#>    Male          │    1.00  0.13  [0.78, 1.29]   .978   
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1200                                 
#>  R² (Tjur)       │    0.00                              
#>  R² (McFadden)   │    0.00                              
#>  AIC             │ 1457.7                               
#> 
#> Note. CI = confidence interval; AIC = Akaike information criterion.
#> BMI: linear regression. Rows with missing values removed: 12. Std. errors: classical (OLS).
#> Dentist: logistic regression. Coefficients exponentiated and displayed as OR; SE on the OR scale (delta method); CI bounds exponentiated (asymmetric). The (Intercept) row estimates the baseline odds. Std. errors: classical (Fisher information).

# One panel per model.
table_regression(list(BMI = fit_bmi, Dentist = fit_dentist),
                 layout = "stacked")
#> Regression comparison
#> 
#>  Variable        │    B      SE       95% CI        p   
#> ─────────────────┼──────────────────────────────────────
#>  BMI:            │                                      
#>  (Intercept)     │   23.95  0.39  [23.18, 24.71]  <.001 
#>  age             │    0.04  0.01  [ 0.02,  0.05]  <.001 
#>  sex:            │                                      
#>    Female (ref.) │     –     –          –          –    
#>    Male          │    0.52  0.21  [ 0.10,  0.94]   .015 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1188                                 
#>  R²              │    0.02                              
#>  Adj. R²         │    0.02                              
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Dentist:        │                                      
#>  (Intercept)     │    0.44  0.23  [-0.00,  0.89]   .052 
#>  age             │    0.01  0.00  [ 0.00,  0.02]   .044 
#>  sex:            │                                      
#>    Female (ref.) │     –     –          –          –    
#>    Male          │    0.00  0.13  [-0.25,  0.25]   .978 
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  n               │ 1200                                 
#>  R² (Tjur)       │    0.00                              
#>  R² (McFadden)   │    0.00                              
#>  AIC             │ 1457.7                               
#> 
#> Note. CI = confidence interval; AIC = Akaike information criterion.
#> BMI: linear regression. Rows with missing values removed: 12. Std. errors: classical (OLS).
#> Dentist: logistic regression. Std. errors: classical (Fisher information).

# A descriptive "Table 1": categorical and continuous variables by sex.
table_stack(
  Categorical = table_categorical(sochealth, smoking, by = sex),
  Continuous = table_continuous(sochealth, age, by = sex)
)
#>                      Female          Male             
#>                   ─────────────  ─────────────        
#>  Variable       │    n      %       n      %          
#> ────────────────┼─────────────────────────────────────
#>  Categorical:   │                                     
#>  smoking        │                                     
#>    No           │   475    78.4    451    79.3        
#>    Yes          │   131    21.6    118    20.7        
#>    (Missing)    │    14             11                
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Continuous:    │                                     
#>                 │                                     
#>                 │   Group       M       SD       Min  
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  age            │   Female    49.38    14.91    25.00 
#>                 │   Male      49.14    14.50    25.00 
#> 
#>                       Total                                
#>                   ─────────────                            
#>  Variable       │    n      %       p       φ              
#> ────────────────┼──────────────────────────────────────────
#>  Categorical:   │                                          
#>  smoking        │                  .713    .01             
#>    No           │   926    78.8                            
#>    Yes          │   249    21.2                            
#>    (Missing)    │    25                                    
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  Continuous:    │                                          
#>                 │               95% CI                     
#>                 │          ────────────────                
#>                 │    Max      LL       UL       n      p   
#> ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
#>  age            │   75.00    48.20    50.55    620    .780 
#>                 │   75.00    47.96    50.32    580         
#> 
#> Note. N = 1200: Female (n = 620), Male (n = 580). CI = confidence interval of the mean; LL = lower limit; UL = upper limit.
#> Categorical: Percentages are column percentages. P-value: Pearson chi-squared test.
#> Continuous: p-value: Welch t-test.
```
