# Table labels and their language

Every string a reader of a spicy table sees (column headers, row labels,
titles, table footnotes) is held under a stable key, and
`spicy_labels()` returns those keys with the label each one currently
resolves to. It is the companion of the two options that move them.

## Usage

``` r
spicy_labels(language = NULL)
```

## Arguments

- language:

  A language name (`"en"`, `"fr"`), or `NULL` (the default) to report
  the labels in force. Any `options(spicy.labels)` override applies
  either way.

## Value

A named character vector, one element per key, in registry order.

## Global options

- **`options(spicy.language = "fr")`** The language of the table, for
  the whole document: its labels and the typography its numbers are
  written in. Two sets ship: `"en"` (the default) and `"fr"`. The
  language of a report is a property of the report, so this is set once
  in a setup chunk rather than passed to each table. A table keeps the
  language in force when it is built: printed later under another
  language, its title, headers, cells and note stay in the language it
  was built in, in the console as in the rich outputs knitted later and
  the exports of
  [`table_stack()`](https://amaltawfik.github.io/spicy/reference/table_stack.md).

- **`options(spicy.labels = list(<key> = "<label>"))`** A per-label
  override, for the case where one word has to change and a language
  does not: a named list (or named character vector) whose names are
  keys of `spicy_labels()`. An unknown key is an error.

- **`options(spicy.var_labels = TRUE)`** How the descriptive tables
  ([`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
  [`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
  [`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
  [`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
  and the survey twins) and the regression tables
  ([`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
  [`table_regression_uv()`](https://amaltawfik.github.io/spicy/reference/table_regression_uv.md))
  name your variables: `TRUE` shows each variable's `label` attribute,
  `FALSE` (the default) its name. It is the default of their `labels`
  argument, and the variables a named `labels` vector leaves out follow
  it. A `TRUE`, a `FALSE` or a
  [`var_labels()`](https://amaltawfik.github.io/spicy/reference/var_labels.md)
  typed in the call wins over it. Any other value is an error.

A label resolves through `spicy.labels`, then the `spicy.language` set,
then English. A set carries only the keys it translates, so anything it
does not name falls back to English rather than erroring or coming out
blank. All three options are cleared with `NULL`.

## What a language does not change

Only DISPLAY strings translate. The column names of the exported frames
([`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
`tidy()`,
[`as_structured()`](https://amaltawfik.github.io/spicy/reference/as_structured.md))
are a documented contract that user code indexes into, so
`out[["Yes %"]]` resolves under every language, and so do the block
identities, the encoded cell tokens and the mathematical glyphs. Errors,
warnings and messages stay English: they are read by developers and
quoted in bug reports.

One exception, and it follows from the same rule. A column named after a
LEVEL of `by` takes that level's own spelling, which is why `"Yes %"`
stays `"Yes %"`: your data is never translated. spicy's own missing
category is such a level, so it is the one name that does move:
`table_categorical(by = )` on a variable with missing values gives
`"(Missing) n"` in English and `"(Manquant) n"` under `"fr"` (or
whatever `row_missing_level` is overridden to). Address that column
through `row_missing_level` rather than by typing it.

## Numbers follow the language too

A language brings its typographic locale with it, so
`options(spicy.language = "fr")` is one gesture for a coherent French
report table: French words, comma decimal mark, and the leading zero
French typography keeps on a p-value (`0,003`). The sources are the
BIPM's SI brochure and the European Union's *Code de redaction
interinstitutionnel*;
[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
quotes them. `"en"` brings no locale, and nothing changes for anyone who
sets no language.

The locale rides the style layer, so it reaches the reporting families:
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md),
[`table_categorical()`](https://amaltawfik.github.io/spicy/reference/table_categorical.md),
[`table_continuous()`](https://amaltawfik.github.io/spicy/reference/table_continuous.md),
[`table_continuous_lm()`](https://amaltawfik.github.io/spicy/reference/table_continuous_lm.md),
[`table_outcome()`](https://amaltawfik.github.io/spicy/reference/table_outcome.md)
and the survey twins. The language reaches every table, the exploration
pair included:
[`freq()`](https://amaltawfik.github.io/spicy/reference/freq.md) and
[`cross_tab()`](https://amaltawfik.github.io/spicy/reference/cross_tab.md)
have no style layer, so it sets the DEFAULT of their `decimal_mark`, the
one typographic lever they carry, and an argument you type wins over it.
Under a comma their p-value keeps its leading zero (`p = 0,659`), the
form French typography requires.

The locale sits at the BOTTOM of the formatting resolution. A journal
style outranks it (`style = "jama"` under `"fr"` gives JAMA's p-values
and the French comma, `style = "lancet"` keeps the journal's midline
decimal point), and an argument you type outranks both, so
`decimal_mark = "."` gives French words with a decimal point (the
p-value keeps its locale zero;
[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
documents that lever).

Two timing notes. A table is written in the language in force when it is
BUILT, its words and its figures alike: its title, its headers, its
cells and its note. Printed later under another language, it keeps its
own, so set the language once, at the top of the document. And in an
Excel export the numbers stay numbers, which show the decimal separator
of the reader's Excel: the comma reaches the text cells only ([Excel
output](https://amaltawfik.github.io/spicy/reference/spicy-package.html#sec-excel-output)
in
[spicy-package](https://amaltawfik.github.io/spicy/reference/spicy-package.md)).

Some French notes quote a name between guillemets, which the default
LaTeX templates of Quarto and R Markdown set under every engine; a
hand-written preamble compiled with pdflatex needs
`\usepackage[T1]{fontenc}`, without which LaTeX stops with an error.

## See also

[`spicy_style()`](https://amaltawfik.github.io/spicy/reference/spicy_style.md)
for the journal styles, which outrank the language's own typography.

## Examples

``` r
head(spicy_labels())
#>                   row_missing_level                note_missing_removed 
#>                         "(Missing)"          "Missing values removed: " 
#>       note_declared_missing_removed                   note_missing_item 
#> "Declared missing values removed: "                     "%2$d for %1$s" 
#>             note_missing_rows_total           note_rows_missing_weights 
#>                "; %d rows in total" "Rows with missing %s removed: %d." 

# The same keys in French.
fr <- spicy_labels("fr")
fr[["header_mean"]]
#> [1] "M"
fr[["row_missing_level"]]
#> [1] "(Manquant)"

# One label, not a language: the missing CATEGORY of the grouping
# variable is a refusal to answer here, not an absent value.
old <- options(spicy.labels = list(row_missing_level = "(No answer)"))
table_categorical(sochealth, select = sex, by = smoking)
#> Categorical table by smoking
#> 
#>                No         Yes     (No answer)    Total              
#>             ─────────  ─────────  ───────────  ─────────            
#>  Variable │  n    %     n    %     n      %     n    %     p     φ  
#> ──────────┼─────────────────────────────────────────────────────────
#>  sex      │                                               .713  .01 
#>    Female │ 475  51.3  131  52.6   14   56.0   620  51.7            
#>    Male   │ 451  48.7  118  47.4   11   44.0   580  48.3            
#> 
#> Note. N = 1200: No (n = 926), Yes (n = 249), (No answer) (n = 25). Percentages are column percentages. P-value: Pearson chi-squared test.
options(old)
```
