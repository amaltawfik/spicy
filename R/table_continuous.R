#' Continuous summary table
#'
#' @description
#' Computes descriptive statistics (mean, SD, min, max, confidence interval
#' of the mean, *n*) for one or many continuous variables selected with
#' tidyselect syntax.
#'
#' With `by`, produces grouped summaries and reports a group-comparison
#' *p*-value by default (Welch test; change via `test`). Additional
#' inferential output is opt-in: test statistics (`statistic`) and
#' effect sizes (`effect_size` / `effect_size_ci`). Set `p_value = FALSE`
#' to suppress the *p*-value column. Without `by`, produces one-way
#' descriptive summaries.
#'
#' Multiple output formats are available via `output`: a printed ASCII
#' table (`"default"`), a plain `data.frame` (`"data.frame"`, the
#' displayed table with its numbers, or `"long"`, every statistic of
#' each variable and group; see `r spicy:::.sec_link("Value")`),
#' or publication-ready tables
#' (`"tinytable"`, `"gt"`, `"flextable"`, `"excel"`, `"clipboard"`,
#' `"word"`).
#'
#' This is the descriptive companion to [table_continuous_lm()]. The
#' two functions share their layout, alignment, and reporting precision
#' so descriptive and model-based analyses of the same data look
#' uniform side by side, with one exception, documented under
#' `align`: only `table_continuous()` carries `align` into the `excel`
#' output. Use [table_continuous_lm()] when you need
#' robust SE, weighted contrasts, fitted means, or covariate
#' adjustment.
#'
#' @param data A `data.frame`.
#' @param select Columns to include. If `regex = FALSE`, use tidyselect
#'   syntax or a character vector of column names (default:
#'   `tidyselect::everything()`). If `regex = TRUE`, provide a regular
#'   expression pattern (character string). The `by` and `weights`
#'   columns are not part of the selection: `everything()` and the other
#'   helpers skip them, and naming one in `select`, or giving its
#'   position, is an error. A name that is not a column of `data` is an
#'   error (class `spicy_missing_column`), and so is a selection with no
#'   numeric column.
#' @param by Optional grouping column. Accepts an unquoted column name
#'   or a single character column name. Coerced to factor for
#'   grouping; non-numeric grouping columns (factor, character,
#'   logical) are supported as-is. Factor levels keep their declared
#'   order, which is the way to choose another order; any other `by` is
#'   sorted, as in [table_categorical()]: text in the C locale (capitals
#'   before lower case, the same on every machine), `FALSE` before
#'   `TRUE`, numbers ascending, whatever the order of the rows. The group
#'   of missing values comes last. A haven labelled `by` names its groups
#'   by their value labels, as the rows of a labelled variable of
#'   [table_categorical()] name its levels (`"[1] Women"`), in the order
#'   of its `labels` attribute when every observed value carries a label
#'   and by ascending code otherwise; declared missing values follow
#'   `user_na` as usual.
#' @param exclude Columns to exclude. Supports tidyselect syntax and
#'   character vectors of column names.
#' @param regex Logical. If `FALSE` (the default), uses tidyselect
#'   helpers. If `TRUE`, the `select` argument is treated as a regular
#'   expression.
#' @param drop_na `r spicy:::.arg_anchor("drop_na")`
#'   Logical. Controls how missing values in the `by`
#'   column are handled, under the rule of the family: a table that
#'   counts shows the missing values by default (a frequency table
#'   reports how many answers are missing, as a `"(Missing)"` row and,
#'   under `by`, a `"(Missing)"` column: [table_categorical()]); a table
#'   that computes removes them by default and counts them in the note.
#'   This table computes: a mean is computed on the observed values, so
#'   the `NA`s of each summarized variable are always excluded from that
#'   variable's statistics, and the exclusion is disclosed in a table
#'   note ("Missing values removed: ...") rather than silent. If `TRUE`
#'   (the default), rows with `NA` in `by` are removed from the grouped
#'   summaries and counted in the same note, `by` after the variables
#'   ("Missing values removed: 3 for age, 2 for sex."): a missing `by` takes
#'   the row out of the whole table, a missing value only out of its own
#'   variable's statistics. If `FALSE`, rows with `NA` in `by` form a
#'   dedicated `"(Missing)"` group, the field convention for
#'   descriptive tables (gtsummary's "Unknown" row; see the
#'   Epidemiologist R Handbook, Descriptive tables), while the
#'   group-comparison test and effect size are still computed on the
#'   observed groups only (show the missing, test the observed,
#'   matching [table_categorical()]); a level of `by` displayed with the
#'   label of that group is an error, as there. Under `drop_na = TRUE`, a
#'   `by` that no observation holds is an error (class
#'   `spicy_invalid_data`). Ignored (with a warning) when `by` is not used.
#' @param weights Optional case weights: an unquoted column name, a
#'   character column name, or a numeric vector of length `nrow(data)`.
#'   Weights must be non-negative and finite; rows with `NA` or zero
#'   weight leave every statistic (including `Min` / `Max`) and `NA`
#'   weights are disclosed in the table note. The weighted formulas
#'   follow the frequency-expansion convention (see the
#'   `r spicy:::.sec_link("Weights")`
#'   section). The weighted table names its weights in the note
#'   ("Statistics weighted by ..."), by the label `labels` or
#'   `note_labels` gives their column. Group tests and effect sizes are
#'   not computed under weights: use [table_continuous_lm()] for
#'   weighted comparisons.
#' @param rescale Logical. If `TRUE`, weights are first normalized so
#'   that they sum to the number of observations used for each
#'   variable, the same `rescale` grammar as [table_categorical()].
#'   This is the
#'   sampling-weights reading: results become invariant to the scale
#'   of the weights, and the weighted SD then equals Stata's
#'   `[aweight]` / `survey::svyvar()` value exactly. `FALSE` uses the
#'   weights as given (frequency reading). The default reads
#'   `options(spicy.rescale)`, `FALSE` when it is unset.
#' @param test `r spicy:::.arg_anchor("test")`
#'   Character. Statistical test to use when comparing groups.
#'   One of `"welch"` (default), `"student"`, or `"nonparametric"`.
#'   - `"welch"`: Welch *t*-test (2 groups) or Welch one-way ANOVA
#'     (3+ groups). Does not assume equal variances.
#'   - `"student"`: Student *t*-test (2 groups) or classic one-way
#'     ANOVA (3+ groups). Assumes equal variances.
#'   - `"nonparametric"`: Wilcoxon rank-sum / Mann--Whitney *U*
#'     (2 groups) or Kruskal--Wallis *H* (3+ groups).
#'
#'   Used whenever `by` is supplied (since `p_value` defaults to `TRUE`
#'   in that case) or when `statistic = TRUE` or an `effect_size` is
#'   requested.
#'   Ignored when `by` is not used, or when all three display toggles
#'   are turned off. A variable with no variance has no test, whichever
#'   is chosen, with a warning (class `spicy_undefined_stat`); so has a
#'   variable whose groups are each constant on their own value (a
#'   residual variance of zero) under `"welch"` and `"student"`, while the
#'   rank tests, which read the order of the values, run. Its test cells
#'   (test, p-value, effect size)
#'   show the undefined mark, as do those of any comparison that cannot
#'   run (too few observations in a group, a test that fails, a
#'   non-finite effect size).
#' @param p_value Logical or `NULL`. If `TRUE` and `by` is used, adds a
#'   *p*-value column from the test specified by `test`. When `NULL` (the
#'   default), the *p*-value is shown automatically whenever `by` is
#'   supplied, and hidden otherwise. Pass `p_value = FALSE` to suppress
#'   the column explicitly. Ignored when `by` is not used.
#' @param p_adjust Multiple-comparison adjustment of the *p*-value
#'   column, applied to the family of every test in the table (one
#'   *p*-value per variable). One of `"none"` (default), `"holm"`,
#'   `"hochberg"`, `"hommel"`, `"bonferroni"`, `"BH"` / `"fdr"`, or
#'   `"BY"`, as in [table_regression()]; delegated to
#'   [stats::p.adjust()]. Needs `by` and the *p*-value column. See
#'   `r spicy:::.sec_link("Multiple-comparison adjustment")`.
#' @param statistic Logical. If `TRUE` and `by` is used, the test
#'   statistic is shown in an additional column (e.g.,
#'   `t(df) = ...`, `F(df1, df2) = ...`, `W = ...`, or `H(df) = ...`).
#'   Both `p_value` and `statistic` are independent; either or both
#'   can be enabled. Defaults to `FALSE`. Ignored when `by` is not
#'   used.
#' @param show_n `r spicy:::.arg_anchor("show_n")`
#'   Logical. If `TRUE`, includes an unweighted `n`
#'   column in the printed ASCII table and in every rendered output
#'   (`tinytable`, `gt`, `flextable`, `word`, `excel`, `clipboard`).
#'   Set to `FALSE` to drop the `n` column structurally from those
#'   outputs (no empty placeholder, no spanner). The `n` column is
#'   always present in `output = "long"` for downstream programmatic
#'   access. Defaults to `TRUE`.
#'   Ignored (with a warning) when `show_columns` is supplied.
#' @param show_columns Statistics to display, as a character vector of
#'   tokens or a named list of such vectors (one per variable). `NULL`
#'   (the default) keeps the historical display: mean, SD, min, max,
#'   the mean CI (see `r spicy:::.arg_link("ci")`) and `n` (see
#'   `r spicy:::.arg_link("show_n")`). See the
#'   `r spicy:::.sec_link("Choosing the statistics")`
#'   section for the token vocabulary, the
#'   per-variable form, and the test that follows a median.
#' @param effect_size `r spicy:::.arg_anchor("effect_size")`
#'   Effect-size measure to include in the rendered
#'   outputs. One of:
#'   - `"none"` (default): no effect-size column.
#'   - `"auto"`: auto-select the canonical measure for the chosen
#'     `test` and group count: Hedges's *g* (parametric, 2 groups),
#'     eta squared (parametric, 3+ groups), rank-biserial *r*
#'     (nonparametric, 2 groups), epsilon squared (nonparametric, 3+
#'     groups).
#'   - `"hedges_g"`: Hedges's *g* (bias-corrected standardized mean
#'     difference, 2 groups, parametric). CI via the Hedges & Olkin
#'     normal approximation.
#'   - `"eta2"`: Eta squared (\eqn{\eta^2}, parametric ANOVA-style
#'     `SS_between / SS_total`). CI via inversion of the noncentral
#'     *F* distribution.
#'   - `"r_rb"`: Rank-biserial *r* from the Wilcoxon / Mann-Whitney
#'     statistic (2 groups, nonparametric). CI via Fisher
#'     *z*-transform.
#'   - `"epsilon2"`: Epsilon squared (\eqn{\varepsilon^2}) from the
#'     Kruskal-Wallis statistic (3+ groups, nonparametric). CI via
#'     percentile bootstrap (2 000 replicates).
#'
#'   A squared measure ends in `2`, as in [table_continuous_lm()] and
#'   [table_regression()]: `"eta_sq"` and `"epsilon_sq"`, the spellings
#'   before 0.14.0, are an error (class `spicy_defunct`) that gives the new
#'   one. A logical value is an error of the same class: use `"auto"`
#'   for `TRUE` and `"none"` for `FALSE`.
#'   Explicit choices are validated against the active `test` and the
#'   number of groups; an incompatible request (e.g. `"eta2"` with
#'   two groups, or `"hedges_g"` with `test = "nonparametric"`)
#'   triggers an actionable error. Ignored when `by` is not used.
#' @param effect_size_ci Logical. If `TRUE`, appends the confidence
#'   interval of the effect size in brackets (e.g.,
#'   `g = 0.45 [0.22, 0.68]`), under a header that states its level
#'   (`ES [95% CI]`). Implies a non-`"none"` effect size: if
#'   left at the default `effect_size = "none"`, the function warns
#'   and promotes `effect_size` to `"auto"` so the requested CI can
#'   be shown. Defaults to `FALSE`.
#' @param smd Logical. If `TRUE`, adds an `SMD` column holding the
#'   standardized mean difference between the two groups of `by`,
#'   the balance diagnostic of the Table 1 literature. Requires
#'   exactly two groups; signed, group 1 minus group 2 in the order
#'   the table displays them, as the table note states;
#'   [table_continuous_lm()] reports its difference and its d the
#'   other way round, second level minus first, as a linear model
#'   does. No confidence interval and no p-value, by design. It is independent of `p_value` and of
#'   `effect_size`: turning it on turns nothing else off. Rounded
#'   with `effect_size_digits`. See the
#'   `r spicy:::.sec_link("Standardized mean difference")`
#'   section below. Defaults to `FALSE`.
#' @param ci `r spicy:::.arg_anchor("ci")`
#'   Logical. If `TRUE`, includes the mean confidence
#'   interval columns (`<level>% CI LL` / `<level>% CI UL`) and their
#'   spanner in the printed ASCII table and in every rendered output
#'   (`tinytable`, `gt`, `flextable`, `word`, `excel`, `clipboard`).
#'   Set to `FALSE` to drop both columns and the CI spanner
#'   structurally from those outputs (no empty placeholders, no
#'   border lines under an empty header). The CI bounds are always
#'   present as `ci_lower` / `ci_upper` in `output = "long"` for
#'   downstream programmatic access. Defaults to `TRUE`. The CI level is
#'   taken from `ci_level`.
#'   Ignored (with a warning) when `show_columns` is supplied.
#' @param labels `r spicy:::.arg_anchor("labels")`
#'   How each variable is named in the table: in the rows,
#'   in the title, and in the notes. Four forms:
#'   * `labels = FALSE` shows the column name.
#'   * `labels = TRUE` shows the column's `label` attribute (as set by
#'     `haven`, `labelled`, or [label_from_names()]) when it is present,
#'     not `NA`, and not empty, and the column name otherwise.
#'   * `labels = c(bmi = "Body mass index")`, a named character vector,
#'     gives the columns it names these labels. Every other column
#'     follows `options(spicy.var_labels)`: its name when the option is
#'     unset or `FALSE`, its `label` attribute when it is `TRUE`.
#'   * `labels = var_labels(bmi = "BMI (kg/m2)")` gives the columns it
#'     names these labels, and every other column its `label` attribute,
#'     whatever the option says. `var_labels()` alone is `labels = TRUE`.
#'
#'   A name that matches no column of the table warns (class
#'   `spicy_unknown_name`) and is left out, so one vector can still serve
#'   every table of a project. The default reads
#'   `options(spicy.var_labels)`, and a `TRUE` or `FALSE` typed in the
#'   call wins over it. Any other value, `NULL` included, is an error. A
#'   variable label documents the data file; a published table carries
#'   the wording you set here. `note_labels` gives a variable a shorter
#'   label in the title and the notes.
#' @param ci_level Confidence level for the mean confidence interval
#'   (default: `0.95`): a number strictly between 0 and 1.
#' @param digits Number of decimal places of the statistics on each
#'   variable's own scale: the mean, SD, median, IQR, quartiles, minimum
#'   and maximum, and the confidence intervals of the mean and of the
#'   median. One non-negative whole number sets them for every variable
#'   (default: `2`), and the weighted *n* with them. A vector named by
#'   column, not by label, gives each variable it names its own,
#'   `digits = c(height = 0, bmi = 1)`; the other variables and the
#'   weighted *n* keep the default, the `digits` of a [spicy_style()] in
#'   force included. A name that matches no variable warns and is left
#'   out, as in `labels`. A fraction is an error, as for every `*_digits`
#'   argument.
#'   The other numbers keep their own decimals: *p*-values (`p_digits`),
#'   effect sizes and the SMD (`effect_size_digits`), test statistics (two
#'   decimals) and counts (none).
#' @param effect_size_digits Number of decimal places for effect-size values
#'   in formatted displays (default: `2`).
#' @param p_digits `r spicy:::.arg_anchor("p_digits")`
#'   Integer >= 1. Number of decimal places used to
#'   render *p*-values in the `p` column (default: `3`, the APA
#'   Publication Manual standard). Both the displayed precision and
#'   the small-*p* threshold derive from this argument: `p_digits = 3`
#'   prints `.045` and `<.001`; `p_digits = 4` prints `.0451` and
#'   `<.0001`; `p_digits = 2` prints `.05` and `<.01`. Useful for
#'   genomics / GWAS contexts with very small *p*-values, or for
#'   journals using a coarser convention. Leading zeros are always
#'   stripped, following APA convention.
#' @param decimal_mark The decimal mark, a single character: `"."` (the
#'   default) or `","` in most styles; the Lancet style of
#'   [spicy_style()] uses the middle dot. In the Excel sheet, a cell of one
#'   number shows the decimal separator of the reader's Excel
#'   (`r spicy:::.sec_link("Excel output", "spicy-package")`
#'   in [spicy-package]).
#' @param align `r spicy:::.arg_anchor("align")`
#'   Horizontal alignment of numeric columns in the printed
#'   ASCII table and in the `tinytable`, `gt`, `flextable`, `word`,
#'   `excel`, and `clipboard` outputs. The first column (`Variable`) and
#'   `Group` (when present) are always left-aligned. One of:
#'   - `"decimal"` (default): align numeric columns on the decimal mark, the
#'     standard scientific-publication convention used by SPSS, SAS, and
#'     LaTeX `siunitx`. Numeric cells are padded to one width with the
#'     decimal mark at the same place, then centered. The console pads with
#'     figure spaces (U+2007, digit-width). `gt` and `tinytable` (HTML,
#'     LaTeX, Typst) pad with an invisible copy of the missing characters,
#'     outside parentheses and brackets, so the marks line up in any font;
#'     `flextable` pads with figure spaces; `word` sets each column on a
#'     decimal tab stop, a cell of several statistics flush left. The rule is
#'     that of [table_regression()] and of the panels of [table_stack()]. The
#'     `clipboard` output is delimited text meant to be parsed rather than
#'     read at a fixed width, so its cells travel unpadded (a padded number
#'     pastes as text next to an unpadded number).
#'   - `"center"`: center-align all numeric columns.
#'   - `"right"`: right-align all numeric columns.
#'
#'   `"center"` and `"right"` reach the `excel` output too. `"decimal"`
#'   does not: Excel cells are written unpadded, because cell-string
#'   padding does not align decimals under a proportional font, so the
#'   workbook keeps the engine's own convention instead: counts and
#'   the *p*-value right-aligned, the other numeric columns centered.
#'   Same default and same three values as [table_continuous_lm()],
#'   whose `excel` output still uses that convention at every `align`.
#' @param output `r spicy:::.arg_anchor("output")`
#'   Output format. One of:
#'   - `"default"`: an ASCII table object, printed when the call is bare.
#'   - `"data.frame"`: the displayed table with its numbers, one row
#'     per printed row.
#'   - `"long"`: one row per `(variable x group)` (or one row per
#'     `variable` when `by` is not used), with every statistic the
#'     table computes.
#'   - `"tinytable"` (requires `tinytable`)
#'   - `"gt"` (requires `gt`)
#'   - `"flextable"` (requires `flextable`)
#'   - `"excel"` (requires `openxlsx2`)
#'   - `"clipboard"` (requires `clipr`)
#'   - `"word"` (requires `flextable` and `officer`)
#'
#'   gt's Word output does not keep the layout of the table: for a
#'   `.docx`, use `"word"`, or `"flextable"` in a document knitted to Word.
#' @param excel_path File path for `output = "excel"`, ending in
#'   `".xlsx"`, in a directory that exists. A file already at that path
#'   is replaced, unless `excel_append = TRUE`.
#' @param excel_sheet Sheet name for `output = "excel"`. `NULL` (the
#'   default) uses `"Descriptives"`. A name Excel does not accept is an
#'   error, and `excel_append = TRUE` adds the sheet to an existing
#'   workbook (see [table_categorical()]).
#' @param clipboard_delim Delimiter for `output = "clipboard"`
#'   (default: `"\t"`). A cell holding the delimiter itself, a double
#'   quote or a line break is quoted RFC 4180-style, so the grid
#'   survives whatever delimiter you choose.
#' @param word_path File path for `output = "word"`, ending in
#'   `".docx"`, in a directory that exists.
#' @param verbose Logical. If `TRUE`, a message (class `spicy_info`)
#'   names the non-numeric columns left out (default: `FALSE`).
#' @param user_na Logical. If `TRUE` (the default), declared missing
#'   values never reach the numeric summaries: they are excluded like
#'   `NA` and disclosed in the table note (`Declared missing values
#'   removed: ...`); declared-missing `by` values form no group. If
#'   `FALSE`, the declared codes are summarized as ordinary numbers.
#'   See the `r spicy:::.sec_link("Declared missing values", "freq")`
#'   section of [freq()].
#'
#' @param style A journal style: a theme name (`"jama"`, `"nejm"`,
#'   `"lancet"`, `"annals"`, `"apa"`, `"aer"`), a
#'   [spicy_style()] object, or `NULL` (the default). A style only
#'   changes DEFAULTS: any argument you pass explicitly wins over it.
#'   Set `options(spicy.style = )` for document-wide scope. A theme
#'   covers numeric formatting, the word that opens the note and the
#'   abbreviations the note defines, not full editorial conformity;
#'   `?spicy_style` lists the exact rules each one encodes and the
#'   official document they come from. An unknown name is an error.
#' @inheritParams table_categorical
#'
#' @inheritSection freq Declared missing values
#' @inheritSection table_categorical Multiple-comparison adjustment
#'
#' @return `r spicy:::.sec_anchor("Value")`
#'   Depends on `output`:
#' \itemize{
#'   \item `"default"`: a `data.frame` of class
#'     `"spicy_continuous_table"` / `"spicy_table"` carrying the
#'     rendering metadata as attributes. Its columns are internal and can
#'     change without notice: read the numbers from `"data.frame"`,
#'     `"long"`, [broom::tidy()], [broom::glance()] or [as_structured()].
#'     The object is returned visibly, so a bare `table_continuous(...)`
#'     call auto-prints the styled ASCII table at the console while
#'     `t <- table_continuous(...)` stays silent (print `t` to display
#'     the table). The object can be re-coerced via
#'     [as.data.frame.spicy_continuous_table()] or piped into
#'     `broom::tidy()` / `broom::glance()`.
#'   \item `"data.frame"`: the displayed table with its numbers, what
#'     [as.data.frame()][as.data.frame.spicy_continuous_table] of the
#'     default object returns: one row per printed row, the key columns
#'     `variable` (the column name), `label` (the label displayed for
#'     it) and, with `by`, `group` and `.row_role` (`"group"`, or
#'     `"missing"` for the group of missing `by` values), then one column
#'     per displayed column, in the order of the table (`"M"`, `"SD"`,
#'     `"Min"`, `"Max"`, `"95% CI LL"` and `"95% CI UL"`, the bounds
#'     printed under `95% CI`, `"n"`, `"Test"`, `"p"`, `"ES"`, `"SMD"`, the
#'     columns `show_columns` asks for). A cell that
#'     prints several numbers keeps the first in its column and the
#'     others beside it under their names in the long output: `df` and
#'     `df.residual` after `"Test"`, `es_ci_lower` and `es_ci_upper`
#'     after `"ES"` when its interval is printed, `q1` and `q3` after
#'     `"Mdn [Q1, Q3]"`.
#'   \item `"long"`: a plain `data.frame` with one row per
#'     `(variable x group)` and columns `variable`, `label`, `group` and
#'     `.group_role` (the role of `group`: `"group"`, or `"missing"` for
#'     the group of missing `by` values) when `by` is used, `mean`, `sd`,
#'     `min`, `max`,
#'     `ci_lower`, `ci_upper`, `median`, `q1`, `q3`, `iqr`,
#'     `med_ci_lower`, `med_ci_upper`, `n`, `weighted_n`. Every
#'     statistic is computed whatever `show_columns` displays. When
#'     `by` is used, the comparison columns follow (populated on the
#'     first row of each variable block only):
#'     \itemize{
#'       \item `test_type`: test identifier (e.g., `"welch_t"`,
#'         `"welch_anova"`, `"student_t"`, `"anova"`, `"wilcoxon"`,
#'         `"kruskal"`), with `statistic`, `df` and `df.residual` (the
#'         degrees of freedom of a t statistic in `df`, those of an F
#'         statistic in `df` and `df.residual`, as [broom::glance()]
#'         names them), when the test ran (for `p_value`, `statistic` or
#'         an effect size).
#'       \item `p.value`: with the *p*-value only, and `p_unadjusted`
#'         under `p_adjust`.
#'       \item `es_type`: effect-size identifier (`"hedges_g"`,
#'         `"eta2"`, `"r_rb"`, or `"epsilon2"`), `es_value`,
#'         `es_ci_lower`, `es_ci_upper` (the effect size and its
#'         interval).
#'       \item `smd_type`, `smd_value`: the standardized mean
#'         difference; `smd_type` names the kernel the value came from:
#'         `"continuous"` here.
#'     }
#'     The effect-size and SMD columns are there whether or not they were
#'     requested, `NA` when not, so the schema a pipeline indexes into
#'     does not move with an argument (the `weighted_n` rule); the test
#'     columns follow `p_value`.
#'   \item `"tinytable"`: a `tinytable` object.
#'   \item `"gt"`: a `gt_tbl` object.
#'   \item `"flextable"`: a `flextable` object.
#'   \item `"excel"` / `"word"`: writes to disk and returns the file
#'     path invisibly.
#'   \item `"clipboard"`: copies the table and returns the display
#'     `data.frame` invisibly.
#' }
#'
#' The note opens with the sample size, as in [table_categorical()]:
#' "N = 159." or, with `by`, "N = 159: Women (n = 80), Men (n = 79).", the
#' rows the table describes and those of each group (the group of missing
#' `by` values included), a row missing `by` under `drop_na = TRUE` or a
#' weight left out, rows rather than weights under `weights`
#' ("N = 60 (unweighted)."), a row of zero weight left out as it is left
#' out of every statistic, the complete cases of each variable in its n
#' column. `spicy_style(sample_size = "none")` leaves the sentence out;
#' the groups being rows, `sample_size = "header"` keeps it as it is (see
#' [spicy_style()]).
#'
#' The missing-value disclosure (values excluded from the summaries,
#' and rows removed for a missing `by` value under `drop_na = TRUE`)
#' travels with the table on every route, not just the console:
#' `"default"` prints it under the ASCII table, `"tinytable"` / `"gt"` /
#' `"flextable"` / `"word"` carry it as a table note, `"excel"` writes
#' it below the body, and the default object and the data frames of
#' `"data.frame"` / `"long"` keep the whole note as printed, its lead-in
#' included, in `attr(x, "note")` (`NULL` when there is nothing to say),
#' so a pipeline that renders the numbers itself can still state what
#' left the table. The default object also keeps the title it prints in
#' `attr(x, "title")`. On the `"tinytable"` route the
#' note is set one size down; `options(spicy.note_style)` governs that
#' (see [table_regression()]).
#'
#' The Excel sheet carries the same title the console prints on its
#' first row; the table itself starts on row 3.
#'
#' @details
#' # Choosing the statistics
#'
#' `r spicy:::.sec_anchor("Choosing the statistics")`
#' `show_columns` selects which statistics the table displays. The
#' tokens, and the column each one produces:
#'
#' | Token | Column | Statistic |
#' |---|---|---|
#' | `"m"` | `M` | mean |
#' | `"sd"` | `SD` | standard deviation |
#' | `"med"` | `Mdn` | median ([stats::median()]) |
#' | `"iqr"` | `IQR` | interquartile *width*, `Q3 - Q1` |
#' | `"med_iqr"` | `Mdn [Q1, Q3]` | median and the interquartile *interval*, in one compact column |
#' | `"q1"` / `"q3"` | `Q1` / `Q3` | first / third quartile |
#' | `"min"` / `"max"` | `Min` / `Max` | extremes |
#' | `"ci"` | `<level>% CI LL` / `UL` | *t* confidence interval of the mean |
#' | `"med_ci"` | `Mdn <level>% CI LL` / `UL` | exact confidence interval of the median |
#' | `"n"` | `n` | valid observations |
#' | `"weighted_n"` | `Weighted n` | sum of weights (requires `weights`) |
#'
#' The column is the header the table prints. In `output =
#' "data.frame"`, [as.data.frame()][as.data.frame.spicy_continuous_table]
#' and [as_structured()], the columns are named by their keys, the same
#' in every display language and style: the default header in English
#' (`M`; `Mdn`, `Mdn [Q1, Q3]`, `Mdn <level>% CI LL` / `UL` for the
#' median), where the `"jama"` and `"lancet"` styles print `Mean` and
#' `Median`. The note
#' under the table defines the abbreviations these headers show, as the
#' style in force asks (see
#' `r spicy:::.arg_link("abbreviations", "spicy_style")` in [spicy_style()]).
#'
#' Quartiles use [stats::quantile()]'s default type 7. `"iqr"` is the
#' width (one number, the rank mirror of `SD`); `"med_iqr"` shows the
#' interval with its bounds.
#'
#' A character vector is displayed in the order it is written, so
#' `c("med", "q1", "q3", "m", "sd", "n")` puts the median first. A token
#' written twice counts once, where it first appears. An interval comes
#' after the statistic it bounds, `"ci"` after `"m"` and `"med_ci"`
#' after `"med"` or `"med_iqr"`: written before it, it is an error. The
#' per-variable list form below has no written order common to all the
#' variables, so its columns follow the order of the table above, which
#' is also the order of the default display.
#'
#' # Weights
#'
#' `r spicy:::.sec_anchor("Weights")`
#' With `weights`, every displayed statistic uses the
#' **frequency-expansion** convention: for integer weights each
#' statistic equals its unweighted version computed on the data with
#' every row repeated `w` times (`rep(x, w)`), exactly; with all
#' weights equal to 1 every statistic equals its unweighted sibling.
#' The formulas, with \eqn{W = \sum w_i}:
#'
#' * mean: \eqn{\sum w_i x_i / W};
#' * SD: \eqn{\sqrt{\sum w_i (x_i - \bar{x}_w)^2 / (W - 1)}};
#' * quantiles: type-7 positions on the cumulative-weight scale (the
#'   [Hmisc::wtd.quantile()] default algorithm);
#' * CI of the mean: \eqn{\bar{x}_w \pm t_{W-1} \, s_w / \sqrt{W}};
#' * `n` counts the rows used; `"weighted_n"` reports \eqn{W}.
#'
#' These are the conventions of `Hmisc::wtd.mean()` / `wtd.var()` /
#' `wtd.quantile()` (defaults), `matrixStats::weightedSd()`, and
#' `DescTools::Quantile()`, and, for integer weights, of Stata's
#' `[fweight]` and SPSS's `WEIGHT BY`. With `rescale = TRUE` the
#' weights are normalized to sum to the number of observations first,
#' which makes every result invariant to the scale of the weights and
#' makes the SD equal Stata's `[aweight]` / `survey::svyvar()` value,
#' the reading appropriate for sampling weights. Weighted-quantile
#' conventions genuinely differ across software (Stata interpolates
#' nowhere, SAS refuses analytic-weighted quantiles, the survey
#' package offers twelve rules); spicy states its rule here rather
#' than leaving it implicit.
#'
#' Two deliberate refusals: the `"med_ci"` token (an order-statistic
#' interval with no weighted version) and, under `by`, the group tests
#' and effect sizes. A *t*-test printed next to weighted descriptives
#' would silently be unweighted. Set `p_value = FALSE` for weighted
#' descriptives by group, or use [table_continuous_lm()] with
#' `weights` for weighted comparisons. Note that
#' [table_continuous_lm()]'s residual SD answers a different question
#' (model-based, precision-weight convention) and is not expected to
#' match the descriptive SD here.
#'
#' A named list applies a different selection to each variable, with
#' `.default` covering the variables it does not name, as in the case of
#' a table where a skewed variable must be reported as a median while
#' the others keep the mean:
#'
#' ```r
#' show_columns = list(
#'   mvpa    = c("med_iqr", "n"),
#'   sitting = c("med_iqr", "n"),
#'   .default = c("m", "sd", "n")
#' )
#' ```
#'
#' A name that is no variable of the table warns and is left out, as in
#' `labels`.
#'
#' The table's columns are the union of the requested tokens; a cell of
#' a column the variable did not ask for is left blank (structurally
#' empty, not an en dash, which is reserved for an undefined
#' statistic).
#'
#' The table tests what it shows. A variable displaying a median
#' without a mean takes the rank-based test (Wilcoxon rank-sum for
#' two groups, Kruskal-Wallis beyond) and the rank effect size
#' (rank-biserial *r*, \eqn{\varepsilon^2}) when `effect_size` is
#' `"auto"`. The switch is per variable, so a mixed table carries a
#' rank test on its median rows and Welch on its mean rows, and the
#' table note names which test each variable carries. An explicit
#' `test` is sovereign: it applies to every variable, with a warning
#' naming the ones displayed as medians.
#'
#' `"med_ci"` is the exact order-statistic (sign-test) confidence
#' interval: the tightest interval \eqn{[x_{(k)}, x_{(n-k+1)}]} whose
#' binomial coverage still reaches `ci_level`. It is distribution-free
#' and deterministic (no bootstrap, no seed), and its coverage is at
#' least nominal, the same convention as SAS `PROC UNIVARIATE`
#' (`CIPCTLDF`) and `DescTools::MedianCI(method = "exact")`. Below
#' about six observations no interval reaches the requested level; the
#' cells then show an en dash rather than a false interval.
#'
#' `"ci"` is the confidence interval *of the mean*: requested without
#' `"m"` it is dropped with a warning pointing at `"med_ci"`, and
#' `"med_ci"` without a displayed median is dropped likewise. When
#' `show_columns` is supplied it decides the `n` and CI columns on its
#' own, and a contradictory `show_n` / `ci` is reported.
#'
#' # Tests
#'
#' The omnibus test is computed only when `by` is supplied and at
#' least two groups remain after dropping `NA`s, with every group
#' contributing at least two observations. Choice of test family is
#' driven by `test` (see `r spicy:::.arg_link("test")` for the full dispatch
#' and the underlying `stats::` functions called). Whenever the table
#' shows *p*-values, its note names the test behind them ("P-values:
#' Welch t-test.", "P-value:" when the table shows one), each variable
#' beside its own test when they differ. A test shown by its statistic
#' alone (`p_value = FALSE, statistic = TRUE`) is named as the group
#' comparison ("Group comparison: Welch t-test.").
#'
#' # No data in a group
#'
#' A variable with no observed value in a group of `by` (every value
#' missing there, typically a question not asked in that group) has no
#' data in it, which is not a missing answer. Its cells in that group
#' show an en dash, *n* included (`NA` in `output = "long"` and the
#' typed view), its rows there are not counted in the missing values of
#' the note, the comparison and the effect size use the groups with data
#' (with fewer than two, there is no test and its cell is left blank),
#' and the note says so ("No data for X and Y in G.", X and Y the labels
#' of the variables with no data in group G). Without `by`, a variable
#' with no observed value at all is shown the same way ("No data for
#' X."). A declared level of `by` that no row holds keeps its count of
#' zero, and the group of missing `by` values is never such a group.
#'
#' For model-based contrasts (heteroskedasticity-consistent SE,
#' cluster-robust SE, weighted contrasts, fitted means, covariate
#' adjustment), use [table_continuous_lm()].
#'
#' # Effect sizes
#'
#' See `r spicy:::.arg_link("effect_size")` for the dispatch table (canonical
#' measure for each (`test`, `n_groups`) combination) and the
#' validation rules applied to explicit requests.
#'
#' Confidence intervals (enabled with `effect_size_ci = TRUE`) use
#' noncentral *F* inversion for \eqn{\eta^2}, the Hedges-Olkin
#' normal approximation for *g*, the Fisher *z*-transform for *r*,
#' and percentile bootstrap (2,000 replicates) for
#' \eqn{\varepsilon^2}. The bootstrap bounds depend on the random
#' number generator state: call `set.seed()` before the table for
#' reproducible \eqn{\varepsilon^2} intervals (the other three CIs
#' are closed-form and deterministic).
#'
#' For Cohen's *d*, Hays's \eqn{\omega^2}, and Cohen's *f*\eqn{^2}
#' (derived from a fitted, possibly weighted `lm()`), use the
#' model-based companion [table_continuous_lm()].
#'
#' # Standardized mean difference
#'
#' `r spicy:::.sec_anchor("Standardized mean difference")`
#' `smd = TRUE` adds an `SMD` column with the balance diagnostic of
#' the Table 1 literature, in Austin's form (Austin 2009, *Stat Med*
#' 28:3083-3107; Austin 2011, *Multivar Behav Res* 46:399-424):
#'
#' \deqn{\mathrm{SMD} = \frac{\bar{x}_1 - \bar{x}_2}{\sqrt{(s_1^2 +
#' s_2^2) / 2}}}
#'
#' The denominator is the root **mean of the two group variances**,
#' each at \eqn{n - 1}, not the degrees-of-freedom pooled SD. At
#' **equal** group sizes those two denominators are the same, so the
#' SMD is exactly Cohen's *d*; at unequal sizes they part company (on
#' a 4-versus-3 split the SMD is \eqn{-0.51} and *d* is \eqn{-0.54}).
#'
#' `effect_size = "hedges_g"`, two columns to the left, is a third
#' number: *g* applies the small-sample correction *J* on top of *d*,
#' so it **never** equals the SMD. At equal group sizes the ratio
#' \eqn{g / \mathrm{SMD}} is exactly *J* (0.80 at *n* = 3 per group,
#' 0.96 at *n* = 10), approaching 1 only as the sample grows. Read
#' each for what it is; do not recompute one from the other. (The
#' divergence is nameable upstream:
#' `cobalt::col_w_smd(s.d.denom = "pooled")` reproduces this column,
#' `s.d.denom = "hedges"` reproduces `hedges_g`.)
#'
#' Conventions, all deliberate:
#'
#' \itemize{
#'   \item **Signed**, group 1 minus group 2 in the order the table
#'     displays the groups: the two groups sit side by side, so a
#'     bare magnitude would make the reader re-derive a direction the
#'     row already gives. (`tableone` publishes the magnitude;
#'     `cobalt` and `arsenal` sign it the other way, guessing the
#'     second level as "treated".) The threshold in the table note is
#'     read on \eqn{|\mathrm{SMD}|}; the column keeps the sign. No
#'     conditional formatting: spicy never highlights a threshold.
#'   \item **No confidence interval and no p-value, ever.** The SMD
#'     is a descriptive diagnostic; attaching an interval to it
#'     reintroduces the test reasoning the balance literature asks
#'     the reader to drop. This is not a missing feature.
#'   \item **Exactly two groups.** A `by` with three or more is
#'     refused rather than averaged over pairs: an average has no
#'     published reading, and it can sit under the usual threshold
#'     while one pair sits well over it.
#'   \item **Complete cases on the observed groups.** A
#'     `drop_na = FALSE` "(Missing)" group is displayed and never
#'     enters the diagnostic, exactly as the test and the effect size
#'     behave.
#'   \item **Independent of `p_value`.** Turning the SMD on turns
#'     nothing else off. The balance-table idiom is
#'     `smd = TRUE, p_value = FALSE`; you have to write both.
#' }
#'
#' Under `weights`, the means and variances are the weighted ones the
#' `M` and `SD` columns already display (the frequency convention
#' of the `r spicy:::.sec_link("Weights")`
#' section), from the same producer, so the column
#' cannot contradict its neighbors. One consequence follows and is
#' intended: a frequency weight is a number of copies, so the
#' weighted SMD is **not invariant to the scale of the weights**
#' (multiplying every weight by ten moves it, as it moves the `SD`
#' column). `rescale = TRUE` normalizes the weights to sum to *n*,
#' restores scale invariance, and is the form to use for sampling
#' weights in a data frame. On a survey design, [table_continuous_svy()]
#' gives the same column from the design's means and variances.
#'
#' A cell is an en-dash when the diagnostic applies but cannot be
#' estimated: both groups constant at different values (an infinite
#' standardized distance, disclosed by a warning), or a group with
#' too little data to have a variance (silent: the `SD` cell beside
#' it already says so). Two groups constant at the *same* value are
#' perfectly balanced and print `0.00`.
#'
#' # Display conventions
#'
#' Decimal alignment, *p*-value formatting, and required suggested
#' packages per output engine are documented under
#' `r spicy:::.arg_link("align")`,
#' `r spicy:::.arg_link("p_digits")`, and `r spicy:::.arg_link("output")`
#' respectively.
#'
#' Non-numeric columns are silently dropped (set `verbose = TRUE` to
#' see which columns were excluded). When a constant column is
#' passed, its statistics are reported exactly: SD is `0.00` and the
#' CI degenerates to `[m, m]`. An en-dash cell appears only when a
#' statistic is undefined (fewer than two valid observations).
#'
#' @references
#' American Psychological Association. (2020). *Publication manual of the
#' American Psychological Association* (7th ed.).
#' \doi{10.1037/0000165-000}
#'
#' Austin, P. C. (2009). Balance diagnostics for comparing the
#' distribution of baseline covariates between treatment groups in
#' propensity-score matched samples. *Statistics in Medicine*, 28(25),
#' 3083-3107. \doi{10.1002/sim.3697}
#'
#' Austin, P. C. (2011). An introduction to propensity score methods for
#' reducing the effects of confounding in observational studies.
#' *Multivariate Behavioral Research*, 46(3), 399-424.
#' \doi{10.1080/00273171.2011.568786}
#'
#' Vandenbroucke, J. P., von Elm, E., Altman, D. G., Gøtzsche, P. C.,
#' Mulrow, C. D., Pocock, S. J., Poole, C., Schlesselman, J. J., &
#' Egger, M. (2007). Strengthening the reporting of observational studies
#' in epidemiology (STROBE): Explanation and elaboration. *PLoS
#' Medicine*, 4(10), e297. \doi{10.1371/journal.pmed.0040297}
#'
#' @family spicy tables
#' @seealso [table_outcome()] for the transposed shape: ONE continuous
#'   outcome across the levels of SEVERAL groupings, one block of rows
#'   per grouping. Several outcomes across one grouping is this
#'   function; one outcome across one or more groupings is that one;
#'   [table_continuous_lm()] for the model-based companion
#'   (heteroskedasticity-consistent SE, cluster-robust SE, weighted
#'   contrasts, fitted means);
#'   [table_categorical()] for categorical variables;
#'   [freq()] for one-way frequency tables;
#'   [cross_tab()] for two-way cross-tabulations.
#'
#' @examples
#' # --- Basic usage ---------------------------------------------------------
#'
#' # Default: ASCII console table.
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, wellbeing_score)
#' )
#'
#' # Grouped by education (Welch p-value added by default).
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, wellbeing_score),
#'   by = education
#' )
#'
#' # Test statistic alongside the p-value.
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, wellbeing_score),
#'   by = education,
#'   statistic = TRUE
#' )
#'
#' # --- Choosing the statistics --------------------------------------------
#'
#' # Median and interquartile range instead of mean and SD.
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, wellbeing_score),
#'   show_columns = c("med_iqr", "n")
#' )
#'
#' # Median with its exact (order-statistic) confidence interval.
#' table_continuous(
#'   sochealth,
#'   select = bmi,
#'   show_columns = c("med", "iqr", "med_ci", "n")
#' )
#'
#' # One selection per variable. A skewed variable that a scoring
#' # protocol requires in median and IQR (the IPAQ case) sits next to
#' # variables kept in mean and SD; each row is tested the way it is
#' # displayed, and the note says so.
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, life_sat_health, wellbeing_score),
#'   by = sex,
#'   show_columns = list(
#'     life_sat_health = c("med_iqr", "n"),
#'     .default = c("m", "sd", "n")
#'   )
#' )
#'
#' # --- Effect sizes -------------------------------------------------------
#'
#' # Auto-selected effect size with confidence interval (Hedges's g for
#' # binary `by`, eta squared for k > 2).
#' table_continuous(
#'   sochealth,
#'   select = wellbeing_score,
#'   by = sex,
#'   effect_size = "auto",
#'   effect_size_ci = TRUE
#' )
#'
#' # Explicit effect-size measure.
#' table_continuous(
#'   sochealth,
#'   select = wellbeing_score,
#'   by = education,
#'   effect_size = "eta2",
#'   effect_size_ci = TRUE,
#'   effect_size_digits = 3
#' )
#'
#' # --- Selection helpers --------------------------------------------------
#'
#' # Regex selection.
#' table_continuous(
#'   sochealth,
#'   select = "^life_sat",
#'   regex = TRUE
#' )
#'
#' # Pretty labels keyed by column name.
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, life_sat_health),
#'   labels = c(
#'     bmi = "Body mass index",
#'     life_sat_health = "Satisfaction with health"
#'   )
#' )
#'
#' # --- Output formats -----------------------------------------------------
#'
#' # The rendered outputs below all wrap the same call:
#' #   table_continuous(sochealth,
#' #                    select = c(bmi, wellbeing_score),
#' #                    by = sex)
#' # only `output` changes. Assign each result to a variable -- some
#' # engines auto-print as a console-friendly text fallback inside
#' # the `?` help viewer.
#'
#' # Wide / long data.frame (synonyms): one row per (variable x group).
#' table_continuous(
#'   sochealth,
#'   select = c(bmi, wellbeing_score),
#'   by = sex,
#'   output = "data.frame"
#' )
#'
#' \donttest{
#' # Rendered HTML / docx objects -- best viewed inside a
#' # Quarto / R Markdown document or a pkgdown article.
#' if (requireNamespace("tinytable", quietly = TRUE)) {
#'   tt <- table_continuous(
#'     sochealth, select = c(bmi, wellbeing_score), by = sex,
#'     output = "tinytable"
#'   )
#'   # A sentence of the note in Typst markup, passed unescaped by `I()`:
#'   # the call of a footnote, set in superscript in a Typst document.
#'   tt <- table_continuous(
#'     sochealth, select = bmi,
#'     note_add = I("Self-reported weight.#super[a]"),
#'     output = "tinytable"
#'   )
#'   tinytable::save_tt(tt, output = "typst")
#' }
#' if (requireNamespace("gt", quietly = TRUE)) {
#'   tbl <- table_continuous(
#'     sochealth, select = c(bmi, wellbeing_score), by = sex,
#'     output = "gt"
#'   )
#' }
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   ft <- table_continuous(
#'     sochealth, select = c(bmi, wellbeing_score), by = sex,
#'     output = "flextable"
#'   )
#' }
#'
#' # Excel and Word: write to a temporary file.
#' if (requireNamespace("openxlsx2", quietly = TRUE)) {
#'   tmp <- tempfile(fileext = ".xlsx")
#'   table_continuous(
#'     sochealth, select = c(bmi, wellbeing_score), by = sex,
#'     output = "excel", excel_path = tmp
#'   )
#'   unlink(tmp)
#' }
#' if (
#'   requireNamespace("flextable", quietly = TRUE) &&
#'     requireNamespace("officer", quietly = TRUE)
#' ) {
#'   tmp <- tempfile(fileext = ".docx")
#'   table_continuous(
#'     sochealth, select = c(bmi, wellbeing_score), by = sex,
#'     output = "word", word_path = tmp
#'   )
#'   unlink(tmp)
#' }
#' }
#'
#' \dontrun{
#' # Clipboard: writes to the system clipboard.
#' table_continuous(
#'   sochealth, select = c(bmi, wellbeing_score), by = sex,
#'   output = "clipboard"
#' )
#' }
#'
#' @inheritSection freq Rounding
#' @export
table_continuous <- function(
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
  effect_size = c(
    "none",
    "auto",
    "hedges_g",
    "eta2",
    "r_rb",
    "epsilon2"
  ),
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
  output = c(
    "default",
    "data.frame",
    "long",
    "tinytable",
    "gt",
    "flextable",
    "excel",
    "clipboard",
    "word"
  ),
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
) {
  .p_family_enter(parent.frame())
  # A journal / locale style only moves DEFAULTS (see `?spicy_style`).
  .style_pushed <- .style_begin(style, match.call(), environment())
  on.exit(.style_end(.style_pushed), add = TRUE)

  # --- validation ---
  .check_data_frame(data, "table_continuous")
  validate_ci_level(ci_level)
  # One number of decimals for the table, or one per variable: `digits`
  # is then the table's number, the one the variables not named keep.
  digits_arg <- .continuous_digits_arg(
    digits,
    style,
    formals(table_continuous)$digits
  )
  digits <- digits_arg$table
  effect_size_digits <- validate_digit_arg(
    effect_size_digits,
    "effect_size_digits"
  )
  p_digits <- validate_digit_arg(p_digits, "p_digits", min = 1L)
  validate_decimal_mark(decimal_mark)
  .check_labels_arg(labels)
  .check_note_labels_arg(note_labels)
  .check_note_args(note, note_add, note_source)
  note <- .note_raw_arg(note)
  note_add <- .note_raw_arg(note_add)
  note_source <- .note_raw_arg(note_source)
  for (.lname in c(
    "statistic",
    "effect_size_ci",
    "smd",
    "show_n",
    "ci",
    "regex",
    "drop_na",
    "verbose",
    "user_na"
  )) {
    validate_logical_scalar(get(.lname), .lname)
  }

  # `effect_size` names a measure; the logical it once took is defunct,
  # and so are the spellings renamed in 0.14.0.
  .check_effect_size_not_logical(effect_size, "`effect_size = \"auto\"`")
  .check_effect_size_renamed(effect_size, .ES_RENAMED_DESC)
  effect_size_explicit <- !missing(effect_size)
  effect_size <- spicy_match_arg(effect_size)

  if (
    !is.null(p_value) &&
      (!is.logical(p_value) || length(p_value) != 1L || is.na(p_value))
  ) {
    spicy_abort(
      "`p_value` must be TRUE, FALSE, or NULL.",
      class = "spicy_invalid_input"
    )
  }
  output <- spicy_match_arg(output)
  output <- .output_for_file(file, output)
  .check_output_files(
    output,
    excel_path = excel_path,
    excel_sheet = excel_sheet,
    excel_append = excel_append,
    word_path = word_path,
    word_append = word_append
  )
  .warn_ignored_output_args(output, names(match.call()))
  # Decision 16: NULL resolves to the family's registry sheet name,
  # keeping the usage line of the Rd clean of a display string.
  if (is.null(excel_sheet)) {
    excel_sheet <- .excel_default_sheet("excel_sheet_continuous")
  }
  # `missing()` must be read BEFORE the enum is resolved: an explicit
  # `test` is sovereign (no automatic switch to the rank family), and
  # an explicit `show_n` / `ci` contradicting `show_columns` must be
  # reported rather than silently overruled.
  test_explicit <- !missing(test)
  show_n_explicit <- !missing(show_n)
  ci_explicit <- !missing(ci)
  test <- spicy_match_arg(test)
  align <- spicy_match_arg(align)

  # --- by (grouping) handling ---
  group_quo <- rlang::enquo(by)
  has_group <- !rlang::quo_is_null(group_quo)
  group_col_name <- NULL

  if (has_group) {
    group_col_name <- resolve_single_column_selection(group_quo, data, "by")
  }

  .check_desc_p_adjust(p_adjust, has_group, p_value)
  p_value_explicit <- !is.null(p_value)
  if (!p_value_explicit) {
    p_value <- has_group
  }
  has_es_request <- !identical(effect_size, "none")
  if (!has_group) {
    # Without `by` there is nothing to compare: what the call asked of the
    # comparison is ignored, and the warning names what it typed and
    # nothing else.
    .warn_ignored(
      c("p_value", "statistic", "test", "effect_size", "effect_size_ci")[c(
        p_value_explicit && p_value,
        statistic,
        test_explicit,
        effect_size_explicit && has_es_request,
        effect_size_ci
      )],
      "when `by` is not used"
    )
    p_value <- FALSE
  } else if (
    test_explicit &&
      !p_value &&
      !statistic &&
      !has_es_request &&
      !effect_size_ci
  ) {
    .warn_ignored(
      "test",
      "when `p_value`, `statistic`, `effect_size`, and `effect_size_ci` are all turned off"
    )
  }
  do_test <- (p_value || statistic) && has_group

  if (smd && !has_group) {
    .warn_ignored(
      "smd",
      "when `by` is not used: a standardized mean difference compares two groups"
    )
  }
  do_smd <- smd && has_group
  if (!drop_na && !has_group) {
    .warn_ignored("drop_na", .drop_na_ignored_reason())
  }
  if (effect_size_ci && !has_es_request && has_group) {
    spicy_warn(
      "`effect_size_ci` implies `effect_size != \"none\"`. Defaulting to `effect_size = \"auto\"`.",
      class = "spicy_ignored_arg"
    )
    effect_size <- "auto"
    has_es_request <- TRUE
  }
  do_es <- has_es_request && has_group
  # Effect size needs test computation even if p_value/statistic are FALSE
  if (do_es && !do_test) {
    do_test <- TRUE
  }

  # --- weights (decision 17: frequency-expansion convention) --------------
  # Same resolver and validation as table_continuous_lm(); the
  # `rescale` grammar (weights normalized to sum to n) is shared with
  # table_categorical() and read from the same option.
  weights_quo <- rlang::enquo(weights)
  weights_name <- detect_weights_column_name(weights_quo, data)
  weights_vec <- resolve_weights_argument(weights_quo, data, "weights")
  validate_logical_scalar(rescale, "rescale")
  n_na_weights <- 0L
  if (!is.null(weights_vec)) {
    # NA weights are legal: those rows leave the analytic sample and
    # the exclusion is disclosed in the table note. Only genuinely
    # non-finite values (Inf, -Inf, NaN) are rejected.
    .check_weights_values(weights_vec)
    n_na_weights <- sum(is.na(weights_vec))
    # The group tests (Welch/Student t, ANOVA, rank tests) and their
    # effect sizes have no weighted version here; the weighted
    # comparison lives in table_continuous_lm(weights = ). Hard
    # refusal rather than silently unweighted inference next to
    # weighted descriptives.
    #
    # What this refusal protects is INFERENCE: a p-value, a test
    # statistic, an effect size read against an interval. A balance
    # diagnostic is a different object, and the standardized mean
    # difference is deliberately outside the condition below: it
    # carries no p and no interval (that absence is the reason the
    # Table 1 literature substitutes it for the test), and it is
    # computed from the very weighted means and variances the M and SD
    # columns display -- one shared producer,
    # `.prep_variable_weights()`. It therefore cannot be "silently
    # unweighted inference next to weighted descriptives", which is
    # exactly what this refusal exists to prevent.
    if (has_group && (do_test || do_es)) {
      spicy_abort(
        c(
          "Weighted group TESTS and effect sizes are not implemented.",
          "i" = paste0(
            "Set `p_value = FALSE` (and `statistic = FALSE`, ",
            "`effect_size = \"none\"`) for weighted descriptives ",
            "by group. `smd = TRUE` IS available under weights (a ",
            "descriptive balance diagnostic, not a test); use ",
            "`table_continuous_lm(weights = )` for weighted ",
            "comparisons."
          )
        ),
        class = "spicy_not_implemented"
      )
    }
  } else if (isTRUE(rescale) && !missing(rescale)) {
    .warn_ignored("rescale", "when `weights` is not supplied")
  }

  # --- column selection ---
  # The `by` and weights columns are outside the selection: `everything()`
  # and the other helpers skip them, and pointing at one in `select`, by
  # name or by position, is an error.
  roles <- c(by = group_col_name, weights = weights_name)
  if (regex) {
    if (missing(select)) {
      select <- ".*"
    }
    if (!is.character(select) || length(select) != 1L || is.na(select)) {
      spicy_abort(
        "When `regex = TRUE`, `select` must be a single character pattern.",
        class = "spicy_invalid_input"
      )
    }
    sel_names <- grep(select, setdiff(names(data), roles), value = TRUE)
  } else {
    sel_names <- .resolve_selection_without(
      rlang::enquo(select),
      data,
      roles = roles
    )
  }

  exclude_names <- resolve_multi_column_selection(
    rlang::enquo(exclude),
    data,
    "exclude"
  )
  all_cols <- setdiff(sel_names, exclude_names)
  # dplyr, not `[`: a data.table reads a character `i` as a join.
  numeric_cols <- all_cols[vapply(
    all_cols,
    function(nm) is.numeric(data[[nm]]),
    logical(1)
  )]
  work <- dplyr::select(data, tidyselect::all_of(numeric_cols))

  # bit64::integer64 passes the is.numeric() filter above, but every
  # statistic downstream reads its raw int64 bit patterns as garbage
  # near 1e-323 (M = 0.00, Min = Max = 0.00); an integer64 `by` shows
  # denormal-double group labels unless the bit64 namespace happens
  # to be loaded. Refuse both loudly, listing the offenders.
  .check_integer64_columns(work, numeric_cols, "table_continuous")
  .check_integer64_columns(data, group_col_name, "table_continuous")

  if (verbose) {
    .inform_ignored_non_numeric(
      "table_continuous",
      setdiff(all_cols, numeric_cols)
    )
  }

  if (length(numeric_cols) == 0L) {
    .abort_empty_selection("select", "numeric")
  }
  digits_by_var <- .continuous_digits_by_var(
    digits_arg$named,
    numeric_cols,
    digits
  )

  # Declared missing values (see the "Declared missing values" section
  # of ?freq): with `user_na = TRUE` declared codes become regular NA
  # before any summary is computed (they must never reach a mean);
  # with `user_na = FALSE` the declaration is dropped and the codes
  # are summarized as ordinary numbers.
  resolve_user_na <- function(v) {
    if (isTRUE(user_na)) .user_na_to_na(v) else .user_na_zap(v)
  }

  # Truthfulness ledger (mirrors table_categorical()'s drop_na
  # disclosure): per-variable NA counts excluded from the summaries
  # (split between regular NA and declared missing values), plus the
  # count of rows removed for a missing `by` value when
  # drop_na = TRUE. Surfaced as a "Missing values removed: ..." table
  # note -- the READER must be able to see what left the table.
  na_dropped <- integer(0)
  user_na_dropped <- integer(0)
  for (.nm in numeric_cols) {
    .col <- work[[.nm]]
    .n_user <- if (user_na) sum(.user_na_mask(.col)) else 0L
    .col <- resolve_user_na(.col)
    work[[.nm]] <- .col
    if (.n_user > 0L) {
      user_na_dropped[[.nm]] <- .n_user
    }
    .nd <- sum(is.na(.col)) - .n_user
    if (.nd > 0L) {
      na_dropped[[.nm]] <- .nd
    }
  }
  by_na_dropped <- 0L
  build_missing_note <- function() {
    # Each variable is named by its label in the apparatus (`note_labs`
    # below), and `by`, last, as the title names it (`by_note` below).
    label_of <- stats::setNames(note_labs, numeric_cols)
    na_dropped <- .with_group_counts(
      .label_counts(na_dropped, label_of),
      by_note,
      by_na_dropped
    )
    user_na_dropped <- .label_counts(user_na_dropped, label_of)
    parts <- character(0)
    if (length(na_dropped)) {
      parts <- c(
        parts,
        paste0(
          spicy_str("note_missing_removed"),
          .join_note_vars(
            spicy_fmt("note_missing_item", names(na_dropped), na_dropped)
          ),
          "."
        )
      )
    }
    if (length(user_na_dropped)) {
      parts <- c(
        parts,
        paste0(
          spicy_str("note_declared_missing_removed"),
          .join_note_vars(
            spicy_fmt(
              "note_missing_item",
              names(user_na_dropped),
              user_na_dropped
            )
          ),
          "."
        )
      )
    }
    if (n_na_weights > 0L) {
      parts <- c(
        parts,
        spicy_fmt(
          "note_rows_missing_weights",
          weights_note %||% spicy_str("note_weights_fallback"),
          n_na_weights
        )
      )
    }
    # Last, the variables with no data in a group (or, without `by`, no
    # observed value at all), each named by its label in the apparatus.
    parts <- c(
      parts,
      if (has_group) {
        .no_data_sentences(note_labs, unname(nodata_groups))
      } else if (length(nodata_vars)) {
        .no_data_sentences(note_labs[match(nodata_vars, numeric_cols)])
      }
    )
    if (length(parts)) paste(parts, collapse = " ") else NULL
  }

  # The sample size, the first sentence of the note, as in
  # table_categorical() (decision (c) of
  # dev/decisions/2026-10-28-note-effectif.md): the rows of the data the
  # table describes, less those a missing or zero weight takes out of it
  # (as they leave the n column), and under
  # `by` the rows of each group, in table order and under the label the
  # rows show, the group of missing `by` values of `drop_na = FALSE`
  # included, so that the n add up to N. Under `drop_na = TRUE` a row
  # missing `by` leaves every variable and is not in N (the missing-values
  # sentence counts it). One N per table: the complete cases of a variable
  # are in its n column. `groups` and `group_levels` are read when the note
  # is built.
  build_size_note <- function() {
    rows_in <- .weighted_rows_in(weights_vec, nrow(data))
    weighted <- !is.null(weights_vec)
    if (!has_group) {
      return(.sample_size_sentence(sum(rows_in), weighted = weighted))
    }
    .sample_size_sentence(
      groups = .group_row_counts(groups, group_levels, rows_in),
      weighted = weighted
    )
  }

  # Decision 17: a weighted table SAYS it is weighted (STROBE-style
  # disclosure -- the reader must know the estimates are not raw).
  build_weights_note <- function() {
    if (is.null(weights_vec)) {
      return(NULL)
    }
    spicy_fmt(
      "note_weighted_by",
      weights_note %||% spicy_str("note_weights_fallback")
    )
  }

  # --- displayed columns (show_columns) ---
  # `show_columns = NULL` reproduces the historical display exactly, so
  # the legacy toggles keep their meaning; a non-NULL `show_columns` is
  # sovereign and a contradictory `show_n` / `ci` is reported.
  legacy_tokens <- order_continuous_tokens(c(
    "m",
    "sd",
    "min",
    "max",
    if (isTRUE(ci)) "ci",
    if (isTRUE(show_n)) "n"
  ))
  col_spec <- resolve_continuous_show_columns(
    show_columns,
    numeric_cols,
    legacy_tokens
  )
  tokens_by_var <- col_spec$per_var
  tokens_union <- col_spec$union
  if (!is.null(show_columns)) {
    if (show_n_explicit && !identical(isTRUE(show_n), "n" %in% tokens_union)) {
      spicy_warn(
        "`show_n` is ignored: `show_columns` decides whether the `n` column is shown (add or drop the \"n\" token).",
        class = "spicy_ignored_arg"
      )
    }
    if (ci_explicit && !identical(isTRUE(ci), "ci" %in% tokens_union)) {
      spicy_warn(
        "`ci` is ignored: `show_columns` decides whether the mean confidence interval is shown (add or drop the \"ci\" token).",
        class = "spicy_ignored_arg"
      )
    }
  }
  show_n <- "n" %in% tokens_union
  ci <- "ci" %in% tokens_union

  # Decision-17 token guards: the order-statistic median CI has no
  # weighted version, and the weighted-count column has nothing to
  # show without weights. Both are hard refusals, not silent blanks.
  if (!is.null(weights_vec) && "med_ci" %in% tokens_union) {
    spicy_abort(
      c(
        "The median confidence interval is not available with `weights`.",
        "i" = paste0(
          "`med_ci` is an order-statistic interval with no weighted ",
          "version; drop the \"med_ci\" token from `show_columns`."
        )
      ),
      class = "spicy_not_implemented"
    )
  }
  if (is.null(weights_vec) && "weighted_n" %in% tokens_union) {
    spicy_abort(
      "The \"weighted_n\" column requires `weights`.",
      class = "spicy_invalid_input"
    )
  }

  # A variable displaying a median-based position statistic WITHOUT the
  # mean is a "median variable": the table must not test a mean it does
  # not show, so its default test switches to the rank family below.
  median_only <- vapply(
    numeric_cols,
    function(nm) {
      tk <- tokens_by_var[[nm]]
      any(.continuous_median_tokens %in% tk) && !("m" %in% tk)
    },
    logical(1)
  )
  names(median_only) <- numeric_cols
  auto_rank <- !test_explicit & median_only
  if (test_explicit && any(median_only) && (do_test || do_es)) {
    spicy_warn(
      c(
        sprintf(
          "`test = \"%s\"` is applied to variables displaying a median without a mean: %s.",
          test,
          paste(sprintf("`%s`", numeric_cols[median_only]), collapse = ", ")
        ),
        "i" = "Drop `test` to let those variables use the rank-based test, or add \"m\" to their `show_columns`."
      ),
      class = "spicy_caveat"
    )
  }

  # --- label detection (shared family contract) ---
  # A name of `labels` or `note_labels` that is no variable of the table
  # warns, and is left out.
  .warn_unknown_label_names(
    c(numeric_cols, group_col_name, weights_name),
    labels,
    note_labels
  )
  weights_note <- .weights_note_label(weights_name, data, labels, note_labels)
  var_labels <- resolve_variable_labels(data, numeric_cols, labels)
  by_label <- if (has_group) {
    resolve_variable_labels(data, group_col_name, labels)
  }
  # The labels of the apparatus: the title and the note name a variable as
  # `note_labels` names it, else as the rows do.
  note_labs <- .note_labels_of(numeric_cols, var_labels, note_labels)
  by_note <- if (has_group) {
    .note_labels_of(group_col_name, by_label, note_labels)
  }
  .check_note_label_collisions(
    c(numeric_cols, group_col_name),
    c(var_labels, by_label),
    c(note_labs, by_note),
    note_labels
  )

  # --- computation ---
  # Statistics per vector: `.continuous_compute_one()`, shared with
  # `table_outcome()`.

  # Test actually used per variable, for the disclosure note: the table
  # must say which test each row carries when they differ. NA where no
  # test ran (no `by`, or a variable with too few observations).
  test_used <- stats::setNames(
    rep(NA_character_, length(numeric_cols)),
    numeric_cols
  )
  # The number of groups each variable's test compared: a variable with
  # no data in a group is tested on fewer groups than its neighbors.
  n_test_groups <- stats::setNames(
    rep(NA_integer_, length(numeric_cols)),
    numeric_cols
  )
  # The groups in which each variable has no data (with `by`), and the
  # variables with no observed value at all (without it). See below.
  nodata_groups <- stats::setNames(
    rep(list(character(0)), length(numeric_cols)),
    numeric_cols
  )
  nodata_vars <- character(0)
  # Display label of the missing-`by` group when one is shown (NA
  # otherwise). Recorded here so the typed view can flag that row by
  # its KEY: the label itself is a display string, and a translated one
  # at that.
  missing_group_label <- NA_character_
  # The two group levels the SMD subtracts, in display order. Empty
  # without `by`, where the column does not exist.
  real_group_levels <- character(0)

  if (has_group) {
    # `by` follows the same `user_na` contract as the summarized
    # variables: declared-missing group values are missing by default
    # (no group is formed), valid group codes with user_na = FALSE. A
    # labelled `by` names its groups by their value labels
    # (`.group_display()`).
    groups <- .group_display(resolve_user_na(data[[group_col_name]]))
    .check_grouping_named(groups, sprintf("`by` (`%s`)", group_col_name))
    n_na_groups <- sum(is.na(groups))
    if (drop_na) {
      .check_grouping_observed(groups, sprintf("`by` (`%s`)", group_col_name))
    }
    # The rows removed for a missing `by` are disclosed in the note, as
    # in the rest of the family: the default is not worth a warning.
    if (drop_na && n_na_groups > 0L) {
      by_na_dropped <- n_na_groups
    }
    # NA-preserving copy for inference: the omnibus test and effect
    # size always run on the observed groups only, whether missing
    # `by` rows are removed (drop_na = TRUE) or displayed as a
    # "(Missing)" group (drop_na = FALSE) -- show the missing, test
    # the observed, matching table_categorical().
    groups_obs <- groups
    # The family's order of the groups (`.group_levels()`): a factor
    # keeps its declared levels, any other `by` (character, logical,
    # numeric, haven labelled) is sorted in the C locale.
    group_levels <- .group_levels(groups)
    # The REAL groups of the table, captured at their construction site
    # and BEFORE the "(Missing)" pseudo-level is appended below. The SMD
    # counts on this, and on nothing derived by name: the missing label
    # is a display string, translated or relabeled. One missing `by`
    # value must not turn a two-group table into a refused three-group
    # one.
    real_group_levels <- as.character(group_levels)
    if (do_smd && length(real_group_levels) != 2L) {
      spicy_abort(
        c(
          sprintf(
            "`smd = TRUE` requires exactly two groups in `by` (found %d).",
            length(real_group_levels)
          ),
          "i" = "The standardized mean difference is a two-group balance diagnostic (Austin 2009); there is no published reading of an average over pairs.",
          # The count is of DECLARED levels, so a subset() that left an
          # empty level behind lands here too -- and filtering again
          # would not help. Name `droplevels()`, or the hint sends the
          # commonest caller in a circle.
          "i" = "Compare two groups at a time: filter `by` to a pair of levels, and `droplevels()` if a declared level is now empty."
        ),
        class = "spicy_not_implemented"
      )
    }
    # A variable with no observed value in a group (every value missing
    # there, typically a question not asked in that group) has no data
    # in it, which is not a missing answer: its cells in that group show
    # the undefined mark, n included, its rows there leave the
    # missing-value count, the comparison runs on the groups with data,
    # and the note says so. Read on the REAL groups (the "(Missing)"
    # group of `drop_na = FALSE` never is one) and on the variable after
    # `user_na`.
    for (nm in numeric_cols) {
      nodata_groups[[nm]] <- .no_data_groups(
        work[[nm]],
        groups_obs,
        real_group_levels
      )
    }
    if (!drop_na && n_na_groups > 0L) {
      # Display label for the missing-`by` group. Every level of `by` is
      # displayed, a declared one nobody holds included (an empty group),
      # so one with this label is refused, as in table_categorical()
      # (`.abort_label_collision()`).
      missing_label <- spicy_str("row_missing_level")
      g_values <- unique(c(
        as.character(groups[!is.na(groups)]),
        as.character(group_levels)
      ))
      if (missing_label %in% g_values) {
        .abort_label_collision(
          missing_label,
          group_col_name,
          "level",
          "the row spicy adds for missing values",
          "row",
          "row_missing_level",
          "(Not stated)"
        )
      }
      group_levels <- c(as.character(group_levels), missing_label)
      groups <- as.character(groups)
      groups[is.na(groups)] <- missing_label
      missing_group_label <- missing_label
    }
    rows <- list()
    for (i in seq_along(numeric_cols)) {
      nm <- numeric_cols[i]
      # The table tests what it shows: a variable displaying a median
      # without a mean takes the rank-based test unless `test` was
      # given explicitly.
      var_test <- if (isTRUE(auto_rank[[nm]])) "nonparametric" else test

      # --- group-comparison test ---
      test_row <- data.frame(
        test_type = NA_character_,
        statistic = NA_real_,
        df1 = NA_real_,
        df2 = NA_real_,
        p.value = NA_real_,
        stringsAsFactors = FALSE
      )
      zero_resid <- FALSE
      if (do_test) {
        xvec <- work[[nm]]
        gvec <- groups_obs
        complete <- !is.na(xvec) & !is.na(gvec)
        xvec <- xvec[complete]
        gvec <- gvec[complete]
        if (is.factor(gvec)) {
          gvec <- droplevels(gvec)
        } else {
          # Pin the test's group order to the displayed order
          # (appearance): the formula interface of t.test() /
          # wilcox.test() would otherwise re-sort a bare character /
          # numeric `by` and flip the sign convention of the displayed
          # statistic relative to the table rows.
          gvec <- droplevels(
            factor(as.character(gvec), levels = as.character(group_levels))
          )
        }
        n_valid_groups <- length(unique(gvec))
        # Need at least 2 groups with >=2 obs each for a test
        grp_n <- table(gvec)
        testable <- n_valid_groups >= 2L && all(grp_n >= 2L)
        if (testable) {
          # Per-variable degradation: a test that errors on degenerate
          # data (e.g. t.test()'s "data are essentially constant" on a
          # within-group-constant variable) must not kill the whole
          # multi-variable table. The row keeps NA test columns, the
          # warning says which variable failed and why, and the other
          # variables are unaffected (audit phase 2, finding 27).
          n_test_groups[[nm]] <- n_valid_groups
          test_row <- if (length(unique(xvec)) < 2L) {
            # A variable with no variance has no test: `t.test()` stops
            # on it, and the rank tests return p = 1 or NaN, a p-value
            # of nothing. Same refusal as `table_continuous_svy()`.
            spicy_warn(
              c(
                sprintf(
                  "The group-comparison test failed for `%s` (the variable has no variance); its test columns are NA.",
                  nm
                ),
                "i" = "Other selected variables are unaffected."
              ),
              class = "spicy_undefined_stat"
            )
            test_row
          } else if (
            !identical(var_test, "nonparametric") &&
              .within_groups_constant(xvec, gvec)
          ) {
            # Each group constant on its own value: the residual variance
            # is zero and a comparison of means has nothing to infer, its
            # effect size included -- one warning for the variable. A rank
            # test reads the order of the values, not their variance, and
            # runs: the Wilcoxon test of two groups of five at 4 and 6
            # gives p = .008, as `wilcox.test()` does.
            zero_resid <- TRUE
            spicy_warn(
              c(
                sprintf(
                  "The group-comparison test failed for `%s` (the residual variance is zero); its test columns are NA.",
                  nm
                ),
                "i" = "Other selected variables are unaffected."
              ),
              class = "spicy_undefined_stat"
            )
            test_row
          } else {
            tryCatch(
              run_group_test(xvec, gvec, n_valid_groups, var_test),
              error = function(e) {
                spicy_warn(
                  c(
                    sprintf(
                      "The group-comparison test failed for `%s` (%s); its test columns are NA.",
                      nm,
                      conditionMessage(e)
                    ),
                    "i" = "Other selected variables are unaffected. For near-constant data, `test = \"nonparametric\"` may still be defined, or set `p_value = FALSE`."
                  ),
                  class = "spicy_undefined_stat"
                )
                test_row
              }
            )
          }
          # The note names the test a variable carries, and only one
          # that ran.
          if (!is.na(test_row$test_type)) {
            test_used[[nm]] <- var_test
          }
        }
      }

      # --- effect size ---
      es_row <- data.frame(
        es_type = NA_character_,
        es_value = NA_real_,
        es_ci_lower = NA_real_,
        es_ci_upper = NA_real_,
        stringsAsFactors = FALSE
      )
      if (do_es) {
        if (testable && !zero_resid) {
          # The effect size follows the test the variable actually
          # carries: a rank-switched variable gets the rank homolog
          # (rank-biserial r / epsilon-squared).
          chosen_es <- resolve_effect_size_choice(
            effect_size,
            n_valid_groups,
            var_test,
            explicit = effect_size_explicit
          )
          if (!identical(chosen_es, "none")) {
            # Same per-variable degradation as the test above: an
            # effect size that errors or is undefined (e.g. Hedges' g
            # with a zero pooled SD) becomes an NA cell with a classed
            # warning instead of a crash or a printed Inf.
            es_row <- tryCatch(
              compute_effect_size(
                xvec,
                gvec,
                n_valid_groups,
                var_test,
                ci_level,
                type = chosen_es
              ),
              error = function(e) {
                spicy_warn(
                  sprintf(
                    "The effect size failed for `%s` (%s); its cells are NA.",
                    nm,
                    conditionMessage(e)
                  ),
                  class = "spicy_undefined_stat"
                )
                es_row
              }
            )
            # `is.na(NaN)` is TRUE, so an NA-first guard would let a
            # 0/0 NaN (equal group means with zero pooled SD) slip
            # into the machine outputs unblanked and unannounced;
            # test NaN explicitly alongside the +/-Inf case. A plain
            # NA (effect size absent or already degraded above) stays
            # silent.
            undefined_es <- is.nan(es_row$es_value) ||
              (!is.na(es_row$es_value) && !is.finite(es_row$es_value))
            if (undefined_es) {
              spicy_warn(
                sprintf(
                  "The %s effect size is undefined for `%s` (non-finite value); its cells are NA.",
                  chosen_es,
                  nm
                ),
                class = "spicy_undefined_stat"
              )
              es_row$es_value <- NA_real_
              es_row$es_ci_lower <- NA_real_
              es_row$es_ci_upper <- NA_real_
            }
          }
        }
      }

      es_na_row <- data.frame(
        es_type = NA_character_,
        es_value = NA_real_,
        es_ci_lower = NA_real_,
        es_ci_upper = NA_real_,
        stringsAsFactors = FALSE
      )

      # Per-VARIABLE weight preparation: `rescale` normalizes over the
      # variable's whole surviving sample, never per group -- a
      # per-group rescale would destroy the relative weights across
      # groups, which is the entire information sampling weights
      # carry into a by table.
      w_var <- .prep_variable_weights(work[[nm]], weights_vec, rescale)

      # --- standardized mean difference ---
      # Complete cases on the OBSERVED groups, like the test and the
      # effect size above: a "(Missing)" display group never enters a
      # balance diagnostic. The moments come from the same producer the
      # M and SD columns read -- the same `w_var`, rescale included --
      # so the SMD can never contradict the two columns to its left.
      smd_row <- data.frame(
        smd_type = NA_character_,
        smd_value = NA_real_,
        stringsAsFactors = FALSE
      )
      if (do_smd) {
        gv <- as.character(groups_obs)
        moments <- lapply(real_group_levels, function(g) {
          idx <- which(gv == g)
          .smd_moments_base(
            work[[nm]][idx],
            if (is.null(w_var)) NULL else w_var[idx]
          )
        })
        smd_val <- .smd_pair_dispatch(
          moments[[1L]],
          moments[[2L]],
          "continuous"
        )
        reason <- .smd_undefined_reason(smd_val)
        if (!is.null(reason)) {
          spicy_warn(
            sprintf(
              "The standardized mean difference is undefined for `%s`: neither group varies and their means differ, so the standardized distance is infinite. Its cell is NA.",
              nm
            ),
            class = "spicy_undefined_stat"
          )
        }
        smd_row$smd_type <- "continuous"
        smd_row$smd_value <- as.numeric(smd_val)
      }
      smd_na_row <- data.frame(
        smd_type = NA_character_,
        smd_value = NA_real_,
        stringsAsFactors = FALSE
      )

      for (j in seq_along(group_levels)) {
        g <- group_levels[j]
        # The levels are character (`.group_levels()`): compared with the
        # column as text, a labelled or logical `by` included.
        idx <- which(as.character(groups) == g)
        desc <- .continuous_compute_one(
          work[[nm]][idx],
          ci_level,
          w = w_var[idx]
        )
        # No data for the variable in this group: its count is undefined
        # too, not a zero.
        if (g %in% nodata_groups[[nm]]) {
          desc$n <- NA_integer_
        }
        desc <- cbind(
          data.frame(
            variable = nm,
            label = var_labels[i],
            group = as.character(g),
            stringsAsFactors = FALSE
          ),
          desc
        )
        if (do_test) {
          if (j == 1L) {
            desc <- cbind(desc, test_row)
          } else {
            desc <- cbind(
              desc,
              data.frame(
                test_type = NA_character_,
                statistic = NA_real_,
                df1 = NA_real_,
                df2 = NA_real_,
                p.value = NA_real_,
                stringsAsFactors = FALSE
              )
            )
          }
        }
        if (do_es) {
          desc <- cbind(desc, if (j == 1L) es_row else es_na_row)
        }
        # Unconditional, unlike the test and effect-size blocks above:
        # a grouped compute frame carries `smd_type` / `smd_value`
        # whether or not `smd = TRUE`, NA when it is off. That is the
        # `weighted_n` rule of decision 17 -- a stable schema a
        # pipeline can index into -- applied to the one comparison
        # column added since. (The older comparison columns keep their
        # own conditional rule; a one-way frame still has none of them.)
        desc <- cbind(desc, if (j == 1L) smd_row else smd_na_row)
        rows[[length(rows) + 1L]] <- desc
      }
    }
    result <- do.call(rbind, rows)
  } else {
    # Without `by`, a variable with no observed value at all has no data:
    # the same mark in its cells, n included, and its own sentence.
    nodata_vars <- numeric_cols[vapply(
      numeric_cols,
      function(nm) length(work[[nm]]) > 0L && all(is.na(work[[nm]])),
      logical(1)
    )]
    rows <- lapply(seq_along(numeric_cols), function(i) {
      x_i <- work[[numeric_cols[i]]]
      desc <- .continuous_compute_one(
        x_i,
        ci_level,
        w = .prep_variable_weights(x_i, weights_vec, rescale)
      )
      if (numeric_cols[i] %in% nodata_vars) {
        desc$n <- NA_integer_
      }
      cbind(
        data.frame(
          variable = numeric_cols[i],
          label = var_labels[i],
          stringsAsFactors = FALSE
        ),
        desc
      )
    })
    result <- do.call(rbind, rows)
  }

  rownames(result) <- NULL

  # The rows of a no-data cell are not missing answers: they leave the
  # missing-value ledger, the declared missing values among them its
  # declared half. Nor are the rows out of the N of the note
  # (`build_size_note()`): a row missing `by` under `drop_na = TRUE`, or
  # out of the table for its weight, already left it and is not counted
  # again.
  out_size <- !.weighted_rows_in(weights_vec, nrow(work))
  if (has_group && drop_na) {
    out_size <- out_size | is.na(groups_obs)
  }
  for (nm in numeric_cols) {
    nd_rows <- if (has_group) {
      !is.na(groups_obs) &
        as.character(groups_obs) %in% nodata_groups[[nm]]
    } else {
      rep(nm %in% nodata_vars, nrow(work))
    }
    gone <- nd_rows | (out_size & is.na(work[[nm]]))
    if (!any(gone)) {
      next
    }
    declared <- if (user_na) .user_na_mask(data[[nm]]) else FALSE
    n_declared <- sum(declared & gone)
    user_na_dropped <- .ledger_minus(user_na_dropped, nm, n_declared)
    na_dropped <- .ledger_minus(na_dropped, nm, sum(gone) - n_declared)
  }

  # `p_adjust`: one test per variable, its p-value on the variable's
  # first group row. Adjusted on the compute frame, before any route
  # formats it.
  adj <- .desc_apply_p_adjust(result, "p.value", result$variable, p_adjust)
  result <- adj$df
  p_adjust_info <- adj$info
  # `p_value = FALSE`: the p-value leaves the frame even when the test
  # ran for `statistic` or the effect size, which keep the rest of it
  # (decision of 2026-10-17).
  result <- .desc_drop_test_block(result, p_value, do_test)

  # --- attributes & class ---
  attr(result, "ci_level") <- ci_level
  attr(result, "digits") <- digits
  attr(result, "digits_by_var") <- digits_by_var
  attr(result, "effect_size_digits") <- effect_size_digits
  attr(result, "p_digits") <- p_digits
  attr(result, "decimal_mark") <- decimal_mark
  # The style levers that have no argument (p-value banding, interval
  # separator, ...) ride along like the rest of the formatting
  # attributes, because this table re-formats at print time.
  result <- .style_stamp(result)
  attr(result, "align") <- align
  attr(result, "group_var") <- group_col_name
  # Label of the grouping variable, for the "Descriptive statistics by
  # <label>" title: the by variable must be stated in the rendered
  # caption, like the other by tables of the family, by its label in the
  # apparatus (`by_note`), and print() words the title in the language of
  # the moment.
  attr(result, "group_label") <- by_note
  attr(result, "test") <- if (do_test) test else NA_character_
  attr(result, "show_p") <- p_value && has_group
  attr(result, "show_statistic") <- statistic && has_group
  attr(result, "show_n") <- show_n
  attr(result, "show_ci") <- ci
  attr(result, "show_effect_size") <- has_es_request && has_group
  attr(result, "show_effect_size_ci") <- effect_size_ci && has_group
  attr(result, "show_smd") <- do_smd
  attr(result, "effect_size") <- effect_size
  attr(result, "show_columns") <- tokens_union
  attr(result, "show_columns_by_var") <- tokens_by_var

  # --- the long output (one row per variable x group) ---
  # `output = "long"` is the compute frame in the vocabulary of the
  # family; `output = "data.frame"` is the displayed table with its
  # numbers, `as.data.frame()` of the object built at the end (decision
  # 5 of the ADR of 2026-10-20).
  # Read the ledger once, here: every output route below must carry the
  # same disclosure, not print() alone. The whole note is assembled
  # here, in the order of the family (`.compose_note()`): what the
  # numbers are (the sample size, then the weights), the missing data,
  # the comparison (the test of each variable, whenever the table shows
  # its p-value, its statistic or its effect size, which belongs to the
  # comparison, as in table_outcome(); and the adjustment), the method
  # sentences of the columns, then the abbreviations of the headers. It
  # opens with "Note." here. Its parts are kept for `table_stack()`.
  note_parts <- .desc_note_parts(
    what = c(build_size_note(), build_weights_note()),
    missing = build_missing_note(),
    inference = c(
      build_test_note(
        test_used,
        auto_rank,
        n_test_groups,
        stats::setNames(note_labs, numeric_cols),
        show_test = has_group &&
          (p_value || statistic || has_es_request),
        n_p = .n_p_shown(result[["p.value"]], result$variable)
      ),
      .desc_p_adjust_note(p_adjust_info)
    ),
    definitions = c(
      build_column_glosses(tokens_union, result, ci_level, decimal_mark),
      build_smd_note(do_smd, real_group_levels, decimal_mark)
    ),
    abbreviation_items = c(
      .continuous_abbrev_items(
        tokens_union,
        ci_level,
        decimal_mark,
        ci_of_mean = TRUE,
        other_ci = isTRUE(attr(result, "show_effect_size")) &&
          isTRUE(attr(result, "show_effect_size_ci"))
      ),
      .continuous_abbrev_compare(
        es = attr(result, "show_effect_size"),
        es_ci = attr(result, "show_effect_size_ci"),
        smd = do_smd
      )
    ),
    add = note_add,
    source = note_source,
    p_adjust = p_adjust_info
  )
  # For `table_stack()`: the n of each group and the sentence without
  # them, which a panel says when a header of the stack shows those n
  # (`.stack_size_in_header()`).
  if (has_group) {
    note_parts$size_groups <- list(
      groups = .group_row_counts(
        groups,
        group_levels,
        .weighted_rows_in(weights_vec, nrow(data))
      ),
      full = build_size_note()
    )
    note_parts$size_groups$short <- .sample_size_sentence(
      groups = note_parts$size_groups$groups,
      weighted = !is.null(weights_vec),
      in_header = TRUE
    )
  }
  table_note <- .compose_note_parts(note_parts)
  # `note` replaces or removes it, for every route.
  table_note <- .table_note(
    table_note,
    note,
    note_add,
    note_source = note_source
  )

  if (identical(output, "long")) {
    # The raw frame keeps the note as an attribute: a pipeline that
    # re-renders the numbers itself must still be able to state what was
    # removed. See the `output` section of the docs.
    out <- .continuous_publish_long(result, missing_group_label)
    attr(out, "note") <- .note_plain(table_note)
    return(out)
  }

  # Typed view for `as_structured()` and the Excel sheet: the numbers come
  # from `result` (the compute frame), the composite cells from the very
  # display frame print() renders, so the two can never word a cell
  # differently.
  display_df <- build_display_df(
    result,
    digits = digits,
    effect_size_digits = effect_size_digits,
    p_digits = p_digits,
    decimal_mark = decimal_mark,
    ci_level = ci_level,
    show_ci = ci,
    show_n = show_n,
    show_p = attr(result, "show_p"),
    show_statistic = attr(result, "show_statistic"),
    show_effect_size = attr(result, "show_effect_size"),
    show_effect_size_ci = attr(result, "show_effect_size_ci"),
    show_smd = attr(result, "show_smd"),
    tokens_union = tokens_union,
    tokens_by_var = tokens_by_var,
    digits_by_var = digits_by_var
  )
  structured <- .build_continuous_structured(
    result = result,
    display_df = display_df,
    tokens_union = tokens_union,
    tokens_by_var = tokens_by_var,
    digits = digits,
    digits_by_var = digits_by_var,
    effect_size_digits = effect_size_digits,
    p_digits = p_digits,
    decimal_mark = decimal_mark,
    ci_level = ci_level,
    missing_group_label = missing_group_label,
    es_ci = isTRUE(attr(result, "show_effect_size_ci"))
  )

  # --- raw return for non-default outputs ---
  if (!output %in% c("default", "data.frame")) {
    return(
      export_desc_table(
        display_df,
        output = output,
        ci_level = ci_level,
        # Two stub columns with `by`: this family names the group in a
        # column of its own. The KEYS, because gt addresses both the
        # columns and their spanner ids by frozen name.
        stub_keys = c(.CON_KEY_VARIABLE, if (has_group) .CON_KEY_GROUP),
        align = align,
        decimal_mark = decimal_mark,
        show_n = show_n,
        # Block geometry from the compute frame's key, exactly as the
        # console reads it -- and under the same `has_group` policy: a
        # one-way table has one row per variable, so a rule between every
        # pair is ink without information, and it is drawn nowhere
        # (decision 37). A by-group table keeps its inter-variable rules.
        sep_rows = if (has_group) {
          .struct_run_sep_rows(result$variable)
        } else {
          integer(0)
        },
        title = .continuous_title(by_note),
        excel_path = excel_path,
        excel_sheet = excel_sheet,
        excel_append = excel_append,
        clipboard_delim = clipboard_delim,
        word_path = word_path,
        word_template = word_template,
        word_append = word_append,
        file = file,
        note = table_note,
        es_ci = isTRUE(attr(result, "show_effect_size_ci")),
        structured = structured
      )
    )
  }

  # --- return ---
  # Disclosure note: print() renders it under the table.
  attr(result, "note") <- .note_plain(table_note)
  attr(result, "structured") <- .struct_attach_p_adjust(
    structured,
    p_adjust_info
  )
  # The title the console prints, from the helper every engine reads,
  # for a pipeline that renders the table itself.
  attr(result, "title") <- .continuous_title(by_note)
  result <- .desc_note_record(result, note_parts, note, note_add)
  class(result) <- c("spicy_continuous_table", "spicy_table", class(result))
  # `output = "data.frame"` is the displayed table with its numbers,
  # `as.data.frame()` of the object the call would print (decision 5 of
  # the ADR of 2026-10-20).
  if (identical(output, "data.frame")) {
    return(as.data.frame(result))
  }
  # Return VISIBLY and let standard auto-print dispatch to
  # print.spicy_continuous_table(): a bare table_continuous(...) call
  # still displays the table, while `t <- table_continuous(...)` is
  # silent (the freq() / cross_tab() model).
  result
}

# The `output = "long"` frame of the continuous family, in the vocabulary
# of the family (decision 1 of the ADR of 2026-10-20): the compute frame,
# one row per variable and group, with `.group_role` beside `group`
# ("group", or "missing" for the group of missing `by` values: the key,
# never the translated label; no `level`, so no `.row_role`), the test's
# degrees of freedom as `df` and `df.residual`, and -- in a table that
# compares groups -- the effect-size columns whether or not one was
# requested, `NA` when not, as the SMD columns beside them (the stable
# schema of `weighted_n`). Only the note stays as an attribute; the
# rendering metadata belongs to the printed object.
.continuous_publish_long <- function(
  result,
  missing_group_label = NA_character_,
  effect_size = TRUE
) {
  has_group <- "group" %in% names(result)
  out <- as.data.frame(
    unclass(result),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (has_group) {
    role <- if (is.na(missing_group_label)) {
      rep("group", nrow(out))
    } else {
      ifelse(out$group == missing_group_label, "missing", "group")
    }
    out <- .insert_cols_after(out, list(.group_role = role), "group")
  }
  if (has_group && isTRUE(effect_size) && !"es_value" %in% names(out)) {
    n <- nrow(out)
    es <- list(
      es_type = rep(NA_character_, n),
      es_value = rep(NA_real_, n),
      es_ci_lower = rep(NA_real_, n),
      es_ci_upper = rep(NA_real_, n)
    )
    # Before the SMD columns, which a grouped compute frame always carries.
    out <- .insert_cols_after(
      out,
      es,
      names(out)[match("smd_type", names(out)) - 1L]
    )
  }
  out <- .rename_cols(out, c(df1 = "df", df2 = "df.residual"))
  rownames(out) <- NULL
  out
}


# ---- show_columns vocabulary ----------------------------------------------

# Display tokens for `table_continuous(show_columns = )`, listed in
# CANONICAL DISPLAY ORDER: the order of the default display and of the
# per-variable list form. A `show_columns` vector is shown in the order
# it is written (ADR 2026-08-25). `ci` and `med_ci` each expand to a
# pair of bound columns (LL / UL).
.continuous_column_tokens <- c(
  "m",
  "sd",
  "med",
  "iqr",
  "med_iqr",
  "q1",
  "q3",
  "min",
  "max",
  "ci",
  "med_ci",
  "n",
  "weighted_n"
)

# Tokens that put a median-based POSITION statistic on the row. A
# variable showing any of them without `m` is tested with the rank
# family by default (the table tests what it shows). `iqr` is absent
# on purpose: it is a dispersion measure, and `M SD IQR` is still a
# mean table.
.continuous_median_tokens <- c("med", "med_iqr", "q1", "q3")

# Internal: put a token set in canonical display order, dropping
# unknown entries (validation happens upstream).
order_continuous_tokens <- function(tokens) {
  .continuous_column_tokens[.continuous_column_tokens %in% tokens]
}

# Internal: a written `show_columns` vector is rendered in its order, so
# an interval written before the statistic it bounds would print its
# bounds ahead of it. Refused, never reordered: `ci` comes after `m`,
# `med_ci` after `med` or `med_iqr`. An interval whose statistic is
# absent is the resolver's business (dropped with a warning).
.check_continuous_interval_order <- function(tokens, call) {
  before <- function(interval, stat) {
    i <- match(interval, tokens)
    s <- match(stat, tokens)
    !is.na(i) && any(!is.na(s)) && i < min(s, na.rm = TRUE)
  }
  bad <- c(
    ci = before("ci", "m"),
    med_ci = before("med_ci", c("med", "med_iqr"))
  )
  bad <- names(bad)[bad]
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }
  bounds <- c(ci = "\"m\"", med_ci = "\"med\" or \"med_iqr\"")
  spicy_abort(
    c(
      sprintf(
        "`show_columns` writes \"%s\" before %s, the statistic it bounds.",
        bad[[1L]],
        bounds[[bad[[1L]]]]
      ),
      "i" = "The columns follow the order of `show_columns`: write each interval after its statistic, e.g. `c(\"m\", \"ci\", \"sd\")`."
    ),
    class = "spicy_invalid_input",
    call = call
  )
}


# ---- frozen column keys ----------------------------------------------------

# Decision 13 (i18n stage 1.5, lot B). These strings are a `data.frame`
# contract: the column names of `output = "data.frame"` and
# `as.data.frame()`, and of the display frame, the `col_meta` index of
# `as_structured()`, the flextable `col_keys`, the gt column ids and the
# targets of the gt CSS selector. Frozen English, one constant per key,
# compared key against key at every read path; the HEADER a reader sees is
# a separate layer, resolved from the registry.
.CON_KEY_VARIABLE <- "Variable"
.CON_KEY_GROUP <- "Group"
.CON_KEY_TEST <- "Test"
.CON_KEY_P <- "p"
.CON_KEY_ES <- "ES"
# The standardized-mean-difference column. Its header comes from
# `header_smd`, the ONE registry key both descriptive families share --
# `.CAT_KEY_SMD` is its categorical twin and holds the same string.
.CON_KEY_SMD <- "SMD"
.CON_KEY_N <- "n"
.CON_KEY_WEIGHTED_N <- "Weighted n"
# The two statistics only a DESIGN can produce, keyed here beside the
# rest of the vocabulary because that is where the family declares its
# columns -- `table_continuous()` never selects them (they are absent
# from `.continuous_column_tokens`, which is both its display order and
# its `show_columns` validator), and `table_continuous_svy()` orders
# them through its own token vector.
.CON_KEY_SE <- "SE"
.CON_KEY_DEFF <- "DEff"
# The bare bound keys an interval spanner leaves behind: `rename_ci_cols()`
# turns "95% CI LL" into "LL" because the engines carry the coverage in the
# spanner. Short KEYS, not labels -- see `rename_ci_cols()`.
.CON_KEY_CI_LL <- "LL"
.CON_KEY_CI_UL <- "UL"
# The interval word inside a column KEY ("95% CI LL"). Deliberately NOT
# `spicy_str("header_ci_label_confidence")`: that one names the header, and
# a translated header must never move a public key. The two are pinned
# equal in English by test-i18n.R.
.CON_KEY_CI <- "CI"
# The median interval prefixes its keys: two columns named "LL" would
# collide.
.CON_KEY_MED_PREFIX <- "Mdn "

# The coverage percentage as it enters a frozen column key ("95%"). Four
# sites built this string independently (the glosses, the display frame,
# the exporter, the structured view); they now share one, and the
# percentage itself comes from `.ci_pct_str()`, which every family that
# displays a coverage reads.
.continuous_ci_pct <- function(ci_level) paste0(.ci_pct_str(ci_level), "%")

# The interval HEADER a reader sees ("95% CI"), the label twin of
# `.continuous_ci_pct()`. Same template the regression and categorical
# families use, so the coverage / word order is translatable in one move.
# The percentage is DISPLAY text, so it follows `decimal_mark`
# ("97,5% CI" under the comma, decision 27); the key twin above keeps
# the period.
.continuous_ci_label <- function(ci_level, decimal_mark = ".") {
  spicy_fmt(
    "header_ci_spanner",
    .ci_pct_display(ci_level, decimal_mark),
    spicy_str("header_ci_label_confidence")
  )
}

# The `show_columns` token behind each displayed column, plus the field of
# the compute frame that fills it. Single source for the display frame,
# the structured view and every spanner layout, keyed by token so a new
# token is declared once -- the gap `weighted_n` slipped through when the
# vocabulary was declared in two files 800 lines apart.
#
# Thirteen tokens, fifteen columns: `ci` and `med_ci` each expand to a
# bound pair. Per entry:
#   name        the frozen display column name / `col_meta` key
#   field       the column of the long frame carrying the raw value
#   composite   no single number expresses the cell (display override)
#   integer     a count: precision 0 rather than the table's `digits`
#   table_digits  not on the variable's scale: the table's `digits`, never
#               the value a named `digits` gives the variable
#   ci_role     `.CON_KEY_CI_LL` / `.CON_KEY_CI_UL` for an interval bound
#   short_name  the bare key `rename_ci_cols()` leaves for the engines
#   ci_key      the frozen key of the interval the bound belongs to
#   label       the HEADER a reader sees, resolved from the registry
#   short_label the header printed under the spanner
#   ci_label    the header of the interval the bound belongs to
#
# Lives beside `.continuous_column_tokens` (the ORDER of the columns) on
# purpose: the order and the names of the columns are one object.
#
# The labels are resolved in the BODY, never in a top-level constant: a
# constant would read the registry once at build time and no translation
# could ever move it.
# `decimal_mark` moves only the LABEL fields (the coverage percentage
# is display text, decision 27); `name` / `ci_key` / `short_name` are
# frozen keys and keep the period whatever the mark.
.continuous_token_columns <- function(ci_level, decimal_mark = ".") {
  ci_key <- paste0(.continuous_ci_pct(ci_level), " ", .CON_KEY_CI)
  med_ci_key <- paste0(.CON_KEY_MED_PREFIX, ci_key)
  ci_hdr <- .continuous_ci_label(ci_level, decimal_mark)
  med_hdr <- .style_header("header_median")
  # "Mdn 95% CI": the same statistic-then-interval template the
  # regression family uses for "f2 95% CI".
  med_ci_hdr <- spicy_fmt("header_with_ci_suffix", med_hdr, ci_hdr)
  role_labels <- c(
    spicy_str("header_ci_ll"),
    spicy_str("header_ci_ul")
  )
  names(role_labels) <- c(.CON_KEY_CI_LL, .CON_KEY_CI_UL)
  bound <- function(key, hdr, role, short, field) {
    list(
      name = paste0(key, " ", role),
      label = spicy_fmt("header_ci_bound", hdr, role_labels[[role]]),
      field = field,
      ci_role = role,
      short_name = short,
      short_label = role_labels[[role]],
      ci_key = key,
      ci_label = hdr
    )
  }
  list(
    m = list(list(
      name = "M",
      label = .style_header("header_mean"),
      field = "mean"
    )),
    sd = list(list(
      name = "SD",
      label = spicy_str("header_sd"),
      field = "sd"
    )),
    # Design-only, declared here so `.continuous_label_map()` resolves
    # their headers from the registry like every other column of the
    # family. Reached only through `table_continuous_svy()`.
    se = list(list(
      name = .CON_KEY_SE,
      label = spicy_str("header_se"),
      field = "se"
    )),
    med = list(list(name = "Mdn", label = med_hdr, field = "median")),
    iqr = list(list(
      name = "IQR",
      label = spicy_str("header_iqr"),
      field = "iqr"
    )),
    # Composite: the body keeps the median, the display override
    # carries the "Mdn [Q1, Q3]" string no single number expresses.
    # The header composes from the same three atoms.
    med_iqr = list(list(
      name = "Mdn [Q1, Q3]",
      label = spicy_fmt(
        "header_med_iqr_composite",
        med_hdr,
        spicy_str("header_q1"),
        spicy_str("header_q3")
      ),
      field = "median",
      composite = TRUE
    )),
    q1 = list(list(
      name = "Q1",
      label = spicy_str("header_q1"),
      field = "q1"
    )),
    q3 = list(list(
      name = "Q3",
      label = spicy_str("header_q3"),
      field = "q3"
    )),
    min = list(list(
      name = "Min",
      label = spicy_str("header_min"),
      field = "min"
    )),
    max = list(list(
      name = "Max",
      label = spicy_str("header_max"),
      field = "max"
    )),
    ci = list(
      bound(ci_key, ci_hdr, .CON_KEY_CI_LL, .CON_KEY_CI_LL, "ci_lower"),
      bound(ci_key, ci_hdr, .CON_KEY_CI_UL, .CON_KEY_CI_UL, "ci_upper")
    ),
    med_ci = list(
      bound(
        med_ci_key,
        med_ci_hdr,
        .CON_KEY_CI_LL,
        paste0(.CON_KEY_MED_PREFIX, .CON_KEY_CI_LL),
        "med_ci_lower"
      ),
      bound(
        med_ci_key,
        med_ci_hdr,
        .CON_KEY_CI_UL,
        paste0(.CON_KEY_MED_PREFIX, .CON_KEY_CI_UL),
        "med_ci_upper"
      )
    ),
    n = list(list(
      name = .CON_KEY_N,
      label = spicy_str("header_n_lower"),
      field = "n",
      integer = TRUE
    )),
    # Sum of weights (decision 17): a weighted count, generally
    # non-integer, so it takes the table's regular precision -- the
    # `table_continuous_lm()` "Weighted n" convention. It is on the scale
    # of the weights, not of the variable.
    weighted_n = list(
      list(
        name = .CON_KEY_WEIGHTED_N,
        label = spicy_str("header_weighted_n"),
        field = "weighted_n",
        integer = FALSE,
        table_digits = TRUE
      )
    ),
    # A ratio of two variances, on no variable's scale.
    deff = list(list(
      name = .CON_KEY_DEFF,
      label = spicy_str("header_deff"),
      field = "deff",
      table_digits = TRUE
    ))
  )
}

# The HEADER behind each frozen column key, as one named vector: the five
# keys outside the statistics vocabulary, then every vocabulary entry
# under its full key AND under the short key `rename_ci_cols()` leaves.
#
# `es_ci`: the effect-size cells carry their interval ("g = -0.14 [-0.25,
# -0.02]"), so the header states its level ("ES [95% CI]"), as the
# headers of the mean's bounds do ("95% CI LL").
.continuous_label_map <- function(ci_level, decimal_mark = ".", es_ci = FALSE) {
  es_header <- spicy_str("header_effect_size_short")
  if (isTRUE(es_ci)) {
    es_header <- spicy_fmt(
      "header_estimate_ci",
      es_header,
      .continuous_ci_label(ci_level, decimal_mark)
    )
  }
  map <- c(
    spicy_str("header_variable"),
    spicy_str("header_group"),
    spicy_str("header_test"),
    spicy_str("header_p"),
    es_header,
    # Without this entry `.continuous_labels()` would fall back to
    # `out[miss] <- col_keys[miss]`: the column would print "SMD"
    # correctly, no test would fail, and the header would be
    # permanently untranslatable. The i18n trap of this lot.
    spicy_str("header_smd")
  )
  names(map) <- c(
    .CON_KEY_VARIABLE,
    .CON_KEY_GROUP,
    .CON_KEY_TEST,
    .CON_KEY_P,
    .CON_KEY_ES,
    .CON_KEY_SMD
  )
  for (entries in .continuous_token_columns(ci_level, decimal_mark)) {
    for (e in entries) {
      map[[e$name]] <- e$label
      if (!is.null(e$short_name)) {
        map[[e$short_name]] <- e$short_label
      }
    }
  }
  map
}

# Resolve a vector of frozen column keys to the headers a reader sees.
# An unknown key returns itself: a degraded object still prints, and the
# result is a vector of the same length as its input by construction --
# which is why the console needs no shape guard here.
.continuous_labels <- function(
  col_keys,
  ci_level,
  decimal_mark = ".",
  es_ci = FALSE
) {
  map <- .continuous_label_map(ci_level, decimal_mark, es_ci)
  out <- unname(map[col_keys])
  # Subset assignment rather than `ifelse()`: the latter returns
  # `logical(0)` on an empty input, which would break the length
  # guarantee at the one edge the caller cannot reach today.
  miss <- is.na(out)
  out[miss] <- col_keys[miss]
  out
}

# The four interval-bound entries of the vocabulary, flat and in column
# order. `rename_ci_cols()` and `desc_spanner_groups()` both need the
# bound-key / short-key correspondence, and neither may re-type it.
.continuous_ci_entries <- function(ci_level) {
  spec <- .continuous_token_columns(ci_level)
  unlist(spec[c("ci", "med_ci")], recursive = FALSE, use.names = FALSE)
}

# Internal: resolve `show_columns` to one ordered token vector per
# variable plus their ordered union (the columns of the table).
#
# `NULL` reproduces `default_tokens` (the legacy display) for every
# variable. A character vector applies globally. A named list applies
# per variable, with `.default` covering the variables it does not
# name; a variable named but absent from the table warns and is left
# out, never a silent no-op.
#
# Two incoherent requests are pruned rather than rendered: a mean CI
# without the mean, and a median CI without the median. Both are
# reported once, naming the variables.
resolve_continuous_show_columns <- function(
  show_columns,
  variables,
  default_tokens,
  call = rlang::caller_env()
) {
  if (is.null(show_columns)) {
    per_var <- stats::setNames(
      rep(list(default_tokens), length(variables)),
      variables
    )
    return(list(per_var = per_var, union = default_tokens))
  }

  if (is.list(show_columns)) {
    nms <- names(show_columns)
    if (is.null(nms) || any(!nzchar(nms)) || anyNA(nms)) {
      spicy_abort(
        c(
          "`show_columns` must be a character vector or a NAMED list.",
          "i" = "Name each element after a summarized variable, or use `.default` for the rest."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    if (anyDuplicated(nms)) {
      spicy_abort(
        sprintf(
          "`show_columns` names variable(s) more than once: %s.",
          paste(.quote_val(unique(nms[duplicated(nms)])), collapse = ", ")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    # A variable the table does not show warns and is left out, the policy
    # of every argument named by variable (`.warn_unknown_names()`).
    .warn_unknown_names("show_columns", nms, c(variables, ".default"))
    for (nm in nms) {
      validate_token_vector(
        unique(show_columns[[nm]]),
        .continuous_column_tokens,
        arg = sprintf("show_columns[[\"%s\"]]", nm),
        call = call
      )
    }
    fallback <- if (".default" %in% nms) {
      order_continuous_tokens(show_columns[[".default"]])
    } else {
      default_tokens
    }
    per_var <- stats::setNames(
      lapply(variables, function(v) {
        if (v %in% nms) order_continuous_tokens(show_columns[[v]]) else fallback
      }),
      variables
    )
  } else {
    # A vector is an order: the columns follow it, a repeated token
    # counting once, where it first appears.
    global <- unique(show_columns)
    validate_token_vector(
      global,
      .continuous_column_tokens,
      arg = "show_columns",
      call = call
    )
    .check_continuous_interval_order(global, call = call)
    per_var <- stats::setNames(
      rep(list(global), length(variables)),
      variables
    )
  }

  ci_orphan <- character(0)
  med_ci_orphan <- character(0)
  for (v in variables) {
    tk <- per_var[[v]]
    if ("ci" %in% tk && !("m" %in% tk)) {
      ci_orphan <- c(ci_orphan, v)
      tk <- setdiff(tk, "ci")
    }
    if ("med_ci" %in% tk && !any(c("med", "med_iqr") %in% tk)) {
      med_ci_orphan <- c(med_ci_orphan, v)
      tk <- setdiff(tk, "med_ci")
    }
    per_var[[v]] <- tk
  }
  if (length(ci_orphan) > 0L) {
    spicy_warn(
      c(
        sprintf(
          "`\"ci\"` is dropped for %s: it is the confidence interval OF THE MEAN, which is not displayed.",
          paste(sprintf("`%s`", ci_orphan), collapse = ", ")
        ),
        "i" = "Add \"m\", or use \"med_ci\" for a confidence interval of the median."
      ),
      class = "spicy_ignored_arg"
    )
  }
  if (length(med_ci_orphan) > 0L) {
    spicy_warn(
      sprintf(
        "`\"med_ci\"` is dropped for %s: the median it bounds is not displayed. Add \"med\" or \"med_iqr\".",
        paste(sprintf("`%s`", med_ci_orphan), collapse = ", ")
      ),
      class = "spicy_ignored_arg"
    )
  }

  # The list form names different token sets per variable, with no
  # written order common to all: its union keeps the canonical order.
  union_tokens <- unique(unlist(per_var))
  if (is.list(show_columns)) {
    union_tokens <- order_continuous_tokens(union_tokens)
  }
  if (length(union_tokens) == 0L) {
    spicy_abort(
      "`show_columns` leaves no statistic to display.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  list(per_var = per_var, union = union_tokens)
}

# --- internal: every statistic of one vector ------------------------------
# Every statistic is computed for every variable (the cost is nil);
# `show_columns` selects what the table displays. The quantiles use
# stats::quantile()'s default type 7, so `med` / `q1` / `q3` equal
# stats::median() / stats::quantile() on the same vector.
#
# A FILE-level function rather than a closure of `table_continuous()`:
# `table_outcome()` computes the same statistics on the same vectors,
# and a second copy of the weighted branch is the one thing the two
# tables must not have. It captures nothing -- `.wtd_mean()` /
# `.wtd_sd()` / `.wtd_quantile7()` / `median_order_ci()` and its own
# `empty_row()` are all it reads.
.continuous_compute_one <- function(x, ci_level, w = NULL) {
  empty_row <- function() {
    data.frame(
      mean = NA_real_,
      sd = NA_real_,
      min = NA_real_,
      max = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      median = NA_real_,
      q1 = NA_real_,
      q3 = NA_real_,
      iqr = NA_real_,
      med_ci_lower = NA_real_,
      med_ci_upper = NA_real_,
      n = 0L,
      weighted_n = NA_real_,
      stringsAsFactors = FALSE
    )
  }
  if (!is.null(w)) {
    # Weighted branch (decision 17, frequency-expansion convention;
    # see R/weighted_stats.R for the formulas and their
    # triangulation). Rows with NA or zero weight carry zero
    # copies: they leave every statistic, min/max included. The
    # mean CI uses SE = s/sqrt(W) with df = W - 1 -- for integer
    # weights this IS the t interval of the expanded data, and
    # with all weights 1 it collapses to the unweighted interval.
    # The order-statistic median CI has no weighted version (the
    # med_ci token is refused up front); its fields stay NA.
    keep <- !is.na(x) & !is.na(w) & w > 0
    x_valid <- x[keep]
    w_valid <- w[keep]
    n <- length(x_valid)
    if (n == 0L) {
      return(empty_row())
    }
    big_w <- sum(w_valid)
    m <- .wtd_mean(x_valid, w_valid)
    s <- .wtd_sd(x_valid, w_valid)
    se <- if (!is.na(s)) s / sqrt(big_w) else NA_real_
    alpha <- 1 - ci_level
    t_crit <- if (big_w > 1) {
      stats::qt(1 - alpha / 2, df = big_w - 1)
    } else {
      NA_real_
    }
    qs <- .wtd_quantile7(x_valid, w_valid, probs = c(0.25, 0.5, 0.75))
    return(data.frame(
      mean = m,
      sd = s,
      min = min(x_valid),
      max = max(x_valid),
      ci_lower = if (!is.na(se)) m - t_crit * se else NA_real_,
      ci_upper = if (!is.na(se)) m + t_crit * se else NA_real_,
      median = qs[2L],
      q1 = qs[1L],
      q3 = qs[3L],
      iqr = qs[3L] - qs[1L],
      med_ci_lower = NA_real_,
      med_ci_upper = NA_real_,
      n = n,
      weighted_n = big_w,
      stringsAsFactors = FALSE
    ))
  }
  x_valid <- x[!is.na(x)]
  n <- length(x_valid)
  if (n == 0L) {
    return(empty_row())
  }
  m <- mean(x_valid)
  s <- if (n > 1L) stats::sd(x_valid) else NA_real_
  se <- if (n > 1L) s / sqrt(n) else NA_real_
  alpha <- 1 - ci_level
  t_crit <- if (n > 1L) stats::qt(1 - alpha / 2, df = n - 1L) else NA_real_
  qs <- unname(stats::quantile(x_valid, probs = c(0.25, 0.75), names = FALSE))
  med_ci <- median_order_ci(x_valid, ci_level)
  data.frame(
    mean = m,
    sd = s,
    min = min(x_valid),
    max = max(x_valid),
    ci_lower = if (n > 1L) m - t_crit * se else NA_real_,
    ci_upper = if (n > 1L) m + t_crit * se else NA_real_,
    median = stats::median(x_valid),
    q1 = qs[1L],
    q3 = qs[2L],
    iqr = qs[2L] - qs[1L],
    med_ci_lower = med_ci[1L],
    med_ci_upper = med_ci[2L],
    n = n,
    weighted_n = NA_real_,
    stringsAsFactors = FALSE
  )
}


# --- internal: exact order-statistic CI of the median ----------------------
# Inverts the sign (binomial) test: the interval [x(k), x(n-k+1)] with
# the largest k whose binomial coverage 1 - 2 * P(X <= k - 1) still
# reaches `ci_level`, i.e. the tightest exact interval at that level.
# Distribution-free, deterministic, no bootstrap and no seed. Coverage
# is discrete, hence >= nominal. Same convention as SAS PROC UNIVARIATE
# (CIPCTLDF) and DescTools::MedianCI(method = "exact"). Small n: when
# even k = 1 (the full range) does not reach the level, the interval is
# undefined and both bounds are NA rather than a false interval.
median_order_ci <- function(x, ci_level) {
  x <- sort(x[!is.na(x)])
  n <- length(x)
  if (n < 1L) {
    return(c(NA_real_, NA_real_))
  }
  alpha <- 1 - ci_level
  k <- stats::qbinom(alpha / 2, n, 0.5)
  while (k >= 1L && stats::pbinom(k - 1L, n, 0.5) > alpha / 2) {
    # Unreachable by qbinom()'s contract: it returns the SMALLEST k with
    # pbinom(k, n, 0.5) >= alpha / 2, so pbinom(k - 1, ...) < alpha / 2
    # on entry. The correction loop only guards a drifted qbinom
    # convention.
    k <- k - 1L # nocov
  }
  if (k < 1L) {
    return(c(NA_real_, NA_real_))
  }
  c(as.numeric(x[k]), as.numeric(x[n - k + 1L]))
}

# --- internal: table-note assembly ----------------------------------------

# Reader-facing name of a test, given the method and the group count.
continuous_test_label <- function(method, n_groups) {
  two <- !is.na(n_groups) && n_groups == 2L
  switch(
    method,
    nonparametric = if (two) {
      spicy_str("test_wilcoxon_rank_sum")
    } else {
      spicy_str("test_kruskal_wallis")
    },
    student = if (two) {
      spicy_str("test_student_t")
    } else {
      spicy_str("test_oneway_anova")
    },
    if (two) {
      spicy_str("test_welch_t")
    } else {
      spicy_str("test_welch_oneway_anova")
    }
  )
}

# Name the test of each variable whenever the table shows its p-values
# or its statistic (`show_test`), as the survey twin and table_outcome()
# do, and whenever the display forced a variable onto the rank family
# (the note then says which variables carry which test, p-values shown
# or not). `test_used` (the method each variable's test ran with, NA
# where none ran) and `n_groups` (the groups that test compared: a
# variable with no data in a group is tested on fewer) are named by
# column; so is `var_labels`, the label each variable's rows display.
# `n_p`, the number of p-values the table shows, leads the sentence
# (`.p_values_test_sentence()`): a test shown by its statistic alone is
# the group comparison.
build_test_note <- function(
  test_used,
  auto_rank,
  n_groups,
  var_labels,
  show_test = FALSE,
  n_p = 0L
) {
  if (!isTRUE(show_test) && !any(auto_rank)) {
    return(NULL)
  }
  ran <- names(test_used)[!is.na(test_used)]
  .group_comparison_note(
    vapply(
      ran,
      function(nm) continuous_test_label(test_used[[nm]], n_groups[[nm]]),
      character(1)
    ),
    var_labels,
    n_p
  )
}

# The sentence that names the test of each variable (or block): "P-values:
# Welch t-test." when every test that ran is the same, "P-values: Welch
# one-way ANOVA (bmi); Welch t-test (wellbeing)." when they differ, each
# test with the variables it covers. `tests` holds the reader-facing name
# of each test, named by column, NA where no test ran (that variable is
# not named); `var_labels` is named by column; `n_p`, the number of
# p-values the table shows, leads the sentence (`.p_values_test_sentence()`).
# The tests come in the order of the table -- the order of their first
# variable -- whatever the language or the locale, so the note reads in
# the order of the rows. NULL when no test ran.
.group_comparison_note <- function(tests, var_labels, n_p) {
  tests <- tests[!is.na(tests)]
  if (length(tests) == 0L) {
    return(NULL)
  }
  names_of <- unname(tests)
  if (length(unique(names_of)) == 1L) {
    return(.p_values_test_sentence(names_of[[1L]], n_p))
  }
  by_test <- split(names(tests), factor(names_of, levels = unique(names_of)))
  .p_values_test_sentence(
    paste(
      vapply(
        names(by_test),
        function(lb) {
          spicy_fmt(
            "note_group_comparison_item",
            lb,
            .join_note_vars(unname(var_labels[by_test[[lb]]]))
          )
        },
        character(1)
      ),
      collapse = spicy_str("note_group_comparison_sep")
    ),
    n_p
  )
}

# Take `n` rows off the entry `nm` of a missing-value ledger (counts named
# by column), and the entry off the ledger when none is left. The rows of
# a group in which a variable has no data leave it this way: they are not
# missing answers.
.ledger_minus <- function(ledger, nm, n) {
  if (n <= 0L || !nm %in% names(ledger)) {
    return(ledger)
  }
  left <- ledger[[nm]] - n
  if (left > 0L) {
    ledger[[nm]] <- left
  } else {
    ledger <- ledger[names(ledger) != nm]
  }
  ledger
}

# The concepts the statistic columns of a continuous table show, in the
# order of the columns (`tokens` is in display order), for
# `.note_abbreviations()`: ids of `.abbrev_registry()`, or `.abbr()`
# items for the disambiguations. One vocabulary, so one list,
# for table_continuous(), table_outcome() and the survey twin.
#
# "IQR" is used in the literature for both the interval and its width, so
# its definition says which one the column holds, and names Q3 and Q1 by
# their headers. `svy`: the standard error of a design table is
# design-based, which its definition says too.
.continuous_abbrev_items <- function(
  tokens,
  ci_level = 0.95,
  decimal_mark = ".",
  svy = FALSE,
  ci_of_mean = FALSE,
  other_ci = FALSE
) {
  # `ci_of_mean`: the interval of `ci` is that of the mean, and the note
  # says so (`abbrev_ci_mean`), a disambiguation. It defines the symbol CI
  # itself, so it holds only when no other interval of the table is
  # abbreviated CI: a CI of the median (`med_ci`) or of the effect size
  # (`other_ci`) brings back the registry's bare definition.
  of_mean <- ci_of_mean && !other_ci && !("med_ci" %in% tokens)
  ci_items <- if (of_mean) {
    list(.abbr("ci", term = spicy_str("abbrev_ci_mean")), "ll", "ul")
  } else {
    as.list(.abbrev_ci_bounds())
  }
  spec <- .continuous_token_columns(ci_level, decimal_mark)
  label_of <- function(tok) spec[[tok]][[1L]]$label
  items <- list()
  for (tok in tokens) {
    items <- c(
      items,
      switch(
        tok,
        m = list("mean"),
        sd = list("sd"),
        # `se` is a token of the survey tables only, so `svy` is TRUE here.
        se = list(
          if (svy) .abbr("se", term = spicy_str("abbrev_se_design")) else "se" # nocov
        ),
        med = list("median"),
        iqr = list(.abbr(
          "iqr",
          term = spicy_fmt("abbrev_iqr_width", label_of("q3"), label_of("q1"))
        )),
        med_iqr = list("median", "q1", "q3"),
        q1 = list("q1"),
        q3 = list("q3"),
        min = list("min"),
        max = list("max"),
        ci = ci_items,
        med_ci = c(list("median"), as.list(.abbrev_ci_bounds())),
        deff = list("deff"),
        # n and weighted_n: n is never defined.
        NULL
      )
    )
  }
  items
}

# The concepts of the comparison columns that follow the statistics: the
# effect size ("ES", "ES [95% CI]") and the SMD.
.continuous_abbrev_compare <- function(es = FALSE, es_ci = FALSE, smd = FALSE) {
  c(
    if (isTRUE(es)) list("es"),
    if (isTRUE(es) && isTRUE(es_ci)) list("ci"),
    if (isTRUE(smd)) list("smd")
  )
}

# The method sentence of the columns: an order-statistic CI of the median
# is not a t interval. The abbreviations of the headers are defined with
# the others (`.continuous_abbrev_items()`).
build_column_glosses <- function(tokens, result, ci_level, decimal_mark = ".") {
  # The sentence names its own column: the header travels as an argument,
  # resolved from the vocabulary, never re-typed in the note's value.
  spec <- .continuous_token_columns(ci_level, decimal_mark)
  parts <- character(0)
  if ("med_ci" %in% tokens) {
    # The coverage quoted in the note is display text like the header
    # above it: same producer, same `decimal_mark` (decision 27). The
    # "%" travels outside the producer, as in `.continuous_ci_pct()`, and
    # takes the space its language puts before it.
    gloss <- spicy_fmt(
      "note_gloss_med_ci",
      spec[["med_ci"]][[1L]]$ci_label,
      spicy_fmt("note_coverage_pct", .ci_pct_display(ci_level, decimal_mark))
    )
    if (any(is.na(result$med_ci_lower))) {
      gloss <- paste(
        gloss,
        spicy_fmt("note_gloss_med_ci_undefined", spicy_str("cell_undefined"))
      )
    }
    parts <- c(parts, gloss)
  }
  if (length(parts) == 0L) {
    return(NULL)
  }
  paste(parts, collapse = " ")
}

# The method sentence of the SMD column: the direction of the difference
# and the threshold it is read against. A method sentence, not an
# abbreviation (decision 3 of the ADR of 2026-10-20): it stays under every
# value of `spicy_style(abbreviations = )`, and the SMD itself is defined
# with the other abbreviations. Not part of `build_column_glosses()`
# above: that one walks the `show_columns` vocabulary, and `smd` is
# deliberately an ARGUMENT rather than a token (a token would file a
# two-group comparison among the per-group descriptives).
#
# Four holes: the header of the column, the two group labels in the order
# the subtraction reads, and the imbalance threshold. The threshold is a
# displayed NUMBER, so it follows `decimal_mark` (decision 29-C) through
# `format_number()` -- `spicy_fmt()` substitutes no decimal mark, so a
# literal "0.1" in the template would print a period inside a
# comma-marked table.
build_smd_note <- function(show_smd, group_levels, decimal_mark = ".") {
  if (!show_smd) {
    return(NULL)
  }
  spicy_fmt(
    "note_smd_direction",
    spicy_str("header_smd"),
    group_levels[[1L]],
    group_levels[[2L]],
    format_number(0.1, digits = 1L, decimal_mark = decimal_mark)
  )
}


# --- internal: a residual variance of zero ---
# TRUE when each group of `g` holds a single value of `x`: the groups then
# differ by their constants alone, the residual variance of the comparison
# is zero, and no test, interval or effect size of it is defined (t.test()
# stops, an F or a design-based t is rounding noise, base R warns of an
# "essentially perfect fit"). Read from the data before any test, never
# from the size of a statistic. The caller sets apart a variable with no
# variance at all first. Shared by `table_continuous()`,
# `table_continuous_svy()`, `table_outcome()` and `table_continuous_lm()`.
.within_groups_constant <- function(x, g) {
  all(vapply(split(x, g), function(v) length(unique(v)) < 2L, logical(1)))
}

# --- internal: run group-comparison test ---
run_group_test <- function(xvec, gvec, n_groups, method) {
  row <- data.frame(
    test_type = NA_character_,
    statistic = NA_real_,
    df1 = NA_real_,
    df2 = NA_real_,
    p.value = NA_real_,
    stringsAsFactors = FALSE
  )

  if (method == "nonparametric") {
    if (n_groups == 2L) {
      wt <- stats::wilcox.test(xvec ~ gvec)
      row$test_type <- "wilcoxon"
      row$statistic <- unname(wt$statistic)
      row$p.value <- wt$p.value
    } else {
      kt <- stats::kruskal.test(xvec ~ gvec)
      row$test_type <- "kruskal"
      row$statistic <- unname(kt$statistic)
      row$df1 <- unname(kt$parameter)
      row$p.value <- kt$p.value
    }
  } else {
    var_equal <- (method == "student")
    if (n_groups == 2L) {
      tt <- stats::t.test(xvec ~ gvec, var.equal = var_equal)
      row$test_type <- if (var_equal) "student_t" else "welch_t"
      row$statistic <- unname(tt$statistic)
      row$df1 <- unname(tt$parameter)
      row$p.value <- tt$p.value
    } else {
      ft <- stats::oneway.test(xvec ~ gvec, var.equal = var_equal)
      row$test_type <- if (var_equal) "anova" else "welch_anova"
      row$statistic <- unname(ft$statistic)
      row$df1 <- unname(ft$parameter[1])
      row$df2 <- unname(ft$parameter[2])
      row$p.value <- ft$p.value
    }
  }

  row
}

# Internal: resolve a user-supplied effect_size value (a logical is
# refused at the public boundary) to the actual
# measure to compute, given the test method and group count. Returns
# `"none"` (compute nothing), `"hedges_g"`, `"eta2"`, `"r_rb"`, or
# `"epsilon2"`. When `explicit = TRUE` and the user-requested
# measure is incompatible with `(method, n_groups)`, an actionable
# error is raised; when `explicit = FALSE` the function silently
# falls back to "auto" -- this is the case e.g. when the user wrote
# `effect_size_ci = TRUE` without choosing a measure, where we set
# `effect_size = "auto"` upstream.
resolve_effect_size_choice <- function(
  effect_size,
  n_groups,
  method,
  explicit = TRUE
) {
  if (identical(effect_size, "none")) {
    return("none")
  }

  auto_choice <- if (method == "nonparametric") {
    if (n_groups == 2L) "r_rb" else "epsilon2"
  } else {
    if (n_groups == 2L) "hedges_g" else "eta2"
  }

  if (identical(effect_size, "auto")) {
    return(auto_choice)
  }

  is_parametric <- method %in% c("welch", "student")
  parametric_es <- c("hedges_g", "eta2")
  np_es <- c("r_rb", "epsilon2")

  if (is_parametric && effect_size %in% np_es) {
    if (!explicit) {
      return(auto_choice)
    }
    spicy_abort(
      sprintf(
        "Effect size `%s` is a nonparametric measure; switch `test = \"nonparametric\"` or pick `\"hedges_g\"` / `\"eta2\"`.",
        effect_size
      ),
      class = "spicy_invalid_input"
    )
  }
  if (!is_parametric && effect_size %in% parametric_es) {
    if (!explicit) {
      return(auto_choice)
    }
    spicy_abort(
      sprintf(
        "Effect size `%s` is a parametric measure; switch `test` to `\"welch\"` / `\"student\"` or pick `\"r_rb\"` / `\"epsilon2\"`.",
        effect_size
      ),
      class = "spicy_invalid_input"
    )
  }

  two_group_only <- c("hedges_g", "r_rb")
  multi_group_only <- c("eta2", "epsilon2")

  if (n_groups == 2L && effect_size %in% multi_group_only) {
    if (!explicit) {
      return(auto_choice)
    }
    spicy_abort(
      sprintf(
        "Effect size `%s` requires more than two groups; with two groups, pick `\"hedges_g\"` (parametric) or `\"r_rb\"` (nonparametric).",
        effect_size
      ),
      class = "spicy_invalid_input"
    )
  }
  if (n_groups > 2L && effect_size %in% two_group_only) {
    if (!explicit) {
      return(auto_choice)
    }
    spicy_abort(
      sprintf(
        "Effect size `%s` requires exactly two groups; with %d groups, pick `\"eta2\"` (parametric) or `\"epsilon2\"` (nonparametric).",
        effect_size,
        n_groups
      ),
      class = "spicy_invalid_input"
    )
  }

  effect_size
}

# --- internal: compute effect size ---
# `type` is one of `"hedges_g"`, `"eta2"`, `"r_rb"`, `"epsilon2"`,
# already resolved by `resolve_effect_size_choice()` against the
# (method, n_groups) compatibility matrix.
compute_effect_size <- function(
  xvec,
  gvec,
  n_groups,
  method,
  ci_level,
  type = NULL
) {
  row <- data.frame(
    es_type = NA_character_,
    es_value = NA_real_,
    es_ci_lower = NA_real_,
    es_ci_upper = NA_real_,
    stringsAsFactors = FALSE
  )
  alpha <- 1 - ci_level

  if (is.null(type)) {
    type <- if (method == "nonparametric") {
      if (n_groups == 2L) "r_rb" else "epsilon2"
    } else {
      if (n_groups == 2L) "hedges_g" else "eta2"
    }
  }

  if (identical(type, "r_rb")) {
    # Rank-biserial r from Wilcoxon W
    grp_levels <- if (is.factor(gvec)) {
      levels(gvec)
    } else {
      sort(unique(gvec), method = "radix")
    }
    n1 <- sum(gvec == grp_levels[1])
    n2 <- sum(gvec == grp_levels[2])
    wt <- stats::wilcox.test(xvec ~ gvec)
    w <- unname(wt$statistic)
    r <- 1 - (2 * w) / (n1 * n2)
    row$es_type <- "r_rb"
    row$es_value <- r
    # Fisher z-transform CI
    n_total <- n1 + n2
    if (n_total > 3L) {
      z <- atanh(r)
      se_z <- 1 / sqrt(n_total - 3)
      z_crit <- stats::qnorm(1 - alpha / 2)
      row$es_ci_lower <- tanh(z - z_crit * se_z)
      row$es_ci_upper <- tanh(z + z_crit * se_z)
    }
  } else if (identical(type, "epsilon2")) {
    # Epsilon-squared from Kruskal-Wallis H
    kt <- stats::kruskal.test(xvec ~ gvec)
    h <- unname(kt$statistic)
    n_total <- length(xvec)
    row$es_type <- "epsilon2"
    row$es_value <- max(0, (h - n_groups + 1) / (n_total - n_groups))
    # Bootstrap CI for epsilon-squared
    ci <- epsilon_sq_boot_ci(xvec, gvec, n_groups, ci_level)
    row$es_ci_lower <- ci[1]
    row$es_ci_upper <- ci[2]
  } else if (identical(type, "hedges_g")) {
    # Hedges' g (bias-corrected standardized mean difference)
    grp_levels <- if (is.factor(gvec)) {
      levels(gvec)
    } else {
      sort(unique(gvec), method = "radix")
    }
    x1 <- xvec[gvec == grp_levels[1]]
    x2 <- xvec[gvec == grp_levels[2]]
    n1 <- length(x1)
    n2 <- length(x2)
    s_pooled <- sqrt(
      ((n1 - 1) * stats::var(x1) + (n2 - 1) * stats::var(x2)) / (n1 + n2 - 2)
    )
    d <- (mean(x1) - mean(x2)) / s_pooled
    # Hedges' correction factor (J)
    g <- d * (1 - 3 / (4 * (n1 + n2 - 2) - 1))
    row$es_type <- "hedges_g"
    row$es_value <- g
    # Hedges & Olkin approximation for SE
    se_g <- sqrt(1 / n1 + 1 / n2 + g^2 / (2 * (n1 + n2)))
    z_crit <- stats::qnorm(1 - alpha / 2)
    row$es_ci_lower <- g - z_crit * se_g
    row$es_ci_upper <- g + z_crit * se_g
  } else if (identical(type, "eta2")) {
    # Eta-squared from one-way ANOVA (SS_between / SS_total)
    grand_mean <- mean(xvec)
    grp_levels <- if (is.factor(gvec)) {
      levels(gvec)
    } else {
      sort(unique(gvec), method = "radix")
    }
    ss_between <- 0
    for (g in grp_levels) {
      xg <- xvec[gvec == g]
      ss_between <- ss_between + length(xg) * (mean(xg) - grand_mean)^2
    }
    ss_total <- sum((xvec - grand_mean)^2)
    eta_sq <- ss_between / ss_total
    row$es_type <- "eta2"
    row$es_value <- eta_sq
    # CI via noncentral F
    n_total <- length(xvec)
    df1 <- n_groups - 1
    df2 <- n_total - n_groups
    f_obs <- (ss_between / df1) / ((ss_total - ss_between) / df2)
    ci <- eta_sq_ci(f_obs, df1, df2, ci_level)
    row$es_ci_lower <- ci[1]
    row$es_ci_upper <- ci[2]
  } else {
    spicy_abort(
      sprintf("Unknown effect-size type `%s`.", type),
      class = "spicy_invalid_input"
    )
  }

  row
}

# --- internal: CI for eta-squared via noncentral F ---
eta_sq_ci <- function(f_obs, df1, df2, ci_level) {
  alpha <- 1 - ci_level

  # Suppress benign pnbeta precision warnings from noncentral F
  pf_safe <- function(...) suppressWarnings(stats::pf(...))

  # Find lower ncp
  ncp_lower <- tryCatch(
    {
      if (pf_safe(f_obs, df1, df2, ncp = 0) < 1 - alpha / 2) {
        0
      } else {
        stats::uniroot(
          function(ncp) {
            pf_safe(f_obs, df1, df2, ncp = ncp, lower.tail = FALSE) -
              alpha / 2
          },
          interval = c(0, f_obs * (df1 + df2) * 5),
          tol = 1e-8
        )$root
      }
    },
    error = function(e) NA_real_
  )

  # Find upper ncp
  ncp_upper <- tryCatch(
    {
      stats::uniroot(
        function(ncp) {
          pf_safe(f_obs, df1, df2, ncp = ncp, lower.tail = FALSE) -
            (1 - alpha / 2)
        },
        interval = c(0, f_obs * (df1 + df2) * 5),
        tol = 1e-8
      )$root
    },
    error = function(e) NA_real_
  )

  # Convert ncp to eta-squared: eta_sq = ncp / (ncp + df1 + df2 + 1)
  n_total <- df1 + df2 + 1
  lower <- if (is.na(ncp_lower)) {
    NA_real_
  } else {
    max(0, ncp_lower / (ncp_lower + n_total))
  }
  upper <- if (is.na(ncp_upper)) {
    NA_real_
  } else {
    min(1, ncp_upper / (ncp_upper + n_total))
  }

  c(lower, upper)
}

# --- internal: bootstrap CI for epsilon-squared ---
epsilon_sq_boot_ci <- function(xvec, gvec, n_groups, ci_level, n_boot = 2000L) {
  alpha <- 1 - ci_level
  n_total <- length(xvec)

  compute_eps <- function(x, g, k) {
    h <- unname(stats::kruskal.test(x ~ g)$statistic)
    max(0, (h - k + 1) / (length(x) - k))
  }

  boot_vals <- vapply(
    seq_len(n_boot),
    function(i) {
      idx <- sample.int(n_total, replace = TRUE)
      xb <- xvec[idx]
      gb <- gvec[idx]
      # Ensure all groups are represented in the resample
      if (length(unique(gb)) < n_groups) {
        return(NA_real_)
      }
      tryCatch(compute_eps(xb, gb, n_groups), error = function(e) NA_real_)
    },
    double(1)
  )

  boot_vals <- boot_vals[!is.na(boot_vals)]
  if (length(boot_vals) < 100L) {
    return(c(NA_real_, NA_real_))
  }

  unname(stats::quantile(boot_vals, probs = c(alpha / 2, 1 - alpha / 2)))
}

# --- internal: decimal places, for the table or per variable -------------
# `digits` of `table_continuous()`, `table_continuous_svy()` and
# `table_continuous_lm()`: one number of decimals for the whole table, as
# everywhere in the package, or a vector named by column that gives the
# variables it names their own (point 9 of the ADR of 2026-10-23: a
# height measured to the centimeter and a BMI to one decimal belong in
# one table). A variable's value governs the numbers on its scale only.
#
# Checked before any column is read. Returns `table`, the table's number
# of decimals, and `named`, the named vector or NULL. Under a named
# vector, `table` is the number the call would have used without it --
# the style's when one is in force (`.style_arg_default()`), `default`
# otherwise -- and it is what the variables not named keep, with the
# numbers that are on no variable's scale. A name that matches no
# variable warns and is left out, as in `labels`, so one vector can serve
# every table of a project (`.continuous_digits_by_var()`); an unnamed
# vector of several values, a vector named
# in part or twice, and a value that is not a non-negative whole number
# are errors that give both forms.
.continuous_digits_arg <- function(
  digits,
  style,
  default,
  call = rlang::caller_env()
) {
  nms <- names(digits)
  whole <- is.numeric(digits) &&
    length(digits) > 0L &&
    !anyNA(digits) &&
    all(is.finite(digits)) &&
    all(digits >= 0) &&
    all(digits <= .Machine$integer.max) &&
    all(digits == trunc(digits))
  problem <- if (is.null(nms)) {
    if (length(digits) > 1L) {
      sprintf("`digits` has %d values and no names.", length(digits))
    } else if (!whole) {
      ""
    }
  } else if (anyNA(nms) || !all(nzchar(nms))) {
    "Some values of `digits` are named and others are not."
  } else if (anyDuplicated(nms)) {
    sprintf(
      "`digits` names %s more than once.",
      .quote_val(nms[duplicated(nms)][[1L]])
    )
  } else if (!whole) {
    bad <- if (is.numeric(digits)) {
      which(
        is.na(digits) |
          !(digits >= 0 &
            digits == trunc(digits) &
            digits <= .Machine$integer.max)
      )
    }
    if (length(bad) > 0L) {
      sprintf(
        "The value for `%s` is %s.",
        nms[[bad[[1L]]]],
        format(digits[[bad[[1L]]]])
      )
    } else {
      ""
    }
  }
  if (!is.null(problem)) {
    spicy_abort(
      c(
        "`digits` must be a non-negative whole number, or a vector of them named by column.",
        "x" = if (nzchar(problem)) problem,
        "i" = "One number for every variable: `digits = 1`.",
        "i" = "One per variable, the others at the default: `digits = c(height = 0, bmi = 1)`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  value <- as.integer(digits)
  if (is.null(nms)) {
    return(list(table = value, named = NULL))
  }
  list(
    table = as.integer(.style_arg_default(style, "digits", default)),
    named = stats::setNames(value, nms)
  )
}

# The decimals of each variable of the table under a named `digits`, named
# by column: its own value when the vector names it, the table's `digits`
# otherwise. NULL without a named vector, and when no variable of the
# table takes a value of its own, so such a call builds the very table
# the single number builds. A name that is no variable of the table warns
# and is left out (`.warn_unknown_names()`).
.continuous_digits_by_var <- function(named, vars, digits) {
  if (is.null(named)) {
    return(NULL)
  }
  .warn_unknown_names("digits", names(named), vars)
  out <- stats::setNames(rep(digits, length(vars)), vars)
  hit <- intersect(names(named), vars)
  out[hit] <- named[hit]
  if (all(out == digits)) NULL else out
}

# --- internal: the cell formatters of the descriptive display -------------
# One producer for every string the continuous vocabulary prints: the
# plain number, the p-value, the test gloss, the effect-size gloss, and
# the list separator that goes inside brackets under a comma decimal
# mark. `table_continuous()` and `table_outcome()` share it, so a
# convention settled once -- decision 25's frozen brackets, decision
# 27's decimal mark -- cannot hold in one table and not in the other.
#
# Returned as a list of closures rather than called here: the callers
# need them at several points of their own body, and the arguments
# they close over (`digits`, `decimal_mark`, ...) are constants of the
# table.
.continuous_cell_formatters <- function(
  digits,
  effect_size_digits = 2L,
  p_digits = 3L,
  decimal_mark = "."
) {
  # `signed_zero = TRUE` for an interval bound, which keeps the sign of a
  # zero (`.unsign_zero()`).
  fmt <- function(v, d = digits, signed_zero = FALSE) {
    # `d` holds one number of decimals per value under a named `digits`,
    # and `formatC()` takes a single one.
    out <- if (length(d) > 1L) {
      vapply(
        seq_along(v),
        function(i) {
          formatC(v[[i]], format = "f", digits = d[[i]], decimal.mark = ".")
        },
        character(1)
      )
    } else {
      formatC(v, format = "f", digits = d, decimal.mark = ".")
    }
    if (!signed_zero) {
      out <- .unsign_zero(out)
    }
    if (decimal_mark != ".") {
      out <- sub("\\.", decimal_mark, out)
    }
    ifelse(is.na(v), spicy_str("cell_undefined"), .group_digits(out))
  }

  # Delegate p-value formatting to the shared helper from
  # `table_continuous_lm.R`, which honors the user-supplied `p_digits`
  # (APA default: 3) and the configured decimal_mark.
  fmt_p <- function(p) format_p_value(p, decimal_mark, digits = p_digits)

  fmt_test <- function(test_type, stat, df1, df2, decimal_mark) {
    if (is.na(stat)) {
      return("")
    }
    s <- .unsign_zero(
      formatC(stat, format = "f", digits = 2L, decimal.mark = ".")
    )
    if (decimal_mark != ".") {
      s <- sub("\\.", decimal_mark, s)
    }
    # The statistic takes the thousands separator, its df never.
    s <- .group_digits(s)
    if (test_type == "wilcoxon") {
      paste0("W = ", s)
    } else if (test_type == "design_t") {
      # Design degrees of freedom are a COUNT of PSU minus strata, so
      # they print as an integer -- unlike the Welch t below, whose df
      # is a Satterthwaite fraction. Two branches rather than one
      # because the difference is real, not cosmetic.
      paste0("t(", formatC(df1, format = "f", digits = 0L), ") = ", s)
    } else if (test_type == "design_f") {
      paste0(
        "F(",
        formatC(df1, format = "f", digits = 0L),
        ", ",
        formatC(df2, format = "f", digits = 0L),
        ") = ",
        s
      )
    } else if (test_type == "kruskal") {
      d <- formatC(df1, format = "f", digits = 0L)
      paste0("H(", d, ") = ", s)
    } else if (is.na(df2)) {
      # t-test (welch or student): df can be fractional
      d <- formatC(df1, format = "f", digits = 2L, decimal.mark = ".")
      if (decimal_mark != ".") {
        d <- sub("\\.", decimal_mark, d)
      }
      paste0("t(", d, ") = ", s)
    } else {
      # F-test (welch_anova or anova)
      d1 <- formatC(df1, format = "f", digits = 0L)
      d2 <- formatC(df2, format = "f", digits = 2L, decimal.mark = ".")
      if (decimal_mark != ".") {
        d2 <- sub("\\.", decimal_mark, d2)
      }
      paste0("F(", d1, ", ", d2, ") = ", s)
    }
  }

  es_labels <- c(
    hedges_g = "g",
    eta2 = "\u03b7\u00b2",
    r_rb = "r_rb",
    epsilon2 = "\u03b5\u00b2"
  )

  fmt_es <- function(es_type, es_value, ci_lower, ci_upper, show_ci) {
    if (is.na(es_value)) {
      return("")
    }
    label <- es_labels[[es_type]]
    # The bounds below keep the sign of a zero, the estimate does not.
    v <- .unsign_zero(formatC(
      es_value,
      format = "f",
      digits = effect_size_digits,
      decimal.mark = "."
    ))
    if (decimal_mark != ".") {
      v <- sub("\\.", decimal_mark, v)
    }
    s <- paste0(label, " = ", .group_digits(v))
    if (show_ci && !is.na(ci_lower) && !is.na(ci_upper)) {
      lo <- formatC(
        ci_lower,
        format = "f",
        digits = effect_size_digits,
        decimal.mark = "."
      )
      hi <- formatC(
        ci_upper,
        format = "f",
        digits = effect_size_digits,
        decimal.mark = "."
      )
      if (decimal_mark != ".") {
        lo <- sub("\\.", decimal_mark, lo)
        hi <- sub("\\.", decimal_mark, hi)
      }
      lo <- .group_digits(lo)
      hi <- .group_digits(hi)
      # European convention: when the decimal mark is ",", switch the
      # list separator inside [LL, UL] to ";" to avoid the ambiguity
      # of "[0,07, 0,30]" where commas serve two roles.
      ci_sep <- .ci_sep_between(ci_bracket_separator(decimal_mark), lo, hi)
      ci_brackets <- .style_ci_brackets()
      s <- paste0(s, " ", ci_brackets[[1L]], lo, ci_sep, hi, ci_brackets[[2L]])
    }
    s
  }

  # European convention: with a comma decimal mark the list separator
  # inside brackets becomes ";" (same rule as the effect-size CI above).
  # The composite HEADER keeps ", " whatever the decimal mark: it names
  # the quartiles, it does not list two numbers.
  bracket_sep <- if (decimal_mark == ",") "; " else ", "

  # The weighted n: a count at the table's precision.
  fmt_count <- function(v) {
    .fmt_count(v, digits, decimal_mark, na = spicy_str("cell_undefined"))
  }

  list(
    fmt = fmt,
    fmt_p = fmt_p,
    fmt_test = fmt_test,
    fmt_es = fmt_es,
    fmt_count = fmt_count,
    bracket_sep = bracket_sep
  )
}

# --- internal: the token columns of the descriptive display ---------------
# The statistic columns of a continuous display frame, in token order,
# as a named list the caller writes into its frame.
#
# Two cells here are byte-critical and exist ONCE for that reason: the
# `med_iqr` composite (three numbers, frozen brackets, a separator that
# follows the decimal mark) and `n` (the only statistic that skips
# `fmt()`, because a count carries no decimals). Rewriting either in a
# sibling family is how two tables come to word the same cell
# differently.
#
# `blanked` is the caller's structural-blank rule: `table_continuous()`
# blanks a statistic the variable does not display (per-variable
# `show_columns`), `table_outcome()` has a single set of tokens and
# passes the identity.
#
# `row_digits` holds the decimals of each row under a named `digits`
# (NULL otherwise): a statistic on the variable's scale takes them, one
# marked `table_digits` keeps the table's.
.continuous_stat_cells <- function(
  result,
  tokens,
  spec,
  fmts,
  blanked = function(v, token) v,
  row_digits = NULL
) {
  fmt <- fmts$fmt
  # An interval bound keeps the sign of a zero.
  fmt_col <- function(v, e) {
    bound <- !is.null(e$ci_role)
    if (is.null(row_digits) || isTRUE(e$table_digits)) {
      fmt(v, signed_zero = bound)
    } else {
      fmt(v, row_digits, signed_zero = bound)
    }
  }
  bracket_sep <- fmts$bracket_sep
  out <- list()
  for (tok in tokens) {
    entries <- spec[[tok]]
    if (tok == "med_iqr") {
      # Composite cell: three statistics in one string, so it cannot go
      # through `fmt()` column by column.
      compact <- ifelse(
        is.na(result$median) | is.na(result$q1) | is.na(result$q3),
        spicy_str("cell_undefined"),
        paste0(
          fmt_col(result$median, entries[[1L]]),
          " [",
          fmt_col(result$q1, entries[[1L]]),
          bracket_sep,
          fmt_col(result$q3, entries[[1L]]),
          "]"
        )
      )
      out[[entries[[1L]]$name]] <- blanked(compact, tok)
    } else if (tok == "n") {
      # A count carries no decimals: the only statistic that skips
      # `fmt()`. An NA count is a group in which the variable has no
      # data: undefined, like the other cells of that group.
      n_cells <- .fmt_count(result$n, na = spicy_str("cell_undefined"))
      out[[entries[[1L]]$name]] <- blanked(n_cells, tok)
    } else if (tok == "weighted_n" && !is.null(fmts$fmt_count)) {
      w <- result[[entries[[1L]]$field]]
      out[[entries[[1L]]$name]] <- blanked(fmts$fmt_count(w), tok)
    } else {
      for (e in entries) {
        out[[e$name]] <- blanked(fmt_col(result[[e$field]], e), tok)
      }
    }
  }
  out
}

# --- internal: build formatted display data frame ---
build_display_df <- function(
  result,
  digits,
  decimal_mark,
  ci_level,
  show_p = FALSE,
  show_statistic = FALSE,
  show_n = TRUE,
  show_ci = TRUE,
  show_effect_size = FALSE,
  show_effect_size_ci = FALSE,
  show_smd = FALSE,
  effect_size_digits = 2L,
  p_digits = 3L,
  tokens_union = NULL,
  tokens_by_var = NULL,
  digits_by_var = NULL
) {
  # Every cell string of the family comes from one producer.
  fmts <- .continuous_cell_formatters(
    digits,
    effect_size_digits = effect_size_digits,
    p_digits = p_digits,
    decimal_mark = decimal_mark
  )
  fmt <- fmts$fmt
  fmt_p <- fmts$fmt_p
  fmt_test <- fmts$fmt_test
  fmt_es <- fmts$fmt_es

  # `has_group` here and `has_group` in `print.spicy_continuous_table()`
  # (`!is.null(group_var)`) are two spellings of one fact -- the column
  # and the attribute are set together by `table_continuous()`. Nothing
  # downstream depends on the pair agreeing any more: the separator
  # rule reads the block key, not the labels this branch blanks.
  has_group <- "group" %in% names(result)
  has_computed <- "statistic" %in% names(result)
  has_es <- "es_value" %in% names(result)
  # The SMD fields are part of every grouped frame's schema, so their
  # presence is not the question: `smd_type` is NA on every row when
  # the column was not asked for, and non-NA on the carrying row when
  # it was.
  has_smd <- "smd_value" %in% names(result)

  # The column names come from the vocabulary, never re-typed here: a
  # token declared in one place and spelled in another is how
  # `weighted_n` reached the display frame without reaching the
  # structured view.
  spec <- .continuous_token_columns(ci_level)

  # Legacy callers pass `show_ci` / `show_n` and no tokens: rebuild the
  # historical column set from them so the default display is untouched.
  if (is.null(tokens_union)) {
    tokens_union <- order_continuous_tokens(c(
      "m",
      "sd",
      "min",
      "max",
      if (isTRUE(show_ci)) "ci",
      if (isTRUE(show_n)) "n"
    ))
  }
  if (is.null(tokens_by_var)) {
    uvars <- unique(result$variable)
    tokens_by_var <- stats::setNames(
      rep(list(tokens_union), length(uvars)),
      uvars
    )
  }
  # Structural blank (not an en-dash): the column belongs to another
  # variable of the table, the statistic is not undefined here.
  shows <- function(token) {
    vapply(
      result$variable,
      function(v) token %in% tokens_by_var[[v]],
      logical(1),
      USE.NAMES = FALSE
    )
  }
  blanked <- function(v, token) {
    v[!shows(token)] <- ""
    v
  }

  df <- stats::setNames(
    data.frame(
      result$label,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    .CON_KEY_VARIABLE
  )
  if (has_group) {
    df[[.CON_KEY_GROUP]] <- result$group
  }
  # A named `digits`: the decimals of the variable each row describes.
  row_digits <- if (!is.null(digits_by_var)) {
    unname(digits_by_var[result$variable])
  }
  cells <- .continuous_stat_cells(
    result,
    tokens_union,
    spec,
    fmts,
    blanked,
    row_digits = row_digits
  )
  for (nm in names(cells)) {
    df[[nm]] <- cells[[nm]]
  }

  if (has_group) {
    # Deduplicate Variable labels: show only on first row per block
    vars <- result$variable
    for (i in seq_along(vars)) {
      if (i > 1L && vars[i] == vars[i - 1L]) {
        df[[.CON_KEY_VARIABLE]][i] <- ""
      }
    }

    # Add test columns if computed and requested
    if (has_computed && show_statistic) {
      df[[.CON_KEY_TEST]] <- vapply(
        seq_len(nrow(result)),
        function(i) {
          tt <- result$test_type[i]
          if (is.na(tt)) {
            tt <- "welch_t"
          }
          fmt_test(
            tt,
            result$statistic[i],
            result$df1[i],
            result$df2[i],
            decimal_mark
          )
        },
        character(1)
      )
    }
    if (has_computed && show_p) {
      df[[.CON_KEY_P]] <- vapply(result$p.value, fmt_p, character(1))
    }
    if (has_es && show_effect_size) {
      df[[.CON_KEY_ES]] <- vapply(
        seq_len(nrow(result)),
        function(i) {
          fmt_es(
            result$es_type[i],
            result$es_value[i],
            result$es_ci_lower[i],
            result$es_ci_upper[i],
            show_effect_size_ci
          )
        },
        character(1)
      )
    }
    # A comparison that cannot run (a variable with no variance, too few
    # observations in a group, a test that errors or is refused, a
    # non-finite effect size) leaves its cells empty on the row that
    # carries them, the first of the variable: they show the undefined
    # mark, as an undefined statistic does everywhere in the family. A
    # blank is then only a cell that does not apply, on the other rows.
    # The SMD needs no such step: `fmt()` marks an undefined one, and two
    # equal constants are balanced, an SMD of 0.
    carrier <- !duplicated(result$variable)
    for (nm in intersect(
      c(.CON_KEY_TEST, .CON_KEY_P, .CON_KEY_ES),
      names(df)
    )) {
      df[[nm]][carrier & !nzchar(df[[nm]])] <- spicy_str("cell_undefined")
    }
    # LAST, and that is a constraint rather than a preference. The
    # console re-labels an orphaned "companion" column on a
    # continuation panel by looking LEFT for its carrier
    # (`R/tables_ascii.R`): "SMD" is not a companion, but inserting it
    # BETWEEN `Test` and `p` would re-label an orphaned `p` as
    # "p (SMD)", silently wrong.
    if (has_smd && show_smd) {
      # A bare number: the ES column prefixes a glyph because it
      # changes measure from row to row, whereas the SMD is always the
      # same quantity and its name is in the header (tableone renders
      # it the same way). Only the first row of each variable block
      # carries it; an undefined cell shows the `cell_undefined` dash,
      # as `fmt()` does everywhere else.
      df[[.CON_KEY_SMD]] <- ifelse(
        is.na(result$smd_type),
        "",
        fmt(result$smd_value, effect_size_digits)
      )
    }
  }

  df
}


# --- internal: rename CI columns for export ---
# The engines below carry the CI level in the SPANNER, so the column
# keys are the bare bounds. The median CI keeps its own keys: two
# columns named "LL" would collide.
#
# KEY to KEY, both sides read from the vocabulary. Freezing the short
# names is what keeps the flextable `col_keys`, the gt column ids and the
# `th[id="%s"]` CSS selector out of reach of a translated header.
rename_ci_cols <- function(display_df, ci_level) {
  nms <- names(display_df)
  for (e in .continuous_ci_entries(ci_level)) {
    nms[nms == e$name] <- e$short_name
  }
  names(display_df) <- nms
  display_df
}

# --- internal: spanner layout shared by every rendering engine ---
# One entry per spanner, in column order: every column spans itself
# except the CI bound pairs, which share one spanner. Driven by the
# actual column keys so any `show_columns` selection renders the same
# way on every engine.
#
# Each entry carries a `key` (the MECHANICS: gt spanner ids, lookups) and
# a `label` (the TEXT a reader sees). The two are the same string in
# English and free to diverge at stage 2.
#
# Structural danger kept as-is: the pairing requires the two bounds to be
# ADJACENT and in LL-then-UL order. Any other layout degrades silently to
# one-column spanners.
desc_spanner_groups <- function(
  col_keys,
  ci_level,
  decimal_mark = ".",
  es_ci = FALSE
) {
  # One pair per interval token, LL then UL, in vocabulary order. The
  # matching below is KEY against key (`short_name`, `ci_key`), so the
  # mark moves only the labels the groups carry.
  pairs <- .continuous_token_columns(ci_level, decimal_mark)[c("ci", "med_ci")]
  labels <- .continuous_labels(col_keys, ci_level, decimal_mark, es_ci)
  groups <- list()
  i <- 1L
  n <- length(col_keys)
  while (i <= n) {
    matched <- FALSE
    for (p in pairs) {
      if (
        identical(col_keys[i], p[[1L]]$short_name) &&
          i < n &&
          identical(col_keys[i + 1L], p[[2L]]$short_name)
      ) {
        groups[[length(groups) + 1L]] <- list(
          key = p[[1L]]$ci_key,
          label = p[[1L]]$ci_label,
          cols = c(i, i + 1L),
          # The bound headers under the spanner: the ROLE the vocabulary
          # already records, not a regex over the column key.
          bounds = c(p[[1L]]$short_label, p[[2L]]$short_label)
        )
        i <- i + 2L
        matched <- TRUE
        break
      }
    }
    if (!matched) {
      groups[[length(groups) + 1L]] <- list(
        key = col_keys[i],
        label = labels[i],
        cols = i
      )
      i <- i + 1L
    }
  }
  groups
}

# --- internal: build 2-row header vectors ---
# The two-row header of any descriptive engine: the resolved headers,
# with a spanner label written across the columns it covers and the
# per-column sub-headers underneath it.
#
# Parameterized on the two resolvers rather than on the continuous
# vocabulary, so a family whose spanners are its `by` groups builds its
# header through the same function. The continuous vocabulary is not a
# second entry point: `export_desc_table()` binds it as the DEFAULT of
# its `header_layout` argument (`hl_labels` / `hl_spanners`) and every
# engine reads the header through `hl_headers()`, so there is exactly
# one caller of this function and one place the default lives.
#
# `spanned` is FALSE when no spanner covers more than one column (or
# keeps the header of its one column, `.spans_columns()`): the engines
# then print `top` as the one header row, with no empty second row under
# it. With a spanner, the label of every other column is on the bottom
# row, the row of the bounds, and the top row is blank over it: a label
# of one line sits at the bottom of the header, as in a panel of
# `table_stack()` and in the console (`ascii_group_header()`).
build_header_rows_from <- function(col_keys, labels_fn, spanners_fn) {
  nc <- length(col_keys)
  top <- labels_fn(col_keys)
  bot <- rep("", nc)
  spanned <- FALSE
  under <- logical(nc)
  for (g in spanners_fn(col_keys)) {
    top[g$cols] <- g$label
    if (.spans_columns(g)) {
      bot[g$cols] <- g$bounds
      under[g$cols] <- TRUE
      spanned <- TRUE
    }
  }
  if (spanned) {
    bot[!under] <- top[!under]
    top[!under] <- ""
  }
  list(top = top, bottom = bot, spanned = spanned)
}

# Whether a group of the header spans its columns, its label over the
# headers of its columns, the rule under it drawn. A group of one column
# is headed by its label alone, unless it asks to keep the header of its
# column under it (`keep_bounds`): the battery's groups do, since a group
# that `top` and `show_n = FALSE` reduce to one column would otherwise
# lose the name of its statistic. Read by every engine, the console
# included (`ascii_group_header()`).
.spans_columns <- function(g) {
  length(g$cols) > 1L || isTRUE(g$keep_bounds)
}

# --- internal: the count / p-value right-hand columns ---
# The counts and the p-value right-align, every other numeric column
# centers. Compared KEY against key -- `Variable` and `Group` can never
# collide with these, they are excluded upstream by position rather than
# by name.
#
# "Weighted n" is a count and aligns with `n`, the rule
# `table_continuous_lm()` has always applied. Excel is now the ONLY
# caller: the three HTML/Word engines used to reach the rule through
# their `align = "auto"` else-arm, which was dead once `"auto"` was
# removed from the public enum. Excel reaches it at `align = "decimal"`
# only -- its cells are unpadded, so the default has no decimal stack to
# center and keeps this convention instead; `"center"` and `"right"`
# take the same literal alignment they take everywhere else.
.continuous_right_cols <- function(col_keys) {
  which(col_keys %in% c(.CON_KEY_N, .CON_KEY_WEIGHTED_N, .CON_KEY_P))
}

# --- internal: export to various formats ---
export_desc_table <- function(
  display_df,
  output,
  ci_level,
  stub_keys,
  align = "decimal",
  decimal_mark = ".",
  show_n = TRUE,
  # Block geometry is the CALLER's, like the title just below: each
  # family knows what a block of its own is and derives it from a typed
  # key. This used to default to `NULL` and fall through to a
  # derivation from the label column, which is how the exporter came to
  # hold a second, weaker answer to a question its callers had already
  # answered. The default now says "no blocks", which is a table
  # without rules -- never a table with the wrong ones.
  sep_rows = integer(0),
  indent_rows = integer(0),
  # The group rows of a family that crosses its variables, and the
  # columns their label spans in Typst: the stub and the columns of the
  # groups, before the statistics of the crossing
  # (`.spicy_tt_span_label()`). None by default.
  span_rows = integer(0),
  span_cols = 0L,
  indent_text = "  ",
  indent_text_excel_clipboard = strrep("\u00A0", 6),
  title = NULL,
  untitled = FALSE,
  excel_path,
  excel_sheet,
  excel_append = FALSE,
  clipboard_delim,
  word_path,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  note = NULL,
  header_layout = NULL,
  clipboard_label = NULL,
  # The effect-size cells carry their interval: their header states its
  # level (`.continuous_label_map()`).
  es_ci = FALSE,
  # The typed view of the same rows: the full-precision values of the
  # number cells of the Excel sheet (`.xl_body()`).
  structured = NULL,
  call = rlang::caller_env()
) {
  # The title is the CALLER's: each family words it from its own
  # registry key, and this function must never invent one. Refusing
  # here rather than defaulting keeps a family that forgets it from
  # shipping six untitled engines. A table the user asked to leave
  # untitled (`title = FALSE` or `""` in `table_multiresponse()`) says
  # so with `untitled`, and every engine then sets no title.
  if (!isTRUE(untitled) && (is.null(title) || !nzchar(title))) {
    spicy_abort(
      "Internal: export_desc_table() needs the caller's title.",
      class = "spicy_internal_invariant"
    )
  }
  if (isTRUE(untitled)) {
    title <- NULL
  }
  # The file is checked before any engine runs, and the errors name the
  # table function the user called.
  if (output == "excel") {
    .check_output_path(excel_path, output, call = call)
    validate_logical_scalar(excel_append, "excel_append", call = call)
  }
  if (output == "word") {
    .check_output_path(word_path, output, call = call)
    validate_logical_scalar(word_append, "word_append", call = call)
  }
  # The header layer, parameterized. Three closures -- how a bound key
  # is shortened for the engines, what header a key prints, and which
  # columns share a spanner -- because the SIX engines below each call
  # them and none of them may re-derive one. `NULL` is the continuous
  # vocabulary, i.e. the behavior of every caller until now, byte for
  # byte; `table_categorical_svy()` supplies its own, whose spanners are
  # its `by` groups rather than its interval bounds.
  hl_rename <- header_layout$rename %||%
    function(df) rename_ci_cols(df, ci_level)
  hl_spanners <- header_layout$spanners %||%
    function(keys) desc_spanner_groups(keys, ci_level, decimal_mark, es_ci)
  hl_labels <- header_layout$labels %||%
    function(keys) .continuous_labels(keys, ci_level, decimal_mark, es_ci)
  hl_headers <- function(keys) {
    build_header_rows_from(keys, hl_labels, hl_spanners)
  }

  # The stub: one label column ("Variable"), or two when a family puts
  # the group in a column of its own. The KEYS, not a count -- gt
  # addresses both its columns and its spanner ids by frozen name.
  has_indent <- length(indent_rows) > 0L

  # Pre-pad numeric cells with figure-spaces (U+2007, digit-width) so
  # that every string in a column has the same width with the decimal
  # mark at the same internal position. Centering those uniform-width
  # strings then stacks the decimal points vertically. We use this
  # strategy on every engine that renders the body strings -- flextable,
  # word, ASCII print, plus gt and tinytable -- rather than
  # gt::cols_align_decimal() / tinytable::style_tt(align = "d"). The
  # native primitives render differently on each engine (gt looks
  # right-aligned; tinytable centers each cell on its own value rather
  # than on the decimal mark), so going through the pad-then-center
  # path gives a single homogeneous decimal alignment across all
  # engines. Same approach as `table_regression()` and
  # `table_continuous_lm()` for cross-function consistency. Excel is
  # excluded (proportional fonts make cell-string padding unreliable).
  # The clipboard is deliberately absent from the padding engines:
  # its payload is parsed, not read at a fixed width, and the U+2007
  # pad character is not whitespace to a parser (a padded number
  # pastes as text beside an unpadded number).
  use_decimal <- identical(align, "decimal")
  needs_padding_engine <- output %in%
    c("flextable", "word", "gt", "tinytable")

  # The padding then becomes phantoms of the characters it stands for,
  # as in a panel of `table_stack()` (`.desc_cell_marks()`,
  # R/cells_rich.R): each engine writes them in its markup, flextable as
  # figure spaces, Word on a decimal tab stop. The groups of cells serve
  # the Word tab stops only, and stay off the frame the engines read.
  cell_groups <- NULL
  if (use_decimal && needs_padding_engine) {
    left_skip <- length(stub_keys)
    numeric_cols <- setdiff(seq_along(display_df), seq_len(left_skip))
    for (j in numeric_cols) {
      display_df[[j]] <- decimal_align_strings(
        display_df[[j]],
        decimal_mark = decimal_mark,
        pad_char = "\u2007"
      )
    }
    display_df <- .desc_cell_marks(display_df, numeric_cols)
    cell_groups <- attr(display_df, "spicy_cell_groups")
    attr(display_df, "spicy_cell_groups") <- NULL
  }

  # ---- tinytable ----
  if (output == "tinytable") {
    .spicy_require("tinytable", "`output = \"tinytable\"`", call = call)

    old_tt_opt <- getOption("tinytable_print_output")
    options(tinytable_print_output = "html")
    on.exit(options(tinytable_print_output = old_tt_opt), add = TRUE)

    display_df <- hl_rename(display_df)
    nc <- ncol(display_df)
    col_keys <- names(display_df)
    groups_spec <- hl_spanners(col_keys)

    # Block indentation: the label loses the console's prefix, and the
    # cell takes the indent of a level row below, as in a stacked panel
    # (`.spicy_tt_level_indent()`).
    if (has_indent) {
      display_df[[1L]][indent_rows] <- substring(
        display_df[[1L]][indent_rows],
        nchar(indent_text) + 1L
      )
    }

    # Sub-row labels: empty for single-col spanners, LL/UL under each
    # CI spanner. Absent CI columns simply contribute no pair. With no
    # spanner at all, the labels are the column names and there is one
    # header row.
    hdrs <- hl_headers(col_keys)
    colnames(display_df) <- if (hdrs$spanned) hdrs$bottom else hdrs$top
    top_i <- if (hdrs$spanned) -1 else 0

    # gspec walks the actual column keys in order, so any
    # `show_columns` selection renders with the right spanners.
    #
    # Indexed by the LABEL, not the key: `tinytable::group_tt(j = )`
    # takes the printed text as the list name, so there is no choice.
    # The constraint that follows is upstream's, and it is a stage-2
    # hazard: two columns whose headers TRANSLATE to the same string
    # collapse into one entry and a column disappears from the header.
    # Same hazard as A10 in the categorical family.
    gspec <- list()
    for (g in Filter(.spans_columns, groups_spec)) {
      gspec[[g$label]] <- g$cols
    }

    tt <- tinytable::tt(
      display_df,
      caption = title,
      notes = note
    )
    if (hdrs$spanned) {
      tt <- tinytable::group_tt(tt, j = gspec)
    }
    tt <- .spicy_tt_bare(
      tt,
      stub = length(stub_keys),
      decimal_mark = decimal_mark
    )
    # User data reaches the cells (level labels, variable labels):
    # escape it, like every other engine of the family does.
    tt <- .spicy_tt_escape(tt)
    # The phantoms of the cells, after the escape and the minus sign.
    tt <- .spicy_tt_add_cell_marks(tt)

    # Body alignment. The first column ("Variable") and "Group" (when
    # present) are always left-aligned; numeric columns honor the
    # `align` argument: "decimal" -> center uniform-width pre-padded
    # strings (same strategy as table_regression() / table_continuous_lm());
    # "center" / "right" -> their literal alignment.
    left_j <- seq_along(stub_keys)
    for (lj in left_j) {
      tt <- tinytable::style_tt(tt, j = lj, align = "l")
    }
    numeric_j <- setdiff(seq_len(nc), left_j)
    if (use_decimal && length(numeric_j) > 0L) {
      # Cells were pre-padded with figure-spaces upstream; centering
      # uniform-width strings places the decimal points at the same
      # horizontal position. Same tinytable strategy as
      # `table_regression()`.
      tt <- tinytable::style_tt(tt, j = numeric_j, align = "c")
    } else if (identical(align, "center") && length(numeric_j) > 0L) {
      tt <- tinytable::style_tt(tt, j = numeric_j, align = "c")
    } else if (identical(align, "right") && length(numeric_j) > 0L) {
      for (rj in numeric_j) {
        tt <- tinytable::style_tt(tt, j = rj, align = "r")
      }
    }

    # Spanner alignment
    spanner_center_j <- setdiff(seq_len(nc), left_j)
    tt <- tinytable::style_tt(
      tt,
      i = top_i,
      j = spanner_center_j,
      align = "c"
    )
    tt <- tinytable::style_tt(tt, i = top_i, j = left_j, align = "l")

    # APA lines
    tt <- tinytable::style_tt(
      tt,
      i = top_i,
      j = seq_len(nc),
      line = "t",
      line_width = 0.06
    )
    # Rule under each two-column spanner (the CI pairs).
    for (g in groups_spec) {
      if (.spans_columns(g)) {
        tt <- tinytable::style_tt(
          tt,
          i = -1,
          j = g$cols,
          line = "b",
          line_width = 0.06
        )
      }
    }
    tt <- tinytable::style_tt(
      tt,
      i = 0,
      j = seq_len(nc),
      line = "b",
      line_width = 0.06
    )
    tt <- tinytable::style_tt(
      tt,
      i = nrow(display_df),
      j = seq_len(nc),
      line = "b",
      line_width = 0.06
    )

    # Light separators between variable blocks
    for (sr in sep_rows) {
      tt <- tinytable::style_tt(
        tt,
        i = sr - 1L,
        j = seq_len(nc),
        line = "b",
        line_width = 0.03
      )
    }

    # Block indentation, the engine half.
    if (has_indent) {
      tt <- .spicy_tt_level_indent(tt, indent_rows)
    }
    tt <- .spicy_tt_span_label(tt, span_rows, span_cols)

    return(.spicy_tt_file(tt, file, call = call))
  }

  # ---- gt ----
  if (output == "gt") {
    .spicy_require("gt", "`output = \"gt\"`", call = call)

    display_df <- hl_rename(display_df)
    gt_col_keys <- names(display_df)
    groups_spec <- hl_spanners(gt_col_keys)
    # This branch renders the two survey families as well, and THEIR
    # column keys are qualified by a `by` level ("Q\"x n"), i.e. user
    # data. gt writes a column id RAW into the `headers="..."` attribute
    # of every body cell and into the `th[id="%s"]` selector below,
    # where a double quote aborted sass and took the render down.
    # `.gt_safe_ids()` is the identity on this family's own frozen keys,
    # and `hl_headers()` / `groups_spec` keep reading the KEY, so no
    # header moves.
    gt_ids <- .gt_safe_ids(gt_col_keys)
    gt_col_ids <- unname(gt_ids)
    # Block indentation: the console's prefix is swapped for the one of
    # a level row in gt, as in a stacked panel (`.spicy_gt_level_label()`).
    if (has_indent) {
      display_df[[1L]][indent_rows] <- .spicy_gt_level_label(substring(
        display_df[[1L]][indent_rows],
        nchar(indent_text) + 1L
      ))
    }
    names(display_df) <- gt_col_ids
    tbl <- .spicy_gt(display_df)
    tbl <- .spicy_gt_cell_marks(tbl, decimal_mark)

    # Sub-row labels: empty for single-col spanners, LL/UL under each
    # CI spanner. With no spanner at all, the labels are the column
    # labels and no spanner is built.
    gt_hdrs <- hl_headers(gt_col_keys)
    label_list <- as.list(if (gt_hdrs$spanned) gt_hdrs$bottom else gt_hdrs$top)
    names(label_list) <- gt_col_ids
    tbl <- gt::cols_label(tbl, .list = label_list)
    if (!gt_hdrs$spanned) {
      groups_spec <- list()
    }

    # A spanner over the groups of several columns only: the label of a
    # column of its own is its column label, at the bottom of the header.
    for (g in Filter(.spans_columns, groups_spec)) {
      tbl <- gt::tab_spanner(
        tbl,
        label = g$label,
        columns = gt_col_ids[g$cols],
        # The id is MACHINE state (`left_spanners` below reads it back),
        # so it is built from the key, never from the printed label.
        id = paste0("spn_", g$key)
      )
    }

    # Alignment. The Variable / Group columns are always left-aligned;
    # numeric columns honor the `align` argument: "decimal" centers
    # uniform-width pre-padded strings (same strategy as
    # table_regression() / table_continuous_lm()); "center" / "right"
    # use gt::cols_align() literally.
    for (sk in stub_keys) {
      tbl <- gt::cols_align(tbl, align = "left", columns = gt_ids[[sk]])
    }
    left_cols <- unname(gt_ids[stub_keys])
    numeric_cols <- setdiff(gt_col_ids, left_cols)
    if (use_decimal && length(numeric_cols) > 0L) {
      # Cells were pre-padded with figure-spaces upstream; centering
      # uniform-width strings places the decimal points at the same
      # horizontal position. Same gt strategy as `table_regression()`.
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "center") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "center", columns = numeric_cols)
    } else if (identical(align, "right") && length(numeric_cols) > 0L) {
      tbl <- gt::cols_align(tbl, align = "right", columns = numeric_cols)
    }

    # The stub columns carry no spanner (their labels are column labels,
    # left-aligned by `cols_align()` above).

    # APA borders
    rule <- gt::cell_borders(
      sides = "bottom",
      color = "currentColor",
      weight = gt::px(1)
    )
    rule_top <- gt::cell_borders(
      sides = "top",
      color = "currentColor",
      weight = gt::px(1)
    )
    light_rule <- gt::cell_borders(
      sides = "bottom",
      color = "#cccccc",
      weight = gt::px(0.5)
    )

    tbl <- gt::tab_options(
      tbl,
      table.border.top.width = gt::px(0),
      table.border.bottom.width = gt::px(0),
      table_body.border.top.width = gt::px(0),
      table_body.border.bottom.width = gt::px(0),
      table_body.hlines.color = "transparent",
      column_labels.border.top.width = gt::px(0),
      column_labels.border.bottom.width = gt::px(0),
      column_labels.border.lr.color = "transparent"
    )

    # Bound columns of every CI spanner (mean CI, median CI).
    ci_cols <- unlist(lapply(
      groups_spec,
      function(g) if (.spans_columns(g)) gt_col_ids[g$cols] else NULL
    ))
    tbl <- gt::tab_style(
      tbl,
      style = rule_top,
      locations = if (gt_hdrs$spanned) {
        gt::cells_column_spanners()
      } else {
        gt::cells_column_labels()
      }
    )
    if (length(ci_cols) > 0L) {
      tbl <- gt::tab_style(
        tbl,
        style = rule_top,
        locations = gt::cells_column_labels(columns = ci_cols)
      )
    }
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_column_labels()
    )
    tbl <- gt::tab_style(
      tbl,
      style = rule,
      locations = gt::cells_body(rows = nrow(display_df))
    )

    # Light separators between variable blocks
    for (sr in sep_rows) {
      tbl <- gt::tab_style(
        tbl,
        style = light_rule,
        locations = gt::cells_body(rows = sr - 1L)
      )
    }

    # CSS overrides. The CI-specific selector is only emitted when the
    # CI columns are present; without CI the column-label-row top
    # border rule simply doesn't apply (no header rows to draw it on).
    has_any_ci <- length(ci_cols) > 0L
    ci_css_sel <- if (has_any_ci) {
      paste(
        vapply(
          ci_cols,
          function(id) {
            # Same second line of defense as the categorical selector:
            # the ids are sanitized upstream, so this is the identity
            # today -- and the guarantee the sass compiler never again
            # sees an unterminated attribute selector from this branch.
            sprintf(
              '.gt_table thead tr:last-child th[id="%s"]',
              .css_escape_string(id)
            )
          },
          character(1)
        ),
        collapse = ",\n"
      )
    } else {
      ""
    }
    apa_css <- paste(
      ".gt_table thead tr:first-child {",
      "  border-top: 1px solid currentColor !important;",
      "}",
      ".gt_table thead tr.gt_spanner_row {",
      "  border-bottom-style: none !important;",
      "}",
      ".gt_table thead th, .gt_table thead td {",
      "  background-color: transparent !important;",
      "}",
      if (has_any_ci) paste0(ci_css_sel, " {") else "",
      if (has_any_ci) {
        "  border-top: 1px solid currentColor !important;"
      } else {
        ""
      },
      if (has_any_ci) "}" else "",
      ".gt_table thead tr:last-child {",
      "  border-bottom: 1px solid currentColor !important;",
      "}",
      ".gt_table tbody tr:last-child {",
      "  border-bottom: 1px solid currentColor !important;",
      "}",
      ".gt_table tbody tr {",
      "  border-top-style: none !important;",
      "  border-bottom-style: none !important;",
      "}",
      sep = "\n"
    )
    tbl <- gt::opt_css(tbl, css = apa_css)

    # The same title the five other engines print. gt was the last
    # engine of the descriptive families to carry none.
    tbl <- .spicy_gt_apa_title(tbl, title)

    return(.spicy_gt_attach_note(
      tbl,
      note,
      stub = length(stub_keys),
      decimal_mark = decimal_mark
    ))
  }

  # ---- flextable / word ----
  if (output %in% c("flextable", "word")) {
    what <- sprintf("`output = \"%s\"`", output)
    .spicy_require("flextable", what, call = call)
    if (output == "word") {
      .spicy_require("officer", what, call = call)
    }
    display_df <- hl_rename(display_df)
    col_keys <- names(display_df)
    nc <- length(col_keys)
    hdrs <- hl_headers(col_keys)
    groups_spec <- hl_spanners(col_keys)

    # Block indentation: flextable indents with `padding.left` below,
    # so the console's prefix comes OFF the label first. One
    # indentation is the design; keeping both would double it, and the
    # padding is the one that survives every backend (HTML and docx).
    if (has_indent) {
      display_df[[1L]][indent_rows] <- substring(
        display_df[[1L]][indent_rows],
        nchar(indent_text) + 1L
      )
    }

    map <- data.frame(
      col_keys = col_keys,
      top = hdrs$top,
      bottom = hdrs$bottom,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    # No spanner: one header row, no empty second row under it.
    if (!hdrs$spanned) {
      map$bottom <- NULL
    }

    display_df <- .apply_minus_sign(
      display_df,
      decimal_mark = decimal_mark,
      stub = length(stub_keys)
    )
    # The phantoms as figure spaces in the table, the cells with their
    # marks kept for the superscripts and the Word tab stops
    # (`.spicy_ft_cell_marks()`, R/cells_rich.R).
    marked <- display_df
    attr(marked, "spicy_cell_groups") <- cell_groups
    display_df[] <- lapply(display_df, .cell_marks_flat)
    ft <- flextable::flextable(display_df)
    ft <- .spicy_ft_cell_marks(ft, marked, decimal_mark)
    ft <- flextable::set_header_df(ft, mapping = map, key = "col_keys")
    # Spanner geometry by equality of TEXT: neighboring header cells
    # holding the same non-empty string are merged, and `map$top` carries
    # the resolved labels where it used to carry the keys. Second
    # label-indexed mechanism of the family after `gspec` above, and the
    # same stage-2 hazard: two neighboring columns whose headers
    # translate alike would merge into a phantom spanner.
    # `map$col_keys` stays the frozen key, so only the header geometry is
    # exposed. The empty cells stay apart (`merge_h()` merged them).
    ft <- .ft_merge_header_spanners(ft, map[names(map) != "col_keys"])

    bd <- spicy_fp_border(color = "black", width = 1)
    bd_light <- spicy_fp_border(color = "#cccccc", width = 0.5)

    left_j <- seq_along(stub_keys)
    numeric_j <- setdiff(seq_len(nc), left_j)

    ft <- flextable::align(ft, j = left_j, part = "all", align = "left")
    if (use_decimal && length(numeric_j) > 0L) {
      # Cells were pre-padded by `decimal_align_strings()` above;
      # CENTER the padded strings in the default body font (no
      # monospace override). Same single-font policy as
      # table_regression() (regression_dispatch.R:1345): with
      # uniform-precision columns, centering still LOOKS decimal-
      # aligned because every cell has the same character width.
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "header",
        align = "center"
      )
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "body",
        align = "center"
      )
    } else if (identical(align, "center") && length(numeric_j) > 0L) {
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "all",
        align = "center"
      )
    } else if (identical(align, "right") && length(numeric_j) > 0L) {
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "header",
        align = "center"
      )
      ft <- flextable::align(
        ft,
        j = numeric_j,
        part = "body",
        align = "right"
      )
    }

    # APA borders. An intermediate header line is drawn under each
    # two-column spanner (the CI pairs), and only under those.
    ft <- flextable::hline_top(ft, part = "header", border = bd)
    for (g in groups_spec) {
      if (.spans_columns(g)) {
        ft <- flextable::hline(
          ft,
          i = 1,
          j = g$cols,
          part = "header",
          border = bd
        )
      }
    }
    ft <- flextable::hline_bottom(ft, part = "header", border = bd)
    ft <- flextable::hline_bottom(ft, part = "body", border = bd)

    # Light separators between variable blocks
    for (sr in sep_rows) {
      ft <- flextable::hline(
        ft,
        i = sr - 1L,
        part = "body",
        border = bd_light
      )
    }

    # Block indentation, the engine half: the label lost its prefix
    # above, flextable puts it back as real padding.
    if (has_indent) {
      ft <- flextable::padding(
        ft,
        i = indent_rows,
        j = 1,
        part = "body",
        padding.left = .SPICY_FT_LEVEL_PAD
      )
    }

    ft <- flextable::autofit(ft)
    ft <- .spicy_ft_attach_note(ft, note)

    if (output == "word") {
      # Word aligns the cells on its decimal tab stops.
      ft <- .spicy_ft_word_tabs(ft)
      # Same title the console prints, from the same helper.
      ft <- .spicy_ft_word_caption(ft, title)
      return(.spicy_save_docx(
        ft,
        word_path,
        word_template,
        word_append,
        call = call
      ))
    }

    # Same title the console prints, from the same helper.
    ft <- .spicy_ft_html_caption(.spicy_ft_html_frame(ft), title)
    class(ft) <- c("spicy_flextable", class(ft))
    return(ft)
  }

  # ---- excel ----
  if (output == "excel") {
    .spicy_require("openxlsx2", "`output = \"excel\"`", call = call)

    keys <- names(display_df)
    display_df <- hl_rename(display_df)
    col_keys <- names(display_df)
    nc <- length(col_keys)
    hdrs <- hl_headers(col_keys)
    groups_spec <- hl_spanners(col_keys)
    ci_pairs <- Filter(.spans_columns, groups_spec)

    # Block indentation: Excel has no indent style here, so the
    # indentation IS the label -- the console's prefix is swapped for
    # the wider one. `indent_rows` are the typed indented rows, never
    # rows sniffed back from the prefix: `make_stronger_indent()`
    # strips leading characters, so a row that carries no prefix would
    # lose its own first letters.
    if (has_indent) {
      display_df[[1L]] <- make_stronger_indent(
        display_df[[1L]],
        indent_text,
        indent_text_excel_clipboard,
        indent_rows
      )
    }

    xl <- .spicy_excel_workbook(
      excel_path,
      excel_sheet,
      excel_append,
      call = call
    )
    wb <- xl$wb
    excel_sheet <- xl$sheet

    # Same title the console prints, from the same helper, then the
    # two header rows two lines below; an untitled table starts on the
    # first row, as in `table_regression()`.
    if (!is.null(title)) {
      wb <- .spicy_xl_add_data(
        wb,
        x = title,
        start_row = 1
      )
    }
    # With no spanner, one header row: the "bottom" row is the top one.
    top_header_row <- if (is.null(title)) 1L else 3L
    bot_header_row <- top_header_row + as.integer(hdrs$spanned)
    first_body_row <- bot_header_row + 1L

    wb <- .spicy_xl_add_data(
      wb,
      x = as.data.frame(t(hdrs$top), stringsAsFactors = FALSE),
      start_row = top_header_row,
      col_names = FALSE
    )
    if (hdrs$spanned) {
      wb <- .spicy_xl_add_data(
        wb,
        x = as.data.frame(t(hdrs$bottom), stringsAsFactors = FALSE),
        start_row = bot_header_row,
        col_names = FALSE
      )
    }
    # An NA or "" cell is not written, so it is empty in Excel (see
    # .spicy_xl_add_data()).
    wb <- .spicy_xl_add_data(
      wb,
      x = display_df,
      start_row = first_body_row,
      col_names = FALSE,
      row_names = FALSE
    )

    for (g in Filter(function(g) length(g$cols) > 1L, ci_pairs)) {
      wb <- openxlsx2::wb_merge_cells(
        wb,
        dims = openxlsx2::wb_dims(rows = top_header_row, cols = g$cols)
      )
    }
    last_row <- bot_header_row + nrow(display_df)

    # Alignment. The label columns (Variable, and Group when present)
    # are always left-aligned; the numeric columns follow `align`, the
    # same column-level rule the other engines apply through
    # `cols_align()` / `style_tt(j = )`:
    #
    #   "center" -- every numeric column centers;
    #   "right"  -- every numeric column right-aligns;
    #   "decimal" (default) -- Excel cells are NOT figure-space padded
    #     (padding does not align decimals under a proportional font),
    #     so there is nothing to center into a decimal stack. This value
    #     keeps the engine's own convention instead: the counts and the
    #     p-value right-align, the rest centers. That is the rule
    #     `.continuous_right_cols()` names, and Excel is its one caller.
    #
    # The spanner row is styled with the body here, as it always has
    # been; the HTML engines center it independently.
    left_cols <- seq_along(stub_keys)
    numeric_cols <- setdiff(seq_len(nc), left_cols)
    right_cols <- if (use_decimal) {
      .continuous_right_cols(col_keys)
    } else if (identical(align, "right")) {
      numeric_cols
    } else {
      integer(0)
    }
    center_cols <- setdiff(numeric_cols, right_cols)
    all_rows <- top_header_row:last_row

    wb <- openxlsx2::wb_add_cell_style(
      wb,
      dims = openxlsx2::wb_dims(rows = all_rows, cols = left_cols),
      horizontal = "left"
    )
    if (length(center_cols) > 0L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = all_rows, cols = center_cols),
        horizontal = "center",
        vertical = "center"
      )
    }
    if (length(right_cols) > 0L) {
      wb <- openxlsx2::wb_add_cell_style(
        wb,
        dims = openxlsx2::wb_dims(rows = all_rows, cols = right_cols),
        horizontal = "right"
      )
    }

    # APA borders. The intermediate header line under the CI spanner
    # is only drawn when the CI columns are present.
    #
    # IMPORTANT: openxlsx2::wb_add_border() has formal defaults
    # `left_border = right_border = top_border = bottom_border = "thin"`,
    # so an explicit `top_border = "thin"` call paints all four sides
    # unless the others are set to NULL. Pass NULL on every unused
    # side to draw only the intended rule.
    # A single header row takes both rules in one call.
    wb <- openxlsx2::wb_add_border(
      wb,
      dims = openxlsx2::wb_dims(rows = top_header_row, cols = 1:nc),
      top_border = "thin",
      bottom_border = if (hdrs$spanned) NULL else "thin",
      left_border = NULL,
      right_border = NULL
    )
    for (g in ci_pairs) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = top_header_row, cols = g$cols),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }
    if (hdrs$spanned) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = bot_header_row, cols = 1:nc),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }
    if (nrow(display_df) > 0) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = last_row, cols = 1:nc),
        bottom_border = "thin",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }

    # Light separators between variable blocks
    for (sr in sep_rows) {
      wb <- openxlsx2::wb_add_border(
        wb,
        dims = openxlsx2::wb_dims(rows = sr - 1L + bot_header_row, cols = 1:nc),
        bottom_border = "hair",
        top_border = NULL,
        left_border = NULL,
        right_border = NULL
      )
    }

    wb <- .xl_body(
      wb,
      display_df,
      keys,
      structured,
      first_body_row,
      length(stub_keys),
      decimal_mark
    )
    # Disclosure note (what left the table, which test was used) two
    # rows below the body -- the same text the console prints.
    wb <- .spicy_xl_add_note(wb, note = note, start_row = last_row + 2L)
    wb <- .spicy_xl_set_widths(
      wb,
      sheet = excel_sheet,
      cells = .spicy_xl_cells(
        display_df,
        headers = list(hdrs$top, hdrs$bottom)
      )
    )
    wb <- .xl_ignore_text_numbers(wb, excel_sheet)

    if (.spicy_writes()) {
      openxlsx2::wb_save(wb, excel_path, overwrite = TRUE)
    }
    return(invisible(excel_path))
  }

  # ---- clipboard ----
  if (output == "clipboard") {
    .spicy_clip_preflight()

    display_df <- hl_rename(display_df)
    col_keys <- names(display_df)
    nc <- length(col_keys)
    hdrs <- hl_headers(col_keys)

    # Block indentation: the payload is parsed text, so like Excel its
    # indentation is the label itself.
    if (has_indent) {
      display_df[[1L]] <- make_stronger_indent(
        display_df[[1L]],
        indent_text,
        indent_text_excel_clipboard,
        indent_rows
      )
    }

    # The sub-label row carries the LL / UL labels of the CI pairs;
    # with no CI column it is empty and is dropped rather than
    # pasted as a blank line (same rule as `clipboard_payload()`).
    clip_mat <- if (any(nzchar(hdrs$bottom))) {
      rbind(hdrs$top, hdrs$bottom, as.matrix(display_df))
    } else {
      rbind(hdrs$top, as.matrix(display_df))
    }
    # Same title and same disclosure note the console prints, from
    # the same helpers.
    txt <- .clipboard_payload_desc(
      clip_mat,
      clipboard_delim,
      title = title,
      note = note
    )
    if (.spicy_writes()) {
      clipr::write_clip(txt)
    }
    # The families that go through this exporter are no longer only the
    # continuous ones: a categorical design table announcing itself as
    # "Descriptive statistics" names the wrong table.
    spicy_inform(
      clipboard_label %||% "Descriptive statistics copied to clipboard."
    )
    return(invisible(display_df))
  }

  spicy_abort(
    paste0("Unknown output format: ", output),
    class = "spicy_invalid_input"
  )
}
