# ---------------------------------------------------------------------------
# spicy's display-string registry, and the layer that resolves a key to the
# label a reader sees.
#
# Every string a reader of a spicy TABLE sees -- column headers, row labels,
# cell contents, titles, table footnotes -- lives here and nowhere else.
# Deliberately NOT here (see dev/i18n_string_census.md section 6):
#   * R conditions (errors, warnings, messages): they stay English, they are
#     read by developers and quoted in bug reports;
#   * argument token VALUES ("welch", "HC3", "refit"): API identifiers;
#   * public output COLUMN NAMES (`Variable`, `Level`, `N_valid`, ...): a
#     documented contract that user code indexes into.
#
# Keys are stable; values are the English defaults. A key is never derived
# from its value, and no mechanism of the package may branch on a displayed
# string -- see dev/i18n_string_census.md section 1.6. That rule is what
# makes the resolution below safe: a translated label moves the text a
# reader sees and nothing else, because the frozen half of every couple
# (the column name, the block identity, the encoded token) is a constant
# written out in the source and never read from here.
#
# `spicy_str()` resolves, in order:
#   getOption("spicy.labels")[[key]] -> language set -> English default.
# `spicy_fmt()` is untouched: it formats whatever `spicy_str()` returns, so
# a set whose grammar needs the holes in another order writes them in the
# positional form (`%1$s`) and nothing else changes.
#
# Non-ASCII glyphs are written as \uXXXX escapes, as everywhere else in the
# package (CRAN portability; see dev/fix_nonascii.R).
# ---------------------------------------------------------------------------

.spicy_strings <- c(
  # -- missing values: display level and disclosure notes ------------------
  row_missing_level = "(Missing)",
  # One list for every variable that lost values: the variables of the
  # rows first, in display order, then the grouping variables (the `by`,
  # or the `select` variables of `table_outcome()`), each item a
  # `note_missing_item`. A missing grouping value takes the row out of
  # more than its own variable -- the whole table, or a block -- which the
  # help page of each function states and the n column shows. The item
  # puts the count first, "22 for Height (cm)": a count in parentheses
  # after a label that ends in one would close two parentheses back to
  # back. Two holes, the label then the count, written positionally.
  note_missing_removed = "Missing values removed: ",
  note_declared_missing_removed = "Declared missing values removed: ",
  note_missing_item = "%2$d for %1$s",
  # The distinct rows behind a list whose counts can overlap (a row
  # missing both variables of `cross_tab()`), the rows of a missing `by`
  # included.
  note_missing_rows_total = "; %d rows in total",
  # The rows a missing weight removed: a sentence of its own, as the
  # weights column is not a variable the table displays.
  note_rows_missing_weights = "Rows with missing %s removed: %d.",
  # The rows a regression model left out for a missing value.
  note_rows_missing_removed = "Rows with missing values removed: %d.",
  # A model fitted on multiply imputed data (R/regression_pool.R): the
  # number of data sets, then what differs between them.
  note_mi_pooled = "Estimates pooled over %d imputed data sets (Rubin's rules).",
  note_mi_n_varies = "The number of observations varies between the imputed data sets (%s); the smallest is shown.",
  note_mi_nonconvergence = "The model did not converge in %d of the %d imputed data sets.",
  note_mi_singular = "Singular fit in %d of the %d imputed data sets: the random-effect structure is at or near the boundary of the parameter space there.",
  # The rule of the pooled R-squared: van Ginkel (2020) standardizes in each
  # data set, then pools.
  note_mi_r2 = "R\u00B2: standardization before pooling (van Ginkel 2020).",
  note_mi_no_r2 = "R\u00B2 not shown: the pooling rule does not hold for a model with an offset.",
  note_mi_no_adj_r2 = "Adjusted R\u00B2 not shown: the number of observations or the residual df vary between the imputed data sets.",
  note_mi_d1_few = "Partial F left empty: the complete-data df are too few for the pooled test.",
  note_weights_fallback = "weights",
  # Decision 17: the weighted table names its weights up front.
  note_weighted_by = "Statistics weighted by %s.",
  # The sample size of `table_categorical()`, the first sentence of its
  # note (the APA sample table gives N in the general note): the rows of
  # the data the table describes, a row missing `by` out under `drop_na =
  # TRUE`. Under `by`, the groups follow in the order of their columns,
  # each a `note_sample_size_group_item`, the column of missing `by`
  # values included, so their n add up to N. Weighted counts fill the
  # cells, so under `weights` the sentence says that N counts rows.
  note_sample_size = "N\u00A0=\u00A0%s.",
  note_sample_size_groups = "N\u00A0=\u00A0%s: %s.",
  note_sample_size_unweighted = "N\u00A0=\u00A0%s (unweighted).",
  note_sample_size_groups_unweighted = "N\u00A0=\u00A0%s (unweighted): %s.",
  note_sample_size_group_item = "%s (n\u00A0=\u00A0%s)",
  # The direction of the percentages under `by`, said after the sample
  # size in both directions, so that two tables of one report never
  # leave the reader to add up the cells to know which one is which.
  # `table_categorical_svy()` says the column one too.
  note_percent_column = "Percentages are column percentages.",
  note_percent_row = "Percentages are row percentages.",
  # `table_battery_svy()`: the row percentages are estimates of the design.
  note_percent_row_svy = "Percentages are row percentages estimated under the design.",
  # A variable with no observed value in a group (every value missing
  # there, typically a question not asked in that group) has no data in
  # it, which is not a missing answer: its cells in that group show
  # `cell_undefined`, its observations there are not counted in
  # `note_missing_removed`, and the note gives one sentence per set of
  # groups. Two holes in `_in`: the labels the rows display of the
  # variables with no data in the same groups, then those groups, each
  # list joined by `.join_and()`. Without `by`, the variables with no
  # observed value at all take `note_no_data`, one sentence for all.
  note_no_data = "No data for %s.",
  note_no_data_in = "No data for %s in %s.",
  # Default Excel sheet names, resolved when `excel_sheet = NULL`
  # (decision 16: the \usage line stays clean, and the name can follow
  # the table language at stage 2).
  excel_sheet_regression = "Regression",
  excel_sheet_categorical = "Categorical",
  excel_sheet_continuous = "Descriptives",
  excel_sheet_continuous_lm = "Linear models",
  excel_sheet_outcome = "Outcome",

  # -- table titles: descriptive families -----------------------------------
  title_categorical = "Categorical table",
  title_categorical_by = "Categorical table by %s",
  title_continuous = "Descriptive statistics",
  title_continuous_by = "Descriptive statistics by %s",
  title_continuous_lm_by = "Continuous outcomes by %s",
  title_continuous_lm_by_fallback = "Predictor",
  # `table_outcome()` names the OUTCOME and nothing else. The grouping
  # variables are the rows of the table, so listing them in the title
  # would repeat the stub -- and a table with six blocks has no title
  # left. Decision 32.
  title_outcome = "Descriptive statistics of %s",
  title_freq = "Frequency table: %s",
  # Three holes: row variable, the (possibly empty) cross fragment, the
  # percentage suffix. `y` is optional in `cross_tab()`, so the " x <y>" part
  # cannot live inside this template.
  title_crosstab = "Crosstable: %s%s%s",
  title_crosstab_by = " x %s",
  title_crosstab_group = "%s | %s\u00A0=\u00A0%s",
  title_percent_row = " (Row %)",
  title_percent_column = " (Column %)",
  title_percent_none = " (n)",
  title_varlist = "vl: %s",
  title_varlist_anonymous = "vl: <data>",
  title_varlist_empty = "vl: (no columns selected)",
  # The numbered caption of a table in Word, around its number and before
  # its title: "Table 3: Title" (`.spicy_ft_word_caption()`).
  caption_word_table = "Table ",
  caption_word_sep = ": ",

  # -- freq() and cross_tab(): headers, margin and block labels -------------
  header_category = "Category",
  label_values = "Values",
  header_freq = "Freq.",
  header_percent = "Percent",
  header_valid_percent = "Valid Percent",
  header_cum_percent = "Cum. Percent",
  header_cum_valid_percent = "Cum. Valid Percent",
  row_valid = "Valid",
  row_missing_block = "Missing",
  label_total = "Total",
  note_label = "Label: %s",
  note_class = "Class: %s",
  note_data = "Data: %s",
  note_weight = "Weight: %s",
  note_weight_applied = "Weight: (applied)",
  note_weight_rescaled = " (rescaled)",

  # -- table_categorical(): column headers -----------------------------------
  # The column NAME stays frozen English -- it is the contract user code
  # indexes into. These keys name only the HEADER a reader sees, which
  # reaches the engines through `col_meta$display_label`.
  header_variable = "Variable",
  # Not `header_percent` ("Percent", freq()'s full-width column): this is
  # the bare glyph a two-row categorical header prints under a group.
  header_percent_symbol = "%",
  # Two holes: the group label (DATA -- a level of `by`) and the statistic
  # ("n" / "%"). One template for both, so their order is translatable in
  # one move; the "%" glyph travels as an ARGUMENT of sprintf, never
  # inside the template. Third key of value "%s %s" after
  # `header_with_ci_suffix` and `header_ame_by_category` -- one key per
  # ROLE is the registry's rule, not one key per string.
  header_group_qualified = "%s %s",
  header_effect_size = "Effect size",
  # The margin COLUMN of table_categorical(), distinct from the totals ROW
  # of freq() / cross_tab() (`label_total`): a level of `by` displayed with
  # it is refused (`.cat_margin_key()`), and a language may want one word
  # in the stub and another over a column.
  header_margin_total = "Total",

  # -- association measures: one key per measure, shared by the three
  #    families that name it (cross_tab() note, table_categorical() note
  #    and header, assoc_measures() row labels) ------------------------------
  stat_cramer_v = "Cram\u00E9r's V",
  stat_phi = "Phi",
  stat_gamma = "Goodman-Kruskal Gamma",
  stat_tau_b = "Kendall's Tau-b",
  # "Stuart's Tau-c" is the SAS PROC FREQ label (honoring Stuart, 1953);
  # SPSS and PSPP print "Kendall's tau-c" for the same statistic.
  stat_tau_c = "Stuart's Tau-c",
  stat_somers_d = "Somers' D",
  stat_lambda = "Lambda",
  # The symbol over the measure column of `table_categorical()` when every
  # variable carries the same measure, as `table_continuous_lm()` heads its
  # column with d or g (decision of 2026-10-24), and the name of that
  # column; the note defines it as any displayed symbol (`.abbrev_registry()`).
  # The three measures above without one keep their name over the column.
  # Glyphs: the French set inherits them.
  header_assoc_cramer_v = "V",
  header_assoc_phi = "\u03C6",
  header_assoc_tau_b = "\u03C4b",
  header_assoc_gamma = "\u03B3",

  # -- cross_tab() statistics note ------------------------------------------
  note_p_prefix_lt = "p\u00A0<\u00A0%s",
  note_p_prefix_eq = "p\u00A0=\u00A0%s",
  test_chisq = "\u03C7\u00B2(%s)\u00A0=\u00A0%s, %s",
  note_chisq_simulated = " (simulated)",
  # The 95 is hardcoded upstream (dev/i18n_string_census.md section 4.7,
  # inconsistency 2); the literal "%" here is why this key is read through
  # `spicy_str()` and never through `spicy_fmt()`.
  note_assoc_ci = ", 95% CI [",
  note_yates_applied = "Yates continuity correction applied.",
  note_stats_subtable = "Stats computed on %dx%d sub-table after dropping empty rows / columns.",
  note_warning_prefix = "Warning: ",
  note_expected_lt5 = "%d expected cell%s\u00A0<\u00A05 (%s%%).",
  note_expected_lt1 = "%d expected cell%s\u00A0<\u00A01.",
  note_min_expected = " Minimum expected\u00A0=\u00A0%s",
  note_expected_advice = ". Consider %s or set globally via %s.",
  note_kv_pair = "%s\u00A0=\u00A0%s",

  # -- headers shared by more than one family --------------------------------
  # The standard-error header. It lived in the `table_regression()`
  # block until `table_continuous_svy()` displayed the same quantity
  # under the same name: one key per ROLE, and the role here is "the
  # header over a standard error", not "a column of the regression
  # table". Duplicating it would let the two families drift into two
  # translations of one word.
  header_se = "SE",
  # The design-effect header of the survey twins: the ratio of the
  # design-based variance to the variance a simple random sample of the
  # same size would give. Abbreviated, like `header_effect_size_short`,
  # because it sits over a narrow numeric column; the note spells it out.
  header_deff = "DEff",

  # -- mathematical glyphs: frozen, never translated ------------------------
  # One key per GLYPH, all roles confined -- except where the same glyph
  # names two different statistics (global vs partial), which the package
  # may want to gloss differently without a side effect.
  symbol_t = "t",
  symbol_z = "z",
  # The global Wald F of `table_continuous_lm()`; the three other test
  # glyphs of that family are `symbol_t` / `symbol_z` / `symbol_chi_sq`.
  # Also the header of the partial F of `table_regression()`, as
  # `symbol_chi_sq` is that of its partial chi-squared.
  symbol_f = "F",
  symbol_chi_sq = "\u03C7\u00B2",
  # The statistic column of a fit whose coefficients are tested by
  # profile likelihood (logistf): each row's likelihood-ratio chi-square.
  symbol_chi_sq_lr = "LR \u03C7\u00B2",
  symbol_beta = "\u03B2",
  # The increment glyph a difference-of-means header opens with. Not
  # `fitstat_change_prefix` ("\u0394%s"), which is a template for a
  # nested-comparison ROW label.
  symbol_delta = "\u0394",
  # The two standardized mean differences of `table_continuous_lm()`.
  symbol_cohens_d = "d",
  symbol_hedges_g = "g",
  symbol_eta_sq_partial = "\u03B7\u00B2",
  symbol_omega_sq_global = "\u03C9\u00B2",
  symbol_omega_sq_partial = "\u03C9\u00B2",
  symbol_f2_global = "f\u00B2",
  symbol_f2_partial = "f\u00B2",
  symbol_r2 = "R\u00B2",
  # Composed character (base + combining diacritic): never retype it, copy
  # it. Sensitive to Unicode normalization and to ASCII width computation.
  symbol_sigma_hat = "\u03C3\u0302",
  # The rows of the random-effects block of a regression table: the
  # standard deviation of a random effect (or of the residual), its
  # variance on `re_scale = "variance"`, and a correlation.
  symbol_sigma = "\u03C3",
  symbol_sigma_sq = "\u03C3\u00B2",
  symbol_rho = "\u03C1",
  # The coefficient of the inverse Mills ratio, a row of the error terms
  # of a two-step selection model.
  symbol_lambda = "\u03BB",

  # -- table_regression(): column headers -----------------------------------
  header_events_n = "Events/total",
  header_b = "B",
  # The coefficient header of a table of outcomes whose blocks are on
  # different scales (B, OR, IRR): each outcome then names its measure,
  # `label_outcome_measure` (the outcome, the measure).
  header_estimate = "Estimate",
  label_outcome_measure = "%s (%s)",
  header_p = "p",
  # The adjusted p-value beside the raw one (`show_columns = "p_adj"`).
  header_p_adj = "p adj.",
  header_df = "df",
  # The statistic column of a model read by `fallback = "broom"`: the
  # tidier names neither the test nor its distribution, so neither glyph
  # `symbol_t` nor `symbol_z` heads it.
  header_statistic = "Statistic",
  header_pd = "pd",
  header_rhat = "R-hat",
  header_ess_bulk = "ESS (bulk)",
  header_ess_tail = "ESS (tail)",
  header_mcse = "MCSE",
  # A model fitted on imputed data (`show_columns = "fmi"`).
  header_fmi = "FMI",
  # The variance inflation factor of a term (`show_columns = "vif"`).
  header_vif = "VIF",
  header_rmst = "dRMST (%s)",
  header_rmst_no_horizon = "dRMST",
  header_risk_diff = "dRisk (%s)",
  header_risk_diff_no_horizon = "dRisk",
  header_ame = "AME",
  header_ci_label_confidence = "CI",
  header_ci_label_credible = "CrI",
  header_ci_label_hdi = "HDI",
  # Two holes: coverage percentage, interval label. One template for the
  # three families, so the percentage / label order is translatable at once.
  header_ci_spanner = "%s%% %s",
  header_with_ci_suffix = "%s %s",
  header_model_prefixed = "%s: %s",
  header_ame_by_category = "%s %s",
  # "AME" before the header of an AME column shown without `ame` ("AME p").
  header_ame_qualified = "%s %s",
  header_companion_qualified = "%s (%s)",
  # The header of a cell that holds its estimate's SE or interval
  # (`se_layout`, `ci_layout = "inline"`): "B (SE)", then "B (SE) [95% CI]",
  # the brackets those of the style (holes 2 and 4).
  header_inline_se = "%s (%s)",
  header_inline_ci = "%s %s%s%s",
  # The p-value of the test of a term (`partial_p`), qualified by the
  # symbol of its test so that it never reads as a coefficient's p: the p
  # header, then "F" or the chi-square ("p (F)", "p adj. (F)").
  header_partial_p = "%s (%s)",
  # Exponentiated-coefficient headers, per family / link.
  header_exp_or = "OR",
  header_exp_irr = "IRR",
  header_exp_hr = "HR",
  header_exp_rr = "RR",
  header_exp_mr = "MR",
  header_exp_tr = "TR",
  header_exp_generic = "exp(B)",
  # The standardized coefficients of the same table.
  header_exp_beta = "exp(\u03B2)",

  # -- table_regression(): fit-statistic row labels -------------------------
  header_n_lower = "n",
  fitstat_n_events = "Events",
  label_weighted_n = "Weighted n",
  fitstat_adj_r2 = "Adj. R\u00B2",
  # One hole: a translatable qualifier, as `fitstat_r2_qualified`.
  fitstat_adj_r2_qualified = "Adj. R\u00B2 (%s)",
  # One hole: a PROPER NAME (McFadden / Nagelkerke / Tjur / Bayes), never
  # translated.
  fitstat_pseudo_r2 = "R\u00B2 (%s)",
  # One hole: a translatable qualifier.
  fitstat_r2_qualified = "R\u00B2 (%s)",
  label_r2_within = "within",
  label_r2_between = "between",
  label_r2_overall = "overall",
  label_r2_marginal = "marginal",
  label_r2_conditional = "conditional",
  # The deviance R2 of a glm, 1 - D / D0 (Cameron & Windmeijer 1997).
  label_r2_deviance = "deviance",
  # The robust R2 of an MM-estimator (Renaud & Victoria-Feser 2010).
  label_r2_robust = "robust",
  fitstat_theta = "\u03B8 (dispersion)",
  fitstat_alpha = "\u03B1 (=\u00A01/\u03B8)",
  # The NB1 dispersion of glmmTMB's nbinom1, V = mu(1 + delta): Stata's
  # name for it (`nbreg, dispersion(constant)`), since alpha is NB2's.
  fitstat_delta = "\u03B4 (NB1 dispersion)",
  fitstat_phi = "\u03C6 (precision)",
  # The exceedance of an extended-support beta regression (Kosmidis &
  # Zeileis 2026).
  fitstat_nu = "\u03BD (exceedance)",
  fitstat_qic = "QIC",
  fitstat_qicu = "QICu",
  fitstat_scale = "Scale",
  fitstat_max_cluster_size = "Max cluster size",
  # The observations an lmrob fit weights below 0.1 / n, the outlier rule
  # of its summary().
  # The rule of the outliers row: "0.1/n" or the threshold of the fits,
  # written under the table's decimal mark (.n_outliers_label()).
  fitstat_n_outliers = "Outliers (weight < %s)",
  fitstat_n_outliers_mixed = "Outliers (weight below each fit's threshold)",
  fitstat_elpd_loo = "ELPD (LOO)",
  fitstat_looic = "LOOIC",
  fitstat_waic = "WAIC",
  fitstat_icc = "ICC",
  fitstat_rmse = "RMSE",
  fitstat_aic = "AIC",
  fitstat_aicc = "AICc",
  fitstat_bic = "BIC",
  fitstat_deviance = "Deviance",
  fitstat_log_lik = "Log-likelihood",
  # Harrell's C of a Cox model, as a row (the footer sentence below
  # carries it with its standard error when the row is not shown).
  fitstat_concordance = "Concordance",
  # survey's `extractAIC.svyglm` returns the effective number of
  # parameters of the design beside the criterion itself. Opt-in, under
  # its own name -- it was published under "AIC" until 0.13.
  fitstat_eff_p = "Effective parameters",
  # Nested-comparison change tokens: one template over the base label.
  fitstat_change_prefix = "\u0394%s",
  fitstat_f_change = "F-change",
  # Under a non-classical `vcov`, the change test of a pair is a Wald test
  # of the added block on the requested matrix: an F in the t regime, a
  # chi-square in the z regime. Named apart so the row says which test.
  fitstat_wald_f_change = "Wald F-change",
  fitstat_wald_chi2_change = "Wald \u03C7\u00B2 (change)",
  fitstat_p_change = "p (change)",

  # -- table_regression(): subordinate block captions ------------------------
  # The English word is the block's IDENTITY (`coefs$parent_var`, matched
  # by `.REG_BLOCK_TERMS`, published by `tidy()` and `as_structured()`)
  # and stays frozen there. These keys name only the CAPTION a reader
  # sees, resolved at render time by `.reg_block_label()`.
  label_block_thresholds = "Thresholds",
  label_block_non_proportional = "Non-proportional effects",
  label_block_scale_effects = "Scale effects",
  # The B column of the block carries the effective degrees of freedom,
  # which the caption says.
  label_block_smooth_terms = "Smooth terms (edf)",
  label_block_random_effects = "Random effects",
  # The random effects of the other parts of a glmmTMB fit: the name of the
  # block of their coefficients, after a comma.
  label_block_re_zero_inflation = "Random effects, zero-inflation",
  label_block_re_zero_hurdle_zero = "Random effects, zero hurdle, Pr(y\u00A0=\u00A00)",
  label_block_re_dispersion = "Random effects, dispersion",
  label_block_re_precision = "Random effects, precision",
  label_block_zero_inflation = "Zero-inflation",
  # The two zero hurdles model opposite events -- pscl's zero part
  # Pr(y > 0), glmmTMB's Pr(y = 0) -- so each caption names its event.
  label_block_zero_hurdle = "Zero hurdle, Pr(y\u00A0>\u00A00)",
  label_block_zero_hurdle_zero = "Zero hurdle, Pr(y\u00A0=\u00A00)",
  label_block_dispersion = "Dispersion",
  label_block_precision = "Precision",
  # The auxiliary parameters of a sample-selection model, under the
  # heading summary() gives them. The three row words follow the symbol
  # ("\u03C3 (outcome error)"), as the random-effects rows do.
  label_block_error_terms = "Error terms",
  # The spread and the covariance of the random coefficients of a mixed logit.
  label_block_random_coefficients = "Random coefficients",
  label_error_sigma = "outcome error",
  label_error_rho = "error correlation",
  label_error_lambda = "inverse Mills ratio",
  # The parameters of a random-effect block with a structured covariance
  # that no glyph names: the lag of a Toeplitz correlation (one hole, a
  # number), the range and the smoothness of a spatial one.
  label_re_lag = "lag %s",
  label_re_range = "Range",
  label_re_smoothness = "Smoothness",
  # The two equations of a selection model, each row under the header of
  # its term ("educ:"). Display only: the terms stay "selection: educ"
  # in `keep`, `drop` and tidy().
  label_equation_selection = "selection",
  label_equation_outcome = "outcome",
  # Not a subordinate block: the leading section of a conditional-logit
  # (mlogit) table, the coefficients shared by every alternative. Same
  # split between a frozen identity and a translated caption, resolved
  # by the same `.reg_block_label()`.
  label_block_alternative_invariant = "All alternatives",
  # One hole: the block's (or the factor variable's) caption. The colon
  # is typography, not a word, and it belongs to the template because
  # its spacing is language-dependent -- it closes up against the word
  # in English and takes a thin space in French.
  label_block_header = "%s:",
  # Joins the parts of an interaction row ("Horsepower x manual") and of
  # its header: the multiplication sign, spaced. No hole.
  label_interaction_sep = " \u00D7 ",
  # Two holes: the header (or the row label) and the reference level. A
  # `%` inside either is safe: both arrive as sprintf arguments.
  label_ref_annotation = "%s [ref: %s]",
  label_vs_annotation = "%s [vs %s]",
  # The default `reference_label` of `table_regression()`, the suffix of
  # the reference row in `reference_style = "row"`.
  label_ref = "(ref.)",
  # The footer line of `reference_style = "footer"`: the hole receives
  # the "factor = level" pairs, joined by the separator below.
  note_reference_categories = "Reference categories: %s.",
  note_reference_categories_sep = "; ",
  # A reference the models of the table do not share: the level, then the
  # models it is the reference of ("Men (Model 1)"), the items joined by
  # `note_list_sep_comma`.
  note_reference_categories_item = "%s (%s)",
  # The base category of a multinomial outcome, and the base alternative
  # of a conditional logit. One hole: the level, DATA.
  note_reference_outcome = "Reference outcome: %s.",
  note_reference_alternative = "Reference alternative: %s.",
  # The legend of the polynomial-contrast rows of an ordered factor. Two
  # holes: the quoted variable names (joined), then the legend pairs
  # ("<suffix> = <degree>", joined), each degree one of the keys below.
  note_poly_trends_singular = "Ordered factor %s: polynomial trends (%s).",
  note_poly_trends_plural = "Ordered factors %s: polynomial trends (%s).",
  # A factor under a sum-to-zero coding (`contr.sum()`). Three holes: the
  # name of the factor, or of several (joined), the kind of mean, then the
  # level without a coefficient, or one per factor ("c (g), z (h)", each a
  # `note_reference_categories_item`).
  note_sum_coding_one = "%s: each coefficient compares its level with the %s of the levels (sum-to-zero coding). The level %s has no coefficient.",
  note_sum_coding_many = "%s: each coefficient compares its level with the %s of the levels of its factor (sum-to-zero coding). Levels without a coefficient: %s.",
  # The kind of mean, that of the coefficients or that of the exponentiated
  # ones.
  note_sum_coding_mean = "mean",
  note_sum_coding_geometric_mean = "geometric mean",
  # The level the AME of such a factor are against: the header of the
  # columns ("AME", "dRMST and dRisk"), the factor or factors, the levels.
  note_sum_coding_reference = "%s of %s: against %s.",
  # A factor under another coding of contrasts, `contr.helmert()` or a matrix
  # of the user: the name of the factor, or of several (joined), then that of
  # the coding when it has one, code, as the fit keeps it.
  note_contrasts_one = "%s: each coefficient is a contrast of the coding set on this factor.",
  note_contrasts_one_named = "%s: each coefficient is a contrast of the coding set on this factor (%s).",
  note_contrasts_many = "%s: each coefficient is a contrast of the coding set on its factor.",
  note_contrasts_many_named = "%s: each coefficient is a contrast of the coding set on its factor (%s).",
  note_poly_degree_linear = "linear",
  note_poly_degree_quadratic = "quadratic",
  note_poly_degree_cubic = "cubic",
  note_poly_degree_quartic = "quartic",
  note_poly_degree_quintic = "quintic",
  note_poly_degree_sextic = "sextic",
  note_poly_degree_generic = "degree-%d",
  # The two cells of the fixed-effects disclosure block (the etable /
  # esttab standard). Only the CAPTION is here: the token the two bodies
  # exchange is `.REG_FE_YES` / `.REG_FE_NO`, frozen, because the typed
  # body reads it back to encode 1 / 0.
  cell_yes = "Yes",
  cell_no = "No",
  # The fixed-effects disclosure is rendered as a block header (role
  # `factor_header` in the typed body), so its caption goes through
  # `label_block_header` like every other block rather than carrying
  # its own colon -- one typographic rule for one visual role.
  label_block_fixed_effects = "Fixed effects",
  # The row that names the modeled outcome when a multi-outcome
  # table shows one per column.
  row_outcome = "Outcome",
  # One hole: the grouping factor (a fixest absorbed factor, a random
  # effect's group). DATA, never translated.
  fitstat_n_groups = "Groups (%s)",

  # -- table_regression(): subordinate block footers -------------------------
  # Every one of these names its block through a HOLE filled with
  # `label_block_*`, so a translated block header can never leave its
  # own footer quoting the English word.
  note_thresholds_rows_gloss = "%s: latent-scale category cut-points",
  # The same for a cumulative vglm fit that models P(Y >= j).
  note_thresholds_opposite_gloss = "%s: latent-scale category cut-points, with the opposite sign",
  # The same for the thresholds clm() builds from fewer parameters
  # (`threshold = "equidistant"`), some of which are a `spacing`.
  note_thresholds_structured_gloss = "%s: latent-scale category cut-points, or distances that place them",
  # Appended to the gloss above under exponentiate: the cut-points keep
  # the link scale. One hole: one of the three scale labels below.
  note_thresholds_scale_suffix = " (%s, not exponentiated)",
  note_scale_log_odds = "log-odds scale",
  note_scale_log_cumhazard = "log-cumulative-hazard scale",
  note_scale_link = "link scale",
  # Two holes: the block caption, then the rendered cut-point list.
  note_thresholds_compact = "%s: %s.",
  # The parameter an ordinal model estimates for its link. Three holes: the
  # name of the link ("Aranda-Ordaz", "log-gamma"), the estimate and its
  # standard error, which the second does without.
  note_link_parameter_se = "Link: %s, estimated parameter \u03BB\u00A0=\u00A0%s (SE\u00A0=\u00A0%s).",
  note_link_parameter = "Link: %s, estimated parameter \u03BB\u00A0=\u00A0%s.",
  # The sign of the `nominal =` effects of a clm() fit, shown as that of its
  # other coefficients, the reverse of its summary(); then the same for a
  # model that has no other coefficient, and for thresholds built from
  # central points and spacings (`threshold =` other than "flexible").
  note_npo_direction = "Non-proportional effects have the sign of the other coefficients, the opposite of the threshold shifts the model estimates: a positive one makes the higher categories more likely.",
  note_npo_direction_alone = "Non-proportional effects have the opposite sign of the threshold shifts the model estimates: a positive one makes the higher categories more likely.",
  note_npo_direction_structured = "Non-proportional effects have the opposite sign of the effects on the threshold parameters the model estimates: a positive one lowers a threshold or narrows a spacing.",
  # An extended-support beta regression: what its coefficients act on, then
  # its exceedance when the call gave it, which has no row. One hole: the
  # value.
  note_extended_support = "The coefficients act on the location parameter of the latent (uncensored) outcome.",
  note_extended_support_nu = "Exceedance parameter \u03BD fixed at %s.",
  note_scale_effects_gloss = "%s: covariate effects on the log standard deviation of the latent response",
  # Appended to the gloss above under exponentiate, hence the leading
  # space.
  note_scale_effects_not_exp = " (log scale, not exponentiated: their exponential is a ratio of latent SDs, not an odds ratio)",
  # The definitions of the error terms of a selection model. The gloss
  # has two holes: the block caption, then the definitions of the rows
  # shown, joined by "; ". Each definition opens on its symbol; the
  # inverse Mills ratio has a second hole, the product rho sigma it
  # estimates. The two-step sentence has two holes, sigma and rho.
  note_error_terms_gloss = "%s: %s.",
  note_error_sigma_def = "%s, standard deviation of the outcome error",
  note_error_rho_def = "%s, correlation of the selection and outcome errors",
  note_error_lambda_def = "%s, coefficient of the inverse Mills ratio, an estimate of %s",
  note_error_two_step = "In a two-step fit, %s and %s are derived from the estimates and have no standard error.",
  # The same gloss for an mlogit model, whose definitions open on the first
  # letters of its rows ("iv:shore", "sp.boat", "sd.price"). One hole, for
  # the scales and for the covariance of a probit: the reference alternative.
  # `note_aux_held` gives a parameter that has no row, held at a value
  # (`constPar`), and that value.
  note_error_iv_def = "iv, coefficient of the inclusive value (log-sum) of a nest, 1 for independent errors",
  note_error_sp_def = "sp, scale of the errors of an alternative, 1 for %s",
  note_error_sig_def = "sig, change in the scale of the errors for one unit of the variable",
  note_error_probit_def = "elements of the Cholesky factor of the covariance matrix of the errors, in differences from %s",
  note_aux_held = "%s fixed at %s",
  # The random coefficients open on their law, "price (normal)", which says
  # what the B of the coefficient is when it is not its mean. The sentence of
  # exponentiate has one hole: the header of the column, "OR".
  label_random_law_normal = "normal",
  label_random_law_lognormal = "log-normal, parameters of its logarithm",
  label_random_law_censored = "normal censored at 0, parameters before censoring",
  label_random_law_uniform = "uniform, sd: half-range",
  label_random_law_triangular = "triangular, sd: half-range",
  label_random_law_uniform_zero = "uniform from 0 to 2B",
  label_random_law_triangular_zero = "triangular from 0 to 2B",
  note_random_sd_def = "sd, standard deviation, of arbitrary sign",
  note_random_chol_def = "chol, elements of the Cholesky factor of their covariance matrix",
  note_random_exp = "For a random coefficient, the %s column gives the exponential of its mean.",
  # The cases of the outcome equation of a selection model, then all the
  # cases (the n row).
  note_outcome_observed = "Outcome observed for %s of %s.",
  # A selection model with a binary outcome, after the sentence above.
  note_outcome_equation_probit = "Outcome equation: probit.",
  # The smooth terms of a GAM. No hole: the caption already carries
  # "(edf)", which the gloss spells out.
  note_smooth_terms_gloss = "Smooth terms: effective degrees of freedom (edf) and approximate test of each term.",
  # The same, when no smooth term of the table has its test (a robust
  # variance on every GAM).
  note_smooth_terms_gloss_edf = "Smooth terms: effective degrees of freedom (edf).",
  # Under a robust variance the smooth-term rows keep their edf and lose
  # their test, which rests on the model-based covariance.
  note_smooth_terms_robust = "The test of the smooth terms is not computed under a robust variance.",
  # Two holes: the block caption and the estimation method (REML / ML,
  # an identifier). Deliberately NOT `header_companion_qualified`, which
  # carries the same value for an unrelated role -- the console header
  # of an orphaned companion column.
  note_re_method = "%s (%s)",
  # The random-effects footer line, with and without its LR test. The
  # colon and the period are the joiners the line is built from.
  note_re_line = "%s.",
  note_re_line_lrt = "%s: %s.",
  # The LR test of the random part. Four holes: the null model (one of
  # the `note_re_null_*` below, or of the `note_smooths_null_*`), the df,
  # the statistic and the p clause (operator and value) -- DATA.
  note_re_lrt = "LR test vs %s, \u03C7\u0304\u00B2(%d)\u00A0=\u00A0%s, p\u00A0%s",
  # The same test for the smooths of a glmmTMB fit, `s(x)`: what opens the
  # sentence and what the smooths are compared with, the random effects
  # kept. `_none`: a basis without an unpenalized part (cyclic).
  note_smooths = "Smooth terms",
  note_smooths_null_linear = "their linear part alone",
  note_smooths_null_other = "their unpenalized part alone",
  note_smooths_null_none = "the regression without them",
  # The null of the random effects of a fit with smooths, which it keeps.
  # One hole: the null model below.
  note_re_null_with_smooths = "%s with the smooth terms",
  # The null model of that test, named after its family. The families
  # met by default have a key each; any other family passes the engine's
  # own name through `note_re_null_family`. One hole in `_cumulative`:
  # the link when it is a word (logit, probit, cauchit); cloglog and
  # loglog have keys of their own, spelled out as the titles spell them.
  note_re_null_linear = "linear regression",
  note_re_null_logistic = "logistic regression",
  note_re_null_poisson = "Poisson regression",
  note_re_null_binomial = "binomial regression",
  note_re_null_cloglog = "complementary log-log regression",
  note_re_null_log_binomial = "log-binomial regression",
  # A gaussian family with a link other than identity (the identity link
  # takes `note_re_null_linear`).
  note_re_null_gaussian = "Gaussian regression",
  note_re_null_inverse_gaussian = "inverse-Gaussian regression",
  # The glmmTMB families named as the title names them (NB1: variance
  # linear in the mean; NB2, the standard form, unmarked).
  note_re_null_nb = "negative-binomial regression",
  note_re_null_nb1 = "negative-binomial (NB1) regression",
  note_re_null_beta = "beta regression",
  note_re_null_tweedie = "Tweedie regression",
  note_re_null_gamma = "gamma regression",
  note_re_null_nb12 = "negative-binomial (NB1-NB2) regression",
  note_re_null_beta_binomial = "beta-binomial regression",
  note_re_null_ordered_beta = "ordered beta regression",
  note_re_null_compois = "Conway-Maxwell-Poisson regression",
  note_re_null_combinomial = "Conway-Maxwell-binomial regression",
  note_re_null_genpois = "generalized Poisson regression",
  note_re_null_bell = "Bell regression",
  note_re_null_lognormal = "log-normal regression",
  note_re_null_student_t = "Student-t regression",
  note_re_null_skewnormal = "skew-normal regression",
  note_re_null_truncated_poisson = "zero-truncated Poisson regression",
  note_re_null_truncated_nb = "zero-truncated negative-binomial regression",
  note_re_null_truncated_nb1 = "zero-truncated negative-binomial (NB1) regression",
  note_re_null_truncated_compois = "zero-truncated Conway-Maxwell-Poisson regression",
  note_re_null_truncated_genpois = "zero-truncated generalized Poisson regression",
  # One hole: the theta of the family, formatted as the statistic of the
  # line (two decimals, the decimal mark of the table).
  note_re_null_negative_binomial = "negative-binomial regression (\u03B8\u00A0=\u00A0%s)",
  note_re_null_cumulative = "cumulative %s regression",
  note_re_null_cumulative_cloglog = "cumulative complementary log-log regression",
  note_re_null_cumulative_loglog = "cumulative log-log regression",
  note_re_null_family = "%s regression",
  # The null of a two-part glmmTMB fit keeps its zero part, so it is named
  # as the title names that model. One hole: the family, filled in the
  # table language as the titles write it (`.title_family_word()`:
  # "Poisson", "negative-binomial").
  note_re_null_hurdle = "%s hurdle regression",
  note_re_null_zero_inflated = "zero-inflated %s regression",
  # The test behind the p column of the variance-component rows, under
  # `re_test = "lrt"` / `"rlrt"`.
  note_re_test_lrt = "Random-effect p-values: LR test vs the reduced random structure, chi-bar-squared reference.",
  note_re_test_smooth = "Smooth-term p-values: LR test vs the unpenalized part of the term, chi-bar-squared reference.",
  note_re_test_rlrt = "Random-effect p-value: exact restricted LRT (simulated null distribution).",
  # `re_ci = "profile"`: what the interval cells of those rows are.
  note_re_profile_ci = "Random-effect variance components: profile likelihood CIs; no SE (asymmetric intervals).",
  # Appended to it when a REML lmer is profiled: lme4 profiles the ML
  # deviance whatever the fitting criterion.
  note_re_profile_reml = "For a REML fit, the profile is that of the ML criterion.",
  note_re_apvar_not_pd = "SE and CI of the random-effect variance components unavailable: the approximate covariance matrix of the variance parameters is not positive definite.",
  # A glmer fit whose object holds no Hessian.
  note_glmer_no_hessian = "Std. errors of the coefficients take the random-effect variances as known (no Hessian matrix in the fit).",
  # The same cells of an lmer / glmer fit, by reason (see
  # .merMod_re_sdcor_vcov).
  note_re_se_unavailable_dispersion = "SE and CI of the random-effect variance components unavailable: the model has an estimated dispersion parameter.",
  note_re_se_unavailable_hessian = "SE and CI of the random-effect variance components unavailable: the Hessian of the deviance is not positive definite.",
  note_re_se_unavailable_structure = "SE and CI of the random-effect variance components unavailable: they are not computed for this covariance structure.",
  # A random-effects panel model (plm): the components are estimated by
  # the method of moments the note names.
  note_re_se_unavailable_moments = "SE and CI of the random-effect variance components unavailable: they are method-of-moments estimates.",
  # A model fitted on imputed data sets.
  note_re_se_unavailable_imputed = "SE and CI of the random-effect variance components unavailable: they are averages over the imputed data sets.",
  # A panel model (plm): the regressors its transformation removes (one
  # hole for the index they do not vary within, one for the names), and
  # the first differences of a panel with gaps in time (one hole: the
  # individual index).
  note_plm_omitted = "Coefficients not estimated (no variation within %s): %s.",
  note_plm_fd_gaps = "First differences taken between successive observed periods: the panel has gaps in time within %s.",
  # The covariance of a random-effect block that has a structure, a sentence
  # per block. Holes: the grouping factor and the variables of the block, as
  # its rows show them, and the structure (`note_cov_structure_*`).
  note_re_covariance = "Random-effect covariance (%s): %s.",
  # A mixed fit on the boundary of its parameter space. The limit of a
  # correlation is 1 or -1, but for a compound-symmetry block of n effects,
  # whose correlation is at least -1 / (n - 1).
  note_singular_mixed = "Singular fit: the random-effect structure is at or near the boundary of the parameter space (a variance of 0, or a correlation at its limit); the Wald SE and CI of the variance components are omitted.",
  # The same fact in a table of fit statistics, which shows no variance
  # component (`show_columns = "none"`).
  note_singular_mixed_fit = "Singular fit: the random-effect structure is at or near the boundary of the parameter space (a variance of 0, or a correlation at its limit).",
  # An rms fit estimated by penalized maximum likelihood (`penalty =`).
  # One hole: the penalty, one number when every kind of term has the
  # same, else the parts below joined by the list separator ("simple
  # 1, nonlinear 4"). One hole in each part: the number.
  note_penalized = "Penalized estimates (penalty: %s).",
  # Follows note_penalized when a likelihood row of a penalized fit is
  # shown (log-likelihood, deviance, AIC, AICc, BIC, McFadden's R2).
  note_penalized_fit_stats = "Fit statistics of the penalized model: log-likelihood without the penalty term, effective degrees of freedom.",
  note_penalty_simple = "simple %s",
  note_penalty_nonlinear = "nonlinear %s",
  note_penalty_interaction = "interaction %s",
  note_penalty_nonlinear_interaction = "nonlinear interaction %s",
  # `nested = TRUE` over an lme4 hierarchy fitted by REML: anova.merMod
  # refits by ML before it compares, so the change rows and the per-model
  # criteria rows are two different criteria. No hole: the sentence names
  # both sides of a disagreement the reader can otherwise only discover
  # by subtracting the displayed rows by hand. It says "the displayed
  # REML criteria" rather than naming AIC, because BIC is displayed and
  # equally affected; and it claims no reason beyond the refit, because
  # the same gap appears on a pair whose fixed effects never changed.
  note_nested_ml_refit = "Change statistics are computed from maximum-likelihood refits and need not match differences of the displayed REML criteria.",
  # A nested table of three models or more: each change row compares a
  # model with the one before it, not with the largest model.
  note_nested_pairwise = "Each change statistic compares a model with the previous one.",
  # A nested comparison of models fitted on imputed data.
  note_nested_pooled = "Change test: D1 Wald test of the added coefficients over the imputed data sets.",
  # A nested comparison with a GAM: mgcv's anova.gam() calls its p-values
  # approximate, and the df of the change are a difference of effective
  # degrees of freedom, not an integer.
  note_nested_gam = "Change test of an additive model: approximate, on the difference in effective degrees of freedom.",
  # Component-block glosses. One hole: the block caption. The
  # zero-inflation gloss is shared by glmmTMB and pscl - one component,
  # one sentence.
  note_component_gloss_zero_inflation = "%s component: log-odds of a structural (excess) zero.",
  note_component_gloss_dispersion = "%s component: log scale.",
  # The precision sub-model of a beta regression, on the scale of its
  # precision link. Two holes: the block caption, then one of the
  # `note_component_scale_*` words below.
  note_component_gloss_precision = "%s component: %s scale.",
  note_component_scale_log = "log",
  note_component_scale_identity = "identity",
  note_component_scale_sqrt = "square-root",
  note_component_gloss_hurdle_binomial = "%s component: log-odds of a nonzero count.",
  # glmmTMB hurdle (zero-truncated family + zi formula): its zi part
  # models Pr(y = 0), the opposite event of pscl's zero hurdle.
  note_component_gloss_hurdle_zero = "%s component: log-odds of a zero count.",
  # The same for a glmmTMB hurdle on a continuous family (ziGamma,
  # lognormal or beta_family + zi formula): its zero is a value, not a
  # count.
  note_component_gloss_hurdle_zero_continuous = "%s component: log-odds of a zero.",
  # Two holes: the block caption, then the censoring distribution, one of
  # the `note_component_dist_*` words below.
  note_component_gloss_hurdle_censored = "%s component: right-censored %s on the log scale.",
  note_component_dist_poisson = "Poisson",
  note_component_dist_negbin = "negative binomial",
  note_component_dist_geometric = "geometric",
  # "Log-odds" holds for the logit link only: a pscl fit whose zero part
  # has another link (probit, cloglog, cauchit, log) takes these
  # instead. Two holes: the block caption, then the link as pscl stores
  # it (an identifier).
  note_component_gloss_zero_inflation_link = "%s component: probability of a structural (excess) zero on the %s scale.",
  note_component_gloss_hurdle_binomial_link = "%s component: probability of a nonzero count on the %s scale.",
  # The scale of a component block under exponentiate, appended to its
  # gloss after a space.
  note_component_exp_or = "Coefficients exponentiated and displayed as odds ratios.",
  note_component_not_exp = "The component rows stay on the link scale (not exponentiated).",
  # One hole: the undefined-cell glyph the note is pointing at.
  note_rank_deficient = "Rank-deficient model: dropped coefficient(s) shown as %s.",
  # A multinom or a gam, which drops none.
  note_rank_kept = "Rank-deficient model: the estimates of collinear predictors are one solution among others.",
  # The fitting engine reports that its optimizer did not converge. One
  # hole: the engine's own diagnosis (its return message, the
  # non-positive-definite Hessian, or both), which is DATA. The note
  # states what the printed numbers are, because the estimates are still
  # shown -- they are what the object holds.
  note_nonconvergence = "Model convergence problem: %s. The estimates are the values the optimizer stopped at, not a converged fit.",
  # The two diagnoses spicy words itself, which fill the hole above
  # beside (or instead of) the engine's own message. The Hessian one is
  # a plain verdict; the code one takes the optimizer's return code,
  # which is DATA. The engine's message is data too and never comes
  # through here -- it passes verbatim.
  note_nonconvergence_hessian = "non-positive-definite Hessian matrix",
  note_nonconvergence_code = "optimizer returned code %s",
  # The verdicts the other classes keep (R/regression_convergence.R): an
  # iteration limit, a gradient that is not zero where the search
  # stopped, or a plain flag that says the algorithm did not converge.
  note_nonconvergence_iterations = "iteration limit reached",
  # The budget of function evaluations of the optimizer is spent (PORT
  # code 9 of nlminb()), which is not the iteration limit.
  note_nonconvergence_evaluations = "function evaluation limit reached",
  note_nonconvergence_gradient = "non-zero gradient at the stopping point",
  # The same where the distance to the maximum is computed: the hole is that
  # distance, in percent.
  note_nonconvergence_distance = "non-zero gradient at the stopping point, up to %s%% of a standard error from the maximum",
  note_nonconvergence_flag = "fitting algorithm did not converge",
  # The joiner of those diagnoses inside the hole.
  note_nonconvergence_sep = "; ",
  # Added after the note of a non-converged fit whose table shows a fit
  # statistic other than a count: the statistics are kept and computed at
  # the same stopping point as the estimates.
  note_nonconvergence_fit_stats = "The fit statistics are computed at that stopping point too.",
  # Why the ICC row is missing from a mixed-effects table. No hole: the
  # sentence states a property of the model the reader wrote. The row
  # stays absent -- there is no single number it could hold.
  note_icc_multi_group = "ICC is not reported: several grouping factors define several ICCs.",
  # The GEE working correlation. The first hole is the name of the
  # structure (`note_gee_structure_*`); then the estimated alpha, or the
  # count of correlation parameters.
  note_gee_corstr_alpha = "GEE working correlation: %s (alpha\u00A0=\u00A0%s).",
  note_gee_corstr_params = "GEE working correlation: %s (%d correlation parameters).",
  note_gee_corstr_plain = "GEE working correlation: %s.",
  # The name of each of geepack's `corstr` values. The value stays an
  # identifier of the fit, and English prints it as geepack spells it;
  # another language names the structure in its own words.
  note_gee_structure_independence = "independence",
  note_gee_structure_exchangeable = "exchangeable",
  note_gee_structure_ar1 = "ar1",
  note_gee_structure_unstructured = "unstructured",
  note_gee_structure_fixed = "fixed",
  note_gee_structure_userdefined = "userdefined",
  # The within-subject covariance of an mmrm fit, model-defining like the
  # working correlation of a GEE. Holes: the subject variable, the
  # structure (`note_cov_structure_*`), its parameter count
  # (`note_cov_params`), the estimation (REML or ML, identifiers), and in
  # `_grouped` the variable whose levels each have their own covariance.
  note_mmrm_cov = "Within-subject covariance (%s): %s, %s, %s.",
  note_mmrm_cov_grouped = "Within-subject covariance (%s): %s, %s, %s, separate for each level of %s.",
  note_cov_params = "%d parameters",
  note_cov_param_one = "1 parameter",
  # The covariance or correlation structures, in words: those of mmrm by
  # its codes (an unstructured matrix takes `note_gee_structure_unstructured`),
  # and the correlation classes of nlme::gls() mapped onto them, plus the
  # five nlme has alone. A word qualifies "covariance" or "correlation".
  note_cov_structure_toep = "Toeplitz",
  note_cov_structure_toeph = "heterogeneous Toeplitz",
  note_cov_structure_ar1 = "first-order autoregressive",
  note_cov_structure_ar1h = "heterogeneous first-order autoregressive",
  note_cov_structure_ad = "ante-dependence",
  note_cov_structure_adh = "heterogeneous ante-dependence",
  note_cov_structure_cs = "compound symmetry",
  note_cov_structure_csh = "heterogeneous compound symmetry",
  note_cov_structure_sp_exp = "spatial exponential",
  note_cov_structure_sp_gau = "spatial Gaussian",
  note_cov_structure_car1 = "continuous-time first-order autoregressive",
  note_cov_structure_arma = "autoregressive moving-average",
  note_cov_structure_lin = "spatial linear",
  note_cov_structure_ratio = "spatial rational quadratic",
  note_cov_structure_spher = "spatial spherical",
  # Those of the random effects of glmmTMB and lme4 alone. `rr`: one hole,
  # the rank. A given matrix is multiplied by a common variance that is
  # estimated (`propto`), or by a factor when its diagonal varies
  # (`scaled`), or taken as it is (`equalto`).
  note_cov_structure_diag = "heterogeneous diagonal",
  note_cov_structure_homdiag = "homogeneous diagonal",
  note_cov_structure_matern = "spatial Mat\u00E9rn, correlation proportional to (d/r)^\u03BD K_\u03BD(d/r) (d distance, r range, \u03BD smoothness)",
  note_cov_structure_rr = "reduced-rank (rank %d)",
  note_cov_structure_propto = "proportional to a given matrix",
  note_cov_structure_scaled = "a given matrix multiplied by \u03C3\u00B2",
  note_cov_structure_equalto = "equal to a given matrix (not estimated)",
  # The correlation of a structure that has a range (one hole, its name).
  note_cov_corr_exp = "%s, correlation exp(\u2212distance/range)",
  note_cov_corr_gau = "%s, correlation exp(\u2212(distance/range)\u00B2)",
  # The estimator of a robust fit (lmrob, glmrob Mqle, rlm): one sentence,
  # its parts joined by ", ": the psi function (one hole, its name from
  # `psi_name_*`), the Gaussian efficiency and the breakdown point (one
  # hole each, a percentage), the tuning constant, and the weights a
  # glmrob fit also gives in the space of the covariates.
  note_robust_estimator = "Estimator: %s.",
  # A vglm fit. The family, then the name of the one linear predictor.
  note_vglm_predictors = "Family: %s. The rows are grouped by linear predictor.",
  note_vglm_predictor = "Family: %s. Linear predictor: %s.",
  note_vglm_not_exp = "The coefficients of %s stay on the scale of their linear predictor.",
  note_vglm_intercepts_gloss = "%s: the intercepts, one per pair of adjacent categories",
  # The scale, then the probability of an ordinal model.
  note_vglm_ordinal_up = "A positive coefficient raises the %s of %s, which makes the higher categories more likely.",
  note_vglm_ordinal_down = "A positive coefficient raises the %s of %s, which makes the lower categories more likely.",
  note_vglm_scale_logit = "logit",
  note_vglm_scale_probit = "probit",
  note_vglm_scale_cloglog = "complementary log-log",
  note_vglm_scale_cauchit = "cauchit",
  note_vglm_scale_log = "log",
  note_robust_psi = "%s psi",
  note_robust_efficiency = "%s efficiency",
  note_robust_breakdown = "%s breakdown point",
  note_robust_tuning = "tuning constant %s",
  note_robust_x_weights = "observations also weighted in the covariate space",
  psi_name_bisquare = "bisquare",
  psi_name_lqq = "LQQ",
  psi_name_optimal = "optimal",
  psi_name_hampel = "Hampel",
  psi_name_ggw = "GGW",
  psi_name_welsh = "Welsh",
  psi_name_huber = "Huber",
  # The survival footer: the Cox concordance, the parametric
  # distribution (one hole: its display name) and the survreg scale,
  # joined by the separator.
  note_survival_concordance_se = "Concordance C\u00A0=\u00A0%s (SE\u00A0=\u00A0%s)",
  note_survival_concordance = "Concordance C\u00A0=\u00A0%s",
  note_survival_distribution = "Distribution: %s",
  note_survival_scale = "scale\u00A0=\u00A0%s",
  note_survival_sep = "; ",
  # The prior weights and the offset of a model, each as the call wrote
  # it (one hole: the expression, `w`, `1/v`, `log(t)`; two offsets are
  # joined by " + ").
  note_reg_weights = "Weights: %s.",
  note_reg_offset = "Offset: %s.",
  # The same, saying where the offset enters: the linear predictors of a
  # model that has several, the scale of an ordinal model, a component of
  # the model by the header of its rows (holes: the expression, one of the
  # phrases below).
  note_reg_offset_in = "Offset: %s, in %s.",
  note_offset_predictor = "the linear predictor %s",
  note_offset_predictors = "the linear predictors %s",
  note_offset_scale = "the log standard deviation of the latent response",
  note_offset_component = "the %s component",
  # The row of a parameter whose linear predictor receives the offset (one
  # hole: the labels of the rows).
  note_offset_parameter = "The value of %s is for an offset of 0.",
  # The same, when the call holds the values rather than an expression
  # (a fit built by do.call() or rlang::inject()).
  note_reg_weights_unnamed = "Weighted fit.",
  note_reg_offset_unnamed = "Fit with an offset.",
  note_reg_offset_unnamed_in = "Fit with an offset in %s.",
  # A weighted discrete-choice logit: its weights rescaled to a mean of 1,
  # and, when they vary, standard errors from an unweighted information.
  note_choice_weights_rescaled = "The weights are rescaled to a mean of 1.",
  note_choice_weights_unweighted_info = "The standard errors use the unweighted Fisher information and are approximate.",

  # -- table_regression(): title and type-footer templates -------------------
  # Decision 42. The %s holes are the family prefix and, where present,
  # the outcome label -- both DATA. The prefix itself is engine prose
  # (extras$title_prefix); under a non-English language it goes through
  # the language file's title-prefix bridge, and a prefix with no bridge
  # entry keeps the WHOLE English title: coherent or nothing, never a
  # half-translated head. The bridge is deleted wholesale when the
  # col_name/display_label refactor (251-C, v1.0 horizon) makes the
  # prefix a registry key of its own; these templates are permanent.
  title_regression_fallback = "Regression",
  title_regression_single = "%s: %s",
  title_regression_hierarchical = "Hierarchical %s: %s",
  title_regression_comparison_dv = "%s comparison: %s",
  title_regression_comparison = "%s comparison",
  # The default titles of `table_regression_uv()`, with and without the
  # multivariable model. Two holes: the family prefix (lowercase in
  # English, through the same bridge), then the outcome label.
  title_uv_multivariable = "Univariable and multivariable %s: %s",
  title_uv_screen = "Univariable %s screen: %s",
  # The same two titles for a Cox model, whose title carries a qualifier
  # of its own ("proportional hazards") that a language may place after
  # "univariable". One hole: the outcome label.
  title_uv_multivariable_cox = "Univariable and multivariable Cox proportional hazards regression: %s",
  title_uv_screen_cox = "Univariable Cox proportional hazards regression screen: %s",
  # The sample disclosure of that table: the common complete-case count,
  # or the range of the per-predictor N.
  note_uv_common_complete_cases = "All models fit on the %d common complete cases.",
  note_uv_varying_n = "Each univariable model is fit on its own complete cases; n varies by predictor (%s).",
  # The default title of `table_regression_outcomes()`. One hole: the
  # exposure label.
  title_outcomes = "Regression of each outcome on %s",
  # The same, when every outcome has the same model. Two holes: the
  # model, as the title of one such model names it ("Linear
  # regression"), and the exposure label.
  title_outcomes_model = "%s of each outcome on %s",
  # The design sentences of that table: the models are separate, and
  # (one hole, the covariates joined by `.join_and()`) what each is
  # adjusted for. Then the range of the per-outcome N.
  note_outcomes_separate = "One model per outcome, fitted separately.",
  note_outcomes_adjusted_for = "Adjusted for %s.",
  note_outcomes_varying_n = "Each model is fit on its own complete cases; n varies by outcome (%s).",
  # The same table from models the user fitted: a model without
  # covariates beside adjusted ones, and the range of the N, the models
  # fitted on data of their own.
  note_outcomes_unadjusted = "Unadjusted.",
  note_outcomes_adjusted_stratified = "Adjusted for %s; stratified by %s.",
  note_outcomes_stratified = "Stratified by %s.",
  note_outcomes_random_effects = "Random effects: %s.",
  note_outcomes_fitted_varying_n = "Each model is fit on its own sample; n varies by outcome (%s).",
  # The type footer's same-family plural ("Linear regression models.").
  # French inverts the construction, so the whole sentence is the unit.
  note_type_models = "%s models.",
  # The joiner of the per-model lines of a mixed-family type footer
  # ("Model 1: linear regression; Model 2: ..."), read in the language of
  # the table when every type has a translation, and with the language
  # bypassed otherwise, like its line template (decision 42).
  note_type_models_sep = "; ",

  # -- table_regression(): the absolute survival estimands -------------------
  # The footnote of the RMST-difference and risk-difference columns.
  # One hole each: the horizon and the landmark, on the outcome's own
  # time scale. DATA.
  note_estimand_rmst = "dRMST\u00A0=\u00A0difference in restricted mean survival time over [0, %s]",
  note_estimand_risk_diff = "dRisk\u00A0=\u00A0difference in cumulative incidence at %s",
  # The joiner of those two glosses when both columns are shown.
  note_estimand_sep = "; ",
  # The method clause, in two whole sentences rather than one sentence
  # with a translatable hole: a stratified fit standardizes within each
  # subject's own stratum baseline, and an inflected language may need
  # to say so somewhere other than where English parenthesizes it. One
  # hole in each: the replicate count. DATA.
  note_estimand_method = "; adjusted by g-computation from the fitted model, SEs by nonparametric bootstrap (%s replicates).",
  note_estimand_method_stratified = "; adjusted by g-computation from the fitted model (within-stratum baselines), SEs by nonparametric bootstrap (%s replicates).",
  # The same two for a survey design. One hole: the replication scheme as
  # survey names it and the replicate count ("JKn, 40"). DATA.
  note_estimand_method_design = "; adjusted by g-computation from the fitted model, SEs from replicate weights of the survey design (%s replicates).",
  note_estimand_method_design_stratified = "; adjusted by g-computation from the fitted model (within-stratum baselines), SEs from replicate weights of the survey design (%s replicates).",
  # The separator of a range of numbers, closed up: the en dash Chicago
  # sets ("280\u2013300"). `.fmt_range()` composes the range, and the
  # templates that carry one (`note_uv_varying_n`,
  # `note_vcov_bootstrap_reps_range`, ...) receive it whole, in one hole.
  punct_range_dash = "\u2013",
  # In place of the en dash between the bounds of an interval when one is
  # negative (`spicy_style("lancet")`).
  ci_sep_word = " to ",
  # Appended to the sentence above, hence the leading spaces. The first is
  # the counterpart of `note_ame_transform`; the hole of the second takes
  # the terms that got no estimand row.
  note_estimand_transform = " Difference for a transformed predictor: per one-unit increase of the variable itself.",
  note_estimand_skipped_terms = " No difference for %s: the effect of one more unit of the variable is not defined.",

  # -- the abbreviations of a table note ------------------------------------
  # The ADR of 2026-10-20 (dev/decisions/2026-10-20-note-abbreviations.md).
  # One expansion per CONCEPT of `.abbrev_registry()` (R/table_helpers.R),
  # never per displayed string: the symbol a definition names is the very
  # key the header displays, so a translated header can never leave the
  # note defining the English one. Lowercase but for a proper name (AMA
  # Manual of Style, 11th ed., section 13.0). Where APA's Table 6.5 words a
  # symbol, the expansion follows it. Each one identifies the quantity by
  # its standard name, in one expression, the author included when the
  # name carries one, and never explains what it measures or how to read
  # it: that belongs to the text (the principle of 2026-10-24 in the ADR).
  abbrev_mean = "mean",
  abbrev_sd = "standard deviation",
  abbrev_se = "standard error",
  abbrev_median = "median",
  abbrev_iqr = "interquartile range",
  abbrev_q1 = "first quartile",
  abbrev_q3 = "third quartile",
  abbrev_min = "minimum",
  abbrev_max = "maximum",
  abbrev_ci = "confidence interval",
  # The interval of `table_continuous()`, which is that of the mean: the
  # interval of the median, beside it, has a sentence of its own.
  abbrev_ci_mean = "confidence interval of the mean",
  abbrev_cri = "credible interval",
  abbrev_hdi = "highest-density interval",
  abbrev_ll = "lower limit",
  abbrev_ul = "upper limit",
  abbrev_b = "unstandardized regression coefficient",
  abbrev_beta = "standardized coefficient",
  abbrev_or = "odds ratio",
  abbrev_irr = "incidence rate ratio",
  abbrev_hr = "hazard ratio",
  abbrev_rr = "risk ratio",
  abbrev_mr = "mean ratio",
  abbrev_tr = "time ratio",
  abbrev_exp_b = "exponentiated coefficient",
  # The Delta prefix of a nested-comparison row ("DeltaAIC"): a change.
  # The Delta over the difference of `table_continuous_lm()` has no
  # entry: the sentence that gives the order of its subtraction defines
  # it (`note_lm_delta`).
  abbrev_change = "change",
  abbrev_r2 = "coefficient of determination",
  # A pseudo-R2 (McFadden, Nagelkerke, Tjur, Bayes) is no coefficient of
  # determination; its row label keeps the author's name.
  abbrev_pseudo_r2 = "pseudo coefficient of determination",
  abbrev_adj_r2 = "adjusted coefficient of determination",
  abbrev_d = "Cohen's d",
  abbrev_g = "Hedges's g",
  # The association measures of `table_categorical()`, in the sentence case
  # of a definition: the `stat_*` names are headers and row labels, in
  # title case, and `stat_phi` ("Phi") names the letter. The phi
  # coefficient as APA's Table 6.5 words it. V is expanded by
  # `stat_cramer_v`, the same in both cases.
  abbrev_phi = "phi coefficient",
  abbrev_tau_b = "Kendall's tau-b",
  abbrev_gamma = "Goodman-Kruskal gamma",
  abbrev_f2 = "Cohen's f\u00B2",
  abbrev_eta2 = "eta squared",
  abbrev_omega2 = "omega squared",
  abbrev_es = "effect size",
  abbrev_smd = "standardized mean difference",
  abbrev_ame = "average marginal effect",
  abbrev_rhat = "potential scale reduction factor",
  abbrev_ess = "effective sample size",
  abbrev_deff = "design effect",
  # The fit-statistic rows of a regression table, and its random-effect
  # rows (the standard deviation, the variance and the correlation of a
  # random effect, the residual standard deviation).
  abbrev_aic = "Akaike information criterion",
  abbrev_aicc = "Akaike information criterion corrected for small samples",
  abbrev_bic = "Bayesian information criterion",
  abbrev_icc = "intraclass correlation coefficient",
  abbrev_rmse = "root-mean-square error",
  abbrev_qic = "quasi-likelihood under the independence model criterion",
  abbrev_qicu = "quasi-likelihood under the independence model criterion, penalized by the number of parameters",
  abbrev_elpd = "expected log pointwise predictive density",
  abbrev_loo = "leave-one-out cross-validation",
  abbrev_looic = "leave-one-out information criterion",
  abbrev_waic = "widely applicable information criterion",
  abbrev_sigma = "standard deviation",
  abbrev_sigma2 = "variance",
  abbrev_rho = "correlation",
  abbrev_sigma_hat = "residual standard deviation",
  # The headers "ESS (bulk)" and "ESS (tail)" share one symbol, and the
  # row "ELPD (LOO)" shows two abbreviations.
  note_abbrev_symbol_ess = "ESS",
  note_abbrev_symbol_elpd = "ELPD",
  note_abbrev_symbol_loo = "LOO",
  # The disambiguations (decision 3 of the ADR): the symbol alone is
  # ambiguous, so `abbreviations = "none"` keeps them too. Like any
  # definition, they name the quantity and never explain it. Two holes in
  # `_iqr_width`: the headers of Q3 and Q1, in the order the subtraction
  # reads. One hole in `_beta_method`: one of the `note_beta_*` glosses,
  # each led by its `standardized` token (an identifier). The chi-squared
  # of a mixed model is a Wald test, that of a glm a likelihood-ratio test.
  # The partial F of an lm or of a glm whose dispersion is estimated is
  # defined bare: its cell carries both of its df, "3.45 (2, 28)".
  abbrev_iqr_width = "interquartile range (%s \u2212 %s)",
  abbrev_beta_method = "standardized coefficient (%s)",
  abbrev_f2_partial = "Cohen's partial f\u00B2",
  abbrev_eta2_partial = "partial eta squared",
  abbrev_omega2_partial = "partial omega squared",
  abbrev_chi2_lrt = "partial likelihood-ratio chi-squared",
  abbrev_chi2_wald = "partial Wald chi-squared",
  abbrev_chi2_plrt = "partial penalized likelihood-ratio chi-squared",
  abbrev_chi2_lr_plrt = "penalized likelihood-ratio chi-squared, 1 df",
  abbrev_chi2_lr_lrt = "likelihood-ratio chi-squared, 1 df",
  abbrev_f_partial = "partial F statistic",
  # The partial F under a robust variance: the Wald F of that variance.
  abbrev_f_partial_wald = "partial Wald F statistic",
  # D1 of Li, Raghunathan & Rubin (1991), for a model fitted on imputed
  # data.
  abbrev_f_partial_d1 = "partial F statistic, D1 Wald test over the imputed data sets",
  # The partial F of an lm or a glm with estimated dispersion under a
  # clubSandwich matrix (HTZ test).
  abbrev_f_partial_htz = "partial F statistic, approximate Hotelling's T\u00B2 test with cluster-robust df",
  # The partial F of an lmer fit under `vcov = "kenward-roger"`.
  abbrev_f_partial_kr = "partial F statistic, Kenward-Roger test",
  # A partial statistic and the hypothesis of its test, `partial_type` of
  # table_regression(): "partial eta squared (Type II)".
  abbrev_partial_type = "%s (Type %s)",
  # The definition of a renamed `partial_p` column: the test it is the
  # p-value of (a term above, "partial F statistic") and the type of its
  # hypothesis. One template, not `abbrev_partial_type` nested in a
  # hole: the French parenthesis cannot hold a second one (APA 7,
  # 6.8-6.9), so its type goes in brackets, "valeur p (statistique F
  # partielle [type II])".
  abbrev_p_of_test = "p-value of the %s (Type %s)",
  # Between the statistics of that definition when one column mixes two
  # tests: "p-value of the partial F statistic or partial Wald chi-squared
  # (Type II)".
  note_list_or = " or ",
  # A symbol defined for some models of the table only, when the models
  # run different tests: "F (Model 2, Model 3)".
  abbrev_symbol_models = "%s (%s)",
  abbrev_ame_category = "average marginal effect on a response-category probability",
  abbrev_pd = "probability of direction",
  abbrev_fmi = "fraction of missing information",
  abbrev_vif = "variance inflation factor",
  abbrev_mcse = "Monte Carlo standard error of the posterior median",
  abbrev_se_design = "design-based standard error of the mean",
  # The form of a definition under each rule (decision 2). APA: "X = term"
  # pairs joined by `note_abbrev_sep`, closed by a period (Publication
  # Manual 7, section 7.14). JAMA: "X, term" pairs on a line of their own,
  # opened by the lead-in, "Abbreviation:" for one (AMA Manual of Style 11,
  # section 4.1.4.10). The Lancet: one "X=term." sentence each, as its
  # published tables write them. Two holes each: the symbol, the term.
  note_abbrev_pair = "%s\u00A0=\u00A0%s",
  note_abbrev_pair_jama = "%s, %s",
  note_abbrev_pair_lancet = "%s=%s.",
  # One hole: the pairs, joined.
  note_abbrev_lead_one = "Abbreviation: %s.",
  note_abbrev_lead_many = "Abbreviations: %s.",
  note_beta_refit = "\"refit\": outcome and numeric predictors z-scored, factor dummies on 0/1",
  note_beta_refit_x = "\"refit\": numeric predictors z-scored, outcome not standardized, factor dummies on 0/1",
  note_beta_posthoc = "\"posthoc\": B \u00D7 SD(X)/SD(Y) for numeric predictors, B/SD(Y) for factor dummies",
  note_beta_posthoc_x = "\"posthoc\": B \u00D7 SD(X) for numeric predictors, B for factor dummies, outcome not standardized",
  note_beta_basic = "\"basic\": every design column scaled by its SD, dummies included",
  note_beta_basic_x = "\"basic\": every design column scaled by its SD, dummies included, outcome not standardized",
  note_beta_smart = "\"smart\": numeric predictors \u00F7 2 SD, binaries and dummies on 0/1",
  note_beta_smart_x = "\"smart\": numeric predictors \u00F7 2 SD, binaries and dummies on 0/1, outcome not standardized",
  note_beta_pseudo = "\"pseudo\": latent-scale SD(X)/SD(Y*) for numeric predictors, 1/SD(Y*) for factor dummies",
  # The caveat of a standardized table with interaction or transformed
  # terms: one lead (one hole) over three bodies. The fallback body
  # quotes the algebraic one in its hole.
  note_standardized_caveat = "Standardized \u03B2: %s",
  note_standardized_caveat_algebraic = "interaction / transformed terms are scaled by the SD of the product (or transformed) design column; differs from \"refit\" when components are correlated.",
  note_standardized_caveat_refit = "after refit on z-scored data, an interaction's \u03B2 is the coefficient of the product of the z-scored components.",
  note_standardized_caveat_fallback = "\"refit\" failed; algebraic (posthoc) scaling applied: %s",
  # The joiner of the definitions of a note, APA and JAMA alike.
  note_abbrev_sep = "; ",
  # The AME inference line under a cluster-robust vcov. One hole: empty,
  # or one of the two qualifiers (leading space included).
  note_ame_satterthwaite = "AME inference: t distribution with Satterthwaite df%s.",
  note_ame_satterthwaite_qual_both = " (closed-form for lm; delta-method contrast for glm)",
  note_ame_satterthwaite_qual_glm = " (delta-method contrast)",
  # The AME test of a model whose coefficients have different df.
  note_ame_min_df = "AME inference: t distribution with the smallest df among the coefficients each effect depends on.",
  # The quantity the AME of a continuous predictor is, one sentence per
  # `ame_type` of table_regression(), the default included.
  note_ame_slope = "AME of a continuous predictor: average slope (dY/dX).",
  note_ame_unit = "AME of a continuous predictor: average change in the prediction for a one-unit increase.",
  note_ame_sd = "AME of a continuous predictor: average change in the prediction for a one-standard-deviation increase.",
  # An AME on the row of a transformed predictor, log(x): the coefficient
  # is per unit of log(x).
  note_ame_transform = "AME of a transformed predictor: per unit of the variable itself.",
  note_ame_transform_sd = "AME of a transformed predictor: per standard deviation of the variable itself.",
  # A predictor whose prediction jumps at a threshold (a step in the
  # formula) has its AME cells empty under `ame_type = "slope"`.
  note_ame_step = "AME not shown for a predictor modeled with a threshold: the prediction jumps there, and an average slope does not summarize a jump.",
  # A transformed predictor without an average slope or comparison
  # (.ame_step_for()): its prediction does not exist beside some values, or
  # after the increase of "unit" and "sd", or its slope depends on the step.
  note_ame_domain = "AME not shown for a predictor with values at the edge of the domain of its transformation: the prediction does not exist just beside them, and no average slope can be computed.",
  note_ame_gap = "AME not shown for a predictor whose increase takes some values out of the domain of its transformation, where the prediction does not exist.",
  note_ame_unsettled = "AME not shown for a predictor whose average slope does not settle as the step of the numerical derivative decreases.",
  # A predictor of the location that `strata()` holds too, in a survreg fit:
  # a stratum the data do not have has no scale, hence no median.
  note_ame_stratum = "AME not shown for a predictor that also defines the strata, when its change leads to a stratum absent from the data: the median is not defined there.",
  # A matrix of the data read by calls alone, `log(M)` (.ame_refuse_matrices()).
  note_ame_matrix = "AME not shown for a matrix that a function of the formula reads: the AME moves one variable at a time.",
  # A variable of the alternatives of an mlogit fit, `price`: its effect on
  # the probability of the alternative it is that of.
  note_ame_own_alternative = "AME of a predictor that varies across alternatives: effect of its value for an alternative on the probability of that alternative (own effect); cross effects are not shown.",
  # The scale of the AME of a tobit model: its prediction is the linear
  # predictor, the mean of the latent outcome.
  note_ame_tobit = "AME of a tobit model: computed on the latent (uncensored) outcome.",
  # The AME of a survreg fit is on the median of its distribution: of the
  # survival time, or of the response for a distribution without a log
  # (gaussian, logistic, extreme, t), which may be no time.
  note_ame_median_time = "AME of a parametric survival model: computed on the median survival time.",
  note_ame_median = "AME of a censored regression: computed on the median of the latent (uncensored) outcome.",
  # What each equation of a sample-selection model has the AME of, one
  # sentence per equation that has some. The expected outcome of a binary
  # outcome is its probability.
  note_ame_outcome_equation = "AME of the outcome equation: computed on the expected outcome in the whole population, observed or not.",
  note_ame_selection_equation = "AME of the selection equation: computed on the probability of being observed.",
  # The mean of an extended-support beta regression, its values of 0 and 1
  # counted, where its coefficients are on the latent variable.
  note_ame_extended_support = "AME of an extended-support beta regression: computed on the mean of the observed outcome, 0 and 1 included.",
  # The prediction of a zero-truncated count model (glmmTMB, VGAM) is the
  # mean of the counts above zero, the only ones it describes.
  note_ame_truncated = "AME of a zero-truncated count model: computed on the mean of the positive counts, E(Y | Y > 0).",
  # Firth's penalty pulls the predicted probabilities toward 0.5; FLIC and
  # FLAC (Puhr et al. 2017) correct them.
  note_ame_firth = "AME of a Firth fit: its predicted probabilities are biased toward 0.5, which FLIC and FLAC correct.",
  # The slope of a nonlinear model changes with the values it is taken at.
  note_ame_nls = "AME of a nonlinear model: average over the observed values of the predictors. It changes with these values.",
  # The fit does not give that covariance (.flic_ame_vcov()).
  note_ame_flic = "AME of a FLIC fit: the covariance of the corrected intercept with the slopes is computed as in maximum-likelihood logistic regression, at the corrected predictions.",
  # The AME of a fit whose coefficients carry profile tests.
  # The `vif` column: what the value of a term with several coefficients
  # is (that of one coefficient is the ordinary VIF, which the abbreviation
  # defines), then the terms it leaves out, then the equation of a selection
  # model it is computed for. The hole is the header of the column.
  note_vif = "%s of a term with several coefficients: generalized variance inflation factor (Fox & Monette 1992) raised to the power 1/df, where df is the number of coefficients.",
  note_vif_interaction = "%s not shown for the terms that take part in an interaction.",
  note_vif_selection = "%s of a selection model: computed for its outcome equation only.",
  note_ame_delta_wald = "AME inference: Wald (delta method).",
  # The AME of a mixed model: on the conditional predictions, each
  # observation with the estimated random effects of its groups. A
  # frequentist fit holds them fixed in the standard errors; a Bayesian
  # one carries their uncertainty in the draws, so its sentence stops
  # before that clause.
  note_ame_mixed = "AME of a mixed model: conditional on the estimated random effects, held fixed in the standard errors.",
  # Those of the zero-inflation of a glmmTMB fit are not held: they follow
  # the coefficients in the standard errors.
  note_ame_mixed_zi = "AME of a mixed model: conditional on the estimated random effects.",
  note_ame_mixed_bayes = "AME of a mixed model: conditional on the estimated group-level effects.",
  # The two other values of `ame_re`: the prediction integrated over the
  # random effects, or taken with every random effect at zero.
  note_ame_mixed_marginal = "AME of a mixed model: averaged over the normal distribution of the random effects (Gauss-Hermite quadrature), with the variance parameters in the delta-method standard errors.",
  note_ame_mixed_zero = "AME of a mixed model: with every random effect set to zero.",
  # The exponentiation note. The scope is the subject of the sentence:
  # every coefficient, or the models it names (one hole: the model
  # references, joined). The SE gloss names the mechanism behind the
  # displayed SE; the CI gloss comes in two forms, the `_asym` one used
  # when an SE column is shown.
  note_exp_scope_all = "Coefficients",
  note_exp_scope_partial = "%s: coefficients",
  note_exp_se_gloss_delta = "delta method",
  note_exp_se_gloss_bayes = "posterior MAD SD of the exponentiated draws",
  note_exp_se_gloss_mixed = "delta method; posterior MAD SD of the exponentiated draws for the Bayesian model(s)",
  # The hole is the interval column: `note_exp_ci_term_of` (standard) or
  # `note_exp_ci_term` (hdi), or its `column_labels` header through
  # `note_column_ref`.
  note_exp_ci_gloss_standard = "%s bounds exponentiated",
  note_exp_ci_gloss_standard_asym = "%s bounds exponentiated (asymmetric)",
  note_exp_ci_gloss_hdi = "%s: highest-density interval of the exponentiated draws",
  note_exp_ci_gloss_hdi_asym = "%s: highest-density interval of the exponentiated draws (asymmetric)",
  note_exp_ci_term = "CI",
  note_exp_ci_term_of = "CI",
  # The SE column: `note_exp_se_term`, or its `column_labels` header
  # through `note_exp_se_ref` (a language that writes the term in full
  # keeps it and drops the header).
  note_exp_se_term = "SE",
  note_exp_se_ref = "%s",
  # A header `column_labels` gives, cited inside a sentence of the note.
  note_column_ref = "%s",
  # Appended to the sentence for the gamma distribution of flexsurvreg()
  # and for a cumulative-cloglog fit, hence the leading space.
  note_exp_rate_ratio = " exp(B) is a ratio of rate parameters of the gamma distribution: the survival time is divided by exp(B).",
  note_exp_hr_negated = " HR is the grouped-time hazard ratio exp(\u2212B): the cumulative parametrization cloglog P(Y\u00A0\u2264\u00A0j)\u00A0=\u00A0\u03B6_j \u2212 x\u03B2 places the hazard on \u2212B (Prentice & Gloeckler 1978; McCullagh 1980).",
  # The sentence itself. Holes, in order: the scope, the header (the
  # headers joined in the `_multi` forms), then in `_with_se_*` only the
  # SE column and, in `_with_se_single`, the header again; the SE gloss
  # (`_with_se_*` only), the CI gloss, the gamma and the cloglog sentences
  # (empty when absent).
  note_exp_with_se_single = "%s exponentiated and displayed as %s; %s on the %s scale (%s); %s.%s",
  note_exp_with_se_multi = "%s exponentiated and displayed as %s (per family); %s on the displayed ratio scale (%s); %s.%s",
  note_exp_no_se_single = "%s exponentiated and displayed as %s; %s.%s",
  note_exp_no_se_multi = "%s exponentiated and displayed as %s (per family); %s.%s",
  # The same four sentences when the table shows no CI column: no CI
  # gloss, one hole fewer.
  note_exp_with_se_single_no_ci = "%s exponentiated and displayed as %s; %s on the %s scale (%s).%s",
  note_exp_with_se_multi_no_ci = "%s exponentiated and displayed as %s (per family); %s on the displayed ratio scale (%s).%s",
  note_exp_no_se_single_no_ci = "%s exponentiated and displayed as %s.%s",
  note_exp_no_se_multi_no_ci = "%s exponentiated and displayed as %s (per family).%s",
  # The quantity in full, when `column_labels` renames the column the
  # abbreviation would head: what the coefficients are displayed as (the
  # header hole), then the noun of the scale of the SE.
  note_exp_as_or = "odds ratios",
  note_exp_as_irr = "incidence rate ratios",
  note_exp_as_hr = "hazard ratios",
  note_exp_as_rr = "risk ratios",
  note_exp_as_mr = "mean ratios",
  note_exp_as_tr = "time ratios",
  note_exp_as_exp_b = "exponentiated coefficients",
  note_exp_scale_or = "odds ratio",
  note_exp_scale_irr = "incidence rate ratio",
  note_exp_scale_hr = "hazard ratio",
  note_exp_scale_rr = "risk ratio",
  note_exp_scale_mr = "mean ratio",
  note_exp_scale_tr = "time ratio",
  note_exp_scale_exp_b = "exponentiated coefficient",
  # What an exponentiated intercept is, under a ratio header without
  # being a ratio: the baseline value of what the link models. Two holes
  # in `note_exp_intercept`: the label the row shows ("(Intercept)" in
  # every language, or the one `labels` gives it), then an estimand, or
  # the estimands of the models joined by `.join_note_vars()`, each
  # followed by its models (`_models`, two holes: the estimand, the
  # model references joined). Each estimand carries its article.
  note_exp_intercept = "The %s row estimates %s.",
  note_exp_intercept_models = "%s (%s)",
  note_exp_intercept_odds = "the baseline odds",
  note_exp_intercept_rate = "the baseline rate",
  note_exp_intercept_risk = "the baseline risk",
  note_exp_intercept_mean = "the baseline mean",
  note_exp_intercept_cumhazard = "the baseline cumulative hazard",
  note_exp_intercept_survival_mean = "the baseline mean survival time",
  note_exp_intercept_survival_median = "the baseline median survival time",
  note_exp_intercept_survival_p632 = "the baseline 63.2nd percentile of survival time",

  # -- table footnotes: the APA prefix --------------------------------------
  # `note_prefix` is what a note BUILDER prepends. `note_prefix_emphasis` is
  # the part the rich engines italicize (APA Manual 7 section 7.14) and the
  # part their recognizers look for; it must be a prefix of `note_prefix`
  # (asserted in test-i18n.R). Neither is ever re-typed at a call site: the
  # recognizer derives its pattern and its offset from the key.
  note_prefix = "Note. ",
  note_prefix_emphasis = "Note.",
  # The same pair for the Chicago lead-in, `spicy_style(note_label =
  # "Note:")` (Chicago Manual of Style 18, paragraphs 3.77-3.81). Chosen by
  # `.note_lead_keys()`.
  note_prefix_colon = "Note: ",
  note_prefix_colon_emphasis = "Note:",
  # The two joiners of the variable names or labels a note lists, chosen
  # by `.join_note_vars()`: the comma, or the semicolon when an item holds
  # a comma of its own ("Internet, websites or apps"), so that the reader
  # still sees where each item ends (Chicago Manual of Style 6.60).
  note_list_sep_comma = ", ",
  note_list_sep_semicolon = "; ",
  # Between a test statistic and its p-value ("chi2(2) = 28.68, p = .063").
  # French takes a semicolon: after a decimal comma, a separating comma
  # reads as part of the number (the rule `test_chisq` follows).
  note_stat_p_sep = ", ",
  # One sentence per measure in the association-measure note of
  # `table_categorical()`, "Phi: smoking. Cramer's V: education.": the
  # list inside a measure takes the semicolon of `.join_note_vars()` when
  # a label holds a comma, so the measures cannot be joined by one too.
  note_assoc_measure_item = "%s: %s.",

  # -- table_continuous(): column headers ------------------------------------
  # The column NAME and the `col_meta` key stay frozen English -- they are
  # the rendering contract (flextable col_keys, gt ids, the gt CSS
  # selector) and the `as_structured()` contract. These keys name only the
  # HEADER a reader sees. `header_variable` is shared with lot A.
  header_group = "Group",
  header_mean = "M",
  # The mean spelled out, in place of "M" under the "jama" and "lancet"
  # themes (`.style_header()`), which read the AMA and Lancet "mean (SD)".
  # A header only: the column key stays "M".
  header_mean_spelled = "Mean",
  header_sd = "SD",
  # "Mdn", the symbol of the APA Publication Manual (7th ed., Table 6.5),
  # since 0.14.0 (ADR of 2026-10-20, decision 5), and the frozen column key
  # of the median with it, as every key equals its English header.
  header_median = "Mdn",
  # The median spelled out, in place of "Mdn" under the "jama" and "lancet"
  # themes (`.style_header()`), which read the AMA and Lancet "median
  # (IQR)". A header only: the column key stays "Mdn".
  header_median_spelled = "Median",
  header_iqr = "IQR",
  header_q1 = "Q1",
  header_q3 = "Q3",
  header_min = "Min",
  header_max = "Max",
  # Composite: the median and its two quartiles in one cell. Composed from
  # `header_median` / `header_q1` / `header_q3`, never a monolithic
  # "Mdn [Q1, Q3]", so one translation of "Mdn" serves the whole family.
  # The brackets stay in the template: they punctuate a header, they are
  # not the interval brackets a journal style may redefine (the cell's own
  # brackets are literal too, and its separator follows `decimal_mark`
  # while the header's does not).
  header_med_iqr_composite = "%s [%s, %s]",
  # Two holes: the header of a statistic, then the header of its interval
  # ("95% CI"), over a cell that prints the statistic with its interval
  # ("0.14 [0.02, 0.25]"): the header states the level, as the headers of
  # the bounds state it where they have columns of their own ("95% CI
  # LL"). The brackets stay in the template, as in
  # `header_med_iqr_composite`.
  header_estimate_ci = "%s [%s]",
  header_test = "Test",
  # The SHORT effect-size header of `table_continuous()`. Deliberately NOT
  # `header_effect_size` ("Effect size", lot A): two strings, two columns,
  # two families.
  header_effect_size_short = "ES",
  # The standardized-mean-difference column, ONE key for BOTH descriptive
  # families: unlike the effect-size headers above, this is a single
  # quantity playing a single role, so the continuous and the categorical
  # table put the same word over it.
  header_smd = "SMD",
  # The bounds of an interval. Under a SPANNER they are the whole header;
  # a standalone bound names its interval first (`header_ci_bound`:
  # "95% CI LL"), the association interval of `table_categorical()`
  # included, whose own keys `header_ci_lower` / `header_ci_upper` ("CI
  # lower" / "CI upper") went with 0.14.0.
  header_ci_ll = "LL",
  header_ci_ul = "UL",
  # Two holes: the interval header ("95% CI"), then the bound. The order is
  # the reverse of `header_with_ci_suffix` (statistic, then interval), so a
  # language must be able to decline them apart. Fourth key of value
  # "%s %s" -- one key per ROLE is the registry's rule, not one per string.
  header_ci_bound = "%s %s",
  # The weighted-count COLUMN header, distinct from `label_weighted_n`, the
  # fit-statistic ROW label of `table_regression()`: same string today, two
  # roles, and a language may want one word in a stub and another over a
  # column.
  header_weighted_n = "Weighted n",

  # -- table_continuous_lm(): column headers ---------------------------------
  # The column NAME and the `col_meta` key stay frozen English -- they are
  # the rendering contract (flextable col_keys, gt ids, the gt CSS
  # selector) and the `as_structured()` contract. These keys name only the
  # HEADER a reader sees. `header_variable`, `header_b`, `header_p`,
  # `header_n_lower`, `header_weighted_n`, `header_mean`, `header_ci_ll` /
  # `header_ci_ul`, `header_ci_bound` and `header_ci_spanner` are shared
  # with lots A and B and are not restated here. The headers of a
  # categorical `by` are decked: its levels (DATA) head the marginal means
  # under one spanner, `header_mean`, and the increment glyph alone,
  # `symbol_delta`, heads the contrast, the order of whose subtraction the
  # note states (`note_lm_delta`).
  #
  # The adjusted coefficient of determination as a COLUMN header of
  # `table_continuous_lm()`, distinct from `fitstat_adj_r2`, the
  # fit-statistic ROW label of `table_regression()`: same string, two
  # roles, and a language may want one word in a stub and another over a
  # column -- as `header_weighted_n` / `label_weighted_n` already do.
  header_lm_adj_r2 = "Adj. R\u00B2",

  # -- table_continuous(): tests and glosses --------------------------------
  test_wilcoxon_rank_sum = "Wilcoxon rank-sum test",
  test_kruskal_wallis = "Kruskal-Wallis test",
  test_student_t = "Student t-test",
  # Lowercase because the template puts it mid-sentence: the case belongs to
  # the sentence (`note_p_values_test`), not to the label.
  test_oneway_anova = "one-way ANOVA",
  test_welch_t = "Welch t-test",
  test_welch_oneway_anova = "Welch one-way ANOVA",
  # The sentence that names the test behind the p column, whose numbers
  # it says the test produced (decision of 2026-10-24): the test alone
  # when it covers every row, or each test followed by the rows it covers
  # (`note_group_comparison_item`, joined by `_sep`). `_one` when the table
  # shows a single p-value, a variable without a test showing none, so
  # that no language needs a plural rule. `note_group_comparison` names
  # the test of a table that shows its statistic or its effect size but
  # none of its p-values (`note_slope_test` for the slope of a numeric
  # `by` in table_continuous_lm()).
  note_p_values_test = "P-values: %s.",
  note_p_values_test_one = "P-value: %s.",
  note_group_comparison = "Group comparison: %s.",
  note_group_comparison_item = "%s (%s)",
  # The joiner of those items.
  note_group_comparison_sep = "; ",

  # -- table_continuous_lm(): the test of each outcome ----------------------
  # The test behind the p-value of an outcome, read off the fitted linear
  # model: the t (or z) of the difference or of the slope, the global F
  # (or Wald chi-squared) of a `by` with more than two groups. Named in
  # `note_p_values_test`, for a categorical and a numeric `by` alike. A
  # statistic shown without its p-value is named in
  # `note_group_comparison` for a categorical `by`, and in
  # `note_slope_test` for a numeric one, whose slope compares no groups;
  # a non-classical `vcov` adds the regression family's
  # `note_std_errors_single`.
  test_lm_t = "t-test from the linear model",
  test_lm_z = "z-test from the linear model",
  test_lm_f = "F-test from the linear model",
  test_lm_chi2 = "Wald chi-squared test from the linear model",
  # Under `vcov = "CR0"` to `"CR3"`: the t-test on Satterthwaite df (a
  # test, as every `test_lm_*`, where `note_dist_t_satterthwaite_cr` of
  # table_regression() names the distribution), and the HTZ F of
  # clubSandwich::Wald_test(), under the name of its method (the
  # approximate Hotelling's T-squared test of Pustejovsky and Tipton).
  test_lm_t_satterthwaite_cr = "t-test with cluster-robust Satterthwaite df",
  test_lm_f_htz_cr = "approximate Hotelling's T\u00B2 F-test, cluster-robust df",
  note_slope_test = "Slope test: %s.",
  # The order of the subtraction of the contrast column, whose header,
  # the increment glyph alone, no longer states it: a definition of the
  # note, right after the sentence that names the test. Three holes: the
  # glyph, resolved from `symbol_delta`, then the two levels (DATA) in
  # the order the subtraction reads. The minus sign between them, U+2212
  # as Chicago and APA set a subtraction, is typographic punctuation, not
  # a word, so it stays in the template, and so does the equals sign,
  # spaced as in the definitions (`note_abbrev_pair`).
  note_lm_delta = "%s\u00A0=\u00A0%s \u2212 %s.",

  # -- table_categorical() / table_multiresponse(): the tests of a table ---
  # The test behind each p-value, named in `note_p_values_test` (or in
  # `note_multiresponse_items_p`) with the variables it covers. The Monte
  # Carlo name takes the number of replicates; a simulated chi-squared
  # keeps `note_chisq_simulated` after its name.
  test_pearson_chisq = "Pearson chi-squared test",
  test_fisher_exact = "Fisher exact test",
  test_fisher_mc = "Fisher exact test (Monte Carlo, %s replicates)",
  # The two tests of a 2 x 2 table, `test = "n1"` and `test = "midp"`. The
  # sign of "N-1" is the typographic minus, U+2212, not a hyphen.
  test_n1_chisq = "N\u22121 chi-squared test",
  test_fisher_midp = "Fisher mid-p test",
  # The simulated chi-squared and the Monte Carlo exact test inside a list
  # of tests (`note_group_comparison_item`), where the variables follow in
  # parentheses: the qualifier takes a comma, so that no item reads
  # "test (simulated) (sex)".
  test_pearson_chisq_simulated_in_list = "Pearson chi-squared test, simulated",
  test_fisher_mc_in_list = "Fisher exact test, Monte Carlo with %s replicates",

  # -- p_adjust: the sentence of every family that adjusts -----------------
  # `table_regression()` writes the sentence with its subject, assembled
  # by `.p_adjust_sentence()`. Two holes: the number of tests, then the
  # name of the method (`note_p_adjust_method_*`). The family of a
  # regression table is the coefficients of each model, so a table of
  # several models says the adjustment ran within each model: one number
  # when the models agree, or (`_unequal`, method first) the numbers of the
  # models in order, joined by `.join_and()`, "2 and 1 tests
  # respectively". A family of one test takes the `_one` keys, so that no
  # language needs a plural rule.
  note_p_adjusted = "P-values adjusted for %s tests (%s method).",
  note_p_adjusted_one = "P-values adjusted for 1 test (%s method).",
  note_p_adjusted_per_model = "P-values adjusted within each model for %s tests (%s method).",
  note_p_adjusted_per_model_one = "P-values adjusted within each model for 1 test (%s method).",
  note_p_adjusted_per_model_unequal = "P-values adjusted within each model (%s method), for %s tests respectively.",
  # The same sentence naming its models, when the table shows the AME
  # p-values alone and some models have no AME (`_ame_per_named_model`).
  note_p_adjusted_per_named_model = "P-values adjusted within each model for %s tests (%s, %s method).",
  # The family of a table of outcomes: the exposure rows of every model.
  # Holes: the number of outcomes, of tests, and the method.
  note_p_adjusted_outcomes = "P-values adjusted across the %s outcomes for %s tests (%s method).",
  # The AME p-values are adjusted as a family of their own. When the table
  # shows them beside the coefficients' and the two families differ in
  # size (an AME on each outcome category), a second sentence counts
  # theirs, with the same holes and the same variants.
  note_p_adjusted_ame = "AME p-values adjusted for %s tests (%s method).",
  note_p_adjusted_ame_one = "AME p-values adjusted for 1 test (%s method).",
  note_p_adjusted_ame_per_model = "AME p-values adjusted within each model for %s tests (%s method).",
  note_p_adjusted_ame_per_model_one = "AME p-values adjusted within each model for 1 test (%s method).",
  note_p_adjusted_ame_per_model_unequal = "AME p-values adjusted within each model (%s method), for %s tests respectively.",
  # When some models of the table have no AME (a Cox model), the AME
  # sentence names the models that carry the family: the numbers of the
  # models in order, then the models, then the method.
  note_p_adjusted_ame_per_named_model = "AME p-values adjusted within each model for %s tests (%s, %s method).",
  # The p-values of the survival estimands, each a family of its own, as
  # the AME's: same holes, same variants, each sentence named by the
  # abbreviation of its column, which the note defines.
  note_p_adjusted_rmst = "dRMST p-values adjusted for %s tests (%s method).",
  note_p_adjusted_rmst_one = "dRMST p-values adjusted for 1 test (%s method).",
  note_p_adjusted_rmst_per_model = "dRMST p-values adjusted within each model for %s tests (%s method).",
  note_p_adjusted_rmst_per_model_one = "dRMST p-values adjusted within each model for 1 test (%s method).",
  note_p_adjusted_rmst_per_model_unequal = "dRMST p-values adjusted within each model (%s method), for %s tests respectively.",
  note_p_adjusted_rmst_per_named_model = "dRMST p-values adjusted within each model for %s tests (%s, %s method).",
  note_p_adjusted_risk_diff = "dRisk p-values adjusted for %s tests (%s method).",
  note_p_adjusted_risk_diff_one = "dRisk p-values adjusted for 1 test (%s method).",
  note_p_adjusted_risk_diff_per_model = "dRisk p-values adjusted within each model for %s tests (%s method).",
  note_p_adjusted_risk_diff_per_model_one = "dRisk p-values adjusted within each model for 1 test (%s method).",
  note_p_adjusted_risk_diff_per_model_unequal = "dRisk p-values adjusted within each model (%s method), for %s tests respectively.",
  note_p_adjusted_risk_diff_per_named_model = "dRisk p-values adjusted within each model for %s tests (%s, %s method).",
  # Two families adjusted or more in one table (the coefficients and the
  # AME, a survival estimand: `.p_adjust_families_sentence()`): one
  # sentence names them, `.join_and()` of `note_p_family_coef`, the AME
  # and the estimands by their abbreviations. Holes: the number of tests,
  # the families, the method; `_one` without the number; the `_unequal`
  # keys put the numbers last, in the order of the families or, within
  # each model, of the models. Beside the sentence of another family, the
  # coefficients' opens on `note_p_family_coef_lead`, its sentence in
  # lower case.
  note_p_adjusted_families = "P-values adjusted for %s tests in each family (%s; %s method).",
  note_p_adjusted_families_one = "P-values adjusted for 1 test in each family (%s; %s method).",
  note_p_adjusted_families_unequal = "P-values adjusted within each family (%s; %s method), for %s tests respectively.",
  note_p_adjusted_families_per_model = "P-values adjusted within each model for %s tests in each family (%s; %s method).",
  note_p_adjusted_families_per_model_one = "P-values adjusted within each model for 1 test in each family (%s; %s method).",
  note_p_adjusted_families_per_model_unequal = "P-values adjusted within each model and family (%s; %s method), for %s tests respectively.",
  note_p_family_coef = "coefficients",
  note_p_family_coef_lead = "Coefficients: %s",
  # The descriptive tables (`.desc_p_adjust_note()`) put the sentence
  # right after the one that names the test, whose lead ("P-values:",
  # "Item p-values:") is its subject: the participle agrees with the
  # p-values, plural, or singular in `_one`, where the table shows one.
  # Same two holes.
  note_p_adjusted_desc = "Adjusted for %s tests (%s method).",
  note_p_adjusted_desc_one = "Adjusted for 1 test (%s method).",
  # `p_adjust_tables()`: one family over several tables. Holes: the
  # number of tests (`note_p_family_tests`), the number of tables
  # (`note_p_family_tables`), then the method; a family over two tables
  # or more holds two tests or more, so neither count needs a singular. A
  # family of one table takes the sentences above. One sentence per
  # family a table shows, as above: the coefficients' and the tests of
  # the descriptive tables, then the AME's and each estimand's.
  note_p_family_tests = "%s tests",
  note_p_family_tables = "%s tables",
  note_p_adjusted_family = "P-values adjusted for %s across %s (%s method).",
  note_p_adjusted_ame_family = "AME p-values adjusted for %s across %s (%s method).",
  note_p_adjusted_rmst_family = "dRMST p-values adjusted for %s across %s (%s method).",
  note_p_adjusted_risk_diff_family = "dRisk p-values adjusted for %s across %s (%s method).",
  # The descriptive tables, after the sentence that names the test: the
  # participle agrees with the p-values the table shows (`_one`, one).
  note_p_adjusted_desc_family = "Adjusted for %s across %s (%s method).",
  note_p_adjusted_desc_family_one = "Adjusted for %s across %s (%s method).",
  # Beside the raw p column (`show_columns = "p_adj"`), the sentence of
  # the adjustment opens on the header of the adjusted column ("p adj.:
  # p-values adjusted for 3 tests (Holm method).") and the raw column is
  # named next.
  note_p_adj_column = "%s: %s",
  note_p_raw_column = "%s: unadjusted p-values of the coefficients.",
  # `fit_stats_layout = "note"`: each fit statistic as "label = value"
  # in a sentence of the note, "N = 200, R\u00B2 = 0.42, AIC = 512.3.";
  # the sample size reads "N", the fixed effects of a model are listed.
  note_fit_stat_item = "%s\u00A0=\u00A0%s",
  note_fit_nobs = "N",
  note_fit_fixed_effects = "fixed effects: %s",
  # A stack of descriptive tables whose panels all adjusted their p-values
  # by one method (`.stack_p_adjust_sentence()`): the family is each panel.
  # The holes and the variants of `note_p_adjusted_per_model`.
  note_p_adjusted_per_panel = "P-values adjusted within each panel for %s tests (%s method).",
  note_p_adjusted_per_panel_one = "P-values adjusted within each panel for 1 test (%s method).",
  note_p_adjusted_per_panel_unequal = "P-values adjusted within each panel (%s method), for %s tests respectively.",
  # The conjunction of a list (`.join_and()`), "2 and 1", "2, 1, and 3":
  # the joiner of two items, then the one before the last of three or more
  # (the others take `note_list_sep_comma`). US English writes the serial
  # comma; French has none before "et". When an item holds a comma of its
  # own, a list of three or more takes `note_list_sep_semicolon` between
  # its items and `_last_semicolon` before the last (Chicago Manual of
  # Style 6.60), as `.join_note_vars()` does: "Internet, websites or apps;
  # Family or friends; and Television, radio or newspapers". French keeps
  # "et" there, with no semicolon before it.
  note_list_and_pair = " and ",
  note_list_and_last = ", and ",
  note_list_and_last_semicolon = "; and ",
  # The methods of `stats::p.adjust()` by the names a reader knows. "BH"
  # and its alias "fdr" are one method.
  note_p_adjust_method_holm = "Holm",
  note_p_adjust_method_hochberg = "Hochberg",
  note_p_adjust_method_hommel = "Hommel",
  note_p_adjust_method_bonferroni = "Bonferroni",
  note_p_adjust_method_bh = "Benjamini-Hochberg",
  note_p_adjust_method_by = "Benjamini-Yekutieli",

  # -- table_outcome(): the marginal row and the two disclosures ------------
  # NOT `label_total` / `header_margin_total`, which both read "Total".
  # Two words for two things (decision 32bis): "Total" is the word of a
  # COUNT margin -- the column of `table_categorical()` where
  # frequencies add up -- while this row is the whole analytic sample,
  # where a mean is recomputed and nothing is added. Calling a mean a
  # total would be a reading error. A `select` variable displaying that
  # label is refused, as is every collision with a label a table adds
  # (`.abort_label_collision()`).
  row_overall = "Overall",
  # The honest sentence a stack of blocks needs: each block is its own
  # one-way comparison, which controls for none of the other variables.
  # Worded without "adjusted": under `p_adjust` the p-values ARE adjusted,
  # across the blocks, and the note says so in the same paragraph.
  note_outcome_blocks = paste0(
    "Each block compares %s across the levels of one variable, ",
    "without controlling for the other variables."
  ),
  note_outcome_overall = "Overall\u00A0=\u00A0the whole analytic sample.",
  # The same sentence when `options(spicy.labels)` relabels the row and
  # leaves the sentence alone, as the refusal of a `select` variable
  # displaying the row's label suggests: one hole, the row's label, so the
  # note never names a row the table does not show.
  note_outcome_overall_relabeled = "%s\u00A0=\u00A0the whole analytic sample.",
  # The cell of a statistic that applies but has no number (an SD on
  # n = 1, an interval on an empty group) and of a reference level.
  # One glyph for the whole package: U+2013, the Chicago / NEJM / JAMA
  # tabular convention (decision 23). The regression family rendered it
  # already and now reads it from here too, so the descriptive families
  # and the typed view can no longer show a different mark from the one
  # `.cell_to_string()` prints.
  cell_undefined = "\u2013",
  # A gloss names the header it glosses: the header travels as an
  # ARGUMENT, resolved from the very key the column header uses, so a
  # translated header can never leave the note quoting the English one.
  # The two sentences below are method sentences, not abbreviations
  # (decision 3 of the ADR of 2026-10-20): the abbreviations of their
  # headers are defined with the others (`abbrev_*`), and these stay under
  # every value of `spicy_style(abbreviations = )`.
  # Two holes: the median-interval header, then the coverage percentage.
  note_gloss_med_ci = "%1$s\u00A0=\u00A0exact order-statistic confidence interval for the median (coverage at least %2$s).",
  note_gloss_med_ci_undefined = "\"%s\" where the sample is too small for this level.",
  # A coverage quoted in a sentence ("at least 95%"). One hole: the
  # percentage, written under the table's decimal mark. French sets a
  # no-break space before the percent sign, as its interval headers do.
  note_coverage_pct = "%s%%",
  # The direction of the standardized mean difference, and the threshold
  # it is read against. Four holes: the header of the SMD, the two group
  # labels in the order the subtraction reads, then the THRESHOLD. That
  # last one is a displayed number, so it follows `decimal_mark` (decision
  # 29-C) and is built by `format_number()` at the call site -- never
  # written "0.1" here, because `spicy_fmt()` substitutes no decimal mark.
  # The minus sign (U+2212) between the group labels is punctuation, like
  # `note_lm_delta`'s.
  note_smd_direction = "%1$s direction: %2$s \u2212 %3$s. The usual imbalance threshold is |%1$s|\u00A0>\u00A0%4$s.",
  # Why one column of the table has no sign while its neighbors do.
  # Only shown when a variable has more than two categories.
  note_gloss_smd_multinomial = "For a variable with more than two categories the %s is the multivariate (Mahalanobis) distance between the two profiles of proportions, and is therefore unsigned.",

  # -- table_multiresponse(): title, headers, base row and notes ------------
  # A "check all that apply" question, one row per item. The two
  # percentage headers are used only under `percent = "both"`: a single
  # percentage column keeps the family's bare `header_percent_symbol`.
  # The percentage sentences (`note_multiresponse_pct_*`) are display
  # literals read through `spicy_str()`, hence their bare "%".
  # The note says what the percentages sum to, then gives the base in one
  # sentence that `.mr_base_sentence()` assembles from the inside out:
  #   1. the population of the base, `note_multiresponse_population_*`;
  #   2. `note_multiresponse_base_including` adds the counts the base
  #      holds, then `note_multiresponse_base_excluded` the counts it
  #      leaves out: two holes each, the text so far and one or two
  #      fragments joined by `note_multiresponse_and`;
  #   3. `note_multiresponse_base` makes the result a sentence.
  # The two fragments are the two counts, named by the coding and not by
  # what the respondent meant: `note_multiresponse_n_nodata`, the rows
  # missing on every item, and `note_multiresponse_n_none`, the rows with
  # data and no item chosen. `base = "valid"` holds the second and leaves
  # out the first, `"answered"` leaves out both, `"all"` holds both. A
  # count of 0 drops its fragment, and a clause left with no fragment
  # drops with it, parentheses included. The number opens its fragment
  # and agrees with nothing, in either language, so no fragment needs a
  # singular key. The global-test lines take their statistic as an
  # argument, built at the call site from `symbol_chi_sq` and the p-value
  # templates (`note_p_prefix_eq` / `note_p_prefix_lt`) under the table's
  # decimal mark. An adjustment of the item p-values is told by the
  # family's `note_p_adjusted`, after `note_multiresponse_items_p`, whose
  # hole is the name of the one test every item took
  # (`test_pearson_chisq`, ...), and `note_multiresponse_items_p_one` when
  # the table shows the p-value of one item; when the items took several,
  # `note_multiresponse_items_p_mixed` receives each test with the items it
  # covers, joined as in `note_p_values_test`.
  # `note_multiresponse_not_tested` quotes the en dash of `cell_undefined`,
  # the marker the cells of those items show.
  # Under `none_row` (the default), the respondents of the two counts that
  # the base holds are rows of the table, between the items and the base
  # row: `row_multiresponse_none` (data, no item chosen) and
  # `row_multiresponse_nodata` (no answer to the question), in parentheses
  # like `row_missing_level` so that they do not read as items. A count
  # shown as a row leaves the "including" clause of the base sentence.
  # An item displaying one of the three row labels is refused
  # (`.abort_label_collision()`).
  title_multiresponse = "Multiple responses",
  title_multiresponse_by = "Multiple responses by %s",
  row_multiresponse_base = "Base",
  row_multiresponse_none = "(No item chosen)",
  row_multiresponse_nodata = "(No answer to the question)",
  header_pct_cases = "% of cases",
  header_pct_responses = "% of responses",
  note_multiresponse_pct_cases = "Multiple answers possible: percentages can sum to more than 100%.",
  note_multiresponse_pct_responses = "Multiple answers possible: percentages are of all answers given and sum to 100%.",
  note_multiresponse_pct_both = "Multiple answers possible: percentages of cases can sum to more than 100%, and percentages of responses sum to 100%.",
  note_multiresponse_base = "Base: %s.",
  note_multiresponse_base_including = "%s, including %s",
  note_multiresponse_base_excluded = "%s (excluded: %s)",
  note_multiresponse_population_valid = "respondents who answered the question",
  note_multiresponse_population_answered = "respondents with at least one item chosen",
  note_multiresponse_population_all = "all respondents",
  note_multiresponse_n_nodata = "%d with no answer to the question",
  note_multiresponse_n_none = "%d with no item chosen",
  note_multiresponse_and = " and ",
  note_multiresponse_items_p = "Item p-values: %s of each item by group.",
  note_multiresponse_items_p_one = "Item p-value: %s by group.",
  note_multiresponse_items_p_mixed = "Item p-values: %s.",
  # "Overall": the test of the whole question, after the item tests.
  # `table_categorical()` keeps its own `note_p_values_test`.
  note_multiresponse_global_rs2 = "Overall group comparison: Rao-Scott second-order corrected chi-squared test of multiple marginal independence, %s.",
  note_multiresponse_global_boot = "Overall group comparison: bootstrap test of multiple marginal independence (%d resamples), %s.",
  note_multiresponse_not_tested = "Not tested (no variation, shown as \u2013): %s.",
  excel_sheet_multiresponse = "Multiple responses",

  # -- table_battery(): title, base and notes ------------------------------
  # A battery of items rated on one scale, one row per item. The
  # percentages are row percentages, said by the family's
  # `note_percent_row`; the base takes the template of
  # `table_multiresponse()`, `note_multiresponse_base`, whose hole receives
  # `note_battery_population_valid` (`drop_na = TRUE`) or
  # `note_battery_population_all` (`drop_na = FALSE`, or
  # `note_battery_population_all_but_left_out` when `levels` leaves
  # answers out). The levels that
  # `levels` leaves out are listed in `note_battery_levels_excluded`,
  # joined by `.join_note_vars()`; the sentence opens with a noun so that
  # no participle has to agree with the levels. The tests reuse the item
  # sentences of `table_multiresponse()`. The header of the summary column
  # of `top` is the list of its levels joined by " + ", which needs no key.
  title_battery = "Item battery",
  title_battery_by = "Item battery by %s",
  note_battery_population_valid = "respondents who answered the item",
  note_battery_population_all = "all respondents, including those who did not answer the item",
  # `drop_na = FALSE` with answers that `levels` leaves out: the base is
  # every respondent but those, so it cannot say "all respondents".
  note_battery_population_all_but_left_out = "all respondents but those whose answer is left out, including those who did not answer the item",
  note_battery_levels_excluded = "Answers left out of the percentages and the base: %s.",
  # `percent_base = "valid"` under `drop_na = FALSE`: the column of missing
  # answers, labelled by `row_missing_level`, is a count outside the base.
  note_battery_missing_count = "The %s column counts the respondents who did not answer the item.",
  excel_sheet_battery = "Item battery",
  # `table_battery_svy()`: the design-based test labels are long, so the
  # item sentence puts the label last; and a battery shows percentages,
  # not variances, so its sentence of negative weights says what a
  # percentage can do. Same two holes as `note_negative_weights`.
  note_battery_svy_items_p = "Item p-values, each item by group: %s.",
  note_battery_svy_items_p_one = "Item p-value, by group: %s.",
  note_negative_weights_battery = "Calibration gave %d of %d rows a negative weight: a weighted percentage can fall below 0 or above 100.",

  # -- survey twins: the self-documenting design footer ---------------------
  # A design-based table must say what design produced it, or its
  # standard errors are unreadable. Three sentences, assembled by
  # `.design_note_lines()`: the scheme and its degrees of freedom, the
  # variance method, and the reference distribution.
  #
  # `note_design_line` is the joiner of the first sentence -- the
  # semicolon and the period are punctuation whose spacing is
  # language-dependent, so they belong to the template.
  note_design_line = "Design: %s; %s.",
  note_design_stratified = "stratified (%s)",
  note_design_cluster = "cluster (%s)",
  note_design_srs = "simple random sample",
  note_design_stages = "%d sampling stages",
  note_design_psu = "%d PSUs",
  note_design_psu_one = "1 PSU",
  note_design_fpc = "with finite population correction",
  note_design_calibrated = "calibrated / post-stratified",
  # Two holes: the replicate type (JK1 / JKn / BRR / bootstrap -- an
  # identifier from the design, never translated) and the count.
  note_design_replicate = "replicate weights (%s), %d replicates",
  note_design_degf = "%d degrees of freedom",
  # A `by =` table has one domain per group, and survey recomputes the
  # degrees of freedom on the PSU and strata each domain retains: the
  # span is the honest summary of a column of numbers the footer cannot
  # list. One hole: the range (`.fmt_range()`).
  note_design_degf_varying = "degrees of freedom vary by group (%s)",
  # A REGRESSION under a design tests at the degrees of freedom survey
  # writes on the FIT -- the design's, minus the non-intercept parameters
  # -- not at the design's own. Its own key, because printing
  # `note_design_degf` there would name a number the table does not use
  # (197 where the t has 193).
  note_design_degf_resid = "%d residual degrees of freedom",
  # Every model of a table on one design, at different residual df: the
  # df of each model after the scheme they share. One hole: the items,
  # "%d (%s)" each, the df and the name of the model.
  note_design_degf_resid_models = "residual degrees of freedom: %s",
  note_design_degf_resid_item = "%d (%s)",
  # Same disclosure when the sampling scheme cannot be described: a
  # two-phase design has no single PSU or stratum variable to name, and
  # the degrees of freedom are the part that makes the table
  # reproducible.
  note_design_degf_resid_only = "Tests use %d residual degrees of freedom.",
  # The AIC row of a design-based fit is the design-based AIC (survey's
  # `AIC.svyglm`), which the abbreviation "Akaike information criterion"
  # does not tell apart from a likelihood AIC. The second sentence when
  # the table also shows the likelihood AIC of a fit without a design.
  note_design_aic = "AIC of a design-based fit: design-based AIC (dAIC).",
  note_design_aic_mixed = "AIC of a design-based fit: design-based AIC (dAIC), not comparable with the likelihood AIC of the other models.",
  # No key of its own for the variance sentence: the twins print the
  # regression footer's, `note_std_errors_single` filled with one of the
  # `note_vcov_design_*` labels below. Two spellings of one fact
  # ("Standard errors: Taylor linearization (survey)." here against
  # "Std. errors: design-based (Taylor linearization)." three lines
  # down in a regression table) is a difference the reader has to
  # resolve for nothing.
  note_design_df_used = "Confidence intervals and tests use the design degrees of freedom.",
  # Both counts, because neither alone is enough (decision 28): the
  # first is the robustness information, the second is the population
  # the estimates describe. Both are DISPLAYED numbers and therefore
  # arrive already formatted under `decimal_mark`.
  note_design_n = "N\u00A0=\u00A0%s (weighted %s).",
  # What replaces `note_design_df_used` when the caller overrode the
  # design's own degrees of freedom. It names the INTERVALS and nothing
  # else, because that is all `df` reaches: `svyttest()`, `svychisq()`
  # and `svyranktest()` have no `df` argument, so the tests keep the
  # design's own. Promising both put three different numbers in one
  # note -- the supplied df, the domain's, and the one the cell showed.
  note_design_df_supplied = "Confidence intervals use %d degrees of freedom (supplied by the df argument); the tests use the design's own.",
  # The group comparison runs on the observed groups only, so its
  # domain can carry degrees of freedom none of the displayed rows
  # does. Said only when the two really differ. One hole: the number, or,
  # when the variables are compared on different domains (a group with
  # no data for one of them), each variable's number beside its label,
  # "1185 (bmi) and 798 (score)" (`note_group_comparison_item`,
  # `.join_and()`).
  note_design_df_test_differs = "The group comparison uses %s degrees of freedom (observed groups only).",
  # One hole: the NAME of the rule in force, one of the fragments below
  # (`.svy_qrule_label()`), never the `qrule` value a reader cannot
  # reproduce outside R. survey's "math" is its "hf1" and "school" its
  # "hf2" (`vignette("qrule", package = "survey")`), so each pair reads
  # as the one Hyndman-Fan type it is. "spicy" is type 7 with the
  # weights read as frequencies (`.wtd_quantile7()`), a different
  # weighted type 7 from survey's "hf7".
  note_quantile_rule = "Quantiles: %s.",
  note_quantile_rule_hf = "Hyndman-Fan type %d",
  note_quantile_rule_spicy = "Hyndman-Fan type 7, weights as frequencies",
  note_quantile_rule_shahvaish = "Shah-Vaish rule",
  note_quantile_rule_function = "user-defined rule",
  # Linear calibration can drive a weight below zero. The rows were
  # sampled, so they stay in every count and every estimate; what
  # changes is what the estimates can do. Two holes: the count and the
  # sample size, in that order (decision 36 / ARB-3 -- one note
  # carrying the fact, its consequence and, when a test was asked for,
  # the refusal).
  note_negative_weights = "Calibration gave %d of %d rows a negative weight: a weighted mean can fall outside the observed range, and a variance can come out negative, leaving its cell undefined.",
  # Appended to the sentence above, never on its own. Said when EVERY
  # comparison the table attempted was refused, so no method line
  # stands above it.
  note_negative_weights_no_test = "The group comparison is not reported: a design-based test is not defined when the weights change sign.",
  # The scoped form of the sentence above, for a table where some
  # variables were tested and some were not: a variable whose missing
  # values cover the negatively weighted rows has a testable domain.
  # The method line above it is true of the comparisons that ran, and
  # this names the ones that did not.
  note_negative_weights_no_test_some = "For variables whose complete cases include negatively weighted rows, the group comparison is not reported: a design-based test is not defined when the weights change sign.",
  # Said after the sentence of the negative weights when a percentage CI
  # of `table_categorical_svy()` was withheld: "logit" and "likelihood"
  # fit a logistic regression, which `glm()` refuses under negative
  # weights, and the table does not ask survey for an interval it cannot
  # give (`.CAT_SVY_CI_GLM_METHODS`). "Where": a domain whose weights stay
  # positive keeps its intervals.
  note_negative_weights_no_ci = "Where the weights change sign, the percentage CIs are not defined: their method rests on a logistic regression, which does not allow negative weights.",
  note_deff_replace = "Design effects are computed against sampling WITH replacement (the finite population correction is ignored).",
  # An estimate survey stopped on shows a dash (`.svy_try()`), and the
  # note says what that dash is (`.svy_failure_note()`). A stratum with a
  # single primary sampling unit, which survey's default
  # `options(survey.lonely.psu = "fail")` refuses, is named when it
  # explains every dash; any other error of survey takes the general
  # sentence. survey's own message and the remedy go in the warning,
  # never here: a published note holds no code.
  note_design_not_estimated_lonely_psu = "A dash marks an estimate the design could not provide: a stratum has a single primary sampling unit.",
  note_design_not_estimated = "A dash marks an estimate the design could not provide.",
  # The design-based comparisons, named for `note_p_values_test`.
  test_design_t = "design-based t-test",
  test_design_wald = "design-based Wald test",
  test_design_wilcoxon = "design-based Wilcoxon rank-sum test",
  test_design_kruskal = "design-based Kruskal-Wallis test",
  # The five `survey::svychisq()` statistics the categorical twin
  # reports. Named apart rather than templated on a token: they are
  # five different tests, and a sentence naming one must be
  # translatable without carrying the other four.
  test_design_rao_scott = "design-based Pearson chi-squared (Rao-Scott second-order correction)",
  test_design_rao_scott_chisq = "design-based Pearson chi-squared (Rao-Scott correction, chi-squared reference)",
  test_design_wald_chisq = "design-based Wald test of the cell proportions",
  test_design_adj_wald = "design-based adjusted Wald test of the cell proportions",
  test_design_saddlepoint = "design-based saddlepoint chi-squared",
  # One hole: the NAME of the interval, one of the seven fragments below
  # (`.svy_ci_prop_label()`), as `?survey::svyciprop` describes each
  # `method`. "logit" fits a logistic regression, "xlogit" transforms
  # the estimated mean; both are Wald intervals on the logit scale and
  # differ under replicate weights only.
  note_ci_prop_method = "Percentage CIs: %s.",
  note_ci_prop_method_logit = "Wald on the logit scale (logistic regression)",
  note_ci_prop_method_xlogit = "Wald on the logit scale (logit-transformed mean)",
  note_ci_prop_method_likelihood = "likelihood, Rao-Scott scaled chi-squared",
  note_ci_prop_method_asin = "arcsine square root",
  note_ci_prop_method_beta = "Korn-Graubard",
  note_ci_prop_method_mean = "Wald on the proportion scale",
  note_ci_prop_method_wilson = "Wilson score",
  # Said after the sentence above, only when such a cell is shown.
  note_ci_prop_bound = "Percentages of 0 or 100: exact binomial interval on the unweighted count.",
  # The two glosses a design categorical table owes its reader: the
  # percentage is an ESTIMATE and the count is not. They say what the
  # numbers are, so they stay under every value of
  # `spicy_style(abbreviations = )`; the two symbols themselves are never
  # defined (APA Publication Manual 7, section 7.15). The gloss names the
  # quantity and not its computation (ADR of 2026-10-20 on the note
  # abbreviations); the direction sentence says where it is taken
  # (`note_percent_column`, 2026-10-28).
  note_gloss_pct_svy = "%s\u00A0=\u00A0estimated percentage.",
  note_gloss_n_svy = "%s\u00A0=\u00A0observed (unweighted) count.",

  # -- table_regression(): standard-error and interval notes ----------------
  note_adjusted_for = "Adjusted for %s (%s).",
  # Argument-token VALUES inserted verbatim into a sentence: the token stays
  # "proportional" / "balanced", only its DISPLAY lives here.
  note_adjustment_proportional = "proportional",
  note_adjustment_balanced = "balanced",
  note_std_errors_single = "Std. errors: %s.",
  # The statistics set on rows of their own under their estimate
  # (`se_layout` / `ci_layout = "below"`), named as the table heads them,
  # with the sign that holds them, the style's: "Standard errors in
  # parentheses.", "95% CIs in brackets.", "Robust SE in parentheses."
  # (hole 1: `note_below_se_name` for an SE under its default header,
  # `note_below_ci_plural` of the interval's header for an interval, else
  # the header the user gave). When both share one sign, the sentence
  # gives the order of their rows. `note_sign_other` names two delimiters
  # that are none of the three.
  note_below_one = "%s %s.",
  note_below_both = "%s, then %s, %s.",
  note_below_se_name = "Standard errors",
  note_below_ci_plural = "%ss",
  note_sign_parentheses = "in parentheses",
  note_sign_brackets = "in brackets",
  note_sign_braces = "in braces",
  note_sign_other = "between %s and %s",
  # A model read by its tidier (`fallback`): the tidier, in place of the
  # standard errors, and the random-effect rows it does not show.
  note_fallback_source = "Estimates, standard errors, tests and intervals as returned by %s.",
  note_fallback_re_dropped = "Its random-effect rows are not shown.",
  # Index-based model reference: frame-layer messages raised before the
  # display labels exist (e.g. the geeglm cluster refusal).
  note_model_prefix = "Model %d: %s",
  # The name of a model with no user-supplied label. It is the DEFAULT
  # column spanner as well as what a footer line prints for it, so
  # custom `model_labels` substitute cleanly in both places -- which
  # is why it is `label_`, not `note_`. One hole: the model index. A
  # language translates it, over the columns and in the notes alike; the
  # column NAMES keep the English one ("Model 1: B"), which
  # `build_column_spec()` words from the English registry.
  label_model_name = "Model %d",
  # Footer per-model lines cite the label the column spanners display
  # (.model_line() in regression_titlefooter.R): "Baseline: ..." when
  # the user labeled the models, "Model 1: ..." otherwise.
  note_model_line = "%s: %s",
  # table_stack(): the label of a panel whose table has neither a name nor
  # a title (one hole: its position); the separator of the labels that
  # open a sentence of the merged note holding for some panels only
  # ("Women, Men: ..."); the label of a change statistic of a stacked
  # hierarchy, which names the panel it compares with (two holes: the
  # statistic, the label of that panel).
  label_panel_name = "Panel %d",
  note_panels_sep = ", ",
  fitstat_change_vs = "%s vs %s",
  note_vcov_classical_glm = "classical (Fisher information)",
  # A Firth or FLAC fit: the inverse Fisher information of the data
  # augmented by pseudo-observations (Puhr et al. 2017, section 2), each
  # observation of weight w with two of weight h / 2, h the diagonal of
  # the hat matrix: (X' diag((w + h) p (1 - p)) X)^-1 for a Firth fit,
  # the covariance of the maximum-likelihood fit of the augmented data
  # for a FLAC fit.
  note_vcov_augmented_data = "classical (Fisher information of the augmented data)",
  # A FLIC fit: the slopes of the Firth fit, the intercept of Puhr et al.
  # (2017, section 2).
  note_vcov_flic = "classical (Fisher information of the augmented data, and at the corrected predictions for the intercept)",
  note_vcov_classical_lm = "classical (OLS)",
  # One estimator, one name (dev/decisions/2026-11-19-note-inference-
  # labels.md): the model-based default opens on "classical", and its
  # parenthesis says what it rests on. A weighted lm, an IV fit (AER::ivreg,
  # estimatr::iv_robust, an instrumented feols), nls, MASS::rlm, and the
  # mixed models of lme4 and nlme whose variance is read off the fitted
  # model. One hole in `_corr`: the correlation structure of a gls fit, in
  # words (`note_cov_structure_*`), or the class name of a structure nlme
  # does not ship (an identifier).
  note_vcov_classical_wls = "classical (WLS)",
  note_vcov_classical_2sls = "classical (2SLS)",
  # The panel models of plm: a random-effects model is fitted by feasible
  # GLS on the variance components, and its instrumented forms by the
  # generalized 2SLS of Balestra & Varadharajan-Krishnakumar (G2SLS) or
  # the error-components 2SLS of Baltagi (EC2SLS).
  note_vcov_classical_fgls = "classical (FGLS)",
  note_vcov_classical_g2sls = "classical (G2SLS)",
  note_vcov_classical_ec2sls = "classical (EC2SLS)",
  # A two-step selection fit (sampleSelection::heckit()): Heckman's
  # corrected covariance of the two-step estimates.
  note_vcov_classical_two_step = "classical (two-step)",
  note_vcov_classical_nls = "classical (nonlinear least squares)",
  note_vcov_classical_m = "classical (M-estimation)",
  # The variances a robustbase fit carries: lmrob's asymptotic covariance
  # of an MM estimate (.vcov.avar1) or the corrected covariance of Koller
  # & Stahel (2011) (.vcov.w), that of an S-estimator; glmrob's for each
  # method (robust quasi-likelihood, Bianco-Yohai, MT).
  note_vcov_classical_mm = "classical (MM-estimation)",
  note_vcov_classical_mm_avar = "classical (MM-estimation, asymptotic)",
  note_vcov_classical_mm_ks = "classical (MM-estimation, Koller-Stahel)",
  note_vcov_classical_s = "classical (S-estimation)",
  note_vcov_classical_rql = "classical (robust quasi-likelihood)",
  note_vcov_classical_by = "classical (Bianco-Yohai)",
  note_vcov_classical_mt = "classical (MT-estimation)",
  note_vcov_classical_model = "classical (model-based)",
  note_vcov_classical_model_corr = "classical (model-based, %s correlation)",
  # The Kenward-Roger adjusted variance an mmrm fit carries (its `vcov =`
  # "Kenward-Roger" or "Kenward-Roger-Linear").
  note_vcov_kenward_roger = "Kenward-Roger adjusted",
  note_vcov_kenward_roger_linear = "Kenward-Roger adjusted (linear approximation)",
  # The sandwich of an rms fit passed through robcov() without clusters.
  # One hole: its author ("Huber", "Lin-Wei") or "sandwich".
  note_vcov_robust_plain = "robust (%s)",
  # An estimatr fit with `se_type = "none"`, which computes no standard
  # errors.
  note_vcov_none_plain = "none (se_type = \"none\")",
  # fixest's own estimators. The holes keep fixest's detail: the cluster
  # variables ("id & period"), the estimator and its lag ("Newey-West",
  # "2"), the Conley cutoff and its unit ("100", "km"). "Custom" is a
  # matrix the user supplied.
  note_vcov_fixest_hetero = "heteroskedasticity-robust",
  note_vcov_fixest_cluster = "cluster-robust, clusters by %s",
  note_vcov_fixest_lag = "%s (L=%s)",
  note_vcov_fixest_conley = "Conley (%s%s)",
  note_vcov_fixest_custom = "custom",
  # The default of mgcv::gam() and bam(): the Bayesian posterior
  # covariance of the coefficients (mgcv's Vp), whatever the smoothing
  # method (GCV, REML, ML). The note names the method, not the package.
  note_vcov_bayesian_mgcv = "Bayesian (posterior covariance)",
  note_vcov_hc = "heteroskedasticity-robust (%s)",
  note_vcov_cluster_vector = "cluster vector supplied",
  note_vcov_cluster_named = "clusters by %s",
  note_vcov_cr = "cluster-robust (%s), %s",
  # Same opening without the cluster fragment: `table_continuous_lm()` may
  # have no cluster name to append.
  note_vcov_cr_bare = "cluster-robust (%s)",
  # A t on G-1 degrees of freedom, with the minus sign of `test_n1_chisq`.
  note_vcov_cr1s = "cluster-robust (CR1S, t(G\u22121)), %s",
  note_vcov_bootstrap = "nonparametric bootstrap%s",
  note_vcov_bootstrap_cluster = "cluster bootstrap%s, clusters by %s",
  note_vcov_bootstrap_reps = " (%d replicates)",
  note_vcov_bootstrap_reps_range = " (%s replicates)",
  note_vcov_jackknife = "jackknife (leave-one-out)",
  note_vcov_jackknife_cluster = "jackknife (leave-one-cluster-out), clusters by %s",
  note_vcov_jackknife_plain = "jackknife",
  # The variance estimator of a fit under a sampling design, named by the
  # MECHANISM the design actually uses -- not by the design's R class,
  # which is never shown to a reader, and not by whether the descriptive
  # twins support it (a without-replacement pps design is linearized and
  # unsupported there).
  #
  # One hole on the replicate line: the scheme identifier survey stores
  # (JK1 / JKn / BRR / bootstrap / ...), never translated. The bare
  # variant covers a design whose scheme is absent or `"other"` -- a
  # legal value of `svrepdesign(type = )` that names nothing.
  note_vcov_design_taylor = "design-based (Taylor linearization)",
  note_vcov_design_replicate = "design-based (replicate weights, %s)",
  note_vcov_design_replicate_bare = "design-based (replicate weights)",
  note_vcov_design_twophase = "design-based (two-phase design)",
  note_vcov_design_bare = "design-based",
  note_vcov_cluster_by = ", clusters by %s",
  # The estimator a geeglm fit computed (its `std.err`), before the
  # clusters suffix above.
  note_vcov_gee_sandwich = "robust sandwich (GEE)",
  note_vcov_gee_jack = "approximate jackknife (GEE)",
  note_vcov_gee_j1s = "one-step jackknife (GEE)",
  note_vcov_gee_fij = "fully iterated jackknife (GEE)",
  # The rq standard-error methods. One hole in the bootstrap labels: the
  # replicate count. The clustered bootstrap takes `note_vcov_cluster_by`
  # when the name of the cluster variable is known.
  note_vcov_rq_nid = "quantile sandwich (nid, Hall-Sheather)",
  note_vcov_rq_iid = "quantile (iid)",
  note_vcov_rq_ker = "quantile kernel (ker)",
  note_vcov_rq_rank = "rank-test inversion (CIs only)",
  note_vcov_rq_boot_cluster = "wild gradient cluster bootstrap (%d replicates)",
  note_vcov_rq_boot = "bootstrap (xy pairs, %d replicates)",
  # The fixed-effect inference line of a mixed model: the distribution
  # and the df. A table note names the METHOD, never the package that
  # computed it: the reader must be able to reproduce it with any
  # software, and the software belongs in the methods section. Advice to
  # the analyst (load lmerTest) is a message, never a note
  # (`inform_lmertest_hint()`). The cluster-robust line pairs with the
  # standard-error line, which names the CR estimator.
  #
  # The sentence names what the table shows of the tests and intervals the
  # distribution governs (`.inference_subject_key()`): the p-values (a p
  # column, or stars on a coefficient), the tests (a t or df column
  # without them), the CIs (an interval column of a Wald interval). Two
  # holes: the scope of `df` (empty otherwise), then the distribution.
  note_inference_p_ci = "P-values and CIs%s: %s.",
  note_inference_p = "P-values%s: %s.",
  note_inference_ci = "CIs%s: %s.",
  note_inference_tests_ci = "Tests and CIs%s: %s.",
  note_inference_tests = "Tests%s: %s.",
  # The distributions: the law, never the test, so that it reads for the
  # intervals as for the p-values.
  note_dist_t_satterthwaite_cr = "t distribution with cluster-robust Satterthwaite df",
  note_dist_t_satterthwaite = "t distribution with Satterthwaite df",
  note_dist_normal_large = "normal distribution, large-sample approximation",
  note_dist_t_containment = "t distribution with containment df",
  # A model fitted on imputed data: Barnard & Rubin (1999) when the
  # complete-data df are finite, Rubin (1987) when they are not.
  note_dist_t_barnard_rubin = "t distribution with Barnard-Rubin df",
  note_dist_t_rubin = "t distribution with Rubin's df",
  # The df methods of an mmrm fit other than Satterthwaite and the residual
  # df (`note_dist_t_df`).
  note_dist_t_kenward_roger = "t distribution with Kenward-Roger df",
  note_dist_t_between_within = "t distribution with between-within df",
  # A selection model: summary() tests on a t with the residual df of the
  # fit, and the intervals use the same t. One hole: the df.
  note_dist_t_df = "t distribution with %s df",
  # Several such models whose df differ: one sentence, the df of each
  # model ("740 (Model 1)"), as the design sentence gives them. Not
  # "residual": under lm_robust(se_type = "CR0") the df are G - 1.
  note_dist_t_df_models = "t distribution; degrees of freedom: %s",
  note_dist_t_df_item = "%s (%s)",
  # The distribution the user set in `df` of table_regression(), said so
  # that it is not read as the default. One hole: the df. "_each": a
  # screen whose fits have different df. The scope says which tests `df`
  # set when the table shows others.
  note_df_scope_coefs = " of the coefficients",
  note_df_scope_coefs_ame = " of the coefficients and AME",
  note_dist_df_normal = "normal distribution (set by the df argument)",
  note_dist_df_t = "t distribution with %s df (set by the df argument)",
  note_dist_df_t_clusters = "t distribution with G\u00A0\u2212\u00A01\u00A0=\u00A0%s df (set by the df argument)",
  note_dist_df_t_clusters_each = "t distribution with G\u00A0\u2212\u00A01 df, G the number of clusters of each model (set by the df argument)",
  note_dist_df_t_residual = "t distribution with %s residual df (set by the df argument)",
  note_dist_df_t_residual_each = "t distribution with the residual df of each model (set by the df argument)",
  note_ci_profile = "%s%% CIs: profile likelihood.",
  # The same when some rows of the model keep a Wald interval, named by the
  # second hole: `.join_and()` of the three keys below. Then the case where
  # no row of the table is profiled.
  note_ci_profile_wald = "%s%% CIs: profile likelihood (Wald for %s).",
  note_ci_wald = "%s%% CIs: Wald.",
  note_ci_wald_thresholds = "the thresholds",
  note_ci_wald_npo = "the non-proportional effects",
  note_ci_wald_scale = "the scale effects",
  note_ci_bootstrap_percentile = "%s%% CIs: bootstrap percentile.",
  # The p-values and intervals of a logistf, flic or flac fit, those the
  # fit computed. Holes: the coverage, the method (one of the two
  # `note_method_profile_*` keys), then the terms tested by Wald.
  note_logistf_inference = "P-values and %s%% CIs: %s.",
  note_logistf_inference_wald = "P-values and %s%% CIs: %s, Wald for %s.",
  # The terms the fit did not profile (`plconf`).
  note_logistf_not_computed = "P-values and CIs not computed for %s.",
  # The chi-square column of a fit with profile and Wald rows.
  note_logistf_wald_z2 = "In the %s column, a Wald row gives z\u00B2.",
  note_method_profile_penalized = "profile penalized likelihood",
  note_method_profile_likelihood = "profile likelihood",
  # The interval of a Bayesian model in a table that also holds
  # frequentist ones, under a header that says "CI". One hole: the
  # coverage. The model it concerns leads the sentence, as it leads every
  # per-model line (`.model_line()`).
  note_ci_posterior_mixed = "%s%% CI is an equal-tailed posterior credible interval.",

  # -- table_regression(): Bayesian footer notes ----------------------------
  # The SE label of a Stan fit and its two notes (R/regression_frame_stan.R).
  # The notes are replayed under the table's decimal mark
  # (`.marked_stan_note()`): a %s hole receives a number already formatted,
  # a %d hole a count. The method names ("PSIS-LOO", "WAIC") are notation
  # and stay in the producer; the R code a note quotes keeps its point in
  # every language. Two divergence keys rather than a plural suffix: a
  # language whose noun and adjective both inflect needs them apart.
  note_vcov_stan_mad_sd = "posterior MAD SD (scaled median absolute deviation)",
  note_stan_problem_rhat = "max R-hat\u00A0=\u00A0%s (target\u00A0<\u00A0%s)",
  note_stan_problem_ess = "min ESS\u00A0=\u00A0%d (target\u00A0>\u00A0%d)",
  note_stan_problem_divergent_one = "%d divergent transition",
  note_stan_problem_divergent_many = "%d divergent transitions",
  note_stan_problem_bfmi = "min E-BFMI\u00A0=\u00A0%s (target\u00A0>\u00A0%s)",
  note_stan_divergent_unavailable = "divergent-transition count unavailable for this fit",
  note_stan_convergence_partial = "Sampler diagnostics: R-hat and ESS within targets; %s.",
  note_stan_convergence_problems = "Sampler diagnostics: %s. Do not report as-is; run longer or reparameterize (Vehtari et al. 2021).",
  note_stan_problems_sep = "; ",
  note_loo_se_elpd = "SE(ELPD)\u00A0=\u00A0%s",
  note_loo_se_waic = "SE(WAIC)\u00A0=\u00A0%s",
  note_loo_accuracy = "Predictive accuracy by %s; %s.",
  note_loo_sep = "; ",
  # The two reliability caveats state the fact for the reader; the
  # remedies (moment matching, refitting the flagged folds, K-fold CV,
  # PSIS-LOO over WAIC) are for the analyst and live in the
  # `spicy_bayes_diagnostics` warnings that fire with them.
  note_loo_pareto_k = "PSIS-LOO unreliable for %d of %d observations (Pareto k\u00A0>\u00A0%s).",
  note_loo_waic_unreliable = "WAIC approximation unreliable for %d observation(s) (p_waic\u00A0>\u00A0%s).",

  # -- typographic markers: frozen ------------------------------------------
  # R's own spellings for the two missing markers. `varlist-values.R` quotes
  # the literal values "NA" / "NaN" / "" precisely to tell them apart from
  # these markers, which is the reason they are frozen.
  marker_na = "<NA>",
  marker_nan = "<NaN>",
  marker_ellipsis_values = "...",
  marker_truncation_ellipsis = "\u2026",
  marker_varlist_transformed = "*",
  symbol_star_001 = "***",
  symbol_star_01 = "**",
  symbol_star_05 = "*",
  note_stars_legend_entry = "%s p\u00A0<\u00A0%s",

  # -- varlist() / code_book(): value summaries -----------------------------
  value_summary_matrix = "Matrix(%s)",
  value_summary_array = "Array(%s)",
  value_summary_list = "List(%d)",
  # Second hole: `typeof()` names -- base R vocabulary, not translated.
  value_summary_list_types = "%s: %s",
  # One hole: a difftime unit -- base R vocabulary, not translated.
  value_summary_units = " (%s)",
  # One hole: `conditionMessage()`, which stays English (it is a condition).
  value_summary_error = "<error: %s>",
  value_summary_invalid = "Error: invalid values",

  # -- code_book(): sheets, headers, header fields, type vocabulary ---------
  # The object's column NAMES stay frozen English (they are what user code
  # indexes into); these are the labels its print and its Excel show.
  excel_sheet_codebook = "codebook",
  excel_sheet_codebook_variables = "variables",
  excel_sheet_codebook_values = "values",
  header_position = "Pos.",
  header_label = "Label",
  header_type = "Type",
  header_r_class = "R class",
  header_source = "Source",
  header_valid = "Valid",
  header_missing = "Missing",
  header_declared_missing = "Declared missing",
  header_declared_codes = "Declared missing codes",
  header_distinct = "Distinct values",
  header_categories = "Categories",
  header_earliest = "Earliest date",
  header_latest = "Latest date",
  header_earliest_time = "Earliest time",
  header_latest_time = "Latest time",
  # Spelled out, not `header_mean` / `header_median`: in a codebook "M"
  # marks a declared missing value (`marker_declared_missing`).
  header_codebook_mean = "Mean",
  header_codebook_median = "Median",
  header_code = "Value",
  # Same English as `header_declared_missing`, other sense: the flag of one
  # value, not a count of observations. French tells the two apart.
  header_is_declared_missing = "Declared missing",
  header_pct_total = "%",
  header_pct_valid = "Valid %",
  header_field = "Field",
  header_value = "Value",
  # Fields of the first Excel sheet. The console header prints the same
  # fields as "field: value" lines.
  row_title = "Title",
  row_subtitle = "Subtitle",
  row_author = "Author",
  # The date of the call to code_book(): ISO 8601 in the console and the
  # Excel file, in words in the PDF.
  row_generated_on = "Generated on",
  # The cover dates the document in words, in its own language, whatever
  # the locale of the machine: the month names, and the first of the month.
  cover_months = "January|February|March|April|May|June|July|August|September|October|November|December",
  cover_day_first = "1",
  row_observations = "Observations",
  row_variables = "Variables",
  # The column, or the columns joined by "+", that `id` declares to identify
  # a row of the data: "Identifier: hhid + pid". Also the row that marks
  # each of them on its sheet of the PDF.
  row_identifier = "Identifier",
  # A file of `data_files`: its name, then its format and its size,
  # "survey.sav (SPSS, 1.2 MB)". The units of the size go by 1000 bytes,
  # from the byte up. The checksum row names its algorithm: "SHA-256
  # checksum".
  row_data_file = "Data file",
  cell_data_file = "%s (%s)",
  cell_file_units = "B|kB|MB|GB|TB",
  row_checksum = "%s checksum",
  row_declared_missing = "Declared missing value",
  row_note = "Note",
  row_generated_with = "Generated with",
  note_field_line = "%s: %s",
  # The code (with its label), then the number of variables declaring it.
  # Two keys because the noun agrees with the count.
  cell_declared_one = "%s (%d variable)",
  cell_declared_many = "%s (%d variables)",
  # Joins the `na_values` and the `na_range` of a variable in
  # `declared_codes`: "8, 9; 90-99".
  sep_declared_codes = "; ",
  # The documentation vocabulary of `type`, read off the R class.
  cell_type_categorical = "categorical (nominal)",
  cell_type_ordinal = "categorical (ordinal)",
  cell_type_labelled = "categorical (labelled codes)",
  cell_type_numeric = "numeric",
  cell_type_logical = "logical",
  cell_type_text = "text",
  cell_type_date = "date",
  cell_type_datetime = "date-time",
  cell_type_time = "time",
  # The PDF. `title_codebook` is the kicker above the title on the cover
  # (the title itself when there is none), and heads every page with the
  # title. `marker_declared_missing` flags a declared missing value in the
  # table of a variable, in the column `header_marker_missing` heads.
  title_codebook = "Codebook",
  title_codebook_about = "About the data",
  title_codebook_list = "List of variables",
  # Under `groups`, heads the variables in no group, after the groups, in
  # the list of the PDF and of the console. No group may take this name.
  title_codebook_other_variables = "Other variables",
  title_codebook_declared = "Declared missing values",
  title_codebook_sheets = "Variable sheets",
  title_codebook_index = "Index of variables",
  header_page = "Page",
  header_variables = "Variables",
  row_notes = "Notes",
  marker_declared_missing = "M",
  header_marker_missing = "Missing",
  cell_system_missing = "System missing",
  cell_other_categories = "Other categories (%d)",
  # Heads the table of values on the pages a long sheet continues on,
  # after the name of the variable: "q17 (continued)".
  note_codebook_continued = "continued",
  note_codebook_unweighted = "Counts and percentages are unweighted: they describe the data file and are not estimates for a population."
)

# Raw display label for `key`.
#
# Hard error on an unknown key: a missing key is a development bug, never a
# runtime condition. `[[` on a named character vector already raises
# "subscript out of bounds", which is the behavior we want.
#
# The English default is read FIRST, before either option: an unknown key
# must raise the same condition whatever the language, and the default is
# also the answer whenever neither layer carries the key.
#
# The fast path is the one that matters. Both options unset is the state
# every existing table renders in, and it costs two `getOption()` lookups
# and nothing else -- no validation, no set lookup, no copy -- so the
# English output stays byte-identical and no measurable slower.
spicy_str <- function(key) {
  default <- .spicy_strings[[key]]
  labels_opt <- getOption("spicy.labels", NULL)
  lang_opt <- getOption("spicy.language", NULL)
  if (is.null(labels_opt) && is.null(lang_opt)) {
    return(default)
  }
  # `match()` rather than `[[`: both layers are named character vectors, and
  # `[[` on an atomic vector RAISES for a name it does not carry instead of
  # answering "not here" -- which is the whole question being asked.
  if (!is.null(labels_opt)) {
    labels <- .spicy_labels_option(labels_opt)
    i <- match(key, names(labels))
    if (!is.na(i)) {
      return(unname(labels[[i]]))
    }
  }
  if (!is.null(lang_opt)) {
    set <- .spicy_language_table(.spicy_language_option(lang_opt))
    i <- match(key, names(set))
    if (!is.na(i)) {
      return(.punct_space(unname(set[[i]])))
    }
  }
  # Fallback: a set carries only the keys it translates, so a key it does
  # not name resolves to English. A translation is never obliged to be
  # complete, and a key added after it was written can never leave a table
  # with a blank cell or an error.
  default
}

# The no-break space of a language set's punctuation, under
# `spicy_style(punct_space = "narrow")`: the space before ":", ";", "!",
# "?" and "%", and inside the guillemets, becomes the narrow no-break
# space (U+202F) of French typography. The other no-break spaces stay:
# around "=", "<", ">", between a number and its unit, and before a hole
# of a template (p, U+00A0, %s), whose "%" is no percent sign. Read for the
# strings of a language set only (`spicy_str()`): the user's own text,
# `options(spicy.labels)` included, is never touched.
#
# The lever is read from the style in force, then from
# `options(spicy.style)`, as `big_mark` is (`.style_big_mark()`), so that
# `freq()`, `cross_tab()` and `code_book()`, which take no `style`, follow
# the option. A string with no no-break space returns before the lever is
# read.
.SPICY_PUNCT_SPACE_RX <- paste0(
  "\u00A0(?=[:;!?\u00BB]|%(?![-+#0-9.$]*[sdifeEgGxX]))",
  "|(?<=\u00AB)\u00A0"
)

.punct_space <- function(x) {
  if (!grepl("\u00A0", x, fixed = TRUE)) {
    return(x)
  }
  fmt <- .style_fmt()
  if (is.null(fmt)) {
    # Outside a table call, `options(spicy.style)` read directly: a theme
    # NAME never sets the lever, and resolving it from the registry on
    # every string would cost milliseconds each.
    fmt <- getOption("spicy.style", NULL)
    if (!inherits(fmt, "spicy_style")) {
      return(x)
    }
  }
  if (!identical(fmt$punct_space, "narrow")) {
    return(x)
  }
  gsub(.SPICY_PUNCT_SPACE_RX, "\u202F", x, perl = TRUE)
}

# Interpolated display label. The template is an `sprintf` format; the holes
# are DATA (variable names, counts, percentages), never words to translate.
# A template whose hole repeats must use the positional form (`%1$s`).
spicy_fmt <- function(key, ...) {
  tpl <- spicy_str(key)
  if (key %in% .COUNT_HOLE_KEYS && !is.null(.style_big_mark())) {
    # The `%d` holes of these templates are counts, written as the
    # counts of the table are: with `spicy_style(big_mark = )`.
    # A positional hole (`%2$d`) names its argument; the others take
    # theirs in order.
    holes <- regmatches(tpl, gregexpr(.SPICY_FORMAT_SPEC_RX, tpl))[[1L]]
    args <- list(...)
    positional <- grepl("^%[0-9]+[$]", holes)
    arg_of <- seq_along(holes)
    arg_of[positional] <- as.integer(
      sub("^%([0-9]+)[$].*$", "\\1", holes[positional])
    )
    for (i in unique(arg_of[endsWith(holes, "d") & arg_of <= length(args)])) {
      args[[i]] <- .fmt_count(args[[i]])
    }
    tpl <- gsub("%([0-9]+[$])?d", "%\\1s", tpl)
    return(do.call(sprintf, c(list(tpl), args)))
  }
  sprintf(tpl, ...)
}

# A range of two whole numbers, "280\u2013300", with the separator of the
# language (`punct_range_dash`): the en dash in English, the hyphen in
# French, closed up in both. `count = TRUE` for a range of counts, which
# takes the thousands separator of `spicy_style(big_mark = )` as a count
# hole of `spicy_fmt()` does.
.fmt_range <- function(lo, hi, count = FALSE) {
  ends <- if (count) .fmt_count(c(lo, hi)) else sprintf("%d", c(lo, hi))
  paste0(ends[[1L]], spicy_str("punct_range_dash"), ends[[2L]])
}

# The templates whose numbers are all counts (rows, observations,
# respondents, clusters): the thousands separator reaches them through
# `spicy_fmt()`. Not the df, replicates, stages or model numbers.
.COUNT_HOLE_KEYS <- c(
  "note_missing_item",
  "note_missing_rows_total",
  "note_rows_missing_weights",
  "note_rows_missing_removed",
  "note_uv_common_complete_cases",
  "note_multiresponse_n_nodata",
  "note_multiresponse_n_none",
  "note_negative_weights",
  "note_negative_weights_battery",
  "note_loo_pareto_k",
  "note_loo_waic_unreliable",
  "note_design_psu"
)

# Resolution with the LANGUAGE layer bypassed: the user's labels override
# still wins (it outranks every language), then the English default --
# never the active language's set. This is the coherent-or-nothing
# fallback arm of the regression title (decision 42): when a family has
# no bridge entry, the whole title must come out English, and routing
# through `spicy_str()` there would wrap the English prefix in a French
# template. The labels layer stays live so `options(spicy.labels)`
# reaches these templates in every language, English included.
.spicy_str_en <- function(key) {
  labels_opt <- getOption("spicy.labels", NULL)
  if (!is.null(labels_opt)) {
    labels <- .spicy_labels_option(labels_opt)
    i <- match(key, names(labels))
    if (!is.na(i)) {
      return(unname(labels[[i]]))
    }
  }
  .spicy_strings[[key]]
}

.spicy_fmt_en <- function(key, ...) {
  sprintf(.spicy_str_en(key), ...)
}


# ---- Template holes -------------------------------------------------------

# The holes are the CONTRACT between a template and its call site: the site
# passes what the ENGLISH default asked for, and every replacement -- a
# translation or a user's override -- has to take exactly that. The check
# lives here so the validator and the test that guards the shipped sets run
# the same one; a second copy would drift, and the property is only worth
# what its strictest reading is.

# `%%` is a literal percent, not a hole. Deliberately strict: no space
# flag, and only the conversion letters the registry uses -- a loose
# pattern reads the "% C" of ", 95% CI [" as a conversion and calls a
# display literal a template.
.SPICY_FORMAT_SPEC_RX <- "%(\\d+[$])?[-+#0]*[0-9]*([.][0-9]+)?[sdifeEgGxX]"

.spicy_format_specs <- function(v) {
  m <- regmatches(v, gregexpr(.SPICY_FORMAT_SPEC_RX, v, perl = TRUE))[[1L]]
  m[m != "%%"]
}

# The arguments a template asks for, as dummies of the right type.
.spicy_format_dummies <- function(specs) {
  dummy_for <- function(spec) {
    if (grepl("[dioxX]$", spec)) {
      1L
    } else if (grepl("[feEgG]$", spec)) {
      1
    } else {
      "x"
    }
  }
  idx <- sub("^%(\\d+)[$].*$", "\\1", specs)
  if (all(grepl("^[0-9]+$", idx))) {
    idx <- as.integer(idx)
    lapply(seq_len(max(idx)), function(i) {
      hit <- which(idx == i)
      if (length(hit)) dummy_for(specs[[hit[[1L]]]]) else "x"
    })
  } else {
    lapply(specs, dummy_for)
  }
}

# Does `candidate` take exactly the arguments `reference` is filled with?
#
# `sprintf()` gives all three verdicts this needs: it ERRORS on too few
# arguments, on a type mismatch (`%d` handed a string) and on a positional
# hole past the arity, and it WARNS on an argument the format never uses.
# The warning counts too: a label that drops a hole silently loses the
# number the table meant to show.
#
# Caught here rather than at render time, where the failure surfaces inside
# a table call and names no key -- a long way from the `options()` line that
# caused it.
.spicy_holes_compatible <- function(candidate, reference) {
  specs <- .spicy_format_specs(reference)
  if (!length(specs)) {
    return(!length(.spicy_format_specs(candidate)))
  }
  args <- .spicy_format_dummies(specs)
  tryCatch(
    {
      do.call(sprintf, c(list(candidate), args))
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
}


# ---- Language sets --------------------------------------------------------

# The sets spicy ships. "en" is the registry above and has no table of its
# own: it IS the fallback, so a second copy could only drift from it.
.SPICY_LANGUAGES <- c("en", "fr")

# `switch()` rather than a list built at load time: a set lives in its own
# file, and R collates R/i18n.R before R/i18n_fr.R -- a top-level list would
# be built from an object that does not exist yet.
.spicy_language_table <- function(lang) {
  switch(lang, en = NULL, fr = .spicy_strings_fr)
}

# The typographic locale a language brings with it: the decimal mark and
# the leading-zero rule its readers expect, held as style levers so the
# format layer needs no second mechanism (R/spicy_style.R,
# `.style_locale_defaults()`). "en" answers NULL because spicy's
# defaults ARE the English ones, and so does any language that ships no
# locale of its own -- a set of words is enough to be a language.
# Same `switch()` reason as above: the locale lives in its language's
# file, which R collates after this one.
.spicy_locale_table <- function(lang) {
  switch(lang, fr = .spicy_locale_fr, NULL)
}

# The title-prefix bridge of a language set (decision 42): the engine's
# English `title_prefix` strings mapped to their translation. "en" has
# none -- the English prose IS the source. A future language adds its
# own vector in its own file and one arm here. The whole mechanism is
# deleted when 251-C makes the prefix a registry key.
.spicy_title_prefix_table <- function(lang) {
  switch(lang, en = NULL, fr = .FR_TITLE_PREFIXES)
}

# The family words a language composes its titles with (`.fr_title_set()`):
# the English title head ("Negative-binomial") mapped to the word the
# language's templates take ("binomiale negative"). "en" has none -- the
# head lowercased mid-sentence is the English word. Read where a note names
# a model as its title does (`.title_family_word()`).
.spicy_title_family_table <- function(lang) {
  switch(
    lang,
    en = NULL,
    fr = stats::setNames(.FR_TITLE_FAMILIES[, "fr"], .FR_TITLE_FAMILIES[, "en"])
  )
}

# The titles that already name a model, with the plural a type note
# writes for several models of that title ("Heckman selection models."):
# "<title> models." would name the model twice. Keyed by the English
# title. The GAM titles follow one rule instead (.gam_title_plural()).
.spicy_title_plural_table <- function(lang) {
  switch(
    lang,
    en = c(
      "Heckman selection model" = "Heckman selection models",
      "Heckman selection model (binary outcome)" = "Heckman selection models (binary outcome)",
      "Treatment-effects model" = "Treatment-effects models",
      "Mixed model for repeated measures" = "Mixed models for repeated measures",
      "Vector generalized linear model" = "Vector generalized linear models"
    ),
    fr = .FR_TITLE_PLURALS
  )
}

# The names of the parametric survival distributions a note writes
# ("Distribution: Log-normal"): the English name (`.surv_title_dist()`)
# mapped to the language's. "en" has none -- the English name is the
# word.
.spicy_surv_dist_table <- function(lang) {
  switch(lang, en = NULL, fr = .FR_SURV_DIST_NAMES)
}

# Validate `options(spicy.language)` and return the language name.
.spicy_language_option <- function(opt) {
  if (!is.character(opt) || length(opt) != 1L || is.na(opt)) {
    spicy_abort(
      c(
        "`options(spicy.language)` must be a single language name.",
        "i" = paste0(
          "Available languages: ",
          paste0("\"", .SPICY_LANGUAGES, "\"", collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (!opt %in% .SPICY_LANGUAGES) {
    spicy_abort(
      c(
        paste0("spicy ships no language set named ", .quote_val(opt), "."),
        "i" = paste0(
          "Available languages: ",
          paste0("\"", .SPICY_LANGUAGES, "\"", collapse = ", "),
          "."
        ),
        "i" = paste(
          "A single label is an override, not a language:",
          "see `options(spicy.labels)` on ?spicy_labels."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  opt
}

# The language a table is built in, "en" when the option is unset: the
# stamp `table_stack()` reads to keep a stack in one language.
.spicy_language_code <- function() {
  opt <- getOption("spicy.language")
  if (is.null(opt)) "en" else .spicy_language_option(opt)
}

# A table prints in the language it was built in, whatever
# `options(spicy.language)` says when it is printed: its cells, its
# decimal mark and its note were written in that language, so its title
# and its headers follow it too (decision 11 of the list of 2026-12-15,
# dev/decisions/2026-12-16-notes.md). `.language_pin()` sets the option to
# the language `x` records (`attr(x, "language")`, written by
# `.style_stamp()`) and returns the options to restore, or NULL for an
# object that records none; `.language_unpin()` restores them, in the
# `on.exit()` of the print method. English is the option unset.
.language_pin <- function(x) {
  lang <- attr(x, "language", exact = TRUE)
  if (!is.character(lang) || length(lang) != 1L) {
    return(NULL)
  }
  options(spicy.language = if (identical(lang, "en")) NULL else lang)
}

.language_unpin <- function(old) {
  if (!is.null(old)) {
    options(old)
  }
  invisible(NULL)
}


# ---- The per-key override layer -------------------------------------------

# Validating a handful of labels on every lookup would be paid once per
# string per table -- thousands of times. The validated form is therefore
# cached against the option VALUE itself, never against a "already checked"
# flag: any change to `options(spicy.labels)` -- another list, an edited
# entry, a removed key -- fails `identical()` and is validated again. No
# cached answer can survive the option that produced it.
.spicy_i18n_cache <- new.env(parent = emptyenv())

.spicy_labels_option <- function(opt) {
  if (identical(.spicy_i18n_cache$labels_in, opt)) {
    return(.spicy_i18n_cache$labels_out)
  }
  out <- .spicy_validate_labels(opt)
  .spicy_i18n_cache$labels_in <- opt
  .spicy_i18n_cache$labels_out <- out
  out
}

# Normalize `options(spicy.labels)` to a named character vector, or raise.
#
# Hard errors throughout, including on an unknown key: an override that
# names a key spicy does not have is a label the user believes is in force
# and that no table will ever show. Warning and carrying on would leave the
# report wrong and the session quiet -- the failure this option exists to
# prevent.
.spicy_validate_labels <- function(opt) {
  shape <- paste(
    "Supply a named list or a named character vector, one entry per",
    "label: `options(spicy.labels = list(row_missing_level =",
    "\"(No answer)\"))`."
  )
  if (is.list(opt)) {
    bad <- !vapply(
      opt,
      function(v) is.character(v) && length(v) == 1L && !is.na(v),
      logical(1)
    )
    if (any(bad)) {
      spicy_abort(
        c(
          "Every `options(spicy.labels)` entry must be a single string.",
          "x" = paste0(
            "Not a single string: ",
            paste(.quote_val(names(opt)[bad]), collapse = ", "),
            "."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
    opt <- if (length(opt)) {
      stats::setNames(as.character(unlist(opt, use.names = FALSE)), names(opt))
    } else {
      stats::setNames(character(0), character(0))
    }
  }
  if (!is.character(opt)) {
    spicy_abort(
      c(
        "`options(spicy.labels)` must be a named list or character vector.",
        "i" = shape
      ),
      class = "spicy_invalid_input"
    )
  }
  if (!length(opt)) {
    return(stats::setNames(character(0), character(0)))
  }
  nms <- names(opt)
  if (is.null(nms) || anyNA(nms) || !all(nzchar(nms))) {
    spicy_abort(
      c(
        "Every `options(spicy.labels)` entry must be named for its key.",
        "i" = shape
      ),
      class = "spicy_invalid_input"
    )
  }
  if (anyDuplicated(nms)) {
    spicy_abort(
      c(
        "`options(spicy.labels)` names a key more than once.",
        "x" = paste0(
          "Duplicated: ",
          paste(.quote_val(unique(nms[duplicated(nms)])), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (anyNA(opt)) {
    spicy_abort(
      c(
        "Every `options(spicy.labels)` entry must be a single string.",
        "x" = paste0(
          "Missing value for: ",
          paste(.quote_val(nms[is.na(opt)]), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  unknown <- nms[!nms %in% names(.spicy_strings)]
  if (length(unknown)) {
    spicy_abort(
      c(
        "`options(spicy.labels)` names labels spicy does not have.",
        "x" = paste0(
          "Unknown: ",
          paste(.quote_val(unknown), collapse = ", "),
          "."
        ),
        "i" = "`spicy_labels()` lists every key and the label in force."
      ),
      class = "spicy_invalid_input"
    )
  }
  # Some labels are TEMPLATES, and spicy fills their holes with the
  # variable name, the count, the percentage. An override that drops a
  # hole loses that number; one that adds a hole, or retypes a `%d` as a
  # `%s`, raises inside the next table call instead of here.
  mismatched <- nms[
    !vapply(
      seq_along(opt),
      function(i) {
        .spicy_holes_compatible(
          unname(opt[[i]]),
          unname(.spicy_strings[[nms[[i]]]])
        )
      },
      logical(1)
    )
  ]
  if (length(mismatched)) {
    spicy_abort(
      c(
        "An `options(spicy.labels)` entry does not fit what spicy fills it with.",
        stats::setNames(
          vapply(
            mismatched,
            function(k) {
              paste0(
                .quote_val(k),
                " must carry the same holes as its default, ",
                .quote_val(unname(.spicy_strings[[k]])),
                "."
              )
            },
            character(1)
          ),
          rep("x", length(mismatched))
        ),
        "i" = paste(
          "A `%s` or `%d` in a label is a value spicy supplies",
          "(a variable name, a count, a percentage), not text to edit."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  opt
}


#' Table labels and their language
#'
#' @description
#' Every string a reader of a spicy table sees (column headers, row
#' labels, titles, table footnotes) is held under a stable key, and
#' `spicy_labels()` returns those keys with the label each one currently
#' resolves to. It is the companion of the two options that move them.
#'
#' @section Global options:
#'
#' * **`options(spicy.language = "fr")`**
#'   The language of the table, for the whole document: its labels and
#'   the typography its numbers are written in. Two sets ship:
#'   `"en"` (the default) and `"fr"`. The language of a report is a
#'   property of the report, so this is set once in a setup chunk rather
#'   than passed to each table.
#'   A table keeps the language in force when it is built: printed
#'   later under another language, its title, headers, cells and note
#'   stay in the language it was built in, in the console as in the rich
#'   outputs knitted later and the exports of [table_stack()].
#'
#' * **`options(spicy.labels = list(<key> = "<label>"))`**
#'   A per-label override, for the case where one word has to change and
#'   a language does not: a named list (or named character vector) whose
#'   names are keys of `spicy_labels()`. An unknown key is an error.
#'
#' * **`options(spicy.var_labels = TRUE)`**
#'   How the descriptive tables ([table_categorical()],
#'   [table_continuous()], [table_continuous_lm()], [table_outcome()] and
#'   the survey twins) and the regression tables ([table_regression()],
#'   [table_regression_uv()]) name your variables: `TRUE` shows each
#'   variable's `label` attribute, `FALSE` (the default) its name. It is
#'   the default of their `labels` argument, and the variables a named
#'   `labels` vector leaves out follow it. A `TRUE`, a `FALSE` or a
#'   [var_labels()] typed in the call wins over it. Any other value is an
#'   error.
#'
#' A label resolves through `spicy.labels`, then the `spicy.language`
#' set, then English. A set carries only the keys it translates, so
#' anything it does not name falls back to English rather than erroring
#' or coming out blank. All three options are cleared with `NULL`.
#'
#' @section What a language does not change:
#'
#' Only DISPLAY strings translate. The column names of the exported
#' frames (`as.data.frame()`, `tidy()`, `as_structured()`) are a
#' documented contract that user code indexes into, so `out[["Yes %"]]`
#' resolves under every language, and so do the block identities, the
#' encoded cell tokens and the mathematical glyphs. Errors, warnings and
#' messages stay English: they are read by developers and quoted in bug
#' reports.
#'
#' One exception, and it follows from the same rule. A column named
#' after a LEVEL of `by` takes that level's own spelling, which is why
#' `"Yes %"` stays `"Yes %"`: your data is never translated. spicy's own
#' missing category is such a level, so it is the one name that does
#' move: `table_categorical(by = )` on a variable with missing values
#' gives `"(Missing) n"` in English and `"(Manquant) n"` under `"fr"`
#' (or whatever `row_missing_level` is overridden to). Address that
#' column through `row_missing_level` rather than by typing it.
#'
#' @section Numbers follow the language too:
#'
#' A language brings its typographic locale with it, so
#' `options(spicy.language = "fr")` is one gesture for a coherent
#' French report table: French words, comma decimal mark, and the
#' leading zero French typography keeps on a p-value (`0,003`). The
#' sources are the BIPM's SI brochure and the European Union's *Code
#' de redaction interinstitutionnel*; [spicy_style()] quotes them.
#' `"en"` brings no locale, and nothing changes for anyone who sets no
#' language.
#'
#' The locale rides the style layer, so it reaches the reporting
#' families: [table_regression()], [table_categorical()],
#' [table_continuous()], [table_continuous_lm()], [table_outcome()]
#' and the survey twins. The language reaches every table, the
#' exploration pair included: [freq()] and [cross_tab()] have no
#' style layer, so it sets the DEFAULT of their `decimal_mark`, the
#' one typographic lever they carry, and an argument you type wins
#' over it. Under a comma their p-value keeps its leading zero
#' (`p = 0,659`), the form French typography requires.
#'
#' The locale sits at the BOTTOM of the formatting resolution. A
#' journal style outranks it (`style = "jama"` under `"fr"` gives
#' JAMA's p-values and the French comma, `style = "lancet"` keeps the
#' journal's midline decimal point), and an argument you type outranks
#' both, so `decimal_mark = "."` gives French words with a decimal
#' point (the p-value keeps its locale zero; [spicy_style()] documents
#' that lever).
#'
#' Two timing notes. A table is written in the language in force when it
#' is BUILT, its words and its figures alike: its title, its headers, its
#' cells and its note. Printed later under another language, it keeps its
#' own, so set the language once, at the top of the document. And in an Excel
#' export the numbers stay numbers, which show the decimal separator of
#' the reader's Excel: the comma reaches the text cells only
#' (`r spicy:::.sec_link("Excel output", "spicy-package")` in [spicy-package]).
#'
#' Some French notes quote a name between guillemets, which the default
#' LaTeX templates of Quarto and R Markdown set under every engine; a
#' hand-written preamble compiled with pdflatex needs
#' `\usepackage[T1]{fontenc}`, without which LaTeX stops with an error.
#'
#' @param language A language name (`"en"`, `"fr"`), or `NULL` (the
#'   default) to report the labels in force. Any
#'   `options(spicy.labels)` override applies either way.
#'
#' @return A named character vector, one element per key, in registry
#'   order.
#'
#' @seealso [spicy_style()] for the journal styles, which outrank the
#'   language's own typography.
#'
#' @examples
#' head(spicy_labels())
#'
#' # The same keys in French.
#' fr <- spicy_labels("fr")
#' fr[["header_mean"]]
#' fr[["row_missing_level"]]
#'
#' # One label, not a language: the missing CATEGORY of the grouping
#' # variable is a refusal to answer here, not an absent value.
#' old <- options(spicy.labels = list(row_missing_level = "(No answer)"))
#' table_categorical(sochealth, select = sex, by = smoking)
#' options(old)
#'
#' @export
spicy_labels <- function(language = NULL) {
  if (is.null(language)) {
    lang_opt <- getOption("spicy.language", NULL)
    language <- if (is.null(lang_opt)) {
      "en"
    } else {
      .spicy_language_option(lang_opt)
    }
  } else {
    language <- .spicy_language_option(language)
  }
  out <- .spicy_strings
  set <- .spicy_language_table(language)
  if (length(set)) {
    i <- match(names(set), names(out))
    keep <- !is.na(i)
    out[i[keep]] <- unname(set[keep])
  }
  labels_opt <- getOption("spicy.labels", NULL)
  if (!is.null(labels_opt)) {
    labels <- .spicy_labels_option(labels_opt)
    if (length(labels)) {
      out[match(names(labels), names(out))] <- unname(labels)
    }
  }
  out
}

# Escape a display label so it can be pasted into a regular expression.
#
# The package sometimes has to RECOGNIZE one of its own labels in text it
# assembled earlier. The pattern must then be generated from the label, never
# typed out a second time: a hardcoded copy stops matching the day the label
# changes -- silently, since a regex that fails to match raises nothing.
.escape_regex <- function(x) {
  gsub("([][{}()*+?.\\\\^$|])", "\\\\\\1", x)
}

# The lead-in of the general note under a table: the `note_label` lever of
# the style in force (`spicy_style()`), "Note." by default (APA Manual 7
# Section 7.14), "Note:" (Chicago Manual of Style 18, paragraphs 3.77-3.81)
# or no lead-in word at all (""). Each form is a pair of registry keys --
# what a note BUILDER prepends, and the part the rich engines set in
# italics -- so the language spells it (French puts a no-break space
# before the colon).
#
# How the lead-in travels. It is decided where the note is built, from the
# call-scoped style context (`.style_fmt()`), which the descriptive
# families restore from their `style_fmt` attribute when they rebuild a
# note at print time. Every renderer that runs inside that call -- Excel,
# Word, the construction of a flextable, gt or tinytable object -- reads
# the same context, so it recognizes the lead-in the note was built with.
# The renderers that run LATER, once the context is gone, are handed the
# lead-in captured at build time with the object: `.spicy_tt_bare()` keeps
# it in the preparation and finalizing steps of a tinytable (they run when
# the table is printed or saved), and a `spicy_gt` or `spicy_flextable`
# carries it in its `spicy_note_lead` attribute, next to `spicy_note`,
# for its `print()` and `knit_print()` methods. No renderer falls back on
# the registry default when it was given the lead-in actually used.
.note_lead_keys <- function() {
  label <- .style_fmt()$note_label
  if (is.null(label)) {
    label <- "Note."
  }
  switch(
    label,
    "Note." = c(prefix = "note_prefix", emphasis = "note_prefix_emphasis"),
    "Note:" = c(
      prefix = "note_prefix_colon",
      emphasis = "note_prefix_colon_emphasis"
    ),
    NULL
  )
}

# What a note builder prepends: "Note. ", "Note: ", or "".
.note_prefix_text <- function() {
  keys <- .note_lead_keys()
  if (is.null(keys)) "" else spicy_str(keys[["prefix"]])
}

# The part the rich engines set in italics: "Note.", "Note:", or "".
.note_lead <- function() {
  keys <- .note_lead_keys()
  if (is.null(keys)) "" else spicy_str(keys[["emphasis"]])
}

# Open an automatic note with the lead-in in force (`.note_lead_keys()`).
# Each descriptive family calls it ONCE, on the note it assembles for every
# route (console, the rich engines, Excel, the clipboard, the note
# attribute), the way `table_regression()` and `table_continuous_lm()` open
# theirs. Nothing to say stays nothing: NULL or "" comes back as it went
# in, so a table with no disclosure prints no bare "Note.". A note the user
# typed takes the same lead-in in `.table_note()`, unless it opens with one.
.note_with_prefix <- function(note) {
  if (is.null(note) || !nzchar(note)) {
    return(note)
  }
  paste0(.note_prefix_text(), note)
}

# Split a rendered note into (emphasized lead-in, remainder), or NULL when
# the note does not open with the lead-in `lead` -- the one the note was
# built with, see `.note_lead_keys()`. The rich engines (tinytable, gt,
# flextable / Word, Excel) italicize the first element and leave the
# second in regular type -- none of them may re-type the lead-in or
# hardcode its length. An empty lead-in (`note_label = ""`, or a prefix
# removed through `options(spicy.labels)`) is no lead-in: it returns NULL,
# so no engine writes an empty emphasis.
.note_prefix_split <- function(note, lead = .note_lead()) {
  if (!nzchar(lead) || !startsWith(note, lead)) {
    return(NULL)
  }
  list(marker = lead, rest = substring(note, nchar(lead) + 1L))
}

# A note as one engine's markup: the lead-in and the rest escaped by
# `escape()` separately, the escaped lead-in wrapped by `emph()` (APA
# Manual 7 Section 7.14 and Chicago 18 paragraph 3.77 set it in italics).
# Splitting BEFORE escaping keeps the lead-in recognizable whatever
# characters it holds. A note that does not open with the lead-in is
# escaped whole, with no emphasis.
#
# The raw segments of the note (`.note_raw_apply()`, a note given in
# `I()`) are not escaped: their marks are removed, or kept for a later
# step when `keep` is TRUE.
.note_markup <- function(
  note,
  escape,
  emph,
  lead = .note_lead(),
  keep = FALSE
) {
  out <- function(x) {
    x <- .note_raw_apply(x, escape)
    if (keep) x else .note_plain(x)
  }
  split <- .note_prefix_split(note, lead)
  if (is.null(split)) {
    return(out(note))
  }
  paste0(emph(escape(split$marker)), out(split$rest))
}

# The same in markdown (gt's `md()`, tinytable's grid table), where the
# emphasis is `*...*`. CommonMark closes it only before a space or the
# end of the text, so a prefix with no space after it, or one with a
# space at either end, is left unmarked instead of being printed between
# two literal asterisks.
#
# The raw segments are markdown already: passed as they are.
.note_markdown <- function(note, escape = identity, lead = .note_lead()) {
  out <- function(x) .note_plain(.note_raw_apply(x, escape))
  split <- .note_prefix_split(note, lead)
  if (
    is.null(split) ||
      grepl("^\\s|\\s$", split$marker) ||
      (nzchar(split$rest) && !grepl("^\\s", split$rest))
  ) {
    return(out(note))
  }
  paste0("*", escape(split$marker), "*", out(split$rest))
}

# Pattern matching a "companion" column header -- a sub-column that only means
# something next to the estimate column it belongs to (SE, p, the CI spanner).
# `spicy_print_table()` uses it when a width split orphans such a column on a
# continuation panel, to name the estimand it belongs to.
#
# Built from the registry rather than typed out: the labels and the pattern
# that recognizes them must move together. The credible / confidence labels are
# the two the historical pattern covered; `header_ci_label_hdi` is deliberately
# NOT included, to keep today's behavior byte-for-byte.
#
# The coverage is matched as digits with at most one decimal MARK,
# because that is the whole of what `.ci_pct_display()` can write into
# the header it has to recognize -- `formatC(level * 100, format =
# "fg")` has no scientific branch, and the display layer only ever
# substitutes the single decimal point. `[0-9]+` alone missed every
# fractional level -- `97.5% CI` at `ci_level = 0.975` -- and an
# orphaned interval column silently kept its bare header instead of
# naming its carrier. The mark class covers the marks the package
# writes (decision 27): the period, the comma, and the Lancet midline
# dot (U+00B7). An exotic single-character mark outside the class
# degrades the same way any unrecognized header does: the orphan keeps
# its bare header.
.companion_header_pattern <- function() {
  ci_alt <- paste(
    vapply(
      c("header_ci_label_confidence", "header_ci_label_credible"),
      function(k) .escape_regex(spicy_str(k)),
      character(1)
    ),
    collapse = "|"
  )
  ci_pat <- spicy_fmt(
    "header_ci_spanner",
    "[0-9]+(?:[.,\u00B7][0-9]+)?",
    paste0("(?:", ci_alt, ")")
  )
  paste0(
    "^(",
    ci_pat,
    "|",
    .escape_regex(spicy_str("header_se")),
    "|",
    .escape_regex(spicy_str("header_p")),
    ")$"
  )
}
