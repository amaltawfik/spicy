# ---------------------------------------------------------------------------
# The French label set, read by `spicy_str()` under
# `options(spicy.language = "fr")`.
#
# PARTIAL BY DESIGN. A key absent from this table resolves to the English
# default (R/i18n.R), so a key added tomorrow can never leave a French table
# with a blank cell or an error. Five kinds of key are deliberately absent:
#
#   * the CONDITION-MESSAGE material. The registry excludes errors and
#     warnings on purpose (R/i18n.R: they are read by developers and quoted
#     in bug reports), but `note_model_prefix` slipped in under a `note_`
#     name and is in fact the lead line of a `spicy_abort()`
#     (regression_frame_geepack.R). Translating it puts a French head on an
#     English body -- "Modele 1 : `cluster` is not used ..." -- so it stays
#     English until the key is reclassified;
#   * the INTERNATIONAL TERMS OF ART, kept English by decision 38 because
#     translating a term the field reads in English helps nobody: "ES",
#     "hazard ratio", the "Hurdle" of a hurdle component (its parenthetical
#     is French), and "Array", which is an R class name and therefore falls
#     under the same policy as a frozen column name;
#   * the ones whose French IS the English -- "Total", "Variable", "M", "Min",
#     "Q1", "Test", "Phi", "Lambda", "AIC", "marginal", "Dispersion", the
#     "Note." prefix. Restating them here would only give them somewhere to
#     drift apart. `excel_sheet_continuous` ("Descriptives") is in this
#     group and is the one worth naming, because its four sibling sheet
#     names ARE translated and it reads like an oversight: it is not --
#     "Descriptives" is the French word too;
#   * the FROZEN ones: the mathematical glyphs (t, z, chi-squared, beta, R2),
#     the typographic markers (<NA>, the significance stars, the en dash of an
#     undefined cell) and the templates that are pure punctuation ("%s (%s)").
#     Notation is international; a glyph is not a word;
#   * the regression headers a reader of any language reads as written:
#     "B", "p", "AME", "OR", "HR" and their siblings. They are absent for
#     that reason, not because they name columns. The programmatic names
#     stay English in every language: `build_column_spec()`
#     (regression_render.R) takes a column's NAME from the English
#     registry and its HEADER from the language, so `as.data.frame()` and
#     `as_structured()` (its sub-columns too, "95% CI: LL") keep "SE",
#     "95% CI" and "Adj. R2" while a French reader sees "ES", "IC a 95 %"
#     over "LI" / "LS", and "R2 ajuste". The descriptive families split the
#     two the same way through their frozen keys (.CAT_KEY_*, .CON_KEY_*,
#     .LM_KEY_*). One boundary: an exponentiated header ("OR", "HR", ...)
#     and the t / z glyph are resolved in the model frame and reach the
#     column name as text, so translating one would first need the frame
#     to carry its key.
#
# TYPOGRAPHY. French sets a no-break space before ':' and ';'. It is written
# \u00A0, never as a literal: R/ is pure ASCII (the sentinel tools/
# ascii_sentinel.R fails the suite otherwise), and a raw U+00A0 is invisible
# in an editor, a diff and a review.
#
# HOLES. `spicy_fmt()` is untouched, so a template keeps the English hole
# ORDER unless the grammar forces otherwise -- in which case it uses the
# positional form (`%1$s`), as `header_ci_spanner`, `note_gloss_med_ci` and
# `note_smd_direction` do.
#
# This file is authored, not generated at build time. The fourteen
# terminology calls are settled (decision 38), and the set as a whole was
# read through and corrected on 2026-10-17 (issue #7; the marks are in
# dev/i18n_fr_review_marks.tsv).
# ---------------------------------------------------------------------------

.spicy_strings_fr <- c(
  # -- missing values: display level and disclosure notes ------------------
  row_missing_level = "(Manquant)",
  note_missing_removed = "Valeurs manquantes retir\u00E9es\u00A0: ",
  note_missing_item = "%2$d pour %1$s",
  note_declared_missing_removed = "Valeurs manquantes d\u00E9clar\u00E9es retir\u00E9es\u00A0: ",
  note_missing_rows_total = "\u00A0; %d lignes au total",
  note_rows_missing_weights = "Lignes retir\u00E9es pour valeur manquante sur %s\u00A0: %d.",
  note_rows_missing_removed = "Lignes retir\u00E9es pour valeur manquante\u00A0: %d.",
  note_mi_pooled = "Estimations combin\u00E9es sur %d jeux de donn\u00E9es imput\u00E9s (r\u00E8gles de Rubin).",
  note_mi_n_varies = "Le nombre d'observations varie d'un jeu de donn\u00E9es imput\u00E9 \u00E0 l'autre (%s). Le plus petit est affich\u00E9.",
  note_mi_nonconvergence = "Le mod\u00E8le n'a pas converg\u00E9 dans %d des %d jeux de donn\u00E9es imput\u00E9s.",
  note_mi_singular = "Ajustement singulier dans %d des %d jeux de donn\u00E9es imput\u00E9s\u00A0: la structure des effets al\u00E9atoires y est \u00E0 la fronti\u00E8re de l'espace des param\u00E8tres ou pr\u00E8s de celle-ci.",
  note_mi_r2 = "R\u00B2\u00A0: standardisation avant combinaison (van Ginkel 2020).",
  note_mi_no_r2 = "R\u00B2 non affich\u00E9\u00A0: la r\u00E8gle de combinaison ne vaut pas pour un mod\u00E8le avec d\u00E9calage (offset).",
  note_mi_no_adj_r2 = "R\u00B2 ajust\u00E9 non affich\u00E9\u00A0: le nombre d'observations ou les degr\u00E9s de libert\u00E9 r\u00E9siduels varient d'un jeu de donn\u00E9es imput\u00E9 \u00E0 l'autre.",
  note_mi_d1_few = "Statistique F partielle laiss\u00E9e vide\u00A0: trop peu de degr\u00E9s de libert\u00E9 en donn\u00E9es compl\u00E8tes pour le test combin\u00E9.",
  note_weights_fallback = "les poids",
  note_weighted_by = "Statistiques pond\u00E9r\u00E9es par %s.",
  note_sample_size_groups = "N\u00A0=\u00A0%s\u00A0: %s.",
  note_sample_size_unweighted = "N\u00A0=\u00A0%s (non pond\u00E9r\u00E9).",
  note_sample_size_groups_unweighted = "N\u00A0=\u00A0%s (non pond\u00E9r\u00E9)\u00A0: %s.",
  note_percent_column = "Pourcentages en colonne.",
  note_percent_row = "Pourcentages en ligne.",
  note_percent_row_svy = "Pourcentages en ligne estim\u00E9s sous le plan de sondage.",
  note_no_data = "Aucune donn\u00E9e pour %s.",
  note_no_data_in = "Aucune donn\u00E9e pour %s dans %s.",
  excel_sheet_regression = "R\u00E9gression",
  excel_sheet_categorical = "Cat\u00E9gorielles",
  excel_sheet_continuous_lm = "Mod\u00E8les lin\u00E9aires",
  excel_sheet_outcome = "Variable d\u00E9pendante",

  # -- table titles ---------------------------------------------------------
  title_categorical = "Tableau des variables cat\u00E9gorielles",
  title_categorical_by = "Tableau des variables cat\u00E9gorielles selon %s",
  title_continuous = "Statistiques descriptives",
  title_continuous_by = "Statistiques descriptives selon %s",
  title_continuous_lm_by = "Variables d\u00E9pendantes continues selon %s",
  title_continuous_lm_by_fallback = "Pr\u00E9dicteur",
  title_outcome = "Statistiques descriptives pour %s",
  title_freq = "Tableau de fr\u00E9quences\u00A0: %s",
  title_crosstab = "Tableau crois\u00E9\u00A0: %s%s%s",
  title_percent_row = " (% en ligne)",
  title_percent_column = " (% en colonne)",
  title_varlist = "vl\u00A0: %s",
  title_varlist_anonymous = "vl\u00A0: <donn\u00E9es>",
  title_varlist_empty = "vl\u00A0: (aucune colonne s\u00E9lectionn\u00E9e)",
  caption_word_table = "Tableau ",
  caption_word_sep = "\u00A0: ",

  # -- freq() and cross_tab(): headers, margin and block labels -------------
  header_category = "Cat\u00E9gorie",
  header_p_adj = "p aj.",
  label_values = "Valeurs",
  header_freq = "Eff.",
  header_percent = "Pourcentage",
  header_valid_percent = "Pourcentage valide",
  header_cum_percent = "Pourcentage cumul\u00E9",
  header_cum_valid_percent = "Pourcentage valide cumul\u00E9",
  row_valid = "Valide",
  row_missing_block = "Manquant",
  note_label = "Libell\u00E9\u00A0: %s",
  note_class = "Classe\u00A0: %s",
  note_data = "Donn\u00E9es\u00A0: %s",
  note_weight = "Pond\u00E9ration\u00A0: %s",
  note_weight_applied = "Pond\u00E9ration\u00A0: (appliqu\u00E9e)",
  note_weight_rescaled = " (normalis\u00E9e)",

  # -- table_categorical(): column headers ----------------------------------
  header_effect_size = "Taille d'effet",
  # No established French abbreviation (SPSS, jamovi and JASP spell it out), and the cell names the statistic (g, d, omega squared): the full word in both widths.
  header_effect_size_short = "Taille d'effet",

  # -- association measures -------------------------------------------------
  stat_cramer_v = "V de Cram\u00E9r",
  stat_gamma = "Gamma de Goodman-Kruskal",
  stat_tau_b = "Tau-b de Kendall",
  stat_tau_c = "Tau-c de Stuart",
  stat_somers_d = "D de Somers",

  # -- cross_tab() statistics note ------------------------------------------
  note_p_prefix_lt = "p\u00A0<\u00A0%s",
  note_p_prefix_eq = "p\u00A0=\u00A0%s",
  test_chisq = "\u03C7\u00B2(%s)\u00A0=\u00A0%s\u00A0; %s",
  note_chisq_simulated = " (simul\u00E9)",
  note_assoc_ci = "\u00A0; IC \u00E0 95\u00A0% [",
  note_yates_applied = "Correction de continuit\u00E9 de Yates appliqu\u00E9e.",
  note_stats_subtable = "Statistiques calcul\u00E9es sur le sous-tableau %dx%d apr\u00E8s suppression des lignes / colonnes vides.",
  note_warning_prefix = "Avertissement\u00A0: ",
  note_expected_lt5 = "%d cellule%s avec effectif th\u00E9orique\u00A0<\u00A05 (%s\u00A0%%).",
  note_expected_lt1 = "%d cellule%s avec effectif th\u00E9orique\u00A0<\u00A01.",
  note_min_expected = " Effectif th\u00E9orique minimal\u00A0=\u00A0%s",
  note_expected_advice = ". Envisagez %s ou d\u00E9finissez-le globalement via %s.",

  # -- standard-error and interval headers, shared by several families -----
  # Display only: a regression column keeps its English name, a
  # descriptive one its frozen key (see the policy above). The spanner
  # puts the interval word first: "IC a 95 %".
  header_se = "ES",
  header_ci_label_confidence = "IC",
  # Decision 53: "ICr", the abbreviation French trial methodology sets
  # against the frequentist "IC". "HDI" has no established French
  # abbreviation and stays English.
  header_ci_label_credible = "ICr",
  header_ci_spanner = "%2$s \u00E0 %1$s\u00A0%%",
  header_ci_ll = "LI",
  header_ci_ul = "LS",
  # Display only: the column names of as.data.frame() keep "%s: %s"
  # (.spicy_fmt_en()).
  header_model_prefixed = "%s\u00A0: %s",

  # -- table_regression(): column headers -----------------------------------
  header_events_n = "\u00C9v\u00E9nements/total",
  header_estimate = "Estimation",
  label_outcome_measure = "%s (%s)",
  header_df = "ddl",
  header_statistic = "Statistique",

  # -- table_regression(): fit-statistic row labels -------------------------
  fitstat_adj_r2 = "R\u00B2 ajust\u00E9",
  fitstat_adj_r2_qualified = "R\u00B2 ajust\u00E9 (%s)",
  fitstat_n_events = "Nombre d'\u00E9v\u00E9nements",
  fitstat_n_groups = "Groupes (%s)",
  label_weighted_n = "n pond\u00E9r\u00E9",
  label_r2_within = "intra",
  label_r2_between = "inter",
  label_r2_overall = "global",
  label_r2_conditional = "conditionnel",
  label_r2_deviance = "d\u00E9viance",
  label_r2_robust = "robuste",
  fitstat_phi = "\u03C6 (pr\u00E9cision)",
  fitstat_nu = "\u03BD (d\u00E9passement)",
  fitstat_delta = "\u03B4 (dispersion NB1)",
  fitstat_scale = "\u00C9chelle",
  fitstat_max_cluster_size = "Taille max. de grappe",
  fitstat_n_outliers = "Valeurs aberrantes (poids\u00A0<\u00A0%s)",
  fitstat_n_outliers_mixed = "Valeurs aberrantes (poids sous le seuil de chaque ajustement)",
  fitstat_deviance = "D\u00E9viance",
  fitstat_log_lik = "Log-vraisemblance",
  fitstat_concordance = "Concordance",
  fitstat_eff_p = "Nombre effectif de param\u00E8tres",
  fitstat_f_change = "F (variation)",
  fitstat_wald_f_change = "F de Wald (variation)",
  fitstat_wald_chi2_change = "\u03C7\u00B2 de Wald (variation)",
  fitstat_p_change = "p (variation)",

  # -- table_regression(): subordinate block captions -----------------------
  label_block_thresholds = "Seuils",
  label_block_non_proportional = "Effets non proportionnels",
  label_block_scale_effects = "Effets d'\u00E9chelle",
  label_block_smooth_terms = "Termes liss\u00E9s (ddl effectifs)",
  label_block_random_effects = "Effets al\u00E9atoires",
  label_block_re_zero_inflation = "Effets al\u00E9atoires, inflation de z\u00E9ros",
  label_block_re_zero_hurdle_zero = "Effets al\u00E9atoires, hurdle (z\u00E9ro), Pr(y\u00A0=\u00A00)",
  label_block_re_dispersion = "Effets al\u00E9atoires, dispersion",
  label_block_re_precision = "Effets al\u00E9atoires, pr\u00E9cision",
  label_block_zero_inflation = "Inflation de z\u00E9ros",
  label_block_zero_hurdle = "Hurdle (z\u00E9ro), Pr(y\u00A0>\u00A00)",
  label_block_zero_hurdle_zero = "Hurdle (z\u00E9ro), Pr(y\u00A0=\u00A00)",
  label_block_precision = "Pr\u00E9cision",
  label_block_error_terms = "Termes d'erreur",
  label_block_random_coefficients = "Coefficients al\u00E9atoires",
  label_error_sigma = "erreur du r\u00E9sultat",
  label_error_rho = "corr\u00E9lation des erreurs",
  label_error_lambda = "inverse du ratio de Mills",
  label_re_lag = "retard %s",
  label_re_range = "Port\u00E9e",
  label_re_smoothness = "R\u00E9gularit\u00E9",
  label_equation_selection = "s\u00E9lection",
  label_equation_outcome = "r\u00E9sultat",
  label_block_alternative_invariant = "Toutes les alternatives",
  label_block_header = "%s\u00A0:",
  label_interaction_sep = " \u00D7 ",
  label_ref_annotation = "%s [r\u00E9f.\u00A0: %s]",
  label_ref = "(r\u00E9f.)",
  note_reference_categories = "Modalit\u00E9s de r\u00E9f\u00E9rence\u00A0: %s.",
  note_reference_categories_sep = "\u00A0; ",
  note_reference_outcome = "Cat\u00E9gorie de r\u00E9f\u00E9rence de la variable d\u00E9pendante\u00A0: %s.",
  note_reference_alternative = "Alternative de r\u00E9f\u00E9rence\u00A0: %s.",
  note_poly_trends_singular = "Facteur ordonn\u00E9 %s\u00A0: tendances polynomiales (%s).",
  note_poly_trends_plural = "Facteurs ordonn\u00E9s %s\u00A0: tendances polynomiales (%s).",
  note_sum_coding_one = "%s\u00A0: chaque coefficient compare sa modalit\u00E9 \u00E0 %s des modalit\u00E9s (codage \u00E0 somme nulle). La modalit\u00E9 %s n'a pas de coefficient.",
  note_sum_coding_many = "%s\u00A0: chaque coefficient compare sa modalit\u00E9 \u00E0 %s des modalit\u00E9s de son facteur (codage \u00E0 somme nulle). Modalit\u00E9s sans coefficient\u00A0: %s.",
  note_sum_coding_mean = "la moyenne",
  note_sum_coding_geometric_mean = "la moyenne g\u00E9om\u00E9trique",
  note_sum_coding_reference = "%s pour %s\u00A0: par rapport \u00E0 %s.",
  note_contrasts_one = "%s\u00A0: chaque coefficient est un contraste du codage pos\u00E9 sur ce facteur.",
  note_contrasts_one_named = "%s\u00A0: chaque coefficient est un contraste du codage pos\u00E9 sur ce facteur (%s).",
  note_contrasts_many = "%s\u00A0: chaque coefficient est un contraste du codage pos\u00E9 sur son facteur.",
  note_contrasts_many_named = "%s\u00A0: chaque coefficient est un contraste du codage pos\u00E9 sur son facteur (%s).",
  note_poly_degree_linear = "lin\u00E9aire",
  note_poly_degree_quadratic = "quadratique",
  note_poly_degree_cubic = "cubique",
  note_poly_degree_quartic = "quartique",
  note_poly_degree_quintic = "quintique",
  note_poly_degree_sextic = "sextique",
  note_poly_degree_generic = "degr\u00E9 %d",
  cell_yes = "Oui",
  cell_no = "Non",
  label_block_fixed_effects = "Effets fixes",
  row_outcome = "Variable d\u00E9pendante",

  # -- table_regression(): subordinate block footers ------------------------
  note_thresholds_rows_gloss = "%s\u00A0: points de coupure entre les modalit\u00E9s de r\u00E9ponse sur l'\u00E9chelle latente",
  note_thresholds_opposite_gloss = "%s\u00A0: points de coupure entre les modalit\u00E9s de r\u00E9ponse sur l'\u00E9chelle latente, de signe oppos\u00E9",
  note_thresholds_structured_gloss = "%s\u00A0: points de coupure entre les modalit\u00E9s de r\u00E9ponse sur l'\u00E9chelle latente ou distances qui les situent",
  note_thresholds_scale_suffix = " (%s, non exponenti\u00E9s)",
  note_scale_log_odds = "\u00E9chelle logit",
  note_scale_log_cumhazard = "\u00E9chelle du log-risque cumul\u00E9",
  note_scale_link = "\u00E9chelle du lien",
  note_thresholds_compact = "%s\u00A0: %s.",
  note_link_parameter_se = "Lien\u00A0: %s, param\u00E8tre estim\u00E9 \u03BB\u00A0=\u00A0%s (erreur standard\u00A0=\u00A0%s).",
  note_link_parameter = "Lien\u00A0: %s, param\u00E8tre estim\u00E9 \u03BB\u00A0=\u00A0%s.",
  note_npo_direction = "Les effets non proportionnels ont le signe des autres coefficients, \u00E0 l'oppos\u00E9 des d\u00E9placements de seuil que le mod\u00E8le estime\u00A0: un effet positif rend les cat\u00E9gories sup\u00E9rieures plus probables.",
  note_npo_direction_alone = "Les effets non proportionnels ont le signe oppos\u00E9 aux d\u00E9placements de seuil que le mod\u00E8le estime\u00A0: un effet positif rend les cat\u00E9gories sup\u00E9rieures plus probables.",
  note_npo_direction_structured = "Les effets non proportionnels ont le signe oppos\u00E9 aux effets sur les param\u00E8tres de seuil que le mod\u00E8le estime\u00A0: un effet positif abaisse un seuil ou r\u00E9duit un espacement.",
  note_extended_support = "Les coefficients portent sur le param\u00E8tre de position de la variable latente (non censur\u00E9e).",
  note_extended_support_nu = "Param\u00E8tre de d\u00E9passement \u03BD fix\u00E9 \u00E0 %s.",
  note_scale_effects_gloss = "%s\u00A0: effets des covariables sur le logarithme de l'\u00E9cart-type de la r\u00E9ponse latente",
  note_scale_effects_not_exp = " (\u00E9chelle logarithmique, non exponenti\u00E9s\u00A0: leur exponentielle est un rapport d'\u00E9carts-types latents, pas un rapport de cotes)",
  note_error_terms_gloss = "%s\u00A0: %s.",
  note_error_sigma_def = "%s, \u00E9cart-type de l'erreur du r\u00E9sultat",
  note_error_rho_def = "%s, corr\u00E9lation des erreurs de la s\u00E9lection et du r\u00E9sultat",
  note_error_lambda_def = "%s, coefficient de l'inverse du ratio de Mills, qui estime %s",
  note_error_two_step = "Dans un ajustement en deux \u00E9tapes, %s et %s sont d\u00E9duits des estimations et n'ont pas d'erreur standard.",
  note_error_iv_def = "iv, coefficient de la valeur inclusive (logsum) d'un nid, 1 pour des erreurs ind\u00E9pendantes",
  note_error_sp_def = "sp, \u00E9chelle des erreurs d'une alternative, 1 pour %s",
  note_error_sig_def = "sig, variation de l'\u00E9chelle des erreurs pour une unit\u00E9 de la variable",
  note_error_probit_def = "\u00E9l\u00E9ments du facteur de Cholesky de la matrice de covariance des erreurs, en diff\u00E9rences par rapport \u00E0 %s",
  note_aux_held = "%s fix\u00E9 \u00E0 %s",
  label_random_law_normal = "loi normale",
  label_random_law_lognormal = "loi log-normale, param\u00E8tres de son logarithme",
  label_random_law_censored = "loi normale censur\u00E9e \u00E0 0, param\u00E8tres avant censure",
  label_random_law_uniform = "loi uniforme, sd\u00A0: demi-\u00E9tendue",
  label_random_law_triangular = "loi triangulaire, sd\u00A0: demi-\u00E9tendue",
  label_random_law_uniform_zero = "loi uniforme de 0 \u00E0 2B",
  label_random_law_triangular_zero = "loi triangulaire de 0 \u00E0 2B",
  note_random_sd_def = "sd, \u00E9cart-type, de signe arbitraire",
  note_random_chol_def = "chol, \u00E9l\u00E9ments du facteur de Cholesky de leur matrice de covariance",
  note_random_exp = "Pour un coefficient al\u00E9atoire, la colonne %s donne l'exponentielle de sa moyenne.",
  note_outcome_observed = "R\u00E9sultat observ\u00E9 pour %s sur %s.",
  note_outcome_equation_probit = "\u00C9quation de r\u00E9sultat\u00A0: probit.",
  note_smooth_terms_gloss = "Termes liss\u00E9s\u00A0: degr\u00E9s de libert\u00E9 effectifs et test approch\u00E9 de chaque terme.",
  note_smooth_terms_gloss_edf = "Termes liss\u00E9s\u00A0: degr\u00E9s de libert\u00E9 effectifs.",
  note_smooth_terms_robust = "Le test des termes liss\u00E9s n'est pas calcul\u00E9 sous une variance robuste.",
  note_re_line_lrt = "%s\u00A0: %s.",
  note_re_lrt = "test du rapport de vraisemblance contre la %s, \u03C7\u0304\u00B2(%d)\u00A0=\u00A0%s\u00A0; p\u00A0%s",
  note_smooths = "Termes liss\u00E9s",
  note_smooths_null_linear = "partie lin\u00E9aire de ces termes",
  note_smooths_null_other = "partie non p\u00E9nalis\u00E9e de ces termes",
  note_smooths_null_none = "r\u00E9gression sans ces termes",
  note_re_null_with_smooths = "%s avec les termes liss\u00E9s",
  note_re_null_linear = "r\u00E9gression lin\u00E9aire",
  note_re_null_logistic = "r\u00E9gression logistique",
  note_re_null_poisson = "r\u00E9gression de Poisson",
  note_re_null_binomial = "r\u00E9gression binomiale",
  note_re_null_cloglog = "r\u00E9gression log-log compl\u00E9mentaire",
  note_re_null_log_binomial = "r\u00E9gression log-binomiale",
  note_re_null_gaussian = "r\u00E9gression gaussienne",
  note_re_null_inverse_gaussian = "r\u00E9gression gaussienne inverse",
  note_re_null_nb = "r\u00E9gression binomiale n\u00E9gative",
  note_re_null_nb1 = "r\u00E9gression binomiale n\u00E9gative (NB1)",
  note_re_null_beta = "r\u00E9gression b\u00EAta",
  note_re_null_tweedie = "r\u00E9gression de Tweedie",
  note_re_null_gamma = "r\u00E9gression gamma",
  note_re_null_nb12 = "r\u00E9gression binomiale n\u00E9gative (NB1-NB2)",
  note_re_null_beta_binomial = "r\u00E9gression b\u00EAta-binomiale",
  note_re_null_ordered_beta = "r\u00E9gression b\u00EAta ordonn\u00E9e",
  note_re_null_compois = "r\u00E9gression de Conway-Maxwell-Poisson",
  note_re_null_combinomial = "r\u00E9gression binomiale de Conway-Maxwell",
  note_re_null_genpois = "r\u00E9gression de Poisson g\u00E9n\u00E9ralis\u00E9e",
  note_re_null_bell = "r\u00E9gression de Bell",
  note_re_null_lognormal = "r\u00E9gression log-normale",
  note_re_null_student_t = "r\u00E9gression t de Student",
  note_re_null_skewnormal = "r\u00E9gression normale asym\u00E9trique",
  note_re_null_truncated_poisson = "r\u00E9gression de Poisson tronqu\u00E9e en z\u00E9ro",
  note_re_null_truncated_nb = "r\u00E9gression binomiale n\u00E9gative tronqu\u00E9e en z\u00E9ro",
  note_re_null_truncated_nb1 = "r\u00E9gression binomiale n\u00E9gative (NB1) tronqu\u00E9e en z\u00E9ro",
  note_re_null_truncated_compois = "r\u00E9gression de Conway-Maxwell-Poisson tronqu\u00E9e en z\u00E9ro",
  note_re_null_truncated_genpois = "r\u00E9gression de Poisson g\u00E9n\u00E9ralis\u00E9e tronqu\u00E9e en z\u00E9ro",
  note_re_null_negative_binomial = "r\u00E9gression binomiale n\u00E9gative (\u03B8\u00A0=\u00A0%s)",
  # Comme le pont des titres : "Regression a logit cumulatif".
  note_re_null_cumulative = "r\u00E9gression \u00E0 %s cumulatif",
  note_re_null_cumulative_cloglog = "r\u00E9gression \u00E0 log-log compl\u00E9mentaire cumulatif",
  note_re_null_cumulative_loglog = "r\u00E9gression \u00E0 log-log cumulatif",
  note_re_null_family = "r\u00E9gression %s",
  note_re_null_hurdle = "r\u00E9gression %s (mod\u00E8le hurdle)",
  note_re_null_zero_inflated = "r\u00E9gression %s (inflation de z\u00E9ros)",
  note_re_test_lrt = "Valeurs\u00A0p des effets al\u00E9atoires\u00A0: test du rapport de vraisemblance contre la structure al\u00E9atoire r\u00E9duite, loi de r\u00E9f\u00E9rence \u03C7\u0304\u00B2 (m\u00E9lange de khi-deux).",
  note_re_test_smooth = "Valeurs\u00A0p des termes liss\u00E9s\u00A0: test du rapport de vraisemblance contre la partie non p\u00E9nalis\u00E9e du terme, loi de r\u00E9f\u00E9rence \u03C7\u0304\u00B2 (m\u00E9lange de khi-deux).",
  note_re_test_rlrt = "Valeur\u00A0p des effets al\u00E9atoires\u00A0: test exact du rapport de vraisemblance restreinte (distribution nulle simul\u00E9e).",
  note_re_profile_ci = "Composantes de la variance des effets al\u00E9atoires\u00A0: IC par vraisemblance profil\u00E9e\u00A0; pas d'erreur standard (intervalles asym\u00E9triques).",
  note_re_profile_reml = "Pour un ajustement REML, le profil est celui du crit\u00E8re ML.",
  note_re_apvar_not_pd = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: la matrice de covariance approch\u00E9e des param\u00E8tres de variance n'est pas d\u00E9finie positive.",
  note_glmer_no_hessian = "Erreurs standards des coefficients calcul\u00E9es en tenant les variances des effets al\u00E9atoires pour connues (ajustement sans matrice hessienne).",
  note_re_se_unavailable_dispersion = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: le mod\u00E8le a un param\u00E8tre de dispersion estim\u00E9.",
  note_re_se_unavailable_hessian = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: la hessienne de la d\u00E9viance n'est pas d\u00E9finie positive.",
  note_re_se_unavailable_structure = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: ils ne sont pas calcul\u00E9s pour cette structure de covariance.",
  note_re_se_unavailable_moments = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: ces composantes sont estim\u00E9es par la m\u00E9thode des moments.",
  note_re_se_unavailable_imputed = "Erreur standard et IC des composantes de la variance des effets al\u00E9atoires indisponibles\u00A0: ces composantes sont des moyennes sur les jeux de donn\u00E9es imput\u00E9s.",
  note_plm_omitted = "Coefficients non estim\u00E9s (aucune variation au sein de %s)\u00A0: %s.",
  note_plm_fd_gaps = "Premi\u00E8res diff\u00E9rences prises entre p\u00E9riodes observ\u00E9es successives\u00A0: le panel pr\u00E9sente des trous dans le temps au sein de %s.",
  note_re_covariance = "Covariance des effets al\u00E9atoires (%s)\u00A0: %s.",
  note_singular_mixed = "Ajustement singulier\u00A0: la structure des effets al\u00E9atoires est \u00E0 la fronti\u00E8re de l'espace des param\u00E8tres ou pr\u00E8s de celle-ci (une variance de 0 ou une corr\u00E9lation \u00E0 sa limite)\u00A0; l'erreur standard de Wald et l'IC des composantes de la variance sont omis.",
  note_singular_mixed_fit = "Ajustement singulier\u00A0: la structure des effets al\u00E9atoires est \u00E0 la fronti\u00E8re de l'espace des param\u00E8tres ou pr\u00E8s de celle-ci (une variance de 0 ou une corr\u00E9lation \u00E0 sa limite).",
  note_penalized = "Estimations p\u00E9nalis\u00E9es (p\u00E9nalit\u00E9\u00A0: %s).",
  note_penalized_fit_stats = "Statistiques d'ajustement du mod\u00E8le p\u00E9nalis\u00E9\u00A0: log-vraisemblance sans le terme de p\u00E9nalit\u00E9, degr\u00E9s de libert\u00E9 effectifs.",
  note_penalty_nonlinear = "non lin\u00E9aire %s",
  note_penalty_nonlinear_interaction = "interaction non lin\u00E9aire %s",
  note_nested_ml_refit = "Les statistiques de variation sont calcul\u00E9es \u00E0 partir de mod\u00E8les r\u00E9estim\u00E9s par maximum de vraisemblance et ne correspondent pas n\u00E9cessairement aux \u00E9carts entre les crit\u00E8res REML affich\u00E9s.",
  note_nested_pairwise = "Chaque statistique de variation compare un mod\u00E8le au pr\u00E9c\u00E9dent.",
  note_nested_pooled = "Test de variation\u00A0: test de Wald D1 des coefficients ajout\u00E9s, sur les jeux de donn\u00E9es imput\u00E9s.",
  note_nested_gam = "Test de variation d'un mod\u00E8le additif\u00A0: approch\u00E9, sur la diff\u00E9rence des degr\u00E9s de libert\u00E9 effectifs.",
  note_component_gloss_zero_inflation = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: logarithme de la cote d'un z\u00E9ro structurel (exc\u00E9dentaire).",
  note_component_gloss_dispersion = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: \u00E9chelle logarithmique.",
  note_component_gloss_precision = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: \u00E9chelle %s.",
  note_component_scale_log = "logarithmique",
  note_component_scale_identity = "identit\u00E9",
  note_component_scale_sqrt = "de la racine carr\u00E9e",
  note_component_gloss_hurdle_binomial = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: logarithme de la cote d'un effectif non nul.",
  note_component_gloss_hurdle_zero = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: logarithme de la cote d'un effectif nul.",
  note_component_gloss_hurdle_zero_continuous = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: logarithme de la cote d'un z\u00E9ro.",
  note_component_gloss_hurdle_censored = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: loi %s censur\u00E9e \u00E0 droite sur l'\u00E9chelle logarithmique.",
  note_component_dist_poisson = "de Poisson",
  note_component_dist_negbin = "binomiale n\u00E9gative",
  note_component_dist_geometric = "g\u00E9om\u00E9trique",
  note_component_gloss_zero_inflation_link = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: probabilit\u00E9 d'un z\u00E9ro structurel (exc\u00E9dentaire) sur l'\u00E9chelle %s.",
  note_component_gloss_hurdle_binomial_link = "Composante \u00AB\u00A0%s\u00A0\u00BB\u00A0: probabilit\u00E9 d'un effectif non nul sur l'\u00E9chelle %s.",
  note_component_exp_or = "Coefficients exponenti\u00E9s et affich\u00E9s en rapports de cotes.",
  note_component_not_exp = "Les lignes des composantes restent sur l'\u00E9chelle du lien (non exponenti\u00E9es).",
  note_rank_deficient = "Mod\u00E8le de rang incomplet\u00A0: les coefficients \u00E9cart\u00E9s sont affich\u00E9s sous la forme %s.",
  note_rank_kept = "Mod\u00E8le de rang incomplet\u00A0: les estimations des pr\u00E9dicteurs colin\u00E9aires sont une solution parmi d'autres.",
  note_nonconvergence = "Probl\u00E8me de convergence du mod\u00E8le\u00A0: %s. Les estimations sont les valeurs auxquelles l'optimiseur s'est arr\u00EAt\u00E9, et non celles d'un ajustement ayant converg\u00E9.",
  note_nonconvergence_hessian = "matrice hessienne non d\u00E9finie positive",
  note_nonconvergence_code = "l'optimiseur a renvoy\u00E9 le code %s",
  note_nonconvergence_iterations = "limite d'it\u00E9rations atteinte",
  note_nonconvergence_evaluations = "limite d'\u00E9valuations de la fonction atteinte",
  note_nonconvergence_gradient = "gradient non nul au point d'arr\u00EAt",
  note_nonconvergence_distance = "gradient non nul au point d'arr\u00EAt, jusqu'\u00E0 %s\u00A0%% d'une erreur standard avant le maximum",
  note_nonconvergence_flag = "l'algorithme d'ajustement n'a pas converg\u00E9",
  note_nonconvergence_sep = "\u00A0; ",
  note_nonconvergence_fit_stats = "Les statistiques d'ajustement sont elles aussi calcul\u00E9es \u00E0 ce point d'arr\u00EAt.",
  note_icc_multi_group = "L'ICC n'est pas rapport\u00E9\u00A0: plusieurs facteurs de groupement d\u00E9finissent plusieurs ICC.",
  note_gee_corstr_alpha = "Corr\u00E9lation de travail GEE\u00A0: %s (alpha\u00A0=\u00A0%s).",
  note_gee_corstr_params = "Corr\u00E9lation de travail GEE\u00A0: %s (%d param\u00E8tres de corr\u00E9lation).",
  note_gee_corstr_plain = "Corr\u00E9lation de travail GEE\u00A0: %s.",
  note_gee_structure_independence = "ind\u00E9pendance",
  note_gee_structure_exchangeable = "\u00E9changeable",
  note_gee_structure_ar1 = "AR(1)",
  note_gee_structure_unstructured = "non structur\u00E9e",
  note_gee_structure_fixed = "fix\u00E9e",
  note_gee_structure_userdefined = "d\u00E9finie par l'utilisateur",
  note_mmrm_cov = "Covariance intra-individuelle (%s)\u00A0: %s, %s, %s.",
  note_mmrm_cov_grouped = "Covariance intra-individuelle (%s)\u00A0: %s, %s, %s, distincte pour chaque modalit\u00E9 de %s.",
  note_cov_params = "%d param\u00E8tres",
  note_cov_param_one = "1 param\u00E8tre",
  note_cov_structure_toep = "de Toeplitz",
  note_cov_structure_toeph = "de Toeplitz h\u00E9t\u00E9rog\u00E8ne",
  note_cov_structure_ar1 = "autor\u00E9gressive de premier ordre",
  note_cov_structure_ar1h = "autor\u00E9gressive de premier ordre h\u00E9t\u00E9rog\u00E8ne",
  note_cov_structure_ad = "d'ant\u00E9d\u00E9pendance",
  note_cov_structure_adh = "d'ant\u00E9d\u00E9pendance h\u00E9t\u00E9rog\u00E8ne",
  note_cov_structure_cs = "\u00E0 sym\u00E9trie compos\u00E9e",
  note_cov_structure_csh = "\u00E0 sym\u00E9trie compos\u00E9e h\u00E9t\u00E9rog\u00E8ne",
  note_cov_structure_sp_exp = "exponentielle spatiale",
  note_cov_structure_sp_gau = "gaussienne spatiale",
  note_cov_structure_car1 = "autor\u00E9gressive de premier ordre en temps continu",
  note_cov_structure_arma = "autor\u00E9gressive \u00E0 moyenne mobile",
  note_cov_structure_lin = "lin\u00E9aire spatiale",
  note_cov_structure_ratio = "quadratique rationnelle spatiale",
  note_cov_structure_spher = "sph\u00E9rique spatiale",
  note_cov_structure_diag = "diagonale h\u00E9t\u00E9rog\u00E8ne",
  note_cov_structure_homdiag = "diagonale homog\u00E8ne",
  note_cov_structure_matern = "de Mat\u00E9rn, corr\u00E9lation proportionnelle \u00E0 (d/r)^\u03BD K_\u03BD(d/r) (d distance, r port\u00E9e, \u03BD r\u00E9gularit\u00E9)",
  note_cov_structure_rr = "de rang r\u00E9duit (rang %d)",
  note_cov_structure_propto = "proportionnelle \u00E0 une matrice donn\u00E9e",
  note_cov_structure_scaled = "matrice donn\u00E9e multipli\u00E9e par \u03C3\u00B2",
  note_cov_structure_equalto = "\u00E9gale \u00E0 une matrice donn\u00E9e (non estim\u00E9e)",
  note_cov_corr_exp = "%s, corr\u00E9lation exp(\u2212distance/port\u00E9e)",
  note_cov_corr_gau = "%s, corr\u00E9lation exp(\u2212(distance/port\u00E9e)\u00B2)",
  note_robust_estimator = "Estimateur\u00A0: %s.",
  note_vglm_predictors = "Famille %s. Les lignes sont group\u00E9es par pr\u00E9dicteur lin\u00E9aire.",
  note_vglm_predictor = "Famille %s. Pr\u00E9dicteur lin\u00E9aire\u00A0: %s.",
  note_vglm_not_exp = "Les coefficients de %s restent sur l'\u00E9chelle de leur pr\u00E9dicteur lin\u00E9aire.",
  note_vglm_intercepts_gloss = "%s\u00A0: les constantes, une par paire de cat\u00E9gories adjacentes",
  note_vglm_ordinal_up = "Un coefficient positif augmente le %s de %s, ce qui rend les cat\u00E9gories sup\u00E9rieures plus probables.",
  note_vglm_ordinal_down = "Un coefficient positif augmente le %s de %s, ce qui rend les cat\u00E9gories inf\u00E9rieures plus probables.",
  note_vglm_scale_logit = "logit",
  note_vglm_scale_probit = "probit",
  note_vglm_scale_cloglog = "log-log compl\u00E9mentaire",
  note_vglm_scale_cauchit = "cauchit",
  note_vglm_scale_log = "logarithme",
  note_robust_psi = "fonction psi %s",
  note_robust_efficiency = "efficacit\u00E9 de %s",
  note_robust_breakdown = "point de rupture de %s",
  note_robust_tuning = "constante de r\u00E9glage %s",
  note_robust_x_weights = "observations aussi pond\u00E9r\u00E9es dans l'espace des covariables",
  psi_name_bisquare = "bicarr\u00E9e",
  psi_name_lqq = "LQQ",
  psi_name_optimal = "optimale",
  psi_name_hampel = "de Hampel",
  psi_name_ggw = "GGW",
  psi_name_welsh = "de Welsh",
  psi_name_huber = "de Huber",
  note_survival_concordance_se = "Concordance C\u00A0=\u00A0%s (erreur standard\u00A0=\u00A0%s)",
  note_survival_concordance = "Concordance C\u00A0=\u00A0%s",
  note_survival_distribution = "Distribution\u00A0: %s",
  note_survival_scale = "\u00E9chelle\u00A0=\u00A0%s",
  note_survival_sep = "\u00A0; ",
  note_reg_weights = "Pond\u00E9ration\u00A0: %s.",
  note_reg_offset = "D\u00E9calage (offset)\u00A0: %s.",
  note_reg_offset_in = "D\u00E9calage (offset)\u00A0: %s, dans %s.",
  note_offset_predictor = "le pr\u00E9dicteur lin\u00E9aire %s",
  note_offset_predictors = "les pr\u00E9dicteurs lin\u00E9aires %s",
  note_offset_scale = "le logarithme de l'\u00E9cart-type de la r\u00E9ponse latente",
  note_offset_component = "la composante \u00AB\u00A0%s\u00A0\u00BB",
  note_offset_parameter = "La valeur de %s est donn\u00E9e pour un d\u00E9calage (offset) de 0.",
  note_reg_weights_unnamed = "Ajustement pond\u00E9r\u00E9.",
  note_reg_offset_unnamed = "Ajustement avec d\u00E9calage (offset).",
  note_reg_offset_unnamed_in = "Ajustement avec d\u00E9calage (offset) dans %s.",
  note_choice_weights_rescaled = "Les poids sont ramen\u00E9s \u00E0 une moyenne de 1.",
  note_choice_weights_unweighted_info = "Les erreurs standards reposent sur l'information de Fisher non pond\u00E9r\u00E9e et sont approch\u00E9es.",

  # -- table_regression(): the absolute survival estimands ------------------
  header_risk_diff = "dRisque (%s)",
  header_risk_diff_no_horizon = "dRisque",
  note_estimand_rmst = "dRMST\u00A0=\u00A0diff\u00E9rence de temps de survie moyen restreint sur [0\u00A0; %s]",
  note_estimand_risk_diff = "dRisque\u00A0=\u00A0diff\u00E9rence d'incidence cumul\u00E9e \u00E0 %s",
  note_estimand_sep = "\u00A0; ",
  note_estimand_method = "\u00A0; ajust\u00E9e par g-computation \u00E0 partir du mod\u00E8le estim\u00E9, erreurs standards par bootstrap non param\u00E9trique (%s r\u00E9plications).",
  note_estimand_method_stratified = "\u00A0; ajust\u00E9e par g-computation \u00E0 partir du mod\u00E8le estim\u00E9 (risques de base par strate), erreurs standards par bootstrap non param\u00E9trique (%s r\u00E9plications).",
  note_estimand_method_design = "\u00A0; ajust\u00E9e par g-computation \u00E0 partir du mod\u00E8le estim\u00E9, erreurs standards par poids de r\u00E9plication du plan de sondage (%s r\u00E9plications).",
  note_estimand_method_design_stratified = "\u00A0; ajust\u00E9e par g-computation \u00E0 partir du mod\u00E8le estim\u00E9 (risques de base par strate), erreurs standards par poids de r\u00E9plication du plan de sondage (%s r\u00E9plications).",
  note_estimand_transform = " Diff\u00E9rence pour un pr\u00E9dicteur transform\u00E9\u00A0: pour une unit\u00E9 de plus de la variable elle-m\u00EAme.",
  note_estimand_skipped_terms = " Pas de diff\u00E9rence pour %s\u00A0: l'effet d'une unit\u00E9 de plus de la variable n'est pas d\u00E9fini.",

  # -- the abbreviations of a table note ------------------------------------
  # "hazard ratio" is absent: a term of art the field reads in English
  # (decision 38), as "minimum" and "maximum" are absent because the
  # French word is the English one.
  abbrev_mean = "moyenne",
  abbrev_sd = "\u00E9cart-type",
  abbrev_se = "erreur standard",
  abbrev_median = "m\u00E9diane",
  abbrev_iqr = "\u00E9cart interquartile",
  abbrev_q1 = "premier quartile",
  abbrev_q3 = "troisi\u00E8me quartile",
  abbrev_ci = "intervalle de confiance",
  abbrev_ci_mean = "intervalle de confiance de la moyenne",
  abbrev_cri = "intervalle de cr\u00E9dibilit\u00E9",
  abbrev_hdi = "intervalle de plus haute densit\u00E9",
  abbrev_ll = "limite inf\u00E9rieure",
  abbrev_ul = "limite sup\u00E9rieure",
  abbrev_b = "coefficient de r\u00E9gression non standardis\u00E9",
  abbrev_beta = "coefficient standardis\u00E9",
  abbrev_or = "rapport de cotes",
  abbrev_irr = "rapport de taux d'incidence",
  abbrev_rr = "risque relatif",
  abbrev_mr = "rapport de moyennes",
  abbrev_tr = "rapport de temps",
  abbrev_exp_b = "coefficient exponenti\u00E9",
  abbrev_change = "variation",
  abbrev_aic = "crit\u00E8re d'information d'Akaike",
  abbrev_aicc = "crit\u00E8re d'information d'Akaike corrig\u00E9 pour les petits \u00E9chantillons",
  abbrev_bic = "crit\u00E8re d'information bay\u00E9sien",
  abbrev_icc = "coefficient de corr\u00E9lation intraclasse",
  abbrev_rmse = "racine de l'erreur quadratique moyenne",
  abbrev_qic = "crit\u00E8re de quasi-vraisemblance sous le mod\u00E8le d'ind\u00E9pendance",
  abbrev_qicu = "crit\u00E8re de quasi-vraisemblance sous le mod\u00E8le d'ind\u00E9pendance, p\u00E9nalis\u00E9 par le nombre de param\u00E8tres",
  abbrev_elpd = "densit\u00E9 pr\u00E9dictive ponctuelle logarithmique esp\u00E9r\u00E9e",
  abbrev_loo = "validation crois\u00E9e par exclusion d'une observation",
  abbrev_looic = "crit\u00E8re d'information de la validation crois\u00E9e par exclusion d'une observation",
  abbrev_waic = "crit\u00E8re d'information largement applicable",
  abbrev_sigma = "\u00E9cart-type",
  abbrev_rho = "corr\u00E9lation",
  abbrev_sigma_hat = "\u00E9cart-type r\u00E9siduel",
  abbrev_r2 = "coefficient de d\u00E9termination",
  abbrev_pseudo_r2 = "pseudo-coefficient de d\u00E9termination",
  abbrev_adj_r2 = "coefficient de d\u00E9termination ajust\u00E9",
  abbrev_d = "d de Cohen",
  abbrev_g = "g de Hedges",
  abbrev_phi = "coefficient phi",
  abbrev_tau_b = "tau-b de Kendall",
  abbrev_gamma = "gamma de Goodman-Kruskal",
  abbrev_f2 = "f\u00B2 de Cohen",
  abbrev_eta2 = "\u00EAta-carr\u00E9",
  abbrev_omega2 = "om\u00E9ga-carr\u00E9",
  abbrev_es = "taille d'effet",
  abbrev_smd = "diff\u00E9rence de moyennes standardis\u00E9e",
  abbrev_ame = "effet marginal moyen",
  abbrev_rhat = "facteur de r\u00E9duction potentielle d'\u00E9chelle",
  abbrev_ess = "taille d'\u00E9chantillon effective",
  abbrev_iqr_width = "\u00E9cart interquartile (%s \u2212 %s)",
  abbrev_beta_method = "coefficient standardis\u00E9 (%s)",
  abbrev_f2_partial = "f\u00B2 partiel de Cohen",
  abbrev_eta2_partial = "\u00EAta-carr\u00E9 partiel",
  abbrev_omega2_partial = "om\u00E9ga-carr\u00E9 partiel",
  abbrev_chi2_lrt = "khi-deux partiel du rapport de vraisemblance",
  abbrev_chi2_wald = "khi-deux partiel de Wald",
  abbrev_chi2_plrt = "khi-deux partiel du rapport de vraisemblance p\u00E9nalis\u00E9e",
  symbol_chi_sq_lr = "\u03C7\u00B2 RV",
  abbrev_chi2_lr_plrt = "khi-deux du rapport de vraisemblance p\u00E9nalis\u00E9e, 1\u00A0ddl",
  abbrev_chi2_lr_lrt = "khi-deux du rapport de vraisemblance, 1\u00A0ddl",
  abbrev_f_partial = "statistique F partielle",
  abbrev_f_partial_wald = "statistique F partielle de Wald",
  abbrev_f_partial_d1 = "statistique F partielle, test de Wald D1 sur les jeux de donn\u00E9es imput\u00E9s",
  abbrev_f_partial_htz = "statistique F partielle, test du T\u00B2 de Hotelling approch\u00E9 avec degr\u00E9s de libert\u00E9 robustes aux grappes",
  abbrev_f_partial_kr = "statistique F partielle, test de Kenward-Roger",
  abbrev_partial_type = "%s (type %s)",
  abbrev_p_of_test = "valeur\u00A0p (%s [type %s])",
  note_list_or = " ou ",
  abbrev_symbol_models = "%s (%s)",
  abbrev_ame_category = "effet marginal moyen sur la probabilit\u00E9 d'une modalit\u00E9 de r\u00E9ponse",
  abbrev_pd = "probabilit\u00E9 de direction",
  abbrev_fmi = "fraction d'information manquante",
  abbrev_vif = "facteur d'inflation de la variance",
  abbrev_mcse = "erreur standard de Monte-Carlo de la m\u00E9diane a posteriori",
  abbrev_deff = "effet de plan",
  abbrev_se_design = "erreur standard de la moyenne, fond\u00E9e sur le plan de sondage",
  note_abbrev_lead_one = "Abr\u00E9viation\u00A0: %s.",
  note_abbrev_lead_many = "Abr\u00E9viations\u00A0: %s.",
  note_beta_refit = "\"refit\"\u00A0: variable d\u00E9pendante et pr\u00E9dicteurs num\u00E9riques centr\u00E9s-r\u00E9duits, indicatrices des facteurs en 0/1",
  note_beta_refit_x = "\"refit\"\u00A0: pr\u00E9dicteurs num\u00E9riques centr\u00E9s-r\u00E9duits, variable d\u00E9pendante non standardis\u00E9e, indicatrices des facteurs en 0/1",
  note_beta_posthoc = "\"posthoc\"\u00A0: B \u00D7 ET(X)/ET(Y) pour les pr\u00E9dicteurs num\u00E9riques, B/ET(Y) pour les indicatrices des facteurs",
  note_beta_posthoc_x = "\"posthoc\"\u00A0: B \u00D7 ET(X) pour les pr\u00E9dicteurs num\u00E9riques, B pour les indicatrices des facteurs, variable d\u00E9pendante non standardis\u00E9e",
  note_beta_basic = "\"basic\"\u00A0: chaque colonne de la matrice du mod\u00E8le r\u00E9duite par son \u00E9cart-type, indicatrices comprises",
  note_beta_basic_x = "\"basic\"\u00A0: chaque colonne de la matrice du mod\u00E8le r\u00E9duite par son \u00E9cart-type, indicatrices comprises, variable d\u00E9pendante non standardis\u00E9e",
  note_beta_smart = "\"smart\"\u00A0: pr\u00E9dicteurs num\u00E9riques \u00F7 2 ET, variables binaires et indicatrices en 0/1",
  note_beta_smart_x = "\"smart\"\u00A0: pr\u00E9dicteurs num\u00E9riques \u00F7 2 ET, variables binaires et indicatrices en 0/1, variable d\u00E9pendante non standardis\u00E9e",
  note_beta_pseudo = "\"pseudo\"\u00A0: ET(X)/ET(Y*) sur l'\u00E9chelle latente pour les pr\u00E9dicteurs num\u00E9riques, 1/ET(Y*) pour les indicatrices des facteurs",
  note_standardized_caveat = "\u03B2 standardis\u00E9\u00A0: %s",
  note_standardized_caveat_algebraic = "les termes d'interaction ou transform\u00E9s sont r\u00E9duits par l'\u00E9cart-type de la colonne produit (ou transform\u00E9e) de la matrice du mod\u00E8le\u00A0; diff\u00E8re de \"refit\" lorsque les composantes sont corr\u00E9l\u00E9es.",
  note_standardized_caveat_refit = "apr\u00E8s r\u00E9estimation sur les donn\u00E9es centr\u00E9es-r\u00E9duites, le \u03B2 d'une interaction est le coefficient du produit des composantes centr\u00E9es-r\u00E9duites.",
  note_standardized_caveat_fallback = "\"refit\" a \u00E9chou\u00E9\u00A0; mise \u00E0 l'\u00E9chelle alg\u00E9brique (posthoc) appliqu\u00E9e\u00A0: %s",
  note_abbrev_sep = "\u00A0; ",
  note_ame_satterthwaite = "Inf\u00E9rence sur les AME\u00A0: loi t aux degr\u00E9s de libert\u00E9 de Satterthwaite%s.",
  note_ame_satterthwaite_qual_both = " (formule exacte pour lm, contraste par la m\u00E9thode delta pour glm)",
  note_ame_satterthwaite_qual_glm = " (contraste par la m\u00E9thode delta)",
  note_ame_min_df = "Inf\u00E9rence sur les AME\u00A0: loi t au plus petit nombre de degr\u00E9s de libert\u00E9 parmi les coefficients dont d\u00E9pend chaque effet.",
  note_ame_slope = "AME d'un pr\u00E9dicteur continu\u00A0: pente moyenne (dY/dX).",
  note_ame_unit = "AME d'un pr\u00E9dicteur continu\u00A0: variation moyenne de la pr\u00E9diction pour une unit\u00E9 de plus.",
  note_ame_sd = "AME d'un pr\u00E9dicteur continu\u00A0: variation moyenne de la pr\u00E9diction pour un \u00E9cart-type de plus.",
  note_ame_transform = "AME d'un pr\u00E9dicteur transform\u00E9\u00A0: par unit\u00E9 de la variable elle-m\u00EAme.",
  note_ame_transform_sd = "AME d'un pr\u00E9dicteur transform\u00E9\u00A0: par \u00E9cart-type de la variable elle-m\u00EAme.",
  note_ame_step = "AME non rapport\u00E9 pour un pr\u00E9dicteur mod\u00E9lis\u00E9 avec un seuil\u00A0: la pr\u00E9diction y fait un saut, qu'une pente moyenne ne r\u00E9sume pas.",
  note_ame_domain = "AME non rapport\u00E9 pour un pr\u00E9dicteur dont certaines valeurs sont au bord du domaine de sa transformation\u00A0: la pr\u00E9diction n'existe pas juste \u00E0 c\u00F4t\u00E9 de ces valeurs, et la pente moyenne ne peut pas \u00EAtre calcul\u00E9e.",
  note_ame_gap = "AME non rapport\u00E9 pour un pr\u00E9dicteur dont l'augmentation fait sortir certaines valeurs du domaine de sa transformation, o\u00F9 la pr\u00E9diction n'existe pas.",
  note_ame_unsettled = "AME non rapport\u00E9 pour un pr\u00E9dicteur dont la pente moyenne ne se stabilise pas quand le pas de la d\u00E9riv\u00E9e num\u00E9rique diminue.",
  note_ame_stratum = "AME non rapport\u00E9 pour un pr\u00E9dicteur qui d\u00E9finit aussi les strates, quand sa variation m\u00E8ne \u00E0 une strate absente des donn\u00E9es\u00A0: la m\u00E9diane n'y est pas d\u00E9finie.",
  note_ame_matrix = "AME non rapport\u00E9 pour une matrice que lit une fonction de la formule\u00A0: l'AME fait varier une seule variable \u00E0 la fois.",
  note_ame_own_alternative = "AME d'un pr\u00E9dicteur qui varie d'une alternative \u00E0 l'autre\u00A0: effet de sa valeur pour une alternative sur la probabilit\u00E9 de cette alternative (effet propre). Les effets crois\u00E9s ne sont pas affich\u00E9s.",
  note_ame_tobit = "AME d'un mod\u00E8le tobit\u00A0: calcul\u00E9 sur la variable latente (non censur\u00E9e).",
  note_ame_median_time = "AME d'un mod\u00E8le de survie param\u00E9trique\u00A0: calcul\u00E9 sur le temps de survie m\u00E9dian.",
  note_ame_median = "AME d'une r\u00E9gression censur\u00E9e\u00A0: calcul\u00E9 sur la m\u00E9diane de la variable latente (non censur\u00E9e).",
  note_ame_outcome_equation = "AME de l'\u00E9quation de r\u00E9sultat\u00A0: calcul\u00E9 sur l'esp\u00E9rance du r\u00E9sultat dans toute la population, observ\u00E9 ou non.",
  note_ame_selection_equation = "AME de l'\u00E9quation de s\u00E9lection\u00A0: calcul\u00E9 sur la probabilit\u00E9 d'\u00EAtre observ\u00E9.",
  note_ame_extended_support = "AME d'une r\u00E9gression b\u00EAta \u00E0 support \u00E9tendu\u00A0: calcul\u00E9 sur la moyenne de la variable observ\u00E9e, valeurs 0 et 1 comprises.",
  note_ame_truncated = "AME d'un mod\u00E8le de comptage tronqu\u00E9 en z\u00E9ro\u00A0: calcul\u00E9 sur la moyenne des comptages positifs, E(Y | Y > 0).",
  note_ame_firth = "AME d'un mod\u00E8le de Firth\u00A0: ses probabilit\u00E9s pr\u00E9dites sont biais\u00E9es vers 0,5. FLIC et FLAC corrigent ce biais.",
  note_ame_nls = "AME d'un mod\u00E8le non lin\u00E9aire\u00A0: moyenne sur les valeurs observ\u00E9es des pr\u00E9dicteurs. Elle change avec ces valeurs.",
  note_ame_flic = "AME d'un mod\u00E8le FLIC\u00A0: la covariance de la constante corrig\u00E9e avec les pentes est calcul\u00E9e comme dans une r\u00E9gression logistique par maximum de vraisemblance, aux probabilit\u00E9s pr\u00E9dites corrig\u00E9es.",
  note_vif = "%s d'un terme \u00E0 plusieurs coefficients\u00A0: facteur d'inflation de la variance g\u00E9n\u00E9ralis\u00E9 (Fox et Monette 1992) \u00E9lev\u00E9 \u00E0 la puissance 1/ddl, o\u00F9 ddl est le nombre de coefficients.",
  note_vif_interaction = "%s non rapport\u00E9 pour les termes qui entrent dans une interaction.",
  note_vif_selection = "%s d'un mod\u00E8le de s\u00E9lection\u00A0: calcul\u00E9 pour l'\u00E9quation de r\u00E9sultat seulement.",
  note_ame_delta_wald = "Inf\u00E9rence sur les AME\u00A0: Wald (m\u00E9thode delta).",
  note_ame_mixed = "AME d'un mod\u00E8le mixte\u00A0: conditionnel aux effets al\u00E9atoires estim\u00E9s, tenus pour fixes dans les erreurs standards.",
  note_ame_mixed_zi = "AME d'un mod\u00E8le mixte\u00A0: conditionnel aux effets al\u00E9atoires estim\u00E9s.",
  note_ame_mixed_bayes = "AME d'un mod\u00E8le mixte\u00A0: conditionnel aux effets de groupe estim\u00E9s.",
  note_ame_mixed_marginal = "AME d'un mod\u00E8le mixte\u00A0: moyenn\u00E9 sur la loi normale des effets al\u00E9atoires (quadrature de Gauss-Hermite), param\u00E8tres de variance compris dans les erreurs standards (m\u00E9thode delta).",
  note_ame_mixed_zero = "AME d'un mod\u00E8le mixte\u00A0: tous les effets al\u00E9atoires fix\u00E9s \u00E0 z\u00E9ro.",
  note_exp_scope_partial = "%s\u00A0: coefficients",
  note_exp_se_gloss_delta = "m\u00E9thode delta",
  note_exp_se_gloss_bayes = "MAD SD a posteriori des tirages exponenti\u00E9s",
  note_exp_se_gloss_mixed = "m\u00E9thode delta\u00A0; MAD SD a posteriori des tirages exponenti\u00E9s pour les mod\u00E8les bay\u00E9siens",
  note_exp_ci_gloss_standard = "bornes de %s exponenti\u00E9es",
  note_exp_ci_gloss_standard_asym = "bornes de %s exponenti\u00E9es (asym\u00E9triques)",
  note_exp_ci_gloss_hdi = "%s\u00A0: intervalle de plus haute densit\u00E9 des tirages exponenti\u00E9s",
  note_exp_ci_gloss_hdi_asym = "%s\u00A0: intervalle de plus haute densit\u00E9 des tirages exponenti\u00E9s (asym\u00E9trique)",
  note_exp_rate_ratio = " exp(B) est un rapport de param\u00E8tres de taux de la loi gamma\u00A0: le temps de survie est divis\u00E9 par exp(B).",
  note_exp_hr_negated = " HR est le hazard ratio en temps group\u00E9 exp(\u2212B)\u00A0: la param\u00E9trisation cumulative cloglog P(Y\u00A0\u2264\u00A0j)\u00A0=\u00A0\u03B6_j \u2212 x\u03B2 place le risque sur \u2212B (Prentice et Gloeckler 1978\u00A0; McCullagh 1980).",
  note_exp_ci_term = "IC",
  note_exp_ci_term_of = "l'IC",
  note_exp_se_term = "erreur standard",
  # The term in full, which cites no header: the header is not printed.
  note_exp_se_ref = "erreur standard%.0s",
  note_column_ref = "\u00AB\u00A0%s\u00A0\u00BB",
  note_exp_with_se_single = "%s exponenti\u00E9s et affich\u00E9s en %s\u00A0; %s sur l'\u00E9chelle des %s (%s) et %s.%s",
  note_exp_with_se_multi = "%s exponenti\u00E9s et affich\u00E9s en %s (selon la famille)\u00A0; %s sur l'\u00E9chelle du rapport affich\u00E9 (%s) et %s.%s",
  note_exp_no_se_single = "%s exponenti\u00E9s et affich\u00E9s en %s\u00A0; %s.%s",
  note_exp_no_se_multi = "%s exponenti\u00E9s et affich\u00E9s en %s (selon la famille)\u00A0; %s.%s",
  note_exp_with_se_single_no_ci = "%s exponenti\u00E9s et affich\u00E9s en %s\u00A0; %s sur l'\u00E9chelle des %s (%s).%s",
  note_exp_with_se_multi_no_ci = "%s exponenti\u00E9s et affich\u00E9s en %s (selon la famille)\u00A0; %s sur l'\u00E9chelle du rapport affich\u00E9 (%s).%s",
  note_exp_no_se_single_no_ci = "%s exponenti\u00E9s et affich\u00E9s en %s.%s",
  note_exp_no_se_multi_no_ci = "%s exponenti\u00E9s et affich\u00E9s en %s (selon la famille).%s",
  note_exp_as_or = "rapports de cotes",
  note_exp_as_irr = "rapports de taux d'incidence",
  note_exp_as_rr = "risques relatifs",
  note_exp_as_mr = "rapports de moyennes",
  note_exp_as_tr = "rapports de temps",
  note_exp_as_exp_b = "coefficients exponenti\u00E9s",
  note_exp_scale_or = "rapports de cotes",
  note_exp_scale_irr = "rapports de taux d'incidence",
  note_exp_scale_hr = "hazard ratios",
  note_exp_scale_rr = "risques relatifs",
  note_exp_scale_mr = "rapports de moyennes",
  note_exp_scale_tr = "rapports de temps",
  note_exp_scale_exp_b = "coefficients exponenti\u00E9s",
  note_exp_intercept = "La ligne \u00AB\u00A0%s\u00A0\u00BB donne %s.",
  note_exp_intercept_odds = "la cote de base",
  note_exp_intercept_rate = "le taux de base",
  note_exp_intercept_risk = "le risque de base",
  note_exp_intercept_mean = "la moyenne de base",
  note_exp_intercept_cumhazard = "le risque cumul\u00E9 de base",
  note_exp_intercept_survival_mean = "le temps de survie moyen de base",
  note_exp_intercept_survival_median = "le temps de survie m\u00E9dian de base",
  note_exp_intercept_survival_p632 = "le 63,2e centile du temps de survie de base",
  # The Chicago lead-in of `spicy_style(note_label = "Note:")`, with the
  # no-break space French typography puts before a colon. "Note." needs
  # no entry: it is spelled the same in both languages.
  note_prefix_colon = "Note\u00A0: ",
  note_prefix_colon_emphasis = "Note\u00A0:",
  note_list_sep_semicolon = "\u00A0; ",
  note_stat_p_sep = "\u00A0; ",
  note_assoc_measure_item = "%s\u00A0: %s.",

  # -- table_continuous(): column headers -----------------------------------
  header_group = "Groupe",
  header_sd = "ET",
  header_median = "M\u00E9d.",
  header_mean_spelled = "Moyenne",
  header_median_spelled = "M\u00E9diane",
  header_iqr = "EIQ",
  header_smd = "DMS",
  header_weighted_n = "n pond\u00E9r\u00E9",
  header_lm_adj_r2 = "R\u00B2 ajust\u00E9",

  # -- table_continuous(): tests and glosses --------------------------------
  test_wilcoxon_rank_sum = "test de Wilcoxon-Mann-Whitney",
  test_kruskal_wallis = "test de Kruskal-Wallis",
  test_student_t = "test t de Student",
  test_oneway_anova = "ANOVA \u00E0 un facteur",
  test_welch_t = "test t de Welch",
  test_welch_oneway_anova = "ANOVA de Welch \u00E0 un facteur",
  note_p_values_test = "Valeurs\u00A0p\u00A0: %s.",
  note_p_values_test_one = "Valeur\u00A0p\u00A0: %s.",
  note_group_comparison = "Comparaison des groupes\u00A0: %s.",
  note_group_comparison_sep = "\u00A0; ",
  test_lm_t = "test t issu du mod\u00E8le lin\u00E9aire",
  test_lm_z = "test z issu du mod\u00E8le lin\u00E9aire",
  test_lm_f = "test F issu du mod\u00E8le lin\u00E9aire",
  test_lm_chi2 = "test du khi-deux de Wald issu du mod\u00E8le lin\u00E9aire",
  test_lm_t_satterthwaite_cr = "test t aux degr\u00E9s de libert\u00E9 de Satterthwaite robustes aux grappes",
  test_lm_f_htz_cr = "test F du T\u00B2 de Hotelling approch\u00E9, degr\u00E9s de libert\u00E9 robustes aux grappes",
  note_slope_test = "Test de la pente\u00A0: %s.",
  test_pearson_chisq = "test du khi-deux de Pearson",
  test_fisher_exact = "test exact de Fisher",
  test_fisher_mc = "test exact de Fisher (Monte-Carlo, %s r\u00E9plications)",
  test_n1_chisq = "test du khi-deux N\u22121",
  test_fisher_midp = "test mid-p de Fisher",
  test_pearson_chisq_simulated_in_list = "test du khi-deux de Pearson, simul\u00E9",
  test_fisher_mc_in_list = "test exact de Fisher, Monte-Carlo avec %s r\u00E9plications",
  note_p_adjusted = "Valeurs\u00A0p ajust\u00E9es pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_one = "Valeurs\u00A0p ajust\u00E9es pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_per_model = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_per_model_one = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_per_model_unequal = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le (m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_adjusted_per_named_model = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le pour %s tests (%s, m\u00E9thode de %s).",
  note_p_adjusted_outcomes = "Valeurs\u00A0p ajust\u00E9es sur les %s variables d\u00E9pendantes pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_ame = "Valeurs\u00A0p des AME ajust\u00E9es pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_ame_one = "Valeurs\u00A0p des AME ajust\u00E9es pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_ame_per_model = "Valeurs\u00A0p des AME ajust\u00E9es dans chaque mod\u00E8le pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_ame_per_model_one = "Valeurs\u00A0p des AME ajust\u00E9es dans chaque mod\u00E8le pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_ame_per_model_unequal = "Valeurs\u00A0p des AME ajust\u00E9es dans chaque mod\u00E8le (m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_adjusted_ame_per_named_model = "Valeurs\u00A0p des AME ajust\u00E9es dans chaque mod\u00E8le pour %s tests (%s, m\u00E9thode de %s).",
  note_p_adjusted_rmst = "Valeurs\u00A0p des dRMST ajust\u00E9es pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_rmst_one = "Valeurs\u00A0p des dRMST ajust\u00E9es pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_rmst_per_model = "Valeurs\u00A0p des dRMST ajust\u00E9es dans chaque mod\u00E8le pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_rmst_per_model_one = "Valeurs\u00A0p des dRMST ajust\u00E9es dans chaque mod\u00E8le pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_rmst_per_model_unequal = "Valeurs\u00A0p des dRMST ajust\u00E9es dans chaque mod\u00E8le (m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_adjusted_rmst_per_named_model = "Valeurs\u00A0p des dRMST ajust\u00E9es dans chaque mod\u00E8le pour %s tests (%s, m\u00E9thode de %s).",
  note_p_adjusted_risk_diff = "Valeurs\u00A0p des dRisque ajust\u00E9es pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_risk_diff_one = "Valeurs\u00A0p des dRisque ajust\u00E9es pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_risk_diff_per_model = "Valeurs\u00A0p des dRisque ajust\u00E9es dans chaque mod\u00E8le pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_risk_diff_per_model_one = "Valeurs\u00A0p des dRisque ajust\u00E9es dans chaque mod\u00E8le pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_risk_diff_per_model_unequal = "Valeurs\u00A0p des dRisque ajust\u00E9es dans chaque mod\u00E8le (m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_adjusted_risk_diff_per_named_model = "Valeurs\u00A0p des dRisque ajust\u00E9es dans chaque mod\u00E8le pour %s tests (%s, m\u00E9thode de %s).",
  note_p_adjusted_families = "Valeurs\u00A0p ajust\u00E9es pour %s tests dans chaque famille (%s\u00A0; m\u00E9thode de %s).",
  note_p_adjusted_families_one = "Valeurs\u00A0p ajust\u00E9es pour 1 test dans chaque famille (%s\u00A0; m\u00E9thode de %s).",
  note_p_adjusted_families_unequal = "Valeurs\u00A0p ajust\u00E9es dans chaque famille (%s\u00A0; m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_adjusted_families_per_model = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le pour %s tests dans chaque famille (%s\u00A0; m\u00E9thode de %s).",
  note_p_adjusted_families_per_model_one = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le pour 1 test dans chaque famille (%s\u00A0; m\u00E9thode de %s).",
  note_p_adjusted_families_per_model_unequal = "Valeurs\u00A0p ajust\u00E9es dans chaque mod\u00E8le et chaque famille (%s\u00A0; m\u00E9thode de %s), pour %s tests respectivement.",
  note_p_family_coef = "coefficients",
  note_p_family_coef_lead = "Coefficients\u00A0: %s",
  note_p_adjusted_desc = "Ajust\u00E9es pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_desc_one = "Ajust\u00E9e pour 1 test (m\u00E9thode de %s).",
  note_p_family_tests = "%s tests",
  note_p_family_tables = "%s tableaux",
  note_p_adjusted_family = "Valeurs\u00A0p ajust\u00E9es pour %s sur %s (m\u00E9thode de %s).",
  note_p_adjusted_ame_family = "Valeurs\u00A0p des AME ajust\u00E9es pour %s sur %s (m\u00E9thode de %s).",
  note_p_adjusted_rmst_family = "Valeurs\u00A0p des dRMST ajust\u00E9es pour %s sur %s (m\u00E9thode de %s).",
  note_p_adjusted_risk_diff_family = "Valeurs\u00A0p des dRisque ajust\u00E9es pour %s sur %s (m\u00E9thode de %s).",
  note_p_adjusted_desc_family = "Ajust\u00E9es pour %s sur %s (m\u00E9thode de %s).",
  note_p_adjusted_desc_family_one = "Ajust\u00E9e pour %s sur %s (m\u00E9thode de %s).",
  note_p_adj_column = "%s\u00A0: %s",
  note_p_raw_column = "%s\u00A0: valeurs\u00A0p des coefficients, non ajust\u00E9es.",
  note_fit_fixed_effects = "effets fixes\u00A0: %s",
  note_p_adjusted_per_panel = "Valeurs\u00A0p ajust\u00E9es dans chaque panneau pour %s tests (m\u00E9thode de %s).",
  note_p_adjusted_per_panel_one = "Valeurs\u00A0p ajust\u00E9es dans chaque panneau pour 1 test (m\u00E9thode de %s).",
  note_p_adjusted_per_panel_unequal = "Valeurs\u00A0p ajust\u00E9es dans chaque panneau (m\u00E9thode de %s), pour %s tests respectivement.",
  note_list_and_pair = " et ",
  note_list_and_last = " et ",
  note_list_and_last_semicolon = " et ",

  # -- table_outcome(): the marginal row and the two disclosures ------------
  row_overall = "Ensemble",
  note_outcome_blocks = "Chaque bloc compare %s entre les modalit\u00E9s d'une variable, sans tenir compte des autres variables.",
  note_outcome_overall = "Ensemble\u00A0=\u00A0l'\u00E9chantillon d'analyse complet.",
  note_outcome_overall_relabeled = "%s\u00A0=\u00A0l'\u00E9chantillon d'analyse complet.",
  note_gloss_med_ci = "%1$s\u00A0=\u00A0intervalle de confiance exact de la m\u00E9diane fond\u00E9 sur les statistiques d'ordre (couverture d'au moins %2$s).",
  note_gloss_med_ci_undefined = "\u00AB\u00A0%s\u00A0\u00BB lorsque l'\u00E9chantillon est trop petit pour cette modalit\u00E9.",
  note_coverage_pct = "%s\u00A0%%",
  note_smd_direction = "Sens de la %1$s\u00A0: %2$s \u2212 %3$s. Le seuil de d\u00E9s\u00E9quilibre usuel est |%1$s|\u00A0>\u00A0%4$s.",
  note_gloss_smd_multinomial = "Pour une variable \u00E0 plus de deux modalit\u00E9s, la %s est la distance multivari\u00E9e (de Mahalanobis) entre les deux profils de proportions, et n'est donc pas sign\u00E9e.",

  # -- table_multiresponse(): title, headers, base row and notes ------------
  # The base sentence is assembled as in English (see R/i18n.R): the
  # population, then ", dont ..." for the counts in the base and
  # " (hors base : ...)" for those left out, two fragments joined by " et ".
  # "Base", as in English: the row is the count the percentages are
  # computed on, and it points to the note that opens with "Base :". The
  # two rows of `none_row` are in parentheses, like `row_missing_level`.
  title_multiresponse = "R\u00E9ponses multiples",
  title_multiresponse_by = "R\u00E9ponses multiples selon %s",
  row_multiresponse_base = "Base",
  row_multiresponse_none = "(Aucun item coch\u00E9)",
  row_multiresponse_nodata = "(Sans r\u00E9ponse \u00E0 la question)",
  header_pct_cases = "% des cas",
  header_pct_responses = "% des r\u00E9ponses",
  note_multiresponse_pct_cases = "Plusieurs r\u00E9ponses possibles\u00A0: les pourcentages peuvent totaliser plus de 100\u00A0%.",
  note_multiresponse_pct_responses = "Plusieurs r\u00E9ponses possibles\u00A0: les pourcentages portent sur l'ensemble des r\u00E9ponses et totalisent 100\u00A0%.",
  note_multiresponse_pct_both = "Plusieurs r\u00E9ponses possibles\u00A0: les pourcentages des cas peuvent totaliser plus de 100\u00A0%, ceux des r\u00E9ponses totalisent 100\u00A0%.",
  note_multiresponse_base = "Base\u00A0: %s.",
  note_multiresponse_base_including = "%s, dont %s",
  note_multiresponse_base_excluded = "%s (hors base\u00A0: %s)",
  note_multiresponse_population_valid = "personnes ayant r\u00E9pondu \u00E0 la question",
  note_multiresponse_population_answered = "personnes ayant coch\u00E9 au moins un item",
  note_multiresponse_population_all = "toutes les personnes",
  note_multiresponse_n_nodata = "%d sans r\u00E9ponse \u00E0 la question",
  note_multiresponse_n_none = "%d sans aucun item coch\u00E9",
  note_multiresponse_and = " et ",
  note_multiresponse_items_p = "Valeurs\u00A0p des items\u00A0: %s de chaque item selon le groupe.",
  note_multiresponse_items_p_one = "Valeur\u00A0p de l'item\u00A0: %s selon le groupe.",
  note_multiresponse_items_p_mixed = "Valeurs\u00A0p des items\u00A0: %s.",
  note_multiresponse_global_rs2 = "Comparaison globale des groupes\u00A0: test du khi-deux d'ind\u00E9pendance marginale multiple avec correction de Rao-Scott du second ordre, %s.",
  note_multiresponse_global_boot = "Comparaison globale des groupes\u00A0: test bootstrap d'ind\u00E9pendance marginale multiple (%d r\u00E9\u00E9chantillonnages), %s.",
  note_multiresponse_not_tested = "Non test\u00E9 (sans variation, signal\u00E9 par \u2013)\u00A0: %s.",
  excel_sheet_multiresponse = "R\u00E9ponses multiples",

  # -- table_battery(): title, base and notes ------------------------------
  # The base sentence fills "Base\u00A0: %s." (`note_multiresponse_base`)
  # as in English.
  title_battery = "Batterie d'items",
  title_battery_by = "Batterie d'items selon %s",
  note_battery_population_valid = "personnes ayant r\u00E9pondu \u00E0 l'item",
  note_battery_population_all = "toutes les personnes, y compris celles qui n'ont pas r\u00E9pondu \u00E0 l'item",
  note_battery_population_all_but_left_out = "toutes les personnes sauf celles dont la r\u00E9ponse est \u00E9cart\u00E9e, y compris celles qui n'ont pas r\u00E9pondu \u00E0 l'item",
  note_battery_levels_excluded = "R\u00E9ponses \u00E9cart\u00E9es des pourcentages et de la base\u00A0: %s.",
  note_battery_missing_count = "La colonne \u00AB\u00A0%s\u00A0\u00BB compte les personnes qui n'ont pas r\u00E9pondu \u00E0 l'item.",
  excel_sheet_battery = "Batterie d'items",
  note_battery_svy_items_p = "Valeurs\u00A0p des items, chaque item selon le groupe\u00A0: %s.",
  note_battery_svy_items_p_one = "Valeur\u00A0p de l'item, selon le groupe\u00A0: %s.",
  note_negative_weights_battery = "Le calage a donn\u00E9 un poids n\u00E9gatif \u00E0 %d lignes sur %d\u00A0: un pourcentage pond\u00E9r\u00E9 peut descendre sous 0 ou d\u00E9passer 100.",

  # -- survey twins: the self-documenting design footer ---------------------
  note_design_line = "Plan de sondage\u00A0: %s\u00A0; %s.",
  note_design_stratified = "stratifi\u00E9 (%s)",
  note_design_cluster = "par grappes (%s)",
  note_design_srs = "\u00E9chantillon al\u00E9atoire simple",
  note_design_stages = "%d degr\u00E9s de tirage",
  note_design_psu = "%d UPS",
  note_design_psu_one = "1 UPS",
  note_design_fpc = "avec correction pour population finie",
  note_design_calibrated = "cal\u00E9 / post-stratifi\u00E9",
  note_design_replicate = "poids r\u00E9pliqu\u00E9s (%s), %d r\u00E9plications",
  note_design_degf = "%d degr\u00E9s de libert\u00E9",
  note_design_degf_varying = "les degr\u00E9s de libert\u00E9 varient selon le groupe (%s)",
  note_design_degf_resid = "%d degr\u00E9s de libert\u00E9 r\u00E9siduels",
  note_design_degf_resid_models = "degr\u00E9s de libert\u00E9 r\u00E9siduels\u00A0: %s",
  note_design_degf_resid_item = "%d (%s)",
  note_design_degf_resid_only = "Les tests utilisent %d degr\u00E9s de libert\u00E9 r\u00E9siduels.",
  note_design_aic = "AIC d'un ajustement sous plan\u00A0: AIC de plan (dAIC).",
  note_design_aic_mixed = "AIC d'un ajustement sous plan\u00A0: AIC de plan (dAIC), non comparable \u00E0 l'AIC de vraisemblance des autres mod\u00E8les.",
  note_design_df_used = "Les intervalles de confiance et les tests utilisent les degr\u00E9s de libert\u00E9 du plan de sondage.",
  note_design_n = "N\u00A0=\u00A0%s (N pond\u00E9r\u00E9\u00A0=\u00A0%s).",
  note_design_df_supplied = "Les intervalles de confiance utilisent %d degr\u00E9s de libert\u00E9 (fournis par l'argument df). Les tests utilisent ceux du plan de sondage.",
  note_design_df_test_differs = "La comparaison des groupes utilise %s degr\u00E9s de libert\u00E9 (groupes observ\u00E9s uniquement).",
  note_quantile_rule = "Quantiles\u00A0: %s.",
  note_quantile_rule_hf = "type %d de Hyndman-Fan",
  note_quantile_rule_spicy = "type 7 de Hyndman-Fan, poids trait\u00E9s comme des fr\u00E9quences",
  note_quantile_rule_shahvaish = "r\u00E8gle de Shah-Vaish",
  note_quantile_rule_function = "r\u00E8gle d\u00E9finie par l'utilisateur",
  note_negative_weights = "Le calage a donn\u00E9 un poids n\u00E9gatif \u00E0 %d lignes sur %d\u00A0: une moyenne pond\u00E9r\u00E9e peut sortir de l'intervalle observ\u00E9, et une variance peut devenir n\u00E9gative, laissant sa cellule ind\u00E9finie.",
  note_negative_weights_no_test = "La comparaison des groupes n'est pas rapport\u00E9e\u00A0: un test fond\u00E9 sur le plan de sondage n'est pas d\u00E9fini lorsque les poids changent de signe.",
  note_negative_weights_no_test_some = "Pour les variables dont les cas complets comprennent des lignes \u00E0 poids n\u00E9gatif, la comparaison des groupes n'est pas rapport\u00E9e\u00A0: un test fond\u00E9 sur le plan de sondage n'est pas d\u00E9fini lorsque les poids changent de signe.",
  note_negative_weights_no_ci = "L\u00E0 o\u00F9 les poids changent de signe, les IC des pourcentages ne sont pas d\u00E9finis\u00A0: leur m\u00E9thode repose sur une r\u00E9gression logistique, qui n'admet pas de poids n\u00E9gatifs.",
  note_deff_replace = "Les effets de plan sont calcul\u00E9s par rapport \u00E0 un tirage AVEC remise (la correction pour population finie est ignor\u00E9e).",
  note_design_not_estimated_lonely_psu = "Un tiret marque une estimation que le plan de sondage ne permet pas de calculer\u00A0: une strate ne compte qu'une seule unit\u00E9 primaire de sondage.",
  note_design_not_estimated = "Un tiret marque une estimation que le plan de sondage ne permet pas de calculer.",
  test_design_t = "test t fond\u00E9 sur le plan de sondage",
  test_design_wald = "test de Wald fond\u00E9 sur le plan de sondage",
  test_design_wilcoxon = "test de Wilcoxon-Mann-Whitney fond\u00E9 sur le plan de sondage",
  test_design_kruskal = "test de Kruskal-Wallis fond\u00E9 sur le plan de sondage",
  test_design_rao_scott = "khi-deux de Pearson fond\u00E9 sur le plan de sondage (correction de Rao-Scott du second ordre)",
  test_design_rao_scott_chisq = "khi-deux de Pearson fond\u00E9 sur le plan de sondage (correction de Rao-Scott, r\u00E9f\u00E9rence khi-deux)",
  test_design_wald_chisq = "test de Wald des proportions des cellules, fond\u00E9 sur le plan de sondage",
  test_design_adj_wald = "test de Wald ajust\u00E9 des proportions des cellules, fond\u00E9 sur le plan de sondage",
  test_design_saddlepoint = "khi-deux (approximation du point de selle) fond\u00E9 sur le plan de sondage",
  note_ci_prop_method = "IC des pourcentages\u00A0: %s.",
  note_ci_prop_method_logit = "Wald sur l'\u00E9chelle logit (r\u00E9gression logistique)",
  note_ci_prop_method_xlogit = "Wald sur l'\u00E9chelle logit (logit de la moyenne)",
  note_ci_prop_method_likelihood = "vraisemblance, khi-deux avec correction de Rao-Scott",
  note_ci_prop_method_asin = "arcsinus de la racine carr\u00E9e",
  note_ci_prop_method_beta = "Korn-Graubard",
  note_ci_prop_method_mean = "Wald sur l'\u00E9chelle des proportions",
  note_ci_prop_method_wilson = "score de Wilson",
  note_ci_prop_bound = "Pourcentages de 0 ou 100\u00A0: intervalle binomial exact sur l'effectif non pond\u00E9r\u00E9.",
  note_gloss_pct_svy = "%s\u00A0=\u00A0pourcentage estim\u00E9.",
  note_gloss_n_svy = "%s\u00A0=\u00A0effectif observ\u00E9 (non pond\u00E9r\u00E9).",

  # -- table_regression(): standard-error and interval notes ----------------
  note_adjusted_for = "Ajust\u00E9 sur %s (%s).",
  note_adjustment_proportional = "proportionnel",
  note_adjustment_balanced = "\u00E9quilibr\u00E9",
  note_std_errors_single = "Erreurs standards\u00A0: %s.",
  note_below_one = "%s %s.",
  note_below_both = "%s, puis %s, %s.",
  note_below_se_name = "Erreurs standards",
  note_below_ci_plural = "%s",
  note_sign_parentheses = "entre parenth\u00E8ses",
  note_sign_brackets = "entre crochets",
  note_sign_braces = "entre accolades",
  note_sign_other = "entre %s et %s",
  note_fallback_source = "Estimations, erreurs standards, tests et intervalles tels que rendus par %s.",
  note_fallback_re_dropped = "Ses lignes d'effets al\u00E9atoires ne sont pas affich\u00E9es.",
  label_model_name = "Mod\u00E8le %d",
  note_model_line = "%s\u00A0: %s",
  label_panel_name = "Panneau %d",
  note_vcov_classical_glm = "classiques (information de Fisher)",
  note_vcov_augmented_data = "classiques (information de Fisher des donn\u00E9es augment\u00E9es)",
  note_vcov_flic = "classiques (information de Fisher des donn\u00E9es augment\u00E9es et, pour la constante, \u00E9valu\u00E9e aux pr\u00E9dictions corrig\u00E9es)",
  note_vcov_classical_lm = "classiques (MCO)",
  note_vcov_classical_wls = "classiques (moindres carr\u00E9s pond\u00E9r\u00E9s)",
  note_vcov_classical_2sls = "classiques (doubles moindres carr\u00E9s)",
  note_vcov_classical_fgls = "classiques (moindres carr\u00E9s g\u00E9n\u00E9ralis\u00E9s r\u00E9alisables)",
  note_vcov_classical_g2sls = "classiques (doubles moindres carr\u00E9s g\u00E9n\u00E9ralis\u00E9s)",
  note_vcov_classical_ec2sls = "classiques (doubles moindres carr\u00E9s \u00E0 composantes d'erreur)",
  note_vcov_classical_two_step = "classiques (deux \u00E9tapes)",
  note_vcov_classical_nls = "classiques (moindres carr\u00E9s non lin\u00E9aires)",
  note_vcov_classical_m = "classiques (M-estimation)",
  note_vcov_classical_mm = "classiques (estimation MM)",
  note_vcov_classical_mm_avar = "classiques (estimation MM, asymptotiques)",
  note_vcov_classical_mm_ks = "classiques (estimation MM, Koller-Stahel)",
  note_vcov_classical_s = "classiques (estimation S)",
  note_vcov_classical_rql = "classiques (quasi-vraisemblance robuste)",
  note_vcov_classical_by = "classiques (Bianco-Yohai)",
  note_vcov_classical_mt = "classiques (estimation MT)",
  note_vcov_classical_model = "classiques (fond\u00E9es sur le mod\u00E8le)",
  note_vcov_classical_model_corr = "classiques (fond\u00E9es sur le mod\u00E8le, corr\u00E9lation %s)",
  note_vcov_kenward_roger = "ajust\u00E9es selon Kenward-Roger",
  note_vcov_kenward_roger_linear = "ajust\u00E9es selon Kenward-Roger (approximation lin\u00E9aire)",
  note_vcov_robust_plain = "robustes (%s)",
  note_vcov_none_plain = "aucune (se_type = \"none\")",
  note_vcov_fixest_hetero = "robustes \u00E0 l'h\u00E9t\u00E9rosc\u00E9dasticit\u00E9",
  note_vcov_fixest_cluster = "robustes aux grappes, grappes d\u00E9finies par %s",
  note_vcov_fixest_lag = "%s (L\u00A0=\u00A0%s)",
  note_vcov_fixest_conley = "Conley (%s\u00A0%s)",
  note_vcov_fixest_custom = "personnalis\u00E9es",
  note_vcov_bayesian_mgcv = "bay\u00E9siennes (covariance a posteriori)",
  note_vcov_hc = "robustes \u00E0 l'h\u00E9t\u00E9rosc\u00E9dasticit\u00E9 (%s)",
  note_vcov_cluster_vector = "vecteur de grappes fourni",
  note_vcov_cluster_named = "grappes d\u00E9finies par %s",
  note_vcov_cr = "robustes aux grappes (%s), %s",
  note_vcov_cr_bare = "robustes aux grappes (%s)",
  note_vcov_cr1s = "robustes aux grappes (CR1S, t(G\u22121)), %s",
  note_vcov_bootstrap = "bootstrap non param\u00E9trique%s",
  note_vcov_bootstrap_cluster = "bootstrap par grappes%s, grappes d\u00E9finies par %s",
  note_vcov_bootstrap_reps = " (%d r\u00E9plications)",
  note_vcov_bootstrap_reps_range = " (%s r\u00E9plications)",
  # Un intervalle de nombres prend le trait d'union sans espace
  # (Imprimerie nationale) : "280-300".
  punct_range_dash = "-",
  ci_sep_word = " \u00E0 ",
  note_vcov_jackknife = "jackknife (suppression d'une observation)",
  note_vcov_jackknife_cluster = "jackknife (suppression d'une grappe), grappes d\u00E9finies par %s",
  note_vcov_jackknife_plain = "jackknife",
  note_vcov_design_taylor = "fond\u00E9es sur le plan de sondage (lin\u00E9arisation de Taylor)",
  note_vcov_design_replicate = "fond\u00E9es sur le plan de sondage (poids r\u00E9pliqu\u00E9s, %s)",
  note_vcov_design_replicate_bare = "fond\u00E9es sur le plan de sondage (poids r\u00E9pliqu\u00E9s)",
  note_vcov_design_twophase = "fond\u00E9es sur le plan de sondage (plan \u00E0 deux phases)",
  note_vcov_design_bare = "fond\u00E9es sur le plan de sondage",
  note_vcov_cluster_by = ", grappes d\u00E9finies par %s",
  note_vcov_gee_sandwich = "sandwich robuste (GEE)",
  note_vcov_gee_jack = "jackknife approch\u00E9 (GEE)",
  note_vcov_gee_j1s = "jackknife en une \u00E9tape (GEE)",
  note_vcov_gee_fij = "jackknife enti\u00E8rement it\u00E9r\u00E9 (GEE)",
  note_vcov_rq_nid = "sandwich quantile (nid, Hall-Sheather)",
  note_vcov_rq_iid = "quantile (iid)",
  note_vcov_rq_ker = "noyau quantile (ker)",
  note_vcov_rq_rank = "inversion du test de rang (IC seulement)",
  note_vcov_rq_boot_cluster = "bootstrap sauvage par gradient, par grappes (%d r\u00E9plications)",
  note_vcov_rq_boot = "bootstrap (paires xy, %d r\u00E9plications)",
  note_inference_p_ci = "Valeurs\u00A0p et IC%s\u00A0: %s.",
  note_inference_p = "Valeurs\u00A0p%s\u00A0: %s.",
  note_inference_ci = "IC%s\u00A0: %s.",
  note_inference_tests_ci = "Tests et IC%s\u00A0: %s.",
  note_inference_tests = "Tests%s\u00A0: %s.",
  note_dist_t_satterthwaite_cr = "loi t aux degr\u00E9s de libert\u00E9 de Satterthwaite robustes aux grappes",
  note_dist_t_satterthwaite = "loi t aux degr\u00E9s de libert\u00E9 de Satterthwaite",
  note_dist_normal_large = "loi normale, approximation pour grands \u00E9chantillons",
  note_dist_t_barnard_rubin = "loi t aux degr\u00E9s de libert\u00E9 de Barnard-Rubin",
  note_dist_t_rubin = "loi t aux degr\u00E9s de libert\u00E9 de Rubin",
  note_dist_t_containment = "loi t aux degr\u00E9s de libert\u00E9 par inclusion (m\u00E9thode containment)",
  note_dist_t_kenward_roger = "loi t aux degr\u00E9s de libert\u00E9 de Kenward-Roger",
  note_dist_t_between_within = "loi t aux degr\u00E9s de libert\u00E9 inter-intra",
  note_dist_t_df = "loi t \u00E0 %s degr\u00E9s de libert\u00E9",
  note_dist_t_df_models = "loi t, degr\u00E9s de libert\u00E9\u00A0: %s",
  note_dist_t_df_item = "%s (%s)",
  note_df_scope_coefs = " des coefficients",
  note_df_scope_coefs_ame = " des coefficients et des AME",
  note_dist_df_normal = "loi normale (fix\u00E9e par l'argument df)",
  note_dist_df_t = "loi t \u00E0 %s degr\u00E9s de libert\u00E9 (fix\u00E9e par l'argument df)",
  note_dist_df_t_clusters = "loi t \u00E0 G\u00A0\u2212\u00A01\u00A0=\u00A0%s degr\u00E9s de libert\u00E9 (fix\u00E9e par l'argument df)",
  note_dist_df_t_clusters_each = "loi t \u00E0 G\u00A0\u2212\u00A01 degr\u00E9s de libert\u00E9, G\u00A0\u00E9tant le nombre de grappes de chaque mod\u00E8le (fix\u00E9e par l'argument df)",
  note_dist_df_t_residual = "loi t \u00E0 %s degr\u00E9s de libert\u00E9 r\u00E9siduels (fix\u00E9e par l'argument df)",
  note_dist_df_t_residual_each = "loi t aux degr\u00E9s de libert\u00E9 r\u00E9siduels de chaque mod\u00E8le (fix\u00E9e par l'argument df)",
  note_ci_profile = "IC \u00E0 %s\u00A0%%\u00A0: vraisemblance profil\u00E9e.",
  note_ci_profile_wald = "IC \u00E0 %s\u00A0%%\u00A0: vraisemblance profil\u00E9e (Wald pour %s).",
  note_ci_wald = "IC \u00E0 %s\u00A0%%\u00A0: Wald.",
  note_ci_wald_thresholds = "les seuils",
  note_ci_wald_npo = "les effets non proportionnels",
  note_ci_wald_scale = "les effets d'\u00E9chelle",
  note_logistf_inference = "Valeurs\u00A0p et IC \u00E0 %s\u00A0%%\u00A0: %s.",
  note_logistf_inference_wald = "Valeurs\u00A0p et IC \u00E0 %s\u00A0%%\u00A0: %s, Wald pour %s.",
  note_logistf_not_computed = "Valeurs\u00A0p et IC non calcul\u00E9s pour %s.",
  note_logistf_wald_z2 = "Dans la colonne %s, une ligne de Wald donne z\u00B2.",
  note_method_profile_penalized = "vraisemblance p\u00E9nalis\u00E9e profil\u00E9e",
  note_method_profile_likelihood = "vraisemblance profil\u00E9e",
  note_ci_bootstrap_percentile = "IC \u00E0 %s\u00A0%%\u00A0: bootstrap percentile.",
  note_ci_posterior_mixed = "L'IC \u00E0 %s\u00A0%% est un intervalle de cr\u00E9dibilit\u00E9 a posteriori \u00E0 queues \u00E9gales.",

  # -- table_regression(): Bayesian footer notes ----------------------------
  # The targets and thresholds are rendered numbers and follow the decimal
  # mark; the R code a note quotes (k_threshold = 0.7, show_fit_stats =
  # "elpd_loo") keeps its point, which is what R parses. "ES(ELPD)" follows
  # `header_se`.
  note_vcov_stan_mad_sd = "MAD SD a posteriori (\u00E9cart absolu m\u00E9dian mis \u00E0 l'\u00E9chelle)",
  note_stan_problem_rhat = "R-hat max.\u00A0=\u00A0%s (cible\u00A0<\u00A0%s)",
  note_stan_problem_ess = "ESS min.\u00A0=\u00A0%d (cible\u00A0>\u00A0%d)",
  note_stan_problem_divergent_one = "%d transition divergente",
  note_stan_problem_divergent_many = "%d transitions divergentes",
  note_stan_problem_bfmi = "E-BFMI min.\u00A0=\u00A0%s (cible\u00A0>\u00A0%s)",
  note_stan_divergent_unavailable = "nombre de transitions divergentes indisponible pour cet ajustement",
  note_stan_convergence_partial = "Diagnostics de l'\u00E9chantillonneur\u00A0: R-hat et ESS dans les cibles\u00A0; %s.",
  note_stan_convergence_problems = "Diagnostics de l'\u00E9chantillonneur\u00A0: %s. Ne pas rapporter tel quel\u00A0; allonger l'\u00E9chantillonnage ou reparam\u00E9trer le mod\u00E8le (Vehtari et al. 2021).",
  note_stan_problems_sep = "\u00A0; ",
  note_loo_se_elpd = "ES(ELPD)\u00A0=\u00A0%s",
  note_loo_se_waic = "ES(WAIC)\u00A0=\u00A0%s",
  note_loo_accuracy = "Performance pr\u00E9dictive par %s\u00A0; %s.",
  note_loo_sep = "\u00A0; ",
  note_loo_pareto_k = "PSIS-LOO non fiable pour %d observations sur %d (k de Pareto\u00A0>\u00A0%s).",
  note_loo_waic_unreliable = "Approximation WAIC non fiable pour %d observation(s) (p_waic\u00A0>\u00A0%s).",

  # -- table_regression(): titres et note de type (decision 42) -------------
  # Les %s recoivent le prefixe de famille (traduit par le pont
  # .FR_TITLE_PREFIXES ci-dessous) et le label de l'outcome. L'ordre des
  # trous est celui de l'anglais. Le qualificatif est un TAG apres
  # tiret cadratin, comme la comparaison : un adjectif postpose se
  # rattacherait au dernier mot du prefixe, pas a la regression
  # ("... ponderee par le plan de sondage hierarchique" lirait "plan
  # hierarchique" -- un vrai terme de sondage, donc un contresens).
  # "Modeles emboites", pas "modeles hierarchiques" : en francais, le
  # second designe d'ordinaire les modeles multiniveaux (issue #7).
  title_regression_fallback = "R\u00E9gression",
  title_regression_single = "%s\u00A0: %s",
  title_regression_hierarchical = "%s \u2014 mod\u00E8les embo\u00EEt\u00E9s\u00A0: %s",
  title_regression_comparison_dv = "%s \u2014 comparaison de mod\u00E8les\u00A0: %s",
  title_regression_comparison = "%s \u2014 comparaison de mod\u00E8les",
  title_uv_multivariable = "%s univari\u00E9e et multivariable\u00A0: %s",
  title_uv_screen = "%s univari\u00E9e (pr\u00E9s\u00E9lection)\u00A0: %s",
  title_uv_multivariable_cox = "R\u00E9gression de Cox univari\u00E9e et multivariable \u00E0 risques proportionnels\u00A0: %s",
  title_uv_screen_cox = "R\u00E9gression de Cox univari\u00E9e \u00E0 risques proportionnels (pr\u00E9s\u00E9lection)\u00A0: %s",
  note_uv_common_complete_cases = "Tous les mod\u00E8les sont estim\u00E9s sur les %d m\u00EAmes cas complets.",
  note_uv_varying_n = "Chaque mod\u00E8le univari\u00E9 est estim\u00E9 sur ses propres cas complets. L'effectif n varie selon le pr\u00E9dicteur (%s).",
  title_outcomes = "R\u00E9gression de chaque variable d\u00E9pendante sur %s",
  title_outcomes_model = "%s de chaque variable d\u00E9pendante sur %s",
  note_outcomes_separate = "Un mod\u00E8le par variable d\u00E9pendante, estim\u00E9 s\u00E9par\u00E9ment.",
  note_outcomes_adjusted_for = "Ajust\u00E9 sur %s.",
  note_outcomes_varying_n = "Chaque mod\u00E8le est estim\u00E9 sur ses propres cas complets. L'effectif n varie selon la variable d\u00E9pendante (%s).",
  note_outcomes_unadjusted = "Non ajust\u00E9.",
  note_outcomes_adjusted_stratified = "Ajust\u00E9 sur %s, stratifi\u00E9 selon %s.",
  note_outcomes_stratified = "Stratifi\u00E9 selon %s.",
  note_outcomes_random_effects = "Effets al\u00E9atoires\u00A0: %s.",
  note_outcomes_fitted_varying_n = "Chaque mod\u00E8le est estim\u00E9 sur son propre \u00E9chantillon. L'effectif n varie selon la variable d\u00E9pendante (%s).",
  # La phrase entiere est l'unite : "Modeles de regression lineaire."
  # (le prefixe arrive en minuscule initiale, regle du site d'appel).
  note_type_models = "Mod\u00E8les de %s.",
  # Served when every type of a mixed-family type footer has a
  # translation; one type without keeps the footer English (decision 42).
  note_type_models_sep = "\u00A0; ",

  # -- typographic markers: the significance-star legend --------------------
  # The stars themselves are frozen and absent; the legend takes the
  # no-break spaces around "<", as note_p_prefix_lt does.
  note_stars_legend_entry = "%s p\u00A0<\u00A0%s",

  # -- varlist() / code_book(): value summaries -----------------------------
  value_summary_matrix = "Matrice(%s)",
  value_summary_list = "Liste(%d)",
  value_summary_list_types = "%s\u00A0: %s",
  value_summary_error = "<erreur\u00A0: %s>",
  value_summary_invalid = "Erreur\u00A0: valeurs invalides",

  # -- code_book() ----------------------------------------------------------
  excel_sheet_codebook_values = "valeurs",
  header_label = "Libell\u00E9",
  header_r_class = "Classe R",
  header_valid = "Valides",
  header_missing = "Manquants",
  header_declared_missing = "Manquants d\u00E9clar\u00E9s",
  header_declared_codes = "Codes manquants d\u00E9clar\u00E9s",
  header_distinct = "Valeurs distinctes",
  header_categories = "Modalit\u00E9s",
  header_earliest = "Premi\u00E8re date",
  header_latest = "Derni\u00E8re date",
  header_earliest_time = "Premi\u00E8re heure",
  header_latest_time = "Derni\u00E8re heure",
  header_codebook_mean = "Moyenne",
  header_codebook_median = "M\u00E9diane",
  header_is_declared_missing = "D\u00E9clar\u00E9 manquant",
  header_pct_valid = "% valide",
  header_code = "Valeur",
  header_marker_missing = "Manquant",
  header_field = "Champ",
  header_value = "Valeur",
  row_title = "Titre",
  row_subtitle = "Sous-titre",
  cover_months = "janvier|f\u00E9vrier|mars|avril|mai|juin|juillet|ao\u00FBt|septembre|octobre|novembre|d\u00E9cembre",
  cover_day_first = "1er",
  row_author = "Auteur",
  row_generated_on = "G\u00E9n\u00E9r\u00E9 le",
  row_identifier = "Identifiant",
  row_data_file = "Fichier de donn\u00E9es",
  cell_file_units = "o|ko|Mo|Go|To",
  row_checksum = "Empreinte %s",
  row_declared_missing = "Valeur manquante d\u00E9clar\u00E9e",
  row_generated_with = "G\u00E9n\u00E9r\u00E9 avec",
  note_field_line = "%s\u00A0: %s",
  sep_declared_codes = "\u00A0; ",
  cell_type_categorical = "cat\u00E9gorielle (nominale)",
  cell_type_ordinal = "cat\u00E9gorielle (ordinale)",
  cell_type_labelled = "cat\u00E9gorielle (codes \u00E9tiquet\u00E9s)",
  cell_type_numeric = "num\u00E9rique",
  cell_type_logical = "logique",
  cell_type_text = "texte",
  cell_type_datetime = "date-heure",
  cell_type_time = "heure",
  title_codebook_about = "\u00C0 propos des donn\u00E9es",
  title_codebook_list = "Liste des variables",
  title_codebook_other_variables = "Autres variables",
  title_codebook_declared = "Valeurs manquantes d\u00E9clar\u00E9es",
  title_codebook_sheets = "Fiches des variables",
  title_codebook_index = "Index des variables",
  cell_system_missing = "Manquant syst\u00E8me",
  cell_other_categories = "Autres modalit\u00E9s (%d)",
  note_codebook_continued = "suite",
  note_codebook_unweighted = "Les effectifs et les pourcentages ne sont pas pond\u00E9r\u00E9s\u00A0: ils d\u00E9crivent le fichier de donn\u00E9es et ne sont pas des estimations pour la population."
)

# ---- La locale de la langue -----------------------------------------------
# La typographie qu'une langue apporte AVEC elle, lue par
# .style_locale_defaults() (R/spicy_style.R) comme la couche de levers
# la MOINS prioritaire : un argument tape et n'importe quel style la
# surclassent. Une langue future arrive avec son fichier de chaines ET
# sa locale, au meme endroit.
#
# Sources -- migrees du registre des styles, ou "fr" etait le seul theme
# a n'etre pas un journal :
#
#   * BIPM, Le Systeme international d'unites, 9e ed., 2019, section
#     5.4.4 (https://www.bipm.org/documents/20126/41483022/
#     SI-Brochure-9.pdf), consulte le 2026-08-14. Marque decimale
#     laissee a la langue : "Le separateur decimal choisi sera celui
#     qui est d'usage courant selon la langue concernee et le
#     contexte." Zero initial : "Si le nombre se situe entre +1 et -1,
#     le separateur decimal est toujours precede d'un zero : par
#     exemple, -0,234 mais pas -,234."
#   * Union europeenne, Code de redaction interinstitutionnel, ed. fr
#     2022, point 6.5 (https://style-guide.europa.eu/fr), consulte le
#     2026-08-14 : "La virgule est utilisee pour separer les unites des
#     decimales."
#
# Le zero initial est ce qui rend la locale indispensable : avec la
# seule virgule, spicy ecrirait une valeur p ",003". Le point-virgule
# entre les bornes d'un intervalle sous virgule decimale est en
# revanche la desambiguisation propre a spicy, deduite de decimal_mark
# (ci_bracket_separator()) : rien a poser ici.
.spicy_locale_fr <- list(
  decimal_mark = ",",
  p_style = "standard"
)

# ---- Le pont des prefixes de titre (decision 42) ---------------------------
# Les chaines ANGLAISES FINALES que les moteurs posent dans
# extras$title_prefix, mappees vers leur francais. C'est un PONT
# deliberement jetable : quand 251-C (horizon v1.0) fera porter une CLE
# par le frame, ces tables et .spicy_title_prefix_table() disparaissent
# en bloc. Regle d'application (au site d'appel) : coherent-ou-rien --
# un prefixe absent d'ici garde son titre anglais ENTIER. Un titre nomme
# la methode, jamais le moteur (decision du 2026-11-03) : le prefixe est
# cherche tel quel, sans suffixe a detacher. Le titre d'une regression
# quantile porte son tau : .title_prefix_display() le traduit par la cle
# "Quantile regression" et ecrit tau avec la virgule decimale.
#
# Couverture : chaque prefixe qu'un moteur peut produire a son entree,
# ce que garde tests/testthat/test-title_bridge_coverage.R. Les familles
# se composent. Une famille a une tete anglaise, sous sa forme de debut
# de titre et sous sa forme de milieu de titre (celle de
# lowercase_first(), qui garde la majuscule des noms propres), et un
# qualificatif francais de "regression", au feminin. Les GAM (masculin)
# et les titres uniques sont ecrits en entier. Le modele hurdle garde son
# nom anglais, comme les blocs "Hurdle (zero), Pr(y > 0)" et "Hurdle
# (zero), Pr(y = 0)" (decision 38).

# Colonnes : tete en debut de titre, tete en milieu de titre, qualificatif.
# Une ligne par famille, que le formateur ne doit pas eclater.
# fmt: skip
.FR_TITLE_FAMILIES <- matrix(
  c(
    "Linear", "linear", "lin\u00E9aire",
    "Logistic", "logistic", "logistique",
    "Probit", "probit", "probit",
    "Complementary log-log", "complementary log-log", "log-log compl\u00E9mentaire",
    "Log-binomial", "log-binomial", "log-binomiale",
    "Binomial", "binomial", "binomiale",
    "Poisson", "Poisson", "de Poisson",
    "Gamma", "gamma", "gamma",
    "Inverse-Gaussian", "inverse-Gaussian", "gaussienne inverse",
    "Gaussian", "Gaussian", "gaussienne",
    "Quasi-binomial", "quasi-binomial", "quasi-binomiale",
    "Quasi-Poisson", "quasi-Poisson", "quasi-Poisson",
    "Quasi-likelihood", "quasi-likelihood", "de quasi-vraisemblance",
    "Negative-binomial", "negative-binomial", "binomiale n\u00E9gative",
    "Negative-binomial (NB1)", "negative-binomial (NB1)", "binomiale n\u00E9gative (NB1)",
    "Negative-binomial (NB1-NB2)", "negative-binomial (NB1-NB2)", "binomiale n\u00E9gative (NB1-NB2)",
    "Tweedie", "Tweedie", "de Tweedie",
    "Beta", "beta", "b\u00EAta",
    "Beta-binomial", "beta-binomial", "b\u00EAta-binomiale",
    "Ordered beta", "ordered beta", "b\u00EAta ordonn\u00E9e",
    "Conway-Maxwell-Poisson", "Conway-Maxwell-Poisson", "de Conway-Maxwell-Poisson",
    "Conway-Maxwell-binomial", "Conway-Maxwell-binomial", "binomiale de Conway-Maxwell",
    "Generalized Poisson", "generalized Poisson", "de Poisson g\u00E9n\u00E9ralis\u00E9e",
    "Bell", "Bell", "de Bell",
    "Log-normal", "log-normal", "log-normale",
    "Student-t", "Student-t", "t de Student",
    "Skew-normal", "skew-normal", "normale asym\u00E9trique",
    "Geometric", "geometric", "g\u00E9om\u00E9trique",
    "Exponential", "exponential", "exponentielle",
    "Weibull", "Weibull", "de Weibull",
    "Weibull (PH)", "Weibull (PH)", "de Weibull (risques proportionnels)",
    "Log-logistic", "log-logistic", "log-logistique",
    "Extreme-value", "extreme-value", "des valeurs extr\u00EAmes",
    "Rayleigh", "Rayleigh", "de Rayleigh",
    "Gompertz", "Gompertz", "de Gompertz",
    "Generalized gamma", "generalized gamma", "gamma g\u00E9n\u00E9ralis\u00E9e",
    "Generalized F", "generalized F", "F g\u00E9n\u00E9ralis\u00E9e"
  ),
  ncol = 3L,
  byrow = TRUE,
  dimnames = list(NULL, c("en", "mid", "fr"))
)

# Les entrees d'un gabarit pour une liste de familles : `en` recoit la
# tete (forme `form`), `fr` le qualificatif. Une tete inconnue arrete
# l'installation du package : la table ci-dessus est sa seule source.
# nocov start: runs only while the namespace is built (it fills
# .FR_TITLE_PREFIXES), before covr traces anything.
.fr_title_set <- function(heads, en, fr, form = "en") {
  idx <- match(heads, .FR_TITLE_FAMILIES[, "en"])
  if (anyNA(idx)) {
    stop(
      "Unknown title head(s): ",
      paste(heads[is.na(idx)], collapse = ", "),
      call. = FALSE
    )
  }
  out <- sprintf(fr, .FR_TITLE_FAMILIES[idx, "fr"])
  names(out) <- sprintf(en, .FR_TITLE_FAMILIES[idx, form])
  out
}
# nocov end

# Les titres des modeles a deux parties portent deja une parenthese
# ("(inflation de zeros)", "(modele hurdle)") : la variante NB1 de la loi
# binomiale negative y perd la sienne, pour qu'un titre n'en empile pas
# deux ("binomiale negative NB1").
.fr_two_part <- function(x) {
  x[] <- gsub(" \\((NB1(-NB2)?)\\)", " \\1", x)
  x
}

# Les titres ordinaux : lien cumulatif et hypothese, en anglais et en
# francais, sous les quatre formes des moteurs (polr et clm, clm avec
# `nominal =`, clmm et glmmTMB, svyolr). `free` : les effets liberes de
# l'hypothese, aucun, une partie ou tous.
# nocov start: runs only while the namespace is built, like .fr_title_set().
.fr_ordinal_set <- function(en, fr, free = "none") {
  link_en <- c("logit", "probit", "complementary log-log", "log-log", "cauchit")
  link_fr <- c(
    "\u00E0 logit cumulatif",
    "\u00E0 probit cumulatif",
    "\u00E0 log-log compl\u00E9mentaire cumulatif",
    "\u00E0 log-log cumulatif",
    "\u00E0 cauchit cumulatif"
  )
  hyp_en <- c(
    "proportional odds",
    "parallel slopes",
    "proportional hazards",
    "parallel slopes",
    "parallel slopes"
  )
  hyp_fr <- if (free == "some") {
    c(
      "cotes partiellement proportionnelles",
      "\u00E9galit\u00E9 partielle des pentes",
      "risques partiellement proportionnels",
      "\u00E9galit\u00E9 partielle des pentes",
      "\u00E9galit\u00E9 partielle des pentes"
    )
  } else if (free == "all") {
    c(
      "cotes non proportionnelles",
      "pentes in\u00E9gales",
      "risques non proportionnels",
      "pentes in\u00E9gales",
      "pentes in\u00E9gales"
    )
  } else {
    c(
      "cotes proportionnelles",
      "\u00E9galit\u00E9 des pentes",
      "risques proportionnels",
      "\u00E9galit\u00E9 des pentes",
      "\u00E9galit\u00E9 des pentes"
    )
  }
  hyp_en <- paste0(
    c(none = "", some = "partial ", all = "non-")[[free]],
    hyp_en
  )
  out <- sprintf(fr, link_fr, hyp_fr)
  names(out) <- sprintf(en, link_en, hyp_en)
  out
}
# nocov end

# Les familles de glm (spicy_glm_title_prefix()) et celles des modeles
# mixtes : lme4 (sans les quasi) et glmmTMB (.GLMMTMB_FAMILY_LABELS).
.FR_GLM_HEADS <- c(
  "Linear",
  "Logistic",
  "Probit",
  "Complementary log-log",
  "Log-binomial",
  "Binomial",
  "Poisson",
  "Gamma",
  "Inverse-Gaussian",
  "Gaussian",
  "Quasi-binomial",
  "Quasi-Poisson",
  "Quasi-likelihood",
  "Negative-binomial",
  "Tweedie"
)
.FR_MIXED_HEADS <- c(
  setdiff(
    .FR_GLM_HEADS,
    c("Quasi-binomial", "Quasi-Poisson", "Quasi-likelihood")
  ),
  "Negative-binomial (NB1)",
  "Negative-binomial (NB1-NB2)",
  "Beta",
  "Beta-binomial",
  "Ordered beta",
  "Conway-Maxwell-Poisson",
  "Conway-Maxwell-binomial",
  "Generalized Poisson",
  "Bell",
  "Log-normal",
  "Student-t",
  "Skew-normal"
)
# Les familles de comptage tronquees en zero de glmmTMB, seules ou en
# modele hurdle.
.FR_COUNT_HEADS <- c(
  "Poisson",
  "Negative-binomial",
  "Negative-binomial (NB1)",
  "Conway-Maxwell-Poisson",
  "Generalized Poisson"
)
# Le modele hurdle de glmmTMB : une famille de comptage tronquee en zero,
# ou une loi continue sans zero (ziGamma, lognormal, beta_family), avec
# une ziformula.
.FR_HURDLE_HEADS <- c(.FR_COUNT_HEADS, "Gamma", "Log-normal", "Beta")
# brglmFit refuse les familles quasi (?brglmFit).
.FR_BRGLM_HEADS <- setdiff(
  .FR_GLM_HEADS,
  c("Quasi-binomial", "Quasi-Poisson", "Quasi-likelihood")
)
# glmrob ajuste les familles binomiale, de Poisson, gaussienne et gamma, et
# refuse les familles quasi ("Robust GLM fitting not yet implemented").
.FR_GLMROB_HEADS <- c(
  "Linear",
  "Logistic",
  "Probit",
  "Complementary log-log",
  "Log-binomial",
  "Binomial",
  "Poisson",
  "Gamma",
  "Inverse-Gaussian",
  "Gaussian"
)
# geeglm refuse les familles quasi ("variance invalid").
.FR_GEE_HEADS <- setdiff(
  .FR_GLM_HEADS,
  c("Quasi-binomial", "Quasi-Poisson", "Quasi-likelihood")
)
.FR_BAYES_HEADS <- c(
  setdiff(
    .FR_GLM_HEADS,
    c("Quasi-binomial", "Quasi-Poisson", "Quasi-likelihood")
  ),
  "Beta",
  "Student-t",
  "Skew-normal",
  "Log-normal",
  "Weibull",
  "Exponential",
  "Geometric",
  "Beta-binomial"
)

.FR_TITLE_PREFIXES <- c(
  "Regression" = "R\u00E9gression",
  .fr_title_set(.FR_GLM_HEADS, "%s regression", "R\u00E9gression %s"),
  .fr_title_set(
    .FR_GLM_HEADS,
    "%s regression (fixed effects)",
    "R\u00E9gression %s (effets fixes)"
  ),
  "Regression (fixed effects)" = "R\u00E9gression (effets fixes)",
  # Les estimateurs de brglm2::brglmFit(), nommes comme son aide les nomme.
  .fr_title_set(
    .FR_BRGLM_HEADS,
    "%s regression (mean bias reduction)",
    "R\u00E9gression %s (r\u00E9duction du biais moyen)"
  ),
  .fr_title_set(
    .FR_BRGLM_HEADS,
    "%s regression (median bias reduction)",
    "R\u00E9gression %s (r\u00E9duction du biais m\u00E9dian)"
  ),
  .fr_title_set(
    .FR_BRGLM_HEADS,
    "%s regression (mixed bias reduction)",
    "R\u00E9gression %s (r\u00E9duction mixte du biais)"
  ),
  .fr_title_set(
    .FR_BRGLM_HEADS,
    "%s regression (Jeffreys-prior penalty)",
    "R\u00E9gression %s (p\u00E9nalit\u00E9 de la loi a priori de Jeffreys)"
  ),
  .fr_title_set(
    .FR_BRGLM_HEADS,
    "%s regression (bias correction)",
    "R\u00E9gression %s (correction du biais)"
  ),
  # La regression logistique de Firth (logistf) et ses deux corrections des
  # probabilites predites, FLIC et FLAC (Puhr et al. 2017).
  "Firth logistic regression" = "R\u00E9gression logistique de Firth",
  "Firth logistic regression with intercept correction (FLIC)" = "R\u00E9gression logistique de Firth avec correction de la constante (FLIC)",
  "Firth logistic regression with added covariate (FLAC)" = "R\u00E9gression logistique de Firth avec covariable ajout\u00E9e (FLAC)",
  .fr_title_set(
    setdiff(.FR_GLM_HEADS, c("Quasi-binomial", "Quasi-Poisson")),
    "Survey-weighted %s regression",
    "R\u00E9gression %s pond\u00E9r\u00E9e par le plan de sondage",
    form = "mid"
  ),
  "Survey-weighted regression" = "R\u00E9gression pond\u00E9r\u00E9e par le plan de sondage",
  .fr_title_set(
    .FR_GEE_HEADS,
    "Population-averaged %s regression (GEE)",
    "R\u00E9gression %s moyenn\u00E9e sur la population (GEE)",
    form = "mid"
  ),
  "Population-averaged regression (GEE)" = "R\u00E9gression moyenn\u00E9e sur la population (GEE)",
  # Les GLM robustes de robustbase::glmrob() (binomiale, Poisson, gaussienne,
  # gamma).
  .fr_title_set(
    .FR_GLMROB_HEADS,
    "Robust %s regression",
    "R\u00E9gression %s robuste",
    form = "mid"
  ),
  .fr_title_set(
    .FR_BAYES_HEADS,
    "Bayesian %s regression",
    "R\u00E9gression %s bay\u00E9sienne",
    form = "mid"
  ),
  "Bayesian regression" = "R\u00E9gression bay\u00E9sienne",
  "Bayesian zero-inflated Poisson regression" = "R\u00E9gression de Poisson bay\u00E9sienne (inflation de z\u00E9ros)",
  "Bayesian zero-inflated negative-binomial regression" = "R\u00E9gression binomiale n\u00E9gative bay\u00E9sienne (inflation de z\u00E9ros)",
  "Bayesian Poisson hurdle regression" = "R\u00E9gression de Poisson bay\u00E9sienne (mod\u00E8le hurdle)",
  "Bayesian negative-binomial hurdle regression" = "R\u00E9gression binomiale n\u00E9gative bay\u00E9sienne (mod\u00E8le hurdle)",
  .fr_title_set(
    .FR_MIXED_HEADS,
    "%s mixed-effects regression",
    "R\u00E9gression %s \u00E0 effets mixtes"
  ),
  .fr_two_part(.fr_title_set(
    .FR_MIXED_HEADS,
    "Zero-inflated %s mixed-effects regression",
    "R\u00E9gression %s \u00E0 effets mixtes (inflation de z\u00E9ros)",
    form = "mid"
  )),
  .fr_two_part(.fr_title_set(
    .FR_HURDLE_HEADS,
    "%s hurdle mixed-effects regression",
    "R\u00E9gression %s \u00E0 effets mixtes (mod\u00E8le hurdle)"
  )),
  .fr_title_set(
    .FR_COUNT_HEADS,
    "Zero-truncated %s mixed-effects regression",
    "R\u00E9gression %s tronqu\u00E9e en z\u00E9ro \u00E0 effets mixtes",
    form = "mid"
  ),
  # glmmTMB sans effet aleatoire : le titre a effets fixes de la meme
  # famille ("Beta regression" est deja le titre de betareg).
  .fr_title_set(
    setdiff(.FR_MIXED_HEADS, c(.FR_GLM_HEADS, "Beta")),
    "%s regression",
    "R\u00E9gression %s"
  ),
  # Les modeles a deux parties sans effet aleatoire sont nommes comme ceux
  # de pscl, dont les entrees suivent (Poisson et binomiale negative).
  .fr_two_part(.fr_title_set(
    setdiff(.FR_MIXED_HEADS, c("Poisson", "Negative-binomial")),
    "Zero-inflated %s regression",
    "R\u00E9gression %s (inflation de z\u00E9ros)",
    form = "mid"
  )),
  .fr_two_part(.fr_title_set(
    setdiff(.FR_HURDLE_HEADS, c("Poisson", "Negative-binomial")),
    "%s hurdle regression",
    "R\u00E9gression %s (mod\u00E8le hurdle)"
  )),
  .fr_title_set(
    .FR_COUNT_HEADS,
    "Zero-truncated %s regression",
    "R\u00E9gression %s tronqu\u00E9e en z\u00E9ro",
    form = "mid"
  ),
  # pscl : inflation de zeros et modele hurdle, nommes par la loi de
  # comptage.
  "Zero-inflated Poisson regression" = "R\u00E9gression de Poisson (inflation de z\u00E9ros)",
  "Zero-inflated negative-binomial regression" = "R\u00E9gression binomiale n\u00E9gative (inflation de z\u00E9ros)",
  "Zero-inflated geometric regression" = "R\u00E9gression g\u00E9om\u00E9trique (inflation de z\u00E9ros)",
  "Poisson hurdle regression" = "R\u00E9gression de Poisson (mod\u00E8le hurdle)",
  "Negative-binomial hurdle regression" = "R\u00E9gression binomiale n\u00E9gative (mod\u00E8le hurdle)",
  "Geometric hurdle regression" = "R\u00E9gression g\u00E9om\u00E9trique (mod\u00E8le hurdle)",
  # Les modeles ordinaux.
  .fr_ordinal_set("Cumulative %s regression (%s)", "R\u00E9gression %s (%s)"),
  .fr_ordinal_set(
    "Cumulative %s regression (%s)",
    "R\u00E9gression %s (%s)",
    free = "some"
  ),
  .fr_ordinal_set(
    "Cumulative %s regression (%s)",
    "R\u00E9gression %s (%s)",
    free = "all"
  ),
  .fr_ordinal_set(
    "Cumulative %s mixed-effects regression (%s)",
    "R\u00E9gression %s \u00E0 effets mixtes (%s)"
  ),
  .fr_ordinal_set(
    "Survey-weighted cumulative %s regression (%s)",
    "R\u00E9gression %s pond\u00E9r\u00E9e par le plan de sondage (%s)"
  ),
  # clmm en cloglog : ses liens cloglog et loglog sont inverses par
  # rapport a clm et glmmTMB (runehaubo/ordinal#76), le titre ne
  # revendique donc pas les risques proportionnels.
  "Cumulative complementary log-log mixed-effects regression" = "R\u00E9gression \u00E0 log-log compl\u00E9mentaire cumulatif \u00E0 effets mixtes",
  # Les liens flexibles de clm.
  "Cumulative Aranda-Ordaz regression (parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien d'Aranda-Ordaz (\u00E9galit\u00E9 des pentes)",
  "Cumulative Aranda-Ordaz regression (partial parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien d'Aranda-Ordaz (\u00E9galit\u00E9 partielle des pentes)",
  "Cumulative Aranda-Ordaz regression (non-parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien d'Aranda-Ordaz (pentes in\u00E9gales)",
  "Cumulative log-gamma regression (parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien log-gamma (\u00E9galit\u00E9 des pentes)",
  "Cumulative log-gamma regression (partial parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien log-gamma (\u00E9galit\u00E9 partielle des pentes)",
  "Cumulative log-gamma regression (non-parallel slopes)" = "R\u00E9gression cumulative \u00E0 lien log-gamma (pentes in\u00E9gales)",
  # La survie : Cox, les modeles AFT de survreg et les modeles
  # parametriques de flexsurv.
  "Cox proportional hazards regression" = "R\u00E9gression de Cox \u00E0 risques proportionnels",
  "Survey-weighted Cox proportional hazards regression" = "R\u00E9gression de Cox \u00E0 risques proportionnels pond\u00E9r\u00E9e par le plan de sondage",
  .fr_title_set(
    c("Weibull", "Exponential", "Log-normal", "Log-logistic", "Rayleigh"),
    "%s AFT regression",
    "R\u00E9gression AFT %s"
  ),
  # Les lois de survreg sans transformation modelisent T lui-meme : une
  # regression censuree, pas un modele AFT.
  "Censored regression (Gaussian)" = "R\u00E9gression censur\u00E9e (gaussienne)",
  "Censored regression (logistic)" = "R\u00E9gression censur\u00E9e (logistique)",
  "Censored regression (extreme value)" = "R\u00E9gression censur\u00E9e (valeurs extr\u00EAmes)",
  "Censored regression (Student t)" = "R\u00E9gression censur\u00E9e (t de Student)",
  .fr_title_set(
    c(
      "Weibull",
      "Weibull (PH)",
      "Log-normal",
      "Gompertz",
      "Gamma",
      "Exponential",
      "Log-logistic",
      "Generalized gamma",
      "Generalized F"
    ),
    "%s parametric survival regression",
    "R\u00E9gression de survie param\u00E9trique %s"
  ),
  "Royston-Parmar spline survival regression" = "R\u00E9gression de survie par splines de Royston-Parmar",
  # Les GAM de mgcv : "GAM" est masculin.
  "Generalized additive model (GAM)" = "Mod\u00E8le additif g\u00E9n\u00E9ralis\u00E9 (GAM)",
  "Logistic GAM" = "GAM logistique",
  "Probit GAM" = "GAM probit",
  "Complementary log-log GAM" = "GAM log-log compl\u00E9mentaire",
  "Log-binomial GAM" = "GAM log-binomial",
  "Binomial GAM" = "GAM binomial",
  "Poisson GAM" = "GAM de Poisson",
  "Gamma GAM" = "GAM gamma",
  "Inverse-Gaussian GAM" = "GAM gaussien inverse",
  "Gaussian GAM" = "GAM gaussien",
  "Quasi-binomial GAM" = "GAM quasi-binomial",
  "Quasi-Poisson GAM" = "GAM quasi-Poisson",
  "Quasi-likelihood GAM" = "GAM de quasi-vraisemblance",
  "Negative-binomial GAM" = "GAM binomial n\u00E9gatif",
  "Tweedie GAM" = "GAM de Tweedie",
  "Beta GAM" = "GAM b\u00EAta",
  "Student-t GAM" = "GAM t de Student",
  "Zero-inflated Poisson GAM" = "GAM de Poisson (inflation de z\u00E9ros)",
  "Cumulative logit GAM (proportional odds)" = "GAM \u00E0 logit cumulatif (cotes proportionnelles)",
  "Cox proportional hazards GAM" = "GAM de Cox \u00E0 risques proportionnels",
  "Censored normal GAM" = "GAM normal censur\u00E9",
  "Censored logistic GAM" = "GAM logistique censur\u00E9",
  "Censored Poisson GAM" = "GAM de Poisson censur\u00E9",
  "Censored Box-Cox normal GAM" = "GAM normal censur\u00E9 de Box-Cox",
  "Grouped-family GAM" = "GAM \u00E0 familles group\u00E9es",
  # Les titres uniques des autres moteurs.
  "Linear regression (robust SE)" = "R\u00E9gression lin\u00E9aire (ES robustes)",
  "Linear regression (classical SE)" = "R\u00E9gression lin\u00E9aire (ES classiques)",
  "Linear regression (no SE computed)" = "R\u00E9gression lin\u00E9aire (sans ES)",
  "IV regression (robust SE)" = "R\u00E9gression par variables instrumentales (ES robustes)",
  "IV regression (classical SE)" = "R\u00E9gression par variables instrumentales (ES classiques)",
  "IV regression (no SE computed)" = "R\u00E9gression par variables instrumentales (sans ES)",
  "Linear regression (robust SE, fixed effects)" = "R\u00E9gression lin\u00E9aire (ES robustes, effets fixes)",
  "Linear regression (classical SE, fixed effects)" = "R\u00E9gression lin\u00E9aire (ES classiques, effets fixes)",
  "Linear regression (no SE computed, fixed effects)" = "R\u00E9gression lin\u00E9aire (sans ES, effets fixes)",
  "IV regression (robust SE, fixed effects)" = "R\u00E9gression par variables instrumentales (ES robustes, effets fixes)",
  "IV regression (classical SE, fixed effects)" = "R\u00E9gression par variables instrumentales (ES classiques, effets fixes)",
  "IV regression (no SE computed, fixed effects)" = "R\u00E9gression par variables instrumentales (sans ES, effets fixes)",
  "IV regression (2SLS)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s)",
  "IV regression (2SLS, fixed effects)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s, effets fixes)",
  "IV regression (two-stage M-estimator)" = "R\u00E9gression par variables instrumentales (estimateur M en deux \u00E9tapes)",
  "IV regression (two-stage MM-estimator)" = "R\u00E9gression par variables instrumentales (estimateur MM en deux \u00E9tapes)",
  # Les mod\u00E8les de panel de plm.
  "Linear regression (random effects)" = "R\u00E9gression lin\u00E9aire (effets al\u00E9atoires)",
  "Linear regression (first differences)" = "R\u00E9gression lin\u00E9aire (premi\u00E8res diff\u00E9rences)",
  "Linear regression (between effects)" = "R\u00E9gression lin\u00E9aire (effets inter)",
  "IV regression (2SLS, first differences)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s, premi\u00E8res diff\u00E9rences)",
  "IV regression (2SLS, between effects)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s, effets inter)",
  "IV regression (G2SLS, random effects)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s g\u00E9n\u00E9ralis\u00E9s, effets al\u00E9atoires)",
  "IV regression (EC2SLS, random effects)" = "R\u00E9gression par variables instrumentales (doubles moindres carr\u00E9s \u00E0 composantes d'erreur, effets al\u00E9atoires)",
  "Robust linear regression (M-estimator)" = "R\u00E9gression lin\u00E9aire robuste (estimateur M)",
  "Robust linear regression (MM-estimator)" = "R\u00E9gression lin\u00E9aire robuste (estimateur MM)",
  "Robust linear regression (S-estimator)" = "R\u00E9gression lin\u00E9aire robuste (estimateur S)",
  "Beta regression" = "R\u00E9gression b\u00EAta",
  "Probit beta regression" = "R\u00E9gression b\u00EAta probit",
  "Complementary log-log beta regression" = "R\u00E9gression b\u00EAta log-log compl\u00E9mentaire",
  "Log-log beta regression" = "R\u00E9gression b\u00EAta log-log",
  "Cauchit beta regression" = "R\u00E9gression b\u00EAta cauchit",
  "Log-link beta regression" = "R\u00E9gression b\u00EAta \u00E0 lien log",
  "Extended-support beta regression" = "R\u00E9gression b\u00EAta \u00E0 support \u00E9tendu",
  "Probit extended-support beta regression" = "R\u00E9gression b\u00EAta probit \u00E0 support \u00E9tendu",
  "Complementary log-log extended-support beta regression" = "R\u00E9gression b\u00EAta log-log compl\u00E9mentaire \u00E0 support \u00E9tendu",
  "Log-log extended-support beta regression" = "R\u00E9gression b\u00EAta log-log \u00E0 support \u00E9tendu",
  "Cauchit extended-support beta regression" = "R\u00E9gression b\u00EAta cauchit \u00E0 support \u00E9tendu",
  "Log-link extended-support beta regression" = "R\u00E9gression b\u00EAta \u00E0 support \u00E9tendu et \u00E0 lien log",
  "Tobit regression" = "R\u00E9gression tobit",
  "Quantile regression" = "R\u00E9gression quantile",
  "Nonlinear least squares regression" = "R\u00E9gression par moindres carr\u00E9s non lin\u00E9aires",
  "Heckman selection model" = "Mod\u00E8le de s\u00E9lection de Heckman",
  "Heckman selection model (binary outcome)" = "Mod\u00E8le de s\u00E9lection de Heckman (r\u00E9sultat binaire)",
  "Treatment-effects model" = "Mod\u00E8le \u00E0 effet de traitement",
  "Generalized least squares" = "Moindres carr\u00E9s g\u00E9n\u00E9ralis\u00E9s",
  "Mixed model for repeated measures" = "Mod\u00E8le mixte pour mesures r\u00E9p\u00E9t\u00E9es",
  "Discrete-choice multinomial logit" = "Logit multinomial de choix discret",
  "Discrete-choice nested logit" = "Logit embo\u00EEt\u00E9 de choix discret",
  "Discrete-choice paired combinatorial logit" = "Logit combinatoire par paire de choix discret",
  "Discrete-choice heteroscedastic logit" = "Logit h\u00E9t\u00E9rosc\u00E9dastique de choix discret",
  "Discrete-choice mixed logit" = "Logit mixte de choix discret",
  "Discrete-choice multinomial probit" = "Probit multinomial de choix discret",
  "Multinomial logistic regression" = "R\u00E9gression logistique multinomiale",
  "Adjacent-category logit regression" = "R\u00E9gression logit par cat\u00E9gories adjacentes",
  "Continuation-ratio regression" = "R\u00E9gression \u00E0 rapports de continuation",
  "Stopping-ratio regression" = "R\u00E9gression \u00E0 rapports d'arr\u00EAt",
  "Vector generalized linear model" = "Mod\u00E8le lin\u00E9aire g\u00E9n\u00E9ralis\u00E9 vectoriel"
)

# Les titres qui nomment deja un modele, et leur pluriel : la note de type
# ("Modeles de %s.") les nommerait deux fois.
.FR_TITLE_PLURALS <- c(
  "Heckman selection model" = "Mod\u00E8les de s\u00E9lection de Heckman",
  "Heckman selection model (binary outcome)" = "Mod\u00E8les de s\u00E9lection de Heckman (r\u00E9sultat binaire)",
  "Treatment-effects model" = "Mod\u00E8les \u00E0 effet de traitement",
  "Mixed model for repeated measures" = "Mod\u00E8les mixtes pour mesures r\u00E9p\u00E9t\u00E9es",
  "Vector generalized linear model" = "Mod\u00E8les lin\u00E9aires g\u00E9n\u00E9ralis\u00E9s vectoriels"
)

# ---- Les lois des notes de survie ------------------------------------------
# Le nom d'une loi de survie dans la note ("Distribution : log-normale"),
# en face du nom anglais que donne .surv_title_dist(), dans le vocabulaire
# des titres francais. Un nom absent garde sa forme anglaise : les noms
# propres (Weibull, Gompertz, Rayleigh) et le nom qu'un utilisateur a donne
# a sa propre loi.
.FR_SURV_DIST_NAMES <- c(
  "Weibull (PH)" = "Weibull (risques proportionnels)",
  "Log-normal" = "log-normale",
  "Gamma" = "gamma",
  "Exponential" = "exponentielle",
  "Log-logistic" = "log-logistique",
  "Generalized gamma" = "gamma g\u00E9n\u00E9ralis\u00E9e",
  "Generalized F" = "F g\u00E9n\u00E9ralis\u00E9e",
  "Royston-Parmar spline" = "spline de Royston-Parmar",
  "Gaussian" = "gaussienne",
  "Logistic" = "logistique",
  "Extreme value" = "valeurs extr\u00EAmes",
  "Student t" = "t de Student"
)
