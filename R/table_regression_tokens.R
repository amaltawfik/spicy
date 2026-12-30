#' Column and fit-statistic tokens in table_regression()
#'
#' @description
#' Two vector arguments (`show_columns` and `show_fit_stats`)
#' accept named tokens that select **what** to display and in
#' **what order**. All tokens are lowercase
#' (snake_case for compound tokens). Group tokens
#' (`"all_b"`, `"all_ame"`, ...) expand to a fixed vector of
#' atomic tokens; see
#' `r spicy:::.sec_link("\x60show_columns\x60: per-coefficient columns")` below.
#'
#' @details
#' # `show_columns`: per-coefficient columns
#'
#' `r spicy:::.sec_anchor("\x60show_columns\x60: per-coefficient columns")`
#'
#' \if{latex}{\out{\raggedright{}}}Each token = one displayed column.
#'
#' \itemize{
#'   \item Coefficient family: `"b"`, `"beta"` (standardized),
#'     `"se"`, `"ci"`, `"t"`, `"p"`.
#'   \item Adjusted p-value: `"p_adj"`, the p-value adjusted by
#'     `p_adjust`, beside the unadjusted one in `"p"`. It needs a
#'     `p_adjust` method.
#'   \item Degrees of freedom: `"df"`, those of each coefficient's t
#'     test, the `df` of `tidy()`. They can differ from row to row: the
#'     Satterthwaite df of a cluster-robust `vcov = "CR2"` or of an
#'     `lmerTest` fit, the Kenward-Roger df, the containment df of an `lme`
#'     fit. A whole df
#'     prints without decimals, another with one (`1.9`). A z test leaves
#'     its cell blank, and so does a model of z tests beside one of t
#'     tests; the token is refused when no model of the table has a t
#'     test. The rows of a random effect or of a smooth term, which have
#'     no t, show a dash, as in the `"t"` column. The header reads df,
#'     ddl in French. Opt-in: no group token holds it.
#'   \item Imputed data: `"fmi"`, the fraction of missing information of
#'     each coefficient (Barnard & Rubin 1999), for a model fitted on
#'     multiply imputed data. The other models of the table leave it blank,
#'     and the token is refused when there is no such model.
#'   \item Marginal effects: `"ame"`, `"ame_se"`, `"ame_ci"`,
#'     `"ame_p"`, `"ame_df"`. `"p"` always refers to the B-coefficient
#'     p-value; for the AME-specific p-value use `"ame_p"`. `"ame_df"`
#'     gives the degrees of freedom of each AME's t test (the
#'     Satterthwaite df under `vcov = "CR2"`), under the header of
#'     `"df"` and with its rules: blank under a z test, refused when no
#'     AME of the table has a t test.
#'   \item Partial effect sizes (`lm` only): `"partial_f2"`,
#'     `"partial_eta2"`, `"partial_omega2"`, each with a paired
#'     `_ci` companion (`"partial_f2_ci"`, `"partial_eta2_ci"`,
#'     `"partial_omega2_ci"`).
#'   \item Term-level test: `"partial_chi2"` and its twin
#'     `"partial_f"`, for the classes whose `columns` cell names them in
#'     [table_regression_models()]. By default
#'     (`partial_type = "II"`) each term is tested under the
#'     marginality-respecting hypothesis that excludes any higher-order
#'     interaction containing it (the `car::Anova(type = 2)` convention),
#'     so the value does not depend on the factor coding.
#'     `partial_type = "III"` keeps the interactions and tests the term
#'     in a sum-to-zero coding (see
#'     `r spicy:::.sec_link("Term-level tests", "table_regression")`
#'     in [table_regression()]). For `glm` the term-level test is
#'     the F that `anova(reduced, full, test = "F")` reports when the
#'     dispersion is estimated, the likelihood-ratio chi-square
#'     otherwise: `"partial_f"`,
#'     \eqn{F = (\Delta D / q) / \hat\phi}{F = (Delta D / q) / phi}
#'     on \eqn{(q, df)} degrees of freedom, \eqn{q} the term's and
#'     \eqn{df} the residual degrees of freedom of the model, with
#'     \eqn{\hat\phi}{phi} the dispersion `summary()` estimates, for
#'     gaussian, Gamma, inverse Gaussian, Tweedie,
#'     `MASS::negative.binomial(theta)` fitted by `glm()` and the quasi
#'     families (the value `car::Anova(type = 2, test.statistic = "F",
#'     error.estimate = "dispersion")` reports; car's default Pearson
#'     estimate differs by the IRLS convergence error only, and
#'     `drop1(test = "F")` divides by the deviance dispersion instead);
#'     `"partial_chi2"`, the likelihood-ratio chi-square (Long & Freese
#'     2014 Sections 3.2.2, 3.2.4), for binomial, Poisson and
#'     `MASS::glm.nb`. For `lm`, `"partial_f"` is the F of
#'     `car::Anova(type = 2)` (`type = 3` under `partial_type = "III"`),
#'     the F the variance-explained partials are built on, so a gaussian `glm` and its `lm()` twin print the same
#'     value. A token is refused when no model of the table carries it,
#'     and when a model carries the other one while that one is not
#'     requested (each test has its own column: ask for both). For
#'     `coxph`, `survreg` and `polr`, `"partial_chi2"` is the
#'     likelihood-ratio chi-square of `car::Anova(type = 2,
#'     test.statistic = "LR")` (`drop1(test = "Chisq")` for an additive
#'     model), from refits of the model's own call without the term, on
#'     the rows of the model: strata, clusters, weights, ties, offset and
#'     distribution are kept. A refit that fails or does not converge
#'     leaves the cell empty, with a warning. Like `update()`, a refit
#'     reads the data the model's call names: if that data has changed
#'     since the fit, every cell of the model is left empty, with one
#'     warning. The degrees of freedom count the coefficients the term
#'     adds, so a term that adds none (an aliased term) has an empty
#'     cell.
#'     The test each model shows, by class, `partial_type` and variance
#'     (the note names it):
#'     \itemize{
#'       \item `lm`, `"partial_f"`: the classical F, from refits under
#'         Type II, from the sum-to-zero coefficients under Type III.
#'       \item `glm` whose dispersion is fixed, `"partial_chi2"`: the
#'         likelihood ratio, from refits under Type II, from a refit on the
#'         sum-to-zero design under Type III.
#'       \item `glm` whose dispersion is estimated, `"partial_f"`: the F
#'         of the deviance change over the dispersion, from the same
#'         refits under both types.
#'       \item `coxph`, `survreg`, `tobit`, `polr`, `"partial_chi2"`: the
#'         likelihood ratio under Type II, the Wald chi-square with the
#'         model's variance under Type III.
#'       \item `brglmFit`, `"partial_chi2"`: the Wald chi-square under
#'         both types (with `type = "ML"`, the test of the same `glm()`).
#'         `logistf`: the penalized likelihood ratio under both types.
#'       \item Mixed-effects models, `"partial_chi2"`: the Wald
#'         chi-square under both types.
#'       \item Every class, under a robust or cluster-robust variance (the
#'         `vcov` argument, or a `coxph` or `survreg` fit with `cluster`
#'         or `robust = TRUE`): the Wald test with that variance under
#'         both types, the chi-square \eqn{W} for `"partial_chi2"` and
#'         the F \eqn{W / q} for `"partial_f"`. The Wald F is tested on
#'         the distribution of the coefficient tests of the same model:
#'         on \eqn{(q, d)} when they are t tests on \eqn{d} df (the
#'         residual df, \eqn{G - 1}, or the value of `df`), on
#'         \eqn{(q, \infty)}{(q, Inf)} when they are z tests. The Wald
#'         chi-square keeps its \eqn{\chi^2(q)}{chi-square(q)}
#'         distribution, whatever `df`.
#'       \item `lm`, and `glm` whose dispersion is estimated, under
#'         `vcov = "CR0"` to `"CR3"` without `df`: the
#'         coefficients are t tests on df of their own, and
#'         `"partial_f"` is the approximate Hotelling's T-squared (HTZ)
#'         test with cluster-robust df, equal to the t test of the
#'         coefficient when the term has one df. With `df`, it is the
#'         Wald F on \eqn{(q, df)}.
#'     }
#'     The variance-explained partials of an `lm` keep the classical F
#'     under a robust variance: they are functions of the sums of
#'     squares, which the variance estimator does not change.
#'     For the mixed models, `"partial_chi2"` is the Wald chi-square
#'     of the same hypothesis, and `"partial_f"` the Kenward-Roger F of
#'     an `lmer` fit under `vcov = "kenward-roger"`; see
#'     [table_regression_mixed]. Rendered as `value (df)` to
#'     disambiguate factor terms (k-1 df) from numeric terms (1 df),
#'     and the partial F as `F (q, df)` with both of its degrees of
#'     freedom, `3.45 (2, 28)`, as Stata and SAS report them: each cell
#'     carries the residual df of its own model, and the note defines
#'     the statistic only. The console and the rich outputs (tinytable,
#'     gt, flextable, Word, the clipboard) print the test in one column
#'     under the statistic's header, and Excel writes the statistic as a
#'     number with its df in the number format (`0.00" (2, 28)"`).
#'     `output = "data.frame"` and [as_structured()] keep the statistic
#'     and its df as numbers, in the statistic's column, then
#'     `"<column>: df"` and, for the F, `"<column>: residual df"`.
#'     `tidy()` has them in `df` and `df.residual`, and `inline()` cites
#'     the statistic alone. The test and the partial effect sizes belong
#'     to the whole term: under the header row of a factor (the grouped
#'     `factor_layout`) they are shown once, on that row, and the level
#'     rows leave the cell empty. In the flat layout each level row
#'     carries them. `tidy()` and the long output keep them
#'     on every level row, and `inline()` reads them by the variable, or
#'     by the variable and any of its levels.
#'   \item The p-value of the term-level test: `"partial_p"`, on the rows
#'     of `"partial_f"` and `"partial_chi2"`, for the same classes. It is
#'     the p-value of the test those columns print (of the F when an
#'     `lmer` fit shows both), with the same
#'     `partial_type`, variance and degrees of freedom, formatted as the
#'     `"p"` column. Its header names the test, p (F) or
#'     p (\eqn{\chi^2}{chi2}), model by model, so that it never reads as
#'     the p-value of a coefficient:
#'     `"p"` keeps the p-values of the coefficients. In a table of outcomes
#'     whose models have different tests, the header is p alone and the note
#'     names the tests; beside the `"p"` column it names them all. The column can be
#'     shown without the statistic, and the note then still defines the
#'     test; renamed by `column_labels`, its header is defined in the note
#'     as the p-value of that test, as a renamed `"partial_f"` or
#'     `"partial_chi2"` keeps its test there. No stars mark it. Under `p_adjust`, the term tests of each
#'     model are a family of their own, one test per term, and the note
#'     gives that adjustment under the header of the column. In
#'     [p_adjust_tables()], they form a family of their own over the
#'     regression tables that show the column.
#'   \item Collinearity: `"vif"`, the variance inflation factor of each
#'     term of the mean model, for the classes the column `vif` of
#'     [table_regression_models()] marks. It is the generalized variance
#'     inflation factor of Fox & Monette (1992) raised to the power
#'     \eqn{1/df}{1/df}, \eqn{df}{df} the
#'     number of coefficients of the term: the ordinary VIF of a term of
#'     one coefficient, comparable across terms, and the same whatever the
#'     coding of a factor. It is the square of the
#'     \eqn{GVIF^{1/(2\,df)}}{GVIF^(1/(2 df))} of Fox & Weisberg (2019,
#'     section 8.8), which is on the scale of the standard errors.
#'     `tidy()` carries \eqn{df}{df} beside the value, from which the
#'     generalized factor is `estimate^df`. The value comes from the
#'     correlations of the coefficients under the model's own variance,
#'     whatever `vcov`: it describes the collinearity of the predictors,
#'     not the estimator of the standard errors. A fit whose variance is a
#'     sandwich or a robust one (`lm_robust`, `rlm`, `lmrob`, `rq`) takes
#'     that of least squares on its design, and a `geeglm` fit its
#'     variance under the working correlation. The other parameters of a
#'     fit (thresholds, scale, precision, zero part, selection equation)
#'     are left out. With absorbed fixed effects (fixest, a within `plm`),
#'     the value is that of the predictors within the groups: an `lm` with
#'     the indicators of the groups would also count the correlation of a
#'     predictor with them. The terms that take part
#'     in an interaction, and the interaction itself, have an empty cell
#'     and the note says so: their value would depend on where the other
#'     variable is centered. A two-step selection fit, a model
#'     without intercept that nothing stands for, with an aliased
#'     coefficient or with fewer than two terms has no VIF, with a
#'     warning. The value is shown once per term, as the term-level tests
#'     are, with `digits` decimals. The token is refused for the other
#'     classes, for models fitted on imputed data and in
#'     [table_regression_uv()] and [table_regression_outcomes()]. Opt-in:
#'     no group token holds it.
#'   \item Variance explained per fit (`lm` only): `"r2"`, `"adj_r2"`.
#'     Like `"n"`, these are *per-fit* columns: they are populated by
#'     [table_regression_uv()] screens, where each predictor block is
#'     its own model (its value on the predictor's row, or on the header
#'     row of a factor) and the \eqn{R^2}{R^2} answers "how much of the
#'     outcome does this predictor explain on its own". A model whose
#'     \eqn{R^2}{R^2} is a single model-level number drops the column
#'     and reports it in the fit-statistics rows instead (the `"r2"` /
#'     `"adj_r2"` tokens of `show_fit_stats`, on by default for `lm`).
#'     Refused for classes with no least-squares variance partition
#'     (`glm`, `coxph`, ...), where only competing pseudo-\eqn{R^2}{R^2}
#'     measures exist: name the one you want in `show_fit_stats`.
#'   \item Sample columns: `"n"`, the per-row n, headed "n", populated by
#'     [table_regression_uv()] screens (each predictor block is its
#'     own fit); models without per-row n data drop the column.
#'     `"n_events"`, the outcome event counts as `events/total`, per
#'     factor level (reference row included) and model totals on
#'     continuous rows, computed on each model's own estimation
#'     sample (STROBE item 16's "data behind the measures of association",
#'     Vandenbroucke et al. 2007; NEJM-style `no. of events/total no.`).
#'     For binary (binomial) outcomes and right-censored Cox fits, of the
#'     classes whose `columns` cell names it in
#'     [table_regression_models()]. Other models raise
#'     `spicy_invalid_input`.
#'   \item Survival estimands (`coxph`, `cph`, `svycoxph`, `survreg` and
#'     `flexsurvreg`): `"rmst"`, `"rmst_se"`, `"rmst_ci"`, `"rmst_p"` (restricted-mean-
#'     survival-time difference over `[0, tau]`) and
#'     `"risk_diff"`, `"risk_diff_se"`, `"risk_diff_ci"`,
#'     `"risk_diff_p"` (cumulative-incidence difference at
#'     `at_time`), by g-computation from the fitted model with
#'     bootstrap inference. The horizon arguments are required;
#'     see `r spicy:::.arg_link("tau", "table_regression")` /
#'     `r spicy:::.arg_link("at_time", "table_regression")` in
#'     [table_regression()] and [table_regression_survival].
#'   \item Bayesian fits: `"pd"` (probability of direction) and
#'     `"rhat"`, `"ess_bulk"`, `"ess_tail"`, `"mcse"` (per-coefficient
#'     sampler diagnostics and the Monte Carlo standard error of the
#'     displayed posterior median), all-Bayesian tables only; see
#'     [table_regression_bayesian].
#' }
#'
#' **Group tokens** (presets) expand to a fixed atomic vector
#' before validation:
#'
#' \itemize{
#'   \item `"all_b"`         -> `c("b", "se", "ci", "p")`
#'   \item `"all_b_compact"` -> `c("b", "se", "p")`
#'   \item `"all_b_full"`    -> `c("b", "se", "ci", "t", "p")`
#'   \item `"all_beta"`      -> `c("b", "beta", "se", "ci", "p")`
#'   \item `"all_ame"`       -> `c("ame", "ame_se", "ame_ci", "ame_p")`
#'   \item `"all_ame_compact"` -> `c("ame", "ame_p")`
#'   \item `"all_f2"` / `"all_eta2"` / `"all_omega2"` -> `partial_*`
#'     + its `_ci` companion.
#' }
#'
#' Mix groups and atomic tokens:
#' `show_columns = c("all_b", "ame", "ame_p")`. Duplicates after
#' expansion are deduplicated; the order of tokens controls the
#' order of the displayed columns. If `standardized != "none"` and
#' `"beta"` is not already requested, it is auto-injected after
#' `"b"`. Asking for `"beta"` while `standardized = "none"` raises
#' `spicy_invalid_input`.
#'
#' **Default** (`show_columns = NULL`) is context-aware:
#' `"all_b"` for a single model (the layout of the APA Manual 7
#' sample regression tables, Tables 7.16 and 7.17, pp. 219-220),
#' `"all_b_compact"` for two or more models (CI dropped to fit the
#' side-by-side layout; restore it explicitly when needed).
#'
#' **Fit statistics alone** (`show_columns = "none"`): no coefficient
#' row or column. Each model has one column, headed by its label (the
#' outcome, "Model 1", a name of the list or `model_labels`, as for the
#' column groups of the full table; "Model 1" for a single model), and
#' the rows are the fit statistics of `show_fit_stats`, in its order,
#' the change rows of `nested = TRUE` included. The title is the one of
#' the full table; the note keeps what describes the models and their
#' fit, and leaves out what describes coefficients. Models with
#' different outcomes get an Outcome row by the rule of `outcome_labels`
#' (`outcome_labels = FALSE` removes it). `"none"` goes alone, and
#' `show_fit_stats = FALSE` is refused with it, as is `layout =
#' "stacked"`; an empty `show_columns` (`character(0)`, `FALSE`) is an
#' error that points to `"none"`. The arguments that act on coefficients
#' only are ignored, with one `spicy_ignored_arg` warning naming those
#' set to other than their default: `ci_level`, `ci_method`, `tau`,
#' `at_time`, `standardized`, `exponentiate`, `ame_type`, `p_adjust`,
#' `keep`, `drop`, `show_intercept`, `show_thresholds`,
#' `show_components`, `intercept_position`, `factor_layout`,
#' `reference_style`, `reference_label`, `fit_stats_layout`, `ci_layout`,
#' `se_layout`, `show_re`, `re_scale`, `re_columns`, `re_test`, `re_ci`, `stars`,
#' `effect_size_digits`, and `vcov`, `cluster` and `boot_n` unless
#' `nested = TRUE` (where a robust `vcov` gives the Wald change rows).
#' An information criterion (AIC, BIC, deviance, ...) shown for models
#' fitted to different numbers of observations or to different outcomes
#' raises a `spicy_caveat` warning: its differences compare nothing.
#' `tidy()` returns no row, `glance()` one row per model, and
#' `inline()` cites a statistic of a model: `inline(tbl, "aic", model =
#' 2)`. [table_regression_uv()] refuses the token.
#'
#' # `show_fit_stats`: model-level rows below the coefficients
#'
#' \if{latex}{\out{\raggedright{}}}\itemize{
#'   \item Counts: `"nobs"`, `"weighted_nobs"`, `"n_events"` (Cox
#'     models: number of events, reported alongside `n` per the
#'     field convention; blank for other classes). `"nobs"` and the
#'     BIC follow the engine's [stats::nobs()], which for a weighted
#'     `polr` or `clm` fit is the sum of the weights.
#'   \item Variance explained: `"r2"` and `"adj_r2"` (least-squares fits:
#'     linear, robust, instrumental-variable and `feols`; `"r2"` alone
#'     for `rms::ols`, `"adj_r2"` alone for GAMs), `"omega2"` (`lm` only).
#'   \item \eqn{R^2}{R^2} outside least squares (`glm`, `polr`, `clm`,
#'     `multinom` and `rms::lrm` fits): `"pseudo_r2_tjur"` (Tjur 2009;
#'     binomial models only), `"pseudo_r2_mcfadden"` (McFadden 1974),
#'     `"pseudo_r2_nagelkerke"` (Nagelkerke 1991) and `"r2_deviance"`
#'     (Cameron & Windmeijer 1997; `glm` families other than the
#'     binomial). What each one computes, and which a family shows by
#'     default, is in
#'     `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#'     in [table_regression()].
#'   \item Robust \eqn{R^2}{R^2} of an MM-estimator
#'     (`robustbase::lmrob` only, in its default): `"r2_robust"` and
#'     `"adj_r2_robust"`, the weighted coefficient of determination of
#'     Renaud & Victoria-Feser (2010) and its adjusted form, the values
#'     `summary()` reports. They are not the least-squares `"r2"`.
#'   \item Pseudo-\eqn{R^2}{R^2} of a beta regression
#'     (`betareg::betareg` only, on request): `"pseudo_r2_ferrari"`, the
#'     squared correlation between the linear predictor of the mean and
#'     the response on the scale of the mean link (Ferrari &
#'     Cribari-Neto 2004), the value `summary()` reports.
#'   \item Residual scale: `"sigma"`, `"rmse"`. `"sigma"` is the lm
#'     \eqn{\hat{\sigma}}{sigma-hat}, also for `estimatr::lm_robust()`,
#'     `estimatr::iv_robust()` and `ivreg`, where an IV fit takes the
#'     residuals of its structural equation. Under weights, it is the
#'     residual standard deviation of an observation of weight 1, as in
#'     `summary()`, and it changes with the scale of the weights. For glm and the GLM-like `fixest`
#'     fits, it is the square root of the dispersion (so a gaussian glm
#'     reads as lm), and 1 when the family fixes it (binomial, Poisson).
#'     For `survreg`, it is the scale \eqn{\sigma}{sigma} of
#'     \eqn{\log T = X'\beta + \sigma W}{log T = X'beta + sigma W} for the
#'     distributions fitted on \eqn{\log T}{log T} (the standard deviation
#'     of \eqn{\log T}{log T} for the log-normal), and of
#'     \eqn{T = X'\beta + \sigma W}{T = X'beta + sigma W} for those that
#'     model \eqn{T}{T} itself (gaussian, logistic, extreme value, t),
#'     blank when strata give one scale per stratum. For `glmmTMB`, it is
#'     the same square root for the gaussian, Gamma and Tweedie families,
#'     and the fixed 1 of Poisson and binomial. It is blank for the
#'     negative-binomial and beta fits below, whose dispersion has its
#'     own row, and for the other `glmmTMB` families, whose `sigma()` is
#'     a family-specific parameter. For `mgcv::gam` and `bam`, a glm
#'     family follows the glm rule; an extended family shows the square
#'     root of its scale only when the GAM estimates one (`tw()`), and is
#'     blank otherwise (an estimated `nb()`, `betar()`, `scat()`, `ziP()`,
#'     `ocat()`):
#'     mgcv fixes their scale at 1. For a tobit of `VGAM::vglm`, it is the
#'     standard deviation of the latent outcome.
#'     For `MASS::rlm` and `robustbase::lmrob`, it is the robust scale of
#'     the residuals the fit estimated.
#'     `"rmse"` is the root mean squared residual on the response scale,
#'     \eqn{\sqrt{\sum w e^2 / \sum w}}{sqrt(sum(w e^2) / sum(w))} under prior
#'     weights (without a degrees-of-freedom correction), taken over the
#'     trials for a grouped binomial fit (whole numbers of trials and
#'     successes): it gives the RMSE of its 0/1 rows.
#'   \item Outliers (`robustbase::lmrob` only, on request):
#'     `"n_outliers"`, the number of observations whose robustness weight
#'     is below the threshold of the fit, the rule `summary()` of the fit
#'     reports them by: `control$eps.outlier`, 0.1 / n by default. The row
#'     label names the threshold.
#'   \item Survey designs (`survey::svyglm` only): `"eff_p"`, the
#'     effective number of parameters of the design (the first element
#'     of survey's `extractAIC`, the sum of the Rao-Scott eigenvalues).
#'     Opt-in and distinct from `"aic"`, which reports the design-based
#'     AIC of Lumley & Scott (2015). Blank for other classes.
#'   \item Bayesian fits only: `"r2_bayes"` (posterior-median
#'     Bayesian \eqn{R^2}{R^2}, Gelman et al. 2019, in the all-Bayesian
#'     default), `"elpd_loo"` and `"looic"` (PSIS-LOO expected log
#'     predictive density and its deviance-scale twin, Vehtari et al.
#'     2017; opt-in, a few seconds per model; the footer discloses the
#'     elpd standard error), and `"waic"` (Watanabe-Akaike; PSIS-LOO is
#'     generally preferred). See [table_regression_bayesian].
#'   \item Negative-binomial dispersion. NB2 fits (`MASS::glm.nb`,
#'     `lme4::glmer.nb`, `fixest::fenegbin`, `mgcv::gam` with `nb()`,
#'     `pscl::zeroinfl` and `pscl::hurdle` with `dist = "negbin"`, whose
#'     theta is that of the count part, and `glmmTMB` with `nbinom2` or
#'     `truncated_nbinom2`): `"theta"`
#'     (\eqn{V = \mu + \mu^2/\theta}{V = mu + mu^2/theta}) and `"alpha"`
#'     (\eqn{= 1/\theta}{= 1/theta}, the Stata `nbreg` convention).
#'     NB1 fits (`glmmTMB` with `nbinom1` or `truncated_nbinom1`):
#'     `"delta"` (\eqn{V = \mu(1 + \delta)}{V = mu(1 + delta)}, the
#'     \eqn{\delta}{delta} of Stata's `nbreg, dispersion(constant)`).
#'   \item Beta precision: `"phi"`. In beta regression
#'     (`betareg::betareg`, `mgcv::gam` with `betar()`, and `glmmTMB`
#'     with `beta_family()`), \eqn{Var(y) = \mu(1-\mu)/(1+\phi)}{Var(y) =
#'     mu(1-mu)/(1+phi)} (Ferrari & Cribari-Neto 2004; higher
#'     \eqn{\phi}{phi} = less dispersion). For `glmmTMB` with
#'     `betabinomial()` or `ordbeta()`, \eqn{\phi}{phi} is the precision
#'     parameter of the beta part. A constant precision is
#'     back-transformed from its link, so `y ~ x | 1` reports the
#'     same \eqn{\phi}{phi} as `y ~ x`.
#'   \item For these dispersion rows (`"theta"`, `"alpha"`, `"delta"`,
#'     `"phi"`), a column whose model lacks the parameter is blank, so a
#'     Poisson model can stand beside an NB2 model, or NB1 beside NB2.
#'     `"theta"`, `"delta"` and `"phi"` are rows of the default table when
#'     a model estimates the parameter; `"alpha"` is shown on request.
#'     A parameter fixed in the call is not an estimate and has no row:
#'     `MASS::negative.binomial(theta)` in `glm()`, mgcv's
#'     `negbin(theta)`, and `nb(theta)` or `betar(theta)` with
#'     `theta > 0`. Such a negative-binomial model keeps the glm rule for
#'     `"sigma"`. A negative-binomial `glmer()` always shows its theta,
#'     which lme4 counts in the degrees of freedom of the model: a
#'     `glmer.nb()` fit, its `update()` refits, and a `glmer()` with
#'     `negative.binomial(theta)`.
#'     For `mgcv::gam` and `bam`, theta and phi are estimated with the
#'     smoothing parameters (REML by default), so they differ from the
#'     maximum-likelihood values of `glm.nb()`, betareg or `glmmTMB`.
#'     `method = "ML"` gives those.
#'     A token is refused only when no model in the table has the
#'     parameter, or when a model of that family has covariates or an
#'     offset on the dispersion (a `glmmTMB` `dispformula`, or a betareg
#'     `y ~ x | z`), so the parameter is not a single number. Its
#'     coefficients are a block of rows instead (`show_components`): `Precision`
#'     for a betareg `y ~ x | z` and a `beta_family()` `dispformula`,
#'     `Dispersion` for the other `glmmTMB` families.
#'   \item Exceedance: `"nu"`, the \eqn{\nu}{nu} of an extended-support beta
#'     regression (`betareg::betareg` on an outcome that takes the value 0 or
#'     1; Kosmidis & Zeileis 2026), the mean length by which its latent
#'     variable extends beyond 0 and beyond 1. It is a row of the default
#'     table when the model estimates it. A \eqn{\nu}{nu} fixed in the call
#'     has no row. See [table_regression_betareg].
#'   \item GEE (`geepack::geeglm` only): `"qic"` and `"qicu"`, the
#'     quasi-likelihood information criteria (Pan 2001; QIC for
#'     working-correlation choice, QICu for covariate choice) via
#'     [geepack::QIC()], computed only when requested (QIC silently
#'     refits the independence working model); `"scale"`, the
#'     estimated scale (dispersion) parameter, shown only when the
#'     fit estimated it (blank under `scale.fix = TRUE`, matching
#'     geepack's own summary); `"max_cluster_size"`, the largest
#'     cluster in the estimation sample (on by default with
#'     `"n_groups"`, which renders the `Groups (<id>)` cluster count).
#'     Cluster statistics count the clusters geepack itself used
#'     (`geese$clusz`, consecutive runs of `id =` values), so they
#'     always describe the displayed sandwich inference.
#'     Refused when no model in the table is a geeglm fit; the
#'     likelihood-based tokens (`"aic"`, pseudo-\eqn{R^2}{R^2}, ...)
#'     are refused in return for all-GEE tables: quasi-likelihood
#'     has no likelihood.
#'   \item Absorbed fixed effects (`fixest` fits, and `estimatr` fits
#'     built with `fixed_effects =`): `"fixed_effects"` renders a
#'     `Fixed effects:` block at the top of the fit statistics,
#'     one Yes / No row per absorbed factor (the `etable` / `esttab`
#'     convention) and blank cells for models without the concept in
#'     mixed tables, and is on by default for both. Varying-slope-only
#'     factors (`Origin[[x]]`) absorb no intercept: they read No when
#'     another model absorbs that factor, and contribute no row
#'     otherwise. `"within_r2"` is the FE-partialed within R-squared (a
#'     default for `feols`, except an IV one; opt-in for `estimatr`;
#'     a fixest GLM reports McFadden's or the deviance R-squared
#'     instead). Both tokens are refused when no model in the table
#'     absorbs fixed effects, `"within_r2"` except beside a panel model.
#'   \item Panel models (`plm`): `"within_r2"`, `"between_r2"` and
#'     `"overall_r2"` are the three R-squared Stata prints for a within,
#'     random-effects or between model, the squared correlations of the
#'     linear prediction with the outcome deviated from the group means,
#'     on the group means, and as they are; see [table_regression_panel].
#'   \item Effect size: `"f2"`.
#'   \item Information criteria: `"aic"`, `"aicc"`, `"bic"`,
#'     `"deviance"` (lowercase like every other token; the rendered
#'     row labels stay `AIC` / `AICc` / `BIC`). The AIC and BIC of a
#'     `fixest` model are those of its `lm()`, `glm()` or
#'     `MASS::glm.nb()` twin with the fixed effects as dummies: `glm()`'s
#'     log-likelihood for a Gaussian, Gamma or inverse-Gaussian `feglm()`,
#'     with the residual variance, dispersion or theta counted, which
#'     fixest's `AIC()` leaves out. A Gaussian `femlm()` follows the same
#'     rule; Poisson and binomial fits keep fixest's values. An
#'     instrumental-variable fit has no information criterion: two-stage
#'     least squares maximizes no likelihood. A lean
#'     fit (`lean = TRUE`) that lost what they need, its weights or the
#'     fitted values of a Gamma or inverse-Gaussian `feglm()`, shows no
#'     AIC, BIC or nested rows. A survey-design fit has no likelihood:
#'     `"deviance"`, `"bic"`, `"aicc"`, the pseudo-R-squared tokens and
#'     `"r2_deviance"` are refused for a table of design fits, and `"aic"`
#'     when no model of the table is a `svyglm`.
#'   \item Log-likelihood: `"log_lik"`, the value of [stats::logLik()],
#'     from which the AIC row is computed. It is the restricted
#'     log-likelihood of a model fitted by REML, and for a binomial `glm()`
#'     it is `logLik()`'s value whatever the layout of the data: it includes
#'     the binomial coefficients of a grouped response and rounds
#'     non-integer weights, unlike the pseudo-\eqn{R^2}{R^2} rows. A column
#'     whose model has no likelihood (a quasi family, a survey design, GEE,
#'     two-stage least squares, a robust M-estimator) shows a dash; the token is refused when no
#'     model of the table has one, and for Bayesian fits.
#'   \item Cox models (`survival::coxph` and `survey::svycoxph`):
#'     `"concordance"`, Harrell's C, the value `summary()` reports. When
#'     the row is shown, the concordance leaves the note, which otherwise
#'     gives it with its standard error. `rms::cph` fits have no
#'     concordance row or note.
#'   \item Change-stats for hierarchical comparison
#'     (active under `nested = TRUE`; see
#'     `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#'     in [table_regression()]):
#'     `"r2_change"`, `"adj_r2_change"`,
#'     `"f_change"`, `"f2_change"`, `"lrt_change"`,
#'     `"aic_change"`, `"aicc_change"`, `"bic_change"`,
#'     `"deviance_change"`, `"p_change"`. The differences, current
#'     model minus previous (`"r2_change"`, `"adj_r2_change"`,
#'     `"f2_change"`, and the AIC, AICc and BIC changes), print with an
#'     explicit sign (`+0.07`, `-9.4`) in every output. The test
#'     statistics and `"p_change"` are never signed. The test statistics
#'     carry their degrees of freedom, as the partial F cell does:
#'     `12.38 (1, 29)` for an F, the number of added parameters and the
#'     residual df of the larger model (the denominator df for the Wald F
#'     of a robust `vcov`), `9.12 (1)` for a chi-square. A df that is not
#'     a whole number (the HTZ denominator under `"CR2"`, the df of a
#'     smooth term) prints with one decimal, `174.77 (2, 0.8)`.
#'     The rich outputs print the same cell, `inline()` cites the
#'     statistic alone, `output = "data.frame"` keeps it as a number,
#'     and Excel writes the number with the df in its number format.
#'     `"deviance_change"`
#'     is the drop in deviance (previous minus current), positive when
#'     the larger model fits better, and is not signed either.
#' }
#'
#' Default (resolved when `NULL`) is class-aware: lm and
#' `lm_robust` fits get
#' `c("nobs", "r2", "adj_r2")`; glm, `mgcv::gam`, `polr`, `clm`,
#' `multinom`, `rms::lrm` and `rms::Glm` fits get `"nobs"`, the \eqn{R^2}{R^2} rows of their family
#' (see
#' `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#' in [table_regression()]) and `"aic"`;
#' mixed lm + glm sets union both groups (the renderer per-row
#' en-dashes the inappropriate cell); `coxph` and `cph` fits get
#' `c("nobs", "n_events", "aic")`, and a `svycoxph` fit gets
#' `c("nobs", "weighted_nobs", "n_events")`, since a design-based fit has
#' no AIC; GEE fits get
#' `c("nobs", "n_groups", "max_cluster_size")` (the cluster
#' structure, Stata `xtgee`-header style). A model that estimates a
#' dispersion or precision parameter adds its row after the counts:
#' `"theta"` for an NB2 fit, `"delta"` for an NB1 fit, `"phi"` for a beta
#' fit with a constant precision, `"nu"` for an extended-support beta fit
#' that estimates it, and `"sigma"` for a Gaussian
#' `AER::tobit` and for the `tobit()` family of `VGAM::vglm`. The row leaves the default as soon as a model of the table
#' refuses it, as a `glmmTMB` fit with a `dispformula` beside a
#' `glm.nb()`. Named in `show_fit_stats`, the token is refused for that
#' table too: to show the parameter, put the model that has it in a table
#' without the model that refuses it. When
#' `nested = TRUE`, the
#' class-aware default is extended with change tokens
#' (`c("r2_change", "f_change", "p_change")` for lm,
#' `c("lrt_change", "p_change")` for glm, `c("f_change", "p_change")`
#' for a glm whose dispersion is estimated). The order of tokens in
#' `show_fit_stats` controls the order of the rows.
#'
#' # Fit statistics by model class
#'
#' For each class of [table_regression_models()], the rows a one-model
#' table shows under the default `show_fit_stats` (Default), in their
#' order, then every token that gives a row when named (Available). A
#' parenthesis after a token gives the fits it is limited to. The change
#' tokens need
#' `nested = TRUE` and are not listed. The same lists are the columns
#' `fit_stats_default` and `fit_stats` of [table_regression_models()].
#'
#' `r spicy:::.render_fit_stats_by_class_md()`
#'
#' @references
#' \if{latex}{\out{\raggedright{}}}American Psychological Association (2020). *Publication manual of the
#' American Psychological Association* (7th ed.). American Psychological
#' Association. \doi{10.1037/0000165-000}
#'
#' Barnard, J. & Rubin, D.B. (1999). Small-sample degrees of freedom with
#' multiple imputation. *Biometrika*, 86(4), 948-955.
#' \doi{10.1093/biomet/86.4.948}
#'
#' Cameron, A.C. & Windmeijer, F.A.G. (1997). An R-squared measure of
#' goodness of fit for some common nonlinear regression models.
#' *Journal of Econometrics*, 77(2), 329-342.
#' \doi{10.1016/S0304-4076(96)01818-0}
#'
#' Ferrari, S. & Cribari-Neto, F. (2004). Beta regression for modelling
#' rates and proportions. *Journal of Applied Statistics*, 31(7),
#' 799-815. \doi{10.1080/0266476042000214501}
#'
#' Fox, J. & Monette, G. (1992). Generalized collinearity diagnostics.
#' *Journal of the American Statistical Association*, 87(417), 178-183.
#' \doi{10.1080/01621459.1992.10475190}
#'
#' Fox, J. & Weisberg, S. (2019). *An R companion to applied regression*
#' (3rd ed.). Sage.
#'
#' Gelman, A., Goodrich, B., Gabry, J. & Vehtari, A. (2019). R-squared
#' for Bayesian regression models. *The American Statistician*, 73(3),
#' 307-309.
#'
#' Kosmidis, I. & Zeileis, A. (2026). Extended-support beta regression for
#' \[0, 1\] responses. *Journal of the Royal Statistical Society Series C:
#' Applied Statistics*, 75(1), 139-157. \doi{10.1093/jrsssc/qlaf039}
#'
#' Long, J.S. & Freese, J. (2014). *Regression models for categorical
#' dependent variables using Stata* (3rd ed.). Stata Press.
#'
#' Lumley, T. & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology*, 3(1),
#' 1-18. \doi{10.1093/jssam/smu021}
#'
#' McFadden, D. (1974). Conditional logit analysis of qualitative
#' choice behavior. In P. Zarembka (Ed.), *Frontiers in econometrics*
#' (pp. 105-142). Academic Press.
#'
#' Nagelkerke, N.J.D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika*, 78(3), 691-692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Pan, W. (2001). Akaike's information criterion in generalized
#' estimating equations. *Biometrics*, 57(1), 120-125.
#' \doi{10.1111/j.0006-341X.2001.00120.x}
#'
#' Renaud, O. & Victoria-Feser, M.-P. (2010). A robust coefficient of
#' determination for regression. *Journal of Statistical Planning and
#' Inference*, 140(7), 1852-1862. \doi{10.1016/j.jspi.2010.01.008}
#'
#' Tjur, T. (2009). Coefficients of determination in logistic
#' regression models -- A new proposal: The coefficient of
#' discrimination. *The American Statistician*, 63(4), 366-372.
#' \doi{10.1198/tast.2009.08210}
#'
#' Vandenbroucke, J.P., von Elm, E., Altman, D.G., Gøtzsche, P.C.,
#' Mulrow, C.D., Pocock, S.J., Poole, C., Schlesselman, J.J. & Egger, M.
#' (2007). Strengthening the reporting of observational studies in
#' epidemiology (STROBE): Explanation and elaboration. *PLoS Medicine*,
#' 4(10), e297. \doi{10.1371/journal.pmed.0040297}
#'
#' Vehtari, A., Gelman, A. & Gabry, J. (2017). Practical Bayesian model
#' evaluation using leave-one-out cross-validation and WAIC. *Statistics
#' and Computing*, 27(5), 1413-1432. \doi{10.1007/s11222-016-9696-4}
#'
#' @seealso \if{latex}{\out{\raggedright{}}}[table_regression()] for the
#'   arguments;
#'   [table_regression_models()] for the registry of supported classes;
#'   the pages of the model families listed under
#'   `r spicy:::.sec_link("Pages by model family", "table_regression")`
#'   in [table_regression()].
#'
#' @examplesIf requireNamespace("marginaleffects", quietly = TRUE)
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' print(table_regression(
#'   fit,
#'   show_columns = c("all_b", "ame"),
#'   show_fit_stats = c("nobs", "r2", "sigma", "aic")
#' ))
#'
#' @name table_regression_tokens
NULL
