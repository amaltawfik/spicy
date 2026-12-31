#' Panel and fixed-effects models in table_regression()
#'
#' @description
#' [table_regression()] reads the fixed-effects estimators of `fixest`
#' (`feols()`, `feglm()`, `fepois()`, `femlm()`, `fenegbin()`) and the
#' linear panel models of `plm::plm()` (see
#' `r spicy:::.sec_link("Panel models (plm)")`). A
#' `fixest` fit carries the variance it was computed with, and the table
#' reports it unchanged. Absorbed fixed effects render as a `Fixed
#' effects:` block at the top of the fit statistics.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Panel, fixed effects")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for these
#' models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Panel, fixed effects", "vcov")`
#'     A `plm` fit is clustered on its individuals without `cluster`; see
#'     `r spicy:::.sec_link("Panel models (plm)")`. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Panel, fixed effects", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Panel, fixed effects", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Panel, fixed effects", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Panel, fixed effects", "exponentiate")`
#'     A `feols` fit has an identity link: no effect, with a warning.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Panel, fixed effects", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Panel, fixed effects", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Panel, fixed effects", "nested")`
#'     See `r spicy:::.sec_link("Hierarchical comparison")`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.sec_anchor("Engines")`
#'
#' `r spicy:::.render_supported_models_md("Panel, fixed effects")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same rows are returned by
#' `subset(table_regression_models(), family == "Panel, fixed effects")`.
#'
#' The AME is refused for a `fixest` GLM with fixed effects (`feglm()`,
#' `fepois()`, `femlm()`, `fenegbin()`, whatever the family):
#' marginaleffects, which computes it, cannot take into account the
#' uncertainty of the fixed effects. It is refused too for a `feols()`
#' with fixed effects fitted with `lean = TRUE`, which marginaleffects
#' cannot predict from (re-estimate it with `lean = FALSE`), and for an
#' instrumental-variables `feols()` without exogenous regressor
#' (`y ~ 1 | x ~ z`), whose endogenous regressors fixest's `predict()`
#' leaves out of a prediction on new data. So is that of a model with
#' `l(x)`, `f(x)` or `d(x)` among its regressors, whose values depend on the
#' other periods of the panel: compute the column in the data before the
#' fit. Other `feols()` fits and a GLM without fixed effects have it. The AME
#' of a factor in `i()` sits on the rows of its coefficients, against the
#' reference `i()` gives them (`ref =`). A level of a factor in `i()`, or
#' a numeric variable that `i()` enters as categories, with no coefficient
#' row gets no AME, nor does a factor that `i()` enters only in an
#' interaction. A variable with a slope in each group of a fixed effect
#' (`| id[x]`) has none either: fixest absorbs these slopes, and its
#' standard error would leave out their uncertainty.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient, with the standard errors
#' a `fixest` fit carries or, for `plm`, those of the `vcov` requested. The
#' note names the estimator.
#'
#' **Fixed effects.** `fixest` fits and within models of `plm` disclose
#' their absorbed fixed effects as a `Fixed effects:` block at the top of
#' the fit statistics: one Yes / No row per factor, blank for the models
#' without the concept in a mixed table. Varying-slope-only factors
#' (`Origin[[x]]`) absorb no intercept: they read No when another model
#' absorbs that factor, and add no row otherwise. The block is on by
#' default (`"fixed_effects"` in `show_fit_stats`).
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' **`fixest`.** The fit carries the variance it was computed with,
#' whatever fixest's own `vcov` interface produced, and spicy never
#' overwrites it. A `vcov` request other than `"classical"` is refused; set
#' the estimator through fixest instead, with `vcov =` at estimation or in
#' `summary()`. The note names its estimators as it names those of `lm`:
#' "IID" is "classical (OLS)" ("(2SLS)" for an instrumented fit, "(Fisher
#' information)" for `fepois` and `feglm`), a cluster variance is
#' "cluster-robust" with its clusters, and Newey-West, Driscoll-Kraay and
#' Conley keep their names.
#'
#' With IID errors, fixest's default small-sample correction
#' ([fixest::ssc()]) multiplies the standard errors of a `feglm()` fit by
#' sqrt((n - 1) / (n - K)) over those of its `glm()` twin with the fixed
#' effects as dummies (a `feols()` fit already matches `lm()`), and
#' `summary(fit, ssc = fixest::ssc(K.adj = FALSE))` gives the `glm()`
#' values. The t tests use the degrees of freedom the fit carries
#' (`fixest::degrees_freedom(fit, "t")`), which `show_columns = "df"` prints
#' in a column.
#'
#' **`plm`.** See `r spicy:::.sec_link("Panel models (plm)")`.
#'
#' @section Hierarchical comparison:
#' `r spicy:::.sec_anchor("Hierarchical comparison")`
#' A `fixest` hierarchy (`nested = TRUE`) is compared by likelihood-ratio
#' test. A fit estimated with a non-iid vcov gets a Wald F when its
#' coefficient tests are t (`feols`, and `feglm` with a family whose
#' dispersion is estimated) and a Wald chi-square when they are z
#' (`fepois`, `femlm`, `fenegbin`, and `feglm` with the binomial or Poisson
#' family). See
#' `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#' in [table_regression()].
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' An IV `fixest::feols()` shows neither R-squared nor AIC: the 2SLS
#' R-squared is not the classical one. Asked for, it is the R-squared of
#' `ivreg()`, on the structural residuals. AIC, AICc, BIC and the
#' log-likelihood stay empty for it, with a warning when they are asked
#' for: two-stage least squares maximizes no likelihood. The AIC and BIC of
#' another `fixest` model are those of its `lm()`, `glm()` or
#' `MASS::glm.nb()` twin with the fixed effects as dummies; see [table_regression_tokens]. A
#' `fixest::fenegbin()` fit shows its theta after `n`.
#' \itemize{
#'   \item `"fixed_effects"`: the `Fixed effects:` block, on by default.
#'   \item `"within_r2"`: the R-squared of the model with the fixed effects
#'     partialed out, a default for `feols` except an IV one. A `fixest` GLM
#'     reports the R-squared of the same `glm()` instead: the deviance
#'     R-squared (`"r2_deviance"`) for a Gaussian, Gamma, inverse Gaussian or
#'     Tweedie family, McFadden's, fixest's `pr2`, for a Poisson, binomial or
#'     negative binomial one. A quasi family has none by default. A Poisson,
#'     binomial or negative binomial fit with weights or an offset shows the
#'     value of the same `glm()` or `MASS::glm.nb()` model, whose null model
#'     keeps the weights and the offset: fixest's own null model does not. A
#'     fit made with `lean = TRUE` has no fitted values: it has no deviance
#'     R-squared, and no McFadden's with weights or an offset.
#'   \item `"n_groups"`: one `Groups (<factor>)` row per absorbed factor, on
#'     request for `fixest`.
#' }
#' Named in the call, `"fixed_effects"`, `"within_r2"` and `"n_groups"`
#' are refused when no model of the table absorbs fixed effects, a
#' `fixest` fit without `| fe` included. `"within_r2"` is refused too when
#' no model of the table has a value for it (an IV `feols()`, a GLM-family
#' `fixest` fit).
#'
#' @section Panel models (plm):
#' `r spicy:::.sec_anchor("Panel models (plm)")`
#' `plm::plm()` fits with `model = "pooling"`, `"within"` (individual,
#' time or two-way effects), `"random"` (`random.method` `"swar"`, the
#' default, `"amemiya"`, `"walhus"` or `"nerlove"`), `"fd"` and
#' `"between"`, with or without instruments in a two-part formula
#' (`y ~ x | z`; `inst.method = "bvk"` or `"baltagi"`).
#' \itemize{
#'   \item The tests are those of `summary.plm()`: t on the residual df
#'     for the least-squares estimators, z for a random-effects model and
#'     for any model with instruments.
#'   \item A within model has no constant, and its effects render in the
#'     `Fixed effects:` block, on the rows of a `fixest` column. A
#'     random-effects model shows its variance components in a `Random
#'     effects:` block, without standard errors (they are
#'     method-of-moments estimates), and the ICC, Stata's rho. The note
#'     names the method. Stata's default `xtreg, re` estimates the
#'     variance of the individual effects otherwise in an unbalanced
#'     panel: the two agree in a balanced panel only.
#'   \item `n` counts the observations, the between model included, and
#'     `"n_groups"` (a default) the individuals and periods of the
#'     effects.
#'   \item The R-squared of each model is the one Stata prints: that of
#'     the regression fitted for pooled, first-difference and between
#'     models, `"within_r2"` for a within model, `"overall_r2"` for a
#'     random-effects model. `"within_r2"`, `"between_r2"` and
#'     `"overall_r2"` are Stata's three R-squared of a within,
#'     random-effects or between model, and `"r2"` of a within model is
#'     that of the model with the fixed effects as dummies, as fixest's.
#'     A random-effects or instrumented model has no `"r2"`, a within
#'     model no `"adj_r2"`.
#'   \item `"CR0"` is the Arellano sandwich, `"CR1"` scales it by
#'     \eqn{G/(G-1)}{G/(G-1)}, and `"CR1S"` by
#'     \eqn{G/(G-1) \cdot (N-1)/(N-K)}{G/(G-1) (N-1)/(N-K)}, `K` counted
#'     as Stata's `xtreg, fe vce(cluster)` and fixest's default count it:
#'     the constant Stata reports, and the effects not nested in the
#'     clusters. `"CR2"` and `"CR3"` are those of clubSandwich. The
#'     least-squares estimators test on `t(G - 1)` under `"CR1S"` and on
#'     Satterthwaite's df under the others. `cluster` takes the index
#'     variables, a variable the individuals are nested in, or a vector
#'     on the rows of the data.
#'   \item A regressor the transformation removes (constant within an
#'     individual for a within or first-difference model) is shown with a
#'     dash and named in the note, with a warning. A first-difference
#'     model on a panel with gaps in time is said to difference across
#'     the gaps.
#'   \item An offset, which `plm()` leaves out of the fit, is not in the
#'     note, and a warning says that it does not count.
#'   \item The AME uses the variance matrix of the table. Under `"CR0"`
#'     to `"CR3"` it is tested on the Satterthwaite df of its own
#'     contrast, as each coefficient is on its own. It is refused for a
#'     model with instruments. A term that reads the panel, `lag(x)`,
#'     `diff(x)` or `Between(x)`, is held at its values in the fit: the
#'     other predictors have their AME, and `x` has none, with a warning.
#'   \item Weights (`weights =`): a pooled model is the weighted `lm()`,
#'     with its R-squared and adjusted R-squared. A within model is the
#'     weighted fixed-effects model when its weights do not vary within
#'     an individual (within a period for time effects, across the rows
#'     for two-way effects), with the R-squared and the within R-squared
#'     of the weighted model with the effects as dummies, fixest's `r2`
#'     and `wr2`. `"between_r2"` and `"overall_r2"` have no reference
#'     under weights and stay empty. The cluster-robust variances are the
#'     weighted ones: `"CR0"` to `"CR3"` and `"CR1S"` of a pooled model are
#'     those of the weighted `lm()`; a within model takes `"CR1S"` alone,
#'     fixest's (clubSandwich, which gives the Satterthwaite df of
#'     `"CR0"` and `"CR1"` and the adjustment of `"CR2"` and `"CR3"`,
#'     reads a panel model without its weights). The AME averages with the
#'     weights. Refused: rows of weight 0, which plm counts in n and in the
#'     residual df; a within model whose weights vary within its groups
#'     (plm removes the unweighted means: fit `fixest::feols(weights = )`);
#'     weighted between, first-difference and random-effects models.
#' }
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item Every `vcov` other than `"classical"` for a `fixest` fit: the
#'     variance is chosen at fit time (see
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`).
#'   \item `nested = TRUE` across two `fixest` fits that absorbed
#'     different fixed effects. fixest counts every absorbed level as an
#'     estimated parameter, so a test across two `| fe` structures
#'     measures the change in the absorbed effects together with the
#'     change in the coefficients, and the two cannot be separated. Hold
#'     the `| fe` part fixed across the hierarchy.
#'   \item The AME of a `fixest` GLM with fixed effects, of a `feols()`
#'     with fixed effects fitted with `lean = TRUE`, and of an
#'     instrumental-variables `feols()` without exogenous regressor (see
#'     `r spicy:::.sec_link("Engines")`).
#'   \item A `fixest` fit with fixed effects only: it has no coefficient
#'     row to show.
#'   \item A `femlm()`, `fenegbin()` or `feNmlm()` fit called with
#'     `weights`: these functions ignore them, and the estimates are those
#'     of the model without weights. `fepois()`, `feglm()` and `feols()`
#'     take weights.
#'   \item For `plm`, each by name: `"HC0"`-`"HC5"` (the
#'     heteroskedasticity-robust variance of a panel is the cluster-robust
#'     variance by individual; use `"CR1S"`), `"bootstrap"` and
#'     `"jackknife"`, any robust variance of a between model or of a model
#'     with random individual and time effects, `"CR2"` and `"CR3"` and
#'     clusters other than the index for a model with instruments, `"CR0"`
#'     to `"CR3"` for a weighted within model, clustering on two variables,
#'     `re_test`, `re_ci = "profile"`, `standardized`, `nested = TRUE`, the
#'     weighted fits above, Hausman-Taylor models, `plm::pldv()`, nested
#'     effects, three-part formulas, and the other estimators of plm
#'     (`pgmm()`, `pvcm()`, `pggls()`, `pcce()`, `pmg()`).
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_iv] for `ivreg` and `iv_robust`;
#'   the
#'   [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
#'   article.
#'
#' @name table_regression_panel
NULL
