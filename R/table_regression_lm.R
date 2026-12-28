#' Linear models in table_regression()
#'
#' @description
#' [table_regression()] reads the least-squares models of `stats::lm()`,
#' `rms::ols()` and `estimatr::lm_robust()`, and the robust linear
#' regressions of `MASS::rlm()` and `robustbase::lmrob()`. The coefficients
#' fill the rows, tested by t for `lm`, `lm_robust`, `lmrob` and `ols` and
#' by z for `rlm`. For `lm`, columns on request give standardized
#' coefficients, the F test of each term and partial effect sizes. The
#' models of `stats::glm()` and its relatives are on [table_regression_glm].
#'
#' Robust regression by M- and MM-estimation, which resists outlying
#' observations, is on this page. The robust standard errors of an `lm`
#' fit are the `vcov` argument, and those of an `lm_robust` fit are chosen
#' at the fit (see `r spicy:::.sec_link("Robust standard errors of estimatr")`).
#' Other models have
#' their own pages: instrumental variables ([table_regression_iv]),
#' quantile regression ([table_regression_quantile]), panel and
#' fixed-effects models ([table_regression_panel]) and tobit models
#' ([table_regression_tobit]).
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Linear")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for linear
#' models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Linear", "vcov")`
#'     `"classical"` alone is the variance of the fit. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Linear", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Linear", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Linear", "standardized")`
#'     `"pseudo"` is refused (`spicy_invalid_input`): it rests on the link
#'     of a generalized linear model. See
#'     `r spicy:::.sec_link("Standardized coefficients", "table_regression")` in
#'     [table_regression()].}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Linear", "exponentiate")`
#'     The coefficients are differences, not logarithms of a ratio. In a
#'     table that also holds a logit model, `TRUE` applies to the logit
#'     alone.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Linear", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Linear", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Linear", "nested")`
#'     See `r spicy:::.sec_link("Hierarchical comparison")`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Linear")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same rows are returned by
#' `subset(table_regression_models(), family == "Linear")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient, in the unit of the
#' outcome. A factor, a character or a logical predictor has a header row,
#' its reference level and one row per other level (see
#' `r spicy:::.arg_link("factor_layout", "table_regression")`
#' and `r spicy:::.arg_link("reference_style", "table_regression")` in
#' [table_regression()]). An ordered factor under
#' R's default contrasts shows its polynomial trends (`.L`, `.Q`), and
#' the note says so.
#'
#' **Term tests** (`lm`). `"partial_f"` tests each term as a whole, with
#' its p-value in `"partial_p"`. A factor has one test, on its header row.
#' `partial_type` chooses between the Type II and the Type III hypothesis.
#' The partial effect sizes `"partial_f2"`, `"partial_eta2"` and
#' `"partial_omega2"`, each with an interval, are built on the same
#' hypothesis.
#'
#' **AME.** Available for every class of the family. With a predictor that
#' enters linearly and without interaction, the AME equals the coefficient.
#' The two differ with a polynomial or an interaction, where the AME gives
#' one effect per variable. An ordered factor has one AME per level against
#' the first, beside its trends.
#'
#' **Collinearity.** `"vif"` gives the variance inflation factor of each
#' term, whatever `vcov`. See [table_regression_tokens].
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The B and the AME of an `lm` share the same reference distribution:
#' \itemize{
#'   \item `"classical"` and `"HC0"` to `"HC5"`: t on the residual degrees
#'     of freedom.
#'   \item `"CR0"` to `"CR3"`: t with Satterthwaite-corrected df, for the B
#'     by [clubSandwich::coef_test()] (Pustejovsky & Tipton 2018). The AME
#'     is a linear contrast of the coefficients whatever the formula
#'     (`poly()`, `I()`, `log()`, `splines::ns()` and interactions
#'     included), tested by [clubSandwich::linear_contrast()] with its own
#'     Satterthwaite df. The df differ from one row to the next:
#'     `show_columns = "df"` prints them in a column.
#'   \item `"CR1S"`: t on `G - 1` df, `G` the number of clusters.
#'   \item `"bootstrap"` and `"jackknife"`: z.
#' }
#' `df` replaces them, for the B and the AME rows alike. `rlm` is tested
#' by z, `lmrob` and `ols` by t on the residual df.
#'
#' `"CR1S"` is the full Stata `regress, vce(cluster)` convention: the CR1S
#' small-sample scaling (equal to [sandwich::vcovCL()] with
#' `type = "HC1"`) with `t(G - 1)` inference for the coefficients and the
#' AME alike. Use it to reproduce Stata tables; `"CR2"` (Bell & McCaffrey
#' 2002, Satterthwaite df) remains the recommended modern choice.
#' `ivreg::ivreg()`, `AER::ivreg()` and `plm::plm()` take it too (see [table_regression_iv]
#' and [table_regression_panel]).
#'
#' @section Hierarchical comparison:
#' `r spicy:::.sec_anchor("Hierarchical comparison")`
#' `nested = TRUE` adds the change in \eqn{R^2}{R^2}, the F test of the
#' added terms and its p-value for a sequence of `lm` or `ols` fits. Under a
#' robust or resampled `vcov` the test is the Wald test of the added
#' coefficients on that matrix. A sequence that holds an `rlm`, an `lmrob`
#' or an `lm_robust` fit is refused. See
#' `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#' in [table_regression()].
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' By default `lm` shows
#' `r spicy:::.render_fit_stats_default("lm")`, `ols`
#' `r spicy:::.render_fit_stats_default("ols")`, `lm_robust`
#' `r spicy:::.render_fit_stats_default("lm_robust")`, `lmrob`
#' `r spicy:::.render_fit_stats_default("lmrob")` and `rlm`
#' `r spicy:::.render_fit_stats_default("rlm")` alone. The residual scale
#' (`"sigma"`) is given on request for every class, the information
#' criteria and the log-likelihood for `lm` and `ols`. Every token of each
#' class is on [table_regression_tokens].
#'
#' @section Robust standard errors of estimatr:
#' `r spicy:::.sec_anchor("Robust standard errors of estimatr")`
#' An `estimatr::lm_robust()` fit is a least-squares fit that carries the
#' variance it was computed with, estimatr's `se_type =`, and spicy never
#' overwrites it: the table reports it unchanged. A `vcov` request other
#' than `"classical"` is refused. Set the estimator through estimatr
#' instead, with `se_type =` (and `clusters =`). The note names it as it
#' names those of `lm`: the classical `se_type` is "classical (OLS)" and a
#' cluster variance is "cluster-robust" with its clusters. The t tests use
#' the degrees of freedom the fit carries (`fit$df`), which
#' `show_columns = "df"` prints in a column. A fit with `clusters` takes
#' `df = "clusters"`, `G - 1` on its own clusters.
#'
#' A fit built with `fixed_effects =` discloses its absorbed fixed effects
#' as a `Fixed effects:` block at the top of the fit statistics: one Yes /
#' No row per factor, blank for the models without the concept in a mixed
#' table. The block is on by default (`"fixed_effects"` in
#' `show_fit_stats`). Two tokens are given on request: `"within_r2"`, the
#' R-squared of the model with the fixed effects partialed out, and
#' `"n_groups"`, one `Groups (<factor>)` row per absorbed factor. Named in
#' the call, the three are refused when no model of the table absorbs fixed
#' effects.
#'
#' @section Robust regression:
#' `MASS::rlm()` and `robustbase::lmrob()` fit estimators that resist
#' outlying observations. The title names the estimator (M-, MM- or
#' S-estimator) and the note names its psi function, with the efficiency
#' and the breakdown point of an `lmrob()` fit under its default tuning
#' constants. The standard errors are those the fit carries: for `lmrob()`
#' the asymptotic covariance of the MM estimate or the corrected
#' covariance of Koller & Stahel (2011), as `control$cov` names it. The
#' tests follow the software of each class: t on the residual df for
#' `lmrob()`, as its `summary()`, z for `rlm()`.
#'
#' The robust \eqn{R^2}{R^2} and adjusted \eqn{R^2}{R^2} of an `lmrob()`
#' fit are those of Renaud & Victoria-Feser (2010), read from its
#' `summary()`. The number of observations whose robustness weight is below
#' the threshold of the fit, 0.1 / n by default (`"n_outliers"`), is given
#' on request. These estimators minimize a bounded loss, not a likelihood:
#' no AIC, BIC, log-likelihood or deviance is shown for them, and a column
#' of one of them shows a dash beside a model that has one.
#'
#' The first step of `lmrob()` draws random subsamples, so fit it after
#' `set.seed()`; spicy never refits it. `setting = "KS2014"` is the setting
#' robustbase recommends for routine use. An `lmrob()` fit without standard
#' errors, which did not converge, is refused.
#'
#' `robustbase::glmrob()` is on [table_regression_glm].
#'
#' @section Linear models of rms:
#' An `rms::ols()` fit has the layout of an `lm` table and gives the numbers
#' of the `lm()` of the same model. Its terms take the spelling of `lm()`,
#' and a spline (`rcs()`) is grouped under a header. It has no term tests,
#' no `standardized` and no `"adj_r2"`.
#'
#' `"CR0"` comes from [rms::robcov()], which needs the fit's `x = TRUE,
#' y = TRUE`: without them the fit takes `"classical"` only. The prior
#' weights, which `robcov()` leaves out, are counted. That sandwich
#' has no small-sample factor, so it is requested as `"CR0"`, and the other
#' `CR*` tokens are refused rather than mapped. The tests stay t on the
#' residual df. A fit already passed through `robcov()` or `bootcov()` keeps
#' its variance, which the note names. If the fit is weighted, the variance
#' that either gave leaves the weights out, and a warning says so. After
#' `robcov()` without clusters the note says "sandwich" rather than "Huber", because an `ols` fit does not
#' record whether `robcov()` used Huber's or Efron's method.
#'
#' A sequence that holds a fit estimated with `penalty =` is rendered side
#' by side, without change statistics and with a warning: the partial F is
#' not valid for penalized estimates.
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item For `lm_robust`: every `vcov` other than `"classical"`, since the
#'     variance is chosen at fit time, and the term tests, `standardized`
#'     and `nested = TRUE`.
#'   \item For `rlm` and `lmrob`: a robust or resampled `vcov`. The
#'     available sandwiches describe a least-squares fit or have not been
#'     validated for these estimators, and the bootstrap and the jackknife
#'     refit by least squares.
#'   \item For `rlm` and `lmrob`: the term tests, `standardized` and
#'     `nested = TRUE`. M-estimation partitions no sum of squares. Compare
#'     the `lm()` fits if the hierarchy itself is the question.
#'   \item For `ols`: every `vcov` but `"classical"` and `"CR0"`, the term
#'     tests and `standardized`.
#'   \item `"partial_chi2"`: the term test of an `lm` is an F.
#'   \item An `lm()` with a matrix response, and `aov()` fits.
#'   \item An `lm()` whose response is a factor, which has no standard
#'     errors, and an `lm_robust()` of a factor whose labels are not numbers,
#'     which has no coefficients. A logical or 0/1 response is accepted: the
#'     model is a linear probability model.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_glm] for generalized linear
#'   models; [table_continuous_lm()] for one predictor and many outcomes;
#'   the
#'   [Publication-ready regression tables](https://amaltawfik.github.io/spicy/articles/table-regression.html),
#'   [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
#'   and
#'   [Regression tables for rms fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.html)
#'   articles.
#'
#' @references
#' Bell, R.M. & McCaffrey, D.F. (2002). Bias reduction in standard
#' errors for linear regression with multi-stage samples. *Survey
#' Methodology*, 28(2), 169-181.
#'
#' Koller, M. & Stahel, W.A. (2011). Sharpening Wald-type inference in
#' robust regression for small samples. *Computational Statistics & Data
#' Analysis*, 55(8), 2504-2515. \doi{10.1016/j.csda.2011.02.014}
#'
#' Pustejovsky, J.E. & Tipton, E. (2018). Small-sample methods for
#' cluster-robust variance estimation and hypothesis testing in
#' fixed effects models. *Journal of Business & Economic
#' Statistics*, 36(4), 672-683. \doi{10.1080/07350015.2016.1247004}
#'
#' Renaud, O. & Victoria-Feser, M.-P. (2010). A robust coefficient of
#' determination for regression. *Journal of Statistical Planning and
#' Inference*, 140(7), 1852-1862. \doi{10.1016/j.jspi.2010.01.008}
#'
#' @examples
#' fit <- lm(wellbeing_score ~ age + smoking + region, data = sochealth)
#' print(table_regression(fit))
#'
#' # The F test and the VIF of each term, one per factor.
#' print(table_regression(fit,
#'                        show_columns = c("b", "partial_f", "partial_p", "vif")))
#'
#' # Heteroskedasticity-robust standard errors.
#' print(table_regression(fit, vcov = "HC3"))
#'
#' # Least squares beside an M-estimator.
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   fit_m <- MASS::rlm(wellbeing_score ~ age + smoking + region,
#'                      data = sochealth)
#'   print(table_regression(list("Least squares" = fit, "M-estimator" = fit_m)))
#' }
#'
#' @name table_regression_lm
NULL
