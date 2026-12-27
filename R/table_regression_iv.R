#' Instrumental-variable models in table_regression()
#'
#' @description
#' [table_regression()] reads the two-stage least-squares fits of
#' `ivreg::ivreg()`, `AER::ivreg()` and `estimatr::iv_robust()`, and the
#' two-stage M- and MM-estimators of `ivreg::ivreg()`. The coefficients of
#' the structural equation fill the rows, tested by t. An `ivreg` fit takes
#' the robust variances of `vcov`. An `iv_robust` fit carries the variance
#' it was computed with, and the table reports it unchanged.
#'
#' The instrumental-variable fits of `fixest::feols()` and `plm::plm()` are
#' on [table_regression_panel], with the other fits of their class.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Instrumental variables")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for
#' instrumental-variable models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Instrumental variables", "vcov")`
#'     See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Instrumental variables", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Instrumental variables", "df")`
#'     `"clusters"` is `G - 1`, for `iv_robust` on the clusters of the fit.}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Instrumental variables", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Instrumental variables", "exponentiate")`}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Instrumental variables", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Instrumental variables", "show_fit_stats")`
#'     An `iv_robust` fit with `fixed_effects =` has the `"fixed_effects"`,
#'     `"within_r2"` and `"n_groups"` tokens. See
#'     `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Instrumental variables", "nested")`
#'     See `r spicy:::.sec_link("What is refused, and why")`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Instrumental variables")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same rows are returned by
#' `subset(table_regression_models(), family == "Instrumental variables")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient, with the standard errors
#' an `iv_robust` fit carries or, for `ivreg`, those of the `vcov`
#' requested. The note names the estimator.
#'
#' **`ivreg::ivreg` and `AER::ivreg`.** The two functions give the same
#' estimates and a fit of the same class. The table reads the package from
#' the fit, and does not depend on which of the two was loaded last. They
#' part on a model with an `offset`, which AER leaves out of its residuals: the
#' classical standard errors are those of the `summary()` of each. The
#' robust ones count the offset for both. With
#' `method = "M"` or `"MM"`, `ivreg::ivreg()` fits both stages by a robust
#' regression (class `rivreg`), which the title names. A formula without
#' instruments is an ordinary regression, and has the title of one. The
#' diagnostic tests of `summary()` (weak instruments, Wu-Hausman, Sargan)
#' are not in the table.
#'
#' **Fixed effects.** An `iv_robust` fit built with `fixed_effects =`
#' discloses its absorbed fixed effects as a `Fixed effects:` block at the
#' top of the fit statistics: one Yes / No row per factor, blank for the
#' models without the concept in a mixed table. The block is on by default
#' (`"fixed_effects"` in `show_fit_stats`).
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' **`ivreg::ivreg`, `AER::ivreg`.** The sandwiches of an `lm`: `"HC0"` and
#' `"HC1"` from [sandwich::vcovHC()], and with
#' `cluster`, `"CR0"`-`"CR3"` from [clubSandwich::vcovCR()] with
#' Satterthwaite degrees of freedom, and `"CR1S"` with `t(G - 1)`. All
#' match `estimatr::iv_robust()` on the same model (`"CR1S"` its
#' `se_type = "stata"`). A fit of `ivreg::ivreg()` also takes `"HC2"` to
#' `"HC5"`, with the leverage of the second stage: `"HC2"` and `"HC3"` are
#' those of `iv_robust()`.
#'
#' `df` of [table_regression()] sets the reference distribution of the
#' tests. `df = Inf` gives the z tests of Stata's `ivregress`, but not its
#' standard errors: Stata's variance has no small-sample factor, so they
#' are those of `ivreg()` times
#' \eqn{\sqrt{(N-k)/N}}{sqrt((N - k) / N)}.
#'
#' **`ivreg::ivreg(method = "M")`, `"MM"`.** The standard errors, the
#' residual degrees of freedom and the t tests of `summary()`, on a scale
#' estimated by the median absolute residual. No sandwich is available
#' (see `r spicy:::.sec_link("What is refused, and why")`).
#'
#' **`estimatr::iv_robust`.** The fit carries the variance it was computed
#' with, estimatr's `se_type =`, and spicy never overwrites it. A `vcov`
#' request other than `"classical"` is refused; set the estimator through
#' estimatr instead, with `se_type =` (and `clusters =`). The note names it
#' as it names those of `lm`: the classical `se_type` is "classical (2SLS)"
#' and a cluster variance is "cluster-robust" with its clusters. The t
#' tests use the degrees of freedom the fit carries (`fit$df`), which
#' `show_columns = "df"` prints in a column.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' `ivreg` defaults to
#' `r spicy:::.render_fit_stats_default("ivreg")` and `iv_robust` to
#' `r spicy:::.render_fit_stats_default("iv_robust")`: the 2SLS R-squared
#' is not the classical one. Asked for, it is the R-squared of `ivreg()`,
#' on the structural residuals. `"sigma"` gives the residual standard error
#' on request, a robust scale for the M- and MM-estimators.
#'
#' For an `iv_robust` fit with `fixed_effects =`, `"fixed_effects"` is on by
#' default, and two tokens are given on request: `"within_r2"`, the
#' R-squared of the model with the fixed effects partialed out, and
#' `"n_groups"`, one `Groups (<factor>)` row per absorbed factor. Named in
#' the call, the three are refused when no model of the table absorbs fixed
#' effects.
#'
#' @section What is refused, and why:
#' `r spicy:::.sec_anchor("What is refused, and why")`
#'
#' \itemize{
#'   \item `"HC2"`-`"HC5"` for `AER::ivreg`: they weight each residual by a
#'     leverage, which two-stage least squares does not define uniquely.
#'     `ivreg::ivreg()` and `estimatr::iv_robust()` take it from the second
#'     stage, `AER::ivreg()` from both (standard errors 0.1 to 6 percent
#'     apart on two examples). Refit with `ivreg::ivreg()`.
#'   \item `"bootstrap"` and `"jackknife"` for `ivreg`: they refit an
#'     `lm()`.
#'   \item Every `vcov` other than `"classical"` for the M- and
#'     MM-estimators: the scores of the sandwich leave out the robustness
#'     weights of the fit.
#'   \item Every `vcov` other than `"classical"` for `iv_robust`: the
#'     variance is chosen at fit time (see
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`).
#'   \item The term tests (`"partial_f"`, `"partial_chi2"`),
#'     `standardized` and `nested = TRUE`.
#'   \item An `iv_robust()` of a factor whose labels are not numbers:
#'     `estimatr` estimates no coefficient from it.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; the
#'   [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
#'   article.
#'
#' @name table_regression_iv
NULL
