#' Nonlinear least-squares models in table_regression()
#'
#' @description
#' [table_regression()] reads the nonlinear least-squares fits of
#' `stats::nls()`. The rows are the parameters of the formula, under the
#' names it gives them.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Nonlinear")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for nonlinear
#' models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Nonlinear", "vcov")`}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Nonlinear", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Nonlinear", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Nonlinear", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Nonlinear", "exponentiate")`}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Nonlinear", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Nonlinear", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Nonlinear", "nested")`
#'     The test is the F test of the added parameters.}
#'   \item{`labels`}{Keyed on the parameter names alone, since the fit has
#'     no `terms` component.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Nonlinear")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same row is returned by
#' `subset(table_regression_models(), family == "Nonlinear")`.
#'
#' @section What the table shows:
#' One row per parameter, tested by t on the residual degrees of freedom.
#' The note names the standard errors "classical (nonlinear least
#' squares)".
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' By default the table shows
#' `r spicy:::.render_fit_stats_default("nls")`. `"sigma"`, `"deviance"`,
#' `"aicc"`, `"bic"` and `"log_lik"` are given on request. An `nls()` fit
#' has no R-squared row.
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item Every `vcov` other than `"classical"`.
#'   \item The AME columns, `"vif"`, `"partial_f"` and `standardized`: the
#'     parameters are not the coefficients of predictors.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families.
#'
#' @examples
#' fit <- nls(dist ~ a * speed^b, data = cars, start = list(a = 1, b = 1.5))
#' print(table_regression(fit, labels = c(a = "Scale", b = "Exponent")))
#'
#' @name table_regression_nls
NULL
