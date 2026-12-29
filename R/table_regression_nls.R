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
#'   \item{`labels`}{Keyed on the parameter names and, with the AME columns,
#'     on the variables of the formula.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Nonlinear")`
#'
#' AME: whether the average-marginal-effects columns are available (see
#' `r spicy:::.sec_link("Average marginal effects")`).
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
#' @section Average marginal effects:
#' `r spicy:::.sec_anchor("Average marginal effects")`
#' The parameters are not the coefficients of predictors, so the AME have
#' rows of their own, below them: one per variable the formula reads, or
#' one per level of a factor, compared with its first level. A variable that
#' selects a parameter, `Vm[state]` or `(state == 2) * V2`, is compared by
#' level too, whether it is a factor or a whole number. A 0/1 number keeps one
#' row, the difference between its two values. A variable whose term has no
#' parameter, `+ log(time)`, has no row. Inside a function, `exp(a + b * x +
#' log(time))`, such a variable has one, unless `offset()` marks it.
#'
#' The slope of a nonlinear model changes along the curve, and the AME is its
#' mean over the values of the rows the fit used, under the weights of the
#' fit. It depends on the values the study chose, the doses of an
#' experiment for instance, and the note says so. The standard error comes
#' from the covariance of the parameters by the delta method, and the test
#' is a t test on the residual degrees of freedom.
#'
#' The cells of every variable stay empty, with a warning, when:
#' \itemize{
#'   \item the formula reads a matrix by column or computes a statistic of
#'     the other rows (`x - mean(x)`, a cumulated sum): put the columns or
#'     the statistic in the data before the fit;
#'   \item the model no longer gives back its fitted values, because a
#'     function the formula calls was changed after the fit.
#' }
#'
#' The cells of one variable stay empty, with a warning, when it takes a
#' single value, when it is a number that both selects a parameter and is
#' multiplied by one, or when the prediction jumps at a threshold of it,
#' `(x > 3) * b`.
#'
#' The AME of an `nls()` fit need marginaleffects 1.0.0 or later.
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
#'   \item `"vif"`, `"partial_f"` and `standardized`: the parameters are not
#'     the coefficients of predictors.
#'   \item The AME columns of a fit with `algorithm = "plinear"`: its linear
#'     parameter is solved again from the others each time they move, and
#'     the standard error of the AME needs to move it on its own. Write it in
#'     the formula and refit with the default algorithm. The estimates are
#'     the same.
#'   \item The AME columns of a formula without a response,
#'     `~ y - a * x`: its right-hand side is a residual, not a prediction.
#'   \item The AME columns of a formula without a variable that has a
#'     parameter, `y ~ a + log(time)`.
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
#' # The average slope of the curve, and the difference between two groups.
#' if (requireNamespace("marginaleffects", quietly = TRUE)) {
#'   mm <- nls(
#'     rate ~ Vm[state] * conc / (K + conc),
#'     data = Puromycin,
#'     start = list(Vm = c(200, 160), K = 0.05)
#'   )
#'   print(table_regression(mm, show_columns = c("b", "ame", "ame_ci")))
#' }
#'
#' @name table_regression_nls
NULL
