#' Quantile regression in table_regression()
#'
#' @description
#' [table_regression()] reads the quantile regressions of
#' `quantreg::rq()`. The coefficients fill the rows. `vcov` chooses among
#' the estimators of quantreg, which are not the sandwiches of an `lm()`.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Quantile")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for quantile
#' regressions are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Quantile", "vcov")`
#'     These are the estimators of quantreg. `cluster` goes with
#'     `"bootstrap"` only. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Quantile", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Quantile", "df")`
#'     A `df` is refused under `vcov = "rank"`, which has no standard error
#'     to test.}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Quantile", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Quantile", "exponentiate")`}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Quantile", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Quantile", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Quantile", "nested")`
#'     See `r spicy:::.sec_link("Hierarchical comparison")`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Quantile")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same rows are returned by
#' `subset(table_regression_models(), family == "Quantile")`.
#'
#' @section What the table shows:
#' One row per coefficient, with the standard errors of the `vcov`
#' requested. The title gives the quantile and the note names the
#' estimator.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' `quantreg::rq` has its own estimator family, not the sandwich
#' vocabulary:
#' \itemize{
#'   \item `"classical"` resolves to the heteroskedasticity-robust `"nid"`
#'     sandwich (Hendricks-Koenker, Hall-Sheather bandwidth), quantreg's
#'     own large-sample default and the analog of Stata's `vce(robust)`.
#'   \item `"iid"`: the Koenker-Bassett homoskedastic estimator, as
#'     Stata's `vce(iid)`.
#'   \item `"ker"`: the Powell kernel sandwich.
#'   \item `"rank"`: rank-score inversion, which gives intervals only: the
#'     SE, t and p cells render as dashes, and the AME columns, which need
#'     a variance matrix, are refused.
#'   \item `"bootstrap"`: quantreg's native `boot.rq` (`bsmethod = "xy"`).
#'     With `cluster =`, the wild gradient cluster bootstrap of Hagemann
#'     (2017), the route available for clustered data with `rq`. With very
#'     few clusters, its standard errors read against normal critical
#'     values reject too often (Hagemann 2017). A weighted `rq` fit
#'     refuses it: the resamplers do not carry the weights.
#' }
#' `cluster` with any other `rq` estimator is refused. The tests are t on
#' the residual df, and z under `"bootstrap"`.
#'
#' @section Hierarchical comparison:
#' `r spicy:::.sec_anchor("Hierarchical comparison")`
#' `nested = TRUE` gives a quantile hierarchy `c("f_change", "p_change")`,
#' the Wald-type test `quantreg::anova.rq()` reports, under `"nid"` and
#' `"rank"`. Under `"iid"` and `"ker"` it is a Wald F of the added
#' coefficients, and under `"bootstrap"` a Wald chi-square. See
#' `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#' in [table_regression()].
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' `rq` defaults to `r spicy:::.render_fit_stats_default("rq")`. Every token
#' of the class is on [table_regression_tokens].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `HC*`, since quantile regression has no working residuals or hat
#'     values (`"nid"` is the heteroskedasticity-robust estimator here, a
#'     sparsity-based quantile sandwich, not an HC variant).
#'   \item `CR*`, since there is no cluster-robust sandwich for it (use
#'     `"bootstrap"` with `cluster =`).
#'   \item `"jackknife"`, whose leave-one-out form is inconsistent for
#'     quantiles: the quantile objective is not differentiable, so dropping
#'     one observation can move the fit discontinuously.
#'   \item The term tests (`"partial_f"`, `"partial_chi2"`) and
#'     `standardized`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; the
#'   [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
#'   article.
#'
#' @references
#' Hagemann, A. (2017). Cluster-robust bootstrap inference in quantile
#' regression models. *Journal of the American Statistical Association*,
#' 112(517), 446-456. \doi{10.1080/01621459.2016.1148610}
#'
#' @examples
#' if (requireNamespace("quantreg", quietly = TRUE)) {
#'   fit <- quantreg::rq(wellbeing_score ~ age + sex, tau = 0.5,
#'                       data = sochealth)
#'   print(table_regression(fit))
#'
#'   # The homoskedastic estimator instead of the default "nid".
#'   print(table_regression(fit, vcov = "iid"))
#' }
#'
#' @name table_regression_quantile
NULL
