#' Beta regression in table_regression()
#'
#' @description
#' [table_regression()] reads the beta regressions of
#' `betareg::betareg()`, for an outcome between 0 and 1. The coefficients of
#' the mean fill the rows, on the scale of the mean link. A model of the
#' precision (`y ~ x | z`) follows them as a `Precision` block.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Beta regression")`
#'
#' The other arguments are documented in [table_regression()]; the values
#' they take for beta regressions are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`show_components`}{`FALSE` omits the `Precision` block.}
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Beta regression", "vcov")`
#'     See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Beta regression", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Beta regression", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Beta regression", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Beta regression", "exponentiate")`
#'     OR is that of the logit mean link; the log link gives exp(B). The
#'     `Precision` block stays on the scale of its link. The probit and
#'     cloglog links are refused: their exponential is no ratio for a beta
#'     model.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Beta regression", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Beta regression", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Beta regression", "nested")`
#'     The test is the likelihood-ratio test, or a Wald test under
#'     a robust `vcov`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Beta regression")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same row is returned by
#' `subset(table_regression_models(), family == "Beta regression")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient of the mean.
#'
#' **Precision.** A constant precision is the `phi` row of the fit
#' statistics. The coefficients of a precision model are the rows of a
#' `Precision` block, on the scale of its link (log by default), and the
#' note names the scale. An offset alone, `y ~ x | offset(z)`, is a
#' precision model too: its intercept is the precision for an offset of 0.
#'
#' **AME.** On the scale of the outcome: a change in the expected
#' proportion.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The coefficients are tested by Wald z. `"CR0"` is the cluster sandwich of
#' [sandwich::vcovCL()], and `"CR1"` scales it by
#' \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. Under both, a
#' nested hierarchy is tested by the Wald chi-square of the added
#' coefficients on the robust matrix.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' By default the table shows
#' `r spicy:::.render_fit_stats_default("betareg")`, with `"phi"` after `n`
#' when the precision is constant. `"pseudo_r2_ferrari"`, the
#' pseudo-R-squared `summary()` reports (Ferrari & Cribari-Neto 2004), is
#' given on request. See [table_regression_tokens].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `HC*`, and the `CR*` tokens other than `"CR0"` and `"CR1"`,
#'     rather than mapped to them.
#'   \item `df = "residual"`, `"partial_f"`, `"partial_chi2"` and
#'     `standardized`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_mixed] for the `beta_family()` of
#'   `glmmTMB`; the
#'   [Additive, beta and selection regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
#'   article.
#'
#' @references
#' Ferrari, S. & Cribari-Neto, F. (2004). Beta regression for modelling
#' rates and proportions. *Journal of Applied Statistics*, 31(7),
#' 799-815. \doi{10.1080/0266476042000214501}
#'
#' @name table_regression_betareg
NULL
