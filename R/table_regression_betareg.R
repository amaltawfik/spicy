#' Beta regression in table_regression()
#'
#' @description
#' [table_regression()] reads the beta regressions of
#' `betareg::betareg()`, for an outcome between 0 and 1. The coefficients of
#' the mean fill the rows, on the scale of the mean link. A model of the
#' precision (`y ~ x | z`) follows them as a `Precision` block. For an
#' outcome that takes the value 0 or 1, `betareg()` fits an extended-support
#' beta regression, whose coefficients are those of a latent variable.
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
#'     OR is that of the logit mean link; the log link gives exp(B). Both
#'     links give exp(B) for an extended support: the odds of the location of
#'     the latent variable are not those of the outcome. The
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
#' **An outcome that takes the value 0 or 1.** `betareg()` fits an
#' extended-support beta regression (`dist = "xbetax"`; Kosmidis & Zeileis
#' 2026). A latent variable has a beta distribution on the interval from `-u`
#' to `1 + u`, and the outcome is this variable censored at 0 and 1. The
#' coefficients of the mean act on the location \eqn{\mu}{mu} of the latent
#' variable, and the note says so. With a constant precision, their signs
#' give the direction of an effect on the outcome. The AME give its size.
#'
#' **Exceedance.** The length `u` has an exponential distribution, whose mean
#' \eqn{\nu}{nu} is estimated: it is the `nu` row of the fit statistics. The
#' latent variable has the expectation \eqn{(1 + 2\nu)\mu - \nu}{(1 + 2 nu) mu
#' - nu}, and the model is a beta regression at \eqn{\nu = 0}{nu = 0}. With
#' `dist = "xbeta"`, `u` is \eqn{\nu}{nu} itself, and the model nears a normal
#' regression censored at 0 and 1 as \eqn{\nu}{nu} grows. A \eqn{\nu}{nu}
#' fixed in the call is not an estimate: it has no row, and the note gives its
#' value.
#'
#' **Convergence.** `betareg()` maximizes the likelihood of an
#' extended-support fit by finite differences, with the same step for every
#' coefficient. With a predictor of large values (a year, an income), it can
#' stop off the maximum and report that it converged. The table then has a
#' convergence note and a warning, and no standard errors when the likelihood
#' is not concave where the fit stopped. Center or rescale the predictor, and
#' refit. In a small sample, the likelihood can also grow with \eqn{\nu}{nu}
#' and never reach a maximum: the fit stops at a very large \eqn{\nu}{nu}.
#' Fix \eqn{\nu}{nu} in the call, or model the precision.
#'
#' **Precision.** A constant precision is the `phi` row of the fit
#' statistics. The coefficients of a precision model are the rows of a
#' `Precision` block, on the scale of its link (log by default), and the
#' note names the scale. An offset alone, `y ~ x | offset(z)`, is a
#' precision model too: its intercept is the precision for an offset of 0.
#' The precision of an extended-support fit is that of the latent variable.
#'
#' **AME.** On the scale of the outcome: a change in the expected
#' proportion. For an extended support, the expected proportion counts the
#' values of 0 and 1, and depends on the precision and on \eqn{\nu}{nu} too.
#' A predictor of the precision alone has an AME as well, and the standard
#' errors count the uncertainty of all the parameters.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The coefficients are tested by Wald z. The standard errors of an
#' extended-support fit, or of a fit made with `hessian = TRUE`, do not depend
#' on the units of the predictors. Those of `summary()` do: they are wrong for a
#' predictor that takes large values, such as an income in francs or a calendar
#' year.
#'
#' `"CR0"` is the cluster sandwich of
#' [sandwich::vcovCL()], and `"CR1"` scales it by
#' \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. Under both, a
#' nested hierarchy is tested by the Wald chi-square of the added
#' coefficients on the robust matrix. `betareg` gives no scores for an
#' extended support: spicy differentiates the log-density of each row
#' numerically, and forms the same sandwich.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' By default the table shows
#' `r spicy:::.render_fit_stats_default("betareg")`, with `"phi"` after `n`
#' when the precision is constant and `"nu"` when the exceedance is
#' estimated. `"pseudo_r2_ferrari"`, the
#' pseudo-R-squared `summary()` reports (Ferrari & Cribari-Neto 2004), is
#' given on request. See [table_regression_tokens].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `HC*`, and the `CR*` tokens other than `"CR0"` and `"CR1"`,
#'     rather than mapped to them.
#'   \item `df = "residual"`, `"partial_f"`, `"partial_chi2"` and
#'     `standardized`.
#'   \item `"pseudo_r2_ferrari"` for an extended support: the link sends an
#'     outcome of 0 or 1 to infinity, and `betareg` gives none.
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
#' Kosmidis, I. & Zeileis, A. (2026). Extended-support beta regression for
#' \[0, 1\] responses. *Journal of the Royal Statistical Society Series C:
#' Applied Statistics*, 75(1), 139-157. \doi{10.1093/jrsssc/qlaf039}
#'
#' @name table_regression_betareg
NULL
