#' GEE models in table_regression()
#'
#' @description
#' [table_regression()] reads the generalized estimating equations of
#' `geepack::geeglm()`. The coefficients are population-averaged (marginal)
#' effects, on the scale of the link or as ratios under
#' `exponentiate = TRUE`. The sandwich standard errors the fit computed are
#' the displayed inference.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Population-averaged (GEE)", c("exponentiate", "show_fit_stats"))`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for GEE fits
#' are listed below.
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Population-averaged (GEE)")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
#' labeled blocks of rows the class adds below its coefficients. vcov: the
#' values of `vcov` the class accepts. The same row is returned by
#' `subset(table_regression_models(), family == "Population-averaged (GEE)")`.
#'
#' @section What the table shows:
#' One row per coefficient. The title names the model by its family and
#' says that it is population-averaged. The note gives the working
#' correlation structure with its estimated alpha, the kind of standard
#' errors and the variable that holds the clusters.
#'
#' @section Values of the shared arguments:
#' \describe{
#'   \item{`exponentiate`}{Follows the link, as for a `glm()`: OR for a
#'     logit, and for a log link IRR, RR or MR by family. An identity link
#'     is left as it is, with a warning.}
#'   \item{`df`}{`Inf`, a number, or `"clusters"`, `G - 1` on the clusters
#'     of the fit.}
#'   \item{`show_columns`}{The AME and `"vif"` are available. The VIF is
#'     that of the variance under the working correlation.}
#'   \item{`ci_method`}{`"wald"` only.}
#' }
#'
#' @section Standard errors, degrees of freedom and intervals:
#' GEE is robust by construction: the fit's own sandwich (or jackknife)
#' standard errors, chosen by geeglm's `std.err =` option and clustered on
#' its `id =`, are the displayed inference. The tests are Wald z.
#'
#' @section Fit statistics:
#' By default the table reports the cluster structure,
#' `r spicy:::.render_fit_stats_default("geeglm")`: n, `Groups (<id>)` and
#' the size of the largest cluster. On request, `"qic"` and `"qicu"` give
#' the quasi-likelihood information criteria (Pan 2001) and `"scale"` the
#' dispersion parameter. See [table_regression_tokens].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `HC*`, `CR*`, the resamplers and `cluster`, with a pointer to
#'     the options of the fit: refit with `std.err =` or `id =`.
#'   \item The AIC, the BIC, the log-likelihood, the pseudo-R-squared, the
#'     term tests and `nested = TRUE`: GEE is estimated by
#'     quasi-likelihood and has no likelihood. Compare working models by
#'     their QIC.
#'   \item `standardized`: there is no established convention for a
#'     population-averaged coefficient.
#'   \item `df = "residual"`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_mixed] for subject-specific
#'   models; the
#'   [GEE regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-gee.html)
#'   article, and the population-averaged section of the
#'   [Mixed-effects regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html)
#'   article for the contrast with subject-specific mixed models.
#'
#' @references
#' Pan, W. (2001). Akaike's information criterion in generalized
#' estimating equations. *Biometrics*, 57(1), 120-125.
#' \doi{10.1111/j.0006-341X.2001.00120.x}
#'
#' @name table_regression_gee
NULL
