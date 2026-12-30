#' Additive models in table_regression()
#'
#' @description
#' [table_regression()] reads the generalized additive models of
#' `mgcv::gam()` and `mgcv::bam()`. A `bam` fit is read as a `gam` fit and
#' follows the same rules. The parametric coefficients fill the rows, and
#' the smooth terms follow them as a `Smooth terms (edf)` block.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Additive")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for additive
#' models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Additive", "vcov")`
#'     `"classical"` is the Bayesian posterior covariance mgcv reports. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Additive", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Additive", "df")`
#'     `"residual"` is `n` less the effective degrees of freedom. The rows
#'     of the smooth terms keep their own test.}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Additive", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Additive", "exponentiate")`}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Additive", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Additive", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Additive", "nested")`
#'     The test is the likelihood-ratio test, or a Wald test under
#'     a robust `vcov`. The note says that the likelihood-ratio test is
#'     approximate, on the difference in effective degrees of freedom.}
#'   \item{`keep`, `drop`}{The smooth terms are predictors and are not
#'     exempt: they match by their mgcv label (`"s(age)"`, `"te(bmi,ped)"`),
#'     and `drop = "^s\\("` removes the `Smooth terms` block with its note.}
#'   \item{`p_adjust`}{The tests of the smooth terms join the family of
#'     the coefficients.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Additive")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
#' labeled blocks of rows the class adds below its coefficients. vcov: the
#' values of `vcov` the class accepts. The same row is returned by
#' `subset(table_regression_models(), family == "Additive")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per parametric coefficient.
#'
#' **Smooth terms.** They form a `Smooth terms (edf)` block below the
#' parametric coefficients, one row per term, labeled as `summary.gam()`
#' labels it (`s(age)`, `te(bmi,ped)`, `s(age):sexF`). The B column carries
#' the effective degrees of freedom and the p column the p-value of mgcv's
#' approximate test of the term. The SE, CI and statistic cells are dashed:
#' an edf has no standard error, and the chi-square or F of the test has no
#' place under a t or z header. `exponentiate` leaves the edf as it is, and
#' no star marks it. Under a robust `vcov` the p-value is dashed too, since
#' mgcv's test rests on its own covariance matrix, and the note says so.
#' `tidy()` and `output = "long"` carry the rows with
#' `estimate_type = "edf"`, the reference df in `df` and the test in
#' `statistic` and `p.value`.
#'
#' **AME.** The AME columns give one effect for a variable that enters
#' through a smooth term, on a row of its own: the average slope of its
#' curve. That slope carries the bias of the smoothing, and its interval
#' covers less than its nominal level when the curve bends sharply for
#' the sample size.
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The coefficients are tested by t on the residual df when the dispersion
#' is estimated (gaussian, Gamma) and by z when it is fixed (binomial,
#' Poisson).
#'
#' `"CR0"` is the cluster sandwich, and `"CR1"` scales it by
#' \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. spicy forms the
#' sandwich itself, from the GLM score and the penalized covariance of the
#' fit, and lets [sandwich::vcovCL()] do only the clustering arithmetic: the
#' sandwich methods for these fits are wrong for a free dispersion, a
#' non-canonical link and a non-Gaussian `bam()`. The coefficients and the
#' AME are then tested by z, and a nested hierarchy by the Wald chi-square
#' of the added coefficients. The place of theta in the robust variance of
#' an `nb()` GAM is described in
#' `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals", "table_regression_glm")`
#' in [table_regression_glm].
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' A GAM shows the \eqn{R^2}{R^2} rows of the `glm()` of its family and
#' link, computed by the same rules and with the same defaults: Tjur's then
#' McFadden's for a logit on a binary outcome, McFadden's for the other
#' binomial, Poisson and `nb()` GAMs, the deviance \eqn{R^2}{R^2} for the
#' continuous families. The likelihood is that of the fitted GAM, smooth
#' terms included, and a GAM without smooth terms gives the numbers of its
#' `glm()`. mgcv's other extended families (`betar()`, `ocat()`, `scat()`,
#' `ziP()`, `cox.ph()` and the like) have no such row.
#'
#' For the continuous families, `nb()` and `tw()`, `"r2_deviance"` is the
#' deviance explained of the `summary()` of the fit, as a proportion. Two
#' exceptions follow the `glm()`: a quasi-binomial GAM is measured on its
#' trials, and the null model of a `bam()` keeps its offset, which the null
#' deviance of its `summary()` leaves out.
#'
#' For `nb()`, the intercept-only model re-estimates theta, as for
#' `MASS::glm.nb()`. Under mgcv's default REML, the theta of an `nb()` GAM
#' is not the maximum-likelihood one of `glm.nb()`: `method = "ML"` gives
#' its numbers.
#'
#' mgcv reports only an adjusted \eqn{R^2}{R^2}: it is the `"adj_r2"` row of
#' a GAM, shown on request, in a table of GAMs or beside an `lm()`. The
#' `"r2"` row of a GAM is dashed beside other models, and refused for a
#' table of GAMs. The measures are defined in
#' `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#' in [table_regression()].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `HC*`, and the `CR*` tokens other than `"CR0"` and `"CR1"`,
#'     rather than mapped to them.
#'   \item `"CR0"` and `"CR1"` for an extended family other than `nb()`
#'     (`betar`, `ocat`, `scat`, `tw`, ...), which has another score.
#'   \item A smooth term added under a robust `vcov` with `nested = TRUE`.
#'     A Wald test on penalized spline coefficients is not a test of the
#'     smooth term.
#'   \item `"vif"`: for smooth terms, use `mgcv::concurvity()`.
#'   \item `"partial_f"`, `"partial_chi2"` and `standardized`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_glm] for the generalized linear
#'   models; the
#'   [Additive, beta and selection regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
#'   article.
#'
#' @name table_regression_gam
NULL
