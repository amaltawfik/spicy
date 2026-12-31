#' Survey-design models in table_regression()
#'
#' @description
#' [table_regression()] reads the fits of a `survey::svydesign()` or
#' `survey::as.svrepdesign()` design: `survey::svyglm()` (and its replicate
#' sibling `svrepglm`), `survey::svyolr()`, and `survey::svycoxph()` (and
#' `svrepcoxph`). They are read as design-based throughout: the
#' coefficients, the variance and the reference distribution all come
#' from survey. The note names the design, the number of primary sampling
#' units and the residual degrees of freedom.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Survey-weighted")`
#'
#' `tau` and `at_time`, the horizons of the RMST and risk-difference
#' columns, serve `svycoxph` fits and are described in
#' [table_regression_survival]. The other arguments are
#' documented in [table_regression()]; the values they take for
#' survey-design models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Survey-weighted", "vcov")`
#'     `"classical"` is here the design-based variance of the fit (Taylor
#'     linearization or replicates). Clustering belongs in the design,
#'     `survey::svydesign(ids = ~cluster, ...)`, not in the table call.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Survey-weighted", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Survey-weighted", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Survey-weighted", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Survey-weighted", "exponentiate")`
#'     The ratio of `svyglm` is an OR under the logit link and an IRR under
#'     the log link.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Survey-weighted", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Survey-weighted", "show_fit_stats")`
#'     On request, `"eff_p"` and `"concordance"`; see
#'     `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Survey-weighted", "nested")`
#'     See `r spicy:::.sec_link("What is refused, and why")`.}
#'   \item{`boot_n`}{For the RMST and risk-difference columns of
#'     `svycoxph`, the largest number of refits of the jackknife; see
#'     `r spicy:::.sec_link("RMST and risk differences")`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Survey-weighted")`
#'
#' AME: whether the average-marginal-effects columns are available; for
#' `svycoxph`, the RMST and risk-difference columns stand in their place.
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds below its coefficients. vcov: the values
#' of `vcov` the class accepts. The same rows are
#' returned by
#' `subset(table_regression_models(), family == "Survey-weighted")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient, as for the matching
#' model without a design: `svyglm` as `glm`, `svyolr` as `MASS::polr()`
#' (with its `Thresholds` block, [table_regression_ordinal]), `svycoxph` as
#' `survival::coxph()` ([table_regression_survival]). On a design without
#' replicate weights, the current `survey` fits the loglog link when
#' `svyolr()` is asked for `method = "cloglog"`: a warning says so, the table
#' reports the model that was fitted, and `exponentiate = TRUE` is refused. On
#' replicate weights, it estimates the replicates under the logit link whatever
#' the model, and takes a column `w` of the data for their weights: in these
#' two cases, the table estimates them again from the model that was fitted, one
#' refit per replicate.
#'
#' **AME.** The Horvitz-Thompson estimator: the mean unit-level effect
#' weighted by the sampling weights of the analytic sample, with its
#' variance from the delta method on the design vcov. It is tested on the
#' same distribution as the coefficient rows. `svyolr` gives one effect per
#' category.
#'
#' **Counts.** Both are reported: the observed `n` and the `Weighted n`
#' the estimates describe. `svycoxph` adds the number of events.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' Inference is Wald t at the degrees of freedom survey writes on the fit:
#' `df.residual` for `svyglm` and `svyolr`, `degf.resid` or
#' `degf.residual` for the two Cox engines. This is what
#' [survey::regTermTest()] takes as its denominator. It is not
#' `survey::degf(design)`, and it is not re-derived here: the engines of
#' survey do not share one expression (a Cox fit carries
#' `degf(design) - p + 1` although it has no intercept for the `+ 1` to
#' cancel, so it ends one above the two other classes). The value is read
#' off the object, and the note prints it. The interval uses the same
#' distribution, and so do the average marginal effects. A fit whose
#' design leaves no degree of freedom for its coefficients is refused.
#'
#' The linearized variance of a `svyolr` fit is computed with the second
#' derivatives of its log-likelihood in closed form, and does not depend on
#' the units of the predictors. That of `vcov()` does: it is wrong for a
#' predictor that takes large values, such as an income in francs.
#'
#' @section RMST and risk differences:
#' `r spicy:::.sec_anchor("RMST and risk differences")`
#'
#' The columns of a `svycoxph` fit are those of a Cox model without a
#' design ([table_regression_survival]): the difference in restricted mean
#' survival time over `[0, tau]` and in cumulative incidence at `at_time`,
#' by g-computation, the curves averaged with the weights of the fit.
#'
#' Their variance is that of the design, by replication: the model is
#' estimated and the curves are standardized again under each column of
#' replicate weights. A replicate design brings its own. For the others,
#' [survey::as.svrepdesign()] builds the jackknife that drops one primary
#' sampling unit at a time (`JK1`, or `JKn` with strata). It takes one refit
#' per unit, so a design with more than `boot_n` units is refused: raise
#' `boot_n`, or fit the model on a replicate design. The
#' note names the scheme and the number of replicates. The tests are Wald t
#' at `survey::degf(design)` degrees of freedom.
#'
#' A calibrated, post-stratified or raked design is refused unless it is a
#' replicate design, since each replicate has to be calibrated in turn:
#' `survey::calibrate(survey::as.svrepdesign(design), ...)`, then the fit.
#' Two-phase designs and designs with `pps` are refused, and so is a
#' stratum with a single primary sampling unit.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#'
#' \itemize{
#'   \item `"aic"`: `svyglm` keeps an `AIC` row. survey's
#'     `extractAIC.svyglm` computes the design-based AIC of Lumley & Scott
#'     (2015).
#'   \item `"eff_p"`: the effective number of parameters of the design,
#'     the first element of survey's `extractAIC` (the sum of the
#'     Rao-Scott eigenvalues), reported beside the AIC on request.
#'   \item `"concordance"`: the concordance of a `svycoxph` fit goes to the
#'     note, or to a row on request.
#' }
#'
#' @section What is refused, and why:
#' `r spicy:::.sec_anchor("What is refused, and why")`
#'
#' \itemize{
#'   \item Every model-derived variance (`HC*`, `CR*`, `"bootstrap"`,
#'     `"jackknife"`). The design is the variance authority: the fit's
#'     Taylor or replicate variance is already the robust variance for the
#'     declared design. The way to change the estimator is to change the
#'     design.
#'   \item `"bic"`, `"aicc"`, `"deviance"`, `"log_lik"`, the
#'     pseudo-R-squared tokens (`"pseudo_r2_mcfadden"`,
#'     `"pseudo_r2_nagelkerke"`, `"pseudo_r2_tjur"`) and `"r2_deviance"`
#'     for a table of design fits, and `"aic"` when no model of the table
#'     is a `svyglm`. A
#'     design-based fit is estimated without a likelihood, and survey's own
#'     `deviance()` returns a sign-flipped likelihood-ratio statistic on
#'     one Cox engine and a bare zero on the other. `BIC.svyglm` requires a
#'     maximal model and has no default.
#'   \item `nested = TRUE`. There is no likelihood to compare, so every
#'     change statistic would be empty, and a block of empty rows reads
#'     like an answer. Put the models side by side with `nested = FALSE`,
#'     and test a term under the design with [survey::regTermTest()].
#'   \item The AME for `svycoxph`, on the same ground as for a Cox model
#'     without a design ([table_regression_survival]).
#'   \item The `"rmst"` and `"risk_diff"` columns of a `svycoxph` fit on a
#'     design whose replicate weights cannot be built; see
#'     `r spicy:::.sec_link("RMST and risk differences")`.
#'   \item `standardized`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_categorical_svy()] and
#'   [table_continuous_svy()] for descriptive tables of a design; the
#'   [Regression tables for survey designs](https://amaltawfik.github.io/spicy/articles/table-regression-survey.html)
#'   and
#'   [Summary tables from a survey design](https://amaltawfik.github.io/spicy/articles/survey-tables.html)
#'   articles.
#'
#' @references
#' Lumley, T. & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology*, 3(1),
#' 1-18. \doi{10.1093/jssam/smu021}
#'
#' @examples
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   data("api", package = "survey")
#'   des <- survey::svydesign(ids = ~dnum, weights = ~pw, data = apiclus1,
#'                            fpc = ~fpc)
#'   fit <- survey::svyglm(api00 ~ ell + meals, design = des)
#'   print(table_regression(fit))
#' }
#'
#' @name table_regression_survey
NULL
