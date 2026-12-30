#' Ordinal models in table_regression()
#'
#' @description
#' [table_regression()] reads the cumulative-link models of `MASS::polr()`
#' and `ordinal::clm()`, and the cumulative-link mixed models of
#' `ordinal::clmm()`. The predictor coefficients fill the rows, as
#' proportional odds ratios under `exponentiate = TRUE` with the logit
#' link. The cut-points follow them as a `Thresholds` block of rows, and
#' the partial-proportional-odds terms of a `clm` fit as a
#' `Non-proportional effects` block. A `clmm` fit adds the `Random
#' effects` block of the mixed models, described in
#' [table_regression_mixed], as does `glmmTMB::glmmTMB()` with
#' `family = glmmTMB::ordinal()`, which follows the rules of this page
#' for its thresholds. The ordinal fits of `survey::svyolr()` and
#' `rms::lrm()` take the same `Thresholds` block; the other arguments of an
#' `lrm` fit are on [table_regression_glm]. The ordinal families of
#' `VGAM::vglm()` have the same table; their rules are on
#' [table_regression_vglm].
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Ordinal")`
#'
#' The other arguments are documented in [table_regression()]; the values
#' they take for ordinal models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`show_thresholds`}{Logical. `TRUE` (default) displays the
#'     cut-points as a `Thresholds` block of rows below the predictors,
#'     carrying B, SE, CI and p like the predictor rows. `FALSE` collapses
#'     them to a one-line note instead. Thresholds are reported on the
#'     log-odds (B) scale and are never exponentiated. They follow the
#'     `polr` convention, link(P(Y <= j)) = threshold - linear predictor:
#'     an `rms::lrm` fit, which models P(Y >= j), shows its intercepts with
#'     the sign reversed, named `"3|4"` (displayed `"3 | 4"`) rather than
#'     `"y>=4"`. The rows are shown only when a coefficient column (`"b"`
#'     or `"beta"`) is in `show_columns`; otherwise the cut-points go to
#'     the note. Applies to `polr`, `clm`, `clmm`,
#'     `svyolr`, `glmmTMB` with the ordinal family, and `rms::lrm` with
#'     more than two outcome levels.}
#'   \item{`show_components`}{Logical. `TRUE` (default) displays the
#'     `scale = ~` effects of a `clm` fit as a `Scale effects` block: the
#'     covariate effects on the log standard deviation of the latent
#'     response. They are never exponentiated: their exponential is a
#'     ratio of latent standard deviations, not an odds ratio. `FALSE`
#'     omits the block. The argument also governs the zero-inflation and
#'     hurdle blocks of the count models ([table_regression_counts]).}
#' }
#'
#' The arguments shared with other classes take these values for ordinal
#' models:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Ordinal", "vcov")`
#'     See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Ordinal", "ci_method")`
#'     `"profile"` profiles the likelihood of the predictor coefficients,
#'     as `confint.polr()` and `confint.clm()` do. The thresholds, and the
#'     non-proportional and scale effects of a `clm` fit, stay Wald, as the
#'     note says. Only the bounds change: the estimate, SE, statistic and
#'     p-value remain Wald.
#'     A robust `vcov` takes precedence: its Wald intervals are used, with a
#'     warning. So are those of a `clm` with an Aranda-Ordaz or log-gamma
#'     link, which `confint.clm()` does not profile.}
#'   \item{`df`}{`r spicy:::.render_family_arg("Ordinal", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Ordinal", "standardized")`
#'     An ordinal outcome has no scale to standardize.}
#'   \item{`exponentiate`}{`r spicy:::.arg_anchor("exponentiate")`
#'     `r spicy:::.render_family_arg("Ordinal", "exponentiate")`
#'     Under the cloglog link, the displayed `HR` is `exp(-B)`, not
#'     `exp(B)`: the cumulative parametrization
#'     `cloglog P(Y <= j) = zeta_j - xB` places the hazard of the grouped
#'     event on `-B`, so `exp(B)` would be the reciprocal of the hazard
#'     ratio. The CI endpoints are negated and swapped accordingly, and the
#'     note states the convention. On a row of `nominal =`, `exp(-B)` is the
#'     ratio of the cumulative hazards up to the cut-point of the row. Other
#'     links (probit, cauchit, loglog, Aranda-Ordaz, log-gamma) refuse it. A
#'     `clmm` fit with the cloglog link and a single random intercept
#'     refuses it too: on the current `ordinal`, `clmm()` fits such a model
#'     with the loglog link, and the reverse.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Ordinal", "show_columns")`
#'     The AME tokens give one effect per category, for an ordinal
#'     `rms::lrm` too.}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Ordinal", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Ordinal", "nested")`}
#' }
#'
#' The values for `glmmTMB` fits with the ordinal family are on
#' [table_regression_mixed].
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Ordinal")`
#'
#' AME: whether the average-marginal-effects columns are available;
#' `per category` is the marginal effect on each probability
#' \eqn{P(Y = k)}{P(Y = k)}. Exponentiate: what `exponentiate = TRUE`
#' gives. Blocks: the labeled blocks of rows the class adds below its
#' coefficients. vcov: the values of `vcov` the class accepts. The same
#' rows are returned by
#' `subset(table_regression_models(), family == "Ordinal")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per predictor coefficient, on the
#' log-odds scale under the logit link. Under `exponentiate = TRUE` they
#' are proportional odds ratios (logit), or hazard ratios of the grouped
#' event under the cloglog link (see `r spicy:::.arg_link("exponentiate")`
#' below).
#'
#' **Thresholds.** The cut-points render as a `Thresholds` block, with B,
#' SE, CI and p like the predictor rows (`show_thresholds`). They are
#' reported on the log-odds scale and never exponentiated.
#'
#' **Link parameter.** A `clm` with an Aranda-Ordaz or log-gamma link
#' estimates the parameter \eqn{\lambda}{lambda} of the link with the
#' coefficients. The note gives it, with its standard error. The AME and its
#' standard error count it too.
#'
#' **Non-proportional effects.** The terms of a `clm` fit given in
#' `nominal =` render as a `Non-proportional effects` block, one
#' coefficient per cut-point. The title says partial proportional odds, or
#' non-proportional odds when every effect is in the block. The model reads
#' `logit P(Y <= j) = theta_j - x'beta - u'gamma_j`, with `u` the terms of
#' `nominal =`. The rows give `gamma_j`, the opposite of the nominal
#' coefficients of `summary()` and `coef()`: like a positive coefficient of
#' the other predictors, a positive `gamma_j` makes the categories above
#' threshold `j` more likely. With `threshold = "symmetric"`,
#' `"symmetric2"` or `"equidistant"`, the rows are the opposite of the
#' effects on the threshold parameters: a positive one lowers a threshold
#' or narrows a spacing. The covariate effects of `scale =` render as a
#' `Scale effects` block (`show_components`).
#'
#' **AME.** Per category: the marginal effect of the predictor on each
#' \eqn{P(Y = k)}{P(Y = k)}, for `polr` and `clm` fits, an ordinal
#' `rms::lrm` and the ordinal families of `VGAM::vglm()`.
#'
#' **Fit statistics.** By default, `n`, McFadden's pseudo-R-squared and
#' `AIC`. See
#' `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#' in [table_regression()].
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The coefficients and thresholds are tested by Wald z. The standard
#' errors of a `polr` fit come from the second derivatives of its
#' log-likelihood in closed form, as in `clm()`, and do not depend on the
#' units of the predictors. Those of `summary()` do: they are wrong for a
#' predictor that takes large values, such as an income in francs.
#'
#' `"HC0"` is the sandwich of the scores of the observations, without a
#' small-sample factor. `"CR0"` is the same sandwich with the scores summed
#' by cluster, and `"CR1"` scales it by \eqn{G/(G-1)}{G/(G-1)}, `G` the
#' number of clusters. The thresholds take their uncertainty from the same
#' matrix, as do the scale and non-proportional rows of a `clm`. A `clm`
#' with an Aranda-Ordaz or log-gamma link, whose parameter is estimated
#' with the coefficients, takes `"classical"` only.
#'
#' Hierarchical comparison (`nested = TRUE`). Nested `polr` or `clm` fits
#' are compared by likelihood-ratio test, `c("lrt_change", "p_change")`;
#' under `"HC0"`, `"CR0"` and `"CR1"` the change test is the Wald
#' chi-square of the added coefficients on the robust matrix. See
#' `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#' in [table_regression()].
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' `polr`, `clm` and an ordinal `rms::lrm` default to
#' `r spicy:::.render_fit_stats_default("polr")`. `"nobs"` and the BIC
#' follow the engine's
#' [stats::nobs()], which for a weighted `polr` or `clm` fit is the sum of
#' the weights. The deviance R-squared is refused for ordinal models, where
#' it equals McFadden's. Cumulative-link mixed models show the fit
#' statistics of the mixed models (n, groups, AIC, BIC), without an
#' R-squared; see [table_regression_mixed].
#'
#' @section Cumulative-link mixed models:
#' `ordinal::clmm()` fits, and `glmmTMB::glmmTMB()` fits with
#' `family = glmmTMB::ordinal()`, keep the `Thresholds` block and add the
#' `Random effects` block described in [table_regression_mixed]. Their
#' inference is Wald only: the AME columns, a robust `vcov`,
#' `ci_method = "profile"` and `standardized` are refused, as is
#' `nested = TRUE` for `clmm`. The random-effects likelihood-ratio test of
#' the note refits its null model with the link actually fitted.
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `"HC1"` to `"HC5"`, `"CR2"` and `"CR3"`: HC1 scales HC0 by a
#'     factor defined for a model with one equation, and the others correct
#'     each residual by its leverage, which is not defined for a model with
#'     several linear predictors.
#'   \item `"CR1S"`, the scaling of a linear regression, `"bootstrap"` and
#'     `"jackknife"`.
#'   \item A robust `vcov` for the cumulative-link mixed models.
#'   \item `exponentiate = TRUE` under a link whose exponential is not a
#'     ratio, and in the cloglog cases above.
#'   \item `standardized`, for every class of this family.
#'   \item For the cumulative-link mixed models, the AME,
#'     `ci_method = "profile"`, and `nested = TRUE` for `clmm`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_mixed] for the random-effects
#'   rows of `clmm` and of the ordinal family of `glmmTMB`;
#'   [table_regression_survey] for `survey::svyolr()`; the
#'   [Ordinal regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-ordinal.html)
#'   article.
#'
#' @examples
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   fit <- MASS::polr(Sat ~ Infl + Type, weights = Freq,
#'                     data = MASS::housing, Hess = TRUE)
#'   print(table_regression(fit, exponentiate = TRUE))
#'
#'   # Cut-points in the note instead of a block of rows.
#'   print(table_regression(fit, show_thresholds = FALSE))
#' }
#'
#' @name table_regression_ordinal
NULL
