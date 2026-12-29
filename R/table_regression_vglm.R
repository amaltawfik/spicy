#' Vector generalized linear models in table_regression()
#'
#' @description
#' [table_regression()] reads the models of `VGAM::vglm()`, whatever their
#' family, and those of `VGAM::vgam()` whose smooth terms are `sm.os()` or
#' `sm.ps()`. A family has one linear predictor per parameter: the mean and
#' the standard deviation for `uninormal()`, the probability of an extra
#' zero and the mean for `zipoisson()`. The rows are grouped by linear
#' predictor. The families of a model that other packages also fit
#' (ordinal, multinomial, count, binomial, tobit) take the table of that
#' model.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Vector generalized linear")`
#'
#' The other arguments are documented in [table_regression()]; the values
#' they take for these models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`show_thresholds`}{For the ordinal families. `TRUE` (default)
#'     shows the intercepts as a `Thresholds` block of rows, `FALSE` gives
#'     them in the note.}
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Vector generalized linear", "vcov")`
#'     See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Vector generalized linear", "ci_method")`
#'     `"profile"` refits the model along each coefficient.}
#'   \item{`df`}{`r spicy:::.render_family_arg("Vector generalized linear", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Vector generalized linear", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.arg_anchor("exponentiate")`
#'     `r spicy:::.render_family_arg("Vector generalized linear", "exponentiate")`
#'     The families named in
#'     `r spicy:::.sec_link("Families with the table of their model")` have
#'     the ratio of their model. For every other family, the coefficients of
#'     the linear predictors on a log or a logit scale are exponentiated
#'     under the header `exp(B)`, the others stay on their scale, and the
#'     note names them.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Vector generalized linear", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Vector generalized linear", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Vector generalized linear", "nested")`}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Vector generalized linear")`
#'
#' AME: whether the average-marginal-effects columns are available (see
#' `r spicy:::.sec_link("Average marginal effects")`).
#' Exponentiate: what `exponentiate = TRUE` gives. Blocks: the labeled
#' blocks of rows the class adds. vcov: the values of `vcov` the class
#' accepts. `pvgam` is the class of a `vgam()` fit with `sm.os()` or
#' `sm.ps()` terms. The same rows are returned by
#' `subset(table_regression_models(), family == "Vector generalized linear")`.
#'
#' @section What the table shows:
#' `r spicy:::.sec_anchor("What the table shows")`
#' **Groups of rows.** One group per linear predictor, headed by the name
#' VGAM gives it, `mean` or `loglink(sd)`. An effect common to all the
#' linear predictors (`parallel = TRUE`) is on one row, above the groups. An
#' effect that other constraints share between some of them has a group of
#' its own, headed by their names. A name of `labels` applies to its
#' variable in every group (`c(x = "Age")`), and `"loglink(sd)::x"` to one
#' row.
#'
#' **A linear predictor with an intercept only.** Many families model their
#' second parameter by a constant. Its row, `(Intercept)`, is that constant
#' on the scale of the link; `show_intercept = FALSE` leaves it in place.
#'
#' **Offsets.** VGAM adds an offset given as a vector to every linear
#' predictor. In a `negbinomial()` fit it enters \eqn{\log(\theta)}{log(theta)}
#' as well as the log of the mean: the size then varies with the offset, and
#' the `theta` row gives its value for an offset of 0. The offset of
#' an exposure, as in `MASS::glm.nb()`, is a matrix with one column per
#' predictor, `offset = cbind(log(time), 0)`. The note names the predictors
#' an offset enters, except for an ordinal or a multinomial model whose
#' predictors all receive it.
#'
#' **Smooth terms.** The `sm.os()` and `sm.ps()` terms of a `vgam()` fit are
#' in a block of their own, one row per term and linear predictor, with
#' their effective degrees of freedom and their test.
#'
#' @section Families with the table of their model:
#' `r spicy:::.sec_anchor("Families with the table of their model")`
#' **Ordinal** (`cumulative()`, `propodds()`, `acat()`, `cratio()`,
#' `sratio()`; see [table_regression_ordinal]). The predictors, a
#' `Thresholds` block with the intercepts, and a `Non-proportional effects`
#' block with the effects that are not parallel. The title of a
#' `cumulative()` fit says partial proportional odds, or non-proportional
#' odds when every effect is in the block. The coefficients keep the
#' sign VGAM gives them. The note says which probability they raise:
#' \eqn{P(Y \le j)}{P(Y <= j)} for `cumulative()` by default, so that a
#' positive coefficient goes towards the lower categories, the opposite of
#' `MASS::polr()` and `ordinal::clm()`. `reverse = TRUE` and `propodds()`
#' give the sign of `polr()`.
#'
#' **Multinomial** (`multinomial()`; see [table_regression_multinomial]).
#' One column group per category. The reference is the last category unless
#' `refLevel` says otherwise, where `nnet::multinom()` takes the first; the
#' note names it.
#'
#' **Counts and binomial** (`poissonff()`, `negbinomial()`, `pospoisson()`,
#' `posnegbinomial()`, `binomialff()`, `betabinomial()`; see
#' [table_regression_glm]). One row per coefficient of the mean. The size of
#' a negative binomial is the `theta` row of the fit statistics. The
#' correlation \eqn{\rho}{rho} of `betabinomial()` is given as the precision
#' \eqn{\phi = 1/\rho - 1}{phi = 1/rho - 1}, the `phi` row.
#'
#' **Tobit** (`tobit()`; see [table_regression_tobit]). One row per
#' coefficient, and the standard deviation as the `sigma` row of the fit
#' statistics.
#'
#' A family of this list whose second parameter depends on predictors, or
#' whose constraints share an effect between some equations only, has
#' groups of rows instead.
#'
#' @section Average marginal effects:
#' `r spicy:::.sec_anchor("Average marginal effects")`
#' The AME columns are computed for the families of
#' `r spicy:::.sec_link("Families with the table of their model")`, whatever
#' the `type.fitted` of the family:
#' \itemize{
#'   \item Ordinal and multinomial: the effect on the probability of each
#'     category, as for `polr()`, `clm()` and `multinom()`. The `reverse` of
#'     `cumulative()` and `acat()` and the `refLevel` of `multinomial()`
#'     change the coefficients and leave these effects as they are.
#'   \item `poissonff()` and `negbinomial()`: on the expected count.
#'   \item `binomialff()` and `betabinomial()`: on the probability of a
#'     success, each row of a `cbind(successes, failures)` outcome weighted
#'     by its number of trials.
#'   \item `pospoisson()` and `posnegbinomial()`: on the mean of the positive
#'     counts, \eqn{E(Y | Y > 0)}{E(Y | Y > 0)}, and the note says so.
#'   \item `tobit()`: on the mean of the latent (uncensored) outcome, and the
#'     note says so.
#' }
#' Their standard errors rest on the covariance matrix of the coefficients:
#' that of the fit, from the expected information, or the robust one when
#' `vcov` asks for it (see
#' `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`).
#' Refused: every other family, whose fitted values are not always a mean or
#' a probability; a table grouped by linear predictor; a fit with several
#' responses, `xij` or `form2`.
#'
#' The variable of an `sm.os()` or `sm.ps()` term has the average slope of
#' its curve, on a row of its own under the name of the variable. As for
#' `mgcv::gam()`, the standard error comes from the posterior covariance of
#' the coefficients and takes the estimated smoothing parameters as known.
#' The slope carries the bias of the smoothing, as it does for
#' `mgcv::gam()`: its interval covers less than its nominal level when the
#' curve bends sharply for the sample size.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The estimates, standard errors, Wald z and p-values are those of
#' `summary()`. VGAM computes the standard errors from the expected
#' information, where `polr()`, `clm()`, `glmmTMB()` and `AER::tobit()` use
#' the observed information: for the same model the two differ, by up
#' to 3 percent on 400 observations. The families for which `summary()` gives no
#' p-value (`laplace()`) have none in the table, with a warning.
#'
#' **Robust and cluster-robust variance.** `vcov = "HC0"` is the sandwich
#' over the observations. `"CR0"` sums the scores by `cluster`, and `"CR1"`
#' multiplies it by \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters:
#' Stata's `vce(cluster)` for a model fitted by maximum likelihood. spicy
#' computes them from the scores of the family and from the observed
#' information. The standard errors are therefore those of
#' [sandwich::vcovCL()] for the same model fitted by `polr()`, `clm()`,
#' `multinom()` or `AER::tobit()`, and those of `glmmTMB::sandwich()` for a
#' negative binomial or a beta-binomial. The thresholds, the parameters of
#' the other linear predictors and the AME take theirs from the same matrix.
#'
#' The tests stay on z. A `glm()` takes a Satterthwaite t under `"CR1"`, so
#' that a `poissonff()` or a `binomialff()` fit has its standard errors under
#' the canonical link, and other p-values. `df = "clusters"` tests on t with
#' \eqn{G - 1}{G - 1} degrees of freedom. A likelihood-ratio test does not
#' hold under a robust variance: with `nested = TRUE`, the change test is the
#' Wald test of the coefficients the larger model adds.
#'
#' The robust variance is refused when it would not be one: for a family
#' whose likelihood is not regular (`laplace()`), for a fit whose scores do
#' not sum to 0, for a fit whose observed information is not positive
#' definite (a parameter the data do not identify), and for a fit made with
#' `y.arg = FALSE` or `x.arg = FALSE`.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' By default the table shows
#' `r spicy:::.render_fit_stats_default("vglm")`, with `"theta"`, `"phi"`,
#' `"sigma"` and `"pseudo_r2_mcfadden"` after `"nobs"` for the families that
#' have them. The
#' log-likelihood, AIC and BIC are those of VGAM. The BIC of a weighted fit takes the number of rows
#' as sample size. McFadden's and Nagelkerke's pseudo-R-squared compare the
#' fit with the model of its intercepts, and are given for the families of
#' `r spicy:::.sec_link("Families with the table of their model")` except
#' `tobit()`, whose likelihood depends on the unit of the outcome. A grouped
#' outcome is read as its trials or its cases, so that both are those of
#' the same data with one row each, as for a `glm()`. A fit
#' made with `y.arg = FALSE` takes the outcome in its data, and has neither
#' when they are gone or have changed. A
#' `vgam()` fit with smooth terms has neither AIC nor BIC: VGAM counts every
#' coefficient of the basis as a parameter, not the effective degrees of
#' freedom. A `dirichlet()` fit has no log-likelihood, AIC, BIC or
#' likelihood-ratio test: the log-likelihood VGAM returns for this family is
#' wrong. See [table_regression_tokens].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `"HC1"`, whose factor n / (n - k) is defined for a model with one
#'     equation; `"HC2"` to `"HC5"`, `"CR2"` and `"CR3"`, which need a
#'     leverage; `"CR1S"`, the scaling of a linear regression; the bootstrap
#'     and the jackknife. `glm()` has them, `"CR1S"` aside, for the models of
#'     `poissonff()` and `binomialff()`.
#'   \item Every robust `vcov` of a `vgam()` fit with smooth terms: its
#'     scores are penalized and do not sum to 0. `mgcv::gam()` has `"CR0"`
#'     and `"CR1"`.
#'   \item The AME columns for some fits (see
#'     `r spicy:::.sec_link("Average marginal effects")`).
#'   \item `standardized`, `"partial_f"`, `"partial_chi2"` and the variance
#'     inflation factors.
#'   \item `df = "residual"`: VGAM counts the residual degrees of freedom
#'     over the linear predictors, several per observation.
#'   \item Fits on multiply imputed data.
#'   \item `vgam()` with `s()` terms: VGAM gives the covariance of the linear
#'     part only, not that of the smooths, and `summary()` has no standard
#'     error for the coefficients. Use `sm.os()` or `sm.ps()`.
#'     A `vgam()` fit without a smooth term is the fit `vglm()` gives, and
#'     a smooth written with the `VGAM::` prefix is not read as one.
#'   \item `rrvglm()`: its coefficients are products of two estimated
#'     matrices, and `summary()` gives no standard error for each effect.
#'   \item `rcim()` and `grc()`, whose predictors are the rows and columns
#'     of a table of counts, and the ordinations of `cqo()` and `cao()`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_gam] for the smooth terms of
#'   `mgcv`.
#'
#' @references
#' Yee, T. W. (2015). *Vector Generalized Linear and Additive Models: With
#' an Implementation in R*. Springer. \doi{10.1007/978-1-4939-2818-7}
#'
#' @name table_regression_vglm
NULL
